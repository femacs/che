;;; che-bot.el --- Silent Heartbeat runner, Channel routing & bot.* self-ops -*- lexical-binding: t; -*-

;;; Commentary:
;; Coordinates long-running autonomous bot behavior:
;;   - Silent Heartbeat checking conditions under quiet hours and cooldown windows
;;     (emitting zero outbound messages when conditions are unmet)
;;   - Multi-group isolated `channel' adapter routing via `che-bot-channel'
;;   - Unified `bot.*' Self-Model operations and kernel Fiber registration.

;;; Code:

(require 'cl-lib)
(require 'che-host)
(require 'che-types)
(require 'che-kernel)
(require 'che-self-model)
(require 'che-telemetry)
(require 'che-scheduler)
(require 'che-mailbox)
(require 'che-bot-channel)

(require 'che-bot-watch)

(defun che-bot--in-quiet-hours-p (now-sec quiet-hours)
  "Return non-nil if UTC hour of NOW-SEC lies inside QUIET-HOURS (START . END)."
  (when (and quiet-hours (consp quiet-hours))
    (let* ((sec-day (mod now-sec 86400))
           (hr (/ sec-day 3600))
           (st (car quiet-hours))
           (en (cdr quiet-hours)))
      (if (<= st en)
          (and (>= hr st) (< hr en))
        (or (>= hr st) (< hr en))))))

(defun che-bot--blocked (profile spec adapter now)
  "Return the reason why SPEC on ADAPTER should stay silent at NOW."
  (let ((id (or (plist-get spec :id) "default-hb"))
        (group (or (plist-get spec :group_id) "alerts")))
    (cond
     ((not adapter) "no_adapter")
     ((che-bot--in-quiet-hours-p now (plist-get spec :quiet_hours)) "quiet_hours")
     ((cl-some (lambda (entry)
                 (and (equal profile (alist-get 'profile entry))
                      (equal id (alist-get 'id entry))
                      (equal group (alist-get 'group entry))
                      (> (alist-get 'until entry) now)))
               (che-bot-channel-adapter-cooldowns adapter))
      "cooldown")
     ((cl-some (lambda (msg)
                 (let ((meta (alist-get 'meta msg)))
                   (and (equal group (alist-get 'group_id msg))
                        (listp meta) (equal id (alist-get 'heartbeat meta)))))
               (che-bot-channel-adapter-outbox adapter))
      "pending"))))

(defun che-bot-heartbeat-run (profile spec adapter &optional now-sec)
  "Check SPEC on PROFILE at NOW-SEC.  Only report acknowledged delivery."
  (let* ((now (or now-sec (floor (float-time))))
         (id (or (plist-get spec :id) "default-hb"))
         (cooldown (or (plist-get spec :cooldown_sec) 0))
         (check (plist-get spec :check-fn))
         (group (or (plist-get spec :group_id) "alerts"))
         (blocked (che-bot--blocked profile spec adapter now))
         (value (and (not blocked) (functionp check) (funcall check))))
    (if (or (null value) (memq value '(:false :null)))
        (list :emitted nil :reason (or blocked "condition_unmet"))
      (let* ((text (if (stringp value) value (format "Heartbeat alert: %s" id)))
             (live (cl-remove-if (lambda (row) (<= (alist-get 'until row) now))
                                 (che-bot-channel-adapter-cooldowns adapter)))
             (next (if (> cooldown 0)
                       (cons `((id . ,id) (group . ,group) (profile . ,profile)
                               (until . ,(+ now cooldown))) live)
                     live))
             (msg (che-bot-channel-send adapter group text `((heartbeat . ,id)) next))
             (ok (equal "delivered" (alist-get 'delivery msg))))
        (list :emitted ok :reason (if ok "alert" "queued") :message text)))))

(defun che-bot-register (ctx self-reg profile &optional root)
  "Register `channel' and `bot' services and `bot.*' actions on CTX."
  (let ((default-adapter (che-bot-channel-make-local
                          (list :profile profile :root root :durable t)))
        (watches (make-hash-table :test 'equal)))
    (che-kernel-register
     ctx
     (list :name 'bot
           :provides '(channel bot)
           :requires '(scheduler mailbox telemetry self-model)
           :activate
           (lambda (fiber)
             (che-kernel-effect
              fiber "bot:watches"
              (lambda ()
                (maphash (lambda (_id watch) (funcall (plist-get watch :stop))) watches)
                (clrhash watches)))
             (list
              (cons 'channel
                    (lambda (op &rest args)
                      (pcase op
                        ('send (apply #'che-bot-channel-send default-adapter args))
                        ('receive (che-bot-channel-receive
                                   default-adapter profile (nth 0 args) (nth 1 args) root))
                        ('disconnect (che-bot-channel-disconnect default-adapter))
                        ('reconnect (che-bot-channel-reconnect default-adapter))
                        ('adapter default-adapter)
                        (_ (error "Unknown channel op: %S" op)))))
              (cons 'bot
                    (lambda (op &rest args)
                      (pcase op
                        ('watch
                         (let* ((spec (car args)) (id (plist-get spec :id))
                                (ad (or (nth 1 args) default-adapter)))
                           (when (gethash id watches) (error "Watch already active: %s" id))
                           (puthash id
                                    (che-bot-watch-start
                                     spec
                                     (lambda () (che-bot--blocked profile spec ad (floor (float-time))))
                                     (lambda (value)
                                       (plist-get
                                        (che-bot-heartbeat-run
                                         profile (cons :check-fn (cons (lambda () value) spec)) ad)
                                        :reason)))
                                    watches)
                           id))
                        ('unwatch
                         (when-let* ((watch (gethash (car args) watches)))
                           (funcall (plist-get watch :stop))
                           (remhash (car args) watches)
                           t))
                        ('heartbeat (che-bot-heartbeat-run
                                     profile (nth 0 args)
                                     (or (nth 1 args) default-adapter)
                                     (nth 2 args)))
                        ('status
                         (let (rows)
                           (maphash (lambda (_id w) (push (funcall (plist-get w :status)) rows)) watches)
                           `((profile . ,profile)
                             (connected . ,(if (che-bot-channel-adapter-connected-p default-adapter)
                                               t :false))
                             (queued . ,(length (che-bot-channel-adapter-outbox default-adapter)))
                             (groups_loaded . ,(hash-table-count
                                                 (che-bot-channel-adapter-sessions default-adapter)))
                             (watches . ,(vconcat rows))
                             (jobs . ,(length (che-scheduler-list profile root))))))
                        (_ (error "Unknown bot op: %S" op)))))))))
    (when self-reg
      (che-self-register
       self-reg
       (che-module-descriptor-create
        :component-id 'bot
        :purpose "Autonomous bot silent heartbeat and channel bridge."
        :provides '(bot channel)
        :actions
        (list
         (che-action-descriptor-create
          :name "bot.status" :component-id 'bot
          :description "Inspect bot connection and job count."
          :policy-scope 'readonly :effect-class 'reversible
          :manual-cli "che bot status"
          :execute-fn (lambda (_c _req)
                        (list :ok t
                              :output (che-kernel-call ctx 'bot 'status))))
         (che-action-descriptor-create
          :name "bot.channel.send" :component-id 'bot
          :description "Send outbound message through active channel adapter."
          :policy-scope 'default :effect-class 'reversible
          :manual-cli "che bot send"
          :execute-fn (lambda (_c req)
                        (let ((p (plist-get req :params)))
                          (list :ok t
                                :output (che-bot-channel-send
                                         default-adapter
                                         (or (che-types-alist-get p 'group_id) "default")
                                         (or (che-types-alist-get p 'text) ""))))))))))
    default-adapter))

(provide 'che-bot)
;;; che-bot.el ends here
