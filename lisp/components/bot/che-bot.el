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

(defvar che-bot--cooldown-map (make-hash-table :test 'equal)
  "Track last heartbeat alert epoch seconds keyed by profile/watch-id.")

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

(defun che-bot-heartbeat-run (profile spec adapter &optional now-sec)
  "Evaluate silent heartbeat SPEC on PROFILE at NOW-SEC using ADAPTER.
Returns plist (:emitted BOOL :reason STR).  Never emits when check is false."
  (let* ((now (or now-sec (floor (float-time))))
         (id (or (plist-get spec :id) "default-hb"))
         (quiet (plist-get spec :quiet_hours))
         (cooldown (or (plist-get spec :cooldown_sec) 0))
         (check-fn (plist-get spec :check-fn))
         (group-id (or (plist-get spec :group_id) "alerts"))
         (key (format "%s:%s" profile id))
         (last-ts (gethash key che-bot--cooldown-map)))
    (cond
     ((che-bot--in-quiet-hours-p now quiet)
      (list :emitted nil :reason "quiet_hours"))
     ((and last-ts (> cooldown 0) (< (- now last-ts) cooldown))
      (list :emitted nil :reason "cooldown"))
     (t
      (let ((triggered (if (functionp check-fn) (funcall check-fn) nil)))
        (if (not triggered)
            (list :emitted nil :reason "condition_unmet")
          (puthash key now che-bot--cooldown-map)
          (let ((msg (if (stringp triggered) triggered (format "Heartbeat alert: %s" id))))
            (when adapter
              (che-bot-channel-send adapter group-id msg `((heartbeat . ,id))))
            (list :emitted t :reason "alert" :message msg))))))))

(defun che-bot-register (ctx self-reg profile &optional root)
  "Register `channel' and `bot' services and `bot.*' actions on CTX."
  (let ((default-adapter (che-bot-channel-make-local (list :profile profile :root root))))
    (che-kernel-register
     ctx
     (list :name 'bot
           :provides '(channel bot)
           :requires '(scheduler mailbox telemetry self-model)
           :activate
           (lambda (_f)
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
                        ('heartbeat (che-bot-heartbeat-run
                                     profile (nth 0 args)
                                     (or (nth 1 args) default-adapter)
                                     (nth 2 args)))
                        ('status `((profile . ,profile)
                                   (connected . ,(if (che-bot-channel-adapter-connected-p default-adapter) t :false))
                                   (jobs . ,(length (che-scheduler-list profile root)))))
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
                              :output `((profile . ,profile)
                                        (connected . ,(if (che-bot-channel-adapter-connected-p default-adapter) t :false))
                                        (jobs . ,(length (che-scheduler-list profile root)))))))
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
