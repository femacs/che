;;; test-m4-bot-webhook-soak.el --- M4 silent bot, HMAC webhook & soak tests -*- lexical-binding: t; -*-

;;; Code:

(require 'ert)
(require 'che)
(require 'che-host)
(require 'che-types)
(require 'che-kernel)
(require 'che-scheduler)
(require 'che-bot)
(require 'che-bot-channel)
(require 'che-base-webhook)
(require 'che-assembly-daemon)

(defun che-m4-soak--drain-until (pred &optional timeout-sec)
  "Drain events until PRED returns non-nil or TIMEOUT-SEC expires."
  (let ((dl (+ (float-time) (or timeout-sec 5.0))))
    (while (and (< (float-time) dl) (not (funcall pred)))
      (che-host-drain-events 0.01))
    (funcall pred)))

(ert-deftest che-m4-silent-heartbeat-and-hmac-webhook-dedup ()
  "Silent heartbeat obeys unmet/quiet/cooldown; /hooks/ci enforces HMAC & dedup."
  (let* ((tmp (make-temp-file "che-m4-hook-" t))
         (prof "botp")
         (secret "whsec-unit-test-secret")
         (hook-events nil)
         (rt nil)
         (srv nil))
    (unwind-protect
        (progn
          (clrhash che-bot--cooldown-map)
          (let* ((sent-msgs nil)
                 (adapter (che-bot-channel-make-local
                           (list :profile prof :root tmp
                                 :send-fn (lambda (m) (push m sent-msgs))))))
            ;; 1. Unmet heartbeat -> 0 outbound messages
            (let ((r0 (che-bot-heartbeat-run
                       prof (list :id "hb1" :cooldown_sec 60 :check-fn (lambda () nil))
                       adapter 1000)))
              (should-not (plist-get r0 :emitted))
              (should (= (length sent-msgs) 0)))
            ;; 2. Quiet hours -> 0 outbound messages even when check returns truthy
            (let ((rq (che-bot-heartbeat-run
                       prof (list :id "hb1" :quiet_hours '(0 . 6) :check-fn (lambda () "alert!"))
                       adapter 7200)))
              (should-not (plist-get rq :emitted))
              (should (equal (plist-get rq :reason) "quiet_hours"))
              (should (= (length sent-msgs) 0)))
            ;; 3. Condition met outside quiet hours -> 1 alert, then blocked by cooldown
            (let ((r1 (che-bot-heartbeat-run
                       prof (list :id "hb1" :quiet_hours '(0 . 6) :cooldown_sec 300
                                  :check-fn (lambda () "disk-high"))
                       adapter 36000))
                  (r2 (che-bot-heartbeat-run
                       prof (list :id "hb1" :quiet_hours '(0 . 6) :cooldown_sec 300
                                  :check-fn (lambda () "disk-high"))
                       adapter 36100)))
              (should (plist-get r1 :emitted))
              (should-not (plist-get r2 :emitted))
              (should (equal (plist-get r2 :reason) "cooldown"))
              (should (= (length sent-msgs) 1))))
          ;; 4. Webhook /hooks/ci over live Daemon: bad sig 401, good sig 200, dup delivery_id
          (setq rt (che-assembly-daemon-create
                    (list :profile prof :cwd tmp :root-dir tmp
                          :hooks `(("ci" . ,(list :secret secret
                                                  :on-event (lambda (hid obj did)
                                                              (push (list hid obj did) hook-events))))))))
          (setq srv (funcall (plist-get rt :start-daemon) (list :port 0 :keepalive-sec 60)))
          (let* ((url (concat (plist-get srv :url) "/hooks/ci"))
                 (payload "{\"delivery_id\":\"dlv-1\",\"event\":\"build_ok\"}")
                 (good-sig (concat "sha256=" (che-host-hmac-sha256 secret payload)))
                 (call-hook (lambda (sig)
                              (let ((done nil) (status nil) (resp ""))
                                (che-host-http-stream
                                 (list :method "POST" :url url
                                       :headers `(("Content-Type" . "application/json")
                                                  ("X-Che-Signature-256" . ,sig)
                                                  ("X-Che-Delivery-Id" . "dlv-1"))
                                       :body payload)
                                 (lambda (st _h) (setq status st))
                                 (lambda (c) (setq resp (concat resp c)))
                                 (lambda () (setq done t))
                                 (lambda (e) (setq done e)))
                                (che-m4-soak--drain-until (lambda () done))
                                (cons status resp)))))
            (let ((bad (funcall call-hook "sha256=deadbeef"))
                  (ok1 (funcall call-hook good-sig))
                  (ok2 (funcall call-hook good-sig)))
              (should (eql (car bad) 401))
              (should (eql (car ok1) 200))
              (should (eq (che-types-alist-get (che-host-json-decode (cdr ok1)) 'duplicate) :false))
              (should (eql (car ok2) 200))
              (should (eq (che-types-alist-get (che-host-json-decode (cdr ok2)) 'duplicate) t))
              (should (= (length hook-events) 1)))))
      (when srv (ignore-errors (funcall (plist-get srv :stop))))
      (when rt (funcall (plist-get rt :dispose)))
      (delete-directory tmp t))))

(ert-deftest che-m4-channel-multigroup-reconnect-and-soak-no-leak ()
  "Multi-group isolation, disconnect/reconnect recovery & timer soak with 0 leaks."
  (let* ((tmp (make-temp-file "che-m4-soak-" t))
         (prof "soak")
         (delivered nil)
         (adapter (che-bot-channel-make-local
                   (list :profile prof :root tmp
                         :send-fn (lambda (m) (push m delivered))))))
    (unwind-protect
        (progn
          ;; Multi-group concurrent session isolation
          (let ((sa (che-bot-channel-receive adapter prof "grp-alpha" "hello alpha" tmp tmp))
                (sb (che-bot-channel-receive adapter prof "grp-beta" "hello beta" tmp tmp)))
            (should-not (equal (che-session-id sa) (che-session-id sb)))
            (should (equal (che-types-alist-get
                            (che-session-entry-payload (car (last (che-session-entries sa)))) 'text)
                           "hello alpha"))
            (should (equal (che-types-alist-get
                            (che-session-entry-payload (car (last (che-session-entries sb)))) 'text)
                           "hello beta")))
          ;; Disconnect -> queue 3 -> Reconnect -> 0 lost messages in exact FIFO order
          (che-bot-channel-disconnect adapter)
          (che-bot-channel-send adapter "grp-alpha" "m1")
          (che-bot-channel-send adapter "grp-alpha" "m2")
          (che-bot-channel-send adapter "grp-alpha" "m3")
          (should (= (length delivered) 0))
          (che-bot-channel-reconnect adapter)
          (should (= (length delivered) 3))
          (should (equal (mapcar (lambda (m) (che-types-alist-get m 'text)) (reverse delivered))
                         '("m1" "m2" "m3")))
          ;; Concurrent short-loop Fiber soak ensuring timers clean up completely on dispose
          (let ((before-timers (length che-scheduler--active-timers))
                (ticks 0))
            (dotimes (_ 3)
              (let* ((rt (che-assembly-daemon-create (list :profile prof :cwd tmp :root-dir tmp)))
                     (ctx (plist-get rt :kernel)))
                (che-kernel-call ctx 'scheduler 'start-timer 0.01 (lambda () (setq ticks (1+ ticks))))
                (let ((dl (+ (float-time) 0.05)))
                  (while (< (float-time) dl) (che-host-drain-events 0.01)))
                (funcall (plist-get rt :dispose))))
            (should (> ticks 0))
            (should (= (length che-scheduler--active-timers) before-timers))))
      (delete-directory tmp t))))

(provide 'test-m4-bot-webhook-soak)
;;; test-m4-bot-webhook-soak.el ends here
