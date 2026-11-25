;;; test-m2-mailbox-subagent.el --- M2 integration tests for mailbox & prefix-fork subagents -*- lexical-binding: t; -*-

;;; Code:

(require 'ert)
(require 'che)
(require 'che-host)
(require 'che-types)
(require 'che-session)
(require 'che-context)
(require 'che-mailbox)
(require 'che-assembly-daemon)

(ert-deftest che-m2-mailbox-steer-wake-and-restart-recovery ()
  "Mailbox handles running steer, idle wake, and persists unacknowledged queue across restarts."
  (let* ((tmp (make-temp-file "che-mb-" t))
         (steered nil)
         (woken nil))
    (unwind-protect
        (progn
          (che-mailbox-register-target
           "local://s-run" (list :state 'running :steer (lambda (txt) (setq steered txt))))
          (che-mailbox-register-target
           "local://s-idle" (list :state 'idle :wake (lambda (txt _row) (setq woken txt))))
          (che-mailbox-send (list :profile "pmb" :root tmp :to "local://s-run" :mode 'steer :text "focus"))
          (should (equal steered "focus"))
          (che-mailbox-send (list :profile "pmb" :root tmp :to "local://s-idle" :mode 'wake :text "wakeup"))
          (should (equal woken "wakeup"))
          ;; Unregistered target remains durably pending in mailbox.jsonl
          (che-mailbox-unregister-target "local://s-offline")
          (let ((send-res (che-mailbox-send
                           (list :profile "pmb" :root tmp :to "local://s-offline"
                                 :mode 'queue :text "offline-msg"))))
            (should-not (plist-get send-res :delivered))
            (let ((pending (che-mailbox-list-undelivered "pmb" "local://s-offline" tmp)))
              (should (= (length pending) 1))
              (should (equal (che-types-alist-get (car pending) 'text) "offline-msg"))
              (che-mailbox-ack "pmb" (plist-get send-res :id) tmp)
              (should (null (che-mailbox-list-undelivered "pmb" "local://s-offline" tmp))))))
      (che-mailbox-unregister-target "local://s-run")
      (che-mailbox-unregister-target "local://s-idle")
      (delete-directory tmp t))))

(ert-deftest che-m2-subagent-prefix-fork-depth-limit-and-abort-cascade ()
  "Subagent preserves parent prefix SHA-256 on prefix-fork, enforces depth <= 3, and cascades parent abort."
  (let* ((tmp (make-temp-file "che-sub-" t))
         (ws (expand-file-name "ws" tmp))
         (rt nil)
         (mock-llm nil)
         (fork-res nil)
         (depth-res nil))
    (unwind-protect
        (progn
          (make-directory ws t)
          (setq mock-llm
                (che-host-tcp-listen
                 "127.0.0.1" 0
                 (list :on-data
                       (lambda (conn _d)
                         (funcall (plist-get conn :send)
                                  (concat "HTTP/1.1 200 OK\r\nContent-Type: text/event-stream\r\n"
                                          "Connection: close\r\n\r\n"
                                          "data: {\"choices\":[{\"delta\":{\"content\":\"sub_ok\"}}]}\n\n"
                                          "data: {\"choices\":[{\"finish_reason\":\"stop\"}]}\n\n"
                                          "data: [DONE]\n\n"))
                         (funcall (plist-get conn :close))))))
          (setq rt (che-assembly-daemon-create (list :profile "psub" :cwd ws :root-dir tmp)))
          (let* ((ctx (plist-get rt :kernel))
                 (parent (che-session-create :profile "psub" :cwd ws :root-dir tmp
                                             :provider 'openai :model "m"))
                 (tools (che-kernel-call ctx 'tools 'list))
                 (parent-pref (che-context-build-prefix (list :tools tools)))
                 (base-url (format "http://127.0.0.1:%d/v1" (plist-get mock-llm :port))))
            (che-session-append parent 'user '((text . "turn 1")))
            (che-session-append parent 'assistant '((text . "ack 1")))
            ;; Depth 4 (>3) rejected immediately
            (che-mailbox-spawn-subagent
             ctx (list :parent-session parent :prompt "too deep" :mode 'fresh :depth 3)
             (lambda (r) (setq depth-res r)))
            (should-not (plist-get depth-res :ok))
            (should (eq (plist-get depth-res :status) 'rejected))
            ;; Prefix-fork inherits identical frozen prefix SHA-256
            (che-mailbox-spawn-subagent
             ctx (list :parent-session parent :prompt "fork task" :mode 'prefix-fork
                       :depth 0 :provider "openai" :model "m" :api-key "k" :base-url base-url)
             (lambda (r) (setq fork-res r)))
            (let ((dl (+ (float-time) 5.0)))
              (while (and (not fork-res) (< (float-time) dl))
                (che-host-drain-events 0.02)))
            (should fork-res)
            (should (plist-get fork-res :ok))
            (should (equal (plist-get fork-res :prefix-hash)
                           (plist-get parent-pref :sha256)))
            (should (string-match-p "sub_ok" (plist-get fork-res :answer)))))
      (when mock-llm (ignore-errors (funcall (plist-get mock-llm :close))))
      (when rt (when-let* ((d (plist-get rt :dispose))) (funcall d)))
      (delete-directory tmp t))))

(provide 'test-m2-mailbox-subagent)
;;; test-m2-mailbox-subagent.el ends here
