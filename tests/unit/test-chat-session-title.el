;;; test-chat-session-title.el --- Automatic session title tests -*- lexical-binding: t -*-

;; Copyright (C) 2026 chat.el contributors

;;; Code:

(require 'ert)
(require 'test-helper)
(require 'chat-session-title)
(require 'chat-model-event)

(defun chat-session-title-test--user-message (text)
  "Return one user message containing TEXT."
  (make-chat-message
   :id (chat-session-new-message-id "title-source")
   :role :user
   :content text
   :timestamp (current-time)))

(ert-deftest chat-session-title-normalizes-one-bounded-plain-line ()
  "Decoration and explanation cannot leak into a session title."
  (let ((chat-session-title-max-width 17))
    (should (equal "Repair async too…"
                   (chat-session-title--normalize
                    "## Title: Repair async tool boundary\nExplanation")))
    (should (equal "Repair title"
                   (chat-session-title--normalize
                    "**Title: Repair title**\nExplanation")))
    (should-not (chat-session-title--normalize " \n "))))

(ert-deftest chat-session-title-request-is-isolated-and-applies-once ()
  "The first user text alone feeds a small request that names the session."
  (chat-test-with-temp-dir
   (let* ((chat-session-directory temp-dir)
          (session (chat-test-silently (chat-session-create nil 'deepseek)))
          request-provider
          request-messages
          request-options
          callback-title)
     (chat-session-add-message
      session (chat-session-title-test--user-message
               "Fix the asynchronous tool preparation boundary"))
     (chat-session-add-message
      session
      (make-chat-message :id "answer" :role :assistant
                         :content "A long answer that must not enter naming."))
     (cl-letf (((symbol-function 'chat-model-request-events)
                (lambda (provider messages callback options)
                  (setq request-provider provider
                        request-messages messages
                        request-options options)
                  (funcall callback
                           (chat-model-event-make
                            'completed provider
                            (plist-get options :model)
                            "title-request" 1
                            (list :result
                                  '(:content "Async tool preparation"))))
                  'title-handle)))
       (should (eq 'title-handle
                   (chat-session-title-request
                    session 'deepseek "deepseek-flash"
                    (lambda (title) (setq callback-title title))))))
     (should (eq request-provider 'deepseek))
     (should (equal (plist-get request-options :model)
                    "deepseek-flash"))
     (should (eq (plist-get request-options :connection-session) session))
     (should (= 2 (length request-messages)))
     (should (equal (chat-message-content (cadr request-messages))
                    "Fix the asynchronous tool preparation boundary"))
     (should-not (string-match-p
                  "long answer" (chat-message-content (cadr request-messages))))
     (should (equal callback-title "Async tool preparation"))
     (should (equal (chat-session-name session) "Async tool preparation"))
     (should (eq 'automatic
                 (chat-session-metadata-get session 'name-origin)))
     (should (eq 'complete
                 (chat-session-metadata-get session 'auto-title-state)))
     (should (= 2 (length (chat-session-messages session)))))))

(ert-deftest chat-session-title-late-callback-cannot-overwrite-manual-name ()
  "Manual rename is a compare-and-set fence against an in-flight title."
  (chat-test-with-temp-dir
   (let* ((chat-session-directory temp-dir)
          (session (chat-test-silently (chat-session-create nil 'kimi)))
          success-callback)
     (chat-session-add-message
      session (chat-session-title-test--user-message "Investigate the UI"))
     (cl-letf (((symbol-function 'chat-model-request-events)
                (lambda (provider _messages callback options)
                  (setq success-callback
                        (lambda (response)
                          (funcall callback
                                   (chat-model-event-make
                                    'completed provider
                                    (plist-get options :model)
                                    "late-title" 1
                                    (list :result response)))))
                  'pending-title)))
       (chat-session-title-request session 'kimi "k3-256k"))
     (chat-session-set-name session "My durable name" 'manual)
     (funcall success-callback '(:content "Late model title"))
     (should (equal "My durable name" (chat-session-name session)))
     (should (eq 'manual
                 (chat-session-metadata-get session 'name-origin))))))

(ert-deftest chat-session-title-skips-an-already-named-session ()
  "A deliberate name never spends a model request on automatic renaming."
  (chat-test-with-temp-dir
   (let ((chat-session-directory temp-dir)
         (session (chat-test-silently
                   (chat-session-create "Existing title" 'kimi)))
         called)
     (chat-session-add-message
      session (chat-session-title-test--user-message "Do some work"))
     (cl-letf (((symbol-function 'chat-model-request-events)
                (lambda (&rest _) (setq called t))))
       (should-not (chat-session-title-request session 'kimi "k3-256k")))
     (should-not called)
     (should (equal "Existing title" (chat-session-name session))))))

(ert-deftest chat-session-title-failure-is-bounded-and-retryable ()
  "Naming failure stays outside the task and stops after the configured cap."
  (chat-test-with-temp-dir
   (let* ((chat-session-directory temp-dir)
          (chat-session-title-max-attempts 2)
          (session (chat-test-silently (chat-session-create nil 'kimi)))
          (calls 0))
     (chat-session-add-message
      session (chat-session-title-test--user-message "Name this later"))
     (cl-letf (((symbol-function 'chat-model-request-events)
                (lambda (provider _messages callback options)
                  (setq calls (1+ calls))
                  (funcall callback
                           (chat-model-event-make
                            'error provider
                            (plist-get options :model)
                            "failed-title" 1
                            '(:message "temporary failure")))
                  'failed-title)))
       (chat-session-title-request session 'kimi "k3-256k")
       (chat-session-title-request session 'kimi "k3-256k")
       (should-not (chat-session-title-request session 'kimi "k3-256k")))
     (should (= calls 2))
     (should (chat-session-anonymous-p session))
     (should (eq 'failed
                 (chat-session-metadata-get session 'auto-title-state))))))

(ert-deftest chat-session-title-stale-request-recovers-after-restart ()
  "A persisted in-flight marker cannot strand an anonymous session forever."
  (chat-test-with-temp-dir
   (let* ((chat-session-directory temp-dir)
          (session (chat-test-silently (chat-session-create nil 'kimi))))
     (chat-session-add-message
      session (chat-session-title-test--user-message "Recover naming"))
     (chat-session-metadata-set session 'auto-title-state 'requesting)
     (chat-session-metadata-set
      session 'auto-title-requested-at
      (- (float-time) (1+ chat-session-title-timeout)))
     (should (chat-session-title-needed-p session)))))

(ert-deftest chat-session-title-future-request-marker-is-not-live-forever ()
  "A clock rollback treats the persisted request marker as stale."
  (chat-test-with-temp-dir
   (let* ((chat-session-directory temp-dir)
          (session (chat-test-silently (chat-session-create nil 'kimi))))
     (chat-session-add-message
      session (chat-session-title-test--user-message "Recover after clock drift"))
     (chat-session-metadata-set session 'auto-title-state 'requesting)
     (chat-session-metadata-set
      session 'auto-title-requested-at (+ (float-time) 60))
     (should (chat-session-title-needed-p session)))))

(provide 'test-chat-session-title)
;;; test-chat-session-title.el ends here
