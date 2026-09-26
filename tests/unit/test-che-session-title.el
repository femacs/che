;;; test-che-session-title.el --- Automatic session title tests -*- lexical-binding: t -*-

;; Copyright (C) 2026 che contributors

;;; Code:

(require 'ert)
(require 'test-helper)
(require 'che-session-title)
(require 'che-model-event)

(defun che-session-title-test--user-message (text)
  "Return one user message containing TEXT."
  (make-che-message
   :id (che-session-new-message-id "title-source")
   :role :user
   :content text
   :timestamp (current-time)))

(ert-deftest che-session-title-normalizes-one-bounded-plain-line ()
  "Decoration and explanation cannot leak into a session title."
  (let ((che-session-title-max-width 17))
    (should (equal "Repair async too…"
                   (che-session-title--normalize
                    "## Title: Repair async tool boundary\nExplanation")))
    (should (equal "Repair title"
                   (che-session-title--normalize
                    "**Title: Repair title**\nExplanation")))
    (should-not (che-session-title--normalize " \n "))))

(ert-deftest che-session-title-request-is-isolated-and-applies-once ()
  "The first user text alone feeds a small request that names the session."
  (che-test-with-temp-dir
   (let* ((che-session-directory temp-dir)
          (session (che-test-silently (che-session-create nil 'deepseek)))
          request-provider
          request-messages
          request-options
          callback-title)
     (che-session-add-message
      session (che-session-title-test--user-message
               "Fix the asynchronous tool preparation boundary"))
     (che-session-add-message
      session
      (make-che-message :id "answer" :role :assistant
                         :content "A long answer that must not enter naming."))
     (cl-letf (((symbol-function 'che-model-request-events)
                (lambda (provider messages callback options)
                  (setq request-provider provider
                        request-messages messages
                        request-options options)
                  (funcall callback
                           (che-model-event-make
                            'completed provider
                            (plist-get options :model)
                            "title-request" 1
                            (list :result
                                  '(:content "Async tool preparation"))))
                  'title-handle)))
       (should (eq 'title-handle
                   (che-session-title-request
                    session 'deepseek "deepseek-flash"
                    (lambda (title) (setq callback-title title))))))
     (should (eq request-provider 'deepseek))
     (should (equal (plist-get request-options :model)
                    "deepseek-flash"))
     (should (eq (plist-get request-options :connection-session) session))
     (should (= 2 (length request-messages)))
     (should (equal (che-message-content (cadr request-messages))
                    "Fix the asynchronous tool preparation boundary"))
     (should-not (string-match-p
                  "long answer" (che-message-content (cadr request-messages))))
     (should (equal callback-title "Async tool preparation"))
     (should (equal (che-session-name session) "Async tool preparation"))
     (should (eq 'automatic
                 (che-session-metadata-get session 'name-origin)))
     (should (eq 'complete
                 (che-session-metadata-get session 'auto-title-state)))
     (should (= 2 (length (che-session-messages session)))))))

(ert-deftest che-session-title-late-callback-cannot-overwrite-manual-name ()
  "Manual rename is a compare-and-set fence against an in-flight title."
  (che-test-with-temp-dir
   (let* ((che-session-directory temp-dir)
          (session (che-test-silently (che-session-create nil 'kimi)))
          success-callback)
     (che-session-add-message
      session (che-session-title-test--user-message "Investigate the UI"))
     (cl-letf (((symbol-function 'che-model-request-events)
                (lambda (provider _messages callback options)
                  (setq success-callback
                        (lambda (response)
                          (funcall callback
                                   (che-model-event-make
                                    'completed provider
                                    (plist-get options :model)
                                    "late-title" 1
                                    (list :result response)))))
                  'pending-title)))
       (che-session-title-request session 'kimi "k3-256k"))
     (che-session-set-name session "My durable name" 'manual)
     (funcall success-callback '(:content "Late model title"))
     (should (equal "My durable name" (che-session-name session)))
     (should (eq 'manual
                 (che-session-metadata-get session 'name-origin))))))

(ert-deftest che-session-title-skips-an-already-named-session ()
  "A deliberate name never spends a model request on automatic renaming."
  (che-test-with-temp-dir
   (let ((che-session-directory temp-dir)
         (session (che-test-silently
                   (che-session-create "Existing title" 'kimi)))
         called)
     (che-session-add-message
      session (che-session-title-test--user-message "Do some work"))
     (cl-letf (((symbol-function 'che-model-request-events)
                (lambda (&rest _) (setq called t))))
       (should-not (che-session-title-request session 'kimi "k3-256k")))
     (should-not called)
     (should (equal "Existing title" (che-session-name session))))))

(ert-deftest che-session-title-failure-is-bounded-and-retryable ()
  "Naming failure stays outside the task and stops after the configured cap."
  (che-test-with-temp-dir
   (let* ((che-session-directory temp-dir)
          (che-session-title-max-attempts 2)
          (session (che-test-silently (che-session-create nil 'kimi)))
          (calls 0))
     (che-session-add-message
      session (che-session-title-test--user-message "Name this later"))
     (cl-letf (((symbol-function 'che-model-request-events)
                (lambda (provider _messages callback options)
                  (setq calls (1+ calls))
                  (funcall callback
                           (che-model-event-make
                            'error provider
                            (plist-get options :model)
                            "failed-title" 1
                            '(:message "temporary failure")))
                  'failed-title)))
       (che-session-title-request session 'kimi "k3-256k")
       (che-session-title-request session 'kimi "k3-256k")
       (should-not (che-session-title-request session 'kimi "k3-256k")))
     (should (= calls 2))
     (should (che-session-anonymous-p session))
     (should (eq 'failed
                 (che-session-metadata-get session 'auto-title-state))))))

(ert-deftest che-session-title-stale-request-recovers-after-restart ()
  "A persisted in-flight marker cannot strand an anonymous session forever."
  (che-test-with-temp-dir
   (let* ((che-session-directory temp-dir)
          (session (che-test-silently (che-session-create nil 'kimi))))
     (che-session-add-message
      session (che-session-title-test--user-message "Recover naming"))
     (che-session-metadata-set session 'auto-title-state 'requesting)
     (che-session-metadata-set
      session 'auto-title-requested-at
      (- (float-time) (1+ che-session-title-timeout)))
     (should (che-session-title-needed-p session)))))

(ert-deftest che-session-title-future-request-marker-is-not-live-forever ()
  "A clock rollback treats the persisted request marker as stale."
  (che-test-with-temp-dir
   (let* ((che-session-directory temp-dir)
          (session (che-test-silently (che-session-create nil 'kimi))))
     (che-session-add-message
      session (che-session-title-test--user-message "Recover after clock drift"))
     (che-session-metadata-set session 'auto-title-state 'requesting)
     (che-session-metadata-set
      session 'auto-title-requested-at (+ (float-time) 60))
     (should (che-session-title-needed-p session)))))

(provide 'test-che-session-title)
;;; test-che-session-title.el ends here
