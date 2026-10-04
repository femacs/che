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

(defun che-session-title-test--settle (session)
  "Await this fixture's owned writes while transport stubs stay bound."
  (let ((store (che-session-storage session)))
    (che-test-store-wait (lambda () (= 0 (che-session-store-pending store))))
    (should-not (che-session-store-frozen-p store))))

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
       (should (che-session-store-handle-p
                (che-session-title-request
                 session 'deepseek "deepseek-flash"
                 (lambda (title) (setq callback-title title)))))
       (should-not request-provider)
       (should-not callback-title)
       (should (che-session-anonymous-p session))
       (should-not (che-session-title-request session 'deepseek "deepseek-flash"))
       (che-session-title-test--settle session))
     (should (eq request-provider 'deepseek))
     (should (equal (plist-get request-options :model)
                    "deepseek-flash"))
     (should (eq (plist-get request-options :connection-session) session))
     (should (eq (plist-get request-options :purpose) 'session-title))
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
       (che-session-title-request session 'kimi "k3-256k")
       (che-session-title-test--settle session))
     (che-session-set-name session "My durable name" 'manual)
     (should (che-session-anonymous-p session))
     (funcall success-callback '(:content "Late model title"))
     (che-session-title-test--settle session)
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
       (che-session-title-test--settle session)
       (che-session-title-request session 'kimi "k3-256k")
       (che-session-title-test--settle session)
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

(ert-deftest che-session-title-state-preserves-journal-prefix-and-restart ()
  "Async naming retains existing bytes and restores each durable outcome."
  (dolist (outcome '(title empty error))
    (che-test-with-temp-dir
     (let* ((che-session-directory temp-dir)
            (session (che-test-silently (che-session-create nil 'kimi)))
            (messages nil) callback
            (file (che-session--file-name (che-session-id session)))
            prefix requesting-prefix)
       (che-session-add-message
        session (che-session-title-test--user-message "Recover title state"))
       (setq messages (che-session-messages session))
       ;; Establish the owned journal before testing append-only naming.
       ;; Legacy cold adoption is a separate cutover requirement.
       (che-session-save-async session)
       (che-session-title-test--settle session)
       ;; Retain an older state row too; a full rewrite would discard it.
       (che-session-save-state-async session)
       (che-session-title-test--settle session)
       (setq prefix (with-temp-buffer (insert-file-contents-literally file)
                                     (buffer-string)))
       (cl-letf (((symbol-function 'che-model-request-events)
                  (lambda (_provider _messages handler _options)
                    (setq callback handler) 'pending-title)))
         (should (che-session-store-handle-p
                  (che-session-title-request session 'kimi "k3-256k")))
         (should-not callback)
         (che-session-title-test--settle session))
       (setq requesting-prefix
             (with-temp-buffer (insert-file-contents-literally file) (buffer-string)))
       (should (string-prefix-p prefix requesting-prefix))
       (let ((restored (che-session-load (che-session-id session))))
         (should (eq 'requesting (che-session-title--state restored)))
         (should (= 1 (che-session-title--attempts restored)))
         (should (numberp (che-session-metadata-get restored 'auto-title-requested-at)))
         (should-not (che-session-title-needed-p restored)))
       (funcall callback
                (che-model-event-make
                 (if (eq outcome 'error) 'error 'completed)
                 'kimi "k3-256k" "title-state" 1
                 (if (eq outcome 'error) '(:message "failed")
                   (list :result (list :content (if (eq outcome 'title) "Named" " "))))))
       (che-session-title-test--settle session)
       (should (eq messages (che-session-messages session)))
       (should (string-prefix-p
                requesting-prefix
                (with-temp-buffer (insert-file-contents-literally file) (buffer-string))))
       (let ((restored (che-session-load (che-session-id session))))
         (should (= 1 (che-session-title--attempts restored)))
         (should-not (che-session-metadata-get restored 'auto-title-requested-at))
         (should (eq (if (eq outcome 'title) 'complete 'failed)
                     (che-session-title--state restored)))
         (if (eq outcome 'title)
             (progn (should (equal "Named" (che-session-name restored)))
                    (should-not (che-session-title-needed-p restored)))
           (should (che-session-title-needed-p restored)))
         (should (= 1 (length (che-session-messages restored)))))))))

(ert-deftest che-session-title-marker-failure-never-dispatches ()
  "A failed request marker spends no model request and publishes no title."
  (che-test-with-temp-dir
   (let* ((che-session-directory temp-dir)
          (che-session-writer--worker-file
           (che-test-writer-wrapper
            temp-dir
            '(advice-add 'che-session-writer-worker--atomic :before
              (lambda (file _bytes)
                (when (string-suffix-p ".jsonl" file)
                  (error "fixture title marker failure"))))))
          (session (che-session-create nil 'kimi))
          (calls 0) (callbacks 0))
     (che-session-add-message session (che-session-title-test--user-message "Title"))
     (cl-letf (((symbol-function 'che-model-request-events)
                (lambda (&rest _) (cl-incf calls))))
       (let ((handle (che-session-title-request
                      session 'kimi "k3-256k" (lambda (_) (cl-incf callbacks)))))
         (che-test-store-wait (lambda () (che-session-store-handle-done-p handle)))
         (should-not (che-session-store-handle-committed-p handle))))
     (should (zerop calls))
     (should (zerop callbacks))
     (should (che-session-anonymous-p session))
     (should (= 0 (che-session-title--attempts session))))))

(ert-deftest che-session-title-queued-manual-name-prevents-dispatch ()
  "A manual intent queued before request ACK prevents the auxiliary request."
  (che-test-with-temp-dir
   (let* ((che-session-directory temp-dir)
          (session (che-session-create nil 'kimi)) (calls 0))
     (che-session-add-message session (che-session-title-test--user-message "Title"))
     (cl-letf (((symbol-function 'che-model-request-events)
                (lambda (&rest _) (cl-incf calls))))
       (che-session-title-request session 'kimi "k3-256k")
       (che-session-set-name session "Human title" 'manual)
       (should (che-session-anonymous-p session))
       (should-not (che-session-title-needed-p session))
       (che-session-title-test--settle session))
     (should (zerop calls))
     (should (equal "Human title" (che-session-name session))))))

(ert-deftest che-session-title-duplicate-response-publishes-once ()
  "Repeated terminal transport events cannot create additional writes."
  (che-test-with-temp-dir
   (let* ((che-session-directory temp-dir)
          (session (che-session-create nil 'kimi)) callback (calls 0))
     (che-session-add-message session (che-session-title-test--user-message "Title"))
     (cl-letf (((symbol-function 'che-model-request-events)
                (lambda (_provider _messages handler _options)
                  (setq callback handler) 'transport)))
       (che-session-title-request session 'kimi "k3-256k" (lambda (_) (cl-incf calls)))
       (che-session-title-test--settle session))
     (let ((event (che-model-event-make
                   'completed 'kimi "k3-256k" "duplicate" 1
                   '(:result (:content "One title")))))
       (funcall callback event)
       (funcall callback event)
       (should (zerop calls))
       (should (che-session-anonymous-p session))
       (che-session-title-test--settle session)
       (should (= 1 calls))
       (let ((revision (che-session-committed-revision session)))
         (funcall callback event)
         (should (= revision (che-session-committed-revision session)))))
     (should (equal "One title" (che-session-name session))))))

(ert-deftest che-session-title-name-write-failure-never-notifies-success ()
  "A response with a failed name append cannot claim successful naming."
  (che-test-with-temp-dir
   (let* ((che-session-directory temp-dir)
          (che-session-writer--worker-file
           (che-test-writer-wrapper
            temp-dir
            '(advice-add 'write-region :before
              (lambda (start _end file &rest _args)
                (when (and (stringp start) (stringp file)
                           (string-suffix-p ".jsonl" file)
                           (string-match-p "Rejected title" start))
                  (error "fixture title name failure"))))))
          (session (che-session-create nil 'kimi)) callback (calls 0))
     (che-session-add-message session (che-session-title-test--user-message "Title"))
     (cl-letf (((symbol-function 'che-model-request-events)
                (lambda (_provider _messages handler _options)
                  (setq callback handler) 'transport)))
       (che-session-title-request session 'kimi "k3-256k" (lambda (_) (cl-incf calls)))
       (che-session-title-test--settle session))
     (funcall callback (che-model-event-make
                        'completed 'kimi "k3-256k" "failed-name" 1
                        '(:result (:content "Rejected title"))))
     (let ((store (che-session-storage session)))
       (che-test-store-wait (lambda () (= 0 (che-session-store-pending store))))
       (should (che-session-store-frozen-p store)))
     (should (zerop calls))
     (should (che-session-anonymous-p session))
     (should (eq 'requesting (che-session-title--state session))))))

(ert-deftest che-session-title-old-attempt-cannot-settle-new-request ()
  "An obsolete callback cannot rename or fail a newer bounded attempt."
  (che-test-with-temp-dir
   (let* ((che-session-directory temp-dir)
          (session (che-session-create nil 'kimi)) handlers (calls 0))
     (che-session-add-message session (che-session-title-test--user-message "Title"))
     (cl-letf (((symbol-function 'che-model-request-events)
                (lambda (_provider _messages handler _options)
                  (setq handlers (append handlers (list handler))) 'transport)))
       (che-session-title-request session 'kimi "k3-256k" (lambda (_) (cl-incf calls)))
       (che-session-title-test--settle session)
       (che-session-set-metadata-async
        session 'auto-title-requested-at (- (float-time) 60))
       (che-session-title-test--settle session)
       (che-session-title-request session 'kimi "k3-256k" (lambda (_) (cl-incf calls)))
       (che-session-title-test--settle session))
     (should (= 2 (length handlers)))
     (let ((revision (che-session-committed-revision session)))
       (funcall (car handlers) (che-model-event-make
                               'completed 'kimi "k3-256k" "old" 1
                               '(:result (:content "Obsolete"))))
       (should (= revision (che-session-committed-revision session)))
       (should (che-session-anonymous-p session)))
     (funcall (cadr handlers) (che-model-event-make
                              'completed 'kimi "k3-256k" "new" 1
                              '(:result (:content "Current"))))
     (che-session-title-test--settle session)
     (should (= 1 calls))
     (should (equal "Current" (che-session-name session))))))

(ert-deftest che-session-title-response-awaits-owned-publication-settlement ()
  "A title arriving during another publication resumes on ACK, without polling."
  (che-test-with-temp-dir
   (let* ((che-session-directory temp-dir)
          (session (che-session-create nil 'kimi)) callback resume (calls 0))
     (che-session-add-message session (che-session-title-test--user-message "Title"))
     (cl-letf (((symbol-function 'che-model-request-events)
                (lambda (_provider _messages handler _options)
                  (setq callback handler) 'transport)))
       (che-session-title-request session 'kimi "k3-256k" (lambda (_) (cl-incf calls)))
       (che-session-title-test--settle session))
     ;; Hold only the live-owner comparison; the sealed-byte verifier still runs.
     (cl-letf (((symbol-function 'che-session-publication-check-create)
                (lambda (&rest _)
                  (lambda (_value _handle done)
                    (setq resume (lambda () (funcall done 'verified))) nil))))
       (che-session-set-metadata-async session 'fixture-owner-state "Owned")
       (che-test-store-wait (lambda () resume))
       (funcall callback (che-model-event-make
                          'completed 'kimi "k3-256k" "during-publication" 1
                          '(:result (:content "After ACK"))))
       (should (zerop calls))
       (should (che-session-anonymous-p session))
       (funcall resume))
     (che-session-title-test--settle session)
     (should (= 1 calls))
     (should (equal "After ACK" (che-session-name session)))
     (should (equal "Owned" (che-session-metadata-get session 'fixture-owner-state))))))

(provide 'test-che-session-title)
;;; test-che-session-title.el ends here
