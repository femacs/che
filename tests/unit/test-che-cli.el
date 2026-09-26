;;; test-che-cli.el --- Tests for the chat command -*- lexical-binding: t -*-

;; Copyright (C) 2026 che contributors

;;; Commentary:

;; The command parser and session resume path, without a network call.

;;; Code:

(require 'ert)
(require 'che-cli)

(defun test-che-cli--session (name content)
  "Create a named session whose only user message is CONTENT."
  (let ((session (che-session-create name 'kimi "test-model")))
    (che-session-add-message
     session
     (make-che-message
      :id (che-session-new-message-id)
      :role :user
      :content content
      :timestamp (current-time)))
    session))

(ert-deftest che-cli-parses-resume-and-prompt ()
  (let ((parsed (che-cli-parse '("--resume" "abc" "--model" "deepseek/flash"
                                  "hello" "there"))))
    (should (equal (plist-get parsed :resume) "abc"))
    (should-not (plist-get parsed :continue))
    (should (equal (plist-get parsed :model) "deepseek/flash"))
    (should (equal (plist-get parsed :prompt) "hello there"))))

(ert-deftest che-cli-bare-resume-means-latest ()
  (let ((parsed (che-cli-parse '("--resume" "--model" "kimi/x" "next" "word"))))
    (should (plist-get parsed :continue))
    (should-not (plist-get parsed :resume))
    (should (equal (plist-get parsed :prompt) "next word"))))

(ert-deftest che-cli-rejects-continue-with-resume ()
  (should-error (che-cli-parse '("--continue" "--resume" "abc" "hi"))))

(ert-deftest che-cli-resumes-by-name-and-continue ()
  (let ((che-session-directory (make-temp-file "che-cli-" t)))
    (unwind-protect
        (let* ((older (test-che-cli--session "older" "first"))
               (newer (test-che-cli--session "notes" "second"))
               (by-name (che-cli--resolve-session
                         (che-cli-parse '("--resume" "notes" "again"))))
               (latest (che-cli--resolve-session
                        (che-cli-parse '("--continue" "again")))))
          (should (equal (che-session-id by-name) (che-session-id newer)))
          (should (equal (che-session-id latest) (che-session-id newer)))
          (should (equal (che-session-id older)
                         (che-session-id older))))
      (delete-directory che-session-directory t))))

(ert-deftest che-cli-run-prints-reply-and-keeps-the-turn ()
  (let ((che-session-directory (make-temp-file "che-cli-" t)))
    (unwind-protect
        (cl-letf (((symbol-function 'che-agent-start)
                   (lambda (config)
                     (let ((session (plist-get config :session)))
                       (funcall (plist-get config :on-event)
                                (list :type 'message-appended
                                      :message
                                      (make-che-message
                                       :id (che-session-new-message-id)
                                       :role :assistant
                                       :content "saved reply"
                                       :timestamp (current-time))))
                       (funcall (plist-get config :on-event)
                                (list :type 'agent-end
                                      :status 'completed
                                      :content "saved reply"))
                       (should (eq (plist-get config :transport) 'sync))
                       session)))
                  ((symbol-function 'che-ui--prepare-messages-with-tools)
                   (lambda (messages) messages)))
          (let ((printed
                 (with-output-to-string
                   (should (eq 0 (che-cli-run
                                  (che-cli-parse '("--name" "cli-test"
                                                    "say something"))))))))
            (should (string-match-p "saved reply" printed))
            (let* ((resumed (che-cli--resolve-session
                             (che-cli-parse '("--resume" "cli-test" "next"))))
                   (roles (mapcar #'che-message-role
                                  (che-session-messages resumed))))
              (should (equal roles '(:user :assistant))))))
      (delete-directory che-session-directory t))))

(ert-deftest che-cli-waits-for-a-late-reply ()
  (let ((che-session-directory (make-temp-file "che-cli-" t)))
    (unwind-protect
        (cl-letf (((symbol-function 'che-agent-start)
                   (lambda (config)
                     (run-at-time
                      0.05 nil
                      (lambda ()
                        (funcall (plist-get config :on-event)
                                 (list :type 'agent-end
                                       :status 'completed
                                       :content "late reply"))))))
                  ((symbol-function 'che-ui--prepare-messages-with-tools)
                   (lambda (messages) messages)))
          (let ((printed
                 (with-output-to-string
                   (should (eq 0 (che-cli-run
                                  (che-cli-parse '("wait"))))))))
            (should (string-match-p "late reply" printed))))
      (delete-directory che-session-directory t))))

(provide 'test-che-cli)
;;; test-che-cli.el ends here
