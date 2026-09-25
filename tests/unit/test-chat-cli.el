;;; test-chat-cli.el --- Tests for the chat command -*- lexical-binding: t -*-

;; Copyright (C) 2026 chat.el contributors

;;; Commentary:

;; The command parser and session resume path, without a network call.

;;; Code:

(require 'ert)
(require 'chat-cli)

(defun test-chat-cli--session (name content)
  "Create a named session whose only user message is CONTENT."
  (let ((session (chat-session-create name 'kimi "test-model")))
    (chat-session-add-message
     session
     (make-chat-message
      :id (chat-session-new-message-id)
      :role :user
      :content content
      :timestamp (current-time)))
    session))

(ert-deftest chat-cli-parses-resume-and-prompt ()
  (let ((parsed (chat-cli-parse '("--resume" "abc" "--model" "deepseek/flash"
                                  "hello" "there"))))
    (should (equal (plist-get parsed :resume) "abc"))
    (should-not (plist-get parsed :continue))
    (should (equal (plist-get parsed :model) "deepseek/flash"))
    (should (equal (plist-get parsed :prompt) "hello there"))))

(ert-deftest chat-cli-bare-resume-means-latest ()
  (let ((parsed (chat-cli-parse '("--resume" "--model" "kimi/x" "next" "word"))))
    (should (plist-get parsed :continue))
    (should-not (plist-get parsed :resume))
    (should (equal (plist-get parsed :prompt) "next word"))))

(ert-deftest chat-cli-rejects-continue-with-resume ()
  (should-error (chat-cli-parse '("--continue" "--resume" "abc" "hi"))))

(ert-deftest chat-cli-resumes-by-name-and-continue ()
  (let ((chat-session-directory (make-temp-file "chat-cli-" t)))
    (unwind-protect
        (let* ((older (test-chat-cli--session "older" "first"))
               (newer (test-chat-cli--session "notes" "second"))
               (by-name (chat-cli--resolve-session
                         (chat-cli-parse '("--resume" "notes" "again"))))
               (latest (chat-cli--resolve-session
                        (chat-cli-parse '("--continue" "again")))))
          (should (equal (chat-session-id by-name) (chat-session-id newer)))
          (should (equal (chat-session-id latest) (chat-session-id newer)))
          (should (equal (chat-session-id older)
                         (chat-session-id older))))
      (delete-directory chat-session-directory t))))

(ert-deftest chat-cli-run-prints-reply-and-keeps-the-turn ()
  (let ((chat-session-directory (make-temp-file "chat-cli-" t)))
    (unwind-protect
        (cl-letf (((symbol-function 'chat-agent-start)
                   (lambda (config)
                     (let ((session (plist-get config :session)))
                       (funcall (plist-get config :on-event)
                                (list :type 'message-appended
                                      :message
                                      (make-chat-message
                                       :id (chat-session-new-message-id)
                                       :role :assistant
                                       :content "saved reply"
                                       :timestamp (current-time))))
                       (funcall (plist-get config :on-event)
                                (list :type 'agent-end
                                      :status 'completed
                                      :content "saved reply"))
                       (should (eq (plist-get config :transport) 'sync))
                       session)))
                  ((symbol-function 'chat-ui--prepare-messages-with-tools)
                   (lambda (messages) messages)))
          (let ((printed
                 (with-output-to-string
                   (should (eq 0 (chat-cli-run
                                  (chat-cli-parse '("--name" "cli-test"
                                                    "say something"))))))))
            (should (string-match-p "saved reply" printed))
            (let* ((resumed (chat-cli--resolve-session
                             (chat-cli-parse '("--resume" "cli-test" "next"))))
                   (roles (mapcar #'chat-message-role
                                  (chat-session-messages resumed))))
              (should (equal roles '(:user :assistant))))))
      (delete-directory chat-session-directory t))))

(ert-deftest chat-cli-waits-for-a-late-reply ()
  (let ((chat-session-directory (make-temp-file "chat-cli-" t)))
    (unwind-protect
        (cl-letf (((symbol-function 'chat-agent-start)
                   (lambda (config)
                     (run-at-time
                      0.05 nil
                      (lambda ()
                        (funcall (plist-get config :on-event)
                                 (list :type 'agent-end
                                       :status 'completed
                                       :content "late reply"))))))
                  ((symbol-function 'chat-ui--prepare-messages-with-tools)
                   (lambda (messages) messages)))
          (let ((printed
                 (with-output-to-string
                   (should (eq 0 (chat-cli-run
                                  (chat-cli-parse '("wait"))))))))
            (should (string-match-p "late reply" printed))))
      (delete-directory chat-session-directory t))))

(provide 'test-chat-cli)
;;; test-chat-cli.el ends here
