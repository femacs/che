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
  (let ((che-session-directory (make-temp-file "che-cli-" t))
        (che-ui-request-timeout 19)
        (che-ui-tool-followup-timeout 29))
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
                       (should (= 19 (plist-get
                                      (plist-get config :request-options)
                                      :timeout)))
                       (should (= 29 (plist-get
                                      (plist-get config :followup-request-options)
                                      :timeout)))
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

(ert-deftest che-cli-tool-evidence-survives-session-resume ()
  "Untracked CLI tool results expose durable, Session-scoped Plan evidence."
  (che-test-with-temp-dir
   (let* ((default-directory temp-dir)
          (che-session-auto-save t)
          (che-tool-forge--registry (make-hash-table :test 'eq))
          (session (che-session-create "CLI evidence" 'kimi-code))
          (responses
           (list '(:content "- tool_call:\n  - name: cli-evidence-echo\n  - arguments:\n    - input: observed")
                 '(:content "done")))
          (requests nil))
     (che-test-register-tool
      (make-che-forged-tool
       :id 'cli-evidence-echo :name "CLI evidence echo"
       :description "Return an observation" :language 'elisp
       :parameters '((:name "input" :type "string" :required t))
       :compiled-function (lambda (input) (concat "echo:" input))
       :is-active t :usage-count 0))
     (che-cli--record-user session "Inspect once")
     (cl-letf (((symbol-function 'che-ui--prepare-messages-with-tools)
                #'identity)
               ((symbol-function 'che-llm-request-async)
                (lambda (_provider messages success _error _options)
                  (push messages requests)
                  (funcall success (pop responses)))))
       (should (eq 'completed
                   (plist-get (che-cli--run-agent session) :status))))
     (should (= 2 (length requests)))
     (let* ((loaded (che-session-load (che-session-id session)))
            (tool-message
             (seq-find (lambda (message) (eq :tool (che-message-role message)))
                       (che-session-messages loaded)))
            (text (and tool-message (che-message-text tool-message))))
       (should (stringp text))
       (should (string-match
                "\\`Evidence ID: \\([^[:space:]]+\\)\nProgress call ID: [^\n]+\necho:observed\\'"
                text))
       (let* ((id (match-string 1 text))
              (record (seq-find
                       (lambda (entry) (equal id (alist-get 'event_id entry)))
                       (che-session-wire-read-all (che-session-id loaded))))
              (plan (che-work-plan-create
                     loaded "Close observed work"
                     '(((id . "inspect") (title . "Inspect")
                        (acceptance . "A saved tool observation is available")))))
              (other (make-che-session :id "foreign-cli-session")))
         (should record)
         (should (equal "post-tool" (alist-get 'kind record)))
         (should-not (alist-get 'agent_task_id record))
         (should-not (che-work-plan-task-id plan))
         (should (che-work-plan-evidence-known-p loaded nil id))
         (should-not (che-work-plan-evidence-known-p other nil id))
         (setq plan (che-work-plan-transition-item
                     loaded (che-work-plan-id plan) (che-work-plan-revision plan)
                     "inspect" 'in-progress))
         (setq plan (che-work-plan-transition-item
                     loaded (che-work-plan-id plan) (che-work-plan-revision plan)
                     "inspect" 'completed :evidence (list id)))
         (should (eq 'completed (che-work-plan-status plan)))
         (should (equal (list id)
                        (che-work-plan-item-evidence
                         (car (che-work-plan-items plan))))))))))

(provide 'test-che-cli)
;;; test-che-cli.el ends here
