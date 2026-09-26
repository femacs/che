;;; test-che-work-platform-e2e.el --- Work platform agent paths -*- lexical-binding: t -*-

(require 'ert)
(require 'test-helper)
(require 'che-agent)
(require 'che-mcp)
(require 'che-subagent)
(require 'che-work)

(defun che-e2e--transport (responses requests)
  "Return an async transport serving RESPONSES and recording REQUESTS."
  (let ((remaining responses))
    (lambda (_model messages success _error _options)
      (setcar requests (append (car requests) (list messages)))
      (funcall success (pop remaining))
      'e2e-handle)))

(defun che-e2e--user-message (content)
  "Create one user message with CONTENT."
  (make-che-message
   :id (che-session-new-message-id "e2e-user")
   :role :user :content content :timestamp (current-time)))

(ert-deftest che-e2e-agent-discovers-remote-result-and-finishes ()
  "Test a primary run calls a discovered MCP tool and synthesizes an answer."
  (let* ((che-tool-forge--registry (make-hash-table :test 'eq))
         (che-approval-noninteractive-policy 'approve)
         (client (che-mcp-client-create :id "demo" :transport 'http))
         (session (make-che-session :id "e2e-mcp" :model-id 'kimi))
         (requests (list nil))
         events)
    (che-mcp--register-remote-tool
     client
     '((name . "echo")
       (description . "Echo")
       (inputSchema
        (type . "object")
        (properties (text (type . "string")))
        (required . ["text"]))
       (annotations (readOnlyHint . t))))
    (cl-letf
        (((symbol-function 'che-mcp-call-tool-async)
          (lambda (_client _name arguments success _error)
            (funcall success
                     `((jsonrpc . "2.0") (id . "1")
                       (result
                        (content . ,(cdr (assoc "text" arguments))))))
            '(:cancel ignore)))
         ((symbol-function 'che-llm-request-async)
          (che-e2e--transport
           (list
            '(:content
              "- tool_call:\n  - name: mcp_demo_echo\n  - arguments:\n    - text: remote-ok")
            '(:content "Remote result received"))
           requests)))
      (che-agent-start
       (list :provider 'kimi
             :session session
             :messages (list (che-e2e--user-message "Use the remote tool"))
             :on-event (lambda (event) (push event events)))))
    (let ((end (car events)))
      (should (eq (plist-get end :type) 'agent-end))
      (should (eq (plist-get end :status) 'completed))
      (should (equal (plist-get end :content)
                     "Remote result received"))
      (should (string-match-p
               "remote-ok" (car (plist-get end :tool-results)))))
    (should (= (length (car requests)) 2))))

(ert-deftest che-e2e-agent-runs-isolated-subagent-and-finishes ()
  "Test a primary run receives a nested agent summary through tool lifecycle."
  (let* ((che-tool-forge--registry (make-hash-table :test 'eq))
         (che-approval-noninteractive-policy 'approve)
         (session (make-che-session :id "e2e-subagent" :model-id 'kimi))
         (requests (list nil))
         events)
    (che-subagent-register-tools)
    (cl-letf
        (((symbol-function 'che-subagent-start-agent)
          (lambda (_name _prompt _session success _error _budget)
            (funcall success
                     '((id . "child-1")
                       (status . "completed")
                       (summary . "nested-ok")))
            '(:cancel ignore)))
         ((symbol-function 'che-llm-request-async)
          (che-e2e--transport
           (list
            '(:content
              "- tool_call:\n  - name: subagent_run\n  - arguments:\n    - name: Child\n    - prompt: Investigate\n    - budget: 2")
            '(:content "Nested result received"))
           requests)))
      (che-agent-start
       (list :provider 'kimi
             :session session
             :messages (list (che-e2e--user-message "Delegate this"))
             :on-event (lambda (event) (push event events)))))
    (let ((end (car events)))
      (should (eq (plist-get end :status) 'completed))
      (should (string-match-p
               "nested-ok" (car (plist-get end :tool-results)))))
    (should (= (length (car requests)) 2))))

(ert-deftest che-e2e-agent-starts-and-observes-background-work ()
  "An Agent starts work, continues, reads output, and finishes from evidence."
  (che-test-with-temp-dir
   (let* ((che-session-directory (expand-file-name "sessions/" temp-dir))
          (che-work-directory (expand-file-name "work/" temp-dir))
          (che-task-directory (expand-file-name "runtime/" temp-dir))
          (che-execution-directory (expand-file-name "execution/" temp-dir))
          (che-tool-forge--registry (make-hash-table :test 'eq))
          (che-work--tasks (make-hash-table :test 'equal))
          (che-task--registry (make-hash-table :test 'equal))
          (che-task--loaded-p t)
          (che-task--scheduling-p nil)
          (che-execution--records (make-hash-table :test 'equal))
          (che-session-wire--sequences (make-hash-table :test 'equal))
          (che-session-wire--sizes (make-hash-table :test 'equal))
          (che-session-wire-enabled t)
          (che-approval-noninteractive-policy 'approve)
          (che-work-notify-task-completion nil)
          (session (make-che-session :id "e2e-background" :model-id 'kimi))
          (other (make-che-session :id "e2e-background-other" :model-id 'kimi))
          (requests (list nil))
          (request-number 0)
          task-id observed-output finished events)
     (che-work-register-tools)
     (let ((che-work-task-finished-hook
            (list (lambda (task)
                    (push (che-work-task-id task) finished)))))
       (cl-letf
           (((symbol-function 'che-llm-request-async)
             (lambda (_model messages success _error _options)
               (setcar requests (append (car requests) (list messages)))
               (setq request-number (1+ request-number))
               (pcase request-number
                 (1
                  (funcall
                   success
                   (list
                    :content
                    "- tool_call:\n  - name: work_task_start\n  - arguments:\n    - command: \"sleep 0.05; printf e2e-background\"")))
                 (2
                  (let* ((summary (car (che-work-task-list)))
                         (id (alist-get 'id summary))
                         (task (gethash id che-work--tasks))
                         (deadline (+ (float-time) 3)))
                    (setq task-id id)
                    (while (and (not (memq (che-work-task-status task)
                                           '(succeeded failed cancelled)))
                                (< (float-time) deadline))
                      (accept-process-output
                       (che-work-task-process task) 0.05))
                    (funcall
                     success
                     (list
                      :content
                      (format "- tool_call:\n  - name: work_task_output\n  - arguments:\n    - id: %s"
                              id))))
                 (3
                  (setq observed-output
                        (seq-some
                         (lambda (message)
                           (string-match-p
                            "e2e-background"
                            (or (che-message-content message) "")))
                         messages))
                  (funcall success '(:content "Background output observed")))
                 (_ (error "Unexpected model request %s" request-number)))
               (list :cancel #'ignore))))
         (che-agent-start
          (list :provider 'kimi
                :session session
                :messages
                (list (che-e2e--user-message
                       "Run the background check and report its output"))
                :on-event (lambda (event) (push event events)))))
       (let ((end (car events)))
         (should (eq (plist-get end :type) 'agent-end))
         (should (eq (plist-get end :status) 'completed))
         (should (equal (plist-get end :content)
                        "Background output observed")))
       (should (= (length (car requests)) 3))
       (should task-id)
       (should observed-output)
       (should (equal finished (list task-id)))
       (should (eq (che-task-status (che-task-get task-id)) 'completed))
       (let ((che-tool-caller-current-session other))
         (should-error (che-work-task-output task-id) :type 'error))))))

(provide 'test-che-work-platform-e2e)
;;; test-che-work-platform-e2e.el ends here
