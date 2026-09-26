;;; test-che-work-platform-integration.el --- Cross-module work tests -*- lexical-binding: t -*-

(require 'ert)
(require 'test-helper)
(require 'che-mcp)
(require 'che-tool-caller)
(require 'che-work)

(ert-deftest che-integration-workflow-runs-discovered-mcp-tool-durably ()
  "Test workflow, MCP, tool-caller, approval, and session persistence together."
  (che-test-with-temp-dir
   (let* ((che-session-directory temp-dir)
          (che-tool-forge--registry (make-hash-table :test 'eq))
          (che-approval-noninteractive-policy 'approve)
          (che-tool-caller-current-session
           (che-session-create "Integrated workflow" 'kimi))
          (client (che-mcp-client-create :id "demo" :transport 'http)))
     (che-mcp--register-remote-tool
      client
      '((name . "echo")
        (description . "Echo a value")
        (inputSchema
         (type . "object")
         (properties (value (type . "string")))
         (required . ["value"]))
        (annotations (readOnlyHint . t))))
     (cl-letf (((symbol-function 'che-mcp-call-tool-async)
                (lambda (_client _name arguments success _error)
                  (funcall
                   success
                   `((jsonrpc . "2.0") (id . "1")
                     (result
                      (content . ,(cdr (assoc "value" arguments))))))
                  '(:cancel ignore))))
       (let* ((workflow
               (che-work-workflow-start
                "Remote workflow"
                (concat
                 "[{\"kind\":\"tool\",\"name\":\"mcp_demo_echo\","
                 "\"arguments\":{\"value\":\"integrated\"}}]")))
              (workflow-id (cdr (assoc 'id workflow)))
              (session-id
               (che-session-id che-tool-caller-current-session)))
         (should (equal (cdr (assoc 'status workflow)) "completed"))
         (should (string-match-p
                  "integrated"
                  (cdr (assoc 'result
                              (car (cdr (assoc 'results workflow)))))))
         (che-session-save che-tool-caller-current-session)
         (setq che-tool-caller-current-session
               (che-session-load session-id))
         (let ((reloaded
                (cl-find
                 workflow-id
                 (che-work-workflow-list)
                 :key (lambda (entry) (cdr (assoc 'id entry)))
                 :test #'equal)))
           (should (equal (cdr (assoc 'status reloaded))
                          "completed"))))))))

(ert-deftest che-integration-background-task-is-observable-and-session-scoped ()
  "A tool-started process completes by callback without crossing sessions."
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
          (owner (make-che-session :id "background-owner" :name "Owner"))
          (other (make-che-session :id "background-other" :name "Other"))
          finished tool-result tool-error observer-events)
     (che-work-register-tools)
     (let ((che-work-task-finished-hook
            (list (lambda (task)
                    (push (che-work-task-id task) finished)))))
       (let ((handle
              (che-tool-caller-execute-async
               '(:name "work_task_start"
                 :arguments (("command" . "sleep 0.05; printf integration-ok")))
               owner
               (lambda (event) (push event observer-events))
               (lambda (value) (setq tool-result value))
               (lambda (message) (setq tool-error message)))))
         (should handle)
         (should tool-result)
         (should-not tool-error))
       (let* ((summary (car (che-work-task-list)))
              (id (alist-get 'id summary))
              (task (gethash id che-work--tasks))
              (deadline (+ (float-time) 3)))
         (should id)
         (while (and (not (memq (che-work-task-status task)
                                '(succeeded failed cancelled)))
                     (< (float-time) deadline))
           (accept-process-output (che-work-task-process task) 0.05))
         (should (eq (che-work-task-status task) 'succeeded))
         (should (equal finished (list id)))
         (let ((che-tool-caller-current-session owner))
           (let ((output (che-work-task-output id)))
             (should (equal (alist-get 'status output) "succeeded"))
             (should (eq (alist-get 'terminal output) t))
             (should (equal (alist-get 'output output) "integration-ok"))))
         (let ((che-tool-caller-current-session other))
           (should-error (che-work-task-output id) :type 'error))
         (let* ((wire (che-session-wire-read "background-owner"))
                (kinds (mapcar (lambda (record) (alist-get 'kind record))
                               wire)))
           (should (equal kinds
                          '("permission-requested" "permission-resolved"
                            "task-started" "execution-started"
                            "execution-ended" "task-ended")))
           (should (cl-every
                    (lambda (record)
                      (equal id (alist-get 'task_id record)))
                    (seq-filter
                     (lambda (record)
                       (member (alist-get 'kind record)
                               '("task-started" "execution-started"
                                 "execution-ended" "task-ended")))
                     wire))))
         (should (seq-some
                  (lambda (event)
                    (eq (plist-get event :type) 'tool-result))
                  observer-events)))))))

(provide 'test-che-work-platform-integration)
;;; test-che-work-platform-integration.el ends here
