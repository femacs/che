;;; test-chat-representative-session.el --- Composed acceptance tests -*- lexical-binding: t; -*-

(require 'ert)
(require 'seq)
(require 'subr-x)
(require 'test-helper)
(require 'chat-agent)
(require 'chat-approval-guard)
(require 'chat-capability-packs)
(require 'chat-files)
(require 'chat-model-event)
(require 'chat-tool-workspace)
(require 'chat-work)
(require 'chat-work-plan)
(require 'chat-workspace)

(let ((previous (getenv "CHAT_REPRESENTATIVE_LIBRARY_ONLY")))
  (unwind-protect
      (progn
        (setenv "CHAT_REPRESENTATIVE_LIBRARY_ONLY" "1")
        (load (expand-file-name "../live/run-representative-session.el"
                                (file-name-directory load-file-name))
              nil t))
    (setenv "CHAT_REPRESENTATIVE_LIBRARY_ONLY" previous)))

(defun chat-representative-session-test--tool-response (id name arguments)
  "Return one native tool response for ID, NAME and ARGUMENTS."
  (list :content ""
        :tool-calls
        (list (list :id id :name name :arguments arguments))))

(defun chat-representative-session-test--evidence-id (messages)
  "Return the newest Evidence ID visible in tool MESSAGES."
  (seq-some
   (lambda (message)
     (let ((content (and (eq :tool (chat-message-role message))
                         (chat-message-content message))))
       (when (and content
                  (string-match "Evidence ID: \\([^\n]+\\)" content))
         (match-string 1 content))))
   (reverse messages)))

(defun chat-representative-session-test--durable-session ()
  "Return the representative Session through its durable public store."
  (or (car (chat-session-list))
      (error "Representative session was not persisted")))

(defun chat-representative-session-test--model-event
    (type provider model request-id sequence &optional payload)
  "Build one normalized model event for the deterministic transport."
  (chat-model-event-make type provider model request-id sequence payload))

(ert-deftest chat-representative-session-rejects-inexact-qualification-models ()
  "Qualification cannot silently use an alias or a more expensive model."
  (should-error
   (chat-representative-session--validate-model 'kimi-code "k3"))
  (should-error
   (chat-representative-session--validate-model
    'deepseek "deepseek-v4-pro-0813"))
  (should-error
   (chat-representative-session--validate-model 'unknown "k3-256k"))
  (should (equal "k3-256k"
                 (chat-representative-session--validate-model
                  'kimi-code "k3-256k"))))

(ert-deftest chat-representative-session-maps-safe-results-to-exit-codes ()
  "A structured failure cannot look successful to a batch caller."
  (should (= 0 (chat-representative-session--result-exit-code
                '((status . "ready")))))
  (should (= 0 (chat-representative-session--result-exit-code
                '((status . "passed")))))
  (should (= 1 (chat-representative-session--result-exit-code
                '((status . "failed")))))
  (should (= 1 (chat-representative-session--result-exit-code
                '((status . "error"))))))

(ert-deftest chat-representative-session-wire-accepts-recoverable-tool-errors ()
  "Prepared failures remain complete calls without fake start events."
  (let ((calls '((:id "ok-1" :name "files_read")
                 (:id "bad-1" :name "vcs_workspace")))
        (records
         '(((kind . "pre-tool")
            (payload . ((tool_call_id . "ok-1"))))
           ((kind . "post-tool")
            (payload . ((tool_call_id . "ok-1"))))
           ((kind . "pre-tool")
            (payload . ((tool_call_id . "bad-1"))))
           ((kind . "post-tool")
            (payload . ((tool_call_id . "bad-1"))))
           ((kind . "tool-event")
            (payload . ((tool_event . "tool-call") (call_id . "ok-1"))))
           ((kind . "tool-event")
            (payload . ((tool_event . "tool-result") (call_id . "ok-1"))))
           ((kind . "tool-event")
            (payload . ((tool_event . "tool-error") (call_id . "bad-1")))))))
    (cl-letf (((symbol-function 'chat-session-wire-read)
               (lambda (_session-id) records)))
      (let ((analysis
             (chat-representative-session--wire-analysis "session-1" calls)))
        (should (eq t (alist-get 'passed analysis)))
        (should (= 2 (alist-get 'lifecycleCallIds analysis)))
        (should (= 2 (alist-get 'terminalCallIds analysis)))
        (should (= 1 (alist-get 'observerCallIds analysis)))))))

(ert-deftest chat-representative-session-failure-cleans-isolated-runtime ()
  "A failed record returns through the cleanup boundary before process exit."
  (chat-test-with-temp-dir
   (let ((process-environment (copy-sequence process-environment))
         (record '((status . "failed")))
         runtime)
     (setenv "CHAT_CAMPAIGN_RUNTIME_HOME" nil)
     (should
      (equal
       record
       (chat-representative-session--call-with-isolated-runtime
        (lambda (path)
          (setq runtime path)
          (chat-representative-session--finish
           record (expand-file-name "result.json" temp-dir))))))
     (should runtime)
     (should-not (file-exists-p runtime)))))

(ert-deftest chat-representative-session-refuses-preloaded-product-storage ()
  "A live runner must not inherit storage paths initialized before isolation."
  (let ((chat-representative-session--product-features '(subr-x)))
    (should-error
     (chat-representative-session--assert-product-unloaded))))

(ert-deftest chat-representative-session-redacts-provider-failure-content ()
  "Persisted failure evidence keeps a class and digest, not raw text."
  (let* ((reason (concat "You've reached your monthly usage limit. "
                         "secret provider response"))
         (detail (chat-representative-session--failure-detail reason))
         (encoded (json-encode detail)))
    (should (equal "provider-quota-exhausted" (alist-get 'code detail)))
    (should (= 64 (length (alist-get 'digest detail))))
    (should-not (string-match-p "secret provider response" encoded))))

(ert-deftest chat-representative-session-accepts-semantic-file-tool-alternatives ()
  "Qualification accepts supported read and mutation strategies by effect."
  (let* ((calls
          '((:id "read-source" :name "files_read_lines"
             :arguments (("path" . "/private/source/sample.js")))
            (:id "read-test" :name "files_read_lines"
             :arguments (("path" . "/private/source/verify.js")))
            (:id "edit-source" :name "apply_patch"
             :arguments (("patch" . "secret-patch-content")))))
         (analysis
          (chat-representative-session--file-activity-analysis calls))
         (encoded (json-encode analysis)))
    (should (eq t (alist-get 'passed analysis)))
    (should (= 2 (alist-get 'readCount analysis)))
    (should (= 1 (alist-get 'mutationCount analysis)))
    (should (equal ["files_read_lines"] (alist-get 'readTools analysis)))
    (should (equal ["apply_patch"] (alist-get 'mutationTools analysis)))
    (should-not (string-match-p "secret-patch-content" encoded))
    (should-not (string-match-p "/private/source" encoded))))

(ert-deftest chat-representative-session-composes-the-production-workflow ()
  "One deterministic replay closes the representative session contract."
  (chat-test-with-temp-dir
   (let* ((chat-workspace-directory
           (expand-file-name "workspaces/" chat-state-dir))
          (chat-worktree-directory
           (expand-file-name "worktrees/" chat-state-dir))
          (chat-work-directory (expand-file-name "work/" chat-state-dir))
          (chat-execution-directory
           (expand-file-name "executions/" chat-state-dir))
          (chat-workspace--registry (make-hash-table :test 'equal))
          (chat-work--tasks (make-hash-table :test 'equal))
          (chat-execution--records (make-hash-table :test 'equal))
          (chat-session-wire--sequences (make-hash-table :test 'equal))
          (chat-session-wire--sizes (make-hash-table :test 'equal))
          (chat-session-wire-enabled t)
          (chat-work-notify-task-completion nil)
          (chat-timer-heartbeat-interval nil)
          (chat-files-allowed-directories
           (list temporary-file-directory chat-state-dir))
          (chat-approval-guard-shadow nil)
          (chat-authorization--persistent-records nil)
          (chat-authorization--persistent-loaded t)
          (chat-authorization-persist nil)
          (provider 'kimi-code)
          (model "k3-256k")
          (manifest (chat-representative-session-load-manifest))
          (verification-command "node verify.js 250")
          (request-number 0)
          (follow-up-visible nil)
          workspace-path workspace-id result)
     (chat-files-register-built-in-tools)
     (chat-tool-workspace-register-built-in-tool)
     (chat-work-register-tools)
     (chat-capability-register-tools)
     (setf (alist-get 'verificationCommand manifest)
           '("node" "verify.js" "250"))
     (cl-letf
         (((symbol-function 'chat-approval-guard-request)
           (lambda (_tool _call _session callback)
             (funcall
              callback
              (chat-approval-guard-verdict-create
               :decision 'allow :confidence 'high
               :matched-rule "ALLOW: representative acceptance action."
               :reason "bounded deterministic acceptance"))))
          ((symbol-function 'chat-model-request-events)
           (lambda (seen-provider messages callback options)
             (cl-incf request-number)
             (let* ((request-id (format "representative-%02d" request-number))
                    (observer (plist-get options :event-observer))
                    (started
                     (chat-representative-session-test--model-event
                      'started seen-provider model request-id 1
                      '(:stream t)))
                    response)
               (when observer (funcall observer started))
               (funcall callback started)
               (setq
                response
                (pcase request-number
                  (1
                   (chat-representative-session-test--tool-response
                    "representative-plan" "programming_plan_create"
                    '(("objective" . "Repair and verify normalizeName")
                      ("items" .
                       ((("id" . "repair")
                         ("title" . "Repair and verify normalizeName")
                         ("acceptance" . "node verify.js exits 0")))))))
                  (2
                   (chat-representative-session-test--tool-response
                    "representative-workspace-capability"
                    "programming_capability_activate"
                    '(("capability" . "workspace"))))
                  (3
                   (chat-representative-session-test--tool-response
                    "representative-inspect-absent" "vcs_workspace"
                    '(("operation" . "inspect"))))
                  (4
                   (let* ((session
                           (chat-representative-session-test--durable-session))
                          (source (chat-session-root-directory session))
                          (revision
                           (chat-workspace-observation-revision
                            (chat-workspace-inspect session))))
                     (chat-representative-session-test--tool-response
                      "representative-create" "vcs_workspace"
                      `(("operation" . "create")
                        ("source_root" . ,source)
                        ("observation_revision" . ,revision)))))
                  (5
                   (let* ((session
                           (chat-representative-session-test--durable-session))
                          (workspace (chat-workspace-get session)))
                     (unless workspace
                       (error "Workspace create did not persist: %S"
                              (mapcar #'chat-message-content
                                      (seq-take (reverse messages) 3))))
                     (setq workspace-path (chat-workspace-path workspace)
                           workspace-id (chat-workspace-id workspace))
                     (chat-representative-session-test--tool-response
                      "representative-read-source" "files_read"
                      `(("path" . ,(expand-file-name
                                     "sample.js" workspace-path))))))
                  (6
                   (chat-representative-session-test--tool-response
                    "representative-read-test" "files_read"
                    `(("path" . ,(expand-file-name
                                   "verify.js" workspace-path)))))
                  (7
                   (chat-representative-session-test--tool-response
                    "representative-replace" "files_replace"
                    `(("path" . ,(expand-file-name
                                   "sample.js" workspace-path))
                      ("search" . "  return value;")
                      ("replace" .
                       "  return value.trim().replace(/\\s+/g, \" \");")
                      ("expected_count" . 1))))
                  (8
                   (chat-representative-session-test--tool-response
                    "representative-background-capability"
                    "programming_capability_activate"
                    '(("capability" . "background"))))
                  (9
                   (chat-representative-session-test--tool-response
                    "representative-compile" "programming_compile_task"
                    `(("command" . ,verification-command)
                      ("directory" . ,workspace-path))))
                  (10
                   (let* ((summary (car (chat-work-task-list)))
                          (id (alist-get 'id summary)))
                     (unless id
                       (error "Compile task did not persist: %S"
                              (mapcar #'chat-message-content
                                      (seq-take (reverse messages) 3))))
                     (chat-representative-session-test--tool-response
                      "representative-await" "programming_task_await"
                      `(("id" . ,id) ("timeout_ms" . 600000)))))
                  (11
                   (setq follow-up-visible
                         (chat-representative-session--message-contains-p
                          messages "Also preserve empty-input behavior"))
                   (chat-representative-session-test--tool-response
                    "representative-inspect-dirty" "vcs_workspace"
                    `(("operation" . "inspect")
                      ("workspace_id" . ,workspace-id))))
                  (12
                   (let* ((session
                           (chat-representative-session-test--durable-session))
                          (observation
                           (chat-workspace-inspect session workspace-id)))
                     (chat-representative-session-test--tool-response
                      "representative-release" "vcs_workspace"
                      `(("operation" . "release")
                        ("workspace_id" . ,workspace-id)
                        ("observation_revision" .
                         ,(chat-workspace-observation-revision observation))
                        ("discard_changes" . t)))))
                  (13
                   (let* ((session
                           (chat-representative-session-test--durable-session))
                          (plan (chat-work-plan-current session))
                          (item (car (chat-work-plan-items plan)))
                          (evidence
                           (chat-representative-session-test--evidence-id
                            messages)))
                     (should evidence)
                     (chat-representative-session-test--tool-response
                      "representative-plan-complete"
                      "programming_plan_transition"
                      `(("plan_id" . ,(chat-work-plan-id plan))
                        ("revision" . ,(chat-work-plan-revision plan))
                        ("item_id" . ,(chat-work-plan-item-id item))
                        ("status" . "completed")
                        ("evidence" . (,evidence))))))
                  (14
                   '(:content
                     "FOLLOWUP-ACK normalizeName repaired; verification exit code 0."))
                  (_ (error "Unexpected representative request %d"
                            request-number))))
               (funcall
                callback
                (chat-representative-session-test--model-event
                 'completed seen-provider model request-id 2
                 (list :result response)))
               (list :cancel #'ignore)))))
       (setq result
             (chat-representative-session-execute
              provider model manifest)))
     (ert-info ((format "result=%S" result))
       (should (equal "passed" (alist-get 'status result))))
     (should (= request-number 14))
     (should follow-up-visible)
     (should workspace-path)
     (should-not (file-exists-p workspace-path))
     (should-not (assq 'requests result))
     (let ((encoded (json-encode result)))
       (should-not (string-match-p "representative-01" encoded))
       (should-not (string-match-p (regexp-quote workspace-path) encoded))
       (should-not (string-match-p "FOLLOWUP-ACK normalizeName" encoded)))
     (should
      (seq-every-p (lambda (check) (eq t (alist-get 'passed check)))
                   (alist-get 'checks result))))))

(provide 'test-chat-representative-session)
;;; test-chat-representative-session.el ends here
