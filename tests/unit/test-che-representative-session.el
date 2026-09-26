;;; test-che-representative-session.el --- Composed acceptance tests -*- lexical-binding: t; -*-

(require 'ert)
(require 'seq)
(require 'subr-x)
(require 'test-helper)
(require 'che-agent)
(require 'che-approval-guard)
(require 'che-capability-packs)
(require 'che-files)
(require 'che-model-event)
(require 'che-tool-workspace)
(require 'che-work)
(require 'che-work-plan)
(require 'che-workspace)

(let ((previous (getenv "CHAT_REPRESENTATIVE_LIBRARY_ONLY")))
  (unwind-protect
      (progn
        (setenv "CHAT_REPRESENTATIVE_LIBRARY_ONLY" "1")
        (load (expand-file-name "../live/run-representative-session.el"
                                (file-name-directory load-file-name))
              nil t))
    (setenv "CHAT_REPRESENTATIVE_LIBRARY_ONLY" previous)))

(defun che-representative-session-test--tool-response (id name arguments)
  "Return one native tool response for ID, NAME and ARGUMENTS."
  (list :content ""
        :tool-calls
        (list (list :id id :name name :arguments arguments))))

(defun che-representative-session-test--evidence-id (messages)
  "Return the newest Evidence ID visible in tool MESSAGES."
  (seq-some
   (lambda (message)
     (let ((content (and (eq :tool (che-message-role message))
                         (che-message-content message))))
       (when (and content
                  (string-match "Evidence ID: \\([^\n]+\\)" content))
         (match-string 1 content))))
   (reverse messages)))

(defun che-representative-session-test--durable-session ()
  "Return the representative Session through its durable public store."
  (or (car (che-session-list))
      (error "Representative session was not persisted")))

(defun che-representative-session-test--model-event
    (type provider model request-id sequence &optional payload)
  "Build one normalized model event for the deterministic transport."
  (che-model-event-make type provider model request-id sequence payload))

(ert-deftest che-representative-session-rejects-inexact-qualification-models ()
  "Qualification cannot silently use an alias or a more expensive model."
  (should-error
   (che-representative-session--validate-model 'kimi-code "k3"))
  (should-error
   (che-representative-session--validate-model
    'deepseek "deepseek-v4-pro-0813"))
  (should-error
   (che-representative-session--validate-model 'unknown "k3-256k"))
  (should (equal "k3-256k"
                 (che-representative-session--validate-model
                  'kimi-code "k3-256k"))))

(ert-deftest che-representative-session-maps-safe-results-to-exit-codes ()
  "A structured failure cannot look successful to a batch caller."
  (should (= 0 (che-representative-session--result-exit-code
                '((status . "ready")))))
  (should (= 0 (che-representative-session--result-exit-code
                '((status . "passed")))))
  (should (= 1 (che-representative-session--result-exit-code
                '((status . "failed")))))
  (should (= 1 (che-representative-session--result-exit-code
                '((status . "error"))))))

(ert-deftest che-representative-session-wire-accepts-recoverable-tool-errors ()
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
    (cl-letf (((symbol-function 'che-session-wire-read)
               (lambda (_session-id) records)))
      (let ((analysis
             (che-representative-session--wire-analysis "session-1" calls)))
        (should (eq t (alist-get 'passed analysis)))
        (should (= 2 (alist-get 'lifecycleCallIds analysis)))
        (should (= 2 (alist-get 'terminalCallIds analysis)))
        (should (= 1 (alist-get 'observerCallIds analysis)))))))

(ert-deftest che-representative-session-failure-cleans-isolated-runtime ()
  "A failed record returns through the cleanup boundary before process exit."
  (che-test-with-temp-dir
   (let ((process-environment (copy-sequence process-environment))
         (record '((status . "failed")))
         runtime)
     (setenv "CHAT_CAMPAIGN_RUNTIME_HOME" nil)
     (should
      (equal
       record
       (che-representative-session--call-with-isolated-runtime
        (lambda (path)
          (setq runtime path)
          (che-representative-session--finish
           record (expand-file-name "result.json" temp-dir))))))
     (should runtime)
     (should-not (file-exists-p runtime)))))

(ert-deftest che-representative-session-refuses-preloaded-product-storage ()
  "A live runner must not inherit storage paths initialized before isolation."
  (let ((che-representative-session--product-features '(subr-x)))
    (should-error
     (che-representative-session--assert-product-unloaded))))

(ert-deftest che-representative-session-redacts-provider-failure-content ()
  "Persisted failure evidence keeps a class and digest, not raw text."
  (let* ((reason (concat "You've reached your monthly usage limit. "
                         "secret provider response"))
         (detail (che-representative-session--failure-detail reason))
         (encoded (json-encode detail)))
    (should (equal "provider-quota-exhausted" (alist-get 'code detail)))
    (should (= 64 (length (alist-get 'digest detail))))
    (should-not (string-match-p "secret provider response" encoded))))

(ert-deftest che-representative-session-accepts-semantic-file-tool-alternatives ()
  "Qualification accepts supported read and mutation strategies by effect."
  (let* ((calls
          '((:id "read-source" :name "files_read_lines"
             :arguments (("path" . "/private/source/sample.js")))
            (:id "read-test" :name "files_read_lines"
             :arguments (("path" . "/private/source/verify.js")))
            (:id "edit-source" :name "apply_patch"
             :arguments (("patch" . "secret-patch-content")))))
         (analysis
          (che-representative-session--file-activity-analysis calls))
         (encoded (json-encode analysis)))
    (should (eq t (alist-get 'passed analysis)))
    (should (= 2 (alist-get 'readCount analysis)))
    (should (= 1 (alist-get 'mutationCount analysis)))
    (should (equal ["files_read_lines"] (alist-get 'readTools analysis)))
    (should (equal ["apply_patch"] (alist-get 'mutationTools analysis)))
    (should-not (string-match-p "secret-patch-content" encoded))
    (should-not (string-match-p "/private/source" encoded))))

(ert-deftest che-representative-session-composes-the-production-workflow ()
  "One deterministic replay closes the representative session contract."
  (che-test-with-temp-dir
   (let* ((che-workspace-directory
           (expand-file-name "workspaces/" che-state-dir))
          (che-worktree-directory
           (expand-file-name "worktrees/" che-state-dir))
          (che-work-directory (expand-file-name "work/" che-state-dir))
          (che-execution-directory
           (expand-file-name "executions/" che-state-dir))
          (che-workspace--registry (make-hash-table :test 'equal))
          (che-work--tasks (make-hash-table :test 'equal))
          (che-execution--records (make-hash-table :test 'equal))
          (che-session-wire--sequences (make-hash-table :test 'equal))
          (che-session-wire--sizes (make-hash-table :test 'equal))
          (che-session-wire-enabled t)
          (che-work-notify-task-completion nil)
          (che-timer-heartbeat-interval nil)
          (che-files-allowed-directories
           (list temporary-file-directory che-state-dir))
          (che-approval-guard-shadow nil)
          (che-authorization--persistent-records nil)
          (che-authorization--persistent-loaded t)
          (che-authorization-persist nil)
          (provider 'kimi-code)
          (model "k3-256k")
          (manifest (che-representative-session-load-manifest))
          (verification-command "node verify.js 250")
          (request-number 0)
          (follow-up-visible nil)
          workspace-path workspace-id result)
     (che-files-register-built-in-tools)
     (che-tool-workspace-register-built-in-tool)
     (che-work-register-tools)
     (che-capability-register-tools)
     (setf (alist-get 'verificationCommand manifest)
           '("node" "verify.js" "250"))
     (cl-letf
         (((symbol-function 'che-approval-guard-request)
           (lambda (_tool _call _session callback)
             (funcall
              callback
              (che-approval-guard-verdict-create
               :decision 'allow :confidence 'high
               :matched-rule "ALLOW: representative acceptance action."
               :reason "bounded deterministic acceptance"))))
          ((symbol-function 'che-model-request-events)
           (lambda (seen-provider messages callback options)
             (cl-incf request-number)
             (let* ((request-id (format "representative-%02d" request-number))
                    (observer (plist-get options :event-observer))
                    (started
                     (che-representative-session-test--model-event
                      'started seen-provider model request-id 1
                      '(:stream t)))
                    response)
               (when observer (funcall observer started))
               (funcall callback started)
               (setq
                response
                (pcase request-number
                  (1
                   (che-representative-session-test--tool-response
                    "representative-plan" "programming_plan_create"
                    '(("objective" . "Repair and verify normalizeName")
                      ("items" .
                       ((("id" . "repair")
                         ("title" . "Repair and verify normalizeName")
                         ("acceptance" . "node verify.js exits 0")))))))
                  (2
                   (che-representative-session-test--tool-response
                    "representative-workspace-capability"
                    "programming_capability_activate"
                    '(("capability" . "workspace"))))
                  (3
                   (che-representative-session-test--tool-response
                    "representative-inspect-absent" "vcs_workspace"
                    '(("operation" . "inspect"))))
                  (4
                   (let* ((session
                           (che-representative-session-test--durable-session))
                          (source (che-session-root-directory session))
                          (revision
                           (che-workspace-observation-revision
                            (che-workspace-inspect session))))
                     (che-representative-session-test--tool-response
                      "representative-create" "vcs_workspace"
                      `(("operation" . "create")
                        ("source_root" . ,source)
                        ("observation_revision" . ,revision)))))
                  (5
                   (let* ((session
                           (che-representative-session-test--durable-session))
                          (workspace (che-workspace-get session)))
                     (unless workspace
                       (error "Workspace create did not persist: %S"
                              (mapcar #'che-message-content
                                      (seq-take (reverse messages) 3))))
                     (setq workspace-path (che-workspace-path workspace)
                           workspace-id (che-workspace-id workspace))
                     (che-representative-session-test--tool-response
                      "representative-read-source" "files_read"
                      `(("path" . ,(expand-file-name
                                     "sample.js" workspace-path))))))
                  (6
                   (che-representative-session-test--tool-response
                    "representative-read-test" "files_read"
                    `(("path" . ,(expand-file-name
                                   "verify.js" workspace-path)))))
                  (7
                   (che-representative-session-test--tool-response
                    "representative-replace" "files_replace"
                    `(("path" . ,(expand-file-name
                                   "sample.js" workspace-path))
                      ("search" . "  return value;")
                      ("replace" .
                       "  return value.trim().replace(/\\s+/g, \" \");")
                      ("expected_count" . 1))))
                  (8
                   (che-representative-session-test--tool-response
                    "representative-background-capability"
                    "programming_capability_activate"
                    '(("capability" . "background"))))
                  (9
                   (che-representative-session-test--tool-response
                    "representative-compile" "programming_compile_task"
                    `(("command" . ,verification-command)
                      ("directory" . ,workspace-path))))
                  (10
                   (let* ((summary (car (che-work-task-list)))
                          (id (alist-get 'id summary)))
                     (unless id
                       (error "Compile task did not persist: %S"
                              (mapcar #'che-message-content
                                      (seq-take (reverse messages) 3))))
                     (che-representative-session-test--tool-response
                      "representative-await" "programming_task_await"
                      `(("id" . ,id) ("timeout_ms" . 600000)))))
                  (11
                   (setq follow-up-visible
                         (che-representative-session--message-contains-p
                          messages "Also preserve empty-input behavior"))
                   (che-representative-session-test--tool-response
                    "representative-inspect-dirty" "vcs_workspace"
                    `(("operation" . "inspect")
                      ("workspace_id" . ,workspace-id))))
                  (12
                   (let* ((session
                           (che-representative-session-test--durable-session))
                          (observation
                           (che-workspace-inspect session workspace-id)))
                     (che-representative-session-test--tool-response
                      "representative-release" "vcs_workspace"
                      `(("operation" . "release")
                        ("workspace_id" . ,workspace-id)
                        ("observation_revision" .
                         ,(che-workspace-observation-revision observation))
                        ("discard_changes" . t)))))
                  (13
                   (let* ((session
                           (che-representative-session-test--durable-session))
                          (plan (che-work-plan-current session))
                          (item (car (che-work-plan-items plan)))
                          (evidence
                           (che-representative-session-test--evidence-id
                            messages)))
                     (should evidence)
                     (che-representative-session-test--tool-response
                      "representative-plan-complete"
                      "programming_plan_transition"
                      `(("plan_id" . ,(che-work-plan-id plan))
                        ("revision" . ,(che-work-plan-revision plan))
                        ("item_id" . ,(che-work-plan-item-id item))
                        ("status" . "completed")
                        ("evidence" . (,evidence))))))
                  (14
                   '(:content
                     "FOLLOWUP-ACK normalizeName repaired; verification exit code 0."))
                  (_ (error "Unexpected representative request %d"
                            request-number))))
               (funcall
                callback
                (che-representative-session-test--model-event
                 'completed seen-provider model request-id 2
                 (list :result response)))
               (list :cancel #'ignore)))))
       (setq result
             (che-representative-session-execute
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

(provide 'test-che-representative-session)
;;; test-che-representative-session.el ends here
