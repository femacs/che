;;; test-che-mcp-subagent.el --- Tests for MCP and sub-agents -*- lexical-binding: t -*-

(require 'ert)
(require 'test-helper)
(require 'che-mcp)
(require 'che-subagent)
(require 'che-checkpoint)

(ert-deftest che-mcp-records-json-rpc-responses-by-id ()
  "Test JSON-RPC response handling stores responses by id."
  (let ((client (che-mcp-client-create :transport 'stdio)))
    (che-mcp--handle-line
     client
     "{\"jsonrpc\":\"2.0\",\"id\":\"1\",\"result\":{\"ok\":true}}")
    (should (equal (cdr (assoc 'result
                               (gethash "1"
                                        (che-mcp-client-responses client))))
                   '((ok . t))))))

(ert-deftest che-mcp-stdio-client-can_roundtrip_against_echo_process ()
  "Test stdio client lifecycle against an echo process."
  (let ((client (che-mcp-client-create
                 :transport 'stdio
                 :command '("cat"))))
    (unwind-protect
        (progn
          (che-mcp-stdio-start client)
          (let ((response (che-mcp-stdio-request
                           client "tools/list" nil 2)))
            (should (string= (cdr (assoc 'method response))
                             "tools/list")))
          (che-mcp-cancel client "1")
          (should (eq (che-mcp-client-status client) 'running)))
      (che-mcp-stop client))
    (should (eq (che-mcp-client-status client) 'stopped))))

(ert-deftest che-mcp-http-request-decodes-json-response ()
  "Test HTTP JSON-RPC request decoding with a mocked transport."
  (cl-letf (((symbol-function 'url-retrieve-synchronously)
             (lambda (&rest _args)
               (let ((buffer (generate-new-buffer " *mcp-http*")))
                 (with-current-buffer buffer
                   (insert "HTTP/1.1 200 OK\r\n\r\n")
                   (insert "{\"jsonrpc\":\"2.0\",\"id\":\"1\",\"result\":{\"tools\":[]}}"))
                 buffer))))
    (let ((response (che-mcp-http-request "http://example.invalid" "tools/list")))
      (should (equal (cdr (assoc 'result response))
                     '((tools)))))))

(ert-deftest che-mcp-streamable-http-keeps-session-and-decodes-sse ()
  "Test Streamable HTTP records session ids and accepts SSE responses."
  (let ((client (che-mcp-client-create
                 :transport 'http
                 :endpoint "http://example.invalid/mcp")))
    (cl-letf (((symbol-function 'url-retrieve-synchronously)
               (lambda (&rest _args)
                 (let ((buffer (generate-new-buffer " *mcp-sse*")))
                   (with-current-buffer buffer
                     (insert "HTTP/1.1 200 OK\r\n")
                     (insert "Mcp-Session-Id: session-42\r\n\r\n")
                     (insert "event: message\n")
                     (insert "data: {\"jsonrpc\":\"2.0\",\"id\":\"1\",")
                     (insert "\"result\":{\"tools\":[]}}\n\n"))
                   buffer))))
      (let ((response
             (che-mcp-http-client-request client "tools/list")))
        (should (equal (che-mcp-client-session-id client)
                       "session-42"))
        (should (equal (cdr (assoc 'result response))
                       '((tools))))))))

(ert-deftest che-mcp-configured-server-registers-schema-aware-tools ()
  "Test discovery turns configured remote capabilities into forged tools."
  (let ((che-mcp-servers
         '((:id "notes" :transport http
            :endpoint "http://example.invalid/mcp")))
        (che-mcp--clients (make-hash-table :test 'equal))
        (che-tool-forge--registry (make-hash-table :test 'eq)))
    (che-mcp-configure-servers)
    (che-mcp-register-tools)
    (cl-letf (((symbol-function 'che-mcp-initialize)
               (lambda (_client)
                 '((jsonrpc . "2.0") (id . "1") (result))))
              ((symbol-function 'che-mcp-list-tools)
               (lambda (_client)
                 '((jsonrpc . "2.0")
                   (id . "2")
                   (result
                    (tools
                     ((name . "lookup")
                      (description . "Look up a note")
                      (inputSchema
                       (type . "object")
                       (properties
                        (query (type . "string")
                               (enum . ["title" "body"])))
                       (required . ["query"]))
                      (annotations (readOnlyHint . t)))))))))
      (let* ((summary (che-mcp-connect-server "notes"))
             (tool (che-tool-forge-get 'mcp_notes_lookup))
             (parameter (car (che-forged-tool-parameters tool))))
        (should (equal (cdr (assoc 'status summary)) "ready"))
        (should tool)
        (should (equal (plist-get parameter :name) "query"))
        (should (plist-get parameter :required))
        (should (equal (plist-get parameter :enum)
                       '("title" "body")))
        (should (equal (che-forged-tool-effects tool)
                       '(read outbound)))))))

(ert-deftest che-mcp-connect-tool-discovers-without-blocking ()
  "Test the connect tool chains initialize and discovery asynchronously."
  (let* ((client (che-mcp-client-create
                  :id "async" :transport 'http
                  :endpoint "http://example.invalid/mcp"))
         (che-mcp--clients (make-hash-table :test 'equal))
         (che-tool-forge--registry (make-hash-table :test 'eq))
         methods
         result)
    (puthash "async" client che-mcp--clients)
    (cl-letf (((symbol-function 'che-mcp-request-async)
               (lambda (_client method _params success _error &optional _timeout)
                 (push method methods)
                 (funcall
                  success
                  (if (equal method "initialize")
                      '((jsonrpc . "2.0") (id . "1")
                        (result (protocolVersion . "2024-11-05")))
                    '((jsonrpc . "2.0") (id . "2")
                      (result
                       (tools
                        ((name . "ping")
                         (inputSchema
                          (type . "object")
                          (properties))))))))
                 '(:cancel ignore)))
              ((symbol-function 'che-mcp-send-notification-async)
               (lambda (_client method _params success _error)
                 (push method methods)
                 (funcall success t)
                 nil)))
      (che-mcp-connect-server-async
       '("async")
       (lambda (value) (setq result value))
       #'ert-fail))
    (should (equal (reverse methods)
                   '("initialize" "notifications/initialized"
                     "tools/list")))
    (should (equal (cdr (assoc 'status result)) "ready"))
    (should (che-tool-forge-get 'mcp_async_ping))))

(ert-deftest che-mcp-async-response-dispatches-pending-callback ()
  "Test JSON-RPC responses complete their asynchronous pending request."
  (let* ((client (che-mcp-client-create :transport 'stdio))
         value)
    (puthash "7" (list :success
                       (lambda (response)
                         (setq value (cdr (assoc 'result response))))
                       :error #'ignore)
             (che-mcp-client-pending client))
    (che-mcp--handle-line
     client
     "{\"jsonrpc\":\"2.0\",\"id\":\"7\",\"result\":{\"value\":42}}")
    (should (equal value '((value . 42))))
    (should-not (gethash "7" (che-mcp-client-pending client)))))

(ert-deftest che-mcp-discovered-tool-uses-async-remote-call ()
  "Test a discovered tool delegates through the cancellable async client."
  (let* ((client (che-mcp-client-create :id "remote" :transport 'http))
         (che-tool-forge--registry (make-hash-table :test 'eq))
         captured
         result)
    (che-mcp--register-remote-tool
     client
     '((name . "echo")
       (description . "Echo")
       (inputSchema
        (type . "object")
        (properties (text (type . "string")))
        (required . ["text"]))))
    (cl-letf (((symbol-function 'che-mcp-call-tool-async)
               (lambda (_client name arguments success _error)
                 (setq captured (list name arguments))
                 (funcall success
                          '((jsonrpc . "2.0")
                            (id . "1")
                            (result (content . "ok"))))
                 '(:cancel ignore))))
      (funcall
       (che-forged-tool-async-function
        (che-tool-forge-get 'mcp_remote_echo))
       '("hello")
       (lambda (value) (setq result value))
       #'ert-fail))
    (should (equal captured '("echo" (("text" . "hello")))))
    (should (string-match-p "ok" result))))

(ert-deftest che-subagent-in-process-uses-isolated-child-session ()
  "Test in-process sub-agents keep child state isolated."
  (let* ((parent (make-che-session :id "parent" :name "Parent"
                                    :model-id 'kimi))
         (message (make-che-message :id "u1" :role :user
                                     :content "hello"))
         (subagent
          (che-subagent-start-in-process
           "Child"
           (list message)
           (lambda (child-session)
             (format "messages:%d"
                     (length (che-session-messages child-session))))
           parent
           1)))
    (should (eq (che-subagent-status subagent) 'completed))
    (should (string= (che-subagent-summary subagent) "messages:1"))
    (should (string= (che-session-parent-session-id
                      (che-subagent-child-session subagent))
                     "parent"))
    (should (equal
             (cdr (assoc 'parentTaskId
                         (che-session-metadata
                          (che-subagent-child-session subagent))))
             (che-subagent-id subagent)))
    (should (eq (che-task-status
                 (che-task-get (che-subagent-id subagent)))
                'completed))))

(ert-deftest che-subagent-lifecycle-is-recorded-on-the-parent-session ()
  "A child start and terminal outcome remain visible from its parent."
  (che-test-with-temp-dir
   (let* ((che-session-directory temp-dir)
          (che-session-wire--sequences (make-hash-table :test 'equal))
          (che-session-wire--sizes (make-hash-table :test 'equal))
          (che-session-wire-enabled t)
          (parent (make-che-session :id "subagent-wire" :name "Parent"
                                     :model-id 'kimi))
          (subagent
           (che-subagent-start-in-process
            "Child" nil (lambda (_session) "done") parent 1))
          (records (che-session-wire-read "subagent-wire"))
          (kinds (mapcar (lambda (record) (alist-get 'kind record)) records)))
     (should (equal kinds
                    '("task-started" "subagent-started"
                      "task-ended" "subagent-ended")))
     (should
      (cl-every
       (lambda (record)
         (equal (che-subagent-id subagent) (alist-get 'task_id record)))
       records)))))

(ert-deftest che-subagent-completion-retains-parent-live-session ()
  "The real terminal Task event must not reload its parent's journal."
  (che-test-with-temp-dir
   (let* ((che-session-directory temp-dir)
          (che-task--registry (make-hash-table :test 'equal))
          (che-event-observer-functions (list #'che-checkpoint-observe-event))
          (parent (make-che-session :id "parent-live-completion" :model-id 'kimi))
          loaded terminal-owner)
     (cl-letf (((symbol-function 'che-session-get)
                (lambda (_id) (setq loaded t) parent))
               ((symbol-function 'che-checkpoint-for-turn)
                (lambda (session _turn) (setq terminal-owner session) nil)))
       (let ((child (che-subagent-start-in-process
                     "Owned child" nil (lambda (_) "done") parent 1)))
         (should (eq (che-subagent-status child) 'completed))
         (should (eq terminal-owner parent))
         (should-not loaded)
         (setq terminal-owner nil)
         (che-subagent--finish child 'completed "duplicate")
         (should-not terminal-owner)
         (should-not loaded))
       (let ((child (che-subagent-start-in-process
                     "Failed child" nil (lambda (_) (error "fixture failure")) parent 1)))
         (should (eq (che-subagent-status child) 'failed))
         (should (eq terminal-owner parent))
         (should-not loaded))))))

(ert-deftest che-subagent-external-captures-output ()
  "Test external sub-agent backend captures subprocess output."
  (che-test-with-temp-dir
   (let* ((log-file (expand-file-name "subagent.log" temp-dir))
          (subagent
           (che-subagent-start-external
            "External"
            (list shell-file-name shell-command-switch "printf external-ok")
            nil
            log-file)))
     (while (process-live-p (che-subagent-process subagent))
       (accept-process-output (che-subagent-process subagent) 0.1))
     (should (eq (che-subagent-status subagent) 'completed))
     (should (string= (che-subagent-external-output
                       (che-subagent-id subagent))
                      "external-ok")))))

(ert-deftest che-subagent-external-start-failure-closes-runtime-task ()
  "A subprocess creation error leaves a durable failed outcome."
  (che-test-with-temp-dir
   (let ((che-task-directory (expand-file-name "runtime/" temp-dir))
         (che-task--registry (make-hash-table :test 'equal))
         (che-task--loaded-p t)
         (che-subagent--registry (make-hash-table :test 'equal))
         (id "external-failure"))
     (cl-letf (((symbol-function 'make-process)
                (lambda (&rest _args) (error "cannot start"))))
       (should-error
        (che-subagent-start-external
         "External" '("missing") nil
         (expand-file-name "subagent.log" temp-dir)
         0 nil nil id)
        :type 'error))
     (should (eq (che-subagent-status
                  (gethash id che-subagent--registry))
                 'failed))
     (should (eq (che-task-status (che-task-get id)) 'failed))
     (should (equal (che-task-error (che-task-get id))
                    "cannot start")))))

(ert-deftest che-subagent-nested-agent-returns-parent-safe-summary ()
  "Test the nested backend uses the kernel and returns only final content."
  (che-test-with-temp-dir
   (let* ((che-session-directory temp-dir)
          (che-subagent--registry (make-hash-table :test 'equal))
          (parent (make-che-session
                   :id "parent" :name "Parent" :model-id 'kimi
                   :metadata '((subagentDepth . 0))))
          summary captured-config)
     (cl-letf (((symbol-function 'che-agent-start)
                (lambda (config)
                  (setq captured-config config)
                  (funcall
                   (plist-get config :on-event)
                   (list :type 'agent-end :status 'completed
                         :content "child summary" :step 1))
                  'fake-run)))
       (che-subagent-start-agent
        "Research" "Find the answer" parent
        (lambda (value) (setq summary value))
        #'ert-fail 3))
     (should (equal (cdr (assoc 'summary summary)) "child summary"))
     (should (eq 'kimi (plist-get captured-config :provider)))
     (should (equal (plist-get (che-llm-get-provider-config 'kimi) :model)
                    (plist-get captured-config :model)))
     (let ((subagent
            (car (hash-table-values che-subagent--registry))))
       (should (= (che-subagent-depth subagent) 1))
       (should (eq 'kimi
                   (che-session-model-id
                    (che-subagent-child-session subagent))))
       (should (equal (plist-get (che-llm-get-provider-config 'kimi) :model)
                      (che-session-model-name
                       (che-subagent-child-session subagent))))
       (should (= (length
                   (che-session-messages
                    (che-subagent-child-session subagent)))
                  1))))))

(ert-deftest che-subagent-selected-directory-precedes-profile-context ()
  "A child selects its own directory without inheriting workspace authority."
  (che-test-with-temp-dir
   (let* ((che-session-directory (expand-file-name "sessions" temp-dir))
          (che-files-allowed-directories (list temp-dir))
          (che-subagent--registry (make-hash-table :test 'equal))
          (parent-root (expand-file-name "parent" temp-dir))
          (child-root (expand-file-name "child" temp-dir))
          (parent (make-che-session :id "parent" :model-id 'kimi
                                   :metadata '((workspace . "parent-owned"))))
          captured)
     (make-directory parent-root t) (make-directory child-root t)
     (che-session-set-working-directory parent parent-root)
     (cl-letf (((symbol-function 'che-agent-start)
                (lambda (config) (setq captured config) 'fake-run)))
       (che-subagent-start-agent
        "Independent" "Work in the selected repository" parent #'ignore #'ert-fail
        3 (list :working-directory child-root)))
     (let ((child (plist-get captured :session)))
       (should (equal (file-truename child-root)
                      (directory-file-name (che-session-working-directory child))))
       (should (equal (che-session-working-directory child)
                      (plist-get captured :project-root)))
       (should-not (che-session-metadata-get child 'workspace))
       (should (equal "parent-owned" (che-session-metadata-get parent 'workspace)))
       (should (equal (file-truename parent-root)
                      (directory-file-name (file-truename (che-session-working-directory parent)))))))))

(ert-deftest che-subagent-invalid-directory-refuses-before-child-admission ()
  "An invalid directory starts no child or paid model request."
  (che-test-with-temp-dir
   (let ((che-files-allowed-directories (list temp-dir))
         (che-subagent--registry (make-hash-table :test 'equal))
         (parent (make-che-session :id "parent"))
         (path (expand-file-name "file" temp-dir)) started)
     (with-temp-file path (insert "file"))
     (cl-letf (((symbol-function 'che-agent-start)
                (lambda (_) (setq started t))))
       (should-error
        (che-subagent-start-agent "Invalid" "No work" parent #'ignore #'ignore
                                  3 (list :working-directory path))))
     (should-not started)
     (should (= 0 (hash-table-count che-subagent--registry))))))

(ert-deftest che-subagent-registers-primary-loop-tools ()
  "Test nested and external backends are exposed as forged tools."
  (let ((che-tool-forge--registry (make-hash-table :test 'eq)))
    (che-subagent-register-tools)
    (let ((run (che-tool-forge-get 'subagent_run))
          (external (che-tool-forge-get 'subagent_external_start)))
      (should (che-forged-tool-async-function run))
      (should (memq 'outbound (che-forged-tool-effects run)))
      (should (eq (che-forged-tool-sensitivity external)
                  'restricted)))))

(ert-deftest che-subagent-tool-emits-standard-request-lifecycle-events ()
  "Test nested runs use the normal tool-call and tool-result event path."
  (let ((che-tool-forge--registry (make-hash-table :test 'eq))
        (che-approval-noninteractive-policy 'approve)
        (session (make-che-session :id "parent" :model-id 'kimi))
        events
        result)
    (che-subagent-register-tools)
    (cl-letf (((symbol-function 'che-subagent-start-agent)
               (lambda (_name _prompt _session success _error _budget &optional _options)
                 (funcall success
                          '((id . "child") (summary . "done")))
                 '(:cancel ignore))))
      (che-tool-caller-execute-async
       (list :name "subagent_run"
             :arguments '(("name" . "Child")
                          ("prompt" . "Do work")
                          ("budget" . 2)))
       session
       (lambda (event) (push (plist-get event :type) events))
       (lambda (value) (setq result value))
       #'ert-fail))
    (should (string-match-p "done" result))
    (should (memq 'tool-call events))
    (should (memq 'tool-result events))))

(ert-deftest che-subagent-durable-summary-survives-transport-registry-loss ()
  "Reload the Task receipt without recreating a child or reading its journal."
  (che-test-with-temp-dir
   (let* ((che-task-directory temp-dir)
          (che-task--registry (make-hash-table :test 'equal))
          (che-task--loaded-p t)
          (che-task-auto-save nil)
          (che-subagent--registry (make-hash-table :test 'equal))
          (parent (make-che-session :id "durable-parent"))
          (che-tool-caller-current-session parent)
          (che-tool-caller-current-state-session parent))
     (che-task-adopt :id "durable-child" :kind 'subagent :title "Child"
                     :status 'completed :session-id "durable-parent" :source 'subagent
                     :payload '((kind . "in-process") (depth . 1) (budget . 10))
                     :result "Stored child result")
     (che-task-save)
     (setq che-task--registry (make-hash-table :test 'equal) che-task--loaded-p nil)
     (che-task-load)
     (cl-letf (((symbol-function 'che-session-load) (lambda (&rest _) (ert-fail "Child journal read")))
               ((symbol-function 'che-agent-start) (lambda (&rest _) (ert-fail "Child replay"))))
       (let ((result (che-subagent-describe "durable-child")))
         (should (equal "completed" (alist-get 'status result)))
         (should (equal "Stored child result" (alist-get 'summary result)))
         (should (eq :json-false (alist-get 'live result)))
         (should (= 1 (length (che-subagent-list)))))))))

(ert-deftest che-subagent-durable-status-is-parent-scoped ()
  "A persisted identity cannot expose another Session's child result."
  (let* ((che-task--registry (make-hash-table :test 'equal))
         (che-task--loaded-p t) (che-task-auto-save nil)
         (che-subagent--registry (make-hash-table :test 'equal))
         (owner (make-che-session :id "caller"))
         (che-tool-caller-current-session owner)
         (che-tool-caller-current-state-session owner))
    (che-task-adopt :id "foreign-child" :kind 'subagent :status 'completed
                    :session-id "foreign" :result "Private result")
    (che-task-adopt :id "ordinary-task" :kind 'agent :status 'completed
                    :session-id "caller" :result "Ordinary result")
    (should-error (che-subagent-describe "foreign-child"))
    (should-error (che-subagent-describe "ordinary-task"))
    (should-not (che-subagent-list))))

(ert-deftest che-subagent-durable-running-status-does-not-invent-a-live-child ()
  "A durable running record and stale volatile summary grant no live authority."
  (let* ((che-task--registry (make-hash-table :test 'equal))
         (che-task--loaded-p t) (che-task-auto-save nil)
         (che-subagent--registry (make-hash-table :test 'equal))
         (che-tool-caller-current-session nil)
         (che-tool-caller-current-state-session nil))
    (che-task-adopt :id "lost-transport" :kind 'subagent :status 'running)
    (puthash "lost-transport" (make-che-subagent :id "lost-transport"
                                               :status 'completed :summary "Stale result")
             che-subagent--registry)
    (let ((result (che-subagent-describe "lost-transport")))
      (should (equal "running" (alist-get 'status result)))
      (should (eq :json-false (alist-get 'live result)))
      (should-not (alist-get 'summary result)))))

(provide 'test-che-mcp-subagent)
;;; test-che-mcp-subagent.el ends here
