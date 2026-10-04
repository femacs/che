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
  "Test stdio lifecycle after its owned asynchronous readiness notification."
  (che-test-with-temp-dir
   (let ((client (che-mcp-client-create :transport 'stdio :command '("cat"))) ready)
     (unwind-protect
         (progn
           (che-mcp-stdio-start client (lambda (&rest _) (setq ready t)))
           (che-test-await (lambda () ready))
           (let ((response (che-mcp-stdio-request client "tools/list" nil 2)))
             (should (string= (cdr (assoc 'method response)) "tools/list")))
           (che-mcp-cancel client "1")
           (should (eq (che-mcp-client-status client) 'running)))
       (che-mcp-stop client))
     (should (eq (che-mcp-client-status client) 'stopped)))))

(ert-deftest che-mcp-delayed-readiness-cannot-revive-stopped-generation ()
  "Late native readiness and exit cannot touch a replacement connection."
  (let* ((che-execution-auto-save nil)
         (che-execution--records (make-hash-table :test 'equal))
         (che-execution--backends (make-hash-table :test 'eq))
         (client (che-mcp-client-create :transport 'stdio :command '("/bin/cat")))
         (original (symbol-function 'che-execution-start))
         notifications sentinels (ready-count 0) failures first second)
    (che-execution-install-local-backend)
    (unwind-protect
        (cl-letf (((symbol-function 'che-execution-native-handle)
                   (lambda (&rest _) (ert-fail "Immediate handle lookup")))
                  ((symbol-function 'che-execution-start)
                   (lambda (request &rest options)
                     (let ((ready (plist-get options :on-start))
                           (sentinel (plist-get options :sentinel)))
                       (push sentinel sentinels)
                       (apply original request
                              (plist-put options :on-start
                                         (lambda (record process)
                                           (push (lambda () (funcall ready record process))
                                                 notifications))))))))
          (che-mcp-stdio-start client (lambda (_) (cl-incf ready-count))
                               (lambda (message) (push message failures)))
          (setq first (che-mcp-client-execution client))
          (should (eq (che-mcp-client-status client) 'starting))
          (should-not (che-mcp-client-process client))
          (che-mcp-stop client)
          (should (= 1 (length failures)))
          (should-not (che-execution-live-p first))
          (che-mcp-stdio-start client (lambda (_) (cl-incf ready-count)))
          (setq second (che-mcp-client-execution client))
          (funcall (car notifications))
          (should (eq (che-mcp-client-status client) 'running))
          (funcall (cadr notifications))
          ;; The first process already exited. Its late sentinel is stale too.
          (funcall (cadr sentinels) nil "late old exit")
          (should (= ready-count 1))
          (should (eq second (che-mcp-client-execution client)))
          (should (process-live-p (che-mcp-client-process client)))
          (should (eq (che-mcp-client-status client) 'running)))
      (che-mcp-stop client))))

(ert-deftest che-mcp-connect-waits-for-native-readiness-and-cancels-owned-start ()
  "Cancelled admission never sends initialize or leaves an owned process."
  (let* ((che-execution-auto-save nil)
         (che-execution--records (make-hash-table :test 'equal))
         (che-execution--backends (make-hash-table :test 'eq))
         (che-mcp--clients (make-hash-table :test 'equal))
         (client (che-mcp-client-create :id "pending" :transport 'stdio
                                        :command '("/bin/cat")))
         (original (symbol-function 'che-execution-start))
         notification record handle requests results failures)
    (che-execution-install-local-backend)
    (puthash "pending" client che-mcp--clients)
    (unwind-protect
        (cl-letf (((symbol-function 'che-execution-start)
                   (lambda (request &rest options)
                     (let ((ready (plist-get options :on-start)))
                       (apply original request
                              (plist-put options :on-start
                                         (lambda (execution process)
                                           (setq notification
                                                 (lambda () (funcall ready execution process)))))))))
                  ((symbol-function 'che-mcp-request-async)
                   (lambda (&rest _) (push t requests))))
          (setq handle (che-mcp-connect-server-async
                        '("pending") (lambda (value) (push value results))
                        (lambda (message) (push message failures)))
                record (che-mcp-client-execution client))
          (should-not requests)
          (should (che-execution-live-p record))
          (funcall (plist-get handle :cancel))
          (funcall notification)
          (should-not requests)
          (should-not results)
          (should-not failures)
          (should-not (che-execution-live-p record))
          (should (eq (che-mcp-client-status client) 'stopped)))
      (che-mcp-stop client))))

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
     (che-test-await (lambda () (memq (che-subagent-status subagent) '(completed failed))))
     (should (eq (che-subagent-status subagent) 'completed))
     (should (string= (che-subagent-external-output
                       (che-subagent-id subagent))
                      "external-ok")))))

(ert-deftest che-subagent-external-delayed-readiness-preserves-input-and-cancel ()
  "Input waits for readiness and late notification cannot revive cancellation."
  (che-test-with-temp-dir
   (let ((che-task--registry (make-hash-table :test 'equal))
         (che-subagent--registry (make-hash-table :test 'equal))
         (che-execution--records (make-hash-table :test 'equal))
         (che-execution-auto-save nil)
         (start (symbol-function 'che-execution-start)))
     (dolist (cancel '(nil t))
       (let ((input (concat (json-encode '((summary . "ready界"))) "\n"))
             (log (expand-file-name (if cancel "cancel.log" "ready.log") temp-dir))
             timers delivered agent)
         (unwind-protect
             (cl-letf (((symbol-function 'che-execution-start)
                        (lambda (request &rest options)
                          (let ((ready (plist-get options :on-start)))
                            (apply start request
                                   (plist-put options :on-start
                                              (lambda (record process)
                                                (push (run-at-time
                                                       0.04 nil
                                                       (lambda ()
                                                         (setq delivered t)
                                                         (funcall ready record process)))
                                                      timers)))))))
                       ((symbol-function 'che-execution-native-handle)
                        (lambda (&rest _args) (error "Immediate handle assumption"))))
               (setq agent (che-subagent-start-external "Delayed" '("/bin/cat") input log))
               (should-not (che-subagent-process agent))
               (should (che-subagent-execution agent))
               (when cancel
                 (che-subagent-cancel (che-subagent-id agent))
                 (should-not (che-execution-live-p (che-subagent-execution agent))))
               (let ((deadline (+ (float-time) 2)))
                 (while (and (or (not delivered) (not (che-subagent--terminal-p agent)))
                             (< (float-time) deadline))
                   (accept-process-output nil 0.01)))
               (should delivered)
               (should (eq (che-subagent-status agent) (if cancel 'cancelled 'completed)))
               (should-not (seq-some #'che-execution-live-p
                                     (hash-table-values che-execution--records)))
               (if cancel
                   (progn
                     (should-not (che-subagent-process agent))
                     (should (equal "" (with-temp-buffer (insert-file-contents log) (buffer-string)))))
                 (should (equal (che-subagent-summary agent) "ready界"))
                 (should (equal input (with-temp-buffer (insert-file-contents log) (buffer-string))))))
           (dolist (timer timers) (cancel-timer timer))
           (when (and agent (not (che-subagent--terminal-p agent)))
             (che-subagent-cancel (che-subagent-id agent)))
           (maphash (lambda (_id record)
                      (when (che-execution-live-p record) (che-execution-cancel record)))
                    che-execution--records)))))))

(ert-deftest che-subagent-external-start-failure-closes-runtime-task ()
  "A subprocess creation error leaves a durable failed outcome."
  (che-test-with-temp-dir
   (let ((che-task-directory (expand-file-name "runtime/" temp-dir))
         (che-task--registry (make-hash-table :test 'equal))
         (che-task--loaded-p t)
         (che-subagent--registry (make-hash-table :test 'equal))
         (id "external-failure"))
     (cl-letf (((symbol-function 'che-execution--local-start)
                (lambda (&rest _args) (error "cannot start"))))
       (let ((agent (che-subagent-start-external
                     "External" '("missing") nil
                     (expand-file-name "subagent.log" temp-dir)
                     0 nil nil id)))
         (che-test-await (lambda () (eq (che-subagent-status agent) 'failed)))
         (che-test-await (lambda () (not (che-execution-record-pending-finish
                                        (che-subagent-execution agent)))))))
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
     (should (= 3 (plist-get captured-config :max-steps)))
     (should (plist-get captured-config :track-task))
     (should (equal (plist-get captured-config :parent-task-id)
                    (che-subagent-id
                     (car (hash-table-values che-subagent--registry)))))
     (let ((message (car (plist-get captured-config :messages))))
       (should (equal "delegation" (alist-get 'origin (che-message-metadata message))))
       (should (equal "agent-task" (alist-get 'instructionAuthority (che-message-metadata message))))
       (should (string-match-p "not a new human instruction" (che-message-content message)))
       (should (string-suffix-p "Find the answer" (che-message-content message))))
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

(ert-deftest che-subagent-native-run-owns-local-task-for-async-await ()
  "A native child's real Run can await without borrowing its parent Task."
  (require 'che-work)
  (che-test-with-temp-dir
   (let* ((che-session-directory temp-dir)
          (che-task-directory temp-dir)
          (che-task--registry (make-hash-table :test 'equal))
          (che-task--loaded-p nil)
          (che-subagent--registry (make-hash-table :test 'equal))
          (che-work--tasks (make-hash-table :test 'equal))
          (che-timer-heartbeat-interval nil)
          (parent (make-che-session :id "native-parent" :model-id 'kimi-code))
          handle resumed)
     (cl-letf (((symbol-function 'che-llm-request-async)
                (lambda (&rest _) 'pending-native-model))
               ((symbol-function 'che-llm--get-api-key)
                (lambda (&rest _) "offline-fixture")))
       (setq handle (che-subagent-start-agent
                     "Await" "Run and await a background check" parent
                     #'ignore #'ignore 3)))
     (let* ((child (plist-get handle :subagent))
            (session (che-subagent-child-session child))
            (run (che-subagent-run child))
            (owner-id (che-agent-run-state-task-id run))
            (owner (che-task-get owner-id))
            (adapter (che-task-get (che-subagent-id child)))
            (log (expand-file-name "native-await.log" temp-dir))
            (target (make-che-work-task
                     :id "native-check" :session-id (che-session-id session)
                     :status 'running :log-file log))
            (che-tool-caller-current-session session)
            (che-tool-caller-current-execution-context
             (list :task-id owner-id :run-id (che-agent-run-state-run-id run)
                   :run-revision 1)))
       (should owner)
       (should (equal (che-session-id session) (che-task-session-id owner)))
       (should (equal (che-subagent-id child) (che-task-parent-id owner)))
       (should (equal "native-parent" (che-task-session-id adapter)))
       (should (equal (list (che-task-status owner) (che-task-error owner))
                      '(running nil)))
       (with-temp-file log)
       (puthash "native-check" target che-work--tasks)
       (let ((waiter (che-work-task-await-async
                      '("native-check" 600000 nil nil)
                      (lambda (value) (setq resumed value)) #'ert-fail)))
         (should (eq 'waiting (che-task-status owner)))
         (should (eq 'running (che-task-status adapter)))
         (should-not resumed)
         (setf (che-work-task-status target) 'succeeded
               (che-work-task-exit-code target) 0)
         (che-timer-notify-target "native-check")
         (should (eq 'running (che-task-status owner)))
         (should (equal "target-terminal" (alist-get 'awaitStatus resumed)))
         (funcall (plist-get waiter :cancel)))
       (che-agent-cancel run)))))

(ert-deftest che-subagent-code-constraints-cover-fixtures-and-delegation ()
  (require 'che-code)
  (dolist (language '(en zh-CN))
    (let ((che-language language) (che-prompt-language 'follow))
      (let ((prompt (che-code--compose-system-prompt)))
        (should (string-match-p "not new human authorization" prompt))
        (should (string-match-p "requirement includes temporary fixture commits" prompt))
        (should (string-match-p "Missing signing stops the commit" prompt))))))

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
        nil (list :working-directory child-root)))
     (let ((child (plist-get captured :session)))
       (should (eq 'unlimited (plist-get captured :max-steps)))
       (should (= 0 (che-subagent-budget
                     (car (hash-table-values che-subagent--registry)))))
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
      (should-not (seq-find
                   (lambda (p) (equal "budget" (plist-get p :name)))
                   (che-forged-tool-parameters run)))
      (should (memq 'outbound (che-forged-tool-effects run)))
      (should (eq (che-forged-tool-sensitivity external)
                  'restricted)))))

(ert-deftest che-subagent-tool-refuses-model-step-budget-before-start ()
  "Removed creator caps fail schema validation without starting paid work."
  (let ((che-tool-forge--registry (make-hash-table :test 'eq))
        (session (make-che-session :id "creator-budget-parent" :model-id 'kimi))
        failure started)
    (che-subagent-register-tools)
    (cl-letf (((symbol-function 'che-subagent-start-agent)
               (lambda (&rest _) (setq started t))))
      (che-tool-caller-execute-async
       '(:name "subagent_run"
         :arguments (("name" . "Child") ("prompt" . "Finish the task")
                     ("budget" . 60)))
       session #'ignore #'ignore (lambda (message) (setq failure message))))
    (should-not started)
    (should (string-match-p "Unknown arguments: budget" failure))))

(ert-deftest che-subagent-tool-emits-standard-request-lifecycle-events ()
  "Admission returns before the child finishes through normal tool events."
  (che-test-with-temp-dir
   (let ((che-tool-forge--registry (make-hash-table :test 'eq))
         (che-approval-noninteractive-policy 'approve)
         (che-task--registry (make-hash-table :test 'equal))
         (che-task--loaded-p t) (che-task-auto-save nil)
         (che-subagent--registry (make-hash-table :test 'equal))
         (session (make-che-session :id "parent" :model-id 'kimi))
         events result finish-child)
     (che-subagent-register-tools)
     (cl-letf (((symbol-function 'che-subagent-start-agent)
                (lambda (_name _prompt parent success _error budget &optional _options)
                  (should-not budget)
                  (setq finish-child success)
                  (let ((child (make-che-subagent :id "child" :name "Child"
                                                  :kind 'in-process :depth 1
                                                  :status 'running :parent-session parent)))
                    (puthash "child" child che-subagent--registry)
                    (che-subagent--register-runtime-task child)
                    (list :subagent child :cancel #'ignore)))))
       (che-tool-caller-execute-async
        (list :name "subagent_run"
              :arguments '(("name" . "Child") ("prompt" . "Do work")))
        session (lambda (event) (push (plist-get event :type) events))
        (lambda (value) (setq result value)) #'ert-fail))
     (should (string-match-p "child" result))
     (should (string-match-p "running" result))
     (should (eq 'running (che-task-status (che-task-get "child"))))
     (let ((initial result) (count (length events)))
       (funcall finish-child '((id . "child") (summary . "late result")))
       (should (equal result initial))
       (should (= count (length events))))
     (should (memq 'tool-call events))
     (should (memq 'tool-result events)))))

(defmacro che-subagent-test--await-context (&rest body)
  "Provide deterministic isolated owner, child and timer state for BODY."
  `(che-test-with-temp-dir
    (let* ((che-task--registry (make-hash-table :test 'equal))
           (che-task--loaded-p t) (che-task-auto-save nil)
           (che-subagent--registry (make-hash-table :test 'equal))
           (che-timer--registry (make-hash-table :test 'equal))
           (che-timer--loaded-p t) (che-timer-auto-save nil)
           (che-timer--live-await-callbacks (make-hash-table :test 'equal))
           (che-timer--live-handles (make-hash-table :test 'equal))
           (che-timer-heartbeat-interval nil)
           (che-timer-schedule-function (lambda (&rest _) 'offline-timer))
           (che-timer-cancel-function #'ignore)
           (parent (make-che-session :id "await-parent"))
           (che-tool-caller-current-session parent)
           (che-tool-caller-current-state-session parent)
           (che-tool-caller-current-execution-context
            '(:task-id "await-owner" :run-id "await-run" :run-revision 1))
           (owner (che-task-adopt :id "await-owner" :kind 'agent :status 'running
                                 :session-id "await-parent"
                                 :payload '((runId . "await-run"))))
           (child (make-che-subagent :id "await-child" :kind 'in-process :name "Child"
                                     :depth 1 :status 'running :parent-session parent)))
      (puthash "await-child" child che-subagent--registry)
      (che-subagent--register-runtime-task child)
      ,@body)))

(ert-deftest che-subagent-native-await-resumes-on-stored-outcome-once ()
  (che-subagent-test--await-context
   (let (result (calls 0))
     (che-subagent-await-tool-async
      '("await-child" 600000)
      (lambda (value) (setq result value calls (1+ calls))) #'ert-fail)
     (should (eq 'waiting (che-task-status owner)))
     (should-not result)
     (che-subagent--finish child 'completed "Finished work")
     (should (eq 'running (che-task-status owner)))
     (should (equal "Finished work" (alist-get 'summary result)))
     (should (equal "completed" (alist-get 'status result)))
     (should (equal "target-terminal" (alist-get 'awaitStatus result)))
     (should (alist-get 'timerEventId result))
     (che-timer-notify-target "await-child")
     (should (= 1 calls)))))

(ert-deftest che-subagent-native-await-deadline-is-observation ()
  (che-subagent-test--await-context
   (let (result)
     (che-subagent-await-tool-async '("await-child" 600000)
                                    (lambda (value) (setq result value)) #'ert-fail)
     (let ((timer (car (che-timer-list))))
       (che-timer-fire (che-runtime-timer-id timer)
                      (che-runtime-timer-revision timer) 'deadline))
     (should (equal "deadline" (alist-get 'awaitStatus result)))
     (should (equal "running" (alist-get 'status result)))
     (should (eq 'running (che-task-status owner)))
     (should (eq 'running (che-subagent-status child))))))

(ert-deftest che-subagent-native-await-cancel-leaves-child-running ()
  (che-subagent-test--await-context
   (let* ((calls 0)
          (handle (che-subagent-await-tool-async
                   '("await-child" 600000) (lambda (_) (cl-incf calls)) #'ert-fail)))
     (funcall (plist-get handle :cancel))
     (should (eq 'running (che-task-status (che-task-get "await-child"))))
     (che-subagent--finish child 'completed "late result")
     (should (= 0 calls)))))

(ert-deftest che-subagent-native-start-admits-real-live-run-immediately ()
  "The actual native adapter returns admission with the child model pending."
  (che-test-with-temp-dir
   (let* ((che-session-directory temp-dir) (che-task-directory temp-dir)
          (che-task--registry (make-hash-table :test 'equal)) (che-task--loaded-p t)
          (che-subagent--registry (make-hash-table :test 'equal))
          (parent (make-che-session :id "admission-parent" :model-id 'kimi-code))
          (che-tool-caller-current-session parent)
          (che-tool-caller-current-state-session parent)
          result handle)
     (cl-letf (((symbol-function 'che-llm-request-async) (lambda (&rest _) 'pending-model))
               ((symbol-function 'che-llm--get-api-key) (lambda (&rest _) "offline-fixture")))
       (setq handle (che-subagent-run-tool-async
                     '("Child" "Independent work" nil)
                     (lambda (value) (setq result value)) #'ert-fail)))
     (unwind-protect
         (let* ((child (plist-get handle :subagent)) (run (che-subagent-run child)))
           (should (equal (che-subagent-id child) (alist-get 'id result)))
           (should (equal "running" (alist-get 'status result)))
           (should (eq t (alist-get 'live result)))
           (should-not (che-agent-run-state-done run))
           (should (che-agent-run-state-task-id run)))
       (funcall (plist-get handle :cancel))))))

(ert-deftest che-subagent-native-start-failure-settles-once ()
  (let ((che-tool-caller-current-session (make-che-session :id "failed-parent"))
        (failures 0) handle)
    (cl-letf (((symbol-function 'che-subagent-start-agent)
               (lambda (&rest _) (list :subagent
                                      (make-che-subagent :status 'failed :summary "Start failed")))))
      (setq handle (che-subagent-run-tool-async
                    '("Child" "Work" nil) #'ert-fail
                    (lambda (message) (should (equal "Start failed" message)) (cl-incf failures)))))
    (should handle)
    (should (= failures 1))))

(ert-deftest che-subagent-native-await-terminal-is-immediate ()
  (che-subagent-test--await-context
   (che-subagent--finish child 'completed "Already finished")
   (let (result)
     (should-not (che-subagent-await-tool-async
                  '("await-child" 600000) (lambda (value) (setq result value)) #'ert-fail))
     (should (equal "Already finished" (alist-get 'summary result)))
     (should (eq 'running (che-task-status owner)))
     (should (null (che-timer-list))))))

(ert-deftest che-subagent-native-await-refuses-foreign-or-untracked-owners ()
  (che-subagent-test--await-context
   (let ((che-tool-caller-current-state-session (make-che-session :id "foreign")))
     (should-error (che-subagent-await-tool-async '("await-child" 600000) #'ert-fail #'ert-fail)))
   (let ((che-tool-caller-current-execution-context nil))
     (should-error (che-subagent-await-tool-async '("await-child" 600000) #'ert-fail #'ert-fail)))
   (let ((che-tool-caller-current-execution-context
          '(:task-id "await-owner" :run-id "superseded" :run-revision 1)))
     (should-error (che-subagent-await-tool-async '("await-child" 600000) #'ert-fail #'ert-fail)))
   (should-error (che-subagent-await-tool-async '("await-child" 0) #'ert-fail #'ert-fail))
   (should (null (che-timer-list)))
   (should (eq 'running (che-task-status owner)))))

(ert-deftest che-subagent-partial-summary-survives-registry-loss ()
  (che-subagent-test--await-context
   (che-subagent--finish child 'stopped "Partial work; needs continuation")
   (let ((che-task-directory temp-dir))
     (che-task-save)
     (setq che-task--registry (make-hash-table :test 'equal) che-task--loaded-p nil)
     (che-task-load))
   (remhash "await-child" che-subagent--registry)
   (let ((observation (che-subagent-describe "await-child")))
     (should (equal "partial" (alist-get 'status observation)))
     (should (equal "Partial work; needs continuation" (alist-get 'summary observation))))))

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
         (should (= 1 (length (alist-get 'items (che-subagent-list))))))))))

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
    (should (= 0 (alist-get 'total (che-subagent-list))))))

(ert-deftest che-subagent-list-pages-newest-results-without-copying-old-reports ()
  "Oldest-first truncation cannot hide the most recent delivery outcome."
  (let* ((che-task--registry (make-hash-table :test 'equal))
         (che-task--loaded-p t) (che-task-auto-save nil)
         (che-subagent--registry (make-hash-table :test 'equal))
         (owner (make-che-session :id "paged-parent"))
         (che-tool-caller-current-session owner)
         (che-tool-caller-current-state-session owner)
         (summary (make-string 50000 ?x)))
    (dotimes (i 12)
      (let ((task (che-task-adopt :id (format "child-%02d" i) :kind 'subagent
                                 :session-id "paged-parent" :status 'completed
                                 :result summary)))
        (setf (che-task-created-at task) (format "2026-01-01T00:00:%02dZ" i))))
    (let (described)
      (let ((original (symbol-function 'che-subagent-describe)))
        (cl-letf (((symbol-function 'che-subagent-describe)
                   (lambda (id) (push id described) (funcall original id))))
          (let* ((result (che-subagent-list))
                 (items (alist-get 'items result))
                 (newest (aref items 0)))
            (should (= 12 (alist-get 'total result)))
            (should (= 10 (length items)))
            (should (eq t (alist-get 'hasMore result)))
            (should (equal "child-11" (alist-get 'id newest)))
            (should (= 768 (length (alist-get 'summary newest))))
            (should (eq t (alist-get 'summaryTruncated newest)))
            (should (< (string-bytes (json-encode result)) 15000)))))
      (should (= 10 (length described))))
    (let ((next (che-subagent-list 10 10)))
      (should (= 2 (length (alist-get 'items next))))
      (should (eq :json-false (alist-get 'hasMore next))))
    (should (equal summary (alist-get 'summary (che-subagent-describe "child-11"))))
    (should (= 0 (length (alist-get 'items (che-subagent-list 20 10)))))
    (dolist (args '((-1 10) (0 0) (0 51) ("0" 10)))
      (should-error (apply #'che-subagent-list args)))))

(ert-deftest che-subagent-list-stable-ties-and-structured-summary-preview ()
  (let* ((che-task--registry (make-hash-table :test 'equal))
         (che-task--loaded-p t) (che-task-auto-save nil)
         (che-subagent--registry (make-hash-table :test 'equal))
         (che-tool-caller-current-session nil)
         (che-tool-caller-current-state-session nil))
    (dolist (id '("a" "b"))
      (let ((task (che-task-adopt :id id :kind 'subagent :status 'completed
                                 :result '((outcome . "structured")))))
        (setf (che-task-created-at task) "same")))
    (let* ((result (che-subagent-list)) (items (alist-get 'items result)))
      (should (equal '("b" "a")
                     (mapcar (lambda (row) (alist-get 'id row)) (append items nil))))
      (should-not (alist-get 'summary (aref items 0)))
      (should (eq t (alist-get 'summaryAvailable (aref items 0))))
      (should (eq t (alist-get 'summaryTruncated (aref items 0)))))
    (should (equal '((outcome . "structured"))
                   (alist-get 'summary (che-subagent-describe "a"))))))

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
