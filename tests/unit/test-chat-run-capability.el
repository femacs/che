;;; test-chat-run-capability.el --- Run capability snapshot tests -*- lexical-binding: t; -*-

(require 'ert)
(require 'cl-lib)
(require 'test-helper)
(require 'chat-agent)
(require 'chat-capability-packs)
(require 'chat-run-capability)

(defun chat-test-run-capability--tool-definitions (session)
  "Return the live provider tools for SESSION."
  (let ((chat-tool-caller-current-session session))
    (chat-tool-caller-provider-tools)))

(defun chat-test-run-capability--capture
    (session provider model run-id revision &optional request-options)
  "Capture a test snapshot for SESSION and concrete model identity."
  (chat-run-capability-capture
   :revision revision
   :run-id run-id
   :provider provider
   :model model
   :execution-session session
   :state-session session
   :task-id "task-1"
   :project-root (chat-session-root-directory session)
   :request-options request-options
   :tool-definitions (chat-test-run-capability--tool-definitions session)))

(defun chat-test-run-capability--declare-model (provider model)
  "Declare an exact 256K context limit for a synthetic test model."
  (chat-model-capabilities-register
   provider model '(:context-window 262144) 'user))

(ert-deftest chat-run-capability-freezes-exact-effective-model-profile ()
  "The immutable snapshot preserves exact tuning, limits and provenance."
  (chat-test-with-temp-dir
   (let ((chat-model-capabilities--registry nil)
         (chat-model-discovery--cache (make-hash-table :test 'eq))
         (chat-model-discovery--loaded t)
         (chat-model-discovery-cache-file nil)
         (chat-llm-providers nil)
         (chat-llm-enabled-providers nil))
     (chat-llm-register-provider
      'profile-provider :protocol 'openai :model "profile-model"
      :context-window 200
      :capabilities
      '(:context-window 200 :max-output-tokens 50
        :supported-options (:temperature :max-tokens)
        :fixed-options (:temperature 1)))
     (let* ((session
             (make-chat-session
              :id "profile-session"
              :model-id 'profile-provider :model-name "profile-model"
              :metadata `((root-directory . ,temp-dir)
                          (working-directory . ,temp-dir))))
            (snapshot
             (chat-test-run-capability--capture
              session 'profile-provider "profile-model" "profile-run" 1
              '(:max-tokens 20)))
            (profile
             (alist-get 'modelProfile
                        (chat-run-capability-snapshot-facts snapshot)))
            (effective (alist-get 'effectiveOptions profile))
            (restored
             (chat-run-capability-from-alist
              (chat-run-capability-to-alist snapshot))))
       (should (equal "openai" (alist-get 'protocol profile)))
       (should (= 200 (alist-get 'contextWindow profile)))
       (should (= 1 (alist-get 'temperature effective)))
       (should (= 20 (alist-get 'max-tokens effective)))
       (should-not (chat-run-capability-diff snapshot restored))
       (should
        (equal profile
               (alist-get
                'modelProfile
                (chat-run-capability-public-facts restored))))))))

(ert-deftest chat-run-capability-survives-session-json-roundtrip ()
  "A durable snapshot keeps its identity through the real JSON value shape."
  (chat-test-with-temp-dir
   (let* ((session
           (make-chat-session
            :id "snapshot-session"
            :model-id 'kimi-code :model-name "k3-256k"
            :metadata `((root-directory . ,temp-dir)
                        (working-directory . ,temp-dir))))
          (snapshot (chat-test-run-capability--capture
                     session 'kimi-code "k3-256k" "run-json" 1))
          (json-object-type 'alist)
          (json-array-type 'vector)
          (json-key-type 'symbol)
          (stored (json-read-from-string
                   (json-encode (chat-run-capability-to-alist snapshot))))
          (restored (chat-run-capability-from-alist stored)))
     (should (equal (chat-run-capability-snapshot-id snapshot)
                    (chat-run-capability-snapshot-id restored)))
     (should-not (chat-run-capability-diff snapshot restored)))))

(ert-deftest chat-run-capability-rejects-unknown-durable-fields ()
  "Only the exact current capability snapshot shape is accepted."
  (chat-test-with-temp-dir
   (let* ((session
           (make-chat-session
            :id "snapshot-session"
            :metadata `((root-directory . ,temp-dir)
                        (working-directory . ,temp-dir))))
          (snapshot (chat-test-run-capability--capture
                     session 'kimi-code "k3-256k" "run-shape" 1))
          (stored (chat-run-capability-to-alist snapshot)))
     (should-error
      (chat-run-capability-from-alist
       (append stored '((unexpected . t))))))))

(ert-deftest chat-run-capability-preserves-strict-frozen-tool-schemas ()
  "Every frozen tool schema reaches the provider with exact JSON types."
  (let ((chat-tool-forge--registry (make-hash-table :test 'eq))
        (chat-llm-providers (copy-tree chat-llm-providers))
        (chat-model-capabilities--registry
         (copy-tree chat-model-capabilities--registry)))
    (chat-llm-register-provider
     'schema-provider :model "schema-model" :protocol 'openai
     :context-window 262144
     :capabilities '(:context-window 262144 :input-modalities (text)))
    (chat-files-register-built-in-tools)
    (chat-capability-register-tools)
    (let* ((snapshot
            (chat-run-capability-capture
             :revision 1 :run-id "run-schema" :provider 'schema-provider
             :model "schema-model"
             :tool-definitions (chat-tool-caller-provider-tools)))
           (stored (chat-run-capability-to-alist snapshot))
           (restored (chat-run-capability-from-alist stored))
           (frozen
            (chat-run-capability-snapshot-tool-definitions restored))
           (definition
            (seq-find
             (lambda (item)
               (equal (alist-get 'name (alist-get 'function item))
                      "apply_patch"))
             (append frozen nil)))
           (parameters
            (alist-get 'parameters (alist-get 'function definition)))
           (empty-definition
            (seq-find
             (lambda (item)
               (equal (alist-get 'name (alist-get 'function item))
                      "daily_calendar_today"))
             (append frozen nil)))
           (empty-parameters
            (alist-get 'parameters (alist-get 'function empty-definition)))
           (request
            (chat-llm-build-openai-compatible-request
             'schema-provider
             (list (make-chat-message :role :user :content "Inspect"))
             (list :model "schema-model" :tools frozen)))
           (wire (json-encode request)))
      (should definition)
      (should empty-definition)
      (should (eq (alist-get 'additionalProperties parameters) :json-false))
      (should (equal "{}" (json-encode
                           (alist-get 'properties empty-parameters))))
      (dolist (item (append frozen nil))
        (let ((schema (alist-get 'parameters (alist-get 'function item))))
          (should (equal "object" (alist-get 'type schema)))
          (should-not (equal "null" (json-encode schema)))))
      (should (string-match-p
               (regexp-quote "\"additionalProperties\":false") wire))
      (should (string-match-p
               (regexp-quote
                "\"daily_calendar_today\"") wire))
      (should (string-match-p
               (regexp-quote "\"properties\":{}") wire))
      (should-not (string-match-p (regexp-quote "\"json-false\"") wire)))))

(ert-deftest chat-run-capability-survives-string-keyed-runtime-sealing ()
  "A sealed in-process context cannot change an immutable snapshot identity."
  (chat-test-with-temp-dir
   (let* ((session
           (make-chat-session
            :id "snapshot-session"
            :model-id 'kimi-code :model-name "k3-256k"
            :metadata `((root-directory . ,temp-dir)
                        (working-directory . ,temp-dir))))
          (snapshot (chat-test-run-capability--capture
                     session 'kimi-code "k3-256k" "run-string-keys" 1))
          (json-object-type 'alist)
          (json-array-type 'vector)
          (json-key-type 'string)
          (stored (json-read-from-string
                   (json-encode (chat-run-capability-to-alist snapshot))))
          (restored (chat-run-capability-from-alist stored)))
     (should (equal (chat-run-capability-snapshot-id snapshot)
                    (chat-run-capability-snapshot-id restored)))
     (should-not (chat-run-capability-diff snapshot restored)))))

(ert-deftest chat-run-capability-rejects-tampered-durable-facts ()
  "Changing one sealed fact without its digest is rejected on restore."
  (chat-test-with-temp-dir
   (let* ((session
           (make-chat-session
            :id "snapshot-session"
            :metadata `((root-directory . ,temp-dir)
                        (working-directory . ,temp-dir))))
          (snapshot (chat-test-run-capability--capture
                     session 'kimi-code "k3-256k" "run-tamper" 1))
          (stored (chat-run-capability-to-alist snapshot))
          (facts (alist-get 'facts stored)))
     (setcdr (assq 'model facts) "changed-model")
     (should-error (chat-run-capability-from-alist stored)))))

(ert-deftest chat-run-capability-normalizes-inherited-approval-mode ()
  "An unsaved nil override and its persisted inherit form mean one authority."
  (chat-test-with-temp-dir
   (let* ((session
           (make-chat-session
            :id "snapshot-session"
            :approval-mode 'inherit
            :metadata `((root-directory . ,temp-dir)
                        (working-directory . ,temp-dir))))
          (before (chat-test-run-capability--capture
                   session 'kimi-code "k3-256k" "run-approval" 1)))
     (setf (chat-session-approval-mode session) 'inherit)
     (let ((after (chat-test-run-capability--capture
                   session 'kimi-code "k3-256k" "run-approval" 1)))
       (should-not (chat-run-capability-diff before after))))))

(ert-deftest chat-run-capability-is-deterministic-and-keeps-secrets-private ()
  "Equal facts produce one id and public projection contains no secret/path."
  (chat-test-with-temp-dir
   (let* ((secret "test-secret-that-must-never-be-projected")
          (chat-model-capabilities--registry
           (copy-tree chat-model-capabilities--registry))
          (chat-llm-providers
           (cons (cons 'snapshot-provider
                       (list :model "snapshot-model" :protocol 'openai
                             :api-key secret))
                 chat-llm-providers))
          (_declared
           (chat-test-run-capability--declare-model
            'snapshot-provider "snapshot-model"))
          (session
           (make-chat-session
            :id "snapshot-session"
            :model-id 'snapshot-provider
            :model-name "snapshot-model"
            :metadata `((root-directory . ,temp-dir)
                        (working-directory . ,temp-dir))))
          (left (chat-test-run-capability--capture
                 session 'snapshot-provider "snapshot-model" "run-1" 1))
          (right (chat-test-run-capability--capture
                  session 'snapshot-provider "snapshot-model" "run-1" 1))
          (public (prin1-to-string
                   (chat-run-capability-public-facts left))))
     (should (equal (chat-run-capability-snapshot-id left)
                    (chat-run-capability-snapshot-id right)))
     (should-not (chat-run-capability-diff left right))
     (should-not (string-match-p (regexp-quote secret) public))
     (should-not (string-match-p (regexp-quote temp-dir) public))
     (should (equal "inline-api-key"
                    (alist-get 'class
                               (alist-get
                                'credential
                                (chat-run-capability-snapshot-facts left))))))))

(ert-deftest chat-run-capability-tracks-authorization-use-consumption ()
  "Using exact authority changes facts even while its id remains live."
  (chat-test-with-authorizations
   (chat-test-with-temp-dir
    (let* ((chat-model-capabilities--registry
            (copy-tree chat-model-capabilities--registry))
           (chat-llm-providers
            (cons '(snapshot-provider
                    :model "snapshot-model" :protocol openai)
                  chat-llm-providers))
           (_declared
            (chat-test-run-capability--declare-model
             'snapshot-provider "snapshot-model"))
           (session
            (make-chat-session
             :id "snapshot-session"
             :metadata `((root-directory . ,temp-dir)
                         (working-directory . ,temp-dir))))
           (now (chat-authorization--now-ms))
           (record
            (chat-authorization-record-create
             :id "authorization-use" :source 'human
             :session-id "snapshot-session" :task-id "task-1"
             :repository-id (make-string 64 ?a) :operation "files_write"
             :resource-set-digest (make-string 64 ?b)
             :command-plan-digest (make-string 64 ?c)
             :created-at now :expires-at (+ now 60000) :remaining-uses 2
             :decision-evidence-id "permission:test")))
      (chat-session-set-authorizations session (list record))
      (let ((before (chat-test-run-capability--capture
                     session 'snapshot-provider "snapshot-model" "run-1" 1)))
        (chat-authorization-consume record session)
        (let* ((after (chat-test-run-capability--capture
                       session 'snapshot-provider "snapshot-model" "run-1" 1))
               (changed (chat-run-capability-diff before after)))
          (should (memq 'authorizations changed))
          (should-not (memq 'authorizationIds changed))))))))

(ert-deftest chat-run-capability-identifies-each-stale-owner ()
  "Directory, schema, backend, credential, workspace and plan drift are named."
  (chat-test-with-temp-dir
   (let* ((other (make-temp-file "chat-capability-other-" t))
          (chat-tool-forge--registry (make-hash-table :test 'eq))
          (chat-workspace--registry (make-hash-table :test 'equal))
          (chat-model-capabilities--registry
           (copy-tree chat-model-capabilities--registry))
          (chat-llm-providers
           (cons (cons 'snapshot-provider
                       '(:model "snapshot-model" :protocol openai
                         :api-key "configured"))
                 chat-llm-providers))
          (_declared
           (chat-test-run-capability--declare-model
            'snapshot-provider "snapshot-model"))
          (session
           (make-chat-session
            :id "snapshot-session"
            :model-id 'snapshot-provider
            :model-name "snapshot-model"
            :metadata `((root-directory . ,temp-dir)
                        (working-directory . ,temp-dir))))
          expected)
     (unwind-protect
         (progn
           (chat-test-register-tool
            (make-chat-forged-tool
             :id 'snapshot-tool :name "Snapshot Tool" :language 'elisp
             :owner 'test :sensitivity 'project :effects '(read)
             :parameters '((:name "value" :type "string" :required t))
             :compiled-function #'identity :is-active t))
           (setq expected
                 (chat-test-run-capability--capture
                  session 'snapshot-provider "snapshot-model" "run-1" 1))
           (chat-session-metadata-set session 'working-directory other)
           (setf (chat-forged-tool-parameters
                  (chat-tool-forge-get 'snapshot-tool))
                 '((:name "value" :type "number" :required t)))
           (chat-execution-register-backend
            (chat-execution-backend-create
             :id 'snapshot-test-backend
             :capabilities
             (chat-execution-capabilities-create
              :filesystem 'scoped :network 'controlled
              :environment 'explicit :timeout t :process-tree-cleanup t
              :platform system-type :availability "test")
             :start-function #'ignore))
           (setcdr (assq 'snapshot-provider chat-llm-providers)
                   '(:model "snapshot-model" :protocol openai))
           (let ((now (chat-authorization--now-ms)))
             (chat-session-set-authorizations
              session
              (list
               (chat-authorization-record-create
                :id "authorization-1" :source 'human
                :session-id (chat-session-id session) :task-id "task-1"
                :repository-id (make-string 64 ?a)
                :operation "snapshot-tool"
                :resource-set-digest (make-string 64 ?b)
                :command-plan-digest (make-string 64 ?c)
                :created-at now :expires-at (+ now 60000)
                :remaining-uses 1
                :decision-evidence-id "permission:test"))))
           (puthash
            (chat-session-id session)
            (chat-workspace-create-record
             :id "workspace-1" :session-id (chat-session-id session)
             :source-root temp-dir :path other :base-revision "base-1")
            chat-workspace--registry)
           (chat-work-plan-create
            session "test"
            '(((title . "Test item")
               (acceptance . "It passes")))
            :task-id "task-1")
           (let ((changed
                  (chat-run-capability-diff
                   expected
                   (chat-test-run-capability--capture
                    session 'snapshot-provider "snapshot-model" "run-1" 1))))
             (dolist (field '(workingDirectory toolMenuVersion toolSchemas
                              executionBackends credential authorizationIds
                              authorizations
                              workspace plan))
               (should (memq field changed)))))
       (remhash 'snapshot-test-backend chat-execution--backends)
       (when (file-directory-p other)
         (delete-directory other t))))))

(ert-deftest chat-tool-caller-refuses-stale-snapshot-before-authorization ()
  "Unrecorded drift reaches neither approval nor the tool implementation."
  (chat-test-with-temp-dir
   (let* ((other (make-temp-file "chat-capability-other-" t))
          (chat-tool-forge--registry (make-hash-table :test 'eq))
          (session
           (make-chat-session
            :id "snapshot-session" :model-id 'kimi-code :model-name "k3-256k"
            :metadata `((root-directory . ,temp-dir)
                        (working-directory . ,temp-dir))))
          (executions 0)
          (authorizations 0)
          events
          result)
     (unwind-protect
         (progn
           (chat-test-register-tool
            (make-chat-forged-tool
             :id 'snapshot-tool :name "Snapshot Tool" :language 'elisp
             :owner 'test :sensitivity 'project :effects '(read)
             :compiled-function
             (lambda () (cl-incf executions) "ran")
             :is-active t))
           (let ((snapshot
                  (chat-test-run-capability--capture
                   session 'kimi-code "k3-256k" "run-1" 1)))
             (chat-session-metadata-set session 'working-directory other)
             (cl-letf (((symbol-function 'chat-approval-authorize-async)
                        (lambda (&rest _args)
                          (cl-incf authorizations)
                          (ert-fail "stale execution reached authorization"))))
               (chat-tool-caller-execute-async
                '(:name "snapshot-tool" :arguments nil)
                session
                (lambda (event) (push event events))
                (lambda (value) (setq result value))
                #'ert-fail
                (list :run-id "run-1" :task-id "task-1"
                      :provider 'kimi-code :model "k3-256k"
                      :project-root temp-dir
                      :capability-snapshot snapshot
                      :capability-snapshot-id
                      (chat-run-capability-snapshot-id snapshot))
                session)))
           (should (zerop authorizations))
           (should (zerop executions))
           (should (string-match-p "capability-snapshot-stale" result))
           (let ((event (seq-find
                         (lambda (item)
                           (eq (plist-get item :error-type)
                               'capability-snapshot-stale))
                         events)))
             (should event)
             (should (memq 'workingDirectory
                           (plist-get event :changed-fields)))))
       (when (file-directory-p other)
         (delete-directory other t))))))

(ert-deftest chat-agent-freezes-tools-before-the-first-model-request ()
  "The request advertises the exact definitions stored on its snapshot."
  (let ((chat-tool-forge--registry (make-hash-table :test 'eq))
        events options run)
    (chat-test-register-tool
     (make-chat-forged-tool
      :id 'snapshot-tool :name "Snapshot Tool" :language 'elisp
      :owner 'test :sensitivity 'project :effects '(read)
      :parameters nil :compiled-function #'ignore :is-active t))
    (cl-letf (((symbol-function 'chat-llm-request-async)
               (lambda (_provider _messages success _error request-options)
                 (setq options request-options)
                 (funcall success '(:content "done"))
                 'stub-handle)))
      (setq run
            (chat-agent-start
             (list :provider 'kimi-code :model "k3-256k"
                   :messages
                   (list (make-chat-message
                          :id "user-1" :role :user :content "test"
                          :timestamp (current-time)))
                   :on-event (lambda (event) (push event events))))))
    (let* ((snapshot (chat-agent-run-state-capability-snapshot run))
           (ordered (nreverse events))
           (snapshot-position
            (seq-position ordered 'capability-snapshot
                          (lambda (event type)
                            (eq (plist-get event :type) type))))
           (turn-position
            (seq-position ordered 'turn-start
                          (lambda (event type)
                            (eq (plist-get event :type) type)))))
      (should (chat-run-capability-snapshot-p snapshot))
      (should snapshot-position)
      (should turn-position)
      (should (< snapshot-position turn-position))
      (should (equal (plist-get options :capability-snapshot-id)
                     (chat-run-capability-snapshot-id snapshot)))
      (should (equal (plist-get options :tools)
                     (chat-run-capability-snapshot-tool-definitions snapshot))))))

(ert-deftest chat-agent-recovers-work-plan-before-capability-freeze ()
  "Restart recovery cannot make the first ordinary tool call look stale."
  (chat-test-with-temp-dir
   (let* ((chat-work-plan--runtime-id "runtime-before-restart")
          (chat-tool-forge--registry (make-hash-table :test 'eq))
          (session
           (make-chat-session
            :id "restart-plan-session" :model-id 'kimi-code
            :model-name "k3-256k"
            :metadata `((root-directory . ,temp-dir)
                        (working-directory . ,temp-dir)
                        (activeTaskId . "old-task"))))
          (plan
           (chat-work-plan-create
            session "Continue after restart"
            '(((id . "change") (title . "Change")))))
          (requests 0)
          (executions 0)
          events
          run)
     (setq plan
           (chat-work-plan-transition-item
            session (chat-work-plan-id plan) 1 "change" 'in-progress))
     (let ((chat-work-plan--runtime-id "runtime-after-restart"))
       (chat-test-register-tool
        (make-chat-forged-tool
         :id 'snapshot-tool :name "Snapshot Tool" :language 'elisp
         :owner 'test :sensitivity 'project :effects '(read)
         :parameters nil
         :compiled-function (lambda () (cl-incf executions) "observed")
         :is-active t))
       (cl-letf (((symbol-function 'chat-llm-request-async)
                  (lambda (_provider _messages success _error _options)
                    (cl-incf requests)
                    (funcall
                     success
                     (if (= requests 1)
                         '(:content "" :tool-calls
                           ((:id "restart-tool-1" :name "snapshot-tool"
                             :arguments nil)))
                       '(:content "done")))
                    'stub-handle)))
         (setq run
               (chat-agent-start
                (list :provider 'kimi-code :model "k3-256k"
                      :session session :task-id "new-task"
                      :messages
                      (list
                       (make-chat-message
                        :id "user-1" :role :user :content "continue"
                        :timestamp (current-time)))
                      :on-event (lambda (event) (push event events))))))
       (should (= 2 requests))
       (should (= 1 executions))
       (should-not
        (seq-find
         (lambda (event)
           (eq 'capability-snapshot-stale (plist-get event :error-type)))
         events))
       (let* ((snapshot (chat-agent-run-state-capability-snapshot run))
              (facts (chat-run-capability-snapshot-facts snapshot))
              (plan-facts (alist-get 'plan facts)))
         (should (= 3 (alist-get 'revision plan-facts)))
         (should (equal "blocked" (alist-get 'status plan-facts))))))))

(ert-deftest chat-agent-stops-external-drift-before-the-next-request ()
  "A successful undeclared tool cannot absorb unrelated runtime drift."
  (chat-test-with-temp-dir
   (let* ((other (make-temp-file "chat-capability-other-" t))
          (chat-tool-forge--registry (make-hash-table :test 'eq))
          (session
           (make-chat-session
            :id "drift-session" :model-id 'kimi-code :model-name "k3-256k"
            :metadata `((root-directory . ,temp-dir)
                        (working-directory . ,temp-dir))))
          (requests 0)
          events
          run)
     (unwind-protect
         (progn
           (chat-test-register-tool
            (make-chat-forged-tool
             :id 'drift-tool :name "Drift Tool" :language 'elisp
             :owner 'test :sensitivity 'project
             :effects '(read)
             :compiled-function
             (lambda ()
               (chat-session-metadata-set session 'working-directory other)
               "observed")
             :is-active t))
           (cl-letf (((symbol-function 'chat-llm-request-async)
                      (lambda (_provider _messages success _error _options)
                        (cl-incf requests)
                        (funcall
                         success
                         '(:content "" :tool-calls
                           ((:id "drift-1" :name "drift-tool"
                             :arguments nil))))
                        'stub-handle)))
             (setq run
                   (chat-agent-start
                    (list :provider 'kimi-code :model "k3-256k"
                          :session session
                          :messages
                          (list
                           (make-chat-message
                            :id "user-1" :role :user :content "test"
                            :timestamp (current-time)))
                          :on-event (lambda (event) (push event events))))))
           (should (= requests 1))
           (should (chat-agent-run-state-done run))
           (should (eq (chat-agent-run-state-status run) 'stopped))
           (should (eq (chat-agent-run-state-reason run)
                       'capability-snapshot-stale))
           (let ((event
                  (seq-find
                   (lambda (item)
                     (eq (plist-get item :type) 'capability-snapshot-stale))
                   events)))
             (should event)
             (should (equal '(workingDirectory)
                            (plist-get event :changed-fields)))))
       (when (file-directory-p other)
         (delete-directory other t))))))

(ert-deftest chat-agent-revises-only-an-explicit-capability-transition ()
  "A declared tool-menu transition creates one immutable next revision."
  (let* ((chat-tool-forge--registry (make-hash-table :test 'eq))
         (session
          (make-chat-session
           :id "revision-session" :model-id 'kimi-code :model-name "k3-256k"))
         (run
          (chat-agent--run-create
           :provider 'kimi-code :model "k3-256k"
           :session session :execution-session session
           :run-id "revision-run" :task-id "revision-task"
           :native-tools t))
         events)
    (setf (chat-agent-run-state-on-event run)
          (lambda (event) (push event events)))
    (chat-test-register-tool
     (make-chat-forged-tool
      :id 'snapshot-tool :name "Snapshot Tool" :language 'elisp
      :owner 'test :sensitivity 'project :effects '(read)
      :compiled-function #'ignore :is-active t))
    (setf (chat-session-tool-config session)
          '(:advertised-tools (snapshot-tool)))
    (should (chat-agent--synchronize-capability-snapshot run))
    (let ((first (chat-agent-run-state-capability-snapshot run)))
      (chat-test-register-tool
       (make-chat-forged-tool
        :id 'second-tool :name "Second Tool" :language 'elisp
        :owner 'test :sensitivity 'project :effects '(read)
        :compiled-function #'ignore
        :capability-fields '(toolMenuVersion toolSchemas)
        :is-active t))
      (setf (chat-session-tool-config session)
            '(:advertised-tools (snapshot-tool second-tool)))
      (chat-agent--request-tool-capability-refresh
       run '(:name "second-tool"))
      (should (chat-agent--synchronize-capability-snapshot run))
      (let ((second (chat-agent-run-state-capability-snapshot run)))
        (should (= 1 (chat-run-capability-snapshot-revision first)))
        (should (= 2 (chat-run-capability-snapshot-revision second)))
        (should-not (equal (chat-run-capability-snapshot-id first)
                           (chat-run-capability-snapshot-id second)))
        (should
         (seq-find
          (lambda (event)
            (and (eq (plist-get event :type)
                     'capability-snapshot-replaced)
                 (equal '(toolMenuVersion toolSchemas)
                        (plist-get event :changed-fields))))
          events))))))

(provide 'test-chat-run-capability)
;;; test-chat-run-capability.el ends here
