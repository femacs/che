;;; test-che-run-capability.el --- Run capability snapshot tests -*- lexical-binding: t; -*-

(require 'ert)
(require 'cl-lib)
(require 'test-helper)
(require 'che-agent)
(require 'che-capability-packs)
(require 'che-run-capability)

(defun che-test-run-capability--tool-definitions (session)
  "Return the live provider tools for SESSION."
  (let ((che-tool-caller-current-session session))
    (che-tool-caller-provider-tools)))

(defun che-test-run-capability--capture
    (session provider model run-id revision &optional request-options)
  "Capture a test snapshot for SESSION and concrete model identity."
  (che-run-capability-capture
   :revision revision
   :run-id run-id
   :provider provider
   :model model
   :execution-session session
   :state-session session
   :task-id "task-1"
   :project-root (che-session-root-directory session)
   :request-options request-options
   :tool-definitions (che-test-run-capability--tool-definitions session)))

(defun che-test-run-capability--declare-model (provider model)
  "Declare an exact 256K context limit for a synthetic test model."
  (che-model-capabilities-register
   provider model '(:context-window 262144) 'user))

(ert-deftest che-run-capability-exclusions-fence-restart-with-unchanged-menu ()
  "An unadvertised denied tool cannot regain authority through restart/refresh."
  (che-test-with-temp-dir
   (let* ((che-session-auto-save nil)
          (che-tool-forge--registry (make-hash-table :test 'eq))
          (session (make-che-session
                    :id "exclusion-snapshot"
                    :tool-config '(:disabled-tools (future-write inspect future-write))
                    :metadata `((root-directory . ,temp-dir)
                                (working-directory . ,temp-dir))))
          (snapshot (che-test-run-capability--capture
                     session 'kimi-code "k3-256k" "run-exclusions" 1))
          (stored (che-run-capability-to-alist snapshot))
          (restored (che-run-capability-from-alist stored))
          events)
     (should (equal (alist-get 'toolExclusions
                              (che-run-capability-snapshot-facts restored))
                    ["future-write" "inspect"]))
     (setf (che-session-tool-config session) nil)
     (let* ((current (che-test-run-capability--capture
                      session 'kimi-code "k3-256k" "run-exclusions" 2))
            (run (che-agent--run-create
                  :run-id "run-exclusions" :capability-snapshot restored
                  :capability-snapshot-refresh-required
                  '(:reason tool-effect :allowed-fields (toolMenuVersion toolSchemas))
                  :on-event (lambda (event) (push event events)))))
       (should (equal (alist-get 'toolMenuVersion
                                (che-run-capability-snapshot-facts restored))
                      (alist-get 'toolMenuVersion
                                 (che-run-capability-snapshot-facts current))))
       (should (equal '(toolExclusions)
                      (che-run-capability-diff restored current)))
       (cl-letf (((symbol-function 'che-agent--capture-capability-snapshot)
                  (lambda (&rest _) current)))
         (should-not (che-agent--synchronize-capability-snapshot run)))
       (should (che-agent-run-state-done run))
       (should (seq-some
                (lambda (event)
                  (and (eq (plist-get event :type) 'agent-end)
                       (eq (plist-get event :reason) 'capability-snapshot-stale)))
                events))))))

(ert-deftest che-run-capability-freezes-exact-effective-model-profile ()
  "The immutable snapshot preserves exact tuning, limits and provenance."
  (che-test-with-temp-dir
   (let ((che-model-capabilities--registry nil)
         (che-model-discovery--cache (make-hash-table :test 'eq))
         (che-model-discovery--loaded t)
         (che-model-discovery-cache-file nil)
         (che-llm-providers nil)
         (che-llm-enabled-providers nil))
     (che-llm-register-provider
      'profile-provider :protocol 'openai :model "profile-model"
      :context-window 200
      :capabilities
      '(:context-window 200 :max-output-tokens 50
        :supported-options (:temperature :max-tokens)
        :fixed-options (:temperature 1)))
     (let* ((session
             (make-che-session
              :id "profile-session"
              :model-id 'profile-provider :model-name "profile-model"
              :metadata `((root-directory . ,temp-dir)
                          (working-directory . ,temp-dir))))
            (snapshot
             (che-test-run-capability--capture
              session 'profile-provider "profile-model" "profile-run" 1
              '(:max-tokens 20)))
            (profile
             (alist-get 'modelProfile
                        (che-run-capability-snapshot-facts snapshot)))
            (effective (alist-get 'effectiveOptions profile))
            (restored
             (che-run-capability-from-alist
              (che-run-capability-to-alist snapshot))))
       (should (equal "openai" (alist-get 'protocol profile)))
       (should (= 200 (alist-get 'contextWindow profile)))
       (should (= 1 (alist-get 'temperature effective)))
       (should (= 20 (alist-get 'max-tokens effective)))
       (should-not (che-run-capability-diff snapshot restored))
       (should
        (equal profile
               (alist-get
                'modelProfile
                (che-run-capability-public-facts restored))))))))

(ert-deftest che-run-capability-survives-session-json-roundtrip ()
  "A durable snapshot keeps its identity through the real JSON value shape."
  (che-test-with-temp-dir
   (let* ((session
           (make-che-session
            :id "snapshot-session"
            :model-id 'kimi-code :model-name "k3-256k"
            :metadata `((root-directory . ,temp-dir)
                        (working-directory . ,temp-dir))))
          (snapshot (che-test-run-capability--capture
                     session 'kimi-code "k3-256k" "run-json" 1))
          (stored (che-session--decoded-json-value
                   (json-parse-string
                    (json-encode (che-run-capability-to-alist snapshot))
                    :object-type 'hash-table :array-type 'array
                    :null-object nil :false-object :json-false)))
          (restored (che-run-capability-from-alist stored)))
     (should (equal (che-run-capability-snapshot-id snapshot)
                    (che-run-capability-snapshot-id restored)))
     (should-not (che-run-capability-diff snapshot restored)))))

(ert-deftest che-run-capability-rejects-unknown-durable-fields ()
  "Only the exact current capability snapshot shape is accepted."
  (che-test-with-temp-dir
   (let* ((session
           (make-che-session
            :id "snapshot-session"
            :metadata `((root-directory . ,temp-dir)
                        (working-directory . ,temp-dir))))
          (snapshot (che-test-run-capability--capture
                     session 'kimi-code "k3-256k" "run-shape" 1))
          (stored (che-run-capability-to-alist snapshot)))
     (should-error
      (che-run-capability-from-alist
       (append stored '((unexpected . t))))))))

(ert-deftest che-run-capability-preserves-strict-frozen-tool-schemas ()
  "Every frozen tool schema reaches the provider with exact JSON types."
  (let ((che-tool-forge--registry (make-hash-table :test 'eq))
        (che-llm-providers (copy-tree che-llm-providers))
        (che-model-capabilities--registry
         (copy-tree che-model-capabilities--registry)))
    (che-llm-register-provider
     'schema-provider :model "schema-model" :protocol 'openai
     :context-window 262144
     :capabilities '(:context-window 262144 :input-modalities (text)))
    (che-files-register-built-in-tools)
    (che-capability-register-tools)
    (let* ((snapshot
            (che-run-capability-capture
             :revision 1 :run-id "run-schema" :provider 'schema-provider
             :model "schema-model"
             :tool-definitions (che-tool-caller-provider-tools)))
           (stored (che-run-capability-to-alist snapshot))
           (restored (che-run-capability-from-alist stored))
           (frozen
            (che-run-capability-snapshot-tool-definitions restored))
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
            (che-llm-build-openai-compatible-request
             'schema-provider
             (list (make-che-message :role :user :content "Inspect"))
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

(ert-deftest che-run-capability-survives-string-keyed-runtime-sealing ()
  "A sealed in-process context cannot change an immutable snapshot identity."
  (che-test-with-temp-dir
   (let* ((session
           (make-che-session
            :id "snapshot-session"
            :model-id 'kimi-code :model-name "k3-256k"
            :metadata `((root-directory . ,temp-dir)
                        (working-directory . ,temp-dir))))
          (snapshot (che-test-run-capability--capture
                     session 'kimi-code "k3-256k" "run-string-keys" 1))
          (stored (che-run-intervention--json-value
                   (che-run-capability-to-alist snapshot)))
          (restored (che-run-capability-from-alist stored)))
     (should (equal (che-run-capability-snapshot-id snapshot)
                    (che-run-capability-snapshot-id restored)))
     (should-not (che-run-capability-diff snapshot restored)))))

(ert-deftest che-run-capability-rejects-tampered-durable-facts ()
  "Changing one sealed fact without its digest is rejected on restore."
  (che-test-with-temp-dir
   (let* ((session
           (make-che-session
            :id "snapshot-session"
            :metadata `((root-directory . ,temp-dir)
                        (working-directory . ,temp-dir))))
          (snapshot (che-test-run-capability--capture
                     session 'kimi-code "k3-256k" "run-tamper" 1))
          (stored (che-run-capability-to-alist snapshot))
          (facts (alist-get 'facts stored)))
     (setcdr (assq 'model facts) "changed-model")
     (should-error (che-run-capability-from-alist stored)))))

(ert-deftest che-run-capability-normalizes-inherited-approval-mode ()
  "An unsaved nil override and its persisted inherit form mean one authority."
  (che-test-with-temp-dir
   (let* ((session
           (make-che-session
            :id "snapshot-session"
            :approval-mode 'inherit
            :metadata `((root-directory . ,temp-dir)
                        (working-directory . ,temp-dir))))
          (before (che-test-run-capability--capture
                   session 'kimi-code "k3-256k" "run-approval" 1)))
     (setf (che-session-approval-mode session) 'inherit)
     (let ((after (che-test-run-capability--capture
                   session 'kimi-code "k3-256k" "run-approval" 1)))
       (should-not (che-run-capability-diff before after))))))

(ert-deftest che-run-capability-is-deterministic-and-keeps-secrets-private ()
  "Equal facts produce one id and public projection contains no secret/path."
  (che-test-with-temp-dir
   (let* ((secret "test-secret-that-must-never-be-projected")
          (che-model-capabilities--registry
           (copy-tree che-model-capabilities--registry))
          (che-llm-providers
           (cons (cons 'snapshot-provider
                       (list :model "snapshot-model" :protocol 'openai
                             :api-key secret))
                 che-llm-providers))
          (_declared
           (che-test-run-capability--declare-model
            'snapshot-provider "snapshot-model"))
          (session
           (make-che-session
            :id "snapshot-session"
            :model-id 'snapshot-provider
            :model-name "snapshot-model"
            :metadata `((root-directory . ,temp-dir)
                        (working-directory . ,temp-dir))))
          (left (che-test-run-capability--capture
                 session 'snapshot-provider "snapshot-model" "run-1" 1))
          (right (che-test-run-capability--capture
                  session 'snapshot-provider "snapshot-model" "run-1" 1))
          (public (prin1-to-string
                   (che-run-capability-public-facts left))))
     (should (equal (che-run-capability-snapshot-id left)
                    (che-run-capability-snapshot-id right)))
     (should-not (che-run-capability-diff left right))
     (should-not (string-match-p (regexp-quote secret) public))
     (should-not (string-match-p (regexp-quote temp-dir) public))
     (should (equal "inline-api-key"
                    (alist-get 'class
                               (alist-get
                                'credential
                                (che-run-capability-snapshot-facts left))))))))

(ert-deftest che-run-capability-tracks-authorization-use-consumption ()
  "Using exact authority changes facts even while its id remains live."
  (che-test-with-authorizations
   (che-test-with-temp-dir
    (let* ((che-model-capabilities--registry
            (copy-tree che-model-capabilities--registry))
           (che-llm-providers
            (cons '(snapshot-provider
                    :model "snapshot-model" :protocol openai)
                  che-llm-providers))
           (_declared
            (che-test-run-capability--declare-model
             'snapshot-provider "snapshot-model"))
           (session
            (make-che-session
             :id "snapshot-session"
             :metadata `((root-directory . ,temp-dir)
                         (working-directory . ,temp-dir))))
           (now (che-authorization--now-ms))
           (record
            (che-authorization-record-create
             :id "authorization-use" :source 'human
             :session-id "snapshot-session" :task-id "task-1"
             :repository-id (make-string 64 ?a) :operation "files_write"
             :resource-set-digest (make-string 64 ?b)
             :command-plan-digest (make-string 64 ?c)
             :created-at now :expires-at (+ now 60000) :remaining-uses 2
             :decision-evidence-id "permission:test")))
      (che-session-set-authorizations session (list record))
      (let ((before (che-test-run-capability--capture
                     session 'snapshot-provider "snapshot-model" "run-1" 1)))
        (che-authorization-consume record session)
        (let* ((after (che-test-run-capability--capture
                       session 'snapshot-provider "snapshot-model" "run-1" 1))
               (changed (che-run-capability-diff before after)))
          (should (memq 'authorizations changed))
          (should-not (memq 'authorizationIds changed))))))))

(ert-deftest che-run-capability-identifies-each-stale-owner ()
  "Directory, schema, backend, credential, workspace and plan drift are named."
  (che-test-with-temp-dir
   (let* ((other (make-temp-file "che-capability-other-" t))
          (che-tool-forge--registry (make-hash-table :test 'eq))
          (che-workspace--registry (make-hash-table :test 'equal))
          (che-model-capabilities--registry
           (copy-tree che-model-capabilities--registry))
          (che-llm-providers
           (cons (cons 'snapshot-provider
                       '(:model "snapshot-model" :protocol openai
                         :api-key "configured"))
                 che-llm-providers))
          (_declared
           (che-test-run-capability--declare-model
            'snapshot-provider "snapshot-model"))
          (session
           (make-che-session
            :id "snapshot-session"
            :created-at (current-time) :updated-at (current-time)
            :model-id 'snapshot-provider
            :model-name "snapshot-model"
            :metadata `((root-directory . ,temp-dir)
                        (working-directory . ,temp-dir))))
          expected)
     (unwind-protect
         (progn
           (che-test-register-tool
            (make-che-forged-tool
             :id 'snapshot-tool :name "Snapshot Tool" :language 'elisp
             :owner 'test :sensitivity 'project :effects '(read)
             :parameters '((:name "value" :type "string" :required t))
             :compiled-function #'identity :is-active t))
           (setq expected
                 (che-test-run-capability--capture
                  session 'snapshot-provider "snapshot-model" "run-1" 1))
           (che-session-metadata-set session 'working-directory other)
           (setf (che-forged-tool-parameters
                  (che-tool-forge-get 'snapshot-tool))
                 '((:name "value" :type "number" :required t)))
           (che-execution-register-backend
            (che-execution-backend-create
             :id 'snapshot-test-backend
             :capabilities
             (che-execution-capabilities-create
              :filesystem 'scoped :network 'controlled
              :environment 'explicit :timeout t :process-tree-cleanup t
              :platform system-type :availability "test")
             :start-function #'ignore))
           (setcdr (assq 'snapshot-provider che-llm-providers)
                   '(:model "snapshot-model" :protocol openai))
           (let ((now (che-authorization--now-ms)))
             (che-session-set-authorizations
              session
              (list
               (che-authorization-record-create
                :id "authorization-1" :source 'human
                :session-id (che-session-id session) :task-id "task-1"
                :repository-id (make-string 64 ?a)
                :operation "snapshot-tool"
                :resource-set-digest (make-string 64 ?b)
                :command-plan-digest (make-string 64 ?c)
                :created-at now :expires-at (+ now 60000)
                :remaining-uses 1
                :decision-evidence-id "permission:test"))))
           (puthash
            (che-session-id session)
            (che-workspace-create-record
             :id "workspace-1" :session-id (che-session-id session)
             :source-root temp-dir :path other :base-revision "base-1")
            che-workspace--registry)
           (che-test-plan-mutate #'che-work-plan-create
            session "test"
            '(((title . "Test item")
               (acceptance . "It passes")))
            :task-id "task-1")
           (let ((changed
                  (che-run-capability-diff
                   expected
                   (che-test-run-capability--capture
                    session 'snapshot-provider "snapshot-model" "run-1" 1))))
             (dolist (field '(workingDirectory toolMenuVersion toolSchemas
                              executionBackends credential authorizationIds
                              authorizations
                              workspace plan))
               (should (memq field changed)))))
       (remhash 'snapshot-test-backend che-execution--backends)
       (when (file-directory-p other)
         (delete-directory other t))))))

(ert-deftest che-tool-caller-refuses-stale-snapshot-before-authorization ()
  "Unrecorded drift reaches neither approval nor the tool implementation."
  (che-test-with-temp-dir
   (let* ((other (make-temp-file "che-capability-other-" t))
          (che-tool-forge--registry (make-hash-table :test 'eq))
          (session
           (make-che-session
            :id "snapshot-session" :model-id 'kimi-code :model-name "k3-256k"
            :metadata `((root-directory . ,temp-dir)
                        (working-directory . ,temp-dir))))
          (executions 0)
          (authorizations 0)
          events
          result)
     (unwind-protect
         (progn
           (che-test-register-tool
            (make-che-forged-tool
             :id 'snapshot-tool :name "Snapshot Tool" :language 'elisp
             :owner 'test :sensitivity 'project :effects '(read)
             :compiled-function
             (lambda () (cl-incf executions) "ran")
             :is-active t))
           (let ((snapshot
                  (che-test-run-capability--capture
                   session 'kimi-code "k3-256k" "run-1" 1)))
             (che-session-metadata-set session 'working-directory other)
             (cl-letf (((symbol-function 'che-approval-authorize-async)
                        (lambda (&rest _args)
                          (cl-incf authorizations)
                          (ert-fail "stale execution reached authorization"))))
               (che-tool-caller-execute-async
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
                      (che-run-capability-snapshot-id snapshot))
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

(ert-deftest che-agent-freezes-tools-before-the-first-model-request ()
  "The request advertises the exact definitions stored on its snapshot."
  (let ((che-tool-forge--registry (make-hash-table :test 'eq))
        events options run)
    (che-test-register-tool
     (make-che-forged-tool
      :id 'snapshot-tool :name "Snapshot Tool" :language 'elisp
      :owner 'test :sensitivity 'project :effects '(read)
      :parameters nil :compiled-function #'ignore :is-active t))
    (cl-letf (((symbol-function 'che-llm-request-async)
               (lambda (_provider _messages success _error request-options)
                 (setq options request-options)
                 (funcall success '(:content "done"))
                 'stub-handle)))
      (setq run
            (che-agent-start
             (list :provider 'kimi-code :model "k3-256k"
                   :messages
                   (list (make-che-message
                          :id "user-1" :role :user :content "test"
                          :timestamp (current-time)))
                   :on-event (lambda (event) (push event events))))))
    (let* ((snapshot (che-agent-run-state-capability-snapshot run))
           (ordered (nreverse events))
           (snapshot-position
            (seq-position ordered 'capability-snapshot
                          (lambda (event type)
                            (eq (plist-get event :type) type))))
           (turn-position
            (seq-position ordered 'turn-start
                          (lambda (event type)
                            (eq (plist-get event :type) type)))))
      (should (che-run-capability-snapshot-p snapshot))
      (should snapshot-position)
      (should turn-position)
      (should (< snapshot-position turn-position))
      (should (equal (plist-get options :capability-snapshot-id)
                     (che-run-capability-snapshot-id snapshot)))
      (should (equal (plist-get options :tools)
                     (che-run-capability-snapshot-tool-definitions snapshot))))))

(ert-deftest che-agent-recovers-work-plan-before-capability-freeze ()
  "Restart recovery cannot make the first ordinary tool call look stale."
  (che-test-with-temp-dir
   (let* ((che-work-plan--runtime-id "runtime-before-restart")
          (che-tool-forge--registry (make-hash-table :test 'eq))
          (session
           (make-che-session
            :id "restart-plan-session" :created-at (current-time)
            :updated-at (current-time) :model-id 'kimi-code
            :model-name "k3-256k"
            :metadata `((root-directory . ,temp-dir)
                        (working-directory . ,temp-dir)
                        (activeTaskId . "old-task"))))
          (plan
           (che-test-plan-mutate #'che-work-plan-create
            session "Continue after restart"
            '(((id . "change") (title . "Change")))))
          (requests 0)
          (executions 0)
          events
          run)
     (setq plan
           (che-test-plan-mutate #'che-work-plan-transition-item
            session (che-work-plan-id plan) 1 "change" 'in-progress))
     (let ((che-work-plan--runtime-id "runtime-after-restart"))
       (che-test-register-tool
        (make-che-forged-tool
         :id 'snapshot-tool :name "Snapshot Tool" :language 'elisp
         :owner 'test :sensitivity 'project :effects '(read)
         :parameters nil
         :compiled-function (lambda () (cl-incf executions) "observed")
         :is-active t))
       (cl-letf (((symbol-function 'che-llm-request-async)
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
               (che-agent-start
                (list :provider 'kimi-code :model "k3-256k"
                      :session session :task-id "new-task"
                      :messages
                      (list
                       (make-che-message
                        :id "user-1" :role :user :content "continue"
                        :timestamp (current-time)))
                      :on-event (lambda (event) (push event events)))))
         (che-test-store-wait (lambda () (che-agent-run-state-done run))))
       (should (= 2 requests))
       (should (= 1 executions))
       (should-not
        (seq-find
         (lambda (event)
           (eq 'capability-snapshot-stale (plist-get event :error-type)))
         events))
       (let* ((snapshot (che-agent-run-state-capability-snapshot run))
              (facts (che-run-capability-snapshot-facts snapshot))
              (plan-facts (alist-get 'plan facts)))
         (should (= 3 (alist-get 'revision plan-facts)))
         (should (equal "blocked" (alist-get 'status plan-facts))))))))

(defun che-test-capability--initialization-observer-control (stage operation)
  "Assert native STAGE publication settles OPERATION before capability dispatch."
  (che-test-with-temp-dir
   (let* ((che-tool-forge--registry (make-hash-table :test 'eq))
          (session (make-che-session
                    :id "observer-recovery-session" :created-at (current-time)
                    :updated-at (current-time) :model-id 'kimi-code
                    :model-name "k3-256k"
                    :metadata `((root-directory . ,temp-dir)
                                (working-directory . ,temp-dir)
                                (activeTaskId . "old-task"))))
          (che-work-plan--runtime-id "observer-old-runtime")
          (requests 0) (controls 0) events run)
     (when (eq stage 'plan)
       (let ((plan (che-test-plan-mutate
                    #'che-work-plan-create session "Recover safely"
                    '(((id . "change") (title . "Change"))))))
         (che-test-plan-mutate #'che-work-plan-transition-item
                              session (che-work-plan-id plan) 1 "change" 'in-progress)))
     (let* ((che-work-plan--runtime-id "observer-new-runtime")
            (control
             (lambda ()
               (when (= 0 controls)
                 (cl-incf controls)
                 (pcase operation
                   ('pause (che-agent-pause run "initialization-pause"))
                   ('hold (che-agent-hold run "initialization-hold"))
                   ('cancel (che-agent-cancel run))))))
            (che-event-observer-functions
             (cons (lambda (event)
                     (when (and (eq stage 'plan)
                                (eq (che-event-type event) 'plan-item-blocked)
                                (equal (che-event-session-id event) (che-session-id session)))
                       (funcall control)))
                   che-event-observer-functions))
            (che-session-after-save-functions
             (cons (lambda (saved)
                     (when (and (eq stage 'target)
                                (equal (che-session-id saved) (che-session-id session))
                                (che-work-target-active saved))
                       (funcall control)))
                   che-session-after-save-functions)))
       (cl-letf (((symbol-function 'che-llm-request-async)
                  (lambda (_provider _messages success _error _options)
                    (cl-incf requests)
                    (funcall success '(:content "done"))
                    'observer-model-handle)))
         (setq run (che-agent-start
                    (list :provider 'kimi-code :model "k3-256k"
                          :session session :task-id "old-task" :max-steps 3
                          :on-event (lambda (event) (push event events))
                          :messages (list (make-che-message
                                           :id "observer-input" :role :user
                                           :content "continue" :timestamp (current-time))))))
         (if (eq operation 'cancel)
             (progn
               (che-test-store-wait (lambda () (che-agent-run-state-done run)))
               (should (eq 'cancelled (che-agent-run-state-status run)))
               (should (= 0 requests))
               (should-not (che-agent-run-state-capability-snapshot run)))
           (let ((expected (if (eq operation 'pause) 'paused 'held)))
             (che-test-store-wait
              (lambda ()
                (when-let* ((record (che-run-intervention-current
                                    session (che-agent-run-state-run-id run))))
                  (eq expected (che-run-intervention-state record)))))
             (should (= 0 requests))
             (should-not (che-agent-run-state-capability-snapshot run))
             (should (functionp (che-agent-run-state-intervention-continuation run)))
             (should (che-agent-resume run "initialization-resume"))
             (che-test-store-wait (lambda () (che-agent-run-state-done run)))
             (should (= 1 requests))
             (if (eq stage 'plan)
                 (progn
                   (should (eq 'stopped (che-agent-run-state-status run)))
                   (should (seq-find
                            (lambda (event)
                              (and (eq 'agent-end (plist-get event :type))
                                   (eq 'work-plan-blocked (plist-get event :reason))))
                            events)))
               (should (eq 'completed (che-agent-run-state-status run))))
             (should (che-work-target-active session))
             (when (eq stage 'plan)
               (let ((facts (che-run-capability-snapshot-facts
                             (che-agent-run-state-capability-snapshot run))))
                 (should (= 3 (alist-get 'revision (alist-get 'plan facts))))))))
         (should (= 1 controls)))))))

(ert-deftest che-agent-plan-initialization-observer-pause-before-freeze ()
  "Native plan acknowledgement preserves observer pause authority."
  (che-test-capability--initialization-observer-control 'plan 'pause))

(ert-deftest che-agent-plan-initialization-observer-hold-before-freeze ()
  "Native plan acknowledgement preserves observer hold authority."
  (che-test-capability--initialization-observer-control 'plan 'hold))

(ert-deftest che-agent-plan-initialization-observer-cancel-before-freeze ()
  "Native plan acknowledgement preserves observer cancel authority."
  (che-test-capability--initialization-observer-control 'plan 'cancel))

(ert-deftest che-agent-target-initialization-observer-pause-before-freeze ()
  "Native target acknowledgement preserves observer pause authority."
  (che-test-capability--initialization-observer-control 'target 'pause))

(ert-deftest che-agent-target-initialization-observer-hold-before-freeze ()
  "Native target acknowledgement preserves observer hold authority."
  (che-test-capability--initialization-observer-control 'target 'hold))

(ert-deftest che-agent-target-initialization-observer-cancel-before-freeze ()
  "Native target acknowledgement preserves observer cancel authority."
  (che-test-capability--initialization-observer-control 'target 'cancel))

(ert-deftest che-agent-stops-external-drift-before-the-next-request ()
  "A successful undeclared tool cannot absorb unrelated runtime drift."
  (che-test-with-temp-dir
   (let* ((other (make-temp-file "che-capability-other-" t))
          (che-tool-forge--registry (make-hash-table :test 'eq))
          (session
           (make-che-session
            :id "drift-session" :created-at (current-time)
            :updated-at (current-time) :model-id 'kimi-code :model-name "k3-256k"
            :metadata `((root-directory . ,temp-dir)
                        (working-directory . ,temp-dir))))
          (requests 0)
          events
          run)
     (unwind-protect
         (progn
           (che-test-register-tool
            (make-che-forged-tool
             :id 'drift-tool :name "Drift Tool" :language 'elisp
             :owner 'test :sensitivity 'project
             :effects '(read)
             :compiled-function
             (lambda ()
               (che-session-metadata-set session 'working-directory other)
               "observed")
             :is-active t))
           (cl-letf (((symbol-function 'che-llm-request-async)
                      (lambda (_provider _messages success _error _options)
                        (cl-incf requests)
                        (funcall
                         success
                         '(:content "" :tool-calls
                           ((:id "drift-1" :name "drift-tool"
                             :arguments nil))))
                        'stub-handle)))
             (setq run
                   (che-agent-start
                    (list :provider 'kimi-code :model "k3-256k"
                          :session session
                          :messages
                          (list
                           (make-che-message
                            :id "user-1" :role :user :content "test"
                            :timestamp (current-time)))
                          :on-event (lambda (event) (push event events)))))
             (che-test-store-wait (lambda () (che-agent-run-state-done run))))
           (should (= requests 1))
           (should (che-agent-run-state-done run))
           (should (eq (che-agent-run-state-status run) 'stopped))
           (should (eq (che-agent-run-state-reason run)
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

(ert-deftest che-agent-revises-only-an-explicit-capability-transition ()
  "A declared tool-menu transition creates one immutable next revision."
  (let* ((che-tool-forge--registry (make-hash-table :test 'eq))
         (session
          (make-che-session
           :id "revision-session" :model-id 'kimi-code :model-name "k3-256k"))
         (run
          (che-agent--run-create
           :provider 'kimi-code :model "k3-256k"
           :session session :execution-session session
           :run-id "revision-run" :task-id "revision-task"
           :native-tools t))
         events)
    (setf (che-agent-run-state-on-event run)
          (lambda (event) (push event events)))
    (che-test-register-tool
     (make-che-forged-tool
      :id 'snapshot-tool :name "Snapshot Tool" :language 'elisp
      :owner 'test :sensitivity 'project :effects '(read)
      :compiled-function #'ignore :is-active t))
    (setf (che-session-tool-config session)
          '(:advertised-tools (snapshot-tool)))
    (should (che-agent--synchronize-capability-snapshot run))
    (let ((first (che-agent-run-state-capability-snapshot run)))
      (che-test-register-tool
       (make-che-forged-tool
        :id 'second-tool :name "Second Tool" :language 'elisp
        :owner 'test :sensitivity 'project :effects '(read)
        :compiled-function #'ignore
        :capability-fields '(toolMenuVersion toolSchemas)
        :is-active t))
      (setf (che-session-tool-config session)
            '(:advertised-tools (snapshot-tool second-tool)))
      (che-agent--request-tool-capability-refresh
       run '(:name "second-tool"))
      (should (che-agent--synchronize-capability-snapshot run))
      (let ((second (che-agent-run-state-capability-snapshot run)))
        (should (= 1 (che-run-capability-snapshot-revision first)))
        (should (= 2 (che-run-capability-snapshot-revision second)))
        (should-not (equal (che-run-capability-snapshot-id first)
                           (che-run-capability-snapshot-id second)))
        (should
         (seq-find
          (lambda (event)
            (and (eq (plist-get event :type)
                     'capability-snapshot-replaced)
                 (equal '(toolMenuVersion toolSchemas)
                        (plist-get event :changed-fields))))
          events))))))

(defun che-test-run-capability--empty-object-tool ()
  "Return one native no-argument tool with explicit JSON types."
  (vector `((type . "function")
            (function . ((name . "no_arguments")
                         (description . "Observe the date")
                         (parameters . ((type . "object")
                                        (properties . ,(make-hash-table :test 'equal))
                                        (required . [])
                                        (additionalProperties . :json-false))))))))

(ert-deftest che-run-capability-session-roundtrip-preserves-empty-schema-objects ()
  "Exercise real Session JSONL persistence, not an in-memory snapshot copy."
  (che-test-with-temp-dir
   (let* ((session (che-session-create "Schema roundtrip" 'kimi-code "k3-256k"))
          (snapshot (che-run-capability-capture
                     :revision 1 :run-id "schema-roundtrip" :provider 'kimi-code
                     :model "k3-256k"
                     :tool-definitions (che-test-run-capability--empty-object-tool))))
     (che-session-metadata-set session 'capturedCapability
                               (che-run-capability-to-alist snapshot))
     (che-session-save-state session)
     (let* ((loaded (che-session-load (che-session-id session)))
            (restored (che-run-capability-from-alist
                       (che-session-metadata-get loaded 'capturedCapability)))
            (tool (aref (che-run-capability-snapshot-tool-definitions restored) 0))
            (schema (alist-get 'parameters (alist-get 'function tool))))
       (should (equal "{}" (json-encode (alist-get 'properties schema))))
       (should (equal "[]" (json-encode (alist-get 'required schema))))
       (should (eq :json-false (alist-get 'additionalProperties schema)))
       (should (equal (che-run-capability-snapshot-id snapshot)
                      (che-run-capability-snapshot-id restored)))))))

(ert-deftest che-run-capability-digest-distinguishes-null-and-empty-object ()
  (should-not (equal (che-run-capability--digest nil)
                     (che-run-capability--digest (make-hash-table :test 'equal)))))

(ert-deftest che-run-capability-refuses-definitions-not-bound-to-facts ()
  "A changed schema must not be adopted under the frozen capability facts."
  (let* ((snapshot (che-run-capability-capture
                    :revision 1 :run-id "schema-boundary" :provider 'kimi-code
                    :model "k3-256k"
                    :tool-definitions (che-test-run-capability--empty-object-tool)))
         (stored (che-run-capability-to-alist snapshot))
         (tool (aref (alist-get 'toolDefinitions stored) 0)))
    (setf (alist-get 'properties (alist-get 'parameters (alist-get 'function tool))) nil)
    (should-error (che-run-capability-from-alist stored))))

(ert-deftest che-run-capability-workspace-cleanliness-preserves-authority ()
  "A persisted dirty snapshot permits the same owned workspace after commit."
  (che-test-with-temp-dir
   (let* ((session (make-che-session :id "cleanliness-session"
                                    :metadata `((root-directory . ,temp-dir)
                                                (working-directory . ,temp-dir))))
          (workspace (che-workspace-create-record
                      :id "workspace-clean" :session-id "cleanliness-session"
                      :source-root temp-dir :path temp-dir :base-revision "base-1"
                      :status 'dirty :dirty t)))
     (cl-letf (((symbol-function 'che-workspace-get) (lambda (_) workspace)))
       (let ((before (che-run-capability-from-alist
                      (che-run-capability-to-alist
                       (che-test-run-capability--capture
                        session 'kimi-code "k3-256k" "run-clean" 1)))))
         (setf (che-workspace-status workspace) 'owned-active
               (che-workspace-dirty workspace) nil)
         (let ((after (che-test-run-capability--capture
                       session 'kimi-code "k3-256k" "run-clean" 2)))
           (should-not (che-run-capability-diff before after))
           (should-not (che-run-capability-diff after before))
           (should (equal "dirty" (alist-get 'status
                                            (alist-get 'workspace
                                                       (che-run-capability-snapshot-facts before)))))
           (let ((run (che-agent--run-create :capability-snapshot before)))
             (cl-letf (((symbol-function 'che-agent--capture-capability-snapshot)
                        (lambda (&rest _) after)))
               (should (che-agent--synchronize-capability-snapshot run)))
             (should-not (che-agent-run-state-done run)))))))))

(ert-deftest che-run-capability-workspace-identity-and-loss-remain-drift ()
  "Cleanliness equivalence never absorbs ownership, route or availability drift."
  (let* ((facts '((workspace . ((id . "workspace-1") (status . "dirty")
                               (path . "/owned/") (sourceRoot . "/source/")
                               (baseRevision . "base-1") (dirty . t)))))
         (before (che-run-capability-snapshot-create-record :facts facts)))
    (dolist (change '((id . "workspace-2") (path . "/elsewhere/")
                      (sourceRoot . "/other/") (baseRevision . "base-2")
                      (status . "missing") (status . "foreign")
                      (status . "released")))
      (let ((after-facts (copy-tree facts)))
        (setcdr (assq (car change) (alist-get 'workspace after-facts)) (cdr change))
        (should (equal '(workspace)
                       (che-run-capability-diff
                        before (che-run-capability-snapshot-create-record :facts after-facts))))))
    (should (equal '(workspace)
                   (che-run-capability-diff
                    before (che-run-capability-snapshot-create-record :facts '((workspace))))))))

(provide 'test-che-run-capability)
;;; test-che-run-capability.el ends here
