;;; test-che-connection-profile.el --- Connection profile tests -*- lexical-binding: t; -*-

(require 'ert)
(require 'test-helper)
(require 'che-agent)
(require 'che-connection-profile)

(defmacro che-connection-profile-test--isolated (&rest body)
  "Run BODY with a private profile store and provider registry."
  `(che-test-with-temp-dir
    (let ((che-connection-profile-file
           (expand-file-name "connection-profiles.json" temp-dir))
          (che-connection-profile--loaded-p nil)
          (che-connection-profile--profiles nil)
          (che-connection-profile--application-default nil)
          (che-connection-profile--provider-bindings nil)
          (che-llm-providers nil)
          (che-llm-enabled-providers nil)
          (che-model-capabilities--registry nil)
          (che-model-discovery--cache (make-hash-table :test 'eq))
          (che-model-discovery--loaded t)
          (che-model-discovery-cache-file nil))
      (che-llm-register-provider
       'fixture :name "Fixture" :base-url "https://registered.example/v1"
       :request-path "/chat/completions" :protocol 'openai
       :context-window 262144
       :model "fixture-model" :api-key "must-not-reach-profile-store"
       :capabilities '(:stream t :tools t :reasoning t
                       :context-window 262144
                       :input-modalities (text)))
      ,@body)))

(defun che-connection-profile-test--create (id endpoint)
  "Create profile ID for fixture ENDPOINT."
  (che-connection-profile-create
   id 'fixture 'openai endpoint :auth-source-host (concat id "-auth")))

(ert-deftest che-connection-profile-store-is-private-strict-and-reloadable ()
  "Profiles and provider bindings survive a strict private-store reload."
  (che-connection-profile-test--isolated
   (let ((profile
          (che-connection-profile-test--create
           "provider-profile" "https://provider.example/v1")))
     (che-connection-profile-bind-provider 'fixture
                                            (che-connection-profile-id profile))
     (should (= #o600 (file-modes che-connection-profile-file)))
     (should-not
      (string-match-p
       "schemaVersion"
       (with-temp-buffer
         (insert-file-contents che-connection-profile-file)
         (buffer-string))))
     (should-not
      (string-match-p
       "must-not-reach-profile-store"
       (with-temp-buffer
         (insert-file-contents che-connection-profile-file)
         (buffer-string))))
     (che-connection-profile-reset-cache)
     (let ((resolved
            (che-connection-profile-resolve 'fixture "fixture-model")))
       (should (equal "provider-profile" (plist-get resolved :id)))
       (should (eq 'provider (plist-get resolved :source)))
       (should (equal "https://provider.example/v1"
                      (plist-get resolved :endpoint)))))))

(ert-deftest che-connection-profile-rejects-noncanonical-store-fields ()
  "The profile store accepts only the current exact field set."
  (che-connection-profile-test--isolated
   (with-temp-file che-connection-profile-file
     (insert
      "{\"schemaVersion\":1,\"applicationDefault\":null,\"providerBindings\":[],\"profiles\":[]}\n"))
   (should-error (che-connection-profile--load)
                 :type 'che-connection-profile-invalid)))

(ert-deftest che-connection-profile-resolution-uses-whole-profile-precedence ()
  "Run, session, provider and application selections have exact precedence."
  (che-connection-profile-test--isolated
   (dolist (entry '(("application" . "https://application.example/v1")
                    ("provider" . "https://provider.example/v1")
                    ("session" . "https://session.example/v1")
                    ("run" . "https://run.example/v1")))
     (che-connection-profile-test--create (car entry) (cdr entry)))
   (che-connection-profile-bind-application "application")
   (let ((session
          (make-che-session
           :id "connection-session" :model-id 'fixture
           :model-name "fixture-model" :created-at (current-time)
           :updated-at (current-time) :messages nil :metadata nil)))
     (should (equal "application"
                    (plist-get
                     (che-connection-profile-resolve
                      'fixture "fixture-model" nil session)
                     :id)))
     (che-connection-profile-bind-provider 'fixture "provider")
     (should (equal "provider"
                    (plist-get
                     (che-connection-profile-resolve
                      'fixture "fixture-model" nil session)
                     :id)))
     (che-session-metadata-set session 'connection-profile-id "session")
     (should (equal "session"
                    (plist-get
                     (che-connection-profile-resolve
                      'fixture "fixture-model" nil session)
                     :id)))
     (let ((resolved
            (che-connection-profile-resolve
             'fixture "fixture-model" '(:connection-profile-id "run") session)))
       (should (equal "run" (plist-get resolved :id)))
       (should (eq 'run (plist-get resolved :source)))
       (should (equal "https://run.example/v1"
                      (plist-get resolved :endpoint)))))))

(ert-deftest che-connection-profile-rejects-invalid-network-contracts ()
  "TLS, proxy and provider identity errors fail before dispatch."
  (che-connection-profile-test--isolated
   (should-error
    (che-connection-profile-create
     "bad-tls" 'fixture 'openai "https://fixture.example/v1"
     :tls-policy 'plain)
    :type 'che-connection-profile-invalid)
   (should-error
    (che-connection-profile-create
     "bad-proxy" 'fixture 'openai "https://fixture.example/v1"
     :proxy-mode 'explicit :proxy-scheme 'http :proxy-host "proxy.example")
    :type 'che-connection-profile-invalid)
   (che-connection-profile-create
    "wrong-provider" 'other 'openai "https://fixture.example/v1")
   (should-error
    (che-connection-profile-resolve
     'fixture "fixture-model" '(:connection-profile-id "wrong-provider"))
    :type 'che-connection-profile-invalid)))

(ert-deftest che-connection-profile-update-clears-explicit-proxy-fields ()
  "Changing away from an explicit proxy leaves no stale proxy facts."
  (che-connection-profile-test--isolated
   (let* ((profile
           (che-connection-profile-create
            "mutable" 'fixture 'openai "https://fixture.example/v1"
            :proxy-mode 'explicit :proxy-scheme 'http
            :proxy-host "proxy.example" :proxy-port 8080
            :proxy-auth-source-host "proxy-auth"))
          (updated
           (che-connection-profile-update
            "mutable" (che-connection-profile-revision profile)
            :proxy-mode 'direct :auth-source-host nil)))
     (should (eq 'direct (che-connection-profile-proxy-mode updated)))
     (should-not (che-connection-profile-proxy-scheme updated))
     (should-not (che-connection-profile-proxy-host updated))
     (should-not (che-connection-profile-proxy-port updated))
     (should-not (che-connection-profile-proxy-auth-source-host updated))
     (should-not (che-connection-profile-auth-source-host updated)))))

(ert-deftest che-connection-profile-applies-request-local-endpoint-and-auth-owner ()
  "A frozen profile replaces mutable provider connection owners on a copy."
  (che-connection-profile-test--isolated
   (let* ((registered (che-llm-get-provider-config 'fixture))
          (resolved
           (che-connection-profile--resolved
            (che-connection-profile-create
             "request-local" 'fixture 'openai
             "https://frozen.example/v1"
             :auth-source-host "frozen-auth")
            'run))
          (effective
           (che-connection-profile-apply-provider-config
            resolved registered)))
     (should (equal "https://frozen.example/v1"
                    (plist-get effective :base-url)))
     (should (equal '("https://frozen.example/v1")
                    (plist-get effective :base-urls)))
     (should (equal "frozen-auth"
                    (plist-get effective :auth-source-host)))
     (should-not (plist-get effective :api-key))
     (should-not (plist-get effective :api-key-fn))
     (should (equal "must-not-reach-profile-store"
                    (plist-get registered :api-key)))
     (should-not (eq registered effective)))))

(defun che-connection-profile-test--provider-key ()
  "Return the key owned by the fixture provider registration."
  "provider-owned-key")

(ert-deftest che-connection-profile-registration-baseline-keeps-provider-key-owner ()
  "A registration fallback host never becomes an explicit credential override."
  (che-connection-profile-test--isolated
   (che-llm-register-provider
    'fallback :name "Fallback" :base-url "https://fallback.example/v1"
    :request-path "/chat/completions" :protocol 'openai
    :model "fallback-model" :auth-source-host "fallback-auth"
    :api-key-fn #'che-connection-profile-test--provider-key)
   (let* ((registered (che-llm-get-provider-config 'fallback))
          (resolved
           (che-connection-profile-resolve 'fallback "fallback-model"))
          (effective
           (che-connection-profile-apply-provider-config
            resolved registered)))
     (should (eq 'provider-registration (plist-get resolved :source)))
     (should (equal "fallback-auth" (plist-get effective :auth-source-host)))
     (should (eq #'che-connection-profile-test--provider-key
                 (plist-get effective :api-key-fn)))
     (should (equal "provider-owned-key"
                    (che-llm--get-api-key 'fallback effective))))))

(ert-deftest che-connection-profile-offline-stops-model-transport-preflight ()
  "An offline profile produces one error without starting transport."
  (che-connection-profile-test--isolated
   (che-connection-profile-create
    "offline" 'fixture 'openai "https://fixture.example/v1"
    :network-policy 'offline)
   (let (events dispatched)
     (cl-letf (((symbol-function 'che-llm-request-async)
                (lambda (&rest _args) (setq dispatched t))))
       (che-model-request-events
        'fixture nil (lambda (event) (push event events))
        '(:stream nil :connection-profile-id "offline")))
     (should-not dispatched)
     (should (equal '(error)
                    (mapcar #'che-model-event-type (nreverse events)))))))

(ert-deftest che-connection-profile-is-frozen-into-agent-capability ()
  "An Agent request reuses the resolved profile captured by its snapshot."
  (che-connection-profile-test--isolated
   (che-connection-profile-test--create
    "frozen" "https://frozen.example/v1")
   (let* ((session
           (make-che-session
            :id "connection-session" :model-id 'fixture
            :model-name "fixture-model" :created-at (current-time)
            :updated-at (current-time) :messages nil
            :metadata '((connection-profile-id . "frozen"))))
          (run
           (che-agent--run-create
            :provider 'fixture :model "fixture-model" :session session
            :execution-session session :run-id "connection-run"
            :task-id "connection-task" :step 1 :max-steps 8 :step-budget 8
            :native-tools nil :request-options nil)))
     (should (che-agent--synchronize-capability-snapshot run))
     (let* ((snapshot (che-agent-run-state-capability-snapshot run))
            (facts (che-run-capability-snapshot-facts snapshot))
            (connection (alist-get 'connectionProfile facts))
            (options (che-agent--options-for-turn run)))
       (should (equal "frozen" (alist-get 'id connection)))
       (should (equal (alist-get 'digest connection)
                      (plist-get (plist-get options :connection-profile)
                                 :digest)))
       (should (eq session (plist-get options :connection-session)))))))

(ert-deftest che-connection-profile-restart-refuses-profile-drift ()
  "Restart rehydration fails before using a changed private profile."
  (che-connection-profile-test--isolated
   (let* ((profile
           (che-connection-profile-test--create
            "restart" "https://restart.example/v1"))
          (session
           (make-che-session
            :id "restart-session" :model-id 'fixture
            :model-name "fixture-model" :created-at (current-time)
            :updated-at (current-time) :messages nil
            :metadata '((connection-profile-id . "restart"))))
          (run
           (che-agent--run-create
            :provider 'fixture :model "fixture-model" :session session
            :execution-session session :run-id "restart-run"
            :task-id "restart-task" :step 1 :max-steps 8 :step-budget 8
            :native-tools nil :request-options nil)))
     (should (che-agent--synchronize-capability-snapshot run))
     (che-connection-profile-update
      "restart" (che-connection-profile-revision profile)
      :request-timeout 90)
     (setf (che-agent-run-state-connection-profile run) nil)
     (should-error
      (che-agent--restore-connection-profile run)
      :type 'che-connection-profile-invalid)
     (should-not (che-agent-run-state-connection-profile run)))))

(ert-deftest che-connection-profile-cli-freezes-effective-initial-and-followup-timeouts ()
  "Real CLI/model preparation agrees with its checkpoint for both owners."
  (dolist (selected '(nil t))
    (che-connection-profile-test--isolated
     (let* ((default-directory temp-dir)
            (che-ui-request-timeout 180)
            (che-ui-tool-followup-timeout 300)
            (che-tool-forge--registry (make-hash-table :test 'eq))
            (session (che-session-create "Timeout CLI" 'fixture "fixture-model"))
            (set-phase (symbol-function 'che-agent--set-phase))
            (bodies
             (list "- tool_call:\n  - name: timeout-observe\n  - arguments:\n    - input: ready"
                   "done"))
            timeouts checkpoints profiles)
       (when selected
         (che-connection-profile-create
          "selected-timeout" 'fixture 'openai "https://registered.example/v1"
          :request-timeout 41)
         (che-connection-profile-bind-session session "selected-timeout"))
       (che-test-register-tool
        (make-che-forged-tool
         :id 'timeout-observe :name "Timeout observation" :language 'elisp
         :description "Read an observation"
         :parameters '((:name "input" :type "string" :required t))
         :compiled-function #'identity :is-active t))
       (che-cli--record-user session "Read once")
       (cl-letf (((symbol-function 'che-ui--prepare-messages-with-tools) #'identity)
                 ((symbol-function 'che-agent--set-phase)
                  (lambda (run phase &optional at basis)
                    (when (eq phase 'model-request)
                      (should (eq basis 'model-timeout))
                      (push (round (/ (- at (* 1000 (float-time))) 1000.0))
                            checkpoints))
                    (funcall set-phase run phase at basis)))
                 ((symbol-function 'che-llm--post-async-dispatch)
                  (lambda (envelope success _error)
                    (push (che-llm-request-envelope-timeout envelope) timeouts)
                    (push (copy-tree (plist-get
                                      (che-llm-request-envelope-transport-policy envelope)
                                      :connection-profile)) profiles)
                    (funcall success
                             (json-encode
                              `((choices . [((message . ((role . "assistant")
                                                         (content . ,(pop bodies))))) ])))
                             200)
                    nil)))
         (should (eq 'completed (plist-get (che-cli--run-agent session) :status))))
       (let ((expected (if selected '(41 41) '(180 300))))
         (should (equal expected (nreverse timeouts)))
         (should (equal expected (nreverse checkpoints))))
       (should (= 2 (length profiles)))
       (should (equal (car profiles) (cadr profiles)))
       (should (= (if selected 41 60)
                  (plist-get (car profiles) :request-timeout)))))))

(ert-deftest che-connection-profile-restored-request-budgets-retain-profile-identity ()
  "Durable options survive restart without changing the frozen profile digest."
  (dolist (selected '(nil t))
    (che-connection-profile-test--isolated
     (let* ((session (che-session-create "Restored timeout" 'fixture "fixture-model"))
            (run (che-agent--run-create
                  :provider 'fixture :model "fixture-model" :session session
                  :execution-session session :run-id "timeout-recovery"
                  :step 1 :max-steps 8 :step-budget 8 :native-tools nil
                  :request-options '(:timeout 180)
                  :followup-request-options '(:timeout 300))))
       (when selected
         (che-connection-profile-create
          "restart-timeout" 'fixture 'openai "https://registered.example/v1"
          :request-timeout 41)
         (che-connection-profile-bind-session session "restart-timeout"))
       (should (che-agent--synchronize-capability-snapshot run))
       (let ((facts (copy-tree
                     (che-connection-profile-public-facts
                      (che-agent-run-state-connection-profile run)))))
         (setf (che-agent-run-state-request-options run)
               (che-agent--restore-request-options
                (che-agent--durable-request-options
                 (che-agent-run-state-request-options run)))
               (che-agent-run-state-followup-request-options run)
               (che-agent--restore-request-options
                (che-agent--durable-request-options
                 (che-agent-run-state-followup-request-options run)))
               (che-agent-run-state-connection-profile run) nil)
         (che-agent--restore-connection-profile run)
         (cl-loop for step in '(1 2) for expected in (if selected '(41 41) '(180 300))
                  do
                  (setf (che-agent-run-state-step run) step)
                  (should (che-agent--synchronize-capability-snapshot run))
                  (let* ((options (che-agent--options-for-turn run))
                         (connection (plist-get options :connection-profile))
                         (config (che-connection-profile-apply-provider-config
                                  connection (che-llm-get-provider-config 'fixture)))
                         (envelope (che-llm--prepare-request
                                    'fixture nil (plist-put options :provider-config config))))
                    (should (= expected (che-llm-request-envelope-timeout envelope)))
                    (should (equal facts (che-connection-profile-public-facts connection))))))))))

(provide 'test-che-connection-profile)
;;; test-che-connection-profile.el ends here
