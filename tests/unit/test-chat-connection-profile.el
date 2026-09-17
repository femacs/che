;;; test-chat-connection-profile.el --- Connection profile tests -*- lexical-binding: t; -*-

(require 'ert)
(require 'test-helper)
(require 'chat-agent)
(require 'chat-connection-profile)

(defmacro chat-connection-profile-test--isolated (&rest body)
  "Run BODY with a private profile store and provider registry."
  `(chat-test-with-temp-dir
    (let ((chat-connection-profile-file
           (expand-file-name "connection-profiles.json" temp-dir))
          (chat-connection-profile--loaded-p nil)
          (chat-connection-profile--profiles nil)
          (chat-connection-profile--application-default nil)
          (chat-connection-profile--provider-bindings nil)
          (chat-llm-providers nil)
          (chat-llm-enabled-providers nil)
          (chat-model-capabilities--registry nil)
          (chat-model-discovery--cache (make-hash-table :test 'eq))
          (chat-model-discovery--loaded t)
          (chat-model-discovery-cache-file nil))
      (chat-llm-register-provider
       'fixture :name "Fixture" :base-url "https://registered.example/v1"
       :request-path "/chat/completions" :protocol 'openai
       :context-window 262144
       :model "fixture-model" :api-key "must-not-reach-profile-store"
       :capabilities '(:stream t :tools t :reasoning t
                       :context-window 262144
                       :input-modalities (text)))
      ,@body)))

(defun chat-connection-profile-test--create (id endpoint)
  "Create profile ID for fixture ENDPOINT."
  (chat-connection-profile-create
   id 'fixture 'openai endpoint :auth-source-host (concat id "-auth")))

(ert-deftest chat-connection-profile-store-is-private-strict-and-reloadable ()
  "Profiles and provider bindings survive a strict private-store reload."
  (chat-connection-profile-test--isolated
   (let ((profile
          (chat-connection-profile-test--create
           "provider-profile" "https://provider.example/v1")))
     (chat-connection-profile-bind-provider 'fixture
                                            (chat-connection-profile-id profile))
     (should (= #o600 (file-modes chat-connection-profile-file)))
     (should-not
      (string-match-p
       "schemaVersion"
       (with-temp-buffer
         (insert-file-contents chat-connection-profile-file)
         (buffer-string))))
     (should-not
      (string-match-p
       "must-not-reach-profile-store"
       (with-temp-buffer
         (insert-file-contents chat-connection-profile-file)
         (buffer-string))))
     (chat-connection-profile-reset-cache)
     (let ((resolved
            (chat-connection-profile-resolve 'fixture "fixture-model")))
       (should (equal "provider-profile" (plist-get resolved :id)))
       (should (eq 'provider (plist-get resolved :source)))
       (should (equal "https://provider.example/v1"
                      (plist-get resolved :endpoint)))))))

(ert-deftest chat-connection-profile-rejects-noncanonical-store-fields ()
  "The profile store accepts only the current exact field set."
  (chat-connection-profile-test--isolated
   (with-temp-file chat-connection-profile-file
     (insert
      "{\"schemaVersion\":1,\"applicationDefault\":null,\"providerBindings\":[],\"profiles\":[]}\n"))
   (should-error (chat-connection-profile--load)
                 :type 'chat-connection-profile-invalid)))

(ert-deftest chat-connection-profile-resolution-uses-whole-profile-precedence ()
  "Run, session, provider and application selections have exact precedence."
  (chat-connection-profile-test--isolated
   (dolist (entry '(("application" . "https://application.example/v1")
                    ("provider" . "https://provider.example/v1")
                    ("session" . "https://session.example/v1")
                    ("run" . "https://run.example/v1")))
     (chat-connection-profile-test--create (car entry) (cdr entry)))
   (chat-connection-profile-bind-application "application")
   (let ((session
          (make-chat-session
           :id "connection-session" :model-id 'fixture
           :model-name "fixture-model" :created-at (current-time)
           :updated-at (current-time) :messages nil :metadata nil)))
     (should (equal "application"
                    (plist-get
                     (chat-connection-profile-resolve
                      'fixture "fixture-model" nil session)
                     :id)))
     (chat-connection-profile-bind-provider 'fixture "provider")
     (should (equal "provider"
                    (plist-get
                     (chat-connection-profile-resolve
                      'fixture "fixture-model" nil session)
                     :id)))
     (chat-session-metadata-set session 'connection-profile-id "session")
     (should (equal "session"
                    (plist-get
                     (chat-connection-profile-resolve
                      'fixture "fixture-model" nil session)
                     :id)))
     (let ((resolved
            (chat-connection-profile-resolve
             'fixture "fixture-model" '(:connection-profile-id "run") session)))
       (should (equal "run" (plist-get resolved :id)))
       (should (eq 'run (plist-get resolved :source)))
       (should (equal "https://run.example/v1"
                      (plist-get resolved :endpoint)))))))

(ert-deftest chat-connection-profile-rejects-invalid-network-contracts ()
  "TLS, proxy and provider identity errors fail before dispatch."
  (chat-connection-profile-test--isolated
   (should-error
    (chat-connection-profile-create
     "bad-tls" 'fixture 'openai "https://fixture.example/v1"
     :tls-policy 'plain)
    :type 'chat-connection-profile-invalid)
   (should-error
    (chat-connection-profile-create
     "bad-proxy" 'fixture 'openai "https://fixture.example/v1"
     :proxy-mode 'explicit :proxy-scheme 'http :proxy-host "proxy.example")
    :type 'chat-connection-profile-invalid)
   (chat-connection-profile-create
    "wrong-provider" 'other 'openai "https://fixture.example/v1")
   (should-error
    (chat-connection-profile-resolve
     'fixture "fixture-model" '(:connection-profile-id "wrong-provider"))
    :type 'chat-connection-profile-invalid)))

(ert-deftest chat-connection-profile-update-clears-explicit-proxy-fields ()
  "Changing away from an explicit proxy leaves no stale proxy facts."
  (chat-connection-profile-test--isolated
   (let* ((profile
           (chat-connection-profile-create
            "mutable" 'fixture 'openai "https://fixture.example/v1"
            :proxy-mode 'explicit :proxy-scheme 'http
            :proxy-host "proxy.example" :proxy-port 8080
            :proxy-auth-source-host "proxy-auth"))
          (updated
           (chat-connection-profile-update
            "mutable" (chat-connection-profile-revision profile)
            :proxy-mode 'direct :auth-source-host nil)))
     (should (eq 'direct (chat-connection-profile-proxy-mode updated)))
     (should-not (chat-connection-profile-proxy-scheme updated))
     (should-not (chat-connection-profile-proxy-host updated))
     (should-not (chat-connection-profile-proxy-port updated))
     (should-not (chat-connection-profile-proxy-auth-source-host updated))
     (should-not (chat-connection-profile-auth-source-host updated)))))

(ert-deftest chat-connection-profile-applies-request-local-endpoint-and-auth-owner ()
  "A frozen profile replaces mutable provider connection owners on a copy."
  (chat-connection-profile-test--isolated
   (let* ((registered (chat-llm-get-provider-config 'fixture))
          (resolved
           (chat-connection-profile--resolved
            (chat-connection-profile-create
             "request-local" 'fixture 'openai
             "https://frozen.example/v1"
             :auth-source-host "frozen-auth")
            'run))
          (effective
           (chat-connection-profile-apply-provider-config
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

(defun chat-connection-profile-test--provider-key ()
  "Return the key owned by the fixture provider registration."
  "provider-owned-key")

(ert-deftest chat-connection-profile-registration-baseline-keeps-provider-key-owner ()
  "A registration fallback host never becomes an explicit credential override."
  (chat-connection-profile-test--isolated
   (chat-llm-register-provider
    'fallback :name "Fallback" :base-url "https://fallback.example/v1"
    :request-path "/chat/completions" :protocol 'openai
    :model "fallback-model" :auth-source-host "fallback-auth"
    :api-key-fn #'chat-connection-profile-test--provider-key)
   (let* ((registered (chat-llm-get-provider-config 'fallback))
          (resolved
           (chat-connection-profile-resolve 'fallback "fallback-model"))
          (effective
           (chat-connection-profile-apply-provider-config
            resolved registered)))
     (should (eq 'provider-registration (plist-get resolved :source)))
     (should (equal "fallback-auth" (plist-get effective :auth-source-host)))
     (should (eq #'chat-connection-profile-test--provider-key
                 (plist-get effective :api-key-fn)))
     (should (equal "provider-owned-key"
                    (chat-llm--get-api-key 'fallback effective))))))

(ert-deftest chat-connection-profile-offline-stops-model-transport-preflight ()
  "An offline profile produces one error without starting transport."
  (chat-connection-profile-test--isolated
   (chat-connection-profile-create
    "offline" 'fixture 'openai "https://fixture.example/v1"
    :network-policy 'offline)
   (let (events dispatched)
     (cl-letf (((symbol-function 'chat-llm-request-async)
                (lambda (&rest _args) (setq dispatched t))))
       (chat-model-request-events
        'fixture nil (lambda (event) (push event events))
        '(:stream nil :connection-profile-id "offline")))
     (should-not dispatched)
     (should (equal '(error)
                    (mapcar #'chat-model-event-type (nreverse events)))))))

(ert-deftest chat-connection-profile-is-frozen-into-agent-capability ()
  "An Agent request reuses the resolved profile captured by its snapshot."
  (chat-connection-profile-test--isolated
   (chat-connection-profile-test--create
    "frozen" "https://frozen.example/v1")
   (let* ((session
           (make-chat-session
            :id "connection-session" :model-id 'fixture
            :model-name "fixture-model" :created-at (current-time)
            :updated-at (current-time) :messages nil
            :metadata '((connection-profile-id . "frozen"))))
          (run
           (chat-agent--run-create
            :provider 'fixture :model "fixture-model" :session session
            :execution-session session :run-id "connection-run"
            :task-id "connection-task" :step 1 :max-steps 8 :step-budget 8
            :native-tools nil :request-options nil)))
     (should (chat-agent--synchronize-capability-snapshot run))
     (let* ((snapshot (chat-agent-run-state-capability-snapshot run))
            (facts (chat-run-capability-snapshot-facts snapshot))
            (connection (alist-get 'connectionProfile facts))
            (options (chat-agent--options-for-turn run)))
       (should (equal "frozen" (alist-get 'id connection)))
       (should (equal (alist-get 'digest connection)
                      (plist-get (plist-get options :connection-profile)
                                 :digest)))
       (should (eq session (plist-get options :connection-session)))))))

(ert-deftest chat-connection-profile-restart-refuses-profile-drift ()
  "Restart rehydration fails before using a changed private profile."
  (chat-connection-profile-test--isolated
   (let* ((profile
           (chat-connection-profile-test--create
            "restart" "https://restart.example/v1"))
          (session
           (make-chat-session
            :id "restart-session" :model-id 'fixture
            :model-name "fixture-model" :created-at (current-time)
            :updated-at (current-time) :messages nil
            :metadata '((connection-profile-id . "restart"))))
          (run
           (chat-agent--run-create
            :provider 'fixture :model "fixture-model" :session session
            :execution-session session :run-id "restart-run"
            :task-id "restart-task" :step 1 :max-steps 8 :step-budget 8
            :native-tools nil :request-options nil)))
     (should (chat-agent--synchronize-capability-snapshot run))
     (chat-connection-profile-update
      "restart" (chat-connection-profile-revision profile)
      :request-timeout 90)
     (setf (chat-agent-run-state-connection-profile run) nil)
     (should-error
      (chat-agent--restore-connection-profile run)
      :type 'chat-connection-profile-invalid)
     (should-not (chat-agent-run-state-connection-profile run)))))

(provide 'test-chat-connection-profile)
;;; test-chat-connection-profile.el ends here
