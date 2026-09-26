;;; test-che-session-runtime.el --- Session runtime projection tests -*- lexical-binding: t; -*-

(require 'ert)
(require 'seq)
(require 'test-helper)
(require 'che-agent)
(require 'che-session-runtime)

(defun che-session-runtime-test--tool (name)
  "Return one minimal provider tool definition named NAME."
  `((type . "function")
    (function . ((name . ,name)
                 (description . "test tool")
                 (parameters . ((type . "object")))))))

(defun che-session-runtime-test--fixture
    (&optional secret long-name provider model)
  "Return a session, immutable snapshot and run using optional SECRET.
LONG-NAME, when non-nil, is used as the session display name.
PROVIDER and MODEL default to the suite's configured Kimi fixture."
  (let* ((provider (or provider 'kimi-code))
         (model (or model "k3-256k"))
         (che-llm-providers
          (cons (cons provider
                      (list :model model :protocol 'openai :api-key secret
                            :base-url "https://runtime.example/v1"))
                che-llm-providers))
         (session
          (make-che-session
           :id "runtime-session"
           :name (or long-name "Runtime session")
           :model-id provider :model-name model
           :created-at (current-time) :updated-at (current-time)
           :messages nil
           :metadata `((root-directory . ,default-directory)
                       (working-directory . ,default-directory))))
         (tools
          (mapcar #'che-session-runtime-test--tool
                  '("session_log" "files_read" "files_write"
                    "note_read" "note_search" "note_write")))
         (connection
          (che-connection-profile-resolve provider model nil session))
         (snapshot
          (che-run-capability-capture
           :revision 1 :run-id "runtime-run"
           :provider provider :model model
           :execution-session session :state-session session
           :task-id "runtime-task" :project-root default-directory
           :connection-profile connection
           :tool-definitions tools))
         (run
          (che-agent--run-create
           :provider provider :model model
           :session session :execution-session session
           :run-id "runtime-run" :task-id "runtime-task"
           :send-mode 'incorporate :transport 'stream
           :turn 2 :step 3 :step-budget 8 :max-steps 8
           :phase 'preparing :project-root default-directory
           :context-target-path default-directory
           :messages nil :native-tools t
           :progress-state (che-agent-progress-state-create)
           :failure-state (che-agent-failure-state-create)
           :capability-snapshot snapshot
           :connection-profile connection)))
    (list session snapshot run)))

(ert-deftest che-session-runtime-projects-exact-bounded-run-facts ()
  "The request projection names its exact durable owners and controls."
  (che-test-with-temp-dir
   (let ((che-model-capabilities--registry nil))
     (che-model-capabilities-register
      'kimi-code "k3-256k"
      '(:context-window 262144 :input-modalities (text image file)) 'user)
     (let* ((fixture (che-session-runtime-test--fixture))
            (run (nth 2 fixture))
            (data (che-session-runtime-data run))
            (session (alist-get 'session data))
            (run-data (alist-get 'run data))
            (model (alist-get 'model data))
            (input (alist-get 'input data))
            (controls (alist-get 'controls data))
            (tools (alist-get 'agentTools controls)))
       (should (equal "facts-only" (alist-get 'authority data)))
       (should
        (equal '(authority session run goal planMode workPlan intervention
                           model directories workTargets workspace
                           executionBackends input references controls)
               (mapcar #'car data)))
       (should (equal "runtime-session" (alist-get 'id session)))
       (should (equal "runtime-run" (alist-get 'id run-data)))
       (should (equal "runtime-task" (alist-get 'taskId run-data)))
       (should (= 2 (alist-get 'turn run-data)))
       (should (= 3 (alist-get 'step run-data)))
       (should (equal "incorporate" (alist-get 'sendMode input)))
       (should (= 0 (alist-get 'queueCount input)))
       (should (equal ["text" "image" "file"]
                      (alist-get 'attachmentModalities input)))
       (should (equal "kimi-code" (alist-get 'provider model)))
       (should (= 6 (alist-get 'count tools)))
       (should (eq :json-false (alist-get 'truncated tools)))
       (should (member "session_log" (append (alist-get 'names tools) nil)))))))

(ert-deftest che-session-runtime-omits-secrets-and-bounds-human-labels ()
  "Credentials stay private and an oversized display name cannot grow context."
  (che-test-with-temp-dir
   (let* ((secret "runtime-secret-that-must-not-escape")
          (fixture
           (che-session-runtime-test--fixture
            secret (make-string 600 ?x)))
          (run (nth 2 fixture))
          (fragment (che-session-runtime-context-fragment run))
          (payload (che-context-fragment-payload fragment))
          (display-name
           (alist-get 'displayName
                      (alist-get 'session
                                 (che-session-runtime-data run)))))
     (should (<= (length display-name)
                 che-session-runtime-max-display-name-chars))
     (should (<= (length payload)
                 che-session-runtime-max-projection-chars))
     (should-not (string-match-p (regexp-quote secret) payload))
     (should (eq 'protected (che-context-fragment-residency fragment)))
     (should (eq 'session-runtime
                 (che-context-fragment-source-kind fragment))))))

(ert-deftest che-session-runtime-is-stable-across-capability-restart ()
  "Restoring the sealed capability snapshot preserves the projected boundary."
  (che-test-with-temp-dir
   (let* ((fixture (che-session-runtime-test--fixture))
          (session (nth 0 fixture))
          (snapshot (nth 1 fixture))
          (before (nth 2 fixture))
          (restored-snapshot
           (che-run-capability-from-alist
            (che-run-capability-to-alist snapshot)))
          (after
           (che-agent--run-create
            :provider 'kimi-code :model "k3-256k"
            :session session :execution-session session
            :run-id "runtime-run" :task-id "runtime-task"
            :send-mode 'incorporate :transport 'stream
            :turn 2 :step 3 :step-budget 8 :max-steps 8
            :phase 'preparing :project-root default-directory
            :context-target-path default-directory
            :messages nil :native-tools t
            :progress-state (che-agent-progress-state-create)
            :failure-state (che-agent-failure-state-create)
            :capability-snapshot restored-snapshot)))
     (setf (che-session-messages session)
           (list (make-che-message
                  :id "history-only" :role :user :content "not runtime state"
                  :timestamp (current-time))))
     (should (equal (che-session-runtime-data before)
                    (che-session-runtime-data after))))))

(ert-deftest che-session-runtime-enters-each-request-once-as-protected-context ()
  "Context selection admits one protected runtime fragment per request."
  (che-test-with-temp-dir
   (let* ((fixture (che-session-runtime-test--fixture))
          (run (nth 2 fixture))
          (bundle (che-agent--context-selection run))
          (runtime
           (seq-filter
            (lambda (fragment)
              (eq 'session-runtime
                  (che-context-fragment-source-kind fragment)))
            (che-context-bundle-fragments bundle))))
     (should (= 1 (length runtime)))
     (should (eq 'protected
                 (che-context-fragment-residency (car runtime)))))))

(ert-deftest che-session-runtime-send-mode-survives-execution-context-restore ()
  "The input mode remains an exact fact after durable Agent restoration."
  (che-test-with-temp-dir
   (let ((che-llm-providers
          (cons '(kimi-code :model "k3-256k" :protocol openai
                       :base-url "https://runtime.example/v1")
                che-llm-providers)))
     (let* ((fixture (che-session-runtime-test--fixture))
            (session (nth 0 fixture))
            (run (nth 2 fixture)))
       (setf (che-agent-run-state-capability-snapshot-refresh-required run)
             '(:reason work-target-selected :allowed-fields (workTargets)))
       (let* ((context (che-agent--execution-context run))
              (restored
               (che-agent--run-create
                :provider 'kimi-code :model "k3-256k"
                :session session :execution-session session
                :run-id "runtime-run" :task-id "runtime-task"
                :transport 'stream))
              (invalid
               (che-agent--replace-durable-capability-refresh
                context '(:reason invalid-transition :allowed-fields (root)))))
         (should (che-run-intervention-execution-context-valid-p
                  context "runtime-session" "runtime-run" "runtime-task"))
         (should-not (che-run-intervention-execution-context-valid-p
                      invalid "runtime-session" "runtime-run" "runtime-task"))
         (che-agent--restore-execution-context restored context)
         (should (eq 'incorporate (che-agent-run-state-send-mode restored)))
         (should
          (equal '(:reason work-target-selected :allowed-fields (workTargets))
                 (che-agent-run-state-capability-snapshot-refresh-required
                  restored)))
         (should (equal (che-session-runtime-data run)
                        (che-session-runtime-data restored))))))))

(provide 'test-che-session-runtime)
;;; test-che-session-runtime.el ends here
