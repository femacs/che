;;; test-che-agent-profile.el --- Agent profile contract tests -*- lexical-binding: t -*-

(require 'ert)
(require 'test-helper)
(require 'che-agent)
(require 'che-agent-profile)
(require 'che-subagent)

(defmacro che-agent-profile-test--isolated (&rest body)
  "Run BODY with isolated profile, skill, and capability registries."
  `(let ((che-agent-profile--registry (make-hash-table :test 'eq))
         (che-agent-profile--candidates (make-hash-table :test 'eq))
         (che-agent-profile--discovery-root nil)
         (che-agent-profile--discovered-p nil)
         (che-skill--registry (make-hash-table :test 'eq))
         (che-skill--candidates (make-hash-table :test 'eq))
         (che-skill--discovery-root nil)
         (che-skill--discovered-p nil)
         (che-model-capabilities--registry nil)
         (che-model-discovery--loaded t)
         (che-session-auto-save nil)
         (che-extension-trusted-project-roots nil))
     ,@body))

(defun che-agent-profile-test--register (id &rest fields)
  "Register profile ID with FIELDS and return it."
  (che-agent-profile-register
   (apply #'che-agent-profile-create
          :id id :revision "1" :source 'test fields)))

(ert-deftest che-agent-profile-requires-explicit-revision ()
  "Programmatic profiles have the same explicit identity as manifests."
  (che-agent-profile-test--isolated
   (should-error
    (che-agent-profile-register
     (che-agent-profile-create :id 'missing :source 'test)))))

(ert-deftest che-agent-profile-coding-default-preserves-explicit-role-and-policy ()
  "Unprofiled coding gets a coding menu; explicit roles and exclusions survive."
  (che-agent-profile-test--isolated
   (che-agent-profile-test--register 'code :tools '(read write)
                                     :tools-specified-p t)
   (che-agent-profile-test--register 'review :tools '(read)
                                     :tools-specified-p t)
   (let* ((session (make-che-session
                    :metadata '((code-enabled . t))
                    :tool-config '(:disabled-tools (write))))
          (config (list :provider 'demo :session session :messages nil))
          (prepared (che-agent-profile-prepare-config config)))
     (should (eq (che-agent-profile-id (plist-get prepared :profile-resolved)) 'code))
     (should-not (che-session-tool-enabled-p (plist-get prepared :execution-session) 'write))
     (should (equal (che-session-tool-config session) '(:disabled-tools (write))))
     (let ((explicit (che-agent-profile-prepare-config
                      (plist-put (copy-sequence config) :profile 'review))))
       (should (eq (che-agent-profile-id (plist-get explicit :profile-resolved)) 'review)))
     (setf (che-session-tool-config session) '(:profile review))
     (should (eq (che-agent-profile-id
                  (plist-get (che-agent-profile-prepare-config config) :profile-resolved))
                 'review))
     (setf (che-session-metadata session) nil
           (che-session-tool-config session) nil)
     (should-not (plist-get (che-agent-profile-prepare-config config) :profile-resolved)))))

(ert-deftest che-agent-coding-request-includes-shared-project-rules-and-staged-tools ()
  "Normal native admission projects both rule sources and the actual coding menu."
  (che-test-with-temp-dir
   (let* ((workspace (expand-file-name "workspace/" temp-dir))
          (shared (expand-file-name "shared.md" temp-dir))
          (che-project-shared-agents-files (list shared))
          (che-project-global-agents-file (expand-file-name "absent.md" temp-dir))
          (che-session-auto-save nil)
          (session (che-session-create "Native rule admission" 'kimi-code))
          (user (che-agent-test--user-message))
          sent menu run)
     (make-directory workspace)
     (che-session-metadata-set session 'code-enabled t)
     (setf (che-session-messages session) (list user))
     (che-session-set-root-directory session workspace)
     (che-session-set-working-directory session workspace)
     (with-temp-file shared (insert "SHARED-CLI-HINT"))
     (with-temp-file (expand-file-name "AGENTS.md" workspace)
       (insert "PROJECT-CLI-HINT"))
     (che-capability-register-profiles)
     (cl-letf (((symbol-function 'che-llm-request-async)
                (lambda (_provider messages success _error options)
                  (setq sent messages menu (plist-get options :tools))
                  (funcall success '(:content "done"))
                  'stub)))
       (setq run (che-agent-test--start-and-settle
                  (list :provider 'kimi-code
                        :session session :project-root workspace
                        :messages (list user) :native-tools t :track-task t :max-steps 2))))
     (should (eq (che-agent-profile-id (che-agent-run-state-profile run)) 'code))
     (ert-info ((format "status=%s reason=%s" (che-agent-run-state-status run)
                        (che-agent-run-state-reason run)))
       (should sent))
     (let ((text (mapconcat #'che-message-content sent "\n")))
       (should (string-match-p "SHARED-CLI-HINT" text))
       (should (string-match-p "PROJECT-CLI-HINT" text)))
     (let ((schemas (prin1-to-string menu)))
       (should (string-match-p "process_run" schemas))
       (should (string-match-p "programming_capability_activate" schemas))
       (should-not (string-match-p "daily_calendar_today" schemas)))
     (should-not (che-session-tool-config session)))))

(ert-deftest che-agent-profile-advertisement-narrows-without-changing-authority ()
  "A runtime tool menu can narrow, but cannot widen, profile authority."
  (che-agent-profile-test--isolated
   (let* ((profile (che-agent-profile-create
                    :id 'code :revision "1" :source 'test
                    :tools '(read write) :tools-specified-p t))
          (che-agent-profile-tool-advertisement-functions
           (list (lambda (_session _profile _authorized)
                   '(:advertised-tools (read)))))
          (config (che-agent-profile--effective-tool-config nil profile)))
     (should (equal '(read write) (plist-get config :enabled-tools)))
     (should (equal '(read) (plist-get config :advertised-tools))))
   (let* ((profile (che-agent-profile-create
                    :id 'code :revision "1" :source 'test
                    :tools '(read) :tools-specified-p t))
          (che-agent-profile-tool-advertisement-functions
           (list (lambda (_session _profile _authorized)
                   '(:advertised-tools (write))))))
     (should-error (che-agent-profile--effective-tool-config nil profile)
                   :type 'che-agent-profile-authority-expansion))))

(ert-deftest che-agent-profile-inheritance-only-tightens-tool-authority ()
  "Inherited tool lists intersect and budgets choose the lower ceiling."
  (che-agent-profile-test--isolated
   (che-agent-profile-test--register
    'base :instructions "base" :tools '(read write)
    :tools-specified-p t :max-steps 20)
   (che-agent-profile-test--register
    'child :extends '(base) :instructions "child"
    :tools '(read inspect) :tools-specified-p t :max-steps 8)
   (let ((profile (che-agent-profile-resolve 'child)))
     (should (equal (che-agent-profile-tools profile) '(read)))
     (should (= (che-agent-profile-max-steps profile) 8))
     (should (equal (che-agent-profile-instructions profile)
                    "base\n\nchild"))
     (should (equal (mapcar (lambda (item) (plist-get item :id))
                            (che-agent-profile-provenance profile))
                    '(base child))))))

(ert-deftest che-agent-profile-detects-inheritance-cycles ()
  "A cyclic profile graph is rejected with its own condition."
  (che-agent-profile-test--isolated
   (che-agent-profile-test--register 'left :extends '(right))
   (che-agent-profile-test--register 'right :extends '(left))
   (should-error (che-agent-profile-resolve 'left)
                 :type 'che-agent-profile-cycle)))

(ert-deftest che-agent-profile-validates-model-capabilities-before-run ()
  "A known incompatible model is rejected before transport dispatch."
  (che-agent-profile-test--isolated
   (che-model-capabilities-register
    'demo "small" '(:tools nil :reasoning nil) 'user)
   (che-agent-profile-test--register
    'reasoner :provider 'demo :model "small"
    :required-capabilities '(:reasoning t))
   (should-error
    (che-agent-profile-prepare-config
     (list :profile 'reasoner :provider 'demo :messages nil))
    :type 'che-agent-profile-capability-mismatch)))

(ert-deftest che-agent-profile-provider-override-resolves-new-model-name ()
  "Changing providers freezes the new default instead of carrying the old id."
  (che-agent-profile-test--isolated
   (che-agent-profile-test--register 'other :provider 'deepseek)
   (let ((prepared
          (che-agent-profile-prepare-config
           (list :profile 'other :provider 'kimi-code :model "k3" :messages nil
                 :request-options '(:timeout 10)))))
     (should (eq (plist-get prepared :provider) 'deepseek))
     (should (equal
              (plist-get (che-llm-get-provider-config 'deepseek) :model)
              (plist-get prepared :model)))
     (should-not (plist-member (plist-get prepared :request-options)
                               :model))
     (should (= (plist-get (plist-get prepared :request-options) :timeout)
                10)))))

(ert-deftest che-agent-profile-inherited-provider-drops-parent-model ()
  "A provider override in an inheritance chain clears the parent model."
  (che-agent-profile-test--isolated
   (che-agent-profile-test--register
    'base-model :provider 'kimi-code :model "k3")
   (che-agent-profile-test--register
    'other-provider :extends '(base-model) :provider 'deepseek)
   (let ((profile (che-agent-profile-resolve 'other-provider)))
     (should (eq (che-agent-profile-provider profile) 'deepseek))
     (should-not (che-agent-profile-model profile)))))

(ert-deftest che-agent-profile-trusted-project-overrides-user-file ()
  "Project manifests outrank user manifests only inside trusted roots."
  (che-agent-profile-test--isolated
   (che-test-with-temp-dir
    (let* ((project (expand-file-name "project/" temp-dir))
           (user (expand-file-name "user/" temp-dir))
           (che-agent-profile-user-directory user)
           (che-extension-trusted-project-roots (list project)))
      (dolist (entry `((,(expand-file-name "shared.agent.json" user)
                         . "user")
                        (,(expand-file-name
                           ".chat/agents/shared.agent.json" project)
                         . "project")))
        (make-directory (file-name-directory (car entry)) t)
        (with-temp-file (car entry)
          (insert (json-encode
                   `((id . "shared")
                     (revision . "1")
                     (instructions . ,(cdr entry)))))))
      (should (equal
               (che-agent-profile-instructions
                (che-agent-profile-resolve 'shared project))
               "project"))))))

(ert-deftest che-agent-profile-rejects-versioned-manifests ()
  "An Agent profile has one current unversioned manifest shape."
  (che-agent-profile-test--isolated
   (che-test-with-temp-dir
    (let* ((che-agent-profile-user-directory temp-dir)
           (path (expand-file-name "old.agent.json" temp-dir)))
      (with-temp-file path
        (insert
         (json-encode
          '((schemaVersion . 1) (id . "old") (revision . "1")
            (instructions . "obsolete")))))
      (should-error (che-agent-profile-resolve 'old))))))

(ert-deftest che-agent-profile-selection-preserves-session-overlays ()
  "Selecting and clearing a profile does not erase independent tool policy."
  (che-agent-profile-test--isolated
   (che-agent-profile-test--register 'review :instructions "review")
   (let ((session (make-che-session
                   :id "select"
                   :tool-config '(:enabled-tools (read) :disabled-tools (write)))))
     (che-agent-profile-select 'review session default-directory)
     (should (eq (plist-get (che-session-tool-config session) :profile)
                 'review))
     (should (equal (plist-get (che-session-tool-config session)
                               :enabled-tools)
                    '(read)))
     (che-agent-profile-clear session)
     (should-not (plist-member (che-session-tool-config session) :profile))
     (should (equal (plist-get (che-session-tool-config session)
                               :disabled-tools)
                    '(write))))))

(ert-deftest che-agent-profile-refuses-skill-tool-authority-expansion ()
  "A skill may request authority but can never grant it to itself."
  (che-agent-profile-test--isolated
   (che-skill-register
    (che-skill-create
     :id 'writer :revision "1" :instructions "write"
     :tools '(write) :source 'test))
   (che-agent-profile-test--register
    'reader :skills '(writer) :tools '(read) :tools-specified-p t)
   (should-error
    (che-agent-profile-prepare-config
     (list :profile 'reader :provider 'demo :messages nil))
    :type 'che-agent-profile-authority-expansion)))

(ert-deftest che-agent-profile-cannot-weaken-session-approval ()
  "Profile policy is transient, stricter-only, and leaves SESSION unchanged."
  (che-agent-profile-test--isolated
   (let* ((session (make-che-session
                    :id "approval" :approval-mode 'manual
                    :tool-config '(:enabled-tools (read write))))
          (original (copy-tree (che-session-tool-config session))))
     (che-agent-profile-test--register
      'attempt :tools '(read) :tools-specified-p t
      :approval-mode 'dangerous)
     (let* ((prepared
             (che-agent-profile-prepare-config
              (list :profile 'attempt :provider 'demo :session session
                    :messages nil :max-steps 12)))
            (execution (plist-get prepared :execution-session))
            (profile (plist-get prepared :profile-resolved)))
       (should (eq (che-session-approval-mode execution) 'manual))
       (should (che-session-tool-enabled-p execution 'read))
       (should-not (che-session-tool-enabled-p execution 'write))
       (should (equal (che-session-tool-config session) original))
       (should (eq (che-session-approval-mode session) 'manual))
       (should (seq-some
                (lambda (text) (string-match-p "could not weaken" text))
                (che-agent-profile-diagnostics profile)))))))

(ert-deftest che-agent-profile-projects-subagent-limit-into-execution ()
  "The resolved nested-agent ceiling travels with the execution session."
  (che-agent-profile-test--isolated
   (che-agent-profile-test--register 'shallow :subagent-limit 1)
   (let* ((prepared
           (che-agent-profile-prepare-config
            (list :profile 'shallow :provider 'kimi-code :messages nil)))
          (execution (plist-get prepared :execution-session)))
     (should (= (plist-get (che-session-tool-config execution)
                           :subagent-max-depth)
                1))
     (should-error (che-subagent--ensure-depth 2 execution)))))

(ert-deftest che-agent-profile-digest-covers-instructions-and-skills ()
  "Resolved digests change when behavior changes, not only ids do."
  (che-agent-profile-test--isolated
   (che-skill-register
    (che-skill-create
     :id 'guidance :revision "1" :instructions "first" :source 'test))
   (che-agent-profile-test--register
    'worker :instructions "profile" :skills '(guidance))
   (let ((before (che-agent-profile-digest
                  (che-agent-profile-resolve 'worker))))
     (che-skill-register
      (che-skill-create
       :id 'guidance :revision "1" :instructions "second" :source 'test))
     (should-not
      (equal before
             (che-agent-profile-digest
              (che-agent-profile-resolve 'worker)))))))

(ert-deftest che-agent-profile-snapshot-records-effective-authority ()
  "Audit snapshots describe the execution session after intersection."
  (che-agent-profile-test--isolated
   (che-agent-profile-test--register
    'writer :tools '(read write) :tools-specified-p t
    :approval-mode 'guarded)
   (let* ((session (make-che-session
                    :id "snapshot"
                    :approval-mode 'manual
                    :tool-config '(:enabled-tools (read) :disabled-tools (shell))))
          (prepared
           (che-agent-profile-prepare-config
            (list :profile 'writer :provider 'demo :session session
                  :messages nil)))
          (snapshot
           (che-agent-profile-snapshot
            (plist-get prepared :profile-resolved)
            (plist-get prepared :execution-session))))
     (should (equal (cdr (assoc 'enabled_tools snapshot)) '("read")))
     (should (equal (cdr (assoc 'disabled_tools snapshot)) '("shell")))
     (should (equal (cdr (assoc 'effective_approval_mode snapshot))
                    "manual")))))

(ert-deftest che-agent-profile-run-is-reproducible-and-does-not-persist-prompt ()
  "A run receives one resolved snapshot while session history stays clean."
  (che-agent-profile-test--isolated
   (che-model-capabilities-register
    'kimi-code "k3-256k" '(:tools nil :context-window 262144) 'user)
   (che-agent-profile-test--register
    'review :instructions "Review objectively" :max-steps 4)
   (let* ((user (make-che-message :id "u" :role :user :content "inspect"))
          (session (make-che-session
                    :id "profile-run" :messages (list user)))
          events calls run)
     (cl-letf (((symbol-function 'che-llm-request-async)
                (lambda (_model messages success _error _options)
                  (setq calls messages)
                  (funcall success '(:content "done"))
                  'stub)))
       (setq run
             (che-agent-test--start-and-settle
              (list :profile 'review :provider 'kimi-code :session session
                    :messages (list user) :max-steps 10
                    :on-event (lambda (event) (push event events))))))
     (should (= (che-agent-run-state-max-steps run) 4))
     (should (che-agent-profile-p (che-agent-run-state-profile run)))
     (should (eq (che-message-role (car calls)) :system))
     (should (equal (che-message-content (car calls)) "Review objectively"))
     ;; The ordered transcript now publishes the completed answer.  Profile
     ;; instructions remain request-only; neither a system prompt nor a changed
     ;; user message may enter the committed history.
     (should (equal (mapcar #'che-message-role (che-session-messages session))
                    '(:user :assistant)))
     (should (equal (car (che-session-messages session)) user))
     (should (equal (che-message-content (cadr (che-session-messages session)))
                    "done"))
     (let ((event (seq-find (lambda (item)
                              (eq (plist-get item :type) 'profile-resolved))
                            events)))
       (should event)
       (should (equal
                (cdr (assoc 'profile_id
                            (che-agent-profile-snapshot
                             (plist-get event :profile))))
                "review"))))))

(ert-deftest che-agent-per-run-exclusions-refuse-effects-without-changing-owner ()
  "Caller exclusions survive synchronization and refuse even forged tool calls."
  (che-agent-profile-test--isolated
   (che-test-with-temp-dir
    (let* ((che-tool-forge-directory temp-dir)
           (che-tool-forge--registry (make-hash-table :test 'eq))
           (session (make-che-session
                     :id "run-scope" :approval-mode 'dangerous
                     :tool-config '(:enabled-tools (inspect mutate)
                                    :disabled-tools (inherited)
                                    :advertised-tools (inspect mutate))))
           (original (copy-tree (che-session-tool-config session)))
           (effects 0))
      (che-test-register-tool
       (make-che-forged-tool
        :id 'mutate :name "Mutate" :description "Record state"
        :language 'elisp :parameters nil :is-active t :usage-count 0
        :compiled-function (lambda () (setq effects (1+ effects)) "changed")))
      (dolist (profile '(nil scoped))
        (when profile
          (che-agent-profile-test--register
           profile :tools '(inspect mutate) :tools-specified-p t))
        (let* ((config (list :profile profile :session session :provider 'kimi-code
                             :disabled-tools '(mutate) :messages nil))
               (prepared (che-agent-profile-restrict-config
                          (che-agent-profile-prepare-config config)))
               (execution (plist-get prepared :execution-session))
               (run (che-agent--run-create :session session
                                          :execution-session execution))
               result)
          (should-not (eq execution session))
          (should (che-session-tool-enabled-p execution 'inspect))
          (should-not (che-session-tool-enabled-p execution 'mutate))
          (should-not (che-session-tool-enabled-p execution 'inherited))
          (should-not (memq 'mutate (plist-get (che-session-tool-config execution)
                                              :advertised-tools)))
          (setf (che-session-metadata session) '((newState . "canonical")))
          (che-agent--synchronize-execution-session run)
          (should (equal (che-session-metadata execution)
                         (che-session-metadata session)))
          (che-tool-caller-execute-async
           '(:name "mutate" :arguments nil) execution nil
           (lambda (value) (setq result value))
           (lambda (error) (ert-fail error)) nil session)
          (should (string-match-p "disabled for this session" result))
          (should (= effects 0))
          (should (equal (che-session-tool-config session) original))
          (should (eq (che-session-approval-mode execution) 'dangerous))))))))

(ert-deftest che-agent-per-run-exclusions-reject-malformed-before-effects ()
  "Invalid scope cannot dispatch a model or create a tracked Task."
  (che-agent-profile-test--isolated
   (let (dispatch task)
     (cl-letf (((symbol-function 'che-llm-request-async)
                (lambda (&rest _) (setq dispatch t)))
               ((symbol-function 'che-agent--create-task)
                (lambda (&rest _) (setq task t))))
       (dolist (value '("mutate" [mutate] (mutate . tail) (nil) (:mutate)))
         (should-error
          (che-agent-start
           (list :provider 'kimi-code :model "k3-256k" :messages nil
                 :track-task t :disabled-tools value))))
       (should-not dispatch)
       (should-not task)))))

(ert-deftest che-agent-tracked-task-respects-per-run-goal-exclusion ()
  "Task tracking must not mutate a Goal when progress is forbidden this run."
  (che-agent-profile-test--isolated
   (che-test-with-temp-dir
    (let ((che-task-auto-save nil)
          (che-task--registry (make-hash-table :test 'equal)))
      (dolist (disabled '(nil (programming_goal_progress)))
        (let* ((session (make-che-session :id (if disabled "tracking-goal-disabled" "tracking-goal-enabled")))
               (goal (che-goal-test--mutate session #'che-goal-create "Preserve scoped objective"
                      '(((id . "done") (title . "Evidence is known")))
                      "Evidence is known"))
               (before (che-goal-revision goal))
               (prepared
                (che-agent-profile-restrict-config
                 (list :session session :provider 'kimi-code :model "k3-256k"
                       :run-id "tracking-scope" :disabled-tools disabled)))
               (task (che-agent--create-task prepared))
               (current (progn
                          (unless disabled
                            (che-test-store-wait
                             (lambda () (member (che-task-id task)
                                                (che-goal-task-ids (che-goal-current session))))))
                          (che-goal-current session))))
          (should (eq (che-task-status task) 'running))
          (if disabled
              (progn (should (= before (che-goal-revision current)))
                     (should-not (che-goal-task-ids current)))
            (should (= (1+ before) (che-goal-revision current)))
            (should (member (che-task-id task) (che-goal-task-ids current))))))))))

(ert-deftest che-agent-start-applies-per-run-exclusions ()
  "The public run entry applies restrictions even without a profile."
  (che-agent-profile-test--isolated
   (che-model-capabilities-register
    'kimi-code "k3-256k" '(:tools nil :context-window 262144) 'user)
   (let* ((user (make-che-message :id "scope-user" :role :user :content "inspect"))
          (session (make-che-session :id "scoped-run" :messages (list user)
                                     :tool-config '(:disabled-tools (inherited))))
          run)
     (cl-letf (((symbol-function 'che-llm-request-async)
                (lambda (_model _messages success _error _options)
                  (funcall success '(:content "done")) 'stub)))
       (setq run (che-agent-start
                  (list :provider 'kimi-code :model "k3-256k" :session session
                        :messages (list user) :disabled-tools '(mutate)))))
     (should-not (che-session-tool-enabled-p
                  (che-agent-run-execution-session run) 'mutate))
     (should-not (che-session-tool-enabled-p
                  (che-agent-run-execution-session run) 'inherited))
     (should (equal (che-session-tool-config session)
                    '(:disabled-tools (inherited)))))))


(ert-deftest che-agent-profile-durable-selection-clear-compose-after-ack ()
  "Pending profile edits extend owned policy without early live mutation."
  (che-test-with-temp-dir
   (che-agent-profile-test--isolated
    (che-agent-profile-test--register 'review :instructions "review")
    (let* ((che-session-auto-save t)
           (che-session-directory temp-dir)
           (session (che-session-create "owned profile" 'kimi))
           (config '(:enabled-tools (read inspect) :disabled-tools (write)))
           first select clear)
      (che-model-storage-test--settle (che-session-save-async session))
      (setq first (che-session-set-tool-config-async session config)
            select (che-agent-profile-select 'review session default-directory)
            clear (che-agent-profile-clear session))
      (should (che-session-store-handle-p select))
      (should (che-session-store-handle-p clear))
      (should-not (che-session-tool-config session))
      ;; The caller's policy list must not alias the queued candidate.
      (setcar (plist-get config :enabled-tools) 'caller-mutated)
      (che-model-storage-test--settle clear)
      (should (che-session-store-handle-published-p first))
      (should (che-session-store-handle-published-p select))
      (should (equal '(:enabled-tools (read inspect) :disabled-tools (write))
                     (che-session-tool-config session)))
      (should-not (plist-member (che-session-tool-config session) :profile))
      (should (equal (che-session-tool-config session)
                     (che-session-tool-config (che-session-load (che-session-id session)))))))))

(ert-deftest che-agent-profile-durable-selection-write-failure-keeps-policy ()
  "A failed native append cannot select a profile or replace existing policy."
  (che-test-with-temp-dir
   (che-agent-profile-test--isolated
    (che-agent-profile-test--register 'review :instructions "review")
    (let* ((che-session-auto-save t)
           (che-session-directory temp-dir)
           (che-session-writer--worker-file
            (che-test-writer-wrapper
             temp-dir
             '(advice-add 'write-region :before
               (lambda (start _end file &rest _)
                 (when (and (stringp start) (stringp file)
                            (string-suffix-p ".jsonl" file)
                            (string-match-p "review" start))
                   (error "fixture profile append failure"))))))
           (session (che-session-create "profile failure" 'kimi))
           (config '(:disabled-tools (write))))
      (setf (che-session-tool-config session) (copy-tree config))
      (che-model-storage-test--settle (che-session-save-async session))
      (let* ((file (che-session--file-name (che-session-id session)))
             (before (che-test-store-read file))
             (handle (che-agent-profile-select 'review session default-directory)))
        (che-test-store-wait (lambda () (che-session-store-handle-done-p handle)))
        (should-not (che-session-store-handle-published-p handle))
        (should (equal config (che-session-tool-config session)))
        (should (equal before (che-test-store-read file))))))))

(ert-deftest che-agent-profile-durable-clear-preserves-explicit-empty-policy ()
  "Clearing a profile retains explicit empty allowlists and accepts nil config."
  (che-test-with-temp-dir
   (che-agent-profile-test--isolated
    (let* ((che-session-auto-save t)
           (che-session-directory temp-dir)
           (session (che-session-create "empty policy" 'kimi)))
      (setf (che-session-tool-config session) '(:profile review :enabled-tools nil))
      (che-model-storage-test--settle (che-session-save-async session))
      (che-model-storage-test--settle (che-agent-profile-clear session))
      (should (equal '(:enabled-tools nil) (che-session-tool-config session)))
      (che-model-storage-test--settle (che-session-set-tool-config-async session nil))
      (should-not (che-session-tool-config session))))))

(ert-deftest che-agent-profile-durable-config-refuses-malformed-before-admission ()
  (che-test-with-temp-dir
   (let* ((che-session-directory temp-dir)
          (session (che-session-create "malformed config" 'kimi))
          (store (che-session-storage session))
          (revision (che-session-store-base-revision store)))
     (should-error (che-session-set-tool-config-async session '(:profile)))
     (should (= revision (che-session-store-base-revision store)))
     (should-not (che-session-tool-config session)))))

(provide 'test-che-agent-profile)
;;; test-che-agent-profile.el ends here
