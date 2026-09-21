;;; test-chat-work-target.el --- Work-target topology tests -*- lexical-binding: t; -*-

(require 'ert)
(require 'test-helper)
(require 'chat-agent)
(require 'chat-session-runtime)
(require 'chat-work-target)

(ert-deftest chat-work-target-rejects-unknown-durable-fields ()
  "Only the exact current work-target record shape is accepted."
  (chat-test-with-temp-dir
   (let* ((target (chat-work-target-detect-directory temp-dir))
          (record (chat-work-target-to-alist target)))
     (should-error
      (chat-work-target-from-alist
       (append record '((unexpected . t))))
      :type 'chat-work-target-error))))

(defmacro chat-work-target-test--with-session (&rest body)
  "Run BODY with isolated session, wire and instruction storage."
  (declare (indent 0) (debug t))
  `(chat-test-with-temp-dir
     (let ((chat-session-directory (expand-file-name "sessions/" temp-dir))
           (chat-session-wire-directory (expand-file-name "wire/" temp-dir))
           (chat-task-directory (expand-file-name "tasks/" temp-dir))
           (chat-task--registry (make-hash-table :test 'equal))
           (chat-task--loaded-p t)
           (chat-session-wire-enabled t)
           (chat-project-global-agents-file
            (expand-file-name "missing-global-agents" temp-dir)))
       ,@body)))

(defun chat-work-target-test--project (parent name marker)
  "Create and return a project NAME under PARENT with MARKER."
  (let ((root (expand-file-name name parent)))
    (make-directory root t)
    (with-temp-file (expand-file-name marker root)
      (insert "test"))
    root))

(defun chat-work-target-test--run (session run-id root)
  "Return an Agent run for SESSION and RUN-ID rooted at ROOT."
  (let* ((chat-tool-caller-current-session session)
         (snapshot
          (chat-run-capability-capture
           :revision 1 :run-id run-id :provider 'kimi-code
           :model "k3-256k" :execution-session session
           :state-session session :task-id "target-task"
           :project-root root
           :connection-profile
           (chat-connection-profile-resolve
            'kimi-code "k3-256k" nil session)
           :tool-definitions (chat-tool-caller-provider-tools))))
    (chat-agent--run-create
     :provider 'kimi-code :model "k3-256k"
     :session session :execution-session session
     :run-id run-id :task-id "target-task"
     :send-mode 'incorporate :transport 'stream
     :turn 1 :step 0 :step-budget 8 :max-steps 8
     :phase 'preparing :project-root root
     :context-target-path root :messages nil
     :progress-state (chat-agent-progress-state-create)
     :failure-state (chat-agent-failure-state-create)
     :capability-snapshot snapshot)))

(defun chat-work-target-test--snapshot-active-id (snapshot)
  "Return SNAPSHOT's frozen active work-target identity."
  (alist-get
   'activeTargetId
   (alist-get 'workTargets
              (chat-run-capability-snapshot-facts snapshot))))

(ert-deftest chat-work-target-capability-capture-establishes-missing-active-target ()
  "An explicit Session root cannot freeze as an unusable target topology."
  (chat-work-target-test--with-session
    (let* ((root (chat-work-target-test--project temp-dir "root" "go.mod"))
           (session (chat-session-create "Target repair" 'kimi-code)))
      (chat-session-set-root-directory session root)
      (chat-session-set-working-directory session root)
      (let ((target (chat-work-target-ensure-active session)))
        (should (equal (chat-work-target-id target)
                       (chat-session-metadata-get session
                                                  'activeWorkTargetId)))
        (should (= 1 (length (chat-work-target-list session))))
        (should (equal (file-name-as-directory (file-truename root))
                       (chat-work-target-root target)))
        (should (equal target (chat-work-target-ensure-active session)))
        (should (= 1 (chat-work-target-registry-revision session)))))))

(ert-deftest chat-work-target-does-not-infer-target-from-working-directory ()
  "A working directory alone never repairs a missing Session root."
  (chat-work-target-test--with-session
    (let* ((work (chat-work-target-test--project temp-dir "work" "go.mod"))
           (session (chat-session-create "No implicit target" 'kimi-code)))
      (chat-session-set-working-directory session work)
      (should-not (chat-work-target-ensure-active session))
      (should-not (chat-session-root-directory session))
      (should-not (chat-work-target-list session))
      (should-not (chat-session-metadata-get session 'activeWorkTargetId))
      (should (= 0 (chat-work-target-registry-revision session))))))

(ert-deftest chat-work-target-detection-preserves-explicit-nested-boundary ()
  "A direct marker wins over a containing repository root."
  (chat-work-target-test--with-session
    (let* ((repository (expand-file-name "repository" temp-dir))
           (nested (expand-file-name "packages/nested" repository)))
      (make-directory (expand-file-name ".git" repository) t)
      (make-directory nested t)
      (with-temp-file (expand-file-name "Cargo.toml" nested) (insert "[package]"))
      (let ((target (chat-work-target-detect-directory nested)))
        (should (equal (file-name-as-directory (file-truename nested))
                       (chat-work-target-root target)))
        (should (eq 'project (chat-work-target-kind target)))
        (should (= 90 (chat-work-target-confidence target)))
        (should (chat-work-target-vcs-id target))))))

(ert-deftest chat-work-target-detection-lifts-unmarked-directory-to-git-root ()
  "An unmarked child belongs to the nearest explicit repository boundary."
  (chat-work-target-test--with-session
    (let* ((repository (expand-file-name "repository" temp-dir))
           (child (expand-file-name "src/deep" repository)))
      (make-directory (expand-file-name ".git" repository) t)
      (make-directory child t)
      (let ((target (chat-work-target-detect-directory child)))
        (should (equal (file-name-as-directory (file-truename repository))
                       (chat-work-target-root target)))
        (should (eq 'repository (chat-work-target-kind target)))
        (should (= 100 (chat-work-target-confidence target)))))))

(ert-deftest chat-work-target-registry-is-durable-idempotent-and-guarded ()
  "Registry revisions change once and an active target cannot be removed."
  (chat-work-target-test--with-session
    (let* ((alpha-root (chat-work-target-test--project temp-dir "alpha" "go.mod"))
           (beta-root (chat-work-target-test--project temp-dir "beta" "build.zig"))
           (session (chat-session-create "Targets" 'kimi-code))
           (alpha (chat-work-target-register session alpha-root)))
      (should (= 1 (chat-work-target-registry-revision session)))
      (should (equal (chat-work-target-id alpha)
                     (chat-work-target-id
                      (chat-work-target-register session alpha-root))))
      (should (= 1 (chat-work-target-registry-revision session)))
      (let ((beta (chat-work-target-register session beta-root)))
        (should (= 2 (chat-work-target-registry-revision session)))
        (chat-work-target-select session "alpha")
        (should (= 3 (chat-work-target-registry-revision session)))
        (chat-work-target-select session (chat-work-target-id alpha))
        (should (= 3 (chat-work-target-registry-revision session)))
        (should-error (chat-work-target-remove session
                                               (chat-work-target-id alpha))
                      :type 'chat-work-target-in-use)
        (should-error (chat-work-target-remove session "alpha")
                      :type 'chat-work-target-not-found)
        (chat-work-target-select session (chat-work-target-id beta))
        (chat-work-target-remove session (chat-work-target-id alpha))
        (should (= 5 (chat-work-target-registry-revision session)))
        (let ((loaded (chat-session-load (chat-session-id session))))
          (should (= 1 (length (chat-work-target-list loaded))))
          (should (equal (chat-work-target-id beta)
                         (chat-work-target-id
                          (chat-work-target-active loaded)))))))))

(ert-deftest chat-work-target-change-hook-fails-before-registry-mutation ()
  "A runtime owner may reject topology change before any durable write."
  (chat-work-target-test--with-session
    (let* ((alpha-root (chat-work-target-test--project temp-dir "alpha" "go.mod"))
           (beta-root (chat-work-target-test--project temp-dir "beta" "build.zig"))
           (session (chat-session-create "Target hook" 'kimi-code))
           observed)
      (let ((chat-work-target-before-change-functions
             (list
              (lambda (hook-session event payload)
                (setq observed
                      (list (eq hook-session session)
                            event
                            (alist-get 'targetId payload)
                            (chat-work-target-registry-revision session)))))))
        (let ((alpha (chat-work-target-register session alpha-root)))
          (should (equal (list t 'work-target-registered
                               (chat-work-target-id alpha) 0)
                         observed))))
      (let ((chat-work-target-before-change-functions
             (list (lambda (&rest _args) (error "runtime fence failed")))))
        (should-error (chat-work-target-register session beta-root)
                      :type 'error))
      (should (= 1 (chat-work-target-registry-revision session)))
      (should (= 1 (length (chat-work-target-list session)))))))

(ert-deftest chat-work-target-live-run-adopts-selection-at-safe-boundary ()
  "A live run retains its old route until its next snapshot boundary."
  (chat-work-target-test--with-session
    (let* ((alpha-root (chat-work-target-test--project temp-dir "alpha" "go.mod"))
           (beta-root (chat-work-target-test--project temp-dir "beta" "build.zig"))
           (session (chat-session-create "Live target switch" 'kimi-code))
           (alpha (chat-work-target-register session alpha-root))
           (beta (chat-work-target-register session beta-root)))
      (chat-work-target-select session (chat-work-target-id alpha))
      (let* ((run (chat-work-target-test--run session "live-target-run" alpha-root))
             (first (chat-agent-run-state-capability-snapshot run))
             (context (chat-agent--execution-context run)))
        (chat-run-intervention-open
         session "live-target-run" :task-id "target-task"
         :phase 'model-request :execution-context context)
        (chat-run-intervention-register-runtime
         session "live-target-run" run)
        (unwind-protect
            (progn
              (chat-work-target-select session (chat-work-target-id beta))
              (should (equal (chat-work-target-id alpha)
                             (chat-work-target-test--snapshot-active-id first)))
              (should (eq first
                          (chat-agent-run-state-capability-snapshot run)))
              (should
               (equal '(workTargets)
                      (plist-get
                       (chat-agent-run-state-capability-snapshot-refresh-required
                        run)
                       :allowed-fields)))
              (let* ((record
                      (chat-run-intervention-current session "live-target-run"))
                     (refresh
                      (chat-run-intervention-execution-context-get
                       (chat-run-intervention-execution-context record)
                       'capabilityRefresh)))
                (should (equal "work-target-selected"
                               (chat-run-intervention-execution-context-get
                                refresh 'reason)))
                (should (equal '("workTargets")
                               (append
                                (chat-run-intervention-execution-context-get
                                 refresh 'allowedFields)
                                nil))))
              (should (chat-agent--synchronize-capability-snapshot run))
              (let ((second
                     (chat-agent-run-state-capability-snapshot run)))
                (should (= 2 (chat-run-capability-snapshot-revision second)))
                (should (equal (chat-work-target-id beta)
                               (chat-work-target-test--snapshot-active-id
                                second)))))
          (chat-run-intervention-unregister-runtime
           session "live-target-run" run))))))

(ert-deftest chat-work-target-detached-run-restores-pending-adoption ()
  "A detached durable run restores the exact target refresh after restart."
  (chat-work-target-test--with-session
    (let* ((alpha-root (chat-work-target-test--project temp-dir "alpha" "go.mod"))
           (beta-root (chat-work-target-test--project temp-dir "beta" "build.zig"))
           (session (chat-session-create "Detached target switch" 'kimi-code))
           (alpha (chat-work-target-register session alpha-root))
           (beta (chat-work-target-register session beta-root)))
      (chat-work-target-select session (chat-work-target-id alpha))
      (let* ((original
              (chat-work-target-test--run
               session "detached-target-run" alpha-root))
             (context (chat-agent--execution-context original)))
        (chat-run-intervention-open
         session "detached-target-run" :task-id "target-task"
         :phase 'model-request :execution-context context)
        (chat-work-target-select session (chat-work-target-id beta))
        (let* ((record
                (chat-run-intervention-current session "detached-target-run"))
               (stored (chat-run-intervention-execution-context record))
               (restored
                (chat-agent--run-create
                 :provider 'kimi-code :model "k3-256k"
                 :session session :execution-session session
                 :run-id "detached-target-run" :task-id "target-task"
                 :transport 'stream)))
          (should (chat-run-intervention-execution-context-valid-p
                   stored (chat-session-id session)
                   "detached-target-run" "target-task"))
          (chat-agent--restore-execution-context restored stored)
          (should
           (equal '(workTargets)
                  (plist-get
                   (chat-agent-run-state-capability-snapshot-refresh-required
                    restored)
                   :allowed-fields)))
          (should (equal (chat-work-target-id alpha)
                         (chat-work-target-test--snapshot-active-id
                          (chat-agent-run-state-capability-snapshot restored))))
          (should (chat-agent--synchronize-capability-snapshot restored))
          (should (equal (chat-work-target-id beta)
                         (chat-work-target-test--snapshot-active-id
                          (chat-agent-run-state-capability-snapshot
                           restored)))))))))

(ert-deftest chat-work-target-removal-observes-task-and-plan-dependencies ()
  "Open tasks and plans retain their frozen target after another is selected."
  (chat-work-target-test--with-session
    (let* ((alpha-root (chat-work-target-test--project temp-dir "alpha" "go.mod"))
           (beta-root (chat-work-target-test--project temp-dir "beta" "build.zig"))
           (session (chat-session-create "Target dependencies" 'kimi-code))
           (alpha (chat-work-target-register session alpha-root))
           (beta (chat-work-target-register session beta-root)))
      (chat-work-target-select session (chat-work-target-id alpha))
      (let ((task
             (chat-agent--create-task
              (list :session session :provider 'kimi-code :model "k3-256k"
                    :run-id "target-dependency-run"
                    :task-id "target-dependency-task"))))
        (should (equal (chat-work-target-id alpha)
                       (chat-work-target--metadata-value
                        (chat-task-metadata task) 'workTargetId)))
        (chat-work-target-select session (chat-work-target-id beta))
        (should-error
         (chat-work-target-remove session (chat-work-target-id alpha))
         :type 'chat-work-target-in-use)
        (chat-task-transition task 'cancelled)
        (let ((plan
               (chat-work-plan-create
                session "Retain alpha"
                '(((title . "Inspect alpha") (acceptance . "checked")))
                :work-target-id (chat-work-target-id alpha))))
          (should (equal (chat-work-target-id alpha)
                         (chat-work-target--metadata-value
                          (chat-work-plan-metadata plan) 'workTargetId)))
          (setq session (chat-session-load (chat-session-id session))
                plan (chat-work-plan-current session))
          (should-error
           (chat-work-target-remove session (chat-work-target-id alpha))
           :type 'chat-work-target-in-use)
          (chat-work-plan-cancel
           session (chat-work-plan-id plan) (chat-work-plan-revision plan)))
        (chat-work-target-remove session (chat-work-target-id alpha))
        (should-not
         (seq-find
          (lambda (target)
            (equal (chat-work-target-id alpha)
                   (chat-work-target-id target)))
          (chat-work-target-list session)))))))

(ert-deftest chat-work-target-discovery-finds-two-projects-without-selecting ()
  "Bounded discovery reports sibling projects but mutates no registry."
  (chat-work-target-test--with-session
    (let* ((root (expand-file-name "workspace" temp-dir))
           (_alpha (chat-work-target-test--project root "alpha" "Cargo.toml"))
           (_beta (chat-work-target-test--project root "beta" "package.json"))
           (session (chat-session-create "Discover" 'kimi-code)))
      (make-directory root t)
      (chat-session-set-root-directory session root)
      (let ((detected (chat-work-target-detect-session session)))
        (should (equal '("alpha" "beta")
                       (mapcar #'chat-work-target-name detected)))
        (should-not (chat-work-target-list session))
        (should-not (chat-work-target-active session))
        (should (= 0 (chat-work-target-registry-revision session)))))))

(ert-deftest chat-work-target-discovery-does-not-follow-directory-symlinks ()
  "Bounded discovery cannot escape through a symlinked project directory."
  (chat-work-target-test--with-session
    (let* ((root (expand-file-name "workspace" temp-dir))
           (outside (chat-work-target-test--project
                     temp-dir "outside" "Cargo.toml"))
           (link (expand-file-name "linked" root))
           (session (chat-session-create "Symlink discovery" 'kimi-code)))
      (make-directory root t)
      (make-symbolic-link outside link)
      (chat-session-set-root-directory session root)
      (should-not (chat-work-target-detect-session session)))))

(ert-deftest chat-work-target-enters-capability-snapshot-and-runtime ()
  "The frozen registry, not a live directory guess, enters Agent context."
  (chat-work-target-test--with-session
    (let* ((root (chat-work-target-test--project temp-dir "alpha" "Cargo.toml"))
           (session (chat-session-create "Runtime target" 'kimi-code "k3-256k"))
           (target (chat-work-target-register session root)))
      (chat-session-set-root-directory session temp-dir)
      (chat-session-set-working-directory session temp-dir)
      (chat-work-target-select session (chat-work-target-id target))
      (let* ((run (chat-work-target-test--run session "target-run" root))
             (snapshot (chat-agent-run-state-capability-snapshot run))
             (facts (chat-run-capability-snapshot-facts snapshot))
             (targets (alist-get 'workTargets facts))
             (runtime-targets
              (alist-get 'workTargets (chat-session-runtime-data run))))
        (should (equal (chat-work-target-id target)
                       (alist-get 'activeTargetId targets)))
        (should (= 1 (alist-get 'count runtime-targets)))
        (should (equal (chat-work-target-id target)
                       (alist-get 'id (alist-get 'active runtime-targets))))
        (should (eq :json-false (alist-get 'truncated runtime-targets)))
        (should (= 1 (length (append (alist-get 'registered targets) nil))))
        (should (stringp (alist-get 'digest targets)))))))

(ert-deftest chat-work-target-missing-path-refuses-a-new-run-snapshot ()
  "A persisted target whose directory vanished fails with a typed condition."
  (chat-work-target-test--with-session
    (let* ((root (chat-work-target-test--project temp-dir "gone" "go.mod"))
           (session (chat-session-create "Gone target" 'kimi-code))
           (target (chat-work-target-register session root)))
      (chat-work-target-select session (chat-work-target-id target))
      (delete-directory root t)
      (should-error
       (chat-run-capability-capture
        :revision 1 :run-id "missing-target-run" :provider 'kimi-code
        :model "k3-256k" :execution-session session
        :state-session session :task-id "target-task"
        :project-root temp-dir :tool-definitions nil)
       :type 'chat-work-target-path-missing))))

(ert-deftest chat-work-target-corrupt-registry-fails-closed ()
  "Duplicate identities and dangling active ids never become run facts."
  (chat-work-target-test--with-session
    (let* ((root (chat-work-target-test--project temp-dir "valid" "go.mod"))
           (session (chat-session-create "Corrupt registry" 'kimi-code))
           (target (chat-work-target-register session root))
           (record (chat-work-target-to-alist target)))
      (chat-session-metadata-set session 'workTargets
                                 (vector record (copy-tree record)))
      (should-error (chat-work-target-list session)
                    :type 'chat-work-target-error)
      (chat-session-metadata-set session 'workTargets (vector record))
      (chat-session-metadata-set session 'activeWorkTargetId "target-missing")
      (should-error (chat-work-target-registry-facts session)
                    :type 'chat-work-target-not-found))))

(ert-deftest chat-work-target-runtime-projection-is-bounded-and-keeps-active-detail ()
  "A large registry projects summaries while preserving active target detail."
  (chat-work-target-test--with-session
    (let ((session (chat-session-create "Many targets" 'kimi-code "k3-256k"))
          targets)
      (dotimes (index 17)
        (let ((root
               (chat-work-target-test--project
                temp-dir (format "project-%02d" index) "package.json")))
          (push (chat-work-target-register session root) targets)))
      (setq targets (chat-work-target-list session))
      (let* ((active (car (last targets)))
             (_selected
              (chat-work-target-select session (chat-work-target-id active)))
             (run (chat-work-target-test--run session "bounded-run" temp-dir))
             (data (chat-session-runtime-data run))
             (runtime-targets (alist-get 'workTargets data))
             (visible (append (alist-get 'registered runtime-targets) nil))
             (runtime-active (alist-get 'active runtime-targets))
             (fragment (chat-session-runtime-context-fragment run)))
        (should (= 17 (alist-get 'count runtime-targets)))
        (should (= chat-session-runtime-max-work-targets (length visible)))
        (should (eq t (alist-get 'truncated runtime-targets)))
        (should-not (alist-get 'root (car visible)))
        (should (equal (chat-work-target-id active)
                       (alist-get 'id runtime-active)))
        (should (equal (chat-work-target-root active)
                       (alist-get 'root runtime-active)))
        (should (<= (length (chat-context-fragment-payload fragment))
                    chat-session-runtime-max-projection-chars))))))

(provide 'test-chat-work-target)
;;; test-chat-work-target.el ends here
