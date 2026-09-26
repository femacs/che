;;; test-che-work-target.el --- Work-target topology tests -*- lexical-binding: t; -*-

(require 'ert)
(require 'test-helper)
(require 'che-agent)
(require 'che-session-runtime)
(require 'che-work-target)

(ert-deftest che-work-target-rejects-unknown-durable-fields ()
  "Only the exact current work-target record shape is accepted."
  (che-test-with-temp-dir
   (let* ((target (che-work-target-detect-directory temp-dir))
          (record (che-work-target-to-alist target)))
     (should-error
      (che-work-target-from-alist
       (append record '((unexpected . t))))
      :type 'che-work-target-error))))

(defmacro che-work-target-test--with-session (&rest body)
  "Run BODY with isolated session, wire and instruction storage."
  (declare (indent 0) (debug t))
  `(che-test-with-temp-dir
     (let ((che-session-directory (expand-file-name "sessions/" temp-dir))
           (che-session-wire-directory (expand-file-name "wire/" temp-dir))
           (che-task-directory (expand-file-name "tasks/" temp-dir))
           (che-task--registry (make-hash-table :test 'equal))
           (che-task--loaded-p t)
           (che-session-wire-enabled t)
           (che-project-global-agents-file
            (expand-file-name "missing-global-agents" temp-dir)))
       ,@body)))

(defun che-work-target-test--project (parent name marker)
  "Create and return a project NAME under PARENT with MARKER."
  (let ((root (expand-file-name name parent)))
    (make-directory root t)
    (with-temp-file (expand-file-name marker root)
      (insert "test"))
    root))

(defun che-work-target-test--run (session run-id root)
  "Return an Agent run for SESSION and RUN-ID rooted at ROOT."
  (let* ((che-tool-caller-current-session session)
         (snapshot
          (che-run-capability-capture
           :revision 1 :run-id run-id :provider 'kimi-code
           :model "k3-256k" :execution-session session
           :state-session session :task-id "target-task"
           :project-root root
           :connection-profile
           (che-connection-profile-resolve
            'kimi-code "k3-256k" nil session)
           :tool-definitions (che-agent--provider-tools))))
    (che-agent--run-create
     :provider 'kimi-code :model "k3-256k"
     :session session :execution-session session
     :run-id run-id :task-id "target-task"
     :send-mode 'incorporate :transport 'stream
     :turn 1 :step 0 :step-budget 8 :max-steps 8
     :phase 'preparing :project-root root
     :context-target-path root :messages nil
     :progress-state (che-agent-progress-state-create)
     :failure-state (che-agent-failure-state-create)
     :capability-snapshot snapshot)))

(defun che-work-target-test--snapshot-active-id (snapshot)
  "Return SNAPSHOT's frozen active work-target identity."
  (alist-get
   'activeTargetId
   (alist-get 'workTargets
              (che-run-capability-snapshot-facts snapshot))))

(ert-deftest che-work-target-capability-capture-establishes-missing-active-target ()
  "An explicit Session root cannot freeze as an unusable target topology."
  (che-work-target-test--with-session
    (let* ((root (che-work-target-test--project temp-dir "root" "go.mod"))
           (session (che-session-create "Target repair" 'kimi-code)))
      (che-session-set-root-directory session root)
      (che-session-set-working-directory session root)
      (let ((target (che-work-target-ensure-active session)))
        (should (equal (che-work-target-id target)
                       (che-session-metadata-get session
                                                  'activeWorkTargetId)))
        (should (= 1 (length (che-work-target-list session))))
        (should (equal (file-name-as-directory (file-truename root))
                       (che-work-target-root target)))
        (should (equal target (che-work-target-ensure-active session)))
        (should (= 1 (che-work-target-registry-revision session)))))))

(ert-deftest che-work-target-does-not-infer-target-from-working-directory ()
  "A working directory alone never repairs a missing Session root."
  (che-work-target-test--with-session
    (let* ((work (che-work-target-test--project temp-dir "work" "go.mod"))
           (session (che-session-create "No implicit target" 'kimi-code)))
      (che-session-set-working-directory session work)
      (should-not (che-work-target-ensure-active session))
      (should-not (che-session-root-directory session))
      (should-not (che-work-target-list session))
      (should-not (che-session-metadata-get session 'activeWorkTargetId))
      (should (= 0 (che-work-target-registry-revision session))))))

(ert-deftest che-work-target-detection-preserves-explicit-nested-boundary ()
  "A direct marker wins over a containing repository root."
  (che-work-target-test--with-session
    (let* ((repository (expand-file-name "repository" temp-dir))
           (nested (expand-file-name "packages/nested" repository)))
      (make-directory (expand-file-name ".git" repository) t)
      (make-directory nested t)
      (with-temp-file (expand-file-name "Cargo.toml" nested) (insert "[package]"))
      (let ((target (che-work-target-detect-directory nested)))
        (should (equal (file-name-as-directory (file-truename nested))
                       (che-work-target-root target)))
        (should (eq 'project (che-work-target-kind target)))
        (should (= 90 (che-work-target-confidence target)))
        (should (che-work-target-vcs-id target))))))

(ert-deftest che-work-target-detection-lifts-unmarked-directory-to-git-root ()
  "An unmarked child belongs to the nearest explicit repository boundary."
  (che-work-target-test--with-session
    (let* ((repository (expand-file-name "repository" temp-dir))
           (child (expand-file-name "src/deep" repository)))
      (make-directory (expand-file-name ".git" repository) t)
      (make-directory child t)
      (let ((target (che-work-target-detect-directory child)))
        (should (equal (file-name-as-directory (file-truename repository))
                       (che-work-target-root target)))
        (should (eq 'repository (che-work-target-kind target)))
        (should (= 100 (che-work-target-confidence target)))))))

(ert-deftest che-work-target-registry-is-durable-idempotent-and-guarded ()
  "Registry revisions change once and an active target cannot be removed."
  (che-work-target-test--with-session
    (let* ((alpha-root (che-work-target-test--project temp-dir "alpha" "go.mod"))
           (beta-root (che-work-target-test--project temp-dir "beta" "build.zig"))
           (session (che-session-create "Targets" 'kimi-code))
           (alpha (che-work-target-register session alpha-root)))
      (should (= 1 (che-work-target-registry-revision session)))
      (should (equal (che-work-target-id alpha)
                     (che-work-target-id
                      (che-work-target-register session alpha-root))))
      (should (= 1 (che-work-target-registry-revision session)))
      (let ((beta (che-work-target-register session beta-root)))
        (should (= 2 (che-work-target-registry-revision session)))
        (che-work-target-select session "alpha")
        (should (= 3 (che-work-target-registry-revision session)))
        (che-work-target-select session (che-work-target-id alpha))
        (should (= 3 (che-work-target-registry-revision session)))
        (should-error (che-work-target-remove session
                                               (che-work-target-id alpha))
                      :type 'che-work-target-in-use)
        (should-error (che-work-target-remove session "alpha")
                      :type 'che-work-target-not-found)
        (che-work-target-select session (che-work-target-id beta))
        (che-work-target-remove session (che-work-target-id alpha))
        (should (= 5 (che-work-target-registry-revision session)))
        (let ((loaded (che-session-load (che-session-id session))))
          (should (= 1 (length (che-work-target-list loaded))))
          (should (equal (che-work-target-id beta)
                         (che-work-target-id
                          (che-work-target-active loaded)))))))))

(ert-deftest che-work-target-change-hook-fails-before-registry-mutation ()
  "A runtime owner may reject topology change before any durable write."
  (che-work-target-test--with-session
    (let* ((alpha-root (che-work-target-test--project temp-dir "alpha" "go.mod"))
           (beta-root (che-work-target-test--project temp-dir "beta" "build.zig"))
           (session (che-session-create "Target hook" 'kimi-code))
           observed)
      (let ((che-work-target-before-change-functions
             (list
              (lambda (hook-session event payload)
                (setq observed
                      (list (eq hook-session session)
                            event
                            (alist-get 'targetId payload)
                            (che-work-target-registry-revision session)))))))
        (let ((alpha (che-work-target-register session alpha-root)))
          (should (equal (list t 'work-target-registered
                               (che-work-target-id alpha) 0)
                         observed))))
      (let ((che-work-target-before-change-functions
             (list (lambda (&rest _args) (error "runtime fence failed")))))
        (should-error (che-work-target-register session beta-root)
                      :type 'error))
      (should (= 1 (che-work-target-registry-revision session)))
      (should (= 1 (length (che-work-target-list session)))))))

(ert-deftest che-work-target-live-run-adopts-selection-at-safe-boundary ()
  "A live run retains its old route until its next snapshot boundary."
  (che-work-target-test--with-session
    (let* ((alpha-root (che-work-target-test--project temp-dir "alpha" "go.mod"))
           (beta-root (che-work-target-test--project temp-dir "beta" "build.zig"))
           (session (che-session-create "Live target switch" 'kimi-code))
           (alpha (che-work-target-register session alpha-root))
           (beta (che-work-target-register session beta-root)))
      (che-work-target-select session (che-work-target-id alpha))
      (let* ((run (che-work-target-test--run session "live-target-run" alpha-root))
             (first (che-agent-run-state-capability-snapshot run))
             (context (che-agent--execution-context run)))
        (che-run-intervention-open
         session "live-target-run" :task-id "target-task"
         :phase 'model-request :execution-context context)
        (che-run-intervention-register-runtime
         session "live-target-run" run)
        (unwind-protect
            (progn
              (che-work-target-select session (che-work-target-id beta))
              (should (equal (che-work-target-id alpha)
                             (che-work-target-test--snapshot-active-id first)))
              (should (eq first
                          (che-agent-run-state-capability-snapshot run)))
              (should
               (equal '(workTargets)
                      (plist-get
                       (che-agent-run-state-capability-snapshot-refresh-required
                        run)
                       :allowed-fields)))
              (let* ((record
                      (che-run-intervention-current session "live-target-run"))
                     (refresh
                      (che-run-intervention-execution-context-get
                       (che-run-intervention-execution-context record)
                       'capabilityRefresh)))
                (should (equal "work-target-selected"
                               (che-run-intervention-execution-context-get
                                refresh 'reason)))
                (should (equal '("workTargets")
                               (append
                                (che-run-intervention-execution-context-get
                                 refresh 'allowedFields)
                                nil))))
              (should (che-agent--synchronize-capability-snapshot run))
              (let ((second
                     (che-agent-run-state-capability-snapshot run)))
                (should (= 2 (che-run-capability-snapshot-revision second)))
                (should (equal (che-work-target-id beta)
                               (che-work-target-test--snapshot-active-id
                                second)))))
          (che-run-intervention-unregister-runtime
           session "live-target-run" run))))))

(ert-deftest che-work-target-detached-run-restores-pending-adoption ()
  "A detached durable run restores the exact target refresh after restart."
  (che-work-target-test--with-session
    (let* ((alpha-root (che-work-target-test--project temp-dir "alpha" "go.mod"))
           (beta-root (che-work-target-test--project temp-dir "beta" "build.zig"))
           (session (che-session-create "Detached target switch" 'kimi-code))
           (alpha (che-work-target-register session alpha-root))
           (beta (che-work-target-register session beta-root)))
      (che-work-target-select session (che-work-target-id alpha))
      (let* ((original
              (che-work-target-test--run
               session "detached-target-run" alpha-root))
             (context (che-agent--execution-context original)))
        (che-run-intervention-open
         session "detached-target-run" :task-id "target-task"
         :phase 'model-request :execution-context context)
        (che-work-target-select session (che-work-target-id beta))
        (let* ((record
                (che-run-intervention-current session "detached-target-run"))
               (stored (che-run-intervention-execution-context record))
               (restored
                (che-agent--run-create
                 :provider 'kimi-code :model "k3-256k"
                 :session session :execution-session session
                 :run-id "detached-target-run" :task-id "target-task"
                 :transport 'stream)))
          (should (che-run-intervention-execution-context-valid-p
                   stored (che-session-id session)
                   "detached-target-run" "target-task"))
          (che-agent--restore-execution-context restored stored)
          (should
           (equal '(workTargets)
                  (plist-get
                   (che-agent-run-state-capability-snapshot-refresh-required
                    restored)
                   :allowed-fields)))
          (should (equal (che-work-target-id alpha)
                         (che-work-target-test--snapshot-active-id
                          (che-agent-run-state-capability-snapshot restored))))
          (should (che-agent--synchronize-capability-snapshot restored))
          (should (equal (che-work-target-id beta)
                         (che-work-target-test--snapshot-active-id
                          (che-agent-run-state-capability-snapshot
                           restored)))))))))

(ert-deftest che-work-target-removal-observes-task-and-plan-dependencies ()
  "Open tasks and plans retain their frozen target after another is selected."
  (che-work-target-test--with-session
    (let* ((alpha-root (che-work-target-test--project temp-dir "alpha" "go.mod"))
           (beta-root (che-work-target-test--project temp-dir "beta" "build.zig"))
           (session (che-session-create "Target dependencies" 'kimi-code))
           (alpha (che-work-target-register session alpha-root))
           (beta (che-work-target-register session beta-root)))
      (che-work-target-select session (che-work-target-id alpha))
      (let ((task
             (che-agent--create-task
              (list :session session :provider 'kimi-code :model "k3-256k"
                    :run-id "target-dependency-run"
                    :task-id "target-dependency-task"))))
        (should (equal (che-work-target-id alpha)
                       (che-work-target--metadata-value
                        (che-task-metadata task) 'workTargetId)))
        (che-work-target-select session (che-work-target-id beta))
        (should-error
         (che-work-target-remove session (che-work-target-id alpha))
         :type 'che-work-target-in-use)
        (che-task-transition task 'cancelled)
        (let ((plan
               (che-work-plan-create
                session "Retain alpha"
                '(((title . "Inspect alpha") (acceptance . "checked")))
                :work-target-id (che-work-target-id alpha))))
          (should (equal (che-work-target-id alpha)
                         (che-work-target--metadata-value
                          (che-work-plan-metadata plan) 'workTargetId)))
          (setq session (che-session-load (che-session-id session))
                plan (che-work-plan-current session))
          (should-error
           (che-work-target-remove session (che-work-target-id alpha))
           :type 'che-work-target-in-use)
          (che-work-plan-cancel
           session (che-work-plan-id plan) (che-work-plan-revision plan)))
        (che-work-target-remove session (che-work-target-id alpha))
        (should-not
         (seq-find
          (lambda (target)
            (equal (che-work-target-id alpha)
                   (che-work-target-id target)))
          (che-work-target-list session)))))))

(ert-deftest che-work-target-discovery-finds-two-projects-without-selecting ()
  "Bounded discovery reports sibling projects but mutates no registry."
  (che-work-target-test--with-session
    (let* ((root (expand-file-name "workspace" temp-dir))
           (_alpha (che-work-target-test--project root "alpha" "Cargo.toml"))
           (_beta (che-work-target-test--project root "beta" "package.json"))
           (session (che-session-create "Discover" 'kimi-code)))
      (make-directory root t)
      (che-session-set-root-directory session root)
      (let ((detected (che-work-target-detect-session session)))
        (should (equal '("alpha" "beta")
                       (mapcar #'che-work-target-name detected)))
        (should-not (che-work-target-list session))
        (should-not (che-work-target-active session))
        (should (= 0 (che-work-target-registry-revision session)))))))

(ert-deftest che-work-target-discovery-does-not-follow-directory-symlinks ()
  "Bounded discovery cannot escape through a symlinked project directory."
  (che-work-target-test--with-session
    (let* ((root (expand-file-name "workspace" temp-dir))
           (outside (che-work-target-test--project
                     temp-dir "outside" "Cargo.toml"))
           (link (expand-file-name "linked" root))
           (session (che-session-create "Symlink discovery" 'kimi-code)))
      (make-directory root t)
      (make-symbolic-link outside link)
      (che-session-set-root-directory session root)
      (should-not (che-work-target-detect-session session)))))

(ert-deftest che-work-target-enters-capability-snapshot-and-runtime ()
  "The frozen registry, not a live directory guess, enters Agent context."
  (che-work-target-test--with-session
    (let* ((root (che-work-target-test--project temp-dir "alpha" "Cargo.toml"))
           (session (che-session-create "Runtime target" 'kimi-code "k3-256k"))
           (target (che-work-target-register session root)))
      (che-session-set-root-directory session temp-dir)
      (che-session-set-working-directory session temp-dir)
      (che-work-target-select session (che-work-target-id target))
      (let* ((run (che-work-target-test--run session "target-run" root))
             (snapshot (che-agent-run-state-capability-snapshot run))
             (facts (che-run-capability-snapshot-facts snapshot))
             (targets (alist-get 'workTargets facts))
             (runtime-targets
              (alist-get 'workTargets (che-session-runtime-data run))))
        (should (equal (che-work-target-id target)
                       (alist-get 'activeTargetId targets)))
        (should (= 1 (alist-get 'count runtime-targets)))
        (should (equal (che-work-target-id target)
                       (alist-get 'id (alist-get 'active runtime-targets))))
        (should (eq :json-false (alist-get 'truncated runtime-targets)))
        (should (= 1 (length (append (alist-get 'registered targets) nil))))
        (should (stringp (alist-get 'digest targets)))))))

(ert-deftest che-work-target-missing-path-refuses-a-new-run-snapshot ()
  "A persisted target whose directory vanished fails with a typed condition."
  (che-work-target-test--with-session
    (let* ((root (che-work-target-test--project temp-dir "gone" "go.mod"))
           (session (che-session-create "Gone target" 'kimi-code))
           (target (che-work-target-register session root)))
      (che-work-target-select session (che-work-target-id target))
      (delete-directory root t)
      (should-error
       (che-run-capability-capture
        :revision 1 :run-id "missing-target-run" :provider 'kimi-code
        :model "k3-256k" :execution-session session
        :state-session session :task-id "target-task"
        :project-root temp-dir :tool-definitions nil)
       :type 'che-work-target-path-missing))))

(ert-deftest che-work-target-corrupt-registry-fails-closed ()
  "Duplicate identities and dangling active ids never become run facts."
  (che-work-target-test--with-session
    (let* ((root (che-work-target-test--project temp-dir "valid" "go.mod"))
           (session (che-session-create "Corrupt registry" 'kimi-code))
           (target (che-work-target-register session root))
           (record (che-work-target-to-alist target)))
      (che-session-metadata-set session 'workTargets
                                 (vector record (copy-tree record)))
      (should-error (che-work-target-list session)
                    :type 'che-work-target-error)
      (che-session-metadata-set session 'workTargets (vector record))
      (che-session-metadata-set session 'activeWorkTargetId "target-missing")
      (should-error (che-work-target-registry-facts session)
                    :type 'che-work-target-not-found))))

(ert-deftest che-work-target-runtime-projection-is-bounded-and-keeps-active-detail ()
  "A large registry projects summaries while preserving active target detail."
  (che-work-target-test--with-session
    (let ((session (che-session-create "Many targets" 'kimi-code "k3-256k"))
          targets)
      (dotimes (index 17)
        (let ((root
               (che-work-target-test--project
                temp-dir (format "project-%02d" index) "package.json")))
          (push (che-work-target-register session root) targets)))
      (setq targets (che-work-target-list session))
      (let* ((active (car (last targets)))
             (_selected
              (che-work-target-select session (che-work-target-id active)))
             (run (che-work-target-test--run session "bounded-run" temp-dir))
             (data (che-session-runtime-data run))
             (runtime-targets (alist-get 'workTargets data))
             (visible (append (alist-get 'registered runtime-targets) nil))
             (runtime-active (alist-get 'active runtime-targets))
             (fragment (che-session-runtime-context-fragment run)))
        (should (= 17 (alist-get 'count runtime-targets)))
        (should (= che-session-runtime-max-work-targets (length visible)))
        (should (eq t (alist-get 'truncated runtime-targets)))
        (should-not (alist-get 'root (car visible)))
        (should (equal (che-work-target-id active)
                       (alist-get 'id runtime-active)))
        (should (equal (che-work-target-root active)
                       (alist-get 'root runtime-active)))
        (should (<= (length (che-context-fragment-payload fragment))
                    che-session-runtime-max-projection-chars))))))

(provide 'test-che-work-target)
;;; test-che-work-target.el ends here
