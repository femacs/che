;;; test-che-code-verify.el --- Verification contract tests -*- lexical-binding: t -*-

(require 'ert)
(require 'test-helper)
(require 'che-code-verify)
(require 'che-approval)

(defun che-code-verify-test--step (kind &optional required)
  "Return a minimal verification step of KIND."
  (che-verification-step-create
   :id (symbol-name kind) :kind kind :argv (list "verify" (symbol-name kind))
   :directory default-directory :timeout-seconds 5 :max-output-bytes 128
   :trigger 'changed :required-p required :approval-class 'inspect))

(defun che-code-verify-test--profile (&rest steps)
  "Return a temporary verification profile containing STEPS."
  (che-verification-profile-create
   :id "test-profile"
   :project-root (or (and steps
                          (che-verification-step-directory (car steps)))
                     default-directory)
   :source 'test
   :steps steps :repair-limit 2))

(defun che-code-verify-test--install-execution-backends ()
  "Install local plus a deterministic restricted backend test double."
  (che-execution-install-local-backend)
  (che-execution-register-backend
   (che-execution-backend-create
    :id 'darwin-sandbox
    :capabilities
    (che-execution-capabilities-create
     :filesystem 'scoped :network 'controlled :environment 'explicit
     :timeout t :process-tree-cleanup t :platform 'test
     :availability "available")
    :start-function #'che-execution--local-start
    :cancel-function #'che-execution--local-cancel
    :live-p-function #'che-execution--local-live-p)))

(ert-deftest che-code-verify-contract-rejects-shell-and-invalid-status ()
  "Verification commands are argv-only and result statuses are closed."
  (should-error
   (che-code-verify-validate-step
    (che-verification-step-create
     :id "bad" :kind 'test :argv "bash -c false")))
  (should-error
   (che-code-verify-result-create :id "bad" :status 'successful))
  (dolist (status '(passed failed cancelled timed-out not-run blocked))
    (should (che-code-verification-status-p status))))

(ert-deftest che-code-verify-detects-manifest-commands-deterministically ()
  "Manifest detection yields ordered argv without installing anything."
  (che-test-with-temp-dir
   (with-temp-file (expand-file-name "package.json" temp-dir)
     (insert "{\"scripts\":{\"build\":\"x\",\"test\":\"x\",\"lint\":\"x\",\"typecheck\":\"x\"}}"))
   (let* ((first (che-code-verify-plan temp-dir '("src/a.ts")))
          (second (che-code-verify-plan temp-dir '("src/a.ts")))
          (steps (che-verification-profile-steps first)))
     (should (equal (mapcar #'che-verification-step-kind steps)
                    '(lint typecheck test build)))
     (should (equal (mapcar #'che-verification-step-argv steps)
                    (mapcar #'che-verification-step-argv
                            (che-verification-profile-steps second))))
     (should (cl-every (lambda (step)
                         (cl-every #'stringp
                                   (che-verification-step-argv step)))
                       steps)))))

(ert-deftest che-code-verify-prefers-exact-runtime-contract ()
  "A trusted task command outranks project and detected verification policy."
  (che-test-with-temp-dir
   (with-temp-file (expand-file-name "test.js" temp-dir)
     (insert ""))
   (with-temp-file (expand-file-name ".che-verification.json" temp-dir)
     (insert
      "{\"id\":\"project\",\"steps\":[{\"id\":\"generic\","
      "\"kind\":\"test\",\"argv\":[\"node\",\"test.js\"],"
      "\"required\":true}]}"))
   (let* ((profile
           (che-code-verify-plan
            temp-dir nil
            '(:verification-commands (("node" "test.js" "normalize")))))
          (steps (che-verification-profile-steps profile))
          (step (car steps)))
     (should (eq (che-verification-profile-source profile)
                 'runtime-contract))
     (should (= (length steps) 1))
     (should (equal (che-verification-step-argv step)
                    '("node" "test.js" "normalize")))
     (should (che-verification-step-required-p step))
     (should (eq (che-verification-step-trigger step) 'always))
     (should (equal (file-name-as-directory (file-truename temp-dir))
                    (che-verification-step-directory step))))))

(ert-deftest che-code-verify-rejects-malformed-runtime-contract-context ()
  "An internal caller cannot smuggle unbounded or empty argv into a profile."
  (che-test-with-temp-dir
   (should-error
    (che-code-verify-plan
     temp-dir nil '(:verification-commands (("node" "")))))))

(ert-deftest che-code-verify-detects-conventional-language-tests ()
  "Conventional small projects get argv-only checks without project config."
  (dolist (case '(("test_sample.py" . ("python3" "-m" "unittest"))
                  ("test.js" . ("node" "test.js"))
                  ("sample-test.el" . ("emacs" "-Q" "--batch" "-L" "."
                                        "-l" "sample-test.el" "--eval"
                                        "(ert-run-tests-batch-and-exit)"))))
    (che-test-with-temp-dir
     (with-temp-file (expand-file-name (car case) temp-dir)
       (insert ""))
     (let* ((profile (che-code-verify-plan temp-dir nil))
            (steps (che-verification-profile-steps profile)))
       (should (= (length steps) 1))
       (should (equal (che-verification-step-argv (car steps))
                      (cdr case)))))))

(ert-deftest che-code-verify-composes-multiple-language-ecosystems ()
  "A polyglot repository keeps checks for every detected ecosystem."
  (che-test-with-temp-dir
   (with-temp-file (expand-file-name "go.mod" temp-dir)
     (insert "module example.test/polyglot\n"))
   (with-temp-file (expand-file-name "test_sample.py" temp-dir)
     (insert ""))
   (let* ((profile (che-code-verify-plan temp-dir nil))
          (steps (che-verification-profile-steps profile)))
     (should (equal (mapcar #'che-verification-step-id steps)
                    '("go-test" "python-test" "go-build"))))))

(ert-deftest che-code-verify-keeps-conventional-javascript-steps-distinct ()
  "Multiple conventional JavaScript entrypoints retain stable identities."
  (che-test-with-temp-dir
   (dolist (name '("test.js" "test.mjs"))
     (with-temp-file (expand-file-name name temp-dir)
       (insert "")))
   (let* ((profile (che-code-verify-plan temp-dir nil))
          (steps (che-verification-profile-steps profile)))
     (should (equal (mapcar #'che-verification-step-id steps)
                    '("javascript-test-js" "javascript-test-mjs")))
     (should (equal (mapcar #'che-verification-step-argv steps)
                    '(("node" "test.js") ("node" "test.mjs")))))))

(ert-deftest che-code-verify-detects-authoritative-extended-language-checks ()
  "Extended ecosystems produce checks only from authoritative markers."
  (dolist
      (case
       `(("build.zig"
          "pub fn build(b: *std.Build) void { _ = b.step(\"test\", \"Run\"); }"
          "zig-test" ("zig" "build" "test"))
         ("pom.xml" "<project/>"
          "java-maven-test" ("mvn" "-o" "test"))
         ("tsconfig.json" "{}"
          "typescript-typecheck" ("tsc" "--noEmit" "--project" "tsconfig.json"))
         ("Makefile" "test:\n\t@true\n"
          "make-test" ("make" "test"))))
    (che-test-with-temp-dir
     (with-temp-file (expand-file-name (nth 0 case) temp-dir)
       (insert (nth 1 case)))
     (let* ((profile (che-code-verify-plan temp-dir nil))
            (steps (che-verification-profile-steps profile)))
       (should (= (length steps) 1))
       (should (equal (che-verification-step-id (car steps)) (nth 2 case)))
       (should (equal (che-verification-step-argv (car steps)) (nth 3 case)))))))

(ert-deftest che-code-verify-prefers-project-local-typescript-compiler ()
  "TypeScript verification uses the project's executable compiler when present."
  (che-test-with-temp-dir
   (let ((compiler (expand-file-name "node_modules/.bin/tsc" temp-dir)))
     (make-directory (file-name-directory compiler) t)
     (with-temp-file compiler (insert "#!/bin/sh\nexit 0\n"))
     (set-file-modes compiler #o755)
     (with-temp-file (expand-file-name "tsconfig.json" temp-dir)
       (insert "{}"))
     (let* ((profile (che-code-verify-plan temp-dir nil))
            (step (car (che-verification-profile-steps profile))))
       (should (equal (che-verification-step-argv step)
                      (list (file-truename compiler)
                            "--noEmit" "--project" "tsconfig.json")))))))

(ert-deftest che-code-verify-prefers-checked-in-java-wrapper ()
  "Java verification uses the checked-in offline wrapper before global tools."
  (che-test-with-temp-dir
   (let ((wrapper (expand-file-name "gradlew" temp-dir)))
     (make-directory (expand-file-name "gradle/wrapper" temp-dir) t)
     (with-temp-file wrapper (insert "#!/bin/sh\nexit 0\n"))
     (set-file-modes wrapper #o755)
     (with-temp-file (expand-file-name "build.gradle.kts" temp-dir)
       (insert "plugins { java }"))
     (with-temp-file
         (expand-file-name "gradle/wrapper/gradle-wrapper.properties" temp-dir)
       (insert "distributionUrl=local"))
     (let* ((profile (che-code-verify-plan temp-dir nil))
            (step (car (che-verification-profile-steps profile))))
       (should (equal (che-verification-step-argv step)
                      (list (file-truename wrapper) "--offline" "test")))))))

(ert-deftest che-code-verify-project-config-overrides-language-detection ()
  "Explicit project policy remains authoritative over language adapters."
  (che-test-with-temp-dir
   (with-temp-file (expand-file-name "build.zig" temp-dir)
     (insert "pub fn build(b: *std.Build) void { _ = b.step(\"test\", \"Run\"); }"))
   (with-temp-file (expand-file-name ".che-verification.json" temp-dir)
     (insert
      "{\"id\":\"explicit\",\"steps\":[{\"id\":\"chosen\",\"kind\":\"test\",\"argv\":[\"verify\"],\"required\":true}]}"))
   (let* ((profile (che-code-verify-plan temp-dir nil))
          (steps (che-verification-profile-steps profile)))
     (should (eq (che-verification-profile-source profile) 'project-config))
     (should (equal (mapcar #'che-verification-step-id steps) '("chosen"))))))

(ert-deftest che-code-verify-rejects-versioned-project-config ()
  "Project verification has one current configuration shape."
  (che-test-with-temp-dir
   (with-temp-file (expand-file-name ".che-verification.json" temp-dir)
     (insert
      "{\"id\":\"old\",\"revision\":\"1\",\"steps\":[{\"id\":\"test\",\"kind\":\"test\",\"argv\":[\"true\"],\"required\":true}]}"))
   (should-error (che-code-verify-plan temp-dir nil))))

(ert-deftest che-code-verify-rejects-unknown-project-step-fields ()
  "Configured verification steps never guess obsolete field meanings."
  (che-test-with-temp-dir
   (with-temp-file (expand-file-name ".che-verification.json" temp-dir)
     (insert
      "{\"id\":\"project\",\"steps\":[{\"id\":\"test\",\"kind\":\"test\",\"argv\":[\"true\"],\"required\":true,\"command\":\"true\"}]}"))
   (should-error (che-code-verify-plan temp-dir nil))))

(ert-deftest che-code-verify-rejects-versioned-durable-results ()
  "Durable verification results cannot revive the removed revision layer."
  (let* ((result
          (che-code-verify-result-create
           :id "verification" :profile-id "profile" :project-root "/tmp/"
           :source 'test :status 'not-run :step-results nil :repair-round 0))
         (task
          (che-task-create
           :id "verification" :kind 'verification
           :result (append (che-code-verify-result-data result)
                           '((revision . "1"))))))
    (should-error (che-code-verify--result-from-task task))))

(ert-deftest che-code-verify-clojure-cli-requires-explicit-project-config ()
  "A Clojure CLI test command is accepted only as explicit project authority."
  (che-test-with-temp-dir
   (with-temp-file (expand-file-name "deps.edn" temp-dir)
     (insert "{:aliases {:test {:main-opts [\"-m\" \"sample.test-runner\"]}}}"))
   (with-temp-file (expand-file-name ".che-verification.json" temp-dir)
     (insert
      "{\"id\":\"clojure\",\"steps\":[{\"id\":\"clojure-test\",\"kind\":\"test\",\"argv\":[\"clojure\",\"-Srepro\",\"-M:test\"],\"required\":true}]}"))
   (let* ((profile (che-code-verify-plan temp-dir nil))
          (step (car (che-verification-profile-steps profile))))
     (should (eq (che-verification-profile-source profile) 'project-config))
     (should (equal (che-verification-step-argv step)
                    '("clojure" "-Srepro" "-M:test"))))))

(ert-deftest che-code-verify-does-not-duplicate-package-typecheck ()
  "A package typecheck script remains the sole TypeScript authority."
  (che-test-with-temp-dir
   (with-temp-file (expand-file-name "package.json" temp-dir)
     (insert "{\"scripts\":{\"typecheck\":\"tsc --noEmit\"}}"))
   (with-temp-file (expand-file-name "tsconfig.json" temp-dir)
     (insert "{}"))
   (let* ((profile (che-code-verify-plan temp-dir '("src/a.ts")))
          (steps (che-verification-profile-steps profile)))
     (should (equal (mapcar #'che-verification-step-id steps)
                    '("javascript-typecheck"))))))

(ert-deftest che-code-verify-refuses-ambiguous-extended-language-markers ()
  "A source suffix or incomplete build marker never invents a verifier."
  (dolist (files '(("build.zig" . "pub fn build(_: *std.Build) void {}")
                   ("deps.edn" . "{:aliases {:test {:extra-paths [\"test\"]}}}")
                   ("build.gradle" . "plugins { id 'java' }")
                   ("main.c" . "int main(void) { return 0; }")
                   ("query.sql" . "select 1;")
                   ("Makefile" . "build:\n\t@true\n")))
    (che-test-with-temp-dir
     (with-temp-file (expand-file-name (car files) temp-dir)
       (insert (cdr files)))
     (should-not
      (che-verification-profile-steps
       (che-code-verify-plan temp-dir (list (car files))))))))

(ert-deftest che-code-verify-rejects-duplicate-step-identities ()
  "Polyglot profile composition cannot create ambiguous result identities."
  (che-test-with-temp-dir
   (let ((left (che-code-verify-test--step 'test t))
         (right (che-code-verify-test--step 'test t)))
     (should-error
      (che-code-verify-validate-profile
       (che-code-verify-test--profile left right))))))

(ert-deftest che-code-verify-unrecognized-project-is-not-run ()
  "No recognizable command never becomes a false pass."
  (che-test-with-temp-dir
   (let* ((profile (che-code-verify-plan temp-dir nil))
          (result (che-code-verify-run-sync profile)))
     (should (null (che-verification-profile-steps profile)))
     (should (eq (che-code-verify-result-status result) 'not-run)))))

(ert-deftest che-code-verify-spawns-a-distinct-child-of-the-agent-task ()
  "Verification must not replace its running Agent correlation task."
  (che-test-with-temp-dir
   (let ((che-task-directory (expand-file-name "tasks/" che-state-dir))
         (che-task--registry (make-hash-table :test 'equal))
         (che-task--loaded-p t))
     (let* ((agent-task
             (che-task-adopt
              :id "agent-task" :kind 'agent :title "Agent run"
              :status 'running :session-id "session" :source 'agent))
            (profile (che-code-verify-plan temp-dir nil))
            (result
             (che-code-verify-run-sync
              profile '(:session-id "session" :turn-id 1
                        :task-id "agent-task" :run-id "run")))
            (verification-task
             (che-task-get (che-code-verify-result-task-id result))))
       (should (eq (che-code-verify-result-status result) 'not-run))
       (should-not (equal (che-code-verify-result-task-id result)
                          "agent-task"))
       (should (equal (che-code-verify-result-parent-task-id result)
                      "agent-task"))
       (should (eq (che-task-status agent-task) 'running))
       (should (eq (che-task-status verification-task) 'completed))
       (should (equal (che-task-parent-id verification-task) "agent-task"))))))

(ert-deftest che-code-verify-runtime-evidence-correlates-task-execution-and-wire ()
  "A real check is traceable through all existing runtime authorities."
  (che-test-with-temp-dir
   (let ((che-execution-directory (expand-file-name "executions/" che-state-dir))
         (che-task-directory (expand-file-name "tasks/" che-state-dir))
         (che-execution--records (make-hash-table :test 'equal))
         (che-execution--backends (make-hash-table :test 'eq))
         (che-task--registry (make-hash-table :test 'equal))
         (che-task--loaded-p t)
         (che-session-wire--sequences (make-hash-table :test 'equal))
         (che-session-wire--sizes (make-hash-table :test 'equal)))
     (che-code-verify-test--install-execution-backends)
     (let* ((step (che-verification-step-create
                   :id "test" :kind 'test
                   :argv (list invocation-name "-Q" "--batch"
                               "--eval" "(kill-emacs 0)")
                   :directory temp-dir :timeout-seconds 5
                   :max-output-bytes 1024 :trigger 'changed
                   :required-p t :approval-class 'inspect))
            (profile (che-code-verify-test--profile step))
            (result (che-code-verify-run-sync
                     profile '(:session-id "verify-session")))
            (item (car (che-code-verify-result-step-results result)))
            (task (che-task-get (che-code-verify-result-task-id result))))
       (should (eq (che-code-verify-result-status result) 'passed))
       (should task)
       (should (eq (che-task-status task) 'completed))
       (should (che-verification-step-result-execution-id item))
       (should (che-execution-get
                (che-verification-step-result-execution-id item)))
       (with-temp-buffer
         (insert-file-contents (che-session-wire-file "verify-session"))
         (should (search-forward "verification-step-started" nil t))
         (should (search-forward "verification-step-completed" nil t))
         (should (search-forward "verification-completed" nil t)))
       (let ((id (che-code-verify-result-id result)))
         (clrhash che-code-verify--results)
         (clrhash che-task--registry)
         (setq che-task--loaded-p nil)
         (should (eq (che-code-verify-result-status
                      (che-code-verify-get id))
                     'passed)))))))

(ert-deftest che-code-verify-required-failures-never-pass ()
  "Every seeded verification kind fails the overall result when required."
  (dolist (kind '(format lint typecheck test build))
    (let* ((profile (che-code-verify-test--profile
                     (che-code-verify-test--step kind t)))
           (che-code-verify-executor
            (lambda (_step _context callback)
              (funcall callback
                       (list :status 'failed :exit-code 1
                             :output (format "%s failed" kind)))))
           (result (che-code-verify-run-sync profile)))
      (should (eq (che-code-verify-result-status result) 'failed))
      (should (eq (che-verification-step-result-kind
                   (car (che-code-verify-result-step-results result)))
                  kind)))))

(ert-deftest che-code-verify-classifies-runtime-terminal-states ()
  "Blocked, timeout, cancellation and output limits remain explicit."
  (dolist (pair '((blocked . blocked)
                  (timed-out . timed-out)
                  (cancelled . cancelled)
                  (output-limit . failed)))
    (let* ((profile (che-code-verify-test--profile
                     (che-code-verify-test--step 'test t)))
           (che-code-verify-executor
            (lambda (_step _context callback)
              (funcall callback
                       (list :status (car pair) :reason (symbol-name (car pair))))))
           (result (che-code-verify-run-sync profile)))
      (should (eq (che-code-verify-result-status result) (cdr pair))))))

(ert-deftest che-code-verify-default-executor-bounds-runtime-failures ()
  "The execution adapter enforces missing command, timeout, and output limits."
  (che-test-with-temp-dir
   (let ((che-execution-directory (expand-file-name "executions/" che-state-dir))
         (che-execution--records (make-hash-table :test 'equal))
         (che-execution--backends (make-hash-table :test 'eq)))
     (che-code-verify-test--install-execution-backends)
     (cl-labels
         ((run (argv timeout limit)
            (let ((che-code-verify-executor #'che-code-verify--execute-step))
              (che-code-verify-run-sync
               (che-code-verify-test--profile
                (che-verification-step-create
                 :id "test" :kind 'test :argv argv :directory temp-dir
                 :timeout-seconds timeout :max-output-bytes limit
                 :trigger 'changed :required-p t :approval-class 'inspect))))))
       (should (eq (che-code-verify-result-status
                    (run '("che-command-that-does-not-exist") 1 128))
                   'blocked))
       (should (eq (che-code-verify-result-status
                    (run (list invocation-name "-Q" "--batch" "--eval"
                               "(sleep-for 2)")
                         0.05 128))
                   'timed-out))
       (let* ((result
               (run (list invocation-name "-Q" "--batch" "--eval"
                          "(princ (make-string 4096 ?x))")
                    2 64))
              (item (car (che-code-verify-result-step-results result))))
         (should (eq (che-code-verify-result-status result) 'failed))
         (should (equal (che-verification-step-result-reason item)
                        "output-limit")))))))

(ert-deftest che-code-verify-cancellation-closes-the-live-execution ()
  "Cancellation becomes an explicit result and leaves no live execution."
  (che-test-with-temp-dir
   (let ((che-execution-directory (expand-file-name "executions/" che-state-dir))
         (che-execution--records (make-hash-table :test 'equal))
         (che-execution--backends (make-hash-table :test 'eq))
         (che-code-verify-executor #'che-code-verify--execute-step)
         result)
     (che-code-verify-test--install-execution-backends)
     (let* ((profile
             (che-code-verify-test--profile
              (che-verification-step-create
               :id "test" :kind 'test
               :argv (list invocation-name "-Q" "--batch" "--eval"
                           "(sleep-for 2)")
               :directory temp-dir :timeout-seconds 2 :max-output-bytes 128
               :trigger 'changed :required-p t :approval-class 'inspect)))
            (handle (che-code-verify-run
                     profile :on-complete (lambda (value) (setq result value)))))
       (funcall (plist-get handle :cancel))
       (while (null result) (accept-process-output nil 0.01))
       (should (eq (che-code-verify-result-status result) 'cancelled))
       (should-not (seq-some #'che-execution-live-p
                             (che-execution-list)))))))

(ert-deftest che-code-verify-fingerprints-preexisting-failures ()
  "Preflight fingerprints distinguish old and newly observed failures."
  (let* ((old (che-code-verify-failure-fingerprint
               'test 1 "old failure\nline 2"))
         (same (che-code-verify-classify-failure old (list old)))
         (new (che-code-verify-classify-failure
               (che-code-verify-failure-fingerprint 'test 1 "new failure")
               (list old))))
    (should (eq same 'pre-existing))
    (should (eq new 'newly-observed))))

(ert-deftest che-code-verify-without-baseline-preserves-unknown-causality ()
  "Missing dependencies and ordinary failures do not imply code regressions."
  (let ((step (che-code-verify-test--step 'test t)))
    (dolist (output '("python3: No module named pytest" "assertion failed"))
      (let ((result (che-code-verify--normalize-step-result
                     step (list :status 'failed :exit-code 1 :output output)
                     nil)))
        (should (eq (che-verification-step-result-status result) 'failed))
        (should (= (che-verification-step-result-exit-code result) 1))
        (should (equal (che-verification-step-result-output result) output))
        (should (eq (che-verification-step-result-classification result)
                    'unclassified))))
    (dolist (status '(cancelled timed-out blocked))
      (let ((result (che-code-verify--normalize-step-result
                     step (list :status status :reason "original reason") nil)))
        (should (eq (che-verification-step-result-status result) status))
        (should (equal (che-verification-step-result-reason result)
                       "original reason"))
        (should (eq (che-verification-step-result-classification result)
                    'unclassified))))
    (let ((passed (che-code-verify--normalize-step-result
                   step '(:status passed :exit-code 0 :output "ok") nil)))
      (should-not (che-verification-step-result-fingerprint passed))
      (should-not (che-verification-step-result-classification passed)))))

(ert-deftest che-code-verify-repair-passes-after-one-new-diff ()
  "One repair can replace failure evidence with a passing rerun."
  (let ((attempt 0)
        (repairs 0)
        final)
    (let ((che-code-verify-executor
           (lambda (_step _context callback)
             (cl-incf attempt)
             (funcall callback
                      (if (= attempt 1)
                          '(:status failed :exit-code 1 :output "first")
                        '(:status passed :exit-code 0 :output "ok"))))))
      (che-code-verify-run-with-repair
       (che-code-verify-test--profile
        (che-code-verify-test--step 'test t))
       (lambda (_feedback _round done)
         (cl-incf repairs)
         (funcall done '(:changed-files ("src/a.el") :diff-digest "new")))
       :allowed-paths '("src/a.el")
       :on-complete (lambda (result) (setq final result))))
    (should (eq (che-code-verify-result-status final) 'passed))
    (should (= repairs 1))
    (should (= (che-code-verify-result-repair-round final) 1))))

(ert-deftest che-code-verify-repair-stops-on-identical-failure ()
  "An unchanged failure fingerprint terminates before the repair budget."
  (let ((repairs 0)
        final)
    (let ((che-code-verify-executor
           (lambda (_step _context callback)
             (funcall callback
                      '(:status failed :exit-code 1 :output "same")))))
      (che-code-verify-run-with-repair
       (che-code-verify-test--profile
        (che-code-verify-test--step 'test t))
       (lambda (_feedback _round done)
         (cl-incf repairs)
         (funcall done '(:changed-files ("src/a.el") :diff-digest "new")))
       :allowed-paths '("src/a.el")
       :on-complete (lambda (result) (setq final result))))
    (should (eq (che-code-verify-result-status final) 'failed))
    (should (= repairs 1))
    (should (equal (che-code-verify-result-stop-reason final)
                   "unchanged-failure"))))

(ert-deftest che-code-verify-repair-rejects-unrelated-files ()
  "Repair changes outside the owned set are rejected and rolled back."
  (let ((rolled-back nil)
        final
        (che-code-verify-executor
         (lambda (_step _context callback)
           (funcall callback '(:status failed :exit-code 1 :output "bad")))))
    (che-code-verify-run-with-repair
     (che-code-verify-test--profile
      (che-code-verify-test--step 'test t))
     (lambda (_feedback _round done)
       (funcall done '(:changed-files ("other.txt") :diff-digest "outside")))
     :allowed-paths '("src/a.el")
     :rollback-function (lambda () (setq rolled-back t))
     :on-complete (lambda (result) (setq final result)))
    (should rolled-back)
    (should (eq (che-code-verify-result-status final) 'blocked))
    (should (equal (che-code-verify-result-stop-reason final)
                   "repair-outside-allowed-paths"))))

(ert-deftest che-code-verify-live-summary-never-loads-durable-tasks ()
  "Final-answer projection only consults this process's current-turn facts."
  (let* ((che-code-verify--results (make-hash-table :test 'equal))
         (older (che-code-verify-result-create
                 :id "older" :status 'failed :session-id "session"
                 :turn-id 3 :created-at 10))
         (newer (che-code-verify-result-create
                 :id "newer" :status 'passed :session-id "session"
                 :turn-id 3 :created-at 20)))
    (puthash "older" older che-code-verify--results)
    (puthash "newer" newer che-code-verify--results)
    (cl-letf (((symbol-function 'che-task-list)
               (lambda () (ert-fail "live lookup touched durable tasks"))))
      (should (eq (che-code-verify-latest-for-session "session" 3) newer))
      (should-not (che-code-verify-latest-for-session "session" 4)))))

(ert-deftest che-code-verify-plans-have-unique-scoped-runtime-identities ()
  "Each resolved plan is an opaque handle owned by its session and Agent task."
  (che-test-with-temp-dir
   (let ((che-code-verify--profiles (make-hash-table :test 'equal))
         (che-code-verify--profile-contexts (make-hash-table :test 'equal)))
     (with-temp-file (expand-file-name ".che-verification.json" temp-dir)
       (insert
        "{\"id\":\"project\",\"steps\":[{\"id\":\"test\","
        "\"kind\":\"test\",\"argv\":[\"sh\",\"test-one\",\"active\"],"
        "\"required\":true}]}"))
     (let ((first (che-code-verify-plan
                   temp-dir nil '(:session-id "session-a" :task-id "task-a")))
           (second (che-code-verify-plan
                    temp-dir nil '(:session-id "session-b" :task-id "task-b"))))
       (should-not (equal (che-verification-profile-id first)
                          (che-verification-profile-id second)))
       (should (eq first
                   (che-code-verify-latest-profile-for-context
                    "session-a" "task-a")))
       (should (eq second
                   (che-code-verify-latest-profile-for-context
                    "session-b" "task-b")))
       (should-not
        (che-code-verify-profile-owned-p
         (che-verification-profile-id first) "session-b" "task-b"))))))

(ert-deftest che-code-verify-dangerous-mode-runs-on-the-local-backend ()
  "Dangerous mode lifts verification isolation to the local backend."
  (che-test-with-temp-dir
   (let ((che-approval-mode 'dangerous)
         (step (che-code-verify-test--step 'test t))
         (context (list :project-root temp-dir :session-id "s1")))
     (setf (che-verification-step-directory step) temp-dir)
     (let ((request (che-code-verify--execution-request step context)))
       (should (eq (che-execution-request-backend request) 'local))
       (should (eq (che-execution-request-policy request) 'local))))))

(ert-deftest che-code-verify-manual-mode-keeps-the-build-sandbox ()
  "Manual verification stays on the build sandbox."
  (che-test-with-temp-dir
   (let ((che-approval-mode 'manual)
         (che-execution--backends (make-hash-table :test 'eq))
         (step (che-code-verify-test--step 'test t))
         (context (list :project-root temp-dir :session-id "s1")))
     (che-code-verify-test--install-execution-backends)
     (setf (che-verification-step-directory step) temp-dir)
     (let ((request (che-code-verify--execution-request step context)))
       (should (eq (che-execution-request-policy request) 'build))
       (should-not (eq (che-execution-request-backend request) 'local))
       (should-not (che-execution-request-network request))))))

(provide 'test-che-code-verify)
;;; test-che-code-verify.el ends here
