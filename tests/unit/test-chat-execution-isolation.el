;;; test-chat-execution-isolation.el --- Real execution isolation tests -*- lexical-binding: t -*-

(require 'ert)
(require 'test-helper)
(require 'chat-execution)
(require 'chat-execution-darwin)

(defun chat-execution-isolation-test--wait (record &optional seconds)
  "Wait at most SECONDS for RECORD to stop."
  (let ((deadline (+ (float-time) (or seconds 5))))
    (while (and (chat-execution-live-p record) (< (float-time) deadline))
      (accept-process-output (chat-execution-native-handle record) 0.02))
    (accept-process-output nil 0.02))
  record)

(defun chat-execution-isolation-test--request
    (root command policy &optional environment timeout)
  "Build a restricted request rooted at ROOT for COMMAND and POLICY."
  (chat-execution-request-create
   :backend 'darwin-sandbox :command command :directory root
   :environment environment :policy policy :read-roots (list root)
   :write-roots (and (memq policy '(build networked-build)) (list root))
   :network (and (memq policy '(network-inspect networked-build)) t)
   :environment-keys '("PATH" "VISIBLE")
   :require-process-tree-cleanup t :timeout (or timeout 3)
   :session-id "isolation-session" :task-id "isolation-task"
   :idempotency 'idempotent))

(defun chat-execution-isolation-test--network-receipt (request)
  "Issue one exact transient receipt for networked REQUEST."
  (let ((digest (secure-hash 'sha256 "isolation-test")))
    (chat-authorization-issue-receipt
     (list :session-id (chat-execution-request-session-id request)
           :task-id (chat-execution-request-task-id request)
           :repository-id digest
           :operation (alist-get 'operation
                                 (chat-execution-request-metadata request))
           :resource-set-digest digest
           :command-plan-digest digest
           :decision-evidence-id "permission-isolation-test")
     'guard)))

(defmacro chat-execution-isolation-test--with-runtime (&rest body)
  "Run BODY with isolated execution registries and Darwin backend."
  (declare (indent 0) (debug t))
  `(let ((chat-execution-directory
          (expand-file-name "executions/" chat-state-dir))
         (chat-execution--records (make-hash-table :test 'equal))
         (chat-execution--backends (make-hash-table :test 'eq))
         (chat-execution--network-authorizations
          (make-hash-table :test 'equal))
         (chat-authorization--receipts (make-hash-table :test 'equal)))
     (chat-execution-install-local-backend)
     (chat-execution-install-darwin-backend)
     ,@body))

(ert-deftest chat-execution-isolation-capabilities-come-from-a-real-probe ()
  "Restricted capability claims match the platform probe."
  (let ((facts (chat-execution-darwin-probe)))
    (if (eq system-type 'darwin)
        (progn
          (should (equal "available"
                         (chat-execution-capabilities-availability facts)))
          (should (eq 'scoped
                      (chat-execution-capabilities-filesystem facts)))
          (should (eq 'controlled
                      (chat-execution-capabilities-network facts)))
          (should (chat-execution-capabilities-process-tree-cleanup facts)))
      (should (equal "probe-failed"
                     (chat-execution-capabilities-availability facts))))))

(ert-deftest chat-execution-isolation-inspect-blocks-outside-read-and-all-write ()
  "Inspect can read its project but neither outside data nor project writes."
  (skip-unless (eq system-type 'darwin))
  (chat-test-with-temp-dir
   (chat-execution-isolation-test--with-runtime
     (let* ((project (expand-file-name "project/" temp-dir))
            (outside (expand-file-name "outside-secret" temp-dir))
            (inside (expand-file-name "inside" project)))
       (make-directory project)
       (write-region "inside" nil inside nil 'silent)
       (write-region "outside" nil outside nil 'silent)
       (let ((allowed
              (chat-execution-start
               (chat-execution-isolation-test--request
                project (list "/bin/cat" inside) 'inspect)))
             (read-escape
              (chat-execution-start
               (chat-execution-isolation-test--request
                project (list "/bin/cat" outside) 'inspect)))
             (write-attempt
              (chat-execution-start
               (chat-execution-isolation-test--request
                project
                (list "/bin/sh" "-c"
                      (format "printf denied >%s"
                              (shell-quote-argument
                               (expand-file-name "created" project))))
                'inspect))))
         (mapc #'chat-execution-isolation-test--wait
               (list allowed read-escape write-attempt))
         (should (eq 'completed (chat-execution-record-status allowed)))
         (should (eq 'failed (chat-execution-record-status read-escape)))
         (should (eq 'failed (chat-execution-record-status write-attempt)))
         (should-not (file-exists-p (expand-file-name "created" project))))))))

(ert-deftest chat-execution-isolation-build-allows-project-write-and-blocks-escapes ()
  "Build writes its project but not a parent path or symlink target."
  (skip-unless (eq system-type 'darwin))
  (chat-test-with-temp-dir
   (chat-execution-isolation-test--with-runtime
     (let* ((project (expand-file-name "project/" temp-dir))
            (outside (expand-file-name "outside/" temp-dir))
            (inside-file (expand-file-name "build.out" project))
            (parent-file (expand-file-name "parent.out" temp-dir))
            (escaped-file (expand-file-name "escaped.out" outside)))
       (make-directory project)
       (make-directory outside)
       (make-symbolic-link outside (expand-file-name "link" project))
       (let ((inside
              (chat-execution-start
               (chat-execution-isolation-test--request
                project (list "/usr/bin/touch" inside-file) 'build)))
             (parent
              (chat-execution-start
               (chat-execution-isolation-test--request
                project (list "/usr/bin/touch" parent-file) 'build)))
             (symlink
              (chat-execution-start
               (chat-execution-isolation-test--request
                project
                (list "/usr/bin/touch"
                      (expand-file-name "link/escaped.out" project))
                'build))))
         (mapc #'chat-execution-isolation-test--wait
               (list inside parent symlink))
         (should (eq 'completed (chat-execution-record-status inside)))
         (should (file-exists-p inside-file))
         (should (eq 'failed (chat-execution-record-status parent)))
         (should (eq 'failed (chat-execution-record-status symlink)))
         (should-not (file-exists-p parent-file))
         (should-not (file-exists-p escaped-file)))))))

(ert-deftest chat-execution-isolation-build-compiles-a-project-artifact ()
  "Build policy permits a real compiler to create a project-local artifact."
  (skip-unless (and (eq system-type 'darwin)
                    (file-executable-p "/usr/bin/clang")))
  (chat-test-with-temp-dir
   (chat-execution-isolation-test--with-runtime
     (let* ((project (expand-file-name "project/" temp-dir))
            (source (expand-file-name "main.c" project))
            (binary (expand-file-name "main" project))
            (output (generate-new-buffer " *isolation-clang-output*"))
            (errors (generate-new-buffer " *isolation-clang-errors*")))
       (make-directory project)
       (write-region "int main(void) { return 0; }\n" nil source nil 'silent)
       (unwind-protect
           (let ((compile
                  (chat-execution-start
                   (chat-execution-isolation-test--request
                    project (list "/usr/bin/clang" source "-o" binary)
                    'build nil 10)
                   :buffer output :stderr errors)))
             (chat-execution-isolation-test--wait compile 10)
             (ert-info ((concat (with-current-buffer output (buffer-string))
                                (with-current-buffer errors (buffer-string))))
               (should (eq 'completed (chat-execution-record-status compile))))
             (should (file-executable-p binary))
             (let ((run
                    (chat-execution-start
                     (chat-execution-isolation-test--request
                      project (list binary) 'inspect nil 10))))
               (chat-execution-isolation-test--wait run 12)
               (should (eq 'completed (chat-execution-record-status run))))
         (when (buffer-live-p output) (kill-buffer output))
         (when (buffer-live-p errors) (kill-buffer errors))))))))

(ert-deftest chat-execution-isolation-build-runs-system-java-runtime ()
  "A sandboxed build may read the registered system Java runtime."
  (skip-unless (and (eq system-type 'darwin)
                    (file-executable-p "/usr/bin/java")
                    (file-directory-p "/Library/Java/JavaVirtualMachines")))
  (chat-test-with-temp-dir
   (chat-execution-isolation-test--with-runtime
     (let* ((project (expand-file-name "project/" temp-dir))
            (output (generate-new-buffer " *isolation-java-output*"))
            (errors (generate-new-buffer " *isolation-java-errors*")))
       (make-directory project)
       (unwind-protect
           (let ((run
                  (chat-execution-start
                   (chat-execution-isolation-test--request
                    project (list "/usr/bin/java" "--version")
                    'build nil 10)
                   :buffer output :stderr errors)))
             (chat-execution-isolation-test--wait run 10)
             (ert-info ((concat (with-current-buffer output (buffer-string))
                                (with-current-buffer errors (buffer-string))))
               (should (eq 'completed (chat-execution-record-status run)))))
         (when (buffer-live-p output) (kill-buffer output))
         (when (buffer-live-p errors) (kill-buffer errors)))))))

(ert-deftest chat-execution-isolation-build-runs-official-clojure-cli-offline ()
  "A sandboxed Clojure fixture must not consult a user Maven cache."
  (skip-unless (and (eq system-type 'darwin)
                    (executable-find "clojure")))
  (chat-test-with-temp-dir
   (chat-execution-isolation-test--with-runtime
     (let* ((clojure (executable-find "clojure"))
            (project (expand-file-name "project/" temp-dir))
            (fixture (expand-file-name "tests/fixtures/coding-eval/clojure/"
                                       chat-test-root-dir))
            (environment
             (list
              (concat "PATH=" (file-name-directory clojure)
                      ":/usr/bin:/bin")))
            (output (generate-new-buffer " *isolation-clojure-output*"))
            (errors (generate-new-buffer " *isolation-clojure-errors*")))
       (copy-directory fixture project nil t t)
       (unwind-protect
           (let ((run
                  (chat-execution-start
                   (chat-execution-isolation-test--request
                    project (list "/bin/sh" "test-one" "normalize")
                    'build environment 20)
                   :buffer output :stderr errors)))
             (chat-execution-isolation-test--wait run 20)
             (ert-info ((concat (with-current-buffer output (buffer-string))
                                (with-current-buffer errors (buffer-string))))
               (should (eq 'completed (chat-execution-record-status run)))))
         (when (buffer-live-p output) (kill-buffer output))
         (when (buffer-live-p errors) (kill-buffer errors)))))))

(ert-deftest chat-execution-isolation-build-runs-emacs-with-managed-home ()
  "A sandboxed Emacs must not consult the developer's AppKit state."
  (skip-unless (and (eq system-type 'darwin)
                    (executable-find "emacs")))
  (chat-test-with-temp-dir
   (chat-execution-isolation-test--with-runtime
     (let* ((project (expand-file-name "project/" temp-dir))
            (output (generate-new-buffer " *isolation-emacs-output*"))
            (errors (generate-new-buffer " *isolation-emacs-errors*")))
       (make-directory project)
       (unwind-protect
           (let ((run
                  (chat-execution-start
                   (chat-execution-isolation-test--request
                    project
                    (list (executable-find "emacs") "-Q" "--batch"
                          "--eval" "(princ \"sandboxed-emacs-ok\")")
                    'build nil 10)
                   :buffer output :stderr errors)))
             (chat-execution-isolation-test--wait run 10)
             (ert-info ((concat (with-current-buffer output (buffer-string))
                                (with-current-buffer errors (buffer-string))))
               (should (eq 'completed (chat-execution-record-status run))))
             (should (string-match-p
                      "sandboxed-emacs-ok"
                      (with-current-buffer output (buffer-string)))))
         (when (buffer-live-p output) (kill-buffer output))
         (when (buffer-live-p errors) (kill-buffer errors)))))))

(ert-deftest chat-execution-isolation-build-runs-rust-tests-with-system-ssl ()
  "A sandboxed Rust build may use rustup and the system SSL configuration."
  (skip-unless (and (eq system-type 'darwin)
                    (executable-find "rustup")))
  (chat-test-with-temp-dir
   (chat-execution-isolation-test--with-runtime
     (let* ((rustup (executable-find "rustup"))
            (cargo-home
             (file-name-directory
              (directory-file-name (file-name-directory rustup))))
            (developer-home
             (file-name-directory (directory-file-name cargo-home)))
            (project (expand-file-name "project/" temp-dir))
            (fixture (expand-file-name "tests/fixtures/coding-eval/rust/"
                                       chat-test-root-dir))
            (environment
             (list (concat "HOME=" developer-home)
                   (concat "PATH=" cargo-home "bin:/usr/bin:/bin")))
            (request
             (chat-execution-isolation-test--request
              project
              (list "/bin/sh" "-c"
                    "cargo test normalize_collapses_space --quiet")
              'build environment 45))
            (output (generate-new-buffer " *isolation-rust-output*"))
            (errors (generate-new-buffer " *isolation-rust-errors*")))
       (make-directory project)
       (copy-directory fixture project nil t t)
       (unwind-protect
           (let ((run (chat-execution-start
                       request :buffer output :stderr errors)))
             (chat-execution-isolation-test--wait run 45)
             (ert-info ((concat (with-current-buffer output (buffer-string))
                                (with-current-buffer errors (buffer-string))))
               (should (eq 'completed (chat-execution-record-status run)))))
         (when (buffer-live-p output) (kill-buffer output))
         (when (buffer-live-p errors) (kill-buffer errors)))))))

(ert-deftest chat-execution-isolation-rustup-read-root-is-command-scoped ()
  "Only Rust commands gain read access to the developer's rustup home."
  (skip-unless (and (eq system-type 'darwin)
                    (executable-find "rustup")))
  (chat-test-with-temp-dir
   (let* ((rustup (executable-find "rustup"))
          (cargo-home
           (file-name-directory
            (directory-file-name (file-name-directory rustup))))
          (developer-home
           (file-name-directory (directory-file-name cargo-home)))
          (rustup-home (expand-file-name ".rustup" developer-home))
          (project (expand-file-name "project/" temp-dir))
          (environment
           (list (concat "HOME=" developer-home)
                 (concat "PATH=" cargo-home "bin:/usr/bin:/bin"))))
     (make-directory project)
     (let* ((rust
             (chat-execution-isolation-test--request
              project (list "/bin/sh" "-c" "cargo test --quiet")
              'build environment))
            (ordinary
             (chat-execution-isolation-test--request
              project (list "/bin/sh" "-c" "printf cargo")
              'build environment))
            (rust-profile (chat-execution-darwin--profile rust temp-dir))
            (ordinary-profile
             (chat-execution-darwin--profile ordinary temp-dir)))
       (should (string-match-p (regexp-quote (file-truename rustup-home))
                               rust-profile))
       (should-not
        (string-match-p (regexp-quote (file-truename rustup-home))
                        ordinary-profile))))))

(ert-deftest chat-execution-isolation-rustup-home-uses-effective-environment ()
  "Rust execution resolves its managed home from the environment it inherits."
  (chat-test-with-temp-dir
   (let* ((process-environment nil)
          (developer-home (expand-file-name "developer/" temp-dir))
          (rustup-home (expand-file-name ".rustup/" developer-home))
          (project (expand-file-name "project/" temp-dir))
          (request
           (chat-execution-isolation-test--request
            project '("cargo" "test" "--quiet") 'build nil)))
     (make-directory rustup-home t)
     (make-directory project t)
     (setq process-environment
           (list (concat "HOME=" developer-home)
                 (concat "RUSTUP_HOME=" rustup-home)
                 "PATH=/usr/bin:/bin"))
     (should (equal (file-truename rustup-home)
                    (chat-execution-darwin--rustup-home request)))
     (should
      (string-match-p
       (regexp-quote (file-truename rustup-home))
       (chat-execution-darwin--profile request temp-dir))))))

(ert-deftest chat-execution-isolation-rustup-home-allows-no-home ()
  "A Rust request without HOME metadata has no implicit current-directory home."
  (chat-test-with-temp-dir
   (let* ((process-environment '("PATH=/usr/bin:/bin"))
          (project (expand-file-name "project/" temp-dir))
          (request
           (chat-execution-isolation-test--request
            project '("cargo" "test" "--quiet") 'build nil)))
     (make-directory project t)
     (should-not (chat-execution-darwin--rustup-home request))
     (should (stringp (chat-execution-darwin--profile request temp-dir))))))

(ert-deftest chat-execution-isolation-preserves-multicall-entrypoint-name ()
  "Executable resolution must not replace a behavior-selecting symlink name."
  (chat-test-with-temp-dir
   (let* ((target (expand-file-name "multicall" temp-dir))
          (entrypoint (expand-file-name "cargo" temp-dir))
          (project (expand-file-name "project/" temp-dir)))
     (write-region "#!/bin/sh\nexit 0\n" nil target nil 'silent)
     (set-file-modes target #o755)
     (make-symbolic-link target entrypoint)
     (make-directory project t)
     (let* ((request
             (chat-execution-isolation-test--request
              project (list entrypoint "test") 'build nil))
            (program (chat-execution-darwin--program request)))
       (should (equal entrypoint (car program)))
       (should-not (equal (file-truename target) (car program)))))))

(ert-deftest chat-execution-isolation-filters-environment-and-denies-network ()
  "Restricted execution sees declared variables only and has no network."
  (skip-unless (eq system-type 'darwin))
  (chat-test-with-temp-dir
   (chat-execution-isolation-test--with-runtime
     (let* ((project (expand-file-name "project/" temp-dir))
            (environment
             '("PATH=/usr/bin:/bin" "VISIBLE=yes" "SECRET_TOKEN=hidden"))
            (env-record nil)
            (network-record nil))
       (make-directory project)
       (setq env-record
             (chat-execution-start
              (chat-execution-isolation-test--request
               project
               '("/bin/sh" "-c"
                 "test \"$VISIBLE\" = yes && test -z \"$SECRET_TOKEN\"")
               'inspect environment)))
       (setq network-record
             (chat-execution-start
              (chat-execution-isolation-test--request
               project
               '("/usr/bin/python3" "-c"
                 "import socket; s=socket.socket(); s.bind(('127.0.0.1',0))")
               'inspect environment)))
       (mapc #'chat-execution-isolation-test--wait
             (list env-record network-record))
       (should (eq 'completed (chat-execution-record-status env-record)))
       (should (eq 'failed (chat-execution-record-status network-record)))))))

(ert-deftest chat-execution-isolation-timeout-kills-the-whole-process-group ()
  "Backend timeout kills a spawned child and removes its managed temp root."
  (skip-unless (eq system-type 'darwin))
  (chat-test-with-temp-dir
   (chat-execution-isolation-test--with-runtime
     (let* ((project (expand-file-name "project/" temp-dir))
            (pid-file (expand-file-name "child.pid" project))
            (script "sleep 30 & echo $! > child.pid; wait")
            record child-pid)
       (make-directory project)
       (setq record
             (chat-execution-start
              (chat-execution-isolation-test--request
               project (list "/bin/sh" "-c" script) 'build nil 0.4)))
       (chat-execution-isolation-test--wait record 3)
       (should (eq 'timed-out (chat-execution-record-status record)))
       (should (file-exists-p pid-file))
       (setq child-pid (string-to-number
                        (string-trim
                         (with-temp-buffer
                           (insert-file-contents pid-file)
                           (buffer-string)))))
       (let ((deadline (+ (float-time) 0.5)))
         (while (and (< (float-time) deadline)
                     (process-attributes child-pid))
           (accept-process-output nil 0.02)))
       (should-not (process-attributes child-pid))
       (let ((sandbox-root (expand-file-name "sandbox/" chat-execution-directory)))
         (should (or (not (file-directory-p sandbox-root))
                     (null (directory-files sandbox-root nil "^[^.].*")))))))))

(ert-deftest chat-execution-isolation-cancel-kills-the-whole-process-group ()
  "Explicit cancellation kills descendants and removes managed temp state."
  (skip-unless (eq system-type 'darwin))
  (chat-test-with-temp-dir
   (chat-execution-isolation-test--with-runtime
     (let* ((project (expand-file-name "project/" temp-dir))
            (pid-file (expand-file-name "child.pid" project))
            (script "sleep 30 & echo $! > child.pid; wait")
            record child-pid)
       (make-directory project)
       (setq record
             (chat-execution-start
              (chat-execution-isolation-test--request
               project (list "/bin/sh" "-c" script) 'build nil 10)))
       (let ((deadline (+ (float-time) 1)))
         (while (and (< (float-time) deadline) (not (file-exists-p pid-file)))
           (accept-process-output (chat-execution-native-handle record) 0.02)))
       (should (file-exists-p pid-file))
       (setq child-pid
             (string-to-number
              (string-trim
               (with-temp-buffer
                 (insert-file-contents pid-file)
                 (buffer-string)))))
       (chat-execution-cancel record "test cancellation")
       (should (eq 'canceled (chat-execution-record-status record)))
       (let ((deadline (+ (float-time) 0.5)))
         (while (and (< (float-time) deadline)
                     (process-attributes child-pid))
           (accept-process-output nil 0.02)))
       (should-not (process-attributes child-pid))
       (let ((sandbox-root (expand-file-name "sandbox/" chat-execution-directory)))
         (should (or (not (file-directory-p sandbox-root))
                     (null (directory-files sandbox-root nil "^[^.].*")))))))))

(ert-deftest chat-execution-isolation-restricted-policy-never-falls-back-local ()
  "A missing or mismatched restricted backend blocks instead of running local."
  (chat-test-with-temp-dir
   (let ((chat-execution--records (make-hash-table :test 'equal))
         (chat-execution--backends (make-hash-table :test 'eq)))
     (chat-execution-install-local-backend)
     (should-error (chat-execution-backend-for-policy 'build)
                   :type 'chat-execution-capability-unavailable)
     (make-directory (expand-file-name "project/" temp-dir))
     (should-error
      (chat-execution-start
       (chat-execution-request-create
        :backend 'local :command '("/bin/echo" "must not run")
        :directory (expand-file-name "project/" temp-dir)
        :policy 'build :read-roots (list (expand-file-name "project/" temp-dir))
        :write-roots (list (expand-file-name "project/" temp-dir))
        :network nil :timeout 1))
      :type 'chat-execution-capability-unavailable)
     (should (= 0 (hash-table-count chat-execution--records))))))

(ert-deftest chat-execution-isolation-start-preparation-failure-cleans-temp-root ()
  "A backend preparation error cannot strand its temporary directory."
  (skip-unless (eq system-type 'darwin))
  (chat-test-with-temp-dir
   (chat-execution-isolation-test--with-runtime
     (let ((project (expand-file-name "project/" temp-dir)))
       (make-directory project)
       (cl-letf (((symbol-function 'chat-execution-darwin--environment)
                  (lambda (&rest _arguments) (error "injected failure"))))
         (should-error
          (chat-execution-start
           (chat-execution-isolation-test--request
            project '("/bin/echo" "unreachable") 'inspect))))
       (let ((sandbox-root (expand-file-name "sandbox/" chat-execution-directory)))
         (should (or (not (file-directory-p sandbox-root))
                     (null (directory-files sandbox-root nil "^[^.].*")))))))))

(ert-deftest chat-execution-isolation-migrates-v1-records-to-explicit-local ()
  "Version-one records retain behavior by migrating to explicit local policy."
  (let* ((request
          (chat-execution--request-from-json
           '((schemaVersion . 1)
             (id . "legacy-execution")
             (backend . "local")
             (command . ["/bin/echo" "legacy"])
             (directory . "/tmp")
             (idempotency . "read-only")))))
    (should (= chat-execution-schema-version
               (chat-execution-request-schema-version request)))
    (should (eq 'local (chat-execution-request-policy request)))
    (should (eq 'local (chat-execution-request-backend request)))
    (should-not (chat-execution-request-network request))
    (should-not (chat-execution-request-read-roots request))
    (should-not (chat-execution-request-write-roots request))))

(ert-deftest chat-execution-isolation-networked-build-needs-one-use-approval ()
  "A transient outer approval receipt enables one networked build attempt."
  (skip-unless (eq system-type 'darwin))
  (chat-test-with-temp-dir
   (chat-execution-isolation-test--with-runtime
     (let* ((project (expand-file-name "project/" temp-dir))
            (request
             (chat-execution-isolation-test--request
              project
              '("/usr/bin/python3" "-c"
                "import socket; s=socket.socket(); s.bind(('127.0.0.1',0)); s.close()")
              'networked-build))
            record)
       (make-directory project)
       (setf (chat-execution-request-metadata request)
             '((operation . "execution.networked-build")))
       (should-error (chat-execution-start request)
                     :type 'chat-execution-network-authorization-required)
       (chat-execution-claim-network-authorization
        request (chat-execution-isolation-test--network-receipt request))
       (setq record (chat-execution-start request))
       (chat-execution-isolation-test--wait record)
       (should (eq 'completed (chat-execution-record-status record)))
       (should-error (chat-execution-retry record)
                     :type 'chat-execution-network-authorization-required)))))

(ert-deftest chat-execution-isolation-network-inspect-is-read-only-and-one-use ()
  "Outbound inspection has network access but cannot acquire write roots."
  (skip-unless (eq system-type 'darwin))
  (chat-test-with-temp-dir
   (chat-execution-isolation-test--with-runtime
     (let* ((project (expand-file-name "project/" temp-dir))
            (request
             (chat-execution-isolation-test--request
              project
              '("/usr/bin/python3" "-c"
                "import socket; s=socket.socket(); s.bind(('127.0.0.1',0)); s.close()")
              'network-inspect))
            record)
       (make-directory project)
       (setf (chat-execution-request-metadata request)
             '((operation . "vcs.remote.refs")))
       (let ((invalid (copy-chat-execution-request request)))
         (setf (chat-execution-request-write-roots invalid) (list project))
         (should-error (chat-execution-prepare-request invalid)
                       :type 'chat-execution-invalid-request))
       (chat-execution-claim-network-authorization
        request (chat-execution-isolation-test--network-receipt request))
       (setq record (chat-execution-start request))
       (chat-execution-isolation-test--wait record)
       (should (eq 'completed (chat-execution-record-status record)))
       (should-error (chat-execution-retry record)
                     :type 'chat-execution-network-authorization-required)))))

(ert-deftest chat-execution-network-claim-refuses-identity-drift-and-spends-receipt ()
  "A mismatched operation cannot reuse the attempted approval receipt."
  (let* ((chat-execution--network-authorizations
          (make-hash-table :test 'equal))
         (chat-authorization--receipts (make-hash-table :test 'equal))
         (request
          (chat-execution-request-create
           :id "claim-drift" :policy 'network-inspect :network t
           :session-id "isolation-session" :task-id "isolation-task"
           :metadata '((operation . "vcs.remote.refs"))))
         (receipt (chat-execution-isolation-test--network-receipt request)))
    (setf (chat-execution-request-metadata request)
          '((operation . "vcs.remote.fetch")))
    (should-error
     (chat-execution-claim-network-authorization request receipt)
     :type 'chat-execution-invalid-request)
    (setf (chat-execution-request-metadata request)
          '((operation . "vcs.remote.refs")))
    (should-error
     (chat-execution-claim-network-authorization request receipt)
     :type 'chat-authorization-invalid)))

(ert-deftest chat-execution-network-token-tamper-fails-closed-and-is-spent ()
  "A failed token check invalidates the token instead of leaving authority."
  (let* ((chat-execution--network-authorizations
          (make-hash-table :test 'equal))
         (chat-authorization--receipts (make-hash-table :test 'equal))
         (request
          (chat-execution-request-create
           :id "token-tamper" :policy 'network-inspect :network t
           :session-id "isolation-session" :task-id "isolation-task"
           :metadata '((operation . "vcs.remote.refs")))))
    (chat-execution-claim-network-authorization
     request (chat-execution-isolation-test--network-receipt request))
    (let ((metadata (chat-execution-request-metadata request)))
      (setcdr (assq 'permissionEvidenceId metadata) "tampered"))
    (should-error (chat-execution--consume-network-authorization request)
                  :type 'chat-execution-network-authorization-required)
    (should-not (chat-execution-request-network-authorization-id request))
    (should (zerop (hash-table-count chat-execution--network-authorizations)))
    (should-error (chat-execution--consume-network-authorization request)
                  :type 'chat-execution-network-authorization-required)))

(ert-deftest chat-execution-preparation-failure-revokes-network-token ()
  "A request that cannot start leaves no reusable network capability."
  (let* ((chat-execution--network-authorizations
          (make-hash-table :test 'equal))
         (chat-authorization--receipts (make-hash-table :test 'equal))
         (request
          (chat-execution-request-create
           :id "prepare-failure" :backend 'missing-backend
           :command '("/bin/true") :directory temporary-file-directory
           :policy 'network-inspect :network t
           :session-id "isolation-session" :task-id "isolation-task"
           :metadata '((operation . "vcs.remote.refs")))))
    (chat-execution-claim-network-authorization
     request (chat-execution-isolation-test--network-receipt request))
    (should (= 1 (hash-table-count chat-execution--network-authorizations)))
    (should-error (chat-execution-start request)
                  :type 'chat-execution-unknown-backend)
    (should-not (chat-execution-request-network-authorization-id request))
    (should (zerop (hash-table-count chat-execution--network-authorizations)))))

(provide 'test-chat-execution-isolation)
;;; test-chat-execution-isolation.el ends here
