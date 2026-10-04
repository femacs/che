;;; test-che-execution-isolation.el --- Real execution isolation tests -*- lexical-binding: t -*-

(require 'ert)
(require 'test-helper)
(require 'che-execution)
(require 'che-execution-darwin)

(defun che-execution-isolation-test--wait (record &optional seconds)
  "Wait at most SECONDS for RECORD to stop."
  (let ((deadline (+ (float-time) (or seconds 5))))
    (while (and (or (che-execution-live-p record)
                    (che-execution-record-pending-finish record))
                (< (float-time) deadline))
      (accept-process-output nil 0.02))
    (accept-process-output nil 0.02))
  record)

(defun che-execution-isolation-test--request
    (root command policy &optional environment timeout)
  "Build a restricted request rooted at ROOT for COMMAND and POLICY."
  (che-execution-request-create
   :backend 'darwin-sandbox :command command :directory root
   :environment environment :policy policy :read-roots (list root)
   :write-roots (and (memq policy '(build networked-build)) (list root))
   :network (and (memq policy '(network-inspect networked-build)) t)
   :environment-keys '("PATH" "VISIBLE")
   :require-process-tree-cleanup t :timeout (or timeout 3)
   :session-id "isolation-session" :task-id "isolation-task"
   :idempotency 'idempotent))

(defun che-execution-isolation-test--network-receipt (request)
  "Issue one exact transient receipt for networked REQUEST."
  (let ((digest (secure-hash 'sha256 "isolation-test")))
    (che-authorization-issue-receipt
     (list :session-id (che-execution-request-session-id request)
           :task-id (che-execution-request-task-id request)
           :repository-id digest
           :operation (alist-get 'operation
                                 (che-execution-request-metadata request))
           :resource-set-digest digest
           :command-plan-digest digest
           :decision-evidence-id "permission-isolation-test")
     'guard)))

(defmacro che-execution-isolation-test--with-runtime (&rest body)
  "Run BODY with isolated execution registries and Darwin backend."
  (declare (indent 0) (debug t))
  `(let ((che-execution-directory
          (expand-file-name "executions/" che-state-dir))
         (che-execution--records (make-hash-table :test 'equal))
         (che-execution--backends (make-hash-table :test 'eq))
         (che-execution--network-authorizations
          (make-hash-table :test 'equal))
         (che-authorization--receipts (make-hash-table :test 'equal)))
     (che-execution-install-local-backend)
     (che-execution-install-darwin-backend)
     ,@body))

(ert-deftest che-execution-isolation-capabilities-come-from-a-real-probe ()
  "Restricted capability claims match the platform probe."
  (let ((facts (che-execution-darwin-probe)))
    (if (eq system-type 'darwin)
        (progn
          (should (equal "available"
                         (che-execution-capabilities-availability facts)))
          (should (eq 'scoped
                      (che-execution-capabilities-filesystem facts)))
          (should (eq 'controlled
                      (che-execution-capabilities-network facts)))
          (should (che-execution-capabilities-process-tree-cleanup facts)))
      (should (equal "probe-failed"
                     (che-execution-capabilities-availability facts))))))

(ert-deftest che-execution-isolation-inspect-blocks-outside-read-and-all-write ()
  "Inspect can read its project but neither outside data nor project writes."
  (skip-unless (eq system-type 'darwin))
  (che-test-with-temp-dir
   (che-execution-isolation-test--with-runtime
     (let* ((project (expand-file-name "project/" temp-dir))
            (outside (expand-file-name "outside-secret" temp-dir))
            (inside (expand-file-name "inside" project)))
       (make-directory project)
       (write-region "inside" nil inside nil 'silent)
       (write-region "outside" nil outside nil 'silent)
       (let ((allowed
              (che-execution-start
               (che-execution-isolation-test--request
                project (list "/bin/cat" inside) 'inspect)))
             (read-escape
              (che-execution-start
               (che-execution-isolation-test--request
                project (list "/bin/cat" outside) 'inspect)))
             (write-attempt
              (che-execution-start
               (che-execution-isolation-test--request
                project
                (list "/bin/sh" "-c"
                      (format "printf denied >%s"
                              (shell-quote-argument
                               (expand-file-name "created" project))))
                'inspect))))
         (mapc #'che-execution-isolation-test--wait
               (list allowed read-escape write-attempt))
         (should (eq 'completed (che-execution-record-status allowed)))
         (should (eq 'failed (che-execution-record-status read-escape)))
         (should (eq 'failed (che-execution-record-status write-attempt)))
         (should-not (file-exists-p (expand-file-name "created" project))))))))

(ert-deftest che-execution-isolation-build-allows-project-write-and-blocks-escapes ()
  "Build writes its project but not a parent path or symlink target."
  (skip-unless (eq system-type 'darwin))
  (che-test-with-temp-dir
   (che-execution-isolation-test--with-runtime
     (let* ((project (expand-file-name "project/" temp-dir))
            (outside (expand-file-name "outside/" temp-dir))
            (inside-file (expand-file-name "build.out" project))
            (parent-file (expand-file-name "parent.out" temp-dir))
            (escaped-file (expand-file-name "escaped.out" outside)))
       (make-directory project)
       (make-directory outside)
       (make-symbolic-link outside (expand-file-name "link" project))
       (let ((inside
              (che-execution-start
               (che-execution-isolation-test--request
                project (list "/usr/bin/touch" inside-file) 'build)))
             (parent
              (che-execution-start
               (che-execution-isolation-test--request
                project (list "/usr/bin/touch" parent-file) 'build)))
             (symlink
              (che-execution-start
               (che-execution-isolation-test--request
                project
                (list "/usr/bin/touch"
                      (expand-file-name "link/escaped.out" project))
                'build))))
         (mapc #'che-execution-isolation-test--wait
               (list inside parent symlink))
         (should (eq 'completed (che-execution-record-status inside)))
         (should (file-exists-p inside-file))
         (should (eq 'failed (che-execution-record-status parent)))
         (should (eq 'failed (che-execution-record-status symlink)))
         (should-not (file-exists-p parent-file))
         (should-not (file-exists-p escaped-file)))))))

(ert-deftest che-execution-isolation-build-compiles-a-project-artifact ()
  "Build policy permits a real compiler to create a project-local artifact."
  (skip-unless (and (eq system-type 'darwin)
                    (file-executable-p "/usr/bin/clang")))
  (che-test-with-temp-dir
   (che-execution-isolation-test--with-runtime
     (let* ((project (expand-file-name "project/" temp-dir))
            (source (expand-file-name "main.c" project))
            (binary (expand-file-name "main" project))
            (output (generate-new-buffer " *isolation-clang-output*"))
            (errors (generate-new-buffer " *isolation-clang-errors*")))
       (make-directory project)
       (write-region "int main(void) { return 0; }\n" nil source nil 'silent)
       (unwind-protect
           (let ((compile
                  (che-execution-start
                   (che-execution-isolation-test--request
                    project (list "/usr/bin/clang" source "-o" binary)
                    'build nil 10)
                   :buffer output :stderr errors)))
             (che-execution-isolation-test--wait compile 10)
             (ert-info ((concat (with-current-buffer output (buffer-string))
                                (with-current-buffer errors (buffer-string))))
               (should (eq 'completed (che-execution-record-status compile))))
             (should (file-executable-p binary))
             (let ((run
                    (che-execution-start
                     (che-execution-isolation-test--request
                      project (list binary) 'inspect nil 10))))
               (che-execution-isolation-test--wait run 12)
               (should (eq 'completed (che-execution-record-status run))))
         (when (buffer-live-p output) (kill-buffer output))
         (when (buffer-live-p errors) (kill-buffer errors))))))))

(ert-deftest che-execution-isolation-build-runs-system-java-runtime ()
  "A sandboxed build may read the registered system Java runtime."
  (skip-unless (and (eq system-type 'darwin)
                    (file-executable-p "/usr/bin/java")
                    (file-directory-p "/Library/Java/JavaVirtualMachines")))
  (che-test-with-temp-dir
   (che-execution-isolation-test--with-runtime
     (let* ((project (expand-file-name "project/" temp-dir))
            (output (generate-new-buffer " *isolation-java-output*"))
            (errors (generate-new-buffer " *isolation-java-errors*")))
       (make-directory project)
       (unwind-protect
           (let ((run
                  (che-execution-start
                   (che-execution-isolation-test--request
                    project (list "/usr/bin/java" "--version")
                    'build nil 10)
                   :buffer output :stderr errors)))
             (che-execution-isolation-test--wait run 10)
             (ert-info ((concat (with-current-buffer output (buffer-string))
                                (with-current-buffer errors (buffer-string))))
               (should (eq 'completed (che-execution-record-status run)))))
         (when (buffer-live-p output) (kill-buffer output))
         (when (buffer-live-p errors) (kill-buffer errors)))))))

(ert-deftest che-execution-isolation-build-runs-official-clojure-cli-offline ()
  "A sandboxed Clojure fixture must not consult a user Maven cache."
  (skip-unless (and (eq system-type 'darwin)
                    (executable-find "clojure")))
  (che-test-with-temp-dir
   (che-execution-isolation-test--with-runtime
     (let* ((clojure (executable-find "clojure"))
            (project (expand-file-name "project/" temp-dir))
            (fixture (expand-file-name "tests/fixtures/coding-eval/clojure/"
                                       che-test-root-dir))
            (environment
             (list
              (concat "PATH=" (file-name-directory clojure)
                      ":/usr/bin:/bin")))
            (output (generate-new-buffer " *isolation-clojure-output*"))
            (errors (generate-new-buffer " *isolation-clojure-errors*")))
       (copy-directory fixture project nil t t)
       (unwind-protect
           (let ((run
                  (che-execution-start
                   (che-execution-isolation-test--request
                    project (list "/bin/sh" "test-one" "normalize")
                    'build environment 20)
                   :buffer output :stderr errors)))
             (che-execution-isolation-test--wait run 20)
             (ert-info ((concat (with-current-buffer output (buffer-string))
                                (with-current-buffer errors (buffer-string))))
               (should (eq 'completed (che-execution-record-status run)))))
         (when (buffer-live-p output) (kill-buffer output))
         (when (buffer-live-p errors) (kill-buffer errors)))))))

(ert-deftest che-execution-isolation-app-runtime-root-is-exact-and-read-only ()
  "An installed entrypoint grants its bundle, never arbitrary app arguments."
  (che-test-with-temp-dir
   (let ((root "/Applications/Fixture.app")
         (entry "/Applications/Fixture.app/Contents/MacOS/bin/tool")
         (request (che-execution-isolation-test--request
                   temp-dir '("/bin/true" "/Applications/Other.app") 'build)))
     (cl-letf (((symbol-function 'file-truename)
                (lambda (path)
                  (if (equal path "/opt/tools/tool") entry path)))
               ((symbol-function 'file-directory-p) (lambda (_path) t)))
       (should (equal root
                      (che-execution-darwin--application-bundle "/opt/tools/tool")))
       (should-not (che-execution-darwin--application-bundle
                    "/path/to/Fixture.app/Contents/MacOS/tool"))
       (should-not (che-execution-darwin--application-bundle "/bin/true"))
       (let* ((profile (che-execution-darwin--profile request temp-dir entry))
              (write-start (string-match "(allow file-write" profile)))
         (should (string-match-p (regexp-quote root) profile))
         (should-not (string-match-p
                      (regexp-quote root) (substring profile write-start)))
         (should-not (string-match-p "Other.app" profile))
         (should-not (string-match-p "(subpath \"/Applications/\")" profile)))))))

(ert-deftest che-execution-isolation-uv-runtime-is-exact-and-read-only ()
  "A virtualenv entrypoint grants only its managed interpreter installation."
  (che-test-with-temp-dir
   (let* ((managed (expand-file-name "managed/" temp-dir))
          (root (expand-file-name "cpython-3.14-test/" managed))
          (entry (expand-file-name "bin/python3.14" root))
          (wrapper (expand-file-name "project/bin/python" temp-dir)))
     (make-directory (file-name-directory entry) t)
     (make-directory (expand-file-name "lib/" root))
     (make-directory (file-name-directory wrapper) t)
     (write-region "#!/bin/sh\nexit 0\n" nil entry nil 'silent)
     (set-file-modes entry #o755)
     (make-symbolic-link entry wrapper)
     (cl-letf (((symbol-function 'che-execution-darwin--uv-python-store)
                (lambda () (file-name-as-directory (file-truename managed)))))
       (should (equal (directory-file-name (file-truename root))
                      (che-execution-darwin--uv-python-runtime wrapper)))
       (let* ((request (che-execution-isolation-test--request
                        (file-name-directory wrapper)
                        (list wrapper "/arbitrary/argument") 'build))
              (profile (che-execution-darwin--profile request temp-dir wrapper))
              (writes (substring profile (string-match "(allow file-write" profile))))
         (should (string-match-p (regexp-quote (file-truename root)) profile))
         (should-not (string-match-p (regexp-quote (file-truename root)) writes))
         (should-not (string-match-p (regexp-quote managed) writes))
         (should-not (string-match-p "/arbitrary/argument" profile))
         (should-not (string-match-p
                      (regexp-quote
                       (format "(subpath %S)" (file-truename managed)))
                      profile)))
       (delete-directory (expand-file-name "lib/" root))
       (should-not (che-execution-darwin--uv-python-runtime wrapper))))))

(ert-deftest che-execution-isolation-uv-runtime-refuses-unrecognized-layout ()
  "Neither an executable argument nor a managed-store escape grants access."
  (che-test-with-temp-dir
   (let* ((managed (expand-file-name "managed/" temp-dir))
          (outside (expand-file-name "outside/python3" temp-dir))
          (link (expand-file-name "cpython-test/bin/python3" managed)))
     (make-directory (file-name-directory outside) t)
     (make-directory (file-name-directory link) t)
     (write-region "#!/bin/sh\nexit 0\n" nil outside nil 'silent)
     (set-file-modes outside #o755)
     (make-symbolic-link outside link)
     (cl-letf (((symbol-function 'che-execution-darwin--uv-python-store)
                (lambda () (file-name-as-directory (file-truename managed)))))
       (should-not (che-execution-darwin--uv-python-runtime link))
       (should-not (che-execution-darwin--uv-python-runtime outside))
       (should-not (che-execution-darwin--uv-python-runtime "/bin/true"))))))

(ert-deftest che-execution-isolation-build-runs-managed-python ()
  "Real loader and standard-library reads work without exposing user HOME."
  (skip-unless (eq system-type 'darwin))
  (let* ((store (expand-file-name "~/.local/share/uv/python/"))
         (installations (and (file-directory-p store)
                             (directory-files store t "\\`cpython-")))
         (entry (seq-find #'file-executable-p
                          (mapcar (lambda (dir) (expand-file-name "bin/python3" dir))
                                  installations))))
    (skip-unless entry)
    (che-test-with-temp-dir
     (che-execution-isolation-test--with-runtime
       (let* ((project (expand-file-name "project/" temp-dir))
              (wrapper (expand-file-name "bin/python" project))
              (output (generate-new-buffer " *managed-python-output*"))
              (errors (generate-new-buffer " *managed-python-errors*")))
         (make-directory (file-name-directory wrapper) t)
         (make-symbolic-link entry wrapper)
         (unwind-protect
             (let ((run (che-execution-start
                         (che-execution-isolation-test--request
                          project (list wrapper "-B" "-c"
                                        "import json, os; print(json.dumps({'ok': True, 'home': os.environ['HOME']}))")
                          'build)
                         :buffer output :stderr errors)))
               (che-execution-isolation-test--wait run)
               (ert-info ((with-current-buffer errors (buffer-string)))
                 (should (eq 'completed (che-execution-record-status run))))
               (let ((text (with-current-buffer output (buffer-string))))
                 (should (string-match-p "\"ok\": true" text))
                 (should-not (string-match-p
                              (regexp-quote (expand-file-name "~/")) text))))
           (when (buffer-live-p output) (kill-buffer output))
           (when (buffer-live-p errors) (kill-buffer errors))))))))

(ert-deftest che-execution-isolation-build-runs-emacs-with-managed-home ()
  "A sandboxed Emacs must not consult the developer's AppKit state."
  (skip-unless (and (eq system-type 'darwin)
                    (executable-find "emacs")))
  (che-test-with-temp-dir
   (che-execution-isolation-test--with-runtime
     (let* ((project (expand-file-name "project/" temp-dir))
            (output (generate-new-buffer " *isolation-emacs-output*"))
            (errors (generate-new-buffer " *isolation-emacs-errors*")))
       (make-directory project)
       (unwind-protect
           (let ((run
                  (che-execution-start
                   (che-execution-isolation-test--request
                    project
                    (list (executable-find "emacs") "-Q" "--batch"
                          "--eval"
                          "(princ (concat \"sandboxed-emacs-ok|\" (getenv \"HOME\")))")
                    'build nil 10)
                   :buffer output :stderr errors)))
             (che-execution-isolation-test--wait run 10)
             (ert-info ((concat (with-current-buffer output (buffer-string))
                                (with-current-buffer errors (buffer-string))))
               (should (eq 'completed (che-execution-record-status run))))
             (let* ((text (with-current-buffer output (buffer-string)))
                    (home (cadr (split-string text "|"))))
               (should (string-prefix-p "sandboxed-emacs-ok|" text))
               (should (stringp home))
               (should (string-prefix-p
                        (expand-file-name "sandbox/" che-execution-directory) home))
               (should-not (equal (getenv "HOME") home))
               (should-not (file-exists-p home))))
         (when (buffer-live-p output) (kill-buffer output))
         (when (buffer-live-p errors) (kill-buffer errors)))))))

(ert-deftest che-execution-isolation-build-runs-rust-tests-with-system-ssl ()
  "A sandboxed Rust build may use rustup and the system SSL configuration."
  (skip-unless (and (eq system-type 'darwin)
                    (executable-find "rustup")))
  (che-test-with-temp-dir
   (che-execution-isolation-test--with-runtime
     (let* ((rustup (executable-find "rustup"))
            (cargo-home
             (file-name-directory
              (directory-file-name (file-name-directory rustup))))
            (developer-home
             (file-name-directory (directory-file-name cargo-home)))
            (project (expand-file-name "project/" temp-dir))
            (fixture (expand-file-name "tests/fixtures/coding-eval/rust/"
                                       che-test-root-dir))
            (environment
             (list (concat "HOME=" developer-home)
                   (concat "PATH=" cargo-home "bin:/usr/bin:/bin")))
            (request
             (che-execution-isolation-test--request
              project
              (list "/bin/sh" "-c"
                    "cargo test normalize_collapses_space --quiet")
              'build environment 45))
            (output (generate-new-buffer " *isolation-rust-output*"))
            (errors (generate-new-buffer " *isolation-rust-errors*")))
       (make-directory project)
       (copy-directory fixture project nil t t)
       (unwind-protect
           (let ((run (che-execution-start
                       request :buffer output :stderr errors)))
             (che-execution-isolation-test--wait run 45)
             (ert-info ((concat (with-current-buffer output (buffer-string))
                                (with-current-buffer errors (buffer-string))))
               (should (eq 'completed (che-execution-record-status run)))))
         (when (buffer-live-p output) (kill-buffer output))
         (when (buffer-live-p errors) (kill-buffer errors)))))))

(ert-deftest che-execution-isolation-rustup-read-root-is-command-scoped ()
  "Only Rust commands gain read access to the developer's rustup home."
  (skip-unless (and (eq system-type 'darwin)
                    (executable-find "rustup")))
  (che-test-with-temp-dir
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
             (che-execution-isolation-test--request
              project (list "/bin/sh" "-c" "cargo test --quiet")
              'build environment))
            (ordinary
             (che-execution-isolation-test--request
              project (list "/bin/sh" "-c" "printf cargo")
              'build environment))
            (rust-profile (che-execution-darwin--profile rust temp-dir))
            (ordinary-profile
             (che-execution-darwin--profile ordinary temp-dir)))
       (should (string-match-p (regexp-quote (file-truename rustup-home))
                               rust-profile))
       (should-not
        (string-match-p (regexp-quote (file-truename rustup-home))
                        ordinary-profile))))))

(ert-deftest che-execution-isolation-rustup-home-uses-effective-environment ()
  "Rust execution resolves its managed home from the environment it inherits."
  (che-test-with-temp-dir
   (let* ((process-environment nil)
          (developer-home (expand-file-name "developer/" temp-dir))
          (rustup-home (expand-file-name ".rustup/" developer-home))
          (project (expand-file-name "project/" temp-dir))
          (request
           (che-execution-isolation-test--request
            project '("cargo" "test" "--quiet") 'build nil)))
     (make-directory rustup-home t)
     (make-directory project t)
     (setq process-environment
           (list (concat "HOME=" developer-home)
                 (concat "RUSTUP_HOME=" rustup-home)
                 "PATH=/usr/bin:/bin"))
     (should (equal (file-truename rustup-home)
                    (che-execution-darwin--rustup-home request)))
     (should
      (string-match-p
       (regexp-quote (file-truename rustup-home))
       (che-execution-darwin--profile request temp-dir))))))

(ert-deftest che-execution-isolation-rustup-home-allows-no-home ()
  "A Rust request without HOME metadata has no implicit current-directory home."
  (che-test-with-temp-dir
   (let* ((process-environment '("PATH=/usr/bin:/bin"))
          (project (expand-file-name "project/" temp-dir))
          (request
           (che-execution-isolation-test--request
            project '("cargo" "test" "--quiet") 'build nil)))
     (make-directory project t)
     (should-not (che-execution-darwin--rustup-home request))
     (should (stringp (che-execution-darwin--profile request temp-dir))))))

(ert-deftest che-execution-isolation-preserves-multicall-entrypoint-name ()
  "Executable resolution must not replace a behavior-selecting symlink name."
  (che-test-with-temp-dir
   (let* ((target (expand-file-name "multicall" temp-dir))
          (entrypoint (expand-file-name "cargo" temp-dir))
          (project (expand-file-name "project/" temp-dir)))
     (write-region "#!/bin/sh\nexit 0\n" nil target nil 'silent)
     (set-file-modes target #o755)
     (make-symbolic-link target entrypoint)
     (make-directory project t)
     (let* ((request
             (che-execution-isolation-test--request
              project (list entrypoint "test") 'build nil))
            (program (che-execution-darwin--program request)))
       (should (equal entrypoint (car program)))
       (should-not (equal (file-truename target) (car program)))))))

(ert-deftest che-execution-isolation-filters-environment-and-denies-network ()
  "Restricted execution sees declared variables only and has no network."
  (skip-unless (eq system-type 'darwin))
  (che-test-with-temp-dir
   (che-execution-isolation-test--with-runtime
     (let* ((project (expand-file-name "project/" temp-dir))
            (environment
             '("PATH=/usr/bin:/bin" "VISIBLE=yes" "SECRET_TOKEN=hidden"))
            (env-record nil)
            (network-record nil))
       (make-directory project)
       (setq env-record
             (che-execution-start
              (che-execution-isolation-test--request
               project
               '("/bin/sh" "-c"
                 "test \"$VISIBLE\" = yes && test -z \"$SECRET_TOKEN\"")
               'inspect environment)))
       (setq network-record
             (che-execution-start
              (che-execution-isolation-test--request
               project
               '("/usr/bin/python3" "-c"
                 "import socket; s=socket.socket(); s.bind(('127.0.0.1',0))")
               'inspect environment)))
       (mapc #'che-execution-isolation-test--wait
             (list env-record network-record))
       (should (eq 'completed (che-execution-record-status env-record)))
       (should (eq 'failed (che-execution-record-status network-record)))))))

(ert-deftest che-execution-isolation-timeout-kills-the-whole-process-group ()
  "Backend timeout kills a spawned child and removes its managed temp root."
  (skip-unless (eq system-type 'darwin))
  (che-test-with-temp-dir
   (che-execution-isolation-test--with-runtime
     (let* ((project (expand-file-name "project/" temp-dir))
            (pid-file (expand-file-name "child.pid" project))
            (script "sleep 30 & echo $! > child.pid; wait")
            record child-pid)
       (make-directory project)
       (setq record
             (che-execution-start
              (che-execution-isolation-test--request
               project (list "/bin/sh" "-c" script) 'build nil 0.4)))
       (che-execution-isolation-test--wait record 3)
       (should (eq 'timed-out (che-execution-record-status record)))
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
       (let ((sandbox-root (expand-file-name "sandbox/" che-execution-directory)))
         (should (or (not (file-directory-p sandbox-root))
                     (null (directory-files sandbox-root nil "^[^.].*")))))))))

(ert-deftest che-execution-isolation-cancel-does-not-wait-in-ui ()
  "Cancellation cannot pump or block the UI event loop while terminating."
  (skip-unless (eq system-type 'darwin))
  (che-test-with-temp-dir
   (che-execution-isolation-test--with-runtime
     (let* ((project (expand-file-name "project/" temp-dir))
            record native)
       (make-directory project)
       (setq record (che-execution-start
                     (che-execution-isolation-test--request
                      project '("/bin/sh" "-c" "trap '' TERM; sleep 30")
                      'build nil 10))
             native nil)
       (let ((deadline (+ (float-time) 3)))
         (while (and (che-execution-record-pending-start record) (< (float-time) deadline))
           (accept-process-output nil 0.01)))
       (setq native (che-execution-native-handle record))
       (should (process-live-p native))
       (unwind-protect
           (cl-letf (((symbol-function 'accept-process-output)
                      (lambda (&rest _) (ert-fail "UI cancellation waited"))))
             (che-execution-cancel record "nonblocking cancellation"))
         (when (process-live-p native)
           (ignore-errors (signal-process (- (process-id native)) 'SIGKILL))
           (delete-process native)))))))

(ert-deftest che-execution-isolation-cancel-kills-the-whole-process-group ()
  "Explicit cancellation kills descendants and removes managed temp state."
  (skip-unless (eq system-type 'darwin))
  (che-test-with-temp-dir
   (che-execution-isolation-test--with-runtime
     (let* ((project (expand-file-name "project/" temp-dir))
            (pid-file (expand-file-name "child.pid" project))
            (script "sleep 30 & echo $! > child.pid; wait")
            record child-pid)
       (make-directory project)
       (setq record
             (che-execution-start
              (che-execution-isolation-test--request
               project (list "/bin/sh" "-c" script) 'build nil 10)))
       (let ((deadline (+ (float-time) 1)))
         (while (and (< (float-time) deadline) (not (file-exists-p pid-file)))
           (accept-process-output (che-execution-native-handle record) 0.02)))
       (should (file-exists-p pid-file))
       (setq child-pid
             (string-to-number
              (string-trim
               (with-temp-buffer
                 (insert-file-contents pid-file)
                 (buffer-string)))))
       (che-execution-cancel record "test cancellation")
       (che-execution-isolation-test--wait record)
       (should (eq 'canceled (che-execution-record-status record)))
       (let ((deadline (+ (float-time) 0.5)))
         (while (and (< (float-time) deadline)
                     (process-attributes child-pid))
           (accept-process-output nil 0.02)))
       (should-not (process-attributes child-pid))
       (let ((sandbox-root (expand-file-name "sandbox/" che-execution-directory)))
         (should (or (not (file-directory-p sandbox-root))
                     (null (directory-files sandbox-root nil "^[^.].*")))))))))

(ert-deftest che-execution-isolation-restricted-policy-never-falls-back-local ()
  "A missing or mismatched restricted backend blocks instead of running local."
  (che-test-with-temp-dir
   (let ((che-execution--records (make-hash-table :test 'equal))
         (che-execution--backends (make-hash-table :test 'eq)))
     (che-execution-install-local-backend)
     (should-error (che-execution-backend-for-policy 'build)
                   :type 'che-execution-capability-unavailable)
     (make-directory (expand-file-name "project/" temp-dir))
     (should-error
      (che-execution-start
       (che-execution-request-create
        :backend 'local :command '("/bin/echo" "must not run")
        :directory (expand-file-name "project/" temp-dir)
        :policy 'build :read-roots (list (expand-file-name "project/" temp-dir))
        :write-roots (list (expand-file-name "project/" temp-dir))
        :network nil :timeout 1))
      :type 'che-execution-capability-unavailable)
     (should (= 0 (hash-table-count che-execution--records))))))

(ert-deftest che-execution-isolation-start-preparation-failure-cleans-temp-root ()
  "A backend preparation error cannot strand its temporary directory."
  (skip-unless (eq system-type 'darwin))
  (che-test-with-temp-dir
   (che-execution-isolation-test--with-runtime
     (let ((project (expand-file-name "project/" temp-dir)))
       (make-directory project)
       (cl-letf (((symbol-function 'che-execution-darwin--environment)
                  (lambda (&rest _arguments) (error "injected failure"))))
         (let (failure record)
           (setq record (che-execution-start
                         (che-execution-isolation-test--request
                          project '("/bin/echo" "unreachable") 'inspect)
                         :on-error (lambda (_record message) (setq failure message))))
           (che-execution-isolation-test--wait record)
           (should (equal failure "injected failure"))
           (should (eq (che-execution-record-status record) 'failed))
           (should-not (che-execution-native-handle record))))
       (let ((sandbox-root (expand-file-name "sandbox/" che-execution-directory)))
         (should (or (not (file-directory-p sandbox-root))
                     (null (directory-files sandbox-root nil "^[^.].*")))))))))

(ert-deftest che-execution-isolation-networked-build-needs-one-use-approval ()
  "A transient outer approval receipt enables one networked build attempt."
  (skip-unless (eq system-type 'darwin))
  (che-test-with-temp-dir
   (che-execution-isolation-test--with-runtime
     (let* ((project (expand-file-name "project/" temp-dir))
            (request
             (che-execution-isolation-test--request
              project
              '("/usr/bin/python3" "-c"
                "import socket; s=socket.socket(); s.bind(('127.0.0.1',0)); s.close()")
              'networked-build))
            record)
       (make-directory project)
       (setf (che-execution-request-metadata request)
             '((operation . "execution.networked-build")))
       (should-error (che-execution-start request)
                     :type 'che-execution-network-authorization-required)
       (che-execution-claim-network-authorization
        request (che-execution-isolation-test--network-receipt request))
       (setq record (che-execution-start request))
       (che-execution-isolation-test--wait record)
       (should (eq 'completed (che-execution-record-status record)))
       (should-error (che-execution-retry record)
                     :type 'che-execution-network-authorization-required)))))

(ert-deftest che-execution-isolation-network-inspect-is-read-only-and-one-use ()
  "Outbound inspection has network access but cannot acquire write roots."
  (skip-unless (eq system-type 'darwin))
  (che-test-with-temp-dir
   (che-execution-isolation-test--with-runtime
     (let* ((project (expand-file-name "project/" temp-dir))
            (request
             (che-execution-isolation-test--request
              project
              '("/usr/bin/python3" "-c"
                "import socket; s=socket.socket(); s.bind(('127.0.0.1',0)); s.close()")
              'network-inspect))
            record)
       (make-directory project)
       (setf (che-execution-request-metadata request)
             '((operation . "vcs.remote.refs")))
       (let ((invalid (copy-che-execution-request request)))
         (setf (che-execution-request-write-roots invalid) (list project))
         (should-error (che-execution-prepare-request invalid)
                       :type 'che-execution-invalid-request))
       (che-execution-claim-network-authorization
        request (che-execution-isolation-test--network-receipt request))
       (setq record (che-execution-start request))
       (che-execution-isolation-test--wait record)
       (should (eq 'completed (che-execution-record-status record)))
       (should-error (che-execution-retry record)
                     :type 'che-execution-network-authorization-required)))))

(ert-deftest che-execution-network-claim-refuses-identity-drift-and-spends-receipt ()
  "A mismatched operation cannot reuse the attempted approval receipt."
  (let* ((che-execution--network-authorizations
          (make-hash-table :test 'equal))
         (che-authorization--receipts (make-hash-table :test 'equal))
         (request
          (che-execution-request-create
           :id "claim-drift" :policy 'network-inspect :network t
           :session-id "isolation-session" :task-id "isolation-task"
           :metadata '((operation . "vcs.remote.refs"))))
         (receipt (che-execution-isolation-test--network-receipt request)))
    (setf (che-execution-request-metadata request)
          '((operation . "vcs.remote.fetch")))
    (should-error
     (che-execution-claim-network-authorization request receipt)
     :type 'che-execution-invalid-request)
    (setf (che-execution-request-metadata request)
          '((operation . "vcs.remote.refs")))
    (should-error
     (che-execution-claim-network-authorization request receipt)
     :type 'che-authorization-invalid)))

(ert-deftest che-execution-network-token-tamper-fails-closed-and-is-spent ()
  "A failed token check invalidates the token instead of leaving authority."
  (let* ((che-execution--network-authorizations
          (make-hash-table :test 'equal))
         (che-authorization--receipts (make-hash-table :test 'equal))
         (request
          (che-execution-request-create
           :id "token-tamper" :policy 'network-inspect :network t
           :session-id "isolation-session" :task-id "isolation-task"
           :metadata '((operation . "vcs.remote.refs")))))
    (che-execution-claim-network-authorization
     request (che-execution-isolation-test--network-receipt request))
    (let ((metadata (che-execution-request-metadata request)))
      (setcdr (assq 'permissionEvidenceId metadata) "tampered"))
    (should-error (che-execution--consume-network-authorization request)
                  :type 'che-execution-network-authorization-required)
    (should-not (che-execution-request-network-authorization-id request))
    (should (zerop (hash-table-count che-execution--network-authorizations)))
    (should-error (che-execution--consume-network-authorization request)
                  :type 'che-execution-network-authorization-required)))

(ert-deftest che-execution-preparation-failure-revokes-network-token ()
  "A request that cannot start leaves no reusable network capability."
  (let* ((che-execution--network-authorizations
          (make-hash-table :test 'equal))
         (che-authorization--receipts (make-hash-table :test 'equal))
         (request
          (che-execution-request-create
           :id "prepare-failure" :backend 'missing-backend
           :command '("/bin/true") :directory temporary-file-directory
           :policy 'network-inspect :network t
           :session-id "isolation-session" :task-id "isolation-task"
           :metadata '((operation . "vcs.remote.refs")))))
    (che-execution-claim-network-authorization
     request (che-execution-isolation-test--network-receipt request))
    (should (= 1 (hash-table-count che-execution--network-authorizations)))
    (should-error (che-execution-start request)
                  :type 'che-execution-unknown-backend)
    (should-not (che-execution-request-network-authorization-id request))
    (should (zerop (hash-table-count che-execution--network-authorizations)))))

(ert-deftest che-execution-local-outbound-requires-one-use-receipt-before-spawn ()
  "Explicit host outbound intent consumes one decision and cannot replay."
  (che-test-with-temp-dir
   (let ((che-execution-auto-save nil)
         (che-execution--records (make-hash-table :test 'equal))
         (che-execution--backends (make-hash-table :test 'eq))
         (che-execution--network-authorizations (make-hash-table :test 'equal))
         (che-authorization--receipts (make-hash-table :test 'equal)))
     (che-execution-install-local-backend)
     (let ((request (che-execution-request-create
                     :backend 'local :policy 'local :network t
                     :command '("/usr/bin/true") :directory temp-dir :timeout 2
                     :session-id "isolation-session" :task-id "isolation-task"
                     :metadata '((operation . "vcs.publish.push"))))
           record)
       (cl-letf (((symbol-function 'make-process)
                  (lambda (&rest _) (ert-fail "unapproved host spawn"))))
         (should-error (che-execution-start request)
                       :type 'che-execution-network-authorization-required))
       (che-execution-claim-network-authorization
        request (che-execution-isolation-test--network-receipt request))
       (unwind-protect
           (progn
             (setq record (che-execution-start request))
             (che-execution-test--wait record)
             (should (eq 'completed (che-execution-record-status record)))
             (should-not (che-execution-request-network-authorization-id request))
             (should (zerop (hash-table-count che-authorization--receipts)))
             (should (zerop (hash-table-count che-execution--network-authorizations)))
             (cl-letf (((symbol-function 'make-process)
                        (lambda (&rest _) (ert-fail "replayed host spawn"))))
               (should-error (che-execution-retry record :renewed-permission t)
                             :type 'che-execution-network-authorization-required)))
         (when (and record (che-execution-live-p record))
           (che-execution-cancel record)))))))

(ert-deftest che-execution-local-outbound-refuses-expired-receipt ()
  "Expired outer host consent cannot mint an execution token."
  (let* ((che-execution--network-authorizations (make-hash-table :test 'equal))
         (che-authorization--receipts (make-hash-table :test 'equal))
         (request (che-execution-request-create
                   :policy 'local :network t :session-id "isolation-session"
                   :task-id "isolation-task"
                   :metadata '((operation . "vcs.publish.push"))))
         (receipt (che-execution-isolation-test--network-receipt request))
         (expired (1+ (che-authorization-receipt-expires-at receipt))))
    (cl-letf (((symbol-function 'che-authorization--now-ms)
               (lambda () expired)))
      (should-error (che-execution-claim-network-authorization request receipt)
                    :type 'che-authorization-invalid))
    (should (zerop (hash-table-count che-authorization--receipts)))
    (should (zerop (hash-table-count che-execution--network-authorizations)))))

(ert-deftest che-execution-network-token-freezes-command-and-policy ()
  "Claimed authority cannot be reused for altered argv or policy."
  (dolist (change '(command policy backend network))
    (let* ((che-execution--network-authorizations (make-hash-table :test 'equal))
           (che-authorization--receipts (make-hash-table :test 'equal))
           (request (che-execution-request-create
                     :backend 'local :policy 'local :network t
                     :command '("/usr/bin/true") :session-id "isolation-session"
                     :task-id "isolation-task"
                     :metadata '((operation . "vcs.publish.push")))))
      (che-execution-claim-network-authorization
       request (che-execution-isolation-test--network-receipt request))
      (pcase change
        ('command (setf (che-execution-request-command request) '("/usr/bin/false")))
        ('policy (setf (che-execution-request-policy request) 'networked-build))
        ('backend (setf (che-execution-request-backend request) 'darwin-sandbox))
        ('network (setf (che-execution-request-network request) nil)))
      (should-error (che-execution--consume-network-authorization request)
                    :type 'che-execution-network-authorization-required)
      (should (zerop (hash-table-count che-execution--network-authorizations))))))

(ert-deftest che-execution-local-outbound-drift-fails-before-spawn ()
  "Foreign identity, altered digests and cleared intent cannot start a process."
  (che-test-with-temp-dir
   (dolist (field '(session task operation resource command-plan network))
     (let ((che-execution-auto-save nil)
           (che-execution--records (make-hash-table :test 'equal))
           (che-execution--backends (make-hash-table :test 'eq))
           (che-execution--network-authorizations (make-hash-table :test 'equal))
           (che-authorization--receipts (make-hash-table :test 'equal))
           (request (che-execution-request-create
                     :backend 'local :policy 'local :network t
                     :command '("/usr/bin/true") :directory temp-dir
                     :session-id "isolation-session" :task-id "isolation-task"
                     :metadata '((operation . "vcs.publish.push")))))
       (che-execution-install-local-backend)
       (che-execution-claim-network-authorization
        request (che-execution-isolation-test--network-receipt request))
       (pcase field
         ('session (setf (che-execution-request-session-id request) "foreign"))
         ('task (setf (che-execution-request-task-id request) "foreign"))
         ('network (setf (che-execution-request-network request) nil))
         (_ (setcdr
             (assq (pcase field
                     ('operation 'operation)
                     ('resource 'approvalResourceSetDigest)
                     ('command-plan 'approvalCommandPlanDigest))
                   (che-execution-request-metadata request))
             "altered")))
       (cl-letf (((symbol-function 'make-process)
                  (lambda (&rest _) (ert-fail "drifted host spawn"))))
         (should-error (che-execution-start request)
                       :type 'che-execution-network-authorization-required))
       (should-not (che-execution-request-network-authorization-id request))
       (should (zerop (hash-table-count che-execution--network-authorizations)))
       (should (zerop (hash-table-count che-authorization--receipts)))))))

(provide 'test-che-execution-isolation)
;;; test-che-execution-isolation.el ends here
