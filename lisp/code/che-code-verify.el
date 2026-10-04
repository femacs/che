;;; che-code-verify.el --- Project verification and bounded repair -*- lexical-binding: t -*-

;; Copyright (C) 2026 che contributors
;; License: 1PL (One Public License) - https://license.pub/1pl/

;;; Commentary:

;; Verification is a typed projection over execution, task, and session event
;; facts.  This module plans deterministic argv-only checks, runs them in a
;; fixed order, and bounds repair retries without creating another durable
;; state store.

;;; Code:

(require 'cl-lib)
(require 'json)
(require 'seq)
(require 'subr-x)
(require 'che-event)
(require 'che-execution)
(require 'che-task)

(declare-function che-approval-local-execution-p "che-approval" (&optional session))
(declare-function che-session-get "che-session" (session-id))

(defgroup che-code-verify nil
  "Project-level verification for coding sessions."
  :group 'chat)

(defconst che-code-verification-statuses
  '(passed failed cancelled timed-out not-run blocked)
  "Closed set of verification result states.")

(defconst che-code-verification-kinds
  '(format diagnostics lint typecheck test build)
  "Verification kinds in their canonical execution order.")

(defcustom che-code-verify-default-timeout-seconds 120
  "Default timeout for one verification step."
  :type 'integer
  :group 'che-code-verify)

(defcustom che-code-verify-default-max-output-bytes (* 256 1024)
  "Maximum output retained for one verification step."
  :type 'integer
  :group 'che-code-verify)

(defcustom che-code-verify-default-repair-limit 2
  "Default number of repair rounds, clamped to zero through three."
  :type '(integer :tag "Repair rounds")
  :group 'che-code-verify)

(defcustom che-code-verify-project-file ".che-verification.json"
  "Declarative project verification configuration file."
  :type 'string
  :group 'che-code-verify)

(defcustom che-code-verify-profile-function nil
  "Optional function called with project root and changed files.
It may return a `che-verification-profile' and has precedence over project
configuration and deterministic detection."
  :type '(choice (const nil) function)
  :group 'che-code-verify)

(cl-defstruct
    (che-verification-step
     (:constructor che-verification-step-create
                   (&key id kind argv directory timeout-seconds
                         max-output-bytes trigger required-p approval-class)))
  "One bounded argv-only verification action."
  id kind argv directory timeout-seconds max-output-bytes trigger required-p
  approval-class)

(cl-defstruct
    (che-verification-profile
     (:constructor che-verification-profile-create
                   (&key id project-root source steps repair-limit)))
  "Resolved verification policy for one project."
  id project-root source steps repair-limit)

(cl-defstruct
    (che-verification-step-result
     (:constructor che-verification-step-result-create
                   (&key id step-id kind status started-at ended-at exit-code
                         output reason execution-id fingerprint classification)))
  "Bounded evidence from one verification action."
  id step-id kind status started-at ended-at exit-code output reason
  execution-id fingerprint classification)

(cl-defstruct
    (che-code-verify-result
     (:constructor che-code-verify-result--create
                   (&key id profile-id project-root source status
                         step-results preflight-fingerprints repair-round
                         stop-reason session-id turn-id task-id parent-task-id
                         checkpoint-id
                         changed-files created-at updated-at)))
  "Overall verification conclusion and trace identifiers."
  id profile-id project-root source status step-results
  preflight-fingerprints repair-round stop-reason session-id turn-id task-id
  parent-task-id checkpoint-id changed-files created-at updated-at)

(defvar che-code-verify--results (make-hash-table :test 'equal)
  "Process-local cache of result projections; tasks remain authoritative.")

(defvar che-code-verify--profiles (make-hash-table :test 'equal)
  "Process-local cache of resolved, reproducible verification profiles.")

(defvar che-code-verify--profile-contexts (make-hash-table :test 'equal)
  "Process-local ownership metadata keyed by verification profile id.")

(defvar che-code-verify--sequence 0)

(defvar che-code-verify-executor #'che-code-verify--execute-step
  "Function that executes a step and calls CALLBACK with a result plist.")

(defconst che-code-verify--project-fields '(id steps repairLimit)
  "The complete field vocabulary of a project verification configuration.")

(defconst che-code-verify--project-step-fields
  '(id kind argv directory timeoutSeconds maxOutputBytes trigger required
    approvalClass)
  "The complete field vocabulary of one configured verification step.")

(defconst che-code-verify--result-fields
  '(id profileId projectRoot source status sessionId turnId taskId parentTaskId
    repairRound stopReason checkpointId changedFiles steps)
  "The exact durable field set of a verification result.")

(defconst che-code-verify--result-step-fields
  '(id stepId kind status exitCode reason output executionId fingerprint
    classification)
  "The exact durable field set of one verification step result.")

(defun che-code-verification-status-p (status)
  "Return non-nil when STATUS is a public verification status."
  (memq status che-code-verification-statuses))

(defun che-code-verify-result-create (&rest arguments)
  "Create a verified result from keyword ARGUMENTS."
  (let ((result (apply #'che-code-verify-result--create arguments)))
    (unless (che-code-verification-status-p
             (che-code-verify-result-status result))
      (error "Invalid verification status: %S"
             (che-code-verify-result-status result)))
    result))

(defun che-code-verify--now-ms ()
  "Return Unix time in milliseconds."
  (round (* 1000 (float-time))))

(defun che-code-verify--new-id (prefix)
  "Return a process-unique identifier beginning with PREFIX."
  (format "%s-%d-%d" prefix (che-code-verify--now-ms)
          (cl-incf che-code-verify--sequence)))

(defun che-code-verify--root (directory)
  "Return canonical project DIRECTORY with a trailing separator."
  (file-name-as-directory (file-truename (expand-file-name directory))))

(defun che-code-verify--inside-root-p (path root)
  "Return non-nil when PATH is inside canonical ROOT."
  (file-in-directory-p (file-truename (expand-file-name path root)) root))

(defun che-code-verify-validate-step (step &optional root)
  "Validate STEP and optional project ROOT, then return STEP."
  (unless (che-verification-step-p step)
    (error "Not a verification step: %S" step))
  (unless (and (stringp (che-verification-step-id step))
               (not (string-empty-p (che-verification-step-id step))))
    (error "Verification step id must be non-empty text"))
  (unless (memq (che-verification-step-kind step)
                che-code-verification-kinds)
    (error "Invalid verification kind: %S"
           (che-verification-step-kind step)))
  (unless (and (consp (che-verification-step-argv step))
               (cl-every #'stringp (che-verification-step-argv step)))
    (error "Verification command must be a nonempty argv list"))
  (unless (and (numberp (che-verification-step-timeout-seconds step))
               (> (che-verification-step-timeout-seconds step) 0))
    (error "Verification timeout must be positive"))
  (unless (and (integerp (che-verification-step-max-output-bytes step))
               (> (che-verification-step-max-output-bytes step) 0))
    (error "Verification output limit must be positive"))
  (when root
    (let ((directory (che-code-verify--root
                      (or (che-verification-step-directory step) root))))
      (unless (or (equal directory root)
                  (file-in-directory-p directory root))
        (error "Verification directory escapes project root: %s" directory))
      (setf (che-verification-step-directory step) directory)))
  step)

(defun che-code-verify-validate-profile (profile)
  "Validate and normalize PROFILE, then return it."
  (unless (che-verification-profile-p profile)
    (error "Not a verification profile: %S" profile))
  (let ((root (che-code-verify--root
               (che-verification-profile-project-root profile)))
        (limit (or (che-verification-profile-repair-limit profile)
                   che-code-verify-default-repair-limit)))
    (unless (and (integerp limit) (<= 0 limit) (<= limit 3))
      (error "Repair limit must be between zero and three"))
    (setf (che-verification-profile-project-root profile) root
          (che-verification-profile-repair-limit profile) limit
          (che-verification-profile-steps profile)
          (sort (copy-sequence (che-verification-profile-steps profile))
                (lambda (left right)
                  (let ((left-kind
                         (cl-position (che-verification-step-kind left)
                                      che-code-verification-kinds))
                        (right-kind
                         (cl-position (che-verification-step-kind right)
                                      che-code-verification-kinds)))
                    (if (= left-kind right-kind)
                        (string< (che-verification-step-id left)
                                 (che-verification-step-id right))
                      (< left-kind right-kind))))))
    (let ((ids (mapcar #'che-verification-step-id
                       (che-verification-profile-steps profile))))
      (unless (= (length ids) (length (delete-dups (copy-sequence ids))))
        (error "Verification step ids must be unique")))
    (mapc (lambda (step) (che-code-verify-validate-step step root))
          (che-verification-profile-steps profile)))
  profile)

(defun che-code-verify--read-small-file (path &optional limit)
  "Read at most LIMIT characters from PATH."
  (when (file-readable-p path)
    (with-temp-buffer
      (insert-file-contents path nil 0 (or limit 262144))
      (buffer-string))))

(defun che-code-verify--validate-object-fields
    (data allowed required label)
  "Require DATA to use ALLOWED fields and contain REQUIRED fields at LABEL."
  (unless (proper-list-p data)
    (error "%s must be a JSON object" label))
  (let (seen)
    (dolist (entry data)
      (unless (and (consp entry) (symbolp (car entry)))
        (error "%s contains an invalid field" label))
      (let ((field (car entry)))
        (unless (memq field allowed)
          (error "%s contains unknown field %s" label field))
        (when (memq field seen)
          (error "%s repeats field %s" label field))
        (push field seen)))
    (dolist (field required)
      (unless (memq field seen)
        (error "%s is missing field %s" label field))))
  data)

(defun che-code-verify--step
    (root id kind argv &optional required trigger directory)
  "Create one detected step under ROOT."
  (che-verification-step-create
   :id id :kind kind :argv argv
   :directory (expand-file-name (or directory ".") root)
   :timeout-seconds che-code-verify-default-timeout-seconds
   :max-output-bytes che-code-verify-default-max-output-bytes
   :trigger (or trigger 'changed) :required-p required
   :approval-class 'inspect))

(defun che-code-verify--runtime-contract-profile (root commands)
  "Build an exact verification profile for trusted COMMANDS under ROOT."
  (when commands
    (unless (and (listp commands) (<= (length commands) 64)
                 (seq-every-p
                  (lambda (argv)
                    (and (listp argv) argv (<= (length argv) 128)
                         (seq-every-p
                          (lambda (argument)
                            (and (stringp argument)
                                 (not (string-empty-p argument))
                                 (<= (string-bytes argument) 4096)))
                          argv)))
                  commands))
      (error "Runtime verification contract requires bounded argv commands"))
    (che-verification-profile-create
     :id (che-code-verify--new-id "verification-profile")
     :project-root root :source 'runtime-contract
     :steps
     (cl-loop for argv in commands
              for index from 1
              collect
              (che-code-verify--step
               root (format "runtime-contract-%02d" index)
               'test (copy-sequence argv) t 'always))
     :repair-limit che-code-verify-default-repair-limit)))

(defun che-code-verify--changed-with-extension (files extensions)
  "Return changed FILES whose extension occurs in EXTENSIONS."
  (seq-filter
   (lambda (path) (member (downcase (or (file-name-extension path) ""))
                          extensions))
   files))

(defun che-code-verify--package-profile (root changed data)
  "Build a profile from package manifest DATA."
  (let* ((scripts (alist-get 'scripts data))
         (targeted
          (seq-filter
           (lambda (path)
             (string-match-p
              "\\(?:^\\|/\\)\\(?:test\\|tests\\)/\\|\\.\\(?:test\\|spec\\)\\."
              path))
           (che-code-verify--changed-with-extension
            changed '("js" "jsx" "ts" "tsx"))))
         steps)
    (dolist (entry '((lint . lint) (typecheck . typecheck)
                     (test . test) (build . build)))
      (let* ((name (symbol-name (car entry)))
             (present (or (alist-get (car entry) scripts)
                          (alist-get name scripts nil nil #'string=))))
        (when present
          (push (che-code-verify--step
                 root (concat "javascript-" name) (cdr entry)
                 (append (list "npm" "run" name)
                         (when (and (eq (cdr entry) 'test) targeted)
                           (append '("--") targeted)))
                 t)
                steps))))
    (nreverse steps)))

(defun che-code-verify--python-profile (root changed manifest)
  "Build conservative Python steps from MANIFEST text."
  (let* ((python-files
          (che-code-verify--changed-with-extension changed '("py")))
         (conventional-tests
          (directory-files root nil
                           "\\`test_.*\\.py\\'\\|_test\\.py\\'" t))
         (test-targets
          (or (seq-filter
               (lambda (path)
                 (string-match-p
                  "\\(?:^\\|/\\)test[^/]*\\.py\\|_test\\.py\\'" path))
               python-files)
              conventional-tests
              '(".")))
         (targets (or python-files '(".")))
        steps)
    (when (string-match-p "\\(?:tool\\.ruff\\|ruff\\)" manifest)
      (push (che-code-verify--step
             root "python-lint" 'lint
             (append '("python3" "-m" "ruff" "check") targets) t)
            steps))
    (when (string-match-p "\\(?:tool\\.mypy\\|mypy\\)" manifest)
      (push (che-code-verify--step
             root "python-typecheck" 'typecheck
             (append '("python3" "-m" "mypy") targets) t)
            steps))
    (when (or conventional-tests
              (file-exists-p (expand-file-name "pytest.ini" root))
              (string-match-p "pytest" manifest))
      (push (che-code-verify--step
             root "python-test" 'test
             (if (or (file-exists-p (expand-file-name "pytest.ini" root))
                     (string-match-p "pytest" manifest))
                 (append '("python3" "-m" "pytest") test-targets)
               '("python3" "-m" "unittest"))
             t)
            steps))
    (nreverse steps)))

(defun che-code-verify--javascript-convention-steps (root)
  "Return conservative JavaScript checks detected directly below ROOT."
  (seq-keep
   (lambda (name)
     (when (file-readable-p (expand-file-name name root))
       (che-code-verify--step
        root (concat "javascript-test-" (file-name-extension name))
        'test (list "node" name) t)))
   '("test.js" "test.mjs" "test.cjs")))

(defun che-code-verify--elisp-convention-steps (root)
  "Return one batch ERT check for top-level test files below ROOT."
  (when-let ((tests (directory-files root nil "-test\\.el\\'" t)))
    (list
     (che-code-verify--step
      root "elisp-test" 'test
      (append '("emacs" "-Q" "--batch" "-L" ".")
              (apply #'append
                     (mapcar (lambda (path) (list "-l" path)) tests))
              '("--eval" "(ert-run-tests-batch-and-exit)"))
      t))))

(defun che-code-verify--step-id-present-p (steps id)
  "Return non-nil when STEPS already contains ID."
  (seq-some (lambda (step)
              (equal (che-verification-step-id step) id))
            steps))

(defun che-code-verify--zig-profile (root)
  "Return Zig checks only when BUILD.ZIG declares a test step."
  (when-let* ((manifest
               (che-code-verify--read-small-file
                (expand-file-name "build.zig" root))))
    (when (string-match-p "\\.step[[:space:]\n]*(\"test\"" manifest)
      (list (che-code-verify--step
             root "zig-test" 'test '("zig" "build" "test") t)))))

(defun che-code-verify--java-profile (root)
  "Return one offline Java project test when its build authority is clear."
  (let ((gradle-wrapper (expand-file-name "gradlew" root))
        (maven-wrapper (expand-file-name "mvnw" root)))
    (cond
     ((and (or (file-readable-p (expand-file-name "build.gradle" root))
               (file-readable-p (expand-file-name "build.gradle.kts" root)))
           (file-executable-p gradle-wrapper)
           (file-readable-p
            (expand-file-name "gradle/wrapper/gradle-wrapper.properties" root)))
      (list (che-code-verify--step
             root "java-gradle-test" 'test
             (list gradle-wrapper "--offline" "test") t)))
     ((and (file-readable-p (expand-file-name "pom.xml" root))
           (file-executable-p maven-wrapper)
           (file-readable-p
            (expand-file-name ".mvn/wrapper/maven-wrapper.properties" root)))
      (list (che-code-verify--step
             root "java-maven-test" 'test
             (list maven-wrapper "-o" "test") t)))
     ((file-readable-p (expand-file-name "pom.xml" root))
      (list (che-code-verify--step
             root "java-maven-test" 'test '("mvn" "-o" "test") t))))))

(defun che-code-verify--typescript-profile (root steps)
  "Return a TypeScript compiler check unless STEPS already type-check it."
  (when (and (file-readable-p (expand-file-name "tsconfig.json" root))
             (not (che-code-verify--step-id-present-p
                   steps "javascript-typecheck")))
    (let ((local-compiler
           (expand-file-name "node_modules/.bin/tsc" root)))
      (list (che-code-verify--step
             root "typescript-typecheck" 'typecheck
             (list (if (file-executable-p local-compiler)
                       local-compiler
                     "tsc")
                   "--noEmit" "--project" "tsconfig.json")
             t)))))

(defun che-code-verify--make-test-profile (root)
  "Return `make test' only for an exact top-level test target.
This is the conservative project authority for C, C++, SQL and other
ecosystems without a universal language-level test command."
  (when-let* ((manifest
               (or (che-code-verify--read-small-file
                    (expand-file-name "GNUmakefile" root))
                   (che-code-verify--read-small-file
                    (expand-file-name "Makefile" root))
                   (che-code-verify--read-small-file
                    (expand-file-name "makefile" root)))))
    (when (string-match-p "^test[[:space:]]*:" manifest)
      (list (che-code-verify--step
             root "make-test" 'test '("make" "test") t)))))

(defun che-code-verify--extended-language-steps (root steps)
  "Return conservative extended-language checks below ROOT.
STEPS prevents a manifest-declared TypeScript check from being duplicated."
  (append (che-code-verify--zig-profile root)
          (che-code-verify--java-profile root)
          (che-code-verify--typescript-profile root steps)
          (che-code-verify--make-test-profile root)))

(defun che-code-verify--detected-steps (root changed)
  "Return deterministic verification steps for ROOT and CHANGED files."
  (let (steps)
    (when (file-readable-p (expand-file-name "package.json" root))
      (let ((json-object-type 'alist)
            (json-array-type 'list))
        (setq steps
              (append
               steps
               (che-code-verify--package-profile
                root changed
                (json-read-from-string
                 (che-code-verify--read-small-file
                  (expand-file-name "package.json" root))))))))
    (unless (file-readable-p (expand-file-name "package.json" root))
      (setq steps
            (append steps
                    (che-code-verify--javascript-convention-steps root))))
    (let ((python-manifest
           (or (che-code-verify--read-small-file
                (expand-file-name "pyproject.toml" root))
               (and (file-readable-p (expand-file-name "pytest.ini" root))
                    "pytest")
               "")))
      (when (or (not (string-empty-p python-manifest))
                (directory-files root nil
                                 "\\`test_.*\\.py\\'\\|_test\\.py\\'" t))
        (setq steps
              (append steps
                      (che-code-verify--python-profile
                       root changed python-manifest)))))
    (when (file-readable-p (expand-file-name "go.mod" root))
      (setq steps
            (append
             steps
             (list (che-code-verify--step
                    root "go-test" 'test '("go" "test" "./...") t)
                   (che-code-verify--step
                    root "go-build" 'build '("go" "build" "./...") t)))))
    (when (file-readable-p (expand-file-name "Cargo.toml" root))
      (setq steps
            (append
             steps
             (list (che-code-verify--step
                    root "rust-format" 'format
                    '("cargo" "fmt" "--check") t)
                   (che-code-verify--step
                    root "rust-test" 'test '("cargo" "test") t)
                   (che-code-verify--step
                    root "rust-build" 'build '("cargo" "build") t)))))
    (setq steps
          (append steps (che-code-verify--elisp-convention-steps root)))
    (setq steps
          (append steps
                  (che-code-verify--extended-language-steps root steps)))
    (cond
     (steps steps)
     ((file-readable-p (expand-file-name "tests/run-tests.sh" root))
      (list (che-code-verify--step
             root "project-test" 'test '("bash" "tests/run-tests.sh") t)))
     ((file-readable-p (expand-file-name "tests/run-tests.el" root))
      (list (che-code-verify--step
             root "project-test" 'test
             '("emacs" "-Q" "--batch" "-L" "." "-L" "lisp"
               "-l" "tests/run-tests.el") t)))
     (t nil))))

(defun che-code-verify--json-bool (value)
  "Return non-nil for JSON VALUE representing true."
  (and value (not (eq value :json-false)) (not (eq value :false))))

(defun che-code-verify--profile-from-file (root)
  "Read a declarative verification profile below ROOT, or nil."
  (let ((path (expand-file-name che-code-verify-project-file root)))
    (when (file-readable-p path)
      (let* ((data
              (che-code-verify--validate-object-fields
               (json-parse-string
                (che-code-verify--read-small-file path)
                :object-type 'alist :array-type 'list
                :null-object nil :false-object :json-false)
               che-code-verify--project-fields '(id steps)
               "Verification project configuration"))
             (steps
              (mapcar
               (lambda (entry)
                 (che-code-verify--validate-object-fields
                  entry che-code-verify--project-step-fields
                  '(id kind argv required) "Verification project step")
                 (che-verification-step-create
                  :id (alist-get 'id entry)
                  :kind (intern (alist-get 'kind entry))
                  :argv (append (alist-get 'argv entry) nil)
                  :directory (expand-file-name
                              (or (alist-get 'directory entry) ".") root)
                  :timeout-seconds
                  (or (alist-get 'timeoutSeconds entry)
                      che-code-verify-default-timeout-seconds)
                  :max-output-bytes
                  (or (alist-get 'maxOutputBytes entry)
                      che-code-verify-default-max-output-bytes)
                  :trigger (intern (or (alist-get 'trigger entry) "changed"))
                  :required-p (che-code-verify--json-bool
                               (alist-get 'required entry))
                  :approval-class
                  (intern (or (alist-get 'approvalClass entry) "inspect"))))
               (alist-get 'steps data))))
        (che-verification-profile-create
         :id (alist-get 'id data) :project-root root
         :source 'project-config
         :steps steps :repair-limit
         (or (alist-get 'repairLimit data)
             che-code-verify-default-repair-limit))))))

(defun che-code-verify-plan (project-root &optional changed-files context)
  "Resolve a verification profile for PROJECT-ROOT and CHANGED-FILES."
  (let* ((root (che-code-verify--root project-root))
         (changed (sort (delete-dups (copy-sequence changed-files)) #'string<))
         (profile
          (or (che-code-verify--runtime-contract-profile
               root (plist-get context :verification-commands))
              (and (functionp che-code-verify-profile-function)
                   (funcall che-code-verify-profile-function root changed))
              (che-code-verify--profile-from-file root)
              (che-verification-profile-create
               :id (che-code-verify--new-id "verification-profile")
               :project-root root :source 'detected
               :steps (che-code-verify--detected-steps root changed)
               :repair-limit che-code-verify-default-repair-limit))))
    ;; A project profile id names configuration, while the provider needs an
    ;; opaque handle for this exact resolution.  Reusing the configured id here
    ;; lets concurrent sessions overwrite each other's cached profile.
    (setq profile (copy-che-verification-profile profile))
    (setf (che-verification-profile-id profile)
          (che-code-verify--new-id "verification-profile"))
    (che-code-verify-validate-profile profile)
    (puthash (che-verification-profile-id profile)
             profile che-code-verify--profiles)
    (puthash
     (che-verification-profile-id profile)
     (list :session-id (plist-get context :session-id)
           :turn-id (plist-get context :turn-id)
           :task-id (plist-get context :task-id)
           :created-at (che-code-verify--now-ms))
     che-code-verify--profile-contexts)
    (che-code-verify--emit
     'verification-planned context
     `((profile_id . ,(che-verification-profile-id profile))
       (source . ,(symbol-name (che-verification-profile-source profile)))
       (step_count . ,(length (che-verification-profile-steps profile)))))
    profile))

(defun che-code-verify-failure-fingerprint (kind exit-code output)
  "Return a stable digest for KIND, EXIT-CODE and bounded OUTPUT."
  (secure-hash
   'sha256
   (format "%s\0%s\0%s" kind exit-code
           (replace-regexp-in-string
            "[[:space:]]+" " "
            (string-trim (or output ""))))))

(defun che-code-verify-classify-failure (fingerprint preflight)
  "Classify FINGERPRINT observations without inferring edit causality."
  (cond ((null preflight) 'unclassified)
        ((member fingerprint preflight) 'pre-existing)
        (t 'newly-observed)))

(defun che-code-verify--bounded-output (output limit)
  "Return OUTPUT bounded to LIMIT bytes."
  (let ((text (or output "")))
    (if (<= (string-bytes text) limit)
        text
      (concat (truncate-string-to-width text (max 0 (- limit 18)) nil nil t)
              "\n... [truncated]"))))

(defun che-code-verify--approval-session (context)
  "Return the chat session correlated with verification CONTEXT, if any."
  (or (and (boundp 'che-tool-caller-current-session)
           che-tool-caller-current-session)
      (and (boundp 'che--current-session)
           che--current-session)
      (when-let ((id (plist-get context :session-id)))
        (and (fboundp 'che-session-get)
             (ignore-errors (che-session-get id))))))

(defun che-code-verify--execution-request (step context)
  "Build the execution request for verification STEP under CONTEXT.

Explicit approval or dangerous mode lifts isolation to the unrestricted local
backend so profile steps use the real toolchain and network.  Purely automatic
decisions keep the build sandbox."
  (let* ((argv (che-verification-step-argv step))
         (directory (che-verification-step-directory step))
         (project-root (plist-get context :project-root))
         (local
          (and (fboundp 'che-approval-local-execution-p)
               (che-approval-local-execution-p
                (che-code-verify--approval-session context)))))
    (if local
        (che-execution-request-from-context
         argv
         :backend 'local
         :directory directory
         :policy 'local
         :session-id (plist-get context :session-id)
         :turn-id (plist-get context :turn-id)
         :task-id (plist-get context :task-id)
         :parent-id (plist-get context :parent-id)
         :idempotency 'idempotent
         :timeout (che-verification-step-timeout-seconds step)
         :metadata
         `((kind . "verification")
           (stepId . ,(che-verification-step-id step))))
      (che-execution-request-from-context
       argv
       :backend (che-execution-backend-for-policy 'build)
       :directory directory
       :policy 'build
       :read-roots (list project-root)
       :write-roots (list project-root)
       :network nil
       :require-process-tree-cleanup t
       :session-id (plist-get context :session-id)
       :turn-id (plist-get context :turn-id)
       :task-id (plist-get context :task-id)
       :parent-id (plist-get context :parent-id)
       :idempotency 'idempotent
       :timeout (che-verification-step-timeout-seconds step)
       :metadata
       `((kind . "verification")
         (stepId . ,(che-verification-step-id step)))))))

(defun che-code-verify--execute-step (step context callback)
  "Execute STEP using CONTEXT and invoke CALLBACK exactly once."
  (let* ((argv (che-verification-step-argv step))
         (program (car argv))
         (limit (che-verification-step-max-output-bytes step)))
    (if (not (executable-find program))
        (progn
          (funcall callback
                   (list :status 'blocked
                         :reason (format "command-not-found: %s" program)))
          nil)
      (let ((buffer (generate-new-buffer " *che-verification*"))
            (done nil)
            (bytes 0)
            (output-limit-p nil)
            timer
            record)
        (cl-labels
            ((finish
              (status &optional exit-code reason)
              (unless done
                (setq done t)
                (when (timerp timer) (cancel-timer timer))
                (let ((output
                       (when (buffer-live-p buffer)
                         (with-current-buffer buffer (buffer-string)))))
                  (when (buffer-live-p buffer) (kill-buffer buffer))
                  (funcall callback
                           (list :status status :exit-code exit-code
                                 :reason reason
                                 :output (che-code-verify--bounded-output
                                          output limit)
                                 :execution-id
                                 (and record
                                      (che-execution-record-id record))))))))
          (condition-case err
              (progn
                (setq
                 record
                 (che-execution-start
                  (che-code-verify--execution-request step context)
                  :name (format "che-verify-%s"
                                (che-verification-step-id step))
                  :buffer buffer
                  :on-error (lambda (_execution reason) (finish 'blocked nil reason))
                  :filter
                  (lambda (process chunk)
                    (unless done
                      (cl-incf bytes (string-bytes chunk))
                      (when (buffer-live-p (process-buffer process))
                        (with-current-buffer (process-buffer process)
                          (goto-char (point-max))
                          (insert chunk)))
                      (when (> bytes limit)
                        (setq output-limit-p t)
                        (when record
                          (finish 'output-limit nil "output-limit")
                          (che-execution-cancel
                           record "output limit exceeded")))))
                  :sentinel
                  (lambda (process _event)
                    (unless (process-live-p process)
                      (finish (cond
                               ((and record
                                     (eq (che-execution-record-status record)
                                         'timed-out))
                                'timed-out)
                               ((zerop (process-exit-status process)) 'passed)
                               (t 'failed))
                              (process-exit-status process)
                              (unless (zerop (process-exit-status process))
                                "nonzero-exit"))))))
                (if output-limit-p
                    (progn
                      (finish 'output-limit nil "output-limit")
                      (che-execution-cancel record "output limit exceeded"))
                  (setq timer
                        (run-at-time
                         (che-verification-step-timeout-seconds step) nil
                         (lambda ()
                           (unless done
                             (finish 'timed-out nil "timeout")
                             (che-execution-cancel
                              record "verification timeout"))))))
                (list :cancel
                      (lambda ()
                        (unless done
                          (finish 'cancelled nil "cancelled")
                          (che-execution-cancel
                           record "verification cancelled")))))
            (error
             (finish 'blocked nil (error-message-string err))
             nil)))))))

(defun che-code-verify--normalize-step-result (step raw preflight)
  "Turn executor RAW output for STEP into a typed result."
  (let* ((raw-status (plist-get raw :status))
         (status (pcase raw-status
                   ('passed 'passed)
                   ('cancelled 'cancelled)
                   ('timed-out 'timed-out)
                   ('blocked 'blocked)
                   (_ 'failed)))
         (output (che-code-verify--bounded-output
                  (plist-get raw :output)
                  (che-verification-step-max-output-bytes step)))
         (fingerprint
          (unless (eq status 'passed)
            (che-code-verify-failure-fingerprint
             (che-verification-step-kind step)
             (plist-get raw :exit-code) output))))
    (che-verification-step-result-create
     :id (che-code-verify--new-id "verification-step")
     :step-id (che-verification-step-id step)
     :kind (che-verification-step-kind step)
     :status status
     :started-at (plist-get raw :started-at)
     :ended-at (che-code-verify--now-ms)
     :exit-code (plist-get raw :exit-code)
     :output output :reason (or (plist-get raw :reason)
                                (and (eq raw-status 'output-limit)
                                     "output-limit"))
     :execution-id (plist-get raw :execution-id)
     :fingerprint fingerprint
     :classification (and fingerprint
                          (che-code-verify-classify-failure
                           fingerprint preflight)))))

(defun che-code-verify--overall-status (profile step-results)
  "Return overall status for PROFILE and STEP-RESULTS."
  (if (null (che-verification-profile-steps profile))
      'not-run
    (let ((required
           (seq-filter
            (lambda (result)
              (let ((step-id (che-verification-step-result-step-id result)))
                (seq-some
                 (lambda (step)
                   (and (equal step-id (che-verification-step-id step))
                        (che-verification-step-required-p step)))
                 (che-verification-profile-steps profile))))
            step-results)))
      (cond
       ((seq-some (lambda (item)
                    (eq (che-verification-step-result-status item) 'cancelled))
                  required)
        'cancelled)
       ((seq-some (lambda (item)
                    (eq (che-verification-step-result-status item) 'timed-out))
                  required)
        'timed-out)
       ((seq-some (lambda (item)
                    (eq (che-verification-step-result-status item) 'blocked))
                  required)
        'blocked)
       ((or (< (length required)
               (cl-count-if #'che-verification-step-required-p
                            (che-verification-profile-steps profile)))
            (seq-some (lambda (item)
                        (not (eq (che-verification-step-result-status item)
                                 'passed)))
                      required))
        'failed)
       (t 'passed)))))

(defun che-code-verify--emit (type context payload)
  "Emit verification TYPE using CONTEXT and bounded PAYLOAD."
  (che-event-emit
   type :session-id (plist-get context :session-id)
   :turn-id (plist-get context :turn-id)
   :task-id (plist-get context :task-id)
   :parent-id (plist-get context :parent-id)
   :source 'verification :payload payload))

(defun che-code-verify--result-to-alist (result)
  "Return durable JSON-friendly projection of RESULT."
  `((id . ,(che-code-verify-result-id result))
    (profileId . ,(che-code-verify-result-profile-id result))
    (projectRoot . ,(che-code-verify-result-project-root result))
    (source . ,(symbol-name (che-code-verify-result-source result)))
    (status . ,(symbol-name (che-code-verify-result-status result)))
    (sessionId . ,(che-code-verify-result-session-id result))
    (turnId . ,(che-code-verify-result-turn-id result))
    (taskId . ,(che-code-verify-result-task-id result))
    (parentTaskId . ,(che-code-verify-result-parent-task-id result))
    (repairRound . ,(or (che-code-verify-result-repair-round result) 0))
    (stopReason . ,(che-code-verify-result-stop-reason result))
    (checkpointId . ,(che-code-verify-result-checkpoint-id result))
    (changedFiles . ,(che-code-verify-result-changed-files result))
    (steps .
           ,(mapcar
             (lambda (item)
               `((id . ,(che-verification-step-result-id item))
                 (stepId . ,(che-verification-step-result-step-id item))
                 (kind . ,(symbol-name
                            (che-verification-step-result-kind item)))
                 (status . ,(symbol-name
                              (che-verification-step-result-status item)))
                 (exitCode . ,(che-verification-step-result-exit-code item))
                 (reason . ,(che-verification-step-result-reason item))
                 (output . ,(che-verification-step-result-output item))
                 (executionId .
                              ,(che-verification-step-result-execution-id item))
                 (fingerprint .
                              ,(che-verification-step-result-fingerprint item))
                 (classification .
                                 ,(and
                                   (che-verification-step-result-classification
                                    item)
                                   (symbol-name
                                    (che-verification-step-result-classification
                                     item))))))
             (che-code-verify-result-step-results result)))))

(defun che-code-verify--task-status (status)
  "Map verification STATUS to durable task state."
  (pcase status
    ((or 'passed 'not-run) 'completed)
    ('cancelled 'cancelled)
    (_ 'failed)))

(defun che-code-verify--finish-result (result task callback)
  "Persist RESULT through TASK and invoke CALLBACK."
  (setf (che-code-verify-result-updated-at result) (che-code-verify--now-ms))
  (puthash (che-code-verify-result-id result) result che-code-verify--results)
  (when task
    (che-task-transition
     task (che-code-verify--task-status
           (che-code-verify-result-status result))
     :result (che-code-verify--result-to-alist result)
     :error (unless (memq (che-code-verify-result-status result)
                          '(passed not-run))
              (or (che-code-verify-result-stop-reason result)
                  (symbol-name (che-code-verify-result-status result))))))
  (che-code-verify--emit
   'verification-completed
   (list :session-id (che-code-verify-result-session-id result)
         :turn-id (che-code-verify-result-turn-id result)
         :task-id (che-code-verify-result-task-id result)
         :parent-id (che-code-verify-result-parent-task-id result))
   `((verification_id . ,(che-code-verify-result-id result))
     (status . ,(symbol-name (che-code-verify-result-status result)))
     (step_count . ,(length (che-code-verify-result-step-results result)))
     (repair_round . ,(or (che-code-verify-result-repair-round result) 0))))
  (when callback (funcall callback result))
  result)

(cl-defun che-code-verify-run
    (profile &key session-id turn-id task-id run-id parent-id checkpoint-id
             changed-files preflight-fingerprints on-complete)
  "Run PROFILE asynchronously and invoke ON-COMPLETE with its typed result.

TASK-ID identifies the calling Agent task.  Every verification run owns a
distinct durable task whose parent is TASK-ID, or PARENT-ID when TASK-ID is
absent."
  (che-code-verify-validate-profile profile)
  (let* ((id (che-code-verify--new-id "verification"))
         (verification-task-id id)
         (parent-task-id (or task-id parent-id))
         (context (list :session-id session-id :turn-id turn-id
                        :task-id verification-task-id :run-id run-id
                        :parent-id parent-task-id
                        :project-root
                        (che-verification-profile-project-root profile)))
         (task
          (when (or session-id parent-task-id)
            (che-task-adopt
             :id verification-task-id :parent-id parent-task-id
             :kind 'verification
             :title "Project verification" :status 'queued
             :session-id session-id :source 'verification
             :resources
             (list (list :key
                         (concat "workspace:"
                                 (che-verification-profile-project-root profile))
                         :mode 'read))
             :payload
             `((profileId . ,(che-verification-profile-id profile)))
             :replace t)))
         (result
          (che-code-verify-result-create
           :id id :profile-id (che-verification-profile-id profile)
           :project-root (che-verification-profile-project-root profile)
           :source (che-verification-profile-source profile)
           :status (if (che-verification-profile-steps profile)
                       'failed 'not-run)
           :step-results nil :preflight-fingerprints preflight-fingerprints
           :repair-round 0 :session-id session-id :turn-id turn-id
           :task-id verification-task-id :parent-task-id parent-task-id
           :checkpoint-id checkpoint-id
           :changed-files changed-files :created-at (che-code-verify--now-ms)))
         (steps (copy-sequence (che-verification-profile-steps profile)))
         results
         active)
    (when task (che-task-transition task 'running))
    (puthash id result che-code-verify--results)
    (cl-labels
        ((next
          ()
          (if-let ((step (pop steps)))
              (progn
                (che-code-verify--emit
                 'verification-step-started context
                 `((verification_id . ,id)
                   (step_id . ,(che-verification-step-id step))
                   (kind . ,(symbol-name (che-verification-step-kind step)))))
                (setq
                 active
                 (funcall
                  che-code-verify-executor step context
                  (lambda (raw)
                    (let ((item
                           (che-code-verify--normalize-step-result
                            step raw preflight-fingerprints)))
                      (setq results (append results (list item)))
                      (che-code-verify--emit
                       'verification-step-completed context
                       `((verification_id . ,id)
                         (step_id . ,(che-verification-step-id step))
                         (status . ,(symbol-name
                                     (che-verification-step-result-status
                                      item)))
                         (execution_id .
                                       ,(che-verification-step-result-execution-id
                                         item))))
                      (next))))))
            (setf (che-code-verify-result-step-results result) results
                  (che-code-verify-result-status result)
                  (che-code-verify--overall-status profile results))
            (che-code-verify--finish-result result task on-complete))))
      (if steps
          (next)
        (che-code-verify--finish-result result task on-complete)))
    (list :result result
          :cancel
          (lambda ()
            (when-let ((cancel (plist-get active :cancel)))
              (funcall cancel))))))

(defun che-code-verify-run-sync (profile &optional context)
  "Run PROFILE to completion for batch commands and tests."
  (let (result)
    (apply #'che-code-verify-run
           profile
           (append context (list :on-complete (lambda (value)
                                                (setq result value)))))
    (let ((deadline
           (+ (float-time)
              5
              (apply #'+ 0
                     (mapcar #'che-verification-step-timeout-seconds
                             (che-verification-profile-steps profile))))))
      (while (and (null result) (< (float-time) deadline))
        (accept-process-output nil 0.05)))
    (or result (error "Verification did not finish within its total budget"))))

(defun che-code-verify--failure-fingerprints (result)
  "Return sorted failure fingerprints from RESULT."
  (sort
   (delq nil
         (mapcar #'che-verification-step-result-fingerprint
                 (che-code-verify-result-step-results result)))
   #'string<))

(defun che-code-verify-feedback (result)
  "Return bounded, factual repair feedback for RESULT."
  (mapconcat
   (lambda (item)
     (format "%s (%s, exit %s): %s\n%s"
             (che-verification-step-result-kind item)
             (che-verification-step-result-status item)
             (or (che-verification-step-result-exit-code item) "n/a")
             (or (che-verification-step-result-reason item) "failed")
             (or (che-verification-step-result-output item) "")))
   (seq-filter
    (lambda (item)
      (not (eq (che-verification-step-result-status item) 'passed)))
    (che-code-verify-result-step-results result))
   "\n\n"))

(defun che-code-verify--allowed-repair-p (changed allowed)
  "Return non-nil when every CHANGED path is explicitly ALLOWED."
  (and changed
       (cl-every
        (lambda (path)
          (member (directory-file-name path)
                  (mapcar #'directory-file-name allowed)))
        changed)))

(cl-defun che-code-verify-run-with-repair
    (profile repair-function
             &key allowed-paths rollback-function session-id turn-id task-id
             parent-id checkpoint-id changed-files preflight-fingerprints
             on-complete)
  "Run PROFILE and bounded REPAIR-FUNCTION retries.

REPAIR-FUNCTION receives feedback, one-based round and a completion callback.
Its callback must return :changed-files and :diff-digest.  Unowned changes call
ROLLBACK-FUNCTION and make the result blocked."
  (let ((round 0)
        (limit (che-verification-profile-repair-limit profile))
        previous-failures
        previous-diff
        run
        finish)
    (setq
     finish
     (lambda (result &optional reason status)
       (when reason
         (setf (che-code-verify-result-stop-reason result) reason))
       (when status
         (setf (che-code-verify-result-status result) status))
       (setf (che-code-verify-result-repair-round result) round)
       (che-code-verify--emit
        'repair-stopped
        (list :session-id session-id :turn-id turn-id
              :task-id (che-code-verify-result-task-id result)
              :parent-id (che-code-verify-result-parent-task-id result))
        `((verification_id . ,(che-code-verify-result-id result))
          (round . ,round) (reason . ,reason)
          (status . ,(symbol-name (che-code-verify-result-status result)))))
       (when on-complete (funcall on-complete result))))
    (setq
     run
     (lambda (active-profile)
       (che-code-verify-run
        active-profile :session-id session-id :turn-id turn-id
        :task-id task-id :parent-id parent-id :checkpoint-id checkpoint-id
        :changed-files changed-files
        :preflight-fingerprints preflight-fingerprints
        :on-complete
        (lambda (result)
          (let ((failures (che-code-verify--failure-fingerprints result)))
            (cond
             ((eq (che-code-verify-result-status result) 'passed)
              (funcall finish result))
             ((not (eq (che-code-verify-result-status result) 'failed))
              (funcall finish result))
             ((and previous-failures (equal failures previous-failures))
              (funcall finish result "unchanged-failure" 'failed))
             ((>= round limit)
              (funcall finish result "repair-budget-exhausted" 'failed))
             (t
              (setq previous-failures failures)
              (cl-incf round)
              (che-code-verify--emit
               'repair-started
               (list :session-id session-id :turn-id turn-id
                     :task-id (che-code-verify-result-task-id result)
                     :parent-id
                     (che-code-verify-result-parent-task-id result))
               `((verification_id . ,(che-code-verify-result-id result))
                 (round . ,round)))
              (funcall
               repair-function (che-code-verify-feedback result) round
               (lambda (repair)
                 (let ((changed (plist-get repair :changed-files))
                       (digest (plist-get repair :diff-digest)))
                   (cond
                    ((not (che-code-verify--allowed-repair-p
                           changed allowed-paths))
                     (when rollback-function (funcall rollback-function))
                     (funcall finish result
                              "repair-outside-allowed-paths" 'blocked))
                    ((or (null digest) (equal digest previous-diff))
                     (funcall finish result
                              "repair-produced-no-new-diff" 'failed))
                    (t
                     (setq previous-diff digest)
                     (let* ((failed-ids
                             (mapcar
                              #'che-verification-step-result-step-id
                              (seq-remove
                               (lambda (item)
                                 (eq (che-verification-step-result-status item)
                                     'passed))
                               (che-code-verify-result-step-results result))))
                            (rerun
                             (seq-filter
                              (lambda (step)
                                (or (che-verification-step-required-p step)
                                    (member (che-verification-step-id step)
                                            failed-ids)))
                              (che-verification-profile-steps profile))))
                       (funcall
                        run
                        (che-verification-profile-create
                         :id (che-verification-profile-id profile)
                         :project-root
                         (che-verification-profile-project-root profile)
                         :source (che-verification-profile-source profile)
                         :steps rerun :repair-limit limit)))))))))))))))
    (funcall run profile)))

(defun che-code-verify--symbol (value)
  "Return VALUE as a symbol when possible."
  (cond ((symbolp value) value)
        ((stringp value) (intern value))
        (t nil)))

(defun che-code-verify--result-from-task (task)
  "Rebuild a typed verification projection from durable TASK."
  (when-let* ((data (che-task-result task))
              (id (alist-get 'id data)))
    (che-code-verify--validate-object-fields
     data che-code-verify--result-fields che-code-verify--result-fields
     "Durable verification result")
    (dolist (item (alist-get 'steps data))
      (che-code-verify--validate-object-fields
       item che-code-verify--result-step-fields
       che-code-verify--result-step-fields "Durable verification step result"))
    (let ((result
           (che-code-verify-result-create
            :id id :profile-id (alist-get 'profileId data)
            :project-root (alist-get 'projectRoot data)
            :source (che-code-verify--symbol (alist-get 'source data))
            :status (che-code-verify--symbol (alist-get 'status data))
            :repair-round (or (alist-get 'repairRound data) 0)
            :stop-reason (alist-get 'stopReason data)
            :checkpoint-id (alist-get 'checkpointId data)
            :changed-files (alist-get 'changedFiles data)
            :session-id (or (alist-get 'sessionId data)
                            (che-task-session-id task))
            :turn-id (alist-get 'turnId data)
            :task-id (or (alist-get 'taskId data) (che-task-id task))
            :parent-task-id (or (alist-get 'parentTaskId data)
                                (che-task-parent-id task))
            :created-at 0 :updated-at 0
            :step-results
            (mapcar
             (lambda (item)
               (che-verification-step-result-create
                :id (alist-get 'id item)
                :step-id (alist-get 'stepId item)
                :kind (che-code-verify--symbol (alist-get 'kind item))
                :status (che-code-verify--symbol (alist-get 'status item))
                :exit-code (alist-get 'exitCode item)
                :reason (alist-get 'reason item)
                :output (alist-get 'output item)
                :execution-id (alist-get 'executionId item)
                :fingerprint (alist-get 'fingerprint item)
                :classification
                (che-code-verify--symbol (alist-get 'classification item))))
             (alist-get 'steps data)))))
      (puthash id result che-code-verify--results)
      result)))

(defun che-code-verify-get (id)
  "Return verification result ID from cache or durable task state."
  (or (gethash id che-code-verify--results)
      (when-let* ((task (che-task-get id)))
        (che-code-verify--result-from-task task))
      (seq-some
       (lambda (task)
         (when (eq (che-task-kind task) 'verification)
           (let ((result (che-code-verify--result-from-task task)))
             (and result (equal id (che-code-verify-result-id result))
                  result))))
       (che-task-list))))

(defun che-code-verify-list ()
  "Return cached and durable results in deterministic creation order."
  (dolist (task (che-task-list))
    (when (and (eq (che-task-kind task) 'verification)
               (che-task-result task))
      (che-code-verify--result-from-task task)))
  (let (results)
    (maphash (lambda (_id result) (push result results))
             che-code-verify--results)
    (sort results
          (lambda (left right)
            (< (che-code-verify-result-created-at left)
               (che-code-verify-result-created-at right))))))

(defun che-code-verify-latest-for-session (session-id &optional turn-id)
  "Return the newest live verification for SESSION-ID and optional TURN-ID.

This lookup is used while completing an agent turn, so it deliberately avoids
loading durable tasks from disk.  Restart-safe inspection remains available
through `che-code-verify-get' and `che-code-verify-list'."
  (let (matches)
    (maphash
     (lambda (_id result)
       (when (and (equal session-id
                         (che-code-verify-result-session-id result))
                  (or (null turn-id)
                      (equal turn-id
                             (che-code-verify-result-turn-id result))))
         (push result matches)))
     che-code-verify--results)
    (car
     (sort matches
           (lambda (left right)
             (> (che-code-verify-result-created-at left)
                (che-code-verify-result-created-at right)))))))

(defun che-code-verify--context-owned-p
    (context session-id &optional task-id)
  "Return non-nil when CONTEXT belongs to SESSION-ID and optional TASK-ID."
  (and context
       (equal session-id (plist-get context :session-id))
       (or (null task-id)
           (equal task-id (plist-get context :task-id)))))

(defun che-code-verify-profile-owned-p (profile-id session-id &optional task-id)
  "Return non-nil when PROFILE-ID belongs to SESSION-ID and optional TASK-ID."
  (che-code-verify--context-owned-p
   (gethash profile-id che-code-verify--profile-contexts)
   session-id task-id))

(defun che-code-verify-latest-profile-for-context
    (session-id &optional task-id)
  "Return the newest live profile owned by SESSION-ID and optional TASK-ID."
  (let (matches)
    (maphash
     (lambda (id context)
       (when (che-code-verify--context-owned-p context session-id task-id)
         (when-let* ((profile (gethash id che-code-verify--profiles)))
           (push (cons profile (or (plist-get context :created-at) 0))
                 matches))))
     che-code-verify--profile-contexts)
    (caar (sort matches (lambda (left right) (> (cdr left) (cdr right)))))))

(defun che-code-verify-result-owned-p (result session-id &optional task-id)
  "Return non-nil when RESULT belongs to SESSION-ID and optional Agent TASK-ID."
  (and result
       (equal session-id (che-code-verify-result-session-id result))
       (or (null task-id)
           (equal task-id
                  (che-code-verify-result-parent-task-id result)))))

(defun che-code-verify-latest-result-for-context
    (session-id &optional task-id)
  "Return the newest live result owned by SESSION-ID and optional Agent TASK-ID."
  (let (matches)
    (maphash
     (lambda (_id result)
       (when (che-code-verify-result-owned-p result session-id task-id)
         (push result matches)))
     che-code-verify--results)
    (car
     (sort matches
           (lambda (left right)
             (> (or (che-code-verify-result-created-at left) 0)
                (or (che-code-verify-result-created-at right) 0)))))))

(defun che-code-verify-summary (result)
  "Return final-response facts projected only from RESULT evidence."
  (let* ((steps (che-code-verify-result-step-results result))
         (passed (cl-count 'passed steps
                           :key #'che-verification-step-result-status)))
    (format "Verification: %s (%d/%d steps passed)%s"
            (che-code-verify-result-status result) passed (length steps)
            (if-let ((reason (che-code-verify-result-stop-reason result)))
                (format "; %s" reason)
              ""))))

(defun che-code-verify-get-profile (id)
  "Return cached verification profile ID, or nil."
  (gethash id che-code-verify--profiles))

(defun che-code-verify-result-data (result)
  "Return the durable public data projection for RESULT."
  (che-code-verify--result-to-alist result))

(defun che-code-verify-profile-to-alist (profile)
  "Return JSON-friendly PROFILE data for tools and diagnostics."
  `((id . ,(che-verification-profile-id profile))
    (projectRoot . ,(che-verification-profile-project-root profile))
    (source . ,(symbol-name (che-verification-profile-source profile)))
    (repairLimit . ,(che-verification-profile-repair-limit profile))
    (steps .
           ,(mapcar
             (lambda (step)
               `((id . ,(che-verification-step-id step))
                 (kind . ,(symbol-name (che-verification-step-kind step)))
                 (argv . ,(che-verification-step-argv step))
                 (directory . ,(che-verification-step-directory step))
                 (timeoutSeconds .
                                 ,(che-verification-step-timeout-seconds step))
                 (maxOutputBytes .
                                 ,(che-verification-step-max-output-bytes step))
                 (required . ,(and (che-verification-step-required-p step) t))))
             (che-verification-profile-steps profile)))))

(provide 'che-code-verify)
;;; che-code-verify.el ends here
