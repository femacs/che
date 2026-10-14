;;; che-coding-eval.el --- Isolated coding task evaluations -*- lexical-binding: t; -*-

;;; Commentary:

;; Versioned coding tasks run in disposable workspaces.  Executors are
;; asynchronous; deterministic judges never call a model.

;;; Code:

(require 'cl-lib)
(require 'json)
(require 'seq)
(require 'subr-x)
(require 'che-eval)
(require 'che-llm)
(require 'che-session)
(require 'che-agent)
(require 'che-approval-guard)
(require 'che-code)
(require 'che-code-verify)
(require 'che-model-capabilities)
(require 'che-timer)

(defconst che-coding-eval-schema-version 1)

(defconst che-coding-eval-fixture-generator-schema-version 1)

(defconst che-coding-eval-campaign-schema-version 3)

(defconst che-coding-eval--source-root
  (let ((module (or load-file-name buffer-file-name)))
    (and module (expand-file-name "../../" (file-name-directory module))))
  "Source checkout root when this module was loaded from one.")

(defconst che-coding-eval--indexed-source-pattern
  (concat
   "\\.\\(?:el\\|py\\|js\\|mjs\\|cjs\\|ts\\|tsx\\|mts\\|cts"
   "\\|go\\|rs\\|zig\\|clj\\|cljc\\|cljs\\|java\\|c\\|h"
   "\\|cc\\|cpp\\|cxx\\|hh\\|hpp\\|hxx\\|sql\\)\\'")
  "Source extensions used by the fixed coding Eval corpus.")

(defconst che-coding-eval--tool-version-probes
  '(("cargo" "--version")
    ("clang" "--version")
    ("clang++" "--version")
    ("emacs" "--version")
    ("go" "version")
    ("java" "-version")
    ("javac" "-version")
    ("clojure" "--version")
    ("node" "--version")
    ("python3" "--version")
    ("sh" "-c" "printf 'shell=%s' \"${BASH_VERSION:-POSIX}\"")
    ("sqlite3" "--version")
    ("tsc" "--version")
    ("zig" "version"))
  "Bounded version commands accepted in campaign toolchain evidence.")

(defcustom che-coding-eval-workspace-directory
  (expand-file-name "coding-eval/" temporary-file-directory)
  "Parent directory for disposable coding evaluation workspaces."
  :type 'directory :group 'chat)

(defcustom che-coding-eval-clean-workspaces t
  "Whether terminal coding evaluations remove their workspaces."
  :type 'boolean :group 'chat)

(defcustom che-coding-eval-max-fixture-files 12000
  "Maximum number of files accepted in one evaluation fixture."
  :type 'integer :group 'chat)

(defcustom che-coding-eval-max-fixture-bytes (* 10 1024 1024)
  "Maximum aggregate bytes accepted in one evaluation fixture."
  :type 'integer :group 'chat)

(defcustom che-coding-eval-max-command-output-bytes (* 64 1024)
  "Maximum command-judge output retained in a result check."
  :type 'integer :group 'chat)

(defcustom che-coding-eval-max-tool-error-records 20
  "Maximum structured tool error records retained by one evaluation.

The total error count remains exact when this limit is exceeded."
  :type 'integer :group 'chat)

(defcustom che-coding-eval-max-tool-error-summary-chars 240
  "Maximum characters retained from one evaluation tool error summary."
  :type 'integer :group 'chat)

(defcustom che-coding-eval-max-tool-call-summary-records 20
  "Maximum distinct tool names retained in one evaluation summary.

The total call count remains exact when this limit is exceeded.  Summaries
contain only bounded tool names and counts, never arguments or results."
  :type 'integer :group 'chat)

(defcustom che-coding-eval-max-plan-evidence-records 20
  "Maximum evidence identifiers retained for one final work-plan item."
  :type 'integer :group 'chat)

(defcustom che-coding-eval-max-plan-diagnostic-chars 240
  "Maximum characters retained from one final work-plan diagnostic value."
  :type 'integer :group 'chat)

(defcustom che-coding-eval-tool-version-timeout-seconds 5
  "Maximum seconds allowed for one campaign tool version probe."
  :type 'number :group 'chat)

(defcustom che-coding-eval-approval-mode 'guarded
  "Approval mode used by the built-in live Agent executor."
  :type '(choice (const manual) (const guarded) (const dangerous))
  :group 'chat)

(defcustom che-coding-eval-campaign-directory
  (expand-file-name "coding-campaigns/" che-eval-directory)
  "Parent directory for isolated live coding evaluation campaigns."
  :type 'directory :group 'chat)

(defcustom che-coding-eval-default-manifest
  (let* ((candidate (and che-coding-eval--source-root
                         (expand-file-name
                          "tests/fixtures/coding-eval/manifest.json"
                          che-coding-eval--source-root))))
    (and candidate (file-exists-p candidate) candidate))
  "Default coding evaluation manifest for development checkouts."
  :type '(choice (const nil) file) :group 'chat)

(cl-defstruct (che-coding-eval-task
               (:constructor che-coding-eval-task-create-record))
  id revision category language description fixture-id
  fixture-directory prompt allowed-paths generated-paths timeout-seconds judges tags
  required-executables fixture-generator fixture-generator-digest)

(cl-defstruct (che-coding-eval-executor-handle
               (:constructor che-coding-eval-executor-handle-create))
  cancel snapshot)

(cl-defstruct (che-coding-eval-run-state
               (:constructor che-coding-eval-run-state-create-record))
  task fixture-digest fixture-revision workspace workspace-id baseline
  fixture-file-count fixture-indexed-file-count
  started-at setup-duration-ms agent-duration-ms judge-started-at
  judge-duration-ms answer metadata
  changed-files generated-files out-of-scope-files checks executor-handle
  termination-status process timer on-complete cleanup-p result-directory
  result-metadata done-p)

(cl-defstruct (che-coding-eval-suite-state
               (:constructor che-coding-eval-suite-state-create-record))
  pending current results executor on-result on-complete cleanup-p
  result-directory result-metadata campaign-directory cancelled-p)

(defun che-coding-eval--json-value (object key)
  "Return KEY from JSON alist OBJECT."
  (alist-get key object))

(defconst che-coding-eval--task-json-fields
  '(id revision category language description fixtureId fixture prompt
    allowedPaths generatedPaths timeoutSeconds judges tags fixtureGenerator)
  "The complete field vocabulary of one coding evaluation task.")

(defun che-coding-eval--validate-task-json-fields (data)
  "Return task DATA after rejecting unknown or duplicate fields."
  (let ((seen (make-hash-table :test 'eq)))
    (dolist (entry data)
      (let ((field (car-safe entry)))
        (unless (memq field che-coding-eval--task-json-fields)
          (error "Unknown coding evaluation task field: %s" field))
        (when (gethash field seen)
          (error "Duplicate coding evaluation task field: %s" field))
        (puthash field t seen))))
  data)

(defun che-coding-eval--safe-relative-path-p (path)
  "Return non-nil when PATH is a normalized relative path."
  (and (stringp path)
       (not (string-empty-p path))
       (not (file-name-absolute-p path))
       (not (string-prefix-p "~" path))
       (not (member ".." (split-string path "/" t)))
       (equal path (directory-file-name (file-name-unquote path)))))

(defun che-coding-eval--bounded-tool-error-summary (value)
  "Return a single-line bounded diagnostic summary from VALUE."
  (when (stringp value)
    (let* ((single-line
            (string-trim
             (replace-regexp-in-string "[[:space:]]+" " " value)))
           (limit (max 0 che-coding-eval-max-tool-error-summary-chars)))
      (if (> (length single-line) limit)
          (substring single-line 0 limit)
        single-line))))

(defun che-coding-eval--tool-error-record (event)
  "Return a bounded public error record for Agent EVENT, or nil."
  (let* ((nested (and (eq (plist-get event :type) 'tool-event)
                      (plist-get event :event)))
         (detail (or nested event))
         (type (plist-get detail :type)))
    (when (memq type '(tool-error execution-error))
      (let ((summary
             (che-coding-eval--bounded-tool-error-summary
              (or (plist-get detail :result-summary)
                  (plist-get detail :reason)
                  (plist-get detail :message)))))
        (delq
         nil
         (list
          (cons 'eventType (symbol-name type))
          (when-let* ((step (or (plist-get event :step)
                                (plist-get detail :step))))
            (cons 'step step))
          (when-let* ((index (plist-get detail :index)))
            (cons 'index index))
          (when-let* ((tool (plist-get detail :tool)))
            (cons 'tool (format "%s" tool)))
          (when-let* ((error-type (plist-get detail :error-type)))
            (cons 'errorType (format "%s" error-type)))
          (and summary (not (string-empty-p summary))
               (cons 'summary summary))))))))

(defun che-coding-eval--tool-call-summary (calls)
  "Return bounded deterministic tool-name counts for CALLS.

The result is a plist with :records and :truncated, where :truncated counts
distinct tool names omitted by `che-coding-eval-max-tool-call-summary-records'."
  (let ((counts (make-hash-table :test #'equal))
        names)
    (dolist (call calls)
      (let* ((raw-name (plist-get call :name))
             (name (if raw-name
                       (truncate-string-to-width (format "%s" raw-name) 128)
                     "<unknown>")))
        (puthash name (1+ (gethash name counts 0)) counts)))
    (maphash (lambda (name _count) (push name names)) counts)
    (setq names (sort names #'string<))
    (let* ((limit (max 0 che-coding-eval-max-tool-call-summary-records))
           (retained (if (> (length names) limit)
                         (cl-subseq names 0 limit)
                       names)))
      (list
       :records
       (mapcar (lambda (name)
                 `((tool . ,name) (count . ,(gethash name counts))))
               retained)
       :truncated (max 0 (- (length names) (length retained)))))))

(defun che-coding-eval--runtime-timer-evidence (session-id)
  "Return a bounded public timer projection for SESSION-ID.

The projection retains correlation and delivery facts needed by runtime
acceptance without exposing callback descriptors or timing intent."
  (vconcat
   (mapcar
    (lambda (timer)
      `((timerId . ,(che-runtime-timer-id timer))
        (eventId . ,(che-runtime-timer-event-id timer))
        (ownerTaskId . ,(che-runtime-timer-owner-task-id timer))
        (targetTaskId . ,(che-runtime-timer-target-task-id timer))
        (kind . ,(symbol-name
                  (che-runtime-timer-continuation-kind timer)))
        (status . ,(symbol-name (che-runtime-timer-status timer)))
        (reason . ,(and (che-runtime-timer-reason timer)
                        (symbol-name (che-runtime-timer-reason timer))))
        (dispatchState
         . ,(and (che-runtime-timer-dispatch-state timer)
                 (symbol-name
                  (che-runtime-timer-dispatch-state timer))))
        (dispatchAttempts
         . ,(or (che-runtime-timer-dispatch-attempts timer) 0))
        (latenessMs . ,(or (che-runtime-timer-lateness-ms timer) 0))
        (deliveredEventIds
         . ,(vconcat
             (reverse
              (copy-sequence
               (or (che-runtime-timer-delivered-event-ids timer) nil)))))))
    (sort (copy-sequence (che-timer-list session-id))
          (lambda (left right)
            (string< (che-runtime-timer-id left)
                     (che-runtime-timer-id right)))))))

(defun che-coding-eval--bounded-plan-diagnostic (value)
  "Return bounded single-line diagnostic text for work-plan VALUE."
  (when value
    (let* ((single-line
            (string-trim
             (replace-regexp-in-string
              "[[:space:]]+" " " (format "%s" value))))
           (limit (max 0 che-coding-eval-max-plan-diagnostic-chars)))
      (if (> (length single-line) limit)
          (substring single-line 0 limit)
        single-line))))

(defun che-coding-eval--work-plan-final-state (session)
  "Return a bounded diagnostic projection of SESSION's selected work plan."
  (when-let* ((plan (che-work-plan-current session)))
    `((id . ,(che-work-plan-id plan))
      (revision . ,(che-work-plan-revision plan))
      (status . ,(symbol-name (che-work-plan-status plan)))
      (itemCount . ,(length (che-work-plan-items plan)))
      (items .
             ,(vconcat
               (mapcar
                (lambda (item)
                  (let* ((evidence (or (che-work-plan-item-evidence item) nil))
                         (limit (max 0 che-coding-eval-max-plan-evidence-records))
                         (retained (seq-take evidence limit)))
                    `((id . ,(che-work-plan-item-id item))
                      (order . ,(che-work-plan-item-order item))
                      (status . ,(symbol-name
                                  (che-work-plan-item-status item)))
                      (evidenceCount . ,(length evidence))
                      (evidenceIds .
                                   ,(vconcat
                                     (mapcar
                                      #'che-coding-eval--bounded-plan-diagnostic
                                      retained)))
                      (evidenceIdsTruncated .
                                            ,(max 0
                                                  (- (length evidence)
                                                     (length retained))))
                      (blockerReason .
                                     ,(che-coding-eval--bounded-plan-diagnostic
                                       (che-work-plan-item-blocker-reason
                                        item))))))
                (che-work-plan-items plan)))))))

(defun che-coding-eval--verification-command-digest (commands)
  "Return a stable SHA-256 digest for argv-list COMMANDS."
  (secure-hash
   'sha256
   (encode-coding-string (prin1-to-string commands) 'utf-8)))

(defun che-coding-eval--install-verification-contract
    (session task-id project-root commands)
  "Install COMMANDS when the evaluated implementation supports the contract.

Historical implementations predate the runtime verification contract.  The
current harness must preserve that product boundary instead of loading current
guard behavior into a frozen baseline."
  (when (and commands
             (fboundp 'che-approval-guard-set-verification-contract))
    (che-approval-guard-set-verification-contract
     session task-id project-root commands "evaluation")))

(defun che-coding-eval--verification-profile-evidence
    (session-id task-id contract-commands)
  "Return bounded verification-profile evidence for SESSION-ID and TASK-ID.

CONTRACT-COMMANDS is compared with the resolved profile in exact argv order.
The projection retains counts and digests, never raw command arguments.
Historical implementations without context-indexed profiles return nil."
  (when-let* ((_supported
               (fboundp 'che-code-verify-latest-profile-for-context))
              (profile
               (che-code-verify-latest-profile-for-context session-id task-id)))
    (let* ((profile-commands
            (mapcar
             (lambda (step)
               (copy-sequence (che-verification-step-argv step)))
             (che-verification-profile-steps profile)))
           (source (che-verification-profile-source profile))
           (contract-digest
            (che-coding-eval--verification-command-digest
             contract-commands))
           (profile-digest
            (che-coding-eval--verification-command-digest
             profile-commands)))
      `((profileId . ,(che-verification-profile-id profile))
        (source . ,(symbol-name source))
        (stepCount . ,(length profile-commands))
        (contractCommandCount . ,(length contract-commands))
        (contractDigest . ,contract-digest)
        (profileDigest . ,profile-digest)
        (exactContractMatch .
                            ,(if (and contract-commands
                                      (eq source 'runtime-contract)
                                      (equal profile-commands
                                             contract-commands))
                                 t
                               :json-false))))))

(defun che-coding-eval--read-generator (relative manifest-directory)
  "Read and validate generator RELATIVE to MANIFEST-DIRECTORY."
  (when relative
    (unless (che-coding-eval--safe-relative-path-p relative)
      (error "Coding evaluation fixture generator path is unsafe"))
    (let* ((root (file-name-as-directory (file-truename manifest-directory)))
           (file (expand-file-name relative root)))
      (unless (and (file-regular-p file)
                   (not (file-symlink-p file))
                   (string-prefix-p root (file-truename file)))
        (error "Coding evaluation fixture generator does not exist: %s"
               relative))
      (let* ((json-object-type 'alist)
             (json-array-type 'list)
             (json-key-type 'symbol)
             (generator (json-read-file file)))
        (che-coding-eval--validate-generator generator)
        (cons generator (che-coding-eval--file-digest file))))))

(defun che-coding-eval--validate-generator (generator)
  "Validate deterministic fixture GENERATOR and return it."
  (let ((version (alist-get 'schemaVersion generator))
        (kind (alist-get 'kind generator))
        (count (alist-get 'generatedFiles generator))
        (path-template (alist-get 'pathTemplate generator))
        (content-template (alist-get 'contentTemplate generator))
        (bucket-size (or (alist-get 'bucketSize generator) 100)))
    (unless (= (or version 0)
               che-coding-eval-fixture-generator-schema-version)
      (error "Unsupported coding evaluation fixture generator schema"))
    (unless (equal kind "source-tree")
      (error "Unsupported coding evaluation fixture generator kind: %s" kind))
    (unless (and (integerp count) (> count 0)
                 (<= count che-coding-eval-max-fixture-files))
      (error "Coding evaluation generated file count is invalid"))
    (unless (and (integerp bucket-size) (> bucket-size 0))
      (error "Coding evaluation generator bucket size is invalid"))
    (unless (and (stringp path-template)
                 (string-match-p (regexp-quote "{{index}}") path-template))
      (error "Coding evaluation generator path requires {{index}}"))
    (unless (and (stringp content-template)
                 (<= (string-bytes content-template) 4096))
      (error "Coding evaluation generator content is invalid"))
    generator))

(defun che-coding-eval--render-generator-template
    (template index bucket-size)
  "Render TEMPLATE for INDEX grouped by BUCKET-SIZE."
  (let ((rendered
         (replace-regexp-in-string
          (regexp-quote "{{index}}") (number-to-string index)
          template t t)))
    (replace-regexp-in-string
     (regexp-quote "{{bucket}}")
     (number-to-string (/ index bucket-size)) rendered t t)))

(defun che-coding-eval--materialize-generator (task workspace)
  "Materialize TASK's deterministic fixture generator in WORKSPACE."
  (when-let* ((generator (che-coding-eval-task-fixture-generator task)))
    (let ((count (alist-get 'generatedFiles generator))
          (path-template (alist-get 'pathTemplate generator))
          (content-template (alist-get 'contentTemplate generator))
          (bucket-size (or (alist-get 'bucketSize generator) 100)))
      (dotimes (index count)
        (let* ((relative
                (che-coding-eval--render-generator-template
                 path-template index bucket-size))
               (content
                (che-coding-eval--render-generator-template
                 content-template index bucket-size))
               (file (expand-file-name relative workspace)))
          (unless (che-coding-eval--safe-relative-path-p relative)
            (error "Generated fixture path is unsafe: %s" relative))
          (when (file-exists-p file)
            (error "Generated fixture path collides with base fixture: %s"
                   relative))
          (make-directory (file-name-directory file) t)
          (write-region content nil file nil 'silent))))))

(defun che-coding-eval-task-declared-file-count (task)
  "Return the deterministic declared fixture file count for TASK."
  (+ (length (che-coding-eval--fixture-files
              (che-coding-eval-task-fixture-directory task)))
     (or (alist-get 'generatedFiles
                    (che-coding-eval-task-fixture-generator task))
         0)))

(defun che-coding-eval-task-declared-indexed-file-count (task)
  "Return the declared indexed source-file count for TASK."
  (+ (cl-count-if
      (lambda (file)
        (string-match-p che-coding-eval--indexed-source-pattern file))
      (che-coding-eval--fixture-files
       (che-coding-eval-task-fixture-directory task)))
     (let* ((generator (che-coding-eval-task-fixture-generator task))
            (count (or (alist-get 'generatedFiles generator) 0))
            (path-template (alist-get 'pathTemplate generator)))
       (if (and path-template
                (string-match-p che-coding-eval--indexed-source-pattern
                                path-template))
           count
         0))))

(defun che-coding-eval--validate-judge (judge)
  "Validate one task JUDGE and return it."
  (let ((type (che-coding-eval--json-value judge 'type))
        (name (che-coding-eval--json-value judge 'name)))
    (unless (member type '("answer-regexp" "file-regexp"
                           "file-not-regexp" "no-change" "command"))
      (error "Unsupported coding evaluation judge: %s" type))
    (unless (and (stringp name) (not (string-empty-p name)))
      (error "Coding evaluation judge name cannot be empty"))
    (when (member type '("answer-regexp" "file-regexp" "file-not-regexp"))
      (unless (stringp (che-coding-eval--json-value judge 'regexp))
        (error "Judge %s requires regexp" name)))
    (when (member type '("file-regexp" "file-not-regexp"))
      (unless (che-coding-eval--safe-relative-path-p
               (che-coding-eval--json-value judge 'path))
        (error "Judge %s has an unsafe path" name)))
    (when (equal type "command")
      (let ((command (che-coding-eval--json-value judge 'command)))
        (unless (and (listp command) command (seq-every-p #'stringp command))
          (error "Judge %s requires a nonempty argv command" name))))
    judge))

(defun che-coding-eval--validate-task (task)
  "Validate TASK and return it."
  (unless (che-coding-eval-task-p task)
    (error "Not a coding evaluation task"))
  (dolist (field (list (che-coding-eval-task-id task)
                       (che-coding-eval-task-category task)
                       (che-coding-eval-task-language task)
                       (che-coding-eval-task-fixture-id task)
                       (che-coding-eval-task-prompt task)))
    (unless (and (stringp field) (not (string-empty-p field)))
      (error "Coding evaluation task identity fields cannot be empty")))
  (unless (and (integerp (che-coding-eval-task-revision task))
               (> (che-coding-eval-task-revision task) 0))
    (error "Coding evaluation task revision must be positive"))
  (unless (file-directory-p (che-coding-eval-task-fixture-directory task))
    (error "Coding evaluation fixture does not exist: %s"
           (che-coding-eval-task-fixture-directory task)))
  (unless (and (listp (che-coding-eval-task-allowed-paths task))
               (che-coding-eval-task-allowed-paths task)
               (seq-every-p #'che-coding-eval--safe-relative-path-p
                            (che-coding-eval-task-allowed-paths task)))
    (error "Coding evaluation task requires safe allowed paths"))
  (unless (and (listp (che-coding-eval-task-generated-paths task))
               (seq-every-p #'che-coding-eval--safe-relative-path-p
                            (che-coding-eval-task-generated-paths task)))
    (error "Coding evaluation generated paths must be safe relative paths"))
  (when (seq-some
         (lambda (generated)
           (seq-some
            (lambda (allowed)
              (or (che-coding-eval--allowed-path-p generated (list allowed))
                  (che-coding-eval--allowed-path-p allowed (list generated))))
            (che-coding-eval-task-allowed-paths task)))
         (che-coding-eval-task-generated-paths task))
    (error "Coding evaluation generated paths cannot overlap allowed paths"))
  (unless (and (numberp (che-coding-eval-task-timeout-seconds task))
               (> (che-coding-eval-task-timeout-seconds task) 0))
    (error "Coding evaluation task timeout must be positive"))
  (unless (and (listp (che-coding-eval-task-judges task))
               (che-coding-eval-task-judges task))
    (error "Coding evaluation task requires judges"))
  (unless (and (listp (che-coding-eval-task-tags task))
               (seq-every-p #'stringp (che-coding-eval-task-tags task)))
    (error "Coding evaluation task tags must be strings"))
  (unless
      (and
       (listp (che-coding-eval-task-required-executables task))
       (seq-every-p
        (lambda (name)
          (and (stringp name)
               (not (string-empty-p name))
               (not (string-match-p "[/\\\\]" name))))
        (che-coding-eval-task-required-executables task)))
    (error "Coding evaluation required executables must be command names"))
  (when (member "large-repo" (che-coding-eval-task-tags task))
    (unless (>= (che-coding-eval-task-declared-indexed-file-count task) 10000)
      (error "Large-repo coding evaluation fixture requires 10,000 indexed files")))
  (mapc #'che-coding-eval--validate-judge
        (che-coding-eval-task-judges task))
  task)

(defun che-coding-eval--task-from-json
    (data manifest-directory required-executables default-timeout-seconds)
  "Decode task DATA relative to MANIFEST-DIRECTORY."
  (che-coding-eval--validate-task-json-fields data)
  (let ((generator
         (che-coding-eval--read-generator
          (che-coding-eval--json-value data 'fixtureGenerator)
          manifest-directory)))
    (che-coding-eval--validate-task
     (che-coding-eval-task-create-record
    :id (che-coding-eval--json-value data 'id)
    :revision (che-coding-eval--json-value data 'revision)
    :category (che-coding-eval--json-value data 'category)
    :language (che-coding-eval--json-value data 'language)
    :description (che-coding-eval--json-value data 'description)
    :fixture-id (che-coding-eval--json-value data 'fixtureId)
    :fixture-directory
    (expand-file-name (che-coding-eval--json-value data 'fixture)
                      manifest-directory)
    :prompt (che-coding-eval--json-value data 'prompt)
    :allowed-paths (che-coding-eval--json-value data 'allowedPaths)
    :generated-paths (or (che-coding-eval--json-value data 'generatedPaths)
                         nil)
    :timeout-seconds (or (che-coding-eval--json-value data 'timeoutSeconds)
                         default-timeout-seconds)
      :judges (che-coding-eval--json-value data 'judges)
      :tags (or (che-coding-eval--json-value data 'tags) nil)
      :required-executables required-executables
      :fixture-generator (car generator)
      :fixture-generator-digest (cdr generator)))))

(defun che-coding-eval-load-suite (manifest)
  "Load, validate and return tasks from JSON MANIFEST."
  (let* ((json-object-type 'alist)
         (json-array-type 'list)
         (json-key-type 'symbol)
         (data (json-read-file manifest))
         (version (or (alist-get 'schemaVersion data) 0))
         (required-executables
          (or (alist-get 'requiredExecutables data) nil))
         (task-timeout-seconds
          (or (alist-get 'taskTimeoutSeconds data) 120))
         (directory (file-name-directory (expand-file-name manifest)))
         tasks
         (seen (make-hash-table :test 'equal)))
    (unless (= version che-coding-eval-schema-version)
      (error "Unsupported coding evaluation manifest schema: %s" version))
    (unless (and (numberp task-timeout-seconds)
                 (> task-timeout-seconds 0))
      (error "Coding evaluation manifest task timeout must be positive"))
    (dolist (entry (alist-get 'tasks data))
      (let ((task (che-coding-eval--task-from-json
                   entry directory required-executables
                   task-timeout-seconds)))
        (when (gethash (che-coding-eval-task-id task) seen)
          (error "Duplicate coding evaluation task: %s"
                 (che-coding-eval-task-id task)))
        (puthash (che-coding-eval-task-id task) t seen)
        (push task tasks)))
    (unless tasks
      (error "Coding evaluation manifest contains no tasks"))
    (sort tasks (lambda (left right)
                  (string< (che-coding-eval-task-id left)
                           (che-coding-eval-task-id right))))))

(defun che-coding-eval--required-executable-names (tasks)
  "Return the sorted executable dependency union for TASKS."
  (let (names)
    (dolist (task tasks)
      (setq names
            (append (che-coding-eval-task-required-executables task)
                    names))
      (dolist (judge (che-coding-eval-task-judges task))
        (when (equal "command" (alist-get 'type judge))
          (push (car (alist-get 'command judge)) names))))
    (sort (delete-dups names) #'string<)))

(defun che-coding-eval--probe-executable-version (name path)
  "Return bounded version output for executable NAME at PATH."
  (let ((arguments (cdr (assoc name che-coding-eval--tool-version-probes))))
    (unless arguments
      (error "No bounded version probe is registered for executable: %s" name))
    (let ((buffer (generate-new-buffer " *che-tool-version*"))
          process)
      (unwind-protect
          (progn
            (let ((process-connection-type nil))
              (setq process
                    (make-process
                     :name (format "che-tool-version-%s" name)
                     :buffer buffer :stderr nil :noquery t
                     :sentinel #'ignore
                     :command (cons path arguments))))
            (let ((deadline
                   (+ (float-time)
                      che-coding-eval-tool-version-timeout-seconds)))
              (while (and (process-live-p process)
                          (< (float-time) deadline))
                (accept-process-output process 0.05))
              (when (process-live-p process)
                (delete-process process)
                (error "Tool version probe timed out: %s" name)))
            (unless (and (eq (process-status process) 'exit)
                         (zerop (process-exit-status process)))
              (error "Tool version probe failed: %s" name))
            (let* ((raw (with-current-buffer buffer (buffer-string)))
                   (version
                    (string-trim
                     (replace-regexp-in-string "[[:space:]]+" " " raw))))
              (when (string-empty-p version)
                (error "Tool version probe returned no identity: %s" name))
              (substring version 0 (min 512 (length version)))))
        (when (and process (process-live-p process))
          (delete-process process))
        (kill-buffer buffer)))))

(defun che-coding-eval--validate-toolchain (toolchain)
  "Validate and return deterministic TOOLCHAIN evidence."
  (unless (listp toolchain)
    (error "Campaign toolchain must be a list"))
  (let ((names (mapcar (lambda (entry) (alist-get 'name entry)) toolchain))
        seen)
    (dolist (entry toolchain)
      (let ((name (alist-get 'name entry))
            (path (alist-get 'path entry))
            (target (alist-get 'target entry))
            (version (alist-get 'version entry)))
        (unless (and (stringp name) (not (string-empty-p name))
                     (stringp path) (file-name-absolute-p path)
                     (stringp target) (file-name-absolute-p target)
                     (stringp version) (not (string-empty-p version)))
          (error "Campaign toolchain entry is incomplete"))
        (when (member name seen)
          (error "Campaign toolchain contains duplicate executable: %s" name))
        (push name seen)))
    (unless (equal names (sort (copy-sequence names) #'string<))
      (error "Campaign toolchain entries must be sorted by executable name")))
  toolchain)

(defun che-coding-eval-resolve-toolchain (tasks)
  "Resolve versioned executable evidence required by TASKS or fail."
  (let (resolved missing)
    (dolist (name (che-coding-eval--required-executable-names tasks))
      (if-let ((candidate (executable-find name)))
          (let ((path (expand-file-name candidate)))
            (push `((name . ,name)
                    (path . ,path)
                    (target . ,(file-truename path))
                    (version .
                             ,(che-coding-eval--probe-executable-version
                               name path)))
                  resolved))
        (push name missing)))
    (when missing
      (error "Campaign judge executables are unavailable: %s"
             (string-join (nreverse missing) ", ")))
    (che-coding-eval--validate-toolchain (nreverse resolved))))

(defun che-coding-eval-suite-coverage (tasks)
  "Return category and language counts for TASKS."
  (let ((categories (make-hash-table :test 'equal))
        (languages (make-hash-table :test 'equal))
        (tags (make-hash-table :test 'equal)))
    (dolist (task tasks)
      (puthash (che-coding-eval-task-category task)
               (1+ (gethash (che-coding-eval-task-category task)
                            categories 0))
               categories)
      (puthash (che-coding-eval-task-language task)
               (1+ (gethash (che-coding-eval-task-language task)
                            languages 0))
               languages)
      (dolist (tag (che-coding-eval-task-tags task))
        (puthash tag (1+ (gethash tag tags 0)) tags)))
    `((taskCount . ,(length tasks))
      (categories . ,(let (items)
                       (maphash (lambda (key value)
                                  (push (cons key value) items))
                                categories)
                       (sort items (lambda (left right)
                                     (string< (car left) (car right))))))
      (languages . ,(let (items)
                      (maphash (lambda (key value)
                                 (push (cons key value) items))
                               languages)
                      (sort items (lambda (left right)
                                    (string< (car left) (car right))))))
      (tags . ,(let (items)
                 (maphash (lambda (key value)
                            (push (cons key value) items))
                          tags)
                 (sort items (lambda (left right)
                               (string< (car left) (car right)))))))))

(defun che-coding-eval--fixture-files (directory)
  "Return validated regular files below DIRECTORY in stable order."
  (let ((files (directory-files-recursively directory "." nil t nil)))
    (when (> (length files) che-coding-eval-max-fixture-files)
      (error "Coding evaluation fixture has too many files"))
    (dolist (file files)
      (when (file-symlink-p file)
        (error "Coding evaluation fixtures cannot contain symlinks: %s" file)))
    files))

(defun che-coding-eval--snapshot-descend-p (directory)
  "Return non-nil when snapshot traversal may enter DIRECTORY."
  (not (equal ".git" (file-name-nondirectory (directory-file-name directory)))))

(defun che-coding-eval-fixture-digest (directory)
  "Return a stable content digest for fixture DIRECTORY."
  (let ((files (che-coding-eval--fixture-files directory))
        (total 0))
    (with-temp-buffer
      (set-buffer-multibyte nil)
      (dolist (file files)
        (let ((size (file-attribute-size (file-attributes file))))
          (setq total (+ total size))
          (when (> total che-coding-eval-max-fixture-bytes)
            (error "Coding evaluation fixture is too large")))
        (insert (encode-coding-string (file-relative-name file directory)
                                      'utf-8))
        (insert "\0")
        (insert-file-contents-literally file)
        (insert "\0"))
      (secure-hash 'sha256 (current-buffer)))))

(defun che-coding-eval--file-digest (file)
  "Return a stable digest for FILE, including symlink targets."
  (if-let ((target (file-symlink-p file)))
      (secure-hash 'sha256 (concat "symlink:" target))
    (with-temp-buffer
      (set-buffer-multibyte nil)
      (insert-file-contents-literally file)
      (secure-hash 'sha256 (current-buffer)))))

(defun che-coding-eval--snapshot (directory)
  "Return a relative-file digest snapshot of DIRECTORY."
  (let (snapshot)
    (dolist (file (directory-files-recursively
                   directory "." nil #'che-coding-eval--snapshot-descend-p nil))
      (push (cons (file-relative-name file directory)
                  (che-coding-eval--file-digest file))
            snapshot))
    (sort snapshot (lambda (left right) (string< (car left) (car right))))))

(defun che-coding-eval--git (workspace &rest argv)
  "Run Git ARGV in WORKSPACE and return trimmed output or signal."
  (let ((default-directory (file-name-as-directory workspace))
        (process-environment
         (append '("GIT_CONFIG_NOSYSTEM=1" "GIT_TERMINAL_PROMPT=0")
                 process-environment)))
    (with-temp-buffer
      (let ((status (apply #'process-file "git" nil t nil argv)))
        (unless (zerop status)
          (error "Git setup failed (%s): %s" status (string-trim (buffer-string))))
        (string-trim (buffer-string))))))

(defun che-coding-eval--initialize-repository (workspace)
  "Initialize WORKSPACE as a fixed Git baseline and return its revision."
  (che-coding-eval--git workspace "init" "--quiet")
  (che-coding-eval--git workspace "add" "--all")
  (che-coding-eval--git
   workspace "-c" "user.name=che-eval" "-c"
   "user.email=che-eval@invalid" "commit" "--quiet" "-m" "fixture baseline")
  (che-coding-eval--git workspace "rev-parse" "HEAD"))

(defun che-coding-eval--changed-files (before after)
  "Return sorted paths that differ between snapshots BEFORE and AFTER."
  (let ((paths (delete-dups (append (mapcar #'car before)
                                    (mapcar #'car after))))
        changed)
    (dolist (path paths)
      (unless (equal (cdr (assoc path before)) (cdr (assoc path after)))
        (push path changed)))
    (sort changed #'string<)))

(defun che-coding-eval--allowed-path-p (path allowed-paths)
  "Return non-nil when PATH is covered by ALLOWED-PATHS."
  (seq-some
   (lambda (allowed)
     (or (equal path allowed)
         (string-prefix-p (file-name-as-directory allowed) path)))
   allowed-paths))

(defun che-coding-eval--bounded-output (text)
  "Return TEXT bounded for command evidence."
  (if (<= (string-bytes text) che-coding-eval-max-command-output-bytes)
      text
    (truncate-string-to-width text che-coding-eval-max-command-output-bytes
                              nil nil t)))

(defun che-coding-eval--read-judge-file (state judge)
  "Read JUDGE's safe path from STATE."
  (let* ((relative (alist-get 'path judge))
         (root (file-name-as-directory
                (file-truename (che-coding-eval-run-state-workspace state))))
         (file (expand-file-name relative root)))
    (unless (and (string-prefix-p root file)
                 (not (file-symlink-p file)))
      (error "Judge path escaped evaluation workspace"))
    (if (file-regular-p file)
        (let ((resolved (file-truename file)))
          (unless (string-prefix-p root resolved)
            (error "Judge path escaped evaluation workspace"))
          (with-temp-buffer
            (insert-file-contents file nil 0 che-coding-eval-max-fixture-bytes)
            (buffer-string)))
      nil)))

(defun che-coding-eval--sync-judge (state judge)
  "Evaluate non-command JUDGE for STATE and return a check."
  (let* ((type (alist-get 'type judge))
         (name (alist-get 'name judge))
         (regexp (alist-get 'regexp judge)))
    (pcase type
      ("answer-regexp"
       (let ((actual (or (che-coding-eval-run-state-answer state) "")))
         (che-eval-check name (and (stringp actual)
                                    (string-match-p regexp actual))
                          regexp actual)))
      ("file-regexp"
       (let ((actual (che-coding-eval--read-judge-file state judge)))
         (che-eval-check name (and actual (string-match-p regexp actual))
                          regexp actual)))
      ("file-not-regexp"
       (let ((actual (che-coding-eval--read-judge-file state judge)))
         (che-eval-check name (and actual
                                    (not (string-match-p regexp actual)))
                          (concat "not " regexp) actual)))
      ("no-change"
       (let ((actual (che-coding-eval-run-state-changed-files state)))
         (che-eval-check name (null actual) nil actual)))
      (_ (error "Not a synchronous coding evaluation judge: %s" type)))))

(defun che-coding-eval--cancel-timer (state)
  "Cancel STATE's active timeout timer."
  (when (timerp (che-coding-eval-run-state-timer state))
    (cancel-timer (che-coding-eval-run-state-timer state)))
  (setf (che-coding-eval-run-state-timer state) nil))

(defun che-coding-eval--cleanup (state)
  "Clean STATE workspace and return non-nil on success."
  (let ((workspace (che-coding-eval-run-state-workspace state)))
    (condition-case nil
        (progn
          (when (and (che-coding-eval-run-state-cleanup-p state)
                     workspace (file-directory-p workspace))
            (delete-directory workspace t))
          (or (not (che-coding-eval-run-state-cleanup-p state))
              (not (file-exists-p workspace))))
      (error nil))))

(defun che-coding-eval--finish (state status &optional detail)
  "Finish STATE once with STATUS and optional DETAIL."
  (unless (che-coding-eval-run-state-done-p state)
    (setf (che-coding-eval-run-state-done-p state) t)
    (che-coding-eval--cancel-timer state)
    (when-let ((process (che-coding-eval-run-state-process state)))
      (when (process-live-p process)
        (delete-process process)))
    (let* ((cleanup-ok (che-coding-eval--cleanup state))
           (task (che-coding-eval-run-state-task state))
           (finished (funcall che-eval-clock-function))
           (che-eval-directory
            (or (che-coding-eval-run-state-result-directory state)
                che-eval-directory))
           (checks (append
                    (che-coding-eval-run-state-checks state)
                    (list (che-eval-check
                           "workspace-cleanup" cleanup-ok t cleanup-ok detail))))
           (result
            (che-eval-record-result
             :scenario-id (concat "coding/" (che-coding-eval-task-id task))
             :scenario-revision (che-coding-eval-task-revision task)
             :category (concat "coding/"
                               (che-coding-eval-task-category task))
             :fixture-id (che-coding-eval-task-fixture-id task)
             :fixture-digest (che-coding-eval-run-state-fixture-digest state)
             :started-at (che-coding-eval-run-state-started-at state)
             :finished-at finished
             :status status
             :checks checks
             :metadata
             `((taskId . ,(che-coding-eval-task-id task))
               (language . ,(che-coding-eval-task-language task))
               (taskTags . ,(che-coding-eval-task-tags task))
               (fixtureFileCount .
                                 ,(che-coding-eval-run-state-fixture-file-count
                                   state))
               (fixtureIndexedFileCount .
                                        ,(che-coding-eval-run-state-fixture-indexed-file-count
                                          state))
               (fixtureGeneratorDigest .
                                       ,(che-coding-eval-task-fixture-generator-digest
                                         task))
               (fixtureRevision .
                                ,(che-coding-eval-run-state-fixture-revision
                                  state))
               (workspaceId .
                            ,(che-coding-eval-run-state-workspace-id state))
               (phaseDurationMs .
                                ((setup .
                                        ,(che-coding-eval-run-state-setup-duration-ms
                                          state))
                                 (agent .
                                        ,(che-coding-eval-run-state-agent-duration-ms
                                          state))
                                 (judge .
                                        ,(che-coding-eval-run-state-judge-duration-ms
                                          state))))
               (changedFiles . ,(che-coding-eval-run-state-changed-files state))
               (generatedFiles .
                               ,(che-coding-eval-run-state-generated-files
                                 state))
               (outOfScopeFiles .
                                ,(che-coding-eval-run-state-out-of-scope-files
                                  state))
               (timeoutSeconds .
                               ,(che-coding-eval-task-timeout-seconds task))
               (workspaceCleaned . ,cleanup-ok)
               (executor . ,(che-coding-eval-run-state-metadata state))
               ,@(che-coding-eval-run-state-result-metadata state)))))
      (when-let ((callback (che-coding-eval-run-state-on-complete state)))
        (funcall callback result state))
      result)))

(defun che-coding-eval--start-command-judge (state judge remaining)
  "Start command JUDGE for STATE, then continue with REMAINING."
  (let* ((buffer (generate-new-buffer " *che-coding-eval-judge*"))
         (default-directory
          (file-name-as-directory (che-coding-eval-run-state-workspace state)))
         process)
    (condition-case start-error
        (progn
          (setq
           process
           (make-process
            :name (format "che-coding-eval-%s"
                          (che-coding-eval-task-id
                           (che-coding-eval-run-state-task state)))
            :buffer buffer
            :stderr buffer
            :command (alist-get 'command judge)
            :connection-type 'pipe
            :noquery t
            :sentinel
            (lambda (process _event)
              (when (memq (process-status process) '(exit signal))
                (unless (process-get process 'che-coding-eval-timeout)
                  (che-coding-eval--cancel-timer state)
                  (let* ((output-buffer (process-buffer process))
                         (output (if (buffer-live-p output-buffer)
                                     (with-current-buffer output-buffer
                                       (buffer-string))
                                   ""))
                         (exit-code (process-exit-status process))
                         (expected (or (alist-get 'expectedExit judge) 0))
                         (passed (= expected exit-code)))
                    (when (buffer-live-p output-buffer)
                      (kill-buffer output-buffer))
                    (setf (che-coding-eval-run-state-process state) nil
                          (che-coding-eval-run-state-checks state)
                          (append
                           (che-coding-eval-run-state-checks state)
                           (list
                            (che-eval-check
                             (alist-get 'name judge) passed expected
                             `((exitCode . ,exit-code)
                               (command . ,(alist-get 'command judge))
                               (output .
                                       ,(che-coding-eval--bounded-output
                                         output)))))))
                    (che-coding-eval--run-judges state remaining)))))))
          (setf (che-coding-eval-run-state-process state) process
                (che-coding-eval-run-state-timer state)
                (run-at-time
                 (or (alist-get 'timeoutSeconds judge) 30) nil
                 (lambda ()
                   (unless (che-coding-eval-run-state-done-p state)
                     (process-put process 'che-coding-eval-timeout t)
                     (when (process-live-p process) (delete-process process))
                     (let ((output-buffer (process-buffer process)))
                       (when (buffer-live-p output-buffer)
                         (kill-buffer output-buffer)))
                     (setf (che-coding-eval-run-state-process state) nil
                           (che-coding-eval-run-state-checks state)
                           (append
                            (che-coding-eval-run-state-checks state)
                            (list (che-eval-check
                                   (alist-get 'name judge) nil
                                   (or (alist-get 'expectedExit judge) 0)
                                   'timed-out
                                   "Command judge timed out."))))
                     (che-coding-eval--finish
                      state 'timed-out "Command judge timeout"))))))
      (error
       (when (buffer-live-p buffer)
         (kill-buffer buffer))
       (let ((detail
              (format "Command judge could not start: %s"
                      (error-message-string start-error))))
         (setf (che-coding-eval-run-state-process state) nil
               (che-coding-eval-run-state-checks state)
               (append
                (che-coding-eval-run-state-checks state)
                (list (che-eval-check
                       (alist-get 'name judge) nil
                       (or (alist-get 'expectedExit judge) 0)
                       `((status . not-started)
                         (command . ,(alist-get 'command judge)))
                       detail))))
         (che-coding-eval--finish state 'error detail))))))

(defun che-coding-eval--run-judges (state judges)
  "Run JUDGES sequentially for STATE."
  (unless (che-coding-eval-run-state-judge-started-at state)
    (setf (che-coding-eval-run-state-judge-started-at state)
          (funcall che-eval-clock-function)))
  (if (null judges)
      (progn
        (setf (che-coding-eval-run-state-judge-duration-ms state)
              (max 0 (- (funcall che-eval-clock-function)
                        (che-coding-eval-run-state-judge-started-at state))))
        (che-coding-eval--finish
         state
         (if (seq-every-p #'che-eval-check-passed
                          (che-coding-eval-run-state-checks state))
             'passed
           'failed)))
    (let ((judge (car judges)))
      (if (equal (alist-get 'type judge) "command")
          (che-coding-eval--start-command-judge state judge (cdr judges))
        (setf (che-coding-eval-run-state-checks state)
              (append (che-coding-eval-run-state-checks state)
                      (list (che-coding-eval--sync-judge state judge))))
        (che-coding-eval--run-judges state (cdr judges))))))

(defun che-coding-eval--executor-finished (state status answer metadata)
  "Handle executor STATUS, ANSWER and METADATA for STATE."
  (unless (che-coding-eval-run-state-done-p state)
    (che-coding-eval--cancel-timer state)
    (unless (che-coding-eval-run-state-termination-status state)
      (setf (che-coding-eval-run-state-answer state) answer
            (che-coding-eval-run-state-metadata state) metadata
            (che-coding-eval-run-state-agent-duration-ms state)
            (max 0 (- (funcall che-eval-clock-function)
                      (che-coding-eval-run-state-started-at state)
                      (or (che-coding-eval-run-state-setup-duration-ms state)
                          0))))
      (condition-case post-error
        (let* ((task (che-coding-eval-run-state-task state))
               (changed
                (che-coding-eval--changed-files
                 (che-coding-eval-run-state-baseline state)
                 (che-coding-eval--snapshot
                  (che-coding-eval-run-state-workspace state))))
               (generated
                (seq-filter
                 (lambda (path)
                   (che-coding-eval--allowed-path-p
                    path (che-coding-eval-task-generated-paths task)))
                 changed))
               (source-changed
                (seq-remove (lambda (path) (member path generated)) changed))
               (out-of-scope
                (seq-remove
                 (lambda (path)
                   (che-coding-eval--allowed-path-p
                    path (che-coding-eval-task-allowed-paths task)))
                 source-changed)))
          (setf (che-coding-eval-run-state-changed-files state) source-changed
                (che-coding-eval-run-state-generated-files state) generated
                (che-coding-eval-run-state-out-of-scope-files state) out-of-scope
                (che-coding-eval-run-state-checks state)
                (list
                 (che-eval-check "executor-status" (eq status 'completed)
                                  'completed status)
                 (che-eval-check "allowed-paths" (null out-of-scope)
                                  nil out-of-scope)))
          (cond
           ((eq status 'cancelled)
            (che-coding-eval--finish state 'cancelled))
           ((not (eq status 'completed))
            (che-coding-eval--finish state 'error))
           (out-of-scope
            (che-coding-eval--finish state 'failed
                                      "Executor changed out-of-scope files"))
           (t
            (che-coding-eval--run-judges
             state (che-coding-eval-task-judges task)))))
      (error
       (unless (che-coding-eval-run-state-done-p state)
         (let ((detail
                (format "Evaluation post-processing failed: %s"
                        (error-message-string post-error))))
           (setf (che-coding-eval-run-state-checks state)
                 (append
                  (che-coding-eval-run-state-checks state)
                  (list (che-eval-check
                         "evaluator-post-processing" nil 'completed 'error
                         detail))))
           (che-coding-eval--finish state 'error detail))))))))

(defun che-coding-eval--capture-executor-snapshot (state)
  "Freeze in-flight executor evidence into STATE before termination."
  (when-let* ((handle (che-coding-eval-run-state-executor-handle state))
              (snapshot (che-coding-eval-executor-handle-snapshot handle)))
    (condition-case snapshot-error
        (let ((value (funcall snapshot)))
          (unless (and (listp value) (plist-member value :metadata))
            (error "Executor snapshot must contain :metadata"))
          (when (plist-member value :answer)
            (setf (che-coding-eval-run-state-answer state)
                  (plist-get value :answer)))
          (setf (che-coding-eval-run-state-metadata state)
                (plist-get value :metadata)))
      (error
       (setf (che-coding-eval-run-state-checks state)
             (append
              (che-coding-eval-run-state-checks state)
              (list (che-eval-check
                     "executor-snapshot" nil 'captured 'error
                     (error-message-string snapshot-error)))))))))

(defun che-coding-eval--terminate (state status detail)
  "Terminate STATE with authoritative STATUS, DETAIL and in-flight evidence."
  (unless (che-coding-eval-run-state-done-p state)
    (setf (che-coding-eval-run-state-termination-status state) status
          (che-coding-eval-run-state-agent-duration-ms state)
          (max 0 (- (funcall che-eval-clock-function)
                    (che-coding-eval-run-state-started-at state)
                    (or (che-coding-eval-run-state-setup-duration-ms state)
                        0))))
    (che-coding-eval--capture-executor-snapshot state)
    (when-let* ((handle (che-coding-eval-run-state-executor-handle state))
                (cancel (che-coding-eval-executor-handle-cancel handle)))
      (ignore-errors (funcall cancel)))
    (unless (che-coding-eval-run-state-done-p state)
      (setf (che-coding-eval-run-state-checks state)
            (append
             (che-coding-eval-run-state-checks state)
             (list (che-eval-check "executor-status" nil 'completed status))))
      (che-coding-eval--finish state status detail))))

(defun che-coding-eval-cancel (state)
  "Cancel coding evaluation STATE and return non-nil once."
  (unless (che-coding-eval-run-state-done-p state)
    (che-coding-eval--terminate state 'cancelled "Evaluation cancelled")
    t))

(cl-defun che-coding-eval-run
    (task executor &key on-complete (cleanup che-coding-eval-clean-workspaces)
          result-directory result-metadata)
  "Run TASK with asynchronous EXECUTOR in a disposable workspace.

EXECUTOR is called with TASK, workspace and a completion callback accepting
STATUS, ANSWER and METADATA.  It returns nil after synchronous completion or a
`che-coding-eval-executor-handle' whose cancellation and snapshot callbacks
freeze in-flight evidence before termination.  ON-COMPLETE receives the
immutable result and run state."
  (che-coding-eval--validate-task task)
  (unless (functionp executor)
    (error "Coding evaluation executor must be callable"))
  (make-directory che-coding-eval-workspace-directory t)
  (let* ((started (funcall che-eval-clock-function))
         (workspace
          (make-temp-name
           (expand-file-name
            (concat (che-coding-eval-task-id task) "-")
            che-coding-eval-workspace-directory)))
         (state
          (che-coding-eval-run-state-create-record
           :task task :fixture-digest "unavailable"
           :workspace workspace :workspace-id (file-name-nondirectory workspace)
           :started-at started :checks nil :on-complete on-complete
           :cleanup-p cleanup :result-directory result-directory
           :result-metadata result-metadata)))
    (condition-case setup-error
        (progn
          (copy-directory (che-coding-eval-task-fixture-directory task)
                          workspace nil nil t)
          (che-coding-eval--materialize-generator task workspace)
          (let ((fixture-files (che-coding-eval--fixture-files workspace)))
            (setf (che-coding-eval-run-state-fixture-file-count state)
                  (length fixture-files)
                  (che-coding-eval-run-state-fixture-indexed-file-count state)
                  (cl-count-if
                   (lambda (file)
                     (string-match-p che-coding-eval--indexed-source-pattern
                                     file))
                   fixture-files)
                  (che-coding-eval-run-state-fixture-digest state)
                  (che-coding-eval-fixture-digest workspace)))
          (setf (che-coding-eval-run-state-fixture-revision state)
                (che-coding-eval--initialize-repository workspace)
                (che-coding-eval-run-state-baseline state)
                (che-coding-eval--snapshot workspace)
                (che-coding-eval-run-state-setup-duration-ms state)
                (max 0 (- (funcall che-eval-clock-function) started)))
          (setf
           (che-coding-eval-run-state-timer state)
           (run-at-time
            (che-coding-eval-task-timeout-seconds task) nil
            (lambda ()
              (unless (che-coding-eval-run-state-done-p state)
                (che-coding-eval--terminate
                 state 'timed-out "Evaluation task timeout")))))
          (condition-case executor-error
              (let ((handle
                     (funcall
                      executor task workspace
                      (lambda (status answer metadata)
                        (che-coding-eval--executor-finished
                         state status answer metadata)))))
                (unless (or (null handle)
                            (che-coding-eval-executor-handle-p handle))
                  (error "Executor must return nil or an executor handle"))
                (setf (che-coding-eval-run-state-executor-handle state)
                      handle))
            (error
             (setf (che-coding-eval-run-state-checks state)
                   (list (che-eval-check
                          "executor-status" nil 'completed 'error
                          (error-message-string executor-error))))
             (che-coding-eval--finish state 'error))))
      (error
       (setf (che-coding-eval-run-state-setup-duration-ms state)
             (max 0 (- (funcall che-eval-clock-function) started))
             (che-coding-eval-run-state-checks state)
             (list (che-eval-check "fixture-setup" nil "completed" "error"
                                    (error-message-string setup-error))))
       (che-coding-eval--finish state 'error)))
    state))

(defun che-coding-eval--suite-next (state)
  "Start the next pending task in suite STATE."
  (cond
   ((che-coding-eval-suite-state-cancelled-p state)
    (setf (che-coding-eval-suite-state-current state) nil)
    (when-let ((callback (che-coding-eval-suite-state-on-complete state)))
      (funcall callback
               (nreverse
                (copy-sequence
                 (che-coding-eval-suite-state-results state)))
               state)))
   ((null (che-coding-eval-suite-state-pending state))
    (setf (che-coding-eval-suite-state-current state) nil)
    (when-let ((callback (che-coding-eval-suite-state-on-complete state)))
      (funcall callback
               (nreverse
                (copy-sequence
                 (che-coding-eval-suite-state-results state)))
               state)))
   (t
    (let* ((entry (pop (che-coding-eval-suite-state-pending state)))
           (repetition (car entry))
           (task (cdr entry))
           (executor (che-coding-eval-suite-state-executor state)))
      (setf
       (che-coding-eval-suite-state-current state)
       (che-coding-eval-run
        task
        (lambda (current workspace done)
          (funcall
           executor current workspace
           (lambda (status answer metadata)
             (funcall done status answer metadata))))
        :cleanup (che-coding-eval-suite-state-cleanup-p state)
        :result-directory
        (che-coding-eval-suite-state-result-directory state)
        :result-metadata
        (cons (cons 'repetition repetition)
              (che-coding-eval-suite-state-result-metadata state))
        :on-complete
        (lambda (result _run)
          (push result (che-coding-eval-suite-state-results state))
          (when-let ((callback (che-coding-eval-suite-state-on-result state)))
            (funcall callback result repetition state))
          ;; Break synchronous executor recursion and keep long suites
          ;; responsive between isolated tasks.
          (run-at-time 0 nil #'che-coding-eval--suite-next state)))))))
  state)

(cl-defun che-coding-eval--run-suite-entries
    (entries executor &key initial-results on-result on-complete
             (cleanup che-coding-eval-clean-workspaces)
             result-directory result-metadata campaign-directory)
  "Run explicit repetition/task ENTRIES with EXECUTOR.

INITIAL-RESULTS are durable results loaded before a resumed run."
  (unless (and (listp entries)
               (seq-every-p
                (lambda (entry)
                  (and (consp entry)
                       (integerp (car entry))
                       (> (car entry) 0)
                       (che-coding-eval-task-p (cdr entry))))
                entries))
    (error "Coding evaluation entries are invalid"))
  (unless (functionp executor)
    (error "Coding evaluation executor must be callable"))
  (unless (and (listp initial-results)
               (seq-every-p #'che-eval-result-p initial-results))
    (error "Coding evaluation initial results are invalid"))
  (let ((state
         (che-coding-eval-suite-state-create-record
          :pending entries
          :results (nreverse (copy-sequence initial-results))
          :executor executor
          :on-result on-result :on-complete on-complete
          :cleanup-p cleanup :result-directory result-directory
          :result-metadata result-metadata
          :campaign-directory campaign-directory)))
    (che-coding-eval--suite-next state)))

(cl-defun che-coding-eval-run-suite
    (tasks executor &key (repetitions 1) on-result on-complete
           (cleanup che-coding-eval-clean-workspaces)
           result-directory result-metadata campaign-directory)
  "Run TASKS sequentially with EXECUTOR for REPETITIONS.

ON-RESULT receives each result, its one-based repetition and suite state.
ON-COMPLETE receives results in execution order and the suite state."
  (unless (and (listp tasks) tasks
               (seq-every-p #'che-coding-eval-task-p tasks))
    (error "Coding evaluation suite requires tasks"))
  (unless (and (integerp repetitions) (> repetitions 0))
    (error "Coding evaluation repetitions must be positive"))
  (let (pending)
    (dotimes (index repetitions)
      (dolist (task tasks)
        (push (cons (1+ index) task) pending)))
    (che-coding-eval--run-suite-entries
     (nreverse pending) executor
     :on-result on-result :on-complete on-complete
     :cleanup cleanup :result-directory result-directory
     :result-metadata result-metadata
     :campaign-directory campaign-directory)))

(defun che-coding-eval-cancel-suite (state)
  "Cancel suite STATE and its current run."
  (unless (che-coding-eval-suite-state-cancelled-p state)
    (setf (che-coding-eval-suite-state-cancelled-p state) t
          (che-coding-eval-suite-state-pending state) nil)
    (if-let ((current (che-coding-eval-suite-state-current state)))
        (che-coding-eval-cancel current)
      (che-coding-eval--suite-next state))
    t))

(defun che-coding-eval--capability-snapshot (provider &optional model)
  "Return bounded resolved capability facts for PROVIDER and MODEL."
  (let ((facts (che-model-capabilities-resolve provider model)))
    (che-eval--sanitize-value
     `((provider . ,(symbol-name provider))
       (model . ,model)
       (source . ,(symbol-name (che-model-capabilities-source facts)))
       (stream . ,(che-model-capabilities-stream facts))
       (tools . ,(che-model-capabilities-tools facts))
       (toolChoice . ,(che-model-capabilities-tool-choice facts))
       (reasoning . ,(che-model-capabilities-reasoning facts))
       (reasoningReplay .
                        ,(che-model-capabilities-reasoning-replay facts))
       (structuredOutput .
                         ,(che-model-capabilities-structured-output facts))
       (contextWindow . ,(che-model-capabilities-context-window facts))
       (maxOutputTokens .
                        ,(che-model-capabilities-max-output-tokens facts))))))

(defun che-coding-eval--model-name (provider requested)
  "Resolve REQUESTED model name for PROVIDER."
  (or requested
      (plist-get (che-llm-get-provider-config provider) :model)
      (user-error "Provider %s has no configured model" provider)))

(defconst che-coding-eval--token-usage-keys
  '(:input-tokens :output-tokens :total-tokens
    :cache-read-tokens :cache-write-tokens)
  "Normalized usage counters retained for each live request.")

(defun che-coding-eval--normalize-token-usage (usage)
  "Return known numeric counters from normalized USAGE.

Provider payloads remain transport diagnostics.  Campaign evidence retains the
portable counters it compares and never duplicates the provider-specific
`:raw' object into every task result."
  (let (normalized)
    (dolist (key che-coding-eval--token-usage-keys normalized)
      (let ((value (plist-get usage key)))
        (when (numberp value)
          (setq normalized (plist-put normalized key value)))))))

(defun che-coding-eval--sum-token-usage (samples)
  "Return token counters summed independently across usage SAMPLES."
  (let (total)
    (dolist (key che-coding-eval--token-usage-keys total)
      (let ((values
             (mapcar (lambda (sample) (plist-get sample key)) samples)))
        (when (and values (seq-every-p #'numberp values))
          (setq total (plist-put total key (apply #'+ values))))))))

(defun che-coding-eval--campaign-id ()
  "Return a filesystem-safe live campaign identifier."
  (format "coding-%s-%06x"
          (format-time-string "%Y%m%dT%H%M%S" nil t)
          (random #x1000000)))

(defun che-coding-eval--validate-campaign-id (campaign-id)
  "Validate and return CAMPAIGN-ID."
  (unless (and (stringp campaign-id)
               (string-match-p
                "\\`[[:alnum:]][[:alnum:]_.-]*\\'" campaign-id))
    (user-error "Campaign id must contain only letters, digits, dot, dash, or underscore"))
  campaign-id)

(defun che-coding-eval--git-output (&rest arguments)
  "Return trimmed Git output for ARGUMENTS at the source root."
  (when (and che-coding-eval--source-root
             (file-exists-p
              (expand-file-name ".git" che-coding-eval--source-root)))
    (let ((default-directory che-coding-eval--source-root))
      (with-temp-buffer
        (when (zerop (apply #'process-file "git" nil t nil arguments))
          (string-trim (buffer-string)))))))

(defun che-coding-eval--implementation-revision (&optional requested)
  "Return trusted REQUESTED or clean checkout implementation revision."
  (if requested
      (progn
        (unless (and (stringp requested) (not (string-empty-p requested)))
          (user-error "Implementation revision cannot be empty"))
        requested)
    (let ((revision (che-coding-eval--git-output "rev-parse" "HEAD"))
          (dirty (che-coding-eval--git-output
                  "status" "--porcelain" "--untracked-files=no")))
      (unless revision
        (user-error "Cannot determine implementation revision"))
      (unless (stringp dirty)
        (user-error "Cannot verify whether the implementation checkout is clean"))
      (unless (string-empty-p dirty)
        (user-error "Live campaigns require a clean tracked checkout"))
      revision)))

(defun che-coding-eval--write-json-exclusive (file data)
  "Atomically write JSON DATA to new FILE."
  (when (file-exists-p file)
    (error "Campaign record already exists: %s" file))
  (let ((temp (make-temp-file
               (expand-file-name ".campaign-" (file-name-directory file)))))
    (unwind-protect
        (progn
          (with-temp-file temp
            (let ((coding-system-for-write 'utf-8))
              (insert (json-encode data))))
          (rename-file temp file nil))
      (when (file-exists-p temp)
        (delete-file temp)))))

(defun che-coding-eval--read-json-file (file)
  "Read JSON object FILE as a symbol-keyed alist."
  (unless (and (file-regular-p file) (not (file-symlink-p file)))
    (error "Campaign record is missing or unsafe: %s" file))
  (let ((json-object-type 'alist)
        (json-array-type 'list)
        (json-key-type 'symbol))
    (json-read-file file)))

(defun che-coding-eval--campaign-configuration
    (provider model capability-snapshot approval-mode repetitions task-count
              manifest-digest implementation-revision toolchain
              harness-revision)
  "Return canonical campaign configuration fields."
  `((provider . ,(if (symbolp provider) (symbol-name provider) provider))
    (model . ,model)
    (modelCapabilitySnapshot . ,capability-snapshot)
    (profile . "code")
    (transport . "stream")
    (approvalMode . ,(if (symbolp approval-mode)
                         (symbol-name approval-mode)
                       approval-mode))
    (repetitions . ,repetitions)
    (taskCount . ,task-count)
    (manifestDigest . ,manifest-digest)
    (implementationRevision . ,implementation-revision)
    (harnessRevision . ,harness-revision)
    (toolchain . ,toolchain)))

(defun che-coding-eval--configuration-digest (configuration)
  "Return the stable digest for canonical CONFIGURATION."
  (secure-hash 'sha256
               (encode-coding-string (json-encode configuration) 'utf-8)))

(defun che-coding-eval--campaign-result-metadata (descriptor)
  "Return per-result campaign metadata from DESCRIPTOR."
  `((campaignId . ,(alist-get 'campaignId descriptor))
    (campaignRole . ,(alist-get 'role descriptor))
    (campaignConfigurationDigest .
                                 ,(alist-get 'configurationDigest descriptor))
    (campaignManifestDigest . ,(alist-get 'manifestDigest descriptor))
    (implementationRevision .
                            ,(alist-get 'implementationRevision descriptor))
    (harnessRevision . ,(alist-get 'harnessRevision descriptor))
    (provider . ,(alist-get 'provider descriptor))
    (model . ,(alist-get 'model descriptor))
    (modelCapabilitySnapshot .
                             ,(alist-get 'modelCapabilitySnapshot descriptor))
    (profile . ,(alist-get 'profile descriptor))
    (transport . ,(alist-get 'transport descriptor))
    (approvalMode . ,(alist-get 'approvalMode descriptor))))

(defun che-coding-eval--campaign-lock-file (directory)
  "Return the run lock path for campaign DIRECTORY."
  (expand-file-name ".running.json" directory))

(defun che-coding-eval--campaign-lock-live-p (owner)
  "Return non-nil when lock OWNER identifies a live local Emacs process."
  (let ((pid (alist-get 'pid owner))
        (host (alist-get 'host owner)))
    (and (integerp pid) (> pid 0)
         (equal host (system-name))
         (ignore-errors (process-attributes pid)))))

(defun che-coding-eval--acquire-campaign-lock (directory)
  "Acquire and return the exclusive run lock for campaign DIRECTORY."
  (let* ((file (che-coding-eval--campaign-lock-file directory))
         (owner `((pid . ,(emacs-pid))
                  (host . ,(system-name))
                  (startedAt . ,(funcall che-eval-clock-function))))
         acquired)
    (dotimes (_attempt 3)
      (unless acquired
        (when (file-exists-p file)
          (let ((existing
                 (condition-case err
                     (che-coding-eval--read-json-file file)
                   (error
                    (user-error "Campaign run lock is unreadable: %s"
                                (error-message-string err))))))
            (if (or (not (equal (alist-get 'host existing) (system-name)))
                    (che-coding-eval--campaign-lock-live-p existing))
                (user-error "Campaign is already running: %s" directory)
              (delete-file file))))
        (condition-case nil
            (with-temp-buffer
              (insert (json-encode owner))
              (write-region (point-min) (point-max) file nil 'silent nil 'excl)
              (setq acquired t))
          (file-already-exists nil))))
    (unless acquired
      (user-error "Could not acquire campaign run lock: %s" directory))
    file))

(defun che-coding-eval--release-campaign-lock (directory)
  "Release this Emacs process's run lock for campaign DIRECTORY."
  (let ((file (che-coding-eval--campaign-lock-file directory)))
    (when (file-exists-p file)
      (let ((owner (ignore-errors (che-coding-eval--read-json-file file))))
        (when (and owner
                   (= (or (alist-get 'pid owner) -1) (emacs-pid))
                   (equal (alist-get 'host owner) (system-name)))
          (delete-file file)
          t)))))

(cl-defun che-coding-eval-prepare-campaign
    (campaign-id provider model repetitions manifest
                 &key implementation-revision harness-revision
                 (role "current") toolchain)
  "Create and return an isolated live campaign descriptor.

The returned plist contains :directory, :result-metadata and :descriptor."
  (che-coding-eval--validate-campaign-id campaign-id)
  (unless (symbolp provider)
    (user-error "Campaign provider must be a symbol"))
  (unless (and (stringp model) (not (string-empty-p model)))
    (user-error "Campaign model cannot be empty"))
  (unless (member role '("baseline" "current"))
    (user-error "Campaign role must be baseline or current"))
  (unless (and (integerp repetitions) (> repetitions 0))
    (user-error "Campaign repetitions must be positive"))
  (unless (file-regular-p manifest)
    (user-error "Campaign manifest does not exist: %s" manifest))
  (let* ((tasks (che-coding-eval-load-suite manifest))
         (resolved-toolchain
          (che-coding-eval--validate-toolchain
           (or toolchain (che-coding-eval-resolve-toolchain tasks))))
         (revision
          (che-coding-eval--implementation-revision implementation-revision))
         (harness
          (che-coding-eval--implementation-revision
           (or harness-revision revision)))
         (manifest-digest (che-coding-eval--file-digest manifest))
         (capability-snapshot
          (che-coding-eval--capability-snapshot provider model))
         (configuration
          (che-coding-eval--campaign-configuration
           provider model capability-snapshot che-coding-eval-approval-mode
           repetitions (length tasks) manifest-digest revision
           resolved-toolchain harness))
         (configuration-digest
          (che-coding-eval--configuration-digest configuration))
         (directory
          (expand-file-name campaign-id che-coding-eval-campaign-directory))
         (descriptor
          `((schemaVersion . ,che-coding-eval-campaign-schema-version)
            (campaignId . ,campaign-id)
            (role . ,role)
            (createdAt . ,(funcall che-eval-clock-function))
            ,@configuration
            (expectedResultCount . ,(* repetitions (length tasks)))
            (configurationDigest . ,configuration-digest))))
    (when (file-exists-p directory)
      (user-error "Campaign directory already exists: %s" directory))
    (make-directory directory t)
    (condition-case err
        (che-coding-eval--write-json-exclusive
         (expand-file-name "campaign.json" directory) descriptor)
      (error
       (delete-directory directory t)
       (signal (car err) (cdr err))))
    (list
     :directory directory
     :descriptor descriptor
     :tasks tasks
     :provider provider
     :result-metadata (che-coding-eval--campaign-result-metadata descriptor))))

(defun che-coding-eval--digest-p (value)
  "Return non-nil when VALUE is a SHA-256 hexadecimal digest."
  (and (stringp value)
       (string-match-p "\\`[[:xdigit:]]\\{64\\}\\'" value)))

(defun che-coding-eval--required-string (object key)
  "Return nonempty string KEY from OBJECT, or reject the record."
  (let ((value (alist-get key object)))
    (unless (and (stringp value) (not (string-empty-p value)))
      (error "Campaign field %s must be a nonempty string" key))
    value))

(defun che-coding-eval--load-open-campaign
    (directory manifest &optional implementation-revision toolchain
               harness-revision)
  "Load and validate unfinished campaign DIRECTORY against MANIFEST."
  (let* ((directory (file-name-as-directory (expand-file-name directory)))
         (directory-name (directory-file-name directory)))
    (unless (and (file-directory-p directory)
                 (not (file-symlink-p directory-name)))
      (user-error "Campaign directory does not exist or is unsafe: %s"
                  directory))
    (when (file-exists-p (expand-file-name "completion.json" directory))
      (user-error "Campaign already has terminal completion evidence: %s"
                  directory))
    (unless (file-regular-p manifest)
      (user-error "Campaign manifest does not exist: %s" manifest))
    (let* ((descriptor
            (che-coding-eval--read-json-file
             (expand-file-name "campaign.json" directory)))
           (campaign-id
            (che-coding-eval--required-string descriptor 'campaignId))
           (role (che-coding-eval--required-string descriptor 'role))
           (provider-name
            (che-coding-eval--required-string descriptor 'provider))
           (model (che-coding-eval--required-string descriptor 'model))
           (profile (che-coding-eval--required-string descriptor 'profile))
           (transport
            (che-coding-eval--required-string descriptor 'transport))
           (approval-mode
            (che-coding-eval--required-string descriptor 'approvalMode))
           (capability-snapshot
            (alist-get 'modelCapabilitySnapshot descriptor))
           (repetitions (alist-get 'repetitions descriptor))
           (task-count (alist-get 'taskCount descriptor))
           (expected (alist-get 'expectedResultCount descriptor))
           (manifest-digest
            (che-coding-eval--required-string descriptor 'manifestDigest))
           (revision
            (che-coding-eval--required-string
             descriptor 'implementationRevision))
           (harness
            (che-coding-eval--required-string descriptor 'harnessRevision))
           (configuration-digest
            (che-coding-eval--required-string
             descriptor 'configurationDigest))
           (tasks (che-coding-eval-load-suite manifest))
           (descriptor-toolchain
            (che-coding-eval--validate-toolchain
             (alist-get 'toolchain descriptor)))
           (current-toolchain
            (che-coding-eval--validate-toolchain
             (or toolchain (che-coding-eval-resolve-toolchain tasks))))
           (current-revision
            (che-coding-eval--implementation-revision
             implementation-revision))
           (current-harness
            (che-coding-eval--implementation-revision
             (or harness-revision current-revision)))
           (configuration
            (che-coding-eval--campaign-configuration
             provider-name model capability-snapshot approval-mode repetitions
             task-count manifest-digest revision descriptor-toolchain
             harness)))
      (unless (= (or (alist-get 'schemaVersion descriptor) 0)
                 che-coding-eval-campaign-schema-version)
        (error "Unsupported coding evaluation campaign schema"))
      (che-coding-eval--validate-campaign-id campaign-id)
      (unless (equal campaign-id
                     (file-name-nondirectory directory-name))
        (error "Campaign directory name does not match its descriptor"))
      (unless (member role '("baseline" "current"))
        (error "Campaign role is invalid: %s" role))
      (unless (string-match-p
               "\\`[[:alnum:]][[:alnum:]_.-]*\\'" provider-name)
        (error "Campaign provider identity is invalid"))
      (unless (and (integerp repetitions) (> repetitions 0)
                   (integerp task-count) (> task-count 0)
                   (= task-count (length tasks))
                   (integerp expected)
                   (= expected (* repetitions task-count)))
        (error "Campaign task or repetition counts do not match the manifest"))
      (unless (and (equal profile "code") (equal transport "stream"))
        (error "Campaign execution profile or transport is unsupported"))
      (unless (and (listp capability-snapshot)
                   (equal capability-snapshot
                          (che-coding-eval--capability-snapshot
                           (intern provider-name) model)))
        (error "Campaign model capabilities differ from the current runtime"))
      (unless (equal approval-mode
                     (symbol-name che-coding-eval-approval-mode))
        (error "Campaign approval mode differs from the current runtime"))
      (unless (equal descriptor-toolchain current-toolchain)
        (error "Campaign toolchain differs from the current runtime"))
      (unless (and (che-coding-eval--digest-p manifest-digest)
                   (equal manifest-digest
                          (che-coding-eval--file-digest manifest)))
        (error "Campaign manifest digest does not match"))
      (unless (equal revision current-revision)
        (error "Campaign implementation revision does not match this checkout"))
      (unless (equal harness current-harness)
        (error "Campaign harness revision does not match this checkout"))
      (unless (and (che-coding-eval--digest-p configuration-digest)
                   (equal configuration-digest
                          (che-coding-eval--configuration-digest
                           configuration)))
        (error "Campaign configuration digest does not match its fields"))
      (list
       :directory directory
       :descriptor descriptor
       :tasks tasks
       :provider (intern provider-name)
       :result-metadata
       (che-coding-eval--campaign-result-metadata descriptor)))))

(defun che-coding-eval--result-metadata-value (metadata key)
  "Return validated campaign KEY from result METADATA.

Older records may hold execution identity inside their executor object."
  (unless (listp metadata)
    (error "Campaign result metadata is not an object"))
  (let* ((executor (alist-get 'executor metadata))
         (top (assq key metadata))
         (nested (and (listp executor) (assq key executor))))
    (when (and top nested (not (equal (cdr top) (cdr nested))))
      (error "Campaign result has conflicting %s metadata" key))
    (cond (top (cdr top))
          (nested (cdr nested)))))

(defun che-coding-eval--task-table (tasks)
  "Return scenario-id to task table for TASKS."
  (let ((table (make-hash-table :test 'equal)))
    (dolist (task tasks table)
      (let ((scenario-id (concat "coding/" (che-coding-eval-task-id task))))
        (when (gethash scenario-id table)
          (error "Campaign manifest has duplicate task id: %s" scenario-id))
        (puthash scenario-id task table)))))

(defun che-coding-eval--validate-campaign-result
    (result descriptor task-table)
  "Validate RESULT identity for DESCRIPTOR and TASK-TABLE.

Return the unique repetition/scenario key."
  (unless (che-eval-result-p result)
    (error "Campaign result record is invalid"))
  (let* ((metadata (che-eval-result-metadata result))
         (scenario-id (che-eval-result-scenario-id result))
         (task (and (stringp scenario-id)
                    (gethash scenario-id task-table)))
         (repetition
          (che-coding-eval--result-metadata-value metadata 'repetition)))
    (unless task
      (error "Campaign result has unknown scenario: %s" scenario-id))
    (unless (= (or (che-eval-result-scenario-revision result) 0)
               (che-coding-eval-task-revision task))
      (error "Campaign result scenario revision does not match: %s"
             scenario-id))
    (unless (equal (alist-get 'taskId metadata)
                   (che-coding-eval-task-id task))
      (error "Campaign result task identity does not match: %s" scenario-id))
    (unless (and (integerp repetition) (> repetition 0)
                 (<= repetition (alist-get 'repetitions descriptor)))
      (error "Campaign result repetition is invalid: %s" scenario-id))
    (dolist
        (field
         `((campaignId . ,(alist-get 'campaignId descriptor))
           (campaignRole . ,(alist-get 'role descriptor))
           (campaignConfigurationDigest .
                                        ,(alist-get 'configurationDigest
                                                    descriptor))
           (campaignManifestDigest . ,(alist-get 'manifestDigest descriptor))
           (implementationRevision .
                                   ,(alist-get 'implementationRevision
                                               descriptor))
           (harnessRevision . ,(alist-get 'harnessRevision descriptor))
           (provider . ,(alist-get 'provider descriptor))
           (model . ,(alist-get 'model descriptor))
           (modelCapabilitySnapshot .
                                    ,(alist-get 'modelCapabilitySnapshot
                                                descriptor))
           (profile . ,(alist-get 'profile descriptor))
           (transport . ,(alist-get 'transport descriptor))
           (approvalMode . ,(alist-get 'approvalMode descriptor))))
      (unless (equal (che-coding-eval--result-metadata-value
                      metadata (car field))
                     (cdr field))
        (error "Campaign result %s metadata does not match: %s"
               (car field) scenario-id)))
    (cons repetition scenario-id)))

(defun che-coding-eval--load-campaign-results (campaign)
  "Load and validate durable results for CAMPAIGN."
  (let* ((directory (plist-get campaign :directory))
         (descriptor (plist-get campaign :descriptor))
         (task-table (che-coding-eval--task-table
                      (plist-get campaign :tasks)))
         (keys (make-hash-table :test 'equal))
         (ids (make-hash-table :test 'equal))
         indexed)
    (dolist (file (sort (directory-files directory t "\\`eval-.*\\.json\\'")
                        #'string<))
      (unless (and (file-regular-p file) (not (file-symlink-p file)))
        (error "Campaign result file is missing or unsafe: %s" file))
      (let* ((result (che-eval-load-result file))
             (id (che-eval-result-id result))
             (key (che-coding-eval--validate-campaign-result
                   result descriptor task-table)))
        (unless (and (stringp id) (not (string-empty-p id)))
          (error "Campaign result id cannot be empty: %s" file))
        (unless (equal (file-name-nondirectory file) (concat id ".json"))
          (error "Campaign result file name does not match its id: %s" file))
        (when (gethash id ids)
          (error "Campaign has duplicate result id: %s" id))
        (when (gethash key keys)
          (error "Campaign has duplicate repetition/scenario result: %S" key))
        (puthash id t ids)
        (puthash key t keys)
        (push (cons key result) indexed)))
    (setq indexed
          (sort indexed
                (lambda (left right)
                  (let ((left-key (car left))
                        (right-key (car right)))
                    (if (= (car left-key) (car right-key))
                        (string< (cdr left-key) (cdr right-key))
                      (< (car left-key) (car right-key)))))))
    (list :results (mapcar #'cdr indexed) :keys keys)))

(defun che-coding-eval--campaign-work (campaign)
  "Return durable results and missing entries for CAMPAIGN."
  (let* ((loaded (che-coding-eval--load-campaign-results campaign))
         (keys (plist-get loaded :keys))
         (tasks (plist-get campaign :tasks))
         (repetitions
          (alist-get 'repetitions (plist-get campaign :descriptor)))
         pending)
    (dotimes (index repetitions)
      (dolist (task tasks)
        (let ((key (cons (1+ index)
                         (concat "coding/"
                                 (che-coding-eval-task-id task)))))
          (unless (gethash key keys)
            (push (cons (1+ index) task) pending)))))
    (list :results (plist-get loaded :results)
          :pending (nreverse pending))))

(defun che-coding-eval--complete-campaign (campaign results)
  "Write terminal evidence for CAMPAIGN and RESULTS."
  (let* ((directory (plist-get campaign :directory))
         (descriptor (plist-get campaign :descriptor))
         (durable-descriptor
          (che-coding-eval--read-json-file
           (expand-file-name "campaign.json" directory)))
         (expected (alist-get 'expectedResultCount descriptor))
         (durable (plist-get (che-coding-eval--load-campaign-results campaign)
                             :results))
         (durable-ids
          (sort (mapcar #'che-eval-result-id durable) #'string<))
         (reported-ids
          (sort (mapcar #'che-eval-result-id results) #'string<))
         (passed (cl-count 'passed durable :key #'che-eval-result-status)))
    (unless (and (equal descriptor durable-descriptor)
                 (= expected (length durable))
                 (= expected (length results))
                 (equal durable-ids reported-ids))
      (error "Campaign cannot complete without every unique durable result"))
    (che-coding-eval--write-json-exclusive
     (expand-file-name "completion.json" directory)
     `((schemaVersion . ,che-coding-eval-campaign-schema-version)
       (campaignId . ,(alist-get 'campaignId descriptor))
       (configurationDigest . ,(alist-get 'configurationDigest descriptor))
       (completedAt . ,(funcall che-eval-clock-function))
       (expectedResultCount . ,expected)
       (resultCount . ,(length durable))
       (passedCount . ,passed)
       (complete . t)))))

(defun che-coding-eval--verification-commands (task)
  "Return exact command-judge argv lists for TASK."
  (seq-keep
   (lambda (judge)
     (when (equal (che-coding-eval--json-value judge 'type) "command")
       (copy-sequence (che-coding-eval--json-value judge 'command))))
   (che-coding-eval-task-judges task)))

(defun che-coding-eval--verification-guidance (task)
  "Return exact command-judge guidance for TASK, or an empty string."
  (let ((commands
         (mapcar
          (lambda (argv)
            (mapconcat #'shell-quote-argument argv " "))
          (che-coding-eval--verification-commands task))))
    (if commands
        (concat
         "\n\nVerification commands (run these exact targeted checks):\n"
         (mapconcat (lambda (command) (concat "- " command)) commands "\n")
         "\nThese commands are the complete task verification contract. "
         "Run each exact command. Once they pass, inspect the changed files "
         "and finish; do not run a broader test suite. File-local format "
         "checks are allowed.")
      "")))

(defun che-coding-eval--execution-guidance (task)
  "Return deterministic workflow guidance for the bounded shape of TASK."
  (if (and (= 1 (length (che-coding-eval-task-allowed-paths task)))
           (member (che-coding-eval-task-category task)
                   '("single-file-fix" "failing-test-fix")))
      (concat
       "\n\nThis is an intentionally bounded single-file repair. Do not create "
       "a durable TODO plan; plan enforcement was removed and no skip is "
       "needed. Perform the exact edit with the write tool, run the declared "
       "targeted verification, and finish when it passes. If the edit fails "
       "or another mutation is needed, create a durable TODO plan and work "
       "through it.")
    ""))

(defun che-coding-eval-agent-executor (provider &optional model-name)
  "Return a live Agent executor using PROVIDER and MODEL-NAME."
  (let ((resolved-model (che-coding-eval--model-name provider model-name)))
    (lambda (task workspace done)
      (let* ((session
            (che-session-create
             (format "Evaluation: %s" (che-coding-eval-task-id task))
             provider resolved-model))
           (runtime-task-id (che-session-new-message-id "agent-task"))
           (verification-commands
            (che-coding-eval--verification-commands task))
           (prompt
            (format
             (concat "%s\n\nWork only inside the current workspace. "
                     "The only paths you may change are: %s. "
                     "Finish with a concise answer describing the result.%s%s")
             (che-coding-eval-task-prompt task)
             (string-join (che-coding-eval-task-allowed-paths task) ", ")
             (che-coding-eval--execution-guidance task)
             (che-coding-eval--verification-guidance task)))
           (input (make-che-message
                   :id (che-session-new-message-id "coding-eval")
                   :role :user :content prompt :timestamp (current-time)))
           (capabilities
            (che-coding-eval--capability-snapshot provider resolved-model))
           (first-usage nil)
           (final-usage nil)
           (usage-samples nil)
           (request-identities nil)
           (model-event-observer
            (lambda (event)
              (when (eq (che-model-event-type event) 'started)
                (push (list :provider (che-model-event-provider event)
                            :model (che-model-event-model event)
                            :request-id (che-model-event-request-id event))
                      request-identities))))
           (tool-errors 0)
           (tool-error-records nil)
           (approvals 0)
           (stale-writes 0)
           (stagnation-detections 0)
           (stagnation-recoveries 0)
           (stagnation-stops 0)
           (run nil)
           (config nil)
           (ingress nil)
           (admitted nil)
           (cancelled nil)
           (completed nil)
           (fail nil)
           (metadata-builder nil))
      (che-session-set-working-directory session workspace)
      (che-code-enable session workspace)
      (che-coding-eval--install-verification-contract
       session runtime-task-id workspace verification-commands)
      (setf (che-session-approval-mode session) che-coding-eval-approval-mode)
      (setq
       metadata-builder
       (lambda (failure-reason steps tool-calls tool-results)
         (let* ((steps (if (null steps)
                           (and run (che-agent-run-state-step run))
                         steps))
                (tool-calls (or tool-calls
                                (and run
                                     (che-agent-run-state-tool-calls run))))
                (tool-results (or tool-results
                                  (and run
                                       (che-agent-run-state-tool-results run))))
                (tool-call-summary
                 (che-coding-eval--tool-call-summary tool-calls))
                (identities (reverse request-identities))
                (identity-valid
                 (and identities
                      (cl-every
                       (lambda (identity)
                         (and (eq (plist-get identity :provider) provider)
                              (equal (plist-get identity :model)
                                     resolved-model)))
                       identities)))
                (identity-error
                 (unless identity-valid
                   (format "model identity drift: expected %s/%s, observed %S"
                           provider resolved-model
                           (mapcar
                            (lambda (identity)
                              (cons (plist-get identity :provider)
                                    (plist-get identity :model)))
                            identities)))))
           (list
            :identity-valid identity-valid
            :metadata
            `((provider . ,(symbol-name provider))
              (model . ,resolved-model)
              (requestModels .
                             ,(mapcar
                               (lambda (identity)
                                 `((provider . ,(symbol-name
                                                 (plist-get identity :provider)))
                                   (model . ,(plist-get identity :model))
                                   (requestId . ,(plist-get identity :request-id))))
                               identities))
              (modelCapabilitySnapshot . ,capabilities)
              (profile . "code")
              (transport . "stream")
              (approvalMode . ,(symbol-name che-coding-eval-approval-mode))
              (failureReason . ,(or (and identities identity-error)
                                    failure-reason identity-error))
              (firstRequestTokenUsage . ,first-usage)
              (finalRequestTokenUsage . ,final-usage)
              (totalTokenUsage .
                               ,(che-coding-eval--sum-token-usage
                                 usage-samples))
              (requestCount . ,(length identities))
              (usageSampleCount . ,(length usage-samples))
              (sessionId . ,(che-session-id session))
              (runtimeTaskId . ,(and run
                                      (che-agent-run-state-task-id run)))
              (workspaceId . ,(file-name-nondirectory
                               (directory-file-name workspace)))
              (checkpointId . nil)
              (traceId . nil)
              (steps . ,steps)
              (toolCallCount . ,(length tool-calls))
              (toolCallSummary . ,(plist-get tool-call-summary :records))
              (toolCallSummaryTruncated .
                                        ,(plist-get tool-call-summary :truncated))
              (runtimeTimers .
                             ,(che-coding-eval--runtime-timer-evidence
                               (che-session-id session)))
              (workPlanFinalState .
                                  ,(che-coding-eval--work-plan-final-state
                                    session))
              (verificationProfile .
                                   ,(che-coding-eval--verification-profile-evidence
                                     (che-session-id session)
                                     runtime-task-id
                                     verification-commands))
              (toolResultCount . ,(length tool-results))
              (toolErrorCount . ,tool-errors)
              (toolErrors . ,(reverse tool-error-records))
              (toolErrorRecordsTruncated .
                                         ,(max 0
                                               (- tool-errors
                                                  (length
                                                   tool-error-records))))
              (approvalCount . ,approvals)
              (staleWriteCount . ,stale-writes)
              (stagnationDetectionCount . ,stagnation-detections)
              (stagnationRecoveryCount . ,stagnation-recoveries)
              (stagnationStopCount . ,stagnation-stops)
              (verificationRetryCount . 0))))))
      (setq fail
            (lambda (reason &optional status)
              (unless completed
                (setq completed t)
                (let ((snapshot (funcall metadata-builder reason nil nil nil)))
                  (funcall done (or status 'error) "" (plist-get snapshot :metadata))))))
      (setq
       config
        (append
         (list :provider provider :model resolved-model)
         (list
         :messages
         (list input)
         :session session
         :profile 'code
         :project-root workspace
         :track-task t
         :task-id runtime-task-id
         :task-title (che-coding-eval-task-id task)
         :task-kind 'evaluation
         :transport 'stream
         :request-options
         (list :event-observer model-event-observer)
         :on-event
         (lambda (event)
           (when (plist-member event :usage)
             (let ((usage
                    (che-coding-eval--normalize-token-usage
                     (plist-get event :usage))))
               (when usage
                 (unless first-usage
                   (setq first-usage usage))
                 (setq final-usage usage)
                 (push usage usage-samples))))
           (let ((type (plist-get event :type))
                 (tool-type (and (eq (plist-get event :type) 'tool-event)
                                 (plist-get (plist-get event :event) :type))))
             (when (memq (or tool-type type) '(tool-error execution-error))
               (cl-incf tool-errors)
               (when (< (length tool-error-records)
                        (max 0 che-coding-eval-max-tool-error-records))
                 (when-let* ((record
                              (che-coding-eval--tool-error-record event)))
                   (push record tool-error-records))))
             (when (memq (or tool-type type)
                         '(approval-guard-pending approval-pending approval))
               (cl-incf approvals))
             (when (eq (or tool-type type) 'stale-file)
               (cl-incf stale-writes))
             (pcase type
               ('stagnation-detected (cl-incf stagnation-detections))
               ('stagnation-recovered (cl-incf stagnation-recoveries))
               ('stagnation-stopped (cl-incf stagnation-stops))))
           (when (and (eq (plist-get event :type) 'agent-end) (not completed))
             (setq completed t)
             (let ((snapshot
                    (funcall metadata-builder
                             (plist-get event :reason)
                             (plist-get event :steps)
                             (plist-get event :tool-calls)
                             (plist-get event :tool-results))))
               (funcall
                done
                (if (plist-get snapshot :identity-valid)
                    (plist-get event :status)
                  'error)
                (or (plist-get event :content) "")
                (plist-get snapshot :metadata))))))))
      (setq ingress
            (condition-case err
                (che-session-append-messages-async
                 session (list input)
                 (lambda (&rest _published)
                   (unless (or cancelled completed admitted)
                     (setq admitted t)
                     (condition-case start-error
                         (setq run (che-agent-start config))
                       (error (funcall fail (error-message-string start-error)))))))
              (error (funcall fail (error-message-string err)) nil)))
      (when ingress
        (che-session-store-handle-then
         ingress
         (lambda (handle)
           (when (and (not (che-session-store-handle-committed-p handle))
                      (not cancelled) (not completed))
             (funcall fail
                      (or (che-session-store-handle-reason handle)
                          (format "Eval input publication %s"
                                  (che-session-store-handle-status handle))))))))
      (che-coding-eval-executor-handle-create
       :cancel
       (lambda ()
         (unless (or cancelled completed)
           (setq cancelled t)
           (if run
               (che-agent-cancel run)
             (progn
               (when (and ingress (not (che-session-store-handle-done-p ingress)))
                 (condition-case err
                     (che-session-store-cancel (che-session-storage session) ingress)
                   (error (che-log "Eval input cancellation: %s" (error-message-string err)))))
               (funcall fail "Eval cancelled before Agent admission" 'cancelled)))))
       :snapshot
       (lambda ()
         (let ((snapshot
                (funcall metadata-builder
                         "evaluation terminated before agent-end" nil nil nil)))
           (list :answer "" :metadata (plist-get snapshot :metadata)))))))))

(defconst che-coding-eval--campaign-pause-error-pattern
  (concat
   "\\(?:exited abnormally with code "
   "\\(?:6\\|7\\|16\\|18\\|28\\|35\\|52\\|55\\|56\\|92\\)\\b"
   "\\|http error \\(?:429\\|50[234]\\)\\b"
   "\\|rate limit\\|too many requests\\|usage limit\\|quota"
   "\\|service unavailable\\|temporarily unavailable"
   "\\|overloaded\\|capacity\\)")
  "Transport and provider failures that pause a live campaign.")

(defun che-coding-eval--transient-infrastructure-result-p (result)
  "Return non-nil when RESULT should pause without claiming its trial.

Agent transport retries remain deliberately narrower.  A campaign also pauses
for provider availability failures that cannot improve by scheduling another
task immediately, including rate limits and exhausted usage quotas."
  (let* ((metadata (che-eval-result-metadata result))
         (executor (and (listp metadata) (alist-get 'executor metadata)))
         (reason (and (listp executor) (alist-get 'failureReason executor))))
    (and (eq (che-eval-result-status result) 'error)
         (or (and (fboundp 'che-agent--transient-model-error-p)
                  (che-agent--transient-model-error-p reason))
             (and (stringp reason)
                  (string-match-p
                   che-coding-eval--campaign-pause-error-pattern
                   (downcase reason)))))))

(defun che-coding-eval--quarantine-result (result directory)
  "Move transient RESULT from DIRECTORY into its immutable attempts archive."
  (let* ((attempt-directory (expand-file-name "attempts/" directory))
         (name (concat (che-eval-result-id result) ".json"))
         (source (expand-file-name name directory))
         (target (expand-file-name name attempt-directory)))
    (unless (and (file-regular-p source) (not (file-symlink-p source)))
      (error "Transient campaign result is missing or unsafe: %s" source))
    (make-directory attempt-directory t)
    (rename-file source target nil)
    target))

(defun che-coding-eval--start-campaign (campaign provider model)
  "Start or resume CAMPAIGN with exact PROVIDER and MODEL identity."
  (unless che-eval-auto-save
    (user-error "Live campaigns require durable evaluation results"))
  (unless (che-llm-provider-configured-p provider)
    (user-error "Evaluation provider is not configured: %s" provider))
  (let* ((directory (plist-get campaign :directory))
         (work (che-coding-eval--campaign-work campaign))
         (initial-results (plist-get work :results))
         (pending (plist-get work :pending)))
    (che-coding-eval--acquire-campaign-lock directory)
    (condition-case err
        (che-coding-eval--run-suite-entries
         pending
         (che-coding-eval-agent-executor provider model)
         :initial-results initial-results
         :result-directory directory
         :result-metadata (plist-get campaign :result-metadata)
         :campaign-directory directory
         :on-result
         (lambda (result repetition state)
           (if (che-coding-eval--transient-infrastructure-result-p result)
               (progn
                 (che-coding-eval--quarantine-result result directory)
                 (message
                  "Coding eval paused after provider availability failure: %s repeat %d"
                  (che-eval-result-scenario-id result) repetition)
                 (che-coding-eval-cancel-suite state))
             (message "Coding eval %s repeat %d: %s"
                      (che-eval-result-scenario-id result) repetition
                      (che-eval-result-status result))))
         :on-complete
         (lambda (results state)
           (unwind-protect
               (if (che-coding-eval-suite-state-cancelled-p state)
                   (let ((durable
                          (plist-get
                           (che-coding-eval--campaign-work campaign)
                           :results)))
                     (message
                      "Coding evaluation paused with %d durable result(s) in %s"
                      (length durable) directory))
                 (che-coding-eval--complete-campaign campaign results)
                 (message "Coding evaluation completed: %d result(s) in %s"
                          (length results) directory))
             (che-coding-eval--release-campaign-lock directory))))
      (error
       (che-coding-eval--release-campaign-lock directory)
       (signal (car err) (cdr err))))))

(defun che-coding-eval-resume-live
    (campaign-directory &optional manifest implementation-revision toolchain
                        harness-revision)
  "Resume missing trials in CAMPAIGN-DIRECTORY.

The immutable descriptor, MANIFEST, current runtime configuration and every
durable result must agree before any missing trial is scheduled."
  (interactive
   (list (read-directory-name "Campaign directory: "
                              che-coding-eval-campaign-directory nil t)
         che-coding-eval-default-manifest))
  (let ((file (or manifest che-coding-eval-default-manifest)))
    (unless (and file (file-exists-p file))
      (user-error "No coding evaluation manifest is available"))
    (let* ((campaign
            (che-coding-eval--load-open-campaign
             campaign-directory file implementation-revision toolchain
             harness-revision))
           (descriptor (plist-get campaign :descriptor)))
      (che-coding-eval--start-campaign
       campaign
       (plist-get campaign :provider)
       (alist-get 'model descriptor)))))

(defun che-coding-eval-run-live
    (provider repetitions &optional manifest model-name campaign-id
              implementation-revision role toolchain harness-revision)
  "Run the coding suite with PROVIDER for REPETITIONS.

MODEL-NAME defaults to PROVIDER's registered model."
  (interactive
   (let* ((provider
           (intern (read-string "Evaluation provider: "
                                (symbol-name che-default-model))))
          (default-model (che-coding-eval--model-name provider nil)))
     (list provider
           (read-number "Repetitions: " 3)
           che-coding-eval-default-manifest
           (read-string "Model name: " default-model)
           (read-string "Campaign id: " (che-coding-eval--campaign-id))
           nil
           (completing-read "Campaign role: " '("baseline" "current")
                            nil t nil nil "current"))))
  (let* ((file (or manifest che-coding-eval-default-manifest))
         (resolved-model (che-coding-eval--model-name provider model-name)))
    (unless (and file (file-exists-p file))
      (user-error "No coding evaluation manifest is available"))
    (unless (che-llm-provider-configured-p provider)
      (user-error "Evaluation provider is not configured: %s" provider))
    (let ((campaign
           (che-coding-eval-prepare-campaign
            (or campaign-id (che-coding-eval--campaign-id))
            provider resolved-model repetitions file
            :implementation-revision implementation-revision
            :harness-revision harness-revision
            :role (or role "current")
            :toolchain toolchain)))
      (che-coding-eval--start-campaign campaign provider resolved-model))))

(provide 'che-coding-eval)
;;; che-coding-eval.el ends here
