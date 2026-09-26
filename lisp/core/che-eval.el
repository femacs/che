;;; che-eval.el --- Deterministic Agent evaluations -*- lexical-binding: t; -*-

;;; Commentary:

;; Versioned offline scenarios and immutable, bounded result records.

;;; Code:

(require 'cl-lib)
(require 'json)
(require 'seq)
(require 'subr-x)

(defconst che-eval-scenario-schema-version 1)
(defconst che-eval-result-schema-version 1)

(defcustom che-eval-directory (expand-file-name "evaluations/" "~/.che/")
  "Directory holding immutable evaluation results."
  :type 'directory :group 'chat)

(defcustom che-eval-auto-save t
  "Whether evaluation runs persist immutable result records."
  :type 'boolean :group 'chat)

(defcustom che-eval-max-value-bytes 4096
  "Maximum encoded bytes kept for one scalar evaluation value."
  :type 'integer :group 'chat)

(defcustom che-eval-max-collection-items 256
  "Maximum items kept in one evaluation collection."
  :type 'integer :group 'chat)

(defcustom che-eval-max-value-depth 16
  "Maximum nesting depth kept in one evaluation value."
  :type 'integer :group 'chat)

(defcustom che-eval-redact-patterns
  '("-----BEGIN [A-Z ]*PRIVATE KEY-----"
    "\\(?:api[_-]?key\\|password\\|secret\\|token\\)[[:space:]]*[:=][[:space:]]*[^[:space:]]\\{8,\\}")
  "Patterns replaced before evaluation values become durable."
  :type '(repeat regexp) :group 'chat)

(defvar che-eval-clock-function
  (lambda () (round (* 1000 (float-time))))
  "Function returning evaluation time in milliseconds.")

(defvar che-eval-id-function
  (lambda ()
    (format "eval-%s-%06x"
            (format-time-string "%Y%m%dT%H%M%S%N" nil t)
            (random #x1000000)))
  "Function returning a new evaluation result identifier.")

(cl-defstruct (che-eval-check
               (:constructor che-eval-check-create-record))
  name passed expected actual detail)

(cl-defstruct (che-eval-scenario
               (:constructor che-eval-scenario-create-record))
  schema-version id revision category description fixture-id fixture tags
  live-p function)

(cl-defstruct (che-eval-result
               (:constructor che-eval-result-create-record))
  schema-version id scenario-id scenario-revision category fixture-id
  fixture-digest started-at finished-at duration-ms status checks metadata)

(defvar che-eval--registry (make-hash-table :test 'equal)
  "Scenario ID to scenario record.")

(defun che-eval-check (name passed expected actual &optional detail)
  "Return a named evaluation check."
  (che-eval-check-create-record
   :name (format "%s" name) :passed (and passed t)
   :expected expected :actual actual :detail detail))

(defun che-eval--validate-scenario (scenario)
  "Validate SCENARIO and return it."
  (unless (che-eval-scenario-p scenario)
    (error "Not an evaluation scenario"))
  (unless (= (or (che-eval-scenario-schema-version scenario) 0)
             che-eval-scenario-schema-version)
    (error "Unsupported evaluation scenario schema: %s"
           (che-eval-scenario-schema-version scenario)))
  (dolist (field (list (che-eval-scenario-id scenario)
                       (che-eval-scenario-category scenario)
                       (che-eval-scenario-fixture-id scenario)))
    (unless (and (stringp field) (not (string-empty-p field)))
      (error "Evaluation scenario identity fields cannot be empty")))
  (unless (and (integerp (che-eval-scenario-revision scenario))
               (> (che-eval-scenario-revision scenario) 0))
    (error "Evaluation scenario revision must be positive"))
  (unless (functionp (che-eval-scenario-function scenario))
    (error "Evaluation scenario requires an executable"))
  scenario)

(defun che-eval-register (scenario &optional replace)
  "Register SCENARIO.  REPLACE permits a nondecreasing revision."
  (che-eval--validate-scenario scenario)
  (let ((old (gethash (che-eval-scenario-id scenario)
                      che-eval--registry)))
    (when (and old (not replace))
      (error "Evaluation scenario already exists: %s"
             (che-eval-scenario-id scenario)))
    (when (and old replace
               (< (che-eval-scenario-revision scenario)
                  (che-eval-scenario-revision old)))
      (error "Evaluation scenario revision cannot move backwards")))
  (puthash (che-eval-scenario-id scenario) scenario che-eval--registry)
  scenario)

(defun che-eval-get (id)
  "Return registered scenario ID, or nil."
  (gethash id che-eval--registry))

(defun che-eval-scenarios (&optional include-live)
  "Return registered scenarios sorted by ID."
  (let (scenarios)
    (maphash
     (lambda (_id scenario)
       (when (or include-live (not (che-eval-scenario-live-p scenario)))
         (push scenario scenarios)))
     che-eval--registry)
    (sort scenarios
          (lambda (left right)
            (string< (che-eval-scenario-id left)
                     (che-eval-scenario-id right))))))

(defun che-eval--fixture-digest (scenario)
  "Return a stable digest for SCENARIO's fixture."
  (secure-hash 'sha256
               (encode-coding-string
                (json-encode (che-eval-scenario-fixture scenario))
                'utf-8)))

(defun che-eval--redact-string (value)
  "Return VALUE with credential-like spans redacted."
  (let ((text value))
    (dolist (pattern che-eval-redact-patterns)
      (setq text (replace-regexp-in-string pattern "[redacted]" text t)))
    text))

(defun che-eval--bounded-scalar (value)
  "Return a redacted and byte-bounded JSON scalar for VALUE."
  (let* ((clean (if (stringp value)
                    (che-eval--redact-string value)
                  value))
         (encoded
          (condition-case nil
              (json-encode clean)
            (error (json-encode (format "%S" clean)))))
         (bytes (string-bytes encoded)))
    (if (<= bytes che-eval-max-value-bytes)
        clean
      `((truncated . t) (originalBytes . ,bytes)))))

(defun che-eval--sanitize-value (value &optional depth)
  "Return a structurally bounded, JSON-safe projection of VALUE.

Container shape and small identity fields remain durable even when a sibling
contains oversized diagnostic text.  DEPTH is internal recursion state."
  (let ((depth (or depth 0)))
    (cond
     ((>= depth che-eval-max-value-depth)
      '((truncated . t) (reason . "maxDepth")))
     ((stringp value) (che-eval--bounded-scalar value))
     ((or (numberp value) (eq value t) (null value)) value)
     ((symbolp value) (che-eval--bounded-scalar (symbol-name value)))
     ((vectorp value)
      (che-eval--sanitize-value (append value nil) depth))
     ((consp value)
      (if (proper-list-p value)
          (let ((items value)
                (alist-p
                 (and value
                      (seq-every-p
                       (lambda (item)
                         (and (consp item)
                              (or (symbolp (car item))
                                  (stringp (car item)))))
                       value)))
                (count 0)
                clean)
            (while (and items (< count che-eval-max-collection-items))
              (let ((item (pop items)))
                (push
                 (if alist-p
                     (cons (car item)
                           (che-eval--sanitize-value
                            (cdr item) (1+ depth)))
                   (che-eval--sanitize-value item (1+ depth)))
                 clean))
              (setq count (1+ count)))
            (when items
              (push (if alist-p
                        `(truncatedCollection
                          (omittedItems . ,(length items)))
                      `((truncated . t)
                        (omittedItems . ,(length items))))
                    clean))
            (nreverse clean))
        (cons (car value)
              (che-eval--sanitize-value (cdr value) (1+ depth)))))
     (t (che-eval--bounded-scalar (format "%S" value))))))

(defun che-eval--normalize-check (check)
  "Validate and sanitize CHECK."
  (unless (che-eval-check-p check)
    (error "Scenario returned a non-check value"))
  (unless (and (stringp (che-eval-check-name check))
               (not (string-empty-p (che-eval-check-name check))))
    (error "Evaluation check name cannot be empty"))
  (setf (che-eval-check-passed check) (and (che-eval-check-passed check) t)
        (che-eval-check-expected check)
        (che-eval--sanitize-value (che-eval-check-expected check))
        (che-eval-check-actual check)
        (che-eval--sanitize-value (che-eval-check-actual check))
        (che-eval-check-detail check)
        (and (che-eval-check-detail check)
             (che-eval--redact-string
              (truncate-string-to-width
               (format "%s" (che-eval-check-detail check)) 512 nil nil t))))
  check)

(defun che-eval--execute (scenario)
  "Execute SCENARIO and return normalized checks."
  (condition-case err
      (let ((checks (funcall (che-eval-scenario-function scenario)
                             (che-eval-scenario-fixture scenario))))
        (unless (listp checks)
          (error "Scenario result must be a list of checks"))
        (mapcar #'che-eval--normalize-check checks))
    (error
     (list (che-eval-check
            "scenario-execution" nil "no error"
            (error-message-string err)
            "The scenario raised; other scenarios may continue.")))))

(defun che-eval--result-file (id)
  "Return the immutable result file for ID."
  (expand-file-name (concat id ".json") che-eval-directory))

(defun che-eval--check-to-json (check)
  "Return JSON-friendly data for CHECK."
  `((name . ,(che-eval-check-name check))
    (passed . ,(if (che-eval-check-passed check) t :json-false))
    (expected . ,(che-eval-check-expected check))
    (actual . ,(che-eval-check-actual check))
    (detail . ,(che-eval-check-detail check))))

(defun che-eval--check-from-json (data)
  "Return a check decoded from DATA."
  (che-eval-check-create-record
   :name (alist-get 'name data)
   :passed (eq t (alist-get 'passed data))
   :expected (alist-get 'expected data)
   :actual (alist-get 'actual data)
   :detail (alist-get 'detail data)))

(defun che-eval--result-to-json (result)
  "Return JSON-friendly data for RESULT."
  `((schemaVersion . ,(che-eval-result-schema-version result))
    (id . ,(che-eval-result-id result))
    (scenarioId . ,(che-eval-result-scenario-id result))
    (scenarioRevision . ,(che-eval-result-scenario-revision result))
    (category . ,(che-eval-result-category result))
    (fixtureId . ,(che-eval-result-fixture-id result))
    (fixtureDigest . ,(che-eval-result-fixture-digest result))
    (startedAt . ,(che-eval-result-started-at result))
    (finishedAt . ,(che-eval-result-finished-at result))
    (durationMs . ,(che-eval-result-duration-ms result))
    (status . ,(symbol-name (che-eval-result-status result)))
    (checks . ,(mapcar #'che-eval--check-to-json
                       (che-eval-result-checks result)))
    (metadata . ,(che-eval--sanitize-value
                  (che-eval-result-metadata result)))))

(defun che-eval-to-json-data (result)
  "Return the bounded public JSON projection of RESULT."
  (unless (che-eval-result-p result)
    (error "Not an evaluation result"))
  (che-eval--result-to-json result))

(defun che-eval-export-json (result)
  "Return bounded JSON text for evaluation RESULT."
  (json-encode (che-eval-to-json-data result)))

(defun che-eval--result-from-json (data)
  "Return an evaluation result decoded from DATA."
  (let ((version (or (alist-get 'schemaVersion data) 0)))
    (unless (= version che-eval-result-schema-version)
      (error "Unsupported evaluation result schema: %s" version))
    (che-eval-result-create-record
     :schema-version version
     :id (alist-get 'id data)
     :scenario-id (alist-get 'scenarioId data)
     :scenario-revision (alist-get 'scenarioRevision data)
     :category (alist-get 'category data)
     :fixture-id (alist-get 'fixtureId data)
     :fixture-digest (alist-get 'fixtureDigest data)
     :started-at (alist-get 'startedAt data)
     :finished-at (alist-get 'finishedAt data)
     :duration-ms (alist-get 'durationMs data)
     :status (intern (alist-get 'status data))
     :checks (mapcar #'che-eval--check-from-json
                     (alist-get 'checks data))
     :metadata (alist-get 'metadata data))))

(defun che-eval-save-result (result)
  "Persist RESULT as an immutable atomic record and return it."
  (make-directory che-eval-directory t)
  (let ((target (che-eval--result-file (che-eval-result-id result))))
    (when (file-exists-p target)
      (error "Evaluation result already exists: %s"
             (che-eval-result-id result)))
    (let ((temp (make-temp-file
                 (expand-file-name ".evaluation-" che-eval-directory))))
      (unwind-protect
          (progn
            (with-temp-file temp
              (let ((coding-system-for-write 'utf-8))
                (insert (json-encode (che-eval--result-to-json result)))))
            (rename-file temp target nil))
        (when (file-exists-p temp)
          (delete-file temp)))))
  result)

(cl-defun che-eval-record-result
    (&key scenario-id scenario-revision category fixture-id fixture-digest
          started-at finished-at status checks metadata id)
  "Create, optionally persist and return one immutable evaluation result.

Identity fields describe the scenario that produced CHECKS.  STATUS defaults
to `passed' only when every normalized check passes.  Callers that run
asynchronously can supply their original STARTED-AT and FINISHED-AT values
without changing the versioned result schema."
  (dolist (field (list scenario-id category fixture-id fixture-digest))
    (unless (and (stringp field) (not (string-empty-p field)))
      (error "Evaluation result identity fields cannot be empty")))
  (unless (and (integerp scenario-revision) (> scenario-revision 0))
    (error "Evaluation result scenario revision must be positive"))
  (unless (listp checks)
    (error "Evaluation result checks must be a list"))
  (let* ((started (or started-at (funcall che-eval-clock-function)))
         (finished (or finished-at (funcall che-eval-clock-function)))
         (normalized (mapcar #'che-eval--normalize-check checks))
         (result
          (che-eval-result-create-record
           :schema-version che-eval-result-schema-version
           :id (or id (funcall che-eval-id-function))
           :scenario-id scenario-id
           :scenario-revision scenario-revision
           :category category
           :fixture-id fixture-id
           :fixture-digest fixture-digest
           :started-at started
           :finished-at finished
           :duration-ms (max 0 (- finished started))
           :status (or status
                       (if (seq-every-p #'che-eval-check-passed normalized)
                           'passed
                         'failed))
           :checks normalized
           :metadata metadata)))
    (when che-eval-auto-save
      (che-eval-save-result result))
    result))

(defun che-eval-run (scenario-or-id &optional metadata)
  "Run SCENARIO-OR-ID, persist its result and return it."
  (let* ((scenario
          (if (che-eval-scenario-p scenario-or-id)
              scenario-or-id
            (or (che-eval-get scenario-or-id)
                (error "Unknown evaluation scenario: %s" scenario-or-id))))
         (_ (che-eval--validate-scenario scenario))
         (started (funcall che-eval-clock-function))
         (checks (che-eval--execute scenario))
         (finished (funcall che-eval-clock-function)))
    (che-eval-record-result
     :scenario-id (che-eval-scenario-id scenario)
     :scenario-revision (che-eval-scenario-revision scenario)
     :category (che-eval-scenario-category scenario)
     :fixture-id (che-eval-scenario-fixture-id scenario)
     :fixture-digest (che-eval--fixture-digest scenario)
     :started-at started
     :finished-at finished
     :checks checks
     :metadata metadata)))

(defun che-eval-run-all (&optional include-live)
  "Run every registered scenario, excluding live checks by default."
  (mapcar #'che-eval-run (che-eval-scenarios include-live)))

(defun che-eval-load-result (file-or-id)
  "Load one evaluation result from FILE-OR-ID."
  (let ((file (if (file-name-absolute-p file-or-id)
                  file-or-id
                (che-eval--result-file file-or-id))))
    (unless (file-exists-p file)
      (error "Evaluation result does not exist: %s" file-or-id))
    (let ((json-object-type 'alist)
          (json-array-type 'list)
          (json-key-type 'symbol))
      (che-eval--result-from-json (json-read-file file)))))

(defun che-eval-results (&optional scenario-id)
  "Return persisted results, optionally limited to SCENARIO-ID."
  (let (results)
    (when (file-directory-p che-eval-directory)
      (dolist (file (directory-files che-eval-directory t "\\.json\\'"))
        (condition-case nil
            (let ((result (che-eval-load-result file)))
              (when (or (null scenario-id)
                        (equal scenario-id
                               (che-eval-result-scenario-id result)))
                (push result results)))
          (error nil))))
    (sort results
          (lambda (left right)
            (if (= (che-eval-result-started-at left)
                   (che-eval-result-started-at right))
                (string< (che-eval-result-id right)
                         (che-eval-result-id left))
              (> (che-eval-result-started-at left)
                 (che-eval-result-started-at right)))))))

(defun che-eval--check-table (result)
  "Return a name-to-check table for RESULT."
  (let ((table (make-hash-table :test 'equal)))
    (dolist (check (che-eval-result-checks result))
      (puthash (che-eval-check-name check) check table))
    table))

(defun che-eval-compare (left right)
  "Compare result LEFT with RIGHT from the same scenario revision."
  (unless (and (equal (che-eval-result-scenario-id left)
                      (che-eval-result-scenario-id right))
               (= (che-eval-result-scenario-revision left)
                  (che-eval-result-scenario-revision right)))
    (error "Evaluation comparison requires the same scenario revision"))
  (let ((lt (che-eval--check-table left))
        (rt (che-eval--check-table right))
        names changed)
    (maphash (lambda (name _check) (cl-pushnew name names :test #'equal)) lt)
    (maphash (lambda (name _check) (cl-pushnew name names :test #'equal)) rt)
    (dolist (name (sort names #'string<))
      (let ((lc (gethash name lt)) (rc (gethash name rt)))
        (unless (and lc rc
                     (eq (che-eval-check-passed lc)
                         (che-eval-check-passed rc))
                     (equal (che-eval-check-actual lc)
                            (che-eval-check-actual rc)))
          (push
           (list (cons 'name name)
                 (cons 'leftPassed (and lc (che-eval-check-passed lc)))
                 (cons 'rightPassed (and rc (che-eval-check-passed rc)))
                 (cons 'leftActual (and lc (che-eval-check-actual lc)))
                 (cons 'rightActual (and rc (che-eval-check-actual rc))))
           changed))))
    `((schemaVersion . ,che-eval-result-schema-version)
      (scenarioId . ,(che-eval-result-scenario-id left))
      (scenarioRevision . ,(che-eval-result-scenario-revision left))
      (statusChanged
       . ,(not (eq (che-eval-result-status left)
                   (che-eval-result-status right))))
      (durationDeltaMs
       . ,(- (che-eval-result-duration-ms right)
             (che-eval-result-duration-ms left)))
      (changedChecks . ,(nreverse changed)))))

(provide 'che-eval)
;;; che-eval.el ends here
