;;; che-real-session-replay.el --- Sanitized session replay metrics -*- lexical-binding: t; -*-

;;; Commentary:

;; Load strictly shaped, aggregate real-session fixtures and derive stable
;; metrics without retaining transcript content or source identities.

;;; Code:

(require 'cl-lib)
(require 'json)
(require 'seq)
(require 'subr-x)

(defconst che-real-session-replay-schema-version 1)
(defconst che-real-session-replay-baseline-schema-version 1)

(defconst che-real-session-replay--top-level-keys
  '(schemaVersion caseId fixtureRevision events acceptance))

(defconst che-real-session-replay--acceptance-keys
  '(requiredPostconditions zeroFingerprints maxWireBytes
    balancedTransitions requiredMetrics))

(defconst che-real-session-replay--event-keys
  '(("message" kind role count)
    ("tool-call" kind name count)
    ("failure" kind fingerprint stage count)
    ("transition" kind entity from to count)
    ("context" kind requests measuredChars measuredBytes maxChars maxBytes)
    ("persistence" kind store records bytes rawDeltaRecords)
    ("postcondition" kind name status)))

(defconst che-real-session-replay--terminal-transition-states
  '("completed" "failed" "canceled" "stopped"))

(defun che-real-session-replay--json-file (file)
  "Read JSON object from FILE as alists and lists."
  (with-temp-buffer
    (insert-file-contents file)
    (goto-char (point-min))
    (json-parse-buffer :object-type 'alist :array-type 'list
                       :null-object nil :false-object :json-false)))

(defun che-real-session-replay--assert-keys (object allowed context)
  "Require OBJECT to contain only ALLOWED keys for CONTEXT."
  (unless (and (listp object) (seq-every-p #'consp object))
    (error "%s must be an object" context))
  (dolist (entry object)
    (unless (memq (car entry) allowed)
      (error "%s contains unsupported field: %s" context (car entry))))
  object)

(defun che-real-session-replay--require-keys (object required context)
  "Require every REQUIRED key to be present in OBJECT for CONTEXT."
  (dolist (key required)
    (unless (assq key object)
      (error "%s is missing required field: %s" context key)))
  object)

(defun che-real-session-replay--safe-string (value context)
  "Validate that VALUE is a bounded identity string for CONTEXT."
  (unless (and (stringp value)
               (not (string-empty-p value))
               (<= (string-bytes value) 160)
               (not (string-match-p "[\n\r]" value))
               (not (string-match-p
                     "\\(?:/Users/\\|https?://\\|@\\||\\)" value)))
    (error "%s must be a bounded non-identifying string" context))
  value)

(defun che-real-session-replay--nonnegative (value context &optional nullable)
  "Validate nonnegative integer VALUE for CONTEXT.

When NULLABLE is non-nil, nil is accepted as unavailable evidence."
  (unless (or (and nullable (null value))
              (and (integerp value) (>= value 0)))
    (error "%s must be a nonnegative integer%s"
           context (if nullable " or null" "")))
  value)

(defun che-real-session-replay--string-list (value context)
  "Validate VALUE as a list of safe strings for CONTEXT."
  (unless (listp value)
    (error "%s must be an array" context))
  (dolist (item value)
    (che-real-session-replay--safe-string item context))
  value)

(defun che-real-session-replay--validate-event (event index)
  "Validate one aggregate EVENT at INDEX."
  (let* ((context (format "event[%d]" index))
         (kind (che-real-session-replay--safe-string
                (alist-get 'kind event) (concat context ".kind")))
         (schema (assoc kind che-real-session-replay--event-keys)))
    (unless schema
      (error "%s has unsupported kind: %s" context kind))
    (che-real-session-replay--assert-keys event (cdr schema) context)
    (che-real-session-replay--require-keys event (cdr schema) context)
    (pcase kind
      ((or "message" "tool-call" "failure")
       (che-real-session-replay--nonnegative
        (alist-get 'count event) (concat context ".count"))
       (when (zerop (alist-get 'count event))
         (error "%s.count must be positive" context)))
      ("transition"
       (che-real-session-replay--nonnegative
        (alist-get 'count event) (concat context ".count"))
       (when (zerop (alist-get 'count event))
         (error "%s.count must be positive" context)))
      ("context"
       (dolist (key '(requests measuredChars maxChars))
         (che-real-session-replay--nonnegative
          (alist-get key event) (format "%s.%s" context key)))
       (dolist (key '(measuredBytes maxBytes))
         (che-real-session-replay--nonnegative
          (alist-get key event) (format "%s.%s" context key) t)))
      ("persistence"
       (dolist (key '(records bytes rawDeltaRecords))
         (che-real-session-replay--nonnegative
          (alist-get key event) (format "%s.%s" context key)))))
    (dolist (key '(role name fingerprint stage entity from to store status))
      (when (assq key event)
        (che-real-session-replay--safe-string
         (alist-get key event) (format "%s.%s" context key))))
    (when (and (equal kind "postcondition")
               (not (member (alist-get 'status event)
                            '("satisfied" "unsatisfied" "unknown"))))
      (error "%s.status is unsupported" context))
    event))

(defun che-real-session-replay-validate (fixture)
  "Validate sanitized replay FIXTURE and return it."
  (che-real-session-replay--assert-keys
   fixture che-real-session-replay--top-level-keys "fixture")
  (che-real-session-replay--require-keys
   fixture che-real-session-replay--top-level-keys "fixture")
  (unless (= (or (alist-get 'schemaVersion fixture) 0)
             che-real-session-replay-schema-version)
    (error "Unsupported real-session replay schema"))
  (unless (string-match-p "\\`RS-[0-9][0-9][0-9]\\'"
                          (che-real-session-replay--safe-string
                           (alist-get 'caseId fixture) "fixture.caseId"))
    (error "Fixture.caseId must use RS-NNN"))
  (unless (and (integerp (alist-get 'fixtureRevision fixture))
               (> (alist-get 'fixtureRevision fixture) 0))
    (error "Fixture.fixtureRevision must be positive"))
  (let ((events (alist-get 'events fixture))
        (acceptance (alist-get 'acceptance fixture)))
    (unless (and (listp events) events)
      (error "Fixture.events must be a nonempty array"))
    (cl-loop for event in events
             for index from 0
             do (che-real-session-replay--validate-event event index))
    (che-real-session-replay--assert-keys
     acceptance che-real-session-replay--acceptance-keys
     "fixture.acceptance")
    (che-real-session-replay--require-keys
     acceptance che-real-session-replay--acceptance-keys
     "fixture.acceptance")
    (dolist (key '(requiredPostconditions zeroFingerprints
                   balancedTransitions requiredMetrics))
      (che-real-session-replay--string-list
       (alist-get key acceptance) (format "fixture.acceptance.%s" key)))
    (che-real-session-replay--nonnegative
     (alist-get 'maxWireBytes acceptance)
     "fixture.acceptance.maxWireBytes" t)
    (unless (= 1 (seq-count (lambda (event)
                              (equal "context" (alist-get 'kind event)))
                            events))
      (error "Fixture.events must contain exactly one context summary"))
    (let ((stores (mapcar (lambda (event) (alist-get 'store event))
                          (seq-filter
                           (lambda (event)
                             (equal "persistence" (alist-get 'kind event)))
                           events)))
          (postconditions
           (mapcar (lambda (event) (alist-get 'name event))
                   (seq-filter
                    (lambda (event)
                      (equal "postcondition" (alist-get 'kind event)))
                    events))))
      (unless (and (equal (sort (copy-sequence stores) #'string<)
                          '("session" "wire"))
                   (= (length stores) (length (delete-dups (copy-sequence stores)))))
        (error "Fixture.events must contain one session and one wire summary"))
      (unless (= (length postconditions)
                 (length (delete-dups (copy-sequence postconditions))))
        (error "Fixture.events contains duplicate postconditions"))))
  fixture)

(defun che-real-session-replay-load (file)
  "Load and validate sanitized replay fixture FILE."
  (che-real-session-replay-validate
   (che-real-session-replay--json-file file)))

(defun che-real-session-replay--increment (table key count)
  "Increment TABLE entry KEY by COUNT."
  (puthash key (+ count (gethash key table 0)) table))

(defun che-real-session-replay--count-records (table key-name)
  "Return sorted records from TABLE using KEY-NAME for each key."
  (let (keys)
    (maphash (lambda (key _count) (push key keys)) table)
    (vconcat
     (mapcar (lambda (key)
               (list (cons key-name key)
                     (cons 'count (gethash key table))))
             (sort keys #'string<)))))

(defun che-real-session-replay-metrics (fixture)
  "Extract stable aggregate metrics from validated FIXTURE."
  (che-real-session-replay-validate fixture)
  (let ((roles (make-hash-table :test 'equal))
        (tools (make-hash-table :test 'equal))
        (failures (make-hash-table :test 'equal))
        (transitions (make-hash-table :test 'equal))
        (messages 0)
        (tool-calls 0)
        context persistence postconditions)
    (dolist (event (alist-get 'events fixture))
      (let ((kind (alist-get 'kind event))
            (count (or (alist-get 'count event) 1)))
        (pcase kind
          ("message"
           (setq messages (+ messages count))
           (che-real-session-replay--increment
            roles (alist-get 'role event) count))
          ("tool-call"
           (setq tool-calls (+ tool-calls count))
           (che-real-session-replay--increment
            tools (alist-get 'name event) count))
          ("failure"
           (che-real-session-replay--increment
            failures
            (format "%s|%s" (alist-get 'stage event)
                    (alist-get 'fingerprint event))
            count))
          ("transition"
           (che-real-session-replay--increment
            transitions
            (format "%s|%s|%s" (alist-get 'entity event)
                    (alist-get 'from event) (alist-get 'to event))
            count))
          ("context" (setq context (copy-tree event)))
          ("persistence" (push (copy-tree event) persistence))
          ("postcondition" (push (copy-tree event) postconditions)))))
    `((messages . ((total . ,messages)
                   (byRole . ,(che-real-session-replay--count-records
                               roles 'role))))
      (toolCalls . ((total . ,tool-calls)
                    (byName . ,(che-real-session-replay--count-records
                                tools 'name))))
      (failureFingerprints
       . ,(vconcat
           (mapcar
            (lambda (record)
              (pcase-let* ((`(,stage ,fingerprint)
                            (split-string (alist-get 'fingerprint record) "|")))
                `((stage . ,stage) (fingerprint . ,fingerprint)
                  (count . ,(alist-get 'count record)))))
            (append (che-real-session-replay--count-records
                     failures 'fingerprint) nil))))
      (stateTransitions
       . ,(vconcat
           (mapcar
            (lambda (record)
              (pcase-let* ((`(,entity ,from ,to)
                            (split-string (alist-get 'transition record) "|")))
                `((entity . ,entity) (from . ,from) (to . ,to)
                  (count . ,(alist-get 'count record)))))
            (append (che-real-session-replay--count-records
                     transitions 'transition) nil))))
      (context . ,(and context
                       (seq-filter
                        (lambda (entry) (not (eq (car entry) 'kind)))
                        context)))
      (persistence . ,(vconcat
                       (sort persistence
                             (lambda (left right)
                               (string< (alist-get 'store left)
                                        (alist-get 'store right))))))
      (postconditions . ,(vconcat
                          (sort postconditions
                                (lambda (left right)
                                  (string< (alist-get 'name left)
                                           (alist-get 'name right)))))))))

(defun che-real-session-replay--failure-count (metrics fingerprint)
  "Return METRICS count for FINGERPRINT."
  (seq-reduce
   (lambda (total item)
     (if (equal fingerprint (alist-get 'fingerprint item))
         (+ total (alist-get 'count item))
       total))
   (append (alist-get 'failureFingerprints metrics) nil)
   0))

(defun che-real-session-replay--postcondition (metrics name)
  "Return METRICS postcondition status for NAME, or missing."
  (let ((record (seq-find
                 (lambda (item) (equal name (alist-get 'name item)))
                 (append (alist-get 'postconditions metrics) nil))))
    (or (and record (alist-get 'status record)) "missing")))

(defun che-real-session-replay--store (metrics name)
  "Return persistence store NAME from METRICS."
  (seq-find (lambda (item) (equal name (alist-get 'store item)))
            (append (alist-get 'persistence metrics) nil)))

(defun che-real-session-replay--balanced-p (metrics entity)
  "Return non-nil when METRICS transitions for ENTITY balance."
  (let ((started 0) (terminal 0))
    (dolist (item (append (alist-get 'stateTransitions metrics) nil))
      (when (equal entity (alist-get 'entity item))
        (when (and (equal "idle" (alist-get 'from item))
                   (equal "running" (alist-get 'to item)))
          (setq started (+ started (alist-get 'count item))))
        (when (and (equal "running" (alist-get 'from item))
                   (member (alist-get 'to item)
                           che-real-session-replay--terminal-transition-states))
          (setq terminal (+ terminal (alist-get 'count item))))))
    (list (and (> started 0) (= started terminal)) started terminal)))

(defun che-real-session-replay--check (name passed expected actual)
  "Return check NAME with PASSED result over EXPECTED and ACTUAL."
  `((name . ,name) (passed . ,(if passed t :json-false))
    (expected . ,expected) (actual . ,actual)))

(defun che-real-session-replay-evaluate (fixture)
  "Evaluate FIXTURE acceptance against its extracted metrics."
  (let* ((metrics (che-real-session-replay-metrics fixture))
         (acceptance (alist-get 'acceptance fixture))
         checks)
    (dolist (name (alist-get 'requiredPostconditions acceptance))
      (let ((actual (che-real-session-replay--postcondition metrics name)))
        (push (che-real-session-replay--check
               (concat "postcondition:" name) (equal actual "satisfied")
               "satisfied" actual)
              checks)))
    (dolist (fingerprint (alist-get 'zeroFingerprints acceptance))
      (let ((actual (che-real-session-replay--failure-count
                     metrics fingerprint)))
        (push (che-real-session-replay--check
               (concat "fingerprint:" fingerprint) (zerop actual) 0 actual)
              checks)))
    (dolist (entity (alist-get 'balancedTransitions acceptance))
      (pcase-let ((`(,passed ,started ,terminal)
                   (che-real-session-replay--balanced-p metrics entity)))
        (push (che-real-session-replay--check
               (concat "transition:" entity) passed started terminal)
              checks)))
    (dolist (name (alist-get 'requiredMetrics acceptance))
      (let ((actual
             (pcase name
               ("context.measuredBytes"
                (alist-get 'measuredBytes (alist-get 'context metrics)))
               (_ nil))))
        (push (che-real-session-replay--check
               (concat "metric:" name) (integerp actual) "recorded" actual)
              checks)))
    (when-let* ((maximum (alist-get 'maxWireBytes acceptance)))
      (let* ((wire (che-real-session-replay--store metrics "wire"))
             (actual (and wire (alist-get 'bytes wire))))
        (push (che-real-session-replay--check
               "wire:max-bytes" (and (integerp actual) (<= actual maximum))
               maximum actual)
              checks)))
    (setq checks (nreverse checks))
    `((caseId . ,(alist-get 'caseId fixture))
      (fixtureRevision . ,(alist-get 'fixtureRevision fixture))
      (status . ,(if (seq-every-p
                      (lambda (check) (eq t (alist-get 'passed check))) checks)
                         "passed" "failed"))
      (metrics . ,metrics)
      (checks . ,(vconcat checks)))))

(defun che-real-session-replay--file-digest (file)
  "Return SHA-256 digest of FILE bytes."
  (with-temp-buffer
    (insert-file-contents-literally file)
    (secure-hash 'sha256 (current-buffer))))

(defun che-real-session-replay-build-baseline (files source-revision)
  "Build deterministic baseline for fixture FILES at SOURCE-REVISION."
  (che-real-session-replay--safe-string source-revision "sourceRevision")
  (let (cases)
    (dolist (file files)
      (let* ((fixture (che-real-session-replay-load file))
             (result (che-real-session-replay-evaluate fixture)))
        (push (append `((fixtureDigest
                         . ,(che-real-session-replay--file-digest file)))
                      result)
              cases)))
    `((schemaVersion . ,che-real-session-replay-baseline-schema-version)
      (sourceRevision . ,source-revision)
      (status . ,(if (seq-every-p
                      (lambda (case) (equal "passed" (alist-get 'status case)))
                      cases)
                         "passed" "failed"))
      (cases . ,(vconcat
                 (sort cases
                       (lambda (left right)
                         (string< (alist-get 'caseId left)
                                  (alist-get 'caseId right)))))))))

(defun che-real-session-replay-write-baseline
    (files source-revision output-file)
  "Write deterministic FILES baseline for SOURCE-REVISION to OUTPUT-FILE."
  (let ((json-encoding-pretty-print t))
    (make-directory (file-name-directory output-file) t)
    (with-temp-file output-file
      (insert (json-encode
               (che-real-session-replay-build-baseline
                files source-revision))
              "\n")))
  output-file)

(provide 'che-real-session-replay)
;;; che-real-session-replay.el ends here
