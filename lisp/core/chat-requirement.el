;;; chat-requirement.el --- Durable requirement admission -*- lexical-binding: t; -*-

;; Copyright (C) 2026 chat.el contributors
;; License: 1PL (One Public License) - https://license.pub/1pl/

;;; Commentary:

;; Requirement admission decides when accepted user input may affect work.  It
;; is deliberately separate from Goal, plan, task and transcript state.

;;; Code:

(require 'cl-lib)
(require 'calendar)
(require 'json)
(require 'seq)
(require 'subr-x)
(require 'chat-session-wire)
(require 'chat-user-input)

(defgroup chat-requirement nil
  "Durable requirement admission and preemption."
  :group 'chat-session)

(defconst chat-requirement-kinds
  '(new-requirement correction clarification priority-change cancel
                    status-question conversation)
  "Accepted requirement intake kinds.")

(defconst chat-requirement-urgencies '(immediate high normal low)
  "Accepted requirement urgency values.")

(defconst chat-requirement-dispositions
  '(preempt block-current queue-after-current merge-current answer-inline no-work)
  "Accepted requirement admission dispositions.")

(defconst chat-requirement-statuses
  '(captured scheduled active completed superseded cancelled rejected)
  "Accepted requirement intake statuses.")

(defconst chat-requirement-classifier-sources
  '(explicit-user deterministic-runtime agent-proposal-confirmed)
  "Accepted requirement classifier sources.")

(defconst chat-requirement-record-fields
  '(intakeId revision sequence sourceInputId sessionId topicId turnId
             receivedAtMs classifiedAtMs title contentDigest kind urgency
             disposition status goalId planId taskId workNoteId fileScopeIds
             dependencyIds conflictIds rationale acceptanceDescription
             evidenceIds classifierSource preemptionClass riskCategory
             deadlineText deadlineAtMs safeCheckpointAtMs safeCheckpointBasis
             preemptedTaskId updatedAtMs)
  "Exact fields in one durable requirement intake record.")

(defconst chat-requirement-index-fields
  '(sessionId total pending lastSequence)
  "Exact fields in the rebuildable requirement index.")

(defconst chat-requirement-preemption-classes
  '(explicit-preempt critical-runtime blocking-correction urgent-deadline
                     normal-follow-up conversation-only)
  "Deterministic requirement admission classes in priority order.")

(defconst chat-requirement-critical-risk-categories
  '(security privacy irreversible-data-loss destructive-write
             credential-exposure broken-running-system)
  "Critical runtime risks that may preempt at a safe boundary.")

(defconst chat-requirement-correction-categories
  '(design target repository acceptance-condition)
  "Correction targets that may invalidate continued work.")

(defconst chat-requirement-critical-evidence-kinds
  '(turn-failed error execution-interrupted execution-retry-refused
                timer-callback-failed workspace-release-refused
                workspace-merge-conflicted)
  "Wire event kinds accepted as critical-runtime evidence.")

(defconst chat-requirement-critical-evidence-by-risk
  '((irreversible-data-loss workspace-release-refused
                            workspace-merge-conflicted)
    (destructive-write workspace-release-refused workspace-merge-conflicted)
    (broken-running-system turn-failed execution-interrupted
                           execution-retry-refused timer-callback-failed))
  "Untagged runtime events that prove one narrow critical risk.
Security, privacy and credential risks require an exact trusted event tag.")

(defconst chat-requirement-safe-checkpoint-bases
  '(model-timeout retry-delay)
  "Runtime-authored bounds accepted for deadline comparison.")

(defconst chat-requirement-safe-checkpoint-max-horizon-ms 3600000
  "Largest runtime checkpoint horizon accepted as deadline evidence.")

(defconst chat-requirement-pending-statuses '(captured scheduled active)
  "Statuses that prevent successful closeout until reconciled.")

(defconst chat-requirement--transitions
  '((captured . (scheduled active completed superseded cancelled rejected))
    (scheduled . (active completed superseded cancelled rejected))
    (active . (completed superseded cancelled rejected))
    (completed . ())
    (superseded . ())
    (cancelled . ())
    (rejected . ()))
  "Allowed requirement status transitions.")

(define-error 'chat-requirement-invalid "Invalid requirement intake")
(define-error 'chat-requirement-not-found "Requirement intake not found")
(define-error 'chat-requirement-stale "Stale requirement intake revision")
(define-error 'chat-requirement-invalid-transition
  "Invalid requirement intake transition")

(cl-defstruct
    (chat-requirement-intake
     (:constructor chat-requirement-intake-create
                   (&key id revision sequence source-input-id session-id topic-id
                         turn-id received-at-ms classified-at-ms title
                         content-digest kind urgency disposition status goal-id
                         plan-id task-id work-note-id file-scope-ids dependency-ids
                         conflict-ids rationale acceptance-description evidence-ids
                         classifier-source preemption-class risk-category
                         deadline-text deadline-at-ms safe-checkpoint-at-ms
                         safe-checkpoint-basis preempted-task-id
                         updated-at-ms)))
  "One revisioned requirement intake."
  id revision sequence source-input-id session-id topic-id turn-id
  received-at-ms classified-at-ms title content-digest kind urgency disposition
  status goal-id plan-id task-id work-note-id file-scope-ids dependency-ids
  conflict-ids rationale acceptance-description evidence-ids classifier-source
  preemption-class risk-category deadline-text deadline-at-ms
  safe-checkpoint-at-ms safe-checkpoint-basis preempted-task-id updated-at-ms)

(defvar chat-requirement--sequences (make-hash-table :test 'equal)
  "Session id to last allocated intake sequence.")

(defun chat-requirement--root ()
  "Return the root directory for requirement intake stores."
  (expand-file-name
   "requirements/"
   (if (boundp 'chat-session-directory)
       (symbol-value 'chat-session-directory)
     (expand-file-name "~/.chat/sessions/"))))

(defun chat-requirement--file (session-or-id)
  "Return the intake stream path for SESSION-OR-ID."
  (let ((session-id (chat-user-input--session-id session-or-id)))
    (expand-file-name (format "%s.jsonl" session-id)
                      (chat-requirement--root))))

(defun chat-requirement--index-file (session-or-id)
  "Return the intake index path for SESSION-OR-ID."
  (let ((session-id (chat-user-input--session-id session-or-id)))
    (expand-file-name (format "%s.index.json" session-id)
                      (chat-requirement--root))))

(defun chat-requirement--known-enum (value allowed)
  "Return VALUE's member of ALLOWED without interning unknown values."
  (cond
   ((memq value allowed) value)
   ((stringp value)
    (seq-find (lambda (candidate)
                (equal value (symbol-name candidate)))
              allowed))))

(defun chat-requirement--enum (value allowed field &optional optional)
  "Return VALUE's member of ALLOWED or reject the unknown FIELD value.
When OPTIONAL is non-nil, nil is accepted."
  (if (and optional (null value))
      nil
    (or (chat-requirement--known-enum value allowed)
        (signal 'chat-requirement-invalid (list field value)))))

(defun chat-requirement--validate-fields (data expected label)
  "Require DATA to contain each EXPECTED field exactly once for LABEL."
  (unless (and (listp data)
               (seq-every-p (lambda (entry) (consp entry)) data))
    (signal 'chat-requirement-invalid (list label "not an object")))
  (let ((actual (mapcar (lambda (entry) (format "%s" (car entry))) data))
        (required (mapcar #'symbol-name expected)))
    (unless (= (length actual) (length required))
      (signal 'chat-requirement-invalid (list label "wrong field count")))
    (dolist (field actual)
      (unless (member field required)
        (signal 'chat-requirement-invalid
                (list label "unknown field" field))))
    (dolist (field required)
      (unless (= 1 (cl-count field actual :test #'equal))
        (signal 'chat-requirement-invalid
                (list label "field must occur exactly once" field)))))
  data)

(defun chat-requirement--bounded (value maximum)
  "Return VALUE as a string bounded to MAXIMUM characters."
  (when value
    (truncate-string-to-width (format "%s" value) maximum nil nil t)))

(defun chat-requirement--title (text)
  "Return a normalized bounded title from TEXT."
  (chat-requirement--bounded
   (replace-regexp-in-string "[[:space:]\n\r]+" " " (string-trim (or text "")))
   120))

(defun chat-requirement-parse-deadline (text)
  "Return strict RFC3339 deadline TEXT as epoch milliseconds.
An explicit `Z' or numeric offset is mandatory; invalid calendar dates signal
`chat-requirement-invalid'."
  (unless (and
           (stringp text)
           (string-match
            (concat
             "\\`\\([0-9]\\{4\\}\\)-\\([0-9]\\{2\\}\\)-\\([0-9]\\{2\\}\\)"
             "T\\([0-9]\\{2\\}\\):\\([0-9]\\{2\\}\\):\\([0-9]\\{2\\}\\)"
             "\\(?:\\.\\([0-9]+\\)\\)?"
             "\\(Z\\|[+-][0-9]\\{2\\}:[0-9]\\{2\\}\\)\\'")
            text))
    (signal 'chat-requirement-invalid (list "deadline" text)))
  (let* ((year (string-to-number (match-string 1 text)))
         (month (string-to-number (match-string 2 text)))
         (day (string-to-number (match-string 3 text)))
         (hour (string-to-number (match-string 4 text)))
         (minute (string-to-number (match-string 5 text)))
         (second (string-to-number (match-string 6 text)))
         (zone (match-string 8 text))
         (zone-hour (if (equal zone "Z") 0
                      (string-to-number (substring zone 1 3))))
         (zone-minute (if (equal zone "Z") 0
                        (string-to-number (substring zone 4 6)))))
    (unless (and (<= 1 month 12)
                 (<= 1 day (calendar-last-day-of-month month year))
                 (<= 0 hour 23) (<= 0 minute 59) (<= 0 second 59)
                 (<= 0 zone-hour 23) (<= 0 zone-minute 59))
      (signal 'chat-requirement-invalid (list "deadline" text)))
    (round (* 1000 (float-time (date-to-time text))))))

(defun chat-requirement--safe-checkpoint (value)
  "Return validated runtime safe-checkpoint VALUE, or nil."
  (let ((now (round (* 1000 (float-time))))
        (at-ms (and (listp value) (plist-get value :at-ms))))
    (when (and (integerp at-ms)
               (>= at-ms now)
               (<= at-ms
                   (+ now chat-requirement-safe-checkpoint-max-horizon-ms))
               (memq (plist-get value :basis)
                     chat-requirement-safe-checkpoint-bases)
               (stringp (plist-get value :task-id))
               (not (string-empty-p (plist-get value :task-id)))
               (pcase (plist-get value :basis)
                 ('model-timeout (eq (plist-get value :phase) 'model-request))
                 ('retry-delay (eq (plist-get value :phase) 'retry-wait))))
      value)))

(defun chat-requirement--new-id ()
  "Return a new requirement intake id."
  (format "intake-%s-%d" (format-time-string "%Y%m%d%H%M%S")
          (random most-positive-fixnum)))

(defun chat-requirement--parse-line (line)
  "Parse one intake LINE, returning nil for a torn line."
  (unless (string-empty-p line)
    (condition-case nil
        (let ((json-object-type 'alist)
              (json-array-type 'list)
              (json-key-type 'symbol))
          (json-read-from-string line))
      (error nil))))

(defun chat-requirement--read-records (session-or-id)
  "Return exact intake revisions for SESSION-OR-ID in append order."
  (let* ((session-id (chat-user-input--session-id session-or-id))
         (file (chat-requirement--file session-id))
         records)
    (when (file-exists-p file)
      (with-temp-buffer
        (insert-file-contents file)
        (goto-char (point-min))
        (while (not (eobp))
          (let* ((line-end (line-end-position))
                 (record
                  (chat-requirement--parse-line
                   (buffer-substring-no-properties
                    (line-beginning-position) line-end))))
            (cond
             (record
              (chat-requirement--from-record record session-id)
              (push record records))
             ((= line-end (point-max)) nil)
             (t
              (signal 'chat-requirement-invalid
                      (list "invalid requirement line" file
                            (line-number-at-pos))))))
          (forward-line 1))))
    (nreverse records)))

(defun chat-requirement--last-sequence (session-or-id)
  "Return the last durable intake sequence for SESSION-OR-ID."
  (let ((last 0))
    (dolist (record (chat-requirement--read-records session-or-id))
      (setq last (max last (or (alist-get 'sequence record) 0))))
    last))

(defun chat-requirement--next-sequence (session-or-id)
  "Return the next intake sequence for SESSION-OR-ID."
  (let* ((session-id (chat-user-input--session-id session-or-id))
         (last (or (gethash session-id chat-requirement--sequences)
                   (puthash session-id
                            (chat-requirement--last-sequence session-id)
                            chat-requirement--sequences))))
    (puthash session-id (1+ last) chat-requirement--sequences)))

(defun chat-requirement--to-record (intake)
  "Return the JSON record for INTAKE."
  `((intakeId . ,(chat-requirement-intake-id intake))
    (revision . ,(chat-requirement-intake-revision intake))
    (sequence . ,(chat-requirement-intake-sequence intake))
    (sourceInputId . ,(chat-requirement-intake-source-input-id intake))
    (sessionId . ,(chat-requirement-intake-session-id intake))
    (topicId . ,(chat-requirement-intake-topic-id intake))
    (turnId . ,(chat-requirement-intake-turn-id intake))
    (receivedAtMs . ,(chat-requirement-intake-received-at-ms intake))
    (classifiedAtMs . ,(chat-requirement-intake-classified-at-ms intake))
    (title . ,(chat-requirement-intake-title intake))
    (contentDigest . ,(chat-requirement-intake-content-digest intake))
    (kind . ,(symbol-name (chat-requirement-intake-kind intake)))
    (urgency . ,(symbol-name (chat-requirement-intake-urgency intake)))
    (disposition . ,(symbol-name (chat-requirement-intake-disposition intake)))
    (status . ,(symbol-name (chat-requirement-intake-status intake)))
    (goalId . ,(chat-requirement-intake-goal-id intake))
    (planId . ,(chat-requirement-intake-plan-id intake))
    (taskId . ,(chat-requirement-intake-task-id intake))
    (workNoteId . ,(chat-requirement-intake-work-note-id intake))
    (fileScopeIds . ,(chat-requirement-intake-file-scope-ids intake))
    (dependencyIds . ,(chat-requirement-intake-dependency-ids intake))
    (conflictIds . ,(chat-requirement-intake-conflict-ids intake))
    (rationale . ,(chat-requirement-intake-rationale intake))
    (acceptanceDescription .
                           ,(chat-requirement-intake-acceptance-description intake))
    (evidenceIds . ,(chat-requirement-intake-evidence-ids intake))
    (classifierSource .
                      ,(symbol-name
                        (chat-requirement-intake-classifier-source intake)))
    (preemptionClass .
                     ,(symbol-name
                       (chat-requirement-intake-preemption-class intake)))
    (riskCategory . ,(when (chat-requirement-intake-risk-category intake)
                       (symbol-name
                        (chat-requirement-intake-risk-category intake))))
    (deadlineText . ,(chat-requirement-intake-deadline-text intake))
    (deadlineAtMs . ,(chat-requirement-intake-deadline-at-ms intake))
    (safeCheckpointAtMs .
                        ,(chat-requirement-intake-safe-checkpoint-at-ms intake))
    (safeCheckpointBasis .
                         ,(when
                              (chat-requirement-intake-safe-checkpoint-basis intake)
                            (symbol-name
                             (chat-requirement-intake-safe-checkpoint-basis intake))))
    (preemptedTaskId . ,(chat-requirement-intake-preempted-task-id intake))
    (updatedAtMs . ,(chat-requirement-intake-updated-at-ms intake))))

(defun chat-requirement--from-record (record &optional expected-session-id)
  "Return an intake decoded from exact RECORD owned by EXPECTED-SESSION-ID."
  (chat-requirement--validate-fields
   record chat-requirement-record-fields "requirement record")
  (let ((session-id (alist-get 'sessionId record)))
    (unless (and (chat-user-input--safe-id-p (alist-get 'intakeId record))
                 (chat-user-input--safe-id-p session-id)
                 (or (null expected-session-id)
                     (equal expected-session-id session-id))
                 (integerp (alist-get 'revision record))
                 (> (alist-get 'revision record) 0)
                 (integerp (alist-get 'sequence record))
                 (> (alist-get 'sequence record) 0))
      (signal 'chat-requirement-invalid (list "record identity" record)))
    (chat-requirement-intake-create
     :id (alist-get 'intakeId record)
     :revision (alist-get 'revision record)
     :sequence (alist-get 'sequence record)
     :source-input-id (alist-get 'sourceInputId record)
     :session-id (alist-get 'sessionId record)
     :topic-id (alist-get 'topicId record)
     :turn-id (alist-get 'turnId record)
     :received-at-ms (alist-get 'receivedAtMs record)
     :classified-at-ms (alist-get 'classifiedAtMs record)
     :title (alist-get 'title record)
     :content-digest (alist-get 'contentDigest record)
     :kind (chat-requirement--enum
            (alist-get 'kind record) chat-requirement-kinds "kind")
     :urgency (chat-requirement--enum
               (alist-get 'urgency record) chat-requirement-urgencies "urgency")
     :disposition (chat-requirement--enum
                   (alist-get 'disposition record)
                   chat-requirement-dispositions "disposition")
     :status (chat-requirement--enum
              (alist-get 'status record) chat-requirement-statuses "status")
     :goal-id (alist-get 'goalId record)
     :plan-id (alist-get 'planId record)
     :task-id (alist-get 'taskId record)
     :work-note-id (alist-get 'workNoteId record)
     :file-scope-ids (alist-get 'fileScopeIds record)
     :dependency-ids (alist-get 'dependencyIds record)
     :conflict-ids (alist-get 'conflictIds record)
     :rationale (alist-get 'rationale record)
     :acceptance-description (alist-get 'acceptanceDescription record)
     :evidence-ids (alist-get 'evidenceIds record)
     :classifier-source
     (chat-requirement--enum
      (alist-get 'classifierSource record)
      chat-requirement-classifier-sources "classifierSource")
     :preemption-class
     (chat-requirement--enum
      (alist-get 'preemptionClass record)
      chat-requirement-preemption-classes "preemptionClass")
     :risk-category
     (chat-requirement--enum
      (alist-get 'riskCategory record)
      (append chat-requirement-critical-risk-categories
              chat-requirement-correction-categories)
      "riskCategory" t)
     :deadline-text (alist-get 'deadlineText record)
     :deadline-at-ms (alist-get 'deadlineAtMs record)
     :safe-checkpoint-at-ms (alist-get 'safeCheckpointAtMs record)
     :safe-checkpoint-basis
     (chat-requirement--enum
      (alist-get 'safeCheckpointBasis record)
      chat-requirement-safe-checkpoint-bases "safeCheckpointBasis" t)
     :preempted-task-id (alist-get 'preemptedTaskId record)
     :updated-at-ms (alist-get 'updatedAtMs record))))

(defun chat-requirement-list (session-or-id &optional statuses)
  "Return latest intakes for SESSION-OR-ID, optionally limited to STATUSES."
  (let ((latest (make-hash-table :test 'equal)))
    (dolist (record (chat-requirement--read-records session-or-id))
      (puthash (alist-get 'intakeId record) record latest))
    (let (result)
      (maphash
       (lambda (_id record)
         (let ((intake (chat-requirement--from-record record)))
           (when (or (null statuses)
                     (memq (chat-requirement-intake-status intake) statuses))
             (push intake result))))
       latest)
      (sort result
            (lambda (left right)
              (< (chat-requirement-intake-sequence left)
                 (chat-requirement-intake-sequence right)))))))

(defun chat-requirement-get (session-or-id intake-id)
  "Return INTAKE-ID from SESSION-OR-ID, or nil."
  (seq-find (lambda (intake)
              (equal intake-id (chat-requirement-intake-id intake)))
            (chat-requirement-list session-or-id)))

(defun chat-requirement--atomic-json-write (file value)
  "Atomically write JSON VALUE to FILE."
  (let* ((directory (file-name-directory file))
         (temp nil)
         (json-encoding-pretty-print t))
    (make-directory directory t)
    (setq temp (make-temp-file (expand-file-name ".requirements-" directory)
                               nil ".json"))
    (unwind-protect
        (progn
          (with-temp-file temp
            (insert (json-encode value) "\n"))
          (rename-file temp file t))
      (when (and temp (file-exists-p temp))
        (delete-file temp)))))

(defun chat-requirement--read-json (file)
  "Read JSON FILE as an alist, or nil when absent or invalid."
  (when (file-exists-p file)
    (condition-case nil
        (with-temp-buffer
          (insert-file-contents file)
          (let ((json-object-type 'alist)
                (json-array-type 'list)
                (json-key-type 'symbol))
            (json-read-from-string (buffer-string))))
      (error nil))))

(defun chat-requirement--rebuild-index (session-or-id)
  "Rebuild and return the intake index for SESSION-OR-ID."
  (let* ((session-id (chat-user-input--session-id session-or-id))
         (all (chat-requirement-list session-id))
         (pending (seq-filter
                   (lambda (intake)
                     (memq (chat-requirement-intake-status intake)
                           chat-requirement-pending-statuses))
                   all))
         (index
          `((sessionId . ,session-id)
            (total . ,(length all))
            (pending . ,(length pending))
            (lastSequence . ,(if all
                                 (apply #'max
                                        (mapcar
                                         #'chat-requirement-intake-sequence
                                         all))
                               0)))))
    (chat-requirement--atomic-json-write
     (chat-requirement--index-file session-id) index)
    index))

(defun chat-requirement--index (session-or-id expected-last)
  "Return SESSION-OR-ID index matching EXPECTED-LAST, rebuilding if needed."
  (let* ((session-id (chat-user-input--session-id session-or-id))
         (index (chat-requirement--read-json
                 (chat-requirement--index-file session-id))))
    (if (and
         (condition-case nil
             (progn
               (chat-requirement--validate-fields
                index chat-requirement-index-fields "requirement index")
               t)
           (chat-requirement-invalid nil))
         (equal (alist-get 'sessionId index) session-id)
         (integerp (alist-get 'total index))
         (integerp (alist-get 'pending index))
         (integerp (alist-get 'lastSequence index))
         (= (alist-get 'lastSequence index) expected-last))
        index
      (chat-requirement--rebuild-index session-id))))

(defun chat-requirement--pending-status-p (status)
  "Return non-nil when STATUS is an unreconciled intake status."
  (memq status chat-requirement-pending-statuses))

(defun chat-requirement--advance-index
    (session-or-id intake previous-status index)
  "Advance SESSION-OR-ID INDEX for INTAKE after PREVIOUS-STATUS."
  (let ((index (copy-tree index))
        (status (chat-requirement-intake-status intake)))
    (setf (alist-get 'lastSequence index)
          (chat-requirement-intake-sequence intake))
    (when (= (chat-requirement-intake-revision intake) 1)
      (setf (alist-get 'total index) (1+ (or (alist-get 'total index) 0))))
    (cond
     ((and (not (chat-requirement--pending-status-p previous-status))
           (chat-requirement--pending-status-p status))
      (setf (alist-get 'pending index)
            (1+ (or (alist-get 'pending index) 0))))
     ((and (chat-requirement--pending-status-p previous-status)
           (not (chat-requirement--pending-status-p status)))
      (setf (alist-get 'pending index)
            (max 0 (1- (or (alist-get 'pending index) 0))))))
    (chat-requirement--atomic-json-write
     (chat-requirement--index-file session-or-id) index)))

(defun chat-requirement--append
    (session-or-id intake event-kind &optional previous-status)
  "Append INTAKE for SESSION-OR-ID and emit EVENT-KIND.
PREVIOUS-STATUS updates the bounded index without rescanning the stream."
  (let* ((session-id (chat-user-input--session-id session-or-id))
         (file (chat-requirement--file session-id))
         (line (concat (json-encode (chat-requirement--to-record intake)) "\n"))
         (index (chat-requirement--index
                 session-id
                 (1- (chat-requirement-intake-sequence intake))))
         (coding-system-for-write 'utf-8))
    (make-directory (file-name-directory file) t)
    (write-region line nil file t 'silent)
    (chat-requirement--advance-index
     session-id intake previous-status index)
    (chat-session-wire-record
     session-id event-kind
     `((intake_id . ,(chat-requirement-intake-id intake))
       (revision . ,(chat-requirement-intake-revision intake))
       (source_input_id . ,(chat-requirement-intake-source-input-id intake))
       (kind . ,(symbol-name (chat-requirement-intake-kind intake)))
       (urgency . ,(symbol-name (chat-requirement-intake-urgency intake)))
       (disposition .
                    ,(symbol-name
                      (chat-requirement-intake-disposition intake)))
       (preemption_class .
                         ,(symbol-name
                           (chat-requirement-intake-preemption-class intake)))
       (risk_category .
                      ,(when (chat-requirement-intake-risk-category intake)
                         (symbol-name
                          (chat-requirement-intake-risk-category intake))))
       (deadline_at_ms . ,(chat-requirement-intake-deadline-at-ms intake))
       (safe_checkpoint_at_ms .
                              ,(chat-requirement-intake-safe-checkpoint-at-ms intake))
       (safe_checkpoint_basis .
                              ,(when
                                   (chat-requirement-intake-safe-checkpoint-basis
                                    intake)
                                 (symbol-name
                                  (chat-requirement-intake-safe-checkpoint-basis
                                   intake))))
       (preempted_task_id .
                          ,(chat-requirement-intake-preempted-task-id intake))
       (status . ,(symbol-name (chat-requirement-intake-status intake)))))
    intake))

(cl-defun chat-requirement-classify
    (&key active-run send-mode command-name control model-dispatch-p
          defer-completion-p deadline-text safe-checkpoint)
  "Return a validated deterministic admission classification.
Only typed dispatch facts participate; user prose is never scored for urgency."
  (let* ((command-name (and command-name (downcase command-name)))
         (deadline-at-ms
          (and (equal command-name "deadline")
               (chat-requirement-parse-deadline deadline-text)))
         (checkpoint (chat-requirement--safe-checkpoint safe-checkpoint))
         (urgent-deadline-p
          (and active-run model-dispatch-p deadline-at-ms checkpoint
               (<= deadline-at-ms (plist-get checkpoint :at-ms))))
         (stop-p (memq control '(stop cancel)))
         (status-p (member command-name '("status" "context")))
         (derived
          (cond
           (stop-p
            '(cancel immediate preempt active
                     "explicit stop or cancel command" explicit-user
                     explicit-preempt))
           (urgent-deadline-p
            '(new-requirement high preempt scheduled
                              "deadline precedes bounded runtime safe checkpoint"
                              deterministic-runtime urgent-deadline))
           (status-p
            `(status-question normal answer-inline
                              ,(if defer-completion-p 'captured 'completed)
                              "read-only status request" deterministic-runtime
                              conversation-only))
           ((not model-dispatch-p)
            `(conversation normal no-work
                           ,(if defer-completion-p 'captured 'completed)
                           "local command with no model work"
                           deterministic-runtime conversation-only))
           ((and active-run (eq send-mode 'interrupt))
            '(correction immediate preempt active
                         "explicit interrupt send mode" explicit-user
                         explicit-preempt))
           ((and active-run (eq send-mode 'queue))
            '(new-requirement normal queue-after-current scheduled
                              "ordinary follow-up waits for current work"
                              explicit-user normal-follow-up))
           (active-run
            '(clarification normal merge-current active
                            "append at the next model continuation"
                            explicit-user normal-follow-up))
           (t
            '(new-requirement normal merge-current active
                              "new work entered normal dispatch"
                              deterministic-runtime normal-follow-up))))
         (kind (nth 0 derived))
         (urgency (nth 1 derived))
         (disposition (nth 2 derived))
         (status (nth 3 derived))
         (rationale (nth 4 derived))
         (classifier-source (nth 5 derived))
         (preemption-class (nth 6 derived)))
    (unless (memq kind chat-requirement-kinds)
      (signal 'chat-requirement-invalid (list "kind" kind)))
    (unless (memq urgency chat-requirement-urgencies)
      (signal 'chat-requirement-invalid (list "urgency" urgency)))
    (unless (memq disposition chat-requirement-dispositions)
      (signal 'chat-requirement-invalid (list "disposition" disposition)))
    (unless (memq status chat-requirement-statuses)
      (signal 'chat-requirement-invalid (list "status" status)))
    (unless (memq preemption-class chat-requirement-preemption-classes)
      (signal 'chat-requirement-invalid
              (list "preemptionClass" preemption-class)))
    (list :kind kind :urgency urgency :disposition disposition :status status
          :rationale (chat-requirement--bounded rationale 240)
          :classifier-source classifier-source
          :preemption-class preemption-class
          :deadline-text deadline-text :deadline-at-ms deadline-at-ms
          :safe-checkpoint-at-ms (and urgent-deadline-p
                                      (plist-get checkpoint :at-ms))
          :safe-checkpoint-basis (and urgent-deadline-p
                                      (plist-get checkpoint :basis))
          :preempted-task-id (and urgent-deadline-p
                                  (plist-get checkpoint :task-id)))))

(cl-defun chat-requirement-admit
    (session-or-id input-entry
                   &key active-run send-mode command-name control model-dispatch-p
                   defer-completion-p goal-id plan-id task-id work-note-id
                   file-scope-ids dependency-ids conflict-ids
                   acceptance-description evidence-ids deadline-text
                   safe-checkpoint)
  "Admit INPUT-ENTRY into SESSION-OR-ID using CLASSIFICATION.
Returns one durable `chat-requirement-intake'."
  (unless (chat-user-input-entry-p input-entry)
    (signal 'chat-requirement-invalid (list "sourceInput" input-entry)))
  (let* ((session-id (chat-user-input--session-id session-or-id))
         (classification
          (chat-requirement-classify
           :active-run active-run :send-mode send-mode :command-name command-name
           :control control :model-dispatch-p model-dispatch-p
           :defer-completion-p defer-completion-p
           :deadline-text deadline-text :safe-checkpoint safe-checkpoint))
         (now (round (* 1000 (float-time))))
         (intake
          (chat-requirement-intake-create
           :id (chat-requirement--new-id) :revision 1
           :sequence (chat-requirement--next-sequence session-id)
           :source-input-id (chat-user-input-entry-id input-entry)
           :session-id session-id
           :topic-id (chat-user-input-entry-topic-id input-entry)
           :turn-id (chat-user-input-entry-turn-id input-entry)
           :received-at-ms (chat-user-input-entry-received-at-ms input-entry)
           :classified-at-ms now
           :title (chat-requirement--title
                   (chat-user-input-entry-text input-entry))
           :content-digest (chat-user-input-entry-content-digest input-entry)
           :kind (plist-get classification :kind)
           :urgency (plist-get classification :urgency)
           :disposition (plist-get classification :disposition)
           :status (plist-get classification :status)
           :goal-id (or goal-id (chat-user-input-entry-goal-id input-entry))
           :plan-id (or plan-id (chat-user-input-entry-plan-id input-entry))
           :task-id (or task-id (chat-user-input-entry-task-id input-entry))
           :work-note-id work-note-id :file-scope-ids file-scope-ids
           :dependency-ids dependency-ids :conflict-ids conflict-ids
           :rationale (plist-get classification :rationale)
           :acceptance-description
           (chat-requirement--bounded acceptance-description 500)
           :evidence-ids evidence-ids
           :classifier-source (plist-get classification :classifier-source)
           :preemption-class (plist-get classification :preemption-class)
           :deadline-text (plist-get classification :deadline-text)
           :deadline-at-ms (plist-get classification :deadline-at-ms)
           :safe-checkpoint-at-ms
           (plist-get classification :safe-checkpoint-at-ms)
           :safe-checkpoint-basis
           (plist-get classification :safe-checkpoint-basis)
           :preempted-task-id (plist-get classification :preempted-task-id)
           :updated-at-ms now)))
    (chat-requirement--append session-id intake 'requirement-admitted)
    (chat-user-input-transition
     session-id
     (chat-user-input-entry-id input-entry)
     (chat-user-input-entry-revision input-entry)
     (chat-user-input-entry-outcome input-entry)
     :intake-id (chat-requirement-intake-id intake))
    intake))

(cl-defun chat-requirement-transition
    (session-or-id intake-id expected-revision status
                   &key disposition rationale evidence-ids)
  "Transition INTAKE-ID from EXPECTED-REVISION to STATUS."
  (let* ((session-id (chat-user-input--session-id session-or-id))
         (current (chat-requirement-get session-id intake-id)))
    (unless current
      (signal 'chat-requirement-not-found (list intake-id)))
    (unless (= expected-revision (chat-requirement-intake-revision current))
      (signal 'chat-requirement-stale
              (list intake-id expected-revision
                    (chat-requirement-intake-revision current))))
    (unless (memq status
                  (alist-get (chat-requirement-intake-status current)
                             chat-requirement--transitions))
      (signal 'chat-requirement-invalid-transition
              (list (chat-requirement-intake-status current) status)))
    (when (and disposition
               (not (memq disposition chat-requirement-dispositions)))
      (signal 'chat-requirement-invalid (list "disposition" disposition)))
    (let ((next (copy-chat-requirement-intake current)))
      (setf (chat-requirement-intake-revision next) (1+ expected-revision)
            (chat-requirement-intake-sequence next)
            (chat-requirement--next-sequence session-id)
            (chat-requirement-intake-status next) status
            (chat-requirement-intake-updated-at-ms next)
            (round (* 1000 (float-time))))
      (when disposition
        (setf (chat-requirement-intake-disposition next) disposition))
      (when rationale
        (setf (chat-requirement-intake-rationale next)
              (chat-requirement--bounded rationale 240)))
      (when evidence-ids
        (setf (chat-requirement-intake-evidence-ids next) evidence-ids))
      (chat-requirement--append
       session-id next 'requirement-transitioned
       (chat-requirement-intake-status current)))))

(defun chat-requirement--wire-event (session-id evidence-id)
  "Return EVIDENCE-ID from SESSION-ID's durable wire, or nil."
  (and (stringp evidence-id)
       (not (string-empty-p evidence-id))
       (seq-find
        (lambda (record)
          (equal evidence-id (alist-get 'event_id record)))
        (chat-session-wire-read-all session-id))))

(defun chat-requirement--event-owned-by-task-p (record task-id)
  "Return non-nil when wire RECORD is scoped to Agent TASK-ID."
  (or (equal task-id (alist-get 'task_id record))
      (equal task-id (alist-get 'agent_task_id record))))

(defun chat-requirement--wire-risk-category (record)
  "Return the declared risk category from wire RECORD, or nil."
  (chat-requirement--known-enum
   (or (alist-get 'risk_category record)
       (alist-get 'riskCategory record)
       (when-let ((payload (alist-get 'payload record)))
         (or (alist-get 'risk_category payload)
             (alist-get 'riskCategory payload))))
   (append chat-requirement-critical-risk-categories
           chat-requirement-correction-categories)))

(defun chat-requirement--valid-critical-evidence-p
    (session-id task-id evidence-id risk-category)
  "Return non-nil when EVIDENCE-ID proves RISK-CATEGORY for TASK-ID."
  (when-let ((record (chat-requirement--wire-event session-id evidence-id)))
    (let* ((kind (chat-requirement--known-enum
                  (alist-get 'kind record)
                  chat-requirement-critical-evidence-kinds))
           (declared-risk (chat-requirement--wire-risk-category record))
           (untyped-kinds
            (cdr (assq risk-category
                       chat-requirement-critical-evidence-by-risk))))
      (and (memq kind chat-requirement-critical-evidence-kinds)
           (chat-requirement--event-owned-by-task-p record task-id)
           (if declared-risk
               (eq declared-risk risk-category)
             (memq kind untyped-kinds))))))

(defun chat-requirement--valid-conflict-id-p (intake conflict-id)
  "Return non-nil when CONFLICT-ID names INTAKE's governed scope."
  (and (stringp conflict-id)
       (member conflict-id
               (delq nil
                     (list (chat-requirement-intake-task-id intake)
                           (chat-requirement-intake-plan-id intake)
                           (chat-requirement-intake-goal-id intake))))))

(defun chat-requirement--same-policy-p
    (intake preemption-class risk-category rationale evidence-ids conflict-ids)
  "Return non-nil when INTAKE already has the exact proposed policy facts."
  (and (eq preemption-class
           (chat-requirement-intake-preemption-class intake))
       (eq risk-category (chat-requirement-intake-risk-category intake))
       (equal (chat-requirement--bounded rationale 240)
              (chat-requirement-intake-rationale intake))
       (equal evidence-ids (chat-requirement-intake-evidence-ids intake))
       (equal conflict-ids (chat-requirement-intake-conflict-ids intake))))

(cl-defun chat-requirement-confirm-preemption
    (session-or-id intake-id expected-revision preemption-class rationale
                   &key risk-category evidence-ids conflict-ids)
  "Confirm a scoped Agent preemption proposal for INTAKE-ID.

Only `critical-runtime' and `blocking-correction' are accepted here.  Explicit
user control is classified at admission, while normal input cannot acquire
priority from wording, recency or repetition.  Exact replay is idempotent."
  (let* ((session-id (chat-user-input--session-id session-or-id))
         (current (chat-requirement-get session-id intake-id))
         (rationale (chat-requirement--bounded rationale 240)))
    (unless current
      (signal 'chat-requirement-not-found (list intake-id)))
    (when (chat-requirement--same-policy-p
           current preemption-class risk-category rationale
           evidence-ids conflict-ids)
      (cl-return-from chat-requirement-confirm-preemption current))
    (unless (= expected-revision (chat-requirement-intake-revision current))
      (signal 'chat-requirement-stale
              (list intake-id expected-revision
                    (chat-requirement-intake-revision current))))
    (unless (memq (chat-requirement-intake-status current)
                  chat-requirement-pending-statuses)
      (signal 'chat-requirement-invalid-transition
              (list (chat-requirement-intake-status current)
                    preemption-class)))
    (unless (and (stringp rationale) (not (string-blank-p rationale)))
      (signal 'chat-requirement-invalid (list "rationale" rationale)))
    (pcase preemption-class
      ('critical-runtime
       (unless (memq risk-category chat-requirement-critical-risk-categories)
         (signal 'chat-requirement-invalid
                 (list "critical riskCategory" risk-category)))
       (unless (and evidence-ids
                    (seq-every-p
                     (lambda (id)
                       (chat-requirement--valid-critical-evidence-p
                        session-id (chat-requirement-intake-task-id current) id
                        risk-category))
                     evidence-ids))
         (signal 'chat-requirement-invalid
                 (list "critical evidenceIds" evidence-ids))))
      ('blocking-correction
       (unless (memq risk-category chat-requirement-correction-categories)
         (signal 'chat-requirement-invalid
                 (list "correction riskCategory" risk-category)))
       (unless (and conflict-ids
                    (seq-every-p
                     (lambda (id)
                       (chat-requirement--valid-conflict-id-p current id))
                     conflict-ids))
         (signal 'chat-requirement-invalid
                 (list "conflictIds" conflict-ids))))
      (_
       (signal 'chat-requirement-invalid
               (list "preemptionClass" preemption-class))))
    (let ((next (copy-chat-requirement-intake current)))
      (setf (chat-requirement-intake-revision next) (1+ expected-revision)
            (chat-requirement-intake-sequence next)
            (chat-requirement--next-sequence session-id)
            (chat-requirement-intake-kind next)
            (if (eq preemption-class 'blocking-correction)
                'correction
              (chat-requirement-intake-kind current))
            (chat-requirement-intake-urgency next)
            (if (eq preemption-class 'critical-runtime) 'immediate 'high)
            (chat-requirement-intake-disposition next)
            (if (eq preemption-class 'critical-runtime) 'preempt 'block-current)
            (chat-requirement-intake-rationale next) rationale
            (chat-requirement-intake-evidence-ids next) evidence-ids
            (chat-requirement-intake-conflict-ids next) conflict-ids
            (chat-requirement-intake-classifier-source next)
            'agent-proposal-confirmed
            (chat-requirement-intake-preemption-class next) preemption-class
            (chat-requirement-intake-risk-category next) risk-category
            (chat-requirement-intake-classified-at-ms next)
            (round (* 1000 (float-time)))
            (chat-requirement-intake-updated-at-ms next)
            (round (* 1000 (float-time))))
      (chat-requirement--append
       session-id next 'requirement-preemption-confirmed
       (chat-requirement-intake-status current)))))

(defun chat-requirement-link-task
    (session-or-id intake-id expected-revision task-id)
  "Link INTAKE-ID at EXPECTED-REVISION to durable TASK-ID.
The intake status is unchanged; the new revision makes the ownership link
auditable before model execution begins."
  (unless (and (stringp task-id) (not (string-empty-p task-id)))
    (signal 'chat-requirement-invalid (list "taskId" task-id)))
  (let* ((session-id (chat-user-input--session-id session-or-id))
         (current (chat-requirement-get session-id intake-id)))
    (unless current
      (signal 'chat-requirement-not-found (list intake-id)))
    (unless (= expected-revision (chat-requirement-intake-revision current))
      (signal 'chat-requirement-stale
              (list intake-id expected-revision
                    (chat-requirement-intake-revision current))))
    (when (and (chat-requirement-intake-task-id current)
               (not (equal task-id
                           (chat-requirement-intake-task-id current))))
      (signal 'chat-requirement-invalid
              (list "taskId already linked"
                    (chat-requirement-intake-task-id current) task-id)))
    (if (equal task-id (chat-requirement-intake-task-id current))
        current
      (let ((next (copy-chat-requirement-intake current)))
        (setf (chat-requirement-intake-revision next) (1+ expected-revision)
              (chat-requirement-intake-sequence next)
              (chat-requirement--next-sequence session-id)
              (chat-requirement-intake-task-id next) task-id
              (chat-requirement-intake-updated-at-ms next)
              (round (* 1000 (float-time))))
        (chat-requirement--append
         session-id next 'requirement-transitioned
         (chat-requirement-intake-status current))))))

(defun chat-requirement-for-task (session-or-id task-id)
  "Return every latest intake owned by TASK-ID in admission order."
  (unless (and (stringp task-id) (not (string-empty-p task-id)))
    (signal 'chat-requirement-invalid (list "taskId" task-id)))
  (seq-filter
   (lambda (intake)
     (equal task-id (chat-requirement-intake-task-id intake)))
   (chat-requirement-list session-or-id)))

(defun chat-requirement-blocker-for-task (session-or-id task-id)
  "Return the highest-priority pending blocker owned by TASK-ID, or nil."
  (seq-find
   (lambda (intake)
     (and (equal task-id
                 (if (eq (chat-requirement-intake-preemption-class intake)
                         'urgent-deadline)
                     (chat-requirement-intake-preempted-task-id intake)
                   (chat-requirement-intake-task-id intake)))
          (memq (chat-requirement-intake-disposition intake)
                '(preempt block-current))))
   (chat-requirement-pending session-or-id)))

(defun chat-requirement-settle-task
    (session-or-id task-id status rationale)
  "Settle every intake owned by TASK-ID to terminal STATUS.

STATUS must be `completed' or `cancelled'.  All current intake revisions are
preflighted before the first write, so a deterministic ownership or transition
conflict cannot leave only part of the task's requirements settled."
  (unless (memq status '(completed cancelled))
    (signal 'chat-requirement-invalid (list "settlement status" status)))
  (let ((intakes (chat-requirement-for-task session-or-id task-id)))
    (dolist (intake intakes)
      (let ((current-status (chat-requirement-intake-status intake)))
        (unless (or
                 (eq current-status status)
                 (memq status
                       (alist-get current-status
                                  chat-requirement--transitions)))
          (signal 'chat-requirement-invalid-transition
                  (list current-status status
                        (chat-requirement-intake-id intake))))))
    (mapcar
     (lambda (intake)
       (if (eq (chat-requirement-intake-status intake) status)
           intake
         (chat-requirement-transition
          session-or-id
          (chat-requirement-intake-id intake)
          (chat-requirement-intake-revision intake)
          status :rationale rationale)))
     intakes)))

(defun chat-requirement-pending (session-or-id)
  "Return pending intakes for SESSION-OR-ID in scheduling order."
  (let ((urgency-rank '((immediate . 0) (high . 1) (normal . 2) (low . 3))))
    (sort (chat-requirement-list session-or-id chat-requirement-pending-statuses)
          (lambda (left right)
            (let ((left-rank
                   (alist-get (chat-requirement-intake-urgency left)
                              urgency-rank))
                  (right-rank
                   (alist-get (chat-requirement-intake-urgency right)
                              urgency-rank)))
              (if (= left-rank right-rank)
                  (< (chat-requirement-intake-sequence left)
                     (chat-requirement-intake-sequence right))
                (< left-rank right-rank)))))))

(defun chat-requirement-scheduled-queue (session-or-id)
  "Return durable queued follow-ups for SESSION-OR-ID in arrival order."
  (seq-filter
   (lambda (intake)
     (and (eq (chat-requirement-intake-status intake) 'scheduled)
          (or (eq (chat-requirement-intake-disposition intake)
                  'queue-after-current)
              (and (eq (chat-requirement-intake-preemption-class intake)
                       'urgent-deadline)
                   (eq (chat-requirement-intake-disposition intake) 'preempt)))))
   (chat-requirement-list session-or-id '(scheduled))))

(defun chat-requirement-projection (session-or-id)
  "Return the bounded Agent and work-shelf projection for SESSION-OR-ID."
  (let* ((pending (chat-requirement-pending session-or-id))
         (blocker
          (seq-find
           (lambda (intake)
             (memq (chat-requirement-intake-disposition intake)
                   '(preempt block-current)))
           pending)))
    (list :pending-count (length pending)
          :immediate-blocker blocker
          :next (seq-take pending 3))))

(defun chat-requirement-reset-cache (&optional session-id)
  "Forget intake sequence cache for SESSION-ID, or every session when nil."
  (if session-id
      (remhash session-id chat-requirement--sequences)
    (clrhash chat-requirement--sequences)))

(provide 'chat-requirement)
;;; chat-requirement.el ends here
