;;; chat-requirement.el --- Durable requirement admission -*- lexical-binding: t; -*-

;; Copyright (C) 2026 chat.el contributors
;; License: 1PL (One Public License) - https://license.pub/1pl/

;;; Commentary:

;; Requirement admission decides when accepted user input may affect work.  It
;; is deliberately separate from Goal, plan, task and transcript state.

;;; Code:

(require 'cl-lib)
(require 'json)
(require 'seq)
(require 'subr-x)
(require 'chat-session-wire)
(require 'chat-user-input)

(defgroup chat-requirement nil
  "Durable requirement admission and preemption."
  :group 'chat-session)

(defconst chat-requirement-schema-version 1
  "Current requirement intake schema version.")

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
(define-error 'chat-requirement-unsupported-schema
  "Unsupported requirement intake schema")
(define-error 'chat-requirement-not-found "Requirement intake not found")
(define-error 'chat-requirement-stale "Stale requirement intake revision")
(define-error 'chat-requirement-invalid-transition
  "Invalid requirement intake transition")

(cl-defstruct
    (chat-requirement-intake
     (:constructor chat-requirement-intake-create
                   (&key (schema-version chat-requirement-schema-version)
                         id revision sequence source-input-id session-id topic-id
                         turn-id received-at-ms classified-at-ms title
                         content-digest kind urgency disposition status goal-id
                         plan-id task-id work-note-id file-scope-ids dependency-ids
                         conflict-ids rationale acceptance-description evidence-ids
                         classifier-source updated-at-ms)))
  "One revisioned requirement intake."
  schema-version id revision sequence source-input-id session-id topic-id turn-id
  received-at-ms classified-at-ms title content-digest kind urgency disposition
  status goal-id plan-id task-id work-note-id file-scope-ids dependency-ids
  conflict-ids rationale acceptance-description evidence-ids classifier-source
  updated-at-ms)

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

(defun chat-requirement--symbol (value)
  "Return VALUE as a symbol when it is a nonempty string or symbol."
  (cond ((symbolp value) value)
        ((and (stringp value) (not (string-empty-p value))) (intern value))))

(defun chat-requirement--bounded (value maximum)
  "Return VALUE as a string bounded to MAXIMUM characters."
  (when value
    (truncate-string-to-width (format "%s" value) maximum nil nil t)))

(defun chat-requirement--title (text)
  "Return a normalized bounded title from TEXT."
  (chat-requirement--bounded
   (replace-regexp-in-string "[[:space:]\n\r]+" " " (string-trim (or text "")))
   120))

(defun chat-requirement--new-id ()
  "Return a new requirement intake id."
  (format "intake-%s-%d" (format-time-string "%Y%m%d%H%M%S")
          (random most-positive-fixnum)))

(defun chat-requirement--parse-line (line)
  "Parse one intake LINE, returning nil for a torn or invalid line."
  (unless (string-empty-p line)
    (condition-case nil
        (let ((json-object-type 'alist)
              (json-array-type 'list)
              (json-key-type 'symbol))
          (json-read-from-string line))
      (error nil))))

(defun chat-requirement--read-records (session-or-id)
  "Return valid intake revisions for SESSION-OR-ID in append order."
  (let ((file (chat-requirement--file session-or-id))
        records)
    (when (file-exists-p file)
      (with-temp-buffer
        (insert-file-contents file)
        (goto-char (point-min))
        (while (not (eobp))
          (when-let ((record
                      (chat-requirement--parse-line
                       (buffer-substring-no-properties
                        (line-beginning-position) (line-end-position)))))
            (push record records))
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
  `((schemaVersion . ,(chat-requirement-intake-schema-version intake))
    (intakeId . ,(chat-requirement-intake-id intake))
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
    (updatedAtMs . ,(chat-requirement-intake-updated-at-ms intake))))

(defun chat-requirement--from-record (record)
  "Return an intake decoded from RECORD."
  (let ((version (or (alist-get 'schemaVersion record) 0)))
    (when (> version chat-requirement-schema-version)
      (signal 'chat-requirement-unsupported-schema (list version)))
    (unless (= version chat-requirement-schema-version)
      (signal 'chat-requirement-invalid (list "schemaVersion" version)))
    (chat-requirement-intake-create
     :schema-version version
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
     :kind (chat-requirement--symbol (alist-get 'kind record))
     :urgency (chat-requirement--symbol (alist-get 'urgency record))
     :disposition (chat-requirement--symbol (alist-get 'disposition record))
     :status (chat-requirement--symbol (alist-get 'status record))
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
     (chat-requirement--symbol (alist-get 'classifierSource record))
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
          `((schemaVersion . ,chat-requirement-schema-version)
            (sessionId . ,session-id)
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
    (if (and (= (or (alist-get 'schemaVersion index) 0)
                chat-requirement-schema-version)
             (equal (alist-get 'sessionId index) session-id)
             (= (or (alist-get 'lastSequence index) -1) expected-last))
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
       (status . ,(symbol-name (chat-requirement-intake-status intake)))))
    intake))

(cl-defun chat-requirement-classify
    (&key active-run send-mode command-name control model-dispatch-p
          kind urgency disposition status rationale classifier-source
          &allow-other-keys)
  "Return a validated deterministic admission classification.
Explicit KIND, URGENCY, DISPOSITION and STATUS override derived values."
  (let* ((command-name (and command-name (downcase command-name)))
         (stop-p (memq control '(stop cancel)))
         (status-p (member command-name '("status" "context")))
         (derived
          (cond
           (stop-p
            '(cancel immediate preempt active
                     "explicit stop or cancel command" explicit-user))
           (status-p
            '(status-question normal answer-inline completed
                              "read-only status request" deterministic-runtime))
           ((not model-dispatch-p)
            '(conversation normal no-work completed
                           "local command with no model work"
                           deterministic-runtime))
           ((and active-run (eq send-mode 'interrupt))
            '(correction immediate preempt active
                         "explicit interrupt send mode" explicit-user))
           ((and active-run (eq send-mode 'queue))
            '(new-requirement normal queue-after-current scheduled
                              "ordinary follow-up waits for current work"
                              explicit-user))
           (active-run
            '(clarification normal merge-current active
                            "append at the next model continuation"
                            explicit-user))
           (t
            '(new-requirement normal merge-current active
                              "new work entered normal dispatch"
                              deterministic-runtime))))
         (kind (or kind (nth 0 derived)))
         (urgency (or urgency (nth 1 derived)))
         (disposition (or disposition (nth 2 derived)))
         (status (or status (nth 3 derived)))
         (rationale (or rationale (nth 4 derived)))
         (classifier-source (or classifier-source (nth 5 derived))))
    (unless (memq kind chat-requirement-kinds)
      (signal 'chat-requirement-invalid (list "kind" kind)))
    (unless (memq urgency chat-requirement-urgencies)
      (signal 'chat-requirement-invalid (list "urgency" urgency)))
    (unless (memq disposition chat-requirement-dispositions)
      (signal 'chat-requirement-invalid (list "disposition" disposition)))
    (unless (memq status chat-requirement-statuses)
      (signal 'chat-requirement-invalid (list "status" status)))
    (list :kind kind :urgency urgency :disposition disposition :status status
          :rationale (chat-requirement--bounded rationale 240)
          :classifier-source classifier-source)))

(cl-defun chat-requirement-admit
    (session-or-id input-entry &rest classification
                   &key goal-id plan-id task-id work-note-id file-scope-ids
                   dependency-ids conflict-ids acceptance-description
                   evidence-ids &allow-other-keys)
  "Admit INPUT-ENTRY into SESSION-OR-ID using CLASSIFICATION.
Returns one durable `chat-requirement-intake'."
  (unless (chat-user-input-entry-p input-entry)
    (signal 'chat-requirement-invalid (list "sourceInput" input-entry)))
  (let* ((session-id (chat-user-input--session-id session-or-id))
         (classification
          (apply #'chat-requirement-classify classification))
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
          (eq (chat-requirement-intake-disposition intake)
              'queue-after-current)))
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
