;;; che-trace.el --- Derived runtime traces -*- lexical-binding: t; -*-

;;; Commentary:

;; A trace is reconstructed from the session wire.  It is a
;; bounded projection of identifiers, timings and counts, never another
;; transcript or event database.

;;; Code:

(require 'cl-lib)
(require 'json)
(require 'seq)
(require 'subr-x)
(require 'che-session-wire)

(defcustom che-trace-max-export-items 500
  "Maximum Turn and task rows included in one Trace export."
  :type 'integer
  :group 'chat)

(defconst che-trace--token-keys
  '(input_tokens output_tokens total_tokens
    cache_read_tokens cache_write_tokens)
  "Token counters projected from model usage events.")

(defconst che-trace--known-kinds
  '("wire-archived"
    "agent-start" "agent-end" "profile-resolved" "context-transformed"
    "turn-start" "turn-ended" "turn-failed"
    "stream-chunk" "stream-reasoning" "stream-result"
    "model-tool-call-delta" "model-usage"
    "tool-batch-start" "tool-event" "tool-batch-end"
    "message-appended" "truncated" "response" "followup"
    "incorporation-admitted" "incorporation-applied"
    "incorporation-recovery-needs-attention"
    "run-stage-changed" "run-stage-invalid"
    "prepared-next-turn" "error"
    "session-created" "session-resumed" "session-branched"
    "user-prompt-submitted" "assistant-message-appended"
    "pre-tool" "post-tool" "permission-requested" "permission-resolved"
    "approval-guard-review"
    "task-started" "task-updated" "task-ended"
    "subagent-started" "subagent-ended"
    "pre-compact" "compaction" "post-compact"
    "checkpoint-created" "checkpoint-file-captured" "checkpoint-updated"
    "checkpoint-rolled-back"
    "workspace-created" "workspace-reconciled" "workspace-release-refused"
    "workspace-released"
    "execution-started" "execution-ended" "execution-interrupted"
    "execution-retry-refused"
    "attachment-added" "artifact-created")
  "Event kinds understood by the derived Trace projection.")

(defconst che-trace--first-output-kinds
  '("stream-chunk" "stream-reasoning" "stream-result"
    "model-tool-call-delta" "response" "turn-ended" "turn-failed")
  "Kinds that close first-output latency for a Turn.")

(cl-defstruct (che-trace-turn
               (:constructor che-trace-turn-create-record))
  "One derived Turn trace."
  id first-seq last-seq started-at ended-at status reason
  first-output-ms duration-ms tokens counts task-ids record-count)

(cl-defstruct (che-trace-task
               (:constructor che-trace-task-create-record))
  "One derived task node."
  id parent-id kind status first-seq last-seq
  started-at ended-at children event-count)

(cl-defstruct (che-trace
               (:constructor che-trace-create-record))
  "One reconstructed session trace."
  session-id first-seq last-seq started-at ended-at status reason
  first-output-ms duration-ms tokens counts turns tasks diagnostics record-count)

(defun che-trace--number (value)
  "Return VALUE when numeric, otherwise zero."
  (if (numberp value) value 0))

(defun che-trace--increment (alist key &optional amount)
  "Increment KEY in ALIST by AMOUNT and return ALIST."
  (let ((cell (assq key alist)))
    (if cell
        (setcdr cell (+ (cdr cell) (or amount 1)))
      (push (cons key (or amount 1)) alist))
    alist))

(defun che-trace--empty-tokens ()
  "Return zeroed token counters."
  (mapcar (lambda (key) (cons key 0)) che-trace--token-keys))

(defun che-trace--tokens-add-record (tokens record)
  "Add model usage from RECORD into TOKENS and return TOKENS."
  (when (equal (alist-get 'kind record) "model-usage")
    (let ((payload (alist-get 'payload record)))
      (dolist (key che-trace--token-keys)
        (let ((cell (assq key tokens)))
          (setcdr cell (+ (cdr cell)
                          (che-trace--number (alist-get key payload))))))))
  tokens)

(defun che-trace--counts-add-record (counts record)
  "Add RECORD's bounded measurements to COUNTS and return COUNTS."
  (let ((kind (alist-get 'kind record))
        (payload (alist-get 'payload record)))
    (pcase kind
      ("turn-start"
       (setq counts (che-trace--increment counts 'model_rounds)))
      ("stream-chunk"
       (setq counts (che-trace--increment counts 'text_events)))
      ("stream-reasoning"
       (setq counts (che-trace--increment counts 'reasoning_events)))
      ("model-tool-call-delta"
       (setq counts (che-trace--increment counts 'tool_call_deltas)))
      ("tool-batch-start"
       (setq counts (che-trace--increment counts 'tool_batches)
             counts (che-trace--increment
                     counts 'tools
                     (che-trace--number (alist-get 'count payload)))))
      ("tool-event"
       (setq counts (che-trace--increment counts 'tool_events)))
      ("permission-requested"
       (setq counts (che-trace--increment counts 'approvals)))
      ("approval-guard-review"
       (setq counts (che-trace--increment counts 'guard_reviews)))
      ("task-started"
       (setq counts (che-trace--increment counts 'tasks)))
      ("subagent-started"
       (setq counts (che-trace--increment counts 'subagents)))
      ("compaction"
       (setq counts (che-trace--increment counts 'compactions)))
      ("checkpoint-created"
       (setq counts (che-trace--increment counts 'checkpoints)))
      ("execution-started"
       (setq counts (che-trace--increment counts 'executions)))
      ((or "attachment-added" "artifact-created")
       (setq counts (che-trace--increment counts 'artifacts))))
    counts))

(defun che-trace--terminal-status (records)
  "Return terminal status and reason derived from RECORDS."
  (let (status reason)
    (dolist (record records)
      (let ((kind (alist-get 'kind record))
            (payload (alist-get 'payload record)))
        (cond
         ((equal kind "turn-failed")
          (setq status 'failed
                reason (alist-get 'reason payload)))
         ((equal kind "turn-ended")
          (setq status
                (or (let ((value (alist-get 'status payload)))
                      (and value (intern value)))
                    'completed)
                reason (alist-get 'reason payload)))
         ((equal kind "agent-end")
          (setq status
                (or (let ((value (alist-get 'status payload)))
                      (and value (intern value)))
                    status)
                reason (or (alist-get 'reason payload) reason))))))
    (cons (or status 'interrupted) reason)))

(defun che-trace--scope-fields (records)
  "Return common timing, token and count fields for RECORDS."
  (let ((first-seq nil) (last-seq nil)
        (started-at nil) (ended-at nil) (first-output-at nil)
        (tokens (che-trace--empty-tokens))
        (counts nil))
    (dolist (record records)
      (let ((seq (alist-get 'seq record))
            (stamp (alist-get 'timestamp_ms record))
            (kind (alist-get 'kind record)))
        (when (numberp seq)
          (setq first-seq (or first-seq seq)
                last-seq seq))
        (when (numberp stamp)
          (setq started-at (or started-at stamp)
                ended-at stamp)
          (when (and (null first-output-at)
                     (member kind che-trace--first-output-kinds))
            (setq first-output-at stamp)))
        (che-trace--tokens-add-record tokens record)
        (setq counts (che-trace--counts-add-record counts record))))
    (let ((terminal (che-trace--terminal-status records)))
      (list :first-seq first-seq :last-seq last-seq
            :started-at started-at :ended-at ended-at
            :status (car terminal) :reason (cdr terminal)
            :first-output-ms
            (and started-at first-output-at
                 (max 0 (- first-output-at started-at)))
            :duration-ms
            (and started-at ended-at (max 0 (- ended-at started-at)))
            :tokens tokens :counts (nreverse counts)
            :record-count (length records)))))

(defun che-trace--build-turn (turn-id records)
  "Build one Turn trace for TURN-ID from RECORDS."
  (let* ((fields (che-trace--scope-fields records))
         (task-ids
          (delete-dups
           (delq nil (mapcar (lambda (record)
                               (alist-get 'task_id record))
                             records)))))
    (che-trace-turn-create-record
     :id turn-id
     :first-seq (plist-get fields :first-seq)
     :last-seq (plist-get fields :last-seq)
     :started-at (plist-get fields :started-at)
     :ended-at (plist-get fields :ended-at)
     :status (plist-get fields :status)
     :reason (plist-get fields :reason)
     :first-output-ms (plist-get fields :first-output-ms)
     :duration-ms (plist-get fields :duration-ms)
     :tokens (plist-get fields :tokens)
     :counts (plist-get fields :counts)
     :task-ids task-ids
     :record-count (plist-get fields :record-count))))

(defun che-trace--task-event-p (record)
  "Return non-nil when RECORD contributes to a task node."
  (member (alist-get 'kind record)
          '("task-started" "task-updated" "task-ended"
            "subagent-started" "subagent-ended")))

(defun che-trace--build-tasks (records)
  "Return task nodes and missing-parent count from RECORDS."
  (let ((table (make-hash-table :test 'equal))
        order)
    (dolist (record records)
      (when (che-trace--task-event-p record)
        (let* ((id (alist-get 'task_id record))
               (payload (alist-get 'payload record))
               (kind-name (alist-get 'kind record))
               (node (and id (gethash id table))))
          (when id
            (unless node
              (setq node
                    (che-trace-task-create-record
                     :id id
                     :parent-id (alist-get 'parent_id record)
                     :kind (or (and (alist-get 'kind payload)
                                    (intern (alist-get 'kind payload)))
                               (and (string-prefix-p "subagent-" kind-name)
                                    'subagent)
                               'task)
                     :status 'unknown
                     :first-seq (alist-get 'seq record)
                     :started-at (alist-get 'timestamp_ms record)
                     :children nil :event-count 0))
              (puthash id node table)
              (push id order))
            (when (and (null (che-trace-task-parent-id node))
                       (alist-get 'parent_id record))
              (setf (che-trace-task-parent-id node)
                    (alist-get 'parent_id record)))
            (when-let* ((status (alist-get 'status payload)))
              (setf (che-trace-task-status node) (intern status)))
            (setf (che-trace-task-last-seq node) (alist-get 'seq record)
                  (che-trace-task-ended-at node)
                  (alist-get 'timestamp_ms record)
                  (che-trace-task-event-count node)
                  (1+ (che-trace-task-event-count node)))))))
    (maphash
     (lambda (_id node)
       (when-let* ((parent-id (che-trace-task-parent-id node))
                   (parent (gethash parent-id table)))
         (setf (che-trace-task-children parent)
               (append (che-trace-task-children parent)
                       (list (che-trace-task-id node))))))
     table)
    (let ((nodes
           (mapcar (lambda (id) (gethash id table)) (nreverse order)))
          (missing 0))
      (dolist (node nodes)
        (when (and (che-trace-task-parent-id node)
                   (null (gethash (che-trace-task-parent-id node) table)))
          (setq missing (1+ missing))))
      (cons nodes missing))))

(defun che-trace--deduplicate (records)
  "Return RECORDS without repeated numeric sequences and diagnostics."
  (let ((seen (make-hash-table :test 'eql))
        (unique nil) (duplicates 0) (invalid 0)
        (previous nil) (missing 0))
    (dolist (record records)
      (let ((seq (alist-get 'seq record)))
        (cond
         ((not (numberp seq))
          (setq invalid (1+ invalid))
          (push record unique))
         ((gethash seq seen)
          (setq duplicates (1+ duplicates)))
         (t
          (puthash seq t seen)
          (when previous
            (setq missing (+ missing (max 0 (1- (- seq previous))))))
          (setq previous seq)
          (push record unique)))))
    (cons (nreverse unique)
          `((duplicate_sequences . ,duplicates)
            (missing_sequences . ,missing)
            (invalid_sequences . ,invalid)))))

(defun che-trace-reconstruct (session-id)
  "Reconstruct and return the complete Trace for SESSION-ID."
  (let* ((deduplicated
          (che-trace--deduplicate
           (che-session-wire-read-all session-id)))
         (records (car deduplicated))
         (diagnostics (cdr deduplicated))
         (turn-table (make-hash-table :test 'equal))
         turn-order
         (unknown 0))
    (dolist (record records)
      (let ((turn-id (alist-get 'turn_id record))
            (kind (alist-get 'kind record)))
        (unless (member kind che-trace--known-kinds)
          (setq unknown (1+ unknown)))
        (when turn-id
          (unless (gethash turn-id turn-table)
            (push turn-id turn-order))
          (puthash turn-id
                   (cons record (gethash turn-id turn-table))
                   turn-table))))
    (let* ((turns
            (mapcar
             (lambda (turn-id)
               (che-trace--build-turn
                turn-id (nreverse (gethash turn-id turn-table))))
             (nreverse turn-order)))
           (tasks-and-missing (che-trace--build-tasks records))
           (fields (che-trace--scope-fields records))
           (diagnostics
            (append diagnostics
                    `((unknown_kinds . ,unknown)
                      (missing_parents . ,(cdr tasks-and-missing))))))
      (che-trace-create-record
       :session-id session-id
       :first-seq (plist-get fields :first-seq)
       :last-seq (plist-get fields :last-seq)
       :started-at (plist-get fields :started-at)
       :ended-at (plist-get fields :ended-at)
       :status (plist-get fields :status)
       :reason (plist-get fields :reason)
       :first-output-ms (and turns
                             (che-trace-turn-first-output-ms (car turns)))
       :duration-ms (plist-get fields :duration-ms)
       :tokens (plist-get fields :tokens)
       :counts (plist-get fields :counts)
       :turns turns
       :tasks (car tasks-and-missing)
       :diagnostics diagnostics
       :record-count (plist-get fields :record-count)))))

(defun che-trace--tokens-json (tokens)
  "Return stable JSON-friendly TOKEN counters."
  (mapcar (lambda (key) (cons key (or (alist-get key tokens) 0)))
          che-trace--token-keys))

(defun che-trace--turn-to-json (turn)
  "Return a bounded JSON projection of TURN."
  `((turnId . ,(che-trace-turn-id turn))
    (firstSeq . ,(che-trace-turn-first-seq turn))
    (lastSeq . ,(che-trace-turn-last-seq turn))
    (startedAt . ,(che-trace-turn-started-at turn))
    (endedAt . ,(che-trace-turn-ended-at turn))
    (status . ,(symbol-name (che-trace-turn-status turn)))
    (reason . ,(che-trace-turn-reason turn))
    (firstOutputMs . ,(che-trace-turn-first-output-ms turn))
    (durationMs . ,(che-trace-turn-duration-ms turn))
    (tokens . ,(che-trace--tokens-json (che-trace-turn-tokens turn)))
    (counts . ,(che-trace-turn-counts turn))
    (taskIds . ,(che-trace-turn-task-ids turn))
    (recordCount . ,(che-trace-turn-record-count turn))))

(defun che-trace--task-to-json (task)
  "Return a bounded JSON projection of TASK."
  `((taskId . ,(che-trace-task-id task))
    (parentId . ,(che-trace-task-parent-id task))
    (kind . ,(symbol-name (che-trace-task-kind task)))
    (status . ,(symbol-name (che-trace-task-status task)))
    (firstSeq . ,(che-trace-task-first-seq task))
    (lastSeq . ,(che-trace-task-last-seq task))
    (startedAt . ,(che-trace-task-started-at task))
    (endedAt . ,(che-trace-task-ended-at task))
    (children . ,(che-trace-task-children task))
    (eventCount . ,(che-trace-task-event-count task))))

(defun che-trace-to-json-data (trace)
  "Return a bounded JSON-friendly projection of TRACE."
  (let* ((turns (che-trace-turns trace))
         (tasks (che-trace-tasks trace))
         (kept-turns (seq-take turns che-trace-max-export-items))
         (kept-tasks (seq-take tasks che-trace-max-export-items)))
    `((sessionId . ,(che-trace-session-id trace))
      (firstSeq . ,(che-trace-first-seq trace))
      (lastSeq . ,(che-trace-last-seq trace))
      (startedAt . ,(che-trace-started-at trace))
      (endedAt . ,(che-trace-ended-at trace))
      (status . ,(symbol-name (che-trace-status trace)))
      (reason . ,(che-trace-reason trace))
      (firstOutputMs . ,(che-trace-first-output-ms trace))
      (durationMs . ,(che-trace-duration-ms trace))
      (tokens . ,(che-trace--tokens-json (che-trace-tokens trace)))
      (counts . ,(che-trace-counts trace))
      (turns . ,(mapcar #'che-trace--turn-to-json kept-turns))
      (tasks . ,(mapcar #'che-trace--task-to-json kept-tasks))
      (diagnostics . ,(che-trace-diagnostics trace))
      (recordCount . ,(che-trace-record-count trace))
      (truncatedTurns . ,(- (length turns) (length kept-turns)))
      (truncatedTasks . ,(- (length tasks) (length kept-tasks))))))

(defun che-trace-export-json (trace)
  "Return bounded JSON text for TRACE."
  (json-encode (che-trace-to-json-data trace)))

(defun che-trace--counter-deltas (left right keys)
  "Return RIGHT minus LEFT for counter KEYS."
  (mapcar
   (lambda (key)
     (cons key (- (che-trace--number (alist-get key right))
                  (che-trace--number (alist-get key left)))))
   keys))

(defun che-trace-compare (left right)
  "Return bounded metric deltas from Trace LEFT to RIGHT."
  `((leftSessionId . ,(che-trace-session-id left))
    (rightSessionId . ,(che-trace-session-id right))
    (statusChanged
     . ,(not (eq (che-trace-status left) (che-trace-status right))))
    (durationDeltaMs
     . ,(- (che-trace--number (che-trace-duration-ms right))
           (che-trace--number (che-trace-duration-ms left))))
    (firstOutputDeltaMs
     . ,(- (che-trace--number (che-trace-first-output-ms right))
           (che-trace--number (che-trace-first-output-ms left))))
    (tokens
     . ,(che-trace--counter-deltas
         (che-trace-tokens left) (che-trace-tokens right)
         che-trace--token-keys))
    (counts
     . ,(che-trace--counter-deltas
         (che-trace-counts left) (che-trace-counts right)
         (delete-dups
          (append (mapcar #'car (che-trace-counts left))
                  (mapcar #'car (che-trace-counts right))))))))

(provide 'che-trace)
;;; che-trace.el ends here
