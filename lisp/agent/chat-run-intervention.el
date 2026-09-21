;;; chat-run-intervention.el --- Durable Agent run control -*- lexical-binding: t; -*-

;; Copyright (C) 2026 chat.el contributors
;; License: 1PL (One Public License) - https://license.pub/1pl/

;;; Commentary:

;; This module owns the persistent state of pause, hold, resume and stop.
;; Execution boundaries consume this state; they do not own another copy.
;; Records live in session metadata and transitions are audited through the
;; existing event and session-wire path.

;;; Code:

(require 'cl-lib)
(require 'seq)
(require 'subr-x)
(require 'chat-content)
(require 'chat-event)
(require 'chat-session)

(defgroup chat-run-intervention nil
  "Persistent control of one Agent run."
  :group 'chat)

(defcustom chat-run-intervention-max-records 64
  "Maximum intervention records retained in one session."
  :type 'integer
  :group 'chat-run-intervention)

(defconst chat-run-intervention-metadata-key 'runInterventions)
(defconst chat-run-intervention-response-metadata-key 'runPendingResponses)
(defconst chat-run-intervention-recovery-error-key
  'runInterventionRecoveryError)
(defconst chat-run-intervention-runtime-instance-id
  (format "runtime-%d-%d"
          (emacs-pid)
          (round (* 1000000 (float-time))))
  "Identity of the Emacs runtime that currently owns live run work.")
(defconst chat-run-intervention-tool-call-statuses
  '(planned running succeeded failed cancelled unknown-after-restart))
(defconst chat-run-intervention-tool-call-idempotency
  '(read-only idempotent non-idempotent))
(defconst chat-run-intervention-tool-call-restart-dispositions
  '(observe-before-retry needs-attention))
(defconst chat-run-intervention-tool-result-max-chars 8192)
(defconst chat-run-intervention-states
  '(running pause-pending paused hold-pending held stopping stopped closed))
(defconst chat-run-intervention-operations '(pause hold resume stop))
(defconst chat-run-intervention-terminal-states '(stopped closed))
(defconst chat-run-intervention-terminal-outcomes
  '(completed stopped error cancelled))
(defconst chat-run-intervention-phases
  '(preparing model-request response-ready response-parsed tool-batch
    next-request finished restart))
(defconst chat-run-intervention-boundaries
  '(opened response-persisted-before-parse response-parsed-before-effects
    tool-wave-complete before-model-request restart-recovery stopped closed))
(defconst chat-run-intervention-next-actions
  '(dispatch-model parse-response execute-effects continue-tool-batch
    prepare-next-request resume-or-stop incorporate-resume-or-stop
    reconcile-before-resume reconcile-effects none))
(defconst chat-run-intervention-restart-classifications
  '(interrupted-running pause-request-recovered hold-request-recovered
    stop-reconciliation-required restart-equivalent
    effect-reconciliation-required))
(defconst chat-run-intervention-execution-context-keys
  '("sessionId" "runId" "taskId" "provider" "model" "profileId"
    "transport" "sendMode" "runStage" "step" "stepBudget" "maxSteps" "turn" "phase" "turnOpen"
    "projectRoot"
    "contextTargetPath" "nativeTools" "requestOptions"
    "followupRequestOptions" "messageSequence" "incorporationQueue"
    "successorIncorporationQueue" "content" "toolCalls"
    "toolResults" "pendingResponseRef" "goalProjectionRevision"
    "workPlanProjectionRevision"
    "workPlanFinalizationAttempts" "streamResumeAttempts"
    "pendingModelSwitch" "capabilityRefresh" "capabilitySnapshot" "readSet"
    "progressState" "failureState" "digest")
  "Exact fields accepted in a durable Agent execution context.")

(defconst chat-run-intervention-record-keys
  '("runId" "runtimeInstanceId" "revision" "sessionId" "turnId" "taskId"
    "goalId" "planId" "state" "requestedOperation" "operationId"
    "requestedAt" "reachedPhase" "reachedBoundary" "boundaryId"
    "responseRef" "effectPlanRef" "toolBatchId" "toolBatch" "nextAction"
    "continuationAction" "executionContext" "restartClassification"
    "createdAt" "updatedAt" "terminalOutcome" "terminalAt")
  "Exact fields in one durable run intervention record.")

(defconst chat-run-intervention-tool-call-keys
  '("index" "callId" "name" "argumentsDigest" "idempotency" "status"
    "executionId" "result" "contentParts" "restartDisposition" "startedAt"
    "completedAt")
  "Exact fields in one durable tool call.")

(defconst chat-run-intervention-tool-batch-keys
  '("batchId" "runId" "sessionId" "responseRef" "step" "state" "calls"
    "createdAt" "updatedAt" "digest")
  "Exact fields in one durable tool batch.")

(defconst chat-run-intervention-response-keys
  '("responseRef" "runId" "sessionId" "step" "requestId" "provider"
    "model" "finishReason" "content" "contentParts" "reasoning" "toolCalls"
    "createdAt" "digest")
  "Exact fields in one pending response record.")

(defconst chat-run-intervention-capability-refresh-fields
  '("provider" "model" "protocol" "toolMenuVersion" "toolSchemas"
    "credential" "workspace" "workingDirectory" "plan" "workTargets")
  "Capability fields that a durable explicit transition may replace.")

(define-error 'chat-run-intervention-invalid "Invalid run intervention")
(define-error 'chat-run-intervention-not-found "Run intervention not found")
(define-error 'chat-run-intervention-stale-revision
  "Stale run intervention revision")
(define-error 'chat-run-intervention-transition-invalid
  "Invalid run intervention transition")
(define-error 'chat-run-intervention-operation-conflict
  "Run intervention operation identity conflict")

(cl-defstruct
    (chat-run-intervention
     (:constructor chat-run-intervention-create-record
                   (&key run-id
                         (runtime-instance-id
                          chat-run-intervention-runtime-instance-id)
                         (revision 1) session-id turn-id task-id
                         goal-id plan-id (state 'running) requested-operation
                         operation-id requested-at reached-phase
                         reached-boundary boundary-id response-ref
                         effect-plan-ref tool-batch-id tool-batch next-action
                         continuation-action execution-context
                         restart-classification created-at updated-at
                         terminal-outcome terminal-at)))
  run-id runtime-instance-id revision
  session-id turn-id task-id goal-id plan-id
  state requested-operation operation-id requested-at reached-phase
  reached-boundary boundary-id response-ref effect-plan-ref tool-batch-id
  tool-batch
  next-action continuation-action execution-context restart-classification
  created-at updated-at
  terminal-outcome terminal-at)

(defvar chat-run-intervention--runtime-runs (make-hash-table :test 'equal)
  "Process-local executable runs keyed by session and durable run id.")

(defun chat-run-intervention--runtime-key (session run-id)
  "Return the process-local attachment key for SESSION and RUN-ID."
  (cons (chat-session-id session) run-id))

(defun chat-run-intervention-register-runtime (session run-id run)
  "Register executable RUN as SESSION's live RUN-ID projection."
  (unless run
    (signal 'chat-run-intervention-invalid '("runtime attachment is empty")))
  (puthash (chat-run-intervention--runtime-key session run-id)
           run chat-run-intervention--runtime-runs)
  run)

(defun chat-run-intervention-runtime-run (session run-id)
  "Return SESSION's process-local executable RUN-ID, or nil."
  (gethash (chat-run-intervention--runtime-key session run-id)
           chat-run-intervention--runtime-runs))

(defun chat-run-intervention-unregister-runtime (session run-id &optional run)
  "Forget SESSION's live RUN-ID when it is RUN or RUN is omitted."
  (let* ((key (chat-run-intervention--runtime-key session run-id))
         (current (gethash key chat-run-intervention--runtime-runs)))
    (when (and current (or (null run) (eq current run)))
      (remhash key chat-run-intervention--runtime-runs)
      t)))

(defun chat-run-intervention--now ()
  "Return Unix time in milliseconds."
  (round (* 1000 (float-time))))

(defun chat-run-intervention--get (object key)
  "Return KEY from decoded alist OBJECT."
  (or (cdr (assoc key object))
      (and (symbolp key) (cdr (assoc (symbol-name key) object)))))

(defun chat-run-intervention--symbol (value)
  "Return VALUE as a symbol when it names one."
  (cond ((symbolp value) value)
        ((and (stringp value)
              (not (string-empty-p value))
              (<= (length value) 64))
         (intern value))))

(defun chat-run-intervention--list (value)
  "Return vector or list VALUE as a list."
  (cond ((vectorp value) (append value nil))
        ((listp value) value)
        (t nil)))

(defun chat-run-intervention--assert-exact-keys (object expected label)
  "Require OBJECT to contain exactly EXPECTED field names for LABEL."
  (unless (and (listp object) (seq-every-p #'consp object))
    (signal 'chat-run-intervention-invalid (list (format "invalid %s" label))))
  (let ((actual (mapcar (lambda (entry) (format "%s" (car entry))) object)))
    (unless (and (= (length actual) (length (delete-dups (copy-sequence actual))))
                 (equal (sort actual #'string-lessp)
                        (sort (copy-sequence expected) #'string-lessp)))
      (signal 'chat-run-intervention-invalid
              (list (format "invalid %s fields" label)))))
  object)

(defun chat-run-intervention--deep-copy (value)
  "Return a detached copy of VALUE, including nested vectors."
  (cond
   ((vectorp value)
    (vconcat (mapcar #'chat-run-intervention--deep-copy
                     (append value nil))))
   ((consp value)
    (cons (chat-run-intervention--deep-copy (car value))
          (chat-run-intervention--deep-copy (cdr value))))
   (t value)))

(defun chat-run-intervention--optional-id-p (value)
  "Return non-nil when VALUE is nil or a bounded identifier."
  (or (null value)
      (and (stringp value)
           (not (string-empty-p value))
           (<= (length value) 256))))

(defun chat-run-intervention-to-alist (record)
  "Return JSON-safe representation of RECORD."
  `((runId . ,(chat-run-intervention-run-id record))
    (runtimeInstanceId .
                       ,(chat-run-intervention-runtime-instance-id record))
    (revision . ,(chat-run-intervention-revision record))
    (sessionId . ,(chat-run-intervention-session-id record))
    (turnId . ,(chat-run-intervention-turn-id record))
    (taskId . ,(chat-run-intervention-task-id record))
    (goalId . ,(chat-run-intervention-goal-id record))
    (planId . ,(chat-run-intervention-plan-id record))
    (state . ,(symbol-name (chat-run-intervention-state record)))
    (requestedOperation .
                        ,(and (chat-run-intervention-requested-operation record)
                              (symbol-name
                               (chat-run-intervention-requested-operation
                                record))))
    (operationId . ,(chat-run-intervention-operation-id record))
    (requestedAt . ,(chat-run-intervention-requested-at record))
    (reachedPhase .
                  ,(and (chat-run-intervention-reached-phase record)
                        (symbol-name
                         (chat-run-intervention-reached-phase record))))
    (reachedBoundary .
                     ,(and (chat-run-intervention-reached-boundary record)
                           (symbol-name
                            (chat-run-intervention-reached-boundary record))))
    (boundaryId . ,(chat-run-intervention-boundary-id record))
    (responseRef . ,(chat-run-intervention-response-ref record))
    (effectPlanRef . ,(chat-run-intervention-effect-plan-ref record))
    (toolBatchId . ,(chat-run-intervention-tool-batch-id record))
    (toolBatch . ,(chat-run-intervention--deep-copy
                   (chat-run-intervention-tool-batch record)))
    (nextAction .
                ,(and (chat-run-intervention-next-action record)
                      (symbol-name
                       (chat-run-intervention-next-action record))))
    (continuationAction .
                        ,(and
                          (chat-run-intervention-continuation-action record)
                           (symbol-name
                           (chat-run-intervention-continuation-action record))))
    (executionContext .
                      ,(chat-run-intervention--deep-copy
                        (chat-run-intervention-execution-context record)))
    (restartClassification .
                           ,(and
                             (chat-run-intervention-restart-classification
                              record)
                             (symbol-name
                              (chat-run-intervention-restart-classification
                               record))))
    (createdAt . ,(chat-run-intervention-created-at record))
    (updatedAt . ,(chat-run-intervention-updated-at record))
    (terminalOutcome .
                     ,(and (chat-run-intervention-terminal-outcome record)
                           (symbol-name
                            (chat-run-intervention-terminal-outcome record))))
    (terminalAt . ,(chat-run-intervention-terminal-at record))))

(defun chat-run-intervention-from-alist (data)
  "Decode and validate run intervention DATA."
  (chat-run-intervention--assert-exact-keys
   data chat-run-intervention-record-keys "intervention record")
  (chat-run-intervention-validate
   (chat-run-intervention-create-record
    :run-id (chat-run-intervention--get data 'runId)
    :runtime-instance-id
    (chat-run-intervention--get data 'runtimeInstanceId)
    :revision (chat-run-intervention--get data 'revision)
    :session-id (chat-run-intervention--get data 'sessionId)
    :turn-id (chat-run-intervention--get data 'turnId)
    :task-id (chat-run-intervention--get data 'taskId)
    :goal-id (chat-run-intervention--get data 'goalId)
    :plan-id (chat-run-intervention--get data 'planId)
    :state (chat-run-intervention--symbol
            (chat-run-intervention--get data 'state))
    :requested-operation
    (chat-run-intervention--symbol
     (chat-run-intervention--get data 'requestedOperation))
    :operation-id (chat-run-intervention--get data 'operationId)
    :requested-at (chat-run-intervention--get data 'requestedAt)
    :reached-phase
    (chat-run-intervention--symbol
     (chat-run-intervention--get data 'reachedPhase))
    :reached-boundary
    (chat-run-intervention--symbol
     (chat-run-intervention--get data 'reachedBoundary))
    :boundary-id (chat-run-intervention--get data 'boundaryId)
    :response-ref (chat-run-intervention--get data 'responseRef)
    :effect-plan-ref (chat-run-intervention--get data 'effectPlanRef)
    :tool-batch-id (chat-run-intervention--get data 'toolBatchId)
    :tool-batch (chat-run-intervention--deep-copy
                 (chat-run-intervention--get data 'toolBatch))
    :next-action
    (chat-run-intervention--symbol
     (chat-run-intervention--get data 'nextAction))
    :continuation-action
    (chat-run-intervention--symbol
     (chat-run-intervention--get data 'continuationAction))
    :execution-context
    (chat-run-intervention--deep-copy
     (chat-run-intervention--get data 'executionContext))
    :restart-classification
    (chat-run-intervention--symbol
     (chat-run-intervention--get data 'restartClassification))
    :created-at (chat-run-intervention--get data 'createdAt)
    :updated-at (chat-run-intervention--get data 'updatedAt)
    :terminal-outcome
    (chat-run-intervention--symbol
     (chat-run-intervention--get data 'terminalOutcome))
    :terminal-at (chat-run-intervention--get data 'terminalAt))))

(defun chat-run-intervention-validate (record)
  "Validate and return RECORD."
  (unless (and
           (chat-run-intervention-p record)
           (chat-run-intervention--optional-id-p
            (chat-run-intervention-run-id record))
           (chat-run-intervention-run-id record)
           (chat-run-intervention--optional-id-p
            (chat-run-intervention-runtime-instance-id record))
           (chat-run-intervention-runtime-instance-id record)
           (chat-run-intervention--optional-id-p
            (chat-run-intervention-session-id record))
           (chat-run-intervention-session-id record)
           (integerp (chat-run-intervention-revision record))
           (> (chat-run-intervention-revision record) 0)
           (memq (chat-run-intervention-state record)
                 chat-run-intervention-states)
           (or (null (chat-run-intervention-requested-operation record))
               (memq (chat-run-intervention-requested-operation record)
                     chat-run-intervention-operations))
           (or (null (chat-run-intervention-reached-phase record))
               (memq (chat-run-intervention-reached-phase record)
                     chat-run-intervention-phases))
           (or (null (chat-run-intervention-reached-boundary record))
               (memq (chat-run-intervention-reached-boundary record)
                     chat-run-intervention-boundaries))
           (or (null (chat-run-intervention-next-action record))
               (memq (chat-run-intervention-next-action record)
                     chat-run-intervention-next-actions))
           (or (null (chat-run-intervention-continuation-action record))
               (memq (chat-run-intervention-continuation-action record)
                     chat-run-intervention-next-actions))
           (or (null (chat-run-intervention-restart-classification record))
               (memq
                (chat-run-intervention-restart-classification record)
                chat-run-intervention-restart-classifications))
           (or (null (chat-run-intervention-execution-context record))
               (chat-run-intervention-execution-context-valid-p
                (chat-run-intervention-execution-context record)
                (chat-run-intervention-session-id record)
                (chat-run-intervention-run-id record)
                (chat-run-intervention-task-id record)))
           (seq-every-p
            #'chat-run-intervention--optional-id-p
            (list (chat-run-intervention-turn-id record)
                  (chat-run-intervention-task-id record)
                  (chat-run-intervention-goal-id record)
                  (chat-run-intervention-plan-id record)
                  (chat-run-intervention-operation-id record)
                  (chat-run-intervention-boundary-id record)
                  (chat-run-intervention-response-ref record)
                  (chat-run-intervention-effect-plan-ref record)
                  (chat-run-intervention-tool-batch-id record)))
           (numberp (chat-run-intervention-created-at record))
           (numberp (chat-run-intervention-updated-at record))
           (or (null (chat-run-intervention-requested-at record))
               (numberp (chat-run-intervention-requested-at record)))
           (or (null (chat-run-intervention-terminal-at record))
               (numberp (chat-run-intervention-terminal-at record))))
    (signal 'chat-run-intervention-invalid '("invalid intervention record")))
  (when (not (eq (null (chat-run-intervention-requested-operation record))
                 (null (chat-run-intervention-operation-id record))))
    (signal 'chat-run-intervention-invalid
            '("operation and operation id must appear together")))
  (let ((batch (chat-run-intervention-tool-batch record))
        (batch-id (chat-run-intervention-tool-batch-id record)))
    (when (and batch (null batch-id))
      (signal 'chat-run-intervention-invalid
              '("tool batch and tool batch id must appear together")))
    (when batch
      (chat-run-intervention--validate-tool-batch
       batch
       (chat-run-intervention-session-id record)
       (chat-run-intervention-run-id record)
       (chat-run-intervention-tool-batch-id record))
      (unless (or (eq 'completed
                      (chat-run-intervention--symbol
                       (chat-run-intervention--get batch 'state)))
                  (equal (chat-run-intervention-response-ref record)
                         (chat-run-intervention--get batch 'responseRef)))
        (signal 'chat-run-intervention-invalid
                '("tool batch response does not match run")))))
  (pcase (chat-run-intervention-state record)
    ((or 'pause-pending 'paused)
     (unless (eq 'pause (chat-run-intervention-requested-operation record))
       (signal 'chat-run-intervention-invalid '("pause state lacks request"))))
    ((or 'hold-pending 'held)
     (unless (eq 'hold (chat-run-intervention-requested-operation record))
       (signal 'chat-run-intervention-invalid '("hold state lacks request"))))
    ((or 'stopping 'stopped)
     (unless (eq 'stop (chat-run-intervention-requested-operation record))
       (signal 'chat-run-intervention-invalid '("stop state lacks request")))))
  (when (not (eq (not (null
                       (memq (chat-run-intervention-state record)
                             chat-run-intervention-terminal-states)))
                 (and (not (null
                            (memq (chat-run-intervention-terminal-outcome record)
                                  chat-run-intervention-terminal-outcomes)))
                      (numberp (chat-run-intervention-terminal-at record)))))
    (signal 'chat-run-intervention-invalid
            '("terminal state and outcome must appear together")))
  record)

(defun chat-run-intervention--clone (record)
  "Return a detached copy of RECORD."
  (chat-run-intervention-from-alist
   (chat-run-intervention-to-alist record)))

(defun chat-run-intervention--compact-terminal-record (record)
  "Return RECORD without restart-only payload after it becomes terminal.

Stopped and closed runs cannot resume.  Their lifecycle fields remain durable,
but retaining the execution context makes every later state transition re-encode
old message histories and capability schemas.  Keep the already bounded tool
batch because its final call states are the audit evidence for stop and failed
cancellation."
  (if (not (memq (chat-run-intervention-state record)
                 chat-run-intervention-terminal-states))
      record
    (let ((copy (copy-chat-run-intervention record)))
      (setf (chat-run-intervention-execution-context copy) nil)
      copy)))

(defun chat-run-intervention-list (session)
  "Return detached intervention records stored in SESSION."
  (let* ((raw (chat-session-metadata-get
               session chat-run-intervention-metadata-key))
         (_valid-container
          (unless (or (null raw) (vectorp raw) (listp raw))
            (signal 'chat-run-intervention-invalid
                    '("invalid intervention record container"))))
         (records
         (mapcar
          #'chat-run-intervention-from-alist
          (chat-run-intervention--list raw)))
        (seen (make-hash-table :test #'equal)))
    (dolist (record records)
      (unless (equal (chat-session-id session)
                     (chat-run-intervention-session-id record))
        (signal 'chat-run-intervention-invalid
                '("intervention belongs to another session")))
      (let ((run-id (chat-run-intervention-run-id record)))
        (when (gethash run-id seen)
          (signal 'chat-run-intervention-invalid
                  '("duplicate intervention run id")))
        (puthash run-id t seen)))
    records))

(defun chat-run-intervention-current (session run-id)
  "Return RUN-ID's detached intervention record from SESSION."
  (seq-find (lambda (record)
              (equal run-id (chat-run-intervention-run-id record)))
            (chat-run-intervention-list session)))

(defun chat-run-intervention-active (session)
  "Return SESSION's most recently updated nonterminal run record."
  (car
   (sort
    (seq-remove
     (lambda (record)
       (memq (chat-run-intervention-state record)
             chat-run-intervention-terminal-states))
     (chat-run-intervention-list session))
    (lambda (left right)
      (> (chat-run-intervention-updated-at left)
         (chat-run-intervention-updated-at right))))))

(defun chat-run-intervention-ui-projection (session)
  "Return a bounded read-only projection of SESSION's active Agent run."
  (when-let* ((record (chat-run-intervention-active session)))
    (let* ((batch (chat-run-intervention-tool-batch record))
           (calls (chat-run-intervention--list
                   (and batch (chat-run-intervention--get batch 'calls))))
           (count-status
            (lambda (status)
              (seq-count
               (lambda (call)
                 (eq status
                     (chat-run-intervention--symbol
                      (chat-run-intervention--get call 'status))))
               calls)))
           (pending (funcall count-status 'planned))
           (running (funcall count-status 'running))
           (unknown (funcall count-status 'unknown-after-restart))
           (state (chat-run-intervention-state record))
           (classification
            (chat-run-intervention-restart-classification record)))
      (list
       :run-id (chat-run-intervention-run-id record)
       :revision (chat-run-intervention-revision record)
       :state state
       :phase (chat-run-intervention-reached-phase record)
       :boundary (chat-run-intervention-reached-boundary record)
       :next-action (chat-run-intervention-next-action record)
       :elapsed-seconds
       (max 0 (/ (- (chat-run-intervention--now)
                    (chat-run-intervention-created-at record))
                 1000.0))
       :pending-tools pending
       :running-tools running
       :unknown-tools unknown
       :restart-classification classification
       :restart-risk (or (> unknown 0) classification)
       :live-runtime
       (and (chat-run-intervention-runtime-run
             session (chat-run-intervention-run-id record))
            t)
       :stop-enabled (not (eq state 'stopping))))))

(defun chat-run-intervention--save (session records)
  "Persist bounded RECORDS in SESSION."
  (unless (and (integerp chat-run-intervention-max-records)
               (> chat-run-intervention-max-records 0))
    (signal 'chat-run-intervention-invalid
            '("intervention retention must be positive")))
  (let* ((ordered
          (sort records
                (lambda (left right)
                  (let ((left-time
                         (chat-run-intervention-updated-at left))
                        (right-time
                         (chat-run-intervention-updated-at right)))
                    (if (= left-time right-time)
                        (string-lessp
                         (chat-run-intervention-run-id left)
                         (chat-run-intervention-run-id right))
                      (> left-time right-time))))))
         (active
          (seq-remove
           (lambda (record)
             (memq (chat-run-intervention-state record)
                   chat-run-intervention-terminal-states))
           ordered))
         (terminal
          (seq-filter
           (lambda (record)
             (memq (chat-run-intervention-state record)
                   chat-run-intervention-terminal-states))
           ordered)))
    (when (> (length active) chat-run-intervention-max-records)
      (signal 'chat-run-intervention-invalid
              '("too many nonterminal intervention records")))
    (setq records
          (mapcar
           #'chat-run-intervention--compact-terminal-record
           (seq-take (append active terminal)
                     chat-run-intervention-max-records)))
    (chat-session-metadata-set
     session chat-run-intervention-metadata-key
     (vconcat (mapcar #'chat-run-intervention-to-alist records)))
    (setf (chat-session-updated-at session) (current-time))
    (when (and (boundp 'chat-session-auto-save) chat-session-auto-save)
      (chat-session-save-state session))
    records))

(defun chat-run-intervention--replace (session record)
  "Persist RECORD as RUN-ID's sole value in SESSION."
  (setf (chat-run-intervention-runtime-instance-id record)
        chat-run-intervention-runtime-instance-id)
  (let ((rest
         (cl-remove (chat-run-intervention-run-id record)
                    (chat-run-intervention-list session)
                    :key #'chat-run-intervention-run-id :test #'equal)))
    (chat-run-intervention--save session (cons record rest))
    (chat-run-intervention--clone record)))

(defun chat-run-intervention--event-payload
    (record &optional operation operation-id accepted idempotent reason
            boundary-id)
  "Return bounded event facts for RECORD and transition arguments."
  (delq
   nil
   `((runId . ,(chat-run-intervention-run-id record))
     (revision . ,(chat-run-intervention-revision record))
     (state . ,(symbol-name (chat-run-intervention-state record)))
     ,(when operation (cons 'operation (symbol-name operation)))
     ,(when operation-id (cons 'operationId operation-id))
     ,(when boundary-id (cons 'boundaryId boundary-id))
     (accepted . ,(if accepted t :json-false))
     (idempotent . ,(if idempotent t :json-false))
     ,(when (chat-run-intervention-reached-phase record)
        (cons 'phase
              (symbol-name (chat-run-intervention-reached-phase record))))
     ,(when (chat-run-intervention-reached-boundary record)
        (cons 'boundary
              (symbol-name (chat-run-intervention-reached-boundary record))))
     ,(when (chat-run-intervention-restart-classification record)
        (cons
         'restartClassification
         (symbol-name
          (chat-run-intervention-restart-classification record))))
     ,(when reason (cons 'reason reason)))))

(defun chat-run-intervention--emit
    (type record &optional operation operation-id accepted idempotent reason
          boundary-id)
  "Emit TYPE for RECORD with bounded transition facts."
  (chat-event-emit
   type :session-id (chat-run-intervention-session-id record)
   :turn-id (chat-run-intervention-turn-id record)
   :task-id (chat-run-intervention-task-id record)
   :source 'run-intervention :subject record
   :payload
   (chat-run-intervention--event-payload
    record operation operation-id accepted idempotent reason boundary-id)))

(defun chat-run-intervention--require (session run-id)
  "Return RUN-ID's record from SESSION or signal."
  (or (chat-run-intervention-current session run-id)
      (signal 'chat-run-intervention-not-found (list run-id))))

(defun chat-run-intervention--assert-revision (record expected)
  "Require RECORD to have EXPECTED revision."
  (unless (and (integerp expected)
               (= expected (chat-run-intervention-revision record)))
    (chat-run-intervention--emit
     'run-intervention-conflicted record nil nil nil nil "stale-revision")
    (signal 'chat-run-intervention-stale-revision
            (list expected (chat-run-intervention-revision record)))))

(cl-defun chat-run-intervention-open
    (session run-id &key turn-id task-id goal-id plan-id phase next-action
             execution-context)
  "Open and persist RUN-ID's intervention state in SESSION."
  (when-let* ((existing (chat-run-intervention-current session run-id)))
    (unless (and (equal (chat-session-id session)
                        (chat-run-intervention-session-id existing))
                 (equal turn-id (chat-run-intervention-turn-id existing))
                 (equal task-id (chat-run-intervention-task-id existing))
                 (equal goal-id (chat-run-intervention-goal-id existing))
                 (equal plan-id (chat-run-intervention-plan-id existing))
                 (or (null execution-context)
                     (equal execution-context
                            (chat-run-intervention-execution-context
                             existing))))
      (signal 'chat-run-intervention-operation-conflict (list run-id)))
    (cl-return-from chat-run-intervention-open existing))
  (let* ((now (chat-run-intervention--now))
         (record
          (chat-run-intervention-validate
           (chat-run-intervention-create-record
            :run-id run-id :session-id (chat-session-id session)
            :turn-id turn-id :task-id task-id :goal-id goal-id :plan-id plan-id
            :state 'running :reached-phase phase :reached-boundary 'opened
            :next-action (or next-action 'dispatch-model)
            :execution-context execution-context
            :created-at now :updated-at now))))
    (setq record (chat-run-intervention--replace session record))
    (chat-run-intervention--emit
     'run-intervention-opened record nil nil t nil nil)
    record))

(defun chat-run-intervention--target-state (state operation)
  "Return target state for STATE and OPERATION, or nil."
  (pcase operation
    ('pause (and (eq state 'running) 'pause-pending))
    ('hold (and (eq state 'running) 'hold-pending))
    ('resume (and (memq state '(pause-pending paused hold-pending held))
                  'running))
    ('stop (and (memq state
                      '(running pause-pending paused hold-pending held))
                'stopping))))

(defun chat-run-intervention--request-next-action (state)
  "Return the next action associated with requested STATE."
  (pcase state
    ((or 'pause-pending 'hold-pending) 'none)
    ('running 'dispatch-model)
    ('stopping 'none)))

(cl-defun chat-run-intervention-request
    (session run-id expected-revision operation operation-id
             &key execution-context)
  "Request OPERATION for RUN-ID using EXPECTED-REVISION and OPERATION-ID.
When EXECUTION-CONTEXT is non-nil, validate and persist it in the same revision."
  (unless (and (memq operation chat-run-intervention-operations)
               (chat-run-intervention--optional-id-p operation-id)
               operation-id)
    (signal 'chat-run-intervention-invalid '("invalid control operation")))
  (let ((record (chat-run-intervention--require session run-id)))
    (when execution-context
      (unless (chat-run-intervention-execution-context-valid-p
               execution-context (chat-session-id session) run-id
               (chat-run-intervention-task-id record))
        (signal 'chat-run-intervention-invalid
                '("invalid Agent execution context"))))
    (when (equal operation-id (chat-run-intervention-operation-id record))
      (unless (eq operation
                  (chat-run-intervention-requested-operation record))
        (chat-run-intervention--emit
         'run-intervention-conflicted record operation operation-id nil nil
         "operation-id-reused")
        (signal 'chat-run-intervention-operation-conflict
                (list operation-id)))
      (when (and execution-context
                 (not (equal execution-context
                             (chat-run-intervention-execution-context record))))
        (chat-run-intervention--emit
         'run-intervention-conflicted record operation operation-id nil nil
         "operation-id-reused-with-different-context")
        (signal 'chat-run-intervention-operation-conflict
                (list operation-id)))
      (chat-run-intervention--emit
       'run-intervention-transitioned record operation operation-id t t nil)
      (cl-return-from chat-run-intervention-request record))
    (chat-run-intervention--assert-revision record expected-revision)
    (let ((target
           (chat-run-intervention--target-state
            (chat-run-intervention-state record) operation)))
      (unless target
        (chat-run-intervention--emit
         'run-intervention-conflicted record operation operation-id nil nil
         "invalid-transition")
        (signal 'chat-run-intervention-transition-invalid
                (list (chat-run-intervention-state record) operation)))
      (setq record (chat-run-intervention--clone record))
      (let ((now (chat-run-intervention--now))
            (resume-action
             (or (chat-run-intervention-continuation-action record)
                 (and (not (eq (chat-run-intervention-next-action record)
                               'none))
                      (chat-run-intervention-next-action record))
                 'dispatch-model)))
        (setf (chat-run-intervention-revision record)
              (1+ (chat-run-intervention-revision record))
              (chat-run-intervention-state record) target
              (chat-run-intervention-requested-operation record) operation
              (chat-run-intervention-operation-id record) operation-id
              (chat-run-intervention-requested-at record) now
              (chat-run-intervention-continuation-action record)
              (if (eq operation 'resume)
                  nil
                (or (chat-run-intervention-continuation-action record)
                    (and (not (eq (chat-run-intervention-next-action record)
                                  'none))
                         (chat-run-intervention-next-action record))))
              (chat-run-intervention-next-action record)
              (if (eq operation 'resume)
                  resume-action
                (chat-run-intervention--request-next-action target))
              (chat-run-intervention-execution-context record)
              (or execution-context
                  (chat-run-intervention-execution-context record))
              (chat-run-intervention-updated-at record) now
              (chat-run-intervention-terminal-at record) nil
              (chat-run-intervention-restart-classification record) nil))
      (setq record (chat-run-intervention--replace session record))
      (chat-run-intervention--emit
       'run-intervention-transitioned record operation operation-id t nil nil)
      record)))

(defun chat-run-intervention--boundary-target-state (state boundary)
  "Return STATE after reaching BOUNDARY."
  (pcase state
    ('pause-pending 'paused)
    ('hold-pending (if (eq boundary 'before-model-request)
                       'held 'hold-pending))
    (_ state)))

(defun chat-run-intervention--boundary-next-action (state supplied)
  "Return the next action for STATE, otherwise SUPPLIED."
  (pcase state
    ('paused 'resume-or-stop)
    ('held 'incorporate-resume-or-stop)
    (_ supplied)))

(cl-defun chat-run-intervention-reach-boundary
    (session run-id expected-revision phase boundary boundary-id
             &key response-ref effect-plan-ref tool-batch-id next-action
             execution-context)
  "Persist RUN-ID reaching a safe PHASE and BOUNDARY.

BOUNDARY-ID makes repeated delivery idempotent."
  (unless (and (memq phase chat-run-intervention-phases)
               (memq boundary chat-run-intervention-boundaries)
               (chat-run-intervention--optional-id-p boundary-id)
               boundary-id
               (or (null next-action)
                   (memq next-action chat-run-intervention-next-actions)))
    (signal 'chat-run-intervention-invalid '("invalid safe boundary")))
  (let ((record (chat-run-intervention--require session run-id)))
    (when (equal boundary-id (chat-run-intervention-boundary-id record))
      (unless (and (eq phase (chat-run-intervention-reached-phase record))
                   (eq boundary
                       (chat-run-intervention-reached-boundary record)))
        (chat-run-intervention--emit
         'run-intervention-conflicted record nil nil nil nil
         "boundary-id-reused" boundary-id)
        (signal 'chat-run-intervention-operation-conflict
                (list boundary-id)))
      (chat-run-intervention--emit
       'run-intervention-boundary-reached record nil nil t t nil boundary-id)
      (cl-return-from chat-run-intervention-reach-boundary record))
    (chat-run-intervention--assert-revision record expected-revision)
    (when (memq (chat-run-intervention-state record)
                '(paused held stopped closed))
      (chat-run-intervention--emit
       'run-intervention-conflicted record nil nil nil nil
       "run-not-advancing" boundary-id)
      (signal 'chat-run-intervention-transition-invalid
              (list (chat-run-intervention-state record) boundary)))
    (setq record (chat-run-intervention--clone record))
    (let* ((now (chat-run-intervention--now))
           (target
            (chat-run-intervention--boundary-target-state
             (chat-run-intervention-state record) boundary)))
      (setf (chat-run-intervention-revision record)
            (1+ (chat-run-intervention-revision record))
            (chat-run-intervention-state record) target
            (chat-run-intervention-reached-phase record) phase
            (chat-run-intervention-reached-boundary record) boundary
            (chat-run-intervention-boundary-id record) boundary-id
            (chat-run-intervention-response-ref record) response-ref
            (chat-run-intervention-effect-plan-ref record) effect-plan-ref
            (chat-run-intervention-tool-batch-id record)
            (or tool-batch-id
                (chat-run-intervention-tool-batch-id record))
            (chat-run-intervention-next-action record)
            (chat-run-intervention--boundary-next-action target next-action)
            (chat-run-intervention-continuation-action record)
            (and (memq target '(paused held)) next-action)
            (chat-run-intervention-execution-context record)
            (or execution-context
                (chat-run-intervention-execution-context record))
            (chat-run-intervention-updated-at record) now))
    (setq record (chat-run-intervention--replace session record))
    (chat-run-intervention--emit
     'run-intervention-boundary-reached record nil nil t nil nil boundary-id)
    record))

(cl-defun chat-run-intervention-complete-stop
    (session run-id expected-revision completion-id
             &optional restart-classification)
  "Mark a stopping RUN-ID stopped using COMPLETION-ID."
  (unless (and (chat-run-intervention--optional-id-p completion-id)
               completion-id
               (or (null restart-classification)
                   (memq restart-classification
                         chat-run-intervention-restart-classifications)))
    (signal 'chat-run-intervention-invalid '("invalid stop completion")))
  (let ((record (chat-run-intervention--require session run-id)))
    (when (equal completion-id (chat-run-intervention-boundary-id record))
      (unless (eq 'stopped (chat-run-intervention-state record))
        (signal 'chat-run-intervention-operation-conflict
                (list completion-id)))
      (chat-run-intervention--emit
       'run-intervention-stopped record 'stop
       (chat-run-intervention-operation-id record) t t nil completion-id)
      (cl-return-from chat-run-intervention-complete-stop record))
    (chat-run-intervention--assert-revision record expected-revision)
    (unless (eq 'stopping (chat-run-intervention-state record))
      (chat-run-intervention--emit
       'run-intervention-conflicted record 'stop
       (chat-run-intervention-operation-id record) nil nil
       "run-not-stopping" completion-id)
      (signal 'chat-run-intervention-transition-invalid
              (list (chat-run-intervention-state record) 'stopped)))
    (setq record (chat-run-intervention--clone record))
    (let ((now (chat-run-intervention--now)))
      (setf (chat-run-intervention-revision record)
            (1+ (chat-run-intervention-revision record))
            (chat-run-intervention-state record) 'stopped
            (chat-run-intervention-reached-phase record) 'finished
            (chat-run-intervention-reached-boundary record) 'stopped
            (chat-run-intervention-boundary-id record) completion-id
            (chat-run-intervention-next-action record) 'none
            (chat-run-intervention-restart-classification record)
            restart-classification
            (chat-run-intervention-terminal-outcome record) 'stopped
            (chat-run-intervention-terminal-at record) now
            (chat-run-intervention-updated-at record) now))
    (setq record (chat-run-intervention--replace session record))
    (chat-run-intervention--emit
     'run-intervention-stopped record 'stop
     (chat-run-intervention-operation-id record) t nil nil completion-id)
    record))

(cl-defun chat-run-intervention-close
    (session run-id expected-revision completion-id outcome)
  "Close RUN-ID normally with terminal OUTCOME using COMPLETION-ID."
  (unless (and (chat-run-intervention--optional-id-p completion-id)
               completion-id
               (memq outcome chat-run-intervention-terminal-outcomes))
    (signal 'chat-run-intervention-invalid '("invalid run close")))
  (let ((record (chat-run-intervention--require session run-id)))
    (when (equal completion-id (chat-run-intervention-boundary-id record))
      (unless (and (eq 'closed (chat-run-intervention-state record))
                   (eq outcome
                       (chat-run-intervention-terminal-outcome record)))
        (signal 'chat-run-intervention-operation-conflict
                (list completion-id)))
      (cl-return-from chat-run-intervention-close record))
    (chat-run-intervention--assert-revision record expected-revision)
    (when (memq (chat-run-intervention-state record)
                chat-run-intervention-terminal-states)
      (signal 'chat-run-intervention-transition-invalid
              (list (chat-run-intervention-state record) 'closed)))
    (setq record (chat-run-intervention--clone record))
    (let ((now (chat-run-intervention--now)))
      (setf (chat-run-intervention-revision record)
            (1+ (chat-run-intervention-revision record))
            (chat-run-intervention-state record) 'closed
            (chat-run-intervention-reached-phase record) 'finished
            (chat-run-intervention-reached-boundary record) 'closed
            (chat-run-intervention-boundary-id record) completion-id
            (chat-run-intervention-next-action record) 'none
            (chat-run-intervention-terminal-outcome record) outcome
            (chat-run-intervention-terminal-at record) now
            (chat-run-intervention-updated-at record) now))
    (setq record (chat-run-intervention--replace session record))
    (chat-run-intervention--emit
     'run-intervention-closed record nil nil t nil nil completion-id)
    record))

(defun chat-run-intervention--json-value (value)
  "Return a stable JSON-safe copy of VALUE with string object keys."
  (cond
   ((hash-table-p value)
    (let (entries)
      (maphash
       (lambda (key item)
         (push (cons (format "%s" key)
                     (chat-run-intervention--json-value item))
               entries))
       value)
      (sort entries (lambda (left right)
                      (string-lessp (car left) (car right))))))
   ((vectorp value)
    (vconcat (mapcar #'chat-run-intervention--json-value
                     (append value nil))))
   ((and (listp value)
         (seq-every-p (lambda (entry)
                        (and (consp entry)
                             (or (symbolp (car entry))
                                 (stringp (car entry)))))
                      value))
    (mapcar (lambda (entry)
              (cons (if (symbolp (car entry))
                        (symbol-name (car entry))
                      (car entry))
                    (chat-run-intervention--json-value (cdr entry))))
            value))
   ((listp value)
    (vconcat (mapcar #'chat-run-intervention--json-value value)))
   ((stringp value) (substring-no-properties value))
   ((or (null value) (numberp value)
        (eq value t) (eq value :json-false))
    value)
   ((symbolp value) (symbol-name value))
   (t (signal 'chat-run-intervention-invalid
              '("response contains a non-JSON value")))))

(defun chat-run-intervention--digest (value &optional omitted-key)
  "Return a stable digest of JSON-safe VALUE without OMITTED-KEY."
  (let* ((normalized (chat-run-intervention--json-value value))
         (payload
          (if omitted-key
              (cl-remove-if
               (lambda (entry) (equal omitted-key (car entry))) normalized)
            normalized)))
    (secure-hash
     'sha256
     (encode-coding-string (prin1-to-string payload) 'utf-8))))

(defun chat-run-intervention-seal-execution-context (context)
  "Normalize and seal durable execution CONTEXT with a content digest."
  (let* ((normalized (chat-run-intervention--json-value context))
         (without-digest (assoc-delete-all "digest" normalized))
         (digest (chat-run-intervention--digest without-digest)))
    (append without-digest (list (cons "digest" digest)))))

(defun chat-run-intervention-execution-context-get (context key)
  "Return KEY from durable execution CONTEXT."
  (chat-run-intervention--get context key))

(defun chat-run-intervention--execution-options-valid-p (options)
  "Return non-nil when OPTIONS is the bounded restart-safe flat sequence."
  (and (or (listp options) (vectorp options))
       (let ((items (append options nil)))
         (and (zerop (% (length items) 2))
              (cl-loop for (key _value) on items by #'cddr
                       always (member key
                                      '("temperature" "max-tokens"
                                        "timeout")))))))

(defun chat-run-intervention--execution-tool-call-valid-p (call)
  "Return non-nil when CALL has the canonical durable tool-call shape."
  (let ((id (chat-run-intervention--get call 'id))
        (name (chat-run-intervention--get call 'name))
        (keys (and (listp call) (mapcar #'car call))))
    (and (listp call)
         (= (length keys) (length (delete-dups (copy-sequence keys))))
         (seq-every-p (lambda (key)
                        (member key '("id" "name" "arguments")))
                      keys)
         (chat-run-intervention--optional-id-p id)
         (chat-run-intervention--optional-id-p name)
         name)))

(defun chat-run-intervention--execution-message-valid-p (message)
  "Return non-nil when MESSAGE can reconstruct one transcript message."
  (let ((id (chat-run-intervention--get message 'id))
        (role (chat-run-intervention--get message 'role))
        (content (chat-run-intervention--get message 'content)))
    (and (listp message)
         (chat-run-intervention--optional-id-p id) id
         (member role '(":system" ":user" ":assistant" ":tool"))
         (stringp content)
         (null (chat-run-intervention--get message 'rawRequest))
         (null (chat-run-intervention--get message 'rawResponse)))))

(defun chat-run-intervention--execution-message-sequence-entry-valid-p (entry)
  "Return non-nil when ENTRY is one durable message reference or value."
  (condition-case nil
      (let* ((normalized (chat-run-intervention--json-value entry))
             (keys (mapcar #'car normalized))
             (ref (chat-run-intervention--get normalized 'ref))
             (message (chat-run-intervention--get normalized 'message)))
        (and (listp normalized)
             (= (length keys) 1)
             (or (and (member "ref" keys)
                      (stringp ref)
                      (not (string-empty-p ref)))
                 (and (member "message" keys)
                      (chat-run-intervention--execution-message-valid-p
                       message)))))
    (error nil)))

(defun chat-run-intervention--pending-model-switch-valid-p (switch)
  "Return non-nil when SWITCH contains only executable non-secret facts."
  (or
   (null switch)
   (and (listp switch)
        (chat-run-intervention--optional-id-p
         (chat-run-intervention--get switch 'provider))
        (chat-run-intervention--get switch 'provider)
        (chat-run-intervention--optional-id-p
         (chat-run-intervention--get switch 'model))
        (chat-run-intervention--get switch 'model)
        (chat-run-intervention--optional-id-p
         (chat-run-intervention--get switch 'operationId))
        (chat-run-intervention--optional-id-p
         (chat-run-intervention--get switch 'source))
        (chat-run-intervention--execution-options-valid-p
         (chat-run-intervention--get switch 'requestOptions)))))

(defun chat-run-intervention--capability-refresh-valid-p (refresh)
  "Return non-nil when REFRESH is one bounded explicit transition."
  (or
   (null refresh)
   (let* ((keys (and (listp refresh) (mapcar #'car refresh)))
          (reason (chat-run-intervention--get refresh 'reason))
          (fields (chat-run-intervention--get refresh 'allowedFields))
          (field-list (and (or (vectorp fields) (listp fields))
                           (append fields nil))))
     (and (listp refresh)
          (= (length keys) (length (delete-dups (copy-sequence keys))))
          (seq-every-p (lambda (key)
                         (member key '("reason" "allowedFields")))
                       keys)
          (chat-run-intervention--optional-id-p reason)
          reason
          field-list
          (= (length field-list)
             (length (delete-dups (copy-sequence field-list))))
          (seq-every-p
           (lambda (field)
             (member field chat-run-intervention-capability-refresh-fields))
           field-list)))))

(defun chat-run-intervention-execution-context-valid-p
    (context session-id run-id task-id)
  "Return non-nil when CONTEXT is sealed and belongs to the given identities."
  (condition-case nil
      (let* ((normalized (chat-run-intervention--json-value context))
             (keys (mapcar #'car normalized))
             (digest (chat-run-intervention--get normalized 'digest))
             (provider (chat-run-intervention--get normalized 'provider))
             (model (chat-run-intervention--get normalized 'model))
             (profile-id (chat-run-intervention--get normalized 'profileId))
             (transport (chat-run-intervention--get normalized 'transport))
             (send-mode (chat-run-intervention--get normalized 'sendMode))
             (run-stage (chat-run-intervention--get normalized 'runStage))
             (step (chat-run-intervention--get normalized 'step))
             (step-budget (chat-run-intervention--get normalized 'stepBudget))
             (max-steps (chat-run-intervention--get normalized 'maxSteps))
             (turn (chat-run-intervention--get normalized 'turn))
             (phase (chat-run-intervention--get normalized 'phase))
             (project-root (chat-run-intervention--get normalized 'projectRoot))
             (target (chat-run-intervention--get normalized
                                                   'contextTargetPath))
             (message-sequence
              (chat-run-intervention--get normalized 'messageSequence))
             (incorporation-queue
              (chat-run-intervention--get normalized 'incorporationQueue))
             (successor-incorporation-queue
              (chat-run-intervention--get normalized
                                           'successorIncorporationQueue))
             (content (chat-run-intervention--get normalized 'content))
             (tool-calls (chat-run-intervention--get normalized 'toolCalls))
             (tool-results (chat-run-intervention--get normalized 'toolResults))
             (pending-response-ref
              (chat-run-intervention--get normalized 'pendingResponseRef))
             (pending-switch
              (chat-run-intervention--get normalized 'pendingModelSwitch))
             (capability-refresh
              (chat-run-intervention--get normalized 'capabilityRefresh)))
        (and (listp normalized)
             (= (length keys) (length (delete-dups (copy-sequence keys))))
             (seq-every-p
              (lambda (key)
                (member key chat-run-intervention-execution-context-keys))
              keys)
             (equal session-id
                    (chat-run-intervention--get normalized 'sessionId))
             (equal run-id (chat-run-intervention--get normalized 'runId))
             (equal task-id (chat-run-intervention--get normalized 'taskId))
             (stringp provider) (not (string-empty-p provider))
             (stringp model) (not (string-empty-p model))
             (or (null profile-id) (stringp profile-id))
             (member transport '("sync" "stream"))
             (or (null send-mode)
                 (member send-mode '("incorporate" "queue" "interrupt")))
             (member run-stage '("working" "summary"))
             (seq-every-p (lambda (value)
                            (and (integerp value) (>= value 0)))
                          (list step step-budget max-steps))
             (or (null turn) (and (integerp turn) (> turn 0)))
             (or (null phase) (stringp phase))
             (memq (chat-run-intervention--get normalized 'turnOpen)
                   '(t nil :json-false))
             (or (null project-root)
                 (and (stringp project-root)
                      (file-name-absolute-p project-root)))
             (or (null target)
                 (and (stringp target) (file-name-absolute-p target)))
             (memq (chat-run-intervention--get normalized 'nativeTools)
                   '(t nil :json-false))
             (or (vectorp message-sequence) (listp message-sequence))
             (seq-every-p
              #'chat-run-intervention--execution-message-sequence-entry-valid-p
              (append message-sequence nil))
             (or (vectorp incorporation-queue) (listp incorporation-queue))
             (seq-every-p #'chat-run-intervention--execution-message-valid-p
                          (append incorporation-queue nil))
             (or (vectorp successor-incorporation-queue)
                 (listp successor-incorporation-queue))
             (seq-every-p #'chat-run-intervention--execution-message-valid-p
                          (append successor-incorporation-queue nil))
             (stringp content)
             (or (vectorp tool-calls) (listp tool-calls))
             (seq-every-p #'chat-run-intervention--execution-tool-call-valid-p
                          (append tool-calls nil))
             (or (vectorp tool-results) (listp tool-results))
             (seq-every-p (lambda (value)
                            (or (null value) (stringp value)))
                          (append tool-results nil))
             (chat-run-intervention--optional-id-p pending-response-ref)
             (chat-run-intervention--execution-options-valid-p
              (chat-run-intervention--get normalized 'requestOptions))
             (chat-run-intervention--execution-options-valid-p
              (chat-run-intervention--get normalized
                                           'followupRequestOptions))
             (chat-run-intervention--pending-model-switch-valid-p
              pending-switch)
             (chat-run-intervention--capability-refresh-valid-p
              capability-refresh)
             (seq-every-p
              (lambda (value)
                (or (null value) (and (integerp value) (>= value 0))))
              (mapcar
               (lambda (key) (chat-run-intervention--get normalized key))
               '(goalProjectionRevision workPlanProjectionRevision
                 workPlanFinalizationAttempts streamResumeAttempts)))
             (stringp digest)
             (equal digest
                    (chat-run-intervention--digest normalized "digest"))))
    (error nil)))

(defun chat-run-intervention-set-execution-context
    (session run-id expected-revision execution-context)
  "Replace RUN-ID's sealed EXECUTION-CONTEXT using EXPECTED-REVISION."
  (let ((record (chat-run-intervention--require session run-id)))
    (chat-run-intervention--assert-revision record expected-revision)
    (unless (chat-run-intervention-execution-context-valid-p
             execution-context (chat-session-id session) run-id
             (chat-run-intervention-task-id record))
      (signal 'chat-run-intervention-invalid
              '("invalid Agent execution context")))
    (setq record (chat-run-intervention--clone record))
    (setf (chat-run-intervention-revision record)
          (1+ (chat-run-intervention-revision record))
          (chat-run-intervention-execution-context record)
          (chat-run-intervention--deep-copy execution-context)
          (chat-run-intervention-updated-at record)
          (chat-run-intervention--now))
    (chat-run-intervention--replace session record)))

(defun chat-run-intervention-attach-runtime
    (session run-id expected-revision run)
  "Claim RUN-ID for executable RUN after a complete restart validation."
  (let ((record (chat-run-intervention--require session run-id)))
    (chat-run-intervention--assert-revision record expected-revision)
    (when (memq (chat-run-intervention-state record)
                chat-run-intervention-terminal-states)
      (signal 'chat-run-intervention-transition-invalid
              (list (chat-run-intervention-state record) 'attach)))
    (unless (chat-run-intervention-execution-context record)
      (signal 'chat-run-intervention-invalid
              '("run has no executable restart context")))
    (chat-run-intervention-register-runtime session run-id run)
    record))

(defun chat-run-intervention--call-arguments-digest (call)
  "Return a stable arguments digest for tool CALL."
  (chat-run-intervention--digest (or (plist-get call :arguments) nil)))

(defun chat-run-intervention--tool-batch-digest (batch)
  "Return BATCH's stable digest without its digest field."
  (chat-run-intervention--digest batch "digest"))

(defun chat-run-intervention--tool-batch-state (calls)
  "Return aggregate state for validated tool CALLS."
  (cond
   ((seq-some
     (lambda (call)
       (equal "unknown-after-restart"
              (chat-run-intervention--get call 'status)))
     calls)
    'needs-attention)
   ((seq-every-p
     (lambda (call)
       (member (chat-run-intervention--get call 'status)
               '("succeeded" "failed" "cancelled")))
     calls)
    'completed)
   (t 'active)))

(defun chat-run-intervention--tool-content-parts-normalize
    (value session-id run-id call-id)
  "Return VALUE as validated tool artifact parts for one durable call."
  (let ((parts (chat-content-parts-normalize nil value)))
    (dolist (part parts)
      (let* ((metadata (chat-content-part-metadata part))
             (provenance (and metadata (alist-get 'provenance metadata))))
        (unless (and (memq (chat-content-part-type part) '(image file))
                     (equal "tool" (alist-get 'producer provenance))
                     (equal session-id (alist-get 'sessionId provenance))
                     (equal run-id (alist-get 'runId provenance))
                     (equal call-id (alist-get 'toolCallId provenance)))
          (signal 'chat-run-intervention-invalid
                  '("tool artifact provenance does not match its call")))))
    parts))

(defun chat-run-intervention--tool-content-parts-json
    (parts session-id run-id call-id)
  "Return validated PARTS as JSON data bound to SESSION-ID, RUN-ID and CALL-ID."
  (vconcat
   (mapcar #'chat-content-part-to-json
           (chat-run-intervention--tool-content-parts-normalize
            parts session-id run-id call-id))))

(defun chat-run-intervention--validate-tool-call
    (call expected-index seen session-id run-id)
  "Validate batch CALL at EXPECTED-INDEX, recording its id in SEEN."
  (chat-run-intervention--assert-exact-keys
   call chat-run-intervention-tool-call-keys "durable tool call")
  (let* ((index (chat-run-intervention--get call 'index))
         (call-id (chat-run-intervention--get call 'callId))
         (name (chat-run-intervention--get call 'name))
         (arguments-digest
          (chat-run-intervention--get call 'argumentsDigest))
         (idempotency
          (chat-run-intervention--symbol
           (chat-run-intervention--get call 'idempotency)))
         (status
          (chat-run-intervention--symbol
           (chat-run-intervention--get call 'status)))
         (execution-id (chat-run-intervention--get call 'executionId))
         (result (chat-run-intervention--get call 'result))
         (disposition
          (chat-run-intervention--symbol
           (chat-run-intervention--get call 'restartDisposition)))
         (started-at (chat-run-intervention--get call 'startedAt))
         (completed-at (chat-run-intervention--get call 'completedAt)))
    (unless (and (integerp index) (= index expected-index)
                 (chat-run-intervention--optional-id-p call-id) call-id
                 (chat-run-intervention--optional-id-p name) name
                 (stringp arguments-digest) (= 64 (length arguments-digest))
                 (memq idempotency
                       chat-run-intervention-tool-call-idempotency)
                 (memq status chat-run-intervention-tool-call-statuses)
                 (chat-run-intervention--optional-id-p execution-id)
                 (or (null result)
                     (and (stringp result)
                          (<= (length result)
                              chat-run-intervention-tool-result-max-chars)))
                 (or (null disposition)
                     (memq disposition
                           chat-run-intervention-tool-call-restart-dispositions))
                 (or (null started-at) (numberp started-at))
                 (or (null completed-at) (numberp completed-at)))
      (signal 'chat-run-intervention-invalid
              '("invalid durable tool call")))
    (chat-run-intervention--tool-content-parts-normalize
     (chat-run-intervention--get call 'contentParts)
     session-id run-id call-id)
    (when (gethash call-id seen)
      (signal 'chat-run-intervention-invalid
              '("duplicate durable tool call id")))
    (puthash call-id t seen)
    (unless (eq (eq status 'unknown-after-restart) (not (null disposition)))
      (signal 'chat-run-intervention-invalid
              '("restart disposition does not match tool call status")))
    (when (and (memq status '(succeeded failed cancelled))
               (null completed-at))
      (signal 'chat-run-intervention-invalid
              '("terminal tool call lacks completion time")))
    call))

(defun chat-run-intervention--validate-tool-batch
    (batch session-id run-id batch-id)
  "Validate BATCH against SESSION-ID, RUN-ID and BATCH-ID."
  (let* ((normalized (chat-run-intervention--json-value batch))
         (stored-id (chat-run-intervention--get normalized 'batchId))
         (stored-run (chat-run-intervention--get normalized 'runId))
         (stored-session (chat-run-intervention--get normalized 'sessionId))
         (response-ref (chat-run-intervention--get normalized 'responseRef))
         (step (chat-run-intervention--get normalized 'step))
         (state
          (chat-run-intervention--symbol
           (chat-run-intervention--get normalized 'state)))
         (calls
          (chat-run-intervention--list
           (chat-run-intervention--get normalized 'calls)))
         (created-at (chat-run-intervention--get normalized 'createdAt))
         (updated-at (chat-run-intervention--get normalized 'updatedAt))
         (digest (chat-run-intervention--get normalized 'digest))
         (seen (make-hash-table :test #'equal)))
    (chat-run-intervention--assert-exact-keys
     normalized chat-run-intervention-tool-batch-keys "durable tool batch")
    (unless (and (equal stored-id batch-id)
                 (equal stored-run run-id)
                 (equal stored-session session-id)
                 (chat-run-intervention--optional-id-p response-ref)
                 response-ref
                 (integerp step) (> step 0)
                 (memq state '(active completed needs-attention))
                 (numberp created-at) (numberp updated-at)
                 (stringp digest) (= 64 (length digest)))
      (signal 'chat-run-intervention-invalid '("invalid durable tool batch")))
    (cl-loop for call in calls
             for index from 0
             do (chat-run-intervention--validate-tool-call
                 call index seen session-id run-id))
    (unless (and (eq state (chat-run-intervention--tool-batch-state calls))
                 (equal digest
                        (chat-run-intervention--tool-batch-digest normalized)))
      (signal 'chat-run-intervention-invalid
              '("durable tool batch integrity failure")))
    normalized))

(defun chat-run-intervention--bounded-tool-result (result)
  "Return RESULT as a bounded durable model-visible string."
  (let ((text (substring-no-properties
               (format "%s" (or result "")))))
    (if (> (length text) chat-run-intervention-tool-result-max-chars)
        (substring text 0 chat-run-intervention-tool-result-max-chars)
      text)))

(defun chat-run-intervention--tool-batch-with-digest (batch)
  "Return detached BATCH with refreshed state, time and digest."
  (let* ((copy (chat-run-intervention--deep-copy batch))
         (calls (chat-run-intervention--list
                 (chat-run-intervention--get copy 'calls)))
         (state (symbol-name
                 (chat-run-intervention--tool-batch-state calls))))
    (setcdr (assq 'state copy) state)
    (setcdr (assq 'updatedAt copy) (chat-run-intervention--now))
    (setq copy (assq-delete-all 'digest copy))
    (append copy
            `((digest . ,(chat-run-intervention--tool-batch-digest copy))))))

(defun chat-run-intervention--emit-tool-transition
    (type record batch call &optional reason)
  "Emit bounded TYPE facts for RECORD, BATCH and CALL."
  (chat-event-emit
   type :session-id (chat-run-intervention-session-id record)
   :turn-id (chat-run-intervention-turn-id record)
   :task-id (chat-run-intervention-task-id record)
   :source 'run-intervention :subject record
   :payload
   (delq nil
         `((runId . ,(chat-run-intervention-run-id record))
           (runRevision . ,(chat-run-intervention-revision record))
           (batchId . ,(chat-run-intervention--get batch 'batchId))
           (callId . ,(and call
                           (chat-run-intervention--get call 'callId)))
           (status . ,(and call
                           (chat-run-intervention--get call 'status)))
           (idempotency . ,(and call
                                (chat-run-intervention--get
                                 call 'idempotency)))
           (executionId . ,(and call
                                (chat-run-intervention--get
                                 call 'executionId)))
           ,(when reason (cons 'reason reason))))))

(defun chat-run-intervention-current-tool-batch (session run-id)
  "Return RUN-ID's detached durable tool batch from SESSION."
  (when-let* ((record (chat-run-intervention-current session run-id)))
    (chat-run-intervention--deep-copy
     (chat-run-intervention-tool-batch record))))

(defun chat-run-intervention--response-call-matches-p (stored call index)
  "Return non-nil when STORED describes response CALL at INDEX."
  (and (= index (chat-run-intervention--get stored 'index))
       (equal (plist-get call :id)
              (chat-run-intervention--get stored 'callId))
       (equal (plist-get call :name)
              (chat-run-intervention--get stored 'name))
       (equal (chat-run-intervention--call-arguments-digest call)
              (chat-run-intervention--get stored 'argumentsDigest))))

(defun chat-run-intervention--require-response-calls
    (session response-ref stored-calls)
  "Return RESPONSE-REF calls after matching them to STORED-CALLS."
  (let* ((response (chat-run-intervention-response-result session response-ref))
         (calls (and response (plist-get response :tool-calls))))
    (unless (and response (= (length calls) (length stored-calls))
                 (cl-loop for stored in stored-calls
                          for call in calls
                          for index from 0
                          always
                          (chat-run-intervention--response-call-matches-p
                           stored call index)))
      (signal 'chat-run-intervention-invalid
              '("tool batch no longer matches persisted response")))
    calls))

(cl-defun chat-run-intervention-plan-tool-batch
    (session run-id batch-id response-ref step call-facts)
  "Persist CALL-FACTS as RUN-ID's ordered BATCH-ID before execution."
  (let* ((record (chat-run-intervention--require session run-id))
         (existing (chat-run-intervention-tool-batch record)))
    (when existing
      (if (equal batch-id (chat-run-intervention-tool-batch-id record))
          (progn
            (chat-run-intervention--require-response-calls
             session response-ref
             (chat-run-intervention--list
              (chat-run-intervention--get existing 'calls)))
            (cl-return-from chat-run-intervention-plan-tool-batch
              (chat-run-intervention--deep-copy existing)))
        (when (eq 'active
                  (chat-run-intervention--symbol
                   (chat-run-intervention--get existing 'state)))
          (signal 'chat-run-intervention-transition-invalid
                  '("cannot replace an active tool batch")))))
    (unless (and (chat-run-intervention--optional-id-p batch-id) batch-id
                 (chat-run-intervention--optional-id-p response-ref)
                 response-ref
                 (integerp step) (> step 0)
                 (listp call-facts) call-facts)
      (signal 'chat-run-intervention-invalid '("invalid tool batch plan")))
    (let ((calls
           (cl-loop
            for facts in call-facts
            for index from 0
            for call = (plist-get facts :call)
            for idempotency = (plist-get facts :idempotency)
            collect
            (progn
              (unless (and (chat-run-intervention--optional-id-p
                            (plist-get call :id))
                           (plist-get call :id)
                           (chat-run-intervention--optional-id-p
                            (plist-get call :name))
                           (plist-get call :name)
                           (memq idempotency
                                 chat-run-intervention-tool-call-idempotency))
                (signal 'chat-run-intervention-invalid
                        '("invalid tool call plan")))
              `((index . ,index)
                (callId . ,(plist-get call :id))
                (name . ,(plist-get call :name))
                (argumentsDigest .
                                 ,(chat-run-intervention--call-arguments-digest
                                   call))
                (idempotency . ,(symbol-name idempotency))
                (status . "planned")
                (executionId . nil)
                (result . nil)
                (contentParts . [])
                (restartDisposition . nil)
                (startedAt . nil)
                (completedAt . nil)))))
          (now (chat-run-intervention--now)))
      (chat-run-intervention--require-response-calls
       session response-ref calls)
      (let* ((batch
              (chat-run-intervention--tool-batch-with-digest
               `((batchId . ,batch-id)
                 (runId . ,run-id)
                 (sessionId . ,(chat-session-id session))
                 (responseRef . ,response-ref)
                 (step . ,step)
                 (state . "active")
                 (calls . ,(vconcat calls))
                 (createdAt . ,now)
                 (updatedAt . ,now))))
             (updated (chat-run-intervention--clone record)))
        (setf (chat-run-intervention-revision updated)
              (1+ (chat-run-intervention-revision updated))
              (chat-run-intervention-response-ref updated) response-ref
              (chat-run-intervention-tool-batch-id updated) batch-id
              (chat-run-intervention-tool-batch updated) batch
              (chat-run-intervention-next-action updated) 'continue-tool-batch
              (chat-run-intervention-updated-at updated)
              (chat-run-intervention--now))
        (setq updated (chat-run-intervention--replace session updated))
        (chat-run-intervention--emit-tool-transition
         'run-tool-batch-planned updated batch nil)
        (chat-run-intervention--deep-copy batch)))))

(defun chat-run-intervention--mutate-tool-call
    (session run-id batch-id call-id mutator event-type &optional reason)
  "Apply MUTATOR to CALL-ID in BATCH-ID and persist EVENT-TYPE."
  (let* ((record (chat-run-intervention--require session run-id))
         (batch (chat-run-intervention--deep-copy
                 (chat-run-intervention-tool-batch record))))
    (unless (and batch
                 (equal batch-id (chat-run-intervention-tool-batch-id record)))
      (signal 'chat-run-intervention-not-found (list batch-id)))
    (let* ((calls (chat-run-intervention--list
                   (chat-run-intervention--get batch 'calls)))
           (call (seq-find
                  (lambda (entry)
                    (equal call-id
                           (chat-run-intervention--get entry 'callId)))
                  calls)))
      (unless call
        (signal 'chat-run-intervention-not-found (list call-id)))
      (funcall mutator call)
      (setq batch (chat-run-intervention--tool-batch-with-digest batch))
      (let ((updated (chat-run-intervention--clone record)))
        (setf (chat-run-intervention-revision updated)
              (1+ (chat-run-intervention-revision updated))
              (chat-run-intervention-tool-batch updated) batch
              (chat-run-intervention-updated-at updated)
              (chat-run-intervention--now))
        (setq updated (chat-run-intervention--replace session updated))
        (setq call
              (seq-find
               (lambda (entry)
                 (equal call-id
                        (chat-run-intervention--get entry 'callId)))
               (chat-run-intervention--list
                (chat-run-intervention--get batch 'calls))))
        (chat-run-intervention--emit-tool-transition
         event-type updated batch call reason)
        (chat-run-intervention--deep-copy call)))))

(defun chat-run-intervention-start-tool-call
    (session run-id batch-id call-id idempotency &optional execution-id)
  "Persist CALL-ID as running before dispatching it to an executor."
  (chat-run-intervention--mutate-tool-call
   session run-id batch-id call-id
   (lambda (call)
     (let ((status
            (chat-run-intervention--symbol
             (chat-run-intervention--get call 'status))))
       (unless (memq idempotency
                     chat-run-intervention-tool-call-idempotency)
         (signal 'chat-run-intervention-invalid '("invalid idempotency")))
       (unless (memq status '(planned running))
         (signal 'chat-run-intervention-transition-invalid
                 (list status 'running)))
       (setcdr (assq 'idempotency call) (symbol-name idempotency))
       (setcdr (assq 'status call) "running")
       (setcdr (assq 'executionId call) execution-id)
       (unless (chat-run-intervention--get call 'startedAt)
         (setcdr (assq 'startedAt call) (chat-run-intervention--now)))))
   'run-tool-call-transitioned))

(defun chat-run-intervention-attach-tool-execution
    (session run-id batch-id call-id execution-id)
  "Attach durable EXECUTION-ID to CALL-ID without changing its status."
  (unless (and (chat-run-intervention--optional-id-p execution-id)
               execution-id)
    (signal 'chat-run-intervention-invalid '("invalid execution identity")))
  (chat-run-intervention--mutate-tool-call
   session run-id batch-id call-id
   (lambda (call)
     (let ((existing (chat-run-intervention--get call 'executionId)))
       (when (and existing (not (equal existing execution-id)))
         (signal 'chat-run-intervention-operation-conflict
                 (list existing execution-id)))
       (setcdr (assq 'executionId call) execution-id)))
   'run-tool-call-transitioned))

(cl-defun chat-run-intervention-finish-tool-call
    (session run-id batch-id call-id status result
             &key execution-id content-parts)
  "Persist CALL-ID's terminal STATUS and bounded model-visible RESULT."
  (unless (memq status '(succeeded failed cancelled))
    (signal 'chat-run-intervention-invalid '("invalid terminal tool status")))
  (when (and content-parts (not (eq status 'succeeded)))
    (signal 'chat-run-intervention-invalid
            '("only successful tool calls can retain artifacts")))
  (let ((stored-parts
         (chat-run-intervention--tool-content-parts-json
          content-parts (chat-session-id session) run-id call-id)))
    (chat-run-intervention--mutate-tool-call
     session run-id batch-id call-id
     (lambda (call)
       (let ((current
              (chat-run-intervention--symbol
               (chat-run-intervention--get call 'status))))
         (unless (or (memq current '(planned running))
                     (eq current status))
           (signal 'chat-run-intervention-transition-invalid
                   (list current status)))
         (setcdr (assq 'status call) (symbol-name status))
         (when execution-id
           (setcdr (assq 'executionId call) execution-id))
         (setcdr (assq 'result call)
                 (chat-run-intervention--bounded-tool-result result))
         (setcdr (assq 'contentParts call) stored-parts)
         (setcdr (assq 'restartDisposition call) nil)
         (unless (chat-run-intervention--get call 'completedAt)
           (setcdr (assq 'completedAt call)
                   (chat-run-intervention--now)))))
     'run-tool-call-transitioned)))

(defun chat-run-intervention-cancel-open-tool-calls
    (session run-id reason &optional unresolved-call-ids)
  "Mark RUN-ID's planned and running tool calls cancelled for REASON.

Unknown-after-restart calls stay unknown because cancellation cannot prove
whether their effects happened.  Calls named by UNRESOLVED-CALL-IDS also stay
open so the durable record does not claim a cancellation that failed.  Return
the number of calls changed."
  (let* ((record (chat-run-intervention--require session run-id))
         (batch (chat-run-intervention--deep-copy
                 (chat-run-intervention-tool-batch record)))
         (calls (chat-run-intervention--list
                 (and batch (chat-run-intervention--get batch 'calls))))
         (now (chat-run-intervention--now))
         changed)
    (dolist (call calls)
      (when (and (memq (chat-run-intervention--symbol
                        (chat-run-intervention--get call 'status))
                       '(planned running))
                 (not (member (chat-run-intervention--get call 'callId)
                              unresolved-call-ids)))
        (setcdr (assq 'status call) "cancelled")
        (setcdr (assq 'result call)
                (chat-run-intervention--bounded-tool-result reason))
        (setcdr (assq 'contentParts call) [])
        (setcdr (assq 'restartDisposition call) nil)
        (setcdr (assq 'completedAt call) now)
        (push (chat-run-intervention--get call 'callId) changed)))
    (when changed
      (setq batch (chat-run-intervention--tool-batch-with-digest batch))
      (let ((updated (chat-run-intervention--clone record)))
        (setf (chat-run-intervention-revision updated)
              (1+ (chat-run-intervention-revision updated))
              (chat-run-intervention-tool-batch updated) batch
              (chat-run-intervention-updated-at updated) now)
        (setq updated (chat-run-intervention--replace session updated))
        (setq changed (nreverse changed))
        (dolist (call-id changed)
          (chat-run-intervention--emit-tool-transition
           'run-tool-call-transitioned updated batch
           (seq-find
            (lambda (call)
              (equal call-id
                     (chat-run-intervention--get call 'callId)))
            calls)
           reason))))
    (length changed)))

(cl-defun chat-run-intervention-reconcile-tool-call
    (session run-id batch-id call-id action
             &key postcondition renewed-authorization result)
  "Explicitly reconcile unknown CALL-ID using ACTION and observed evidence."
  (chat-run-intervention--mutate-tool-call
   session run-id batch-id call-id
   (lambda (call)
     (let ((status
            (chat-run-intervention--symbol
             (chat-run-intervention--get call 'status)))
           (idempotency
            (chat-run-intervention--symbol
             (chat-run-intervention--get call 'idempotency))))
       (unless (eq status 'unknown-after-restart)
         (signal 'chat-run-intervention-transition-invalid
                 (list status action)))
       (pcase action
         ('retry
          (unless (eq postcondition 'absent)
            (signal 'chat-run-intervention-transition-invalid
                    '("retry requires an observed absent postcondition")))
          (when (and (eq idempotency 'non-idempotent)
                     (not renewed-authorization))
            (signal 'chat-run-intervention-transition-invalid
                    '("non-idempotent retry requires renewed authorization")))
          (setcdr (assq 'status call) "planned")
          (setcdr (assq 'executionId call) nil)
          (setcdr (assq 'result call) nil)
          (setcdr (assq 'contentParts call) [])
          (setcdr (assq 'restartDisposition call) nil)
          (setcdr (assq 'startedAt call) nil)
          (setcdr (assq 'completedAt call) nil))
         ((or 'succeeded 'failed)
          (setcdr (assq 'status call) (symbol-name action))
          (setcdr (assq 'result call)
                  (chat-run-intervention--bounded-tool-result result))
          (setcdr (assq 'contentParts call) [])
          (setcdr (assq 'restartDisposition call) nil)
          (setcdr (assq 'completedAt call)
                  (chat-run-intervention--now)))
         (_
          (signal 'chat-run-intervention-invalid
                  '("invalid tool reconciliation action"))))))
   'run-tool-call-reconciled))

(defun chat-run-intervention-reconstruct-continuation (session run-id)
  "Rebuild RUN-ID's response and ordered tool continuation from SESSION."
  (let* ((record (chat-run-intervention--require session run-id))
         (action (or (chat-run-intervention-continuation-action record)
                     (chat-run-intervention-next-action record)))
         (response-ref (chat-run-intervention-response-ref record))
         (response (and response-ref
                        (chat-run-intervention-response-result
                         session response-ref)))
         (batch (chat-run-intervention-tool-batch record)))
    (unless (or response (memq action '(dispatch-model prepare-next-request)))
      (signal 'chat-run-intervention-invalid
              '("run continuation lacks a durable response")))
    (if (null batch)
        (list :ready t :action action
              :response response)
      (let* ((stored-calls
              (chat-run-intervention--list
               (chat-run-intervention--get batch 'calls)))
             (calls (chat-run-intervention--require-response-calls
                     session response-ref stored-calls))
             pending unknown results content-parts failures)
        (cl-loop
         for stored in stored-calls
         for call in calls
         for status = (chat-run-intervention--symbol
                       (chat-run-intervention--get stored 'status))
         do
         (push (chat-run-intervention--get stored 'result) results)
         (push
          (chat-run-intervention--tool-content-parts-normalize
           (chat-run-intervention--get stored 'contentParts)
           (chat-session-id session) run-id
           (chat-run-intervention--get stored 'callId))
          content-parts)
         (push (and (memq status '(failed cancelled)) t) failures)
         (pcase status
           ('planned (push call pending))
           ('unknown-after-restart
            (push (list
                   :call-id (chat-run-intervention--get stored 'callId)
                   :name (chat-run-intervention--get stored 'name)
                   :idempotency
                   (chat-run-intervention--symbol
                    (chat-run-intervention--get stored 'idempotency))
                   :disposition
                   (chat-run-intervention--symbol
                    (chat-run-intervention--get
                     stored 'restartDisposition))
                   :execution-id
                   (chat-run-intervention--get stored 'executionId))
                  unknown))))
        (list :ready (null unknown)
              :action action
              :response response
              :batch-id (chat-run-intervention--get batch 'batchId)
              :pending-calls (nreverse pending)
              :unknown-calls (nreverse unknown)
              :tool-results (nreverse results)
              :tool-content-parts (nreverse content-parts)
              :tool-failures (nreverse failures))))))

(defun chat-run-intervention--response-digest (record)
  "Return the stable digest of response RECORD without its digest field."
  (chat-run-intervention--digest record "digest"))

(defun chat-run-intervention--response-records (session)
  "Return validated pending response records from SESSION."
  (let ((raw (chat-session-metadata-get
              session chat-run-intervention-response-metadata-key)))
    (unless (or (null raw) (vectorp raw) (listp raw))
      (signal 'chat-run-intervention-invalid
              '("invalid pending response container")))
    (mapcar
     (lambda (stored)
       (let* ((record (chat-run-intervention--json-value stored))
              (reference (chat-run-intervention--get record 'responseRef))
              (run-id (chat-run-intervention--get record 'runId))
              (session-id (chat-run-intervention--get record 'sessionId))
              (step (chat-run-intervention--get record 'step))
              (provider (chat-run-intervention--get record 'provider))
              (model (chat-run-intervention--get record 'model))
              (content (chat-run-intervention--get record 'content))
              (content-parts
               (chat-run-intervention--response-content-parts-normalize
                (chat-run-intervention--get record 'contentParts)
                content session-id run-id))
              (reasoning (chat-run-intervention--get record 'reasoning))
              (finish-reason
               (chat-run-intervention--get record 'finishReason))
              (digest (chat-run-intervention--get record 'digest)))
         (chat-run-intervention--assert-exact-keys
          record chat-run-intervention-response-keys "pending response record")
         (unless (and (chat-run-intervention--optional-id-p reference) reference
                      (chat-run-intervention--optional-id-p run-id) run-id
                      (equal session-id (chat-session-id session))
                      (integerp step) (> step 0)
                      (stringp provider) (not (string-empty-p provider))
                      (stringp model) (not (string-empty-p model))
                      (stringp content)
                      (listp content-parts)
                      (or (null reasoning) (stringp reasoning))
                      (or (null finish-reason) (stringp finish-reason))
                      (stringp digest)
                      (equal digest
                             (chat-run-intervention--response-digest record)))
           (signal 'chat-run-intervention-invalid
                   '("invalid pending response record")))
         record))
     (chat-run-intervention--list raw))))

(defun chat-run-intervention--save-responses (session records)
  "Persist pending response RECORDS in SESSION."
  (chat-session-metadata-set
   session chat-run-intervention-response-metadata-key (vconcat records))
  (setf (chat-session-updated-at session) (current-time))
  (when (and (boundp 'chat-session-auto-save) chat-session-auto-save)
    (chat-session-save-state session))
  records)

(defun chat-run-intervention--response-tool-calls (calls)
  "Return validated normalized response records for tool CALLS."
  (vconcat
   (mapcar
    (lambda (call)
      (unless (and (chat-run-intervention--optional-id-p
                    (plist-get call :id))
                   (plist-get call :id)
                   (chat-run-intervention--optional-id-p
                    (plist-get call :name))
                   (plist-get call :name))
        (signal 'chat-run-intervention-invalid
                '("response contains an invalid tool call")))
      `((id . ,(plist-get call :id))
        (name . ,(plist-get call :name))
        (arguments .
                   ,(chat-run-intervention--json-value
                     (plist-get call :arguments)))))
    (or calls nil))))

(defun chat-run-intervention--response-content-parts-normalize
    (value content session-id run-id)
  "Return durable assistant VALUE bound to CONTENT, SESSION-ID and RUN-ID."
  (let ((parts (chat-content-parts-normalize nil value)))
    (dolist (part parts)
      (pcase (chat-content-part-type part)
        ('text nil)
        ((or 'image 'file)
         (let* ((metadata (chat-content-part-metadata part))
                (provenance (and metadata
                                 (alist-get 'provenance metadata))))
           (unless (and (equal "assistant"
                               (alist-get 'producer provenance))
                        (equal session-id
                               (alist-get 'sessionId provenance))
                        (equal run-id (alist-get 'runId provenance))
                        (null (alist-get 'toolCallId provenance)))
             (signal 'chat-run-intervention-invalid
                     '("assistant artifact provenance does not match response")))))
        (_
         (signal 'chat-run-intervention-invalid
                 '("response contains an unsupported content part")))))
    (when (and parts
               (not (equal (chat-content-parts-text parts) content)))
      (signal 'chat-run-intervention-invalid
              '("response content parts disagree with response text")))
    parts))

(defun chat-run-intervention--response-content-parts-json
    (parts content session-id run-id)
  "Return assistant PARTS as JSON bound to CONTENT, SESSION-ID and RUN-ID."
  (vconcat
   (mapcar #'chat-content-part-to-json
           (chat-run-intervention--response-content-parts-normalize
            parts content session-id run-id))))

(defun chat-run-intervention-persist-response
    (session run-id step response-ref request-id provider model result)
  "Persist normalized RESULT for RUN-ID at STEP and return RESPONSE-REF."
  (unless (and (chat-run-intervention--optional-id-p run-id) run-id
               (integerp step) (> step 0)
               (chat-run-intervention--optional-id-p response-ref) response-ref
               (chat-run-intervention--optional-id-p request-id)
               (symbolp provider)
               (stringp model) (not (string-empty-p model)))
    (signal 'chat-run-intervention-invalid '("invalid pending response")))
  (let* ((calls
          (chat-run-intervention--response-tool-calls
           (plist-get result :tool-calls)))
         (content (or (plist-get result :content) ""))
         (content-parts
          (chat-run-intervention--response-content-parts-json
           (plist-get result :content-parts) content
           (chat-session-id session) run-id))
         (record
          `((responseRef . ,response-ref)
            (runId . ,run-id)
            (sessionId . ,(chat-session-id session))
            (step . ,step)
            (requestId . ,request-id)
            (provider . ,(symbol-name provider))
            (model . ,model)
            (finishReason . ,(plist-get result :finish-reason))
            (content . ,content)
            (contentParts . ,content-parts)
            (reasoning . ,(plist-get result :reasoning))
            (toolCalls . ,calls)
            (createdAt . ,(chat-run-intervention--now))))
         (digest (chat-run-intervention--response-digest record))
         (records
          (cl-remove response-ref
                     (chat-run-intervention--response-records session)
                     :key (lambda (item)
                            (chat-run-intervention--get item 'responseRef))
                     :test #'equal)))
    (setq record (append record `((digest . ,digest))))
    (chat-run-intervention--save-responses session (cons record records))
    response-ref))

(defun chat-run-intervention-set-response-tool-calls
    (session response-ref calls)
  "Persist parsed CALLS for RESPONSE-REF before any effect is scheduled."
  (let* ((records (chat-run-intervention--response-records session))
         (record
          (seq-find
           (lambda (item)
             (equal response-ref
                    (chat-run-intervention--get item 'responseRef)))
           records))
         (normalized
          (chat-run-intervention--json-value
           (chat-run-intervention--response-tool-calls calls))))
    (unless record
      (signal 'chat-run-intervention-not-found (list response-ref)))
    (let ((stored
           (chat-run-intervention--get record 'toolCalls)))
      (unless (equal stored normalized)
        (when (> (length stored) 0)
          (signal 'chat-run-intervention-operation-conflict
                  '("persisted and parsed tool calls differ")))
        (setcdr (assoc "toolCalls" record) normalized)
        (setq record (assoc-delete-all "digest" record))
        (setq record
              (append
               record
               `(("digest" .
                   ,(chat-run-intervention--response-digest record)))))
        (setq records
              (mapcar
               (lambda (item)
                 (if (equal response-ref
                            (chat-run-intervention--get item 'responseRef))
                     record
                   item))
               records))
        (chat-run-intervention--save-responses session records)))
    response-ref))

(defun chat-run-intervention-response-result (session response-ref)
  "Return reconstructed transport result for RESPONSE-REF in SESSION."
  (when-let* ((record
               (seq-find
                (lambda (item)
                  (equal response-ref
                         (chat-run-intervention--get item 'responseRef)))
                (chat-run-intervention--response-records session))))
    (list
     :content (chat-run-intervention--get record 'content)
     :content-parts
     (chat-run-intervention--response-content-parts-normalize
      (chat-run-intervention--get record 'contentParts)
      (chat-run-intervention--get record 'content)
      (chat-session-id session)
      (chat-run-intervention--get record 'runId))
     :reasoning (chat-run-intervention--get record 'reasoning)
     :finish-reason (chat-run-intervention--get record 'finishReason)
     :tool-calls
     (mapcar
      (lambda (call)
        (list :id (chat-run-intervention--get call 'id)
              :name (chat-run-intervention--get call 'name)
              :arguments (chat-run-intervention--get call 'arguments)))
      (chat-run-intervention--list
       (chat-run-intervention--get record 'toolCalls))))))

(defun chat-run-intervention-clear-response (session response-ref)
  "Remove RESPONSE-REF from SESSION and return non-nil when it existed."
  (let* ((records (chat-run-intervention--response-records session))
         (remaining
          (cl-remove response-ref records
                     :key (lambda (item)
                            (chat-run-intervention--get item 'responseRef))
                     :test #'equal)))
    (when (< (length remaining) (length records))
      (chat-run-intervention--save-responses session remaining)
      t)))

(defun chat-run-intervention--recover-tool-batch (batch)
  "Return recovered BATCH and count of calls made unknown after restart."
  (when batch
    (let* ((copy (chat-run-intervention--deep-copy batch))
           (calls
            (chat-run-intervention--list
             (chat-run-intervention--get copy 'calls)))
           (changed 0))
      (dolist (call calls)
        (when (equal "running"
                     (chat-run-intervention--get call 'status))
          (let ((idempotency
                 (chat-run-intervention--symbol
                  (chat-run-intervention--get call 'idempotency))))
            (setcdr (assq 'status call) "unknown-after-restart")
            (setcdr (assq 'restartDisposition call)
                    (if (memq idempotency '(read-only idempotent))
                        "observe-before-retry"
                      "needs-attention"))
            (cl-incf changed))))
      (cons (and (> changed 0)
                 (chat-run-intervention--tool-batch-with-digest copy))
            changed))))

(defun chat-run-intervention--restart-state (state)
  "Return restart normalization facts for STATE."
  (pcase state
    ('running '(paused pause interrupted-running resume-or-stop))
    ('pause-pending
     '(paused pause pause-request-recovered resume-or-stop))
    ('hold-pending
     '(held hold hold-request-recovered incorporate-resume-or-stop))
    ('stopping
     '(stopped stop stop-reconciliation-required reconcile-effects))))

(defun chat-run-intervention-recover-after-restart (session)
  "Normalize interrupted records in SESSION and return changed records."
  (let ((records (chat-run-intervention-list session))
        changed)
    (dolist (record records)
      (unless (equal chat-run-intervention-runtime-instance-id
                     (chat-run-intervention-runtime-instance-id record))
        (let* ((batch-recovery
                (chat-run-intervention--recover-tool-batch
                 (chat-run-intervention-tool-batch record)))
               (recovered-batch (car-safe batch-recovery))
               (unknown-count (or (cdr-safe batch-recovery) 0))
               (facts
                (if (> unknown-count 0)
                    '(paused pause effect-reconciliation-required
                             reconcile-effects)
                  (chat-run-intervention--restart-state
                   (chat-run-intervention-state record)))))
          (when facts
            (let ((now (chat-run-intervention--now)))
              (setf (chat-run-intervention-revision record)
                    (1+ (chat-run-intervention-revision record))
                    (chat-run-intervention-runtime-instance-id record)
                    chat-run-intervention-runtime-instance-id
                    (chat-run-intervention-state record) (nth 0 facts)
                    (chat-run-intervention-requested-operation record)
                    (nth 1 facts)
                    (chat-run-intervention-operation-id record)
                    (or (chat-run-intervention-operation-id record)
                        (format "restart-%s-%d"
                                (chat-run-intervention-run-id record)
                                (chat-run-intervention-revision record)))
                    (chat-run-intervention-requested-at record)
                    (or (chat-run-intervention-requested-at record) now)
                    (chat-run-intervention-reached-phase record) 'restart
                    (chat-run-intervention-reached-boundary record)
                    'restart-recovery
                    (chat-run-intervention-boundary-id record)
                    (format "restart-boundary-%s-%d"
                            (chat-run-intervention-run-id record)
                            (chat-run-intervention-revision record))
                    (chat-run-intervention-restart-classification record)
                    (nth 2 facts)
                    (chat-run-intervention-continuation-action record)
                    (or (chat-run-intervention-continuation-action record)
                        (and (not (eq (chat-run-intervention-next-action record)
                                      'none))
                             (chat-run-intervention-next-action record)))
                    (chat-run-intervention-next-action record) (nth 3 facts)
                    (chat-run-intervention-tool-batch record)
                    (or recovered-batch
                        (chat-run-intervention-tool-batch record))
                    (chat-run-intervention-terminal-outcome record)
                    (and (eq (nth 0 facts) 'stopped) 'stopped)
                    (chat-run-intervention-terminal-at record)
                    (and (eq (nth 0 facts) 'stopped) now)
                    (chat-run-intervention-updated-at record) now)
              (push record changed))))))
    (when changed
      (setq changed (nreverse changed))
      (chat-run-intervention--save session records)
      (dolist (record changed)
        (chat-run-intervention--emit
         'run-intervention-recovered record
         (chat-run-intervention-requested-operation record)
         (chat-run-intervention-operation-id record) t nil nil)
        (when (eq 'effect-reconciliation-required
                  (chat-run-intervention-restart-classification record))
          (chat-run-intervention--emit-tool-transition
           'run-tool-batch-recovered record
           (chat-run-intervention-tool-batch record) nil
           "unresolved running calls require reconciliation"))))
    (mapcar #'chat-run-intervention--clone changed)))

(defun chat-run-intervention-recover-session-state (session)
  "Recover current run-control records in SESSION.

Run-control snapshots are rebuildable execution state, not conversation
history.  A malformed current record remains stored and unusable, but cannot
prevent the conversation itself from loading."
  (condition-case error-data
      (prog1 (chat-run-intervention-recover-after-restart session)
        (chat-session-metadata-remove
         session chat-run-intervention-recovery-error-key))
    (chat-run-intervention-invalid
     (chat-session-metadata-set
      session chat-run-intervention-recovery-error-key
      `((kind . "invalid-current-state")
        (message . ,(error-message-string error-data))))
     nil)))

(remove-hook 'chat-session-after-load-functions
             #'chat-run-intervention-recover-after-restart)
(add-hook 'chat-session-after-load-functions
          #'chat-run-intervention-recover-session-state)

(provide 'chat-run-intervention)
;;; chat-run-intervention.el ends here
