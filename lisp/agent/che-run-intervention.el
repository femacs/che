;;; che-run-intervention.el --- Durable Agent run control -*- lexical-binding: t; -*-

;; Copyright (C) 2026 che contributors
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
(require 'che-content)
(require 'che-event)
(require 'che-session)
(require 'che-task)

(defgroup che-run-intervention nil
  "Persistent control of one Agent run."
  :group 'chat)

(defcustom che-run-intervention-max-records 64
  "Maximum intervention records retained in one session."
  :type 'integer
  :group 'che-run-intervention)

(defconst che-run-intervention-metadata-key 'runInterventions)
(defconst che-run-intervention-response-metadata-key 'runPendingResponses)
(defconst che-run-intervention-recovery-error-key
  'runInterventionRecoveryError)
(defconst che-run-intervention-runtime-instance-id
  (format "runtime-%d-%d"
          (emacs-pid)
          (round (* 1000000 (float-time))))
  "Identity of the Emacs runtime that currently owns live run work.")
(defconst che-run-intervention-tool-call-statuses
  '(planned running succeeded failed cancelled unknown-after-restart))
(defconst che-run-intervention-tool-call-idempotency
  '(read-only idempotent non-idempotent))
(defconst che-run-intervention-tool-call-restart-dispositions
  '(observe-before-retry needs-attention))
(defconst che-run-intervention-tool-result-max-chars 8192)
(defconst che-run-intervention-states
  '(running pause-pending paused hold-pending held stopping stopped closed))
(defconst che-run-intervention-operations '(pause hold resume stop))
(defconst che-run-intervention-terminal-states '(stopped closed))
(defconst che-run-intervention-terminal-outcomes
  '(completed stopped error cancelled))
(defconst che-run-intervention-phases
  '(preparing model-request response-ready response-parsed tool-batch
    next-request finished restart))
(defconst che-run-intervention-boundaries
  '(opened response-persisted-before-parse response-parsed-before-effects
    tool-wave-complete before-model-request restart-recovery stopped closed))
(defconst che-run-intervention-next-actions
  '(dispatch-model parse-response execute-effects continue-tool-batch
    prepare-next-request resume-or-stop incorporate-resume-or-stop
    reconcile-before-resume reconcile-effects none))
(defconst che-run-intervention-restart-classifications
  '(interrupted-running pause-request-recovered hold-request-recovered
    stop-reconciliation-required restart-equivalent
    effect-reconciliation-required))
(defconst che-run-intervention-execution-context-keys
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

(defconst che-run-intervention-record-keys
  '("runId" "runtimeInstanceId" "revision" "sessionId" "turnId" "taskId"
    "goalId" "planId" "state" "requestedOperation" "operationId"
    "requestedAt" "reachedPhase" "reachedBoundary" "boundaryId"
    "responseRef" "effectPlanRef" "toolBatchId" "toolBatch" "nextAction"
    "continuationAction" "executionContext" "restartClassification"
    "createdAt" "updatedAt" "terminalOutcome" "terminalAt")
  "Exact fields in one durable run intervention record.")

(defconst che-run-intervention-tool-call-keys
  '("index" "callId" "name" "argumentsDigest" "idempotency" "status"
    "executionId" "result" "contentParts" "restartDisposition" "startedAt"
    "completedAt")
  "Exact fields in one durable tool call.")

(defconst che-run-intervention-tool-batch-keys
  '("batchId" "runId" "sessionId" "responseRef" "step" "state" "calls"
    "createdAt" "updatedAt" "digest")
  "Exact fields in one durable tool batch.")

(defconst che-run-intervention-response-keys
  '("responseRef" "runId" "sessionId" "step" "requestId" "provider"
    "model" "finishReason" "content" "contentParts" "reasoning" "toolCalls"
    "createdAt" "digest")
  "Exact fields in one pending response record.")

(defconst che-run-intervention-capability-refresh-fields
  '("provider" "model" "protocol" "toolMenuVersion" "toolSchemas"
    "credential" "workspace" "workingDirectory" "plan" "workTargets")
  "Capability fields that a durable explicit transition may replace.")

(define-error 'che-run-intervention-invalid "Invalid run intervention")
(define-error 'che-run-intervention-not-found "Run intervention not found")
(define-error 'che-run-intervention-stale-revision
  "Stale run intervention revision")
(define-error 'che-run-intervention-transition-invalid
  "Invalid run intervention transition")
(define-error 'che-run-intervention-operation-conflict
  "Run intervention operation identity conflict")

(cl-defstruct
    (che-run-intervention
     (:constructor che-run-intervention-create-record
                   (&key run-id
                         (runtime-instance-id
                          che-run-intervention-runtime-instance-id)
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

(defvar che-run-intervention--runtime-runs (make-hash-table :test 'equal)
  "Process-local executable runs keyed by session and durable run id.")

(defun che-run-intervention--runtime-key (session run-id)
  "Return the process-local attachment key for SESSION and RUN-ID."
  (cons (che-session-id session) run-id))

(defun che-run-intervention-register-runtime (session run-id run)
  "Register executable RUN as SESSION's live RUN-ID projection."
  (unless run
    (signal 'che-run-intervention-invalid '("runtime attachment is empty")))
  (puthash (che-run-intervention--runtime-key session run-id)
           run che-run-intervention--runtime-runs)
  run)

(defun che-run-intervention-runtime-run (session run-id)
  "Return SESSION's process-local executable RUN-ID, or nil."
  (gethash (che-run-intervention--runtime-key session run-id)
           che-run-intervention--runtime-runs))

(defun che-run-intervention-unregister-runtime (session run-id &optional run)
  "Forget SESSION's live RUN-ID when it is RUN or RUN is omitted."
  (let* ((key (che-run-intervention--runtime-key session run-id))
         (current (gethash key che-run-intervention--runtime-runs)))
    (when (and current (or (null run) (eq current run)))
      (remhash key che-run-intervention--runtime-runs)
      t)))

(defun che-run-intervention--now ()
  "Return Unix time in milliseconds."
  (round (* 1000 (float-time))))

(defun che-run-intervention--get (object key)
  "Return KEY from decoded alist OBJECT."
  (or (cdr (assoc key object))
      (and (symbolp key) (cdr (assoc (symbol-name key) object)))))

(defun che-run-intervention--symbol (value)
  "Return VALUE as a symbol when it names one."
  (cond ((symbolp value) value)
        ((and (stringp value)
              (not (string-empty-p value))
              (<= (length value) 64))
         (intern value))))

(defun che-run-intervention--list (value)
  "Return vector or list VALUE as a list."
  (cond ((vectorp value) (append value nil))
        ((listp value) value)
        (t nil)))

(defun che-run-intervention--assert-exact-keys (object expected label)
  "Require OBJECT to contain exactly EXPECTED field names for LABEL."
  (unless (and (listp object) (seq-every-p #'consp object))
    (signal 'che-run-intervention-invalid (list (format "invalid %s" label))))
  (let ((actual (mapcar (lambda (entry) (format "%s" (car entry))) object)))
    (unless (and (= (length actual) (length (delete-dups (copy-sequence actual))))
                 (equal (sort actual #'string-lessp)
                        (sort (copy-sequence expected) #'string-lessp)))
      (signal 'che-run-intervention-invalid
              (list (format "invalid %s fields" label)))))
  object)

(defun che-run-intervention--deep-copy (value)
  "Return a detached copy of VALUE, including nested vectors."
  (cond
   ((hash-table-p value)
    (let ((copy (copy-hash-table value)))
      (maphash (lambda (key item)
                 (puthash key (che-run-intervention--deep-copy item) copy)) value)
      copy))
   ((vectorp value)
    (vconcat (mapcar #'che-run-intervention--deep-copy
                     (append value nil))))
   ((consp value)
    (cons (che-run-intervention--deep-copy (car value))
          (che-run-intervention--deep-copy (cdr value))))
   (t value)))

(defun che-run-intervention--optional-id-p (value)
  "Return non-nil when VALUE is nil or a bounded identifier."
  (or (null value)
      (and (stringp value)
           (not (string-empty-p value))
           (<= (length value) 256))))

(defun che-run-intervention-to-alist (record)
  "Return JSON-safe representation of RECORD."
  `((runId . ,(che-run-intervention-run-id record))
    (runtimeInstanceId .
                       ,(che-run-intervention-runtime-instance-id record))
    (revision . ,(che-run-intervention-revision record))
    (sessionId . ,(che-run-intervention-session-id record))
    (turnId . ,(che-run-intervention-turn-id record))
    (taskId . ,(che-run-intervention-task-id record))
    (goalId . ,(che-run-intervention-goal-id record))
    (planId . ,(che-run-intervention-plan-id record))
    (state . ,(symbol-name (che-run-intervention-state record)))
    (requestedOperation .
                        ,(and (che-run-intervention-requested-operation record)
                              (symbol-name
                               (che-run-intervention-requested-operation
                                record))))
    (operationId . ,(che-run-intervention-operation-id record))
    (requestedAt . ,(che-run-intervention-requested-at record))
    (reachedPhase .
                  ,(and (che-run-intervention-reached-phase record)
                        (symbol-name
                         (che-run-intervention-reached-phase record))))
    (reachedBoundary .
                     ,(and (che-run-intervention-reached-boundary record)
                           (symbol-name
                            (che-run-intervention-reached-boundary record))))
    (boundaryId . ,(che-run-intervention-boundary-id record))
    (responseRef . ,(che-run-intervention-response-ref record))
    (effectPlanRef . ,(che-run-intervention-effect-plan-ref record))
    (toolBatchId . ,(che-run-intervention-tool-batch-id record))
    (toolBatch . ,(che-run-intervention--deep-copy
                   (che-run-intervention-tool-batch record)))
    (nextAction .
                ,(and (che-run-intervention-next-action record)
                      (symbol-name
                       (che-run-intervention-next-action record))))
    (continuationAction .
                        ,(and
                          (che-run-intervention-continuation-action record)
                           (symbol-name
                           (che-run-intervention-continuation-action record))))
    (executionContext .
                      ,(che-run-intervention--deep-copy
                        (che-run-intervention-execution-context record)))
    (restartClassification .
                           ,(and
                             (che-run-intervention-restart-classification
                              record)
                             (symbol-name
                              (che-run-intervention-restart-classification
                               record))))
    (createdAt . ,(che-run-intervention-created-at record))
    (updatedAt . ,(che-run-intervention-updated-at record))
    (terminalOutcome .
                     ,(and (che-run-intervention-terminal-outcome record)
                           (symbol-name
                            (che-run-intervention-terminal-outcome record))))
    (terminalAt . ,(che-run-intervention-terminal-at record))))

(defun che-run-intervention-from-alist (data)
  "Decode and validate run intervention DATA."
  (che-run-intervention--assert-exact-keys
   data che-run-intervention-record-keys "intervention record")
  (che-run-intervention-validate
   (che-run-intervention-create-record
    :run-id (che-run-intervention--get data 'runId)
    :runtime-instance-id
    (che-run-intervention--get data 'runtimeInstanceId)
    :revision (che-run-intervention--get data 'revision)
    :session-id (che-run-intervention--get data 'sessionId)
    :turn-id (che-run-intervention--get data 'turnId)
    :task-id (che-run-intervention--get data 'taskId)
    :goal-id (che-run-intervention--get data 'goalId)
    :plan-id (che-run-intervention--get data 'planId)
    :state (che-run-intervention--symbol
            (che-run-intervention--get data 'state))
    :requested-operation
    (che-run-intervention--symbol
     (che-run-intervention--get data 'requestedOperation))
    :operation-id (che-run-intervention--get data 'operationId)
    :requested-at (che-run-intervention--get data 'requestedAt)
    :reached-phase
    (che-run-intervention--symbol
     (che-run-intervention--get data 'reachedPhase))
    :reached-boundary
    (che-run-intervention--symbol
     (che-run-intervention--get data 'reachedBoundary))
    :boundary-id (che-run-intervention--get data 'boundaryId)
    :response-ref (che-run-intervention--get data 'responseRef)
    :effect-plan-ref (che-run-intervention--get data 'effectPlanRef)
    :tool-batch-id (che-run-intervention--get data 'toolBatchId)
    :tool-batch (che-run-intervention--deep-copy
                 (che-run-intervention--get data 'toolBatch))
    :next-action
    (che-run-intervention--symbol
     (che-run-intervention--get data 'nextAction))
    :continuation-action
    (che-run-intervention--symbol
     (che-run-intervention--get data 'continuationAction))
    :execution-context
    (che-run-intervention--deep-copy
     (che-run-intervention--get data 'executionContext))
    :restart-classification
    (che-run-intervention--symbol
     (che-run-intervention--get data 'restartClassification))
    :created-at (che-run-intervention--get data 'createdAt)
    :updated-at (che-run-intervention--get data 'updatedAt)
    :terminal-outcome
    (che-run-intervention--symbol
     (che-run-intervention--get data 'terminalOutcome))
    :terminal-at (che-run-intervention--get data 'terminalAt))))

(defun che-run-intervention-validate (record)
  "Validate and return RECORD."
  (unless (and
           (che-run-intervention-p record)
           (che-run-intervention--optional-id-p
            (che-run-intervention-run-id record))
           (che-run-intervention-run-id record)
           (che-run-intervention--optional-id-p
            (che-run-intervention-runtime-instance-id record))
           (che-run-intervention-runtime-instance-id record)
           (che-run-intervention--optional-id-p
            (che-run-intervention-session-id record))
           (che-run-intervention-session-id record)
           (integerp (che-run-intervention-revision record))
           (> (che-run-intervention-revision record) 0)
           (memq (che-run-intervention-state record)
                 che-run-intervention-states)
           (or (null (che-run-intervention-requested-operation record))
               (memq (che-run-intervention-requested-operation record)
                     che-run-intervention-operations))
           (or (null (che-run-intervention-reached-phase record))
               (memq (che-run-intervention-reached-phase record)
                     che-run-intervention-phases))
           (or (null (che-run-intervention-reached-boundary record))
               (memq (che-run-intervention-reached-boundary record)
                     che-run-intervention-boundaries))
           (or (null (che-run-intervention-next-action record))
               (memq (che-run-intervention-next-action record)
                     che-run-intervention-next-actions))
           (or (null (che-run-intervention-continuation-action record))
               (memq (che-run-intervention-continuation-action record)
                     che-run-intervention-next-actions))
           (or (null (che-run-intervention-restart-classification record))
               (memq
                (che-run-intervention-restart-classification record)
                che-run-intervention-restart-classifications))
           (or (null (che-run-intervention-execution-context record))
               (che-run-intervention-execution-context-valid-p
                (che-run-intervention-execution-context record)
                (che-run-intervention-session-id record)
                (che-run-intervention-run-id record)
                (che-run-intervention-task-id record)))
           (seq-every-p
            #'che-run-intervention--optional-id-p
            (list (che-run-intervention-turn-id record)
                  (che-run-intervention-task-id record)
                  (che-run-intervention-goal-id record)
                  (che-run-intervention-plan-id record)
                  (che-run-intervention-operation-id record)
                  (che-run-intervention-boundary-id record)
                  (che-run-intervention-response-ref record)
                  (che-run-intervention-effect-plan-ref record)
                  (che-run-intervention-tool-batch-id record)))
           (numberp (che-run-intervention-created-at record))
           (numberp (che-run-intervention-updated-at record))
           (or (null (che-run-intervention-requested-at record))
               (numberp (che-run-intervention-requested-at record)))
           (or (null (che-run-intervention-terminal-at record))
               (numberp (che-run-intervention-terminal-at record))))
    (signal 'che-run-intervention-invalid '("invalid intervention record")))
  (when (not (eq (null (che-run-intervention-requested-operation record))
                 (null (che-run-intervention-operation-id record))))
    (signal 'che-run-intervention-invalid
            '("operation and operation id must appear together")))
  (let ((batch (che-run-intervention-tool-batch record))
        (batch-id (che-run-intervention-tool-batch-id record)))
    (when (and batch (null batch-id))
      (signal 'che-run-intervention-invalid
              '("tool batch and tool batch id must appear together")))
    (when batch
      (che-run-intervention--validate-tool-batch
       batch
       (che-run-intervention-session-id record)
       (che-run-intervention-run-id record)
       (che-run-intervention-tool-batch-id record))
      (unless (or (eq 'completed
                      (che-run-intervention--symbol
                       (che-run-intervention--get batch 'state)))
                  (equal (che-run-intervention-response-ref record)
                         (che-run-intervention--get batch 'responseRef)))
        (signal 'che-run-intervention-invalid
                '("tool batch response does not match run")))))
  (pcase (che-run-intervention-state record)
    ((or 'pause-pending 'paused)
     (unless (eq 'pause (che-run-intervention-requested-operation record))
       (signal 'che-run-intervention-invalid '("pause state lacks request"))))
    ((or 'hold-pending 'held)
     (unless (eq 'hold (che-run-intervention-requested-operation record))
       (signal 'che-run-intervention-invalid '("hold state lacks request"))))
    ((or 'stopping 'stopped)
     (unless (eq 'stop (che-run-intervention-requested-operation record))
       (signal 'che-run-intervention-invalid '("stop state lacks request")))))
  (when (not (eq (not (null
                       (memq (che-run-intervention-state record)
                             che-run-intervention-terminal-states)))
                 (and (not (null
                            (memq (che-run-intervention-terminal-outcome record)
                                  che-run-intervention-terminal-outcomes)))
                      (numberp (che-run-intervention-terminal-at record)))))
    (signal 'che-run-intervention-invalid
            '("terminal state and outcome must appear together")))
  record)

(defun che-run-intervention--clone (record)
  "Copy RECORD's nested containers once and validate the detached record."
  (let ((copy (copy-che-run-intervention record)))
    (setf (che-run-intervention-tool-batch copy)
          (che-run-intervention--deep-copy
           (che-run-intervention-tool-batch record))
          (che-run-intervention-execution-context copy)
          (che-run-intervention--deep-copy
           (che-run-intervention-execution-context record)))
    (che-run-intervention-validate copy)))

(defun che-run-intervention--compact-terminal-record (record)
  "Return RECORD without restart-only payload after it becomes terminal.

Stopped and closed runs cannot resume.  Their lifecycle fields remain durable,
but retaining the execution context makes every later state transition re-encode
old message histories and capability schemas.  Keep the already bounded tool
batch because its final call states are the audit evidence for stop and failed
cancellation."
  (if (not (memq (che-run-intervention-state record)
                 che-run-intervention-terminal-states))
      record
    (let ((copy (copy-che-run-intervention record)))
      (setf (che-run-intervention-execution-context copy) nil)
      copy)))

(defun che-run-intervention-list (session)
  "Return detached intervention records stored in SESSION."
  (let* ((raw (che-session-metadata-get
               session che-run-intervention-metadata-key))
         (_valid-container
          (unless (or (null raw) (vectorp raw) (listp raw))
            (signal 'che-run-intervention-invalid
                    '("invalid intervention record container"))))
         (records
         (mapcar
          #'che-run-intervention-from-alist
          (che-run-intervention--list raw)))
        (seen (make-hash-table :test #'equal)))
    (dolist (record records)
      (unless (equal (che-session-id session)
                     (che-run-intervention-session-id record))
        (signal 'che-run-intervention-invalid
                '("intervention belongs to another session")))
      (let ((run-id (che-run-intervention-run-id record)))
        (when (gethash run-id seen)
          (signal 'che-run-intervention-invalid
                  '("duplicate intervention run id")))
        (puthash run-id t seen)))
    records))

(defun che-run-intervention-current (session run-id)
  "Return RUN-ID's detached intervention record from SESSION."
  (seq-find (lambda (record)
              (equal run-id (che-run-intervention-run-id record)))
            (che-run-intervention-list session)))

(defun che-run-intervention-active (session)
  "Return SESSION's most recently updated nonterminal run record."
  (car
   (sort
    (seq-remove
     (lambda (record)
       (memq (che-run-intervention-state record)
             che-run-intervention-terminal-states))
     (che-run-intervention-list session))
    (lambda (left right)
      (> (che-run-intervention-updated-at left)
         (che-run-intervention-updated-at right))))))

(defun che-run-intervention-ui-projection (session)
  "Return a bounded read-only projection of SESSION's active Agent run."
  (when-let* ((record (che-run-intervention-active session)))
    (let* ((batch (che-run-intervention-tool-batch record))
           (calls (che-run-intervention--list
                   (and batch (che-run-intervention--get batch 'calls))))
           (count-status
            (lambda (status)
              (seq-count
               (lambda (call)
                 (eq status
                     (che-run-intervention--symbol
                      (che-run-intervention--get call 'status))))
               calls)))
           (pending (funcall count-status 'planned))
           (running (funcall count-status 'running))
           (unknown (funcall count-status 'unknown-after-restart))
           (state (che-run-intervention-state record))
           (classification
            (che-run-intervention-restart-classification record)))
      (list
       :run-id (che-run-intervention-run-id record)
       :revision (che-run-intervention-revision record)
       :state state
       :phase (che-run-intervention-reached-phase record)
       :boundary (che-run-intervention-reached-boundary record)
       :next-action (che-run-intervention-next-action record)
       :elapsed-seconds
       (max 0 (/ (- (che-run-intervention--now)
                    (che-run-intervention-created-at record))
                 1000.0))
       :pending-tools pending
       :running-tools running
       :unknown-tools unknown
       :restart-classification classification
       :restart-risk (or (> unknown 0) classification)
       :live-runtime
       (and (che-run-intervention-runtime-run
             session (che-run-intervention-run-id record))
            t)
       :stop-enabled (not (eq state 'stopping))))))

(defun che-run-intervention--stage-records (session records)
  "Stage validated bounded RECORDS in SESSION without performing I/O.
Callers preparing a commit must supply their own detached candidate Session."
  (unless (and (integerp che-run-intervention-max-records)
               (> che-run-intervention-max-records 0))
    (signal 'che-run-intervention-invalid
            '("intervention retention must be positive")))
  (let* ((ordered
          (sort (mapcar #'che-run-intervention--clone records)
                (lambda (left right)
                  (let ((left-time
                         (che-run-intervention-updated-at left))
                        (right-time
                         (che-run-intervention-updated-at right)))
                    (if (= left-time right-time)
                        (string-lessp
                         (che-run-intervention-run-id left)
                         (che-run-intervention-run-id right))
                      (> left-time right-time))))))
         (active
          (seq-remove
           (lambda (record)
             (memq (che-run-intervention-state record)
                   che-run-intervention-terminal-states))
           ordered))
         (terminal
          (seq-filter
           (lambda (record)
             (memq (che-run-intervention-state record)
                   che-run-intervention-terminal-states))
           ordered)))
    (when (> (length active) che-run-intervention-max-records)
      (signal 'che-run-intervention-invalid
              '("too many nonterminal intervention records")))
    (setq records
          (mapcar
           #'che-run-intervention--compact-terminal-record
           (seq-take (append active terminal)
                     che-run-intervention-max-records)))
    (che-session-metadata-set
     session che-run-intervention-metadata-key
     (vconcat (mapcar #'che-run-intervention-to-alist records)))
    (setf (che-session-updated-at session) (current-time))
    records))

(defun che-run-intervention--save (session records)
  "Persist bounded RECORDS in SESSION."
  (let ((staged (che-run-intervention--stage-records session records)))
    (when (and (boundp 'che-session-auto-save) che-session-auto-save)
      (che-session-save-state session))
    staged))

(defun che-run-intervention--close-active-task-marker (session record)
  "Release RECORD's foreground marker in the detached terminal SESSION."
  (let ((task-id (che-run-intervention-task-id record)))
    (when (and task-id
               (memq (che-run-intervention-state record)
                     che-run-intervention-terminal-states)
               (equal task-id (che-session-metadata-get session 'activeTaskId)))
      (let* ((task (and che-task--loaded-p
                        (gethash task-id che-task--registry)))
             (parent-id (and task (che-task-parent-id task)))
             (parent (and parent-id (gethash parent-id che-task--registry)))
             (replacement
              (and parent (eq 'running (che-task-status parent))
                   (equal (che-session-id session) (che-task-session-id parent))
                   (copy-sequence (che-task-id parent)))))
        (setf (che-session-metadata session)
              (assq-delete-all 'activeTaskId (che-session-metadata session)))
        (when replacement
          (che-session-metadata-set session 'activeTaskId replacement))))))

(defun che-run-intervention--stage-intervention-async
    (session record continuation &optional context)
  "Stage RECORD as sealed candidate, commit through ordered storage, then continue.

The intervention checkpoint is sealed before admission.  The live Session is read
only for publication CAS, never to choose the bytes written after a delay.  A
changed live state refuses publication and leaves continuation closed.

Returns the owned asynchronous handle.  CONTINUATION runs at most once, after
the commit is published.  A refused, failed, cancelled or indeterminate
candidate never continues."
  (require 'che-session-store)
  (require 'che-session)
  (unless (and (che-run-intervention-p record)
               (functionp continuation))
    (signal 'che-run-intervention-invalid '("invalid intervention staging")))
  (let* ((store (che-session-storage session))
         (record (che-run-intervention--clone record))
         (predecessor (che-session--owned-predecessor store))
         (source (if predecessor
                     (plist-get (che-session-store-candidate-sealed predecessor) :session)
                   session))
         (baseline (che-session--view-bytes (che-session--logical-view source)))
         (candidate (che-session--detached-session source))
         (context (che-session-store--copy-detached context))
         (run-id (che-run-intervention-run-id record)))
    (when (and (plist-get context :run-id)
               (not (equal run-id (plist-get context :run-id))))
      (signal 'che-run-intervention-invalid
              '("intervention Run context disagrees")))
    (setq context (plist-put context :run-id (copy-sequence run-id)))
    (setf (che-run-intervention-runtime-instance-id record)
          che-run-intervention-runtime-instance-id)
    (let* ((rest
            (cl-remove run-id
                       (che-run-intervention-list candidate)
                       :key #'che-run-intervention-run-id :test #'equal))
           (records (cons record rest)))
      (che-run-intervention--stage-records candidate records))
    (che-run-intervention--close-active-task-marker candidate record)
    (let* ((kind (if (che-session-store-established-p store)
                     'append-jsonl 'replace-jsonl))
           (seal (che-session--seal-candidate
                  candidate kind
                  (list (che-session--storage-state-entry candidate context))
                  context)))
      (che-session--commit-seal
       store seal
       (lambda (_value &rest _settled)
         (funcall continuation))
       (lambda (committed _handle)
         ;; The only live read after staging is this CAS.  Do not
         ;; overwrite input or an interruption admitted during the write.
         (unless (equal baseline
                        (che-session--view-bytes
                         (che-session--logical-view session)))
           (signal 'che-run-intervention-invalid
                   '("live Session changed before intervention publication")))
         (setf (che-session-metadata session)
               (che-session-store--copy-detached
                (che-session-metadata committed))
               (che-session-updated-at session)
               (che-session-store--copy-detached
                (che-session-updated-at committed))))))))

(defun che-run-intervention--replace (session record)
  "Persist RECORD as RUN-ID's sole value in SESSION.
This producer remains synchronous until coordinated Spec059 activation."
  (setf (che-run-intervention-runtime-instance-id record)
        che-run-intervention-runtime-instance-id)
  (let ((rest
         (cl-remove (che-run-intervention-run-id record)
                    (che-run-intervention-list session)
                    :key #'che-run-intervention-run-id :test #'equal)))
    (che-run-intervention--save session (cons record rest))
    (che-run-intervention--clone record)))

(defun che-run-intervention--event-payload
    (record &optional operation operation-id accepted idempotent reason
            boundary-id)
  "Return bounded event facts for RECORD and transition arguments."
  (delq
   nil
   `((runId . ,(che-run-intervention-run-id record))
     (revision . ,(che-run-intervention-revision record))
     (state . ,(symbol-name (che-run-intervention-state record)))
     ,(when operation (cons 'operation (symbol-name operation)))
     ,(when operation-id (cons 'operationId operation-id))
     ,(when boundary-id (cons 'boundaryId boundary-id))
     (accepted . ,(if accepted t :json-false))
     (idempotent . ,(if idempotent t :json-false))
     ,(when (che-run-intervention-reached-phase record)
        (cons 'phase
              (symbol-name (che-run-intervention-reached-phase record))))
     ,(when (che-run-intervention-reached-boundary record)
        (cons 'boundary
              (symbol-name (che-run-intervention-reached-boundary record))))
     ,(when (che-run-intervention-restart-classification record)
        (cons
         'restartClassification
         (symbol-name
          (che-run-intervention-restart-classification record))))
     ,(when reason (cons 'reason reason)))))

(defun che-run-intervention--emit
    (type record &optional operation operation-id accepted idempotent reason
          boundary-id)
  "Emit TYPE for RECORD with bounded transition facts."
  (che-event-emit
   type :session-id (che-run-intervention-session-id record)
   :turn-id (che-run-intervention-turn-id record)
   :task-id (che-run-intervention-task-id record)
   :source 'run-intervention :subject record
   :payload
   (che-run-intervention--event-payload
    record operation operation-id accepted idempotent reason boundary-id)))

(defun che-run-intervention--require (session run-id)
  "Return RUN-ID's record from SESSION or signal."
  (or (che-run-intervention-current session run-id)
      (signal 'che-run-intervention-not-found (list run-id))))

(defun che-run-intervention--require-prepared (session run-id)
  "Return RUN-ID from the owned preparation head, never as effect authority."
  (require 'che-session)
  (let* ((store (che-session-storage session))
         (predecessor (che-session--owned-predecessor store))
         (source (if predecessor
                     (plist-get (che-session-store-candidate-sealed predecessor)
                                :session)
                   session)))
    (che-run-intervention--require source run-id)))

(defun che-run-intervention--assert-revision (record expected)
  "Require RECORD to have EXPECTED revision."
  (unless (and (integerp expected)
               (= expected (che-run-intervention-revision record)))
    (che-run-intervention--emit
     'run-intervention-conflicted record nil nil nil nil "stale-revision")
    (signal 'che-run-intervention-stale-revision
            (list expected (che-run-intervention-revision record)))))

(cl-defun che-run-intervention-open
    (session run-id &key turn-id task-id goal-id plan-id phase next-action
             execution-context committed-continuation)
  "Commit RUN-ID's initial state, returning an owned asynchronous handle.
Exact duplicate binding returns nil and never replays COMMITTED-CONTINUATION."
  (unless (or (null committed-continuation) (functionp committed-continuation))
    (signal 'che-run-intervention-invalid '("invalid open continuation")))
  (let* ((now (che-run-intervention--now))
         (record
          (che-run-intervention-validate
           (che-run-intervention-create-record
            :run-id run-id :session-id (che-session-id session)
            :turn-id turn-id :task-id task-id :goal-id goal-id :plan-id plan-id
            :state 'running :reached-phase phase :reached-boundary 'opened
            :next-action (or next-action 'dispatch-model)
            :execution-context execution-context
            :created-at now :updated-at now)))
         (store (che-session-storage session))
         (predecessor (che-session--owned-predecessor store))
         (source (if predecessor
                     (plist-get (che-session-store-candidate-sealed predecessor) :session)
                   session))
         (existing (che-run-intervention-current source run-id)))
    (when existing
      (unless (and (equal (che-session-id session)
                          (che-run-intervention-session-id existing))
                   (equal turn-id (che-run-intervention-turn-id existing))
                   (equal task-id (che-run-intervention-task-id existing))
                   (equal goal-id (che-run-intervention-goal-id existing))
                   (equal plan-id (che-run-intervention-plan-id existing))
                   (or (null execution-context)
                       (equal (json-encode (che-run-intervention-execution-context record))
                              (json-encode (che-run-intervention-execution-context existing)))))
        (signal 'che-run-intervention-operation-conflict (list run-id)))
      (cl-return-from che-run-intervention-open nil))
    (che-run-intervention--stage-intervention-async
     session record
     (lambda ()
       (che-run-intervention--emit
        'run-intervention-opened
        (che-run-intervention-current session run-id) nil nil t nil nil)
       (when committed-continuation
         (funcall committed-continuation
                  (che-run-intervention-current session run-id))))
     (list :run-id run-id :task-id task-id
           :profile (and execution-context
                         (che-run-intervention-execution-context-get
                          execution-context 'profileId))))))

(defun che-run-intervention--target-state (state operation)
  "Return target state for STATE and OPERATION, or nil."
  (pcase operation
    ('pause (and (eq state 'running) 'pause-pending))
    ('hold (and (eq state 'running) 'hold-pending))
    ('resume (and (memq state '(pause-pending paused hold-pending held))
                  'running))
    ('stop (and (memq state
                      '(running pause-pending paused hold-pending held))
                'stopping))))

(defun che-run-intervention--request-next-action (state)
  "Return the next action associated with requested STATE."
  (pcase state
    ((or 'pause-pending 'hold-pending) 'none)
    ('running 'dispatch-model)
    ('stopping 'none)))

(cl-defun che-run-intervention-request
    (session run-id expected-revision operation operation-id
             &key execution-context committed-continuation)
  "Request OPERATION for RUN-ID using EXPECTED-REVISION and OPERATION-ID.
When EXECUTION-CONTEXT is non-nil, validate and persist it in the same revision.
Return an owned storage handle for new admission, nil for exact duplicate delivery.
COMMITTED-CONTINUATION receives committed state after ACK and transition observers;
it is never invoked on duplicate delivery or unsuccessful publication."
  (unless (and (or (null committed-continuation)
                   (functionp committed-continuation))
               (memq operation che-run-intervention-operations)
               (che-run-intervention--optional-id-p operation-id)
               operation-id)
    (signal 'che-run-intervention-invalid '("invalid control operation")))
  (let ((record (che-run-intervention--require-prepared session run-id)))
    (when execution-context
      (unless (che-run-intervention-execution-context-valid-p
               execution-context (che-session-id session) run-id
               (che-run-intervention-task-id record))
        (signal 'che-run-intervention-invalid
                '("invalid Agent execution context"))))
    (when (equal operation-id (che-run-intervention-operation-id record))
      (unless (eq operation
                  (che-run-intervention-requested-operation record))
        (che-run-intervention--emit
         'run-intervention-conflicted record operation operation-id nil nil
         "operation-id-reused")
        (signal 'che-run-intervention-operation-conflict
                (list operation-id)))
      (when (and execution-context
                 (not (equal execution-context
                             (che-run-intervention-execution-context record))))
        (che-run-intervention--emit
         'run-intervention-conflicted record operation operation-id nil nil
         "operation-id-reused-with-different-context")
        (signal 'che-run-intervention-operation-conflict
                (list operation-id)))
      (when (equal record (che-run-intervention-current session run-id))
        (che-run-intervention--emit
         'run-intervention-transitioned record operation operation-id t t nil))
      (cl-return-from che-run-intervention-request nil))
    (che-run-intervention--assert-revision record expected-revision)
    (let ((target
           (che-run-intervention--target-state
            (che-run-intervention-state record) operation)))
      (unless target
        (che-run-intervention--emit
         'run-intervention-conflicted record operation operation-id nil nil
         "invalid-transition")
        (signal 'che-run-intervention-transition-invalid
                (list (che-run-intervention-state record) operation)))
      (setq record (che-run-intervention--clone record))
      (let ((now (che-run-intervention--now))
            (resume-action
             (or (che-run-intervention-continuation-action record)
                 (and (not (eq (che-run-intervention-next-action record)
                               'none))
                      (che-run-intervention-next-action record))
                 'dispatch-model)))
        (setf (che-run-intervention-revision record)
              (1+ (che-run-intervention-revision record))
              (che-run-intervention-state record) target
              (che-run-intervention-requested-operation record) operation
              (che-run-intervention-operation-id record) operation-id
              (che-run-intervention-requested-at record) now
              (che-run-intervention-continuation-action record)
              (if (eq operation 'resume)
                  nil
                (or (che-run-intervention-continuation-action record)
                    (and (not (eq (che-run-intervention-next-action record)
                                  'none))
                         (che-run-intervention-next-action record))))
              (che-run-intervention-next-action record)
              (if (eq operation 'resume)
                  resume-action
                (che-run-intervention--request-next-action target))
              (che-run-intervention-execution-context record)
              (or execution-context
                  (che-run-intervention-execution-context record))
              (che-run-intervention-updated-at record) now
              (che-run-intervention-terminal-at record) nil
              (che-run-intervention-restart-classification record) nil))
      (che-run-intervention--stage-intervention-async
       session record
       (lambda ()
         (che-run-intervention--emit
          'run-intervention-transitioned
          (che-run-intervention-current session run-id)
          operation operation-id t nil nil)
         (when committed-continuation
           (funcall committed-continuation
                    (che-run-intervention-current session run-id))))
       execution-context))))

(defun che-run-intervention--boundary-target-state (state boundary)
  "Return STATE after reaching BOUNDARY."
  (pcase state
    ('pause-pending 'paused)
    ('hold-pending (if (eq boundary 'before-model-request)
                       'held 'hold-pending))
    (_ state)))

(defun che-run-intervention--boundary-next-action (state supplied)
  "Return the next action for STATE, otherwise SUPPLIED."
  (pcase state
    ('paused 'resume-or-stop)
    ('held 'incorporate-resume-or-stop)
    (_ supplied)))

(cl-defun che-run-intervention-reach-boundary
    (session run-id expected-revision phase boundary boundary-id
             &key response-ref effect-plan-ref tool-batch-id next-action
             execution-context agent-continuation)
  "Persist RUN-ID reaching a safe PHASE and BOUNDARY.
AGENT-CONTINUATION receives the committed record after ACK and observers.
It reports all committed states; only the Agent caller can authorize effects.

BOUNDARY-ID makes repeated delivery idempotent. New admission returns a handle;
exact duplicate delivery returns nil without a write or continuation."
  (unless (and (memq phase che-run-intervention-phases)
               (memq boundary che-run-intervention-boundaries)
               (che-run-intervention--optional-id-p boundary-id)
               boundary-id
               (or (null next-action)
                   (memq next-action che-run-intervention-next-actions)))
    (signal 'che-run-intervention-invalid '("invalid safe boundary")))
  (let ((record (che-run-intervention--require-prepared session run-id)))
    (when (equal boundary-id (che-run-intervention-boundary-id record))
      (unless (and (eq phase (che-run-intervention-reached-phase record))
                   (eq boundary
                       (che-run-intervention-reached-boundary record)))
        (che-run-intervention--emit
         'run-intervention-conflicted record nil nil nil nil
         "boundary-id-reused" boundary-id)
        (signal 'che-run-intervention-operation-conflict
                (list boundary-id)))
      (che-run-intervention--emit
       'run-intervention-boundary-reached record nil nil t t nil boundary-id)
      (cl-return-from che-run-intervention-reach-boundary nil))
    (che-run-intervention--assert-revision record expected-revision)
    (when (memq (che-run-intervention-state record)
                '(paused held stopped closed))
      (che-run-intervention--emit
       'run-intervention-conflicted record nil nil nil nil
       "run-not-advancing" boundary-id)
      (signal 'che-run-intervention-transition-invalid
              (list (che-run-intervention-state record) boundary)))
    (setq record (che-run-intervention--clone record))
    (let* ((now (che-run-intervention--now))
           (target
            (che-run-intervention--boundary-target-state
             (che-run-intervention-state record) boundary)))
      (setf (che-run-intervention-revision record)
            (1+ (che-run-intervention-revision record))
            (che-run-intervention-state record) target
            (che-run-intervention-reached-phase record) phase
            (che-run-intervention-reached-boundary record) boundary
            (che-run-intervention-boundary-id record) boundary-id
            (che-run-intervention-response-ref record) response-ref
            (che-run-intervention-effect-plan-ref record) effect-plan-ref
            (che-run-intervention-tool-batch-id record)
            (or tool-batch-id
                (che-run-intervention-tool-batch-id record))
            (che-run-intervention-next-action record)
            (che-run-intervention--boundary-next-action target next-action)
            (che-run-intervention-continuation-action record)
            (and (memq target '(paused held)) next-action)
            (che-run-intervention-execution-context record)
            (or execution-context
                (che-run-intervention-execution-context record))
            (che-run-intervention-updated-at record) now))
    ;; Publish before observer notification.  The Agent caller settles any
    ;; observer controls before deciding whether an effect remains eligible.
    (che-run-intervention--stage-intervention-async
     session record
     (lambda ()
       (let ((committed-record (che-run-intervention-current session run-id)))
         (che-run-intervention--emit
          'run-intervention-boundary-reached
          committed-record nil nil t nil nil boundary-id)
         (when (functionp agent-continuation)
           (funcall agent-continuation
                    (che-run-intervention-current session run-id)))))
     execution-context)))

(cl-defun che-run-intervention-complete-stop
    (session run-id expected-revision completion-id
             &optional restart-classification &key committed-continuation)
  "Commit a stopping RUN-ID as stopped using COMPLETION-ID.
Return an owned handle; notify COMMITTED-CONTINUATION only after publication."
  (unless (and (or (null committed-continuation) (functionp committed-continuation))
               (che-run-intervention--optional-id-p completion-id)
               completion-id
               (or (null restart-classification)
                   (memq restart-classification
                         che-run-intervention-restart-classifications)))
    (signal 'che-run-intervention-invalid '("invalid stop completion")))
  (let ((record (che-run-intervention--require-prepared session run-id)))
    (when (equal completion-id (che-run-intervention-boundary-id record))
      (unless (and (eq 'stopped (che-run-intervention-state record))
                   (eq restart-classification
                       (che-run-intervention-restart-classification record)))
        (signal 'che-run-intervention-operation-conflict
                (list completion-id)))
      (cl-return-from che-run-intervention-complete-stop nil))
    (che-run-intervention--assert-revision record expected-revision)
    (unless (eq 'stopping (che-run-intervention-state record))
      (che-run-intervention--emit
       'run-intervention-conflicted record 'stop
       (che-run-intervention-operation-id record) nil nil
       "run-not-stopping" completion-id)
      (signal 'che-run-intervention-transition-invalid
              (list (che-run-intervention-state record) 'stopped)))
    (setq record (che-run-intervention--clone record))
    (let ((now (che-run-intervention--now)))
      (setf (che-run-intervention-revision record)
            (1+ (che-run-intervention-revision record))
            (che-run-intervention-state record) 'stopped
            (che-run-intervention-reached-phase record) 'finished
            (che-run-intervention-reached-boundary record) 'stopped
            (che-run-intervention-boundary-id record) completion-id
            (che-run-intervention-next-action record) 'none
            (che-run-intervention-restart-classification record)
            restart-classification
            (che-run-intervention-terminal-outcome record) 'stopped
            (che-run-intervention-terminal-at record) now
            (che-run-intervention-updated-at record) now))
    (che-run-intervention--stage-intervention-async
     session record
     (lambda ()
       (let ((committed (che-run-intervention-current session run-id)))
         (che-run-intervention--emit
          'run-intervention-stopped committed 'stop
          (che-run-intervention-operation-id committed) t nil nil completion-id)
         (when committed-continuation
           (funcall committed-continuation
                    (che-run-intervention-current session run-id)))))
     (list :run-id run-id :task-id (che-run-intervention-task-id record)
           :profile (che-run-intervention-execution-context-get
                     (che-run-intervention-execution-context record) 'profileId)))))

(cl-defun che-run-intervention-close
    (session run-id expected-revision completion-id outcome
             &key committed-continuation)
  "Commit terminal OUTCOME for RUN-ID using COMPLETION-ID.
Return an owned handle; notify COMMITTED-CONTINUATION only after publication."
  (unless (and (or (null committed-continuation) (functionp committed-continuation))
               (che-run-intervention--optional-id-p completion-id)
               completion-id
               (memq outcome che-run-intervention-terminal-outcomes))
    (signal 'che-run-intervention-invalid '("invalid run close")))
  (let ((record (che-run-intervention--require-prepared session run-id)))
    (when (equal completion-id (che-run-intervention-boundary-id record))
      (unless (and (eq 'closed (che-run-intervention-state record))
                   (eq outcome
                       (che-run-intervention-terminal-outcome record)))
        (signal 'che-run-intervention-operation-conflict
                (list completion-id)))
      (cl-return-from che-run-intervention-close nil))
    (che-run-intervention--assert-revision record expected-revision)
    (when (memq (che-run-intervention-state record)
                che-run-intervention-terminal-states)
      (signal 'che-run-intervention-transition-invalid
              (list (che-run-intervention-state record) 'closed)))
    (setq record (che-run-intervention--clone record))
    (let ((now (che-run-intervention--now)))
      (setf (che-run-intervention-revision record)
            (1+ (che-run-intervention-revision record))
            (che-run-intervention-state record) 'closed
            (che-run-intervention-reached-phase record) 'finished
            (che-run-intervention-reached-boundary record) 'closed
            (che-run-intervention-boundary-id record) completion-id
            (che-run-intervention-next-action record) 'none
            (che-run-intervention-terminal-outcome record) outcome
            (che-run-intervention-terminal-at record) now
            (che-run-intervention-updated-at record) now))
    (che-run-intervention--stage-intervention-async
     session record
     (lambda ()
       (che-run-intervention--emit
        'run-intervention-closed
        (che-run-intervention-current session run-id) nil nil t nil nil completion-id)
       (when committed-continuation
         (funcall committed-continuation
                  (che-run-intervention-current session run-id))))
     (list :run-id run-id :task-id (che-run-intervention-task-id record)
           :profile (che-run-intervention-execution-context-get
                     (che-run-intervention-execution-context record) 'profileId)))))

(defun che-run-intervention--json-object-entry-p (entry)
  "Return non-nil when ENTRY has a JSON object key."
  (and (consp entry)
       (or (symbolp (car entry)) (stringp (car entry)))))

(defun che-run-intervention--json-object-entry (entry)
  "Copy object ENTRY using its canonical string key and normalized value."
  (cons (if (symbolp (car entry)) (symbol-name (car entry)) (car entry))
        (che-run-intervention--json-value (cdr entry))))

(defun che-run-intervention--json-value (value)
  "Return a stable JSON-safe copy of VALUE with string object keys."
  (cond
   ((hash-table-p value)
    (let (entries)
      (maphash
       (lambda (key item)
         (push (cons (format "%s" key)
                     (che-run-intervention--json-value item))
               entries))
       value)
      (if entries
          (sort entries (lambda (left right)
                          (string-lessp (car left) (car right))))
        (make-hash-table :test 'equal))))
   ((vectorp value)
    (vconcat (mapcar #'che-run-intervention--json-value
                     (append value nil))))
   ((and (listp value)
         (seq-every-p #'che-run-intervention--json-object-entry-p
                      value))
    (mapcar #'che-run-intervention--json-object-entry
            value))
   ((listp value)
    (vconcat (mapcar #'che-run-intervention--json-value value)))
   ((stringp value) (substring-no-properties value))
   ((or (null value) (numberp value)
        (eq value t) (eq value :json-false))
    value)
   ((symbolp value) (symbol-name value))
   (t (signal 'che-run-intervention-invalid
              '("response contains a non-JSON value")))))

(defun che-run-intervention--normalized-digest (normalized &optional omitted-key)
  "Digest already NORMALIZED JSON-safe data without OMITTED-KEY.
Callers must normalize their input before calling this internal helper."
  (let ((payload
         (if omitted-key
             (cl-remove-if
              (lambda (entry) (equal omitted-key (car entry))) normalized)
           normalized)))
    (secure-hash
     'sha256
     (encode-coding-string (prin1-to-string payload) 'utf-8))))

(defun che-run-intervention--digest (value &optional omitted-key)
  "Return a stable digest of JSON-safe VALUE without OMITTED-KEY."
  (che-run-intervention--normalized-digest
   (che-run-intervention--json-value value) omitted-key))

(defun che-run-intervention-seal-execution-context (context)
  "Normalize and seal durable execution CONTEXT with a content digest."
  (let* ((normalized (che-run-intervention--json-value context))
         (without-digest (assoc-delete-all "digest" normalized))
         (digest (che-run-intervention--normalized-digest without-digest)))
    (append without-digest (list (cons "digest" digest)))))

(defun che-run-intervention-execution-context-get (context key)
  "Return KEY from durable execution CONTEXT."
  (che-run-intervention--get context key))

(defun che-run-intervention--execution-options-valid-p (options)
  "Return non-nil when OPTIONS is the bounded restart-safe flat sequence."
  (and (or (listp options) (vectorp options))
       (let ((items (append options nil)))
         (and (zerop (% (length items) 2))
              (cl-loop for (key _value) on items by #'cddr
                       always (member key
                                      '("temperature" "top-p" "presence-penalty"
                                        "frequency-penalty" "reasoning" "reasoning-effort"
                                        "thinking" "context-window" "max-tokens"
                                        "timeout" "connection-profile-id")))))))

(defun che-run-intervention--execution-tool-call-valid-p (call)
  "Return non-nil when CALL has the canonical durable tool-call shape."
  (let ((id (che-run-intervention--get call 'id))
        (name (che-run-intervention--get call 'name))
        (keys (and (listp call) (mapcar #'car call))))
    (and (listp call)
         (= (length keys) (length (delete-dups (copy-sequence keys))))
         (seq-every-p (lambda (key)
                        (member key '("id" "name" "arguments")))
                      keys)
         (che-run-intervention--optional-id-p id)
         (che-run-intervention--optional-id-p name)
         name)))

(defun che-run-intervention--execution-message-valid-p (message)
  "Return non-nil when MESSAGE can reconstruct one transcript message."
  (let ((id (che-run-intervention--get message 'id))
        (role (che-run-intervention--get message 'role))
        (content (che-run-intervention--get message 'content)))
    (and (listp message)
         (che-run-intervention--optional-id-p id) id
         (member role '(":system" ":user" ":assistant" ":tool"))
         (stringp content)
         (null (che-run-intervention--get message 'rawRequest))
         (null (che-run-intervention--get message 'rawResponse)))))

(defun che-run-intervention--normalized-message-sequence-entry-valid-p (entry)
  "Validate one already normalized durable message ENTRY without copying it."
  (condition-case nil
      (let* ((keys (mapcar #'car entry))
             (ref (che-run-intervention--get entry 'ref))
             (message (che-run-intervention--get entry 'message)))
        (and (listp entry)
             (= (length keys) 1)
             (or (and (member "ref" keys)
                      (stringp ref)
                      (not (string-empty-p ref)))
                 (and (member "message" keys)
                      (che-run-intervention--execution-message-valid-p
                       message)))))
    (error nil)))

(defun che-run-intervention--pending-model-switch-valid-p (switch)
  "Return non-nil when SWITCH contains only executable non-secret facts."
  (or
   (null switch)
   (and (listp switch)
        (che-run-intervention--optional-id-p
         (che-run-intervention--get switch 'provider))
        (che-run-intervention--get switch 'provider)
        (che-run-intervention--optional-id-p
         (che-run-intervention--get switch 'model))
        (che-run-intervention--get switch 'model)
        (che-run-intervention--optional-id-p
         (che-run-intervention--get switch 'operationId))
        (che-run-intervention--optional-id-p
         (che-run-intervention--get switch 'source))
        (che-run-intervention--execution-options-valid-p
         (che-run-intervention--get switch 'requestOptions)))))

(defun che-run-intervention--capability-refresh-valid-p (refresh)
  "Return non-nil when REFRESH is one bounded explicit transition."
  (or
   (null refresh)
   (let* ((keys (and (listp refresh) (mapcar #'car refresh)))
          (reason (che-run-intervention--get refresh 'reason))
          (fields (che-run-intervention--get refresh 'allowedFields))
          (field-list (and (or (vectorp fields) (listp fields))
                           (append fields nil))))
     (and (listp refresh)
          (= (length keys) (length (delete-dups (copy-sequence keys))))
          (seq-every-p (lambda (key)
                         (member key '("reason" "allowedFields")))
                       keys)
          (che-run-intervention--optional-id-p reason)
          reason
          field-list
          (= (length field-list)
             (length (delete-dups (copy-sequence field-list))))
          (seq-every-p
           (lambda (field)
             (member field che-run-intervention-capability-refresh-fields))
           field-list)))))

(defun che-run-intervention-execution-context-valid-p
    (context session-id run-id task-id)
  "Return non-nil when CONTEXT is sealed and belongs to the given identities."
  (condition-case nil
      (let* ((normalized (che-run-intervention--json-value context))
             (keys (mapcar #'car normalized))
             (digest (che-run-intervention--get normalized 'digest))
             (provider (che-run-intervention--get normalized 'provider))
             (model (che-run-intervention--get normalized 'model))
             (profile-id (che-run-intervention--get normalized 'profileId))
             (transport (che-run-intervention--get normalized 'transport))
             (send-mode (che-run-intervention--get normalized 'sendMode))
             (run-stage (che-run-intervention--get normalized 'runStage))
             (step (che-run-intervention--get normalized 'step))
             (step-budget (che-run-intervention--get normalized 'stepBudget))
             (max-steps (che-run-intervention--get normalized 'maxSteps))
             (turn (che-run-intervention--get normalized 'turn))
             (phase (che-run-intervention--get normalized 'phase))
             (project-root (che-run-intervention--get normalized 'projectRoot))
             (target (che-run-intervention--get normalized
                                                   'contextTargetPath))
             (message-sequence
              (che-run-intervention--get normalized 'messageSequence))
             (incorporation-queue
              (che-run-intervention--get normalized 'incorporationQueue))
             (successor-incorporation-queue
              (che-run-intervention--get normalized
                                           'successorIncorporationQueue))
             (content (che-run-intervention--get normalized 'content))
             (tool-calls (che-run-intervention--get normalized 'toolCalls))
             (tool-results (che-run-intervention--get normalized 'toolResults))
             (pending-response-ref
              (che-run-intervention--get normalized 'pendingResponseRef))
             (pending-switch
              (che-run-intervention--get normalized 'pendingModelSwitch))
             (capability-refresh
              (che-run-intervention--get normalized 'capabilityRefresh)))
        (and (listp normalized)
             (= (length keys) (length (delete-dups (copy-sequence keys))))
             (seq-every-p
              (lambda (key)
                (member key che-run-intervention-execution-context-keys))
              keys)
             (equal session-id
                    (che-run-intervention--get normalized 'sessionId))
             (equal run-id (che-run-intervention--get normalized 'runId))
             (equal task-id (che-run-intervention--get normalized 'taskId))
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
             (memq (che-run-intervention--get normalized 'turnOpen)
                   '(t nil :json-false))
             (or (null project-root)
                 (and (stringp project-root)
                      (file-name-absolute-p project-root)))
             (or (null target)
                 (and (stringp target) (file-name-absolute-p target)))
             (memq (che-run-intervention--get normalized 'nativeTools)
                   '(t nil :json-false))
             (or (vectorp message-sequence) (listp message-sequence))
             (seq-every-p
              #'che-run-intervention--normalized-message-sequence-entry-valid-p
              (append message-sequence nil))
             (or (vectorp incorporation-queue) (listp incorporation-queue))
             (seq-every-p #'che-run-intervention--execution-message-valid-p
                          (append incorporation-queue nil))
             (or (vectorp successor-incorporation-queue)
                 (listp successor-incorporation-queue))
             (seq-every-p #'che-run-intervention--execution-message-valid-p
                          (append successor-incorporation-queue nil))
             (stringp content)
             (or (vectorp tool-calls) (listp tool-calls))
             (seq-every-p #'che-run-intervention--execution-tool-call-valid-p
                          (append tool-calls nil))
             (or (vectorp tool-results) (listp tool-results))
             (seq-every-p
              (lambda (value)
                (or (null value)
                    (and (listp value) (= (length value) 4)
                         (equal session-id (che-run-intervention--get value 'sessionId))
                         (equal run-id (che-run-intervention--get value 'runId))
                         (che-session-store--sha256-p (che-run-intervention--get value 'sha256))
                         (integerp (che-run-intervention--get value 'bytes))
                         (>= (che-run-intervention--get value 'bytes) 0))))
              (append tool-results nil))
             (che-run-intervention--optional-id-p pending-response-ref)
             (che-run-intervention--execution-options-valid-p
              (che-run-intervention--get normalized 'requestOptions))
             (che-run-intervention--execution-options-valid-p
              (che-run-intervention--get normalized
                                           'followupRequestOptions))
             (che-run-intervention--pending-model-switch-valid-p
              pending-switch)
             (che-run-intervention--capability-refresh-valid-p
              capability-refresh)
             (seq-every-p
              (lambda (value)
                (or (null value) (and (integerp value) (>= value 0))))
              (mapcar
               (lambda (key) (che-run-intervention--get normalized key))
               '(goalProjectionRevision workPlanProjectionRevision
                 workPlanFinalizationAttempts streamResumeAttempts)))
             (stringp digest)
             (equal digest
                    (che-run-intervention--normalized-digest normalized "digest"))))
    (error nil)))

(cl-defun che-run-intervention-set-execution-context
    (session run-id expected-revision execution-context
             &key committed-continuation)
  "Commit RUN-ID's sealed EXECUTION-CONTEXT using EXPECTED-REVISION.
Return an owned handle, or nil for identical proven committed context.
COMMITTED-CONTINUATION receives published state once for this call."
  (unless (or (null committed-continuation) (functionp committed-continuation))
    (signal 'che-run-intervention-invalid '("invalid context continuation")))
  (let ((record (che-run-intervention--require-prepared session run-id)))
    (che-run-intervention--assert-revision record expected-revision)
    (unless (che-run-intervention-execution-context-valid-p
             execution-context (che-session-id session) run-id
             (che-run-intervention-task-id record))
      (signal 'che-run-intervention-invalid
              '("invalid Agent execution context")))
    (let* ((store (che-session-store-get
                   (car (che-session--authority-key session)) (che-session-id session)))
           (committed-view (gethash (che-session--authority-key session)
                                    che-session--committed-views))
           (committed
            (seq-find
             (lambda (item) (equal run-id (che-run-intervention--get item 'runId)))
             (alist-get che-run-intervention-metadata-key
                        (alist-get 'metadata (plist-get committed-view :state)))))
           (digest (che-run-intervention--get execution-context 'digest)))
      (when (and store (not (che-session-store-frozen-p store))
                 (zerop (che-session-store-pending store))
                 (not (che-session-store-publication store))
                 (equal (che-session-committed-revision session)
                        (che-session-store-revision store))
                 (= expected-revision (or (che-run-intervention--get committed 'revision) -1))
                 (equal (che-run-intervention-task-id record)
                        (che-run-intervention--get committed 'taskId))
                 (equal digest
                        (che-run-intervention--get
                         (che-run-intervention--get committed 'executionContext) 'digest))
                 (equal digest
                        (che-run-intervention--get
                         (che-run-intervention-execution-context record) 'digest)))
        (che-session-store--assert-owner store)
        (when committed-continuation
          (funcall committed-continuation (che-run-intervention--clone record)))
        (cl-return-from che-run-intervention-set-execution-context nil)))
    ;; `--require' already returns a detached, fully validated record.
    ;; Its old context is about to be replaced; copying and validating that
    ;; payload again only allocates work that cannot reach persistence.
    (setf (che-run-intervention-revision record)
          (1+ (che-run-intervention-revision record))
          (che-run-intervention-execution-context record)
          (che-run-intervention--deep-copy execution-context)
          (che-run-intervention-updated-at record)
          (che-run-intervention--now))
    (che-run-intervention--stage-intervention-async
     session record
     (lambda ()
       (when committed-continuation
         (funcall committed-continuation
                  (che-run-intervention-current session run-id))))
     (list :run-id run-id :task-id (che-run-intervention-task-id record)
           :profile (che-run-intervention-execution-context-get
                     execution-context 'profileId)))))

(defun che-run-intervention-attach-runtime
    (session run-id expected-revision run)
  "Claim RUN-ID for executable RUN after a complete restart validation."
  (let ((record (che-run-intervention--require session run-id)))
    (che-run-intervention--assert-revision record expected-revision)
    (when (memq (che-run-intervention-state record)
                che-run-intervention-terminal-states)
      (signal 'che-run-intervention-transition-invalid
              (list (che-run-intervention-state record) 'attach)))
    (unless (che-run-intervention-execution-context record)
      (signal 'che-run-intervention-invalid
              '("run has no executable restart context")))
    (che-run-intervention-register-runtime session run-id run)
    record))

(defun che-run-intervention--call-arguments-digest (call)
  "Return a stable arguments digest for tool CALL."
  (che-run-intervention--digest (or (plist-get call :arguments) nil)))

(defun che-run-intervention--tool-batch-digest (batch)
  "Return BATCH's stable digest without its digest field."
  (che-run-intervention--digest batch "digest"))

(defun che-run-intervention--tool-batch-state (calls)
  "Return aggregate state for validated tool CALLS."
  (cond
   ((seq-some
     (lambda (call)
       (equal "unknown-after-restart"
              (che-run-intervention--get call 'status)))
     calls)
    'needs-attention)
   ((seq-every-p
     (lambda (call)
       (member (che-run-intervention--get call 'status)
               '("succeeded" "failed" "cancelled")))
     calls)
    'completed)
   (t 'active)))

(defun che-run-intervention--tool-content-parts-normalize
    (value session-id run-id call-id)
  "Return VALUE as validated tool artifact parts for one durable call."
  (let ((parts (che-content-parts-normalize nil value)))
    (dolist (part parts)
      (let* ((metadata (che-content-part-metadata part))
             (provenance (and metadata (alist-get 'provenance metadata))))
        (unless (and (memq (che-content-part-type part) '(image file))
                     (equal "tool" (alist-get 'producer provenance))
                     (equal session-id (alist-get 'sessionId provenance))
                     (equal run-id (alist-get 'runId provenance))
                     (equal call-id (alist-get 'toolCallId provenance)))
          (signal 'che-run-intervention-invalid
                  '("tool artifact provenance does not match its call")))))
    parts))

(defun che-run-intervention--tool-content-parts-json
    (parts session-id run-id call-id)
  "Return validated PARTS as JSON data bound to SESSION-ID, RUN-ID and CALL-ID."
  (vconcat
   (mapcar #'che-content-part-to-json
           (che-run-intervention--tool-content-parts-normalize
            parts session-id run-id call-id))))

(defun che-run-intervention--validate-tool-call
    (call expected-index seen session-id run-id)
  "Validate batch CALL at EXPECTED-INDEX, recording its id in SEEN."
  (che-run-intervention--assert-exact-keys
   call che-run-intervention-tool-call-keys "durable tool call")
  (let* ((index (che-run-intervention--get call 'index))
         (call-id (che-run-intervention--get call 'callId))
         (name (che-run-intervention--get call 'name))
         (arguments-digest
          (che-run-intervention--get call 'argumentsDigest))
         (idempotency
          (che-run-intervention--symbol
           (che-run-intervention--get call 'idempotency)))
         (status
          (che-run-intervention--symbol
           (che-run-intervention--get call 'status)))
         (execution-id (che-run-intervention--get call 'executionId))
         (result (che-run-intervention--get call 'result))
         (disposition
          (che-run-intervention--symbol
           (che-run-intervention--get call 'restartDisposition)))
         (started-at (che-run-intervention--get call 'startedAt))
         (completed-at (che-run-intervention--get call 'completedAt)))
    (unless (and (integerp index) (= index expected-index)
                 (che-run-intervention--optional-id-p call-id) call-id
                 (che-run-intervention--optional-id-p name) name
                 (stringp arguments-digest) (= 64 (length arguments-digest))
                 (memq idempotency
                       che-run-intervention-tool-call-idempotency)
                 (memq status che-run-intervention-tool-call-statuses)
                 (che-run-intervention--optional-id-p execution-id)
                 (or (null result)
                     (and (stringp result)
                          (<= (length result)
                              che-run-intervention-tool-result-max-chars)))
                 (or (null disposition)
                     (memq disposition
                           che-run-intervention-tool-call-restart-dispositions))
                 (or (null started-at) (numberp started-at))
                 (or (null completed-at) (numberp completed-at)))
      (signal 'che-run-intervention-invalid
              '("invalid durable tool call")))
    (che-run-intervention--tool-content-parts-normalize
     (che-run-intervention--get call 'contentParts)
     session-id run-id call-id)
    (when (gethash call-id seen)
      (signal 'che-run-intervention-invalid
              '("duplicate durable tool call id")))
    (puthash call-id t seen)
    (unless (eq (eq status 'unknown-after-restart) (not (null disposition)))
      (signal 'che-run-intervention-invalid
              '("restart disposition does not match tool call status")))
    (when (and (memq status '(succeeded failed cancelled))
               (null completed-at))
      (signal 'che-run-intervention-invalid
              '("terminal tool call lacks completion time")))
    call))

(defun che-run-intervention--validate-tool-batch
    (batch session-id run-id batch-id)
  "Validate BATCH against SESSION-ID, RUN-ID and BATCH-ID."
  (let* ((normalized (che-run-intervention--json-value batch))
         (stored-id (che-run-intervention--get normalized 'batchId))
         (stored-run (che-run-intervention--get normalized 'runId))
         (stored-session (che-run-intervention--get normalized 'sessionId))
         (response-ref (che-run-intervention--get normalized 'responseRef))
         (step (che-run-intervention--get normalized 'step))
         (state
          (che-run-intervention--symbol
           (che-run-intervention--get normalized 'state)))
         (calls
          (che-run-intervention--list
           (che-run-intervention--get normalized 'calls)))
         (created-at (che-run-intervention--get normalized 'createdAt))
         (updated-at (che-run-intervention--get normalized 'updatedAt))
         (digest (che-run-intervention--get normalized 'digest))
         (seen (make-hash-table :test #'equal)))
    (che-run-intervention--assert-exact-keys
     normalized che-run-intervention-tool-batch-keys "durable tool batch")
    (unless (and (equal stored-id batch-id)
                 (equal stored-run run-id)
                 (equal stored-session session-id)
                 (che-run-intervention--optional-id-p response-ref)
                 response-ref
                 (integerp step) (> step 0)
                 (memq state '(active completed needs-attention))
                 (numberp created-at) (numberp updated-at)
                 (stringp digest) (= 64 (length digest)))
      (signal 'che-run-intervention-invalid '("invalid durable tool batch")))
    (cl-loop for call in calls
             for index from 0
             do (che-run-intervention--validate-tool-call
                 call index seen session-id run-id))
    (unless (and (eq state (che-run-intervention--tool-batch-state calls))
                 (equal digest
                        (che-run-intervention--tool-batch-digest normalized)))
      (signal 'che-run-intervention-invalid
              '("durable tool batch integrity failure")))
    normalized))

(defun che-run-intervention--bounded-tool-result (result)
  "Return RESULT as a bounded durable model-visible string."
  (let ((text (substring-no-properties
               (format "%s" (or result "")))))
    (if (> (length text) che-run-intervention-tool-result-max-chars)
        (substring text 0 che-run-intervention-tool-result-max-chars)
      text)))

(defun che-run-intervention--tool-batch-with-digest (batch)
  "Return detached BATCH with refreshed state, time and digest."
  (let* ((copy (che-run-intervention--deep-copy batch))
         (calls (che-run-intervention--list
                 (che-run-intervention--get copy 'calls)))
         (state (symbol-name
                 (che-run-intervention--tool-batch-state calls))))
    (setcdr (assq 'state copy) state)
    (setcdr (assq 'updatedAt copy) (che-run-intervention--now))
    (setq copy (assq-delete-all 'digest copy))
    (append copy
            `((digest . ,(che-run-intervention--tool-batch-digest copy))))))

(defun che-run-intervention--emit-tool-transition
    (type record batch call &optional reason)
  "Emit bounded TYPE facts for RECORD, BATCH and CALL."
  (che-event-emit
   type :session-id (che-run-intervention-session-id record)
   :turn-id (che-run-intervention-turn-id record)
   :task-id (che-run-intervention-task-id record)
   :source 'run-intervention :subject record
   :payload
   (delq nil
         `((runId . ,(che-run-intervention-run-id record))
           (runRevision . ,(che-run-intervention-revision record))
           (batchId . ,(che-run-intervention--get batch 'batchId))
           (callId . ,(and call
                           (che-run-intervention--get call 'callId)))
           (status . ,(and call
                           (che-run-intervention--get call 'status)))
           (idempotency . ,(and call
                                (che-run-intervention--get
                                 call 'idempotency)))
           (executionId . ,(and call
                                (che-run-intervention--get
                                 call 'executionId)))
           ,(when reason (cons 'reason reason))))))

(defun che-run-intervention-current-tool-batch (session run-id)
  "Return RUN-ID's detached durable tool batch from SESSION."
  (when-let* ((record (che-run-intervention-current session run-id)))
    (che-run-intervention--deep-copy
     (che-run-intervention-tool-batch record))))

(defun che-run-intervention--response-call-matches-p (stored call index)
  "Return non-nil when STORED describes response CALL at INDEX."
  (and (= index (che-run-intervention--get stored 'index))
       (equal (plist-get call :id)
              (che-run-intervention--get stored 'callId))
       (equal (plist-get call :name)
              (che-run-intervention--get stored 'name))
       (equal (che-run-intervention--call-arguments-digest call)
              (che-run-intervention--get stored 'argumentsDigest))))

(defun che-run-intervention--require-response-calls
    (session response-ref stored-calls)
  "Return RESPONSE-REF calls after matching them to STORED-CALLS."
  (let* ((response (che-run-intervention-response-result session response-ref))
         (calls (and response (plist-get response :tool-calls))))
    (unless (and response (= (length calls) (length stored-calls))
                 (cl-loop for stored in stored-calls
                          for call in calls
                          for index from 0
                          always
                          (che-run-intervention--response-call-matches-p
                           stored call index)))
      (signal 'che-run-intervention-invalid
              '("tool batch no longer matches persisted response")))
    calls))

(cl-defun che-run-intervention-plan-tool-batch
	  (session run-id batch-id response-ref step call-facts
		   &key committed-continuation)
  "Commit CALL-FACTS as RUN-ID's BATCH-ID and return its owned handle.
Notify COMMITTED-CONTINUATION with the published batch after ACK."
  (unless (or (null committed-continuation) (functionp committed-continuation))
    (signal 'che-run-intervention-invalid '("invalid batch continuation")))
  (let* ((record (che-run-intervention--require-prepared session run-id))
         (existing (che-run-intervention-tool-batch record)))
    (when existing
      (if (equal batch-id (che-run-intervention-tool-batch-id record))
          (progn
            (che-run-intervention--require-response-calls
             session response-ref
             (che-run-intervention--list
              (che-run-intervention--get existing 'calls)))
            (cl-return-from che-run-intervention-plan-tool-batch
              nil))
        (when (eq 'active
                  (che-run-intervention--symbol
                   (che-run-intervention--get existing 'state)))
          (signal 'che-run-intervention-transition-invalid
                  '("cannot replace an active tool batch")))))
    (unless (and (che-run-intervention--optional-id-p batch-id) batch-id
                 (che-run-intervention--optional-id-p response-ref)
                 response-ref
                 (integerp step) (> step 0)
                 (listp call-facts) call-facts)
      (signal 'che-run-intervention-invalid '("invalid tool batch plan")))
    (let ((calls
           (cl-loop
            for facts in call-facts
            for index from 0
            for call = (plist-get facts :call)
            for idempotency = (plist-get facts :idempotency)
            collect
            (progn
              (unless (and (che-run-intervention--optional-id-p
                            (plist-get call :id))
                           (plist-get call :id)
                           (che-run-intervention--optional-id-p
                            (plist-get call :name))
                           (plist-get call :name)
                           (memq idempotency
                                 che-run-intervention-tool-call-idempotency))
                (signal 'che-run-intervention-invalid
                        '("invalid tool call plan")))
              `((index . ,index)
                (callId . ,(plist-get call :id))
                (name . ,(plist-get call :name))
                (argumentsDigest .
                                 ,(che-run-intervention--call-arguments-digest
                                   call))
                (idempotency . ,(symbol-name idempotency))
                (status . "planned")
                (executionId . nil)
                (result . nil)
                (contentParts . [])
                (restartDisposition . nil)
                (startedAt . nil)
                (completedAt . nil)))))
          (now (che-run-intervention--now)))
      (che-run-intervention--require-response-calls
       session response-ref calls)
      (let* ((batch
              (che-run-intervention--tool-batch-with-digest
               `((batchId . ,batch-id)
                 (runId . ,run-id)
                 (sessionId . ,(che-session-id session))
                 (responseRef . ,response-ref)
                 (step . ,step)
                 (state . "active")
                 (calls . ,(vconcat calls))
                 (createdAt . ,now)
                 (updatedAt . ,now))))
             (updated (che-run-intervention--clone record)))
        (setf (che-run-intervention-revision updated)
              (1+ (che-run-intervention-revision updated))
              (che-run-intervention-response-ref updated) response-ref
              (che-run-intervention-tool-batch-id updated) batch-id
              (che-run-intervention-tool-batch updated) batch
              (che-run-intervention-next-action updated) 'continue-tool-batch
              (che-run-intervention-updated-at updated)
              (che-run-intervention--now))
        (che-run-intervention--stage-intervention-async
         session updated
         (lambda ()
           (let* ((committed (che-run-intervention-current session run-id))
                  (published (che-run-intervention-tool-batch committed)))
             (che-run-intervention--emit-tool-transition
              'run-tool-batch-planned committed published nil)
             (when committed-continuation
               (funcall committed-continuation (che-run-intervention--deep-copy published)))))
         (list :run-id run-id :task-id (che-run-intervention-task-id record)
               :profile (che-run-intervention-execution-context-get
                         (che-run-intervention-execution-context record) 'profileId)))))))

(cl-defun che-run-intervention--mutate-tool-call
	  (session run-id batch-id call-id mutator event-type &optional reason committed-continuation)
  "Apply MUTATOR to CALL-ID in BATCH-ID and persist EVENT-TYPE."
  (unless (or (null committed-continuation) (functionp committed-continuation))
    (signal 'che-run-intervention-invalid '("invalid tool continuation")))
  (let* ((record (che-run-intervention--require-prepared session run-id))
         (batch (che-run-intervention--deep-copy
                 (che-run-intervention-tool-batch record))))
    (unless (and batch
                 (equal batch-id (che-run-intervention-tool-batch-id record)))
      (signal 'che-run-intervention-not-found (list batch-id)))
    (let* ((calls (che-run-intervention--list
                   (che-run-intervention--get batch 'calls)))
           (call (seq-find
                  (lambda (entry)
                    (equal call-id
                           (che-run-intervention--get entry 'callId)))
                  calls)))
      (unless call
        (signal 'che-run-intervention-not-found (list call-id)))
      (let ((before (che-run-intervention--deep-copy call)))
        (funcall mutator call)
        (when (equal before call)
          (cl-return-from che-run-intervention--mutate-tool-call nil)))
      (setq batch (che-run-intervention--tool-batch-with-digest batch))
      (let ((updated (che-run-intervention--clone record)))
        (setf (che-run-intervention-revision updated)
              (1+ (che-run-intervention-revision updated))
              (che-run-intervention-tool-batch updated) batch
              (che-run-intervention-updated-at updated)
              (che-run-intervention--now))
        (che-run-intervention--stage-intervention-async
         session updated
         (lambda ()
           (let* ((committed (che-run-intervention-current session run-id))
                  (published (che-run-intervention-tool-batch committed))
                  (published-call
                   (seq-find (lambda (entry)
                               (equal call-id (che-run-intervention--get entry 'callId)))
                             (che-run-intervention--list
                              (che-run-intervention--get published 'calls)))))
             (che-run-intervention--emit-tool-transition
              event-type committed published published-call reason)
             (when committed-continuation
               (funcall committed-continuation
                        (che-run-intervention--deep-copy published-call)))))
         (list :run-id run-id :task-id (che-run-intervention-task-id record)
               :profile (che-run-intervention-execution-context-get
                         (che-run-intervention-execution-context record) 'profileId)))))))

(cl-defun che-run-intervention-start-tool-call
	  (session run-id batch-id call-id idempotency &optional execution-id
		   &key committed-continuation)
  "Persist CALL-ID as running before dispatching it to an executor."
  (che-run-intervention--mutate-tool-call
   session run-id batch-id call-id
   (lambda (call)
     (let ((status
            (che-run-intervention--symbol
             (che-run-intervention--get call 'status))))
       (unless (memq idempotency
                     che-run-intervention-tool-call-idempotency)
         (signal 'che-run-intervention-invalid '("invalid idempotency")))
       (unless (memq status '(planned running))
         (signal 'che-run-intervention-transition-invalid
                 (list status 'running)))
       (setcdr (assq 'idempotency call) (symbol-name idempotency))
       (setcdr (assq 'status call) "running")
       (setcdr (assq 'executionId call) execution-id)
       (unless (che-run-intervention--get call 'startedAt)
         (setcdr (assq 'startedAt call) (che-run-intervention--now)))))
   'run-tool-call-transitioned nil committed-continuation))

(cl-defun che-run-intervention-attach-tool-execution
	  (session run-id batch-id call-id execution-id &key committed-continuation)
  "Attach durable EXECUTION-ID to CALL-ID without changing its status."
  (unless (and (che-run-intervention--optional-id-p execution-id)
               execution-id)
    (signal 'che-run-intervention-invalid '("invalid execution identity")))
  (che-run-intervention--mutate-tool-call
   session run-id batch-id call-id
   (lambda (call)
     (let ((existing (che-run-intervention--get call 'executionId)))
       (when (and existing (not (equal existing execution-id)))
         (signal 'che-run-intervention-operation-conflict
                 (list existing execution-id)))
       (setcdr (assq 'executionId call) execution-id)))
   'run-tool-call-transitioned nil committed-continuation))

(cl-defun che-run-intervention-finish-tool-call
	  (session run-id batch-id call-id status result
		   &key execution-id content-parts committed-continuation)
  "Persist CALL-ID's terminal STATUS and bounded model-visible RESULT."
  (unless (memq status '(succeeded failed cancelled))
    (signal 'che-run-intervention-invalid '("invalid terminal tool status")))
  (when (and content-parts (not (eq status 'succeeded)))
    (signal 'che-run-intervention-invalid
            '("only successful tool calls can retain artifacts")))
  (let ((stored-parts
         (che-run-intervention--tool-content-parts-json
          content-parts (che-session-id session) run-id call-id)))
    (che-run-intervention--mutate-tool-call
     session run-id batch-id call-id
     (lambda (call)
       (let ((current
              (che-run-intervention--symbol
               (che-run-intervention--get call 'status))))
         (unless (or (memq current '(planned running))
                     (eq current status))
           (signal 'che-run-intervention-transition-invalid
                   (list current status)))
         (setcdr (assq 'status call) (symbol-name status))
         (when execution-id
           (setcdr (assq 'executionId call) execution-id))
         (setcdr (assq 'result call)
                 (che-run-intervention--bounded-tool-result result))
         (setcdr (assq 'contentParts call) stored-parts)
         (setcdr (assq 'restartDisposition call) nil)
         (unless (che-run-intervention--get call 'completedAt)
           (setcdr (assq 'completedAt call)
                   (che-run-intervention--now)))))
     'run-tool-call-transitioned nil committed-continuation)))

(cl-defun che-run-intervention-cancel-open-tool-calls
	  (session run-id reason &optional unresolved-call-ids
		   &key committed-continuation)
	  "Mark RUN-ID's planned and running tool calls cancelled for REASON.

Unknown-after-restart calls stay unknown because cancellation cannot prove
whether their effects happened.  Calls named by UNRESOLVED-CALL-IDS also stay
open so the durable record does not claim a cancellation that failed. Return
an owned handle, or nil when no calls changed. Notify COMMITTED-CONTINUATION
with the committed record and changed call IDs only after ACK."
	  (unless (or (null committed-continuation) (functionp committed-continuation))
	    (signal 'che-run-intervention-invalid '("invalid cancellation continuation")))
	  (let* ((record (che-run-intervention--require-prepared session run-id))
		 (batch (che-run-intervention--deep-copy
			 (che-run-intervention-tool-batch record)))
		 (calls (che-run-intervention--list
			 (and batch (che-run-intervention--get batch 'calls))))
		 (now (che-run-intervention--now))
		 changed)
	    (dolist (call calls)
	      (when (and (memq (che-run-intervention--symbol
				(che-run-intervention--get call 'status))
			       '(planned running))
			 (not (member (che-run-intervention--get call 'callId)
				      unresolved-call-ids)))
		(setcdr (assq 'status call) "cancelled")
		(setcdr (assq 'result call)
			(che-run-intervention--bounded-tool-result reason))
		(setcdr (assq 'contentParts call) [])
		(setcdr (assq 'restartDisposition call) nil)
		(setcdr (assq 'completedAt call) now)
		(push (che-run-intervention--get call 'callId) changed)))
	    (when changed
	      (setq batch (che-run-intervention--tool-batch-with-digest batch))
	      (let ((updated (che-run-intervention--clone record)))
		(setf (che-run-intervention-revision updated)
		      (1+ (che-run-intervention-revision updated))
		      (che-run-intervention-tool-batch updated) batch
		      (che-run-intervention-updated-at updated) now)
		(setq changed (nreverse changed))
		(che-run-intervention--stage-intervention-async
		 session updated
		 (lambda ()
		   (let* ((committed (che-run-intervention-current session run-id))
			  (committed-batch (che-run-intervention-tool-batch committed)))
		     (dolist (call-id changed)
		       (che-run-intervention--emit-tool-transition
			'run-tool-call-transitioned committed committed-batch
			(seq-find
			 (lambda (call)
			   (equal call-id (che-run-intervention--get call 'callId)))
			 (che-run-intervention--list
			  (che-run-intervention--get committed-batch 'calls)))
			reason))
		     (when committed-continuation
		       (funcall committed-continuation committed changed))))
		 (list :run-id run-id :task-id (che-run-intervention-task-id record)
		       :profile (che-run-intervention-execution-context-get
				 (che-run-intervention-execution-context record) 'profileId)))))))

(cl-defun che-run-intervention-reconcile-tool-call
    (session run-id batch-id call-id action
             &key postcondition renewed-authorization result)
  "Explicitly reconcile unknown CALL-ID using ACTION and observed evidence."
  (che-run-intervention--mutate-tool-call
   session run-id batch-id call-id
   (lambda (call)
     (let ((status
            (che-run-intervention--symbol
             (che-run-intervention--get call 'status)))
           (idempotency
            (che-run-intervention--symbol
             (che-run-intervention--get call 'idempotency))))
       (unless (eq status 'unknown-after-restart)
         (signal 'che-run-intervention-transition-invalid
                 (list status action)))
       (pcase action
         ('retry
          (unless (eq postcondition 'absent)
            (signal 'che-run-intervention-transition-invalid
                    '("retry requires an observed absent postcondition")))
          (when (and (eq idempotency 'non-idempotent)
                     (not renewed-authorization))
            (signal 'che-run-intervention-transition-invalid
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
                  (che-run-intervention--bounded-tool-result result))
          (setcdr (assq 'contentParts call) [])
          (setcdr (assq 'restartDisposition call) nil)
          (setcdr (assq 'completedAt call)
                  (che-run-intervention--now)))
         (_
          (signal 'che-run-intervention-invalid
                  '("invalid tool reconciliation action"))))))
   'run-tool-call-reconciled))

(defun che-run-intervention-reconstruct-continuation (session run-id)
  "Rebuild RUN-ID's response and ordered tool continuation from SESSION."
  (let* ((record (che-run-intervention--require session run-id))
         (action (or (che-run-intervention-continuation-action record)
                     (che-run-intervention-next-action record)))
         (response-ref (che-run-intervention-response-ref record))
         (response (and response-ref
                        (che-run-intervention-response-result
                         session response-ref)))
         (batch (che-run-intervention-tool-batch record))
         (next-model-p (memq action '(dispatch-model prepare-next-request))))
    (unless (or response (memq action '(dispatch-model prepare-next-request)))
      (signal 'che-run-intervention-invalid
              '("run continuation lacks a durable response")))
    (when (and next-model-p batch
               (not (equal "completed"
                           (che-run-intervention--get batch 'state))))
      (signal 'che-run-intervention-invalid
              '("next model request has an unresolved tool batch")))
    ;; Completed batches are audit history after their messages are committed.
    ;; Their response may already be cleared; only tool continuation needs it.
    (if (or (null batch) next-model-p)
        (list :ready t :action action
              :response response)
      (let* ((stored-calls
              (che-run-intervention--list
               (che-run-intervention--get batch 'calls)))
             (calls (che-run-intervention--require-response-calls
                     session response-ref stored-calls))
             pending unknown results content-parts failures)
        (cl-loop
         for stored in stored-calls
         for call in calls
         for status = (che-run-intervention--symbol
                       (che-run-intervention--get stored 'status))
         do
         (push (che-run-intervention--get stored 'result) results)
         (push
          (che-run-intervention--tool-content-parts-normalize
           (che-run-intervention--get stored 'contentParts)
           (che-session-id session) run-id
           (che-run-intervention--get stored 'callId))
          content-parts)
         (push (and (memq status '(failed cancelled)) t) failures)
         (pcase status
           ('planned (push call pending))
           ('unknown-after-restart
            (push (list
                   :call-id (che-run-intervention--get stored 'callId)
                   :name (che-run-intervention--get stored 'name)
                   :idempotency
                   (che-run-intervention--symbol
                    (che-run-intervention--get stored 'idempotency))
                   :disposition
                   (che-run-intervention--symbol
                    (che-run-intervention--get
                     stored 'restartDisposition))
                   :execution-id
                   (che-run-intervention--get stored 'executionId))
                  unknown))))
        (list :ready (null unknown)
              :action action
              :response response
              :batch-id (che-run-intervention--get batch 'batchId)
              :pending-calls (nreverse pending)
              :unknown-calls (nreverse unknown)
              :tool-results (nreverse results)
              :tool-content-parts (nreverse content-parts)
              :tool-failures (nreverse failures))))))

(defun che-run-intervention--response-digest (record)
  "Return the stable digest of response RECORD without its digest field."
  (che-run-intervention--digest record "digest"))

(defun che-run-intervention--response-records (session)
  "Return validated pending response records from SESSION."
  (let ((raw (che-session-metadata-get
              session che-run-intervention-response-metadata-key)))
    (unless (or (null raw) (vectorp raw) (listp raw))
      (signal 'che-run-intervention-invalid
              '("invalid pending response container")))
    (mapcar
     (lambda (stored)
       (let* ((record (che-run-intervention--json-value stored))
              (reference (che-run-intervention--get record 'responseRef))
              (run-id (che-run-intervention--get record 'runId))
              (session-id (che-run-intervention--get record 'sessionId))
              (step (che-run-intervention--get record 'step))
              (provider (che-run-intervention--get record 'provider))
              (model (che-run-intervention--get record 'model))
              (content (che-run-intervention--get record 'content))
              (content-parts
               (che-run-intervention--response-content-parts-normalize
                (che-run-intervention--get record 'contentParts)
                content session-id run-id))
              (reasoning (che-run-intervention--get record 'reasoning))
              (finish-reason
               (che-run-intervention--get record 'finishReason))
              (digest (che-run-intervention--get record 'digest)))
         (che-run-intervention--assert-exact-keys
          record che-run-intervention-response-keys "pending response record")
         (unless (and (che-run-intervention--optional-id-p reference) reference
                      (che-run-intervention--optional-id-p run-id) run-id
                      (equal session-id (che-session-id session))
                      (integerp step) (> step 0)
                      (stringp provider) (not (string-empty-p provider))
                      (stringp model) (not (string-empty-p model))
                      (stringp content)
                      (listp content-parts)
                      (or (null reasoning) (stringp reasoning))
                      (or (null finish-reason) (stringp finish-reason))
                      (stringp digest)
                      (equal digest
                             (che-run-intervention--response-digest record)))
           (signal 'che-run-intervention-invalid
                   '("invalid pending response record")))
         record))
     (che-run-intervention--list raw))))

(defun che-run-intervention--save-responses (session records)
  "Persist pending response RECORDS in SESSION."
  (che-session-metadata-set
   session che-run-intervention-response-metadata-key (vconcat records))
  (setf (che-session-updated-at session) (current-time))
  (when (and (boundp 'che-session-auto-save) che-session-auto-save)
    (che-session-save-state session))
  records)

(defun che-run-intervention--response-tool-calls (calls)
  "Return validated normalized response records for tool CALLS."
  (vconcat
   (mapcar
    (lambda (call)
      (unless (and (che-run-intervention--optional-id-p
                    (plist-get call :id))
                   (plist-get call :id)
                   (che-run-intervention--optional-id-p
                    (plist-get call :name))
                   (plist-get call :name))
        (signal 'che-run-intervention-invalid
                '("response contains an invalid tool call")))
      `((id . ,(plist-get call :id))
        (name . ,(plist-get call :name))
        (arguments .
                   ,(che-run-intervention--json-value
                     (plist-get call :arguments)))))
    (or calls nil))))

(defun che-run-intervention--response-content-parts-normalize
    (value content session-id run-id)
  "Return durable assistant VALUE bound to CONTENT, SESSION-ID and RUN-ID."
  (let ((parts (che-content-parts-normalize nil value)))
    (dolist (part parts)
      (pcase (che-content-part-type part)
        ('text nil)
        ((or 'image 'file)
         (let* ((metadata (che-content-part-metadata part))
                (provenance (and metadata
                                 (alist-get 'provenance metadata))))
           (unless (and (equal "assistant"
                               (alist-get 'producer provenance))
                        (equal session-id
                               (alist-get 'sessionId provenance))
                        (equal run-id (alist-get 'runId provenance))
                        (null (alist-get 'toolCallId provenance)))
             (signal 'che-run-intervention-invalid
                     '("assistant artifact provenance does not match response")))))
        (_
         (signal 'che-run-intervention-invalid
                 '("response contains an unsupported content part")))))
    (when (and parts
               (not (equal (che-content-parts-text parts) content)))
      (signal 'che-run-intervention-invalid
              '("response content parts disagree with response text")))
    parts))

(defun che-run-intervention--response-content-parts-json
    (parts content session-id run-id)
  "Return assistant PARTS as JSON bound to CONTENT, SESSION-ID and RUN-ID."
  (vconcat
   (mapcar #'che-content-part-to-json
           (che-run-intervention--response-content-parts-normalize
            parts content session-id run-id))))

(defun che-run-intervention--response-record
    (session run-id step response-ref request-id provider model result)
  "Return the detached pending response record carrying RESULT's full content.

The record is computed from these arguments alone: it reads no live Session
state beyond that Session's identity, so the same value is the exact content the
owned result payload job commits and the exact Run checkpoint the Session write
order then commits."
  (let* ((calls
          (che-run-intervention--response-tool-calls
           (plist-get result :tool-calls)))
         (content (or (plist-get result :content) ""))
         (content-parts
          (che-run-intervention--response-content-parts-json
           (plist-get result :content-parts) content
           (che-session-id session) run-id))
         (record
          `((responseRef . ,response-ref)
            (runId . ,run-id)
            (sessionId . ,(che-session-id session))
            (step . ,step)
            (requestId . ,request-id)
            (provider . ,(symbol-name provider))
            (model . ,model)
            (finishReason . ,(plist-get result :finish-reason))
            (content . ,content)
            (contentParts . ,content-parts)
            (reasoning . ,(plist-get result :reasoning))
            (toolCalls . ,calls)
            (createdAt . ,(che-run-intervention--now)))))
    (append record
            `((digest . ,(che-run-intervention--response-digest record))))))

(defun che-run-intervention--response-payload-bytes (record)
  "Return the exact detached UTF-8 bytes of RECORD's full committed content."
  (require 'json)
  (encode-coding-string
   (json-encode (che-run-intervention--json-value record)) 'utf-8-unix))

(defun che-run-intervention--response-records-without (session response-ref)
  "Return SESSION's pending response records with RESPONSE-REF removed."
  (cl-remove response-ref (che-run-intervention--response-records session)
             :key (lambda (item) (che-run-intervention--get item 'responseRef))
             :test #'equal))

(defun che-run-intervention--stage-response (session record response-ref)
  "Stage RECORD as pending response state of SESSION, replacing RESPONSE-REF."
  (che-session-metadata-set
   session che-run-intervention-response-metadata-key
   (vconcat (cons record
                  (che-run-intervention--response-records-without
                   session response-ref))))
  (setf (che-session-updated-at session) (current-time))
  record)

(defun che-run-intervention-persist-response
    (session run-id step response-ref request-id provider model result)
  "Persist normalized RESULT for RUN-ID at STEP and return RESPONSE-REF."
  (unless (and (che-run-intervention--optional-id-p run-id) run-id
               (integerp step) (> step 0)
               (che-run-intervention--optional-id-p response-ref) response-ref
               (che-run-intervention--optional-id-p request-id)
               (symbolp provider)
               (stringp model) (not (string-empty-p model)))
    (signal 'che-run-intervention-invalid '("invalid pending response")))
  (let ((record
         (che-run-intervention--response-record
          session run-id step response-ref request-id provider model result)))
    (che-run-intervention--save-responses
     session (cons record (che-run-intervention--response-records-without
                           session response-ref)))
    response-ref))

(defun che-run-intervention-persist-response-async
    (session run-id step response-ref request-id provider model result
             continuation &optional context storage-observer)
  "Commit RESULT for RUN-ID through SESSION's ordered storage, then continue.

The full normalized record is produced exactly once by the owned result payload
job. Its sealed Run checkpoint reserves the next journal queue position before
returning, so admitted input cannot consume its baseline during the payload wait.
The writer commits the producer before dispatching the checkpoint, and CONTINUATION
runs at most once, after the checkpoint commit is published.  A refused, failed,
cancelled or indeterminate candidate never continues, so no parse, model request
or tool effect can be reached before the exact commit acknowledgement.

The checkpoint is sealed before admission.  The live Session is read only for
publication CAS, never to choose the bytes written after a delay.  A changed
live state refuses publication and leaves continuation closed. Queued predecessors
are the admitted source, so earlier usage metadata survives their publication.
STORAGE-OBSERVER receives both the payload and checkpoint handles, including
failures; it never authorizes effects. Return the immutable payload descriptor,
or signal when the owned payload producer was refused."
  (require 'che-session-store)
  (require 'che-session)
  (require 'che-session-model-preparation)
  (require 'che-session-publication-check)
  (unless (and (che-run-intervention--optional-id-p run-id) run-id
               (integerp step) (> step 0)
               (che-run-intervention--optional-id-p response-ref) response-ref
               (che-run-intervention--optional-id-p request-id)
               (symbolp provider)
               (stringp model) (not (string-empty-p model))
               (functionp continuation))
    (signal 'che-run-intervention-invalid '("invalid pending response")))
  (let* ((store (che-session-storage session))
         (predecessor (che-session--owned-predecessor store))
         (source (if predecessor
                     (plist-get (che-session-store-candidate-sealed predecessor) :session)
                   session))
         (baseline (che-session--logical-view source))
         (candidate (che-session--detached-session source))
         (context (che-session-store--copy-detached
                   (or context (che-session--owned-storage-context session predecessor))))
         (record
          (che-run-intervention--response-record
           candidate run-id step response-ref request-id provider model result))
         (bytes (che-run-intervention--response-payload-bytes record)))
    (when (and (plist-get context :run-id)
               (not (equal run-id (plist-get context :run-id))))
      (signal 'che-run-intervention-invalid '("response Run context disagrees")))
    (setq context (plist-put context :run-id (copy-sequence run-id)))
    (che-run-intervention--stage-response candidate record response-ref)
    (let* ((kind (if (che-session-store-established-p store)
                     'append-jsonl 'replace-jsonl))
           (seal (che-session--seal-candidate
                  candidate kind
                  (list (che-session--storage-state-entry candidate context))
                  context t))
           (reference
            (che-session-store-admit-result store run-id bytes nil storage-observer)))
      (unless reference
        (signal 'che-run-intervention-invalid
                '("Session result payload producer was refused")))
      ;; Reserve the sealed baseline while the preceding producer is pending.
      ;; The ordered writer cannot dispatch this checkpoint ahead of its ACK.
      (let ((handle
             (che-session--commit-seal
              store seal
              (lambda (_value &rest _settled)
                (funcall continuation reference))
              (lambda (committed _handle)
                (setf (che-session-metadata session)
                      (che-session-store--copy-detached (che-session-metadata committed))
                      (che-session-updated-at session)
                      (che-session-store--copy-detached (che-session-updated-at committed))))
              nil
              (lambda (owned _intent complete)
                (che-session-model-preparation-run
                 owned baseline
                 (lambda (completed payload expected)
                   (funcall complete completed payload
                            (and completed
                                 (che-session-publication-check-create session expected)))))))))
        (when storage-observer (funcall storage-observer handle)))
      reference)))

(cl-defun che-run-intervention-set-response-tool-calls
    (session response-ref calls &key committed-continuation)
  "Commit parsed CALLS before effects; return handle, or nil for an exact duplicate."
  (let* ((store (che-session-storage session))
         (predecessor (che-session--owned-predecessor store))
         (source (if predecessor
                     (plist-get (che-session-store-candidate-sealed predecessor) :session)
                   session))
         (records (che-run-intervention--response-records source))
         (record
          (seq-find
           (lambda (item)
             (equal response-ref
                    (che-run-intervention--get item 'responseRef)))
           records))
         (normalized
          (che-run-intervention--json-value
           (che-run-intervention--response-tool-calls calls))))
    (unless record
      (signal 'che-run-intervention-not-found (list response-ref)))
    (let ((stored
           (che-run-intervention--get record 'toolCalls)))
      (unless (equal stored normalized)
        (when (> (length stored) 0)
          (signal 'che-run-intervention-operation-conflict
                  '("persisted and parsed tool calls differ")))
        (setcdr (assoc "toolCalls" record) normalized)
        (setq record (assoc-delete-all "digest" record))
        (setq record
              (append
               record
               `(("digest" .
                   ,(che-run-intervention--response-digest record)))))
        (setq records
              (mapcar
               (lambda (item)
                 (if (equal response-ref
                            (che-run-intervention--get item 'responseRef))
                     record
                   item))
               records))
        (che-session-set-metadata-async
         session che-run-intervention-response-metadata-key (vconcat records)
         (and committed-continuation
              (lambda (&rest _settled) (funcall committed-continuation response-ref))))))))

(defun che-run-intervention-response-result (session response-ref)
  "Return reconstructed transport result for RESPONSE-REF in SESSION."
  (when-let* ((record
               (seq-find
                (lambda (item)
                  (equal response-ref
                         (che-run-intervention--get item 'responseRef)))
                (che-run-intervention--response-records session))))
    (list
     :content (che-run-intervention--get record 'content)
     :content-parts
     (che-run-intervention--response-content-parts-normalize
      (che-run-intervention--get record 'contentParts)
      (che-run-intervention--get record 'content)
      (che-session-id session)
      (che-run-intervention--get record 'runId))
     :reasoning (che-run-intervention--get record 'reasoning)
     :finish-reason (che-run-intervention--get record 'finishReason)
     :tool-calls
     (mapcar
      (lambda (call)
        (list :id (che-run-intervention--get call 'id)
              :name (che-run-intervention--get call 'name)
              :arguments (che-run-intervention--get call 'arguments)))
      (che-run-intervention--list
       (che-run-intervention--get record 'toolCalls))))))

(defun che-run-intervention-clear-response (session response-ref)
  "Stage removal of RESPONSE-REF and return its owned handle, or nil."
  (let* ((store (che-session-storage session))
         (predecessor (che-session--owned-predecessor store))
         (source (if predecessor
                     (plist-get (che-session-store-candidate-sealed predecessor)
                                :session)
                   session))
         (records (che-run-intervention--response-records source))
         (remaining
          (cl-remove response-ref records
                     :key (lambda (item)
                            (che-run-intervention--get item 'responseRef))
                     :test #'equal)))
    (when (< (length remaining) (length records))
      (che-session-set-metadata-async
       session che-run-intervention-response-metadata-key (vconcat remaining)))))

(defun che-run-intervention--recover-tool-batch (batch)
  "Return recovered BATCH and count of calls made unknown after restart."
  (when batch
    (let* ((copy (che-run-intervention--deep-copy batch))
           (calls
            (che-run-intervention--list
             (che-run-intervention--get copy 'calls)))
           (changed 0))
      (dolist (call calls)
        (when (equal "running"
                     (che-run-intervention--get call 'status))
          (let ((idempotency
                 (che-run-intervention--symbol
                  (che-run-intervention--get call 'idempotency))))
            (setcdr (assq 'status call) "unknown-after-restart")
            (setcdr (assq 'restartDisposition call)
                    (if (memq idempotency '(read-only idempotent))
                        "observe-before-retry"
                      "needs-attention"))
            (cl-incf changed))))
      (cons (and (> changed 0)
                 (che-run-intervention--tool-batch-with-digest copy))
            changed))))

(defun che-run-intervention--restart-state (state)
  "Return restart normalization facts for STATE."
  (pcase state
    ('running '(paused pause interrupted-running resume-or-stop))
    ('pause-pending
     '(paused pause pause-request-recovered resume-or-stop))
    ('hold-pending
     '(held hold hold-request-recovered incorporate-resume-or-stop))
    ('stopping
     '(stopped stop stop-reconciliation-required reconcile-effects))))

(defun che-run-intervention-recover-after-restart (session &optional continuation)
  "Commit interrupted records atomically, returning an owned handle or nil.
CONTINUATION receives changed records only after their recovered events and ACK."
  (unless (or (null continuation) (functionp continuation))
    (signal 'che-run-intervention-invalid '("invalid recovery continuation")))
  (let* ((store (che-session-store-get (car (che-session--authority-key session)) (che-session-id session)))
         (predecessor (and store (che-session--owned-predecessor store)))
         (source (if predecessor
                     (plist-get (che-session-store-candidate-sealed predecessor) :session)
                   session))
         (records (che-run-intervention-list source))
         changed)
    (dolist (record records)
      (unless (equal che-run-intervention-runtime-instance-id
                     (che-run-intervention-runtime-instance-id record))
        (let* ((batch-recovery
                (che-run-intervention--recover-tool-batch
                 (che-run-intervention-tool-batch record)))
               (recovered-batch (car-safe batch-recovery))
               (unknown-count (or (cdr-safe batch-recovery) 0))
               (facts
                (if (> unknown-count 0)
                    '(paused pause effect-reconciliation-required
                             reconcile-effects)
                  (che-run-intervention--restart-state
                   (che-run-intervention-state record)))))
          (when facts
            (let ((now (che-run-intervention--now)))
              (setf (che-run-intervention-revision record)
                    (1+ (che-run-intervention-revision record))
                    (che-run-intervention-runtime-instance-id record)
                    che-run-intervention-runtime-instance-id
                    (che-run-intervention-state record) (nth 0 facts)
                    (che-run-intervention-requested-operation record)
                    (nth 1 facts)
                    (che-run-intervention-operation-id record)
                    (or (che-run-intervention-operation-id record)
                        (format "restart-%s-%d"
                                (che-run-intervention-run-id record)
                                (che-run-intervention-revision record)))
                    (che-run-intervention-requested-at record)
                    (or (che-run-intervention-requested-at record) now)
                    (che-run-intervention-reached-phase record) 'restart
                    (che-run-intervention-reached-boundary record)
                    'restart-recovery
                    (che-run-intervention-boundary-id record)
                    (format "restart-boundary-%s-%d"
                            (che-run-intervention-run-id record)
                            (che-run-intervention-revision record))
                    (che-run-intervention-restart-classification record)
                    (nth 2 facts)
                    (che-run-intervention-continuation-action record)
                    (or (che-run-intervention-continuation-action record)
                        (and (not (eq (che-run-intervention-next-action record)
                                      'none))
                             (che-run-intervention-next-action record)))
                    (che-run-intervention-next-action record) (nth 3 facts)
                    (che-run-intervention-tool-batch record)
                    (or recovered-batch
                        (che-run-intervention-tool-batch record))
                    (che-run-intervention-terminal-outcome record)
                    (and (eq (nth 0 facts) 'stopped) 'stopped)
                    (che-run-intervention-terminal-at record)
                    (and (eq (nth 0 facts) 'stopped) now)
                    (che-run-intervention-updated-at record) now)
              (push record changed))))))
    (when (or changed (che-session-metadata-get source che-run-intervention-recovery-error-key))
      (setq changed (mapcar #'che-run-intervention--clone (nreverse changed)))
      (let ((candidate (che-session--detached-session source)))
        (che-run-intervention--stage-records candidate records)
        (che-session-update-metadata-async
         session
         (list (cons che-run-intervention-metadata-key
                     (che-session-metadata-get candidate che-run-intervention-metadata-key)))
         (list che-run-intervention-recovery-error-key)
         (lambda (&rest _args)
           (dolist (record changed)
             (che-run-intervention--emit
              'run-intervention-recovered record
              (che-run-intervention-requested-operation record)
              (che-run-intervention-operation-id record) t nil nil)
             (when (eq 'effect-reconciliation-required
                       (che-run-intervention-restart-classification record))
               (che-run-intervention--emit-tool-transition
                'run-tool-batch-recovered record
                (che-run-intervention-tool-batch record) nil
                "unresolved running calls require reconciliation")))
           (when continuation
             (funcall continuation (mapcar #'che-run-intervention--clone changed)))))))))

(defun che-run-intervention-recover-session-state (session)
  "Recover current run-control records in SESSION.

Run-control snapshots are rebuildable execution state, not conversation
history.  A malformed current record remains stored and unusable, but cannot
prevent the conversation itself from loading."
  (condition-case error-data
      (che-run-intervention-recover-after-restart session)
    (che-run-intervention-invalid
     (che-session-metadata-set
      session che-run-intervention-recovery-error-key
      `((kind . "invalid-current-state")
        (message . ,(error-message-string error-data))))
     nil)))

(remove-hook 'che-session-after-load-functions
             #'che-run-intervention-recover-after-restart)
(add-hook 'che-session-after-load-functions
          #'che-run-intervention-recover-session-state)

(provide 'che-run-intervention)
;;; che-run-intervention.el ends here
