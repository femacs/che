;;; chat-agent-loop.el --- Agent execution loop -*- lexical-binding: t -*-

;; Copyright (C) 2026 chat.el contributors
;; License: 1PL (One Public License) - https://license.pub/1pl/

;;; Commentary:

;; Stateless-style loop driver for one agent run:
;;
;;   inner: incorporation -> LLM turn -> tools (or refuse if truncated)
;;   outer: follow-up queue after the agent would otherwise stop
;;
;; Provider-native tool_calls and the explicit MDP text protocol both
;; normalize into one typed call contract.  Tool results are stored as
;; :tool messages with tool-call-id, not as system prose.

;;; Code:

(require 'cl-lib)
(require 'subr-x)
(require 'chat-agent-types)
(require 'chat-agent-progress)
(require 'chat-agent-failure)
(require 'chat-agent-compaction)
(require 'chat-run-capability)
(require 'chat-run-intervention)
(require 'chat-session-runtime)
(require 'chat-log)
(require 'chat-session)
(require 'chat-transcript)
(require 'chat-context-budget)
(require 'chat-work-context)
(require 'chat-settings)
(require 'chat-work-target)
(require 'chat-work-plan)
(require 'chat-goal)
(require 'chat-requirement)
(require 'chat-plan-mode)
(require 'chat-event)
(require 'chat-checkpoint)
(require 'chat-content)
(require 'chat-files)
(require 'chat-tool-caller)
(require 'chat-llm)
(require 'chat-connection-profile)
(require 'chat-model-runtime)

(declare-function chat-agent-profile-id "chat-agent-profile" (profile))
(declare-function chat-session--normalize-tool-call "chat-session" (call))
(declare-function chat-session--serialize-tool-call "chat-session" (call))

(defvar chat-plugin-before-tool-call-functions nil)
(defvar chat-plugin-after-tool-call-functions nil)
(defvar chat-plugin-pre-step-functions nil)
(defvar chat-plugin-post-turn-functions nil)

(defun chat-agent--failure-state (run)
  "Return RUN's failure breaker state, creating it for minimal test runs."
  (or (chat-agent-run-state-failure-state run)
      (setf (chat-agent-run-state-failure-state run)
            (chat-agent-failure-state-create))))

(defun chat-agent--set-phase (run phase &optional checkpoint-at-ms basis)
  "Set RUN's PHASE and optional bounded safe-checkpoint evidence."
  (setf (chat-agent-run-state-phase run) phase
        (chat-agent-run-state-safe-checkpoint-at-ms run) checkpoint-at-ms
        (chat-agent-run-state-safe-checkpoint-basis run) basis)
  run)

(defun chat-agent--durable-intervention-p (run)
  "Return non-nil when RUN has a durable intervention owner."
  (let ((session (chat-agent-run-state-session run)))
    (and session
         (chat-session-id session)
         (chat-session-created-at session)
         (chat-session-updated-at session)
         (chat-run-intervention-current
          session (chat-agent-run-state-run-id run)))))

(defconst chat-agent--durable-request-option-keys
  '(:temperature :top-p :presence-penalty :frequency-penalty
    :reasoning :reasoning-effort :thinking :context-window :max-tokens :timeout
    :connection-profile-id)
  "Transport options safe and meaningful to retain across restart.")

(defun chat-agent--durable-request-options (options)
  "Return the non-secret restart-safe subset of transport OPTIONS."
  (let (result)
    (dolist (key chat-agent--durable-request-option-keys (nreverse result))
      (when (plist-member options key)
        (push (substring (symbol-name key) 1) result)
        (push (plist-get options key) result)))))

(defun chat-agent--restore-request-options (stored)
  "Return a plist from restart-safe STORED request options."
  (setq stored (append stored nil))
  (unless (zerop (% (length stored) 2))
    (error "Invalid durable request options"))
  (let (result)
    (while stored
      (let ((key (pop stored))
            (value (pop stored)))
        (unless (member key '("temperature" "top-p" "presence-penalty"
                              "frequency-penalty" "reasoning"
                              "reasoning-effort" "thinking" "context-window"
                              "max-tokens"
                              "timeout" "connection-profile-id"))
          (error "Unsupported durable request option: %s" key))
        (setq result (plist-put result (intern (concat ":" key)) value))))
    result))

(defun chat-agent--durable-message (message)
  "Return MESSAGE without transient raw transport payloads."
  (let ((copy (copy-chat-message message)))
    (setf (chat-message-raw-request copy) nil
          (chat-message-raw-response copy) nil)
    (chat-message--serialize copy)))

(defun chat-agent--restore-message (stored)
  "Rebuild one Agent message from durable STORED data."
  (chat-message--deserialize
   (mapcar (lambda (entry)
             (cons (if (stringp (car entry))
                       (intern (car entry))
                     (car entry))
                   (cdr entry)))
           stored)))

(defun chat-agent--session-message-index (session)
  "Return SESSION messages indexed by stable message ID."
  (let ((index (make-hash-table :test #'equal)))
    (when session
      (dolist (message (chat-session-messages session))
        (when-let* ((id (chat-message-id message)))
          (puthash id message index))))
    index))

(defun chat-agent--durable-message-sequence (run)
  "Return RUN messages as session references plus exact runtime-only values."
  (let ((session-index
         (chat-agent--session-message-index
          (chat-agent-run-state-session run))))
    (vconcat
     (mapcar
      (lambda (message)
        (let* ((id (chat-message-id message))
               (session-message (and id (gethash id session-index))))
          (if (and session-message (equal message session-message))
              `((ref . ,id))
            `((message . ,(chat-agent--durable-message message))))))
      (chat-agent-run-state-messages run)))))

(defun chat-agent--restore-message-sequence (run stored)
  "Restore RUN's ordered messages from durable sequence STORED."
  (let ((session-index
         (chat-agent--session-message-index
          (chat-agent-run-state-session run))))
    (mapcar
     (lambda (entry)
       (let ((ref (chat-run-intervention-execution-context-get entry 'ref))
             (message
              (chat-run-intervention-execution-context-get entry 'message)))
         (if ref
             (or (gethash ref session-index)
                 (error "Durable Agent message reference is missing: %s" ref))
           (chat-agent--restore-message message))))
     (append stored nil))))

(defun chat-agent--durable-model-switch (switch)
  "Return restart-safe facts for pending model SWITCH."
  (when switch
    `((provider . ,(symbol-name (plist-get switch :provider)))
      (model . ,(plist-get switch :model))
      (operationId . ,(plist-get switch :operation-id))
      (source . ,(and (plist-get switch :source)
                      (symbol-name (plist-get switch :source))))
      (requestOptions . ,(chat-agent--durable-request-options
                           (plist-get switch :request-options))))))

(defun chat-agent--merge-capability-refresh (current reason allowed-fields)
  "Merge CURRENT with one REASON transition across ALLOWED-FIELDS."
  (when allowed-fields
    (list :reason reason
          :allowed-fields
          (delete-dups
           (append (copy-sequence (plist-get current :allowed-fields))
                   (copy-sequence allowed-fields))))))

(defun chat-agent--durable-capability-refresh (refresh)
  "Return restart-safe facts for pending capability REFRESH."
  (when refresh
    `((reason . ,(symbol-name (plist-get refresh :reason)))
      (allowedFields .
                     ,(vconcat
                       (mapcar #'symbol-name
                               (plist-get refresh :allowed-fields)))))))

(defun chat-agent--restore-capability-refresh (stored)
  "Rebuild a pending capability refresh from durable STORED data."
  (when stored
    (let ((reason
           (chat-run-intervention-execution-context-get stored 'reason))
          (fields
           (chat-run-intervention-execution-context-get stored
                                                        'allowedFields)))
      (unless (and (stringp reason) fields)
        (error "Invalid durable capability refresh"))
      (list :reason (intern reason)
            :allowed-fields
            (mapcar #'intern (append fields nil))))))

(defconst chat-agent--run-stage-control-name "run_stage_set"
  "Provider tool name reserved for declaring the active Run Stage.")

(defconst chat-agent--run-stage-control-tool
  '((type . "function")
    (function
     (name . "run_stage_set")
     (description . "Declare that this Run has genuinely entered final synthesis. Call this alone, before the final synthesis response, only when new user input must wait for a Successor Run.")
     (parameters
      (type . "object")
      (properties
       (stage
        (type . "string")
        (enum . ["summary"])
        (description . "The monotonic Run Stage to enter.")))
      (required . ["stage"])
      (additionalProperties . :json-false))))
  "Kernel-owned provider tool definition for the Run Stage control.")

(defconst chat-agent--run-stage-system-note
  (concat
   "Run Stage starts as `working`. Keep it there while new user Input can still"
   " affect the next Model Call. When, and only when, the Run has genuinely"
   " entered final synthesis, call `run_stage_set` with `stage` equal to"
   " `summary`. Make that declaration as the only content and only tool call"
   " in the Model Response. The declaration does not finish the Run; continue"
   " with the synthesis afterwards. Do not declare `summary` merely because"
   " work is long, difficult, or close to its Step limit: an early declaration"
   " delays user Input to a Successor Run.")
  "Stable system guidance for the model-owned Run Stage declaration.")

(defun chat-agent--provider-tools ()
  "Return ordinary provider tools plus the kernel Run Stage control."
  (vconcat (or (chat-tool-caller-provider-tools) [])
           (vector chat-agent--run-stage-control-tool)))

(defun chat-agent-incorporation-point (run)
  "Return RUN's exact structured Incorporation Point."
  (pcase (chat-agent-run-state-run-stage run)
    ('working '(:kind next-step))
    ('summary '(:kind successor-run))
    (stage (error "Invalid Run Stage: %S" stage))))

(defun chat-agent--incorporation-point-valid-p (point)
  "Return non-nil when POINT is an implemented exact point value."
  (member point '((:kind next-step) (:kind successor-run))))

(defun chat-agent--execution-context (run)
  "Return RUN's sealed, non-secret executable restart context."
  (chat-run-intervention-seal-execution-context
   `((sessionId . ,(chat-session-id (chat-agent-run-state-session run)))
     (runId . ,(chat-agent-run-state-run-id run))
     (taskId . ,(chat-agent-run-state-task-id run))
     (provider . ,(symbol-name (chat-agent-run-state-provider run)))
     (model . ,(chat-agent-run-state-model run))
     (profileId . ,(when-let* ((profile (chat-agent-run-state-profile run)))
                     (symbol-name (chat-agent-profile-id profile))))
     (transport . ,(symbol-name (chat-agent-run-state-transport run)))
     (sendMode . ,(and (chat-agent-run-state-send-mode run)
                       (symbol-name (chat-agent-run-state-send-mode run))))
     (runStage . ,(symbol-name (chat-agent-run-state-run-stage run)))
     (step . ,(chat-agent-run-state-step run))
     (stepBudget . ,(chat-agent-run-state-step-budget run))
     (maxSteps . ,(chat-agent-run-state-max-steps run))
     (turn . ,(chat-agent-run-state-turn run))
     (phase . ,(and (chat-agent-run-state-phase run)
                    (symbol-name (chat-agent-run-state-phase run))))
     (turnOpen . ,(and (chat-agent-run-state-turn-open run) t))
     (projectRoot . ,(chat-agent-run-state-project-root run))
     (contextTargetPath . ,(chat-agent-run-state-context-target-path run))
     (nativeTools . ,(and (chat-agent-run-state-native-tools run) t))
     (requestOptions . ,(chat-agent--durable-request-options
                          (chat-agent-run-state-request-options run)))
     (followupRequestOptions . ,(chat-agent--durable-request-options
                                  (chat-agent-run-state-followup-request-options
                                   run)))
     (messageSequence . ,(chat-agent--durable-message-sequence run))
     (incorporationQueue . ,(vconcat
                        (mapcar #'chat-agent--durable-message
                                (chat-agent-run-state-incorporation-queue run))))
     (successorIncorporationQueue . ,(vconcat
                        (mapcar #'chat-agent--durable-message
                                (chat-agent-run-state-successor-incorporation-queue
                                 run))))
     (content . ,(or (chat-agent-run-state-content run) ""))
     (toolCalls . ,(vconcat
                    (mapcar #'chat-session--serialize-tool-call
                            (or (chat-agent-run-state-tool-calls run) nil))))
     (toolResults . ,(vconcat (or (chat-agent-run-state-tool-results run) nil)))
     (pendingResponseRef . ,(chat-agent-run-state-pending-response-ref run))
     (goalProjectionRevision . ,(chat-agent-run-state-goal-projection-revision
                                  run))
     (workPlanProjectionRevision .
                                 ,(chat-agent-run-state-work-plan-projection-revision
                                   run))
     (workPlanFinalizationAttempts .
                                   ,(chat-agent-run-state-work-plan-finalization-attempts
                                     run))
     (streamResumeAttempts . ,(chat-agent-run-state-stream-resume-attempts run))
     (pendingModelSwitch . ,(chat-agent--durable-model-switch
                              (chat-agent-run-state-pending-model-switch run)))
     (capabilityRefresh . ,(chat-agent--durable-capability-refresh
                             (chat-agent-run-state-capability-snapshot-refresh-required
                              run)))
     (capabilitySnapshot . ,(chat-run-capability-to-alist
                              (chat-agent-run-state-capability-snapshot run)))
     (readSet . ,(chat-files-read-set-to-alist
                  (chat-agent-run-state-read-set run)))
     (progressState . ,(chat-agent-progress-state-to-alist
                        (chat-agent-run-state-progress-state run)))
     (failureState . ,(chat-agent-failure-state-to-alist
                       (chat-agent--failure-state run))))))

(defun chat-agent--persist-execution-context (run)
  "Refresh RUN's durable executable context and return its record."
  (when (chat-agent--durable-intervention-p run)
    (let* ((session (chat-agent-run-state-session run))
           (run-id (chat-agent-run-state-run-id run))
           (record (chat-run-intervention-current session run-id)))
      (chat-run-intervention-set-execution-context
       session run-id (chat-run-intervention-revision record)
       (chat-agent--execution-context run)))))

(defun chat-agent--intervention-boundary-id (run boundary)
  "Return a stable execution boundary id for RUN and BOUNDARY."
  (format "%s:%d:%s"
          (chat-agent-run-state-run-id run)
          (chat-agent-run-state-step run)
          boundary))

(cl-defun chat-agent--reach-intervention-boundary
    (run phase boundary next-action continuation
         &key response-ref effect-plan-ref tool-batch-id boundary-id)
  "Persist RUN at BOUNDARY, invoking or retaining CONTINUATION."
  (if (not (chat-agent--durable-intervention-p run))
      (funcall continuation)
    (let* ((session (chat-agent-run-state-session run))
           (run-id (chat-agent-run-state-run-id run))
           (base-id (or boundary-id
                        (chat-agent--intervention-boundary-id run boundary)))
           (record (chat-run-intervention-current session run-id)))
      (setf (chat-agent-run-state-intervention-continuation run) continuation
            (chat-agent-run-state-intervention-boundary-id run) base-id)
      (when (memq (chat-run-intervention-state record)
                  '(running pause-pending hold-pending))
        (setq record
              (chat-run-intervention-reach-boundary
               session run-id (chat-run-intervention-revision record)
               phase boundary base-id
               :response-ref response-ref
               :effect-plan-ref effect-plan-ref
               :tool-batch-id tool-batch-id
               :next-action next-action
               :execution-context (chat-agent--execution-context run))))
      ;; Boundary observers may request pause synchronously.  Materialize that
      ;; request at this same safe point before any continuation can run.
      (setq record (chat-run-intervention-current session run-id))
      (when (or (eq 'pause-pending (chat-run-intervention-state record))
                (and (eq boundary 'before-model-request)
                     (eq 'hold-pending
                         (chat-run-intervention-state record))))
        (setq record
              (chat-run-intervention-reach-boundary
               session run-id (chat-run-intervention-revision record)
               phase boundary
               (format "%s:%d" base-id
                       (chat-run-intervention-revision record))
               :response-ref response-ref
               :effect-plan-ref effect-plan-ref
               :tool-batch-id tool-batch-id
               :next-action next-action
               :execution-context (chat-agent--execution-context run))))
      (pcase (chat-run-intervention-state record)
        ('running
         (setf (chat-agent-run-state-intervention-continuation run) nil
               (chat-agent-run-state-intervention-boundary-id run) nil)
         (funcall continuation))
        ((or 'paused 'held)
         (chat-agent--set-phase run (chat-run-intervention-state record)))
        ((or 'stopping 'stopped 'closed) nil)
        ;; A hold requested before an earlier boundary remains armed while the
        ;; current continuation advances toward before-model-request.
        ('hold-pending
         (setf (chat-agent-run-state-intervention-continuation run) nil
               (chat-agent-run-state-intervention-boundary-id run) nil)
         (funcall continuation))))))

(defun chat-agent-continue-intervention (run)
  "Continue RUN after its durable intervention was resumed."
  (let* ((session (chat-agent-run-state-session run))
         (record (and session
                      (chat-run-intervention-current
                       session (chat-agent-run-state-run-id run))))
         (continuation
          (chat-agent-run-state-intervention-continuation run)))
    (when (and record (eq 'running (chat-run-intervention-state record))
               continuation (not (chat-agent-run-state-done run)))
      (setf (chat-agent-run-state-intervention-continuation run) nil
            (chat-agent-run-state-intervention-boundary-id run) nil)
      (funcall continuation)
      t)))

(defcustom chat-agent-work-plan-finalization-max-attempts 2
  "Maximum prompted attempts to close an active work plan before stopping."
  :type 'integer
  :group 'chat)

(defvar chat-agent-event-functions nil
  "Functions called with every agent event, besides the run's own reader.

For observers that are not the run's caller: recording it, measuring it.
Each is called with the event and its errors are swallowed, because
watching a run must not be able to change what the run does.")

(defun chat-agent--emit (run type &rest props)
  "Deliver an event of TYPE with PROPS to the RUN event callback."
  (let ((event (append (list :type type
                             :step (chat-agent-run-state-step run)
                             :turn (chat-agent-run-state-turn run)
                             :run run)
                       props)))
    (when-let ((on-event (chat-agent-run-state-on-event run)))
      ;; A handler failure used to be discarded here, which is how a deliberate
      ;; stagnation stop turned into a screen that never drew an outcome.
      (condition-case err
          (funcall on-event event)
        (error
         (chat-log "Agent event handler failed for %s: %s"
                   type (error-message-string err)))))
    (dolist (observe chat-agent-event-functions)
      (condition-case nil (funcall observe event) (error nil)))))

(defun chat-agent--queue-order (run queue)
  "Return QUEUE in the delivery order configured for RUN."
  (if (eq (chat-agent-run-state-queue-mode run) 'lifo)
      queue
    (nreverse queue)))

(defun chat-agent--hook-until (hook &rest args)
  "Run HOOK functions with ARGS until one returns non-nil."
  (let ((result nil)
        (fns (symbol-value hook)))
    (while (and fns (null result))
      (setq result (apply (car fns) args)
            fns (cdr fns)))
    result))

(defun chat-agent--hook-all (hook &rest args)
  "Run every function on HOOK with ARGS."
  (dolist (fn (symbol-value hook))
    (apply fn args)))

(defun chat-agent--requirement-blocker (run)
  "Return RUN's current task-scoped requirement blocker, or nil."
  (when-let* ((session (chat-agent-run-state-session run))
              (task-id (chat-agent-run-state-task-id run)))
    (chat-requirement-blocker-for-task session task-id)))

(defun chat-agent--block-for-requirement (run blocker)
  "Stop RUN at a safe boundary because of requirement BLOCKER."
  (chat-agent--emit
   run 'requirement-blocked
   :intake-id (chat-requirement-intake-id blocker)
   :preemption-class (chat-requirement-intake-preemption-class blocker)
   :risk-category (chat-requirement-intake-risk-category blocker)
   :reason (chat-requirement-intake-rationale blocker))
  (chat-agent--finish run 'stopped 'requirement-blocked))

(defun chat-agent--recover-work-plan-before-capability-freeze (run)
  "Recover RUN's interrupted work plan before freezing executable facts.

The recovery may advance the durable plan revision.  When RUN already owns a
snapshot, declare that exact transition so restart recovery can replace the
snapshot instead of being mistaken for external drift."
  (when-let* ((session (chat-agent-run-state-session run))
              (before (chat-work-plan-current session)))
    (let ((before-revision (chat-work-plan-revision before))
          (plan (chat-work-plan-recover-current session)))
      (when (/= before-revision (chat-work-plan-revision plan))
        (chat-agent--request-capability-refresh run 'run-recovery '(plan)))
      plan)))

(defun chat-agent--turn (run)
  "Run one agent turn for RUN."
  (chat-agent--set-phase run 'preparing)
  (let ((blocker (chat-agent--requirement-blocker run)))
    (cond
     ((chat-agent-run-state-cancelled run)
      (chat-agent--finish run 'cancelled nil))
     (blocker
      (chat-agent--block-for-requirement run blocker))
     ((chat-agent-budget-exhausted-p
       (chat-agent-run-state-max-steps run)
       (chat-agent-run-state-step run))
     (chat-agent--finish run 'stopped 'max-steps))
     (t
      (chat-agent--reach-intervention-boundary
       run 'next-request 'before-model-request 'dispatch-model
       (lambda ()
         (chat-agent--apply-pending-model-switch run)
         (chat-log-timing-mark "model-switch")
         (chat-agent--recover-work-plan-before-capability-freeze run)
         (chat-log-timing-mark "plan-recovery")
         (when (chat-agent--synchronize-capability-snapshot run)
           (chat-log-timing-mark "capability")
           (setf (chat-agent-run-state-step run)
                 (1+ (chat-agent-run-state-step run)))
           (chat-agent--apply-incorporation run)
           (chat-agent--hook-all 'chat-plugin-pre-step-functions run)
           (chat-log-timing-mark "incorporate")
           (chat-agent--transform-context run)
           (chat-log-timing-mark "transform")
           (setf (chat-agent-run-state-turn-open run) t)
           (chat-agent--persist-execution-context run)
           (chat-agent--emit run 'turn-start)
           (chat-agent--dispatch run))))))))

(defun chat-agent--apply-pending-model-switch (run)
  "Atomically apply RUN's pending model switch before a request starts."
  (when-let ((switch (chat-agent-run-state-pending-model-switch run)))
    (let ((provider (plist-get switch :provider))
          (model (plist-get switch :model)))
      (setf (chat-agent-run-state-provider run) provider
            (chat-agent-run-state-model run) model
            (chat-agent-run-state-request-options run)
            (plist-put (copy-tree
                        (or (plist-get switch :request-options)
                            (chat-agent-run-state-request-options run)))
                       :model model)
            (chat-agent-run-state-pending-model-switch run) nil)
      (chat-agent--emit run 'model-switched
                        :provider provider
                        :model model
                        :operation-id (plist-get switch :operation-id)
                        :source (plist-get switch :source))
      (chat-agent--request-capability-refresh
       run 'model-switch chat-run-capability-model-switch-fields)
      switch)))

(defun chat-agent--request-capability-refresh (run reason allowed-fields)
  "Let REASON revise RUN's snapshot only across ALLOWED-FIELDS."
  (when allowed-fields
    (setf (chat-agent-run-state-capability-snapshot-refresh-required run)
          (chat-agent--merge-capability-refresh
           (chat-agent-run-state-capability-snapshot-refresh-required run)
           reason allowed-fields))))

(defun chat-agent--replace-durable-capability-refresh (context refresh)
  "Return sealed CONTEXT with pending capability REFRESH replaced."
  (chat-run-intervention-seal-execution-context
   (append
    (cl-remove-if
     (lambda (entry)
       (member (car entry)
               '(capabilityRefresh "capabilityRefresh" digest "digest")))
     context)
    `((capabilityRefresh . ,(chat-agent--durable-capability-refresh refresh))))))

(defun chat-agent--work-target-before-change (session event _payload)
  "Schedule SESSION's deliberate work-target EVENT at its next safe boundary."
  (when-let* ((record (chat-run-intervention-active session)))
    (let* ((run-id (chat-run-intervention-run-id record))
           (run (chat-run-intervention-runtime-run session run-id)))
      (if run
          (progn
            (chat-agent--request-capability-refresh run event '(workTargets))
            (chat-agent--persist-execution-context run))
        (let* ((context (chat-run-intervention-execution-context record))
               (current
                (and context
                     (chat-agent--restore-capability-refresh
                      (chat-run-intervention-execution-context-get
                       context 'capabilityRefresh))))
               (refresh
                (chat-agent--merge-capability-refresh
                 current event '(workTargets))))
          (unless context
            (signal 'chat-run-intervention-invalid
                    '("active run has no executable context")))
          (chat-run-intervention-set-execution-context
           session run-id (chat-run-intervention-revision record)
           (chat-agent--replace-durable-capability-refresh
            context refresh)))))))

(add-hook 'chat-work-target-before-change-functions
          #'chat-agent--work-target-before-change)

(defun chat-agent-schedule-plan-refresh (run reason)
  "Allow RUN to adopt one deliberate work-plan revision for REASON."
  (when (chat-agent-active-p run)
    (chat-agent--request-capability-refresh run reason '(plan))))

(defun chat-agent--request-tool-capability-refresh (run call)
  "Request the exact capability transition declared by tool CALL."
  (let* ((tool (chat-tool-caller-call-tool call))
         (tool-id (or (and tool (chat-forged-tool-id tool))
                      (and (stringp (plist-get call :name))
                           (intern (plist-get call :name)))))
         (fields (or (and tool
                          (chat-forged-tool-capability-fields tool))
                     (chat-run-capability-tool-allowed-fields tool-id))))
    (chat-agent--request-capability-refresh run 'tool-effect fields)))

(defun chat-agent--capture-capability-snapshot (run revision)
  "Capture capability REVISION for RUN from current runtime owners."
  (let* ((execution-session (chat-agent-run-execution-session run))
         (state-session (chat-agent-run-state-session run))
         (request-options (chat-agent--options-for-turn run))
         (connection
          (chat-connection-profile-resolve
           (chat-agent-run-state-provider run)
           (chat-agent-run-state-model run)
           request-options
           state-session))
         (chat-tool-caller-current-session execution-session)
         (tools (chat-agent--provider-tools)))
    (when state-session
      (chat-work-target-ensure-active state-session))
    (setf (chat-agent-run-state-connection-profile run) connection)
    (chat-run-capability-capture
     :revision revision
     :run-id (chat-agent-run-state-run-id run)
     :provider (chat-agent-run-state-provider run)
     :model (chat-agent-run-state-model run)
     :execution-session execution-session
     :state-session state-session
     :task-id (chat-agent-run-state-task-id run)
     :project-root (chat-agent-run-state-project-root run)
     :connection-profile connection
     :request-options request-options
     :tool-definitions tools)))

(defun chat-agent--synchronize-capability-snapshot (run)
  "Install or explicitly revise RUN's immutable capability snapshot.

Return non-nil when dispatch may continue.  Any field outside the exact
declared transition is external drift and stops before another model request."
  (let* ((previous (chat-agent-run-state-capability-snapshot run))
         (refresh (chat-agent-run-state-capability-snapshot-refresh-required
                   run))
         (revision (if previous
                       (1+ (chat-run-capability-snapshot-revision previous))
                     1))
         (current (chat-agent--capture-capability-snapshot run revision))
         (changed (and previous
                       (chat-run-capability-diff previous current)))
         (allowed (plist-get refresh :allowed-fields))
         (unexpected (and changed
                          (cl-set-difference changed allowed :test #'eq))))
    (setf (chat-agent-run-state-capability-snapshot-refresh-required run) nil)
    (cond
     ((null previous)
      (setf (chat-agent-run-state-capability-snapshot run) current)
      (chat-agent--emit
       run 'capability-snapshot
       :snapshot-id (chat-run-capability-snapshot-id current)
       :revision (chat-run-capability-snapshot-revision current)
       :reason 'run-start :changed-fields nil
       :facts (chat-run-capability-public-facts current))
      t)
     (unexpected
      (chat-agent--emit
       run 'capability-snapshot-stale
       :snapshot-id (chat-run-capability-snapshot-id previous)
       :revision (chat-run-capability-snapshot-revision previous)
       :reason (or (plist-get refresh :reason) 'external-drift)
       :changed-fields unexpected)
      (chat-agent--finish run 'stopped 'capability-snapshot-stale)
      nil)
     (changed
      (setf (chat-agent-run-state-capability-snapshot run) current)
      (chat-agent--emit
       run 'capability-snapshot-replaced
       :snapshot-id (chat-run-capability-snapshot-id current)
       :revision (chat-run-capability-snapshot-revision current)
       :reason (plist-get refresh :reason)
       :changed-fields changed
       :facts (chat-run-capability-public-facts current))
      t)
     (t t))))

(defun chat-agent--transform-context (run)
  "Let RUN transform its message context for this step."
  (when-let ((fn (chat-agent-run-state-transform-context-fn run)))
    (let ((messages (funcall fn run (chat-agent-run-state-messages run))))
      (when (listp messages)
        (setf (chat-agent-run-state-messages run) messages)
        (chat-agent--emit run 'context-transformed
                          :message-count (length messages))))))

(defun chat-agent--incorporation-marker (index total timestamp)
  "Return the line that introduces one injected message.

INDEX of TOTAL, sent at TIMESTAMP.  Three messages arriving mid-run used
to reach the model as three adjacent user turns with nothing to tell them
apart: the struct's timestamp and id are not on the wire, only role and
content are.  So the model could not tell a correction from an addition,
nor which of the three was the latest.

English regardless of interface language.  This is a protocol marker read
by the model, not a string read by the user; localising it would make the
same situation look different to different models for no gain."
  (format "[%sarrived while you were working · %s]"
          (if (> total 1) (format "input %d of %d · " index total) "")
          (format-time-string "%H:%M:%S" timestamp)))

(defun chat-agent--annotate-incorporation (messages)
  "Return MESSAGES with each one introduced by its position in the batch.

Copies rather than edits: the same structs are already in the session and
on screen, where the marker would be noise.  It belongs on the wire only."
  (let ((total (length messages))
        (index 0))
    (mapcar
     (lambda (message)
       (setq index (1+ index))
       (if (not (chat-message-p message))
           message
         (let ((copy (copy-chat-message message)))
           (setf (chat-message-content copy)
                 (concat (chat-agent--incorporation-marker
                          index total (chat-message-timestamp message))
                         "\n"
                         (or (chat-message-content message) "")))
           copy)))
     messages)))

(defun chat-agent--apply-incorporation (run)
  "Apply RUN's `next-step' Inputs exactly once before a Model Call."
  (let ((queued (chat-agent--queue-order
                 run
                 (chat-agent-run-state-incorporation-queue run)))
        extra)
    (setf (chat-agent-run-state-incorporation-queue run) nil)
    (when-let ((fn (chat-agent-run-state-incorporation-fn run)))
      (setq extra (funcall fn run)))
    (let ((messages (append queued extra)))
      (when messages
        (setf (chat-agent-run-state-messages run)
              (append (chat-agent-run-state-messages run)
                      (chat-agent--annotate-incorporation messages)))
        (chat-agent--emit run 'incorporation-applied
                          :messages messages
                          :point '(:kind next-step)
                          :run-stage (chat-agent-run-state-run-stage run)
                          :max-steps (chat-agent-run-state-max-steps run))))))

(defun chat-agent--forced-stop-p (run processed)
  "Return non-nil when RUN explicitly asks to stop after PROCESSED."
  (when-let ((fn (chat-agent-run-state-should-stop-fn run)))
    (funcall fn run processed)))

(defun chat-agent--default-stop-p (processed)
  "Return non-nil when PROCESSED would naturally end the run."
  (and (null (plist-get processed :tool-calls))
       (not (plist-get processed :parse-error))))

(defun chat-agent--applicable-open-work-plan (run)
  "Return RUN's active or blocked task plan, if one is still open."
  (when-let* ((session (chat-agent-run-state-session run))
              (plan (chat-work-plan-current session))
              ((memq (chat-work-plan-status plan) '(active blocked)))
              ((or (null (chat-agent-run-state-task-id run))
                   (null (chat-work-plan-task-id plan))
                   (equal (chat-agent-run-state-task-id run)
                          (chat-work-plan-task-id plan)))))
    plan))

(defun chat-agent--work-plan-finalization-turn-available-p (run)
  "Return non-nil when RUN can still offer tools on another turn."
  (let ((limit (chat-agent-run-state-max-steps run))
        (next-step (1+ (chat-agent-run-state-step run))))
    (and (< (chat-agent-run-state-work-plan-finalization-attempts run)
            chat-agent-work-plan-finalization-max-attempts)
         (or (eq limit 'unlimited)
             ;; The final step deliberately advertises no tools.  A plan
             ;; closure retry therefore needs a turn strictly before it.
             (< next-step limit)))))

(defun chat-agent--work-plan-finalization-message (plan)
  "Return the request-only closure instruction for PLAN."
  (let* ((slice (chat-work-plan-active-slice plan))
         (item (plist-get slice :current-item)))
    (string-join
     (delq
      nil
      (list
       "[work plan finalization required]"
       (format "Plan %s revision %d is still %s."
               (chat-work-plan-id plan)
               (chat-work-plan-revision plan)
               (chat-work-plan-status plan))
       (and item
            (format "Current item %s (%s): %s"
                    (chat-work-plan-item-id item)
                    (chat-work-plan-item-status item)
                    (chat-work-plan-item-title item)))
       (and item (chat-work-plan-item-acceptance item)
            (format "Acceptance: %s"
                    (chat-work-plan-item-acceptance item)))
       "Do not create another plan and do not claim completion while this plan is open."
       "If the acceptance condition is proven, call `programming_plan_transition` with the exact current revision and known Evidence IDs."
       "If the work cannot be completed now, transition the current item to blocked with a concrete reason, or cancel the plan when the work is intentionally abandoned."))
     "\n")))

(defun chat-agent--finish-or-finalize-work-plan (run)
  "Finish RUN, or schedule a bounded attempt to settle its open work plan."
  (if-let ((plan (chat-agent--applicable-open-work-plan run)))
      (cond
       ((eq (chat-work-plan-status plan) 'blocked)
        (chat-agent--emit run 'work-plan-finalization
                          :action 'stopped
                          :plan-id (chat-work-plan-id plan)
                          :revision (chat-work-plan-revision plan)
                          :status 'blocked)
        (chat-agent--finish run 'stopped 'work-plan-blocked))
       ((not (chat-agent--work-plan-finalization-turn-available-p run))
        (chat-agent--emit run 'work-plan-finalization
                          :action 'stopped
                          :plan-id (chat-work-plan-id plan)
                          :revision (chat-work-plan-revision plan)
                          :status (chat-work-plan-status plan))
        (chat-agent--finish run 'stopped 'active-plan-unclosed))
       (t
        (cl-incf (chat-agent-run-state-work-plan-finalization-attempts run))
        (let ((message
               (make-chat-message
                :id (chat-session-new-message-id "plan-finalization")
                :role :system
                :content (chat-agent--work-plan-finalization-message plan)
                :timestamp (current-time)
                :metadata '(:ephemeral t :work-plan-finalization t))))
          (setf (chat-agent-run-state-messages run)
                (append (chat-agent-run-state-messages run) (list message)))
          (chat-agent--emit run 'work-plan-finalization
                            :action 'retry
                            :attempt
                            (chat-agent-run-state-work-plan-finalization-attempts
                             run)
                            :plan-id (chat-work-plan-id plan)
                            :revision (chat-work-plan-revision plan)
                            :status (chat-work-plan-status plan))
          (chat-agent--emit run 'followup :message message)
          (chat-agent--turn run))))
    (chat-agent--finish run 'completed nil)))

(defun chat-agent--maybe-auto-compact (run)
  "Offer RUN's session to the automatic summarizer when it is near the cap.

The limit and the budget reading are the ones the request builder uses, so the
trigger and the compaction it triggers agree about where near the cap is.
Nothing here is fatal: a compaction that cannot run leaves the deterministic
digest to the next request."
  (when (and chat-context-auto-compact
             (chat-agent-run-state-session run)
             (chat-agent-run-state-messages run))
    (ignore-errors
      (let* ((provider (chat-agent-run-state-provider run))
             (model (chat-agent-run-state-model run))
             (options (chat-agent--options-for-turn run))
             (overhead (or (chat-context-budget--measure-tools) 0)))
        (chat-context-maybe-auto-compact
         (chat-agent-run-state-session run)
         (chat-context-budget-compaction-limit provider model options overhead)
         (chat-context-budget-state (chat-agent-run-state-messages run)
                                    provider model options overhead))))))

(defun chat-agent--finish (run status reason)
  "Finish RUN once with STATUS and REASON and emit the final event."
  (unless (chat-agent-run-state-done run)
    (chat-agent--close-turn run status reason)
    (when-let* ((response-ref
                 (chat-agent-run-state-pending-response-ref run))
                (session (chat-agent-run-state-session run)))
      (chat-run-intervention-clear-response session response-ref)
      (setf (chat-agent-run-state-pending-response-ref run) nil))
    (when (chat-agent--durable-intervention-p run)
      (let* ((session (chat-agent-run-state-session run))
             (run-id (chat-agent-run-state-run-id run))
             (record (chat-run-intervention-current session run-id))
             (completion-id
              (format "%s:finished:%s" run-id status)))
        (if (eq 'stopping (chat-run-intervention-state record))
            (chat-run-intervention-complete-stop
             session run-id (chat-run-intervention-revision record)
             completion-id
             (and (listp reason)
                  (plist-get reason :uncancelled-operation-ids)
                  'effect-reconciliation-required))
          (chat-run-intervention-close
           session run-id (chat-run-intervention-revision record)
           completion-id status))))
    (setf (chat-agent-run-state-done run) t
          (chat-agent-run-state-status run) status
          (chat-agent-run-state-reason run) reason)
    (chat-agent--set-phase run 'finished)
    (chat-agent--clear-overflow-recovery run)
    ;; Between turns, with no request in flight, is where a summary can be
    ;; written without racing the turn it describes.
    (chat-agent--maybe-auto-compact run)

    (when-let* ((session (chat-agent-run-state-session run)))
      (chat-run-intervention-unregister-runtime
       session (chat-agent-run-state-run-id run) run))
    (let ((successor-inputs
           (chat-agent--queue-order
            run (chat-agent-run-state-successor-incorporation-queue run))))
      (setf (chat-agent-run-state-successor-incorporation-queue run) nil)
      (chat-agent--emit
     run 'agent-end
     :status status
     :reason reason
     :content (chat-agent-run-state-content run)
     :tool-calls (chat-agent-run-state-tool-calls run)
     :tool-results (chat-agent-run-state-tool-results run)
     :tool-events (chat-agent-run-state-tool-events run)
     :raw-request (chat-agent-run-state-raw-request run)
     :raw-response (chat-agent-run-state-raw-response run)
     :steps (chat-agent-run-state-step run)
     :run-stage (chat-agent-run-state-run-stage run)
     :successor-incorporations successor-inputs))))

(defun chat-agent--close-turn (run status &optional reason)
  "Close RUN's current turn once with STATUS and REASON."
  (when (chat-agent-run-state-turn-open run)
    (setf (chat-agent-run-state-turn-open run) nil)
    (if (eq status 'error)
        (chat-agent--emit run 'turn-failed
                          :status status
                          :reason reason)
      (chat-agent--emit run 'turn-ended
                        :status status
                        :reason reason))))

(defun chat-agent--event-session-id (run)
  "Return RUN's session id, or nil."
  (when-let* ((session (chat-agent-run-state-session run)))
    (chat-session-id session)))

(defun chat-agent--synchronize-execution-session (run)
  "Refresh RUN's transient execution Session from its canonical Session.

The canonical Session is the sole owner of durable state.  Stateful tools
receive it explicitly, while the execution Session is only a transient copy
for provider tool menus and approval policy.  Refreshing in the other
direction can overwrite a Plan or Goal that the tool just committed."
  (let ((session (chat-agent-run-state-session run))
        (execution (chat-agent-run-state-execution-session run)))
    (when (and session execution (not (eq session execution)))
      (setf (chat-session-metadata execution)
            (copy-tree (chat-session-metadata session))
            (chat-session-updated-at execution)
            (chat-session-updated-at session)))))

(defun chat-agent--tool-event-payload (call &optional result)
  "Return bounded lifecycle facts for CALL and optional RESULT."
  (let ((arguments (plist-get call :arguments)))
    (delq nil
          (list
           (cons 'tool (format "%s" (plist-get call :name)))
           (when-let* ((id (plist-get call :id)))
             (cons 'tool_call_id id))
           (cons 'argument_count (if (listp arguments)
                                     (length arguments)
                                   (if arguments 1 0)))
           (when (stringp result)
             (cons 'result_chars (length result)))))))

(defun chat-agent--publish-tool-event (run type call &optional result)
  "Publish lifecycle TYPE for CALL in RUN with optional RESULT."
  (let ((event
         (chat-event-create
          :type type
          :session-id (chat-agent--event-session-id run)
          :turn-id (chat-agent-run-state-turn run)
          :task-id (plist-get call :id)
          :source 'tool
          :payload (chat-agent--tool-event-payload call result)
          :subject call
          :context
          (delq nil
                (list
                 (cons 'step (chat-agent-run-state-step run))
                 (when-let* ((task-id (chat-agent-run-state-task-id run)))
                   (cons 'agent_task_id task-id)))))))
    (cons event (chat-event-publish event))))

(defun chat-agent--publish-retry-refusal (run call refusal)
  "Publish bounded durable facts for unchanged CALL REFUSAL."
  (chat-agent--emit
   run 'execution-retry-refused
   :tool (plist-get call :name)
   :fingerprint (plist-get refusal :fingerprint)
   :prior-evidence-id (plist-get refusal :prior-evidence-id)
   :repeat-count (plist-get refusal :repeat-count)
   :stop-reason (plist-get refusal :stop-reason)))

(defun chat-agent--result-with-evidence-id (result evidence-id)
  "Prefix successful tool RESULT with its scoped EVIDENCE-ID."
  (let* ((source (or result ""))
         (format-name
          (and (stringp source)
               (get-text-property 0 'chat-tool-result-format source)))
         (text (format "Evidence ID: %s\n%s" evidence-id source)))
    (if format-name
        (propertize text 'chat-tool-result-format format-name)
      text)))

(defun chat-agent--prepare-next-turn (run processed)
  "Let RUN append messages before a continued turn after PROCESSED."
  (when-let ((fn (chat-agent-run-state-prepare-next-turn-fn run)))
    (let ((messages (funcall fn run processed)))
      (when (and (listp messages) messages)
        (setf (chat-agent-run-state-messages run)
              (append (chat-agent-run-state-messages run) messages))
        (chat-agent--emit run 'prepared-next-turn
                          :messages messages)))))

(defun chat-agent--options-for-turn (run)
  "Return the transport options for the current turn of RUN."
  (let ((base (copy-tree (or (chat-agent-run-state-request-options run) nil)))
        (followup (chat-agent-run-state-followup-request-options run)))
    (when (and (> (chat-agent-run-state-step run) 1) followup)
      (cl-loop for (key value) on followup by #'cddr
               do (setq base (plist-put base key value))))
    (if (chat-agent-budget-final-step-p
         (chat-agent-run-state-max-steps run)
         (chat-agent-run-state-step run))
        ;; The last step has to produce an answer, so it is offered no tools
        ;; to reach for.  Asking the model to stop calling tools works far
        ;; less reliably than not advertising any.
        (setq base (plist-put base :tools nil))
      (when (and (chat-agent-run-state-native-tools run)
                 (null (plist-get base :tools))
                 (not
                  (null
                   (chat-model-capabilities-tools
                    (chat-model-capabilities-resolve
                     (chat-agent-run-state-provider run)
                     (chat-agent-run-state-model run)))))
                 (fboundp 'chat-tool-caller-provider-tools))
        (let* ((snapshot (chat-agent-run-state-capability-snapshot run))
               (tools (and snapshot
                           (chat-run-capability-snapshot-tool-definitions
                            snapshot))))
          (when tools
            (setq base (plist-put base :tools tools))))))
    (when-let* ((snapshot (chat-agent-run-state-capability-snapshot run)))
      (setq base
            (plist-put base :capability-snapshot-id
                       (chat-run-capability-snapshot-id snapshot))))
    (when-let* ((connection (chat-agent-run-state-connection-profile run)))
      (setq base
            (plist-put base :connection-profile (copy-tree connection))))
    (setq base
          (plist-put base :connection-session
                     (chat-agent-run-state-session run)))
    ;; Provider profiles and follow-up options may change budgets, never model
    ;; identity.  Pin last so no secondary option source can override the run.
    (plist-put base :model (chat-agent-run-state-model run))))

(defun chat-agent--context-selection (run)
  "Return RUN's request-time scoped context bundle."
  (let* ((session (chat-agent-run-state-session run))
         (plan-session session)
         (session-id (and session (chat-session-id session)))
         (task-id (chat-agent-run-state-task-id run))
         (project-root
          (or (chat-agent-run-state-project-root run)
              (and session (chat-session-root-directory session))))
         (target-path
          (or (chat-agent-run-state-context-target-path run)
              (and session (chat-session-working-directory session))
              project-root))
         (turn-id (chat-agent--turn-number run))
         (profile (chat-agent-run-state-profile run))
         (profile-id
          (and profile (symbol-name (chat-agent-profile-id profile))))
         (active-target (and session (chat-work-target-active session)))
         (work-target-ids
          (and active-target (list (chat-work-target-id active-target))))
         (context (list :session-id session-id :turn-id turn-id
                        :task-id task-id :project-root project-root
                        :target-path target-path :profile-id profile-id
                        :work-target-ids work-target-ids))
         (notes (and session-id
                     (chat-work-note-fragments session-id context)))
         (goal-fragment
          (and session
               (chat-goal-context-fragment
                session
                (chat-agent-run-state-goal-projection-revision run))))
         (plan-mode-fragment
          (and session (chat-plan-mode-context-fragment session)))
         (plan-fragment
          (and plan-session
               (chat-work-plan-context-fragment
                plan-session task-id
                (chat-agent-run-state-work-plan-projection-revision run))))
         (runtime-fragment
          (and session
               (chat-agent-run-state-capability-snapshot run)
               (chat-session-runtime-context-fragment run)))
         (settings-fragments (chat-settings-context-fragments))
         (window
          (chat-context-window-for-model
           (chat-agent-run-state-provider run)
           (chat-agent-run-state-model run)
           (chat-agent--options-for-turn run)))
         (max-chars
          (* 4 (+ (chat-context-allocation-tokens 'resident-rules window)
                  (chat-context-allocation-tokens 'project-notes window))))
         (bundle
          (chat-context-bundle-build
           (append (chat-agent-run-state-context-fragments run)
                   settings-fragments
                   (and runtime-fragment (list runtime-fragment))
                   (and goal-fragment (list goal-fragment))
                   (and plan-mode-fragment (list plan-mode-fragment)) notes
                   (and plan-fragment (list plan-fragment)))
           :session-id session-id :turn-id turn-id :task-id task-id
           :project-root project-root :target-path target-path
           :profile-id profile-id :work-target-ids work-target-ids
           :max-chars (min chat-work-context-max-projection-chars max-chars))))
    (setf (chat-agent-run-state-last-context-bundle run) bundle)
    (when goal-fragment
      (setf (chat-agent-run-state-goal-projection-revision run)
            (cdr (assq 'revision
                       (chat-context-fragment-metadata goal-fragment)))))
    (when plan-fragment
      (setf (chat-agent-run-state-work-plan-projection-revision run)
            (cdr (assq 'revision
                       (chat-context-fragment-metadata plan-fragment)))))
    (chat-agent--emit
     run 'context-bundle :digest (chat-context-bundle-digest bundle)
     :selected-count (length (chat-context-bundle-fragments bundle))
     :omitted-count (length (chat-context-bundle-omitted bundle)))
    (let ((facts (chat-settings-selection-facts bundle)))
      (chat-agent--emit
       run 'settings-context-selected
       :selected (plist-get facts :selected)
       :omitted (plist-get facts :omitted)
       :selected-count (plist-get facts :selected-count)
       :omitted-count (plist-get facts :omitted-count)
       :truncated (plist-get facts :truncated)))
    bundle))

(defun chat-agent--context-message (fragment)
  "Serialize one typed context FRAGMENT for a provider request."
  (make-chat-message
   :id (concat "request-context:" (chat-context-fragment-id fragment))
   :role :system
   :content (chat-context-bundle-render
             (chat-context-bundle-create :fragments (list fragment)))
   :timestamp (current-time)
   :metadata
   (list :ephemeral t :context-fragment-id (chat-context-fragment-id fragment)
         :context-kind (chat-context-fragment-kind fragment)
         :context-authority (chat-context-fragment-authority fragment)
         :context-scope (chat-context-fragment-scope fragment)
         :context-source-id (chat-context-fragment-source-id fragment)
         :context-digest (chat-context-fragment-digest fragment)
         :context-revision
         (alist-get 'revision (chat-context-fragment-metadata fragment)))))

(defun chat-agent--insert-context-messages (messages context-messages)
  "Insert request-only CONTEXT-MESSAGES after the leading system MESSAGES."
  (pcase-let ((`(,systems ,rest)
               (chat-context--partition-system-messages messages)))
    (append systems context-messages rest)))

(defun chat-agent--refresh-tool-system-messages (run messages)
  "Rebuild request-only tool prompts in MESSAGES for the current RUN turn.

Native tool schemas are selected from the execution Session on every turn.
The textual contract must use that same menu; otherwise a plan created on an
earlier turn can leave the model reading obsolete instructions to create it
again even though the native create tool has already disappeared."
  (mapcar
   (lambda (message)
     (let ((base (and (chat-message-p message)
                      (plist-get (chat-message-metadata message)
                                 :tool-system-prompt-base))))
       (if (not (stringp base))
           message
         (let ((copy (copy-chat-message message)))
           (setf (chat-message-content copy)
                 (chat-tool-caller-build-system-prompt
                  base
                  (chat-agent-run-state-max-steps run)
                  (chat-agent-run-execution-session run)
                  chat-agent--run-stage-system-note))
           copy))))
   messages))

(defun chat-agent--request-messages (run &optional request-tool-overhead)
  "Return request context for RUN with scoped fragments and reminders.

The reminder is appended here rather than stored on the run: it describes
the step about to happen, so keeping it would leave a trail of stale
counts in the transcript and repeat them in every later request.  It goes
last because that is where a short instruction is actually noticed.
Context fragments are also request-only: durable notes and rules remain typed
state and are rebuilt after compaction instead of entering the transcript."
  (let* ((bundle
          (prog1 (chat-agent--context-selection run)
            (chat-log-timing-mark "context-select")))
         (context-messages
          (mapcar #'chat-agent--context-message
                  (chat-context-bundle-fragments bundle)))
         (context-overhead
          (chat-context-total-tokens context-messages))
         (tool-overhead
          (prog1 (if (numberp request-tool-overhead)
                     request-tool-overhead
                   (or (chat-context-budget--measure-tools) 0))
            (chat-log-timing-mark "tool-budget")))
         (uncompacted-base
          (prog1
              (chat-agent--refresh-tool-system-messages
               run (chat-agent-run-state-messages run))
            (chat-log-timing-mark "tool-prompt")))
         (base-messages
          (prog1
              (chat-context-prepare-messages
               uncompacted-base
               (chat-context-budget-compaction-limit
                (chat-agent-run-state-provider run)
                (chat-agent-run-state-model run)
                (chat-agent--options-for-turn run)
                (+ context-overhead tool-overhead))
               (chat-agent-run-state-session run))
            (chat-log-timing-mark "budget-compact")))
         (messages
          (prog1 (chat-agent--insert-context-messages
                  base-messages context-messages)
            (chat-log-timing-mark "context-insert")))
         (context
          (prog1
              (chat-context-budget-state
               messages
               (chat-agent-run-state-provider run)
               (chat-agent-run-state-model run)
               (chat-agent--options-for-turn run)
               tool-overhead)
            (chat-log-timing-mark "budget-base")))
         (reminders
          (delq nil
                (list (chat-agent-budget-reminder
                       (chat-agent-run-state-max-steps run)
                       (chat-agent-run-state-step run))
                      (chat-context-budget-reminder context)
                      (chat-agent-progress-state-reminder
                       (chat-agent-run-state-progress-state run))))))
    ;; Reported once per run rather than per step: it is a configuration
    ;; problem for a person to fix, and repeating it every step would bury
    ;; the run's own output.
    (when (and (= (chat-agent-run-state-step run) 1)
               (chat-context-budget-protected-overflow-p context))
      (message "%s" (chat-context-budget-overflow-warning context)))
    (let* ((request-messages
            (if reminders
                (append messages
                        (mapcar (lambda (reminder)
                                  (make-chat-message
                                   :id (chat-session-new-message-id "budget")
                                   :role :system
                                   :content reminder
                                   :timestamp (current-time)))
                                reminders))
              messages))
           (request-state
            (chat-context-budget-state
             request-messages
             (chat-agent-run-state-provider run)
             (chat-agent-run-state-model run)
             (chat-agent--options-for-turn run)
             tool-overhead)))
      (chat-log-timing-mark "budget-final")
      (chat-context-budget-record-snapshot
       (chat-agent-run-state-session run) request-state
       (chat-agent-run-state-provider run) (chat-agent-run-state-model run))
      (chat-log-timing-mark "budget-record")
      (when (> (plist-get request-state :used)
               (plist-get request-state :usable))
        (error
         "Request context exceeds the usable model window (%d > %d tokens)"
         (plist-get request-state :used)
         (plist-get request-state :usable)))
      request-messages)))

(defun chat-agent--dispatch (run)
  "Send the current RUN messages through the configured transport."
  (condition-case err
      (if (eq (chat-agent-run-state-transport run) 'stream)
          (chat-agent--dispatch-stream run)
        (chat-agent--dispatch-sync run))
    (error
     (chat-agent--emit run 'error :message (error-message-string err))
     (chat-agent--finish run 'error (error-message-string err)))))

(defun chat-agent--dispatch-sync (run)
  "Dispatch RUN through the request-response transport."
  (chat-agent--dispatch-model run nil))

;; ------------------------------------------------------------------
;; Stream Accumulation
;; ------------------------------------------------------------------

;; A reply arrives in many small pieces and its consumers want all of it
;; that has arrived, so the obvious accumulator -- `(concat all piece)' --
;; copies everything received so far on every piece.  Replayed against the
;; longest reply in a real log, 340 pieces totalling 321KB, that allocated
;; 52MB: 165 times the text it was carrying, and half of a 100MB collection
;; threshold spent on one reply.  The collection then lands on whoever
;; allocates next, which is how a keystroke comes to pay for a reply that
;; finished a minute earlier.
;;
;; So pieces are held in a list and folded into one string only when the
;; reply is published, and publishing backs off as the reply grows: a short
;; reply publishes on every piece, and past that a piece publishes once the
;; unpublished tail reaches a fraction of what is already out.  Total
;; copying becomes a small multiple of the reply's own length rather than a
;; multiple of the number of pieces.  What it costs is that the tail of a
;; very long reply arrives in fewer, larger steps, which is text arriving
;; faster than anyone reads it.

(defcustom chat-agent-stream-publish-fraction 8
  "How far a reply may run unpublished, as a divisor of its length.

A piece publishes once the unpublished tail reaches the published length
divided by this, so short replies publish on every piece and long ones
back off.  Smaller values publish more often and copy more; a value below
one publishes every piece, at the cost this divisor exists to avoid."
  :type 'integer
  :group 'chat)

(cl-defstruct (chat-agent-stream-text
               (:constructor chat-agent--stream-text-create)
               (:copier nil))
  "Text arriving in pieces.
PUBLISHED is what consumers have been given; PENDING holds the pieces
since, in reverse arrival order, and PENDING-LENGTH their total."
  (published "")
  (pending nil)
  (pending-length 0))

(defun chat-agent--stream-add (text piece)
  "Add PIECE to TEXT.  Return non-nil when TEXT is due to be published."
  (push piece (chat-agent-stream-text-pending text))
  (cl-incf (chat-agent-stream-text-pending-length text) (length piece))
  (or (not (integerp chat-agent-stream-publish-fraction))
      (< chat-agent-stream-publish-fraction 1)
      (>= (* chat-agent-stream-publish-fraction
             (chat-agent-stream-text-pending-length text))
          (length (chat-agent-stream-text-published text)))))

(defun chat-agent--stream-publish (text)
  "Fold what is pending in TEXT in, and return (DELTA . ALL).
DELTA is what this publication adds, ALL everything arrived so far.  A
single pending piece becomes the delta without being copied."
  (let* ((pending (chat-agent-stream-text-pending text))
         (delta (cond ((null pending) "")
                      ((null (cdr pending)) (car pending))
                      (t (apply #'concat (nreverse pending))))))
    (setf (chat-agent-stream-text-pending text) nil
          (chat-agent-stream-text-pending-length text) 0)
    (unless (string-empty-p delta)
      (setf (chat-agent-stream-text-published text)
            (concat (chat-agent-stream-text-published text) delta)))
    (cons delta (chat-agent-stream-text-published text))))

(defun chat-agent--stream-all (text)
  "Return everything TEXT holds, publishing anything still pending."
  (cdr (chat-agent--stream-publish text)))

(defun chat-agent--dispatch-stream (run)
  "Dispatch RUN through the streaming transport."
  (chat-agent--dispatch-model run t))

(defun chat-agent--publish-model-delta (run type text-state piece)
  "Publish PIECE for RUN as TYPE using TEXT-STATE batching."
  (when (and (stringp piece) (not (string-empty-p piece))
             (chat-agent--stream-add text-state piece))
    (let ((published (chat-agent--stream-publish text-state)))
      (if (eq type 'stream-reasoning)
          (chat-agent--emit run type
                            :text (car published)
                            :reasoning (cdr published))
        (chat-agent--emit run type
                          :text (car published)
                          :content (cdr published))))))

(defun chat-agent--transient-model-error-p (message &optional class)
  "Return non-nil when MESSAGE (or its transport CLASS) is retryable.

CLASS is the transport's own classification when it has one
\(chat-stream-net); MESSAGE matching stays for the url.el transport and
for the historical curl exit codes in saved logs."
  (or (memq class '(dns connect tls mid-stream-close http-5xx))
      (and (stringp message)
           (string-match-p
            (concat
             "\\(?:exited abnormally with code "
             "\\(?:6\\|7\\|16\\|18\\|28\\|35\\|52\\|55\\|56\\|92\\)\\b"
             "\\|connection reset\\|connection refused\\|temporary failure"
             "\\|timed? out\\|closed mid-stream\\|stalled"
             "\\|connection broken\\|cannot resolve\\|cannot connect"
             "\\|tls negotiation\\)")
            (downcase message)))))

(defun chat-agent--transport-retry-delay (attempt)
  "Return the nonnegative retry delay for zero-based ATTEMPT."
  (let* ((delays (seq-filter
                  (lambda (delay) (and (numberp delay) (>= delay 0)))
                  chat-agent-model-transport-retry-delays))
         (delay (or (nth attempt delays) (car (last delays)) 0)))
    (float delay)))

(defun chat-agent--materialize-provider-result (run result)
  "Bind transient provider artifacts in RESULT to RUN and return a safe copy."
  (let ((parts (plist-get result :provider-parts)))
    (if (null parts)
        result
      (let* ((session (chat-agent-run-state-session run))
             (session-id (and session (chat-session-id session)))
             (run-id (chat-agent-run-state-run-id run))
             (content (or (plist-get result :content) ""))
             (provider-text (chat-content-provider-parts-text parts)))
        (unless (and session-id run-id)
          (error "Provider artifacts require durable session and run identity"))
        (unless (equal provider-text content)
          (error "Provider content parts disagree with response text"))
        (let ((safe (copy-tree result)))
          (cl-remf safe :provider-parts)
          (setq safe
                (plist-put
                 safe :content-parts
                 (chat-content-materialize-provider-parts
                  parts session-id run-id)))
          ;; Diagnostics already own the raw wire body.  Keeping another copy
          ;; here would place base64 output in durable run/session metadata.
          (plist-put safe :raw-response nil))))))

(defun chat-agent--accept-completed-model-result
    (run stream stream-content stream-reasoning payload request-id)
  "Persist and continue one completed model PAYLOAD for RUN."
  (condition-case err
      (let* ((incoming (plist-get payload :result))
             (result
              (chat-agent--materialize-provider-result run incoming)))
        ;; The restart copy drops the wire bodies.  The transcript message
        ;; still keeps them, which is what the exchange page reads.
        (setf (chat-agent-run-state-raw-request run)
              (plist-get incoming :raw-request)
              (chat-agent-run-state-raw-response run)
              (plist-get incoming :raw-response))
        (chat-context-budget-record-provider-usage
         (chat-agent-run-state-session run)
         (chat-agent-run-state-provider run)
         (chat-agent-run-state-model run)
         (or (plist-get payload :usage)
             (plist-get result :usage)))
        (chat-agent--set-phase run 'result-ready)
        (when stream
          (chat-agent--stream-all stream-content)
          (chat-agent--stream-all stream-reasoning)
          (chat-agent--emit
           run 'stream-result
           :content (plist-get result :content)
           :reasoning (plist-get result :reasoning)
           :native result))
        (unless (chat-agent-run-state-raw-request run)
          (setf (chat-agent-run-state-raw-request run)
                (plist-get result :raw-request)))
        (unless (chat-agent-run-state-raw-response run)
          (setf (chat-agent-run-state-raw-response run)
                (plist-get result :raw-response)))
        (if (chat-agent--durable-intervention-p run)
            (let* ((response-ref
                    (format "response-%s-%d"
                            (chat-agent-run-state-run-id run)
                            (chat-agent-run-state-step run)))
                   (_stored
                    (chat-run-intervention-persist-response
                     (chat-agent-run-state-session run)
                     (chat-agent-run-state-run-id run)
                     (chat-agent-run-state-step run)
                     response-ref request-id
                     (chat-agent-run-state-provider run)
                     (chat-agent-run-state-model run) result)))
              (setf (chat-agent-run-state-pending-response-ref run)
                    response-ref)
              (chat-agent--reach-intervention-boundary
               run 'response-ready
               'response-persisted-before-parse 'parse-response
               (lambda ()
                 (let ((rebuilt
                        (chat-run-intervention-response-result
                         (chat-agent-run-state-session run)
                         response-ref)))
                   (unless rebuilt
                     (error "Pending Agent response is missing: %s"
                            response-ref))
                   (setq rebuilt
                         (plist-put
                          (plist-put rebuilt :raw-request
                                     (chat-agent-run-state-raw-request run))
                          :raw-response
                          (chat-agent-run-state-raw-response run)))
                   (chat-agent--handle-result run rebuilt)))
               :response-ref response-ref))
          (chat-agent--handle-result run result)))
    (error
     (let ((message (error-message-string err)))
       (chat-agent--emit run 'error :message message)
       (chat-agent--finish run 'error message)))))

(cl-defun chat-agent--dispatch-model (run stream &optional retry-attempt)
  "Dispatch RUN through the unified model runtime using STREAM when non-nil.
RETRY-ATTEMPT counts transport retries for this one model turn."
  (when-let ((blocker (chat-agent--requirement-blocker run)))
    (chat-agent--block-for-requirement run blocker)
    (cl-return-from chat-agent--dispatch-model nil))
  (let* ((options (plist-put (chat-agent--options-for-turn run) :stream stream))
         (timeout (plist-get options :timeout))
         (content (chat-agent--stream-text-create))
         (reasoning (chat-agent--stream-text-create))
         (received-payload nil)
         (request-id nil)
         (attempt (or retry-attempt 0))
         (tool-overhead
          (chat-context-budget-measure-tool-schemas
           (plist-get options :tools)))
         (request-messages
          (prog1 (chat-agent--request-messages run tool-overhead)
            (chat-log-timing-mark "budget"))))
    (setf (chat-agent-run-state-handle run) nil)
    (chat-agent--set-phase
     run 'model-request
     (and (numberp timeout) (> timeout 0)
          (<= (* 1000 timeout)
              chat-requirement-safe-checkpoint-max-horizon-ms)
          (+ (round (* 1000 (float-time))) (round (* 1000 timeout))))
     (and (numberp timeout) (> timeout 0)
          (<= (* 1000 timeout)
              chat-requirement-safe-checkpoint-max-horizon-ms)
          'model-timeout))
    (let ((request-handle
           (chat-model-request-events
            (chat-agent-run-state-provider run)
            request-messages
            (lambda (event)
        (unless (chat-agent-run-state-cancelled run)
          (let ((payload (chat-model-event-payload event)))
            (pcase (chat-model-event-type event)
              ('started
               (setq request-id (chat-model-event-request-id event))
               (chat-agent--emit
                run 'model-request-started
                :provider (chat-model-event-provider event)
                :model (chat-model-event-model event)
                :request-id (chat-model-event-request-id event)
                :snapshot-id
                (when-let* ((snapshot
                             (chat-agent-run-state-capability-snapshot run)))
                  (chat-run-capability-snapshot-id snapshot))))
              ('text-delta
               (setq received-payload t)
               (when stream
                 (chat-agent--publish-model-delta
                  run 'stream-chunk content (plist-get payload :delta))))
              ('reasoning-delta
               (setq received-payload t)
               (when stream
                 (chat-agent--publish-model-delta
                  run 'stream-reasoning reasoning
                  (plist-get payload :delta))))
              ('tool-call-delta
               (setq received-payload t)
               (chat-agent--emit run 'model-tool-call-delta
                                 :delta payload))
              ('usage
               (setq received-payload t)
               (chat-agent--emit run 'model-usage :usage payload))
              ('completed
               (chat-agent--accept-completed-model-result
                run stream content reasoning payload request-id))
              ('error
               (let ((message (plist-get payload :message))
                     (class (plist-get payload :class)))
                 (cond
                  ((and (not received-payload)
                        chat-agent-overflow-recovery
                        (chat-context-overflow-error-p message)
                        (not (chat-agent-overflow-recovered-p run)))
                   ;; The request was inside our estimate but not inside the
                   ;; model's window, and nothing was executed.  Compaction is
                   ;; local state, so it is still available: make the request
                   ;; small enough and send it once more.
                   (chat-agent--mark-overflow-recovered run)
                   (chat-agent--emit
                    run 'model-retry
                    :attempt (1+ attempt)
                    :reason 'context-overflow
                    :message (truncate-string-to-width message 256 nil nil t))
                   (chat-agent-recover-context-overflow
                    run
                    (lambda ()
                      (unless (or (chat-agent-run-state-cancelled run)
                                  (chat-agent-run-state-done run))
                        (chat-agent--dispatch-model run stream (1+ attempt))))
                    (lambda (why)
                      (unless (or (chat-agent-run-state-cancelled run)
                                  (chat-agent-run-state-done run))
                        (chat-agent--finish
                         run 'error
                         (format "%s (%s)" message why))))))
                  ((and (not received-payload)
                        (< attempt chat-agent-model-transport-retries)
                        (chat-agent--transient-model-error-p message class))
                   (let* ((retry (1+ attempt))
                          (delay (chat-agent--transport-retry-delay attempt)))
                     (chat-agent--set-phase
                      run 'retry-wait
                      (+ (round (* 1000 (float-time)))
                         (round (* 1000 delay)))
                      'retry-delay)
                     (chat-agent--emit
                      run 'model-retry :attempt retry
                      :delay-seconds delay
                      :message (truncate-string-to-width
                                message 256 nil nil t))
                     (setf
                      (chat-agent-run-state-handle run)
                      (run-at-time
                       delay nil
                       (lambda ()
                         (unless (or (chat-agent-run-state-cancelled run)
                                     (chat-agent-run-state-done run))
                           (chat-agent--dispatch-model
                            run stream retry)))))))
                  ((and received-payload
                        (< (chat-agent-run-state-stream-resume-attempts run)
                           chat-agent-model-stream-resume-retries)
                        (chat-agent--transient-model-error-p message class))
                   ;; The turn already streamed partial content, so the
                   ;; no-payload retry above no longer applies.  Re-send
                   ;; the turn from scratch instead: nothing was recorded
                   ;; and tools only run after a turn completes, so the
                   ;; only cost of the second attempt is its tokens.
                   (setf (chat-agent-run-state-stream-resume-attempts run)
                         (1+ (chat-agent-run-state-stream-resume-attempts
                              run)))
                   (let ((delay (chat-agent--transport-retry-delay
                                 (chat-agent-run-state-stream-resume-attempts
                                  run))))
                     (chat-agent--set-phase
                      run 'retry-wait
                      (+ (round (* 1000 (float-time)))
                         (round (* 1000 delay)))
                      'retry-delay)
                     (chat-agent--emit
                      run 'model-retry
                      :attempt (chat-agent-run-state-stream-resume-attempts
                                run)
                      :resume t
                      :delay-seconds delay
                      :message (truncate-string-to-width
                                message 256 nil nil t))
                     (setf
                      (chat-agent-run-state-handle run)
                      (run-at-time
                       delay nil
                       (lambda ()
                         (unless (or (chat-agent-run-state-cancelled run)
                                     (chat-agent-run-state-done run))
                           (chat-agent--dispatch-model
                            run stream attempt)))))))
                  (t
                   (chat-agent--emit run 'error :message message)
                   (chat-agent--finish run 'error message)))))))))
            options)))
      ;; A synchronous error callback may already have installed a retry timer.
      (when (and (null (chat-agent-run-state-handle run))
                 (not (chat-agent-run-state-done run)))
        (setf (chat-agent-run-state-handle run) request-handle)))))

(defun chat-agent--collect-tool-calls (result content)
  "Return tool calls from native RESULT or MDP CONTENT."
  (let ((native (plist-get result :tool-calls)))
    (chat-agent-ensure-tool-call-ids
     (cond
      ((and native (listp native) native) native)
      (t (chat-tool-caller-parse content))))))

(defun chat-agent--append-message (run message)
  "Append MESSAGE to RUN transcript."
  (setf (chat-agent-run-state-messages run)
        (append (chat-agent-run-state-messages run) (list message)))
  (chat-agent--emit run 'message-appended :message message))

(defun chat-agent--turn-number (run)
  "Return which turn of the session RUN belongs to.

Counted from the user messages on the session, so it is the session's
numbering rather than a counter of the loop's own that would restart with
every run.  Settled on first use and kept: incorporation adds a user message
while the run is going, and counting again afterwards would file the rest
of this turn under the next one."
  (or (chat-agent-run-state-turn run)
      (setf (chat-agent-run-state-turn run)
            (let ((session (chat-agent-run-state-session run)))
              (if session
                  (max 1 (seq-count (lambda (message)
                                      (eq (chat-message-role message) :user))
                                    (chat-session-messages session)))
                1)))))

(defun chat-agent--make-assistant-message
    (run content calls raw-request raw-response &optional continues content-parts)
  "Build the assistant transcript message for RUN.

CONTINUES marks a tool-free reply that cannot settle the run yet.

Stamped where it is made.  Nothing stamped these before -- the stamping
API existed and only tests called it -- so a multi-round run reached disk
as a flat list of messages and the display had to infer turns and steps
from roles, which cannot tell an intermediate step from a final answer."
  (chat-transcript-stamp
   (make-chat-message
    :id (chat-session-new-message-id
         (format "assistant-step-%d" (chat-agent-run-state-step run)))
    :role :assistant
    :content content
    :content-parts
    (when content-parts
      (chat-content-parts-reconcile-text content-parts content))
    :tool-calls calls
    :raw-request raw-request
    :raw-response raw-response
    :timestamp (current-time))
   :turn (chat-agent--turn-number run)
   :step (chat-agent-run-state-step run)
   ;; Tool calls or an open completion barrier mean the run continues, so
   ;; this is a step and not the answer.
   :category (if (or calls continues) 'ai-progress 'ai-final)
   :work (and (or calls continues) 'message)))

(defun chat-agent--make-tool-message
    (run call result-text &optional content-parts)
  "Build a :tool transcript message for CALL, RESULT-TEXT and CONTENT-PARTS."
  (let* ((id (chat-agent-tool-call-id call))
         (name (plist-get call :name))
         (source (string-trim-right (or result-text "")))
         (bounded (chat-tool-caller-truncate-result source))
         (format-name
          (and (stringp result-text)
               (<= (length source) chat-tool-caller-result-max-chars)
               (get-text-property
                0 'chat-tool-result-format result-text))))
    (chat-transcript-stamp
     (make-chat-message
      :id (chat-session-new-message-id (format "tool-%s" id))
      :role :tool
      :content bounded
      :content-parts
      (chat-content-parts-with-text content-parts bounded)
      :timestamp (current-time)
      :metadata (append (list :tool-call-id id :name name)
                        (when format-name
                          (list :content-format format-name))))
     :turn (chat-agent--turn-number run)
     :step (chat-agent-run-state-step run)
     :category 'ai-progress
     :work 'tool-result)))

(defun chat-agent--resource-conflict-p (left right)
  "Return non-nil when resource accesses LEFT and RIGHT conflict."
  (or (plist-get left :exclusive)
      (plist-get right :exclusive)
      (and (equal (plist-get left :resource)
                  (plist-get right :resource))
           (or (eq (plist-get left :mode) 'write)
               (eq (plist-get right :mode) 'write)))))

(defun chat-agent--accesses-conflict-p (left right)
  "Return non-nil when access lists LEFT and RIGHT conflict."
  (seq-some
   (lambda (a)
     (seq-some (lambda (b) (chat-agent--resource-conflict-p a b))
               right))
   left))

(defun chat-agent--tool-execution-context (run)
  "Return the immutable execution context passed to tools for RUN."
  (list
   :session-id
   (and (chat-agent-run-state-session run)
        (chat-session-id (chat-agent-run-state-session run)))
   :turn-id (chat-agent-run-state-turn run)
   :task-id (chat-agent-run-state-task-id run)
   :run-id (chat-agent-run-state-run-id run)
   :run-revision (chat-agent-run-state-step run)
   :provider (chat-agent-run-state-provider run)
   :model (chat-agent-run-state-model run)
   :project-root (chat-agent-run-state-project-root run)
   :connection-profile
   (copy-tree (chat-agent-run-state-connection-profile run))
   :request-options (chat-agent--options-for-turn run)
   :kernel-tool-definitions (vector chat-agent--run-stage-control-tool)
   :capability-snapshot (chat-agent-run-state-capability-snapshot run)
   :capability-snapshot-id
   (when-let* ((snapshot (chat-agent-run-state-capability-snapshot run)))
     (chat-run-capability-snapshot-id snapshot))
   :read-set (chat-agent-run-state-read-set run)))

(defun chat-agent--inspect-tool-call (run call &optional preflight)
  "Inspect CALL in RUN's frozen route.
When PREFLIGHT is non-nil, reject live capability drift as well."
  (let ((context (chat-agent--tool-execution-context run))
        (execution-session (chat-agent-run-execution-session run))
        (state-session (chat-agent-run-state-session run)))
    (if preflight
        (chat-tool-caller-preflight-call
         call execution-session context state-session)
      (chat-tool-caller-inspect-call
       call context execution-session state-session))))

(defun chat-agent--execute-calls-async
    (run calls observer callback &optional continuation)
  "Schedule CALLS for RUN and invoke CALLBACK with ordered results.
Only asynchronous, non-conflicting calls overlap. Writes and calls that
need approval carry exclusive accesses and therefore remain serialized."
  (chat-agent--set-phase run 'tool-batch)
  (let* ((count (length calls))
         (batch-id (or (plist-get continuation :batch-id)
                       (format "%s:%d" (chat-agent-run-state-run-id run)
                               (chat-agent-run-state-step run))))
         (durable-batch (chat-agent--durable-intervention-p run))
         (results (vconcat (or (plist-get continuation :tool-results)
                               (make-list count nil))))
         (content-parts
          (vconcat (or (plist-get continuation :tool-content-parts)
                       (make-list count nil))))
         (refusals (vconcat (or (plist-get continuation :tool-refusals)
                                (make-list count nil))))
         ;; Whether the call succeeded is a fact about the run; the refusal
         ;; class is a fact about why the runtime declined.  The display, the
         ;; failure ledger and the checkpoint guards read the first; only
         ;; stagnation reads the second.
         (failures (vconcat (or (plist-get continuation :tool-failures)
                                (make-list count nil))))
         (progresses (make-vector count 'untracked))
         (pending-calls (plist-get continuation :pending-calls))
         (pending-ids (mapcar #'chat-agent-tool-call-id pending-calls))
         (pending (cl-loop for call in calls
                           for index from 0
                           when (or (null continuation)
                                    (member (chat-agent-tool-call-id call)
                                            pending-ids))
                           collect (cons index call)))
         (running (make-hash-table :test 'eql))
         (finished (- count (length pending)))
         (cancelled nil)
         (pumping nil)
         (boundary-required nil)
         (wave 0)
         (reported nil)
         (blocked nil)
         (report-fn nil)
         (conflict-fn nil)
         (complete-fn nil)
         (launch-fn nil)
         (pump-fn nil))
    (when (and durable-batch (null continuation))
      (chat-run-intervention-plan-tool-batch
       (chat-agent-run-state-session run)
       (chat-agent-run-state-run-id run)
       batch-id
       (chat-agent-run-state-pending-response-ref run)
       (chat-agent-run-state-step run)
       (mapcar
        (lambda (call)
          (let ((inspection (chat-agent--inspect-tool-call run call)))
            (list :call call
                  :idempotency
                  (chat-tool-caller-inspection-idempotency inspection))))
        calls)))
    (chat-agent--emit run 'tool-batch-start :count count)
    (setq
     report-fn
     (lambda ()
       (unless reported
         (setq reported t)
         (chat-agent--set-phase run 'result-ready)
         (chat-agent--emit run 'tool-batch-end
                           :count finished
                           :cancelled cancelled
                           :blocked (and blocked t)
                           :blocker-id
                           (and blocked
                                (chat-requirement-intake-id blocked)))
         (funcall callback
                  (list :results (append results nil)
                        :content-parts (append content-parts nil)
                        :tool-refusals (append refusals nil)
                        :tool-failures (append failures nil)
                        :progresses (append progresses nil)
                        :cancelled cancelled
                        :blocked blocked))))
     conflict-fn
     (lambda (accesses)
       (let (conflict)
         (maphash
          (lambda (_index job)
            (when (chat-agent--accesses-conflict-p
                   accesses (plist-get job :accesses))
              (setq conflict t)))
          running)
         conflict))
     complete-fn
     (lambda (index call result &optional refusal reported-error retry-refused)
       (let* ((completed-job (gethash index running))
              ;; `failed' is the display and failure-ledger outcome: it covers a
              ;; refusal and an execution outcome alike.  Only `refusal' counts
              ;; toward stagnation, and it is structured, never matched from
              ;; result text.
              (failed (or refusal reported-error
                          (chat-agent--result-failed-p result))))
         (unless (or failed
                     (null (chat-agent-run-state-session run)))
           (condition-case err
               (aset progresses index
                     (chat-checkpoint-tool-change-status
                      (chat-agent-run-state-session run)
                      (chat-agent-run-state-turn run)
                      call))
             (error
              (setq refusal (chat-agent--refusal
                             'boundary 'progress-observation)
                    result
                    (format "Tool progress observation failed: %s"
                            (error-message-string err))))))
         (unless (or failed
                     (null (chat-agent-run-state-session run)))
           (condition-case err
               (chat-checkpoint-complete-tool
                (chat-agent-run-state-session run)
                (chat-agent-run-state-turn run)
                call)
             (error
              (setq refusal (chat-agent--refusal
                             'boundary 'checkpoint-ownership)
                    result
                    (format "Tool changed files but checkpoint ownership failed: %s"
                            (error-message-string err))))))
         (unless (aref results index)
           (when (chat-content-tool-output-p result)
             (setq result (chat-content-tool-output-validate result))
             (aset content-parts index
                   (chat-content-tool-output-parts result))
             (setq result (chat-content-tool-output-text result)))
           (aset results index result)
           (aset refusals index refusal)
           (aset failures index (and failed t))
           (remhash index running)
           (cl-incf finished)
           (unless failed
             (chat-agent--synchronize-execution-session run))
           (unless failed
             (chat-agent--request-tool-capability-refresh run call))
           (when (and (not failed)
                      (chat-agent-run-state-session run)
                      (fboundp 'chat-code-session-project-root)
                      (fboundp 'chat-repo-map-update-tool-call))
             (when-let* ((root
                          (chat-code-session-project-root
                           (chat-agent-run-state-session run))))
               (chat-repo-map-update-tool-call root call)))
           (let* ((raw-result result)
                  (lifecycle
                   (chat-agent--publish-tool-event run 'post-tool call result))
                  (evidence-id
                   (and (not failed)
                        (chat-agent-run-state-session run)
                        (chat-agent-run-state-task-id run)
                        (chat-event-id (car lifecycle)))))
             (when evidence-id
               (aset results index
                     (chat-agent--result-with-evidence-id result evidence-id)))
             (when durable-batch
               (chat-run-intervention-finish-tool-call
                (chat-agent-run-state-session run)
                (chat-agent-run-state-run-id run)
                batch-id
                (chat-agent-tool-call-id call)
                (if failed 'failed 'succeeded)
                (aref results index)
                :execution-id
                (when-let* ((handle (plist-get completed-job :handle)))
                  (chat-tool-caller-handle-execution-id handle))
                :content-parts (aref content-parts index)))
             (when (and failed (not retry-refused))
               (let ((tool (or (plist-get completed-job :tool)
                               (chat-tool-caller-call-tool call)))
                     (accesses
                      (or (plist-get completed-job :accesses)
                          (chat-tool-caller--preparation-failure-accesses call)))
                     (snapshot (chat-agent-run-state-capability-snapshot run)))
                 (chat-agent-failure-record
                  (chat-agent--failure-state run)
                  call tool accesses raw-result
                  (chat-event-id (car lifecycle))
                  (and snapshot (chat-run-capability-snapshot-id snapshot))))))
           (chat-agent--hook-all
            'chat-plugin-after-tool-call-functions run call result)
           (setq boundary-required t)))
       (cond
        ((or cancelled (chat-agent-run-state-cancelled run))
         (setq cancelled t)
         (funcall report-fn))
        ((not pumping)
         (funcall pump-fn))))
     launch-fn
     (lambda (entry initial-inspection)
       (let* ((index (car entry))
              (initial-call (plist-get initial-inspection :call))
              (display-index (1+ index))
              (lifecycle (chat-agent--publish-tool-event
                          run 'pre-tool initial-call))
              (lifecycle-event (car lifecycle))
              (lifecycle-outcome (cdr lifecycle))
              (effective-inspection
               (chat-agent--inspect-tool-call
                run (chat-event-subject lifecycle-event) t))
              (preparation-error (plist-get effective-inspection :error))
              (prepared-tool (plist-get effective-inspection :tool))
              (call (plist-get effective-inspection :call))
              (accesses (plist-get effective-inspection :accesses))
              blocked
              (snapshot (chat-agent-run-state-capability-snapshot run))
              (idempotency
               (chat-tool-caller-inspection-idempotency effective-inspection))
              retry-refusal
              plan-mode-refusal)
         (puthash index (list :call call :tool prepared-tool
                              :accesses accesses :handle nil
                              :idempotency idempotency)
                  running)
         (cond
          ((not (chat-event-allowed-p lifecycle-outcome))
           (let ((text (or (plist-get lifecycle-outcome :reason)
                           "Tool execution was blocked by runtime policy")))
             (funcall complete-fn index call text
                      (chat-agent--refusal
                       'authorization 'runtime-policy text)
                      t)))
          (preparation-error
           (let* ((text (plist-get effective-inspection :error-text))
                  (refusal
                   (chat-tool-caller--error-type-refusal
                    (plist-get effective-inspection :error-type) text)))
             (funcall observer
                      (list :type 'tool-error
                            :tool (plist-get call :name)
                            :index display-index
                            :call-id (chat-agent-tool-call-id call)
                            :error-type
                            (plist-get effective-inspection :error-type)
                            :refusal refusal
                            :result-summary
                            (chat-tool-caller--compact-text text)))
             (funcall complete-fn index call text refusal t)))
          ((and (listp
                 (setq blocked
                       (chat-agent--hook-until
                        'chat-plugin-before-tool-call-functions
                        run call)))
                (plist-get blocked :block))
           (let ((text (or (plist-get blocked :reason)
                           "Tool execution was blocked")))
             (funcall complete-fn index call text
                      (chat-agent--refusal
                       'authorization 'plugin-block text)
                      t)))
          ((setq retry-refusal
                 (chat-agent-failure-check-retry
                  (chat-agent--failure-state run)
                  call prepared-tool accesses
                  (and snapshot
                       (chat-run-capability-snapshot-id snapshot))))
           (chat-agent--publish-retry-refusal run call retry-refusal)
           (when-let ((hint (plist-get retry-refusal :recovery-hint)))
             (setf (chat-agent-progress-state-reminder
                    (chat-agent-run-state-progress-state run))
                   (concat "[unchanged retry recovery required]\n" hint)))
           (let ((text (plist-get retry-refusal :text)))
             (funcall complete-fn index call text
                      (chat-agent--refusal
                       'authorization 'unchanged-retry text)
                      t t)))
          ((setq plan-mode-refusal
                 (chat-plan-mode-check-call
                  (chat-agent-run-state-session run) call))
           (funcall complete-fn index call plan-mode-refusal
                    (chat-agent--refusal
                     'authorization 'plan-mode plan-mode-refusal)
                    t))
          (t
           (condition-case err
               (progn
                 (when durable-batch
                   (chat-run-intervention-start-tool-call
                    (chat-agent-run-state-session run)
                    (chat-agent-run-state-run-id run)
                    batch-id
                    (chat-agent-tool-call-id call)
                    idempotency))
                 (when (chat-agent-run-state-session run)
                   (chat-checkpoint-before-tool
                    (chat-agent-run-state-session run)
                    (chat-agent-run-state-turn run)
                    call))
                 (let ((handle
                        (chat-tool-caller-execute-async
                         call
                         (chat-agent-run-execution-session run)
                         (lambda (event)
                           (unless (chat-agent-run-state-done run)
                             (let ((indexed (copy-tree event)))
                               (setq indexed
                                     (plist-put indexed :index display-index))
                               (setq indexed
                                     (plist-put indexed :call-id
                                                (chat-agent-tool-call-id call)))
                               ;; The refusing layer reports the class with the
                               ;; call it refused; the completion callback then
                               ;; reads it instead of classifying result text.
                               (when-let ((refusal
                                           (plist-get event :refusal)))
                                 (aset refusals index refusal))
                               (funcall observer indexed))))
                         (lambda (result)
                           (unless (chat-agent-run-state-done run)
                             (funcall complete-fn
                                      index call result
                                      (aref refusals index))))
                         (lambda (result)
                           (unless (chat-agent-run-state-done run)
                             (funcall complete-fn
                                      index call result
                                      (aref refusals index) t)))
                         (chat-agent--tool-execution-context run)
                         (chat-agent-run-state-session run))))
                   (when-let* ((job (gethash index running)))
                     (puthash index (plist-put job :handle handle) running))
                   (when-let* ((execution-id
                                (and durable-batch
                                     (chat-tool-caller-handle-execution-id
                                      handle))))
                     (chat-run-intervention-attach-tool-execution
                      (chat-agent-run-state-session run)
                      (chat-agent-run-state-run-id run)
                      batch-id
                      (chat-agent-tool-call-id call)
                      execution-id))))
             (error
              (funcall complete-fn index call
                       (format "Tool checkpoint failed: %s"
                               (error-message-string err))
                       (chat-agent--refusal
                        'boundary 'checkpoint-capture
                        (error-message-string err))
                       t)))))))
     pump-fn
     (lambda ()
       (unless (or reported cancelled)
         (cond
          ((and boundary-required (zerop (hash-table-count running)))
           (setq boundary-required nil)
           (cl-incf wave)
           (chat-agent--reach-intervention-boundary
            run 'tool-batch 'tool-wave-complete 'continue-tool-batch
            pump-fn
            :response-ref (chat-agent-run-state-pending-response-ref run)
            :tool-batch-id
            batch-id
            :boundary-id
            (format "%s:%d:tool-wave-complete:%d"
                    (chat-agent-run-state-run-id run)
                    (chat-agent-run-state-step run) wave)))
          ((zerop (hash-table-count running))
           (setq pumping t)
           (unwind-protect
               (let ((blocker (or blocked
                                  (chat-agent--requirement-blocker run)))
                     launched)
                 (when blocker
                   (setq blocked blocker
                         pending nil))
                 (unless blocked
                   (while
                       (and (not boundary-required)
                            (progn
                              (setq launched nil)
                              (let ((rest pending))
                                (while (and rest (not launched))
                                  (let* ((entry (car rest))
                                         (inspection
                                          (chat-agent--inspect-tool-call
                                           run (cdr entry)))
                                         (accesses
                                          (plist-get inspection :accesses)))
                                    (if (funcall conflict-fn accesses)
                                        (setq rest (cdr rest))
                                      (setq pending (delq entry pending)
                                            launched t)
                                      (funcall launch-fn entry inspection))))
                                launched)))))
                 (when (and (not boundary-required)
                            (zerop (hash-table-count running))
                            (or blocked
                                (and (null pending) (= finished count))))
                   (funcall report-fn)))
             (setq pumping nil))
           (when (and boundary-required
                      (zerop (hash-table-count running))
                      (not reported) (not cancelled))
             (funcall pump-fn)))))))
    (chat-agent-add-cancel-function
     run
     (lambda (_run)
       (setq cancelled t
             pending nil)
       (let (uncancelled)
         (maphash
          (lambda (_index job)
            (let ((outcome
                   (chat-tool-caller-cancel-handle
                    (plist-get job :handle))))
              (unless (memq (plist-get outcome :status)
                            '(cancelled already-terminal))
                (push (chat-agent-tool-call-id (plist-get job :call))
                      uncancelled))))
          running)
         (let* ((session (chat-agent-run-state-session run))
                (record
                 (and session
                      (chat-run-intervention-current
                       session (chat-agent-run-state-run-id run)))))
           (unless (or (chat-agent-run-state-done run)
                       (and record
                            (eq 'stopping
                                (chat-run-intervention-state record))))
             (funcall report-fn)))
         (and uncancelled
              (list :uncancelled-call-ids (nreverse uncancelled))))))
    (if (zerop count)
        (funcall report-fn)
      (funcall pump-fn))))

(defun chat-agent--progress-refusal-key (call refusal)
  "Return the counting key for refused CALL and its structural REFUSAL.

The key is the tool plus the refusal class, never the arguments: a boundary that
refuses one path refuses every path, and counting exact calls is what let a
refused tool be retried with a new directory until the run looped."
  (format "%s:%s"
          (or (plist-get call :name) "tool")
          (or (plist-get refusal :class) "unknown")))

(defun chat-agent--progress-tool-kind (call refusal change-status)
  "Return semantic progress kind for CALL, REFUSAL and CHANGE-STATUS."
  (let ((name (or (plist-get call :name) "")))
    (cond
     (refusal 'refusal)
     ((or (equal name chat-agent--run-stage-control-name)
          (string-match-p
           "\\`\\(?:programming_plan_\\|goal_\\|work_note_\\|todo_\\)"
           name))
      'neutral)
     ((string-prefix-p "programming_verification_" name)
      'progress)
     ((eq change-status 'changed)
      'progress)
     ((eq change-status 'unchanged)
      'inspection)
     ((seq-some (lambda (access)
                  (eq (plist-get access :mode) 'write))
                (chat-tool-caller-call-resource-accesses call))
      'progress)
     (t 'inspection))))

(defun chat-agent--progress-inspection-key (call)
  "Return a bounded semantic inspection key for CALL."
  (let ((resources
         (sort
          (delete-dups
           (mapcar
            (lambda (access) (format "%s" (plist-get access :resource)))
            (chat-tool-caller-call-resource-accesses call)))
          #'string<)))
    (secure-hash
     'sha256
     (concat (or (plist-get call :name) "unknown") "\0"
             (string-join resources "\0")))))

(defun chat-agent--result-failed-p (result)
  "Return non-nil when RESULT reports a failed tool observation.

This is the display and failure-ledger outcome, and it deliberately covers an
execution outcome as well as a refusal.  Stagnation counting never reads it: it
uses the structured refusal record the refusing layer produced (Spec 029)."
  (or (and (stringp result)
           (string-match-p "\\`\\(?:Error\\|Denied\\)\\b" result))
      (and (listp result)
           (memq (plist-get result :status) '(error failed denied)))))

(defun chat-agent--refusal (class reason &optional text)
  "Return a structured refusal of CLASS with REASON and bounded TEXT.

The class set and its validation live with the tool caller, which is the layer
that refuses; the Agent loop only names a refusal it made itself."
  (chat-tool-caller--refusal class reason text))

(defun chat-agent--observe-progress
    (run calls results refusals failures progresses)
  "Update RUN progress from ordered tool observations.

REFUSALS carries one structured refusal record per call, or nil when the runtime
did not refuse it, and only that reaches a stagnation threshold.  FAILURES
carries whether the call succeeded at all, which is what the failure ledger
records: an execution outcome advances no stagnation count but is still a
failure the loop may not repeat unchanged."
  (let ((state (chat-agent-run-state-progress-state run)))
    (while calls
      (let* ((call (car calls))
             (refusal (car refusals))
             (kind (chat-agent--progress-tool-kind
                    call refusal (car progresses)))
             (event
              (chat-agent-progress-observe
               state kind
               (pcase kind
                 ('refusal (chat-agent--progress-refusal-key call refusal))
                 ('inspection (chat-agent--progress-inspection-key call))
                 (_ nil))
               (and refusal (plist-get refusal :text)))))
        (when event
          (chat-agent--emit
           run (plist-get event :event)
           :inspection-count (plist-get event :inspection-count)
           :repeat-count (plist-get event :repeat-count)
           :warning-count (plist-get event :warning-count)
           :refusal-count (plist-get event :refusal-count)
           :refusal-class (plist-get event :refusal-class)
           :tool (plist-get event :tool)
           :reason (plist-get event :reason)))
        (chat-agent-failure-observe
         (chat-agent--failure-state run)
         (cond (refusal 'refusal)
               ((car failures) 'execution-failure)
               (t kind)))
        (setq calls (cdr calls)
              results (cdr results)
              refusals (cdr refusals)
              failures (cdr failures)
              progresses (cdr progresses))))
    state))
(cl-defun chat-agent--complete-result (run result processed truncated)
  "Commit PROCESSED transport RESULT for RUN.
TRUNCATED is non-nil when tool calls were refused for length."
  (when (plist-get processed :cancelled)
    (chat-agent--finish run 'cancelled nil)
    (cl-return-from chat-agent--complete-result nil))
  (when truncated
    (let ((calls (plist-get processed :tool-calls)))
      (chat-agent--emit run 'truncated :count (length calls))
      (dolist (call calls)
        (chat-agent--emit run 'tool-event
                          :event (list :type 'tool-error
                                       :tool (plist-get call :name)
                                       :result-summary
                                       chat-agent-truncated-tool-result-text)))))
  (when (and (null (plist-get processed :tool-calls))
             (fboundp 'chat-code-verify-latest-for-session)
             (fboundp 'chat-code-verify-summary))
    (when-let* ((session-id (chat-agent--event-session-id run))
                (verification
                 (chat-code-verify-latest-for-session
                  session-id (chat-agent--turn-number run))))
      (setq processed
            (plist-put
             processed :content
             (concat
              (string-trim-right (or (plist-get processed :content) ""))
              "\n\n"
              (chat-code-verify-summary verification))))))
  (chat-agent--append-message
   run
   ;; Reasoning rides on the step that produced it, so it is on the record
   ;; and foldable without ever becoming a message the next request would
   ;; send back.  The transport had it all along and it was discarded here.
   (chat-transcript-set-reasoning
    (chat-agent--make-assistant-message
     run
     (plist-get processed :content)
     (plist-get processed :tool-calls)
     (or (plist-get result :raw-request)
         (chat-agent-run-state-raw-request run))
     (or (plist-get result :raw-response)
         (chat-agent-run-state-raw-response run))
     (and (null (plist-get processed :tool-calls))
          (let ((plan (chat-agent--applicable-open-work-plan run)))
            (and plan (eq (chat-work-plan-status plan) 'active))))
     (plist-get result :content-parts))
    (plist-get result :reasoning)))
  (let ((calls (plist-get processed :tool-calls))
        (results (plist-get processed :tool-results))
        (content-parts (plist-get processed :tool-content-parts))
        (refusals (or (plist-get processed :tool-refusals)
                      (make-list
                       (length (plist-get processed :tool-calls)) nil)))
        (failures (or (plist-get processed :tool-failures)
                      (make-list
                       (length (plist-get processed :tool-calls)) nil)))
        (progresses (or (plist-get processed :tool-progresses)
                        (make-list
                         (length (plist-get processed :tool-calls))
                         'untracked))))
    (chat-agent--observe-progress
     run calls results refusals failures progresses)
    (while (and calls results)
      (chat-agent--append-message
       run
       (chat-agent--make-tool-message
        run (car calls) (car results) (car content-parts)))
      (setq calls (cdr calls)
            results (cdr results)
            content-parts (cdr content-parts))))
  (setf (chat-agent-run-state-content run) (plist-get processed :content)
        (chat-agent-run-state-tool-calls run)
        (append (chat-agent-run-state-tool-calls run)
                (plist-get processed :tool-calls))
        (chat-agent-run-state-tool-results run)
        (append (chat-agent-run-state-tool-results run)
                (plist-get processed :tool-results))
        (chat-agent-run-state-tool-events run)
        (append (chat-agent-run-state-tool-events run)
                (plist-get processed :tool-events)))
  (when-let* ((response-ref
               (chat-agent-run-state-pending-response-ref run))
              (session (chat-agent-run-state-session run)))
    (chat-run-intervention-clear-response session response-ref)
    (setf (chat-agent-run-state-pending-response-ref run) nil))
  (chat-agent--emit run 'response :processed processed)
  (chat-agent--close-turn run 'completed)
  (chat-agent--hook-all 'chat-plugin-post-turn-functions run processed)
  (chat-agent--prepare-next-turn run processed)
  (cond
   ((chat-agent-run-state-done run)
    nil)
   ((or (chat-agent-failure-state-stop-reason
         (chat-agent--failure-state run))
        (chat-agent-progress-state-stop-reason
         (chat-agent-run-state-progress-state run)))
    (chat-agent--finish
     run 'error
     (or (chat-agent-failure-state-stop-reason
          (chat-agent--failure-state run))
         (chat-agent-progress-state-stop-reason
          (chat-agent-run-state-progress-state run)))))
   ((chat-agent--forced-stop-p run processed)
    (chat-agent--finish run 'completed nil))
   ((chat-agent-run-state-incorporation-queue run)
    (chat-agent--turn run))
   ((chat-agent--default-stop-p processed)
    (let ((queued (chat-agent--queue-order
                   run
                   (chat-agent-run-state-followup-queue run))))
      (setf (chat-agent-run-state-followup-queue run) nil)
      (if queued
          (progn
            (setf (chat-agent-run-state-messages run)
                  (append (chat-agent-run-state-messages run) queued))
            (chat-agent--emit run 'followup :message (car queued))
            (chat-agent--turn run))
        (if (chat-agent--queue-followup run processed)
            (chat-agent--turn run)
          (chat-agent--finish-or-finalize-work-plan run)))))
   (t
    (chat-agent--queue-followup run processed)
    (chat-agent--turn run))))

(defun chat-agent--run-stage-control-call-p (call)
  "Return non-nil when CALL targets the kernel Run Stage control."
  (equal (plist-get call :name) chat-agent--run-stage-control-name))

(defun chat-agent--run-stage-control-error (run message)
  "Stop RUN with a precise Run Stage control error MESSAGE."
  (chat-agent--emit run 'run-stage-invalid :message message)
  (chat-agent--finish run 'error message)
  t)

(defun chat-agent--handle-run-stage-control (run result content calls)
  "Handle a kernel Run Stage control in CALLS, returning non-nil when owned."
  (let ((controls (seq-filter #'chat-agent--run-stage-control-call-p calls)))
    (when controls
      (cond
       ((or (/= (length calls) 1)
            (/= (length controls) 1)
            (not (string-blank-p content)))
        (chat-agent--run-stage-control-error
         run "run_stage_set must be the only content and tool call in its Model Response"))
       (t
        (let* ((call (car controls))
               (arguments (plist-get call :arguments))
               (keys (and (listp arguments) (mapcar #'car arguments)))
               (stage (and (= (length keys) 1)
                           (equal (car keys) "stage")
                           (cdr (assoc "stage" arguments)))))
          (if (not (equal stage "summary"))
              (chat-agent--run-stage-control-error
               run (format "Invalid run_stage_set arguments: %S" arguments))
            (let ((previous (chat-agent-run-state-run-stage run)))
              (unless (memq previous '(working summary))
                (error "Invalid Run Stage: %S" previous))
              (unless (eq previous 'summary)
                (setf (chat-agent-run-state-run-stage run) 'summary)
                (chat-agent--persist-execution-context run))
              (chat-agent--emit
               run 'run-stage-changed
               :previous previous :current 'summary
               :replayed (eq previous 'summary)
               :source-step (chat-agent-run-state-step run))
              (chat-agent--complete-result
               run result
               (list :content ""
                     :tool-calls calls
                     :tool-results (list "Run Stage is now summary.")
                     :tool-content-parts '(nil)
                     :tool-refusals '(nil)
                     :tool-failures '(nil)
                     :tool-progresses '(nil)
                     :tool-events nil
                     :parse-error nil)
               nil)
              t))))))))

(defun chat-agent--execute-result-plan
    (run result content calls blocker truncated &optional continuation)
  "Execute the already parsed response plan for RUN."
  (cond
     ((chat-agent--handle-run-stage-control run result content calls))
     (blocker
      (chat-agent--block-for-requirement run blocker))
     (truncated
      (chat-agent--complete-result
       run result
       (list :content (string-trim-right content)
             :tool-calls calls
             :tool-results
             (mapcar (lambda (_call) chat-agent-truncated-tool-result-text)
                     calls)
             :tool-content-parts (make-list (length calls) nil)
             :tool-refusals (make-list (length calls) nil)
             :tool-events nil
             :parse-error nil
             :truncated-tool-calls t)
       t))
     (calls
      (let (tool-events)
        (chat-agent--execute-calls-async
         run calls
         (lambda (event)
           (push event tool-events)
           (chat-agent--emit run 'tool-event :event event))
         (lambda (execution)
           (unless (chat-agent-run-state-done run)
             (cond
              ((plist-get execution :cancelled)
               (chat-agent--finish run 'cancelled nil))
              ((plist-get execution :blocked)
               (chat-agent--block-for-requirement
                run (plist-get execution :blocked)))
              (t
               (chat-agent--complete-result
                run result
                (list :content (string-trim-right content)
                      :tool-calls calls
                      :tool-results (plist-get execution :results)
                      :tool-content-parts
                      (plist-get execution :content-parts)
                      :tool-refusals (plist-get execution :tool-refusals)
                      :tool-failures (plist-get execution :tool-failures)
                      :tool-progresses (plist-get execution :progresses)
                      :tool-events (nreverse tool-events)
                      :parse-error nil)
                nil)))))
         continuation)))
     (t
      (chat-agent--complete-result
       run result
       (chat-tool-caller-process-response-data
        content
        (chat-agent-run-execution-session run)
        (lambda (event)
          (chat-agent--emit run 'tool-event :event event)))
       nil))))

(defun chat-agent--handle-result (run result)
  "Parse transport RESULT for RUN, then stop before any effects if requested."
  (setf (chat-agent-run-state-raw-request run) (plist-get result :raw-request)
        (chat-agent-run-state-raw-response run) (plist-get result :raw-response))
  (let* ((content (or (plist-get result :content) ""))
         (calls (chat-agent--collect-tool-calls result content))
         (blocker (chat-agent--requirement-blocker run))
         (truncated (and (equal (plist-get result :finish-reason) "length")
                         calls)))
    (when (chat-agent--durable-intervention-p run)
      (chat-run-intervention-set-response-tool-calls
       (chat-agent-run-state-session run)
       (chat-agent-run-state-pending-response-ref run)
       calls))
    (chat-agent--reach-intervention-boundary
     run 'response-parsed 'response-parsed-before-effects 'execute-effects
     (lambda ()
       (chat-agent--execute-result-plan
        run result content calls blocker truncated))
     :response-ref (chat-agent-run-state-pending-response-ref run))))

(defun chat-agent--resume-response-effects (run result &optional continuation)
  "Resume already parsed RESULT effects for RUN from durable CONTINUATION."
  (let* ((content (or (plist-get result :content) ""))
         (calls (chat-agent--collect-tool-calls result content))
         (blocker (chat-agent--requirement-blocker run))
         (truncated (and (equal (plist-get result :finish-reason) "length")
                         calls)))
    (chat-agent--execute-result-plan
     run result content calls blocker truncated continuation)))

(defun chat-agent--restore-pending-model-switch (stored)
  "Rebuild a pending model switch from durable STORED data."
  (when stored
    (let ((provider (chat-run-intervention-execution-context-get
                     stored 'provider))
          (model (chat-run-intervention-execution-context-get stored 'model))
          (source (chat-run-intervention-execution-context-get stored 'source)))
      (unless (and (stringp provider) (stringp model))
        (error "Invalid durable pending model switch"))
      (list :provider (intern provider)
            :model model
            :operation-id
            (chat-run-intervention-execution-context-get stored 'operationId)
            :source (and source (intern source))
            :request-options
            (chat-agent--restore-request-options
             (chat-run-intervention-execution-context-get
              stored 'requestOptions))))))

(defun chat-agent--restore-connection-profile (run)
  "Rehydrate and verify RUN's private connection profile after restart."
  (let* ((snapshot (chat-agent-run-state-capability-snapshot run))
         (expected
          (and snapshot
               (alist-get
                'connectionProfile
                (chat-run-capability-snapshot-facts snapshot))))
         (provider (chat-agent-run-state-provider run))
         (resolved
          (chat-connection-profile-resolve
           provider
           (chat-agent-run-state-model run)
           (chat-agent-run-state-request-options run)
           (chat-agent-run-state-session run)))
         (actual
          (chat-run-capability--json-stable
           (chat-connection-profile-public-facts resolved))))
    (chat-connection-profile-assert-resolved
     resolved provider (chat-llm-provider-protocol provider))
    (unless (equal expected actual)
      (signal
       'chat-connection-profile-invalid
       (list "connection profile changed since the run snapshot"
             expected actual)))
    (setf (chat-agent-run-state-connection-profile run) resolved)))

(defun chat-agent--restore-model-profile (run)
  "Re-resolve and verify RUN's exact model profile after restart."
  (let* ((snapshot (chat-agent-run-state-capability-snapshot run))
         (expected
          (and snapshot
               (alist-get
                'modelProfile
                (chat-run-capability-snapshot-facts snapshot))))
         (actual
          (chat-run-capability-model-profile
           (chat-agent-run-state-provider run)
           (chat-agent-run-state-model run)
           (chat-agent--options-for-turn run))))
    (unless (equal expected actual)
      (error "Exact model profile changed since the run snapshot"))))

(defun chat-agent--restore-execution-context (run context)
  "Restore RUN's executable fields from validated durable CONTEXT."
  (let ((get (lambda (key)
               (chat-run-intervention-execution-context-get context key))))
    (setf
     (chat-agent-run-state-messages run)
     (chat-agent--restore-message-sequence
      run (funcall get 'messageSequence))
     (chat-agent-run-state-incorporation-queue run)
     (mapcar #'chat-agent--restore-message
             (append (funcall get 'incorporationQueue) nil))
     (chat-agent-run-state-successor-incorporation-queue run)
     (mapcar #'chat-agent--restore-message
             (append (funcall get 'successorIncorporationQueue) nil))
     (chat-agent-run-state-run-stage run)
     (pcase (funcall get 'runStage)
       ("working" 'working)
       ("summary" 'summary)
       (value (error "Invalid durable Run Stage: %S" value)))
     (chat-agent-run-state-step run) (funcall get 'step)
     (chat-agent-run-state-step-budget run) (funcall get 'stepBudget)
     (chat-agent-run-state-send-mode run)
     (when-let* ((mode (funcall get 'sendMode))) (intern mode))
     (chat-agent-run-state-max-steps run) (funcall get 'maxSteps)
     (chat-agent-run-state-turn run) (funcall get 'turn)
     (chat-agent-run-state-turn-open run) (and (funcall get 'turnOpen) t)
     (chat-agent-run-state-phase run)
     (when-let* ((phase (funcall get 'phase))) (intern phase))
     (chat-agent-run-state-project-root run) (funcall get 'projectRoot)
     (chat-agent-run-state-context-target-path run)
     (funcall get 'contextTargetPath)
     (chat-agent-run-state-native-tools run)
     (and (funcall get 'nativeTools) t)
     (chat-agent-run-state-request-options run)
     (plist-put (chat-agent--restore-request-options
                 (funcall get 'requestOptions))
                :model (chat-agent-run-state-model run))
     (chat-agent-run-state-followup-request-options run)
     (chat-agent--restore-request-options (funcall get 'followupRequestOptions))
     (chat-agent-run-state-content run) (funcall get 'content)
     (chat-agent-run-state-tool-calls run)
     (mapcar #'chat-session--normalize-tool-call
             (append (funcall get 'toolCalls) nil))
     (chat-agent-run-state-tool-results run)
     (append (funcall get 'toolResults) nil)
     (chat-agent-run-state-pending-response-ref run)
     (funcall get 'pendingResponseRef)
     (chat-agent-run-state-goal-projection-revision run)
     (funcall get 'goalProjectionRevision)
     (chat-agent-run-state-work-plan-projection-revision run)
     (funcall get 'workPlanProjectionRevision)
     (chat-agent-run-state-work-plan-finalization-attempts run)
     (funcall get 'workPlanFinalizationAttempts)
     (chat-agent-run-state-stream-resume-attempts run)
     (funcall get 'streamResumeAttempts)
     (chat-agent-run-state-pending-model-switch run)
     (chat-agent--restore-pending-model-switch (funcall get 'pendingModelSwitch))
     (chat-agent-run-state-capability-snapshot-refresh-required run)
     (chat-agent--restore-capability-refresh (funcall get 'capabilityRefresh))
     (chat-agent-run-state-capability-snapshot run)
     (chat-run-capability-from-alist (funcall get 'capabilitySnapshot))
     (chat-agent-run-state-read-set run)
     (chat-files-read-set-from-alist (funcall get 'readSet))
     (chat-agent-run-state-progress-state run)
     (chat-agent-progress-state-from-alist (funcall get 'progressState))
     (chat-agent-run-state-failure-state run)
     (chat-agent-failure-state-from-alist (funcall get 'failureState)))
    (chat-agent--restore-connection-profile run)
    (chat-agent--restore-model-profile run)
    run))

(defun chat-agent--install-restart-continuation (run plan)
  "Install exactly one executable continuation for RUN from durable PLAN."
  (unless (plist-get plan :ready)
    (error "Agent run has unresolved effects and cannot resume"))
  (let ((action (plist-get plan :action))
        (response (plist-get plan :response)))
    (setf
     (chat-agent-run-state-intervention-continuation run)
     (pcase action
       ('dispatch-model
        (if (chat-agent-run-state-turn-open run)
            (lambda () (chat-agent--dispatch run))
          (lambda () (chat-agent--turn run))))
       ('prepare-next-request (lambda () (chat-agent--turn run)))
       ('parse-response
        (unless response (error "Restart response is missing"))
        (lambda () (chat-agent--handle-result run response)))
       ('execute-effects
        (unless response (error "Restart response is missing"))
        (lambda () (chat-agent--resume-response-effects run response)))
       ('continue-tool-batch
        (unless response (error "Restart response is missing"))
        (lambda ()
          (chat-agent--resume-response-effects run response plan)))
       (_ (error "Agent restart action requires reconciliation: %s" action))))
    run))

(defun chat-agent--queue-followup (run processed)
  "Queue parse-error or caller follow-up text after PROCESSED.
Tool results already live on the transcript as :tool messages."
  (let ((text
         (cond
          ((chat-agent-run-state-followup-fn run)
           (funcall (chat-agent-run-state-followup-fn run) processed))
          ((and (null (plist-get processed :tool-calls))
                (plist-get processed :parse-error))
           chat-tool-caller-parse-error-followup-text)
          (t nil))))
    (when (and (stringp text) (not (string-blank-p text)))
      (let ((message (make-chat-message
                      :id (chat-session-new-message-id
                           (format "agent-step-%d"
                                   (chat-agent-run-state-step run)))
                      :role :system
                      :content text
                      :timestamp (current-time))))
        (chat-agent--append-message run message)
        (chat-agent--emit run 'followup :message message)
        message))))

(defun chat-agent--tool-result-lines (tool-calls tool-results)
  "Format TOOL-CALLS and TOOL-RESULTS into readable lines."
  (let (lines)
    (while (and tool-calls tool-results)
      (let* ((call (car tool-calls))
             (name (plist-get call :name))
             (arguments (plist-get call :arguments))
             (result (chat-tool-caller-truncate-result
                      (string-trim-right (or (car tool-results) "")))))
        (push (format "- %s %S => %s" name arguments result) lines))
      (setq tool-calls (cdr tool-calls))
      (setq tool-results (cdr tool-results)))
    (nreverse lines)))

(defun chat-agent--default-followup-text (processed)
  "Build the default follow-up text for PROCESSED.
Kept for callers and tests.  The loop itself prefers :tool messages."
  (if (and (null (plist-get processed :tool-calls))
           (plist-get processed :parse-error))
      chat-tool-caller-parse-error-followup-text
    (concat
     "Tool results from the previous step:\n"
     (mapconcat #'identity
                (chat-agent--tool-result-lines
                 (plist-get processed :tool-calls)
                 (plist-get processed :tool-results))
                "\n")
     "\nUse these results to continue helping.\n"
     "If a tool result says approval denied, do not retry the same risky tool immediately.\n"
     "If another tool is needed, call tools through the provider tool API.\n"
     "Otherwise answer normally.")))

(provide 'chat-agent-loop)
;;; chat-agent-loop.el ends here
