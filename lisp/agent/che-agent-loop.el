;;; che-agent-loop.el --- Agent execution loop -*- lexical-binding: t -*-

;; Copyright (C) 2026 che contributors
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
(require 'che-agent-types)
(require 'che-agent-progress)
(require 'che-agent-failure)
(require 'che-agent-compaction)
(require 'che-run-capability)
(require 'che-run-intervention)
(require 'che-session-runtime)
(require 'che-log)
(require 'che-session)
(require 'che-transcript)
(require 'che-context-budget)
(require 'che-work-context)
(require 'che-project)
(require 'che-settings)
(require 'che-work-target)
(require 'che-work-plan)
(require 'che-goal)
(require 'che-requirement)
(require 'che-plan-mode)
(require 'che-event)
(require 'che-checkpoint)
(require 'che-content)
(require 'che-files)
(require 'che-tool-caller)
(require 'che-llm)
(require 'che-connection-profile)
(require 'che-model-runtime)

(declare-function che-agent-profile-id "che-agent-profile" (profile))
(declare-function che-session--normalize-tool-call "che-session" (call))
(declare-function che-session--serialize-tool-call "che-session" (call))

(defvar che-plugin-before-tool-call-functions nil)
(defvar che-plugin-after-tool-call-functions nil)
(defvar che-plugin-pre-step-functions nil)
(defvar che-plugin-post-turn-functions nil)

(defun che-agent--failure-state (run)
  "Return RUN's failure breaker state, creating it for minimal test runs."
  (or (che-agent-run-state-failure-state run)
      (setf (che-agent-run-state-failure-state run)
            (che-agent-failure-state-create))))

(defun che-agent--set-phase (run phase &optional checkpoint-at-ms basis)
  "Set RUN's PHASE and optional bounded safe-checkpoint evidence."
  (setf (che-agent-run-state-phase run) phase
        (che-agent-run-state-safe-checkpoint-at-ms run) checkpoint-at-ms
        (che-agent-run-state-safe-checkpoint-basis run) basis)
  run)

(defun che-agent--durable-intervention-p (run)
  "Return non-nil when RUN has a durable intervention owner."
  (let ((session (che-agent-run-state-session run)))
    (and session
         (che-session-id session)
         (che-session-created-at session)
         (che-session-updated-at session)
         (che-run-intervention-current
          session (che-agent-run-state-run-id run)))))

(defconst che-agent--durable-request-option-keys
  '(:temperature :top-p :presence-penalty :frequency-penalty
    :reasoning :reasoning-effort :thinking :context-window :max-tokens :timeout
    :connection-profile-id)
  "Transport options safe and meaningful to retain across restart.")

(defun che-agent--durable-request-options (options)
  "Return the non-secret restart-safe subset of transport OPTIONS."
  (let (result)
    (dolist (key che-agent--durable-request-option-keys (nreverse result))
      (when (plist-member options key)
        (push (substring (symbol-name key) 1) result)
        (push (plist-get options key) result)))))

(defun che-agent--restore-request-options (stored)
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

(defun che-agent--durable-message (message)
  "Return MESSAGE without transient raw transport payloads."
  (let ((copy (copy-che-message message)))
    (setf (che-message-raw-request copy) nil
          (che-message-raw-response copy) nil)
    (che-message--serialize copy)))

(defun che-agent--restore-message (stored)
  "Rebuild one Agent message from durable STORED data."
  (che-message--deserialize
   (mapcar (lambda (entry)
             (cons (if (stringp (car entry))
                       (intern (car entry))
                     (car entry))
                   (cdr entry)))
           stored)))

(defun che-agent--session-message-index (session)
  "Return SESSION messages indexed by stable message ID."
  (let ((index (make-hash-table :test #'equal)))
    (when session
      (dolist (message (che-session-messages session))
        (when-let* ((id (che-message-id message)))
          (puthash id message index))))
    index))

(defun che-agent--durable-message-sequence (run)
  "Return RUN messages as session references plus exact runtime-only values."
  (let ((session-index
         (che-agent--session-message-index
          (che-agent-run-state-session run))))
    (vconcat
     (mapcar
      (lambda (message)
        (let* ((id (che-message-id message))
               (session-message (and id (gethash id session-index))))
          (if (and session-message (equal message session-message))
              `((ref . ,id))
            `((message . ,(che-agent--durable-message message))))))
      (che-agent-run-state-messages run)))))

(defun che-agent--restore-message-sequence (run stored)
  "Restore RUN's ordered messages from durable sequence STORED."
  (let ((session-index
         (che-agent--session-message-index
          (che-agent-run-state-session run))))
    (mapcar
     (lambda (entry)
       (let ((ref (che-run-intervention-execution-context-get entry 'ref))
             (message
              (che-run-intervention-execution-context-get entry 'message)))
         (if ref
             (or (gethash ref session-index)
                 (error "Durable Agent message reference is missing: %s" ref))
           (che-agent--restore-message message))))
     (append stored nil))))

(defun che-agent--durable-model-switch (switch)
  "Return restart-safe facts for pending model SWITCH."
  (when switch
    `((provider . ,(symbol-name (plist-get switch :provider)))
      (model . ,(plist-get switch :model))
      (operationId . ,(plist-get switch :operation-id))
      (source . ,(and (plist-get switch :source)
                      (symbol-name (plist-get switch :source))))
      (requestOptions . ,(che-agent--durable-request-options
                           (plist-get switch :request-options))))))

(defun che-agent--merge-capability-refresh (current reason allowed-fields)
  "Merge CURRENT with one REASON transition across ALLOWED-FIELDS."
  (when allowed-fields
    (list :reason reason
          :allowed-fields
          (delete-dups
           (append (copy-sequence (plist-get current :allowed-fields))
                   (copy-sequence allowed-fields))))))

(defun che-agent--durable-capability-refresh (refresh)
  "Return restart-safe facts for pending capability REFRESH."
  (when refresh
    `((reason . ,(symbol-name (plist-get refresh :reason)))
      (allowedFields .
                     ,(vconcat
                       (mapcar #'symbol-name
                               (plist-get refresh :allowed-fields)))))))

(defun che-agent--restore-capability-refresh (stored)
  "Rebuild a pending capability refresh from durable STORED data."
  (when stored
    (let ((reason
           (che-run-intervention-execution-context-get stored 'reason))
          (fields
           (che-run-intervention-execution-context-get stored
                                                        'allowedFields)))
      (unless (and (stringp reason) fields)
        (error "Invalid durable capability refresh"))
      (list :reason (intern reason)
            :allowed-fields
            (mapcar #'intern (append fields nil))))))

(defconst che-agent--run-stage-control-name "run_stage_set"
  "Provider tool name reserved for declaring the active Run Stage.")

(defconst che-agent--run-stage-control-tool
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

(defconst che-agent--progress-control-tool
  '((type . "function")
    (function
     (name . "progress_report")
     (description . "Report task progress using successful tool-call IDs, or declare bounded intentional repetition. Call alone. Reports do not bypass refusals or global budgets.")
     (parameters
      (type . "object")
      (properties
       (objective (type . "string") (minLength . 1) (maxLength . 1000))
       (finding (type . "string") (minLength . 1) (maxLength . 1000))
       (evidence (type . "array") (items (type . "string")) (maxItems . 8))
       (next_action (type . "string") (minLength . 1) (maxLength . 1000))
       (repeat_calls (type . "integer") (minimum . 0) (maximum . 24))
       (repeat_call
        (type . "object")
        (description . "Required for positive repeat_calls only: exact observation tool and arguments. Unrelated calls do not consume this allowance.")
        (properties (name (type . "string") (minLength . 1))
                    (arguments (type . "object")))
        (required . ["name" "arguments"])
        (additionalProperties . :json-false))
       (stop_condition (type . "string") (minLength . 1) (maxLength . 1000)))
      (required . ["objective" "finding" "evidence" "next_action" "repeat_calls" "stop_condition"])
      (additionalProperties . :json-false))))
  "Kernel-owned progress report and bounded repeat declaration.")

(defconst che-agent--progress-system-note
  (concat
   "che reviews task progress, not just command repetition. Call progress_report"
   " alone only when reminded by an anomaly or to declare necessary repeats."
   " Do actual work on ordinary turns; do not schedule periodic reporting turns."
   " Explain objective, new finding, evidence (copy successful Progress call ID"
   " from tool results, never lifecycle Evidence ID, task ID or execution ID),"
   " next_action and stop_condition; use repeat_calls=0 for evidence-backed"
   " progress. Novel output is evidence, not proof of relevance: state how it"
   " advances the user's goal. Command changes and bookkeeping alone are not"
   " progress. For necessary polling or repeated sampling, declare repeat_calls"
   " before starting, with repeat_call naming the exact observation and arguments,"
   " its reason in finding and a concrete stop_condition. Unrelated calls remain"
   " subject to review; an active allowance cannot change targets."
   " The total repeat allowance is 24 calls between real mutations/verifications;"
   " rewording reports cannot renew it. Permission refusals and overall budgets"
   " always remain enforced. Stop or report a blocker if evidence no longer"
   " advances the task.")
  "Stable provider-neutral guidance for progress accountability.")

(defconst che-agent--run-stage-system-note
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

(defun che-agent--provider-tools ()
  "Return ordinary provider tools plus kernel-owned controls."
  (vconcat (or (che-tool-caller-provider-tools) [])
           (vector che-agent--run-stage-control-tool che-agent--progress-control-tool)))

(defun che-agent-incorporation-point (run)
  "Return RUN's exact structured Incorporation Point."
  (pcase (che-agent-run-state-run-stage run)
    ('working '(:kind next-step))
    ('summary '(:kind successor-run))
    (stage (error "Invalid Run Stage: %S" stage))))

(defun che-agent--incorporation-point-valid-p (point)
  "Return non-nil when POINT is an implemented exact point value."
  (member point '((:kind next-step) (:kind successor-run))))

(defconst che-agent-tool-history-limit 8
  "Completed calls retained in the Run's non-authoritative display window.")

(defun che-agent--remember-tool-history (run calls results)
  "Retain recent completed CALLS and RESULTS without changing RUN messages."
  (setf (che-agent-run-state-tool-calls run)
        (last (append (che-agent-run-state-tool-calls run) calls)
              che-agent-tool-history-limit)
        (che-agent-run-state-tool-results run)
        (last (append (che-agent-run-state-tool-results run) results)
              che-agent-tool-history-limit)))

(defun che-agent--release-result-values (run &optional keep)
  "Release only RUN's old eight-slot lookup entries absent from KEEP."
  (let* ((session (che-agent-run-state-session run))
         (table (and session (che-session-result-values session))))
    (when (hash-table-p table)
      (dolist (entry (che-agent-run-state-tool-result-references run))
        (let ((reference (cdr entry)))
          (when (and reference (not (member reference (mapcar #'cdr keep))))
            (remhash (che-session-result-key reference) table)))))))

(defun che-agent--retained-tool-results (run)
  "Produce each new full result once before its referencing checkpoint is queued."
  (let* ((session (che-agent-run-state-session run))
         (store (and session (che-session-storage session)))
         (old (che-agent-run-state-tool-result-references run))
         retained)
    (dolist (text (che-agent-run-state-tool-results run))
      (when text
        (unless (and store (stringp text)) (error "Unowned executable tool result")))
      (let ((previous (and text (assoc text (append retained old)))))
        (push
         (cond
          ((null text) (cons nil nil))
          (previous previous)
          (t
           (let* ((payload (copy-sequence text))
                  (reference
                   (che-session-store-admit-result
                    store (che-agent-run-state-run-id run) payload
                    (lambda (reference _handle)
                      (when (and (not (che-agent-run-state-done run))
                                 (member reference
                                         (mapcar #'cdr (che-agent-run-state-tool-result-references run))))
                        (che-session-remember-result session reference payload)))
                    (lambda (handle) (che-agent--observe-storage run handle 'result)))))
             (unless reference (error "Executable tool result producer refused"))
             (cons payload reference))))
         retained)))
    (che-agent--release-result-values run retained)
    (setf (che-agent-run-state-tool-result-references run) (nreverse retained))
    (vconcat (mapcar #'cdr (che-agent-run-state-tool-result-references run)))))

(defun che-agent--execution-context (run)
  "Return RUN's sealed, non-secret executable restart context."
  (che-run-intervention-seal-execution-context
   `((sessionId . ,(che-session-id (che-agent-run-state-session run)))
     (runId . ,(che-agent-run-state-run-id run))
     (taskId . ,(che-agent-run-state-task-id run))
     (provider . ,(symbol-name (che-agent-run-state-provider run)))
     (model . ,(che-agent-run-state-model run))
     (profileId . ,(when-let* ((profile (che-agent-run-state-profile run)))
                     (symbol-name (che-agent-profile-id profile))))
     (transport . ,(symbol-name (che-agent-run-state-transport run)))
     (sendMode . ,(and (che-agent-run-state-send-mode run)
                       (symbol-name (che-agent-run-state-send-mode run))))
     (runStage . ,(symbol-name (che-agent-run-state-run-stage run)))
     (step . ,(che-agent-run-state-step run))
     (stepBudget . ,(or (che-agent-budget-limit (che-agent-run-state-step-budget run)) 0))
     (maxSteps . ,(or (che-agent-budget-limit (che-agent-run-state-max-steps run)) 0))
     (turn . ,(che-agent-run-state-turn run))
     (phase . ,(and (che-agent-run-state-phase run)
                    (symbol-name (che-agent-run-state-phase run))))
     (turnOpen . ,(and (che-agent-run-state-turn-open run) t))
     (projectRoot . ,(che-agent-run-state-project-root run))
     (contextTargetPath . ,(che-agent-run-state-context-target-path run))
     (nativeTools . ,(and (che-agent-run-state-native-tools run) t))
     (requestOptions . ,(che-agent--durable-request-options
                          (che-agent-run-state-request-options run)))
     (followupRequestOptions . ,(che-agent--durable-request-options
                                  (che-agent-run-state-followup-request-options
                                   run)))
     (messageSequence . ,(che-agent--durable-message-sequence run))
     (incorporationQueue . ,(vconcat
                        (mapcar #'che-agent--durable-message
                                (che-agent-run-state-incorporation-queue run))))
     (successorIncorporationQueue . ,(vconcat
                        (mapcar #'che-agent--durable-message
                                (che-agent-run-state-successor-incorporation-queue
                                 run))))
     (content . ,(or (che-agent-run-state-content run) ""))
     (toolCalls . ,(vconcat
                    (mapcar #'che-session--serialize-tool-call
                            (last (che-agent-run-state-tool-calls run)
                                  che-agent-tool-history-limit))))
     (toolResults . ,(che-agent--retained-tool-results run))
     (pendingResponseRef . ,(che-agent-run-state-pending-response-ref run))
     (goalProjectionRevision . ,(che-agent-run-state-goal-projection-revision
                                  run))
     (workPlanProjectionRevision .
                                 ,(che-agent-run-state-work-plan-projection-revision
                                   run))
     (workPlanFinalizationAttempts .
                                   ,(che-agent-run-state-work-plan-finalization-attempts
                                     run))
     (streamResumeAttempts . ,(che-agent-run-state-stream-resume-attempts run))
     (pendingModelSwitch . ,(che-agent--durable-model-switch
                              (che-agent-run-state-pending-model-switch run)))
     (capabilityRefresh . ,(che-agent--durable-capability-refresh
                             (che-agent-run-state-capability-snapshot-refresh-required
                              run)))
     (capabilitySnapshot . ,(che-run-capability-to-alist
                              (che-agent-run-state-capability-snapshot run)))
     (readSet . ,(che-files-read-set-to-alist
                  (che-agent-run-state-read-set run)))
     (progressState . ,(che-agent-progress-state-to-alist
                        (che-agent-run-state-progress-state run)))
     (failureState . ,(che-agent-failure-state-to-alist
                       (che-agent--failure-state run))))))

(defun che-agent--persist-execution-context (run &optional continuation)
  "Commit RUN's executable context, then settle optional CONTINUATION safely."
  (unless (or (null continuation) (functionp continuation))
    (error "Invalid executable context continuation"))
  (if (not (che-agent--durable-intervention-p run))
      (when (and continuation
                 (not (che-agent-run-state-cancelled run))
                 (not (che-agent-ending-p run)))
        (funcall continuation))
    (let* ((session (che-agent-run-state-session run))
           (run-id (che-agent-run-state-run-id run))
           (record (che-run-intervention--require-prepared session run-id))
           (base-id (format "%s:%d:context-commit"
                            run-id (che-agent-run-state-step run))))
      (when continuation
        (setf (che-agent-run-state-intervention-continuation run) continuation
              (che-agent-run-state-intervention-boundary-id run) base-id))
      (che-agent--observe-storage
       run (che-run-intervention-set-execution-context
       session run-id (che-run-intervention-revision record)
       (che-agent--execution-context run)
       :committed-continuation
       (when continuation
         (lambda (_committed)
           (che-agent--settle-intervention-boundary
            run (che-run-intervention-reached-phase record)
            (che-run-intervention-reached-boundary record)
            'dispatch-model continuation base-id
            :response-ref (che-run-intervention-response-ref record)
            :effect-plan-ref (che-run-intervention-effect-plan-ref record)
            :tool-batch-id (che-run-intervention-tool-batch-id record))))) 'context))))

(defun che-agent--intervention-boundary-id (run boundary)
  "Return a stable execution boundary id for RUN and BOUNDARY."
  (format "%s:%d:%s"
          (che-agent-run-state-run-id run)
          (che-agent-run-state-step run)
          boundary))

(cl-defun che-agent--settle-intervention-boundary
    (run phase boundary next-action continuation base-id
         &key response-ref effect-plan-ref tool-batch-id)
  "Settle RUN's owned boundary after pending controls and publication."
  (when (and (not (che-agent-ending-p run))
             (not (che-agent-run-state-cancelled run))
             (eq continuation (che-agent-run-state-intervention-continuation run))
             (equal base-id (che-agent-run-state-intervention-boundary-id run)))
    (let* ((session (che-agent-run-state-session run))
           (run-id (che-agent-run-state-run-id run))
           (store (che-session-storage session))
           (again (lambda (&rest _notification)
                    (che-agent--settle-intervention-boundary
                     run phase boundary next-action continuation base-id
                     :response-ref response-ref :effect-plan-ref effect-plan-ref
                     :tool-batch-id tool-batch-id))))
      (unless (or (che-session-store-frozen-p store)
                  (che-session-store--chain-continuation store again))
        (let ((record (che-run-intervention-current session run-id)))
          (pcase (che-run-intervention-state record)
            ((or 'paused 'held)
             (che-agent--set-phase run (che-run-intervention-state record)))
            ((or 'stopping 'stopped 'closed) nil)
            ((or 'running 'pause-pending 'hold-pending)
             (if (or (eq 'pause-pending (che-run-intervention-state record))
                     (and (eq 'hold-pending (che-run-intervention-state record))
                          (eq boundary 'before-model-request)))
                 (che-agent--observe-storage
                  run
                  (che-run-intervention-reach-boundary
                   session run-id (che-run-intervention-revision record)
                   phase boundary
                   (format "%s:%d" base-id (che-run-intervention-revision record))
                   :response-ref response-ref :effect-plan-ref effect-plan-ref
                   :tool-batch-id tool-batch-id :next-action next-action
                   :execution-context (che-agent--execution-context run)
                   :agent-continuation again)
                  'boundary)
               ;; Remove ownership before invocation, including reentrant calls.
               (setf (che-agent-run-state-intervention-continuation run) nil
                     (che-agent-run-state-intervention-boundary-id run) nil)
               (funcall continuation)
               t))))))))

(cl-defun che-agent--reach-intervention-boundary
    (run phase boundary next-action continuation
         &key response-ref effect-plan-ref tool-batch-id boundary-id)
  "Persist RUN at BOUNDARY and settle observer controls before CONTINUATION."
  (if (not (che-agent--durable-intervention-p run))
      (unless (or (che-agent-ending-p run)
                  (che-agent-run-state-cancelled run))
        (funcall continuation))
    (let* ((session (che-agent-run-state-session run))
           (run-id (che-agent-run-state-run-id run))
           (base-id (or boundary-id
                        (che-agent--intervention-boundary-id run boundary)))
           (record (che-run-intervention--require-prepared session run-id))
           (callback
            (lambda (&rest _notification)
              (che-agent--settle-intervention-boundary
               run phase boundary next-action continuation base-id
               :response-ref response-ref :effect-plan-ref effect-plan-ref
               :tool-batch-id tool-batch-id))))
      (setf (che-agent-run-state-intervention-continuation run) continuation
            (che-agent-run-state-intervention-boundary-id run) base-id)
      (if (memq (che-run-intervention-state record)
                '(running pause-pending hold-pending))
          (che-agent--observe-storage
           run (che-run-intervention-reach-boundary
           session run-id (che-run-intervention-revision record)
           phase boundary base-id :response-ref response-ref
           :effect-plan-ref effect-plan-ref :tool-batch-id tool-batch-id
           :next-action next-action
           :execution-context (che-agent--execution-context run)
           :agent-continuation callback) 'boundary)
        (funcall callback)))))

(defun che-agent-continue-intervention (run)
  "Continue resumed RUN once, after all owned observer controls are committed."
  (let* ((session (che-agent-run-state-session run))
         (record (and session
                      (che-run-intervention-current
                       session (che-agent-run-state-run-id run))))
         (continuation (che-agent-run-state-intervention-continuation run)))
    (when (and record continuation)
      (che-agent--settle-intervention-boundary
       run (che-run-intervention-reached-phase record)
       (che-run-intervention-reached-boundary record)
       (che-run-intervention-next-action record)
       continuation (che-agent-run-state-intervention-boundary-id run)
       :response-ref (che-run-intervention-response-ref record)
       :effect-plan-ref (che-run-intervention-effect-plan-ref record)
       :tool-batch-id (che-run-intervention-tool-batch-id record)))))

(defcustom che-agent-work-plan-finalization-max-attempts 2
  "Maximum prompted attempts to close an active work plan before stopping."
  :type 'integer
  :group 'chat)

(defvar che-agent-event-functions nil
  "Functions called with every agent event, besides the run's own reader.

For observers that are not the run's caller: recording it, measuring it.
Each is called with the event and its errors are swallowed, because
watching a run must not be able to change what the run does.")

(defun che-agent--emit (run type &rest props)
  "Deliver an event of TYPE with PROPS to the RUN event callback."
  (let ((event (append (list :type type
                             :step (che-agent-run-state-step run)
                             :turn (che-agent-run-state-turn run)
                             :run run)
                       props)))
    (when-let ((on-event (che-agent-run-state-on-event run)))
      ;; A handler failure used to be discarded here, which is how a deliberate
      ;; stagnation stop turned into a screen that never drew an outcome.
      (condition-case err
          (funcall on-event event)
        (error
         (che-log "Agent event handler failed for %s: %s"
                   type (error-message-string err)))))
    (dolist (observe che-agent-event-functions)
      (condition-case nil (funcall observe event) (error nil)))))

(defun che-agent--queue-order (run queue)
  "Return QUEUE in the delivery order configured for RUN."
  (if (eq (che-agent-run-state-queue-mode run) 'lifo)
      queue
    (nreverse queue)))

(defun che-agent--hook-until (hook &rest args)
  "Run HOOK functions with ARGS until one returns non-nil."
  (let ((result nil)
        (fns (symbol-value hook)))
    (while (and fns (null result))
      (setq result (apply (car fns) args)
            fns (cdr fns)))
    result))

(defun che-agent--hook-all (hook &rest args)
  "Run every function on HOOK with ARGS."
  (dolist (fn (symbol-value hook))
    (apply fn args)))

(defun che-agent--requirement-blocker (run)
  "Return RUN's current task-scoped requirement blocker, or nil."
  (when-let* ((session (che-agent-run-state-session run))
              (task-id (che-agent-run-state-task-id run)))
    (che-requirement-blocker-for-task session task-id)))

(defun che-agent--block-for-requirement (run blocker)
  "Stop RUN at a safe boundary because of requirement BLOCKER."
  (che-agent--emit
   run 'requirement-blocked
   :intake-id (che-requirement-intake-id blocker)
   :preemption-class (che-requirement-intake-preemption-class blocker)
   :risk-category (che-requirement-intake-risk-category blocker)
   :reason (che-requirement-intake-rationale blocker))
  (che-agent--finish run 'stopped 'requirement-blocked))

(defun che-agent--recover-work-plan-before-capability-freeze (run continuation)
  "Retain CONTINUATION while RUN commits recovery before capability freezing."
  (unless (functionp continuation)
    (error "Invalid Plan recovery continuation"))
  (when-let* ((session (che-agent-run-state-session run))
              (before (che-work-plan-current session)))
    (let* ((before-revision (che-work-plan-revision before))
           (durable (che-agent--durable-intervention-p run))
           (base-id (format "%s:plan-recovery:%d"
                            (che-agent--intervention-boundary-id
                             run 'before-model-request)
                            before-revision)))
      (when durable
        (setf (che-agent-run-state-intervention-continuation run) continuation
              (che-agent-run-state-intervention-boundary-id run) base-id))
      (let ((handle
             (che-work-plan-recover-current
              session
              (lambda (plan)
                (unless (or (che-agent-ending-p run)
                            (che-agent-run-state-cancelled run))
                  (when (/= before-revision (che-work-plan-revision plan))
                    (che-agent--request-capability-refresh run 'run-recovery '(plan)))
                  (if durable
                      (che-agent--settle-intervention-boundary
                       run 'next-request 'before-model-request 'dispatch-model
                       continuation base-id)
                    (funcall continuation)))))))
        (when (and (null handle) durable
                   (eq continuation (che-agent-run-state-intervention-continuation run))
                   (equal base-id (che-agent-run-state-intervention-boundary-id run)))
          (setf (che-agent-run-state-intervention-continuation run) nil
                (che-agent-run-state-intervention-boundary-id run) nil))
        (che-agent--observe-storage run handle 'plan-recovery)))))

(defun che-agent--initialize-work-target-before-capability-freeze (run continuation)
  "Retain CONTINUATION while RUN commits its explicit root target."
  (when-let* ((session (che-agent-run-state-session run)))
    (let* ((durable (che-agent--durable-intervention-p run))
           (base-id (format "%s:target-initialization"
                            (che-agent--intervention-boundary-id
                             run 'before-model-request))))
      (when durable
        (setf (che-agent-run-state-intervention-continuation run) continuation
              (che-agent-run-state-intervention-boundary-id run) base-id))
      (let ((handle
             (che-work-target-ensure-active
              session
              (lambda (_target)
                (unless (or (che-agent-ending-p run)
                            (che-agent-run-state-cancelled run))
                  (if durable
                      (che-agent--settle-intervention-boundary
                       run 'next-request 'before-model-request 'dispatch-model
                       continuation base-id)
                    (funcall continuation)))))))
        (if handle
            (che-agent--observe-storage run handle 'work-target-initialization)
          (if durable
              (che-agent--settle-intervention-boundary
               run 'next-request 'before-model-request 'dispatch-model
               continuation base-id)
            (funcall continuation)))
        t))))

(defun che-agent--prepare-turn-after-plan-recovery (run)
  "Initialize RUN's root before freezing its capability snapshot."
  (unless (or (che-agent-ending-p run) (che-agent-run-state-cancelled run))
    (let ((continuation
           (lambda () (che-agent--prepare-turn-after-target-initialization run))))
      (unless (che-agent--initialize-work-target-before-capability-freeze run continuation)
        (funcall continuation)))))

(defun che-agent--prepare-turn-after-target-initialization (run)
  "Prepare RUN once after initialization and the owned safe boundary settle."
  (unless (or (che-agent-ending-p run) (che-agent-run-state-cancelled run))
    (let ((blocker (che-agent--requirement-blocker run)))
      (if blocker
          (che-agent--block-for-requirement run blocker)
        (che-log-timing-mark "plan-recovery")
        (when (che-agent--synchronize-capability-snapshot run)
          (che-log-timing-mark "capability")
          (setf (che-agent-run-state-step run)
                (1+ (che-agent-run-state-step run)))
          (che-agent--apply-incorporation run)
          (che-agent--hook-all 'che-plugin-pre-step-functions run)
          (che-log-timing-mark "incorporate")
          (che-agent--transform-context run)
          (che-log-timing-mark "transform")
          (setf (che-agent-run-state-turn-open run) t)
          (che-agent--persist-execution-context
           run (lambda ()
                 (che-agent--emit run 'turn-start)
                 (che-agent--dispatch run))))))))

(defun che-agent--turn (run)
  "Run one agent turn for RUN."
  (che-agent--set-phase run 'preparing)
  (let ((blocker (che-agent--requirement-blocker run)))
    (cond
     ((che-agent-run-state-cancelled run)
      (che-agent--finish run 'cancelled nil))
     (blocker
      (che-agent--block-for-requirement run blocker))
     ((che-agent-budget-exhausted-p
       (che-agent-run-state-max-steps run)
       (che-agent-run-state-step run))
      (che-agent--finish run 'stopped 'max-steps))
     (t
      (che-agent--reach-intervention-boundary
       run 'next-request 'before-model-request 'dispatch-model
       (lambda ()
         (che-agent--apply-pending-model-switch run)
         (che-log-timing-mark "model-switch")
         (let ((continuation
                (lambda () (che-agent--prepare-turn-after-plan-recovery run))))
           (unless (che-agent--recover-work-plan-before-capability-freeze
                    run continuation)
             (funcall continuation)))))))))

(defun che-agent--apply-pending-model-switch (run)
  "Atomically apply RUN's pending model switch before a request starts."
  (when-let ((switch (che-agent-run-state-pending-model-switch run)))
    (let ((provider (plist-get switch :provider))
          (model (plist-get switch :model)))
      (setf (che-agent-run-state-provider run) provider
            (che-agent-run-state-model run) model
            (che-agent-run-state-request-options run)
            (plist-put (copy-tree
                        (or (plist-get switch :request-options)
                            (che-agent-run-state-request-options run)))
                       :model model)
            (che-agent-run-state-pending-model-switch run) nil)
      (che-agent--emit run 'model-switched
                        :provider provider
                        :model model
                        :operation-id (plist-get switch :operation-id)
                        :source (plist-get switch :source))
      (che-agent--request-capability-refresh
       run 'model-switch che-run-capability-model-switch-fields)
      switch)))

(defun che-agent--request-capability-refresh (run reason allowed-fields)
  "Let REASON revise RUN's snapshot only across ALLOWED-FIELDS."
  (when allowed-fields
    (setf (che-agent-run-state-capability-snapshot-refresh-required run)
          (che-agent--merge-capability-refresh
           (che-agent-run-state-capability-snapshot-refresh-required run)
           reason allowed-fields))))

(defun che-agent--replace-durable-capability-refresh (context refresh)
  "Return sealed CONTEXT with pending capability REFRESH replaced."
  (che-run-intervention-seal-execution-context
   (append
    (cl-remove-if
     (lambda (entry)
       (member (car entry)
               '(capabilityRefresh "capabilityRefresh" digest "digest")))
     context)
    `((capabilityRefresh . ,(che-agent--durable-capability-refresh refresh))))))

(defun che-agent--work-target-before-change (session event _payload)
  "Schedule SESSION's deliberate work-target EVENT at its next safe boundary."
  (when-let* ((record (che-run-intervention-active session)))
    (let* ((run-id (che-run-intervention-run-id record))
           (run (che-run-intervention-runtime-run session run-id)))
      (if run
          (progn
            (che-agent--request-capability-refresh run event '(workTargets))
            (che-agent--persist-execution-context run))
        (let* ((context (che-run-intervention-execution-context record))
               (current
                (and context
                     (che-agent--restore-capability-refresh
                      (che-run-intervention-execution-context-get
                       context 'capabilityRefresh))))
               (refresh
                (che-agent--merge-capability-refresh
                 current event '(workTargets))))
          (unless context
            (signal 'che-run-intervention-invalid
                    '("active run has no executable context")))
          (che-run-intervention-set-execution-context
           session run-id (che-run-intervention-revision record)
           (che-agent--replace-durable-capability-refresh
            context refresh)))))))

(add-hook 'che-work-target-before-change-functions
          #'che-agent--work-target-before-change)

(defun che-agent-schedule-plan-refresh (run reason)
  "Allow RUN to adopt one deliberate work-plan revision for REASON."
  (when (che-agent-active-p run)
    (che-agent--request-capability-refresh run reason '(plan))))

(defun che-agent--request-tool-capability-refresh (run call)
  "Request the exact capability transition declared by tool CALL."
  (let* ((tool (che-tool-caller-call-tool call))
         (tool-id (or (and tool (che-forged-tool-id tool))
                      (and (stringp (plist-get call :name))
                           (intern (plist-get call :name)))))
         (fields (or (and tool
                          (che-forged-tool-capability-fields tool))
                     (che-run-capability-tool-allowed-fields tool-id))))
    (che-agent--request-capability-refresh run 'tool-effect fields)))

(defun che-agent--capture-capability-snapshot (run revision)
  "Capture capability REVISION for RUN from current runtime owners."
  (let* ((execution-session (che-agent-run-execution-session run))
         (state-session (che-agent-run-state-session run))
         (request-options (che-agent--options-for-turn run))
         (connection
          (che-connection-profile-resolve
           (che-agent-run-state-provider run)
           (che-agent-run-state-model run)
           request-options
           state-session))
         (che-tool-caller-current-session execution-session)
         (tools (che-agent--provider-tools)))
    (setf (che-agent-run-state-connection-profile run) connection)
    (che-run-capability-capture
     :revision revision
     :run-id (che-agent-run-state-run-id run)
     :provider (che-agent-run-state-provider run)
     :model (che-agent-run-state-model run)
     :execution-session execution-session
     :state-session state-session
     :task-id (che-agent-run-state-task-id run)
     :project-root (che-agent-run-state-project-root run)
     :connection-profile connection
     :request-options request-options
     :tool-definitions tools)))

(defun che-agent--synchronize-capability-snapshot (run)
  "Install or explicitly revise RUN's immutable capability snapshot.

Return non-nil when dispatch may continue.  Any field outside the exact
declared transition is external drift and stops before another model request."
  (let* ((previous (che-agent-run-state-capability-snapshot run))
         (refresh (che-agent-run-state-capability-snapshot-refresh-required
                   run))
         (revision (if previous
                       (1+ (che-run-capability-snapshot-revision previous))
                     1))
         (current (che-agent--capture-capability-snapshot run revision))
         (changed (and previous
                       (che-run-capability-diff previous current)))
         (allowed (plist-get refresh :allowed-fields))
         (unexpected (and changed
                          (cl-set-difference changed allowed :test #'eq))))
    (setf (che-agent-run-state-capability-snapshot-refresh-required run) nil)
    (cond
     ((null previous)
      (setf (che-agent-run-state-capability-snapshot run) current)
      (che-agent--emit
       run 'capability-snapshot
       :snapshot-id (che-run-capability-snapshot-id current)
       :revision (che-run-capability-snapshot-revision current)
       :reason 'run-start :changed-fields nil
       :facts (che-run-capability-public-facts current))
      t)
     (unexpected
      (che-agent--emit
       run 'capability-snapshot-stale
       :snapshot-id (che-run-capability-snapshot-id previous)
       :revision (che-run-capability-snapshot-revision previous)
       :reason (or (plist-get refresh :reason) 'external-drift)
       :changed-fields unexpected)
      (che-agent--finish run 'stopped 'capability-snapshot-stale)
      nil)
     (changed
      (setf (che-agent-run-state-capability-snapshot run) current)
      (che-agent--emit
       run 'capability-snapshot-replaced
       :snapshot-id (che-run-capability-snapshot-id current)
       :revision (che-run-capability-snapshot-revision current)
       :reason (plist-get refresh :reason)
       :changed-fields changed
       :facts (che-run-capability-public-facts current))
      t)
     (t t))))

(defun che-agent--transform-context (run)
  "Let RUN transform its message context for this step."
  (when-let ((fn (che-agent-run-state-transform-context-fn run)))
    (let ((messages (funcall fn run (che-agent-run-state-messages run))))
      (when (listp messages)
        (setf (che-agent-run-state-messages run) messages)
        (che-agent--emit run 'context-transformed
                          :message-count (length messages))))))

(defun che-agent--incorporation-marker (index total timestamp)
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

(defun che-agent--annotate-incorporation (messages)
  "Return MESSAGES with each one introduced by its position in the batch.

Copies rather than edits: the same structs are already in the session and
on screen, where the marker would be noise.  It belongs on the wire only."
  (let ((total (length messages))
        (index 0))
    (mapcar
     (lambda (message)
       (setq index (1+ index))
       (if (not (che-message-p message))
           message
         (let ((copy (copy-che-message message)))
           (setf (che-message-content copy)
                 (concat (che-agent--incorporation-marker
                          index total (che-message-timestamp message))
                         "\n"
                         (or (che-message-content message) "")))
           copy)))
     messages)))

(defun che-agent--apply-incorporation (run)
  "Apply RUN's `next-step' Inputs exactly once before a Model Call."
  (let ((queued (che-agent--queue-order
                 run
                 (che-agent-run-state-incorporation-queue run)))
        extra)
    (setf (che-agent-run-state-incorporation-queue run) nil)
    (when-let ((fn (che-agent-run-state-incorporation-fn run)))
      (setq extra (funcall fn run)))
    (let ((messages (append queued extra)))
      (when messages
        (setf (che-agent-run-state-messages run)
              (append (che-agent-run-state-messages run)
                      (che-agent--annotate-incorporation messages)))
        (che-agent--emit run 'incorporation-applied
                          :messages messages
                          :point '(:kind next-step)
                          :run-stage (che-agent-run-state-run-stage run)
                          :max-steps (che-agent-run-state-max-steps run))))))

(defun che-agent--forced-stop-p (run processed)
  "Return non-nil when RUN explicitly asks to stop after PROCESSED."
  (when-let ((fn (che-agent-run-state-should-stop-fn run)))
    (funcall fn run processed)))

(defun che-agent--default-stop-p (processed)
  "Return non-nil when PROCESSED would naturally end the run."
  (and (null (plist-get processed :tool-calls))
       (not (plist-get processed :parse-error))))

(defun che-agent--applicable-open-work-plan (run)
  "Return RUN's active or blocked task plan, if one is still open."
  (when-let* ((session (che-agent-run-state-session run))
              (plan (che-work-plan-current session))
              ((memq (che-work-plan-status plan) '(active blocked)))
              ((or (null (che-agent-run-state-task-id run))
                   (null (che-work-plan-task-id plan))
                   (equal (che-agent-run-state-task-id run)
                          (che-work-plan-task-id plan)))))
    plan))

(defun che-agent--work-plan-finalization-turn-available-p (run)
  "Return non-nil when RUN can still offer tools on another turn."
  (let ((limit (che-agent-run-state-max-steps run))
        (next-step (1+ (che-agent-run-state-step run))))
    (and (< (che-agent-run-state-work-plan-finalization-attempts run)
            che-agent-work-plan-finalization-max-attempts)
         (or (eq limit 'unlimited)
             ;; The final step deliberately advertises no tools.  A plan
             ;; closure retry therefore needs a turn strictly before it.
             (< next-step limit)))))

(defun che-agent--work-plan-finalization-message (plan)
  "Return the request-only closure instruction for PLAN."
  (let* ((slice (che-work-plan-active-slice plan))
         (item (plist-get slice :current-item)))
    (string-join
     (delq
      nil
      (list
       "[work plan finalization required]"
       (format "Plan %s revision %d is still %s."
               (che-work-plan-id plan)
               (che-work-plan-revision plan)
               (che-work-plan-status plan))
       (and item
            (format "Current item %s (%s): %s"
                    (che-work-plan-item-id item)
                    (che-work-plan-item-status item)
                    (che-work-plan-item-title item)))
       (and item (che-work-plan-item-acceptance item)
            (format "Acceptance: %s"
                    (che-work-plan-item-acceptance item)))
       "Do not create another plan and do not claim completion while this plan is open."
       "If the acceptance condition is proven, call `programming_plan_transition` with the exact current revision and known Evidence IDs."
       "If the work cannot be completed now, transition the current item to blocked with a concrete reason, or cancel the plan when the work is intentionally abandoned."))
     "\n")))

(defun che-agent--work-plan-budget-reminder (run)
  "Request closure of RUN's applicable Plan while tool turns remain."
  (let ((remaining (che-agent-budget-remaining
                    (che-agent-run-state-max-steps run)
                    (che-agent-run-state-step run))))
    (when (and remaining (> remaining 0)
               (<= remaining che-agent-work-plan-finalization-max-attempts))
      (when-let* ((plan (che-agent--applicable-open-work-plan run)))
        (when (eq (che-work-plan-status plan) 'active)
          (concat
           "[work plan budget] Settle proven items or record concrete blockers "
           "before the final text-only turn; do not begin new work.\n"
           (che-agent--work-plan-finalization-message plan)))))))

(defun che-agent--finish-or-finalize-work-plan (run)
  "Finish RUN, or schedule a bounded attempt to settle its open work plan."
  (if-let ((plan (che-agent--applicable-open-work-plan run)))
      (cond
       ((eq (che-work-plan-status plan) 'blocked)
        (che-agent--emit run 'work-plan-finalization
                          :action 'stopped
                          :plan-id (che-work-plan-id plan)
                          :revision (che-work-plan-revision plan)
                          :status 'blocked)
        (che-agent--finish run 'stopped 'work-plan-blocked))
       ((not (che-agent--work-plan-finalization-turn-available-p run))
        (che-agent--emit run 'work-plan-finalization
                          :action 'stopped
                          :plan-id (che-work-plan-id plan)
                          :revision (che-work-plan-revision plan)
                          :status (che-work-plan-status plan))
        (che-agent--finish run 'stopped 'active-plan-unclosed))
       (t
        (cl-incf (che-agent-run-state-work-plan-finalization-attempts run))
        (let ((message
               (make-che-message
                :id (che-session-new-message-id "plan-finalization")
                :role :system
                :content (che-agent--work-plan-finalization-message plan)
                :timestamp (current-time)
                :metadata '(:ephemeral t :work-plan-finalization t))))
          (setf (che-agent-run-state-messages run)
                (append (che-agent-run-state-messages run) (list message)))
          (che-agent--emit run 'work-plan-finalization
                            :action 'retry
                            :attempt
                            (che-agent-run-state-work-plan-finalization-attempts
                             run)
                            :plan-id (che-work-plan-id plan)
                            :revision (che-work-plan-revision plan)
                            :status (che-work-plan-status plan))
          (che-agent--emit run 'followup :message message)
          (che-agent--turn run))))
    (che-agent--finish run 'completed nil)))

(defun che-agent--finish (run status reason)
  "Fence RUN now and report STATUS only after terminal storage settlement."
  (unless (che-agent-ending-p run)
    (setf (che-agent-run-state-status run) 'closing)
    (che-agent--finish-persist run status reason)))

(defun che-agent--finish-persist (run status reason)
  "Persist an already fenced RUN after any owned publication gate settles."
  (when (and (not (che-agent-run-state-done run))
             (eq 'closing (che-agent-run-state-status run)))
    (let ((session (che-agent-run-state-session run)))
      (if (not (and session (che-session-id session)
                    (che-session-created-at session) (che-session-updated-at session)))
          (che-agent--publish-finish run status reason)
        (che-agent--after-publication
         run 'finish
         (lambda ()
           (condition-case err
               (progn
                 (when-let* ((response-ref (che-agent-run-state-pending-response-ref run)))
                   (che-run-intervention-clear-response session response-ref))
                 (let* ((run-id (che-agent-run-state-run-id run))
                        (record (che-run-intervention--require-prepared session run-id))
                        (completion-id (format "%s:finished:%s" run-id status))
                        (settled
                         (lambda (_record)
                           (when (eq 'closing (che-agent-run-state-status run))
                             (setf (che-agent-run-state-pending-response-ref run) nil)
                             (che-agent--publish-finish run status reason))))
                        (handle
                         (if (eq 'stopping (che-run-intervention-state record))
                             (che-run-intervention-complete-stop
                              session run-id (che-run-intervention-revision record)
                              completion-id
                              (and (listp reason)
                                   (plist-get reason :uncancelled-operation-ids)
                                   'effect-reconciliation-required)
                              :committed-continuation settled)
                           (che-run-intervention-close
                            session run-id (che-run-intervention-revision record)
                            completion-id status :committed-continuation settled))))
                   (unless (che-session-store-handle-p handle)
                     (error "Terminal admission returned no owned settlement"))
                   (che-session-store-handle-then
                    handle
                    (lambda (result)
                      (when (eq 'closing (che-agent-run-state-status run))
                        (che-agent--publish-finish
                         run 'error
                         (list :storage-status (che-session-store-handle-status result)
                               :storage-reason (or (che-session-store-handle-reason result)
                                                   (che-session-store-handle-value result))
                               :storage-operation-id (che-session-store-handle-id result)
                               :requested-status status
                               :requested-reason reason)))))))
             (error
              (che-agent--publish-finish
               run 'error (list :storage-status 'refused
                               :storage-reason (error-message-string err)
                               :requested-status status
                               :requested-reason reason)))))
         reason)))))

(defun che-agent--publish-finish (run status reason)
  "Settle RUN's runtime once, after commit or a reported storage failure."
  (unless (che-agent-run-state-done run)
    (let ((pending (prog1 (che-agent-run-state-pending-controls run)
                     (setf (che-agent-run-state-pending-controls run) nil))))
      (dolist (intent pending)
        (when (aref intent 1)
          (condition-case nil (funcall (aref intent 1)) (error nil))
          (aset intent 1 nil))))
    (condition-case err
        (progn
          (che-agent--close-turn run status reason)
          (che-agent--set-phase run 'finished)
          (when-let ((session (che-agent-run-state-session run)))
            (che-run-intervention-unregister-runtime
             session (che-agent-run-state-run-id run) run))
          (che-agent--clear-overflow-recovery run))
      (error
       (setq reason (list :kind 'runtime-settlement-failed
                          :requested-status status
                          :cause (error-message-string err))
             status 'error)))
    (che-agent--release-result-values run)
    (setf (che-agent-run-state-tool-result-references run) nil)
    (setf (che-agent-run-state-context-preparation-handle run) nil
          (che-agent-run-state-done run) t
          (che-agent-run-state-status run) status
          (che-agent-run-state-reason run) reason)
    (let ((successor-inputs
           (che-agent--queue-order
            run (che-agent-run-state-successor-incorporation-queue run))))
      (setf (che-agent-run-state-successor-incorporation-queue run) nil)
      (che-agent--emit
       run 'agent-end
       :status status
       :reason reason
       :content (che-agent-run-state-content run)
       :tool-calls (che-agent-run-state-tool-calls run)
       :tool-results (che-agent-run-state-tool-results run)
       :tool-events (che-agent-run-state-tool-events run)
       :raw-request (che-agent-run-state-raw-request run)
       :raw-response (che-agent-run-state-raw-response run)
       :steps (che-agent-run-state-step run)
       :run-stage (che-agent-run-state-run-stage run)
       :successor-incorporations successor-inputs))))

(defun che-agent--close-turn (run status &optional reason)
  "Close RUN's current turn once with STATUS and REASON."
  (when (che-agent-run-state-turn-open run)
    (setf (che-agent-run-state-turn-open run) nil)
    (if (eq status 'error)
        (che-agent--emit run 'turn-failed
                          :status status
                          :reason reason)
      (che-agent--emit run 'turn-ended
                        :status status
                        :reason reason))))

(defun che-agent--event-session-id (run)
  "Return RUN's session id, or nil."
  (when-let* ((session (che-agent-run-state-session run)))
    (che-session-id session)))

(defun che-agent--synchronize-execution-session (run)
  "Refresh RUN's transient execution Session from its canonical Session.

The canonical Session is the sole owner of durable state.  Stateful tools
receive it explicitly, while the execution Session is only a transient copy
for provider tool menus and approval policy.  Refreshing in the other
direction can overwrite a Plan or Goal that the tool just committed."
  (let ((session (che-agent-run-state-session run))
        (execution (che-agent-run-state-execution-session run)))
    (when (and session execution (not (eq session execution)))
      (setf (che-session-metadata execution)
            (copy-tree (che-session-metadata session))
            (che-session-updated-at execution)
            (che-session-updated-at session)))))

(defun che-agent--tool-event-payload (call &optional result)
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

(defun che-agent--publish-tool-event (run type call &optional result)
  "Publish lifecycle TYPE for CALL in RUN with optional RESULT."
  (let ((event
         (che-event-create
          :type type
          :session-id (che-agent--event-session-id run)
          :turn-id (che-agent-run-state-turn run)
          :task-id (plist-get call :id)
          :source 'tool
          :payload (che-agent--tool-event-payload call result)
          :subject call
          :context
          (delq nil
                (list
                 (cons 'step (che-agent-run-state-step run))
                 (when-let* ((task-id
                              (or (che-agent-run-state-task-id run)
                                  (when-let* ((session
                                               (che-agent-run-state-session run)))
                                    (che-work-plan--active-task-id session)))))
                   (cons 'agent_task_id task-id)))))))
    (cons event (che-event-publish event))))

(defun che-agent--publish-retry-refusal (run call refusal)
  "Publish bounded durable facts for unchanged CALL REFUSAL."
  (che-agent--emit
   run 'execution-retry-refused
   :tool (plist-get call :name)
   :fingerprint (plist-get refusal :fingerprint)
   :prior-evidence-id (plist-get refusal :prior-evidence-id)
   :repeat-count (plist-get refusal :repeat-count)
   :stop-reason (plist-get refusal :stop-reason)))

(defun che-agent--result-with-evidence-id (result evidence-id &optional call-id)
  "Prefix successful tool RESULT with scoped EVIDENCE-ID and report CALL-ID."
  (let* ((source (or result ""))
         (format-name
          (and (stringp source)
               (get-text-property 0 'che-tool-result-format source)))
         (text (concat (when evidence-id (format "Evidence ID: %s\n" evidence-id))
                       (when call-id (format "Progress call ID: %s\n" call-id))
                       source)))
    (if format-name
        (propertize text 'che-tool-result-format format-name)
      text)))

(defun che-agent--prepare-next-turn (run processed)
  "Let RUN append messages before a continued turn after PROCESSED."
  (when-let ((fn (che-agent-run-state-prepare-next-turn-fn run)))
    (let ((messages (funcall fn run processed)))
      (when (and (listp messages) messages)
        (setf (che-agent-run-state-messages run)
              (append (che-agent-run-state-messages run) messages))
        (che-agent--emit run 'prepared-next-turn
                          :messages messages)))))

(defun che-agent--options-for-turn (run)
  "Return the transport options for the current turn of RUN."
  (let ((base (copy-tree (or (che-agent-run-state-request-options run) nil)))
        (followup (che-agent-run-state-followup-request-options run)))
    (when (and (> (che-agent-run-state-step run) 1) followup)
      (cl-loop for (key value) on followup by #'cddr
               do (setq base (plist-put base key value))))
    (if (che-agent-budget-final-step-p
         (che-agent-run-state-max-steps run)
         (che-agent-run-state-step run))
        ;; The last step has to produce an answer, so it is offered no tools
        ;; to reach for.  Asking the model to stop calling tools works far
        ;; less reliably than not advertising any.
        (setq base (plist-put base :tools nil))
      (when (and (che-agent-run-state-native-tools run)
                 (null (plist-get base :tools))
                 (not
                  (null
                   (che-model-capabilities-tools
                    (che-model-capabilities-resolve
                     (che-agent-run-state-provider run)
                     (che-agent-run-state-model run)))))
                 (fboundp 'che-tool-caller-provider-tools))
        (let* ((snapshot (che-agent-run-state-capability-snapshot run))
               (tools (and snapshot
                           (che-run-capability-snapshot-tool-definitions
                            snapshot))))
          (when tools
            (setq base (plist-put base :tools tools))))))
    (when-let* ((snapshot (che-agent-run-state-capability-snapshot run)))
      (setq base
            (plist-put base :capability-snapshot-id
                       (che-run-capability-snapshot-id snapshot))))
    (when-let* ((connection (che-agent-run-state-connection-profile run)))
      (setq base
            (plist-put base :connection-profile (copy-tree connection))))
    (setq base
          (plist-put base :connection-session
                     (che-agent-run-state-session run)))
    (setq base (plist-put base :purpose "agent")
          base (plist-put base :task-id (che-agent-run-state-task-id run))
          base (plist-put base :run-id (che-agent-run-state-run-id run)))
    ;; Provider profiles and follow-up options may change budgets, never model
    ;; identity.  Pin last so no secondary option source can override the run.
    (plist-put base :model (che-agent-run-state-model run))))

(defun che-agent--context-selection (run)
  "Return RUN's request-time scoped context bundle."
  (let* ((session (che-agent-run-state-session run))
         (plan-session session)
         (session-id (and session (che-session-id session)))
         (task-id (che-agent-run-state-task-id run))
         (project-root
          (or (che-agent-run-state-project-root run)
              (and session (che-session-root-directory session))))
         (cwd (and session (che-session-working-directory session)))
         (requested-target (che-agent-run-state-context-target-path run))
         (target-path
          (or (and requested-target
                   (or (null cwd)
                       (che-work-context--inside-p requested-target cwd))
                   requested-target)
              cwd
              project-root))
         (turn-id (che-agent--turn-number run))
         (profile (che-agent-run-state-profile run))
         (profile-id
          (and profile (symbol-name (che-agent-profile-id profile))))
         (active-target (and session (che-work-target-active session)))
         (project-fragments
          (and session
               (che-project-context-fragments
                (list project-root cwd
                      (and target-path
                           (if (file-directory-p target-path)
                               target-path (file-name-directory target-path)))
                      (and active-target (che-work-target-root active-target)))
                session-id)))
         (work-target-ids
          (and active-target (list (che-work-target-id active-target))))
         (context (list :session-id session-id :turn-id turn-id
                        :task-id task-id :project-root project-root
                        :target-path target-path :profile-id profile-id
                        :work-target-ids work-target-ids))
         (notes (and session-id
                     (che-work-note-fragments session-id context)))
         (goal-fragment
          (and session
               (che-goal-context-fragment
                session
                (che-agent-run-state-goal-projection-revision run))))
         (plan-mode-fragment
          (and session (che-plan-mode-context-fragment session)))
         (plan-fragment
          (and plan-session
               (che-work-plan-context-fragment
                plan-session task-id
                (che-agent-run-state-work-plan-projection-revision run))))
         (runtime-fragment
          (and session
               (che-agent-run-state-capability-snapshot run)
               (che-session-runtime-context-fragment run)))
         (settings-fragments (che-settings-context-fragments))
         (window
          (che-context-window-for-model
           (che-agent-run-state-provider run)
           (che-agent-run-state-model run)
           (che-agent--options-for-turn run)))
         (max-chars
          (* 4 (+ (che-context-allocation-tokens 'resident-rules window)
                  (che-context-allocation-tokens 'project-notes window))))
         (bundle
          (che-context-bundle-build
           (append (seq-remove
                    (lambda (fragment)
                      (and (eq (che-context-fragment-source-kind fragment) 'agents-file)
                           (che-context-fragment-source-path fragment)))
                    (che-agent-run-state-context-fragments run))
                   project-fragments
                   settings-fragments
                   (and runtime-fragment (list runtime-fragment))
                   (and goal-fragment (list goal-fragment))
                   (and plan-mode-fragment (list plan-mode-fragment)) notes
                   (and plan-fragment (list plan-fragment)))
           :session-id session-id :turn-id turn-id :task-id task-id
           :project-root project-root :target-path target-path
           :profile-id profile-id :work-target-ids work-target-ids
           :max-chars (min che-work-context-max-projection-chars max-chars))))
    (setf (che-agent-run-state-last-context-bundle run) bundle)
    (when goal-fragment
      (setf (che-agent-run-state-goal-projection-revision run)
            (cdr (assq 'revision
                       (che-context-fragment-metadata goal-fragment)))))
    (when plan-fragment
      (setf (che-agent-run-state-work-plan-projection-revision run)
            (cdr (assq 'revision
                       (che-context-fragment-metadata plan-fragment)))))
    (che-agent--emit
     run 'context-bundle :digest (che-context-bundle-digest bundle)
     :selected-count (length (che-context-bundle-fragments bundle))
     :omitted-count (length (che-context-bundle-omitted bundle)))
    (let ((facts (che-settings-selection-facts bundle)))
      (che-agent--emit
       run 'settings-context-selected
       :selected (plist-get facts :selected)
       :omitted (plist-get facts :omitted)
       :selected-count (plist-get facts :selected-count)
       :omitted-count (plist-get facts :omitted-count)
       :truncated (plist-get facts :truncated)))
    bundle))

(defun che-agent--context-message (fragment)
  "Serialize one typed context FRAGMENT for a provider request."
  (make-che-message
   :id (concat "request-context:" (che-context-fragment-id fragment))
   :role :system
   :content (che-context-bundle-render
             (che-context-bundle-create :fragments (list fragment)))
   :timestamp (current-time)
   :metadata
   (list :ephemeral t :context-fragment-id (che-context-fragment-id fragment)
         :context-kind (che-context-fragment-kind fragment)
         :context-authority (che-context-fragment-authority fragment)
         :context-scope (che-context-fragment-scope fragment)
         :context-source-id (che-context-fragment-source-id fragment)
         :context-digest (che-context-fragment-digest fragment)
         :context-revision
         (alist-get 'revision (che-context-fragment-metadata fragment)))))

(defun che-agent--insert-context-messages (messages context-messages)
  "Place standing context before MESSAGES history and runtime facts after it."
  (pcase-let ((`(,systems ,rest)
               (che-context--partition-system-messages messages)))
    (let (standing runtime)
      (dolist (message context-messages)
        (if (eq 'runtime
                (plist-get (che-message-metadata message) :context-authority))
            (push message runtime)
          (push message standing)))
      (append systems (nreverse standing) rest (nreverse runtime)))))

(defun che-agent--refresh-tool-system-messages (run messages)
  "Rebuild request-only tool prompts in MESSAGES for the current RUN turn.

Native tool schemas are selected from the execution Session on every turn.
The textual contract must use that same menu; otherwise a plan created on an
earlier turn can leave the model reading obsolete instructions to create it
again even though the native create tool has already disappeared."
  (mapcar
   (lambda (message)
     (let ((base (and (che-message-p message)
                      (plist-get (che-message-metadata message)
                                 :tool-system-prompt-base))))
       (if (not (stringp base))
           message
         (let ((copy (copy-che-message message)))
           (setf (che-message-content copy)
                 (che-tool-caller-build-system-prompt
                  base
                  (che-agent-run-state-max-steps run)
                  (che-agent-run-execution-session run)
                  (concat che-agent--run-stage-system-note "\n\n"
                          che-agent--progress-system-note)
                  (plist-get (che-message-metadata message)
                             :tool-system-prompt-runtime-tail)))
           copy))))
   messages))

(defun che-agent--request-messages (run &optional request-tool-overhead compaction-continuation)
  "Return request context for RUN with scoped fragments and reminders.

The reminder is appended here rather than stored on the run: it describes
the step about to happen, so keeping it would leave a trail of stale
counts in the transcript and repeat them in every later request.  It goes
last because that is where a short instruction is actually noticed.
Context fragments are also request-only: durable notes and rules remain typed
state and are rebuilt after compaction instead of entering the transcript."
  (let* ((che-context-token-estimate-scale
          (che-context-budget-estimate-scale
           (che-agent-run-state-session run)
           (che-agent-run-state-provider run)
           (che-agent-run-state-model run)))
         (bundle
          (prog1 (che-agent--context-selection run)
            (che-log-timing-mark "context-select")))
         (context-messages
          (mapcar #'che-agent--context-message
                  (che-context-bundle-fragments bundle)))
         (context-overhead
          (che-context-total-tokens context-messages))
         (tool-overhead
          (prog1 (if (numberp request-tool-overhead)
                     (ceiling (* request-tool-overhead
                                 che-context-token-estimate-scale))
                   (or (che-context-budget--measure-tools) 0))
            (che-log-timing-mark "tool-budget")))
         (uncompacted-base
          (prog1
              (che-agent--refresh-tool-system-messages
               run (che-agent-run-state-messages run))
            (che-log-timing-mark "tool-prompt")))
         (base-messages
          (prog1
              (che-context-prepare-messages
               uncompacted-base
               (che-context-budget-compaction-limit
                (che-agent-run-state-provider run)
                (che-agent-run-state-model run)
                (che-agent--options-for-turn run)
                (+ context-overhead tool-overhead))
               (che-agent-run-state-session run)
               compaction-continuation)
            (che-log-timing-mark "budget-compact")))
         (messages
          (prog1 (che-agent--insert-context-messages
                  base-messages context-messages)
            (che-log-timing-mark "context-insert")))
         (context
          (prog1
              (che-context-budget-state
               messages
               (che-agent-run-state-provider run)
               (che-agent-run-state-model run)
               (che-agent--options-for-turn run)
               tool-overhead)
            (che-log-timing-mark "budget-base")))
         (reminders
          (delq nil
                (list (che-agent-budget-reminder
                       (che-agent-run-state-max-steps run)
                       (che-agent-run-state-step run))
                      (che-agent--work-plan-budget-reminder run)
                      (che-context-budget-reminder context)
                      (che-agent-progress-state-reminder
                       (che-agent-run-state-progress-state run))
                      (che-agent-progress-review-reminder
                       (che-agent-run-state-progress-state run))))))
    ;; Reported once per run rather than per step: it is a configuration
    ;; problem for a person to fix, and repeating it every step would bury
    ;; the run's own output.
    (when (and (= (che-agent-run-state-step run) 1)
               (che-context-budget-protected-overflow-p context))
      (message "%s" (che-context-budget-overflow-warning context)))
    (let* ((request-messages
            (if reminders
                (append messages
                        (mapcar (lambda (reminder)
                                  (make-che-message
                                   :id (che-session-new-message-id "budget")
                                   :role :system
                                   :content reminder
                                   :timestamp (current-time)))
                                reminders))
              messages))
           (request-state
            (che-context-budget-state
             request-messages
             (che-agent-run-state-provider run)
             (che-agent-run-state-model run)
             (che-agent--options-for-turn run)
             tool-overhead)))
      (che-log-timing-mark "budget-final")
      (che-context-budget-record-snapshot
       (che-agent-run-state-session run) request-state
       (che-agent-run-state-provider run) (che-agent-run-state-model run)
       :storage-observer (lambda (handle) (che-agent--observe-storage run handle 'budget)))
      (che-log-timing-mark "budget-record")
      (when (> (plist-get request-state :used)
               (plist-get request-state :usable))
        (error
         "Request context exceeds the usable model window (%d > %d tokens)"
         (plist-get request-state :used)
         (plist-get request-state :usable)))
      request-messages)))

(defun che-agent--dispatch (run)
  "Send the current RUN messages through the configured transport."
  (condition-case err
      (if (eq (che-agent-run-state-transport run) 'stream)
          (che-agent--dispatch-stream run)
        (che-agent--dispatch-sync run))
    (error
     (che-agent--emit run 'error :message (error-message-string err))
     (che-agent--finish run 'error (error-message-string err)))))

(defun che-agent--dispatch-sync (run)
  "Dispatch RUN through the request-response transport."
  (che-agent--dispatch-model run nil))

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

(defcustom che-agent-stream-publish-fraction 8
  "How far a reply may run unpublished, as a divisor of its length.

A piece publishes once the unpublished tail reaches the published length
divided by this, so short replies publish on every piece and long ones
back off.  Smaller values publish more often and copy more; a value below
one publishes every piece, at the cost this divisor exists to avoid."
  :type 'integer
  :group 'chat)

(cl-defstruct (che-agent-stream-text
               (:constructor che-agent--stream-text-create)
               (:copier nil))
  "Text arriving in pieces.
PUBLISHED is what consumers have been given; PENDING holds the pieces
since, in reverse arrival order, and PENDING-LENGTH their total."
  (published "")
  (pending nil)
  (pending-length 0))

(defun che-agent--stream-add (text piece)
  "Add PIECE to TEXT.  Return non-nil when TEXT is due to be published."
  (push piece (che-agent-stream-text-pending text))
  (cl-incf (che-agent-stream-text-pending-length text) (length piece))
  (or (not (integerp che-agent-stream-publish-fraction))
      (< che-agent-stream-publish-fraction 1)
      (>= (* che-agent-stream-publish-fraction
             (che-agent-stream-text-pending-length text))
          (length (che-agent-stream-text-published text)))))

(defun che-agent--stream-publish (text)
  "Fold what is pending in TEXT in, and return (DELTA . ALL).
DELTA is what this publication adds, ALL everything arrived so far.  A
single pending piece becomes the delta without being copied."
  (let* ((pending (che-agent-stream-text-pending text))
         (delta (cond ((null pending) "")
                      ((null (cdr pending)) (car pending))
                      (t (apply #'concat (nreverse pending))))))
    (setf (che-agent-stream-text-pending text) nil
          (che-agent-stream-text-pending-length text) 0)
    (unless (string-empty-p delta)
      (setf (che-agent-stream-text-published text)
            (concat (che-agent-stream-text-published text) delta)))
    (cons delta (che-agent-stream-text-published text))))

(defun che-agent--stream-all (text)
  "Return everything TEXT holds, publishing anything still pending."
  (cdr (che-agent--stream-publish text)))

(defun che-agent--dispatch-stream (run)
  "Dispatch RUN through the streaming transport."
  (che-agent--dispatch-model run t))

(defun che-agent--publish-model-delta (run type text-state piece)
  "Publish PIECE for RUN as TYPE using TEXT-STATE batching."
  (when (and (stringp piece) (not (string-empty-p piece))
             (che-agent--stream-add text-state piece))
    (let ((published (che-agent--stream-publish text-state)))
      (if (eq type 'stream-reasoning)
          (che-agent--emit run type
                            :text (car published)
                            :reasoning (cdr published))
        (che-agent--emit run type
                          :text (car published)
                          :content (cdr published))))))

(defun che-agent--flush-model-delta (run type text-state)
  "Flush any unpublished tail in TEXT-STATE for RUN as TYPE."
  (let* ((published (che-agent--stream-publish text-state))
         (delta (car published)))
    (unless (string-empty-p delta)
      (if (eq type 'stream-reasoning)
          (che-agent--emit run type
                            :text delta
                            :reasoning (cdr published))
        (che-agent--emit run type
                          :text delta
                          :content (cdr published))))))

(defun che-agent--transient-model-error-p (message &optional class)
  "Return non-nil when transport CLASS or unclassified MESSAGE is retryable.
A request timeout has unknown computation cost and never triggers replay."
  (if class
      (memq class '(dns connect tls mid-stream-close idle-timeout http-5xx))
    (and (stringp message)
         (not (string-match-p
               "timed? out\\|timeout\\|stalled\\|exited abnormally with code 28\\b"
               (downcase message)))
         (string-match-p
          (concat
           "\\(?:exited abnormally with code "
           "\\(?:6\\|7\\|16\\|18\\|35\\|52\\|55\\|56\\|92\\)\\b"
           "\\|connection reset\\|connection refused\\|temporary failure"
           "\\|closed mid-stream"
           "\\|connection broken\\|cannot resolve\\|cannot connect"
           "\\|tls negotiation\\)")
          (downcase message)))))

(defun che-agent--transport-retry-delay (attempt)
  "Return the nonnegative retry delay for zero-based ATTEMPT."
  (let* ((delays (seq-filter
                  (lambda (delay) (and (numberp delay) (>= delay 0)))
                  che-agent-model-transport-retry-delays))
         (delay (or (nth attempt delays) (car (last delays)) 0)))
    (float delay)))

(defun che-agent--materialize-provider-result (run result)
  "Bind transient provider artifacts in RESULT to RUN and return a safe copy."
  (let ((parts (plist-get result :provider-parts)))
    (if (null parts)
        result
      (let* ((session (che-agent-run-state-session run))
             (session-id (and session (che-session-id session)))
             (run-id (che-agent-run-state-run-id run))
             (content (or (plist-get result :content) ""))
             (provider-text (che-content-provider-parts-text parts)))
        (unless (and session-id run-id)
          (error "Provider artifacts require durable session and run identity"))
        (unless (equal provider-text content)
          (error "Provider content parts disagree with response text"))
        (let ((safe (copy-tree result)))
          (cl-remf safe :provider-parts)
          (setq safe
                (plist-put
                 safe :content-parts
                 (che-content-materialize-provider-parts
                  parts session-id run-id)))
          ;; Diagnostics already own the raw wire body.  Keeping another copy
          ;; here would place base64 output in durable run/session metadata.
          (plist-put safe :raw-response nil))))))

(defun che-agent--accept-completed-model-result
    (run stream stream-content stream-reasoning payload request-id)
  "Admit completed PAYLOAD after RUN's owned publication boundary."
  (unless (che-agent-ending-p run)
    (condition-case err
        (let* ((session (che-agent-run-state-session run))
               (store (and session (che-session-storage session))))
          (if (not (and store (che-session-store-publication store)))
              (che-agent--commit-completed-model-result
               run stream stream-content stream-reasoning payload request-id)
            (let ((owned (che-session-store--copy-detached payload))
                  (owned-request (che-session-store--copy-detached request-id))
                  (step (che-agent-run-state-step run)))
              (che-agent--set-phase run 'result-ready)
              (che-agent--after-publication
               run 'model-result
               (lambda ()
                 (when (= step (che-agent-run-state-step run))
                   (che-agent--accept-completed-model-result
                    run stream stream-content stream-reasoning
                    owned owned-request)))))))
      (error
       (let ((message (error-message-string err)))
         (che-agent--emit run 'error :message message)
         (che-agent--finish run 'error message))))))

(defun che-agent--commit-completed-model-result
    (run stream stream-content stream-reasoning payload request-id)
  "Persist and continue admitted model PAYLOAD for RUN."
  (condition-case err
      (let* ((incoming (plist-get payload :result))
             (result
              (che-agent--materialize-provider-result run incoming)))
        ;; Normalized model results omit wire bodies; opt-in diagnostics own them.
        (setf (che-agent-run-state-raw-request run)
              (plist-get incoming :raw-request)
              (che-agent-run-state-raw-response run)
              (plist-get incoming :raw-response))
        (che-context-budget-record-provider-usage
         (che-agent-run-state-session run)
         (che-agent-run-state-provider run)
         (che-agent-run-state-model run)
         (or (plist-get payload :usage)
             (plist-get result :usage))
         :storage-observer (lambda (handle) (che-agent--observe-storage run handle 'provider-usage)))
        (che-agent--set-phase run 'result-ready)
        (when stream
          (che-agent--flush-model-delta run 'stream-chunk stream-content)
          (che-agent--flush-model-delta run 'stream-reasoning stream-reasoning)
          (che-agent--emit
           run 'stream-result
           :content (plist-get result :content)
           :reasoning (plist-get result :reasoning)
           :native result))
        (unless (che-agent-run-state-raw-request run)
          (setf (che-agent-run-state-raw-request run)
                (plist-get result :raw-request)))
        (unless (che-agent-run-state-raw-response run)
          (setf (che-agent-run-state-raw-response run)
                (plist-get result :raw-response)))
        (if (che-agent--durable-intervention-p run)
            (let ((response-ref
                   (format "response-%s-%d"
                           (che-agent-run-state-run-id run)
                           (che-agent-run-state-step run))))
              ;; The full result content is committed once by the owned result
              ;; payload job, then this Run's checkpoint is committed in the same
              ;; Session write order, and only then may this Run parse the
              ;; response or dispatch any effect.
              (che-run-intervention-persist-response-async
               (che-agent-run-state-session run)
               (che-agent-run-state-run-id run)
               (che-agent-run-state-step run)
               response-ref request-id
               (che-agent-run-state-provider run)
               (che-agent-run-state-model run) result
               (lambda (_descriptor &rest _settled)
                 (setf (che-agent-run-state-pending-response-ref run)
                       response-ref)
                 (che-agent--reach-intervention-boundary
                  run 'response-ready
                  'response-persisted-before-parse 'parse-response
                  (lambda ()
                    (let ((rebuilt
                           (che-run-intervention-response-result
                            (che-agent-run-state-session run)
                            response-ref)))
                      (unless rebuilt
                        (error "Pending Agent response is missing: %s"
                               response-ref))
                      (setq rebuilt
                            (plist-put
                             (plist-put rebuilt :raw-request
                                        (che-agent-run-state-raw-request run))
                             :raw-response
                             (che-agent-run-state-raw-response run)))
                      (che-agent--handle-result run rebuilt)))
                  :response-ref response-ref))
               nil (lambda (handle)
                     (che-agent--observe-storage run handle 'response))))
          (che-agent--handle-result run result)))
    (error
     (let ((message (error-message-string err)))
       (che-agent--emit run 'error :message message)
       (che-agent--finish run 'error message)))))

(cl-defun che-agent--dispatch-model (run stream &optional retry-attempt)
	  "Dispatch RUN through the unified model runtime using STREAM when non-nil.
RETRY-ATTEMPT counts transport retries for this one model turn."
          (when (che-agent-run-state-context-preparation-handle run)
            (cl-return-from che-agent--dispatch-model nil))
	  (when-let ((blocker (che-agent--requirement-blocker run)))
	    (che-agent--block-for-requirement run blocker)
	    (cl-return-from che-agent--dispatch-model nil))
	  (unless retry-attempt
	    (setf (che-agent-run-state-stream-resume-attempts run) 0))
	  (let* ((options (plist-put (che-agent--options-for-turn run) :stream stream))
		 (timeout (che-llm--request-timeout
			   (list :connection-profile (plist-get options :connection-profile))
			   options))
		 (content (che-agent--stream-text-create))
		 (reasoning (che-agent--stream-text-create))
		 (received-payload nil)
		 (request-id nil)
		 (attempt (or retry-attempt 0))
		 (tool-overhead
		  (che-context-budget-measure-tool-schemas
		   (plist-get options :tools)))
         (session (che-agent-run-state-session run))
         (run-id (che-agent-run-state-run-id run))
         (step (che-agent-run-state-step run))
         (request-messages
          (condition-case pending
              (prog1
                  (che-agent--request-messages
                   run tool-overhead
                   (when session
                     (lambda (published)
                       (when (eq published (che-agent-run-state-context-preparation-handle run))
                         (setf (che-agent-run-state-context-preparation-handle run) nil)
                         ;; The owned continuation runs after adoption, before handle notification.
                         (when (and (che-session-store-handle-published published)
                                    (eq session (che-agent-run-state-session run))
                                    (equal run-id (che-agent-run-state-run-id run))
                                    (= step (che-agent-run-state-step run))
                                    (not (che-agent-run-state-cancelled run))
                                    (not (che-agent-ending-p run)))
                           (che-agent--dispatch-model run stream retry-attempt))))))
                (che-log-timing-mark "budget"))
            (che-context-compaction-pending
             (let ((handle (cadr pending)))
               (setf (che-agent-run-state-context-preparation-handle run) handle)
               (che-agent--set-phase run 'preparing)
               (che-agent--observe-storage run handle 'context-compaction))
             (cl-return-from che-agent--dispatch-model nil)))))
	    (let ((dispatch (lambda ()
			      (setf (che-agent-run-state-handle run) nil)
			      (che-agent--set-phase
			       run 'model-request
			       (and (numberp timeout) (> timeout 0)
				    (<= (* 1000 timeout)
					che-requirement-safe-checkpoint-max-horizon-ms)
				    (+ (round (* 1000 (float-time))) (round (* 1000 timeout))))
			       (and (numberp timeout) (> timeout 0)
				    (<= (* 1000 timeout)
					che-requirement-safe-checkpoint-max-horizon-ms)
				    'model-timeout))
			      (let ((request-handle
				     (che-model-request-events
				      (che-agent-run-state-provider run)
				      request-messages
				      (lambda (event)
					(unless (che-agent-run-state-cancelled run)
					  (let ((payload (che-model-event-payload event)))
					    (pcase (che-model-event-type event)
					      ('started
					       (setq request-id (che-model-event-request-id event))
					       (che-agent--emit
						run 'model-request-started
						:provider (che-model-event-provider event)
						:model (che-model-event-model event)
						:request-id (che-model-event-request-id event)
						:snapshot-id
						(when-let* ((snapshot
							     (che-agent-run-state-capability-snapshot run)))
						  (che-run-capability-snapshot-id snapshot))))
					      ('text-delta
					       (setq received-payload t)
					       (when stream
						 (che-agent--publish-model-delta
						  run 'stream-chunk content (plist-get payload :delta))))
					      ('reasoning-delta
					       (setq received-payload t)
					       (when stream
						 (che-agent--publish-model-delta
						  run 'stream-reasoning reasoning
						  (plist-get payload :delta))))
					      ('tool-call-delta
					       (setq received-payload t)
					       (che-agent--emit run 'model-tool-call-delta
								:delta payload))
					      ('usage
					       (setq received-payload t)
					       (che-agent--emit run 'model-usage :usage payload))
					      ('completed
					       (che-agent--accept-completed-model-result
						run stream content reasoning payload request-id))
					      ('error
					       (let ((message (plist-get payload :message))
						     (class (plist-get payload :class)))
						 (cond
						  ((and (not received-payload)
							che-agent-overflow-recovery
							(che-context-overflow-error-p message)
							(not (che-agent-overflow-recovered-p run)))
						   ;; The request was inside our estimate but not inside the
						   ;; model's window, and nothing was executed.  Compaction is
						   ;; local state, so it is still available: make the request
						   ;; small enough and send it once more.
						   (che-agent--mark-overflow-recovered run)
						   (che-agent--emit
						    run 'model-retry
						    :attempt (1+ attempt)
						    :reason 'context-overflow
						    :message (truncate-string-to-width message 256 nil nil t))
						   (che-agent-recover-context-overflow
						    run
						    (lambda ()
						      (unless (or (che-agent-run-state-cancelled run)
								  (che-agent-ending-p run))
							(che-agent--dispatch-model run stream (1+ attempt))))
						    (lambda (why)
						      (unless (or (che-agent-run-state-cancelled run)
								  (che-agent-ending-p run))
							(che-agent--finish
							 run 'error
							 (format "%s (%s)" message why))))))
						  ((and (not received-payload)
							(< attempt che-agent-model-transport-retries)
							(che-agent--transient-model-error-p message class))
						   (let* ((retry (1+ attempt))
							  (delay (che-agent--transport-retry-delay attempt)))
						     (che-agent--set-phase
						      run 'retry-wait
						      (+ (round (* 1000 (float-time)))
							 (round (* 1000 delay)))
						      'retry-delay)
						     (che-agent--emit
						      run 'model-retry :attempt retry
						      :delay-seconds delay
						      :message (truncate-string-to-width
								message 256 nil nil t))
						     (setf
						      (che-agent-run-state-handle run)
						      (run-at-time
						       delay nil
						       (lambda ()
							 (unless (or (che-agent-run-state-cancelled run)
								     (che-agent-ending-p run))
							   (che-agent--dispatch-model
							    run stream retry)))))))
						  ((and received-payload
							(< (che-agent-run-state-stream-resume-attempts run)
							   che-agent-model-stream-resume-retries)
							(che-agent--transient-model-error-p message class))
						   ;; The turn already streamed partial content, so the
						   ;; no-payload retry above no longer applies.  Re-send
						   ;; the turn from scratch instead: nothing was recorded
						   ;; and tools only run after a turn completes, so the
						   ;; only cost of the second attempt is its tokens.
						   (setf (che-agent-run-state-stream-resume-attempts run)
							 (1+ (che-agent-run-state-stream-resume-attempts
							      run)))
						   (let ((delay (che-agent--transport-retry-delay
								 (che-agent-run-state-stream-resume-attempts
								  run))))
						     (che-agent--set-phase
						      run 'retry-wait
						      (+ (round (* 1000 (float-time)))
							 (round (* 1000 delay)))
						      'retry-delay)
						     (che-agent--emit
						      run 'model-retry
						      :attempt (che-agent-run-state-stream-resume-attempts
								run)
						      :resume t
						      :delay-seconds delay
						      :message (truncate-string-to-width
								message 256 nil nil t))
						     (setf
						      (che-agent-run-state-handle run)
						      (run-at-time
						       delay nil
						       (lambda ()
							 (unless (or (che-agent-run-state-cancelled run)
								     (che-agent-ending-p run))
							   (che-agent--dispatch-model
							    run stream attempt)))))))
						  (t
						   (che-agent--emit run 'error :message message)
						   (che-agent--finish run 'error message)))))))))
				      options)))
				;; A synchronous error callback may already have installed a retry timer.
				(when (and (null (che-agent-run-state-handle run))
					   (not (che-agent-ending-p run)))
				  (setf (che-agent-run-state-handle run) request-handle)))
			      )))
	      (if (not (che-agent--durable-intervention-p run))
		  (funcall dispatch)
		(let* ((session (che-agent-run-state-session run))
		       (record (che-run-intervention-current
				session (che-agent-run-state-run-id run)))
		       (base-id (format "%s:%d:transport:%d"
					(che-agent-run-state-run-id run)
					(che-agent-run-state-step run) attempt)))
		  (setf (che-agent-run-state-intervention-continuation run) dispatch
			(che-agent-run-state-intervention-boundary-id run) base-id)
		  (che-agent--settle-intervention-boundary
		   run 'model-request 'before-model-request 'dispatch-model dispatch base-id
		   :response-ref (che-run-intervention-response-ref record)
		   :effect-plan-ref (che-run-intervention-effect-plan-ref record)
		   :tool-batch-id (che-run-intervention-tool-batch-id record)))))))

(defun che-agent--collect-tool-calls (result content)
  "Return tool calls from native RESULT or MDP CONTENT."
  (let ((native (plist-get result :tool-calls)))
    (che-agent-ensure-tool-call-ids
     (cond
      ((and native (listp native) native) native)
      (t (che-tool-caller-parse content))))))

(defun che-agent--append-message (run message)
  "Append MESSAGE to RUN transcript."
  (setf (che-agent-run-state-messages run)
        (append (che-agent-run-state-messages run) (list message)))
  (che-agent--emit run 'message-appended :message message))

(defun che-agent--turn-number (run)
  "Return which turn of the session RUN belongs to.

Counted from the user messages on the session, so it is the session's
numbering rather than a counter of the loop's own that would restart with
every run.  Settled on first use and kept: incorporation adds a user message
while the run is going, and counting again afterwards would file the rest
of this turn under the next one."
  (or (che-agent-run-state-turn run)
      (setf (che-agent-run-state-turn run)
            (let ((session (che-agent-run-state-session run)))
              (if session
                  (max 1 (seq-count (lambda (message)
                                      (eq (che-message-role message) :user))
                                    (che-session-messages session)))
                1)))))

(defun che-agent--make-assistant-message
    (run content calls raw-request raw-response &optional continues content-parts)
  "Build the assistant transcript message for RUN.

CONTINUES marks a tool-free reply that cannot settle the run yet.

Stamped where it is made.  Nothing stamped these before -- the stamping
API existed and only tests called it -- so a multi-round run reached disk
as a flat list of messages and the display had to infer turns and steps
from roles, which cannot tell an intermediate step from a final answer."
  (che-transcript-stamp
   (make-che-message
    :id (che-session-new-message-id
         (format "assistant-step-%d" (che-agent-run-state-step run)))
    :role :assistant
    :content content
    :content-parts
    (when content-parts
      (che-content-parts-reconcile-text content-parts content))
    :tool-calls calls
    :raw-request raw-request
    :raw-response raw-response
    :timestamp (current-time))
   :turn (che-agent--turn-number run)
   :step (che-agent-run-state-step run)
   ;; Tool calls or an open completion barrier mean the run continues, so
   ;; this is a step and not the answer.
   :category (if (or calls continues) 'ai-progress 'ai-final)
   :work (and (or calls continues) 'message)))

(defun che-agent--make-tool-message
    (run call result-text &optional content-parts)
  "Build a :tool transcript message for CALL, RESULT-TEXT and CONTENT-PARTS."
  (let* ((id (che-agent-tool-call-id call))
         (name (plist-get call :name))
         (source (string-trim-right (or result-text "")))
         (bounded (che-tool-caller-truncate-result source))
         (format-name
          (and (stringp result-text)
               (<= (length source) che-tool-caller-result-max-chars)
               (get-text-property
                0 'che-tool-result-format result-text))))
    (che-transcript-stamp
     (make-che-message
      :id (che-session-new-message-id (format "tool-%s" id))
      :role :tool
      :content bounded
      :content-parts
      (che-content-parts-with-text content-parts bounded)
      :timestamp (current-time)
      :metadata (append (list :tool-call-id id :name name)
                        (when format-name
                          (list :content-format format-name))))
     :turn (che-agent--turn-number run)
     :step (che-agent-run-state-step run)
     :category 'ai-progress
     :work 'tool-result)))

(defun che-agent--resource-conflict-p (left right)
  "Return non-nil when resource accesses LEFT and RIGHT conflict."
  (or (plist-get left :exclusive)
      (plist-get right :exclusive)
      (and (equal (plist-get left :resource)
                  (plist-get right :resource))
           (or (eq (plist-get left :mode) 'write)
               (eq (plist-get right :mode) 'write)))))

(defun che-agent--accesses-conflict-p (left right)
  "Return non-nil when access lists LEFT and RIGHT conflict."
  (seq-some
   (lambda (a)
     (seq-some (lambda (b) (che-agent--resource-conflict-p a b))
               right))
   left))

(defun che-agent--tool-execution-context (run)
  "Return the immutable execution context passed to tools for RUN."
  (list
   :session-id
   (and (che-agent-run-state-session run)
        (che-session-id (che-agent-run-state-session run)))
   :turn-id (che-agent-run-state-turn run)
   :task-id (che-agent-run-state-task-id run)
   :run-id (che-agent-run-state-run-id run)
   :run-revision (che-agent-run-state-step run)
   :provider (che-agent-run-state-provider run)
   :model (che-agent-run-state-model run)
   :project-root (che-agent-run-state-project-root run)
   :connection-profile
   (copy-tree (che-agent-run-state-connection-profile run))
   :request-options (che-agent--options-for-turn run)
   :kernel-tool-definitions (vector che-agent--run-stage-control-tool che-agent--progress-control-tool)
   :capability-snapshot (che-agent-run-state-capability-snapshot run)
   :capability-snapshot-id
   (when-let* ((snapshot (che-agent-run-state-capability-snapshot run)))
     (che-run-capability-snapshot-id snapshot))
   :read-set (che-agent-run-state-read-set run)))

(defun che-agent--inspect-tool-call (run call &optional preflight)
  "Inspect CALL in RUN's frozen route.
When PREFLIGHT is non-nil, reject live capability drift as well."
  (let ((context (che-agent--tool-execution-context run))
        (execution-session (che-agent-run-execution-session run))
        (state-session (che-agent-run-state-session run)))
    (if preflight
        (che-tool-caller-preflight-call
         call execution-session context state-session)
      (che-tool-caller-inspect-call
       call context execution-session state-session))))

(defun che-agent--defer-tool-result-publication (run arguments admit)
  "Retain completed tool ARGUMENTS until RUN's current publication settles.
ADMIT only stages result storage; its own committed continuation owns effects.
Return non-nil when deferred. Failed publication or Run cancellation closes it."
  (let* ((session (che-agent-run-state-session run))
         (store (and session (che-session-storage session)))
         (publication (and store (che-session-store-publication store))))
    (when publication
      (let ((owned (che-session-store--copy-detached arguments))
            (closed nil)
            (handle (che-session-store-candidate-handle publication)))
        (che-session-store-handle-then
         handle
         (lambda (settled)
           (unless closed
             (setq closed t)
             (let ((input (prog1 owned (setq owned nil))))
               (unless (or (che-agent-ending-p run)
                           (che-agent-run-state-cancelled run))
                 (if (and (che-session-store-handle-published-p settled)
                          (not (che-session-store-handle-reason settled))
                          (not (che-session-store-frozen-p store))
                          (eq store (gethash (che-session-store-key store)
                                            che-session-store--stores)))
                     (apply admit input)
                   (che-agent--observe-storage run settled 'tool-result-predecessor))))))))
      t)))

(defun che-agent--observe-storage (run handle &optional stage)
  "Observe Agent-owned HANDLE failures without authorizing an external effect."
  (when (che-session-store-handle-p handle)
    (che-session-store-handle-then
     handle
     (lambda (result)
       (when (and (not (che-agent-ending-p run))
                  (or (not (che-session-store-handle-committed-p result))
                      (che-session-store-handle-reason result)))
         (che-agent--finish
          run 'error
          (list :kind 'storage-failed
                :storage-stage stage
                :storage-status (che-session-store-handle-status result)
                :storage-reason (or (che-session-store-handle-reason result)
                                    (che-session-store-handle-value result))
                :storage-operation-id (che-session-store-handle-id result)))))))
  handle)

(defun che-agent--execute-calls-async
    (run calls observer callback &optional continuation)
  "Schedule CALLS for RUN and invoke CALLBACK with ordered results.
Only asynchronous, non-conflicting calls overlap. Writes and calls that
need approval carry exclusive accesses and therefore remain serialized."
  (che-agent--set-phase run 'tool-batch)
  (let* ((count (length calls))
         (batch-id (or (plist-get continuation :batch-id)
                       (format "%s:%d" (che-agent-run-state-run-id run)
                               (che-agent-run-state-step run))))
         (durable-batch (che-agent--durable-intervention-p run))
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
         (pending-ids (mapcar #'che-agent-tool-call-id pending-calls))
         (pending (cl-loop for call in calls
                           for index from 0
                           when (or (null continuation)
                                    (member (che-agent-tool-call-id call)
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
         (ready-dispatches nil)
         (dispatch-boundary-pending nil)
         (begin-fn nil)
         (pump-fn nil))
    (setq
     report-fn
     (lambda ()
       (unless reported
         (setq reported t)
         (che-agent--set-phase run 'result-ready)
         (che-agent--emit run 'tool-batch-end
                           :count finished
                           :cancelled cancelled
                           :blocked (and blocked t)
                           :blocker-id
                           (and blocked
                                (che-requirement-intake-id blocked)))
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
            (when (che-agent--accesses-conflict-p
                   accesses (plist-get job :accesses))
              (setq conflict t)))
          running)
         conflict))
     complete-fn
     (lambda (index call result &optional refusal reported-error retry-refused)
       (condition-case err
        (unless (or (che-agent-ending-p run)
                   (che-agent-run-state-cancelled run)
                   (che-agent--defer-tool-result-publication
                    run (list index call result refusal reported-error retry-refused)
                    complete-fn))
           (let* ((completed-job (gethash index running))
              ;; `failed' is the display and failure-ledger outcome: it covers a
              ;; refusal and an execution outcome alike.  Only `refusal' counts
              ;; toward stagnation, and it is structured, never matched from
              ;; result text.
              (failed (or refusal reported-error
                          (che-agent--result-failed-p result))))
         (unless (or failed
                     (null (che-agent-run-state-session run)))
           (condition-case err
               (aset progresses index
                     (che-checkpoint-tool-change-status
                      (che-agent-run-state-session run)
                      (che-agent-run-state-turn run)
                      call))
             (error
              (setq refusal (che-agent--refusal
                             'boundary 'progress-observation)
                    result
                    (format "Tool progress observation failed: %s"
                            (error-message-string err))))))
         (unless (or failed
                     (null (che-agent-run-state-session run)))
           (condition-case err
               (che-checkpoint-complete-tool
                (che-agent-run-state-session run)
                (che-agent-run-state-turn run)
                call)
             (error
              (setq refusal (che-agent--refusal
                             'boundary 'checkpoint-ownership)
                    result
                    (format "Tool changed files but checkpoint ownership failed: %s"
                            (error-message-string err))))))
         (unless (aref results index)
           (when (che-content-tool-output-p result)
             (setq result (che-content-tool-output-validate result))
             (aset content-parts index
                   (che-content-tool-output-parts result))
             (setq result (che-content-tool-output-text result)))
           (aset results index result)
           (aset refusals index refusal)
           (aset failures index (and failed t))
           (unless failed
             (che-agent--synchronize-execution-session run))
           (unless failed
             (che-agent--request-tool-capability-refresh run call))
           (when (and (not failed)
                      (che-agent-run-state-session run)
                      (fboundp 'che-code-session-project-root)
                      (fboundp 'che-repo-map-update-tool-call))
             (when-let* ((root
                          (che-code-session-project-root
                           (che-agent-run-state-session run))))
               (che-repo-map-update-tool-call root call)))
           (let* ((raw-result result)
                  (lifecycle
                   (che-agent--publish-tool-event run 'post-tool call result))
                  (evidence-id
                   (and (not failed)
                        (che-agent-run-state-session run)
                        (che-event-id (car lifecycle)))))
             (unless failed
               (aset results index
                     (che-agent--result-with-evidence-id
                      result evidence-id
                      (unless (eq (che-agent--progress-tool-kind call nil
                                   (aref progresses index)) 'neutral)
                        (che-agent-tool-call-id call)))))
             (when (and failed (not retry-refused))
               (let ((tool (or (plist-get completed-job :tool)
                               (che-tool-caller-call-tool call)))
                     (accesses
                      (or (plist-get completed-job :accesses)
                          (che-tool-caller--preparation-failure-accesses call)))
                     (snapshot (che-agent-run-state-capability-snapshot run)))
                 (che-agent-failure-record
                  (che-agent--failure-state run)
                  call tool accesses raw-result
                  (che-event-id (car lifecycle))
                  (and snapshot (che-run-capability-snapshot-id snapshot))))))
           (che-agent--hook-all
            'che-plugin-after-tool-call-functions run call result)
           (let ((advance
                  (lambda (_call)
                    (unless (or cancelled (che-agent-ending-p run)
                                (che-agent-run-state-cancelled run))
                      (remhash index running)
                      (cl-incf finished)
                      (setq boundary-required t)
                      (unless pumping (funcall pump-fn))))))
             (if durable-batch
                 (che-agent--observe-storage
                  run
                  (che-run-intervention-finish-tool-call
                   (che-agent-run-state-session run)
                   (che-agent-run-state-run-id run)
                   batch-id (che-agent-tool-call-id call)
                   (if failed 'failed 'succeeded) (aref results index)
                   :execution-id
                   (when-let ((handle (plist-get completed-job :handle)))
                     (che-tool-caller-handle-execution-id handle))
                   :content-parts (aref content-parts index)
                   :committed-continuation advance))
               (funcall advance nil))))))
         (error
          (che-agent--finish
           run 'error (list :kind 'tool-result-admission-failed
                            :cause (error-message-string err))))))
     launch-fn
     (lambda (entry initial-inspection)
       (let* ((index (car entry))
              (initial-call (plist-get initial-inspection :call))
              (display-index (1+ index))
              (lifecycle (che-agent--publish-tool-event
                          run 'pre-tool initial-call))
              (lifecycle-event (car lifecycle))
              (lifecycle-outcome (cdr lifecycle))
              (effective-inspection
               (che-agent--inspect-tool-call
                run (che-event-subject lifecycle-event) t))
              (preparation-error (plist-get effective-inspection :error))
              (prepared-tool (plist-get effective-inspection :tool))
              (call (plist-get effective-inspection :call))
              (accesses (plist-get effective-inspection :accesses))
              blocked
              (snapshot (che-agent-run-state-capability-snapshot run))
              (idempotency
               (che-tool-caller-inspection-idempotency effective-inspection))
              retry-refusal
              plan-mode-refusal)
         (puthash index (list :call call :tool prepared-tool
                              :accesses accesses :handle nil
                              :idempotency idempotency)
                  running)
         (cond
          ((not (che-event-allowed-p lifecycle-outcome))
           (let ((text (or (plist-get lifecycle-outcome :reason)
                           "Tool execution was blocked by runtime policy")))
             (funcall complete-fn index call text
                      (che-agent--refusal
                       'authorization 'runtime-policy text)
                      t)))
          (preparation-error
           (let* ((text (plist-get effective-inspection :error-text))
                  (refusal
                   (che-tool-caller--error-type-refusal
                    (plist-get effective-inspection :error-type) text)))
             (funcall observer
                      (list :type 'tool-error
                            :tool (plist-get call :name)
                            :index display-index
                            :call-id (che-agent-tool-call-id call)
                            :error-type
                            (plist-get effective-inspection :error-type)
                            :refusal refusal
                            :result-summary
                            (che-tool-caller--compact-text text)))
             (funcall complete-fn index call text refusal t)))
          ((and (listp
                 (setq blocked
                       (che-agent--hook-until
                        'che-plugin-before-tool-call-functions
                        run call)))
                (plist-get blocked :block))
           (let ((text (or (plist-get blocked :reason)
                           "Tool execution was blocked")))
             (funcall complete-fn index call text
                      (che-agent--refusal
                       'authorization 'plugin-block text)
                      t)))
          ((setq retry-refusal
                 (che-agent-failure-check-retry
                  (che-agent--failure-state run)
                  call prepared-tool accesses
                  (and snapshot
                       (che-run-capability-snapshot-id snapshot))))
           (che-agent--publish-retry-refusal run call retry-refusal)
           (when-let ((hint (plist-get retry-refusal :recovery-hint)))
             (setf (che-agent-progress-state-reminder
                    (che-agent-run-state-progress-state run))
                   (concat "[unchanged retry recovery required]\n" hint)))
           (let ((text (plist-get retry-refusal :text)))
             (funcall complete-fn index call text
                      (che-agent--refusal
                       'authorization 'unchanged-retry text)
                      t t)))
          ((setq plan-mode-refusal
                 (che-plan-mode-check-call
                  (che-agent-run-state-session run) call))
           (funcall complete-fn index call plan-mode-refusal
                    (che-agent--refusal
                     'authorization 'plan-mode plan-mode-refusal)
                    t))
          (t
           (let ((fail-dispatch
                  (lambda (err)
                    (funcall complete-fn index call
                             (format "Tool checkpoint failed: %s"
                                     (error-message-string err))
                             (che-agent--refusal
                              'boundary 'checkpoint-capture
                              (error-message-string err))
                             t))))
             (condition-case err
                 (let ((dispatch
                        (lambda ()
                          (unless (or cancelled (che-agent-ending-p run)
                                      (che-agent-run-state-cancelled run))
                            (condition-case dispatch-err
                                (progn
                                  (when (che-agent-run-state-session run)
                                    (che-checkpoint-before-tool
                                     (che-agent-run-state-session run)
                                     (che-agent-run-state-turn run)
                                     call))
                                  (let ((handle
                                         (che-tool-caller-execute-async
                                          call
                                          (che-agent-run-execution-session run)
                                          (lambda (event)
                                            (unless (or (che-agent-ending-p run)
                                                        (che-agent-run-state-cancelled run))
                                              (let ((indexed (copy-tree event)))
                                                (setq indexed
                                                      (plist-put indexed :index display-index))
                                                (setq indexed
                                                      (plist-put indexed :call-id
                                                                 (che-agent-tool-call-id call)))
                                                ;; The refusing layer reports the class with the
                                                ;; call it refused; the completion callback then
                                                ;; reads it instead of classifying result text.
                                                (when-let ((refusal
                                                            (plist-get event :refusal)))
                                                  (aset refusals index refusal))
                                                (funcall observer indexed))))
                                          (lambda (result)
                                            (unless (or (che-agent-ending-p run)
                                                        (che-agent-run-state-cancelled run))
                                              (funcall complete-fn
                                                       index call result
                                                       (aref refusals index))))
                                          (lambda (result)
                                            (unless (or (che-agent-ending-p run)
                                                        (che-agent-run-state-cancelled run))
                                              (funcall complete-fn
                                                       index call result
                                                       (aref refusals index) t)))
                                          (che-agent--tool-execution-context run)
                                          (che-agent-run-state-session run))))
                                    (when-let* ((job (gethash index running)))
                                      (puthash index (plist-put job :handle handle) running))
                                    (when-let* ((execution-id
                                                 (and durable-batch
                                                      (che-tool-caller-handle-execution-id
                                                       handle))))
                                      (che-agent--observe-storage
                                       run (che-run-intervention-attach-tool-execution
                                       (che-agent-run-state-session run)
                                       (che-agent-run-state-run-id run)
                                       batch-id
                                       (che-agent-tool-call-id call)
                                       execution-id)))))
                              (error
                               (funcall fail-dispatch dispatch-err)))))))
                   (if durable-batch
                       (che-agent--observe-storage
                        run
                        (che-run-intervention-start-tool-call
                         (che-agent-run-state-session run)
                         (che-agent-run-state-run-id run) batch-id
                         (che-agent-tool-call-id call) idempotency nil
                         :committed-continuation
                         (lambda (_call)
                           (unless (or cancelled (che-agent-ending-p run)
                                       (che-agent-run-state-cancelled run))
                             (push dispatch ready-dispatches)
                             (unless pumping (funcall pump-fn))))))
                     (funcall dispatch)))
               (error
                (funcall fail-dispatch err))))))))
     pump-fn
     (lambda ()
       (unless (or reported cancelled (che-agent-ending-p run)
                   (che-agent-run-state-cancelled run))
         (cond
          (dispatch-boundary-pending nil)
          (ready-dispatches
           (setq dispatch-boundary-pending t)
           (cl-incf wave)
           (che-agent--observe-storage
            run (che-agent--reach-intervention-boundary
            run 'tool-batch 'response-parsed-before-effects 'continue-tool-batch
            (lambda ()
              (let ((dispatches (nreverse ready-dispatches)))
                (setq ready-dispatches nil dispatch-boundary-pending nil)
                (dolist (dispatch dispatches) (funcall dispatch))
                (unless pumping (funcall pump-fn))))
            :response-ref (che-agent-run-state-pending-response-ref run)
            :tool-batch-id batch-id
            :boundary-id (format "%s:dispatch-ready:%d" batch-id wave))))
          ((and boundary-required (zerop (hash-table-count running)))
           (setq boundary-required nil)
           (cl-incf wave)
           (che-agent--observe-storage
            run (che-agent--reach-intervention-boundary
            run 'tool-batch 'tool-wave-complete 'continue-tool-batch
            pump-fn
            :response-ref (che-agent-run-state-pending-response-ref run)
            :tool-batch-id
            batch-id
            :boundary-id
            (format "%s:%d:tool-wave-complete:%d"
                    (che-agent-run-state-run-id run)
                    (che-agent-run-state-step run) wave))))
          ((zerop (hash-table-count running))
           (setq pumping t)
           (unwind-protect
               (let ((blocker (or blocked
                                  (che-agent--requirement-blocker run)))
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
                                          (che-agent--inspect-tool-call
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
    (che-agent-add-cancel-function
     run
     (lambda (_run)
       (setq cancelled t
             pending nil)
       (let (uncancelled)
         (maphash
          (lambda (_index job)
            (let ((outcome
                   (che-tool-caller-cancel-handle
                    (plist-get job :handle))))
              (unless (memq (plist-get outcome :status)
                            '(cancelled already-terminal))
                (push (che-agent-tool-call-id (plist-get job :call))
                      uncancelled))))
          running)
         (let* ((session (che-agent-run-state-session run))
                (record
                 (and session
                      (che-run-intervention-current
                       session (che-agent-run-state-run-id run)))))
           (unless (or (che-agent-ending-p run)
                       (che-agent-run-state-cancelled run)
                       (and record
                            (eq 'stopping
                                (che-run-intervention-state record))))
             (funcall report-fn)))
         (and uncancelled
              (list :uncancelled-call-ids (nreverse uncancelled))))))
    (setq begin-fn
          (lambda (_batch)
            (unless (or cancelled (che-agent-ending-p run)
                        (che-agent-run-state-cancelled run))
              (che-agent--emit run 'tool-batch-start :count count)
              (if (zerop count) (funcall report-fn) (funcall pump-fn)))))
    (if (and durable-batch (null continuation) (> count 0))
        (che-agent--observe-storage
         run
         (che-run-intervention-plan-tool-batch
          (che-agent-run-state-session run) (che-agent-run-state-run-id run)
          batch-id (che-agent-run-state-pending-response-ref run)
          (che-agent-run-state-step run)
          (mapcar (lambda (call)
                    (let ((inspection (che-agent--inspect-tool-call run call)))
                      (list :call call :idempotency
                            (che-tool-caller-inspection-idempotency inspection)))) calls)
          :committed-continuation begin-fn))
      (funcall begin-fn nil))))

(defun che-agent--progress-refusal-key (call refusal)
  "Return the counting key for refused CALL and its structural REFUSAL.

The key is the tool plus the refusal class, never the arguments: a boundary that
refuses one path refuses every path, and counting exact calls is what let a
refused tool be retried with a new directory until the run looped."
  (format "%s:%s"
          (or (plist-get call :name) "tool")
          (or (plist-get refusal :class) "unknown")))

(defun che-agent--progress-tool-kind (call refusal change-status)
  "Return semantic progress kind for CALL, REFUSAL and CHANGE-STATUS."
  (let ((name (or (plist-get call :name) "")))
    (cond
     (refusal 'refusal)
     ((and (equal name "progress_report") (eq change-status 'reported))
      'neutral)
     ((or (equal name che-agent--run-stage-control-name)
          (string-match-p
           "\\`\\(?:programming_plan_\\|programming_goal_\\|programming_work_note_\\|goal_\\|work_note_\\|todo_\\)"
           name))
      'neutral)
     ((string-prefix-p "programming_verification_" name)
      'progress)
     ((eq change-status 'changed)
      'progress)
     ((eq change-status 'unchanged)
      'inspection)
     ((member name '("work_task_start" "process_run" "process_pipeline"))
      'inspection)
     ((let* ((tool (che-tool-caller-call-tool call))
             (effects (and tool (che-forged-tool-effects tool))))
        (and effects (not (memq 'write effects)) (not (memq 'execute effects))))
      'inspection)
     ((seq-some (lambda (access)
                  (eq (plist-get access :mode) 'write))
                (che-tool-caller-call-resource-accesses call))
      'progress)
     (t 'inspection))))

(defun che-agent--progress-canonical-value (value &optional omitted-fields)
  "Canonicalize JSON VALUE, excluding only caller-owned OMITTED-FIELDS."
  (cond
   ((vectorp value)
    (vconcat (mapcar (lambda (item)
                      (che-agent--progress-canonical-value item omitted-fields)) value)))
   ((and (consp value) (seq-every-p #'consp value)
         (seq-every-p (lambda (entry) (or (stringp (car entry))
                                         (symbolp (car entry)))) value))
    (sort
     (delq nil
           (mapcar (lambda (entry)
                     (let ((key (format "%s" (car entry))))
                       (unless (member key omitted-fields)
                         (cons key (che-agent--progress-canonical-value
                                    (cdr entry) omitted-fields)))))
                   value))
     (lambda (a b) (string< (car a) (car b)))))
   ((consp value)
    (mapcar (lambda (item)
              (che-agent--progress-canonical-value item omitted-fields)) value))
   (t value)))

(defun che-agent--progress-operation-key (call)
  "Hash declared operation semantics without preparing or authorizing CALL."
  (let* ((arguments (plist-get call :arguments))
         (name (plist-get call :name))
         (process-p (member name '("process_run" "process_pipeline")))
         (semantics
          (if (and process-p arguments)
              (progn
                (require 'che-tool-process)
                (che-tool-process--normalized-plan call))
            arguments)))
    (secure-hash 'sha256
                 (prin1-to-string
                  (list name (che-agent--progress-canonical-value
                              semantics (and process-p '("digest" "timeoutMs"))))))))

(defun che-agent--progress-inspection-key (call)
  "Hash actual operation semantics and scheduler resources for CALL."
  (let ((resources
         (sort (delete-dups
                (mapcar (lambda (access) (format "%s" (plist-get access :resource)))
                        (che-tool-caller-call-resource-accesses call))) #'string<)))
    (secure-hash 'sha256
                 (prin1-to-string (list (che-agent--progress-operation-key call)
                                       resources)))))

(defun che-agent--progress-result-digest (result &optional call)
  "Hash task observations in RESULT, excluding runtime envelopes for CALL."
  (let* ((text (if (stringp result) result (prin1-to-string result)))
         (body (replace-regexp-in-string
                "\\`Progress call ID: [^\n]*\n" ""
                (replace-regexp-in-string "\\`Evidence ID: [^\n]*\n" "" text)))
         (process-p (member (plist-get call :name) '("process_run" "process_pipeline")))
         (hosted-read-p (member (plist-get call :name)
                                '("pr_inspect" "pr_threads" "pr_checks"
                                  "pr_merge_inspect" "pr_merge_status")))
         (hosted (and hosted-read-p
                      (condition-case nil
                          (json-parse-string body :object-type 'alist :null-object nil
                                             :false-object :json-false)
                        (error nil))))
         (value (and process-p (che-mdp-parse body)))
         (stages (and (listp value) (cdr (assoc "stages" value))))
         (semantic
          (if (and process-p (listp value) (not (che-mdp-error-p value))
                   (member (cdr (assoc "operation" value))
                           '("process_run" "process_pipeline"))
                   (consp stages) (seq-every-p #'listp stages))
              (mapcar
               (lambda (stage)
                 (mapcar
                  (lambda (field)
                    (let ((value (cdr (assoc field stage))))
                      (if (and (member field '("stdout" "stderr")) (stringp value))
                          (replace-regexp-in-string
                           "full output saved to [^]\n]+]\\'"
                           "full output saved to <spill>]" value)
                        value)))
                  '("status" "exitCode" "stdout" "stderr")))
               stages)
            (if (and (listp hosted) (assq 'operation hosted) (assq 'observation hosted))
                (che-agent--progress-canonical-value
                 (seq-remove (lambda (entry) (memq (car entry) '(executionIds observationId))) hosted))
              body))))
    (secure-hash 'sha256 (prin1-to-string semantic))))

(defun che-agent--result-failed-p (result)
  "Return non-nil when RESULT reports a failed tool observation.

This is the display and failure-ledger outcome, and it deliberately covers an
execution outcome as well as a refusal.  Stagnation counting never reads it: it
uses the structured refusal record the refusing layer produced (Spec 029)."
  (or (and (stringp result)
           (string-match-p "\\`\\(?:Error\\|Denied\\)\\b" result))
      (and (listp result)
           (memq (plist-get result :status) '(error failed denied)))))

(defun che-agent--refusal (class reason &optional text)
  "Return a structured refusal of CLASS with REASON and bounded TEXT.

The class set and its validation live with the tool caller, which is the layer
that refuses; the Agent loop only names a refusal it made itself."
  (che-tool-caller--refusal class reason text))

(defun che-agent--observe-progress
    (run calls results refusals failures progresses)
  "Update RUN progress from ordered tool observations.

REFUSALS carries one structured refusal record per call, or nil when the runtime
did not refuse it.  Each refused tool/class advances the threshold at most once
per batch, before the model can receive feedback and choose again.  FAILURES
carries whether the call succeeded at all, which is what the failure ledger
records: an execution outcome never advances refusal counts, cannot prove
progress, and remains subject to inspection review and unchanged-retry policy."
  (let ((state (che-agent-run-state-progress-state run))
        (observed-refusals (make-hash-table :test 'equal)))
    (while calls
      (let* ((call (car calls))
             (refusal (car refusals))
             (kind (che-agent--progress-tool-kind
                    call refusal (car progresses)))
             (refusal-key (and refusal
                               (che-agent--progress-refusal-key call refusal)))
             (digest (che-agent--progress-result-digest (car results) call))
             (observation-kind
              (cond
               ((and (eq kind 'neutral)
                     (not (member (plist-get call :name)
                                  '("run_stage_set" "progress_report")))) 'activity)
               ((and (car failures) (not refusal) (not (eq kind 'neutral))) 'inspection)
               (t kind)))
             (_contract-recovered
              (when (and (not refusal) (not (car failures)))
                (che-agent-progress-recover-contract state (plist-get call :name))))
             (inspection-key (and (eq observation-kind 'inspection)
                                  (che-agent--progress-inspection-key call)))
             (event
              (unless (and refusal-key (gethash refusal-key observed-refusals))
                (when refusal-key (puthash refusal-key t observed-refusals))
                (che-agent-progress-observe
                 state observation-kind
                 (pcase observation-kind
                   ('refusal refusal-key)
                   ('inspection (concat inspection-key ":" digest))
                   (_ nil))
                 (if refusal
                     (plist-put (copy-sequence refusal) :tool
                                (or (plist-get refusal :tool)
                                    (plist-get call :name) "tool"))
                   (and (eq observation-kind 'inspection)
                        (list :inspection-key (che-agent--progress-operation-key call))))))))
        (unless (or refusal (car failures) (eq kind 'neutral))
          (che-agent-progress-record-evidence
           state (che-agent-tool-call-id call) digest))
        (when event
          (che-agent--emit
           run (plist-get event :event)
           :inspection-count (plist-get event :inspection-count)
           :review-count (plist-get event :review-count)
           :repeat-count (plist-get event :repeat-count)
           :warning-count (plist-get event :warning-count)
           :refusal-count (plist-get event :refusal-count)
           :refusal-class (plist-get event :refusal-class)
           :tool (plist-get event :tool)
           :reason (plist-get event :reason)))
        (che-agent-failure-observe
         (che-agent--failure-state run)
         (cond (refusal 'refusal)
               ((car failures) 'execution-failure)
               (t kind)))
        (setq calls (cdr calls)
              results (cdr results)
              refusals (cdr refusals)
              failures (cdr failures)
              progresses (cdr progresses))))
    state))
(cl-defun che-agent--complete-result (run result processed truncated)
	  "Commit PROCESSED transport RESULT for RUN.
TRUNCATED is non-nil when tool calls were refused for length."
	  (when (plist-get processed :cancelled)
	    (che-agent--finish run 'cancelled nil)
	    (cl-return-from che-agent--complete-result nil))
	  (when truncated
	    (let ((calls (plist-get processed :tool-calls)))
	      (che-agent--emit run 'truncated :count (length calls))
	      (dolist (call calls)
		(che-agent--emit run 'tool-event
				 :event (list :type 'tool-error
					      :tool (plist-get call :name)
					      :result-summary
					      che-agent-truncated-tool-result-text)))))
	  (when (and (null (plist-get processed :tool-calls))
		     (fboundp 'che-code-verify-latest-for-session)
		     (fboundp 'che-code-verify-summary))
	    (when-let* ((session-id (che-agent--event-session-id run))
			(verification
			 (che-code-verify-latest-for-session
			  session-id (che-agent--turn-number run))))
	      (setq processed
		    (plist-put
		     processed :content
		     (concat
		      (string-trim-right (or (plist-get processed :content) ""))
		      "\n\n"
		      (che-code-verify-summary verification))))))
	  (let ((messages (list
			   (che-transcript-set-reasoning
			    (che-agent--make-assistant-message
			     run
			     (plist-get processed :content)
			     (plist-get processed :tool-calls)
			     (or (plist-get result :raw-request)
				 (che-agent-run-state-raw-request run))
			     (or (plist-get result :raw-response)
				 (che-agent-run-state-raw-response run))
			     (and (null (plist-get processed :tool-calls))
				  (let ((plan (che-agent--applicable-open-work-plan run)))
				    (and plan (eq (che-work-plan-status plan) 'active))))
			     (plist-get result :content-parts))
			    (plist-get result :reasoning)))))
	    (let ((calls (plist-get processed :tool-calls))
		  (results (plist-get processed :tool-results))
		  (parts (plist-get processed :tool-content-parts)))
	      (while (and calls results)
		(push (che-agent--make-tool-message run (car calls) (car results) (car parts)) messages)
		(setq calls (cdr calls) results (cdr results) parts (cdr parts))))
	    (che-agent--commit-transcript
	     run (nreverse messages)
	     (lambda () (che-agent--conclude-result run processed)))))

(defun che-agent--commit-transcript (run messages continuation)
  "Publish MESSAGES once before response closeout CONTINUATION."
  (let ((publish
         (lambda (&rest _settled)
           (unless (or (che-agent-ending-p run) (che-agent-run-state-cancelled run))
             (dolist (message messages) (che-agent--append-message run message))
             (funcall continuation)))))
    (if (not (che-agent--durable-intervention-p run))
        (funcall publish)
      (let ((handle (che-session-append-messages-async
                     (che-agent-run-state-session run) messages publish
                     (list :run-id (che-agent-run-state-run-id run)
                           :task-id (che-agent-run-state-task-id run)
                           :profile (when-let* ((profile (che-agent-run-state-profile run)))
                                      (symbol-name (che-agent-profile-id profile)))))))
        (if handle
            (che-agent--observe-storage run handle 'transcript)
          (che-agent--finish run 'error 'transcript-reconciliation-required))))))

(defun che-agent--conclude-result (run processed)
  "Close out PROCESSED after its transcript is committed."
  (che-agent--observe-progress
   run (plist-get processed :tool-calls) (plist-get processed :tool-results)
   (or (plist-get processed :tool-refusals)
       (make-list (length (plist-get processed :tool-calls)) nil))
   (or (plist-get processed :tool-failures)
       (make-list (length (plist-get processed :tool-calls)) nil))
   (or (plist-get processed :tool-progresses)
       (make-list (length (plist-get processed :tool-calls)) 'untracked)))
  (che-agent--remember-tool-history
   run (plist-get processed :tool-calls) (plist-get processed :tool-results))
  (setf (che-agent-run-state-content run) (plist-get processed :content)
        (che-agent-run-state-tool-events run)
        (append (che-agent-run-state-tool-events run)
                (plist-get processed :tool-events)))
  (when-let* ((response-ref
               (che-agent-run-state-pending-response-ref run))
              (session (che-agent-run-state-session run)))
    (che-run-intervention-clear-response session response-ref)
    (setf (che-agent-run-state-pending-response-ref run) nil))
  (che-agent--emit run 'response :processed processed)
  (che-agent--close-turn run 'completed)
  (che-agent--hook-all 'che-plugin-post-turn-functions run processed)
  (che-agent--prepare-next-turn run processed)
  (cond
   ((che-agent-ending-p run)
    nil)
   ((or (che-agent-failure-state-stop-reason
         (che-agent--failure-state run))
        (che-agent-progress-state-stop-reason
         (che-agent-run-state-progress-state run)))
    (che-agent--finish
     run 'error
     (or (che-agent-failure-state-stop-reason
          (che-agent--failure-state run))
         (che-agent-progress-state-stop-reason
          (che-agent-run-state-progress-state run)))))
   ((che-agent--forced-stop-p run processed)
    (che-agent--finish run 'completed nil))
   ((che-agent-run-state-incorporation-queue run)
    (che-agent--turn run))
   ((che-agent--default-stop-p processed)
    (let ((queued (che-agent--queue-order
                   run
                   (che-agent-run-state-followup-queue run))))
      (setf (che-agent-run-state-followup-queue run) nil)
      (if queued
          (progn
            (setf (che-agent-run-state-messages run)
                  (append (che-agent-run-state-messages run) queued))
            (che-agent--emit run 'followup :message (car queued))
            (che-agent--turn run))
        (if (che-agent--queue-followup run processed)
            (che-agent--turn run)
          (che-agent--finish-or-finalize-work-plan run)))))
   (t
    (che-agent--queue-followup run processed)
    (che-agent--turn run))))

(defun che-agent--run-stage-control-call-p (call)
  "Return non-nil when CALL targets the kernel Run Stage control."
  (equal (plist-get call :name) che-agent--run-stage-control-name))

(defun che-agent--run-stage-control-error (run result calls message)
  "Refuse this RESULT's CALLS without effects and let RUN correct MESSAGE."
  (che-agent--emit run 'run-stage-invalid :message message)
  (che-agent--complete-result
   run result
   (list :content "" :tool-calls calls
         :tool-results (make-list (length calls)
                                 (concat "Error: " message
                                         ". No calls in this response were executed. Send a valid declaration alone."))
         :tool-content-parts (make-list (length calls) nil)
         :tool-refusals (mapcar (lambda (call)
                                 (when (che-agent--run-stage-control-call-p call)
                                   (che-agent--refusal 'contract 'invalid-run-stage-control message)))
                               calls)
         :tool-failures (make-list (length calls) t)
         :tool-progresses (make-list (length calls) 'untracked)
         :tool-events nil :parse-error nil)
   nil)
  t)

(defun che-agent--handle-run-stage-control (run result content calls)
  "Handle a kernel Run Stage control in CALLS, returning non-nil when owned."
  (let ((controls (seq-filter #'che-agent--run-stage-control-call-p calls)))
    (when controls
      (cond
       ((or (/= (length calls) 1)
            (/= (length controls) 1)
            (not (string-blank-p content)))
        (che-agent--run-stage-control-error
         run result calls "run_stage_set must be the only content and tool call in its Model Response"))
       (t
        (let* ((call (car controls))
               (arguments (plist-get call :arguments))
               (keys (and (listp arguments) (mapcar #'car arguments)))
               (stage (and (= (length keys) 1)
                           (equal (car keys) "stage")
                           (cdr (assoc "stage" arguments)))))
          (if (not (equal stage "summary"))
              (che-agent--run-stage-control-error
               run result calls "Invalid run_stage_set arguments; require exactly stage=summary")
            (let ((previous (che-agent-run-state-run-stage run)))
              (unless (memq previous '(working summary))
                (error "Invalid Run Stage: %S" previous))
              (unless (eq previous 'summary)
                (setf (che-agent-run-state-run-stage run) 'summary)
                (che-agent--persist-execution-context run))
              (che-agent--emit
               run 'run-stage-changed
               :previous previous :current 'summary
               :replayed (eq previous 'summary)
               :source-step (che-agent-run-state-step run))
              (che-agent--complete-result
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

(defun che-agent--handle-progress-control (run result content calls)
  "Own progress_report calls without executing an ordinary tool."
  (when (seq-some (lambda (call) (equal (plist-get call :name) "progress_report")) calls)
    (if (or (/= (length calls) 1) (not (string-blank-p content)))
        (let* ((message
                "Error: progress_report must be the only content and tool call. The entire batch was refused; no tool ran and no report was accepted. No calls in this response were executed. Send one standalone progress_report with empty content, or change approach.")
               (refusal (che-agent--refusal 'contract 'progress-report-shape message))
               (assigned nil)
               (refusals
                (mapcar (lambda (call)
                          (when (and (not assigned)
                                     (equal (plist-get call :name) "progress_report"))
                            (setq assigned t)
                            refusal))
                        calls)))
          (che-agent--complete-result
           run result
           (list :content "" :tool-calls calls
                 :tool-results (make-list (length calls) message)
                 :tool-content-parts (make-list (length calls) nil)
                 :tool-refusals refusals
                 :tool-failures (make-list (length calls) t)
                 :tool-progresses (make-list (length calls) 'untracked)
                 :tool-events nil :parse-error nil)
           nil)
          t)
      (let* ((state (che-agent-run-state-progress-state run))
             (was-reminded (che-agent-progress-state-reminder state))
             (call (car calls))
             failed
             (message
              (condition-case err
                  (che-agent-progress-report state (plist-get call :arguments)
                                             #'che-agent--progress-operation-key)
                (error (setq failed t)
                       (concat "Error: " (error-message-string err))))))
        (when (and was-reminded (not failed)
                   (not (che-agent-progress-state-reminder state)))
          (che-agent--emit run 'stagnation-recovered))
        (che-agent--complete-result
         run result
         (list :content "" :tool-calls calls :tool-results (list message)
               :tool-content-parts '(nil) :tool-refusals '(nil)
               :tool-failures (list failed)
               :tool-progresses (list (if failed 'untracked 'reported))
               :tool-events nil :parse-error nil)
         nil)
        t))))

(defun che-agent--execute-result-plan
    (run result content calls blocker truncated &optional continuation)
  "Execute the already parsed response plan for RUN."
  (cond
     ((che-agent--handle-progress-control run result content calls))
     ((che-agent--handle-run-stage-control run result content calls))
     (blocker
      (che-agent--block-for-requirement run blocker))
     (truncated
      (che-agent--complete-result
       run result
       (list :content (string-trim-right content)
             :tool-calls calls
             :tool-results
             (mapcar (lambda (_call) che-agent-truncated-tool-result-text)
                     calls)
             :tool-content-parts (make-list (length calls) nil)
             :tool-refusals (make-list (length calls) nil)
             :tool-events nil
             :parse-error nil
             :truncated-tool-calls t)
       t))
     (calls
      (let (tool-events)
        (che-agent--execute-calls-async
         run calls
         (lambda (event)
           (push event tool-events)
           (che-agent--emit run 'tool-event :event event))
         (lambda (execution)
           (unless (or (che-agent-ending-p run)
                                       (che-agent-run-state-cancelled run))
             (cond
              ((plist-get execution :cancelled)
               (che-agent--finish run 'cancelled nil))
              ((plist-get execution :blocked)
               (che-agent--block-for-requirement
                run (plist-get execution :blocked)))
              (t
               (che-agent--complete-result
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
      (che-agent--complete-result
       run result
       (che-tool-caller-process-response-data
        content
        (che-agent-run-execution-session run)
        (lambda (event)
          (che-agent--emit run 'tool-event :event event)))
       nil))))

(defun che-agent--handle-result (run result)
  "Parse transport RESULT for RUN, then stop before any effects if requested."
  (unless (or (che-agent-ending-p run)
              (che-agent-run-state-cancelled run))
    (setf (che-agent-run-state-raw-request run) (plist-get result :raw-request)
          (che-agent-run-state-raw-response run) (plist-get result :raw-response))
    (let* ((content (or (plist-get result :content) ""))
           (calls (che-agent--collect-tool-calls result content))
           (blocker (che-agent--requirement-blocker run))
           (truncated (and (equal (plist-get result :finish-reason) "length")
                           calls)))
      (let ((advance
             (lambda (&rest _committed)
               (unless (or (che-agent-ending-p run) (che-agent-run-state-cancelled run))
                 (che-agent--reach-intervention-boundary
                  run 'response-parsed 'response-parsed-before-effects 'execute-effects
                  (lambda ()
                    (che-agent--execute-result-plan run result content calls blocker truncated))
                  :response-ref (che-agent-run-state-pending-response-ref run))))))
        (if (not (che-agent--durable-intervention-p run))
            (funcall advance)
          (let ((handle
                 (che-run-intervention-set-response-tool-calls
                  (che-agent-run-state-session run)
                  (che-agent-run-state-pending-response-ref run) calls
                  :committed-continuation advance)))
            (if handle
                (che-agent--observe-storage run handle 'parsed-tool-calls)
              (funcall advance))))))))

(defun che-agent--resume-response-effects (run result &optional continuation)
  "Resume already parsed RESULT effects for RUN from durable CONTINUATION."
  (unless (or (che-agent-ending-p run)
              (che-agent-run-state-cancelled run))
    (let* ((content (or (plist-get result :content) ""))
           (calls (che-agent--collect-tool-calls result content))
           (blocker (che-agent--requirement-blocker run))
           (truncated (and (equal (plist-get result :finish-reason) "length")
                           calls)))
      (che-agent--execute-result-plan
       run result content calls blocker truncated continuation))))

(defun che-agent--restore-pending-model-switch (stored)
  "Rebuild a pending model switch from durable STORED data."
  (when stored
    (let ((provider (che-run-intervention-execution-context-get
                     stored 'provider))
          (model (che-run-intervention-execution-context-get stored 'model))
          (source (che-run-intervention-execution-context-get stored 'source)))
      (unless (and (stringp provider) (stringp model))
        (error "Invalid durable pending model switch"))
      (list :provider (intern provider)
            :model model
            :operation-id
            (che-run-intervention-execution-context-get stored 'operationId)
            :source (and source (intern source))
            :request-options
            (che-agent--restore-request-options
             (che-run-intervention-execution-context-get
              stored 'requestOptions))))))

(defun che-agent--restore-connection-profile (run)
  "Rehydrate and verify RUN's private connection profile after restart."
  (let* ((snapshot (che-agent-run-state-capability-snapshot run))
         (expected
          (and snapshot
               (alist-get
                'connectionProfile
                (che-run-capability-snapshot-facts snapshot))))
         (provider (che-agent-run-state-provider run))
         (resolved
          (che-connection-profile-resolve
           provider
           (che-agent-run-state-model run)
           (che-agent-run-state-request-options run)
           (che-agent-run-state-session run)))
         (actual
          (che-run-capability--json-stable
           (che-connection-profile-public-facts resolved))))
    (che-connection-profile-assert-resolved
     resolved provider (che-llm-provider-protocol provider))
    (unless (equal expected actual)
      (signal
       'che-connection-profile-invalid
       (list "connection profile changed since the run snapshot"
             expected actual)))
    (setf (che-agent-run-state-connection-profile run) resolved)))

(defun che-agent--restore-model-profile (run)
  "Re-resolve and verify RUN's exact model profile after restart."
  (let* ((snapshot (che-agent-run-state-capability-snapshot run))
         (expected
          (and snapshot
               (alist-get
                'modelProfile
                (che-run-capability-snapshot-facts snapshot))))
         (actual
          (che-run-capability-model-profile
           (che-agent-run-state-provider run)
           (che-agent-run-state-model run)
           (che-agent--options-for-turn run))))
    (unless (equal expected actual)
      (error "Exact model profile changed since the run snapshot"))))

(defun che-agent--restore-context-tool-call (call)
  "Decode one sealed context CALL using its canonical string-key shape."
  (setq call (che-run-intervention--json-value call))
  (unless (and (che-run-intervention--execution-tool-call-valid-p call)
               (che-run-intervention-execution-context-get call 'id))
    (error "Invalid sealed context tool call"))
  (let ((arguments (che-run-intervention-execution-context-get call 'arguments)))
    (unless (or (hash-table-p arguments)
                (and (listp arguments)
                     (seq-every-p (lambda (x) (and (consp x) (stringp (car x)))) arguments)))
      (error "Invalid sealed context tool arguments"))
    (list :id (che-run-intervention-execution-context-get call 'id)
          :name (che-run-intervention-execution-context-get call 'name)
          :arguments (if (hash-table-p arguments)
                         (let (pairs)
                           (maphash (lambda (key value)
                                      (unless (stringp key) (error "Invalid context argument key"))
                                      (push (cons key value) pairs)) arguments)
                           (nreverse pairs))
                       (copy-tree arguments t)))))

(defun che-agent--restore-execution-context (run context)
  "Restore RUN's executable fields from validated durable CONTEXT."
  (let* ((get (lambda (key)
                (che-run-intervention-execution-context-get context key)))
         (references
          (mapcar (lambda (reference)
                    (and reference
                         (mapcar (lambda (key)
                                   (cons key (che-run-intervention-execution-context-get reference key)))
                                 '(sessionId runId sha256 bytes))))
                  (append (funcall get 'toolResults) nil))))
    (setf
     (che-agent-run-state-messages run)
     (che-agent--restore-message-sequence
      run (funcall get 'messageSequence))
     (che-agent-run-state-incorporation-queue run)
     (mapcar #'che-agent--restore-message
             (append (funcall get 'incorporationQueue) nil))
     (che-agent-run-state-successor-incorporation-queue run)
     (mapcar #'che-agent--restore-message
             (append (funcall get 'successorIncorporationQueue) nil))
     (che-agent-run-state-run-stage run)
     (pcase (funcall get 'runStage)
       ("working" 'working)
       ("summary" 'summary)
       (value (error "Invalid durable Run Stage: %S" value)))
     (che-agent-run-state-step run) (funcall get 'step)
     (che-agent-run-state-step-budget run) (funcall get 'stepBudget)
     (che-agent-run-state-send-mode run)
     (when-let* ((mode (funcall get 'sendMode))) (intern mode))
     (che-agent-run-state-max-steps run) (funcall get 'maxSteps)
     (che-agent-run-state-turn run) (funcall get 'turn)
     (che-agent-run-state-turn-open run) (and (funcall get 'turnOpen) t)
     (che-agent-run-state-phase run)
     (when-let* ((phase (funcall get 'phase))) (intern phase))
     (che-agent-run-state-project-root run) (funcall get 'projectRoot)
     (che-agent-run-state-context-target-path run)
     (funcall get 'contextTargetPath)
     (che-agent-run-state-native-tools run)
     (and (funcall get 'nativeTools) t)
     (che-agent-run-state-request-options run)
     (plist-put (che-agent--restore-request-options
                 (funcall get 'requestOptions))
                :model (che-agent-run-state-model run))
     (che-agent-run-state-followup-request-options run)
     (che-agent--restore-request-options (funcall get 'followupRequestOptions))
     (che-agent-run-state-content run) (funcall get 'content)
     (che-agent-run-state-tool-calls run)
     (last (mapcar #'che-agent--restore-context-tool-call
                   (append (funcall get 'toolCalls) nil))
           che-agent-tool-history-limit)
     (che-agent-run-state-tool-results run)
     (mapcar (lambda (reference)
               (and reference
                    (che-session-result-value (che-agent-run-state-session run) reference)))
             references)
     (che-agent-run-state-tool-result-references run)
     (cl-mapcar #'cons (che-agent-run-state-tool-results run) references)
     (che-agent-run-state-pending-response-ref run)
     (funcall get 'pendingResponseRef)
     (che-agent-run-state-goal-projection-revision run)
     (funcall get 'goalProjectionRevision)
     (che-agent-run-state-work-plan-projection-revision run)
     (funcall get 'workPlanProjectionRevision)
     (che-agent-run-state-work-plan-finalization-attempts run)
     (funcall get 'workPlanFinalizationAttempts)
     (che-agent-run-state-stream-resume-attempts run)
     (funcall get 'streamResumeAttempts)
     (che-agent-run-state-pending-model-switch run)
     (che-agent--restore-pending-model-switch (funcall get 'pendingModelSwitch))
     (che-agent-run-state-capability-snapshot-refresh-required run)
     (che-agent--restore-capability-refresh (funcall get 'capabilityRefresh))
     (che-agent-run-state-capability-snapshot run)
     (che-run-capability-from-alist (funcall get 'capabilitySnapshot))
     (che-agent-run-state-read-set run)
     (che-files-read-set-from-alist (funcall get 'readSet))
     (che-agent-run-state-progress-state run)
     (che-agent-progress-state-from-alist (funcall get 'progressState))
     (che-agent-run-state-failure-state run)
     (che-agent-failure-state-from-alist (funcall get 'failureState)))
    (che-agent--restore-connection-profile run)
    (che-agent--restore-model-profile run)
    run))

(defun che-agent--install-restart-continuation (run plan)
  "Install exactly one executable continuation for RUN from durable PLAN."
  (unless (plist-get plan :ready)
    (error "Agent run has unresolved effects and cannot resume"))
  (let ((action (plist-get plan :action))
        (response (plist-get plan :response)))
    (setf
     (che-agent-run-state-intervention-continuation run)
     (pcase action
       ('dispatch-model
        (if (che-agent-run-state-turn-open run)
            (lambda () (che-agent--dispatch run))
          (lambda () (che-agent--turn run))))
       ('prepare-next-request (lambda () (che-agent--turn run)))
       ('parse-response
        (unless response (error "Restart response is missing"))
        (lambda () (che-agent--handle-result run response)))
       ('execute-effects
        (unless response (error "Restart response is missing"))
        (lambda () (che-agent--resume-response-effects run response)))
       ('continue-tool-batch
        (unless response (error "Restart response is missing"))
        (lambda ()
          (che-agent--resume-response-effects run response plan)))
       (_ (error "Agent restart action requires reconciliation: %s" action))))
    run))

(defun che-agent--queue-followup (run processed)
  "Queue parse-error or caller follow-up text after PROCESSED.
Tool results already live on the transcript as :tool messages."
  (let ((text
         (cond
          ((che-agent-run-state-followup-fn run)
           (funcall (che-agent-run-state-followup-fn run) processed))
          ((and (null (plist-get processed :tool-calls))
                (plist-get processed :parse-error))
           che-tool-caller-parse-error-followup-text)
          (t nil))))
    (when (and (stringp text) (not (string-blank-p text)))
      (let ((message (make-che-message
                      :id (che-session-new-message-id
                           (format "agent-step-%d"
                                   (che-agent-run-state-step run)))
                      :role :system
                      :content text
                      :timestamp (current-time))))
        (che-agent--append-message run message)
        (che-agent--emit run 'followup :message message)
        message))))

(defun che-agent--tool-result-lines (tool-calls tool-results)
  "Format TOOL-CALLS and TOOL-RESULTS into readable lines."
  (let (lines)
    (while (and tool-calls tool-results)
      (let* ((call (car tool-calls))
             (name (plist-get call :name))
             (arguments (plist-get call :arguments))
             (result (che-tool-caller-truncate-result
                      (string-trim-right (or (car tool-results) "")))))
        (push (format "- %s %S => %s" name arguments result) lines))
      (setq tool-calls (cdr tool-calls))
      (setq tool-results (cdr tool-results)))
    (nreverse lines)))

(defun che-agent--default-followup-text (processed)
  "Build the default follow-up text for PROCESSED.
Kept for callers and tests.  The loop itself prefers :tool messages."
  (if (and (null (plist-get processed :tool-calls))
           (plist-get processed :parse-error))
      che-tool-caller-parse-error-followup-text
    (concat
     "Tool results from the previous step:\n"
     (mapconcat #'identity
                (che-agent--tool-result-lines
                 (plist-get processed :tool-calls)
                 (plist-get processed :tool-results))
                "\n")
     "\nUse these results to continue helping.\n"
     "If a tool result says approval denied, do not retry the same risky tool immediately.\n"
     "If another tool is needed, call tools through the provider tool API.\n"
     "Otherwise answer normally.")))

(provide 'che-agent-loop)
;;; che-agent-loop.el ends here
