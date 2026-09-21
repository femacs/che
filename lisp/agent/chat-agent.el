;;; chat-agent.el --- Stateful agent wrapper around the kernel loop -*- lexical-binding: t -*-

;; Copyright (C) 2026 chat.el contributors
;; License: 1PL (One Public License) - https://license.pub/1pl/

;; Author: chat.el contributors
;; Keywords: chat, agent, tools

;; This file is not part of GNU Emacs.

;;; Commentary:

;; Public API for the agent kernel.  The loop lives in
;; `chat-agent-loop'.  This file owns construction, cancellation,
;; incorporation and follow-up queues.

;;; Code:

(require 'cl-lib)
(require 'subr-x)
(require 'chat-agent-types)
(require 'chat-agent-progress)
(require 'chat-agent-loop)
(require 'chat-agent-profile)
(require 'chat-llm)
(require 'chat-task)
(require 'chat-goal)
(require 'chat-requirement)
(require 'chat-closeout)
(require 'chat-work-plan)
(require 'chat-workspace)
(require 'chat-run-intervention)

(defun chat-agent-active-p (run)
  "Return non-nil while RUN is still in flight."
  (and (chat-agent-run-state-p run)
       (not (chat-agent-run-state-done run))))

(defun chat-agent-safe-checkpoint (run)
  "Return RUN's bounded safe-checkpoint estimate, or nil.
The result is runtime-authored evidence suitable for requirement admission."
  (let ((at-ms (and (chat-agent-run-state-p run)
                    (chat-agent-run-state-safe-checkpoint-at-ms run))))
    (when (and (chat-agent-active-p run)
               (integerp at-ms)
               (>= at-ms (round (* 1000 (float-time))))
               (symbolp (chat-agent-run-state-safe-checkpoint-basis run))
               (stringp (chat-agent-run-state-task-id run)))
      (list :at-ms at-ms
            :basis (chat-agent-run-state-safe-checkpoint-basis run)
            :phase (chat-agent-run-state-phase run)
            :task-id (chat-agent-run-state-task-id run)))))

(defun chat-agent--parent-task-id (session explicit-id)
  "Return a running parent task from EXPLICIT-ID or SESSION metadata."
  (let* ((metadata (and session (chat-session-metadata session)))
         (id (or explicit-id
                 (cdr (assoc 'activeTaskId metadata))
                 (cdr (assoc 'parentTaskId metadata))))
         (task (and id (chat-task-get id))))
    (and task (eq (chat-task-status task) 'running) id)))

(defun chat-agent--set-active-task-id (session id)
  "Set SESSION's transient active task marker to ID."
  (when session
    (let ((metadata (assq-delete-all
                     'activeTaskId
                     (copy-tree (chat-session-metadata session)))))
      (setf (chat-session-metadata session)
            (if id (cons (cons 'activeTaskId id) metadata) metadata)))))

(defun chat-agent--task-result (value)
  "Return VALUE bounded for durable task storage."
  (when value
    (truncate-string-to-width
     (if (stringp value) value (format "%S" value))
     8000 nil nil t)))

(defun chat-agent--task-outcome (event)
  "Return the durable task outcome justified by agent-end EVENT."
  (let ((status (plist-get event :status))
        (reason (plist-get event :reason))
        (content (chat-agent--task-result (plist-get event :content))))
    (pcase status
      ('completed (if (string-blank-p (or content "")) 'partial 'completed))
      ('stopped
       (if (memq reason '(work-plan-blocked capability-snapshot-stale
                                            requirement-blocked))
           'blocked
         'partial))
      ('cancelled 'cancelled)
      (_ 'failed))))

(defun chat-agent--task-metadata-id (task key)
  "Return text identity KEY from TASK metadata."
  (let ((value (alist-get key (chat-task-metadata task))))
    (and (stringp value) (not (string-empty-p value)) value)))

(defun chat-agent--set-task-metadata (task key value)
  "Set durable TASK metadata KEY to VALUE."
  (setf (chat-task-metadata task)
        (cons (cons key value)
              (assq-delete-all key (copy-tree (chat-task-metadata task)))))
  task)

(defconst chat-agent--runtime-task-metadata-keys
  '("adapter" "restartPolicy" "runId" "planId" "workTargetId"
    "workspaceId" "closeoutId")
  "Task metadata keys owned exclusively by the Agent runtime.")

(defun chat-agent--external-task-metadata (metadata)
  "Return caller METADATA without Agent runtime-owned keys."
  (cl-remove-if
   (lambda (entry)
     (let ((key (and (consp entry) (car entry))))
       (member (cond
                ((symbolp key) (symbol-name key))
                ((stringp key) key))
               chat-agent--runtime-task-metadata-keys)))
   (copy-tree metadata)))

(defun chat-agent--linked-requirement (task)
  "Return TASK's declared requirement intake, or signal when unresolved."
  (when-let* ((intake-id
               (chat-agent--task-metadata-id task 'requirementIntakeId)))
    (let ((session-id (chat-task-session-id task)))
      (unless session-id
        (error "Linked requirement %s has no owning session" intake-id))
      (or (chat-requirement-get session-id intake-id)
          (error "Linked requirement %s does not exist in session %s"
                 intake-id session-id)))))

(defun chat-agent--settle-task-requirement (task outcome reason)
  "Settle every requirement owned by TASK for OUTCOME, or signal.
Only completion and cancellation close intake.  Partial, blocked and failed
tasks deliberately leave their requirement pending for later reconciliation."
  (let ((target (pcase outcome
                  ('completed 'completed)
                  ('cancelled 'cancelled))))
    (when target
      ;; Preserve the declared-admission fail-closed contract even if the
      ;; intake store is damaged after dispatch began.
      (chat-agent--linked-requirement task)
      (chat-requirement-settle-task
       (chat-task-session-id task) (chat-task-id task) target
       (or (chat-agent--task-result reason)
           (format "linked task %s" outcome))))))

(defun chat-agent--closeout-id (task)
  "Return TASK's durable closeout id, if declared."
  (chat-agent--task-metadata-id task 'closeoutId))

(defun chat-agent--closeout (task)
  "Return TASK's durable closeout, or signal when declared but absent."
  (when-let ((closeout-id (chat-agent--closeout-id task)))
    (or (chat-closeout-get (chat-task-session-id task) closeout-id)
        (error "Declared closeout %s is missing" closeout-id))))

(cl-defun chat-agent--closeout-record
    (task name status &key evidence-id summary error)
  "Record TASK closeout condition NAME with STATUS."
  (when-let ((closeout (chat-agent--closeout task)))
    (chat-closeout-record-condition
     (chat-task-session-id task) (chat-closeout-id closeout)
     (chat-closeout-revision closeout) name status
     :evidence-id evidence-id :summary summary :error error)))

(defun chat-agent--closeout-plan (task session)
  "Return the work plan governed by TASK in SESSION, if any."
  (when session
    (let ((plan-id (chat-agent--task-metadata-id task 'planId)))
      (or (and plan-id (chat-work-plan-find session plan-id))
          (when-let ((plan (chat-work-plan-current session)))
            (and (or (null (chat-work-plan-task-id plan))
                     (equal (chat-task-id task)
                            (chat-work-plan-task-id plan)))
                 plan))))))

(defun chat-agent--closeout-pending-names (closeout)
  "Return unsatisfied required condition names from CLOSEOUT."
  (mapcar
   #'chat-closeout-condition-name
   (seq-filter
    (lambda (condition)
      (and (chat-closeout-condition-required condition)
           (not (eq (chat-closeout-condition-status condition) 'satisfied))))
    (chat-closeout-conditions closeout))))

(defun chat-agent--record-plan-closeout (task session outcome)
  "Record TASK's plan postcondition for OUTCOME in SESSION."
  (when (chat-agent--closeout task)
    (let ((plan (chat-agent--closeout-plan task session)))
      (cond
       ((null plan)
        (chat-agent--closeout-record
         task "plan-terminal" 'satisfied
         :evidence-id (format "%s:no-plan" (chat-agent--closeout-id task))
         :summary "No work plan is bound to this task."))
       ((or (eq (chat-work-plan-status plan) 'completed)
            (and (eq outcome 'cancelled)
                 (eq (chat-work-plan-status plan) 'cancelled)))
        (chat-agent--closeout-record
         task "plan-terminal" 'satisfied
         :evidence-id
         (format "%s:%d" (chat-work-plan-id plan)
                 (chat-work-plan-revision plan))
         :summary (format "Work plan ended %s."
                          (chat-work-plan-status plan))))
       (t
        (chat-agent--closeout-record
         task "plan-terminal" 'failed
         :error (format "Work plan remains %s."
                        (chat-work-plan-status plan))))))))

(defun chat-agent--record-requirement-closeout (task outcome reason)
  "Settle and record TASK requirements when closeout prerequisites permit."
  (when-let ((closeout (chat-agent--closeout task)))
    (cond
     ((eq outcome 'cancelled)
      (condition-case err
          (progn
            (chat-agent--settle-task-requirement task outcome reason)
            (chat-agent--closeout-record
             task "requirements-settled" 'satisfied
             :evidence-id (format "%s:cancelled" (chat-task-id task))
             :summary "Task-owned requirements were cancelled."))
        (error
         (chat-agent--closeout-record
          task "requirements-settled" 'failed
          :error (error-message-string err))
         (signal (car err) (cdr err)))))
     ((not (eq outcome 'completed))
      (chat-agent--closeout-record
       task "requirements-settled" 'failed
       :error (format "Task ended %s; requirements remain pending." outcome)))
     ((chat-closeout-required-ready-p closeout "requirements-settled")
      (condition-case err
          (progn
            (chat-agent--settle-task-requirement task outcome reason)
            (chat-agent--closeout-record
             task "requirements-settled" 'satisfied
             :evidence-id (format "%s:requirements" (chat-task-id task))
             :summary "Every task-owned requirement reached completed."))
        (error
         (chat-agent--closeout-record
          task "requirements-settled" 'failed
          :error (error-message-string err))
         (signal (car err) (cdr err))))))))

(defun chat-agent--finish-task (task event &optional session)
  "Finish tracked TASK from an agent-end EVENT and return its outcome."
  (if (chat-task-terminal-p task)
      (chat-task-status task)
    (let* ((outcome (chat-agent--task-outcome event))
           (content (chat-agent--task-result (plist-get event :content)))
           (reason (chat-agent--task-result (plist-get event :reason))))
      (chat-agent--set-task-metadata task 'closeoutOutcome
                                     (symbol-name outcome))
      (chat-task-transition task 'closing :result content :error reason)
      (condition-case err
          (progn
            (when (chat-agent--closeout task)
              (chat-agent--closeout-record
               task "agent-termination" 'satisfied
               :evidence-id
               (or (chat-agent--task-metadata-id task 'runId)
                   (format "%s:agent-end" (chat-task-id task)))
               :summary (format "Agent runtime ended %s."
                                (plist-get event :status)))
              (chat-agent--record-plan-closeout task session outcome)
              (chat-agent--record-requirement-closeout task outcome reason))
            (unless (chat-agent--closeout task)
              (chat-agent--settle-task-requirement task outcome reason))
            (when (and (eq outcome 'completed)
                       (when-let ((closeout (chat-agent--closeout task)))
                         (not (eq (chat-closeout-status closeout) 'completed))))
              (let* ((closeout (chat-agent--closeout task))
                     (pending (chat-agent--closeout-pending-names closeout)))
                (setq outcome 'partial
                      reason (format "Closeout incomplete: %s"
                                     (string-join pending ", "))))))
        (error
         (setq outcome 'partial
               reason (format "Task closeout failed: %s"
                              (error-message-string err)))))
      (chat-task-transition
       task outcome :result content
       :error (unless (eq outcome 'completed)
                (or reason
                    (and (string-blank-p (or content ""))
                         "Agent ended without a final answer.")
                    (format "Agent ended %s" outcome))))
      outcome)))

(defun chat-agent-reconcile-task-closeout (task-or-id)
  "Complete safe local closeout for a partial TASK-OR-ID.

External postconditions must already have been observed and recorded through
`chat-closeout-record-condition' or `chat-closeout-retry-condition'.  This
function never executes remote, integration, workspace or local cleanup."
  (let* ((task (if (chat-task-p task-or-id)
                   task-or-id
                 (or (chat-task-get task-or-id)
                     (error "Task not found: %s" task-or-id))))
         (outcome (chat-agent--task-metadata-id task 'closeoutOutcome))
         (closeout (chat-agent--closeout task)))
    (unless closeout
      (error "Task %s has no composed closeout" (chat-task-id task)))
    (unless (and (chat-task-terminal-p task)
                 (equal outcome "completed"))
      (error "Task %s is not a recoverable completed execution"
             (chat-task-id task)))
    (unless (chat-closeout-required-ready-p closeout "requirements-settled")
      (error "Closeout %s still has unsatisfied postconditions: %s"
             (chat-closeout-id closeout)
             (string-join (chat-agent--closeout-pending-names closeout) ", ")))
    (condition-case err
        (progn
          (chat-agent--settle-task-requirement
           task 'completed "reconciled composed closeout")
          (chat-agent--closeout-record
           task "requirements-settled" 'satisfied
           :evidence-id (format "%s:requirements" (chat-task-id task))
           :summary "Every task-owned requirement reached completed."))
      (error
       (chat-agent--closeout-record
        task "requirements-settled" 'failed
        :error (error-message-string err))
       (signal (car err) (cdr err))))
    (chat-agent--closeout task)))

(defun chat-agent--default-closeout-postconditions (config)
  "Return built-in and explicit postconditions declared by CONFIG."
  (append
   '(((name . "agent-termination") (scope . "remote")
      (required . t) (retryPolicy . "never"))
     ((name . "plan-terminal") (scope . "local")
      (required . t) (retryPolicy . "observe"))
     ((name . "requirements-settled") (scope . "local")
      (required . t) (retryPolicy . "idempotent")))
   (copy-tree (plist-get config :closeout-postconditions))))

(defun chat-agent--create-task (config)
  "Create the foreground runtime task requested by CONFIG."
  (let* ((session (plist-get config :session))
         (provider (plist-get config :provider))
         (model (plist-get config :model))
         (task-id (or (plist-get config :task-id)
                      (chat-session-new-message-id "agent-task")))
         (run-id (plist-get config :run-id))
         (plan (and session (chat-work-plan-current session)))
         (plan-id (and plan (chat-work-plan-id plan)))
         (workspace
          (and session (fboundp 'chat-workspace-get)
               (chat-workspace-get session)))
         (work-target-id
          (and session
               (chat-session-metadata-get session 'activeWorkTargetId)))
         (closeout-id (and session (chat-session-new-message-id "closeout")))
         (metadata
          (append
           '((adapter . "agent")
             (restartPolicy . "attach"))
           `((runId . ,run-id))
           (when plan-id `((planId . ,plan-id)))
           (when work-target-id `((workTargetId . ,work-target-id)))
           (when workspace `((workspaceId . ,(chat-workspace-id workspace))))
           (when closeout-id `((closeoutId . ,closeout-id)))
           (chat-agent--external-task-metadata
            (plist-get config :task-metadata))))
         (task
          (chat-task-adopt
           :id task-id
           :parent-id
           (chat-agent--parent-task-id
            session (plist-get config :parent-task-id))
           :kind (or (plist-get config :task-kind) 'agent)
           :title (or (plist-get config :task-title)
                      (and session (chat-session-name session))
                      "Agent run")
           :status 'queued
           :session-id (and session (chat-session-id session))
           :source 'agent
           :payload
           `((provider . ,(and provider (symbol-name provider)))
             (model . ,model)
             (runId . ,run-id)
             (transport . ,(symbol-name
                            (or (plist-get config :transport) 'sync))))
           :metadata metadata
           :child-policy 'cancel)))
    (when closeout-id
      (condition-case err
          (chat-closeout-open
           session task-id run-id (chat-agent--default-closeout-postconditions config)
           :id closeout-id :plan-id plan-id
           :workspace-id (and workspace (chat-workspace-id workspace)))
        (error
         (chat-task-transition task 'failed :error (error-message-string err))
         (signal (car err) (cdr err)))))
    (chat-task-transition task 'running)
    (when-let* ((intake-id
                 (chat-agent--task-metadata-id task 'requirementIntakeId)))
      (condition-case err
          (let ((intake (chat-agent--linked-requirement task)))
            (chat-requirement-link-task
             (chat-task-session-id task) intake-id
             (chat-requirement-intake-revision intake) (chat-task-id task)))
        (error
         (chat-task-transition task 'failed
                               :error (error-message-string err))
         (signal (car err) (cdr err)))))
    (when session
      (chat-goal-link-task session (chat-task-id task)))
    task))

(defun chat-agent-start (config)
  "Start an agent run from CONFIG and return the run state.

CONFIG is a plist with these keys:

  :provider        provider symbol (required)
  :model           concrete remote model name (optional only when the provider
                   registration supplies one)
  :messages        initial list of chat-message structs (required)
  :session         session passed to tool execution
  :profile         optional agent profile id
  :project-root    root used for trusted project extension discovery
  :context-target-path
                   target path used for scoped context selection
  :context-fragments
                   typed standing context retained until request projection
  :track-task      non-nil records this run as a durable runtime task
  :task-id         optional stable id for the tracked task
  :parent-task-id  optional parent id for the tracked task
  :task-title      optional display title for the tracked task
  :task-kind       optional task kind, default `agent'
  :task-metadata   durable alist linking admitted input and requirement ids
  :transport       `sync' (default) or `stream'
  :send-mode       input behavior active when this run was dispatched
  :on-event        event callback (lambda (event))
  :should-stop-fn  optional stop predicate (lambda (run processed))
  :incorporation-fn     optional (lambda (run)) returning extra messages
  :followup-fn     optional (lambda (processed)) returning follow-up text
  :transform-context-fn
                   optional (lambda (run messages)) returning messages
                   for each step after pre-step hooks
  :prepare-next-turn-fn
                   optional (lambda (run processed)) returning messages
                   to append before any continued turn
  :queue-mode      `fifo' (default) or `lifo' for incorporation/follow-up queues
  :max-steps       step limit, default `chat-agent-max-steps'
  :native-tools    override `chat-agent-native-tools' for this run
  :request-options extra plist passed to the transport
  :followup-request-options
                   options merged over :request-options from the
                   second turn on, so follow-up requests can use a
                   different timeout or budget

Events are delivered synchronously through :on-event.  The final
`agent-end' event carries :status one of `completed', `stopped',
`error', or `cancelled', plus accumulated :content, :tool-calls,
:tool-results, :tool-events, :raw-request, :raw-response, and :steps."
  (setq config (chat-agent-profile-prepare-config config))
  (let* ((session (plist-get config :session))
         (provider (plist-get config :provider))
         (attach-record (plist-get config :attach-record))
         (attach-plan (plist-get config :attach-plan)))
    (unless (symbolp provider)
      (error "Agent run requires a provider symbol"))
    (let* ((model (or (plist-get config :model)
                      (and session
                           (eq provider (chat-session-model-id session))
                           (chat-session-model-name session))
                      (plist-get (chat-llm-get-provider-config provider)
                                 :model)))
           (request-options
            (plist-put (copy-tree (plist-get config :request-options))
                       :model model))
           (_validated-model
            (unless (and (stringp model) (not (string-blank-p model)))
              (error "Agent run requires a concrete model for %s" provider)))
           (_validated-attachment
            (when attach-record
              (let* ((context
                      (chat-run-intervention-execution-context attach-record))
                     (stored-profile
                      (chat-run-intervention-execution-context-get
                       context 'profileId))
                     (resolved-profile (plist-get config :profile-resolved)))
                (unless (and
                         (equal (symbol-name provider)
                                (chat-run-intervention-execution-context-get
                                 context 'provider))
                         (equal model
                                (chat-run-intervention-execution-context-get
                                 context 'model))
                         (equal stored-profile
                                (and resolved-profile
                                     (symbol-name
                                      (chat-agent-profile-id
                                       resolved-profile)))))
                  (error "Agent restart provider, model, or profile changed")))))
           (run-id (or (plist-get config :run-id)
                       (chat-session-new-message-id "agent-run")))
           (config (plist-put
                    (plist-put
                     (plist-put config :model model)
                     :request-options request-options)
                    :run-id run-id))
         (previous-active-id
          (and (null attach-record) session
               (cdr (assoc 'activeTaskId
                           (chat-session-metadata session)))))
         (task (if attach-record
                   (chat-task-get (chat-run-intervention-task-id attach-record))
                 (and (plist-get config :track-task)
                      (chat-agent--create-task config))))
         (on-event (plist-get config :on-event))
         (run (chat-agent--run-create
              :provider provider
              :model model
              :messages (plist-get config :messages)
              :session session
              :execution-session (plist-get config :execution-session)
              :profile (plist-get config :profile-resolved)
              :task-id (and task (chat-task-id task))
              :run-id run-id
              :project-root (plist-get config :project-root)
              :context-target-path (plist-get config :context-target-path)
              :context-fragments (plist-get config :context-fragments)
              :progress-state (chat-agent-progress-state-create)
              :failure-state (chat-agent-failure-state-create)
              :transport (or (plist-get config :transport) 'sync)
              :send-mode (plist-get config :send-mode)
              :on-event
              (lambda (event)
                (when (and task (eq (plist-get event :type) 'agent-end))
                  (condition-case err
                      (setq event
                            (plist-put
                             (plist-put event :task-id (chat-task-id task))
                             :task-outcome
                             (chat-agent--finish-task task event session)))
                    (error
                     (unless (chat-task-terminal-p task)
                       (chat-task-transition
                        task 'partial
                        :result (chat-agent--task-result
                                 (plist-get event :content))
                        :error (format "Task closeout failed: %s"
                                       (error-message-string err))))
                     (setq event
                           (plist-put
                            (plist-put
                             (plist-put event :task-id (chat-task-id task))
                             :task-outcome 'partial)
                            :task-outcome-error
                            (error-message-string err)))))
                  (when-let ((closeout (ignore-errors
                                        (chat-agent--closeout task))))
                    (setq event
                          (plist-put
                           (plist-put event :closeout-id
                                      (chat-closeout-id closeout))
                           :closeout
                           (chat-closeout-summary closeout))))
                  (chat-agent--set-active-task-id
                   session previous-active-id))
                (when on-event
                  (funcall on-event event)))
              :should-stop-fn (plist-get config :should-stop-fn)
              :incorporation-fn (plist-get config :incorporation-fn)
              :followup-fn (plist-get config :followup-fn)
              :transform-context-fn (plist-get config :transform-context-fn)
              :prepare-next-turn-fn (plist-get config :prepare-next-turn-fn)
              :max-steps (or (plist-get config :max-steps)
                             chat-agent-max-steps)
              :step-budget (or (plist-get config :max-steps)
                               chat-agent-max-steps)
              :request-options request-options
              :followup-request-options
              (plist-get config :followup-request-options)
              :queue-mode (or (plist-get config :queue-mode) 'fifo)
              :read-set (make-hash-table :test 'equal)
              :native-tools (if (plist-member config :native-tools)
                                (plist-get config :native-tools)
                              chat-agent-native-tools))))
    (when attach-record
      (unless (and task
                   (memq (chat-task-status task) '(running needs-attention)))
        (error "Agent restart task is missing or not attachable: %s"
               (chat-run-intervention-task-id attach-record))))
    (when task
      (chat-agent--set-active-task-id session (chat-task-id task))
      (when-let ((execution (chat-agent-run-state-execution-session run)))
        (chat-session-metadata-set execution 'activeTaskId
                                   (chat-task-id task)))
      (setf (chat-task-cancel-function task)
            (lambda (_task _reason)
              (when (chat-agent-active-p run)
                (chat-agent-cancel run)))))
    (condition-case err
        (progn
          (when attach-record
            (chat-agent--restore-execution-context
             run (chat-run-intervention-execution-context attach-record)))
          (if attach-record
              (progn
                (when (eq (chat-task-status task) 'needs-attention)
                  (chat-task-transition task 'running :error nil))
                (chat-run-intervention-attach-runtime
                 session run-id (chat-run-intervention-revision attach-record)
                 run)
                (chat-agent--install-restart-continuation run attach-plan))
            (when (and session
                     (chat-session-id session)
                     (chat-session-created-at session)
                     (chat-session-updated-at session))
            (chat-run-intervention-open
             session run-id :task-id (chat-agent-run-state-task-id run)
             :phase 'preparing :next-action 'dispatch-model
             :execution-context (chat-agent--execution-context run))
              (chat-run-intervention-register-runtime session run-id run))
            (chat-agent--emit run 'agent-start)
            (when (chat-agent-run-state-profile run)
              (chat-agent--emit run 'profile-resolved
                                :profile (chat-agent-run-state-profile run)))
            (chat-agent--turn run))
          run)
      (error
       (when session
         (chat-run-intervention-unregister-runtime session run-id run))
       (when (and task (not (chat-task-terminal-p task)))
         (if attach-record
             (chat-task-transition task 'needs-attention
                                   :error (error-message-string err))
           (chat-task-transition task 'failed
                                 :error (error-message-string err))))
       (chat-agent--set-active-task-id session previous-active-id)
       (signal (car err) (cdr err)))))))

(defun chat-agent-attach (config)
  "Attach CONFIG callbacks and runtime services to one durable paused run."
  (let* ((session (plist-get config :session))
         (run-id (or (plist-get config :run-id)
                     (when-let* ((active (and session
                                              (chat-run-intervention-active
                                               session))))
                       (chat-run-intervention-run-id active))))
         (record (and session run-id
                      (chat-run-intervention-current session run-id))))
    (unless record
      (user-error "No durable Agent run is available to attach"))
    (let ((existing (chat-run-intervention-runtime-run session run-id)))
      (if existing
          existing
        (unless (memq (chat-run-intervention-state record) '(paused held))
          (user-error "Agent run is not paused or held: %s"
                      (chat-run-intervention-state record)))
        (let* ((context (chat-run-intervention-execution-context record))
               (get (lambda (key)
                      (chat-run-intervention-execution-context-get context key)))
               (profile-id (funcall get 'profileId))
               (provider (intern (funcall get 'provider)))
               (model (funcall get 'model))
               (transport (intern (funcall get 'transport)))
               (plan (chat-run-intervention-reconstruct-continuation
                      session run-id)))
          (unless (plist-get plan :ready)
            (user-error
             "Agent run has unresolved tool effects; reconcile them first"))
          (chat-agent-start
           (append
            (list :session session :provider provider :model model
                  :profile (and profile-id (intern profile-id))
                  :transport transport :run-id run-id :track-task t
                  :attach-record record :attach-plan plan)
            config)))))))

(defun chat-agent--cancel-owned-work (run)
  "Cancel transport and tool work owned by RUN and return unresolved IDs."
  (let (unresolved)
    (dolist (fn (chat-agent-run-state-cancel-functions run))
      (condition-case _err
          (let ((outcome (funcall fn run)))
            (setq unresolved
                  (append (plist-get outcome :uncancelled-call-ids)
                          unresolved)))
        (error (push "tool-scheduler" unresolved))))
    (let ((handle (chat-agent-run-state-handle run)))
      (condition-case _err
          (cond
           ((functionp handle)
            (let ((outcome (funcall handle)))
              (when (and (listp outcome)
                         (plist-member outcome :status)
                         (not (memq (plist-get outcome :status)
                                    '(cancelled already-terminal))))
                (push "model-request" unresolved))))
           ((and handle (buffer-live-p handle))
            (chat-llm-cancel-request handle))
           ((processp handle)
            (when (process-live-p handle)
              (delete-process handle)))
           ((timerp handle)
            (cancel-timer handle))
           (handle (push "model-request" unresolved)))
        (error (push "model-request" unresolved))))
    (setf (chat-agent-run-state-handle run) nil)
    (delete-dups (nreverse unresolved))))

(defun chat-agent-cancel (run)
  "Cancel RUN and return non-nil when a live run was cancelled."
  (when (chat-agent-active-p run)
    (setf (chat-agent-run-state-cancelled run) t)
    (chat-agent--cancel-owned-work run)
    (chat-agent--finish run 'cancelled nil)
    t))

(defun chat-agent--intervention-operation-id (run operation)
  "Return a fresh durable identity for RUN's control OPERATION."
  (chat-session-new-message-id
   (format "%s-%s" (chat-agent-run-state-run-id run) operation)))

(defun chat-agent--request-intervention (run operation &optional operation-id)
  "Request OPERATION for live RUN through its durable state machine."
  (when (chat-agent-active-p run)
    (let* ((session (chat-agent-run-state-session run))
           (run-id (chat-agent-run-state-run-id run))
           (record (and session
                        (chat-run-intervention-current session run-id)))
           (state (and record (chat-run-intervention-state record))))
      (unless record
        (user-error "This run has no durable intervention record"))
      (cond
       ((or (and (eq operation 'pause) (memq state '(pause-pending paused)))
            (and (eq operation 'hold) (memq state '(hold-pending held)))
            (and (eq operation 'resume) (eq state 'running))
            (and (eq operation 'stop) (memq state '(stopping stopped))))
        record)
       (t
        (chat-run-intervention-request
         session run-id (chat-run-intervention-revision record) operation
         (or operation-id
             (chat-agent--intervention-operation-id run operation))))))))

(defun chat-agent-pause (run &optional operation-id)
  "Pause RUN at its next safe boundary without cancelling current work."
  (chat-agent--request-intervention run 'pause operation-id))

(defun chat-agent-hold (run &optional operation-id)
  "Hold RUN immediately before its next model request boundary."
  (chat-agent--request-intervention run 'hold operation-id))

(defun chat-agent-resume (run &optional operation-id)
  "Resume paused or held RUN exactly once."
  (when-let* ((record
               (chat-agent--request-intervention run 'resume operation-id)))
    (or (chat-agent-continue-intervention run) record)))

(defun chat-agent-add-cancel-function (run function)
  "Register FUNCTION to run when RUN is cancelled."
  (when (and (chat-agent-run-state-p run) (functionp function))
    (setf (chat-agent-run-state-cancel-functions run)
          (cons function (chat-agent-run-state-cancel-functions run)))
    function))

(defun chat-agent-clear-incorporation (run)
  "Clear queued incorporation messages for RUN."
  (when (chat-agent-run-state-p run)
    (setf (chat-agent-run-state-incorporation-queue run) nil)
    t))

(defun chat-agent-clear-follow-ups (run)
  "Clear queued follow-up messages for RUN."
  (when (chat-agent-run-state-p run)
    (setf (chat-agent-run-state-followup-queue run) nil)
    t))

(defun chat-agent-schedule-model-switch
    (run provider model operation-id source request-options)
  "Apply PROVIDER and MODEL to RUN at its next request boundary.
OPERATION-ID and SOURCE identify the user-visible transition.  Scheduling
never cancels or mutates the request already in flight; a newer schedule
replaces an older one that has not yet reached a boundary.  REQUEST-OPTIONS
is the complete provider-specific base for subsequent requests."
  (unless (chat-agent-run-state-p run)
    (user-error "No agent run can accept a model switch"))
  (unless (and (symbolp provider)
               (stringp model)
               (not (string-empty-p model)))
    (user-error "A model switch needs a provider and concrete model"))
  (setf (chat-agent-run-state-pending-model-switch run)
        (list :provider provider
              :model model
              :operation-id operation-id
              :source source
              :request-options (copy-tree request-options)))
  (chat-agent-run-state-pending-model-switch run))

(defun chat-agent-cancel-model-switch (run &optional operation-id)
  "Cancel RUN's pending model switch and return non-nil when one was cleared.
When OPERATION-ID is non-nil, leave a newer or otherwise different operation
alone.  This keeps UI supersession from cancelling intent it did not create."
  (when (chat-agent-run-state-p run)
    (let ((pending (chat-agent-run-state-pending-model-switch run)))
      (when (and pending
                 (or (null operation-id)
                     (equal operation-id (plist-get pending :operation-id))))
        (setf (chat-agent-run-state-pending-model-switch run) nil)
        t))))

(defun chat-agent-stop (run &optional reason operation-id)
  "Force-stop RUN and all work it owns without starting later effects."
  (when (chat-agent-active-p run)
    (let* ((session (chat-agent-run-state-session run))
           (run-id (chat-agent-run-state-run-id run)))
      (when (and session
                 (chat-run-intervention-current session run-id))
        (chat-agent--request-intervention run 'stop operation-id))
      ;; Set first so transport and tool callbacks racing cancellation are
      ;; observational only and cannot schedule another request or effect.
      (setf (chat-agent-run-state-cancelled run) t)
      (let ((unresolved (chat-agent--cancel-owned-work run)))
        (when (and session
                   (chat-run-intervention-current session run-id))
          (chat-run-intervention-cancel-open-tool-calls
           session run-id (format "%s" (or reason 'force-stopped))
           unresolved))
        (chat-agent--finish
         run 'stopped
         (if unresolved
             (list :kind (or reason 'force-stopped)
                   :uncancelled-operation-ids unresolved)
           (or reason 'force-stopped))))
      t)))

(defun chat-agent--queue-message (run queue message)
  "Queue MESSAGE on RUN QUEUE respecting queue mode."
  (let* ((getter (pcase queue
                   ('incorporation #'chat-agent-run-state-incorporation-queue)
                   ('successor-incorporation
                    #'chat-agent-run-state-successor-incorporation-queue)
                   ('followup #'chat-agent-run-state-followup-queue)))
         (current (funcall getter run))
         (next (cons message current)))
    (pcase queue
      ('incorporation
       (setf (chat-agent-run-state-incorporation-queue run) next))
      ('successor-incorporation
       (setf (chat-agent-run-state-successor-incorporation-queue run) next))
      ('followup
       (setf (chat-agent-run-state-followup-queue run) next)))))

(defun chat-agent-incorporate (run message &optional point)
  "Admit MESSAGE at RUN's exact structured Incorporation POINT.
POINT defaults to the boundary selected by the current Run Stage.

Also gives the run its budget back, counted from where it has got to, so
that the newest input has as many steps as the first one did.  Without
this, input arriving mid-run spends the budget instead of bringing any.

Only `next-step' refreshes the current Run's Step budget and resumes a held
request.  `successor-run' is retained for the scheduler after RUN settles."
  (when (and (chat-agent-run-state-p run) message)
    (let* ((point (or point (chat-agent-incorporation-point run)))
           (kind (plist-get point :kind)))
      (unless (and (chat-agent--incorporation-point-valid-p point)
                   (equal point (chat-agent-incorporation-point run)))
        (error "Invalid Incorporation Point %S for Run Stage %S"
               point (chat-agent-run-state-run-stage run)))
      (chat-agent--queue-message
       run (pcase kind
             ('next-step 'incorporation)
             ('successor-run 'successor-incorporation))
       message)
      (chat-agent--emit run 'incorporation-admitted
                        :message message :point point
                        :run-stage (chat-agent-run-state-run-stage run))
      (when (eq kind 'next-step)
        (when-let ((budget (chat-agent-run-state-step-budget run)))
          (setf (chat-agent-run-state-max-steps run)
                (+ (chat-agent-run-state-step run) budget))))
      (when-let* ((session (chat-agent-run-state-session run))
                  (run-id (chat-agent-run-state-run-id run))
                  (record (chat-run-intervention-current session run-id)))
        (if (and (eq kind 'next-step)
                 (eq 'held (chat-run-intervention-state record)))
            (progn
              (chat-run-intervention-request
               session run-id (chat-run-intervention-revision record)
               'resume
               (chat-agent--intervention-operation-id run 'incorporate-resume)
               :execution-context (chat-agent--execution-context run))
              (chat-agent-continue-intervention run))
          (chat-agent--persist-execution-context run)))
      message)))

(defun chat-agent-follow-up (run message)
  "Queue MESSAGE to run only after RUN would otherwise stop."
  (when (and (chat-agent-run-state-p run) message)
    (chat-agent--queue-message
     run 'followup message)
    message))

(provide 'chat-agent)
;;; chat-agent.el ends here
