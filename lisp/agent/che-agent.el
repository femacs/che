;;; che-agent.el --- Stateful agent wrapper around the kernel loop -*- lexical-binding: t -*-

;; Copyright (C) 2026 che contributors
;; License: 1PL (One Public License) - https://license.pub/1pl/

;; Author: che contributors
;; Keywords: chat, agent, tools

;; This file is not part of GNU Emacs.

;;; Commentary:

;; Public API for the agent kernel.  The loop lives in
;; `che-agent-loop'.  This file owns construction, cancellation,
;; incorporation and follow-up queues.

;;; Code:

(require 'cl-lib)
(require 'subr-x)
(require 'che-agent-types)
(require 'che-agent-progress)
(require 'che-agent-loop)
(require 'che-agent-profile)
(require 'che-llm)
(require 'che-task)
(require 'che-goal)
(require 'che-requirement)
(require 'che-closeout)
(require 'che-work-plan)
(require 'che-workspace)
(require 'che-run-intervention)
(require 'che-context)

(defun che-agent-ending-p (run)
  "Return non-nil when RUN is settled or fenced by a pending terminal operation."
  (and (che-agent-run-state-p run)
       (or (che-agent-run-state-done run)
           (eq 'closing (che-agent-run-state-status run)))))

(defun che-agent-active-p (run)
  "Return non-nil while RUN is still in flight."
  (and (che-agent-run-state-p run)
       (not (che-agent-run-state-done run))))

(defun che-agent-safe-checkpoint (run)
  "Return RUN's bounded safe-checkpoint estimate, or nil.
The result is runtime-authored evidence suitable for requirement admission."
  (let ((at-ms (and (che-agent-run-state-p run)
                    (che-agent-run-state-safe-checkpoint-at-ms run))))
    (when (and (not (che-agent-ending-p run))
               (integerp at-ms)
               (>= at-ms (round (* 1000 (float-time))))
               (symbolp (che-agent-run-state-safe-checkpoint-basis run))
               (stringp (che-agent-run-state-task-id run)))
      (list :at-ms at-ms
            :basis (che-agent-run-state-safe-checkpoint-basis run)
            :phase (che-agent-run-state-phase run)
            :task-id (che-agent-run-state-task-id run)))))

(defun che-agent--parent-task-id (session explicit-id)
  "Return a running parent task from EXPLICIT-ID or SESSION metadata."
  (let* ((metadata (and session (che-session-metadata session)))
         (id (or explicit-id
                 (cdr (assoc 'activeTaskId metadata))
                 (cdr (assoc 'parentTaskId metadata))))
         (task (and id (che-task-get id))))
    (and task (eq (che-task-status task) 'running) id)))

(defun che-agent--set-active-task-id (session id)
  "Stage SESSION's active task marker to ID without changing live metadata."
  (when session
    (let* ((key (che-session--authority-key session))
           (store (or (che-session-store-get (car key) (cdr key))
                      (che-session-storage session))))
      (unless (che-session-store-frozen-p store)
        (if (che-session-store-publication store)
            (che-session-store--defer-control
             store (lambda () (che-agent--set-active-task-id session id))
             ;; The owning publication already reports and fences refusal.
             (lambda (_handle) nil))
          (let* ((predecessor (che-session--owned-predecessor store))
                 (source (if predecessor
                             (plist-get (che-session-store-candidate-sealed predecessor)
                                        :session)
                           session)))
            (unless (equal id (che-session-metadata-get source 'activeTaskId))
              (che-session-update-metadata-async
               session (when id (list (cons 'activeTaskId id)))
               (unless id '(activeTaskId))))))))))

(defun che-agent--task-result (value)
  "Return VALUE bounded for durable task storage."
  (when value
    (truncate-string-to-width
     (if (stringp value) value (format "%S" value))
     8000 nil nil t)))

(defun che-agent--task-outcome (event)
  "Return the durable task outcome justified by agent-end EVENT."
  (let ((status (plist-get event :status))
        (reason (plist-get event :reason))
        (content (che-agent--task-result (plist-get event :content))))
    (pcase status
      ('completed (if (string-blank-p (or content "")) 'partial 'completed))
      ('stopped
       (if (memq reason '(work-plan-blocked capability-snapshot-stale
                                            requirement-blocked))
           'blocked
         'partial))
      ('cancelled 'cancelled)
      (_ 'failed))))

(defun che-agent--task-metadata-id (task key)
  "Return text identity KEY from TASK metadata."
  (let ((value (alist-get key (che-task-metadata task))))
    (and (stringp value) (not (string-empty-p value)) value)))

(defun che-agent--set-task-metadata (task key value)
  "Set durable TASK metadata KEY to VALUE."
  (setf (che-task-metadata task)
        (cons (cons key value)
              (assq-delete-all key (copy-tree (che-task-metadata task)))))
  task)

(defconst che-agent--runtime-task-metadata-keys
  '("adapter" "restartPolicy" "runId" "planId" "workTargetId"
    "workspaceId" "closeoutId" "requestEvidence")
  "Task metadata keys owned exclusively by the Agent runtime.")

(defun che-agent--external-task-metadata (metadata)
  "Return caller METADATA without Agent runtime-owned keys."
  (cl-remove-if
   (lambda (entry)
     (let ((key (and (consp entry) (car entry))))
       (member (cond
                ((symbolp key) (symbol-name key))
                ((stringp key) key))
               che-agent--runtime-task-metadata-keys)))
   (copy-tree metadata)))

(defun che-agent--linked-requirement (task)
  "Return TASK's declared requirement intake, or signal when unresolved."
  (when-let* ((intake-id
               (che-agent--task-metadata-id task 'requirementIntakeId)))
    (let ((session-id (che-task-session-id task)))
      (unless session-id
        (error "Linked requirement %s has no owning session" intake-id))
      (or (che-requirement-get session-id intake-id)
          (error "Linked requirement %s does not exist in session %s"
                 intake-id session-id)))))

(defun che-agent--settle-task-requirement (task outcome reason)
  "Settle every requirement owned by TASK for OUTCOME, or signal.
Only completion and cancellation close intake.  Partial, blocked and failed
tasks deliberately leave their requirement pending for later reconciliation."
  (let ((target (pcase outcome
                  ('completed 'completed)
                  ('cancelled 'cancelled))))
    (when target
      ;; Preserve the declared-admission fail-closed contract even if the
      ;; intake store is damaged after dispatch began.
      (che-agent--linked-requirement task)
      (che-requirement-settle-task
       (che-task-session-id task) (che-task-id task) target
       (or (che-agent--task-result reason)
           (format "linked task %s" outcome))))))

(defun che-agent--closeout-id (task)
  "Return TASK's durable closeout id, if declared."
  (che-agent--task-metadata-id task 'closeoutId))

(defun che-agent--closeout (task)
  "Return TASK's durable closeout, or signal when declared but absent."
  (when-let ((closeout-id (che-agent--closeout-id task)))
    (or (che-closeout-get (che-task-session-id task) closeout-id)
        (error "Declared closeout %s is missing" closeout-id))))

(cl-defun che-agent--closeout-record
    (task name status &key evidence-id summary error)
  "Record TASK closeout condition NAME with STATUS."
  (when-let ((closeout (che-agent--closeout task)))
    (che-closeout-record-condition
     (che-task-session-id task) (che-closeout-id closeout)
     (che-closeout-revision closeout) name status
     :evidence-id evidence-id :summary summary :error error)))

(defun che-agent--plan-applies-to-task-p (plan session task-id)
  "Return non-nil when PLAN in SESSION is unassigned or owned by TASK-ID."
  (and plan session
       (equal (che-work-plan-session-id plan) (che-session-id session))
       (or (null (che-work-plan-task-id plan))
           (equal task-id (che-work-plan-task-id plan)))))

(defun che-agent--closeout-plan (task session)
  "Return TASK's plan in SESSION, refusing an invalid declared binding."
  (when session
    (let* ((plan-id (che-agent--task-metadata-id task 'planId))
           (plan (if plan-id (che-work-plan-find session plan-id)
                   (che-work-plan-current session))))
      (cond
       ((che-agent--plan-applies-to-task-p plan session (che-task-id task))
        plan)
       (plan-id
        (error "Declared work plan %s is missing or belongs to another task"
               plan-id))))))

(defun che-agent--closeout-pending-names (closeout)
  "Return unsatisfied required condition names from CLOSEOUT."
  (mapcar
   #'che-closeout-condition-name
   (seq-filter
    (lambda (condition)
      (and (che-closeout-condition-required condition)
           (not (eq (che-closeout-condition-status condition) 'satisfied))))
    (che-closeout-conditions closeout))))

(defun che-agent--closeout-plans (task session)
  "Return every Plan that must close for TASK in SESSION.
Validate the immutable admission binding before collecting later owned Plans."
  (when session
    (let* ((declared (che-agent--closeout-plan task session))
           (current (che-work-plan-current session))
           (owned (seq-filter
                   (lambda (plan)
                     (and (equal (che-task-id task) (che-work-plan-task-id plan))
                          (equal (che-session-id session)
                                 (che-work-plan-session-id plan))))
                   (che-work-plan-list session)))
           (plans (cl-remove-duplicates
                   (append (and declared (list declared))
                           (and (che-agent--plan-applies-to-task-p
                                 current session (che-task-id task))
                                (list current))
                           owned)
                   :key #'che-work-plan-id :test #'equal)))
      (sort plans (lambda (left right)
                    (string-lessp (che-work-plan-id left)
                                  (che-work-plan-id right)))))))

(defun che-agent--record-plan-closeout (task session outcome)
  "Record TASK's complete Plan set postcondition for OUTCOME in SESSION."
  (when (che-agent--closeout task)
    (let* ((plans (che-agent--closeout-plans task session))
           (unfinished
            (seq-remove
             (lambda (plan)
               (or (eq (che-work-plan-status plan) 'completed)
                   (and (eq outcome 'cancelled)
                        (eq (che-work-plan-status plan) 'cancelled))))
             plans)))
      (cond
       ((null plans)
        (che-agent--closeout-record
         task "plan-terminal" 'satisfied
         :evidence-id (format "%s:no-plan" (che-agent--closeout-id task))
         :summary "No work plan is bound to this task."))
       ((null unfinished)
        (che-agent--closeout-record
         task "plan-terminal" 'satisfied
         :evidence-id
         (concat
          "work-plan-set:"
          (secure-hash
           'sha256
           (json-encode
            `((sessionId . ,(che-task-session-id task))
              (taskId . ,(che-task-id task))
              (plans . ,(vconcat
                         (mapcar (lambda (plan)
                                   `((id . ,(che-work-plan-id plan))
                                     (revision . ,(che-work-plan-revision plan))))
                                 plans)))))))
         :summary
         (format "Work plans ended: %s."
                 (mapconcat (lambda (plan)
                              (format "%s:%d %s" (che-work-plan-id plan)
                                      (che-work-plan-revision plan)
                                      (che-work-plan-status plan)))
                            plans ", "))))
       (t
        (che-agent--closeout-record
         task "plan-terminal" 'failed
         :error
         (format "Work plans remain unfinished: %s."
                 (mapconcat (lambda (plan)
                              (format "%s %s" (che-work-plan-id plan)
                                      (che-work-plan-status plan)))
                            unfinished ", "))))))))

(defun che-agent--record-requirement-closeout (task outcome reason)
  "Settle and record TASK requirements when closeout prerequisites permit."
  (when-let ((closeout (che-agent--closeout task)))
    (cond
     ((eq outcome 'cancelled)
      (condition-case err
          (progn
            (che-agent--settle-task-requirement task outcome reason)
            (che-agent--closeout-record
             task "requirements-settled" 'satisfied
             :evidence-id (format "%s:cancelled" (che-task-id task))
             :summary "Task-owned requirements were cancelled."))
        (error
         (che-agent--closeout-record
          task "requirements-settled" 'failed
          :error (error-message-string err))
         (signal (car err) (cdr err)))))
     ((not (eq outcome 'completed))
      (che-agent--closeout-record
       task "requirements-settled" 'failed
       :error (format "Task ended %s; requirements remain pending." outcome)))
     ((che-closeout-required-ready-p closeout "requirements-settled")
      (condition-case err
          (progn
            (che-agent--settle-task-requirement task outcome reason)
            (che-agent--closeout-record
             task "requirements-settled" 'satisfied
             :evidence-id (format "%s:requirements" (che-task-id task))
             :summary "Every task-owned requirement reached completed."))
        (error
         (che-agent--closeout-record
          task "requirements-settled" 'failed
          :error (error-message-string err))
         (signal (car err) (cdr err))))))))

(defun che-agent--finish-task (task event &optional session)
  "Finish tracked TASK from an agent-end EVENT and return its outcome."
  (if (che-task-terminal-p task)
      (che-task-status task)
    (let* ((outcome (che-agent--task-outcome event))
           (content (che-agent--task-result (plist-get event :content)))
           (reason (che-agent--task-result (plist-get event :reason))))
      (che-agent--set-task-metadata task 'closeoutOutcome
                                     (symbol-name outcome))
      (che-task-transition task 'closing :result content :error reason :session session)
      (condition-case err
          (progn
            (when (che-agent--closeout task)
              (che-agent--closeout-record
               task "agent-termination" 'satisfied
               :evidence-id
               (or (che-agent--task-metadata-id task 'runId)
                   (format "%s:agent-end" (che-task-id task)))
               :summary (format "Agent runtime ended %s."
                                (plist-get event :status)))
              (che-agent--record-plan-closeout task session outcome)
              (che-agent--record-requirement-closeout task outcome reason))
            (unless (che-agent--closeout task)
              (che-agent--settle-task-requirement task outcome reason))
            (when (and (eq outcome 'completed)
                       (when-let ((closeout (che-agent--closeout task)))
                         (not (eq (che-closeout-status closeout) 'completed))))
              (let* ((closeout (che-agent--closeout task))
                     (pending (che-agent--closeout-pending-names closeout)))
                (setq outcome 'partial
                      reason (format "Closeout incomplete: %s"
                                     (string-join pending ", "))))))
        (error
         (setq outcome 'partial
               reason (format "Task closeout failed: %s"
                              (error-message-string err)))))
      (che-task-transition
       task outcome :result content :session session
       :error (unless (eq outcome 'completed)
                (or reason
                    (and (string-blank-p (or content ""))
                         "Agent ended without a final answer.")
                    (format "Agent ended %s" outcome))))
      outcome)))

(defun che-agent-reconcile-task-closeout (task-or-id)
  "Complete safe local closeout for a partial TASK-OR-ID.

External postconditions must already have been observed and recorded through
`che-closeout-record-condition' or `che-closeout-retry-condition'.  This
function never executes remote, integration, workspace or local cleanup."
  (let* ((task (if (che-task-p task-or-id)
                   task-or-id
                 (or (che-task-get task-or-id)
                     (error "Task not found: %s" task-or-id))))
         (outcome (che-agent--task-metadata-id task 'closeoutOutcome))
         (closeout (che-agent--closeout task)))
    (unless closeout
      (error "Task %s has no composed closeout" (che-task-id task)))
    (unless (and (che-task-terminal-p task)
                 (equal outcome "completed"))
      (error "Task %s is not a recoverable completed execution"
             (che-task-id task)))
    (unless (che-closeout-required-ready-p closeout "requirements-settled")
      (error "Closeout %s still has unsatisfied postconditions: %s"
             (che-closeout-id closeout)
             (string-join (che-agent--closeout-pending-names closeout) ", ")))
    (condition-case err
        (progn
          (che-agent--settle-task-requirement
           task 'completed "reconciled composed closeout")
          (che-agent--closeout-record
           task "requirements-settled" 'satisfied
           :evidence-id (format "%s:requirements" (che-task-id task))
           :summary "Every task-owned requirement reached completed."))
      (error
       (che-agent--closeout-record
        task "requirements-settled" 'failed
        :error (error-message-string err))
       (signal (car err) (cdr err))))
    (che-agent--closeout task)))

(defun che-agent--default-closeout-postconditions (config)
  "Return built-in and explicit postconditions declared by CONFIG."
  (append
   '(((name . "agent-termination") (scope . "remote")
      (required . t) (retryPolicy . "never"))
     ((name . "plan-terminal") (scope . "local")
      (required . t) (retryPolicy . "observe"))
     ((name . "requirements-settled") (scope . "local")
      (required . t) (retryPolicy . "idempotent")))
   (copy-tree (plist-get config :closeout-postconditions))))

(defun che-agent--request-evidence (config)
  "Capture CONFIG's explicitly identified canonical user request, without I/O."
  (when-let* ((id (plist-get config :request-message-id)))
    (let* ((session (plist-get config :session))
           (find (lambda (messages)
                   (let ((matches (seq-filter
                                   (lambda (message) (equal id (che-message-id message))) messages)))
                     (unless (= 1 (length matches))
                       (error "Direct user request identity is absent or duplicated"))
                     (car matches))))
           (message (and session (funcall find (che-session-messages session))))
           (initial (funcall find (plist-get config :messages))))
      (unless (and (stringp id) (< 0 (length id) 257) message initial
                   (eq (che-message-role message) :user)
                   (eq (che-message-role initial) :user)
                   (equal (che-message-content message) (che-message-content initial)))
        (error "Direct user request identity differs"))
      (let ((text (che-message-content message)))
        (when (and (stringp text) (<= (string-bytes text) 8192))
          `((messageId . ,(copy-sequence id))
            (contentDigest . ,(secure-hash 'sha256 text))
            (text . ,(copy-sequence text))))))))

(defun che-agent--create-task (config)
  "Create the foreground runtime task requested by CONFIG."
  (let* ((session (plist-get config :session))
         (provider (plist-get config :provider))
         (model (plist-get config :model))
         (task-id (or (plist-get config :task-id)
                      (che-session-new-message-id "agent-task")))
         (run-id (plist-get config :run-id))
         (plan (and session (che-work-plan-current session)))
         (_plan-ownership
          (unless (che-agent--plan-applies-to-task-p plan session task-id)
            (setq plan nil)))
         (plan-id (and plan (che-work-plan-id plan)))
         (workspace
          (and session (fboundp 'che-workspace-get)
               (che-workspace-get session)))
         (work-target-id
          (and session
               (che-session-metadata-get session 'activeWorkTargetId)))
         (closeout-id (and session (che-session-new-message-id "closeout")))
         (metadata
          (append
           '((adapter . "agent")
             (restartPolicy . "attach"))
           `((runId . ,run-id))
           (when-let* ((evidence (che-agent--request-evidence config)))
             (list (cons 'requestEvidence evidence)))
           (when plan-id `((planId . ,plan-id)))
           (when work-target-id `((workTargetId . ,work-target-id)))
           (when workspace `((workspaceId . ,(che-workspace-id workspace))))
           (when closeout-id `((closeoutId . ,closeout-id)))
           (che-agent--external-task-metadata
            (plist-get config :task-metadata))))
         (task
          (che-task-adopt
           :id task-id
           :parent-id
           (che-agent--parent-task-id
            session (plist-get config :parent-task-id))
           :kind (or (plist-get config :task-kind) 'agent)
           :title (or (plist-get config :task-title)
                      (and session (che-session-name session))
                      "Agent run")
           :status 'queued
           :session-id (and session (che-session-id session))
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
          (che-closeout-open
           session task-id run-id (che-agent--default-closeout-postconditions config)
           :id closeout-id :plan-id plan-id
           :workspace-id (and workspace (che-workspace-id workspace)))
        (error
         (che-task-transition task 'failed :error (error-message-string err) :session session)
         (signal (car err) (cdr err)))))
    (che-task-transition task 'running :session session)
    (when-let* ((intake-id
                 (che-agent--task-metadata-id task 'requirementIntakeId)))
      (condition-case err
          (let ((intake (che-agent--linked-requirement task)))
            (che-requirement-link-task
             (che-task-session-id task) intake-id
             (che-requirement-intake-revision intake) (che-task-id task)))
        (error
         (che-task-transition task 'failed
                               :error (error-message-string err) :session session)
         (signal (car err) (cdr err)))))
    (when (and session
               (che-session-tool-enabled-p
                (or (plist-get config :execution-session) session)
                'programming_goal_progress))
      (che-goal-link-task session (che-task-id task)))
    task))

(declare-function che-code--compose-system-prompt "che-code" ())

(defun che-agent--prepare-coding-config (config)
  "Project coding instructions and tool protocol at the shared admission point.
The caller's history and persistent Session are never mutated."
  (let ((session (plist-get config :session)))
    (if (not (and session (che-session-metadata-get session 'code-enabled)))
        config
      (require 'che-code)
      (let* ((coding (che-code--compose-system-prompt))
             (messages (plist-get config :messages))
             found projected)
        (unless (and (stringp coding) (not (string-blank-p coding)))
          (error "Coding admission requires nonblank coding instructions"))
        (setq projected
              (mapcar
               (lambda (message)
                 (let ((base (plist-get (che-message-metadata message)
                                        :tool-system-prompt-base)))
                   (if (not (and (eq (che-message-role message) :system)
                                 (stringp base)))
                       message
                     (when found (error "Multiple tool system instruction owners"))
                     (setq found t)
                     (unless (string-match-p (regexp-quote coding) base)
                       (setq base (concat coding "\n\n" base)))
                     (let ((copy (copy-che-message message)))
                       (setf (che-message-metadata copy)
                             (plist-put (copy-sequence (che-message-metadata copy))
                                        :tool-system-prompt-base base)
                             (che-message-content copy)
                             base)
                       copy))))
               messages))
        (unless found
          (push (make-che-message
                 :id "system-tools" :role :system :timestamp (current-time)
                 :content coding
                 :metadata (list :tool-system-prompt-base coding))
                projected))
        (plist-put (copy-sequence config) :messages projected)))))

(defun che-agent-start (config)
  "Start an agent run from CONFIG and return the run state.

CONFIG is a plist with these keys:

  :provider        provider symbol (required)
  :model           concrete remote model name (optional only when the provider
                   registration supplies one)
  :messages        initial list of che-message structs (required)
  :session         session passed to tool execution
  :disabled-tools  per-run tool exclusions; only narrows Session/profile policy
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
  :max-steps       step limit, default `che-agent-max-steps'
  :native-tools    override `che-agent-native-tools' for this run
  :request-options extra plist passed to the transport
  :followup-request-options
                   options merged over :request-options from the
                   second turn on, so follow-up requests can use a
                   different timeout or budget

Events are delivered synchronously through :on-event.  The final
`agent-end' event carries :status one of `completed', `stopped',
`error', or `cancelled', plus accumulated :content, :tool-calls,
:tool-results, :tool-events, :raw-request, :raw-response, and :steps."
  (when (and (plist-get config :track-task)
             (not (plist-get config :attach-record))
             (not (plist-get config :task-id)))
    (setq config (plist-put (copy-sequence config) :task-id
                            (che-session-new-message-id "agent-task"))))
  (setq config (che-agent-profile-restrict-config
                (che-agent-profile-prepare-config config)))
  (setq config (che-agent--prepare-coding-config config))
  (let* ((session (plist-get config :session))
         (provider (plist-get config :provider))
         (attach-record (plist-get config :attach-record))
         (attach-plan (plist-get config :attach-plan)))
    (unless (symbolp provider)
      (error "Agent run requires a provider symbol"))
    (let* ((model (or (plist-get config :model)
                      (and session
                           (eq provider (che-session-model-id session))
                           (che-session-model-name session))
                      (plist-get (che-llm-get-provider-config provider)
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
                      (che-run-intervention-execution-context attach-record))
                     (stored-profile
                      (che-run-intervention-execution-context-get
                       context 'profileId))
                     (resolved-profile (plist-get config :profile-resolved)))
                (unless (and
                         (equal (symbol-name provider)
                                (che-run-intervention-execution-context-get
                                 context 'provider))
                         (equal model
                                (che-run-intervention-execution-context-get
                                 context 'model))
                         (equal stored-profile
                                (and resolved-profile
                                     (symbol-name
                                      (che-agent-profile-id
                                       resolved-profile)))))
                  (error "Agent restart provider, model, or profile changed")))))
           (run-id (or (plist-get config :run-id)
                       (che-session-new-message-id "agent-run")))
           (config (plist-put
                    (plist-put
                     (plist-put config :model model)
                     :request-options request-options)
                    :run-id run-id))
         ;; Prove restart continuity before this admission creates a Task or
         ;; changes activeTaskId.  Later same-runtime lifecycle changes may
         ;; refresh the summary at the normal request boundary.
         (_identity-check
          (when session
            (che-context--apply-session-summary nil session)))
         (previous-active-id
          (and (null attach-record) session
               (cdr (assoc 'activeTaskId
                           (che-session-metadata session)))))
         (task (if attach-record
                   (che-task-get (che-run-intervention-task-id attach-record))
                 (and (plist-get config :track-task)
                      (che-agent--create-task config))))
         (on-event (plist-get config :on-event))
         (run (che-agent--run-create
              :provider provider
              :model model
              :messages (plist-get config :messages)
              :session session
              :execution-session (plist-get config :execution-session)
              :profile (plist-get config :profile-resolved)
              :task-id (and task (che-task-id task))
              :run-id run-id
              :project-root (plist-get config :project-root)
              :context-target-path (plist-get config :context-target-path)
              :context-fragments (plist-get config :context-fragments)
              :progress-state (che-agent-progress-state-create)
              :failure-state (che-agent-failure-state-create)
              :transport (or (plist-get config :transport) 'sync)
              :send-mode (plist-get config :send-mode)
              :on-event
              (lambda (event)
                (when (and task (eq (plist-get event :type) 'agent-end))
                  (condition-case err
                      (setq event
                            (plist-put
                             (plist-put event :task-id (che-task-id task))
                             :task-outcome
                             (che-agent--finish-task task event session)))
                    (error
                     (unless (che-task-terminal-p task)
                       (che-task-transition
                        task 'partial :session session
                        :result (che-agent--task-result
                                 (plist-get event :content))
                        :error (format "Task closeout failed: %s"
                                       (error-message-string err))))
                     (setq event
                           (plist-put
                            (plist-put
                             (plist-put event :task-id (che-task-id task))
                             :task-outcome 'partial)
                            :task-outcome-error
                            (error-message-string err)))))
                  ;; A normal closeout can retain a partial Task even when
                  ;; the runtime completed.  Its durable reason must reach UI
                  ;; consumers just like a persistence exception does.
                  (when-let ((task-error
                              (and (not (plist-get event :task-outcome-error))
                                   (che-task-error task))))
                    (setq event
                          (plist-put event :task-outcome-error
                                     (che-agent--task-result task-error))))
                  (when-let ((closeout (ignore-errors
                                        (che-agent--closeout task))))
                    (setq event
                          (plist-put
                           (plist-put event :closeout-id
                                      (che-closeout-id closeout))
                           :closeout
                           (che-closeout-summary closeout)))))
                (when on-event
                  (funcall on-event event)))
              :should-stop-fn (plist-get config :should-stop-fn)
              :incorporation-fn (plist-get config :incorporation-fn)
              :followup-fn (plist-get config :followup-fn)
              :transform-context-fn (plist-get config :transform-context-fn)
              :prepare-next-turn-fn (plist-get config :prepare-next-turn-fn)
              :max-steps (or (plist-get config :max-steps)
                             che-agent-max-steps)
              :step-budget (or (plist-get config :max-steps)
                               che-agent-max-steps)
              :request-options request-options
              :followup-request-options
              (plist-get config :followup-request-options)
              :queue-mode (or (plist-get config :queue-mode) 'fifo)
              :read-set (make-hash-table :test 'equal)
              :native-tools (if (plist-member config :native-tools)
                                (plist-get config :native-tools)
                              che-agent-native-tools))))
    (when attach-record
      (unless (and task
                   (memq (che-task-status task) '(running needs-attention)))
        (error "Agent restart task is missing or not attachable: %s"
               (che-run-intervention-task-id attach-record))))
    (when task
      (che-agent--set-active-task-id session (che-task-id task))
      (when-let ((execution (che-agent-run-state-execution-session run)))
        (che-session-metadata-set execution 'activeTaskId
                                   (che-task-id task)))
      (setf (che-task-cancel-function task)
            (lambda (_task _reason)
              (when (and (che-agent-run-state-p run) (not (che-agent-ending-p run)))
                (che-agent-cancel run)))))
    (condition-case err
        (progn
          (when attach-record
            (che-agent--restore-execution-context
             run (che-run-intervention-execution-context attach-record)))
          (if attach-record
              (progn
                (when (eq (che-task-status task) 'needs-attention)
                  (che-task-transition task 'running :error nil :session session))
                (che-run-intervention-attach-runtime
                 session run-id (che-run-intervention-revision attach-record)
                 run)
                (che-agent--install-restart-continuation run attach-plan))
            (let ((start
                   (lambda ()
                     (unless (or (che-agent-ending-p run)
                                 (che-agent-run-state-cancelled run))
                       (condition-case start-error
                           (progn
                             (che-agent--emit run 'agent-start)
                             (when (che-agent-run-state-profile run)
                               (che-agent--emit
                                run 'profile-resolved
                                :profile (che-agent-run-state-profile run)))
                             (che-agent--turn run))
                         (error
                          (che-agent--finish
                           run 'error (error-message-string start-error))))))))
              (if (and session (che-session-id session)
                       (che-session-created-at session) (che-session-updated-at session))
                  (che-agent--observe-storage
                   run (che-run-intervention-open
                   session run-id :task-id (che-agent-run-state-task-id run)
                   :phase 'preparing :next-action 'dispatch-model
                   :execution-context (che-agent--execution-context run)
                   :committed-continuation
                   (lambda (_record)
                     (unless (or (che-agent-ending-p run)
                                 (che-agent-run-state-cancelled run))
                       (che-run-intervention-register-runtime session run-id run)
                       (funcall start)))) 'open)
                (funcall start))))
          run)
      (error
       (when session
         (che-run-intervention-unregister-runtime session run-id run))
       (when (and task (not (che-task-terminal-p task)))
         (if attach-record
             (che-task-transition task 'needs-attention
                                   :error (error-message-string err) :session session)
           (che-task-transition task 'failed
                                 :error (error-message-string err) :session session)))
       (che-agent--set-active-task-id session previous-active-id)
       (signal (car err) (cdr err)))))))

(defun che-agent-attach (config)
  "Attach CONFIG callbacks and runtime services to one durable paused run."
  (let* ((session (plist-get config :session))
         (run-id (or (plist-get config :run-id)
                     (when-let* ((active (and session
                                              (che-run-intervention-active
                                               session))))
                       (che-run-intervention-run-id active))))
         (record (and session run-id
                      (che-run-intervention-current session run-id))))
    (unless record
      (user-error "No durable Agent run is available to attach"))
    (let ((existing (che-run-intervention-runtime-run session run-id)))
      (if existing
          existing
        (unless (memq (che-run-intervention-state record) '(paused held))
          (user-error "Agent run is not paused or held: %s"
                      (che-run-intervention-state record)))
        (let* ((context (che-run-intervention-execution-context record))
               (get (lambda (key)
                      (che-run-intervention-execution-context-get context key)))
               (profile-id (funcall get 'profileId))
               (provider (intern (funcall get 'provider)))
               (model (funcall get 'model))
               (transport (intern (funcall get 'transport)))
               (plan (che-run-intervention-reconstruct-continuation
                      session run-id)))
          (unless (plist-get plan :ready)
            (user-error
             "Agent run has unresolved tool effects; reconcile them first"))
          (che-agent-start
           (append
            (list :session session :provider provider :model model
                  :profile (and profile-id (intern profile-id))
                  :transport transport :run-id run-id :track-task t
                  :attach-record record :attach-plan plan)
            config)))))))

(defun che-agent--cancel-owned-work (run)
  "Cancel transport and tool work owned by RUN and return unresolved IDs."
  (let (unresolved)
    (dolist (fn (che-agent-run-state-cancel-functions run))
      (condition-case _err
          (let ((outcome (funcall fn run)))
            (setq unresolved
                  (append (plist-get outcome :uncancelled-call-ids)
                          unresolved)))
        (error (push "tool-scheduler" unresolved))))
    (let ((handle (che-agent-run-state-handle run)))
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
            (che-llm-cancel-request handle))
           ((processp handle)
            (when (process-live-p handle)
              (delete-process handle)))
           ((timerp handle)
            (cancel-timer handle))
           (handle (push "model-request" unresolved)))
        (error (push "model-request" unresolved))))
    (setf (che-agent-run-state-handle run) nil)
    (delete-dups (nreverse unresolved))))

(defun che-agent-cancel (run)
  "Cancel RUN and return non-nil when a live run was cancelled."
  (when (and (che-agent-run-state-p run) (not (che-agent-ending-p run)))
    (setf (che-agent-run-state-cancelled run) t)
    (che-agent--cancel-owned-work run)
    (che-agent--finish run 'cancelled nil)
    t))

(defun che-agent--intervention-operation-id (run operation)
  "Return a fresh durable identity for RUN's control OPERATION."
  (che-session-new-message-id
   (format "%s-%s" (che-agent-run-state-run-id run) operation)))

(defun che-agent--control-storage-failed (run operation handle requested-reason)
  "Fence RUN and expose a deferred control failure without claiming acceptance."
  (unless (che-agent-run-state-done run)
    (let ((cancelled (che-agent-run-state-cancelled run)))
      (setf (che-agent-run-state-status run) 'closing
            (che-agent-run-state-cancelled run) t)
      (che-agent--publish-finish
       run 'error (list :kind 'control-publication-failed :operation operation
                        :storage-status (che-session-store-handle-status handle)
                        :storage-reason (che-session-store-handle-reason handle)
                        :storage-operation-id (che-session-store-handle-id handle)
                        :requested-reason requested-reason
                        :uncancelled-operation-ids
                        (unless cancelled (che-agent--cancel-owned-work run)))))))

(defun che-agent--after-publication (run operation admission &optional requested-reason)
  "Admit OPERATION after RUN's busy owned publication, before its continuation.
Return pending-publication for a transient intent, nil for a duplicate, or the
ordinary admission result. This never reports a committed control early."
  (condition-case err
      (let* ((session (che-agent-run-state-session run))
             (store (che-session-storage session)))
        (if (not (che-session-store-publication store))
            (funcall admission)
          (unless (and (che-agent-run-state-pending-controls run)
                       (eq operation (aref (car (che-agent-run-state-pending-controls run)) 0)))
            (let* ((run-id (copy-sequence (che-agent-run-state-run-id run)))
                   (session-id (copy-sequence (che-session-id session)))
                   (intent (vector operation nil))
                   (release (lambda ()
                              (when (aref intent 1) (funcall (aref intent 1)))
                              (aset intent 1 nil)
                              (setf (che-agent-run-state-pending-controls run)
                                    (delq intent (che-agent-run-state-pending-controls run))))))
              (push intent (che-agent-run-state-pending-controls run))
              (condition-case err
                  (progn
                    (aset intent 1
                          (che-session-store--defer-control
                           store
                           (lambda ()
                             (funcall release)
                             (unless (and (eq session (che-agent-run-state-session run))
                                          (equal session-id (che-session-id session))
                                          (equal run-id (che-agent-run-state-run-id run)))
                               (error "Deferred control source identity changed"))
                             (when (and (not (che-agent-run-state-done run))
                                        (or (memq operation '(stop finish))
                                            (not (che-agent-ending-p run))))
                               (funcall admission)))
                           (lambda (handle)
                             (funcall release)
                             (che-agent--control-storage-failed run operation handle requested-reason))))
                    'pending-publication)
                (error (funcall release) (signal (car err) (cdr err))))))))
    (error
     (if (memq operation '(stop finish))
         (let ((cancelled (che-agent-run-state-cancelled run)))
           (setf (che-agent-run-state-status run) 'closing
                 (che-agent-run-state-cancelled run) t)
           (che-agent--publish-finish
            run 'error (list :storage-status 'refused :storage-reason (error-message-string err)
                             :operation operation :requested-reason requested-reason
                             :uncancelled-operation-ids
                             (unless cancelled (che-agent--cancel-owned-work run)))))
       (signal (car err) (cdr err))))))

(defun che-agent--request-intervention (run operation &optional operation-id continuation closing-stop)
  "Request OPERATION for RUN; call CONTINUATION only after committed publication."
  (unless (or (null continuation) (functionp continuation))
    (error "Invalid committed control continuation"))
  (when (and (che-agent-run-state-p run) (not (che-agent-run-state-done run))
             (or (not (che-agent-ending-p run)) (and closing-stop (eq operation 'stop))))
    (let ((store (che-session-storage (che-agent-run-state-session run))))
      (if (che-session-store-publication store)
          (let ((id (or operation-id (che-agent--intervention-operation-id run operation))))
            (che-agent--after-publication
             run operation
             (lambda () (che-agent--request-intervention run operation id continuation closing-stop))))
        (let* ((session (che-agent-run-state-session run))
               (run-id (che-agent-run-state-run-id run))
               (record (and session
                            (che-run-intervention--require-prepared session run-id)))
               (state (and record (che-run-intervention-state record))))
          (unless record
            (user-error "This run has no durable intervention record"))
          (cond
           ((or (and (eq operation 'pause) (memq state '(pause-pending paused)))
                (and (eq operation 'hold) (memq state '(hold-pending held)))
                (and (eq operation 'resume) (eq state 'running))
                (and (eq operation 'stop) (memq state '(stopping stopped))))
            nil)
           (t
            (che-agent--observe-storage
             run
             (che-run-intervention-request
              session run-id (che-run-intervention-revision record) operation
              (or operation-id
                  (che-agent--intervention-operation-id run operation))
              :committed-continuation
              (lambda (committed)
                (when (eq operation 'resume)
                  (che-agent-continue-intervention run))
                (when continuation (funcall continuation committed))))
             operation))))))))

(defun che-agent-pause (run &optional operation-id continuation)
  "Pause RUN at its next safe boundary without cancelling current work."
  (che-agent--request-intervention run 'pause operation-id continuation))

(defun che-agent-hold (run &optional operation-id continuation)
  "Hold RUN immediately before its next model request boundary."
  (che-agent--request-intervention run 'hold operation-id continuation))

(defun che-agent-resume (run &optional operation-id continuation)
  "Resume paused or held RUN exactly once."
  (che-agent--request-intervention run 'resume operation-id continuation))

(defun che-agent-add-cancel-function (run function)
  "Register FUNCTION to run when RUN is cancelled."
  (when (and (che-agent-run-state-p run) (functionp function))
    (setf (che-agent-run-state-cancel-functions run)
          (cons function (che-agent-run-state-cancel-functions run)))
    function))

(defun che-agent-clear-incorporation (run)
  "Clear queued incorporation messages for RUN."
  (when (che-agent-run-state-p run)
    (setf (che-agent-run-state-incorporation-queue run) nil)
    t))

(defun che-agent-clear-follow-ups (run)
  "Clear queued follow-up messages for RUN."
  (when (che-agent-run-state-p run)
    (setf (che-agent-run-state-followup-queue run) nil)
    t))

(defun che-agent-schedule-model-switch
    (run provider model operation-id source request-options)
  "Apply PROVIDER and MODEL to RUN at its next request boundary.
OPERATION-ID and SOURCE identify the user-visible transition.  Scheduling
never cancels or mutates the request already in flight; a newer schedule
replaces an older one that has not yet reached a boundary.  REQUEST-OPTIONS
is the complete provider-specific base for subsequent requests."
  (unless (che-agent-run-state-p run)
    (user-error "No agent run can accept a model switch"))
  (unless (and (symbolp provider)
               (stringp model)
               (not (string-empty-p model)))
    (user-error "A model switch needs a provider and concrete model"))
  (setf (che-agent-run-state-pending-model-switch run)
        (list :provider provider
              :model model
              :operation-id operation-id
              :source source
              :request-options (copy-tree request-options)))
  (che-agent-run-state-pending-model-switch run))

(defun che-agent-cancel-model-switch (run &optional operation-id)
  "Cancel RUN's pending model switch and return non-nil when one was cleared.
When OPERATION-ID is non-nil, leave a newer or otherwise different operation
alone.  This keeps UI supersession from cancelling intent it did not create."
  (when (che-agent-run-state-p run)
    (let ((pending (che-agent-run-state-pending-model-switch run)))
      (when (and pending
                 (or (null operation-id)
                     (equal operation-id (plist-get pending :operation-id))))
        (setf (che-agent-run-state-pending-model-switch run) nil)
        t))))

(defun che-agent--persist-stop (run terminal-reason operation-id continuation)
  "Persist RUN's stop after its immediate runtime fence, through ordered storage."
  (let* ((session (che-agent-run-state-session run))
         (run-id (che-agent-run-state-run-id run))
         (unresolved (and (listp terminal-reason)
                          (plist-get terminal-reason :uncancelled-operation-ids))))
    (condition-case err
        (progn
          (when (and session (che-session-id session)
                     (che-session-created-at session) (che-session-updated-at session))
            (che-agent--request-intervention run 'stop operation-id continuation t)
            (che-run-intervention-cancel-open-tool-calls
             session run-id (format "%s" terminal-reason) unresolved))
          (che-agent--finish-persist run 'stopped terminal-reason))
      (error
       (che-agent--finish-persist
        run 'error (list :kind 'stop-admission-failed
                        :cause (error-message-string err)
                        :uncancelled-operation-ids unresolved))))))

(defun che-agent-stop (run &optional reason operation-id continuation)
  "Fence RUN now; report stopped only after owned terminal publication."
  (when (and (che-agent-run-state-p run) (not (che-agent-ending-p run)))
    ;; Fence before cancellation callbacks, including synchronous reentrancy.
    (setf (che-agent-run-state-cancelled run) t
          (che-agent-run-state-status run) 'closing)
    (let* ((unresolved (che-agent--cancel-owned-work run))
           (terminal-reason
            (if unresolved
                (list :kind (or reason 'force-stopped)
                      :uncancelled-operation-ids unresolved)
              (or reason 'force-stopped)))
           (admit (lambda ()
                    (che-agent--persist-stop run terminal-reason operation-id continuation)))
           (session (che-agent-run-state-session run)))
      (if (and session (che-session-id session)
               (che-session-created-at session) (che-session-updated-at session))
          (che-agent--after-publication run 'stop admit terminal-reason)
        (funcall admit))
      t)))

(defun che-agent--queue-message (run queue message)
  "Queue typed MESSAGE on RUN QUEUE respecting queue mode."
  (unless (che-message-p message)
    (signal 'wrong-type-argument (list 'che-message message)))
  (unless (and (stringp (che-message-content message))
               (condition-case nil
                   (che-run-intervention--execution-message-valid-p
                    (che-run-intervention--json-value
                     (che-agent--durable-message message)))
                 (error nil)))
    (error "Invalid restart-safe Agent feedback message"))
  (let* ((getter (pcase queue
                   ('incorporation #'che-agent-run-state-incorporation-queue)
                   ('successor-incorporation
                    #'che-agent-run-state-successor-incorporation-queue)
                   ('followup #'che-agent-run-state-followup-queue)))
         (current (funcall getter run))
         (next (cons message current)))
    (pcase queue
      ('incorporation
       (setf (che-agent-run-state-incorporation-queue run) next))
      ('successor-incorporation
       (setf (che-agent-run-state-successor-incorporation-queue run) next))
      ('followup
       (setf (che-agent-run-state-followup-queue run) next)))))

(defun che-agent-incorporate (run message &optional point)
  "Admit MESSAGE at RUN's exact structured Incorporation POINT.
POINT defaults to the boundary selected by the current Run Stage.

Also gives the run its budget back, counted from where it has got to, so
that the newest input has as many steps as the first one did.  Without
this, input arriving mid-run spends the budget instead of bringing any.

Only `next-step' refreshes the current Run's Step budget and resumes a held
request.  `successor-run' is retained for the scheduler after RUN settles."
  (when (and (che-agent-run-state-p run) message)
    (let* ((point (or point (che-agent-incorporation-point run)))
           (kind (plist-get point :kind)))
      (unless (and (che-agent--incorporation-point-valid-p point)
                   (equal point (che-agent-incorporation-point run)))
        (error "Invalid Incorporation Point %S for Run Stage %S"
               point (che-agent-run-state-run-stage run)))
      (che-agent--queue-message
       run (pcase kind
             ('next-step 'incorporation)
             ('successor-run 'successor-incorporation))
       message)
      (che-agent--emit run 'incorporation-admitted
                        :message message :point point
                        :run-stage (che-agent-run-state-run-stage run))
      (when (eq kind 'next-step)
        (when-let ((budget (che-agent-budget-limit
                           (che-agent-run-state-step-budget run))))
          (setf (che-agent-run-state-max-steps run)
                (+ (che-agent-run-state-step run) budget))))
      (when-let* ((session (che-agent-run-state-session run))
                  (run-id (che-agent-run-state-run-id run))
                  (record (che-run-intervention-current session run-id)))
        (che-agent--after-publication
         run 'incorporate
         (lambda ()
           (let ((record (che-run-intervention-current session run-id)))
             (if (and (eq kind 'next-step)
                      (eq 'held (che-run-intervention-state record)))
                 (che-run-intervention-request
                  session run-id (che-run-intervention-revision record)
                  'resume
                  (che-agent--intervention-operation-id run 'incorporate-resume)
                  :execution-context (che-agent--execution-context run)
                  :committed-continuation
                  (lambda (_record) (che-agent-continue-intervention run)))
               (che-agent--persist-execution-context run))))))
      message)))

(defun che-agent-follow-up (run message)
  "Queue MESSAGE to run only after RUN would otherwise stop."
  (when (and (che-agent-run-state-p run) message)
    (che-agent--queue-message
     run 'followup message)
    message))

(provide 'che-agent)
;;; che-agent.el ends here
