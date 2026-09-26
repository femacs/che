;;; che-work-shelf.el --- Input-adjacent work projections -*- lexical-binding: t; -*-

;; Copyright (C) 2026 che contributors
;; License: 1PL (One Public License) - https://license.pub/1pl/

;;; Commentary:

;; Providers expose bounded typed work projections.  They never mutate a chat
;; buffer.  che-ui owns disclosure state, prompt controls and region replacement.

;;; Code:

(require 'cl-lib)
(require 'seq)
(require 'subr-x)
(require 'che-changed-files)
(require 'che-closeout)
(require 'che-context-budget)
(require 'che-goal)
(require 'che-plan-mode)
(require 'che-requirement)
(require 'che-run-intervention)
(require 'che-task)
(require 'che-timer)
(require 'che-work-plan)
(require 'che-repl)

(defcustom che-work-shelf-summary-width 120
  "Maximum display width of one work-shelf summary."
  :type 'integer
  :group 'chat)

(defcustom che-work-shelf-detail-width 160
  "Maximum display width of one work-shelf detail line."
  :type 'integer
  :group 'chat)

(defcustom che-work-shelf-detail-limit 20
  "Maximum detail rows returned by one work-shelf provider."
  :type 'integer
  :group 'chat)

(cl-defstruct
    (che-work-shelf-provider
     (:constructor che-work-shelf-provider-create))
  "One typed source for an input work-shelf section."
  id priority availability-fn project-fn summary-fn details-fn event-types)

(cl-defstruct
    (che-work-shelf-section
     (:constructor che-work-shelf-section-create))
  "One bounded provider projection ready for UI rendering."
  id priority summary detail-lines event-types projection)

(defvar che-work-shelf-providers nil
  "Registered work-shelf providers in no significant storage order.")

(defun che-work-shelf-register-provider (provider)
  "Register PROVIDER, replacing any provider with the same stable ID."
  (unless (and (che-work-shelf-provider-p provider)
               (symbolp (che-work-shelf-provider-id provider))
               (integerp (che-work-shelf-provider-priority provider))
               (or (null (che-work-shelf-provider-availability-fn provider))
                   (functionp
                    (che-work-shelf-provider-availability-fn provider)))
               (functionp (che-work-shelf-provider-project-fn provider))
               (functionp (che-work-shelf-provider-summary-fn provider))
               (functionp (che-work-shelf-provider-details-fn provider)))
    (error "Invalid work-shelf provider: %S" provider))
  (setq che-work-shelf-providers
        (cons provider
              (seq-remove
               (lambda (existing)
                 (eq (che-work-shelf-provider-id existing)
                     (che-work-shelf-provider-id provider)))
               che-work-shelf-providers)))
  provider)

(defun che-work-shelf--truncate (text width)
  "Return TEXT constrained to display WIDTH."
  (truncate-string-to-width (or text "") (max 1 width) nil nil t))

(defun che-work-shelf--provider-section (provider session)
  "Return PROVIDER's bounded section for SESSION, or nil."
  (when (or (null (che-work-shelf-provider-availability-fn provider))
            (funcall (che-work-shelf-provider-availability-fn provider)
                     session))
    (when-let ((projection
                (funcall (che-work-shelf-provider-project-fn provider)
                         session)))
      (let* ((summary
              (che-work-shelf--truncate
               (funcall (che-work-shelf-provider-summary-fn provider)
                        projection)
               che-work-shelf-summary-width))
             (all-details
              (mapcar (lambda (line)
                        (che-work-shelf--truncate
                         line che-work-shelf-detail-width))
                      (funcall
                       (che-work-shelf-provider-details-fn provider)
                       projection)))
             (shown (seq-take all-details che-work-shelf-detail-limit))
             (omitted (- (length all-details) (length shown))))
        (unless (and (stringp summary) (not (string-empty-p summary)))
          (error "Work-shelf provider %s returned an empty summary"
                 (che-work-shelf-provider-id provider)))
        (che-work-shelf-section-create
         :id (che-work-shelf-provider-id provider)
         :priority (che-work-shelf-provider-priority provider)
         :summary summary
         :detail-lines
         (if (> omitted 0)
             (append shown (list (format "... %d more" omitted)))
           shown)
         :event-types (che-work-shelf-provider-event-types provider)
         :projection projection)))))

(defun che-work-shelf-project (session)
  "Return nonempty provider sections for SESSION in canonical order."
  (delq nil
        (mapcar
         (lambda (provider)
           (che-work-shelf--provider-section provider session))
         (sort (copy-sequence che-work-shelf-providers)
               (lambda (left right)
                 (let ((left-priority
                        (che-work-shelf-provider-priority left))
                       (right-priority
                        (che-work-shelf-provider-priority right)))
                   (if (= left-priority right-priority)
                       (string< (symbol-name
                                 (che-work-shelf-provider-id left))
                                (symbol-name
                                 (che-work-shelf-provider-id right)))
                     (< left-priority right-priority))))))))

(defun che-work-shelf-event-relevant-p (event)
  "Return non-nil when EVENT can invalidate a registered shelf provider."
  (and (che-work-shelf-provider-ids-for-event event) t))

(defun che-work-shelf-provider-ids-for-event (event)
  "Return provider IDs invalidated by EVENT in canonical order."
  (mapcar
   #'che-work-shelf-provider-id
   (seq-filter
    (lambda (provider)
      (memq (che-event-type event)
            (che-work-shelf-provider-event-types provider)))
    (sort (copy-sequence che-work-shelf-providers)
          (lambda (left right)
            (< (che-work-shelf-provider-priority left)
               (che-work-shelf-provider-priority right)))))))

(defun che-work-shelf--status-label (status)
  "Return a fixed-width label for TODO item STATUS."
  (pcase status
    ('completed "[x]")
    ('in-progress "[>]")
    ('blocked "[!]")
    ('skipped "[-]")
    (_ "[ ]")))

(defun che-work-shelf--context-summary (snapshot)
  "Return one-line context summary for SNAPSHOT."
  (propertize
   (format "Context %d%% (%s)"
           (che-context-budget-snapshot-percent snapshot)
           (pcase (che-context-budget-snapshot-measurement snapshot)
             ('provider-reported "reported")
             (_ "estimated")))
   'face (if (eq (che-context-budget-snapshot-compaction-state snapshot)
                 'required)
             'warning
           'font-lock-keyword-face)))

(defun che-work-shelf--context-details (snapshot)
  "Return bounded context-budget detail rows for SNAPSHOT."
  (append
   (list
    (format "Model: %s/%s"
            (che-context-budget-snapshot-provider snapshot)
            (che-context-budget-snapshot-model snapshot))
    (format "Window: %d · reply reserve: %d · usable: %d"
            (che-context-budget-snapshot-window snapshot)
            (che-context-budget-snapshot-reserved-output snapshot)
            (che-context-budget-snapshot-usable snapshot))
    (format "Estimated input: %d"
            (che-context-budget-snapshot-estimated-used snapshot))
    (format "Provider input: %s · output: %s"
            (or (che-context-budget-snapshot-provider-input snapshot)
                "not reported")
            (or (che-context-budget-snapshot-provider-output snapshot)
                "not reported"))
    (format "Remaining: %d · compaction at: %d%% · state: %s"
            (che-context-budget-snapshot-remaining snapshot)
            (che-context-budget-snapshot-compaction-threshold-percent snapshot)
            (che-context-budget-snapshot-compaction-state snapshot))
    (format "Protected: %d/%d · compactable: %d"
            (che-context-budget-snapshot-protected snapshot)
            (che-context-budget-snapshot-protected-cap snapshot)
            (che-context-budget-snapshot-compactable snapshot)))
   (mapcar
    (lambda (allocation)
      (format "%s: %d (%d%% · %s)"
              (plist-get allocation :label)
              (plist-get allocation :tokens)
              (round (* 100 (plist-get allocation :share)))
              (plist-get allocation :policy)))
    (che-context-budget-snapshot-allocations snapshot))))

(defun che-work-shelf--status-face (status)
  "Return a face for TODO item STATUS."
  (pcase status
    ('completed 'success)
    ('in-progress 'font-lock-keyword-face)
    ('blocked 'warning)
    ((or 'skipped 'pending) 'shadow)
    (_ 'default)))

(defun che-work-shelf--run-summary (projection)
  "Return the active Agent run summary for PROJECTION."
  (let ((state (plist-get projection :state)))
    (propertize
     (format "Run [%s] · %s · %ds"
             state
             (or (plist-get projection :phase) 'preparing)
             (truncate (plist-get projection :elapsed-seconds)))
     'face (pcase state
             ((or 'paused 'held) 'warning)
             ('stopping 'error)
             (_ 'font-lock-keyword-face)))))

(defun che-work-shelf--run-details (projection)
  "Return bounded active Agent run details for PROJECTION."
  (let ((pending (plist-get projection :pending-tools))
        (running (plist-get projection :running-tools))
        (unknown (plist-get projection :unknown-tools)))
    (delq
     nil
     (list
      (format "Boundary: %s"
              (or (plist-get projection :boundary) 'not-reached))
      (format "Tools: %d running · %d pending · %d unknown"
              running pending unknown)
      (when-let* ((classification
                   (plist-get projection :restart-classification)))
        (propertize (format "Restart: %s" classification) 'face 'warning))
      (unless (plist-get projection :live-runtime)
        (propertize "Runtime: restored; executable continuation unavailable"
                    'face 'warning))
      (cond
       ((not (plist-get projection :live-runtime))
        (propertize "Controls: unavailable until runtime attachment"
                    'face 'shadow))
       ((plist-get projection :stop-enabled)
        "Controls: /pause /hold /resume /stop")
       (t
        (propertize "Controls: stopping" 'face 'shadow)))))))

(defun che-work-shelf--todo-project (session)
  "Return SESSION's active TODO projection."
  (when-let ((projection (che-work-plan-ui-projection session)))
    (when (memq (plist-get projection :status) '(active blocked))
      projection)))

(defun che-work-shelf--todo-summary (projection)
  "Return one-line TODO summary for PROJECTION."
  (let* ((items (plist-get projection :items))
         (completed
          (seq-count
           (lambda (item)
             (eq (che-work-plan-item-status item) 'completed))
           items))
         (current (plist-get projection :current-item)))
    (propertize
     (concat (format "TODO %d/%d" completed (length items))
             (when current
               (format " · %s" (che-work-plan-item-title current)))
             (when (eq (plist-get projection :status) 'blocked)
               " · blocked"))
     'face (if (eq (plist-get projection :status) 'blocked)
               'warning 'font-lock-keyword-face))))

(defun che-work-shelf--todo-details (projection)
  "Return bounded-ready TODO detail rows for PROJECTION."
  (mapcar
   (lambda (item)
     (let ((status (che-work-plan-item-status item)))
       (concat
        (propertize (che-work-shelf--status-label status)
                    'face (che-work-shelf--status-face status))
        " "
        (propertize (che-work-plan-item-title item)
                    'face (che-work-shelf--status-face status))
        (if (and (eq status 'blocked)
                 (che-work-plan-item-blocker-reason item))
            (propertize
             (format " · %s" (che-work-plan-item-blocker-reason item))
             'face 'warning)
          ""))))
   (plist-get projection :items)))

(defun che-work-shelf--changed-files-summary (projection)
  "Return changed-file summary for PROJECTION."
  (propertize
   (format "Changed files · %d" (plist-get projection :count))
   'face 'font-lock-keyword-face))

(defun che-work-shelf--changed-operation-label (operation)
  "Return compact label for changed-file OPERATION."
  (pcase operation
    ('added "[+]")
    ('deleted "[-]")
    ('renamed "[>]")
    (_ "[~]")))

(defun che-work-shelf--changed-operation-face (operation)
  "Return face for changed-file OPERATION."
  (pcase operation
    ('added 'success)
    ('deleted 'error)
    ('renamed 'font-lock-keyword-face)
    (_ 'warning)))

(defun che-work-shelf--changed-files-details (projection)
  "Return changed-file rows for PROJECTION."
  (let ((lines
         (mapcar
          (lambda (entry)
            (let ((operation (che-changed-file-entry-operation entry)))
              (concat
               (propertize (che-work-shelf--changed-operation-label operation)
                           'face
                           (che-work-shelf--changed-operation-face operation))
               " "
               (if (and (eq operation 'renamed)
                        (che-changed-file-entry-rename-history entry))
                   (format "%s -> %s"
                           (car (last
                                 (che-changed-file-entry-rename-history entry)))
                           (che-changed-file-entry-path entry))
                 (che-changed-file-entry-path entry)))))
          (plist-get projection :entries))))
    (if (> (or (plist-get projection :omitted) 0) 0)
        (append lines
                (list (format "... %d more"
                              (plist-get projection :omitted))))
      lines)))

(defun che-work-shelf--requirement-project (session)
  "Return SESSION's pending requirement projection."
  (let ((projection (che-requirement-projection session)))
    (when (> (plist-get projection :pending-count) 0)
      projection)))

(defun che-work-shelf--requirement-task (intake)
  "Return INTAKE's linked durable task, when it still exists."
  (when-let* ((task-id (che-requirement-intake-task-id intake)))
    (che-task-get task-id)))

(defun che-work-shelf--requirement-task-outcome (intake)
  "Return INTAKE's non-success terminal task outcome, when present."
  (when-let* ((task (che-work-shelf--requirement-task intake))
              (status (che-task-status task)))
    (and (memq status '(partial blocked failed cancelled)) status)))

(defun che-work-shelf--requirement-summary (projection)
  "Return one-line requirement summary for PROJECTION."
  (let* ((count (plist-get projection :pending-count))
         (blocker (plist-get projection :immediate-blocker))
         (next (car (plist-get projection :next)))
         (task-outcome
          (and next (che-work-shelf--requirement-task-outcome next))))
    (propertize
     (concat (format "Requirements · %d pending" count)
             (when blocker " · blocked")
             (when task-outcome
               (format " · task %s" task-outcome))
             (when next
               (format " · next: %s"
                       (che-requirement-intake-title next))))
     'face (if (or blocker task-outcome)
               'warning
             'font-lock-keyword-face))))

(defun che-work-shelf--requirement-status-label (status)
  "Return a compact label for requirement STATUS."
  (pcase status
    ('active "[>]")
    ('scheduled "[ ]")
    (_ "[~]")))

(defun che-work-shelf--requirement-details (projection)
  "Return bounded pending requirement rows for PROJECTION."
  (mapcar
   (lambda (intake)
     (let* ((status (che-requirement-intake-status intake))
            (urgency (che-requirement-intake-urgency intake))
            (task (che-work-shelf--requirement-task intake))
            (task-outcome
             (and task
                  (che-work-shelf--requirement-task-outcome intake)))
            (attention-p
             (or (eq urgency 'immediate)
                 task-outcome
                 (memq (che-requirement-intake-disposition intake)
                       '(preempt block-current)))))
       (concat
        (propertize (if attention-p
                        "[!]"
                      (che-work-shelf--requirement-status-label status))
                    'face (if attention-p 'warning 'shadow))
        " "
        (che-requirement-intake-title intake)
        (propertize (format " · %s · %s" urgency status)
                    'face 'shadow)
        (when task-outcome
          (propertize
           (format " · task %s%s"
                   task-outcome
                   (if-let* ((reason (che-task-error task)))
                       (format ": %s"
                               (che-work-shelf--truncate reason 80))
                     ""))
           'face 'warning)))))
   (plist-get projection :next)))

(defun che-work-shelf--wait-summary (projection)
  "Return one-line wait summary for PROJECTION."
  (let ((attention (plist-get projection :attention)))
    (propertize
     (format "Waits · %d active%s"
             (plist-get projection :active)
             (if (> attention 0)
                 (format " · %d need attention" attention)
               ""))
     'face (if (> attention 0) 'warning 'font-lock-keyword-face))))

(defun che-work-shelf--timer-deadline (timer)
  "Return TIMER's deadline as compact local time."
  (format-time-string
   "%Y-%m-%d %H:%M:%S"
   (seconds-to-time (/ (che-runtime-timer-deadline-ms timer) 1000.0))))

(defun che-work-shelf--wait-details (projection)
  "Return unresolved wait rows for PROJECTION."
  (let ((lines
         (mapcar
          (lambda (timer)
            (let ((status (che-runtime-timer-status timer))
                  (kind (che-runtime-timer-continuation-kind timer)))
              (concat
               (propertize (if (eq status 'armed) "[>]" "[!]")
                           'face (if (eq status 'armed)
                                     'font-lock-keyword-face 'warning))
               (format " %s · %s · task %s"
                       kind status
                       (che-runtime-timer-owner-task-id timer))
               (when-let* ((target
                            (che-runtime-timer-target-task-id timer)))
                 (format " · target %s" target))
               (format " · due %s" (che-work-shelf--timer-deadline timer))
               (when-let* ((error (che-runtime-timer-error timer)))
                 (propertize
                  (format ": %s" (che-work-shelf--truncate error 80))
                  'face 'warning)))))
          (plist-get projection :timers))))
    (if (> (plist-get projection :omitted) 0)
        (append lines
                (list (format "... %d more" (plist-get projection :omitted))))
      lines)))

(defun che-work-shelf--closeout-summary (projection)
  "Return one-line composed closeout summary for PROJECTION."
  (let ((failed (plist-get projection :failed)))
    (propertize
     (format "Closeout · %d unresolved%s"
             (plist-get projection :count)
             (if (> failed 0) (format " · %d partial" failed) ""))
     'face (if (> failed 0) 'warning 'font-lock-keyword-face))))

(defun che-work-shelf--closeout-task-title (closeout)
  "Return a bounded task title for CLOSEOUT."
  (if-let* ((task (che-task-get (che-closeout-task-id closeout))))
      (or (che-task-title task) (che-task-id task))
    (che-closeout-task-id closeout)))

(defun che-work-shelf--closeout-details (projection)
  "Return unresolved composed-closeout rows for PROJECTION."
  (let (lines)
    (dolist (closeout (plist-get projection :closeouts))
      (let ((title (che-work-shelf--closeout-task-title closeout)))
        (dolist (condition (che-closeout-conditions closeout))
          (unless (eq (che-closeout-condition-status condition) 'satisfied)
            (let ((status (che-closeout-condition-status condition)))
              (push
               (concat
                (propertize (if (eq status 'failed) "[!]" "[ ]")
                            'face (if (eq status 'failed) 'warning 'shadow))
                (format " %s · %s · %s · %s"
                        title
                        (che-closeout-condition-scope condition)
                        (che-closeout-condition-name condition)
                        status)
                (when-let* ((reason
                             (or (che-closeout-condition-error condition)
                                 (che-closeout-condition-summary condition))))
                  (propertize
                   (format ": %s" (che-work-shelf--truncate reason 80))
                   'face (if (eq status 'failed) 'warning 'shadow))))
               lines))))))
    (setq lines (nreverse lines))
    (if (> (plist-get projection :omitted) 0)
        (append lines
                (list (format "... %d more closeouts"
                              (plist-get projection :omitted))))
      lines)))

(defun che-work-shelf--goal-project (session)
  "Return SESSION's selected nonterminal Goal projection."
  (when-let ((projection (che-goal-ui-projection session)))
    (when (memq (plist-get projection :status) '(active paused blocked))
      projection)))

(defun che-work-shelf--goal-summary (projection)
  "Return Goal summary for PROJECTION."
  (let ((status (plist-get projection :status)))
    (propertize
     (format "Goal [%s] %d/%d · %s%s"
             status (plist-get projection :satisfied)
             (plist-get projection :total)
             (plist-get projection :objective)
             (if (plist-get projection :needs-attention)
                 " · needs attention" ""))
     'face (pcase status
             ('blocked 'warning)
             ('paused 'shadow)
             (_ 'font-lock-keyword-face)))))

(defun che-work-shelf--goal-details (projection)
  "Return Goal detail rows for PROJECTION."
  (delq
   nil
   (append
    (when-let ((stopping (plist-get projection :stopping-condition)))
      (list (concat (propertize "Stop: " 'face 'shadow) stopping)))
    (when-let ((checkpoint (plist-get projection :checkpoint)))
      (list (concat (propertize "Now: " 'face 'shadow) checkpoint)))
    (when-let ((attention (plist-get projection :needs-attention)))
      (list (concat (propertize "[!] " 'face 'warning) attention)))
    (mapcar (lambda (criterion)
              (concat (propertize "[ ] " 'face 'shadow) criterion))
            (plist-get projection :remaining))
    (when-let ((reason (plist-get projection :blocker-reason)))
      (list (concat (propertize "[!] " 'face 'warning) reason)))
    (when-let ((condition (plist-get projection :unblock-condition)))
      (list (concat (propertize "Resume when: " 'face 'shadow)
                    condition))))))

(defun che-work-shelf--plan-project (session)
  "Return SESSION's active Plan Mode projection."
  (when-let ((projection (che-plan-mode-ui-projection session)))
    (when (plist-get projection :enabled) projection)))

(defun che-work-shelf--plan-summary (projection)
  "Return Plan Mode summary for PROJECTION."
  (let ((status (plist-get projection :status)))
    (propertize
     (format "Plan [%s] · revision %d"
             status (plist-get projection :revision))
     'face (if (eq status 'ready) 'warning 'font-lock-keyword-face))))

(defun che-work-shelf--plan-details (projection)
  "Return Plan Mode detail rows for PROJECTION."
  (delq nil
        (list
         (propertize "read-only" 'face 'shadow)
         (when-let ((plan-id (plist-get projection :plan-id)))
           (format "Plan ID: %s" plan-id))
         (when-let ((plan-revision (plist-get projection :plan-revision)))
           (format "Plan revision: %s" plan-revision))
         (when-let ((feedback (plist-get projection :feedback)))
           (concat (propertize "Feedback: " 'face 'shadow) feedback)))))

(defun che-work-shelf--repl-summary (projection)
  "Return one-line REPL summary for PROJECTION."
  (let ((status (plist-get projection :status)))
    (propertize
     (format "REPL %s #%d [%s]"
             (plist-get projection :adapter)
             (plist-get projection :generation)
             status)
     'face (pcase status
             ((or 'failed 'interrupted) 'warning)
             ('busy 'font-lock-keyword-face)
             (_ 'success)))))

(defun che-work-shelf--repl-details (projection)
  "Return bounded REPL detail rows for PROJECTION."
  (append
   (list (format "Directory: %s" (plist-get projection :directory)))
   (when-let ((active (plist-get projection :active-transaction)))
     (list (format "Running: %s" active)))
   (mapcar
    (lambda (transaction)
      (let ((output
             (replace-regexp-in-string
              "[[:space:]\n\r]+" " "
              (string-trim
               (or (che-repl-transaction-output transaction) "")))))
        (format "[%s] %s%s"
                (che-repl-transaction-status transaction)
                (che-repl-transaction-id transaction)
                (if (string-empty-p output)
                    ""
                  (format " - %s%s"
                          (truncate-string-to-width output 80 nil nil t)
                          (if (che-repl-transaction-output-truncated-p
                               transaction)
                              " [truncated]"
                            ""))))))
    (plist-get projection :transactions))))

(defun che-work-shelf-install-default-providers ()
  "Install the canonical initial work-shelf providers."
  (che-work-shelf-register-provider
   (che-work-shelf-provider-create
    :id 'run :priority 5
    :project-fn #'che-run-intervention-ui-projection
    :summary-fn #'che-work-shelf--run-summary
    :details-fn #'che-work-shelf--run-details
    :event-types
    '(run-intervention-opened run-intervention-transitioned
      run-intervention-boundary-reached run-intervention-stopped
      run-intervention-closed run-intervention-recovered
      run-intervention-conflicted run-tool-batch-planned
      run-tool-call-transitioned run-tool-call-reconciled
      run-tool-batch-recovered)))
  (che-work-shelf-register-provider
   (che-work-shelf-provider-create
    :id 'context :priority 7
    :project-fn #'che-context-budget-current-snapshot
    :summary-fn #'che-work-shelf--context-summary
    :details-fn #'che-work-shelf--context-details
    :event-types '(context-budget-updated)))
  (che-work-shelf-register-provider
   (che-work-shelf-provider-create
    :id 'todo :priority 10
    :project-fn #'che-work-shelf--todo-project
    :summary-fn #'che-work-shelf--todo-summary
    :details-fn #'che-work-shelf--todo-details
    :event-types
    '(plan-created plan-updated plan-item-started
      plan-item-completed plan-item-blocked plan-item-skipped plan-resumed
      plan-cancelled plan-completed)))
  (che-work-shelf-register-provider
   (che-work-shelf-provider-create
    :id 'changed-files :priority 20
    :project-fn #'che-changed-files-ui-projection
    :summary-fn #'che-work-shelf--changed-files-summary
    :details-fn #'che-work-shelf--changed-files-details
    :event-types '(changed-files-updated changed-files-rolled-back)))
  (che-work-shelf-register-provider
   (che-work-shelf-provider-create
    :id 'requirements :priority 25
    :project-fn #'che-work-shelf--requirement-project
    :summary-fn #'che-work-shelf--requirement-summary
    :details-fn #'che-work-shelf--requirement-details
    :event-types '(requirement-admitted requirement-transitioned)))
  (che-work-shelf-register-provider
   (che-work-shelf-provider-create
    :id 'waits :priority 26
    :project-fn #'che-timer-ui-projection
    :summary-fn #'che-work-shelf--wait-summary
    :details-fn #'che-work-shelf--wait-details
    :event-types
    '(timer-armed timer-fired timer-delivered timer-canceled
      timer-callback-failed task-updated task-ended)))
  (che-work-shelf-register-provider
   (che-work-shelf-provider-create
    :id 'closeout :priority 27
    :project-fn #'che-closeout-ui-projection
    :summary-fn #'che-work-shelf--closeout-summary
    :details-fn #'che-work-shelf--closeout-details
    :event-types '(closeout-opened closeout-condition-recorded)))
  (che-work-shelf-register-provider
   (che-work-shelf-provider-create
    :id 'goal :priority 30
    :project-fn #'che-work-shelf--goal-project
    :summary-fn #'che-work-shelf--goal-summary
    :details-fn #'che-work-shelf--goal-details
    :event-types
    '(goal-created goal-selected goal-progressed goal-paused goal-resumed
      goal-blocked goal-unblocked goal-completed goal-cancelled goal-cleared
      goal-conflicted goal-completion-refused
      goal-continuation-budget-exhausted)))
  (che-work-shelf-register-provider
   (che-work-shelf-provider-create
    :id 'plan :priority 40
    :project-fn #'che-work-shelf--plan-project
    :summary-fn #'che-work-shelf--plan-summary
    :details-fn #'che-work-shelf--plan-details
    :event-types
    '(plan-mode-entered plan-mode-submitted plan-mode-approved
      plan-mode-rejected plan-mode-exited plan-mode-refused
      plan-mode-conflicted)))
  (che-work-shelf-register-provider
   (che-work-shelf-provider-create
    :id 'repl :priority 50
    :project-fn #'che-repl-ui-projection
    :summary-fn #'che-work-shelf--repl-summary
    :details-fn #'che-work-shelf--repl-details
    :event-types
    '(repl-created repl-started repl-eval-queued repl-eval-started repl-output
      repl-eval-completed repl-eval-failed repl-eval-interrupted repl-reset
      repl-process-ended repl-closed))))

(che-work-shelf-install-default-providers)

(provide 'che-work-shelf)
;;; che-work-shelf.el ends here
