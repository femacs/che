;;; che-plan-mode.el --- Read-only planning permission mode -*- lexical-binding: t -*-

;; Copyright (C) 2026 che contributors
;; License: 1PL (One Public License) - https://license.pub/1pl/

;;; Commentary:

;; Plan Mode is a permission boundary for research and plan approval.  It is
;; independent from durable Goals and from the work-plan/TODO artifact.

;;; Code:

(require 'cl-lib)
(require 'seq)
(require 'subr-x)
(require 'che-event)
(require 'che-session)
(require 'che-tool-forge)
(require 'che-tool-caller)
(require 'che-work-plan)
(require 'che-work-context)

(defgroup che-plan-mode nil
  "Read-only research and plan approval."
  :group 'chat)

(defcustom che-plan-mode-max-feedback-chars 4096
  "Maximum retained user feedback for a rejected plan."
  :type 'integer :group 'che-plan-mode)

(defconst che-plan-mode-statuses
  '(researching ready approved rejected cancelled))
(defconst che-plan-mode--state-tool-prefixes
  '("programming_work_note_"))
(defconst che-plan-mode--state-tools
  '("programming_context_inspect"
    "programming_goal_read" "programming_goal_list"
    "programming_goal_progress" "programming_goal_block"
    "programming_goal_unblock"
    "programming_plan_create" "programming_plan_read"
    "programming_plan_list" "programming_plan_update"
    "programming_plan_submit"))
(defconst che-plan-mode--ready-state-tools
  '("programming_goal_read" "programming_goal_list"
    "programming_plan_read" "programming_plan_list"
    "programming_work_note_query" "programming_context_inspect"))

(defconst che-plan-mode--durable-fields
  '("revision" "enabled" "status" "planId" "planRevision" "enteredAt"
    "updatedAt" "submittedAt" "approvedAt" "feedback" "metadata")
  "Exact fields accepted by the durable Plan Mode record.")

(define-error 'che-plan-mode-invalid "Invalid Plan Mode state")
(define-error 'che-plan-mode-stale-revision "Stale Plan Mode revision")
(define-error 'che-plan-mode-refused "Tool refused by Plan Mode")

(cl-defstruct
    (che-plan-mode-state
     (:constructor che-plan-mode-state-create
                   (&key (revision 1) (enabled t) (status 'researching)
                         plan-id plan-revision entered-at updated-at submitted-at
                         approved-at feedback metadata)))
  revision enabled status plan-id plan-revision entered-at updated-at
  submitted-at approved-at feedback metadata)

(defun che-plan-mode--now ()
  "Return Unix time in milliseconds."
  (round (* 1000 (float-time))))

(defun che-plan-mode--get (object key)
  "Return KEY from decoded alist OBJECT."
  (or (cdr (assoc key object))
      (and (symbolp key) (cdr (assoc (symbol-name key) object)))))

(defun che-plan-mode--symbol (value)
  "Return VALUE as a symbol when possible."
  (cond ((symbolp value) value)
        ((and (stringp value) (not (string-empty-p value))) (intern value))))

(defun che-plan-mode--current-record-p (data)
  "Return non-nil when DATA has exactly the current durable fields."
  (and (proper-list-p data)
       (seq-every-p
        (lambda (entry)
          (and (consp entry)
               (or (symbolp (car entry)) (stringp (car entry)))))
        data)
       (let ((keys (mapcar (lambda (entry)
                             (if (symbolp (car entry))
                                 (symbol-name (car entry))
                               (car entry)))
                           data)))
         (equal (sort keys #'string<)
                (sort (copy-sequence che-plan-mode--durable-fields)
                      #'string<)))))

(defun che-plan-mode-to-alist (state)
  "Return JSON-safe representation of STATE."
  `((revision . ,(che-plan-mode-state-revision state))
    (enabled . ,(if (che-plan-mode-state-enabled state) t :json-false))
    (status . ,(symbol-name (che-plan-mode-state-status state)))
    (planId . ,(che-plan-mode-state-plan-id state))
    (planRevision . ,(che-plan-mode-state-plan-revision state))
    (enteredAt . ,(che-plan-mode-state-entered-at state))
    (updatedAt . ,(che-plan-mode-state-updated-at state))
    (submittedAt . ,(che-plan-mode-state-submitted-at state))
    (approvedAt . ,(che-plan-mode-state-approved-at state))
    (feedback . ,(che-plan-mode-state-feedback state))
    (metadata . ,(che-plan-mode-state-metadata state))))

(defun che-plan-mode-from-alist (data)
  "Decode and validate planning state DATA."
  (unless (che-plan-mode--current-record-p data)
    (signal 'che-plan-mode-invalid
            '("Plan Mode state does not match the current contract")))
  (che-plan-mode-validate
   (che-plan-mode-state-create
    :revision (or (che-plan-mode--get data 'revision) 1)
    :enabled (not (eq (che-plan-mode--get data 'enabled) :json-false))
    :status (or (che-plan-mode--symbol (che-plan-mode--get data 'status))
                'researching)
    :plan-id (che-plan-mode--get data 'planId)
    :plan-revision (che-plan-mode--get data 'planRevision)
    :entered-at (che-plan-mode--get data 'enteredAt)
    :updated-at (che-plan-mode--get data 'updatedAt)
    :submitted-at (che-plan-mode--get data 'submittedAt)
    :approved-at (che-plan-mode--get data 'approvedAt)
    :feedback (che-plan-mode--get data 'feedback)
    :metadata (che-plan-mode--get data 'metadata))))

(defun che-plan-mode-validate (state)
  "Validate and return Plan Mode STATE."
  (unless (and (che-plan-mode-state-p state)
               (integerp (che-plan-mode-state-revision state))
               (> (che-plan-mode-state-revision state) 0)
               (memq (che-plan-mode-state-status state)
                     che-plan-mode-statuses)
               (or (null (che-plan-mode-state-plan-id state))
                   (stringp (che-plan-mode-state-plan-id state)))
               (or (null (che-plan-mode-state-plan-revision state))
                   (and (integerp
                         (che-plan-mode-state-plan-revision state))
                        (> (che-plan-mode-state-plan-revision state) 0)))
               (or (null (che-plan-mode-state-feedback state))
                   (and (stringp (che-plan-mode-state-feedback state))
                        (<= (length (che-plan-mode-state-feedback state))
                            che-plan-mode-max-feedback-chars))))
    (signal 'che-plan-mode-invalid '("invalid planning state")))
  (when (and (eq (che-plan-mode-state-status state) 'ready)
             (or (null (che-plan-mode-state-plan-id state))
                 (null (che-plan-mode-state-plan-revision state))))
    (signal 'che-plan-mode-invalid
            '("ready Plan Mode needs a revision-pinned plan")))
  (when (and (memq (che-plan-mode-state-status state)
                   '(approved cancelled))
             (che-plan-mode-state-enabled state))
    (signal 'che-plan-mode-invalid '("terminal Plan Mode cannot be enabled")))
  state)

(defun che-plan-mode-current (session)
  "Return SESSION's persisted Plan Mode state, or nil."
  (when-let ((data (che-session-metadata-get session 'planMode)))
    (che-plan-mode-from-alist data)))

(defun che-plan-mode-active-p (session)
  "Return non-nil when SESSION is currently read-only planning."
  (when-let ((state (che-plan-mode-current session)))
    (che-plan-mode-state-enabled state)))

(defun che-plan-mode--save (session state)
  "Persist STATE in SESSION and return it."
  (che-plan-mode-validate state)
  (che-session-metadata-set session 'planMode
                             (che-plan-mode-to-alist state))
  (setf (che-session-updated-at session) (current-time))
  state)

(defun che-plan-mode--emit (type session state &optional extra)
  "Emit bounded TYPE facts for SESSION, STATE and EXTRA."
  (che-event-emit
   type :session-id (che-session-id session) :source 'plan-mode
   :subject state
   :payload
   (append
    `((revision . ,(che-plan-mode-state-revision state))
      (enabled . ,(and (che-plan-mode-state-enabled state) t))
      (status . ,(symbol-name (che-plan-mode-state-status state)))
      (planId . ,(che-plan-mode-state-plan-id state))
      (planRevision . ,(che-plan-mode-state-plan-revision state)))
    extra)))

(defun che-plan-mode--check-revision (session state expected)
  "Refuse SESSION STATE when EXPECTED is stale."
  (unless (= expected (che-plan-mode-state-revision state))
    (che-plan-mode--emit 'plan-mode-conflicted session state)
    (signal 'che-plan-mode-stale-revision
            (list (che-plan-mode-state-revision state)))))

(defun che-plan-mode--guard-state (session)
  "Return restrictive committed or prepared Mode, never a draft permission."
  (let ((committed (che-plan-mode-current session)))
    (if (and committed (che-plan-mode-state-enabled committed))
        committed
      (let* ((store (che-session-store-get (car (che-session--authority-key session)) (che-session-id session)))
             (head (and store (che-session--owned-predecessor store))))
        (and head (che-plan-mode-current
                   (plist-get (che-session-store-candidate-sealed head) :session)))))))

(defun che-plan-mode--commit (session prepare continuation)
  "Prepare Mode in an owned candidate and publish its events and result after ACK."
  (unless (or (null continuation) (functionp continuation))
    (signal 'che-plan-mode-invalid '("invalid Mode continuation")))
  (let* ((store (che-session-storage session))
         (head (che-session--owned-predecessor store))
         (source (if head (plist-get (che-session-store-candidate-sealed head) :session) session))
         (candidate (che-session--detached-session source))
         (emit (symbol-function 'che-event-emit)) events state)
    (condition-case err
        (cl-letf (((symbol-function 'che-event-emit)
                   (lambda (&rest arguments)
                     (push (che-session-store--copy-detached arguments) events))))
          (setq state (funcall prepare candidate)))
      (che-plan-mode-stale-revision
       (dolist (event (nreverse events)) (apply emit event))
       (signal (car err) (cdr err))))
    (setq state (che-session-store--copy-detached state) events (nreverse events))
    (che-session-set-metadata-async
     session 'planMode (che-session-metadata-get candidate 'planMode)
     (lambda (&rest _args)
       (dolist (event events) (apply emit event))
       (when continuation
         (funcall continuation (che-session-store--copy-detached state)))))))

(defun che-plan-mode-enter (session &optional continuation)
  "Commit read-only Mode entry, returning its owned handle."
  (che-plan-mode--commit session #'che-plan-mode--prepare-enter continuation))

(defun che-plan-mode-submit (session plan-id revision &optional continuation)
  "Commit a proposal submission while retaining user-controlled approval."
  (che-plan-mode--commit session (lambda (candidate)
                                 (che-plan-mode--prepare-submit candidate plan-id revision)) continuation))

(defun che-plan-mode-approve (session revision &optional continuation)
  "Commit approval only on the existing user-controlled path."
  (che-plan-mode--commit session (lambda (candidate)
                                 (che-plan-mode--prepare-approve candidate revision)) continuation))

(defun che-plan-mode-reject (session revision feedback &optional continuation)
  "Commit rejection and feedback without enabling execution."
  (che-plan-mode--commit session (lambda (candidate)
                                 (che-plan-mode--prepare-reject candidate revision feedback)) continuation))

(defun che-plan-mode-cancel (session revision &optional continuation)
  "Commit Mode cancellation; the old restriction lasts until ACK."
  (che-plan-mode--commit session (lambda (candidate)
                                 (che-plan-mode--prepare-cancel candidate revision)) continuation))

(defun che-plan-mode--prepare-enter (session)
  "Enter a fresh read-only planning state for SESSION."
  (when (che-plan-mode-active-p session)
    (signal 'che-plan-mode-invalid '("Plan Mode is already active")))
  (let* ((now (che-plan-mode--now))
         (state (che-plan-mode-state-create
                 :revision 1 :enabled t :status 'researching
                 :entered-at now :updated-at now)))
    (che-plan-mode--save session state)
    (che-plan-mode--emit 'plan-mode-entered session state)
    state))

(defun che-plan-mode--plan-submittable-p (plan)
  "Return non-nil when PLAN is a complete non-running proposal."
  (and plan
       (eq (che-work-plan-status plan) 'active)
       (che-work-plan-items plan)
       (seq-every-p
        (lambda (item)
          (and (eq (che-work-plan-item-status item) 'pending)
               (stringp (che-work-plan-item-acceptance item))
               (not (string-empty-p
                     (che-work-plan-item-acceptance item)))))
        (che-work-plan-items plan))))

(defun che-plan-mode--prepare-submit (session plan-id expected-revision)
  "Submit PLAN-ID for user approval at EXPECTED-REVISION."
  (let ((state (or (che-plan-mode-current session)
                   (signal 'che-plan-mode-invalid '("Plan Mode is inactive")))))
    (che-plan-mode--check-revision session state expected-revision)
    (unless (and (che-plan-mode-state-enabled state)
                 (memq (che-plan-mode-state-status state)
                       '(researching rejected)))
      (signal 'che-plan-mode-invalid '("Plan Mode cannot submit")))
    (let ((plan (che-work-plan-find session plan-id)))
      (unless (che-plan-mode--plan-submittable-p plan)
        (signal 'che-plan-mode-invalid
                '("plan needs pending items with acceptance criteria")))
      (setf (che-plan-mode-state-plan-revision state)
            (che-work-plan-revision plan)))
    (let ((now (che-plan-mode--now)))
      (setf (che-plan-mode-state-status state) 'ready
            (che-plan-mode-state-plan-id state) plan-id
            (che-plan-mode-state-revision state) (1+ expected-revision)
            (che-plan-mode-state-submitted-at state) now
            (che-plan-mode-state-updated-at state) now)
      (che-plan-mode--save session state)
      (che-plan-mode--emit 'plan-mode-submitted session state)
      state)))

(defun che-plan-mode--prepare-approve (session expected-revision)
  "Approve SESSION's ready plan through a user-controlled path."
  (let ((state (or (che-plan-mode-current session)
                   (signal 'che-plan-mode-invalid '("Plan Mode is inactive")))))
    (che-plan-mode--check-revision session state expected-revision)
    (unless (and (che-plan-mode-state-enabled state)
                 (eq (che-plan-mode-state-status state) 'ready))
      (signal 'che-plan-mode-invalid '("no ready plan to approve")))
    (let ((plan (che-work-plan-find
                 session (che-plan-mode-state-plan-id state))))
      (unless (and (che-plan-mode--plan-submittable-p plan)
                   (= (che-work-plan-revision plan)
                      (che-plan-mode-state-plan-revision state)))
        (signal 'che-plan-mode-invalid
                '("submitted plan changed; revise and submit it again"))))
    (let ((now (che-plan-mode--now)))
      (setf (che-plan-mode-state-enabled state) nil
            (che-plan-mode-state-status state) 'approved
            (che-plan-mode-state-revision state) (1+ expected-revision)
            (che-plan-mode-state-approved-at state) now
            (che-plan-mode-state-updated-at state) now)
      (che-plan-mode--save session state)
      (che-plan-mode--emit 'plan-mode-approved session state)
      (che-plan-mode--emit 'plan-mode-exited session state)
      state)))

(defun che-plan-mode--prepare-reject (session expected-revision feedback)
  "Reject a ready plan and return to research with FEEDBACK."
  (let ((state (or (che-plan-mode-current session)
                   (signal 'che-plan-mode-invalid '("Plan Mode is inactive")))))
    (che-plan-mode--check-revision session state expected-revision)
    (unless (and (che-plan-mode-state-enabled state)
                 (eq (che-plan-mode-state-status state) 'ready)
                 (stringp feedback) (not (string-empty-p feedback))
                 (<= (length feedback) che-plan-mode-max-feedback-chars))
      (signal 'che-plan-mode-invalid
              '("ready plan and bounded feedback are required")))
    (let ((now (che-plan-mode--now)))
      (setf (che-plan-mode-state-status state) 'researching
            (che-plan-mode-state-feedback state) feedback
            (che-plan-mode-state-revision state) (1+ expected-revision)
            (che-plan-mode-state-updated-at state) now)
      (che-plan-mode--save session state)
      (che-plan-mode--emit 'plan-mode-rejected session state
                            '((hasFeedback . t)))
      state)))

(defun che-plan-mode--prepare-cancel (session expected-revision)
  "Cancel SESSION's active Plan Mode at EXPECTED-REVISION."
  (let ((state (or (che-plan-mode-current session)
                   (signal 'che-plan-mode-invalid '("Plan Mode is inactive")))))
    (che-plan-mode--check-revision session state expected-revision)
    (unless (che-plan-mode-state-enabled state)
      (signal 'che-plan-mode-invalid '("Plan Mode is not active")))
    (let ((now (che-plan-mode--now)))
      (setf (che-plan-mode-state-enabled state) nil
            (che-plan-mode-state-status state) 'cancelled
            (che-plan-mode-state-revision state) (1+ expected-revision)
            (che-plan-mode-state-updated-at state) now)
      (che-plan-mode--save session state)
      (che-plan-mode--emit 'plan-mode-exited session state)
      state)))

(defun che-plan-mode--state-tool-p (name state)
  "Return non-nil when NAME may mutate planning STATE only."
  (and (not (eq (che-plan-mode-state-status state) 'ready))
       (or (member name che-plan-mode--state-tools)
           (seq-some (lambda (prefix) (string-prefix-p prefix name))
                     che-plan-mode--state-tool-prefixes))))

(defun che-plan-mode--read-tool-p (call)
  "Return non-nil when CALL resolves to an explicitly read-only tool."
  (let* ((tool (che-tool-caller-call-tool call))
         (effects (and tool (che-forged-tool-effects tool))))
    (and tool effects
         (memq 'read effects)
         (seq-every-p (lambda (effect) (memq effect '(read outbound)))
                      effects))))

(defun che-plan-mode-check-call (session call)
  "Return nil or a refusal reason for CALL in SESSION's Plan Mode."
  (when-let ((state (and session (che-plan-mode--guard-state session))))
    (when (che-plan-mode-state-enabled state)
      (let* ((name (or (plist-get call :name) ""))
             (allowed
              (or (and (eq (che-plan-mode-state-status state) 'ready)
                       (member name che-plan-mode--ready-state-tools))
                  (che-plan-mode--state-tool-p name state)
                  (che-plan-mode--read-tool-p call))))
        (unless allowed
          (che-plan-mode--emit
           'plan-mode-refused session state `((toolName . ,name)))
          (format
           "Plan Mode is read-only; tool `%s' is not allowed before user approval"
           name))))))

(defun che-plan-mode-ui-projection (session)
  "Return stable UI projection for SESSION's planning state."
  (when-let ((state (che-plan-mode-current session)))
    (list :revision (che-plan-mode-state-revision state)
          :enabled (che-plan-mode-state-enabled state)
          :status (che-plan-mode-state-status state)
          :plan-id (che-plan-mode-state-plan-id state)
          :plan-revision (che-plan-mode-state-plan-revision state)
          :feedback (che-plan-mode-state-feedback state))))

(defun che-plan-mode-context-fragment (session)
  "Return SESSION's active Plan Mode as a protected context fragment."
  (when-let ((state (che-plan-mode-current session)))
    (when (che-plan-mode-state-enabled state)
      (let ((payload
             (string-join
              (delq
               nil
               (list
                (format "Plan Mode revision %d [%s]: read-only research boundary."
                        (che-plan-mode-state-revision state)
                        (che-plan-mode-state-status state))
                (if (eq (che-plan-mode-state-status state) 'ready)
                    "A plan is waiting for user approval. Do not mutate it or execute work."
                  (format
                   "Research, maintain structured notes and a pending work plan, then submit it with planning revision %d. Do not edit source files or run commands."
                   (che-plan-mode-state-revision state)))
                (and (che-plan-mode-state-plan-id state)
                     (format "Current plan: %s revision %s"
                             (che-plan-mode-state-plan-id state)
                             (or (che-plan-mode-state-plan-revision state)
                                 "unsubmitted")))
                (and (che-plan-mode-state-feedback state)
                     (format "User feedback: %s"
                             (che-plan-mode-state-feedback state)))))
              "\n")))
        (che-context-fragment-create
         :id (format "plan-mode-fragment:%s:%d"
                     (che-session-id session)
                     (che-plan-mode-state-revision state))
         :kind 'instruction :authority 'runtime :source-kind 'plan-mode
         :source-id (che-session-id session) :scope 'session
         :scope-id (che-session-id session)
         :priority 98 :residency 'protected :budget-policy 'preserve
         :payload (truncate-string-to-width payload 1200 nil nil t)
         :status 'active
         :metadata `((revision . ,(che-plan-mode-state-revision state))))))))

(provide 'che-plan-mode)
;;; che-plan-mode.el ends here
