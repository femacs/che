;;; che-goal.el --- Durable cross-turn goals -*- lexical-binding: t -*-

;; Copyright (C) 2026 che contributors
;; License: 1PL (One Public License) - https://license.pub/1pl/

;;; Commentary:

;; A Goal is a durable completion contract, not an execution plan.  This
;; module owns its lifecycle, optimistic revisions, evidence validation,
;; and bounded context/UI projections.

;;; Code:

(require 'cl-lib)
(require 'seq)
(require 'subr-x)
(require 'che-event)
(require 'che-session)
(require 'che-work-context)
(require 'che-work-plan)

(defgroup che-goal nil
  "Durable cross-turn task goals."
  :group 'chat)

(defcustom che-goal-max-goals 24
  "Maximum retained Goal records in one session."
  :type 'integer :group 'che-goal)

(defcustom che-goal-max-criteria 32
  "Maximum success criteria in one Goal."
  :type 'integer :group 'che-goal)

(defcustom che-goal-max-links 64
  "Maximum plan, task or evidence links in one Goal."
  :type 'integer :group 'che-goal)

(defcustom che-goal-max-progress-entries 64
  "Maximum recent progress entries retained in one Goal."
  :type 'integer :group 'che-goal)

(defcustom che-goal-max-text-chars 8192
  "Maximum size of one Goal text field."
  :type 'integer :group 'che-goal)

(defcustom che-goal-max-projection-chars 2400
  "Maximum Goal characters projected into one request."
  :type 'integer :group 'che-goal)

(defcustom che-goal-max-continuations-per-run 4
  "Maximum automatic Goal continuations after natural model stops."
  :type 'integer :group 'che-goal)

(defconst che-goal-statuses '(active paused blocked completed cancelled))
(defconst che-goal-criterion-statuses '(pending satisfied))
(defconst che-goal-terminal-statuses '(completed cancelled))
(defconst che-goal-verification-predicates '(all-required-criteria))

(define-error 'che-goal-invalid "Invalid Goal")
(define-error 'che-goal-stale-revision "Stale Goal revision")
(define-error 'che-goal-transition-invalid "Invalid Goal transition")
(define-error 'che-goal-evidence-invalid "Invalid Goal evidence")
(define-error 'che-goal-scope-mismatch "Goal is outside the current project scope")

(cl-defstruct
    (che-goal-criterion
     (:constructor che-goal-criterion-create
                   (&key id title (required t) (status 'pending)
                         evidence satisfied-at metadata)))
  id title required status evidence satisfied-at metadata)

(cl-defstruct
    (che-goal
     (:constructor che-goal-create-record
                   (&key id (revision 1) session-id project-root objective
                         success-criteria constraints non-goals sources
                         stopping-condition verification-spec (status 'active)
                         current-checkpoint evidence progress-log blocker-reason
                         unblock-condition plan-ids active-plan-id task-ids
                         created-at updated-at paused-at blocked-at completed-at
                         metadata)))
  id revision session-id project-root objective success-criteria
  constraints non-goals sources stopping-condition verification-spec status
  current-checkpoint evidence progress-log blocker-reason unblock-condition
  plan-ids active-plan-id task-ids created-at updated-at paused-at blocked-at
  completed-at metadata)

(defun che-goal--now ()
  "Return Unix time in milliseconds."
  (round (* 1000 (float-time))))

(defun che-goal--get (object key)
  "Return KEY from decoded alist OBJECT."
  (or (cdr (assoc key object))
      (and (symbolp key) (cdr (assoc (symbol-name key) object)))))

(defun che-goal--symbol (value)
  "Return VALUE as a symbol when possible."
  (cond ((symbolp value) value)
        ((and (stringp value) (not (string-empty-p value))) (intern value))))

(defun che-goal--list (value)
  "Return vector or list VALUE as a list."
  (cond ((vectorp value) (append value nil))
        ((listp value) value)
        (t nil)))

(defun che-goal--bounded-text-p (value &optional required)
  "Return non-nil when VALUE is bounded text, honoring REQUIRED."
  (and (or (not required)
           (and (stringp value) (not (string-empty-p value))))
       (or (null value)
           (and (stringp value)
                (<= (length value) che-goal-max-text-chars)))))

(defun che-goal--bounded-text-list-p (values)
  "Return non-nil when VALUES is a bounded list of bounded strings."
  (and (<= (length values) che-goal-max-links)
       (seq-every-p (lambda (value) (che-goal--bounded-text-p value t))
                    values)))

(defun che-goal--bool (value &optional default)
  "Normalize JSON VALUE to boolean, using DEFAULT for nil."
  (cond ((eq value :json-false) nil)
        ((null value) default)
        (t t)))

(defun che-goal--criterion-to-alist (criterion)
  "Return JSON-safe representation of CRITERION."
  `((id . ,(che-goal-criterion-id criterion))
    (title . ,(che-goal-criterion-title criterion))
    (required . ,(if (che-goal-criterion-required criterion) t :json-false))
    (status . ,(symbol-name (che-goal-criterion-status criterion)))
    (evidence . ,(vconcat (or (che-goal-criterion-evidence criterion) nil)))
    (satisfiedAt . ,(che-goal-criterion-satisfied-at criterion))
    (metadata . ,(che-goal-criterion-metadata criterion))))

(defun che-goal--criterion-from-alist (data)
  "Decode criterion DATA."
  (che-goal-criterion-create
   :id (che-goal--get data 'id)
   :title (che-goal--get data 'title)
   :required (che-goal--bool (che-goal--get data 'required) t)
   :status (or (che-goal--symbol (che-goal--get data 'status)) 'pending)
   :evidence (che-goal--list (che-goal--get data 'evidence))
   :satisfied-at (che-goal--get data 'satisfiedAt)
   :metadata (che-goal--get data 'metadata)))

(defun che-goal-to-alist (goal)
  "Return JSON-safe representation of GOAL."
  `((id . ,(che-goal-id goal))
    (revision . ,(che-goal-revision goal))
    (sessionId . ,(che-goal-session-id goal))
    (projectRoot . ,(che-goal-project-root goal))
    (objective . ,(che-goal-objective goal))
    (successCriteria . ,(vconcat
                         (mapcar #'che-goal--criterion-to-alist
                                 (che-goal-success-criteria goal))))
    (constraints . ,(vconcat (or (che-goal-constraints goal) nil)))
    (nonGoals . ,(vconcat (or (che-goal-non-goals goal) nil)))
    (sources . ,(vconcat (or (che-goal-sources goal) nil)))
    (stoppingCondition . ,(che-goal-stopping-condition goal))
    (verificationSpec . ,(che-goal-verification-spec goal))
    (status . ,(symbol-name (che-goal-status goal)))
    (currentCheckpoint . ,(che-goal-current-checkpoint goal))
    (evidence . ,(vconcat (or (che-goal-evidence goal) nil)))
    (progressLog . ,(vconcat (or (che-goal-progress-log goal) nil)))
    (blockerReason . ,(che-goal-blocker-reason goal))
    (unblockCondition . ,(che-goal-unblock-condition goal))
    (planIds . ,(vconcat (or (che-goal-plan-ids goal) nil)))
    (activePlanId . ,(che-goal-active-plan-id goal))
    (taskIds . ,(vconcat (or (che-goal-task-ids goal) nil)))
    (createdAt . ,(che-goal-created-at goal))
    (updatedAt . ,(che-goal-updated-at goal))
    (pausedAt . ,(che-goal-paused-at goal))
    (blockedAt . ,(che-goal-blocked-at goal))
    (completedAt . ,(che-goal-completed-at goal))
    (metadata . ,(che-goal-metadata goal))))

(defun che-goal-from-alist (data)
  "Decode and validate Goal DATA."
  (che-goal-validate
   (che-goal-create-record
    :id (che-goal--get data 'id)
    :revision (or (che-goal--get data 'revision) 1)
    :session-id (che-goal--get data 'sessionId)
    :project-root (che-goal--get data 'projectRoot)
    :objective (che-goal--get data 'objective)
    :success-criteria
    (mapcar #'che-goal--criterion-from-alist
            (che-goal--list (che-goal--get data 'successCriteria)))
    :constraints (che-goal--list (che-goal--get data 'constraints))
    :non-goals (che-goal--list (che-goal--get data 'nonGoals))
    :sources (che-goal--list (che-goal--get data 'sources))
    :stopping-condition (che-goal--get data 'stoppingCondition)
    :verification-spec (che-goal--get data 'verificationSpec)
    :status (or (che-goal--symbol (che-goal--get data 'status)) 'active)
    :current-checkpoint (che-goal--get data 'currentCheckpoint)
    :evidence (che-goal--list (che-goal--get data 'evidence))
    :progress-log (che-goal--list (che-goal--get data 'progressLog))
    :blocker-reason (che-goal--get data 'blockerReason)
    :unblock-condition (che-goal--get data 'unblockCondition)
    :plan-ids (che-goal--list (che-goal--get data 'planIds))
    :active-plan-id (che-goal--get data 'activePlanId)
    :task-ids (che-goal--list (che-goal--get data 'taskIds))
    :created-at (che-goal--get data 'createdAt)
    :updated-at (che-goal--get data 'updatedAt)
    :paused-at (che-goal--get data 'pausedAt)
    :blocked-at (che-goal--get data 'blockedAt)
    :completed-at (che-goal--get data 'completedAt)
    :metadata (che-goal--get data 'metadata))))

(defun che-goal--verification-predicate (goal)
  "Return GOAL's deterministic verification predicate."
  (or (che-goal--symbol
       (che-goal--get (che-goal-verification-spec goal) 'predicate))
      'all-required-criteria))

(defun che-goal--metadata-set (goal key value)
  "Set KEY to VALUE in GOAL metadata."
  (setf (che-goal-metadata goal)
        (cons (cons key value)
              (assq-delete-all key (copy-tree (che-goal-metadata goal))))))

(defun che-goal-validate (goal)
  "Validate and return GOAL without consulting evidence stores."
  (unless (and (che-goal-p goal)
               (stringp (che-goal-id goal))
               (stringp (che-goal-session-id goal))
               (integerp (che-goal-revision goal))
               (> (che-goal-revision goal) 0)
               (che-goal--bounded-text-p (che-goal-objective goal) t)
               (che-goal--bounded-text-p
                (che-goal-stopping-condition goal) t)
               (memq (che-goal-status goal) che-goal-statuses)
               (memq (che-goal--verification-predicate goal)
                     che-goal-verification-predicates))
    (signal 'che-goal-invalid '("invalid Goal header")))
  (let ((criteria (che-goal-success-criteria goal)))
    (unless (and criteria (<= (length criteria) che-goal-max-criteria))
      (signal 'che-goal-invalid '("Goal requires success criteria")))
    (let ((ids (make-hash-table :test 'equal)))
      (dolist (criterion criteria)
        (unless (and (stringp (che-goal-criterion-id criterion))
                     (che-goal--bounded-text-p
                      (che-goal-criterion-title criterion) t)
                     (memq (che-goal-criterion-status criterion)
                           che-goal-criterion-statuses)
                     (che-goal--bounded-text-list-p
                      (or (che-goal-criterion-evidence criterion) nil)))
          (signal 'che-goal-invalid '("invalid success criterion")))
        (when (gethash (che-goal-criterion-id criterion) ids)
          (signal 'che-goal-invalid '("duplicate success criterion")))
        (puthash (che-goal-criterion-id criterion) t ids)
        (when (and (eq (che-goal-criterion-status criterion) 'satisfied)
                   (null (che-goal-criterion-evidence criterion)))
          (signal 'che-goal-invalid '("satisfied criterion lacks evidence")))))
    (unless (seq-some #'che-goal-criterion-required criteria)
      (signal 'che-goal-invalid '("Goal requires one required criterion"))))
  (dolist (values (list (che-goal-constraints goal)
                        (che-goal-non-goals goal)
                        (che-goal-sources goal)
                        (che-goal-evidence goal)
                        (che-goal-plan-ids goal)
                        (che-goal-task-ids goal)))
    (unless (che-goal--bounded-text-list-p (or values nil))
      (signal 'che-goal-invalid '("Goal list field is invalid"))))
  (unless (and (che-goal--bounded-text-p
                (che-goal-current-checkpoint goal))
               (che-goal--bounded-text-p (che-goal-blocker-reason goal))
               (che-goal--bounded-text-p (che-goal-unblock-condition goal)))
    (signal 'che-goal-invalid '("Goal state text is invalid")))
  (when (and (eq (che-goal-status goal) 'blocked)
             (or (string-empty-p (or (che-goal-blocker-reason goal) ""))
                 (string-empty-p (or (che-goal-unblock-condition goal) ""))))
    (signal 'che-goal-invalid '("blocked Goal requires reason and unblock condition")))
  (when (> (length (che-goal-progress-log goal)) che-goal-max-progress-entries)
    (signal 'che-goal-invalid '("too many Goal progress entries")))
  goal)

(defun che-goal--make-criteria (criteria)
  "Normalize decoded CRITERIA descriptions."
  (cl-loop for data in criteria
           for index from 1
           collect
           (che-goal-criterion-create
            :id (or (che-goal--get data 'id) (format "criterion-%d" index))
            :title (che-goal--get data 'title)
            :required (che-goal--bool (che-goal--get data 'required) t)
            :status 'pending :evidence nil
            :metadata (che-goal--get data 'metadata))))

(defun che-goal--clone (goal)
  "Return a deep copy of GOAL."
  (che-goal-from-alist (che-goal-to-alist goal)))

(defun che-goal--raw-session-goals (session)
  "Return decoded Goal records in SESSION."
  (mapcar #'che-goal-from-alist
          (che-goal--list (che-session-metadata-get session 'goals))))

(defun che-goal--save (session goals selected-id)
  "Prepare GOALS and SELECTED-ID in detached SESSION metadata."
  (setq goals
        (seq-take
         (sort goals (lambda (left right)
                       (> (or (che-goal-updated-at left) 0)
                          (or (che-goal-updated-at right) 0))))
         che-goal-max-goals))
  (che-session-metadata-set
   session 'goals (vconcat (mapcar #'che-goal-to-alist goals)))
  (che-session-metadata-set session 'selectedGoalId selected-id)
  (setf (che-session-updated-at session) (current-time))
  goals)

(defun che-goal--session-goals (session)
  "Return all Goal records stored in SESSION."
  (che-goal--raw-session-goals session))

(defun che-goal--replace (session goal &optional selected-id)
  "Replace GOAL in detached SESSION metadata and return it."
  (let* ((goals (che-goal--session-goals session))
         (rest (cl-remove (che-goal-id goal) goals
                          :key #'che-goal-id :test #'equal)))
    (che-goal--save session (cons goal rest)
                     (or selected-id
                         (che-session-metadata-get session 'selectedGoalId)))
    goal))

(defun che-goal--emit (type goal &optional extra)
  "Emit bounded TYPE facts for GOAL and EXTRA."
  (che-event-emit
   type :session-id (che-goal-session-id goal) :source 'goal :subject goal
   :payload
   (append
    `((goalId . ,(che-goal-id goal))
      (revision . ,(che-goal-revision goal))
      (status . ,(symbol-name (che-goal-status goal)))
      (criterionCount . ,(length (che-goal-success-criteria goal)))
      (evidenceCount . ,(length (che-goal-evidence goal))))
    extra)))

(defvar che-goal--evidence-session nil
  "Canonical evidence owner while a detached Goal candidate is prepared.")

(defun che-goal--commit-mutation (session prepare continuation)
  "Prepare detached Goal metadata and publish results only after owned ACK."
  (unless (or (null continuation) (functionp continuation))
    (signal 'che-goal-invalid '("invalid Goal continuation")))
  (let* ((store (che-session-storage session))
         (predecessor (che-session--owned-predecessor store))
         (source (if predecessor
                     (plist-get (che-session-store-candidate-sealed predecessor) :session)
                   session))
         (candidate (copy-che-session source))
         (emit (symbol-function 'che-event-emit))
         events goal)
    (setf (che-session-metadata candidate)
          (che-session-store--copy-detached (che-session-metadata source)))
    (let ((che-goal--evidence-session session))
      (cl-letf (((symbol-function 'che-event-emit)
                 (lambda (&rest arguments)
                   (push (che-session-store--copy-detached arguments) events))))
        (setq goal (funcall prepare candidate))))
    (unless (equal (che-session-metadata source)
                   (che-session-metadata candidate))
      (setq goal (and goal (che-goal--clone goal))
            events (nreverse events))
      (che-session-update-metadata-async
       session (che-session-metadata candidate)
       (seq-remove (lambda (key) (assq key (che-session-metadata candidate)))
                   (mapcar #'car (che-session-metadata source)))
       (lambda (&rest _args)
         (dolist (event events) (apply emit event))
         (when continuation
           (funcall continuation (and goal (che-goal--clone goal)))))))))

(cl-defun che-goal-create
    (session objective success-criteria stopping-condition
             &key constraints non-goals sources verification-spec project-root
             metadata committed-continuation)
  "Commit a new Goal contract, returning an owned handle."
  (che-goal--commit-mutation
   session
   (lambda (candidate)
     (che-goal--prepare-create
      candidate objective success-criteria stopping-condition
      :constraints constraints :non-goals non-goals :sources sources
      :verification-spec verification-spec :project-root project-root
      :metadata metadata))
   committed-continuation))

(cl-defun che-goal-progress
    (session goal-id expected-revision
             &key checkpoint message criterion-id evidence plan-id task-id
             committed-continuation)
  "Commit bounded Goal progress using EXPECTED-REVISION."
  (che-goal--commit-mutation
   session
   (lambda (candidate)
     (che-goal--prepare-progress
      candidate goal-id expected-revision :checkpoint checkpoint :message message
      :criterion-id criterion-id :evidence evidence :plan-id plan-id :task-id task-id))
   committed-continuation))

(defun che-goal-select (session goal-id &optional committed-continuation)
  "Commit Goal select, returning an owned handle or nil for a no-op."
  (che-goal--commit-mutation
   session (lambda (candidate) (che-goal--prepare-select candidate goal-id))
   committed-continuation))

(defun che-goal-mark-needs-attention (session reason &optional committed-continuation)
  "Commit Goal mark-needs-attention, returning an owned handle or nil for a no-op."
  (che-goal--commit-mutation
   session (lambda (candidate) (che-goal--prepare-mark-needs-attention candidate reason))
   committed-continuation))

(defun che-goal-link-plan (session plan-id &optional message committed-continuation)
  "Commit Goal link-plan, returning an owned handle or nil for a no-op."
  (che-goal--commit-mutation
   session (lambda (candidate) (che-goal--prepare-link-plan candidate plan-id message))
   committed-continuation))

(defun che-goal-link-task (session task-id &optional committed-continuation)
  "Commit Goal link-task, returning an owned handle or nil for a no-op."
  (che-goal--commit-mutation
   session (lambda (candidate) (che-goal--prepare-link-task candidate task-id))
   committed-continuation))

(defun che-goal-pause (session goal-id expected-revision &optional committed-continuation)
  "Commit Goal pause, returning an owned handle or nil for a no-op."
  (che-goal--commit-mutation
   session (lambda (candidate) (che-goal--prepare-pause candidate goal-id expected-revision))
   committed-continuation))

(defun che-goal-resume (session goal-id expected-revision &optional committed-continuation)
  "Commit Goal resume, returning an owned handle or nil for a no-op."
  (che-goal--commit-mutation
   session (lambda (candidate) (che-goal--prepare-resume candidate goal-id expected-revision))
   committed-continuation))

(defun che-goal-unblock (session goal-id expected-revision message evidence &optional committed-continuation)
  "Commit Goal unblock, returning an owned handle or nil for a no-op."
  (che-goal--commit-mutation
   session (lambda (candidate) (che-goal--prepare-unblock candidate goal-id expected-revision message evidence))
   committed-continuation))

(defun che-goal-block (session goal-id expected-revision reason unblock-condition &optional committed-continuation)
  "Commit Goal block, returning an owned handle or nil for a no-op."
  (che-goal--commit-mutation
   session (lambda (candidate) (che-goal--prepare-block candidate goal-id expected-revision reason unblock-condition))
   committed-continuation))

(defun che-goal-complete (session goal-id expected-revision &optional committed-continuation)
  "Commit Goal complete, returning an owned handle or nil for a no-op."
  (che-goal--commit-mutation
   session (lambda (candidate) (che-goal--prepare-complete candidate goal-id expected-revision))
   committed-continuation))

(defun che-goal-cancel (session goal-id expected-revision &optional committed-continuation)
  "Commit Goal cancel, returning an owned handle or nil for a no-op."
  (che-goal--commit-mutation
   session (lambda (candidate) (che-goal--prepare-cancel candidate goal-id expected-revision))
   committed-continuation))

(defun che-goal-clear (session &optional committed-continuation)
  "Commit Goal clear, returning an owned handle or nil for a no-op."
  (che-goal--commit-mutation
   session (lambda (candidate) (che-goal--prepare-clear candidate ))
   committed-continuation))

(cl-defun che-goal--prepare-create
    (session objective success-criteria stopping-condition
             &key constraints non-goals sources verification-spec project-root
             metadata)
  "Create, select and persist a Goal contract for SESSION."
  (when-let ((current (che-goal-current session)))
    (unless (memq (che-goal-status current) che-goal-terminal-statuses)
      (signal 'che-goal-transition-invalid '("a non-terminal Goal is selected"))))
  (let* ((now (che-goal--now))
         (goal
          (che-goal-create-record
           :id (che-session-new-message-id "goal") :revision 1
           :session-id (che-session-id session) :project-root project-root
           :objective objective
           :success-criteria (che-goal--make-criteria success-criteria)
           :constraints (copy-sequence constraints)
           :non-goals (copy-sequence non-goals)
           :sources (copy-sequence sources)
           :stopping-condition stopping-condition
           :verification-spec
           (or verification-spec '((predicate . "all-required-criteria")))
           :status 'active :created-at now :updated-at now
           :progress-log nil :evidence nil :plan-ids nil :task-ids nil
           :metadata (copy-tree metadata))))
    (che-goal--assert-project-scope session goal)
    (che-goal-validate goal)
    (che-goal--replace session goal (che-goal-id goal))
    (che-goal--emit 'goal-created goal)
    (che-goal--emit 'goal-selected goal)
    goal))

(defun che-goal-find (session goal-id)
  "Return GOAL-ID stored in SESSION."
  (seq-find (lambda (goal) (equal goal-id (che-goal-id goal)))
            (che-goal--session-goals session)))

(defun che-goal-list (session)
  "Return SESSION Goal records newest first as copies."
  (mapcar #'che-goal--clone (che-goal--session-goals session)))

(defun che-goal-current (session)
  "Return SESSION's selected Goal."
  (let ((goals (che-goal--session-goals session)))
    (when-let ((id (che-session-metadata-get session 'selectedGoalId)))
      (seq-find (lambda (goal) (equal id (che-goal-id goal))) goals))))

(defun che-goal-project-in-scope-p (session goal)
  "Return non-nil when GOAL belongs to SESSION's current project scope."
  (let ((goal-root (che-goal-project-root goal))
        (session-root (che-session-working-directory session)))
    (or (null goal-root)
        (and session-root
             (equal (file-name-as-directory
                     (che-work-context--canonical-path goal-root))
                    (file-name-as-directory
                     (che-work-context--canonical-path session-root)))))))

(defun che-goal--assert-project-scope (session goal)
  "Signal when GOAL is outside SESSION's current project scope."
  (unless (che-goal-project-in-scope-p session goal)
    (signal 'che-goal-scope-mismatch nil))
  goal)

(defun che-goal--prepare-select (session goal-id)
  "Select GOAL-ID in SESSION."
  (let ((goal (or (che-goal-find session goal-id)
                  (signal 'che-goal-invalid '("unknown Goal")))))
    (che-goal--assert-project-scope session goal)
    (unless (equal goal-id (che-session-metadata-get session 'selectedGoalId))
      (che-goal--save session (che-goal--session-goals session) goal-id)
      (che-goal--emit 'goal-selected goal))
    goal))

(defun che-goal--check-revision (goal expected)
  "Refuse GOAL when EXPECTED is stale."
  (unless (= expected (che-goal-revision goal))
    (che-goal--emit 'goal-conflicted goal)
    (signal 'che-goal-stale-revision (list (che-goal-revision goal)))))

(defun che-goal--mutable-copy (session goal-id expected)
  "Return a mutable checked copy of GOAL-ID in SESSION."
  (let ((goal (che-goal--clone
               (or (che-goal-find session goal-id)
                   (signal 'che-goal-invalid '("unknown Goal"))))))
    (che-goal--assert-project-scope session goal)
    (che-goal--check-revision goal expected)
    (when (memq (che-goal-status goal) che-goal-terminal-statuses)
      (signal 'che-goal-transition-invalid '("terminal Goal cannot change")))
    goal))

(defun che-goal--criterion (goal criterion-id)
  "Return CRITERION-ID in GOAL or signal."
  (or (seq-find (lambda (criterion)
                  (equal criterion-id (che-goal-criterion-id criterion)))
                (che-goal-success-criteria goal))
      (signal 'che-goal-invalid '("unknown success criterion"))))

(defun che-goal--evidence-known-p (session id)
  "Return non-nil when ID is known and session-scoped."
  (che-work-plan-evidence-known-p
   (or che-goal--evidence-session che-work-plan--evidence-session session) nil id))

(defun che-goal--validate-evidence (session evidence)
  "Validate EVIDENCE for SESSION and return a de-duplicated copy."
  (unless (and evidence
               (<= (length evidence) che-goal-max-links)
               (seq-every-p (lambda (id)
                              (che-goal--evidence-known-p session id))
                            evidence))
    (signal 'che-goal-evidence-invalid '("Goal evidence is unknown")))
  (delete-dups (copy-sequence evidence)))

(defun che-goal--append-link (value values)
  "Return VALUES with VALUE appended once and bounded."
  (seq-take (delete-dups (append values (and value (list value))))
            che-goal-max-links))

(cl-defun che-goal--prepare-progress
    (session goal-id expected-revision
             &key checkpoint message criterion-id evidence plan-id task-id)
  "Record bounded progress against GOAL-ID at EXPECTED-REVISION."
  (let* ((goal (che-goal--mutable-copy session goal-id expected-revision))
         (now (che-goal--now))
         (known-evidence
          (and evidence (che-goal--validate-evidence session evidence))))
    (unless (eq (che-goal-status goal) 'active)
      (signal 'che-goal-transition-invalid '("only active Goal can progress")))
    (unless (or checkpoint message criterion-id known-evidence plan-id task-id)
      (signal 'che-goal-invalid '("empty Goal progress")))
    (when checkpoint
      (unless (che-goal--bounded-text-p checkpoint t)
        (signal 'che-goal-invalid '("invalid Goal checkpoint")))
      (setf (che-goal-current-checkpoint goal) checkpoint))
    (when message
      (unless (che-goal--bounded-text-p message t)
        (signal 'che-goal-invalid '("invalid Goal progress message"))))
    (when criterion-id
      (let ((criterion (che-goal--criterion goal criterion-id)))
        (unless known-evidence
          (signal 'che-goal-evidence-invalid
                  '("criterion satisfaction requires evidence")))
        (setf (che-goal-criterion-status criterion) 'satisfied
              (che-goal-criterion-evidence criterion) known-evidence
              (che-goal-criterion-satisfied-at criterion) now)))
    (setf (che-goal-evidence goal)
          (seq-take (delete-dups
                     (append (che-goal-evidence goal) known-evidence))
                    che-goal-max-links)
          (che-goal-plan-ids goal)
          (che-goal--append-link plan-id (che-goal-plan-ids goal))
          (che-goal-active-plan-id goal)
          (or plan-id (che-goal-active-plan-id goal))
          (che-goal-task-ids goal)
          (che-goal--append-link task-id (che-goal-task-ids goal))
          (che-goal-revision goal) (1+ expected-revision)
          (che-goal-updated-at goal) now)
    (che-goal--metadata-set goal 'needsAttention nil)
    (when (or checkpoint message criterion-id known-evidence plan-id task-id)
      (setf (che-goal-progress-log goal)
            (seq-take
             (cons `((revision . ,(che-goal-revision goal))
                     (at . ,now) (checkpoint . ,checkpoint)
                     (message . ,message) (criterionId . ,criterion-id)
                     (evidenceIds . ,(vconcat (or known-evidence nil)))
                     (planId . ,plan-id) (taskId . ,task-id))
                   (che-goal-progress-log goal))
             che-goal-max-progress-entries)))
    (che-goal-validate goal)
    (che-goal--replace session goal)
    (che-goal--emit
     'goal-progressed goal
     `((criterionId . ,criterion-id)
       (hasCheckpoint . ,(and checkpoint t))
       (planId . ,plan-id) (taskId . ,task-id)))
    goal))

(defun che-goal--prepare-mark-needs-attention (session reason)
  "Mark SESSION's active Goal as needing attention for bounded REASON."
  (when-let ((current (che-goal-current session)))
    (when (and (eq (che-goal-status current) 'active)
               (che-goal-project-in-scope-p session current))
      (unless (che-goal--bounded-text-p reason t)
        (signal 'che-goal-invalid '("invalid needs-attention reason")))
      (if (equal (che-goal--get (che-goal-metadata current) 'needsAttention)
                 reason)
          current
        (let ((goal (che-goal--clone current))
              (now (che-goal--now)))
          (che-goal--metadata-set goal 'needsAttention reason)
          (setf (che-goal-revision goal) (1+ (che-goal-revision current))
                (che-goal-updated-at goal) now)
          (che-goal--replace session goal)
          (che-goal--emit 'goal-continuation-budget-exhausted goal)
          goal)))))

(defun che-goal--prepare-link-plan (session plan-id &optional message)
  "Link PLAN-ID to SESSION's active Goal, if any."
  (when-let ((goal (che-goal-current session)))
    (when (and (eq (che-goal-status goal) 'active)
               (che-goal-project-in-scope-p session goal))
      (che-goal--prepare-progress
       session (che-goal-id goal) (che-goal-revision goal)
       :message (or message "A work plan was linked to this Goal.")
       :plan-id plan-id))))

(defun che-goal--prepare-link-task (session task-id)
  "Link TASK-ID to SESSION's active Goal, if any."
  (when-let ((goal (che-goal-current session)))
    (when (and (eq (che-goal-status goal) 'active)
               (che-goal-project-in-scope-p session goal))
      (che-goal--prepare-progress
       session (che-goal-id goal) (che-goal-revision goal)
       :message "A runtime task was linked to this Goal." :task-id task-id))))

(defun che-goal--prepare-pause (session goal-id expected-revision)
  "Pause GOAL-ID at EXPECTED-REVISION."
  (let* ((goal (che-goal--mutable-copy session goal-id expected-revision))
         (now (che-goal--now)))
    (unless (memq (che-goal-status goal) '(active blocked))
      (signal 'che-goal-transition-invalid '("Goal cannot be paused")))
    (setf (che-goal-status goal) 'paused
          (che-goal-paused-at goal) now
          (che-goal-revision goal) (1+ expected-revision)
          (che-goal-updated-at goal) now)
    (che-goal--replace session goal)
    (che-goal--emit 'goal-paused goal)
    goal))

(defun che-goal--prepare-resume (session goal-id expected-revision)
  "Resume paused or blocked GOAL-ID at EXPECTED-REVISION."
  (let* ((goal (che-goal--mutable-copy session goal-id expected-revision))
         (old-status (che-goal-status goal))
         (now (che-goal--now)))
    (unless (memq old-status '(paused blocked))
      (signal 'che-goal-transition-invalid '("Goal is not paused or blocked")))
    (setf (che-goal-status goal) 'active
          (che-goal-blocker-reason goal) nil
          (che-goal-unblock-condition goal) nil
          (che-goal-revision goal) (1+ expected-revision)
          (che-goal-updated-at goal) now)
    (che-goal--replace session goal)
    (che-goal--emit (if (eq old-status 'blocked)
                         'goal-unblocked 'goal-resumed)
                     goal)
    goal))

(defun che-goal--prepare-unblock (session goal-id expected-revision message evidence)
  "Unblock GOAL-ID with bounded MESSAGE and known session EVIDENCE.

Only a blocked Goal may change; paused Goals remain operator-controlled."
  (let* ((goal (che-goal--mutable-copy session goal-id expected-revision))
         (now (che-goal--now)))
    (unless (eq (che-goal-status goal) 'blocked)
      (signal 'che-goal-transition-invalid '("only blocked Goal can unblock")))
    (unless (che-goal--bounded-text-p message t)
      (signal 'che-goal-invalid '("unblock explanation is required")))
    (let ((known (che-goal--validate-evidence session evidence)))
      (setf (che-goal-status goal) 'active
            (che-goal-blocker-reason goal) nil
            (che-goal-unblock-condition goal) nil
            (che-goal-revision goal) (1+ expected-revision)
            (che-goal-updated-at goal) now
            (che-goal-evidence goal)
            (seq-take (delete-dups (append (che-goal-evidence goal) known))
                      che-goal-max-links)
            (che-goal-progress-log goal)
            (seq-take
             (cons `((revision . ,(che-goal-revision goal))
                     (at . ,now) (checkpoint . "Goal unblocked")
                     (message . ,message) (evidenceIds . ,(vconcat known)))
                   (che-goal-progress-log goal))
             che-goal-max-progress-entries))
      (che-goal-validate goal)
      (che-goal--replace session goal)
      (che-goal--emit 'goal-unblocked goal `((evidenceCount . ,(length known))))
      goal)))

(defun che-goal--prepare-block
    (session goal-id expected-revision reason unblock-condition)
  "Block GOAL-ID with REASON and UNBLOCK-CONDITION."
  (let* ((goal (che-goal--mutable-copy session goal-id expected-revision))
         (now (che-goal--now)))
    (unless (eq (che-goal-status goal) 'active)
      (signal 'che-goal-transition-invalid '("only active Goal can block")))
    (unless (and (che-goal--bounded-text-p reason t)
                 (che-goal--bounded-text-p unblock-condition t))
      (signal 'che-goal-invalid '("block reason and condition are required")))
    (setf (che-goal-status goal) 'blocked
          (che-goal-blocker-reason goal) reason
          (che-goal-unblock-condition goal) unblock-condition
          (che-goal-blocked-at goal) now
          (che-goal-revision goal) (1+ expected-revision)
          (che-goal-updated-at goal) now)
    (che-goal-validate goal)
    (che-goal--replace session goal)
    (che-goal--emit 'goal-blocked goal '((hasReason . t) (hasCondition . t)))
    goal))

(defun che-goal-completion-ready-p (session goal)
  "Return non-nil when GOAL deterministically satisfies its contract."
  (and (che-goal-project-in-scope-p session goal)
       (eq (che-goal--verification-predicate goal) 'all-required-criteria)
       (seq-every-p
        (lambda (criterion)
          (or (not (che-goal-criterion-required criterion))
              (and (eq (che-goal-criterion-status criterion) 'satisfied)
                   (che-goal-criterion-evidence criterion)
                   (seq-every-p
                    (lambda (id) (che-goal--evidence-known-p session id))
                    (che-goal-criterion-evidence criterion)))))
        (che-goal-success-criteria goal))))

(defun che-goal--prepare-complete (session goal-id expected-revision)
  "Complete GOAL-ID only when deterministic evidence satisfies it."
  (let* ((goal (che-goal--mutable-copy session goal-id expected-revision))
         (now (che-goal--now)))
    (unless (eq (che-goal-status goal) 'active)
      (signal 'che-goal-transition-invalid '("only active Goal can complete")))
    (unless (che-goal-completion-ready-p session goal)
      (che-goal--emit 'goal-completion-refused goal)
      (signal 'che-goal-evidence-invalid
              '("Goal stopping condition is not verified")))
    (setf (che-goal-status goal) 'completed
          (che-goal-completed-at goal) now
          (che-goal-revision goal) (1+ expected-revision)
          (che-goal-updated-at goal) now)
    (che-goal--replace session goal)
    (che-goal--emit 'goal-completed goal)
    goal))

(defun che-goal--prepare-cancel (session goal-id expected-revision)
  "Cancel GOAL-ID at EXPECTED-REVISION."
  (let* ((goal (che-goal--mutable-copy session goal-id expected-revision))
         (now (che-goal--now)))
    (setf (che-goal-status goal) 'cancelled
          (che-goal-revision goal) (1+ expected-revision)
          (che-goal-updated-at goal) now)
    (che-goal--replace session goal)
    (che-goal--emit 'goal-cancelled goal)
    goal))

(defun che-goal--prepare-clear (session)
  "Clear SESSION's selected Goal without deleting history."
  (let ((goal (che-goal-current session)))
    (when goal
      (che-goal--save session (che-goal--session-goals session) nil)
      (che-goal--emit 'goal-cleared goal))
    nil))

(defun che-goal-remaining-criteria (goal)
  "Return required unsatisfied criteria in GOAL."
  (seq-filter
   (lambda (criterion)
     (and (che-goal-criterion-required criterion)
          (not (eq (che-goal-criterion-status criterion) 'satisfied))))
   (che-goal-success-criteria goal)))

(defun che-goal-context-fragment (session &optional since-revision)
  "Return SESSION's selected Goal as one protected context fragment."
  (when-let* ((goal (che-goal-current session))
              ((memq (che-goal-status goal) '(active paused blocked))))
    (if (not (che-goal-project-in-scope-p session goal))
        (che-context-fragment-create
         :id (format "goal-scope-mismatch:%s:%d"
                     (che-goal-id goal) (che-goal-revision goal))
         :kind 'objective :authority 'runtime :source-kind 'goal
         :source-id (che-goal-id goal) :scope 'session
         :scope-id (che-session-id session)
         :priority 100 :residency 'protected :budget-policy 'preserve
         :payload "A selected Goal belongs to another project scope. Do not read, advance, resume, or complete it in this project."
         :status 'active
         :metadata `((revision . ,(che-goal-revision goal))
                     (scopeMismatch . t)))
      (let* ((remaining (che-goal-remaining-criteria goal))
           (recent-evidence
            (if since-revision
                (delete-dups
                 (apply
                  #'append
                  (mapcar
                   (lambda (entry)
                     (and (> (or (che-goal--get entry 'revision) 0)
                             since-revision)
                          (che-goal--list
                           (che-goal--get entry 'evidenceIds))))
                   (che-goal-progress-log goal))))
              (seq-take (reverse (che-goal-evidence goal)) 5)))
           (payload
            (string-join
             (delq
              nil
              (list
               (format "Goal %s revision %d [%s]: %s"
                       (che-goal-id goal) (che-goal-revision goal)
                       (che-goal-status goal) (che-goal-objective goal))
               (format "Stopping condition: %s"
                       (che-goal-stopping-condition goal))
               (and (che-goal-current-checkpoint goal)
                    (format "Current checkpoint: %s"
                            (che-goal-current-checkpoint goal)))
               (and remaining
                    (format "Remaining required criteria: %s"
                            (mapconcat #'che-goal-criterion-title
                                       (seq-take remaining 8) "; ")))
               (and recent-evidence
                    (format "Verified evidence: %s"
                            (mapconcat #'identity recent-evidence "; ")))
               (and (eq (che-goal-status goal) 'blocked)
                    (format "Blocker: %s\nUnblock condition: %s"
                            (che-goal-blocker-reason goal)
                            (che-goal-unblock-condition goal)))
               (and (eq (che-goal-status goal) 'paused)
                    "The user paused this Goal. Do not advance or resume it.")
               (when-let ((attention
                           (che-goal--get (che-goal-metadata goal)
                                           'needsAttention)))
                 (format "Needs attention: %s" attention))))
             "\n")))
      (che-context-fragment-create
       :id (format "goal-fragment:%s:%d"
                   (che-goal-id goal) (che-goal-revision goal))
       :kind 'objective :authority 'runtime :source-kind 'goal
       :source-id (che-goal-id goal) :scope 'session
       :scope-id (che-session-id session)
       :priority 100 :residency 'protected :budget-policy 'preserve
       :payload (truncate-string-to-width
                 payload che-goal-max-projection-chars nil nil t)
       :status 'active
       :metadata `((revision . ,(che-goal-revision goal))
                   (goalStatus . ,(symbol-name (che-goal-status goal)))))))))

(defun che-goal-ui-projection (session)
  "Return stable UI projection for SESSION's selected Goal."
  (when-let ((goal (che-goal-current session)))
    (let* ((in-scope (che-goal-project-in-scope-p session goal))
           (criteria (and in-scope (che-goal-success-criteria goal)))
           (satisfied (seq-count
                       (lambda (criterion)
                         (eq (che-goal-criterion-status criterion) 'satisfied))
                       criteria)))
      (list :id (che-goal-id goal) :revision (che-goal-revision goal)
            :status (che-goal-status goal)
            :scope-mismatch (not in-scope)
            :objective (if in-scope (che-goal-objective goal)
                         "Goal is outside the current project scope")
            :stopping-condition (and in-scope
                                     (che-goal-stopping-condition goal))
            :checkpoint (and in-scope (che-goal-current-checkpoint goal))
            :blocker-reason (and in-scope (che-goal-blocker-reason goal))
            :unblock-condition (and in-scope
                                    (che-goal-unblock-condition goal))
            :needs-attention
            (and in-scope
                 (che-goal--get (che-goal-metadata goal) 'needsAttention))
            :satisfied satisfied :total (length criteria)
            :remaining (and in-scope
                            (mapcar #'che-goal-criterion-title
                                    (che-goal-remaining-criteria goal)))
            :active-plan-id (and in-scope
                                 (che-goal-active-plan-id goal))))))

(provide 'che-goal)
;;; che-goal.el ends here
