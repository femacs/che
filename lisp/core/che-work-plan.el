;;; che-work-plan.el --- Durable Agent work plans -*- lexical-binding: t -*-

;; Copyright (C) 2026 che contributors
;; License: 1PL (One Public License) - https://license.pub/1pl/

;;; Commentary:

;; Ordered TODO state belongs to the session and foreground task.  This module
;; owns the durable state machine, evidence links, mutation gate and bounded
;; projections; the chat UI only renders its public projection.

;;; Code:

(require 'cl-lib)
(require 'json)
(require 'seq)
(require 'subr-x)
(require 'che-event)
(require 'che-requirement)
(require 'che-session)
(require 'che-work-context)

(declare-function che-task-get "che-task" (id))
(declare-function che-checkpoint-get "che-checkpoint" (id &optional session-id))
(declare-function che-code-verify-get "che-code-verify" (id))
(declare-function che-execution-get "che-execution" (id))
(declare-function che-session-wire-read-all "che-session-wire" (session-id &optional kinds))
(declare-function che-tool-caller-call-tool "che-tool-caller" (call))
(defvar che-execution-current-context)
(declare-function che-forged-tool-effects "che-tool-forge" (tool))
(declare-function che-task-id "che-task" (task))
(declare-function che-task-parent-id "che-task" (task))
(declare-function che-task-session-id "che-task" (task))
(declare-function che-checkpoint-session-id "che-checkpoint" (checkpoint))
(declare-function che-code-verify-result-session-id "che-code-verify" (result))
(declare-function che-code-verify-result-task-id "che-code-verify" (result))
(declare-function che-execution-record-request "che-execution" (record))
(declare-function che-execution-request-session-id "che-execution" (request))
(declare-function che-execution-request-task-id "che-execution" (request))
(declare-function che-goal--prepare-link-plan "che-goal"
                  (session plan-id &optional message))

(defgroup che-work-plan nil
  "Durable plans for substantial Agent work."
  :group 'chat)

(defcustom che-work-plan-max-plans 32
  "Maximum retained plans in one session."
  :type 'integer :group 'che-work-plan)

(defcustom che-work-plan-max-items 64
  "Maximum items in one plan."
  :type 'integer :group 'che-work-plan)

(defcustom che-work-plan-max-text-chars 8192
  "Maximum objective, title, acceptance or blocker text size."
  :type 'integer :group 'che-work-plan)

(defcustom che-work-plan-max-projection-chars 2000
  "Maximum characters projected from one active plan into a request."
  :type 'integer :group 'che-work-plan)

(defconst che-work-plan-statuses '(active completed blocked cancelled))
(defconst che-work-plan-item-statuses
  '(pending in-progress completed blocked skipped))

(define-error 'che-work-plan-invalid "Invalid work plan")
(define-error 'che-work-plan-stale-revision "Stale work plan revision")

(cl-defstruct
    (che-work-plan-item
     (:constructor che-work-plan-item-create
                   (&key id title order (status 'pending) dependencies
                         acceptance evidence started-at completed-at
                         blocker-reason metadata)))
  id title order status dependencies acceptance evidence
  started-at completed-at blocker-reason metadata)

(cl-defstruct
    (che-work-plan
     (:constructor che-work-plan-create-record
                   (&key id (revision 1) session-id task-id objective
                         (status 'active) items created-at
                         updated-at completed-at metadata)))
  id revision session-id task-id objective status items
  created-at updated-at completed-at metadata)

(defvar che-work-plan-evidence-resolver-functions nil
  "Functions called with SESSION, TASK-ID and EVIDENCE-ID.")

(defvar che-work-plan--runtime-id
  (format "runtime-%s-%06x" (round (* 1000 (float-time))) (random #x1000000))
  "Identity of this Emacs runtime for interrupted-item recovery.")

(defun che-work-plan--now ()
  "Return Unix time in milliseconds."
  (round (* 1000 (float-time))))

(defun che-work-plan--closed-symbol (value allowed field)
  "Decode VALUE through ALLOWED or reject FIELD."
  (let* ((name (cond ((symbolp value) (symbol-name value))
                     ((stringp value) value)))
         (result (and name
                      (seq-find (lambda (candidate)
                                  (equal name (symbol-name candidate)))
                                allowed))))
    (or result
        (signal 'che-work-plan-invalid
                (list (format "invalid %s" field))))))

(defun che-work-plan--get (object key)
  "Return KEY from decoded alist OBJECT."
  (or (cdr (assoc key object))
      (and (symbolp key) (cdr (assoc (symbol-name key) object)))))

(defun che-work-plan--list (value)
  "Return vector or list VALUE as a list."
  (cond ((vectorp value) (append value nil))
        ((listp value) value)
        (t nil)))

(defun che-work-plan--durable-array (value field)
  "Decode the exact JSON array VALUE for FIELD."
  (unless (vectorp value)
    (signal 'che-work-plan-invalid
            (list (format "invalid %s array" field))))
  (append value nil))

(defun che-work-plan--bounded-text-p (value &optional required)
  "Return non-nil when VALUE is bounded text, honoring REQUIRED."
  (and (or (not required) (and (stringp value) (not (string-empty-p value))))
       (or (null value)
           (and (stringp value)
                (<= (length value) che-work-plan-max-text-chars)))))

(defconst che-work-plan--item-keys
  '(id title order status dependencies acceptance evidence startedAt completedAt
    blockerReason metadata)
  "Exact fields in one durable work-plan item.")

(defconst che-work-plan--record-keys
  '(id revision sessionId taskId objective status items createdAt updatedAt
    completedAt metadata)
  "Exact fields in one durable work-plan record.")

(defun che-work-plan--assert-keys (data expected label)
  "Require DATA to contain exactly EXPECTED field names for LABEL."
  (unless (and (proper-list-p data) (seq-every-p #'consp data))
    (signal 'che-work-plan-invalid (list (format "invalid %s" label))))
  (let ((actual (mapcar #'car data)))
    (unless (and (seq-every-p #'symbolp actual)
                 (= (length actual) (length expected))
                 (= (length actual)
                    (length (delete-dups (copy-sequence actual))))
                 (null (cl-set-exclusive-or actual expected :test #'eq)))
      (signal 'che-work-plan-invalid
              (list (format "invalid %s fields" label)))))
  data)

(defun che-work-plan--item-to-alist (item)
  "Return JSON-safe representation of ITEM."
  `((id . ,(che-work-plan-item-id item))
    (title . ,(che-work-plan-item-title item))
    (order . ,(che-work-plan-item-order item))
    (status . ,(symbol-name (che-work-plan-item-status item)))
    (dependencies . ,(vconcat (or (che-work-plan-item-dependencies item) nil)))
    (acceptance . ,(che-work-plan-item-acceptance item))
    (evidence . ,(vconcat (or (che-work-plan-item-evidence item) nil)))
    (startedAt . ,(che-work-plan-item-started-at item))
    (completedAt . ,(che-work-plan-item-completed-at item))
    (blockerReason . ,(che-work-plan-item-blocker-reason item))
    (metadata . ,(che-work-plan-item-metadata item))))

(defun che-work-plan--item-from-alist (data)
  "Decode plan item DATA."
  (che-work-plan--assert-keys data che-work-plan--item-keys "work-plan item")
  (che-work-plan-item-create
   :id (alist-get 'id data)
   :title (alist-get 'title data)
   :order (alist-get 'order data)
   :status (che-work-plan--closed-symbol
            (alist-get 'status data) che-work-plan-item-statuses "item status")
   :dependencies (che-work-plan--durable-array
                  (alist-get 'dependencies data) "dependencies")
   :acceptance (alist-get 'acceptance data)
   :evidence (che-work-plan--durable-array
              (alist-get 'evidence data) "evidence")
   :started-at (alist-get 'startedAt data)
   :completed-at (alist-get 'completedAt data)
   :blocker-reason (alist-get 'blockerReason data)
   :metadata (alist-get 'metadata data)))

(defun che-work-plan-to-alist (plan)
  "Return JSON-safe representation of PLAN."
  `((id . ,(che-work-plan-id plan))
    (revision . ,(che-work-plan-revision plan))
    (sessionId . ,(che-work-plan-session-id plan))
    (taskId . ,(che-work-plan-task-id plan))
    (objective . ,(che-work-plan-objective plan))
    (status . ,(symbol-name (che-work-plan-status plan)))
    (items . ,(vconcat (mapcar #'che-work-plan--item-to-alist
                               (che-work-plan-items plan))))
    (createdAt . ,(che-work-plan-created-at plan))
    (updatedAt . ,(che-work-plan-updated-at plan))
    (completedAt . ,(che-work-plan-completed-at plan))
    (metadata . ,(che-work-plan-metadata plan))))

(defun che-work-plan-from-alist (data)
  "Decode and validate plan DATA."
  (che-work-plan--assert-keys data che-work-plan--record-keys "work-plan record")
  (che-work-plan-validate
   (che-work-plan-create-record
    :id (alist-get 'id data)
    :revision (alist-get 'revision data)
    :session-id (alist-get 'sessionId data)
    :task-id (alist-get 'taskId data)
    :objective (alist-get 'objective data)
    :status (che-work-plan--closed-symbol
             (alist-get 'status data) che-work-plan-statuses "plan status")
    :items (mapcar #'che-work-plan--item-from-alist
                   (che-work-plan--durable-array
                    (alist-get 'items data) "items"))
    :created-at (alist-get 'createdAt data)
    :updated-at (alist-get 'updatedAt data)
    :completed-at (alist-get 'completedAt data)
    :metadata (alist-get 'metadata data))))

(defun che-work-plan--metadata-value (plan key)
  "Return KEY from PLAN metadata."
  (che-work-plan--get (che-work-plan-metadata plan) key))

(defun che-work-plan--metadata-set (plan key value)
  "Set KEY to VALUE in PLAN metadata."
  (setf (che-work-plan-metadata plan)
        (cons (cons key value)
              (assq-delete-all key (copy-tree
                                    (or (che-work-plan-metadata plan) nil))))))

(defun che-work-plan--validate-dag (items)
  "Refuse missing dependencies and cycles in ITEMS."
  (let ((table (make-hash-table :test 'equal))
        (state (make-hash-table :test 'equal)))
    (dolist (item items)
      (when (gethash (che-work-plan-item-id item) table)
        (signal 'che-work-plan-invalid '("duplicate item id")))
      (puthash (che-work-plan-item-id item) item table))
    (cl-labels
        ((visit (id)
           (pcase (gethash id state)
             ('visiting (signal 'che-work-plan-invalid '("dependency cycle")))
             ('done nil)
             (_
              (let ((item (gethash id table)))
                (unless item
                  (signal 'che-work-plan-invalid '("missing dependency")))
                (puthash id 'visiting state)
                (dolist (dependency (che-work-plan-item-dependencies item))
                  (visit dependency))
                (puthash id 'done state))))))
      (maphash (lambda (id _item) (visit id)) table))))

(defun che-work-plan-validate (plan)
  "Validate and return PLAN without consulting evidence stores."
  (unless (and (che-work-plan-p plan)
               (stringp (che-work-plan-id plan))
               (not (string-empty-p (che-work-plan-id plan)))
               (stringp (che-work-plan-session-id plan))
               (not (string-empty-p (che-work-plan-session-id plan)))
               (or (null (che-work-plan-task-id plan))
                   (and (stringp (che-work-plan-task-id plan))
                        (not (string-empty-p (che-work-plan-task-id plan)))))
               (integerp (che-work-plan-revision plan))
               (> (che-work-plan-revision plan) 0)
               (che-work-plan--bounded-text-p
                (che-work-plan-objective plan) t)
               (memq (che-work-plan-status plan) che-work-plan-statuses)
               (integerp (che-work-plan-created-at plan))
               (>= (che-work-plan-created-at plan) 0)
               (integerp (che-work-plan-updated-at plan))
               (>= (che-work-plan-updated-at plan)
                   (che-work-plan-created-at plan))
               (or (null (che-work-plan-completed-at plan))
                   (and (integerp (che-work-plan-completed-at plan))
                        (>= (che-work-plan-completed-at plan)
                            (che-work-plan-created-at plan)))))
    (signal 'che-work-plan-invalid '("invalid plan header")))
  (let ((items (che-work-plan-items plan)))
    (when (> (length items) che-work-plan-max-items)
      (signal 'che-work-plan-invalid '("too many plan items")))
    (when (and (eq (che-work-plan-status plan) 'active) (null items))
      (signal 'che-work-plan-invalid '("active plan has no items")))
    (dolist (item items)
      (unless (and (stringp (che-work-plan-item-id item))
                   (not (string-empty-p (che-work-plan-item-id item)))
                   (che-work-plan--bounded-text-p
                    (che-work-plan-item-title item) t)
                   (integerp (che-work-plan-item-order item))
                   (>= (che-work-plan-item-order item) 0)
                   (memq (che-work-plan-item-status item)
                         che-work-plan-item-statuses)
                   (seq-every-p
                    (lambda (id) (and (stringp id) (not (string-empty-p id))))
                    (che-work-plan-item-dependencies item))
                   (seq-every-p
                    (lambda (id) (and (stringp id) (not (string-empty-p id))))
                    (che-work-plan-item-evidence item))
                   (che-work-plan--bounded-text-p
                    (che-work-plan-item-acceptance item))
                   (che-work-plan--bounded-text-p
                    (che-work-plan-item-blocker-reason item))
                   (or (null (che-work-plan-item-started-at item))
                       (and (integerp (che-work-plan-item-started-at item))
                            (>= (che-work-plan-item-started-at item) 0)))
                   (or (null (che-work-plan-item-completed-at item))
                       (and (integerp (che-work-plan-item-completed-at item))
                            (>= (che-work-plan-item-completed-at item) 0))))
        (signal 'che-work-plan-invalid '("invalid plan item")))
      (when (and (eq (che-work-plan-item-status item) 'completed)
                 (null (che-work-plan-item-evidence item)))
        (signal 'che-work-plan-invalid '("completed item has no evidence")))
      (when (and (eq (che-work-plan-item-status item) 'blocked)
                 (string-empty-p
                  (or (che-work-plan-item-blocker-reason item) "")))
        (signal 'che-work-plan-invalid '("blocked item has no reason"))))
    (when (> (seq-count (lambda (item)
                          (eq (che-work-plan-item-status item) 'in-progress))
                        items)
             1)
      (signal 'che-work-plan-invalid '("multiple in-progress items")))
    (che-work-plan--validate-dag items))
  plan)

(defun che-work-plan--session-plans (session)
  "Return every decoded plan stored in SESSION."
  (mapcar #'che-work-plan-from-alist
          (che-work-plan--list
           (che-session-metadata-get session 'workPlans))))

(defun che-work-plan--save (session plans active-id)
  "Atomically project PLANS and ACTIVE-ID into SESSION metadata."
  (setq plans
        (seq-take
         (sort plans (lambda (left right)
                       (> (or (che-work-plan-updated-at left) 0)
                          (or (che-work-plan-updated-at right) 0))))
         che-work-plan-max-plans))
  (che-session-metadata-set
   session 'workPlans (vconcat (mapcar #'che-work-plan-to-alist plans)))
  (che-session-metadata-set session 'activeWorkPlanId active-id)
  (setf (che-session-updated-at session) (current-time))
  plans)

(defun che-work-plan--replace (session plan)
  "Persist PLAN in SESSION and return it."
  (let* ((plans (che-work-plan--session-plans session))
         (rest (cl-remove (che-work-plan-id plan) plans
                          :key #'che-work-plan-id :test #'equal)))
    (che-work-plan--save session (cons plan rest) (che-work-plan-id plan))
    plan))

(defun che-work-plan--emit (type plan &optional item extra)
  "Emit bounded TYPE facts for PLAN, ITEM and EXTRA."
  (che-event-emit
   type :session-id (che-work-plan-session-id plan)
   :task-id (che-work-plan-task-id plan) :source 'work-plan
   :subject plan
   :payload
   (append
    `((planId . ,(che-work-plan-id plan))
      (revision . ,(che-work-plan-revision plan))
      (status . ,(symbol-name (che-work-plan-status plan)))
      (itemCount . ,(length (che-work-plan-items plan))))
    (when item
      `((itemId . ,(che-work-plan-item-id item))
        (itemStatus . ,(symbol-name (che-work-plan-item-status item)))
        (evidenceIds . ,(vconcat (or (che-work-plan-item-evidence item) nil)))))
    extra)))

(defun che-work-plan--notify-goal (session plan event)
  "Record PLAN lifecycle EVENT in SESSION's selected Goal, if active."
  (when (fboundp 'che-goal--prepare-link-plan)
    (che-goal--prepare-link-plan
     session (che-work-plan-id plan)
     (format "Work plan lifecycle event: %s at revision %d."
             event (che-work-plan-revision plan)))))

(defun che-work-plan--active-task-id (session)
  "Return SESSION's foreground task id."
  (or (che-session-metadata-get session 'activeTaskId)
      (che-session-metadata-get session 'parentTaskId)))

(defun che-work-plan--make-items (items)
  "Normalize decoded item descriptions ITEMS."
  (cl-loop for data in items
           for order from 0
           collect
           (che-work-plan-item-create
            :id (or (che-work-plan--get data 'id)
                    (che-session-new-message-id "plan-item"))
            :title (che-work-plan--get data 'title)
            :order order :status 'pending
            :dependencies
            (che-work-plan--list (che-work-plan--get data 'dependencies))
            :acceptance (che-work-plan--get data 'acceptance)
            :evidence nil :metadata (che-work-plan--get data 'metadata))))

(defvar che-work-plan--evidence-session nil
  "Canonical evidence owner while a detached Plan candidate is prepared.")

(defun che-work-plan--commit-mutation (session prepare continuation)
  "Prepare a detached Plan mutation, publish its events after ACK, then continue."
  (unless (or (null continuation) (functionp continuation))
    (signal 'che-work-plan-invalid '("invalid plan continuation")))
  (let* ((store (che-session-storage session))
         (predecessor (che-session--owned-predecessor store))
         (source (if predecessor
                     (plist-get (che-session-store-candidate-sealed predecessor) :session)
                   session))
         ;; Plan preparation mutates metadata only.  Borrow the transcript for
         ;; reads here; the Session writer still captures and checks its source.
         (candidate (copy-che-session source))
         (emit (symbol-function 'che-event-emit))
         events plan)
    (setf (che-session-metadata candidate)
          (che-session-store--copy-detached (che-session-metadata source)))
    (let ((che-session-auto-save nil)
          (che-work-plan--evidence-session session))
      (cl-letf (((symbol-function 'che-event-emit)
                 (lambda (&rest arguments)
                   (push (che-session-store--copy-detached arguments) events))))
        (setq plan (funcall prepare candidate))))
    (unless (equal (che-session-metadata source)
                   (che-session-metadata candidate))
      (setq plan (and plan (che-work-plan--clone plan))
            events (nreverse events))
      (che-session-update-metadata-async
       session (che-session-metadata candidate)
       (seq-remove (lambda (key) (assq key (che-session-metadata candidate)))
                   (mapcar #'car (che-session-metadata source)))
       (lambda (&rest _args)
         (dolist (event events) (apply emit event))
         (when continuation
           (funcall continuation (and plan (che-work-plan--clone plan)))))))))

(cl-defun che-work-plan-create
    (session objective items &key task-id
             (work-target-id nil supplied-target-p) metadata
             start-first-ready committed-continuation)
  "Commit a new Plan, optionally activating its first item in the same transaction."
  (che-work-plan--commit-mutation
   session
   (lambda (candidate)
     (let ((plan (apply #'che-work-plan--prepare-create candidate objective items
                        :task-id task-id :metadata metadata
                        (when supplied-target-p (list :work-target-id work-target-id)))))
       (if start-first-ready
           (che-work-plan--prepare-start-first-ready
            candidate (che-work-plan-id plan) (che-work-plan-revision plan))
         plan)))
   committed-continuation))

(cl-defun che-work-plan-transition-item
    (session plan-id revision item-id status &key evidence blocker-reason committed-continuation)
  "Commit an item transition, returning an owned storage handle."
  (che-work-plan--commit-mutation
   session (lambda (candidate)
             (che-work-plan--prepare-transition-item
              candidate plan-id revision item-id status :evidence evidence :blocker-reason blocker-reason))
   committed-continuation))

(defun che-work-plan-start-first-ready (session plan-id revision &optional continuation)
  "Commit the earliest ready item activation."
  (che-work-plan--commit-mutation
   session (lambda (candidate) (che-work-plan--prepare-start-first-ready candidate plan-id revision))
   continuation))

(defun che-work-plan-resume (session plan-id revision &optional continuation)
  "Commit a blocked Plan's resumption."
  (che-work-plan--commit-mutation
   session (lambda (candidate) (che-work-plan--prepare-resume candidate plan-id revision)) continuation))

(defun che-work-plan-cancel (session plan-id revision &optional continuation)
  "Commit Plan cancellation."
  (che-work-plan--commit-mutation
   session (lambda (candidate) (che-work-plan--prepare-cancel candidate plan-id revision)) continuation))

(defun che-work-plan-append-requirement (session plan-id revision intake &optional continuation)
  "Commit an admitted requirement, or return nil for an exact unchanged retry."
  (che-work-plan--commit-mutation
   session (lambda (candidate) (che-work-plan--prepare-append-requirement candidate plan-id revision intake))
   continuation))

(cl-defun che-work-plan-update-future
    (session plan-id revision items &key objective committed-continuation)
  "Commit a replacement of unstarted Plan items."
  (che-work-plan--commit-mutation
   session (lambda (candidate) (che-work-plan--prepare-update-future
                               candidate plan-id revision items :objective objective))
   committed-continuation))

(defun che-work-plan-recover-current (session &optional continuation)
  "Commit interrupted Plan recovery, or return nil when no mutation is needed."
  (che-work-plan--commit-mutation session #'che-work-plan--prepare-recover-current continuation))

(cl-defun che-work-plan--prepare-create
    (session objective items
             &key task-id
             (work-target-id nil work-target-id-supplied-p)
             metadata)
  "Create and persist a plan for SESSION."
  (let* ((now (che-work-plan--now))
         (plan
          (che-work-plan-create-record
           :id (che-session-new-message-id "work-plan")
           :session-id (che-session-id session)
           :task-id (or task-id (che-work-plan--active-task-id session))
           :objective objective
           :status 'active :items (che-work-plan--make-items items)
           :created-at now :updated-at now
           :metadata
           (append
            (list (cons 'runtimeId che-work-plan--runtime-id))
            (when-let* ((target-id
                         (if work-target-id-supplied-p
                             work-target-id
                           (che-session-metadata-get
                            session 'activeWorkTargetId))))
              (list (cons 'workTargetId target-id)))
            (copy-tree metadata)))))
    (che-work-plan-validate plan)
    (when-let ((current (che-work-plan-current session)))
      (when (and (eq (che-work-plan-status current) 'active)
                 (not (and (che-work-plan-task-id current)
                           (che-work-plan-task-id plan)
                           (not (equal (che-work-plan-task-id current)
                                       (che-work-plan-task-id plan)))
                           (fboundp 'che-task-get)
                           (when-let* ((owner (che-task-get (che-work-plan-task-id current))))
                             (and (equal (che-task-session-id owner) (che-session-id session))
                                  (che-task-terminal-p owner))))))
        (signal 'che-work-plan-invalid '("an active plan already exists"))))
    (che-work-plan--replace session plan)
    (che-work-plan--emit 'plan-created plan)
    (che-work-plan--notify-goal session plan 'created)
    plan))

(defun che-work-plan-find (session plan-id)
  "Return PLAN-ID stored in SESSION."
  (seq-find (lambda (plan) (equal plan-id (che-work-plan-id plan)))
            (che-work-plan--session-plans session)))

(defun che-work-plan-list (session)
  "Return SESSION plans newest first as immutable decoded records."
  (mapcar #'che-work-plan--clone (che-work-plan--session-plans session)))

(defun che-work-plan--same-task-p (left right)
  "Return non-nil when task identifiers LEFT and RIGHT have the same scope."
  (equal left right))

(defun che-work-plan--recover (session plan)
  "Block an interrupted active item in PLAN after restart."
  (when (and (eq (che-work-plan-status plan) 'active)
             (not (equal (che-work-plan--metadata-value plan 'runtimeId)
                         che-work-plan--runtime-id)))
    (when-let ((item (seq-find
                      (lambda (candidate)
                        (eq (che-work-plan-item-status candidate) 'in-progress))
                      (che-work-plan-items plan))))
      (setf (che-work-plan-item-status item) 'blocked
            (che-work-plan-item-blocker-reason item) "interrupted"
            (che-work-plan-status plan) 'blocked
            (che-work-plan-revision plan) (1+ (che-work-plan-revision plan))
            (che-work-plan-updated-at plan) (che-work-plan--now))
      (che-work-plan--metadata-set plan 'runtimeId che-work-plan--runtime-id)
      (che-work-plan--replace session plan)
      (che-work-plan--emit 'plan-item-blocked plan item
                            '((reason . "interrupted")))
      (che-work-plan--notify-goal session plan 'interrupted)))
  plan)

(defun che-work-plan-current (session)
  "Return SESSION's selected plan without changing durable state."
  (when-let* ((id (che-session-metadata-get session 'activeWorkPlanId))
              (plan (che-work-plan-find session id)))
    plan))

(defun che-work-plan--prepare-recover-current (session)
  "Apply restart recovery to SESSION's selected plan and return it.

Recovery is an explicit lifecycle mutation.  Read paths such as context and UI
projection must never change the plan revision as a side effect."
  (when-let ((plan (che-work-plan-current session)))
    (che-work-plan--recover session plan)))

(defun che-work-plan--clone (plan)
  "Return a deep copy of PLAN."
  (che-work-plan-from-alist (che-work-plan-to-alist plan)))

(defun che-work-plan--item (plan item-id)
  "Return ITEM-ID from PLAN or signal."
  (or (seq-find (lambda (item)
                  (equal item-id (che-work-plan-item-id item)))
                (che-work-plan-items plan))
      (signal 'che-work-plan-invalid '("unknown plan item"))))

(defun che-work-plan--check-revision (plan expected)
  "Refuse mutations of PLAN from another Task or a stale EXPECTED revision."
  (let ((task (plist-get (and (boundp 'che-execution-current-context)
                              che-execution-current-context) :task-id))
        (owner (che-work-plan-task-id plan)))
    (when (and task owner (not (equal task owner)))
      (signal 'che-work-plan-invalid
              (list (format
                     "Plan is owned by Task %s, not current Task %s. Create a Plan for the current Task or continue the owning Task; replacing Evidence IDs cannot change ownership."
                     owner task)))))
  (unless (= expected (che-work-plan-revision plan))
    (che-work-plan--emit 'plan-revision-conflict plan)
    (signal 'che-work-plan-stale-revision
            (list (che-work-plan-revision plan)))))

(defun che-work-plan--dependencies-ready-p (plan item)
  "Return non-nil when ITEM dependencies in PLAN are terminal-success."
  (seq-every-p
   (lambda (id)
     (memq (che-work-plan-item-status (che-work-plan--item plan id))
           '(completed skipped)))
   (che-work-plan-item-dependencies item)))

(defun che-work-plan--evidence-syntax-p (id)
  "Return non-nil when evidence ID is bounded and namespaced."
  (and (stringp id) (<= (length id) 256)
       (string-match-p "\\`[[:alnum:]][[:alnum:]_.:-]+\\'" id)))

(defun che-work-plan--evidence-scope-p
    (session task-id record-session-id record-task-id)
  "Return non-nil when one evidence record belongs to SESSION and TASK-ID."
  (and (equal record-session-id (che-session-id session))
       (or (null task-id) (null record-task-id)
           (equal task-id record-task-id))))

(defun che-work-plan--default-evidence-known-p (session task-id id)
  "Resolve ID through existing runtime stores for SESSION."
  (or (and (fboundp 'che-task-get)
           (when-let ((task (ignore-errors (che-task-get id))))
             (and (che-work-plan--evidence-scope-p
                   session task-id (che-task-session-id task)
                   (che-task-id task))
                  (or (null task-id)
                      (equal task-id (che-task-id task))
                      (equal task-id (che-task-parent-id task))))))
      (and (fboundp 'che-checkpoint-get)
           (when-let ((checkpoint
                       (ignore-errors
                         (che-checkpoint-get id (che-session-id session)))))
             (che-work-plan--evidence-scope-p
              session task-id (che-checkpoint-session-id checkpoint) nil)))
      (and (fboundp 'che-code-verify-get)
           (when-let ((result (ignore-errors (che-code-verify-get id))))
             (che-work-plan--evidence-scope-p
              session task-id (che-code-verify-result-session-id result)
              (che-code-verify-result-task-id result))))
      (and (fboundp 'che-execution-get)
           (when-let* ((record (ignore-errors (che-execution-get id)))
                       (request (che-execution-record-request record)))
             (che-work-plan--evidence-scope-p
              session task-id (che-execution-request-session-id request)
              (che-execution-request-task-id request))))
      (and (fboundp 'che-session-wire-read-all)
           (seq-some
            (lambda (record)
              (let ((record-task-id
                     (or (che-work-plan--get record 'agent_task_id)
                         (che-work-plan--get record 'task_id))))
                (and (equal id (or (che-work-plan--get record 'event_id)
                                   (che-work-plan--get record 'id)))
                     (or (null task-id)
                         (null record-task-id)
                         (equal task-id record-task-id)))))
            (ignore-errors
              (che-session-wire-read-all (che-session-id session)))))))

(defun che-work-plan-evidence-known-p (session task-id id)
  "Return non-nil when ID resolves for SESSION and TASK-ID."
  (and (che-work-plan--evidence-syntax-p id)
       (or (che-work-plan--default-evidence-known-p session task-id id)
           (seq-some (lambda (resolver)
                       (funcall resolver session task-id id))
                     che-work-plan-evidence-resolver-functions))))

(defun che-work-plan--finalize-if-done (plan)
  "Complete PLAN when every item is completed or skipped."
  (when (and (che-work-plan-items plan)
             (seq-every-p
              (lambda (item)
                (memq (che-work-plan-item-status item) '(completed skipped)))
              (che-work-plan-items plan)))
    (setf (che-work-plan-status plan) 'completed
          (che-work-plan-completed-at plan) (che-work-plan--now)))
  plan)

(cl-defun che-work-plan--prepare-transition-item
    (session plan-id expected-revision item-id status
             &key evidence blocker-reason)
  "Transition ITEM-ID in PLAN-ID using EXPECTED-REVISION."
  (let* ((original (or (che-work-plan-find session plan-id)
                       (signal 'che-work-plan-invalid '("unknown plan"))))
         (plan (che-work-plan--clone original)))
    (che-work-plan--check-revision plan expected-revision)
    (when (memq (che-work-plan-status plan) '(completed cancelled))
      (signal 'che-work-plan-invalid '("terminal plan cannot change")))
    (let* ((item (che-work-plan--item plan item-id))
           (old (che-work-plan-item-status item))
           (now (che-work-plan--now))
           next)
      (unless (memq status che-work-plan-item-statuses)
        (signal 'che-work-plan-invalid '("invalid item status")))
      (pcase status
        ('in-progress
         (unless (and (eq old 'pending)
                      (che-work-plan--dependencies-ready-p plan item)
                      (not (seq-some
                            (lambda (other)
                              (and (not (eq other item))
                                   (eq (che-work-plan-item-status other)
                                       'in-progress)))
                            (che-work-plan-items plan))))
           (signal 'che-work-plan-invalid '("item cannot start")))
         (setf (che-work-plan-item-started-at item) now
               (che-work-plan-item-blocker-reason item) nil
               (che-work-plan-status plan) 'active))
       ('completed
         (unless (eq old 'in-progress)
           (signal 'che-work-plan-invalid '("only active item can complete")))
         (let ((unknown
                (seq-remove
                 (lambda (id)
                   (che-work-plan-evidence-known-p
                    (or che-work-plan--evidence-session session)
                    (che-work-plan-task-id plan) id))
                 evidence)))
           (unless (and evidence (null unknown))
             (signal
              'che-work-plan-invalid
              (list
               (if unknown
                   (format
                    "completion evidence unknown: %s; use exact evidenceId from a successful tool result"
                    (string-join (seq-take unknown 5) ", "))
                 "completion evidence required; use exact evidenceId from a successful tool result")))))
         (setf (che-work-plan-item-evidence item) (delete-dups evidence)
               (che-work-plan-item-completed-at item) now
               (che-work-plan-item-metadata item)
               (cons (cons 'completedRevision (1+ expected-revision))
                     (assq-delete-all
                      'completedRevision
                      (copy-tree
                       (or (che-work-plan-item-metadata item) nil))))))
        ('blocked
         (unless (and (memq old '(pending in-progress))
                      (che-work-plan--bounded-text-p blocker-reason t))
           (signal 'che-work-plan-invalid '("blocker reason required")))
         (setf (che-work-plan-item-blocker-reason item) blocker-reason
               (che-work-plan-status plan) 'blocked))
        ('skipped
         (unless (eq old 'pending)
           (signal 'che-work-plan-invalid '("only pending item can skip"))))
        (_ (signal 'che-work-plan-invalid '("use resume for pending"))))
      (setf (che-work-plan-item-status item) status
            (che-work-plan-revision plan) (1+ expected-revision)
            (che-work-plan-updated-at plan) now)
      (when (and (eq status 'completed)
                 (eq (che-work-plan-status plan) 'active))
        (setq next
              (seq-find
               (lambda (candidate)
                 (and (eq (che-work-plan-item-status candidate) 'pending)
                      (che-work-plan--dependencies-ready-p plan candidate)))
               (che-work-plan-items plan)))
        (when next
          (setf (che-work-plan-item-status next) 'in-progress
                (che-work-plan-item-started-at next) now
                (che-work-plan-item-blocker-reason next) nil)))
      (che-work-plan--finalize-if-done plan)
      (che-work-plan-validate plan)
      (che-work-plan--replace session plan)
      (che-work-plan--emit
       (pcase status
         ('in-progress 'plan-item-started)
         ('completed 'plan-item-completed)
         ('blocked 'plan-item-blocked)
         ('skipped 'plan-item-skipped))
       plan item
       (when blocker-reason '((hasReason . t))))
      (when next
        (che-work-plan--emit 'plan-item-started plan next))
      (when (eq (che-work-plan-status plan) 'completed)
        (che-work-plan--emit 'plan-completed plan))
      (che-work-plan--notify-goal session plan status)
      plan)))

(defun che-work-plan--prepare-start-first-ready
    (session plan-id expected-revision)
  "Start the earliest dependency-ready pending item in PLAN-ID.

EXPECTED-REVISION keeps this compound convenience operation under the same
optimistic concurrency contract as every explicit item transition."
  (let ((plan (or (che-work-plan-find session plan-id)
                  (signal 'che-work-plan-invalid '("unknown plan")))))
    (che-work-plan--check-revision plan expected-revision)
    (when (che-work-plan--in-progress-item plan)
      (signal 'che-work-plan-invalid '("plan already has an active item")))
    (let ((item
           (seq-find
            (lambda (candidate)
              (and (eq (che-work-plan-item-status candidate) 'pending)
                   (che-work-plan--dependencies-ready-p plan candidate)))
            (che-work-plan-items plan))))
      (unless item
        (signal 'che-work-plan-invalid '("no dependency-ready item")))
      (che-work-plan--prepare-transition-item
       session plan-id expected-revision (che-work-plan-item-id item)
       'in-progress))))

(defun che-work-plan--prepare-resume (session plan-id expected-revision)
  "Resume blocked PLAN-ID at EXPECTED-REVISION."
  (let* ((original (or (che-work-plan-find session plan-id)
                       (signal 'che-work-plan-invalid '("unknown plan"))))
         (plan (che-work-plan--clone original)))
    (che-work-plan--check-revision plan expected-revision)
    (unless (eq (che-work-plan-status plan) 'blocked)
      (signal 'che-work-plan-invalid '("plan is not blocked")))
    (when-let ((item (seq-find
                      (lambda (candidate)
                        (eq (che-work-plan-item-status candidate) 'blocked))
                      (che-work-plan-items plan))))
      (setf (che-work-plan-item-status item) 'pending
            (che-work-plan-item-blocker-reason item) nil))
    (setf (che-work-plan-status plan) 'active
          (che-work-plan-revision plan) (1+ expected-revision)
          (che-work-plan-updated-at plan) (che-work-plan--now))
    (che-work-plan--metadata-set plan 'runtimeId che-work-plan--runtime-id)
    (che-work-plan--replace session plan)
    (che-work-plan--emit 'plan-resumed plan)
    (che-work-plan--notify-goal session plan 'resumed)
    plan))

(defun che-work-plan--prepare-cancel (session plan-id expected-revision)
  "Cancel PLAN-ID at EXPECTED-REVISION."
  (let* ((original (or (che-work-plan-find session plan-id)
                       (signal 'che-work-plan-invalid '("unknown plan"))))
         (plan (che-work-plan--clone original)))
    (che-work-plan--check-revision plan expected-revision)
    (when (memq (che-work-plan-status plan) '(completed cancelled))
      (signal 'che-work-plan-invalid '("plan is terminal")))
    (setf (che-work-plan-status plan) 'cancelled
          (che-work-plan-revision plan) (1+ expected-revision)
          (che-work-plan-updated-at plan) (che-work-plan--now))
    (che-work-plan--replace session plan)
    (che-work-plan--emit 'plan-cancelled plan)
    (che-work-plan--notify-goal session plan 'cancelled)
    plan))

(defun che-work-plan--tail-leaf-ids (plan)
  "Return IDs of PLAN items with no existing dependent item."
  (let ((dependencies
         (delete-dups
          (apply #'append
                 (mapcar
                  (lambda (item)
                    (copy-sequence
                     (or (che-work-plan-item-dependencies item) nil)))
                  (che-work-plan-items plan))))))
    (mapcar
     #'che-work-plan-item-id
     (seq-remove
      (lambda (item)
        (member (che-work-plan-item-id item) dependencies))
      (che-work-plan-items plan)))))

(defun che-work-plan--requirement-item (plan intake)
  "Return PLAN item already linked to INTAKE, if any."
  (seq-find
   (lambda (item)
     (equal
      (che-work-plan--get
       (che-work-plan-item-metadata item) 'requirementIntakeId)
      (che-requirement-intake-id intake)))
   (che-work-plan-items plan)))

(defun che-work-plan--prepare-append-requirement
    (session plan-id expected-revision intake)
  "Append INTAKE after PLAN-ID's existing future tail.

The operation preserves every existing item identity, status, dependency and
evidence byte-for-byte.  An exact retry for the same intake is idempotent even
when EXPECTED-REVISION names the revision before the successful append."
  (unless (che-requirement-intake-p intake)
    (signal 'che-work-plan-invalid '("invalid requirement intake")))
  (let* ((original (or (che-work-plan-find session plan-id)
                       (signal 'che-work-plan-invalid '("unknown plan"))))
         (existing (che-work-plan--requirement-item original intake)))
    (if existing
        (che-work-plan--clone original)
      (let ((plan (che-work-plan--clone original)))
        (che-work-plan--check-revision plan expected-revision)
        (unless (memq (che-work-plan-status plan) '(active blocked))
          (signal 'che-work-plan-invalid '("terminal plan cannot change")))
        (unless (and
                 (equal (che-session-id session)
                        (che-requirement-intake-session-id intake))
                 (equal plan-id (che-requirement-intake-plan-id intake))
                 (stringp (che-work-plan-task-id plan))
                 (equal (che-work-plan-task-id plan)
                        (che-requirement-intake-task-id intake)))
          (signal 'che-work-plan-invalid
                  '("requirement is outside plan task scope")))
        (let* ((now (che-work-plan--now))
               (item
                (che-work-plan-item-create
                 :id (che-session-new-message-id "plan-item")
                 :title (che-requirement-intake-title intake)
                 :order (length (che-work-plan-items plan))
                 :status 'pending
                 :dependencies (che-work-plan--tail-leaf-ids plan)
                 :acceptance
                 (or (che-requirement-intake-acceptance-description intake)
                     (format "Complete admitted requirement %s."
                             (che-requirement-intake-id intake)))
                 :evidence nil
                 :metadata
                 `((requirementIntakeId
                    . ,(che-requirement-intake-id intake))
                   (sourceInputId
                    . ,(che-requirement-intake-source-input-id intake))
                   (admissionSequence
                    . ,(che-requirement-intake-sequence intake))))))
          (setf (che-work-plan-items plan)
                (append (che-work-plan-items plan) (list item))
                (che-work-plan-revision plan) (1+ expected-revision)
                (che-work-plan-updated-at plan) now)
          (che-work-plan-validate plan)
          (che-work-plan--replace session plan)
          (che-work-plan--emit
           'plan-requirement-appended plan item
           `((requirementIntakeId
              . ,(che-requirement-intake-id intake))
             (sourceInputId
              . ,(che-requirement-intake-source-input-id intake))))
          (che-work-plan--notify-goal session plan 'requirement-appended)
          plan)))))

(cl-defun che-work-plan--prepare-update-future
    (session plan-id expected-revision items &key objective)
  "Replace the unstarted future ITEMS in PLAN-ID at EXPECTED-REVISION.
Started, completed, blocked and skipped items are immutable history."
  (let* ((original (or (che-work-plan-find session plan-id)
                       (signal 'che-work-plan-invalid '("unknown plan"))))
         (plan (che-work-plan--clone original)))
    (che-work-plan--check-revision plan expected-revision)
    (unless (memq (che-work-plan-status plan) '(active blocked))
      (signal 'che-work-plan-invalid '("terminal plan cannot change")))
    (let* ((fixed (seq-filter
                   (lambda (item)
                     (not (eq (che-work-plan-item-status item) 'pending)))
                   (che-work-plan-items plan)))
           (future (che-work-plan--make-items items))
           (offset (length fixed))
           (now (che-work-plan--now)))
      (cl-loop for item in future
               for order from offset
               do (setf (che-work-plan-item-order item) order))
      (cl-loop for item in fixed
               for order from 0
               do (setf (che-work-plan-item-order item) order))
      (when objective
        (unless (che-work-plan--bounded-text-p objective t)
          (signal 'che-work-plan-invalid '("invalid plan objective")))
        (setf (che-work-plan-objective plan) objective))
      (setf (che-work-plan-items plan) (append fixed future)
            (che-work-plan-revision plan) (1+ expected-revision)
            (che-work-plan-updated-at plan) now)
      (che-work-plan-validate plan)
      (che-work-plan--replace session plan)
      (che-work-plan--emit
       'plan-updated plan nil
       `((preservedItemCount . ,(length fixed))
         (futureItemCount . ,(length future))))
      (che-work-plan--notify-goal session plan 'updated)
      plan)))

(defun che-work-plan--in-progress-item (plan)
  "Return PLAN's single in-progress item, if any."
  (seq-find (lambda (item)
              (eq (che-work-plan-item-status item) 'in-progress))
            (che-work-plan-items plan)))

(defun che-work-plan-active-slice (plan)
  "Return a bounded public active projection for PLAN."
  (let* ((items (che-work-plan-items plan))
         (done (seq-count
                (lambda (item)
                  (memq (che-work-plan-item-status item) '(completed skipped)))
                items))
         (current (or (seq-find
                       (lambda (item)
                         (eq (che-work-plan-item-status item) 'in-progress))
                       items)
                      (seq-find
                       (lambda (item)
                         (eq (che-work-plan-item-status item) 'blocked))
                       items)
                      (seq-find
                       (lambda (item)
                         (eq (che-work-plan-item-status item) 'pending))
                       items))))
    (list :plan-id (che-work-plan-id plan)
          :revision (che-work-plan-revision plan)
          :status (che-work-plan-status plan)
          :objective (che-work-plan-objective plan)
          :completed done :total (length items)
          :current-index (and current (1+ (che-work-plan-item-order current)))
          :current-item current
          :incomplete-dependencies
          (and current
               (mapcar
                (lambda (id)
                  (che-work-plan--item plan id))
                (seq-filter
                 (lambda (id)
                   (not (memq
                         (che-work-plan-item-status
                          (che-work-plan--item plan id))
                         '(completed skipped))))
                 (che-work-plan-item-dependencies current))))
          :remaining
          (mapcar #'che-work-plan-item-title
                  (seq-filter
                   (lambda (item)
                     (and (not (eq item current))
                          (memq (che-work-plan-item-status item)
                                '(pending in-progress blocked))))
                   items)))))

(defun che-work-plan-context-fragment
    (session &optional task-id since-revision)
  "Return SESSION's active plan as one task-scoped context fragment."
  (when-let* ((plan (che-work-plan-current session))
              ((or (null task-id) (null (che-work-plan-task-id plan))
                   (equal task-id (che-work-plan-task-id plan))))
              ((memq (che-work-plan-status plan) '(active blocked)))
              (slice (che-work-plan-active-slice plan)))
    (let* ((item (plist-get slice :current-item))
           (new-evidence
            (and since-revision
                 (apply
                  #'append
                  (mapcar
                   (lambda (candidate)
                     (and (> (or (che-work-plan--get
                                  (che-work-plan-item-metadata candidate)
                                  'completedRevision)
                                 0)
                             since-revision)
                          (copy-sequence
                           (or (che-work-plan-item-evidence candidate) nil))))
                   (che-work-plan-items plan)))))
           (payload
            (string-join
             (delq nil
                   (list
                    (format "Work plan %s revision %d: %s"
                            (che-work-plan-id plan)
                            (che-work-plan-revision plan)
                            (che-work-plan-objective plan))
                    (and item
                         (format "Current item %d/%d: %s"
                                 (plist-get slice :current-index)
                                 (plist-get slice :total)
                                 (che-work-plan-item-title item)))
                    (and item (che-work-plan-item-acceptance item)
                         (format "Acceptance: %s"
                                 (che-work-plan-item-acceptance item)))
                    (when-let ((dependencies
                                (plist-get slice :incomplete-dependencies)))
                      (format "Waiting on: %s"
                              (mapconcat #'che-work-plan-item-title
                                         dependencies "; ")))
                    (and item (che-work-plan-item-blocker-reason item)
                         (format "Blocker: %s"
                                 (che-work-plan-item-blocker-reason item)))
                    (when-let ((remaining
                                (seq-take (plist-get slice :remaining) 5)))
                      (format "Remaining: %s"
                              (mapconcat #'identity remaining "; ")))
                    (and new-evidence
                         (format "New evidence: %s"
                                 (mapconcat #'identity new-evidence "; ")))
                    (format "Progress: %d/%d completed"
                            (plist-get slice :completed)
                            (plist-get slice :total))))
             "\n")))
      (che-context-fragment-create
       :id (format "plan-fragment:%s:%d"
                   (che-work-plan-id plan) (che-work-plan-revision plan))
       :kind 'objective :authority 'runtime :source-kind 'work-plan
       :source-id (che-work-plan-id plan)
       :scope (if (che-work-plan-task-id plan) 'task 'session)
       :scope-id (or (che-work-plan-task-id plan) (che-session-id session))
       :priority 90 :residency 'protected :budget-policy 'preserve
       :payload (truncate-string-to-width
                 payload che-work-plan-max-projection-chars nil nil t)
       :status 'active
       :metadata `((revision . ,(che-work-plan-revision plan)))))))

(defun che-work-plan-ui-projection (session)
  "Return SESSION's selected plan projection for native UI rendering."
  (when-let ((plan (che-work-plan-current session)))
    (append (che-work-plan-active-slice plan)
            (list :items (che-work-plan-items plan)))))

(provide 'che-work-plan)
;;; che-work-plan.el ends here
