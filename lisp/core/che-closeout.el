;;; che-closeout.el --- Durable composed task closeout -*- lexical-binding: t; -*-

;; Copyright (C) 2026 che contributors
;; License: 1PL (One Public License) - https://license.pub/1pl/

;;; Commentary:

;; A remote Agent ending and local project closure are different facts.  This
;; module keeps their postconditions in one revisioned record without executing
;; undeclared cleanup.  Idempotent recovery always observes the postcondition
;; before repeating an effect.

;;; Code:

(require 'cl-lib)
(require 'json)
(require 'seq)
(require 'subr-x)
(require 'che-event)
(require 'che-session)
(require 'che-user-input)

(defgroup che-closeout nil
  "Durable composed closeout state."
  :group 'che-session)

(defconst che-closeout-statuses '(active completed partial))
(defconst che-closeout-condition-statuses '(pending satisfied failed skipped))
(defconst che-closeout-condition-scopes '(remote integration workspace local))
(defconst che-closeout-retry-policies '(observe idempotent never))

(defconst che-closeout-record-fields
  '(id revision sessionId taskId runId planId workspaceId status conditions
       createdAtMs updatedAtMs)
  "Exact fields in one durable closeout record.")

(defconst che-closeout-condition-fields
  '(name scope status required retryPolicy attempts evidenceId evidenceDigest
         summary error updatedAtMs)
  "Exact fields in one durable closeout condition.")

(defconst che-closeout-condition-descriptor-fields
  '(name scope required retryPolicy)
  "Exact fields in one closeout declaration condition.")

(defcustom che-closeout-max-summary-chars 1024
  "Maximum retained condition summary or error characters."
  :type 'integer
  :group 'che-closeout)

(defcustom che-closeout-max-conditions 64
  "Maximum postconditions in one composed closeout declaration."
  :type 'integer
  :group 'che-closeout)

(defcustom che-closeout-ui-limit 5
  "Maximum unresolved closeouts exposed in one UI projection."
  :type 'integer
  :group 'che-closeout)

(define-error 'che-closeout-invalid "Invalid closeout record")
(define-error 'che-closeout-not-found "Closeout record not found")
(define-error 'che-closeout-stale "Stale closeout revision")
(define-error 'che-closeout-invalid-transition "Invalid closeout transition")
(define-error 'che-closeout-unsafe-retry "Closeout condition cannot be retried")

(cl-defstruct
    (che-closeout-condition
     (:constructor che-closeout-condition-create
                   (&key name scope (status 'pending) (required t)
                         (retry-policy 'never) (attempts 0) evidence-id
                         evidence-digest summary error updated-at-ms)))
  name scope status required retry-policy attempts evidence-id evidence-digest
  summary error updated-at-ms)

(cl-defstruct
    (che-closeout
     (:constructor che-closeout-create-record
                   (&key id (revision 1) session-id task-id run-id plan-id
                         workspace-id (status 'active) conditions created-at-ms
                         updated-at-ms)))
  id revision session-id task-id run-id plan-id workspace-id
  status conditions created-at-ms updated-at-ms)

(defun che-closeout--root ()
  "Return the root directory for closeout streams."
  (expand-file-name
   "closeouts/"
   (if (boundp 'che-session-directory)
       (symbol-value 'che-session-directory)
     (expand-file-name "~/.che/sessions/"))))

(defun che-closeout--session-id (session-or-id)
  "Return a session id for SESSION-OR-ID."
  (che-user-input--session-id session-or-id))

(defun che-closeout--file (session-or-id)
  "Return the closeout stream path for SESSION-OR-ID."
  (expand-file-name
   (format "%s.jsonl" (che-closeout--session-id session-or-id))
   (che-closeout--root)))

(defun che-closeout--now ()
  "Return Unix time in milliseconds."
  (round (* 1000 (float-time))))

(defun che-closeout--new-id ()
  "Return a fresh closeout id."
  (che-session-new-message-id "closeout"))

(defun che-closeout--call-with-lock (session-or-id function)
  "Call FUNCTION while owning SESSION-OR-ID's closeout stream lock."
  (let ((file (che-closeout--file session-or-id)))
    (make-directory (file-name-directory file) t)
    (lock-file file)
    (unwind-protect
        (funcall function)
      (unlock-file file))))

(defun che-closeout--enum (value allowed field)
  "Return VALUE's member of ALLOWED without interning unknown FIELD values."
  (or (cond
       ((memq value allowed) value)
       ((stringp value)
        (seq-find (lambda (candidate)
                    (equal value (symbol-name candidate)))
                  allowed)))
      (signal 'che-closeout-invalid (list field value))))

(defun che-closeout--validate-fields (data expected label)
  "Require DATA to contain each EXPECTED field exactly once for LABEL."
  (unless (and (listp data)
               (seq-every-p (lambda (entry) (consp entry)) data))
    (signal 'che-closeout-invalid (list label "not an object")))
  (let ((actual (mapcar (lambda (entry) (format "%s" (car entry))) data))
        (required (mapcar #'symbol-name expected)))
    (unless (= (length actual) (length required))
      (signal 'che-closeout-invalid (list label "wrong field count")))
    (dolist (field actual)
      (unless (member field required)
        (signal 'che-closeout-invalid
                (list label "unknown field" field))))
    (dolist (field required)
      (unless (= 1 (cl-count field actual :test #'equal))
        (signal 'che-closeout-invalid
                (list label "field must occur exactly once" field)))))
  data)

(defun che-closeout--boolean (value field)
  "Return VALUE as a Lisp boolean or reject FIELD."
  (cond ((eq value t) t)
        ((eq value :json-false) nil)
        (t (signal 'che-closeout-invalid (list field value)))))

(defun che-closeout--bounded (value)
  "Return VALUE as bounded text."
  (when value
    (truncate-string-to-width
     (if (stringp value) value (format "%S" value))
     che-closeout-max-summary-chars nil nil t)))

(defun che-closeout--valid-name-p (name)
  "Return non-nil when NAME is a stable postcondition name."
  (and (stringp name)
       (<= (length name) 80)
       (string-match-p "\\`[a-z0-9][a-z0-9-]*\\'" name)))

(defun che-closeout--valid-evidence-id-p (value)
  "Return non-nil when VALUE is a bounded namespaced evidence id."
  (and (stringp value)
       (<= (length value) 256)
       (string-match-p "\\`[[:alnum:]][[:alnum:]_.:-]+\\'" value)))

(defun che-closeout--condition-to-alist (condition)
  "Return JSON-safe data for CONDITION."
  `((name . ,(che-closeout-condition-name condition))
    (scope . ,(symbol-name (che-closeout-condition-scope condition)))
    (status . ,(symbol-name (che-closeout-condition-status condition)))
    (required . ,(if (che-closeout-condition-required condition)
                     t :json-false))
    (retryPolicy .
                 ,(symbol-name
                   (che-closeout-condition-retry-policy condition)))
    (attempts . ,(che-closeout-condition-attempts condition))
    (evidenceId . ,(che-closeout-condition-evidence-id condition))
    (evidenceDigest . ,(che-closeout-condition-evidence-digest condition))
    (summary . ,(che-closeout-condition-summary condition))
    (error . ,(che-closeout-condition-error condition))
    (updatedAtMs . ,(che-closeout-condition-updated-at-ms condition))))

(defun che-closeout--condition-from-alist (data)
  "Return a condition decoded from exact DATA."
  (che-closeout--validate-fields
   data che-closeout-condition-fields "closeout condition")
  (che-closeout-condition-create
   :name (alist-get 'name data)
   :scope (che-closeout--enum
           (alist-get 'scope data) che-closeout-condition-scopes "scope")
   :status (che-closeout--enum
            (alist-get 'status data) che-closeout-condition-statuses "status")
   :required (che-closeout--boolean (alist-get 'required data) "required")
   :retry-policy
   (che-closeout--enum
    (alist-get 'retryPolicy data) che-closeout-retry-policies "retryPolicy")
   :attempts (alist-get 'attempts data)
   :evidence-id (alist-get 'evidenceId data)
   :evidence-digest (alist-get 'evidenceDigest data)
   :summary (alist-get 'summary data)
   :error (alist-get 'error data)
   :updated-at-ms (alist-get 'updatedAtMs data)))

(defun che-closeout-to-alist (closeout)
  "Return JSON-safe data for CLOSEOUT."
  `((id . ,(che-closeout-id closeout))
    (revision . ,(che-closeout-revision closeout))
    (sessionId . ,(che-closeout-session-id closeout))
    (taskId . ,(che-closeout-task-id closeout))
    (runId . ,(che-closeout-run-id closeout))
    (planId . ,(che-closeout-plan-id closeout))
    (workspaceId . ,(che-closeout-workspace-id closeout))
    (status . ,(symbol-name (che-closeout-status closeout)))
    (conditions .
                ,(vconcat
                  (mapcar #'che-closeout--condition-to-alist
                          (che-closeout-conditions closeout))))
    (createdAtMs . ,(che-closeout-created-at-ms closeout))
    (updatedAtMs . ,(che-closeout-updated-at-ms closeout))))

(defun che-closeout-from-alist (data)
  "Decode and validate exact closeout DATA."
  (che-closeout--validate-fields
   data che-closeout-record-fields "closeout record")
  (che-closeout-validate
   (che-closeout-create-record
    :id (alist-get 'id data)
    :revision (alist-get 'revision data)
    :session-id (alist-get 'sessionId data)
    :task-id (alist-get 'taskId data)
    :run-id (alist-get 'runId data)
    :plan-id (alist-get 'planId data)
    :workspace-id (alist-get 'workspaceId data)
    :status (che-closeout--enum
             (alist-get 'status data) che-closeout-statuses "status")
    :conditions
    (mapcar #'che-closeout--condition-from-alist
            (append (alist-get 'conditions data) nil))
    :created-at-ms (alist-get 'createdAtMs data)
    :updated-at-ms (alist-get 'updatedAtMs data))))

(defun che-closeout--derive-status (conditions)
  "Return aggregate closeout status for CONDITIONS."
  (let ((required (seq-filter #'che-closeout-condition-required conditions)))
    (cond
     ((seq-every-p
       (lambda (condition)
         (eq (che-closeout-condition-status condition) 'satisfied))
       required)
      'completed)
     ((seq-some
       (lambda (condition)
         (eq (che-closeout-condition-status condition) 'failed))
       required)
      'partial)
     (t 'active))))

(defun che-closeout-validate (closeout)
  "Validate and return CLOSEOUT."
  (unless (and (che-closeout-p closeout)
               (stringp (che-closeout-id closeout))
               (stringp (che-closeout-session-id closeout))
               (stringp (che-closeout-task-id closeout))
               (stringp (che-closeout-run-id closeout))
               (integerp (che-closeout-revision closeout))
               (> (che-closeout-revision closeout) 0)
               (memq (che-closeout-status closeout) che-closeout-statuses)
               (che-closeout-conditions closeout)
               (<= (length (che-closeout-conditions closeout))
                   che-closeout-max-conditions))
    (signal 'che-closeout-invalid '("invalid closeout header")))
  (let ((names (make-hash-table :test 'equal)))
    (dolist (condition (che-closeout-conditions closeout))
      (unless (and
               (che-closeout--valid-name-p
                (che-closeout-condition-name condition))
               (not (gethash (che-closeout-condition-name condition) names))
               (memq (che-closeout-condition-scope condition)
                     che-closeout-condition-scopes)
               (memq (che-closeout-condition-status condition)
                     che-closeout-condition-statuses)
               (memq (che-closeout-condition-retry-policy condition)
                     che-closeout-retry-policies)
               (integerp (che-closeout-condition-attempts condition))
               (>= (che-closeout-condition-attempts condition) 0)
               (or (not (eq (che-closeout-condition-status condition)
                            'satisfied))
                   (che-closeout--valid-evidence-id-p
                    (che-closeout-condition-evidence-id condition)))
               (or (not (eq (che-closeout-condition-status condition) 'failed))
                   (not (string-empty-p
                         (or (che-closeout-condition-error condition) ""))))
               (or (not (eq (che-closeout-condition-status condition) 'skipped))
                   (not (che-closeout-condition-required condition))))
        (signal 'che-closeout-invalid
                (list "invalid condition"
                      (che-closeout-condition-name condition))))
      (puthash (che-closeout-condition-name condition) t names)))
  (unless (eq (che-closeout-status closeout)
              (che-closeout--derive-status
               (che-closeout-conditions closeout)))
    (signal 'che-closeout-invalid '("aggregate status mismatch")))
  closeout)

(defun che-closeout--parse-line (line)
  "Parse one non-empty closeout LINE or signal corruption."
  (unless (string-empty-p line)
    (condition-case err
        (let ((json-object-type 'alist)
              (json-array-type 'list)
              (json-key-type 'symbol))
          (json-read-from-string line))
      (error
       (signal 'che-closeout-invalid
               (list "invalid closeout stream record"
                     (error-message-string err)))))))

(defun che-closeout--read-records (session-or-id)
  "Return valid closeout snapshots for SESSION-OR-ID."
  (let ((file (che-closeout--file session-or-id)) records)
    (when (file-exists-p file)
      (with-temp-buffer
        (insert-file-contents file)
        (let ((terminated-p (eq (char-before (point-max)) ?\n)))
          (goto-char (point-min))
          (while (not (eobp))
            (let* ((end (line-end-position))
                   (tail-p (= end (point-max)))
                   (line (buffer-substring-no-properties
                          (line-beginning-position) end)))
              (condition-case err
                  (when-let ((record (che-closeout--parse-line line)))
                    (che-closeout-from-alist record)
                    (push record records))
                (che-closeout-invalid
                 (unless (and tail-p (not terminated-p))
                   (signal (car err) (cdr err)))))
              (forward-line 1))))))
    (nreverse records)))

(defun che-closeout-list (session-or-id)
  "Return latest closeouts for SESSION-OR-ID in creation order."
  (let ((latest (make-hash-table :test 'equal)))
    (dolist (record (che-closeout--read-records session-or-id))
      (puthash (alist-get 'id record) record latest))
    (let (result)
      (maphash
       (lambda (_id record)
         (push (che-closeout-from-alist record) result))
       latest)
      (sort result
            (lambda (left right)
              (< (che-closeout-created-at-ms left)
                 (che-closeout-created-at-ms right)))))))

(defun che-closeout-ui-projection (session-or-id)
  "Return a bounded unresolved-closeout projection for SESSION-OR-ID."
  (let* ((closeouts
          (reverse
           (seq-filter
            (lambda (closeout)
              (memq (che-closeout-status closeout) '(active partial)))
            (che-closeout-list session-or-id))))
         (count (length closeouts)))
    (when (> count 0)
      (list :count count
            :failed (seq-count
                     (lambda (closeout)
                       (eq (che-closeout-status closeout) 'partial))
                     closeouts)
            :closeouts (seq-take closeouts che-closeout-ui-limit)
            :omitted (max 0 (- count che-closeout-ui-limit))))))

(defun che-closeout-get (session-or-id closeout-id)
  "Return CLOSEOUT-ID owned by SESSION-OR-ID, or nil."
  (seq-find
   (lambda (closeout) (equal closeout-id (che-closeout-id closeout)))
   (che-closeout-list session-or-id)))

(defun che-closeout-for-task (session-or-id task-id)
  "Return the latest closeout for TASK-ID, or nil."
  (car (last
        (seq-filter
         (lambda (closeout) (equal task-id (che-closeout-task-id closeout)))
         (che-closeout-list session-or-id)))))

(defun che-closeout--condition (closeout name)
  "Return NAME condition from CLOSEOUT, or signal."
  (or (seq-find
       (lambda (condition)
         (equal name (che-closeout-condition-name condition)))
       (che-closeout-conditions closeout))
      (signal 'che-closeout-invalid (list "unknown condition" name))))

(defun che-closeout--emit (closeout type &optional condition)
  "Emit TYPE for CLOSEOUT and optional CONDITION."
  (che-event-emit
   type
   :session-id (che-closeout-session-id closeout)
   :task-id (che-closeout-task-id closeout)
   :source 'closeout
   :subject closeout
   :payload
   (append
    `((closeout_id . ,(che-closeout-id closeout))
      (task_id . ,(che-closeout-task-id closeout))
      (run_id . ,(che-closeout-run-id closeout))
      (revision . ,(che-closeout-revision closeout))
      (status . ,(symbol-name (che-closeout-status closeout))))
    (when condition
      `((condition . ,(che-closeout-condition-name condition))
        (condition_status .
                          ,(symbol-name
                            (che-closeout-condition-status condition)))
        (evidence_id . ,(che-closeout-condition-evidence-id condition)))))))

(defun che-closeout--append (closeout type &optional condition)
  "Append CLOSEOUT snapshot and emit TYPE for optional CONDITION."
  (che-closeout-validate closeout)
  (let* ((file (che-closeout--file (che-closeout-session-id closeout)))
         (line (concat (json-encode (che-closeout-to-alist closeout)) "\n"))
         (coding-system-for-write 'utf-8))
    (make-directory (file-name-directory file) t)
    (write-region line nil file t 'silent))
  (che-closeout--emit closeout type condition)
  closeout)

(defun che-closeout--normalize-condition (data now)
  "Return a pending condition from descriptor DATA at NOW."
  (che-closeout--validate-fields
   data che-closeout-condition-descriptor-fields "invalid condition")
  (let ((name (alist-get 'name data))
        (scope (che-closeout--enum
                (alist-get 'scope data)
                che-closeout-condition-scopes "scope"))
        (retry (che-closeout--enum
                (alist-get 'retryPolicy data)
                che-closeout-retry-policies "retryPolicy"))
        (required (che-closeout--boolean
                   (alist-get 'required data) "required")))
    (che-closeout-condition-create
     :name name :scope scope :required required :retry-policy retry
     :status 'pending :attempts 0 :updated-at-ms now)))

(defun che-closeout--declaration (closeout)
  "Return the immutable declaration represented by CLOSEOUT."
  `((sessionId . ,(che-closeout-session-id closeout))
    (taskId . ,(che-closeout-task-id closeout))
    (runId . ,(che-closeout-run-id closeout))
    (planId . ,(che-closeout-plan-id closeout))
    (workspaceId . ,(che-closeout-workspace-id closeout))
    (conditions
     . ,(mapcar
         (lambda (condition)
           `((name . ,(che-closeout-condition-name condition))
             (scope . ,(che-closeout-condition-scope condition))
             (required . ,(che-closeout-condition-required condition))
             (retryPolicy
              . ,(che-closeout-condition-retry-policy condition))))
         (che-closeout-conditions closeout)))))

(cl-defun che-closeout--open-unlocked
    (session-or-id task-id run-id postconditions
                   &key id plan-id workspace-id)
  "Create one composed closeout without acquiring the stream lock."
  (let* ((session-id (che-closeout--session-id session-or-id))
         (id (or id (che-closeout--new-id)))
         (existing (che-closeout-get session-id id))
         (now (che-closeout--now))
         (conditions
          (mapcar (lambda (data)
                    (che-closeout--normalize-condition data now))
                  postconditions))
         (declared
          (che-closeout-create-record
           :id id :session-id session-id :task-id task-id :run-id run-id
           :plan-id plan-id :workspace-id workspace-id :status 'active
           :conditions conditions :created-at-ms now :updated-at-ms now)))
    (if (null existing)
        (che-closeout--append declared 'closeout-opened)
      (unless (equal (che-closeout--declaration existing)
                     (che-closeout--declaration declared))
        (signal 'che-closeout-invalid
                (list "closeout id already owns another declaration" id)))
      existing)))

(cl-defun che-closeout-open
    (session-or-id task-id run-id postconditions
                   &key id plan-id workspace-id)
  "Create one composed closeout with required POSTCONDITIONS."
  (che-closeout--call-with-lock
   session-or-id
   (lambda ()
     (che-closeout--open-unlocked
      session-or-id task-id run-id postconditions
      :id id :plan-id plan-id :workspace-id workspace-id))))

(cl-defun che-closeout--record-condition-unlocked
    (session-or-id closeout-id expected-revision name status
                   &key evidence-id summary error)
  "Record one condition without acquiring the stream lock."
  (let* ((original
          (or (che-closeout-get session-or-id closeout-id)
              (signal 'che-closeout-not-found (list closeout-id))))
         (old-condition (che-closeout--condition original name)))
    (when (and (eq status (che-closeout-condition-status old-condition))
               (equal evidence-id
                      (che-closeout-condition-evidence-id old-condition))
               (equal (che-closeout--bounded summary)
                      (che-closeout-condition-summary old-condition))
               (equal (che-closeout--bounded error)
                      (che-closeout-condition-error old-condition)))
      (cl-return-from che-closeout--record-condition-unlocked
        (che-closeout-from-alist (che-closeout-to-alist original))))
    (unless (= expected-revision (che-closeout-revision original))
      (signal 'che-closeout-stale
              (list closeout-id (che-closeout-revision original))))
    (let* ((closeout (che-closeout-from-alist
                      (che-closeout-to-alist original)))
           (condition (che-closeout--condition closeout name))
           (from (che-closeout-condition-status condition))
           (retry (che-closeout-condition-retry-policy condition))
           (allowed
            (pcase from
              ('pending '(satisfied failed skipped))
              ('failed (and (not (eq retry 'never)) '(pending satisfied failed)))
              ('satisfied nil)
              ('skipped nil))))
      (unless (memq status allowed)
        (signal 'che-closeout-invalid-transition (list name from status)))
      (when (and (eq status 'skipped)
                 (che-closeout-condition-required condition))
        (signal 'che-closeout-invalid-transition
                (list name "required condition cannot be skipped")))
      (setf (che-closeout-condition-status condition) status
            (che-closeout-condition-evidence-id condition) evidence-id
            (che-closeout-condition-evidence-digest condition)
            (and evidence-id (secure-hash 'sha256 evidence-id))
            (che-closeout-condition-summary condition)
            (che-closeout--bounded summary)
            (che-closeout-condition-error condition)
            (che-closeout--bounded error)
            (che-closeout-condition-updated-at-ms condition)
            (che-closeout--now))
      (when (and (memq status '(satisfied failed))
                 (not (eq from status)))
        (cl-incf (che-closeout-condition-attempts condition)))
      (setf (che-closeout-revision closeout) (1+ expected-revision)
            (che-closeout-updated-at-ms closeout) (che-closeout--now)
            (che-closeout-status closeout)
            (che-closeout--derive-status (che-closeout-conditions closeout)))
      (che-closeout--append closeout 'closeout-condition-recorded condition))))

(cl-defun che-closeout-record-condition
    (session-or-id closeout-id expected-revision name status
                   &key evidence-id summary error)
  "Record one closeout condition at EXPECTED-REVISION."
  (che-closeout--call-with-lock
   session-or-id
   (lambda ()
     (che-closeout--record-condition-unlocked
      session-or-id closeout-id expected-revision name status
      :evidence-id evidence-id :summary summary :error error))))

(defun che-closeout-required-ready-p (closeout &optional except-name)
  "Return non-nil when required CLOSEOUT conditions except EXCEPT-NAME pass."
  (seq-every-p
   (lambda (condition)
     (or (equal except-name (che-closeout-condition-name condition))
         (not (che-closeout-condition-required condition))
         (eq (che-closeout-condition-status condition) 'satisfied)))
   (che-closeout-conditions closeout)))

(defun che-closeout-summary (closeout)
  "Return a bounded public summary of CLOSEOUT."
  `((id . ,(che-closeout-id closeout))
    (revision . ,(che-closeout-revision closeout))
    (status . ,(symbol-name (che-closeout-status closeout)))
    (taskId . ,(che-closeout-task-id closeout))
    (conditions .
                ,(vconcat
                  (mapcar
                   (lambda (condition)
                     `((name . ,(che-closeout-condition-name condition))
                       (scope .
                              ,(symbol-name
                                (che-closeout-condition-scope condition)))
                       (status .
                               ,(symbol-name
                                 (che-closeout-condition-status condition)))
                       (required .
                                 ,(if (che-closeout-condition-required condition)
                                      t :json-false))
                       (retryPolicy .
                                    ,(symbol-name
                                      (che-closeout-condition-retry-policy
                                       condition)))
                       (evidenceId .
                                   ,(che-closeout-condition-evidence-id
                                     condition))
                       (summary . ,(che-closeout-condition-summary condition))
                       (error . ,(che-closeout-condition-error condition))))
                   (che-closeout-conditions closeout))))))

(defun che-closeout--observation (value)
  "Normalize observer VALUE into a result plist."
  (cond
   ((eq value t) '(:satisfied t))
   ((listp value) value)
   (t '(:satisfied nil))))

(cl-defun che-closeout-retry-condition
    (session-or-id closeout-id expected-revision name observe-fn
                   &optional execute-fn)
  "Observe and safely retry one failed or pending closeout condition.

OBSERVE-FN returns a plist with `:satisfied', `:evidence-id' and `:summary'.
An `idempotent' condition may invoke EXECUTE-FN only after observation says its
postcondition is absent.  A `never' condition cannot execute again."
  (let* ((closeout
          (or (che-closeout-get session-or-id closeout-id)
              (signal 'che-closeout-not-found (list closeout-id))))
         (condition (che-closeout--condition closeout name))
         (policy (che-closeout-condition-retry-policy condition)))
    (unless (= expected-revision (che-closeout-revision closeout))
      (signal 'che-closeout-stale
              (list closeout-id (che-closeout-revision closeout))))
    (when (eq (che-closeout-condition-status condition) 'satisfied)
      (cl-return-from che-closeout-retry-condition closeout))
    (when (eq policy 'never)
      (signal 'che-closeout-unsafe-retry (list name policy)))
    (let ((observation (che-closeout--observation (funcall observe-fn))))
      (if (plist-get observation :satisfied)
          (che-closeout-record-condition
           session-or-id closeout-id expected-revision name 'satisfied
           :evidence-id (plist-get observation :evidence-id)
           :summary (plist-get observation :summary))
        (if (eq policy 'observe)
            (che-closeout-record-condition
             session-or-id closeout-id expected-revision name 'failed
             :error "Observed postcondition is not satisfied."
             :summary (plist-get observation :summary))
          (unless (functionp execute-fn)
            (signal 'che-closeout-unsafe-retry
                    (list name "missing idempotent executor")))
          (condition-case err
              (progn
                (funcall execute-fn)
                (setq observation
                      (che-closeout--observation (funcall observe-fn)))
                (if (plist-get observation :satisfied)
                    (che-closeout-record-condition
                     session-or-id closeout-id expected-revision name 'satisfied
                     :evidence-id (plist-get observation :evidence-id)
                     :summary (plist-get observation :summary))
                  (che-closeout-record-condition
                   session-or-id closeout-id expected-revision name 'failed
                   :error "Postcondition remains unsatisfied after retry."
                   :summary (plist-get observation :summary))))
            (error
             (che-closeout-record-condition
              session-or-id closeout-id expected-revision name 'failed
              :error (error-message-string err))
             (signal (car err) (cdr err)))))))))

(provide 'che-closeout)
;;; che-closeout.el ends here
