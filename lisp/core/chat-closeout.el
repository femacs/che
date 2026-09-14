;;; chat-closeout.el --- Durable composed task closeout -*- lexical-binding: t; -*-

;; Copyright (C) 2026 chat.el contributors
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
(require 'chat-event)
(require 'chat-session)
(require 'chat-user-input)

(defgroup chat-closeout nil
  "Durable composed closeout state."
  :group 'chat-session)

(defconst chat-closeout-statuses '(active completed partial))
(defconst chat-closeout-condition-statuses '(pending satisfied failed skipped))
(defconst chat-closeout-condition-scopes '(remote integration workspace local))
(defconst chat-closeout-retry-policies '(observe idempotent never))

(defconst chat-closeout-record-fields
  '(id revision sessionId taskId runId planId workspaceId status conditions
       createdAtMs updatedAtMs)
  "Exact fields in one durable closeout record.")

(defconst chat-closeout-condition-fields
  '(name scope status required retryPolicy attempts evidenceId evidenceDigest
         summary error updatedAtMs)
  "Exact fields in one durable closeout condition.")

(defconst chat-closeout-condition-descriptor-fields
  '(name scope required retryPolicy)
  "Exact fields in one closeout declaration condition.")

(defcustom chat-closeout-max-summary-chars 1024
  "Maximum retained condition summary or error characters."
  :type 'integer
  :group 'chat-closeout)

(defcustom chat-closeout-max-conditions 64
  "Maximum postconditions in one composed closeout declaration."
  :type 'integer
  :group 'chat-closeout)

(defcustom chat-closeout-ui-limit 5
  "Maximum unresolved closeouts exposed in one UI projection."
  :type 'integer
  :group 'chat-closeout)

(define-error 'chat-closeout-invalid "Invalid closeout record")
(define-error 'chat-closeout-not-found "Closeout record not found")
(define-error 'chat-closeout-stale "Stale closeout revision")
(define-error 'chat-closeout-invalid-transition "Invalid closeout transition")
(define-error 'chat-closeout-unsafe-retry "Closeout condition cannot be retried")

(cl-defstruct
    (chat-closeout-condition
     (:constructor chat-closeout-condition-create
                   (&key name scope (status 'pending) (required t)
                         (retry-policy 'never) (attempts 0) evidence-id
                         evidence-digest summary error updated-at-ms)))
  name scope status required retry-policy attempts evidence-id evidence-digest
  summary error updated-at-ms)

(cl-defstruct
    (chat-closeout
     (:constructor chat-closeout-create-record
                   (&key id (revision 1) session-id task-id run-id plan-id
                         workspace-id (status 'active) conditions created-at-ms
                         updated-at-ms)))
  id revision session-id task-id run-id plan-id workspace-id
  status conditions created-at-ms updated-at-ms)

(defun chat-closeout--root ()
  "Return the root directory for closeout streams."
  (expand-file-name
   "closeouts/"
   (if (boundp 'chat-session-directory)
       (symbol-value 'chat-session-directory)
     (expand-file-name "~/.chat/sessions/"))))

(defun chat-closeout--session-id (session-or-id)
  "Return a session id for SESSION-OR-ID."
  (chat-user-input--session-id session-or-id))

(defun chat-closeout--file (session-or-id)
  "Return the closeout stream path for SESSION-OR-ID."
  (expand-file-name
   (format "%s.jsonl" (chat-closeout--session-id session-or-id))
   (chat-closeout--root)))

(defun chat-closeout--now ()
  "Return Unix time in milliseconds."
  (round (* 1000 (float-time))))

(defun chat-closeout--new-id ()
  "Return a fresh closeout id."
  (chat-session-new-message-id "closeout"))

(defun chat-closeout--call-with-lock (session-or-id function)
  "Call FUNCTION while owning SESSION-OR-ID's closeout stream lock."
  (let ((file (chat-closeout--file session-or-id)))
    (make-directory (file-name-directory file) t)
    (lock-file file)
    (unwind-protect
        (funcall function)
      (unlock-file file))))

(defun chat-closeout--enum (value allowed field)
  "Return VALUE's member of ALLOWED without interning unknown FIELD values."
  (or (cond
       ((memq value allowed) value)
       ((stringp value)
        (seq-find (lambda (candidate)
                    (equal value (symbol-name candidate)))
                  allowed)))
      (signal 'chat-closeout-invalid (list field value))))

(defun chat-closeout--validate-fields (data expected label)
  "Require DATA to contain each EXPECTED field exactly once for LABEL."
  (unless (and (listp data)
               (seq-every-p (lambda (entry) (consp entry)) data))
    (signal 'chat-closeout-invalid (list label "not an object")))
  (let ((actual (mapcar (lambda (entry) (format "%s" (car entry))) data))
        (required (mapcar #'symbol-name expected)))
    (unless (= (length actual) (length required))
      (signal 'chat-closeout-invalid (list label "wrong field count")))
    (dolist (field actual)
      (unless (member field required)
        (signal 'chat-closeout-invalid
                (list label "unknown field" field))))
    (dolist (field required)
      (unless (= 1 (cl-count field actual :test #'equal))
        (signal 'chat-closeout-invalid
                (list label "field must occur exactly once" field)))))
  data)

(defun chat-closeout--boolean (value field)
  "Return VALUE as a Lisp boolean or reject FIELD."
  (cond ((eq value t) t)
        ((eq value :json-false) nil)
        (t (signal 'chat-closeout-invalid (list field value)))))

(defun chat-closeout--bounded (value)
  "Return VALUE as bounded text."
  (when value
    (truncate-string-to-width
     (if (stringp value) value (format "%S" value))
     chat-closeout-max-summary-chars nil nil t)))

(defun chat-closeout--valid-name-p (name)
  "Return non-nil when NAME is a stable postcondition name."
  (and (stringp name)
       (<= (length name) 80)
       (string-match-p "\\`[a-z0-9][a-z0-9-]*\\'" name)))

(defun chat-closeout--valid-evidence-id-p (value)
  "Return non-nil when VALUE is a bounded namespaced evidence id."
  (and (stringp value)
       (<= (length value) 256)
       (string-match-p "\\`[[:alnum:]][[:alnum:]_.:-]+\\'" value)))

(defun chat-closeout--condition-to-alist (condition)
  "Return JSON-safe data for CONDITION."
  `((name . ,(chat-closeout-condition-name condition))
    (scope . ,(symbol-name (chat-closeout-condition-scope condition)))
    (status . ,(symbol-name (chat-closeout-condition-status condition)))
    (required . ,(if (chat-closeout-condition-required condition)
                     t :json-false))
    (retryPolicy .
                 ,(symbol-name
                   (chat-closeout-condition-retry-policy condition)))
    (attempts . ,(chat-closeout-condition-attempts condition))
    (evidenceId . ,(chat-closeout-condition-evidence-id condition))
    (evidenceDigest . ,(chat-closeout-condition-evidence-digest condition))
    (summary . ,(chat-closeout-condition-summary condition))
    (error . ,(chat-closeout-condition-error condition))
    (updatedAtMs . ,(chat-closeout-condition-updated-at-ms condition))))

(defun chat-closeout--condition-from-alist (data)
  "Return a condition decoded from exact DATA."
  (chat-closeout--validate-fields
   data chat-closeout-condition-fields "closeout condition")
  (chat-closeout-condition-create
   :name (alist-get 'name data)
   :scope (chat-closeout--enum
           (alist-get 'scope data) chat-closeout-condition-scopes "scope")
   :status (chat-closeout--enum
            (alist-get 'status data) chat-closeout-condition-statuses "status")
   :required (chat-closeout--boolean (alist-get 'required data) "required")
   :retry-policy
   (chat-closeout--enum
    (alist-get 'retryPolicy data) chat-closeout-retry-policies "retryPolicy")
   :attempts (alist-get 'attempts data)
   :evidence-id (alist-get 'evidenceId data)
   :evidence-digest (alist-get 'evidenceDigest data)
   :summary (alist-get 'summary data)
   :error (alist-get 'error data)
   :updated-at-ms (alist-get 'updatedAtMs data)))

(defun chat-closeout-to-alist (closeout)
  "Return JSON-safe data for CLOSEOUT."
  `((id . ,(chat-closeout-id closeout))
    (revision . ,(chat-closeout-revision closeout))
    (sessionId . ,(chat-closeout-session-id closeout))
    (taskId . ,(chat-closeout-task-id closeout))
    (runId . ,(chat-closeout-run-id closeout))
    (planId . ,(chat-closeout-plan-id closeout))
    (workspaceId . ,(chat-closeout-workspace-id closeout))
    (status . ,(symbol-name (chat-closeout-status closeout)))
    (conditions .
                ,(vconcat
                  (mapcar #'chat-closeout--condition-to-alist
                          (chat-closeout-conditions closeout))))
    (createdAtMs . ,(chat-closeout-created-at-ms closeout))
    (updatedAtMs . ,(chat-closeout-updated-at-ms closeout))))

(defun chat-closeout-from-alist (data)
  "Decode and validate exact closeout DATA."
  (chat-closeout--validate-fields
   data chat-closeout-record-fields "closeout record")
  (chat-closeout-validate
   (chat-closeout-create-record
    :id (alist-get 'id data)
    :revision (alist-get 'revision data)
    :session-id (alist-get 'sessionId data)
    :task-id (alist-get 'taskId data)
    :run-id (alist-get 'runId data)
    :plan-id (alist-get 'planId data)
    :workspace-id (alist-get 'workspaceId data)
    :status (chat-closeout--enum
             (alist-get 'status data) chat-closeout-statuses "status")
    :conditions
    (mapcar #'chat-closeout--condition-from-alist
            (append (alist-get 'conditions data) nil))
    :created-at-ms (alist-get 'createdAtMs data)
    :updated-at-ms (alist-get 'updatedAtMs data))))

(defun chat-closeout--derive-status (conditions)
  "Return aggregate closeout status for CONDITIONS."
  (let ((required (seq-filter #'chat-closeout-condition-required conditions)))
    (cond
     ((seq-every-p
       (lambda (condition)
         (eq (chat-closeout-condition-status condition) 'satisfied))
       required)
      'completed)
     ((seq-some
       (lambda (condition)
         (eq (chat-closeout-condition-status condition) 'failed))
       required)
      'partial)
     (t 'active))))

(defun chat-closeout-validate (closeout)
  "Validate and return CLOSEOUT."
  (unless (and (chat-closeout-p closeout)
               (stringp (chat-closeout-id closeout))
               (stringp (chat-closeout-session-id closeout))
               (stringp (chat-closeout-task-id closeout))
               (stringp (chat-closeout-run-id closeout))
               (integerp (chat-closeout-revision closeout))
               (> (chat-closeout-revision closeout) 0)
               (memq (chat-closeout-status closeout) chat-closeout-statuses)
               (chat-closeout-conditions closeout)
               (<= (length (chat-closeout-conditions closeout))
                   chat-closeout-max-conditions))
    (signal 'chat-closeout-invalid '("invalid closeout header")))
  (let ((names (make-hash-table :test 'equal)))
    (dolist (condition (chat-closeout-conditions closeout))
      (unless (and
               (chat-closeout--valid-name-p
                (chat-closeout-condition-name condition))
               (not (gethash (chat-closeout-condition-name condition) names))
               (memq (chat-closeout-condition-scope condition)
                     chat-closeout-condition-scopes)
               (memq (chat-closeout-condition-status condition)
                     chat-closeout-condition-statuses)
               (memq (chat-closeout-condition-retry-policy condition)
                     chat-closeout-retry-policies)
               (integerp (chat-closeout-condition-attempts condition))
               (>= (chat-closeout-condition-attempts condition) 0)
               (or (not (eq (chat-closeout-condition-status condition)
                            'satisfied))
                   (chat-closeout--valid-evidence-id-p
                    (chat-closeout-condition-evidence-id condition)))
               (or (not (eq (chat-closeout-condition-status condition) 'failed))
                   (not (string-empty-p
                         (or (chat-closeout-condition-error condition) ""))))
               (or (not (eq (chat-closeout-condition-status condition) 'skipped))
                   (not (chat-closeout-condition-required condition))))
        (signal 'chat-closeout-invalid
                (list "invalid condition"
                      (chat-closeout-condition-name condition))))
      (puthash (chat-closeout-condition-name condition) t names)))
  (unless (eq (chat-closeout-status closeout)
              (chat-closeout--derive-status
               (chat-closeout-conditions closeout)))
    (signal 'chat-closeout-invalid '("aggregate status mismatch")))
  closeout)

(defun chat-closeout--parse-line (line)
  "Parse one non-empty closeout LINE or signal corruption."
  (unless (string-empty-p line)
    (condition-case err
        (let ((json-object-type 'alist)
              (json-array-type 'list)
              (json-key-type 'symbol))
          (json-read-from-string line))
      (error
       (signal 'chat-closeout-invalid
               (list "invalid closeout stream record"
                     (error-message-string err)))))))

(defun chat-closeout--read-records (session-or-id)
  "Return valid closeout snapshots for SESSION-OR-ID."
  (let ((file (chat-closeout--file session-or-id)) records)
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
                  (when-let ((record (chat-closeout--parse-line line)))
                    (chat-closeout-from-alist record)
                    (push record records))
                (chat-closeout-invalid
                 (unless (and tail-p (not terminated-p))
                   (signal (car err) (cdr err)))))
              (forward-line 1))))))
    (nreverse records)))

(defun chat-closeout-list (session-or-id)
  "Return latest closeouts for SESSION-OR-ID in creation order."
  (let ((latest (make-hash-table :test 'equal)))
    (dolist (record (chat-closeout--read-records session-or-id))
      (puthash (alist-get 'id record) record latest))
    (let (result)
      (maphash
       (lambda (_id record)
         (push (chat-closeout-from-alist record) result))
       latest)
      (sort result
            (lambda (left right)
              (< (chat-closeout-created-at-ms left)
                 (chat-closeout-created-at-ms right)))))))

(defun chat-closeout-ui-projection (session-or-id)
  "Return a bounded unresolved-closeout projection for SESSION-OR-ID."
  (let* ((closeouts
          (reverse
           (seq-filter
            (lambda (closeout)
              (memq (chat-closeout-status closeout) '(active partial)))
            (chat-closeout-list session-or-id))))
         (count (length closeouts)))
    (when (> count 0)
      (list :count count
            :failed (seq-count
                     (lambda (closeout)
                       (eq (chat-closeout-status closeout) 'partial))
                     closeouts)
            :closeouts (seq-take closeouts chat-closeout-ui-limit)
            :omitted (max 0 (- count chat-closeout-ui-limit))))))

(defun chat-closeout-get (session-or-id closeout-id)
  "Return CLOSEOUT-ID owned by SESSION-OR-ID, or nil."
  (seq-find
   (lambda (closeout) (equal closeout-id (chat-closeout-id closeout)))
   (chat-closeout-list session-or-id)))

(defun chat-closeout-for-task (session-or-id task-id)
  "Return the latest closeout for TASK-ID, or nil."
  (car (last
        (seq-filter
         (lambda (closeout) (equal task-id (chat-closeout-task-id closeout)))
         (chat-closeout-list session-or-id)))))

(defun chat-closeout--condition (closeout name)
  "Return NAME condition from CLOSEOUT, or signal."
  (or (seq-find
       (lambda (condition)
         (equal name (chat-closeout-condition-name condition)))
       (chat-closeout-conditions closeout))
      (signal 'chat-closeout-invalid (list "unknown condition" name))))

(defun chat-closeout--emit (closeout type &optional condition)
  "Emit TYPE for CLOSEOUT and optional CONDITION."
  (chat-event-emit
   type
   :session-id (chat-closeout-session-id closeout)
   :task-id (chat-closeout-task-id closeout)
   :source 'closeout
   :subject closeout
   :payload
   (append
    `((closeout_id . ,(chat-closeout-id closeout))
      (task_id . ,(chat-closeout-task-id closeout))
      (run_id . ,(chat-closeout-run-id closeout))
      (revision . ,(chat-closeout-revision closeout))
      (status . ,(symbol-name (chat-closeout-status closeout))))
    (when condition
      `((condition . ,(chat-closeout-condition-name condition))
        (condition_status .
                          ,(symbol-name
                            (chat-closeout-condition-status condition)))
        (evidence_id . ,(chat-closeout-condition-evidence-id condition)))))))

(defun chat-closeout--append (closeout type &optional condition)
  "Append CLOSEOUT snapshot and emit TYPE for optional CONDITION."
  (chat-closeout-validate closeout)
  (let* ((file (chat-closeout--file (chat-closeout-session-id closeout)))
         (line (concat (json-encode (chat-closeout-to-alist closeout)) "\n"))
         (coding-system-for-write 'utf-8))
    (make-directory (file-name-directory file) t)
    (write-region line nil file t 'silent))
  (chat-closeout--emit closeout type condition)
  closeout)

(defun chat-closeout--normalize-condition (data now)
  "Return a pending condition from descriptor DATA at NOW."
  (chat-closeout--validate-fields
   data chat-closeout-condition-descriptor-fields "invalid condition")
  (let ((name (alist-get 'name data))
        (scope (chat-closeout--enum
                (alist-get 'scope data)
                chat-closeout-condition-scopes "scope"))
        (retry (chat-closeout--enum
                (alist-get 'retryPolicy data)
                chat-closeout-retry-policies "retryPolicy"))
        (required (chat-closeout--boolean
                   (alist-get 'required data) "required")))
    (chat-closeout-condition-create
     :name name :scope scope :required required :retry-policy retry
     :status 'pending :attempts 0 :updated-at-ms now)))

(defun chat-closeout--declaration (closeout)
  "Return the immutable declaration represented by CLOSEOUT."
  `((sessionId . ,(chat-closeout-session-id closeout))
    (taskId . ,(chat-closeout-task-id closeout))
    (runId . ,(chat-closeout-run-id closeout))
    (planId . ,(chat-closeout-plan-id closeout))
    (workspaceId . ,(chat-closeout-workspace-id closeout))
    (conditions
     . ,(mapcar
         (lambda (condition)
           `((name . ,(chat-closeout-condition-name condition))
             (scope . ,(chat-closeout-condition-scope condition))
             (required . ,(chat-closeout-condition-required condition))
             (retryPolicy
              . ,(chat-closeout-condition-retry-policy condition))))
         (chat-closeout-conditions closeout)))))

(cl-defun chat-closeout--open-unlocked
    (session-or-id task-id run-id postconditions
                   &key id plan-id workspace-id)
  "Create one composed closeout without acquiring the stream lock."
  (let* ((session-id (chat-closeout--session-id session-or-id))
         (id (or id (chat-closeout--new-id)))
         (existing (chat-closeout-get session-id id))
         (now (chat-closeout--now))
         (conditions
          (mapcar (lambda (data)
                    (chat-closeout--normalize-condition data now))
                  postconditions))
         (declared
          (chat-closeout-create-record
           :id id :session-id session-id :task-id task-id :run-id run-id
           :plan-id plan-id :workspace-id workspace-id :status 'active
           :conditions conditions :created-at-ms now :updated-at-ms now)))
    (if (null existing)
        (chat-closeout--append declared 'closeout-opened)
      (unless (equal (chat-closeout--declaration existing)
                     (chat-closeout--declaration declared))
        (signal 'chat-closeout-invalid
                (list "closeout id already owns another declaration" id)))
      existing)))

(cl-defun chat-closeout-open
    (session-or-id task-id run-id postconditions
                   &key id plan-id workspace-id)
  "Create one composed closeout with required POSTCONDITIONS."
  (chat-closeout--call-with-lock
   session-or-id
   (lambda ()
     (chat-closeout--open-unlocked
      session-or-id task-id run-id postconditions
      :id id :plan-id plan-id :workspace-id workspace-id))))

(cl-defun chat-closeout--record-condition-unlocked
    (session-or-id closeout-id expected-revision name status
                   &key evidence-id summary error)
  "Record one condition without acquiring the stream lock."
  (let* ((original
          (or (chat-closeout-get session-or-id closeout-id)
              (signal 'chat-closeout-not-found (list closeout-id))))
         (old-condition (chat-closeout--condition original name)))
    (when (and (eq status (chat-closeout-condition-status old-condition))
               (equal evidence-id
                      (chat-closeout-condition-evidence-id old-condition))
               (equal (chat-closeout--bounded summary)
                      (chat-closeout-condition-summary old-condition))
               (equal (chat-closeout--bounded error)
                      (chat-closeout-condition-error old-condition)))
      (cl-return-from chat-closeout--record-condition-unlocked
        (chat-closeout-from-alist (chat-closeout-to-alist original))))
    (unless (= expected-revision (chat-closeout-revision original))
      (signal 'chat-closeout-stale
              (list closeout-id (chat-closeout-revision original))))
    (let* ((closeout (chat-closeout-from-alist
                      (chat-closeout-to-alist original)))
           (condition (chat-closeout--condition closeout name))
           (from (chat-closeout-condition-status condition))
           (retry (chat-closeout-condition-retry-policy condition))
           (allowed
            (pcase from
              ('pending '(satisfied failed skipped))
              ('failed (and (not (eq retry 'never)) '(pending satisfied failed)))
              ('satisfied nil)
              ('skipped nil))))
      (unless (memq status allowed)
        (signal 'chat-closeout-invalid-transition (list name from status)))
      (when (and (eq status 'skipped)
                 (chat-closeout-condition-required condition))
        (signal 'chat-closeout-invalid-transition
                (list name "required condition cannot be skipped")))
      (setf (chat-closeout-condition-status condition) status
            (chat-closeout-condition-evidence-id condition) evidence-id
            (chat-closeout-condition-evidence-digest condition)
            (and evidence-id (secure-hash 'sha256 evidence-id))
            (chat-closeout-condition-summary condition)
            (chat-closeout--bounded summary)
            (chat-closeout-condition-error condition)
            (chat-closeout--bounded error)
            (chat-closeout-condition-updated-at-ms condition)
            (chat-closeout--now))
      (when (and (memq status '(satisfied failed))
                 (not (eq from status)))
        (cl-incf (chat-closeout-condition-attempts condition)))
      (setf (chat-closeout-revision closeout) (1+ expected-revision)
            (chat-closeout-updated-at-ms closeout) (chat-closeout--now)
            (chat-closeout-status closeout)
            (chat-closeout--derive-status (chat-closeout-conditions closeout)))
      (chat-closeout--append closeout 'closeout-condition-recorded condition))))

(cl-defun chat-closeout-record-condition
    (session-or-id closeout-id expected-revision name status
                   &key evidence-id summary error)
  "Record one closeout condition at EXPECTED-REVISION."
  (chat-closeout--call-with-lock
   session-or-id
   (lambda ()
     (chat-closeout--record-condition-unlocked
      session-or-id closeout-id expected-revision name status
      :evidence-id evidence-id :summary summary :error error))))

(defun chat-closeout-required-ready-p (closeout &optional except-name)
  "Return non-nil when required CLOSEOUT conditions except EXCEPT-NAME pass."
  (seq-every-p
   (lambda (condition)
     (or (equal except-name (chat-closeout-condition-name condition))
         (not (chat-closeout-condition-required condition))
         (eq (chat-closeout-condition-status condition) 'satisfied)))
   (chat-closeout-conditions closeout)))

(defun chat-closeout-summary (closeout)
  "Return a bounded public summary of CLOSEOUT."
  `((id . ,(chat-closeout-id closeout))
    (revision . ,(chat-closeout-revision closeout))
    (status . ,(symbol-name (chat-closeout-status closeout)))
    (taskId . ,(chat-closeout-task-id closeout))
    (conditions .
                ,(vconcat
                  (mapcar
                   (lambda (condition)
                     `((name . ,(chat-closeout-condition-name condition))
                       (scope .
                              ,(symbol-name
                                (chat-closeout-condition-scope condition)))
                       (status .
                               ,(symbol-name
                                 (chat-closeout-condition-status condition)))
                       (required .
                                 ,(if (chat-closeout-condition-required condition)
                                      t :json-false))
                       (retryPolicy .
                                    ,(symbol-name
                                      (chat-closeout-condition-retry-policy
                                       condition)))
                       (evidenceId .
                                   ,(chat-closeout-condition-evidence-id
                                     condition))
                       (summary . ,(chat-closeout-condition-summary condition))
                       (error . ,(chat-closeout-condition-error condition))))
                   (chat-closeout-conditions closeout))))))

(defun chat-closeout--observation (value)
  "Normalize observer VALUE into a result plist."
  (cond
   ((eq value t) '(:satisfied t))
   ((listp value) value)
   (t '(:satisfied nil))))

(cl-defun chat-closeout-retry-condition
    (session-or-id closeout-id expected-revision name observe-fn
                   &optional execute-fn)
  "Observe and safely retry one failed or pending closeout condition.

OBSERVE-FN returns a plist with `:satisfied', `:evidence-id' and `:summary'.
An `idempotent' condition may invoke EXECUTE-FN only after observation says its
postcondition is absent.  A `never' condition cannot execute again."
  (let* ((closeout
          (or (chat-closeout-get session-or-id closeout-id)
              (signal 'chat-closeout-not-found (list closeout-id))))
         (condition (chat-closeout--condition closeout name))
         (policy (chat-closeout-condition-retry-policy condition)))
    (unless (= expected-revision (chat-closeout-revision closeout))
      (signal 'chat-closeout-stale
              (list closeout-id (chat-closeout-revision closeout))))
    (when (eq (chat-closeout-condition-status condition) 'satisfied)
      (cl-return-from chat-closeout-retry-condition closeout))
    (when (eq policy 'never)
      (signal 'chat-closeout-unsafe-retry (list name policy)))
    (let ((observation (chat-closeout--observation (funcall observe-fn))))
      (if (plist-get observation :satisfied)
          (chat-closeout-record-condition
           session-or-id closeout-id expected-revision name 'satisfied
           :evidence-id (plist-get observation :evidence-id)
           :summary (plist-get observation :summary))
        (if (eq policy 'observe)
            (chat-closeout-record-condition
             session-or-id closeout-id expected-revision name 'failed
             :error "Observed postcondition is not satisfied."
             :summary (plist-get observation :summary))
          (unless (functionp execute-fn)
            (signal 'chat-closeout-unsafe-retry
                    (list name "missing idempotent executor")))
          (condition-case err
              (progn
                (funcall execute-fn)
                (setq observation
                      (chat-closeout--observation (funcall observe-fn)))
                (if (plist-get observation :satisfied)
                    (chat-closeout-record-condition
                     session-or-id closeout-id expected-revision name 'satisfied
                     :evidence-id (plist-get observation :evidence-id)
                     :summary (plist-get observation :summary))
                  (chat-closeout-record-condition
                   session-or-id closeout-id expected-revision name 'failed
                   :error "Postcondition remains unsatisfied after retry."
                   :summary (plist-get observation :summary))))
            (error
             (chat-closeout-record-condition
              session-or-id closeout-id expected-revision name 'failed
              :error (error-message-string err))
             (signal (car err) (cdr err)))))))))

(provide 'chat-closeout)
;;; chat-closeout.el ends here
