;;; che-authorization.el --- Exact operation authorizations -*- lexical-binding: t -*-
;; Copyright (C) 2026 che contributors
;; Author: che contributors
;; Keywords: chat, tools, safety

;;; Commentary:

;; An authorization is authority for one exact operation proposal.  It never
;; names a whole tool, command prefix, or directory.  The proposal identity is
;; bound to its session, task, repository, operation, resource set, and command
;; plan.  Expiry and remaining-use checks are part of matching, not cleanup
;; conveniences, so stale state cannot mint authority.

;;; Code:

(require 'cl-lib)
(require 'seq)
(require 'subr-x)

(declare-function che-session-authorizations "che-session" (session))
(declare-function che-session-id "che-session" (session))
(declare-function che-session-set-authorizations "che-session" (session records))

(defgroup che-authorization nil
  "Exact authority for prepared tool operations."
  :group 'chat)

(defconst che-authorization-sources '(human)
  "Sources currently permitted to mint reusable authority.")

(defconst che-authorization-store-fields '(:records)
  "Exact fields in the persistent authorization store.")

(defconst che-authorization-record-fields
  '(:id :source :session-id :task-id :repository-id :operation
    :resource-set-digest :command-plan-digest :created-at :expires-at
    :remaining-uses :decision-evidence-id)
  "Exact fields in one persistent authorization record.")

(defconst che-authorization-receipt-consents
  '(dangerous authorization rule human guard)
  "Approval outcomes that may issue one transient execution receipt.")

(defconst che-authorization-receipt-ttl-ms 60000
  "Maximum lifetime of an unclaimed approval receipt.")

(defcustom che-authorization-file
  (expand-file-name "~/.che/authorizations.eld")
  "Where explicitly persistent operation authorizations are stored."
  :type 'file
  :group 'che-authorization)

(defcustom che-authorization-persist t
  "Whether persistent authorizations are written to `che-authorization-file'."
  :type 'boolean
  :group 'che-authorization)

(defcustom che-authorization-session-ttl-seconds (* 8 60 60)
  "Lifetime of a session-scoped exact operation authorization."
  :type 'integer
  :group 'che-authorization)

(defcustom che-authorization-persistent-ttl-seconds (* 24 60 60)
  "Lifetime of a persistent exact operation authorization."
  :type 'integer
  :group 'che-authorization)

(defcustom che-authorization-default-use-limit 32
  "Maximum future uses of a remembered exact operation authorization."
  :type 'integer
  :group 'che-authorization)

(define-error 'che-authorization-invalid "Invalid exact authorization record")

(cl-defstruct
    (che-authorization-record
     (:constructor che-authorization-record-create
                   (&key id source session-id task-id repository-id operation
                         resource-set-digest command-plan-digest created-at
                         expires-at remaining-uses decision-evidence-id)))
  "Authority for one exact prepared operation proposal."
  id source session-id task-id repository-id operation resource-set-digest
  command-plan-digest created-at expires-at remaining-uses decision-evidence-id)

(cl-defstruct
    (che-authorization-receipt
     (:constructor che-authorization-receipt-create
                   (&key id consent session-id task-id repository-id operation
                         resource-set-digest command-plan-digest issued-at
                         expires-at decision-evidence-id authorization-id)))
  "Transient proof that one exact prepared call passed approval.

Receipts are runtime capabilities, not durable authorizations.  They contain
only bounded identity and digest fields, are registered in memory when issued,
and may be claimed once by an execution adapter."
  id consent session-id task-id repository-id operation resource-set-digest
  command-plan-digest issued-at expires-at decision-evidence-id authorization-id)

(defvar che-authorization--persistent-records nil
  "Persistent authorization records loaded from disk.")

(defvar che-authorization--persistent-loaded nil
  "Whether persistent authorization records were loaded in this Emacs.")

(defvar che-authorization--id-sequence 0
  "Process-local suffix used to make authorization ids unique.")

(defvar che-authorization--receipts (make-hash-table :test 'equal)
  "Unclaimed transient approval receipts keyed by opaque ID.")

(defun che-authorization--now-ms ()
  "Return the current Unix time in milliseconds."
  (round (* 1000 (float-time))))

(defun che-authorization-new-id ()
  "Return a fresh authorization id."
  (format "authorization-%d-%d"
          (che-authorization--now-ms)
          (cl-incf che-authorization--id-sequence)))

(defun che-authorization-new-receipt-id ()
  "Return a fresh transient approval receipt ID."
  (format "approval-receipt-%d-%d"
          (che-authorization--now-ms)
          (cl-incf che-authorization--id-sequence)))

(defun che-authorization--bounded-string-p (value &optional limit)
  "Return non-nil when VALUE is a non-empty string within LIMIT bytes."
  (and (stringp value)
       (not (string-empty-p value))
       (<= (string-bytes value) (or limit 512))))

(defun che-authorization--sha256-digest-p (value)
  "Return non-nil when VALUE is one lowercase SHA-256 digest."
  (and (stringp value)
       (string-match-p "\\`[0-9a-f]\\{64\\}\\'" value)))

(defun che-authorization--validate-plist-fields (data fields label)
  "Require DATA to contain every member of FIELDS exactly once for LABEL."
  (unless (and (proper-list-p data) (cl-evenp (length data)))
    (signal 'che-authorization-invalid
            (list (format "%s is not a plist" label))))
  (let ((keys (cl-loop for (key _value) on data by #'cddr collect key)))
    (dolist (key keys)
      (unless (memq key fields)
        (signal 'che-authorization-invalid
                (list (format "%s has unknown field: %S" label key)))))
    (dolist (field fields)
      (unless (= 1 (seq-count (lambda (key) (eq key field)) keys))
        (signal 'che-authorization-invalid
                (list (format "%s must contain field exactly once: %S"
                              label field))))))
  data)

(defun che-authorization--prune-expired-receipts (&optional now)
  "Discard transient receipts that are no longer live at NOW."
  (let ((now (or now (che-authorization--now-ms)))
        expired)
    (maphash
     (lambda (id receipt)
       (unless (che-authorization-receipt-valid-p receipt now)
         (push id expired)))
     che-authorization--receipts)
    (dolist (id expired)
      (remhash id che-authorization--receipts))))

(defun che-authorization-valid-p (record)
  "Return non-nil when RECORD has the complete exact schema."
  (and (che-authorization-record-p record)
       (che-authorization--bounded-string-p
        (che-authorization-record-id record) 256)
       (memq (che-authorization-record-source record)
             che-authorization-sources)
       (che-authorization--bounded-string-p
        (che-authorization-record-session-id record) 256)
       (che-authorization--bounded-string-p
        (che-authorization-record-task-id record) 256)
       (che-authorization--bounded-string-p
        (che-authorization-record-repository-id record) 128)
       (che-authorization--bounded-string-p
        (che-authorization-record-operation record) 256)
       (che-authorization--bounded-string-p
        (che-authorization-record-resource-set-digest record) 128)
       (che-authorization--bounded-string-p
        (che-authorization-record-command-plan-digest record) 128)
       (integerp (che-authorization-record-created-at record))
       (integerp (che-authorization-record-expires-at record))
       (> (che-authorization-record-expires-at record)
          (che-authorization-record-created-at record))
       (integerp (che-authorization-record-remaining-uses record))
       (> (che-authorization-record-remaining-uses record) 0)
       (che-authorization--bounded-string-p
        (che-authorization-record-decision-evidence-id record) 256)))

(defun che-authorization-receipt-valid-p (receipt &optional now)
  "Return non-nil when RECEIPT has the complete live transient schema at NOW."
  (and (che-authorization-receipt-p receipt)
       (che-authorization--bounded-string-p
        (che-authorization-receipt-id receipt) 256)
       (memq (che-authorization-receipt-consent receipt)
             che-authorization-receipt-consents)
       (che-authorization--bounded-string-p
        (che-authorization-receipt-session-id receipt) 256)
       (che-authorization--bounded-string-p
        (che-authorization-receipt-task-id receipt) 256)
       (che-authorization--sha256-digest-p
        (che-authorization-receipt-repository-id receipt))
       (che-authorization--bounded-string-p
        (che-authorization-receipt-operation receipt) 256)
       (che-authorization--sha256-digest-p
        (che-authorization-receipt-resource-set-digest receipt))
       (che-authorization--sha256-digest-p
        (che-authorization-receipt-command-plan-digest receipt))
       (integerp (che-authorization-receipt-issued-at receipt))
       (integerp (che-authorization-receipt-expires-at receipt))
       (> (che-authorization-receipt-expires-at receipt)
          (or now (che-authorization--now-ms)))
       (che-authorization--bounded-string-p
        (che-authorization-receipt-decision-evidence-id receipt) 256)
       (or (null (che-authorization-receipt-authorization-id receipt))
           (che-authorization--bounded-string-p
            (che-authorization-receipt-authorization-id receipt) 256))))

(defun che-authorization-issue-receipt
    (proposal consent &optional authorization-id)
  "Issue one transient receipt for exact PROPOSAL allowed by CONSENT."
  (unless (memq consent che-authorization-receipt-consents)
    (signal 'che-authorization-invalid
            (list "receipt consent" consent)))
  (let* ((now (che-authorization--now-ms))
         (receipt
          (che-authorization-receipt-create
           :id (che-authorization-new-receipt-id)
           :consent consent
           :session-id (plist-get proposal :session-id)
           :task-id (plist-get proposal :task-id)
           :repository-id (plist-get proposal :repository-id)
           :operation (plist-get proposal :operation)
           :resource-set-digest (plist-get proposal :resource-set-digest)
           :command-plan-digest (plist-get proposal :command-plan-digest)
           :issued-at now
           :expires-at (+ now che-authorization-receipt-ttl-ms)
           :decision-evidence-id (plist-get proposal :decision-evidence-id)
           :authorization-id authorization-id)))
    (che-authorization--prune-expired-receipts now)
    (unless (che-authorization-receipt-valid-p receipt now)
      (signal 'che-authorization-invalid
              (list "invalid receipt proposal")))
    (puthash (che-authorization-receipt-id receipt)
             receipt che-authorization--receipts)
    receipt))

(defun che-authorization-discard-receipt (receipt)
  "Discard RECEIPT when it is still the registered transient instance."
  (let* ((id (and (che-authorization-receipt-p receipt)
                  (che-authorization-receipt-id receipt)))
         (registered (and id (gethash id che-authorization--receipts))))
    (when (and registered (equal registered receipt))
      (remhash id che-authorization--receipts)
      t)))

(defun che-authorization-consume-receipt (receipt)
  "Consume RECEIPT once and return it, or signal on stale or forged input.

Any claim attempt invalidates the registered ID before validation, so a
mismatched claim cannot leave reusable authority behind."
  (let* ((id (and (che-authorization-receipt-p receipt)
                  (che-authorization-receipt-id receipt)))
         (registered (and id (gethash id che-authorization--receipts))))
    (when id
      (remhash id che-authorization--receipts))
    (unless (and registered
                 (equal registered receipt)
                 (che-authorization-receipt-valid-p registered))
      (signal 'che-authorization-invalid
              (list "approval receipt is missing, stale, or already used" id)))
    registered))

(defun che-authorization--to-plist (record)
  "Return the complete writable plist for RECORD."
  (list :id (che-authorization-record-id record)
        :source (che-authorization-record-source record)
        :session-id (che-authorization-record-session-id record)
        :task-id (che-authorization-record-task-id record)
        :repository-id (che-authorization-record-repository-id record)
        :operation (che-authorization-record-operation record)
        :resource-set-digest
        (che-authorization-record-resource-set-digest record)
        :command-plan-digest
        (che-authorization-record-command-plan-digest record)
        :created-at (che-authorization-record-created-at record)
        :expires-at (che-authorization-record-expires-at record)
        :remaining-uses (che-authorization-record-remaining-uses record)
        :decision-evidence-id
        (che-authorization-record-decision-evidence-id record)))

(defun che-authorization--from-plist (entry)
  "Decode exact authorization ENTRY or signal."
  (che-authorization--validate-plist-fields
   entry che-authorization-record-fields "authorization record")
  (let ((record
         (che-authorization-record-create
          :id (plist-get entry :id)
          :source (plist-get entry :source)
          :session-id (plist-get entry :session-id)
          :task-id (plist-get entry :task-id)
          :repository-id (plist-get entry :repository-id)
          :operation (plist-get entry :operation)
          :resource-set-digest (plist-get entry :resource-set-digest)
          :command-plan-digest (plist-get entry :command-plan-digest)
          :created-at (plist-get entry :created-at)
          :expires-at (plist-get entry :expires-at)
          :remaining-uses (plist-get entry :remaining-uses)
          :decision-evidence-id (plist-get entry :decision-evidence-id))))
    (unless (che-authorization-valid-p record)
      (signal 'che-authorization-invalid (list entry)))
    record))

(defun che-authorization-usable-p (record &optional now)
  "Return non-nil when RECORD remains live and has uses at NOW."
  (and (che-authorization-valid-p record)
       (> (che-authorization-record-expires-at record)
          (or now (che-authorization--now-ms)))
       (> (che-authorization-record-remaining-uses record) 0)))

(defun che-authorization-load ()
  "Load exact persistent records, rejecting any unsupported file shape."
  (setq che-authorization--persistent-loaded t
        che-authorization--persistent-records nil)
  (when (and che-authorization-persist
             (file-readable-p che-authorization-file))
    (condition-case err
        (with-temp-buffer
          (insert-file-contents che-authorization-file)
          (let ((text (buffer-string)))
            (pcase-let* ((`(,data . ,position) (read-from-string text)))
              (che-authorization--validate-plist-fields
               data che-authorization-store-fields "authorization store")
              (let ((entries (plist-get data :records)))
                (unless (and (listp entries)
                           (string-match-p
                            "\\`[[:space:]]*\\'" (substring text position)))
                  (signal 'che-authorization-invalid (list data)))
                (setq che-authorization--persistent-records
                      (seq-filter #'che-authorization-usable-p
                                  (mapcar #'che-authorization--from-plist
                                          entries)))))))
      (che-authorization-invalid
       (signal (car err) (cdr err)))
      (error
       (signal 'che-authorization-invalid
               (list (error-message-string err))))))
  che-authorization--persistent-records)

(defun che-authorization-save ()
  "Atomically persist live exact authorization records."
  (when che-authorization-persist
    (let* ((directory (file-name-directory che-authorization-file))
           (temp nil))
      (make-directory directory t)
      (setq temp (make-temp-file (expand-file-name ".authorizations-" directory)))
      (unwind-protect
          (progn
            (with-temp-file temp
              (insert ";; che exact operation authorizations.\n")
              (let ((print-length nil) (print-level nil))
                (prin1
                 (list :records
                       (mapcar #'che-authorization--to-plist
                               (seq-filter #'che-authorization-usable-p
                                           che-authorization--persistent-records)))
                 (current-buffer)))
              (insert "\n"))
            (set-file-modes temp #o600)
            (rename-file temp che-authorization-file t)
            (setq temp nil))
        (when (and temp (file-exists-p temp))
          (delete-file temp))))))

(defun che-authorization-persistent-records ()
  "Return live persistent records, loading them once."
  (unless che-authorization--persistent-loaded
    (che-authorization-load))
  (setq che-authorization--persistent-records
        (seq-filter #'che-authorization-usable-p
                    che-authorization--persistent-records)))

(defun che-authorization-session-records (session)
  "Return live exact records owned by SESSION."
  (when session
    (let ((records
           (seq-filter #'che-authorization-usable-p
                       (or (che-session-authorizations session) nil))))
      (unless (equal records (che-session-authorizations session))
        (che-session-set-authorizations session records))
      records)))

(defun che-authorizations (&optional session)
  "Return live exact operation authorizations for SESSION."
  (append (che-authorization-session-records session)
          (che-authorization-persistent-records)))

(defun che-authorization--same-proposal-p (record proposal)
  "Return non-nil when RECORD exactly matches PROPOSAL."
  (and
   (equal (che-authorization-record-session-id record)
          (plist-get proposal :session-id))
   (equal (che-authorization-record-task-id record)
          (plist-get proposal :task-id))
   (equal (che-authorization-record-repository-id record)
          (plist-get proposal :repository-id))
   (equal (che-authorization-record-operation record)
          (plist-get proposal :operation))
   (equal (che-authorization-record-resource-set-digest record)
          (plist-get proposal :resource-set-digest))
   (equal (che-authorization-record-command-plan-digest record)
          (plist-get proposal :command-plan-digest))))

(defun che-authorization--same-authority-p (left right)
  "Return non-nil when LEFT and RIGHT authorize the same exact proposal."
  (che-authorization--same-proposal-p
   left
   (list :session-id (che-authorization-record-session-id right)
         :task-id (che-authorization-record-task-id right)
         :repository-id (che-authorization-record-repository-id right)
         :operation (che-authorization-record-operation right)
         :resource-set-digest
         (che-authorization-record-resource-set-digest right)
         :command-plan-digest
         (che-authorization-record-command-plan-digest right))))

(defun che-authorization-match (proposal &optional session)
  "Return a live record exactly covering PROPOSAL in SESSION."
  (let ((matches
         (seq-filter
          (lambda (record)
            (and (che-authorization-usable-p record)
                 (che-authorization--same-proposal-p record proposal)))
          (che-authorizations session))))
    (when (cdr matches)
      (signal 'che-authorization-invalid '(duplicate-authority)))
    (car matches)))

(defun che-authorization-add (record storage &optional session)
  "Add exact RECORD to STORAGE, either `session' or `persistent'."
  (unless (che-authorization-valid-p record)
    (signal 'che-authorization-invalid (list record)))
  (unless (and session
               (equal (che-authorization-record-session-id record)
                      (che-session-id session)))
    (signal 'che-authorization-invalid '(session-mismatch)))
  (pcase storage
    ('session
     (when (seq-some
            (lambda (existing)
              (che-authorization--same-authority-p existing record))
            (che-authorization-persistent-records))
       (signal 'che-authorization-invalid '(cross-store-duplicate)))
     (che-session-set-authorizations
      session
      (cons record
            (seq-remove
             (lambda (existing)
               (che-authorization--same-authority-p existing record))
             (che-authorization-session-records session)))))
    ('persistent
     (che-authorization-persistent-records)
     (when (seq-some
            (lambda (existing)
              (che-authorization--same-authority-p existing record))
            (che-authorization-session-records session))
       (signal 'che-authorization-invalid '(cross-store-duplicate)))
     (let ((before che-authorization--persistent-records))
       (setq che-authorization--persistent-records
             (cons record
                   (seq-remove
                    (lambda (existing)
                      (che-authorization--same-authority-p existing record))
                    che-authorization--persistent-records)))
       (condition-case err
           (che-authorization-save)
         (error
          (setq che-authorization--persistent-records before)
          (signal (car err) (cdr err))))))
    (_ (signal 'che-authorization-invalid (list storage))))
  record)

(defun che-authorization-consume (record &optional session)
  "Consume one use of RECORD and persist the updated store."
  (unless (che-authorization-usable-p record)
    (signal 'che-authorization-invalid (list record)))
  (let ((session-owned
         (and session (memq record (che-session-authorizations session))))
        (persistent-owned
         (progn (che-authorization-persistent-records)
                (memq record che-authorization--persistent-records))))
    (unless (or session-owned persistent-owned)
      (signal 'che-authorization-invalid '(record-not-stored)))
    (cl-decf (che-authorization-record-remaining-uses record))
    (cond
     (session-owned
      (when (zerop (che-authorization-record-remaining-uses record))
        (che-session-set-authorizations
         session (delq record (che-session-authorizations session)))))
     (persistent-owned
      (let ((before-records che-authorization--persistent-records)
            (before-uses
             (1+ (che-authorization-record-remaining-uses record))))
        (when (zerop (che-authorization-record-remaining-uses record))
          (setq che-authorization--persistent-records
                (seq-remove (lambda (candidate) (eq candidate record))
                            che-authorization--persistent-records)))
        (condition-case err
            (che-authorization-save)
          (error
           (setf (che-authorization-record-remaining-uses record) before-uses)
           (setq che-authorization--persistent-records before-records)
           (signal (car err) (cdr err))))))))
  record)

(defun che-authorization-revoke (record &optional session)
  "Remove RECORD from SESSION or persistent storage."
  (cond
   ((and session (memq record (che-session-authorizations session)))
    (che-session-set-authorizations
     session (delq record (che-session-authorizations session)))
    t)
   ((memq record (che-authorization-persistent-records))
    (let ((before che-authorization--persistent-records))
      (setq che-authorization--persistent-records
            (seq-remove (lambda (candidate) (eq candidate record))
                        che-authorization--persistent-records))
      (condition-case err
          (che-authorization-save)
        (error
         (setq che-authorization--persistent-records before)
         (signal (car err) (cdr err)))))
    t)))

(defun che-authorization-clear-persistent ()
  "Remove every persistent exact authorization."
  (interactive)
  (let ((before-records che-authorization--persistent-records)
        (before-loaded che-authorization--persistent-loaded))
    (setq che-authorization--persistent-records nil
          che-authorization--persistent-loaded t)
    (condition-case err
        (che-authorization-save)
      (error
       (setq che-authorization--persistent-records before-records
             che-authorization--persistent-loaded before-loaded)
       (signal (car err) (cdr err)))))
  (when (called-interactively-p 'interactive)
    (message "Cleared persistent operation authorizations")))

(defun che-authorization-describe (record)
  "Return a bounded one-line description of RECORD."
  (format "%s  %s  task=%s  uses=%d  expires=%s"
          (che-authorization-record-id record)
          (che-authorization-record-operation record)
          (che-authorization-record-task-id record)
          (che-authorization-record-remaining-uses record)
          (format-time-string
           "%FT%T%z"
           (seconds-to-time
            (/ (che-authorization-record-expires-at record) 1000.0)))))

(defun che-authorization-list ()
  "Display all live exact authorizations for the current session."
  (interactive)
  (let ((session (and (boundp 'che--current-session) che--current-session)))
    (with-current-buffer (get-buffer-create "*chat authorizations*")
      (let ((inhibit-read-only t))
        (erase-buffer)
        (insert "Exact operation authorizations in force.\n\n")
        (dolist (record (che-authorizations session))
          (insert (che-authorization-describe record) "\n")))
      (goto-char (point-min))
      (special-mode)
      (display-buffer (current-buffer)))))

(provide 'che-authorization)
;;; che-authorization.el ends here
