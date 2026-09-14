;;; chat-authorization.el --- Exact operation authorizations -*- lexical-binding: t -*-
;; Copyright (C) 2026 chat.el contributors
;; Author: chat.el contributors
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

(declare-function chat-session-authorizations "chat-session" (session))
(declare-function chat-session-id "chat-session" (session))
(declare-function chat-session-set-authorizations "chat-session" (session records))

(defgroup chat-authorization nil
  "Exact authority for prepared tool operations."
  :group 'chat)

(defconst chat-authorization-sources '(human)
  "Sources currently permitted to mint reusable authority.")

(defconst chat-authorization-store-fields '(:records)
  "Exact fields in the persistent authorization store.")

(defconst chat-authorization-record-fields
  '(:id :source :session-id :task-id :repository-id :operation
    :resource-set-digest :command-plan-digest :created-at :expires-at
    :remaining-uses :decision-evidence-id)
  "Exact fields in one persistent authorization record.")

(defconst chat-authorization-receipt-consents
  '(dangerous authorization rule human guard)
  "Approval outcomes that may issue one transient execution receipt.")

(defconst chat-authorization-receipt-ttl-ms 60000
  "Maximum lifetime of an unclaimed approval receipt.")

(defcustom chat-authorization-file
  (expand-file-name "~/.chat/authorizations.eld")
  "Where explicitly persistent operation authorizations are stored."
  :type 'file
  :group 'chat-authorization)

(defcustom chat-authorization-persist t
  "Whether persistent authorizations are written to `chat-authorization-file'."
  :type 'boolean
  :group 'chat-authorization)

(defcustom chat-authorization-session-ttl-seconds (* 8 60 60)
  "Lifetime of a session-scoped exact operation authorization."
  :type 'integer
  :group 'chat-authorization)

(defcustom chat-authorization-persistent-ttl-seconds (* 24 60 60)
  "Lifetime of a persistent exact operation authorization."
  :type 'integer
  :group 'chat-authorization)

(defcustom chat-authorization-default-use-limit 32
  "Maximum future uses of a remembered exact operation authorization."
  :type 'integer
  :group 'chat-authorization)

(define-error 'chat-authorization-invalid "Invalid exact authorization record")

(cl-defstruct
    (chat-authorization-record
     (:constructor chat-authorization-record-create
                   (&key id source session-id task-id repository-id operation
                         resource-set-digest command-plan-digest created-at
                         expires-at remaining-uses decision-evidence-id)))
  "Authority for one exact prepared operation proposal."
  id source session-id task-id repository-id operation resource-set-digest
  command-plan-digest created-at expires-at remaining-uses decision-evidence-id)

(cl-defstruct
    (chat-authorization-receipt
     (:constructor chat-authorization-receipt-create
                   (&key id consent session-id task-id repository-id operation
                         resource-set-digest command-plan-digest issued-at
                         expires-at decision-evidence-id authorization-id)))
  "Transient proof that one exact prepared call passed approval.

Receipts are runtime capabilities, not durable authorizations.  They contain
only bounded identity and digest fields, are registered in memory when issued,
and may be claimed once by an execution adapter."
  id consent session-id task-id repository-id operation resource-set-digest
  command-plan-digest issued-at expires-at decision-evidence-id authorization-id)

(defvar chat-authorization--persistent-records nil
  "Persistent authorization records loaded from disk.")

(defvar chat-authorization--persistent-loaded nil
  "Whether persistent authorization records were loaded in this Emacs.")

(defvar chat-authorization--id-sequence 0
  "Process-local suffix used to make authorization ids unique.")

(defvar chat-authorization--receipts (make-hash-table :test 'equal)
  "Unclaimed transient approval receipts keyed by opaque ID.")

(defun chat-authorization--now-ms ()
  "Return the current Unix time in milliseconds."
  (round (* 1000 (float-time))))

(defun chat-authorization-new-id ()
  "Return a fresh authorization id."
  (format "authorization-%d-%d"
          (chat-authorization--now-ms)
          (cl-incf chat-authorization--id-sequence)))

(defun chat-authorization-new-receipt-id ()
  "Return a fresh transient approval receipt ID."
  (format "approval-receipt-%d-%d"
          (chat-authorization--now-ms)
          (cl-incf chat-authorization--id-sequence)))

(defun chat-authorization--bounded-string-p (value &optional limit)
  "Return non-nil when VALUE is a non-empty string within LIMIT bytes."
  (and (stringp value)
       (not (string-empty-p value))
       (<= (string-bytes value) (or limit 512))))

(defun chat-authorization--sha256-digest-p (value)
  "Return non-nil when VALUE is one lowercase SHA-256 digest."
  (and (stringp value)
       (string-match-p "\\`[0-9a-f]\\{64\\}\\'" value)))

(defun chat-authorization--validate-plist-fields (data fields label)
  "Require DATA to contain every member of FIELDS exactly once for LABEL."
  (unless (and (proper-list-p data) (cl-evenp (length data)))
    (signal 'chat-authorization-invalid
            (list (format "%s is not a plist" label))))
  (let ((keys (cl-loop for (key _value) on data by #'cddr collect key)))
    (dolist (key keys)
      (unless (memq key fields)
        (signal 'chat-authorization-invalid
                (list (format "%s has unknown field: %S" label key)))))
    (dolist (field fields)
      (unless (= 1 (seq-count (lambda (key) (eq key field)) keys))
        (signal 'chat-authorization-invalid
                (list (format "%s must contain field exactly once: %S"
                              label field))))))
  data)

(defun chat-authorization--prune-expired-receipts (&optional now)
  "Discard transient receipts that are no longer live at NOW."
  (let ((now (or now (chat-authorization--now-ms)))
        expired)
    (maphash
     (lambda (id receipt)
       (unless (chat-authorization-receipt-valid-p receipt now)
         (push id expired)))
     chat-authorization--receipts)
    (dolist (id expired)
      (remhash id chat-authorization--receipts))))

(defun chat-authorization-valid-p (record)
  "Return non-nil when RECORD has the complete exact schema."
  (and (chat-authorization-record-p record)
       (chat-authorization--bounded-string-p
        (chat-authorization-record-id record) 256)
       (memq (chat-authorization-record-source record)
             chat-authorization-sources)
       (chat-authorization--bounded-string-p
        (chat-authorization-record-session-id record) 256)
       (chat-authorization--bounded-string-p
        (chat-authorization-record-task-id record) 256)
       (chat-authorization--bounded-string-p
        (chat-authorization-record-repository-id record) 128)
       (chat-authorization--bounded-string-p
        (chat-authorization-record-operation record) 256)
       (chat-authorization--bounded-string-p
        (chat-authorization-record-resource-set-digest record) 128)
       (chat-authorization--bounded-string-p
        (chat-authorization-record-command-plan-digest record) 128)
       (integerp (chat-authorization-record-created-at record))
       (integerp (chat-authorization-record-expires-at record))
       (> (chat-authorization-record-expires-at record)
          (chat-authorization-record-created-at record))
       (integerp (chat-authorization-record-remaining-uses record))
       (> (chat-authorization-record-remaining-uses record) 0)
       (chat-authorization--bounded-string-p
        (chat-authorization-record-decision-evidence-id record) 256)))

(defun chat-authorization-receipt-valid-p (receipt &optional now)
  "Return non-nil when RECEIPT has the complete live transient schema at NOW."
  (and (chat-authorization-receipt-p receipt)
       (chat-authorization--bounded-string-p
        (chat-authorization-receipt-id receipt) 256)
       (memq (chat-authorization-receipt-consent receipt)
             chat-authorization-receipt-consents)
       (chat-authorization--bounded-string-p
        (chat-authorization-receipt-session-id receipt) 256)
       (chat-authorization--bounded-string-p
        (chat-authorization-receipt-task-id receipt) 256)
       (chat-authorization--sha256-digest-p
        (chat-authorization-receipt-repository-id receipt))
       (chat-authorization--bounded-string-p
        (chat-authorization-receipt-operation receipt) 256)
       (chat-authorization--sha256-digest-p
        (chat-authorization-receipt-resource-set-digest receipt))
       (chat-authorization--sha256-digest-p
        (chat-authorization-receipt-command-plan-digest receipt))
       (integerp (chat-authorization-receipt-issued-at receipt))
       (integerp (chat-authorization-receipt-expires-at receipt))
       (> (chat-authorization-receipt-expires-at receipt)
          (or now (chat-authorization--now-ms)))
       (chat-authorization--bounded-string-p
        (chat-authorization-receipt-decision-evidence-id receipt) 256)
       (or (null (chat-authorization-receipt-authorization-id receipt))
           (chat-authorization--bounded-string-p
            (chat-authorization-receipt-authorization-id receipt) 256))))

(defun chat-authorization-issue-receipt
    (proposal consent &optional authorization-id)
  "Issue one transient receipt for exact PROPOSAL allowed by CONSENT."
  (unless (memq consent chat-authorization-receipt-consents)
    (signal 'chat-authorization-invalid
            (list "receipt consent" consent)))
  (let* ((now (chat-authorization--now-ms))
         (receipt
          (chat-authorization-receipt-create
           :id (chat-authorization-new-receipt-id)
           :consent consent
           :session-id (plist-get proposal :session-id)
           :task-id (plist-get proposal :task-id)
           :repository-id (plist-get proposal :repository-id)
           :operation (plist-get proposal :operation)
           :resource-set-digest (plist-get proposal :resource-set-digest)
           :command-plan-digest (plist-get proposal :command-plan-digest)
           :issued-at now
           :expires-at (+ now chat-authorization-receipt-ttl-ms)
           :decision-evidence-id (plist-get proposal :decision-evidence-id)
           :authorization-id authorization-id)))
    (chat-authorization--prune-expired-receipts now)
    (unless (chat-authorization-receipt-valid-p receipt now)
      (signal 'chat-authorization-invalid
              (list "invalid receipt proposal")))
    (puthash (chat-authorization-receipt-id receipt)
             receipt chat-authorization--receipts)
    receipt))

(defun chat-authorization-discard-receipt (receipt)
  "Discard RECEIPT when it is still the registered transient instance."
  (let* ((id (and (chat-authorization-receipt-p receipt)
                  (chat-authorization-receipt-id receipt)))
         (registered (and id (gethash id chat-authorization--receipts))))
    (when (and registered (equal registered receipt))
      (remhash id chat-authorization--receipts)
      t)))

(defun chat-authorization-consume-receipt (receipt)
  "Consume RECEIPT once and return it, or signal on stale or forged input.

Any claim attempt invalidates the registered ID before validation, so a
mismatched claim cannot leave reusable authority behind."
  (let* ((id (and (chat-authorization-receipt-p receipt)
                  (chat-authorization-receipt-id receipt)))
         (registered (and id (gethash id chat-authorization--receipts))))
    (when id
      (remhash id chat-authorization--receipts))
    (unless (and registered
                 (equal registered receipt)
                 (chat-authorization-receipt-valid-p registered))
      (signal 'chat-authorization-invalid
              (list "approval receipt is missing, stale, or already used" id)))
    registered))

(defun chat-authorization--to-plist (record)
  "Return the complete writable plist for RECORD."
  (list :id (chat-authorization-record-id record)
        :source (chat-authorization-record-source record)
        :session-id (chat-authorization-record-session-id record)
        :task-id (chat-authorization-record-task-id record)
        :repository-id (chat-authorization-record-repository-id record)
        :operation (chat-authorization-record-operation record)
        :resource-set-digest
        (chat-authorization-record-resource-set-digest record)
        :command-plan-digest
        (chat-authorization-record-command-plan-digest record)
        :created-at (chat-authorization-record-created-at record)
        :expires-at (chat-authorization-record-expires-at record)
        :remaining-uses (chat-authorization-record-remaining-uses record)
        :decision-evidence-id
        (chat-authorization-record-decision-evidence-id record)))

(defun chat-authorization--from-plist (entry)
  "Decode exact authorization ENTRY or signal."
  (chat-authorization--validate-plist-fields
   entry chat-authorization-record-fields "authorization record")
  (let ((record
         (chat-authorization-record-create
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
    (unless (chat-authorization-valid-p record)
      (signal 'chat-authorization-invalid (list entry)))
    record))

(defun chat-authorization-usable-p (record &optional now)
  "Return non-nil when RECORD remains live and has uses at NOW."
  (and (chat-authorization-valid-p record)
       (> (chat-authorization-record-expires-at record)
          (or now (chat-authorization--now-ms)))
       (> (chat-authorization-record-remaining-uses record) 0)))

(defun chat-authorization-load ()
  "Load exact persistent records, rejecting any unsupported file shape."
  (setq chat-authorization--persistent-loaded t
        chat-authorization--persistent-records nil)
  (when (and chat-authorization-persist
             (file-readable-p chat-authorization-file))
    (condition-case err
        (with-temp-buffer
          (insert-file-contents chat-authorization-file)
          (let ((text (buffer-string)))
            (pcase-let* ((`(,data . ,position) (read-from-string text)))
              (chat-authorization--validate-plist-fields
               data chat-authorization-store-fields "authorization store")
              (let ((entries (plist-get data :records)))
                (unless (and (listp entries)
                           (string-match-p
                            "\\`[[:space:]]*\\'" (substring text position)))
                  (signal 'chat-authorization-invalid (list data)))
                (setq chat-authorization--persistent-records
                      (seq-filter #'chat-authorization-usable-p
                                  (mapcar #'chat-authorization--from-plist
                                          entries)))))))
      (chat-authorization-invalid
       (signal (car err) (cdr err)))
      (error
       (signal 'chat-authorization-invalid
               (list (error-message-string err))))))
  chat-authorization--persistent-records)

(defun chat-authorization-save ()
  "Atomically persist live exact authorization records."
  (when chat-authorization-persist
    (let* ((directory (file-name-directory chat-authorization-file))
           (temp nil))
      (make-directory directory t)
      (setq temp (make-temp-file (expand-file-name ".authorizations-" directory)))
      (unwind-protect
          (progn
            (with-temp-file temp
              (insert ";; chat.el exact operation authorizations.\n")
              (let ((print-length nil) (print-level nil))
                (prin1
                 (list :records
                       (mapcar #'chat-authorization--to-plist
                               (seq-filter #'chat-authorization-usable-p
                                           chat-authorization--persistent-records)))
                 (current-buffer)))
              (insert "\n"))
            (set-file-modes temp #o600)
            (rename-file temp chat-authorization-file t)
            (setq temp nil))
        (when (and temp (file-exists-p temp))
          (delete-file temp))))))

(defun chat-authorization-persistent-records ()
  "Return live persistent records, loading them once."
  (unless chat-authorization--persistent-loaded
    (chat-authorization-load))
  (setq chat-authorization--persistent-records
        (seq-filter #'chat-authorization-usable-p
                    chat-authorization--persistent-records)))

(defun chat-authorization-session-records (session)
  "Return live exact records owned by SESSION."
  (when session
    (let ((records
           (seq-filter #'chat-authorization-usable-p
                       (or (chat-session-authorizations session) nil))))
      (unless (equal records (chat-session-authorizations session))
        (chat-session-set-authorizations session records))
      records)))

(defun chat-authorizations (&optional session)
  "Return live exact operation authorizations for SESSION."
  (append (chat-authorization-session-records session)
          (chat-authorization-persistent-records)))

(defun chat-authorization--same-proposal-p (record proposal)
  "Return non-nil when RECORD exactly matches PROPOSAL."
  (and
   (equal (chat-authorization-record-session-id record)
          (plist-get proposal :session-id))
   (equal (chat-authorization-record-task-id record)
          (plist-get proposal :task-id))
   (equal (chat-authorization-record-repository-id record)
          (plist-get proposal :repository-id))
   (equal (chat-authorization-record-operation record)
          (plist-get proposal :operation))
   (equal (chat-authorization-record-resource-set-digest record)
          (plist-get proposal :resource-set-digest))
   (equal (chat-authorization-record-command-plan-digest record)
          (plist-get proposal :command-plan-digest))))

(defun chat-authorization--same-authority-p (left right)
  "Return non-nil when LEFT and RIGHT authorize the same exact proposal."
  (chat-authorization--same-proposal-p
   left
   (list :session-id (chat-authorization-record-session-id right)
         :task-id (chat-authorization-record-task-id right)
         :repository-id (chat-authorization-record-repository-id right)
         :operation (chat-authorization-record-operation right)
         :resource-set-digest
         (chat-authorization-record-resource-set-digest right)
         :command-plan-digest
         (chat-authorization-record-command-plan-digest right))))

(defun chat-authorization-match (proposal &optional session)
  "Return a live record exactly covering PROPOSAL in SESSION."
  (let ((matches
         (seq-filter
          (lambda (record)
            (and (chat-authorization-usable-p record)
                 (chat-authorization--same-proposal-p record proposal)))
          (chat-authorizations session))))
    (when (cdr matches)
      (signal 'chat-authorization-invalid '(duplicate-authority)))
    (car matches)))

(defun chat-authorization-add (record storage &optional session)
  "Add exact RECORD to STORAGE, either `session' or `persistent'."
  (unless (chat-authorization-valid-p record)
    (signal 'chat-authorization-invalid (list record)))
  (unless (and session
               (equal (chat-authorization-record-session-id record)
                      (chat-session-id session)))
    (signal 'chat-authorization-invalid '(session-mismatch)))
  (pcase storage
    ('session
     (when (seq-some
            (lambda (existing)
              (chat-authorization--same-authority-p existing record))
            (chat-authorization-persistent-records))
       (signal 'chat-authorization-invalid '(cross-store-duplicate)))
     (chat-session-set-authorizations
      session
      (cons record
            (seq-remove
             (lambda (existing)
               (chat-authorization--same-authority-p existing record))
             (chat-authorization-session-records session)))))
    ('persistent
     (chat-authorization-persistent-records)
     (when (seq-some
            (lambda (existing)
              (chat-authorization--same-authority-p existing record))
            (chat-authorization-session-records session))
       (signal 'chat-authorization-invalid '(cross-store-duplicate)))
     (let ((before chat-authorization--persistent-records))
       (setq chat-authorization--persistent-records
             (cons record
                   (seq-remove
                    (lambda (existing)
                      (chat-authorization--same-authority-p existing record))
                    chat-authorization--persistent-records)))
       (condition-case err
           (chat-authorization-save)
         (error
          (setq chat-authorization--persistent-records before)
          (signal (car err) (cdr err))))))
    (_ (signal 'chat-authorization-invalid (list storage))))
  record)

(defun chat-authorization-consume (record &optional session)
  "Consume one use of RECORD and persist the updated store."
  (unless (chat-authorization-usable-p record)
    (signal 'chat-authorization-invalid (list record)))
  (let ((session-owned
         (and session (memq record (chat-session-authorizations session))))
        (persistent-owned
         (progn (chat-authorization-persistent-records)
                (memq record chat-authorization--persistent-records))))
    (unless (or session-owned persistent-owned)
      (signal 'chat-authorization-invalid '(record-not-stored)))
    (cl-decf (chat-authorization-record-remaining-uses record))
    (cond
     (session-owned
      (when (zerop (chat-authorization-record-remaining-uses record))
        (chat-session-set-authorizations
         session (delq record (chat-session-authorizations session)))))
     (persistent-owned
      (let ((before-records chat-authorization--persistent-records)
            (before-uses
             (1+ (chat-authorization-record-remaining-uses record))))
        (when (zerop (chat-authorization-record-remaining-uses record))
          (setq chat-authorization--persistent-records
                (seq-remove (lambda (candidate) (eq candidate record))
                            chat-authorization--persistent-records)))
        (condition-case err
            (chat-authorization-save)
          (error
           (setf (chat-authorization-record-remaining-uses record) before-uses)
           (setq chat-authorization--persistent-records before-records)
           (signal (car err) (cdr err))))))))
  record)

(defun chat-authorization-revoke (record &optional session)
  "Remove RECORD from SESSION or persistent storage."
  (cond
   ((and session (memq record (chat-session-authorizations session)))
    (chat-session-set-authorizations
     session (delq record (chat-session-authorizations session)))
    t)
   ((memq record (chat-authorization-persistent-records))
    (let ((before chat-authorization--persistent-records))
      (setq chat-authorization--persistent-records
            (seq-remove (lambda (candidate) (eq candidate record))
                        chat-authorization--persistent-records))
      (condition-case err
          (chat-authorization-save)
        (error
         (setq chat-authorization--persistent-records before)
         (signal (car err) (cdr err)))))
    t)))

(defun chat-authorization-clear-persistent ()
  "Remove every persistent exact authorization."
  (interactive)
  (let ((before-records chat-authorization--persistent-records)
        (before-loaded chat-authorization--persistent-loaded))
    (setq chat-authorization--persistent-records nil
          chat-authorization--persistent-loaded t)
    (condition-case err
        (chat-authorization-save)
      (error
       (setq chat-authorization--persistent-records before-records
             chat-authorization--persistent-loaded before-loaded)
       (signal (car err) (cdr err)))))
  (when (called-interactively-p 'interactive)
    (message "Cleared persistent operation authorizations")))

(defun chat-authorization-describe (record)
  "Return a bounded one-line description of RECORD."
  (format "%s  %s  task=%s  uses=%d  expires=%s"
          (chat-authorization-record-id record)
          (chat-authorization-record-operation record)
          (chat-authorization-record-task-id record)
          (chat-authorization-record-remaining-uses record)
          (format-time-string
           "%FT%T%z"
           (seconds-to-time
            (/ (chat-authorization-record-expires-at record) 1000.0)))))

(defun chat-authorization-list ()
  "Display all live exact authorizations for the current session."
  (interactive)
  (let ((session (and (boundp 'chat--current-session) chat--current-session)))
    (with-current-buffer (get-buffer-create "*chat authorizations*")
      (let ((inhibit-read-only t))
        (erase-buffer)
        (insert "Exact operation authorizations in force.\n\n")
        (dolist (record (chat-authorizations session))
          (insert (chat-authorization-describe record) "\n")))
      (goto-char (point-min))
      (special-mode)
      (display-buffer (current-buffer)))))

(provide 'chat-authorization)
;;; chat-authorization.el ends here
