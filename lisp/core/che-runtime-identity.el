;;; che-runtime-identity.el --- Durable run identity snapshots -*- lexical-binding: t; -*-

;; Copyright (C) 2026 che contributors
;; License: 1PL (One Public License) - https://license.pub/1pl/

;;; Commentary:

;; A context summary may replace model-visible history, but it must not replace
;; the durable identities that authorize the next continuation.  This module
;; captures a bounded, content-free snapshot of the active task, plan,
;; workspace, waiters and exact authorizations.  A new Emacs runtime can then
;; prove that it reopened the same run boundary before reusing the summary.

;;; Code:

(require 'cl-lib)
(require 'seq)
(require 'subr-x)
(require 'che-authorization)
(require 'che-session)
(require 'che-task)
(require 'che-timer)
(require 'che-work-plan)
(require 'che-workspace)

(defconst che-runtime-identity-max-records 128
  "Maximum records retained in any identity snapshot collection.")

(defconst che-runtime-identity-snapshot-fields
  '(sessionId tasks plan workspace waiters authorizations snapshotId)
  "Exact fields in one runtime identity snapshot.")

(defconst che-runtime-identity-task-fields
  '(id sessionId parentId kind createdAt)
  "Exact fields in one runtime identity task record.")

(defconst che-runtime-identity-plan-fields
  '(id sessionId taskId createdAt)
  "Exact fields in one runtime identity plan record.")

(defconst che-runtime-identity-workspace-fields
  '(id sessionId kind sourceRootId pathId baseRevision createdAt)
  "Exact fields in one runtime identity workspace record.")

(defconst che-runtime-identity-waiter-fields
  '(id sessionId ownerTaskId ownerRunId runRevision targetTaskId
       continuationKind descriptorDigest deadlineMs createdAtMs)
  "Exact fields in one runtime identity waiter record.")

(defconst che-runtime-identity-authorization-fields
  '(id sessionId taskId repositoryId operation resourceSetDigest
       commandPlanDigest createdAt expiresAt decisionEvidenceId)
  "Exact fields in one runtime identity authorization record.")

(define-error 'che-runtime-identity-invalid
  "Invalid runtime identity snapshot")
(define-error 'che-runtime-identity-stale
  "Runtime identity snapshot is stale")

(defvar che-runtime-identity-runtime-id
  (format "runtime-%s-%06x"
          (round (* 1000 (float-time)))
          (random #x1000000))
  "Opaque identity of the current Emacs runtime.")

(defun che-runtime-identity--name (value)
  "Return VALUE as a durable name, or nil."
  (cond ((symbolp value) (symbol-name value))
        ((stringp value) value)))

(defun che-runtime-identity--canonical (value)
  "Return VALUE in a deterministic shape for comparison and hashing."
  (cond
   ((vectorp value)
    (mapcar #'che-runtime-identity--canonical (append value nil)))
   ((and (listp value)
         value
         (seq-every-p (lambda (entry)
                        (and (consp entry) (atom (car entry))))
                      value))
    (sort
     (mapcar (lambda (entry)
               (cons (car entry)
                     (che-runtime-identity--canonical (cdr entry))))
             value)
     (lambda (left right)
       (string< (format "%s" (car left))
                (format "%s" (car right))))))
   ((consp value)
    (mapcar #'che-runtime-identity--canonical value))
   (t value)))

(defun che-runtime-identity--digest (value)
  "Return a stable SHA-256 digest of VALUE."
  (secure-hash
   'sha256
   (encode-coding-string
    (prin1-to-string (che-runtime-identity--canonical value)) 'utf-8)))

(defun che-runtime-identity--path-id (path)
  "Return a private stable identity for PATH, or nil."
  (when (and (stringp path) (not (string-blank-p path)))
    (che-runtime-identity--digest
     (file-name-as-directory (expand-file-name path)))))

(defun che-runtime-identity--timer-live-p (timer)
  "Return non-nil when TIMER still owns a pending continuation."
  (memq (che-runtime-timer-status timer) '(armed fired)))

(defun che-runtime-identity--bounded-vector (records kind)
  "Return RECORDS as a vector, refusing more than the bound for KIND."
  (when (> (length records) che-runtime-identity-max-records)
    (signal 'che-runtime-identity-invalid
            (list "identity collection exceeds bound" kind
                  (length records))))
  (vconcat records))

(defun che-runtime-identity--timer-facts (session-id)
  "Return bounded pending waiter facts for SESSION-ID."
  (che-runtime-identity--bounded-vector
   (mapcar
    (lambda (timer)
      `((id . ,(che-runtime-timer-id timer))
        (sessionId . ,(che-runtime-timer-session-id timer))
        (ownerTaskId . ,(che-runtime-timer-owner-task-id timer))
        (ownerRunId . ,(che-runtime-timer-owner-run-id timer))
        (runRevision . ,(che-runtime-timer-run-revision timer))
        (targetTaskId . ,(che-runtime-timer-target-task-id timer))
        (continuationKind .
                          ,(che-runtime-identity--name
                            (che-runtime-timer-continuation-kind timer)))
        (descriptorDigest .
                          ,(che-runtime-identity--digest
                            (che-runtime-timer-descriptor timer)))
        (deadlineMs . ,(che-runtime-timer-deadline-ms timer))
        (createdAtMs . ,(che-runtime-timer-created-at-ms timer))))
    (seq-filter #'che-runtime-identity--timer-live-p
                (che-timer-list session-id)))
   'waiters))

(defun che-runtime-identity--authorization-facts (session)
  "Return bounded exact authorization identities effective in SESSION."
  (let ((session-id (che-session-id session)))
    (che-runtime-identity--bounded-vector
     (sort
      (mapcar
       (lambda (record)
         `((id . ,(che-authorization-record-id record))
           (sessionId . ,(che-authorization-record-session-id record))
           (taskId . ,(che-authorization-record-task-id record))
           (repositoryId . ,(che-authorization-record-repository-id record))
           (operation . ,(che-authorization-record-operation record))
           (resourceSetDigest .
                              ,(che-authorization-record-resource-set-digest
                                record))
           (commandPlanDigest .
                              ,(che-authorization-record-command-plan-digest
                                record))
           (createdAt . ,(che-authorization-record-created-at record))
           (expiresAt . ,(che-authorization-record-expires-at record))
           (decisionEvidenceId .
                               ,(che-authorization-record-decision-evidence-id
                                 record))))
       (seq-filter
        (lambda (record)
          (equal session-id (che-authorization-record-session-id record)))
        (che-authorizations session)))
      (lambda (left right)
        (string< (alist-get 'id left) (alist-get 'id right))))
     'authorizations)))

(defun che-runtime-identity--plan-facts (session)
  "Return immutable active plan facts for SESSION."
  (when-let* ((plan (che-work-plan-current session)))
    `((id . ,(che-work-plan-id plan))
      (sessionId . ,(che-work-plan-session-id plan))
      (taskId . ,(che-work-plan-task-id plan))
      (createdAt . ,(che-work-plan-created-at plan)))))

(defun che-runtime-identity--workspace-facts (session)
  "Return immutable workspace facts for SESSION."
  (when-let* ((workspace (che-workspace-get session)))
    `((id . ,(che-workspace-id workspace))
      (sessionId . ,(che-workspace-session-id workspace))
      (kind . ,(che-runtime-identity--name (che-workspace-kind workspace)))
      (sourceRootId .
                    ,(che-runtime-identity--path-id
                      (che-workspace-source-root workspace)))
      (pathId . ,(che-runtime-identity--path-id
                  (che-workspace-path workspace)))
      (baseRevision . ,(che-workspace-base-revision workspace))
      (createdAt . ,(che-workspace-created-at workspace)))))

(defun che-runtime-identity--referenced-task-ids
    (session plan waiters authorizations)
  "Return sorted task ids referenced by SESSION and active identity facts."
  (let ((ids
         (list (che-session-metadata-get session 'activeTaskId)
               (alist-get 'taskId plan))))
    (dolist (waiter (append waiters nil))
      (push (alist-get 'ownerTaskId waiter) ids)
      (push (alist-get 'targetTaskId waiter) ids))
    (dolist (authorization (append authorizations nil))
      (push (alist-get 'taskId authorization) ids))
    (sort (delete-dups (delq nil ids)) #'string<)))

(defun che-runtime-identity--task-facts (session task-ids &optional parent-id)
  "Resolve TASK-IDS owned by SESSION, plus its declared PARENT-ID relation."
  (let ((session-id (che-session-id session)))
    (che-runtime-identity--bounded-vector
     (mapcar
      (lambda (id)
        (let ((task (che-task-get id)))
          (unless (and task
                       (or (equal session-id (che-task-session-id task))
                           (and parent-id (equal id parent-id)
                                (che-session-parent-session-id session)
                                (equal (che-session-parent-session-id session)
                                       (che-task-session-id task)))))
            (signal 'che-runtime-identity-invalid
                    (list "referenced task is missing or outside session" id)))
          `((id . ,(che-task-id task))
            (sessionId . ,(che-task-session-id task))
            (parentId . ,(che-task-parent-id task))
            (kind . ,(che-runtime-identity--name (che-task-kind task)))
            (createdAt . ,(che-task-created-at task)))))
      task-ids)
     'tasks)))

(defun che-runtime-identity--facts (session)
  "Capture the content-free active identity facts for SESSION."
  (let* ((session-id (che-session-id session))
         (plan (che-runtime-identity--plan-facts session))
         (waiters (che-runtime-identity--timer-facts session-id))
         (authorizations
          (che-runtime-identity--authorization-facts session))
         (task-ids
          (che-runtime-identity--referenced-task-ids
           session plan waiters authorizations))
         (parent-id (che-session-metadata-get session 'parentTaskId))
         (relationship-only (and parent-id (not (member parent-id task-ids)))))
    `((sessionId . ,session-id)
      (tasks . ,(che-runtime-identity--task-facts
                 session (sort (delete-dups (delq nil (cons parent-id task-ids))) #'string<)
                 (and relationship-only parent-id)))
      (plan . ,plan)
      (workspace . ,(che-runtime-identity--workspace-facts session))
      (waiters . ,waiters)
      (authorizations . ,authorizations))))

(defun che-runtime-identity-capture (session)
  "Return one durable active-run identity snapshot for SESSION."
  (let ((facts (che-runtime-identity--facts session)))
    (append facts
            (list (cons 'snapshotId
                        (che-runtime-identity--digest facts))))))

(defun che-runtime-identity--exact-object-p (record fields)
  "Return non-nil when RECORD contains each of FIELDS exactly once."
  (and (proper-list-p record)
       (= (length record) (length fields))
       (seq-every-p
        (lambda (entry)
          (and (consp entry) (memq (car entry) fields)))
        record)
       (seq-every-p (lambda (field) (assq field record)) fields)))

(defun che-runtime-identity--record-vector-p (records fields)
  "Return non-nil when RECORDS is a bounded vector of exact FIELDS."
  (and (vectorp records)
       (<= (length records) che-runtime-identity-max-records)
       (seq-every-p
        (lambda (record)
          (che-runtime-identity--exact-object-p record fields))
        records)))

(defun che-runtime-identity-snapshot-valid-p (snapshot)
  "Return non-nil when SNAPSHOT has the sole exact, consistent shape."
  (and (che-runtime-identity--exact-object-p
        snapshot che-runtime-identity-snapshot-fields)
       (stringp (alist-get 'sessionId snapshot))
       (stringp (alist-get 'snapshotId snapshot))
       (che-runtime-identity--record-vector-p
        (alist-get 'tasks snapshot) che-runtime-identity-task-fields)
       (or (null (alist-get 'plan snapshot))
           (che-runtime-identity--exact-object-p
            (alist-get 'plan snapshot) che-runtime-identity-plan-fields))
       (or (null (alist-get 'workspace snapshot))
           (che-runtime-identity--exact-object-p
            (alist-get 'workspace snapshot)
            che-runtime-identity-workspace-fields))
       (che-runtime-identity--record-vector-p
        (alist-get 'waiters snapshot) che-runtime-identity-waiter-fields)
       (che-runtime-identity--record-vector-p
        (alist-get 'authorizations snapshot)
        che-runtime-identity-authorization-fields)
       (equal (alist-get 'snapshotId snapshot)
              (che-runtime-identity--digest
               (assq-delete-all 'snapshotId (copy-tree snapshot))))))

(defun che-runtime-identity--changed-fields (expected actual)
  "Return top-level identity fields changed from EXPECTED to ACTUAL."
  (let (changed)
    (dolist (key '(sessionId tasks plan workspace waiters authorizations)
                 (nreverse changed))
      (unless (equal (che-runtime-identity--canonical
                      (alist-get key expected))
                     (che-runtime-identity--canonical
                      (alist-get key actual)))
        (push key changed)))))

(defun che-runtime-identity-verify (session expected)
  "Compare EXPECTED with SESSION's current active identities.

Return a bounded plist whose `:status' is `valid' or `stale'.  Invalid,
tampered, missing or cross-session snapshots are stale rather than accepted."
  (if (not (che-runtime-identity-snapshot-valid-p expected))
      (list :status 'stale :reason 'invalid-snapshot
            :changed-fields '(snapshot))
    (condition-case _err
        (let* ((actual (che-runtime-identity-capture session))
               (changed
                (che-runtime-identity--changed-fields expected actual)))
          (if changed
              (list :status 'stale :reason 'identity-mismatch
                    :snapshot-id (alist-get 'snapshotId expected)
                    :actual-snapshot-id (alist-get 'snapshotId actual)
                    :changed-fields changed)
            (list :status 'valid
                  :snapshot-id (alist-get 'snapshotId expected)
                  :actual-snapshot actual)))
      (che-runtime-identity-invalid
       (list :status 'stale :reason 'invalid-current-state
             :snapshot-id (alist-get 'snapshotId expected)
             :changed-fields '(current-state))))))

(provide 'che-runtime-identity)
;;; che-runtime-identity.el ends here
