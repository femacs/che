;;; chat-runtime-identity.el --- Durable run identity snapshots -*- lexical-binding: t; -*-

;; Copyright (C) 2026 chat.el contributors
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
(require 'chat-authorization)
(require 'chat-session)
(require 'chat-task)
(require 'chat-timer)
(require 'chat-work-plan)
(require 'chat-workspace)

(defconst chat-runtime-identity-max-records 128
  "Maximum records retained in any identity snapshot collection.")

(defconst chat-runtime-identity-snapshot-fields
  '(sessionId tasks plan workspace waiters authorizations snapshotId)
  "Exact fields in one runtime identity snapshot.")

(defconst chat-runtime-identity-task-fields
  '(id sessionId parentId kind createdAt)
  "Exact fields in one runtime identity task record.")

(defconst chat-runtime-identity-plan-fields
  '(id sessionId taskId createdAt)
  "Exact fields in one runtime identity plan record.")

(defconst chat-runtime-identity-workspace-fields
  '(id sessionId kind sourceRootId pathId baseRevision createdAt)
  "Exact fields in one runtime identity workspace record.")

(defconst chat-runtime-identity-waiter-fields
  '(id sessionId ownerTaskId ownerRunId runRevision targetTaskId
       continuationKind descriptorDigest deadlineMs createdAtMs)
  "Exact fields in one runtime identity waiter record.")

(defconst chat-runtime-identity-authorization-fields
  '(id sessionId taskId repositoryId operation resourceSetDigest
       commandPlanDigest createdAt expiresAt decisionEvidenceId)
  "Exact fields in one runtime identity authorization record.")

(define-error 'chat-runtime-identity-invalid
  "Invalid runtime identity snapshot")
(define-error 'chat-runtime-identity-stale
  "Runtime identity snapshot is stale")

(defvar chat-runtime-identity-runtime-id
  (format "runtime-%s-%06x"
          (round (* 1000 (float-time)))
          (random #x1000000))
  "Opaque identity of the current Emacs runtime.")

(defun chat-runtime-identity--name (value)
  "Return VALUE as a durable name, or nil."
  (cond ((symbolp value) (symbol-name value))
        ((stringp value) value)))

(defun chat-runtime-identity--canonical (value)
  "Return VALUE in a deterministic shape for comparison and hashing."
  (cond
   ((vectorp value)
    (mapcar #'chat-runtime-identity--canonical (append value nil)))
   ((and (listp value)
         value
         (seq-every-p (lambda (entry)
                        (and (consp entry) (atom (car entry))))
                      value))
    (sort
     (mapcar (lambda (entry)
               (cons (car entry)
                     (chat-runtime-identity--canonical (cdr entry))))
             value)
     (lambda (left right)
       (string< (format "%s" (car left))
                (format "%s" (car right))))))
   ((consp value)
    (mapcar #'chat-runtime-identity--canonical value))
   (t value)))

(defun chat-runtime-identity--digest (value)
  "Return a stable SHA-256 digest of VALUE."
  (secure-hash
   'sha256
   (encode-coding-string
    (prin1-to-string (chat-runtime-identity--canonical value)) 'utf-8)))

(defun chat-runtime-identity--path-id (path)
  "Return a private stable identity for PATH, or nil."
  (when (and (stringp path) (not (string-blank-p path)))
    (chat-runtime-identity--digest
     (file-name-as-directory (expand-file-name path)))))

(defun chat-runtime-identity--timer-live-p (timer)
  "Return non-nil when TIMER still owns a pending continuation."
  (memq (chat-runtime-timer-status timer) '(armed fired)))

(defun chat-runtime-identity--bounded-vector (records kind)
  "Return RECORDS as a vector, refusing more than the bound for KIND."
  (when (> (length records) chat-runtime-identity-max-records)
    (signal 'chat-runtime-identity-invalid
            (list "identity collection exceeds bound" kind
                  (length records))))
  (vconcat records))

(defun chat-runtime-identity--timer-facts (session-id)
  "Return bounded pending waiter facts for SESSION-ID."
  (chat-runtime-identity--bounded-vector
   (mapcar
    (lambda (timer)
      `((id . ,(chat-runtime-timer-id timer))
        (sessionId . ,(chat-runtime-timer-session-id timer))
        (ownerTaskId . ,(chat-runtime-timer-owner-task-id timer))
        (ownerRunId . ,(chat-runtime-timer-owner-run-id timer))
        (runRevision . ,(chat-runtime-timer-run-revision timer))
        (targetTaskId . ,(chat-runtime-timer-target-task-id timer))
        (continuationKind .
                          ,(chat-runtime-identity--name
                            (chat-runtime-timer-continuation-kind timer)))
        (descriptorDigest .
                          ,(chat-runtime-identity--digest
                            (chat-runtime-timer-descriptor timer)))
        (deadlineMs . ,(chat-runtime-timer-deadline-ms timer))
        (createdAtMs . ,(chat-runtime-timer-created-at-ms timer))))
    (seq-filter #'chat-runtime-identity--timer-live-p
                (chat-timer-list session-id)))
   'waiters))

(defun chat-runtime-identity--authorization-facts (session)
  "Return bounded exact authorization identities effective in SESSION."
  (let ((session-id (chat-session-id session)))
    (chat-runtime-identity--bounded-vector
     (sort
      (mapcar
       (lambda (record)
         `((id . ,(chat-authorization-record-id record))
           (sessionId . ,(chat-authorization-record-session-id record))
           (taskId . ,(chat-authorization-record-task-id record))
           (repositoryId . ,(chat-authorization-record-repository-id record))
           (operation . ,(chat-authorization-record-operation record))
           (resourceSetDigest .
                              ,(chat-authorization-record-resource-set-digest
                                record))
           (commandPlanDigest .
                              ,(chat-authorization-record-command-plan-digest
                                record))
           (createdAt . ,(chat-authorization-record-created-at record))
           (expiresAt . ,(chat-authorization-record-expires-at record))
           (decisionEvidenceId .
                               ,(chat-authorization-record-decision-evidence-id
                                 record))))
       (seq-filter
        (lambda (record)
          (equal session-id (chat-authorization-record-session-id record)))
        (chat-authorizations session)))
      (lambda (left right)
        (string< (alist-get 'id left) (alist-get 'id right))))
     'authorizations)))

(defun chat-runtime-identity--plan-facts (session)
  "Return immutable active plan facts for SESSION."
  (when-let* ((plan (chat-work-plan-current session)))
    `((id . ,(chat-work-plan-id plan))
      (sessionId . ,(chat-work-plan-session-id plan))
      (taskId . ,(chat-work-plan-task-id plan))
      (createdAt . ,(chat-work-plan-created-at plan)))))

(defun chat-runtime-identity--workspace-facts (session)
  "Return immutable workspace facts for SESSION."
  (when-let* ((workspace (chat-workspace-get session)))
    `((id . ,(chat-workspace-id workspace))
      (sessionId . ,(chat-workspace-session-id workspace))
      (kind . ,(chat-runtime-identity--name (chat-workspace-kind workspace)))
      (sourceRootId .
                    ,(chat-runtime-identity--path-id
                      (chat-workspace-source-root workspace)))
      (pathId . ,(chat-runtime-identity--path-id
                  (chat-workspace-path workspace)))
      (baseRevision . ,(chat-workspace-base-revision workspace))
      (createdAt . ,(chat-workspace-created-at workspace)))))

(defun chat-runtime-identity--referenced-task-ids
    (session plan waiters authorizations)
  "Return sorted task ids referenced by SESSION and active identity facts."
  (let ((ids
         (list (chat-session-metadata-get session 'activeTaskId)
               (chat-session-metadata-get session 'parentTaskId)
               (alist-get 'taskId plan))))
    (dolist (waiter (append waiters nil))
      (push (alist-get 'ownerTaskId waiter) ids)
      (push (alist-get 'targetTaskId waiter) ids))
    (dolist (authorization (append authorizations nil))
      (push (alist-get 'taskId authorization) ids))
    (sort (delete-dups (delq nil ids)) #'string<)))

(defun chat-runtime-identity--task-facts (session task-ids)
  "Resolve TASK-IDS as immutable facts owned by SESSION."
  (let ((session-id (chat-session-id session)))
    (chat-runtime-identity--bounded-vector
     (mapcar
      (lambda (id)
        (let ((task (chat-task-get id)))
          (unless (and task
                       (equal session-id (chat-task-session-id task)))
            (signal 'chat-runtime-identity-invalid
                    (list "referenced task is missing or outside session" id)))
          `((id . ,(chat-task-id task))
            (sessionId . ,(chat-task-session-id task))
            (parentId . ,(chat-task-parent-id task))
            (kind . ,(chat-runtime-identity--name (chat-task-kind task)))
            (createdAt . ,(chat-task-created-at task)))))
      task-ids)
     'tasks)))

(defun chat-runtime-identity--facts (session)
  "Capture the content-free active identity facts for SESSION."
  (let* ((session-id (chat-session-id session))
         (plan (chat-runtime-identity--plan-facts session))
         (waiters (chat-runtime-identity--timer-facts session-id))
         (authorizations
          (chat-runtime-identity--authorization-facts session))
         (task-ids
          (chat-runtime-identity--referenced-task-ids
           session plan waiters authorizations)))
    `((sessionId . ,session-id)
      (tasks . ,(chat-runtime-identity--task-facts session task-ids))
      (plan . ,plan)
      (workspace . ,(chat-runtime-identity--workspace-facts session))
      (waiters . ,waiters)
      (authorizations . ,authorizations))))

(defun chat-runtime-identity-capture (session)
  "Return one durable active-run identity snapshot for SESSION."
  (let ((facts (chat-runtime-identity--facts session)))
    (append facts
            (list (cons 'snapshotId
                        (chat-runtime-identity--digest facts))))))

(defun chat-runtime-identity--exact-object-p (record fields)
  "Return non-nil when RECORD contains each of FIELDS exactly once."
  (and (proper-list-p record)
       (= (length record) (length fields))
       (seq-every-p
        (lambda (entry)
          (and (consp entry) (memq (car entry) fields)))
        record)
       (seq-every-p (lambda (field) (assq field record)) fields)))

(defun chat-runtime-identity--record-vector-p (records fields)
  "Return non-nil when RECORDS is a bounded vector of exact FIELDS."
  (and (vectorp records)
       (<= (length records) chat-runtime-identity-max-records)
       (seq-every-p
        (lambda (record)
          (chat-runtime-identity--exact-object-p record fields))
        records)))

(defun chat-runtime-identity-snapshot-valid-p (snapshot)
  "Return non-nil when SNAPSHOT has the sole exact, consistent shape."
  (and (chat-runtime-identity--exact-object-p
        snapshot chat-runtime-identity-snapshot-fields)
       (stringp (alist-get 'sessionId snapshot))
       (stringp (alist-get 'snapshotId snapshot))
       (chat-runtime-identity--record-vector-p
        (alist-get 'tasks snapshot) chat-runtime-identity-task-fields)
       (or (null (alist-get 'plan snapshot))
           (chat-runtime-identity--exact-object-p
            (alist-get 'plan snapshot) chat-runtime-identity-plan-fields))
       (or (null (alist-get 'workspace snapshot))
           (chat-runtime-identity--exact-object-p
            (alist-get 'workspace snapshot)
            chat-runtime-identity-workspace-fields))
       (chat-runtime-identity--record-vector-p
        (alist-get 'waiters snapshot) chat-runtime-identity-waiter-fields)
       (chat-runtime-identity--record-vector-p
        (alist-get 'authorizations snapshot)
        chat-runtime-identity-authorization-fields)
       (equal (alist-get 'snapshotId snapshot)
              (chat-runtime-identity--digest
               (assq-delete-all 'snapshotId (copy-tree snapshot))))))

(defun chat-runtime-identity--changed-fields (expected actual)
  "Return top-level identity fields changed from EXPECTED to ACTUAL."
  (let (changed)
    (dolist (key '(sessionId tasks plan workspace waiters authorizations)
                 (nreverse changed))
      (unless (equal (chat-runtime-identity--canonical
                      (alist-get key expected))
                     (chat-runtime-identity--canonical
                      (alist-get key actual)))
        (push key changed)))))

(defun chat-runtime-identity-verify (session expected)
  "Compare EXPECTED with SESSION's current active identities.

Return a bounded plist whose `:status' is `valid' or `stale'.  Invalid,
tampered, missing or cross-session snapshots are stale rather than accepted."
  (if (not (chat-runtime-identity-snapshot-valid-p expected))
      (list :status 'stale :reason 'invalid-snapshot
            :changed-fields '(snapshot))
    (condition-case _err
        (let* ((actual (chat-runtime-identity-capture session))
               (changed
                (chat-runtime-identity--changed-fields expected actual)))
          (if changed
              (list :status 'stale :reason 'identity-mismatch
                    :snapshot-id (alist-get 'snapshotId expected)
                    :actual-snapshot-id (alist-get 'snapshotId actual)
                    :changed-fields changed)
            (list :status 'valid
                  :snapshot-id (alist-get 'snapshotId expected)
                  :actual-snapshot actual)))
      (chat-runtime-identity-invalid
       (list :status 'stale :reason 'invalid-current-state
             :snapshot-id (alist-get 'snapshotId expected)
             :changed-fields '(current-state))))))

(provide 'chat-runtime-identity)
;;; chat-runtime-identity.el ends here
