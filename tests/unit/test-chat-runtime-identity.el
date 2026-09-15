;;; test-chat-runtime-identity.el --- Runtime identity replay tests -*- lexical-binding: t; -*-

;; Copyright (C) 2026 chat.el contributors

;;; Commentary:

;; Verify that context compaction preserves active run identities across a
;; complete durable-store reload and fails closed on mismatched identity.

;;; Code:

(require 'ert)
(require 'test-helper)
(require 'chat-context)
(require 'chat-runtime-identity)

(defun chat-runtime-identity-test--digest (character)
  "Return one deterministic SHA-256-shaped string using CHARACTER."
  (make-string 64 character))

(defun chat-runtime-identity-test--install-state (session root)
  "Install one complete active identity graph owned by SESSION under ROOT."
  (let* ((session-id (chat-session-id session))
         (task-id "task-active")
         (now (round (* 1000 (float-time))))
         (task
          (chat-task-create
           :id task-id :kind 'agent :title "Active task" :status 'waiting
           :session-id session-id :source 'agent :created-at "2026-09-08T10:00:00+0800"
           :updated-at "2026-09-08T10:00:01+0800"))
         (workspace
          (chat-workspace-create-record
           :id "workspace-active" :session-id session-id :kind 'worktree
           :source-root root
           :path (expand-file-name "worktree/" root)
           :base-revision "0123456789abcdef" :created-at now))
         (timer
          (chat-runtime-timer-create
           :id "timer-active" :session-id session-id
           :owner-task-id task-id :owner-run-id "run-active"
           :run-revision 3 :target-task-id task-id
           :continuation-kind 'await
           :descriptor '((type . "task-await") (taskId . "task-active"))
           :deadline-ms (+ now 60000) :created-at-ms now :status 'armed))
         (authorization
          (chat-authorization-record-create
           :id "authorization-active" :source 'human
           :session-id session-id :task-id task-id
           :repository-id (chat-runtime-identity-test--digest ?a)
           :operation "files_write"
           :resource-set-digest (chat-runtime-identity-test--digest ?b)
           :command-plan-digest (chat-runtime-identity-test--digest ?c)
           :created-at now :expires-at (+ now 3600000) :remaining-uses 4
           :decision-evidence-id "approval-event-active")))
    (chat-session-metadata-set session 'activeTaskId task-id)
    (puthash task-id task chat-task--registry)
    (chat-task-save)
    (chat-work-plan-create
     session "Finish active task"
     '(((title . "Verify restart")
        (acceptance . "Identity remains exact")))
     :task-id task-id)
    (puthash session-id workspace chat-workspace--registry)
    (chat-workspace-save)
    (puthash (chat-runtime-timer-id timer) timer chat-timer--registry)
    (chat-timer-save)
    (chat-authorization-add authorization 'persistent session)
    (setf (chat-session-messages session)
          (cl-loop for index from 1 to 8
                   collect
                   (make-chat-message
                    :id (format "message-%d" index)
                    :role (if (cl-oddp index) :user :assistant)
                    :content (format "message-%d %s"
                                     index (make-string 180 ?x)))))
    session))

(defmacro chat-runtime-identity-test-with-state (&rest body)
  "Run BODY with isolated durable identity stores."
  `(chat-test-with-temp-dir
    (let* ((chat-workspace-directory
            (expand-file-name "workspaces/" chat-state-dir))
           (chat-workspace--registry (make-hash-table :test 'equal))
           (chat-authorization-file
            (expand-file-name "authorizations.eld" chat-state-dir))
           (chat-authorization-persist t)
           (chat-authorization--persistent-records nil)
           (chat-authorization--persistent-loaded t)
           (chat-authorization--receipts (make-hash-table :test 'equal))
           (chat-session-auto-save t)
           (chat-runtime-identity-runtime-id "runtime-before-restart")
           (session
            (cl-letf (((symbol-function 'chat-session--generate-id)
                       (lambda () "identity-session")))
              (chat-session-create "Identity replay" 'test))))
      (chat-runtime-identity-test--install-state session temp-dir)
      ,@body)))

(ert-deftest chat-runtime-identity-compaction-survives-complete-reload ()
  "All five active identity classes survive compaction and restart."
  (chat-runtime-identity-test-with-state
   (let* ((entry (chat-context-compact-session
                  session 100 "Bounded durable summary" "test"))
          (expected
           (cdr (assoc 'identitySnapshot
                       (cdr (assoc 'metadata entry))))))
     (should entry)
     (should (= 1 (length (append (alist-get 'tasks expected) nil))))
     (should (alist-get 'plan expected))
     (should (alist-get 'workspace expected))
     (should (= 1 (length (append (alist-get 'waiters expected) nil))))
     (should (= 1 (length (append (alist-get 'authorizations expected) nil))))
     (chat-session-save session)

     ;; Simulate a fresh Emacs process: no in-memory registry survives.
     (clrhash chat-task--registry)
     (setq chat-task--loaded-p nil)
     (clrhash chat-workspace--registry)
     (chat-workspace-load)
     (clrhash chat-timer--registry)
     (setq chat-timer--loaded-p nil)
     (setq chat-authorization--persistent-records nil
           chat-authorization--persistent-loaded nil)
     (let* ((chat-runtime-identity-runtime-id "runtime-after-restart")
            (loaded (chat-session-load "identity-session"))
            (loaded-entry (car (last (chat-session-summaries loaded))))
            (loaded-snapshot
             (cdr (assoc 'identitySnapshot
                         (cdr (assoc 'metadata loaded-entry)))))
            (result (chat-runtime-identity-verify loaded loaded-snapshot))
            (prepared
             (chat-context--apply-session-summary
              (chat-session-messages loaded) loaded)))
       (should (eq (plist-get result :status) 'valid))
       (should
        (seq-find
         (lambda (message)
           (plist-get (chat-message-metadata message) :durable-summary))
         prepared))
       (should
        (equal chat-runtime-identity-runtime-id
               (cdr (assoc
                     'identityRuntimeId
                     (cdr (assoc 'metadata loaded-entry))))))))))

(ert-deftest chat-runtime-identity-restart-refuses-workspace-mismatch ()
  "A changed workspace identity is explicit stale-snapshot failure."
  (chat-runtime-identity-test-with-state
   (let ((entry (chat-context-compact-session
                 session 100 "Bounded durable summary" "test"))
         observed)
     (should entry)
     (setf (chat-workspace-id (chat-workspace-get session))
           "workspace-replaced")
     (let ((chat-runtime-identity-runtime-id "runtime-after-restart")
           (chat-event-observer-functions
            (list (lambda (event)
                    (when (eq (chat-event-type event)
                              'compaction-identity-stale)
                      (setq observed event))))))
       (should-error
        (chat-context--apply-session-summary
         (chat-session-messages session) session)
        :type 'chat-runtime-identity-stale)
       (should observed)
       (should
        (equal ["workspace"]
               (alist-get 'changed_fields (chat-event-payload observed))))))))

(ert-deftest chat-runtime-identity-same-runtime-refreshes-deliberate-change ()
  "A deliberate same-runtime identity change refreshes the next boundary."
  (chat-runtime-identity-test-with-state
   (let* ((entry (chat-context-compact-session
                  session 100 "Bounded durable summary" "test"))
          (now (round (* 1000 (float-time))))
          (authorization
           (chat-authorization-record-create
            :id "authorization-second" :source 'human
            :session-id (chat-session-id session) :task-id "task-active"
            :repository-id (chat-runtime-identity-test--digest ?d)
            :operation "files_read"
            :resource-set-digest (chat-runtime-identity-test--digest ?e)
            :command-plan-digest (chat-runtime-identity-test--digest ?f)
            :created-at now :expires-at (+ now 3600000) :remaining-uses 2
            :decision-evidence-id "approval-event-second")))
     (should entry)
     (chat-authorization-add authorization 'persistent session)
     (chat-context--apply-session-summary
      (chat-session-messages session) session)
     (let ((snapshot
            (cdr (assoc
                  'identitySnapshot
                  (cdr (assoc 'metadata entry))))))
       (should (= 2
                  (length (append (alist-get 'authorizations snapshot)
                                  nil))))))))

(ert-deftest chat-runtime-identity-invalid-current-state-is-stale ()
  "Broken current references become stale-snapshot, not an internal error."
  (chat-runtime-identity-test-with-state
   (let ((entry (chat-context-compact-session
                 session 100 "Bounded durable summary" "test")))
     (should entry)
     (remhash "task-active" chat-task--registry)
     (let ((chat-runtime-identity-runtime-id "runtime-after-restart"))
       (should-error
        (chat-context--apply-session-summary
         (chat-session-messages session) session)
        :type 'chat-runtime-identity-stale)))))

(ert-deftest chat-runtime-identity-refuses-unbounded-collections ()
  "Snapshot construction refuses to truncate active identity records."
  (chat-runtime-identity-test-with-state
   (let ((chat-runtime-identity-max-records 0))
     (should-error (chat-runtime-identity-capture session)
                   :type 'chat-runtime-identity-invalid))))

(ert-deftest chat-runtime-identity-rejects-tampered-snapshot-digest ()
  "A modified snapshot never becomes trusted merely by staying in one runtime."
  (chat-runtime-identity-test-with-state
   (let* ((entry (chat-context-compact-session
                  session 100 "Bounded durable summary" "test"))
          (metadata (cdr (assoc 'metadata entry)))
          (snapshot (cdr (assoc 'identitySnapshot metadata))))
     (setcdr (assoc 'sessionId snapshot) "different-session")
     (should-error
      (chat-context--apply-session-summary
       (chat-session-messages session) session)
      :type 'chat-runtime-identity-stale))))

(ert-deftest chat-runtime-identity-rejects-versioned-and-inexact-shapes ()
  "Only the current unversioned runtime identity shape is valid."
  (chat-runtime-identity-test-with-state
   (let ((snapshot (chat-runtime-identity-capture session)))
     (dolist (invalid
              (list (cons '(schemaVersion . 1) (copy-tree snapshot))
                    (assq-delete-all 'tasks (copy-tree snapshot))
                    (cons (car snapshot) (copy-tree snapshot))
                    (append (copy-tree snapshot) '((inventedField . t)))))
       (let* ((facts (assq-delete-all 'snapshotId invalid))
              (resigned
               (append facts
                       (list (cons 'snapshotId
                                   (chat-runtime-identity--digest facts))))))
         (should-not
          (chat-runtime-identity-snapshot-valid-p resigned)))))))

(provide 'test-chat-runtime-identity)
;;; test-chat-runtime-identity.el ends here
