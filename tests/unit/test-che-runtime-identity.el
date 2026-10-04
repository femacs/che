;;; test-che-runtime-identity.el --- Runtime identity replay tests -*- lexical-binding: t; -*-

;; Copyright (C) 2026 che contributors

;;; Commentary:

;; Verify that context compaction preserves active run identities across a
;; complete durable-store reload and fails closed on mismatched identity.

;;; Code:

(require 'ert)
(require 'test-helper)
(require 'che-context)
(require 'che-runtime-identity)

(defun che-runtime-identity-test--digest (character)
  "Return one deterministic SHA-256-shaped string using CHARACTER."
  (make-string 64 character))

(defun che-runtime-identity-test--install-state (session root)
  "Install one complete active identity graph owned by SESSION under ROOT."
  (let* ((session-id (che-session-id session))
         (task-id "task-active")
         (now (round (* 1000 (float-time))))
         (task
          (che-task-create
           :id task-id :kind 'agent :title "Active task" :status 'waiting
           :session-id session-id :source 'agent :created-at "2026-09-08T10:00:00+0800"
           :updated-at "2026-09-08T10:00:01+0800"))
         (workspace
          (che-workspace-create-record
           :id "workspace-active" :session-id session-id :kind 'worktree
           :source-root root
           :path (expand-file-name "worktree/" root)
           :base-revision "0123456789abcdef" :created-at now))
         (timer
          (che-runtime-timer-create
           :id "timer-active" :session-id session-id
           :owner-task-id task-id :owner-run-id "run-active"
           :run-revision 3 :target-task-id task-id
           :continuation-kind 'await
           :descriptor '((type . "task-await") (taskId . "task-active"))
           :deadline-ms (+ now 60000) :created-at-ms now :status 'armed))
         (authorization
          (che-authorization-record-create
           :id "authorization-active" :source 'human
           :session-id session-id :task-id task-id
           :repository-id (che-runtime-identity-test--digest ?a)
           :operation "files_write"
           :resource-set-digest (che-runtime-identity-test--digest ?b)
           :command-plan-digest (che-runtime-identity-test--digest ?c)
           :created-at now :expires-at (+ now 3600000) :remaining-uses 4
           :decision-evidence-id "approval-event-active")))
    (che-session-metadata-set session 'activeTaskId task-id)
    (puthash task-id task che-task--registry)
    (che-task-save)
    (che-work-plan-create
     session "Finish active task"
     '(((title . "Verify restart")
        (acceptance . "Identity remains exact")))
     :task-id task-id)
    (puthash session-id workspace che-workspace--registry)
    (che-workspace-save)
    (puthash (che-runtime-timer-id timer) timer che-timer--registry)
    (che-timer-save)
    (che-authorization-add authorization 'persistent session)
    (setf (che-session-messages session)
          (cl-loop for index from 1 to 8
                   collect
                   (make-che-message
                    :id (format "message-%d" index)
                    :role (if (cl-oddp index) :user :assistant)
                    :content (format "message-%d %s"
                                     index (make-string 180 ?x)))))
    session))

(defmacro che-runtime-identity-test-with-state (&rest body)
  "Run BODY with isolated durable identity stores."
  `(che-test-with-temp-dir
    (let* ((che-workspace-directory
            (expand-file-name "workspaces/" che-state-dir))
           (che-workspace--registry (make-hash-table :test 'equal))
           (che-authorization-file
            (expand-file-name "authorizations.eld" che-state-dir))
           (che-authorization-persist t)
           (che-authorization--persistent-records nil)
           (che-authorization--persistent-loaded t)
           (che-authorization--receipts (make-hash-table :test 'equal))
           (che-session-auto-save t)
           (che-runtime-identity-runtime-id "runtime-before-restart")
           (session
            (cl-letf (((symbol-function 'che-session--generate-id)
                       (lambda () "identity-session")))
              (che-session-create "Identity replay" 'test))))
      (che-runtime-identity-test--install-state session temp-dir)
      ,@body)))

(ert-deftest che-runtime-identity-compaction-survives-complete-reload ()
  "All five active identity classes survive compaction and restart."
  (che-runtime-identity-test-with-state
   (let* ((entry (che-context-compact-session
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
     (che-session-save session)

     ;; Simulate a fresh Emacs process: no in-memory registry survives.
     (clrhash che-task--registry)
     (setq che-task--loaded-p nil)
     (clrhash che-workspace--registry)
     (che-workspace-load)
     (clrhash che-timer--registry)
     (setq che-timer--loaded-p nil)
     (setq che-authorization--persistent-records nil
           che-authorization--persistent-loaded nil)
     (let* ((che-runtime-identity-runtime-id "runtime-after-restart")
            (loaded (che-session-load "identity-session"))
            (loaded-entry (car (last (che-session-summaries loaded))))
            (loaded-snapshot
             (cdr (assoc 'identitySnapshot
                         (cdr (assoc 'metadata loaded-entry)))))
            (result (che-runtime-identity-verify loaded loaded-snapshot))
            (prepared
             (che-context--apply-session-summary
              (che-session-messages loaded) loaded)))
       (should (eq (plist-get result :status) 'valid))
       (should
        (seq-find
         (lambda (message)
           (plist-get (che-message-metadata message) :durable-summary))
         prepared))
       (should
        (equal che-runtime-identity-runtime-id
               (cdr (assoc
                     'identityRuntimeId
                     (cdr (assoc 'metadata loaded-entry))))))))))

(ert-deftest che-runtime-identity-restart-refuses-workspace-mismatch ()
  "A changed workspace identity is explicit stale-snapshot failure."
  (che-runtime-identity-test-with-state
   (let ((entry (che-context-compact-session
                 session 100 "Bounded durable summary" "test"))
         observed)
     (should entry)
     (setf (che-workspace-id (che-workspace-get session))
           "workspace-replaced")
     (let ((che-runtime-identity-runtime-id "runtime-after-restart")
           (che-event-observer-functions
            (list (lambda (event)
                    (when (eq (che-event-type event)
                              'compaction-identity-stale)
                      (setq observed event))))))
       (should-error
        (che-context--apply-session-summary
         (che-session-messages session) session)
        :type 'che-runtime-identity-stale)
       (should observed)
       (should
        (equal ["workspace"]
               (alist-get 'changed_fields (che-event-payload observed))))))))

(ert-deftest che-runtime-identity-same-runtime-refreshes-deliberate-change ()
  "A deliberate same-runtime identity change refreshes the next boundary."
  (che-runtime-identity-test-with-state
   (let* ((entry (che-context-compact-session
                  session 100 "Bounded durable summary" "test"))
          (now (round (* 1000 (float-time))))
          (authorization
           (che-authorization-record-create
            :id "authorization-second" :source 'human
            :session-id (che-session-id session) :task-id "task-active"
            :repository-id (che-runtime-identity-test--digest ?d)
            :operation "files_read"
            :resource-set-digest (che-runtime-identity-test--digest ?e)
            :command-plan-digest (che-runtime-identity-test--digest ?f)
            :created-at now :expires-at (+ now 3600000) :remaining-uses 2
            :decision-evidence-id "approval-event-second")))
     (should entry)
     (che-authorization-add authorization 'persistent session)
     (che-context--apply-session-summary
      (che-session-messages session) session)
     (let ((snapshot
            (cdr (assoc
                  'identitySnapshot
                  (cdr (assoc 'metadata entry))))))
       (should (= 2
                  (length (append (alist-get 'authorizations snapshot)
                                  nil))))))))

(ert-deftest che-runtime-identity-invalid-current-state-is-stale ()
  "Broken current references become stale-snapshot, not an internal error."
  (che-runtime-identity-test-with-state
   (let ((entry (che-context-compact-session
                 session 100 "Bounded durable summary" "test")))
     (should entry)
     (remhash "task-active" che-task--registry)
     (let ((che-runtime-identity-runtime-id "runtime-after-restart"))
       (should-error
        (che-context--apply-session-summary
         (che-session-messages session) session)
        :type 'che-runtime-identity-stale)))))

(ert-deftest che-runtime-identity-refuses-unbounded-collections ()
  "Snapshot construction refuses to truncate active identity records."
  (che-runtime-identity-test-with-state
   (let ((che-runtime-identity-max-records 0))
     (should-error (che-runtime-identity-capture session)
                   :type 'che-runtime-identity-invalid))))

(ert-deftest che-runtime-identity-rejects-tampered-snapshot-digest ()
  "A modified snapshot never becomes trusted merely by staying in one runtime."
  (che-runtime-identity-test-with-state
   (let* ((entry (che-context-compact-session
                  session 100 "Bounded durable summary" "test"))
          (metadata (cdr (assoc 'metadata entry)))
          (snapshot (cdr (assoc 'identitySnapshot metadata))))
     (setcdr (assoc 'sessionId snapshot) "different-session")
     (should-error
      (che-context--apply-session-summary
       (che-session-messages session) session)
      :type 'che-runtime-identity-stale))))

(ert-deftest che-runtime-identity-rejects-versioned-and-inexact-shapes ()
  "Only the current unversioned runtime identity shape is valid."
  (che-runtime-identity-test-with-state
   (let ((snapshot (che-runtime-identity-capture session)))
     (dolist (invalid
              (list (cons '(schemaVersion . 1) (copy-tree snapshot))
                    (assq-delete-all 'tasks (copy-tree snapshot))
                    (cons (car snapshot) (copy-tree snapshot))
                    (append (copy-tree snapshot) '((inventedField . t)))))
       (let* ((facts (assq-delete-all 'snapshotId invalid))
              (resigned
               (append facts
                       (list (cons 'snapshotId
                                   (che-runtime-identity--digest facts))))))
         (should-not
          (che-runtime-identity-snapshot-valid-p resigned)))))))

(ert-deftest che-runtime-identity-new-run-verifies-before-task-admission ()
  "A fresh runtime adopts intact identities before changing the active Task."
  (che-runtime-identity-test-with-state
   (che-context-compact-session session 1 nil "manual")
   (let ((che-runtime-identity-runtime-id "runtime-after-restart")
         advanced run)
     (cl-letf (((symbol-function 'che-agent--turn)
                (lambda (current)
                  (che-context--apply-session-summary
                   (che-session-messages session) session)
                  (setq advanced t run current))))
       (setq run (che-agent-start
                  (list :provider 'kimi-code :model "k3-256k" :session session
                        :track-task t :messages (che-session-messages session)))))
     (unwind-protect
         (progn
           (should advanced)
           (should-not (equal "task-active" (che-agent-run-state-task-id run)))
           (should (equal che-runtime-identity-runtime-id
                          (alist-get 'identityRuntimeId
                                     (che-context--summary-metadata
                                      (car (last (che-session-summaries session))))))))
       (when (and run (che-agent-active-p run)) (che-agent-cancel run))))))

(ert-deftest che-runtime-identity-stale-admission-creates-no-task ()
  "A mismatched restart fails before Task allocation or active identity change."
  (che-runtime-identity-test-with-state
   (che-context-compact-session session 1 nil "manual")
   (setf (che-workspace-base-revision (che-workspace-get session)) "changed")
   (let ((che-runtime-identity-runtime-id "runtime-after-restart")
         (before (hash-table-count che-task--registry)))
     (cl-letf (((symbol-function 'che-agent--turn)
                (lambda (_run)
                  (che-context--apply-session-summary
                   (che-session-messages session) session))))
       (should-error
        (che-agent-start
         (list :provider 'kimi-code :model "k3-256k" :session session
               :track-task t :messages (che-session-messages session)))
        :type 'che-runtime-identity-stale))
     (should (= before (hash-table-count che-task--registry)))
     (should (equal "task-active" (che-session-metadata-get session 'activeTaskId))))))

(ert-deftest che-runtime-identity-native-child-retains-parent-relationship ()
  "A native child's parent Task survives capture and ownership verification."
  (che-runtime-identity-test-with-state
   (let* ((child (make-che-session
                  :id "identity-child" :parent-session-id (che-session-id session)
                  :metadata '((parentTaskId . "task-active")
                              (activeTaskId . "task-child"))))
          (task (che-task-create :id "task-child" :kind 'agent :title "Child"
                                :status 'running :session-id "identity-child"
                                :parent-id "task-active" :source 'agent))
          snapshot)
     (puthash "task-child" task che-task--registry)
     (setq snapshot (che-runtime-identity-capture child))
     (should (che-runtime-identity-snapshot-valid-p snapshot))
     (should (= 2 (length (alist-get 'tasks snapshot))))
     (should (eq 'valid (plist-get (che-runtime-identity-verify child snapshot) :status)))
     (setf (che-session-parent-session-id child) "unrelated-session")
     (should (eq 'stale (plist-get (che-runtime-identity-verify child snapshot) :status)))
     (setf (che-session-parent-session-id child) (che-session-id session))
     (setf (che-task-session-id (che-task-get "task-active")) "unrelated-session")
     (should-error (che-runtime-identity-capture child)
                   :type 'che-runtime-identity-invalid))))

(ert-deftest che-runtime-identity-parent-cannot-become-local-task ()
  "Parent linkage grants no active, Plan, waiter or authorization Task role."
  (che-runtime-identity-test-with-state
   (let ((child (make-che-session
                 :id "identity-child" :parent-session-id (che-session-id session)
                 :metadata '((parentTaskId . "task-active")))))
     (che-session-metadata-set child 'activeTaskId "task-active")
     (should-error (che-runtime-identity-capture child)
                   :type 'che-runtime-identity-invalid)
     (che-session-metadata-set child 'activeTaskId nil)
     (dolist (facts '((((taskId . "task-active")) nil nil)
                      (nil [((ownerTaskId . "task-active"))] nil)
                      (nil nil [((taskId . "task-active"))])))
       (cl-letf (((symbol-function 'che-runtime-identity--plan-facts)
                  (lambda (_) (nth 0 facts)))
                 ((symbol-function 'che-runtime-identity--timer-facts)
                  (lambda (_) (nth 1 facts)))
                 ((symbol-function 'che-runtime-identity--authorization-facts)
                  (lambda (_) (nth 2 facts))))
         (should-error (che-runtime-identity-capture child)
                       :type 'che-runtime-identity-invalid))))))

(provide 'test-che-runtime-identity)
;;; test-che-runtime-identity.el ends here
