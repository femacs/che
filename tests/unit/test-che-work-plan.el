;;; test-che-work-plan.el --- Tests for durable work plans -*- lexical-binding: t -*-

(require 'ert)
(require 'cl-lib)
(require 'test-helper)
(require 'che-work-plan)
(require 'che-execution)
(require 'che-session-wire)

(defun che-work-plan-test--session ()
  "Return one code-capable test session."
  (let ((session (che-session-create "Plan" 'kimi)))
    (che-session-metadata-set session 'code-enabled t)
    (che-session-metadata-set session 'activeTaskId "task-1")
    session))

(defun che-work-plan-test--items (&optional third)
  "Return a small dependency-ordered item description list."
  (append
   '(((id . "inspect") (title . "Inspect")
      (acceptance . "Relevant code is understood"))
     ((id . "change") (title . "Change") (dependencies . ["inspect"])
      (acceptance . "The requested behavior works")))
   (when third
     '(((id . "verify") (title . "Verify") (dependencies . ["change"])
        (acceptance . "Tests pass"))))))


(ert-deftest che-work-plan-persists-and-reloads-with-task-scope ()
  "A plan is session durable and retains its foreground task identity."
  (che-test-with-temp-dir
   (let* ((che-session-auto-save t)
          (session (che-work-plan-test--session))
          (_target
           (che-session-metadata-set session 'activeWorkTargetId "target-1"))
          (plan (che-test-plan-mutate #'che-work-plan-create
                 session "Implement reliable plans"
                 (che-work-plan-test--items))))
     (should (= 1 (che-work-plan-revision plan)))
     (should (equal "task-1" (che-work-plan-task-id plan)))
     (should (equal "target-1"
                    (che-work-plan--metadata-value plan 'workTargetId)))
     (let* ((loaded (che-session-load (che-session-id session)))
            (restored (che-work-plan-current loaded)))
       (should (equal (che-work-plan-id plan) (che-work-plan-id restored)))
       (should (= 2 (length (che-work-plan-items restored))))
       (should (equal "target-1"
                      (che-work-plan--metadata-value
                       restored 'workTargetId)))
       (should (equal "inspect"
                      (car (che-work-plan-item-dependencies
                            (cadr (che-work-plan-items restored))))))))))

(ert-deftest che-work-plan-refuses-empty-duplicate-and-cyclic-plans ()
  "Plan construction rejects states that cannot guide execution."
  (che-test-with-temp-dir
   (let ((session (che-work-plan-test--session)))
     (should-error (che-test-plan-mutate #'che-work-plan-create session "Empty" nil)
                   :type 'che-work-plan-invalid)
     (should-error
      (che-test-plan-mutate #'che-work-plan-create
       session "Duplicate"
       '(((id . "same") (title . "One"))
         ((id . "same") (title . "Two"))))
      :type 'che-work-plan-invalid)
     (should-error
      (che-test-plan-mutate #'che-work-plan-create
       session "Cycle"
       '(((id . "a") (title . "A") (dependencies . ["b"]))
         ((id . "b") (title . "B") (dependencies . ["a"]))))
      :type 'che-work-plan-invalid))))

(ert-deftest che-work-plan-updates-append-state-without-rewriting-history ()
  "Plan creation and revision persist without serializing message history."
  (che-test-with-temp-dir
   (let* ((che-session-directory temp-dir)
          (che-session-auto-save t)
          (session (che-work-plan-test--session))
          (message (make-che-message :id "retained-plan-history" :role :user
                                    :content "Keep the original history"
                                    :timestamp (current-time))))
     (che-session-add-message session message)
     (let ((baseline (che-session-save-async session)))
       (che-test-store-wait (lambda () (che-session-store-handle-done-p baseline)))
       (should (che-session-store-handle-committed-p baseline)))
     (let* ((file (che-session--file-name (che-session-id session)))
            (before (with-temp-buffer (insert-file-contents file)
                                      (buffer-string)))
            plan)
       (cl-letf (((symbol-function 'che-session-save)
                  (lambda (&rest _) (error "Plan rewrote message history"))))
         (setq plan (che-test-plan-mutate #'che-work-plan-create session "Persist state"
                                          (che-work-plan-test--items)))
         (setq plan (che-test-plan-mutate #'che-work-plan-transition-item
                     session (che-work-plan-id plan) (che-work-plan-revision plan)
                     "inspect" 'in-progress)))
       (let* ((after (with-temp-buffer (insert-file-contents file)
                                      (buffer-string)))
              (loaded (che-session-load (che-session-id session)))
              (restored (che-work-plan-current loaded)))
         (should (string-prefix-p before after))
         (should (> (length after) (length before)))
         (should (= 2 (che-work-plan-revision restored)))
         (should (equal (che-work-plan-id plan) (che-work-plan-id restored)))
         (should (= 1 (length (che-session-messages loaded))))
         (should (equal "retained-plan-history"
                        (che-message-id (car (che-session-messages loaded))))))))))

(ert-deftest che-work-plan-enforces-dependencies-and-one-active-item ()
  "Only one dependency-ready item may be in progress."
  (che-test-with-temp-dir
   (let* ((session (che-work-plan-test--session))
          (plan (che-test-plan-mutate #'che-work-plan-create session "Ordered"
                                       (che-work-plan-test--items))))
     (should-error
      (che-test-plan-mutate #'che-work-plan-transition-item
       session (che-work-plan-id plan) 1 "change" 'in-progress)
      :type 'che-work-plan-invalid)
     (setq plan (che-test-plan-mutate #'che-work-plan-transition-item
                 session (che-work-plan-id plan) 1 "inspect" 'in-progress))
     (should-error
      (che-test-plan-mutate #'che-work-plan-transition-item
       session (che-work-plan-id plan) 2 "change" 'in-progress)
      :type 'che-work-plan-invalid)
     (should (eq 'in-progress
                 (che-work-plan-item-status
                 (car (che-work-plan-items plan))))))))

(ert-deftest che-work-plan-start-first-ready-honors-dependencies-and-order ()
  "The compound start chooses the earliest ready item under one revision."
  (che-test-with-temp-dir
   (let* ((session (che-work-plan-test--session))
          (plan
           (che-test-plan-mutate #'che-work-plan-create
            session "Start ready"
            '(((id . "dependent") (title . "Dependent")
               (dependencies . ["root"]))
              ((id . "root") (title . "Root"))))))
     (setq plan
           (che-test-plan-mutate #'che-work-plan-start-first-ready
            session (che-work-plan-id plan) 1))
     (should (= 2 (che-work-plan-revision plan)))
     (should (eq 'pending
                 (che-work-plan-item-status
                  (car (che-work-plan-items plan)))))
     (should (eq 'in-progress
                 (che-work-plan-item-status
                  (cadr (che-work-plan-items plan))))))))

(ert-deftest che-work-plan-completion-requires-resolvable-evidence ()
  "Terminal success is backed by a known runtime evidence id."
  (che-test-with-temp-dir
   (let* ((session (che-work-plan-test--session))
          (plan (che-test-plan-mutate #'che-work-plan-create
                 session "Evidence"
                 '(((id . "first") (title . "First"))
                   ((id . "next") (title . "Next")
                    (dependencies . ["first"])))))
          (che-work-plan-evidence-resolver-functions
           (list (lambda (candidate task-id evidence-id)
                   (and (eq candidate session)
                        (equal task-id "task-1")
                        (equal evidence-id "test:passed"))))))
     (setq plan (che-test-plan-mutate #'che-work-plan-transition-item
                 session (che-work-plan-id plan) 1 "first" 'in-progress))
     (let ((err
            (should-error
             (che-test-plan-mutate #'che-work-plan-transition-item
              session (che-work-plan-id plan) 2 "first" 'completed
              :evidence '("unknown:evidence"))
             :type 'che-work-plan-invalid)))
       (should (string-match-p
                "unknown:evidence"
                (error-message-string err)))
       (should (string-match-p
                "successful tool result"
                (error-message-string err))))
     (setq plan (che-test-plan-mutate #'che-work-plan-transition-item
                 session (che-work-plan-id plan) 2 "first" 'completed
                 :evidence '("test:passed")))
     (should (eq 'active (che-work-plan-status plan)))
     (should (equal '("test:passed")
                    (che-work-plan-item-evidence
                     (car (che-work-plan-items plan)))))
     (let ((fragment (che-work-plan-context-fragment session "task-1" 2)))
       (should (string-match-p "New evidence: test:passed"
                               (che-context-fragment-payload fragment)))))))

(ert-deftest che-work-plan-rejects-evidence-from-another-session-or-task ()
  "A globally known ID cannot complete work in the wrong scope."
  (che-test-with-temp-dir
   (let* ((session (che-work-plan-test--session))
          (che-execution--records (make-hash-table :test 'equal))
          (foreign-request
           (che-execution-request-create
            :id "execution:foreign" :session-id "other-session"
            :task-id "task-1"))
          (foreign-record
           (che-execution-record-create
            :id "execution:foreign" :request foreign-request
            :status 'completed)))
     (puthash "execution:foreign" foreign-record che-execution--records)
     (should-not
      (che-work-plan-evidence-known-p
       session "task-1" "execution:foreign"))
     (let* ((local-request
             (che-execution-request-create
              :id "execution:local" :session-id (che-session-id session)
              :task-id "task-1"))
            (local-record
             (che-execution-record-create
              :id "execution:local" :request local-request
              :status 'completed)))
       (puthash "execution:local" local-record che-execution--records)
       (should
       (che-work-plan-evidence-known-p
        session "task-1" "execution:local"))))))

(ert-deftest che-work-plan-resolves-tool-events-by-agent-task-scope ()
  "A post-tool event is evidence only for its owning Agent task."
  (che-test-with-temp-dir
   (let ((session (che-work-plan-test--session)))
     (cl-letf (((symbol-function 'che-session-wire-read-all)
                (lambda (session-id)
                  (should (equal session-id (che-session-id session)))
                  '(((event_id . "event-tool-result")
                     (task_id . "tool-call-id")
                     (agent_task_id . "task-1"))))))
       (should
        (che-work-plan-evidence-known-p
         session "task-1" "event-tool-result"))
       (should-not
        (che-work-plan-evidence-known-p
         session "task-2" "event-tool-result"))))))

(ert-deftest che-work-plan-stale-write-does-not-change-session-metadata ()
  "A stale writer fails before touching the persisted projection."
  (che-test-with-temp-dir
   (let* ((session (che-work-plan-test--session))
          (plan (che-test-plan-mutate #'che-work-plan-create session "Lock"
                                       (che-work-plan-test--items)))
          (before (copy-tree (che-session-metadata session))))
     (should-error
      (che-test-plan-mutate #'che-work-plan-transition-item
       session (che-work-plan-id plan) 0 "inspect" 'in-progress)
      :type 'che-work-plan-stale-revision)
     (should (equal before (che-session-metadata session))))))

(ert-deftest che-work-plan-transitions-are-session-auditable-and-bounded ()
  "Plan facts enter the session wire without copying objective text."
  (che-test-with-temp-dir
   (let* ((che-session-wire--sequences (make-hash-table :test 'equal))
          (che-session-wire--sizes (make-hash-table :test 'equal))
          (session (che-work-plan-test--session))
          (plan (che-test-plan-mutate #'che-work-plan-create
                 session "Sensitive objective body"
                 '(((id . "audit") (title . "Audit"))))))
     (che-test-plan-mutate #'che-work-plan-transition-item
      session (che-work-plan-id plan) 1 "audit" 'in-progress)
     (let* ((records (che-session-wire-read-all (che-session-id session)))
            (kinds (mapcar (lambda (record) (alist-get 'kind record)) records)))
       (should (equal '("plan-created" "plan-item-started") kinds))
       (dolist (record records)
         (should (equal (che-session-id session)
                        (alist-get 'session_id record)))
         (should-not
          (string-match-p "Sensitive objective body"
                          (prin1-to-string record))))))))

(ert-deftest che-work-plan-update-replaces-only-pending-future-tail ()
  "Plan updates preserve started history and validate the new future DAG."
  (che-test-with-temp-dir
   (let* ((session (che-work-plan-test--session))
          (plan (che-test-plan-mutate #'che-work-plan-create session "Adapt"
                                       (che-work-plan-test--items t))))
     (setq plan (che-test-plan-mutate #'che-work-plan-transition-item
                 session (che-work-plan-id plan) 1 "inspect" 'in-progress))
     (setq plan (che-test-plan-mutate #'che-work-plan-update-future
                 session (che-work-plan-id plan) 2
                 '(((id . "replacement") (title . "Replacement")
                    (dependencies . ["inspect"])))
                 :objective "Adapted objective"))
     (should (= 3 (che-work-plan-revision plan)))
     (should (equal "Adapted objective" (che-work-plan-objective plan)))
     (should (equal '("inspect" "replacement")
                    (mapcar #'che-work-plan-item-id
                            (che-work-plan-items plan))))
     (should (eq 'in-progress
                 (che-work-plan-item-status
                  (car (che-work-plan-items plan)))))
     (should-error
      (che-test-plan-mutate #'che-work-plan-update-future
       session (che-work-plan-id plan) 2
       '(((id . "stale") (title . "Stale"))))
      :type 'che-work-plan-stale-revision))))

(ert-deftest che-work-plan-appends-requirement-after-unchanged-future-tail ()
  "A normal follow-up extends the DAG without rewriting existing work."
  (che-test-with-temp-dir
   (let* ((session (che-work-plan-test--session))
          (plan (che-test-plan-mutate #'che-work-plan-create session "Adapt"
                                       (che-work-plan-test--items t))))
     (setq plan (che-test-plan-mutate #'che-work-plan-transition-item
                 session (che-work-plan-id plan) 1 "inspect" 'in-progress))
     (let* ((before
             (mapcar #'che-work-plan--item-to-alist
                     (che-work-plan-items plan)))
            (input (che-user-input-record
                    session "Also update the guide" :message-id "msg-tail"
                    :task-id "task-1" :plan-id (che-work-plan-id plan)))
            (intake (che-requirement-admit
                     session input :active-run t :send-mode 'incorporate
                     :model-dispatch-p t :task-id "task-1"
                     :plan-id (che-work-plan-id plan)
                     :acceptance-description "The guide is updated")))
       (setq plan
             (che-test-plan-mutate #'che-work-plan-append-requirement
              session (che-work-plan-id plan) 2 intake))
       (should (= 3 (che-work-plan-revision plan)))
       (should (equal before
                      (mapcar #'che-work-plan--item-to-alist
                              (seq-take (che-work-plan-items plan) 3))))
       (let ((appended (car (last (che-work-plan-items plan)))))
         (should (eq 'pending (che-work-plan-item-status appended)))
         (should (equal '("verify")
                        (che-work-plan-item-dependencies appended)))
         (should (equal "The guide is updated"
                        (che-work-plan-item-acceptance appended)))
         (should
          (equal (che-requirement-intake-id intake)
                 (alist-get 'requirementIntakeId
                            (che-work-plan-item-metadata appended)))))
       (let ((retried
              (che-test-plan-mutate #'che-work-plan-append-requirement
               session (che-work-plan-id plan) 2 intake)))
         (should (= 3 (che-work-plan-revision retried)))
         (should (= 4 (length (che-work-plan-items retried)))))))))

(ert-deftest che-work-plan-refuses-requirement-from-another-task ()
  "A plan tail cannot absorb an intake owned by another task."
  (che-test-with-temp-dir
   (let* ((session (che-work-plan-test--session))
          (plan (che-test-plan-mutate #'che-work-plan-create session "Scoped"
                                       (che-work-plan-test--items)))
          (input (che-user-input-record
                  session "foreign" :message-id "msg-foreign"
                  :task-id "task-2" :plan-id (che-work-plan-id plan)))
          (intake (che-requirement-admit
                   session input :active-run t :send-mode 'incorporate
                   :model-dispatch-p t :task-id "task-2"
                   :plan-id (che-work-plan-id plan))))
     (should-error
      (che-test-plan-mutate #'che-work-plan-append-requirement
       session (che-work-plan-id plan) 1 intake)
      :type 'che-work-plan-invalid)
     (should (= 1 (che-work-plan-revision
                   (che-work-plan-current session)))))))

(ert-deftest che-work-plan-list-is-newest-first-and-detached ()
  "History listing cannot mutate the authoritative session projection."
  (che-test-with-temp-dir
   (let* ((session (che-work-plan-test--session))
          (first (che-test-plan-mutate #'che-work-plan-create
                  session "First" '(((id . "one") (title . "One"))))))
     (che-test-plan-mutate #'che-work-plan-cancel session (che-work-plan-id first) 1)
     (let* ((second (che-test-plan-mutate #'che-work-plan-create
                     session "Second" '(((id . "two") (title . "Two")))))
            (listed (che-work-plan-list session)))
       (should (equal (che-work-plan-id second)
                      (che-work-plan-id (car listed))))
       (setf (che-work-plan-objective (car listed)) "Changed copy")
       (should (equal "Second"
                      (che-work-plan-objective
                       (che-work-plan-current session))))))))

(ert-deftest che-work-plan-restart-blocks-and-explicit-resume-recovers ()
  "An interrupted in-progress item never resumes invisibly."
  (che-test-with-temp-dir
   (let* ((session (che-work-plan-test--session))
          (che-work-plan--runtime-id "runtime-a")
          (plan (che-test-plan-mutate #'che-work-plan-create
                 session "Restart"
                 '(((id . "item") (title . "Item"))))))
     (setq plan (che-test-plan-mutate #'che-work-plan-transition-item
                 session (che-work-plan-id plan) 1 "item" 'in-progress))
     (let ((che-work-plan--runtime-id "runtime-b"))
       (should (che-work-plan-context-fragment session "task-1"))
       (should (che-work-plan-ui-projection session))
       (setq plan (che-work-plan-current session))
       (should (= 2 (che-work-plan-revision plan)))
       (should (eq 'active (che-work-plan-status plan)))
       (setq plan (che-test-plan-mutate #'che-work-plan-recover-current session))
       (should (eq 'blocked (che-work-plan-status plan)))
       (should (= 3 (che-work-plan-revision plan)))
       (should (equal "interrupted"
                      (che-work-plan-item-blocker-reason
                       (car (che-work-plan-items plan)))))
       (should-error
        (che-test-plan-mutate #'che-work-plan-transition-item
         session (che-work-plan-id plan) (che-work-plan-revision plan)
         "item" 'in-progress)
        :type 'che-work-plan-invalid)
       (setq plan (che-test-plan-mutate #'che-work-plan-resume
                   session (che-work-plan-id plan)
                   (che-work-plan-revision plan)))
       (should (eq 'active (che-work-plan-status plan)))
       (should (eq 'pending
                   (che-work-plan-item-status
                    (car (che-work-plan-items plan)))))))))

(ert-deftest che-work-plan-foreign-task-mutation-refuses-before-evidence-read ()
  "A new Run cannot mutate an old Task's Plan or scan its evidence journal."
  (che-test-with-temp-dir
   (let* ((session (che-work-plan-test--session))
          (plan (che-test-plan-mutate #'che-work-plan-create
                 session "Scoped" (che-work-plan-test--items)))
          wire-read)
     (setq plan (che-test-plan-mutate #'che-work-plan-transition-item
                 session (che-work-plan-id plan) 1 "inspect" 'in-progress))
     (let ((che-execution-current-context '(:task-id "task-2")))
       (cl-letf (((symbol-function 'che-session-wire-read-all)
                  (lambda (&rest _) (setq wire-read t) nil)))
         (let ((failure (should-error
                         (che-work-plan-transition-item
                          session (che-work-plan-id plan) 2 "inspect" 'completed
                          :evidence '("event-owned-by-task-2"))
                         :type 'che-work-plan-invalid)))
           (should (string-match-p "owned by Task task-1"
                                   (error-message-string failure)))
           (should (string-match-p "current Task task-2"
                                   (error-message-string failure))))))
     (should-not wire-read)
     (should (= 2 (che-work-plan-revision (che-work-plan-find session (che-work-plan-id plan)))))
     (let ((che-execution-current-context '(:task-id "task-1"))
           (che-work-plan-evidence-resolver-functions
            (list (lambda (_session task id)
                    (and (equal task "task-1") (equal id "event-same-task"))))))
       (should (eq 'completed
                   (che-work-plan-item-status
                    (car (che-work-plan-items
                          (che-test-plan-mutate #'che-work-plan-transition-item
                           session (che-work-plan-id plan) 2 "inspect" 'completed
                           :evidence '("event-same-task")))))))))))

(ert-deftest che-work-plan-does-not-cross-foreground-task-scope ()
  "A plan for one foreground task does not project into another."
  (che-test-with-temp-dir
   (let* ((session (che-work-plan-test--session))
          (plan (che-test-plan-mutate #'che-work-plan-create
                 session "Scoped" '(((id . "item") (title . "Item"))))))
     (setq plan (che-test-plan-mutate #'che-work-plan-transition-item
                 session (che-work-plan-id plan) 1 "item" 'in-progress))
     (che-session-metadata-set session 'activeTaskId "task-2")
     (should-not (che-work-plan-context-fragment session "task-2")))))

(ert-deftest che-work-plan-context-is-bounded-and-task-scoped ()
  "Only a compact active slice enters model context."
  (che-test-with-temp-dir
   (let* ((session (che-work-plan-test--session))
          (plan (che-test-plan-mutate #'che-work-plan-create session "上下文计划"
                                       (che-work-plan-test--items t)))
          (fragment (che-work-plan-context-fragment session "task-1")))
     (should fragment)
     (should (eq 'task (che-context-fragment-scope fragment)))
     (should (equal "task-1" (che-context-fragment-scope-id fragment)))
     (should (string-match-p "Current item 1/3: Inspect"
                             (che-context-fragment-payload fragment)))
     (should (string-match-p "Remaining: Change; Verify"
                             (che-context-fragment-payload fragment)))
     (should (equal (che-work-plan-id plan)
                    (che-context-fragment-source-id fragment))))))

(ert-deftest che-work-plan-context-has-an-independent-hard-limit ()
  "Large plan fields cannot turn the active slice into prompt history."
  (che-test-with-temp-dir
   (let* ((session (che-work-plan-test--session))
          (che-work-plan-max-projection-chars 512)
          (_plan
           (che-test-plan-mutate #'che-work-plan-create
            session (make-string 4000 ?o)
            `(((id . "large") (title . ,(make-string 2000 ?t))
               (acceptance . ,(make-string 3000 ?a))))))
          (fragment (che-work-plan-context-fragment session "task-1")))
     (should (<= (length (che-context-fragment-payload fragment)) 512)))))

(ert-deftest che-work-plan-refuses-unknown-record-fields ()
  "Work-plan persistence accepts only its sole current structure."
  (let* ((session (che-work-plan-test--session))
         (plan (che-test-plan-mutate #'che-work-plan-create
                session "Current" '(((id . "item") (title . "Item")))))
         (record (append (che-work-plan-to-alist plan) '((unexpected . t))))
         (item (append (car (append (alist-get 'items record) nil))
                       '((unexpected . t)))))
    (should-error (che-work-plan-from-alist record)
                  :type 'che-work-plan-invalid)
    (should-error (che-work-plan--item-from-alist item)
                  :type 'che-work-plan-invalid)))

(ert-deftest che-work-plan-rejects-obsolete-and-inferred-record-state ()
  "Durable plans reject old fields, missing values and unknown states."
  (let* ((session (che-work-plan-test--session))
         (plan (che-test-plan-mutate #'che-work-plan-create
                session "Current" '(((id . "item") (title . "Item")))))
         (record (che-work-plan-to-alist plan))
         (item (car (append (alist-get 'items record) nil))))
    (should-not (assq 'skip record))
    (dolist (invalid
             (list (append (copy-tree record) '((skip . nil)))
                   (assq-delete-all 'revision (copy-tree record))
                   (cons '("id" . "string-key")
                         (assq-delete-all 'id (copy-tree record)))))
      (should-error (che-work-plan-from-alist invalid)
                    :type 'che-work-plan-invalid))
    (let ((invalid (copy-tree record)))
      (setcdr (assq 'status invalid) "invented-plan-status")
      (should-error (che-work-plan-from-alist invalid)
                    :type 'che-work-plan-invalid))
    (let ((invalid (copy-tree item)))
      (setcdr (assq 'status invalid) "invented-item-status")
      (should-error (che-work-plan--item-from-alist invalid)
                    :type 'che-work-plan-invalid))
    (dolist (field '(items))
      (let ((invalid (copy-tree record)))
        (setcdr (assq field invalid) nil)
        (should-error (che-work-plan-from-alist invalid)
                      :type 'che-work-plan-invalid)))
    (dolist (field '(dependencies evidence))
      (let ((invalid (copy-tree item)))
        (setcdr (assq field invalid) nil)
        (should-error (che-work-plan--item-from-alist invalid)
                      :type 'che-work-plan-invalid)))))

(provide 'test-che-work-plan)
;;; test-che-work-plan.el ends here

(ert-deftest che-work-plan-successor-creates-without-changing-terminal-owner-plan ()
  (che-test-with-temp-dir
   (let* ((session (che-work-plan-test--session))
          (che-task--registry (make-hash-table :test 'equal))
          (che-task--loaded-p t) (che-task-auto-save nil)
          (old (che-test-plan-mutate #'che-work-plan-create
                session "Old task" (che-work-plan-test--items)))
          (before (che-work-plan-to-alist old)))
     (che-task-adopt :id "task-1" :session-id (che-session-id session) :status 'blocked)
     (che-session-metadata-set session 'activeTaskId "task-2")
     (let ((new (che-test-plan-mutate #'che-work-plan-create
                 session "Successor task" (che-work-plan-test--items))))
       (should (equal "task-2" (che-work-plan-task-id new)))
       (should (equal before (che-work-plan-to-alist
                             (che-work-plan-find session (che-work-plan-id old)))))
       (should-error (che-work-plan-create session "Duplicate" (che-work-plan-test--items))
                     :type 'che-work-plan-invalid)))))

(ert-deftest che-work-plan-successor-refuses-missing-or-live-plan-owner ()
  (che-test-with-temp-dir
   (let* ((session (che-work-plan-test--session))
          (che-task--registry (make-hash-table :test 'equal))
          (che-task--loaded-p t) (che-task-auto-save nil)
          (_old (che-work-plan-create session "Old task" (che-work-plan-test--items))))
     (che-session-metadata-set session 'activeTaskId "task-2")
     (should-error (che-work-plan-create session "Missing" (che-work-plan-test--items))
                   :type 'che-work-plan-invalid)
     (che-task-adopt :id "task-1" :session-id (che-session-id session) :status 'running)
     (should-error (che-work-plan-create session "Live" (che-work-plan-test--items))
                   :type 'che-work-plan-invalid))))


(ert-deftest che-work-plan-metadata-preparation-does-not-walk-transcript ()
  "Plan preparation neither copies nor serializes unrelated history."
  (che-test-with-temp-dir
   (let* ((session (che-work-plan-test--session))
          (history (list (make-che-message :id "unrelated-history" :role :user
                                           :content (make-string 65536 ?h)
                                           :timestamp (current-time))))
          (_history (setf (che-session-messages session) history))
          (original (copy-tree (che-session-metadata session)))
          captured)
     (cl-letf (((symbol-function 'che-session--detached-session)
                (lambda (&rest _) (ert-fail "Unexpected transcript copy")))
               ((symbol-function 'che-session--logical-view)
                (lambda (&rest _) (ert-fail "Unexpected transcript traversal")))
               ((symbol-function 'che-session-update-metadata-async)
                (lambda (_session metadata &rest _)
                  (setq captured metadata) 'owned-handle)))
       (should
        (eq 'owned-handle
            (che-work-plan--commit-mutation
             session
             (lambda (candidate)
               (should (eq history (che-session-messages candidate)))
               (che-session-metadata-set candidate 'planPreparationFixture t)
               nil)
             nil)))
       (should (equal original (che-session-metadata session)))
       (should (alist-get 'planPreparationFixture captured))
       (setq captured nil)
       ;; An unchanged retry must not allocate another storage job.
       (should-not (che-work-plan--commit-mutation session (lambda (_) nil) nil))
       (should-not captured)))))
