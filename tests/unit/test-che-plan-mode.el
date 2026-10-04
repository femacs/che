;;; test-che-plan-mode.el --- Tests for read-only Plan Mode -*- lexical-binding: t -*-

(require 'ert)
(require 'test-helper)
(require 'che-plan-mode)
(require 'che-goal)

(defun che-plan-mode-test--session ()
  "Return one code-capable Plan Mode test session."
  (let ((session (che-session-create "Plan Mode" 'kimi)))
    (che-session-metadata-set session 'code-enabled t)
    session))

(defun che-plan-mode-test--register-tool (id effects)
  "Register test tool ID with EFFECTS."
  (che-test-register-tool
   (make-che-forged-tool
    :id id :name (symbol-name id) :description "Plan Mode test tool"
    :language 'elisp :parameters nil :owner 'test :sensitivity 'project
    :effects effects :compiled-function #'ignore :is-active t)))

(defun che-plan-mode-test--call (id)
  "Return a tool call for ID."
  (list :name (symbol-name id) :arguments nil))

(ert-deftest che-plan-mode-rejects-unknown-durable-fields ()
  "Only the current Plan Mode record shape is accepted."
  (let* ((state (che-plan-mode-state-create
                 :revision 1 :enabled t :status 'researching))
         (record (che-plan-mode-to-alist state)))
    (should-error
     (che-plan-mode-from-alist
      (append record '((unexpected . t))))
     :type 'che-plan-mode-invalid)))

(ert-deftest che-plan-mode-persists-read-only-state-across-reload ()
  "An active planning boundary survives session reload without approval."
  (che-test-with-temp-dir
   (let* ((che-session-auto-save t)
          (session (che-plan-mode-test--session))
          (state (che-test-mode-mutate #'che-plan-mode-enter session))
          (loaded (che-session-load (che-session-id session)))
          (restored (che-plan-mode-current loaded)))
     (should (= 1 (che-plan-mode-state-revision state)))
     (should (che-plan-mode-state-enabled restored))
     (should (eq 'researching (che-plan-mode-state-status restored)))
     (should-not (che-plan-mode-state-approved-at restored))
     (let* ((plan
             (che-test-plan-mutate #'che-work-plan-create
              session "Persisted proposal"
              '(((id . "inspect") (title . "Inspect")
                 (acceptance . "The relevant code is identified")))))
            (ready
             (che-test-mode-mutate #'che-plan-mode-submit
              session (che-work-plan-id plan)
              (che-plan-mode-state-revision state)))
            (reloaded (che-session-load (che-session-id session)))
            (ready-restored (che-plan-mode-current reloaded)))
       (should (eq 'ready (che-plan-mode-state-status ready-restored)))
       (should (equal (che-work-plan-id plan)
                      (che-plan-mode-state-plan-id ready-restored)))
       (should (= (che-work-plan-revision plan)
                  (che-plan-mode-state-plan-revision ready-restored)))
       (should (= (che-plan-mode-state-revision ready)
                  (che-plan-mode-state-revision ready-restored)))
       (should
        (che-plan-mode-check-call
         reloaded '(:name "test_write" :arguments nil)))))))

(ert-deftest che-plan-mode-tool-boundary-allows-read-and-refuses-effects ()
  "The execution boundary fails closed for writes and unknown effects."
  (che-test-with-temp-dir
   (let ((che-tool-forge--registry (make-hash-table :test 'eq))
         (session (che-plan-mode-test--session)))
     (che-plan-mode-test--register-tool 'test_read '(read))
     (che-plan-mode-test--register-tool 'test_web_read '(read outbound))
     (che-plan-mode-test--register-tool 'test_write '(write))
     (che-plan-mode-test--register-tool 'test_state '(state))
     (che-plan-mode-test--register-tool 'test_destructive '(destructive))
     (che-test-mode-mutate #'che-plan-mode-enter session)
     (should-not (che-plan-mode-check-call
                  session (che-plan-mode-test--call 'test_read)))
     (should-not (che-plan-mode-check-call
                  session (che-plan-mode-test--call 'test_web_read)))
     (dolist (id '(test_write test_state test_destructive test_unknown missing))
       (should (stringp
                (che-plan-mode-check-call
                 session (che-plan-mode-test--call id))))))))

(ert-deftest che-plan-mode-allows-only-dedicated-planning-state-tools ()
  "Known notes, Goal progress and plan artifacts are the only state writes."
  (che-test-with-temp-dir
   (let ((session (che-plan-mode-test--session)))
     (che-test-mode-mutate #'che-plan-mode-enter session)
     (dolist (name '("programming_work_note_upsert"
                     "programming_work_note_archive"
                     "programming_goal_progress"
                     "programming_goal_block"
                     "programming_goal_unblock"
                     "programming_plan_create"
                     "programming_plan_update"
                     "programming_plan_submit"))
       (should-not
        (che-plan-mode-check-call session (list :name name :arguments nil))))
     (dolist (name '("programming_goal_create"
                     "programming_goal_complete"
                     "programming_plan_transition"
                     "programming_plan_resume"
                     "programming_plan_cancel"))
       (should
        (che-plan-mode-check-call session (list :name name :arguments nil)))))))

(ert-deftest che-plan-mode-submit-requires-complete-plan-and-user-approval ()
  "A ready plan remains read-only until an explicit user approval."
  (che-test-with-temp-dir
   (let* ((session (che-plan-mode-test--session))
          (state (che-test-mode-mutate #'che-plan-mode-enter session))
          (plan (che-test-plan-mutate #'che-work-plan-create
                 session "Implement"
                 '(((id . "inspect") (title . "Inspect")
                    (acceptance . "Relevant code is identified"))
                   ((id . "change") (title . "Change")
                    (dependencies . ["inspect"])
                    (acceptance . "Focused tests pass"))))))
     (setq state
           (che-test-mode-mutate #'che-plan-mode-submit session (che-work-plan-id plan)
                                  (che-plan-mode-state-revision state)))
     (should (eq 'ready (che-plan-mode-state-status state)))
     (should (che-plan-mode-state-enabled state))
     (should (che-plan-mode-check-call
              session '(:name "programming_plan_update" :arguments nil)))
     (should-not (che-plan-mode-check-call
                  session '(:name "programming_plan_read" :arguments nil)))
     (setq state
           (che-test-mode-mutate #'che-plan-mode-approve session
                                   (che-plan-mode-state-revision state)))
     (should (eq 'approved (che-plan-mode-state-status state)))
     (should-not (che-plan-mode-state-enabled state))
     (should-not (che-plan-mode-check-call
                  session '(:name "test_write" :arguments nil))))))

(ert-deftest che-plan-mode-approval-refuses-a-changed-submitted-plan ()
  "Approval is tied to the exact submitted plan revision."
  (che-test-with-temp-dir
   (let* ((session (che-plan-mode-test--session))
          (state (che-test-mode-mutate #'che-plan-mode-enter session))
          (plan
           (che-test-plan-mutate #'che-work-plan-create
            session "Original plan"
            '(((id . "inspect") (title . "Inspect")
               (acceptance . "Relevant code is understood"))))))
     (setq state
           (che-test-mode-mutate #'che-plan-mode-submit
            session (che-work-plan-id plan)
            (che-plan-mode-state-revision state)))
     (should (= (che-plan-mode-state-plan-revision state)
                (che-work-plan-revision plan)))
     (setq plan
           (che-test-plan-mutate #'che-work-plan-update-future
            session (che-work-plan-id plan) (che-work-plan-revision plan)
            '(((id . "inspect-new") (title . "Inspect again")
               (acceptance . "New evidence is understood")))))
     (should-error
      (che-test-mode-mutate #'che-plan-mode-approve session (che-plan-mode-state-revision state))
      :type 'che-plan-mode-invalid)
     (should (che-plan-mode-active-p session))
     (should (eq (che-plan-mode-state-status
                  (che-plan-mode-current session))
                 'ready)))))

(ert-deftest che-plan-mode-rejects-invalid-plan-and-stale-transitions ()
  "Submission validates acceptance and all transitions use revisions."
  (che-test-with-temp-dir
   (let* ((che-event-observer-functions nil)
          events
          (session (che-plan-mode-test--session))
          (state (che-test-mode-mutate #'che-plan-mode-enter session))
          (plan (che-test-plan-mutate #'che-work-plan-create
                 session "Incomplete"
                 '(((id . "step") (title . "Step"))))))
     (che-event-add-observer
      (lambda (event) (push (che-event-type event) events)))
     (should-error
      (che-test-mode-mutate #'che-plan-mode-submit session (che-work-plan-id plan) 1)
      :type 'che-plan-mode-invalid)
     (should-error (che-test-mode-mutate #'che-plan-mode-cancel session 0)
                   :type 'che-plan-mode-stale-revision)
     (should (memq 'plan-mode-conflicted events))
     (should (che-plan-mode-state-enabled state)))))

(ert-deftest che-plan-mode-rejection-feedback-returns-to-research ()
  "User rejection keeps the boundary active and records bounded feedback."
  (che-test-with-temp-dir
   (let* ((session (che-plan-mode-test--session))
          (state (che-test-mode-mutate #'che-plan-mode-enter session))
          (plan (che-test-plan-mutate #'che-work-plan-create
                 session "Proposal"
                 '(((id . "step") (title . "Step")
                    (acceptance . "Evidence is recorded"))))))
     (setq state (che-test-mode-mutate #'che-plan-mode-submit session (che-work-plan-id plan) 1))
     (setq state (che-test-mode-mutate #'che-plan-mode-reject session 2 "Add a rollback step"))
     (should (che-plan-mode-state-enabled state))
     (should (eq 'researching (che-plan-mode-state-status state)))
     (should (equal "Add a rollback step"
                    (che-plan-mode-state-feedback state))))))

(provide 'test-che-plan-mode)
;;; test-che-plan-mode.el ends here
