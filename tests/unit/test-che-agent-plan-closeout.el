;;; test-che-agent-plan-closeout.el --- Task-wide Plan closure -*- lexical-binding: t; -*-

(require 'ert)
(require 'test-helper)
(require 'che-agent)

(defmacro che-agent-plan-closeout-test--isolated (&rest body)
  "Run BODY with owned Session and Task persistence."
  `(che-test-with-temp-dir
    (let* ((che-task-directory (expand-file-name "tasks/" temp-dir))
           (che-task--registry (make-hash-table :test 'equal))
           (che-task--loaded-p nil)
           (che-work-plan-evidence-resolver-functions
            (list (lambda (_session _task id) (equal id "test:proof"))))
           (session (che-session-create "Plan closure" 'kimi-code)))
      ,@body)))

(defun che-agent-plan-closeout-test--plan (session &optional task-id terminal)
  "Create a real Plan in SESSION for TASK-ID, completing it when TERMINAL."
  (let ((plan (che-test-plan-mutate #'che-work-plan-create
               session "Verify work" '(((id . "verify") (title . "Verify")))
               :task-id task-id)))
    (when terminal
      (setq plan (che-test-plan-mutate #'che-work-plan-start-first-ready
                  session (che-work-plan-id plan) (che-work-plan-revision plan)))
      (setq plan (che-test-plan-mutate #'che-work-plan-transition-item
                  session (che-work-plan-id plan) (che-work-plan-revision plan)
                  "verify" 'completed :evidence '("test:proof"))))
    plan))

(defun che-agent-plan-closeout-test--task (session)
  "Create a native tracked Task capturing SESSION's admitted Plan."
  (che-agent--create-task
   (list :session session :provider 'kimi-code
         :task-id "scoped-task" :run-id "scoped-run")))

(ert-deftest che-agent-plan-closeout-new-owned-plan-blocks-old-completion ()
  "An older completed admission Plan cannot close newer owned work."
  (che-agent-plan-closeout-test--isolated
   (let* ((old (che-agent-plan-closeout-test--plan session nil t))
          (task (che-agent-plan-closeout-test--task session))
          (new (che-agent-plan-closeout-test--plan session (che-task-id task))))
     (should (eq 'partial
                 (che-agent--finish-task
                  task '(:status completed :content "done") session)))
     (let ((condition (che-closeout--condition (che-agent--closeout task)
                                              "plan-terminal")))
       (should (eq 'failed (che-closeout-condition-status condition)))
       (should (string-match-p (regexp-quote (che-work-plan-id new))
                               (che-closeout-condition-error condition))))
     (should (equal (che-work-plan-id old)
                    (che-closeout-plan-id (che-agent--closeout task)))))))

(ert-deftest che-agent-plan-closeout-completed-set-records-every-plan ()
  "Successful closure proves both the admission and later owned Plan."
  (che-agent-plan-closeout-test--isolated
   (let* ((old (che-agent-plan-closeout-test--plan session nil t))
          (task (che-agent-plan-closeout-test--task session))
          (new (che-agent-plan-closeout-test--plan session (che-task-id task) t)))
     (should (eq 'completed
                 (che-agent--finish-task
                  task '(:status completed :content "done") session)))
     (let* ((condition (che-closeout--condition (che-agent--closeout task)
                                               "plan-terminal"))
            (evidence (che-closeout-condition-evidence-id condition))
            (summary (che-closeout-condition-summary condition)))
       (should (string-prefix-p "work-plan-set:" evidence))
       (should (che-closeout--valid-evidence-id-p evidence))
       (dolist (plan (list old new))
         (should (string-match-p
                  (regexp-quote (format "%s:%d" (che-work-plan-id plan)
                                       (che-work-plan-revision plan)))
                  summary))))
     (should (equal (che-work-plan-id old)
                    (che-agent--task-metadata-id task 'planId)))
     (let* ((before (che-agent--closeout task))
            (after (che-closeout-get (che-session-id session)
                                    (che-closeout-id before))))
       (should (equal (che-closeout-to-alist before)
                      (che-closeout-to-alist after)))))))

(ert-deftest che-agent-plan-closeout-foreign-current-plan-does-not-block ()
  "Selecting another Task's Plan does not borrow or block its work."
  (che-agent-plan-closeout-test--isolated
   (let* ((old (che-agent-plan-closeout-test--plan session nil t))
          (task (che-agent-plan-closeout-test--task session))
          (foreign (che-agent-plan-closeout-test--plan session "other-task")))
     (should (eq 'completed
                 (che-agent--finish-task
                  task '(:status completed :content "done") session)))
     (should (eq 'active (che-work-plan-status
                         (che-work-plan-find session (che-work-plan-id foreign)))))
     (should (equal (che-work-plan-id old)
                    (che-closeout-plan-id (che-agent--closeout task)))))))

(ert-deftest che-agent-plan-closeout-nonselected-owned-plan-still-blocks ()
  "An owned blocker cannot disappear by selecting a foreign Plan."
  (che-agent-plan-closeout-test--isolated
   (let* ((_old (che-agent-plan-closeout-test--plan session nil t))
          (task (che-agent-plan-closeout-test--task session))
          (owned (che-agent-plan-closeout-test--plan session (che-task-id task))))
     (setq owned (che-test-plan-mutate #'che-work-plan-start-first-ready
                  session (che-work-plan-id owned) (che-work-plan-revision owned)))
     (setq owned (che-test-plan-mutate #'che-work-plan-transition-item
                  session (che-work-plan-id owned) (che-work-plan-revision owned)
                  "verify" 'blocked :blocker-reason "needs evidence"))
     (che-agent-plan-closeout-test--plan session "other-task")
     (should (eq 'partial
                 (che-agent--finish-task
                  task '(:status completed :content "done") session)))
     (should (string-match-p
              (regexp-quote (che-work-plan-id owned))
              (che-closeout-condition-error
               (che-closeout--condition (che-agent--closeout task)
                                        "plan-terminal")))))))

(ert-deftest che-agent-plan-closeout-cancelled-plan-is-not-success ()
  "Cancellation satisfies a Plan only for a cancellation outcome."
  (dolist (outcome '(completed cancelled))
    (che-agent-plan-closeout-test--isolated
     (let* ((_old (che-agent-plan-closeout-test--plan session nil t))
            (task (che-agent-plan-closeout-test--task session))
            (new (che-agent-plan-closeout-test--plan session (che-task-id task))))
       (che-test-plan-mutate #'che-work-plan-cancel session (che-work-plan-id new)
                             (che-work-plan-revision new))
       (che-agent--record-plan-closeout task session outcome)
       (should (eq (if (eq outcome 'cancelled) 'satisfied 'failed)
                   (che-closeout-condition-status
                    (che-closeout--condition (che-agent--closeout task)
                                             "plan-terminal"))))))))

(ert-deftest che-agent-plan-closeout-no-plan-keeps-normal-completion ()
  "A Task with no applicable Plan may still complete normally."
  (che-agent-plan-closeout-test--isolated
   (let ((task (che-agent-plan-closeout-test--task session)))
     (should (eq 'completed
                 (che-agent--finish-task
                  task '(:status completed :content "done") session))))))

(ert-deftest che-agent-plan-closeout-unassigned-current-plan-keeps-barrier ()
  "A newer unassigned current Plan does not bypass the admission barrier."
  (che-agent-plan-closeout-test--isolated
   (let* ((_old (che-agent-plan-closeout-test--plan session nil t))
          (task (che-agent-plan-closeout-test--task session))
          (new (che-agent-plan-closeout-test--plan session)))
     (should-not (che-work-plan-task-id new))
     (should (eq 'partial
                 (che-agent--finish-task
                  task '(:status completed :content "done") session))))))

(ert-deftest che-agent-plan-closeout-budget-projects-current-plan-before-withdrawal ()
  "Real request preparation warns before tools vanish without changing state."
  (che-agent-plan-closeout-test--isolated
   (let* ((plan (che-agent-plan-closeout-test--plan session "scoped-task"))
          (che-agent-budget-disclosure 'never)
          (run (che-agent--run-create
                :provider 'kimi-code :model "kimi-for-coding"
                :session session :execution-session session
                :task-id "scoped-task" :step 22 :max-steps 24
                :progress-state (che-agent-progress-state-create)
                :messages (list (make-che-message
                                 :id "user" :role :user :content "Verify"
                                 :timestamp (current-time)))))
          (before (che-work-plan-to-alist plan))
          (messages (che-agent--request-messages run))
          (note (seq-find
                 (lambda (message)
                   (string-match-p "\\[work plan budget\\]"
                                   (che-message-content message))) messages)))
     (should note)
     (should (string-match-p (regexp-quote (che-work-plan-id plan))
                             (che-message-content note)))
     (should (string-match-p "revision 1" (che-message-content note)))
     (should (string-match-p "known Evidence IDs" (che-message-content note)))
     (should-not (memq note (che-agent-run-state-messages run)))
     (should (equal before (che-work-plan-to-alist
                            (che-work-plan-current session))))
     (should (= 0 (che-agent-run-state-work-plan-finalization-attempts run)))
     (should (= 24 (che-agent-run-state-max-steps run))))))

(ert-deftest che-agent-plan-closeout-budget-preserves-scope-and-terminal-barriers ()
  "Only owned active work in remaining tool turns receives the reminder."
  (che-agent-plan-closeout-test--isolated
   (let* ((plan (che-agent-plan-closeout-test--plan session "scoped-task"))
          (run (che-agent--run-create
                :session session :task-id "scoped-task" :step 21 :max-steps 24)))
     (should-not (che-agent--work-plan-budget-reminder run))
     (setf (che-agent-run-state-step run) 23)
     (should (che-agent--work-plan-budget-reminder run))
     (setf (che-agent-run-state-step run) 24)
     (should-not (che-agent--work-plan-budget-reminder run))
     (setf (che-agent-run-state-step run) 23
           (che-agent-run-state-max-steps run) 'unlimited)
     (should-not (che-agent--work-plan-budget-reminder run))
     (setf (che-agent-run-state-max-steps run) 24
           (che-agent-run-state-task-id run) "foreign-task")
     (should-not (che-agent--work-plan-budget-reminder run))
     (setf (che-agent-run-state-task-id run) "scoped-task")
     (che-test-plan-mutate #'che-work-plan-cancel session (che-work-plan-id plan)
                           (che-work-plan-revision plan))
     (should-not (che-agent--work-plan-budget-reminder run)))))

(provide 'test-che-agent-plan-closeout)
;;; test-che-agent-plan-closeout.el ends here
