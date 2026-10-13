;;; test-che-work-plan-advance.el --- Atomic Plan advancement -*- lexical-binding: t; -*-

(require 'ert)
(require 'test-helper)
(require 'che-work-plan)

(ert-deftest che-work-plan-advance-publishes-one-ready-successor ()
  "Completion and earliest ready activation share one persisted revision."
  (che-test-with-temp-dir
   (let* ((che-session-auto-save t)
          (session (che-work-plan-test--session))
          (che-work-plan-evidence-resolver-functions
           (list (lambda (_session _task id) (equal id "test:passed"))))
          (plan (che-test-plan-mutate #'che-work-plan-create
                 session "Ready DAG"
                 '(((id . "later") (title . "Later")
                    (dependencies . ["first" "middle"]))
                   ((id . "first") (title . "First"))
                   ((id . "independent") (title . "Independent"))
                   ((id . "middle") (title . "Middle")
                    (dependencies . ["first"])))))
          events publications)
     (setq plan (che-test-plan-mutate #'che-work-plan-start-first-ready
                 session (che-work-plan-id plan) 1))
     (let ((prior plan)
           (replace (symbol-function 'che-work-plan--replace))
           (emit (symbol-function 'che-event-emit)))
       (cl-letf (((symbol-function 'che-work-plan--replace)
                  (lambda (owner candidate)
                    (push (che-work-plan-revision candidate) publications)
                    (funcall replace owner candidate)))
                 ((symbol-function 'che-event-emit)
                  (lambda (type &rest arguments)
                    (if (eq 'work-plan (plist-get arguments :source))
                        (let ((payload (plist-get arguments :payload)))
                          (push (list type (alist-get 'revision payload)
                                      (alist-get 'itemId payload)
                                      (che-work-plan-item-status
                                       (che-work-plan--item
                                        (che-work-plan-current session) "independent")))
                                events))
                      (apply emit type arguments)))))
         (setq plan (che-test-plan-mutate #'che-work-plan-transition-item
                     session (che-work-plan-id plan) 2 "first" 'completed
                     :evidence '("test:passed"))))
       (should (eq 'in-progress
                   (che-work-plan-item-status
                    (che-work-plan--item prior "first")))))
     (should (equal '(3) publications))
     (should (equal '((plan-item-completed 3 "first" in-progress)
                      (plan-item-started 3 "independent" in-progress))
                    (nreverse events)))
     (should (eq 'pending (che-work-plan-item-status
                          (che-work-plan--item plan "later"))))
     (should (eq 'pending (che-work-plan-item-status
                          (che-work-plan--item plan "middle"))))
     (let ((loaded (che-work-plan-current
                    (che-session-load (che-session-id session)))))
       (should (= 3 (che-work-plan-revision loaded)))
       (should (equal '("test:passed")
                      (che-work-plan-item-evidence
                       (che-work-plan--item loaded "first"))))
       (should (eq 'in-progress (che-work-plan-item-status
                                (che-work-plan--item loaded "independent"))))))))

(ert-deftest che-work-plan-advance-refuses-unproven-and-stale-completion ()
  "Neither invalid evidence nor stale authority can activate a successor."
  (che-test-with-temp-dir
   (let* ((session (che-work-plan-test--session))
          (che-work-plan-evidence-resolver-functions
           (list (lambda (_session _task id) (equal id "test:passed"))))
          (plan (che-test-plan-mutate #'che-work-plan-create session "Authority"
                                      (che-work-plan-test--items))))
     (setq plan (che-test-plan-mutate #'che-work-plan-start-first-ready
                 session (che-work-plan-id plan) 1))
     (let ((before (che-work-plan-to-alist plan)))
       (should-error
        (che-test-plan-mutate #'che-work-plan-transition-item
         session (che-work-plan-id plan) 2 "inspect" 'completed
         :evidence '("unknown:evidence")) :type 'che-work-plan-invalid)
       (should-error
        (che-test-plan-mutate #'che-work-plan-transition-item
         session (che-work-plan-id plan) 1 "inspect" 'completed
         :evidence '("test:passed")) :type 'che-work-plan-stale-revision)
       (should (equal before
                      (che-work-plan-to-alist (che-work-plan-current session))))))))

(ert-deftest che-work-plan-advance-final-completion-has-no-successor ()
  "Terminal Plan completion retains its evidence and emits no activation."
  (che-test-with-temp-dir
   (let* ((session (che-work-plan-test--session))
          (che-work-plan-evidence-resolver-functions
           (list (lambda (_session _task id) (equal id "test:passed"))))
          (plan (che-test-plan-mutate #'che-work-plan-create session "Last"
                                      '(((id . "last") (title . "Last")))))
          (emit (symbol-function 'che-event-emit))
          events)
     (setq plan (che-test-plan-mutate #'che-work-plan-start-first-ready
                 session (che-work-plan-id plan) 1))
     (cl-letf (((symbol-function 'che-event-emit)
                (lambda (type &rest arguments)
                  (if (eq 'work-plan (plist-get arguments :source))
                      (push type events)
                    (apply emit type arguments)))))
       (setq plan (che-test-plan-mutate #'che-work-plan-transition-item
                   session (che-work-plan-id plan) 2 "last" 'completed
                   :evidence '("test:passed"))))
     (should (eq 'completed (che-work-plan-status plan)))
     (should (= 3 (che-work-plan-revision plan)))
     (should (equal '(plan-item-completed plan-completed) (nreverse events))))))

(ert-deftest che-work-plan-advance-does-not-resume-a-blocked-plan ()
  "Completing an active item cannot bypass another item's explicit blocker."
  (che-test-with-temp-dir
   (let* ((session (che-work-plan-test--session))
          (che-work-plan-evidence-resolver-functions
           (list (lambda (_session _task id) (equal id "test:passed"))))
          (plan (che-test-plan-mutate #'che-work-plan-create
                 session "Blocked"
                 '(((id . "first") (title . "First"))
                   ((id . "blocked") (title . "Blocked"))
                   ((id . "ready") (title . "Ready"))))))
     (setq plan (che-test-plan-mutate #'che-work-plan-start-first-ready
                 session (che-work-plan-id plan) 1))
     (setq plan (che-test-plan-mutate #'che-work-plan-transition-item
                 session (che-work-plan-id plan) 2 "blocked" 'blocked
                 :blocker-reason "requires authorization"))
     (setq plan (che-test-plan-mutate #'che-work-plan-transition-item
                 session (che-work-plan-id plan) 3 "first" 'completed
                 :evidence '("test:passed")))
     (should (eq 'blocked (che-work-plan-status plan)))
     (should (eq 'pending (che-work-plan-item-status
                          (che-work-plan--item plan "ready"))))
     (should (equal "requires authorization"
                    (che-work-plan-item-blocker-reason
                     (che-work-plan--item plan "blocked")))))))

(ert-deftest che-work-plan-advance-closes-a-real-agent-in-three-transitions ()
  "Three known item acceptances close through real tools and snapshot refresh."
  (che-test-with-temp-dir
   (let* ((che-tool-forge--registry (make-hash-table :test 'eq))
          (che-approval-required-effects nil)
          (session (che-session-create "Advance loop" 'kimi-code))
          (che-work-plan-evidence-resolver-functions
           (list (lambda (owner _task id)
                   (and (eq owner session) (equal id "test:passed")))))
          (requests 0)
          run events)
     (che-session-metadata-set session 'code-enabled t)
     (che-capability-register-tools)
     (let ((plan (che-test-plan-mutate #'che-work-plan-create
                  session "Close proven work"
                  (che-work-plan-test--items t))))
       (che-test-plan-mutate #'che-work-plan-start-first-ready session (che-work-plan-id plan) 1))
     (cl-letf (((symbol-function 'che-llm-request-async)
                (lambda (_provider _messages callback &optional _options _error-callback)
                  (cl-incf requests)
                  (let* ((plan (che-work-plan-current session))
                         (item (che-work-plan--in-progress-item plan)))
                    (funcall
                     callback
                     (if item
                         (list :content "" :tool-calls
                               (list
                                (list :id (format "close-%d" requests)
                                      :name "programming_plan_transition"
                                      :arguments
                                      `(("plan_id" . ,(che-work-plan-id plan))
                                        ("revision" . ,(che-work-plan-revision plan))
                                        ("item_id" . ,(che-work-plan-item-id item))
                                        ("status" . "completed")
                                        ("evidence" . ["test:passed"])))))
                       (list :content "done")))))))
       (unwind-protect
           (progn
             (setq run
                   (che-agent-start
                    (list :provider 'kimi-code :session session
                          :messages (list (che-agent-test--user-message))
                          :project-root temp-dir :max-steps 6
                          :disabled-tools
                          (mapcar #'che-forged-tool-id
                                  (seq-remove
                                   (lambda (tool)
                                     (eq 'programming_plan_transition
                                         (che-forged-tool-id tool)))
                                   (che-tool-forge-list)))
                          :on-event (lambda (event)
                                      (push (plist-get event :type) events)))))
             (condition-case failure
                 (che-test-store-wait (lambda () (che-agent-run-state-done run)))
               (ert-test-failed
                (message "Plan closure status=%S reason=%S requests=%S phase=%S events=%S"
                         (che-agent-run-state-status run)
                         (che-agent-run-state-reason run) requests
                         (che-agent-run-state-phase run) (seq-take events 12))
                (signal (car failure) (cdr failure))))
             (ert-info ((format "status=%S reason=%S results=%S"
                                (che-agent-run-state-status run)
                                (che-agent-run-state-reason run)
                                (che-agent-run-state-tool-results run)))
               (should (= 4 requests)))
             (should (eq 'completed (che-agent-run-state-status run)))
             (should (eq 'completed
                         (che-work-plan-status (che-work-plan-current session))))
             (should (= 5 (che-work-plan-revision
                           (che-work-plan-current session))))
             (should (= 3 (length (che-agent-run-state-tool-results run)))))
         (when (and run (not (che-agent-run-state-done run)))
           (che-agent-cancel run)))))))

(provide 'test-che-work-plan-advance)
