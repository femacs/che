;;; test-che-agent-terminal-compaction.el --- No model work after termination -*- lexical-binding: t -*-
(require 'ert)
(require 'cl-lib)
(require 'che-agent)

(ert-deftest che-agent-terminal-outcomes-settle-without-unowned-model-work ()
  "Every terminal outcome publishes once without spending on a future request."
  (dolist (status '(completed error stopped cancelled))
    (let* ((che-context-auto-compact t)
           (requests 0) (ends 0) result
           (run (che-agent--run-create
                 :run-id "terminal-fixture" :status 'running :turn-open t
                 :on-event (lambda (event)
                             (when (eq (plist-get event :type) 'agent-end)
                               (cl-incf ends) (setq result event))))))
      (cl-letf (((symbol-function 'che-context-compact-session-with-llm)
                 (lambda (&rest _) (cl-incf requests)))
                ((symbol-function 'che-model-request-events)
                 (lambda (&rest _) (cl-incf requests)))
                ((symbol-function 'che-context-budget-state)
                 (lambda (&rest _) (ert-fail "Terminal work measured future input budget"))))
        (che-agent--finish run status "terminal reason")
        (che-agent--finish run status "duplicate"))
      (should (= 0 requests)) (should (= 1 ends))
      (should (che-agent-run-state-done run))
      (should (eq 'finished (che-agent-run-state-phase run)))
      (should (eq status (plist-get result :status)))
      (should (equal "terminal reason" (plist-get result :reason))))))

(ert-deftest che-agent-terminal-session-completion-does-not-budget-future-summary ()
  "After acknowledged completion even an over-budget Session stays idle."
  (let* ((che-context-auto-compact t)
         (session (make-che-session :id "terminal-session"))
         (run (che-agent--run-create
               :run-id "terminal-session-run" :session session :status 'closing
               :messages (list (make-che-message :id "last" :role :user :content "work"))))
         (budget-reads 0) (requests 0))
    (cl-letf (((symbol-function 'che-agent--options-for-turn) (lambda (_) nil))
              ((symbol-function 'che-context-budget--measure-tools) (lambda () 0))
              ((symbol-function 'che-context-budget-compaction-limit) (lambda (&rest _) 700))
              ((symbol-function 'che-context-budget-state)
               (lambda (&rest _) (cl-incf budget-reads) '(:should-compact t)))
              ((symbol-function 'che-context-compact-session-with-llm)
               (lambda (&rest _) (cl-incf requests)))
              ((symbol-function 'che-run-intervention-unregister-runtime) #'ignore)
              ((symbol-function 'che-agent--clear-overflow-recovery) #'ignore))
      (che-agent--publish-finish run 'completed nil)
      (che-agent--publish-finish run 'completed nil))
    (should (che-agent-run-state-done run))
    (should (eq 'completed (che-agent-run-state-status run)))
    (should (= 0 budget-reads))
    (should (= 0 requests))))

(provide 'test-che-agent-terminal-compaction)
