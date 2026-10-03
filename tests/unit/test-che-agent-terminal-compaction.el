;;; test-che-agent-terminal-compaction.el --- Optional work at termination -*- lexical-binding: t; -*-
(require 'ert)
(require 'cl-lib)
(require 'che-agent)

(ert-deftest che-agent-terminal-failures-settle-without-optional-compaction ()
  "Terminal failures cannot request summaries before delivering their outcome."
  (dolist (status '(error stopped cancelled))
    (let* ((summaries 0) (ends 0) result
           (run (che-agent--run-create
                 :run-id "terminal-fixture" :status 'running :turn-open t
                 :on-event (lambda (event)
                             (when (eq (plist-get event :type) 'agent-end)
                               (cl-incf ends) (setq result event))))))
      (cl-letf (((symbol-function 'che-agent--maybe-auto-compact)
                 (lambda (_) (cl-incf summaries))))
        (che-agent--finish run status "(error http 402)")
        (che-agent--finish run status "duplicate"))
      (should (= 0 summaries)) (should (= 1 ends))
      (should (che-agent-run-state-done run))
      (should (eq status (plist-get result :status)))
      (should (equal "(error http 402)" (plist-get result :reason))))))

(ert-deftest che-agent-terminal-completion-retains-existing-compaction ()
  "Successful completion preserves its existing optional summary contract."
  (let ((summaries 0) (ends 0))
    (let ((run (che-agent--run-create
                :run-id "completed-fixture" :status 'running
                :on-event (lambda (event)
                            (when (eq (plist-get event :type) 'agent-end) (cl-incf ends))))))
      (cl-letf (((symbol-function 'che-agent--maybe-auto-compact)
                 (lambda (_) (cl-incf summaries))))
        (che-agent--finish run 'completed nil)
        (che-agent--finish run 'completed nil))
      (should (= 1 summaries)) (should (= 1 ends)))))

(provide 'test-che-agent-terminal-compaction)
