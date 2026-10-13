;;; test-che-goal-storage.el --- Owned Goal publication regressions -*- lexical-binding: t -*-
(require 'ert)
(require 'test-helper)
(require 'che-goal)

(ert-deftest che-goal-storage-attention-waits-for-owned-commit ()
  "Failure attention cannot mutate live Goal authority before journal ACK."
  (che-test-with-temp-dir
   (let* ((che-session-auto-save t)
          (che-event-observer-functions nil)
          (session (che-goal-test--session))
          (goal (che-goal-test--create session))
          (initial (che-session-save-async session))
          events)
     (che-test-store-wait (lambda () (che-session-store-handle-done-p initial)))
     (should (che-session-store-handle-committed-p initial))
     (che-event-add-observer
      (lambda (event)
        (when (eq (che-event-type event) 'goal-continuation-budget-exhausted)
          (push event events))))
     (let ((handle (che-goal-mark-needs-attention session "Owned stream recovery exhausted")))
       (should (che-session-store-handle-p handle))
       (should-not events)
       (should (= (che-goal-revision goal)
                  (che-goal-revision (che-goal-current session))))
       (che-test-store-wait (lambda () (che-session-store-handle-done-p handle)))
       (should (che-session-store-handle-committed-p handle))
       (che-test-store-wait (lambda () events))
       (should (= 1 (length events)))
       (should (= 2 (che-goal-revision (che-goal-current session))))
       (should (equal "Owned stream recovery exhausted"
                      (che-goal--get (che-goal-metadata (che-goal-current session))
                                     'needsAttention))))
     (che-test-store-close (che-session-storage session))
     (let ((loaded (che-session-load (che-session-id session))))
       (should loaded)
       (should (= 2 (che-goal-revision (che-goal-current loaded))))))))

(ert-deftest che-goal-storage-queued-head-noop-and-revision-check ()
  "Queued attention is deduplicated and later progress checks its owned revision."
  (che-test-with-temp-dir
   (let* ((session (che-goal-test--session))
          (goal (che-goal-test--create session))
          (handle (che-goal-mark-needs-attention session "Retry exhausted")))
     (should (= 1 (che-goal-revision (che-goal-current session))))
     (should-not (che-goal-mark-needs-attention session "Retry exhausted"))
     (should-error (che-goal-progress session (che-goal-id goal) 1 :message "stale")
                   :type 'che-goal-stale-revision)
     (let ((next (che-goal-progress session (che-goal-id goal) 2 :message "Explicit resumed work")))
       (che-goal-test--wait next)
       (should (che-session-store-handle-committed-p handle))
       (should (= 3 (che-goal-revision (che-goal-current session))))))))

(ert-deftest che-goal-storage-native-tool-ack-failure-and-cancel ()
  "Registered Goal tools publish only on ACK and preserve state on failure/cancel."
  (che-test-with-temp-dir
   (dolist (outcome '(success failure cancel))
     (che-test-store-isolated
      (let* ((che-tool-forge--registry (make-hash-table :test 'eq))
             (marker (expand-file-name "fail-goal" temp-dir))
             (che-session-writer--worker-file
              (che-test-writer-wrapper
               temp-dir `(advice-add 'write-region :before
                                    (lambda (&rest _args)
                                      (when (file-exists-p ,marker) (error "owned Goal refusal"))))))
             (session (che-goal-test--session))
             (goal (che-goal-test--create session))
             (store (che-session-storage session))
             (execution (copy-che-session session))
             (che-tool-caller-current-state-session session)
             (che-tool-caller-current-session execution)
             result failure)
        (che-capability-register-tools)
        (when (eq outcome 'failure) (with-temp-file marker (insert "fail")))
        (let ((cancel
               (funcall (che-forged-tool-async-function (che-tool-forge-get 'programming_goal_progress))
                        (list (che-goal-id goal) 1 "Native checkpoint")
                        (lambda (value) (setq result value))
                        (lambda (reason) (setq failure reason)))))
          (should (functionp cancel))
          (should-not result)
          (should (= 1 (che-goal-revision (che-goal-current session))))
          (pcase outcome
            ('success
             (che-test-store-wait (lambda () result))
             (should-not failure)
             (should (= 2 (alist-get 'revision result)))
             (should (equal "Native checkpoint" (che-goal-current-checkpoint (che-goal-current session)))))
            ('failure
             (che-test-store-wait (lambda () failure))
             (should-not result)
             (should (= 1 (che-goal-revision (che-goal-current session)))))
            ('cancel
             (funcall cancel)
             (should-not result)
             (should-not failure)
             (should (= 1 (che-goal-revision (che-goal-current session)))))))
        (che-test-store-close store)
        (unless (eq outcome 'success)
          (should-not result)
          (should (= 1 (che-goal-revision (che-goal-current session)))))
        (when (eq outcome 'cancel) (should-not failure))
        (when (file-exists-p marker) (delete-file marker)))))))

(ert-deftest che-goal-storage-frozen-attention-preserves-terminal-ui-cleanup ()
  "Failed Goal attention admission reports refusal and still drains UI sends."
  (che-test-with-temp-dir
   (let* ((session (che-goal-test--session))
          (goal (che-goal-test--create session))
          (store (che-session-storage session))
          (buffer (generate-new-buffer " *goal-frozen-ui*"))
          (run (che-agent--run-create :session session :execution-session session))
          reports (drained 0))
     (unwind-protect
         (progn
           (che-session-store--freeze store "owned Goal fixture refusal")
           (with-current-buffer buffer (setq-local che--current-session session))
           (cl-letf (((symbol-function 'che-ui--finalize-response) #'ignore)
                     ((symbol-function 'che-ui--terminal-run-marker) #'ignore)
                     ((symbol-function 'che-ui--redraw-conversation) #'ignore)
                     ((symbol-function 'che-ui--performance-report) #'ignore)
                     ((symbol-function 'che-ui--start-successor-incorporations) #'ignore)
                     ((symbol-function 'che-ui--drain-queued-sends) (lambda () (cl-incf drained)))
                     ((symbol-function 'che-ui--insert-system-message) (lambda (text) (push text reports)))
                     ((symbol-function 'che-ui--render-error) #'ignore))
             (funcall (che-ui--make-agent-event-handler session buffer nil "Goal failure" 'kimi-code "k3-256k")
                      (list :type 'agent-end :run run :status 'error :reason "stream exhausted" :content "")))
           (should (= 1 drained))
           (should (seq-some (lambda (text) (string-match-p "Goal change failed" text)) reports))
           (should (= (che-goal-revision goal) (che-goal-revision (che-goal-current session)))))
       (kill-buffer buffer)))))

(ert-deftest che-goal-storage-task-start-awaits-link-before-model ()
  "Tracked admission dispatches only after its Goal link and Run are committed."
  (che-test-with-temp-dir
   (let* ((session (che-goal-test--session))
          (goal (che-goal-test--create session))
          (calls (list nil)) run observed)
     (cl-letf (((symbol-function 'che-llm-request-async)
                (let ((transport (che-agent-test--stub-transport '((:content "done")) calls)))
                  (lambda (&rest arguments)
                    (setq observed (che-session-metadata-get session 'activeTaskId))
                    (should observed)
                    (should (member observed (che-goal-task-ids (che-goal-current session))))
                    (apply transport arguments)))))
       (setq run (che-agent-start
                  (list :provider 'kimi-code :model "k3-256k" :session session :track-task t
                        :messages (list (che-agent-test--user-message)) :max-steps 1)))
       (che-test-store-wait (lambda () (che-agent-run-state-done run)))
       (should (eq 'completed (che-agent-run-state-status run)))
       (should (equal observed (che-agent-run-state-task-id run)))
       (should (= 2 (che-goal-revision (che-goal-current session))))
       (should (equal (che-goal-id goal) (che-goal-id (che-goal-current session))))))))


(ert-deftest che-goal-followup-budget-counts-natural-stops-only ()
  "Tool turns and parse recovery leave the next natural-stop allowance intact."
  (che-test-with-temp-dir
   (let* ((session (che-goal-test--session))
          (goal (che-goal-test--create session))
          (che-goal-max-continuations-per-run 1)
          (followup (che-ui--goal-followup-function session)))
     (dotimes (_ 8)
       (should-not (funcall followup '(:tool-calls ((:id "read" :name "read")))))
       (should-not (funcall followup '(:parse-error "invalid response"))))
     (should (= (che-goal-revision goal) (che-goal-revision (che-goal-current session))))
     (should (string-match-p "selected Goal remains active" (funcall followup '(:content "unfinished"))))
     (should-not (funcall followup '(:content "still unfinished")))
     (che-test-store-wait (lambda () (> (che-goal-revision (che-goal-current session)) 1)))
     (should (eq 'active (che-goal-status (che-goal-current session))))
     (should (che-goal--get (che-goal-metadata (che-goal-current session)) 'needsAttention)))))

(ert-deftest che-goal-followup-native-tools-preserve-later-continuation ()
  "Actual tools consume no Goal slot; unfinished prose continues in the same Run."
  (che-test-with-temp-dir
   (let* ((session (che-goal-test--session))
          (_goal (che-goal-test--create session))
          (che-goal-max-continuations-per-run 1)
          (che-tool-forge--registry (make-hash-table :test 'eq))
          (calls (list nil)) run)
     (che-capability-register-tools)
     (che-test-register-tool
      (make-che-forged-tool :id 'goal-budget-read :name "Goal Budget Read"
                           :language 'elisp :effects '(read) :is-active t
                           :async-function (lambda (_argv success _error)
                                             (funcall success "observed") #'ignore)))
     (cl-letf (((symbol-function 'che-llm-request-async)
                (che-agent-test--stub-transport
                 '((:content "" :tool-calls ((:id "read-1" :name "goal-budget-read" :arguments nil)))
                   (:content "" :tool-calls ((:id "read-2" :name "goal-budget-read" :arguments nil)))
                   (:content "unfinished checkpoint")
                   (:content "next checkpoint")) calls)))
       (setq run
             (che-agent-start
              (list :provider 'kimi-code :model "k3-256k" :session session
                    :messages (list (che-agent-test--user-message))
                    :disabled-tools (seq-remove (lambda (id) (memq id '(goal-budget-read programming_goal_progress)))
                                                (mapcar #'che-forged-tool-id (che-tool-forge-list)))
                    :followup-fn (che-ui--goal-followup-function session))))
       (che-test-store-wait (lambda () (che-agent-run-state-done run)))
       (should (= 4 (length (car calls))))
       (should (eq 'completed (che-agent-run-state-status run)))
       (should (seq-some
                (lambda (m) (string-match-p "selected Goal remains active" (or (che-message-content m) "")))
                (nth 3 (car calls))))
       (should (eq 'active (che-goal-status (che-goal-current session))))))))

(provide 'test-che-goal-storage)
