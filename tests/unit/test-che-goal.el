;;; test-che-goal.el --- Tests for durable cross-turn goals -*- lexical-binding: t -*-

(require 'ert)
(require 'cl-lib)
(require 'test-helper)
(require 'che-context)
(require 'che-goal)

(defun che-goal-test--session ()
  "Return one Goal test session."
  (let ((session (che-session-create "Goal" 'kimi)))
    (che-session-metadata-set session 'working-directory
                               temporary-file-directory)
    session))

(defun che-goal-test--criteria ()
  "Return two structured success criteria."
  '(((id . "implementation") (title . "Implementation is complete"))
    ((id . "verification") (title . "Canonical tests pass"))))

(defun che-goal-test--create (session)
  "Create a standard Goal in SESSION."
  (che-goal-create
   session "Finish the durable Goal mode" (che-goal-test--criteria)
   "All required criteria have known verification evidence"
   :constraints '("Preserve existing behavior")
   :non-goals '("Do not publish a release")
   :sources '("user-request")
   :project-root temporary-file-directory))

(ert-deftest che-goal-contract-persists-and-reloads ()
  "Goal identity and completion contract survive a session reload."
  (che-test-with-temp-dir
   (let* ((che-session-auto-save t)
          (session (che-goal-test--session))
          (goal (che-goal-test--create session))
          (loaded (che-session-load (che-session-id session)))
          (restored (che-goal-current loaded)))
     (should (equal (che-goal-id goal) (che-goal-id restored)))
     (should (= 1 (che-goal-revision restored)))
     (should (eq 'active (che-goal-status restored)))
     (should (equal (che-goal-stopping-condition goal)
                    (che-goal-stopping-condition restored)))
     (should (= 2 (length (che-goal-success-criteria restored))))
     (should (equal '("Preserve existing behavior")
                    (che-goal-constraints restored))))))

(ert-deftest che-goal-updates-append-state-without-rewriting-history ()
  "Goal creation and progress preserve the existing journal byte prefix."
  (che-test-with-temp-dir
   (let* ((che-session-directory temp-dir)
          (che-session-auto-save t)
          (session (che-goal-test--session))
          (message (make-che-message :id "retained-goal-history" :role :user
                                    :content "Keep the original history"
                                    :timestamp (current-time))))
     (che-session-add-message session message)
     (let* ((file (che-session--file-name (che-session-id session)))
            (before (with-temp-buffer (insert-file-contents file)
                                      (buffer-string)))
            goal)
       (cl-letf (((symbol-function 'che-session-save)
                  (lambda (&rest _) (error "Goal rewrote message history"))))
         (setq goal (che-goal-test--create session))
         (setq goal (che-goal-progress session (che-goal-id goal)
                                       (che-goal-revision goal)
                                       :checkpoint "State persisted")))
       (let* ((after (with-temp-buffer (insert-file-contents file)
                                      (buffer-string)))
              (loaded (che-session-load (che-session-id session)))
              (restored (che-goal-current loaded)))
         (should (string-prefix-p before after))
         (should (> (length after) (length before)))
         (should (= 2 (che-goal-revision restored)))
         (should (equal "State persisted" (che-goal-current-checkpoint restored)))
         (should (equal (che-goal-id goal) (che-goal-id restored)))
         (should (= 1 (length (che-session-messages loaded))))
         (should (equal "retained-goal-history"
                        (che-message-id (car (che-session-messages loaded))))))))))

(ert-deftest che-goal-refuses-incomplete-contracts ()
  "A Goal needs an objective, criteria and stopping condition."
  (che-test-with-temp-dir
   (let ((session (che-goal-test--session)))
     (should-error
      (che-goal-create session "" (che-goal-test--criteria) "Stop")
      :type 'che-goal-invalid)
     (should-error
      (che-goal-create session "Objective" nil "Stop")
      :type 'che-goal-invalid)
     (should-error
      (che-goal-create session "Objective" (che-goal-test--criteria) "")
      :type 'che-goal-invalid))))

(ert-deftest che-goal-project-scope-fails-closed-without-content-leakage ()
  "A persisted Goal cannot advance or project details in another project."
  (che-test-with-temp-dir
   (let* ((session (che-goal-test--session))
          (root-a (expand-file-name "project-a" temp-dir))
          (root-b (expand-file-name "project-b" temp-dir))
          (root-a-link (expand-file-name "project-a-link" temp-dir))
          (objective "private project-a objective")
          goal fragment projection)
     (make-directory root-a t)
     (make-directory root-b t)
     (make-symbolic-link root-a root-a-link)
     (che-session-set-working-directory session root-a)
     (setq goal
           (che-goal-create
            session objective (che-goal-test--criteria) "Stop safely"
            :project-root root-a))
     (che-session-set-working-directory session root-a-link)
     (should (che-goal-project-in-scope-p session goal))
     (setq goal
           (che-goal-progress
            session (che-goal-id goal) (che-goal-revision goal)
            :checkpoint "private checkpoint"))
     (che-session-set-working-directory session root-b)
     (should-error
      (che-goal-progress session (che-goal-id goal)
                          (che-goal-revision goal) :message "continue")
      :type 'che-goal-scope-mismatch)
     (should-error
      (che-goal-complete session (che-goal-id goal)
                          (che-goal-revision goal))
      :type 'che-goal-scope-mismatch)
     (setq fragment (che-goal-context-fragment session)
           projection (che-goal-ui-projection session))
     (should (eq (cdr (assoc 'scopeMismatch
                             (che-context-fragment-metadata fragment))) t))
     (should-not (string-match-p objective
                                 (che-context-fragment-payload fragment)))
     (should (plist-get projection :scope-mismatch))
     (should-not (string-match-p objective
                                 (plist-get projection :objective)))
     (should-not (plist-get projection :checkpoint))
     (should-not (plist-get projection :blocker-reason))
     (should-not (plist-get projection :unblock-condition))
     (should-not (plist-get projection :needs-attention))
     (let ((che--current-session session))
       (let ((report (che-ui--goal-report goal)))
         (should-not (string-match-p objective report))
         (should-not (string-match-p "private checkpoint" report)))))))

(ert-deftest che-goal-plan-notes-survive-two-compactions-and-restart ()
  "Goal, TODO plan and notes remain structured across compaction and reload."
  (che-test-with-temp-dir
   (let* ((che-session-auto-save nil)
          (che-work-context-directory
           (expand-file-name "work-context" temp-dir))
          (che-work-context--stores (make-hash-table :test 'equal))
          (session (che-goal-test--session))
          (session-id (che-session-id session))
          (goal (che-goal-test--create session))
          (plan
           (che-work-plan-create
            session "Implement and verify"
            '(((id . "implement") (title . "Implement")
               (acceptance . "Implementation is complete"))
              ((id . "verify") (title . "Verify")
               (dependencies . ["implement"])
               (acceptance . "Canonical tests pass")))))
          (note
           (che-work-note-upsert
            session-id "decision.scope" '((choice . "session-and-project"))
            :kind 'decision :scope 'session :scope-id session-id
            :source-kind 'agent :source-id "turn:1")))
     (setf (che-session-messages session)
           (cl-loop for index from 1 to 20
                    collect
                    (make-che-message
                     :id (format "before-%d" index)
                     :role (if (cl-oddp index) :user :assistant)
                     :content (format "message %d %s"
                                      index (make-string 180 ?x)))))
     (should (che-context-compact-session session 100 nil "goal-test-1"))
     (setf (che-session-messages session)
           (append
            (che-session-messages session)
            (cl-loop for index from 1 to 12
                     collect
                     (make-che-message
                      :id (format "after-%d" index)
                      :role (if (cl-oddp index) :user :assistant)
                      :content (format "later %d %s"
                                       index (make-string 180 ?y))))))
     (should (che-context-compact-session session 100 nil "goal-test-2"))
     (should (>= (length (che-session-summaries session)) 2))
     (che-session-save session)
     (clrhash che-work-context--stores)
     (let* ((loaded (che-session-load session-id))
            (restored-goal (che-goal-current loaded))
            (restored-plan (che-work-plan-recover-current loaded))
            (note-fragments
             (che-work-note-fragments
              session-id `(:session-id ,session-id
                            :project-root ,temporary-file-directory)))
            (goal-fragment (che-goal-context-fragment loaded)))
       (should (eq (che-goal-status restored-goal) 'active))
       (should (equal (che-work-plan-id restored-plan)
                      (che-work-plan-id plan)))
       (should (member (che-work-plan-id plan)
                       (che-goal-plan-ids restored-goal)))
       (should (equal (che-work-note-id note)
                      (che-context-fragment-source-id (car note-fragments))))
       (should (string-match-p "decision.scope"
                               (che-context-fragment-payload
                                (car note-fragments))))
       (should (eq (che-context-fragment-residency goal-fragment)
                   'protected))
       (should (string-match-p "Finish the durable Goal mode"
                               (che-context-fragment-payload
                                goal-fragment)))))))

(ert-deftest che-goal-progress-requires-known-scoped-evidence ()
  "Criterion satisfaction rejects unknown evidence and accepts known evidence."
  (che-test-with-temp-dir
   (let* ((session (che-goal-test--session))
          (goal (che-goal-test--create session))
          (che-work-plan-evidence-resolver-functions
           (list (lambda (candidate task-id evidence-id)
                   (and (eq candidate session) (null task-id)
                        (member evidence-id '("test:implementation"
                                              "test:verification")))))))
     (should-error
      (che-goal-progress
       session (che-goal-id goal) 1
       :criterion-id "implementation" :evidence '("unknown:evidence"))
      :type 'che-goal-evidence-invalid)
     (setq goal
           (che-goal-progress
            session (che-goal-id goal) 1
            :checkpoint "Core state machine implemented"
            :message "Implementation evidence recorded"
            :criterion-id "implementation"
            :evidence '("test:implementation")
            :plan-id "plan-1" :task-id "task-1"))
     (should (= 2 (che-goal-revision goal)))
     (should (equal "Core state machine implemented"
                    (che-goal-current-checkpoint goal)))
     (should (equal '("plan-1") (che-goal-plan-ids goal)))
     (should (equal '("task-1") (che-goal-task-ids goal)))
     (should (eq 'satisfied
                 (che-goal-criterion-status
                  (car (che-goal-success-criteria goal))))))))

(ert-deftest che-goal-completion-is-deterministic-and-evidence-backed ()
  "Self-reported completion cannot bypass required criteria."
  (che-test-with-temp-dir
   (let* ((session (che-goal-test--session))
          (goal (che-goal-test--create session))
          (che-work-plan-evidence-resolver-functions
           (list (lambda (_session _task-id evidence-id)
                   (member evidence-id '("test:implementation"
                                         "test:verification"))))))
     (should-error (che-goal-complete session (che-goal-id goal) 1)
                   :type 'che-goal-evidence-invalid)
     (setq goal
           (che-goal-progress
            session (che-goal-id goal) 1
            :criterion-id "implementation"
            :evidence '("test:implementation")))
     (should-error (che-goal-complete session (che-goal-id goal) 2)
                   :type 'che-goal-evidence-invalid)
     (setq goal
           (che-goal-progress
            session (che-goal-id goal) 2
            :criterion-id "verification"
            :evidence '("test:verification")))
     (setq goal (che-goal-complete session (che-goal-id goal) 3))
     (should (eq 'completed (che-goal-status goal)))
     (should (= 4 (che-goal-revision goal)))
     (should (che-goal-completed-at goal)))))

(ert-deftest che-goal-pause-block-resume-and-stale-revision ()
  "Lifecycle controls preserve progress and reject stale writers."
  (che-test-with-temp-dir
   (let* ((session (che-goal-test--session))
          (goal (che-goal-test--create session)))
     (setq goal (che-goal-pause session (che-goal-id goal) 1))
     (should (eq 'paused (che-goal-status goal)))
     (should-error
      (che-goal-progress session (che-goal-id goal) 2 :message "advance")
      :type 'che-goal-transition-invalid)
     (should-error (che-goal-resume session (che-goal-id goal) 1)
                   :type 'che-goal-stale-revision)
     (setq goal (che-goal-resume session (che-goal-id goal) 2))
     (setq goal
           (che-goal-block session (che-goal-id goal) 3
                            "Needs user credentials"
                            "User supplies a scoped credential"))
     (should (eq 'blocked (che-goal-status goal)))
     (should (equal "Needs user credentials"
                    (che-goal-blocker-reason goal)))
     (setq goal (che-goal-resume session (che-goal-id goal) 4))
     (should (eq 'active (che-goal-status goal)))
     (should-not (che-goal-blocker-reason goal)))))

(ert-deftest che-goal-clear-preserves-history ()
  "Clear removes only the selected pointer."
  (che-test-with-temp-dir
   (let* ((session (che-goal-test--session))
          (goal (che-goal-test--create session)))
     (che-goal-clear session)
     (should-not (che-goal-current session))
     (should (che-goal-find session (che-goal-id goal)))
     (should (= 1 (length (che-goal-list session)))))))

(ert-deftest che-goal-links-plans-and-runtime-tasks-without-completing ()
  "Plan and task lifecycle links advance revision but never complete a Goal."
  (che-test-with-temp-dir
   (let* ((session (che-goal-test--session))
          (goal (che-goal-test--create session)))
     (che-goal-link-plan session "plan-1")
     (che-goal-link-task session "task-1")
     (setq goal (che-goal-current session))
     (should (= 3 (che-goal-revision goal)))
     (should (equal '("plan-1") (che-goal-plan-ids goal)))
     (should (equal '("task-1") (che-goal-task-ids goal)))
     (should (eq 'active (che-goal-status goal)))
     (should-not (che-goal-completion-ready-p session goal)))))

(ert-deftest che-goal-projection-is-protected-bounded-and-state-aware ()
  "The request projection preserves the contract without copying full logs."
  (che-test-with-temp-dir
   (let* ((session (che-goal-test--session))
          (goal (che-goal-test--create session))
          (fragment (che-goal-context-fragment session)))
     (should (eq 'objective (che-context-fragment-kind fragment)))
     (should (eq 'protected (che-context-fragment-residency fragment)))
     (should (eq 'goal (che-context-fragment-source-kind fragment)))
     (should (string-match-p "Stopping condition"
                             (che-context-fragment-payload fragment)))
     (should (string-match-p "Canonical tests pass"
                             (che-context-fragment-payload fragment)))
     (setq goal (che-goal-pause session (che-goal-id goal) 1))
     (setq fragment (che-goal-context-fragment session))
     (should (string-match-p "Do not advance or resume"
                             (che-context-fragment-payload fragment))))))

(ert-deftest che-goal-events-are-bounded-and-omit-objective-text ()
  "Goal audit events record facts without copying sensitive contract text."
  (che-test-with-temp-dir
   (let* ((che-session-wire--sequences (make-hash-table :test 'equal))
          (che-session-wire--sizes (make-hash-table :test 'equal))
          (session (che-goal-test--session))
          (goal (che-goal-create
                 session "Sensitive objective" (che-goal-test--criteria)
                 "Sensitive stopping condition")))
     (che-goal-pause session (che-goal-id goal) 1)
     (let ((records (che-session-wire-read-all (che-session-id session))))
       (should (equal '("goal-created" "goal-selected" "goal-paused")
                      (mapcar (lambda (record) (alist-get 'kind record))
                              records)))
       (dolist (record records)
         (should-not
          (string-match-p "Sensitive" (prin1-to-string record))))))))

(provide 'test-che-goal)
;;; test-che-goal.el ends here

(ert-deftest che-goal-repeated-attention-preserves-observed-revision ()
  "Repeated budget observation neither persists nor invalidates a tool write."
  (che-test-with-temp-dir
   (let* ((session (che-goal-test--session))
          (goal (che-goal-test--create session))
          (reason "Continuation budget exhausted")
          (marked (che-goal-mark-needs-attention session reason))
          (revision (che-goal-revision marked))
          (saved 0) (emitted 0))
     (should (= revision 2))
     (cl-letf (((symbol-function 'che-goal--replace)
                (lambda (&rest _) (cl-incf saved)))
               ((symbol-function 'che-goal--emit)
                (lambda (&rest _) (cl-incf emitted))))
       (dotimes (_ 3)
         (should (= revision (che-goal-revision
                             (che-goal-mark-needs-attention session reason))))))
     (should (= saved 0))
     (should (= emitted 0))
     (setq goal (che-goal-progress session (che-goal-id goal) revision
                                   :message "Verified progress"))
     (should (= (che-goal-revision goal) (1+ revision)))
     (setq goal (che-goal-mark-needs-attention session "A distinct interruption"))
     (should (= (che-goal-revision goal) (+ revision 2)))
     (should-error (che-goal-progress session (che-goal-id goal) revision
                                      :message "Stale write")
                   :type 'che-goal-stale-revision))))


(ert-deftest che-goal-unblock-retains-contract-and-records-known-evidence ()
  "Unblocking changes one revision and does not satisfy unfinished criteria."
  (che-test-with-temp-dir
   (let* ((session (che-goal-test--session))
          (goal (che-goal-test--create session))
          (che-work-plan-evidence-resolver-functions
           (list (lambda (_session _task id) (equal id "test:available")))))
     (setq goal (che-goal-block session (che-goal-id goal) 1
                                "Tool unavailable" "Tool succeeds"))
     (let* ((before (che-goal-to-alist goal))
            (contract (copy-tree (che-goal-success-criteria goal))))
       (setq goal (che-goal-unblock session (che-goal-id goal) 2
                                    "Tool succeeded" '("test:available" "test:available")))
       (should (= 3 (che-goal-revision goal)))
       (should (eq 'active (che-goal-status goal)))
       (should-not (che-goal-blocker-reason goal))
       (should-not (che-goal-unblock-condition goal))
       (should (equal contract (che-goal-success-criteria goal)))
       (should (equal (alist-get 'objective before) (che-goal-objective goal)))
       (should (equal (alist-get 'stoppingCondition before) (che-goal-stopping-condition goal)))
       (should (equal '("test:available") (che-goal-evidence goal)))
       (should (equal "Tool succeeded" (alist-get 'message (car (che-goal-progress-log goal)))))
       (should (equal ["test:available"] (alist-get 'evidenceIds (car (che-goal-progress-log goal)))))
       (should-not (che-goal-completion-ready-p session goal))))))

(ert-deftest che-goal-unblock-refuses-stale-unknown-and-paused-without-mutation ()
  "Unknown evidence and operator pause remain closed with identical records."
  (che-test-with-temp-dir
   (let* ((session (che-goal-test--session))
          (goal (che-goal-test--create session))
          (che-work-plan-evidence-resolver-functions
           (list (lambda (_session _task id) (equal id "test:available")))))
     (dolist (status '(active blocked paused cancelled))
       (pcase status
         ('blocked (setq goal (che-goal-block session (che-goal-id goal)
                                              (che-goal-revision goal) "Blocked" "Tool succeeds")))
         ('paused (setq goal (che-goal-pause session (che-goal-id goal) (che-goal-revision goal))))
         ('cancelled (setq goal (che-goal-cancel session (che-goal-id goal) (che-goal-revision goal)))))
       (let ((before (che-goal-to-alist (che-goal-current session)))
             (revision (che-goal-revision goal)))
         (dolist (evidence '(nil ("unknown:evidence") ("test:available")))
           (when (or (not (eq status 'blocked)) (not (equal evidence '("test:available"))))
             (should-error (che-goal-unblock session (che-goal-id goal) revision
                                             "Tool succeeded" evidence))
             (should (equal before (che-goal-to-alist (che-goal-current session))))))
         (should-error (che-goal-unblock session (che-goal-id goal) (1- revision)
                                         "Tool succeeded" '("test:available")))
         (should (equal before (che-goal-to-alist (che-goal-current session)))))))))

(ert-deftest che-goal-unblock-refuses-foreign-project-and-empty-explanation ()
  "Evidence cannot waive project ownership or the required explanation."
  (che-test-with-temp-dir
   (let* ((session (che-goal-test--session))
          (goal (che-goal-test--create session))
          (che-work-plan-evidence-resolver-functions
           (list (lambda (_session _task id) (equal id "test:available")))))
     (setq goal (che-goal-block session (che-goal-id goal) 1 "Blocked" "Tool succeeds"))
     (let ((before (che-goal-to-alist (che-goal-current session))))
       (should-error (che-goal-unblock session (che-goal-id goal) 2 "" '("test:available"))
                     :type 'che-goal-invalid)
       (make-directory (expand-file-name "foreign" temp-dir))
       (che-session-set-working-directory session (expand-file-name "foreign" temp-dir))
       (should-error (che-goal-unblock session (che-goal-id goal) 2 "Tool succeeded" '("test:available"))
                     :type 'che-goal-scope-mismatch)
       (should (equal before (che-goal-to-alist (che-goal-current session))))))))
