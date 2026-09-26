;;; test-che-real-session-replay-e2e.el --- Executable session replays -*- lexical-binding: t; -*-

(require 'ert)
(require 'seq)
(require 'subr-x)
(require 'test-helper)
(require 'che-agent)
(require 'che-capability-packs)
(require 'che-files)
(require 'che-session-wire)
(require 'che-tool-workspace)
(require 'che-work)
(require 'che-workspace)

(defun che-real-replay-e2e--git (root &rest args)
  "Run Git ARGS at ROOT for an executable replay fixture."
  (with-temp-buffer
    (let ((status (apply #'process-file "git" nil t nil "-C" root args)))
      (unless (zerop status)
        (error "Git replay fixture failed: %s" (buffer-string)))
      (string-trim (buffer-string)))))

(defun che-real-replay-e2e--repository (root)
  "Create a minimal committed Git repository at ROOT."
  (che-real-replay-e2e--git root "init" "-q")
  (che-real-replay-e2e--git root "config" "user.name" "Chat Replay")
  (che-real-replay-e2e--git
   root "config" "user.email" "che-replay@example.invalid")
  (che-real-replay-e2e--git root "config" "commit.gpgsign" "false")
  (with-temp-file (expand-file-name "tracked.txt" root)
    (insert "base\n"))
  (che-real-replay-e2e--git root "add" "tracked.txt")
  (che-real-replay-e2e--git root "commit" "-qm" "base"))

(defun che-real-replay-e2e--tool-response (id name arguments)
  "Return one native tool response for ID, NAME and ARGUMENTS."
  (list :content ""
        :tool-calls
        (list (list :id id :name name :arguments arguments))))

(defun che-real-replay-e2e--message-contains-p (messages text)
  "Return non-nil when one of MESSAGES contains TEXT."
  (seq-some
   (lambda (message)
     (string-match-p (regexp-quote text)
                     (or (che-message-content message) "")))
   messages))

(defun che-real-replay-e2e--wire-tool-counts (session-id)
  "Return completed assembly/result record counts keyed by call id."
  (let ((counts (make-hash-table :test 'equal)))
    (dolist (record (che-session-wire-read session-id))
      (when (equal "tool-event" (alist-get 'kind record))
        (let* ((payload (alist-get 'payload record))
               (event (alist-get 'tool_event payload))
               (call-id (alist-get 'call_id payload)))
          (when (and call-id
                     (member event '("tool-call" "tool-result")))
            (puthash call-id (1+ (gethash call-id counts 0)) counts)))))
    counts))

(defun che-real-replay-e2e--assert-bounded-wire (session-id expected-calls)
  "Assert SESSION-ID persisted two bounded records for EXPECTED-CALLS."
  (let ((records (che-session-wire-read session-id))
        (counts (che-real-replay-e2e--wire-tool-counts session-id)))
    (should-not
     (seq-find
      (lambda (record)
        (equal "model-tool-call-delta" (alist-get 'kind record)))
      records))
    (should (= expected-calls (hash-table-count counts)))
    (maphash (lambda (_call-id count) (should (= 2 count))) counts)))

(ert-deftest che-real-replay-rs-001-completes-workspace-edit-and-release ()
  "RS-001 executes the repaired workspace and file path end to end."
  (che-test-with-temp-dir
   (che-real-replay-e2e--repository temp-dir)
   (let* ((che-workspace-directory
           (expand-file-name "workspaces/" che-state-dir))
          (che-worktree-directory
           (expand-file-name "worktrees/" che-state-dir))
          (che-workspace--registry (make-hash-table :test 'equal))
          (che-tool-forge--registry (make-hash-table :test 'eq))
          (che-files-allowed-directories (list temp-dir che-state-dir))
          (che-session-wire--sequences (make-hash-table :test 'equal))
          (che-session-wire--sizes (make-hash-table :test 'equal))
          (che-session-wire-enabled t)
          (che-approval-mode 'manual)
          (che-approval-noninteractive-policy 'approve)
          (session (che-session-create "RS-001 executable replay" 'kimi))
          (request-number 0)
          (requests nil)
          (events nil)
          run workspace-path workspace-id)
     (che-session-set-root-directory session temp-dir)
     (che-session-set-working-directory session temp-dir)
     (che-files-register-built-in-tools)
     (che-tool-workspace-register-built-in-tool)
     (cl-letf
         (((symbol-function 'che-llm-request-async)
           (lambda (_model messages success _error _options)
             (push messages requests)
             (cl-incf request-number)
             (pcase request-number
               (1
                (funcall success
                         (che-real-replay-e2e--tool-response
                          "rs1-inspect-absent" "vcs_workspace"
                          '(("operation" . "inspect")))))
               (2
                (let* ((observation (che-workspace-inspect session))
                       (revision (che-workspace-observation-revision
                                  observation)))
                  (funcall success
                           (che-real-replay-e2e--tool-response
                            "rs1-create" "vcs_workspace"
                            `(("operation" . "create")
                              ("source_root" . ,temp-dir)
                              ("observation_revision" . ,revision))))))
               (3
                (let ((workspace (che-workspace-get session)))
                  (setq workspace-path (che-workspace-path workspace)
                        workspace-id (che-workspace-id workspace))
                  (funcall success
                           (che-real-replay-e2e--tool-response
                            "rs1-read-before" "files_read"
                            `(("path" . ,(expand-file-name
                                           "tracked.txt" workspace-path)))))))
               (4
                (should (che-real-replay-e2e--message-contains-p
                         messages "base"))
                (funcall success
                         (che-real-replay-e2e--tool-response
                          "rs1-replace" "files_replace"
                          `(("path" . ,(expand-file-name
                                         "tracked.txt" workspace-path))
                            ("search" . "base")
                            ("replace" . "fixed")
                            ("expected_count" . 1)))))
               (5
                (funcall success
                         (che-real-replay-e2e--tool-response
                          "rs1-read-after" "files_read"
                          `(("path" . ,(expand-file-name
                                         "tracked.txt" workspace-path))))))
               (6
                (should (che-real-replay-e2e--message-contains-p
                         messages "fixed"))
                (funcall success
                         (che-real-replay-e2e--tool-response
                          "rs1-inspect-dirty" "vcs_workspace"
                          `(("operation" . "inspect")
                            ("workspace_id" . ,workspace-id)))))
               (7
                (let* ((observation
                        (che-workspace-inspect session workspace-id))
                       (revision (che-workspace-observation-revision
                                  observation)))
                  (funcall success
                           (che-real-replay-e2e--tool-response
                            "rs1-release" "vcs_workspace"
                            `(("operation" . "release")
                              ("workspace_id" . ,workspace-id)
                              ("observation_revision" . ,revision)
                              ("discard_changes" . t))))))
               (8 (funcall success '(:content "RS-001 complete")))
               (_ (error "Unexpected RS-001 request %d" request-number)))
             (list :cancel #'ignore))))
       (setq run
             (che-agent-start
              (list :provider 'kimi :model "k3-256k"
                    :session session :track-task t :max-steps 12
                    :project-root temp-dir
                    :messages
                    (list
                     (make-che-message
                      :id "rs1-user" :role :user
                      :content "Repair tracked.txt and release the workspace."
                      :timestamp (current-time)))
                    :on-event (lambda (event) (push event events))))))
     (should (che-agent-run-state-done run))
     (should (eq 'completed (che-agent-run-state-status run)))
     (should (= 8 request-number))
     (should (= 8 (length requests)))
     (should (= 7 (length (che-agent-run-state-tool-calls run))))
     (should (= 7 (length (che-agent-run-state-tool-results run))))
     (should (equal "base\n"
                    (with-temp-buffer
                      (insert-file-contents
                       (expand-file-name "tracked.txt" temp-dir))
                      (buffer-string))))
     (should workspace-path)
     (should-not (file-exists-p workspace-path))
     (let ((released (che-workspace-inspect session workspace-id)))
       (should (eq 'released
                   (che-workspace-observation-state released))))
     (should-not
      (seq-find
       (lambda (result)
         (and (stringp result)
              (string-match-p "metacharacter\\|policy-silent" result)))
       (che-agent-run-state-tool-results run)))
     (che-real-replay-e2e--assert-bounded-wire
      (che-session-id session) 7))))

(ert-deftest che-real-replay-rs-002-awaits-without-model-polling ()
  "RS-002 waits by event, accepts incorporation, and keeps Emacs responsive."
  (che-test-with-temp-dir
   (let* ((che-work-directory (expand-file-name "work/" che-state-dir))
          (che-execution-directory
           (expand-file-name "executions/" che-state-dir))
          (che-tool-forge--registry (make-hash-table :test 'eq))
          (che-work--tasks (make-hash-table :test 'equal))
          (che-execution--records (make-hash-table :test 'equal))
          (che-session-wire--sequences (make-hash-table :test 'equal))
          (che-session-wire--sizes (make-hash-table :test 'equal))
          (che-session-wire-enabled t)
          (che-work-notify-task-completion nil)
          (che-timer-heartbeat-interval nil)
          (che-approval-mode 'manual)
          (che-approval-noninteractive-policy 'approve)
          (session (che-session-create "RS-002 executable replay" 'kimi))
          (request-number 0)
          (events nil)
          (ui-responsive nil)
          (incorporation-visible nil)
          (deadline nil)
          (ui-timer nil)
          task-id run)
     (che-session-set-root-directory session temp-dir)
     (che-session-set-working-directory session temp-dir)
     (che-work-register-tools)
     (che-capability-register-tools)
     (cl-letf
         (((symbol-function 'che-llm-request-async)
           (lambda (_model messages success _error _options)
             (cl-incf request-number)
             (pcase request-number
               (1
                (funcall success
                         (che-real-replay-e2e--tool-response
                          "rs2-start" "work_task_start"
                          `(("command" . "sleep 0.20 && printf replay-ok")
                            ("directory" . ,temp-dir)))))
               (2
                (let* ((summary (car (che-work-task-list)))
                       (id (alist-get 'id summary)))
                  (setq task-id id)
                  (funcall success
                           (che-real-replay-e2e--tool-response
                            "rs2-await" "programming_task_await"
                            `(("id" . ,id)
                              ("timeout_ms" . 600000))))))
               (3
                (setq incorporation-visible
                      (che-real-replay-e2e--message-contains-p
                       messages "Report the exit code too."))
                (should (che-real-replay-e2e--message-contains-p
                         messages "replay-ok"))
                (funcall success '(:content "RS-002 complete")))
               (_ (error "Unexpected RS-002 model poll %d" request-number)))
             (list :cancel #'ignore))))
       (setq run
             (che-agent-start
              (list :provider 'kimi :model "k3-256k"
                    :session session :track-task t :max-steps 6
                    :project-root temp-dir
                    :messages
                    (list
                     (make-che-message
                      :id "rs2-user" :role :user
                      :content "Run the bounded background check."
                      :timestamp (current-time)))
                    :on-event (lambda (event) (push event events)))))
     (should-not (che-agent-run-state-done run))
     (should (= 2 request-number))
     (should task-id)
     (should (eq 'waiting
                 (che-task-status
                  (che-task-get (che-agent-run-state-task-id run)))))
     (che-agent-incorporate
      run
      (make-che-message
       :id "rs2-incorporate" :role :user
       :content "Report the exit code too." :timestamp (current-time)))
     (should (= 2 request-number))
     (setq ui-timer (run-at-time 0.02 nil
                                 (lambda () (setq ui-responsive t))))
     (setq deadline (+ (float-time) 5))
     (while (and (not (che-agent-run-state-done run))
                 (< (float-time) deadline))
       (accept-process-output nil 0.05))
     (when (timerp ui-timer)
       (cancel-timer ui-timer))
     (should ui-responsive)
     (should (che-agent-run-state-done run))
     (ert-info
         ((format "status=%S reason=%S results=%S events=%S"
                  (che-agent-run-state-status run)
                  (che-agent-run-state-reason run)
                  (che-agent-run-state-tool-results run)
                  events))
       (should (eq 'completed (che-agent-run-state-status run))))
     (should (= 3 request-number))
     (should incorporation-visible)
     (should (= 2 (length (che-agent-run-state-tool-calls run))))
     (should-not
      (seq-find
       (lambda (call)
         (equal "programming_task_output" (plist-get call :name)))
       (che-agent-run-state-tool-calls run)))
     (let ((task (gethash task-id che-work--tasks)))
       (should (eq 'succeeded (che-work-task-status task)))
       (should (equal 0 (che-work-task-exit-code task)))
       (let ((process (che-work-task-process task)))
         (should-not (and process (process-live-p process))))
       (should (string-match-p
                "replay-ok"
                (or (alist-get 'output (che-work-task-output task-id)) ""))))
     (should-not
      (seq-find
       (lambda (timer)
         (eq 'pending (che-runtime-timer-status timer)))
       (che-timer-list)))
     (che-real-replay-e2e--assert-bounded-wire
      (che-session-id session) 2)))))

(provide 'test-che-real-session-replay-e2e)
;;; test-che-real-session-replay-e2e.el ends here
