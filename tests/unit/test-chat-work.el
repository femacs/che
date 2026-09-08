;;; test-chat-work.el --- Tests for chat-work.el -*- lexical-binding: t -*-

(require 'ert)
(require 'test-helper)
(require 'chat-work)
(require 'chat-approval)
(require 'chat-execution)

(ert-deftest chat-work-background-task-runs-and-captures-output ()
  "Test background tasks run asynchronously and keep bounded output."
  (chat-test-with-temp-dir
   (let ((chat-work-directory temp-dir)
         (chat-session-directory temp-dir)
         (chat-session-wire--sequences (make-hash-table :test 'equal))
         (chat-session-wire--sizes (make-hash-table :test 'equal))
         (chat-session-wire-enabled t)
         (chat-work--tasks (make-hash-table :test 'equal))
         (chat-execution-directory (expand-file-name "executions/" temp-dir))
         (chat-execution--records (make-hash-table :test 'equal))
         (chat-work-notify-task-completion nil)
         (chat-tool-caller-current-session
          (make-chat-session :id "work-wire" :name "Work wire"))
         finished)
     (let ((chat-work-task-finished-hook
            (list (lambda (task)
                    (setq finished (chat-work-task-id task))))))
       (let* ((summary (chat-work-task-start "printf hello"
                                              default-directory))
              (id (cdr (assoc 'id summary)))
              (task (gethash id chat-work--tasks)))
         (should-not (assq 'logFile summary))
         (while (and (process-live-p (chat-work-task-process task)))
           (accept-process-output (chat-work-task-process task) 0.1))
         (should (eq (chat-work-task-status task) 'succeeded))
         (should (equal finished id))
         (let ((output (chat-work-task-output id)))
           (should (equal (alist-get 'status output) "succeeded"))
           (should (eq (alist-get 'terminal output) t))
           (should (equal (alist-get 'exitCode output) 0))
           (should (string= (alist-get 'output output) "hello"))
           (should (= (alist-get 'nextOffset output) 5))
           (should (= (alist-get 'totalBytes output) 5))
           (should (eq (alist-get 'truncated output) :json-false)))
         (let* ((records (chat-execution-list))
                (record (car records))
                (request (chat-execution-record-request record)))
           (should (= (length records) 1))
           (should (eq (chat-execution-record-status record) 'completed))
           (should (equal (chat-execution-request-session-id request)
                          "work-wire"))
           (should (equal (chat-execution-request-task-id request) id)))
         (should (file-exists-p
                  (expand-file-name "tasks.json" temp-dir)))
         (with-temp-buffer
           (insert-file-contents (expand-file-name "tasks.json" temp-dir))
           (let ((data (json-read-from-string (buffer-string))))
             (should (= chat-work-task-schema-version
                        (cdr (assoc 'schemaVersion data))))))
         (let* ((records (chat-session-wire-read "work-wire"))
                (kinds (mapcar (lambda (record) (alist-get 'kind record))
                               records)))
           (should (equal kinds
                          '("task-started"
                            "execution-started"
                            "execution-ended"
                            "task-ended")))
           (should (cl-every
                    (lambda (record) (equal id (alist-get 'task_id record)))
                    records))))))))

(ert-deftest chat-work-background-task-stop-cancels-process ()
  "Test background task stop marks a running process cancelled."
  (chat-test-with-temp-dir
   (let ((chat-work-directory temp-dir)
         (chat-work--tasks (make-hash-table :test 'equal))
         (chat-work-notify-task-completion nil)
         finished)
     (let ((chat-work-task-finished-hook
            (list (lambda (task)
                    (setq finished (chat-work-task-id task))))))
       (let* ((summary (chat-work-task-start "sleep 5 && true" default-directory))
              (id (cdr (assoc 'id summary)))
              (task (gethash id chat-work--tasks)))
         (should (process-live-p (chat-work-task-process task)))
         (chat-work-task-stop id)
         (should (eq (chat-work-task-status task) 'cancelled))
         (should (equal finished id)))))))

(ert-deftest chat-work-task-output-is-scoped-to-its-session ()
  "A code agent can read its own task output but not another session's."
  (chat-test-with-temp-dir
   (let* ((log-file (expand-file-name "task.log" temp-dir))
          (chat-work--tasks (make-hash-table :test 'equal))
          (chat-work-notify-task-completion nil)
          (owner (make-chat-session :id "owner"))
          (other (make-chat-session :id "other"))
          (task (make-chat-work-task
                 :id "task-1" :session-id "owner" :status 'running
                 :log-file log-file)))
     (write-region "0123456789" nil log-file nil 'silent)
     (puthash "task-1" task chat-work--tasks)
     (let ((chat-tool-caller-current-session owner))
       (let ((output (chat-work-task-output "task-1" 5 5)))
         (should (equal (alist-get 'output output) "56789"))
         (should (= (alist-get 'offset output) 5))
         (should (= (alist-get 'nextOffset output) 10))))
     (let ((chat-tool-caller-current-session other))
       (should-error (chat-work-task-output "task-1") :type 'error)))))

(ert-deftest chat-work-task-output-distinguishes-empty-running-and-success ()
  "A quiet successful command is terminal, not an invitation to rerun it."
  (chat-test-with-temp-dir
   (let* ((log-file (expand-file-name "quiet.log" temp-dir))
          (chat-work--tasks (make-hash-table :test 'equal))
          (task (make-chat-work-task
                 :id "quiet" :status 'running :log-file log-file)))
     (with-temp-file log-file)
     (puthash "quiet" task chat-work--tasks)
     (let ((running (chat-work-task-output "quiet")))
       (should (equal (alist-get 'status running) "running"))
       (should (eq (alist-get 'terminal running) :json-false))
       (should (equal (alist-get 'output running) "")))
     (setf (chat-work-task-status task) 'succeeded
           (chat-work-task-exit-code task) 0)
     (let ((succeeded (chat-work-task-output "quiet")))
       (should (equal (alist-get 'status succeeded) "succeeded"))
       (should (eq (alist-get 'terminal succeeded) t))
       (should (equal (alist-get 'exitCode succeeded) 0))
       (should (equal (alist-get 'output succeeded) ""))))))

(ert-deftest chat-work-task-output-uses-reusable-byte-offsets ()
  "Bounded output never returns an offset inside a UTF-8 character."
  (chat-test-with-temp-dir
   (let* ((log-file (expand-file-name "utf8.log" temp-dir))
          (chat-work--tasks (make-hash-table :test 'equal))
          (task (make-chat-work-task
                 :id "utf8" :status 'succeeded :exit-code 0
                 :log-file log-file)))
     (let ((coding-system-for-write 'utf-8-unix))
       (write-region "a你b" nil log-file nil 'silent))
     (puthash "utf8" task chat-work--tasks)
     (let* ((first (chat-work-task-output "utf8" 0 2))
            (next (alist-get 'nextOffset first))
            (second (chat-work-task-output "utf8" next 2)))
       (should (equal (alist-get 'output first) "a你"))
       (should (eq (alist-get 'truncated first) t))
       (should (equal (alist-get 'output second) "b"))
       (should (eq (alist-get 'truncated second) :json-false))))))

(ert-deftest chat-work-process-start-failure-closes-both-task-records ()
  "A process creation error cannot leave either task projection running."
  (chat-test-with-temp-dir
   (let ((chat-work-directory (expand-file-name "work/" temp-dir))
         (chat-task-directory (expand-file-name "runtime/" temp-dir))
         (chat-work--tasks (make-hash-table :test 'equal))
         (chat-task--registry (make-hash-table :test 'equal))
         (chat-task--loaded-p t)
         (chat-work-notify-task-completion nil))
     (cl-letf (((symbol-function 'make-process)
                (lambda (&rest _args) (error "cannot start"))))
       (let* ((summary (chat-work-task-start "printf nope" temp-dir))
              (id (alist-get 'id summary)))
         (should (eq (chat-work-task-status (gethash id chat-work--tasks))
                     'failed))
         (should (eq (chat-task-status (chat-task-get id)) 'failed))
         (should (equal (chat-task-error (chat-task-get id))
                        "cannot start")))))))

(ert-deftest chat-work-refuses-unknown-newer-task-schema ()
  "A newer task document stays untouched instead of being misread."
  (chat-test-with-temp-dir
   (let ((chat-work-directory temp-dir)
         (chat-work--tasks (make-hash-table :test 'equal))
         (file (expand-file-name "tasks.json" temp-dir)))
     (with-temp-file file
       (insert "{\"schemaVersion\":999,\"tasks\":[]}"))
     (should-error (chat-work-load-tasks)
                   :type 'error)
     (with-temp-buffer
       (insert-file-contents file)
       (should (string-match-p "\"schemaVersion\":999"
                               (buffer-string)))))))

(ert-deftest chat-work-legacy-tasks-import-without-rewriting-source ()
  "Legacy task records gain a unified copy while their source stays intact."
  (chat-test-with-temp-dir
   (let* ((chat-work-directory (expand-file-name "work/" temp-dir))
          (chat-task-directory (expand-file-name "runtime/" temp-dir))
          (chat-work--tasks (make-hash-table :test 'equal))
          (chat-task--registry (make-hash-table :test 'equal))
          (chat-task--loaded-p nil)
          (source (expand-file-name "tasks.json" chat-work-directory))
          (document
           (concat
            "{\"schemaVersion\":1,\"tasks\":[{"
            "\"id\":\"legacy-1\",\"sessionId\":\"s1\","
            "\"command\":\"printf old\",\"directory\":\"/tmp\","
            "\"status\":\"succeeded\",\"exitCode\":0}]}")))
     (make-directory chat-work-directory t)
     (with-temp-file source (insert document))
     (chat-work-load-tasks)
     (should (eq (chat-task-status (chat-task-get "legacy-1")) 'completed))
     (should (file-exists-p (expand-file-name "tasks.json"
                                              chat-task-directory)))
     (with-temp-buffer
       (insert-file-contents source)
       (should (string= (buffer-string) document))))))

(ert-deftest chat-work-session-records-persist-and-legacy-goals-migrate ()
  "Plan and TODO state persists while legacy goals migrate to one store."
  (chat-test-with-temp-dir
   (let* ((chat-session-directory temp-dir)
          (chat-tool-caller-current-session
           (chat-session-create "Work Records" 'kimi))
          (session-id (chat-session-id chat-tool-caller-current-session)))
     (chat-work-plan-enter "Investigate")
     (let ((todo (chat-work-todo-add "Write tests")))
       (chat-work-todo-update (cdr (assoc 'id todo)) "done")
       (let ((work (copy-tree (chat-work--state))))
         (chat-session-metadata-set
          chat-tool-caller-current-session 'work
          (cons '(goals . [((id . "legacy-goal")
                            (title . "Ship stage")
                            (status . "active"))])
                (assq-delete-all 'goals work)))))
     (should-error (chat-work-goal-add "Incomplete contract"))
     (should-error (chat-work-goal-update "legacy-goal" "active"))
     (let ((goals (chat-work-goal-list)))
       (should (= (length goals) 1))
       (should (string= (cdr (assoc 'status (car goals))) "paused")))
     (chat-session-save chat-tool-caller-current-session)
     (let* ((loaded (chat-session-load session-id))
            (work (chat-work--normalize-json
                   (cdr (assoc 'work (chat-session-metadata loaded)))))
            (goal (car (chat-goal-list loaded))))
       (should (string= (cdr (assoc 'title (cdr (assoc 'plan work))))
                        "Investigate"))
       (should (string= (cdr (assoc 'status (car (cdr (assoc 'todos work)))))
                        "done"))
       (should-not (cdr (assoc 'goals work)))
       (should (eq (chat-goal-status goal) 'paused))
       (should (chat-goal--get (chat-goal-metadata goal) 'legacy))))))

(ert-deftest chat-work-workflow-records-are-declarative-and-cancellable ()
  "Test workflow records store JSON steps without evaluating Lisp."
  (chat-test-with-temp-dir
   (let* ((chat-session-directory temp-dir)
          (chat-tool-caller-current-session
           (chat-session-create "Workflow" 'kimi)))
     (let* ((workflow (chat-work-workflow-start
                       "Draft"
                       "[{\"kind\":\"approval\",\"message\":\"Continue?\"}]"))
            (id (cdr (assoc 'id workflow))))
       (should (string= (cdr (assoc 'status workflow))
                        "awaiting-approval"))
       (should (eq (chat-task-status (chat-task-get id))
                   'waiting-approval))
       (let ((cancelled (chat-work-workflow-cancel id)))
         (should (string= (cdr (assoc 'status cancelled)) "cancelled"))
         (should (eq (chat-task-status (chat-task-get id)) 'cancelled)))
       (should (equal (cdr (assoc 'kind (car (cdr (assoc 'steps workflow)))))
                      "approval"))))))

(ert-deftest chat-work-workflow-executes-ordered-conditional-tools ()
  "Test workflows execute tools in order and evaluate prior-step conditions."
  (chat-test-with-temp-dir
   (let* ((chat-session-directory temp-dir)
          (chat-tool-forge--registry (make-hash-table :test 'eq))
          (chat-tool-caller-current-session
           (chat-session-create "Workflow execution" 'kimi))
          calls)
     (chat-tool-forge-register
      (make-chat-forged-tool
       :id 'work_test_echo :name "Work Test Echo"
       :description "Echo a value."
       :language 'elisp :owner 'work :sensitivity 'public
       :effects '(read) :is-active t :usage-count 0
       :parameters '((:name "value" :type "string" :required t))
       :compiled-function
       (lambda (value)
         (setq calls (append calls (list value)))
         value)))
     (let* ((workflow
             (chat-work-workflow-start
              "Ordered"
              (concat
               "[{\"kind\":\"tool\",\"name\":\"work_test_echo\","
               "\"arguments\":{\"value\":\"hello\"}},"
               "{\"kind\":\"tool\",\"name\":\"work_test_echo\","
               "\"arguments\":{\"value\":\"world\"},"
               "\"when\":{\"step\":0,\"status\":\"succeeded\","
               "\"contains\":\"hell\"}}]")))
            (results (cdr (assoc 'results workflow))))
       (should (equal calls '("hello" "world")))
       (should (equal (cdr (assoc 'status workflow)) "completed"))
       (should (equal (mapcar (lambda (result)
                                (cdr (assoc 'status result)))
                              results)
                      '("succeeded" "succeeded")))))))

(ert-deftest chat-work-workflow-resumes-after-approval-checkpoint ()
  "Test approval checkpoints persist and resume at the following step."
  (chat-test-with-temp-dir
   (let* ((chat-session-directory temp-dir)
          (chat-tool-forge--registry (make-hash-table :test 'eq))
          (chat-tool-caller-current-session
           (chat-session-create "Workflow approval" 'kimi))
          called)
     (chat-tool-forge-register
      (make-chat-forged-tool
       :id 'work_test_finish :name "Work Test Finish"
       :description "Finish a test workflow."
       :language 'elisp :owner 'work :sensitivity 'public
       :effects '(read) :is-active t :usage-count 0 :parameters nil
       :compiled-function (lambda () (setq called t) "done")))
     (let* ((workflow
             (chat-work-workflow-start
              "Approval"
              (concat
               "[{\"kind\":\"approval\",\"message\":\"Proceed?\"},"
               "{\"kind\":\"tool\",\"name\":\"work_test_finish\"}]")))
            (id (cdr (assoc 'id workflow))))
       (should (equal (cdr (assoc 'status workflow))
                      "awaiting-approval"))
       (chat-session-save chat-tool-caller-current-session)
       (setq chat-tool-caller-current-session
             (chat-session-load
              (chat-session-id chat-tool-caller-current-session)))
       (let ((completed (chat-work-workflow-resume id "approve")))
         (should called)
         (should (equal (cdr (assoc 'status completed)) "completed"))
         (should (= (cdr (assoc 'stepIndex completed)) 2)))))))

(ert-deftest chat-work-workflow-pauses-on-tool-error-and-can-resume ()
  "Test a failed tool step remains resumable from the same index."
  (chat-test-with-temp-dir
   (let* ((chat-session-directory temp-dir)
          (chat-tool-forge--registry (make-hash-table :test 'eq))
          (chat-tool-caller-current-session
           (chat-session-create "Workflow retry" 'kimi)))
     (chat-tool-forge-register
      (make-chat-forged-tool
       :id 'work_test_retry :name "Work Test Retry"
       :description "Fail before replacement."
       :language 'elisp :owner 'work :sensitivity 'public
       :effects '(read) :is-active t :usage-count 0 :parameters nil
       :async-function
       (lambda (_argv _success error-callback)
         (funcall error-callback "temporary failure")
         nil)))
     (let* ((workflow
             (chat-work-workflow-start
              "Retry"
              "[{\"kind\":\"tool\",\"name\":\"work_test_retry\"}]"))
            (id (cdr (assoc 'id workflow))))
       (should (equal (cdr (assoc 'status workflow)) "paused"))
       (should (= (cdr (assoc 'stepIndex workflow)) 0))
       (setf (chat-forged-tool-async-function
              (chat-tool-forge-get 'work_test_retry))
             (lambda (_argv success _error-callback)
               (funcall success "recovered")
               nil))
       (let ((completed (chat-work-workflow-resume id)))
         (should (equal (cdr (assoc 'status completed)) "completed"))
         (should (equal (cdr (assoc 'result
                                    (car (cdr (assoc 'results completed)))))
                        "recovered")))))))

(ert-deftest chat-work-register-tools-adds-work-capabilities ()
  "Test work orchestration tools register with metadata."
  (let ((chat-tool-forge--registry (make-hash-table :test 'eq)))
    (chat-work-register-tools)
    (let ((task-tool (chat-tool-forge-get 'work_task_start))
          (preempt-tool
           (chat-tool-forge-get 'programming_requirement_preempt)))
      (should task-tool)
      (should (eq (chat-forged-tool-owner task-tool) 'work))
      (should (memq 'outbound (chat-forged-tool-effects task-tool)))
      (should preempt-tool)
      (should (equal
               (plist-get
                (car (chat-forged-tool-parameters preempt-tool)) :enum)
               '("critical-runtime" "blocking-correction")))
      (should (equal (chat-forged-tool-effects preempt-tool) '(write))))))

(ert-deftest chat-work-agent-can-confirm-a-governed-requirement-blocker ()
  "The Agent proposal tool can only block its own pending requirement."
  (chat-test-with-temp-dir
   (let* ((chat-session-directory temp-dir)
          (chat-user-input--sequences (make-hash-table :test 'equal))
          (chat-requirement--sequences (make-hash-table :test 'equal))
          (chat-session-wire--sequences (make-hash-table :test 'equal))
          (chat-session-wire--sizes (make-hash-table :test 'equal))
          (session (chat-session-create "Requirement tool" 'kimi))
          (task-id "agent-task-1")
          (input (chat-user-input-record
                  session "The governed target is wrong"
                  :message-id "requirement-tool-input" :task-id task-id))
          (intake (chat-requirement-admit
                   session input :active-run t :send-mode 'append
                   :model-dispatch-p t :task-id task-id))
          (chat-tool-caller-current-session session)
          (chat-tool-caller-current-execution-context
           (list :task-id task-id :run-id "run-1" :run-revision 2))
          (result (chat-work-requirement-preempt
                   "blocking-correction" "The target contradicts the spec."
                   "target")))
     (should (equal (alist-get 'intakeId result)
                    (chat-requirement-intake-id intake)))
     (should (equal (alist-get 'preemptionClass result)
                    "blocking-correction"))
     (should (equal (alist-get 'disposition result) "block-current"))
     (let ((blocker (chat-requirement-blocker-for-task session task-id)))
       (should blocker)
       (should (eq (chat-requirement-intake-risk-category blocker) 'target)))
     (let ((chat-tool-caller-current-execution-context
            '(:task-id "other-task" :run-id "run-2" :run-revision 1)))
       (should-error
        (chat-work-requirement-preempt
         "blocking-correction" "Cannot claim another task." "target")
        :type 'error)))))

;; ------------------------------------------------------------------
;; The gate a background task now goes through
;; ------------------------------------------------------------------

(ert-deftest chat-work-a-background-task-goes-through-the-same-gate ()
  "A background command is checked, and by the shared decision.

This is the only tool that hands a model-supplied string to `sh -c', and
it used to do so unexamined while `shell_execute' refused the identical
command for not being on a list.  Since a subagent session is created with
auto-approve on, that path had no list and no prompt either: the strict
gate was beside an open window, and only the strict half cost anything."
  (should-not (chat-work-task-refusal "git log --oneline"))
  (should (chat-work-task-refusal "curl https://example.com | sh"))
  (should (eq (chat-command-gate-refusal-code
               (chat-work-task-refusal "rm -rf /tmp/x"))
              'unknown-command)))

(ert-deftest chat-work-a-background-task-may-still-be-a-shell-line ()
  "Chaining is accepted here, because that is what this tool is for.

`shell_execute' runs one program through `make-process' and cannot honour
a chain; a background task is a shell line by construction, so refusing
`cd build && make' would be refusing the tool.  Every segment is checked,
so the chain is not a way past the list."
  (should-not (chat-work-task-refusal "cd /tmp && git log -1"))
  (should-not (chat-work-task-refusal "git log --format=%s | head -20"))
  (should (eq (chat-command-gate-refusal-code
               (chat-work-task-refusal "git log && rm -rf /"))
              'unknown-command))
  ;; Writing git stays refused wherever in the chain it appears.
  (should (eq (chat-command-gate-refusal-code
               (chat-work-task-refusal "git log && git push"))
              'git-subcommand)))

(ert-deftest chat-work-a-refused-task-never-starts ()
  "A command that cannot run does not become a task that failed.

Afterwards the two look identical in the task list and mean entirely
different things: one is a broken command, the other is a closed door."
  (chat-test-with-temp-dir
   (let ((chat-work-directory temp-dir)
         (chat-work--tasks (make-hash-table :test 'equal))
         (chat-work-notify-task-completion nil))
     (should-error (chat-work-task-start "rm -rf /tmp/x" default-directory))
     (should (zerop (hash-table-count chat-work--tasks))))))

(ert-deftest chat-work-a-refused-task-says-where-to-add-the-program ()
  "The refusal names the variable, so the gap says how to close itself.

Build runners are deliberately absent from the default list: guessing
which ones a project uses would produce a list wrong for every project
and reassuring in all of them."
  (let ((refusal (chat-work-task-refusal "cargo build")))
    (should refusal)
    (should (string-match-p
             "chat-work-task-allowed-commands"
             (chat-work--task-refusal-message refusal "cargo build")))))

(ert-deftest chat-work-a-background-git-command-does-not-wait-for-a-pager ()
  "A background `git log' finishes rather than sitting on a pager.

The incident's task log is two lines long and both are from `less': a
WARNING about the terminal and \"Press RETURN to continue\".  The task was
cancelled twenty seconds later and the same command with `--no-pager'
succeeded immediately, which is the symptom this removes the cause of."
  (chat-test-with-temp-dir
   (let ((chat-work-directory temp-dir)
         (chat-work--tasks (make-hash-table :test 'equal))
         (chat-work-notify-task-completion nil))
     (let* ((summary (chat-work-task-start "git log -1 --format=%H"
                                           default-directory))
            (id (cdr (assoc 'id summary)))
            (task (gethash id chat-work--tasks))
            (deadline (+ (float-time) 15)))
       ;; Process exit and sentinel delivery are separate events.  Waiting only
       ;; while the native process is live can observe a dead process before its
       ;; callback has committed the terminal task state.
       (while (and (eq (chat-work-task-status task) 'running)
                   (< (float-time) deadline))
         (accept-process-output nil 0.1))
       (should-not (process-live-p (chat-work-task-process task)))
       (should (eq (chat-work-task-status task) 'succeeded))
       (let ((output (chat-work-task-output id)))
         (should-not
          (string-match-p "Press RETURN" (alist-get 'output output)))
         (should
          (string-match-p
           "\\`[0-9a-f]\\{40\\}"
           (string-trim (alist-get 'output output)))))))))

(ert-deftest chat-work-the-task-description-lists-what-is-allowed ()
  "The description follows the variable rather than repeating it."
  (let ((chat-tool-forge--registry (make-hash-table :test 'eq)))
    (chat-work-register-tools)
    (let ((description (chat-forged-tool-description
                        (chat-tool-forge-get 'work_task_start))))
      (dolist (program chat-work-task-allowed-commands)
        (should (string-match-p (regexp-quote program) description)))
      (should (string-match-p "read-only git" description))
      (should (string-match-p "&&" description)))))

(ert-deftest chat-work-dangerous-mode-runs-on-the-local-backend ()
  "Dangerous mode lifts background-task isolation, not only shell_execute.
programming_compile_task and work_task_start used to stay on the build
sandbox with no network, which made dangerous mode look open while cargo
and gh still failed inside sandbox-exec."
  (chat-test-with-temp-dir
   (let ((captured nil)
         (chat-approval-mode 'dangerous)
         (chat-work-directory temp-dir)
         (chat-work--tasks (make-hash-table :test 'equal))
         (chat-execution-directory (expand-file-name "executions/" temp-dir))
         (chat-execution--records (make-hash-table :test 'equal))
         (chat-work-notify-task-completion nil))
     (cl-letf (((symbol-function 'chat-execution-start)
                (lambda (request &rest _options)
                  (setq captured request)
                  (error "stop after capture"))))
       (ignore-errors
         (chat-test-silently
          (chat-work-task-start "make test" default-directory))))
     (should (chat-execution-request-p captured))
     (should (eq (chat-execution-request-backend captured) 'local))
     (should (eq (chat-execution-request-policy captured) 'local)))))

(ert-deftest chat-work-manual-mode-keeps-the-build-sandbox ()
  "Modes short of dangerous keep background tasks on the build sandbox."
  (chat-test-with-temp-dir
   (let ((captured nil)
         (chat-approval-mode 'manual)
         (chat-approval-consent 'human)
         (chat-work-directory temp-dir)
         (chat-work--tasks (make-hash-table :test 'equal))
         (chat-execution-directory (expand-file-name "executions/" temp-dir))
         (chat-execution--records (make-hash-table :test 'equal))
         (chat-work-notify-task-completion nil)
         (chat-execution--backends (make-hash-table :test 'eq)))
     (chat-execution-install-local-backend)
     (chat-execution-register-backend
      (chat-execution-backend-create
       :id 'darwin-sandbox
       :capabilities
       (chat-execution-capabilities-create
        :filesystem 'scoped :network 'controlled :environment 'explicit
        :timeout t :process-tree-cleanup t :platform 'test
        :availability "available")
       :start-function #'chat-execution--local-start
       :cancel-function #'chat-execution--local-cancel
       :live-p-function #'chat-execution--local-live-p))
     (cl-letf (((symbol-function 'chat-execution-start)
                (lambda (request &rest _options)
                  (setq captured request)
                  (error "stop after capture"))))
       (ignore-errors
         (chat-test-silently
          (chat-work-task-start "printf hi" default-directory))))
     (should (chat-execution-request-p captured))
     (should (eq (chat-execution-request-policy captured) 'build))
     (should-not (eq (chat-execution-request-backend captured) 'local))
     (should-not (chat-execution-request-network captured)))))

(ert-deftest chat-work-delay-only-commands-are-refused-as-background-tasks ()
  "A bare sleep must not become a background task the Agent can busy-poll.
The start call returns immediately; waiting belongs on shell_execute or
the event-driven task await operation."
  (chat-test-with-temp-dir
   (let ((chat-work-directory temp-dir)
         (chat-work--tasks (make-hash-table :test 'equal))
         (chat-work-notify-task-completion nil)
         (chat-approval-mode 'dangerous))
     (should-error (chat-work-task-start "sleep 120" default-directory))
     (should-error (chat-work-task-start "  sleep 1.5  " default-directory))
     (should (zerop (hash-table-count chat-work--tasks)))
     ;; Chained delays remain valid background work.
     (let ((summary (chat-work-task-start "sleep 0.05 && true"
                                          default-directory)))
       (should (assoc 'id summary))))))

(ert-deftest chat-work-task-await-suspends-only-owner-continuation ()
  "Await pauses its Agent task while the Emacs event loop remains live."
  (chat-test-with-temp-dir
   (let* ((chat-work-directory temp-dir)
          (chat-work--tasks (make-hash-table :test 'equal))
          (chat-work-notify-task-completion nil)
          (chat-timer-heartbeat-interval nil)
          (session (make-chat-session :id "await-session"))
          (log-file (expand-file-name "target.log" temp-dir))
          (target (make-chat-work-task
                   :id "target" :session-id "await-session"
                   :status 'running :log-file log-file))
          (owner
           (chat-task-register
            (chat-task-create
             :id "owner" :kind 'agent :status 'queued
             :session-id "await-session" :payload '((runId . "run")))))
          (chat-tool-caller-current-session session)
          (chat-tool-caller-current-execution-context
           '(:task-id "owner" :run-id "run" :run-revision 4))
          result)
     (with-temp-file log-file)
     (puthash "target" target chat-work--tasks)
     (chat-task-transition owner 'running)
     (let ((handle
             (cl-letf (((symbol-function 'accept-process-output)
                        (lambda (&rest _args)
                          (ert-fail "await pumped process output")))
                       ((symbol-function 'sit-for)
                        (lambda (&rest _args)
                          (ert-fail "await entered a UI wait"))))
               (chat-work-task-await-async
                (list "target" 600000 nil nil)
                (lambda (value) (setq result value))
                (lambda (message) (ert-fail message))))))
       (should (eq (chat-task-status owner) 'waiting))
       (should-not result)
       (write-region "done" nil log-file nil 'silent)
       (setf (chat-work-task-status target) 'succeeded
             (chat-work-task-exit-code target) 0)
       (chat-timer-notify-target "target")
       (should (eq (chat-task-status owner) 'running))
       (should (equal (alist-get 'awaitStatus result) "target-terminal"))
       (should (equal (alist-get 'output result) "done"))
       (funcall (plist-get handle :cancel))))))

(ert-deftest chat-work-task-await-cancels-without-model-polling ()
  "Ten simulated minutes need one timer, zero model calls and fast cancel."
  (chat-test-with-temp-dir
   (let* ((now 1000)
          scheduled
          (model-calls 0)
          (chat-timer-heartbeat-interval nil)
          (chat-timer-now-function (lambda () now))
          (chat-timer-schedule-function
           (lambda (delay function &rest args)
             (setq scheduled (list delay function args))
             'deadline-handle))
          (chat-timer-cancel-function #'ignore)
          (chat-work--tasks (make-hash-table :test 'equal))
          (session (make-chat-session :id "await-session"))
          (chat-tool-caller-current-session session)
          (chat-tool-caller-current-execution-context
           '(:task-id "owner" :run-id "run" :run-revision 1))
          (target-log (expand-file-name "target.log" temp-dir))
          (target (make-chat-work-task
                   :id "target" :session-id "await-session"
                   :status 'running :log-file target-log))
          (owner
           (chat-task-register
            (chat-task-create
             :id "owner" :kind 'agent :status 'queued
             :session-id "await-session" :payload '((runId . "run"))))))
     (with-temp-file target-log)
     (puthash "target" target chat-work--tasks)
     (chat-task-transition owner 'running)
     (let ((handle
            (chat-work-task-await-async
             '("target" 600000 nil nil)
             (lambda (_value) (cl-incf model-calls))
             (lambda (_message) (cl-incf model-calls)))))
       (should (= (car scheduled) 600.0))
       (should (zerop model-calls))
       (let ((started (float-time)))
         (funcall (plist-get handle :cancel))
         (should (< (- (float-time) started) 0.2)))
       (should (zerop model-calls))
       (should (eq (chat-runtime-timer-status (car (chat-timer-list)))
                   'canceled))))))

(provide 'test-chat-work)
;;; test-chat-work.el ends here
