;;; test-che-capability-packs.el --- Tests for capability packs -*- lexical-binding: t -*-

(require 'ert)
(require 'test-helper)
(require 'che-capability-packs)

(defun che-capability-test--plan-call (operation &rest arguments)
  "Await the native asynchronous tool while fixture bindings remain active."
  (let (result failure)
    (funcall operation arguments
             (lambda (value) (setq result value))
             (lambda (reason) (setq failure reason)))
    (che-test-store-wait (lambda () (or result failure)))
    (when failure (ert-fail failure))
    result))

(defun che-capability-test--execute-async (call session)
  "Execute CALL through the public async dispatcher and await its actual result."
  (let (result failure)
    (che-tool-caller-execute-async call session nil
                                   (lambda (value) (setq result value))
                                   (lambda (reason) (setq failure reason)))
    (che-test-store-wait (lambda () (or result failure)))
    (when failure (ert-fail failure))
    result))

(ert-deftest che-capability-profile-applies-session-tool-overlay ()
  "Test capability profiles scope visible tools through session config."
  (let ((session (make-che-session :id "profile" :created-at (current-time) :updated-at (current-time))))
    (che-capability-apply-profile session 'daily)
    (should (che-session-tool-enabled-p session 'daily_calendar_today))
    (should (che-session-tool-enabled-p session 'web_eww_read))
    (should-not (che-session-tool-enabled-p session 'vcs_query))
    (should (eq (plist-get (che-session-tool-config session) :profile)
                'daily))))

(ert-deftest che-capability-all-profile-keeps-tools-unrestricted ()
  "The all profile omits the allowlist instead of declaring an empty one."
  (let ((session (make-che-session :id "all-profile" :created-at (current-time) :updated-at (current-time))))
    (che-capability-apply-profile session 'all)
    (should-not (plist-member (che-session-tool-config session)
                              :enabled-tools))
    (should (che-session-tool-enabled-p session 'any-tool))))

(ert-deftest che-capability-code-profile-stages-its-provider-tool-menu ()
  "The code profile keeps full authority while advertising a small base menu."
  (let* ((profile (che-agent-profile-resolve 'code))
         (session (make-che-session :id "staged-code" :created-at (current-time) :updated-at (current-time)))
         (config (che-agent-profile--effective-tool-config session profile)))
    (should (equal che-capability-programming-tools
                   (plist-get config :enabled-tools)))
    (dolist (tool che-capability-programming-execution-tools)
      (should (memq tool (plist-get config :enabled-tools))))
    (dolist (tool che-capability-programming-verification-fallback-tools)
      (should (memq tool (plist-get config :enabled-tools))))
    (should (equal (che-capability--ordered-tool-union
                    che-capability-programming-base-tools
                    che-capability-programming-execution-tools
                    che-capability-programming-verification-plan-tools)
                   (plist-get config :advertised-tools)))
    (should (memq 'programming_plan_create
                  (plist-get config :advertised-tools)))
    (should-not (memq 'programming_plan_skip
                      (plist-get config :advertised-tools)))
    (dolist (tool che-capability-programming-execution-tools)
      (should (memq tool (plist-get config :advertised-tools))))
    (dolist (tool che-capability-programming-verification-fallback-tools)
      (should-not (memq tool (plist-get config :advertised-tools))))
    (should-not (memq 'programming_task_output
                      (plist-get config :advertised-tools)))
    (should-not (memq 'programming_plan_transition
                      (plist-get config :advertised-tools)))))

(ert-deftest che-capability-code-delegation-is-on-demand-and-in-process-only ()
  "Code authority can delegate while the initial menu and external scope stay bounded."
  (let* ((profile (che-agent-profile-resolve 'code))
         (session (make-che-session :id "delegation-code"))
         (config (che-agent-profile--effective-tool-config session profile))
         (che-tool-caller-current-session session))
    (che-session-set-tool-config session config)
    (dolist (tool '(subagent_run subagent_await subagent_list subagent_status subagent_cancel))
      (should (memq tool (plist-get config :enabled-tools)))
      (should-not (memq tool (plist-get config :advertised-tools))))
    (che-capability-programming-capability-activate "delegation")
    (dolist (tool '(subagent_run subagent_await subagent_list subagent_status subagent_cancel))
      (should (memq tool (plist-get (che-session-tool-config session)
                                    :advertised-tools))))
    (should-not (memq 'subagent_external_start
                      (plist-get (che-session-tool-config session) :enabled-tools)))))

(ert-deftest che-capability-provider-schema-exposes-delegation-activation ()
  "Registration must expose delegation in the real provider definition."
  (let* ((che-tool-forge--registry (make-hash-table :test 'eq))
         (che-tool-caller-enabled t)
         (session (make-che-session :id "delegation-schema"))
         (che-tool-caller-current-session session))
    (che-capability-register-tools)
    (che-session-set-tool-config
     session (che-agent-profile--effective-tool-config
              session (che-agent-profile-resolve 'code)))
    (let* ((definition
            (seq-find (lambda (entry)
                        (equal "programming_capability_activate"
                               (alist-get 'name (alist-get 'function entry))))
                      (append (che-tool-caller-provider-tools) nil)))
           (function (alist-get 'function definition))
           (properties (alist-get 'properties (alist-get 'parameters function)))
           (capability (cdr (assoc "capability" properties))))
      (should (member "delegation" (append (alist-get 'enum capability) nil)))
      (should (string-match-p "Call this tool alone"
                              (alist-get 'description function)))
      (should (string-match-p "working_directory"
                              (alist-get 'description function)))
      (should (string-match-p "Use workspace"
                              (alist-get 'description function)))
      (dolist (name '("pr_inspect" "pr_threads" "pr_checks"))
        (should (string-match-p name (alist-get 'description function)))))))

(ert-deftest che-capability-activation-expands-only-the-execution-menu ()
  "Activating a group preserves authority and the durable state session."
  (let* ((che-tool-forge--registry (make-hash-table :test 'eq))
         (execution (make-che-session :id "activation-execution" :created-at (current-time) :updated-at (current-time)))
         (state (make-che-session :id "activation-state" :created-at (current-time) :updated-at (current-time)))
         (che-tool-caller-current-session execution)
         (che-tool-caller-current-state-session state))
    (che-capability-register-tools)
    (che-session-set-tool-config
     execution
     (list :enabled-tools che-capability-programming-tools
           :advertised-tools che-capability-programming-base-tools))
    (let ((names
           (mapcar (lambda (definition)
                     (alist-get 'name (alist-get 'function definition)))
                   (append (che-tool-caller-provider-tools) nil))))
      (should (member "programming_plan_create" names))
      (should-not (member "programming_plan_transition" names)))
    (che-capability-programming-capability-activate "plan")
    (should (memq 'programming_plan_create
                  (plist-get (che-session-tool-config execution)
                             :advertised-tools)))
    (should
     (member "programming_plan_create"
             (mapcar (lambda (definition)
                       (alist-get 'name (alist-get 'function definition)))
                     (append (che-tool-caller-provider-tools) nil))))
    (should-not (che-session-tool-config state))))

(ert-deftest che-capability-background-activation-opens-one-start-operation ()
  "An explicit background request stages start, then observation and await."
  (let* ((execution (make-che-session :id "background-execution" :created-at (current-time) :updated-at (current-time)))
         (che-tool-caller-current-session execution)
         (che-tool-caller-current-state-session execution))
    (che-session-set-tool-config
     execution
     (list :enabled-tools che-capability-programming-tools
           :advertised-tools che-capability-programming-base-tools))
    (let ((activated
           (append
            (cdr
             (assoc 'tools
                    (che-capability-programming-capability-activate
                     "background")))
            nil)))
      (should (equal '(programming_compile_task) activated)))
    (should (memq 'programming_compile_task
                  (plist-get (che-session-tool-config execution)
                             :advertised-tools)))
    (should-not (memq 'programming_task_output
                      (plist-get (che-session-tool-config execution)
                                 :advertised-tools)))
    (cl-letf (((symbol-function 'che-work-task-start)
               (lambda (&rest _arguments) 'started)))
      (should (eq 'started
                  (che-capability-programming-compile-task "node verify.js"))))
    (dolist (tool '(programming_task_output programming_task_await))
      (should (memq tool
                    (plist-get (che-session-tool-config execution)
                               :advertised-tools))))))

(ert-deftest che-capability-apply-patch-follows-the-work-plan-stage ()
  "Apply patch cannot bypass the ordinary Plan gate."
  (let* ((execution (make-che-session :id "batch-edit-execution" :created-at (current-time) :updated-at (current-time)))
         (che-tool-caller-current-session execution)
         (che-tool-caller-current-state-session execution))
    (che-session-set-tool-config
     execution
     (list :enabled-tools che-capability-programming-tools
           :advertised-tools che-capability-programming-base-tools))
    (should (memq 'apply_patch che-capability-programming-execution-tools))
    (should-not (memq 'apply_patch
                      (plist-get (che-session-tool-config execution)
                                 :advertised-tools)))
    (should-error
     (che-capability-programming-capability-activate "batch-edit"))
    (should-not (memq 'apply_patch
                      (plist-get (che-session-tool-config execution)
                                 :advertised-tools)))
    (che-capability-test--plan-call #'che-capability-programming-plan-create
     "Batch edit"
     '(((id . "edit") (title . "Apply structured edits")
        (acceptance . "The intended replacements are present."))))
    (should-not
     (memq 'programming_plan_create
           (plist-get (che-session-tool-config execution)
                      :advertised-tools)))
    (should (memq 'programming_plan_transition
                  (plist-get (che-session-tool-config execution)
                             :advertised-tools)))
    (should (memq 'apply_patch
                  (plist-get (che-session-tool-config execution)
                             :advertised-tools)))))

(ert-deftest che-capability-verification-context-excludes-agent-private-state ()
  "Verification receives correlation facts but not the Agent's read set."
  (let* ((session (make-che-session :id "verification-context" :created-at (current-time) :updated-at (current-time)))
         (che-tool-caller-current-state-session session)
         (che-tool-caller-current-execution-context
          (list :session-id "stale" :turn-id 4 :task-id "task-4"
                :run-id "run-4" :read-set (make-hash-table :test 'equal)
                :allowed-paths '("sample.js")))
         (context (che-capability--verification-context)))
    (should (equal "verification-context" (plist-get context :session-id)))
    (should (= 4 (plist-get context :turn-id)))
    (should (equal "task-4" (plist-get context :task-id)))
    (should (equal "run-4" (plist-get context :run-id)))
    (should-not (plist-member context :read-set))
    (should-not (plist-member context :allowed-paths))))

(ert-deftest che-capability-exploration-is-explicitly-staged ()
  "Editor-semantic and web tools stay available without taxing turn one."
  (let* ((execution (make-che-session :id "exploration-execution" :created-at (current-time) :updated-at (current-time)))
         (che-tool-caller-current-session execution))
    (che-session-set-tool-config
     execution
     (list :enabled-tools che-capability-programming-tools
           :advertised-tools che-capability-programming-base-tools))
    (dolist (tool che-capability-programming-exploration-tools)
      (should (memq tool che-capability-programming-tools))
      (should-not (memq tool
                        (plist-get (che-session-tool-config execution)
                                   :advertised-tools))))
    (che-capability-programming-capability-activate "exploration")
    (dolist (tool che-capability-programming-exploration-tools)
      (should (memq tool
                    (plist-get (che-session-tool-config execution)
                               :advertised-tools))))))

(ert-deftest che-capability-active-plan-is-advertised-on-the-next-run ()
  "A durable plan restores its lifecycle tools without another activation call."
  (che-test-with-temp-dir
   (let* ((session (make-che-session :id "active-plan-menu" :created-at (current-time) :updated-at (current-time)))
          (profile (che-agent-profile-resolve 'code)))
     (che-session-set-working-directory session temp-dir)
     (che-test-plan-mutate #'che-work-plan-create
      session "Plan"
      '(((id . "step") (title . "Implement") (acceptance . "Tests pass"))))
     (let ((config (che-agent-profile--effective-tool-config session profile)))
       (should (memq 'programming_plan_transition
                     (plist-get config :advertised-tools)))))))

(ert-deftest che-capability-office-tools-read_and_mutate_allowed_roots ()
  "Test office tools read Org headings and mutate allowed directories."
  (che-test-with-temp-dir
   (let* ((che-files-allowed-directories (list temp-dir))
          (org-file (expand-file-name "notes.org" temp-dir))
          (dir (expand-file-name "folder" temp-dir))
          (renamed (expand-file-name "renamed" temp-dir)))
     (with-temp-file org-file
       (insert "* Inbox\n** Follow up\n"))
     (should (equal (mapcar (lambda (headline)
                              (cdr (assoc 'title headline)))
                            (che-capability-office-org-headlines org-file))
                    '("Inbox" "Follow up")))
     (che-capability-office-dired-mkdir dir)
     (should (file-directory-p dir))
     (che-capability-office-dired-rename dir renamed)
     (should (file-directory-p renamed))
     (let* ((source (expand-file-name "source.txt" temp-dir))
            (target (expand-file-name "target.txt" temp-dir)))
       (with-temp-file source (insert "copy me"))
       (che-capability-office-dired-copy source target)
       (should (file-exists-p target))
       (should (get-buffer
                (cdr (assoc 'buffer
                            (che-capability-office-dired-open target))))))
     (should (string= (che-capability-office-calc-eval "2+3") "5"))
     (should (string-match-p
              "100"
              (che-capability-office-calc-convert "1 m" "cm"))))))

(ert-deftest che-capability-programming-capf-uses-file-major-mode ()
  "Test programming completion delegates to native CAPF sources."
  (che-test-with-temp-dir
   (let* ((che-files-allowed-directories (list temp-dir))
          (path (expand-file-name "sample.el" temp-dir)))
     (with-temp-file path
       (insert "(mes"))
     (let* ((result
             (che-capability-programming-completion-at-point
              path 1 4 50))
            (candidates (cdr (assoc 'candidates result))))
       (should (equal (cdr (assoc 'prefix result)) "mes"))
       (should (seq-some
                (lambda (candidate)
                  (string-prefix-p "message" candidate))
                candidates))))))

(ert-deftest che-capability-compile-task-defaults-to-session-project ()
  "An omitted directory cannot make verification drift into the host process cwd."
  (che-test-with-temp-dir
   (let* ((session (make-che-session :id "compile-session" :created-at (current-time) :updated-at (current-time)))
          (che-tool-caller-current-state-session session)
          (default-directory "/")
          captured)
     (che-session-set-working-directory session temp-dir)
     (cl-letf (((symbol-function 'che-work-task-start)
                (lambda (command directory)
                  (setq captured (cons command directory))
                  'started)))
       (should (eq (che-capability-programming-compile-task "make test")
                   'started))
       (should (equal captured
                      (cons "make test" (file-name-as-directory temp-dir))))))))

(ert-deftest che-capability-programming-profile-exposes-task-observation ()
  "The code profile can inspect or await its own compile task."
  (let ((che-tool-forge--registry (make-hash-table :test 'eq)))
    (che-capability-register-tools)
    (should (memq 'programming_task_output
                  che-capability-programming-tools))
    (let ((tool (che-tool-forge-get 'programming_task_output)))
      (should tool)
      (should (equal (che-forged-tool-effects tool) '(read)))
      (should (string-match-p
               "Empty output is not evidence"
               (che-forged-tool-description tool)))
      (should (string-match-p
               "immediate"
               (che-forged-tool-description tool)))
      (should
       (equal
        (mapcar (lambda (parameter) (plist-get parameter :name))
                (che-forged-tool-parameters tool))
        '("id" "offset" "max_bytes"))))
    (let ((tool (che-tool-forge-get 'programming_task_await)))
      (should (che-forged-tool-async-function tool))
      (should (equal
               (mapcar (lambda (parameter) (plist-get parameter :name))
                       (che-forged-tool-parameters tool))
               '("id" "timeout_ms" "offset" "max_bytes"))))))

(ert-deftest che-capability-task-output-appears-only-after-task-creation ()
  "The provider cannot guess an output id before a session task exists."
  (let* ((che-work--tasks (make-hash-table :test 'equal))
         (session (make-che-session :id "task-output-stage" :created-at (current-time) :updated-at (current-time)))
         (profile (che-agent-profile-resolve 'code))
         (task (make-che-work-task :id "task-1"
                                    :session-id "task-output-stage")))
    (should-not
     (memq 'programming_task_output
           (plist-get (che-agent-profile--effective-tool-config session profile)
                      :advertised-tools)))
    (puthash "task-1" task che-work--tasks)
    (should
     (memq 'programming_task_output
           (plist-get (che-agent-profile--effective-tool-config session profile)
                      :advertised-tools)))
    (should
     (memq 'programming_task_await
           (plist-get (che-agent-profile--effective-tool-config session profile)
                      :advertised-tools)))))

(ert-deftest che-capability-web-reader-refuses-synchronous-parent-io ()
  "The replaced transport cannot retrieve or render in the parent."
  (let (requested)
    (cl-letf (((symbol-function 'url-retrieve-synchronously)
               (lambda (&rest _) (setq requested t) nil)))
      (should-error (che-capability-web-eww-read "https://docs.example.org/manual")))
    (should-not requested)))

(ert-deftest che-capability-web-reader-has-nonblocking-tool-path ()
  "The canonical tool exposes only its owned cancellable document worker."
  (let ((che-tool-forge--registry (make-hash-table :test 'eq)) called)
    (che-capability-register-tools)
    (cl-letf (((symbol-function 'che-documentation-read-async)
               (lambda (argv _success _failure)
                 (setq called argv) (list :cancel #'ignore))))
      (let ((handle (funcall
                     (che-forged-tool-async-function (che-tool-forge-get 'web_eww_read))
                     '("https://docs.example.org/manual" 1000) #'ignore #'ert-fail)))
        (should (functionp (plist-get handle :cancel)))))
    (should (equal called '("https://docs.example.org/manual" 1000)))))

(ert-deftest che-capability-office-org-workflow-captures-and-updates ()
  "Test Org agenda, capture, TODO update, and scheduling."
  (che-test-with-temp-dir
   (let* ((che-files-allowed-directories (list temp-dir))
          (org-file (expand-file-name "work.org" temp-dir)))
     (with-temp-file org-file
       (insert "* TODO Existing\n"))
     (che-capability-office-org-capture
      org-file "New item" "Details" "TODO")
     (che-capability-office-org-todo-update
      org-file "Existing" "DONE")
     (che-capability-office-org-schedule
      org-file "New item" "2026-08-25")
     (let ((agenda
            (che-capability-office-org-agenda
             (json-encode (vector org-file)) "2026-08-25")))
       (should (= (length agenda) 1))
       (should (equal (cdr (assoc 'title (car agenda)))
                      "New item")))
     (with-temp-buffer
       (insert-file-contents org-file)
       (should (search-forward "* DONE Existing" nil t))
       (should (search-forward "SCHEDULED: <2026-08-25" nil t))))))

(ert-deftest che-capability-daily-tools_keep_mail_as_drafts ()
  "Test daily tools support diary and unsent mail drafts."
  (che-test-with-temp-dir
   (let* ((che-files-allowed-directories (list temp-dir))
          (che-capability-mail-drafts nil)
          (diary (expand-file-name "diary" temp-dir)))
     (with-temp-file diary)
     (che-capability-daily-diary-insert "2026-08-24 Work" diary)
     (should (string-match-p "Work"
                             (che-capability-daily-diary-read diary)))
     (let ((draft (che-capability-daily-mail-draft-create
                   "user@example.test" "Hello" "Body")))
       (should (string= (cdr (assoc 'status draft)) "draft"))
       (should (= (length (che-capability-daily-mail-draft-list)) 1))
       (che-capability-daily-mail-draft-delete (cdr (assoc 'id draft)))
       (should-not (che-capability-daily-mail-draft-list)))
     (let* ((draft (che-capability-daily-message-draft-buffer
                    "user@example.test" "Subject" "Body"))
            (buffer (get-buffer (cdr (assoc 'buffer draft)))))
       (unwind-protect
           (progn
             (should (buffer-live-p buffer))
             (should (eq (buffer-local-value 'major-mode buffer)
                         'message-mode))
             (should (equal (cdr (assoc 'status draft)) "draft")))
         (when (buffer-live-p buffer)
           (kill-buffer buffer)))))))

(ert-deftest che-capability-register-tools-adds_metadata ()
  "Test capability tools register with owner and permission metadata."
  (let ((che-tool-forge--registry (make-hash-table :test 'eq)))
    (che-capability-register-tools)
    (let ((tool (che-tool-forge-get 'daily_mail_draft_create)))
      (should tool)
      (should (eq (che-forged-tool-owner tool) 'capability-packs))
      (should (eq (che-forged-tool-sensitivity tool) 'correspondence))
      (should (memq 'write (che-forged-tool-effects tool))))
    (dolist (id '(programming_verification_plan
                  programming_verification_run
                  programming_verification_read_result
                  programming_work_note_query
                  programming_context_inspect))
      (let ((tool (che-tool-forge-get id)))
        (should tool)
        (should (eq (che-forged-tool-owner tool) 'capability-packs))
        (should (equal (che-forged-tool-effects tool) '(read)))))))

(ert-deftest che-capability-work-note-tools-use-current-task-identity ()
  "Work-note tools persist typed values and enforce observed revisions."
  (che-test-with-temp-dir
   (let* ((che-work-context-directory (expand-file-name "context/" temp-dir))
          (che-work-context--stores (make-hash-table :test 'equal))
          (session (make-che-session :id "capability-context" :created-at (current-time) :updated-at (current-time)))
          (che--current-session session)
          (che-tool-caller-current-execution-context
           '(:task-id "task-7" :turn-id 3)))
     (che-session-set-working-directory session temp-dir)
     (let ((created
            (che-capability-programming-work-note-upsert
             "decision.format" "decision" "{\"choice\":\"native\"}"
             nil "[\"rendering\"]")))
       (should (= (cdr (assoc 'revision created)) 1))
       (should (equal (cdr (assoc 'taskId created)) "task-7"))
       (should (= (length
                   (che-capability-programming-work-note-query
                    "decision" "rendering"))
                  1))
       (should-error
        (che-capability-programming-work-note-upsert
         "decision.format" "decision" "{\"choice\":\"stale\"}" nil nil)
        :type 'che-work-context-stale-revision)
       (let ((updated
              (che-capability-programming-work-note-upsert
               "decision.format" "decision" "{\"choice\":\"typed\"}" 1 nil)))
         (should (= (cdr (assoc 'revision updated)) 2)))))))

(ert-deftest che-capability-context-inspect-reports-sources-and-diagnostics ()
  "Context inspection returns bounded identities rather than prompt bodies."
  (che-test-with-temp-dir
   (let* ((che-project-global-agents-file
           (expand-file-name "no-global.md" temp-dir))
          (session (make-che-session :id "inspect" :created-at (current-time) :updated-at (current-time)))
          (che--current-session session))
     (che-session-set-working-directory session temp-dir)
     (with-temp-file (expand-file-name "AGENTS.md" temp-dir)
       (insert "Scoped rule"))
     (che-project-cache-clear)
     (let* ((result (che-capability-programming-context-inspect temp-dir))
            (sources (append (cdr (assoc 'sources result)) nil))
            (source (car sources)))
       (should (= (length sources) 1))
       (should (string-suffix-p "AGENTS.md" (cdr (assoc 'path source))))
       (should (stringp (cdr (assoc 'digest source))))
       (should-not (assoc 'payload source))))))

(ert-deftest che-capability-profile-filters-provider-tool-schemas ()
  "Test profile overlays control the tools advertised to providers."
  (let ((che-tool-forge--registry (make-hash-table :test 'eq))
        (session (make-che-session :id "office-profile" :created-at (current-time) :updated-at (current-time))))
    (che-capability-register-tools)
    (che-capability-apply-profile session 'office)
    (let* ((che-tool-caller-current-session session)
           (tools (che-tool-caller-provider-tools))
           (names
            (mapcar
             (lambda (tool)
               (cdr (assoc 'name
                           (cdr (assoc 'function tool)))))
             (append tools nil))))
      (should (member "office_org_agenda" names))
      (should (member "office_calc_convert" names))
      (should-not (member "programming_completion_at_point" names))
      (should-not (member "daily_message_draft_buffer" names)))))

(ert-deftest che-capability-state-tools-prefer-the-execution-session ()
  "Async tool state belongs to its explicit session, not the ambient buffer."
  (let ((ambient (make-che-session :id "ambient" :created-at (current-time) :updated-at (current-time)))
        (execution (make-che-session :id "execution" :created-at (current-time) :updated-at (current-time))))
    ;; A real execution session carries the code profile's tool contract, so
    ;; the plan-create narrowing below has a menu to narrow.  A session with
    ;; no contract is never narrowed at all.
    (che-session-set-tool-config
     execution
     (che-agent-profile--effective-tool-config
      execution (che-agent-profile-resolve 'code)))
    (let ((che--current-session ambient)
          (che-tool-caller-current-session execution)
          (che-tool-caller-current-state-session execution))
      (che-capability-test--plan-call #'che-capability-programming-plan-create
       "Execution plan"
       '(((id . "step")
          (title . "Run in execution session")
          (acceptance . "Execution session contains the plan.")))))
    (let ((plan (che-work-plan-current execution)))
      (should (= 2 (che-work-plan-revision plan)))
      (should (eq 'in-progress
                  (che-work-plan-item-status
                   (car (che-work-plan-items plan))))))
    (dolist (tool che-capability-programming-execution-tools)
      (should (memq tool
                    (plist-get (che-session-tool-config execution)
                               :advertised-tools))))
    (should (memq 'programming_verification_plan
                  (plist-get (che-session-tool-config execution)
                             :advertised-tools)))
    (dolist (tool '(programming_verification_run
                    programming_verification_read_result))
      (should-not (memq tool
                        (plist-get (che-session-tool-config execution)
                                   :advertised-tools))))
    (should-not
     (memq 'programming_compile_task
           (plist-get (che-session-tool-config execution) :advertised-tools)))
    (dolist (tool che-capability-programming-plan-tools)
      (unless (eq tool 'programming_plan_create)
        (should (memq tool
                      (plist-get (che-session-tool-config execution)
                                 :advertised-tools)))))
    (should-not (memq 'programming_plan_create
                      (plist-get (che-session-tool-config execution)
                                 :advertised-tools)))
    (should-not (che-work-plan-current ambient))))

(ert-deftest che-capability-created-plan-transition-is-immediately-callable ()
  "Plan creation exposes the lifecycle operation needed to close the plan."
  (che-test-with-temp-dir
   (let* ((che-session-directory temp-dir)
          (che-tool-forge--registry (make-hash-table :test 'eq))
          (che-approval-required-effects nil)
          (session (make-che-session :id "plan-lifecycle-menu" :created-at (current-time) :updated-at (current-time)))
          (che-tool-caller-current-session session)
          (che-tool-caller-current-state-session session))
     (che-capability-register-tools)
     (che-session-set-tool-config
      session
      (list :enabled-tools che-capability-programming-tools
            :advertised-tools che-capability-programming-base-tools))
     (let* ((created
             (che-capability-test--plan-call #'che-capability-programming-plan-create
              "Lifecycle"
              '(((id . "step") (title . "Implement")
                 (acceptance . "The dependency is available.")))))
            (plan-id (cdr (assoc 'id created)))
            (revision (cdr (assoc 'revision created)))
            (result
             (che-capability-test--execute-async
              `(:name "programming_plan_transition"
                :arguments
                (("plan_id" . ,plan-id)
                 ("revision" . ,revision)
                 ("item_id" . "step")
                 ("status" . "blocked")
                 ("blocker_reason" . "dependency unavailable")))
              session)))
       (should-not (string-match-p "unavailable for this turn" result))
       (should (eq 'blocked
                   (che-work-plan-status
                    (che-work-plan-current session))))))))

(ert-deftest che-capability-plan-mode-create-keeps-items-pending ()
  "Read-only Plan Mode never turns proposal creation into execution."
  (let* ((session (make-che-session :id "planning-only" :created-at (current-time) :updated-at (current-time)))
         (che-tool-caller-current-session session)
         (che-tool-caller-current-state-session session))
    (che-test-mode-mutate #'che-plan-mode-enter session)
    (che-capability-test--plan-call #'che-capability-programming-plan-create
     "Proposal"
     '(((id . "step") (title . "Propose")
        (acceptance . "The user can review it."))))
    (let ((plan (che-work-plan-current session)))
      (should (= 1 (che-work-plan-revision plan)))
      (should (eq 'pending
                  (che-work-plan-item-status
                   (car (che-work-plan-items plan))))))
    (dolist (tool che-capability-programming-execution-tools)
      (should-not (memq tool
                        (plist-get (che-session-tool-config session)
                                   :advertised-tools))))))

(ert-deftest che-capability-active-plan-advertises-execution-tools ()
  "A restored ordinary plan exposes mutation without another activation call."
  (che-test-with-temp-dir
   (let* ((session (make-che-session :id "active-plan-execution" :created-at (current-time) :updated-at (current-time)))
          (profile (che-agent-profile-resolve 'code)))
     (che-session-set-working-directory session temp-dir)
     (let ((plan
            (che-test-plan-mutate #'che-work-plan-create
             session "Plan"
             '(((id . "step") (title . "Implement")
                (acceptance . "Tests pass"))))))
       (che-test-plan-mutate #'che-work-plan-start-first-ready
        session (che-work-plan-id plan) (che-work-plan-revision plan)))
     (let ((config (che-agent-profile--effective-tool-config session profile)))
       (should-not (memq 'programming_plan_create
                         (plist-get config :advertised-tools)))
       (should (memq 'programming_plan_transition
                     (plist-get config :advertised-tools)))
       (dolist (tool che-capability-programming-execution-tools)
         (should (memq tool (plist-get config :advertised-tools))))
       (should (memq 'programming_verification_plan
                     (plist-get config :advertised-tools)))
       (dolist (tool '(programming_verification_run
                       programming_verification_read_result))
         (should-not (memq tool (plist-get config :advertised-tools))))
       (should-not (memq 'programming_compile_task
                         (plist-get config :advertised-tools)))))))

(ert-deftest che-capability-plan-keeps-the-frozen-route-target ()
  "Plan creation binds the executing route, not later live target selection."
  (let* ((session (make-che-session :id "frozen-plan-target" :created-at (current-time) :updated-at (current-time)))
         (che-tool-caller-current-session session)
         (che-tool-caller-current-state-session session)
         (che-tool-caller-current-route '(:target-id "target-frozen")))
    (che-session-metadata-set session 'activeWorkTargetId "target-live")
    (che-capability-test--plan-call #'che-capability-programming-plan-create
     "Frozen target plan"
     '(((id . "step") (title . "Implement")
        (acceptance . "The frozen target is retained."))))
    (should
     (equal "target-frozen"
            (che-work-plan--metadata-value
             (che-work-plan-current session) 'workTargetId)))))

(ert-deftest che-capability-plan-keeps-a-frozen-empty-route-target ()
  "An explicit target-free route cannot inherit later live selection."
  (let* ((session (make-che-session :id "frozen-empty-plan-target" :created-at (current-time) :updated-at (current-time)))
         (che-tool-caller-current-session session)
         (che-tool-caller-current-state-session session)
         (che-tool-caller-current-route '(:target-id nil)))
    (che-session-metadata-set session 'activeWorkTargetId "target-live")
    (che-capability-test--plan-call #'che-capability-programming-plan-create
     "Target-free plan"
     '(((id . "step") (title . "Inspect")
        (acceptance . "No target is invented."))))
    (should-not
     (che-work-plan--metadata-value
      (che-work-plan-current session) 'workTargetId))))

(ert-deftest che-capability-verification-tools-follow-resource-lifecycle ()
  "Provider menus expose plan, run and result tools only after their IDs exist."
  (che-test-with-temp-dir
   (let* ((che-code-verify--profiles (make-hash-table :test 'equal))
          (che-code-verify--profile-contexts (make-hash-table :test 'equal))
          (che-code-verify--results (make-hash-table :test 'equal))
          (session (make-che-session :id "verification-stage" :created-at (current-time) :updated-at (current-time)))
          (agent-profile (che-agent-profile-resolve 'code))
          (che-tool-caller-current-session session)
          (che-tool-caller-current-state-session session)
          (che-tool-caller-current-execution-context '(:task-id "task-a")))
     (che-session-set-working-directory session temp-dir)
     (che-session-metadata-set session 'activeTaskId "task-a")
     ;; A real execution session carries the code profile's tool contract, so
     ;; the verification staging below has a menu to narrow.
     (che-session-set-tool-config
      session
      (che-agent-profile--effective-tool-config session agent-profile))
     (let ((plan
            (che-test-plan-mutate #'che-work-plan-create
             session "Plan"
             '(((id . "step") (title . "Implement")
                (acceptance . "Tests pass"))))))
       (che-test-plan-mutate #'che-work-plan-start-first-ready
        session (che-work-plan-id plan) (che-work-plan-revision plan)))
     (with-temp-file (expand-file-name ".che-verification.json" temp-dir)
       (insert
        "{\"id\":\"fixture\",\"steps\":[{\"id\":\"test\","
        "\"kind\":\"test\",\"argv\":[\"sh\",\"test-one\",\"active\"],"
        "\"required\":true}]}"))
     (let ((advertised
            (plist-get
             (che-agent-profile--effective-tool-config session agent-profile)
             :advertised-tools)))
       (should (memq 'programming_verification_plan advertised))
       (should-not (memq 'programming_verification_run advertised))
       (should-not (memq 'programming_verification_read_result advertised)))
     (let ((activated
            (cdr
             (assoc 'tools
                    (che-capability-programming-capability-activate
                     "verification")))))
       (should (equal (append activated nil)
                      '(programming_verification_plan))))
     (let* ((planned
             (che-capability-programming-verification-plan temp-dir nil))
            (profile-id (cdr (assoc 'id planned))))
       (let ((advertised
              (plist-get
               (che-agent-profile--effective-tool-config session agent-profile)
               :advertised-tools)))
         (should (memq 'programming_verification_run advertised))
         (should-not (memq 'programming_verification_read_result advertised)))
       (let ((che-tool-caller-current-execution-context '(:task-id "task-b")))
         (should-not
          (memq 'programming_verification_run
                (plist-get
                 (che-agent-profile--effective-tool-config session agent-profile)
                 :advertised-tools)))
         (should-error
          (che-capability-programming-verification-run profile-id)))
       (puthash
        "verification-result"
        (che-code-verify-result-create
         :id "verification-result" :profile-id profile-id :status 'passed
         :session-id "verification-stage" :parent-task-id "task-a"
         :created-at 1)
        che-code-verify--results)
       (should
        (memq 'programming_verification_read_result
              (plist-get
               (che-agent-profile--effective-tool-config session agent-profile)
               :advertised-tools)))
       (let ((che-tool-caller-current-execution-context '(:task-id "task-b")))
         (should-error
          (che-capability-programming-verification-read-result
           "verification-result")))))))

(ert-deftest che-capability-verification-plan-uses-active-runtime-contract ()
  "Planning projects the active task's exact runtime command into its profile."
  (require 'che-code-verify)
  (require 'che-approval-guard)
  (che-test-with-temp-dir
   (let* ((che-code-verify--profiles (make-hash-table :test 'equal))
          (che-code-verify--profile-contexts (make-hash-table :test 'equal))
          (session (make-che-session :id "verification-contract-plan" :created-at (current-time) :updated-at (current-time)))
          (che-tool-caller-current-session session)
          (che-tool-caller-current-state-session session)
          (che-tool-caller-current-execution-context
           '(:task-id "task-contract")))
     (che-session-set-working-directory session temp-dir)
     (che-session-metadata-set session 'activeTaskId "task-contract")
     (with-temp-file (expand-file-name "test.js" temp-dir)
       (insert ""))
     (che-approval-guard-set-verification-contract
      session "task-contract" temp-dir
      '(("node" "test.js" "normalize")) "evaluation")
     (let* ((planned
             (che-capability-programming-verification-plan temp-dir nil))
            (steps (cdr (assoc 'steps planned))))
       (should (equal (cdr (assoc 'source planned)) "runtime-contract"))
       (should (= (length steps) 1))
       (should (equal (cdr (assoc 'argv (car steps)))
                      '("node" "test.js" "normalize")))))))

(ert-deftest che-capability-generic-compile-requires-an-empty-verification-plan ()
  "Generic commands are a durable fallback, never the first verification path."
  (che-test-with-temp-dir
   (let* ((session (make-che-session :id "verification-fallback" :created-at (current-time) :updated-at (current-time)))
          (profile (che-agent-profile-resolve 'code))
          (execution (copy-che-session session))
          (che-tool-caller-current-session execution)
          (che-tool-caller-current-state-session session)
          (che-tool-caller-current-execution-context
           '(:task-id "agent-task")))
     (che-session-set-working-directory session temp-dir)
     (che-session-metadata-set session 'activeTaskId "agent-task")
     (let ((plan
            (che-test-plan-mutate #'che-work-plan-create
             session "Plan"
             '(((id . "step") (title . "Implement")
                (acceptance . "Tests pass"))))))
       (che-test-plan-mutate #'che-work-plan-start-first-ready
        session (che-work-plan-id plan) (che-work-plan-revision plan)))
     (setf (che-session-tool-config execution)
           (che-agent-profile--effective-tool-config session profile))
     (let ((planned
            (che-capability-programming-verification-plan temp-dir nil)))
       (should-not (cdr (assoc 'steps planned))))
     (should
      (memq 'programming_compile_task
            (plist-get
             (che-agent-profile--effective-tool-config session profile)
             :advertised-tools)))
     (should-not
      (memq 'programming_verification_run
            (plist-get
             (che-agent-profile--effective-tool-config session profile)
             :advertised-tools)))
     (let ((che-tool-caller-current-execution-context
            '(:task-id "other-agent-task")))
       (should-not
        (memq 'programming_compile_task
              (plist-get
               (che-agent-profile--effective-tool-config session profile)
               :advertised-tools))))
     (let ((plan (che-work-plan-current session)))
       (che-test-plan-mutate #'che-work-plan-cancel
        session (che-work-plan-id plan) (che-work-plan-revision plan)))
     (should-not
      (memq 'programming_compile_task
            (plist-get
             (che-agent-profile--effective-tool-config session profile)
             :advertised-tools)))
     (let ((plan
            (che-test-plan-mutate #'che-work-plan-create
             session "Replacement plan"
             '(((id . "replacement") (title . "Implement replacement")
                (acceptance . "Tests pass"))))))
       (che-test-plan-mutate #'che-work-plan-start-first-ready
        session (che-work-plan-id plan) (che-work-plan-revision plan)))
     (with-temp-file (expand-file-name ".che-verification.json" temp-dir)
       (insert
        "{\"id\":\"fixture\",\"steps\":[{\"id\":\"test\","
        "\"kind\":\"test\",\"argv\":[\"sh\",\"test-one\",\"active\"],"
        "\"required\":true}]}"))
     (let ((planned
            (che-capability-programming-verification-plan temp-dir nil)))
       (should (cdr (assoc 'steps planned))))
     (should-not
      (memq 'programming_compile_task
            (plist-get
             (che-agent-profile--effective-tool-config session profile)
             :advertised-tools))))))

(ert-deftest che-capability-registers-complete-plan-tool-surface ()
  "The programming profile exposes every durable plan operation."
  (let ((che-tool-forge--registry (make-hash-table :test 'eq)))
    (che-capability-register-tools)
    (dolist (id '(programming_plan_mode_enter
                  programming_plan_create programming_plan_read
                  programming_plan_list
                  programming_plan_update programming_plan_submit
                  programming_plan_transition
                  programming_plan_resume programming_plan_cancel))
      (should (che-tool-forge-get id))
      (should (memq id che-capability-programming-tools)))
    (should-not (che-tool-forge-get 'programming_plan_mode))
    (should-not (che-tool-forge-get 'programming_plan_skip))))

(ert-deftest che-capability-plan-tools-advertise-native-item-schema ()
  "Plan calls expose item structure instead of asking for encoded JSON."
  (let ((che-tool-forge--registry (make-hash-table :test 'eq)))
    (che-capability-register-tools)
    (dolist (id '(programming_plan_create programming_plan_update))
      (let* ((tool (che-tool-forge-get id))
             (params (che-forged-tool-parameters tool))
             (items (seq-find (lambda (param)
                                (equal (plist-get param :name) "items"))
                              params))
             (schema (plist-get items :items))
             (required (cdr (assoc 'required schema))))
        (should items)
        (should (equal "array" (plist-get items :type)))
        (should (= 1 (plist-get items :min-items)))
        (should (equal '("title" "acceptance")
                       (append required nil)))
        (should-not (seq-find
                     (lambda (param)
                       (equal (plist-get param :name) "items_json"))
                     params))))))

(ert-deftest che-capability-progress-tools-advertise-native-evidence-schema ()
  "Plan and Goal progress accept Evidence IDs without encoded JSON."
  (let ((che-tool-forge--registry (make-hash-table :test 'eq)))
    (che-capability-register-tools)
    (dolist (id '(programming_plan_transition programming_goal_progress))
      (let* ((tool (che-tool-forge-get id))
             (params (che-forged-tool-parameters tool))
             (evidence (seq-find (lambda (param)
                                   (equal (plist-get param :name) "evidence"))
                                 params)))
        (should evidence)
        (should (equal "array" (plist-get evidence :type)))
        (should (equal "string"
                       (cdr (assoc 'type (plist-get evidence :items)))))
        (should-not (seq-find
                     (lambda (param)
                       (equal (plist-get param :name) "evidence_json"))
                     params))))
    (should (equal '("event-one" "verification-two")
                   (che-capability--native-string-list
                    ["event-one" "verification-two"] "evidence")))
    (should-error
     (che-capability--native-string-list
      '((id . "not-a-string")) "evidence"))))

(ert-deftest che-capability-verification-tools-advertise-native-changed-files ()
  "Review and verification take file paths as a native array."
  (let ((che-tool-forge--registry (make-hash-table :test 'eq)))
    (che-capability-register-tools)
    (dolist (id '(programming_review_repo_map
                  programming_verification_plan))
      (let* ((tool (che-tool-forge-get id))
             (params (che-forged-tool-parameters tool))
             (changed-files
              (seq-find (lambda (param)
                          (equal (plist-get param :name) "changed_files"))
                        params)))
        (should changed-files)
        (should (equal "array" (plist-get changed-files :type)))
        (should (equal "string"
                       (cdr (assoc 'type
                                   (plist-get changed-files :items)))))
        (should-not
         (seq-find (lambda (param)
                     (equal (plist-get param :name) "changed_files_json"))
                   params))))
    (should (equal '("src/a.c" "src/b.c")
                   (che-capability--native-string-list
                    ["src/a.c" "src/b.c"] "changed_files")))
    (should-error
     (che-capability--native-string-list
      "[\"src/a.c\"]" "changed_files"))))

(ert-deftest che-capability-plan-transition-advertises-serial-revisions ()
  "Dependent plan transitions cannot safely share an observed revision."
  (let ((che-tool-forge--registry (make-hash-table :test 'eq)))
    (che-capability-register-tools)
    (let ((description
           (che-forged-tool-description
            (che-tool-forge-get 'programming_plan_transition))))
      (should (string-match-p "Transitions are serial" description))
      (should (string-match-p "returned revision" description))
      (should (string-match-p "atomically starts" description))
      (should-not (string-match-p "then start the next pending" description))
      (let ((guidance (che-tool-caller--plan-usage-guidance
                       (list (che-tool-forge-get 'programming_plan_transition)))))
        (should (string-match-p "Completion atomically starts" guidance))
        (should-not (string-match-p "Then start the next" guidance))))))

(ert-deftest che-capability-plan-tools-front-load-minimal-planning ()
  "Initial and staged contracts avoid a rejected probe and narrative TODOs."
  (let ((che-tool-forge--registry (make-hash-table :test 'eq)))
    (che-capability-register-tools)
    (let ((activation
           (che-forged-tool-description
            (che-tool-forge-get 'programming_capability_activate)))
          (creation
           (che-forged-tool-description
            (che-tool-forge-get 'programming_plan_create))))
      (should (string-match-p "programming_plan_create is already visible"
                              activation))
      (should (string-match-p "starts the first item" activation))
      (should (string-match-p "starts atomically" creation))
      (should (string-match-p "remain pending for user approval" creation))
      (should (string-match-p "control points, not a transcript" creation))
      (should (string-match-p "Combine related edits" creation)))))

(ert-deftest che-capability-registers-bounded-goal-tool-surface ()
  "The Agent can unblock Goals but cannot resume operator pauses or clear them."
  (let ((che-tool-forge--registry (make-hash-table :test 'eq)))
    (che-capability-register-tools)
    (dolist (id '(programming_goal_create programming_goal_read
                  programming_goal_list programming_goal_progress
                  programming_goal_block programming_goal_unblock programming_goal_complete))
      (should (che-tool-forge-get id))
      (should (memq id che-capability-programming-tools)))
    (dolist (id '(programming_goal_pause programming_goal_resume
                  programming_goal_clear programming_goal_replace))
      (should-not (che-tool-forge-get id))
      (should-not (memq id che-capability-programming-tools)))))

(ert-deftest che-capability-goal-create-advertises-native-criteria ()
  "The model receives the same criterion fields accepted by the runtime."
  (let ((che-tool-forge--registry (make-hash-table :test 'eq)))
    (che-capability-register-tools)
    (let* ((tool (che-tool-forge-get 'programming_goal_create))
           (schema (che-tool-caller--json-schema tool))
           (properties (cdr (assoc 'properties schema)))
           (criteria (cdr (assoc "criteria" properties)))
           (items (cdr (assoc 'items criteria))))
      (should (equal "array" (cdr (assoc 'type criteria))))
      (should (equal ["title"] (cdr (assoc 'required items))))
      (should (equal "boolean" (cdr (assoc 'type
                                          (cdr (assoc "required"
                                                      (cdr (assoc 'properties items))))))))
      (dolist (name '("criteria_json" "constraints_json" "non_goals_json" "sources_json"))
        (should-not (assoc name properties)))
      (should (equal "array" (cdr (assoc 'type (cdr (assoc "constraints" properties)))))))))

(ert-deftest che-capability-goal-criteria-rejects-inexact-input-before-state ()
  "Encoded JSON, string criteria and unknown fields cannot create a Goal."
  (dolist (bad '("[{\"title\":\"Pass\"}]" ["Pass"] []
                 [(("title" . "Pass") ("required" . "yes"))]
                 [(("title" . "Pass") ("status" . "satisfied"))]
                 [(("title" . "Pass") (title . "duplicate"))]))
    (should-error (che-capability--native-goal-criteria bad)))
  (let ((accepted [(("title" . "Pass") ("required" . :json-false))]))
    (should (equal (append accepted nil)
                   (che-capability--native-goal-criteria accepted)))))

(ert-deftest che-capability-goal-tools-use-the-execution-session ()
  "Goal state follows the explicit execution session and structured contract."
  (che-test-with-temp-dir
   (let ((ambient (make-che-session :id "ambient-goal" :created-at (current-time) :updated-at (current-time)))
         (execution (make-che-session :id "execution-goal" :created-at (current-time) :updated-at (current-time))))
     (che-session-set-working-directory execution temp-dir)
     (let ((che--current-session ambient)
           (che-tool-caller-current-session execution)
           (che-tool-caller-current-state-session execution))
       (let ((record
              (che-capability-test--plan-call #'che-capability-programming-goal-create
               "Finish Goal mode"
               [(("id" . "tests") ("title" . "Tests pass"))]
               "All required tests have known evidence"
               ["Preserve scoped evidence"])))
         (should (equal "active" (cdr (assoc 'status record))))))
     (should (che-goal-current execution))
     (should-not (che-goal-current ambient)))))

(ert-deftest che-capability-agent-can-enter-but-not-approve-plan-mode ()
  "The Agent entry tool shares state with slash/UI and exposes no approval tool."
  (che-test-with-temp-dir
   (let ((ambient (make-che-session :id "ambient-plan-mode" :created-at (current-time) :updated-at (current-time)))
         (execution (make-che-session :id "execution-plan-mode" :created-at (current-time) :updated-at (current-time))))
     (let ((che--current-session ambient)
           (che-tool-caller-current-session execution)
           (che-tool-caller-current-state-session execution))
       (let ((record (che-capability-test--plan-call #'che-capability-programming-plan-mode-enter)))
         (should (equal "researching" (cdr (assoc 'status record))))))
     (should (che-plan-mode-active-p execution))
     (should-not (che-plan-mode-current ambient))
     (dolist (id '(programming_plan_mode_approve
                   programming_plan_mode_reject
                   programming_plan_mode_cancel))
       (should-not (che-tool-forge-get id))
       (should-not (memq id che-capability-programming-tools))))))

(ert-deftest che-capability-internal-work-state-does-not-require-approval ()
  "Plan and note bookkeeping is session state, not an external write."
  (let ((che-tool-forge--registry (make-hash-table :test 'eq)))
    (che-capability-register-tools)
    (dolist (id '(programming_capability_activate
                  programming_work_note_upsert
                  programming_work_note_resolve
                  programming_work_note_supersede
                  programming_work_note_archive
                  programming_work_note_delete
                  programming_goal_create
                  programming_goal_progress
                  programming_goal_block
                  programming_goal_unblock
                  programming_goal_complete
                  programming_plan_mode_enter
                  programming_plan_create
                  programming_plan_update
                  programming_plan_submit
                  programming_plan_transition
                  programming_plan_resume
                  programming_plan_cancel))
      (should-not (che-approval-tool-required-p
                   (che-tool-forge-get id))))
    ;; `programming_plan_mode` and `programming_plan_skip` were removed
    ;; with plan-mode enforcement.
    (should-not (che-tool-forge-get 'programming_plan_mode))
    (should-not (che-tool-forge-get 'programming_plan_skip))))

(ert-deftest che-capability-activation-leaves-a-menu-less-session-alone ()
  "Staging narrows a menu; it never invents one for a session without a contract.

A session with no `:enabled-tools' and no `:advertised-tools' shows every
registered tool.  Creating a menu there would hide every tool the stage
did not name -- the caller refuses what a menu does not list -- and that
is how one plan-create call left a session that could manage plans but
neither read code nor run a shell, looping on plan bookkeeping instead of
doing the work."
  (let ((che-tool-caller-current-session
         (make-che-session :id "no-menu-contract" :created-at (current-time) :updated-at (current-time)))
        (che-tool-caller-current-state-session nil))
    (che-capability--advertise-tools '(files_write files_replace))
    (should-not (plist-member
                 (che-session-tool-config che-tool-caller-current-session)
                 :advertised-tools)))
  ;; With a contract present, narrowing still happens.
  (let ((session (make-che-session
                  :id "menu-contract"
                  :tool-config '(:enabled-tools (files_read files_write)
                                 :advertised-tools (files_read)))))
    (let ((che-tool-caller-current-session session)
          (che-tool-caller-current-state-session nil))
      (che-capability--advertise-tools '(files_write))
      (should (equal (plist-get (che-session-tool-config session)
                                :advertised-tools)
                     '(files_read files_write))))))

(provide 'test-che-capability-packs)
;;; test-che-capability-packs.el ends here

(ert-deftest che-capability-successor-admission-menu-uses-new-task-before-publication ()
  (che-test-with-temp-dir
   (let* ((session (make-che-session :id "successor-menu"))
          (before nil))
     (che-session-metadata-set session 'activeTaskId "predecessor")
     (che-session-set-tool-config session (list :profile 'code))
     (che-test-plan-mutate #'che-work-plan-create
                          session "Old work" '(((id . "old") (title . "Old"))))
     (setq before (copy-tree (che-session-metadata session)))
     (let* ((prepared (che-agent-profile-prepare-config
                       (list :session session :task-id "successor" :provider 'deepseek
                             :model "deepseek-flash" :project-root temp-dir)))
            (execution (plist-get prepared :execution-session))
            (menu (plist-get (che-session-tool-config execution) :advertised-tools)))
       (should (memq 'programming_plan_create menu))
       (should-not (memq 'programming_plan_transition menu))
       (dolist (tool che-capability-programming-execution-tools)
         (should-not (memq tool menu)))
       (should (equal before (che-session-metadata session)))))))

(ert-deftest che-capability-default-plan-read-refuses-foreign-task-but-keeps-explicit-history ()
  (che-test-with-temp-dir
   (let* ((session (make-che-session :id "read-task-scope"))
          (che-tool-caller-current-session session)
          (che-tool-caller-current-state-session session)
          (che-tool-caller-current-execution-context '(:task-id "successor")))
     (che-session-metadata-set session 'activeTaskId "predecessor")
     (let ((old (che-test-plan-mutate #'che-work-plan-create
                 session "Historical" '(((id . "old") (title . "Old"))))))
       (should-error (che-capability-programming-plan-read))
       (should-error (che-capability-programming-plan-read ""))
       (should (equal (che-work-plan-id old)
                      (alist-get 'id (che-capability-programming-plan-read (che-work-plan-id old)))))))))


(ert-deftest che-capability-goal-unblock-advertises-native-evidence-and-transition ()
  "Unblocking has native evidence and only its declared menu transition."
  (let ((che-tool-forge--registry (make-hash-table :test 'eq)))
    (che-capability-register-tools)
    (let* ((tool (che-tool-forge-get 'programming_goal_unblock))
           (schema (che-tool-caller--json-schema tool))
           (props (alist-get 'properties schema))
           (evidence (cdr (assoc "evidence" props))))
      (should (equal "array" (alist-get 'type evidence)))
      (should (= 1 (alist-get 'minItems evidence)))
      (should (member "evidence" (append (alist-get 'required schema) nil)))
      (should (member "message" (append (alist-get 'required schema) nil)))
      (should (equal '(toolMenuVersion toolSchemas)
                     (che-run-capability-tool-allowed-fields 'programming_goal_unblock)))
      (should-not (che-tool-forge-get 'programming_goal_resume)))))

(ert-deftest che-capability-goal-unblock-uses-native-evidence-in-execution-session ()
  "Native evidence restores the execution Goal without touching ambient state."
  (che-test-with-temp-dir
   (let* ((execution (make-che-session :id "execution-unblock"))
          (ambient (make-che-session :id "ambient-unblock"))
          (che--current-session ambient)
          (che-tool-caller-current-session execution)
          (che-tool-caller-current-state-session execution)
          (che-work-plan-evidence-resolver-functions
           (list (lambda (session _task id)
                   (and (eq session execution) (equal id "test:ready"))))))
     (che-session-set-working-directory execution temp-dir)
     (let* ((record (che-capability-test--plan-call #'che-capability-programming-goal-create
                     "Complete work" [(("title" . "Complete actual work"))] "Known results"))
            (id (alist-get 'id record)))
       (che-capability-test--plan-call #'che-capability-programming-goal-block id 1 "Tool unavailable" "Tool succeeds")
       (let ((before (che-goal-to-alist (che-goal-current execution))))
         (should-error (che-capability-test--plan-call #'che-capability-programming-goal-unblock
                        id 2 "Tool succeeded" "[\"test:ready\"]"))
         (should (equal before (che-goal-to-alist (che-goal-current execution)))))
       (let ((after (che-capability-test--plan-call #'che-capability-programming-goal-unblock
                     id 2 "Tool succeeded" ["test:ready"])))
         (should (equal "active" (alist-get 'status after)))
         (should (= 3 (alist-get 'revision after)))
         (should-not (che-goal-current ambient)))))))


(ert-deftest che-capability-no-plan-coding-preserves-disabled-tools-and-no-state ()
  "Core visibility respects overlays and never creates a plan or background task."
  (let* ((session (make-che-session :id "direct-coding"
                                     :tool-config '(:disabled-tools (files_write))))
         (profile (che-agent-profile-resolve 'code))
         (before (copy-tree (che-session-metadata session)))
         (config (che-agent-profile--effective-tool-config session profile)))
    (should (memq 'process_run (plist-get config :advertised-tools)))
    (should (memq 'apply_patch (plist-get config :advertised-tools)))
    (should-not (memq 'files_write (plist-get config :advertised-tools)))
    (should-not (memq 'programming_compile_task (plist-get config :advertised-tools)))
    (setf (che-agent-profile-disabled-tools profile) '(apply_patch))
    (let ((narrowed (che-agent-profile--effective-tool-config session profile)))
      (should-not (memq 'files_write (plist-get narrowed :advertised-tools)))
      (should-not (memq 'apply_patch (plist-get narrowed :advertised-tools)))
      (should (memq 'process_run (plist-get narrowed :advertised-tools))))
    (should (equal before (che-session-metadata session)))
    (should-not (che-work-plan-current session))))

(ert-deftest che-capability-no-plan-coding-preserves-foreign-owner-barrier ()
  "Only a known terminal owner in the same Session is historical scope."
  (let* ((session (make-che-session :id "direct-successor"))
         (profile (che-agent-profile-resolve 'code))
         (plan (che-work-plan-create-record :id "prior-plan" :revision 5
                                           :status 'blocked :task-id "prior-task"))
         (owner (che-task-create :id "prior-task" :session-id "direct-successor" :status 'blocked)))
    (che-session-metadata-set session 'activeTaskId "new-task")
    (cl-letf (((symbol-function 'che-work-plan-current) (lambda (_s) plan))
              ((symbol-function 'che-task-get) (lambda (_id) owner)))
      (let ((config (che-agent-profile--effective-tool-config session profile)))
        (dolist (tool che-capability-programming-execution-tools)
          (should (memq tool (plist-get config :advertised-tools)))))
      (setf (che-task-status owner) 'running)
      (dolist (case '(live missing other-session))
        (pcase case
          ('missing (setq owner nil))
          ('other-session (setq owner (che-task-create :id "prior-task" :session-id "foreign" :status 'completed))))
        (let ((config (che-agent-profile--effective-tool-config session profile)))
          (dolist (tool che-capability-programming-execution-tools)
            (should-not (memq tool (plist-get config :advertised-tools)))))))))

(ert-deftest che-capability-no-plan-coding-preserves-applicable-blocked-plan ()
  "Opted-in blocked plans withhold mutation until their lifecycle is resolved."
  (let* ((session (make-che-session :id "blocked-coding"))
         (profile (che-agent-profile-resolve 'code))
         (plan (che-work-plan-create-record :id "current-plan" :revision 5
                                           :status 'blocked :task-id "current-task")))
    (che-session-metadata-set session 'activeTaskId "current-task")
    (cl-letf (((symbol-function 'che-work-plan-current) (lambda (_s) plan)))
      (let ((config (che-agent-profile--effective-tool-config session profile)))
        (dolist (tool che-capability-programming-execution-tools)
          (should-not (memq tool (plist-get config :advertised-tools))))
        (should (memq 'programming_plan_resume (plist-get config :advertised-tools)))))))
