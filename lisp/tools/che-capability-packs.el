;;; che-capability-packs.el --- Scoped capability packs for che -*- lexical-binding: t -*-

;; Copyright (C) 2026 che contributors

;; Author: che contributors
;; Keywords: chat, tools, capabilities

;; This file is not part of GNU Emacs.

;;; Commentary:

;; Emacs-first programming, office, and daily capability packs.  Profiles
;; use session tool overlays so each surface can advertise a relevant
;; subset of tools.

;;; Code:

(require 'cl-lib)
(require 'che-documentation)
(require 'che-web-search)
(require 'json)
(require 'seq)
(require 'subr-x)
(require 'url)
(require 'che-files)
(require 'che-agent-types)
(require 'che-agent-profile)
(require 'che-session)
(require 'che-tool-forge)
(require 'che-work)
(require 'che-work-plan)
(require 'che-goal)
(require 'che-plan-mode)

(defvar che-tool-caller-current-route)

(defvar che-capability-mail-drafts nil
  "Local mail draft records.  Sending is intentionally not implemented.")

(defconst che-capability-programming-base-tools
  '(programming_capability_activate
    programming_plan_create
    vcs_query
    files_read files_read_lines files_list files_grep open_file)
  "Initial inspection and optional-plan tools for ordinary programming.")

(defconst che-capability-programming-execution-tools
  '(files_write files_replace apply_patch
    process_run process_pipeline)
  "Core programming tools available without a plan or for an active item.")

(defconst che-capability-programming-verification-fallback-tools
  '(programming_compile_task)
  "Generic command tools exposed only after deterministic planning finds no check.")

(defconst che-capability-programming-background-task-tools
  '(programming_compile_task programming_task_output programming_task_await)
  "Complete authority for starting and observing background checks.")

(defconst che-capability-programming-exploration-tools
  '(programming_flymake_diagnostics
    programming_completion_at_point
    web_eww_read
    web_search
    emacs_buffers emacs_read_buffer emacs_imenu emacs_xref emacs_project)
  "Editor-semantic and external lookup tools activated when needed.")

(defconst che-capability-programming-verification-tools
  '(programming_verification_plan programming_verification_run
    programming_verification_read_result)
  "Complete programming authority for the verification lifecycle.")

(defconst che-capability-programming-verification-plan-tools
  '(programming_verification_plan)
  "Verification tools available before a profile handle exists.")

(defconst che-capability-programming-verification-run-tools
  '(programming_verification_run)
  "Verification tools available after planning returns a profile handle.")

(defconst che-capability-programming-verification-result-tools
  '(programming_verification_read_result)
  "Verification tools available after a run creates a result handle.")

(defconst che-capability-programming-work-note-tools
  '(programming_work_note_upsert programming_work_note_query
    programming_work_note_resolve programming_work_note_supersede
    programming_work_note_archive programming_work_note_delete)
  "Programming tools advertised for structured working notes.")

(defconst che-capability-programming-context-tools
  '(programming_context_inspect)
  "Programming tools advertised for scoped context inspection.")

(defconst che-capability-programming-workspace-tools
  '(vcs_workspace vcs_remote vcs_publish pr_publish pr_inspect pr_ready pr_threads pr_thread_reply pr_thread_resolve pr_checks
    pr_merge_inspect pr_merge pr_merge_status
    pr_workflow_inspect pr_workflow_rerun
    conversation_inspect conversation_comment conversation_comment_read)
  "Programming tools advertised for typed workspace and remote inspection.")

(defconst che-capability-programming-goal-tools
  '(programming_goal_create programming_goal_read programming_goal_list
    programming_goal_progress programming_goal_block programming_goal_unblock
    programming_goal_complete)
  "Programming tools advertised for durable Goal work.")

(defconst che-capability-programming-plan-tools
  '(programming_plan_mode_enter programming_plan_create programming_plan_read
    programming_plan_list programming_plan_update programming_plan_submit
    programming_plan_transition programming_plan_resume programming_plan_cancel)
  "Programming tools advertised for TODO plans and Plan Mode.")

(defconst che-capability-programming-delegation-tools
  '(subagent_run subagent_await subagent_list subagent_status subagent_cancel)
  "On-demand in-process delegation without external command-array authority.")

(defconst che-capability-programming-tool-groups
  `((exploration . ,che-capability-programming-exploration-tools)
    (background . ,che-capability-programming-verification-fallback-tools)
    (plan . ,che-capability-programming-plan-tools)
    (goal . ,che-capability-programming-goal-tools)
    (notes . ,che-capability-programming-work-note-tools)
    (verification . ,che-capability-programming-verification-tools)
    (context . ,che-capability-programming-context-tools)
    (workspace . ,che-capability-programming-workspace-tools)
    (delegation . ,che-capability-programming-delegation-tools))
  "On-demand programming tool groups keyed by activation name.")

(defconst che-capability-programming-tools
  (delete-dups
   (apply #'append
          (copy-sequence che-capability-programming-base-tools)
          (copy-sequence che-capability-programming-execution-tools)
          (copy-sequence che-capability-programming-background-task-tools)
          (mapcar (lambda (entry) (copy-sequence (cdr entry)))
                  che-capability-programming-tool-groups)))
  "Complete programming authority; only a stage-relevant subset is advertised.")

(defconst che-capability--work-plan-item-schema
  '((type . "object")
    (properties
     . (("id" . ((type . "string")
                  (description . "Stable item id used by dependencies.")))
        ("title" . ((type . "string")
                     (description . "One concrete implementation step.")))
        ("acceptance" . ((type . "string")
                          (description . "Observable evidence that completes this step.")))
        ("dependencies" . ((type . "array")
                            (description . "Ids of prerequisite items.")
                            (items . ((type . "string")))))))
    (required . ["title" "acceptance"])
    (additionalProperties . :json-false))
  "Provider schema for one durable work-plan item.")

(defconst che-capability-office-tools
  '(office_org_headlines
    office_org_agenda
    office_org_capture
    office_org_todo_update
    office_org_schedule
    office_dired_list
    office_dired_open
    office_dired_copy
    office_dired_mkdir
    office_dired_rename
    office_calc_eval
    office_calc_convert
    files_read files_read_lines open_file)
  "Tools exposed by the office profile.")

(defconst che-capability-daily-tools
  '(daily_calendar_today
    web_eww_read
    web_search
    daily_diary_read
    daily_diary_insert
    daily_notify
    daily_mail_draft_create
    daily_message_draft_buffer
    daily_mail_draft_list
    daily_mail_draft_delete)
  "Tools exposed by the daily profile.")

(defconst che-capability-review-tools
  '(vcs_query vcs_remote
    programming_review_diff
    programming_review_repo_map
    programming_flymake_diagnostics
    programming_verification_read_result
    files_read files_read_lines files_list files_grep open_file
    emacs_buffers emacs_read_buffer emacs_imenu emacs_xref emacs_project)
  "Read-only tools exposed by the review profile.")

(defun che-capability-register-profiles ()
  "Register the built-in capability packs as agent profiles."
  (dolist (entry
           `((code ,che-capability-programming-tools)
             (office ,che-capability-office-tools)
             (daily ,che-capability-daily-tools)
             (review ,che-capability-review-tools)))
    (che-agent-profile-register
     (che-agent-profile-create
      :id (car entry)
      :revision "1"
      :tools (cadr entry)
      :tools-specified-p t
      :source 'builtin)))
  (che-agent-profile-register
   (che-agent-profile-create
    :id 'all :revision "1" :source 'builtin))
  t)

(defun che-capability-profile-tools (profile)
  "Return tools for PROFILE."
  (pcase profile
    ('code che-capability-programming-tools)
    ('office che-capability-office-tools)
    ('daily che-capability-daily-tools)
    ('review che-capability-review-tools)
    ('all nil)
    (_ (error "Unknown capability profile: %s" profile))))

(defun che-capability--ordered-tool-union (&rest groups)
  "Return GROUPS as one stable duplicate-free tool list."
  (let (result)
    (dolist (group groups result)
      (dolist (tool group)
        (unless (memq tool result)
          (setq result (append result (list tool))))))))

(defun che-capability--verification-stage-tools (session)
  "Return verification tools whose prerequisite handles exist for SESSION."
  (let ((tools che-capability-programming-verification-plan-tools))
    (when (and session (require 'che-code-verify nil t))
      (let ((session-id (che-session-id session))
            (task-id (che-capability--verification-task-id session)))
        (when-let* ((profile
                     (che-code-verify-latest-profile-for-context
                      session-id task-id))
                    ((che-verification-profile-steps profile)))
          (setq tools
                (che-capability--ordered-tool-union
                 tools che-capability-programming-verification-run-tools)))
        (when (che-code-verify-latest-result-for-context session-id task-id)
          (setq tools
                (che-capability--ordered-tool-union
                 tools che-capability-programming-verification-result-tools)))))
    tools))

(defun che-capability-programming-tool-advertisement
    (session profile authorized-tools)
  "Select the stage-relevant programming tools for SESSION and PROFILE."
  (when (eq (che-agent-profile-id profile) 'code)
    (let* ((advertised
            (copy-sequence che-capability-programming-base-tools))
           (selected-plan (and session
                               (ignore-errors (che-work-plan-current session))))
           (plan selected-plan)
           (disabled (append (and session
                                  (plist-get (che-session-tool-config session) :disabled-tools))
                             (che-agent-profile-disabled-tools profile)))
           (_scope
            (when (and plan (che-work-plan-task-id plan)
                       (che-capability--verification-task-id session)
                       (not (equal (che-work-plan-task-id plan)
                                   (che-capability--verification-task-id session))))
              (setq plan nil)))
           (plan-mode (and session
                           (ignore-errors (che-plan-mode-active-p session))))
           (foreign-owner-blocked
            (and selected-plan (null plan)
                 (let ((owner (and (fboundp 'che-task-get)
                                   (che-task-get (che-work-plan-task-id selected-plan)))))
                   (not (and owner
                             (equal (che-task-session-id owner) (che-session-id session))
                             (che-task-terminal-p owner))))))
           (ordinary-execution
            (and (not plan-mode) (not foreign-owner-blocked)
                 (or (null plan)
                     (and (eq (che-work-plan-status plan) 'active)
                          (seq-some
                           (lambda (item)
                             (eq (che-work-plan-item-status item) 'in-progress))
                           (che-work-plan-items plan)))))))
      (when (or plan plan-mode)
        (setq advertised
              (che-capability--ordered-tool-union
               advertised che-capability-programming-plan-tools)))
      (when (and plan (eq (che-work-plan-status plan) 'active))
        (setq advertised (delq 'programming_plan_create advertised)))
      (when ordinary-execution
        (setq advertised
              (che-capability--ordered-tool-union
               advertised che-capability-programming-execution-tools
               (che-capability--verification-stage-tools session))))
      (when (and ordinary-execution
                 session
                 (che-capability--verification-fallback-authorized-p session))
        (setq advertised
              (che-capability--ordered-tool-union
               advertised
               che-capability-programming-verification-fallback-tools)))
      (when (and session (che-work-session-has-task-p session))
        (setq advertised
              (che-capability--ordered-tool-union
               advertised '(programming_task_output programming_task_await))))
      (when (and session (ignore-errors (che-goal-current session)))
        (setq advertised
              (che-capability--ordered-tool-union
               advertised che-capability-programming-goal-tools)))
      (list :advertised-tools
            (seq-filter (lambda (tool)
                          (and (memq tool authorized-tools)
                               (not (memq tool disabled))))
                        advertised)))))

(add-hook 'che-agent-profile-tool-advertisement-functions
          #'che-capability-programming-tool-advertisement)

(defun che-capability-apply-profile (session profile)
  "Apply capability PROFILE to SESSION using session tool overlays."
  (let ((tools (che-capability-profile-tools profile)))
    (che-session-set-tool-config
     session
     (if tools
         (list :profile profile :enabled-tools tools)
       (list :profile profile)))
    session))

(che-capability-register-profiles)

(defun che-capability--current-session ()
  "Return the current chat session for interactive profile commands."
  (or (and (boundp 'che-tool-caller-current-state-session)
           che-tool-caller-current-state-session)
      (and (boundp 'che-tool-caller-current-session)
           che-tool-caller-current-session)
      (and (boundp 'che--current-session) che--current-session)
      (error "No current chat session")))

(defun che-capability--execution-session ()
  "Return the ephemeral execution session used for provider tool menus."
  (or (and (boundp 'che-tool-caller-current-session)
           che-tool-caller-current-session)
      (and (boundp 'che--current-session) che--current-session)))

(defun che-capability--advertise-tools (tools)
  "Advertise authorized TOOLS for the remainder of the current agent run.

Staging only narrows a menu a session already owns.  A session with no
`:enabled-tools' and no `:advertised-tools' shows every registered tool,
so creating a menu here would not stage anything -- it would hide every
tool the stage did not name, and `che-tool-caller' refuses what a menu
does not list.  That is how a plan-create call once left a session that
could manage plans but neither read code nor run a shell."
  (when-let ((session (che-capability--execution-session)))
    (let ((config (copy-tree (che-session-tool-config session))))
      (when (or (plist-member config :advertised-tools)
                (plist-member config :enabled-tools))
        (let* ((enabled (plist-get config :enabled-tools))
               (disabled (plist-get config :disabled-tools))
               (current (if (plist-member config :advertised-tools)
                            (plist-get config :advertised-tools)
                          enabled))
               (allowed (seq-filter
                         (lambda (tool)
                           (and (or (not (plist-member config :enabled-tools))
                                    (memq tool enabled))
                                (not (memq tool disabled))))
                         tools))
               (advertised (che-capability--ordered-tool-union
                            current allowed)))
          (setf (che-session-tool-config session)
                (plist-put config :advertised-tools advertised))
          allowed)))))

(defun che-capability--unadvertise-tools (tools)
  "Remove TOOLS from the current run's provider-facing menu."
  (when-let ((session (che-capability--execution-session)))
    (let* ((config (copy-tree (che-session-tool-config session)))
           (current (plist-get config :advertised-tools)))
      (when current
        (setf (che-session-tool-config session)
              (plist-put
               config :advertised-tools
               (seq-remove (lambda (tool) (memq tool tools)) current)))))))

(defun che-capability-programming-capability-activate (capability)
  "Advertise the programming tool group named CAPABILITY for this run."
  (let* ((name (intern capability))
         (tools
          (if (eq name 'verification)
              (che-capability--verification-stage-tools
               (ignore-errors (che-capability--current-session)))
            (alist-get name che-capability-programming-tool-groups))))
    (unless tools
      (error "Unknown programming capability: %s" capability))
    (let ((advertised (che-capability--advertise-tools tools)))
      `((capability . ,capability)
        (tools . ,(vconcat advertised))))))

(defun che-capability--project-directory (&optional directory)
  "Return explicit DIRECTORY or the current session's project directory."
  (let* ((session (ignore-errors (che-capability--current-session)))
         (project (and session (che-session-working-directory session))))
    (file-name-as-directory
     (expand-file-name (or directory project default-directory)))))

;;;###autoload
(defun che-capability-profile-code (&optional session)
  "Apply the code capability profile to SESSION."
  (interactive)
  (che-capability-apply-profile
   (or session (che-capability--current-session))
   'code))

;;;###autoload
(defun che-capability-profile-office (&optional session)
  "Apply the office capability profile to SESSION."
  (interactive)
  (che-capability-apply-profile
   (or session (che-capability--current-session))
   'office))

;;;###autoload
(defun che-capability-profile-daily (&optional session)
  "Apply the daily capability profile to SESSION."
  (interactive)
  (che-capability-apply-profile
   (or session (che-capability--current-session))
   'daily))

(defun che-capability-programming-flymake-diagnostics ()
  "Return Flymake diagnostics for the current buffer when available."
  (if (not (fboundp 'flymake-diagnostics))
      "Flymake is unavailable."
    (let ((diagnostics (flymake-diagnostics (point-min) (point-max))))
      (if (null diagnostics)
          "No Flymake diagnostics."
        (string-join
         (mapcar (lambda (diag)
                   (format "%s:%s:%s %s"
                           (line-number-at-pos (flymake-diagnostic-beg diag))
                           (or (flymake-diagnostic-type diag) 'unknown)
                           (or (flymake-diagnostic-text diag) "")
                           (or (flymake-diagnostic-buffer diag)
                               (current-buffer))))
                 diagnostics)
         "\n")))))

(defun che-capability-programming-review-diff
    (project-root &optional base-revision)
  "Return a bounded read-only diff for PROJECT-ROOT from BASE-REVISION."
  (require 'che-code-review)
  (che-code-review-read-diff project-root base-revision))

(defun che-capability-programming-review-repo-map
    (project-root query &optional changed-files)
  "Return bounded repo-map evidence for QUERY in PROJECT-ROOT."
  (require 'che-code-review)
  (che-code-review-read-repo-map
   project-root query
   (che-capability--native-string-list changed-files "changed_files")))

(defun che-capability-programming-compile-task (command &optional directory)
  "Start compile/test COMMAND as a background task."
  (let ((task (che-work-task-start
               command (che-capability--project-directory directory))))
    (che-capability--advertise-tools
     '(programming_task_output programming_task_await))
    task))

(defun che-capability-programming-task-output (id &optional offset max-bytes)
  "Read structured output for compile/test task ID in the current session."
  (che-work-task-output id offset max-bytes))

(defun che-capability-programming-task-await-async
    (argv success error-callback)
  "Await a compile/test task from ARGV through the shared runtime."
  (che-work-task-await-async argv success error-callback))

(defun che-capability--json-string-list (value label)
  "Decode VALUE as a JSON string list named LABEL."
  (if (or (null value) (string-empty-p value))
      nil
    (let ((items (json-parse-string value :array-type 'list)))
      (unless (and (listp items) (cl-every #'stringp items))
        (error "%s must be a JSON string array" label))
      items)))

(defun che-capability--native-string-list (value label)
  "Validate native string array VALUE named LABEL."
  (let ((items
         (cond
          ((null value) nil)
          ((vectorp value) (append value nil))
          ((proper-list-p value) value)
          (t (error "%s must be an array of strings" label)))))
    (unless (cl-every #'stringp items)
      (error "%s must be an array of strings" label))
    items))

(defun che-capability--native-work-plan-items (value label)
  "Validate native work-plan item array VALUE named LABEL."
  (let ((items
         (cond
          ((vectorp value) (append value nil))
          ((proper-list-p value) value)
          (t (error "%s must be an array of plan item objects" label)))))
    (unless items
      (error "%s must contain at least one plan item" label))
    items))

(defun che-capability--verification-task-id (session)
  "Return the current Agent task identity for verification in SESSION."
  (or (and (boundp 'che-tool-caller-current-execution-context)
           (plist-get che-tool-caller-current-execution-context :task-id))
      (and session (che-session-metadata-get session 'activeTaskId))))

(defun che-capability--verification-fallback-authorized-p (session)
  "Return non-nil when SESSION may use generic verification commands."
  (let ((state (and session
                    (che-session-metadata-get
                     session 'programmingVerificationFallback))))
    (and state
         (equal (plist-get state :task-id)
                (che-capability--verification-task-id session)))))

(defun che-capability--set-verification-fallback (session profile)
  "Authorize generic verification in SESSION only when PROFILE has no steps."
  (if (che-verification-profile-steps profile)
      (che-session-metadata-set session 'programmingVerificationFallback nil)
    (che-session-metadata-set
     session 'programmingVerificationFallback
     (list :task-id (che-capability--verification-task-id session)
           :profile-id (che-verification-profile-id profile)))))

(defun che-capability-programming-verification-plan
    (project-root &optional changed-files)
  "Plan project verification without running it."
  (require 'che-code-verify)
  (require 'che-approval-guard)
  (let* ((session (che-capability--current-session))
         (context (che-capability--verification-context))
         (commands
          (che-approval-guard-verification-commands session project-root))
         (context
          (if commands
              (plist-put context :verification-commands commands)
            context))
         (profile
          (che-code-verify-plan
           project-root
           (che-capability--native-string-list
            changed-files "changed_files")
           context)))
    (che-capability--set-verification-fallback session profile)
    (if (che-verification-profile-steps profile)
        (progn
          (che-capability--unadvertise-tools
           che-capability-programming-verification-fallback-tools)
          (che-capability--advertise-tools
           che-capability-programming-verification-run-tools))
      (che-capability--advertise-tools
       che-capability-programming-verification-fallback-tools))
    (che-code-verify-profile-to-alist profile)))

(defun che-capability--verification-context ()
  "Return correlation fields for the current capability session."
  (let* ((session (ignore-errors (che-capability--current-session)))
         (source
          (and (boundp 'che-tool-caller-current-execution-context)
               che-tool-caller-current-execution-context))
         context)
    (dolist (key '(:session-id :turn-id :task-id :run-id :parent-id
                   :checkpoint-id :changed-files :preflight-fingerprints))
      (when (plist-member source key)
        (setq context (plist-put context key (plist-get source key)))))
    (when session
      (setq context
            (plist-put context :session-id (che-session-id session))))
    context))

(defun che-capability-programming-verification-run (profile-id)
  "Run cached verification PROFILE-ID synchronously."
  (require 'che-code-verify)
  (let* ((context (che-capability--verification-context))
         (profile (che-code-verify-get-profile profile-id)))
    (unless profile (error "Unknown verification profile: %s" profile-id))
    (unless (che-code-verify-profile-owned-p
             profile-id (plist-get context :session-id)
             (plist-get context :task-id))
      (error "Verification profile is not owned by the current session task: %s"
             profile-id))
    (let ((result (che-code-verify-run-sync profile context)))
      (che-capability--advertise-tools
       che-capability-programming-verification-result-tools)
      (che-code-verify-result-data result))))

(defun che-capability-programming-verification-run-async
    (argv success error-callback)
  "Run a verification profile from tool ARGV asynchronously."
  (require 'che-code-verify)
  (let* ((profile-id (car argv))
         (profile (che-code-verify-get-profile profile-id))
         (context (che-capability--verification-context)))
    (if (not profile)
        (progn
          (funcall error-callback
                   (format "Unknown verification profile: %s" profile-id))
          nil)
      (if (not (che-code-verify-profile-owned-p
                profile-id (plist-get context :session-id)
                (plist-get context :task-id)))
          (progn
            (funcall
             error-callback
             (format
              "Verification profile is not owned by the current session task: %s"
              profile-id))
            nil)
        (apply
         #'che-code-verify-run profile
         (append
          context
          (list :on-complete
                (lambda (result)
                  (che-capability--advertise-tools
                   che-capability-programming-verification-result-tools)
                  (funcall success
                           (che-code-verify-result-data result))))))))))

(defun che-capability-programming-verification-read-result (verification-id)
  "Read typed verification result VERIFICATION-ID."
  (require 'che-code-verify)
  (let* ((context (che-capability--verification-context))
         (result (che-code-verify-get verification-id)))
    (unless result
      (error "Unknown verification result: %s" verification-id))
    (unless (che-code-verify-result-owned-p
             result (plist-get context :session-id)
             (plist-get context :task-id))
      (error "Verification result is not owned by the current session task: %s"
             verification-id))
    (che-code-verify-result-data result)))

(defun che-capability--work-context-identity ()
  "Return current session and task identity for work-context tools."
  (let* ((session (che-capability--current-session))
         (context (and (boundp 'che-tool-caller-current-execution-context)
                       che-tool-caller-current-execution-context)))
    (list :session-id (che-session-id session)
          :task-id (plist-get context :task-id)
          :turn-id (plist-get context :turn-id)
          :project-root (che-session-working-directory session))))

(defun che-capability-programming-work-note-upsert
    (key kind value-json &optional expected-revision tags-json)
  "Create or update one structured working note."
  (require 'che-work-context)
  (let* ((identity (che-capability--work-context-identity))
         (session-id (plist-get identity :session-id))
         (task-id (plist-get identity :task-id))
         (value (json-parse-string value-json :object-type 'alist
                                   :array-type 'list :null-object nil
                                   :false-object :json-false))
         (tags (mapcar #'intern
                       (che-capability--json-string-list tags-json "tags_json"))))
    (che-work-note-to-alist
     (che-work-note-upsert
      session-id key value :expected-revision expected-revision
      :task-id task-id :kind (intern kind) :tags tags
      :scope (if task-id 'task 'session) :scope-id (or task-id session-id)
      :source-kind 'agent
      :source-id (format "turn:%s" (or (plist-get identity :turn-id) "unknown"))))))

(defun che-capability-programming-work-note-query (&optional kind tag)
  "Query current session working notes by optional KIND and TAG."
  (require 'che-work-context)
  (let* ((identity (che-capability--work-context-identity))
         (notes (che-work-note-list
                 (plist-get identity :session-id)
                 :task-id (plist-get identity :task-id)
                 :kind (and kind (not (string-empty-p kind)) (intern kind))
                 :tag (and tag (not (string-empty-p tag)) (intern tag))
                 :status 'active)))
    (vconcat (mapcar #'che-work-note-to-alist notes))))

(defun che-capability-programming-work-note-archive (note-id revision)
  "Archive NOTE-ID at REVISION."
  (require 'che-work-context)
  (let ((identity (che-capability--work-context-identity)))
    (che-work-note-to-alist
     (che-work-note-set-status
      (plist-get identity :session-id) note-id revision 'archived))))

(defun che-capability-programming-work-note-resolve (note-id revision)
  "Resolve NOTE-ID at REVISION."
  (require 'che-work-context)
  (let ((identity (che-capability--work-context-identity)))
    (che-work-note-to-alist
     (che-work-note-resolve
      (plist-get identity :session-id) note-id revision))))

(defun che-capability-programming-work-note-supersede
    (note-id revision key value-json &optional kind tags-json)
  "Replace NOTE-ID with a distinct note derived from VALUE-JSON."
  (require 'che-work-context)
  (let* ((identity (che-capability--work-context-identity))
         (value (json-parse-string value-json :object-type 'alist
                                   :array-type 'list :null-object nil
                                   :false-object :json-false))
         (tags (mapcar #'intern
                       (che-capability--json-string-list tags-json "tags_json"))))
    (che-work-note-to-alist
     (che-work-note-supersede
      (plist-get identity :session-id) note-id revision key value
      :kind (and kind (not (string-empty-p kind)) (intern kind))
      :tags tags :source-kind 'agent
      :source-id (format "turn:%s"
                         (or (plist-get identity :turn-id) "unknown"))))))

(defun che-capability-programming-work-note-delete (note-id revision)
  "Delete NOTE-ID at REVISION."
  (require 'che-work-context)
  (let ((identity (che-capability--work-context-identity)))
    `((id . ,note-id)
      (deleted . ,(che-work-note-delete
                   (plist-get identity :session-id) note-id revision)))))

(defun che-capability-programming-context-inspect (&optional target-path)
  "Inspect scoped project instruction sources for TARGET-PATH."
  (require 'che-project)
  (let* ((identity (che-capability--work-context-identity))
         (project (or (plist-get identity :project-root) default-directory))
         (candidate (expand-file-name (or target-path project)))
         (target (if (file-regular-p candidate)
                     (file-name-directory candidate)
                   candidate)))
    (unless (che-work-context--inside-p target project)
      (error "Context target is outside the current project: %s" target))
    (let ((graph (che-project-instruction-graph target)))
      `((projectRoot . ,(plist-get graph :project-root))
        (sources . ,(vconcat
                      (mapcar
                       (lambda (fragment)
                         `((id . ,(che-context-fragment-id fragment))
                           (path . ,(che-context-fragment-source-path fragment))
                           (scope . ,(symbol-name
                                      (che-context-fragment-scope fragment)))
                           (scopeId . ,(che-context-fragment-scope-id fragment))
                           (digest . ,(che-context-fragment-digest fragment))))
                       (plist-get graph :fragments))))
        (diagnostics . ,(vconcat (plist-get graph :diagnostics)))))))

(defun che-capability--work-plan-session ()
  "Return the current execution session for plan tools."
  (or (che-capability--current-session)
      (error "A current session is required")))

(defun che-capability--native-goal-criteria (value)
  "Validate native Goal criterion array VALUE before creating durable state."
  (let ((items (cond ((vectorp value) (append value nil))
                     ((proper-list-p value) value)
                     (t (error "criteria must be an array of criterion objects")))))
    (unless (and items (<= (length items) che-goal-max-criteria))
      (error "criteria must contain 1..%d objects" che-goal-max-criteria))
    (dolist (item items)
      (unless (and (proper-list-p item) item
                   (cl-every #'consp item)
                   (cl-every (lambda (field)
                               (member (format "%s" (car field))
                                       '("id" "title" "required"))) item)
                   (= (length item)
                      (length (delete-dups (mapcar (lambda (field)
                                                    (format "%s" (car field))) item))))
                   (che-goal--bounded-text-p (che-goal--get item 'title) t)
                   (or (not (or (assq 'id item) (assoc "id" item)))
                       (che-goal--bounded-text-p (che-goal--get item 'id) t))
                   (or (not (or (assq 'required item) (assoc "required" item)))
                       (memq (che-goal--get item 'required) '(t :json-false))))
        (error "Each criterion requires title, optional id and boolean required")))
    items))

(defun che-capability-programming-goal-create (argv success error-callback)
  "Commit a Goal contract from ARGV and report only its committed result."
  (cl-destructuring-bind (objective criteria stopping-condition &optional constraints non-goals sources) argv
    (let ((criteria (che-capability--native-goal-criteria criteria))
          (constraints (che-capability--native-string-list constraints "constraints"))
          (non-goals (che-capability--native-string-list non-goals "non_goals"))
          (sources (che-capability--native-string-list sources "sources"))
          (session (che-capability--work-plan-session)))
      (che-capability--state-async
       session
       (lambda (continue)
         (che-goal-create session objective criteria stopping-condition
                          :constraints constraints :non-goals non-goals :sources sources
                          :project-root (che-session-working-directory session)
                          :committed-continuation continue))
       success error-callback nil #'che-goal-to-alist))))

(defun che-capability-programming-goal-read (&optional goal-id)
  "Read GOAL-ID or the selected Goal."
  (let* ((session (che-capability--work-plan-session))
         (goal (if (and goal-id (not (string-empty-p goal-id)))
                   (che-goal-find session goal-id)
                 (che-goal-current session))))
    (if goal (che-goal-to-alist goal)
      (error "Goal not found"))))

(defun che-capability-programming-goal-list ()
  "List bounded durable Goal history for the current session."
  (vconcat
   (mapcar #'che-goal-to-alist
           (che-goal-list (che-capability--work-plan-session)))))

(defun che-capability-programming-goal-progress (argv success error-callback)
  "Commit Goal progress using the observed revision in ARGV."
  (cl-destructuring-bind (goal-id revision &optional checkpoint message criterion-id evidence plan-id task-id) argv
    (let ((evidence (che-capability--native-string-list evidence "evidence"))
          (session (che-capability--work-plan-session)))
      (che-capability--state-async
       session (lambda (continue)
                 (che-goal-progress session goal-id revision
                                    :checkpoint checkpoint :message message
                                    :criterion-id criterion-id :evidence evidence
                                    :plan-id plan-id :task-id task-id
                                    :committed-continuation continue))
       success error-callback nil #'che-goal-to-alist))))

(defun che-capability-programming-goal-block (argv success error-callback)
  "Commit a Goal blocker and report it after ACK."
  (cl-destructuring-bind (goal-id revision reason unblock-condition) argv
    (let ((session (che-capability--work-plan-session)))
      (che-capability--state-async
       session (lambda (continue)
                 (che-goal-block session goal-id revision reason unblock-condition continue))
       success error-callback nil #'che-goal-to-alist))))

(defun che-capability-programming-goal-unblock (argv success error-callback)
  "Commit an evidenced Goal unblock and report it after ACK."
  (cl-destructuring-bind (goal-id revision message evidence) argv
    (let ((session (che-capability--work-plan-session))
          (evidence (che-capability--native-string-list evidence "evidence")))
      (che-capability--state-async
       session (lambda (continue)
                 (che-goal-unblock session goal-id revision message evidence continue))
       success error-callback nil #'che-goal-to-alist))))

(defun che-capability-programming-goal-complete (argv success error-callback)
  "Commit Goal completion only after deterministic evidence verification."
  (cl-destructuring-bind (goal-id revision) argv
    (let ((session (che-capability--work-plan-session)))
      (che-capability--state-async
       session (lambda (continue)
                 (che-goal-complete session goal-id revision continue))
       success error-callback nil #'che-goal-to-alist))))

(defun che-capability--state-async (session start success error-callback &optional after-commit formatter)
  "Run START with an ACK-only result callback and return owned cancellation."
  (let (cancelled handle)
    (setq handle
          (funcall start
                   (lambda (plan)
                     (unless cancelled
                       (when after-commit (funcall after-commit plan))
                       (funcall success (funcall (or formatter #'che-work-plan-to-alist) plan))))))
    (when (che-session-store-handle-p handle)
      (che-session-store-handle-then
       handle
       (lambda (settled)
         (when (and (not cancelled)
                    (or (not (che-session-store-handle-committed-p settled))
                        (che-session-store-handle-reason settled)))
           (funcall error-callback
                    (format "State commit %s: %s"
                            (che-session-store-handle-status settled)
                            (or (che-session-store-handle-reason settled) "not committed")))))))
    (lambda ()
      (setq cancelled t)
      (when (and (che-session-store-handle-p handle)
                 (not (che-session-store-handle-done-p handle)))
        (che-session-store-cancel (che-session-storage session) handle)))))

(defun che-capability-programming-plan-create (argv success error-callback)
  "Commit a Plan from ARGV, then update menus and report the committed Plan."
  (cl-destructuring-bind (objective items) argv
    (let* ((items (che-capability--native-work-plan-items items "items"))
           (session (che-capability--work-plan-session))
           (execution (che-capability--execution-session))
           (target (plist-get che-tool-caller-current-route :target-id))
           (planning (when-let ((mode (che-plan-mode--guard-state session)))
                       (che-plan-mode-state-enabled mode))))
      (che-capability--state-async
       session
       (lambda (continue)
         (che-work-plan-create session objective items :work-target-id target
                               :start-first-ready (not planning)
                               :committed-continuation continue))
       success error-callback
       (lambda (_plan)
         (let ((che-tool-caller-current-session execution))
           (che-capability--advertise-tools che-capability-programming-plan-tools)
           (che-capability--unadvertise-tools '(programming_plan_create))
           (unless planning
             (che-capability--advertise-tools
              (che-capability--ordered-tool-union
               che-capability-programming-execution-tools
               che-capability-programming-verification-plan-tools)))))))))

(defun che-capability-programming-plan-read (&optional plan-id)
  "Read PLAN-ID or the selected work plan."
  (let* ((session (che-capability--work-plan-session))
         (plan (if (and plan-id (not (string-empty-p plan-id)))
                   (che-work-plan-find session plan-id)
                 (che-work-plan-current session))))
    (when (and plan (or (null plan-id) (string-empty-p plan-id))
               (che-work-plan-task-id plan)
               (che-capability--verification-task-id session)
               (not (equal (che-work-plan-task-id plan)
                           (che-capability--verification-task-id session))))
      (error "No Plan for current Task %s; selected Plan belongs to Task %s. Create a Plan for this Task; historical Plans remain readable by explicit ID and cannot transfer ownership"
             (che-capability--verification-task-id session)
             (che-work-plan-task-id plan)))
    (if plan (che-work-plan-to-alist plan)
      (error "Work plan not found"))))

(defun che-capability-programming-plan-list ()
  "List bounded durable plans for the current session."
  (vconcat
   (mapcar #'che-work-plan-to-alist
           (che-work-plan-list (che-capability--work-plan-session)))))

(defun che-capability-programming-plan-update (argv success error-callback)
  "Commit a Plan future update from ARGV."
  (cl-destructuring-bind (plan-id revision items &optional objective) argv
    (let ((session (che-capability--work-plan-session))
          (items (che-capability--native-work-plan-items items "items")))
      (che-capability--state-async
       session (lambda (continue)
                 (che-work-plan-update-future session plan-id revision items
                                             :objective objective :committed-continuation continue))
       success error-callback))))

(defun che-capability-programming-plan-submit (argv success error-callback)
  "Commit a proposal submission; Agent tools cannot approve it."
  (cl-destructuring-bind (plan-id revision) argv
    (let ((session (che-capability--work-plan-session)))
      (che-capability--state-async
       session (lambda (continue) (che-plan-mode-submit session plan-id revision continue))
       success error-callback nil #'che-plan-mode-to-alist))))

(defun che-capability-programming-plan-mode-enter (argv success error-callback)
  "Commit explicitly requested read-only Mode entry from the native tool."
  (unless (null argv) (error "Plan Mode entry takes no arguments"))
  (let ((session (che-capability--work-plan-session)))
    (che-capability--state-async
     session (lambda (continue) (che-plan-mode-enter session continue))
     success error-callback nil #'che-plan-mode-to-alist)))

(defun che-capability-programming-plan-transition (argv success error-callback)
  "Commit an item transition from ARGV."
  (cl-destructuring-bind (plan-id revision item-id status &optional evidence blocker-reason) argv
    (let ((session (che-capability--work-plan-session))
          (evidence (che-capability--native-string-list evidence "evidence")))
      (che-capability--state-async
       session (lambda (continue)
                 (che-work-plan-transition-item session plan-id revision item-id (intern status)
                                                :evidence evidence :blocker-reason blocker-reason
                                                :committed-continuation continue))
       success error-callback))))

(defun che-capability-programming-plan-resume (argv success error-callback)
  "Commit a Plan resumption from ARGV."
  (cl-destructuring-bind (plan-id revision) argv
    (let ((session (che-capability--work-plan-session)))
      (che-capability--state-async
       session (lambda (continue) (che-work-plan-resume session plan-id revision continue))
       success error-callback))))

(defun che-capability-programming-plan-cancel (argv success error-callback)
  "Commit Plan cancellation from ARGV."
  (cl-destructuring-bind (plan-id revision) argv
    (let ((session (che-capability--work-plan-session)))
      (che-capability--state-async
       session (lambda (continue) (che-work-plan-cancel session plan-id revision continue))
       success error-callback))))

(defun che-capability-programming-completion-at-point
    (path line column &optional limit)
  "Return completion candidates at PATH LINE and COLUMN."
  (let* ((safe (che-files--safe-path-p path))
         (existing (get-file-buffer safe))
         (buffer (find-file-noselect safe))
         result)
    (unwind-protect
        (with-current-buffer buffer
          (save-excursion
            (goto-char (point-min))
            (forward-line (max 0 (1- line)))
            (move-to-column (max 0 column))
            (let ((completion
                   (run-hook-with-args-until-success
                    'completion-at-point-functions)))
              (unless (and (listp completion)
                           (integer-or-marker-p (nth 0 completion))
                           (integer-or-marker-p (nth 1 completion)))
                (error "No completion source at %s:%d:%d"
                       safe line column))
              (let* ((start (nth 0 completion))
                     (end (nth 1 completion))
                     (collection (nth 2 completion))
                     (properties (nthcdr 3 completion))
                     (predicate (plist-get properties :predicate))
                     (prefix (buffer-substring-no-properties start end))
                     (candidates
                      (all-completions prefix collection predicate)))
                (setq result
                      `((path . ,safe)
                        (line . ,line)
                        (column . ,column)
                        (prefix . ,prefix)
                        (candidates
                         . ,(seq-take candidates (or limit 100)))))))))
      (when (and (not existing) (buffer-live-p buffer)
                 (not (buffer-modified-p buffer)))
        (kill-buffer buffer)))
    result))

(defun che-capability-web-eww-read (_url &optional _max-chars)
  "Refuse synchronous document retrieval; native tools use the async worker."
  (error "Documentation reads require the asynchronous tool path"))

(defun che-capability-web-eww-read-async (argv success error-callback)
  "Read anonymous HTTPS documentation in an owned cancellable child."
  (che-documentation-read-async argv success error-callback))

(defun che-capability-web-search (&rest _args)
  "Refuse a synchronous search entry; use the native asynchronous runner."
  (error "Web search requires asynchronous execution"))

(defun che-capability-office-org-headlines (path)
  "Return Org headlines from PATH."
  (let ((safe (che-files--safe-path-p path))
        headlines)
    (with-temp-buffer
      (insert-file-contents safe)
      (goto-char (point-min))
      (while (re-search-forward "^\\(\\*+\\)[ \t]+\\(.*\\)$" nil t)
        (push `((level . ,(length (match-string 1)))
                (title . ,(match-string 2))
                (line . ,(line-number-at-pos)))
              headlines)))
    (nreverse headlines)))

(defun che-capability--org-paths (paths-json)
  "Decode and validate Org file PATHS-JSON."
  (let* ((json-array-type 'list)
         (paths (json-read-from-string paths-json)))
    (unless (and (listp paths) (cl-every #'stringp paths))
      (error "Org paths must be a JSON string array"))
    (mapcar #'che-files--safe-path-p paths)))

(defun che-capability-office-org-agenda (paths-json &optional date)
  "Return TODO, schedule, and deadline entries from PATHS-JSON.
When DATE is non-nil, keep entries whose timestamp contains DATE."
  (require 'org)
  (require 'org-element)
  (let (entries)
    (dolist (path (che-capability--org-paths paths-json))
      (with-temp-buffer
        (insert-file-contents path)
        (org-mode)
        (org-element-map (org-element-parse-buffer) 'headline
          (lambda (headline)
            (let* ((todo (org-element-property :todo-keyword headline))
                   (scheduled (org-element-property :scheduled headline))
                   (deadline (org-element-property :deadline headline))
                   (scheduled-text
                    (and scheduled
                         (org-element-property :raw-value scheduled)))
                   (deadline-text
                    (and deadline
                         (org-element-property :raw-value deadline))))
              (when (and (or todo scheduled deadline)
                         (or (null date)
                             (string-match-p
                              (regexp-quote date)
                              (concat (or scheduled-text "") " "
                                      (or deadline-text "")))))
                (push `((path . ,path)
                        (line . ,(line-number-at-pos
                                  (org-element-property :begin headline)))
                        (title . ,(org-element-property :raw-value headline))
                        (todo . ,todo)
                        (scheduled . ,scheduled-text)
                        (deadline . ,deadline-text))
                      entries)))))))
    (nreverse entries)))

(defun che-capability-office-org-capture
    (path title &optional body status)
  "Append an Org heading with TITLE, BODY, and optional STATUS to PATH."
  (let ((safe (che-files--safe-path-p path)))
    (with-temp-buffer
      (when (file-exists-p safe)
        (insert-file-contents safe))
      (goto-char (point-max))
      (unless (or (bobp) (eq (char-before) ?\n))
        (insert "\n"))
      (insert "* "
              (if (and status (not (string-empty-p status)))
                  (concat status " ")
                "")
              title "\n")
      (when (and body (not (string-empty-p body)))
        (insert body "\n"))
      (write-region (point-min) (point-max) safe nil 'silent))
    `((path . ,safe) (title . ,title) (captured . t))))

(defun che-capability--org-find-heading (title)
  "Move point to exact Org heading TITLE."
  (goto-char (point-min))
  (unless (re-search-forward
           (format "^\\*+[ \t]+\\(?:[[:upper:]][[:upper:]_-]*[ \t]+\\)?%s[ \t]*$"
                   (regexp-quote title))
           nil t)
    (error "Org heading not found: %s" title))
  (beginning-of-line))

(defun che-capability-office-org-todo-update (path title status)
  "Set Org heading TITLE in PATH to TODO STATUS."
  (require 'org)
  (let ((safe (che-files--safe-path-p path))
        (org-log-done nil))
    (with-current-buffer (find-file-noselect safe)
      (org-mode)
      (save-excursion
        (che-capability--org-find-heading title)
        (org-todo status)
        (save-buffer)))
    `((path . ,safe) (title . ,title) (status . ,status))))

(defun che-capability-office-org-schedule (path title date)
  "Schedule Org heading TITLE in PATH for DATE."
  (require 'org)
  (let ((safe (che-files--safe-path-p path)))
    (with-current-buffer (find-file-noselect safe)
      (org-mode)
      (save-excursion
        (che-capability--org-find-heading title)
        (org-schedule nil date)
        (save-buffer)))
    `((path . ,safe) (title . ,title) (scheduled . ,date))))

(defun che-capability-office-dired-list (directory)
  "Return a Dired-style listing for DIRECTORY."
  (let ((safe (che-files--safe-path-p directory)))
    (mapcar (lambda (name)
              (let ((path (expand-file-name name safe)))
                `((name . ,name)
                  (type . ,(if (file-directory-p path) "directory" "file")))))
            (directory-files safe nil directory-files-no-dot-files-regexp))))

(defun che-capability-office-dired-open (path)
  "Open PATH in an Emacs file or Dired buffer."
  (let* ((safe (che-files--safe-path-p path))
         (buffer (find-file-noselect safe)))
    `((path . ,safe)
      (buffer . ,(buffer-name buffer))
      (mode . ,(symbol-name
                (buffer-local-value 'major-mode buffer))))))

(defun che-capability-office-dired-copy (source target)
  "Copy SOURCE to TARGET without overwriting."
  (let ((from (che-files--safe-path-p source))
        (to (che-files--safe-path-p target)))
    (if (file-directory-p from)
        (copy-directory from to nil nil nil)
      (copy-file from to nil))
    `((source . ,from) (target . ,to) (copied . t))))

(defun che-capability-office-dired-mkdir (directory)
  "Create DIRECTORY after approval."
  (let ((safe (che-files--safe-path-p directory)))
    (make-directory safe t)
    `((path . ,safe) (created . t))))

(defun che-capability-office-dired-rename (source target)
  "Rename SOURCE to TARGET after approval."
  (let ((from (che-files--safe-path-p source))
        (to (che-files--safe-path-p target)))
    (rename-file from to)
    `((source . ,from) (target . ,to) (renamed . t))))

(defun che-capability-office-calc-eval (expression)
  "Evaluate pure Calc EXPRESSION."
  (require 'calc)
  (calc-eval expression))

(defun che-capability-office-calc-convert (value target-unit)
  "Convert Calc VALUE to TARGET-UNIT."
  (require 'calc)
  (require 'calc-units)
  (math-format-value
   (math-convert-units
    (math-read-expr value)
    (math-read-expr target-unit))))

(defun che-capability-daily-calendar-today ()
  "Return today's date in calendar-friendly form."
  `((date . ,(format-time-string "%Y-%m-%d"))
    (weekday . ,(format-time-string "%A"))))

(defun che-capability-daily-diary-read (&optional path)
  "Read diary file PATH or `diary-file'."
  (let ((file (che-files--safe-path-p
               (or path (bound-and-true-p diary-file)))))
    (with-temp-buffer
      (insert-file-contents file)
      (buffer-string))))

(defun che-capability-daily-diary-insert (entry &optional path)
  "Append diary ENTRY to PATH or `diary-file'."
  (let ((file (che-files--safe-path-p
               (or path (bound-and-true-p diary-file)))))
    (write-region (concat entry "\n") nil file 'append 'silent)
    `((path . ,file) (inserted . t))))

(defun che-capability-daily-notify (title body)
  "Send or record a local notification with TITLE and BODY."
  (if (fboundp 'notifications-notify)
      (notifications-notify :title title :body body)
    (message "%s: %s" title body))
  `((title . ,title) (body . ,body) (notified . t)))

(defun che-capability-daily-mail-draft-create (to subject body)
  "Create a local mail draft.  This never sends mail."
  (let ((draft `((id . ,(che-session-new-message-id "mail-draft"))
                 (to . ,to)
                 (subject . ,subject)
                 (body . ,body)
                 (status . "draft"))))
    (push draft che-capability-mail-drafts)
    draft))

(defun che-capability-daily-message-draft-buffer (to subject body)
  "Create an unsent `message-mode' draft buffer."
  (require 'message)
  (let* ((draft (che-capability-daily-mail-draft-create
                 to subject body))
         (buffer (generate-new-buffer
                  (format "*che-draft-%s*"
                          (cdr (assoc 'id draft))))))
    (with-current-buffer buffer
      (message-mode)
      (insert (format "To: %s\nSubject: %s\n\n%s"
                      to subject body))
      (goto-char (point-min)))
    (append draft `((buffer . ,(buffer-name buffer))))))

(defun che-capability-daily-mail-draft-list ()
  "List local mail drafts."
  (nreverse (copy-tree che-capability-mail-drafts)))

(defun che-capability-daily-mail-draft-delete (id)
  "Delete local mail draft ID."
  (setq che-capability-mail-drafts
        (cl-remove id che-capability-mail-drafts
                   :key (lambda (draft) (cdr (assoc 'id draft)))
                   :test #'equal))
  `((id . ,id) (deleted . t)))

(defun che-capability--register-tool
    (id name description parameters fn sensitivity effects
        &optional async-fn)
  "Register one capability tool."
  (che-tool-forge-register
   (make-che-forged-tool
    :id id
    :name name
    :description description
    :language 'elisp
    :parameters parameters
    :owner 'capability-packs
    :sensitivity sensitivity
    :effects effects
    :compiled-function fn
    :async-function async-fn
    :is-active t
    :usage-count 0)))

(defun che-capability-register-tools ()
  "Register programming, office, and daily capability tools."
  (che-capability--register-tool
   'programming_capability_activate "Programming Capability Activate"
   (concat "Call this tool alone to expose a stage group for the next request. "
           "Use delegation for an independent child Session; subagent_run can "
           "select its working_directory without replacing your workspace. "
           "Use workspace for owned worktrees, remote/publication operations "
           "and PR inspection: pr_inspect, pr_threads, pr_checks, pr_merge_inspect, pr_merge, pr_merge_status and workflow tools. "
           "programming_plan_create is "
           "already visible and starts the first item for ordinary coding; "
           "activate plan only for read-only Plan Mode or lifecycle operations "
           "before a plan exists. Use background only for an explicitly "
           "requested generic background command, exploration for editor "
           "semantics or web lookup, and goal only when explicitly requested. "
           "Ordinary coding already exposes core file edits and typed processes "
           "without a plan; optional plans organize durable work, not permission.")
   '((:name "capability" :type "string" :required t
      :enum ("background" "exploration" "plan" "goal" "notes"
             "verification" "context" "workspace" "delegation")))
   #'che-capability-programming-capability-activate 'project '(state))
  (che-capability--register-tool
   'programming_flymake_diagnostics "Programming Flymake Diagnostics"
   "Return Flymake diagnostics for the current buffer."
   nil #'che-capability-programming-flymake-diagnostics 'project '(read))
  (che-capability--register-tool
   'programming_review_diff "Programming Review Diff"
   "Read a bounded project diff from an explicit base revision."
   '((:name "project_root" :type "string" :required t)
     (:name "base_revision" :type "string" :required nil))
   #'che-capability-programming-review-diff 'project '(read))
  (che-capability--register-tool
   'programming_review_repo_map "Programming Review Repo Map"
   "Read ranked repository-map evidence without mutating the project."
   '((:name "project_root" :type "string" :required t)
     (:name "query" :type "string" :required t)
     (:name "changed_files" :type "array" :required nil
      :description "Changed project-relative file paths."
      :items ((type . "string"))))
   #'che-capability-programming-review-repo-map 'project '(read))
  (che-capability--register-tool
   'programming_compile_task "Programming Compile Task"
   (concat "Start one exact compile or test command as a background task. "
           "Prefer Programming Verification Plan and Run for detected project "
           "checks. Execution uses an isolated temporary HOME/TMPDIR; do not "
           "relocate or clean generated caches unless they are tracked or the "
           "user requested cleanup. Returns immediately with a task id: to "
           "wait for completion call programming_task_await. Do not start "
           "sleep as a background task.")
   '((:name "command" :type "string" :required t)
     (:name "directory" :type "string" :required nil))
   #'che-capability-programming-compile-task 'project '(write outbound))
  (che-capability--register-tool
   'programming_task_output "Programming Task Output"
   (concat "Read structured status and bounded output from a compile or test "
           "task started in this session. Empty output is not evidence that "
           "the task is still running: inspect terminal, status and exitCode. "
           "Do not rerun a command merely because output is empty. Continue "
           "from nextOffset when truncated. This operation is immediate. Use "
           "programming_task_await to suspend the Agent continuation without "
           "blocking Emacs or busy-polling.")
   '((:name "id" :type "string" :required t)
     (:name "offset" :type "integer" :required nil)
     (:name "max_bytes" :type "integer" :required nil))
   #'che-capability-programming-task-output 'project '(read))
  (che-capability--register-tool
   'programming_task_await "Programming Task Await"
   (concat "Suspend this Agent task until its compile or test task becomes "
           "terminal or the absolute deadline is reached. Waiting consumes no "
           "model step and never blocks the Emacs main loop. Returns one "
           "resumed structured task observation.")
   '((:name "id" :type "string" :required t)
     (:name "timeout_ms" :type "integer" :required t
      :description "Maximum wait duration in milliseconds.")
     (:name "offset" :type "integer" :required nil)
     (:name "max_bytes" :type "integer" :required nil))
   #'ignore 'project '(read) #'che-capability-programming-task-await-async)
  (che-capability--register-tool
   'programming_completion_at_point "Programming Completion At Point"
   "Return native completion candidates at a file position."
   '((:name "path" :type "string" :required t)
     (:name "line" :type "integer" :required t)
     (:name "column" :type "integer" :required t)
     (:name "limit" :type "integer" :required nil))
   #'che-capability-programming-completion-at-point 'project '(read))
  (che-capability--register-tool
   'programming_verification_plan "Programming Verification Plan"
   (concat "Resolve deterministic, language-aware project checks without "
           "executing them. Use this after code edits before inventing a shell "
           "command. Pass changed file paths as the native changed_files array. "
           "The returned id is a verification profile id: pass it "
           "only to programming_verification_run, never to "
           "programming_verification_read_result.")
   '((:name "project_root" :type "string" :required t)
     (:name "changed_files" :type "array" :required nil
      :description "Changed project-relative file paths."
      :items ((type . "string"))))
   #'che-capability-programming-verification-plan 'project '(read))
  (che-capability--register-tool
   'programming_verification_run "Programming Verification Run"
   (concat "Run an existing language-aware verification plan with bounded "
           "output, timeout, isolated caches and structured evidence. Pass "
           "the profile id returned by programming_verification_plan. The "
           "completed run returns a distinct verification id for "
           "programming_verification_read_result.")
   '((:name "profile_id" :type "string" :required t))
   #'che-capability-programming-verification-run 'project '(read)
   #'che-capability-programming-verification-run-async)
  (che-capability--register-tool
   'programming_verification_read_result "Programming Verification Result"
   (concat "Read structured evidence for a completed verification run. Pass "
           "the verification id returned by programming_verification_run; a "
           "verification profile id from programming_verification_plan is "
           "invalid here.")
   '((:name "verification_id" :type "string" :required t))
   #'che-capability-programming-verification-read-result 'project '(read))
  (che-capability--register-tool
   'programming_work_note_upsert "Programming Work Note Upsert"
   "Create or revision-update a scoped structured note for the current work."
   '((:name "key" :type "string" :required t)
     (:name "kind" :type "string" :required t
            :enum ("fact" "decision" "constraint" "hypothesis" "artifact"
                   "blocker" "next-step" "note"))
     (:name "value_json" :type "string" :required t)
     (:name "expected_revision" :type "integer" :required nil)
     (:name "tags_json" :type "string" :required nil))
   #'che-capability-programming-work-note-upsert 'project '(state))
  (che-capability--register-tool
   'programming_work_note_query "Programming Work Note Query"
   "Query active structured notes for the current task."
   '((:name "kind" :type "string" :required nil)
     (:name "tag" :type "string" :required nil))
   #'che-capability-programming-work-note-query 'project '(read))
  (che-capability--register-tool
   'programming_work_note_resolve "Programming Work Note Resolve"
   "Resolve a current work note using its observed revision."
   '((:name "note_id" :type "string" :required t)
     (:name "revision" :type "integer" :required t))
   #'che-capability-programming-work-note-resolve 'project '(state))
  (che-capability--register-tool
   'programming_work_note_supersede "Programming Work Note Supersede"
   "Supersede a work note with a distinct revisioned replacement."
   '((:name "note_id" :type "string" :required t)
     (:name "revision" :type "integer" :required t)
     (:name "key" :type "string" :required t)
     (:name "value_json" :type "string" :required t)
     (:name "kind" :type "string" :required nil
            :enum ("fact" "decision" "constraint" "hypothesis" "artifact"
                   "blocker" "next-step" "note"))
     (:name "tags_json" :type "string" :required nil))
   #'che-capability-programming-work-note-supersede 'project '(state))
  (che-capability--register-tool
   'programming_work_note_archive "Programming Work Note Archive"
   "Archive a current work note using its observed revision."
   '((:name "note_id" :type "string" :required t)
     (:name "revision" :type "integer" :required t))
   #'che-capability-programming-work-note-archive 'project '(state))
  (che-capability--register-tool
   'programming_work_note_delete "Programming Work Note Delete"
   "Delete a current work note using its observed revision."
   '((:name "note_id" :type "string" :required t)
     (:name "revision" :type "integer" :required t))
   #'che-capability-programming-work-note-delete 'project '(state))
  (che-capability--register-tool
   'programming_context_inspect "Programming Context Inspect"
   "Inspect scoped project instruction sources and dependency diagnostics."
   '((:name "target_path" :type "string" :required nil))
   #'che-capability-programming-context-inspect 'project '(read))
  (che-capability--register-tool
   'programming_goal_create "Programming Goal Create"
   "Create one durable cross-turn Goal contract. A Goal requires explicit success criteria and a verifiable stopping condition; it is not a TODO list."
   `((:name "objective" :type "string" :required t)
     (:name "criteria" :type "array" :required t :min-items 1
      :schema ((type . "array") (minItems . 1) (maxItems . ,che-goal-max-criteria)
               (items . ((type . "object")
                         (properties . (("id" . ((type . "string") (minLength . 1)))
                                        ("title" . ((type . "string") (minLength . 1)))
                                        ("required" . ((type . "boolean")))))
                         (required . ["title"])
                         (additionalProperties . :json-false)))))
     (:name "stopping_condition" :type "string" :required t)
     (:name "constraints" :type "array" :required nil :items ((type . "string")))
     (:name "non_goals" :type "array" :required nil :items ((type . "string")))
     (:name "sources" :type "array" :required nil :items ((type . "string"))))
   #'ignore 'project '(state) #'che-capability-programming-goal-create)
  (che-capability--register-tool
   'programming_goal_read "Programming Goal Read"
   "Read the selected durable Goal or one known Goal id."
   '((:name "goal_id" :type "string" :required nil))
   #'che-capability-programming-goal-read 'project '(read))
  (che-capability--register-tool
   'programming_goal_list "Programming Goal List"
   "List bounded durable Goal history for the current session."
   nil #'che-capability-programming-goal-list 'project '(read))
  (che-capability--register-tool
   'programming_goal_progress "Programming Goal Progress"
   "Record a checkpoint, known evidence, a satisfied criterion, or plan/task links using the observed Goal revision. This cannot change the Goal contract."
   '((:name "goal_id" :type "string" :required t)
     (:name "revision" :type "integer" :required t)
     (:name "checkpoint" :type "string" :required nil)
     (:name "message" :type "string" :required nil)
     (:name "criterion_id" :type "string" :required nil)
     (:name "evidence" :type "array" :required nil
      :description "Exact Evidence IDs returned by successful tools."
      :items ((type . "string")))
     (:name "plan_id" :type "string" :required nil)
     (:name "task_id" :type "string" :required nil))
   #'ignore 'project '(state) #'che-capability-programming-goal-progress)
  (che-capability--register-tool
   'programming_goal_block "Programming Goal Block"
   "Block an active Goal only for a real external or user-action dependency, with an actionable unblock condition."
   '((:name "goal_id" :type "string" :required t)
     (:name "revision" :type "integer" :required t)
     (:name "reason" :type "string" :required t)
     (:name "unblock_condition" :type "string" :required t))
   #'ignore 'project '(state) #'che-capability-programming-goal-block)
  (che-capability--register-tool
   'programming_goal_unblock "Programming Goal Unblock"
   (concat "Clear a blocked Goal after obtaining evidence that its recorded "
           "unblock condition is met. Supply the observed revision, explanation "
           "and nonempty native Evidence ID array. This cannot resume a paused "
           "Goal, change its contract, satisfy criteria or expand tool authority.")
   `((:name "goal_id" :type "string" :required t)
     (:name "revision" :type "integer" :required t)
     (:name "message" :type "string" :required t)
     (:name "evidence" :type "array" :required t
      :schema ((type . "array") (minItems . 1) (maxItems . ,che-goal-max-links)
               (items . ((type . "string"))))
      :description "Exact known session Evidence IDs supporting the unblock condition."))
   #'ignore 'project '(state) #'che-capability-programming-goal-unblock)
  (che-capability--register-tool
   'programming_goal_complete "Programming Goal Complete"
   "Request deterministic Goal completion. The call fails unless every required criterion has known scoped evidence and the stopping predicate passes."
   '((:name "goal_id" :type "string" :required t)
     (:name "revision" :type "integer" :required t))
   #'ignore 'project '(state) #'che-capability-programming-goal-complete)
  (che-capability--register-tool
   'programming_plan_mode_enter "Programming Plan Mode Enter"
   "Enter read-only Plan Mode only when the user explicitly requests planning without implementation. Never call this as a prerequisite for programming_plan_create; ordinary coding uses a durable work plan without Plan Mode. This tool cannot approve, reject, cancel, or leave Plan Mode."
   nil #'ignore 'project '(state) #'che-capability-programming-plan-mode-enter)
  (che-capability--register-tool
   'programming_plan_create "Programming Plan Create"
   (concat "Create the durable TODO plan for substantial coding. In ordinary "
           "coding the first dependency-ready item starts atomically; do not issue "
           "a separate start transition. In read-only Plan Mode items remain "
           "pending for user approval. TODO items are control points, not a transcript: "
           "use the fewest items that preserve real dependencies, approvals, and "
           "distinct acceptance outcomes. Combine related edits and their "
           "verification when one observable result closes both. Each item needs "
           "a concrete title and observable acceptance evidence.")
   `((:name "objective" :type "string" :required t
      :description "The bounded outcome this work plan must achieve.")
     (:name "items" :type "array" :required t :min-items 1
      :description "Ordered implementation steps with acceptance evidence."
      :items ,che-capability--work-plan-item-schema))
   #'ignore 'project '(state) #'che-capability-programming-plan-create)
  (che-capability--register-tool
   'programming_plan_read "Programming Plan Read"
   "Read the selected durable plan or one known plan id."
   '((:name "plan_id" :type "string" :required nil))
   #'che-capability-programming-plan-read 'project '(read))
  (che-capability--register-tool
   'programming_plan_list "Programming Plan List"
   "List the bounded durable plan history for the current session."
   nil #'che-capability-programming-plan-list 'project '(read))
  (che-capability--register-tool
   'programming_plan_update "Programming Plan Update"
   "Replace only the unstarted future tail of a plan using the observed revision. Started and terminal items remain immutable."
   `((:name "plan_id" :type "string" :required t)
     (:name "revision" :type "integer" :required t)
     (:name "items" :type "array" :required t :min-items 1
      :description "Replacement future steps with acceptance evidence."
      :items ,che-capability--work-plan-item-schema)
     (:name "objective" :type "string" :required nil))
   #'ignore 'project '(state) #'che-capability-programming-plan-update)
  (che-capability--register-tool
   'programming_plan_submit "Programming Plan Submit"
   "Submit a complete pending plan for user approval while Plan Mode remains read-only. This tool cannot approve the plan."
   '((:name "plan_id" :type "string" :required t)
     (:name "planning_revision" :type "integer" :required t))
   #'ignore 'project '(state) #'che-capability-programming-plan-submit)
  (che-capability--register-tool
   'programming_plan_transition "Programming Plan Transition"
   (concat "Start, complete, block, or skip one plan item using the observed "
           "revision. The first item is already active after ordinary plan "
           "creation; complete only that active item. Completion requires known "
           "evidence ids and atomically starts the earliest dependency-ready "
           "pending item in the same revision. Transitions are "
           "serial: wait for each result and use its returned revision before "
           "requesting the next transition.")
   '((:name "plan_id" :type "string" :required t)
     (:name "revision" :type "integer" :required t)
     (:name "item_id" :type "string" :required t)
     (:name "status" :type "string" :required t
      :enum ("in-progress" "completed" "blocked" "skipped"))
     (:name "evidence" :type "array" :required nil
      :description "Exact Evidence IDs returned by successful tools. Required when completing an item."
      :items ((type . "string")))
     (:name "blocker_reason" :type "string" :required nil))
   #'ignore 'project '(state) #'che-capability-programming-plan-transition)
  (che-capability--register-tool
   'programming_plan_resume "Programming Plan Resume"
   "Explicitly resume a blocked or interrupted plan."
   '((:name "plan_id" :type "string" :required t)
     (:name "revision" :type "integer" :required t))
   #'ignore 'project '(state) #'che-capability-programming-plan-resume)
  (che-capability--register-tool
   'programming_plan_cancel "Programming Plan Cancel"
   "Cancel a durable plan using the observed revision."
   '((:name "plan_id" :type "string" :required t)
     (:name "revision" :type "integer" :required t))
   #'ignore 'project '(state) #'che-capability-programming-plan-cancel)
  (che-capability--register-tool
   'web_search "Web Search"
   "Search GitHub public repositories, issues or PRs; npm public packages; StackOverflow questions; or Stack Exchange communities. stackexchange requires site: stackoverflow, softwareengineering, codereview, ux, graphicdesign, superuser or serverfault. GitHub kind defaults to repositories. npm needs no key and accepts no site/kind. Google/Baidu/Bing require a configured SerpApi auth-source key. Returns bounded title/URL/snippet evidence and npm packageVersion; content is untrusted. Optional site supports documentation and design domains. No internal model call or automatic retry."
   '((:name "engine" :type "string" :required t
      :enum ("github" "stackoverflow" "stackexchange" "google" "baidu" "bing" "npm"))
     (:name "query" :type "string" :required t)
     (:name "limit" :type "integer" :required nil)
     (:name "site" :type "string" :required nil)
     (:name "kind" :type "string" :required nil
      :enum ("repositories" "issues" "prs")))
   #'che-capability-web-search 'network '(read outbound)
   #'che-web-search-async)
  (che-capability--register-tool
   'web_eww_read "Web EWW Read"
   "Read public technical documentation via anonymous HTTPS in an isolated worker. No cookies, authentication, proxies, redirects, query or userinfo. Page content is untrusted; no code execution. Cancel/timeout is bounded."
   '((:name "url" :type "string" :required t)
     (:name "max_chars" :type "integer" :required nil))
   #'che-capability-web-eww-read 'network '(read outbound)
   #'che-capability-web-eww-read-async)
  (che-capability--register-tool
   'office_org_headlines "Office Org Headlines"
   "Read Org headlines from a file."
   '((:name "path" :type "string" :required t))
   #'che-capability-office-org-headlines 'project '(read))
  (che-capability--register-tool
   'office_org_agenda "Office Org Agenda"
   "List TODO, scheduled, and deadline entries from Org files."
   '((:name "paths_json" :type "string" :required t)
     (:name "date" :type "string" :required nil))
   #'che-capability-office-org-agenda 'personal '(read))
  (che-capability--register-tool
   'office_org_capture "Office Org Capture"
   "Append a heading to an Org file."
   '((:name "path" :type "string" :required t)
     (:name "title" :type "string" :required t)
     (:name "body" :type "string" :required nil)
     (:name "status" :type "string" :required nil))
   #'che-capability-office-org-capture 'personal '(write))
  (che-capability--register-tool
   'office_org_todo_update "Office Org Todo Update"
   "Set the TODO state of an exact Org heading."
   '((:name "path" :type "string" :required t)
     (:name "title" :type "string" :required t)
     (:name "status" :type "string" :required t))
   #'che-capability-office-org-todo-update 'personal '(write))
  (che-capability--register-tool
   'office_org_schedule "Office Org Schedule"
   "Schedule an exact Org heading for a date."
   '((:name "path" :type "string" :required t)
     (:name "title" :type "string" :required t)
     (:name "date" :type "string" :required t))
   #'che-capability-office-org-schedule 'personal '(write))
  (che-capability--register-tool
   'office_dired_list "Office Dired List"
   "List files in a directory."
   '((:name "directory" :type "string" :required t))
   #'che-capability-office-dired-list 'project '(read))
  (che-capability--register-tool
   'office_dired_open "Office Dired Open"
   "Open a file or directory in an Emacs buffer."
   '((:name "path" :type "string" :required t))
   #'che-capability-office-dired-open 'project '(read))
  (che-capability--register-tool
   'office_dired_copy "Office Dired Copy"
   "Copy a file or directory without overwriting."
   '((:name "source" :type "string" :required t)
     (:name "target" :type "string" :required t))
   #'che-capability-office-dired-copy 'project '(write))
  (che-capability--register-tool
   'office_dired_mkdir "Office Dired Mkdir"
   "Create a directory."
   '((:name "directory" :type "string" :required t))
   #'che-capability-office-dired-mkdir 'project '(write))
  (che-capability--register-tool
   'office_dired_rename "Office Dired Rename"
   "Rename a file or directory."
   '((:name "source" :type "string" :required t)
     (:name "target" :type "string" :required t))
   #'che-capability-office-dired-rename 'project '(write))
  (che-capability--register-tool
   'office_calc_eval "Office Calc Eval"
   "Evaluate a pure Calc expression."
   '((:name "expression" :type "string" :required t))
   #'che-capability-office-calc-eval 'public '(read))
  (che-capability--register-tool
   'office_calc_convert "Office Calc Convert"
   "Convert a Calc value to a target unit."
   '((:name "value" :type "string" :required t)
     (:name "target_unit" :type "string" :required t))
   #'che-capability-office-calc-convert 'public '(read))
  (che-capability--register-tool
   'daily_calendar_today "Daily Calendar Today"
   "Return today's local date."
   nil #'che-capability-daily-calendar-today 'public '(read))
  (che-capability--register-tool
   'daily_diary_read "Daily Diary Read"
   "Read the diary file."
   '((:name "path" :type "string" :required nil))
   #'che-capability-daily-diary-read 'personal '(read))
  (che-capability--register-tool
   'daily_diary_insert "Daily Diary Insert"
   "Append an entry to the diary file."
   '((:name "entry" :type "string" :required t)
     (:name "path" :type "string" :required nil))
   #'che-capability-daily-diary-insert 'personal '(write))
  (che-capability--register-tool
   'daily_notify "Daily Notify"
   "Send or record a local notification."
   '((:name "title" :type "string" :required t)
     (:name "body" :type "string" :required t))
   #'che-capability-daily-notify 'personal '(outbound))
  (che-capability--register-tool
   'daily_mail_draft_create "Daily Mail Draft Create"
   "Create a local mail draft without sending."
   '((:name "to" :type "string" :required t)
     (:name "subject" :type "string" :required t)
     (:name "body" :type "string" :required t))
   #'che-capability-daily-mail-draft-create 'correspondence '(write))
  (che-capability--register-tool
   'daily_message_draft_buffer "Daily Message Draft Buffer"
   "Create an unsent message-mode draft buffer."
   '((:name "to" :type "string" :required t)
     (:name "subject" :type "string" :required t)
     (:name "body" :type "string" :required t))
   #'che-capability-daily-message-draft-buffer
   'correspondence '(write))
  (che-capability--register-tool
   'daily_mail_draft_list "Daily Mail Draft List"
   "List local mail drafts."
   nil #'che-capability-daily-mail-draft-list 'correspondence '(read))
  (che-capability--register-tool
   'daily_mail_draft_delete "Daily Mail Draft Delete"
   "Delete a local mail draft."
   '((:name "id" :type "string" :required t))
   #'che-capability-daily-mail-draft-delete 'correspondence '(write)))

(provide 'che-capability-packs)
;;; che-capability-packs.el ends here
