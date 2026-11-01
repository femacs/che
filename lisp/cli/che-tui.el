;;; che-tui.el --- Terminal UI for the che command -*- lexical-binding: t -*-

;; Copyright (C) 2026 che contributors
;; License: 1PL (One Public License) - https://license.pub/1pl/

;;; Commentary:

;; Interactive terminal UI (TUI) shared 100% across both the Eliscript and
;; Emacs runtimes.  Integrates:
;;   - `che-tui-term'      : Terminal size, ANSI boxes, OSC 8 links, clipboard,
;;                           external $EDITOR, and interactive selector.
;;   - `che-tui-render'    : Streaming Markdown & code blocks, tool execution
;;                           cards with inline Unified Diffs, `/expand' detail
;;                           store, and persistent bottom status footer.
;;   - `che-tui-input'     : Persistent cross-session input history, multi-line
;;                           input, `/edit', `@file#L10-L20' context attachment,
;;                           and fuzzy command hints.
;;   - `che-tui-workflows' : Approval modes & interactive approval card, Plan
;;                           Mode & Work Plan, Diff & Checkpoint Rewind, Context
;;                           Budget & Compaction, Tasks/Jobs/Timers/Goal/Skills/
;;                           Worktree/Export/Copy.

;;; Code:

(require 'cl-lib)
(require 'subr-x)
(require 'seq)
(require 'che-tui-term)
(require 'che-tui-render)
(require 'che-tui-input)
(require 'che-tui-workflows)
(require 'che-tui-screen)

(defconst che-tui--initial-read-from-minibuffer
  (symbol-function 'read-from-minibuffer)
  "Original `read-from-minibuffer' function recorded at load time.")

(declare-function che-cli--ensure-runtime "che-cli" ())
(declare-function che-cli--resolve-session "che-cli" (parsed))
(declare-function che-cli--apply-model "che-cli" (session parsed))
(declare-function che-cli--find-session "che-cli" (sessions selector))
(declare-function che-cli--session-label "che-cli" (session))
(declare-function che-cli--record-user "che-cli" (session prompt))
(declare-function che-cli--await-input "che-cli" (session &optional handle))
(declare-function che-cli--emit-session-footer "che-cli" (session))
(declare-function che-session-id "che-session" (session))
(declare-function che-session-name "che-session" (session))
(declare-function che-session-set-name "che-session" (session name))
(declare-function che-session-anonymous-p "che-session" (session))
(declare-function che-session-display-name "che-session" (session))
(declare-function che-session-model-id "che-session" (session))
(declare-function che-session-model-name "che-session" (session))
(declare-function che-session-messages "che-session" (session))
(declare-function che-session-working-directory "che-session" (session))
(declare-function che-session-set-working-directory "che-session" (session dir))
(declare-function che-session-create "che-session" (&optional name model-id model-name working-directory))
(declare-function che-session-list "che-session" ())
(declare-function che-session-clear "che-session" (session))
(declare-function che-session-save-state "che-session" (session))
(declare-function che-session-save-async "che-session" (session &optional continuation))
(declare-function che-session-set-metadata-async "che-session" (session key value &optional continuation))
(declare-function che-session-storage "che-session" (session))
(declare-function che-session--authority-key "che-session" (session))
(declare-function che-session-store-get "che-session-store" (root session-id))
(declare-function che-session-store-established-p "che-session-store" (store))
(declare-function che-model-selection--commit "che-model-selection" (session prepare continuation))
(declare-function che-session--file-name "che-session" (session-id))
(declare-function che-message-id "che-session" (message))
(declare-function che-message-role "che-session" (message))
(declare-function che-message-content "che-session" (message))
(declare-function che-message-text "che-session" (message))
(declare-function che-ui--prepare-messages-with-tools "che-ui" (messages))
(declare-function che-agent-start "che-agent" (config))
(declare-function che-agent-active-p "che-agent" (run))
(declare-function che-agent-stop "che-agent" (run &optional reason operation-id))
(declare-function che-plan-mode-active-p "che-plan-mode" (&optional session))
(declare-function che-approval-effective-mode "che-approval" (&optional session))
(declare-function che-checkpoint-create "che-checkpoint" (session &rest args))

(defvar che-version)
(defvar che-session-directory)
(defvar che--current-session)
(defvar che-ui-request-timeout)
(defvar che-ui-tool-followup-timeout)
(defvar che-cli--turn-timeout)
(defvar che-cli--request-message-id)
(defvar che-approval-noninteractive-policy)
(defvar che-approval-decision-function)

(defcustom che-tui-use-streaming t
  "When non-nil, stream reasoning, tool events, and reply chunks in TUI mode."
  :type 'boolean
  :group 'chat)

(defun che-tui--runtime-name ()
  "Return the active runtime engine name (`eliscript' or `emacs')."
  (if (equal (getenv "ELISCRIPT_COMMAND_NAME") "eliscript-batch")
      "eliscript"
    "emacs"))

(defun che-tui--model-label (session)
  "Return a display string for SESSION's provider and model."
  (let ((provider (che-session-model-id session))
        (model (che-session-model-name session)))
    (cond
     ((and provider model (not (string-empty-p (format "%s" model))))
      (format "%s/%s" provider model))
     (provider (format "%s" provider))
     (model (format "%s" model))
     (t "default"))))

(defun che-tui--turn-count (session)
  "Return the number of user turns recorded in SESSION."
  (seq-count (lambda (entry) (eq :user (che-message-role entry)))
             (che-session-messages session)))

(defun che-tui--short-directory (dir)
  "Return a compact display path for DIR."
  (let ((raw (or dir default-directory)))
    (if (fboundp 'abbreviate-file-name)
        (abbreviate-file-name raw)
      raw)))

(defconst che-tui--commands-help
  "Commands:
  /help [topic], /?        Show command reference (or filter by topic)
  /status                  Show current session, mode, model, workdir, and turns
  /mode [act|plan|manual|guarded|dangerous]
                           Show or switch execution / approval mode
  /approve [manual|guarded|dangerous]
                           Configure tool execution approval policy
  /plan [show|on|approve|reject|cancel]
                           Inspect or control Plan Mode and active Work Plan
  /diff [file]             Show changed files and colored Git Unified Diff
  /rewind [id] [code|chat|both], /undo
                           Rewind code and/or conversation to a checkpoint
  /context                 Show context window budget bar & category breakdown
  /compact [digest|llm]    Compact older history to free context window
  /expand [N|all]          Expand folded reasoning or tool detail #N
  /copy [N]                Copy last reply or code block #N to clipboard
  /export [file.md]        Export current session transcript to Markdown
  /edit [text]             Compose multi-line prompt in $VISUAL / $EDITOR
  /paste                   Enter multi-line block mode (end with /end or .)
  /files [query]           Fuzzy-find project files
  @path/to/file[#L10-L20]  Attach file or line slice into your prompt
  /tasks, /jobs, /timers   Inspect or control background tasks, jobs, and timers
  /goal, /skills, /worktree
                           Manage session Goal, skills, and isolated worktree
  /new [name]              Create and switch to a new session
  /list                    List saved sessions (most recent first)
  /resume [id|name]        Resume a saved session (interactive picker if empty)
  /continue                Resume the most recently updated session
  /rename <name>           Rename the current session
  /model [provider/model]  Show or switch model (interactive picker if empty)
  /provider [symbol]       Switch provider symbol (e.g. deepseek, kimi-code)
  /history [count|inputs]  Show recent messages or persistent input history
  /recall [N]              Recall & send entry #N from input history
  /cd [dir], /pwd          Change or print working directory
  /clear                   Clear conversation messages in current session
  !<cmd>, /cmd <cmd>       Execute a shell command in the working directory
  \\<text>                  Send literal text starting with / or !
  /quit, /exit, Ctrl-D     Exit che and print Session ID
"
  "Help text for interactive slash commands.")

(defun che-tui--render-banner (session)
  "Print the session and runtime info header banner for SESSION."
  (let* ((id (che-session-id session))
         (label (che-cli--session-label session))
         (model (che-tui--model-label session))
         (runtime (che-tui--runtime-name))
         (turns (che-tui--turn-count session))
         (msgs (length (che-session-messages session)))
         (plan-on (and (fboundp 'che-plan-mode-active-p)
                       (ignore-errors (che-plan-mode-active-p session))))
         (approval (or (and (fboundp 'che-approval-effective-mode)
                            (ignore-errors (che-approval-effective-mode session)))
                       'manual))
         (dir (che-tui--short-directory
               (or (che-session-working-directory session) default-directory)))
         (git-badge (che-tui-render--git-badge
                     (or (che-session-working-directory session) default-directory)))
         (rule (che-tui-term-rule 72)))
    (princ (concat
            rule "\n"
            (che-tui--bold-cyan
             (format " ✦ che v%s" (or (bound-and-true-p che-version) "0.1.2")))
            (che-tui--dim (format "  ·  runtime: %s" runtime)) "\n"
            (format " Session : %s %s\n"
                    (che-tui--bold label)
                    (che-tui--dim (format "(%s · %d turns, %d messages)" id turns msgs)))
            (format " Mode    : %s · Approval: %s\n"
                    (if plan-on
                        (che-tui--bold-yellow "Plan (read-only)")
                      (che-tui--bold-cyan "Act"))
                    (che-tui--bold (symbol-name approval)))
            (format " Model   : %s\n" (che-tui--green model))
            (format " Workdir : %s%s\n"
                    (che-tui--cyan dir)
                    (if git-badge (concat "  " (che-tui--dim git-badge)) ""))
            (che-tui--dim " Tip     : /help · /mode · /plan · /diff · /rewind · /context · @file · /quit") "\n"
            rule "\n"))))

(defun che-tui--render-recent-history (session &optional limit)
  "Print up to LIMIT recent messages from SESSION."
  (let* ((messages (che-session-messages session))
         (count (or limit 6))
         (recent (if (> (length messages) count)
                     (last messages count)
                   messages)))
    (if (null recent)
        (princ (concat (che-tui--dim "  (No messages in this session yet)") "\n"))
      (when (> (length messages) count)
        (princ (concat (che-tui--dim
                        (format "  ... (%d earlier messages omitted)\n"
                                (- (length messages) count))))))
      (dolist (msg recent)
        (let* ((role (che-message-role msg))
               (text (string-trim
                      (or (if (fboundp 'che-message-text)
                              (che-message-text msg)
                            (che-message-content msg))
                          "")))
               (preview (if (> (length text) 240)
                            (concat (substring text 0 240) "...")
                          text))
               (tag (pcase role
                      (:user (che-tui--bold-cyan "You"))
                      (:assistant (che-tui--green "Assistant"))
                      (:tool (che-tui--yellow "Tool"))
                      (_ (che-tui--dim (format "%s" role))))))
          (when (not (string-empty-p preview))
            (princ (format "  [%s] %s\n" tag preview))))))))

(defun che-tui--prompt-string (session)
  "Build the interactive prompt string (with status footer) for SESSION."
  (let* ((label (che-cli--session-label session))
         (model (che-tui--model-label session))
         (turn (1+ (che-tui--turn-count session)))
         (plan-on (and (fboundp 'che-plan-mode-active-p)
                       (ignore-errors (che-plan-mode-active-p session))))
         (mode-tag (if plan-on (che-tui--bold-yellow "PLAN ") ""))
         (footer (if che-tui-render-footer-enabled
                     (che-tui-render-footer session model)
                   "")))
    (concat "\n"
            footer
            (che-tui--dim "  └─ ")
            mode-tag
            (che-tui--bold-cyan (format "[%s" label))
            (che-tui--dim (format " · %s #%d" model turn))
            (che-tui--bold-cyan "] > "))))

(defun che-tui--format-tool-event (inner)
  "Render one INNER tool event line or card for TUI output."
  (che-tui-render-tool-event inner))

(defun che-tui--run-agent-streaming (session)
  "Run one agent turn for SESSION with real-time TUI Markdown & tool card streaming.
Returns the `agent-end' event plist."
  (che-cli--await-input session)
  (che-tui-render-reset-turn-state)
  (let* ((che--current-session session)
         (che-approval-noninteractive-policy 'ask)
         (che-approval-decision-function
          (or che-approval-decision-function #'che-tui-workflow-approval-decide))
         (provider (che-session-model-id session))
         (model (che-session-model-name session))
         (messages (che-ui--prepare-messages-with-tools
                    (che-session-messages session)))
         (transport (if che-tui-use-streaming 'stream 'sync))
         (md-state (che-tui-render-make-md-state))
         (ended nil)
         (run nil)
         (stopping nil)
         (shutdown-hook nil)
         (in-reasoning nil)
         (reasoning-buf "")
         (reasoning-start nil)
         (streamed-text nil)
         (at-line-start t)
         (last-usage nil)
         (t-start (float-time))
         (deadline (and che-cli--turn-timeout
                        (+ t-start che-cli--turn-timeout)))
         (close-reasoning
          (lambda ()
            (when in-reasoning
              (unless at-line-start (princ "\n"))
              (let* ((r-elapsed (if reasoning-start
                                    (format " %.1fs" (- (float-time) reasoning-start))
                                  ""))
                     (exp-id (che-tui-render-record-expandable
                              'reasoning
                              (format "Thinking%s" r-elapsed)
                              reasoning-buf)))
                (princ (concat (che-tui--dim
                                (format "  💭 ───%s [#%d · /expand %d]\n"
                                        r-elapsed exp-id exp-id)))))
              (setq in-reasoning nil
                    reasoning-buf ""
                    reasoning-start nil
                    at-line-start t))))
         (stop-owned
          (lambda (reason)
            (when (and (che-agent-active-p run) (not stopping))
              (setq stopping t)
              (che-agent-stop run reason)))))
    (setq shutdown-hook
          (lambda ()
            (when (che-agent-active-p run)
              (remove-hook 'kill-emacs-hook shutdown-hook)
              (unwind-protect
                  (funcall stop-owned "TUI process is shutting down")
                (kill-emacs 1)))))
    (add-hook 'kill-emacs-hook shutdown-hook)
    (unwind-protect
        (progn
          (condition-case err
              (setq run
                    (che-agent-start
                     (list :provider provider
                           :model model
                           :messages messages
                           :request-message-id che-cli--request-message-id
                           :session session
                           :project-root (or (che-session-root-directory session)
                                             (che-session-working-directory session)
                                             default-directory)
                           :context-target-path (or (che-session-working-directory session)
                                                    default-directory)
                           :context-fragments
                           (and (fboundp 'che-ui--standing-context)
                                (not (eq (symbol-function 'che-ui--prepare-messages-with-tools)
                                         #'identity))
                                (ignore-errors (che-ui--standing-context session)))
                           :transport transport
                           :request-options (list :timeout che-ui-request-timeout)
                           :followup-request-options
                           (list :timeout che-ui-tool-followup-timeout)
                           :on-event
                           (lambda (event)
                             (pcase (plist-get event :type)
                               ('stream-reasoning
                                (let ((delta (plist-get event :text)))
                                  (when (and (stringp delta) (not (string-empty-p delta)))
                                    (unless in-reasoning
                                      (unless at-line-start (princ "\n"))
                                      (princ (concat (che-tui--dim "  💭 Thinking...") "\n  "))
                                      (setq in-reasoning t
                                            reasoning-start (float-time)))
                                    (setq reasoning-buf (concat reasoning-buf delta))
                                    (princ (che-tui--dim
                                            (che-tui--italic
                                             (replace-regexp-in-string "\n" "\n  " delta))))
                                    (setq at-line-start (string-suffix-p "\n" delta))
                                    (when che-tui-screen--active
                                      (che-tui-screen-render)))))
                               ('stream-chunk
                                (let ((delta (plist-get event :text)))
                                  (when (and (stringp delta) (not (string-empty-p delta)))
                                    (funcall close-reasoning)
                                    (setq streamed-text t)
                                    (let ((formatted (che-tui-render-markdown-chunk md-state delta)))
                                      (when (and (stringp formatted) (not (string-empty-p formatted)))
                                        (princ formatted)
                                        (setq at-line-start (string-suffix-p "\n" formatted))
                                        (when che-tui-screen--active
                                          (che-tui-screen-render)))))))
                               ('tool-event
                                (funcall close-reasoning)
                                (let ((flushed (che-tui-render-markdown-flush md-state)))
                                  (when (and (stringp flushed) (not (string-empty-p flushed)))
                                    (princ flushed)
                                    (setq at-line-start (string-suffix-p "\n" flushed))))
                                (unless at-line-start
                                  (princ "\n")
                                  (setq at-line-start t))
                                (when-let* ((inner (plist-get event :event))
                                            (line (che-tui--format-tool-event inner)))
                                  (princ line))
                                (when che-tui-screen--active
                                  (che-tui-screen-render t)))
                               ('model-usage
                                (setq last-usage (plist-get event :usage))
                                (che-tui-render-record-usage session last-usage)
                                (when che-tui-screen--active
                                  (che-tui-screen-render)))
                               ('agent-end
                                (funcall close-reasoning)
                                (let ((flushed (che-tui-render-markdown-flush md-state)))
                                  (when (and (stringp flushed) (not (string-empty-p flushed)))
                                    (princ flushed)
                                    (setq at-line-start (string-suffix-p "\n" flushed))))
                                (setq ended event)
                                (when che-tui-screen--active
                                  (che-tui-screen-render t))))))))
            (error
             (setq ended (list :type 'agent-end
                               :status 'error
                               :reason (error-message-string err)))))
          (setq che-tui-screen--streaming t
                che-tui-screen--active-run run)
          (when che-tui-screen--active
            (che-tui-screen-render t))
          (while (and (null ended)
                      (or (null deadline) (< (float-time) deadline)))
            (accept-process-output nil 0.005)
            (when che-tui-screen--active
              (che-tui-screen-drain-events-during-stream)
              (che-tui-screen-render)))
          (unless ended
            (funcall stop-owned "TUI turn deadline exceeded"))
          (setq ended
                (or ended
                    (list :type 'agent-end
                          :status 'error
                          :reason "the turn did not finish")))
          (let ((content (or (plist-get ended :content) ""))
                (status (plist-get ended :status))
                (elapsed (- (float-time) t-start)))
            (if streamed-text
                (unless at-line-start
                  (princ "\n"))
              (when (and (stringp content) (not (string-empty-p content)))
                (setq che-tui--last-reply-text content)
                (princ (che-tui-render-markdown-text content))))
            (unless (eq status 'completed)
              (let ((reason (or (plist-get ended :task-outcome-error)
                                (plist-get ended :reason)
                                status)))
                (princ (concat (che-tui--red (format "che: %s\n" reason))))))
            (let* ((in-tok (and last-usage (plist-get last-usage :input-tokens)))
                   (out-tok (and last-usage (plist-get last-usage :output-tokens)))
                   (usage-str (if (and in-tok out-tok)
                                  (format " · in:%d out:%d tok" in-tok out-tok)
                                "")))
              (princ (concat
                      (che-tui--dim
                       (format "  ↳ %s (%.1fs%s) · session %s\n"
                               (or status 'error)
                               elapsed
                               usage-str
                               (che-session-id session)))))))
          ended)
      (setq che-tui-screen--streaming nil
            che-tui-screen--active-run nil)
      (when che-tui-screen--active
        (che-tui-screen-render t))
      (remove-hook 'kill-emacs-hook shutdown-hook)
      (funcall stop-owned "TUI waiter left before Agent settlement"))))

(defun che-tui--run-turn (session prompt)
  "Expand `@file' mentions in PROMPT, record on SESSION, and execute one TUI turn."
  (when (and (fboundp 'che-cli--ensure-session-directories)
             (or (null (che-session-working-directory session))
                 (null (che-session-root-directory session))))
    (che-cli--ensure-session-directories session default-directory))
  (unless (che-session-working-directory session)
    (che-session-set-working-directory session default-directory))
  (che-tui-input-record-history prompt)
  (let* ((expanded (che-tui-input-expand-mentions session prompt))
         (user (che-cli--record-user session expanded))
         (turn-id (che-message-id user))
         (che-cli--request-message-id turn-id)
         (_cp (when (fboundp 'che-checkpoint-create)
                (ignore-errors
                  (che-tui-workflow-with-save-bridge
                   (lambda ()
                     (che-checkpoint-create session :turn-id turn-id :reason 'user-turn))))))
         (event (che-tui--run-agent-streaming session)))
    (ignore-errors (che-cli--await-input session))
    (eq (plist-get event :status) 'completed)))

(defun che-tui--run-shell-command (session cmd)
  "Run shell command CMD in SESSION's working directory."
  (let ((trimmed (string-trim (or cmd ""))))
    (if (string-empty-p trimmed)
        (princ (concat (che-tui--red "Usage: !<command> or /cmd <command>\n")))
      (let* ((default-directory
              (file-name-as-directory
               (expand-file-name
                (or (che-session-working-directory session) default-directory))))
             (shell (or (getenv "SHELL") "/bin/sh"))
             status
             output)
        (with-temp-buffer
          (setq status (call-process shell nil t nil "-c" trimmed))
          (setq output (buffer-string)))
        (when (not (string-empty-p output))
          (princ output)
          (unless (string-suffix-p "\n" output)
            (princ "\n")))
        (if (eql status 0)
            (princ (concat (che-tui--dim "  ↳ exit 0\n")))
          (princ (concat (che-tui--red (format "  ↳ exit %s\n" status)))))))))

(defun che-tui--store-established-p (session)
  "Return non-nil when SESSION already owns an ordered async store."
  (and (fboundp 'che-session--authority-key)
       (fboundp 'che-session-store-get)
       (let* ((key (ignore-errors (che-session--authority-key session)))
              (store (and key (che-session-store-get (car key) (cdr key)))))
         (and store (che-session-store-established-p store)))))

(defun che-tui--commit-session (session &optional handle)
  "Ensure SESSION and optional storage HANDLE are committed to disk."
  (cond
   (handle
    (ignore-errors (che-cli--await-input session handle)))
   ((che-tui--store-established-p session)
    (ignore-errors (che-cli--await-input session)))
   ((fboundp 'che-session-save-state)
    (ignore-errors (che-session-save-state session)))))

(defun che-tui--change-directory (session arg)
  "Change SESSION and process working directory to ARG (or home when empty)."
  (let* ((target (if (or (null arg) (string-empty-p (string-trim arg)))
                     (expand-file-name "~")
                   (expand-file-name
                    (string-trim arg)
                    (or (che-session-working-directory session) default-directory)))))
    (cond
     ((not (file-exists-p target))
      (princ (concat (che-tui--red (format "Directory does not exist: %s\n" target)))))
     ((not (file-directory-p target))
      (princ (concat (che-tui--red (format "Not a directory: %s\n" target)))))
     (t
      (let ((canonical (file-name-as-directory (file-truename target))))
        (setq default-directory canonical)
        (if (che-tui--store-established-p session)
            (let ((h (che-session-set-metadata-async session 'working-directory canonical)))
              (che-tui--commit-session session h))
          (che-session-set-working-directory session canonical)
          (che-tui--commit-session session))
        (princ (format "Working directory: %s\n" (che-tui--cyan canonical))))))))

(defun che-tui--list-sessions (current-session)
  "Print saved sessions and highlight CURRENT-SESSION."
  (let ((sessions (che-session-list))
        (current-id (and current-session (che-session-id current-session))))
    (if (null sessions)
        (princ "No saved sessions.\n")
      (princ (concat (che-tui--bold "Saved Sessions:") "\n"))
      (dolist (s (seq-take sessions 20))
        (let* ((id (che-session-id s))
               (active (equal id current-id))
               (label (che-cli--session-label s))
               (model (che-tui--model-label s))
               (turns (che-tui--turn-count s))
               (marker (if active (che-tui--green "* ") "  ")))
          (princ (format "%s%-20s  %-22s  %-22s  (%d turns)\n"
                         marker
                         id
                         label
                         model
                         turns)))))))

(defun che-tui--switch-to-session (target state)
  "Switch active TUI session in STATE to TARGET and display its banner + history."
  (when (fboundp 'che-cli--settle-pending-store)
    (che-cli--settle-pending-store target))
  (plist-put state :session target)
  (when (che-session-working-directory target)
    (setq default-directory (che-session-working-directory target)))
  (che-tui--render-banner target)
  (che-tui--render-recent-history target 6))

(defun che-tui--interactive-resume (state)
  "Interactively select and resume a saved session, or resume latest if only one."
  (let ((sessions (che-session-list)))
    (cond
     ((null sessions)
      (princ (concat (che-tui--red "No saved session to resume.\n"))))
     ((= (length sessions) 1)
      (che-tui--switch-to-session (car sessions) state))
     (t
      (let* ((cands
              (mapcar
               (lambda (s)
                 (cons (format "%-20s  %-22s  %-22s  (%d turns)"
                               (che-session-id s)
                               (che-cli--session-label s)
                               (che-tui--model-label s)
                               (che-tui--turn-count s))
                       s))
               (seq-take sessions 20)))
             (chosen (che-tui-term-select "Select a session to resume:" cands)))
        (when chosen
          (che-tui--switch-to-session chosen state)))))))

(defun che-tui--apply-model-spec (session spec)
  "Apply model SPEC (`provider/model' or `model') to SESSION and persist."
  (if (and (che-tui--store-established-p session)
           (fboundp 'che-model-selection--commit))
      (let ((h (che-model-selection--commit
                session
                (lambda (sel) (che-cli--apply-model sel (list :model spec)))
                nil)))
        (che-tui--commit-session session h))
    (che-cli--apply-model session (list :model spec))
    (che-tui--commit-session session))
  (princ (format "Switched model to: %s\n"
                 (che-tui--green (che-tui--model-label session)))))

(defun che-tui--handle-command (line state)
  "Handle slash or bang command LINE, mutating plist STATE.
Returns `:quit' to exit TUI, `:handled' to continue REPL, `(:send . TEXT)' to
submit a prompt turn, or nil if LINE is not a command."
  (let ((session (plist-get state :session))
        (trimmed (string-trim line)))
    (cond
     ((string-prefix-p "!" trimmed)
      (che-tui-input-record-history trimmed)
      (che-tui--run-shell-command session (substring trimmed 1))
      :handled)
     ((not (string-prefix-p "/" trimmed))
      nil)
     (t
      (che-tui-input-record-history trimmed)
      (let* ((space (string-match "[[:space:]]+" trimmed))
             (cmd (downcase (if space (substring trimmed 0 space) trimmed)))
             (arg (if space (string-trim (substring trimmed (match-end 0))) "")))
        (pcase cmd
          ((or "/quit" "/exit" "/q")
           :quit)
          ((or "/help" "/?")
           (che-tui-input-render-help arg)
           :handled)
          ("/status"
           (che-tui--render-banner session)
           :handled)
          ("/mode"
           (che-tui-workflow-mode session arg)
           :handled)
          ("/approve"
           (if (string-empty-p arg)
               (che-tui-workflow-mode session "")
             (che-tui-workflow-set-approval-mode session arg))
           :handled)
          ("/plan"
           (che-tui-workflow-plan session arg)
           :handled)
          ("/diff"
           (che-tui-workflow-diff session arg)
           :handled)
          ((or "/rewind" "/undo")
           (che-tui-workflow-rewind
            session
            (if (and (equal cmd "/undo") (string-empty-p arg))
                "last"
              arg))
           :handled)
          ("/context"
           (che-tui-workflow-context session)
           :handled)
          ("/compact"
           (che-tui-workflow-compact session arg)
           :handled)
          ("/expand"
           (che-tui-render-expand arg)
           :handled)
          ("/copy"
           (che-tui-workflow-copy arg)
           :handled)
          ("/export"
           (che-tui-workflow-export session arg)
           :handled)
          ((or "/edit" "/editor")
           (let ((edited (che-tui-term-edit-external arg)))
             (if (or (null edited) (string-empty-p edited))
                 (progn
                   (princ (che-tui--dim "  (Empty editor buffer; nothing sent)\n"))
                   :handled)
               (if che-tui-screen--active
                   (che-tui-screen-pin-user-message
                    (format "%s %s" (che-tui--bold-cyan "[You (from $EDITOR)]") edited))
                 (princ (format "\n%s %s\n"
                                (che-tui--bold-cyan "[You (from $EDITOR)]")
                                edited)))
               (cons :send edited))))
          ("/screen"
           (let ((sub (downcase (string-trim (or arg "")))))
             (cond
              ((member sub '("inline" "line" "off"))
               (when che-tui-screen--active
                 (che-tui-screen-exit))
               (setq che-tui-screen-mode :inline)
               (princ "Switched display mode to: inline\n"))
              ((member sub '("fullscreen" "screen" "full" "on"))
               (setq che-tui-screen-mode :fullscreen)
               (unless che-tui-screen--active
                 (che-tui-screen-enter state))
               (princ "Switched display mode to: fullscreen\n"))
              (t
               (if che-tui-screen--active
                   (progn
                     (che-tui-screen-exit)
                     (setq che-tui-screen-mode :inline)
                     (princ "Switched display mode to: inline\n"))
                 (setq che-tui-screen-mode :fullscreen)
                 (che-tui-screen-enter state)
                 (princ "Switched display mode to: fullscreen\n")))))
           :handled)
          ("/paste"
           (let ((pasted (che-tui-input-read-multiline-block "/end")))
             (if (or (null pasted) (string-empty-p (string-trim pasted)))
                 (progn
                   (princ (che-tui--dim "  (Empty paste block; nothing sent)\n"))
                   :handled)
               (cons :send pasted))))
          ("/files"
           (let* ((root (or (che-session-working-directory session) default-directory))
                  (files (che-tui-input-project-files root arg 100)))
             (if (null files)
                 (princ (che-tui--yellow "  No matching project files found.\n"))
               (let ((picked (che-tui-term-select
                              (format "Project files%s:"
                                      (if (string-empty-p arg) "" (format " matching %S" arg)))
                              files)))
                 (when picked
                   (princ (format "  %s Reference in your next prompt with: %s\n"
                                  (che-tui--green "📎")
                                  (che-tui--bold-cyan (format "@%s" picked)))))))
             :handled))
          ("/tasks"
           (che-tui-workflow-tasks session arg)
           :handled)
          ("/jobs"
           (che-tui-workflow-jobs session arg)
           :handled)
          ("/timers"
           (che-tui-workflow-timers session arg)
           :handled)
          ("/goal"
           (che-tui-workflow-goal session arg)
           :handled)
          ("/skills"
           (che-tui-workflow-skills session arg)
           :handled)
          ("/worktree"
           (che-tui-workflow-worktree session arg)
           :handled)
          ("/pwd"
           (princ (format "%s\n"
                          (or (che-session-working-directory session)
                              default-directory)))
           :handled)
          ("/cd"
           (che-tui--change-directory session arg)
           :handled)
          ("/cmd"
           (che-tui--run-shell-command session arg)
           :handled)
          ("/list"
           (che-tui--list-sessions session)
           :handled)
          ("/history"
           (if (member (downcase arg) '("inputs" "input" "cmd" "commands"))
               (che-tui-input-render-history 20)
             (let ((n (if (string-empty-p arg) 10 (max 1 (string-to-number arg)))))
               (che-tui--render-recent-history session n)))
           :handled)
          ("/recall"
           (let ((entries (che-tui-input-history-list 30)))
             (if (null entries)
                 (progn
                   (princ (che-tui--dim "  (No input history to recall)\n"))
                   :handled)
               (let ((chosen
                      (if (string-match-p "\\`[0-9]+\\'" arg)
                          (nth (1- (max 1 (string-to-number arg))) entries)
                        (che-tui-term-select "Recall input from history:" entries))))
                 (if (or (null chosen) (string-empty-p chosen))
                     :handled
                   (princ (format "\n%s %s\n"
                                  (che-tui--bold-cyan "[Recalled]")
                                  chosen))
                   (if (or (string-prefix-p "/" chosen)
                           (string-prefix-p "!" chosen))
                       (che-tui--handle-command chosen state)
                     (cons :send chosen)))))))
          ("/clear"
           (che-session-clear session)
           (che-tui-render-clear-expandables)
           (when (fboundp 'che-tui-screen-clear-scrollback)
             (che-tui-screen-clear-scrollback))
           (che-tui--commit-session session)
           (princ "Cleared messages in current session.\n")
           :handled)
          ("/rename"
           (if (string-empty-p arg)
               (princ (concat (che-tui--red "Usage: /rename <name>\n")))
             (if (and (che-tui--store-established-p session)
                      (fboundp 'che-session-set-name))
                 (let ((handle (che-session-set-name session arg)))
                   (che-tui--commit-session session handle))
               (setf (che-session-name session) arg)
               (che-tui--commit-session session))
             (princ (format "Renamed session to: %s (%s)\n"
                            (che-tui--bold arg)
                            (che-session-id session))))
           :handled)
          ("/new"
           (let* ((name (unless (string-empty-p arg) arg))
                  (provider (che-session-model-id session))
                  (model (che-session-model-name session))
                  (auto-save che-session-auto-save)
                  new-session)
             (let ((che-session-auto-save nil))
               (setq new-session (che-session-create name provider model))
               (when (fboundp 'che-cli--ensure-session-directories)
                 (che-cli--ensure-session-directories new-session default-directory)))
             (when auto-save
               (che-session-save new-session))
             (when (fboundp 'che-tui-screen-unpin-user-message)
               (che-tui-screen-unpin-user-message))
             (plist-put state :session new-session)
             (princ (format "Created new session: %s (%s)\n"
                            (che-tui--bold (che-cli--session-label new-session))
                            (che-session-id new-session))))
           :handled)
          ("/continue"
           (let ((sessions (che-session-list)))
             (if (null sessions)
                 (princ (concat (che-tui--red "No saved session to resume.\n")))
               (che-tui--switch-to-session (car sessions) state)))
           :handled)
          ((or "/resume" "/r")
           (if (string-empty-p arg)
               (che-tui--interactive-resume state)
             (condition-case err
                 (let ((target (che-cli--resolve-session (list :resume arg))))
                   (che-tui--switch-to-session target state))
               (error
                (princ (concat (che-tui--red
                                (format "che: %s\n" (error-message-string err))))))))
           :handled)
          ("/model"
           (if (not (string-empty-p arg))
               (che-tui--apply-model-spec session arg)
             (princ (format "Current model: %s\n"
                            (che-tui--green (che-tui--model-label session))))
             (let* ((presets '("kimi-code/kimi-for-coding"
                               "deepseek/deepseek-chat"
                               "deepseek/deepseek-reasoner"
                               "claude/claude-sonnet-4-5"
                               "openai/gpt-5"
                               "gemini/gemini-2.5-pro"))
                    (chosen (che-tui-term-select
                             "Select model (or Enter to keep current):"
                             presets)))
               (when chosen
                 (che-tui--apply-model-spec session chosen))))
           :handled)
          ("/provider"
           (if (string-empty-p arg)
               (princ (format "Current provider: %s\n"
                              (che-tui--green (format "%s" (che-session-model-id session)))))
             (if (and (che-tui--store-established-p session)
                      (fboundp 'che-model-selection--commit))
                 (let ((h (che-model-selection--commit
                           session
                           (lambda (sel) (che-cli--apply-model sel (list :provider arg)))
                           nil)))
                   (che-tui--commit-session session h))
               (che-cli--apply-model session (list :provider arg))
               (che-tui--commit-session session))
             (princ (format "Switched provider to: %s\n"
                            (che-tui--green (che-tui--model-label session)))))
           :handled)
          (_
           (let ((suggestions (che-tui-input-match-commands cmd)))
             (princ (concat (che-tui--red
                             (format "Unknown command: %s (type /help for commands)\n" cmd))))
             (when suggestions
               (princ (che-tui--dim "  Did you mean:\n"))
               (dolist (s (seq-take suggestions 4))
                 (princ (format "    %-32s %s\n"
                                (che-tui--cyan (nth 1 s))
                                (che-tui--dim (nth 2 s)))))))
           :handled)))))))

(defun che-tui-run (parsed)
  "Run the interactive TUI session for PARSED CLI options and return exit code."
  (che-cli--ensure-runtime)
  (che-tui-input-init-history)
  (when (plist-get parsed :session-dir)
    (setq che-session-directory
          (file-name-as-directory
           (expand-file-name (plist-get parsed :session-dir)))))
  (let* ((che-tui-screen-mode (or (plist-get parsed :screen-mode)
                                  che-tui-screen-mode))
         (use-screen (che-tui-screen-supported-p che-tui--initial-read-from-minibuffer))
         (resuming (or (plist-get parsed :continue)
                       (plist-get parsed :resume)))
         (session (che-cli--apply-model
                   (che-cli--resolve-session parsed)
                   parsed))
         (initial-prompt (plist-get parsed :prompt))
         (state (list :session session
                      :model-label-fn #'che-tui--model-label))
         (running t)
         (last-ok t))
    (if (che-session-working-directory session)
        (setq default-directory (che-session-working-directory session))
      (che-session-set-working-directory session default-directory))
    (unwind-protect
        (let ((che-tui-select-input-function
               (or che-tui-select-input-function
                   (lambda (prompt _cands)
                     (if che-tui-screen--active
                         (let ((r (che-tui-screen-read-input prompt nil)))
                           (if (eq r :eof) nil r))
                       (condition-case nil
                           (read-from-minibuffer
                            (che-tui--dim "Select [1-N, filter text, or Enter/q to cancel]: "))
                         (end-of-file nil))))))
              (che-tui-approval-input-function
               (or che-tui-approval-input-function
                   (lambda (_tool _args _sess)
                     (if che-tui-screen--active
                         (let ((r (che-tui-screen-read-input
                                   "Approve tool? [y] once · [s] session · [a] always · [n] deny"
                                   nil)))
                           (if (eq r :eof) "n" r))
                       (condition-case nil
                           (read-from-minibuffer
                            (che-tui--bold-yellow "  Approve tool execution? [y/s/a/n]: "))
                         (end-of-file "n")))))))
          (when use-screen
            (che-tui-screen-clear-scrollback)
            (che-tui-screen-enter state))
          (che-tui-screen-with-output-capture
           (che-tui--render-banner session)
           (when (and resuming (> (length (che-session-messages session)) 0))
             (che-tui--render-recent-history session 6))
           (when (and (stringp initial-prompt) (not (string-empty-p initial-prompt)))
             (if che-tui-screen--active
                 (che-tui-screen-pin-user-message
                  (format "%s %s" (che-tui--bold-cyan "[You]") initial-prompt))
               (princ (format "\n%s %s\n"
                              (che-tui--bold-cyan "[You]")
                              initial-prompt)))
             (setq last-ok (che-tui--run-turn session initial-prompt))))
          (when che-tui-screen--active
            (che-tui-screen-render t))
          (while running
            (let* ((active-session (plist-get state :session))
                   (line (if che-tui-screen--active
                             (let ((raw (che-tui-screen-read-input nil t)))
                               (if (eq raw :eof) nil raw))
                           (che-tui-input-read (che-tui--prompt-string active-session)))))
              (if (null line)
                  (setq running nil)
                (let ((trimmed (string-trim line)))
                  (cond
                   ((string-empty-p trimmed) nil)
                   ((string-prefix-p "\\" trimmed)
                    (let ((body (substring trimmed 1)))
                      (che-tui-screen-with-output-capture
                       (when che-tui-screen--active
                         (che-tui-screen-pin-user-message
                          (format "%s %s" (che-tui--bold-cyan "[You]") body)))
                       (setq last-ok (che-tui--run-turn active-session body)))))
                   (t
                    (let (cmd-result)
                      (che-tui-screen-with-output-capture
                       (setq cmd-result (che-tui--handle-command trimmed state)))
                      (cond
                       ((eq cmd-result :quit)
                        (setq running nil))
                       ((eq cmd-result :handled)
                        (when che-tui-screen--active
                          (che-tui-screen-render t)))
                       ((and (consp cmd-result) (eq (car cmd-result) :send))
                        (che-tui-screen-with-output-capture
                         (setq last-ok
                               (che-tui--run-turn (plist-get state :session)
                                                  (cdr cmd-result)))))
                       (t
                        (che-tui-screen-with-output-capture
                         (when che-tui-screen--active
                           (che-tui-screen-pin-user-message
                            (format "%s %s" (che-tui--bold-cyan "[You]") trimmed)))
                         (setq last-ok
                               (che-tui--run-turn active-session trimmed)))))))))))))
      (when che-tui-screen--active
        (che-tui-screen-exit)))
    (let ((final-session (plist-get state :session)))
      (if (che-tui--store-established-p final-session)
          (ignore-errors (che-cli--await-input final-session))
        (unless (file-exists-p (che-session--file-name (che-session-id final-session)))
          (che-tui--commit-session final-session)))
      (che-cli--emit-session-footer final-session)
      (if last-ok 0 1))))

(provide 'che-tui)
;;; che-tui.el ends here
