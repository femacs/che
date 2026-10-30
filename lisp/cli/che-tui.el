;;; che-tui.el --- Terminal UI for the che command -*- lexical-binding: t -*-

;; Copyright (C) 2026 che contributors
;; License: 1PL (One Public License) - https://license.pub/1pl/

;;; Commentary:

;; Interactive terminal UI (TUI) shared across both the Eliscript and Emacs
;; runtimes.  Provides a multi-turn REPL with real-time streaming output
;; (reasoning, tool calls, content deltas, token usage), session management
;; (--resume / --continue / /resume / /list / /new), quick shell (!cmd),
;; and prints the session ID at the end of the session so it can be resumed.

;;; Code:

(require 'cl-lib)
(require 'subr-x)
(require 'seq)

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

(defvar che-version)
(defvar che-session-directory)
(defvar che--current-session)
(defvar che-ui-request-timeout)
(defvar che-ui-tool-followup-timeout)
(defvar che-cli--turn-timeout)
(defvar che-cli--request-message-id)

(defcustom che-tui-use-streaming t
  "When non-nil, stream reasoning, tool events, and reply chunks in TUI mode."
  :type 'boolean
  :group 'chat)

(defvar che-tui--color-override nil
  "When non-nil, `:always' or `:never' overrides automatic ANSI color detection.")

(defun che-tui--color-enabled-p ()
  "Return non-nil when ANSI escape sequences should be emitted."
  (cond
   ((eq che-tui--color-override :always) t)
   ((eq che-tui--color-override :never) nil)
   ((getenv "NO_COLOR") nil)
   ((equal (getenv "TERM") "dumb") nil)
   (t t)))

(defun che-tui--ansi (code text)
  "Wrap TEXT in ANSI SGR CODE when color is enabled."
  (if (and (stringp text) (not (string-empty-p text)) (che-tui--color-enabled-p))
      (format "\033[%sm%s\033[0m" code text)
    (or text "")))

(defun che-tui--bold (text) (che-tui--ansi "1" text))
(defun che-tui--dim (text) (che-tui--ansi "2" text))
(defun che-tui--italic (text) (che-tui--ansi "3" text))
(defun che-tui--cyan (text) (che-tui--ansi "36" text))
(defun che-tui--bold-cyan (text) (che-tui--ansi "1;36" text))
(defun che-tui--green (text) (che-tui--ansi "32" text))
(defun che-tui--yellow (text) (che-tui--ansi "33" text))
(defun che-tui--red (text) (che-tui--ansi "31" text))
(defun che-tui--magenta (text) (che-tui--ansi "35" text))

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
  "TUI Commands:
  /help, /?                Show this command reference
  /status                  Show current session, model, directory, and turns
  /new [name]              Create and switch to a new session
  /list                    List saved sessions (most recent first)
  /resume <id|name>        Resume a saved session by ID, name, or prefix
  /continue                Resume the most recently updated session
  /rename <name>           Rename the current session
  /model [provider/model]  Show or switch model (e.g. deepseek/deepseek-chat)
  /provider <symbol>       Switch provider symbol (e.g. deepseek, kimi-code)
  /history [count]         Show recent messages in the current session
  /cd [dir]                Change working directory
  /pwd                     Show current working directory
  /clear                   Clear conversation messages in current session
  !<cmd>, /cmd <cmd>       Execute a shell command in the working directory
  \\<text>                  Send literal text starting with / or !
  /quit, /exit, Ctrl-D     Exit TUI and print Session ID
"
  "Help text for interactive TUI slash commands.")

(defun che-tui--render-banner (session)
  "Print the TUI header banner for SESSION."
  (let* ((id (che-session-id session))
         (label (che-cli--session-label session))
         (model (che-tui--model-label session))
         (runtime (che-tui--runtime-name))
         (turns (che-tui--turn-count session))
         (msgs (length (che-session-messages session)))
         (dir (che-tui--short-directory
               (or (che-session-working-directory session) default-directory)))
         (rule (che-tui--dim (make-string 68 ?─))))
    (princ (concat
            rule "\n"
            (che-tui--bold-cyan (format " che %s TUI" (or (bound-and-true-p che-version) "0.1.1")))
            (che-tui--dim (format "  [runtime: %s]" runtime)) "\n"
            (format " Session : %s %s\n"
                    (che-tui--bold label)
                    (che-tui--dim (format "(%s · %d turns, %d messages)" id turns msgs)))
            (format " Model   : %s\n" (che-tui--green model))
            (format " Workdir : %s\n" (che-tui--cyan dir))
            (che-tui--dim " Tip     : /help commands · /resume <id> switch · !cmd shell · /quit exit") "\n"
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
  "Build the interactive prompt string for SESSION."
  (let ((label (che-cli--session-label session))
        (model (che-tui--model-label session))
        (turn (1+ (che-tui--turn-count session))))
    (concat "\n"
            (che-tui--bold-cyan (format "[%s" label))
            (che-tui--dim (format " · %s #%d" model turn))
            (che-tui--bold-cyan "] > "))))

(defun che-tui--format-tool-event (inner)
  "Render one INNER tool event line for TUI output."
  (let* ((kind (plist-get inner :type))
         (tool (or (plist-get inner :tool) "tool"))
         (summary (string-trim (or (plist-get inner :result-summary) "")))
         (short-summary (if (> (length summary) 120)
                            (concat (substring summary 0 120) "...")
                          summary)))
    (pcase kind
      ('tool-call
       (concat (che-tui--yellow (format "  ⚙ %s" tool)) "\n"))
      ('tool-result
       (concat (che-tui--dim
                (format "  ✓ %s%s"
                        tool
                        (if (string-empty-p short-summary)
                            ""
                          (format ": %s" short-summary))))
               "\n"))
      ('tool-error
       (concat (che-tui--red
                (format "  ✗ %s%s"
                        tool
                        (if (string-empty-p short-summary)
                            ""
                          (format ": %s" short-summary))))
               "\n"))
      (_ nil))))

(defun che-tui--run-agent-streaming (session)
  "Run one agent turn for SESSION with real-time TUI streaming output.
Returns the `agent-end' event plist."
  (che-cli--await-input session)
  (let* ((che--current-session session)
         (provider (che-session-model-id session))
         (model (che-session-model-name session))
         (messages (che-ui--prepare-messages-with-tools
                    (che-session-messages session)))
         (transport (if che-tui-use-streaming 'stream 'sync))
         (ended nil)
         (run nil)
         (stopping nil)
         (shutdown-hook nil)
         (in-reasoning nil)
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
              (princ (concat (che-tui--dim "  💭 ───") "\n"))
              (setq in-reasoning nil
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
          (setq run
                (che-agent-start
                 (list :provider provider
                       :model model
                       :messages messages
                       :request-message-id che-cli--request-message-id
                       :session session
                       :project-root (or (che-session-working-directory session)
                                         default-directory)
                       :context-target-path (or (che-session-working-directory session)
                                                default-directory)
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
                                  (setq in-reasoning t))
                                (princ (che-tui--dim
                                        (che-tui--italic
                                         (replace-regexp-in-string "\n" "\n  " delta))))
                                (setq at-line-start (string-suffix-p "\n" delta)))))
                           ('stream-chunk
                            (let ((delta (plist-get event :text)))
                              (when (and (stringp delta) (not (string-empty-p delta)))
                                (funcall close-reasoning)
                                (setq streamed-text t)
                                (princ delta)
                                (setq at-line-start (string-suffix-p "\n" delta)))))
                           ('tool-event
                            (funcall close-reasoning)
                            (unless at-line-start
                              (princ "\n")
                              (setq at-line-start t))
                            (when-let* ((inner (plist-get event :event))
                                        (line (che-tui--format-tool-event inner)))
                              (princ line)))
                           ('model-usage
                            (setq last-usage (plist-get event :usage)))
                           ('agent-end
                            (funcall close-reasoning)
                            (setq ended event)))))))
          (while (and (null ended)
                      (or (null deadline) (< (float-time) deadline)))
            (accept-process-output nil 0.001))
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
                (princ content)
                (unless (string-suffix-p "\n" content)
                  (princ "\n"))))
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
      (remove-hook 'kill-emacs-hook shutdown-hook)
      (funcall stop-owned "TUI waiter left before Agent settlement"))))

(defun che-tui--run-turn (session prompt)
  "Record PROMPT on SESSION and execute one TUI turn."
  (unless (che-session-working-directory session)
    (che-session-set-working-directory session default-directory))
  (let* ((user (che-cli--record-user session prompt))
         (che-cli--request-message-id (che-message-id user))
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

(defun che-tui--handle-command (line state)
  "Handle slash or bang command LINE, mutating plist STATE.
Returns `:quit' to exit TUI, `:handled' to continue REPL, or nil if not a command."
  (let ((session (plist-get state :session))
        (trimmed (string-trim line)))
    (cond
     ((string-prefix-p "!" trimmed)
      (che-tui--run-shell-command session (substring trimmed 1))
      :handled)
     ((not (string-prefix-p "/" trimmed))
      nil)
     (t
      (let* ((space (string-match "[[:space:]]+" trimmed))
             (cmd (downcase (if space (substring trimmed 0 space) trimmed)))
             (arg (if space (string-trim (substring trimmed (match-end 0))) "")))
        (pcase cmd
          ((or "/quit" "/exit" "/q")
           :quit)
          ((or "/help" "/?")
           (princ che-tui--commands-help)
           :handled)
          ("/status"
           (che-tui--render-banner session)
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
           (let ((n (if (string-empty-p arg) 10 (max 1 (string-to-number arg)))))
             (che-tui--render-recent-history session n))
           :handled)
          ("/clear"
           (che-session-clear session)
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
                  (new-session (che-session-create name provider model)))
             (che-session-set-working-directory new-session default-directory)
             (che-tui--commit-session new-session)
             (plist-put state :session new-session)
             (princ (format "Created new session: %s (%s)\n"
                            (che-tui--bold (che-cli--session-label new-session))
                            (che-session-id new-session))))
           :handled)
          ("/continue"
           (let ((sessions (che-session-list)))
             (if (null sessions)
                 (princ (concat (che-tui--red "No saved session to resume.\n")))
               (let ((target (car sessions)))
                 (plist-put state :session target)
                 (when (che-session-working-directory target)
                   (setq default-directory (che-session-working-directory target)))
                 (che-tui--render-banner target)
                 (che-tui--render-recent-history target 6))))
           :handled)
          ((or "/resume" "/r")
           (if (string-empty-p arg)
               (che-tui--handle-command "/continue" state)
             (condition-case err
                 (let ((target (che-cli--resolve-session (list :resume arg))))
                   (plist-put state :session target)
                   (when (che-session-working-directory target)
                     (setq default-directory (che-session-working-directory target)))
                   (che-tui--render-banner target)
                   (che-tui--render-recent-history target 6))
               (error
                (princ (concat (che-tui--red
                                (format "che: %s\n" (error-message-string err))))))))
           :handled)
          ("/model"
           (if (string-empty-p arg)
               (princ (format "Current model: %s\n"
                              (che-tui--green (che-tui--model-label session))))
             (if (and (che-tui--store-established-p session)
                      (fboundp 'che-model-selection--commit))
                 (let ((h (che-model-selection--commit
                           session
                           (lambda (sel) (che-cli--apply-model sel (list :model arg)))
                           nil)))
                   (che-tui--commit-session session h))
               (che-cli--apply-model session (list :model arg))
               (che-tui--commit-session session))
             (princ (format "Switched model to: %s\n"
                            (che-tui--green (che-tui--model-label session)))))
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
           (princ (concat (che-tui--red
                           (format "Unknown TUI command: %s (type /help for commands)\n" cmd))))
           :handled)))))))

(defun che-tui-run (parsed)
  "Run the interactive TUI session for PARSED CLI options and return exit code."
  (che-cli--ensure-runtime)
  (when (plist-get parsed :session-dir)
    (setq che-session-directory
          (file-name-as-directory
           (expand-file-name (plist-get parsed :session-dir)))))
  (let* ((resuming (or (plist-get parsed :continue)
                       (plist-get parsed :resume)))
         (session (che-cli--apply-model
                   (che-cli--resolve-session parsed)
                   parsed))
         (initial-prompt (plist-get parsed :prompt))
         (state (list :session session))
         (running t)
         (last-ok t))
    (if (che-session-working-directory session)
        (setq default-directory (che-session-working-directory session))
      (che-session-set-working-directory session default-directory))
    (che-tui--render-banner session)
    (when (and resuming (> (length (che-session-messages session)) 0))
      (che-tui--render-recent-history session 6))
    (when (and (stringp initial-prompt) (not (string-empty-p initial-prompt)))
      (princ (format "\n%s %s\n"
                     (che-tui--bold-cyan "[You]")
                     initial-prompt))
      (setq last-ok (che-tui--run-turn session initial-prompt)))
    (while running
      (let* ((active-session (plist-get state :session))
             (prompt-str (che-tui--prompt-string active-session))
             (line (condition-case nil
                       (read-from-minibuffer prompt-str)
                     (end-of-file
                      (princ "\n")
                      nil))))
        (if (null line)
            (setq running nil)
          (let ((trimmed (string-trim line)))
            (cond
             ((string-empty-p trimmed) nil)
             ((string-prefix-p "\\" trimmed)
              (setq last-ok
                    (che-tui--run-turn active-session (substring trimmed 1))))
             (t
              (let ((cmd-result (che-tui--handle-command trimmed state)))
                (cond
                 ((eq cmd-result :quit)
                  (setq running nil))
                 ((eq cmd-result :handled)
                  nil)
                 (t
                  (setq last-ok
                        (che-tui--run-turn active-session trimmed)))))))))))
    (let ((final-session (plist-get state :session)))
      (if (che-tui--store-established-p final-session)
          (ignore-errors (che-cli--await-input final-session))
        (unless (file-exists-p (che-session--file-name (che-session-id final-session)))
          (che-tui--commit-session final-session)))
      (che-cli--emit-session-footer final-session)
      (if last-ok 0 1))))

(provide 'che-tui)
;;; che-tui.el ends here
