;;; chat.el --- AI chat executor for Emacs -*- lexical-binding: t -*-

;; Copyright (C) 2026 chat.el contributors

;; Author: chat.el contributors
;; Keywords: chat, ai, llm, tools
;; Version: 0.1.0
;; License: 1PL (One Public License)
;; License URL: https://license.pub/1pl/

;; This file is not part of GNU Emacs.

;; This project is licensed under the One Public License (1PL).
;; See the LICENSE file in the project root or visit
;; https://license.pub/1pl/ for the full license text.

;;; Commentary:

;; Chat.el is a pure Emacs AI executor and work platform.
;; It provides conversation management, tool forging, file operations,
;; and integration with various LLM providers.

;; Usage:
;;   M-x chat              Start or resume a chat session
;;   M-x chat-new-session  Create a new chat session
;;   M-x chat-list-sessions List all saved sessions

;;; Code:

(require 'cl-lib)
(require 'button)
(require 'seq)

;; Prefer newer source files over stale byte-compiled artifacts.
(setq load-prefer-newer t)

;; Add runtime module directories to `load-path`.
(defconst chat-root-directory
  (file-name-directory (or load-file-name buffer-file-name))
  "Repository root directory for the current chat.el checkout.")

(let* ((chat-root chat-root-directory)
       (module-dirs '("lisp/core"
                      "lisp/llm"
                      "lisp/tools"
                      "lisp/ui"
                      "lisp/code"
                      "lisp/agent"
                      "lisp/knowledge"
                      "lisp/plugin"
                      "lisp/cli")))
  (dolist (dir module-dirs)
    (add-to-list 'load-path (expand-file-name dir chat-root))))

;; ------------------------------------------------------------------
;; Version
;; ------------------------------------------------------------------

(defconst chat-version "0.1.0"
  "Current version of chat.el.")

(defun chat-version ()
  "Return chat.el version string."
  chat-version)

;; ------------------------------------------------------------------
;; Configuration Loading
;; ------------------------------------------------------------------

(defun chat--config-file-candidates (&optional root-directory)
  "Return config file candidates for ROOT-DIRECTORY.
Later files override earlier ones."
  (list (expand-file-name "~/.chat.el")
        (expand-file-name "~/.chat/config.el")
        (expand-file-name "chat-config.local.el"
                          (or root-directory chat-root-directory))))

(defun chat-load-config-files (&optional root-directory)
  "Load chat config files for ROOT-DIRECTORY.
Returns the list of files that were loaded."
  (let (loaded-files)
    (dolist (file (chat--config-file-candidates root-directory))
      (when (file-exists-p file)
        (load file nil t)
        (push file loaded-files)))
    (nreverse loaded-files)))

;; ------------------------------------------------------------------
;; Dependencies Loading
;; ------------------------------------------------------------------

;; Load core modules.
(require 'chat-i18n)
(require 'chat-i18n-zh-cn)
(require 'chat-log)
(require 'chat-durable-state)
(require 'chat-legacy-session-export)
(require 'chat-request-diagnostics)
(require 'chat-runtime-status)
(require 'chat-command)
(require 'chat-content)
(require 'chat-message-stage)
(require 'chat-session)
(require 'chat-system-prompt)
(require 'chat-model-selection)
(require 'chat-session-export)
(require 'chat-session-wire)
(require 'chat-user-input)
(require 'chat-requirement)
(require 'chat-event)
(require 'chat-trace)
(require 'chat-eval)
(require 'chat-execution)
(require 'chat-process-plan)
(require 'chat-checkpoint)
(require 'chat-workspace)
(require 'chat-task)
(require 'chat-closeout)
(require 'chat-repl)
(require 'chat-extension-trust)
(require 'chat-runtime-hook)
(require 'chat-session-index)
(chat-session-index-install)
(require 'chat-session-tree)
(require 'chat-transcript)
(require 'chat-align)
(require 'chat-markdown)
(require 'chat-mdp)
  (require 'chat-memory)
  (require 'chat-work-context)
(require 'chat-settings)
(require 'chat-work-plan)
(require 'chat-goal)
(require 'chat-plan-mode)
(require 'chat-project)
(require 'chat-work-target)
(require 'chat-stream)
(require 'chat-context)
(require 'chat-context-budget)
(require 'chat-context-resident)
(require 'chat-session-log)
(require 'chat-scratch)
(require 'chat-notes)
(require 'chat-knowledge)
(require 'chat-files)
(require 'chat-reading)
(require 'chat-authorization)
(require 'chat-approval)
(require 'chat-approval-guard)

;; Load LLM providers.
(require 'chat-llm-request)
(require 'chat-llm-provider-router)
(require 'chat-llm)
(require 'chat-llm-claude)
(require 'chat-llm-custom-gateway)
(require 'chat-llm-kimi)
(require 'chat-llm-kimi-code)
(require 'chat-llm-openai)
(require 'chat-llm-compatible-providers)
(require 'chat-llm-gemini)
(require 'chat-connection-profile)
(require 'chat-ollama-runtime)
(require 'chat-model-runtime)
(require 'chat-session-title)

;; Load declarative agent extensions before built-in profiles.
(require 'chat-skill)
(require 'chat-agent-profile)
(require 'chat-run-capability)
(require 'chat-run-intervention)

;; Load tool modules.
(require 'chat-command-gate)
(require 'chat-tool-forge)
(require 'chat-tool-forge-ai)
(require 'chat-tool-caller)
(require 'chat-tool-shell)
(require 'chat-tool-process)
(require 'chat-tool-vcs)
(require 'chat-tool-workspace)
(require 'chat-work)
(require 'chat-timer)
(require 'chat-mcp)
(require 'chat-subagent)
(require 'chat-capability-packs)

;; Load the agent kernel after transports and tooling.
(require 'chat-agent)
;; Overflow recovery needs the kernel, so it loads after it.
(require 'chat-agent-compaction)
(require 'chat-agent-wire)
(chat-agent-wire-install)
(require 'chat-coding-eval)

;; Plugin host: Emacs-native tools and optional user plugins.
(require 'chat-plugin)
(require 'chat-plugin-emacs)

;; Load configuration before persisted tools or plugins are started, so
;; local policy can tighten capability exposure on first registration.
(chat-load-config-files chat-root-directory)
(chat-llm-custom-gateway-register-providers)

(chat-execution-initialize)
(chat-repl-initialize)
(chat-checkpoint-install)

(chat-tool-forge-load-all)
(chat-files-register-built-in-tools)
(chat-work-load-tasks)
(chat-timer-load)
(chat-timer-install)
(chat-work-register-tools)
(chat-mcp-configure-servers)
(chat-mcp-register-tools)
(chat-subagent-register-tools)
(chat-capability-register-tools)
(chat-session-log-register-tools)
(chat-memory-register-tools)
(chat-notes-register-tools)
(chat-knowledge-register-tools)
(chat-plugin-provide 'tools t)
(chat-plugin-load-user-files)
(chat-plugin-start-enabled)

;; Load UI after tooling has been registered.
(require 'chat-request-panel)
(require 'chat-mdp-view)
(require 'chat-task-view)
(require 'chat-observability-view)
(require 'chat-context-view)
(require 'chat-settings-view)
(require 'chat-system-prompt-editor)
(require 'chat-ui)
(require 'chat-cli)

;; Load code capability (optional)
(when (locate-library "chat-code")
  (require 'chat-context-code)
  (require 'chat-edit)
  (require 'chat-code-preview)
  (require 'chat-code-intel)
  (require 'chat-code-intelligence)
  (require 'chat-repo-map)
  (require 'chat-code-lsp)
  (require 'chat-code-verify)
  (require 'chat-code-review)
  (require 'chat-code-collaboration)
  (require 'chat-coding-acceptance)
  (require 'chat-code-refactor)
  (require 'chat-code-git)
  (require 'chat-code-perf)
  (require 'chat-code))

(require 'chat-eval-scenarios)

(chat-workspace-initialize)

;; ------------------------------------------------------------------
;; Customization
;; ------------------------------------------------------------------

(defgroup chat nil
  "AI chat executor for Emacs."
  :group 'applications
  :prefix "chat-")

(defcustom chat-default-model 'kimi-code
  "Default LLM model to use for new sessions."
  :type 'symbol
  :group 'chat)

(defcustom chat-auto-save t
  "Whether to automatically save sessions after each message."
  :type 'boolean
  :group 'chat)

(defcustom chat-session-list-page-size 5
  "Number of recent sessions initially shown by session pickers.

Session storage and internal indexes always retain the complete list.
Interactive session surfaces reveal older entries in batches of this
size when the user chooses the more-sessions action."
  :type '(integer :tag "Sessions per page")
  :safe (lambda (value) (and (integerp value) (> value 0)))
  :group 'chat)

(defcustom chat-commands-help
  "Talking to the Model:
  /send <message>       - Send and record it; the model may use tools and
                          take several steps. Same as typing with no prefix.
  /send                 - Send all inert /stage drafts as one user turn
  /quick <question>     - Ask once, without recording it or using tools.
                          Also /? and the shorthand ?<question>
  /stage <draft>        - Store an editable draft without requesting the model
  /stage                - List staged drafts with order and time
  /stage edit N <draft> - Edit a draft without changing its identity
  /stage move N M       - Move draft N to display position M
  /stage recall N       - Restore draft N to the input area
  /stage drop [N|all]   - Discard a position, the last draft, or all drafts
  /stage clear          - Discard every staged draft
  /pause                - Pause at the earliest safe persisted boundary
  /hold                 - Hold immediately before the next model request
  /resume               - Continue the paused or held Agent run exactly once
  /stop                 - Force-stop the Agent run and all controllable work
  /cancel               - Alias /stop for Agent runs; otherwise cancel a request
  /deadline <time> <message>
                        - Queue work with an RFC3339 deadline; preempt only when
                          a bounded runtime checkpoint would miss it
  /help [topic]         - This help, or only the lines mentioning topic
  /model <name>         - Switch this session's model (C-c C-m, no name prompts)
                          A model the request preflight refuses is marked
                          (unavailable) in the menu; declare its :context-window
                          on the provider registration, or a capability recipe,
                          and it becomes selectable
  /system-prompt [status|reload|edit]
                        - Inspect, explicitly reload or edit the root prompt
  /ollama launch        - Start one asynchronously managed local Ollama runtime
  /ollama status        - Report process ownership and API readiness
  /ollama stop          - Stop only the exact Ollama process chat.el owns

Persistent REPL:
  /repl start shell     - Start an isolated persistent shell
  /repl start clojure   - Start the official Clojure CLI adapter
  /repl eval <code>     - Queue code without changing input mode
  /repl interrupt       - Interrupt the active input; reset before reuse
  /repl reset           - Start a clean process generation
  /repl status|adapters - Inspect the selected REPL or available adapters
  /repl close           - Close the REPL and release its process tree

/send and /quick are the two ways of asking, and the difference is what
is kept: /send is the conversation, written down and answered by a run
that can read files and work in steps. /quick is a question asked beside
the conversation -- nothing is recorded and no tools are used, which is
what makes it cheap and what makes it forgettable.

Sessions:
  /new                  - Choose a working directory and create anonymously
  /rename [name]        - Rename the current session
  /list                 - List all sessions
  /save                 - Save current session
  /clear                - Discard this conversation, keeping the session
  /goal                 - Show the durable objective and its stopping condition
  /goal <objective> :: <condition>
                        - Create a persistent Goal for this session
  /goal pause|resume|cancel|clear
                        - Control the Goal lifecycle explicitly
  /plan on              - Enter read-only Plan Mode for research and planning
  /plan approve         - Approve the submitted plan and leave Plan Mode
  /plan reject <note>   - Return the plan for revision with feedback
  /plan cancel          - Cancel Plan Mode without approving the plan
  M-x chat-session-tree-open - Browse saved sessions as a tree
  M-x chat-ui-checkpoint-list - Inspect recoverable session checkpoints
  M-x chat-ui-checkpoint-create - Create an explicit checkpoint
  M-x chat-ui-checkpoint-rollback-code - Restore runtime-owned files
  M-x chat-ui-checkpoint-rollback-conversation - Branch conversation history
  M-x chat-ui-checkpoint-rollback-both - Restore files, then branch history

Quick Shell (Hybrid Mode):
  !<cmd>                - Execute shell command directly
  /cmd <cmd>            - Same as !<cmd>. Also /!
  !!                    - Repeat the last shell command
  !cd <dir>             - Change working directory (bare cd goes home)
  /cd [dir]             - Change working directory (no dir prompts)
  /pwd                  - Show the working directory
  /root [dir]           - Show or move the session's stable root directory
  /target list|detect   - Inspect registered or detected work targets
  /target add <dir>     - Register one detected work target
  /target use <id|name> - Select the active work target
  /target remove <id>   - Remove an unused registration only
  \\<text>               - Send text as is, even if it starts with ! or /

The working directory belongs to the session, so it is restored when the
session is reopened, and relative AI operations run there too.  The root
directory is a separate stable conversation and instruction anchor.  A
registered active work target supplies explicit project identity and file
scope; neither root nor cwd silently substitutes for it.
  M-x chat-ui-workspace-enable - Move this session into an owned worktree
  M-x chat-ui-workspace-status - Inspect and reconcile workspace ownership
  M-x chat-ui-workspace-release - Return to the source checkout

Fullwidth punctuation works wherever command syntax appears, so ！ ？ ／
and an ideographic space all reach the same commands.  A command argument
is never rewritten, so a shell body or question keeps its own
punctuation.

Keys:
  RET                   - Send
  S-RET                 - New line without sending
  C-g / C-c C-c         - Cancel the current request
  C-c C-n / C-c C-l     - New session / list sessions
  C-c C-m               - Switch model
  C-c C-e / C-c C-g     - Edit last message / regenerate last response
  C-c C-s / C-c C-p     - Request status / request panel
  C-c C-z               - Enter read-only Plan Mode
  C-c C-o / C-c C-y     - Attach a file / paste a clipboard image
  C-c C-x                - Remove a staged attachment
  C-c C-t               - Toggle auto-approval for this session
  C-c C-q / C-c C-SPC   - Quote active region / ask about it
  C-c C-d               - Show or fold all detail
  C-c C-u               - Show or hide the Markdown markers
  M-p / M-n             - Recall earlier / later input
  C-a                   - Go to the start of what you typed
  TAB                   - Expand the common command or path prefix; never select
  C-c C-h               - This help

Auto (Default Command):
  Plain input runs through one command, and by default that command is
  /send. Work that comes in runs claims it: `!ls' makes /cmd the default
  so the next line is another shell command, and /stage does the same for
  drafts. Anything that asks the model hands it back to /send, so a
  question always gets you out of shell mode.
  /auto            - Say what plain input currently runs through
  /auto cmd        - Send plain input to the shell
  /auto off        - Send plain input back to the model
  \\<text>          - One line straight to the model, whatever auto says
  While it is not /send, the input prompt says which command holds it and
  the status line says `auto: /cmd'. An explicit /command always means
  itself, and while a response is running plain input steers that run
  rather than the default command.

Approval (who decides whether a tool call runs):
  /approve            - Say which mode is in force, and where it was set
  /approve manual     - Granted calls run, everything else asks (default)
  /approve guarded    - A guard model decides and nothing asks; a denial
                        goes back to the assistant, which may take another
                        route. Accepts the old name `auto'.
  /approve dangerous  - Everything runs unsandboxed, command gate off; asks to confirm
  When asked, you can allow once, authorize this exact operation for the
  session, remember the exact operation for bounded reuse, or deny it.
  M-x chat-authorization-list shows usable records, and
  M-x chat-authorization-clear-persistent revokes the persistent store.

Language:
  Set `chat-language' for the interface, or leave it at `auto' to follow
  the Emacs language environment. Command names have translations: /auto
  and /自动 are the same command, and completion offers the names of the
  language in use. Names from any language are always accepted.
  `chat-reply-language' is what the model is told to answer in, and
  `chat-prompt-language' is the language of the instructions it is sent.
  Both follow `chat-language' unless set. Pin `chat-prompt-language' to
  `en' if a translated prompt starts behaving worse than the English one.

Reading a Reply:
  A run reasons, calls tools, reads results and only then answers, and
  all of it is kept.  Reasoning and tool work start folded behind a
  summary row; press RET or click it to open that group.  Prose the run
  produced on the way to its answer shows in italics, so it can be read
  without being mistaken for the answer.  C-c C-d opens or folds
  everything at once.

Coding Sessions:
  M-x chat-code-start        - Start a session with project context
  M-x chat-code-from-chat    - Give this session code capability
  C-c C-a / C-c C-k          - Accept / reject a proposed edit
  C-c C-v                    - View the proposed edit as a diff
  C-c C-f                    - Focus a file
  C-c C-r                    - Rebuild project context

Code capability is a property of the session, not a separate buffer: it
adds project context, coding rules and edit proposals to the same chat.
The edit and context keys do nothing in a session without it.

Working Notes:
  - Quote commands fill the input area so you can refine the question;
    ask commands send immediately.
  - The request panel shows execution detail without filling the
    transcript with it.
  - Preview an edit in *chat-preview* before accepting it.
  - A file write approval can also allow one directory subtree.
  - Typing a path-like token in the input area completes file names.
  - For long documents, work section by section rather than asking for
    one giant response; use targeted edits on existing files and whole
    writes only for new ones.

Reading Workflow:
  M-x chat-quote-region       - Quote active region into chat
  M-x chat-quote-defun        - Quote defun at point into chat
  M-x chat-quote-near-point   - Quote nearby context into chat
  M-x chat-quote-current-file - Quote current file into chat
  M-x chat-ask-region         - Ask about active region
  M-x chat-ask-defun          - Ask about defun at point
  M-x chat-ask-near-point     - Ask about nearby context
  M-x chat-ask-current-file   - Ask about current file

Memory (/memory <subcommand>):
  /memory status            - Counts, tier breakdown and automatic state
  /memory list              - Open the memory view
  /memory show <id>         - Show one item with its provenance
  /memory edit              - Edit the curated memory note
  /memory archive <id>      - Withdraw an item, keeping it findable
  /memory delete <id>       - Remove an item for good
  /memory recall <text>     - Strongest matching items
  /memory exhaustive <text> - Everything matching, with the reasons

Knowledge (/knowledge <subcommand>):
  /knowledge list           - Mounted sources and what was refused
  /knowledge status         - Mount state, page counts and stale notes
  /knowledge show <source>  - One source in detail
  /knowledge search <text>  - Search the indexed pages
  /knowledge read <source> <path> - Read one page
  /knowledge reload         - Validate the declarations again
  /knowledge open           - Open the knowledge directory

Notes (/notes <subcommand>):
  /notes list               - List the note index
  /notes read <category/slug> - Read one note
  /notes new <category> <title> - Create a note and edit it
  /notes search <text>      - Find notes by index fields or body
  /notes index rebuild      - Rebuild the derived index
  /notes open               - Open the notes directory
  /notes ingest <source>    - Distil a knowledge source into a note

In the chat buffer, type a message and press RET to send it."
  "Help text displayed for chat commands.

This is the English text and the reference every translation is checked
against.  `chat-help-text' is what the surface actually shows; it returns
the catalog entry for the current language and falls back to this."
  :type 'string
  :group 'chat)

(defun chat-help-text ()
  "Return the help text in the language the user reads.

Someone who cannot tell what the surface does will not go reading the
source to find out, so this is the one string worth translating before
any other."
  (chat-i18n 'help-text chat-commands-help))

;; ------------------------------------------------------------------
;; Main Entry Points
;; ------------------------------------------------------------------

(defun chat--canonical-working-directory (path)
  "Return PATH as the canonical working directory, or refuse it.

Two mistakes are possible and they are named as such: a path that is not there
and a file where a directory was meant.  Saying ``does not exist'' about a path
that is plainly there sends the reader looking for the wrong problem.

The answer is expanded, resolved and slash-terminated, so that one directory
reached by different routes -- a symlink and its target, with and without a
trailing slash -- is one identity for a session's root and its work targets."
  (let ((expanded (expand-file-name (substitute-in-file-name path))))
    (cond
     ((file-directory-p expanded)
      (file-name-as-directory (file-truename expanded)))
     ((file-exists-p expanded)
      (user-error "Not a directory: %s" expanded))
     (t
      (user-error "Working directory does not exist: %s" expanded)))))

(defun chat--unquote-pasted-path (path)
  "Remove one matching quote pair around pasted PATH."
  (let ((text (string-trim (or path ""))))
    (if (and (> (length text) 1)
             (memq (aref text 0) '(?\" ?'))
             (= (aref text 0) (aref text (1- (length text)))))
        (substring text 1 -1)
      text)))

(defun chat--read-working-directory ()
  "Read and validate one working directory.

The minibuffer starts empty, so a path pasted from the clipboard is taken as
the path itself and is never appended to something already there.  The current
directory is the default and stays visible in the prompt: RET with nothing
typed chooses it, and `M-n' pulls it into the minibuffer to be edited in place
-- delete its last component, complete the next one with TAB.  Completion runs
against the current directory, so TAB on the empty minibuffer lists what is
inside it."
  (let* ((current (file-name-as-directory (expand-file-name default-directory)))
         ;; No INITIAL: pre-filling the path to make it editable is what makes
         ;; pasting one impossible, and the two cannot both be guessed from
         ;; the text.  `M-n' gives the editing without the pre-fill.
         (input (read-directory-name
                 (format "Working directory (default %s): " current)
                 current current))
         (path (chat--unquote-pasted-path input)))
    (chat--canonical-working-directory
     (if (string-blank-p path) current path))))

;;;###autoload
(defun chat ()
  "Start or resume a chat session.

If there are existing sessions, prompts to select one.
Otherwise, creates a new session."
  (interactive)
  (let ((sessions (chat-session-list)))
    (when-let ((report (chat-session-unreadable-report)))
      (message "%s" report))
    (if sessions
        (chat--select-or-create-session sessions)
      (chat-new-session))))

;;;###autoload
(defun chat-new-session (&optional directory model name)
  "Create and open a session rooted at DIRECTORY.

Interactive creation asks for the working directory first and creates an
anonymous session.  MODEL defaults to `chat-default-model'.  NAME exists for
programmatic callers that deliberately create an already named session."
  (interactive)
  (let* ((working-directory
          ;; One answer for both callers: the prompt's own validation is the
          ;; validation here, so a programmatic caller passing a file gets the
          ;; same message as someone who typed it.
          (chat--canonical-working-directory
           (or directory
               (chat--read-working-directory))))
         (model-id (or model chat-default-model))
         (auto-save chat-session-auto-save)
         session)
    (let ((chat-session-auto-save nil))
      (setq session (chat-session-create name model-id))
      (chat-work-target-initialize-session session working-directory))
    (when auto-save
      (chat-session-save session))
    (chat--open-session session)))

;;;###autoload
(defun chat-rename-session (&optional name)
  "Rename the current chat session to NAME.

An interactive call prompts for NAME.  Manual naming always wins over an
automatic title request already in flight."
  (interactive)
  (unless chat--current-session
    (user-error "No session here"))
  (let ((new-name
         (or name
             (read-string "Session name: "
                          (unless (chat-session-anonymous-p
                                   chat--current-session)
                            (chat-session-name chat--current-session))))))
    (chat-session-set-name chat--current-session new-name 'manual)
    (rename-buffer (chat--buffer-name chat--current-session) t)
    (when (fboundp 'chat-ui--redraw-conversation)
      (chat-ui--redraw-conversation))
    (message "Session renamed to %s"
             (chat-session-display-name chat--current-session))))

;;;###autoload
(defun chat-list-sessions ()
  "Display recent saved sessions with incremental access to older ones."
  (interactive)
  (let ((sessions (chat-session-list))
        (report (chat-session-unreadable-report)))
    (when report (message "%s" report))
    (with-current-buffer (get-buffer-create "*Chat Sessions*")
      (special-mode)
      (setq-local chat--session-list-sessions sessions)
      (setq-local chat--session-list-visible-count
                  (min (length sessions) (chat--session-page-size)))
      (chat--render-session-list)
      (pop-to-buffer (current-buffer)))))

(define-error 'chat-session-target-error
  "Cannot resolve chat session" 'user-error)

(define-error 'chat-session-target-ambiguous
  "Chat session name is ambiguous" 'chat-session-target-error)

(defun chat-resolve-session (&optional session)
  "Resolve SESSION to one authoritative `chat-session'.

SESSION may be a session object, an exact id or a unique durable name.  Nil
means the current chat buffer's session and fails outside one.  Exact ids win
over names; an ambiguous name never selects an arbitrary session."
  (cond
   ((chat-session-p session) session)
   ((null session)
    (or (and (boundp 'chat--current-session) chat--current-session)
        (signal 'chat-session-target-error '("No current chat session"))))
   ((not (and (stringp session) (not (string-empty-p session))))
    (signal 'chat-session-target-error
            (list "Session must be an object, exact id, or unique name")))
   ((chat-session-exists-p session)
    (chat-session-load session))
   (t
    (let ((matches
           (seq-filter
            (lambda (candidate)
              (equal session (chat-session-name candidate)))
            (chat-session-list))))
      (pcase (length matches)
        (1 (car matches))
        (0 (signal 'chat-session-target-error
                   (list (format "Session not found: %s" session))))
        (_ (signal 'chat-session-target-ambiguous
                   (list (format "Session name is ambiguous: %s" session)))))))))

(defun chat--read-session-reference ()
  "Read one session reference with id-qualified display labels."
  (let* ((sessions (chat-session-list))
         (candidates
          (mapcar
           (lambda (session)
             (cons (format "%s [%s]"
                           (chat-session-display-name session)
                           (chat-session-id session))
                   (chat-session-id session)))
           sessions))
         (choice (completing-read
                  (if-let ((report (chat-session-unreadable-report)))
                      (format "Open session (%s): " report)
                    "Open session: ")
                  candidates nil t)))
    (or (cdr (assoc choice candidates))
        (signal 'chat-session-target-error '("No session selected")))))

;;;###autoload
(defun chat-open-session (&optional session)
  "Open SESSION and return its chat buffer.

Programmatic callers may pass a session object, exact id or unique name."
  (interactive (list (chat--read-session-reference)))
  (chat--open-session (chat-resolve-session session)))

;;;###autoload
(defun chat-send (text &optional session mode content-parts)
  "Send TEXT to SESSION through MODE and return its durable input entry.

SESSION follows `chat-resolve-session'.  MODE is one of `append', `queue' or
`interrupt' and defaults to the target buffer's current send mode.
CONTENT-PARTS is a list of typed attachments.  The target buffer's visible
draft and staged attachments are not changed."
  (interactive (list (read-string "Message: ")))
  (let* ((resolved (chat-resolve-session session))
         (buffer (chat--ensure-session-buffer resolved)))
    (with-current-buffer buffer
      (chat-ui-submit-message text mode content-parts))))

;;;###autoload
(defun chat-cmd (command &optional session)
  "Run COMMAND in SESSION and return its durable input entry.

COMMAND may include or omit the leading slash.  It must resolve through the
same command registry used by typed input."
  (interactive (list (read-string "Chat command: /")))
  (let* ((resolved (chat-resolve-session session))
         (buffer (chat--ensure-session-buffer resolved)))
    (with-current-buffer buffer
      (chat-ui-submit-command command))))

;;;###autoload
(defun chat-switch-session-root (directory &optional session)
  "Set SESSION's stable root to DIRECTORY without moving its working directory."
  (interactive (list (read-directory-name "Session root: " default-directory nil t)))
  (let ((resolved (chat-resolve-session session)))
    (chat-session-set-root-directory resolved
                                     (chat-work-target-canonical-directory directory))))

;;;###autoload
(defun chat-switch-session-workdir (directory &optional session)
  "Set SESSION's working directory to DIRECTORY and update its live buffer."
  (interactive (list (read-directory-name "Working directory: " default-directory nil t)))
  (let* ((resolved (chat-resolve-session session))
         (canonical (chat-work-target-canonical-directory directory))
         (buffer (chat--ensure-session-buffer resolved)))
    (with-current-buffer buffer
      (setq-local default-directory canonical)
      (chat-session-set-working-directory resolved canonical))))

;;;###autoload
(defun chat-add-session-target (directory &optional session)
  "Detect and register DIRECTORY as a work target of SESSION."
  (interactive (list (read-directory-name "Add work target: " default-directory nil t)))
  (chat-work-target-register (chat-resolve-session session) directory))

;;;###autoload
(defun chat-switch-session-target (target &optional session)
  "Select TARGET by exact id or unambiguous name in SESSION."
  (interactive
   (let* ((resolved (chat-resolve-session nil))
          (choices
           (mapcar (lambda (candidate)
                     (cons (format "%s [%s]"
                                   (chat-work-target-name candidate)
                                   (chat-work-target-id candidate))
                           (chat-work-target-id candidate)))
                   (chat-work-target-list resolved)))
          (choice (completing-read "Work target: " choices nil t)))
     (list (or (cdr (assoc choice choices)) choice) resolved)))
  (chat-work-target-select (chat-resolve-session session) target))

;; ------------------------------------------------------------------
;; Internal Functions
;; ------------------------------------------------------------------

(defconst chat--more-sessions-label "More sessions..."
  "Completion candidate used to reveal another page of sessions.")

(defconst chat--new-session-label "New session..."
  "Completion candidate used to create an anonymous session by directory.")

(defvar-local chat--session-list-sessions nil
  "Complete ordered session list behind the session-list buffer.")

(defvar-local chat--session-list-visible-count 0
  "Number of sessions currently visible in the session-list buffer.")

(defun chat--session-page-size ()
  "Return a valid positive session page size."
  (if (and (integerp chat-session-list-page-size)
           (> chat-session-list-page-size 0))
      chat-session-list-page-size
    5))

(defun chat--render-session-list ()
  "Render the current incremental session list buffer."
  (let ((inhibit-read-only t)
        (sessions chat--session-list-sessions))
    (erase-buffer)
    (insert "Chat Sessions\n")
    (insert "============\n\n")
    (if sessions
        (let* ((total (length sessions))
               (visible-count (min chat--session-list-visible-count total)))
          (insert (format "Showing %d of %d, newest first\n\n"
                          visible-count total))
          (dolist (session (seq-take sessions visible-count))
            (insert (format "• %s\n" (chat-session-display-name session)))
            (insert (format "  ID: %s\n" (chat-session-id session)))
            (insert (format "  Model: %s\n" (chat-session-model-id session)))
            (insert (format "  Updated: %s\n\n"
                            (format-time-string
                             "%Y-%m-%d %H:%M"
                             (chat-session-updated-at session)))))
          (when (< visible-count total)
            (insert-text-button
             chat--more-sessions-label
             'follow-link t
             'help-echo "Show more saved sessions"
             'action #'chat--session-list-show-more)
            (insert "\n")))
      (insert "No sessions found.\n")
      (insert "Create one with M-x chat-new-session\n"))
    (goto-char (point-min))))

(defun chat--session-list-show-more (_button)
  "Reveal another page in the current session list buffer."
  (setq chat--session-list-visible-count
        (min (length chat--session-list-sessions)
             (+ chat--session-list-visible-count
                (chat--session-page-size))))
  (chat--render-session-list))

(defun chat--select-or-create-session (sessions)
  "Prompt user to select from ordered SESSIONS or create new.

Only the newest page is offered initially.  Choosing the more-sessions
candidate adds another page without discarding the current candidates."
  (let ((visible-count (min (length sessions) (chat--session-page-size)))
        choice
        names)
    (while
        (progn
          (setq names (mapcar #'chat-session-display-name
                              (seq-take sessions visible-count)))
          (setq choice
                (completing-read
                 "Select session: "
                 (append (list chat--new-session-label)
                         names
                         (when (< visible-count (length sessions))
                           (list chat--more-sessions-label)))
                 nil
                 t))
          (when (string= choice chat--more-sessions-label)
            (setq visible-count
                  (min (length sessions)
                       (+ visible-count (chat--session-page-size))))
            t)))
    (cond
     ((string= choice chat--new-session-label)
      (chat-new-session))
     ((member choice names)
      (let ((session (cl-find choice sessions
                              :key #'chat-session-display-name
                              :test #'string=)))
        (chat--open-session session)))
     (t
      (user-error "Unknown session: %s" choice)))))

(defun chat--open-session (session)
  "Open SESSION in a chat buffer.

SESSION is a chat-session struct.  There is one surface: code capability
changes what the session carries into a request and which commands apply,
not how the conversation is drawn.  Two surfaces meant two of everything
underneath, and the two copies drifted -- a code session never read the
project's own instructions, a plain one reformatted code blocks
incorrectly mid-stream -- so each fix only ever landed on one side."
  (chat--open-chat-session session))

(defvar-local chat--session-event-open nil
  "Session id whose open lifecycle event belongs to this buffer.")

(defun chat--record-session-ended ()
  "Record that this buffer no longer presents its current session."
  (when (and chat--session-event-open chat--current-session)
    (chat-event-emit
     'session-ended
     :session-id chat--session-event-open
     :source 'ui
     :subject chat--current-session
     :payload
     (list (cons 'reason "buffer-closed")
           (cons 'name (chat-session-name chat--current-session))))
    (setq chat--session-event-open nil)))

(defun chat--record-session-started (session)
  "Record that this buffer now presents SESSION."
  (setq chat--session-event-open (chat-session-id session))
  (chat-event-emit
   'session-started
   :session-id chat--session-event-open
   :source 'ui
   :subject session
   :payload
   (delq nil
         (list (cons 'reason "buffer-opened")
               (cons 'name (chat-session-name session))
               (when-let* ((model (chat-session-model-id session)))
                 (cons 'model (format "%s" model))))))
  (add-hook 'kill-buffer-hook #'chat--record-session-ended nil t)
  (add-hook 'change-major-mode-hook #'chat--record-session-ended nil t))

(defun chat-prepare-session-buffer (session)
  "Apply the session-level setup every chat surface needs to SESSION.

Called from both surfaces so neither can drift out of the other's
behaviour.  Everything here is a property of the session rather than of
how it is drawn, which is why it does not belong in either display."
  (setq-local chat--current-session session)
  (chat--record-session-started session)
  ;; Without this the buffer would inherit the directory of whatever
  ;; buffer happened to be current, discarding the directory this
  ;; session was pointed at.
  (when-let ((directory (chat-session-working-directory session)))
    (setq-local default-directory directory))
  ;; Pin the root on first open: the fallbacks (code project root, then
  ;; working directory) are sensible anchors, but both can move.  Once
  ;; recorded, only an explicit /root moves it.
  (unless (chat-session-metadata-get session 'root-directory)
    (when-let ((root (chat-session-root-directory session)))
      (chat-session-set-root-directory session root)))
  (chat-system-prompt-initialize-session session)
  ;; Scratch space is created here rather than on first write so that
  ;; the path named in the system prompt exists by the time the model
  ;; is told about it.  Pruning rides along because this is the moment
  ;; nothing is mid-write, and it spares the session being opened.
  (chat-scratch-session-directory session t)
  (chat-scratch-prune (chat-session-id session))
  ;; Knowledge mounts are validated when a session opens, not when the first
  ;; request happens to need them.  A mount that was validated for an earlier
  ;; session in this process would otherwise be reused after the material
  ;; changed, which is exactly the staleness the revision in every citation
  ;; exists to make visible.  A source that fails is reported by the catalog
  ;; and must not stop the session from opening.
  (when (fboundp 'chat-knowledge-reload)
    (ignore-errors (chat-knowledge-reload)))
  (setq chat--last-session-id (chat-session-id session)))

(defun chat--open-chat-session (session)
  "Open SESSION on the plain chat surface."
  (pop-to-buffer (chat--ensure-session-buffer session)))

(defun chat--session-buffer (session)
  "Return the live buffer presenting SESSION, or nil."
  (seq-find
   (lambda (buffer)
     (let ((candidate (buffer-local-value 'chat--current-session buffer)))
       (and (chat-session-p candidate)
            (equal (chat-session-id candidate)
                   (chat-session-id session)))))
   (buffer-list)))

(defun chat--ensure-session-buffer (session)
  "Return SESSION's existing buffer or create and initialize one."
  (or (chat--session-buffer session)
      (let ((buffer
             (get-buffer-create
              (generate-new-buffer-name (chat--buffer-name session)))))
        (with-current-buffer buffer
          (chat-mode)
          (chat-prepare-session-buffer session)
          (chat-ui-setup-buffer session))
        buffer)))

(defun chat--buffer-name (session)
  "Return the chat buffer name for SESSION."
  (format "*chat:%s*" (chat-session-display-name session)))

;; ------------------------------------------------------------------
;; Chat Mode
;; ------------------------------------------------------------------

(defvar chat--current-session nil
  "Current session in this chat buffer.")

(defvar chat--last-session-id nil
  "Most recently opened chat session id.")

(defun chat-show-help ()
  "Display the chat help buffer.

The help ends with a line about the chat buffer, and this is not the chat
buffer: RET here scrolls, because `view-mode' owns it.  So the footer
says what the keys do where the reader actually is.  Advice that is true
somewhere else is the same as advice that is wrong."
  (interactive)
  (with-current-buffer (get-buffer-create "*Chat Help*")
    (let ((inhibit-read-only t))
      (erase-buffer)
      (insert (chat-help-text))
      (insert "\n\n")
      (insert (chat-i18n
               'help-buffer-footer
               "This is the help buffer: SPC and DEL scroll it, q closes it."))
      (insert "\n")
      (goto-char (point-min))
      (view-mode 1))
    (pop-to-buffer (current-buffer))))

(defvar chat-mode-map
  (let ((map (make-sparse-keymap)))
    ;; Composing and sending.
    (define-key map (kbd "RET") 'chat-ui-send-message)
    ;; `<S-return>' is the GUI key; `S-RET' is what a terminal sends, and
    ;; they are genuinely different events.  Binding only the first left
    ;; terminal users with no way to type a second line.  `C-j' is there
    ;; because many terminals cannot send either one.
    (define-key map (kbd "<S-return>") 'chat-ui-insert-newline)
    (define-key map (kbd "S-RET") 'chat-ui-insert-newline)
    (define-key map (kbd "C-j") 'chat-ui-insert-newline)
    (define-key map (kbd "C-g") 'chat-ui-cancel-response)
    ;; `C-c C-c' is the conventional "stop what this mode is doing" key.
    ;; Keep `C-g' as the shortest route, but do not make cancellation depend
    ;; on the reader having first opened the help buffer.
    (define-key map (kbd "C-c C-c") 'chat-ui-cancel-response)
    ;; Prefix expansion is intentionally not `completion-at-point': a
    ;; completion session can own RET and turn sending into two steps.
    (define-key map (kbd "TAB") 'chat-ui-complete-input)
    ;; Sessions.
    (define-key map (kbd "C-c C-n") 'chat-new-session)
    (define-key map (kbd "C-c C-l") 'chat-list-sessions)
    (define-key map (kbd "C-c C-m") 'chat-set-model)
    (define-key map (kbd "C-c C-h") 'chat-show-help)
    ;; Revising the conversation.
    (define-key map (kbd "C-c C-e") 'chat-ui-edit-last-user-message)
    (define-key map (kbd "C-c C-g") 'chat-ui-regenerate-last-response)
    ;; Watching a run.
    (define-key map (kbd "C-c C-s") 'chat-show-current-request-status)
    (define-key map (kbd "C-c C-p") 'chat-ui-toggle-request-panel)
    (define-key map (kbd "C-c C-z") 'chat-ui-enter-plan-mode)
    ;; Typed attachments stay beside the draft until a recorded send owns
    ;; them.  Preview remains an M-x command because it prompts for any
    ;; staged or recorded attachment rather than acting on point.
    (define-key map (kbd "C-c C-o") 'chat-ui-attach-file)
    (define-key map (kbd "C-c C-y") 'chat-ui-paste-image)
    (define-key map (kbd "C-c C-x") 'chat-ui-remove-attachment)
    ;; Approval.  Auto-approve moves off C-c C-a, which the code surface
    ;; used for accepting an edit; on one keymap only one of them could
    ;; keep it, and accepting an edit is the riskier thing to fire by
    ;; muscle memory from the other surface.
    (define-key map (kbd "C-c C-t") 'chat-toggle-auto-approve-session)
    ;; Proposed edits.  Inert in a session without code capability.
    (define-key map (kbd "C-c C-a") 'chat-code-accept-last-edit)
    (define-key map (kbd "C-c C-k") 'chat-code-reject-last-edit)
    (define-key map (kbd "C-c C-v") 'chat-code-view-preview)
    ;; Project context.
    (define-key map (kbd "C-c C-f") 'chat-code-focus-file)
    (define-key map (kbd "C-c C-r") 'chat-code-refresh-context)
    ;; Quoting the buffer you came from.
    (define-key map (kbd "C-c C-q") 'chat-quote-region)
    (define-key map (kbd "C-c C-SPC") 'chat-ask-region)
    ;; Detail.  A fold row carries its own RET and TAB, so these are for
    ;; reaching the detail without first finding a row to stand on.
    (define-key map (kbd "C-c C-d") 'chat-ui-toggle-all-folds)
    ;; The Markdown source, for when the source is what you want to read.
    ;; Hiding a marker never removed it, so this is one line of display
    ;; state and nothing is redrawn.
    (define-key map (kbd "C-c C-u") 'chat-markdown-toggle-markers)
    ;; Input recall, where every shell and REPL in Emacs puts it.
    (define-key map (kbd "M-p") 'chat-ui-previous-input)
    (define-key map (kbd "M-n") 'chat-ui-next-input)
    ;; The prompt is buffer text, so the line begins before it.  Land on
    ;; what you typed instead.
    (define-key map (kbd "C-a") 'chat-ui-beginning-of-input)
    (define-key map (kbd "<home>") 'chat-ui-beginning-of-input)
    map)
  "Keymap for chat mode buffers.

One table for every chat buffer.  Commands that need code capability are
bound unconditionally and refuse politely without it, so a key does not
appear and disappear depending on which session is in front of you.")

;; `defvar' preserves an existing map when this package is reloaded.  Keep
;; the emergency bindings current even in a long-running Emacs upgraded in
;; place, which is exactly when a newly added cancellation key matters.
(define-key chat-mode-map (kbd "C-g") #'chat-ui-cancel-response)
(define-key chat-mode-map (kbd "C-c C-c") #'chat-ui-cancel-response)

(defun chat--reading-session-name (&optional file)
  "Return a default session name for reading workflow commands."
  (let* ((path (or file default-directory))
         (normalized (directory-file-name path))
         (name (file-name-nondirectory normalized)))
    (when (string-empty-p name)
      (setq name normalized))
    (format "Read: %s" name)))

(defun chat--resolve-last-session ()
  "Return the most recently opened chat session when it still exists."
  (when (and chat--last-session-id
             (chat-session-exists-p chat--last-session-id))
    (chat-session-load chat--last-session-id)))

(defun chat--ensure-reading-session (&optional file)
  "Return a chat session suitable for reading workflow commands."
  (or (and (derived-mode-p 'chat-mode)
           chat--current-session)
      (chat--resolve-last-session)
      (chat-session-create (chat--reading-session-name file) chat-default-model)))

(defun chat--quote-capture (capture)
  "Insert CAPTURE into a chat session input area."
  (let ((session (chat--ensure-reading-session (plist-get capture :file)))
        (prompt (chat-reading-format-question capture)))
    (chat--open-session session)
    (with-current-buffer (chat--buffer-name session)
      (delete-region (marker-position chat-ui--input-overlay) (point-max))
      (goto-char (marker-position chat-ui--input-overlay))
      (insert prompt))))

(defun chat--ask-capture (capture question)
  "Send QUESTION about CAPTURE in a chat session."
  (let ((session (chat--ensure-reading-session (plist-get capture :file)))
        (prompt (chat-reading-format-question capture question)))
    (chat--open-session session)
    (with-current-buffer (chat--buffer-name session)
      (delete-region (marker-position chat-ui--input-overlay) (point-max))
      (goto-char (marker-position chat-ui--input-overlay))
      (insert prompt)
      (chat-ui-send-message))))

(defun chat-quote-region ()
  "Quote the active region into a chat session."
  (interactive)
  (chat--quote-capture (chat-reading-capture-region)))

(defun chat-ask-region (question)
  "Ask QUESTION about the active region in a chat session."
  (interactive "sQuestion: ")
  (chat--ask-capture (chat-reading-capture-region) question))

(defun chat-quote-defun ()
  "Quote the defun at point into a chat session."
  (interactive)
  (chat--quote-capture (chat-reading-capture-defun)))

(defun chat-ask-defun (question)
  "Ask QUESTION about the defun at point in a chat session."
  (interactive "sQuestion: ")
  (chat--ask-capture (chat-reading-capture-defun) question))

(defun chat-quote-near-point ()
  "Quote nearby context around point into a chat session."
  (interactive)
  (chat--quote-capture (chat-reading-capture-near-point)))

(defun chat-ask-near-point (question)
  "Ask QUESTION about nearby context around point in a chat session."
  (interactive "sQuestion: ")
  (chat--ask-capture (chat-reading-capture-near-point) question))

(defun chat-quote-current-file ()
  "Quote the current file into a chat session."
  (interactive)
  (chat--quote-capture (chat-reading-capture-current-file)))

(defun chat-ask-current-file (question)
  "Ask QUESTION about the current file in a chat session."
  (interactive "sQuestion: ")
  (chat--ask-capture (chat-reading-capture-current-file) question))

(define-derived-mode chat-mode fundamental-mode "Chat"
  "Major mode for chat sessions.

The only chat surface.  Whether a session carries project context,
coding rules and edit proposals is a property of the session, visible in
the header and in which commands do anything."
  :group 'chat
  (setq buffer-read-only nil)
  (setq truncate-lines nil)
  ;; The display draws the session record and holds nothing of its own, so
  ;; buffer text is rendering, not state -- and neither the transcript nor a
  ;; sent message can be taken back with `undo'.  Recording it anyway made
  ;; streaming redraws grow the undo list to tens of thousands of entries,
  ;; and the next send paid for them in garbage collection: six to eight
  ;; frozen seconds with ten collections where the same send cost half a
  ;; second with a short undo list.
  (setq-local buffer-undo-list t)
  ;; Live rendering preserves point and window starts explicitly.  Do not
  ;; install a per-command transcript repair: mouse-wheel and cursor movement
  ;; must remain constant-time while a response is arriving.
  (setq-local scroll-conservatively 101)
  ;; Wrapping at word boundaries, and Markdown markers hidden.  Not
  ;; `visual-line-mode', which would rebind C-a away from
  ;; `chat-ui-beginning-of-input'.
  (chat-markdown-setup-buffer)
  (setq-local completion-at-point-functions
              '(chat-ui--model-argument-completion-at-point
                chat-ui--command-argument-completion-at-point
                chat-ui--command-completion-at-point
                chat-ui--path-completion-at-point))
  (setq-local chat-input-hint-providers nil)
  (chat-input-hint-register-provider #'chat-ui--model-argument-hint-model t)
  (chat-input-hint-register-provider #'chat-ui--command-argument-hint-model t)
  (chat-input-hint-register-provider #'chat-ui--command-hint-model t)
  (setq-local chat-input-hint--last-command-state
              (cons (point) (buffer-chars-modified-tick)))
  (add-hook 'post-command-hook
            #'chat-input-hint-refresh-after-command t t)
  ;; A live redraw deferred while the reader was selecting is applied the moment
  ;; they let the selection go, so nothing they did not see stays out.
  (add-hook 'deactivate-mark-hook #'chat-ui--flush-deferred-live-redraw nil t)
  ;; The prompt is read-only text, so re-running the mode over a buffer
  ;; that already has one has to be allowed to clear it.
  (let ((inhibit-read-only t))
    (erase-buffer)))

(defun chat--refresh-buffer ()
  "Refresh current chat buffer with session content."
  (let ((inhibit-read-only t))
    (erase-buffer)
    (when chat--current-session
      (insert (format "Session: %s\n"
                      (chat-session-display-name chat--current-session)))
      (insert (format "Model: %s\n\n" (chat-session-model-id chat--current-session)))
      (dolist (msg (chat-session-messages chat--current-session))
        (insert (format "%s: %s\n\n"
                       (upcase (symbol-name (chat-message-role msg)))
                       (chat-message-content msg))))
      (insert "\n> "))))

;;;###autoload
(defun chat-export-session ()
  "Export the current session as a privacy-safe Markdown transcript."
  (interactive)
  (chat-session-export-interactive
   (and (boundp 'chat--current-session) chat--current-session)))

;; ------------------------------------------------------------------
;; Auto-Approval Commands
;; ------------------------------------------------------------------

(defun chat-set-approval-mode (mode)
  "Set the approval MODE for the current session."
  (interactive
   (list (intern (completing-read
                  "Approval mode: "
                  (mapcar #'symbol-name chat-approval-modes)
                  nil t))))
  (let ((session (and (boundp 'chat--current-session) chat--current-session)))
    (chat-approval-set-mode mode session)
    (message "%s" (chat-approval-mode-report session))))

(defun chat-toggle-auto-approve-global ()
  "Switch the global approval mode between `guarded' and `manual'.

Sets the mode rather than a separate flag.  Two settings that both mean
\"stop asking\" can disagree, and then neither the status line nor the
user can say which one is in force."
  (interactive)
  (chat-approval-set-mode
   (if (eq (chat-approval-normalize-mode chat-approval-mode) 'guarded)
       'manual
     'guarded))
  (message "%s" (chat-approval-mode-report nil)))

(defun chat-toggle-auto-approve-session ()
  "Switch this session's approval mode between `guarded' and `manual'."
  (interactive)
  (if (and (boundp 'chat--current-session) chat--current-session)
      (let* ((session chat--current-session)
             (mode (if (eq (chat-approval-effective-mode session) 'guarded)
                       'manual
                     'guarded)))
        (chat-approval-set-mode mode session)
        (message "Session '%s': %s"
                 (chat-session-display-name session)
                 (chat-approval-mode-report session)))
    (message "No active session")))

(defun chat-add-to-shell-whitelist (pattern)
  "Add PATTERN to shell command whitelist."
  (interactive "sCommand pattern to whitelist (e.g., 'ls ' or 'git status'): ")
  (require 'chat-tool-shell)
  (chat-tool-shell-whitelist-add pattern))

(defun chat-remove-from-shell-whitelist (pattern)
  "Remove PATTERN from shell command whitelist."
  (interactive)
  (require 'chat-tool-shell)
  (if (and (boundp 'chat-tool-shell-whitelist) chat-tool-shell-whitelist)
      (chat-tool-shell-whitelist-remove
       (completing-read "Remove pattern: " chat-tool-shell-whitelist nil t))
    (message "Shell whitelist is empty")))

(defun chat-show-shell-whitelist ()
  "Display current shell command whitelist."
  (interactive)
  (require 'chat-tool-shell)
  (if (and (boundp 'chat-tool-shell-whitelist) chat-tool-shell-whitelist)
      (message "Shell whitelist: %s"
               (mapconcat #'identity chat-tool-shell-whitelist ", "))
    (message "Shell whitelist is empty")))

;; ------------------------------------------------------------------
;; Provide
;; ------------------------------------------------------------------

(provide 'chat)
;;; chat.el ends here
