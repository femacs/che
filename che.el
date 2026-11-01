;;; che.el --- AI chat executor for Emacs -*- lexical-binding: t -*-

;; Copyright (C) 2026 che contributors

;; Author: che contributors
;; Keywords: chat, ai, llm, tools
;; Version: 0.1.2
;; License: 1PL (One Public License)
;; License URL: https://license.pub/1pl/

;; This file is not part of GNU Emacs.

;; This project is licensed under the One Public License (1PL).
;; See the LICENSE file in the project root or visit
;; https://license.pub/1pl/ for the full license text.

;;; Commentary:

;; che is a pure Emacs AI executor and work platform.
;; It provides conversation management, tool forging, file operations,
;; and integration with various LLM providers.

;; Usage:
;;   M-x che              Start or resume a chat session
;;   M-x che-new-session  Create a new chat session
;;   M-x che-list-sessions List all saved sessions
;;   bin/che              One recorded turn from the shell, then exit

;;; Code:

(require 'cl-lib)
(require 'button)
(require 'seq)

;; Prefer newer source files over stale byte-compiled artifacts.
(setq load-prefer-newer t)

;; Add runtime module directories to `load-path`.
(defconst che-root-directory
  (file-name-directory (or load-file-name buffer-file-name))
  "Repository root directory for the current che checkout.")

(let* ((che-root che-root-directory)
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
    (add-to-list 'load-path (expand-file-name dir che-root))))

;; ------------------------------------------------------------------
;; Version
;; ------------------------------------------------------------------

(defconst che-version "0.1.2"
  "Current version of che.")

(defun che-version ()
  "Return che version string."
  che-version)

;; ------------------------------------------------------------------
;; Configuration Loading
;; ------------------------------------------------------------------

(defun che--config-file-candidates (&optional root-directory)
  "Return config file candidates for ROOT-DIRECTORY.
Later files override earlier ones.  ~/.che is the runtime directory.
A ~/.chat file is included only when its ~/.che counterpart is absent."
  (let ((modern-init (expand-file-name "~/.che.el"))
        (modern-config (expand-file-name "~/.che/config.el")))
    (delq nil
          (list (unless (file-exists-p modern-init)
                  (expand-file-name "~/.chat.el"))
                modern-init
                (unless (file-exists-p modern-config)
                  (expand-file-name "~/.chat/config.el"))
                modern-config
                (expand-file-name "che-config.local.el"
                                  (or root-directory che-root-directory))))))

(defun che-load-config-files (&optional root-directory)
  "Load chat config files for ROOT-DIRECTORY.
Returns the list of files that were loaded."
  (let (loaded-files)
    (dolist (file (che--config-file-candidates root-directory))
      (when (file-exists-p file)
        (load file nil t)
        (push file loaded-files)))
    (nreverse loaded-files)))

;; ------------------------------------------------------------------
;; Dependencies Loading
;; ------------------------------------------------------------------

;; Load core modules.
(require 'che-i18n)
(require 'che-i18n-zh-cn)
(require 'che-log)
(require 'che-durable-state)
(require 'che-legacy-session-export)
(require 'che-request-diagnostics)
(require 'che-runtime-status)
(require 'che-command)
(require 'che-content)
(require 'che-message-stage)
(require 'che-session)
(require 'che-system-prompt)
(require 'che-model-selection)
(require 'che-session-export)
(require 'che-session-wire)
(require 'che-user-input)
(require 'che-requirement)
(require 'che-event)
(require 'che-trace)
(require 'che-eval)
(require 'che-execution)
(require 'che-process-plan)
(require 'che-checkpoint)
(require 'che-workspace)
(require 'che-task)
(require 'che-closeout)
(require 'che-repl)
(require 'che-extension-trust)
(require 'che-runtime-hook)
(require 'che-session-index)
(che-session-index-install)
(require 'che-session-tree)
(require 'che-transcript)
(require 'che-align)
(require 'che-markdown)
(require 'che-mdp)
(require 'che-eliscript)
  (require 'che-memory)
  (require 'che-work-context)
(require 'che-settings)
(require 'che-work-plan)
(require 'che-goal)
(require 'che-plan-mode)
(require 'che-project)
(require 'che-work-target)
(require 'che-stream)
(require 'che-context)
(require 'che-context-budget)
(require 'che-context-resident)
(require 'che-session-log)
(require 'che-scratch)
(require 'che-notes)
(require 'che-knowledge)
(require 'che-files)
(require 'che-reading)
(require 'che-authorization)
(require 'che-approval)
(require 'che-approval-guard)

;; Load LLM providers.
(require 'che-llm-request)
(require 'che-llm-provider-router)
(require 'che-llm)
(require 'che-llm-claude)
(require 'che-llm-custom-gateway)
(require 'che-llm-kimi)
(require 'che-llm-kimi-code)
(require 'che-llm-openai)
(require 'che-llm-compatible-providers)
(require 'che-llm-gemini)
(require 'che-connection-profile)
(require 'che-ollama-runtime)
(require 'che-model-runtime)
(require 'che-session-title)

;; Load declarative agent extensions before built-in profiles.
(require 'che-skill)
(require 'che-agent-profile)
(require 'che-run-capability)
(require 'che-run-intervention)

;; Load tool modules.
(require 'che-command-gate)
(require 'che-tool-forge)
(require 'che-tool-forge-ai)
(require 'che-tool-caller)
(require 'che-tool-shell)
(require 'che-tool-process)
(require 'che-tool-vcs)
(require 'che-tool-vcs-publish)
(require 'che-tool-pr)
(require 'che-tool-pr-state)
(require 'che-tool-workspace)
(require 'che-work)
(require 'che-timer)
(require 'che-mcp)
(require 'che-subagent)
(require 'che-capability-packs)

;; Load the agent kernel after transports and tooling.
(require 'che-agent)
;; Overflow recovery needs the kernel, so it loads after it.
(require 'che-agent-compaction)
(require 'che-agent-wire)
(che-agent-wire-install)
(require 'che-coding-eval)

;; Plugin host: Emacs-native tools and optional user plugins.
(require 'che-plugin)
(require 'che-plugin-emacs)

;; Load configuration before persisted tools or plugins are started, so
;; local policy can tighten capability exposure on first registration.
(che-load-config-files che-root-directory)
(che-llm-custom-gateway-register-providers)

(che-execution-initialize)
(che-repl-initialize)
(che-checkpoint-install)

(che-tool-forge-load-all)
(che-files-register-built-in-tools)
(che-work-load-tasks)
(che-timer-load)
(che-timer-install)
(che-work-register-tools)
(che-mcp-configure-servers)
(che-mcp-register-tools)
(che-subagent-register-tools)
(che-capability-register-tools)
(che-session-log-register-tools)
(che-memory-register-tools)
(che-notes-register-tools)
(che-knowledge-register-tools)
(che-plugin-provide 'tools t)
(che-plugin-load-user-files)
(che-plugin-start-enabled)

;; Load UI after tooling has been registered.
(require 'che-request-panel)
(require 'che-mdp-view)
(require 'che-task-view)
(require 'che-observability-view)
(require 'che-context-view)
(require 'che-settings-view)
(require 'che-system-prompt-editor)
(require 'che-ui)
(require 'che-cli)
(require 'che-tui-term)
(require 'che-tui-render)
(require 'che-tui-input)
(require 'che-tui-workflows)
(require 'che-tui-screen)
(require 'che-tui)

;; Load code capability (optional)
(when (locate-library "che-code")
  (require 'che-context-code)
  (require 'che-edit)
  (require 'che-code-preview)
  (require 'che-code-intel)
  (require 'che-code-intelligence)
  (require 'che-repo-map)
  (require 'che-code-lsp)
  (require 'che-code-verify)
  (require 'che-code-review)
  (require 'che-code-collaboration)
  (require 'che-coding-acceptance)
  (require 'che-code-refactor)
  (require 'che-code-git)
  (require 'che-code-perf)
  (require 'che-code))

(require 'che-eval-scenarios)

(if noninteractive
    (che-workspace-load)
  (che-workspace-initialize))

;; ------------------------------------------------------------------
;; Customization
;; ------------------------------------------------------------------

(defgroup chat nil
  "AI chat executor for Emacs."
  :group 'applications
  :prefix "che-")

(defcustom che-default-model 'kimi-code
  "Default LLM model to use for new sessions."
  :type 'symbol
  :group 'chat)

(defcustom che-auto-save t
  "Whether to automatically save sessions after each message."
  :type 'boolean
  :group 'chat)

(defcustom che-session-list-page-size 5
  "Number of recent sessions initially shown by session pickers.

Session storage and internal indexes always retain the complete list.
Interactive session surfaces reveal older entries in batches of this
size when the user chooses the more-sessions action."
  :type '(integer :tag "Sessions per page")
  :safe (lambda (value) (and (integerp value) (> value 0)))
  :group 'chat)

(defcustom che-commands-help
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
  /ollama stop          - Stop only the exact Ollama process che owns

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
  M-x che-session-tree-open - Browse saved sessions as a tree
  M-x che-ui-checkpoint-list - Inspect recoverable session checkpoints
  M-x che-ui-checkpoint-create - Create an explicit checkpoint
  M-x che-ui-checkpoint-rollback-code - Restore runtime-owned files
  M-x che-ui-checkpoint-rollback-conversation - Branch conversation history
  M-x che-ui-checkpoint-rollback-both - Restore files, then branch history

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
  M-x che-ui-workspace-enable - Move this session into an owned worktree
  M-x che-ui-workspace-status - Inspect and reconcile workspace ownership
  M-x che-ui-workspace-release - Return to the source checkout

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
  M-x che-authorization-list shows usable records, and
  M-x che-authorization-clear-persistent revokes the persistent store.

Language:
  Set `che-language' for the interface, or leave it at `auto' to follow
  the Emacs language environment. Command names have translations: /auto
  and /自动 are the same command, and completion offers the names of the
  language in use. Names from any language are always accepted.
  `che-reply-language' is what the model is told to answer in, and
  `che-prompt-language' is the language of the instructions it is sent.
  Both follow `che-language' unless set. Pin `che-prompt-language' to
  `en' if a translated prompt starts behaving worse than the English one.

Reading a Reply:
  A run reasons, calls tools, reads results and only then answers, and
  all of it is kept.  Reasoning and tool work start folded behind a
  summary row; press RET or click it to open that group.  Prose the run
  produced on the way to its answer shows in italics, so it can be read
  without being mistaken for the answer.  C-c C-d opens or folds
  everything at once.

Coding Sessions:
  M-x che-code-start        - Start a session with project context
  M-x che-code-from-chat    - Give this session code capability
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
  - Preview an edit in *che-preview* before accepting it.
  - A file write approval can also allow one directory subtree.
  - Typing a path-like token in the input area completes file names.
  - For long documents, work section by section rather than asking for
    one giant response; use targeted edits on existing files and whole
    writes only for new ones.

Reading Workflow:
  M-x che-quote-region       - Quote active region into chat
  M-x che-quote-defun        - Quote defun at point into chat
  M-x che-quote-near-point   - Quote nearby context into chat
  M-x che-quote-current-file - Quote current file into chat
  M-x che-ask-region         - Ask about active region
  M-x che-ask-defun          - Ask about defun at point
  M-x che-ask-near-point     - Ask about nearby context
  M-x che-ask-current-file   - Ask about current file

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
against.  `che-help-text' is what the surface actually shows; it returns
the catalog entry for the current language and falls back to this."
  :type 'string
  :group 'chat)

(defun che-help-text ()
  "Return the help text in the language the user reads.

Someone who cannot tell what the surface does will not go reading the
source to find out, so this is the one string worth translating before
any other."
  (che-i18n 'help-text che-commands-help))

;; ------------------------------------------------------------------
;; Main Entry Points
;; ------------------------------------------------------------------

(defun che--canonical-working-directory (path)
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

(defun che--unquote-pasted-path (path)
  "Remove one matching quote pair around pasted PATH."
  (let ((text (string-trim (or path ""))))
    (if (and (> (length text) 1)
             (memq (aref text 0) '(?\" ?'))
             (= (aref text 0) (aref text (1- (length text)))))
        (substring text 1 -1)
      text)))

(defun che--read-working-directory ()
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
         (path (che--unquote-pasted-path input)))
    (che--canonical-working-directory
     (if (string-blank-p path) current path))))

;;;###autoload
(defun che ()
  "Start or resume a chat session.

If there are existing sessions, prompts to select one.
Otherwise, creates a new session."
  (interactive)
  (let ((sessions (che-session-list)))
    (when-let ((report (che-session-unreadable-report)))
      (message "%s" report))
    (if sessions
        (che--select-or-create-session sessions)
      (che-new-session))))

;;;###autoload
(defun che-new-session (&optional directory model name)
  "Create and open a session rooted at DIRECTORY.

Interactive creation asks for the working directory first and creates an
anonymous session.  MODEL defaults to `che-default-model'.  NAME exists for
programmatic callers that deliberately create an already named session."
  (interactive)
  (let* ((working-directory
          ;; One answer for both callers: the prompt's own validation is the
          ;; validation here, so a programmatic caller passing a file gets the
          ;; same message as someone who typed it.
          (che--canonical-working-directory
           (or directory
               (che--read-working-directory))))
         (model-id (or model che-default-model))
         (auto-save che-session-auto-save)
         session)
    (let ((che-session-auto-save nil))
      (setq session (che-session-create name model-id))
      (che-work-target-initialize-session session working-directory))
    (when auto-save
      (che-session-save session))
    (che--open-session session)))

;;;###autoload
(defun che-rename-session (&optional name)
  "Rename the current chat session to NAME.

An interactive call prompts for NAME.  Manual naming always wins over an
automatic title request already in flight."
  (interactive)
  (unless che--current-session
    (user-error "No session here"))
  (let ((new-name
         (or name
             (read-string "Session name: "
                          (unless (che-session-anonymous-p
                                   che--current-session)
                            (che-session-name che--current-session))))))
    (let ((session che--current-session)
          (buffer (current-buffer)))
      (che-session-set-name
       session new-name 'manual
       (lambda (_title)
         (when (buffer-live-p buffer)
           (with-current-buffer buffer
             (when (eq che--current-session session)
               (if (fboundp 'che-ui--apply-generated-title)
                   (che-ui--apply-generated-title session buffer _title)
                 (rename-buffer (che--buffer-name session) t))
               (message "Session renamed to %s"
                        (che-session-display-name session))))))))))

;;;###autoload
(defun che-list-sessions ()
  "Display recent saved sessions with incremental access to older ones."
  (interactive)
  (let ((sessions (che-session-list))
        (report (che-session-unreadable-report)))
    (when report (message "%s" report))
    (with-current-buffer (get-buffer-create "*Chat Sessions*")
      (special-mode)
      (setq-local che--session-list-sessions sessions)
      (setq-local che--session-list-visible-count
                  (min (length sessions) (che--session-page-size)))
      (che--render-session-list)
      (pop-to-buffer (current-buffer)))))

(define-error 'che-session-target-error
  "Cannot resolve chat session" 'user-error)

(define-error 'che-session-target-ambiguous
  "Chat session name is ambiguous" 'che-session-target-error)

(defun che-resolve-session (&optional session)
  "Resolve SESSION to one authoritative `che-session'.

SESSION may be a session object, an exact id or a unique durable name.  Nil
means the current chat buffer's session and fails outside one.  Exact ids win
over names; an ambiguous name never selects an arbitrary session."
  (cond
   ((che-session-p session) session)
   ((null session)
    (or (and (boundp 'che--current-session) che--current-session)
        (signal 'che-session-target-error '("No current chat session"))))
   ((not (and (stringp session) (not (string-empty-p session))))
    (signal 'che-session-target-error
            (list "Session must be an object, exact id, or unique name")))
   ((che-session-exists-p session)
    (che-session-load session))
   (t
    (let ((matches
           (seq-filter
            (lambda (candidate)
              (equal session (che-session-name candidate)))
            (che-session-list))))
      (pcase (length matches)
        (1 (car matches))
        (0 (signal 'che-session-target-error
                   (list (format "Session not found: %s" session))))
        (_ (signal 'che-session-target-ambiguous
                   (list (format "Session name is ambiguous: %s" session)))))))))

(defun che--read-session-reference ()
  "Read one session reference with id-qualified display labels."
  (let* ((sessions (che-session-list))
         (candidates
          (mapcar
           (lambda (session)
             (cons (format "%s [%s]"
                           (che-session-display-name session)
                           (che-session-id session))
                   (che-session-id session)))
           sessions))
         (choice (completing-read
                  (if-let ((report (che-session-unreadable-report)))
                      (format "Open session (%s): " report)
                    "Open session: ")
                  candidates nil t)))
    (or (cdr (assoc choice candidates))
        (signal 'che-session-target-error '("No session selected")))))

;;;###autoload
(defun che-open-session (&optional session)
  "Open SESSION and return its chat buffer.

Programmatic callers may pass a session object, exact id or unique name."
  (interactive (list (che--read-session-reference)))
  (che--open-session (che-resolve-session session)))

;;;###autoload
(defun che-send (text &optional session mode content-parts)
  "Send TEXT to SESSION through MODE and return its durable input entry.

SESSION follows `che-resolve-session'.  MODE is one of `append', `queue' or
`interrupt' and defaults to the target buffer's current send mode.
CONTENT-PARTS is a list of typed attachments.  The target buffer's visible
draft and staged attachments are not changed."
  (interactive (list (read-string "Message: ")))
  (let* ((resolved (che-resolve-session session))
         (buffer (che--ensure-session-buffer resolved)))
    (with-current-buffer buffer
      (che-ui-submit-message text mode content-parts))))

;;;###autoload
(defun che-cmd (command &optional session)
  "Run COMMAND in SESSION and return its durable input entry.

COMMAND may include or omit the leading slash.  It must resolve through the
same command registry used by typed input."
  (interactive (list (read-string "Chat command: /")))
  (let* ((resolved (che-resolve-session session))
         (buffer (che--ensure-session-buffer resolved)))
    (with-current-buffer buffer
      (che-ui-submit-command command))))

;;;###autoload
(defun che-switch-session-root (directory &optional session)
  "Set SESSION's stable root to DIRECTORY without moving its working directory."
  (interactive (list (read-directory-name "Session root: " default-directory nil t)))
  (let ((resolved (che-resolve-session session)))
    (che-session-set-directory-async
     resolved 'root-directory (che-work-target-canonical-directory directory))))

;;;###autoload
(defun che-switch-session-workdir (directory &optional session)
  "Set SESSION's working directory to DIRECTORY and update its live buffer."
  (interactive (list (read-directory-name "Working directory: " default-directory nil t)))
  (let* ((resolved (che-resolve-session session))
         (canonical (che-work-target-canonical-directory directory))
         (buffer (che--ensure-session-buffer resolved)))
    (with-current-buffer buffer
      (che-ui--change-directory canonical t))))

;;;###autoload
(defun che-add-session-target (directory &optional session continuation)
  "Commit DIRECTORY's registration asynchronously and return its owned handle.
Optional CONTINUATION receives the target only after committed publication."
  (interactive (list (read-directory-name "Add work target: " default-directory nil t)))
  (che-work-target-register (che-resolve-session session) directory continuation))

;;;###autoload
(defun che-switch-session-target (target &optional session continuation)
  "Commit TARGET selection asynchronously and return its owned handle.
Optional CONTINUATION receives the target only after committed publication."
  (interactive
   (let* ((resolved (che-resolve-session nil))
          (choices
           (mapcar (lambda (candidate)
                     (cons (format "%s [%s]"
                                   (che-work-target-name candidate)
                                   (che-work-target-id candidate))
                           (che-work-target-id candidate)))
                   (che-work-target-list resolved)))
          (choice (completing-read "Work target: " choices nil t)))
     (list (or (cdr (assoc choice choices)) choice) resolved)))
  (che-work-target-select (che-resolve-session session) target continuation))

;; ------------------------------------------------------------------
;; Internal Functions
;; ------------------------------------------------------------------

(defconst che--more-sessions-label "More sessions..."
  "Completion candidate used to reveal another page of sessions.")

(defconst che--new-session-label "New session..."
  "Completion candidate used to create an anonymous session by directory.")

(defvar-local che--session-list-sessions nil
  "Complete ordered session list behind the session-list buffer.")

(defvar-local che--session-list-visible-count 0
  "Number of sessions currently visible in the session-list buffer.")

(defun che--session-page-size ()
  "Return a valid positive session page size."
  (if (and (integerp che-session-list-page-size)
           (> che-session-list-page-size 0))
      che-session-list-page-size
    5))

(defun che--render-session-list ()
  "Render the current incremental session list buffer."
  (let ((inhibit-read-only t)
        (sessions che--session-list-sessions))
    (erase-buffer)
    (insert "Chat Sessions\n")
    (insert "============\n\n")
    (if sessions
        (let* ((total (length sessions))
               (visible-count (min che--session-list-visible-count total)))
          (insert (format "Showing %d of %d, newest first\n\n"
                          visible-count total))
          (dolist (session (seq-take sessions visible-count))
            (insert (format "• %s\n" (che-session-display-name session)))
            (insert (format "  ID: %s\n" (che-session-id session)))
            (insert (format "  Model: %s\n" (che-session-model-id session)))
            (insert (format "  Updated: %s\n\n"
                            (format-time-string
                             "%Y-%m-%d %H:%M"
                             (che-session-updated-at session)))))
          (when (< visible-count total)
            (insert-text-button
             che--more-sessions-label
             'follow-link t
             'help-echo "Show more saved sessions"
             'action #'che--session-list-show-more)
            (insert "\n")))
      (insert "No sessions found.\n")
      (insert "Create one with M-x che-new-session\n"))
    (goto-char (point-min))))

(defun che--session-list-show-more (_button)
  "Reveal another page in the current session list buffer."
  (setq che--session-list-visible-count
        (min (length che--session-list-sessions)
             (+ che--session-list-visible-count
                (che--session-page-size))))
  (che--render-session-list))

(defun che--select-or-create-session (sessions)
  "Prompt user to select from ordered SESSIONS or create new.

Only the newest page is offered initially.  Choosing the more-sessions
candidate adds another page without discarding the current candidates."
  (let ((visible-count (min (length sessions) (che--session-page-size)))
        choice
        names)
    (while
        (progn
          (setq names (mapcar #'che-session-display-name
                              (seq-take sessions visible-count)))
          (setq choice
                (completing-read
                 "Select session: "
                 (append (list che--new-session-label)
                         names
                         (when (< visible-count (length sessions))
                           (list che--more-sessions-label)))
                 nil
                 t))
          (when (string= choice che--more-sessions-label)
            (setq visible-count
                  (min (length sessions)
                       (+ visible-count (che--session-page-size))))
            t)))
    (cond
     ((string= choice che--new-session-label)
      (che-new-session))
     ((member choice names)
      (let ((session (cl-find choice sessions
                              :key #'che-session-display-name
                              :test #'string=)))
        (che--open-session session)))
     (t
      (user-error "Unknown session: %s" choice)))))

(defun che--open-session (session)
  "Open SESSION in a chat buffer.

SESSION is a che-session struct.  There is one surface: code capability
changes what the session carries into a request and which commands apply,
not how the conversation is drawn.  Two surfaces meant two of everything
underneath, and the two copies drifted -- a code session never read the
project's own instructions, a plain one reformatted code blocks
incorrectly mid-stream -- so each fix only ever landed on one side."
  (che--open-che-session session))

(defvar-local che--session-event-open nil
  "Session id whose open lifecycle event belongs to this buffer.")

(defun che--record-session-ended ()
  "Record that this buffer no longer presents its current session."
  (when (and che--session-event-open che--current-session)
    (che-event-emit
     'session-ended
     :session-id che--session-event-open
     :source 'ui
     :subject che--current-session
     :payload
     (list (cons 'reason "buffer-closed")
           (cons 'name (che-session-name che--current-session))))
    (setq che--session-event-open nil)))

(defun che--record-session-started (session)
  "Record that this buffer now presents SESSION."
  (setq che--session-event-open (che-session-id session))
  (che-event-emit
   'session-started
   :session-id che--session-event-open
   :source 'ui
   :subject session
   :payload
   (delq nil
         (list (cons 'reason "buffer-opened")
               (cons 'name (che-session-name session))
               (when-let* ((model (che-session-model-id session)))
                 (cons 'model (format "%s" model))))))
  (add-hook 'kill-buffer-hook #'che--record-session-ended nil t)
  (add-hook 'change-major-mode-hook #'che--record-session-ended nil t))

(defun che-prepare-session-buffer (session)
  "Apply the session-level setup every chat surface needs to SESSION.

Called from both surfaces so neither can drift out of the other's
behaviour.  Everything here is a property of the session rather than of
how it is drawn, which is why it does not belong in either display."
  (setq-local che--current-session session)
  (che--record-session-started session)
  ;; Without this the buffer would inherit the directory of whatever
  ;; buffer happened to be current, discarding the directory this
  ;; session was pointed at.
  (when-let ((directory (che-session-working-directory session)))
    (setq-local default-directory directory))
  ;; Pin the root on first open: the fallbacks (code project root, then
  ;; working directory) are sensible anchors, but both can move.  Once
  ;; recorded, only an explicit /root moves it.
  (unless (che-session-metadata-get session 'root-directory)
    (when-let ((root (che-session-root-directory session)))
      (che-session-set-root-directory session root)))
  (che-system-prompt-initialize-session session)
  ;; Scratch space is created here rather than on first write so that
  ;; the path named in the system prompt exists by the time the model
  ;; is told about it.  Pruning rides along because this is the moment
  ;; nothing is mid-write, and it spares the session being opened.
  (che-scratch-session-directory session t)
  (che-scratch-prune (che-session-id session))
  ;; Knowledge mounts are validated when a session opens, not when the first
  ;; request happens to need them.  A mount that was validated for an earlier
  ;; session in this process would otherwise be reused after the material
  ;; changed, which is exactly the staleness the revision in every citation
  ;; exists to make visible.  A source that fails is reported by the catalog
  ;; and must not stop the session from opening.
  (when (fboundp 'che-knowledge-reload)
    (ignore-errors (che-knowledge-reload)))
  (setq che--last-session-id (che-session-id session)))

(defun che--open-che-session (session)
  "Open SESSION on the plain chat surface, filling the frame."
  (pop-to-buffer (che--ensure-session-buffer session)
                 '(display-buffer-full-frame)))

(defun che--session-buffer (session)
  "Return the live buffer presenting SESSION, or nil."
  (seq-find
   (lambda (buffer)
     (let ((candidate (buffer-local-value 'che--current-session buffer)))
       (and (che-session-p candidate)
            (equal (che-session-id candidate)
                   (che-session-id session)))))
   (buffer-list)))

(defun che--ensure-session-buffer (session)
  "Return SESSION's existing buffer or create and initialize one."
  (or (che--session-buffer session)
      (let ((buffer
             (get-buffer-create
              (generate-new-buffer-name (che--buffer-name session)))))
        (with-current-buffer buffer
          (che-mode)
          (che-prepare-session-buffer session)
          (che-ui-setup-buffer session))
        buffer)))

(defun che--buffer-name (session)
  "Return the chat buffer name for SESSION."
  (format "*chat:%s*" (che-session-display-name session)))

;; ------------------------------------------------------------------
;; Chat Mode
;; ------------------------------------------------------------------

(defvar che--current-session nil
  "Current session in this chat buffer.")

(defvar che--last-session-id nil
  "Most recently opened chat session id.")

(defun che-show-help ()
  "Display the chat help buffer.

The help ends with a line about the chat buffer, and this is not the chat
buffer: RET here scrolls, because `view-mode' owns it.  So the footer
says what the keys do where the reader actually is.  Advice that is true
somewhere else is the same as advice that is wrong."
  (interactive)
  (with-current-buffer (get-buffer-create "*Chat Help*")
    (let ((inhibit-read-only t))
      (erase-buffer)
      (insert (che-help-text))
      (insert "\n\n")
      (insert (che-i18n
               'help-buffer-footer
               "This is the help buffer: SPC and DEL scroll it, q closes it."))
      (insert "\n")
      (goto-char (point-min))
      (view-mode 1))
    (pop-to-buffer (current-buffer))))

(defvar che-mode-map
  (let ((map (make-sparse-keymap)))
    ;; Composing and sending.
    (define-key map (kbd "RET") 'che-ui-send-message)
    ;; `<S-return>' is the GUI key; `S-RET' is what a terminal sends, and
    ;; they are genuinely different events.  Binding only the first left
    ;; terminal users with no way to type a second line.  `C-j' is there
    ;; because many terminals cannot send either one.
    (define-key map (kbd "<S-return>") 'che-ui-insert-newline)
    (define-key map (kbd "S-RET") 'che-ui-insert-newline)
    (define-key map (kbd "C-j") 'che-ui-insert-newline)
    (define-key map (kbd "C-g") 'che-ui-cancel-response)
    ;; `C-c C-c' is the conventional "stop what this mode is doing" key.
    ;; Keep `C-g' as the shortest route, but do not make cancellation depend
    ;; on the reader having first opened the help buffer.
    (define-key map (kbd "C-c C-c") 'che-ui-cancel-response)
    ;; Prefix expansion is intentionally not `completion-at-point': a
    ;; completion session can own RET and turn sending into two steps.
    (define-key map (kbd "TAB") 'che-ui-complete-input)
    ;; Sessions.
    (define-key map (kbd "C-c C-n") 'che-new-session)
    (define-key map (kbd "C-c C-l") 'che-list-sessions)
    (define-key map (kbd "C-c C-m") 'che-set-model)
    (define-key map (kbd "C-c C-h") 'che-show-help)
    ;; Revising the conversation.
    (define-key map (kbd "C-c C-e") 'che-ui-edit-last-user-message)
    (define-key map (kbd "C-c C-g") 'che-ui-regenerate-last-response)
    ;; Watching a run.
    (define-key map (kbd "C-c C-s") 'che-show-current-request-status)
    (define-key map (kbd "C-c C-p") 'che-ui-toggle-request-panel)
    (define-key map (kbd "C-c C-z") 'che-ui-enter-plan-mode)
    ;; Typed attachments stay beside the draft until a recorded send owns
    ;; them.  Preview remains an M-x command because it prompts for any
    ;; staged or recorded attachment rather than acting on point.
    (define-key map (kbd "C-c C-o") 'che-ui-attach-file)
    (define-key map (kbd "C-c C-y") 'che-ui-paste-image)
    (define-key map (kbd "C-c C-x") 'che-ui-remove-attachment)
    ;; Approval.  Auto-approve moves off C-c C-a, which the code surface
    ;; used for accepting an edit; on one keymap only one of them could
    ;; keep it, and accepting an edit is the riskier thing to fire by
    ;; muscle memory from the other surface.
    (define-key map (kbd "C-c C-t") 'che-toggle-auto-approve-session)
    ;; Proposed edits.  Inert in a session without code capability.
    (define-key map (kbd "C-c C-a") 'che-code-accept-last-edit)
    (define-key map (kbd "C-c C-k") 'che-code-reject-last-edit)
    (define-key map (kbd "C-c C-v") 'che-code-view-preview)
    ;; Project context.
    (define-key map (kbd "C-c C-f") 'che-code-focus-file)
    (define-key map (kbd "C-c C-r") 'che-code-refresh-context)
    ;; Quoting the buffer you came from.
    (define-key map (kbd "C-c C-q") 'che-quote-region)
    (define-key map (kbd "C-c C-SPC") 'che-ask-region)
    ;; Detail.  A fold row carries its own RET and TAB, so these are for
    ;; reaching the detail without first finding a row to stand on.
    (define-key map (kbd "C-c C-d") 'che-ui-toggle-all-folds)
    ;; The Markdown source, for when the source is what you want to read.
    ;; Hiding a marker never removed it, so this is one line of display
    ;; state and nothing is redrawn.
    (define-key map (kbd "C-c C-u") 'che-markdown-toggle-markers)
    ;; Input recall, where every shell and REPL in Emacs puts it.
    (define-key map (kbd "M-p") 'che-ui-previous-input)
    (define-key map (kbd "M-n") 'che-ui-next-input)
    ;; The prompt is buffer text, so the line begins before it.  Land on
    ;; what you typed instead.
    (define-key map (kbd "C-a") 'che-ui-beginning-of-input)
    (define-key map (kbd "<home>") 'che-ui-beginning-of-input)
    map)
  "Keymap for chat mode buffers.

One table for every chat buffer.  Commands that need code capability are
bound unconditionally and refuse politely without it, so a key does not
appear and disappear depending on which session is in front of you.")

;; `defvar' preserves an existing map when this package is reloaded.  Keep
;; the emergency bindings current even in a long-running Emacs upgraded in
;; place, which is exactly when a newly added cancellation key matters.
(define-key che-mode-map (kbd "C-g") #'che-ui-cancel-response)
(define-key che-mode-map (kbd "C-c C-c") #'che-ui-cancel-response)

(defun che--reading-session-name (&optional file)
  "Return a default session name for reading workflow commands."
  (let* ((path (or file default-directory))
         (normalized (directory-file-name path))
         (name (file-name-nondirectory normalized)))
    (when (string-empty-p name)
      (setq name normalized))
    (format "Read: %s" name)))

(defun che--resolve-last-session ()
  "Return the most recently opened chat session when it still exists."
  (when (and che--last-session-id
             (che-session-exists-p che--last-session-id))
    (che-session-load che--last-session-id)))

(defun che--ensure-reading-session (&optional file)
  "Return a chat session suitable for reading workflow commands."
  (or (and (derived-mode-p 'che-mode)
           che--current-session)
      (che--resolve-last-session)
      (che-session-create (che--reading-session-name file) che-default-model)))

(defun che--quote-capture (capture)
  "Insert CAPTURE into a chat session input area."
  (let ((session (che--ensure-reading-session (plist-get capture :file)))
        (prompt (che-reading-format-question capture)))
    (che--open-session session)
    (with-current-buffer (che--buffer-name session)
      (delete-region (marker-position che-ui--input-overlay) (point-max))
      (goto-char (marker-position che-ui--input-overlay))
      (insert prompt))))

(defun che--ask-capture (capture question)
  "Send QUESTION about CAPTURE in a chat session."
  (let ((session (che--ensure-reading-session (plist-get capture :file)))
        (prompt (che-reading-format-question capture question)))
    (che--open-session session)
    (with-current-buffer (che--buffer-name session)
      (delete-region (marker-position che-ui--input-overlay) (point-max))
      (goto-char (marker-position che-ui--input-overlay))
      (insert prompt)
      (che-ui-send-message))))

(defun che-quote-region ()
  "Quote the active region into a chat session."
  (interactive)
  (che--quote-capture (che-reading-capture-region)))

(defun che-ask-region (question)
  "Ask QUESTION about the active region in a chat session."
  (interactive "sQuestion: ")
  (che--ask-capture (che-reading-capture-region) question))

(defun che-quote-defun ()
  "Quote the defun at point into a chat session."
  (interactive)
  (che--quote-capture (che-reading-capture-defun)))

(defun che-ask-defun (question)
  "Ask QUESTION about the defun at point in a chat session."
  (interactive "sQuestion: ")
  (che--ask-capture (che-reading-capture-defun) question))

(defun che-quote-near-point ()
  "Quote nearby context around point into a chat session."
  (interactive)
  (che--quote-capture (che-reading-capture-near-point)))

(defun che-ask-near-point (question)
  "Ask QUESTION about nearby context around point in a chat session."
  (interactive "sQuestion: ")
  (che--ask-capture (che-reading-capture-near-point) question))

(defun che-quote-current-file ()
  "Quote the current file into a chat session."
  (interactive)
  (che--quote-capture (che-reading-capture-current-file)))

(defun che-ask-current-file (question)
  "Ask QUESTION about the current file in a chat session."
  (interactive "sQuestion: ")
  (che--ask-capture (che-reading-capture-current-file) question))

(define-derived-mode che-mode fundamental-mode "Chat"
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
  ;; `che-ui-beginning-of-input'.
  (che-markdown-setup-buffer)
  (setq-local completion-at-point-functions
              '(che-ui--model-argument-completion-at-point
                che-ui--command-argument-completion-at-point
                che-ui--command-completion-at-point
                che-ui--path-completion-at-point))
  (setq-local che-input-hint-providers nil)
  (che-input-hint-register-provider #'che-ui--model-argument-hint-model t)
  (che-input-hint-register-provider #'che-ui--command-argument-hint-model t)
  (che-input-hint-register-provider #'che-ui--command-hint-model t)
  (setq-local che-input-hint--last-command-state
              (cons (point) (buffer-chars-modified-tick)))
  (add-hook 'post-command-hook
            #'che-input-hint-refresh-after-command t t)
  ;; A live redraw deferred while the reader was selecting is applied the moment
  ;; they let the selection go, so nothing they did not see stays out.
  (add-hook 'deactivate-mark-hook #'che-ui--flush-deferred-live-redraw nil t)
  ;; The prompt is read-only text, so re-running the mode over a buffer
  ;; that already has one has to be allowed to clear it.
  (let ((inhibit-read-only t))
    (erase-buffer)))

(defun che--refresh-buffer ()
  "Refresh current chat buffer with session content."
  (let ((inhibit-read-only t))
    (erase-buffer)
    (when che--current-session
      (insert (format "Session: %s\n"
                      (che-session-display-name che--current-session)))
      (insert (format "Model: %s\n\n" (che-session-model-id che--current-session)))
      (dolist (msg (che-session-messages che--current-session))
        (insert (format "%s: %s\n\n"
                       (upcase (symbol-name (che-message-role msg)))
                       (che-message-content msg))))
      (insert "\n> "))))

;;;###autoload
(defun che-export-session ()
  "Export the current session as a privacy-safe Markdown transcript."
  (interactive)
  (che-session-export-interactive
   (and (boundp 'che--current-session) che--current-session)))

;; ------------------------------------------------------------------
;; Auto-Approval Commands
;; ------------------------------------------------------------------

(defun che-set-approval-mode (mode)
  "Set the approval MODE for the current session."
  (interactive
   (list (intern (completing-read
                  "Approval mode: "
                  (mapcar #'symbol-name che-approval-modes)
                  nil t))))
  (let ((session (and (boundp 'che--current-session) che--current-session)))
    (che-approval-set-mode mode session)
    (message "%s" (che-approval-mode-report session))))

(defun che-toggle-auto-approve-global ()
  "Switch the global approval mode between `guarded' and `manual'.

Sets the mode rather than a separate flag.  Two settings that both mean
\"stop asking\" can disagree, and then neither the status line nor the
user can say which one is in force."
  (interactive)
  (che-approval-set-mode
   (if (eq (che-approval-normalize-mode che-approval-mode) 'guarded)
       'manual
     'guarded))
  (message "%s" (che-approval-mode-report nil)))

(defun che-toggle-auto-approve-session ()
  "Switch this session's approval mode between `guarded' and `manual'."
  (interactive)
  (if (and (boundp 'che--current-session) che--current-session)
      (let* ((session che--current-session)
             (mode (if (eq (che-approval-effective-mode session) 'guarded)
                       'manual
                     'guarded)))
        (che-approval-set-mode mode session)
        (message "Session '%s': %s"
                 (che-session-display-name session)
                 (che-approval-mode-report session)))
    (message "No active session")))

(defun che-add-to-shell-whitelist (pattern)
  "Add PATTERN to shell command whitelist."
  (interactive "sCommand pattern to whitelist (e.g., 'ls ' or 'git status'): ")
  (require 'che-tool-shell)
  (che-tool-shell-whitelist-add pattern))

(defun che-remove-from-shell-whitelist (pattern)
  "Remove PATTERN from shell command whitelist."
  (interactive)
  (require 'che-tool-shell)
  (if (and (boundp 'che-tool-shell-whitelist) che-tool-shell-whitelist)
      (che-tool-shell-whitelist-remove
       (completing-read "Remove pattern: " che-tool-shell-whitelist nil t))
    (message "Shell whitelist is empty")))

(defun che-show-shell-whitelist ()
  "Display current shell command whitelist."
  (interactive)
  (require 'che-tool-shell)
  (if (and (boundp 'che-tool-shell-whitelist) che-tool-shell-whitelist)
      (message "Shell whitelist: %s"
               (mapconcat #'identity che-tool-shell-whitelist ", "))
    (message "Shell whitelist is empty")))

;; ------------------------------------------------------------------
;; Provide
;; ------------------------------------------------------------------

(provide 'che)
;;; che.el ends here
