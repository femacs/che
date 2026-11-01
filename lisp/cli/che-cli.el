;;; che-cli.el --- Non-interactive chat command -*- lexical-binding: t -*-

;; Copyright (C) 2026 che contributors
;; License: 1PL (One Public License) - https://license.pub/1pl/

;;; Commentary:

;; One-shot command entry.  The interactive product stays in Emacs,
;; including `emacs -nw`.  This file only parses arguments, resumes or
;; creates a session, and runs one agent turn.

;;; Code:

(require 'cl-lib)
(require 'subr-x)
(require 'seq)
(require 'json)

(defvar che-version "0.1.2"
  "Current version of che.")

(defvar che-cli--defer-runtime-load nil
  "When non-nil, defer loading full `che.el' until `che-cli-run' executes.")

(unless che-cli--defer-runtime-load
  (require 'che-session)
  (require 'che-agent)
  (require 'che-ui))

(defun che-cli--ensure-runtime ()
  "Ensure the full `che' runtime is loaded before running a session turn."
  (unless (fboundp 'che-session-create)
    (let ((inhibit-message t)
          (root (or (and (boundp 'che-root-directory) che-root-directory)
                    (file-name-directory
                     (directory-file-name
                      (file-name-directory
                       (directory-file-name
                        (file-name-directory
                         (or load-file-name buffer-file-name)))))))))
      (load (expand-file-name "che.el" root) nil t))))

(defvar che-cli--turn-timeout nil
  "Optional positive seconds for one CLI turn; nil means no whole-turn limit.")

(defconst che-cli--help
  "che -- interactive TUI or one-shot CLI turn

Usage:
  che [options] [prompt...]

The prompt is the remaining arguments joined by spaces.  With no
prompt on a terminal, che enters the interactive TUI.  With no
prompt on a pipe, standard input supplies it.

Options:
  -h, --help                 Show this help
  -v, --version              Show the che version
  -i, --tui                  Enter interactive terminal UI (TUI)
      --fullscreen           Enter full-screen viewport TUI (default on TTY)
      --inline               Enter inline scrollback TUI
  -c, --continue             Resume the most recently updated session
  -r, --resume [session]     Resume a session by id or name
                             With no session, same as --continue
      --model <name>         Model name, or provider/model
      --provider <symbol>    Provider symbol, such as deepseek
      --name <name>          Name for a new session
      --output-format <fmt>  text (default) or json
      --session-dir <dir>    Session directory for this run
      --runtime <rt>         Runtime engine: eliscript or emacs

--resume and --continue work in both TUI and one-shot CLI mode: they
load the saved session and append new turns.  When a run finishes, the
Session ID is printed at the end so it can be resumed later.
A new run records the current directory.  A resumed run uses the
directory stored on the session.  An empty stored directory uses
the current directory.

Exit status is 0 when the Run and any tracked Task complete, 1 when
either does not complete, and 2 for invalid arguments or session selection.
"
  "Help text for the chat command.")

(defun che-cli--tty-stdin-p ()
  "Return non-nil when standard input is a terminal."
  (let ((env (getenv "CHE_TTY_STDIN")))
    (cond
     ((equal env "1") t)
     ((equal env "0") nil)
     (t (eq 0 (ignore-errors
                (call-process "test" "/dev/stdin" nil nil "-t" "0")))))))

(defun che-cli--read-stdin ()
  "Return standard input as a string, or nil on a terminal."
  (unless (che-cli--tty-stdin-p)
    (with-temp-buffer
      (insert-file-contents-literally "/dev/stdin")
      (string-trim (buffer-string)))))

(defun che-cli--take-value (argv flag)
  "Return (value . rest) after FLAG in ARGV, or signal a usage error."
  (unless argv
    (error "Option %s needs a value" flag))
  (when (string-prefix-p "-" (car argv))
    (error "Option %s needs a value" flag))
  (cons (car argv) (cdr argv)))

(defun che-cli-parse (argv)
  "Parse ARGV into a plist.

Keys are :help, :version, :tui, :continue, :resume, :provider, :model,
:name, :format, :session-dir, :runtime, and :prompt.  :resume is nil
when the flag means the latest session; :continue is then set as well."
  (let (help version tui screen-mode continue resume provider model name format session-dir
             runtime prompt-words (rest argv))
    (while rest
      (let ((arg (car rest)))
        (setq rest (cdr rest))
        (cond
         ((member arg '("-h" "--help")) (setq help t))
         ((member arg '("-v" "--version")) (setq version t))
         ((member arg '("-i" "--tui")) (setq tui t))
         ((equal arg "--fullscreen") (setq tui t screen-mode :fullscreen))
         ((equal arg "--inline") (setq tui t screen-mode :inline))
         ((member arg '("-c" "--continue")) (setq continue t))
         ((member arg '("-r" "--resume"))
          (if (or (null rest) (string-prefix-p "-" (car rest)))
              (setq continue t)
            (setq resume (car rest)
                  rest (cdr rest))))
         ((string-prefix-p "--runtime=" arg)
          (setq runtime (substring arg (length "--runtime=")))
          (unless (member runtime '("eliscript" "eli" "emacs"))
            (error "Unknown runtime: %s" runtime)))
         ((member arg '("--model" "--provider" "--name"
                        "--output-format" "--session-dir" "--runtime"))
          (let ((taken (che-cli--take-value rest arg)))
            (pcase arg
              ("--model" (setq model (car taken)))
              ("--provider" (setq provider (car taken)))
              ("--name" (setq name (car taken)))
              ("--output-format" (setq format (car taken)))
              ("--session-dir" (setq session-dir (car taken)))
              ("--runtime"
               (setq runtime (car taken))
               (unless (member runtime '("eliscript" "eli" "emacs"))
                 (error "Unknown runtime: %s" runtime))))
            (setq rest (cdr taken))))
         ((string-prefix-p "-" arg)
          (error "Unknown option: %s" arg))
         (t (push arg prompt-words)))))
    (when (and resume continue)
      (error "--resume and --continue cannot be combined"))
    (list :help help
          :version version
          :tui tui
          :screen-mode screen-mode
          :continue continue
          :resume resume
          :provider provider
          :model model
          :name name
          :format (or format "text")
          :session-dir session-dir
          :runtime runtime
          :prompt (and prompt-words
                       (string-join (nreverse prompt-words) " ")))))

(defun che-cli--session-label (session)
  "Return the name a person would type for SESSION."
  (or (and (not (che-session-anonymous-p session))
           (che-session-name session))
      (che-session-display-name session)))

(defun che-cli--find-session (sessions selector)
  "Return the unique SESSION in SESSIONS matching SELECTOR."
  (or (cl-find selector sessions :key #'che-session-id :test #'equal)
      (let ((named
             (cl-remove-if-not
              (lambda (session)
                (or (equal selector (che-session-name session))
                    (equal selector (che-cli--session-label session))))
              sessions)))
        (cond
         ((= (length named) 1) (car named))
         ((> (length named) 1)
          (error "Session name matches more than one session: %s" selector))
         (t
          (let ((prefixed
                 (cl-remove-if-not
                  (lambda (session)
                    (or (string-prefix-p selector (che-session-id session))
                        (and (che-session-name session)
                             (string-prefix-p selector
                                              (che-session-name session)))))
                  sessions)))
            (cond
             ((= (length prefixed) 1) (car prefixed))
             ((> (length prefixed) 1)
              (error "Session selector is ambiguous: %s" selector))
             (t (error "No session matches %s" selector)))))))))

(defun che-cli--settle-pending-store (&optional _session)
  "Wait for already-queued storage work on open stores without opening a new store."
  (when (and noninteractive (boundp 'che-session-store--stores))
    (maphash
     (lambda (_key store)
       (ignore-errors
         (while (and (> (che-session-store-pending store) 0)
                     (not (che-session-store-frozen-p store)))
           (accept-process-output nil 0.001))))
     che-session-store--stores)))

(defun che-cli--ensure-session-directories (session &optional directory)
  "Ensure SESSION has working-directory, root-directory, work-target, and code capability."
  (when session
    (let* ((cwd (file-name-as-directory
                 (expand-file-name (or directory default-directory))))
           (root (file-name-as-directory
                  (expand-file-name
                   (or (and (fboundp 'che-code--detect-project-root)
                            (ignore-errors (che-code--detect-project-root cwd)))
                       (locate-dominating-file cwd ".git")
                       cwd))))
           (che-session-auto-save nil))
      (when (and (fboundp 'che-work-target-initialize-session)
                 (null (che-work-target-list session))
                 (null (che-session-metadata-get session 'activeWorkTargetId)))
        (ignore-errors (che-work-target-initialize-session session root)))
      (unless (che-session-root-directory session)
        (che-session-set-root-directory session root))
      (unless (che-session-working-directory session)
        (che-session-set-working-directory session cwd))
      (when (and (fboundp 'che-code-enable)
                 (not (che-session-metadata-get session 'code-enabled)))
        (ignore-errors (che-code-enable session (che-session-root-directory session))))))
  session)

(defun che-cli--resolve-session (parsed)
  "Return the session selected by PARSED, creating one when needed."
  (let* ((selector (plist-get parsed :resume))
         (exact (and (stringp selector)
                     (string-match-p "\\`[A-Za-z0-9_-]+\\'" selector)
                     (file-exists-p (che-session--file-name selector))))
         (session
          (if exact
              (let ((loaded (che-session--load-with-reason selector)))
                (or (car loaded)
                    (error "Cannot restore Session %s: %s" selector (cdr loaded))))
            (if (or (plist-get parsed :continue) selector)
                (let ((sessions (che-session-list)))
                  (unless sessions
                    (error "No session to resume"))
                  (if (plist-get parsed :resume)
                      (che-cli--find-session sessions (plist-get parsed :resume))
                    (car sessions)))
              (let ((auto-save che-session-auto-save)
                    created)
                (let ((che-session-auto-save nil))
                  (setq created
                        (che-session-create (plist-get parsed :name)
                                            (and (plist-get parsed :provider)
                                                 (intern (plist-get parsed :provider)))))
                  (che-cli--ensure-session-directories created default-directory))
                (when auto-save
                  (che-session-save created))
                created)))))
    (che-cli--settle-pending-store session)
    session))

(defun che-cli--apply-model (session parsed)
  "Apply the model flags in PARSED onto SESSION."
  (let* ((raw (plist-get parsed :model))
         (slash (and raw (string-match "\\`\\([^/]+\\)/\\(.+\\)\\'" raw)))
         (provider (or (plist-get parsed :provider)
                       (and slash (match-string 1 raw))))
         (model (cond (slash (match-string 2 raw))
                      (raw raw))))
    (when provider
      (setf (che-session-model-id session) (intern provider)))
    (when model
      (setf (che-session-model-name session) model))
    session))

(defun che-cli--prompt (parsed)
  "Return the prompt from PARSED or standard input."
  (let ((prompt (or (plist-get parsed :prompt)
                    (che-cli--read-stdin))))
    (when (or (null prompt) (string-empty-p prompt))
      (error "Missing prompt"))
    prompt))

(defvar che-cli--request-message-id nil
  "Canonical user message owned by the current CLI ingress.")

(defun che-cli--await-input (session &optional handle)
  "Wait for SESSION's input publication and check exact HANDLE when supplied."
  (unless noninteractive (error "CLI input waiting requires a batch runtime"))
  (let ((store (che-session-storage session)))
    (while (and (or (> (che-session-store-pending store) 0)
                    (and handle (not (che-session-store-handle-done-p handle))))
                (not (che-session-store-frozen-p store)))
      (accept-process-output nil 0.001))
    (when (and handle (not (che-session-store-handle-published-p handle)))
      (error "CLI input publication failed: %s (%s)"
             (or (che-session-store-handle-reason handle) "No confirmed publication")
             (che-session-store-handle-status handle)))
    (when (che-session-store-frozen-p store)
      (error "CLI input storage requires reconciliation"))))

(defun che-cli--record-user (session prompt)
  "Publish PROMPT as an ordered user message on SESSION and return it."
  (che-cli--await-input session)
  (let ((message (make-che-message
                  :id (che-session-new-message-id)
                  :role :user
                  :content prompt
                  :timestamp (current-time))))
    (che-transcript-stamp
     message :category 'user
     :turn (1+ (seq-count (lambda (entry) (eq :user (che-message-role entry)))
                         (che-session-messages session))))
    (let ((handle (che-session-append-messages-async session (list message))))
      (unless handle (error "CLI input has no storage submission"))
      (che-cli--await-input session handle))
    message))

(defun che-cli--run-agent (session)
  "Run one synchronous agent turn for SESSION.

Returns the agent-end event after the Agent commits its messages to SESSION."
  (unless noninteractive (error "CLI Agent waiting requires a batch runtime"))
  (che-cli--await-input session)
  (let* ((che--current-session session)
         (provider (che-session-model-id session))
         (model (che-session-model-name session))
         (messages (che-ui--prepare-messages-with-tools
                    (che-session-messages session)))
         (ended nil)
         (run nil)
         (stopping nil)
         (shutdown-hook nil)
         (deadline (and che-cli--turn-timeout
                        (+ (float-time) che-cli--turn-timeout)))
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
                  (funcall stop-owned "CLI process is shutting down")
                (kill-emacs 1)))))
    (add-hook 'kill-emacs-hook shutdown-hook)
    (unwind-protect
        (progn
          (setq run (che-agent-start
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
                           :transport 'sync
                           :request-options (list :timeout che-ui-request-timeout)
                           :followup-request-options
                           (list :timeout che-ui-tool-followup-timeout)
                           :on-event
                           (lambda (event)
                             (pcase (plist-get event :type)
                               ('message-appended nil)
                               ('agent-end
                                (setq ended event)))))))
          ;; The model request returns before its reply.  Batch Emacs exits
          ;; with the script, so this loop has to keep the process alive
          ;; until agent-end arrives.
          (while (and (null ended)
                      (or (null deadline) (< (float-time) deadline)))
            (accept-process-output nil 0.001))
          (unless ended
            (funcall stop-owned "CLI turn deadline exceeded"))
          (or ended
              (list :type 'agent-end
                    :status 'error
                    :reason "the turn did not finish")))
      (remove-hook 'kill-emacs-hook shutdown-hook)
      (funcall stop-owned "CLI waiter left before Agent settlement"))))

(defun che-cli--emit-session-footer (session)
  "Print SESSION's ID and resume command hint at the end of a run."
  (when (and session (che-session-id session))
    (princ (format "Session ID: %s (resume: che --resume %s)\n"
                   (che-session-id session)
                   (che-session-id session)))))

(defun che-cli--emit (session event format)
  "Print EVENT for SESSION in FORMAT and return composed success."
  (let* ((run-status (plist-get event :status))
         (task-id (plist-get event :task-id))
         (task-outcome (plist-get event :task-outcome))
         (known-outcome
          (memq task-outcome '(completed partial blocked failed cancelled)))
         (status (cond ((not (eq run-status 'completed))
                        (or run-status 'error))
                       ((and task-id (not known-outcome)) 'error)
                       ((and task-id (not (eq task-outcome 'completed)))
                        task-outcome)
                       (t run-status)))
         (content (or (plist-get event :content) ""))
         (reason
          (unless (eq status 'completed)
            (if (and task-id (not known-outcome))
                "Tracked task outcome is unavailable."
              (format "%s" (or (plist-get event :task-outcome-error)
                               (plist-get event :reason)
                               status "the turn failed"))))))
    (when reason
      (princ (format "che: %s\n" reason) #'external-debugging-output))
    (if (equal format "json")
        (princ (concat
                (json-encode
                `((session . ,(che-session-id session))
                   (status . ,(symbol-name status))
                   (runStatus . ,(symbol-name (or run-status 'error)))
                   (taskId . ,task-id)
                   (taskOutcome . ,(and known-outcome
                                        (symbol-name task-outcome)))
                   (content . ,content)
                   (reason . ,reason)))
                "\n"))
      (when (and (stringp content) (not (string-empty-p content)))
        (princ content)
        (unless (string-suffix-p "\n" content)
          (princ "\n")))
      (che-cli--emit-session-footer session))
    (eq status 'completed)))

(declare-function che-tui-run "che-tui" (parsed))

(defun che-cli--should-enter-tui-p (parsed)
  "Return non-nil when PARSED should enter interactive TUI mode."
  (or (plist-get parsed :tui)
      (and (null (plist-get parsed :prompt))
           (equal (plist-get parsed :format) "text")
           (che-cli--tty-stdin-p))))

(defun che-cli-run (parsed)
  "Execute PARSED and return an exit status."
  (let ((format (plist-get parsed :format)))
    (unless (member format '("text" "json"))
      (error "Unknown output format: %s" format))
    (che-cli--ensure-runtime)
    (if (che-cli--should-enter-tui-p parsed)
        (progn
          (require 'che-tui)
          (che-tui-run parsed))
      (when (plist-get parsed :session-dir)
        (setq che-session-directory
              (file-name-as-directory
               (expand-file-name (plist-get parsed :session-dir)))))
      (let* ((session (che-cli--apply-model
                       (che-cli--resolve-session parsed)
                       parsed))
             (prompt (che-cli--prompt parsed)))
        (unless (che-session-working-directory session)
          (che-session-set-working-directory session default-directory))
        (let* ((user (che-cli--record-user session prompt))
               (che-cli--request-message-id (che-message-id user))
               (event (che-cli--run-agent session)))
          (ignore-errors (che-cli--await-input session))
          (if (che-cli--emit session event format) 0 1))))))

(defun che-cli--close-stores ()
  "Close all Session stores owned by this CLI process and await worker exit."
  (when (and noninteractive (boundp 'che-session-store--stores))
    (let (stores writers)
      (maphash
       (lambda (_key store)
         (push store stores)
         (when (che-session-store-writer store)
           (push (che-session-store-writer store) writers)))
       che-session-store--stores)
      (dolist (store stores)
        (ignore-errors
          (while (and (> (che-session-store-pending store) 0)
                      (not (che-session-store-frozen-p store)))
            (accept-process-output nil 0.001)))
        (ignore-errors (che-session-store-close store)))
      (let ((deadline (+ (float-time) 5.0)))
        (while (and (< (float-time) deadline)
                    (seq-some
                     (lambda (writer)
                       (let ((proc (che-session-writer-process writer))
                             (key (che-session-writer-key writer)))
                         (or (and (boundp 'che-session-writer--owners)
                                  (gethash key che-session-writer--owners)
                                  (not (memq (che-session-writer-status writer)
                                             '(indeterminate failed closed))))
                             (and proc (process-live-p proc)))))
                     writers))
          (accept-process-output nil 0.001))))))

(defun che-cli-main ()
  "Parse this process's arguments, run one turn, and return an exit status."
  (unwind-protect
      (condition-case err
          (let ((parsed (che-cli-parse
                         (if (equal (car command-line-args-left) "--")
                             (cdr command-line-args-left)
                           command-line-args-left))))
            (setq command-line-args-left nil)
            (cond
             ((plist-get parsed :help)
              (princ che-cli--help)
              0)
             ((plist-get parsed :version)
              (princ (format "che %s\n" che-version))
              0)
             (t (che-cli-run parsed))))
        (error
         (princ (format "che: %s\n" (error-message-string err))
                #'external-debugging-output)
         2))
    (che-cli--close-stores)))

(provide 'che-cli)
;;; che-cli.el ends here
