;;; chat-cli.el --- Non-interactive chat command -*- lexical-binding: t -*-

;; Copyright (C) 2026 chat.el contributors
;; License: 1PL (One Public License) - https://license.pub/1pl/

;;; Commentary:

;; One-shot command entry.  The interactive product stays in Emacs,
;; including `emacs -nw`.  This file only parses arguments, resumes or
;; creates a session, and runs one agent turn.

;;; Code:

(require 'cl-lib)
(require 'json)
(require 'chat-session)
(require 'chat-agent)
(require 'chat-agent-transcript)
(require 'chat-ui)

(defconst chat-cli--help
  "chat -- one turn of chat.el, then exit

Usage:
  chat [options] [prompt...]

The prompt is the remaining arguments joined by spaces.  With no
prompt, a pipe supplies it.  A terminal with no prompt is an error.

Options:
  -h, --help                 Show this help
  -v, --version              Show the chat.el version
  -c, --continue             Resume the most recently updated session
  -r, --resume [session]     Resume a session by id or name
                             With no session, same as --continue
      --model <name>         Model name, or provider/model
      --provider <symbol>    Provider symbol, such as deepseek
      --name <name>          Name for a new session
      --output-format <fmt>  text (default) or json
      --session-dir <dir>    Session directory for this run

--resume and --continue load the saved session and append this turn.
A new run records the current directory.  A resumed run uses the
directory stored on the session when it still exists.

Exit status is 0 when the turn completes, 1 when the run fails, and
2 when the arguments or the session selector are wrong.
"
  "Help text for the chat command.")

(defun chat-cli--tty-stdin-p ()
  "Return non-nil when standard input is a terminal."
  (eq 0 (call-process "test" nil nil nil "-t" "0")))

(defun chat-cli--read-stdin ()
  "Return standard input as a string, or nil on a terminal."
  (unless (chat-cli--tty-stdin-p)
    (with-temp-buffer
      (insert-file-contents-literally "/dev/stdin")
      (string-trim (buffer-string)))))

(defun chat-cli--take-value (argv flag)
  "Return (value . rest) after FLAG in ARGV, or signal a usage error."
  (unless argv
    (error "Option %s needs a value" flag))
  (when (string-prefix-p "-" (car argv))
    (error "Option %s needs a value" flag))
  (cons (car argv) (cdr argv)))

(defun chat-cli-parse (argv)
  "Parse ARGV into a plist.

Keys are :help, :version, :continue, :resume, :provider, :model,
:name, :format, :session-dir, and :prompt.  :resume is nil when the
flag means the latest session; :continue is then set as well."
  (let (help version continue resume provider model name format session-dir
             prompt-words (rest argv))
    (while rest
      (let ((arg (car rest)))
        (setq rest (cdr rest))
        (cond
         ((member arg '("-h" "--help")) (setq help t))
         ((member arg '("-v" "--version")) (setq version t))
         ((member arg '("-c" "--continue")) (setq continue t))
         ((member arg '("-r" "--resume"))
          (if (or (null rest) (string-prefix-p "-" (car rest)))
              (setq continue t)
            (setq resume (car rest)
                  rest (cdr rest))))
         ((member arg '("--model" "--provider" "--name"
                        "--output-format" "--session-dir"))
          (let ((taken (chat-cli--take-value rest arg)))
            (pcase arg
              ("--model" (setq model (car taken)))
              ("--provider" (setq provider (car taken)))
              ("--name" (setq name (car taken)))
              ("--output-format" (setq format (car taken)))
              ("--session-dir" (setq session-dir (car taken))))
            (setq rest (cdr taken))))
         ((string-prefix-p "-" arg)
          (error "Unknown option: %s" arg))
         (t (push arg prompt-words)))))
    (when (and resume continue)
      (error "--resume and --continue cannot be combined"))
    (list :help help
          :version version
          :continue continue
          :resume resume
          :provider provider
          :model model
          :name name
          :format (or format "text")
          :session-dir session-dir
          :prompt (and prompt-words
                       (string-join (nreverse prompt-words) " ")))))

(defun chat-cli--session-label (session)
  "Return the name a person would type for SESSION."
  (or (and (not (chat-session-anonymous-p session))
           (chat-session-name session))
      (chat-session-display-name session)))

(defun chat-cli--find-session (sessions selector)
  "Return the unique SESSION in SESSIONS matching SELECTOR."
  (or (cl-find selector sessions :key #'chat-session-id :test #'equal)
      (let ((named
             (cl-remove-if-not
              (lambda (session)
                (or (equal selector (chat-session-name session))
                    (equal selector (chat-cli--session-label session))))
              sessions)))
        (cond
         ((= (length named) 1) (car named))
         ((> (length named) 1)
          (error "Session name matches more than one session: %s" selector))
         (t
          (let ((prefixed
                 (cl-remove-if-not
                  (lambda (session)
                    (or (string-prefix-p selector (chat-session-id session))
                        (and (chat-session-name session)
                             (string-prefix-p selector
                                              (chat-session-name session)))))
                  sessions)))
            (cond
             ((= (length prefixed) 1) (car prefixed))
             ((> (length prefixed) 1)
              (error "Session selector is ambiguous: %s" selector))
             (t (error "No session matches %s" selector)))))))))

(defun chat-cli--resolve-session (parsed)
  "Return the session selected by PARSED, creating one when needed."
  (if (or (plist-get parsed :continue) (plist-get parsed :resume))
      (let ((sessions (chat-session-list)))
        (unless sessions
          (error "No session to resume"))
        (if (plist-get parsed :resume)
            (chat-cli--find-session sessions (plist-get parsed :resume))
          (car sessions)))
    (chat-session-create (plist-get parsed :name)
                         (and (plist-get parsed :provider)
                              (intern (plist-get parsed :provider))))))

(defun chat-cli--apply-model (session parsed)
  "Apply the model flags in PARSED onto SESSION."
  (let* ((raw (plist-get parsed :model))
         (slash (and raw (string-match "\\`\\([^/]+\\)/\\(.+\\)\\'" raw)))
         (provider (or (plist-get parsed :provider)
                       (and slash (match-string 1 raw))))
         (model (cond (slash (match-string 2 raw))
                      (raw raw))))
    (when provider
      (setf (chat-session-model-id session) (intern provider)))
    (when model
      (setf (chat-session-model-name session) model))
    session))

(defun chat-cli--prompt (parsed)
  "Return the prompt from PARSED or standard input."
  (let ((prompt (or (plist-get parsed :prompt)
                    (chat-cli--read-stdin))))
    (when (or (null prompt) (string-empty-p prompt))
      (error "Missing prompt"))
    prompt))

(defun chat-cli--record-user (session prompt)
  "Append PROMPT as a user message on SESSION and return it."
  (let ((message (make-chat-message
                  :id (chat-session-new-message-id)
                  :role :user
                  :content prompt
                  :timestamp (current-time))))
    (chat-session-add-message session message)
    message))

(defun chat-cli--run-agent (session)
  "Run one synchronous agent turn for SESSION.

Returns the agent-end event.  Messages the loop appends are written
onto SESSION, which is what makes --resume see them next time."
  (let* ((chat--current-session session)
         (provider (chat-session-model-id session))
         (model (chat-session-model-name session))
         (messages (chat-ui--prepare-messages-with-tools
                    (chat-session-messages session)))
         (ended nil)
         (deadline (+ (float-time) 600)))
    (chat-agent-start
     (list :provider provider
           :model model
           :messages messages
           :session session
           :project-root (or (chat-session-working-directory session)
                             default-directory)
           :context-target-path (or (chat-session-working-directory session)
                                    default-directory)
           :transport 'sync
           :on-event
           (lambda (event)
             (pcase (plist-get event :type)
               ('message-appended
                (chat-agent-transcript-persist-message
                 session (plist-get event :message)))
               ('agent-end
                (setq ended event))))))
    ;; The model request returns before its reply.  Batch Emacs exits
    ;; with the script, so this loop has to keep the process alive
    ;; until agent-end arrives.
    (while (and (null ended) (< (float-time) deadline))
      (accept-process-output nil 0.2))
    (or ended
        (list :type 'agent-end
              :status 'error
              :reason "the turn did not finish"))))

(defun chat-cli--emit (session event format)
  "Print EVENT for SESSION in FORMAT."
  (let ((status (plist-get event :status))
        (content (or (plist-get event :content) "")))
    (unless (eq status 'completed)
      (princ (format "chat: %s\n"
                     (or (plist-get event :reason) status "the turn failed"))
             #'external-debugging-output))
    (if (equal format "json")
        (princ (concat
                (json-encode
                 `((session . ,(chat-session-id session))
                   (status . ,(symbol-name (or status 'error)))
                   (content . ,content)))
                "\n"))
      (when (and (stringp content) (not (string-empty-p content)))
        (princ content)
        (unless (string-suffix-p "\n" content)
          (princ "\n"))))
    (eq status 'completed)))

(defun chat-cli-run (parsed)
  "Execute PARSED and return an exit status."
  (let ((format (plist-get parsed :format)))
    (unless (member format '("text" "json"))
      (error "Unknown output format: %s" format))
    (when (plist-get parsed :session-dir)
      (setq chat-session-directory
            (file-name-as-directory
             (expand-file-name (plist-get parsed :session-dir)))))
    (let* ((session (chat-cli--apply-model
                     (chat-cli--resolve-session parsed)
                     parsed))
           (prompt (chat-cli--prompt parsed)))
      (unless (chat-session-working-directory session)
        (chat-session-set-working-directory session default-directory))
      (chat-cli--record-user session prompt)
      (let ((event (chat-cli--run-agent session)))
        (if (chat-cli--emit session event format) 0 1)))))

(defun chat-cli-main ()
  "Parse this process's arguments, run one turn, and return an exit status."
  (condition-case err
      (let ((parsed (chat-cli-parse
                     (if (equal (car command-line-args-left) "--")
                         (cdr command-line-args-left)
                       command-line-args-left))))
        (setq command-line-args-left nil)
        (cond
         ((plist-get parsed :help)
          (princ chat-cli--help)
          0)
         ((plist-get parsed :version)
          (princ (format "chat.el %s\n" chat-version))
          0)
         (t (chat-cli-run parsed))))
    (error
     (princ (format "chat: %s\n" (error-message-string err))
            #'external-debugging-output)
     2)))

(provide 'chat-cli)
;;; chat-cli.el ends here
