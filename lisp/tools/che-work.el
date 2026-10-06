;;; che-work.el --- Work orchestration services for che -*- lexical-binding: t -*-

;; Copyright (C) 2026 che contributors

;; Author: che contributors
;; Keywords: chat, tasks, workflows

;; This file is not part of GNU Emacs.

;;; Commentary:

;; Background tasks, session-local work records, and resumable declarative
;; workflows.  Workflow steps call registered tools or pause at explicit
;; approval checkpoints; they never evaluate arbitrary Lisp.
;;
;; Background commands go through `che-command-gate', the same decision
;; `shell_execute' uses.  They did not until recently, and the gap was not
;; a small one: this is the only tool that hands a model-supplied string
;; to `sh -c', so while `shell_execute' refused `git log' for not being on
;; a list, the identical command ran here unexamined.  A subagent session
;; is created with auto-approve on, so on that path there was no list and
;; no prompt either.  A strict gate beside an open window is not a
;; boundary, and the strict half only cost us the time spent going around
;; it.
;;
;; The policy here is not the same list as `shell_execute' -- this tool
;; exists to run shell lines, so `&&' and `|' are accepted and each
;; segment is checked -- but the decision is the same function, so there
;; is one place to read and one place to change.

;;; Code:

(require 'cl-lib)
(require 'json)
(require 'subr-x)
(require 'che-command-gate)
(require 'che-execution)
(require 'che-event)
(require 'che-goal)
(require 'che-requirement)
(require 'che-session)
(require 'che-task)
(require 'che-timer)
(require 'che-tool-caller)
(require 'che-tool-forge)

(declare-function che-approval-command-consent-p "che-approval" ())
(declare-function che-approval-dangerous-mode-p "che-approval" (&optional session))
(declare-function che-approval-local-execution-p "che-approval" (&optional session))
(declare-function che-session-get "che-session" (session-id))

(defgroup che-work nil
  "Work orchestration for che."
  :group 'chat)

(defcustom che-work-directory
  (expand-file-name "~/.che/work/")
  "Directory where background task state and logs are stored."
  :type 'directory
  :group 'che-work)

(defcustom che-work-task-output-max-bytes 20000
  "Maximum background task log bytes returned from one tool call."
  :type 'integer
  :group 'che-work)

(defcustom che-work-notify-task-completion t
  "Whether completed background tasks produce a desktop notification."
  :type 'boolean
  :group 'che-work)

(defcustom che-work-workflow-max-steps 100
  "Maximum number of steps accepted in one workflow."
  :type 'integer
  :group 'che-work)

(defcustom che-work-task-allowed-commands
  '("ls" "cat" "pwd" "echo" "printf" "head" "tail" "grep" "find" "wc" "which"
    "type" "du" "stat" "sort" "uniq" "cut" "sed" "awk" "tr" "git" "sleep"
    "true" "false" "test" "mkdir" "cd")
  "Programs a background task may run.

Deliberately close to `che-tool-shell-allowed-commands' and deliberately
not open-ended.  A background task used to be `sh -c ANYTHING', which on
an auto-approved subagent session meant a model could run anything at all
with nothing between it and the shell.

Build and test runners are not here, because guessing which ones a
project uses would produce a list that is wrong for every project and
reassuring in all of them.  Add the ones this machine needs -- \"make\",
\"cargo\", \"npm\", \"pytest\" -- and the refusal names this variable when
something is missing, so the gap says how to close itself."
  :type '(repeat string)
  :group 'che-work)

(defvar che-work-task-finished-hook nil
  "Hook run with one argument, a finished `che-work-task'.")

(cl-defstruct che-work-task
  id
  session-id
  command
  directory
  status
  started-at
  ended-at
  exit-code
  log-file
  process
  execution)

(defvar che-work--tasks (make-hash-table :test 'equal)
  "Known background tasks keyed by id.")

(defconst che-work--task-json-fields
  '("id" "sessionId" "command" "directory" "status"
    "startedAt" "endedAt" "exitCode" "logFile")
  "Exact fields in one persisted background task.")

(defconst che-work--task-statuses
  '(("queued" . queued)
    ("running" . running)
    ("succeeded" . succeeded)
    ("failed" . failed)
    ("cancelled" . cancelled)
    ("interrupted" . interrupted))
  "Closed mapping of persisted background task statuses.")

(defvar che-work--global-state nil
  "Fallback work state when no session is active.")

(defvar che-work--syncing-workflow-task nil
  "Non-nil while workflow and task adapters synchronize each other.")

(defun che-work--ensure-directory ()
  "Ensure the work directory exists."
  (unless (file-directory-p che-work-directory)
    (make-directory che-work-directory t)))

(defun che-work--state-file ()
  "Return the background task state file."
  (expand-file-name "tasks.json" che-work-directory))

(defun che-work--task-id ()
  "Return a fresh work task id."
  (che-session-new-message-id "task"))

(defun che-work--runtime-task-status (status)
  "Map background or workflow STATUS to canonical `che-task' state."
  (pcase (if (stringp status) (intern status) status)
    ('pending 'queued)
    ('running 'running)
    ('awaiting-approval 'waiting-approval)
    ('paused 'needs-attention)
    ('succeeded 'completed)
    ('completed 'completed)
    ('failed 'failed)
    ('cancelled 'cancelled)
    ('interrupted 'partial)
    (_ 'failed)))

(defun che-work--timestamp ()
  "Return the current timestamp string."
  (format-time-string "%Y-%m-%dT%H:%M:%S" (current-time)))

(defun che-work--event-payload (task)
  "Return bounded lifecycle facts for TASK."
  (delq nil
        (list
         (cons 'status (format "%s" (che-work-task-status task)))
         (cons 'command
               (truncate-string-to-width
                (or (che-work-task-command task) "") 500 nil nil t))
         (cons 'directory (che-work-task-directory task))
         (when (che-work-task-exit-code task)
           (cons 'exit_code (che-work-task-exit-code task))))))

(defun che-work--emit-task-event (type task)
  "Publish lifecycle TYPE for TASK."
  (che-event-emit
   type
   :session-id (che-work-task-session-id task)
   :task-id (che-work-task-id task)
   :source 'work
   :subject task
   :payload (che-work--event-payload task)))

(defun che-work--notify-task-finished (task)
  "Notify the user that TASK reached a terminal state."
  (che-timer-notify-target (che-work-task-id task))
  (run-hook-with-args 'che-work-task-finished-hook task)
  (when che-work-notify-task-completion
    (let ((title (format "Background task %s"
                         (symbol-name (che-work-task-status task))))
          (body (format "%s\n%s"
                        (che-work-task-id task)
                        (che-work-task-command task))))
      (if (and (not noninteractive)
               (featurep 'dbusbind))
          (condition-case nil
              (if (and (require 'notifications nil t)
                       (fboundp 'notifications-notify))
                  (notifications-notify :title title :body body
                                        :app-name "che.el")
                (message "%s: %s" title body))
            (error (message "%s: %s" title body)))
        (message "%s: %s" title body)))))

(defun che-work--task-to-json (task)
  "Convert TASK to JSON-friendly data."
  `(("id" . ,(che-work-task-id task))
    ("sessionId" . ,(che-work-task-session-id task))
    ("command" . ,(che-work-task-command task))
    ("directory" . ,(che-work-task-directory task))
    ("status" . ,(symbol-name (che-work-task-status task)))
    ("startedAt" . ,(che-work-task-started-at task))
    ("endedAt" . ,(che-work-task-ended-at task))
    ("exitCode" . ,(che-work-task-exit-code task))
    ("logFile" . ,(che-work-task-log-file task))))

(defun che-work--require-exact-json-object (data fields context)
  "Return DATA when it has exactly FIELDS, or signal for CONTEXT."
  (unless (and (listp data) (cl-every #'consp data))
    (error "%s must be a JSON object" context))
  (let ((seen (make-hash-table :test 'equal)))
    (dolist (entry data)
      (let ((key (car entry)))
        (unless (and (stringp key) (member key fields))
          (error "%s contains unknown field %S" context key))
        (when (gethash key seen)
          (error "%s repeats field %s" context key))
        (puthash key t seen)))
    (dolist (field fields)
      (unless (gethash field seen)
        (error "%s is missing field %s" context field))))
  data)

(defun che-work--required-json-string (data field)
  "Return non-empty string FIELD from JSON object DATA."
  (let ((value (cdr (assoc field data))))
    (unless (and (stringp value) (not (string-empty-p value)))
      (error "Background task field %s must be a non-empty string" field))
    value))

(defun che-work--nullable-json-string (data field)
  "Return nullable string FIELD from JSON object DATA."
  (let ((value (cdr (assoc field data))))
    (cond
     ((eq value :json-null) nil)
     ((stringp value) value)
     (t (error "Background task field %s must be a string or null" field)))))

(defun che-work--task-from-json (data)
  "Decode exact unversioned JSON object DATA into a task struct."
  (che-work--require-exact-json-object
   data che-work--task-json-fields "Background task")
  (let* ((status-name (che-work--required-json-string data "status"))
         (status (cdr (assoc status-name che-work--task-statuses)))
         (exit-code (cdr (assoc "exitCode" data))))
    (unless status
      (error "Unknown background task status %S" status-name))
    (unless (or (eq exit-code :json-null) (integerp exit-code))
      (error "Background task field exitCode must be an integer or null"))
    (make-che-work-task
     :id (che-work--required-json-string data "id")
     :session-id (che-work--nullable-json-string data "sessionId")
     :command (che-work--required-json-string data "command")
     :directory (che-work--required-json-string data "directory")
     :status status
     :started-at (che-work--nullable-json-string data "startedAt")
     :ended-at (che-work--nullable-json-string data "endedAt")
     :exit-code (unless (eq exit-code :json-null) exit-code)
     :log-file (che-work--required-json-string data "logFile"))))

(defun che-work-save-tasks ()
  "Persist background task state."
  (che-work--ensure-directory)
  (let (tasks)
    (maphash (lambda (_id task)
               (push (che-work--task-to-json task) tasks))
             che-work--tasks)
    (setq tasks
          (sort tasks
                (lambda (left right)
                  (string< (cdr (assoc "id" left))
                           (cdr (assoc "id" right))))))
    (with-temp-file (che-work--state-file)
      (insert
       (json-encode
        `(("tasks" . ,(vconcat tasks))))))))

(defun che-work-load-tasks ()
  "Load background task state and mark stale running tasks interrupted."
  (che-work--ensure-directory)
  (let ((file (che-work--state-file)))
    (when (file-exists-p file)
      (condition-case _error
          (let* ((json-object-type 'alist)
                 (json-array-type 'vector)
                 (json-key-type 'string)
                 (json-null :json-null)
                 (json-false :json-false)
                 (data (with-temp-buffer
                         (insert-file-contents file)
                         (json-read-from-string (buffer-string))))
                 (loaded (make-hash-table :test 'equal)))
            (che-work--require-exact-json-object
             data '("tasks") "Background task store")
            (let ((entries (cdr (assoc "tasks" data))))
              (unless (vectorp entries)
                (error "Background task store field tasks must be an array"))
              (mapc
               (lambda (entry)
                 (let ((task (che-work--task-from-json entry)))
                   (when (gethash (che-work-task-id task) loaded)
                     (error "Duplicate background task id %s"
                            (che-work-task-id task)))
                   (when (eq (che-work-task-status task) 'running)
                     (setf (che-work-task-status task) 'interrupted
                           (che-work-task-ended-at task)
                           (che-work--timestamp)))
                   (puthash (che-work-task-id task) task loaded)))
               entries))
            (setq che-work--tasks loaded))
        (error
         (delete-file file)))))
  (hash-table-count che-work--tasks))

(defun che-work-task-refusal (command)
  "Return why COMMAND may not run as a background task, or nil when it may.

Separators are allowed and each segment is checked, because a background
task is a shell line by construction -- `cd build && make' is the shape
this tool is for, and refusing it would be refusing the tool."
  (che-command-gate-check command
                           :commands che-work-task-allowed-commands
                           :separators t))

(defun che-work--task-refusal-message (refusal command)
  "Return REFUSAL as the result text for background COMMAND."
  (concat
   (che-command-gate-explain refusal command)
   (when (eq (che-command-gate-refusal-code refusal) 'unknown-command)
     ". Add it to `che-work-task-allowed-commands' if this machine needs it")))

(defun che-work--runtime-resource (directory)
  "Return the scheduler resource for DIRECTORY."
  (list :key (concat "directory:"
                     (file-name-as-directory
                      (expand-file-name directory)))
        :mode 'write))

(defun che-work--task-approval-session (task)
  "Return the chat session that owns TASK, when it can still be resolved."
  (or (che-work--current-session)
      (when-let ((id (che-work-task-session-id task)))
        (and (fboundp 'che-session-get)
             (ignore-errors (che-session-get id))))))

(defun che-work--execution-request (task)
  "Build the execution request for background TASK.

An explicit approval or dangerous mode uses the unrestricted local backend --
the same boundary `shell_execute' gets -- so `programming_compile_task' and
`work_task_start' execute with the environment the operator approved.  Purely
automatic decisions keep the build sandbox: project roots only, no network."
  (let* ((id (che-work-task-id task))
         (command (che-work-task-command task))
         (directory (che-work-task-directory task))
         (argv (list shell-file-name shell-command-switch command))
         (local
          (and (fboundp 'che-approval-local-execution-p)
               (che-approval-local-execution-p
                (che-work--task-approval-session task)))))
    (if local
        (che-execution-request-from-context
         argv
         :backend 'local
         :directory directory
         :environment (copy-sequence process-environment)
         :policy 'local
         :session-id (che-work-task-session-id task)
         :task-id id
         :idempotency 'non-idempotent
         :metadata '((kind . "background-task")))
      (che-execution-request-from-context
       argv
       :backend (che-execution-backend-for-policy 'build)
       :directory directory
       :environment process-environment
       :policy 'build
       :read-roots (list directory)
       :write-roots (list directory)
       :network nil
       :require-process-tree-cleanup t
       :session-id (che-work-task-session-id task)
       :task-id id
       :idempotency 'non-idempotent
       :metadata '((kind . "background-task"))))))

(defun che-work--fail-process-task (task fail session reason)
  "Fail TASK once with REASON, preserving any prior terminal outcome."
  (unless (memq (che-work-task-status task) '(cancelled failed succeeded))
    (setf (che-work-task-status task) 'failed
          (che-work-task-ended-at task) (che-work--timestamp))
    (che-work-save-tasks)
    (che-work--notify-task-finished task)
    (funcall fail reason session)))

(defun che-work--run-process-task (task _runtime-task complete fail request session)
  "Start TASK with its submission-owned REQUEST and finish through callbacks."
  (let* ((id (che-work-task-id task))
         (log-file (che-work-task-log-file task))
         (default-directory (che-work-task-directory task))
         (process-environment (che-command-gate-environment)))
    (setf (che-work-task-status task) 'running
          (che-work-task-started-at task) (che-work--timestamp))
    (condition-case err
        (progn
          (setf (che-work-task-execution task)
                (che-execution-start
                  request
                  :name (concat "che-work-" id)
                  :buffer nil
                  :noquery t
                  :connection-type 'pipe
                  :on-error (lambda (record reason)
                              (setf (che-work-task-execution task) record)
                              (che-work--fail-process-task task fail session reason))
                  :on-start
                  (lambda (record process)
                    (if (memq (che-work-task-status task) '(cancelled failed succeeded))
                        (che-execution-cancel record "background task already settled")
                      (setf (che-work-task-process task) process)))
                  :filter (lambda (_proc chunk)
                            (write-region chunk nil log-file 'append 'silent))
                  :sentinel
                  (lambda (proc _event)
                    (unless (process-live-p proc)
                      (unless (eq (che-work-task-status task) 'cancelled)
                        (let ((exit-code (process-exit-status proc)))
                          (setf (che-work-task-status task)
                                (if (zerop exit-code) 'succeeded 'failed)
                                (che-work-task-exit-code task) exit-code
                                (che-work-task-ended-at task)
                                (che-work--timestamp))
                          (che-work-save-tasks)
                          (if (zerop exit-code)
                              (funcall complete `((exitCode . ,exit-code)
                                                  (logFile . ,log-file)) session)
                            (funcall fail
                                     (format "Process exited with %d"
                                             exit-code) session))
                          (che-work--notify-task-finished task)))))))
          (che-work-save-tasks)
          :async)
      (error
       (che-work--fail-process-task task fail session (error-message-string err))
       (signal (car err) (cdr err))))))

(defun che-work--cancel-process-task (task _runtime-task reason)
  "Cancel process adapter TASK with REASON."
  (setf (che-work-task-status task) 'cancelled
        (che-work-task-ended-at task) (che-work--timestamp))
  (when-let* ((record (che-work-task-execution task)))
    (che-execution-cancel record reason))
  (che-work-save-tasks)
  (che-work--notify-task-finished task)
  reason)

(defun che-work-task-start (command &optional directory)
  "Start COMMAND as a cancellable background task in DIRECTORY.

Refuses before starting anything when the command does not pass
`che-work-task-refusal', and says why.  A task that cannot run should
not appear in the task list as one that failed: the two look the same
afterwards and mean entirely different things.

The list is skipped when a person approved this command or dangerous mode
is on.  Build and test runners are what this tool is for, and they cannot
all be enumerated in advance -- `make', `cargo', `pytest', a project's own
script.  A user who reads `make test' and approves it has answered the
question the list exists to ask, and re-asking it in code only voids their
answer.  Under `auto' the list still decides, because there nobody read
anything."
  (when (che-work--delay-only-command-p command)
    (error
     (concat
      "Delay-only commands cannot run as background tasks: the start call "
      "returns immediately and the Agent never waits. Use process_run "
      "with the sleep executable to block this tool call, or start the real command and "
      "call work_task_await / programming_task_await.")))
  (let ((session (che-work--current-session)))
    (unless (or (and (fboundp 'che-approval-command-consent-p)
                     (che-approval-command-consent-p))
                (and (fboundp 'che-approval-dangerous-mode-p)
                     (che-approval-dangerous-mode-p session)))
      (when-let* ((refusal (che-work-task-refusal command)))
        (error "%s" (che-work--task-refusal-message refusal command)))))
  (che-work--ensure-directory)
  (let* ((session (che-work--current-session))
         (session-id (and session (che-session-id session)))
         (id (che-work--task-id))
         (task-directory (file-name-as-directory
                          (or directory default-directory)))
         (log-file (expand-file-name (concat id ".log") che-work-directory))
         (task (make-che-work-task
                :id id
                :session-id session-id
                :command command
                :directory task-directory
                :status 'queued
                :log-file log-file))
         (request
          (let ((process-environment (che-command-gate-environment)))
            (che-work--execution-request task))))
    (with-temp-file log-file)
    (puthash id task che-work--tasks)
    (che-work-save-tasks)
    (let ((runtime-task
           (che-task-create
            :id id :kind 'process :title command :session-id session-id
            :source 'work
            :resources (list (che-work--runtime-resource task-directory))
            :payload `((command . ,command) (directory . ,task-directory)))))
      (che-task-submit
       runtime-task
       (lambda (generic complete fail _attention)
         (che-work--run-process-task task generic complete fail request session))
       (lambda (generic reason)
         (che-work--cancel-process-task task generic reason))))
    (che-work-task-summary task)))

(defun che-work-task-summary (task)
  "Return a compact summary alist for TASK."
  `((id . ,(che-work-task-id task))
    (command . ,(che-work-task-command task))
    (status . ,(symbol-name (che-work-task-status task)))
    (exitCode . ,(or (che-work-task-exit-code task) :json-null))))

(defun che-work-task-list ()
  "Return summaries for known background tasks."
  (let (tasks)
    (maphash (lambda (_id task)
               (push (che-work-task-summary task) tasks))
             che-work--tasks)
    (nreverse tasks)))

(defun che-work-session-has-task-p (session)
  "Return non-nil when SESSION owns at least one background task."
  (let ((session-id (and session (che-session-id session)))
        found)
    (when session-id
      (maphash
       (lambda (_id task)
         (when (equal session-id (che-work-task-session-id task))
           (setq found t)))
       che-work--tasks))
    found))

(defun che-work--terminal-status-p (status)
  "Return non-nil when background task STATUS is terminal."
  (memq status '(succeeded failed cancelled interrupted)))

(defun che-work--delay-only-command-p (command)
  "Return non-nil when COMMAND is only a delay such as `sleep 30'.

A background `sleep' returns a task id immediately and never blocks the
Agent turn, so models that use it to wait for CI or another process only
busy-poll `task_output'.  Delays belong on the foreground shell tool;
waiting for a real background command belongs on the event-driven task
await operation."
  (let ((trimmed (string-trim (or command ""))))
    (string-match-p
     "\\`sleep[[:space:]]+[0-9]+\\(?:\\.[0-9]+\\)?[[:space:]]*\\'"
     trimmed)))

(defun che-work--output-end (file offset limit total)
  "Return a UTF-8 boundary in FILE after OFFSET and at least LIMIT bytes.

TOTAL is the file size.  Extending by at most three continuation bytes keeps
the returned `nextOffset' usable without splitting a multibyte character."
  (let* ((candidate (min total (+ offset limit)))
         (end candidate))
    (when (< end total)
      (with-temp-buffer
        (set-buffer-multibyte nil)
        (insert-file-contents-literally file nil end (min total (+ end 4)))
        (while (and (< end total)
                    (let ((byte (char-after (1+ (- end candidate)))))
                      (and byte (<= #x80 byte) (<= byte #xBF))))
          (setq end (1+ end)))))
    end))

(defun che-work--read-output-range (file offset limit)
  "Return bounded FILE output from byte OFFSET using LIMIT bytes."
  (let* ((total (if (file-exists-p file)
                    (file-attribute-size (file-attributes file))
                  0)))
    (when (> offset total)
      (error "Task output offset %d exceeds log size %d" offset total))
    (let ((end (che-work--output-end file offset limit total))
          (text ""))
      (when (< offset end)
        (with-temp-buffer
          (set-buffer-multibyte nil)
          (insert-file-contents-literally file nil offset end)
          (let* ((bytes (buffer-string))
                 (coding (or (detect-coding-string bytes t) 'utf-8-unix)))
            (setq text (decode-coding-string bytes coding t)))))
      (list :output text :next-offset end :total total))))

(defun che-work-task-output (id &optional offset max-bytes)
  "Return structured bounded output for task ID.

OFFSET is a byte offset previously returned as `nextOffset'.  MAX-BYTES
defaults to `che-work-task-output-max-bytes'.  This function never waits.
When called by a tool, ID must belong to the current session."
  (let* ((task (gethash id che-work--tasks))
         (session (che-work--current-session))
         (start (or offset 0))
         (limit (or max-bytes che-work-task-output-max-bytes)))
    (unless task
      (error "Task not found: %s" id))
    (unless (and (integerp start) (>= start 0))
      (error "Task output offset must be a non-negative integer"))
    (unless (and (integerp limit) (> limit 0))
      (error "Task output max bytes must be a positive integer"))
    (when (and session
               (not (equal (che-work-task-session-id task)
                           (che-session-id session))))
      (error "Task does not belong to the current session: %s" id))
    (let* ((status (che-work-task-status task))
           (range (che-work--read-output-range
                   (che-work-task-log-file task) start limit))
           (next (plist-get range :next-offset))
           (total (plist-get range :total)))
      (delq nil
            (list
             (cons 'id id)
             (cons 'status (symbol-name status))
             (cons 'terminal (if (che-work--terminal-status-p status)
                                 t :json-false))
             (cons 'exitCode (or (che-work-task-exit-code task) :json-null))
             (cons 'output (plist-get range :output))
             (cons 'offset start)
             (cons 'nextOffset next)
             (cons 'totalBytes total)
             (cons 'truncated (if (< next total) t :json-false))
             (cons 'startedAt (or (che-work-task-started-at task) :json-null))
             (cons 'endedAt (or (che-work-task-ended-at task) :json-null)))))))

(defun che-work--await-result (id offset max-bytes timer event)
  "Return task ID observation resumed by TIMER and committed EVENT."
  (append
   (che-work-task-output id offset max-bytes)
   `((awaitStatus . ,(if (eq (che-runtime-timer-reason timer)
                             'target-terminal)
                         "target-terminal"
                       "deadline"))
     (timerId . ,(che-runtime-timer-id timer))
     (timerEventId . ,(che-event-id event))
     (deadlineMs . ,(che-runtime-timer-deadline-ms timer)))))

(defun che-work-task-await-async (argv success error-callback)
  "Await a background task from ARGV without blocking the Emacs main loop.

ARGV is ID, relative TIMEOUT-MS, optional OFFSET and optional MAX-BYTES.
Return a cancellation handle for the durable waiter."
  (pcase-let ((`(,id ,timeout-ms ,offset ,max-bytes) argv))
    (let* ((context che-tool-caller-current-execution-context)
           (session (che-work--current-session))
           (session-id (and session (che-session-id session)))
           (owner-task-id (plist-get context :task-id))
           (owner-run-id (plist-get context :run-id))
           (run-revision (plist-get context :run-revision))
           (target (gethash id che-work--tasks)))
      (unless target
        (error "Task not found: %s" id))
      (unless (and owner-task-id owner-run-id (integerp run-revision))
        (error "task_await requires a tracked Agent task and run revision"))
      (unless (and (integerp timeout-ms) (> timeout-ms 0))
        (error "timeout_ms must be a positive integer"))
      (che-work-task-output id offset max-bytes)
      (if (che-work--terminal-status-p (che-work-task-status target))
          (progn
            (funcall success (che-work-task-output id offset max-bytes))
            nil)
        (let* ((deadline-ms (+ (che-timer--now-ms) timeout-ms))
               (owner (or (che-task-get owner-task-id)
                          (error "Owning Agent task not found: %s"
                                 owner-task-id)))
               (timer
                (che-timer-create-await
                 :session-id session-id
                 :owner-task-id owner-task-id
                 :owner-run-id owner-run-id
                 :run-revision run-revision
                 :target-task-id id
                 :deadline-ms deadline-ms
                 :success
                 (lambda (fired event)
                   (funcall success
                            (che-work--await-result
                             id offset max-bytes fired event)))
                 :error error-callback))
               (timer-id (che-runtime-timer-id timer))
               (revision (che-runtime-timer-revision timer)))
          (unless (eq (che-task-status owner) 'running)
            (che-timer-cancel timer-id revision 'owner-not-running)
            (error "Owning Agent task is not running: %s" owner-task-id))
          (che-task-transition
           owner 'waiting
           :checkpoint `((kind . "task-await")
                         (timerId . ,timer-id)
                         (targetTaskId . ,id)
                         (runId . ,owner-run-id)
                         (runRevision . ,run-revision)))
          (when (che-work--terminal-status-p (che-work-task-status target))
            (che-timer-notify-target id))
          (list :cancel
                (lambda ()
                  (che-timer-cancel timer-id nil 'run-canceled))))))))

(defun che-work-task-stop (id)
  "Stop task ID, scoped to the Session currently executing the work tool."
  (let ((task (gethash id che-work--tasks))
        (session (che-work--current-session)))
    (unless task
      (error "Task not found: %s" id))
    (when (and session
               (not (equal (che-session-id session)
                           (che-work-task-session-id task))))
      (error "Task does not belong to the current session: %s" id))
    (if (che-task-get id)
        (che-task-cancel id "stopped by user" session)
      (che-work--cancel-process-task task nil "stopped by user"))
    (che-work-task-summary task)))

(defun che-work--current-session ()
  "Return the session currently executing a work tool, if any."
  (and (boundp 'che-tool-caller-current-session)
       che-tool-caller-current-session))

(defun che-work-requirement-preempt
    (preemption-class rationale &optional risk-category evidence-id)
  "Propose a policy-checked preemption of the current Agent requirement.

PREEMPTION-CLASS is `critical-runtime' or `blocking-correction'.  The former
requires a current-task wire EVIDENCE-ID; the latter binds the conflict to the
current task.  RISK-CATEGORY is validated by the deterministic admission
policy, so this function cannot assign arbitrary urgency or disposition."
  (let* ((context che-tool-caller-current-execution-context)
         (session (che-work--current-session))
         (task-id (plist-get context :task-id))
         (class (and (stringp preemption-class)
                     (intern-soft preemption-class)))
         (risk (and (stringp risk-category) (intern-soft risk-category))))
    (unless (and session task-id)
      (error "Requirement preemption requires a tracked Agent task"))
    (let* ((pending
            (seq-filter
             (lambda (intake)
               (memq (che-requirement-intake-status intake)
                     che-requirement-pending-statuses))
             (che-requirement-for-task session task-id)))
           (intake (car (last pending))))
      (unless intake
        (error "Current Agent task has no pending requirement"))
      (let ((confirmed
             (che-requirement-confirm-preemption
              session
              (che-requirement-intake-id intake)
              (che-requirement-intake-revision intake)
              class rationale
              :risk-category risk
              :evidence-ids (and evidence-id (list evidence-id))
              :conflict-ids
              (and (eq class 'blocking-correction) (list task-id)))))
        `((intakeId . ,(che-requirement-intake-id confirmed))
          (revision . ,(che-requirement-intake-revision confirmed))
          (preemptionClass .
                           ,(symbol-name
                             (che-requirement-intake-preemption-class confirmed)))
          (riskCategory .
                        ,(symbol-name
                          (che-requirement-intake-risk-category confirmed)))
          (disposition .
                       ,(symbol-name
                         (che-requirement-intake-disposition confirmed))))))))

(defun che-work--normalize-json (value)
  "Normalize decoded JSON VALUE into list-backed data."
  (cond
   ((vectorp value)
    (mapcar #'che-work--normalize-json (append value nil)))
   ((consp value)
    (mapcar (lambda (entry)
              (if (consp entry)
                  (cons (car entry)
                        (che-work--normalize-json (cdr entry)))
                (che-work--normalize-json entry)))
            value))
   (t value)))

(defun che-work--state ()
  "Return the current session-local work state."
  (let ((session (che-work--current-session)))
    (if session
        (or (che-work--normalize-json
             (cdr (assoc 'work (che-session-metadata session))))
            '((plan . nil) (todos . nil) (goals . nil) (workflows . nil)))
      (or che-work--global-state
          '((plan . nil) (todos . nil) (goals . nil) (workflows . nil))))))

(defun che-work--set-state (state)
  "Persist STATE into the current session when available."
  (let ((session (che-work--current-session)))
    (if session
        (let ((metadata (assq-delete-all 'work
                                         (copy-tree
                                          (che-session-metadata session)))))
          (setf (che-session-metadata session)
                (cons (cons 'work state) metadata))
          (setf (che-session-updated-at session) (current-time))
          (when che-session-auto-save
            (che-session-save session)))
      (setq che-work--global-state state))
    state))

(defun che-work--state-get (state key)
  "Return KEY from work STATE."
  (cdr (assoc key state)))

(defun che-work--state-put (state key value)
  "Return STATE with KEY set to VALUE."
  (cons (cons key value) (assq-delete-all key (copy-tree state))))

(defun che-work-plan-enter (title)
  "Enter session-local plan mode with TITLE."
  (let* ((state (che-work--state))
         (plan `((status . "active")
                 (title . ,title)
                 (updatedAt . ,(che-work--timestamp)))))
    (che-work--set-state (che-work--state-put state 'plan plan))
    plan))

(defun che-work-plan-exit ()
  "Exit session-local plan mode."
  (let* ((state (che-work--state))
         (plan (or (che-work--state-get state 'plan) nil))
         (updated (append '((status . "completed"))
                          (assq-delete-all 'status (copy-tree plan)))))
    (che-work--set-state (che-work--state-put state 'plan updated))
    updated))

(defun che-work--record-add (collection title)
  "Add TITLE to COLLECTION in the current work state."
  (let* ((state (che-work--state))
         (records (che-work--state-get state collection))
         (record `((id . ,(che-session-new-message-id
                           (symbol-name collection)))
                   (title . ,title)
                   (status . "pending")
                   (createdAt . ,(che-work--timestamp)))))
    (che-work--set-state
     (che-work--state-put state collection (append records (list record))))
    record))

(defun che-work--record-update (collection id status)
  "Set STATUS on record ID in COLLECTION."
  (let* ((state (che-work--state))
         (records (che-work--state-get state collection))
         found)
    (setq records
          (mapcar (lambda (record)
                    (if (equal (cdr (assoc 'id record)) id)
                        (progn
                          (setq found t)
                          (cons (cons 'status status)
                                (assq-delete-all 'status (copy-tree record))))
                      record))
                  records))
    (unless found
      (error "Record not found: %s" id))
    (che-work--set-state (che-work--state-put state collection records))
    (cl-find id records :key (lambda (record) (cdr (assoc 'id record)))
             :test #'equal)))

(defun che-work-todo-add (title)
  "Add a session-local TODO with TITLE."
  (che-work--record-add 'todos title))

(defun che-work-todo-update (id status)
  "Update TODO ID to STATUS."
  (che-work--record-update 'todos id status))

(defun che-work-todo-list ()
  "List session-local TODO records."
  (che-work--state-get (che-work--state) 'todos))

(defun che-work-goal-list ()
  "List durable Goal records through the canonical Goal store."
  (when-let ((session (che-work--current-session)))
    (mapcar #'che-goal-to-alist (che-goal-list session))))

(defun che-work--json-get (object key)
  "Return KEY from decoded JSON OBJECT with string or symbol keys."
  (or (cdr (assoc key object))
      (and (symbolp key) (cdr (assoc (symbol-name key) object)))
      (and (stringp key) (cdr (assoc (intern key) object)))))

(defun che-work--alist-set (alist key value)
  "Return ALIST with KEY set to VALUE."
  (cons (cons key value) (assq-delete-all key (copy-tree alist))))

(defun che-work--workflow-find (id)
  "Return workflow ID from current work state."
  (cl-find id (che-work--state-get (che-work--state) 'workflows)
           :key (lambda (workflow) (che-work--json-get workflow 'id))
           :test #'equal))

(defun che-work--session-parent-task-id (session)
  "Return SESSION's live parent task id when it still exists."
  (when session
    (let* ((metadata (che-session-metadata session))
           (id (or (cdr (assoc 'activeTaskId metadata))
                   (cdr (assoc 'parentTaskId metadata)))))
      (when-let* ((task (and id (che-task-get id))))
        (and (eq (che-task-status task) 'running) id)))))

(defun che-work--workflow-task-status (workflow)
  "Return canonical task status for WORKFLOW."
  (che-work--runtime-task-status
   (or (che-work--json-get workflow 'status) "paused")))

(defun che-work--workflow-task-checkpoint (workflow)
  "Return a bounded durable checkpoint for WORKFLOW."
  (let ((status (che-work--json-get workflow 'status))
        (index (or (che-work--json-get workflow 'stepIndex) 0)))
    (cond
     ((equal status "awaiting-approval")
      (let ((step (nth index (che-work--json-get workflow 'steps))))
        `((stepIndex . ,index)
          (kind . "approval")
          (message . ,(che-work--json-get step 'message)))))
     ((equal status "paused")
      `((stepIndex . ,index)
        (error . ,(che-work--json-get workflow 'error)))))))

(defun che-work--cancel-workflow-task (session id reason)
  "Cancel workflow ID in SESSION because its runtime task was cancelled."
  (unless che-work--syncing-workflow-task
    (let ((che-tool-caller-current-session session)
          (che-work--syncing-workflow-task t))
      (when-let* ((workflow (che-work--workflow-find id)))
        (unless (member (che-work--json-get workflow 'status)
                        '("completed" "cancelled"))
          (setq workflow
                (che-work--alist-set
                 (che-work--alist-set workflow 'status "cancelled")
                 'error reason))
          (che-work--workflow-store workflow))))))

(defun che-work--sync-workflow-task (workflow)
  "Mirror WORKFLOW into the durable runtime task registry."
  (unless che-work--syncing-workflow-task
    (let* ((che-work--syncing-workflow-task t)
           (session (che-work--current-session))
           (id (che-work--json-get workflow 'id))
           (status (che-work--workflow-task-status workflow))
           (task (che-task-get id))
           (cancel-function
            (lambda (_task reason)
              (che-work--cancel-workflow-task session id reason))))
      (unless task
        (setq task
              (che-task-adopt
               :id id
               :parent-id (che-work--session-parent-task-id session)
               :kind 'workflow
               :title (che-work--json-get workflow 'name)
               :status (if (eq status 'running) 'queued status)
               :session-id (and session (che-session-id session))
               :source 'work
               :payload
               `((stepCount . ,(length
                                (che-work--json-get workflow 'steps))))
               :metadata '((adapter . "session-workflow"))
               :child-policy 'cancel
               :cancel-function cancel-function)))
      (setf (che-task-title task) (che-work--json-get workflow 'name)
            (che-task-session-id task)
            (and session (che-session-id session))
            (che-task-payload task)
            `((stepIndex . ,(or (che-work--json-get workflow 'stepIndex) 0))
              (stepCount . ,(length
                             (che-work--json-get workflow 'steps))))
            (che-task-metadata task) '((adapter . "session-workflow"))
            (che-task-cancel-function task) cancel-function)
      (che-task-transition
       task status
       :result (che-work--json-get workflow 'results)
       :error (che-work--json-get workflow 'error)
       :checkpoint (che-work--workflow-task-checkpoint workflow)))))

(defun che-work--workflow-store (workflow)
  "Persist WORKFLOW and return it."
  (let* ((state (che-work--state))
         (id (che-work--json-get workflow 'id))
         (found nil)
         (workflows
          (mapcar
           (lambda (entry)
             (if (equal (che-work--json-get entry 'id) id)
                 (progn (setq found t) workflow)
               entry))
           (che-work--state-get state 'workflows))))
    (unless found
      (setq workflows (append workflows (list workflow))))
    (che-work--set-state
     (che-work--state-put state 'workflows workflows))
    (che-work--sync-workflow-task workflow)
    workflow))

(defun che-work--workflow-valid-step-p (step)
  "Return non-nil when STEP has a supported declarative shape."
  (let ((kind (che-work--json-get step 'kind)))
    (cond
     ((equal kind "tool")
      (let ((name (che-work--json-get step 'name))
            (arguments (che-work--json-get step 'arguments)))
        (and (stringp name)
             (not (string-empty-p name))
             (not (member name '("work_workflow_start"
                                 "work_workflow_resume"
                                 "work_workflow_cancel")))
             (or (null arguments) (listp arguments)))))
     ((equal kind "approval")
      (stringp (che-work--json-get step 'message)))
     (t nil))))

(defun che-work--workflow-validate-steps (steps)
  "Validate declarative workflow STEPS or signal an error."
  (unless (listp steps)
    (error "Workflow steps must be a JSON array"))
  (when (> (length steps) che-work-workflow-max-steps)
    (error "Workflow exceeds the %d step limit"
           che-work-workflow-max-steps))
  (cl-loop for step in steps
           for index from 0
           unless (che-work--workflow-valid-step-p step)
           do (error "Invalid workflow step %d" index))
  steps)

(defun che-work--workflow-result (workflow index)
  "Return result at INDEX from WORKFLOW."
  (cl-find index (che-work--json-get workflow 'results)
           :key (lambda (result)
                  (che-work--json-get result 'stepIndex))
           :test #'equal))

(defun che-work--workflow-condition-p (workflow condition)
  "Return non-nil when WORKFLOW satisfies declarative CONDITION.
CONDITION may compare a prior step's status or result text.  Supported
keys are `step', `status', `equals', `notEquals', and `contains'."
  (if (null condition)
      t
    (let* ((step-index (che-work--json-get condition 'step))
           (prior (and (integerp step-index)
                       (che-work--workflow-result workflow step-index)))
           (actual-status (and prior
                               (che-work--json-get prior 'status)))
           (actual-result (and prior
                               (che-work--json-get prior 'result)))
           (status (che-work--json-get condition 'status))
           (equals (che-work--json-get condition 'equals))
           (not-equals (che-work--json-get condition 'notEquals))
           (contains (che-work--json-get condition 'contains)))
      (and prior
           (or (null status) (equal actual-status status))
           (or (null equals) (equal actual-result equals))
           (or (null not-equals) (not (equal actual-result not-equals)))
           (or (null contains)
               (and (stringp actual-result)
                    (string-match-p (regexp-quote contains)
                                    actual-result)))))))

(defun che-work--workflow-string-arguments (arguments)
  "Return ARGUMENTS with top-level keys converted to strings."
  (mapcar (lambda (entry)
            (cons (if (symbolp (car entry))
                      (symbol-name (car entry))
                    (car entry))
                  (cdr entry)))
          arguments))

(defun che-work--workflow-record-result
    (workflow index status &optional result error)
  "Record INDEX STATUS and optional RESULT or ERROR in WORKFLOW."
  (let* ((record `((stepIndex . ,index)
                   (status . ,status)
                   (result . ,result)
                   (error . ,error)
                   (completedAt . ,(che-work--timestamp))))
         (results (che-work--json-get workflow 'results)))
    (che-work--alist-set
     workflow 'results
     (append
      (cl-remove index results
                 :key (lambda (entry)
                        (che-work--json-get entry 'stepIndex))
                 :test #'equal)
      (list record)))))

(defun che-work--workflow-tool-error-result-p (result)
  "Return non-nil when RESULT is the tool caller's error envelope."
  (and (stringp result)
       (or (string-prefix-p "Error:" result)
           (string-prefix-p "Error executing tool " result)
           (string-prefix-p "Approval denied for tool " result))))

(defun che-work--workflow-finish-step (id index status result error)
  "Finish workflow ID step INDEX and continue when successful."
  (when-let ((workflow (che-work--workflow-find id)))
    (when (and (equal (che-work--json-get workflow 'status) "running")
               (= (or (che-work--json-get workflow 'stepIndex) -1)
                  index))
      (setq workflow
            (che-work--workflow-record-result workflow index status
                                               result error))
      (if error
          (setq workflow
                (che-work--alist-set
                 (che-work--alist-set workflow 'status "paused")
                 'error error))
        (setq workflow
              (che-work--alist-set
               (che-work--alist-set workflow 'stepIndex (1+ index))
               'error nil)))
      (che-work--workflow-store workflow)
      (unless error
        (che-work--workflow-drive id)))))

(defun che-work--workflow-drive (id)
  "Run workflow ID from its persisted step index."
  (let ((workflow (che-work--workflow-find id)))
    (unless workflow
      (error "Workflow not found: %s" id))
    (when (equal (che-work--json-get workflow 'status) "running")
      (let* ((index (or (che-work--json-get workflow 'stepIndex) 0))
             (steps (che-work--json-get workflow 'steps))
             (step (nth index steps)))
        (if (null step)
            (progn
              (setq workflow
                    (che-work--alist-set
                     (che-work--alist-set workflow 'status "completed")
                     'completedAt (che-work--timestamp)))
              (che-work--workflow-store workflow))
          (let ((condition (che-work--json-get step 'when))
                (kind (che-work--json-get step 'kind)))
            (cond
             ((not (che-work--workflow-condition-p workflow condition))
              (setq workflow
                    (che-work--workflow-record-result
                     workflow index "skipped" nil nil))
              (setq workflow
                    (che-work--alist-set workflow 'stepIndex (1+ index)))
              (che-work--workflow-store workflow)
              (che-work--workflow-drive id))
             ((equal kind "approval")
              (setq workflow
                    (che-work--alist-set workflow 'status
                                         "awaiting-approval"))
              (che-work--workflow-store workflow))
             (t
              (let* ((session (che-work--current-session))
                     (name (che-work--json-get step 'name))
                     (arguments
                      (che-work--workflow-string-arguments
                       (or (che-work--json-get step 'arguments) nil)))
                     (call (list :id (format "%s:%d" id index)
                                 :name name
                                 :arguments arguments)))
                (che-tool-caller-execute-async
                 call session nil
                 (lambda (result)
                   (let ((che-tool-caller-current-session session))
                     (if (che-work--workflow-tool-error-result-p result)
                         (che-work--workflow-finish-step
                          id index "failed" nil result)
                       (che-work--workflow-finish-step
                        id index "succeeded" result nil))))
                 (lambda (message)
                   (let ((che-tool-caller-current-session session))
                     (che-work--workflow-finish-step
                      id index "failed" nil message)))))))))))
    (che-work--workflow-find id)))

(defun che-work-workflow-start (name steps-json)
  "Create and start resumable declarative workflow NAME from STEPS-JSON."
  (let* ((json-array-type 'list)
         (json-object-type 'alist)
         (json-key-type 'symbol)
         (steps (che-work--workflow-validate-steps
                 (json-read-from-string steps-json)))
         (workflow `((id . ,(che-session-new-message-id "workflow"))
                     (name . ,name)
                     (status . "running")
                     (stepIndex . 0)
                     (steps . ,steps)
                     (results . nil)
                     (createdAt . ,(che-work--timestamp))
                     (updatedAt . ,(che-work--timestamp)))))
    (che-work--workflow-store workflow)
    (che-work--workflow-drive (che-work--json-get workflow 'id))))

(defun che-work-workflow-resume (id &optional decision)
  "Resume workflow ID, optionally applying checkpoint DECISION.
DECISION is `approve' or `reject' when the workflow awaits approval."
  (let ((workflow (che-work--workflow-find id)))
    (unless workflow
      (error "Workflow not found: %s" id))
    (let ((status (che-work--json-get workflow 'status))
          (index (or (che-work--json-get workflow 'stepIndex) 0)))
      (cond
       ((member status '("completed" "cancelled"))
        (error "Workflow is already %s" status))
       ((equal status "awaiting-approval")
        (unless (member decision '("approve" "reject"))
          (error "Workflow requires an approve or reject decision"))
        (if (equal decision "reject")
            (progn
              (setq workflow
                    (che-work--workflow-record-result
                     workflow index "rejected" nil "Checkpoint rejected"))
              (setq workflow
                    (che-work--alist-set workflow 'status "cancelled"))
              (che-work--workflow-store workflow))
          (setq workflow
                (che-work--workflow-record-result
                 workflow index "approved" "approved" nil))
          (setq workflow
                (che-work--alist-set
                 (che-work--alist-set workflow 'stepIndex (1+ index))
                 'status "running"))
          (che-work--workflow-store workflow)
          (che-work--workflow-drive id)))
       (t
        (setq workflow
              (che-work--alist-set
               (che-work--alist-set workflow 'status "running")
               'error nil))
        (che-work--workflow-store workflow)
        (che-work--workflow-drive id))))))

(defun che-work-workflow-cancel (id)
  "Cancel workflow ID."
  (let* ((state (che-work--state))
         (workflows (che-work--state-get state 'workflows))
         found)
    (setq workflows
          (mapcar (lambda (workflow)
                    (if (equal (che-work--json-get workflow 'id) id)
                        (progn
                          (setq found t)
                          (if (equal (che-work--json-get workflow 'status)
                                     "completed")
                              (error "Completed workflow cannot be cancelled")
                            (che-work--alist-set workflow 'status
                                                  "cancelled")))
                      workflow))
                  workflows))
    (unless found
      (error "Workflow not found: %s" id))
    (let ((workflow
           (cl-find id workflows
                    :key (lambda (entry)
                           (che-work--json-get entry 'id))
                    :test #'equal)))
      (che-work--set-state
       (che-work--state-put state 'workflows workflows))
      (che-work--sync-workflow-task workflow)
      workflow)))

(defun che-work-workflow-list ()
  "List session-local workflow records."
  (let ((workflows (che-work--state-get (che-work--state) 'workflows)))
    (mapc #'che-work--sync-workflow-task workflows)
    workflows))

(defun che-work--register-tool
    (id name description parameters fn effects &optional async-fn)
  "Register a work orchestration tool."
  (che-tool-forge-register
   (make-che-forged-tool
    :id id
    :name name
    :description description
    :language 'elisp
    :parameters parameters
    :owner 'work
    :sensitivity 'project
    :effects effects
    :compiled-function fn
    :async-function async-fn
    :is-active t
    :usage-count 0)))

(defun che-work-register-tools ()
  "Register work orchestration tools."
  (che-work--register-tool
   'programming_requirement_preempt "Programming Requirement Preempt"
   (concat
    "Propose stopping the current Agent task at its next safe boundary. "
    "Use blocking-correction only when the current design, target, repository "
    "or acceptance condition is invalid; risk_category must be design, target, "
    "repository or acceptance-condition. Use critical-runtime only for a "
    "security, privacy, irreversible-data-loss, destructive-write, "
    "credential-exposure or broken-running-system risk and provide the exact "
    "current-task Evidence ID that proves a runtime failure. Wording, urgency, "
    "repetition and emotion never justify this tool.")
   '((:name "preemption_class" :type "string" :required t
      :enum ("critical-runtime" "blocking-correction"))
     (:name "rationale" :type "string" :required t)
     (:name "risk_category" :type "string" :required t
      :enum ("security" "privacy" "irreversible-data-loss"
             "destructive-write" "credential-exposure"
             "broken-running-system" "design" "target" "repository"
             "acceptance-condition"))
     (:name "evidence_id" :type "string" :required nil))
   #'che-work-requirement-preempt '(write))
  (che-work--register-tool
   'work_task_start "Work Task Start"
   ;; Generated, so that adding a program to the variable changes what the
   ;; model is told.  Written out, the two drift and the description wins,
   ;; because the description is the only one the model reads.
   (concat "Start a cancellable background shell task. "
           "Chaining with && || ; and | is accepted and every command in "
           "the chain is checked. Redirection, background jobs and command "
           "substitution are not accepted. Delay-only commands such as "
           "`sleep 30` are refused: they return immediately and do not wait. "
           "Use process_run for an intentional delay, or work_task_await "
           "for a real background command. "
           (che-command-gate-describe che-work-task-allowed-commands))
   '((:name "command" :type "string" :required t)
     (:name "directory" :type "string" :required nil))
   #'che-work-task-start
   '(write outbound))
  (che-work--register-tool
   'work_task_list "Work Task List"
   "List known background tasks."
   nil #'che-work-task-list '(read))
  (che-work--register-tool
   'work_task_output "Work Task Output"
   (concat "Read structured status and bounded output from a background task. "
           "An empty output string does not mean the task is running; inspect "
           "terminal and status. Continue from nextOffset when truncated. "
           "This operation is immediate and never waits. Use work_task_await "
           "to suspend only this Agent continuation without busy-polling.")
   '((:name "id" :type "string" :required t)
     (:name "offset" :type "integer" :required nil)
     (:name "max_bytes" :type "integer" :required nil))
   #'che-work-task-output '(read))
  (che-work--register-tool
   'work_task_await "Work Task Await"
   (concat "Suspend this Agent task until a background task becomes terminal "
           "or the absolute deadline is reached. The Emacs main loop, other "
           "sessions and process sentinels remain responsive; no model request "
           "is sent while waiting. Returns one resumed task observation.")
   '((:name "id" :type "string" :required t)
     (:name "timeout_ms" :type "integer" :required t
      :description "Maximum wait duration in milliseconds.")
     (:name "offset" :type "integer" :required nil)
     (:name "max_bytes" :type "integer" :required nil))
   #'ignore '(read) #'che-work-task-await-async)
  (che-work--register-tool
   'work_task_stop "Work Task Stop"
   "Stop a running background task."
   '((:name "id" :type "string" :required t))
   #'che-work-task-stop '(write))
  (che-work--register-tool
   'work_plan_enter "Work Plan Enter"
   "Enter session-local planning state."
   '((:name "title" :type "string" :required t))
   #'che-work-plan-enter '(write))
  (che-work--register-tool
   'work_plan_exit "Work Plan Exit"
   "Exit session-local planning state."
   nil #'che-work-plan-exit '(write))
  (che-work--register-tool
   'work_todo_add "Work Todo Add"
   "Add a session-local TODO record."
   '((:name "title" :type "string" :required t))
   #'che-work-todo-add '(write))
  (che-work--register-tool
   'work_todo_update "Work Todo Update"
   "Update a session-local TODO status."
   '((:name "id" :type "string" :required t)
     (:name "status" :type "string" :required t))
   #'che-work-todo-update '(write))
  (che-work--register-tool
   'work_todo_list "Work Todo List"
   "List session-local TODO records."
   nil #'che-work-todo-list '(read))
  (che-work--register-tool
   'work_goal_list "Work Goal List"
   "List session-local goal records."
   nil #'che-work-goal-list '(read))
  (che-work--register-tool
   'work_workflow_start "Work Workflow Start"
   "Start an ordered declarative workflow of tool and approval steps."
   '((:name "name" :type "string" :required t)
     (:name "steps_json" :type "string" :required t))
   #'che-work-workflow-start '(write))
  (che-work--register-tool
   'work_workflow_resume "Work Workflow Resume"
   "Resume a paused workflow or decide its approval checkpoint."
   '((:name "id" :type "string" :required t)
     (:name "decision" :type "string" :required nil
      :enum ("approve" "reject")))
   #'che-work-workflow-resume '(write))
  (che-work--register-tool
   'work_workflow_cancel "Work Workflow Cancel"
   "Cancel a declarative workflow record."
   '((:name "id" :type "string" :required t))
   #'che-work-workflow-cancel '(write))
  (che-work--register-tool
   'work_workflow_list "Work Workflow List"
   "List session-local workflow records."
   nil #'che-work-workflow-list '(read)))

(provide 'che-work)
;;; che-work.el ends here
