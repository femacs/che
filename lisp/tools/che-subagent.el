;;; che-subagent.el --- Sub-agent backends for che -*- lexical-binding: t -*-

;; Copyright (C) 2026 che contributors

;; Author: che contributors
;; Keywords: chat, agents

;; This file is not part of GNU Emacs.

;;; Commentary:

;; In-process and external subprocess-agent backends.  Parent sessions
;; receive summarized records rather than child transcripts.

;;; Code:

(require 'cl-lib)
(require 'json)
(require 'subr-x)
(require 'che-event)
(require 'che-execution)
(require 'che-session)
(require 'che-files)
(require 'che-task)
(require 'che-agent)
(require 'che-tool-forge)

(defgroup che-subagent nil
  "Sub-agent execution for che."
  :group 'chat)

(defcustom che-subagent-max-depth 2
  "Maximum nested sub-agent depth."
  :type 'integer
  :group 'chat)

(defcustom che-subagent-default-budget 10
  "Default step budget for sub-agent records."
  :type 'integer
  :group 'chat)

(defcustom che-subagent-directory
  (expand-file-name "~/.che/subagents/")
  "Directory for external sub-agent protocol logs."
  :type 'directory
  :group 'che-subagent)

(cl-defstruct che-subagent
  id
  kind
  name
  status
  depth
  budget
  parent-session
  child-session
  summary
  log-file
  process
  run
  events
  started-at
  ended-at)

(defvar che-subagent--registry (make-hash-table :test 'equal)
  "Known sub-agents keyed by id.")

(defvar che-tool-caller-current-session)

(defun che-subagent--id ()
  "Return a fresh sub-agent id."
  (che-session-new-message-id "subagent"))

(defun che-subagent--max-depth (&optional session)
  "Return the effective nested-agent depth limit for SESSION."
  (let ((profile-limit
         (and session
              (plist-get (che-session-tool-config session)
                         :subagent-max-depth))))
    (if (and (integerp profile-limit) (> profile-limit 0))
        (min che-subagent-max-depth profile-limit)
      che-subagent-max-depth)))

(defun che-subagent--ensure-depth (depth &optional session)
  "Signal when DEPTH exceeds the effective limit for SESSION."
  (let ((limit (che-subagent--max-depth session)))
    (when (> depth limit)
      (error "Sub-agent depth limit exceeded: %s > %s" depth limit))))

(defun che-subagent--timestamp ()
  "Return a stable timestamp string."
  (format-time-string "%Y-%m-%dT%H:%M:%S" (current-time)))

(defun che-subagent--event-payload (subagent)
  "Return bounded lifecycle facts for SUBAGENT."
  (delq nil
        (list
         (cons 'name (che-subagent-name subagent))
         (cons 'kind (format "%s" (che-subagent-kind subagent)))
         (cons 'status (format "%s" (che-subagent-status subagent)))
         (cons 'depth (che-subagent-depth subagent))
         (cons 'budget (che-subagent-budget subagent))
         (when-let* ((child (che-subagent-child-session subagent)))
           (cons 'child_session_id (che-session-id child)))
         (when (stringp (che-subagent-summary subagent))
           (cons 'summary_chars
                 (length (che-subagent-summary subagent)))))))

(defun che-subagent--emit-event (type subagent)
  "Publish lifecycle TYPE for SUBAGENT."
  (let ((parent (che-subagent-parent-session subagent)))
    (che-event-emit
     type
     :session-id (and parent (che-session-id parent))
     :task-id (che-subagent-id subagent)
     :source 'subagent
     :subject subagent
     :payload (che-subagent--event-payload subagent))))

(defun che-subagent--parent-task-id (session)
  "Return the live task that owns SESSION, when known."
  (when session
    (let* ((metadata (che-session-metadata session))
           (id (or (cdr (assoc 'activeTaskId metadata))
                   (cdr (assoc 'parentTaskId metadata)))))
      (when-let* ((task (and id (che-task-get id))))
        (and (eq (che-task-status task) 'running) id)))))

(defun che-subagent--task-status (status)
  "Return canonical task status for sub-agent STATUS."
  (pcase status
    ('completed 'completed)
    ('stopped 'partial)
    ((or 'failed 'error) 'failed)
    ('cancelled 'cancelled)
    ('interrupted 'partial)
    (_ 'running)))

(defun che-subagent--register-runtime-task (subagent)
  "Register SUBAGENT as a running durable runtime task."
  (let* ((parent (che-subagent-parent-session subagent))
         (child (che-subagent-child-session subagent))
         (task
          (che-task-adopt
           :id (che-subagent-id subagent)
           :parent-id (che-subagent--parent-task-id parent)
           :kind 'subagent
           :title (che-subagent-name subagent)
           :status 'queued
           :session-id (and parent (che-session-id parent))
           :source 'subagent
           :payload
           `((kind . ,(symbol-name (che-subagent-kind subagent)))
             (depth . ,(che-subagent-depth subagent))
             (budget . ,(che-subagent-budget subagent))
             (childSessionId . ,(and child (che-session-id child))))
           :metadata '((adapter . "subagent"))
           :child-policy 'cancel
           :cancel-function
           (lambda (_task reason)
             (che-subagent--cancel-live subagent reason)))))
    (che-task-transition task 'running :session parent)
    task))

(defun che-subagent--sync-runtime-task (subagent)
  "Synchronize SUBAGENT's terminal outcome to its runtime task."
  (when-let* ((task (che-task-get (che-subagent-id subagent))))
    (let ((status (che-subagent--task-status
                   (che-subagent-status subagent))))
      (che-task-transition
       task status :session (che-subagent-parent-session subagent)
       :result (and (eq status 'completed)
                    (che-subagent-summary subagent))
       :error (and (eq status 'failed)
                   (che-subagent-summary subagent))))))

(defun che-subagent--terminal-p (subagent)
  "Return non-nil when SUBAGENT already finished."
  (memq (che-subagent-status subagent)
        '(completed stopped failed error cancelled interrupted)))

(defun che-subagent--finish (subagent status &optional summary)
  "Finish SUBAGENT once with STATUS and optional SUMMARY."
  (unless (che-subagent--terminal-p subagent)
    (setf (che-subagent-status subagent) status
          (che-subagent-summary subagent) summary
          (che-subagent-ended-at subagent) (che-subagent--timestamp))
    (che-subagent--sync-runtime-task subagent)
    (che-subagent--emit-event 'subagent-ended subagent))
  subagent)

(defun che-subagent--cancel-live (subagent reason)
  "Cancel SUBAGENT's live adapter with REASON."
  (unless (che-subagent--terminal-p subagent)
    (cond
     ((and (che-subagent-run subagent)
           (che-agent-active-p (che-subagent-run subagent)))
      (che-agent-cancel (che-subagent-run subagent)))
     ((and (che-subagent-process subagent)
           (process-live-p (che-subagent-process subagent)))
      (let ((process (che-subagent-process subagent)))
        (if-let* ((record (che-execution-record-for-native process)))
            (che-execution-cancel record reason)
          (delete-process process)))
      (che-subagent--finish subagent 'cancelled reason))
     (t
      (che-subagent--finish subagent 'cancelled reason))))
  subagent)

(defun che-subagent--session-depth (session)
  "Return nesting depth recorded on SESSION."
  (or (and session
           (cdr (assoc 'subagentDepth
                       (che-session-metadata session))))
      0))

(defun che-subagent--child-session
    (name messages parent depth &optional parent-task-id)
  "Create isolated child session NAME with MESSAGES.

The child inherits the parent's approval mode and nothing else about
permission.  Session-scoped authorizations stay behind: those are one person's
decisions about the commands they were shown, not a licence handed to a
sub-agent that will run commands nobody sees."
  (make-che-session
   :id (che-session-new-message-id "child-session")
   :name name
   :created-at (current-time)
   :updated-at (current-time)
   :model-id (or (and parent (che-session-model-id parent)) 'kimi)
   :model-name (and parent (che-session-model-name parent))
   :messages messages
   :tool-config (copy-tree (and parent
                                (che-session-tool-config parent)))
   :approval-mode (or (and parent (che-session-approval-mode parent))
                      'inherit)
   :metadata (delq nil
                   `((subagentDepth . ,depth)
                     ,(when parent-task-id
                        (cons 'parentTaskId parent-task-id))))
   :parent-session-id (and parent (che-session-id parent))))

(defun che-subagent-start-in-process (name messages runner
                                            &optional parent-session depth budget)
  "Start an in-process sub-agent NAME with MESSAGES and RUNNER.
RUNNER is a function called with the child session and must return a
summary string or alist.  This helper provides isolated child-session
  state without dumping child transcripts into the parent."
  (let ((depth (or depth 0)))
    (che-subagent--ensure-depth depth parent-session)
    (let* ((id (che-subagent--id))
           (child-session
            (che-subagent--child-session
             name messages parent-session depth id))
           (subagent (make-che-subagent
                      :id id
                      :kind 'in-process
                      :name name
                      :status 'running
                      :depth depth
                      :budget (or budget che-subagent-default-budget)
                      :parent-session parent-session
                      :child-session child-session
                      :started-at (che-subagent--timestamp))))
      (puthash (che-subagent-id subagent) subagent che-subagent--registry)
      (che-subagent--register-runtime-task subagent)
      (che-subagent--emit-event 'subagent-started subagent)
      (condition-case err
          (let ((summary (funcall runner child-session)))
            (che-subagent--finish subagent 'completed summary)
            subagent)
        (error
         (che-subagent--finish
          subagent 'failed (error-message-string err))
         subagent)))))

(defun che-subagent-start-agent
    (name prompt parent-session success error-callback &optional budget options)
  "Start nested agent NAME for PROMPT and report through callbacks.

OPTIONS may declare `:profile', `:provider', `:model', `:project-root' and
`:base-revision'.  PROVIDER names the adapter and MODEL is its concrete remote
model id.  A project root creates a session-owned worktree before the agent
starts."
  (let* ((depth (1+ (che-subagent--session-depth parent-session)))
         (_ (che-subagent--ensure-depth depth parent-session))
         (id (che-subagent--id))
         (profile (plist-get options :profile))
         (directory (or (plist-get options :working-directory)
                        (and parent-session
                             (che-session-working-directory parent-session))))
         (_directory-validation
          (when directory
            (setq directory (che-files--safe-path-p directory))
            (unless (file-directory-p directory)
              (error "Sub-agent working_directory must be an existing directory"))))
         (parent-provider (and parent-session
                               (che-session-model-id parent-session)))
         (provider (or (plist-get options :provider)
                       parent-provider
                       'kimi))
         (model (or (plist-get options :model)
                    (and (eq provider parent-provider)
                         parent-session
                         (che-session-model-name parent-session))
                    (plist-get (che-llm-get-provider-config provider)
                               :model)))
         (message
          (make-che-message
           :id (che-session-new-message-id "subagent-user")
           :role :user
           :content prompt
           :timestamp (current-time)))
         (child-session
          (che-subagent--child-session
           name (list message) parent-session depth id))
         (_directory
          (when directory (che-session-set-working-directory child-session directory)))
         (_identity
          (setf (che-session-model-id child-session) provider
                (che-session-model-name child-session) model))
         (_profile
          (when profile
            (che-session-set-tool-config child-session
                                          (list :profile profile))))
         (workspace
          (when-let* ((root (plist-get options :project-root)))
            (require 'che-workspace)
            (che-workspace-enable-worktree
             child-session root
             :revision (plist-get options :base-revision))))
         (subagent
          (make-che-subagent
           :id id
           :kind 'in-process
           :name name
           :status 'running
           :depth depth
           :budget (or budget che-subagent-default-budget)
           :parent-session parent-session
           :child-session child-session
           :started-at (che-subagent--timestamp)))
         run)
    (puthash (che-subagent-id subagent) subagent che-subagent--registry)
    (che-subagent--register-runtime-task subagent)
    (che-subagent--emit-event 'subagent-started subagent)
    (che-session-save child-session)
    (condition-case err
        (setq
         run
         (che-agent-start
          (list
           :provider provider
           :model model
           :messages (list message)
           :session child-session
           :profile profile
       :project-root (che-session-working-directory child-session)
       :transport 'stream
       :max-steps (che-subagent-budget subagent)
       :on-event
       (lambda (event)
         (push (list :type (plist-get event :type)
                     :step (plist-get event :step))
               (che-subagent-events subagent))
         (when (eq (plist-get event :type) 'message-appended)
           (che-session-add-message child-session
                                     (plist-get event :message)))
         (when (eq (plist-get event :type) 'agent-end)
           (let ((status (plist-get event :status))
                 (content (or (plist-get event :content) "")))
             (che-subagent--finish subagent status content)
             (if (memq status '(completed stopped))
                 (funcall success
                          `((id . ,(che-subagent-id subagent))
                            (status . ,(symbol-name status))
                            (summary . ,content)))
               (funcall error-callback
                        (if (string-empty-p content)
                            (format "Sub-agent %s" status)
                          content)))))))))
      (error
       (let ((message (error-message-string err)))
         (che-subagent--finish subagent 'failed message)
         (funcall error-callback message))))
    (setf (che-subagent-run subagent) run)
    (list :subagent subagent
          :child-session child-session
          :workspace workspace
          :cancel
          (lambda ()
            (when (and run (che-agent-active-p run))
              (che-agent-cancel run))))))

(defun che-subagent-start-external (name command input-jsonl log-file
                                          &optional depth budget parent-session id)
  "Start external subprocess-agent NAME using COMMAND.
INPUT-JSONL is written to the subprocess stdin when non-nil.  Output is
captured in LOG-FILE."
  (let ((depth (or depth 0)))
    (che-subagent--ensure-depth depth parent-session)
    (make-directory (file-name-directory log-file) t)
    (let* ((subagent (make-che-subagent
                      :id (or id (che-subagent--id))
                      :kind 'external
                      :name name
                      :status 'running
                      :depth depth
                      :budget (or budget che-subagent-default-budget)
                      :parent-session parent-session
                      :log-file log-file
                      :started-at (che-subagent--timestamp)))
           proc)
      (puthash (che-subagent-id subagent) subagent che-subagent--registry)
      (che-subagent--register-runtime-task subagent)
      (che-subagent--emit-event 'subagent-started subagent)
      (with-temp-file log-file)
      (condition-case err
          (progn
            (let ((record
                   (che-execution-start
                    (che-execution-request-from-context
                     command
                     :session-id (and parent-session
                                      (che-session-id parent-session))
                     :task-id (che-subagent-id subagent)
                     :parent-id (che-subagent--parent-task-id parent-session)
                     :idempotency 'non-idempotent
                     :metadata '((kind . "external-subagent")))
                    :name (concat "che-subagent-"
                                  (che-subagent-id subagent))
                    :buffer nil
                    :connection-type 'pipe
                    :noquery t
                    :filter (lambda (_proc chunk)
                              (write-region chunk nil log-file 'append 'silent))
                    :sentinel (lambda (process _event)
                                (unless (process-live-p process)
                                  (che-subagent--finish
                                   subagent
                                   (if (zerop (process-exit-status process))
                                       'completed
                                     'failed)
                                   (che-subagent--external-summary
                                    log-file)))))))
              (setq proc (che-execution-native-handle record)))
            (setf (che-subagent-process subagent) proc)
            (when input-jsonl
              (process-send-string proc input-jsonl))
            (process-send-eof proc)
            subagent)
        (error
         (che-subagent--finish
          subagent 'failed (error-message-string err))
         (signal (car err) (cdr err)))))))

(defun che-subagent--external-summary (log-file)
  "Return summary from the last valid JSONL record in LOG-FILE."
  (when (file-exists-p log-file)
    (with-temp-buffer
      (insert-file-contents log-file)
      (let ((lines (reverse
                    (split-string (buffer-string) "\n" t)))
            summary)
        (while (and lines (null summary))
          (let ((line (pop lines)))
            (condition-case nil
                (let* ((json-object-type 'alist)
                       (record (json-read-from-string line)))
                (setq summary
                      (or (cdr (assoc 'summary record))
                          (cdr (assoc 'content record)))))
              (error nil))))
        (or summary (string-trim (buffer-string)))))))

(defun che-subagent-start-external-tool
    (name command-json prompt &optional budget)
  "Start external NAME from COMMAND-JSON with JSONL PROMPT."
  (let* ((json-array-type 'list)
         (command (json-read-from-string command-json)))
    (unless (and (listp command)
                 command
                 (cl-every #'stringp command))
      (error "External sub-agent command must be a JSON string array"))
    (make-directory che-subagent-directory t)
    (let* ((id (che-subagent--id))
           (log-file (expand-file-name (concat id ".jsonl")
                                       che-subagent-directory))
           (input (concat
                   (json-encode
                    `((type . "request")
                      (prompt . ,prompt)
                      (budget . ,(or budget
                                     che-subagent-default-budget))))
                   "\n")))
      (che-subagent-start-external
       name command input log-file 0 budget
       che-tool-caller-current-session id)
      (che-subagent-describe id))))

(defun che-subagent-cancel (id)
  "Cancel sub-agent ID."
  (let ((subagent (gethash id che-subagent--registry)))
    (unless subagent
      (error "Sub-agent not found: %s" id))
    (if (che-task-get id)
        (che-task-cancel id "cancelled by user")
      (che-subagent--cancel-live subagent "cancelled by user"))
    subagent))

(defun che-subagent-describe (id)
  "Return the canonical Task outcome and current transport observation for ID."
  (let* ((task (che-task-get id))
         (owner (or (and (boundp 'che-tool-caller-current-state-session)
                         che-tool-caller-current-state-session)
                    (and (boundp 'che-tool-caller-current-session)
                         che-tool-caller-current-session)))
         (subagent (gethash id che-subagent--registry)))
    (unless (and task (eq (che-task-kind task) 'subagent))
      (error "Sub-agent Task not found: %s" id))
    (when (and owner (not (equal (che-session-id owner) (che-task-session-id task))))
      (error "Sub-agent Task belongs to another Session: %s" id))
    (let* ((payload (che-task-payload task))
           (live (and subagent (not (che-task-terminal-p task))
                      (or (and (che-subagent-run subagent)
                               (che-agent-active-p (che-subagent-run subagent)))
                          (and (processp (che-subagent-process subagent))
                               (process-live-p (che-subagent-process subagent)))))))
      `((id . ,(che-task-id task))
        (name . ,(che-task-title task))
        (kind . ,(alist-get 'kind payload))
        (status . ,(symbol-name (che-task-status task)))
        (live . ,(if live t :json-false))
        (summary . ,(or (che-task-result task) (che-task-error task)))
        (logFile . ,(and subagent (che-subagent-log-file subagent)))
        (depth . ,(alist-get 'depth payload))
        (budget . ,(alist-get 'budget payload))
        (startedAt . ,(che-task-started-at task))
        (endedAt . ,(che-task-ended-at task))))))

(defun che-subagent-external-output (id)
  "Return captured external sub-agent output for ID."
  (let ((subagent (gethash id che-subagent--registry)))
    (unless subagent
      (error "Sub-agent not found: %s" id))
    (if (and (che-subagent-log-file subagent)
             (file-exists-p (che-subagent-log-file subagent)))
        (with-temp-buffer
          (insert-file-contents (che-subagent-log-file subagent))
          (buffer-string))
      "")))

(defun che-subagent-list ()
  "Return canonical sub-agent Task summaries belonging to the caller."
  (let ((owner (or (and (boundp 'che-tool-caller-current-state-session)
                        che-tool-caller-current-state-session)
                   (and (boundp 'che-tool-caller-current-session)
                        che-tool-caller-current-session))))
    (mapcar (lambda (task) (che-subagent-describe (che-task-id task)))
            (seq-filter (lambda (task) (eq (che-task-kind task) 'subagent))
                        (che-task-list (and owner (che-session-id owner)))))))

(defun che-subagent-run-tool-async (argv success error-callback)
  "Run nested agent from tool ARGV."
  (pcase-let ((`(,name ,prompt ,budget ,directory) argv))
    (condition-case err
        (che-subagent-start-agent
         name prompt che-tool-caller-current-session
         success error-callback budget
         (and directory (list :working-directory directory)))
      (error
       (funcall error-callback (error-message-string err))))))

(defun che-subagent--async-only (&rest _args)
  "Signal when an asynchronous-only sub-agent tool is called directly."
  (error "Sub-agent run requires asynchronous tool execution"))

(defun che-subagent--register-tool
    (id name description parameters fn effects &optional async-fn sensitivity)
  "Register one sub-agent integration tool."
  (che-tool-forge-register
   (make-che-forged-tool
    :id id :name name :description description :language 'elisp
    :parameters parameters :owner 'subagent
    :sensitivity (or sensitivity 'project)
    :effects effects :compiled-function fn :async-function async-fn
    :is-active t :usage-count 0)))

(defun che-subagent-register-tools ()
  "Register in-process and external sub-agent tools."
  (che-subagent--register-tool
   'subagent_run "Sub-agent Run"
   (concat "Run an isolated nested agent and return only its final summary. "
           "Optional working_directory selects the child's repository context, "
           "defaulting to the parent directory. The child has its own Session "
           "and must create its own workspace for writable repository work.")
   '((:name "name" :type "string" :required t)
     (:name "prompt" :type "string" :required t)
     (:name "budget" :type "integer" :required nil)
     (:name "working_directory" :type "string" :required nil
      :description "Existing directory within the caller's allowed file scope."))
   #'che-subagent--async-only '(read outbound)
   #'che-subagent-run-tool-async)
  (che-subagent--register-tool
   'subagent_list "Sub-agent List"
   "List parent-scoped durable sub-agent outcomes; live is a separate transport observation."
   nil #'che-subagent-list '(read))
  (che-subagent--register-tool
   'subagent_status "Sub-agent Status"
   "Read a parent-scoped durable sub-agent result, including after restart. Stored status does not imply a live process; no child transcript or replay."
   '((:name "id" :type "string" :required t))
   #'che-subagent-describe '(read))
  (che-subagent--register-tool
   'subagent_cancel "Sub-agent Cancel"
   "Cancel a running nested or external sub-agent."
   '((:name "id" :type "string" :required t))
   #'che-subagent-cancel '(write))
  (che-subagent--register-tool
   'subagent_external_start "Sub-agent External Start"
   "Start a configured command-array subprocess using a JSONL request."
   '((:name "name" :type "string" :required t)
     (:name "command_json" :type "string" :required t)
     (:name "prompt" :type "string" :required t)
     (:name "budget" :type "integer" :required nil))
   #'che-subagent-start-external-tool '(execute outbound)
   nil 'restricted)
  (che-subagent--register-tool
   'subagent_external_output "Sub-agent External Output"
   "Read captured JSONL output from an external sub-agent."
   '((:name "id" :type "string" :required t))
   #'che-subagent-external-output '(read)))

(provide 'che-subagent)
;;; che-subagent.el ends here
