;;; che-task.el --- Durable task contract and scheduler -*- lexical-binding: t -*-

;; Copyright (C) 2026 che contributors
;; License: 1PL (One Public License) - https://license.pub/1pl/

;;; Commentary:

;; One durable task contract for foreground runs, background processes,
;; workflows, and delegated work.  Live runners and cancellation callbacks
;; are adapters; only intent, state, relationships, and bounded outcomes are
;; persisted.

;;; Code:

(require 'cl-lib)
(require 'json)
(require 'seq)
(require 'subr-x)
(require 'che-durable-state)
(require 'che-event)
(require 'che-session)

(defgroup che-task nil
  "Durable runtime tasks."
  :group 'chat)

(defconst che-task-statuses
  '(queued running closing waiting waiting-approval needs-attention
    completed partial blocked failed cancelled)
  "Canonical task states.")

(defconst che-task-terminal-statuses
  '(completed partial blocked failed cancelled)
  "States that a task cannot leave.")

(defconst che-task--transition-table
  '((queued . (running needs-attention partial blocked failed cancelled))
    (running . (closing waiting waiting-approval needs-attention completed failed
                partial blocked cancelled))
    (closing . (completed partial blocked failed cancelled))
    (waiting . (running needs-attention partial blocked failed cancelled))
    (waiting-approval . (queued running partial blocked cancelled))
    (needs-attention . (queued running partial blocked failed cancelled)))
  "Allowed non-idempotent task state transitions.")

(defcustom che-task-directory (expand-file-name "~/.che/tasks/")
  "Directory containing the durable task registry."
  :type 'directory
  :group 'che-task)

(defcustom che-task-max-parallel 4
  "Maximum number of scheduler-owned tasks running at once."
  :type 'integer
  :group 'che-task)

(defcustom che-task-auto-save t
  "Whether task mutations atomically update the durable registry."
  :type 'boolean
  :group 'che-task)

(defcustom che-task-event-text-limit 1024
  "Maximum task title, result, or error text retained in lifecycle events."
  :type 'integer
  :group 'che-task)

(define-error 'che-task-invalid-transition "Invalid task state transition")
(define-error 'che-task-terminal-conflict "Task already reached a terminal state")
(define-error 'che-task-parent-missing "Task parent does not exist")

(cl-defstruct (che-cancellation-token
               (:constructor che-cancellation-token-create
                             (&key id canceled-p reason callbacks)))
  "One idempotent live cancellation token."
  id canceled-p reason callbacks)

(cl-defstruct
    (che-task
     (:constructor
      che-task-create
      (&key id parent-id kind title (status 'queued) session-id source
            created-at updated-at started-at ended-at (attempt 0)
            (priority 0) resources payload result error checkpoint metadata
            (child-policy 'cancel) child-ids runner cancel-function
            cancellation-token terminal-event-p runner-token)))
  "One durable task plus optional live adapter fields."
  id parent-id kind title status session-id source
  created-at updated-at started-at ended-at attempt priority resources payload
  result error checkpoint metadata child-policy child-ids
  ;; Live fields below this point are never serialized.
  runner cancel-function cancellation-token terminal-event-p runner-token)

(defvar che-task--registry (make-hash-table :test 'equal)
  "All known tasks keyed by stable id.")

(defvar che-task--loaded-p nil
  "Whether the durable registry has been loaded in this Emacs process.")

(defvar che-task--scheduling-p nil
  "Non-nil while the scheduler is selecting runnable work.")

(defun che-task--timestamp ()
  "Return an RFC3339-like local timestamp."
  (format-time-string "%Y-%m-%dT%H:%M:%S%z" (current-time)))

(defun che-task--new-id ()
  "Return a fresh task id."
  (che-session-new-message-id "runtime-task"))

(defun che-task--state-file ()
  "Return the durable task registry path."
  (expand-file-name "tasks.json" che-task-directory))

(defun che-task-terminal-p (task-or-status)
  "Return non-nil when TASK-OR-STATUS is terminal."
  (memq (if (che-task-p task-or-status)
            (che-task-status task-or-status)
          task-or-status)
        che-task-terminal-statuses))

(defun che-task-normalize-status (status)
  "Return task STATUS as its canonical symbol.
Task state has no aliases before the first stable release."
  (cond
   ((memq status che-task-statuses) status)
   ((stringp status)
    (seq-find (lambda (candidate)
                (equal status (symbol-name candidate)))
              che-task-statuses))
   (t nil)))

(defun che-task--metadata-value (metadata key)
  "Return reserved KEY from durable METADATA."
  (or (cdr (assq key metadata))
      (cdr (assoc (symbol-name key) metadata))))

(defun che-task--restart-policy (metadata)
  "Return the canonical restart policy declared by METADATA."
  (che-task--metadata-value metadata 'restartPolicy))

(defun che-task--metadata-key-p (entry key)
  "Return non-nil when metadata ENTRY names KEY."
  (let ((entry-key (and (consp entry) (car entry))))
    (equal (symbol-name key)
           (cond
            ((symbolp entry-key) (symbol-name entry-key))
            ((stringp entry-key) entry-key)))))

(defun che-task--validate-resource (resource)
  "Validate and return RESOURCE."
  (let ((key (or (plist-get resource :key)
                 (alist-get 'key resource)))
        (mode (or (plist-get resource :mode)
                  (alist-get 'mode resource))))
    (unless (and (stringp key) (not (string-empty-p key))
                 (memq mode '(read write)))
      (error "Invalid task resource: %S" resource)))
  resource)

(defun che-task--validate (task)
  "Validate and normalize TASK."
  (unless (che-task-p task)
    (error "Not a task: %S" task))
  (unless (and (stringp (che-task-id task))
               (not (string-empty-p (che-task-id task))))
    (error "Task id must be non-empty text"))
  (setf (che-task-status task)
        (che-task-normalize-status (che-task-status task)))
  (unless (memq (che-task-status task) che-task-statuses)
    (error "Unknown task status: %S" (che-task-status task)))
  (unless (or (null (che-task-parent-id task))
              (stringp (che-task-parent-id task)))
    (error "Task parent id must be text or nil"))
  (unless (symbolp (che-task-kind task))
    (error "Task kind must be a symbol"))
  (unless (or (null (che-task-title task))
              (stringp (che-task-title task)))
    (error "Task title must be text or nil"))
  (unless (numberp (che-task-priority task))
    (error "Task priority must be numeric"))
  (unless (and (integerp (che-task-attempt task))
               (>= (che-task-attempt task) 0))
    (error "Task attempt must be a non-negative integer"))
  (unless (memq (che-task-child-policy task) '(cancel detach wait))
    (error "Task child policy must be cancel, detach, or wait"))
  (let* ((metadata (che-task-metadata task))
         (restart-policy (che-task--restart-policy metadata)))
    (when (> (cl-count-if
              (lambda (entry)
                (che-task--metadata-key-p entry 'restartPolicy))
              metadata)
             1)
      (error "Task restart policy must have one runtime owner"))
    (unless (member restart-policy '(nil "attach"))
      (error "Task restart policy must be attach or absent")))
  (mapc #'che-task--validate-resource (che-task-resources task))
  task)

(defun che-cancellation-token-add-callback (token function)
  "Arrange for FUNCTION to run once when TOKEN is canceled."
  (unless (functionp function)
    (error "Cancellation callback must be callable"))
  (if (che-cancellation-token-canceled-p token)
      (funcall function (che-cancellation-token-reason token))
    (setf (che-cancellation-token-callbacks token)
          (append (che-cancellation-token-callbacks token)
                  (list function))))
  function)

(defun che-cancellation-token-cancel (token &optional reason)
  "Cancel TOKEN once with optional REASON."
  (unless (che-cancellation-token-canceled-p token)
    (setf (che-cancellation-token-canceled-p token) t
          (che-cancellation-token-reason token) reason)
    (let ((callbacks (che-cancellation-token-callbacks token)))
      (setf (che-cancellation-token-callbacks token) nil)
      (dolist (callback callbacks)
        (condition-case err
            (funcall callback reason)
          (error
           (message "Task cancellation callback failed: %s"
                    (error-message-string err)))))))
  token)

(defun che-task--resource-key (resource)
  "Return RESOURCE's key."
  (or (plist-get resource :key) (alist-get 'key resource)))

(defun che-task--resource-mode (resource)
  "Return RESOURCE's access mode."
  (or (plist-get resource :mode) (alist-get 'mode resource)))

(defun che-task-resources-conflict-p (left right)
  "Return non-nil when task resources LEFT and RIGHT conflict."
  (seq-some
   (lambda (a)
     (seq-some
      (lambda (b)
        (and (che-task--resource-keys-overlap-p
              (che-task--resource-key a)
              (che-task--resource-key b))
             (or (eq (che-task--resource-mode a) 'write)
                 (eq (che-task--resource-mode b) 'write))))
      right))
   left))

(defun che-task--resource-keys-overlap-p (left right)
  "Return non-nil when resource keys LEFT and RIGHT address the same scope.

Keys beginning with `path:' are hierarchical.  A directory path conflicts
with every descendant, while unrelated siblings remain parallel."
  (if (and (string-prefix-p "path:" left)
           (string-prefix-p "path:" right))
      (let* ((a (directory-file-name (substring left 5)))
             (b (directory-file-name (substring right 5)))
             (a-prefix (file-name-as-directory a))
             (b-prefix (file-name-as-directory b)))
        (or (equal a b)
            (string-prefix-p a-prefix b)
            (string-prefix-p b-prefix a)))
    (equal left right)))

(defun che-task--event-text (value)
  "Return VALUE as bounded event text."
  (when value
    (truncate-string-to-width
     (if (stringp value) value (format "%S" value))
     che-task-event-text-limit nil nil t)))

(defun che-task--event-payload (task)
  "Return bounded lifecycle facts for TASK."
  (delq nil
        (list
         (cons 'kind (symbol-name (che-task-kind task)))
         (cons 'status (symbol-name (che-task-status task)))
         (when (che-task-title task)
           (cons 'title (che-task--event-text (che-task-title task))))
         (cons 'attempt (che-task-attempt task))
         (cons 'resource_count (length (che-task-resources task)))
         (when (che-task-result task)
           (cons 'result (che-task--event-text (che-task-result task))))
         (when (che-task-error task)
           (cons 'error (che-task--event-text (che-task-error task)))))))

(defun che-task--emit (task type &optional session)
  "Emit lifecycle TYPE for TASK with its explicit producer-owned SESSION."
  (che-event-emit
   type
   :session-id (che-task-session-id task)
   :session session
   :task-id (che-task-id task)
   :parent-id (che-task-parent-id task)
   :source (or (che-task-source task) 'task)
   :subject task
   :payload (che-task--event-payload task)))

(defun che-task--resource-to-json (resource)
  "Return RESOURCE as JSON-friendly data."
  `((key . ,(che-task--resource-key resource))
    (mode . ,(symbol-name (che-task--resource-mode resource)))))

(defun che-task--to-json (task)
  "Return durable JSON-friendly data for TASK."
  `((id . ,(che-task-id task))
    (parentId . ,(che-task-parent-id task))
    (kind . ,(symbol-name (che-task-kind task)))
    (title . ,(che-task-title task))
    (status . ,(symbol-name (che-task-status task)))
    (sessionId . ,(che-task-session-id task))
    (source . ,(and (che-task-source task)
                    (symbol-name (che-task-source task))))
    (createdAt . ,(che-task-created-at task))
    (updatedAt . ,(che-task-updated-at task))
    (startedAt . ,(che-task-started-at task))
    (endedAt . ,(che-task-ended-at task))
    (attempt . ,(che-task-attempt task))
    (priority . ,(che-task-priority task))
    (resources . ,(mapcar #'che-task--resource-to-json
                          (che-task-resources task)))
    (payload . ,(che-task-payload task))
    (result . ,(che-task-result task))
    (error . ,(che-task-error task))
    (checkpoint . ,(che-task-checkpoint task))
    (metadata . ,(che-task-metadata task))
    (childPolicy . ,(symbol-name (che-task-child-policy task)))))

(defun che-task--json-symbol (value label &optional allowed optional)
  "Decode exact symbol VALUE for LABEL.
When ALLOWED is non-nil, VALUE must name one of those symbols.  OPTIONAL
permits nil; every other missing or malformed value is rejected."
  (cond
   ((and optional (null value)) nil)
   ((not (and (stringp value) (not (string-empty-p value))))
    (error "Task %s must be non-empty text%s"
           label (if optional " or null" "")))
   (allowed
    (or (seq-find (lambda (candidate)
                    (equal value (symbol-name candidate)))
                  allowed)
        (error "Unknown task %s: %S" label value)))
   (t (intern value))))

(defconst che-task--record-keys
  '(id parentId kind title status sessionId source createdAt updatedAt startedAt
    endedAt attempt priority resources payload result error checkpoint metadata
    childPolicy)
  "Exact fields in one durable task record.")

(defun che-task--assert-json-keys (data expected label)
  "Require DATA to contain exactly EXPECTED keys for LABEL."
  (unless (and (listp data) (seq-every-p #'consp data))
    (error "Invalid %s" label))
  (let ((actual (mapcar #'car data)))
    (unless (and (= (length actual) (length (delete-dups (copy-sequence actual))))
                 (equal (sort actual
                              (lambda (left right)
                                (string-lessp (format "%s" left)
                                              (format "%s" right))))
                        (sort (copy-sequence expected)
                              (lambda (left right)
                                (string-lessp (format "%s" left)
                                              (format "%s" right))))))
      (error "Invalid %s fields" label)))
  data)

(defun che-task--from-json (data)
  "Return a task parsed from JSON DATA."
  (che-task--assert-json-keys data che-task--record-keys "task record")
  (let* ((status (che-task--json-symbol
                  (alist-get 'status data) "status" che-task-statuses))
         (metadata (alist-get 'metadata data))
         (attachable-p
          (and (eq status 'running)
               (equal "attach" (che-task--restart-policy metadata))))
         (loaded-status
          (cond
           (attachable-p 'needs-attention)
           ((memq status '(running closing)) 'partial)
           (t status))))
    (che-task--validate
     (che-task-create
      :id (alist-get 'id data)
      :parent-id (alist-get 'parentId data)
      :kind (che-task--json-symbol (alist-get 'kind data) "kind")
      :title (alist-get 'title data)
      :status loaded-status
      :session-id (alist-get 'sessionId data)
      :source (che-task--json-symbol
               (alist-get 'source data) "source" nil t)
      :created-at (alist-get 'createdAt data)
      :updated-at (alist-get 'updatedAt data)
      :started-at (alist-get 'startedAt data)
      :ended-at (if (eq loaded-status 'partial)
                    (che-task--timestamp)
                  (alist-get 'endedAt data))
      :attempt (alist-get 'attempt data)
      :priority (alist-get 'priority data)
      :resources
      (mapcar (lambda (resource)
                (che-task--assert-json-keys
                 resource '(key mode) "task resource")
                (list :key (alist-get 'key resource)
                      :mode (che-task--json-symbol
                             (alist-get 'mode resource) "resource mode"
                             '(read write))))
              (alist-get 'resources data))
      :payload (alist-get 'payload data)
      :result (alist-get 'result data)
      :error
      (or (alist-get 'error data)
          (and attachable-p
               "Runtime attachment is required after restart.")
          (and (eq status 'running)
               "Runtime owner was lost before a terminal outcome.")
          (and (eq status 'closing)
               "Runtime owner was lost during composed closeout."))
      :checkpoint (alist-get 'checkpoint data)
      :metadata metadata
      :child-policy (che-task--json-symbol
                     (alist-get 'childPolicy data) "child policy"
                     '(cancel detach wait))
      :cancellation-token
      (che-cancellation-token-create :id (alist-get 'id data))
      :terminal-event-p (memq loaded-status che-task-terminal-statuses)))))

(defun che-task-save ()
  "Atomically persist all durable task state."
  (make-directory che-task-directory t)
  (let* ((target (che-task--state-file))
         (temp (make-temp-file
                (expand-file-name ".tasks-" che-task-directory)))
         tasks)
    (unwind-protect
        (progn
          (maphash (lambda (_id task) (push task tasks)) che-task--registry)
          (setq tasks
                (sort tasks (lambda (left right)
                              (string< (che-task-id left)
                                       (che-task-id right)))))
          (with-temp-file temp
            (insert
             (json-encode
              `((tasks . ,(vconcat (mapcar #'che-task--to-json tasks)))))))
          (rename-file temp target t))
      (when (file-exists-p temp)
        (delete-file temp))))
  t)

(defun che-task--maybe-save ()
  "Persist tasks when automatic saving is enabled."
  (when che-task-auto-save
    (che-task-save)))

(defun che-task--rebuild-children ()
  "Rebuild child indexes from parent ids."
  (maphash (lambda (_id task) (setf (che-task-child-ids task) nil))
           che-task--registry)
  (maphash
   (lambda (_id task)
     (when-let* ((parent-id (che-task-parent-id task))
                 (parent (gethash parent-id che-task--registry)))
       (setf (che-task-child-ids parent)
             (append (che-task-child-ids parent)
                     (list (che-task-id task))))))
   che-task--registry))

(defun che-task-load ()
  "Load durable tasks and reconcile stale runtime ownership.
Attachable running tasks become `needs-attention'; other stale running
tasks and all stale closing tasks become `partial'."
  (clrhash che-task--registry)
  (let ((file (che-task--state-file))
        reconciled)
    (when (file-exists-p file)
      (condition-case err
          (with-temp-buffer
            (insert-file-contents file)
            (let* ((data (json-parse-buffer
                          :object-type 'alist :array-type 'list
                          :null-object nil :false-object :json-false))
                   parsed)
              (che-task--assert-json-keys data '(tasks) "task registry")
              (dolist (entry (alist-get 'tasks data))
                (when (memq (che-task-normalize-status
                             (alist-get 'status entry))
                            '(running closing))
                  (setq reconciled t))
                (push (che-task--from-json entry) parsed))
              (dolist (task parsed)
                (puthash (che-task-id task) task che-task--registry))))
        (error
         ;; A registry this version cannot read is set aside rather than
         ;; deleted: whether the tasks in it matter is not this code's call.
         (setq reconciled nil)
         (clrhash che-task--registry)
         (che-durable-state-quarantine file "task registry"
                                        (error-message-string err)))))
    (che-task--rebuild-children)
    (setq che-task--loaded-p t)
    (when (and reconciled che-task-auto-save)
      (che-task-save))
    (hash-table-count che-task--registry)))

(defun che-task-ensure-loaded ()
  "Load the durable registry once."
  (unless che-task--loaded-p
    (che-task-load)))

(defun che-task-get (id)
  "Return task ID, or nil."
  (che-task-ensure-loaded)
  (gethash id che-task--registry))

(defun che-task-register (task &optional replace)
  "Register TASK.  REPLACE permits replacing the same non-running id."
  (che-task-ensure-loaded)
  (che-task--validate task)
  (when (and (che-task-parent-id task)
             (null (gethash (che-task-parent-id task) che-task--registry)))
    (signal 'che-task-parent-missing (list (che-task-parent-id task))))
  (let ((old (gethash (che-task-id task) che-task--registry)))
    (when (and old (not replace))
      (error "Task already exists: %s" (che-task-id task)))
    (when (and old (eq (che-task-status old) 'running))
      (error "Cannot replace running task: %s" (che-task-id task))))
  (unless (che-task-created-at task)
    (setf (che-task-created-at task) (che-task--timestamp)))
  (unless (che-task-updated-at task)
    (setf (che-task-updated-at task) (che-task-created-at task)))
  (unless (che-task-cancellation-token task)
    (setf (che-task-cancellation-token task)
          (che-cancellation-token-create :id (che-task-id task))))
  (puthash (che-task-id task) task che-task--registry)
  (che-task--rebuild-children)
  (che-task--maybe-save)
  task)

(cl-defun che-task-adopt
    (&key id parent-id kind title status session-id source priority resources
          payload result error checkpoint metadata child-policy runner
          cancel-function replace)
  "Register an adapter-owned task with explicit durable fields."
  (che-task-register
   (che-task-create
    :id (or id (che-task--new-id)) :parent-id parent-id :kind kind
    :title title :status (or status 'queued) :session-id session-id
    :source source :priority (or priority 0) :resources resources
    :payload payload :result result :error error :checkpoint checkpoint
    :metadata metadata :child-policy (or child-policy 'cancel)
    :runner runner :cancel-function cancel-function
    :terminal-event-p (che-task-terminal-p status))
   replace))

(defun che-task--allowed-transition-p (from to)
  "Return non-nil when a task may move FROM to TO."
  (or (eq from to)
      (memq to (alist-get from che-task--transition-table))))

(cl-defun che-task-transition
    (task-or-id status
                &key ((:result result) nil result-supplied-p)
                ((:error error) nil error-supplied-p)
                ((:checkpoint checkpoint) nil checkpoint-supplied-p)
                session)
  "Move TASK-OR-ID to STATUS with optional durable outcome fields."
  (let* ((task (if (che-task-p task-or-id)
                   task-or-id
                 (or (che-task-get task-or-id)
                     (error "Task not found: %s" task-or-id))))
         (from (che-task-status task))
         (to (che-task-normalize-status status))
         (state-changed-p (not (eq from to)))
         (data-updated-p (or result-supplied-p error-supplied-p
                             checkpoint-supplied-p)))
    (when session
      (unless (and (che-session-p session)
                   (equal (che-session-id session) (che-task-session-id task)))
        (error "Task live Session does not match its Session ID")))
    (unless (memq to che-task-statuses)
      (error "Unknown task status: %S" to))
    (when (and (che-task-terminal-p from) (not (eq from to)))
      (signal 'che-task-terminal-conflict
              (list (che-task-id task) from to)))
    (unless (che-task--allowed-transition-p from to)
      (signal 'che-task-invalid-transition
              (list (che-task-id task) from to)))
    (when state-changed-p
      (setf (che-task-status task) to
            (che-task-updated-at task) (che-task--timestamp))
      (when (eq to 'running)
        (setf (che-task-started-at task)
              (or (che-task-started-at task) (che-task--timestamp)))
        (unless (eq from 'waiting)
          (setf (che-task-attempt task) (1+ (che-task-attempt task)))))
      (when (che-task-terminal-p to)
        (setf (che-task-ended-at task) (che-task--timestamp))))
    (when result-supplied-p
      (setf (che-task-result task) result))
    (when error-supplied-p
      (setf (che-task-error task) error))
    (when (or checkpoint-supplied-p
              (memq to '(waiting waiting-approval needs-attention)))
      (setf (che-task-checkpoint task) checkpoint))
    (when (and data-updated-p (not state-changed-p))
      (setf (che-task-updated-at task) (che-task--timestamp)))
    (che-task--maybe-save)
    (cond
     (state-changed-p
      (cond
       ((and (eq to 'running) (not (eq from 'waiting)))
        (che-task--emit task 'task-started session))
       ((che-task-terminal-p to)
        (unless (che-task-terminal-event-p task)
          (setf (che-task-terminal-event-p task) t)
          (che-task--emit task 'task-ended session)))
       (t (che-task--emit task 'task-updated session))))
     ((and data-updated-p (not (che-task-terminal-p to)))
      (che-task--emit task 'task-updated session)))
    (when (and (or (che-task-terminal-p to)
                   (and (eq from 'running)
                        (memq to '(waiting waiting-approval
                                   needs-attention))))
               (not che-task--scheduling-p))
      (che-task-schedule))
    task))

(defun che-task-list (&optional session-id)
  "Return tasks in deterministic tree-friendly order.
When SESSION-ID is non-nil, return only tasks for that session."
  (che-task-ensure-loaded)
  (let (tasks)
    (maphash
     (lambda (_id task)
       (when (or (null session-id)
                 (equal session-id (che-task-session-id task)))
         (push task tasks)))
     che-task--registry)
    (sort tasks
          (lambda (left right)
            (let ((lc (or (che-task-created-at left) ""))
                  (rc (or (che-task-created-at right) "")))
              (if (equal lc rc)
                  (string< (che-task-id left) (che-task-id right))
                (string< lc rc)))))))

(defun che-task-children (task-or-id)
  "Return direct children of TASK-OR-ID."
  (let ((task (if (che-task-p task-or-id)
                  task-or-id
                (che-task-get task-or-id))))
    (mapcar #'che-task-get (and task (che-task-child-ids task)))))

(defun che-task--running-tasks ()
  "Return currently running tasks."
  (seq-filter (lambda (task) (eq (che-task-status task) 'running))
              (che-task-list)))

(defun che-task--queue-less-p (left right)
  "Return non-nil when LEFT should run before RIGHT."
  (if (= (che-task-priority left) (che-task-priority right))
      (string< (che-task-id left) (che-task-id right))
    (> (che-task-priority left) (che-task-priority right))))

(defun che-task--runnable-p (task running)
  "Return non-nil when TASK may start beside RUNNING tasks."
  (and (eq (che-task-status task) 'queued)
       (functionp (che-task-runner task))
       (not (seq-some
             (lambda (active)
               (che-task-resources-conflict-p
                (che-task-resources task)
                (che-task-resources active)))
             running))))

(defun che-task--start (task)
  "Start one queued TASK with exact transient callback ownership."
  (unless (eq task (gethash (che-task-id task) che-task--registry))
    (error "Task admission owner is not current: %s" (che-task-id task)))
  (unless (eq (che-task-status task) 'queued)
    (signal 'che-task-invalid-transition (list (che-task-id task) (che-task-status task) 'running)))
  (let ((token (make-symbol "che-task-runner"))
        (registry che-task--registry)
        (runner (che-task-runner task)))
    (setf (che-task-runner-token task) token)
    (che-task-transition task 'running :error nil :checkpoint nil)
    (cl-labels ((owns ()
                 (and (eq registry che-task--registry)
                      (eq task (gethash (che-task-id task) registry))
                      (eq token (che-task-runner-token task))
                      (eq (che-task-status task) 'running))))
      (when (owns)
        (condition-case err
            (let ((value
                   (funcall
                    runner task
                    (lambda (&optional result session)
                      (when (owns) (che-task-transition task 'completed :result result :session session)))
                    (lambda (error &optional session)
                      (when (owns) (che-task-transition task 'failed :error error :session session)))
                    (lambda (status &optional checkpoint)
                      (when (owns)
                        (che-task-transition task
                                             (if (eq status 'waiting-approval) 'waiting-approval 'needs-attention)
                                             :checkpoint checkpoint))))))
              (when (and (not (eq value :async)) (owns))
                (che-task-transition task 'completed :result value)))
          (error
           (when (owns) (che-task-transition task 'failed :error (error-message-string err)))))))))

(defun che-task-schedule ()
  "Start as many queued, non-conflicting tasks as the bound permits."
  (interactive)
  (unless che-task--scheduling-p
    (let ((che-task--scheduling-p t)
          (progress t))
      (while progress
        (setq progress nil)
        (let* ((running (che-task--running-tasks))
               (capacity (- che-task-max-parallel (length running)))
               (queued
                (sort
                 (seq-filter
                  (lambda (task) (eq (che-task-status task) 'queued))
                  (che-task-list))
                 #'che-task--queue-less-p)))
          (when (> capacity 0)
            (while (and queued (> capacity 0))
              (let ((task (pop queued)))
                (when (che-task--runnable-p task running)
                  (che-task--start task)
                  (setq running (cons task running)
                        capacity (1- capacity)
                        progress t))))))))))

(defun che-task-submit (task runner &optional cancel-function)
  "Register queued TASK with RUNNER and optional CANCEL-FUNCTION."
  (che-task-ensure-loaded)
  (when (gethash (che-task-id task) che-task--registry)
    (error "Task already exists: %s" (che-task-id task)))
  (setf (che-task-status task) 'queued
        (che-task-runner task) runner
        (che-task-cancel-function task) cancel-function)
  (che-task-register task)
  (che-task-schedule)
  task)

(defun che-task-attach-adapter (id runner &optional cancel-function)
  "Attach live RUNNER and CANCEL-FUNCTION to durable task ID."
  (let ((task (or (che-task-get id) (error "Task not found: %s" id))))
    (setf (che-task-runner task) runner
          (che-task-cancel-function task) cancel-function)
    task))

(defun che-task-resume (id)
  "Queue recoverable task ID after its adapter has been attached."
  (let ((task (or (che-task-get id) (error "Task not found: %s" id))))
    (unless (memq (che-task-status task)
                  '(waiting-approval needs-attention))
      (error "Task is not waiting for attention: %s" id))
    (unless (functionp (che-task-runner task))
      (error "Task adapter is not attached: %s" id))
    (che-task-transition task 'queued :checkpoint nil :error nil)
    (che-task-schedule)
    task))

(defun che-task--active-children (task)
  "Return non-terminal direct children of TASK."
  (seq-remove #'che-task-terminal-p (che-task-children task)))

(defun che-task-cancel (id &optional reason session)
  "Cancel ID once with its child policy and explicit producer-owned SESSION."
  (let ((task (or (che-task-get id) (error "Task not found: %s" id))))
    (when session
      (unless (and (che-session-p session)
                   (equal (che-session-id session) (che-task-session-id task)))
        (error "Task live Session does not match its Session ID")))
    (if (che-task-terminal-p task)
        task
      (let ((children (che-task--active-children task)))
        (pcase (che-task-child-policy task)
          ('cancel
           (dolist (child children)
             (che-task-cancel
              (che-task-id child) "parent cancelled"
              (and session
                   (equal (che-session-id session) (che-task-session-id child))
                   session))))
          ('wait
           (when children
             (error "Task %s still has active children" id)))
          ('detach
           (dolist (child children)
             (setf (che-task-parent-id child) nil))
           (che-task--rebuild-children)))
        (che-cancellation-token-cancel
         (che-task-cancellation-token task) reason)
        (let (cancel-error)
          (when-let* ((cancel-function (che-task-cancel-function task)))
            (condition-case err
                (funcall cancel-function task reason)
              (error
               (setq cancel-error (error-message-string err)))))
          (che-task-transition task 'cancelled
                                :error (or cancel-error reason) :session session))))))

(defun che-task-summary (task)
  "Return a bounded public summary for TASK."
  `((id . ,(che-task-id task))
    (parentId . ,(che-task-parent-id task))
    (kind . ,(symbol-name (che-task-kind task)))
    (title . ,(che-task-title task))
    (status . ,(symbol-name (che-task-status task)))
    (sessionId . ,(che-task-session-id task))
    (attempt . ,(che-task-attempt task))
    (childCount . ,(length (che-task-child-ids task)))
    (createdAt . ,(che-task-created-at task))
    (updatedAt . ,(che-task-updated-at task))))

(provide 'che-task)
;;; che-task.el ends here
