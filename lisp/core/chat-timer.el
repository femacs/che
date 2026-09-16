;;; chat-timer.el --- Durable Agent timers and waiters -*- lexical-binding: t; -*-

;; Copyright (C) 2026 chat.el contributors
;; License: 1PL (One Public License) - https://license.pub/1pl/

;;; Commentary:

;; Runtime-owned one-shot deadlines.  Await timers suspend only the owning
;; task continuation; callback timers persist a typed descriptor and dispatch
;; it after the timer event is committed.  Live timers and Lisp callbacks are
;; deliberately kept outside the durable document.

;;; Code:

(require 'cl-lib)
(require 'json)
(require 'seq)
(require 'subr-x)
(require 'chat-event)
(require 'chat-session)
(require 'chat-task)
(require 'chat-durable-state)

(defgroup chat-timer nil
  "Durable Agent timers and task waiters."
  :group 'chat)

(defconst chat-timer-statuses '(armed fired delivered canceled failed)
  "Canonical durable timer states.")

(defconst chat-timer-store-fields '(timers)
  "Exact fields in the durable timer store.")

(defconst chat-timer-record-fields
  '(id sessionId ownerTaskId ownerRunId runRevision targetTaskId
       continuationKind descriptor deadlineMs createdAtMs createdMonotonicMs
       revision status eventId firedAtMs latenessMs reason dispatchState
       dispatchAttempts deliveredEventIds error clockDiscontinuity)
  "Exact fields in one durable timer record.")

(defcustom chat-timer-directory (expand-file-name "~/.chat/timers/")
  "Directory containing the durable timer registry."
  :type 'directory
  :group 'chat-timer)

(defcustom chat-timer-heartbeat-interval 15
  "Seconds between aggregate waiting heartbeats, or nil to disable them.

There is one live heartbeat timer for the registry, never one per waiter."
  :type '(choice (const :tag "Disabled" nil) number)
  :group 'chat-timer)

(defcustom chat-timer-auto-save t
  "Whether timer mutations atomically update the durable registry."
  :type 'boolean
  :group 'chat-timer)

(defcustom chat-timer-ui-limit 10
  "Maximum unresolved timers exposed in one UI projection."
  :type 'integer
  :group 'chat-timer)

(define-error 'chat-timer-invalid-transition "Invalid timer transition")
(define-error 'chat-timer-stale-revision "Stale timer revision")

(cl-defstruct
    (chat-runtime-timer
     (:constructor
      chat-runtime-timer-create
      (&key id session-id owner-task-id owner-run-id run-revision target-task-id
            continuation-kind descriptor deadline-ms created-at-ms
            created-monotonic-ms (revision 1) (status 'armed) event-id
            fired-at-ms lateness-ms reason dispatch-state dispatch-attempts
            delivered-event-ids error clock-discontinuity)))
  "One durable timer intent.

No slot may contain a live timer, closure, buffer or process."
  id session-id owner-task-id owner-run-id run-revision
  target-task-id continuation-kind descriptor deadline-ms created-at-ms
  created-monotonic-ms revision status event-id fired-at-ms lateness-ms reason
  dispatch-state dispatch-attempts delivered-event-ids error
  clock-discontinuity)

(defvar chat-timer--registry (make-hash-table :test 'equal)
  "Durable timers keyed by id.")

(defvar chat-timer--live-handles (make-hash-table :test 'equal)
  "Live Emacs deadline handles keyed by durable timer id.")

(defvar chat-timer--live-await-callbacks (make-hash-table :test 'equal)
  "Live await continuation callbacks keyed by durable timer id.")

(defvar chat-timer--continuation-handlers (make-hash-table :test 'eq)
  "Typed callback handlers keyed by descriptor type.")

(defvar chat-timer--loaded-p nil
  "Whether the durable timer registry has been loaded.")

(defvar chat-timer--heartbeat-handle nil
  "The single live aggregate heartbeat timer.")

(defvar chat-timer--installed-p nil
  "Whether task lifecycle observation has been installed.")

(defvar chat-timer-now-function
  (lambda () (round (* 1000 (float-time))))
  "Function returning wall-clock Unix milliseconds.")

(defvar chat-timer-monotonic-function
  (lambda ()
    (let ((elapsed (alist-get 'etime (process-attributes (emacs-pid)))))
      (if elapsed
          (round (* 1000 (float-time elapsed)))
        (round (* 1000 (float-time))))))
  "Function returning best-available elapsed in-process milliseconds.

Emacs timers provide elapsed in-process scheduling.  This value is recorded
only for diagnostics and is never compared across Emacs processes.  The wall
clock fallback is used only when the host cannot report process elapsed time.")

(defvar chat-timer-schedule-function
  (lambda (delay function &rest args)
    (apply #'run-at-time delay nil function args))
  "Function used to schedule one-shot live callbacks.")

(defvar chat-timer-cancel-function #'cancel-timer
  "Function used to cancel one live timer handle.")

(defun chat-timer--now-ms ()
  "Return current wall-clock milliseconds."
  (funcall chat-timer-now-function))

(defun chat-timer--monotonic-ms ()
  "Return current in-process monotonic milliseconds."
  (funcall chat-timer-monotonic-function))

(defun chat-timer--new-id ()
  "Return a fresh durable timer id."
  (chat-session-new-message-id "timer"))

(defun chat-timer--state-file ()
  "Return the durable timer registry file."
  (expand-file-name "timers.json" chat-timer-directory))

(defun chat-timer--json-safe-p (value)
  "Return non-nil when VALUE contains only persistable JSON data."
  (cond
   ((or (null value) (stringp value) (numberp value)
        (eq value t) (eq value :json-false)) t)
   ((vectorp value)
    (seq-every-p #'chat-timer--json-safe-p (append value nil)))
   ((consp value)
    (and (seq-every-p
          (lambda (entry)
            (if (consp entry)
                (and (or (symbolp (car entry)) (stringp (car entry)))
                     (chat-timer--json-safe-p (cdr entry)))
              (chat-timer--json-safe-p entry)))
          value)))
   (t nil)))

(defun chat-timer--descriptor-type (descriptor)
  "Return callback type symbol from DESCRIPTOR, or nil."
  (let ((value (or (alist-get 'type descriptor)
                   (alist-get "type" descriptor nil nil #'equal))))
    (cond ((symbolp value) value)
          ((and (stringp value) (not (string-empty-p value))) (intern value))
          (t nil))))

(defun chat-timer--validate-fields (data expected label)
  "Require DATA to contain exactly EXPECTED fields for LABEL."
  (unless (and (listp data)
               (seq-every-p (lambda (entry) (consp entry)) data))
    (error "%s is not an object" label))
  (let ((actual (mapcar (lambda (entry) (format "%s" (car entry))) data))
        (required (mapcar #'symbol-name expected)))
    (unless (= (length actual) (length required))
      (error "%s has the wrong field count" label))
    (dolist (field actual)
      (unless (member field required)
        (error "%s has unknown field: %s" label field)))
    (dolist (field required)
      (unless (= 1 (cl-count field actual :test #'equal))
        (error "%s requires exactly one %s field" label field))))
  data)

(defun chat-timer--validate (timer)
  "Validate and return durable TIMER."
  (unless (chat-runtime-timer-p timer)
    (error "Not a runtime timer: %S" timer))
  (dolist (value (list (chat-runtime-timer-id timer)
                       (chat-runtime-timer-owner-task-id timer)
                       (chat-runtime-timer-owner-run-id timer)))
    (unless (and (stringp value) (not (string-empty-p value)))
      (error "Timer identity fields must be non-empty text")))
  (unless (or (null (chat-runtime-timer-session-id timer))
              (stringp (chat-runtime-timer-session-id timer)))
    (error "Timer session id must be text or nil"))
  (unless (and (integerp (chat-runtime-timer-run-revision timer))
               (>= (chat-runtime-timer-run-revision timer) 0))
    (error "Timer run revision must be a non-negative integer"))
  (unless (and (integerp (chat-runtime-timer-revision timer))
               (> (chat-runtime-timer-revision timer) 0))
    (error "Timer revision must be a positive integer"))
  (unless (and (integerp (chat-runtime-timer-deadline-ms timer))
               (> (chat-runtime-timer-deadline-ms timer) 0))
    (error "Timer deadline must be positive Unix milliseconds"))
  (unless (memq (chat-runtime-timer-continuation-kind timer)
                '(await callback))
    (error "Timer continuation kind must be await or callback"))
  (unless (memq (chat-runtime-timer-status timer) chat-timer-statuses)
    (error "Unknown timer status: %S" (chat-runtime-timer-status timer)))
  (when (eq (chat-runtime-timer-continuation-kind timer) 'await)
    (unless (and (stringp (chat-runtime-timer-target-task-id timer))
                 (not (string-empty-p
                       (chat-runtime-timer-target-task-id timer))))
      (error "Await timer requires a target task id")))
  (when (eq (chat-runtime-timer-continuation-kind timer) 'callback)
    (unless (and (listp (chat-runtime-timer-descriptor timer))
                 (chat-timer--descriptor-type
                  (chat-runtime-timer-descriptor timer))
                 (chat-timer--json-safe-p
                  (chat-runtime-timer-descriptor timer)))
      (error "Callback timer requires a typed JSON descriptor")))
  timer)

(defun chat-timer--to-json (timer)
  "Return JSON-friendly durable data for TIMER."
  `((id . ,(chat-runtime-timer-id timer))
    (sessionId . ,(chat-runtime-timer-session-id timer))
    (ownerTaskId . ,(chat-runtime-timer-owner-task-id timer))
    (ownerRunId . ,(chat-runtime-timer-owner-run-id timer))
    (runRevision . ,(chat-runtime-timer-run-revision timer))
    (targetTaskId . ,(chat-runtime-timer-target-task-id timer))
    (continuationKind . ,(symbol-name
                          (chat-runtime-timer-continuation-kind timer)))
    (descriptor . ,(chat-runtime-timer-descriptor timer))
    (deadlineMs . ,(chat-runtime-timer-deadline-ms timer))
    (createdAtMs . ,(chat-runtime-timer-created-at-ms timer))
    (createdMonotonicMs . ,(chat-runtime-timer-created-monotonic-ms timer))
    (revision . ,(chat-runtime-timer-revision timer))
    (status . ,(symbol-name (chat-runtime-timer-status timer)))
    (eventId . ,(chat-runtime-timer-event-id timer))
    (firedAtMs . ,(chat-runtime-timer-fired-at-ms timer))
    (latenessMs . ,(chat-runtime-timer-lateness-ms timer))
    (reason . ,(and (chat-runtime-timer-reason timer)
                    (symbol-name (chat-runtime-timer-reason timer))))
    (dispatchState . ,(and (chat-runtime-timer-dispatch-state timer)
                           (symbol-name
                            (chat-runtime-timer-dispatch-state timer))))
    (dispatchAttempts . ,(or (chat-runtime-timer-dispatch-attempts timer) 0))
    (deliveredEventIds . ,(vconcat
                           (chat-runtime-timer-delivered-event-ids timer)))
    (error . ,(chat-runtime-timer-error timer))
    (clockDiscontinuity . ,(chat-runtime-timer-clock-discontinuity timer))))

(defun chat-timer--symbol (value)
  "Return VALUE as a symbol, or nil."
  (cond ((symbolp value) value)
        ((and (stringp value) (not (string-empty-p value))) (intern value))
        (t nil)))

(defun chat-timer--from-json (data)
  "Return a durable timer parsed from DATA."
  (chat-timer--validate-fields data chat-timer-record-fields "timer record")
  (chat-timer--validate
   (chat-runtime-timer-create
    :id (alist-get 'id data)
    :session-id (alist-get 'sessionId data)
    :owner-task-id (alist-get 'ownerTaskId data)
    :owner-run-id (alist-get 'ownerRunId data)
    :run-revision (or (alist-get 'runRevision data) 0)
    :target-task-id (alist-get 'targetTaskId data)
    :continuation-kind (chat-timer--symbol
                        (alist-get 'continuationKind data))
    :descriptor (alist-get 'descriptor data)
    :deadline-ms (alist-get 'deadlineMs data)
    :created-at-ms (alist-get 'createdAtMs data)
    :created-monotonic-ms (alist-get 'createdMonotonicMs data)
    :revision (or (alist-get 'revision data) 0)
    :status (chat-timer--symbol (alist-get 'status data))
    :event-id (alist-get 'eventId data)
    :fired-at-ms (alist-get 'firedAtMs data)
    :lateness-ms (alist-get 'latenessMs data)
    :reason (chat-timer--symbol (alist-get 'reason data))
    :dispatch-state (chat-timer--symbol (alist-get 'dispatchState data))
    :dispatch-attempts (or (alist-get 'dispatchAttempts data) 0)
    :delivered-event-ids (append (alist-get 'deliveredEventIds data) nil)
    :error (alist-get 'error data)
    :clock-discontinuity (alist-get 'clockDiscontinuity data))))

(defun chat-timer-save ()
  "Atomically persist all durable timer state."
  (make-directory chat-timer-directory t)
  (let* ((target (chat-timer--state-file))
         (temp (make-temp-file
                (expand-file-name ".timers-" chat-timer-directory)))
         timers)
    (unwind-protect
        (progn
          (maphash (lambda (_id timer) (push timer timers))
                   chat-timer--registry)
          (setq timers
                (sort timers
                      (lambda (left right)
                        (string< (chat-runtime-timer-id left)
                                 (chat-runtime-timer-id right)))))
          (with-temp-file temp
            (insert
             (json-encode
              `((timers . ,(mapcar #'chat-timer--to-json timers))))))
          (rename-file temp target t))
      (when (file-exists-p temp)
        (delete-file temp))))
  t)

(defun chat-timer--maybe-save ()
  "Persist timer state when automatic saving is enabled."
  (when chat-timer-auto-save
    (chat-timer-save)))

(defun chat-timer-get (id)
  "Return durable timer ID, or nil."
  (unless chat-timer--loaded-p
    (chat-timer-load))
  (gethash id chat-timer--registry))

(defun chat-timer-list (&optional session-id)
  "Return timers in stable order, optionally limited to SESSION-ID."
  (unless chat-timer--loaded-p
    (chat-timer-load))
  (let (timers)
    (maphash
     (lambda (_id timer)
       (when (or (null session-id)
                 (equal session-id (chat-runtime-timer-session-id timer)))
         (push timer timers)))
     chat-timer--registry)
    (sort timers
          (lambda (left right)
            (string< (chat-runtime-timer-id left)
                     (chat-runtime-timer-id right))))))

(defun chat-timer-ui-projection (session-or-id)
  "Return a bounded unresolved-timer projection for SESSION-OR-ID."
  (let* ((session-id (if (stringp session-or-id)
                         session-or-id
                       (chat-session-id session-or-id)))
         (timers
          (sort
           (seq-filter
            (lambda (timer)
              (memq (chat-runtime-timer-status timer) '(armed fired failed)))
            (chat-timer-list session-id))
           (lambda (left right)
             (let ((left-deadline (chat-runtime-timer-deadline-ms left))
                   (right-deadline (chat-runtime-timer-deadline-ms right)))
               (if (= left-deadline right-deadline)
                   (string< (chat-runtime-timer-id left)
                            (chat-runtime-timer-id right))
                 (< left-deadline right-deadline))))))
         (count (length timers)))
    (when (> count 0)
      (list :count count
            :active (seq-count
                     (lambda (timer)
                       (eq (chat-runtime-timer-status timer) 'armed))
                     timers)
            :attention (seq-count
                        (lambda (timer)
                          (memq (chat-runtime-timer-status timer)
                                '(fired failed)))
                        timers)
            :timers (seq-take timers chat-timer-ui-limit)
            :omitted (max 0 (- count chat-timer-ui-limit))))))

(defun chat-timer--event (timer type &optional extra)
  "Commit TYPE for TIMER with optional EXTRA payload and return the event."
  (let ((event
         (chat-event-create
          :id (and (eq type 'timer-fired)
                   (chat-runtime-timer-event-id timer))
          :type type
          :session-id (chat-runtime-timer-session-id timer)
          :task-id (chat-runtime-timer-owner-task-id timer)
          :source 'timer
          :subject timer
          :payload
          (append
           `((timer_id . ,(chat-runtime-timer-id timer))
             (owner_run_id . ,(chat-runtime-timer-owner-run-id timer))
             (run_revision . ,(chat-runtime-timer-run-revision timer))
             (continuation_kind . ,(symbol-name
                                     (chat-runtime-timer-continuation-kind
                                      timer)))
             (status . ,(symbol-name (chat-runtime-timer-status timer)))
             (deadline_ms . ,(chat-runtime-timer-deadline-ms timer)))
           extra))))
    (chat-event-publish event)
    event))

(defun chat-timer--cancel-live-handle (id)
  "Cancel and remove the live deadline handle for timer ID."
  (when-let* ((handle (gethash id chat-timer--live-handles)))
    (remhash id chat-timer--live-handles)
    (ignore-errors (funcall chat-timer-cancel-function handle))))

(defun chat-timer--armed-await-count ()
  "Return the number of currently armed await timers."
  (let ((count 0))
    (maphash
     (lambda (_id timer)
       (when (and (eq (chat-runtime-timer-status timer) 'armed)
                  (eq (chat-runtime-timer-continuation-kind timer) 'await))
         (cl-incf count)))
     chat-timer--registry)
    count))

(defun chat-timer--heartbeat ()
  "Emit one aggregate heartbeat and schedule another only when needed."
  (setq chat-timer--heartbeat-handle nil)
  (let ((count (chat-timer--armed-await-count)))
    (when (> count 0)
      (chat-event-emit 'timer-heartbeat
                       :source 'timer
                       :payload `((waiting_count . ,count)))
      (chat-timer--ensure-heartbeat))))

(defun chat-timer--ensure-heartbeat ()
  "Keep exactly one aggregate heartbeat live while awaiters are armed."
  (when (and (null chat-timer--heartbeat-handle)
             (numberp chat-timer-heartbeat-interval)
             (> chat-timer-heartbeat-interval 0)
             (> (chat-timer--armed-await-count) 0))
    (setq chat-timer--heartbeat-handle
          (funcall chat-timer-schedule-function
                   chat-timer-heartbeat-interval
                   #'chat-timer--heartbeat))))

(defun chat-timer--maybe-stop-heartbeat ()
  "Stop the aggregate heartbeat when no await timer remains armed."
  (when (and chat-timer--heartbeat-handle
             (zerop (chat-timer--armed-await-count)))
    (ignore-errors
      (funcall chat-timer-cancel-function chat-timer--heartbeat-handle))
    (setq chat-timer--heartbeat-handle nil)))

(defun chat-timer--owner-current-p (timer)
  "Return non-nil when TIMER still belongs to its nonterminal owner."
  (when-let* ((task (chat-task-get
                    (chat-runtime-timer-owner-task-id timer))))
    (and (not (chat-task-terminal-p task))
         (let ((payload (chat-task-payload task)))
           (equal (alist-get 'runId payload)
                  (chat-runtime-timer-owner-run-id timer))))))

(defun chat-timer--mark-owner-needs-attention (timer)
  "Make a fired await TIMER recoverable when no live continuation exists."
  (when-let* ((task (chat-task-get
                    (chat-runtime-timer-owner-task-id timer))))
    (when (eq (chat-task-status task) 'waiting)
      (chat-task-transition
       task 'needs-attention
       :checkpoint
       `((kind . "timer-fired")
         (timerId . ,(chat-runtime-timer-id timer))
         (eventId . ,(chat-runtime-timer-event-id timer))
         (reason . ,(symbol-name (chat-runtime-timer-reason timer)))
         (targetTaskId . ,(chat-runtime-timer-target-task-id timer)))))))

(defun chat-timer--dispatch-await (timer event)
  "Resume TIMER's live await continuation after committed EVENT."
  (let* ((id (chat-runtime-timer-id timer))
         (entry (gethash id chat-timer--live-await-callbacks))
         (success (plist-get entry :success)))
    (remhash id chat-timer--live-await-callbacks)
    (if (and success (chat-timer--owner-current-p timer))
        (condition-case err
            (progn
              (setf (chat-runtime-timer-dispatch-state timer) 'dispatching
                    (chat-runtime-timer-dispatch-attempts timer)
                    (1+ (or (chat-runtime-timer-dispatch-attempts timer) 0)))
              (chat-timer--maybe-save)
              (when-let* ((task (chat-task-get
                                (chat-runtime-timer-owner-task-id timer))))
                (when (eq (chat-task-status task) 'waiting)
                  (chat-task-transition task 'running :checkpoint nil)))
              (funcall success timer event)
              (push (chat-event-id event)
                    (chat-runtime-timer-delivered-event-ids timer))
              (setf (chat-runtime-timer-status timer) 'delivered
                    (chat-runtime-timer-dispatch-state timer) 'delivered
                    (chat-runtime-timer-error timer) nil)
              (chat-timer--maybe-save)
              (chat-timer--event timer 'timer-delivered
                                 `((event_id . ,(chat-event-id event)))))
          (error
           (setf (chat-runtime-timer-status timer) 'failed
                 (chat-runtime-timer-error timer) (error-message-string err)
                 (chat-runtime-timer-dispatch-state timer) 'failed)
           (chat-timer--maybe-save)
           (chat-timer--event
            timer 'timer-callback-failed
            `((event_id . ,(chat-event-id event))
              (error . ,(chat-runtime-timer-error timer))))
           (when-let* ((error-callback (plist-get entry :error)))
             (funcall error-callback (chat-runtime-timer-error timer)))))
      (chat-timer--mark-owner-needs-attention timer))))

(defun chat-timer--dispatch-callback (timer event)
  "Dispatch TIMER's typed callback after committed EVENT."
  (let* ((descriptor (chat-runtime-timer-descriptor timer))
         (type (chat-timer--descriptor-type descriptor))
         (handler (and type (gethash type
                                    chat-timer--continuation-handlers)))
         (event-id (chat-event-id event)))
    (when (and handler
               (not (member event-id
                            (chat-runtime-timer-delivered-event-ids timer))))
      (setf (chat-runtime-timer-dispatch-state timer) 'dispatching
            (chat-runtime-timer-dispatch-attempts timer)
            (1+ (or (chat-runtime-timer-dispatch-attempts timer) 0)))
      (chat-timer--maybe-save)
      (condition-case err
          (progn
            (funcall handler descriptor event-id timer)
            (push event-id
                  (chat-runtime-timer-delivered-event-ids timer))
            (setf (chat-runtime-timer-status timer) 'delivered
                  (chat-runtime-timer-dispatch-state timer) 'delivered
                  (chat-runtime-timer-error timer) nil)
            (chat-timer--maybe-save)
            (chat-timer--event timer 'timer-delivered
                               `((event_id . ,event-id))))
        (error
         (setf (chat-runtime-timer-status timer) 'failed
               (chat-runtime-timer-dispatch-state timer) 'failed
               (chat-runtime-timer-error timer) (error-message-string err))
         (chat-timer--maybe-save)
         (chat-timer--event
          timer 'timer-callback-failed
          `((event_id . ,event-id)
            (callback_type . ,(symbol-name type))
            (error . ,(chat-runtime-timer-error timer)))))))))

(defun chat-timer-fire (id expected-revision reason)
  "Fire timer ID at EXPECTED-REVISION for REASON exactly once.

Return the timer on the winning transition and nil for a stale callback."
  (let ((timer (chat-timer-get id)))
    (when (and timer
               (eq (chat-runtime-timer-status timer) 'armed)
               (= expected-revision (chat-runtime-timer-revision timer)))
      (if (not (chat-timer--owner-current-p timer))
          (chat-timer-cancel id expected-revision 'owner-terminal)
        (let* ((now (chat-timer--now-ms))
               (event-id (format "timer-event-%s-%d"
                                 id expected-revision)))
          (chat-timer--cancel-live-handle id)
          (setf (chat-runtime-timer-status timer) 'fired
                (chat-runtime-timer-reason timer) reason
                (chat-runtime-timer-fired-at-ms timer) now
                (chat-runtime-timer-lateness-ms timer)
                (max 0 (- now (chat-runtime-timer-deadline-ms timer)))
                (chat-runtime-timer-event-id timer) event-id
                (chat-runtime-timer-dispatch-state timer) 'pending
                (chat-runtime-timer-revision timer) (1+ expected-revision))
          (chat-timer--maybe-save)
          (let ((event
                 (chat-timer--event
                  timer 'timer-fired
                  (delq nil
                        `((event_id . ,event-id)
                          (reason . ,(symbol-name reason))
                          (target_task_id
                           . ,(chat-runtime-timer-target-task-id timer))
                          (lateness_ms
                           . ,(chat-runtime-timer-lateness-ms timer))
                          (clock_discontinuity
                           . ,(chat-runtime-timer-clock-discontinuity
                               timer)))))))
            (pcase (chat-runtime-timer-continuation-kind timer)
              ('await (chat-timer--dispatch-await timer event))
              ('callback (chat-timer--dispatch-callback timer event))))
          (chat-timer--maybe-stop-heartbeat)
          timer)))))

(defun chat-timer--deadline-fired (id revision)
  "Handle live deadline callback for timer ID and REVISION."
  (chat-timer-fire id revision 'deadline))

(defun chat-timer--arm (timer)
  "Arm live deadline for durable TIMER."
  (let* ((id (chat-runtime-timer-id timer))
         (revision (chat-runtime-timer-revision timer))
         (delay (max 0 (/ (- (chat-runtime-timer-deadline-ms timer)
                              (chat-timer--now-ms))
                           1000.0)))
         (handle (funcall chat-timer-schedule-function
                          delay #'chat-timer--deadline-fired id revision)))
    (puthash id handle chat-timer--live-handles)
    (chat-timer--ensure-heartbeat)
    timer))

(cl-defun chat-timer-create-await
    (&key session-id owner-task-id owner-run-id run-revision target-task-id
          deadline-ms success error)
  "Create and arm one durable await timer.

SUCCESS receives TIMER and its committed fire EVENT.  ERROR receives text.
Both are live callbacks and are never serialized."
  (let* ((now (chat-timer--now-ms))
         (timer
          (chat-timer--validate
           (chat-runtime-timer-create
            :id (chat-timer--new-id)
            :session-id session-id
            :owner-task-id owner-task-id
            :owner-run-id owner-run-id
            :run-revision run-revision
            :target-task-id target-task-id
            :continuation-kind 'await
            :deadline-ms deadline-ms
            :created-at-ms now
            :created-monotonic-ms (chat-timer--monotonic-ms)))))
    (puthash (chat-runtime-timer-id timer) timer chat-timer--registry)
    (puthash (chat-runtime-timer-id timer)
             (list :success success :error error)
             chat-timer--live-await-callbacks)
    (chat-timer--maybe-save)
    (chat-timer--event timer 'timer-armed
                       `((target_task_id . ,target-task-id)))
    (chat-timer--arm timer)))

(cl-defun chat-timer-create-callback
    (&key session-id owner-task-id owner-run-id run-revision deadline-ms
          descriptor)
  "Create and arm one durable typed callback timer."
  (let* ((now (chat-timer--now-ms))
         (timer
          (chat-timer--validate
           (chat-runtime-timer-create
            :id (chat-timer--new-id)
            :session-id session-id
            :owner-task-id owner-task-id
            :owner-run-id owner-run-id
            :run-revision run-revision
            :continuation-kind 'callback
            :descriptor (copy-tree descriptor)
            :deadline-ms deadline-ms
            :created-at-ms now
            :created-monotonic-ms (chat-timer--monotonic-ms)))))
    (puthash (chat-runtime-timer-id timer) timer chat-timer--registry)
    (chat-timer--maybe-save)
    (chat-timer--event
     timer 'timer-armed
     `((callback_type . ,(symbol-name
                          (chat-timer--descriptor-type descriptor)))))
    (chat-timer--arm timer)))

(defun chat-timer-cancel (id &optional expected-revision reason)
  "Cancel timer ID when EXPECTED-REVISION still matches.

Return the timer on the winning transition and nil for a stale callback."
  (let ((timer (chat-timer-get id)))
    (when (and timer
               (eq (chat-runtime-timer-status timer) 'armed)
               (or (null expected-revision)
                   (= expected-revision
                      (chat-runtime-timer-revision timer))))
      (let ((revision (chat-runtime-timer-revision timer)))
        (chat-timer--cancel-live-handle id)
        (remhash id chat-timer--live-await-callbacks)
        (setf (chat-runtime-timer-status timer) 'canceled
              (chat-runtime-timer-reason timer) (or reason 'canceled)
              (chat-runtime-timer-revision timer) (1+ revision))
        (chat-timer--maybe-save)
        (chat-timer--event
         timer 'timer-canceled
         `((reason . ,(symbol-name (chat-runtime-timer-reason timer)))))
        (chat-timer--maybe-stop-heartbeat)
        timer))))

(defun chat-timer-notify-target (target-task-id)
  "Fire every armed waiter for terminal TARGET-TASK-ID."
  (dolist (timer (chat-timer-list))
    (when (and (eq (chat-runtime-timer-status timer) 'armed)
               (eq (chat-runtime-timer-continuation-kind timer) 'await)
               (equal target-task-id
                      (chat-runtime-timer-target-task-id timer)))
      (chat-timer-fire (chat-runtime-timer-id timer)
                       (chat-runtime-timer-revision timer)
                       'target-terminal))))

(defun chat-timer-cancel-owner (owner-task-id &optional reason)
  "Cancel all armed timers owned by OWNER-TASK-ID."
  (dolist (timer (chat-timer-list))
    (when (and (eq (chat-runtime-timer-status timer) 'armed)
               (equal owner-task-id
                      (chat-runtime-timer-owner-task-id timer)))
      (chat-timer-cancel (chat-runtime-timer-id timer)
                         (chat-runtime-timer-revision timer)
                         (or reason 'owner-terminal)))))

(defun chat-timer--observe-task-event (event)
  "Cancel timer ownership after terminal task EVENT."
  (when (eq (chat-event-type event) 'task-ended)
    (when-let* ((task-id (chat-event-task-id event)))
      (chat-timer-cancel-owner task-id 'owner-terminal))))

(defun chat-timer-install ()
  "Install timer lifecycle observation once."
  (unless (memq #'chat-timer--observe-task-event
                chat-event-observer-functions)
    (chat-event-add-observer #'chat-timer--observe-task-event))
  (setq chat-timer--installed-p t)
  t)

(defun chat-timer-register-continuation-handler (type function)
  "Register typed callback FUNCTION for descriptor TYPE.

FUNCTION receives DESCRIPTOR, EVENT-ID and TIMER.  EVENT-ID is the mandatory
idempotency key.  Pending committed callbacks of TYPE are retried with the same
event id after registration."
  (unless (and (symbolp type) (functionp function))
    (error "Timer callback handler needs a symbol and function"))
  (puthash type function chat-timer--continuation-handlers)
  (dolist (timer (chat-timer-list))
    (when (and (eq (chat-runtime-timer-continuation-kind timer) 'callback)
               (memq (chat-runtime-timer-dispatch-state timer)
                     '(pending dispatching))
               (equal type
                      (chat-timer--descriptor-type
                       (chat-runtime-timer-descriptor timer)))
               (chat-runtime-timer-event-id timer))
      (chat-timer--dispatch-callback
       timer
       (chat-event-create :id (chat-runtime-timer-event-id timer)
                          :type 'timer-fired))))
  function)

(defun chat-timer-load ()
  "Load timers, rearm future deadlines and reconcile overdue intent.

A store this version cannot read is set aside and reported instead of
signalling.  This runs while the package is loading, and a timer file must not
be able to decide whether the editor gets its chat client at all."
  (let (live-ids)
    (maphash (lambda (id _handle) (push id live-ids))
             chat-timer--live-handles)
    (dolist (id live-ids)
      (chat-timer--cancel-live-handle id)))
  (clrhash chat-timer--live-handles)
  (clrhash chat-timer--live-await-callbacks)
  (clrhash chat-timer--registry)
  (let ((file (chat-timer--state-file)))
    (when (file-exists-p file)
      (condition-case err
          (with-temp-buffer
            (insert-file-contents file)
            (let ((data (json-parse-buffer
                         :object-type 'alist :array-type 'list
                         :null-object nil :false-object :json-false)))
              (chat-timer--validate-fields data chat-timer-store-fields
                                           "timer store")
              (dolist (entry (alist-get 'timers data))
                (let ((timer (chat-timer--from-json entry)))
                  (puthash (chat-runtime-timer-id timer) timer
                           chat-timer--registry)))))
        (error
         ;; Rebuildable state: a timer's owner keeps its own durable intent,
         ;; and a callback that cannot be read cannot be trusted anyway.
         (clrhash chat-timer--registry)
         (chat-durable-state-quarantine file "timer store"
                                        (error-message-string err)))))
    (setq chat-timer--loaded-p t)
    (let ((now (chat-timer--now-ms)))
      (dolist (timer (chat-timer-list))
        (cond
         ((and (eq (chat-runtime-timer-status timer) 'armed)
               (< now (or (chat-runtime-timer-created-at-ms timer) now)))
          (setf (chat-runtime-timer-clock-discontinuity timer)
                "wall-clock-before-creation")
          (chat-timer--arm timer))
         ((eq (chat-runtime-timer-status timer) 'armed)
          (if (<= (chat-runtime-timer-deadline-ms timer) now)
              (chat-timer-fire (chat-runtime-timer-id timer)
                               (chat-runtime-timer-revision timer)
                               'overdue)
            (chat-timer--arm timer)))
         ((and (eq (chat-runtime-timer-continuation-kind timer) 'callback)
               (memq (chat-runtime-timer-dispatch-state timer)
                     '(pending dispatching))
               (chat-runtime-timer-event-id timer))
          (when-let* ((handler
                      (gethash
                       (chat-timer--descriptor-type
                        (chat-runtime-timer-descriptor timer))
                       chat-timer--continuation-handlers)))
            (ignore handler)
            (chat-timer--dispatch-callback
             timer
             (chat-event-create :id (chat-runtime-timer-event-id timer)
                                :type 'timer-fired))))
         ((and (eq (chat-runtime-timer-continuation-kind timer) 'await)
               (eq (chat-runtime-timer-status timer) 'fired)
               (chat-runtime-timer-event-id timer))
          (chat-timer--mark-owner-needs-attention timer)))))
    (chat-timer--maybe-save)
    (chat-timer--ensure-heartbeat)
    (hash-table-count chat-timer--registry)))

(defun chat-timer-reset-runtime ()
  "Cancel timer-owned live resources and clear in-memory state."
  (let (live-ids)
    (maphash (lambda (id _handle) (push id live-ids))
             chat-timer--live-handles)
    (dolist (id live-ids)
      (chat-timer--cancel-live-handle id)))
  (when chat-timer--heartbeat-handle
    (ignore-errors
      (funcall chat-timer-cancel-function chat-timer--heartbeat-handle)))
  (setq chat-timer--heartbeat-handle nil
        chat-timer--loaded-p t)
  (clrhash chat-timer--live-handles)
  (clrhash chat-timer--live-await-callbacks)
  (clrhash chat-timer--registry)
  t)

(provide 'chat-timer)
;;; chat-timer.el ends here
