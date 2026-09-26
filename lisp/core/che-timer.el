;;; che-timer.el --- Durable Agent timers and waiters -*- lexical-binding: t; -*-

;; Copyright (C) 2026 che contributors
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
(require 'che-event)
(require 'che-session)
(require 'che-task)
(require 'che-durable-state)

(defgroup che-timer nil
  "Durable Agent timers and task waiters."
  :group 'chat)

(defconst che-timer-statuses '(armed fired delivered canceled failed)
  "Canonical durable timer states.")

(defconst che-timer-store-fields '(timers)
  "Exact fields in the durable timer store.")

(defconst che-timer-record-fields
  '(id sessionId ownerTaskId ownerRunId runRevision targetTaskId
       continuationKind descriptor deadlineMs createdAtMs createdMonotonicMs
       revision status eventId firedAtMs latenessMs reason dispatchState
       dispatchAttempts deliveredEventIds error clockDiscontinuity)
  "Exact fields in one durable timer record.")

(defcustom che-timer-directory (expand-file-name "~/.che/timers/")
  "Directory containing the durable timer registry."
  :type 'directory
  :group 'che-timer)

(defcustom che-timer-heartbeat-interval 15
  "Seconds between aggregate waiting heartbeats, or nil to disable them.

There is one live heartbeat timer for the registry, never one per waiter."
  :type '(choice (const :tag "Disabled" nil) number)
  :group 'che-timer)

(defcustom che-timer-auto-save t
  "Whether timer mutations atomically update the durable registry."
  :type 'boolean
  :group 'che-timer)

(defcustom che-timer-ui-limit 10
  "Maximum unresolved timers exposed in one UI projection."
  :type 'integer
  :group 'che-timer)

(define-error 'che-timer-invalid-transition "Invalid timer transition")
(define-error 'che-timer-stale-revision "Stale timer revision")

(cl-defstruct
    (che-runtime-timer
     (:constructor
      che-runtime-timer-create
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

(defvar che-timer--registry (make-hash-table :test 'equal)
  "Durable timers keyed by id.")

(defvar che-timer--live-handles (make-hash-table :test 'equal)
  "Live Emacs deadline handles keyed by durable timer id.")

(defvar che-timer--live-await-callbacks (make-hash-table :test 'equal)
  "Live await continuation callbacks keyed by durable timer id.")

(defvar che-timer--continuation-handlers (make-hash-table :test 'eq)
  "Typed callback handlers keyed by descriptor type.")

(defvar che-timer--loaded-p nil
  "Whether the durable timer registry has been loaded.")

(defvar che-timer--heartbeat-handle nil
  "The single live aggregate heartbeat timer.")

(defvar che-timer--installed-p nil
  "Whether task lifecycle observation has been installed.")

(defvar che-timer-now-function
  (lambda () (round (* 1000 (float-time))))
  "Function returning wall-clock Unix milliseconds.")

(defvar che-timer-monotonic-function
  (lambda ()
    (let ((elapsed (alist-get 'etime (process-attributes (emacs-pid)))))
      (if elapsed
          (round (* 1000 (float-time elapsed)))
        (round (* 1000 (float-time))))))
  "Function returning best-available elapsed in-process milliseconds.

Emacs timers provide elapsed in-process scheduling.  This value is recorded
only for diagnostics and is never compared across Emacs processes.  The wall
clock fallback is used only when the host cannot report process elapsed time.")

(defvar che-timer-schedule-function
  (lambda (delay function &rest args)
    (apply #'run-at-time delay nil function args))
  "Function used to schedule one-shot live callbacks.")

(defvar che-timer-cancel-function #'cancel-timer
  "Function used to cancel one live timer handle.")

(defun che-timer--now-ms ()
  "Return current wall-clock milliseconds."
  (funcall che-timer-now-function))

(defun che-timer--monotonic-ms ()
  "Return current in-process monotonic milliseconds."
  (funcall che-timer-monotonic-function))

(defun che-timer--new-id ()
  "Return a fresh durable timer id."
  (che-session-new-message-id "timer"))

(defun che-timer--state-file ()
  "Return the durable timer registry file."
  (expand-file-name "timers.json" che-timer-directory))

(defun che-timer--json-safe-p (value)
  "Return non-nil when VALUE contains only persistable JSON data."
  (cond
   ((or (null value) (stringp value) (numberp value)
        (eq value t) (eq value :json-false)) t)
   ((vectorp value)
    (seq-every-p #'che-timer--json-safe-p (append value nil)))
   ((consp value)
    (and (seq-every-p
          (lambda (entry)
            (if (consp entry)
                (and (or (symbolp (car entry)) (stringp (car entry)))
                     (che-timer--json-safe-p (cdr entry)))
              (che-timer--json-safe-p entry)))
          value)))
   (t nil)))

(defun che-timer--descriptor-type (descriptor)
  "Return callback type symbol from DESCRIPTOR, or nil."
  (let ((value (or (alist-get 'type descriptor)
                   (alist-get "type" descriptor nil nil #'equal))))
    (cond ((symbolp value) value)
          ((and (stringp value) (not (string-empty-p value))) (intern value))
          (t nil))))

(defun che-timer--validate-fields (data expected label)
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

(defun che-timer--validate (timer)
  "Validate and return durable TIMER."
  (unless (che-runtime-timer-p timer)
    (error "Not a runtime timer: %S" timer))
  (dolist (value (list (che-runtime-timer-id timer)
                       (che-runtime-timer-owner-task-id timer)
                       (che-runtime-timer-owner-run-id timer)))
    (unless (and (stringp value) (not (string-empty-p value)))
      (error "Timer identity fields must be non-empty text")))
  (unless (or (null (che-runtime-timer-session-id timer))
              (stringp (che-runtime-timer-session-id timer)))
    (error "Timer session id must be text or nil"))
  (unless (and (integerp (che-runtime-timer-run-revision timer))
               (>= (che-runtime-timer-run-revision timer) 0))
    (error "Timer run revision must be a non-negative integer"))
  (unless (and (integerp (che-runtime-timer-revision timer))
               (> (che-runtime-timer-revision timer) 0))
    (error "Timer revision must be a positive integer"))
  (unless (and (integerp (che-runtime-timer-deadline-ms timer))
               (> (che-runtime-timer-deadline-ms timer) 0))
    (error "Timer deadline must be positive Unix milliseconds"))
  (unless (memq (che-runtime-timer-continuation-kind timer)
                '(await callback))
    (error "Timer continuation kind must be await or callback"))
  (unless (memq (che-runtime-timer-status timer) che-timer-statuses)
    (error "Unknown timer status: %S" (che-runtime-timer-status timer)))
  (when (eq (che-runtime-timer-continuation-kind timer) 'await)
    (unless (and (stringp (che-runtime-timer-target-task-id timer))
                 (not (string-empty-p
                       (che-runtime-timer-target-task-id timer))))
      (error "Await timer requires a target task id")))
  (when (eq (che-runtime-timer-continuation-kind timer) 'callback)
    (unless (and (listp (che-runtime-timer-descriptor timer))
                 (che-timer--descriptor-type
                  (che-runtime-timer-descriptor timer))
                 (che-timer--json-safe-p
                  (che-runtime-timer-descriptor timer)))
      (error "Callback timer requires a typed JSON descriptor")))
  timer)

(defun che-timer--to-json (timer)
  "Return JSON-friendly durable data for TIMER."
  `((id . ,(che-runtime-timer-id timer))
    (sessionId . ,(che-runtime-timer-session-id timer))
    (ownerTaskId . ,(che-runtime-timer-owner-task-id timer))
    (ownerRunId . ,(che-runtime-timer-owner-run-id timer))
    (runRevision . ,(che-runtime-timer-run-revision timer))
    (targetTaskId . ,(che-runtime-timer-target-task-id timer))
    (continuationKind . ,(symbol-name
                          (che-runtime-timer-continuation-kind timer)))
    (descriptor . ,(che-runtime-timer-descriptor timer))
    (deadlineMs . ,(che-runtime-timer-deadline-ms timer))
    (createdAtMs . ,(che-runtime-timer-created-at-ms timer))
    (createdMonotonicMs . ,(che-runtime-timer-created-monotonic-ms timer))
    (revision . ,(che-runtime-timer-revision timer))
    (status . ,(symbol-name (che-runtime-timer-status timer)))
    (eventId . ,(che-runtime-timer-event-id timer))
    (firedAtMs . ,(che-runtime-timer-fired-at-ms timer))
    (latenessMs . ,(che-runtime-timer-lateness-ms timer))
    (reason . ,(and (che-runtime-timer-reason timer)
                    (symbol-name (che-runtime-timer-reason timer))))
    (dispatchState . ,(and (che-runtime-timer-dispatch-state timer)
                           (symbol-name
                            (che-runtime-timer-dispatch-state timer))))
    (dispatchAttempts . ,(or (che-runtime-timer-dispatch-attempts timer) 0))
    (deliveredEventIds . ,(vconcat
                           (che-runtime-timer-delivered-event-ids timer)))
    (error . ,(che-runtime-timer-error timer))
    (clockDiscontinuity . ,(che-runtime-timer-clock-discontinuity timer))))

(defun che-timer--symbol (value)
  "Return VALUE as a symbol, or nil."
  (cond ((symbolp value) value)
        ((and (stringp value) (not (string-empty-p value))) (intern value))
        (t nil)))

(defun che-timer--from-json (data)
  "Return a durable timer parsed from DATA."
  (che-timer--validate-fields data che-timer-record-fields "timer record")
  (che-timer--validate
   (che-runtime-timer-create
    :id (alist-get 'id data)
    :session-id (alist-get 'sessionId data)
    :owner-task-id (alist-get 'ownerTaskId data)
    :owner-run-id (alist-get 'ownerRunId data)
    :run-revision (or (alist-get 'runRevision data) 0)
    :target-task-id (alist-get 'targetTaskId data)
    :continuation-kind (che-timer--symbol
                        (alist-get 'continuationKind data))
    :descriptor (alist-get 'descriptor data)
    :deadline-ms (alist-get 'deadlineMs data)
    :created-at-ms (alist-get 'createdAtMs data)
    :created-monotonic-ms (alist-get 'createdMonotonicMs data)
    :revision (or (alist-get 'revision data) 0)
    :status (che-timer--symbol (alist-get 'status data))
    :event-id (alist-get 'eventId data)
    :fired-at-ms (alist-get 'firedAtMs data)
    :lateness-ms (alist-get 'latenessMs data)
    :reason (che-timer--symbol (alist-get 'reason data))
    :dispatch-state (che-timer--symbol (alist-get 'dispatchState data))
    :dispatch-attempts (or (alist-get 'dispatchAttempts data) 0)
    :delivered-event-ids (append (alist-get 'deliveredEventIds data) nil)
    :error (alist-get 'error data)
    :clock-discontinuity (alist-get 'clockDiscontinuity data))))

(defun che-timer-save ()
  "Atomically persist all durable timer state."
  (make-directory che-timer-directory t)
  (let* ((target (che-timer--state-file))
         (temp (make-temp-file
                (expand-file-name ".timers-" che-timer-directory)))
         timers)
    (unwind-protect
        (progn
          (maphash (lambda (_id timer) (push timer timers))
                   che-timer--registry)
          (setq timers
                (sort timers
                      (lambda (left right)
                        (string< (che-runtime-timer-id left)
                                 (che-runtime-timer-id right)))))
          (with-temp-file temp
            (insert
             (json-encode
              `((timers . ,(mapcar #'che-timer--to-json timers))))))
          (rename-file temp target t))
      (when (file-exists-p temp)
        (delete-file temp))))
  t)

(defun che-timer--maybe-save ()
  "Persist timer state when automatic saving is enabled."
  (when che-timer-auto-save
    (che-timer-save)))

(defun che-timer-get (id)
  "Return durable timer ID, or nil."
  (unless che-timer--loaded-p
    (che-timer-load))
  (gethash id che-timer--registry))

(defun che-timer-list (&optional session-id)
  "Return timers in stable order, optionally limited to SESSION-ID."
  (unless che-timer--loaded-p
    (che-timer-load))
  (let (timers)
    (maphash
     (lambda (_id timer)
       (when (or (null session-id)
                 (equal session-id (che-runtime-timer-session-id timer)))
         (push timer timers)))
     che-timer--registry)
    (sort timers
          (lambda (left right)
            (string< (che-runtime-timer-id left)
                     (che-runtime-timer-id right))))))

(defun che-timer-ui-projection (session-or-id)
  "Return a bounded unresolved-timer projection for SESSION-OR-ID."
  (let* ((session-id (if (stringp session-or-id)
                         session-or-id
                       (che-session-id session-or-id)))
         (timers
          (sort
           (seq-filter
            (lambda (timer)
              (memq (che-runtime-timer-status timer) '(armed fired failed)))
            (che-timer-list session-id))
           (lambda (left right)
             (let ((left-deadline (che-runtime-timer-deadline-ms left))
                   (right-deadline (che-runtime-timer-deadline-ms right)))
               (if (= left-deadline right-deadline)
                   (string< (che-runtime-timer-id left)
                            (che-runtime-timer-id right))
                 (< left-deadline right-deadline))))))
         (count (length timers)))
    (when (> count 0)
      (list :count count
            :active (seq-count
                     (lambda (timer)
                       (eq (che-runtime-timer-status timer) 'armed))
                     timers)
            :attention (seq-count
                        (lambda (timer)
                          (memq (che-runtime-timer-status timer)
                                '(fired failed)))
                        timers)
            :timers (seq-take timers che-timer-ui-limit)
            :omitted (max 0 (- count che-timer-ui-limit))))))

(defun che-timer--event (timer type &optional extra)
  "Commit TYPE for TIMER with optional EXTRA payload and return the event."
  (let ((event
         (che-event-create
          :id (and (eq type 'timer-fired)
                   (che-runtime-timer-event-id timer))
          :type type
          :session-id (che-runtime-timer-session-id timer)
          :task-id (che-runtime-timer-owner-task-id timer)
          :source 'timer
          :subject timer
          :payload
          (append
           `((timer_id . ,(che-runtime-timer-id timer))
             (owner_run_id . ,(che-runtime-timer-owner-run-id timer))
             (run_revision . ,(che-runtime-timer-run-revision timer))
             (continuation_kind . ,(symbol-name
                                     (che-runtime-timer-continuation-kind
                                      timer)))
             (status . ,(symbol-name (che-runtime-timer-status timer)))
             (deadline_ms . ,(che-runtime-timer-deadline-ms timer)))
           extra))))
    (che-event-publish event)
    event))

(defun che-timer--cancel-live-handle (id)
  "Cancel and remove the live deadline handle for timer ID."
  (when-let* ((handle (gethash id che-timer--live-handles)))
    (remhash id che-timer--live-handles)
    (ignore-errors (funcall che-timer-cancel-function handle))))

(defun che-timer--armed-await-count ()
  "Return the number of currently armed await timers."
  (let ((count 0))
    (maphash
     (lambda (_id timer)
       (when (and (eq (che-runtime-timer-status timer) 'armed)
                  (eq (che-runtime-timer-continuation-kind timer) 'await))
         (cl-incf count)))
     che-timer--registry)
    count))

(defun che-timer--heartbeat ()
  "Emit one aggregate heartbeat and schedule another only when needed."
  (setq che-timer--heartbeat-handle nil)
  (let ((count (che-timer--armed-await-count)))
    (when (> count 0)
      (che-event-emit 'timer-heartbeat
                       :source 'timer
                       :payload `((waiting_count . ,count)))
      (che-timer--ensure-heartbeat))))

(defun che-timer--ensure-heartbeat ()
  "Keep exactly one aggregate heartbeat live while awaiters are armed."
  (when (and (null che-timer--heartbeat-handle)
             (numberp che-timer-heartbeat-interval)
             (> che-timer-heartbeat-interval 0)
             (> (che-timer--armed-await-count) 0))
    (setq che-timer--heartbeat-handle
          (funcall che-timer-schedule-function
                   che-timer-heartbeat-interval
                   #'che-timer--heartbeat))))

(defun che-timer--maybe-stop-heartbeat ()
  "Stop the aggregate heartbeat when no await timer remains armed."
  (when (and che-timer--heartbeat-handle
             (zerop (che-timer--armed-await-count)))
    (ignore-errors
      (funcall che-timer-cancel-function che-timer--heartbeat-handle))
    (setq che-timer--heartbeat-handle nil)))

(defun che-timer--owner-current-p (timer)
  "Return non-nil when TIMER still belongs to its nonterminal owner."
  (when-let* ((task (che-task-get
                    (che-runtime-timer-owner-task-id timer))))
    (and (not (che-task-terminal-p task))
         (let ((payload (che-task-payload task)))
           (equal (alist-get 'runId payload)
                  (che-runtime-timer-owner-run-id timer))))))

(defun che-timer--mark-owner-needs-attention (timer)
  "Make a fired await TIMER recoverable when no live continuation exists."
  (when-let* ((task (che-task-get
                    (che-runtime-timer-owner-task-id timer))))
    (when (eq (che-task-status task) 'waiting)
      (che-task-transition
       task 'needs-attention
       :checkpoint
       `((kind . "timer-fired")
         (timerId . ,(che-runtime-timer-id timer))
         (eventId . ,(che-runtime-timer-event-id timer))
         (reason . ,(symbol-name (che-runtime-timer-reason timer)))
         (targetTaskId . ,(che-runtime-timer-target-task-id timer)))))))

(defun che-timer--dispatch-await (timer event)
  "Resume TIMER's live await continuation after committed EVENT."
  (let* ((id (che-runtime-timer-id timer))
         (entry (gethash id che-timer--live-await-callbacks))
         (success (plist-get entry :success)))
    (remhash id che-timer--live-await-callbacks)
    (if (and success (che-timer--owner-current-p timer))
        (condition-case err
            (progn
              (setf (che-runtime-timer-dispatch-state timer) 'dispatching
                    (che-runtime-timer-dispatch-attempts timer)
                    (1+ (or (che-runtime-timer-dispatch-attempts timer) 0)))
              (che-timer--maybe-save)
              (when-let* ((task (che-task-get
                                (che-runtime-timer-owner-task-id timer))))
                (when (eq (che-task-status task) 'waiting)
                  (che-task-transition task 'running :checkpoint nil)))
              (funcall success timer event)
              (push (che-event-id event)
                    (che-runtime-timer-delivered-event-ids timer))
              (setf (che-runtime-timer-status timer) 'delivered
                    (che-runtime-timer-dispatch-state timer) 'delivered
                    (che-runtime-timer-error timer) nil)
              (che-timer--maybe-save)
              (che-timer--event timer 'timer-delivered
                                 `((event_id . ,(che-event-id event)))))
          (error
           (setf (che-runtime-timer-status timer) 'failed
                 (che-runtime-timer-error timer) (error-message-string err)
                 (che-runtime-timer-dispatch-state timer) 'failed)
           (che-timer--maybe-save)
           (che-timer--event
            timer 'timer-callback-failed
            `((event_id . ,(che-event-id event))
              (error . ,(che-runtime-timer-error timer))))
           (when-let* ((error-callback (plist-get entry :error)))
             (funcall error-callback (che-runtime-timer-error timer)))))
      (che-timer--mark-owner-needs-attention timer))))

(defun che-timer--dispatch-callback (timer event)
  "Dispatch TIMER's typed callback after committed EVENT."
  (let* ((descriptor (che-runtime-timer-descriptor timer))
         (type (che-timer--descriptor-type descriptor))
         (handler (and type (gethash type
                                    che-timer--continuation-handlers)))
         (event-id (che-event-id event)))
    (when (and handler
               (not (member event-id
                            (che-runtime-timer-delivered-event-ids timer))))
      (setf (che-runtime-timer-dispatch-state timer) 'dispatching
            (che-runtime-timer-dispatch-attempts timer)
            (1+ (or (che-runtime-timer-dispatch-attempts timer) 0)))
      (che-timer--maybe-save)
      (condition-case err
          (progn
            (funcall handler descriptor event-id timer)
            (push event-id
                  (che-runtime-timer-delivered-event-ids timer))
            (setf (che-runtime-timer-status timer) 'delivered
                  (che-runtime-timer-dispatch-state timer) 'delivered
                  (che-runtime-timer-error timer) nil)
            (che-timer--maybe-save)
            (che-timer--event timer 'timer-delivered
                               `((event_id . ,event-id))))
        (error
         (setf (che-runtime-timer-status timer) 'failed
               (che-runtime-timer-dispatch-state timer) 'failed
               (che-runtime-timer-error timer) (error-message-string err))
         (che-timer--maybe-save)
         (che-timer--event
          timer 'timer-callback-failed
          `((event_id . ,event-id)
            (callback_type . ,(symbol-name type))
            (error . ,(che-runtime-timer-error timer)))))))))

(defun che-timer-fire (id expected-revision reason)
  "Fire timer ID at EXPECTED-REVISION for REASON exactly once.

Return the timer on the winning transition and nil for a stale callback."
  (let ((timer (che-timer-get id)))
    (when (and timer
               (eq (che-runtime-timer-status timer) 'armed)
               (= expected-revision (che-runtime-timer-revision timer)))
      (if (not (che-timer--owner-current-p timer))
          (che-timer-cancel id expected-revision 'owner-terminal)
        (let* ((now (che-timer--now-ms))
               (event-id (format "timer-event-%s-%d"
                                 id expected-revision)))
          (che-timer--cancel-live-handle id)
          (setf (che-runtime-timer-status timer) 'fired
                (che-runtime-timer-reason timer) reason
                (che-runtime-timer-fired-at-ms timer) now
                (che-runtime-timer-lateness-ms timer)
                (max 0 (- now (che-runtime-timer-deadline-ms timer)))
                (che-runtime-timer-event-id timer) event-id
                (che-runtime-timer-dispatch-state timer) 'pending
                (che-runtime-timer-revision timer) (1+ expected-revision))
          (che-timer--maybe-save)
          (let ((event
                 (che-timer--event
                  timer 'timer-fired
                  (delq nil
                        `((event_id . ,event-id)
                          (reason . ,(symbol-name reason))
                          (target_task_id
                           . ,(che-runtime-timer-target-task-id timer))
                          (lateness_ms
                           . ,(che-runtime-timer-lateness-ms timer))
                          (clock_discontinuity
                           . ,(che-runtime-timer-clock-discontinuity
                               timer)))))))
            (pcase (che-runtime-timer-continuation-kind timer)
              ('await (che-timer--dispatch-await timer event))
              ('callback (che-timer--dispatch-callback timer event))))
          (che-timer--maybe-stop-heartbeat)
          timer)))))

(defun che-timer--deadline-fired (id revision)
  "Handle live deadline callback for timer ID and REVISION."
  (che-timer-fire id revision 'deadline))

(defun che-timer--arm (timer)
  "Arm live deadline for durable TIMER."
  (let* ((id (che-runtime-timer-id timer))
         (revision (che-runtime-timer-revision timer))
         (delay (max 0 (/ (- (che-runtime-timer-deadline-ms timer)
                              (che-timer--now-ms))
                           1000.0)))
         (handle (funcall che-timer-schedule-function
                          delay #'che-timer--deadline-fired id revision)))
    (puthash id handle che-timer--live-handles)
    (che-timer--ensure-heartbeat)
    timer))

(cl-defun che-timer-create-await
    (&key session-id owner-task-id owner-run-id run-revision target-task-id
          deadline-ms success error)
  "Create and arm one durable await timer.

SUCCESS receives TIMER and its committed fire EVENT.  ERROR receives text.
Both are live callbacks and are never serialized."
  (let* ((now (che-timer--now-ms))
         (timer
          (che-timer--validate
           (che-runtime-timer-create
            :id (che-timer--new-id)
            :session-id session-id
            :owner-task-id owner-task-id
            :owner-run-id owner-run-id
            :run-revision run-revision
            :target-task-id target-task-id
            :continuation-kind 'await
            :deadline-ms deadline-ms
            :created-at-ms now
            :created-monotonic-ms (che-timer--monotonic-ms)))))
    (puthash (che-runtime-timer-id timer) timer che-timer--registry)
    (puthash (che-runtime-timer-id timer)
             (list :success success :error error)
             che-timer--live-await-callbacks)
    (che-timer--maybe-save)
    (che-timer--event timer 'timer-armed
                       `((target_task_id . ,target-task-id)))
    (che-timer--arm timer)))

(cl-defun che-timer-create-callback
    (&key session-id owner-task-id owner-run-id run-revision deadline-ms
          descriptor)
  "Create and arm one durable typed callback timer."
  (let* ((now (che-timer--now-ms))
         (timer
          (che-timer--validate
           (che-runtime-timer-create
            :id (che-timer--new-id)
            :session-id session-id
            :owner-task-id owner-task-id
            :owner-run-id owner-run-id
            :run-revision run-revision
            :continuation-kind 'callback
            :descriptor (copy-tree descriptor)
            :deadline-ms deadline-ms
            :created-at-ms now
            :created-monotonic-ms (che-timer--monotonic-ms)))))
    (puthash (che-runtime-timer-id timer) timer che-timer--registry)
    (che-timer--maybe-save)
    (che-timer--event
     timer 'timer-armed
     `((callback_type . ,(symbol-name
                          (che-timer--descriptor-type descriptor)))))
    (che-timer--arm timer)))

(defun che-timer-cancel (id &optional expected-revision reason)
  "Cancel timer ID when EXPECTED-REVISION still matches.

Return the timer on the winning transition and nil for a stale callback."
  (let ((timer (che-timer-get id)))
    (when (and timer
               (eq (che-runtime-timer-status timer) 'armed)
               (or (null expected-revision)
                   (= expected-revision
                      (che-runtime-timer-revision timer))))
      (let ((revision (che-runtime-timer-revision timer)))
        (che-timer--cancel-live-handle id)
        (remhash id che-timer--live-await-callbacks)
        (setf (che-runtime-timer-status timer) 'canceled
              (che-runtime-timer-reason timer) (or reason 'canceled)
              (che-runtime-timer-revision timer) (1+ revision))
        (che-timer--maybe-save)
        (che-timer--event
         timer 'timer-canceled
         `((reason . ,(symbol-name (che-runtime-timer-reason timer)))))
        (che-timer--maybe-stop-heartbeat)
        timer))))

(defun che-timer-notify-target (target-task-id)
  "Fire every armed waiter for terminal TARGET-TASK-ID."
  (dolist (timer (che-timer-list))
    (when (and (eq (che-runtime-timer-status timer) 'armed)
               (eq (che-runtime-timer-continuation-kind timer) 'await)
               (equal target-task-id
                      (che-runtime-timer-target-task-id timer)))
      (che-timer-fire (che-runtime-timer-id timer)
                       (che-runtime-timer-revision timer)
                       'target-terminal))))

(defun che-timer-cancel-owner (owner-task-id &optional reason)
  "Cancel all armed timers owned by OWNER-TASK-ID."
  (dolist (timer (che-timer-list))
    (when (and (eq (che-runtime-timer-status timer) 'armed)
               (equal owner-task-id
                      (che-runtime-timer-owner-task-id timer)))
      (che-timer-cancel (che-runtime-timer-id timer)
                         (che-runtime-timer-revision timer)
                         (or reason 'owner-terminal)))))

(defun che-timer--observe-task-event (event)
  "Cancel timer ownership after terminal task EVENT."
  (when (eq (che-event-type event) 'task-ended)
    (when-let* ((task-id (che-event-task-id event)))
      (che-timer-cancel-owner task-id 'owner-terminal))))

(defun che-timer-install ()
  "Install timer lifecycle observation once."
  (unless (memq #'che-timer--observe-task-event
                che-event-observer-functions)
    (che-event-add-observer #'che-timer--observe-task-event))
  (setq che-timer--installed-p t)
  t)

(defun che-timer-register-continuation-handler (type function)
  "Register typed callback FUNCTION for descriptor TYPE.

FUNCTION receives DESCRIPTOR, EVENT-ID and TIMER.  EVENT-ID is the mandatory
idempotency key.  Pending committed callbacks of TYPE are retried with the same
event id after registration."
  (unless (and (symbolp type) (functionp function))
    (error "Timer callback handler needs a symbol and function"))
  (puthash type function che-timer--continuation-handlers)
  (dolist (timer (che-timer-list))
    (when (and (eq (che-runtime-timer-continuation-kind timer) 'callback)
               (memq (che-runtime-timer-dispatch-state timer)
                     '(pending dispatching))
               (equal type
                      (che-timer--descriptor-type
                       (che-runtime-timer-descriptor timer)))
               (che-runtime-timer-event-id timer))
      (che-timer--dispatch-callback
       timer
       (che-event-create :id (che-runtime-timer-event-id timer)
                          :type 'timer-fired))))
  function)

(defun che-timer-load ()
  "Load timers, rearm future deadlines and reconcile overdue intent.

A store this version cannot read is set aside and reported instead of
signalling.  This runs while the package is loading, and a timer file must not
be able to decide whether the editor gets its chat client at all."
  (let (live-ids)
    (maphash (lambda (id _handle) (push id live-ids))
             che-timer--live-handles)
    (dolist (id live-ids)
      (che-timer--cancel-live-handle id)))
  (clrhash che-timer--live-handles)
  (clrhash che-timer--live-await-callbacks)
  (clrhash che-timer--registry)
  (let ((file (che-timer--state-file)))
    (when (file-exists-p file)
      (condition-case err
          (with-temp-buffer
            (insert-file-contents file)
            (let ((data (json-parse-buffer
                         :object-type 'alist :array-type 'list
                         :null-object nil :false-object :json-false)))
              (che-timer--validate-fields data che-timer-store-fields
                                           "timer store")
              (dolist (entry (alist-get 'timers data))
                (let ((timer (che-timer--from-json entry)))
                  (puthash (che-runtime-timer-id timer) timer
                           che-timer--registry)))))
        (error
         ;; Rebuildable state: a timer's owner keeps its own durable intent,
         ;; and a callback that cannot be read cannot be trusted anyway.
         (clrhash che-timer--registry)
         (che-durable-state-quarantine file "timer store"
                                        (error-message-string err)))))
    (setq che-timer--loaded-p t)
    (let ((now (che-timer--now-ms)))
      (dolist (timer (che-timer-list))
        (cond
         ((and (eq (che-runtime-timer-status timer) 'armed)
               (< now (or (che-runtime-timer-created-at-ms timer) now)))
          (setf (che-runtime-timer-clock-discontinuity timer)
                "wall-clock-before-creation")
          (che-timer--arm timer))
         ((eq (che-runtime-timer-status timer) 'armed)
          (if (<= (che-runtime-timer-deadline-ms timer) now)
              (che-timer-fire (che-runtime-timer-id timer)
                               (che-runtime-timer-revision timer)
                               'overdue)
            (che-timer--arm timer)))
         ((and (eq (che-runtime-timer-continuation-kind timer) 'callback)
               (memq (che-runtime-timer-dispatch-state timer)
                     '(pending dispatching))
               (che-runtime-timer-event-id timer))
          (when-let* ((handler
                      (gethash
                       (che-timer--descriptor-type
                        (che-runtime-timer-descriptor timer))
                       che-timer--continuation-handlers)))
            (ignore handler)
            (che-timer--dispatch-callback
             timer
             (che-event-create :id (che-runtime-timer-event-id timer)
                                :type 'timer-fired))))
         ((and (eq (che-runtime-timer-continuation-kind timer) 'await)
               (eq (che-runtime-timer-status timer) 'fired)
               (che-runtime-timer-event-id timer))
          (che-timer--mark-owner-needs-attention timer)))))
    (che-timer--maybe-save)
    (che-timer--ensure-heartbeat)
    (hash-table-count che-timer--registry)))

(defun che-timer-reset-runtime ()
  "Cancel timer-owned live resources and clear in-memory state."
  (let (live-ids)
    (maphash (lambda (id _handle) (push id live-ids))
             che-timer--live-handles)
    (dolist (id live-ids)
      (che-timer--cancel-live-handle id)))
  (when che-timer--heartbeat-handle
    (ignore-errors
      (funcall che-timer-cancel-function che-timer--heartbeat-handle)))
  (setq che-timer--heartbeat-handle nil
        che-timer--loaded-p t)
  (clrhash che-timer--live-handles)
  (clrhash che-timer--live-await-callbacks)
  (clrhash che-timer--registry)
  t)

(provide 'che-timer)
;;; che-timer.el ends here
