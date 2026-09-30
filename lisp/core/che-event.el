;;; che-event.el --- Agent runtime lifecycle events -*- lexical-binding: t; -*-

;; Copyright (C) 2026 che contributors
;; License: 1PL (One Public License) - https://license.pub/1pl/

;;; Commentary:

;; One runtime contract for facts that happen around a session.  Producers
;; publish typed events; synchronous blockers may stop the small set of
;; events that are declared blockable; observers can record or display an
;; event but cannot change the run.
;;
;; The existing session wire remains the durable store.  This module adds
;; identity, provenance and handler outcomes to its envelope instead of
;; creating another log with another reader.

;;; Code:

(require 'cl-lib)
(require 'subr-x)
(require 'che-log)
(require 'che-session-wire)
(require 'che-session)

(defconst che-event-lifecycle-types
  '(session-started session-ended
    turn-start turn-ended turn-failed
    user-prompt-submitted user-prompt-queued
    pre-tool post-tool
    permission-requested permission-resolved
    task-started task-updated task-ended
    timer-armed timer-fired timer-delivered timer-canceled timer-callback-failed
    timer-heartbeat
    closeout-opened closeout-condition-recorded
    requirement-blocked
    subagent-started subagent-ended
    pre-compact post-compact compaction-identity-stale context-budget-updated
    memory-injection notes-index knowledge-index
    presentation-invariant-repaired
    checkpoint-created checkpoint-file-captured checkpoint-updated
    checkpoint-rolled-back
    workspace-created workspace-reconciled workspace-release-refused
    workspace-released workspace-merge-started workspace-merge-completed
    workspace-merge-conflicted
    execution-started execution-ended execution-interrupted
    execution-retry-refused
    run-intervention-opened run-intervention-transitioned
    run-intervention-boundary-reached run-intervention-conflicted
    run-intervention-stopped run-intervention-closed run-intervention-recovered
    run-tool-batch-planned run-tool-call-transitioned
    run-tool-call-reconciled run-tool-batch-recovered
    review-started review-finding review-completed)
  "Canonical lifecycle event types.

Other diagnostic event types may travel through the same bus.  This list
names the stable integration points extensions may rely on.")

(defcustom che-event-blocking-types
  '(user-prompt-submitted pre-tool pre-compact)
  "Lifecycle event types whose blockers are run before publication."
  :type '(repeat symbol)
  :group 'chat)

(defcustom che-event-failure-policies
  '((pre-tool . fail-closed)
    (pre-compact . fail-closed))
  "Failure policy for blockable lifecycle event types.

An omitted type is fail-open.  A policy applies only to a blocker error,
timeout or invalid return value; an explicit block always blocks."
  :type '(alist :key-type symbol
                :value-type (choice (const fail-open) (const fail-closed)))
  :group 'chat)

(defcustom che-event-blocker-timeout 2.0
  "Seconds one lifecycle blocker may take, or nil for no timeout."
  :type '(choice (const :tag "No timeout" nil) number)
  :group 'chat)

(defcustom che-event-reason-max-chars 1024
  "Maximum number of characters kept from a handler reason."
  :type 'integer
  :group 'chat)

(defvar che-event-observer-functions nil
  "Functions called with each published `che-event'.

Observer errors are diagnosed and ignored.  An observer is not an
authorization boundary and must never be able to change the run.")

(defvar che-event-blocker-functions nil
  "Functions called for events in `che-event-blocking-types'.

Each function receives a `che-event' and returns nil, t, `allow',
`continue', or a plist with `:decision'.  Supported decisions are
`allow', `continue', `modify' and `block'.  A modify result may include
`:payload' and `:context'; a block result should include `:reason'.")

(defvar che-event--id-sequence 0
  "Process-local suffix used to make event ids unique within a millisecond.")

(defconst che-event--reserved-wire-context-keys
  '(event_id source turn_id task_id parent_id
    event_decision event_reason event_handler event_failure event_failures)
  "Wire envelope keys owned exclusively by the event runtime.")

(cl-defstruct (che-event
               (:constructor che-event-create)
               (:copier nil))
  "One runtime lifecycle event."
  id
  type
  timestamp-ms
  session-id
  turn-id
  task-id
  parent-id
  source
  payload
  ;; Live object blockers may inspect or replace.  Never persisted.
  subject
  context
  outcome)

(defun che-event--timestamp-ms ()
  "Return the current Unix time in milliseconds."
  (round (* 1000 (float-time))))

(defun che-event--new-id ()
  "Return a fresh process-unique event id."
  (format "event-%d-%d"
          (che-event--timestamp-ms)
          (cl-incf che-event--id-sequence)))

(defun che-event--short-reason (reason)
  "Return REASON as bounded text, or nil."
  (when reason
    (truncate-string-to-width
     (if (stringp reason) reason (format "%s" reason))
     che-event-reason-max-chars nil nil t)))

(defun che-event--normalize (event)
  "Fill generated fields on EVENT and validate its contract."
  (unless (che-event-p event)
    (error "Not a chat event: %S" event))
  (unless (symbolp (che-event-type event))
    (error "Event type must be a symbol: %S" (che-event-type event)))
  (unless (or (null (che-event-session-id event))
              (stringp (che-event-session-id event)))
    (error "Event session id must be a string or nil"))
  (unless (or (null (che-event-payload event))
              (listp (che-event-payload event)))
    (error "Event payload must be an alist or nil"))
  (unless (or (null (che-event-context event))
              (listp (che-event-context event)))
    (error "Event context must be an alist or nil"))
  (unless (che-event-id event)
    (setf (che-event-id event) (che-event--new-id)))
  (unless (che-event-timestamp-ms event)
    (setf (che-event-timestamp-ms event) (che-event--timestamp-ms)))
  (unless (che-event-source event)
    (setf (che-event-source event) 'runtime))
  event)

(defun che-event-add-observer (function)
  "Register observer FUNCTION once, preserving registration order."
  (unless (memq function che-event-observer-functions)
    (setq che-event-observer-functions
          (append che-event-observer-functions (list function))))
  function)

(defun che-event-remove-observer (function)
  "Remove observer FUNCTION."
  (setq che-event-observer-functions
        (delq function che-event-observer-functions)))

(defun che-event-add-blocker (function)
  "Register blocker FUNCTION once, preserving registration order."
  (unless (memq function che-event-blocker-functions)
    (setq che-event-blocker-functions
          (append che-event-blocker-functions (list function))))
  function)

(defun che-event-remove-blocker (function)
  "Remove blocker FUNCTION."
  (setq che-event-blocker-functions
        (delq function che-event-blocker-functions)))

(defun che-event-blocking-p (event)
  "Return non-nil when EVENT admits synchronous blockers."
  (memq (che-event-type event) che-event-blocking-types))

(defun che-event-failure-policy (event)
  "Return blocker failure policy for EVENT."
  (or (alist-get (che-event-type event) che-event-failure-policies)
      'fail-open))

(defun che-event--call-blocker (function event)
  "Call blocker FUNCTION with EVENT and return its value or a failure plist."
  (condition-case err
      (if (and (numberp che-event-blocker-timeout)
               (> che-event-blocker-timeout 0))
          (with-timeout
              (che-event-blocker-timeout
               (list :failure 'timeout
                     :reason (format "blocker timed out after %.3fs"
                                     che-event-blocker-timeout)))
            (funcall function event))
        (funcall function event))
    (error
     (list :failure 'error :reason (error-message-string err)))))

(defun che-event--valid-decision-p (result)
  "Return non-nil when RESULT is a supported blocker result."
  (or (null result)
      (eq result t)
      (memq result '(allow continue))
      (and (listp result)
           (memq (plist-get result :decision)
                 '(allow continue modify block)))))

(defun che-event--apply-modification (event result)
  "Apply blocker RESULT to EVENT, returning nil or a failure plist.

Invalid replacements are rolled back so later persistence and observers
never receive a malformed event."
  (let ((payload (che-event-payload event))
        (subject (che-event-subject event))
        (context (che-event-context event)))
    (condition-case err
        (progn
          (when (plist-member result :payload)
            (setf (che-event-payload event) (plist-get result :payload)))
          (when (plist-member result :subject)
            (setf (che-event-subject event) (plist-get result :subject)))
          (when (plist-member result :context)
            (setf (che-event-context event) (plist-get result :context)))
          (unless (or (null (che-event-payload event))
                      (listp (che-event-payload event)))
            (error "Modified event payload must be an alist or nil"))
          (unless (or (null (che-event-context event))
                      (listp (che-event-context event)))
            (error "Modified event context must be an alist or nil"))
          nil)
      (error
       (setf (che-event-payload event) payload
             (che-event-subject event) subject
             (che-event-context event) context)
       (list :failure 'invalid-modification
             :reason (error-message-string err))))))

(defun che-event--failure-outcome (event function failure)
  "Return how EVENT treats blocker FUNCTION's FAILURE."
  (let ((closed (eq (che-event-failure-policy event) 'fail-closed)))
    (list :decision (if closed 'block 'continue)
          :reason (che-event--short-reason (plist-get failure :reason))
          :handler function
          :failure (plist-get failure :failure))))

(defun che-event--run-blockers (event)
  "Run blockers for EVENT and return the final outcome plist."
  (let ((functions che-event-blocker-functions)
        (failures nil)
        (blocked nil))
    (while (and functions (null blocked))
      (let* ((function (pop functions))
             (raw (che-event--call-blocker function event))
             (failure
              (cond
               ((and (listp raw) (plist-get raw :failure)) raw)
               ((che-event--valid-decision-p raw) nil)
               (t (list :failure 'invalid-result
                        :reason (format "invalid blocker result: %S" raw))))))
        (cond
         (failure
          (let ((outcome (che-event--failure-outcome event function failure)))
            (if (eq (plist-get outcome :decision) 'block)
                (setq blocked outcome)
              (push outcome failures))))
         ((and (listp raw) (eq (plist-get raw :decision) 'block))
          (setq blocked
                (list :decision 'block
                      :reason (che-event--short-reason
                               (plist-get raw :reason))
                      :handler function)))
         ((and (listp raw) (eq (plist-get raw :decision) 'modify))
          (when-let* ((failure (che-event--apply-modification event raw)))
            (let ((outcome
                   (che-event--failure-outcome event function failure)))
              (if (eq (plist-get outcome :decision) 'block)
                  (setq blocked outcome)
                (push outcome failures))))))))
    (or blocked
        (list :decision 'allow :failures (nreverse failures)))))

(defun che-event-allowed-p (outcome)
  "Return non-nil when OUTCOME permits the lifecycle action."
  (not (eq (plist-get outcome :decision) 'block)))

(defun che-event--wire-context (event)
  "Return EVENT metadata for the session wire envelope."
  (let ((outcome (che-event-outcome event))
        (producer-context
         (seq-remove
          (lambda (entry)
            (let ((key (car-safe entry)))
              (memq (if (stringp key) (intern-soft key) key)
                    che-event--reserved-wire-context-keys)))
          (che-event-context event))))
    (delq
     nil
     (append
      (list (cons 'event_id (che-event-id event))
            (cons 'source (format "%s" (che-event-source event)))
            (when (che-event-turn-id event)
              (cons 'turn_id (che-event-turn-id event)))
            (when (che-event-task-id event)
              (cons 'task_id (che-event-task-id event)))
            (when (che-event-parent-id event)
              (cons 'parent_id (che-event-parent-id event))))
      producer-context
      (when outcome
        (list
         (cons 'event_decision
               (format "%s" (plist-get outcome :decision)))
         (when-let* ((reason (plist-get outcome :reason)))
           (cons 'event_reason reason))
         (when-let* ((handler (plist-get outcome :handler)))
           (cons 'event_handler (format "%s" handler)))
         (when-let* ((failure (plist-get outcome :failure)))
           (cons 'event_failure (format "%s" failure)))
         (when-let* ((failures (plist-get outcome :failures)))
           (cons
            'event_failures
            (mapcar
             (lambda (item)
               (delq nil
                     (list
                      (cons 'handler (format "%s" (plist-get item :handler)))
                      (cons 'failure (format "%s" (plist-get item :failure)))
                      (when-let* ((reason (plist-get item :reason)))
                        (cons 'reason reason)))))
             failures)))))))))

(defun che-event--persist (event)
  "Append EVENT to its session wire when it has a session id."
  (when-let* ((session-id (che-event-session-id event)))
    (che-session-wire-record
     session-id
     (che-event-type event)
     (che-event-payload event)
     (che-event--wire-context event))))

(defun che-event--notify-observers (event)
  "Notify observers about EVENT without allowing them to affect the run."
  (dolist (observer che-event-observer-functions)
    (condition-case err
        (funcall observer event)
      (error
       (che-log "[EVENT] Observer %s failed for %s: %s"
                 observer (che-event-type event)
                 (error-message-string err))))))

(defvar che-event--publishing-session nil
  "Explicit live Session for the current synchronous event publication.")

(defun che-event-live-session (event)
  "Return the producer-owned live Session during EVENT publication."
  (when (and che-event--publishing-session
             (equal (che-session-id che-event--publishing-session)
                    (che-event-session-id event)))
    che-event--publishing-session))

(defun che-event-publish (event &optional session)
  "Publish EVENT and return its authorization outcome.

Blockers run only for types in `che-event-blocking-types'.  Persistence
and observers see the final payload and outcome.  Optional SESSION is the
producer-owned live object, visible only during this publication."
  (che-event--normalize event)
  (when session
    (unless (and (che-session-p session)
                 (equal (che-session-id session) (che-event-session-id event)))
      (error "Event live Session does not match its Session ID")))
  (let ((che-event--publishing-session session))
    (setf (che-event-outcome event)
          (if (che-event-blocking-p event)
              (che-event--run-blockers event)
            (list :decision 'observe)))
    (che-event--persist event)
    (che-event--notify-observers event)
    (che-event-outcome event)))

(cl-defun che-event-emit
    (type &key session-id session turn-id task-id parent-id source payload subject context)
  "Create and publish one lifecycle event of TYPE.

The return value is the event's authorization outcome."
  (che-event-publish
   (che-event-create
    :type type
    :session-id session-id
    :turn-id turn-id
    :task-id task-id
    :parent-id parent-id
    :source source
    :payload payload
    :subject subject
    :context context)
   session))

(provide 'che-event)
;;; che-event.el ends here
