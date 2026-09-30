;;; che-agent-wire.el --- Agent events as session records -*- lexical-binding: t; -*-

;;; Commentary:

;; Turns an agent event into something a file can hold.
;;
;; An event cannot be written as it stands.  `che-agent--emit' puts the run
;; on every one, the run holds the session, and the session holds the whole
;; conversation -- so an event is, transitively, the entire history, and
;; printing one wrote 1.4MB.  Seventy-seven of those made 90% of a 119MB log.
;;
;; So each kind is projected by hand into facts: counts, identifiers, sizes,
;; statuses.  Where content is the point, this records where the content is
;; rather than the content, since the context stream already holds it under
;; the same message id.
;;
;; Projected by hand and not generically because the compiler cannot tell a
;; short status string from a 300KB tool result, and a generic rule would
;; have to guess.  A test asserts every kind `che-agent--emit' can produce
;; is projected here, so adding an event type without a projection fails the
;; suite rather than silently going unrecorded.

;;; Code:

(require 'cl-lib)
(require 'che-event)
(require 'che-agent-profile)

(declare-function che-agent-run-state-session "che-agent-types" (run))
(declare-function che-agent-run-state-provider "che-agent-types" (run))
(declare-function che-agent-run-state-model "che-agent-types" (run))
(declare-function che-agent-run-state-transport "che-agent-types" (run))
(declare-function che-agent-run-state-max-steps "che-agent-types" (run))
(declare-function che-agent-run-state-messages "che-agent-types" (run))
(declare-function che-agent-run-state-profile "che-agent-types" (run))
(declare-function che-agent-run-execution-session "che-agent-types" (run))
(declare-function che-session-id "che-session" (session))
(declare-function che-session-p "che-session" (object))
(declare-function che-message-p "che-session" (object))
(declare-function che-message-id "che-session" (message))
(declare-function che-message-role "che-session" (message))
(declare-function che-message-content "che-session" (message))
(declare-function che-message-tool-calls "che-session" (message))

(defconst che-agent-wire-text-limit 200
  "Characters of a short text field kept verbatim in a record.

Error messages and tool summaries are worth reading in the stream; a
truncated tool result is not, and the context stream has all of it.")

(defconst che-agent-wire-item-limit 64
  "Maximum repeated facts retained from one agent event.")

(defun che-agent-wire--chars (value)
  "Return the length of VALUE if it is a string, else nil."
  (and (stringp value) (length value)))

(defun che-agent-wire--short (value)
  "Return VALUE bounded to `che-agent-wire-text-limit' characters."
  (when (stringp value)
    (if (<= (length value) che-agent-wire-text-limit)
        value
      (substring value 0 che-agent-wire-text-limit))))

(defun che-agent-wire--structured-text (value)
  "Return a stable bounded-record representation of structured VALUE."
  (prin1-to-string value))

(defun che-agent-wire--structured-chars (value)
  "Return the character count of structured VALUE."
  (length (che-agent-wire--structured-text value)))

(defun che-agent-wire--structured-digest (value)
  "Return the SHA-256 identity of structured VALUE."
  (secure-hash 'sha256 (che-agent-wire--structured-text value)))

(defun che-agent-wire--name (value)
  "Return VALUE as a string if it names something, else nil."
  (cond ((stringp value) value)
        ((and value (symbolp value)) (symbol-name value))
        (t nil)))

(defun che-agent-wire--bounded-items (value)
  "Return at most `che-agent-wire-item-limit' cons cells from VALUE."
  (let ((rest value)
        (count 0)
        items)
    (while (and (consp rest) (< count che-agent-wire-item-limit))
      (push (car rest) items)
      (setq rest (cdr rest)
            count (1+ count)))
    (nreverse items)))

(defun che-agent-wire--message-facts (message)
  "Return what is worth recording about MESSAGE, without its content."
  (when (che-message-p message)
    (list (cons 'message_id (che-message-id message))
          (cons 'role (che-agent-wire--name (che-message-role message)))
          (cons 'chars (or (che-agent-wire--chars
                            (che-message-content message))
                           0))
          (cons 'tool_calls (length (che-message-tool-calls message))))))

(defun che-agent-wire--tool-event-facts (event)
  "Return what is worth recording about the inner tool EVENT."
  (list (cons 'tool_event (che-agent-wire--name (plist-get event :type)))
        (cons 'call_id (che-agent-wire--short (plist-get event :call-id)))
        (cons 'tool (che-agent-wire--name (plist-get event :tool)))
        (cons 'index (plist-get event :index))
        (cons 'decision (che-agent-wire--name (plist-get event :decision)))
        (cons 'error_type (che-agent-wire--name
                           (plist-get event :error-type)))
        (cons 'snapshot_id (che-agent-wire--short
                            (plist-get event :snapshot-id)))
        (cons 'changed_fields
              (mapcar #'che-agent-wire--name
                      (plist-get event :changed-fields)))
        (cons 'arguments_chars
              (and (plist-member event :arguments)
                   (che-agent-wire--structured-chars
                    (plist-get event :arguments))))
        (cons 'arguments_digest
              (and (plist-member event :arguments)
                   (che-agent-wire--structured-digest
                    (plist-get event :arguments))))
        (cons 'summary_chars (che-agent-wire--chars
                              (plist-get event :result-summary)))
        (cons 'summary_digest
              (and (plist-member event :result-summary)
                   (che-agent-wire--structured-digest
                    (plist-get event :result-summary))))
        (cons 'summary (che-agent-wire--short
                        (plist-get event :result-summary)))))

(defun che-agent-wire-payload (event)
  "Return a bounded alist of facts about EVENT, or nil for no facts.

Every kind `che-agent--emit' produces has a branch.  There is no
catch-all: an unprojected kind should fail a test, not reach a file as
whatever shape it happened to have.

Total, over every event any part of the program can hand it, including
malformed ones.  An observer that can raise is an observer that can turn
a run that worked into a run that failed while being watched."
  (let ((run (plist-get event :run)))
    (pcase (plist-get event :type)
      ('agent-start
       (when run
         (list (cons 'provider (che-agent-wire--name
                                (che-agent-run-state-provider run)))
               (cons 'model (che-agent-run-state-model run))
               (cons 'transport (che-agent-wire--name
                                 (che-agent-run-state-transport run)))
               (cons 'max_steps (che-agent-run-state-max-steps run))
               (cons 'message_count
                     (length (che-agent-run-state-messages run))))))
      ('profile-resolved
       (che-agent-profile-snapshot
        (plist-get event :profile)
        (and run (che-agent-run-execution-session run))))
      ((or 'capability-snapshot 'capability-snapshot-replaced)
       (let ((facts (plist-get event :facts)))
         (list (cons 'snapshot_id (plist-get event :snapshot-id))
               (cons 'revision (plist-get event :revision))
               (cons 'reason (che-agent-wire--name
                              (plist-get event :reason)))
               (cons 'changed_fields
                     (mapcar #'che-agent-wire--name
                             (plist-get event :changed-fields)))
               (cons 'provider (alist-get 'provider facts))
               (cons 'model (che-agent-wire--short
                             (alist-get 'model facts)))
               (cons 'tool_menu_version
                     (alist-get 'toolMenuVersion facts))
               (cons 'repository_identity
                     (alist-get 'repositoryIdentity facts))
               (cons 'workspace_id (alist-get 'workspaceId facts))
               (cons 'plan_id (alist-get 'planId facts))
               (cons 'plan_revision (alist-get 'planRevision facts)))))
      ('capability-snapshot-stale
       (list (cons 'snapshot_id (che-agent-wire--short
                                 (plist-get event :snapshot-id)))
             (cons 'revision (plist-get event :revision))
             (cons 'reason (che-agent-wire--name
                             (plist-get event :reason)))
             (cons 'changed_fields
                   (mapcar #'che-agent-wire--name
                           (plist-get event :changed-fields)))))
      ('model-request-started
       (list (cons 'provider (che-agent-wire--name
                              (plist-get event :provider)))
             (cons 'model (che-agent-wire--short
                           (plist-get event :model)))
             (cons 'request_id (che-agent-wire--short
                                (plist-get event :request-id)))
             (cons 'snapshot_id (che-agent-wire--short
                                 (plist-get event :snapshot-id)))))
      ('model-switched
       (list (cons 'provider (che-agent-wire--name
                              (plist-get event :provider)))
             (cons 'model (che-agent-wire--short
                           (plist-get event :model)))
             (cons 'operation_id (che-agent-wire--short
                                  (plist-get event :operation-id)))
             (cons 'source (che-agent-wire--name
                            (plist-get event :source)))))
      ('context-transformed
       (list (cons 'message_count (plist-get event :message-count))))
      ('context-bundle
       (list (cons 'digest (che-agent-wire--short
                            (plist-get event :digest)))
             (cons 'selected_count (plist-get event :selected-count))
             (cons 'omitted_count (plist-get event :omitted-count))))
      ('settings-context-selected
       (list
        (cons 'selected_count (plist-get event :selected-count))
        (cons 'omitted_count (plist-get event :omitted-count))
        (cons 'truncated (and (plist-get event :truncated) t))
        (cons 'selected
              (mapcar
               (lambda (item)
                 (list
                  (cons 'id (che-agent-wire--short (plist-get item :id)))
                  (cons 'revision (plist-get item :revision))
                  (cons 'digest
                        (che-agent-wire--short (plist-get item :digest)))))
               (che-agent-wire--bounded-items
                (plist-get event :selected))))
        (cons 'omitted
              (mapcar
               (lambda (item)
                 (list
                  (cons 'id (che-agent-wire--short (plist-get item :id)))
                  (cons 'reason
                        (che-agent-wire--name (plist-get item :reason)))))
               (che-agent-wire--bounded-items
                (plist-get event :omitted))))))
      ;; The turn's start time, which is what makes the delay before the
      ;; first chunk a subtraction between two records rather than a
      ;; number someone has to remember to measure.
      ('turn-start nil)
      ('turn-ended
       (list (cons 'status (che-agent-wire--name
                            (plist-get event :status)))
             (cons 'reason (che-agent-wire--short
                            (plist-get event :reason)))))
      ('turn-failed
       (list (cons 'status (che-agent-wire--name
                            (plist-get event :status)))
             (cons 'reason (che-agent-wire--short
                            (plist-get event :reason)))))
      ('stream-chunk
       (list (cons 'delta_chars (che-agent-wire--chars
                                 (plist-get event :text)))
             (cons 'chars (che-agent-wire--chars
                           (plist-get event :content)))))
      ('stream-reasoning
       (list (cons 'delta_chars (che-agent-wire--chars
                                 (plist-get event :text)))
             (cons 'chars (che-agent-wire--chars
                           (plist-get event :reasoning)))))
      ('stream-result
       (list (cons 'chars (che-agent-wire--chars (plist-get event :content)))
             (cons 'reasoning_chars (che-agent-wire--chars
                                     (plist-get event :reasoning)))))
      ('model-tool-call-delta
       (let ((delta (plist-get event :delta)))
         (list (cons 'index (plist-get delta :index))
               (cons 'id (che-agent-wire--short (plist-get delta :id)))
               (cons 'name (che-agent-wire--short (plist-get delta :name)))
               (cons 'arguments_chars
                     (che-agent-wire--chars
                      (or (plist-get delta :arguments-delta)
                          (plist-get delta :arguments)))))))
      ('model-usage
       (let ((usage (plist-get event :usage)))
         (list (cons 'input_tokens (plist-get usage :input-tokens))
               (cons 'output_tokens (plist-get usage :output-tokens))
               (cons 'total_tokens (plist-get usage :total-tokens))
               (cons 'cache_read_tokens
                     (plist-get usage :cache-read-tokens))
               (cons 'cache_write_tokens
                     (plist-get usage :cache-write-tokens)))))
      ('model-retry
       (list (cons 'attempt (plist-get event :attempt))
             (cons 'delay_seconds (plist-get event :delay-seconds))
             (cons 'message (che-agent-wire--short
                             (plist-get event :message)))))
      ('execution-retry-refused
       (list (cons 'tool (che-agent-wire--name (plist-get event :tool)))
             (cons 'fingerprint (che-agent-wire--short
                                 (plist-get event :fingerprint)))
             (cons 'prior_evidence_id
                   (che-agent-wire--short
                    (plist-get event :prior-evidence-id)))
             (cons 'repeat_count (plist-get event :repeat-count))
             (cons 'stop_reason (che-agent-wire--short
                                 (plist-get event :stop-reason)))))
      ('tool-batch-start
       (list (cons 'count (plist-get event :count))))
      ('tool-event
       (che-agent-wire--tool-event-facts (plist-get event :event)))
      ('tool-batch-end
       (list (cons 'count (plist-get event :count))
             (cons 'cancelled (and (plist-get event :cancelled) t))
             (cons 'blocked (and (plist-get event :blocked) t))
             (cons 'blocker_id
                   (che-agent-wire--short (plist-get event :blocker-id)))))
      ('message-appended
       (che-agent-wire--message-facts (plist-get event :message)))
      ('truncated
       (list (cons 'count (plist-get event :count))))
      ('response
       (let ((processed (plist-get event :processed)))
         (list (cons 'chars (che-agent-wire--chars
                             (plist-get processed :content)))
               (cons 'tool_calls (length (plist-get processed :tool-calls)))
               (cons 'parse_error (and (plist-get processed :parse-error) t)))))
      ('followup
       (che-agent-wire--message-facts (plist-get event :message)))
      ;; What the reader wants here is which Inputs were admitted or applied,
      ;; because one Run may consume several Inputs at different boundaries.
      ((or 'incorporation-admitted 'incorporation-applied)
       (let ((messages (plist-get event :messages)))
         (unless messages
           (setq messages (list (plist-get event :message))))
         (list (cons 'point (che-agent-wire--name
                            (plist-get (plist-get event :point) :kind)))
               (cons 'run_stage (che-agent-wire--name
                                 (plist-get event :run-stage)))
               (cons 'count (length messages))
               (cons 'message_ids
                     (delq nil (mapcar (lambda (message)
                                         (and (che-message-p message)
                                              (che-message-id message)))
                                       messages))))))
      ((or 'stagnation-detected 'stagnation-recovered 'stagnation-stopped)
       (list (cons 'inspection_count (plist-get event :inspection-count))
             (cons 'review_count (plist-get event :review-count))
             (cons 'repeat_count (plist-get event :repeat-count))
             (cons 'warning_count (plist-get event :warning-count))
             (cons 'refusal_count (plist-get event :refusal-count))
             (cons 'refusal_class (che-agent-wire--name
                                   (plist-get event :refusal-class)))
             (cons 'tool (che-agent-wire--name (plist-get event :tool)))
             (cons 'reason (che-agent-wire--short (plist-get event :reason)))))
      ('run-stage-changed
       (list (cons 'previous (che-agent-wire--name
                              (plist-get event :previous)))
             (cons 'current (che-agent-wire--name
                             (plist-get event :current)))
             (cons 'source_step (plist-get event :source-step))
             (cons 'replayed (and (plist-get event :replayed) t))))
      ('run-stage-invalid
       (list (cons 'message
                   (che-agent-wire--short (plist-get event :message)))))
      ('prepared-next-turn
       (list (cons 'count (length (plist-get event :messages)))))
      ('work-plan-finalization
       (list (cons 'action (che-agent-wire--name
                            (plist-get event :action)))
             (cons 'attempt (plist-get event :attempt))
             (cons 'plan_id (che-agent-wire--short
                             (plist-get event :plan-id)))
             (cons 'revision (plist-get event :revision))
             (cons 'status (che-agent-wire--name
                            (plist-get event :status)))))
      ('requirement-blocked
       (list (cons 'intake_id
                   (che-agent-wire--short (plist-get event :intake-id)))
             (cons 'preemption_class
                   (che-agent-wire--name
                    (plist-get event :preemption-class)))
             (cons 'risk_category
                   (che-agent-wire--name (plist-get event :risk-category)))
             (cons 'reason
                   (che-agent-wire--short (plist-get event :reason)))))
      ('error
       (list (cons 'message (che-agent-wire--short
                             (plist-get event :message)))))
      ('agent-end
       (list (cons 'status (che-agent-wire--name (plist-get event :status)))
             (cons 'reason (che-agent-wire--short (plist-get event :reason)))
             (cons 'chars (che-agent-wire--chars (plist-get event :content)))
             (cons 'tool_calls (length (plist-get event :tool-calls)))
             (cons 'tool_results (length (plist-get event :tool-results)))))
      (_ 'unprojected))))

(defun che-agent-wire--session-id (event)
  "Return the session id EVENT belongs to, or nil."
  (when-let* ((run (plist-get event :run))
              (session (che-agent-run-state-session run)))
    (and (che-session-p session) (che-session-id session))))

(defun che-agent-wire-observe (event)
  "Project agent EVENT and publish it through the runtime event bus."
  (when-let* (((not (eq (plist-get event :type) 'model-tool-call-delta)))
              (session-id (che-agent-wire--session-id event)))
    (let ((payload (che-agent-wire-payload event)))
      (unless (eq payload 'unprojected)
        (che-event-publish
         (che-event-create
          :type (plist-get event :type)
          :session-id session-id
          :turn-id (plist-get event :turn)
          :source 'agent
          ;; Nils dropped rather than written: a record saying a field was
          ;; absent costs bytes on every event to say nothing.
          :payload (cl-remove-if (lambda (pair) (null (cdr pair))) payload)
          :context
          (delq nil
                (list (when-let ((step (plist-get event :step)))
                        (cons 'step step))))))))))

;;;###autoload
(defun che-agent-wire-install ()
  "Record every agent event in its session's event stream."
  (add-hook 'che-agent-event-functions #'che-agent-wire-observe))

(provide 'che-agent-wire)
;;; che-agent-wire.el ends here
