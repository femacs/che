;;; che-agent-progress.el --- Detect and recover stalled Agent work -*- lexical-binding: t -*-

;; Copyright (C) 2026 che contributors
;; License: 1PL (One Public License) - https://license.pub/1pl/

;;; Commentary:

;; A model may keep issuing valid tool calls while making no task progress.
;; This module tracks that condition without knowing providers, models, tools,
;; or programming languages.  The loop supplies semantic action classes and
;; receives a request-only recovery reminder or an explicit stop reason.

;;; Code:

(require 'cl-lib)
(require 'seq)
(require 'subr-x)

(defconst che-agent-progress-inspection-warning-threshold 6
  "Equivalent inspection calls before the Agent receives a reminder.")

(defconst che-agent-progress-inspection-stop-threshold 12
  "Equivalent inspection calls before the Agent stops as stagnant.")

(defconst che-agent-progress-refusal-warning-threshold 2
  "Repeated refusals of the same operation before the Agent is told to change.")

(defconst che-agent-progress-refusal-stop-threshold 4
  "Repeated refusals of the same operation before the Agent stops as stagnant.

Two thresholds rather than one because a refusal is a boundary and not a hint to
try another path: the second time the model is told so in the request it is about
to receive, and the fourth time the run ends.  Only a real mutation or
verification resets the count -- an inspection does not, because inspecting and
then retrying the refused call is the loop this counts.

Only a refusal advances these refusal thresholds.  An execution outcome -- a
process exit status, a
platform that rejects an argument, any failure of a call that ran -- is
research, and never advances either refusal threshold.")

(defconst che-agent-progress-review-warning-threshold 12
  "Inspections without an evidence-backed progress report before review.")
(defconst che-agent-progress-review-stop-threshold 24
  "Inspections without an accepted report before stopping.")
(defconst che-agent-progress-repeat-budget 24
  "Total intentional repetition allowance between real progress actions.")

(cl-defstruct (che-agent-progress-state
               (:constructor che-agent-progress-state-create))
  last-inspection-key
  (same-inspection-count 0)
  (review-count 0)
  (repeat-remaining 0)
  (repeat-spent 0)
  repeat-key
  evidence
  used-evidence
  findings
  last-refusal-key
  (same-refusal-count 0)
  (warning-count 0)
  reminder
  stop-reason)

(defconst che-agent-progress--fields
  '((lastInspectionKey . last-inspection-key)
    (sameInspectionCount . same-inspection-count)
    (reviewCount . review-count) (repeatRemaining . repeat-remaining)
    (repeatSpent . repeat-spent) (repeatKey . repeat-key) (evidence . evidence)
    (usedEvidence . used-evidence) (findings . findings)
    (lastRefusalKey . last-refusal-key) (sameRefusalCount . same-refusal-count)
    (warningCount . warning-count) (reminder . reminder) (stopReason . stop-reason)))

(defun che-agent-progress-state-to-alist (state)
  "Return the exact JSON-safe durable projection of STATE."
  (mapcar (lambda (field)
            (let ((value (funcall (intern (format "che-agent-progress-state-%s"
                                                  (cdr field))) state)))
              (cons (car field)
                    (if (memq (cdr field) '(evidence used-evidence findings))
                        (vconcat value) value))))
          che-agent-progress--fields))

(defun che-agent-progress-state-from-alist (data)
  "Validate and reconstruct the sole durable progress shape in DATA."
  (let* ((keys (mapcar (lambda (entry) (format "%s" (car entry))) data))
         (expected (mapcar (lambda (field) (symbol-name (car field)))
                           che-agent-progress--fields))
         (state (che-agent-progress-state-create)))
    (unless (and (= (length keys) (length expected))
                 (equal (sort (copy-sequence keys) #'string<)
                        (sort expected #'string<)))
      (error "Invalid durable Agent progress fields"))
    (dolist (field che-agent-progress--fields)
      (let* ((key (car field)) (slot (cdr field))
             (value (cdr (or (assq key data) (assoc (symbol-name key) data)))))
        (cond
         ((memq slot '(same-inspection-count review-count repeat-remaining
                        repeat-spent same-refusal-count warning-count))
          (unless (and (integerp value) (>= value 0))
            (error "Invalid durable progress count")))
         ((memq slot '(evidence used-evidence findings))
          (unless (and (vectorp value) (<= (length value) 128)
                       (seq-every-p
                        (if (eq slot 'evidence)
                            (lambda (entry)
                              (and (vectorp entry) (= (length entry) 2)
                                   (seq-every-p #'stringp entry)))
                          #'stringp) value))
            (error "Invalid durable progress evidence"))
          (setq value (append value nil)))
         (t (unless (or (null value) (stringp value))
              (error "Invalid durable progress string"))))
        (setf (cl-struct-slot-value 'che-agent-progress-state slot state) value)))
    (when (and (> (che-agent-progress-state-repeat-remaining state) 0)
               (not (and (stringp (che-agent-progress-state-repeat-key state))
                         (not (string-blank-p (che-agent-progress-state-repeat-key state))))))
      (error "Invalid durable repetition target"))
    (unless (<= (+ (che-agent-progress-state-repeat-spent state)
                   (che-agent-progress-state-repeat-remaining state))
                che-agent-progress-repeat-budget)
      (error "Invalid durable repetition budget"))
    state))

(defun che-agent-progress-record-evidence (state id digest)
  "Retain bounded successful tool evidence ID and result DIGEST on STATE."
  (when (and (stringp id) (stringp digest))
    (push (vector id digest) (che-agent-progress-state-evidence state))
    (setf (che-agent-progress-state-evidence state)
          (seq-take (che-agent-progress-state-evidence state) 32))))

(defun che-agent-progress-report (state arguments &optional normalize-call)
  "Validate a model progress report in ARGUMENTS against STATE.
NORMALIZE-CALL maps a declared repeat call to its operation digest.
Reports never clear refusal counters or replenish repetition allowance."
  (let* ((fields '("objective" "finding" "evidence" "next_action"
                   "repeat_calls" "stop_condition"))
         (get (lambda (key) (cdr (assoc key arguments))))
         (refs (funcall get "evidence"))
         (repeat (funcall get "repeat_calls"))
         (finding (funcall get "finding"))
         (finding-key (and (stringp finding) (secure-hash 'sha256 finding)))
         (target (funcall get "repeat_call"))
         repeat-key digests)
    (unless (and (listp arguments)
                 (seq-every-p (lambda (entry) (stringp (car-safe entry))) arguments)
                 (equal (sort (mapcar #'car arguments) #'string<)
                        (sort (if (assoc "repeat_call" arguments)
                                  (cons "repeat_call" (copy-sequence fields))
                                (copy-sequence fields)) #'string<)))
      (error "Invalid progress_report: provide objective, finding, evidence, next_action, repeat_calls and stop_condition; repeat_call is only for positive repeat_calls"))
    (dolist (key '("objective" "finding" "next_action" "stop_condition"))
      (let ((value (funcall get key)))
        (unless (and (stringp value) (not (string-blank-p value)))
          (error "Invalid progress_report: %s must be a nonblank string" key))
        (when (> (length value) 1000)
          (error "Invalid progress_report: %s has %d characters; maximum 1000, shorten this field"
                 key (length value)))))
    (unless (and (vectorp refs) (<= (length refs) 8)
                 (seq-every-p #'stringp refs))
      (error "Invalid progress_report: evidence must be an array of at most 8 successful Progress call IDs"))
    (unless (and (integerp repeat) (<= 0 repeat che-agent-progress-repeat-budget))
      (error "Invalid progress_report: repeat_calls must be an integer between 0 and %d"
             che-agent-progress-repeat-budget))
    (if (> repeat 0)
        (progn
          (unless (and (listp target) (= (length target) 2)
                       (equal (sort (mapcar #'car target) #'string<)
                              '("arguments" "name"))
                       (stringp (cdr (assoc "name" target)))
                       (not (string-blank-p (cdr (assoc "name" target))))
                       (listp (cdr (assoc "arguments" target)))
                       (seq-every-p (lambda (entry) (stringp (car-safe entry)))
                                    (cdr (assoc "arguments" target)))
                       (functionp normalize-call))
            (error "Positive repeat_calls requires repeat_call with name and arguments"))
          (setq repeat-key
                (funcall normalize-call
                         (list :name (cdr (assoc "name" target))
                               :arguments (cdr (assoc "arguments" target)))))
          (unless (and (stringp repeat-key) (not (string-empty-p repeat-key)))
            (error "Invalid repeat_call operation identity"))
          (when (and (> (che-agent-progress-state-repeat-remaining state) 0)
                     (not (equal repeat-key (che-agent-progress-state-repeat-key state))))
            (error "Active repetition allowance cannot change its observation target")))
      (when (assoc "repeat_call" arguments)
        (error "Zero repeat_calls must omit repeat_call")))
    (when (che-agent-progress-state-stop-reason state)
      (error "A terminal progress stop cannot be reopened"))
    (dolist (ref (append refs nil))
      (let ((entry (seq-find (lambda (entry) (equal ref (aref entry 0)))
                             (che-agent-progress-state-evidence state))))
        (unless entry
          (let ((available
                 (seq-take
                  (delete-dups
                   (mapcar (lambda (item) (aref item 0))
                           (seq-remove
                            (lambda (item)
                              (member (aref item 1)
                                      (che-agent-progress-state-used-evidence state)))
                            (che-agent-progress-state-evidence state))))
                  8)))
            (error (concat "Unknown or unsuccessful evidence call ID: %s. "
                           "Use the exact Progress call ID from a successful tool result. "
                           "Lifecycle Evidence IDs are not progress references. %s "
                           "Rejection does not reset counters or extend budgets.")
                   ref
                   (if available
                       (format "Retained unused Progress call IDs (up to eight): %s."
                               (mapconcat (lambda (id) (format "%S" id)) available ", "))
                     "No unused successful Progress call IDs are retained; obtain a needed successful observation before reporting a new finding."))))
        (push (aref entry 1) digests)))
    (when (> repeat (- che-agent-progress-repeat-budget
                       (che-agent-progress-state-repeat-spent state)
                       (che-agent-progress-state-repeat-remaining state)))
      (error "Intentional repetition budget is exhausted; it cannot be renewed"))
    (unless (or (> repeat 0)
                (and digests
                     (<= (length (delete-dups
                                  (append digests
                                          (che-agent-progress-state-used-evidence state)))) 128)
                     (< (length (che-agent-progress-state-findings state)) 128)
                     (not (member finding-key (che-agent-progress-state-findings state)))
                     (seq-some (lambda (digest)
                                 (not (member digest
                                              (che-agent-progress-state-used-evidence state))))
                               digests)))
      (error "Report needs a new finding supported by unused successful result evidence"))
    (when (= repeat 0)
      (setf (che-agent-progress-state-used-evidence state)
            (delete-dups
             (append digests (che-agent-progress-state-used-evidence state))))
      (push finding-key (che-agent-progress-state-findings state)))
    (when (> repeat 0)
      (setf (che-agent-progress-state-repeat-key state) repeat-key))
    (cl-incf (che-agent-progress-state-repeat-remaining state) repeat)
    (setf (che-agent-progress-state-review-count state) 0
          (che-agent-progress-state-same-inspection-count state) 0
          (che-agent-progress-state-last-inspection-key state) nil)
    (che-agent-progress-refresh-accepted-report-reminder state)
    "Progress report accepted; repetition allowance is bounded and refusals remain enforced."))

(defun che-agent-progress-refresh-accepted-report-reminder (state)
  "Project the remaining refusal warning after an accepted report on STATE.
Keep refusal counts and stop boundaries; do not demand the accepted report again."
  (if (>= (che-agent-progress-state-same-refusal-count state)
          che-agent-progress-refusal-warning-threshold)
      (che-agent-progress--refusal-warning
       state (che-agent-progress-state-last-refusal-key state)
       (che-agent-progress-state-same-refusal-count state) nil)
    (setf (che-agent-progress-state-reminder state) nil)))

(defun che-agent-progress-review-reminder (state)
  "Return the review due on STATE independently of other recovery hints."
  (when (or (>= (che-agent-progress-state-review-count state)
                 che-agent-progress-review-warning-threshold)
            (>= (che-agent-progress-state-same-inspection-count state)
                 che-agent-progress-inspection-warning-threshold))
    (format
     (concat "[task progress review required]\n"
             "%d inspections require a task progress review (same observation: %d). "
             "Call progress_report alone with objective, finding, evidence "
             "(successful Progress call IDs), next_action, repeat_calls and stop_condition. "
             "Explain how the finding advances the task. For necessary repeated "
             "observations declare bounded repeat_calls with repeat_call before continuing. "
             "This does not resolve any permission refusal or extend global budgets.")
     (che-agent-progress-state-review-count state)
     (che-agent-progress-state-same-inspection-count state))))

(defun che-agent-progress--reset (state)
  "Reset transient no-progress facts on STATE.

Reached by a real mutation or verification only.  A repeated refusal is not
cleared by looking somewhere else, because inspecting and then retrying the
refused call is the loop the refusal count exists to end."
  (setf (che-agent-progress-state-last-inspection-key state) nil
        (che-agent-progress-state-review-count state) 0
        (che-agent-progress-state-repeat-remaining state) 0
        (che-agent-progress-state-repeat-spent state) 0
        (che-agent-progress-state-repeat-key state) nil
        (che-agent-progress-state-evidence state) nil
        (che-agent-progress-state-used-evidence state) nil
        (che-agent-progress-state-findings state) nil
        (che-agent-progress-state-last-refusal-key state) nil
        (che-agent-progress-state-same-refusal-count state) 0
        (che-agent-progress-state-same-inspection-count state) 0
        (che-agent-progress-state-warning-count state) 0
        (che-agent-progress-state-reminder state) nil
        (che-agent-progress-state-stop-reason state) nil)
  state)

(defun che-agent-progress-recover-contract (state tool)
  "Clear STATE's stale contract refusal when TOOL successfully executes.
Do not clear boundary/authorization refusals or task inspection budgets."
  (when (and (not (che-agent-progress-state-stop-reason state))
             (equal (che-agent-progress-state-last-refusal-key state)
                    (concat tool ":contract")))
    (setf (che-agent-progress-state-last-refusal-key state) nil
          (che-agent-progress-state-same-refusal-count state) 0
          (che-agent-progress-state-reminder state) nil)
    t))

(defun che-agent-progress--refusal-warning (state key count detail)
  "Record the request-only warning for repeated refusal KEY on STATE.

COUNT is how many times in a row it was refused; DETAIL names the tool, the
class and the boundary.  The wording matters: a refusal is a boundary, and a
model that reads it as a hint to try another path will try the next path, and
the next."
  (setf (che-agent-progress-state-warning-count state)
        (1+ (che-agent-progress-state-warning-count state))
        (che-agent-progress-state-reminder state)
        (format
         (concat
          "[agent progress recovery required]\n"
          "The same operation has now failed %d times in a row (%s).\n"
          "%s")
         count key
         (if (or (eq (plist-get detail :class) 'contract)
                 (string-suffix-p ":contract" key))
             (concat "Contract validation rejected invalid arguments or unmet prerequisites; "
                     "this does not disable the tool or revoke process execution. "
                     "Correct the indicated fields or prerequisite using the actual schema "
                     "within existing authority. Do not retry unchanged invalid calls. "
                     "A successful call of this tool resolves this contract warning, "
                     "but is not by itself task progress.")
           (concat "A refusal is a boundary of this session, not a hint to bypass it "
                   "with another path or argument. Use an authorized approach, "
                   "or state the concrete blocker; stop if no authorized work remains."))))
  (list :event 'stagnation-detected
        :refusal-count count
        :refusal-class (plist-get detail :class)
        :tool (plist-get detail :tool)
        :reason (or (plist-get detail :text) key)
        :warning-count (che-agent-progress-state-warning-count state)))

(defun che-agent-progress--warning (state reason)
  "Record a request-only recovery warning on STATE for REASON."
  (setf (che-agent-progress-state-warning-count state)
        (1+ (che-agent-progress-state-warning-count state))
        (che-agent-progress-state-reminder state)
        (format
         (concat
          "[agent progress recovery required]\n"
          "The run is stalled: %s.\n"
          "Do not repeat another inspection merely to revisit evidence already read. "
          "Use the current evidence to perform one precise corrective action, choose "
          "a different inspection target, mutation or verification tool, or report "
          "a concrete blocker. Call progress_report alone with objective, finding, "
          "successful tool-call IDs as evidence, next_action, repeat_calls and "
          "stop_condition. For intentional polling or sampling, declare a bounded "
          "repeat_calls allowance with repeat_call; it cannot be renewed without real progress.")
         reason))
  (list :event 'stagnation-detected
        :reason reason
        :review-count (che-agent-progress-state-review-count state)
        :inspection-count
        (che-agent-progress-state-same-inspection-count state)
        :repeat-count
        (che-agent-progress-state-same-inspection-count state)
        :warning-count
        (che-agent-progress-state-warning-count state)))

(defun che-agent-progress-observe (state kind &optional key detail)
  "Record one semantic action KIND on STATE and return an event plist.

KIND is `refusal', `inspection', `activity', `progress', or `neutral'.
`activity' counts bookkeeping toward task review without supplying evidence.  For a refusal,
KEY is the counting identity (`tool:class') and DETAIL is the structured
refusal with `:tool', `:class' and `:text'.  For an inspection, KEY identifies
the inspection target without retaining tool arguments or output.  `progress'
means a successful task mutation or verification, not bookkeeping such as
creating a plan.  The return value is nil or describes a detected/recovered
stagnation event."
  (if (che-agent-progress-state-stop-reason state)
      nil
    (pcase kind
    ('refusal
     (if (not (stringp key))
         nil
       (if (equal key (che-agent-progress-state-last-refusal-key state))
           (setf (che-agent-progress-state-same-refusal-count state)
                 (1+ (che-agent-progress-state-same-refusal-count state)))
         (setf (che-agent-progress-state-last-refusal-key state) key
               (che-agent-progress-state-same-refusal-count state) 1))
       (let ((count (che-agent-progress-state-same-refusal-count state))
             (class (plist-get detail :class))
             (tool (plist-get detail :tool))
             (text (plist-get detail :text)))
         (cond
          ((>= count che-agent-progress-refusal-stop-threshold)
           (setf (che-agent-progress-state-stop-reason state)
                 (format
                  (concat "Agent kept having the same refusal %d times "
                          "without changing approach (%s: %s)%s")
                  count tool class
                  (if text (format ": %s" text) "")))
           (list :event 'stagnation-stopped
                 :refusal-count count
                 :refusal-class class
                 :tool tool
                 :reason (or text key)))
          ((and (null (che-agent-progress-state-reminder state))
                (>= count che-agent-progress-refusal-warning-threshold))
           (che-agent-progress--refusal-warning
            state key count (list :tool tool :class class :text text)))
          (t nil)))))
    ('progress
     (let ((recovered (che-agent-progress-state-reminder state)))
       (che-agent-progress--reset state)
       (and recovered (list :event 'stagnation-recovered))))
    ('neutral nil)
    ((or 'inspection 'activity)
     (if (and (eq kind 'inspection)
              (> (che-agent-progress-state-repeat-remaining state) 0)
              (equal (or (plist-get detail :inspection-key) key)
                     (che-agent-progress-state-repeat-key state)))
         (progn
           (cl-decf (che-agent-progress-state-repeat-remaining state))
           (cl-incf (che-agent-progress-state-repeat-spent state))
           nil)
       (cl-incf (che-agent-progress-state-review-count state))
     (if (and (eq kind 'inspection)
              (equal key (che-agent-progress-state-last-inspection-key state)))
         (setf (che-agent-progress-state-same-inspection-count state)
               (1+ (che-agent-progress-state-same-inspection-count state)))
       (setf (che-agent-progress-state-last-inspection-key state) key
             (che-agent-progress-state-same-inspection-count state)
             (if (eq kind 'inspection) 1 0)))
     (cond
      ((or (>= (che-agent-progress-state-same-inspection-count state)
                che-agent-progress-inspection-stop-threshold)
           (>= (che-agent-progress-state-review-count state)
               che-agent-progress-review-stop-threshold))
       (setf (che-agent-progress-state-stop-reason state)
             (format
              "Agent stopped after %d inspections without an evidence-backed progress report or bounded repeat intent (same observation: %d)"
              (che-agent-progress-state-review-count state)
              (che-agent-progress-state-same-inspection-count state)))
       (list :event 'stagnation-stopped
             :reason (che-agent-progress-state-stop-reason state)
             :review-count (che-agent-progress-state-review-count state)
             :inspection-count
             (che-agent-progress-state-same-inspection-count state)))
      ((and (null (che-agent-progress-state-reminder state))
            (or (>= (che-agent-progress-state-same-inspection-count state)
                    che-agent-progress-inspection-warning-threshold)
                (>= (che-agent-progress-state-review-count state)
                    che-agent-progress-review-warning-threshold)))
       (che-agent-progress--warning
        state
        (format "%d inspections need a task progress review (same observation: %d)"
                (che-agent-progress-state-review-count state)
                (che-agent-progress-state-same-inspection-count state))))
      (t nil))))
      (_ (error "Unknown Agent progress action: %S" kind)))))

(provide 'che-agent-progress)
;;; che-agent-progress.el ends here
