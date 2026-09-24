;;; chat-context-budget.el --- Context window budget and compaction policy -*- lexical-binding: t -*-

;; Copyright (C) 2026 chat.el contributors
;; License: 1PL (One Public License) - https://license.pub/1pl/

;;; Commentary:

;; A run has two budgets and they fail differently.  The step budget is a
;; count this client picks and can stop on gracefully.  The context budget
;; is a ceiling the provider imposes, and crossing it is a rejected request
;; rather than an orderly ending.
;;
;; Both go wrong the same way when the run cannot see them.  A run that does
;; not know how much room is left either wastes it -- reading whole files it
;; needed one line from -- or hoards it, declining useful work out of
;; caution.  So the usage is reported, and so is what happens when it fills
;; up: earlier history is summarized, not discarded.  Knowing that is what
;; separates "I am running out of room" from "my work is about to be lost",
;; and only the second is worth being anxious about.
;;
;; What may be summarized has to be said out loud, because the answer is not
;; obvious from the inside.  The leading system messages -- the prompt,
;; project instructions, remembered facts -- are the run's standing orders;
;; summarizing them would quietly change the task.  Everything after them is
;; history and can be compacted.
;;
;; That fixed region needs a ceiling of its own.  It grows through ordinary
;; use, a longer instructions file or a few more remembered facts, and
;; nothing about it shrinks on its own.  Without a cap it can crowd out the
;; room a run needs to work in, producing a session that can do nothing but
;; recite its own instructions.  `chat-context-protected-max-ratio' bounds
;; it, and overflow is reported rather than trimmed: silently dropping part
;; of a system prompt changes behaviour in a way nobody can trace back.

;;; Code:

(require 'cl-lib)
(require 'chat-context)
(require 'chat-event)
(require 'chat-session)
(require 'chat-model-capabilities)
(require 'json)
(require 'subr-x)

(defgroup chat-context-budget nil
  "How much context a run may use, and what it is told about that."
  :group 'chat)

(defcustom chat-context-reply-reserve-ratio 0.15
  "Fraction of the window held back for the model's own reply.

The window covers the request and the response together, so filling it
with history leaves nothing to answer with."
  :type 'number
  :group 'chat-context-budget)

(defcustom chat-context-protected-max-ratio 0.40
  "Largest share of usable context the fixed region may occupy.

The fixed region is the standing instructions, which compaction never
touches.  Past this share a session spends more of its window restating
its orders than doing the work, so the overflow is reported."
  :type 'number
  :group 'chat-context-budget)

(defcustom chat-context-compact-at-ratio 0.75
  "Share of usable context that triggers compaction and a warning."
  :type 'number
  :group 'chat-context-budget)

(defconst chat-context-budget-snapshot-metadata-key 'contextBudgetSnapshot
  "Session metadata key that owns the latest context-budget snapshot.")

(defconst chat-context-budget-snapshot-max-allocations 32
  "Hard bound for allocation rows decoded from session metadata.")

(defconst chat-context-budget-snapshot-fields
  '(revision capturedAtMs provider model window reservedOutput usable
             estimatedUsed providerInput providerOutput used remaining percent
             measurement protected protectedCap compactable
             compactionThresholdPercent compactionState allocations)
  "Exact fields in one durable context-budget snapshot.")

(defconst chat-context-budget-allocation-fields
  '(category label region policy share tokens)
  "Exact fields in one durable context-budget allocation row.")

(define-error 'chat-context-budget-invalid-snapshot
  "Invalid context-budget snapshot")

(cl-defstruct
    (chat-context-budget-snapshot
     (:constructor chat-context-budget-snapshot-create))
  "One immutable request-boundary context-budget projection."
  revision captured-at-ms provider model window reserved-output
  usable estimated-used provider-input provider-output used remaining percent
  measurement protected protected-cap compactable compaction-threshold-percent
  compaction-state allocations)

;; ------------------------------------------------------------------
;; Allocation
;; ------------------------------------------------------------------

;; A window is not one pool.  It is spent by several sources that grow for
;; unrelated reasons -- a tool set that got richer, an instructions file
;; that got longer, a conversation that ran on -- and any of them can
;; starve the others.
;;
;; What makes the categories worth separating is not their size but what
;; can be done when one overflows, which differs enough that a single
;; policy would be wrong for most of them:
;;
;;   demote   Honour what fits and move the excess to compactable.  Used
;;            for declared resident text, where the author's ordering
;;            decides what keeps its guarantee.
;;   compact  Summarize.  Used where a condensed record is still useful.
;;   trim     Drop entries outright.  Only for content that can be
;;            fetched again, such as file excerpts.
;;   warn     Report and change nothing.  Used for tool schemas: dropping
;;            one produces a call that fails at the provider instead of a
;;            context that fits, so the fix belongs to whoever enabled the
;;            tools.
;;
;; Shares are fractions of usable context rather than absolute counts, so
;; the table holds across models.  What does not scale is the cost of a
;; tool set: schemas cost what they cost regardless of the window, so on a
;; small model a full set will not fit its share.  That is a real
;; constraint rather than a defect in the table, and
;; `chat-context-allocation-minimum-window' reports it directly.

(defcustom chat-context-allocation
  '((system-prompt
     :share 0.04 :region fixed :policy warn
     :label "System prompt")
    (resident-rules
     :share 0.10 :region fixed :policy demote
     :label "Resident rules")
    (tool-definitions
     :share 0.12 :region fixed :policy warn
     :label "Tool definitions")
    (capability-packs
     :share 0.04 :region fixed :policy warn
     :label "Capability packs")
    (mcp-tools
     :share 0.03 :region fixed :policy warn
     :label "MCP and dynamic tools")
    (subagent-definitions
     :share 0.01 :region fixed :policy warn
     :label "Subagent definitions")
    (memory
     :share 0.03 :region fixed :policy trim
     :label "Long term memory")
    (notes-index
     :share 0.01 :region fixed :policy warn
     :label "Notes index")
    (knowledge-index
     :share 0.01 :region fixed :policy warn
     :label "Knowledge index")
    (project-notes
     :share 0.05 :region compactable :policy compact
     :label "Project instructions")
    (file-context
     :share 0.20 :region compactable :policy trim
     :label "File context")
    (conversation
     :share 0.36 :region compactable :policy compact
     :label "Conversation"))
  "How usable context is divided, and what happens when a share is exceeded.

Each entry is a category followed by a plist of `:share', its fraction of
usable context, `:region', either `fixed' or `compactable', `:policy',
one of `demote', `compact', `trim' or `warn', and `:label' for display.

The fixed shares must stay within `chat-context-protected-max-ratio' and
the whole table within 1.0, or the window is promised away twice."
  :type '(alist :key-type symbol :value-type plist)
  :group 'chat-context-budget)

(defun chat-context-allocation-entry (category)
  "Return the allocation plist for CATEGORY, or nil."
  (cdr (assq category chat-context-allocation)))

(defun chat-context-allocation-share (category)
  "Return the fraction of usable context allotted to CATEGORY."
  (or (plist-get (chat-context-allocation-entry category) :share) 0))

(defun chat-context-allocation-policy (category)
  "Return what happens when CATEGORY exceeds its share."
  (plist-get (chat-context-allocation-entry category) :policy))

(defun chat-context-allocation-label (category)
  "Return the display name of CATEGORY."
  (or (plist-get (chat-context-allocation-entry category) :label)
      (symbol-name category)))

(defun chat-context-allocation-region-share (region)
  "Return the total share of usable context assigned to REGION."
  (cl-loop for (_category . plist) in chat-context-allocation
           when (eq (plist-get plist :region) region)
           sum (plist-get plist :share)))

(defun chat-context-allocation-tokens (category window)
  "Return how many tokens CATEGORY may use given WINDOW."
  (floor (* (chat-context-budget-usable window)
            (chat-context-allocation-share category))))

(defun chat-context-allocation-table (window)
  "Return the allocation for WINDOW as a list of plists.

Each entry carries `:category', `:label', `:region', `:policy',
`:share' and `:tokens'."
  (mapcar
   (lambda (entry)
     (let ((category (car entry))
           (plist (cdr entry)))
       (list :category category
             :label (chat-context-allocation-label category)
             :region (plist-get plist :region)
             :policy (plist-get plist :policy)
             :share (plist-get plist :share)
             :tokens (chat-context-allocation-tokens category window))))
   chat-context-allocation))

(defun chat-context-allocation-minimum-window (category tokens)
  "Return the smallest window where CATEGORY can hold TOKENS.

The question a tool set actually raises: not whether it is too big, but
which models it fits on."
  (let ((share (chat-context-allocation-share category)))
    (if (<= share 0)
        nil
      (ceiling (/ tokens
                  (* share (- 1.0 chat-context-reply-reserve-ratio)))))))

(defun chat-context-allocation-check (category measured window)
  "Return a warning when MEASURED exceeds CATEGORY's share of WINDOW.

The wording follows the category's policy, because the remedy differs:
schemas have to be disabled by a person, whereas history condenses on its
own."
  (let ((allowed (chat-context-allocation-tokens category window)))
    (when (> measured allowed)
      (format
       "%s uses %d tokens, over its %d token share. %s"
       (chat-context-allocation-label category)
       measured allowed
       (pcase (chat-context-allocation-policy category)
         ('warn (format
                 (concat "Nothing is dropped, because a missing definition "
                         "fails at the provider instead of fitting. Disable "
                         "what is not needed, or move to a window of at "
                         "least %d tokens.")
                 (chat-context-allocation-minimum-window category measured)))
         ('demote "The excess is compactable, in document order.")
         ('compact "The excess is summarized.")
         ('trim "The excess is dropped and can be read again when needed.")
         (_ ""))))))

;; ------------------------------------------------------------------
;; Measuring
;; ------------------------------------------------------------------

(defun chat-context-window-for-model (provider &optional model options)
  "Return the validated selected window for PROVIDER, MODEL and OPTIONS.

MODEL defaults to PROVIDER's configured model.  Capability validation is
shared with request preflight, so budgeting cannot assume a larger window
than the selected model declares."
  (let* ((config (and provider (chat-llm-get-provider-config provider)))
         (model (or model (plist-get config :model))))
    (chat-model-capabilities-effective-context-window
     provider model options)))

(defun chat-context-budget-usable (window)
  "Return how much of WINDOW a request may fill.

The remainder is left for the reply, which shares the same window."
  (max 1 (floor (* window (- 1.0 chat-context-reply-reserve-ratio)))))

(defun chat-context-budget-measurable (messages)
  "Return the entries of MESSAGES this module can measure.

An estimate must never be able to fail a request.  Callers assemble a
context from several sources and a stray entry that is not a message is a
reason to report less, not a reason to abort the turn."
  (cl-remove-if-not #'chat-message-p messages))

(defun chat-context-budget-protected-tokens (messages)
  "Return the tokens MESSAGES spend on standing instructions.

Those are the leading system messages, which is exactly what compaction
refuses to cut, so measuring the same span keeps the two in agreement."
  (chat-context-total-tokens
   (car (chat-context--partition-system-messages
         (chat-context-budget-measurable messages)))))

(defun chat-context-budget-state
    (messages provider &optional model options overhead-tokens)
  "Return the context budget of MESSAGES for PROVIDER and MODEL as a plist.

Keys are `:window', `:usable', `:used', `:remaining', `:ratio',
`:message-used', `:overhead', `:protected', `:protected-cap',
`:protected-overflow', `:compactable' and `:should-compact'.
OPTIONS carries the exact request-level model configuration.  OVERHEAD-TOKENS
counts request material outside MESSAGES, such as native tool schemas.  It
consumes the window but cannot be reclaimed by compaction."
  (let* ((window (chat-context-window-for-model provider model options))
         (usable (chat-context-budget-usable window))
         (message-used (chat-context-total-tokens
                        (chat-context-budget-measurable messages)))
         (overhead (max 0 (or overhead-tokens 0)))
         (used (+ message-used overhead))
         (protected (chat-context-budget-protected-tokens messages))
         (cap (max 1 (floor (* usable chat-context-protected-max-ratio)))))
    (list :window window
          :usable usable
          :used used
          :message-used message-used
          :overhead overhead
          :remaining (max 0 (- usable used))
          :ratio (/ (float used) usable)
          :protected protected
          :protected-cap cap
          :protected-overflow (max 0 (- protected cap))
          :compactable (max 0 (- message-used protected))
          :should-compact (>= (/ (float used) usable)
                              chat-context-compact-at-ratio))))

(defun chat-context-budget-percent (state)
  "Return the share of usable context STATE reports as a whole number."
  (round (* 100 (plist-get state :ratio))))

;; ------------------------------------------------------------------
;; Durable UI snapshot
;; ------------------------------------------------------------------

(defun chat-context-budget--timestamp-ms ()
  "Return the current Unix time in milliseconds."
  (round (* 1000 (float-time))))

(defun chat-context-budget--snapshot-allocation-record (allocation)
  "Return the durable representation of ALLOCATION."
  `((category . ,(symbol-name (plist-get allocation :category)))
    (label . ,(plist-get allocation :label))
    (region . ,(symbol-name (plist-get allocation :region)))
    (policy . ,(symbol-name (plist-get allocation :policy)))
    (share . ,(plist-get allocation :share))
    (tokens . ,(plist-get allocation :tokens))))

(defun chat-context-budget--snapshot-record (snapshot)
  "Return SNAPSHOT as JSON-safe session metadata."
  `((revision . ,(chat-context-budget-snapshot-revision snapshot))
    (capturedAtMs . ,(chat-context-budget-snapshot-captured-at-ms snapshot))
    (provider . ,(symbol-name (chat-context-budget-snapshot-provider snapshot)))
    (model . ,(chat-context-budget-snapshot-model snapshot))
    (window . ,(chat-context-budget-snapshot-window snapshot))
    (reservedOutput . ,(chat-context-budget-snapshot-reserved-output snapshot))
    (usable . ,(chat-context-budget-snapshot-usable snapshot))
    (estimatedUsed . ,(chat-context-budget-snapshot-estimated-used snapshot))
    (providerInput . ,(chat-context-budget-snapshot-provider-input snapshot))
    (providerOutput . ,(chat-context-budget-snapshot-provider-output snapshot))
    (used . ,(chat-context-budget-snapshot-used snapshot))
    (remaining . ,(chat-context-budget-snapshot-remaining snapshot))
    (percent . ,(chat-context-budget-snapshot-percent snapshot))
    (measurement . ,(symbol-name
                      (chat-context-budget-snapshot-measurement snapshot)))
    (protected . ,(chat-context-budget-snapshot-protected snapshot))
    (protectedCap . ,(chat-context-budget-snapshot-protected-cap snapshot))
    (compactable . ,(chat-context-budget-snapshot-compactable snapshot))
    (compactionThresholdPercent
     . ,(chat-context-budget-snapshot-compaction-threshold-percent snapshot))
    (compactionState . ,(symbol-name
                         (chat-context-budget-snapshot-compaction-state snapshot)))
    (allocations
     . ,(vconcat
         (mapcar #'chat-context-budget--snapshot-allocation-record
                 (chat-context-budget-snapshot-allocations snapshot))))))

(defun chat-context-budget--canonical-object (record fields label)
  "Return RECORD with exact FIELDS canonicalized, or reject LABEL."
  (unless (proper-list-p record)
    (signal 'chat-context-budget-invalid-snapshot
            (list label "not an object")))
  (let (result)
    (dolist (entry record)
      (unless (consp entry)
        (signal 'chat-context-budget-invalid-snapshot
                (list label "invalid field" entry)))
      (let* ((raw-key (car entry))
             (name (cond ((symbolp raw-key) (symbol-name raw-key))
                         ((stringp raw-key) raw-key)
                         (t nil)))
             (key (and name
                       (seq-find (lambda (field)
                                   (equal name (symbol-name field)))
                                 fields))))
        (unless key
          (signal 'chat-context-budget-invalid-snapshot
                  (list label "unknown field" raw-key)))
        (when (assq key result)
          (signal 'chat-context-budget-invalid-snapshot
                  (list label "duplicate field" key)))
        (push (cons key (cdr entry)) result)))
    (dolist (field fields)
      (unless (assq field result)
        (signal 'chat-context-budget-invalid-snapshot
                (list label "missing field" field))))
    (nreverse result)))

(defun chat-context-budget--closed-symbol (value allowed field)
  "Return VALUE as one member of ALLOWED, or reject FIELD."
  (let* ((name (cond ((symbolp value) (symbol-name value))
                     ((stringp value) value)
                     (t nil)))
         (result (and name
                      (seq-find (lambda (candidate)
                                  (equal name (symbol-name candidate)))
                                allowed))))
    (or result
        (signal 'chat-context-budget-invalid-snapshot
                (list "invalid" field value)))))

(defun chat-context-budget--snapshot-allocation (record)
  "Decode and validate one allocation RECORD."
  (setq record
        (chat-context-budget--canonical-object
         record chat-context-budget-allocation-fields "context allocation"))
  (let ((category
         (chat-context-budget--closed-symbol
          (alist-get 'category record) (mapcar #'car chat-context-allocation)
          "category"))
        (region
         (chat-context-budget--closed-symbol
          (alist-get 'region record) '(fixed compactable) "region"))
        (policy
         (chat-context-budget--closed-symbol
          (alist-get 'policy record) '(demote compact trim warn) "policy")))
    (unless (and (stringp (alist-get 'label record))
                 (numberp (alist-get 'share record))
                 (integerp (alist-get 'tokens record)))
      (signal 'chat-context-budget-invalid-snapshot (list record)))
    (list :category category
          :label (alist-get 'label record)
          :region region
          :policy policy
          :share (alist-get 'share record)
          :tokens (alist-get 'tokens record))))

(defun chat-context-budget--optional-nonnegative-integer-p (value)
  "Return non-nil when VALUE is nil or a nonnegative integer."
  (or (null value) (and (integerp value) (>= value 0))))

(defun chat-context-budget--known-providers (session)
  "Return provider symbols currently known for SESSION snapshot decoding."
  (delete-dups
   (cons (chat-session-model-id session)
         (and (boundp 'chat-llm-providers)
              (mapcar #'car chat-llm-providers)))))

(defun chat-context-budget--decode-snapshot (record known-providers)
  "Decode exact durable snapshot RECORD using KNOWN-PROVIDERS."
  (setq record
        (chat-context-budget--canonical-object
         record chat-context-budget-snapshot-fields "context snapshot"))
  (let ((provider
         (chat-context-budget--closed-symbol
          (alist-get 'provider record) known-providers "provider"))
        (model (alist-get 'model record))
        (measurement (alist-get 'measurement record))
        (compaction-state
         (alist-get 'compactionState record))
        (allocations (alist-get 'allocations record)))
    (unless (and (stringp model) (not (string-empty-p model))
                 (member measurement '("estimated" "provider-reported"))
                 (member compaction-state '("within-limit" "required"))
                 (vectorp allocations)
                 (<= (length allocations)
                     chat-context-budget-snapshot-max-allocations)
                 (chat-context-budget--optional-nonnegative-integer-p
                  (alist-get 'providerInput record))
                 (chat-context-budget--optional-nonnegative-integer-p
                  (alist-get 'providerOutput record))
                 (cl-every
                  #'integerp
                  (mapcar
                   (lambda (key) (alist-get key record))
                   '(revision capturedAtMs window reservedOutput usable
                     estimatedUsed used remaining percent protected protectedCap
                     compactable compactionThresholdPercent))))
      (signal 'chat-context-budget-invalid-snapshot (list record)))
    (chat-context-budget-snapshot-create
     :revision (alist-get 'revision record)
     :captured-at-ms (alist-get 'capturedAtMs record)
     :provider provider
     :model model
     :window (alist-get 'window record)
     :reserved-output (alist-get 'reservedOutput record)
     :usable (alist-get 'usable record)
     :estimated-used (alist-get 'estimatedUsed record)
     :provider-input (alist-get 'providerInput record)
     :provider-output (alist-get 'providerOutput record)
     :used (alist-get 'used record)
     :remaining (alist-get 'remaining record)
     :percent (alist-get 'percent record)
     :measurement
     (chat-context-budget--closed-symbol
      measurement '(estimated provider-reported) "measurement")
     :protected (alist-get 'protected record)
     :protected-cap (alist-get 'protectedCap record)
     :compactable (alist-get 'compactable record)
     :compaction-threshold-percent
     (alist-get 'compactionThresholdPercent record)
     :compaction-state
     (chat-context-budget--closed-symbol
      compaction-state '(within-limit required) "compactionState")
     :allocations
     (mapcar #'chat-context-budget--snapshot-allocation
             (append allocations nil)))))

(defun chat-context-budget-current-snapshot (session)
  "Return SESSION's latest durable context-budget snapshot, or nil."
  (when-let ((record (chat-session-metadata-get
                      session chat-context-budget-snapshot-metadata-key)))
    (chat-context-budget--decode-snapshot
     record (chat-context-budget--known-providers session))))

(defun chat-context-budget--emit-snapshot (session snapshot)
  "Publish the content-free update event for SESSION and SNAPSHOT."
  (chat-event-emit
   'context-budget-updated
   :session-id (chat-session-id session)
   :source 'context-budget
   :payload
   `((revision . ,(chat-context-budget-snapshot-revision snapshot))
     (provider . ,(symbol-name
                    (chat-context-budget-snapshot-provider snapshot)))
     (model . ,(chat-context-budget-snapshot-model snapshot))
     (percent . ,(chat-context-budget-snapshot-percent snapshot))
     (measurement . ,(symbol-name
                       (chat-context-budget-snapshot-measurement snapshot)))
     (compaction_state
      . ,(symbol-name
          (chat-context-budget-snapshot-compaction-state snapshot))))))

(defun chat-context-budget--store-snapshot (session snapshot)
  "Persist SNAPSHOT as SESSION's latest projection and publish its event."
  (chat-session-metadata-set
   session chat-context-budget-snapshot-metadata-key
   (chat-context-budget--snapshot-record snapshot))
  (when chat-session-auto-save
    (unless (chat-session-save-state session)
      (error "Failed to persist context-budget snapshot")))
  (chat-context-budget--emit-snapshot session snapshot)
  snapshot)

(cl-defun chat-context-budget-record-snapshot
    (session state provider model &key provider-input provider-output)
  "Record request STATE for SESSION, PROVIDER and concrete MODEL.

PROVIDER-INPUT and PROVIDER-OUTPUT are normalized provider measurements.
The local estimate is retained even when the provider later reports exact
usage, so the two facts never overwrite or masquerade as each other."
  (when session
    (unless (and (listp state) provider (symbolp provider)
                 (stringp model) (not (string-empty-p model)))
      (error "A context snapshot needs state, provider, and concrete model"))
    (let* ((previous (chat-context-budget-current-snapshot session))
           (window (plist-get state :window))
           (usable (plist-get state :usable))
           (estimated (plist-get state :used))
           (reported (and (numberp provider-input)
                          (max 0 (truncate provider-input))))
           (output (and (numberp provider-output)
                        (max 0 (truncate provider-output))))
           (used (or reported estimated))
           (snapshot
            (chat-context-budget-snapshot-create
             :revision (1+ (if previous
                               (chat-context-budget-snapshot-revision previous)
                             0))
             :captured-at-ms (chat-context-budget--timestamp-ms)
             :provider provider :model model
             :window window :reserved-output (- window usable) :usable usable
             :estimated-used estimated :provider-input reported
             :provider-output output :used used
             :remaining (max 0 (- usable used))
             :percent (round (* 100 (/ (float used) usable)))
             :measurement (if reported 'provider-reported 'estimated)
             :protected (plist-get state :protected)
             :protected-cap (plist-get state :protected-cap)
             :compactable (plist-get state :compactable)
             :compaction-threshold-percent
             (round (* 100 chat-context-compact-at-ratio))
             :compaction-state
             (if (>= (/ (float used) usable) chat-context-compact-at-ratio)
                 'required
               'within-limit)
             :allocations (chat-context-allocation-table window))))
      (chat-context-budget--store-snapshot session snapshot))))

(defun chat-context-budget-record-provider-usage
    (session provider model usage)
  "Merge normalized provider USAGE into SESSION's current snapshot."
  (when-let ((snapshot (and session
                            (chat-context-budget-current-snapshot session))))
    (when (and (eq provider (chat-context-budget-snapshot-provider snapshot))
               (equal model (chat-context-budget-snapshot-model snapshot))
               (listp usage)
               (or (numberp (plist-get usage :input-tokens))
                   (numberp (plist-get usage :output-tokens))))
      (let ((state
             (list :window (chat-context-budget-snapshot-window snapshot)
                   :usable (chat-context-budget-snapshot-usable snapshot)
                   :used (chat-context-budget-snapshot-estimated-used snapshot)
                   :protected (chat-context-budget-snapshot-protected snapshot)
                   :protected-cap
                   (chat-context-budget-snapshot-protected-cap snapshot)
                   :compactable
                   (chat-context-budget-snapshot-compactable snapshot)
                   :should-compact
                   (eq (chat-context-budget-snapshot-compaction-state snapshot)
                       'required))))
        (chat-context-budget-record-snapshot
         session state provider model
         :provider-input (plist-get usage :input-tokens)
         :provider-output (plist-get usage :output-tokens))))))

;; ------------------------------------------------------------------
;; What the model is told
;; ------------------------------------------------------------------

(defun chat-context-budget-policy-note ()
  "Return the standing description of how context is managed.

States the rule rather than a number, so it is identical on every step
and says what the run should do about it."
  (concat
   "Context policy: when the context fills up, earlier history is "
   "summarized rather than deleted, so nothing is lost outright but "
   "detail is. Read what you need and not more: prefer targeted reads "
   "over whole files, and write down what you concluded rather than "
   "quoting at length, because a conclusion survives summarizing and raw "
   "output may not.\n\n"
   "Your standing instructions -- this prompt, project instructions and "
   "remembered facts -- are never summarized. Everything after them can "
   "be."))

(defun chat-context-budget-note (state)
  "Return the standing context note for STATE, including current usage."
  (format
   (concat "Context budget: about %d of %d usable tokens are in play "
           "(%d%%), leaving room for roughly %d more.\n\n%s")
   (plist-get state :used)
   (plist-get state :usable)
   (chat-context-budget-percent state)
   (plist-get state :remaining)
   (chat-context-budget-policy-note)))

(defun chat-context-budget-reminder (state)
  "Return a reminder for STATE when context is tight, or nil.

Tells the run what to do about it, not merely that it is happening: the
useful action before a summary is to record conclusions while the raw
material is still in view."
  (when (plist-get state :should-compact)
    (format
     (concat
      "[context budget] %d%% of the usable context is in play, about %d "
      "tokens left. Earlier history will be summarized soon. Finish what "
      "depends on detail you have already read, and state any conclusion "
      "you want to keep -- a summary preserves what you wrote down, not "
      "what you merely looked at.")
     (chat-context-budget-percent state)
     (plist-get state :remaining))))

;; ------------------------------------------------------------------
;; The fixed region's ceiling
;; ------------------------------------------------------------------

(defun chat-context-budget-protected-overflow-p (state)
  "Return non-nil when STATE reports standing instructions over the cap."
  (> (plist-get state :protected-overflow) 0))

(defun chat-context-budget-overflow-warning (state)
  "Return the operator-facing warning for STATE, or nil when in bounds.

Addressed to whoever configured the session rather than to the model:
the fix is to shorten the instructions or raise the cap, and neither is
something a run can do for itself."
  (when (chat-context-budget-protected-overflow-p state)
    (format
     (concat
      "Standing instructions use %d tokens, %d over the %d token cap "
      "(%.0f%% of usable context). A session this front-loaded has little "
      "room left to work in. Shorten the project instructions or "
      "remembered facts, or raise `chat-context-protected-max-ratio'.")
     (plist-get state :protected)
     (plist-get state :protected-overflow)
     (plist-get state :protected-cap)
     (* 100 chat-context-protected-max-ratio))))

(defun chat-context-budget-measure-tool-schemas (tools)
  "Return the estimated token cost of encoded TOOLS.

An empty tool menu costs nothing.  Measure the frozen request value whenever
one exists so budgeting and transport cannot observe different tool sets."
  (if tools
      (chat-context-count-tokens (or (ignore-errors (json-encode tools)) ""))
    0))

(defun chat-context-budget--measure-tools ()
  "Return the tokens the currently advertised tool schemas cost, or nil.

Measured by encoding what is actually sent rather than by counting tools,
because schema size is what fills a window and tools differ wildly in how
much of it they describe."
  (when (fboundp 'chat-tool-caller-provider-tools)
    (when-let ((tools (ignore-errors (chat-tool-caller-provider-tools))))
      (chat-context-budget-measure-tool-schemas tools))))

(defun chat-context-budget-measurements (session)
  "Return measured tokens per category for SESSION as an alist.

Only categories with a cheap and honest measurement appear.  A source
this cannot see is left out rather than estimated, since a number nobody
can trace is worse than an admitted gap."
  (let ((measured nil))
    (when-let ((tools (chat-context-budget--measure-tools)))
      (push (cons 'tool-definitions tools) measured))
    (when (fboundp 'chat-memory-snippet)
      (when-let ((snippet (ignore-errors (chat-memory-snippet session))))
        (push (cons 'memory (chat-context-count-tokens snippet)) measured)))
    (when (fboundp 'chat-notes-prompt-index)
      (when-let ((index (ignore-errors (chat-notes-prompt-index))))
        (push (cons 'notes-index (chat-context-count-tokens index)) measured)))
    (when (fboundp 'chat-knowledge-prompt-index)
      (when-let ((index (ignore-errors (chat-knowledge-prompt-index))))
        (push (cons 'knowledge-index (chat-context-count-tokens index))
              measured)))
    (when (and session (fboundp 'chat-project-instructions-partitioned))
      (when-let* ((dir (or (chat-session-working-directory session)
                           default-directory))
                  (parts (ignore-errors
                           (chat-project-instructions-partitioned dir))))
        (when-let ((resident (plist-get parts :resident)))
          (push (cons 'resident-rules
                      (chat-context-count-tokens resident))
                measured))
        (when-let ((notes (plist-get parts :compactable)))
          (push (cons 'project-notes (chat-context-count-tokens notes))
                measured))))
    (when session
      (push (cons 'conversation
                  (chat-context-total-tokens
                   (chat-context-budget-measurable
                    (chat-session-messages session))))
            measured))
    (nreverse measured)))

;;;###autoload
(defun chat-context-budget-panel ()
  "Show how this session's context window is divided and what it holds.

Allowances come from `chat-context-allocation'; measurements cover the
sources that can be counted directly.  A category with no measurement is
shown as unmeasured rather than guessed at."
  (interactive)
  (let* ((session (and (boundp 'chat--current-session) chat--current-session))
         (provider (and session (chat-session-model-id session)))
         (model (and session (chat-session-model-name session)))
         (window (chat-context-window-for-model provider model))
         (measured (chat-context-budget-measurements session))
         (state (and session
                     (chat-context-budget-state
                      (chat-session-messages session) provider model))))
    (with-current-buffer (get-buffer-create "*chat context budget*")
      (let ((inhibit-read-only t))
        (erase-buffer)
        (insert (format "Context window: %d tokens, %d usable after the "
                        window (chat-context-budget-usable window))
                (format "%.0f%% reply reserve\n"
                        (* 100 chat-context-reply-reserve-ratio)))
        (when state
          (insert (format "In play: %d tokens (%d%%), %d left\n"
                          (plist-get state :used)
                          (chat-context-budget-percent state)
                          (plist-get state :remaining))))
        (insert "\n")
        (insert (format "%-24s %-12s %-8s %6s %10s %10s\n"
                        "Category" "Region" "Overflow" "Share" "Allowed" "Measured"))
        (insert (make-string 74 ?-) "\n")
        (dolist (row (chat-context-allocation-table window))
          (let* ((category (plist-get row :category))
                 (hit (assq category measured)))
            (insert (format "%-24s %-12s %-8s %5.0f%% %10d %10s\n"
                            (plist-get row :label)
                            (plist-get row :region)
                            (plist-get row :policy)
                            (* 100 (plist-get row :share))
                            (plist-get row :tokens)
                            (if hit (number-to-string (cdr hit)) "-")))))
        (insert "\n")
        (dolist (hit measured)
          (when-let ((warning (chat-context-allocation-check
                               (car hit) (cdr hit) window)))
            (insert warning "\n")))
        (goto-char (point-min))
        (special-mode))
      (display-buffer (current-buffer)))))

;;;###autoload
(defun chat-context-budget-report ()
  "Report the context budget of the current session.

Shows what the fixed region costs, because that is the number a person
can act on: history compacts itself, standing instructions do not."
  (interactive)
  (let ((session (and (boundp 'chat--current-session) chat--current-session)))
    (unless session
      (user-error "No chat session in this buffer"))
    (let* ((state (chat-context-budget-state
                   (chat-session-messages session)
                   (chat-session-model-id session)
                   (chat-session-model-name session)))
           (warning (chat-context-budget-overflow-warning state)))
      (message
       "Context: %d/%d usable (%d%%), %d left. Fixed %d of %d allowed.%s"
       (plist-get state :used)
       (plist-get state :usable)
       (chat-context-budget-percent state)
       (plist-get state :remaining)
       (plist-get state :protected)
       (plist-get state :protected-cap)
       (if warning (concat "\n" warning) "")))))

(defun chat-context-budget-compaction-limit
    (provider &optional model options overhead-tokens)
  "Return the message compaction threshold for PROVIDER and MODEL.

Compaction fires ahead of the usable ceiling, so history is summarized
while there is still working room instead of after the window has filled.
Derived from the model's own window scaled by
`chat-context-compact-at-ratio' -- the same share that raises the
compaction reminder, so remind and compact agree.  OVERHEAD-TOKENS is removed
because native schemas and other request overhead cannot be compacted."
  (max 1
       (- (floor (* (chat-context-budget-usable
                     (chat-context-window-for-model provider model options))
                    chat-context-compact-at-ratio))
          (max 0 (or overhead-tokens 0)))))

(provide 'chat-context-budget)
;;; chat-context-budget.el ends here
