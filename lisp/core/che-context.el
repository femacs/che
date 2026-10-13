;;; che-context.el --- Context window management -*- lexical-binding: t -*-

;; Copyright (C) 2026 che contributors

;;; Commentary:
;; Manages conversation context window for long conversations.

;;; Code:

(require 'cl-lib)
(require 'che-session)
(require 'che-scratch)
(require 'che-event)
(require 'che-model-runtime)
(require 'che-runtime-identity)
(require 'json)
(require 'subr-x)

(define-error 'che-context-compaction-pending "Context summary publication pending")

(defcustom che-context-max-tokens 131072
  "Fallback token budget when a caller omits an explicit limit.

Agent runs pass the model-window compaction limit instead.  This default
only applies to manual compact and other direct `che-context-*'
callers that do not supply `max-tokens'."
  :type 'integer
  :group 'chat)

(defcustom che-context-summary-max-chars 600
  "Maximum characters kept in a short synthetic context summary."
  :type 'integer
  :group 'chat)

(defcustom che-context-durable-summary-max-chars 2400
  "Maximum characters kept in a durable session summary."
  :type 'integer
  :group 'chat)

(defcustom che-context-auto-compact t
  "When non-nil, persist a summary before an over-budget agent step."
  :type 'boolean
  :group 'chat)

(defcustom che-context-compaction-keep-share 0.25
  "Share of the compaction limit kept verbatim after a compaction.

Everything older is replaced by the summary.  The share is what decides how
much fidelity a compaction buys back: a larger tail keeps more of the
conversation word for word, a smaller one leaves more room to keep working.
At the default compaction limit this keeps roughly a sixth of the window."
  :type 'number
  :group 'chat)

(defcustom che-context-summarization-input-max-ratio 0.5
  "Share of the window the summarization input may take.

A summarization request shares the same window as any other request, so the
segment it is asked to compress has to fit.  A segment larger than this is
summarized from its digest instead of its full text, which is the difference
between a compaction that always works and one that fails on a long session."
  :type 'number
  :group 'chat)

(defcustom che-context-summary-message-max-chars 4000
  "Maximum characters one message contributes to a summarization input."
  :type 'integer
  :group 'chat)

(defconst che-context-summary-sections
  '("Goal" "Constraints & Preferences" "Progress" "Key Decisions"
    "Next Steps" "Critical Context")
  "Sections a durable summary must have, in order.

Fixed sections are what makes a summary checkable and what keeps two
compactions of the same conversation comparable, instead of each one inventing
its own prose shape.")

(defcustom che-context-image-token-estimate 1024
  "Conservative token estimate for one image content part."
  :type 'integer
  :group 'chat)

(defun che-context--non-ascii-count (text)
  "Count TEXT's non-ASCII characters without changing caller match state."
  (let ((case-fold-search nil))
    (save-match-data
      (if (string-match-p "[^\0-\177]" text)
          (length (replace-regexp-in-string "[\0-\177]+" "" text t t))
        0))))

(defvar che-context-token-estimate-scale 1.0
  "Receipt-derived multiplier bound only during request budget projection.")

(defun che-context-count-tokens (text)
  "Estimate token count for TEXT without undercounting multilingual input.

ASCII prose averages about four characters per token.  CJK and many other
non-ASCII scripts are commonly much closer to one character per token, so a
single divisor for the whole string can overrun a provider window badly."
  (let* ((text (or text ""))
         (non-ascii (che-context--non-ascii-count text)))
    (ceiling (* che-context-token-estimate-scale
                (+ (ceiling (- (length text) non-ascii) 4) non-ascii)))))

(defun che-context--tool-calls-snippet (msg)
  "Return a short snippet of tool calls from MSG."
  (when-let ((tool-calls (che-message-tool-calls msg)))
    (che-context--message-snippet
     (mapconcat (lambda (call)
                  ;; Each piece is cut to snippet length before being
                  ;; joined, so one tool call carrying a file does not
                  ;; get copied whole to contribute a few words.
                  (format "%s %s"
                          (plist-get call :name)
                          (che-context--snippet-head
                           (format "%s" (or (plist-get call :arguments) "")))))
                tool-calls
                " | "))))

(defvar che-context--argument-buffer nil
  "Owned reusable buffer for structured argument budget inspection.")

(defvar che-context--argument-buffer-busy nil
  "Non-nil while a budget inspection owns the reusable buffer.")

(defun che-context--structured-argument-tokens (arguments)
  "Count ARGUMENTS using the wire JSON printer without per-call buffer churn."
  (let* ((nested che-context--argument-buffer-busy)
         (buffer
          (if nested
              (generate-new-buffer " *che-context-argument-reentrant*")
            (or (and (buffer-live-p che-context--argument-buffer)
                     che-context--argument-buffer)
                (setq che-context--argument-buffer
                      (generate-new-buffer " *che-context-argument-budget*")))))
         (che-context--argument-buffer-busy t))
    (unwind-protect
        (with-current-buffer buffer
          (let ((standard-output buffer)
                (inhibit-modification-hooks t))
            (setq buffer-undo-list t)
            (erase-buffer)
            ;; This is the printer used by json-encode; its wrapper creates
            ;; and kills a buffer, invoking installed UI advice on every call.
            (json--print arguments)
            (che-context-count-tokens (buffer-string))))
      (when (buffer-live-p buffer)
        (with-current-buffer buffer
          (let ((inhibit-modification-hooks t)) (erase-buffer)))
        (when nested (kill-buffer buffer))))))

(defun che-context-unload-function ()
  "Release the context module's owned argument inspection buffer."
  (when (buffer-live-p che-context--argument-buffer)
    (kill-buffer che-context--argument-buffer))
  (setq che-context--argument-buffer nil)
  nil)

(defun che-context--argument-tokens (arguments)
  "Estimate tokens for tool call ARGUMENTS as the request will encode them.
Mirrors `che-llm--tool-call-payload': a string goes out as itself, and
anything else is JSON on the wire."
  (cond
   ((stringp arguments) (che-context-count-tokens arguments))
   ((null arguments) 0)
   (t (che-context--structured-argument-tokens arguments))))

(defun che-context--content-part-tokens (part)
  "Estimate the extra request tokens contributed by typed PART."
  (pcase (che-content-part-type part)
    ('image che-context-image-token-estimate)
    ('file
     ;; Do not reread a potentially large attachment on every budget pass.
     ;; Three bytes per token is conservative for source and CJK text, and
     ;; keeps binary document requests from being treated as free.
     (+ 8 (ceiling (/ (che-content-part-size part) 3.0))))
    (_ 0)))

(defun che-context-message-tokens (msg)
  "Estimate token count for MSG as the request will carry it.

Counted from the fields that go on the wire, not from the snippets a
summary would show.  Those snippets are capped at 120 characters, so a
100KB tool result -- which the request carries in full and which is some
25,000 tokens -- was counted as 30.  Measured on a 41-message coding
session, that under-counted the context by 8.4x, which is how a budget
comes to believe it has room the provider will refuse.

Counting by `length' also stops the estimate from building the strings it
was throwing away: the snippets concatenated every tool result and ran a
regexp over the whole thing to keep a preview, and this runs for every
message on every send."
  (+ 4
     (che-context-count-tokens (che-message-text msg))
     (cl-loop for part in (che-message-parts msg)
              sum (che-context--content-part-tokens part))
     (cl-loop for call in (che-message-tool-calls msg)
              sum (+ (che-context-count-tokens (or (plist-get call :name) ""))
                     (che-context--argument-tokens
                      (plist-get call :arguments))))))

(defun che-context-total-tokens (msgs)
  "Calculate total token count for MSGS."
  (if msgs
      (apply #'+ (mapcar #'che-context-message-tokens msgs))
    0))

(defun che-context--message-role-name (msg)
  "Return a readable role name for MSG."
  (string-remove-prefix ":" (symbol-name (che-message-role msg))))

(defconst che-context--snippet-columns 120
  "Display columns a snippet is allowed.")

(defun che-context--snippet-head (text)
  "Return enough of TEXT for a snippet, and no more.

The cap is in columns and the input can be a whole file, so the head is
taken first: collapsing whitespace across 100KB to keep 120 characters of
it allocates the 100KB twice over.  Four characters per column covers
whitespace runs collapsing and leaves the truncation below to do the
exact work.  Zero-width and combining characters can defeat the bound, so
this is a cheap head rather than a promise."
  (let ((text (or text "")))
    (if (<= (length text) (* 4 che-context--snippet-columns))
        text
      (substring text 0 (* 4 che-context--snippet-columns)))))

(defun che-context--message-snippet (text)
  "Return a short snippet for TEXT."
  (let* ((head (che-context--snippet-head text))
         (clean (replace-regexp-in-string "[\n\r\t ]+" " " head))
         (trimmed (string-trim clean)))
    (truncate-string-to-width trimmed che-context--snippet-columns nil nil t)))

(defun che-context--summarize-message (msg)
  "Return a one line summary for MSG."
  (let* ((role (che-context--message-role-name msg))
         (content (che-context--message-snippet (che-message-content msg)))
         (tool-calls (che-context--tool-calls-snippet msg)))
    (string-trim
     (mapconcat #'identity
                (delq nil
                      (list role
                            (unless (string-blank-p content) content)
                            (when tool-calls
                              (format "tool-calls %s" tool-calls))))
                ": "))))

(defun che-context--summary-message (msgs)
  "Build a synthetic system summary for MSGS."
  (let* ((lines (mapcar #'che-context--summarize-message msgs))
         (body (truncate-string-to-width
                (mapconcat #'identity lines "\n")
                che-context-summary-max-chars nil nil t)))
    (make-che-message
     :id "context-summary"
     :role :system
     :content (concat "Earlier conversation summary:\n" body)
     :timestamp (current-time))))

(defun che-context--summary-metadata (entry)
  "Return metadata alist from summary ENTRY."
  (cdr (assoc 'metadata entry)))

(defun che-context--summary-metadata-set (entry key value)
  "Set KEY to VALUE in summary ENTRY metadata."
  (let* ((metadata-cell (assoc 'metadata entry))
         (metadata (cdr metadata-cell))
         (cell (assoc key metadata)))
    (if cell
        (setcdr cell value)
      (setcdr metadata-cell (cons (cons key value) metadata)))
    value))

(defun che-context--identity-stale (session result)
  "Record and signal stale compaction identity RESULT for SESSION."
  (che-event-emit
   'compaction-identity-stale
   :session-id (che-session-id session)
   :source 'context
   :payload
   `((reason . ,(symbol-name (plist-get result :reason)))
     (snapshot_id . ,(plist-get result :snapshot-id))
     (actual_snapshot_id . ,(plist-get result :actual-snapshot-id))
     (changed_fields .
                     ,(vconcat
                       (mapcar #'symbol-name
                               (plist-get result :changed-fields))))))
  (signal 'che-runtime-identity-stale
          (list (plist-get result :reason)
                (plist-get result :changed-fields))))

(defun che-context--synchronize-summary-identities (session entry)
  "Validate or refresh ENTRY's active identities for SESSION.

The same runtime refreshes deliberate lifecycle changes at each model
boundary.  A different runtime must first prove exact identity continuity."
  (let* ((metadata (che-context--summary-metadata entry))
         (expected (cdr (assoc 'identitySnapshot metadata)))
         (owner-runtime (cdr (assoc 'identityRuntimeId metadata)))
         (same-runtime
          (equal owner-runtime che-runtime-identity-runtime-id)))
    (unless (che-runtime-identity-snapshot-valid-p expected)
      (che-context--identity-stale
       session '(:reason invalid-snapshot :changed-fields (snapshot))))
    (unless same-runtime
      (let ((result (che-runtime-identity-verify session expected)))
        (unless (eq (plist-get result :status) 'valid)
          (che-context--identity-stale session result))))
    (let ((current
           (condition-case _err
               (che-runtime-identity-capture session)
             (che-runtime-identity-invalid
              (che-context--identity-stale
               session
               `(:reason invalid-current-state
                 :snapshot-id ,(alist-get 'snapshotId expected)
                 :changed-fields (current-state)))))))
      (when (or (not same-runtime)
                (not (equal (alist-get 'snapshotId expected)
                            (alist-get 'snapshotId current))))
        (che-session-update-summary-metadata
         session (alist-get 'id entry)
         `((identitySnapshot . ,current)
           (identityRuntimeId . ,che-runtime-identity-runtime-id)))))))

(defun che-context--summary-through-id (entry)
  "Return the covered message id from summary ENTRY."
  (when entry
    (let ((metadata (che-context--summary-metadata entry)))
      (or (cdr (assoc 'throughMessageId metadata))
          (cdr (assoc "throughMessageId" metadata))))))

(defun che-context--latest-session-summary (session)
  "Return the latest durable summary for SESSION."
  (car (last (che-session-summaries session))))

(defun che-context--summary-covered-index (session entry)
  "Return the message index covered by summary ENTRY in SESSION."
  (when-let ((id (che-context--summary-through-id entry)))
    (cl-position id (che-session-messages session)
                 :key #'che-message-id
                 :test #'equal)))

(defun che-context--leading-system-count (messages)
  "Return the number of leading system MESSAGES."
  (length (car (che-context--partition-system-messages messages))))

(defun che-context-compaction-plan (session max-tokens)
  "Return a safe compaction plan for SESSION under MAX-TOKENS.

A plan is the exact range one compaction would replace, so a caller that
wants to dump or re-summarize that range does not have to guess it again."
  (let* ((messages (che-session-messages session))
         (latest (che-context--latest-session-summary session))
         (covered (che-context--summary-covered-index session latest))
         (start (max (che-context--leading-system-count messages)
                     (if covered (1+ covered) 0)))
         (keep-budget (max 1 (floor (* max-tokens
                                       che-context-compaction-keep-share))))
         (tokens 0)
         ;; The newest message is never covered, whatever the budget says:
         ;; a summary may describe what was said, but the thing being
         ;; answered right now has to be there verbatim.
         (keep-start (max start (1- (length messages)))))
    (cl-loop for index downfrom (1- (length messages)) to start
             for message = (nth index messages)
             for cost = (che-context-message-tokens message)
             while (<= (+ tokens cost) keep-budget)
             do (setq tokens (+ tokens cost)
                      keep-start index))
    (let* ((max-cut (- keep-start 1))
           (safe-cut (and (>= max-cut start)
                          (che-session-tool-pair-safe-cut-index
                           session max-cut))))
      (when (and safe-cut (>= safe-cut start))
        (list :start start
              :cut safe-cut
              :messages (cl-subseq messages start (1+ safe-cut))
              :previous latest)))))

(defun che-context--digest-recent-excerpts (messages max-chars)
  "Return newest MESSAGES excerpts in order within MAX-CHARS."
  (let ((remaining (max 0 max-chars))
        (pending (reverse messages))
        lines)
    (while (and pending (> remaining 0))
      (let* ((line (che-context--summarize-message (pop pending)))
             (cost (+ (length line) (if lines 1 0))))
        (if (<= cost remaining)
            (progn (push line lines) (cl-decf remaining cost))
          (unless lines
            (push (substring line 0 (min remaining (length line))) lines))
          (setq remaining 0))))
    (string-join lines "\n")))

(defun che-context--durable-summary-text (previous messages)
  "Build bounded local excerpts from PREVIOUS and newly covered MESSAGES."
  (let* ((cap (max 0 che-context-durable-summary-max-chars))
         (prior (cdr (assoc 'summary previous)))
         (prior (and (stringp prior) (not (string-blank-p prior)) prior)))
    (if (null messages)
        (if prior (substring prior (max 0 (- (length prior) cap))) "")
      (let* ((prior-label "Earlier excerpts:\n")
             (recent-label "New excerpts:\n")
             (prior-cap (if prior (min (/ cap 3)
                                      (max 0 (- cap (length recent-label) 1))) 0))
             (prior-section
              (when (> prior-cap (length prior-label))
                (concat prior-label
                        (substring prior
                                   (max 0 (- (length prior)
                                             (- prior-cap (length prior-label))))))))
             (recent-cap (- cap (if prior-section
                                    (1+ (length prior-section)) 0)
                            (length recent-label)))
             (recent (che-context--digest-recent-excerpts messages recent-cap))
             (text (concat (when prior-section (concat prior-section "\n"))
                           recent-label recent)))
        (substring text 0 (min cap (length text)))))))

(defun che-context-digest-for-plan (plan)
  "Return the deterministic digest that covers PLAN.

This is the summary that always exists: it needs no request, cannot be too
large, and is what a session falls back to when a model-written summary is
impossible."
  (che-context--durable-summary-text
   (plist-get plan :previous) (plist-get plan :messages)))

(defun che-context-persist-compaction (session plan summary kind &optional continuation)
  "Commit SUMMARY for PLAN, publishing events and CONTINUATION only after ACK."
  (unless (or (null continuation) (functionp continuation))
    (error "Invalid compaction continuation"))
  (when-let* ((missing (che-context-summary-missing-sections summary)))
    (che-log "[COMPACT] summary (%s) is missing: %s"
             kind (mapconcat #'identity missing ", ")))
  (let* ((cut (plist-get plan :cut))
         (through (and (integerp cut) (>= cut 0)
                       (nth cut (che-session-messages session)))))
    (unless (che-message-p through)
      (error "Compaction has no current covered-message anchor"))
    (che-session-add-summary
     session summary
     `((throughMessageId . ,(che-message-id through))
       (retainedUserMessageId . ,(when-let* ((user
                                             (car (last (seq-filter
                                                         (lambda (message)
                                                           (eq :user (che-message-role message)))
                                                         (che-session-messages session))))))
                                  (che-message-id user)))
       (messageCount . ,(1+ cut))
       (kind . ,kind)
       (identitySnapshot . ,(che-runtime-identity-capture session))
       (identityRuntimeId . ,che-runtime-identity-runtime-id))
     (lambda (entry)
       (let ((payload
              `((kind . ,kind)
                (through_message_id . ,(che-message-id through))
                (message_count . ,(1+ cut))
                (summary_chars . ,(length summary))
                (identity_snapshot_id . ,(alist-get
                                         'snapshotId
                                         (alist-get 'identitySnapshot
                                                    (che-context--summary-metadata entry)))))))
         (che-event-emit 'compaction :session-id (che-session-id session)
                         :source 'context :payload payload)
         (che-event-emit 'post-compact :session-id (che-session-id session)
                         :source 'context :payload payload))
       (when continuation (funcall continuation entry))))))

(defun che-context--pre-compact (session plan kind)
  "Publish the blockable lifecycle event for SESSION, PLAN and KIND."
  (let ((event
         (che-event-create
          :type 'pre-compact
          :session-id (che-session-id session)
          :source 'context
          :subject plan
          :payload
          (list
           (cons 'kind kind)
           (cons 'message_count (length (plist-get plan :messages)))
           (cons 'estimated_tokens
                 (che-context-total-tokens
                  (plist-get plan :messages)))))))
    (cons event (che-event-publish event))))

(defun che-context-compact-session (session max-tokens &optional summary kind continuation)
  "Commit one safe prefix of SESSION for MAX-TOKENS.
When SUMMARY is nil, use the deterministic fallback. KIND labels the
durable record and defaults to \"automatic\"."
  (when-let ((plan (che-context-compaction-plan session max-tokens)))
    (let* ((kind (or kind "automatic"))
           (lifecycle (che-context--pre-compact session plan kind))
           (event (car lifecycle))
           (outcome (cdr lifecycle))
           (plan (che-event-subject event)))
      (when (and (che-event-allowed-p outcome) (listp plan))
        (che-context-persist-compaction
         session
         plan
         (or summary
             (che-context--durable-summary-text
              (plist-get plan :previous)
              (plist-get plan :messages)))
         kind continuation)))))

(defun che-context--apply-session-summary (messages session)
  "Replace the covered prefix of MESSAGES with SESSION's latest summary."
  (let* ((entry (che-context--latest-session-summary session))
         (through-id (che-context--summary-through-id entry)))
    (when entry
      (che-context--synchronize-summary-identities session entry))
    (if (not through-id)
        messages
      (pcase-let* ((`(,systems ,conversation)
                    (che-context--partition-system-messages messages))
                   (index (cl-position through-id conversation
                                       :key #'che-message-id
                                       :test #'equal)))
        (if (null index)
            messages
          (append
           systems
           (list
            (make-che-message
             :id (format "durable-summary-%s"
                         (or (cdr (assoc 'id entry)) through-id))
             :role :system
             :content (concat "Earlier conversation summary:\n"
                              (or (cdr (assoc 'summary entry)) ""))
             :timestamp (current-time)
             :metadata (list :durable-summary t
                             :through-message-id through-id)))
           (let* ((retained-id (alist-get 'retainedUserMessageId
                                          (che-context--summary-metadata entry)))
                  (current-user (car (last (seq-filter
                                          (lambda (message) (eq :user (che-message-role message)))
                                          conversation))))
                  (retained-user (if retained-id
                                     (seq-find (lambda (message)
                                                 (equal retained-id (che-message-id message)))
                                               conversation)
                                   current-user))
                  (tail (nthcdr (1+ index) conversation)))
             (when (and retained-id (not (and retained-user
                                             (eq :user (che-message-role retained-user)))))
               (error "Context retained user anchor is missing or invalid: %s" retained-id))
             (if (and retained-user (not (memq retained-user tail)))
                 (cons retained-user tail)
               tail))))))))

(defun che-context-compact-session-with-llm
    (session callback error-callback &optional max-tokens)
  "Summarize one SESSION prefix with its model, then invoke CALLBACK.
ERROR-CALLBACK receives transport errors."
  (let* ((max (or max-tokens che-context-max-tokens))
         (plan (che-context-compaction-plan session max)))
    (unless plan
      (error "No safe session prefix is available for compaction"))
    (let* ((lifecycle (che-context--pre-compact session plan "llm"))
           (event (car lifecycle))
           (outcome (cdr lifecycle))
           (plan (che-event-subject event)))
      (if (not (and (che-event-allowed-p outcome) (listp plan)))
          (funcall error-callback
                   (format "Compaction blocked: %s"
                           (or (plist-get outcome :reason)
                               "runtime policy returned an invalid plan")))
        (let* ((previous (plist-get plan :previous))
               (previous-text (and previous (cdr (assoc 'summary previous))))
               (window (che-context--summarization-window session max))
               (input (che-context--summarization-source
                       (plist-get plan :messages) window))
               (messages
                (list
                 (make-che-message
                  :id (che-session-new-message-id "compact-system")
                  :role :system
                  :content (che-context--summarization-system-prompt)
                  :timestamp (current-time))
                 (make-che-message
                  :id (che-session-new-message-id "compact-user")
                  :role :user
                  :content (che-context--summarization-user-prompt
                            (car input) previous-text (cdr input))
                  :timestamp (current-time)))))
          (che-model-request-events
           (che-session-model-id session)
           messages
           (lambda (model-event)
             (pcase (che-model-event-type model-event)
               ('completed
                (let* ((payload (che-model-event-payload model-event))
                       (result (plist-get payload :result))
                       (summary (che-context-normalize-summary
                                 (plist-get result :content))))
                  (if (null summary)
                      (funcall error-callback
                               "Compaction returned no summary in the required shape")
                    (let ((handle (che-context-persist-compaction
                                   session plan summary "llm" callback)))
                      (che-session-store-handle-then
                       handle
                       (lambda (settled)
                         (when (or (not (che-session-store-handle-committed-p settled))
                                   (che-session-store-handle-reason settled))
                           (funcall error-callback
                                    (format "Compaction storage failed: %s"
                                            (or (che-session-store-handle-reason settled)
                                                (che-session-store-handle-status settled)))))))))))
               ('error
                (funcall error-callback
                         (plist-get (che-model-event-payload model-event)
                                    :message)))))
           (append
            ;; Tuning is a preference, not a requirement.  Sending a
            ;; temperature the model does not declare made the request itself
            ;; invalid, so a provider that does not model temperature (DeepSeek
            ;; among them) could not compact at all -- the two-stage recovery
            ;; was unusable on it for want of one optional field.
            (when (che-context--summarization-temperature-supported-p session)
              (list :temperature 0.1))
            (when (che-session-model-name session)
              (list :model (che-session-model-name session)))
            (che-context--summarization-stream-options session)
            (list :connection-session session
                  :purpose "context-compaction"
                  :max-tokens (max 1024 (floor (* window 0.05)))))))))))

(defun che-context--summarization-stream-options (session)
  "Return the declared stream preference for SESSION's summary request.
Fixed modes belong to capability preparation, which validates and injects them."
  (let* ((provider (che-session-model-id session))
         (model (or (che-session-model-name session)
                    (plist-get (che-llm--ensure-provider provider) :model)))
         (facts (che-model-capabilities-resolve provider model))
         (fixed (che-model-capabilities-fixed-options facts)))
    (unless (and (listp fixed) (plist-member fixed :stream))
      (list :stream (eq t (che-model-capabilities-stream facts))))))

(defun che-context--summarization-temperature-supported-p (session)
  "Return non-nil when SESSION's model declares support for a temperature.

Only a declared yes counts: an undeclared option is one the preflight refuses,
which is exactly the refusal that made this request impossible to send."
  (let ((provider (che-session-model-id session))
        (model (che-session-model-name session)))
    (and provider
         (condition-case nil
             (memq :temperature
                   (che-model-capabilities-supported-options
                    (che-model-capabilities-resolve provider model)))
           (error nil)))))

(defun che-context-overflow-error-p (message)
  "Return non-nil when MESSAGE reports a request larger than the window.

Providers word this differently and none of them give it a machine-readable
class, so the transport's own classes cannot carry it.  The match stays narrow:
it needs a length word and a limit word together, which a tool error or a
provider outage does not produce."
  (and (stringp message)
       (let ((text (downcase message)))
         (and (string-match-p
               (concat "too long\\|too many tokens\\|over the limit"
                       "\\|exceed\\|maximum context\\|context length"
                       "\\|length limit\\|reduce the length")
               text)
              (string-match-p "context\\|prompt\\|input\\|token\\|window\\|length"
                              text)))))

(defun che-context-dump-messages (session messages &optional directory)
  "Write MESSAGES to a file a model can read back, and return its path.

The dump is what makes an overflow recoverable: the summarizer cannot be sent
the whole history that overflowed the window, but it can be sent the path and
read the exact parts it needs with its own tools."
  (let* ((dir (or directory
                  (che-scratch-session-directory session t)
                  (file-name-as-directory temporary-file-directory)))
         (_ (unless (file-directory-p dir) (make-directory dir t)))
         (path (expand-file-name
                (format "context-%s.md" (format-time-string "%Y%m%d-%H%M%S"))
                dir)))
    (with-temp-file path
      (insert (format (concat "# Conversation context dumped %s\n"
                              "The conversation below was dropped from the active"
                              " context because the request no longer fit the"
                              " model window.  Read it with the file tools; each"
                              " message is labelled by role.\n\n")
                      (format-time-string "%Y-%m-%d %H:%M:%S")))
      (dolist (message messages)
        (insert (che-context--summary-message-text message) "\n\n")))
    path))

(defun che-context-summarization-source-for-dump (crude path)
  "Return the text a precise compaction reads: CRUDE plus the dump at PATH."
  (format (concat "The conversation was too large for one request, so it is"
                  " not included here.\n"
                  "A crude digest of it follows; the full conversation is at"
                  " %s and can be read with the file tools.\n\n"
                  "<crude-digest>\n%s\n</crude-digest>")
          path crude))

(defun che-context--summarization-window (session max-tokens)
  "Return the window a summarization request for SESSION has to fit in.

The request shares the model's window with every other request, so the input
share is measured against the window, not against MAX-TOKENS, which is the
compaction threshold and deliberately smaller."
  (or (and (fboundp 'che-context-window-for-model)
           (ignore-errors
             (che-context-window-for-model (che-session-model-id session)
                                            (che-session-model-name session))))
      (max 1 (or max-tokens che-context-max-tokens))))

(defun che-context--summary-message-text (message)
  "Return MESSAGE as text a summarizer reads, bounded by length.

The whole point of feeding real messages instead of a digest is that exact
paths, identifiers and error text survive; keeping one message unbounded would
let a single large tool result push the summarization request over the window
it shares with every other request."
  (let* ((role (che-context--message-role-name message))
         (content (let ((raw (che-message-content message)))
                    (if (stringp raw) raw (format "%s" (or raw "")))))
         (limit che-context-summary-message-max-chars)
         (bounded (if (> (length content) limit)
                      (concat (substring content 0 limit)
                              "\n... [message text truncated]")
                    content))
         (calls (che-message-tool-calls message)))
    (string-join
     (delq nil
           (list (format "[%s]" role)
                 (unless (string-empty-p (string-trim bounded)) bounded)
                 (when calls
                   (format "[tool calls] %s"
                           (mapconcat
                            (lambda (call)
                              (format "%s(%s)"
                                      (plist-get call :name)
                                      (che-context--snippet-head
                                       (format "%s"
                                               (or (plist-get call :arguments)
                                                   "")))))
                            calls ", ")))))
     "\n")))

(defun che-context--serialize-messages (messages max-tokens)
  "Return MESSAGES as summary input, or nil once MAX-TOKENS is exceeded."
  (cl-loop with parts = nil with size = 0 with non-ascii = 0
           for message in messages for index from 0
           for part = (che-context--summary-message-text message)
           do (cl-incf size (+ (length part) (if (zerop index) 0 2)))
              (cl-incf non-ascii (che-context--non-ascii-count part))
           when (> (+ (ceiling (- size non-ascii) 4) non-ascii) max-tokens)
           return nil
           do (push part parts)
           finally return (string-join (nreverse parts) "\n\n")))

(defun che-context--summarization-source (messages window)
  "Return (TEXT . KIND) for summarizing MESSAGES within WINDOW.

KIND is `messages' when the real text fits the share of the window a
summarization request may take, and `digest' when it does not.  A compaction
that asked the model to read more than the window holds would fail exactly
where it is needed most."
  (let* ((limit (max 1 (floor (* window
                                 che-context-summarization-input-max-ratio))))
         (text (che-context--serialize-messages messages limit)))
    (if text
        (cons text 'messages)
      (cons (che-context--durable-summary-text nil messages) 'digest))))

(defun che-context--summarization-system-prompt ()
  "Return the fixed instruction a summarizer receives."
  (format
   (concat "Compress a coding conversation into a durable summary of the work.\n"
           "The summary replaces the conversation: it is what the next request\n"
           "will carry instead of it.\n"
           "Preserve exact file paths, identifiers, commands and error text.\n"
           "Never invent work that is not in the conversation.\n"
           "Two to six short bullets per section. A section you cannot fill from\n"
           "the conversation gets one line saying so -- an omitted heading is a\n"
           "failed summary, an honest one-liner is not.\n"
           "Output only the summary, with every heading below, in this order:\n"
           "%s\n"
           "Before writing, read what you need: the conversation itself is in\n"
           "the file named in the request, and the file tools can read it.\n")
   (mapconcat (lambda (section) (format "## %s" section))
              che-context-summary-sections
              "\n")))

(defcustom che-context-compaction-summary-max-chars 12000
  "Largest summary accepted in place of the messages it replaces.

A summary is what the next request carries instead of the dropped range, so it
is bounded the same way anything else that enters a request is."
  :type 'integer
  :group 'che-context)

(defun che-context--summary-section-filled-p (text section)
  "Return non-nil when SECTION appears in TEXT with something under it.

A heading alone is not a section: a summary that names six sections and fills
none of them is worse than the digest it would replace, because it reads like a
summary while carrying nothing."
  (when (string-match (format "^#+[ \t]*%s\\b" (regexp-quote section)) text)
    (let ((body (substring text (match-end 0))))
      (when (string-match "^#+" body)
        (setq body (substring body 0 (match-beginning 0))))
      (not (string-empty-p (string-trim body))))))

(defun che-context-summary-missing-sections (text)
  "Return the sections of TEXT that were asked for and are not there.

Reported rather than enforced.  The section list is what the prompt asks the
model for, not a schema its answer is measured against: a summary that answers
in fewer sections but carries the content is still the model's reading of the
conversation, and throwing it away for its headings would leave the crate
digest -- which is always coarser -- in its place.  What a shortfall must not
do is stay invisible."
  (seq-remove (lambda (section)
                (che-context--summary-section-filled-p text section))
              che-context-summary-sections))

(defun che-context-normalize-summary (text)
  "Return TEXT as a summary fit to replace the messages it covers, or nil.

Usable means: something rather than nothing, and within
`che-context-compaction-summary-max-chars', because this text is what the next request
carries in place of the dropped range.  A longer one is truncated with a
marker, and an empty one returns nil so the caller keeps the deterministic
digest.  Section coverage is reported by
`che-context-summary-missing-sections' and never decides the outcome."
  (let ((text (string-trim (or text ""))))
    (cond
     ((string-empty-p text) nil)
     ((<= (length text) che-context-compaction-summary-max-chars) text)
     (t
      (concat (string-trim-right
               (substring text 0 (- che-context-compaction-summary-max-chars 40)))
              "\n\n(summary truncated)\n")))))

(defun che-context--summarization-user-prompt (source previous kind)
  "Return the user prompt carrying SOURCE, PREVIOUS and KIND."
  (string-join
   (delq nil
         (list (format "<conversation>\n%s\n</conversation>" source)
               (when (and previous (not (string-empty-p previous)))
                 (format (concat "<previous-summary>\n%s\n</previous-summary>\n"
                                 "Preserve everything still true from that summary, "
                                 "update what changed, and drop what is resolved.")
                         previous))
               (format (concat "The conversation above is the part being replaced"
                               " (%s form). Write the summary that takes its place.")
                       kind)))
   "\n\n"))

;;;###autoload
(defun che-context-compact-current-session ()
  "Run durable LLM compaction for the active session.

There is one place to look: a coding session is an ordinary chat session
carrying code capability, so it is in the same variable as any other."
  (interactive)
  (let ((session (bound-and-true-p che--current-session)))
    (unless session
      (user-error "No active session"))
    (che-context-compact-session-with-llm
     session
     (lambda (_entry) (message "Session compaction completed"))
     (lambda (error-message)
       (message "Session compaction failed: %s" error-message)))))

(defun che-context--partition-system-messages (msgs)
  "Split MSGS into leading system messages and the remaining messages."
  (let ((systems nil)
        (rest msgs)
        done)
    (while (and rest (not done))
      (if (eq (che-message-role (car rest)) :system)
          (progn
            (push (car rest) systems)
            (setq rest (cdr rest)))
        (setq done t)))
    (list (nreverse systems) rest)))

(defun che-context-sliding-window (msgs max-tokens)
  "Keep most recent MSGS that fit within MAX-TOKENS."
  (let ((result nil)
        (current 0))
    ;; Add from end until limit
    (dolist (msg (reverse msgs))
      (let ((tokens (che-context-message-tokens msg)))
        (if (<= (+ current tokens) max-tokens)
            (progn (push msg result)
                   (setq current (+ current tokens)))
          nil)))
    result))

(defun che-context--tool-exchange-groups (messages)
  "Partition MESSAGES into indivisible assistant/tool exchanges."
  (let (groups current pending)
    (dolist (message messages)
      (push message current)
      (pcase (che-message-role message)
        (:assistant (setq pending (append pending (che-session--tool-call-ids message))))
        (:tool (setq pending (cl-remove (che-session--tool-result-id message)
                                        pending :test #'equal))))
      (unless pending
        (push (nreverse current) groups)
        (setq current nil)))
    (when current (push (nreverse current) groups))
    (nreverse groups)))

(defun che-context--recent-window-with-summary (msgs max-tokens)
  "Keep systems, the exact current user request and a recent bounded window."
  (pcase-let* ((`(,systems ,conversation) (che-context--partition-system-messages msgs))
               (current-user (car (last (seq-filter
                                        (lambda (message) (eq :user (che-message-role message)))
                                        conversation))))
               (latest (car (last conversation)))
               (groups (che-context--tool-exchange-groups conversation))
               (mandatory-groups
                (seq-filter (lambda (group) (or (memq current-user group) (memq latest group))) groups))
               (mandatory (apply #'append mandatory-groups))
               (optional (seq-remove (lambda (group) (memq group mandatory-groups)) groups))
               (summary (che-context--summary-message conversation))
               (budget (max 0 (- max-tokens (che-context-total-tokens systems)
                                 (che-context-message-tokens summary)
                                 (che-context-total-tokens mandatory))))
               (selected
                (let ((kept mandatory) (used 0))
                  (dolist (group (reverse optional))
                    (let ((cost (che-context-total-tokens group)))
                      (when (<= (+ used cost) budget)
                        (setq kept (append group kept) used (+ used cost)))))
                  kept))
               (recent (seq-filter (lambda (message) (memq message selected)) conversation))
               (omitted (seq-remove (lambda (message) (memq message selected)) conversation)))
    (append systems
            (and omitted (list (che-context--summary-message omitted)))
            recent)))

;;;###autoload
(cl-defun che-context-prepare-messages
    (msgs &optional max-tokens session continuation)
  "Prepare MSGS under MAX-TOKENS and durable SESSION coverage.
CONTINUATION opts into committed Agent preparation. It receives the published
handle if preparation suspends with `che-context-compaction-pending'. That path
does not substitute a transient sliding window for committed coverage."
  (unless (or (null continuation) (functionp continuation))
    (error "Invalid context publication continuation"))
  (unless (cl-every #'che-message-p msgs)
    (cl-return-from che-context-prepare-messages msgs))
  (let ((max (or max-tokens che-context-max-tokens)))
    (when (and session
               che-context-auto-compact
               (> (che-context-total-tokens
                   (che-context--apply-session-summary msgs session))
                  max))
      (let* ((plan (che-context-compaction-plan session max))
             (through (and plan (che-message-id
                                 (nth (plist-get plan :cut) (che-session-messages session)))))
             (store (che-session-store-get (car (che-session--authority-key session)) (che-session-id session)))
             (predecessor (and store (che-session--owned-predecessor store)))
             (head (and predecessor
                        (plist-get (che-session-store-candidate-sealed predecessor) :session)))
             (pending (and head (che-context--latest-session-summary head))))
        (let ((handle
               (if (and pending (equal through (che-context--summary-through-id pending)))
                   (che-session-store-candidate-handle predecessor)
                 (che-context-compact-session session max))))
          (when (and continuation handle
                     (not (che-session-store-handle-published-p handle)))
            (unless (eq (che-session-store-handle-status handle) 'queued)
              (error "Context summary publication failed: %s"
                     (or (che-session-store-handle-reason handle)
                         (che-session-store-handle-status handle))))
            (unless (che-session-store--chain-continuation
                     store (lambda (_value published) (funcall continuation published)))
              (error "Context summary has no owned publication continuation"))
            (signal 'che-context-compaction-pending (list handle))))))
    (let ((prepared (if session
                        (che-context--apply-session-summary msgs session)
                      msgs)))
      (if (or (and session continuation)
              (<= (che-context-total-tokens prepared) max))
          prepared
        (che-context--recent-window-with-summary prepared max)))))

(provide 'che-context)
;;; che-context.el ends here
