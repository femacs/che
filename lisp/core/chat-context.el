;;; chat-context.el --- Context window management -*- lexical-binding: t -*-

;; Copyright (C) 2026 chat.el contributors

;;; Commentary:
;; Manages conversation context window for long conversations.

;;; Code:

(require 'cl-lib)
(require 'chat-session)
(require 'chat-scratch)
(require 'chat-event)
(require 'chat-model-runtime)
(require 'chat-runtime-identity)
(require 'json)
(require 'subr-x)

(defcustom chat-context-max-tokens 131072
  "Fallback token budget when a caller omits an explicit limit.

Agent runs pass the model-window compaction limit instead.  This default
only applies to manual compact and other direct `chat-context-*'
callers that do not supply `max-tokens'."
  :type 'integer
  :group 'chat)

(defcustom chat-context-summary-max-chars 600
  "Maximum characters kept in generated context summaries."
  :type 'integer
  :group 'chat)

(defcustom chat-context-durable-summary-max-chars 2400
  "Maximum characters kept in a durable session summary."
  :type 'integer
  :group 'chat)

(defcustom chat-context-auto-compact t
  "When non-nil, persist a summary before an over-budget agent step."
  :type 'boolean
  :group 'chat)

(defcustom chat-context-auto-summary 'model
  "Who writes the summary an automatic compaction stores.

`model' asks the session's own model, and falls back to the deterministic
digest whenever that request cannot be made, fails, or would itself be too
large for the window.  `deterministic' never asks: it keeps the cheap local
digest, which cannot fail and costs nothing."
  :type '(choice (const :tag "Ask the model, digest as fallback" model)
                 (const :tag "Local digest only" deterministic))
  :group 'chat)

(defcustom chat-context-compaction-keep-share 0.25
  "Share of the compaction limit kept verbatim after a compaction.

Everything older is replaced by the summary.  The share is what decides how
much fidelity a compaction buys back: a larger tail keeps more of the
conversation word for word, a smaller one leaves more room to keep working.
At the default compaction limit this keeps roughly a sixth of the window."
  :type 'number
  :group 'chat)

(defcustom chat-context-summarization-input-max-ratio 0.5
  "Share of the window the summarization input may take.

A summarization request shares the same window as any other request, so the
segment it is asked to compress has to fit.  A segment larger than this is
summarized from its digest instead of its full text, which is the difference
between a compaction that always works and one that fails on a long session."
  :type 'number
  :group 'chat)

(defcustom chat-context-summary-message-max-chars 4000
  "Maximum characters one message contributes to a summarization input."
  :type 'integer
  :group 'chat)

(defconst chat-context-summary-sections
  '("Goal" "Constraints & Preferences" "Progress" "Key Decisions"
    "Next Steps" "Critical Context")
  "Sections a durable summary must have, in order.

Fixed sections are what makes a summary checkable and what keeps two
compactions of the same conversation comparable, instead of each one inventing
its own prose shape.")

(defcustom chat-context-image-token-estimate 1024
  "Conservative token estimate for one image content part."
  :type 'integer
  :group 'chat)

(defun chat-context-count-tokens (text)
  "Estimate token count for TEXT without undercounting multilingual input.

ASCII prose averages about four characters per token.  CJK and many other
non-ASCII scripts are commonly much closer to one character per token, so a
single divisor for the whole string can overrun a provider window badly."
  (let ((text (or text ""))
        (ascii 0)
        (non-ascii 0))
    (dotimes (index (length text))
      (if (< (aref text index) 128)
          (setq ascii (1+ ascii))
        (setq non-ascii (1+ non-ascii))))
    (+ (ceiling (/ ascii 4.0)) non-ascii)))

(defun chat-context--tool-calls-snippet (msg)
  "Return a short snippet of tool calls from MSG."
  (when-let ((tool-calls (chat-message-tool-calls msg)))
    (chat-context--message-snippet
     (mapconcat (lambda (call)
                  ;; Each piece is cut to snippet length before being
                  ;; joined, so one tool call carrying a file does not
                  ;; get copied whole to contribute a few words.
                  (format "%s %s"
                          (plist-get call :name)
                          (chat-context--snippet-head
                           (format "%s" (or (plist-get call :arguments) "")))))
                tool-calls
                " | "))))

(defun chat-context--argument-tokens (arguments)
  "Estimate tokens for tool call ARGUMENTS as the request will encode them.
Mirrors `chat-llm--tool-call-payload': a string goes out as itself, and
anything else is JSON on the wire."
  (cond
   ((stringp arguments) (chat-context-count-tokens arguments))
   ((null arguments) 0)
   (t (chat-context-count-tokens (json-encode arguments)))))

(defun chat-context--content-part-tokens (part)
  "Estimate the extra request tokens contributed by typed PART."
  (pcase (chat-content-part-type part)
    ('image chat-context-image-token-estimate)
    ('file
     ;; Do not reread a potentially large attachment on every budget pass.
     ;; Three bytes per token is conservative for source and CJK text, and
     ;; keeps binary document requests from being treated as free.
     (+ 8 (ceiling (/ (chat-content-part-size part) 3.0))))
    (_ 0)))

(defun chat-context-message-tokens (msg)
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
     (chat-context-count-tokens (chat-message-text msg))
     (cl-loop for part in (chat-message-parts msg)
              sum (chat-context--content-part-tokens part))
     (cl-loop for call in (chat-message-tool-calls msg)
              sum (+ (chat-context-count-tokens (or (plist-get call :name) ""))
                     (chat-context--argument-tokens
                      (plist-get call :arguments))))))

(defun chat-context-total-tokens (msgs)
  "Calculate total token count for MSGS."
  (if msgs
      (apply #'+ (mapcar #'chat-context-message-tokens msgs))
    0))

(defun chat-context--message-role-name (msg)
  "Return a readable role name for MSG."
  (string-remove-prefix ":" (symbol-name (chat-message-role msg))))

(defconst chat-context--snippet-columns 120
  "Display columns a snippet is allowed.")

(defun chat-context--snippet-head (text)
  "Return enough of TEXT for a snippet, and no more.

The cap is in columns and the input can be a whole file, so the head is
taken first: collapsing whitespace across 100KB to keep 120 characters of
it allocates the 100KB twice over.  Four characters per column covers
whitespace runs collapsing and leaves the truncation below to do the
exact work.  Zero-width and combining characters can defeat the bound, so
this is a cheap head rather than a promise."
  (let ((text (or text "")))
    (if (<= (length text) (* 4 chat-context--snippet-columns))
        text
      (substring text 0 (* 4 chat-context--snippet-columns)))))

(defun chat-context--message-snippet (text)
  "Return a short snippet for TEXT."
  (let* ((head (chat-context--snippet-head text))
         (clean (replace-regexp-in-string "[\n\r\t ]+" " " head))
         (trimmed (string-trim clean)))
    (truncate-string-to-width trimmed chat-context--snippet-columns nil nil t)))

(defun chat-context--summarize-message (msg)
  "Return a one line summary for MSG."
  (let* ((role (chat-context--message-role-name msg))
         (content (chat-context--message-snippet (chat-message-content msg)))
         (tool-calls (chat-context--tool-calls-snippet msg)))
    (string-trim
     (mapconcat #'identity
                (delq nil
                      (list role
                            (unless (string-blank-p content) content)
                            (when tool-calls
                              (format "tool-calls %s" tool-calls))))
                ": "))))

(defun chat-context--summary-message (msgs)
  "Build a synthetic system summary for MSGS."
  (let* ((lines (mapcar #'chat-context--summarize-message msgs))
         (body (truncate-string-to-width
                (mapconcat #'identity lines "\n")
                chat-context-summary-max-chars nil nil t)))
    (make-chat-message
     :id "context-summary"
     :role :system
     :content (concat "Earlier conversation summary:\n" body)
     :timestamp (current-time))))

(defun chat-context--summary-metadata (entry)
  "Return metadata alist from summary ENTRY."
  (cdr (assoc 'metadata entry)))

(defun chat-context--summary-metadata-set (entry key value)
  "Set KEY to VALUE in summary ENTRY metadata."
  (let* ((metadata-cell (assoc 'metadata entry))
         (metadata (cdr metadata-cell))
         (cell (assoc key metadata)))
    (if cell
        (setcdr cell value)
      (setcdr metadata-cell (cons (cons key value) metadata)))
    value))

(defun chat-context--identity-stale (session result)
  "Record and signal stale compaction identity RESULT for SESSION."
  (chat-event-emit
   'compaction-identity-stale
   :session-id (chat-session-id session)
   :source 'context
   :payload
   `((reason . ,(symbol-name (plist-get result :reason)))
     (snapshot_id . ,(plist-get result :snapshot-id))
     (actual_snapshot_id . ,(plist-get result :actual-snapshot-id))
     (changed_fields .
                     ,(vconcat
                       (mapcar #'symbol-name
                               (plist-get result :changed-fields))))))
  (signal 'chat-runtime-identity-stale
          (list (plist-get result :reason)
                (plist-get result :changed-fields))))

(defun chat-context--synchronize-summary-identities (session entry)
  "Validate or refresh ENTRY's active identities for SESSION.

The same runtime refreshes deliberate lifecycle changes at each model
boundary.  A different runtime must first prove exact identity continuity."
  (let* ((metadata (chat-context--summary-metadata entry))
         (expected (cdr (assoc 'identitySnapshot metadata)))
         (owner-runtime (cdr (assoc 'identityRuntimeId metadata)))
         (same-runtime
          (equal owner-runtime chat-runtime-identity-runtime-id)))
    (unless (chat-runtime-identity-snapshot-valid-p expected)
      (chat-context--identity-stale
       session '(:reason invalid-snapshot :changed-fields (snapshot))))
    (unless same-runtime
      (let ((result (chat-runtime-identity-verify session expected)))
        (unless (eq (plist-get result :status) 'valid)
          (chat-context--identity-stale session result))))
    (let ((current
           (condition-case _err
               (chat-runtime-identity-capture session)
             (chat-runtime-identity-invalid
              (chat-context--identity-stale
               session
               `(:reason invalid-current-state
                 :snapshot-id ,(alist-get 'snapshotId expected)
                 :changed-fields (current-state)))))))
      (when (or (not same-runtime)
                (not (equal (alist-get 'snapshotId expected)
                            (alist-get 'snapshotId current))))
        (chat-context--summary-metadata-set
         entry 'identitySnapshot current)
        (chat-context--summary-metadata-set
         entry 'identityRuntimeId chat-runtime-identity-runtime-id)
        (when (and (boundp 'chat-session-auto-save) chat-session-auto-save)
          (chat-session-save-state session))))))

(defun chat-context--summary-through-id (entry)
  "Return the covered message id from summary ENTRY."
  (when entry
    (let ((metadata (chat-context--summary-metadata entry)))
      (or (cdr (assoc 'throughMessageId metadata))
          (cdr (assoc "throughMessageId" metadata))))))

(defun chat-context--latest-session-summary (session)
  "Return the latest durable summary for SESSION."
  (car (last (chat-session-summaries session))))

(defun chat-context--summary-covered-index (session entry)
  "Return the message index covered by summary ENTRY in SESSION."
  (when-let ((id (chat-context--summary-through-id entry)))
    (cl-position id (chat-session-messages session)
                 :key #'chat-message-id
                 :test #'equal)))

(defun chat-context--leading-system-count (messages)
  "Return the number of leading system MESSAGES."
  (length (car (chat-context--partition-system-messages messages))))

(defun chat-context-compaction-plan (session max-tokens)
  "Return a safe compaction plan for SESSION under MAX-TOKENS.

A plan is the exact range one compaction would replace, so a caller that
wants to dump or re-summarize that range does not have to guess it again."
  (let* ((messages (chat-session-messages session))
         (latest (chat-context--latest-session-summary session))
         (covered (chat-context--summary-covered-index session latest))
         (start (max (chat-context--leading-system-count messages)
                     (if covered (1+ covered) 0)))
         (keep-budget (max 1 (floor (* max-tokens
                                       chat-context-compaction-keep-share))))
         (tokens 0)
         ;; The newest message is never covered, whatever the budget says:
         ;; a summary may describe what was said, but the thing being
         ;; answered right now has to be there verbatim.
         (keep-start (max start (1- (length messages)))))
    (cl-loop for index downfrom (1- (length messages)) to start
             for message = (nth index messages)
             for cost = (chat-context-message-tokens message)
             while (<= (+ tokens cost) keep-budget)
             do (setq tokens (+ tokens cost)
                      keep-start index))
    (let* ((max-cut (- keep-start 1))
           (safe-cut (and (>= max-cut start)
                          (chat-session-tool-pair-safe-cut-index
                           session max-cut))))
      (when (and safe-cut (>= safe-cut start))
        (list :start start
              :cut safe-cut
              :messages (cl-subseq messages start (1+ safe-cut))
              :previous latest)))))

(defun chat-context--durable-summary-text (previous messages)
  "Build a deterministic durable summary from PREVIOUS and MESSAGES."
  (let* ((previous-text (and previous (cdr (assoc 'summary previous))))
         (lines
          (append
           (when (and previous-text (not (string-blank-p previous-text)))
             (list (format "Previous summary: %s" previous-text)))
           (mapcar #'chat-context--summarize-message messages))))
    (truncate-string-to-width
     (mapconcat #'identity lines "\n")
     chat-context-durable-summary-max-chars nil nil t)))

(defun chat-context-digest-for-plan (plan)
  "Return the deterministic digest that covers PLAN.

This is the summary that always exists: it needs no request, cannot be too
large, and is what a session falls back to when a model-written summary is
impossible."
  (chat-context--durable-summary-text
   (plist-get plan :previous) (plist-get plan :messages)))

(defun chat-context-persist-compaction
    (session plan summary kind)
  "Persist SUMMARY for SESSION according to PLAN and KIND."
  (when-let* ((missing (chat-context-summary-missing-sections summary)))
    ;; Quality is reported, not enforced: the reader can see which parts of the
    ;; conversation the summary does not cover, and the summary is still there.
    (chat-log "[COMPACT] summary (%s) is missing: %s"
              kind (mapconcat #'identity missing ", ")))
  (let* ((cut (plist-get plan :cut))
         (through (nth cut (chat-session-messages session)))
         ;; Held rather than returned from the tail: callers take the entry
         ;; from this function's value, so anything added after it must not
         ;; be the last form.
         (entry (chat-session-add-summary
                 session summary
                 `((throughMessageId . ,(chat-message-id through))
                   (messageCount . ,(1+ cut))
                   (kind . ,kind)
                   (identitySnapshot .
                                     ,(chat-runtime-identity-capture session))
                   (identityRuntimeId .
                                      ,chat-runtime-identity-runtime-id)))))
    ;; Recorded as an event because compaction is the one thing that makes
    ;; a session's history disagree with what the model was shown, and a
    ;; reader comparing the two needs to know where the disagreement began.
    (let ((payload
           (list (cons 'kind kind)
                 (cons 'through_message_id (chat-message-id through))
                 (cons 'message_count (1+ cut))
                 (cons 'summary_chars (length summary))
                 (cons 'identity_snapshot_id
                       (alist-get
                        'snapshotId
                        (cdr (assoc
                              'identitySnapshot
                              (chat-context--summary-metadata entry))))))))
      ;; Keep the established record kind for existing readers, and add the
      ;; canonical lifecycle edge for hooks and traces.
      (chat-event-emit
       'compaction
       :session-id (chat-session-id session)
       :source 'context
       :payload payload)
      (chat-event-emit
       'post-compact
       :session-id (chat-session-id session)
       :source 'context
       :payload payload))
    entry))

(defun chat-context--pre-compact (session plan kind)
  "Publish the blockable lifecycle event for SESSION, PLAN and KIND."
  (let ((event
         (chat-event-create
          :type 'pre-compact
          :session-id (chat-session-id session)
          :source 'context
          :subject plan
          :payload
          (list
           (cons 'kind kind)
           (cons 'message_count (length (plist-get plan :messages)))
           (cons 'estimated_tokens
                 (chat-context-total-tokens
                  (plist-get plan :messages)))))))
    (cons event (chat-event-publish event))))

(defun chat-context-compact-session (session max-tokens &optional summary kind)
  "Compact one safe prefix of SESSION for MAX-TOKENS.
When SUMMARY is nil, use the deterministic fallback. KIND labels the
durable record and defaults to \"automatic\"."
  (when-let ((plan (chat-context-compaction-plan session max-tokens)))
    (let* ((kind (or kind "automatic"))
           (lifecycle (chat-context--pre-compact session plan kind))
           (event (car lifecycle))
           (outcome (cdr lifecycle))
           (plan (chat-event-subject event)))
      (when (and (chat-event-allowed-p outcome) (listp plan))
        (chat-context-persist-compaction
         session
         plan
         (or summary
             (chat-context--durable-summary-text
              (plist-get plan :previous)
              (plist-get plan :messages)))
         kind)))))

(defun chat-context--apply-session-summary (messages session)
  "Replace the covered prefix of MESSAGES with SESSION's latest summary."
  (let* ((entry (chat-context--latest-session-summary session))
         (through-id (chat-context--summary-through-id entry)))
    (when entry
      (chat-context--synchronize-summary-identities session entry))
    (if (not through-id)
        messages
      (pcase-let* ((`(,systems ,conversation)
                    (chat-context--partition-system-messages messages))
                   (index (cl-position through-id conversation
                                       :key #'chat-message-id
                                       :test #'equal)))
        (if (null index)
            messages
          (append
           systems
           (list
            (make-chat-message
             :id (format "durable-summary-%s"
                         (or (cdr (assoc 'id entry)) through-id))
             :role :system
             :content (concat "Earlier conversation summary:\n"
                              (or (cdr (assoc 'summary entry)) ""))
             :timestamp (current-time)
             :metadata (list :durable-summary t
                             :through-message-id through-id)))
           (nthcdr (1+ index) conversation)))))))

(defun chat-context-compact-session-with-llm
    (session callback error-callback &optional max-tokens)
  "Summarize one SESSION prefix with its model, then invoke CALLBACK.
ERROR-CALLBACK receives transport errors."
  (let* ((max (or max-tokens chat-context-max-tokens))
         (plan (chat-context-compaction-plan session max)))
    (unless plan
      (error "No safe session prefix is available for compaction"))
    (let* ((lifecycle (chat-context--pre-compact session plan "llm"))
           (event (car lifecycle))
           (outcome (cdr lifecycle))
           (plan (chat-event-subject event)))
      (if (not (and (chat-event-allowed-p outcome) (listp plan)))
          (funcall error-callback
                   (format "Compaction blocked: %s"
                           (or (plist-get outcome :reason)
                               "runtime policy returned an invalid plan")))
        (let* ((previous (plist-get plan :previous))
               (previous-text (and previous (cdr (assoc 'summary previous))))
               (window (chat-context--summarization-window session max))
               (input (chat-context--summarization-source
                       (plist-get plan :messages) window))
               (messages
                (list
                 (make-chat-message
                  :id (chat-session-new-message-id "compact-system")
                  :role :system
                  :content (chat-context--summarization-system-prompt)
                  :timestamp (current-time))
                 (make-chat-message
                  :id (chat-session-new-message-id "compact-user")
                  :role :user
                  :content (chat-context--summarization-user-prompt
                            (car input) previous-text (cdr input))
                  :timestamp (current-time)))))
          (chat-model-request-events
           (chat-session-model-id session)
           messages
           (lambda (model-event)
             (pcase (chat-model-event-type model-event)
               ('completed
                (let* ((payload (chat-model-event-payload model-event))
                       (result (plist-get payload :result))
                       (summary (chat-context-normalize-summary
                                 (plist-get result :content))))
                  (if (null summary)
                      (funcall error-callback
                               "Compaction returned no summary in the required shape")
                    (funcall
                     callback
                     (chat-context-persist-compaction
                      session plan summary "llm")))))
               ('error
                (funcall error-callback
                         (plist-get (chat-model-event-payload model-event)
                                    :message)))))
           (append
            ;; Tuning is a preference, not a requirement.  Sending a
            ;; temperature the model does not declare made the request itself
            ;; invalid, so a provider that does not model temperature (DeepSeek
            ;; among them) could not compact at all -- the two-stage recovery
            ;; was unusable on it for want of one optional field.
            (when (chat-context--summarization-temperature-supported-p session)
              (list :temperature 0.1))
            (list :stream nil
                  :connection-session session
                  :max-tokens (max 1024 (floor (* window 0.05)))))))))))

(defun chat-context--summarization-temperature-supported-p (session)
  "Return non-nil when SESSION's model declares support for a temperature.

Only a declared yes counts: an undeclared option is one the preflight refuses,
which is exactly the refusal that made this request impossible to send."
  (let ((provider (chat-session-model-id session))
        (model (chat-session-model-name session)))
    (and provider
         (condition-case nil
             (memq :temperature
                   (chat-model-capabilities-supported-options
                    (chat-model-capabilities-resolve provider model)))
           (error nil)))))

(defun chat-context-overflow-error-p (message)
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

(defun chat-context-dump-messages (session messages &optional directory)
  "Write MESSAGES to a file a model can read back, and return its path.

The dump is what makes an overflow recoverable: the summarizer cannot be sent
the whole history that overflowed the window, but it can be sent the path and
read the exact parts it needs with its own tools."
  (let* ((dir (or directory
                  (chat-scratch-session-directory session t)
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
        (insert (chat-context--summary-message-text message) "\n\n")))
    path))

(defun chat-context-summarization-source-for-dump (crude path)
  "Return the text a precise compaction reads: CRUDE plus the dump at PATH."
  (format (concat "The conversation was too large for one request, so it is"
                  " not included here.\n"
                  "A crude digest of it follows; the full conversation is at"
                  " %s and can be read with the file tools.\n\n"
                  "<crude-digest>\n%s\n</crude-digest>")
          path crude))

(defun chat-context--summarization-window (session max-tokens)
  "Return the window a summarization request for SESSION has to fit in.

The request shares the model's window with every other request, so the input
share is measured against the window, not against MAX-TOKENS, which is the
compaction threshold and deliberately smaller."
  (or (and (fboundp 'chat-context-window-for-model)
           (ignore-errors
             (chat-context-window-for-model (chat-session-model-id session)
                                            (chat-session-model-name session))))
      (max 1 (or max-tokens chat-context-max-tokens))))

(defun chat-context--summary-message-text (message)
  "Return MESSAGE as text a summarizer reads, bounded by length.

The whole point of feeding real messages instead of a digest is that exact
paths, identifiers and error text survive; keeping one message unbounded would
let a single large tool result push the summarization request over the window
it shares with every other request."
  (let* ((role (chat-context--message-role-name message))
         (content (let ((raw (chat-message-content message)))
                    (if (stringp raw) raw (format "%s" (or raw "")))))
         (limit chat-context-summary-message-max-chars)
         (bounded (if (> (length content) limit)
                      (concat (substring content 0 limit)
                              "\n... [message text truncated]")
                    content))
         (calls (chat-message-tool-calls message)))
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
                                      (chat-context--snippet-head
                                       (format "%s"
                                               (or (plist-get call :arguments)
                                                   "")))))
                            calls ", ")))))
     "\n")))

(defun chat-context--serialize-messages (messages)
  "Return MESSAGES as one text a summarizer reads."
  (string-join (mapcar #'chat-context--summary-message-text messages)
               "\n\n"))

(defun chat-context--summarization-source (messages window)
  "Return (TEXT . KIND) for summarizing MESSAGES within WINDOW.

KIND is `messages' when the real text fits the share of the window a
summarization request may take, and `digest' when it does not.  A compaction
that asked the model to read more than the window holds would fail exactly
where it is needed most."
  (let* ((text (chat-context--serialize-messages messages))
         (limit (max 1 (floor (* window
                                chat-context-summarization-input-max-ratio)))))
    (if (<= (chat-context-count-tokens text) limit)
        (cons text 'messages)
      (cons (chat-context--durable-summary-text nil messages) 'digest))))

(defun chat-context--summarization-system-prompt ()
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
              chat-context-summary-sections
              "\n")))

(defcustom chat-context-summary-max-chars 12000
  "Largest summary accepted in place of the messages it replaces.

A summary is what the next request carries instead of the dropped range, so it
is bounded the same way anything else that enters a request is."
  :type 'integer
  :group 'chat-context)

(defun chat-context--summary-section-filled-p (text section)
  "Return non-nil when SECTION appears in TEXT with something under it.

A heading alone is not a section: a summary that names six sections and fills
none of them is worse than the digest it would replace, because it reads like a
summary while carrying nothing."
  (when (string-match (format "^#+[ \t]*%s\\b" (regexp-quote section)) text)
    (let ((body (substring text (match-end 0))))
      (when (string-match "^#+" body)
        (setq body (substring body 0 (match-beginning 0))))
      (not (string-empty-p (string-trim body))))))

(defun chat-context-summary-missing-sections (text)
  "Return the sections of TEXT that were asked for and are not there.

Reported rather than enforced.  The section list is what the prompt asks the
model for, not a schema its answer is measured against: a summary that answers
in fewer sections but carries the content is still the model's reading of the
conversation, and throwing it away for its headings would leave the crate
digest -- which is always coarser -- in its place.  What a shortfall must not
do is stay invisible."
  (seq-remove (lambda (section)
                (chat-context--summary-section-filled-p text section))
              chat-context-summary-sections))

(defun chat-context-normalize-summary (text)
  "Return TEXT as a summary fit to replace the messages it covers, or nil.

Usable means: something rather than nothing, and within
`chat-context-summary-max-chars', because this text is what the next request
carries in place of the dropped range.  A longer one is truncated with a
marker, and an empty one returns nil so the caller keeps the deterministic
digest.  Section coverage is reported by
`chat-context-summary-missing-sections' and never decides the outcome."
  (let ((text (string-trim (or text ""))))
    (cond
     ((string-empty-p text) nil)
     ((<= (length text) chat-context-summary-max-chars) text)
     (t
      (concat (string-trim-right
               (substring text 0 (- chat-context-summary-max-chars 40)))
              "\n\n(summary truncated)\n")))))

(defun chat-context--summarization-user-prompt (source previous kind)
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

(defvar chat-context--auto-compactions (make-hash-table :test 'equal)
  "Session ids with an automatic compaction request in flight.

One in flight per session is the whole of the bound: a second request would
compress the same range twice and cost the user's budget twice for it."
  )

(defun chat-context-auto-compaction-running-p (session)
  "Return non-nil when SESSION already has an automatic compaction running."
  (and session
       (gethash (chat-session-id session) chat-context--auto-compactions)))

(defun chat-context--auto-compaction-finish (session)
  "Drop SESSION's in-flight automatic compaction marker."
  (when session
    (remhash (chat-session-id session) chat-context--auto-compactions)))

(defun chat-context-maybe-auto-compact (session limit context)
  "Ask SESSION's model to summarize the prefix CONTEXT says is over budget.

This runs between steps, never inside a dispatch, and does nothing when the
session is under the threshold or already has a compaction in flight.  A
failure is not an error the caller has to handle: the deterministic digest is
still applied by the request builder, so the worst case is that this attempt
bought nothing."
  (when (and session
             limit
             (eq chat-context-auto-summary 'model)
             (plist-get context :should-compact)
             (not (chat-context-auto-compaction-running-p session)))
    (puthash (chat-session-id session) t chat-context--auto-compactions)
    (condition-case err
        (chat-context-compact-session-with-llm
         session
         (lambda (_entry)
           (chat-context--auto-compaction-finish session)
           (chat-event-emit
            'compaction
            :session-id (chat-session-id session)
            :source 'context
            :payload '((kind . "automatic-model")
                       (outcome . "summarized"))))
         (lambda (message)
           (chat-context--auto-compaction-finish session)
           (chat-log "[CTX] Automatic model compaction failed: %s" message)
           (chat-event-emit
            'compaction
            :session-id (chat-session-id session)
            :source 'context
            :payload `((kind . "automatic-model")
                       (outcome . "failed")
                       (detail . ,(truncate-string-to-width
                                   (format "%s" message) 200 nil nil t)))))
         limit)
      (error
       (chat-context--auto-compaction-finish session)
       (chat-log "[CTX] Automatic model compaction could not start: %s"
                 (error-message-string err))))))

;;;###autoload
(defun chat-context-compact-current-session ()
  "Run durable LLM compaction for the active session.

There is one place to look: a coding session is an ordinary chat session
carrying code capability, so it is in the same variable as any other."
  (interactive)
  (let ((session (bound-and-true-p chat--current-session)))
    (unless session
      (user-error "No active session"))
    (chat-context-compact-session-with-llm
     session
     (lambda (_entry) (message "Session compaction completed"))
     (lambda (error-message)
       (message "Session compaction failed: %s" error-message)))))

(defun chat-context--partition-system-messages (msgs)
  "Split MSGS into leading system messages and the remaining messages."
  (let ((systems nil)
        (rest msgs)
        done)
    (while (and rest (not done))
      (if (eq (chat-message-role (car rest)) :system)
          (progn
            (push (car rest) systems)
            (setq rest (cdr rest)))
        (setq done t)))
    (list (nreverse systems) rest)))

(defun chat-context-sliding-window (msgs max-tokens)
  "Keep most recent MSGS that fit within MAX-TOKENS."
  (let ((result nil)
        (current 0))
    ;; Add from end until limit
    (dolist (msg (reverse msgs))
      (let ((tokens (chat-context-message-tokens msg)))
        (if (<= (+ current tokens) max-tokens)
            (progn (push msg result)
                   (setq current (+ current tokens)))
          nil)))
    result))

(defun chat-context--recent-window-with-summary (msgs max-tokens)
  "Keep leading system messages plus a recent window under MAX-TOKENS."
  (pcase-let* ((`(,system-messages ,conversation)
                (chat-context--partition-system-messages msgs))
               (system-tokens (chat-context-total-tokens system-messages))
               (summary-template (chat-context--summary-message conversation))
               (summary-tokens (chat-context-message-tokens summary-template))
               (latest-message (car (last conversation)))
               (latest-tokens (if latest-message
                                  (chat-context-message-tokens latest-message)
                                0))
               (older-messages (if latest-message
                                   (butlast conversation)
                                 nil))
               (budget-with-summary (max 0 (- max-tokens system-tokens summary-tokens latest-tokens)))
               (recent-older (chat-context-sliding-window older-messages budget-with-summary))
               (recent (append recent-older
                               (if latest-message
                                   (list latest-message)
                                 nil)))
               (omitted-count (- (length conversation) (length recent))))
    (if (<= omitted-count 0)
        (append system-messages recent)
      (append system-messages
              (list (chat-context--summary-message
                     (cl-subseq conversation 0 omitted-count)))
              recent))))

;;;###autoload
(defun chat-context-prepare-messages
    (msgs &optional max-tokens session)
  "Prepare MSGS for API request, optionally using durable SESSION state."
  (unless (cl-every #'chat-message-p msgs)
    (cl-return-from chat-context-prepare-messages msgs))
  (let ((max (or max-tokens chat-context-max-tokens)))
    (when (and session
               chat-context-auto-compact
               (> (chat-context-total-tokens
                   (chat-context--apply-session-summary msgs session))
                  max))
      (let ((attempts 0)
            compacted)
        (while (and (< attempts 8)
                    (> (chat-context-total-tokens
                        (chat-context--apply-session-summary msgs session))
                       max)
                    (setq compacted
                          (chat-context-compact-session session max)))
          (setq attempts (1+ attempts)))))
    (let ((prepared (if session
                        (chat-context--apply-session-summary msgs session)
                      msgs)))
      (if (<= (chat-context-total-tokens prepared) max)
          prepared
        (chat-context--recent-window-with-summary prepared max)))))

(provide 'chat-context)
;;; chat-context.el ends here
