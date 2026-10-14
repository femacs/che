;;; che-ui.el --- UI components for che -*- lexical-binding: t -*-

;; Copyright (C) 2026 che contributors
;; License: 1PL (One Public License) - https://license.pub/1pl/

;; Author: che contributors
;; Keywords: chat, ui

;; This file is not part of GNU Emacs.

;;; Commentary:

;; This module provides UI components and interaction for chat sessions.

;;; Code:

(require 'cl-lib)
(require 'che-i18n)
(require 'che-command)
(require 'che-input-history)
(require 'che-input-hint)
(require 'che-mark)
(require 'che-shell-builtins)
(declare-function che-shell-job-start "che-shell-job" (argv callback &optional timeout))
(declare-function che-shell-job-cancel "che-shell-job" (job))
(declare-function che-shell-job-done "che-shell-job" (job))
;; Owned by `che', which loads after this file.
(defvar che-commands-help)
(defvar che-auto-save-sessions)
(declare-function che-help-text "chat" ())
(declare-function che-new-session "chat" (&optional directory model name))
(declare-function che-rename-session "chat" (&optional name))
(declare-function che-list-sessions "chat" ())
(declare-function che--open-che-session "chat" (session))
(declare-function ansi-color-apply "ansi-color" (string))
(require 'che-session)
(require 'che-session-title)
(require 'che-system-prompt)
(require 'che-system-prompt-editor)
(require 'che-user-input)
(require 'che-requirement)
(require 'che-model-selection)
(require 'che-content)
(require 'che-message-stage)
(require 'che-checkpoint)
(require 'che-workspace)
(require 'che-work-target)
(require 'che-event)
(require 'che-work-plan)
(require 'che-goal)
(require 'che-plan-mode)
(require 'che-repl)
(require 'che-work-shelf)
(require 'che-transcript)
(require 'che-markdown)
(require 'che-llm)
(require 'che-ollama-runtime)
(require 'che-stream)
(require 'che-model-runtime)
(require 'che-tool-forge-ai)
(require 'che-tool-caller)
(require 'che-context)
(require 'che-context-budget)
(require 'che-log)
(require 'che-request-diagnostics)
(require 'che-runtime-status)
(require 'che-request-panel)
(require 'che-request-surface)
(require 'che-status)
(require 'che-agent)

;; Code capability lives in a module that loads after this one, because
;; it is an optional property of a session rather than a second surface.
;; Declared rather than required so the dependency stays one-way.
(declare-function che-code-session-p "che-code" (session))
(declare-function che-code--compose-system-prompt "che-code" ())
(declare-function che-code-session-project-root "che-code" (session))
(declare-function che-code-session-focus-file "che-code" (session))
(declare-function che-code-session-context-strategy "che-code" (session))
(declare-function che-code-session-context-files "che-code" (session))
(declare-function che-code--parse-code-edit "che-code" (content))
(declare-function che-code--propose-edit "che-code" (edit))
(declare-function che-code-session-set-focus-file "che-code" (session value))
(declare-function che-code-session-set-context-files "che-code" (session value))
(declare-function che-code-lsp-available-p "che-code-lsp" ())
(declare-function che-context-code-build "che-context-code" (session))
(declare-function che-context-code-to-string "che-context-code" (context))
(declare-function che-session-wire-record
                  "che-session-wire" (session-id kind payload &optional context))

;; ------------------------------------------------------------------
;; Chat Buffer Management
;; ------------------------------------------------------------------

(defvar che--current-session nil
  "Current chat session bound by chat buffers.")

(defcustom che-ui-use-streaming t
  "Use streaming responses for real-time display.

Declared twice before, as a `defvar' here and a `defcustom' near the end
of the file.  `custom-declare-variable' leaves an already-bound variable
alone, so the `defcustom' form's value never took effect and `customize'
edited a setting the code did not read.  One declaration now, and it is
the customizable one.

On by default.  Off meant the whole reply arrived in a single callback
when the request finished, which is the behaviour that made a slow answer
indistinguishable from a hung one."
  :type 'boolean
  :group 'chat)

(defvar-local che-ui--active-stream-process nil
  "Currently active stream process for cancellation.")

(defvar-local che-ui--input-overlay nil
  "Marker at the start of the editable input draft in a chat buffer.")

(defvar-local che-ui--messages-end nil
  "Marker for end of messages area.")

(defvar-local che-ui--work-shelf-start nil
  "Marker before the input-adjacent work shelf.")

(defvar-local che-ui--work-shelf-end nil
  "Marker after the input-adjacent work shelf.")

(defvar-local che-ui--work-shelf-open nil
  "Non-nil when the outer input work shelf is open.")

(defvar-local che-ui--work-shelf-expanded-sections nil
  "Hash table of expanded section IDs in the input work shelf.")

(defvar-local che-ui--work-shelf-section-ids nil
  "Provider IDs currently rendered in the input work shelf.")

(defvar-local che-ui--active-request-handle nil
  "Currently active non streaming request handle.")

(defvar che-ui--input-was-typed nil
  "Non-nil while a handler runs on text entered without a command name.

Mode words are read only from an explicit `/send'.  Plain input reaches
the same handler, so reading them from both would mean that typing
\"queue the build for tomorrow\" sent \"the build for tomorrow\" and
queued it.  Asking for `/send queue ...' is a choice; typing is not.

Declared here rather than beside its use: bound with `let', so it has to
be known as a dynamic variable before the first binding is compiled, or
the binding is lexical and does nothing at all.")

(defvar che-ui--send-content-parts nil
  "Typed attachment parts carried by the input currently being dispatched.")

(defvar che-ui--send-content-parts-consumed nil
  "Non-nil when the current dispatch recorded or queued its attachments.")

(defvar che-ui--submitted-model-target nil
  "Model target captured by the input currently crossing a send boundary.")

(defvar che-ui--submitted-input-entry nil
  "Durable user-input entry crossing the current dispatch boundary.")

(defvar che-ui--submitted-requirement nil
  "Durable requirement intake crossing the current dispatch boundary.")

(defvar che-ui--submitted-raw-text nil
  "Exact input-area text crossing the current dispatch boundary.")

(defvar che-ui--submitted-command-name nil
  "Canonical command name crossing the current dispatch boundary.")

(defvar che-ui--submitted-model-dispatch-p nil
  "Non-nil when the current accepted input dispatches model work.")

(defvar che-ui--submitted-action nil
  "User-input ledger action for the current dispatch boundary.")

(defvar che-ui--submitted-source-surface "chat"
  "Source surface recorded for the current dispatch boundary.")

(defvar che-ui--admission-boundary-active nil
  "Non-nil while one accepted input owns transient admission identities.")

(defconst che-ui-send-modes '(incorporate queue interrupt)
  "How input is handled when a run is already in progress.

incorporate  add direction to the active work at its selected boundary
queue      hold it until the run finishes, then send it as a new run
interrupt  stop the run, keep what it produced, and send this instead")

(defcustom che-send-default-mode 'incorporate
  "What pressing return during a run does when no mode is named.

`incorporate' uses the active Run Stage to select its exact boundary."
  :type '(choice (const incorporate) (const queue) (const interrupt))
  :group 'chat)

(defvar-local che-ui--send-mode nil
  "Mode chosen for this buffer, or nil to use `che-send-default-mode'.
See `che-ui-send-modes'.")

(defvar-local che-ui--queued-sends nil
  "Messages waiting for the current run to finish, in arrival order.")

(defvar-local che-ui--pending-incorporations nil
  "Sent Incorporate Inputs not yet present in the canonical transcript.")

(defvar-local che-ui--next-agent-run-id nil
  "Stable Run ID reserved by a pending Successor Run admission.")

(defvar-local che-ui--recovered-successor-incorporations nil
  "Ordered Incorporate Inputs whose durable Successor Run must be resumed.")

(defconst che-ui--successor-admission-metadata-key
  'incorporation-successor-admission
  "Session metadata key for the one pending Successor Run decision.")

(defconst che-ui--successor-admission-fields
  '(batchId runId sourceRunId inputIds createdAtMs)
  "Exact fields in a pending Successor Run admission decision.")

(defvar-local che-ui--pending-content-parts nil
  "Attachment parts staged beside the current input text.")

(defvar-local che-ui--attachment-image-cache nil
  "Verified inline image specs keyed by immutable payload file stamps.")

(defcustom che-ui-inline-image-max-width 720
  "Maximum pixel width requested for an inline transcript image."
  :type 'integer
  :group 'chat)

(defcustom che-ui-inline-image-max-height 480
  "Maximum pixel height requested for an inline transcript image."
  :type 'integer
  :group 'chat)

(defvar-local che-ui--active-agent-run nil
  "Currently active agent run state, or nil.")

(defvar-local che-ui--pending-user-turn nil
  "Transient ingress identity awaiting model and transcript commit ACKs.")

(defvar-local che-ui--pending-agent-start-timer nil
  "Timer handing a visible submission off to Agent request preparation.")

(defvar-local che-ui--current-request-id nil
  "Diagnostics request id for the current chat buffer.")

(defvar-local che-ui--latest-diagnostic-request-id nil
  "Last request trace owned by this chat buffer, retained for raw inspection.")

(defvar-local che-ui--request-hint-timer nil
  "Timer used to show stalled request hints.")

(defvar-local che-ui--request-hint-shown nil
  "Whether a stalled request hint has already been shown.")

(defvar-local che-ui--request-refresh-timer nil
  "Timer used to refresh live request surfaces.")

(defcustom che-ui-live-render-interval 0.5
  "Minimum seconds between transcript paints during an active request.

Transport events may arrive far faster than Emacs can render Markdown.
The UI keeps the newest accumulated state and paints it at this cadence;
terminal states are still rendered synchronously."
  :type 'number
  :group 'chat)

(defcustom che-ui-performance-diagnostics t
  "Record one bounded UI performance summary per request.

High-frequency stream and Agent events are counted in memory.  Nothing is
written for each event; the terminal summary goes to the diagnostic log and
the Session wire, so observing a busy request does not create another source
of editor latency.  No message text, tool result, or local path is recorded."
  :type 'boolean
  :group 'chat)

(defcustom che-ui-performance-checkpoint-interval 30
  "Seconds between bounded live UI performance checkpoints.

Checkpoints contain only counters and timings.  They make a request that is
cancelled late or never reaches terminal cleanup diagnosable without logging
every stream event."
  :type 'number
  :group 'chat)

(defvar-local che-ui--live-render-timer nil
  "One-shot timer for the next coalesced live transcript paint.")

(defvar-local che-ui--live-render-due-at nil
  "Float time when the pending live render timer was expected to fire.")

(defvar-local che-ui--pending-live-render nil
  "Newest arguments waiting for a coalesced live transcript paint.")

(defvar-local che-ui--last-live-render-at nil
  "Float time when the last coalesced live transcript paint completed.")

(defvar-local che-ui--performance nil
  "Bounded counters and timings for the current request.")

(defvar-local che-ui--request-diagnostics-observer nil
  "Observer callback registered for live diagnostics updates.")

(defvar-local che-ui--request-tool-events nil
  "Current structured tool events for the request panel.")

(defvar-local che-ui--runtime-status nil
  "Current pure runtime status projection for this chat buffer.")

(defvar-local che-ui--last-approval-hint nil
  "Last approval hint signature shown in this buffer.")

(defvar-local che-ui--last-tracked-tool-paths nil
  "Most recent file targets seen in this chat buffer.")

(defvar-local che-ui--last-tracked-tool-event-count nil
  "Number of tool events examined for recent target tracking.")

(defvar-local che-ui--live-response-content ""
  "Accumulated visible content for the current live response.")

(defvar-local che-ui--live-reasoning-content ""
  "Accumulated reasoning for the current live response.

A reasoning model can spend a minute here before its first word of answer.
Dropping this is what made the screen sit still for that minute and then
paint the whole reply at once: the agent emitted `stream-reasoning' and
nothing listened.")

(defvar-local che-ui--last-render nil
  "Last rendered slot state used by the streaming fast path.")

(defvar-local che-ui--conversation-start nil
  "Marker where the conversation begins, just after the header.")

(defvar-local che-ui--live-start nil
  "Marker where the in-flight part of the current turn begins.

Everything before it has been recorded on the session and is redrawn only
when the record changes.  Everything after it is the tail that has not
been recorded yet, which is what a stream chunk rewrites.

Insertion type nil, so text arriving at the boundary lands after it:
anything written past the committed history is by definition the tail.")

(defvar-local che-ui--rendered-message-ids nil
  "Message IDs already projected into the committed transcript region.

Committed text is immutable: an automatic redraw appends the messages
recorded since the last draw and never rewrites what is already there.  A
reader's window start lives inside that text, so rewriting it would collapse
their position to the start of the region, and re-rendering every committed
message on every recorded step makes a long conversation pay its own length
again for each tool result.  This list is what makes both guarantees
checkable: the record may only extend it, and anything else is a rebuild.")

(defvar-local che-ui--opened-fold-groups nil
  "Fold group keys the reader opened by hand.

Keyed by the first part of a run, so a group stays open while later parts
of the same channel arrive.")

(defvar-local che-ui--live-trailers nil
  "Plist of trailing notes for the in-flight turn.

Holds `:tool-summary', `:permission-failure' and `:limit-reached', which
belong to the turn as a whole rather than to any one part of it.")

(defun che-ui--pending-approval-event ()
  "Return the current pending approval event when present."
  (che-status-persistent-event che-ui--request-tool-events))

(defun che-ui--status-line (session)
  "Return top status line text for SESSION."
  (let* ((model (and session (che-session-model-id session)))
         (label (che-status-persistent-label che-ui--request-tool-events))
         ;; The default command changes what plain input does, so it
         ;; belongs where the reader already looks for what this session
         ;; is.  An invisible mode that eats prose is the failure here.
         ;; The baseline is not announced: naming it every time would
         ;; train the reader to stop reading the field that matters.
         (auto (and (che-ui-default-command-claimed-p session)
                    (che-ui--display-command-name
                     (che-ui-default-command session))))
         (staged (che-ui--stage-length session)))
    (concat (che-i18n 'status-model "Model: %s" model)
            (when-let ((phase (and che-ui--runtime-status
                                   (che-runtime-status-phase
                                    che-ui--runtime-status))))
              (format " | %s"
                      (che-runtime-status-phase-label phase)))
            (when auto (format " | %s" (che-i18n 'status-auto "auto: /%s" auto)))
            (when (> staged 0)
              (format " | %s" (che-i18n 'status-staged "staged: %d" staged)))
            (when (and (boundp 'che-ui--last-outcome)
                       che-ui--last-outcome
                       (null (and che-ui--runtime-status
                                  (che-runtime-status-phase
                                   che-ui--runtime-status))))
              (format " | %s" che-ui--last-outcome))
            (when-let ((approval (che-ui--status-approval session)))
              (format " | %s" approval))
            (when label (format " | %s" label)))))

(defun che-ui--status-approval (session)
  "Return the approval mode segment for SESSION, or nil when it is the default.

`manual' is not announced, on the same grounds as the baseline command:
naming the ordinary case every time teaches the reader to skip the field.
The other two are announced always, and `dangerous' in a face of its own
-- a user who has forgotten that every command now runs unasked is the
worst way for this to fail."
  (pcase (che-approval-effective-mode session)
    ('manual nil)
    ('guarded (che-i18n 'status-approval-guarded "approval: guarded"))
    ('dangerous
     (propertize (che-i18n 'status-approval-dangerous "approval: DANGEROUS")
                 'face 'warning))
    (_ nil)))

(defun che-ui--stagnation-note (event)
  "Return a one-line note for stagnation EVENT.

The operation and the refusal class are what the reader needs to know; the
boundary text is the refusal's own words."
  (let ((tool (plist-get event :tool))
        (class (plist-get event :refusal-class))
        (reason (plist-get event :reason)))
    (string-join
     (delq nil (list (and tool (format "%s" tool))
                     (and class (format "%s" class))
                     (and (stringp reason) (not (string-empty-p reason))
                          reason)))
     " ")))

(defun che-ui--render-status-line ()
  "Rewrite the status line in place from the current session."
  (let* ((input-offset
          (and (markerp che-ui--input-overlay)
               (marker-position che-ui--input-overlay)
               (>= (point) (marker-position che-ui--input-overlay))
               (- (point) (marker-position che-ui--input-overlay))))
         (point-anchor (and (null input-offset) (copy-marker (point) t)))
         (window-anchors
          (mapcar (lambda (window)
                    (cons window (copy-marker (window-start window) nil)))
                  (get-buffer-window-list (current-buffer) nil t))))
    (unwind-protect
        (save-excursion
          (let ((inhibit-read-only t))
            (goto-char (point-min))
            (forward-line 1)
            (delete-region (line-beginning-position) (line-end-position))
            (let ((start (point)))
              (insert (che-ui--status-line
                       (and (boundp 'che--current-session)
                            che--current-session)))
              ;; Appended, so a segment that carries its own face keeps it.
              (add-face-text-property start (point) 'shadow t))))
      (cond
       ((and input-offset (marker-position che-ui--input-overlay))
        (goto-char (+ (marker-position che-ui--input-overlay) input-offset)))
       ((and point-anchor (marker-position point-anchor))
        (goto-char point-anchor)))
      (when point-anchor (set-marker point-anchor nil))
      (dolist (entry window-anchors)
        (when (and (window-live-p (car entry))
                   (marker-position (cdr entry)))
          (set-window-start (car entry) (cdr entry) t))
        (set-marker (cdr entry) nil)))))

(defun che-ui--set-runtime-status (status)
  "Set STATUS and redraw only when its visible projection changed."
  (unless (equal (and status
                      (list (che-runtime-status-phase status)
                            (che-runtime-status-kind status)
                            (che-runtime-status-summary status)
                            (che-runtime-status-action status)))
                 (and che-ui--runtime-status
                      (list (che-runtime-status-phase che-ui--runtime-status)
                            (che-runtime-status-kind che-ui--runtime-status)
                            (che-runtime-status-summary che-ui--runtime-status)
                            (che-runtime-status-action che-ui--runtime-status))))
    (setq che-ui--runtime-status status)
    (che-ui--render-status-line)))

(defun che-ui--project-runtime-event (type &optional payload)
  "Project runtime TYPE and PAYLOAD into this chat buffer."
  (let ((phase (che-runtime-status-phase-for-event type payload)))
    (cond
     ((eq phase 'idle) (che-ui--set-runtime-status nil))
     ((memq phase che-runtime-status-phases)
      (che-ui--set-runtime-status
       (che-runtime-status-create :phase phase :source type))))))

(defun che-ui--pending-user-turn-p ()
  "Return the pending ingress owned by the current Session, revoking stale ingress."
  (when (and che-ui--pending-user-turn
             (not (eq che--current-session
                      (plist-get che-ui--pending-user-turn :session))))
    (setq che-ui--pending-user-turn nil))
  che-ui--pending-user-turn)

(defun che-ui--response-active-p ()
  "Return non nil when a response is already in progress."
  (or (che-ui--pending-user-turn-p)
      (timerp che-ui--pending-agent-start-timer)
      (che-agent-active-p che-ui--active-agent-run)
      che-ui--active-request-handle
      (and che-ui--active-stream-process
           (process-live-p che-ui--active-stream-process))))

(defun che-ui--performance-add (key value)
  "Add VALUE to performance counter KEY for the current request."
  (when che-ui--performance
    (setq che-ui--performance
          (plist-put che-ui--performance key
                     (+ (or (plist-get che-ui--performance key) 0)
                        value)))))

(defun che-ui--performance-max (key value)
  "Raise performance maximum KEY to VALUE for the current request."
  (when che-ui--performance
    (setq che-ui--performance
          (plist-put che-ui--performance key
                     (max (or (plist-get che-ui--performance key) 0)
                          value)))))

(defun che-ui--performance-start (request-id session-id)
  "Begin bounded UI diagnostics for REQUEST-ID in SESSION-ID."
  (when (and che-ui--performance
             (not (plist-get che-ui--performance :reported)))
    (che-ui--performance-report 'superseded))
  (setq che-ui--performance
        (and che-ui-performance-diagnostics
             (list :request-id request-id
                   :session-id session-id
                   :started-at (float-time)
                   :last-checkpoint-at (float-time)
                   :start-gcs-done gcs-done
                   :start-gc-elapsed gc-elapsed
                   :events nil))))

(defun che-ui--performance-record-event (type)
  "Count one Agent event of TYPE without writing a per-event log entry."
  (when che-ui--performance
    (let* ((events (plist-get che-ui--performance :events))
           (entry (assq type events)))
      (if entry
          (setcdr entry (1+ (cdr entry)))
        (setq che-ui--performance
              (plist-put che-ui--performance :events
                         (cons (cons type 1) events))))
      (che-ui--performance-add :event-count 1))))

(defun che-ui--performance-record-window-state (states)
  "Count follow, preserved, and input-window decisions in STATES."
  (dolist (state states)
    (che-ui--performance-add
     (if (plist-get state :follow)
         :window-follow-count
       :window-preserve-count)
     1)
    (when (plist-get state :input-point)
      (che-ui--performance-add :window-input-count 1))))

(defun che-ui--performance-record-timer (lateness-ms)
  "Record one live-render timer firing LATE-NESS-MS after its due time."
  (let ((lateness (max 0 lateness-ms)))
    (che-ui--performance-add :timer-fire-count 1)
    (che-ui--performance-add :timer-late-total-ms lateness)
    (che-ui--performance-max :timer-late-max-ms lateness)))

(defun che-ui--performance-checkpoint ()
  "Write one rate-limited progress summary for the active request."
  (when che-ui--performance
    (let* ((now (float-time))
           (last (or (plist-get che-ui--performance :last-checkpoint-at)
                     (plist-get che-ui--performance :started-at)))
           (interval (max 1 che-ui-performance-checkpoint-interval)))
      (when (>= (- now last) interval)
        (setq che-ui--performance
              (plist-put che-ui--performance :last-checkpoint-at now))
        (che-log
         (concat "[UI-PERF-LIVE] request=%s elapsed=%.0fms events=%d "
                 "renders=%d paints=%d paint-max=%.1fms timer-late-max=%.1fms "
                 "gc=%d/%.1fms")
         (plist-get che-ui--performance :request-id)
         (* 1000 (- now (plist-get che-ui--performance :started-at)))
         (or (plist-get che-ui--performance :event-count) 0)
         (or (plist-get che-ui--performance :render-request-count) 0)
         (or (plist-get che-ui--performance :paint-count) 0)
         (or (plist-get che-ui--performance :paint-max-ms) 0)
         (or (plist-get che-ui--performance :timer-late-max-ms) 0)
         (- gcs-done (plist-get che-ui--performance :start-gcs-done))
         (* 1000 (- gc-elapsed
                    (plist-get che-ui--performance :start-gc-elapsed))))))))

(defun che-ui--performance-record-paint
    (total-ms capture-ms surface-ms tail-ms follow-ms content tool-events)
  "Record one live paint and its bounded phase measurements."
  (che-ui--performance-add :paint-count 1)
  (che-ui--performance-add :paint-total-ms total-ms)
  (che-ui--performance-max :paint-max-ms total-ms)
  (che-ui--performance-add :capture-total-ms capture-ms)
  (che-ui--performance-add :surface-total-ms surface-ms)
  (che-ui--performance-add :tail-total-ms tail-ms)
  (che-ui--performance-add :follow-total-ms follow-ms)
  (che-ui--performance-max :content-max-chars (length (or content "")))
  (che-ui--performance-max :tool-event-max-count (length tool-events))
  (che-ui--performance-max :buffer-max-chars (buffer-size)))

(defun che-ui--performance-record-tail (append-p unstable-chars)
  "Record whether a tail paint appended and how much remained unstable."
  (che-ui--performance-add
   (if append-p :tail-append-count :tail-replace-count) 1)
  (che-ui--performance-max :unstable-tail-max-chars unstable-chars))

(defun che-ui--performance-record-redraw (elapsed-ms explicit)
  "Record one full transcript redraw lasting ELAPSED-MS.
EXPLICIT is non-nil when the redraw came from a user display action."
  (che-ui--performance-add :redraw-count 1)
  (che-ui--performance-add :redraw-total-ms elapsed-ms)
  (che-ui--performance-max :redraw-max-ms elapsed-ms)
  (che-ui--performance-add
   (if explicit :redraw-explicit-count :redraw-automatic-count) 1))

(defun che-ui--performance-average (total-key count-key)
  "Return average TOTAL-KEY divided by COUNT-KEY, or zero."
  (let ((count (or (plist-get che-ui--performance count-key) 0)))
    (if (> count 0)
        (/ (float (or (plist-get che-ui--performance total-key) 0)) count)
      0.0)))

(defun che-ui--performance-report (outcome)
  "Write the current request's bounded UI summary for OUTCOME once."
  (when (and che-ui--performance
             (not (plist-get che-ui--performance :reported)))
    (setq che-ui--performance
          (plist-put che-ui--performance :reported t))
    (let* ((request-id (plist-get che-ui--performance :request-id))
           (session-id (plist-get che-ui--performance :session-id))
           (elapsed-ms
            (* 1000 (- (float-time)
                       (plist-get che-ui--performance :started-at))))
           (event-count (or (plist-get che-ui--performance :event-count) 0))
           (events
            (sort (copy-tree (plist-get che-ui--performance :events))
                  (lambda (left right)
                    (string< (symbol-name (car left))
                             (symbol-name (car right))))))
           (event-summary
            (if events
                (mapconcat (lambda (entry)
                             (format "%s=%d" (car entry) (cdr entry)))
                           events ",")
              "none"))
           (render-requests
            (or (plist-get che-ui--performance :render-request-count) 0))
           (paint-count (or (plist-get che-ui--performance :paint-count) 0))
           (scheduled (or (plist-get che-ui--performance :render-scheduled-count) 0))
           (coalesced (or (plist-get che-ui--performance :render-coalesced-count) 0))
           (immediate (or (plist-get che-ui--performance :render-immediate-count) 0))
           (timer-count (or (plist-get che-ui--performance :timer-fire-count) 0))
           (timer-late-average
            (che-ui--performance-average :timer-late-total-ms
                                          :timer-fire-count))
           (paint-average
            (che-ui--performance-average :paint-total-ms :paint-count))
           (redraw-count (or (plist-get che-ui--performance :redraw-count) 0))
           (gc-count (- gcs-done
                        (plist-get che-ui--performance :start-gcs-done)))
           (gc-ms (* 1000 (- gc-elapsed
                             (plist-get che-ui--performance
                                        :start-gc-elapsed))))
           (payload
            (list
             (cons 'request_id request-id)
             (cons 'outcome (format "%s" outcome))
             (cons 'elapsed_ms (round elapsed-ms))
             (cons 'event_count event-count)
             (cons 'event_counts event-summary)
             (cons 'render_requests render-requests)
             (cons 'render_scheduled scheduled)
             (cons 'render_coalesced coalesced)
             (cons 'render_immediate immediate)
             (cons 'paint_count paint-count)
             (cons 'paint_avg_ms (round paint-average))
             (cons 'paint_max_ms
                   (round (or (plist-get che-ui--performance :paint-max-ms) 0)))
             (cons 'timer_fire_count timer-count)
             (cons 'timer_late_avg_ms (round timer-late-average))
             (cons 'timer_late_max_ms
                   (round (or (plist-get che-ui--performance
                                         :timer-late-max-ms) 0)))
             (cons 'capture_ms
                   (round (or (plist-get che-ui--performance
                                         :capture-total-ms) 0)))
             (cons 'surface_ms
                   (round (or (plist-get che-ui--performance
                                         :surface-total-ms) 0)))
             (cons 'tail_ms
                   (round (or (plist-get che-ui--performance :tail-total-ms) 0)))
             (cons 'follow_ms
                   (round (or (plist-get che-ui--performance
                                         :follow-total-ms) 0)))
             (cons 'stream_normalize_ms
                   (round (or (plist-get che-ui--performance
                                         :stream-normalize-total-ms) 0)))
             (cons 'tail_appends
                   (or (plist-get che-ui--performance :tail-append-count) 0))
             (cons 'tail_replacements
                   (or (plist-get che-ui--performance :tail-replace-count) 0))
             (cons 'redraw_count redraw-count)
             (cons 'redraw_ms
                   (round (or (plist-get che-ui--performance
                                         :redraw-total-ms) 0)))
             (cons 'redraw_max_ms
                   (round (or (plist-get che-ui--performance :redraw-max-ms) 0)))
             (cons 'window_follow
                   (or (plist-get che-ui--performance :window-follow-count) 0))
             (cons 'window_preserve
                   (or (plist-get che-ui--performance :window-preserve-count) 0))
             (cons 'window_input
                   (or (plist-get che-ui--performance :window-input-count) 0))
             (cons 'content_max_chars
                   (or (plist-get che-ui--performance :content-max-chars) 0))
             (cons 'unstable_tail_max_chars
                   (or (plist-get che-ui--performance
                                  :unstable-tail-max-chars) 0))
             (cons 'tool_event_max_count
                   (or (plist-get che-ui--performance
                                  :tool-event-max-count) 0))
             (cons 'buffer_max_chars
                   (or (plist-get che-ui--performance :buffer-max-chars) 0))
             (cons 'gc_count gc-count)
             (cons 'gc_ms (round gc-ms)))))
      (condition-case err
          (progn
            (che-log
             (concat "[UI-PERF] request=%s outcome=%s elapsed=%.0fms "
                     "events=%d{%s} renders=%d scheduled=%d coalesced=%d "
                     "immediate=%d paints=%d avg/max=%.1f/%.1fms "
                     "timer-late avg/max=%.1f/%.1fms redraws=%d avg/max=%.1f/%.1fms "
                     "phases capture/surface/tail/follow/normalize=%.1f/%.1f/%.1f/%.1f/%.1fms "
                     "windows follow/preserve/input=%d/%d/%d content/tail/buffer=%d/%d/%d "
                     "gc=%d/%.1fms")
             request-id outcome elapsed-ms event-count event-summary
             render-requests scheduled coalesced immediate paint-count paint-average
             (or (plist-get che-ui--performance :paint-max-ms) 0)
             timer-late-average
             (or (plist-get che-ui--performance :timer-late-max-ms) 0)
             redraw-count
             (che-ui--performance-average :redraw-total-ms :redraw-count)
             (or (plist-get che-ui--performance :redraw-max-ms) 0)
             (or (plist-get che-ui--performance :capture-total-ms) 0)
             (or (plist-get che-ui--performance :surface-total-ms) 0)
             (or (plist-get che-ui--performance :tail-total-ms) 0)
             (or (plist-get che-ui--performance :follow-total-ms) 0)
             (or (plist-get che-ui--performance :stream-normalize-total-ms) 0)
             (or (plist-get che-ui--performance :window-follow-count) 0)
             (or (plist-get che-ui--performance :window-preserve-count) 0)
             (or (plist-get che-ui--performance :window-input-count) 0)
             (or (plist-get che-ui--performance :content-max-chars) 0)
             (or (plist-get che-ui--performance :unstable-tail-max-chars) 0)
             (or (plist-get che-ui--performance :buffer-max-chars) 0)
             gc-count gc-ms)
            (when (and session-id (fboundp 'che-session-wire-record))
              (che-session-wire-record session-id 'ui-performance payload)))
        (error
         (message "UI performance diagnostics failed: %s"
                  (error-message-string err)))))))

(defun che-ui--clear-request-hint-timer ()
  "Cancel and clear the stalled request hint timer."
  (when (timerp che-ui--request-hint-timer)
    (cancel-timer che-ui--request-hint-timer))
  (setq che-ui--request-hint-timer nil))

(defun che-ui--clear-pending-agent-start ()
  "Cancel and clear a queued Agent request preparation job."
  (when (timerp che-ui--pending-agent-start-timer)
    (cancel-timer che-ui--pending-agent-start-timer))
  (setq che-ui--pending-agent-start-timer nil))

(defun che-ui--clear-request-refresh-timer ()
  "Cancel and clear the live request refresh timer."
  (when (timerp che-ui--request-refresh-timer)
    (cancel-timer che-ui--request-refresh-timer))
  (setq che-ui--request-refresh-timer nil))

(defun che-ui--clear-live-render-timer ()
  "Cancel the pending coalesced paint and discard its state."
  (when (timerp che-ui--live-render-timer)
    (cancel-timer che-ui--live-render-timer))
  (setq che-ui--live-render-timer nil)
  (setq che-ui--live-render-due-at nil)
  (setq che-ui--pending-live-render nil))

(defun che-ui--unsubscribe-request-diagnostics ()
  "Remove the current request diagnostics observer."
  (when (and che-ui--current-request-id
             che-ui--request-diagnostics-observer)
    (che-request-diagnostics-unsubscribe
     che-ui--current-request-id
     che-ui--request-diagnostics-observer))
  (setq che-ui--request-diagnostics-observer nil))

(defun che-ui--session-metadata-get (key)
  "Return current session metadata entry for KEY."
  (che-session-metadata-get che--current-session key))

(defun che-ui--session-metadata-set (key value)
  "Store VALUE under KEY in the current session metadata."
  (when che--current-session
    (che-session-metadata-set che--current-session key value)
    (when che-session-auto-save
      (che-session-save-state che--current-session))))

(defun che-ui--promote-code-focus (session paths latest-single-target)
  "Record PATHS and LATEST-SINGLE-TARGET as SESSION's code context.

A code session's focus follows what the run actually touched, so the next
request carries the file the conversation moved to rather than the one it
started on.  A session without code capability has no focus to move."
  (when (and session
             (fboundp 'che-code-session-p)
             (che-code-session-p session))
    (let ((changed nil))
      (when paths
        (let ((context-files
               (delete-dups
                (append (mapcar #'che-files--resolved-path paths)
                        (che-code-session-context-files session)))))
          (unless (equal context-files
                         (che-code-session-context-files session))
            (che-code-session-set-context-files session context-files)
            (setq changed t))))
      (when latest-single-target
        (let ((target (che-files--resolved-path latest-single-target)))
          (unless (equal target (che-code-session-focus-file session))
            (che-code-session-set-focus-file session target)
            (setq changed t))))
      changed)))

(defvar-local che-ui--target-projection-generation 0
  "Generation of the newest tool-target projection in this buffer.")

(defun che-ui--commit-tool-targets (session paths latest buffer owner-key generation count)
  "Queue derived target fields from the owned head, never mutate a live Session."
  (when (and (buffer-live-p buffer)
             (equal owner-key (che-session--authority-key session)))
    (with-current-buffer buffer
      (when (and (eq session che--current-session)
                 (= generation che-ui--target-projection-generation)
                 (equal count che-ui--last-tracked-tool-event-count))
        (let ((store (che-session-store-get (car owner-key) (cdr owner-key))))
          (cond
           ((and store (che-session-store-frozen-p store)) nil)
           ((and store (che-session-store-publication store))
            (che-session-store-handle-then
             (che-session-store-candidate-handle (che-session-store-publication store))
             (lambda (handle)
               (when (che-session-store-handle-published-p handle)
                 (che-ui--commit-tool-targets
                  session paths latest buffer owner-key generation count)))))
           (t
            (setq store (or store (che-session-storage session)))
            (let* ((predecessor (che-session--owned-predecessor store))
                   (source (if predecessor
                               (plist-get (che-session-store-candidate-sealed predecessor) :session)
                             session))
                   ;; Only these metadata fields are changed. Historical
                   ;; message objects are neither copied nor touched here.
                   (candidate (copy-che-session source))
                   (preferred (and latest (che-files--resolved-path latest))) updates)
              (setf (che-session-metadata candidate)
                    (che-session-store--copy-detached (che-session-metadata source)))
              (che-session-metadata-set candidate 'che-ui-recent-target-paths paths)
              (when preferred
                (che-session-metadata-set candidate 'che-ui-preferred-target-path preferred))
              (che-ui--promote-code-focus candidate paths latest)
              (dolist (key '(che-ui-recent-target-paths che-ui-preferred-target-path
                            context-files focus-file))
                (let ((value (che-session-metadata-get candidate key)))
                  (unless (equal value (che-session-metadata-get source key))
                    (push (cons key value) updates))))
              (when updates
                (let ((handle (che-session-update-metadata-async session updates nil)))
                  (when che-ui--active-agent-run
                    (che-agent--observe-storage che-ui--active-agent-run handle 'file-targets))
                  handle))))))))))

(defun che-ui--track-tool-targets (tool-events)
  "Stage changed derived file targets without early publication or synchronous save.
Repeated rendering neither rescans identical events nor creates duplicate writes."
  (let ((count (length tool-events)))
    (unless (equal count che-ui--last-tracked-tool-event-count)
      (setq che-ui--last-tracked-tool-event-count count)
      (cl-incf che-ui--target-projection-generation)
      (when-let* ((session che--current-session)
                  (data (che-request-surface-tool-targets tool-events)))
        (let ((paths (che-session-store--copy-detached
                      (delete-dups (plist-get data :paths))))
              (latest (che-session-store--copy-detached
                       (plist-get data :latest-single-target))))
          (setq che-ui--last-tracked-tool-paths paths)
          (che-ui--commit-tool-targets
           session paths latest (current-buffer) (che-session--authority-key session)
           che-ui--target-projection-generation count))))))

(defvar-local che-ui--last-outcome nil
  "Text of the last finished run's terminal state, shown in the status line.

Cleared when the next request begins.  A run that ended reads as ended;
without this the only place that outcome lived was the transcript, and a
reader looking at the header could not tell a finished run from one still
in flight.")

(defun che-ui--request-elapsed-seconds (&optional snapshot)
  "Return seconds since the current request began, or nil."
  (when-let* ((snap (or snapshot
                        (and che-ui--current-request-id
                             (che-request-diagnostics-snapshot
                              che-ui--current-request-id))))
              (started (plist-get snap :started-at)))
    (float-time (time-subtract (current-time) started))))

(defun che-ui--request-live-detail (&optional snapshot)
  "Return a compact live request label from SNAPSHOT.

The elapsed time rides along: a phase that never advances is the freeze
signal, and the seconds next to it are what tell the reader so without
opening the request panel."
  (let ((detail (che-request-diagnostics-live-detail
                 (or snapshot
                     (and che-ui--current-request-id
                          (che-request-diagnostics-snapshot
                           che-ui--current-request-id)))
                 che-ui--request-tool-events))
        (elapsed (che-ui--request-elapsed-seconds snapshot)))
    (if (and detail elapsed (>= elapsed 1))
        (format "%s · %s" detail (che-transcript--format-duration elapsed))
      detail)))

(defun che-ui--live-narrative-line (&optional detail)
  "Return a transient live narrative line for DETAIL."
  (che-request-surface-live-narrative-line
   (or detail
       (che-ui--request-live-detail))))

(defun che-ui--refresh-live-response (&optional snapshot)
  "Refresh the in-flight tail of the transcript from SNAPSHOT."
  (when (and che-ui--live-start
             (marker-buffer che-ui--live-start))
    (che-ui--render-response-state
     (current-buffer)
     che-ui--live-start
     che-ui--live-response-content
     che-ui--request-tool-events
     (che-ui--request-live-detail snapshot))))

(defun che-ui--refresh-live-surfaces (&optional snapshot)
  "Refresh transcript and panel surfaces from SNAPSHOT."
  (when che-ui--current-request-id
    ;; The coalesced transcript paint updates the request panel from the same
    ;; snapshot.  Updating it here as well made every diagnostics event redraw
    ;; the panel immediately and then redraw it a second time at paint time.
    (che-ui--refresh-live-response snapshot)))

(defun che-ui--handle-request-diagnostics-update (id _trace event)
  "Handle diagnostics update for request ID."
  (when (and (equal id che-ui--current-request-id)
             ;; Stream callbacks already schedule a coalesced paint with the
             ;; newest content.  A second diagnostics paint for every chunk
             ;; doubled work and copied the bounded event history again.
             (not (memq (plist-get event :type)
                        '(stream-chunk stream-reasoning))))
    (che-ui--refresh-live-surfaces
     (che-request-diagnostics-snapshot id))))

(defvar-local che-ui--request-refresh-idle-ticks 0
  "Refreshes in a row that found a request which was no longer moving.")

(defconst che-ui--request-refresh-abandon-ticks 5
  "Idle refreshes after which a request with no Agent run is called abandoned.")

(defun che-ui--request-refresh-abandoned-p ()
  "Return non-nil when the refresh timer is refreshing a request that has ended.

A request whose Agent run is gone and whose live tail has not changed for a few
ticks is the tail of an attempt that was stopped from the outside.  Nothing will
arrive for it, and refreshing it once a second redraws a duration that only
grows: one live session did exactly that for sixty-six minutes, which is what
this answers."
  (if (che-agent-active-p che-ui--active-agent-run)
      (progn (setq che-ui--request-refresh-idle-ticks 0) nil)
    (setq che-ui--request-refresh-idle-ticks
          (1+ che-ui--request-refresh-idle-ticks))
    (when (> che-ui--request-refresh-idle-ticks
             che-ui--request-refresh-abandon-ticks)
      (setq che-ui--current-request-id nil)
      t)))

(defun che-ui--start-request-refresh-timer (buffer)
  "Start the live request refresh timer for BUFFER."
  (che-ui--clear-request-refresh-timer)
  (setq che-ui--request-refresh-timer
        (che-request-surface-start-refresh-timer
         buffer
         (lambda ()
           (and che-ui--current-request-id
                (not (che-ui--request-refresh-abandoned-p))))
         (lambda ()
           (che-ui--performance-checkpoint)
           (che-ui--refresh-live-surfaces))
         #'che-ui--clear-request-refresh-timer)))

(defun che-ui--terminal-run-marker (session status reason event)
  "Build the display-only message marking a run's terminal state.

The marker owns EVENT's explicit turn and step in SESSION.  It persists in the
session, renders as a transcript row, and is never sent to the model
\(the display-only categories are excluded from model messages)."
  (ignore session)
  (let* ((elapsed (che-ui--request-elapsed-seconds))
         (turn (plist-get event :turn))
         (steps (plist-get event :step))
         (_ (unless (and (integerp turn) (> turn 0)
                         (integerp steps) (>= steps 0))
              (error "Terminal event lacks explicit turn or step")))
         (total (che-transcript--format-duration elapsed))
         (text
          (pcase status
            ('completed
             (che-i18n 'run-completed
                        "✓ Completed · %s · %d steps" (or total "?") steps))
            ('partial
             (che-i18n 'run-stopped
                        "◆ Partial: %s · %s · %d steps"
                        (or reason "?") (or total "?") steps))
            ('blocked
             (che-i18n 'run-stopped
                        "◆ Blocked: %s · %s · %d steps"
                        (or reason "?") (or total "?") steps))
            ('cancelled
             (che-i18n 'run-cancelled "■ Cancelled · %s" (or total "?")))
            (_
             (che-i18n 'run-failed
                        "✗ Failed: %s · %s" (or reason "?") (or total "?"))))))
    (che-transcript-stamp
     (make-che-message
      :id (che-session-new-message-id)
      :role :system
      :content text
      :timestamp (current-time)
      :metadata (list :terminal-state status
                      :duration-seconds elapsed
                      :step-count steps))
     :turn turn :step steps :category 'turn-outcome)))

(cl-defun che-ui--record-terminal-marker
    (marker session &optional (buffer (current-buffer)))
  "Persist MARKER in SESSION and project it into the status line.

The session is passed in rather than read from the ambient current session: a
terminal outcome belongs to the run that produced it, and reading the ambient
session let a finishing run record its ending somewhere else — or fail silently
when no session was current.

The transcript's final row used to leave the reader inferring the outcome
from an absence: no spinner, no error, no progress.  An absence is a bad
signal -- it looks identical to a stall -- so the outcome is recorded as
a row of its own and projected into the status line.

Return the owned storage handle.  Only its commit continuation publishes the
outcome and redraws the original Session buffer.  A delayed ACK cannot replace
a successor's status line or draw into a buffer that switched Sessions."
  (che-session-append-messages-async
     session (list marker)
     (lambda (&rest _settled)
       (when (buffer-live-p buffer)
         (with-current-buffer buffer
           (when (eq che--current-session session)
             ;; A successor may already own the status line.  Its state must
             ;; not be replaced by the preceding turn's delayed ACK.
             (unless (che-ui--response-active-p)
               (setq che-ui--last-outcome (che-message-content marker))
               (che-ui--render-status-line))
             (che-ui--redraw-conversation)))))))

(defun che-ui--cleanup-request-state (&optional phase summary)
  "Clear current request state and optionally record PHASE and SUMMARY."
  (let ((source-buffer (current-buffer)))
    (che-request-surface-update-panel-if-visible
     source-buffer
     che-ui--current-request-id
     che-ui--request-tool-events))
  (when che-ui--current-request-id
    (when phase
      (che-request-diagnostics-record
       che-ui--current-request-id
       phase
       :handle che-ui--active-request-handle
       :process che-ui--active-stream-process
       :summary summary))
    (che-ui--unsubscribe-request-diagnostics)
    (che-ui--clear-request-refresh-timer)
    (che-ui--clear-live-render-timer)
    (che-ui--clear-request-hint-timer)
    (setq che-ui--request-hint-shown nil))
  (setq che-ui--request-tool-events nil)
  (che-ui--clear-pending-agent-start)
  (setq che-ui--last-approval-hint nil)
  (setq che-ui--last-tracked-tool-paths nil)
  (setq che-ui--last-tracked-tool-event-count nil)
  (setq che-ui--live-response-content "")
  (setq che-ui--live-reasoning-content "")
  (setq che-ui--live-trailers nil)
  (setq che-ui--last-render nil)
  (setq che-ui--current-request-id nil))

(defun che-ui--maybe-announce-approval-shortcuts (tool-events)
  "Show one native approval hint for TOOL-EVENTS when needed."
  (when-let ((hint (che-request-surface-approval-hint
                    tool-events
                    che-ui--last-approval-hint)))
    (setq che-ui--last-approval-hint (plist-get hint :signature))
    (let ((text (plist-get hint :text)))
      (message "%s" text)
      text)))

(defun che-ui--maybe-show-request-hint (buffer)
  "Show one stalled request hint in BUFFER if needed."
  (when (buffer-live-p buffer)
    (with-current-buffer buffer
      (when-let ((message-text
                  (and che-ui--current-request-id
                       (not che-ui--request-hint-shown)
                       (che-request-diagnostics-stall-message
                        che-ui--current-request-id))))
        (setq che-ui--request-hint-shown t)
        (che-ui--clear-request-hint-timer)
        (che-request-surface-update-panel-if-visible
         buffer
         che-ui--current-request-id
         che-ui--request-tool-events)
        (message "%s Use C-c C-p or M-x che-show-current-request-status for details."
                 message-text)))))

(defun che-ui--start-request-hint-timer (buffer)
  "Start the stalled request hint timer for BUFFER.

Repeats, and stops itself once it has something to say or once the
request ends.  It used to fire once: with the stall check now declining
to call a running tool a stall, a single shot landing during a long tool
call would be spent on nothing and a real stall afterwards would go
unreported -- trading a false alarm for a silence, which is not an
improvement."
  (che-ui--clear-request-hint-timer)
  (setq che-ui--request-hint-shown nil)
  (setq che-ui--request-hint-timer
        (run-at-time
         che-request-diagnostics-stall-threshold
         che-request-diagnostics-stall-threshold
         #'che-ui--maybe-show-request-hint
         buffer)))

(defun che-ui--begin-request (session provider model transport)
  "Create a diagnostics trace for SESSION, PROVIDER, MODEL, and TRANSPORT."
  (let ((request-id
         (che-request-diagnostics-create
          'chat
          provider
          model
          (list :session-id (che-session-id session)
                :session-name (che-session-name session)))))
    (setq che-ui--current-request-id request-id
          che-ui--latest-diagnostic-request-id request-id)
    (che-ui--performance-start request-id (che-session-id session))
    ;; A new request replaces the last outcome: while it runs, the status
    ;; line belongs to the phase in flight, not to what finished before.
    (setq che-ui--last-outcome nil)
    (che-request-diagnostics-record
     request-id
     'request-created
     :transport transport
     :summary (format "Preparing %s request" transport))
    (setq che-ui--request-tool-events nil)
    (setq che-ui--live-response-content "")
    (setq che-ui--live-reasoning-content "")
    (che-ui--clear-live-render-timer)
    (setq che-ui--last-live-render-at nil)
    (setq che-ui--last-tracked-tool-event-count nil)
    (setq che-ui--request-diagnostics-observer
          (che-request-surface-buffer-observer
           (current-buffer)
           #'che-ui--handle-request-diagnostics-update))
    (che-request-diagnostics-subscribe
     request-id
     che-ui--request-diagnostics-observer)
    (when che-request-panel-auto-show
      (che-request-panel-open (current-buffer) request-id nil))
    (che-ui--start-request-hint-timer (current-buffer))
    (che-ui--start-request-refresh-timer (current-buffer))
    request-id))

(defun che-show-current-request-status ()
  "Show diagnostics for the current chat request."
  (interactive)
  (if che-ui--current-request-id
      (che-request-diagnostics-show che-ui--current-request-id)
    (user-error "No active request diagnostics")))

(defun che-ui-toggle-request-panel ()
  "Toggle the request panel for the current chat buffer."
  (interactive)
  (che-request-panel-toggle
   (current-buffer)
   che-ui--current-request-id
   che-ui--request-tool-events))

(defun che-ui--point-in-input-p (&optional position)
  "Return non-nil when POSITION is inside the editable input area."
  (let ((pos (or position (point))))
    (and (markerp che-ui--input-overlay)
         (>= pos (marker-position che-ui--input-overlay)))))

(defun che-ui--input-token-bounds ()
  "Return bounds of the current token in the input area, or nil."
  (when (che-ui--point-in-input-p)
    (save-excursion
      (let ((end (point)))
        (skip-chars-backward "^ \t\n\"'`()[]{}<>")
        (let ((start (point)))
          (when (<= (marker-position che-ui--input-overlay) start)
            (cons start end)))))))

(defconst che-ui-baseline-command "send"
  "The command plain input runs through when nothing has claimed it.

Typing a line and pressing RET has always meant `talk to the model, and
write it down'.  Naming that behaviour makes it a command like any other,
which is what lets auto return to it: a default you can only leave by
remembering a magic word is a trap, and that is exactly what the previous
design was.")

(defconst che-ui--command-table
  '((:name "cancel"   :handler che-ui--command-cancel :while-busy t)
    (:name "pause"    :handler che-ui--command-pause  :while-busy t)
    (:name "hold"     :handler che-ui--command-hold   :while-busy t)
    (:name "resume"   :handler che-ui--command-resume :while-busy t)
    (:name "stop"     :handler che-ui--command-stop   :while-busy t)
    (:name "deadline" :handler che-ui--command-deadline :while-busy t)
    (:name "help"     :handler che-ui--command-help   :while-busy t)
    (:name "model"    :handler che-ui--command-model  :while-busy t)
    (:name "system-prompt" :handler che-ui--command-system-prompt
     :arguments ("edit" "reload" "status"))
    (:name "ollama"   :handler che-ui--command-ollama :while-busy t)
    (:name "send"     :handler che-ui--command-send   :default sticky :while-busy t)
    (:name "quick"    :handler che-ui--command-quick  :default reset)
    (:name "cmd"      :handler che-ui--command-shell  :default sticky)
    (:name "stage"    :handler che-ui--command-stage  :default sticky :while-busy t)
    (:name "cd"       :handler che-ui--command-cd)
    (:name "pwd"      :handler che-ui--command-pwd)
    (:name "root"     :handler che-ui--command-root)
    (:name "target"   :handler che-ui--command-target)
    (:name "new"      :handler che-ui--command-new)
    (:name "rename"   :handler che-ui--command-rename)
    (:name "list"     :handler che-ui--command-list)
    (:name "save"     :handler che-ui--command-save)
    (:name "clear"    :handler che-ui--command-clear)
    (:name "goal"     :handler che-ui--command-goal)
    (:name "plan"     :handler che-ui--command-plan)
    (:name "repl"     :handler che-ui--command-repl :while-busy t)
    (:name "memory"   :handler che-memory-dispatch)
    (:name "notes"    :handler che-notes-dispatch)
    (:name "knowledge" :handler che-knowledge-dispatch)
    (:name "approve"  :handler che-ui--command-approve)
    (:name "auto"     :handler che-ui--command-auto))
  "What each slash command is, declared rather than listed per property.

`:handler' takes the argument text, which may be empty.  A name absent
from this table, and not an alias of one, is rejected as an unknown
command.  Slash-prefixed prose uses the explicit literal escape.

`:while-busy' means the command still runs while a response is in flight.

`:default' says what using the command does to the session's default
command, which is what plain input runs through:

  sticky  Becomes the default.  For work that comes in runs -- you rarely
          run one shell command, or queue one note.
  reset   Returns the default to `che-ui-baseline-command'.
  nil     Leaves the default alone.  A command you reach for once says
          nothing about what the next line means.

`/quick' asks without recording, so it resets rather than sticking.  As a
sticky default it would quietly stop the conversation being written down,
and a footgun that only surfaces later is the worst kind.  Resetting
still gets a reader out of shell mode, which is the thing that actually
went wrong when only `/cmd' could hold plain input.

One entry per command, and every other spelling is an alias.  `/ask' and
`/question' were once entries of their own sharing a handler, which is
how they came to have three names between them for the aside and none at
all for the conversation.  They are gone rather than reassigned: both
names read equally well as `/send' and as `/quick', so whichever one they
pointed at, a reader would have had to remember which.  A name that has to
be memorized to be distinguished from its neighbour is not carrying its
weight.")

;; Punctuation, not translation: registered as aliases so the table stays
;; one entry per command, and registered under a language so they are
;; accepted whatever `che-language' says.
(che-i18n-register-aliases
 'en
 '(("?" . "quick")
   ("!" . "cmd")))

(defun che-ui--command-entry (name)
  "Return the table entry for slash command NAME, or nil.

NAME may be a localized alias, which resolves to the canonical entry so
that every property of a command is declared once."
  (let ((canonical (or (and (fboundp 'che-i18n-resolve-alias)
                            (che-i18n-resolve-alias name))
                       name)))
    (seq-find (lambda (entry) (equal (plist-get entry :name) canonical))
              che-ui--command-table)))

(defun che-ui--command-canonical-name (name)
  "Return the canonical name for slash command NAME, or nil."
  (plist-get (che-ui--command-entry name) :name))

(defun che-ui--command-handler (name)
  "Return the handler for slash command NAME, or nil."
  (plist-get (che-ui--command-entry name) :handler))

(defun che-ui--command-default-effect (name)
  "Return what using command NAME does to the default: `sticky', `reset' or nil."
  (plist-get (che-ui--command-entry name) :default))

(defun che-ui--command-repeatable-p (name)
  "Return non-nil when slash command NAME may become the default."
  (eq (che-ui--command-default-effect name) 'sticky))

(defun che-ui--repeatable-command-names ()
  "Return the names of every command that may become the default."
  (delete-dups
   (delq nil
         (mapcar (lambda (entry)
                   (and (eq (plist-get entry :default) 'sticky)
                        (plist-get entry :name)))
                 che-ui--command-table))))

(defun che-ui--command-token-bounds ()
  "Return the bounds of a slash command being typed, or nil.

A `/' opening the input area is a command; the same character anywhere
else is part of a path.  `/path/to/user' has a second slash and is a path
again, so the ambiguity resolves as soon as there is enough to resolve
it."
  (when-let* ((bounds (che-ui--input-token-bounds))
              (input-start (marker-position che-ui--input-overlay)))
    (and (= (car bounds) input-start)
         (let ((token (buffer-substring-no-properties (car bounds) (cdr bounds))))
           ;; A full-width solidus is what an input method produces for a slash,
           ;; and the argument path already accepts both.  Declining it here made
           ;; the command list depend on the input method rather than on intent.
           (and (string-match-p "\\`[/／]" token)
                (not (string-match-p "[/／]" (substring token 1)))
                bounds)))))

(defun che-ui--command-completion-at-point ()
  "Complete a slash command at the start of the input area.

Without this, `/' reaches the path completion below and answers a request
for the command list with the contents of the root directory."
  (when-let ((bounds (che-ui--command-token-bounds)))
    (list (1+ (car bounds))
          (cdr bounds)
          (che-ui--command-completion-table)
          :exclusive 'no
          :annotation-function #'che-ui--command-annotation
          :company-kind (lambda (_candidate) 'keyword))))

(defun che-ui--command-completion-table ()
  "Return the slash command names offered for completion.

The canonical name is always offered, because it is the name the command is
registered under and the name a reader may well type; the current language's
translation of it is offered as well.  Every language's aliases at once would be
noise, so no other language's translation appears."
  (delete-dups
   (apply #'append
          (mapcar (lambda (entry)
                    (let* ((name (plist-get entry :name))
                           (localized (and (fboundp 'che-i18n-localized-name)
                                           (che-i18n-localized-name name))))
                      ;; Both names are accepted by the dispatcher, so both are
                      ;; offered: a reader who types the canonical name of a
                      ;; command that is displayed under a translation has to find
                      ;; it, and one who types the translation does too.
                      (if (and localized (not (equal localized name)))
                          (list name localized)
                        (list name))))
                  che-ui--command-table))))

(defun che-ui--command-annotation (name)
  "Return a short annotation for slash command NAME."
  (pcase (che-ui--command-default-effect name)
    ('sticky (concat "  " (che-i18n 'command-annotation-sticky
                                     "can hold plain input")))
    (_ (if (plist-get (che-ui--command-entry name) :while-busy)
           (concat "  " (che-i18n 'command-annotation-while-busy
                                   "works while busy"))
         ""))))

(defun che-ui--command-usage-records (&optional session)
  "Return command usage records for SESSION."
  (let ((stored (che-session-metadata-get
                 (or session che--current-session)
                 :che-ui-command-usage)))
    (when (or (vectorp stored) (listp stored))
      (let ((records (append stored nil)))
        (when (seq-every-p
               (lambda (record)
                 (and (proper-list-p record)
                      (equal (sort (mapcar #'car record)
                                   (lambda (left right)
                                     (string-lessp (format "%s" left)
                                                   (format "%s" right))))
                             '(count name))
                      (stringp (alist-get 'name record))
                      (natnump (alist-get 'count record))))
               records)
          records)))))

(defun che-ui--command-usage-count (name &optional session)
  "Return successful dispatch count for canonical command NAME in SESSION."
  (let ((record
         (seq-find
          (lambda (entry) (equal (alist-get 'name entry) name))
          (che-ui--command-usage-records session))))
    (or (and record (alist-get 'count record)) 0)))

(defun che-ui--commit-command-usage (session name owner-key persistent)
  "Queue one usage increment against SESSION's owned head.
This passive statistic must not turn an already dispatched command into failure."
  (condition-case err
      (when (equal owner-key (che-session--authority-key session))
        (let ((store (and persistent
                          (che-session-store-get (car owner-key) (cdr owner-key)))))
          (cond
           ((and store (che-session-store-frozen-p store)) nil)
           ((and store (che-session-store-publication store))
            (che-session-store-handle-then
             (che-session-store-candidate-handle (che-session-store-publication store))
             (lambda (handle)
               (when (che-session-store-handle-published-p handle)
                 (che-ui--commit-command-usage session name owner-key persistent)))))
           (t
            (let* ((predecessor (and persistent
                                     (che-session--owned-predecessor
                                      (or store (che-session-storage session)))))
                   (source (if predecessor
                               (plist-get (che-session-store-candidate-sealed predecessor) :session)
                             session))
                   (records (che-session-store--copy-detached
                             (che-ui--command-usage-records source)))
                   (record (seq-find
                            (lambda (entry) (equal (alist-get 'name entry) name)) records)))
              (if record
                  (setcdr (assq 'count record) (1+ (alist-get 'count record)))
                (setq records (append records (list `((name . ,name) (count . 1))))))
              (if persistent
                  (che-session-set-metadata-async session :che-ui-command-usage (vconcat records))
                (che-session-metadata-set session :che-ui-command-usage (vconcat records))))))))
    (error (message "Command usage was not recorded: %s" (error-message-string err)) nil)))

(defun che-ui--record-command-usage (name)
  "Record a successful dispatch without synchronous save or early live mutation."
  (when (and che--current-session (che-ui--command-entry name))
    (che-ui--commit-command-usage
     che--current-session (copy-sequence name)
     (che-session-store--copy-detached (che-session--authority-key che--current-session))
     che-session-auto-save)))

(defun che-ui--command-hint-model ()
  "Return a passive slash-command hint model at point, or nil."
  (when-let ((bounds (che-ui--command-token-bounds)))
    (when (= (point) (cdr bounds))
      (let ((prefix (buffer-substring-no-properties
                     (1+ (car bounds)) (cdr bounds))))
        (make-che-input-hint-model
         :source 'slash-command
         :prefix prefix
         :anchor-start (car bounds)
         :anchor-end (cdr bounds)
         :candidates
         (mapcar
          (lambda (entry)
            (let* ((canonical (plist-get entry :name))
                   (display (che-ui--display-command-name canonical)))
              (make-che-input-hint-candidate
               :key canonical
               :completion display
               :display (concat "/" display)
               :annotation (che-ui--command-annotation canonical)
               :frequency (che-ui--command-usage-count canonical))))
          che-ui--command-table))))))

(defun che-ui--command-argument-context ()
  "Return completion context for one declared slash-command argument."
  (when (and (che-ui--point-in-input-p)
             (= (point) (point-max)))
    (let* ((input-start (marker-position che-ui--input-overlay))
           (text (buffer-substring-no-properties input-start (point))))
      (when (string-match
             "\\`[/／]\\([^[:space:]]+\\)[[:space:]]+\\([^[:space:]]*\\)\\'"
             text)
        (let* ((name (downcase (che-command-fold-name (match-string 1 text))))
               (entry (che-ui--command-entry name))
               (arguments (plist-get entry :arguments)))
          (when arguments
            (list :start (+ input-start (match-beginning 2))
                  :end (+ input-start (match-end 2))
                  :prefix (downcase
                           (che-command-fold-name (match-string 2 text)))
                  :arguments arguments)))))))

(defun che-ui--command-argument-completion-at-point ()
  "Complete a declared slash-command argument without selecting a row."
  (when-let ((context (che-ui--command-argument-context)))
    (let ((arguments (plist-get context :arguments)))
      (list (plist-get context :start)
            (plist-get context :end)
            (lambda (string predicate action)
              (complete-with-action
               action arguments
               (downcase (che-command-fold-name string)) predicate))
            :exclusive 'no
            :company-kind (lambda (_candidate) 'value)))))

(defun che-ui--command-argument-hint-model ()
  "Return passive hints for a declared slash-command argument."
  (when-let ((context (che-ui--command-argument-context)))
    (make-che-input-hint-model
     :source 'command-argument
     :prefix (plist-get context :prefix)
     :anchor-start (plist-get context :start)
     :anchor-end (plist-get context :end)
     :candidates
     (mapcar
      (lambda (argument)
        (make-che-input-hint-candidate
         :key argument :completion argument :display argument
         :annotation "" :frequency 0))
      (plist-get context :arguments)))))

(defun che-ui--model-argument-bounds ()
  "Return bounds of a `/model' target being typed at point, or nil."
  (when (and (che-ui--point-in-input-p)
             (= (point) (point-max)))
    (let* ((input-start (marker-position che-ui--input-overlay))
           (text (buffer-substring-no-properties input-start (point))))
      (when (string-match
             "\\`[/／]model[[:space:]]+\\([^[:space:]]*\\)\\'" text)
        (cons (+ input-start (match-beginning 1))
              (+ input-start (match-end 1)))))))

(defun che-ui--model-argument-completion-at-point ()
  "Complete a `/model' target without opening a selection session."
  (when-let ((bounds (che-ui--model-argument-bounds)))
    (list (car bounds)
          (cdr bounds)
          (mapcar #'car (che-ui--model-target-candidates))
          :exclusive 'no
          :company-kind (lambda (_candidate) 'value))))

(defun che-ui--model-argument-hint-model ()
  "Return passive configured-model hints after `/model', or nil."
  (when-let ((bounds (che-ui--model-argument-bounds)))
    (let ((prefix (buffer-substring-no-properties (car bounds) (cdr bounds))))
      (make-che-input-hint-model
       :source 'model-target
       :prefix prefix
       :anchor-start (car bounds)
       :anchor-end (cdr bounds)
       :candidates
       (mapcar
        (lambda (entry)
          (make-che-input-hint-candidate
           :key (car entry)
           :completion (car entry)
           :display (car entry)
           :annotation ""
           :frequency 0))
        (che-ui--model-target-candidates))))))

(defun che-ui--path-token-p (token)
  "Return non-nil when TOKEN looks like a file path fragment."
  (and (stringp token)
       (not (string-empty-p token))
       ;; A slash command is not a path; see
       ;; `che-ui--command-token-bounds'.
       (not (che-ui--command-token-bounds))
       (or (string-prefix-p "/" token)
           (string-prefix-p "~/" token)
           (string-prefix-p "./" token)
           (string-prefix-p "../" token)
           (string-match-p "/" token))))

(defun che-ui--path-completion-root ()
  "Return the base directory for relative input path completion.

An owned workspace wins, then the explicit active work target, then the
session root.  The working directory is only the fallback: none of these
identities is inferred from whichever buffer happened to be current."
  (file-name-as-directory
   (or (when-let* ((workspace (and che--current-session
                                   (che-workspace-get che--current-session))))
         (and (memq (che-workspace-status workspace) '(active dirty))
              (che-workspace-path workspace)))
       (and che--current-session
            (che-work-target-active-root che--current-session))
       (and che--current-session
            (che-session-root-directory che--current-session))
       default-directory)))

(defun che-ui--path-completion-candidates (token base-directory)
  "Return completion candidates for TOKEN relative to BASE-DIRECTORY."
  (let* ((directory-prefix (or (file-name-directory token) ""))
         (file-prefix (file-name-nondirectory token))
         (completion-root (if (or (string-prefix-p "/" token)
                                  (string-prefix-p "~/" token))
                              (expand-file-name directory-prefix)
                            (expand-file-name directory-prefix base-directory)))
         (default-directory (file-name-as-directory completion-root)))
    (mapcar (lambda (candidate)
              (concat directory-prefix candidate))
            (file-name-all-completions file-prefix default-directory))))

(defun che-ui--path-completion-at-point ()
  "Return a completion data form for path-like input tokens."
  (when-let* ((bounds (che-ui--input-token-bounds))
              (token (buffer-substring-no-properties (car bounds) (cdr bounds)))
              ((che-ui--path-token-p token)))
    (let ((base-directory (che-ui--path-completion-root)))
      (list
       (car bounds)
       (cdr bounds)
       (lambda (string predicate action)
         (if (eq action 'metadata)
             '(metadata (category . file))
           (complete-with-action
            action
            (che-ui--path-completion-candidates string base-directory)
            string
            predicate)))
       :exclusive 'no
       :company-kind (lambda (_candidate) 'file)))))

(defun che-ui--common-prefix (strings)
  "Return the exact longest common prefix of non-empty STRINGS."
  (let ((prefix (copy-sequence (car strings))))
    (dolist (string (cdr strings))
      (let ((limit (min (length prefix) (length string)))
            (index 0))
        (while (and (< index limit)
                    (= (aref prefix index) (aref string index)))
          (setq index (1+ index)))
        (setq prefix (substring prefix 0 index))))
    prefix))

(defun che-ui-complete-input ()
  "Expand the current input token without opening a selection session."
  (interactive)
  (che-input-hint-clear)
  (when-let* ((capf (run-hook-with-args-until-success
                     'completion-at-point-functions))
              (start (nth 0 capf))
              (end (nth 1 capf))
              (table (nth 2 capf)))
    (let* ((predicate (plist-get (nthcdr 3 capf) :predicate))
           (input (buffer-substring-no-properties start end))
           (candidates (all-completions input table predicate))
           (target (cond
                    ((null candidates) nil)
                    ((null (cdr candidates)) (car candidates))
                    (t (che-ui--common-prefix candidates)))))
      (when (and target (> (length target) (length input)))
        (delete-region start end)
        (goto-char start)
        (insert target)))))

(defun che-ui-insert-newline ()
  "Insert a newline in the input area without sending the message."
  (interactive)
  (unless (che-ui--point-in-input-p)
    (goto-char (point-max)))
  (insert "\n"))

(defun che-ui--human-bytes (bytes)
  "Return BYTES as a compact size for the attachment row."
  (cond
   ((< bytes 1024) (format "%d B" bytes))
   ((< bytes (* 1024 1024)) (format "%.1f KB" (/ bytes 1024.0)))
   (t (format "%.1f MB" (/ bytes 1048576.0)))))

(defun che-ui--attachment-label (part)
  "Return a compact label for attachment PART."
  (format "%s  %s  %s"
          (symbol-name (che-content-part-type part))
          (che-content-part-name part)
          (che-ui--human-bytes (che-content-part-size part))))

(defun che-ui--pending-attachments-prompt ()
  "Return prompt rows for attachments staged with the current input."
  (if (null che-ui--pending-content-parts)
      ""
    (concat
     (che-ui--prompt-segment
      (format "  Attachments (%d)\n" (length che-ui--pending-content-parts))
      'face 'font-lock-keyword-face)
     (mapconcat
      (lambda (part)
        (che-ui--prompt-segment
         (format "    %s\n" (che-ui--attachment-label part))
         'face 'shadow
         'help-echo "M-x che-ui-preview-attachment to preview"))
      che-ui--pending-content-parts
      ""))))

(defun che-ui--refresh-attachment-prompt ()
  "Refresh the input prompt after its staged attachments change."
  (when (and (derived-mode-p 'che-mode)
             (markerp che-ui--input-overlay))
    (che-ui--render-input-prompt)))

(defun che-ui-attach-file (file)
  "Stage FILE as a durable attachment for the next recorded message."
  (interactive "fAttach file: ")
  (unless che--current-session
    (user-error "No active chat session"))
  (let ((part (che-content-attach-file file)))
    (unless (seq-some
             (lambda (existing)
               (and (eq (che-content-part-type existing)
                        (che-content-part-type part))
                    (equal (che-content-part-attachment-id existing)
                           (che-content-part-attachment-id part))))
             che-ui--pending-content-parts)
      (setq che-ui--pending-content-parts
            (append che-ui--pending-content-parts (list part))))
    (che-ui--refresh-attachment-prompt)
    (message "Attached %s" (che-content-part-name part))))

(defun che-ui--clipboard-image-data ()
  "Return clipboard image data and suffix, or nil when unavailable."
  (catch 'image
    (dolist (entry '(("image/png" . ".png")
                     ("image/jpeg" . ".jpg")))
      (let ((data (and (fboundp 'gui-get-selection)
                       (ignore-errors
                         (gui-get-selection
                          'CLIPBOARD (intern (car entry)))))))
        (when (and (stringp data) (> (length data) 0))
          (throw 'image (cons data (cdr entry))))))))

(defun che-ui--clipboard-image-file ()
  "Copy the clipboard image to a temporary file and return its path."
  (if-let* ((entry (che-ui--clipboard-image-data)))
      (let ((file (make-temp-file "che-clipboard-" nil (cdr entry))))
        (with-temp-buffer
          (set-buffer-multibyte nil)
          (insert (car entry))
          (write-region (point-min) (point-max) file nil 'silent))
        file)
    (when-let* ((program (executable-find "pngpaste")))
      (let ((file (make-temp-file "che-clipboard-" nil ".png")))
        (if (= 0 (call-process program nil nil nil file))
            file
          (delete-file file)
          nil)))))

(defun che-ui-paste-image ()
  "Stage the image currently on the system clipboard."
  (interactive)
  (unless che--current-session
    (user-error "No active chat session"))
  (let ((file (che-ui--clipboard-image-file)))
    (unless file
      (user-error "The clipboard does not contain a readable image"))
    (unwind-protect
        (let ((part (che-content-attach-file file 'image)))
          (setf (che-content-part-name part)
                (format "clipboard-%s.png" (format-time-string "%Y%m%d-%H%M%S")))
          (setq che-ui--pending-content-parts
                (append che-ui--pending-content-parts (list part)))
          (che-ui--refresh-attachment-prompt)
          (message "Attached clipboard image"))
      (when (file-exists-p file)
        (delete-file file)))))

(defun che-ui--all-attachment-parts ()
  "Return staged and recorded attachments available for preview."
  (let ((parts (copy-sequence che-ui--pending-content-parts)))
    (when che--current-session
      (dolist (message (reverse (che-session-messages che--current-session)))
        (dolist (part (che-message-parts message))
          (when (memq (che-content-part-type part) '(image file))
            (push part parts)))))
    (delete-dups parts)))

(defun che-ui--choose-attachment (parts prompt)
  "Choose one of PARTS using PROMPT and return it."
  (let ((index 0)
        choices)
    (dolist (part parts)
      (setq index (1+ index))
      (push (cons (format "%d  %s" index (che-ui--attachment-label part))
                  part)
            choices))
    (setq choices (nreverse choices))
    (cdr (assoc (completing-read prompt choices nil t) choices))))

(defun che-ui--open-attachment-part (part)
  "Preview or open durable attachment PART."
  (let ((file (che-content-part-file part)))
    (if (eq (che-content-part-type part) 'image)
        (let ((image (create-image file nil nil))
              (buffer (get-buffer-create "*che-attachment-preview*")))
          (unless image
            (user-error "Emacs cannot decode %s"
                        (che-content-part-mime-type part)))
          (with-current-buffer buffer
            (let ((inhibit-read-only t))
              (erase-buffer)
              (insert-image image (che-content-part-name part))
              (insert "\n"))
            (special-mode))
          (pop-to-buffer buffer))
      (find-file-other-window file))))

(defun che-ui--attachment-at-point ()
  "Return the transcript attachment at point, including the row's end."
  (or (get-text-property (point) 'che-ui-attachment)
      (and (> (point) (point-min))
           (get-text-property (1- (point)) 'che-ui-attachment))))

(defun che-ui-open-attachment-at-point ()
  "Open the transcript attachment under point."
  (interactive)
  (let ((part (che-ui--attachment-at-point)))
    (unless part
      (user-error "No attachment at point"))
    (che-ui--open-attachment-part part)))

(defun che-ui--open-attachment-at-mouse (event)
  "Open the transcript attachment clicked by EVENT."
  (interactive "e")
  (mouse-set-point event)
  (che-ui-open-attachment-at-point))

(defvar che-ui-attachment-map
  (let ((map (make-sparse-keymap)))
    (define-key map (kbd "RET") #'che-ui-open-attachment-at-point)
    (define-key map [mouse-1] #'che-ui--open-attachment-at-mouse)
    map)
  "Keymap active on transcript attachment rows and inline images.")

(defun che-ui-preview-attachment ()
  "Preview a staged or recorded attachment."
  (interactive)
  (let* ((parts (che-ui--all-attachment-parts))
         (part (and parts (che-ui--choose-attachment parts "Preview: "))))
    (unless part
      (user-error "No attachments are available"))
    (che-ui--open-attachment-part part)))

(defun che-ui-remove-attachment (&optional all)
  "Remove one staged attachment, or every staged attachment with ALL."
  (interactive "P")
  (unless che-ui--pending-content-parts
    (user-error "No staged attachments"))
  (if all
      (setq che-ui--pending-content-parts nil)
    (let ((part (che-ui--choose-attachment
                 che-ui--pending-content-parts "Remove: ")))
      (setq che-ui--pending-content-parts
            (delq part che-ui--pending-content-parts))))
  (che-ui--refresh-attachment-prompt)
  (message "%s" (if all "Removed all attachments" "Removed attachment")))

(defun che-ui-beginning-of-input ()
  "Move to the start of what you typed, not to the start of the line.

The prompt is buffer text, so plain `move-beginning-of-line' lands before
the `> ' -- a position where typing inserts outside the input area and
`C-k' takes the prompt with it.  On a continuation line inside the input,
the line start is what is wanted."
  (interactive)
  (let ((input-start (and che-ui--input-overlay
                          (marker-position che-ui--input-overlay))))
    (if (and input-start
             (>= (point) input-start)
             (<= (line-beginning-position) input-start))
        (goto-char input-start)
      (move-beginning-of-line 1))))

(defun che-ui--capability-lines (session)
  "Return the header lines describing what SESSION carries, or nil.

A plain conversation has nothing to say here and gets nothing.  What a
code session shows -- the project it is rooted in, the file in focus, the
files in context -- is exactly what changes its requests, so the header
doubles as the answer to why a reply mentioned a file nobody named."
  (when (and session
             (fboundp 'che-code-session-p)
             (che-code-session-p session))
    (let ((project (che-code-session-project-root session))
          (focus (che-code-session-focus-file session))
          (strategy (che-code-session-context-strategy session))
          (files (che-code-session-context-files session)))
      (concat
       (format "Code: %s"
               (if project (abbreviate-file-name project) "no project root"))
       (when strategy (format " | context %s" strategy))
       "\n"
       (when focus
         (format "Focus: %s\n" (abbreviate-file-name focus)))
       (when files
         (format "Context: %d file(s): %s\n"
                 (length files)
                 (mapconcat #'file-name-nondirectory files ", ")))))))

(defun che-ui-setup-buffer (session)
  "Setup chat buffer for SESSION."
  (che-ui--cancel-shell-jobs)
  (che-ui--clear-request-hint-timer)
  (che-ui--clear-request-refresh-timer)
  (che-ui--unsubscribe-request-diagnostics)
  (setq che-ui--current-request-id nil)
  (setq che-ui--request-hint-shown nil)
  (setq che-ui--request-tool-events nil)
  (setq che-ui--last-approval-hint nil)
  (setq che-ui--last-tracked-tool-paths nil)
  (setq che-ui--live-response-content "")
  (setq che-ui--live-reasoning-content "")
  (setq che-ui--live-trailers nil)
  (setq che-ui--last-render nil)
  (setq che-ui--rendered-message-ids nil)
  (setq che-ui--opened-fold-groups nil)
  (setq che-ui--work-shelf-start nil)
  (setq che-ui--work-shelf-end nil)
  (setq che-ui--work-shelf-open nil)
  (setq che-ui--work-shelf-expanded-sections (make-hash-table :test 'eq))
  (setq che-ui--work-shelf-section-ids nil)
  (che-ui--restore-queued-sends session)
  (che-ui--restore-pending-incorporations session)
  (che-request-panel-close (current-buffer))
  (let ((inhibit-read-only t))
    (erase-buffer)
    (insert (propertize (format "═══ %s ═══\n"
                                (che-session-display-name session))
                       'face 'header-line))
    (insert (propertize (format "%s\n" (che-ui--status-line session))
                       'face 'shadow))
    (when-let ((capability (che-ui--capability-lines session)))
      (insert (propertize capability 'face 'shadow)))
    (insert "\n")
    (setq che-ui--conversation-start (copy-marker (point) nil))
    (che-ui--render-committed-messages
     (che-session-messages session))
    (setq che-ui--live-start (copy-marker (point) nil))
    (setq che-ui--messages-end (point-marker))
    (che-ui--setup-input-area))
  (when che-ui--recovered-successor-incorporations
    (che-ui--start-successor-incorporations
     che-ui--recovered-successor-incorporations)))

(defun che-ui--insert-message (msg)
  "Insert message MSG into the buffer as transcript parts.

Goes through the transcript so a message drawn as it arrives looks the
same as the same message drawn from the record after a reload."
  (che-ui--insert-plan (che-ui--message-plan msg)))

;; ------------------------------------------------------------------
;; Transcript rendering
;; ------------------------------------------------------------------
;;
;; A run is not one answer.  It reasons, calls a tool, reads the result,
;; reasons again, and only then replies.  This display used to draw the
;; whole run into one mutable region, so step N's text was deleted to
;; make room for step N+1 and the reader was left with a question at the
;; top, an answer at the bottom, and nothing in between.
;;
;; Every step is already recorded: the agent loop emits
;; `message-appended' for each one and it is persisted immediately.  So
;; the display does not need to keep anything -- it draws the record.
;; `che-transcript-plan' says what to draw and what to fold; this code
;; only puts it on screen.
;;
;; Two regions, because they change at different rates.  Committed
;; history is redrawn when the record changes: a message appended, a
;; message sent, a fold toggled.  The live tail is redrawn on every
;; stream chunk, and it is short, so a long conversation does not get
;; slower to stream into.

(defcustom che-ui-detail-indent "  "
  "Prefix marking a transcript part as detail rather than as the answer."
  :type 'string
  :group 'che-ui)

(defcustom che-ui-detail-inline-max 64
  "Longest detail text still shown on the same line as its label."
  :type 'integer
  :group 'che-ui)

(defun che-ui--toggle-fold-at-mouse (event)
  "Toggle the fold group EVENT was delivered on."
  (interactive "e")
  (mouse-set-point event)
  (che-ui-toggle-fold))

(defvar che-ui-fold-row-map
  (let ((map (make-sparse-keymap)))
    (define-key map (kbd "RET") #'che-ui-toggle-fold)
    (define-key map (kbd "TAB") #'che-ui-toggle-fold)
    (define-key map [mouse-1] #'che-ui--toggle-fold-at-mouse)
    map)
  "Keymap active on a fold row.

Carried as a text property, so `RET' toggles a fold where a fold is and
still sends the message everywhere else.")

(defun che-ui--insert-fold-row (instruction)
  "Insert the summary row standing in for what INSTRUCTION hides."
  (let ((group (plist-get instruction :group)))
    (insert (propertize (concat che-ui-detail-indent
                                (che-transcript-fold-row-text instruction)
                                "\n")
                        'face 'che-transcript-fold-row
                        'che-ui-fold-group group
                        'keymap che-ui-fold-row-map
                        'mouse-face 'highlight
                        'help-echo (if (plist-get instruction :open)
                                       (che-i18n 'fold-echo-close
                                                  "RET or mouse-1 to fold")
                                     (che-i18n 'fold-echo-open
                                                "RET or mouse-1 to expand"))))))

(defun che-ui--insert-detail (label text face)
  "Insert TEXT as a detail block titled LABEL, drawn in FACE."
  (let* ((body (string-trim-right (or text "")))
         (title (concat che-ui-detail-indent
                        (or label (che-i18n 'detail-label "Detail")))))
    (if (string-empty-p body)
        (insert (propertize (concat title "\n") 'face face))
      (if (and (not (string-match-p "\n" body))
               (<= (length body) che-ui-detail-inline-max))
          (insert (propertize (format "%s: %s\n" title body) 'face face))
        (insert (propertize (concat title "\n") 'face face))
        (dolist (line (split-string body "\n"))
          (insert (propertize (concat che-ui-detail-indent
                                      che-ui-detail-indent line "\n")
                              'face face)))))))

(defun che-ui--insert-mdp-detail (label text face)
  "Insert MDP TEXT as a Markdown document below detail LABEL in FACE."
  (let ((body (string-trim-right (or text "")))
        (title (concat che-ui-detail-indent
                       (or label (che-i18n 'detail-label "Detail")))))
    (insert (propertize (concat title "\n") 'face face))
    (unless (string-empty-p body)
      ;; Keep the document at column zero.  Tables use absolute display
      ;; columns, so adding detail indentation would undo their alignment.
      (insert (che-markdown-render body face))
      (insert "\n"))))

(defun che-ui--open-block ()
  "Ensure a blank line separates what follows from the detail above it.

Detail lines end in a single newline so a run of them reads as one block.
A question or an answer starting immediately after would be pulled into
that block."
  (unless (or (bolp) (bobp))
    (insert "\n"))
  (unless (or (bobp)
              (and (> (point) (1+ (point-min)))
                   (eq (char-before (1- (point))) ?\n)))
    (insert "\n")))

(defconst che-ui--pending-query-property 'che-ui-pending-query
  "Property marking the note that says a one-off question is in flight.

Marked rather than found by searching for its own text: the text is
translated, and a search for the English would quietly stop finding it in
any other language, leaving the note on screen under the answer.")

(defface che-ui-role-user
  '((t :inherit font-lock-keyword-face :weight bold))
  "Face for the user role label."
  :group 'chat)

(defface che-ui-role-assistant
  '((t :inherit font-lock-function-name-face :weight bold))
  "Face for assistant role labels."
  :group 'chat)

(defface che-ui-role-assistant-live
  '((t :inherit (che-ui-role-assistant shadow) :slant italic))
  "Face for an assistant response that has not joined the transcript yet."
  :group 'chat)

(defface che-ui-role-system
  '((t :inherit font-lock-comment-face :weight bold))
  "Face for system role labels."
  :group 'chat)

(defconst che-ui--role-faces
  '((user . che-ui-role-user)
    (assistant . che-ui-role-assistant)
    (assistant-live . che-ui-role-assistant-live)
    (assistant-quick . che-ui-role-assistant)
    (system . che-ui-role-system))
  "The face each role label is drawn in.")

(defun che-ui--role-label (role)
  "Return the text naming ROLE in the reader's language."
  (pcase role
    ('user (che-i18n 'role-you "You"))
    ('assistant (che-i18n 'role-assistant "Assistant"))
    ('assistant-live (che-i18n 'role-assistant-live "Assistant (live)"))
    ('assistant-quick (che-i18n 'role-assistant-quick "Assistant (quick)"))
    ('system (che-i18n 'role-system "System"))))

(defun che-ui--insert-role-label (role)
  "Insert the label for ROLE and the newline that follows it."
  (let ((face (alist-get role che-ui--role-faces)))
    (insert (propertize (concat (che-ui--role-label role) ":\n")
                        'face face
                        ;; Keep a semantic property beside the appearance.
                        ;; If another display pass clears `face', the live
                        ;; renderer can restore it without guessing from
                        ;; translated label text.
                        'che-ui-role role
                        'rear-nonsticky '(face che-ui-role)))))

(defun che-ui--repair-role-faces (start end)
  "Restore role faces carrying semantic labels between START and END."
  (let ((position start))
    (while (< position end)
      (let* ((role (get-text-property position 'che-ui-role))
             (next (or (next-single-property-change
                        position 'che-ui-role nil end)
                       end)))
        (when role
          (put-text-property position next 'face
                             (alist-get role che-ui--role-faces)))
        (setq position next)))))

(defun che-ui--attachment-inline-image (part)
  "Return a verified bounded image spec for PART, or nil as text fallback."
  (when (and (eq (che-content-part-type part) 'image)
             (display-graphic-p))
    (let* ((path (che-content-attachment-path
                  (che-content-part-attachment-id part)))
           (attributes (file-attributes path 'string))
           (key (list (che-content-part-attachment-id part)
                      (and attributes (file-attribute-size attributes))
                      (and attributes
                           (file-attribute-modification-time attributes))
                      che-ui-inline-image-max-width
                      che-ui-inline-image-max-height))
           (cache (or che-ui--attachment-image-cache
                      (setq che-ui--attachment-image-cache
                            (make-hash-table :test 'equal))))
           (cached (gethash key cache 'missing)))
      (if (not (eq cached 'missing))
          (unless (eq cached 'unavailable) cached)
        (when (> (hash-table-count cache) 64)
          (clrhash cache))
        (let ((image
               (condition-case nil
                   (create-image
                    (che-content-part-file part) nil nil
                    :max-width che-ui-inline-image-max-width
                    :max-height che-ui-inline-image-max-height)
                 (error nil))))
          (puthash key (or image 'unavailable) cache)
          image)))))

(defun che-ui--insert-attachment-part (part &optional prefix face)
  "Insert attachment PART as an inline image or compact actionable row.

PREFIX and FACE are used when the row belongs to folded Agent detail."
  (unless (bolp)
    (insert "\n"))
  (let* ((prefix (or prefix ""))
         (image (che-ui--attachment-inline-image part))
         (label (format "[%s] %s  %s  %s"
                        (symbol-name (che-content-part-type part))
                        (che-content-part-name part)
                        (che-content-part-mime-type part)
                        (che-ui--human-bytes
                         (che-content-part-size part))))
         (start (point)))
    (insert prefix)
    (let ((action-start (point)))
      (insert label)
      (add-text-properties
       action-start (point)
       `(face ,face
         display ,image
         keymap ,che-ui-attachment-map
         mouse-face highlight
         help-echo ,(if image
                        "RET or mouse-1 to preview this image"
                      "RET or mouse-1 to open this attachment")
         che-ui-attachment ,part
         rear-nonsticky
         (display keymap mouse-face help-echo che-ui-attachment))))
    (add-text-properties start (point) '(rear-nonsticky t))
    (insert "\n")))

(defun che-ui--insert-content-parts (parts)
  "Insert ordered message content PARTS with Markdown text and artifacts."
  (dolist (content-part parts)
    (pcase (che-content-part-type content-part)
      ('text
       (che-ui--insert-formatted-response
        (che-content-part-text content-part)))
      ((or 'image 'file)
       (che-ui--insert-attachment-part content-part)))))

(defun che-ui--insert-detail-content (label parts face content-format)
  "Insert ordered detail PARTS below LABEL using FACE and CONTENT-FORMAT."
  (insert (propertize
           (concat che-ui-detail-indent
                   (or label (che-i18n 'detail-label "Detail"))
                   "\n")
           'face face))
  (dolist (content-part parts)
    (pcase (che-content-part-type content-part)
      ('text
       (let ((text (string-trim-right
                    (che-content-part-text content-part))))
         (unless (string-empty-p text)
           (if (or (eq content-format 'mdp)
                   (equal content-format "mdp"))
               (progn
                 (insert (che-markdown-render text face))
                 (insert "\n"))
             (dolist (line (split-string text "\n"))
               (insert (propertize
                        (concat che-ui-detail-indent
                                che-ui-detail-indent line "\n")
                        'face face)))))))
      ((or 'image 'file)
       (che-ui--insert-attachment-part
        content-part (concat che-ui-detail-indent che-ui-detail-indent)
        face)))))

(defun che-ui--insert-part (part)
  "Insert transcript PART at point.

A question and an answer read as themselves.  Everything else is the
run's account of its own work, so it is indented, labeled and drawn in
the face its channel calls for -- present, but not competing with the
answer for the reader's attention."
  (let ((text (or (plist-get part :text) ""))
        (content-parts (plist-get part :content-parts)))
    (pcase (plist-get part :category)
      ('user
       (che-ui--open-block)
       (che-ui--insert-role-label 'user)
       (if content-parts
           (che-ui--insert-content-parts content-parts)
         (che-ui--insert-formatted-response text))
       (insert "\n\n"))
      ('ai-final
       (che-ui--open-block)
       (che-ui--insert-role-label 'assistant)
       (if content-parts
           (che-ui--insert-content-parts content-parts)
         (che-ui--insert-formatted-response text))
       (insert "\n\n"))
      (_
       (let ((content-format (plist-get part :content-format)))
         (if content-parts
             (che-ui--insert-detail-content
              (che-transcript-part-label part)
              content-parts
              (che-transcript-part-face part)
              content-format)
           (if (and (eq (plist-get part :work) 'tool-result)
                  (or (eq content-format 'mdp)
                      (equal content-format "mdp")))
               (che-ui--insert-mdp-detail
                (che-transcript-part-label part)
                text
                (che-transcript-part-face part))
             (che-ui--insert-detail (che-transcript-part-label part)
                                     text
                                     (che-transcript-part-face part)))))))))

(defun che-ui--prose-part-p (part)
  "Return non-nil when PART is prose rather than a labeled event.

A tool call is worth a row even when its arguments are empty; prose with
nothing left in it is not."
  (memq (plist-get part :work) '(nil message)))

(defun che-ui--display-parts (parts)
  "Return non-empty PARTS with prose trimmed for display."
  (delq nil
        (mapcar
         (lambda (part)
           (let* ((text (if (che-ui--prose-part-p part)
                           (string-trim (or (plist-get part :text) ""))
                         (plist-get part :text)))
                  (copy (plist-put (copy-sequence part) :text text))
                  (content-parts (plist-get copy :content-parts)))
             (when content-parts
               (setq copy
                     (plist-put
                      copy :content-parts
                      (che-content-parts-reconcile-text content-parts text))))
             (unless (and (che-ui--prose-part-p part)
                          (string-empty-p (or text ""))
                          (null content-parts))
               copy)))
         parts)))

(defun che-ui--message-plan (message &optional opened-groups)
  "Return the render instructions for committed MESSAGE.

The single place the transcript plan is derived, so the fold rows the
renderer draws and the groups a toggle names cannot drift apart."
  (che-transcript-plan
   (che-ui--display-parts (che-transcript-message-parts message))
   (or opened-groups che-ui--opened-fold-groups)))

(defun che-ui--insert-plan (instructions)
  "Insert INSTRUCTIONS, folding by channel."
  (dolist (instruction instructions)
    (pcase (plist-get instruction :type)
      ('fold-row (che-ui--insert-fold-row instruction))
      ('part (che-ui--insert-part (plist-get instruction :part))))))

(defun che-ui--transcript-fold-groups (messages)
  "Return the fold group keys MESSAGES are drawn with."
  (delq nil
        (mapcan (lambda (message)
                  (mapcar (lambda (instruction)
                            (and (eq (plist-get instruction :type) 'fold-row)
                                 (plist-get instruction :group)))
                          (che-ui--message-plan message nil)))
                messages)))

(defun che-ui--render-parts (parts)
  "Insert PARTS at point, folding by channel."
  (che-ui--insert-plan
   (che-transcript-plan (che-ui--display-parts parts)
                         che-ui--opened-fold-groups)))

(defun che-ui--message-ids (messages)
  "Return the durable IDs of MESSAGES in order."
  (mapcar #'che-message-id messages))

(defun che-ui--render-committed-message (message)
  "Insert committed MESSAGE with an immutable display boundary."
  (let ((start (point))
        (id (che-message-id message)))
    ;; Each committed message is frozen on its own.  A detail channel that
    ;; later continues therefore receives another fold row instead of
    ;; changing the count or properties of an older row.
    (che-ui--insert-message message)
    (when (< start (point))
      (add-text-properties
       start (point)
       (list 'che-ui-committed-message t
             'che-ui-message-id id))
      (add-text-properties (1- (point)) (point) '(rear-nonsticky t)))))

(defun che-ui--render-committed-messages (messages)
  "Insert every committed MESSAGE and record the drawn identities."
  (dolist (message messages)
    (che-ui--render-committed-message message))
  (setq che-ui--rendered-message-ids (che-ui--message-ids messages)))

(defun che-ui--message-id-prefix-p (prefix whole)
  "Return non-nil when PREFIX is an exact prefix of WHOLE."
  (and (<= (length prefix) (length whole))
       (equal prefix (cl-subseq whole 0 (length prefix)))))

(defun che-ui--record-transcript-rebuild (rendered recorded &optional condition)
  "Record that the transcript is rebuilt from RECORDED rather than RENDERED.

CONDITION names what was wrong with the drawing; the default is a record that
no longer extends what was drawn."
  (che-log "[UI] Transcript rebuilt: %d drawn ids, %d recorded ids (%s)"
            (length rendered) (length recorded)
            (or condition "non-append-record-change"))
  (when che--current-session
    (che-event-emit
     'presentation-invariant-repaired
     :session-id (che-session-id che--current-session)
     :source 'che-ui
     :payload `((projection . "transcript")
                (condition . ,(or condition "non-append-record-change"))
                (repair . "rebuilt-from-record")))))

(defun che-ui--transcript-extends-rendered-p (messages)
  "Return non-nil when MESSAGES only append to what is already drawn."
  (che-ui--message-id-prefix-p
   che-ui--rendered-message-ids (che-ui--message-ids messages)))

(defun che-ui--append-recorded-messages (&optional messages)
  "Draw the messages recorded since the last draw and leave the rest alone.

The append happens at the live boundary, which is where the unrecorded tail
begins, so no text above it is touched."
  (let* ((messages (or messages (che-session-messages che--current-session)))
         (pending (nthcdr (length che-ui--rendered-message-ids) messages)))
    (when pending
      (let ((inhibit-read-only t))
        (che-ui--rewriting-region che-ui--live-start che-ui--messages-end
          (goto-char che-ui--live-start)
          (delete-region che-ui--live-start che-ui--messages-end)
          (dolist (message pending)
            (che-ui--render-committed-message message))
          (set-marker che-ui--live-start (point))
          (set-marker che-ui--messages-end (point))))
      (setq che-ui--last-render nil))
    (setq che-ui--rendered-message-ids (che-ui--message-ids messages))
    (che-ui--render-live-region)
    pending))

(defun che-ui--insert-live-trailers ()
  "Insert the notes that belong to the turn rather than to any one part.

The live narrative line belongs to the request that is open, not to the run: at
send, the reader has to see the waiting line before any request work has been
done.  It is drawn only while a request is open, so a coalesced paint landing
after the turn settled cannot bring a stale line back.  The turn's own notes
(tools used, the step limit) belong to the finished turn and stay."
  (when-let ((line (and che-ui--current-request-id
                        (che-ui--live-narrative-line
                         (plist-get che-ui--live-trailers :detail)))))
    (insert (propertize (concat che-ui-detail-indent line "\n")
                        'face 'che-transcript-fold-row)))
  (when-let ((summary (plist-get che-ui--live-trailers :tool-summary)))
    (insert (propertize (concat che-ui-detail-indent
                                (che-i18n 'tools-used "Tools used: %s" summary)
                                "\n")
                        'face 'che-transcript-system)))
  (when-let ((failure (plist-get che-ui--live-trailers
                                 :permission-failure)))
    (insert
     (propertize
      (concat che-ui-detail-indent
              (che-i18n
               'permission-blocked
               "Permission blocked %s: %s"
               (or (plist-get failure :tool) "tool")
               (or (plist-get failure :result-summary) "permission denied"))
              "\n")
      'face 'error)))
  (when (plist-get che-ui--live-trailers :limit-reached)
    (insert (propertize
             (concat che-ui-detail-indent
                     (che-i18n 'tool-loop-stopped
                                "Tool loop stopped after reaching the safety limit.")
                     "\n")
             'face 'che-transcript-system))))

(defun che-ui--permission-error-p (event)
  "Return non-nil when tool error EVENT says an operation lacked permission."
  (and (eq (plist-get event :type) 'tool-error)
       (or (memq (plist-get event :error-type)
                 '(permission permission-block access-denied))
           (string-match-p
            (concat "\\(?:access denied\\|permission\\|not writable"
                    "\\|outside .*\\(?:boundary\\|root\\|workspace\\)"
                    "\\|write .*\\(?:blocked\\|denied\\)"
                    "\\|read .*\\(?:blocked\\|denied\\)\\)")
            (downcase (or (plist-get event :result-summary) ""))))))

(defun che-ui--latest-permission-failure (tool-events)
  "Return the latest permission failure from TOOL-EVENTS, or nil."
  (seq-find #'che-ui--permission-error-p (reverse tool-events)))

(defcustom che-ui-live-reasoning-lines 6
  "How many trailing lines of live reasoning to show while it arrives.

The whole of it goes on the record and can be unfolded there.  Only the
tail is shown live, because a reasoning model emits tens of kilobytes and
pasting all of it into the buffer on every chunk is both unreadable and
quadratic."
  :type 'integer
  :group 'chat)

(defun che-ui--insert-live-reasoning ()
  "Draw the reasoning for the in-flight turn, if any.

Expanded while it is the newest thing happening, and reduced to a single
summary line once answer text starts arriving -- which is folding rule 2
of specs/004 applied to the tail, where there is only ever one reasoning
segment in flight."
  (let ((reasoning (or che-ui--live-reasoning-content ""))
        (answering (> (length (or che-ui--live-response-content "")) 0)))
    (unless (string-empty-p reasoning)
      (let ((label (che-i18n 'part-thinking "Thinking")))
        (if answering
            (insert (propertize
                     (format "%s%s (%d chars)\n"
                             che-ui-detail-indent label (length reasoning))
                     'face 'che-transcript-fold-row))
          (let ((shown (che-ui--last-lines
                        reasoning che-ui-live-reasoning-lines)))
            (insert (propertize (format "%s%s\n" che-ui-detail-indent label)
                                'face 'che-transcript-fold-row))
            (dolist (line shown)
              (insert (propertize (concat che-ui-detail-indent line "\n")
                                  'face 'che-transcript-thinking)))
            (insert "\n")))))))

(defun che-ui--last-lines (text count)
  "Return at most the last COUNT lines of TEXT without splitting all of it."
  (let ((start (length text))
        (remaining (max 0 count)))
    (while (and (> start 0) (> remaining 0))
      (setq start
            (or (cl-position ?\n text :from-end t :end (max 0 (1- start)))
                -1))
      (setq remaining (1- remaining)))
    (split-string (substring text (1+ start)) "\n")))

(defmacro che-ui--rewriting-region (start end &rest body)
  "Run BODY, which deletes the region from START to END and rewrites it.

Point outside the rewritten region follows its ordinary marker.  Point
inside keeps its offset from START, clamped to the new region length.  A
live redraw may replace the text under point, but that does not grant the
renderer permission to move the reader to the end of the reply."
  (declare (indent 2))
  (let ((start-value (make-symbol "start-value"))
        (end-value (make-symbol "end-value"))
        (start-position (make-symbol "start-position"))
        (end-position (make-symbol "end-position"))
        (at-end (make-symbol "at-end"))
        (offset (make-symbol "offset")))
    `(let* ((,start-value ,start)
            (,end-value ,end)
            (,start-position (if (markerp ,start-value)
                                 (marker-position ,start-value)
                               ,start-value))
            (,end-position (if (markerp ,end-value)
                               (marker-position ,end-value)
                             ,end-value))
            (,at-end (= (point) ,end-position))
            (,offset (and (>= (point) ,start-position)
                          (< (point) ,end-position)
                          (- (point) ,start-position))))
       (save-excursion ,@body)
       (when (or ,at-end ,offset)
         (let ((new-start (if (markerp ,start-value)
                              (marker-position ,start-value)
                            ,start-position))
               (new-end (if (markerp ,end-value)
                            (marker-position ,end-value)
                          ,end-position)))
           (goto-char
            (if ,at-end
                new-end
              (+ new-start
                 (min ,offset (max 0 (- new-end new-start)))))))))))

(defun che-ui--insert-pending-model-switch ()
  "Insert the current pending model switch as a transient bottom row."
  (when-let* ((pending (and che--current-session
                            (che-model-selection-pending
                             che--current-session)))
              (provider (alist-get 'provider pending))
              (model (alist-get 'model pending)))
    (insert
     (propertize
      (format "  Pending model switch: %s/%s\n" provider model)
      'face 'shadow
      'che-ui-transient-model-switch (alist-get 'id pending)))))

(defun che-ui--insert-pending-incorporations ()
  "Draw immutable sent Inputs below live output until incorporation."
  (dolist (message che-ui--pending-incorporations)
    (let* ((metadata (che-message-metadata message))
           (point (plist-get metadata :incorporation-point))
           (label (pcase (plist-get point :kind)
                    ('next-step "Pending incorporation at next Step")
                    ('successor-run "Pending incorporation in Successor Run")
                    (_ "Pending incorporation"))))
      (insert (propertize (concat "  " label "\n")
                          'face 'shadow
                          'che-ui-pending-incorporation
                          (che-message-id message)))
      (insert (propertize (concat "  " (or (che-message-content message) "")
                                  "\n\n")
                          'face 'che-ui-role-user
                          'che-ui-pending-incorporation
                          (che-message-id message))))))

(defvar-local che-ui--live-redraw-pending nil
  "Non-nil when a live redraw was deferred for a reader who is selecting.

Streaming rewrites the live tail, and a rewrite under an active selection
destroys it: the reader who is about to copy an answer watches the text change
under their cursor instead.  The selection is the one thing streaming must not
fight, so the redraw waits for it and the text stays put for as long as the
reader needs it.")

(defun che-ui--reader-selecting-live-p ()
  "Return non-nil when an active selection reaches into the live tail."
  (and (region-active-p)
       (markerp che-ui--live-start)
       (marker-position che-ui--live-start)
       (>= (max (point) (mark t)) (marker-position che-ui--live-start))))

(defun che-ui--flush-deferred-live-redraw ()
  "Apply the live redraw that was deferred while the reader was selecting."
  (when che-ui--live-redraw-pending
    (setq che-ui--live-redraw-pending nil)
    (che-ui--render-live-region)))

(defun che-ui--render-live-region ()
  "Redraw the in-flight tail of the current turn.

Called for every stream chunk, so it touches only the tail; the committed
history above `che-ui--live-start' is left alone.

Within the tail it appends rather than rewrites when it can, because a
reply arrives in many small chunks and reinserting all of it each time
makes a long answer quadratic to display.  The append has to resume at a
closed fence: cutting mid-block leaves a half-arrived code block drawn as
prose, and the fence that would have closed it is never reconsidered."
  (when (and che-ui--live-start che-ui--messages-end)
    (if (che-ui--reader-selecting-live-p)
        ;; Nothing is drawn while a selection covers the tail; the flush hook
        ;; applies the whole backlog in one go when the reader lets go.
        (setq che-ui--live-redraw-pending t)
      (setq che-ui--live-redraw-pending nil)
      (let* ((inhibit-read-only t)
           (content (string-trim-right (or che-ui--live-response-content "")))
           (reasoning (or che-ui--live-reasoning-content ""))
           (last che-ui--last-render)
           (previous (and last (plist-get last :content)))
           (body (and last (plist-get last :body-start)))
           ;; Reasoning is drawn above the body, so appending is only safe
           ;; while it has not changed.
           (append-p (and previous body
                          (not (string-empty-p content))
                          (equal reasoning (plist-get last :reasoning))
                          (= (plist-get last :live-start)
                             (marker-position che-ui--live-start))
                          (string-prefix-p previous content)))
           (cut (and append-p (or (plist-get last :stable-prefix) 0))))
      (che-ui--performance-record-tail
       append-p
       (if append-p
           (max 0 (- (length content) cut))
         (length content)))
      (che-ui--rewriting-region che-ui--live-start che-ui--messages-end
        (if append-p
            (progn
              (goto-char (+ body cut))
              (delete-region (point) che-ui--messages-end)
              ;; The unfinished tail rather than the delta.  Appending only
              ;; what was new was cheaper, but it meant the block had
              ;; already been drawn as prose by the time the rest of it
              ;; arrived, so a table never got its columns and a list item
              ;; never got its bullet.  The tail is bounded by where the
              ;; last finished block ended, and degrades when even that is
              ;; long.
              (insert (che-markdown-render-tail (substring content cut)))
              (insert "\n\n"))
          (goto-char che-ui--live-start)
          (delete-region che-ui--live-start che-ui--messages-end)
          (setq body nil)
          (che-ui--insert-live-reasoning)
          (unless (string-empty-p content)
            (che-ui--insert-role-label 'assistant-live)
            (setq body (point))
            (che-ui--insert-formatted-response content)
            (insert "\n\n")))
        (che-ui--insert-live-trailers)
        (che-ui--insert-pending-incorporations)
        (che-ui--insert-pending-model-switch)
        (set-marker che-ui--messages-end (point)))
      (setq che-ui--last-render
            (and body
                 (let* ((known-stable (or cut 0))
                        (new-stable
                         (+ known-stable
                            (che-ui--fence-safe-prefix-length
                             (substring content known-stable)))))
                   (list :content content
                         :reasoning reasoning
                         :body-start body
                         :stable-prefix new-stable
                         :live-start (marker-position che-ui--live-start)))))
        (che-ui--repair-presentation-invariants)))))

(defun che-ui--redraw-conversation (&optional explicit)
  "Redraw the conversation from the session record.

The record is the only source: nothing the display has drawn before is
consulted, so a message appended, a fold toggled and a session reopened all
produce the same screen.  An automatic redraw appends what was recorded since
the last draw and leaves everything already drawn alone, which is what keeps a
reader's position and stops a long conversation paying its own length again
for every recorded step.  EXPLICIT (a fold, a rebuild, a reopened session)
reconstructs the transcript, and so does a record that no longer extends what
was drawn: showing text the session no longer holds would be worse.

Every redraw captures where each window was parked before it touches the
buffer and puts it back afterwards, so no caller has to remember to; a window
that was riding the bottom follows the new output and a window a reader
scrolled somewhere else keeps that line."
  (let ((started-at (and che-ui--performance (float-time)))
        (redrawn nil)
        (window-state nil))
    (when (and che--current-session
               che-ui--conversation-start
               che-ui--messages-end)
      (setq window-state (che-ui--capture-live-window-state (current-buffer)))
      (setq redrawn t)
      (let* ((messages (che-session-messages che--current-session))
             (append-p (and (not explicit)
                            (che-ui--transcript-extends-rendered-p messages))))
        (if append-p
            (che-ui--append-recorded-messages messages)
          (unless explicit
            (che-ui--record-transcript-rebuild
             che-ui--rendered-message-ids (che-ui--message-ids messages)))
          (let ((inhibit-read-only t))
            (che-ui--rewriting-region che-ui--conversation-start
                che-ui--messages-end
              (goto-char che-ui--conversation-start)
              (delete-region che-ui--conversation-start che-ui--messages-end)
              (che-ui--render-committed-messages messages)
              (setq che-ui--live-start (copy-marker (point) nil))
              (set-marker che-ui--messages-end (point))))
          (setq che-ui--last-render nil)
          (che-ui--render-live-region))))
    (when redrawn
      (che-ui--follow-live-output (current-buffer) window-state)
      (when started-at
        (che-ui--performance-record-redraw
         (* 1000 (- (float-time) started-at)) explicit)))))

(defun che-ui-toggle-fold ()
  "Expand or fold the group at point."
  (interactive)
  (let ((group (or (get-text-property (point) 'che-ui-fold-group)
                   (and (> (point) (point-min))
                        (get-text-property (1- (point)) 'che-ui-fold-group)))))
    (unless group
      (user-error "No folded section here"))
    (setq che-ui--opened-fold-groups
          (if (member group che-ui--opened-fold-groups)
              (delete group che-ui--opened-fold-groups)
            (cons group che-ui--opened-fold-groups)))
    ;; The redraw puts point and the window back where the reader had them,
    ;; so a fold does not move the transcript under the row being folded.
    (che-ui--redraw-conversation t)))

(defun che-ui-toggle-all-folds ()
  "Expand every folded group, or fold them all when all are open."
  (interactive)
  (let ((groups
         (che-ui--transcript-fold-groups
          (che-session-messages che--current-session))))
    (setq che-ui--opened-fold-groups
          (if (cl-every (lambda (group)
                          (member group che-ui--opened-fold-groups))
                        groups)
              nil
            groups))
    (che-ui--redraw-conversation t)
    (message "%s" (if che-ui--opened-fold-groups
                      (che-i18n 'detail-shown "Showing all detail")
                    (che-i18n 'detail-folded "Detail folded")))))

(defface che-ui-claimed-prompt
  '((t :inherit warning))
  "Face for the input prompt while a command other than the baseline holds it."
  :group 'che-ui)

(defconst che-ui--input-prompt-properties
  '(che-ui-prompt t read-only t front-sticky (read-only) rear-nonsticky t)
  "Properties every drawn prompt carries.

Read-only because the prompt sits inside the region the reader types in,
where an unprotected one is a single backspace from being gone -- which
is what every shell in Emacs concluded too.  Front-sticky so nothing can
be typed into it from the left, rear-nonsticky so what is typed after it
inherits neither the protection nor the face.

Tagged with `che-ui-prompt' so it can be found again by what it is.
Measuring back from the input marker instead would fail in the one case
that matters: a prompt that has already been partly eaten.")

(defface che-ui-prompt-model
  '((t :inherit shadow))
  "Face for the model name in the input prompt.

Quiet, because it is context rather than a warning; the coloured glyph
beside it is what the eye lands on."
  :group 'che-ui)

(defcustom che-ui-prompt-model-width 24
  "Width the model name in the prompt is truncated to.

A provider's model names run long enough to push the cursor across the
window -- `grok-4-fast-non-reasoning' is twenty-five columns on its own.
Measured in columns rather than characters, so a name with CJK in it is
not counted at half its width."
  :type 'integer
  :group 'che-ui)

(defvar che-ui-prompt-model-map
  (let ((map (make-sparse-keymap)))
    (define-key map [mouse-1] #'che-ui-switch-model)
    map)
  "Keymap on the model segment of the prompt.

Carries the mouse binding only.  Everything else falls through to the
buffer, because point can be moved onto the prompt and a keymap there
that swallowed ordinary keys would be a trap.")

(defvar che-ui-work-shelf-prompt-map
  (let ((map (make-sparse-keymap)))
    (define-key map [mouse-1] #'che-ui-toggle-work-shelf)
    map)
  "Mouse-only keymap on the input work-shelf disclosure glyph.")

(defvar che-ui-work-shelf-section-map
  (let ((map (make-sparse-keymap)))
    (define-key map [mouse-1] #'che-ui-toggle-work-shelf-section)
    map)
  "Mouse-only keymap on an input work-shelf section glyph.")

(defvar che-ui-work-shelf-run-stop-map
  (let ((map (make-sparse-keymap)))
    (define-key map [mouse-1] #'che-ui-stop-run-from-shelf)
    map)
  "Mouse-only keymap on the Run section force-stop action.")

(defun che-ui--prompt-segment (text &rest properties)
  "Return TEXT as a prompt segment carrying PROPERTIES.

Every segment carries the prompt's own properties as well, so the whole
prompt is one protected, findable run however many pieces it is built
from."
  (apply #'propertize text
         (append properties che-ui--input-prompt-properties)))

(defun che-ui--prompt-mark (glyph face &optional image)
  "Return GLYPH and a space as a prompt segment in FACE, or \"\" if unusable.

An undisplayable glyph is dropped rather than drawn: a hollow box carries
nothing, takes a column anyway, and reads as a broken program.

FACE may be nil, and then none is set rather than `default' being set:
the two are not the same, and the second would stop a provider without a
known brand colour from inheriting the text around it.

IMAGE, when given, is shown over GLYPH rather than instead of it: the
glyph stays the text in the buffer and only its pixels change.  That is
what keeps this safe to put in the prompt.  The prompt's width is
measured, its start and end are computed, and the input area begins after
it; an image inserted as its own character would change all three, while
an image displayed over one changes none of them.  It also means a
terminal frame, a build without librsvg, and a yank of the prompt line
each get the glyph, without a second code path written to give it to
them.

The image covers the glyph and the trailing space is a segment of its
own, because one `display' property spanning a run draws one image for
the whole run -- put on both, it would replace the space as well and set
the badge directly against the model name."
  (if (che-mark-displayable-p glyph)
      (concat
       (apply #'che-ui--prompt-segment
              glyph
              (append (when face (list 'face face))
                      (when image (list 'display image))))
       (apply #'che-ui--prompt-segment
              " "
              (when face (list 'face face))))
    ""))

(defun che-ui--prompt-model-segment ()
  "Return the segment naming the model prepared for the next input.

The model named is the one the request will actually carry, not the
provider symbol and not its display name: a prompt that names something
other than what is about to be used stops preventing mistakes and starts
causing them.

Clickable only when there is more than one provider to choose from.  A
`mouse-face' over a menu of one promises a choice that does not exist."
  (let* ((target (and che--current-session
                      (che-model-selection-prepared che--current-session)))
         (provider (and target (che-model-target-provider target)))
         (vendor (and provider (che-llm-provider-vendor provider)))
         (mark-provider (or vendor provider))
         (config (and provider (che-llm-get-provider-config provider)))
         (display-name (plist-get config :name))
         (model (or (and target (che-model-target-model target))
                    (and provider (symbol-name provider))
                    ""))
         (dirty (and che--current-session
                     (che-model-selection-dirty-p che--current-session)))
         (mark (che-mark-for-provider mark-provider display-name))
         (switchable (> (che-ui--model-choice-count) 1))
         (shown (truncate-string-to-width
                 (concat model (if dirty " (*)" ""))
                 che-ui-prompt-model-width nil nil "\u2026"))
         (help (if switchable
                   (if dirty
                       (format "%s -- prepared; mouse-1 to change" model)
                     (che-i18n 'prompt-model-switch
                                "%s -- mouse-1 to switch model" model))
                 model)))
    (concat
     (che-ui--prompt-mark
      (car mark) (cdr mark)
      (che-mark-provider-image mark-provider (car mark) (cdr mark)))
     (apply #'che-ui--prompt-segment
            shown
            'face 'che-ui-prompt-model
            'help-echo help
            (when switchable
              (list 'keymap che-ui-prompt-model-map
                    'mouse-face 'highlight))))))

(defun che-ui--work-shelf-prompt-segment ()
  "Return the stable outer disclosure control for the input work shelf."
  (concat
   (che-ui--prompt-segment
    (if che-ui--work-shelf-open "▴" "▸")
    'face 'shadow
    'keymap che-ui-work-shelf-prompt-map
    'mouse-face 'highlight
    'help-echo (if che-ui--work-shelf-open
                   "mouse-1 to close the work shelf"
                 "mouse-1 to open the work shelf")
    'rear-nonsticky '(keymap mouse-face help-echo))
   (che-ui--prompt-segment " ")))

(defun che-ui--input-prompt ()
  "Return the text that opens the input area.

Says what pressing RET will do.  The status line says it too, but it is
at the top of a buffer that scrolls and the cursor is down here: a shell
that looks like a chat box is how a question ends up being run as a
command, and a window that looks like one provider is how a question ends
up at another.

A claimed line names the command; an unclaimed one names the provider and
model, because that is what it will reach.  Neither shows the other: the
model is not what a shell line is about, and the baseline command has
never been announced by name."
  (let* ((claimed (che-ui-default-command-claimed-p))
         (command (che-ui-default-command))
         (repl (and (equal command "repl")
                    che--current-session
                    (che-repl-for-che-session che--current-session))))
    (concat
     (che-ui--work-shelf-prompt-segment)
     (che-ui--pending-attachments-prompt)
     (if (not claimed)
         (concat (che-ui--prompt-model-segment)
                 (che-ui--prompt-send-mode-segment)
                 (che-ui--prompt-segment "> "))
       (let ((mark (che-mark-for-mode command)))
         (concat
          (che-ui--prompt-mark (car mark) (cdr mark))
          (che-ui--prompt-segment
           (if repl
               (format "repl:%s#%d> "
                       (che-repl-session-adapter-id repl)
                       (che-repl-session-generation repl))
             (format "%s%s> "
                     (che-ui--display-command-name command)
                     (che-ui--prompt-send-mode-text)))
           'face 'che-ui-claimed-prompt)))))))

(defun che-ui--prompt-send-mode-text ()
  "Return how the chosen send mode reads in the prompt, or \"\".

Shown only when it is not the default, and only when something is
waiting.  A mode that is in force silently is a mode that cannot explain
why the same keystroke was incorporated this time and queued last time; a mode
shown always is clutter on a line most people never change."
  (let ((mode (che-ui-send-mode))
        (waiting (length che-ui--queued-sends)))
    (cond
     ((> waiting 0) (format " %s:%d" (che-ui--send-mode-name mode) waiting))
     ((eq mode che-send-default-mode) "")
     (t (format " %s" (che-ui--send-mode-name mode))))))

(defun che-ui--prompt-send-mode-segment ()
  "Return the send mode as a prompt segment, or \"\" when there is none."
  (let ((text (che-ui--prompt-send-mode-text)))
    (if (string-empty-p text)
        ""
      (che-ui--prompt-segment text 'face 'che-ui-prompt-model))))

(defun che-ui--input-prompt-bounds ()
  "Return the extent of the drawn prompt as a cons, or nil when none is drawn."
  (let ((end (and (markerp che-ui--input-overlay)
                  (marker-position che-ui--input-overlay))))
    (when (and end
               (> end (point-min))
               (get-text-property (1- end) 'che-ui-prompt))
      (cons (or (previous-single-property-change end 'che-ui-prompt)
                (point-min))
            end))))

(defun che-ui--input-prompt-bounds-after-messages ()
  "Return prompt bounds in the presentation tail, independent of its marker."
  (when-let* ((start-boundary
               (and (markerp che-ui--messages-end)
                    (marker-position che-ui--messages-end)))
              (start
               (text-property-any start-boundary (point-max)
                                  'che-ui-prompt t)))
    (cons start
          (or (next-single-property-change start 'che-ui-prompt nil
                                           (point-max))
              (point-max)))))

(defun che-ui--record-prompt-reconstruction (&optional condition)
  "Record that this buffer reconstructed its missing input prompt.

The event intentionally contains no prompt or draft text.  Its purpose is
to make a presentation invariant failure diagnosable from the owning
session without turning user input into diagnostic payload."
  (when che--current-session
    (che-event-emit
     'presentation-invariant-repaired
     :session-id (che-session-id che--current-session)
     :source 'che-ui
     :payload `((projection . "input-prompt")
                (condition . ,(or condition "missing"))
                (repair . "reconstructed")))))

(defun che-ui--input-topology-valid-p ()
  "Return non-nil when the input projection follows the message and shelf regions."
  (let ((conversation (and (markerp che-ui--conversation-start)
                           (marker-position che-ui--conversation-start)))
        (live (and (markerp che-ui--live-start)
                   (marker-position che-ui--live-start)))
        (messages (and (markerp che-ui--messages-end)
                       (marker-position che-ui--messages-end)))
        (shelf-start (and (markerp che-ui--work-shelf-start)
                          (marker-position che-ui--work-shelf-start)))
        (shelf-end (and (markerp che-ui--work-shelf-end)
                        (marker-position che-ui--work-shelf-end)))
        (input (and (markerp che-ui--input-overlay)
                    (marker-position che-ui--input-overlay))))
    (and conversation live messages shelf-start shelf-end input
         (<= (point-min) conversation live messages
             shelf-start shelf-end input (point-max)))))

(defun che-ui--repair-input-topology ()
  "Rebuild a misplaced input scaffold after the durable message boundary.

A stale input marker must never be trusted: reading from it to `point-max'
would submit the rendered transcript as user input.  Prompt text at the stale
marker is presentation-only and can be discarded; the durable conversation
and any real reading position are retained."
  (unless (che-ui--input-topology-valid-p)
    (unless (and (markerp che-ui--messages-end)
                 (marker-position che-ui--messages-end))
      (user-error "Chat input projection has no message boundary"))
    (let* ((inhibit-read-only t)
           (bounds (che-ui--input-prompt-bounds))
           (point-anchor (copy-marker (point) t))
           (window-anchors
            (che-ui--window-start-anchors
             (and bounds (car bounds)) (and bounds (cdr bounds)))))
      (unwind-protect
          (progn
            (when bounds
              (delete-region (car bounds) (cdr bounds)))
            (if-let* ((existing
                       (che-ui--input-prompt-bounds-after-messages)))
                ;; The projection still exists and only its marker drifted.
                ;; Reuse it instead of duplicating the whole input scaffold.
                (setq che-ui--input-overlay
                      (copy-marker (cdr existing) nil))
              (let ((message-end (marker-position che-ui--messages-end)))
                (setq che-ui--work-shelf-start (copy-marker message-end nil))
                (setq che-ui--work-shelf-end (copy-marker message-end t))
                (goto-char message-end)
                (che-ui--render-work-shelf)
                (set-marker-insertion-type che-ui--work-shelf-start nil)
                (set-marker-insertion-type che-ui--work-shelf-end nil)
                (goto-char che-ui--work-shelf-end)
                (insert (propertize "───\n" 'face 'shadow))
                (insert (che-ui--input-prompt))
                (setq che-ui--input-overlay (point-marker))
                (set-marker-insertion-type che-ui--work-shelf-start t)
                (set-marker-insertion-type che-ui--work-shelf-end t)))
            (che-ui--record-prompt-reconstruction "misplaced"))
        (when (marker-position point-anchor)
          (goto-char point-anchor))
        (set-marker point-anchor nil)
        (che-ui--restore-window-start-anchors window-anchors)))))

(defun che-ui--render-input-prompt ()
  "Draw the input prompt, keeping the input marker just after it.

Returns without touching the buffer when the prompt already on screen is
the one wanted, which is what makes this cheap enough to call on every
send.  Calling it there is the point: the prompt is ordinary buffer text
and nothing else on the send path draws it, so a prompt that got eaten
used to stay eaten for the life of the buffer.  Now it costs one RET.

Draws at the marker when no prompt is found rather than declining to, so
the case where the whole prompt is gone recovers as well as the case
where some of it is.  Returns without drawing when no UI projection has
been initialized, as in noninteractive session and command callers."
  (when (and (markerp che-ui--messages-end)
             (marker-position che-ui--messages-end))
    (che-ui--repair-input-topology)
    (when (and (markerp che-ui--input-overlay)
               (marker-position che-ui--input-overlay))
    (let* ((wanted (che-ui--input-prompt))
           (bounds (che-ui--input-prompt-bounds))
           (drawn (and bounds (buffer-substring (car bounds) (cdr bounds)))))
      (unless (equal-including-properties drawn wanted)
        (let* ((inhibit-read-only t)
               (missing (null bounds))
               (start (or (car bounds)
                          (marker-position che-ui--input-overlay)))
               ;; How far into the input point sat, or nil when it sat
               ;; above the input and is none of this function's business.
               ;;
               ;; `save-excursion' cannot answer this.  It restores point
               ;; through a marker, and a marker at the start of a region
               ;; that is deleted and rewritten comes back on the far side
               ;; of the new text -- so the cursor landed in front of the
               ;; prompt every time a command claimed or released plain
               ;; input, and what was typed next went in front of it too.
               (offset (and (che-ui--point-in-input-p)
                            (- (point)
                               (marker-position che-ui--input-overlay))))
               ;; Reconstructing text below a manually positioned window
               ;; should not make redisplay choose a new start.  Keep one
               ;; semantic anchor per live view and release it immediately.
               (window-anchors
                (che-ui--window-start-anchors
                 (and bounds (car bounds)) (and bounds (cdr bounds)))))
          (unwind-protect
              (progn
                (save-excursion
                  (when bounds
                    (delete-region (car bounds) (cdr bounds)))
                  (goto-char start)
                  (insert wanted)
                  (set-marker che-ui--input-overlay (point)))
                (when offset
                  (goto-char (+ (marker-position che-ui--input-overlay)
                                offset)))
                (when missing
                  (che-ui--record-prompt-reconstruction)))
            (che-ui--restore-window-start-anchors window-anchors)))))))  ;; Drawing the prompt deletes and reinserts the very text the hint overlay is
  ;; anchored to, and this runs on every send and on redraws -- so a hint that
  ;; was on screen is gone and the refresh hook will not repaint it.
  (che-input-hint-restore-if-lost))


(defun che-ui--window-start-anchors (&optional replaced-start replaced-end)
  "Return each window's reading position, captured before a redraw.

A window start inside REPLACED-START..REPLACED-END is marked as riding the
tail rather than remembered as a position.  That text is about to be replaced,
so a marker that named it collapses onto the range's start; restoring it
parked the window on the boundary, and when the boundary is the input area the
prompt becomes the first line of the window with the rest of the window past
the end of the buffer.  A window riding the tail needs no restoration: what it
was showing is still the end of the buffer, and redisplay keeps it there."
  (mapcar
   (lambda (window)
     (let ((start (window-start window)))
       (list :window window
             :start (copy-marker start nil)
             :tail (and replaced-start replaced-end
                        (>= start replaced-start)
                        (< start replaced-end)))))
   (get-buffer-window-list (current-buffer) nil t)))

(defun che-ui--restore-window-start-anchors (anchors)
  "Restore ANCHORS, leaving windows that were riding the tail alone."
  (dolist (anchor anchors)
    (let ((window (plist-get anchor :window))
          (start (plist-get anchor :start)))
      (when (window-live-p window)
        (unless (plist-get anchor :tail)
          (when (marker-position start)
            (set-window-start window start t))))
      (set-marker start nil))))

(defun che-ui--transcript-drawn-p ()
  "Return non-nil when the buffer still shows what the session records.

An append-only draw has no reason to redraw what it believes is already on
screen, so a conversation region that lost its text stays lost: the reader is
left looking at the input prompt at the top of the page and a blank page under
it until the buffer is reopened."
  (or (null che--current-session)
      (null (che-session-messages che--current-session))
      (null che-ui--rendered-message-ids)
      (let ((start (and (markerp che-ui--conversation-start)
                        (marker-position che-ui--conversation-start)))
            (end (and (markerp che-ui--messages-end)
                      (marker-position che-ui--messages-end))))
        (and start end (< start end)))))

(defun che-ui--repair-presentation-invariants ()
  ;; Redraw work rewrites the text the hint overlay is anchored to, and a hint
  ;; that a reader never sees again is the same as one that was never drawn.
  (che-input-hint-restore-if-lost)
  "Restore durable display properties after a live or full redraw.

The input prompt and role colours are presentation state, not session
data.  A completion UI, a third-party display pass or an interrupted
rewrite may remove that state without removing the underlying input and
messages.  Repair it from semantic markers after every response redraw so
the buffer never stays half-usable until it is reopened.

The drawn transcript is checked the same way, because an empty conversation
region while the record holds messages is the same failure seen from the other
side: the record is the truth, and a screen that disagrees with it is rebuilt
from it rather than left blank."
  (let ((inhibit-read-only t))
    (unless (che-ui--transcript-drawn-p)
      (che-ui--record-transcript-rebuild
       che-ui--rendered-message-ids
       (and che--current-session
            (che-ui--message-ids (che-session-messages che--current-session)))
       "empty-drawn-region")
      (che-ui--redraw-conversation t))
    (che-ui--render-input-prompt)))

(defun che-ui--setup-input-area ()
  "Setup the input area at bottom of buffer."
  (goto-char (point-max))
  (setq che-ui--work-shelf-start (copy-marker (point) nil))
  (setq che-ui--work-shelf-end (copy-marker (point) t))
  (che-ui--render-work-shelf)
  ;; `che-ui--render-work-shelf' restores its normal live-tail semantics;
  ;; initialization still has to insert the divider and prompt at this point.
  (set-marker-insertion-type che-ui--work-shelf-start nil)
  (set-marker-insertion-type che-ui--work-shelf-end nil)
  (insert (propertize "───\n" 'face 'shadow))
  (insert (che-ui--input-prompt))
  (setq che-ui--input-overlay (point-marker))
  ;; Only future live output shares the shelf boundary.  Both ends must
  ;; advance together while the shelf is collapsed or its region reverses.
  (set-marker-insertion-type che-ui--work-shelf-start t)
  (set-marker-insertion-type che-ui--work-shelf-end t))

(defun che-ui--work-shelf-section-expanded-p (section-id)
  "Return non-nil when SECTION-ID is expanded in this buffer."
  (and (hash-table-p che-ui--work-shelf-expanded-sections)
       (gethash section-id che-ui--work-shelf-expanded-sections)))

(defun che-ui--insert-work-shelf-section (section)
  "Insert one work-shelf SECTION at point."
  (let* ((section-id (che-work-shelf-section-id section))
         (expanded (che-ui--work-shelf-section-expanded-p section-id))
         (section-start (point))
         (glyph-start section-start))
    (insert (if expanded "▾" "▸"))
    (add-text-properties
     glyph-start (point)
     `(face shadow
       keymap ,che-ui-work-shelf-section-map
       mouse-face highlight
       help-echo ,(if expanded
                      "mouse-1 to collapse this section"
                    "mouse-1 to expand this section")
       che-work-shelf-section ,section-id
       rear-nonsticky
       (keymap mouse-face help-echo che-work-shelf-section)))
    (insert " " (che-work-shelf-section-summary section))
    (when (eq section-id 'run)
      (let* ((projection (che-work-shelf-section-projection section))
             (enabled (and (plist-get projection :stop-enabled)
                           (plist-get projection :live-runtime)))
             (label (cond
                     ((not (plist-get projection :live-runtime))
                      "  ■ Unattached")
                     ((not (plist-get projection :stop-enabled))
                      "  ■ Stopping")
                     (t "  ■ Stop")))
             (start (point)))
        (insert label)
        (add-text-properties
         start (point)
         `(face ,(if enabled 'error 'shadow)
           mouse-face ,(and enabled 'highlight)
           help-echo ,(if enabled
                          "mouse-1 to force-stop this Agent run"
                        "Force stop is unavailable")
           keymap ,(and enabled che-ui-work-shelf-run-stop-map)
           che-work-shelf-run-stop ,enabled
           rear-nonsticky
           (keymap mouse-face help-echo che-work-shelf-run-stop)))))
    (insert "\n")
    (when expanded
      (dolist (line (che-work-shelf-section-detail-lines section))
        (insert "  " line "\n")))
    (add-text-properties
     section-start (point)
     `(che-work-shelf-section-owner ,section-id))
    (add-text-properties
     (1- (point)) (point)
     '(rear-nonsticky (che-work-shelf-section-owner)))))

(defun che-ui--work-shelf-section-region (section-id)
  "Return the rendered region owned by SECTION-ID, or nil."
  (let ((start
         (text-property-any
          che-ui--work-shelf-start che-ui--work-shelf-end
          'che-work-shelf-section-owner section-id)))
    (when start
      (cons start
            (or (next-single-property-change
                 start 'che-work-shelf-section-owner nil
                 che-ui--work-shelf-end)
                che-ui--work-shelf-end)))))

(defun che-ui--call-preserving-work-shelf-anchors (function)
  "Call FUNCTION while preserving point and visible window starts."
  (let ((point-anchor (copy-marker (point) t))
        (window-anchors
         (che-ui--window-start-anchors
          (and (markerp che-ui--work-shelf-start)
               (marker-position che-ui--work-shelf-start))
          (and (markerp che-ui--work-shelf-end)
               (marker-position che-ui--work-shelf-end)))))
    (unwind-protect
        (funcall function)
      (when (marker-position point-anchor)
        (goto-char point-anchor))
      (set-marker point-anchor nil)
      (che-ui--restore-window-start-anchors window-anchors))))

(defun che-ui--render-work-shelf ()
  "Render the bounded work shelf without moving point or visible windows."
  (when (and (markerp che-ui--work-shelf-start)
             (markerp che-ui--work-shelf-end)
             (marker-position che-ui--work-shelf-start)
             (marker-position che-ui--work-shelf-end))
    (let* ((sections
            (and che-ui--work-shelf-open
                 che--current-session
                 (che-work-shelf-project che--current-session))))
      (che-ui--call-preserving-work-shelf-anchors
       (lambda ()
         (let ((inhibit-read-only t)
               (inhibit-modification-hooks t))
           ;; During shelf insertion the start must stay before its own text;
           ;; between renders it advances across live transcript insertion.
           (set-marker-insertion-type che-ui--work-shelf-start nil)
           (set-marker-insertion-type che-ui--work-shelf-end t)
           (unwind-protect
               (progn
                 (goto-char che-ui--work-shelf-start)
                 (delete-region che-ui--work-shelf-start
                                che-ui--work-shelf-end)
                 (dolist (section sections)
                   (che-ui--insert-work-shelf-section section))
                 (set-marker che-ui--work-shelf-end (point))
                 (setq che-ui--work-shelf-section-ids
                       (mapcar #'che-work-shelf-section-id sections)))
             (set-marker-insertion-type che-ui--work-shelf-start t)
             (set-marker-insertion-type che-ui--work-shelf-end t))))))))

(defun che-ui--refresh-work-shelf-sections (event)
  "Incrementally refresh only work-shelf sections invalidated by EVENT."
  (when (and che-ui--work-shelf-open che--current-session)
    (let* ((sections (che-work-shelf-project che--current-session))
           (section-ids (mapcar #'che-work-shelf-section-id sections))
           (affected (che-work-shelf-provider-ids-for-event event)))
      (if (not (equal section-ids che-ui--work-shelf-section-ids))
          (che-ui--render-work-shelf)
        (che-ui--call-preserving-work-shelf-anchors
         (lambda ()
           (let ((inhibit-read-only t)
                 (inhibit-modification-hooks t)
                 (shelf-end (copy-marker che-ui--work-shelf-end t)))
             (unwind-protect
                 (progn
                   ;; Keep the section region's left edge fixed while its
                   ;; replacement text is inserted.  The normal live-tail
                   ;; insertion type would otherwise advance both shelf
                   ;; markers and collapse the region after one refresh.
                   (set-marker-insertion-type che-ui--work-shelf-start nil)
                   (dolist (section sections)
                     (when (memq (che-work-shelf-section-id section) affected)
                       (when-let ((region
                                   (che-ui--work-shelf-section-region
                                    (che-work-shelf-section-id section))))
                         (goto-char (car region))
                         (delete-region (car region) (cdr region))
                         (che-ui--insert-work-shelf-section section)))))
               (set-marker che-ui--work-shelf-end shelf-end)
               (set-marker-insertion-type che-ui--work-shelf-start t)
               (set-marker-insertion-type che-ui--work-shelf-end t)
               (set-marker shelf-end nil)))))))))

(defun che-ui-toggle-work-shelf (&optional _event)
  "Open or close the input work shelf without moving the input point."
  (interactive (list last-nonmenu-event))
  (setq che-ui--work-shelf-open (not che-ui--work-shelf-open))
  (che-ui--render-work-shelf)
  (che-ui--render-input-prompt))

(defun che-ui--work-shelf-section-at-event (event)
  "Return the work-shelf section ID under mouse EVENT, if any."
  (when (and event (mouse-event-p event))
    (let ((position (posn-point (event-start event))))
      (when (integer-or-marker-p position)
        (get-text-property position 'che-work-shelf-section)))))

(defun che-ui-toggle-work-shelf-section (&optional event section-id)
  "Toggle SECTION-ID, or the section under mouse EVENT, without moving point."
  (interactive (list last-nonmenu-event nil))
  (let ((id (or section-id (che-ui--work-shelf-section-at-event event))))
    (when id
      (unless (hash-table-p che-ui--work-shelf-expanded-sections)
        (setq che-ui--work-shelf-expanded-sections
              (make-hash-table :test 'eq)))
      (puthash id
               (not (gethash id che-ui--work-shelf-expanded-sections))
               che-ui--work-shelf-expanded-sections)
      (che-ui--render-work-shelf))))

(defun che-ui--owned-session-projection-p ()
  "Return non-nil for an initialized, explicitly attached chat buffer."
  (and (local-variable-p 'che--current-session)
       che--current-session
       (markerp che-ui--input-overlay)
       (eq (marker-buffer che-ui--input-overlay) (current-buffer))))

(defun che-ui--observe-work-shelf-event (event)
  "Refresh work shelves whose session is affected by EVENT."
  (when (che-work-shelf-event-relevant-p event)
    (dolist (buffer (buffer-list))
      (when (buffer-live-p buffer)
        (with-current-buffer buffer
          (when (and (che-ui--owned-session-projection-p)
                     (markerp che-ui--work-shelf-start)
                     (equal (che-session-id che--current-session)
                            (che-event-session-id event)))
            (che-ui--refresh-work-shelf-sections event)))))))

(defun che-ui--observe-runtime-event (event)
  "Project lifecycle EVENT into chat buffers for the same session."
  (let ((phase
         (unless (che-work-shelf-event-relevant-p event)
           (che-runtime-status-phase-for-event
            (che-event-type event) (che-event-payload event)))))
    (when phase
      (dolist (buffer (buffer-list))
        (when (buffer-live-p buffer)
          (with-current-buffer buffer
            (when (and (che-ui--owned-session-projection-p)
                       (equal (che-session-id che--current-session)
                              (che-event-session-id event)))
              (che-ui--project-runtime-event
               (che-event-type event) (che-event-payload event)))))))))

;; ------------------------------------------------------------------
;; Message Sending
;; ------------------------------------------------------------------

;; ------------------------------------------------------------------
;; Where a send spends its time
;; ------------------------------------------------------------------
;;
;; Nothing on the send path logged anything before the request was
;; prepared, so a report of "RET hitches" had no evidence in it and had to
;; be chased by reproducing the path elsewhere.  That does not work: the
;; costs that matter here live in the display and in whatever hooks the
;; reader's configuration has installed, and neither exists in batch mode
;; or in an `emacs -Q'.  So the path measures itself, in the session where
;; the complaint happens, and says so in one line.
;;
;; The clock itself lives in `che-log' rather than here, because the marks
;; that named the two costs worth fixing came from below this layer: a
;; phase measured only at the door tells you the room is slow, not which
;; piece of furniture.

(defun che-ui--clock-report (what)
  "Log the marks collected for this send, described as WHAT."
  (che-log-timing-report
   what
   (format "buffer %dk, %d messages, undo %s, %d post-command hooks, %d change hooks"
           (/ (buffer-size) 1024)
           (if che--current-session
               (length (che-session-messages che--current-session))
             0)
           (cond ((eq buffer-undo-list t) "off")
                 ((listp buffer-undo-list) (format "%d" (length buffer-undo-list)))
                 (t "?"))
           (length (default-value 'post-command-hook))
           (length (if (listp after-change-functions) after-change-functions nil)))))

(defun che-ui-send-message ()
  "Act on the input area, either as a command or as a message."
  (interactive)
  (che-input-hint-clear)
  (when che--current-session
    (che-log-timing-start (che-session-id che--current-session))
    ;; Before reading the input rather than after clearing it, so a prompt
    ;; that went missing is back on screen at the moment the reader looks
    ;; for it.  Reading the input afterwards is safe: repairing the prompt
    ;; moves the marker with the typed text, not through it.
    (che-ui--render-input-prompt)
    (unless (che-ui--input-topology-valid-p)
      (user-error "Chat input projection is not after the conversation"))
    (che-log-timing-mark "prompt")
    (let* ((input-start (marker-position che-ui--input-overlay))
           (input-end (point-max))
           (raw-content
            (buffer-substring-no-properties input-start input-end))
           (content (string-trim raw-content))
           (command (che-command-parse content))
           (control (che-ui--control-command command))
           (che-ui--send-content-parts
            (copy-sequence che-ui--pending-content-parts))
           (che-ui--send-content-parts-consumed nil)
           (che-ui--submitted-input-entry nil)
           (che-ui--submitted-requirement nil)
           (che-ui--submitted-raw-text raw-content)
           (che-ui--submitted-command-name nil)
           (che-ui--submitted-model-target nil)
           (che-ui--submitted-model-dispatch-p nil)
           (che-ui--submitted-action nil)
           (che-ui--admission-boundary-active t))
      ;; Anything actually sent becomes recallable, commands included --
      ;; that is what a shell does, and a mistyped command is exactly what
      ;; one wants back.  Sending also ends any walk in progress, so the
      ;; next `M-p' starts from the top.
      (unless (eq (plist-get command :kind) 'empty)
        (che-input-history-add content)
        (che-input-history-reset-position))
      (che-log-timing-mark "history")
      (condition-case err
          (progn
            (cond
             ((and (eq (plist-get command :kind) 'empty)
                   che-ui--send-content-parts)
              (che-ui--admit-command command che-ui--send-content-parts)
              (che-ui--clear-input input-start input-end)
              (che-ui--send-in-mode "" (che-ui-send-mode)
                                     che-ui--send-content-parts))
             ((eq (plist-get command :kind) 'empty)
              (message "%s" (che-i18n 'empty-message
                                       "Cannot send empty message")))
             (control
              (che-ui--admit-command command che-ui--send-content-parts)
              (che-ui--clear-input input-start input-end)
              (funcall control (plist-get command :arg))
              ;; While-busy commands bypass `che-ui--dispatch-command', so
              ;; their ordinary command effects are applied here as well.
              (che-ui--record-command-usage
               (che-ui--command-canonical-name (plist-get command :name)))
              (che-ui--note-command-default command))
             ;; Explicit slash commands retain their parser semantics while
             ;; plain text goes directly through the selected send mode.
             ((che-agent-active-p che-ui--active-agent-run)
              (che-ui--admit-command command che-ui--send-content-parts)
              (che-ui--clear-input input-start input-end)
              (if (eq (plist-get command :kind) 'slash)
                  (che-ui--dispatch-command command)
                (let ((che-ui--input-was-typed t))
                  (che-ui--send-in-mode
                   (che-ui--command-message-text command)
                   (che-ui-send-mode)
                   che-ui--send-content-parts))))
             ((che-ui--response-active-p)
              (message "%s" (che-i18n
                              'request-in-progress
                              "A response is already in progress. Cancel it before sending another message.")))
             (t
              (che-ui--admit-command command che-ui--send-content-parts)
              (che-ui--clear-input input-start input-end)
              (che-ui--dispatch-command command)))
            (when che-ui--submitted-input-entry
              (cond
               ((not che-ui--submitted-model-dispatch-p)
                (che-ui--transition-admission
                 (if (eq che-ui--submitted-action 'stage) 'staged 'executed)
                 'completed "local command completed"))
               ((eq che-ui--submitted-action 'quick)
                (che-ui--transition-admission
                 'executed nil "direct model request started")))))
        (error
         (when che-ui--submitted-input-entry
           (che-ui--transition-admission
            'failed 'rejected (error-message-string err)))
         (signal (car err) (cdr err))))
      (when che-ui--send-content-parts-consumed
        (setq che-ui--pending-content-parts nil)
        (che-ui--refresh-attachment-prompt)))))

(defun che-ui--clear-input (input-start input-end)
  "Remove the text between INPUT-START and INPUT-END from the input area."
  ;; INPUT-START is a presentation boundary.  A repaired or externally
  ;; modified prompt may leave a sticky read-only property on that boundary;
  ;; clearing the already-admitted draft must still be deterministic.
  (let ((inhibit-read-only t))
    (delete-region input-start input-end))
  (goto-char input-start))

;; ------------------------------------------------------------------
;; Input history
;; ------------------------------------------------------------------

(defun che-ui--input-text ()
  "Return what is currently typed in the input area."
  (if che-ui--input-overlay
      (buffer-substring-no-properties
       (marker-position che-ui--input-overlay) (point-max))
    ""))

(defun che-ui--set-input-text (text)
  "Replace the input area with TEXT and leave point at its end."
  (when che-ui--input-overlay
    (let ((start (marker-position che-ui--input-overlay)))
      (delete-region start (point-max))
      (goto-char start)
      (insert (or text "")))))

(defun che-ui-previous-input ()
  "Recall the previous input, keeping any unsent draft."
  (interactive)
  (che-input-history-walk 1 #'che-ui--input-text #'che-ui--set-input-text))

(defun che-ui-next-input ()
  "Recall the next input, restoring the draft past the newest entry."
  (interactive)
  (che-input-history-walk -1 #'che-ui--input-text #'che-ui--set-input-text))

(defun che-ui--control-command (command)
  "Return the handler for COMMAND when it may run during a response."
  (and (eq (plist-get command :kind) 'slash)
       (plist-get (che-ui--command-entry (plist-get command :name)) :while-busy)
       (che-ui--command-handler (plist-get command :name))))

(defun che-ui--command-message-text (command)
  "Return the text COMMAND should contribute as an ordinary message."
  (if (memq (plist-get command :kind) '(literal note))
      (plist-get command :arg)
    (plist-get command :text)))

(defun che-ui--command-admission-facts (command)
  "Return deterministic admission facts for parsed COMMAND."
  (let* ((kind (plist-get command :kind))
         (canonical
          (and (eq kind 'slash)
               (che-ui--command-canonical-name
                (plist-get command :name))))
         (default (and (eq kind 'note) (che-ui-default-command)))
         (name (or canonical default
                   (pcase kind
                     ('shell "cmd") ('shell-repeat "cmd")
                     ('query "quick"))))
         (send-arg (and (eq kind 'slash) (equal name "send")
                        (plist-get command :arg)))
         (split (and send-arg
                     (not che-ui--input-was-typed)
                     (che-ui--split-send-mode send-arg)))
         (model-dispatch-p
          (pcase kind
            ((or 'shell 'shell-repeat) nil)
            ('query t)
            ('literal t)
            ('note (member default '("send" "quick")))
            ('slash
             (cond
              ((null canonical) t)
              ((equal canonical "quick")
               (not (string-empty-p (plist-get command :arg))))
              ((equal canonical "send")
               (or (che-ui--stage-items)
                   (and (not (string-empty-p (or send-arg "")))
                        (not (and split (string-empty-p (cdr split)))))))
              ((equal canonical "deadline")
               (not (string-empty-p (plist-get command :arg))))
              (t nil)))
            (_ t)))
         (send-mode
          (cond ((and (equal name "send") (che-ui--stage-items)) 'queue)
                ((and split (not (string-empty-p (cdr split)))) (car split))
                (model-dispatch-p (che-ui-send-mode))))
         (action (cond ((equal name "quick") 'quick)
                       ((equal name "stage") 'stage)
                       ((or (eq kind 'slash)
                            (memq kind '(shell shell-repeat))) 'command)
                       ((and (che-agent-active-p che-ui--active-agent-run)
                             (eq send-mode 'incorporate)) 'incorporation)
                       (t 'send))))
    (list :command-name name :model-dispatch-p (and model-dispatch-p t)
          :send-mode send-mode :action action
          :control (pcase name
                     ((or "cancel" "stop") 'stop)
                     ("pause" 'pause)
                     ("hold" 'hold)
                     ("resume" 'resume)))))

(defun che-ui--admit-command (command parts)
  "Prepare durable admission for accepted COMMAND and typed PARTS."
  (let* ((facts (che-ui--command-admission-facts command))
         (model-dispatch-p (plist-get facts :model-dispatch-p)))
    (setq che-ui--submitted-command-name (plist-get facts :command-name)
          che-ui--submitted-model-dispatch-p model-dispatch-p
          che-ui--submitted-action (plist-get facts :action))
    ;; Ordinary model messages are admitted at `che-ui--send-in-mode',
    ;; after `/send' and staged content have resolved to their exact mode
    ;; and typed parts.  Quick queries do not cross that boundary.
    (when (or (not model-dispatch-p)
              (eq che-ui--submitted-action 'quick))
      (che-ui--ensure-admission
       (che-ui--command-message-text command) parts nil
       :action che-ui--submitted-action
       :model-dispatch-p model-dispatch-p
       :send-mode (plist-get facts :send-mode)
       :control (plist-get facts :control)))
    facts))

;; ------------------------------------------------------------------
;; The default command
;; ------------------------------------------------------------------
;;
;; Shell work comes in runs.  Having to prefix every line of a run with
;; `!' is the kind of friction that makes people stop using the surface
;; and open a terminal instead.  So a repeatable command can become the
;; session's default: plain input goes to it until `/auto off'.
;;
;; It is a mode, and an invisible mode that eats your prose is worse than
;; typing the prefix.  Three things keep it visible: the header says what
;; is on, a message says so when it turns on, and the literal escape is
;; always available for one line that must not be interpreted.

(defun che-ui-default-command (&optional session)
  "Return the command plain input runs through in SESSION.

Always a name: `che-ui-baseline-command' when nothing has claimed plain
input.  SESSION defaults to the current one.  It is taken as an argument
because the status line is drawn for a session that may not be the
buffer's yet, and a header that disagrees with the behaviour is worse
than no header.

Kept on the session so it survives a reopen: a mode you cannot see is
bad, and a mode that silently expires is worse."
  (or (when-let ((session (or session che--current-session)))
        (che-session-metadata-get session :che-ui-default-command))
      che-ui-baseline-command))

(defun che-ui-default-command-claimed-p (&optional session)
  "Return non-nil when something other than the baseline holds plain input."
  (not (equal (che-ui-default-command session) che-ui-baseline-command)))

(defun che-ui--set-default-command (name)
  "Make NAME the command plain input runs through.

The baseline is stored as nil so there is one representation of `nothing
has claimed plain input' rather than two that have to be kept in step."
  (che-ui--session-metadata-set
   :che-ui-default-command
   (and name (not (equal name che-ui-baseline-command)) name)))

(defun che-ui--render-default-command ()
  "Redraw both places that say what plain input will do."
  (che-ui--render-status-line)
  (che-ui--render-input-prompt))

(defun che-ui--command-name-of (command)
  "Return the canonical command name COMMAND invokes, or nil.

`!ls' and `/cmd ls' are the same command reached two ways, so the bare
prefix affects the default exactly as the slash name does."
  (pcase (plist-get command :kind)
    ('slash (che-ui--command-canonical-name (plist-get command :name)))
    ((or 'shell 'shell-repeat) "cmd")
    ('query "quick")
    (_ nil)))

(defun che-ui--note-command-default (command)
  "Apply COMMAND's effect on which command holds plain input.

A sticky command claims plain input; one that resets hands it back to the
baseline.  Both are announced, because the whole failure mode here is a
mode the reader cannot see."
  (when-let* ((_ che--current-session)
              (name (che-ui--command-name-of command))
              (effect (che-ui--command-default-effect name)))
    (let ((wanted (if (eq effect 'reset) che-ui-baseline-command name)))
      (unless (equal (che-ui-default-command) wanted)
        (che-ui--set-default-command wanted)
        (che-ui--render-default-command)
        (message "%s"
                 (if (equal wanted che-ui-baseline-command)
                     (che-i18n 'auto-released
                                "Plain input goes to the model again.")
                   (che-i18n 'auto-claimed
                              "Plain input now runs through /%s. /auto off to stop."
                              (che-ui--display-command-name wanted))))))))

(defun che-ui--display-command-name (name)
  "Return NAME as the reader's language calls it."
  (or (and (fboundp 'che-i18n-localized-name)
           (che-i18n-localized-name name))
      name))

(defun che-ui--command-auto (arg)
  "Report, set or clear the default command according to ARG."
  (let* ((request (downcase (che-command-fold-name arg)))
         (canonical (che-ui--command-canonical-name request)))
    (cond
     ((string-empty-p request)
      (che-ui--insert-system-message
       (if (che-ui-default-command-claimed-p)
           (che-i18n 'auto-state-on
                      "Auto: plain input runs through /%s. /auto off to stop."
                      (che-ui--display-command-name (che-ui-default-command)))
         (che-i18n 'auto-state-off
                    "Auto: off -- plain input goes to the model. Repeatable: %s"
                    (che-ui--repeatable-command-list)))))
     ((or (member request '("off" "none" "stop"))
          (equal canonical che-ui-baseline-command))
      (che-ui--set-default-command nil)
      (che-ui--render-default-command)
      (che-ui--insert-system-message
       (che-i18n 'auto-turned-off
                  "Auto: off -- plain input goes to the model.")))
     ((and canonical (che-ui--command-repeatable-p canonical))
      (che-ui--set-default-command canonical)
      (che-ui--render-default-command)
      (che-ui--insert-system-message
       (che-i18n 'auto-state-on
                  "Auto: plain input runs through /%s. /auto off to stop."
                  (che-ui--display-command-name canonical))))
     (t
      (che-ui--insert-system-message
       (che-i18n 'auto-not-repeatable
                  "/%s cannot be a default command. Repeatable: %s"
                  request
                  (che-ui--repeatable-command-list)))))))

(defun che-ui--goal-report (goal)
  "Return a compact user-facing report for GOAL."
  (if (null goal)
      "Goal: none. Create one with /goal OBJECTIVE :: STOPPING CONDITION"
    (let* ((projection (che-goal-ui-projection che--current-session))
           (remaining (plist-get projection :remaining)))
      (string-join
       (delq nil
             (list
              (format "Goal [%s] revision %d: %s"
                      (che-goal-status goal) (che-goal-revision goal)
                      (plist-get projection :objective))
              (and (plist-get projection :stopping-condition)
                   (format "Stopping condition: %s"
                           (plist-get projection :stopping-condition)))
              (and (plist-get projection :checkpoint)
                   (format "Current checkpoint: %s"
                           (plist-get projection :checkpoint)))
              (and (plist-get projection :needs-attention)
                   (format "Needs attention: %s"
                           (plist-get projection :needs-attention)))
              (and remaining
                   (format "Remaining: %s"
                           (mapconcat #'identity remaining "; ")))
              (and (plist-get projection :blocker-reason)
                   (format "Blocked: %s; resume when: %s"
                           (plist-get projection :blocker-reason)
                           (plist-get projection :unblock-condition)))))
       "\n"))))

(defun che-ui--commit-goal (session start &optional buffer run quiet)
  "Publish START's Goal result in its original BUFFER after owned ACK.
Admission and settlement failures remain visible without interrupting UI cleanup."
  (let ((buffer (or buffer (current-buffer))))
    (cl-labels ((report (text)
                  (when (buffer-live-p buffer)
                    (with-current-buffer buffer
                      (when (eq session che--current-session)
                        (che-ui--insert-system-message text))))))
      (condition-case err
          (let ((handle
                 (funcall start
                          (lambda (goal)
                            (unless quiet (report (che-ui--goal-report goal)))))))
            (if (che-session-store-handle-p handle)
                (progn
                  (when (che-agent-run-state-p run)
                    (che-agent--observe-storage run handle 'goal))
                  (che-session-store-handle-then
                   handle
                   (lambda (settled)
                     (when (or (not (che-session-store-handle-committed-p settled))
                               (che-session-store-handle-reason settled))
                       (report (format "Goal change %s: %s"
                                       (che-session-store-handle-status settled)
                                       (or (che-session-store-handle-reason settled)
                                           "not committed")))))))
              (unless quiet (report (che-ui--goal-report (che-goal-current session)))))
            handle)
        (error (report (format "Goal change failed: %s" (error-message-string err))) nil)))))

(defun che-ui--command-goal (arg)
  "Inspect or asynchronously control the selected Goal according to ARG."
  (let* ((session che--current-session)
         (request (string-trim (or arg "")))
         (current (and session (che-goal-current session))))
    (condition-case err
        (cond
         ((null session) (user-error "No active chat session"))
         ((string-empty-p request)
          (che-ui--insert-system-message (che-ui--goal-report current)))
         ((member (downcase request) '("pause" "resume" "cancel" "clear"))
          (unless current (user-error "No selected Goal"))
          (che-ui--commit-goal
           session
           (lambda (continue)
             (pcase (downcase request)
               ("pause" (che-goal-pause session (che-goal-id current)
                                        (che-goal-revision current) continue))
               ("resume" (che-goal-resume session (che-goal-id current)
                                          (che-goal-revision current) continue))
               ("cancel" (che-goal-cancel session (che-goal-id current)
                                          (che-goal-revision current) continue))
               ("clear" (che-goal-clear session continue))))
           nil che-ui--active-agent-run))
         ((string-match
           "\\`\\(.+?\\)[[:space:]]+::[[:space:]]+\\(.+\\)\\'" request)
          (let ((objective (string-trim (match-string 1 request)))
                (stopping (string-trim (match-string 2 request))))
            (che-ui--commit-goal
             session
             (lambda (continue)
               (che-goal-create session objective
                                `(((id . "outcome") (title . ,stopping))) stopping
                                :sources '("slash-command")
                                :project-root (che-session-working-directory session)
                                :committed-continuation continue))
             nil che-ui--active-agent-run)))
         (t (che-ui--insert-system-message
             "Usage: /goal OBJECTIVE :: STOPPING CONDITION | pause | resume | cancel | clear")))
      (error (che-ui--insert-system-message (error-message-string err))))))

(defun che-ui--plan-mode-report (state)
  "Return a compact user-facing report for planning STATE."
  (if (null state)
      "Plan Mode: off. Use /plan on to start read-only research."
    (format "Plan Mode [%s] revision %d: %s%s"
            (che-plan-mode-state-status state)
            (che-plan-mode-state-revision state)
            (if (che-plan-mode-state-enabled state) "read-only" "off")
            (if (che-plan-mode-state-plan-id state)
                (format "; plan %s" (che-plan-mode-state-plan-id state))
              ""))))

(defun che-ui--commit-plan-mode (operation session arguments)
  "Publish OPERATION's report after ACK in its original Session buffer."
  (let ((buffer (current-buffer)) (run che-ui--active-agent-run))
    (cl-labels ((report (text)
                  (when (buffer-live-p buffer)
                    (with-current-buffer buffer
                      (when (eq session che--current-session)
                        (che-ui--insert-system-message text))))))
      (let ((handle
             (apply operation session
                    (append arguments
                            (list (lambda (state)
                                    (report (che-ui--plan-mode-report state))))))))
        (when (che-agent-run-state-p run)
          (che-agent--observe-storage run handle 'plan-mode))
        (che-session-store-handle-then
         handle (lambda (settled)
                  (when (or (not (che-session-store-handle-committed-p settled))
                            (che-session-store-handle-reason settled))
                    (report (format "Plan Mode change %s: %s"
                                    (che-session-store-handle-status settled)
                                    (or (che-session-store-handle-reason settled) "not committed"))))))
        handle))))

(defun che-ui--command-plan (arg)
  "Inspect or asynchronously control Plan Mode according to ARG."
  (let* ((session che--current-session)
         (request (string-trim (or arg "")))
         (parts (split-string request "[[:space:]]+" t))
         (action (downcase (or (car parts) "")))
         (state (and session (che-plan-mode-current session))))
    (condition-case err
        (cond
         ((null session) (user-error "No active chat session"))
         ((string-empty-p request)
          (che-ui--insert-system-message (che-ui--plan-mode-report state)))
         ((member action '("on" "start" "enter"))
          (che-ui--commit-plan-mode #'che-plan-mode-enter session nil))
         ((equal action "approve")
          (unless state (user-error "Plan Mode is inactive"))
          (che-ui--commit-plan-mode #'che-plan-mode-approve session
                                   (list (che-plan-mode-state-revision state))))
         ((equal action "reject")
          (unless state (user-error "Plan Mode is inactive"))
          (che-ui--commit-plan-mode
           #'che-plan-mode-reject session
           (list (che-plan-mode-state-revision state)
                 (string-trim (substring request (min (length request) (length (car parts))))))))
         ((member action '("off" "cancel" "exit"))
          (unless state (user-error "Plan Mode is inactive"))
          (che-ui--commit-plan-mode #'che-plan-mode-cancel session
                                   (list (che-plan-mode-state-revision state))))
         (t (che-ui--insert-system-message "Usage: /plan on | approve | reject FEEDBACK | cancel")))
      ((che-plan-mode-invalid che-plan-mode-stale-revision user-error)
       (che-ui--insert-system-message (error-message-string err))))))

(defun che-ui-enter-plan-mode ()
  "Enter read-only Plan Mode through the same path as `/plan on'."
  (interactive)
  (che-ui--command-plan "on"))

(defun che-ui--command-approve (arg)
  "Report or change the approval mode according to ARG.

Named `approve' rather than `auto' because `/auto' already says which
command plain input runs through.  Two settings under one word would be
two settings nobody can talk about."
  (let* ((session (and (boundp 'che--current-session) che--current-session))
         (request (downcase (string-trim (or arg "")))))
    (cond
     ((string-empty-p request)
      (che-ui--insert-system-message
       (concat (che-approval-mode-report session)
               ". "
               (che-i18n 'approval-usage
                          "/approve manual | guarded | dangerous"))))
     ((che-approval-normalize-mode request)
      (let ((mode (che-approval-normalize-mode request)))
        (condition-case err
            (progn
              (che-approval-set-mode mode session)
              (che-ui--render-default-command)
              (che-ui--insert-system-message
               (if (eq mode 'dangerous)
                   (che-i18n 'approval-dangerous-on
                              "Approval: DANGEROUS -- every tool call runs unasked, and the command gate is off.")
                 (che-approval-mode-report session))))
          (user-error
           (che-ui--insert-system-message (error-message-string err))))))
     (t
      (che-ui--insert-system-message
       (che-i18n 'approval-unknown-mode
                  "Unknown approval mode `%s'. One of: manual, guarded, dangerous."
                  request))))))

(defun che-ui--repeatable-command-list ()
  "Return the repeatable command names as slash-prefixed display text."
  (mapconcat (lambda (name)
               (concat "/" (che-ui--display-command-name name)))
             (che-ui--repeatable-command-names) " "))

(defun che-ui--dispatch-command (command)
  "Run COMMAND, which was parsed from the input area."
  (let ((arg (plist-get command :arg)))
    (pcase (plist-get command :kind)
      ('shell
       (che-ui--command-shell arg)
       (che-ui--record-command-usage "cmd")
       (che-ui--note-command-default command))
      ('shell-repeat
       (che-ui--repeat-shell-command)
       (che-ui--record-command-usage "cmd")
       (che-ui--note-command-default command))
      ('query
       (che-ui--command-quick arg)
       (che-ui--record-command-usage "quick")
       (che-ui--note-command-default command))
      ('slash
       (let ((handler (che-ui--command-handler (plist-get command :name))))
         (if handler
             (progn
               (funcall handler arg)
               (che-ui--record-command-usage
                (che-ui--command-canonical-name
                 (plist-get command :name)))
               (che-ui--note-command-default command))
           (user-error "Unknown chat command: /%s"
                       (plist-get command :name)))))
      ('literal (che-ui--send-user-message arg))
      ('note (che-ui--dispatch-plain-input (plist-get command :text)))
      (_ (che-ui--send-user-message (plist-get command :text))))))

(defun che-ui--dispatch-plain-input (text)
  "Run TEXT through the command that currently holds plain input."
  (let ((handler (che-ui--command-handler (che-ui-default-command)))
        ;; Marked so that the handler knows the user did not name it, and
        ;; therefore does not read the first word as an argument to it.
        (che-ui--input-was-typed t))
    (if handler
        (funcall handler text)
      (che-ui--send-user-message text))))

(defun che-ui--prompt-event (type message &optional queue-length mode)
  "Return lifecycle TYPE for MESSAGE with QUEUE-LENGTH and MODE facts."
  (che-event-create
   :type type
   :session-id (and che--current-session
                    (che-session-id che--current-session))
   :source 'ui
   :payload
   (delq nil
         (list
          (when (che-message-p message)
            (cons 'message_id (che-message-id message)))
          (cons 'chars
                (length (if (che-message-p message)
                            (or (che-message-content message) "")
                          (or message ""))))
          (when queue-length (cons 'queue_length queue-length))
          (when mode (cons 'mode (format "%s" mode)))))
   :subject message))

(defun che-ui--durable-dispatch-metadata (metadata)
  "Return the restart-relevant, non-sensitive subset of METADATA."
  (delq nil
        (list
         (when-let ((ids (plist-get metadata :staged-message-ids)))
           (cons 'stagedMessageIds (copy-sequence ids)))
         (when-let ((count (plist-get metadata :staged-message-count)))
           (cons 'stagedMessageCount count))
         (when-let ((deadline (plist-get metadata :deadline-text)))
           (cons 'deadlineText deadline))
         (when-let ((run-id (plist-get metadata :incorporation-run-id)))
           (cons 'incorporationRunId run-id))
         (when-let ((stage (plist-get metadata :run-stage)))
           (cons 'runStage (symbol-name stage)))
         (when-let ((point (plist-get metadata :incorporation-point)))
           (cons 'incorporationPoint
                 `((kind . ,(symbol-name (plist-get point :kind)))))))))

(defun che-ui--restore-dispatch-metadata (data)
  "Return message metadata plist reconstructed from durable DATA."
  (let (metadata)
    (when-let ((ids (alist-get 'stagedMessageIds data)))
      (setq metadata (plist-put metadata :staged-message-ids ids)))
    (when-let ((count (alist-get 'stagedMessageCount data)))
      (setq metadata (plist-put metadata :staged-message-count count)))
    (when-let ((deadline (alist-get 'deadlineText data)))
      (setq metadata (plist-put metadata :deadline-text deadline)))
    (when-let ((run-id (alist-get 'incorporationRunId data)))
      (setq metadata (plist-put metadata :incorporation-run-id run-id)))
    (when-let ((stage (alist-get 'runStage data)))
      (setq metadata
            (plist-put metadata :run-stage
                       (pcase stage
                         ("working" 'working)
                         ("summary" 'summary)
                         (_ (error "Invalid durable Run Stage: %S" stage))))))
    (when-let ((point (alist-get 'incorporationPoint data)))
      (setq metadata
            (plist-put
             metadata :incorporation-point
             (pcase (alist-get 'kind point)
               ("next-step" '(:kind next-step))
               ("successor-run" '(:kind successor-run))
               (kind (error "Invalid durable Incorporation Point: %S" kind))))))
    metadata))

(defun che-ui--active-admission-scope (session send-mode)
  "Return TASK-ID and PLAN-ID for an active incorporated Input.
Queued work deliberately receives no current-run ownership."
  (when (and (eq send-mode 'incorporate)
             (che-agent-active-p che-ui--active-agent-run))
    (when-let ((task-id
                (che-agent-run-state-task-id che-ui--active-agent-run)))
      (let ((plan (che-work-plan-current session)))
        (list
         task-id
         (and plan
              (memq (che-work-plan-status plan) '(active blocked))
              (equal task-id (che-work-plan-task-id plan))
              (che-work-plan-id plan)))))))

(defun che-ui--reconcile-submitted-plan-tail ()
  "Commit the submitted requirement before refreshing its owning Run's Plan."
  (when-let* ((intake che-ui--submitted-requirement)
              (plan-id (che-requirement-intake-plan-id intake))
              (plan (che-work-plan-find che--current-session plan-id)))
    (let* ((run che-ui--active-agent-run)
           (handle
            (che-work-plan-append-requirement
             che--current-session plan-id (che-work-plan-revision plan) intake
             (lambda (_plan)
               (che-agent-schedule-plan-refresh run 'requirement-tail-appended)))))
      (when (che-agent-run-state-p run)
        (che-agent--observe-storage run handle 'requirement-tail))
      handle)))

(cl-defun che-ui--ensure-admission
    (content parts metadata &key action model-dispatch-p send-mode control
             model-target)
  "Create one durable input and requirement identity before dispatch.
CONTENT is the normalized operation text; `che-ui--submitted-raw-text'
retains the exact input-area spelling.  Repeated calls in one dispatch
return the same identities."
  (when (and che--current-session
             (not che-ui--submitted-input-entry))
    (let* ((session che--current-session)
           (scope (che-ui--active-admission-scope session send-mode))
           (task-id (car scope))
           (plan-id (cadr scope))
           (target (and model-dispatch-p
                        (or model-target che-ui--submitted-model-target
                            (che-model-selection-prepared session))))
           (message-id (and model-dispatch-p
                            (che-session-new-message-id)))
           (entry
            (che-user-input-record
             session (or che-ui--submitted-raw-text content "")
             :parts parts :message-id message-id
             :task-id task-id :plan-id plan-id
             :action (or action 'send) :outcome 'recorded
             :command-name che-ui--submitted-command-name
             :source-surface che-ui--submitted-source-surface
             :model-provider (and target (che-model-target-provider target))
             :model-name (and target (che-model-target-model target))
             :dispatch-text content
             :dispatch-metadata
             (che-ui--durable-dispatch-metadata metadata)))
           (intake
            (che-requirement-admit
             session entry
             :active-run (che-agent-active-p che-ui--active-agent-run)
             :send-mode send-mode
             :command-name che-ui--submitted-command-name
             :control control
             :model-dispatch-p model-dispatch-p
             :task-id task-id :plan-id plan-id
             :deadline-text (plist-get metadata :deadline-text)
             :safe-checkpoint
             (and (che-agent-active-p che-ui--active-agent-run)
                  (che-agent-safe-checkpoint che-ui--active-agent-run))
             :defer-completion-p (not model-dispatch-p))))
      (setq che-ui--submitted-model-target target
            che-ui--submitted-input-entry
            (che-user-input-get session (che-user-input-entry-id entry))
            che-ui--submitted-requirement intake
            che-ui--submitted-model-dispatch-p model-dispatch-p
            che-ui--submitted-action (or action 'send))))
  (cons che-ui--submitted-input-entry che-ui--submitted-requirement))

(cl-defun che-ui--transition-admission
    (outcome &optional requirement-status rationale
             &key checkpoint-id request-id error-event-id)
  "Move the current admission to OUTCOME and REQUIREMENT-STATUS."
  (when (and che--current-session che-ui--submitted-input-entry)
    (let* ((id (che-user-input-entry-id che-ui--submitted-input-entry))
           (current (che-user-input-get che--current-session id)))
      (when (or (not (eq outcome (che-user-input-entry-outcome current)))
                (and checkpoint-id
                     (not (equal checkpoint-id
                                 (che-user-input-entry-checkpoint-id current))))
                (and request-id
                     (not (equal request-id
                                 (che-user-input-entry-request-id current))))
                (and error-event-id
                     (not (equal error-event-id
                                 (che-user-input-entry-error-event-id current)))))
        (setq current
              (che-user-input-transition
               che--current-session id
               (che-user-input-entry-revision current) outcome
               :checkpoint-id checkpoint-id :request-id request-id
               :error-event-id error-event-id)))
      (setq che-ui--submitted-input-entry current)))
  (when (and requirement-status che--current-session
             che-ui--submitted-requirement)
    (let* ((id (che-requirement-intake-id che-ui--submitted-requirement))
           (current (che-requirement-get che--current-session id)))
      (unless (eq requirement-status
                  (che-requirement-intake-status current))
        (setq current
              (che-requirement-transition
               che--current-session id
               (che-requirement-intake-revision current)
               requirement-status :rationale rationale)))
      (setq che-ui--submitted-requirement current))))

(defun che-ui--admission-message-metadata (metadata)
  "Return METADATA linked to the current admission identities."
  (let ((metadata (copy-tree metadata)))
    (when che-ui--submitted-input-entry
      (setq metadata
            (plist-put metadata :source-input-id
                       (che-user-input-entry-id
                        che-ui--submitted-input-entry))))
    (when che-ui--submitted-requirement
      (setq metadata
            (plist-put metadata :requirement-intake-id
                       (che-requirement-intake-id
                        che-ui--submitted-requirement))))
    metadata))

(defun che-ui--clear-committed-stage (session ids continuation)
  "Commit removal of sent IDS in SESSION, preserving subsequently staged drafts."
  (unless (and (or (vectorp ids) (proper-list-p ids))
               (> (length ids) 0)
               (seq-every-p (lambda (id) (and (stringp id) (not (string-empty-p id)))) ids)
               (= (length ids) (length (delete-dups (append ids nil)))))
    (error "Invalid committed staged identities"))
  (let* ((store (che-session-storage session))
         (predecessor (che-session--owned-predecessor store))
         (source (if predecessor
                     (plist-get (che-session-store-candidate-sealed predecessor) :session)
                   session))
         (remaining (seq-remove
                     (lambda (item) (member (che-message-stage-item-id item) (append ids nil)))
                     (che-ui--stage-items source))))
    ;; Even an already absent id requires an ACK when its removal was staged.
    (che-session-set-metadata-async
     session :che-ui-staged-messages
     (che-message-stage-items-to-json remaining) continuation)))

(defun che-ui--commit-user-turn (message metadata target)
  "Commit MESSAGE and TARGET before releasing this buffer's request preparation."
  (let* ((session che--current-session) (buffer (current-buffer))
         (entry che-ui--submitted-input-entry)
         (intake che-ui--submitted-requirement)
         (token (list :id (che-message-id message) :session session
                      :entry entry :intake intake)))
    (when (che-ui--pending-user-turn-p)
      (error "A user turn already owns pending ingress"))
    (setq che-ui--pending-user-turn token)
    (cl-labels
        ((owned-p ()
           (and (buffer-live-p buffer)
                (with-current-buffer buffer
                  (and (eq session che--current-session)
                       (eq token che-ui--pending-user-turn)))))
         (failed (handle)
           (when (and (or (not (che-session-store-handle-committed-p handle))
                          (che-session-store-handle-reason handle))
                      (owned-p))
             (with-current-buffer buffer
               (setq che-ui--pending-user-turn nil)
               (let ((che-ui--submitted-input-entry entry)
                     (che-ui--submitted-requirement intake))
                 (che-ui--transition-admission
                  'failed 'rejected "User turn storage was not published"))
               (message "Message not sent: storage %s"
                        (or (che-session-store-handle-reason handle)
                            (che-session-store-handle-status handle))))))
         (release-request (&rest _stage-confirmed)
           (when (owned-p)
             (with-current-buffer buffer
               (che-ui--redraw-conversation)
               (setq che-ui--pending-user-turn nil)
               (che-ui--get-response))))
         (commit-transcript (&rest _model-confirmed)
           (when (owned-p)
             (let ((handle
                    (che-session-append-messages-async
                     session (list message)
                     (lambda (&rest _settled)
                       (when (owned-p)
                         (with-current-buffer buffer
                           (let ((che-ui--submitted-input-entry entry)
                                 (che-ui--submitted-requirement intake))
                             (che-ui--transition-admission
                              'executed
                              (and intake
                                   (eq (che-requirement-intake-status intake) 'scheduled)
                                   'active)
                              "canonical user turn committed"
                              :checkpoint-id
                              (plist-get (che-message-metadata message) :checkpoint-id))))
                       ;; Admission consumed these drafts even if sending was cancelled.
                       (if (plist-get metadata :staged-message-ids)
                           (let ((clear (che-ui--clear-committed-stage
                                         session (plist-get metadata :staged-message-ids)
                                         #'release-request)))
                             (che-session-store-handle-then clear #'failed))
                         (release-request)))))))
               (when handle (che-session-store-handle-then handle #'failed))))))
      (let ((handle (che-ui--activate-model-target target nil #'commit-transcript)))
        (when handle (che-session-store-handle-then handle #'failed))
        handle))))

(defun che-ui--send-user-message (content &optional content-parts metadata model-target)
  "Record CONTENT and CONTENT-PARTS as a user message, then respond.
METADATA records provenance supplied by the input surface.  MODEL-TARGET
is the immutable target captured when the input was submitted."
  (if (not che-ui--admission-boundary-active)
      (let ((che-ui--admission-boundary-active t)
            (che-ui--submitted-input-entry nil)
            (che-ui--submitted-requirement nil)
            (che-ui--submitted-raw-text content)
            (che-ui--submitted-command-name nil)
            (che-ui--submitted-model-target nil)
            (che-ui--submitted-model-dispatch-p t)
            (che-ui--submitted-action 'send))
        (che-ui--send-user-message
         content content-parts metadata model-target))
    (let* ((model-target (or model-target che-ui--submitted-model-target
                           (che-model-selection-prepared
                            che--current-session)))
         (attachments (or content-parts che-ui--send-content-parts))
         (_admission
          (che-ui--ensure-admission
           content attachments metadata
           :action (or che-ui--submitted-action 'send)
           :model-dispatch-p t :send-mode 'incorporate
           :model-target model-target))
         (metadata (che-ui--admission-message-metadata metadata))
         (metadata (plist-put metadata :model-provider
                              (che-model-target-provider model-target)))
         (metadata (plist-put metadata :model-name
                              (che-model-target-model model-target)))
         (parts (che-content-parts-with-text attachments content)))
    (if (and (string-empty-p content) (null parts))
        (message "%s" (che-i18n 'empty-message "Cannot send empty message"))
      (if (and (null attachments)
               (che-tool-forge-ai--tool-request-p content))
          (progn
            (che-ui--transition-admission
             'executed nil "tool creation workflow started")
            (che-ui--handle-tool-creation content))
        (let* ((user-msg (che-ui--stamp-user-message
                          (make-che-message
                           :id (or (and che-ui--submitted-input-entry
                                        (che-user-input-entry-message-id
                                         che-ui--submitted-input-entry))
                                   (che-session-new-message-id))
                           :role :user
                           :content content
                           :content-parts parts
                           :metadata metadata
                           :timestamp (current-time))))
               (event (che-ui--prompt-event
                       'user-prompt-submitted user-msg))
               (outcome (che-event-publish event))
               (user-msg (che-event-subject event)))
          (if (not (and (che-event-allowed-p outcome)
                        (che-message-p user-msg)))
              (progn
                (che-ui--transition-admission
                 'refused 'rejected
                 (or (plist-get outcome :reason)
                     "runtime policy returned an invalid message"))
                (message
                 (che-i18n 'message-blocked "Message blocked: %s")
                 (or (plist-get outcome :reason)
                     "runtime policy returned an invalid message")))
            (let (checkpoint-error)
              (condition-case err
                  (che-ui--checkpoint-user-message user-msg)
                (error
                 (setq checkpoint-error err)
                 (che-event-emit
                  'turn-failed
                  :session-id (che-session-id che--current-session)
                  :turn-id (che-transcript-turn user-msg)
                  :source 'checkpoint
                  :payload
                  (list (cons 'reason (error-message-string err))))
                 (che-ui--transition-admission
                  'failed 'rejected (error-message-string err))
                 (message "Message not sent: checkpoint failed: %s"
                          (error-message-string err))))
              (unless checkpoint-error
                (setf (che-message-metadata user-msg)
                      (che-ui--admission-message-metadata
                       (che-message-metadata user-msg)))
                ;; Attachment intent already belongs to the durable input;
                ;; the detached canonical message remains owned by its ACK chain.
                (setq che-ui--send-content-parts-consumed (and attachments t))
                (che-ui--commit-user-turn user-msg metadata model-target))))))))))

(defun che-ui--checkpoint-user-message (message)
  "Create the pre-Turn checkpoint for user MESSAGE and link its ID."
  (let ((checkpoint
         (che-checkpoint-create
          che--current-session
          :turn-id (che-transcript-turn message)
          :reason 'user-turn)))
    (setf (che-message-metadata message)
          (plist-put (che-message-metadata message)
                     :checkpoint-id
                     (che-checkpoint-id checkpoint)))
    checkpoint))

(defun che-ui--stamp-user-message (message)
  "Number MESSAGE with the turn it opens.

The question and every step it goes on to produce share this number, which
is what lets the display group them instead of guessing from position."
  (che-transcript-stamp
   message
   :turn (1+ (seq-count (lambda (m) (eq (che-message-role m) :user))
                        (che-session-messages che--current-session)))
   :category 'user))

(defun che-ui--incorporate-active-agent
    (content &optional content-parts model-target metadata)
  "Admit CONTENT at the active Run's selected Incorporation Point."
  (let* ((run che-ui--active-agent-run)
         (model-target (or model-target che-ui--submitted-model-target))
         (point (che-agent-incorporation-point run))
         (run-stage (che-agent-run-state-run-stage run))
         (metadata (plist-put (copy-tree metadata)
                              :incorporation-run-id
                              (che-agent-run-state-run-id run)))
         (metadata (plist-put metadata :run-stage run-stage))
         (metadata (plist-put metadata :incorporation-point point))
         (_admission
          (che-ui--ensure-admission
           content content-parts metadata
           :action 'incorporation :model-dispatch-p t
           :send-mode 'incorporate :model-target model-target))
         (message-metadata
          (che-ui--admission-message-metadata
           (let ((value (copy-tree metadata)))
             (when model-target
               (setq value
                     (plist-put value :model-provider
                                (che-model-target-provider model-target)))
               (setq value
                     (plist-put value :model-name
                                (che-model-target-model model-target))))
             value)))
         (user-msg (make-che-message
                    :id (or (and che-ui--submitted-input-entry
                                 (che-user-input-entry-message-id
                                  che-ui--submitted-input-entry))
                            (che-session-new-message-id))
                    :role :user
                    :content content
                    :content-parts
                    (che-content-parts-with-text content-parts content)
                    :metadata message-metadata
                    :timestamp (current-time)))
         (event (che-ui--prompt-event
                 'user-prompt-submitted user-msg nil 'incorporation))
         (outcome (che-event-publish event))
         (user-msg (che-event-subject event)))
    (if (not (and (che-event-allowed-p outcome)
                  (che-message-p user-msg)))
        (progn
          (che-ui--transition-admission
           'refused 'rejected
           (or (plist-get outcome :reason)
               "runtime policy returned an invalid message"))
          (message
           (che-i18n 'message-blocked "Message blocked: %s")
           (or (plist-get outcome :reason)
               "runtime policy returned an invalid message")))
      (setf (che-message-metadata user-msg)
            (che-ui--admission-message-metadata
             (che-message-metadata user-msg)))
      (che-ui--transition-admission
       'incorporating nil "persisted until the selected incorporation point")
      (che-ui--reconcile-submitted-plan-tail)
      (setq che-ui--pending-incorporations
            (append che-ui--pending-incorporations (list user-msg)))
      (when (and (eq (plist-get point :kind) 'next-step)
                 model-target
                 (not
                  (che-model-selection-target-equal-p
                   model-target
                   (make-che-model-target
                    :provider (che-agent-run-state-provider
                               che-ui--active-agent-run)
                    :model (che-agent-run-state-model
                            che-ui--active-agent-run)))))
        (che-ui--request-model-switch model-target 'message))
      (che-agent-incorporate run user-msg point)
      (che-ui--render-live-region)
      (message "%s" (che-i18n 'message-queued
                            "Message accepted into the active work.")))))

;;; Staging: several editable drafts, one turn
;;
;; Writing a request in one go is not how a request arrives.  It arrives
;; as `also check X', `and the file is at Y' -- each of which, sent on its
;; own, spends a whole turn on a fragment and gets an answer to the
;; fragment.  Staging keeps those drafts inert until an explicit send.
;;
;; They are joined into a single user message rather than sent as several,
;; because consecutive messages in the same role are not something every
;; provider accepts, and a batching feature that works on some models is
;; worse than one that reads slightly less faithfully on all of them.

(defun che-ui--stage-items (&optional session)
  "Return structured staged items in SESSION, in display order."
  (when-let ((session (or session che--current-session)))
    (let ((stored (che-session-metadata-get session :che-ui-staged-messages)))
      (che-message-stage-items-from-json stored))))

(defun che-ui--stage-entries (&optional session)
  "Return the staged text projection in SESSION, in display order."
  (che-message-stage-texts (che-ui--stage-items session)))

(defun che-ui--stage-length (&optional session)
  "Return how many inert drafts are staged in SESSION."
  (length (che-ui--stage-entries session)))

(defun che-ui--set-stage (entries)
  "Make ENTRIES the staged drafts of the current session."
  (che-ui--session-metadata-set
   :che-ui-staged-messages
   (che-message-stage-items-to-json
    (che-message-stage-items-from-json entries)))
  (che-ui--render-status-line))

(defun che-ui--stage-next-original-order (items)
  "Return and reserve the next original order after ITEMS."
  (let* ((stored (che-ui--session-metadata-get
                  :che-ui-staged-message-next-order))
         (next (max (if (integerp stored) stored 1)
                    (che-message-stage-next-original-order items))))
    (che-ui--session-metadata-set
     :che-ui-staged-message-next-order (1+ next))
    next))

(defun che-ui--stage-new-item (text &optional content-parts)
  "Return a new staged item holding TEXT and CONTENT-PARTS."
  (let ((items (che-ui--stage-items)))
    (che-message-stage-create
     text (che-ui--stage-next-original-order items) content-parts 'che-ui)))

(defun che-ui--stage-position (text)
  "Read a positive one-based stage position from TEXT."
  (let ((position (and (string-match-p "\\`[0-9]+\\'" text)
                       (string-to-number text))))
    (unless (and position (> position 0))
      (user-error "Stage position must be a positive number: %s" text))
    position))

(defun che-ui--stage-add (text &optional content-parts)
  "Append TEXT and CONTENT-PARTS as one structured staged item."
  (let* ((items (che-ui--stage-items))
         (item (che-ui--stage-new-item text content-parts))
         (updated (append items (list item))))
    (che-ui--set-stage updated)
    (setq che-ui--send-content-parts-consumed (and content-parts t))
    (che-event-publish
     (che-ui--prompt-event
      'user-prompt-staged text (length updated) 'session))
    (che-ui--insert-system-message
     (che-i18n 'stage-added
                "Staged %d: %s  (/send to send, /stage to review)"
                (length updated) text))))

(defun che-ui--stage-edit (position text)
  "Replace the staged text at POSITION with TEXT."
  (che-ui--set-stage
   (che-message-stage-edit (che-ui--stage-items) position text))
  (che-ui--insert-system-message
   (che-i18n 'stage-edited "Edited staged item %d: %s" position text)))

(defun che-ui--stage-move (from-position to-position)
  "Move staged item FROM-POSITION to TO-POSITION."
  (che-ui--set-stage
   (che-message-stage-move
    (che-ui--stage-items) from-position to-position))
  (che-ui--insert-system-message
   (che-i18n 'stage-moved "Moved staged item %d to %d."
              from-position to-position)))

(defun che-ui--stage-recall (position)
  "Remove staged item at POSITION and restore it to the input area."
  (let* ((removed (che-message-stage-remove
                   (che-ui--stage-items) position))
         (item (car removed)))
    (che-ui--set-stage (cdr removed))
    (setq che-ui--pending-content-parts
          (append (che-message-stage-item-content-parts item)
                  che-ui--pending-content-parts))
    (che-ui--set-input-text (che-message-stage-item-text item))
    (che-ui--refresh-attachment-prompt)
    (che-ui--insert-system-message
     (che-i18n 'stage-recalled "Recalled staged item %d to the input."
                position))))

(defun che-ui--stage-drop (request)
  "Drop the staged position named by REQUEST, the last, or all."
  (let ((items (che-ui--stage-items))
        (request (downcase (che-command-fold-name request))))
    (cond
     ((null items)
      (che-ui--insert-system-message
       (che-i18n 'stage-empty
                  "Nothing staged. /stage <draft> keeps input until explicit send.")))
     ((member request '("all" "*"))
      (che-ui--set-stage nil)
      (che-ui--insert-system-message
       (che-i18n 'stage-dropped-all "Dropped all %d staged drafts."
                  (length items))))
     (t
      (let* ((position (if (string-empty-p request)
                           (length items)
                         (che-ui--stage-position request)))
             (removed (che-message-stage-remove items position)))
        (che-ui--set-stage (cdr removed))
        (che-ui--insert-system-message
         (che-i18n 'stage-dropped "Dropped: %s"
                    (che-message-stage-item-text (car removed)))))))))

(defun che-ui--command-stage (arg)
  "Stage ARG, or edit, move, recall, or list staged items."
  (let* ((note (string-trim (or arg "")))
         (has-operation
          (string-match
           "\\`\\([^[:space:]]+\\)\\(?:[[:space:]]+\\(.*\\)\\)?\\'"
           note))
         (operation
          (and has-operation
               (downcase (che-command-fold-name (match-string 1 note)))))
         (operand (or (and has-operation (match-string 2 note)) "")))
    (cond
     ((string-empty-p note)
      (che-ui--report-stage))
     ((and (string= operation "add") (not (string-empty-p operand)))
      (che-ui--stage-add operand che-ui--send-content-parts))
     ((and (string= operation "edit")
           (string-match "\\`\\([0-9]+\\)[[:space:]]+\\(.+\\)\\'" operand))
      (che-ui--stage-edit
       (che-ui--stage-position (match-string 1 operand))
       (match-string 2 operand)))
     ((and (string= operation "move")
           (string-match "\\`\\([0-9]+\\)[[:space:]]+\\([0-9]+\\)\\'" operand))
      (che-ui--stage-move
       (che-ui--stage-position (match-string 1 operand))
       (che-ui--stage-position (match-string 2 operand))))
     ((and (string= operation "recall")
           (string-match "\\`\\([0-9]+\\)\\'" operand))
      (che-ui--stage-recall
       (che-ui--stage-position (match-string 1 operand))))
     ((and (string= operation "drop")
           (or (string-empty-p operand)
               (string-match-p "\\`[^[:space:]]+\\'" operand)))
      (che-ui--stage-drop operand))
     ((and (string= operation "clear") (string-empty-p operand))
      (che-ui--stage-drop "all"))
     ((member operation '("add" "edit" "move" "recall" "drop" "clear"))
      (user-error
       "Usage: /stage add TEXT | edit N TEXT | move N M | recall N | drop [N|all] | clear"))
     (t
      (che-ui--stage-add note che-ui--send-content-parts)))))

(defun che-ui--report-stage ()
  "Say what is staged, and how to send or discard it."
  (let ((items (che-ui--stage-items)))
    (che-ui--insert-system-message
     (if (null items)
         (che-i18n 'stage-empty
                    "Nothing staged. /stage <draft> keeps input until explicit send.")
       (concat (che-i18n 'stage-heading "Staged (%d), /send to send:"
                          (length items))
               "\n"
               (string-join
                (seq-map-indexed
                 (lambda (item index)
                   (let ((created (che-message-stage-item-created-at item)))
                     (format "  %d. [id %s, original %d%s] %s"
                             (1+ index)
                             (substring
                              (che-message-stage-item-id item)
                              0 (min 18 (length
                                         (che-message-stage-item-id item))))
                             (che-message-stage-item-original-order item)
                             (if (> created 0)
                                 (format ", %s"
                                         (format-time-string
                                          "%H:%M:%S"
                                          (seconds-to-time (/ created 1000.0))))
                               "")
                             (che-message-stage-item-text item))))
                 items)
                "\n"))))))

(defun che-ui--send-stage (arg)
  "Send the staged drafts as one turn, appending ARG when given."
  (let* ((extra (string-trim (or arg "")))
         (items (append (che-ui--stage-items)
                        (and (not (string-empty-p extra))
                             (list (che-ui--stage-new-item
                                    extra che-ui--send-content-parts))))))
    (if (null items)
      (message "%s"
               (che-i18n 'send-usage
                          "Usage: /send <message>, or /send alone to send staged drafts."))
      ;; A staged batch is a new user turn.  If another run owns the
      ;; executor, it waits in the runtime queue instead of being incorporated
      ;; into that run or starting concurrently.
      (che-ui--send-in-mode
       (che-message-stage-joined-text items)
       'queue
       (che-message-stage-content-parts items)
       (che-message-stage-batch-metadata items)))))

(defun che-ui--attach-active-agent-run (operation)
  "Attach this buffer to a durable run for control OPERATION."
  (let* ((session che--current-session)
         (record (and session (che-run-intervention-active session))))
    (unless (and record (memq (che-run-intervention-state record)
                              '(paused held)))
      (user-error "No paused or held Agent run is available in this buffer"))
    (unless (memq operation '(resume stop))
      (user-error "The recovered Agent run is already %s"
                  (che-run-intervention-state record)))
    (let* ((context (che-run-intervention-execution-context record))
           (provider
            (intern (che-run-intervention-execution-context-get
                     context 'provider)))
           (model (che-run-intervention-execution-context-get context 'model))
           (transport
            (intern (che-run-intervention-execution-context-get
                     context 'transport)))
           (ui-buffer (current-buffer))
           (assistant-start che-ui--live-start)
           forward
           (run
            (che-agent-attach
             (list
              :session session
              :run-id (che-run-intervention-run-id record)
              :followup-fn (che-ui--goal-followup-function session)
              :on-event (lambda (event)
                          (when forward (funcall forward event)))))))
      (setq che-ui--active-agent-run run)
      (setq che-ui--live-response-content ""
            che-ui--live-reasoning-content ""
            che-ui--live-trailers nil
            che-ui--last-render nil)
      (let ((request-id
             (and (eq operation 'resume)
                  (che-ui--begin-request session provider model transport))))
        (setq forward
              (che-ui--make-agent-event-handler
               session ui-buffer assistant-start request-id
               provider model)))
      run)))

(defun che-ui--active-run-or-error (&optional operation)
  "Return this buffer's live Agent run, attaching for OPERATION when safe."
  (unless (che-agent-active-p che-ui--active-agent-run)
    (setq che-ui--active-agent-run
          (che-ui--attach-active-agent-run operation)))
  che-ui--active-agent-run)

(defun che-ui--record-run-control-message (operation record &optional session ui-buffer)
  "Persist and render the accepted run control OPERATION for RECORD."
  (let* ((state (and (che-run-intervention-p record)
                     (che-run-intervention-state record)))
         (run-id (and (che-run-intervention-p record)
                      (che-run-intervention-run-id record)))
         (restart-classification
          (and (che-run-intervention-p record)
               (che-run-intervention-restart-classification record)))
         (content
          (format "Run control accepted: %s%s%s"
                  operation
                  (if state (format " [%s]" state) "")
                  (if restart-classification
                      (format "; reconciliation required: %s"
                              restart-classification)
                    "")))
         (message
          (che-transcript-stamp
           (make-che-message
            :id (che-session-new-message-id "run-control")
            :role :system
            :content content
            :timestamp (current-time)
            :metadata (list :run-control operation
                            :run-id run-id
                            :state state
                            :restart-classification restart-classification))
           :category 'command-reply)))
    (let ((session (or session che--current-session))
          (buffer (or ui-buffer (current-buffer))))
      (che-session-append-messages-async
       session (list message)
       (lambda (&rest _settled)
         (when (buffer-live-p buffer)
           (with-current-buffer buffer
             (when (eq session che--current-session)
               (che-ui--redraw-conversation)))))))))

(defun che-ui--run-control (operation)
  "Apply OPERATION and record acceptance only from committed Agent authority."
  (let* ((run (che-ui--active-run-or-error operation))
         (buffer (current-buffer))
         (session che--current-session)
         (confirmed
          (lambda (record)
            ;; The accepted control belongs to its Session even when the UI
            ;; was closed or switched while the commit was pending.
            (che-ui--record-run-control-message operation record session buffer))))
    (pcase operation
      ('pause (che-agent-pause run nil confirmed))
      ('hold (che-agent-hold run nil confirmed))
      ('resume (che-agent-resume run nil confirmed))
      ('stop (che-agent-stop run 'user-force-stop nil confirmed))
      (_ (error "Unknown run control: %S" operation)))))

(defun che-ui--require-empty-control-argument (command arg)
  "Reject nonempty ARG for run control COMMAND."
  (unless (string-empty-p (string-trim (or arg "")))
    (user-error "Usage: /%s" command)))

(defun che-ui--command-pause (arg)
  "Request a pause at the next safe boundary; ARG must be empty."
  (che-ui--require-empty-control-argument "pause" arg)
  (che-ui--run-control 'pause))

(defun che-ui--command-hold (arg)
  "Hold immediately before the next model request; ARG must be empty."
  (che-ui--require-empty-control-argument "hold" arg)
  (che-ui--run-control 'hold))

(defun che-ui--command-resume (arg)
  "Resume a paused or held run; ARG must be empty."
  (che-ui--require-empty-control-argument "resume" arg)
  (che-ui--run-control 'resume))

(defun che-ui--command-stop (arg)
  "Force-stop the live Agent run; ARG must be empty."
  (che-ui--require-empty-control-argument "stop" arg)
  (che-ui--run-control 'stop))

(defun che-ui--command-cancel (arg)
  "Force-stop an Agent run, or cancel a direct request; ARG must be empty."
  (che-ui--require-empty-control-argument "cancel" arg)
  (che-ui--cancel-shell-jobs)
  (if (che-agent-active-p che-ui--active-agent-run)
      (che-ui--run-control 'stop)
    (che-ui-cancel-response)
    (message "%s" (che-i18n 'request-cancelled "Request cancelled."))))

;;;###autoload
(defun che-pause ()
  "Pause the current Agent run at its next safe boundary."
  (interactive)
  (che-ui--run-control 'pause))

;;;###autoload
(defun che-hold ()
  "Hold the current Agent run before its next model request."
  (interactive)
  (che-ui--run-control 'hold))

;;;###autoload
(defun che-resume ()
  "Resume the current paused or held Agent run."
  (interactive)
  (che-ui--run-control 'resume))

;;;###autoload
(defun che-stop ()
  "Force-stop the current Agent run."
  (interactive)
  (che-ui--run-control 'stop))

(defun che-ui-stop-run-from-shelf (_event)
  "Force-stop the live Agent run from the Run shelf action."
  (interactive "e")
  (save-excursion
    (che-ui--run-control 'stop)))

(defun che-ui--command-model (arg)
  "Request the model target named by ARG at the next request boundary."
  (let ((target (or (che-ui--resolve-model-target arg)
                    (che-ui--read-model-target))))
    (when target
      (che-ui--request-model-switch target 'command)
      (message "Model switch pending: %s/%s"
               (che-model-target-provider target)
               (che-model-target-model target)))))

(defun che-ui--system-prompt-status (session)
  "Return a compact custom system prompt status for SESSION."
  (let ((content (che-system-prompt-current session)))
    (format "Custom system prompt: %s. Source: %s"
            (if content
                (format "loaded (%d characters)" (length content))
              "not configured")
            (or (che-system-prompt-file-path session) "no stable root"))))

(defun che-ui--command-system-prompt (arg)
  "Inspect, reload or edit the custom system prompt selected by ARG."
  (let ((action (downcase (che-command-fold-name (or arg "")))))
    (pcase action
      ((or "" "status")
       (che-ui--insert-system-message
        (che-ui--system-prompt-status che--current-session)))
      ("reload"
       (che-system-prompt-reload che--current-session)
       (che-ui--insert-system-message
        (concat (che-ui--system-prompt-status che--current-session)
                "; the new snapshot applies at the next request boundary.")))
      ("edit"
       (che-system-prompt-edit che--current-session))
      (_
       (user-error "Usage: /system-prompt status | reload | edit")))))

(defun che-ui--ollama-result-callback (buffer)
  "Return a callback that writes an Ollama result into chat BUFFER."
  (lambda (text)
    (if (not (buffer-live-p buffer))
        (message "%s" text)
      (with-current-buffer buffer
        (che-ui--insert-system-message text)
        (che-ui--render-input-prompt)))))

(defun che-ui--command-ollama (arg)
  "Manage the explicit Ollama runtime according to ARG."
  (let* ((action (downcase (string-trim (or arg ""))))
         (callback (che-ui--ollama-result-callback (current-buffer))))
    (pcase action
      ((or "" "status")
       (message "Checking Ollama runtime...")
       (che-ollama-status callback))
      ("launch"
       (message "Checking Ollama ownership before launch...")
       (che-ollama-launch callback))
      ("stop"
       (message "Checking Ollama ownership before stop...")
       (che-ollama-stop callback))
      (_
       (che-ui--insert-system-message
        "Usage: /ollama launch | status | stop")))))

(defun che-ui--command-shell (arg)
  "Run ARG as a shell command."
  (if (string-empty-p arg)
      (message "%s" (che-i18n 'shell-usage "Usage: !<command>"))
    (che-ui--handle-shell-command arg)))

(defun che-ui--repl-status-text (session)
  "Return a compact status report for REPL SESSION."
  (if (not session)
      "No REPL is selected. Use /repl start shell or /repl start clojure."
    (format "REPL %s #%d [%s]\n%s"
            (che-repl-session-adapter-id session)
            (che-repl-session-generation session)
            (che-repl-session-status session)
            (che-repl-session-directory session))))

(defun che-ui--repl-result-observer (buffer che-session-id)
  "Return a bounded result observer for BUFFER and CHAT-SESSION-ID."
  (lambda (status value transaction)
    (when (buffer-live-p buffer)
      (with-current-buffer buffer
        (when (and che--current-session
                   (equal (che-session-id che--current-session)
                          che-session-id))
          (let* ((repl (che-repl-for-che-session che--current-session))
                 (adapter (and repl (che-repl-session-adapter-id repl)))
                 (generation (and repl (che-repl-session-generation repl)))
                 (text (string-trim-right (or value ""))))
            (che-ui--insert-system-message
             (format "REPL %s #%s [%s] %s%s"
                     (or adapter "closed") (or generation "-") status
                     (che-repl-transaction-id transaction)
                     (if (string-empty-p text)
                         ""
                       (format "\n%s" (che-ui--repl-fenced-text text)))))
            (che-ui--render-input-prompt)))))))

(defun che-ui--repl-fenced-text (text)
  "Return TEXT in a Markdown fence that cannot be closed by its contents."
  (let ((longest 0)
        (current 0))
    (dotimes (index (length text))
      (if (eq (aref text index) ?`)
          (setq current (1+ current)
                longest (max longest current))
        (setq current 0)))
    (let ((fence (make-string (max 3 (1+ longest)) ?`)))
      (format "%stext\n%s\n%s" fence text fence))))

(defun che-ui--repl-eval (code)
  "Queue CODE in the current session's selected REPL."
  (let ((repl (and che--current-session
                   (che-repl-for-che-session che--current-session))))
    (unless repl
      (user-error "No REPL is selected; use /repl start shell or /repl start clojure"))
    (when (string-empty-p (string-trim code))
      (user-error "REPL input is empty"))
    (che-repl-eval
     repl code
     (che-ui--repl-result-observer (current-buffer)
                                    (che-session-id che--current-session)))
    (message "REPL input queued: %s" (che-repl-session-adapter-id repl))))

(defun che-ui--repl-split-request (arg)
  "Return (ACTION . REST) parsed from REPL command ARG."
  (let ((trimmed (string-trim (or arg ""))))
    (if (string-empty-p trimmed)
        (cons "" "")
      (if (string-match "\\`\\([^[:space:]]+\\)\\(?:[[:space:]]+\\(.*\\)\\)?\\'"
                        trimmed)
          (cons (downcase (match-string 1 trimmed))
                (or (match-string 2 trimmed) ""))
        (cons trimmed "")))))

(defun che-ui--command-repl (arg)
  "Manage or evaluate the current session's persistent REPL using ARG."
  (if che-ui--input-was-typed
      (che-ui--repl-eval arg)
    (pcase-let* ((`(,action . ,rest) (che-ui--repl-split-request arg))
                 (session (and che--current-session
                               (che-repl-for-che-session
                                che--current-session))))
      (pcase action
        ("start"
         (when session
           (user-error "A REPL is already selected; close it before starting another"))
         (let* ((name (if (string-empty-p rest) "shell" (string-trim rest)))
                (adapter (intern-soft name))
                (directory (or (che-session-working-directory
                                che--current-session)
                               default-directory)))
           (unless (and adapter (memq adapter (che-repl-adapter-ids)))
             (user-error "Unavailable REPL adapter: %s" name))
           (setq session (che-repl-start che--current-session adapter directory))
           (che-ui--set-default-command "repl")
           (che-ui--render-default-command)
           (che-ui--insert-system-message (che-ui--repl-status-text session))))
        ("eval" (che-ui--repl-eval rest))
        ("interrupt"
         (unless session (user-error "No REPL is selected"))
         (che-repl-interrupt session "interrupted by developer")
         (che-ui--insert-system-message (che-ui--repl-status-text session))
         (che-ui--render-input-prompt))
        ("reset"
         (unless session (user-error "No REPL is selected"))
         (che-repl-reset session)
         (che-ui--insert-system-message (che-ui--repl-status-text session))
         (che-ui--render-input-prompt))
        ("close"
         (unless session (user-error "No REPL is selected"))
         (che-repl-close session)
         (when (equal (che-ui-default-command) "repl")
           (che-ui--set-default-command nil)
           (che-ui--render-default-command))
         (che-ui--insert-system-message "REPL closed."))
        ((or "status" "")
         (che-ui--insert-system-message (che-ui--repl-status-text session)))
        ("adapters"
         (che-ui--insert-system-message
          (format "REPL adapters: %s"
                  (mapconcat #'symbol-name (che-repl-adapter-ids) ", "))))
        ("list"
         (che-ui--insert-system-message
          (if session (che-ui--repl-status-text session)
            "No REPL is selected.")))
        (_
         (user-error
          "Usage: /repl start ADAPTER | eval CODE | interrupt | reset | status | adapters | close"))))))

;; ------------------------------------------------------------------
;; Sending while something is already running
;; ------------------------------------------------------------------

;; Pressing return during a run had one meaning, and it was never chosen:
;; the input was injected into the run in progress.  That is right when the
;; user is adding to what they asked, wrong when they want the current job
;; finished first, and worst when they have changed their mind -- the model
;; carries on with a task that has been withdrawn.  So three meanings, and
;; the user picks.  Spec 010.

(defun che-ui-send-mode ()
  "Return the mode in force for this buffer."
  (or che-ui--send-mode che-send-default-mode))

(defun che-ui--send-mode-name (mode)
  "Return MODE as it is written in a command."
  (symbol-name mode))

(defun che-ui--split-send-mode (arg)
  "Return (MODE . REST) for ARG, or nil when it names no mode.

Only the first word, and only when it is exactly a mode name."
  (let* ((trimmed (string-trim arg))
         (space (string-match-p "[ \t\n]" trimmed))
         (head (if space (substring trimmed 0 space) trimmed))
         (rest (if space (string-trim (substring trimmed space)) "")))
    (when-let ((mode (car (member (intern-soft (downcase head))
                                  che-ui-send-modes))))
      (cons mode rest))))

(defun che-ui--command-send (arg)
  "Send ARG to the model, including staged drafts when they exist.

This is the name of what plain input has always done: recorded in the
session, answered by a run that may reason and use tools over several
steps.  It needed a name so that auto has somewhere to return to, and so
that the main way of using the surface is not the only thing on it with
no name.

ARG may begin with a mode name, which applies to this message, or consist
of one, which changes the mode for later ones."
  (let ((split (and (not che-ui--input-was-typed)
                    (che-ui--split-send-mode arg))))
    (cond
     ;; Staging owns the entire next explicit send.  Its batch is a new
     ;; turn and automatically waits behind an active run, so mode words
     ;; here are ordinary closing text rather than a second control plane.
     ((che-ui--stage-items)
      (che-ui--send-stage arg))
     ((and split (string-empty-p (cdr split)))
      (che-ui--set-send-mode (car split)))
     (split
      (che-ui--send-in-mode (cdr split) (car split)))
     ((string-empty-p arg)
      (message "%s" (che-i18n 'send-usage
                               "Usage: /send <message>, or /send alone to send staged drafts.")))
     (t (che-ui--send-in-mode arg (che-ui-send-mode))))))

(defun che-ui--deadline-argument (arg)
  "Return structured deadline and message from ARG, or signal a user error."
  (let* ((trimmed (string-trim arg))
         (space (string-match-p "[[:space:]]" trimmed))
         (deadline (and space (substring trimmed 0 space)))
         (message-text (and space (string-trim (substring trimmed space)))))
    (unless (and deadline message-text (not (string-empty-p message-text)))
      (user-error "%s" (che-i18n
                         'deadline-usage
                         "Usage: /deadline <RFC3339 time with zone> <message>")))
    (condition-case nil
        (che-requirement-parse-deadline deadline)
      (che-requirement-invalid
       (user-error "%s" (che-i18n
                          'deadline-invalid
                          "Deadline must be a valid RFC3339 time with Z or a numeric offset"))))
    (cons deadline message-text)))

(defun che-ui--command-deadline (arg)
  "Send ARG with a trusted absolute deadline without cancelling atomic work."
  (pcase-let ((`(,deadline . ,message-text)
               (che-ui--deadline-argument arg)))
    (che-ui--send-in-mode
     message-text 'queue nil (list :deadline-text deadline))))

(defun che-ui--set-send-mode (mode)
  "Make MODE what pressing return during a run does in this buffer."
  (setq che-ui--send-mode mode)
  (force-mode-line-update)
  (message (che-i18n 'send-mode-set "Sending during a run now: %s")
           (che-ui--send-mode-name mode)))

(defun che-ui--send-in-mode (content mode &optional content-parts metadata)
  "Send CONTENT, handling a run already in progress according to MODE.

With nothing running the three modes are the same thing, because there is
nothing to incorporate into, wait for, or interrupt."
  (if (not che-ui--admission-boundary-active)
      (let ((che-ui--admission-boundary-active t)
            (che-ui--submitted-input-entry nil)
            (che-ui--submitted-requirement nil)
            (che-ui--submitted-raw-text content)
            (che-ui--submitted-command-name nil)
            (che-ui--submitted-model-target nil)
            (che-ui--submitted-model-dispatch-p t)
            (che-ui--submitted-action 'send))
        (che-ui--send-in-mode content mode content-parts metadata))
    (let* ((parts (or content-parts che-ui--send-content-parts))
           (active (or (che-ui--pending-user-turn-p)
                       (che-agent-active-p che-ui--active-agent-run)))
           (effective-mode (if (che-ui--pending-user-turn-p) 'queue mode))
           (metadata
            (if (and active (eq effective-mode 'incorporate))
                (let* ((run che-ui--active-agent-run)
                       (value
                        (plist-put
                         (copy-tree metadata) :incorporation-run-id
                         (che-agent-run-state-run-id run)))
                       (value
                        (plist-put value :run-stage
                                   (che-agent-run-state-run-stage run))))
                  (plist-put value :incorporation-point
                             (che-agent-incorporation-point run)))
              metadata))
           (che-ui--submitted-model-target
            (and che--current-session
                 (che-model-selection-prepared che--current-session))))
    (che-ui--ensure-admission
     content parts metadata
     :action (cond (che-ui--submitted-command-name 'command)
                   ((and active (eq effective-mode 'incorporate)) 'incorporation)
                   (t 'send))
     :model-dispatch-p t :send-mode effective-mode
     :model-target che-ui--submitted-model-target)
    (cond
     ((not active)
      (che-ui--send-user-message content parts metadata))
     ((eq effective-mode 'queue)
      (che-ui--queue-send content parts metadata))
     ((eq effective-mode 'interrupt)
      (che-ui--interrupt-with content parts nil metadata))
     (t (che-ui--incorporate-active-agent
         content parts che-ui--submitted-model-target metadata))))))

(defun che-ui--programmatic-submit (raw-text dispatch)
  "Run DISPATCH through one API admission boundary for RAW-TEXT.

Return the durable `che-user-input-entry' produced by the operation.  The
caller has already validated the operation, so a missing entry is an invariant
failure rather than an echo-area-only result."
  (let ((che-ui--send-content-parts nil)
        (che-ui--send-content-parts-consumed nil)
        (che-ui--submitted-input-entry nil)
        (che-ui--submitted-requirement nil)
        (che-ui--submitted-raw-text raw-text)
        (che-ui--submitted-command-name nil)
        (che-ui--submitted-model-target nil)
        (che-ui--submitted-model-dispatch-p nil)
        (che-ui--submitted-action nil)
        (che-ui--submitted-source-surface "emacs-api")
        (che-ui--admission-boundary-active t))
    (condition-case err
        (progn
          (che-input-history-add raw-text)
          (che-input-history-reset-position)
          (funcall dispatch)
          (when che-ui--submitted-input-entry
            (cond
             ((not che-ui--submitted-model-dispatch-p)
              (che-ui--transition-admission
               (if (eq che-ui--submitted-action 'stage) 'staged 'executed)
               'completed "local command completed"))
             ((eq che-ui--submitted-action 'quick)
              (che-ui--transition-admission
               'executed nil "direct model request started"))))
          (or che-ui--submitted-input-entry
              (error "Programmatic submission produced no durable input")))
      (error
       (when che-ui--submitted-input-entry
         (che-ui--transition-admission
          'failed 'rejected (error-message-string err)))
       (signal (car err) (cdr err))))))

(defun che-ui-submit-message (text &optional mode content-parts)
  "Submit TEXT and CONTENT-PARTS through the canonical send MODE.

This entry is for Emacs Lisp callers.  It leaves the visible input draft and
staged attachments untouched and returns a durable `che-user-input-entry'."
  (unless che--current-session
    (user-error "No active chat session"))
  (unless (stringp text)
    (user-error "Message text must be a string"))
  (let* ((raw-text text)
         (content (string-trim text))
         (mode (or mode (che-ui-send-mode))))
    (unless (memq mode che-ui-send-modes)
      (user-error "Unknown send mode: %s" mode))
    (when (and (string-empty-p content) (null content-parts))
      (user-error "%s" (che-i18n 'empty-message "Cannot send empty message")))
    (when (and (che-ui--response-active-p)
               (not (che-agent-active-p che-ui--active-agent-run)))
      (user-error "%s"
                  (che-i18n
                   'request-in-progress
                   "A response is already in progress. Cancel it before sending another message.")))
    (let ((che-ui--send-content-parts content-parts))
      (che-ui--programmatic-submit
       raw-text
       (lambda ()
         (che-ui--send-in-mode content mode content-parts))))))

(defun che-ui-submit-command (command)
  "Submit slash COMMAND through the canonical command registry.

COMMAND may omit its leading slash.  Unknown commands are rejected instead of
being converted into model prose.  Return the durable user-input entry."
  (unless che--current-session
    (user-error "No active chat session"))
  (unless (and (stringp command)
               (not (string-empty-p (string-trim command))))
    (user-error "Command must be a nonempty string"))
  (let* ((trimmed (string-trim command))
         (text (if (string-prefix-p "/" trimmed)
                   trimmed
                 (concat "/" trimmed)))
         (parsed (che-command-parse text))
         (handler (and (eq (plist-get parsed :kind) 'slash)
                       (che-ui--command-handler
                        (plist-get parsed :name))))
         (control (and handler (che-ui--control-command parsed))))
    (unless handler
      (user-error "Unknown chat command: %s" command))
    (when (and (che-ui--response-active-p)
               (not (che-agent-active-p che-ui--active-agent-run))
               (not control))
      (user-error "%s"
                  (che-i18n
                   'request-in-progress
                   "A response is already in progress. Cancel it before sending another message.")))
    (che-ui--programmatic-submit
     text
     (lambda ()
       (che-ui--admit-command parsed nil)
       (che-ui--dispatch-command parsed)))))

(defun che-ui--draft (content parts &optional metadata model-target)
  "Return a queued draft for CONTENT, PARTS, METADATA and MODEL-TARGET."
  (list :text content :parts parts :metadata metadata :model-target model-target))

(defun che-ui--draft-text (draft)
  "Return DRAFT text."
  (or (plist-get draft :text) ""))

(defun che-ui--draft-parts (draft)
  "Return DRAFT typed parts."
  (plist-get draft :parts))

(defun che-ui--draft-metadata (draft)
  "Return DRAFT message metadata."
  (plist-get draft :metadata))

(defun che-ui--draft-model-target (draft)
  "Return the immutable model target captured by DRAFT."
  (plist-get draft :model-target))

(defun che-ui--session-has-source-input-p (session input-id)
  "Return non-nil when SESSION already contains INPUT-ID as a user turn."
  (seq-some
   (lambda (message)
     (and (eq (che-message-role message) :user)
          (equal input-id
                 (plist-get (che-message-metadata message)
                            :source-input-id))))
   (che-session-messages session)))

(defun che-ui--message-from-incorporating-entry (entry)
  "Rebuild the pending message represented by user-input ENTRY."
  (let* ((metadata
          (che-ui--restore-dispatch-metadata
           (che-user-input-entry-dispatch-metadata entry)))
         (metadata (plist-put metadata :source-input-id
                              (che-user-input-entry-id entry))))
    (when-let ((provider (che-user-input-entry-model-provider entry)))
      (setq metadata (plist-put metadata :model-provider provider)))
    (when-let ((model (che-user-input-entry-model-name entry)))
      (setq metadata (plist-put metadata :model-name model)))
    (when-let ((intake-id (che-user-input-entry-intake-id entry)))
      (setq metadata (plist-put metadata :requirement-intake-id intake-id)))
    (make-che-message
     :id (che-user-input-entry-message-id entry)
     :role :user
     :content (che-user-input-entry-dispatch-text entry)
     :content-parts
     (che-content-parts-with-text
      (che-user-input-content-parts entry)
      (che-user-input-entry-dispatch-text entry))
     :metadata metadata
     :timestamp
     (seconds-to-time (/ (che-user-input-entry-received-at-ms entry) 1000.0)))))

(defun che-ui--successor-admission-value (record key)
  "Return KEY from Successor Run admission RECORD."
  (alist-get key record))

(defun che-ui--validate-successor-admission (record)
  "Validate and return the exact pending Successor Run admission RECORD."
  (when record
    (unless (and (listp record)
                 (equal (sort (mapcar #'car record)
                              (lambda (left right)
                                (string< (symbol-name left)
                                         (symbol-name right))))
                        (sort (copy-sequence che-ui--successor-admission-fields)
                              (lambda (left right)
                                (string< (symbol-name left)
                                         (symbol-name right)))))
                 (stringp (che-ui--successor-admission-value record 'batchId))
                 (stringp (che-ui--successor-admission-value record 'runId))
                 (stringp (che-ui--successor-admission-value record 'sourceRunId))
                 (let ((ids (append
                             (che-ui--successor-admission-value record 'inputIds)
                             nil)))
                   (and ids
                        (seq-every-p #'stringp ids)
                        (= (length ids)
                           (length (delete-dups (copy-sequence ids))))))
                 (numberp (che-ui--successor-admission-value record 'createdAtMs)))
      (error "Invalid durable Successor Run admission")))
  record)

(defun che-ui--successor-admission (session)
  "Return SESSION's validated pending Successor Run admission."
  (che-ui--validate-successor-admission
   (che-session-metadata-get
    session che-ui--successor-admission-metadata-key)))

(defun che-ui--successor-input-ids (messages)
  "Return the stable source Input IDs in ordered MESSAGES."
  (let ((ids
         (mapcar
          (lambda (message)
            (or (plist-get (che-message-metadata message) :source-input-id)
                (error "Successor Run Input lacks a stable source Input ID")))
          messages)))
    (unless (= (length ids) (length (delete-dups (copy-sequence ids))))
      (error "Successor Run admission contains duplicate Input IDs"))
    ids))

(defun che-ui--prepare-successor-admission (session messages)
  "Return a detached validated decision for MESSAGES, without publishing it."
  (let* ((input-ids (che-ui--successor-input-ids messages))
         (source-run-ids
          (delete-dups
           (mapcar
            (lambda (message)
              (or (plist-get (che-message-metadata message)
                             :incorporation-run-id)
                  (error "Successor Run Input lacks its source Run ID")))
            messages)))
         (_one-source
          (unless (= 1 (length source-run-ids))
            (error "One Successor Run batch must have one source Run")))
         (source-run-id (car source-run-ids))
         (existing (che-ui--successor-admission session)))
    (if existing
        (progn
          (unless (and (equal input-ids
                              (append
                               (che-ui--successor-admission-value
                                existing 'inputIds)
                               nil))
                       (equal source-run-id
                              (che-ui--successor-admission-value
                               existing 'sourceRunId)))
            (error "A different Successor Run admission is already pending"))
          (che-session-store--copy-detached existing))
      (let ((record
             `((batchId . ,(che-session-new-message-id
                            "incorporation-batch"))
               (runId . ,(che-session-new-message-id "agent-run"))
               (sourceRunId . ,source-run-id)
               (inputIds . ,(vconcat input-ids))
               (createdAtMs . ,(round (* 1000 (float-time)))))))
        (che-session-store--copy-detached
         (che-ui--validate-successor-admission record))))))

(defun che-ui--clear-successor-admission (session run-id)
  "Queue removal of SESSION's matching Successor Run decision after ACK."
  (let* ((store (che-session-storage session))
         (head (che-session--owned-predecessor store))
         (source (if head (plist-get (che-session-store-candidate-sealed head) :session) session))
         (record (che-ui--successor-admission source)))
    (when (and record
               (equal run-id (che-ui--successor-admission-value record 'runId)))
      (che-session-update-metadata-async
       session nil (list che-ui--successor-admission-metadata-key)))))

(defun che-ui--record-contains-incorporation-p (record input-id point)
  "Return non-nil when RECORD durably owns INPUT-ID at POINT."
  (when-let ((context (che-run-intervention-execution-context record)))
    (let* ((key (pcase (plist-get point :kind)
                  ('next-step 'incorporationQueue)
                  ('successor-run 'successorIncorporationQueue)
                  (_ (error "Invalid durable Incorporation Point: %S" point))))
           (messages (append
                      (che-run-intervention-execution-context-get context key)
                      nil)))
      (seq-some
       (lambda (message)
         (equal input-id
                (alist-get 'source-input-id
                           (alist-get 'metadata message))))
       messages))))

(defun che-ui--mark-incorporation-needs-attention (session entry reason)
  "Mark pending ENTRY in SESSION as uncertain for REASON."
  (unless (eq (che-user-input-entry-outcome entry) 'needs-attention)
    (setq entry
          (che-user-input-transition
           session (che-user-input-entry-id entry)
           (che-user-input-entry-revision entry) 'needs-attention)))
  (che-event-emit
   'incorporation-recovery-needs-attention
   :session-id (che-session-id session)
   :source 'ui
   :payload `((inputId . ,(che-user-input-entry-id entry))
              (reason . ,reason)))
  entry)

(defun che-ui--session-message-for-input (session input-id)
  "Return SESSION's canonical message sourced from INPUT-ID."
  (seq-find
   (lambda (message)
     (equal input-id
            (plist-get (che-message-metadata message) :source-input-id)))
   (che-session-messages session)))

(defun che-ui--successor-admission-messages (session record)
  "Reconstruct RECORD's ordered Successor Run messages in SESSION."
  (mapcar
   (lambda (input-id)
     (or (che-ui--session-message-for-input session input-id)
         (when-let ((entry (che-user-input-get session input-id)))
           (che-ui--message-from-incorporating-entry entry))
         (error "Successor Run admission references missing Input %s" input-id)))
   (append (che-ui--successor-admission-value record 'inputIds) nil)))

(defun che-ui--restore-pending-incorporations (session)
  "Restore immutable pending Incorporate projections for SESSION."
  (setq che-ui--pending-incorporations nil
        che-ui--recovered-successor-incorporations nil)
  (let* ((query (che-user-input-query
                 session :action 'incorporation :outcome 'incorporating
                 :limit che-user-input-hard-query-limit))
         (summaries (plist-get query :entries)))
    (when (> (or (plist-get query :omitted) 0) 0)
      (error "Pending incorporation count exceeds the bounded recovery limit"))
    (dolist (summary (reverse summaries))
      (let* ((entry (che-user-input-get session (plist-get summary :id)))
             (input-id (che-user-input-entry-id entry))
             (metadata (che-ui--restore-dispatch-metadata
                        (che-user-input-entry-dispatch-metadata entry)))
             (run-id (plist-get metadata :incorporation-run-id))
             (point (plist-get metadata :incorporation-point))
             (record (and run-id
                          (che-run-intervention-current session run-id))))
        (if (che-ui--session-has-source-input-p session input-id)
            (che-user-input-transition
             session input-id (che-user-input-entry-revision entry)
             'incorporated)
          (let ((message (che-ui--message-from-incorporating-entry entry)))
            (setq che-ui--pending-incorporations
                  (append che-ui--pending-incorporations (list message)))
            (cond
             ((null record)
              (che-ui--mark-incorporation-needs-attention
               session entry "source Run record is missing"))
             ((memq (che-run-intervention-state record)
                    che-run-intervention-terminal-states)
              (if (eq (plist-get point :kind) 'successor-run)
                  (setq che-ui--recovered-successor-incorporations
                        (append che-ui--recovered-successor-incorporations
                                (list message)))
                (che-ui--mark-incorporation-needs-attention
                 session entry
                 "current-Run consumption cannot be proven after termination")))
             ((not (che-ui--record-contains-incorporation-p
                    record input-id point))
              (che-ui--mark-incorporation-needs-attention
               session entry "source Run context does not own the Input")))))))
    (when-let ((admission (che-ui--successor-admission session)))
      (let* ((run-id (che-ui--successor-admission-value admission 'runId))
             (run-record (che-run-intervention-current session run-id)))
        (if run-record
            (che-ui--clear-successor-admission session run-id)
          (setq che-ui--recovered-successor-incorporations
                (che-ui--successor-admission-messages session admission)))))))

(defun che-ui--queued-draft-from-intake (session intake)
  "Reconstruct one queued draft in SESSION from durable INTAKE."
  (let* ((entry (che-user-input-get
                 session (che-requirement-intake-source-input-id intake))))
    (unless entry
      (signal 'che-user-input-not-found
              (list (che-requirement-intake-source-input-id intake))))
    (let* ((provider (che-user-input-entry-model-provider entry))
           (model (che-user-input-entry-model-name entry))
           (target (and provider model
                        (make-che-model-target
                         :provider provider :model model)))
           (metadata
            (che-ui--restore-dispatch-metadata
             (che-user-input-entry-dispatch-metadata entry)))
           (metadata
            (plist-put metadata :source-input-id
                       (che-user-input-entry-id entry)))
           (metadata
            (plist-put metadata :requirement-intake-id
                       (che-requirement-intake-id intake))))
      (che-ui--draft
       (che-user-input-entry-dispatch-text entry)
       (che-user-input-content-parts entry)
       metadata target))))

(defun che-ui--restore-queued-sends (session)
  "Restore SESSION's durable scheduled sends without duplicating turns."
  (setq che-ui--queued-sends nil)
  (dolist (intake (che-requirement-scheduled-queue session))
    (let ((input-id (che-requirement-intake-source-input-id intake)))
      (if (che-ui--session-has-source-input-p session input-id)
          (progn
            (che-requirement-transition
             session (che-requirement-intake-id intake)
             (che-requirement-intake-revision intake) 'active
             :rationale "canonical user turn recovered after restart")
            (when-let ((entry (che-user-input-get session input-id)))
              (unless (eq (che-user-input-entry-outcome entry) 'executed)
                (che-user-input-transition
                 session input-id (che-user-input-entry-revision entry)
                 'executed))))
        (setq che-ui--queued-sends
              (append che-ui--queued-sends
                      (list (che-ui--queued-draft-from-intake
                             session intake))))))))

(defun che-ui--queue-send (content &optional content-parts metadata model-target)
  "Hold CONTENT, CONTENT-PARTS, METADATA and MODEL-TARGET until later."
  (let* ((target (or model-target che-ui--submitted-model-target))
         (_admission
          (che-ui--ensure-admission
           content content-parts metadata :action 'send :model-dispatch-p t
           :send-mode 'queue :model-target target))
         (metadata (che-ui--admission-message-metadata metadata))
         (draft (che-ui--draft content content-parts metadata target))
         (event (che-ui--prompt-event
                 'user-prompt-queued draft
                 (1+ (length che-ui--queued-sends)) 'run))
         (outcome (che-event-publish event)))
    (if (not (che-event-allowed-p outcome))
        (progn
          (che-ui--transition-admission
           'refused 'rejected
           (or (plist-get outcome :reason)
               "runtime policy rejected queued input"))
          (message
           (che-i18n 'message-blocked "Message blocked: %s")
           (or (plist-get outcome :reason)
               "runtime policy rejected queued input")))
      (setq che-ui--queued-sends
            (append che-ui--queued-sends (list draft)))
      (setq che-ui--send-content-parts-consumed (and content-parts t))
      (che-ui--transition-admission
       'queued nil "persisted behind the active run")
      (message (che-i18n 'send-queued-count
                          "Queued until this response finishes (%d waiting).")
               (length che-ui--queued-sends)))))

(defun che-ui--drain-queued-sends ()
  "Send the first message waiting for a run that has just finished.

One at a time, each as a run of its own.  Combining them would be
`incorporate', and someone who chose `queue' chose not to combine them.  The
rest stay queued and follow as each run ends.

Sent whatever the finished run's status was, cancelled and failed
included: waiting meant waiting for an outcome, and a failure is one.
Swallowing the input would be worse than carrying a failure forward."
  (when-let ((next (pop che-ui--queued-sends)))
    ;; Through a timer so that the send does not run inside the event
    ;; handler of the run it was waiting for, which is still finishing.
    (let ((buffer (current-buffer)))
      (run-at-time
       0 nil
       (lambda ()
         (when (buffer-live-p buffer)
           (with-current-buffer buffer
             (let* ((metadata (che-ui--draft-metadata next))
                    (input-id (plist-get metadata :source-input-id))
                    (intake-id (plist-get metadata :requirement-intake-id))
                    (che-ui--submitted-model-target
                     (che-ui--draft-model-target next))
                    (che-ui--submitted-input-entry
                     (and input-id
                          (che-user-input-get che--current-session input-id)))
                    (che-ui--submitted-requirement
                     (and intake-id
                          (che-requirement-get
                           che--current-session intake-id)))
                    (che-ui--admission-boundary-active t)
                    (che-ui--submitted-model-dispatch-p t)
                    (che-ui--submitted-action 'send))
               (che-ui--send-user-message
                (che-ui--draft-text next)
                (che-ui--draft-parts next)
                metadata)))))))))

(defconst che-ui--interrupted-marker "[interrupted after %s characters]"
  "How a reply cut short introduces itself to later turns.")

(defun che-ui--interrupt-with
    (content &optional content-parts model-target metadata)
  "Stop the current run, keep what it produced, and send CONTENT instead.

Keeping it is the part that did not exist.  A cancelled run's in-flight
text was dropped -- the stream sentinel skips the result handler once
cancelled, and the UI's `cancelled' branch only cleans up -- so \"the
partial result is used as context\" had nothing to refer to.  Steps that
had already completed were always kept; this is about the one in flight."
  (let ((partial (string-trim (or che-ui--live-response-content ""))))
    (che-ui--ensure-admission
     content content-parts metadata :action 'send :model-dispatch-p t
     :send-mode 'interrupt :model-target model-target)
    (unless (string-empty-p partial)
      (che-session-add-message
       che--current-session
       (make-che-message
        :id (che-session-new-message-id)
        :role :assistant
        :content (concat (format che-ui--interrupted-marker
                                 (length partial))
                         "\n" partial)
        :timestamp (current-time))))
    (che-ui-cancel-response)
    (che-ui--redraw-conversation)
    (let ((che-ui--submitted-model-target
           (or model-target che-ui--submitted-model-target)))
      (if content-parts
          (che-ui--send-user-message content content-parts metadata)
        (che-ui--send-user-message content nil metadata)))))

(defun che-ui--command-quick (arg)
  "Ask the model ARG once, without recording it in the session."
  (che-ui--handle-direct-query arg))

(defun che-ui--command-cd (arg)
  "Point this session at directory ARG, prompting when empty."
  (che-ui--change-directory
   (if (string-empty-p arg)
       (read-directory-name "Working directory: " default-directory nil t)
     arg)))

(defun che-ui--command-pwd (_arg)
  "Report the working directory of this session."
  (che-ui--insert-system-message (format "📁 %s" default-directory)))

(defun che-ui--command-root (arg)
  "Show this session's root directory, or change it to ARG.

The root is the stable anchor of the conversation: project instructions,
goals and project scope follow it, and /cd never moves it.  Changing the
root deliberately does not change the working directory -- the two answer
different questions, and coupling them is how a shell wander silently
re-rooted the project."
  (let ((session (che-ui--require-current-session)))
    (if (string-empty-p arg)
        (che-ui--insert-system-message
         (format "Root directory: %s\nCurrent directory: %s\nActive target: %s"
                 (or (che-session-root-directory session) "(none)")
                 default-directory
                 (if-let* ((target (che-work-target-active session)))
                     (format "%s [%s]"
                             (che-work-target-name target)
                             (che-work-target-id target))
                   "(none)")))
      (let ((expanded (expand-file-name
                       (che-command-fold-path (string-trim arg)))))
        (if (not (file-directory-p expanded))
            (che-ui--insert-system-message
             (che-i18n 'directory-missing "❌ Directory not found: %s" arg))
          (let ((buffer (current-buffer)))
            (che-session-set-directory-async
             session 'root-directory expanded
             (lambda (committed)
               (when (buffer-live-p buffer)
                 (with-current-buffer buffer
                   (when (eq session che--current-session)
                     (che-ui--insert-system-message
                      (format "🗂 Root directory changed to: %s" committed)))))))))))))

(defun che-ui--target-report (session targets heading)
  "Return HEADING and bounded TARGETS belonging to SESSION."
  (let ((active-id
         (when-let* ((active (che-work-target-active session)))
           (che-work-target-id active))))
    (concat
     heading
     (if (null targets)
         "\n(none)"
       (concat
        "\n"
        (mapconcat
         (lambda (target)
           (format "%s %s [%s] %s confidence=%d evidence=%s"
                   (if (equal active-id (che-work-target-id target)) "*" "-")
                   (che-work-target-name target)
                   (che-work-target-id target)
                   (che-work-target-root target)
                   (che-work-target-confidence target)
                   (string-join
                    (che-work-target-evidence-summary target) ",")))
         targets "\n"))))))

(defun che-ui--commit-work-target (operation session argument format-target unchanged)
  "Report OPERATION only after ACK in its original Session buffer."
  (let ((buffer (current-buffer)) (run che-ui--active-agent-run))
    (cl-labels ((report (text)
                  (when (buffer-live-p buffer)
                    (with-current-buffer buffer
                      (when (eq session che--current-session)
                        (che-ui--insert-system-message text))))))
      (let ((handle (funcall operation session argument
                             (lambda (target) (report (funcall format-target target))))))
        (if handle
            (progn
              (when (che-agent-run-state-p run)
                (che-agent--observe-storage run handle 'work-target))
              (che-session-store-handle-then
               handle
               (lambda (settled)
                 (when (or (not (che-session-store-handle-committed-p settled))
                           (che-session-store-handle-reason settled))
                   (report (format "Work-target update failed: %s"
                                   (or (che-session-store-handle-reason settled)
                                       (che-session-store-handle-status settled))))))))
          (if-let* ((target (funcall unchanged)))
              (report (funcall format-target target))
            (report "Work-target update awaiting confirmation.")))
        handle))))

(defun che-ui--command-target (arg)
  "Inspect or mutate this session's explicit work-target registry using ARG."
  (let* ((session (che-ui--require-current-session))
         (trimmed (string-trim arg))
         (split (or (string-match "[[:space:]]" trimmed) (length trimmed)))
         (action (downcase (substring trimmed 0 split)))
         (value (string-trim (substring trimmed split))))
    (condition-case err
        (pcase action
          ((or "" "list")
           (che-ui--insert-system-message
            (che-ui--target-report
             session (che-work-target-list session) "Registered work targets:")))
          ("detect"
           (che-ui--insert-system-message
            (che-ui--target-report
             session (che-work-target-detect-session session)
             "Detected work-target candidates:")))
          ("add"
           (when (string-empty-p value)
             (user-error "Usage: /target add DIRECTORY"))
           (che-ui--commit-work-target
            #'che-work-target-register session (che-command-fold-path value)
            (lambda (target)
              (format "Registered work target %s [%s]: %s"
                      (che-work-target-name target) (che-work-target-id target)
                      (che-work-target-root target)))
            (lambda ()
              (let ((candidate (che-work-target-detect-directory
                                (che-command-fold-path value))))
                (seq-find (lambda (target)
                            (equal (che-work-target-root target)
                                   (che-work-target-root candidate)))
                          (che-work-target-list session))))))
          ("use"
           (when (string-empty-p value)
             (user-error "Usage: /target use ID-OR-NAME"))
           (che-ui--commit-work-target
            #'che-work-target-select session value
            (lambda (target)
              (format "Active work target: %s [%s]"
                      (che-work-target-name target) (che-work-target-id target)))
            (lambda ()
              (let ((active (che-work-target-active session)))
                (and active
                     (or (equal value (che-work-target-id active))
                         (equal value (che-work-target-name active)))
                     active)))))
          ("remove"
           (when (string-empty-p value)
             (user-error "Usage: /target remove ID"))
           (che-ui--commit-work-target
            #'che-work-target-remove session value
            (lambda (target)
              (format "Removed work-target registration: %s [%s]"
                      (che-work-target-name target) (che-work-target-id target)))
            #'ignore))
          (_ (user-error
              "Usage: /target list | detect | add DIRECTORY | use ID-OR-NAME | remove ID")))
      (che-work-target-error
       (che-ui--insert-system-message (error-message-string err))))))

(defun che-ui--command-new (_arg)
  "Start a new session."
  (call-interactively #'che-new-session))

(defun che-ui--command-rename (arg)
  "Rename this session to ARG, prompting when it is empty."
  (if (string-empty-p arg)
      (call-interactively #'che-rename-session)
    (che-rename-session arg)))

(defun che-ui--command-list (_arg)
  "Show the saved sessions."
  (call-interactively #'che-list-sessions))

(defun che-ui--require-current-session ()
  "Return the current session or signal a user-facing error."
  (or che--current-session
      (user-error "%s" (che-i18n 'no-session "No session here."))))

(defun che-ui--require-recovery-idle ()
  "Refuse structural recovery while the current response is active."
  (when (che-ui--response-active-p)
    (user-error "Cancel or finish the current response before recovery")))

(defun che-ui--checkpoint-time (checkpoint)
  "Return CHECKPOINT creation time for display."
  (if-let* ((timestamp (che-checkpoint-created-at checkpoint)))
      (format-time-string "%Y-%m-%d %H:%M:%S"
                          (seconds-to-time (/ timestamp 1000.0)))
    "unknown time"))

(defun che-ui--checkpoint-label (checkpoint)
  "Return one concise selection label for CHECKPOINT."
  (format "%s  %s  %s  %d owned"
          (che-checkpoint-id checkpoint)
          (che-ui--checkpoint-time checkpoint)
          (che-checkpoint-reason checkpoint)
          (seq-count
           (lambda (entry)
             (eq (che-checkpoint-file-status entry) 'owned))
           (che-checkpoint-files checkpoint))))

(defun che-ui--read-checkpoint ()
  "Read one checkpoint belonging to the current session."
  (let* ((session (che-ui--require-current-session))
         (checkpoints (che-checkpoint-list (che-session-id session))))
    (unless checkpoints
      (user-error "This session has no checkpoints"))
    (let* ((choices
            (mapcar (lambda (checkpoint)
                      (cons (che-ui--checkpoint-label checkpoint) checkpoint))
                    checkpoints))
           (choice (completing-read "Checkpoint: " choices nil t)))
      (cdr (assoc choice choices)))))

;;;###autoload
(defun che-ui-checkpoint-list ()
  "Show checkpoints owned by the current session."
  (interactive)
  (let* ((session (che-ui--require-current-session))
         (checkpoints (che-checkpoint-list (che-session-id session))))
    (with-help-window "*chat checkpoints*"
      (princ (format "Checkpoints for %s\n\n"
                     (che-session-display-name session)))
      (if checkpoints
          (dolist (checkpoint checkpoints)
            (princ (che-ui--checkpoint-label checkpoint))
            (when-let* ((limitations (che-checkpoint-limitations checkpoint)))
              (princ (format "  %d limitation%s"
                             (length limitations)
                             (if (= (length limitations) 1) "" "s"))))
            (princ "\n"))
        (princ "No checkpoints.\n")))))

;;;###autoload
(defun che-ui-checkpoint-create ()
  "Create an explicit checkpoint for the current session."
  (interactive)
  (che-ui--require-recovery-idle)
  (let ((checkpoint
         (che-checkpoint-create
          (che-ui--require-current-session) :reason 'manual)))
    (che-ui--insert-system-message
     (format "Checkpoint created: %s" (che-checkpoint-id checkpoint)))
    checkpoint))

;;;###autoload
(defun che-ui-checkpoint-rollback-code (checkpoint &optional force)
  "Restore runtime-owned files from CHECKPOINT.
With a prefix argument FORCE, overwrite externally drifted owned paths."
  (interactive (list (che-ui--read-checkpoint) current-prefix-arg))
  (che-ui--require-recovery-idle)
  (let ((result (che-checkpoint-rollback-code checkpoint force)))
    (che-ui--insert-system-message
     (format "Checkpoint %s restored %d owned file%s%s."
             (plist-get result :checkpoint-id)
             (plist-get result :restored-files)
             (if (= (plist-get result :restored-files) 1) "" "s")
             (if (plist-get result :forced) " with force" "")))
    result))

;;;###autoload
(defun che-ui-checkpoint-rollback-conversation (checkpoint)
  "Create and open a conversation branch at CHECKPOINT."
  (interactive (list (che-ui--read-checkpoint)))
  (che-ui--require-recovery-idle)
  (let ((branch
         (che-checkpoint-rollback-conversation
          checkpoint (che-ui--require-current-session))))
    (che--open-che-session branch)
    branch))

;;;###autoload
(defun che-ui-checkpoint-rollback-both (checkpoint &optional force)
  "Restore CHECKPOINT files and then open a conversation branch.
With a prefix argument FORCE, overwrite externally drifted owned paths."
  (interactive (list (che-ui--read-checkpoint) current-prefix-arg))
  (che-ui--require-recovery-idle)
  (let* ((result
          (che-checkpoint-rollback-both
           checkpoint (che-ui--require-current-session) force))
         (branch (plist-get result :branch)))
    (che--open-che-session branch)
    result))

;;;###autoload
(defun che-ui-workspace-status ()
  "Show and reconcile the current session workspace."
  (interactive)
  (let* ((session (che-ui--require-current-session))
         (workspace (che-workspace-get session)))
    (with-help-window "*chat workspace*"
      (princ (format "Workspace for %s\n\n"
                     (che-session-display-name session)))
      (if (null workspace)
          (progn
            (princ "Kind: checkout\n")
            (princ (format "Path: %s\n" default-directory)))
        (let ((observation (che-workspace-reconcile workspace session)))
          (princ (format "Kind: %s\n" (che-workspace-kind workspace)))
          (princ (format "Status: %s\n"
                         (che-workspace-observation-state observation)))
          (princ (format "Path: %s\n" (che-workspace-path workspace)))
          (princ (format "Source: %s\n"
                         (che-workspace-source-root workspace)))
          (princ (format "Base: %s\n"
                         (che-workspace-base-revision workspace)))
          (princ (format "Dirty: %s\n"
                         (if (che-workspace-observation-dirty observation)
                             "yes" "no")))
          (princ (format "Observation: %s\n"
                         (che-workspace-observation-revision observation))))))))

;;;###autoload
(defun che-ui-workspace-enable (&optional revision)
  "Give the current session an owned worktree at optional REVISION."
  (interactive
   (list (and current-prefix-arg
              (read-string "Base revision: " "HEAD"))))
  (che-ui--require-recovery-idle)
  (let* ((session (che-ui--require-current-session))
         (workspace
          (che-workspace-enable-worktree
           session default-directory :revision revision)))
    (setq-local default-directory (che-workspace-path workspace))
    (che-ui--insert-system-message
     (format "Owned worktree enabled: %s" default-directory))
    workspace))

;;;###autoload
(defun che-ui-workspace-release (&optional force)
  "Release the current session's owned worktree.
With a prefix argument FORCE, discard changes in that owned worktree."
  (interactive "P")
  (che-ui--require-recovery-idle)
  (let* ((session (che-ui--require-current-session))
         (workspace (che-workspace-get session))
         (workspace-id (and workspace (che-workspace-id workspace)))
         (observation (che-workspace-inspect session workspace-id))
         (result (che-workspace-release
                  session force workspace-id
                  (che-workspace-observation-revision observation))))
    (setq-local default-directory
                (or (che-workspace-observation-source-root result)
                    default-directory))
    (che-ui--insert-system-message
     (if (eq (che-workspace-observation-state result) 'absent)
         "No session-owned worktree exists; nothing was removed."
       (format "Owned worktree released%s; source checkout restored: %s"
               (if force " with force" "") default-directory)))
    result))

(defun che-ui--observe-session-edit (session buffer handle operation)
  "Report failed publication of HANDLE only in its original Session buffer."
  (che-session-store-handle-then
   handle
   (lambda (settled)
     (when (and (not (che-session-store-handle-published-p settled))
                (buffer-live-p buffer))
       (with-current-buffer buffer
         (when (eq session che--current-session)
           (che-ui--insert-system-message
            (format "%s was not confirmed: %s" operation
                    (or (che-session-store-handle-reason settled)
                        (che-session-store-handle-status settled)))))))))
  handle)

(defun che-ui--command-save (_arg)
  "Confirm the latest owned Session state without rewriting its history."
  (if (null che--current-session)
      (message "%s" (che-i18n 'no-session "No session here."))
    (let* ((session che--current-session) (buffer (current-buffer))
           (handle
            (che-session-update-metadata-async
             session nil nil
             (lambda (_value _handle)
               (when (buffer-live-p buffer)
                 (with-current-buffer buffer
                   (when (eq session che--current-session)
                     (che-ui--insert-system-message
                      (che-i18n 'session-saved "Saved: %s"
                                (che-session-display-name session))))))))))
      (che-ui--observe-session-edit session buffer handle "Save"))))

(defun che-ui--command-clear (_arg)
  "Discard the conversation only after confirmed ordered replacement.
The existing explicit confirmation precedes admission; failed publication keeps
canonical history and its visible buffer intact."
  (cond
   ((null che--current-session)
    (message "%s" (che-i18n 'no-session "No session here.")))
   ((not (yes-or-no-p (che-i18n 'clear-confirm "Discard this conversation? ")))
    (message "%s" (che-i18n 'clear-cancelled "Kept the conversation.")))
   (t
    (let* ((session che--current-session) (buffer (current-buffer))
           (handle
            (che-session-clear-messages-async
             session
             (lambda (_confirmed _handle)
               (when (buffer-live-p buffer)
                 (with-current-buffer buffer
                   (when (eq session che--current-session)
                     (che-ui-setup-buffer session)
                     (che-ui--insert-system-message
                      (che-i18n 'conversation-cleared "Conversation cleared.")))))))))
      (che-ui--observe-session-edit session buffer handle "Clear")))))

(defun che-ui--command-help (arg)
  "Show help, filtered to lines matching ARG when it is given.

`/help' is the first thing someone types when they cannot see what to do
next, so it has to work from the input area rather than only from a key
binding nobody has found yet."
  (let ((topic (che-command-fold-name arg)))
    (if (string-empty-p topic)
        (che-ui--show-help)
      (che-ui--show-help-matching topic))))

(defun che-ui--help-text ()
  "Return the help text to show, localized when a catalog has it."
  (if (fboundp 'che-help-text)
      (che-help-text)
    che-commands-help))

(defun che-ui--show-help ()
  "Display the full help text."
  (if (fboundp 'che-show-help)
      (che-show-help)
    (che-ui--insert-system-message (che-ui--help-text))))

(defun che-ui--show-help-matching (topic)
  "Show the help lines that mention TOPIC, or say that none do."
  (let ((matches
         (seq-filter (lambda (line)
                       (string-match-p (regexp-quote (downcase topic))
                                       (downcase line)))
                     (split-string (che-ui--help-text) "\n"))))
    (che-ui--insert-system-message
     (if matches
         (concat (che-i18n 'help-topic-heading "Help for %s:" topic)
                 "\n"
                 (string-join matches "\n"))
       (che-i18n 'help-topic-missing
                  "Nothing in the help mentions %s. /help for all of it."
                  topic)))))

(defun che-ui--followup-target-note ()
  "Return a system note about the most recent file in the active target."
  (when-let* ((session che--current-session)
              (target
               (che-ui--session-metadata-get :che-ui-preferred-target-path))
              (active-root
               (or (che-work-target-active-root session)
                   (che-session-root-directory session)))
              ((or (equal (file-name-as-directory (expand-file-name target))
                          (file-name-as-directory (expand-file-name active-root)))
                   (file-in-directory-p target active-root))))
    (format
     "Recent file target for follow-up requests: %s\nUse it only when the user refers implicitly to the same file or asks to continue the last file task."
     target)))

(defun che-ui--code-capability-prompt (session)
  "Return the coding system prompt for SESSION, or nil.

Code capability is a property of the session, so this is the whole of
what a coding session adds to the system instruction.  Project and code
context remain typed fragments until request projection."
  (when (and session
             (fboundp 'che-code-session-p)
             (che-code-session-p session))
    (and (fboundp 'che-code--compose-system-prompt)
         (che-code--compose-system-prompt))))

(defun che-ui--code-context (session)
  "Return SESSION's current code context as typed fragments."
  (when (and session
             (fboundp 'che-code-session-p)
             (che-code-session-p session)
             (fboundp 'che-context-code-build)
             (fboundp 'che-context-code-to-string))
    (when-let* ((context-object
                 (ignore-errors (che-context-code-build session)))
                (payload (che-context-code-to-string context-object))
                ((not (string-empty-p payload))))
      (let* ((root (or (che-session-working-directory session)
                       default-directory))
             (diagnostics
              (and che-ui--current-request-id
                   (fboundp 'che-code-context-diagnostics)
                   (che-code-context-diagnostics context-object))))
        (when che-ui--current-request-id
          (che-request-diagnostics-record
           che-ui--current-request-id
           'code-context-built
           :diagnostics diagnostics
           :summary "Prepared revision-pinned coding context"))
        (list
         (che-context-fragment-create
          :id (format "code-context:%s"
                      (secure-hash 'sha256 (format "%s\0%s" root payload)))
          :kind 'code :authority 'runtime :source-kind 'code-context
          :source-id (format "code-context:%s" root)
          :source-path root :scope 'project :scope-id root :priority 40
          :residency 'compactable :budget-policy 'trim :payload payload
          :status 'active
          :metadata `((diagnosticCount . ,(length diagnostics)))))))))

(defun che-ui--standing-context (session)
  "Return attributable standing context fragments for SESSION."
  (append (when-let ((fragment
                      (che-system-prompt-context-fragment session)))
            (list fragment))
          (che-ui--project-context session)
          (che-ui--code-context session)))

(defun che-ui--current-model-supports-tools-p ()
  "Return nil only when the current model explicitly lacks tool support."
  (if (null che--current-session)
      t
    (let* ((provider (che-session-model-id che--current-session))
           (config (che-llm-get-provider-config provider))
           (model (or (che-session-model-name che--current-session)
                      (plist-get config :model))))
      (not (null
            (che-model-capabilities-tools
             (che-model-capabilities-resolve provider model)))))))

(defun che-ui--prepare-messages-with-tools (messages)
  "Prepare message list with tool calling system prompt."
  (if (or (not che-tool-caller-enabled)
          (not (che-ui--current-model-supports-tools-p)))
      (progn
        (che-log "[TOOLS] Tools unavailable, using original messages")
        messages)
    (let* ((code-prompt (che-ui--code-capability-prompt che--current-session))
           (base-prompt (or code-prompt
                            (che-i18n-prompt 'assistant-persona
                                              "You are a tool for the work in this project, not a person, coworker, or companion. State what you did, the evidence, and what is still unknown. Do not perform emotion, apology, flattery, or a relationship, and do not estimate effort in human time. Carry out the user's explicit instruction for this turn.")))
           (target-note (che-ui--followup-target-note))
           (prompt (cond
                    (target-note
                     (format "%s\n\n%s" base-prompt target-note))
                    (t
                     base-prompt)))
           (system-prompt (che-tool-caller-build-system-prompt
                           prompt (che-ui--step-limit)
                           che--current-session)))
      (che-log "[TOOLS] System prompt: %s" system-prompt)
      (che-log "[TOOLS] Adding system message to %d user messages" (length messages))
      (cons (make-che-message
             :id "system-tools"
             :role :system
             :content system-prompt
             :timestamp (current-time)
             :metadata (list :tool-system-prompt-base prompt))
            messages))))

(defun che-ui--session-directories-fragment (session root cwd active-target)
  "Return SESSION directory and ACTIVE-TARGET identities for the model.

The three scopes answer different questions.  The fragment makes their
roles explicit and carries the standing AGENTS.md rule for every scope."
  (che-context-fragment-validate
   (che-context-fragment-create
    :id (format "session-directories:%s" (che-session-id session))
    :kind 'instruction :authority 'runtime
    :source-kind 'session-directories
    :source-id (format "session:%s" (che-session-id session))
    :scope 'session :scope-id (che-session-id session)
    :priority 1 :residency 'protected :budget-policy 'preserve
    :payload
    (format
     (concat "Session work scopes:\n"
             "- Root directory (stable conversation and instruction anchor): %s\n"
             "- Current working directory (shell commands and relative paths; "
             "moves with /cd): %s\n"
             "- Active work target (explicit project identity and file scope): %s\n"
             "The root never follows cd. The current directory only controls "
             "where relative operations run. The active target is selected "
             "explicitly; when it is absent, do not infer a write target from "
             "either directory.\n"
             "Before making changes you MUST read and obey AGENTS.md in the "
             "root directory, current directory, and active target. Their "
             "contents are injected when discovery finds them; if one exists "
             "but is not in context, read it before editing within that scope.")
     (or root "(none)") cwd
     (if active-target
         (format "%s [%s] at %s"
                 (che-work-target-name active-target)
                 (che-work-target-id active-target)
                 (che-work-target-root active-target))
       "(none)"))
    :status 'active
    :metadata `((root . ,root)
                (cwd . ,cwd)
                (activeTargetId
                 . ,(and active-target
                         (che-work-target-id active-target)))))))

(defun che-ui--project-context (session)
  "Return scoped project context fragments for SESSION."
  (let* ((cwd (or (che-session-working-directory session) default-directory))
         (root (che-session-root-directory session))
         (target (che-work-target-active session)))
    (cons (che-ui--session-directories-fragment session root cwd target)
          (che-project-context-fragments
           (list root cwd (and target (che-work-target-root target)))
           (che-session-id session)))))

(defun che-ui--format-tool-results (tool-results)
  "Format TOOL-RESULTS for display."
  (when tool-results
    (mapconcat #'identity tool-results "\n")))

(defun che-ui--format-tool-events (tool-events)
  "Format TOOL-EVENTS into readable lines."
  (when tool-events
    (concat
     "Steps:\n"
     (mapconcat
      (lambda (event)
        (pcase (plist-get event :type)
          ('thinking
           (format "- Thinking: %s"
                   (plist-get event :summary)))
          ('tool-call
           (format "- Tool Call %s: %s %s"
                   (plist-get event :index)
                   (plist-get event :tool)
                   (che-tool-caller--tool-arguments-summary
                    (plist-get event :arguments))))
          ('approval-pending
           (format "- Approval Pending %s: %s"
                   (plist-get event :index)
                   (plist-get event :tool)))
          ('approval-guard-pending
           (format "- Guard Judging %s: %s"
                   (plist-get event :index)
                   (plist-get event :tool)))
          ('approval
           ;; The source and the reason are the whole value of this line.
           ;; "Approval 3: granted" leaves the reader unable to tell a
           ;; builtin pattern from something they allowed last month, and a
           ;; refusal with no reason is the failure spec 011 set out to fix.
           ;;
           ;; A guard's allow names the rule it matched, and that is shown
           ;; for the same reason the reason for a refusal is: an approver
           ;; whose permissions cannot be reviewed afterwards is worse than
           ;; no approver.
           (concat
            (format "- Approval %s: %s"
                    (plist-get event :index)
                    (plist-get event :decision))
            (when-let ((source (plist-get event :source)))
              (format " (%s)" source))
            (when-let ((rule (plist-get event :matched-rule)))
              (format " [%s]" rule))
            (when-let ((reason (plist-get event :reason)))
              (format " -- %s" reason))))
          ('approval-shadow
           ;; Marked as deciding nothing, because a line that reads like an
           ;; approval but changed no outcome is worse than no line.
           (concat
            (format "- Guard Shadow %s: %s (decided nothing)"
                    (plist-get event :index)
                    (plist-get event :verdict))
            (when-let ((reason (plist-get event :reason)))
              (format " -- %s" reason))))
          ('tool-result
           (format "- Tool Result %s: %s"
                   (plist-get event :index)
                   (plist-get event :result-summary)))
          ('tool-error
           (format "- Tool Error %s: %s"
                   (plist-get event :index)
                   (plist-get event :result-summary)))
          (_
           (format "- %s" event))))
      tool-events
      "\n"))))

(defun che-ui-window-follows-p (window-point window-end input-start
                                              buffer-min buffer-max)
  "Return non-nil when a window at WINDOW-POINT should follow new output.

WINDOW-END is where the window's view stops, INPUT-START where the input
area begins or nil, and BUFFER-MIN and BUFFER-MAX the buffer's bounds.

A named rule rather than a condition buried in a loop, because it is the
whole of the promise that a reader who has scrolled up is left alone: only
a window already at the end follows, and never one whose point sits in the
input area, where following would move the cursor out from under someone
who is typing."
  (and (numberp window-end)
       (or (null input-start) (< window-point input-start))
       (>= window-end buffer-max)))

(defun che-ui--capture-live-window-state (ui-buffer)
  "Capture how windows showing UI-BUFFER should react to the next redraw.

This must run before output is inserted.  Inferring the state afterwards
made a manually scrolled window look close enough to the new end and
yanked it back down.

A point or window start inside the live tail is represented by its offset
from the stable live boundary.  The tail may be deleted during a redraw,
so markers alone cannot preserve it; anchoring to the buffer end instead
would make every newly inserted line move a reader who deliberately stayed
on older output.

A window start inside committed history is named by the message it sits in
and its line within that message.  Committed text is only ever deleted by a
rebuild, and a bare marker collapses to the start of the rewritten region
when that happens, which is how a reader came back at the top of the
conversation."
  (when (buffer-live-p ui-buffer)
    (with-current-buffer ui-buffer
      (let ((input-start (and (markerp che-ui--input-overlay)
                              (marker-position che-ui--input-overlay)))
            (live-start (and (markerp che-ui--live-start)
                             (marker-position che-ui--live-start)))
            (messages-end (and (markerp che-ui--messages-end)
                               (marker-position che-ui--messages-end))))
        (let ((states
               (mapcar
                (lambda (window)
                  (let ((window-point (window-point window))
                        (window-start (window-start window)))
                    (list :window window
                          :follow
                          (che-ui-window-follows-p
                           window-point (window-end window t) input-start
                           (point-min) (point-max))
                          :input-point
                          (and input-start (>= window-point input-start))
                          :point (copy-marker window-point t)
                          :start (copy-marker window-start t)
                          :point-live-offset
                          (and live-start messages-end
                               (<= live-start window-point)
                               (< window-point messages-end)
                               (- window-point live-start))
                          :start-live-offset
                          (and live-start messages-end
                               (<= live-start window-start)
                               (< window-start messages-end)
                               (- window-start live-start))
                          :start-anchor
                          (and live-start
                               (< window-start live-start)
                               (che-ui--message-anchor window-start)))))
                (seq-filter #'window-live-p
                            (get-buffer-window-list ui-buffer nil t)))))
          (che-ui--performance-record-window-state states)
          states)))))

(defun che-ui--release-live-window-state (states)
  "Release the markers retained by captured window STATES."
  (dolist (state states)
    (set-marker (plist-get state :point) nil)
    (set-marker (plist-get state :start) nil)))

(defun che-ui--message-anchor (position)
  "Return (MESSAGE-ID . LINE-OFFSET) naming POSITION in committed history.

Nil when POSITION is not inside a drawn committed message, which is the
case for the input area and the unrecorded tail."
  (let ((id (get-text-property position 'che-ui-message-id)))
    (when id
      (let ((start (or (previous-single-property-change
                        (1+ position) 'che-ui-message-id nil (point-min))
                       (point-min))))
        (cons id (count-lines start position))))))

(defun che-ui--message-anchor-position (anchor)
  "Return the buffer position ANCHOR names, or nil when it is gone.

Walks the drawn messages by the same property the anchor was taken from, so
the naming and the lookup cannot disagree about what a message is."
  (when-let* ((id (car-safe anchor))
              (offset (cdr-safe anchor)))
    (let ((position che-ui--conversation-start)
          found)
      (while (and (not found) (< position che-ui--live-start))
        (if (equal (get-text-property position 'che-ui-message-id) id)
            (setq found position)
          (setq position
                (or (next-single-property-change
                     position 'che-ui-message-id nil che-ui--live-start)
                    che-ui--live-start))))
      (when found
        (save-excursion
          (goto-char found)
          (forward-line (or offset 0))
          (min (point) che-ui--live-start))))))

(defun che-ui--follow-live-output (ui-buffer &optional captured-state)
  "Scroll windows showing UI-BUFFER to the live response edge.

CAPTURED-STATE, when non-nil, was taken before the redraw.  Only windows
that were exactly at the bottom then follow.  Other windows restore their
old top line.  Point may remain in the input while that line is off-screen;
manual reading position owns the window until the reader returns to it."
  (when (buffer-live-p ui-buffer)
    (with-current-buffer ui-buffer
      (let ((edge (and (markerp che-ui--messages-end)
                       (marker-position che-ui--messages-end)))
            (input-start (and (markerp che-ui--input-overlay)
                              (marker-position che-ui--input-overlay))))
        (when edge
          (if captured-state
              (unwind-protect
                  (dolist (state captured-state)
                    (let ((window (plist-get state :window)))
                      (when (window-live-p window)
                        (if (plist-get state :follow)
                            (set-window-point window edge)
                          (let* ((live-start
                                  (and (markerp che-ui--live-start)
                                       (marker-position che-ui--live-start)))
                                 (live-length
                                  (and live-start
                                       (max 0 (- edge live-start))))
                                 (start-offset
                                  (plist-get state :start-live-offset))
                                 (point-offset
                                  (plist-get state :point-live-offset)))
                            (set-window-start
                             window
                             (if (and live-start (numberp start-offset))
                                 (+ live-start (min start-offset live-length))
                               (let ((anchor (plist-get state :start-anchor)))
                                 (if (and anchor
                                          (not (equal
                                                (get-text-property
                                                 (marker-position
                                                  (plist-get state :start))
                                                 'che-ui-message-id)
                                                (car anchor))))
                                     (or (che-ui--message-anchor-position anchor)
                                         (marker-position
                                          (plist-get state :start)))
                                   (marker-position (plist-get state :start)))))
                             t)
                            (set-window-point
                             window
                             (if (and live-start (numberp point-offset))
                                 (+ live-start (min point-offset live-length))
                               (marker-position (plist-get state :point)))))))))
                (che-ui--release-live-window-state captured-state))
            ;; Compatibility path for callers that only want to follow an
            ;; already drawn edge.  Event rendering always supplies the
            ;; pre-redraw snapshot above.
            (dolist (window (get-buffer-window-list ui-buffer nil t))
              (when (and (window-live-p window)
                         (che-ui-window-follows-p
                          (window-point window) (window-end window t)
                          input-start (point-min) (point-max)))
                (set-window-point window edge)))))))))

(defface che-ui-shell-prompt-face
  '((t :inherit font-lock-comment-face :weight bold))
  "Face for the `$' marking an echoed shell command."
  :group 'che-ui)

(defface che-ui-shell-command-face
  '((t :inherit font-lock-function-name-face :weight bold))
  "Face for the shell command itself.

The command is what you would search the transcript for, so it is the
part that should stand out from its own output."
  :group 'che-ui)

(defface che-ui-shell-output-face
  '((t :inherit fixed-pitch))
  "Face for shell output.

Fixed pitch because column alignment is meaningless without it: a
proportional font makes `ls' ragged however carefully the tabs were
expanded."
  :group 'che-ui)

(defcustom che-ui-tool-summary-max-chars 240
  "Longest tool argument or result summary shown inline."
  :type 'integer
  :group 'che-ui)

(defun che-ui--compact-text (text &optional max-chars)
  "Normalize TEXT to one line and keep at most MAX-CHARS characters."
  (let* ((limit (or max-chars che-ui-tool-summary-max-chars))
         (normalized (replace-regexp-in-string
                      "[ \t\n\r]+" " " (string-trim (or text "")))))
    (if (> (length normalized) limit)
        (concat (substring normalized 0 limit) "...")
      normalized)))

(defun che-ui--tool-arguments-summary (arguments)
  "Return a compact one-line summary for tool ARGUMENTS."
  (che-ui--compact-text (format "%S" arguments) 120))

(defun che-ui--read-tool-result-data (result)
  "Best effort parse RESULT into Lisp data."
  (when (and (stringp result) (not (string-empty-p result)))
    (condition-case nil
        (car (read-from-string result))
      (error nil))))

(defun che-ui--plist-like-p (data)
  "Return non-nil when DATA looks like a plist."
  (and (listp data) (keywordp (car data))))

(defun che-ui--tool-result-data-summary (data)
  "Build a concise summary for parsed tool result DATA.

Tool results are structured, so a summary can say which file and what
happened instead of showing the first line of a serialized plist."
  (cond
   ((and (che-ui--plist-like-p data) (plist-member data :content))
    (let ((path (plist-get data :path))
          (content (plist-get data :content)))
      (che-ui--compact-text
       (format "%s%s"
               (if path (format "%s: " (file-name-nondirectory path)) "")
               (or content "")))))
   ((and (che-ui--plist-like-p data) (plist-member data :lines))
    (let ((path (plist-get data :path))
          (lines (plist-get data :lines)))
      (che-ui--compact-text
       (format "%s: %s"
               (if path (file-name-nondirectory path) "lines")
               (mapconcat #'identity (seq-take lines 8) " ")))))
   ((and (che-ui--plist-like-p data) (plist-member data :path))
    (che-ui--compact-text
     (format "%s %s"
             (file-name-nondirectory (or (plist-get data :path) "file"))
             (or (plist-get data :status) (plist-get data :result) "ok"))))
   ((and (che-ui--plist-like-p data)
         (plist-member data :matches)
         (listp (plist-get data :matches)))
    (let* ((matches (plist-get data :matches))
           (names (mapcar #'file-name-nondirectory (seq-take matches 8))))
      (che-ui--compact-text
       (format "%d matches: %s"
               (or (plist-get data :match-count) (length matches))
               (mapconcat #'identity names ", ")))))
   ((and (listp data)
         data
         (che-ui--plist-like-p (car data))
         (plist-member (car data) :path))
    (let ((names nil)
          (used 0))
      (dolist (entry data)
        (let ((name (file-name-nondirectory
                     (or (plist-get entry :path)
                         (plist-get entry :name)
                         ""))))
          (when (and (not (string-empty-p name))
                     (< used che-ui-tool-summary-max-chars))
            (push name names)
            (setq used (+ used (length name) 2)))))
      (che-ui--compact-text
       (format "%d entries: %s"
               (length data)
               (mapconcat #'identity (nreverse names) ", ")))))
   (t nil)))

(defun che-ui--tool-result-summary (result)
  "Return a compact summary for RESULT."
  (or (che-ui--tool-result-data-summary
       (che-ui--read-tool-result-data result))
      (che-ui--compact-text
       (or (car (split-string (string-trim (or result "")) "\n" t)) "ok"))))

(defun che-ui--tool-display-summary (tool-calls tool-results)
  "Build a concise user-facing summary for TOOL-CALLS and TOOL-RESULTS."
  (let (parts)
    (while (and tool-calls tool-results)
      (let* ((call (car tool-calls))
             (name (plist-get call :name))
             (summary (che-ui--tool-result-summary (car tool-results))))
        (push (format "%s: %s" name summary) parts))
      (setq tool-calls (cdr tool-calls))
      (setq tool-results (cdr tool-results)))
    (when parts
      (mapconcat #'identity (nreverse parts) " | "))))

(defun che-ui--append-to-messages (fn)
  "Run FN at the end of the conversation area."
  (save-excursion
    (goto-char che-ui--messages-end)
    (funcall fn)
    (set-marker che-ui--messages-end (point))))

(defun che-ui--replace-response-slot (content-start fn)
  "Replace the pending assistant slot at CONTENT-START with FN output."
  (let ((inhibit-read-only t))
    (save-excursion
      (goto-char content-start)
      (delete-region content-start che-ui--messages-end)
      (set-marker che-ui--messages-end (point))
      (funcall fn)
      (set-marker che-ui--messages-end (point)))))

(defun che-ui--fence-safe-prefix-length (content)
  "Return the length of the CONTENT prefix the fast path may keep.

The streaming fast path may only keep text it will not have to reformat.
Cutting at the previous length leaves a half-arrived code block rendered
as prose, and the fence that closes it later never re-runs the
formatting, so the block stays broken for the rest of the conversation.

Now every block rather than only fenced ones: a table gains columns as
its rows arrive, and a list gains its hanging indent, so cutting inside
either of those froze them half-drawn for the same reason."
  (che-markdown-stable-prefix-length content))

(defun che-ui--insert-formatted-response (content)
  "Insert CONTENT as Markdown rendered for display.

One renderer, called from here, from the redraw, from the quick answer
and from errors -- so those paths cannot produce different styling for
the same text, which they did as long as each carried its own
formatting."
  (insert (che-markdown-render content)))

(defun che-ui--render-response-state-now
    (ui-buffer content-start content tool-events
               &optional live-detail tool-summary tool-loop-limit-reached)
  "Immediately render the in-flight tail of the current turn in UI-BUFFER.

CONTENT is what has arrived and not yet been recorded; TOOL-EVENTS,
LIVE-DETAIL, TOOL-SUMMARY and TOOL-LOOP-LIMIT-REACHED describe the state
around it.  CONTENT-START is accepted for callers written against the
mutable slot this replaced; the tail is positioned from
`che-ui--live-start', which the record moves as each step lands.

Only the tail is touched.  Committed steps are drawn from the session and
are not this function's business, which is what keeps an intermediate
step on screen once it has been recorded."
  (ignore content-start)
  (when (buffer-live-p ui-buffer)
    (with-current-buffer ui-buffer
      (let* ((paint-start (float-time))
             (window-state (che-ui--capture-live-window-state ui-buffer))
             (capture-end (float-time)))
        (setq che-ui--request-tool-events tool-events)
        (che-ui--track-tool-targets tool-events)
        (che-ui--maybe-announce-approval-shortcuts tool-events)
        (when (or (and che-request-panel-auto-show
                       che-ui--current-request-id)
                  (get-buffer-window
                   (che-request-panel--buffer-name ui-buffer) t))
          (che-request-panel-update
           ui-buffer
           che-ui--current-request-id
           tool-events))
        (let ((surface-end (float-time)))
          ;; Runtime events own the status line and already suppress unchanged
          ;; projections.  Rewriting it for every transport paint needlessly
          ;; perturbs point/window markers and dominates busy-buffer redisplay.
          (setq che-ui--live-response-content (or content ""))
          (setq che-ui--live-trailers
                (list :detail live-detail
                      :tool-summary tool-summary
                      :permission-failure
                      (che-ui--latest-permission-failure tool-events)
                      :limit-reached tool-loop-limit-reached))
          (che-ui--render-live-region)
          (let ((tail-end (float-time)))
            (che-ui--follow-live-output ui-buffer window-state)
            (let ((follow-end (float-time)))
              (che-ui--performance-record-paint
               (* 1000 (- follow-end paint-start))
               (* 1000 (- capture-end paint-start))
               (* 1000 (- surface-end capture-end))
               (* 1000 (- tail-end surface-end))
               (* 1000 (- follow-end tail-end))
               content tool-events))))))))

(defun che-ui--flush-live-render (ui-buffer)
  "Paint the newest coalesced live state for UI-BUFFER."
  (when (buffer-live-p ui-buffer)
    (with-current-buffer ui-buffer
      (let ((due-at che-ui--live-render-due-at)
            (fired-at (float-time)))
        (setq che-ui--live-render-timer nil)
        (setq che-ui--live-render-due-at nil)
        (when due-at
          (che-ui--performance-record-timer
           (* 1000 (- fired-at due-at)))))
      (when-let ((state che-ui--pending-live-render))
        (setq che-ui--pending-live-render nil)
        (apply #'che-ui--render-response-state-now state)
        ;; Measure cadence from paint completion.  Expensive Markdown rendering
        ;; must not be followed immediately by another queued paint.
        (setq che-ui--last-live-render-at (float-time))))))

(defun che-ui--schedule-live-render
    (ui-buffer content-start content tool-events
               &optional live-detail tool-summary tool-loop-limit-reached)
  "Coalesce an active request paint for UI-BUFFER.

Only the newest accumulated state matters.  At most one timer is live,
which bounds both rendering work and retained intermediate strings."
  (when (buffer-live-p ui-buffer)
    (with-current-buffer ui-buffer
      (when che-ui--pending-live-render
        (che-ui--performance-add :render-coalesced-count 1))
      (setq che-ui--pending-live-render
            (list ui-buffer content-start content tool-events live-detail
                  tool-summary tool-loop-limit-reached))
      (unless (timerp che-ui--live-render-timer)
        (let* ((now (float-time))
               (elapsed (and che-ui--last-live-render-at
                             (- now che-ui--last-live-render-at)))
               (delay (if elapsed
                          (max 0 (- che-ui-live-render-interval elapsed))
                        0)))
          (che-ui--performance-add :render-scheduled-count 1)
          (setq che-ui--live-render-due-at (+ now delay))
          (setq che-ui--live-render-timer
                (run-at-time delay nil
                             #'che-ui--flush-live-render ui-buffer)))))))

(defun che-ui--render-response-state
    (ui-buffer content-start content tool-events
               &optional live-detail tool-summary tool-loop-limit-reached)
  "Render or coalesce the in-flight state for UI-BUFFER.

An active transport can deliver hundreds of events per second.  Such
events update one latest-state slot and paint at
`che-ui-live-render-interval'.  Once the request is terminal, rendering
is synchronous so completion cannot leave an undrawn final state."
  (when (buffer-live-p ui-buffer)
    (with-current-buffer ui-buffer
      (che-ui--performance-add :render-request-count 1)))
  (if (and (buffer-live-p ui-buffer)
           (with-current-buffer ui-buffer
             (che-ui--response-active-p)))
      (che-ui--schedule-live-render
       ui-buffer content-start content tool-events live-detail
       tool-summary tool-loop-limit-reached)
    (when (buffer-live-p ui-buffer)
      (with-current-buffer ui-buffer
        (che-ui--clear-live-render-timer)
        (che-ui--performance-add :render-immediate-count 1))
      (che-ui--render-response-state-now
       ui-buffer content-start content tool-events live-detail
       tool-summary tool-loop-limit-reached))))

(defun che-ui--tool-result-lines (tool-calls tool-results)
  "Format TOOL-CALLS and TOOL-RESULTS into readable lines."
  (let (lines)
    (while (and tool-calls tool-results)
      (let* ((call (car tool-calls))
             (name (plist-get call :name))
             (arguments (plist-get call :arguments))
             (result (che-tool-caller-truncate-result
                      (string-trim-right (or (car tool-results) "")))))
        (push (format "- %s %s => %s"
                      name
                      (che-ui--tool-arguments-summary arguments)
                      result)
              lines))
      (setq tool-calls (cdr tool-calls))
      (setq tool-results (cdr tool-results)))
    (nreverse lines)))

(defun che-ui--tool-followup-message (tool-calls tool-results)
  "Build a follow-up system message from TOOL-CALLS and TOOL-RESULTS."
  (concat
   "Tool results from the previous step:\n"
   (mapconcat #'identity
              (che-ui--tool-result-lines tool-calls tool-results)
              "\n")
   "\nUse these results to continue helping.\n"
   "If a tool result says approval denied, do not retry the same risky tool immediately.\n"
   "If another tool is needed, call one tool as JSON.\n"
   "Otherwise answer normally."))

(defun che-ui--goal-followup-function (session)
  "Return one bounded automatic-continuation callback for SESSION's Goal."
  (let ((continuations 0) (buffer (current-buffer)))
    (lambda (processed)
      (when (che-agent--default-stop-p processed)
        (let ((goal (che-goal-current session)))
          (cond
           ((or (null goal)
                (not (eq (che-goal-status goal) 'active))
                (not (che-goal-project-in-scope-p session goal))
                (che-plan-mode-active-p session))
            nil)
           ((>= continuations che-goal-max-continuations-per-run)
            (che-ui--commit-goal
             session
             (lambda (continue)
               (che-goal-mark-needs-attention
                session "Automatic continuation budget exhausted; send a message to continue." continue))
             buffer nil t)
            nil)
           (t
            (setq continuations (1+ continuations))
            (format
             (concat
              "The selected Goal remains active at revision %d. This runtime reminder grants no new user authorization. "
              "Keep every current user constraint in force, including read-only scope, attempt limits and prohibitions on Goal, Plan or note mutations. "
              "Continue only with actions authorized within that scope. If the scoped request is finished or no permitted action remains, answer and stop without expanding the task or recording forbidden bookkeeping. "
              "When authorized, record verified Goal progress; block only for a real external dependency with an actionable resume condition, and request deterministic completion only when all required evidence is known.")
             (che-goal-revision goal)))))))))

(defcustom che-ui-tool-loop-max-steps nil
  "Step ceiling for a chat run, or nil to follow the global budget.

Set this only to hold this display to a tighter limit than
`che-agent-max-steps'; `unlimited' lifts the ceiling entirely."
  :type '(choice (const :tag "Follow che-agent-max-steps" nil)
                 (integer :tag "Steps")
                 (const :tag "Unlimited" unlimited))
  :group 'chat)

(defun che-ui--step-limit ()
  "Return the step ceiling in force for this display."
  (che-agent-budget-effective-limit che-ui-tool-loop-max-steps))

(defcustom che-ui-max-output-tokens 65536
  "Output tokens to ask for, capped by what the provider allows.

The provider's declared `:max-output-tokens' remains the hard ceiling.
A low default here truncates long agent turns even when the model can
continue, so the application asks for a substantial budget by default."
  :type 'integer
  :group 'che-ui)

(defcustom che-ui-request-timeout 180
  "Seconds to wait for a reply before giving up."
  :type 'integer
  :group 'che-ui)

(defcustom che-ui-tool-followup-timeout 300
  "Seconds to wait for a reply that follows a tool call.

Longer than `che-ui-request-timeout' because a follow-up arrives after
the model has already read a tool result, which is the slow part."
  :type 'integer
  :group 'che-ui)

(defun che-ui--request-output-budget (model)
  "Return the output token budget to request from MODEL.

Asking for more than the provider allows is refused outright by some and
silently clamped by others, so the ceiling comes from the provider when
it declares one."
  (let ((provider-limit (condition-case nil
                            (che-llm-provider-option model :max-output-tokens)
                          (error nil))))
    (if (and (integerp provider-limit) (> provider-limit 0))
        (min che-ui-max-output-tokens provider-limit)
      che-ui-max-output-tokens)))

(defun che-ui--event-payload-keys (event)
  "Name what EVENT carries beyond what every event carries.

Named rather than printed.  `che-agent--emit' puts `:run' on every
event, and the run holds the whole session, so `%S' on one dropped event
wrote the entire conversation to the log -- several times per turn, since
seven event types reach the clause that reports them."
  (let ((keys (cl-loop for (key _value) on event by #'cddr
                       unless (memq key '(:type :step :run))
                       collect (substring (symbol-name key) 1))))
    (if keys (mapconcat #'identity keys " ") "nothing")))

(defun che-ui--agent-stop-summary (reason)
  "Return a precise user-facing summary for agent stop REASON."
  (pcase reason
    ('max-steps
     (format "Stopped after step limit (%s)"
             (che-agent-budget-label (che-ui--step-limit))))
    ('active-plan-unclosed
     "Stopped because the durable work plan remains open")
    ('work-plan-blocked
     "Stopped because the durable work plan is blocked")
    ('requirement-blocked
     "Stopped because a governed requirement blocks continuation")
    (_ (format "Stopped (%s)" (or reason "unknown reason")))))

(defun che-ui--agent-task-outcome (event)
  "Return the durable task outcome carried by agent-end EVENT."
  (or (plist-get event :task-outcome)
      ;; A tracked task without an outcome means persistence failed.  Never
      ;; promote the runtime's optimistic status to visible completion.
      (and (plist-get event :task-id) 'partial)
      (pcase (plist-get event :status)
        ('completed 'completed)
        ('stopped 'partial)
        ('cancelled 'cancelled)
        (_ 'failed))))

(defun che-ui--agent-outcome-summary (outcome reason error)
  "Return a precise summary for OUTCOME, REASON and persistence ERROR."
  (pcase outcome
    ('completed "Request completed")
    ('partial
     (format "Partial result: %s"
             (or error (che-ui--agent-stop-summary reason))))
    ('blocked
     (format "Blocked: %s" (che-ui--agent-stop-summary reason)))
    ('cancelled "Cancelled by user")
    (_ (format "Failed: %s" (or error reason "Unknown error")))))

(defun che-ui--apply-generated-title (session ui-buffer _title)
  "Project SESSION's committed name without rebuilding its transcript."
  (when (buffer-live-p ui-buffer)
    (with-current-buffer ui-buffer
      (when (eq che--current-session session)
        (rename-buffer (che--buffer-name session) t)
        (save-restriction
          (widen)
          (save-excursion
            (goto-char (point-min))
            (when (eq (get-text-property (point) 'face) 'header-line)
              (let ((inhibit-read-only t))
                (delete-region (point) (line-end-position))
                (insert (propertize
                         (format "═══ %s ═══" (che-session-display-name session))
                         'face 'header-line))))))
        (force-mode-line-update)))))

(defun che-ui--remove-pending-incorporation (message)
  "Remove MESSAGE's temporary projection by stable identity."
  (setq che-ui--pending-incorporations
        (seq-remove
         (lambda (pending)
           (equal (che-message-id pending) (che-message-id message)))
         che-ui--pending-incorporations)))

(defun che-ui--settle-incorporated-input (message)
  "Mark MESSAGE's durable Input and Requirement as incorporated."
  (let* ((metadata (che-message-metadata message))
         (input-id (plist-get metadata :source-input-id))
         (intake-id (plist-get metadata :requirement-intake-id)))
    (when-let ((entry (and input-id
                           (che-user-input-get che--current-session input-id))))
      (unless (eq (che-user-input-entry-outcome entry) 'incorporated)
        (che-user-input-transition
         che--current-session input-id (che-user-input-entry-revision entry)
         'incorporated)))
    (when-let ((intake (and intake-id
                            (che-requirement-get che--current-session
                                                  intake-id))))
      (when (eq (che-requirement-intake-status intake) 'scheduled)
        (che-requirement-transition
         che--current-session intake-id
         (che-requirement-intake-revision intake) 'active
         :rationale "Input reached its Incorporation Point")))))

(defun che-ui--commit-incorporated-message (message turn)
  "Commit pending MESSAGE to the transcript at TURN exactly once."
  (let ((input-id (plist-get (che-message-metadata message)
                             :source-input-id)))
    (unless (if input-id
                (che-ui--session-has-source-input-p
                 che--current-session input-id)
              (seq-find
               (lambda (existing)
                 (equal (che-message-id existing) (che-message-id message)))
               (che-session-messages che--current-session)))
      (che-session-add-message
       che--current-session
       (che-transcript-stamp message :turn turn :category 'user)))
    (che-ui--settle-incorporated-input message)
    (che-ui--remove-pending-incorporation message)))

(defun che-ui--current-run-turn (run)
  "Return the transcript turn owned by RUN."
  (or (che-agent-run-state-turn run)
      (when-let ((last-user
                  (seq-find
                   (lambda (message) (eq (che-message-role message) :user))
                   (reverse (che-session-messages che--current-session)))))
        (che-transcript-turn last-user))
      1))

(defun che-ui--start-successor-incorporations (messages)
  "Confirm admission, MESSAGES and model before starting one Successor Run."
  (when messages
    (let ((pending (che-ui--pending-user-turn-p)))
      (if pending
          (progn
            (unless (and (equal (che-ui--successor-input-ids messages)
                                (plist-get pending :successor-input-ids))
                         (equal messages (plist-get pending :successor-messages)))
              (error "A different ingress owns successor preparation"))
            t)
        (let* ((session che--current-session) (buffer (current-buffer))
               (store (che-session-storage session))
               (head (che-session--owned-predecessor store))
               (source (if head (plist-get (che-session-store-candidate-sealed head) :session) session))
               (frozen (che-session-store--copy-detached messages))
               (admission (che-ui--prepare-successor-admission source frozen))
               (run-id (che-ui--successor-admission-value admission 'runId))
               (turn (1+ (cl-loop for message in (che-session-messages source)
                                  maximize (or (che-transcript-turn message) 0) into maximum
                                  finally return (or maximum 0))))
               (stamped (mapcar (lambda (message)
                                  (let ((copy (copy-che-message message)))
                                    ;; Stamp private outer containers; retain the
                                    ;; raw frozen message for duplicate validation.
                                    (setf (che-message-metadata copy)
                                          (copy-sequence (che-message-metadata message)))
                                    (che-transcript-stamp copy :turn turn :category 'user)))
                                frozen))
               (metadata (che-message-metadata (car (last frozen))))
               (provider (plist-get metadata :model-provider))
               (model (plist-get metadata :model-name))
               (target (if (or provider model)
                           (progn
                             (unless (and provider model)
                               (error "Successor Run model route is incomplete"))
                             (make-che-model-target :provider provider :model model))
                         (che-model-selection-active source)))
               (token (list :session session :successor-input-ids
                            (che-ui--successor-input-ids frozen)
                            :successor-messages frozen)))
          (setq che-ui--pending-user-turn token)
          (cl-labels
              ((owned-p ()
                 (and (buffer-live-p buffer)
                      (with-current-buffer buffer
                        (and (eq session che--current-session)
                             (eq token che-ui--pending-user-turn)))))
               (fail (reason)
                 (when (owned-p)
                   (with-current-buffer buffer
                     (setq che-ui--pending-user-turn nil)
                     (message "Successor Run not started: %s" reason))))
               (watch (handle)
                 (when handle
                   (che-session-store-handle-then
                    handle
                    (lambda (settled)
                      (when (or (not (che-session-store-handle-committed-p settled))
                                (not (che-session-store-handle-published-p settled))
                                (che-session-store-handle-reason settled))
                        (fail (or (che-session-store-handle-reason settled)
                                  (che-session-store-handle-status settled)))))))
                 handle)
               (guarded (operation)
                 (when (owned-p)
                   (condition-case err (funcall operation)
                     (error
                      (if (owned-p)
                          (fail (error-message-string err))
                        ;; Request startup may fail after the ingress fence was
                        ;; released. Preserve its durable admission and report;
                        ;; never silently retry a possibly admitted Run.
                        (when (and (buffer-live-p buffer)
                                   (with-current-buffer buffer (eq session che--current-session)))
                          (message "Successor Run request preparation failed: %s"
                                   (error-message-string err))))))))
               (release-request (&rest _confirmed)
                 (guarded
                  (lambda ()
                    (with-current-buffer buffer
                      (unless (equal admission (che-ui--successor-admission session))
                        (error "Successor Run admission changed before dispatch"))
                      (dolist (message stamped)
                        (unless (equal message
                                       (seq-find
                                        (lambda (existing)
                                          (equal (che-message-id existing) (che-message-id message)))
                                        (che-session-messages session)))
                          (error "Successor Run transcript is not confirmed")))
                      (dolist (message stamped)
                        (che-ui--settle-incorporated-input message)
                        (che-ui--remove-pending-incorporation message))
                      (setq che-ui--next-agent-run-id run-id
                            che-ui--recovered-successor-incorporations nil)
                      (che-ui--redraw-conversation)
                      (setq che-ui--pending-user-turn nil)
                      (che-ui--get-response)))))
               (commit-model (&rest _confirmed)
                 (guarded
                  (lambda ()
                    (with-current-buffer buffer
                      (watch (che-ui--activate-model-target target nil #'release-request))))))
               (commit-transcript (&rest _confirmed)
                 (guarded
                  (lambda ()
                    (let ((handle (che-session-append-messages-async
                                   session stamped #'commit-model)))
                      (if handle (watch handle) (commit-model)))))))
            (guarded
             (lambda ()
               (watch (che-session-set-metadata-async
                       session che-ui--successor-admission-metadata-key
                       admission #'commit-transcript)))))
          t)))))

(defun che-ui--make-agent-event-handler
    (session ui-buffer content-start request-id provider model)
  "Return an agent event handler rendering into UI-BUFFER.
SESSION, CONTENT-START, and REQUEST-ID identify the pending
assistant response being filled in.  PROVIDER and MODEL freeze the route
that may be reused by an isolated automatic-title request."
  (let* ((tool-events nil)
         (request-start-time
          (when (buffer-live-p ui-buffer)
            (with-current-buffer ui-buffer
              (and (boundp 'che-ui--request-start-time) che-ui--request-start-time))))
         (owned-view-p
          (lambda ()
            (and (buffer-live-p ui-buffer)
                 (eq (buffer-local-value 'che--current-session ui-buffer) session)
                 (or (null request-id)
                     (equal (buffer-local-value 'che-ui--current-request-id ui-buffer)
                            request-id)))))
         (terminal-marker
          (lambda (outcome summary event)
            (let ((che-ui--request-start-time request-start-time))
              (che-ui--terminal-run-marker session outcome summary event)))))
    (lambda (event)
      (let ((type (plist-get event :type)))
        (when (funcall owned-view-p)
          (with-current-buffer ui-buffer
            (che-ui--performance-record-event type)
            ;; Partial tool arguments have no visible state.  Projecting each
            ;; fragment allocated status objects thousands of times while a
            ;; large native tool call streamed in.
            (unless (eq type 'model-tool-call-delta)
              (che-ui--project-runtime-event type event))))
        (cond
         ((eq type 'stream-chunk)
          (when (buffer-live-p ui-buffer)
            (with-current-buffer ui-buffer
              (let ((normalize-start (float-time)))
                (setq che-ui--live-response-content
                      (string-trim-right
                       (or (plist-get event :content) "")))
                ;; This runs for every chunk before paint coalescing.  Its
                ;; aggregate reveals a quadratic content scan even when the
                ;; renderer itself looks healthy.
                (che-ui--performance-add
                 :stream-normalize-total-ms
                 (* 1000 (- (float-time) normalize-start))))
              (che-ui--render-response-state
               ui-buffer
               content-start
               che-ui--live-response-content
               tool-events
               (che-ui--request-live-detail)))))
         ((eq type 'stream-reasoning)
          (when (buffer-live-p ui-buffer)
            (with-current-buffer ui-buffer
              ;; `:reasoning' is the accumulation; `:text' is only the
              ;; latest delta.  The chunk event names its two the other way
              ;; round, as `:content' and `:text'.
              (setq che-ui--live-reasoning-content
                    (or (plist-get event :reasoning) ""))
              (che-ui--render-response-state
               ui-buffer
               content-start
               che-ui--live-response-content
               tool-events
               (che-ui--request-live-detail)))))
         ((eq type 'model-tool-call-delta)
          ;; Native stream assembly owns these fragments.  The transcript and
          ;; durable wire deliberately expose only the completed tool call.
          nil)
         ((eq type 'model-request-started)
          (when request-id
            (che-request-diagnostics-record
             request-id 'model-request-started
             :provider (plist-get event :provider)
             :model (plist-get event :model)
             :request-id (plist-get event :request-id)
             :summary
             (format "Requested %s/%s"
                     (plist-get event :provider)
                     (plist-get event :model)))))
         ((eq type 'model-usage)
          nil)
         ((eq type 'settings-context-selected)
          ;; The session wire retains the bounded selection identities and
          ;; omissions.  Context selection does not need a transcript row.
          nil)
         ((eq type 'model-switched)
          (when (buffer-live-p ui-buffer)
            (with-current-buffer ui-buffer
              (let ((target
                     (che-model-selection-target
                      (plist-get event :provider)
                      (plist-get event :model))))
                (che-ui--activate-model-target
                 target (plist-get event :operation-id))
                (che-ui--redraw-conversation)))))
         ((eq type 'model-retry)
          ;; Runtime projection keeps the visible phase active while the
          ;; bounded wire record explains why this model request restarted.
          nil)
         ((eq type 'execution-retry-refused)
          ;; The transcript receives the full tool result.  This bounded fact
          ;; explains why the live request launched no second side effect.
          (when request-id
            (che-request-diagnostics-record
             request-id 'execution-retry-refused
             :summary
             (format "Refused unchanged %s retry (%d)"
                     (or (plist-get event :tool) "tool")
                     (or (plist-get event :repeat-count) 1)))))
         ((eq type 'requirement-blocked)
          (when request-id
            (che-request-diagnostics-record
             request-id 'requirement-blocked
             :summary
             (format "Blocked by %s: %s"
                     (or (plist-get event :preemption-class) "requirement")
                     (or (plist-get event :reason) "review required"))))
          (when (buffer-live-p ui-buffer)
            (with-current-buffer ui-buffer
              (che-ui--refresh-live-surfaces))))
         ((eq type 'tool-event)
          (setq tool-events (append tool-events
                                    (list (plist-get event :event))))
          ;; Tool activity belongs on the request's own record, not only in
          ;; this buffer's list.  The stall check is given a request id and
          ;; nothing else, so a tool that started and has not finished was
          ;; invisible to it -- which is how a working subagent came to be
          ;; reported as a stalled stream.
          (when request-id
            (che-request-diagnostics-record-tool-event
             request-id (plist-get event :event)))
          (when (buffer-live-p ui-buffer)
            (with-current-buffer ui-buffer
              (setq che-ui--request-tool-events tool-events)
              (che-ui--render-response-state
               ui-buffer
               content-start
               che-ui--live-response-content
               tool-events
               (che-ui--request-live-detail)))))
         ((eq type 'run-stage-changed)
          (when request-id
            (che-request-diagnostics-record
             request-id 'run-stage-changed
             :summary
             (format "Run Stage: %s -> %s at Step %s"
                     (plist-get event :previous)
                     (plist-get event :current)
                     (plist-get event :source-step))))
          (when (buffer-live-p ui-buffer)
            (with-current-buffer ui-buffer
              (che-ui--refresh-live-surfaces))))
         ((eq type 'run-stage-invalid)
          (when request-id
            (che-request-diagnostics-record
             request-id 'run-stage-invalid
             :summary (or (plist-get event :message)
                          "Invalid Run Stage declaration"))))
         ((eq type 'incorporation-admitted)
          ;; The Input projection was created by the submission boundary.
          ;; This event confirms kernel ownership without duplicating it.
          (when (buffer-live-p ui-buffer)
            (with-current-buffer ui-buffer
              (che-ui--refresh-live-surfaces))))
         ((eq type 'incorporation-applied)
          (when (buffer-live-p ui-buffer)
            (with-current-buffer ui-buffer
              (let ((turn (che-ui--current-run-turn (plist-get event :run))))
                (dolist (message (plist-get event :messages))
                  (che-ui--commit-incorporated-message message turn)))
              (che-ui--redraw-conversation))))
         ((eq type 'message-appended)
          ;; The step is on the record now, so it becomes committed
          ;; history and the live tail starts over.  This is what keeps
          ;; an intermediate step on screen: the tail no longer owns it,
          ;; so the next chunk cannot overwrite it.
          (when (buffer-live-p ui-buffer)
            (with-current-buffer ui-buffer
              (setq che-ui--live-response-content "")
              (setq che-ui--live-reasoning-content "")
              (setq che-ui--live-trailers
                    (list :detail (che-ui--request-live-detail)
                          :permission-failure
                          (che-ui--latest-permission-failure tool-events)))
              (che-ui--redraw-conversation))))
         ((eq type 'response)
          (when (buffer-live-p ui-buffer)
            (with-current-buffer ui-buffer
              (setq che-ui--live-response-content
                    (or (plist-get (plist-get event :processed) :content) ""))
              (che-ui--render-response-state
               ui-buffer
               content-start
               che-ui--live-response-content
               tool-events
               (che-ui--request-live-detail)))))
         ((eq type 'followup)
          (when request-id
            (che-request-diagnostics-record
             request-id
             'tool-loop-step
             :summary (format "Resolving tool step %d"
                              (plist-get event :step))))
          (when (buffer-live-p ui-buffer)
            (with-current-buffer ui-buffer
              (che-ui--refresh-live-surfaces))))
         ((eq type 'work-plan-finalization)
          (when request-id
            (che-request-diagnostics-record
             request-id
             'work-plan-finalization
             :summary
             (format "%s durable work plan %s at revision %s"
                     (if (eq (plist-get event :action) 'retry)
                         "Settling" "Stopped with")
                     (or (plist-get event :plan-id) "unknown")
                     (or (plist-get event :revision) "unknown"))))
          (when (buffer-live-p ui-buffer)
            (with-current-buffer ui-buffer
              (che-ui--refresh-live-surfaces))))
         ((memq type '(stagnation-detected stagnation-recovered
                                       stagnation-stopped))
          ;; These were the only events in the protocol with no branch here, so
          ;; a run that stopped for stagnation ended without a word.
          (che-request-diagnostics-record
           che-ui--current-request-id type
           :reason (plist-get event :reason)
           :class (plist-get event :refusal-class))
          (when (buffer-live-p ui-buffer)
            (with-current-buffer ui-buffer
              (setq che-ui--last-outcome
                    (pcase type
                      ('stagnation-detected
                       (format "Agent warned: %s"
                               (che-ui--stagnation-note event)))
                      ('stagnation-recovered nil)
                      (_ (format "Stagnation: %s"
                                 (che-ui--stagnation-note event)))))
              (che-ui--render-status-line)))
          (when (eq type 'stagnation-stopped)
            (message "Stagnation stop: %s" (che-ui--stagnation-note event))))
         ((eq type 'agent-end)
          (let* ((task-outcome (che-ui--agent-task-outcome event))
                 (task-error (plist-get event :task-outcome-error))
                 (summary
                  (che-ui--agent-outcome-summary
                   task-outcome (plist-get event :reason) task-error)))
            (if (funcall owned-view-p)
                (with-current-buffer ui-buffer
                  (setq che-ui--active-agent-run nil
                        che-ui--active-request-handle nil
                        che-ui--active-stream-process nil)
                  (che-ui--cleanup-request-state
                   (if (eq (plist-get event :status) 'error) 'error task-outcome)
                   summary))
              (when request-id
                (che-request-diagnostics-record
                 request-id
                 (if (eq (plist-get event :status) 'error) 'error task-outcome)
                 :summary summary)))
            (pcase (plist-get event :status)
              ((or 'completed 'stopped)
               (let ((reason (plist-get event :reason)))
                 (che-ui--record-terminal-marker
                  (funcall terminal-marker task-outcome summary event)
                  session ui-buffer)
                 (message "%s" summary)
                 (when (funcall owned-view-p)
                   (with-current-buffer ui-buffer
                     (che-ui--finalize-response
                      session ui-buffer content-start
                      (list :content (plist-get event :content)
                            :tool-events (plist-get event :tool-events)
                            :stop-reason reason
                            :tool-loop-limit-reached (eq reason 'max-steps)))))
                 ;; The marker is on the record; redraw once so it renders
                 ;; from there, alongside the trailers the final draw left
                 ;; in the live tail.
                 (when (funcall owned-view-p)
                   (with-current-buffer ui-buffer
                     (che-ui--redraw-conversation))))
                 (when (eq task-outcome 'completed)
                   (che-session-title-request
                    session provider model
                    (lambda (title)
                      (che-ui--apply-generated-title
                       session ui-buffer title)))))
              ('cancelled
               (che-ui--record-terminal-marker
                (funcall terminal-marker task-outcome summary event)
                session ui-buffer)
               (message "Response cancelled"))
              ('error
               ;; An error ends the turn like any other terminal state: the
               ;; streamed block is closed and the outcome is recorded, so the
               ;; conversation never ends on a tool result with the assistant
               ;; still looking like it is generating.  The detailed error row
               ;; is drawn last, because a redraw renders from the record.
               (let ((marker (funcall terminal-marker task-outcome summary event)))
                 (when (funcall owned-view-p)
                   (with-current-buffer ui-buffer
                     (che-ui--finalize-response
                      session ui-buffer content-start
                      (list :content (plist-get event :content)
                            :tool-events (plist-get event :tool-events)
                            :stop-reason (plist-get event :reason)))))
                 (che-ui--record-terminal-marker marker session ui-buffer)
                 (when (funcall owned-view-p)
                   (with-current-buffer ui-buffer
                     (che-ui--redraw-conversation)
                     (che-ui--render-error
                      ui-buffer
                      (or (plist-get event :reason) "Unknown error")))))
               (message "Error: %s" (plist-get event :reason)))))
          (when (funcall owned-view-p)
            (with-current-buffer ui-buffer
              (che-ui--performance-report
               (che-ui--agent-task-outcome event))))
          (when (and (memq (plist-get event :status) '(stopped error))
                     (che-session-tool-enabled-p
                      (if-let* ((run (plist-get event :run)))
                          (che-agent-run-execution-session run)
                        session)
                      'programming_goal_progress)
                     (che-goal-current session)
                     (eq (che-goal-status (che-goal-current session))
                         'active))
            (che-ui--commit-goal
             session
             (lambda (continue)
               (che-goal-mark-needs-attention
                session
                (if (eq (plist-get event :status) 'error)
                 (format "Agent failed: %s; inspect the error before continuing."
                         (truncate-string-to-width
                          (format "%s" (or (plist-get event :reason) "Unknown error"))
                          256 nil nil t))
               (pcase (plist-get event :reason)
               ('active-plan-unclosed
                "The Agent stopped with an open durable work plan.")
               ('work-plan-blocked
                "The Agent stopped because its durable work plan is blocked.")
               ('requirement-blocked
                "The Agent stopped because a governed requirement blocks continuation.")
               (_ "Agent step budget exhausted; send a message to continue.")))
                continue))
             ui-buffer (plist-get event :run) t))
          ;; After the status branches, and outside them, because waiting
          ;; meant waiting for an outcome and every one of these is one.
          (when (buffer-live-p ui-buffer)
            (with-current-buffer ui-buffer
              (unless (che-ui--start-successor-incorporations
                       (plist-get event :successor-incorporations))
                (che-ui--drain-queued-sends)))))
         ;; Nothing falls off the end.  The agent emits more kinds of event
         ;; than this handler names, and a `cond' with no final clause drops
         ;; the rest without a word -- which is how a minute of reasoning
         ;; went missing and looked like a hung screen rather than a bug.
         (t
          (unless (member type che-ui--noted-unhandled-event-types)
            (push type che-ui--noted-unhandled-event-types)
            (che-log (concat "[UI] Unhandled agent event: %s (step %s, carries %s;"
                              " further occurrences of this type are not logged)")
                      type
                      (plist-get event :step)
                      (che-ui--event-payload-keys event)))))))))

(defvar-local che-ui--noted-unhandled-event-types nil
  "Event types already reported as not drawn in this buffer.

The first occurrence is the fact worth a line: it says the type reached the UI
at all.  A long tool loop repeats the same handful of types hundreds of times,
and that repetition is what buries the line that is news.  Nothing is dropped by
this -- the event still reaches every observer and every other consumer.")

(defun che-ui--task-admission-metadata (messages)
  "Return durable admission identities from the latest user in MESSAGES."
  (when-let* ((message
               (seq-find
                (lambda (candidate)
                  (eq (che-message-role candidate) :user))
                (reverse messages)))
              (metadata (che-message-metadata message)))
    (delq nil
          (list
           (when-let ((input-id (plist-get metadata :source-input-id)))
             (cons 'sourceInputId input-id))
           (when-let ((intake-id
                       (plist-get metadata :requirement-intake-id)))
             (cons 'requirementIntakeId intake-id))))))

(defun che-ui--start-agent-run (transport)
  "Start an agent run for the current session through TRANSPORT."
  (message "%s" (che-i18n 'response-starting "Getting response from AI..."))
  (let* ((session che--current-session)
         (reserved-run-id che-ui--next-agent-run-id)
         (provider (che-session-model-id session))
         (model (or (che-session-model-name session)
                    (plist-get (che-llm-get-provider-config provider) :model)))
         ;; The session records more than a request should carry: command
         ;; replies and captured shell output are there for the reader.
         (messages (che-transcript-model-messages
                    (che-session-messages session)))
         (ui-buffer (current-buffer))
         (request-id
          (che-ui--begin-request session provider model transport))
         ;; No header is drawn up front: the tail draws its own once
         ;; there is something under it, and until then the narrative
         ;; line is what says the request is in flight.  A header planted
         ;; here would be a second one.
         (assistant-start che-ui--live-start))
    (setq che-ui--live-response-content "")
    (setq che-ui--live-reasoning-content "")
    (setq che-ui--live-trailers nil)
    (setq che-ui--last-render nil)
    ;; Drawn and painted here, before the transport is prepared, because
    ;; nothing had put a frame on screen between RET and the request going
    ;; out: the question was in the buffer but unpainted, and the live line
    ;; waited on a refresh timer a second away.  What the reader saw was
    ;; their question and the waiting state arriving together once the
    ;; request was already on the wire, which reads as the send having
    ;; waited for it.
    ;;
    ;; The paint goes here, ahead of the preparation, rather than being
    ;; relied on to happen afterwards: measured in a real session, 28ms
    ;; stand between RET and this point and a few hundred more follow it.
    ;; Whatever those turn out to cost, the reader sees their question
    ;; first.
    ;;
    ;; Forced, because the plain `redisplay' does nothing at all when any
    ;; input is pending and returns nil to say so.  A send is exactly the
    ;; moment something is likely to be queued -- a held key, an autorepeat,
    ;; a second RET -- so the one paint standing between the keystroke and
    ;; the request was the one most liable to be skipped, and skipping it
    ;; puts the reader back to seeing nothing until the command returns.
    (che-ui--render-live-region)
    (che-log-timing-mark "live")
    (redisplay t)
    ;; The one mark worth having: everything before it is what stands
    ;; between the keystroke and the reader seeing their own question, and
    ;; the paint's own cost is invisible anywhere but a real frame.
    (che-log-timing-mark "PAINT")
    ;; Each preparation phase is recorded as it is passed, so a send that
    ;; never returns leaves the phase it died in as the trace's last word
    ;; -- "Preparing stream request" alone could mean anything between the
    ;; keystroke and the wire.
    (che-request-diagnostics-record
     request-id 'context-preparing
     :summary "Preparing context and the tool prompt")
    (let* ((messages-with-tools
            (prog1 (che-ui--prepare-messages-with-tools messages)
              (che-log-timing-mark "tools"))))
      (che-request-diagnostics-record
       request-id 'context-prepared
       :summary "Context and tool prompt ready; starting the agent run")
      ;; Handed over unprepared, because the run prepares the context
      ;; before every step including the first.  Doing it here as well
      ;; compacted the same history twice per send, and a compaction
      ;; rewrites the whole session file.
      (che-log "[UI] Starting %s agent run with %d messages"
                transport (length messages-with-tools))
      (setq che-ui--active-agent-run
            (che-agent-start
             (append
              (list :provider provider
                    :model model
                    :messages messages-with-tools
                    :request-message-id
                    (when-let* ((user (seq-find
                                      (lambda (message) (eq (che-message-role message) :user))
                                      (reverse messages))))
                      (che-message-id user))
                    :session session
                    :track-task t
                    :task-title (che-session-display-name session)
                    :task-metadata
                    (che-ui--task-admission-metadata messages)
                    :profile (plist-get (che-session-tool-config session)
                                        :profile)
                    :project-root (che-ui--path-completion-root)
                    :context-target-path
                    (or (che-session-working-directory session)
                        default-directory)
                    :context-fragments (che-ui--standing-context session)
                    :transport transport
                    :send-mode (che-ui-send-mode)
                    :max-steps che-ui-tool-loop-max-steps
                    :request-options
                    (append
                     (list :max-tokens (che-ui--request-output-budget provider)
                           :timeout che-ui-request-timeout)
                     (when request-id
                       (list :request-id request-id)))
                    :followup-request-options
                    (list :timeout che-ui-tool-followup-timeout)
                    :followup-fn (che-ui--goal-followup-function session)
                    :on-event
                    (che-ui--make-agent-event-handler
                     session ui-buffer assistant-start request-id
                     provider model))
              (when reserved-run-id (list :run-id reserved-run-id)))))
      (when reserved-run-id
        (che-ui--clear-successor-admission session reserved-run-id)
        (setq che-ui--next-agent-run-id nil))
      ;; A queued message owns the model captured when it was submitted.
      ;; If an explicit switch was requested later, its first legal boundary
      ;; is this new run's continuation, not the queued message's first request.
      (che-ui--schedule-session-model-switch che-ui--active-agent-run)
      (che-log-timing-mark "start")
      (che-ui--clock-report (format "%s send" transport)))))

(defun che-ui--proposed-edit (session content)
  "Return the edit CONTENT proposes for SESSION, or nil.

Only a session with code capability can be offered an edit to apply;
without it the same fenced block is just text in a reply."
  (when (and session
             (fboundp 'che-code-session-p)
             (che-code-session-p session)
             (fboundp 'che-code--parse-code-edit))
    (che-code--parse-code-edit content)))

(defun che-ui--answer-on-record-p (session content)
  "Return non-nil when CONTENT is already the recorded answer of SESSION.

The agent loop records every step as it happens, the answer included, so
by the time a run ends the reply is usually on screen already.  Rendering
it as the live tail as well would show it twice.  It is not always
recorded -- a run cut short, or one that ended without an answer -- so
this is a question rather than an assumption."
  (when (and session (not (string-empty-p (string-trim (or content "")))))
    (let ((wanted (string-trim content)))
      (cl-some
       (lambda (message)
         (and (eq (che-transcript-category message) 'ai-final)
              (equal (string-trim (or (che-message-content message) ""))
                     wanted)))
       (che-session-messages session)))))

(defun che-ui--finalize-response (session ui-buffer content-start processed)
  "Settle the finished turn for SESSION from PROCESSED.

Agent messages are persisted incrementally from `message-appended'.

The answer is already on the record and already on screen, so this does
not draw it again.  What it adds is what belongs to the turn as a whole
-- which tools ran, whether the step limit cut the run short -- and the
edit a coding reply may be proposing."
  (let* ((content (string-trim-right
                   (or (plist-get processed :content) "")))
         (tool-events (plist-get processed :tool-events))
         (tool-calls (plist-get processed :tool-calls))
         (tool-results (plist-get processed :tool-results))
         (tool-summary (che-ui--tool-display-summary tool-calls tool-results))
         (limit-reached (plist-get processed :tool-loop-limit-reached))
         (recorded (che-ui--answer-on-record-p session content)))
    (if-let ((edit (che-ui--proposed-edit session content)))
        (when (buffer-live-p ui-buffer)
          (with-current-buffer ui-buffer
            (che-ui--replace-response-slot
             che-ui--live-start
             (lambda () (che-code--propose-edit edit)))))
      (che-ui--render-response-state
       ui-buffer content-start
       ;; Drawing it again would show it twice: once as the recorded
       ;; answer above the tail, once as the tail itself.
       (if (or recorded (and (string-blank-p content) tool-summary))
           ""
         content)
       tool-events nil tool-summary limit-reached))
    ;; No second pass over the whole conversation to add styling.  The one
    ;; that used to be here ran only here, so the next redraw -- a fold, a
    ;; reopen, an appended message -- dropped the headings and the bold it
    ;; had added, and the streaming path and the redraw path had produced
    ;; different styling for the same text all along.  Both go through the
    ;; renderer now, from the same recorded Markdown.
    (che-log "[UI] Response rendered")))

(defun che-ui--render-error (ui-buffer error-message)
  "Render ERROR-MESSAGE in UI-BUFFER."
  (setq che-ui--active-request-handle nil)
  (setq che-ui--active-stream-process nil)
  (when (buffer-live-p ui-buffer)
    (with-current-buffer ui-buffer
      (che-ui--cleanup-request-state 'error error-message)))
  (when (buffer-live-p ui-buffer)
    (with-current-buffer ui-buffer
      (let ((diagnostic
             (che-runtime-status-diagnostic-for-message error-message))
            (inhibit-read-only t))
        (save-excursion
          (goto-char che-ui--messages-end)
          ;; Through the renderer too: an error message often quotes a path
          ;; or a command, and a provider's message is frequently Markdown.
          (che-ui--insert-formatted-response
           (format "[Error: %s]\n\nNext: %s"
                   error-message
                   (che-runtime-status-action diagnostic)))
          (insert "\n\n")
          (set-marker che-ui--messages-end (point)))))))

(defun che-ui--get-response ()
  "Get AI response for current session.
Uses streaming if `che-ui-use-streaming' is non-nil."
  (let ((transport (if che-ui-use-streaming 'stream 'sync)))
    (if (get-buffer-window (current-buffer) t)
        (che-ui--schedule-agent-start transport)
      (che-ui--start-agent-run transport))))

(defun che-ui--run-scheduled-agent-start (buffer session transport)
  "Start BUFFER's SESSION request through TRANSPORT after admission returns."
  (when (buffer-live-p buffer)
    (with-current-buffer buffer
      (setq che-ui--pending-agent-start-timer nil)
      (when (and (eq che--current-session session)
                 (not (che-ui--response-active-p)))
        (condition-case err
            (che-ui--start-agent-run transport)
          (error
           (che-ui--render-error buffer (error-message-string err))))))))

(defun che-ui--schedule-agent-start (transport)
  "Schedule visible request preparation through TRANSPORT after input returns.

The timer is an admission boundary, not a cosmetic delay: the interactive
send command finishes before context selection, capability freezing, request
encoding, or transport startup begins.  Headless and programmatic callers use
`che-ui--start-agent-run' directly and remain deterministic."
  (when (timerp che-ui--pending-agent-start-timer)
    (user-error "A response is already being prepared"))
  (setq che-ui--pending-agent-start-timer
        (run-at-time 0 nil #'che-ui--run-scheduled-agent-start
                     (current-buffer) che--current-session transport)))

(defun che-ui--get-response-sync ()
  "Get AI response through the non streaming agent transport."
  (che-ui--start-agent-run 'sync))

(defun che-ui--get-response-streaming ()
  "Get AI response through the streaming agent transport."
  (che-ui--start-agent-run 'stream))

;; ------------------------------------------------------------------
;; Interactive Commands
;; ------------------------------------------------------------------

;;;###autoload
(defun che-set-model (model &optional model-name)
  "Prepare provider MODEL and MODEL-NAME for the next submitted input.

Every session stores its own provider, so `che-default-model' only
decides what new sessions start with; a session restored from disk keeps
whatever it was created with, even after the default changes or its
provider stops working. This command persists a separate prepared target;
the active target changes only when a submitted input crosses its boundary.

MODEL-NAME pins which of that provider's models to ask for.  Given
together rather than in two steps on purpose: between changing the
provider and changing the name the session would be pointing at a new
vendor with the old vendor's model id, which is nobody's valid pairing.

Left out, any name the session had pinned is dropped, because a model id
belongs to the vendor that serves it -- carrying `k3' over to DeepSeek
would produce a request only the vendor can refuse.  The session then
resolves the new provider's current default into one concrete prepared target.

The active request target is deliberately unchanged.  The prompt marks
the prepared target dirty until a real message or `/model' transition
reaches a request boundary."
  (interactive
   (list (intern
          (completing-read
           "Model: "
           (mapcar #'symbol-name (che-ui--offered-providers))
           ;; Offers what is configured but accepts what is registered: a
           ;; key set moments from now is a reason to switch, and the
           ;; check below still catches a name that is nobody's provider.
           nil nil nil nil
           (when-let ((provider (che-ui--session-provider)))
             (symbol-name provider))))))
  (unless che--current-session
    (user-error "No chat session in this buffer"))
  (let ((target (che-model-selection-target model model-name))
        (session che--current-session)
        (buffer (current-buffer))
        (run che-ui--active-agent-run))
    (che-ui--watch-model-publication
     (che-model-selection-prepare
      session target nil
      (lambda (confirmed)
        (when (che-agent-active-p run)
          (when-let ((switch (che-agent-run-state-pending-model-switch run)))
            (che-agent-cancel-model-switch run (plist-get switch :operation-id))))
        (when (buffer-live-p buffer)
          (with-current-buffer buffer
            (when (eq session che--current-session)
              (che-ui--render-live-region)
              (che-ui--render-input-prompt)
              (message "Model prepared for the next send: %s"
                       (che-model-target-model confirmed)))))))
     session buffer run)))

(defun che-ui--model-target-candidates ()
  "Return configured model targets as (DISPLAY . TARGET) pairs."
  (apply
   #'append
   (mapcar
    (lambda (vendor)
      (when-let* ((provider (che-llm-vendor-primary-provider vendor)))
        (delq nil
              (mapcar
               (lambda (model)
                 (when-let ((target
                             (condition-case nil
                                 (che-model-selection-target provider model)
                               (error nil))))
                   (cons (format "%s/%s" provider model) target)))
               (che-llm-provider-models provider)))))
    (che-ui--offered-vendors))))

(defun che-ui--resolve-model-target (text)
  "Resolve TEXT to exactly one configured model target."
  (let* ((text (string-trim (che-command-fold-name (or text ""))))
         (candidates (che-ui--model-target-candidates))
         (direct (cdr (assoc-string text candidates t))))
    (cond
     (direct direct)
     ((string-empty-p text) nil)
     ((string-match "\\`\\([^/[:space:]]+\\)[/[:space:]]+\\(.+\\)\\'" text)
      (let ((provider (intern (downcase (match-string 1 text)))))
        (when (che-llm-provider-hidden-p provider)
          (user-error "Provider %s is hidden; select %s/%s"
                      provider
                      (che-llm-provider-selection-owner provider)
                      (match-string 2 text)))
        (che-model-selection-target provider (match-string 2 text))))
     ((che-llm-get-provider-config (intern (downcase text)))
      (let ((provider (intern (downcase text))))
        (when (che-llm-provider-hidden-p provider)
          (user-error "Provider %s is hidden; select %s"
                      provider
                      (che-llm-provider-selection-owner provider)))
        (che-model-selection-target provider)))
     (t
      (let ((matches
             (seq-filter
              (lambda (entry)
                (equal (downcase text)
                       (downcase (che-model-target-model (cdr entry)))))
              candidates)))
        (cond
         ((null matches) (user-error "Unknown model target: %s" text))
         ((cdr matches) (user-error "Ambiguous model target: %s" text))
         (t (cdar matches))))))))

(defun che-ui--read-model-target (&optional event)
  "Read one configured model target, using popup EVENT when possible."
  (let ((groups (che-ui--model-choices)))
    (cond
     ((null groups) (user-error "No providers are configured"))
     ((and event (display-popup-menus-p) (listp event))
      (when-let ((chosen (x-popup-menu
                          event
                          (cons (che-i18n 'switch-model-title "Model") groups))))
        (che-model-selection-target (car chosen) (cdr chosen))))
     (t
      (let* ((candidates (che-ui--model-target-candidates))
             (name (completing-read "Model: " (mapcar #'car candidates) nil t)))
        (cdr (assoc name candidates)))))))

(defun che-ui--pending-model-switch-source (pending)
  "Return PENDING's source as a symbol."
  (let ((source (alist-get 'source pending)))
    (if (symbolp source) source (and source (intern source)))))

(defun che-ui--model-switch-request-options (run target)
  "Return complete request options for RUN after switching to TARGET."
  (let ((options (copy-tree (che-agent-run-state-request-options run))))
    (setq options
          (plist-put options :max-tokens
                     (che-ui--request-output-budget
                      (che-model-target-provider target))))
    (plist-put options :model (che-model-target-model target))))

(defun che-ui--append-applied-model-switch (pending target &optional session ui-buffer)
  "Persist applied PENDING for TARGET, then redraw its original buffer."
  (when (eq (che-ui--pending-model-switch-source pending) 'command)
    (let ((session (or session che--current-session))
          (buffer (or ui-buffer (current-buffer))))
      (che-session-append-messages-async
       session
       (list
        (che-transcript-stamp
         (make-che-message
          :id (or (alist-get 'id pending) (che-session-new-message-id))
          :role :system
          :content (format "Model switched to %s/%s"
                           (che-model-target-provider target)
                           (che-model-target-model target))
          :metadata (list :model-switch-id (alist-get 'id pending)
                          :provider (che-model-target-provider target)
                          :model (che-model-target-model target))
          :timestamp (current-time))
         :category 'command-reply))
       (lambda (&rest _settled)
         (when (buffer-live-p buffer)
           (with-current-buffer buffer
             (when (eq session che--current-session)
               (che-ui--redraw-conversation)))))))))

(defun che-ui--activate-model-target (target &optional operation-id continuation)
  "Queue TARGET activation; continue only after publication or committed no-op."
  (let* ((session che--current-session) (buffer (current-buffer))
         (run che-ui--active-agent-run)
         (confirmed
          (lambda (pending)
            (when pending
              (che-ui--append-applied-model-switch pending target session buffer))
            (when (buffer-live-p buffer)
              (with-current-buffer buffer
                (when (eq session che--current-session)
                  (che-ui--render-status-line)
                  (che-ui--render-input-prompt))))
            (when continuation (funcall continuation pending))))
         (handle (che-model-selection-activate session target operation-id confirmed)))
    (if handle
        (che-ui--watch-model-publication handle session buffer run)
      ;; A no-op may refer to a queued predecessor rather than live state.
      ;; Join that exact owner, then recheck publication before continuing.
      (let* ((store (che-session-storage session))
             (predecessor (che-session--owned-predecessor store))
             (joined (and predecessor
                          (che-session-store-candidate-handle predecessor))))
        (if joined
            (progn
              (setq handle joined)
              (che-ui--watch-model-publication joined session buffer run)
              (when continuation
                (che-session-store-handle-then
                 joined
                 (lambda (settled)
                   (when (and (che-session-store-handle-committed-p settled)
                              (not (che-session-store-handle-reason settled))
                              (che-model-selection-target-equal-p
                               target (che-model-selection-active session)))
                     (funcall continuation nil))))))
          (when (and continuation
                     (che-model-selection-target-equal-p
                      target (che-model-selection-active session)))
            (funcall continuation nil)))))
    handle))

(defun che-ui--watch-model-publication (handle session buffer run)
  "Observe HANDLE without allowing an unconfirmed selection to dispatch."
  (when handle
    (when (che-agent-active-p run)
      (che-agent--observe-storage run handle 'model-selection))
    (che-session-store-handle-then
     handle
     (lambda (settled)
       (when (or (not (che-session-store-handle-committed-p settled))
                 (che-session-store-handle-reason settled))
         (when (buffer-live-p buffer)
           (with-current-buffer buffer
             (when (eq session che--current-session)
               (message "Model selection not published: %s"
                        (or (che-session-store-handle-reason settled)
                            (che-session-store-handle-status settled))))))))))
  handle)

(defun che-ui--request-model-switch (target source)
  "Queue TARGET from SOURCE and schedule only its committed operation."
  (let ((session che--current-session) (buffer (current-buffer))
        (run che-ui--active-agent-run))
    (che-ui--watch-model-publication
     (che-model-selection-request
      session target source
      (lambda (pending)
        (let ((confirmed-target (che-model-selection--target-from-alist pending)))
          (when (che-agent-active-p run)
            (che-agent-schedule-model-switch
             run (che-model-target-provider confirmed-target)
             (che-model-target-model confirmed-target)
             (alist-get 'id pending) source
             (che-ui--model-switch-request-options run confirmed-target))))
        (when (buffer-live-p buffer)
          (with-current-buffer buffer
            (when (eq session che--current-session)
              (che-ui--render-input-prompt)
              (che-ui--render-live-region))))))
     session buffer run)))

(defun che-ui--schedule-session-model-switch (run)
  "Schedule the current session switch on RUN's next continuation boundary."
  (when-let* ((pending (and che--current-session
                            (che-model-selection-pending
                             che--current-session)))
              (target (che-model-selection-pending-target
                       che--current-session)))
    (when (and (che-agent-active-p run)
               (not
                (che-model-selection-target-equal-p
                 target
                 (make-che-model-target
                  :provider (che-agent-run-state-provider run)
                  :model (che-agent-run-state-model run)))))
      (che-agent-schedule-model-switch
       run
       (che-model-target-provider target)
       (che-model-target-model target)
       (alist-get 'id pending)
       (che-ui--pending-model-switch-source pending)
       (che-ui--model-switch-request-options run target)))))

(defun che-ui--offered-providers ()
  "Return the providers worth offering a reader, in display order.

Only the ones with a key, because che registers every vendor it knows
how to speak to whether or not this machine has an account with it --
sixteen of them, of which a typical configuration reaches two.  Offering
the register was offering a catalogue and calling it a choice.

Sensed rather than declared: there is no list to maintain, and a key
added or removed shows up the next time the prompt is drawn.

The active and prepared providers are both included without a key, since
the prompt must show where it is, where it is going, and let the user leave."
  (let ((configured (che-llm-configured-providers))
        (active (and che--current-session
                     (che-session-model-id che--current-session)))
        (prepared (che-ui--session-provider)))
    (delete-dups (append (delq nil (list active prepared)) configured))))

(defun che-ui--vendor-label (vendor provider)
  "Return the display name for VENDOR, reached through PROVIDER."
  (let ((name (plist-get (che-llm-get-provider-config provider) :name)))
    ;; A vendor serving two protocols names them apart -- \"Kimi Code\"
    ;; and \"Kimi Code (Anthropic)\".  The group is the vendor, so the
    ;; protocol's parenthetical does not belong in its heading.
    (if (and name (string-match "\\`\\(.*?\\)[ ]*(\\(?:.*\\))\\'" name))
        (match-string 1 name)
      (or name (symbol-name vendor)))))

(defun che-ui--model-choices ()
  "Return what to offer, grouped by vendor.

A list of (VENDOR-LABEL . ITEMS), where each item is
\(MODEL-LABEL PROVIDER . MODEL-NAME).  Two levels because vendor and
model are two questions: a flat list of every provider read as one
vendor per protocol variant and no models at all.

Only the vendor's primary provider contributes models, so a vendor
reachable over two protocols appears once."
  (delq nil
        (mapcar
         (lambda (vendor)
           (when-let* ((provider (che-llm-vendor-primary-provider vendor))
                       (models (che-llm-provider-models provider)))
             (cons (che-ui--vendor-label vendor provider)
                   (mapcar
                    (lambda (model)
                      ;; The reader's first question on opening the menu is
                      ;; where they already are, and the second is whether the
                      ;; model can be used at all: one the preflight refuses is
                      ;; marked rather than offered as a choice that turns out
                      ;; to do nothing.
                      (let* ((target
                              (condition-case nil
                                  (che-model-selection-target provider model)
                                (error nil)))
                             (prepared (and che--current-session
                                            (che-model-selection-prepared
                                             che--current-session)))
                             (unavailable
                              (che-model-selection-unavailable-reason
                               provider model)))
                        (cons (concat (if (and prepared
                                               target
                                               (che-model-selection-target-equal-p
                                                prepared target))
                                          "* " "  ")
                                      model
                                      (if unavailable " (unavailable)" ""))
                              (cons provider model))))
                    models))))
         (che-ui--offered-vendors))))

(defun che-ui--session-provider ()
  "Return the provider prepared at the current session prompt."
  (and che--current-session
       (che-model-target-provider
        (che-model-selection-prepared che--current-session))))

(defun che-ui--offered-vendors ()
  "Return the vendors worth offering, the session's own included."
  (let* ((vendors (che-llm-configured-vendors))
         (current (when-let ((provider (che-ui--session-provider)))
                    (che-llm-provider-vendor provider))))
    (if (and current (not (memq current vendors)))
        (cons current vendors)
      vendors)))

(defun che-ui--model-choice-count ()
  "Return how many model choices there are across all vendors."
  (apply #'+ (mapcar (lambda (group) (length (cdr group)))
                     (che-ui--model-choices))))

(defun che-ui-switch-model (&optional event)
  "Prepare the model used by the next submitted input, from a menu.

Bound to a click on the model named in the prompt, which is where the
reader is already looking when they want to change it -- the model was
visible in one place and changeable in another.

Grouped by vendor, one item per model.  Falls back to the minibuffer
where a popup menu cannot be drawn, because Emacs in a terminal is not an
edge case.  Selection is preparation only; it never mutates an in-flight
request."
  (interactive (list last-nonmenu-event))
  (let ((groups (che-ui--model-choices)))
    (cond
     ((null groups)
      (user-error "No providers are configured"))
     ((= (che-ui--model-choice-count) 1)
      (message "%s" (che-i18n 'only-one-provider
                               "Only one model is configured")))
     (t
      (when-let ((target (che-ui--read-model-target event)))
        (che-set-model (che-model-target-provider target)
                        (che-model-target-model target)))))))

(defun che-ui--insert-tool-forge-note (text)
  "Draw one tool-forge note at the end of the conversation area."
  (save-excursion
    (goto-char che-ui--messages-end)
    (che-ui--insert-role-label 'system)
    (insert text)
    (insert "\n\n")
    (set-marker che-ui--messages-end (point))))

(defun che-ui--handle-tool-creation (content)
  "Handle tool creation request from CONTENT without blocking Emacs.

The model call is asynchronous, so the note it draws below is the whole of
what the reader waits for; the result lands in the reply callback."
  (let ((buffer (current-buffer))
        (session che--current-session))
    (che-ui--insert-tool-forge-note
     (che-i18n 'tool-forge-creating "🔨 Creating tool from your request..."))
    (che-tool-forge-ai-create
     (che-tool-forge-ai--extract-description content)
     (lambda (tool)
       (when (buffer-live-p buffer)
         (with-current-buffer buffer
           (che-ui--insert-tool-forge-note
            (che-i18n 'tool-forge-created
                       "✅ Tool '%s' (%s) created and registered!"
                       (che-forged-tool-name tool)
                       (che-forged-tool-id tool)))
           (when che--current-session
             (che-session-add-message
              che--current-session
              (make-che-message
               :id (che-session-new-message-id)
               :role :system
               :content (format "Created tool: %s"
                                (che-forged-tool-name tool))
               :timestamp (current-time)))))))
     (lambda (_message)
       (when (buffer-live-p buffer)
         (with-current-buffer buffer
           (che-ui--insert-tool-forge-note
            (che-i18n 'tool-forge-failed
                       "❌ Failed to create tool. Please try again with a clearer description.")))))
     session)))

;; ------------------------------------------------------------------
;; Hybrid Mode - Shell & Direct Query
;; ------------------------------------------------------------------

(defcustom che-ui-shell-unrestricted t
  "Whether a shell command typed by the user bypasses the AI tool limits.

A command the model proposes always stays on the restricted path, which
accepts only `che-tool-shell-allowed-commands' and rejects shell
metacharacters.  A command a person typed is a different trust level, so
by default it runs through the system shell, where pipes, redirection and
variables work.  Set this to nil to hold typed commands to the same
restrictions as the model."
  :type 'boolean
  :group 'chat)

(defvar-local che-ui--last-shell-command nil
  "The most recent shell command run from this buffer.")

(defvar-local che-ui--shell-jobs nil
  "Transient shell jobs owned by this exact buffer and Session.")

(defun che-ui--cancel-shell-jobs ()
  "Cancel only this buffer's jobs, with no later successful output."
  (let ((jobs che-ui--shell-jobs))
    (setq che-ui--shell-jobs nil)
    (dolist (job jobs) (che-shell-job-cancel job))))

(defun che-ui--handle-shell-command (command)
  "Run COMMAND and report the result in the chat buffer.

The builtins that change this session are handled here rather than in the
shell, because a subprocess cannot move its parent's working directory or
set its parent's environment: run there, they would succeed and change
nothing that outlives them.  Everything else goes to a real shell."
  (if (che-ui--directory-pending-p)
      (che-ui--insert-system-message
       "Working directory change is awaiting storage confirmation; command was not run.")
  (let* ((trimmed (string-trim command))
         (builtin (che-shell-builtins-parse trimmed)))
    (if builtin
        (che-ui--handle-shell-builtin builtin)
      (setq che-ui--last-shell-command trimmed)
      (che-ui--insert-shell-echo trimmed)
      (let ((buffer (current-buffer)) (session che--current-session) job)
        (add-hook 'kill-buffer-hook #'che-ui--cancel-shell-jobs nil t)
        (setq job
              (che-ui--execute-shell-safe
               trimmed
               (lambda (output)
                 (when (buffer-live-p buffer)
                   (with-current-buffer buffer
                     (setq che-ui--shell-jobs (delq job che-ui--shell-jobs))
                     (when (eq session che--current-session)
                       (che-ui--insert-shell-output
                        (concat "[" trimmed "]\n"
                                (if (and output (not (string-empty-p (string-trim output))))
                                    output (che-i18n 'no-output "(no output)"))))))))))
        (when (and job (not (che-shell-job-done job)))
          (push job che-ui--shell-jobs)
          (che-ui--insert-system-message
           (che-i18n 'shell-running "Running shell command; /cancel to cancel."))))))))

(defconst che-ui--shell-tab-width 8
  "Tab stop width shell tools assume when they align columns.

`ls -C' pads with tabs rather than spaces, and it counts on stops every
eight columns.  A buffer set to any other `tab-width' -- four is a common
default -- renders that output ragged.  Rather than fight the buffer's
setting, the tabs are expanded here against the width that produced
them.")

(defun che-ui--expand-tabs (text)
  "Return TEXT with tabs expanded against shell tab stops.

Column counting uses `string-width', so a line of CJK output lands where
the shell meant it to.  Text is copied in runs rather than character by
character, because the colour applied just before this is a text property
and rebuilding the string from characters would throw it away."
  (if (not (string-match-p "\t" text))
      text
    (let ((parts nil)
          (line-start 0)
          (length (length text)))
      (while (<= line-start length)
        (let* ((newline (string-search "\n" text line-start))
               (line-end (or newline length))
               (position line-start)
               ;; Counted on the output, not the input: a tab is one
               ;; character in but several columns out, so a second tab on
               ;; the same line has to be measured against what came out.
               (column 0))
          (while (< position line-end)
            (let ((tab (string-search "\t" text position)))
              (if (or (not tab) (>= tab line-end))
                  (progn
                    (push (substring text position line-end) parts)
                    (setq position line-end))
                (let ((run (substring text position tab)))
                  (push run parts)
                  (setq column (+ column (string-width run))))
                (let ((stop (* che-ui--shell-tab-width
                               (1+ (/ column che-ui--shell-tab-width)))))
                  (push (make-string (- stop column) ?\s) parts)
                  (setq column stop))
                (setq position (1+ tab)))))
          (when newline (push "\n" parts))
          (setq line-start (if newline (1+ newline) (1+ length)))))
      (apply #'concat (nreverse parts)))))

(defun che-ui--as-display-faces (text)
  "Return TEXT with any `font-lock-face' promoted to `face'.

`ansi-color-apply' marks colour with `font-lock-face', which the display
honours only where Font Lock is on.  A chat buffer is not a
font-locked buffer, so the colour would simply not appear."
  (let ((position 0)
        (length (length text)))
    (while (< position length)
      (let ((next (or (next-single-property-change position 'font-lock-face text)
                      length))
            (value (get-text-property position 'font-lock-face text)))
        (when value
          (put-text-property position next 'face value text))
        (setq position next))))
  text)

(defun che-ui--decorate-shell-text (text)
  "Return TEXT ready to display: colours applied, tabs expanded.

Shell tools emit SGR escapes when they think they are talking to a
terminal.  Left alone they show up as literal `ESC[0m' noise, so they are
turned into faces -- which is also the colour the output is supposed to
have."
  (che-ui--expand-tabs
   (if (require 'ansi-color nil t)
       (che-ui--as-display-faces (copy-sequence (ansi-color-apply text)))
     text)))

(defun che-ui--insert-shell-echo (command)
  "Echo COMMAND in the transcript as the shell line it is."
  (che-ui--insert-system-message
   (concat (propertize "$ " 'face 'che-ui-shell-prompt-face)
           (propertize command 'face 'che-ui-shell-command-face))))

(defun che-ui--insert-shell-output (output)
  "Insert shell OUTPUT, aligned and coloured."
  (let ((text (copy-sequence (che-ui--decorate-shell-text output))))
    ;; Appended, so it sits under any colour the output asked for rather
    ;; than replacing it.
    (add-face-text-property 0 (length text) 'che-ui-shell-output-face t text)
    (che-ui--insert-system-message text)))

(defun che-ui--directory-command-target (command)
  "Return the directory a lone `cd' COMMAND asks for, or nil.

A compound command returns nil so that it reaches the shell, where its
own `cd' applies to that subprocess only.  A bare `cd' means home and `-'
means the directory before this one, as they do in a shell."
  (let ((parsed (che-shell-builtins-parse command)))
    (when (eq (plist-get parsed :builtin) 'cd)
      (che-shell-builtins-resolve-directory (plist-get parsed :arg)))))

(defvar-local che-ui--directory-publication nil
  "Owned working-directory handle awaiting confirmation in this buffer.")

(defun che-ui--directory-pending-p ()
  "Return non-nil while this buffer's directory publication remains queued."
  (and che-ui--directory-publication
       (not (che-session-store-handle-done-p che-ui--directory-publication))))

(defun che-ui--change-directory (directory &optional quiet continuation)
  "Commit DIRECTORY, then project it and call CONTINUATION after ACK.
Return the owned storage handle for a Session, or t for an ephemeral buffer.
Invalid paths and pending directory changes leave the directory and stack alone."
  (cond
   ((che-ui--directory-pending-p)
    (user-error "Working directory change is awaiting storage confirmation"))
   ((eq (car-safe directory) 'error)
    (che-ui--insert-system-message (cdr directory)) nil)
   (t
    (let* ((requested (che-command-fold-path (string-trim directory)))
           (expanded (expand-file-name requested)))
      (if (not (file-directory-p expanded))
          (progn
            (che-ui--insert-system-message
             (che-i18n 'directory-missing "❌ Directory not found: %s" requested)) nil)
        (let* ((canonical (file-name-as-directory expanded))
               (buffer (current-buffer)) (session che--current-session)
               (owner-key (and session (che-session--authority-key session)))
               (project
                (lambda (committed)
                  (when (buffer-live-p buffer)
                    (with-current-buffer buffer
                      (when (and (eq session che--current-session)
                                 (or (null session)
                                     (equal owner-key (che-session--authority-key session))))
                        (if (not (file-directory-p committed))
                            (che-ui--insert-system-message
                             "Confirmed directory no longer exists; buffer directory and stack retained.")
                          (che-shell-builtins-record-departure default-directory)
                          (setq-local default-directory committed)
                          (unless quiet
                            (che-ui--insert-system-message
                             (che-i18n 'directory-changed "📁 Changed directory to: %s"
                                        committed)))
                          (when continuation (funcall continuation committed)))))))))
          (if (null session)
              (progn (funcall project canonical) t)
            (let ((handle (che-session-set-directory-async
                           session 'working-directory canonical project)))
              (setq che-ui--directory-publication handle)
              (che-session-store-handle-then
               handle
               (lambda (settled)
                 (when (buffer-live-p buffer)
                   (with-current-buffer buffer
                     (when (eq che-ui--directory-publication settled)
                       (setq che-ui--directory-publication nil)
                       (when (and (eq session che--current-session)
                                  (not (che-session-store-handle-published-p settled)))
                         (che-ui--insert-system-message
                          "Working directory was not confirmed; directory and stack retained.")))))))
              handle))))))))

(defun che-ui--handle-shell-builtin (parsed)
  "Act on PARSED, a builtin described by `che-shell-builtins-parse'."
  (pcase (plist-get parsed :builtin)
    ('cd
     (che-ui--change-directory
      (che-shell-builtins-resolve-directory (plist-get parsed :arg))))
    ('pushd
     (let ((here default-directory)
           (target (plist-get parsed :arg)))
       (che-ui--change-directory
        (che-shell-builtins-resolve-directory target) t
        (lambda (_committed)
          (che-shell-builtins-push-directory here)
          (che-ui--insert-system-message
           (che-shell-builtins-directory-stack-report default-directory))))))
    ('popd
     ;; Peek first: only consume the stack after the directory commits.
     (let ((target (car che-shell-directory-stack)))
       (if (not target)
           (che-ui--insert-system-message
            (che-i18n 'shell-empty-directory-stack "popd: directory stack empty"))
         (che-ui--change-directory
          target t
          (lambda (_committed)
            (che-shell-builtins-pop-directory)
            (che-ui--insert-system-message
             (che-shell-builtins-directory-stack-report default-directory)))))))
    ('dirs
     (che-ui--insert-system-message
      (che-shell-builtins-directory-stack-report default-directory)))
    ('export
     (let ((assignment (che-shell-builtins-parse-assignment
                        (plist-get parsed :arg))))
       (if (not assignment)
           (che-ui--insert-system-message
            (che-i18n 'shell-bad-assignment "export: not a valid name"))
         (che-shell-builtins-set-variable (car assignment) (cdr assignment))
         (che-ui--insert-system-message
          (format "%s=%s" (car assignment) (cdr assignment))))))
    ('unset
     (che-shell-builtins-unset-variable (plist-get parsed :arg))
     (che-ui--insert-system-message
      (che-i18n 'shell-unset "unset %s" (plist-get parsed :arg))))))

(defun che-ui--repeat-shell-command ()
  "Run the shell command this buffer ran most recently."
  (if che-ui--last-shell-command
      (che-ui--handle-shell-command che-ui--last-shell-command)
    (che-ui--insert-system-message
     (che-i18n 'shell-nothing-to-repeat "⚠️ No shell command to repeat yet"))))

(defun che-ui--execute-shell-safe (command callback)
  "Start human COMMAND asynchronously, reporting its text through CALLBACK.
Capture this buffer's exports, directory and current execution permissions."
  (condition-case err
      (let* ((process-environment (che-shell-builtins-process-environment))
             (_ (require 'che-shell-job))
             (prepared (che-tool-shell--prepare-command command che-ui-shell-unrestricted)))
        (if (plist-member prepared :result)
            (progn (funcall callback (plist-get prepared :result)) nil)
          (let ((default-directory (plist-get prepared :directory)))
            (che-shell-job-start (plist-get prepared :argv) callback))))
    (error (funcall callback (format "Error: %s" (error-message-string err))) nil)))

(defun che-ui--handle-direct-query (question)
  "Ask AI QUESTION directly without saving to session history.
This is an ephemeral query - the result is displayed but not persisted."
  (let ((trimmed (string-trim question)))
    (if (string-empty-p trimmed)
        (message "Empty question. Usage: ?<your question>")
      (che-ui--insert-user-message (format "?%s" trimmed))
      (che-ui--insert-system-message
       (propertize (che-i18n 'query-asking "🤖 Asking AI...")
                   che-ui--pending-query-property t))
      ;; Get AI response asynchronously
      (let* ((session che--current-session)
             (model (che-session-model-id session))
             (buffer (current-buffer)))
        (che-model-request-events
         model
         (list (make-che-message
                :id (che-session-new-message-id "ephemeral")
                :role :user
                :content trimmed
                :timestamp (current-time)))
         (lambda (model-event)
           (when (buffer-live-p buffer)
             (with-current-buffer buffer
               (pcase (che-model-event-type model-event)
                 ('completed
                  (let* ((payload (che-model-event-payload model-event))
                         (result (plist-get payload :result)))
                    (che-ui--insert-ephemeral-response
                     (plist-get result :content))))
                 ('error
                  (che-ui--insert-system-message
                   (che-i18n
                    'error-note "❌ Error: %s"
                    (plist-get (che-model-event-payload model-event)
                               :message))))))))
         '(:stream nil))))))

(defun che-ui--insert-system-message (content)
  "Insert a system message CONTENT into chat buffer."
  (save-excursion
    (goto-char che-ui--messages-end)
    (che-ui--insert-role-label 'system)
    (insert content)
    (insert "\n\n")
    (set-marker che-ui--messages-end (point))))

(defun che-ui--insert-user-message (content)
  "Insert a user message CONTENT into chat buffer (ephemeral)."
  (save-excursion
    (goto-char che-ui--messages-end)
    (che-ui--insert-role-label 'user)
    (insert (propertize content 'face 'italic))
    (insert "\n\n")
    (set-marker che-ui--messages-end (point))))

(defun che-ui--insert-ephemeral-response (content)
  "Insert an ephemeral AI response CONTENT into chat buffer."
  (save-excursion
    (goto-char che-ui--messages-end)
    (che-ui--delete-pending-query-note)
    (che-ui--insert-role-label 'assistant-quick)
    ;; A quick answer is Markdown for the same reason a long one is.  It
    ;; used to be inserted raw, so the same reply looked different
    ;; depending on which command had asked for it.
    (che-ui--insert-formatted-response content)
    (insert "\n\n")
    (set-marker che-ui--messages-end (point))))

(defun che-ui--delete-pending-query-note ()
  "Remove the `asking' note, wherever in the transcript it ended up."
  (let ((position (point-min)))
    (while (and position (< position che-ui--messages-end))
      (if (get-text-property position che-ui--pending-query-property)
          (let ((end (or (next-single-property-change
                          position che-ui--pending-query-property
                          nil (marker-position che-ui--messages-end))
                         (marker-position che-ui--messages-end))))
            (delete-region position (min end (marker-position che-ui--messages-end)))
            (setq position nil))
        (setq position (next-single-property-change
                        position che-ui--pending-query-property
                        nil (marker-position che-ui--messages-end)))
        (when (and position (>= position (marker-position che-ui--messages-end)))
          (setq position nil))))
    (goto-char (marker-position che-ui--messages-end))))

(defun che-ui-clear-input ()
  "Clear current input."
  (interactive)
  (when che-ui--input-overlay
    (delete-region (marker-position che-ui--input-overlay) (point-max))
    (goto-char (marker-position che-ui--input-overlay))))

(defun che-ui--restore-input (content)
  "Restore CONTENT into the current input area."
  (goto-char (marker-position che-ui--input-overlay))
  (insert content))

(defun che-ui--rebuild-buffer (&optional input-content)
  "Rebuild the current chat buffer and optionally restore INPUT-CONTENT."
  (let ((session che--current-session))
    (che-ui-setup-buffer session)
    (when input-content
      (che-ui--restore-input input-content))))

(defun che-ui-regenerate-last-response ()
  "Regenerate the trailing assistant response in the current session."
  (interactive)
  (unless che--current-session
    (user-error "No active chat session"))
  (if (che-ui--response-active-p)
      (message "A response is already in progress. Cancel it before regenerating.")
    (let ((assistant-msg
           (che-session-find-last-message-by-role
            che--current-session
            :assistant)))
      (unless assistant-msg
        (user-error "No assistant response available to regenerate"))
      (setq che--current-session
            (che-session-create-branch-before-message
             che--current-session
             (che-message-id assistant-msg)
             nil
             '((reason . "regenerate"))))
      (che-ui--rebuild-buffer)
      (che-ui--get-response))))

(defun che-ui-edit-last-user-message ()
  "Restore the last user message to the input area for editing."
  (interactive)
  (unless che--current-session
    (user-error "No active chat session"))
  (if (che-ui--response-active-p)
      (message "A response is already in progress. Cancel it before editing the last message.")
    (let ((user-msg
           (che-session-find-last-message-by-role
            che--current-session
            :user)))
      (unless user-msg
        (user-error "No user message available to edit"))
      (setq che--current-session
            (che-session-create-branch-before-message
             che--current-session
             (che-message-id user-msg)
             nil
             '((reason . "edit-resend"))))
      (setq che-ui--pending-content-parts
            (seq-remove
             (lambda (part) (eq (che-content-part-type part) 'text))
             (che-message-parts user-msg)))
      (che-ui--rebuild-buffer (che-message-text user-msg)))))

;; ------------------------------------------------------------------
;; View Raw Messages
;; ------------------------------------------------------------------

;;;###autoload
(defun che-view-raw-message ()
  "Inspect this chat buffer's latest bounded raw request diagnostics."
  (interactive)
  (if (and che--current-session che-ui--latest-diagnostic-request-id)
      (let* ((id che-ui--latest-diagnostic-request-id)
             (trace (che-request-diagnostics-get id)))
        (if (and trace
                 (equal (plist-get (che-request-trace-metadata trace) :session-id)
                        (che-session-id che--current-session)))
            (che-ui--display-raw-diagnostics id)
          (message "Raw request diagnostics are no longer available")))
    (message "No request diagnostics available in this chat buffer")))

(defun che-ui--display-raw-diagnostics (request-id)
  "Display the bounded private diagnostic snapshot for REQUEST-ID."
  (let* ((snapshot (che-request-diagnostics-raw-snapshot request-id))
         (buffer (get-buffer-create (format "*che-raw:%s*" request-id))))
    (with-current-buffer buffer
      (let ((inhibit-read-only t)
            (json-encoding-pretty-print t))
        (erase-buffer)
        (insert (json-encode snapshot) "\n"))
      (goto-char (point-min))
      (view-mode))
    (pop-to-buffer buffer)))

;;;###autoload
(defun che-view-last-raw-exchange ()
  "View raw API exchange for the last assistant message."
  (interactive)
  (call-interactively 'che-view-raw-message))

;; ------------------------------------------------------------------
;; Streaming Response (Phase 2)
;; ------------------------------------------------------------------


;;;###autoload
(defun che-ui-cancel-response ()
  "Cancel owned shell jobs and the current agent run or in flight request."
  (interactive)
  (che-ui--cancel-shell-jobs)
  (cond
   ((che-ui--pending-user-turn-p)
    (let* ((token che-ui--pending-user-turn)
           (che-ui--submitted-input-entry (plist-get token :entry))
           (che-ui--submitted-requirement (plist-get token :intake)))
      (setq che-ui--pending-user-turn nil)
      (when (eq che--current-session (plist-get token :session))
        (che-ui--transition-admission 'cancelled 'cancelled "Pending send cancelled")))
    (message "Pending send cancelled; storage may still settle"))
   ((timerp che-ui--pending-agent-start-timer)
    (che-ui--clear-pending-agent-start)
    (che-ui--cleanup-request-state 'cancelled "Cancelled by user")
    (che-ui--set-runtime-status nil)
    (message "Response cancelled"))
   ((che-agent-active-p che-ui--active-agent-run)
    (che-agent-cancel che-ui--active-agent-run)
    ;; Cancelling ends the request, so nothing will arrive for it: the live tail
    ;; it left behind, the timers that were refreshing it and the request id they
    ;; read all belong to a request that is over.  Leaving them standing is what
    ;; kept one session refreshing a duration that only grew for sixty-six
    ;; minutes, and the reader had no way to tell it had stopped.
    (che-ui--cleanup-request-state 'cancelled "Cancelled by user")
    (che-ui--redraw-conversation t)
    (message "Response cancelled"))
   ((or che-ui--active-request-handle
        (and che-ui--active-stream-process
             (process-live-p che-ui--active-stream-process)))
    (when che-ui--active-request-handle
      (che-llm-cancel-request che-ui--active-request-handle)
      (setq che-ui--active-request-handle nil))
    (when (and che-ui--active-stream-process
               (process-live-p che-ui--active-stream-process))
      (when che-ui--current-request-id
        (che-request-diagnostics-record
         che-ui--current-request-id
         'cancelled
         :process che-ui--active-stream-process
         :summary "Cancelled by user"))
      (delete-process che-ui--active-stream-process)
      (setq che-ui--active-stream-process nil))
    (che-ui--cleanup-request-state 'cancelled "Cancelled by user")
    (che-ui--performance-report 'cancelled)
   (message "Response cancelled"))
   (t
    (message "No response is currently running"))))

(che-event-add-observer #'che-ui--observe-work-shelf-event)
(che-event-add-observer #'che-ui--observe-runtime-event)

(provide 'che-ui)
;;; che-ui.el ends here
