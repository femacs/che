;;; che-request-diagnostics.el --- Request diagnostics -*- lexical-binding: t -*-

;;; Code:

(require 'cl-lib)
(require 'seq)
(require 'subr-x)

(defgroup che-request-diagnostics nil
  "Request diagnostics for che."
  :group 'chat)

(defcustom che-request-diagnostics-stall-threshold 15
  "Seconds before a request is considered stalled."
  :type 'integer
  :group 'che-request-diagnostics)

(cl-defstruct che-request-trace
  id
  mode
  provider
  model
  phase
  started-at
  updated-at
  timeout
  transport
  handle
  process
  stream-chunk-count
  last-chunk-at
  reasoning-count
  reasoning-chars
  tools-in-flight
  tool-started-at
  running-tool
  last-error
  last-event
  metadata
  events
  raw-events
  raw-bytes
  raw-dropped-events
  raw-truncated-events)

(defvar che-request-diagnostics--traces (make-hash-table :test 'equal))
(defvar che-request-diagnostics--observers (make-hash-table :test 'equal))

(defun che-request-diagnostics--pending-approval-event (tool-events)
  "Return the first pending approval event from TOOL-EVENTS."
  (seq-find
   (lambda (event)
     (eq (plist-get event :type) 'approval-pending))
   tool-events))

(defun che-request-diagnostics--latest-tool-event (tool-events)
  "Return the latest notable tool event from TOOL-EVENTS.

`approval-guard-pending' is among them because a turn waiting on a guard
verdict is not stalled, and a report that omitted it would say the last
thing that happened was the tool call it is deciding about."
  (car (last (seq-filter
              (lambda (event)
                (memq (plist-get event :type)
                      '(tool-call tool-result tool-error approval
                                  approval-pending approval-guard-pending)))
              tool-events))))

(defun che-request-diagnostics--handle-live-p (handle)
  "Return non-nil when HANDLE is a live buffer handle."
  (and handle
       (bufferp handle)
       (buffer-live-p handle)))

(defun che-request-diagnostics--process-live-p (process)
  "Return non-nil when PROCESS is a live process."
  (and process
       (processp process)
       (process-live-p process)))

(defun che-request-diagnostics--generate-id ()
  "Return a fresh request id."
  (format "req-%s-%s"
          (format-time-string "%Y%m%d%H%M%S")
          (random 1000000)))

(defun che-request-diagnostics--phase-for-event (event-type)
  "Return phase symbol for EVENT-TYPE."
  (pcase event-type
    ('request-created 'created)
    ('request-dispatched 'waiting)
    ('timeout-armed 'waiting)
    ('response-received 'processing)
    ('stream-started 'streaming)
    ('stream-chunk 'streaming)
    ('tool-started 'tool-loop)
    ('tool-finished 'tool-loop)
    ('tool-loop-step 'tool-loop)
    ('completed 'completed)
    ('cancelled 'cancelled)
    ('timeout 'failed)
    ('error 'failed)
    (_ nil)))

(defun che-request-diagnostics-create (mode provider model &optional metadata)
  "Create a new request trace for MODE, PROVIDER, MODEL, and METADATA."
  (let* ((now (current-time))
         (id (che-request-diagnostics--generate-id))
         (trace (make-che-request-trace
                 :id id
                 :mode mode
                 :provider provider
                 :model model
                 :phase 'created
                 :started-at now
                 :updated-at now
                 :metadata metadata
                 :events nil)))
    (puthash id trace che-request-diagnostics--traces)
    (che-request-diagnostics-record id 'request-created)
    id))

(defun che-request-diagnostics-get (id)
  "Return request trace for ID."
  (gethash id che-request-diagnostics--traces))

(defun che-request-diagnostics-clear (id)
  "Remove request trace ID."
  (remhash id che-request-diagnostics--observers)
  (remhash id che-request-diagnostics--traces))

(defun che-request-diagnostics-subscribe (id observer)
  "Subscribe OBSERVER to updates for request ID."
  (puthash id
           (cons observer (gethash id che-request-diagnostics--observers))
           che-request-diagnostics--observers)
  observer)

(defun che-request-diagnostics-unsubscribe (id observer)
  "Unsubscribe OBSERVER from request ID."
  (let ((observers (gethash id che-request-diagnostics--observers)))
    (if observers
        (let ((remaining (delq observer (copy-sequence observers))))
          (if remaining
              (puthash id remaining che-request-diagnostics--observers)
            (remhash id che-request-diagnostics--observers)))
      nil)))

(defcustom che-request-diagnostics-max-events 200
  "Maximum events retained per request trace.
Events are stored newest first internally and oldest events are
dropped once the limit is exceeded."
  :type 'integer
  :group 'chat)

(defcustom che-request-diagnostics-raw-capture-enabled nil
  "Whether to retain bounded raw provider exchanges for a request.

Raw capture is disabled by default.  Captured data is request-private,
kept outside ordinary diagnostic events and discarded with its request
trace."
  :type 'boolean
  :group 'che-request-diagnostics)

(defcustom che-request-diagnostics-raw-max-events 20
  "Maximum number of raw provider events retained per request."
  :type 'integer
  :group 'che-request-diagnostics)

(defcustom che-request-diagnostics-raw-max-event-bytes 4096
  "Maximum UTF-8 bytes retained from one raw provider event."
  :type 'integer
  :group 'che-request-diagnostics)

(defcustom che-request-diagnostics-raw-max-request-bytes 32768
  "Maximum raw provider bytes retained across one request trace."
  :type 'integer
  :group 'che-request-diagnostics)

(defconst che-request-diagnostics-raw-policy
  '((data_classification . "session-private-raw")
    (retention_policy . "request-lifetime")
    (content_policy . "bounded-opt-in-raw"))
  "Policy attached to the separate raw diagnostic snapshot.")

(defun che-request-diagnostics--truncate-bytes (text byte-limit)
  "Return the longest prefix of TEXT no larger than BYTE-LIMIT bytes."
  (let ((limit (max 0 byte-limit)))
    (if (<= (string-bytes text) limit)
        text
      (let ((low 0)
            (high (length text)))
        (while (< low high)
          (let ((middle (/ (+ low high 1) 2)))
            (if (<= (string-bytes (substring text 0 middle)) limit)
                (setq low middle)
              (setq high (1- middle)))))
        (substring text 0 low)))))

(defun che-request-diagnostics--sample-event-p (trace event-type)
  "Return non-nil when EVENT-TYPE belongs in TRACE's bounded history.

High-frequency stream progress is represented exactly by counters and the
latest event.  Retaining one list entry for every chunk only makes snapshots
copy stale progress; keep the first event and every fiftieth checkpoint."
  (pcase event-type
    ('stream-chunk
     (let ((count (or (che-request-trace-stream-chunk-count trace) 0)))
       (or (= count 1) (zerop (% count 50)))))
    ('stream-reasoning
     (let ((count (or (che-request-trace-reasoning-count trace) 0)))
       (or (= count 1) (zerop (% count 50)))))
    (_ t)))

(defun che-request-diagnostics--retain-event (trace event)
  "Retain EVENT in TRACE without copying the existing bounded history."
  (let ((limit (max 0 che-request-diagnostics-max-events)))
    (if (zerop limit)
        (setf (che-request-trace-events trace) nil)
      (let ((events (cons event (che-request-trace-events trace))))
        (when (> (length events) limit)
          (setcdr (nthcdr (1- limit) events) nil))
        (setf (che-request-trace-events trace) events)))))

(defun che-request-diagnostics-record (id event-type &rest props)
  "Append EVENT-TYPE with PROPS to request trace ID."
  (let ((trace (che-request-diagnostics-get id)))
    (when trace
      (let* ((now (current-time))
             (phase (or (plist-get props :phase)
                        (che-request-diagnostics--phase-for-event event-type)))
             (event (append (list :type event-type :time now) props)))
        (setf (che-request-trace-updated-at trace) now)
        (setf (che-request-trace-last-event trace) event)
        (when phase
          (setf (che-request-trace-phase trace) phase))
        (when (plist-member props :timeout)
          (setf (che-request-trace-timeout trace) (plist-get props :timeout)))
        (when (plist-member props :transport)
          (setf (che-request-trace-transport trace) (plist-get props :transport)))
        (when (plist-member props :handle)
          (setf (che-request-trace-handle trace) (plist-get props :handle)))
        (when (plist-member props :process)
          (setf (che-request-trace-process trace) (plist-get props :process)))
        (when (plist-member props :error)
          (setf (che-request-trace-last-error trace) (plist-get props :error)))
        (when (eq event-type 'stream-chunk)
          (setf (che-request-trace-stream-chunk-count trace)
                (1+ (or (che-request-trace-stream-chunk-count trace) 0)))
          (setf (che-request-trace-last-chunk-at trace) now))
        ;; Reasoning counts as arriving data.  It was recorded nowhere
        ;; before, so a model that thought for a minute looked identical to
        ;; one that had died, and the stall notice said no chunks had
        ;; arrived while reasoning chunks were arriving the whole time.
        (when (eq event-type 'stream-reasoning)
          (setf (che-request-trace-reasoning-count trace)
                (1+ (or (che-request-trace-reasoning-count trace) 0)))
          ;; `:chars' is this chunk's length, so it accumulates; assigning
          ;; it would report the size of the last chunk as the total.
          (setf (che-request-trace-reasoning-chars trace)
                (+ (or (che-request-trace-reasoning-chars trace) 0)
                   (or (plist-get props :chars) 0)))
          (setf (che-request-trace-last-chunk-at trace) now))
        ;; A tool that has started and not finished is why the request has
        ;; gone quiet.  Counted rather than flagged, because a step can
        ;; call several tools and a flag cleared by the first result would
        ;; report the rest as silence.
        (when (eq event-type 'tool-started)
          (setf (che-request-trace-tools-in-flight trace)
                (1+ (or (che-request-trace-tools-in-flight trace) 0)))
          (setf (che-request-trace-tool-started-at trace) now)
          (setf (che-request-trace-running-tool trace)
                (plist-get props :tool)))
        (when (eq event-type 'tool-finished)
          (setf (che-request-trace-tools-in-flight trace)
                (max 0 (1- (or (che-request-trace-tools-in-flight trace) 0))))
          (when (zerop (che-request-trace-tools-in-flight trace))
            (setf (che-request-trace-tool-started-at trace) nil)
            (setf (che-request-trace-running-tool trace) nil)))
        (when (che-request-diagnostics--sample-event-p trace event-type)
          (che-request-diagnostics--retain-event trace event))
        (dolist (observer (gethash id che-request-diagnostics--observers))
          (funcall observer id trace event))
        trace))))

(defun che-request-diagnostics-record-raw
    (id direction data &optional media-type)
  "Retain bounded raw DATA for request ID in DIRECTION.

The record is visible only through
`che-request-diagnostics-raw-snapshot'.  It never enters the ordinary
event list or its observers."
  (when (and che-request-diagnostics-raw-capture-enabled
             (stringp data))
    (when-let* ((trace (che-request-diagnostics-get id)))
      (let* ((events (che-request-trace-raw-events trace))
             (count-limit (max 0 che-request-diagnostics-raw-max-events))
             (request-limit
              (max 0 che-request-diagnostics-raw-max-request-bytes))
             (event-byte-limit
              (max 0 che-request-diagnostics-raw-max-event-bytes))
             (used (or (che-request-trace-raw-bytes trace) 0))
             (available (max 0 (- request-limit used))))
        (if (or (>= (length events) count-limit)
                (zerop event-byte-limit)
                (zerop available))
            (setf (che-request-trace-raw-dropped-events trace)
                  (1+ (or (che-request-trace-raw-dropped-events trace) 0)))
          (let* ((original-bytes (string-bytes data))
                 (event-limit
                  (min available event-byte-limit))
                 (retained
                  (che-request-diagnostics--truncate-bytes data event-limit))
                 (retained-bytes (string-bytes retained))
                 (truncated (< retained-bytes original-bytes))
                 (event
                  (list :type 'raw-provider-data
                        :time (current-time)
                        :direction direction
                        :media-type (or media-type "application/octet-stream")
                        :original-bytes original-bytes
                        :retained-bytes retained-bytes
                        :truncated truncated
                        :data retained)))
            (setf (che-request-trace-raw-events trace) (cons event events)
                  (che-request-trace-raw-bytes trace) (+ used retained-bytes))
            (when truncated
              (setf (che-request-trace-raw-truncated-events trace)
                    (1+ (or (che-request-trace-raw-truncated-events trace)
                            0))))))
        trace))))

(defun che-request-diagnostics-raw-snapshot (id)
  "Return the separate bounded raw diagnostic snapshot for request ID."
  (when-let* ((trace (che-request-diagnostics-get id)))
    (list :id id
          :capture-enabled che-request-diagnostics-raw-capture-enabled
          :policy (copy-tree che-request-diagnostics-raw-policy)
          :limits (list :events che-request-diagnostics-raw-max-events
                        :event-bytes
                        che-request-diagnostics-raw-max-event-bytes
                        :request-bytes
                        che-request-diagnostics-raw-max-request-bytes)
          :retained-bytes (or (che-request-trace-raw-bytes trace) 0)
          :dropped-events
          (or (che-request-trace-raw-dropped-events trace) 0)
          :truncated-events
          (or (che-request-trace-raw-truncated-events trace) 0)
          :events (reverse (che-request-trace-raw-events trace)))))

(defun che-request-diagnostics-record-tool-event (id event)
  "Record tool EVENT against request ID as tool activity.

Takes the tool event the caller already has rather than asking it to
count.  Which tool events mean \"work started\" and which mean \"work
finished\" is this module's question, and a caller that answered it
separately would be a second place for the two to disagree."
  (when-let* ((type (plist-get event :type))
              (tool (or (plist-get event :tool) "tool")))
    (pcase type
      ('tool-call
       (che-request-diagnostics-record
        id 'tool-started
        :tool tool
        :summary (format "Running %s" tool)))
      ((or 'tool-result 'tool-error)
       (che-request-diagnostics-record
        id 'tool-finished
        :tool tool
        :summary (format "%s from %s"
                         (if (eq type 'tool-error) "Error" "Result")
                         tool))))))

(defun che-request-diagnostics-snapshot (id)
  "Return a plist snapshot for request ID."
  (let ((trace (che-request-diagnostics-get id)))
    (when trace
      (list
       :id (che-request-trace-id trace)
       :mode (che-request-trace-mode trace)
       :provider (che-request-trace-provider trace)
       :model (che-request-trace-model trace)
       :phase (che-request-trace-phase trace)
       :started-at (che-request-trace-started-at trace)
       :updated-at (che-request-trace-updated-at trace)
       :timeout (che-request-trace-timeout trace)
       :transport (che-request-trace-transport trace)
       :stream-chunk-count (or (che-request-trace-stream-chunk-count trace) 0)
       :last-chunk-at (che-request-trace-last-chunk-at trace)
       :reasoning-count (or (che-request-trace-reasoning-count trace) 0)
       :reasoning-chars (or (che-request-trace-reasoning-chars trace) 0)
       :tools-in-flight (or (che-request-trace-tools-in-flight trace) 0)
       :tool-started-at (che-request-trace-tool-started-at trace)
       :running-tool (che-request-trace-running-tool trace)
       :last-error (che-request-trace-last-error trace)
       :last-event (che-request-trace-last-event trace)
       :handle-live-p (che-request-diagnostics--handle-live-p
                       (che-request-trace-handle trace))
       :process-live-p (che-request-diagnostics--process-live-p
                        (che-request-trace-process trace))
       :events (reverse (che-request-trace-events trace))))))

(defun che-request-diagnostics-latest ()
  "Return the most recently updated trace."
  (let (latest)
    (maphash
     (lambda (_id trace)
       (when (or (null latest)
                 (time-less-p (che-request-trace-updated-at latest)
                              (che-request-trace-updated-at trace)))
         (setq latest trace)))
     che-request-diagnostics--traces)
    latest))

(defun che-request-diagnostics--seconds-since (time)
  "Return seconds since TIME."
  (when time
    (float-time (time-subtract (current-time) time))))

(defun che-request-diagnostics-stall-message (id)
  "Return a user facing stall message for request ID, or nil.

Silence with a known cause is not a stall.  A tool that is still running
is the commonest of those causes and used to produce the worst message in
the interface: a subagent working for two and a half minutes was reported
as \"Stream has stalled without a new chunk\", which named the wrong
component, implied a failure, and was read as one.  The stream had
finished normally; something the stream asked for was in progress."
  (let* ((snapshot (che-request-diagnostics-snapshot id))
         (phase (plist-get snapshot :phase))
         (age (che-request-diagnostics--seconds-since
               (plist-get snapshot :updated-at)))
         (chunk-count (plist-get snapshot :stream-chunk-count))
         (reasoning-count (or (plist-get snapshot :reasoning-count) 0)))
    (when (and age
               (> age che-request-diagnostics-stall-threshold)
               (zerop (or (plist-get snapshot :tools-in-flight) 0)))
      (pcase phase
        ('waiting
         "Still waiting for provider response.")
        ('streaming
         (cond
          ((> chunk-count 0) "Stream has stalled without a new chunk.")
          ;; Reasoning updates `last-chunk-at', so reaching here with a
          ;; reasoning count means thinking has stopped too.
          ((> reasoning-count 0) "Reasoning has stalled without new output.")
          (t "Stream started but no chunks have arrived yet.")))
        ('tool-loop
         "Waiting for tool follow-up resolution.")
        (_ nil)))))

(defun che-request-diagnostics-live-detail (snapshot &optional tool-events fallback)
  "Return a concise live status string for SNAPSHOT and TOOL-EVENTS.
FALLBACK is used when SNAPSHOT does not provide a better detail."
  (let* ((request-id (plist-get snapshot :id))
         (phase (plist-get snapshot :phase))
         (chunk-count (plist-get snapshot :stream-chunk-count))
         (last-chunk-at (plist-get snapshot :last-chunk-at))
         (chunk-age (and last-chunk-at
                         (truncate
                          (che-request-diagnostics--seconds-since last-chunk-at))))
         (last-event (plist-get snapshot :last-event))
         (last-summary (plist-get last-event :summary))
         (stalled (and request-id
                       (che-request-diagnostics-stall-message request-id)))
         (pending-approval
          (che-request-diagnostics--pending-approval-event tool-events))
         (latest-tool-event
          (che-request-diagnostics--latest-tool-event tool-events)))
    (cond
     (pending-approval
      (format "Approval pending for %s"
              (plist-get pending-approval :tool)))
     (stalled stalled)
     ((eq phase 'streaming)
      (let ((reasoning-count (or (plist-get snapshot :reasoning-count) 0))
            (reasoning-chars (or (plist-get snapshot :reasoning-chars) 0))
            (waited (truncate
                     (or (che-request-diagnostics--seconds-since
                          (plist-get snapshot :started-at))
                         0))))
        (cond
         ((> chunk-count 0)
          (format "Receiving response (%d chunks, last %ss ago)"
                  chunk-count
                  (or chunk-age 0)))
         ;; Thinking is work, and saying so is the difference between a
         ;; reader who waits and a reader who assumes a hang.
         ((> reasoning-count 0)
          (format "Thinking (%d chars, %ss elapsed)" reasoning-chars waited))
         ;; The seconds are the point: a number that moves says the request
         ;; is alive, and a first token can be twenty seconds out on a large
         ;; prompt.
         (t (format "Waiting for the first token (%ss)" waited)))))
     ((eq phase 'tool-loop)
      (or
       ;; A running tool, with a number that moves.  This is the case the
       ;; stall notice used to cover, and covering it with a static
       ;; summary instead would trade a wrong explanation for none: the
       ;; reader's question during a long tool call is whether anything is
       ;; still happening, and only the seconds answer it.
       (when-let* ((running (plist-get snapshot :running-tool))
                   (since (plist-get snapshot :tool-started-at)))
         (format "Running %s (%ss)"
                 running
                 (truncate (or (che-request-diagnostics--seconds-since since)
                               0))))
       last-summary
       (pcase (plist-get latest-tool-event :type)
            ('tool-call
             (format "Running %s"
                     (plist-get latest-tool-event :tool)))
            ('tool-result
             (format "Received result from %s"
                     (plist-get latest-tool-event :tool)))
            ('tool-error
             (format "Tool failed: %s"
                     (plist-get latest-tool-event :tool)))
            (_ nil))
          "Resolving tool follow-up"))
     ((eq phase 'waiting)
      (or last-summary "Waiting for provider response"))
     ((eq phase 'processing)
      (or last-summary "Processing response"))
     ((eq phase 'created)
      (or last-summary "Preparing request"))
     ((eq phase 'completed)
      (or last-summary "Completed"))
     ((eq phase 'cancelled)
      (or last-summary "Cancelled"))
     ((eq phase 'failed)
      (or (plist-get snapshot :last-error)
          last-summary
          "Request failed"))
     (t (or last-summary fallback)))))

(defun che-request-diagnostics--format-time (time)
  "Return a readable TIME string."
  (if time
      (format-time-string "%Y-%m-%d %H:%M:%S" time)
    "n/a"))

(defun che-request-diagnostics-format (id)
  "Return a formatted diagnostics string for request ID."
  (let ((snapshot (che-request-diagnostics-snapshot id)))
    (if (null snapshot)
        (format "No request diagnostics found for %s" id)
      (concat
       (format "Request: %s\n" (plist-get snapshot :id))
       (format "Mode: %s\n" (plist-get snapshot :mode))
       (format "Provider: %s\n" (plist-get snapshot :provider))
       (format "Model: %s\n" (plist-get snapshot :model))
       (format "Phase: %s\n" (plist-get snapshot :phase))
       (format "Started: %s\n" (che-request-diagnostics--format-time
                                (plist-get snapshot :started-at)))
       (format "Updated: %s\n" (che-request-diagnostics--format-time
                                (plist-get snapshot :updated-at)))
       (format "Timeout: %s\n" (or (plist-get snapshot :timeout) "n/a"))
       (format "Transport: %s\n" (or (plist-get snapshot :transport) "n/a"))
       (format "Handle live: %s\n" (if (plist-get snapshot :handle-live-p) "yes" "no"))
       (format "Process live: %s\n" (if (plist-get snapshot :process-live-p) "yes" "no"))
       (format "Stream chunks: %s\n" (plist-get snapshot :stream-chunk-count))
       (format "Last chunk: %s\n" (che-request-diagnostics--format-time
                                   (plist-get snapshot :last-chunk-at)))
       (when-let ((last-error (plist-get snapshot :last-error)))
         (format "Last error: %s\n" last-error))
       "\nEvents:\n"
       (mapconcat
        (lambda (event)
          (format "- %s %s %s"
                  (che-request-diagnostics--format-time (plist-get event :time))
                  (plist-get event :type)
                  (or (plist-get event :summary)
                      (plist-get event :phase)
                      "")))
        (plist-get snapshot :events)
        "\n")))))

(defun che-request-diagnostics-show (id)
  "Show diagnostics buffer for request ID."
  (interactive "sRequest ID: ")
  (let ((buffer (get-buffer-create (format "*che-request:%s*" id))))
    (with-current-buffer buffer
      (erase-buffer)
      (insert (che-request-diagnostics-format id))
      (goto-char (point-min))
      (view-mode 1))
    (pop-to-buffer buffer)))

(provide 'che-request-diagnostics)
