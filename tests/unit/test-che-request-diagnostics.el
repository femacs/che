;;; test-che-request-diagnostics.el --- Tests for request diagnostics -*- lexical-binding: t -*-

;;; Code:

(require 'ert)
(require 'test-helper)
(require 'che-request-diagnostics)

(ert-deftest che-request-diagnostics-records-events-and-snapshots ()
  "Test diagnostics traces record lifecycle data."
  (let* ((che-request-diagnostics--traces (make-hash-table :test 'equal))
         (id (che-request-diagnostics-create 'chat 'kimi-code 'kimi-code)))
    (che-request-diagnostics-record
     id
     'request-dispatched
     :transport 'async
     :timeout 30
     :summary "Dispatch")
    (che-request-diagnostics-record id 'stream-chunk :summary "Chunk")
    (let ((snapshot (che-request-diagnostics-snapshot id)))
      (should (equal (plist-get snapshot :phase) 'streaming))
      (should (equal (plist-get snapshot :transport) 'async))
      (should (= (plist-get snapshot :timeout) 30))
      (should (= (plist-get snapshot :stream-chunk-count) 1)))))

(ert-deftest che-request-diagnostics-stall-message-reflects-phase ()
  "Test stall messages distinguish waiting and streaming states."
  (let* ((che-request-diagnostics--traces (make-hash-table :test 'equal))
         (che-request-diagnostics-stall-threshold 0)
         (id (che-request-diagnostics-create 'chat 'kimi-code 'kimi-code)))
    (che-request-diagnostics-record id 'request-dispatched :summary "Waiting")
    (sleep-for 0.01)
    (should (string-match-p
             "Still waiting"
             (che-request-diagnostics-stall-message id)))
    (che-request-diagnostics-record id 'stream-started :summary "Stream")
    (sleep-for 0.01)
    (should (string-match-p
             "no chunks"
             (che-request-diagnostics-stall-message id)))))

(ert-deftest che-request-diagnostics-notifies-subscribed-observers ()
  "Test request diagnostics observers receive recorded events."
  (let* ((che-request-diagnostics--traces (make-hash-table :test 'equal))
         (che-request-diagnostics--observers (make-hash-table :test 'equal))
         (id (che-request-diagnostics-create 'chat 'kimi-code 'kimi-code))
         captured)
    (che-request-diagnostics-subscribe
     id
     (lambda (request-id _trace event)
       (setq captured (list request-id (plist-get event :type)))))
    (che-request-diagnostics-record id 'stream-chunk :summary "Chunk")
    (should (equal captured (list id 'stream-chunk)))))

(ert-deftest che-request-diagnostics-samples-stream-history-with-exact-counts ()
  "Chunk counters stay exact while repetitive history remains bounded."
  (let* ((che-request-diagnostics--traces (make-hash-table :test 'equal))
         (id (che-request-diagnostics-create 'chat 'kimi-code 'kimi-code)))
    (dotimes (_ 120)
      (che-request-diagnostics-record id 'stream-chunk :summary "Chunk"))
    (let ((snapshot (che-request-diagnostics-snapshot id)))
      (should (= (plist-get snapshot :stream-chunk-count) 120))
      ;; request-created plus stream checkpoints 1, 50 and 100.
      (should (= (length (plist-get snapshot :events)) 4)))))

(ert-deftest che-request-diagnostics-live-detail-prefers-approval-context ()
  "Test live detail surfaces pending approvals before generic phases."
  (should (string=
           (che-request-diagnostics-live-detail
            '(:phase tool-loop)
            '((:type approval-pending :tool "files_write")))
           "Approval pending for files_write")))

(ert-deftest che-request-diagnostics-live-detail-summarizes-streaming ()
  "Test live detail summarizes streaming chunk progress."
  (let ((detail (che-request-diagnostics-live-detail
                 (list :phase 'streaming
                       :stream-chunk-count 4
                       :last-chunk-at (current-time)))))
    (should (string-match-p "Receiving response (4 chunks" detail))))

(ert-deftest che-request-diagnostics-caps-retained-events ()
  "Test old events are dropped once the per trace limit is exceeded."
  (let ((che-request-diagnostics--traces (make-hash-table :test 'equal))
        (che-request-diagnostics-max-events 5))
    (let ((id (che-request-diagnostics-create 'chat 'kimi 'kimi nil)))
      (dotimes (index 10)
        (che-request-diagnostics-record id 'custom :n index))
      (let ((events (plist-get (che-request-diagnostics-snapshot id) :events)))
        (should (= (length events) 5))
        ;; Snapshot order stays chronological, newest retained.
        (should (= (plist-get (car events) :n) 5))
        (should (= (plist-get (car (last events)) :n) 9))))))

(ert-deftest che-request-diagnostics-raw-capture-is-off-and-separate-by-default ()
  "Raw provider data never enters ordinary diagnostics or observers."
  (let* ((che-request-diagnostics--traces (make-hash-table :test 'equal))
         (che-request-diagnostics--observers (make-hash-table :test 'equal))
         (che-request-diagnostics-raw-capture-enabled nil)
         (id (che-request-diagnostics-create 'chat 'deepseek "model"))
         observed)
    (che-request-diagnostics-subscribe
     id (lambda (&rest event) (push event observed)))
    (che-request-diagnostics-record-raw
     id 'request "private prompt" "application/json")
    (should-not observed)
    (should-not (plist-member (che-request-diagnostics-snapshot id)
                              :raw-events))
    (let ((raw (che-request-diagnostics-raw-snapshot id)))
      (should-not (plist-get raw :capture-enabled))
      (should-not (plist-get raw :events)))))

(ert-deftest che-request-diagnostics-raw-capture-enforces-all-byte-limits ()
  "Raw capture keeps valid UTF-8 and applies event, count and request caps."
  (let* ((che-request-diagnostics--traces (make-hash-table :test 'equal))
         (che-request-diagnostics-raw-capture-enabled t)
         (che-request-diagnostics-raw-max-events 2)
         (che-request-diagnostics-raw-max-event-bytes 7)
         (che-request-diagnostics-raw-max-request-bytes 10)
         (id (che-request-diagnostics-create 'chat 'deepseek "model")))
    (che-request-diagnostics-record-raw id 'request "汉字abc" "application/json")
    (che-request-diagnostics-record-raw id 'response "xyz123" "application/json")
    (che-request-diagnostics-record-raw id 'response "discarded" "application/json")
    (let* ((raw (che-request-diagnostics-raw-snapshot id))
           (events (plist-get raw :events))
           (policy (plist-get raw :policy)))
      (should (= 2 (length events)))
      (should (= 10 (plist-get raw :retained-bytes)))
      (should (= 2 (plist-get raw :truncated-events)))
      (should (= 1 (plist-get raw :dropped-events)))
      (should (equal "汉字a" (plist-get (car events) :data)))
      (should (= 7 (string-bytes (plist-get (car events) :data))))
      (should (equal "xyz" (plist-get (cadr events) :data)))
      (should (equal "session-private-raw"
                     (alist-get 'data_classification policy)))
      (should (equal "request-lifetime"
                     (alist-get 'retention_policy policy)))
      (should-not (string-match-p
                   "汉字\\|xyz"
                   (prin1-to-string
                    (che-request-diagnostics-snapshot id)))))))

(ert-deftest che-request-diagnostics-raw-capture-dies-with-the-request ()
  "Request-lifetime raw capture disappears when its trace is cleared."
  (let* ((che-request-diagnostics--traces (make-hash-table :test 'equal))
         (che-request-diagnostics-raw-capture-enabled t)
         (id (che-request-diagnostics-create 'chat 'deepseek "model")))
    (che-request-diagnostics-record-raw id 'response "private")
    (should (plist-get (che-request-diagnostics-raw-snapshot id) :events))
    (che-request-diagnostics-clear id)
    (should-not (che-request-diagnostics-raw-snapshot id))))

;; ------------------------------------------------------------------
;; Reasoning is arriving data
;; ------------------------------------------------------------------

(ert-deftest che-request-diagnostics-counts-reasoning-chunks ()
  "Reasoning was recorded nowhere, so thinking read as having produced nothing."
  (let ((che-request-diagnostics--traces (make-hash-table :test 'equal)))
    (let ((id (che-request-diagnostics-create 'chat 'kimi 'kimi nil)))
      (che-request-diagnostics-record id 'stream-reasoning :chars 10)
      (che-request-diagnostics-record id 'stream-reasoning :chars 15)
      (let ((snapshot (che-request-diagnostics-snapshot id)))
        (should (= (plist-get snapshot :reasoning-count) 2))
        ;; The delta accumulates; assigning it would report 15 as the total.
        (should (= (plist-get snapshot :reasoning-chars) 25))))))

(ert-deftest che-request-diagnostics-reasoning-keeps-a-request-alive ()
  "A reasoning chunk counts as progress, so the stall clock restarts."
  (let ((che-request-diagnostics--traces (make-hash-table :test 'equal)))
    (let ((id (che-request-diagnostics-create 'chat 'kimi 'kimi nil)))
      (che-request-diagnostics-record id 'stream-reasoning :chars 10)
      (should (plist-get (che-request-diagnostics-snapshot id) :last-chunk-at)))))

(ert-deftest che-request-diagnostics-says-thinking-while-reasoning-arrives ()
  "Naming the work is what stops a reader assuming a hang."
  (let ((detail (che-request-diagnostics-live-detail
                 (list :phase 'streaming
                       :stream-chunk-count 0
                       :reasoning-count 3
                       :reasoning-chars 420
                       :started-at (current-time)))))
    (should (string-match-p "Thinking (420 chars" detail))))

(ert-deftest che-request-diagnostics-counts-the-wait-for-a-first-token ()
  "A number that moves is the difference between waiting and giving up.

A large prompt can be twenty seconds from its first token, and the message
before this said only that the stream had started."
  (let ((detail (che-request-diagnostics-live-detail
                 (list :phase 'streaming
                       :stream-chunk-count 0
                       :reasoning-count 0
                       :started-at (time-subtract (current-time) 7)))))
    (should (string-match-p "Waiting for the first token (7s)" detail))))

(ert-deftest che-request-diagnostics-stall-tells-reasoning-from-nothing ()
  "Saying no chunks arrived while reasoning arrived is simply untrue."
  (let ((che-request-diagnostics--traces (make-hash-table :test 'equal))
        (che-request-diagnostics-stall-threshold 0))
    (let ((id (che-request-diagnostics-create 'chat 'kimi 'kimi nil)))
      (che-request-diagnostics-record id 'stream-started)
      (should (string-match-p
               "no chunks have arrived"
               (che-request-diagnostics-stall-message id)))
      (che-request-diagnostics-record id 'stream-reasoning :chars 10)
      (should (string-match-p
               "Reasoning has stalled"
               (che-request-diagnostics-stall-message id))))))

;; ------------------------------------------------------------------
;; A running tool is not a stalled stream
;; ------------------------------------------------------------------

(ert-deftest che-request-diagnostics-a-running-tool-is-not-a-stall ()
  "Silence with a known cause is not reported as a failure.

This was the worst message in the interface.  A subagent worked for two
and a half minutes; the main request, waiting on it, was reported as
\"Stream has stalled without a new chunk\".  The stream had finished
normally -- what was in progress was something the stream had asked for --
so the notice named the wrong component and implied a failure that had
not happened, and was read as one."
  (let ((che-request-diagnostics--traces (make-hash-table :test 'equal))
        (che-request-diagnostics-stall-threshold 0))
    (let ((id (che-request-diagnostics-create 'chat 'kimi 'kimi nil)))
      (che-request-diagnostics-record id 'stream-chunk)
      ;; Before the tool starts, silence has no known cause and is a stall.
      (should (che-request-diagnostics-stall-message id))
      (che-request-diagnostics-record-tool-event
       id '(:type tool-call :tool "work_task_start"))
      (should-not (che-request-diagnostics-stall-message id))
      ;; And once the tool is done, silence is unexplained again.
      (che-request-diagnostics-record-tool-event
       id '(:type tool-result :tool "work_task_start"))
      (should (che-request-diagnostics-stall-message id)))))

(ert-deftest che-request-diagnostics-tools-in-flight-are-counted ()
  "Counted, not flagged, because one step can call several tools.

A flag cleared by the first result would report the tools still running
as silence, which is the bug this replaces in a smaller form."
  (let ((che-request-diagnostics--traces (make-hash-table :test 'equal))
        (che-request-diagnostics-stall-threshold 0))
    (let ((id (che-request-diagnostics-create 'chat 'kimi 'kimi nil)))
      (che-request-diagnostics-record-tool-event
       id '(:type tool-call :tool "files_read"))
      (che-request-diagnostics-record-tool-event
       id '(:type tool-call :tool "files_grep"))
      (should (= 2 (plist-get (che-request-diagnostics-snapshot id)
                              :tools-in-flight)))
      (che-request-diagnostics-record-tool-event
       id '(:type tool-result :tool "files_read"))
      (should-not (che-request-diagnostics-stall-message id))
      (che-request-diagnostics-record-tool-event
       id '(:type tool-result :tool "files_grep"))
      (should (zerop (plist-get (che-request-diagnostics-snapshot id)
                                :tools-in-flight)))
      (should (che-request-diagnostics-stall-message id)))))

(ert-deftest che-request-diagnostics-a-failed-tool-also-ends-its-silence ()
  "A tool that errors has stopped running, whatever its result was."
  (let ((che-request-diagnostics--traces (make-hash-table :test 'equal))
        (che-request-diagnostics-stall-threshold 0))
    (let ((id (che-request-diagnostics-create 'chat 'kimi 'kimi nil)))
      (che-request-diagnostics-record-tool-event
       id '(:type tool-call :tool "shell_execute"))
      (che-request-diagnostics-record-tool-event
       id '(:type tool-error :tool "shell_execute"))
      (should (zerop (plist-get (che-request-diagnostics-snapshot id)
                                :tools-in-flight)))
      (should (che-request-diagnostics-stall-message id)))))

(ert-deftest che-request-diagnostics-a-running-tool-is-reported-with-seconds ()
  "Not flagging a stall is not enough; the wait has to be explained.

The reader's question during a long tool call is whether anything is
still happening, and only a number that moves answers it."
  (let ((detail (che-request-diagnostics-live-detail
                 (list :phase 'tool-loop
                       :running-tool "work_task_start"
                       :tool-started-at (time-subtract (current-time) 42)))))
    (should (string-match-p "Running work_task_start (42s)" detail))))

(ert-deftest che-request-diagnostics-a-tool-call-puts-the-request-in-its-loop ()
  "The phase follows what the request is doing.

It stayed on `streaming' through the whole tool call, which is what let
the stall notice describe a finished stream as a stalled one."
  (let ((che-request-diagnostics--traces (make-hash-table :test 'equal)))
    (let ((id (che-request-diagnostics-create 'chat 'kimi 'kimi nil)))
      (che-request-diagnostics-record id 'stream-chunk)
      (should (eq 'streaming
                  (plist-get (che-request-diagnostics-snapshot id) :phase)))
      (che-request-diagnostics-record-tool-event
       id '(:type tool-call :tool "files_read"))
      (should (eq 'tool-loop
                  (plist-get (che-request-diagnostics-snapshot id) :phase)))
      (should (equal "files_read"
                     (plist-get (che-request-diagnostics-snapshot id)
                                :running-tool))))))

(provide 'test-che-request-diagnostics)
