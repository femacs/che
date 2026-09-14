;;; test-chat-run-intervention.el --- Durable run control tests -*- lexical-binding: t; -*-

(require 'ert)
(require 'seq)
(require 'test-helper)
(require 'chat-run-intervention)

(defun chat-run-intervention-test--session ()
  "Return one isolated test session."
  (chat-session-create "Run intervention" 'kimi-code "k3-256k"))

(ert-deftest chat-run-intervention-round-trips-one-authoritative-record ()
  "Run control persists in session metadata without another store."
  (chat-test-with-temp-dir
   (let* ((session (chat-run-intervention-test--session))
          (record
           (chat-run-intervention-open
            session "run-1" :turn-id "turn-1" :task-id "task-1"
            :goal-id "goal-1" :plan-id "plan-1" :phase 'preparing)))
     (should (eq 'running (chat-run-intervention-state record)))
     (should (= 1 (chat-run-intervention-revision record)))
     (should (eq 'opened (chat-run-intervention-reached-boundary record)))
     (should (= 1 (length (chat-run-intervention-list session))))
     (let ((stored (chat-run-intervention-current session "run-1")))
       (should (equal "task-1" (chat-run-intervention-task-id stored)))
       (should (equal "goal-1" (chat-run-intervention-goal-id stored)))
       (should (equal "plan-1" (chat-run-intervention-plan-id stored)))))))

(ert-deftest chat-run-intervention-pause-boundary-and-resume-use-cas ()
  "Pause reaches one safe boundary and resumes without duplicate mutation."
  (chat-test-with-temp-dir
   (let* ((session (chat-run-intervention-test--session))
          (record (chat-run-intervention-open session "run-pause")))
     (setq record
           (chat-run-intervention-request
            session "run-pause" 1 'pause "operation-pause"))
     (should (eq 'pause-pending (chat-run-intervention-state record)))
     (should (= 2 (chat-run-intervention-revision record)))
     (let ((duplicate
            (chat-run-intervention-request
             session "run-pause" 1 'pause "operation-pause")))
       (should (= 2 (chat-run-intervention-revision duplicate))))
     (should-error
      (chat-run-intervention-request
       session "run-pause" 1 'resume "operation-stale")
      :type 'chat-run-intervention-stale-revision)
     (setq record
           (chat-run-intervention-reach-boundary
            session "run-pause" 2 'response-ready
            'response-persisted-before-parse "boundary-response"
            :response-ref "response-1" :next-action 'parse-response))
     (should (eq 'paused (chat-run-intervention-state record)))
     (should (eq 'resume-or-stop
                 (chat-run-intervention-next-action record)))
     (should (= 3 (chat-run-intervention-revision record)))
     (let ((duplicate
            (chat-run-intervention-reach-boundary
             session "run-pause" 2 'response-ready
             'response-persisted-before-parse "boundary-response")))
       (should (= 3 (chat-run-intervention-revision duplicate))))
     (setq record
           (chat-run-intervention-request
            session "run-pause" 3 'resume "operation-resume"))
     (should (eq 'running (chat-run-intervention-state record)))
     (should (eq 'parse-response
                 (chat-run-intervention-next-action record)))
     (should (= 4 (chat-run-intervention-revision record))))))

(ert-deftest chat-run-intervention-hold-waits-for-model-boundary ()
  "Hold remains pending until immediately before the next model request."
  (chat-test-with-temp-dir
   (let* ((session (chat-run-intervention-test--session))
          (record (chat-run-intervention-open session "run-hold")))
     (setq record
           (chat-run-intervention-request
            session "run-hold" 1 'hold "operation-hold"))
     (setq record
           (chat-run-intervention-reach-boundary
            session "run-hold" 2 'tool-batch 'tool-wave-complete
            "boundary-tool" :tool-batch-id "batch-1"
            :next-action 'prepare-next-request))
     (should (eq 'hold-pending (chat-run-intervention-state record)))
     (setq record
           (chat-run-intervention-reach-boundary
            session "run-hold" 3 'next-request 'before-model-request
            "boundary-model" :next-action 'dispatch-model))
     (should (eq 'held (chat-run-intervention-state record)))
     (should (eq 'append-resume-or-stop
                 (chat-run-intervention-next-action record))))))

(ert-deftest chat-run-intervention-stop-has-one-terminal-transition ()
  "Stop is requested and completed through distinct durable CAS updates."
  (chat-test-with-temp-dir
   (let* ((session (chat-run-intervention-test--session))
          (record (chat-run-intervention-open session "run-stop")))
     (setq record
           (chat-run-intervention-request
            session "run-stop" 1 'stop "operation-stop"))
     (should (eq 'stopping (chat-run-intervention-state record)))
     (setq record
           (chat-run-intervention-complete-stop
            session "run-stop" 2 "completion-stop"))
     (should (eq 'stopped (chat-run-intervention-state record)))
     (should (numberp (chat-run-intervention-terminal-at record)))
     (let ((duplicate
            (chat-run-intervention-complete-stop
             session "run-stop" 2 "completion-stop")))
       (should (= 3 (chat-run-intervention-revision duplicate))))
     (should-error
      (chat-run-intervention-request
       session "run-stop" 3 'resume "operation-after-stop")
      :type 'chat-run-intervention-transition-invalid))))

(ert-deftest chat-run-intervention-terminal-record-drops-execution-context ()
  "Terminal history keeps bounded tool audit facts without restart context."
  (chat-test-with-temp-dir
   (let* ((session (chat-run-intervention-test--session))
          (record (chat-run-intervention-open session "run-terminal")))
     (setq record
           (chat-run-intervention-close
            session "run-terminal" (chat-run-intervention-revision record)
            "completion-terminal" 'completed))
     ;; Exercise the compactor with deliberately opaque restart payload.  The
     ;; lifecycle transition above is separately validated and persisted; this
     ;; helper must not mutate its input while dropping the context terminal
     ;; history can never execute again.  Final tool states remain audit facts.
     (setf (chat-run-intervention-execution-context record) '((large . "state"))
           (chat-run-intervention-tool-batch record) '((large . "batch")))
     (let ((compacted
            (chat-run-intervention--compact-terminal-record record)))
       (should (chat-run-intervention-execution-context record))
       (should-not (chat-run-intervention-execution-context compacted))
       (should (equal '((large . "batch"))
                      (chat-run-intervention-tool-batch compacted))))
     (should (eq 'closed (chat-run-intervention-state record)))
     (should (eq 'completed
                 (chat-run-intervention-terminal-outcome record)))
     (let ((loaded (chat-session-load (chat-session-id session))))
       (setq record
             (chat-run-intervention-current loaded "run-terminal"))
       (should record)
       (should-not (chat-run-intervention-execution-context record))
       (should-not (chat-run-intervention-tool-batch record))))))

(ert-deftest chat-run-intervention-projects-the-active-run-for-ui ()
  "The shelf receives one bounded projection of the newest active run."
  (chat-test-with-temp-dir
   (let* ((session (chat-run-intervention-test--session))
          (record (chat-run-intervention-open session "run-visible")))
     (setq record
           (chat-run-intervention-request
            session "run-visible" (chat-run-intervention-revision record)
            'pause "pause-visible"))
     (setq record
           (chat-run-intervention-reach-boundary
            session "run-visible" (chat-run-intervention-revision record)
            'response-ready 'response-persisted-before-parse
            "boundary-visible" :next-action 'parse-response))
     (let ((projection (chat-run-intervention-ui-projection session)))
       (should (equal "run-visible" (plist-get projection :run-id)))
       (should (eq 'paused (plist-get projection :state)))
       (should (eq 'response-ready (plist-get projection :phase)))
       (should (eq 'response-persisted-before-parse
                   (plist-get projection :boundary)))
       (should (= 0 (plist-get projection :pending-tools)))
       (should (= 0 (plist-get projection :running-tools)))
       (should (numberp (plist-get projection :elapsed-seconds)))
       (should (plist-get projection :stop-enabled))))))

(ert-deftest chat-run-intervention-force-stop-terminalizes-open-tool-calls ()
  "Force stop records every unfinished call as cancelled in one durable batch."
  (chat-test-with-temp-dir
   (let* ((session (chat-run-intervention-test--session))
          (calls
           '((:id "running" :name "files_read"
              :arguments (("path" . "README.md")))
             (:id "planned" :name "shell_execute"
              :arguments (("command" . "make test")))))
          (response-ref
           (chat-run-intervention-persist-response
            session "run-force-stop" 1 "response-force-stop"
            "request-force-stop" 'kimi-code "k3-256k"
            (list :content "" :finish-reason "tool_calls"
                  :tool-calls calls))))
     (chat-run-intervention-open session "run-force-stop")
     (chat-run-intervention-plan-tool-batch
      session "run-force-stop" "batch-force-stop" response-ref 1
      (list (list :call (nth 0 calls) :idempotency 'read-only)
            (list :call (nth 1 calls) :idempotency 'non-idempotent)))
     (chat-run-intervention-start-tool-call
      session "run-force-stop" "batch-force-stop" "running" 'read-only
      "execution-running")
     (should
      (= 2 (chat-run-intervention-cancel-open-tool-calls
            session "run-force-stop" "force-stopped")))
     (let* ((batch (chat-run-intervention-current-tool-batch
                    session "run-force-stop"))
            (stored (append (alist-get 'calls batch) nil)))
       (should (equal "completed" (alist-get 'state batch)))
       (should (equal '("cancelled" "cancelled")
                      (mapcar (lambda (call) (alist-get 'status call))
                              stored)))
       (should (equal '("force-stopped" "force-stopped")
                      (mapcar (lambda (call) (alist-get 'result call))
                              stored)))
       (should (= 0 (chat-run-intervention-cancel-open-tool-calls
                     session "run-force-stop" "force-stopped")))))))

(ert-deftest chat-run-intervention-restart-normalizes-only-unsafe-states ()
  "Restart closes active execution while preserving stable pause and hold."
  (chat-test-with-temp-dir
   (let ((session (chat-run-intervention-test--session)))
     (chat-run-intervention-open session "run-running")
     (chat-run-intervention-open session "run-pause")
     (chat-run-intervention-request
      session "run-pause" 1 'pause "pause-1")
     (chat-run-intervention-open session "run-hold")
     (chat-run-intervention-request
      session "run-hold" 1 'hold "hold-1")
     (chat-run-intervention-open session "run-stop")
     (chat-run-intervention-request
      session "run-stop" 1 'stop "stop-1")
     (chat-run-intervention-open session "run-stable")
     (chat-run-intervention-request
      session "run-stable" 1 'pause "pause-stable")
     (chat-run-intervention-reach-boundary
      session "run-stable" 2 'response-ready
      'response-persisted-before-parse "stable-boundary")
     (let* ((stable-revision
             (chat-run-intervention-revision
              (chat-run-intervention-current session "run-stable")))
            (chat-run-intervention-runtime-instance-id
             "runtime-after-restart")
            (changed (chat-run-intervention-recover-after-restart session)))
       (should (= 4 (length changed)))
       (should (eq 'paused
                   (chat-run-intervention-state
                    (chat-run-intervention-current session "run-running"))))
       (should (eq 'paused
                   (chat-run-intervention-state
                    (chat-run-intervention-current session "run-pause"))))
       (should (eq 'held
                   (chat-run-intervention-state
                    (chat-run-intervention-current session "run-hold"))))
       (should (eq 'stopped
                   (chat-run-intervention-state
                    (chat-run-intervention-current session "run-stop"))))
       (should (= stable-revision
                  (chat-run-intervention-revision
                   (chat-run-intervention-current session "run-stable"))))
       (should-not (chat-run-intervention-recover-after-restart session))))))

(ert-deftest chat-run-intervention-refuses-versioned-record-without-rewrite ()
  "Versioned records fail instead of becoming a compatibility path."
  (chat-test-with-temp-dir
   (let* ((session (chat-run-intervention-test--session))
          (raw '(((schemaVersion . 3)
                  (runId . "future")
                  (revision . 1)
                  (sessionId . "session")
                  (state . "running")
                  (createdAt . 1)
                  (updatedAt . 1)))))
     (chat-session-metadata-set session 'runInterventions (vconcat raw))
     (let ((before (copy-tree
                    (chat-session-metadata-get session 'runInterventions))))
       (should-error (chat-run-intervention-list session)
                     :type 'chat-run-intervention-invalid)
       (should (equal before
                      (chat-session-metadata-get
                       session 'runInterventions)))))))

(ert-deftest chat-run-intervention-refuses-incomplete-or-aliased-storage ()
  "Stored records require one complete matching run identity."
  (chat-test-with-temp-dir
   (let* ((session (chat-run-intervention-test--session))
          (valid (chat-run-intervention-to-alist
                  (chat-run-intervention-open session "valid"))))
     (chat-session-metadata-set
      session 'runInterventions
      (vector (assq-delete-all 'runId (copy-tree valid))))
     (should-error (chat-run-intervention-list session)
                   :type 'chat-run-intervention-invalid)
     (let ((other (copy-tree valid)))
       (setcdr (assq 'sessionId other) "another-session")
       (chat-session-metadata-set session 'runInterventions (vector other))
       (should-error (chat-run-intervention-list session)
                     :type 'chat-run-intervention-invalid))
     (chat-session-metadata-set
      session 'runInterventions (vector valid (copy-tree valid)))
     (should-error (chat-run-intervention-list session)
                   :type 'chat-run-intervention-invalid)
     (chat-session-metadata-set session 'runInterventions "not-a-record-set")
     (should-error (chat-run-intervention-list session)
                   :type 'chat-run-intervention-invalid))))

(ert-deftest chat-run-intervention-events-audit-accept-and-refusal ()
  "Accepted, duplicate and refused operations all reach the event bus."
  (chat-test-with-temp-dir
   (let ((chat-event-observer-functions nil)
         events
         (session (chat-run-intervention-test--session)))
     (chat-event-add-observer
      (lambda (event)
        (when (eq 'run-intervention (chat-event-source event))
          (push (list (chat-event-type event)
                      (chat-event-payload event))
                events))))
     (chat-run-intervention-open session "run-events")
     (chat-run-intervention-request
      session "run-events" 1 'pause "pause-events")
     (chat-run-intervention-request
      session "run-events" 1 'pause "pause-events")
     (should-error
      (chat-run-intervention-request
       session "run-events" 1 'resume "resume-stale")
      :type 'chat-run-intervention-stale-revision)
     (should (= 4 (length events)))
     (should (eq 'run-intervention-conflicted (caar events)))
     (should
      (seq-some
       (lambda (entry)
         (and (eq 'run-intervention-transitioned (car entry))
              (eq t (alist-get 'idempotent (cadr entry)))))
       events)))))

(ert-deftest chat-run-intervention-events-distinguish-operation-and-boundary-ids ()
  "Audit events do not confuse requested operations with reached boundaries."
  (chat-test-with-temp-dir
   (let ((chat-event-observer-functions nil)
         events
         (session (chat-run-intervention-test--session)))
     (chat-event-add-observer
      (lambda (event)
        (when (eq 'run-intervention (chat-event-source event))
          (push event events))))
     (chat-run-intervention-open session "run-boundary-events")
     (chat-run-intervention-request
      session "run-boundary-events" 1 'pause "pause-events")
     (chat-run-intervention-reach-boundary
      session "run-boundary-events" 2 'response-ready
      'response-persisted-before-parse "response-boundary")
     (let* ((event (seq-find
                    (lambda (candidate)
                      (eq 'run-intervention-boundary-reached
                          (chat-event-type candidate)))
                    events))
            (payload (chat-event-payload event)))
       (should (equal "response-boundary"
                      (alist-get 'boundaryId payload)))
       (should-not (alist-get 'operationId payload))))))

(ert-deftest chat-run-intervention-close-is-a-stable-lifecycle-event ()
  "Run closure and durable tool transitions are stable integration events."
  (dolist (type '(run-intervention-closed
                  run-tool-batch-planned
                  run-tool-call-transitioned
                  run-tool-call-reconciled
                  run-tool-batch-recovered))
    (should (memq type chat-event-lifecycle-types))))

(ert-deftest chat-run-intervention-open-refuses-run-identity-aliasing ()
  "One run ID cannot be reopened under a different goal or plan."
  (chat-test-with-temp-dir
   (let ((session (chat-run-intervention-test--session)))
     (chat-run-intervention-open
      session "run-identity" :goal-id "goal-1" :plan-id "plan-1")
     (should-error
      (chat-run-intervention-open
       session "run-identity" :goal-id "goal-2" :plan-id "plan-1")
      :type 'chat-run-intervention-operation-conflict)
     (should-error
      (chat-run-intervention-open
       session "run-identity" :goal-id "goal-1" :plan-id "plan-2")
      :type 'chat-run-intervention-operation-conflict))))

(ert-deftest chat-run-intervention-retention-never-drops-active-records ()
  "Terminal history yields to active run control at the retention boundary."
  (chat-test-with-temp-dir
   (let ((chat-run-intervention-max-records 2)
         (session (chat-run-intervention-test--session)))
     (chat-run-intervention-open session "terminal")
     (chat-run-intervention-request session "terminal" 1 'stop "stop-old")
     (chat-run-intervention-complete-stop
      session "terminal" 2 "complete-old")
     (chat-run-intervention-open session "active-1")
     (chat-run-intervention-open session "active-2")
     (let ((ids (mapcar #'chat-run-intervention-run-id
                        (chat-run-intervention-list session))))
       (should (= 2 (length ids)))
       (should (member "active-1" ids))
       (should (member "active-2" ids))
       (should-not (member "terminal" ids))))))

(ert-deftest chat-run-intervention-closes-a-normally-finished-run ()
  "A run that ends without stop no longer occupies active retention."
  (chat-test-with-temp-dir
   (let* ((session (chat-run-intervention-test--session))
          (record (chat-run-intervention-open session "run-complete")))
     (setq record
           (chat-run-intervention-close
            session "run-complete" 1 "complete-boundary" 'completed))
     (should (eq 'closed (chat-run-intervention-state record)))
     (should (eq 'completed
                 (chat-run-intervention-terminal-outcome record)))
     (should (numberp (chat-run-intervention-terminal-at record)))
     (let ((duplicate
            (chat-run-intervention-close
             session "run-complete" 1 "complete-boundary" 'completed)))
       (should (= 2 (chat-run-intervention-revision duplicate)))))))

(ert-deftest chat-run-intervention-persists-and-rebuilds-pending-response ()
  "A pre-parse response survives a session reload without raw transport data."
  (chat-test-with-temp-dir
   (let* ((session (chat-run-intervention-test--session))
          (result
           '(:content "answer" :reasoning "thought"
             :finish-reason "tool_calls"
             :tool-calls
             ((:id "call-1" :name "files_read"
               :arguments (("path" . "README.md")))
              (:id "call-2" :name "vcs_query"
               :arguments (("operation" . "status"))))
             :raw-request "must-not-persist"
             :raw-response "must-not-persist"))
          (reference
           (chat-run-intervention-persist-response
            session "run-response" 2 "response-run-response-2"
            "request-1" 'kimi-code "k3-256k" result))
          (loaded (chat-session-load (chat-session-id session)))
          (rebuilt (chat-run-intervention-response-result loaded reference)))
     (should (equal "answer" (plist-get rebuilt :content)))
     (should (equal "thought" (plist-get rebuilt :reasoning)))
     (should (equal "tool_calls" (plist-get rebuilt :finish-reason)))
     (should (= 2 (length (plist-get rebuilt :tool-calls))))
     (should (equal '(("path" . "README.md"))
                    (plist-get (car (plist-get rebuilt :tool-calls))
                               :arguments)))
     (should-not (plist-get rebuilt :raw-request))
     (should-not (plist-get rebuilt :raw-response))
     (should (chat-run-intervention-clear-response loaded reference))
     (should-not (chat-run-intervention-response-result loaded reference)))))

(ert-deftest chat-run-intervention-persists-assistant-artifact-references ()
  "Pending provider artifacts survive reload without embedding their bytes."
  (chat-test-with-temp-dir
   (let* ((chat-attachment-directory (expand-file-name "attachments/" temp-dir))
          (session (chat-run-intervention-test--session))
          (session-id (chat-session-id session))
          (run-id "run-provider-artifact")
          (artifact
           (chat-content-attach-artifact
            "provider binary" "chart.png" "image/png"
            (chat-content-artifact-provenance-create
             'assistant session-id run-id)))
          (parts (list (chat-content-text-part "answer") artifact))
          (reference
           (chat-run-intervention-persist-response
            session run-id 1 "response-provider-artifact" "request-provider"
            'gemini "gemini-fixture"
            (list :content "answer" :content-parts parts
                  :raw-response "cHJvdmlkZXIgYmluYXJ5")))
          (session-file (chat-session--file-name session-id))
          (wire (with-temp-buffer
                  (insert-file-contents session-file)
                  (buffer-string)))
          (loaded (chat-session-load session-id))
          (rebuilt (chat-run-intervention-response-result loaded reference))
          (rebuilt-parts (plist-get rebuilt :content-parts)))
     (should (equal '(text image)
                    (mapcar #'chat-content-part-type rebuilt-parts)))
     (should (equal (chat-content-part-attachment-id artifact)
                    (chat-content-part-attachment-id (nth 1 rebuilt-parts))))
     (should-not (string-match-p "provider binary" wire))
     (should-not (string-match-p "cHJvdmlkZXIgYmluYXJ5" wire)))))

(ert-deftest chat-run-intervention-refuses-wrong-assistant-artifact-owner ()
  "A pending response cannot claim an artifact owned by a tool call."
  (chat-test-with-temp-dir
   (let* ((chat-attachment-directory (expand-file-name "attachments/" temp-dir))
          (session (chat-run-intervention-test--session))
          (part
           (chat-content-attach-artifact
            "bytes" "report.bin" "application/octet-stream"
            (chat-content-artifact-provenance-create
             'tool (chat-session-id session) "run-owner" "call-owner"))))
     (should-error
      (chat-run-intervention-persist-response
       session "run-owner" 1 "response-owner" "request-owner"
       'gemini "gemini-fixture"
       (list :content "" :content-parts (list part)))
      :type 'chat-run-intervention-invalid))))

(ert-deftest chat-run-intervention-enriches-text-parsed-tool-calls-once ()
  "Tool calls parsed after persistence join the response before effects."
  (chat-test-with-temp-dir
   (let* ((session (chat-run-intervention-test--session))
          (call '(:id "parsed-1" :name "files_read"
                  :arguments (("path" . "README.md"))))
          (reference
           (chat-run-intervention-persist-response
            session "run-parsed" 1 "response-parsed" "request-parsed"
            'kimi-code "k3-256k"
            '(:content "text encoded call" :finish-reason "stop"))))
     (chat-run-intervention-set-response-tool-calls
      session reference (list call))
     (should (equal (list call)
                    (plist-get
                     (chat-run-intervention-response-result session reference)
                     :tool-calls)))
     (should (equal reference
                    (chat-run-intervention-set-response-tool-calls
                     session reference (list call))))
     (should-error
      (chat-run-intervention-set-response-tool-calls
       session reference
       '((:id "parsed-2" :name "shell_execute"
          :arguments (("command" . "publish")))))
      :type 'chat-run-intervention-operation-conflict))))

(ert-deftest chat-run-intervention-persists-ordered-tool-call-lifecycle ()
  "One durable batch retains call order, classifications and bounded results."
  (chat-test-with-temp-dir
   (let* ((session (chat-run-intervention-test--session))
          (calls
           '((:id "read-1" :name "files_read"
              :arguments (("path" . "README.md")))
             (:id "write-1" :name "files_write"
              :arguments (("path" . "notes.txt") ("content" . "done")))))
          (response-ref
           (chat-run-intervention-persist-response
            session "run-batch" 1 "response-batch" "request-batch"
            'kimi-code "k3-256k"
            (list :content "" :finish-reason "tool_calls"
                  :tool-calls calls)))
          batch)
     (chat-run-intervention-open session "run-batch")
     (setq batch
           (chat-run-intervention-plan-tool-batch
            session "run-batch" "batch-1" response-ref 1
            (list (list :call (nth 0 calls) :idempotency 'read-only)
                  (list :call (nth 1 calls) :idempotency 'non-idempotent))))
     (should (equal "batch-1" (alist-get 'batchId batch)))
     (should
      (equal '("read-1" "write-1")
             (mapcar (lambda (entry) (alist-get 'callId entry))
                     (append (alist-get 'calls batch) nil))))
     (chat-run-intervention-start-tool-call
      session "run-batch" "batch-1" "read-1" 'read-only)
     (chat-run-intervention-finish-tool-call
      session "run-batch" "batch-1" "read-1" 'succeeded
      (propertize "contents" 'face 'bold)
      :execution-id "execution-read")
     (chat-run-intervention-finish-tool-call
      session "run-batch" "batch-1" "write-1" 'failed "permission denied")
     (setq batch
           (chat-run-intervention-current-tool-batch session "run-batch"))
     (let ((stored (append (alist-get 'calls batch) nil)))
       (should (equal '(succeeded failed)
                      (mapcar (lambda (entry)
                                (intern (alist-get 'status entry)))
                              stored)))
       (should (equal "execution-read"
                      (alist-get 'executionId (nth 0 stored))))
       (should (equal '("contents" "permission denied")
                      (mapcar (lambda (entry) (alist-get 'result entry))
                              stored)))
       (should-not
        (text-properties-at 0 (alist-get 'result (nth 0 stored)))))
     (let ((continuation
            (chat-run-intervention-reconstruct-continuation
             session "run-batch")))
       (should (plist-get continuation :ready))
       (should-not (plist-get continuation :pending-calls))
       (should (equal '("contents" "permission denied")
                      (plist-get continuation :tool-results)))
       (should (equal '(nil t)
                      (plist-get continuation :tool-failures)))))))

(ert-deftest chat-run-intervention-restores-tool-artifacts-with-exact-owner ()
  "A completed artifact survives batch persistence and restart reconstruction."
  (chat-test-with-temp-dir
   (let* ((chat-attachment-directory (expand-file-name "attachments/" temp-dir))
          (session (chat-run-intervention-test--session))
          (session-id (chat-session-id session))
          (run-id "run-artifact")
          (call-id "call-artifact")
          (call `(:id ,call-id :name "render_report" :arguments nil))
          (response-ref
           (chat-run-intervention-persist-response
            session run-id 1 "response-artifact" "request-artifact"
            'kimi-code "k3-256k"
            (list :content "" :finish-reason "tool_calls"
                  :tool-calls (list call))))
          (part
           (chat-content-attach-artifact
            "artifact body" "report.txt" "text/plain"
            (chat-content-artifact-provenance-create
             'tool session-id run-id call-id))))
     (chat-run-intervention-open session run-id)
     (chat-run-intervention-plan-tool-batch
      session run-id "batch-artifact" response-ref 1
      (list (list :call call :idempotency 'read-only)))
     (chat-run-intervention-finish-tool-call
      session run-id "batch-artifact" call-id 'succeeded "saved"
      :content-parts (list part))
     (setq session (chat-session-load session-id))
     (let* ((continuation
             (chat-run-intervention-reconstruct-continuation session run-id))
            (restored (car (plist-get continuation :tool-content-parts))))
       (should (plist-get continuation :ready))
       (should (equal '("saved")
                      (plist-get continuation :tool-results)))
       (should (= 1 (length restored)))
       (should (equal (chat-content-part-attachment-id part)
                      (chat-content-part-attachment-id (car restored))))
       (should
        (equal call-id
               (alist-get
                'toolCallId
                (alist-get 'provenance
                           (chat-content-part-metadata (car restored))))))))))

(ert-deftest chat-run-intervention-restart-never-replays-unknown-effects ()
  "Restart classifies unresolved calls without returning them as executable."
  (chat-test-with-temp-dir
   (let* ((session (chat-run-intervention-test--session))
          (calls
           '((:id "read-running" :name "files_read"
              :arguments (("path" . "README.md")))
             (:id "write-running" :name "shell_execute"
              :arguments (("command" . "publish")))
             (:id "not-started" :name "vcs_query"
              :arguments (("operation" . "status")))))
          (response-ref
           (chat-run-intervention-persist-response
            session "run-restart-batch" 2 "response-restart-batch"
            "request-restart" 'kimi-code "k3-256k"
            (list :content "" :finish-reason "tool_calls"
                  :tool-calls calls))))
     (chat-run-intervention-open session "run-restart-batch")
     (chat-run-intervention-plan-tool-batch
      session "run-restart-batch" "batch-restart" response-ref 2
      (list (list :call (nth 0 calls) :idempotency 'read-only)
            (list :call (nth 1 calls) :idempotency 'non-idempotent)
            (list :call (nth 2 calls) :idempotency 'read-only)))
     (chat-run-intervention-start-tool-call
      session "run-restart-batch" "batch-restart"
      "read-running" 'read-only)
     (chat-run-intervention-start-tool-call
      session "run-restart-batch" "batch-restart"
      "write-running" 'non-idempotent)
     (let ((same-runtime (chat-session-load (chat-session-id session))))
       (should
        (equal '(running running planned)
               (mapcar
                (lambda (entry) (intern (alist-get 'status entry)))
                (append
                 (alist-get
                  'calls
                  (chat-run-intervention-current-tool-batch
                   same-runtime "run-restart-batch"))
                 nil)))))
     (let ((chat-run-intervention-runtime-instance-id
            "runtime-after-restart"))
       (setq session (chat-session-load (chat-session-id session))))
     (let* ((record
             (chat-run-intervention-current session "run-restart-batch"))
            (batch (chat-run-intervention-current-tool-batch
                    session "run-restart-batch"))
            (stored (append (alist-get 'calls batch) nil))
            (continuation
             (chat-run-intervention-reconstruct-continuation
              session "run-restart-batch")))
       (should (eq 'paused (chat-run-intervention-state record)))
       (should (eq 'reconcile-effects
                   (chat-run-intervention-next-action record)))
       (should
        (equal '(unknown-after-restart unknown-after-restart planned)
               (mapcar (lambda (entry)
                         (intern (alist-get 'status entry)))
                       stored)))
       (should
        (equal '(observe-before-retry needs-attention nil)
               (mapcar (lambda (entry)
                         (when-let ((value
                                    (alist-get 'restartDisposition entry)))
                           (intern value)))
                       stored)))
       (should-not (plist-get continuation :ready))
       (should (equal '("not-started")
                      (mapcar (lambda (call) (plist-get call :id))
                              (plist-get continuation :pending-calls))))
       (should (equal '("read-running" "write-running")
                      (mapcar (lambda (entry) (plist-get entry :call-id))
                              (plist-get continuation :unknown-calls))))))))

(ert-deftest chat-run-intervention-reconciliation-requires-observation-or-renewal ()
  "An unknown attempt becomes planned only through explicit safe evidence."
  (chat-test-with-temp-dir
   (let* ((session (chat-run-intervention-test--session))
          (calls
           '((:id "read" :name "files_read" :arguments (("path" . "a")))
             (:id "write" :name "shell_execute"
              :arguments (("command" . "publish")))))
          (response-ref
           (chat-run-intervention-persist-response
            session "run-reconcile" 1 "response-reconcile" "request"
            'kimi-code "k3-256k"
            (list :content "" :finish-reason "tool_calls"
                  :tool-calls calls))))
     (chat-run-intervention-open session "run-reconcile")
     (chat-run-intervention-plan-tool-batch
      session "run-reconcile" "batch-reconcile" response-ref 1
      (list (list :call (nth 0 calls) :idempotency 'read-only)
            (list :call (nth 1 calls) :idempotency 'non-idempotent)))
     (chat-run-intervention-start-tool-call
      session "run-reconcile" "batch-reconcile" "read" 'read-only)
     (chat-run-intervention-start-tool-call
      session "run-reconcile" "batch-reconcile" "write" 'non-idempotent)
     (let ((chat-run-intervention-runtime-instance-id
            "runtime-after-restart"))
       (chat-run-intervention-recover-after-restart session))
     (should-error
      (chat-run-intervention-reconcile-tool-call
       session "run-reconcile" "batch-reconcile" "read" 'retry))
     (chat-run-intervention-reconcile-tool-call
      session "run-reconcile" "batch-reconcile" "read" 'retry
      :postcondition 'absent)
     (should-error
      (chat-run-intervention-reconcile-tool-call
       session "run-reconcile" "batch-reconcile" "write" 'retry
       :postcondition 'absent))
     (chat-run-intervention-reconcile-tool-call
      session "run-reconcile" "batch-reconcile" "write" 'retry
      :postcondition 'absent :renewed-authorization t)
     (let ((continuation
            (chat-run-intervention-reconstruct-continuation
             session "run-reconcile")))
       (should (plist-get continuation :ready))
       (should (equal '("read" "write")
                      (mapcar (lambda (call) (plist-get call :id))
                              (plist-get continuation :pending-calls))))))))

(ert-deftest chat-run-intervention-refuses-tampered-tool-batch ()
  "A changed call identity cannot silently enter a restart continuation."
  (chat-test-with-temp-dir
   (let* ((session (chat-run-intervention-test--session))
          (call '(:id "call" :name "files_read"
                  :arguments (("path" . "README.md"))))
          (response-ref
           (chat-run-intervention-persist-response
            session "run-tamper" 1 "response-tamper" "request"
            'kimi-code "k3-256k"
            (list :content "" :finish-reason "tool_calls"
                  :tool-calls (list call)))))
     (chat-run-intervention-open session "run-tamper")
     (chat-run-intervention-plan-tool-batch
      session "run-tamper" "batch-tamper" response-ref 1
      (list (list :call call :idempotency 'read-only)))
     (let* ((raw (chat-session-metadata-get session 'runInterventions))
            (record (aref raw 0))
            (batch (alist-get 'toolBatch record))
            (stored-call (aref (alist-get 'calls batch) 0)))
       (setcdr (assq 'name stored-call) "shell_execute")
       (should-error (chat-run-intervention-current session "run-tamper")
                     :type 'chat-run-intervention-invalid)))))

(ert-deftest chat-run-intervention-load-isolates-invalid-current-state ()
  "Invalid run control fails closed without taking down Session loading."
  (chat-test-with-temp-dir
   (let* ((chat-session-directory temp-dir)
          (chat-session-auto-save nil)
          (session (chat-run-intervention-test--session)))
     (chat-session-add-message
      session (make-chat-message :id "kept" :role :user :content "keep"))
     (chat-session-metadata-set session 'runInterventions "invalid")
     (chat-session-save session)
     (let* ((loaded (chat-session-load (chat-session-id session)))
            (recovery-error
             (chat-session-metadata-get
              loaded 'runInterventionRecoveryError)))
       (should loaded)
       (should (equal '("kept")
                      (mapcar #'chat-message-id
                              (chat-session-messages loaded))))
       (should (equal "invalid"
                      (chat-session-metadata-get
                       loaded 'runInterventions)))
       (should (equal "invalid-current-state"
                      (alist-get 'kind recovery-error)))
       (should-error (chat-run-intervention-list loaded)
                     :type 'chat-run-intervention-invalid)))))

(provide 'test-chat-run-intervention)
;;; test-chat-run-intervention.el ends here
