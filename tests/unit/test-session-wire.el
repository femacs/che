;;; test-session-wire.el --- The session event stream -*- lexical-binding: t; -*-

;;; Commentary:

;; What the stream must hold, and what it must refuse to hold.
;;
;; The refusals matter more than the contents here.  The file this replaces
;; grew to 119MB because one clause printed a structure that reaches the
;; whole session, so the tests that earn their place are the ones that fail
;; if that becomes possible again: a cap on one record, a cap on the file, a
;; projection for every event type with no fallback to catch the ones nobody
;; thought about.

;;; Code:

(require 'ert)
(require 'che-session-wire)
(require 'che-agent-wire)

(defmacro che-test-with-wire (&rest body)
  "Run BODY with a session directory and stream counters of its own."
  `(che-test-with-temp-dir
    (let ((che-session-wire--sequences (make-hash-table :test 'equal))
          (che-session-wire--sizes (make-hash-table :test 'equal))
          (che-session-wire-enabled t))
      ,@body)))

;; ------------------------------------------------------------------
;; The envelope
;; ------------------------------------------------------------------

(ert-deftest che-wire-a-record-carries-its-session-and-kind ()
  "Every record says which session and which kind it belongs to.
The file it replaces said neither, which is why no question could be
asked of it."
  (che-test-with-wire
   (che-session-wire-record "s1" 'turn-start '((step . 2)))
   (let ((record (car (che-session-wire-read "s1"))))
     (should (equal "s1" (alist-get 'session_id record)))
     (should (equal "turn-start" (alist-get 'kind record)))
     (should (= che-session-wire-policy-profile
                (alist-get 'policy record)))
     (let ((policy (che-session-wire-policy
                    (alist-get 'policy record))))
       (should (equal "session-private-metadata"
                      (alist-get 'data_classification policy)))
       (should (equal "bounded-rotating-session-wire"
                      (alist-get 'retention_policy policy)))
       (should (equal "allowlisted-summary-only"
                      (alist-get 'content_policy policy))))
     (should-not (assq 'schema_version record))
     (should (integerp (alist-get 'timestamp_ms record))))))

(ert-deftest che-wire-sequence-numbers-do-not-repeat-or-skip ()
  "Records are numbered in order, one apiece."
  (che-test-with-wire
   (dotimes (i 5) (che-session-wire-record "s1" 'turn-start nil))
   (should (equal '(1 2 3 4 5)
                  (mapcar (lambda (r) (alist-get 'seq r))
                          (che-session-wire-read "s1"))))))

(ert-deftest che-wire-a-reopened-stream-keeps-counting ()
  "Numbering continues from the file, not from one.
Restarting Emacs mid-session must not produce two records that claim the
same position."
  (che-test-with-wire
   (dotimes (i 3) (che-session-wire-record "s1" 'turn-start nil))
   (che-session-wire-forget "s1")
   (che-session-wire-record "s1" 'turn-start nil)
   (should (equal '(1 2 3 4)
                  (mapcar (lambda (r) (alist-get 'seq r))
                          (che-session-wire-read "s1"))))))

(ert-deftest che-wire-grouping-lives-in-the-envelope ()
  "A turn and a step are readable without knowing the kind's shape."
  (che-test-with-wire
   (che-session-wire-record "s1" 'stream-chunk '((chars . 10))
                             '((turn_id . 4) (step . 2)))
   (let ((record (car (che-session-wire-read "s1"))))
     (should (equal 4 (alist-get 'turn_id record)))
     (should (equal 2 (alist-get 'step record))))))

(ert-deftest che-wire-a-torn-last-line-does-not-lose-the-rest ()
  "A crash mid-append costs the last line, not the history.
An append-only file can end anywhere, and refusing to read one that does
would mean losing a session to a power cut."
  (che-test-with-wire
   (che-session-wire-record "s1" 'turn-start nil)
   (che-session-wire-record "s1" 'agent-end '((status . "completed")))
   (let ((file (che-session-wire-file "s1")))
     (write-region "{\"seq\":3,\"kind\":\"tru" nil file t 'silent))
   (should (equal 2 (length (che-session-wire-read "s1"))))))

;; ------------------------------------------------------------------
;; The caps
;; ------------------------------------------------------------------

(ert-deftest che-wire-an-oversized-payload-becomes-a-note ()
  "A record too large to keep is replaced, not dropped.
Dropping it would leave a gap in the sequence, which reads as a lost
event rather than an oversized one."
  (che-test-with-wire
   (let ((che-session-wire-max-record-bytes 512))
     (che-session-wire-record "s1" 'response
                               (list (cons 'oops (make-string 4096 ?x)))))
   (let* ((record (car (che-session-wire-read "s1")))
          (payload (alist-get 'payload record)))
     (should (equal 1 (alist-get 'seq record)))
     (should (eq t (alist-get 'truncated payload)))
     (should (> (alist-get 'original_bytes payload) 4096))
     (should (< (length (json-encode record)) 1024)))))

(ert-deftest che-wire-a-full-stream-is-archived-not-grown ()
  "The stream starts over once it reaches its cap, keeping the old part."
  (che-test-with-wire
   (let ((che-session-wire-max-bytes 400))
     (dotimes (i 20)
       (che-session-wire-record "s1" 'turn-start (list (cons 'i i)))))
   (should (file-exists-p (che-session-wire--archive-file "s1" 1)))
   (let ((kinds (mapcar (lambda (r) (alist-get 'kind r))
                        (che-session-wire-read "s1"))))
     (should (member "wire-archived" kinds)))))

(ert-deftest che-wire-read-all-crosses-every-archive-in-sequence ()
  "Complete reading reconstructs one history across numbered files."
  (che-test-with-wire
   (let ((che-session-wire-max-bytes 400))
     (dotimes (i 30)
       (che-session-wire-record "s1" 'turn-start `((i . ,i)))))
   (let ((records (che-session-wire-read-all "s1")))
     (should (> (length (che-session-wire--archive-files "s1")) 1))
     (should (equal (number-sequence 1 (length records))
                    (mapcar (lambda (record) (alist-get 'seq record))
                            records))))))

(ert-deftest che-wire-read-all-sorts-archive-indices-numerically ()
  "Archive ten follows archive nine instead of archive one."
  (che-test-with-wire
   (make-directory (che-session-wire--directory) t)
   (dolist (pair '((10 . 10) (2 . 2) (1 . 1)))
     (with-temp-file (che-session-wire--archive-file "s.1" (car pair))
       (insert (json-encode
                `((seq . ,(cdr pair))
                  (timestamp_ms . 1)
                  (session_id . "s.1")
                  (kind . "turn-start")
                  (policy . ,che-session-wire-policy-profile)
                  (payload . nil)))
               "\n")))
   (should (equal '(1 2 10)
                  (mapcar (lambda (record) (alist-get 'seq record))
                          (che-session-wire-read-all "s.1"))))))

(ert-deftest che-wire-read-all-filters-after-cross-file-ordering ()
  "Kind filtering keeps the same sequence order across archives."
  (che-test-with-wire
   (let ((che-session-wire-max-bytes 360))
     (dotimes (i 20)
       (che-session-wire-record
        "s1" (if (zerop (% i 2)) 'turn-start 'model-usage)
        `((i . ,i)))))
   (let ((records (che-session-wire-read-all "s1" '(model-usage))))
     (should records)
     (should (equal records
                    (sort (copy-sequence records)
                          (lambda (left right)
                            (< (alist-get 'seq left)
                               (alist-get 'seq right))))))
     (should (cl-every
              (lambda (record)
                (equal "model-usage" (alist-get 'kind record)))
              records)))))

(ert-deftest che-wire-recording-off-writes-nothing ()
  "Turning it off leaves no file, not an empty one."
  (che-test-with-wire
   (let ((che-session-wire-enabled nil))
     (che-session-wire-record "s1" 'turn-start nil))
   (should-not (file-exists-p (che-session-wire-file "s1")))))

(ert-deftest che-wire-lives-clear-of-the-session-files ()
  "The stream is not where `che-session-list' looks for sessions.
Globbing `*.jsonl' in the session directory and taking the base name
would offer every stream to `che-session-load' as a session."
  (che-test-with-wire
   (che-session-wire-record "s1" 'turn-start nil)
   (should-not (equal (file-name-directory (che-session-wire-file "s1"))
                      (file-name-as-directory
                       (expand-file-name che-session-directory))))))

;; ------------------------------------------------------------------
;; The projection
;; ------------------------------------------------------------------

(defun che-test-wire--emitted-types ()
  "Return every event type `che-agent--emit' is called with."
  (let ((types nil))
    (dolist (file (list "lisp/agent/che-agent-loop.el"
                        "lisp/agent/che-agent.el"))
      (let ((path (expand-file-name file che-test-root-dir)))
        (when (file-exists-p path)
          (with-temp-buffer
            (insert-file-contents path)
            (goto-char (point-min))
            (while (re-search-forward
                    "che-agent--emit[ \t\n]+[a-z-]+[ \t\n]+'\\([a-z-]+\\)"
                    nil t)
              (cl-pushnew (intern (match-string 1)) types))))))
    types))

(ert-deftest che-wire-every-emitted-event-has-a-projection ()
  "No event type reaches the stream without one.
There is no fallback clause on purpose: a new event type should fail here
rather than be recorded as whatever shape it happened to have, which is
how a structure holding the whole session came to be written to a file.

Every type is also projected with nothing filled in, which is how an
observer that raises on a shape it did not expect is caught here rather
than in the middle of somebody's run."
  (let ((missing nil)
        (raised nil))
    (dolist (type (che-test-wire--emitted-types))
      (condition-case err
          (when (eq 'unprojected
                    (che-agent-wire-payload (list :type type :run nil)))
            (push type missing))
        (error (push (cons type (error-message-string err)) raised))))
    (should-not missing)
    (should-not raised)))

(ert-deftest che-wire-stagnation-events-carry-bounded-review-and-refusal-facts ()
  (dolist (type '(stagnation-detected stagnation-recovered stagnation-stopped))
    (let ((payload (che-agent-wire-payload
                    (list :type type :run 'private-run :inspection-count 6
                          :review-count 12 :refusal-count 2 :refusal-class 'boundary
                          :tool "files_read" :reason (make-string 10000 ?x)))))
      (should (= 6 (alist-get 'inspection_count payload)))
      (should (= 12 (alist-get 'review_count payload)))
      (should (= 2 (alist-get 'refusal_count payload)))
      (should (equal "boundary" (alist-get 'refusal_class payload)))
      (should (< (length (alist-get 'reason payload)) 10000))
      (should-not (assq 'run payload)))))

(ert-deftest che-wire-a-projection-never-carries-the-run ()
  "The run is not in the payload, at any depth.
It holds the session, so one event printed whole was 1.4MB, and 77 of
them were 90% of a 119MB file."
  (let* ((message (make-che-message :id "m1" :role :assistant
                                     :content (make-string 5000 ?x)))
         (event (list :type 'message-appended :message message
                      :run 'pretend-run))
         (payload (che-agent-wire-payload event)))
    (should (equal "m1" (alist-get 'message_id payload)))
    (should (equal 5000 (alist-get 'chars payload)))
    (should-not (cl-find-if (lambda (pair)
                              (and (stringp (cdr pair))
                                   (> (length (cdr pair)) 500)))
                            payload))))

(ert-deftest che-wire-incorporation-records-which-inputs-went-in ()
  "Incorporation says how many inputs it took and which ones.
The question an incorporated Run raises is where four Inputs went when one
answer came back."
  (let* ((messages (list (make-che-message :id "m1" :role :user
                                            :content "first")
                         (make-che-message :id "m2" :role :user
                                            :content "second")))
         (payload (che-agent-wire-payload
                   (list :type 'incorporation-applied
                         :messages messages
                         :point '(:kind next-step)
                         :run-stage 'working
                         :run nil))))
    (should (equal "next-step" (alist-get 'point payload)))
    (should (equal "working" (alist-get 'run_stage payload)))
    (should (equal 2 (alist-get 'count payload)))
    (should (equal '("m1" "m2") (alist-get 'message_ids payload)))))

(ert-deftest che-wire-run-stage-change-records-idempotent-replay ()
  "Run Stage evidence distinguishes a transition from an idempotent replay."
  (let ((payload
         (che-agent-wire-payload
          '(:type run-stage-changed
            :previous summary :current summary :source-step 4 :replayed t
            :run nil))))
    (should (equal "summary" (alist-get 'previous payload)))
    (should (equal "summary" (alist-get 'current payload)))
    (should (= 4 (alist-get 'source_step payload)))
    (should (eq t (alist-get 'replayed payload)))))

(ert-deftest che-wire-records-the-model-used-by-each-real-request ()
  "Request evidence carries provider, concrete model, and request id."
  (let ((payload
         (che-agent-wire-payload
          '(:type model-request-started
            :provider kimi-code
            :model "k3-256k"
            :request-id "request-42"
            :run nil))))
    (should (equal "kimi-code" (alist-get 'provider payload)))
    (should (equal "k3-256k" (alist-get 'model payload)))
    (should (equal "request-42" (alist-get 'request_id payload)))))

(ert-deftest che-wire-records-an-applied-model-switch ()
  "Applied switches retain their identity without carrying the run."
  (let ((payload
         (che-agent-wire-payload
          '(:type model-switched
            :provider deepseek
            :model "deepseek-flash"
            :operation-id "model-switch-42"
            :source command
            :run nil))))
    (should (equal "deepseek" (alist-get 'provider payload)))
    (should (equal "deepseek-flash" (alist-get 'model payload)))
    (should (equal "model-switch-42" (alist-get 'operation_id payload)))
    (should (equal "command" (alist-get 'source payload)))))

(ert-deftest che-wire-records-a-bounded-capability-snapshot ()
  "Snapshot events keep identities and digests without raw directories."
  (let* ((payload
          (che-agent-wire-payload
           '(:type capability-snapshot
             :snapshot-id "snapshot-1"
             :revision 1
             :reason run-start
             :facts ((provider . "kimi")
                     (model . "k3-256k")
                     (toolMenuVersion . "tools-1")
                     (repositoryIdentity . "repo-1")
                     (workspaceId . "workspace-1")
                     (planId . "plan-1")
                     (planRevision . 3))
             :run nil)))
         (printed (prin1-to-string payload)))
    (should (equal "snapshot-1" (alist-get 'snapshot_id payload)))
    (should (equal "tools-1" (alist-get 'tool_menu_version payload)))
    (should (equal 3 (alist-get 'plan_revision payload)))
    (should-not (string-match-p "/Users/" printed))))

(ert-deftest che-wire-records-bounded-settings-context-selection ()
  "Settings selection keeps attributable identities without prompt content."
  (let* ((selected-facts
          (cl-loop for index below 70
                   collect (list :id (format "setting:rule-%d" index)
                                 :revision (1+ index)
                                 :digest (format "digest-%d" index)
                                 :content "prompt content")))
         (payload
          (che-agent-wire-payload
           (list :type 'settings-context-selected
                 :selected selected-facts
                 :omitted '((:id "setting:profile-2"
                             :reason scope-mismatch))
                 :selected-count 70
                 :omitted-count 1
                 :truncated t
                 :run nil)))
         (selected (car (alist-get 'selected payload)))
         (omitted (car (alist-get 'omitted payload)))
         (printed (prin1-to-string payload)))
    (should (= 70 (alist-get 'selected_count payload)))
    (should (= 64 (length (alist-get 'selected payload))))
    (should (= 1 (alist-get 'revision selected)))
    (should (equal "digest-0" (alist-get 'digest selected)))
    (should (equal "scope-mismatch" (alist-get 'reason omitted)))
    (should-not (string-match-p "prompt content" printed))))

(ert-deftest che-wire-a-tool-result-is-measured-not-copied ()
  "A tool event records the size of its result, not the result."
  (let* ((summary (make-string 40000 ?y))
         (payload (che-agent-wire-payload
                   (list :type 'tool-event
                         :event (list :type 'tool-end :tool "read_file"
                                      :result-summary summary)
                         :run nil))))
    (should (equal 40000 (alist-get 'summary_chars payload)))
    (should (equal che-agent-wire-text-limit
                   (length (alist-get 'summary payload))))))

(ert-deftest che-wire-coalesces-tool-deltas-into-two-complete-records ()
  "Normal wire keeps one assembled call and one result, never token deltas."
  (che-test-with-wire
   (let* ((session (che-session-create "coalesced tool wire"))
          (run (che-agent--run-create :session session :step 1 :turn 1)))
     (dotimes (index 40)
       (che-agent-wire-observe
        (list :type 'model-tool-call-delta :run run
              :delta (list :index 0 :arguments-delta
                           (format "%d" index)))))
     (che-agent-wire-observe
      (list :type 'tool-event :run run
            :event '(:type tool-call :call-id "call-1" :tool "files_read"
                     :arguments (("path" . "/private/project/file.el")))))
     (che-agent-wire-observe
      (list :type 'tool-event :run run
            :event '(:type tool-result :call-id "call-1" :tool "files_read"
                     :result-summary "read 120 chars")))
     (let* ((records (che-session-wire-read (che-session-id session)))
            (tool-records
             (seq-filter (lambda (record)
                           (equal "tool-event" (alist-get 'kind record)))
                         records))
            (printed (prin1-to-string tool-records)))
       (should (= 2 (length records)))
       (should (= 2 (length tool-records)))
       (should-not (seq-find
                    (lambda (record)
                      (equal "model-tool-call-delta"
                             (alist-get 'kind record)))
                    records))
       (should (cl-every
                (lambda (record)
                  (equal "call-1"
                         (alist-get 'call_id (alist-get 'payload record))))
                tool-records))
       (should (equal 64
                      (length
                       (alist-get
                        'arguments_digest
                        (alist-get 'payload (car tool-records))))))
       (should (equal 64
                      (length
                       (alist-get
                        'summary_digest
                        (alist-get 'payload (cadr tool-records))))))
       (should-not (string-match-p "/private/project" printed))))))

;; ------------------------------------------------------------------
;; A whole run
;; ------------------------------------------------------------------

(ert-deftest che-wire-a-run-leaves-a-readable-account-of-itself ()
  "A run that used a tool can be told from one that did not, afterwards.
Which is the whole point: the question asked of a finished session is
\"why did that take three rounds\", and until now nothing on disk could
answer it."
  (che-test-with-wire
   (let* ((session (che-session-create "wire run"))
          (che-agent-event-functions (list #'che-agent-wire-observe))
          (che-tool-forge--registry (make-hash-table :test 'eq))
          (exec-counter (list 0))
          (calls (list nil)))
     (che-agent-test--register-demo-tool exec-counter)
     (cl-letf (((symbol-function 'che-llm-request-async)
                (che-agent-test--stub-transport
                 (list (list :content che-agent-test--tool-call-mdp)
                       '(:content "done"))
                 calls)))
       (che-agent-test--start-and-settle
        (list :provider 'kimi-code
              :session session
              :messages (list (che-agent-test--user-message)))))
     (let ((kinds (mapcar (lambda (r) (alist-get 'kind r))
                          (che-session-wire-read
                           (che-session-id session)))))
       (should (member "agent-start" kinds))
       (should (member "model-request-started" kinds))
       (should (member "turn-start" kinds))
       (should (member "turn-ended" kinds))
       (should (member "tool-event" kinds))
       (should (member "agent-end" kinds))
       (should (member "run-intervention-opened" kinds))
       (should (member "run-intervention-boundary-reached" kinds))
       (should (member "run-intervention-closed" kinds))
       ;; Two turns, because the tool result had to go back.
       (should (= 2 (cl-count "turn-start" kinds :test #'equal)))
       (should (= 2 (cl-count "turn-ended" kinds :test #'equal)))
       (should (= 2 (cl-count "model-request-started" kinds :test #'equal)))
       (should-not (member "turn-failed" kinds)))
     (dolist (record (che-session-wire-read (che-session-id session)))
       (when (member (alist-get 'kind record) '("turn-start" "turn-ended"))
         (should-not (assq 'event_schema_version record))
         (should (equal "agent" (alist-get 'source record)))))
     ;; The whole run, including its durable intervention audit trail, stays
     ;; compact.  No individual event can hide an unbounded transcript or tool
     ;; result, and adding a legitimate bounded lifecycle record cannot make a
     ;; fixed aggregate ceiling obsolete.
     (let* ((records (che-session-wire-read (che-session-id session)))
            (record-sizes
             (mapcar (lambda (record)
                       (string-bytes (concat (json-encode record) "\n")))
                     records))
            (size (file-attribute-size
                   (file-attributes (che-session-wire-file
                                     (che-session-id session))))))
       (should (cl-every (lambda (record-size) (< record-size 2048))
                         record-sizes))
       (should (< size (* 512 (length records))))))))

(ert-deftest che-wire-records-say-which-turn-they-belong-to ()
  "Events carry the turn, so a run's rounds can be told apart."
  (che-test-with-wire
   (let* ((session (che-session-create "turns"))
          (che-agent-event-functions (list #'che-agent-wire-observe))
          (calls (list nil)))
     (cl-letf (((symbol-function 'che-llm-request-async)
                (che-agent-test--stub-transport
                 '((:content "answer")) calls)))
       (che-agent-test--start-and-settle
        (list :provider 'kimi-code
              :session session
              :messages (list (che-agent-test--user-message)))))
     (let ((turns (delq nil
                        (mapcar (lambda (r) (alist-get 'turn_id r))
                                (che-session-wire-read
                                 (che-session-id session))))))
       (should turns)
       (should (cl-every #'integerp turns))))))

(ert-deftest che-wire-a-failed-turn-closes-once-with-its-reason ()
  "A transport failure leaves one terminal turn record before agent end."
  (che-test-with-wire
   (let* ((session (che-session-create "failed turn"))
          (che-agent-event-functions (list #'che-agent-wire-observe)))
     (cl-letf (((symbol-function 'che-llm-request-async)
                (lambda (_model _messages _success error _options)
                  (funcall error "transport unavailable")
                  'stub-handle)))
       (che-agent-test--start-and-settle
        (list :provider 'kimi-code
              :session session
              :messages (list (che-agent-test--user-message)))))
     (let* ((records (che-session-wire-read (che-session-id session)))
            (failed (seq-filter
                     (lambda (record)
                       (equal (alist-get 'kind record) "turn-failed"))
                     records)))
       (should (= 1 (length failed)))
       (should (equal "transport unavailable"
                      (alist-get 'reason (alist-get 'payload (car failed)))))
       (should (< (alist-get 'seq (car failed))
                  (alist-get 'seq (car (last records)))))))))

(ert-deftest che-wire-a-cancelled-turn-closes-once ()
  "Cancelling an active request writes one terminal turn before agent end."
  (che-test-with-wire
   (let* ((session (che-session-create "cancelled turn"))
          (che-agent-event-functions (list #'che-agent-wire-observe))
          run requested)
     (cl-letf (((symbol-function 'che-llm-request-async)
                (lambda (&rest _args) (setq requested t) 'stub-handle)))
       (setq run
             (che-agent-start
              (list :provider 'kimi-code
                    :session session
                    :messages (list (che-agent-test--user-message)))))
       (che-test-store-wait (lambda () requested))
       (should (che-agent-cancel run))
       (che-test-store-wait (lambda () (che-agent-run-state-done run))))
     (let* ((records (che-session-wire-read (che-session-id session)))
            (ended (seq-filter
                    (lambda (record)
                      (equal (alist-get 'kind record) "turn-ended"))
                    records)))
       (should (= 1 (length ended)))
       (should (equal "cancelled"
                      (alist-get 'status (alist-get 'payload (car ended)))))
       (should (equal "agent-end" (alist-get 'kind (car (last records)))))))))

(provide 'test-session-wire)
;;; test-session-wire.el ends here
