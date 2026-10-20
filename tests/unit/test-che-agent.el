;;; test-che-agent.el --- Tests for che-agent -*- lexical-binding: t -*-

(require 'ert)
(require 'cl-lib)
(require 'test-helper)
(require 'che-agent)

(defun che-agent-test--stub-transport (responses calls)
  "Return a stub transport serving RESPONSES in order.
Each element is either a result plist passed to the success callback or
a function called with the success callback.  CALLS is a cons cell whose
car collects the messages of every request."
  (let ((remaining responses))
    (lambda (_model messages success _error _options)
      (setcar calls (append (car calls) (list messages)))
      (let ((next (pop remaining)))
        (when (functionp next)
          (setq next (funcall next)))
        (when next
          (funcall success next)))
      'stub-handle)))

(defun che-agent-test--retain-reference (run text)
  "Produce TEXT with its native receipt before the fixture references it."
  (let (complete reference)
    (setq reference
          (che-session-store-admit-result
           (che-session-storage (che-agent-run-state-session run))
           (che-agent-run-state-run-id run) text
           (lambda (ref _handle)
             (che-session-remember-result (che-agent-run-state-session run) ref text)
             (setq complete t))))
    (che-test-store-wait (lambda () complete))
    (che-run-intervention--json-value reference)))

(defun che-agent-test--start-and-settle (config)
  "Run CONFIG to terminal settlement while the fixture's transport stub is bound."
  (let ((run (che-agent-start config)))
    (che-test-store-wait (lambda () (che-agent-run-state-done run)))
    run))

(defun che-agent-test--settle-storage (handle)
  "Await HANDLE only in the batch fixture while its owning stubs remain bound."
  (should (che-session-store-handle-p handle))
  (che-test-store-wait (lambda () (che-session-store-handle-done-p handle)))
  (should (che-session-store-handle-committed-p handle))
  (should-not (che-session-store-handle-reason handle))
  handle)

(defun che-agent-test--load-settled-session (session-id)
  "Read SESSION-ID and await any admitted recovery only inside the fixture."
  (let* ((session (che-session-load session-id))
         (store (che-session-store-get che-session-directory session-id))
         (head (and store (che-session--owned-predecessor store))))
    (when head
      (che-agent-test--settle-storage
       (che-session-store-candidate-handle head)))
    session))

(defun che-agent-test--persist-response
    (session run-id step response-ref request-id provider model result)
  "Await the native response producer in the batch fixture and return its ref."
  (let (confirmed)
    (che-run-intervention-persist-response-async
     session run-id step response-ref request-id provider model result
     (lambda (&rest _args) (setq confirmed t)))
    (che-test-store-wait (lambda () confirmed))
    (should (che-run-intervention-response-result session response-ref))
    response-ref))

(defun che-agent-test--open-terminal-fixture (run)
  "Give the terminal-only fixture RUN a real owned durable lifecycle."
  (let* ((session (che-agent-run-state-session run))
         (run-id (che-session-new-message-id "terminal-fixture")))
    (setf (che-agent-run-state-run-id run) run-id)
    (che-test-response-open session run-id :phase 'preparing)))

(defun che-agent-test--register-demo-tool (counter)
  "Register a demo tool counting executions into the car of COUNTER."
  (che-test-register-tool
   (make-che-forged-tool
    :id 'demo-tool
    :name "Demo Tool"
    :description "Echo one argument"
    :language 'elisp
    :parameters '((:name "input" :type "string" :required t))
    :compiled-function (lambda (input)
                         (setcar counter (1+ (car counter)))
                         (format "echo:%s" input))
    :is-active t
    :usage-count 0)))

(defconst che-agent-test--tool-call-mdp
  "- tool_call:\n  - name: demo-tool\n  - arguments:\n    - input: hi"
  "A valid demo tool call response.")

(defun che-agent-test--user-message ()
  "Return one user message for agent tests."
  (make-che-message
   :id "user-1"
   :role :user
   :content "测试请求"
   :timestamp (current-time)))

(defun che-agent-test--reload-durable-tasks ()
  "Discard live Task objects and reload their durable registry."
  (setq che-task--registry (make-hash-table :test 'equal)
        che-task--loaded-p nil)
  (che-task-load))

(ert-deftest che-agent-completes-simple-answer ()
  "Test a plain answer finishes the run as completed in one step."
  (let ((calls (list nil))
        (events nil)
        run)
    (cl-letf (((symbol-function 'che-llm-request-async)
               (che-agent-test--stub-transport
                '((:content "最终回答" :raw-request "r" :raw-response "s"))
                calls)))
      (setq run (che-agent-start
                 (list :provider 'kimi-code
                       :messages (list (che-agent-test--user-message))
                       :on-event (lambda (event) (setq events (append events (list event)))))))
      (let ((end (car (last events))))
        (should (eq (plist-get end :type) 'agent-end))
        (should (eq (plist-get end :status) 'completed))
        (should (string= (plist-get end :content) "最终回答"))
        (should (= (plist-get end :steps) 1)))
      (should (= (length (car calls)) 1))
      (should (che-agent-run-state-done run)))))

(ert-deftest che-agent-binds-durable-task-and-tool-context-to-one-run ()
  "Tracked task payload and tool context use the run's stable identity."
  (let ((che-tool-forge--registry (make-hash-table :test 'eq))
        (transport-calls (list nil))
        captured-context
        run)
    (che-test-register-tool
     (make-che-forged-tool
      :id 'capture-context
      :name "Capture Context"
      :language 'elisp
      :parameters nil
      :effects '(read)
      :async-function
      (lambda (_argv success _error)
        (setq captured-context
              (copy-sequence che-tool-caller-current-execution-context))
        (funcall success "captured")
        #'ignore)
      :is-active t
      :usage-count 0))
    (cl-letf (((symbol-function 'che-llm-request-async)
               (che-agent-test--stub-transport
                (list
                 '(:content "" :tool-calls
                   ((:id "context-1" :name "capture-context"
                     :arguments nil)))
                 '(:content "done"))
                transport-calls)))
      (setq run
            (che-agent-start
             (list :provider 'kimi-code :model "k3-256k" :track-task t
                   :messages (list (che-agent-test--user-message))))))
    (let ((task (che-task-get (che-agent-run-state-task-id run))))
      (should (equal (alist-get 'runId (che-task-payload task))
                     (che-agent-run-state-run-id run)))
      (should (equal (plist-get captured-context :task-id)
                     (che-task-id task)))
      (should (equal (plist-get captured-context :run-id)
                     (che-agent-run-state-run-id run)))
      (should (= (plist-get captured-context :run-revision) 1))
      (should (equal
               (plist-get captured-context :capability-snapshot-id)
               (che-run-capability-snapshot-id
                (che-agent-run-state-capability-snapshot run)))))))

(ert-deftest che-agent-runtime-task-metadata-cannot-be-overridden ()
  "Caller metadata cannot duplicate or replace runtime-owned identities."
  (che-test-with-temp-dir
   (let* ((che-task-directory temp-dir)
          (che-agent-max-steps 'unlimited)
          (che-task--registry (make-hash-table :test 'equal))
          (che-task--loaded-p nil)
          (session (che-session-create "Owned metadata" 'kimi-code "k3-256k"))
          run)
     (cl-letf (((symbol-function 'che-llm-request-async)
                (che-agent-test--stub-transport
                 '((:content "done")) (list nil))))
       (setq run
             (che-agent-start
              (list :provider 'kimi-code :model "k3-256k" :session session
                    :track-task t
                    :request-options '(:context-window 65536)
                    :task-metadata
                    '((runId . "caller-run")
                      ("restartPolicy" . "never")
                      (callerNote . "retained"))
                    :messages (list (che-agent-test--user-message))))))
     (let* ((task-id (che-agent-run-state-task-id run))
            (run-id (che-agent-run-state-run-id run))
            (metadata (che-task-metadata (che-task-get task-id))))
       (should (equal run-id (alist-get 'runId metadata)))
       (should (equal "attach" (alist-get 'restartPolicy metadata)))
       (should (equal "retained" (alist-get 'callerNote metadata)))
       (dolist (key '("runId" "restartPolicy"))
         (should (= 1 (length (seq-filter
                               (lambda (entry)
                                 (equal key (format "%s" (car entry))))
                               metadata)))))
       (setq che-task--registry (make-hash-table :test 'equal)
             che-task--loaded-p nil)
       (che-task-load)
       (let ((loaded-metadata
              (che-task-metadata (che-task-get task-id))))
         (should (equal run-id (alist-get 'runId loaded-metadata)))
         (should (equal "attach"
                        (alist-get 'restartPolicy loaded-metadata))))))))

(ert-deftest che-agent-final-answer-appends-current-turn-verification-facts ()
  "A coding verification conclusion is projected from runtime evidence."
  (let ((events nil)
        (session (make-che-session :id "verified-session" :model-id 'kimi-code)))
    (cl-letf (((symbol-function 'che-llm-request-async)
               (che-agent-test--stub-transport
                '((:content "Work complete")) (list nil)))
              ((symbol-function 'che-code-verify-latest-for-session)
               (lambda (session-id turn-id)
                 (should (equal session-id "verified-session"))
                 (should (= turn-id 1))
                 'verification-evidence))
              ((symbol-function 'che-code-verify-summary)
               (lambda (result)
                 (should (eq result 'verification-evidence))
                 "Verification: failed (0/1 steps passed)")))
      (che-agent-test--start-and-settle
       (list :provider 'kimi-code :session session
             :messages (list (che-agent-test--user-message))
             :on-event (lambda (event) (push event events)))))
    (let ((end (seq-find (lambda (event)
                           (eq (plist-get event :type) 'agent-end))
                         events)))
      (should (string-match-p
               "Verification: failed"
               (plist-get end :content))))))

(ert-deftest che-agent-cancelled-result-returns-from-completion-cleanly ()
  "A transport cancellation finishes without falling through or throwing."
  (let ((run (che-agent--run-create))
        finished)
    (cl-letf (((symbol-function 'che-agent--finish)
               (lambda (seen status reason)
                 (setq finished (list seen status reason)))))
      (should-not
       (che-agent--complete-result run nil '(:cancelled t) nil)))
    (should (equal finished (list run 'cancelled nil)))))

(ert-deftest che-agent-resumes-a-turn-cut-mid-stream ()
  "A transient cut after partial content re-sends the turn, bounded."
  (let (callbacks events scheduled run)
    (cl-letf (((symbol-function 'che-model-request-events)
               (lambda (_provider _messages callback _options)
                 (push callback callbacks)
                 (intern (format "model-handle-%d" (length callbacks)))))
              ((symbol-function 'run-at-time)
               (lambda (delay _repeat function &rest arguments)
                 (setq scheduled (cons (cons delay function) arguments))
                 'retry-timer)))
      (setq run
            (che-agent-start
             (list :provider 'kimi-code
                   :transport 'stream
                   :messages (list (che-agent-test--user-message))
                   :on-event (lambda (event) (push event events)))))
      ;; Partial content arrived, then the connection died.
      (funcall
       (car callbacks)
       (che-model-event-create :type 'text-delta :payload '(:delta "一半")))
      (funcall
       (car callbacks)
       (che-model-event-create
        :type 'error
        :payload '(:message "Connection to provider.example closed mid-stream"
                   :class mid-stream-close)))
      ;; Not a hard failure: a resume is scheduled and the run continues.
      (should-not (che-agent-run-state-done run))
      (should (= (length callbacks) 1))
      (let ((retry (seq-find (lambda (event)
                               (eq (plist-get event :type) 'model-retry))
                             events)))
        (should retry)
        (should (plist-get retry :resume)))
      ;; Fire the resume: a fresh dispatch goes out.
      (funcall (cdar scheduled))
      (should (= (length callbacks) 2))
      ;; The resumed attempt completes normally.
      (funcall
       (car callbacks)
       (che-model-event-create
        :type 'completed
        :payload '(:result (:content "完整答案" :reasoning ""))))
      (should (che-agent-run-state-done run))
      (should (eq (che-agent-run-state-status run) 'completed)))))

(ert-deftest che-agent-idle-timeout-is-typed-retryable ()
  "Only an owned idle classification permits bounded retransmission."
  (should (che-agent--transient-model-error-p "silent stream" 'idle-timeout))
  (should-not (che-agent--transient-model-error-p "silent stream" 'timeout))
  (should-not (che-agent--transient-model-error-p "stalled")))

(ert-deftest che-agent-stream-resume-budget-belongs-to-one-model-turn ()
  "A successful turn releases its resume budget for the next new turn."
  (let ((che-agent-model-stream-resume-retries 1)
        callbacks scheduled run (followups 0))
    (cl-letf (((symbol-function 'che-model-request-events)
               (lambda (_provider _messages callback _options)
                 (push callback callbacks) 'model-handle))
              ((symbol-function 'run-at-time)
               (lambda (_delay _repeat function &rest arguments)
                 (setq scheduled (lambda () (apply function arguments)))
                 'retry-timer)))
      (setq run (che-agent-start
                 (list :provider 'kimi-code :transport 'stream
                       :messages (list (che-agent-test--user-message))
                       :followup-fn
                       (lambda (_processed)
                         (when (< (cl-incf followups) 3) "Continue the same goal.")))))
      (dotimes (_ 3)
        (setq scheduled nil)
        (funcall (car callbacks)
                 (che-model-event-create :type 'text-delta
                                         :payload '(:delta "discarded partial")))
        (funcall (car callbacks)
                 (che-model-event-create :type 'error
                                         :payload '(:message "closed mid-stream" :class mid-stream-close)))
        (ert-info ((format "step=%s followups=%s status=%s reason=%s"
                           (che-agent-run-state-step run) followups
                           (che-agent-run-state-status run)
                           (che-agent-run-state-reason run)))
          (should-not (che-agent-run-state-done run)))
        (should (functionp scheduled))
        (funcall scheduled)
        (funcall (car callbacks)
                 (che-model-event-create
                  :type 'completed :payload '(:result (:content "complete")))))
      (should (= 6 (length callbacks)))
      (should (eq 'completed (che-agent-run-state-status run)))
      (should-not (seq-some
                   (lambda (message)
                     (string-match-p "discarded partial" (or (che-message-content message) "")))
                   (che-agent-run-state-messages run))))))

(ert-deftest che-agent-resume-is-bounded ()
  "Repeated mid-stream cuts eventually fail the turn for real."
  (let (callbacks run events)
    (cl-letf (((symbol-function 'che-model-request-events)
               (lambda (_provider _messages callback _options)
                 (push callback callbacks)
                 'handle))
              ((symbol-function 'run-at-time)
               (lambda (_delay _repeat function &rest _arguments)
                 function)))
      (let ((che-agent-model-stream-resume-retries 1))
        (setq run
              (che-agent-start
               (list :provider 'kimi-code
                     :transport 'stream
                     :messages (list (che-agent-test--user-message))
                     :on-event (lambda (event) (push event events)))))
        (dotimes (_ 2)
          (funcall
           (car callbacks)
           (che-model-event-create :type 'text-delta
                                    :payload '(:delta "x")))
          (funcall
           (car callbacks)
           (che-model-event-create
            :type 'error
            :payload '(:message "closed mid-stream"
                       :class mid-stream-close)))
          ;; Fire the scheduled resume, if any.
          (when (and (not (che-agent-run-state-done run))
                     (che-agent-run-state-handle run))
            (let ((timer (che-agent-run-state-handle run)))
              (setf (che-agent-run-state-handle run) nil)
              (when (functionp timer)
                (funcall timer)))))
        (should (che-agent-run-state-done run))
        (should (eq (che-agent-run-state-status run) 'error))))))

(ert-deftest che-agent-transient-classification-accepts-transport-classes ()
  "The transport's own classes classify without parsing message text."
  (should (che-agent--transient-model-error-p "anything" 'mid-stream-close))
  (should (che-agent--transient-model-error-p "anything" 'connect))
  (should (che-agent--transient-model-error-p "anything" 'dns))
  (should (che-agent--transient-model-error-p "anything" 'tls))
  (should-not (che-agent--transient-model-error-p "anything" 'http))
  (should-not (che-agent--transient-model-error-p "anything" nil))
  ;; Message matching still covers the url.el transport's phrasing.
  (should (che-agent--transient-model-error-p "connection reset" nil)))

(ert-deftest che-agent-timeout-classification-never-replays-unknown-cost ()
  "A terminal deadline differs from a classified connection-stage failure."
  (should-not (che-agent--transient-model-error-p "connection reset" 'timeout))
  (should-not (che-agent--transient-model-error-p "connection reset" 'http))
  (should (che-agent--transient-model-error-p "connect timed out" 'connect))
  (dolist (message '("Model request timed out after 300 seconds"
                     "connection reset: timeout" "connection broken: stalled"
                     "exited abnormally with code 28"))
    (should-not (che-agent--transient-model-error-p message))))

(ert-deftest che-agent-request-timeout-stops-before-and-after-payload ()
  "No automatic dispatch follows a deadline, even with retry budgets enabled."
  (dolist (case '((nil timeout) (t timeout) (nil nil) (t nil)))
    (let ((che-agent-model-transport-retries 4)
          (che-agent-model-stream-resume-retries 2)
          callback events run (calls 0))
      (cl-letf (((symbol-function 'che-model-request-events)
                 (lambda (_provider _messages listener _options)
                   (cl-incf calls)
                   (setq callback listener)
                   'timeout-model-handle)))
        (setq run
              (che-agent-start
               (list :provider 'kimi-code :transport 'stream
                     :messages (list (che-agent-test--user-message))
                     :on-event (lambda (event) (push event events)))))
        (when (car case)
          (funcall callback (che-model-event-create
                             :type 'text-delta :payload '(:delta "partial"))))
        (funcall callback
                 (che-model-event-create
                  :type 'error
                  :payload (list :message "Model request timed out after 300 seconds"
                                 :class (cadr case))))
        (should (= 1 calls))
        (should (che-agent-run-state-done run))
        (should (eq 'error (che-agent-run-state-status run)))
        (should (equal "Model request timed out after 300 seconds"
                       (che-agent-run-state-reason run)))
        (should-not (seq-find (lambda (event) (eq 'model-retry (plist-get event :type)))
                              events))))))

(ert-deftest che-agent-retries-transient-model-errors-before-payload ()
  "A connection-stage failure backs off without duplicating model output."
  (let (callbacks events scheduled retry-delay run)
    (cl-letf (((symbol-function 'che-model-request-events)
               (lambda (_provider _messages callback _options)
                 (push callback callbacks)
                 (intern (format "model-handle-%d" (length callbacks)))))
              ((symbol-function 'run-at-time)
               (lambda (delay _repeat function &rest arguments)
                 (setq retry-delay delay
                       scheduled (cons function arguments))
                 'retry-timer)))
      (setq run
            (che-agent-start
             (list :provider 'kimi-code
                   :transport 'stream
                   :messages (list (che-agent-test--user-message))
                   :on-event (lambda (event) (push event events)))))
      (funcall
       (car callbacks)
       (che-model-event-create
        :type 'error
        :payload '(:message "exited abnormally with code 16")))
      (should (= (length callbacks) 1))
      (should (= retry-delay 2.0))
      (apply (car scheduled) (cdr scheduled))
      (should (= (length callbacks) 2))
      (funcall
       (car callbacks)
       (che-model-event-create
        :type 'completed
        :payload '(:result (:content "recovered" :reasoning ""))))
      (should (che-agent-run-state-done run))
      (should (eq (che-agent-run-state-status run) 'completed))
      (should (= (seq-count
                  (lambda (event)
                    (eq (plist-get event :type) 'model-retry))
                  events)
                 1))
      (let ((retry (seq-find
                    (lambda (event)
                      (eq (plist-get event :type) 'model-retry))
                    events)))
        (should (= (plist-get retry :delay-seconds) 2.0))))))

(ert-deftest che-agent-urgent-deadline-blocks-before-transport-retry ()
  "A persisted urgent deadline stops the old task before retry dispatch."
  (che-test-with-temp-dir
   (let* ((che-session-directory temp-dir)
          (che-user-input--sequences (make-hash-table :test 'equal))
          (che-requirement--sequences (make-hash-table :test 'equal))
          (che-session-wire--sequences (make-hash-table :test 'equal))
          (che-session-wire--sizes (make-hash-table :test 'equal))
          (che-task-directory temp-dir)
          (che-task--registry (make-hash-table :test 'equal))
          (che-task--loaded-p nil)
          (che-agent-model-transport-retry-delays '(120))
          (session (che-session-create "Deadline retry" 'kimi-code))
          (native-run-at-time (symbol-function 'run-at-time))
          callbacks scheduled events run)
     (cl-letf (((symbol-function 'che-model-request-events)
                (lambda (_provider _messages callback _options)
                  (push callback callbacks)
                  (intern (format "model-handle-%d" (length callbacks)))))
               ((symbol-function 'run-at-time)
                (lambda (delay repeat function &rest arguments)
                  (if (and (numberp delay) (= delay 120))
                      (progn (setq scheduled (cons function arguments))
                             'retry-timer)
                    (apply native-run-at-time delay repeat function arguments)))))
       (setq run
             (che-agent-start
              (list :provider 'kimi-code :transport 'stream :session session
                    :track-task t
                    :messages (list (che-agent-test--user-message))
                    :on-event (lambda (event) (push event events)))))
       (che-test-store-wait (lambda () callbacks))
       (funcall
        (car callbacks)
        (che-model-event-create
         :type 'error
         :payload '(:message "exited abnormally with code 16")))
       (che-test-store-wait (lambda () scheduled))
       (let* ((deadline
               (format-time-string
                "%Y-%m-%dT%H:%M:%SZ"
                (seconds-to-time (+ (float-time) 30)) t))
              (input
               (che-user-input-record
                session (concat "/deadline " deadline " fix production")
                :message-id "deadline-retry" :outcome 'queued))
              (intake
               (che-requirement-admit
                session input :active-run t :send-mode 'queue
                :command-name "deadline" :model-dispatch-p t
                :deadline-text deadline
                :safe-checkpoint (che-agent-safe-checkpoint run))))
         (should (eq 'urgent-deadline
                     (che-requirement-intake-preemption-class intake)))
         (should (equal (che-agent-run-state-task-id run)
                        (che-requirement-intake-preempted-task-id intake))))
       (apply (car scheduled) (cdr scheduled))
       (che-test-store-wait (lambda () (che-agent-run-state-done run)))
       (should (= 1 (length callbacks)))
       (should (che-agent-run-state-done run))
       (should (eq 'stopped (che-agent-run-state-status run)))
       (should (eq 'finished (che-agent-run-state-phase run)))
       (should (eq 'blocked
                   (che-task-status
                    (che-task-get (che-agent-run-state-task-id run)))))
       (should (seq-find (lambda (event)
                           (eq 'requirement-blocked
                               (plist-get event :type)))
                         events))))))

(ert-deftest che-agent-cancel-stops-a-pending-transport-retry ()
  "Cancellation removes a retry timer and prevents another request."
  (let (callback scheduled timer-cancelled run)
    (cl-letf (((symbol-function 'che-model-request-events)
               (lambda (_provider _messages function _options)
                 (setq callback function)
                 'model-handle))
              ((symbol-function 'run-at-time)
               (lambda (_delay _repeat function &rest arguments)
                 (setq scheduled (cons function arguments))
                 'retry-timer))
              ((symbol-function 'timerp)
               (lambda (value) (eq value 'retry-timer)))
              ((symbol-function 'cancel-timer)
               (lambda (value) (setq timer-cancelled value))))
      (setq run
            (che-agent-start
             (list :provider 'kimi-code
                   :transport 'stream
                   :messages (list (che-agent-test--user-message)))))
      (funcall callback
               (che-model-event-create
                :type 'error
                :payload '(:message "exited abnormally with code 6")))
      (should (eq (che-agent-run-state-handle run) 'retry-timer))
      (should (che-agent-cancel run))
      (should (eq timer-cancelled 'retry-timer))
      (apply (car scheduled) (cdr scheduled))
      (should (che-agent-run-state-done run))
      (should (eq (che-agent-run-state-status run) 'cancelled)))))

(ert-deftest che-agent-synchronous-transport-error-keeps-retry-timer ()
  "A callback fired before request return cannot overwrite its retry timer."
  (let (scheduled run)
    (cl-letf (((symbol-function 'che-model-request-events)
               (lambda (_provider _messages callback _options)
                 (funcall callback
                          (che-model-event-create
                           :type 'error
                           :payload '(:message
                                      "exited abnormally with code 6")))
                 'stale-model-handle))
              ((symbol-function 'run-at-time)
               (lambda (_delay _repeat function &rest arguments)
                 (setq scheduled (cons function arguments))
                 'retry-timer)))
      (setq run
            (che-agent-start
             (list :provider 'kimi-code
                   :transport 'stream
                   :messages (list (che-agent-test--user-message)))))
      (should scheduled)
      (should (eq (che-agent-run-state-handle run) 'retry-timer)))))

(ert-deftest che-agent-reasoning-only-stream-still-reaches-a-terminal-event ()
  "A completed provider stream cannot leave the run parked on Thinking."
  (let (callback events run)
    (cl-letf (((symbol-function 'che-model-request-events)
               (lambda (_provider _messages fn _options)
                 (setq callback fn)
                 'reasoning-handle)))
      (setq run
            (che-agent-start
             (list :provider 'kimi-code
                   :transport 'stream
                   :messages (list (che-agent-test--user-message))
                   :on-event (lambda (event) (push event events)))))
      (funcall callback
               (che-model-event-create
                :type 'reasoning-delta
                :payload '(:delta "仍在分析")))
      (should-not (che-agent-run-state-done run))
      (funcall callback
               (che-model-event-create
                :type 'completed
                :payload '(:result (:content "" :reasoning "仍在分析"))))
      (should (che-agent-run-state-done run))
      (should (eq (che-agent-run-state-status run) 'completed))
      (should (= 1 (seq-count
                    (lambda (event)
                      (eq (plist-get event :type) 'agent-end))
                    events))))))

(ert-deftest che-agent-runs-own-isolated-read-sets ()
  "Every foreground or child run starts with an independent read set."
  (let ((calls-a (list nil))
        (calls-b (list nil))
        run-a
        run-b)
    (cl-letf (((symbol-function 'che-llm-request-async)
               (che-agent-test--stub-transport '((:content "done")) calls-a)))
      (setq run-a
            (che-agent-start
             (list :provider 'kimi-code
                   :messages (list (che-agent-test--user-message))))))
    (cl-letf (((symbol-function 'che-llm-request-async)
               (che-agent-test--stub-transport '((:content "done")) calls-b)))
      (setq run-b
            (che-agent-start
             (list :provider 'kimi-code
                   :messages (list (che-agent-test--user-message))))))
    (let ((read-set-a (che-agent-run-state-read-set run-a))
          (read-set-b (che-agent-run-state-read-set run-b)))
      (should (hash-table-p read-set-a))
      (should (hash-table-p read-set-b))
      (should-not (eq read-set-a read-set-b))
      (should (stringp (che-agent-run-state-run-id run-a)))
      (should-not (equal (che-agent-run-state-run-id run-a)
                         (che-agent-run-state-run-id run-b)))
      (puthash "fixture/only-a" 'observed read-set-a)
      (should-not (gethash "fixture/only-a" read-set-b)))))

(ert-deftest che-agent-tracked-run-is-a-durable-foreground-task ()
  "A UI-style run records one terminal task and clears its live marker."
  (che-test-with-temp-dir
   (let* ((che-task-directory temp-dir)
          (che-task--registry (make-hash-table :test 'equal))
          (che-task--loaded-p nil)
          (che-task-auto-save t)
          (session (make-che-session :id "tracked-session"
                                      :name "Tracked run"
                                      :model-id 'kimi-code))
          run)
     (cl-letf (((symbol-function 'che-llm-request-async)
                (che-agent-test--stub-transport
                 '((:content "done")) (list nil))))
       (setq run
             (che-agent-test--start-and-settle
              (list :provider 'kimi-code
                    :messages (list (che-agent-test--user-message))
                    :session session
                    :track-task t))))
     (let ((task (che-task-get (che-agent-run-state-task-id run))))
       (should (eq (che-task-kind task) 'agent))
       (should (eq (che-task-status task) 'completed))
       (should (string= (che-task-result task) "done"))
       (should-not (assoc 'activeTaskId (che-session-metadata session)))))))

(ert-deftest che-agent-tracked-blank-answer-is-partial-not-completed ()
  "A transport completion without a final answer cannot complete the task."
  (che-test-with-temp-dir
   (let* ((che-task-directory temp-dir)
          (che-task--registry (make-hash-table :test 'equal))
          (che-task--loaded-p nil)
          (events nil)
          run)
     (cl-letf (((symbol-function 'che-llm-request-async)
                (che-agent-test--stub-transport '((:content "")) (list nil))))
       (setq run
             (che-agent-start
              (list :provider 'kimi-code :track-task t
                    :messages (list (che-agent-test--user-message))
                    :on-event (lambda (event) (push event events))))))
     (let* ((task (che-task-get (che-agent-run-state-task-id run)))
            (end (seq-find (lambda (event)
                             (eq (plist-get event :type) 'agent-end))
                           events)))
       (should (eq (che-agent-run-state-status run) 'completed))
       (should (eq (che-task-status task) 'partial))
       (should (eq (plist-get end :task-outcome) 'partial))
       (should (string-match-p "without a final answer"
                               (che-task-error task)))
       ;; Runtime completion has no stop reason; the visible Task must still
       ;; explain why it did not complete.
       (should-not (plist-get end :reason))
       (should (equal (che-task-error task)
                      (plist-get end :task-outcome-error)))))))

(ert-deftest che-agent-new-task-does-not-adopt-another-tasks-plan ()
  "An independent Task settles its intake without closing another Task's Plan."
  (dolist (blocked '(nil t))
    (che-test-with-temp-dir
     (let* ((che-task-directory temp-dir)
            (che-task--registry (make-hash-table :test 'equal))
            (che-task--loaded-p nil)
            (session (che-session-create "Independent review" 'kimi-code))
            (plan (che-test-plan-mutate #'che-work-plan-create
                   session "Existing work"
                   '(((id . "verify") (title . "Verify existing work")))
                   :task-id "other-task"))
            original run)
       (when blocked
         (setq plan (che-test-plan-mutate #'che-work-plan-transition-item
                     session (che-work-plan-id plan) (che-work-plan-revision plan)
                     "verify" 'in-progress))
         (setq plan (che-test-plan-mutate #'che-work-plan-transition-item
                     session (che-work-plan-id plan) (che-work-plan-revision plan)
                     "verify" 'blocked :blocker-reason "Pending external decision")))
       (setq original (che-work-plan-to-alist plan))
       (let* ((input (che-user-input-record session "Read-only review"
                                            :message-id "review-input"))
              (intake (che-requirement-admit
                       session input :active-run nil :model-dispatch-p t)))
         (cl-letf (((symbol-function 'che-llm-request-async)
                    (che-agent-test--stub-transport
                     '((:content "Review evidence returned")) (list nil))))
           (setq run (che-agent-test--start-and-settle
                      (list :provider 'kimi-code :session session :track-task t
                            :task-id "review-task"
                            :messages (list (che-agent-test--user-message))
                            :task-metadata
                            `((requirementIntakeId . ,(che-requirement-intake-id intake)))))))
         (let ((task (che-task-get (che-agent-run-state-task-id run))))
           (should (eq 'completed (che-task-status task)))
           (should-not (che-agent--task-metadata-id task 'planId))
           (should-not (che-closeout-plan-id (che-agent--closeout task)))
           (should (eq 'completed
                       (che-requirement-intake-status
                        (che-requirement-get session (che-requirement-intake-id intake)))))))
       (should (equal original
                      (che-work-plan-to-alist (che-work-plan-current session))))))))

(ert-deftest che-agent-assigned-and-unassigned-plans-retain-completion-barrier ()
  "Same-Task and pre-admission Plans still prevent false completion."
  (dolist (owner '(nil "owned-task"))
    (che-test-with-temp-dir
     (let* ((che-task-directory temp-dir)
            (che-task--registry (make-hash-table :test 'equal))
            (che-task--loaded-p nil)
            (session (che-session-create "Owned blocked plan" 'kimi-code))
            (plan (che-test-plan-mutate #'che-work-plan-create
                   session "Pending work" '(((id . "verify") (title . "Verify")))
                   :task-id owner))
            run)
       (setq plan (che-test-plan-mutate #'che-work-plan-transition-item
                   session (che-work-plan-id plan) (che-work-plan-revision plan)
                   "verify" 'in-progress))
       (setq plan (che-test-plan-mutate #'che-work-plan-transition-item
                   session (che-work-plan-id plan) (che-work-plan-revision plan)
                   "verify" 'blocked :blocker-reason "Not yet verified"))
       (cl-letf (((symbol-function 'che-llm-request-async)
                  (che-agent-test--stub-transport '((:content "done")) (list nil))))
         (setq run (che-agent-test--start-and-settle
                    (list :provider 'kimi-code :session session :track-task t
                          :task-id "owned-task"
                          :messages (list (che-agent-test--user-message))))))
       (let ((task (che-task-get (che-agent-run-state-task-id run))))
         (should (eq 'blocked (che-task-status task)))
         (should (equal (che-work-plan-id plan)
                        (che-agent--task-metadata-id task 'planId)))
         (should (equal (che-work-plan-id plan)
                        (che-closeout-plan-id (che-agent--closeout task)))))))))

(ert-deftest che-agent-declared-plan-binding-never-substitutes-current-plan ()
  "Missing and foreign declared Plans fail closure instead of borrowing evidence."
  (dolist (binding '("missing-plan" "foreign"))
    (che-test-with-temp-dir
     (let* ((che-task-directory temp-dir)
            (che-task--registry (make-hash-table :test 'equal))
            (che-task--loaded-p nil)
            (session (che-session-create "Invalid plan binding" 'kimi-code))
            (plan (che-test-plan-mutate #'che-work-plan-create
                   session "Other work" '(((id . "verify") (title . "Verify")))
                   :task-id "other-task"))
            (id (if (equal binding "foreign") (che-work-plan-id plan) binding))
            (task (che-task-adopt
                   :id "invalid-task" :kind 'agent :title "Invalid binding"
                   :status 'running :session-id (che-session-id session)
                   :metadata `((planId . ,id) (closeoutId . "invalid-closeout")))))
       (che-closeout-open
        session (che-task-id task) "invalid-run"
        (che-agent--default-closeout-postconditions nil)
        :id "invalid-closeout" :plan-id id)
       (should-error (che-agent--closeout-plan task session))
       (should (eq 'partial
                   (che-agent--finish-task task '(:status completed :content "done") session)))
       (should (string-match-p "missing or belongs to another task" (che-task-error task)))
       (should (eq 'active (che-work-plan-status (che-work-plan-current session))))))))

(ert-deftest che-agent-blocked-stop-persists-blocked-task-outcome ()
  "A plan barrier is a blocked task, never an optimistic completion."
  (che-test-with-temp-dir
   (let* ((che-task-directory temp-dir)
          (che-task--registry (make-hash-table :test 'equal))
          (che-task--loaded-p nil)
          (task (che-task-register
                 (che-task-create :id "blocked-task" :kind 'agent
                                   :title "Blocked"))))
     (che-task-transition task 'running)
     (should (eq 'blocked
                 (che-agent--finish-task
                  task '(:status stopped :reason work-plan-blocked))))
     (should (eq (che-task-status task) 'blocked)))))

(ert-deftest che-agent-links-and-closes-the-admitted-requirement ()
  "Successful execution links its task and closes exactly its own intake."
  (che-test-with-temp-dir
   (let* ((che-user-input--sequences (make-hash-table :test 'equal))
          (che-requirement--sequences (make-hash-table :test 'equal))
          (che-session-wire--sequences (make-hash-table :test 'equal))
          (che-session-wire--sizes (make-hash-table :test 'equal))
          (che-task-directory temp-dir)
          (che-task--registry (make-hash-table :test 'equal))
          (che-task--loaded-p nil)
          (session (che-session-create "Requirement task" 'kimi-code))
          (input (che-user-input-record
                  session "finish this" :message-id "msg-linked"
                  :outcome 'recorded))
          (intake (che-requirement-admit
                   session input :active-run nil :model-dispatch-p t))
          run)
     (cl-letf (((symbol-function 'che-llm-request-async)
                (che-agent-test--stub-transport
                 '((:content "done")) (list nil))))
       (setq run
             (che-agent-test--start-and-settle
              (list
               :provider 'kimi-code :session session :track-task t
               :task-metadata
               `((sourceInputId . ,(che-user-input-entry-id input))
                 (requirementIntakeId . ,(che-requirement-intake-id intake)))
               :messages (list (che-agent-test--user-message))))))
     (let* ((task (che-task-get (che-agent-run-state-task-id run)))
            (settled (che-requirement-get
                      session (che-requirement-intake-id intake))))
       (should (equal (che-task-id task)
                      (che-requirement-intake-task-id settled)))
       (should (eq (che-task-status task) 'completed))
       (should (eq (che-requirement-intake-status settled) 'completed))))))

(ert-deftest che-agent-closeout-settles-later-same-task-intake ()
  "A successful run closes requirements admitted after dispatch began."
  (che-test-with-temp-dir
   (let* ((che-user-input--sequences (make-hash-table :test 'equal))
          (che-requirement--sequences (make-hash-table :test 'equal))
          (che-session-wire--sequences (make-hash-table :test 'equal))
          (che-session-wire--sizes (make-hash-table :test 'equal))
          (che-task-directory temp-dir)
          (che-task--registry (make-hash-table :test 'equal))
          (che-task--loaded-p nil)
          (session (che-session-create "Multiple requirements" 'kimi-code))
          (input (che-user-input-record
                  session "initial" :message-id "msg-initial"))
          (intake (che-requirement-admit
                   session input :active-run nil :model-dispatch-p t))
          success run later)
     (cl-letf (((symbol-function 'che-llm-request-async)
                (lambda (_model _messages callback _error _options)
                  (setq success callback)
                  'pending-request)))
       (setq run
             (che-agent-start
              (list
               :provider 'kimi-code :session session :track-task t
               :task-metadata
               `((requirementIntakeId . ,(che-requirement-intake-id intake)))
               :messages (list (che-agent-test--user-message)))))
       (che-test-store-wait (lambda () success)))
     (let* ((task-id (che-agent-run-state-task-id run))
            (later-input (che-user-input-record
                          session "later" :message-id "msg-later"
                          :task-id task-id)))
       (setq later
             (che-requirement-admit
              session later-input :active-run t :send-mode 'incorporate
              :model-dispatch-p t :task-id task-id)))
     (funcall success '(:content "done"))
     (che-test-store-wait (lambda () (che-agent-run-state-done run)))
     (should (eq 'completed
                 (che-task-status
                  (che-task-get (che-agent-run-state-task-id run)))))
     (dolist (id (list (che-requirement-intake-id intake)
                       (che-requirement-intake-id later)))
       (should (eq 'completed
                   (che-requirement-intake-status
                    (che-requirement-get session id))))))))

(ert-deftest che-agent-blocks-after-model-return-before-tool-execution ()
  "A governed correction received in flight prevents returned tools from running."
  (che-test-with-temp-dir
   (let* ((che-session-directory temp-dir)
          (che-user-input--sequences (make-hash-table :test 'equal))
          (che-requirement--sequences (make-hash-table :test 'equal))
          (che-session-wire--sequences (make-hash-table :test 'equal))
          (che-session-wire--sizes (make-hash-table :test 'equal))
          (che-task-directory temp-dir)
          (che-task--registry (make-hash-table :test 'equal))
          (che-task--loaded-p nil)
          (che-tool-forge--registry (make-hash-table :test 'eq))
          (session (che-session-create "Return boundary" 'kimi-code))
          (input (che-user-input-record
                  session "Initial work" :message-id "return-boundary-input"))
          (intake (che-requirement-admit
                   session input :active-run nil :model-dispatch-p t))
          (executions 0)
          success events run)
     (che-agent-test--register-demo-tool (list 0))
     (setf (che-forged-tool-compiled-function
            (che-tool-forge-get 'demo-tool))
           (lambda (&rest _arguments)
             (cl-incf executions)
             "unexpected"))
     (cl-letf (((symbol-function 'che-llm-request-async)
                (lambda (_model _messages callback _error _options)
                  (setq success callback)
                  'pending-model-request)))
       (setq run
             (che-agent-start
              (list :provider 'kimi-code :session session :track-task t
                    :task-metadata
                    `((requirementIntakeId .
                                           ,(che-requirement-intake-id intake)))
                    :messages (list (che-agent-test--user-message))
                    :on-event (lambda (event) (push event events)))))
       (che-test-store-wait (lambda () success)))
     (let* ((task-id (che-agent-run-state-task-id run))
            (linked (che-requirement-get
                     session (che-requirement-intake-id intake))))
       (che-requirement-confirm-preemption
        session (che-requirement-intake-id linked)
        (che-requirement-intake-revision linked)
        'blocking-correction "The target conflicts with the governing spec."
        :risk-category 'target :conflict-ids (list task-id)))
     (funcall success
              '(:content "" :tool-calls
			 ((:id "must-not-run" :name "demo-tool"
			       :arguments (("input" . "hi"))))))
     (che-test-store-wait (lambda () (che-agent-run-state-done run)))
     (should (zerop executions))
     (should (che-agent-run-state-done run))
     (should (eq (che-agent-run-state-status run) 'stopped))
     (should (eq (che-task-status
                  (che-task-get (che-agent-run-state-task-id run)))
                 'blocked))
     (should (seq-find (lambda (event)
                         (eq (plist-get event :type) 'requirement-blocked))
                       events)))))

(ert-deftest che-agent-blocker-lets-running-tool-finish-but-skips-pending-tools ()
  "A safe-boundary blocker preserves the running result and starts no next tool."
  (che-test-with-temp-dir
   (let* ((che-session-directory temp-dir)
          (che-user-input--sequences (make-hash-table :test 'equal))
          (che-requirement--sequences (make-hash-table :test 'equal))
          (che-session-wire--sequences (make-hash-table :test 'equal))
          (che-session-wire--sizes (make-hash-table :test 'equal))
          (che-task-directory temp-dir)
          (che-task--registry (make-hash-table :test 'equal))
          (che-task--loaded-p nil)
          (che-tool-forge--registry (make-hash-table :test 'eq))
          (session (che-session-create "Tool boundary" 'kimi-code))
          (input (che-user-input-record
                  session "Run two writes" :message-id "tool-boundary-input"))
          (intake (che-requirement-admit
                   session input :active-run nil :model-dispatch-p t))
          (starts 0)
          completions run)
     (che-test-register-tool
      (make-che-forged-tool
       :id 'deferred-write :name "Deferred Write" :language 'elisp
       :parameters nil :effects '(read)
       :resource-function
       (lambda (_call) '((:resource "same-file" :mode write)))
       :async-function
       (lambda (_argv success _error)
         (cl-incf starts)
         (setq completions (append completions (list success)))
         #'ignore)
       :is-active t :usage-count 0))
     (cl-letf (((symbol-function 'che-llm-request-async)
                (che-agent-test--stub-transport
                 (list
                  '(:content "" :tool-calls
                    ((:id "write-1" :name "deferred-write" :arguments nil)
                     (:id "write-2" :name "deferred-write" :arguments nil))))
                 (list nil))))
       (setq run
             (che-agent-start
              (list :provider 'kimi-code :session session :track-task t
                    :task-metadata
                    `((requirementIntakeId .
                                           ,(che-requirement-intake-id intake)))
                    :messages (list (che-agent-test--user-message)))))
     (che-test-store-wait (lambda () completions))
     (should (= starts 1))
     (let* ((task-id (che-agent-run-state-task-id run))
            (linked (che-requirement-get
                     session (che-requirement-intake-id intake))))
       (che-requirement-confirm-preemption
        session (che-requirement-intake-id linked)
        (che-requirement-intake-revision linked)
        'blocking-correction "The acceptance condition is invalid."
        :risk-category 'acceptance-condition :conflict-ids (list task-id)))
     (funcall (car completions) "first completed")
     (che-test-store-wait (lambda () (che-agent-run-state-done run)))
     (should (= starts 1))
     (should (che-agent-run-state-done run))
     (should (eq (che-agent-run-state-status run) 'stopped))
     (should (eq (che-task-status
                  (che-task-get (che-agent-run-state-task-id run)))
                 'blocked))))))

(ert-deftest che-agent-closeout-failure-downgrades-task-and-event ()
  "A requirement persistence conflict is visible as a partial task outcome."
  (che-test-with-temp-dir
   (let* ((che-user-input--sequences (make-hash-table :test 'equal))
          (che-requirement--sequences (make-hash-table :test 'equal))
          (che-session-wire--sequences (make-hash-table :test 'equal))
          (che-session-wire--sizes (make-hash-table :test 'equal))
          (che-task-directory temp-dir)
          (che-task--registry (make-hash-table :test 'equal))
          (che-task--loaded-p nil)
          (session (che-session-create "Closeout conflict" 'kimi-code))
          (input (che-user-input-record
                  session "finish this" :message-id "msg-conflict"
                  :outcome 'recorded))
          (intake (che-requirement-admit
                   session input :active-run nil :model-dispatch-p t))
          success events run later)
     (cl-letf (((symbol-function 'che-llm-request-async)
                (lambda (_model _messages callback _error _options)
                  (setq success callback)
                  'pending-request)))
       (setq run
             (che-agent-start
              (list
               :provider 'kimi-code :session session :track-task t
               :task-metadata
               `((requirementIntakeId . ,(che-requirement-intake-id intake)))
               :messages (list (che-agent-test--user-message))
               :on-event (lambda (event) (push event events)))))
       (che-test-store-wait (lambda () success)))
     (let* ((task-id (che-agent-run-state-task-id run))
            (later-input (che-user-input-record
                          session "later" :message-id "msg-conflict-later"
                          :task-id task-id)))
       (setq later
             (che-requirement-admit
              session later-input :active-run t :send-mode 'incorporate
              :model-dispatch-p t :task-id task-id)))
     (let ((linked (che-requirement-get
                    session (che-requirement-intake-id intake))))
       (che-requirement-transition
        session (che-requirement-intake-id intake)
        (che-requirement-intake-revision linked) 'rejected))
     (funcall success '(:content "done"))
     (che-test-store-wait (lambda () (che-agent-run-state-done run)))
     (let* ((task (che-task-get (che-agent-run-state-task-id run)))
            (end (seq-find (lambda (event)
                             (eq (plist-get event :type) 'agent-end))
                           events)))
       (should (eq (che-task-status task) 'partial))
       (should (eq (plist-get end :task-outcome) 'partial))
       (should (equal (plist-get end :closeout-id)
                      (che-agent--closeout-id task)))
       (should (equal (alist-get 'status (plist-get end :closeout))
                      "partial"))
       (should (string-match-p "Task closeout failed"
                               (che-task-error task)))
       (should (eq 'active
                   (che-requirement-intake-status
                    (che-requirement-get
                     session (che-requirement-intake-id later)))))))))

(ert-deftest che-agent-reconciles-only-declared-completed-closeout ()
  "A recovered local settlement closes evidence without rewriting task history."
  (che-test-with-temp-dir
   (let* ((che-user-input--sequences (make-hash-table :test 'equal))
          (che-requirement--sequences (make-hash-table :test 'equal))
          (che-session-wire--sequences (make-hash-table :test 'equal))
          (che-session-wire--sizes (make-hash-table :test 'equal))
          (che-task-directory temp-dir)
          (che-task--registry (make-hash-table :test 'equal))
          (che-task--loaded-p t)
          (task
           (che-task-adopt
            :id "task-reconcile" :kind 'agent :title "reconcile"
            :status 'partial :session-id "session-reconcile"
            :metadata '((closeoutId . "closeout-reconcile")
                        (closeoutOutcome . "completed"))))
          (closeout
           (che-closeout-open
            "session-reconcile" "task-reconcile" "run-reconcile"
            '(((name . "agent-termination") (scope . "remote")
               (required . t) (retryPolicy . "never"))
              ((name . "plan-terminal") (scope . "local")
               (required . t) (retryPolicy . "observe"))
              ((name . "requirements-settled") (scope . "local")
               (required . t) (retryPolicy . "idempotent"))
              ((name . "workspace-released") (scope . "workspace")
               (required . t) (retryPolicy . "idempotent")))
            :id "closeout-reconcile")))
     (dolist (entry '(("agent-termination" . "agent:end")
                      ("plan-terminal" . "plan:none")
                      ("workspace-released" . "workspace:absent")))
       (setq closeout
             (che-closeout-record-condition
              "session-reconcile" "closeout-reconcile"
              (che-closeout-revision closeout) (car entry) 'satisfied
              :evidence-id (cdr entry))))
     (setq closeout (che-agent-reconcile-task-closeout task))
     (should (eq (che-closeout-status closeout) 'completed))
     (should (eq (che-task-status task) 'partial))
     (should-error
      (let ((other (copy-che-task task)))
        (setf (che-task-id other) "not-completed"
              (che-task-metadata other)
              '((closeoutId . "closeout-reconcile")
                (closeoutOutcome . "failed")))
        (che-agent-reconcile-task-closeout other))))))

(ert-deftest che-agent-records-closeout-declaration-failure-before-dispatch ()
  "An invalid closeout declaration fails its task without model dispatch."
  (che-test-with-temp-dir
   (let* ((che-task-directory temp-dir)
          (che-task--registry (make-hash-table :test 'equal))
          (che-task--loaded-p nil)
          (session (che-session-create "Invalid closeout" 'kimi-code))
          (requests 0))
     (cl-letf (((symbol-function 'che-llm-request-async)
                (lambda (&rest _arguments)
                  (cl-incf requests))))
       (should-error
        (che-agent-start
         (list :provider 'kimi-code :session session :track-task t
               :task-id "invalid-closeout-task"
               :closeout-postconditions
               '(((name . "agent-termination") (scope . "remote")))
               :messages (list (che-agent-test--user-message))))
        :type 'che-closeout-invalid))
     (should (zerop requests))
     (let ((task (che-task-get "invalid-closeout-task")))
       (should (eq (che-task-status task) 'failed))
       (should (string-match-p "invalid condition" (che-task-error task)))))))

(ert-deftest che-agent-refuses-an-unresolvable-requirement-before-dispatch ()
  "A declared intake link must resolve before any model request begins."
  (che-test-with-temp-dir
   (let* ((che-task-directory temp-dir)
          (che-task--registry (make-hash-table :test 'equal))
          (che-task--loaded-p nil)
          (session (che-session-create "Missing intake" 'kimi-code))
          (requests 0))
     (cl-letf (((symbol-function 'che-llm-request-async)
                (lambda (&rest _arguments)
                  (cl-incf requests))))
       (should-error
        (che-agent-start
         (list :provider 'kimi-code :session session :track-task t
               :task-metadata '((requirementIntakeId . "missing-intake"))
               :messages (list (che-agent-test--user-message))))))
     (should (zerop requests))
     (let ((task (car (che-task-list (che-session-id session)))))
       (should (eq (che-task-status task) 'failed))
       (should (string-match-p "does not exist" (che-task-error task)))))))

(ert-deftest che-agent-runtime-task-cancels-the-live-run-once ()
  "Cancelling a foreground task cancels its attached agent run."
  (che-test-with-temp-dir
   (let* ((che-task-directory temp-dir)
          (che-task--registry (make-hash-table :test 'equal))
          (che-task--loaded-p nil)
          (session (make-che-session :id "cancel-session"
                                      :name "Cancelable run"
                                      :model-id 'kimi-code))
          run)
     (cl-letf (((symbol-function 'che-llm-request-async)
                (che-agent-test--stub-transport nil (list nil))))
       (setq run
             (che-agent-start
              (list :provider 'kimi-code
                    :messages (list (che-agent-test--user-message))
                    :session session
                    :track-task t))))
     (che-task-cancel (che-agent-run-state-task-id run) "stop")
     (che-test-store-wait (lambda () (che-agent-run-state-done run)))
     (should (che-agent-run-state-done run))
     (should (eq (che-agent-run-state-status run) 'cancelled))
     (should (eq (che-task-status
                 (che-task-get (che-agent-run-state-task-id run)))
                 'cancelled)))))

(ert-deftest che-agent-successful-tool-result-exposes-scoped-evidence-id ()
  "A tracked Agent can cite a real post-tool event in its work plan."
  (che-test-with-temp-dir
   (let* ((che-task-directory temp-dir)
          (che-task--registry (make-hash-table :test 'equal))
          (che-task--loaded-p nil)
          (che-tool-forge--registry (make-hash-table :test 'eq))
          (exec-counter (list 0))
          (calls (list nil))
          (session (make-che-session :id "evidence-session"
                                      :name "Evidence run"
                                      :model-id 'kimi-code))
          run)
     (che-agent-test--register-demo-tool exec-counter)
     (cl-letf (((symbol-function 'che-llm-request-async)
                (che-agent-test--stub-transport
                 (list (list :content che-agent-test--tool-call-mdp)
                       '(:content "done"))
                 calls)))
       (setq run
             (che-agent-test--start-and-settle
              (list :provider 'kimi-code
                    :messages (list (che-agent-test--user-message))
                    :session session
                    :track-task t))))
     (let ((result (car (che-agent-run-state-tool-results run))))
       (should (string-match
                "\\`Evidence ID: \\([^[:space:]]+\\)\nProgress call ID: [^\n]+\necho:hi\\'"
                result))
       (let ((evidence-id (match-string 1 result))
             (task-id (che-agent-run-state-task-id run)))
         (should
          (che-work-plan-evidence-known-p session task-id evidence-id))
         (let ((record
                (seq-find
                 (lambda (item)
                   (equal evidence-id (alist-get 'event_id item)))
                 (che-session-wire-read-all (che-session-id session)))))
           (should (equal task-id (alist-get 'agent_task_id record)))))))))

(ert-deftest che-agent-native-child-tool-evidence-retains-owner-task ()
  "An untracked native child exposes evidence usable by its owned Plan."
  (che-test-with-temp-dir
   (let* ((che-task-directory temp-dir)
          (che-task--registry (make-hash-table :test 'equal))
          (che-task--loaded-p nil)
          (che-tool-forge--registry (make-hash-table :test 'eq))
          (exec-counter (list 0))
          (calls (list nil))
          (session (make-che-session
                    :id "native-evidence-session" :name "Native evidence"
                    :model-id 'kimi-code :parent-session-id "parent-session"
                    :metadata '((parentTaskId . "native-child-task"))))
          run)
     (che-agent-test--register-demo-tool exec-counter)
     (cl-letf (((symbol-function 'che-llm-request-async)
                (che-agent-test--stub-transport
                 (list (list :content che-agent-test--tool-call-mdp)
                       '(:content "done")) calls)))
       (setq run
             (che-agent-test--start-and-settle
              (list :provider 'kimi-code
                    :messages (list (che-agent-test--user-message))
                    :session session))))
     (should-not (che-agent-run-state-task-id run))
     (let ((result (car (che-agent-run-state-tool-results run))))
       (should (string-match "\\`Evidence ID: \\([^[:space:]]+\\)" result))
       (let* ((id (match-string 1 result))
              (record (seq-find
                       (lambda (r) (equal id (alist-get 'event_id r)))
                       (che-session-wire-read-all (che-session-id session)))))
         (should (equal "native-child-task"
                        (alist-get 'agent_task_id record)))
         (should-not (equal (alist-get 'task_id record)
                            (alist-get 'agent_task_id record)))
         (should (che-work-plan-evidence-known-p session "native-child-task" id))
         (should-not (che-work-plan-evidence-known-p session "foreign-task" id)))))))

(ert-deftest che-agent-executes-tool-and-feeds-result-back ()
  "Test a tool call is executed and its result drives a follow-up turn."
  (let ((che-tool-forge--registry (make-hash-table :test 'eq))
        (exec-counter (list 0))
        (calls (list nil))
        (events nil))
    (che-agent-test--register-demo-tool exec-counter)
    (cl-letf (((symbol-function 'che-llm-request-async)
               (che-agent-test--stub-transport
                (list (list :content che-agent-test--tool-call-mdp)
                      '(:content "工具结果已收到"))
                calls)))
      (che-agent-start
       (list :provider 'kimi-code
             :messages (list (che-agent-test--user-message))
             :on-event (lambda (event) (setq events (append events (list event))))))
      (let ((end (car (last events))))
        (should (eq (plist-get end :status) 'completed))
        (should (string= (plist-get end :content) "工具结果已收到"))
        (should (string-match-p
                 "\\`Progress call ID: [^\n]+\necho:hi\\'"
                 (car (plist-get end :tool-results)))))
      (should (= (car exec-counter) 1))
      (should (= (length (car calls)) 2))
      (let ((followup (car (last (cadr (car calls))))))
        (should (eq (che-message-role followup) :tool))
        (should (string-match-p "echo:hi" (che-message-content followup)))))))

(ert-deftest che-agent-structured-tool-format-survives-evidence-and-wire ()
  "MDP identity survives the evidence prefix, transcript and provider wire."
  (let* ((raw (che-tool-caller--stringify-result
               '(:status "opened" :path "demo.el")))
         (with-evidence
          (che-agent--result-with-evidence-id raw "evidence-1"))
         (run (che-agent--run-create :turn 1 :step 2))
         (message
          (che-agent--make-tool-message
           run '(:id "call-1" :name "open_file") with-evidence))
         (wire (che-llm--format-one-message message)))
    (should (eq 'mdp
                (get-text-property
                 0 'che-tool-result-format with-evidence)))
    (should (eq 'mdp
                (plist-get (che-message-metadata message)
                           :content-format)))
    (should (equal "opened"
                   (cdr (assoc "status"
                               (che-mdp-parse
                                (che-message-text message))))))
    (should (equal (che-message-text message)
                   (alist-get 'content wire)))
    (should (equal "call-1" (alist-get 'tool_call_id wire)))))

(ert-deftest che-agent-truncated-tool-result-drops-structured-format ()
  "A character cut is readable evidence, not a valid MDP document."
  (let* ((che-tool-caller-result-max-chars 24)
         (raw (che-tool-caller--stringify-result
               '(:status "opened" :path "a/very/long/path.el")))
         (message
          (che-agent--make-tool-message
           (che-agent--run-create :turn 1 :step 1)
           '(:id "call-1" :name "open_file") raw)))
    (should (string-match-p (regexp-quote "characters omitted from the middle")
                            (che-message-text message)))
    (should-not (plist-get (che-message-metadata message)
                           :content-format))))

(ert-deftest che-agent-retries-after-parse-error ()
  "Test a malformed tool call attempt triggers a parse error follow-up."
  (let ((calls (list nil))
        (events nil))
    (cl-letf (((symbol-function 'che-llm-request-async)
               (che-agent-test--stub-transport
                '((:content "- tool_call: not-an-object")
                  (:content "修复后的回答"))
                calls)))
      (che-agent-start
       (list :provider 'kimi-code
             :messages (list (che-agent-test--user-message))
             :on-event (lambda (event) (setq events (append events (list event))))))
      (should (= (length (car calls)) 2))
      (let ((followup (car (last (cadr (car calls))))))
        (should (string-match-p "could not be parsed"
                                (che-message-content followup))))
      (should (eq (plist-get (car (last events)) :status) 'completed)))))

(ert-deftest che-agent-stops-at-max-steps ()
  "Test the run stops with reason max-steps when the limit is reached."
  (let ((che-tool-forge--registry (make-hash-table :test 'eq))
        (exec-counter (list 0))
        (calls (list nil))
        (events nil))
    (che-agent-test--register-demo-tool exec-counter)
    (cl-letf (((symbol-function 'che-llm-request-async)
               (che-agent-test--stub-transport
                (make-list 3 (lambda ()
                               (list :content che-agent-test--tool-call-mdp)))
                calls)))
      (che-agent-start
       (list :provider 'kimi-code
             :messages (list (che-agent-test--user-message))
             :max-steps 3
             :on-event (lambda (event) (setq events (append events (list event))))))
      (let ((end (car (last events))))
        (should (eq (plist-get end :status) 'stopped))
        (should (eq (plist-get end :reason) 'max-steps))
        (should (= (plist-get end :steps) 3)))
      (should (= (car exec-counter) 3)))))

(ert-deftest che-agent-cancel-prevents-further-processing ()
  "Test cancelling a run emits agent-end once and ignores late responses."
  (let ((saved-success nil)
        (events nil)
        run)
    (cl-letf (((symbol-function 'che-llm-request-async)
               (lambda (_model _messages success _error _options)
                 (setq saved-success success)
                 'stub-handle)))
      (setq run (che-agent-start
                 (list :provider 'kimi-code
                       :messages (list (che-agent-test--user-message))
                       :on-event (lambda (event) (setq events (append events (list event)))))))
      (should (che-agent-active-p run))
      (should (che-agent-cancel run))
      (should-not (che-agent-active-p run))
      (let ((end (car (last events))))
        (should (eq (plist-get end :type) 'agent-end))
        (should (eq (plist-get end :status) 'cancelled)))
      ;; A late transport callback must be ignored.
      (funcall saved-success '(:content "迟到回答"))
      (should (= (length (cl-remove-if-not
                          (lambda (event) (eq (plist-get event :type) 'agent-end))
                          events))
                 1)))))

(ert-deftest che-agent-refuses-tool-calls-from-truncated-response ()
  "Test tool calls in a length truncated response are refused, not executed."
  (let ((che-tool-forge--registry (make-hash-table :test 'eq))
        (exec-counter (list 0))
        (calls (list nil))
        (events nil))
    (che-agent-test--register-demo-tool exec-counter)
    (cl-letf (((symbol-function 'che-llm-request-async)
               (che-agent-test--stub-transport
                (list (list :content che-agent-test--tool-call-mdp
                            :finish-reason "length")
                      '(:content "重新发出的回答"))
                calls)))
      (che-agent-start
       (list :provider 'kimi-code
             :messages (list (che-agent-test--user-message))
             :on-event (lambda (event) (setq events (append events (list event))))))
      (should (= (car exec-counter) 0))
      (should (cl-some (lambda (event)
                         (eq (plist-get event :type) 'truncated))
                       events))
      (let ((end (car (last events))))
        (should (eq (plist-get end :status) 'completed))
        (should (equal (plist-get end :tool-results)
                       (list che-agent-truncated-tool-result-text))))
      (let ((followup (car (last (cadr (car calls))))))
        (should (eq (che-message-role followup) :tool))
        (should (string-match-p "truncated"
                                (che-message-content followup)))))))

(ert-deftest che-agent-injects-incorporation-messages ()
  "Test incorporation messages are appended before the request is sent."
  (let ((calls (list nil))
        (incorporated nil))
    (cl-letf (((symbol-function 'che-llm-request-async)
               (che-agent-test--stub-transport
                '((:content "回答"))
                calls)))
      (che-agent-start
       (list :provider 'kimi-code
             :messages (list (che-agent-test--user-message))
             :incorporation-fn (lambda (_run)
                            (unless incorporated
                              (setq incorporated t)
                              (list (make-che-message
                                     :id "incorporate-1"
                                     :role :user
                                     :content "补充指令"
                                     :timestamp (current-time)))))))
      (let ((sent (caar calls)))
        (should (= (length sent) 2))
        ;; Introduced by a marker saying when it arrived: on the wire only
        ;; role and content travel, so an injected message that says
        ;; nothing about itself is indistinguishable from one the user sent
        ;; before the run began.
        (should (string-match-p "^\\[arrived while you were working · "
                                (che-message-content (cadr sent))))
        (should (string-match-p "^补充指令$"
                                (che-message-content (cadr sent))))))))

(ert-deftest che-agent-incorporation-marks-which-input-is-which ()
  "Several messages injected at once say how many there were and in
what order.  Three adjacent user turns with nothing to tell them apart
left the model unable to say which was the correction."
  (let ((calls (list nil))
        (incorporated nil))
    (cl-letf (((symbol-function 'che-llm-request-async)
               (che-agent-test--stub-transport '((:content "回答")) calls)))
      (che-agent-start
       (list :provider 'kimi-code
             :messages (list (che-agent-test--user-message))
             :incorporation-fn
             (lambda (_run)
               (unless incorporated
                 (setq incorporated t)
                 (list (make-che-message :id "s1" :role :user
                                          :content "first"
                                          :timestamp (current-time))
                       (make-che-message :id "s2" :role :user
                                          :content "second"
                                          :timestamp (current-time))))))))
    (let ((sent (caar calls)))
      (should (= 3 (length sent)))
      (should (string-match-p "^\\[input 1 of 2 · "
                              (che-message-content (nth 1 sent))))
      (should (string-match-p "^\\[input 2 of 2 · "
                              (che-message-content (nth 2 sent)))))))

(ert-deftest che-agent-incorporation-leaves-the-session-copy-unmarked ()
  "The marker is on the wire, not on the message the user can see.
The same struct is in the session and on screen, where an explanation of
when it arrived is noise."
  (let ((calls (list nil))
        (incorporated nil)
        (original (make-che-message :id "s1" :role :user
                                    :content "补充"
                                    :timestamp (current-time))))
    (cl-letf (((symbol-function 'che-llm-request-async)
               (che-agent-test--stub-transport '((:content "回答")) calls)))
      (che-agent-start
       (list :provider 'kimi-code
             :messages (list (che-agent-test--user-message))
             :incorporation-fn (lambda (_run)
                            (unless incorporated
                              (setq incorporated t)
                              (list original))))))
    (should (string= "补充" (che-message-content original)))))

(ert-deftest che-agent-incorporation-gives-the-budget-back ()
  "A message arriving mid-run gets as many steps as the first one did.
Incorporation used to spend the budget rather than bring any: six of eight
steps spent on the question left the correction two."
  (let ((run (che-agent--run-create :max-steps 8 :step-budget 8 :step 5)))
    (che-agent-incorporate run (make-che-message :id "s1" :role :user
                                             :content "改一下"))
    (should (= 13 (che-agent-run-state-max-steps run)))))

(ert-deftest che-agent-incorporation-preserves-unlimited-budget ()
  "An arriving input is admitted once without arithmetic on an unlimited ceiling."
  (dolist (limit '(unlimited nil 0 -1))
    (let* ((events nil)
           (message (make-che-message :id "unlimited-input" :role :user
                                      :content "Continue with the new evidence"))
           (run (che-agent--run-create
                 :max-steps limit :step-budget limit :step 5000
                 :on-event (lambda (event) (push event events)))))
      (should (eq message (che-agent-incorporate run message)))
      (should (equal limit (che-agent-run-state-max-steps run)))
      (should (equal (list message)
                     (che-agent-run-state-incorporation-queue run)))
      (should (= 1 (seq-count
                    (lambda (event)
                      (eq 'incorporation-admitted (plist-get event :type)))
                    events))))))

(ert-deftest che-agent-custom-should-stop-overrides-default ()
  "Test a custom should-stop predicate ends the loop early."
  (let ((che-tool-forge--registry (make-hash-table :test 'eq))
        (exec-counter (list 0))
        (calls (list nil))
        (events nil))
    (che-agent-test--register-demo-tool exec-counter)
    (cl-letf (((symbol-function 'che-llm-request-async)
               (che-agent-test--stub-transport
                (list (list :content che-agent-test--tool-call-mdp))
                calls)))
      (che-agent-start
       (list :provider 'kimi-code
             :messages (list (che-agent-test--user-message))
             :should-stop-fn (lambda (_run _processed) t)
             :on-event (lambda (event) (setq events (append events (list event))))))
      (should (= (car exec-counter) 1))
      (should (= (length (car calls)) 1))
      (should (eq (plist-get (car (last events)) :status) 'completed)))))

(ert-deftest che-agent-default-followup-text-contract ()
  "Test the default follow-up text covers parse errors and tool results."
  (should (string-match-p
           "could not be parsed"
           (che-agent--default-followup-text
            '(:tool-calls nil :parse-error t))))
  (let ((text (che-agent--default-followup-text
               (list :tool-calls '((:name "files_read"
                                     :arguments (("path" . "fixture/x"))))
                     :tool-results (list (make-string 50 ?x))
                     :parse-error nil))))
    (should (string-match-p "files_read" text))
    (should (string-match-p (make-string 50 ?x) text))))

(ert-deftest che-agent-uses-followup-request-options-after-first-turn ()
  "Follow-up options merge without changing the immutable model identity."
  (let ((che-tool-forge--registry (make-hash-table :test 'eq))
        (exec-counter (list 0))
        (seen-options nil)
        run)
    (che-agent-test--register-demo-tool exec-counter)
    (cl-letf (((symbol-function 'che-llm-request-async)
               (lambda (_model _messages success _error options)
                 (push options seen-options)
                 (funcall success (if (= (length seen-options) 1)
                                      (list :content che-agent-test--tool-call-mdp)
                                    '(:content "done")))
                 'stub-handle)))
      (setq run
            (che-agent-start
             (list :provider 'kimi-code
                   :model "k3-256k"
                   :messages (list (che-agent-test--user-message))
                   :request-options
                   '(:model "wrong-first" :timeout 60 :temperature 1)
                   :followup-request-options
                   '(:model "wrong-followup" :timeout 300))))
      (should (eq 'kimi-code (che-agent-run-state-provider run)))
      (should (equal "k3-256k" (che-agent-run-state-model run)))
      (should (= (plist-get (car seen-options) :timeout) 300))
      (should (= (plist-get (cadr seen-options) :timeout) 60))
      (should (equal (plist-get (car seen-options) :temperature) 1))
      (should (cl-every
               (lambda (options)
                 (equal "k3-256k" (plist-get options :model)))
               seen-options)))))

(ert-deftest che-agent-persists-exact-model-tuning-options ()
  "Restart-safe request state preserves every governed tuning control."
  (let* ((options
          '(:temperature 0.2 :top-p 0.8 :presence-penalty 0.1
            :frequency-penalty 0.3 :reasoning t :reasoning-effort high
            :thinking enabled :context-window 1048576
            :max-tokens 200 :timeout 60
            :connection-profile-id "profile-1"
            :api-key "must-not-persist"))
         (stored (che-agent--durable-request-options options))
         (restored (che-agent--restore-request-options stored)))
    (dolist (key che-agent--durable-request-option-keys)
      (should (equal (plist-get options key) (plist-get restored key))))
    (should-not (plist-member restored :api-key))))

(ert-deftest che-agent-refuses-a-run-without-concrete-model-identity ()
  "A provider without a model cannot start an untraceable Agent run."
  (let ((che-llm-providers (copy-tree che-llm-providers)))
    (che-llm-register-provider 'identity-test-provider :name "Identity Test")
    (should-error
     (che-agent-start
      (list :provider 'identity-test-provider
            :messages (list (che-agent-test--user-message))))
     :type 'error)))

(ert-deftest che-agent-transform-context-runs-before-dispatch ()
  "Test per-step context transforms rewrite messages before transport."
  (let ((calls (list nil)))
    (cl-letf (((symbol-function 'che-llm-request-async)
               (che-agent-test--stub-transport
                '((:content "ok"))
                calls)))
      (che-agent-start
       (list :provider 'kimi-code
             :messages (list (che-agent-test--user-message))
             :transform-context-fn
             (lambda (_run messages)
               (append messages
                       (list (make-che-message
                              :id "context-1"
                              :role :system
                              :content "transformed"
                              :timestamp (current-time)))))))
      (let ((sent (caar calls)))
        (should (= (length sent) 2))
        (should (string= (che-message-content (car (last sent)))
                         "transformed"))))))

(ert-deftest che-agent-prepare-next-turn-appends-before-continuation ()
  "Test prepare-next-turn can append context before continued tool turns."
  (let ((che-tool-forge--registry (make-hash-table :test 'eq))
        (exec-counter (list 0))
        (calls (list nil)))
    (che-agent-test--register-demo-tool exec-counter)
    (cl-letf (((symbol-function 'che-llm-request-async)
               (che-agent-test--stub-transport
                (list (list :content che-agent-test--tool-call-mdp)
                      '(:content "done"))
                calls)))
      (che-agent-start
       (list :provider 'kimi-code
             :messages (list (che-agent-test--user-message))
             :prepare-next-turn-fn
             (lambda (_run processed)
               (when (plist-get processed :tool-calls)
                 (list (make-che-message
                        :id "prepared-1"
                        :role :system
                        :content "prepared context"
                        :timestamp (current-time)))))))
      (let ((second (cadr (car calls))))
        (should (string= (che-message-content (car (last second)))
                         "prepared context"))))))

(ert-deftest che-agent-lifo-queue-mode-delivers-newest-incorporation-first ()
  "Test LIFO queue mode changes incorporation delivery order."
  (let ((calls (list nil))
        saved-success
        run)
    (cl-letf (((symbol-function 'che-llm-request-async)
               (lambda (_model messages success _error _options)
                 (setcar calls (append (car calls) (list messages)))
                 (setq saved-success success)
                 'stub-handle)))
      (setq run
            (che-agent-start
             (list :provider 'kimi-code
                   :messages (list (che-agent-test--user-message))
                   :queue-mode 'lifo)))
      (che-agent-incorporate
       run
       (make-che-message :id "incorporate-a" :role :user :content "first"))
      (che-agent-incorporate
       run
       (make-che-message :id "incorporate-b" :role :user :content "second"))
      (funcall saved-success '(:content "initial"))
      (let ((second-request (cadr (car calls))))
        ;; Matched rather than compared: each injected message now carries
        ;; a marker saying when it arrived and where it sat in the batch.
        (should (string-match-p "^second$"
                                (che-message-content (nth 2 second-request))))
        (should (string-match-p "^first$"
                                (che-message-content (nth 3 second-request))))
        (should (string-match-p "input 1 of 2"
                                (che-message-content (nth 2 second-request))))
        (should (string-match-p "input 2 of 2"
                                (che-message-content
                                 (nth 3 second-request))))))))

(ert-deftest che-agent-cancel-runs-registered-cancel-functions ()
  "Test cancellation propagates through registered callbacks."
  (let ((saved-success nil)
        (cancelled nil)
        run)
    (cl-letf (((symbol-function 'che-llm-request-async)
               (lambda (_model _messages success _error _options)
                 (setq saved-success success)
                 'stub-handle)))
      (setq run (che-agent-start
                 (list :provider 'kimi-code
                       :messages (list (che-agent-test--user-message)))))
      (che-agent-add-cancel-function
       run
       (lambda (_run) (setq cancelled t)))
      (should (che-agent-cancel run))
      (should cancelled)
      (funcall saved-success '(:content "late"))
      (should (eq (che-agent-run-state-status run) 'cancelled)))))

(ert-deftest che-agent-cancelled-tool-batch-stops-before-next-tool ()
  "Test cancellation after one tool prevents later tools from running."
  (let ((che-tool-forge--registry (make-hash-table :test 'eq))
        (first-count 0)
        (second-count 0)
        (calls (list nil))
        run)
    (che-test-register-tool
     (make-che-forged-tool
      :id 'first-tool
      :name "First Tool"
      :description "First"
      :language 'elisp
      :compiled-function (lambda (&rest _)
                           (setq first-count (1+ first-count))
                           "first")
      :is-active t
      :usage-count 0))
    (che-test-register-tool
     (make-che-forged-tool
      :id 'second-tool
      :name "Second Tool"
      :description "Second"
      :language 'elisp
      :compiled-function (lambda (&rest _)
                           (setq second-count (1+ second-count))
                           "second")
      :is-active t
      :usage-count 0))
    (let ((che-plugin-after-tool-call-functions
           (list (lambda (active-run _call _result)
                   (che-agent-cancel active-run))))
          (responses
           (list (list :content ""
                       :tool-calls
                       (list (list :id "call-1"
                                   :name "first-tool"
                                   :arguments nil)
                             (list :id "call-2"
                                   :name "second-tool"
                                   :arguments nil))))))
      (cl-letf (((symbol-function 'che-llm-request-async)
                 (che-agent-test--stub-transport
                  responses
                  calls)))
        (setq run
              (che-agent-start
               (list :provider 'kimi-code
                     :messages (list (che-agent-test--user-message)))))))
    (should (= first-count 1))
    (should (= second-count 0))
    (should (eq (che-agent-run-state-status run) 'cancelled))))

(ert-deftest che-agent-executes-native-tool-calls ()
  "Test provider tool_calls are executed and returned as :tool messages."
  (let ((che-tool-forge--registry (make-hash-table :test 'eq))
        (exec-counter (list 0))
        (calls (list nil))
        (events nil))
    (che-agent-test--register-demo-tool exec-counter)
    (cl-letf (((symbol-function 'che-llm-request-async)
               (che-agent-test--stub-transport
                (list (list :content ""
                            :tool-calls (list (list :id "call-1"
                                                    :name "demo-tool"
                                                    :arguments '(("input" . "hi")))))
                      '(:content "native done"))
                calls)))
      (che-agent-start
       (list :provider 'kimi-code
             :messages (list (che-agent-test--user-message))
             :on-event (lambda (event) (setq events (append events (list event))))))
      (should (= (car exec-counter) 1))
      (should (= (length (car calls)) 2))
      (let* ((second (cadr (car calls)))
             (assistant (nth 1 second))
             (tool (nth 2 second)))
        (should (eq (che-message-role assistant) :assistant))
        (should (equal (plist-get (car (che-message-tool-calls assistant)) :name)
                       "demo-tool"))
        (should (eq (che-message-role tool) :tool))
        (should (string= (plist-get (che-message-metadata tool) :tool-call-id)
                         "call-1"))
        (should (string-match-p "echo:hi" (che-message-content tool))))
      (should (eq (plist-get (car (last events)) :status) 'completed)))))

(ert-deftest che-agent-refuses-unchanged-failed-tool-retries-before-execution ()
  "An unchanged failed call executes once and then ends blocked after refusals."
  (che-test-with-temp-dir
   (let ((che-tool-forge--registry (make-hash-table :test 'eq))
        (transport-calls (list nil))
        (executions 0)
        (events nil)
        (session (make-che-session
                  :id "retry-refusal-session"
                  :name "Retry refusal"
                  :model-id 'kimi-code))
        run)
    (che-test-register-tool
     (make-che-forged-tool
      :id 'failing-tool :name "Failing Tool"
      :language 'elisp
      :parameters '((:name "input" :type "string" :required t))
      :effects '(read)
      :async-function
      (lambda (_arguments _success error-callback)
        (cl-incf executions)
        (funcall error-callback
                 "remote failure request 550e8400-e29b-41d4-a716-446655440000")
        #'ignore)
      :is-active t))
    (let ((responses
           (cl-loop for index from 1 to 4
                    collect
                    (list :content ""
                          :tool-calls
                          (list (list :id (format "failed-%d" index)
                                      :name "failing-tool"
                                      :arguments '(("input" . "same"))))))))
      (cl-letf (((symbol-function 'che-llm-request-async)
                 (che-agent-test--stub-transport responses transport-calls)))
        (setq run
              (che-agent-test--start-and-settle
               (list :provider 'kimi-code
                     :session session
                     :messages (list (che-agent-test--user-message))
                     :max-steps 8
                     :on-event (lambda (event) (push event events)))))))
    (should (= executions 1))
    (should (= (length (car transport-calls)) 4))
    (let ((refusals
           (nreverse
            (seq-filter
             (lambda (event)
               (eq (plist-get event :type) 'execution-retry-refused))
             events))))
      (should (= 3 (length refusals)))
      (should (equal '(1 2 3)
                     (mapcar (lambda (event)
                               (plist-get event :repeat-count))
                             refusals))))
    (let ((wire-refusals
           (seq-filter
            (lambda (record)
              (equal "execution-retry-refused" (alist-get 'kind record)))
            (che-session-wire-read-all (che-session-id session)))))
      (should (= 3 (length wire-refusals)))
      (should
       (equal '(1 2 3)
              (mapcar
               (lambda (record)
                 (alist-get 'repeat_count (alist-get 'payload record)))
               wire-refusals))))
    (should (eq (che-agent-run-state-status run) 'error))
    (should (string-prefix-p "blocked:" (che-agent-run-state-reason run)))
    (should (= 4 (length (che-agent-run-state-tool-results run))))
    (should
     (string-match-p
      "Unchanged retry refused locally"
      (car (last (che-agent-run-state-tool-results run))))))))

(ert-deftest che-agent-incorporate-and-follow-up-queues ()
  "Test follow-up runs after the agent would otherwise stop."
  (let ((calls (list nil))
        (queued nil)
        run)
    (cl-letf (((symbol-function 'che-llm-request-async)
               (che-agent-test--stub-transport
                '((:content "first")
                  (:content "after follow-up"))
                calls)))
      (setq run (che-agent-start
                 (list :provider 'kimi-code
                       :messages (list (che-agent-test--user-message))
                       :on-event
                       (lambda (event)
                         (when (and (not queued)
                                    (eq (plist-get event :type) 'response))
                           (setq queued t)
                           (che-agent-follow-up
                            (plist-get event :run)
                            (make-che-message
                             :id "follow-1"
                             :role :user
                             :content "continue"
                             :timestamp (current-time))))))))
      (should (che-agent-run-state-done run))
      (should (= (length (car calls)) 2))
      (should (string= (che-message-content (car (last (cadr (car calls)))))
                       "continue")))))

(ert-deftest che-agent-followup-callback-can-continue-a-natural-stop ()
  "A no-tool answer consults the caller continuation policy before finishing."
  (let ((calls (list nil))
        (continuations 0))
    (cl-letf (((symbol-function 'che-llm-request-async)
               (che-agent-test--stub-transport
                '((:content "checkpoint") (:content "done")) calls)))
      (che-agent-start
       (list :provider 'kimi-code
             :messages (list (che-agent-test--user-message))
             :followup-fn
             (lambda (_processed)
               (when (= continuations 0)
                 (setq continuations 1)
                 "Continue the active objective."))
             :on-event #'ignore)))
    (should (= 2 (length (car calls))))
    (should (string-match-p
             "Continue the active objective"
             (che-message-content (car (last (cadr (car calls)))))))))

(ert-deftest che-agent-no-tool-incorporate-runs-before-default-stop ()
  "Test mid-run incorporation continues even when the current turn has no tools."
  (let ((calls (list nil))
        (queued nil)
        run)
    (cl-letf (((symbol-function 'che-llm-request-async)
               (che-agent-test--stub-transport
                '((:content "first")
                  (:content "after incorporate"))
                calls)))
      (setq
       run
       (che-agent-start
        (list
         :provider 'kimi-code
         :messages (list (che-agent-test--user-message))
         :on-event
         (lambda (event)
           (when (and (not queued)
                      (eq (plist-get event :type) 'response))
             (setq queued t)
             (che-agent-incorporate
              (plist-get event :run)
              (make-che-message
               :id "incorporate-2"
               :role :user
               :content "new constraint"
               :timestamp (current-time))))))))
      (should (che-agent-run-state-done run))
      (should (= (length (car calls)) 2))
      (should (string-match-p
               "^new constraint$"
               (che-message-content (car (last (cadr (car calls))))))))))

(ert-deftest che-agent-run-stage-control-is-kernel-owned ()
  "The summary declaration changes Run state without ordinary tool execution."
  (let ((calls (list nil))
        (events nil)
        (ordinary-execution nil)
        run)
    (cl-letf (((symbol-function 'che-llm-request-async)
               (che-agent-test--stub-transport
                '((:content "" :tool-calls
                   ((:id "stage-1" :name "run_stage_set"
                     :arguments (("stage" . "summary")))))
                  (:content "final synthesis"))
                calls))
              ((symbol-function 'che-tool-caller-execute-async)
               (lambda (&rest _)
                 (setq ordinary-execution t)
                 (error "Kernel control reached ordinary tool execution"))))
      (setq run
            (che-agent-start
             (list :provider 'kimi-code
                   :messages (list (che-agent-test--user-message))
                   :on-event
                   (lambda (event) (setq events (append events (list event))))))))
    (should (che-agent-run-state-done run))
    (should (eq 'summary (che-agent-run-state-run-stage run)))
    (should-not ordinary-execution)
    (should (= 2 (length (car calls))))
    (let ((changed (seq-find
                    (lambda (event)
                      (eq 'run-stage-changed (plist-get event :type)))
                    events)))
      (should changed)
      (should (eq 'working (plist-get changed :previous)))
      (should (eq 'summary (plist-get changed :current))))))

(ert-deftest che-agent-run-stage-control-replay-is-idempotent ()
  "Repeating summary records a replay without another state mutation."
  (let ((calls (list nil))
        events
        run)
    (cl-letf (((symbol-function 'che-llm-request-async)
               (che-agent-test--stub-transport
                '((:content "" :tool-calls
                   ((:id "stage-first" :name "run_stage_set"
                     :arguments (("stage" . "summary")))))
                  (:content "" :tool-calls
                   ((:id "stage-replay" :name "run_stage_set"
                     :arguments (("stage" . "summary")))))
                  (:content "final synthesis"))
                calls)))
      (setq run
            (che-agent-start
             (list :provider 'kimi-code
                   :messages (list (che-agent-test--user-message))
                   :on-event
                   (lambda (event) (setq events (append events (list event))))))))
    (should (che-agent-run-state-done run))
    (let ((changes
           (seq-filter
            (lambda (event)
              (eq 'run-stage-changed (plist-get event :type)))
            events)))
      (should (= 2 (length changes)))
      (should-not (plist-get (car changes) :replayed))
      (should (plist-get (cadr changes) :replayed))
      (should (eq 'summary (plist-get (cadr changes) :previous))))))

(ert-deftest che-agent-summary-stage-defers-input-to-successor-run ()
  "Input admitted after summary begins never enters the current Run context."
  (let ((request-count 0)
        second-success
        events
        run)
    (cl-letf (((symbol-function 'che-llm-request-async)
               (lambda (_model _messages success _error _options)
                 (cl-incf request-count)
                 (if (= request-count 1)
                     (funcall
                      success
                      '(:content "" :tool-calls
                        ((:id "stage-2" :name "run_stage_set"
                          :arguments (("stage" . "summary"))))))
                   (setq second-success success))
                 'stub-handle)))
      (setq run
            (che-agent-start
             (list :provider 'kimi-code
                   :messages (list (che-agent-test--user-message))
                   :on-event
                   (lambda (event) (setq events (append events (list event)))))))
      (should (eq 'summary (che-agent-run-state-run-stage run)))
      (should second-success)
      (let ((message (make-che-message
                      :id "successor-input" :role :user
                      :content "Handle this next"
                      :timestamp (current-time))))
        (che-agent-incorporate run message)
        (should-not (che-agent-run-state-incorporation-queue run))
        (should (equal (list message)
                       (che-agent-run-state-successor-incorporation-queue run)))
        (funcall second-success '(:content "current run final"))
        (let ((end (car (last events))))
          (should (eq 'agent-end (plist-get end :type)))
          (should (equal (list message)
                         (plist-get end :successor-incorporations))))))))

(ert-deftest che-agent-progress-shape-refusal-recovers-without-effects ()
  "Reject the complete mixed batch and permit a standalone corrected report."
  (let ((calls (list nil)) (ordinary 0) run)
    (cl-letf (((symbol-function 'che-llm-request-async)
               (che-agent-test--stub-transport
                '((:content "Waiting intentionally" :tool-calls
                   ((:id "p1" :name "progress_report" :arguments nil)
                    (:id "write1" :name "files_write" :arguments nil)))
                  (:content "" :tool-calls
                   ((:id "p2" :name "progress_report"
                     :arguments (("objective" . "Wait") ("finding" . "Poll owned job")
                                 ("evidence" . []) ("next_action" . "Poll")
                                 ("repeat_calls" . 2) ("stop_condition" . "Terminal")
                                 ("repeat_call" . (("name" . "files_read")
                                                   ("arguments" . (("path" . "poll")))))))))
                  (:content "done")) calls))
              ((symbol-function 'che-tool-caller-execute-async)
               (lambda (&rest _) (cl-incf ordinary) (error "Unexpected effect"))))
      (setq run (che-agent-start
                 (list :provider 'kimi-code :max-steps 10
                       :messages (list (che-agent-test--user-message))))))
    (should (eq 'completed (che-agent-run-state-status run)))
    (should (= ordinary 0))
    (should (= (length (car calls)) 3))
    (should (= 0 (che-agent-progress-state-same-refusal-count
                  (che-agent-run-state-progress-state run))))
    (should (= 2 (che-agent-progress-state-repeat-remaining
                  (che-agent-run-state-progress-state run))))
    (should (seq-some
             (lambda (message)
               (string-match-p "entire batch" (or (che-message-content message) "")))
             (cadr (car calls))))))

(ert-deftest che-agent-progress-shape-prose-only-recovers ()
  "The observed single control with accompanying prose gets correction feedback."
  (let ((calls (list nil)) run)
    (cl-letf (((symbol-function 'che-llm-request-async)
               (che-agent-test--stub-transport
                '((:content "Here is my progress" :tool-calls
                   ((:id "progress" :name "progress_report" :arguments nil)))
                  (:content "done")) calls)))
      (setq run (che-agent-start
                 (list :provider 'kimi-code :max-steps 10
                       :messages (list (che-agent-test--user-message))))))
    (should (eq 'completed (che-agent-run-state-status run)))
    (should (= 2 (length (car calls))))
    (let ((state (che-agent-run-state-progress-state run)))
      (should (= 1 (che-agent-progress-state-same-refusal-count state)))
      (should (= 0 (che-agent-progress-state-repeat-remaining state)))
      (should-not (che-agent-progress-state-evidence state)))))

(ert-deftest che-agent-progress-shape-refusal-is-bounded ()
  "Changing companion tools cannot evade the kernel refusal threshold."
  (let ((calls (list nil)) run)
    (cl-letf (((symbol-function 'che-llm-request-async)
               (che-agent-test--stub-transport
                (mapcar (lambda (name)
                          (list :content "extra" :tool-calls
                                (list (list :id name :name name :arguments nil)
                                      '(:id "progress" :name "progress_report" :arguments nil))))
                        '("files_write" "files_read" "run_stage_set" "files_grep"))
                calls))
              ((symbol-function 'che-tool-caller-execute-async)
               (lambda (&rest _) (error "Unexpected effect"))))
      (setq run (che-agent-start
                 (list :provider 'kimi-code :max-steps 10
                       :messages (list (che-agent-test--user-message))))))
    (should (= 4 (length (car calls))))
    (should (eq 'error (che-agent-run-state-status run)))
    (should (= 4 (che-agent-progress-state-same-refusal-count
                  (che-agent-run-state-progress-state run))))
    (should-not (che-agent-progress-state-evidence
                 (che-agent-run-state-progress-state run)))))

(ert-deftest che-agent-context-tool-call-restores-session-decoded-object-keys ()
  "Native Session decoding must not make a valid sealed call unrestorable."
  (let* ((call '(("id" . "call-restored") ("name" . "files_find")
                ("arguments" . (("directory" . "fixture/") ("terms" . ["needle"])))))
         (decoded (che-session--decoded-json-value
                   (json-parse-string (json-encode call) :object-type 'hash-table
                                      :array-type 'array))))
    (should (equal '(:id "call-restored" :name "files_find"
                        :arguments (("directory" . "fixture/") ("terms" . ["needle"])))
                   (che-agent--restore-context-tool-call decoded)))
    (should-error (che-agent--restore-context-tool-call
                   (append decoded '(("name" . "duplicate")))))
    (should-error (che-agent--restore-context-tool-call
                   (append decoded '((hidden . "field")))))))

(ert-deftest che-agent-run-stage-control-rejects-mixed-output ()
  "A stage declaration cannot hide beside prose or another tool call."
  (let ((calls (list nil)) run)
    (cl-letf (((symbol-function 'che-llm-request-async)
               (che-agent-test--stub-transport
                '((:content "I am probably done" :tool-calls
                   ((:id "stage-mixed" :name "run_stage_set"
                     :arguments (("stage" . "summary")))))
                  (:content "" :tool-calls
                   ((:id "stage-corrected" :name "run_stage_set"
                     :arguments (("stage" . "summary")))))
                  (:content "final synthesis"))
                calls)))
      (setq run
            (che-agent-start
             (list :provider 'kimi-code
                   :messages (list (che-agent-test--user-message))))))
    (should (che-agent-run-state-done run))
    (should (eq 'completed (che-agent-run-state-status run)))
    (should (eq 'summary (che-agent-run-state-run-stage run)))
    (should (= 3 (length (car calls))))
    (let ((messages (nth 1 (car calls))))
      (should (seq-some (lambda (m) (and (eq :tool (che-message-role m))
                                        (string-match-p "No calls in this response were executed" (che-message-content m))))
                        messages)))))

(ert-deftest che-agent-run-stage-control-mixed-business-call-has-no-effects ()
  (let ((calls (list nil)) executed run)
    (cl-letf (((symbol-function 'che-llm-request-async)
               (che-agent-test--stub-transport
                '((:content "" :tool-calls
                   ((:id "stage" :name "run_stage_set" :arguments (("stage" . "summary")))
                    (:id "mutation" :name "files_write" :arguments (("path" . "unused")))))
                  (:content "" :tool-calls
                   ((:id "stage-fixed" :name "run_stage_set" :arguments (("stage" . "summary")))))
                  (:content "done")) calls))
              ((symbol-function 'che-tool-caller-execute-async)
               (lambda (&rest _) (setq executed t) (error "Mixed business call executed"))))
      (setq run (che-agent-start (list :provider 'kimi-code :messages (list (che-agent-test--user-message))))))
    (should-not executed)
    (should (eq 'completed (che-agent-run-state-status run)))
    (let* ((messages (nth 1 (car calls)))
           (errors (seq-filter (lambda (m) (eq :tool (che-message-role m))) messages)))
      (should (= 2 (length errors))))))

(ert-deftest che-agent-run-stage-control-invalid-arguments-can-be-corrected ()
  (let ((calls (list nil)) run)
    (cl-letf (((symbol-function 'che-llm-request-async)
               (che-agent-test--stub-transport
                '((:content "" :tool-calls
                   ((:id "bad" :name "run_stage_set" :arguments (("stage" . "working") ("extra" . t)))))
                  (:content "" :tool-calls
                   ((:id "fixed" :name "run_stage_set" :arguments (("stage" . "summary")))))
                  (:content "done")) calls)))
      (setq run (che-agent-start (list :provider 'kimi-code :messages (list (che-agent-test--user-message))))))
    (should (eq 'completed (che-agent-run-state-status run)))
    (should (eq 'summary (che-agent-run-state-run-stage run)))))

(ert-deftest che-agent-run-stage-control-repeated-invalid-output-still-stops ()
  (let ((calls (list nil)) run)
    (cl-letf (((symbol-function 'che-llm-request-async)
               (che-agent-test--stub-transport
                (make-list 8 '(:content "mixed prose" :tool-calls
                               ((:id "invalid" :name "run_stage_set" :arguments (("stage" . "summary"))))))
                calls)))
      (setq run (che-agent-start (list :provider 'kimi-code :max-steps 'unlimited
                                     :messages (list (che-agent-test--user-message))))))
    (should (che-agent-run-state-done run))
    (should (eq 'error (che-agent-run-state-status run)))
    (should (eq 'working (che-agent-run-state-run-stage run)))
    (should (string-match-p "refus" (che-agent-run-state-reason run)))
    (should (> (length (car calls)) 1))
    (should (< (length (car calls)) 8))))

(ert-deftest che-agent-plugin-can-block-tool-calls ()
  "Test before-tool-call hooks can block execution."
  (let ((che-tool-forge--registry (make-hash-table :test 'eq))
        (exec-counter (list 0))
        (che-plugin-before-tool-call-functions
         (list (lambda (_run _call)
                 '(:block t :reason "blocked by plugin"))))
        (calls (list nil)))
    (che-agent-test--register-demo-tool exec-counter)
    (cl-letf (((symbol-function 'che-llm-request-async)
               (che-agent-test--stub-transport
                (list (list :content che-agent-test--tool-call-mdp)
                      '(:content "blocked noted"))
                calls)))
      (che-agent-start
       (list :provider 'kimi-code
             :messages (list (che-agent-test--user-message))))
      (should (= (car exec-counter) 0))
      (let ((tool (car (last (cadr (car calls))))))
        (should (eq (che-message-role tool) :tool))
        (should (string-match-p "blocked by plugin"
                                (che-message-content tool)))))))

(ert-deftest che-agent-scheduler-overlaps-reads-and-preserves-result-order ()
  "Test independent async reads overlap while results keep provider order."
  (let ((che-tool-forge--registry (make-hash-table :test 'eq))
        callbacks
        (transport-calls (list nil))
        run)
    (che-test-register-tool
     (make-che-forged-tool
      :id 'async-read
      :name "Async Read"
      :language 'elisp
      :parameters '((:name "key" :type "string" :required t))
      :effects '(read)
      :resource-function
      (lambda (call)
        (list (list :resource
                    (cdr (assoc "key" (plist-get call :arguments)))
                    :mode 'read)))
      :async-function
      (lambda (argv success _error)
        (push (cons (car argv) success) callbacks)
        #'ignore)
      :is-active t
      :usage-count 0))
    (cl-letf (((symbol-function 'che-llm-request-async)
               (che-agent-test--stub-transport
                (list
                 (list :content ""
                       :tool-calls
                       '((:id "read-1" :name "async-read"
                          :arguments (("key" . "one")))
                         (:id "read-2" :name "async-read"
                          :arguments (("key" . "two")))))
                 '(:content "done"))
                transport-calls)))
      (setq run
            (che-agent-start
             (list :provider 'kimi-code
                   :messages (list (che-agent-test--user-message)))))
      (should (= (length callbacks) 2))
      (funcall (cdr (assoc "two" callbacks)) "second")
      (should-not (che-agent-run-state-done run))
      (funcall (cdr (assoc "one" callbacks)) "first")
      (should (che-agent-run-state-done run))
      (should (equal (che-agent-run-state-tool-results run)
                     '("Progress call ID: read-1\nfirst"
                       "Progress call ID: read-2\nsecond"))))))

(ert-deftest che-agent-preparation-failure-continues-the-ordered-tool-batch ()
  "A malformed call is durable model feedback and does not strand later calls."
  (che-test-with-temp-dir
   (let ((che-tool-forge--registry (make-hash-table :test 'eq))
         (transport-calls (list nil))
         (executions 0)
         events
         run)
     (che-test-register-tool
      (make-che-forged-tool
       :id 'revision-tool :name "Revision Tool" :language 'elisp
       :parameters '((:name "revision" :type "string" :required nil))
       :prepare-function
       (lambda (tool call)
         (unless (cdr (assoc "revision" (plist-get call :arguments)))
           (error "mutation requires revision from inspect"))
         (list :tool tool :call call))
       :compiled-function
       (lambda (_revision) (cl-incf executions) "mutated")
       :effects '(write) :is-active t))
     (che-test-register-tool
      (make-che-forged-tool
       :id 'healthy-read :name "Healthy Read" :language 'elisp
       :compiled-function (lambda () (cl-incf executions) "observed")
       :effects '(read) :is-active t))
     (let ((session (che-session-create "Preparation boundary" 'kimi-code)))
       (unwind-protect
           (cl-letf (((symbol-function 'che-llm-request-async)
                  (che-agent-test--stub-transport
                   '((:content "" :tool-calls
                               ((:id "bad-1" :name "revision-tool"
                                 :arguments nil)
                                (:id "good-2" :name "healthy-read"
                                 :arguments nil)))
                     (:content "recovered after the tool feedback"))
                   transport-calls)))
         (setq run
               (che-agent-start
                (list :provider 'kimi-code :session session
                      :messages (list (che-agent-test--user-message))
                      :on-event (lambda (event) (push event events)))))
             (che-test-store-wait (lambda () (che-agent-run-state-done run))))
         (when run (che-agent-stop run 'native-fixture-end))
         (che-test-store-close (che-session-storage session)))
       (should (che-agent-run-state-done run))
       (should (equal (che-agent-run-state-content run)
                      "recovered after the tool feedback"))
       (should (= executions 1))
       (should (= (length (car transport-calls)) 2))
       (let* ((followup (cadr (car transport-calls)))
              (tool-messages
               (seq-filter (lambda (message)
                             (eq (che-message-role message) :tool))
                           followup)))
         (should (equal (mapcar (lambda (message)
                                  (plist-get (che-message-metadata message)
                                             :tool-call-id))
                                tool-messages)
                        '("bad-1" "good-2")))
         (should (string-match-p
                  "preparation failed"
                  (che-message-content (car tool-messages))))
         (let ((text (che-message-content (cadr tool-messages))))
           (should (string-match
                    "\\`Evidence ID: \\([^[:space:]]+\\)\nProgress call ID: good-2\nobserved\\'"
                    text))
           (should (che-work-plan-evidence-known-p
                    session nil (match-string 1 text))))
         (should-not (string-match-p
                      "Evidence ID:" (che-message-content (car tool-messages)))))
       (should
        (seq-some
         (lambda (event)
           (let ((tool-event (plist-get event :event)))
             (and (eq (plist-get event :type) 'tool-event)
                  (eq (plist-get tool-event :type) 'tool-error)
                  (eq (plist-get tool-event :error-type)
                    'tool-preparation-failed)
                  (equal (plist-get tool-event :call-id) "bad-1"))))
         events))
       (let ((wire-error
              (seq-find
               (lambda (record)
                 (and (equal (alist-get 'kind record) "tool-event")
                      (equal (alist-get
                              'error_type (alist-get 'payload record))
                             "tool-preparation-failed")))
               (che-session-wire-read-all (che-session-id session)))))
         (should wire-error))))))

(ert-deftest che-agent-preflight-failure-precedes-hooks-and-checkpoints ()
  "A rejected call performs no plugin or checkpoint side effect."
  (che-test-with-temp-dir
   (let ((che-tool-forge--registry (make-hash-table :test 'eq))
         (transport-calls (list nil))
         run)
     (che-test-register-tool
      (make-che-forged-tool
       :id 'invalid-before-effects :name "Invalid Before Effects"
       :language 'elisp
       :prepare-function (lambda (_tool _call) (error "invalid call"))
       :compiled-function #'ert-fail
       :effects '(write) :is-active t))
     (let ((session (che-session-create "Preflight ordering" 'kimi-code)))
       (cl-letf (((symbol-function 'che-llm-request-async)
                  (che-agent-test--stub-transport
                   '((:content "" :tool-calls
                               ((:id "invalid-1"
                                 :name "invalid-before-effects"
                                 :arguments nil)))
                     (:content "continued"))
                   transport-calls))
                 ((symbol-function 'che-agent--hook-until)
                  (lambda (&rest _args)
                    (ert-fail "preflight failure reached plugin hook")))
                 ((symbol-function 'che-checkpoint-before-tool)
                  (lambda (&rest _args)
                    (ert-fail "preflight failure reached checkpoint"))))
         (setq run
               (che-agent-start
                (list :provider 'kimi-code :session session
                      :messages (list (che-agent-test--user-message)))))
         (che-test-store-wait (lambda () (che-agent-run-state-done run)))))
     (should (che-agent-run-state-done run))
     (should (equal (che-agent-run-state-content run) "continued"))
     (should (= (length (car transport-calls)) 2)))))

(ert-deftest che-agent-scheduler-serializes-write-effects ()
  "Test async writes never overlap even when their targets differ."
  (let ((che-tool-forge--registry (make-hash-table :test 'eq))
        (che-approval-mode 'dangerous)
        callbacks
        (transport-calls (list nil)))
    (che-test-register-tool
     (make-che-forged-tool
      :id 'async-write
      :name "Async Write"
      :language 'elisp
      :parameters '((:name "key" :type "string" :required t))
      :effects '(write)
      :async-function
      (lambda (argv success _error)
        (setq callbacks
              (append callbacks (list (cons (car argv) success))))
        #'ignore)
      :is-active t
      :usage-count 0))
    (cl-letf (((symbol-function 'che-llm-request-async)
               (che-agent-test--stub-transport
                (list
                 (list :content ""
                       :tool-calls
                       '((:id "write-1" :name "async-write"
                          :arguments (("key" . "one")))
                         (:id "write-2" :name "async-write"
                          :arguments (("key" . "two")))))
                 '(:content "done"))
                transport-calls)))
      (che-agent-start
       (list :provider 'kimi-code
             :messages (list (che-agent-test--user-message))))
      (should (equal (mapcar #'car callbacks) '("one")))
      (funcall (cdr (car callbacks)) "first")
      (should (equal (mapcar #'car callbacks) '("one" "two")))
      (funcall (cdr (cadr callbacks)) "second"))))

(ert-deftest che-agent-pause-after-model-persists-before-parse ()
  "A completed request pauses durably before response parsing."
  (che-test-with-temp-dir
   (let ((che-attachment-directory
          (expand-file-name "attachments/" temp-dir))
         (session (che-session-create "Pause response" 'kimi-code "k3-256k"))
         callback
         run)
     (cl-letf (((symbol-function 'che-model-request-events)
                (lambda (_provider _messages receiver _options)
                  (setq callback receiver)
                  'model-handle)))
       (setq run
             (che-agent-start
              (list :provider 'kimi-code :model "k3-256k" :session session
                    :messages (list (che-agent-test--user-message)))))
       (che-test-store-wait (lambda () callback))
       (funcall callback
                (che-model-event-create
                 :type 'started :request-id "request-pause"
                 :provider 'kimi-code :model "k3-256k"))
       (let ((record (che-run-intervention-current
                      session (che-agent-run-state-run-id run))))
         (let ((handle (che-run-intervention-request
          session (che-agent-run-state-run-id run)
          (che-run-intervention-revision record) 'pause "pause-response")))
           (che-test-store-wait
            (lambda () (che-session-store-handle-done-p handle)))
           (should (che-session-store-handle-committed-p handle))))
       (funcall callback
                (che-model-event-create
                 :type 'completed
                 :payload
                 (list
                  :result
                  (list
                   :content "durable answer"
                   :reasoning "reasoning"
                   :raw-response "ZHVyYWJsZSBieXRlcw=="
                   :provider-parts
                   (list
                    (che-content-provider-text-part "durable answer")
                    (che-content-provider-artifact-part
                     (base64-encode-string "durable bytes" t)
                     "answer.bin" "application/octet-stream"))))))
       (che-test-store-wait
        (lambda ()
          (eq 'paused
              (che-run-intervention-state
               (che-run-intervention-current
                session (che-agent-run-state-run-id run))))))
       (let* ((run-id (che-agent-run-state-run-id run))
              (record (che-run-intervention-current session run-id))
              (response-ref (che-run-intervention-response-ref record))
              (loaded (che-session-load (che-session-id session)))
              (rebuilt
               (che-run-intervention-response-result loaded response-ref)))
         (should (eq 'paused (che-run-intervention-state record)))
         (should response-ref)
         (should-not (che-agent-run-state-done run))
         (should-not (che-agent-run-state-content run))
         (should (equal "durable answer" (plist-get rebuilt :content)))
         (should (equal '(text file)
                        (mapcar #'che-content-part-type
                                (plist-get rebuilt :content-parts))))
         (should (file-regular-p
                  (che-content-part-file
                   (nth 1 (plist-get rebuilt :content-parts)))))
         (should-not (plist-get rebuilt :raw-response))
         (let ((handle
               (che-run-intervention-request
                session run-id (che-run-intervention-revision record)
                'resume "resume-response")))
           (che-test-store-wait
            (lambda () (che-session-store-handle-done-p handle)))
           (should (che-session-store-handle-committed-p handle)))
         (should (che-agent-continue-intervention run))
         (che-test-store-wait (lambda () (che-agent-run-state-done run)))
         (should (che-agent-run-state-done run))
         (should (equal "durable answer"
                        (che-agent-run-state-content run)))
         (let ((assistant
                (seq-find
                 (lambda (message)
                   (eq :assistant (che-message-role message)))
                 (reverse (che-agent-run-state-messages run)))))
           (should (equal '(text file)
                          (mapcar #'che-content-part-type
                                  (che-message-content-parts assistant)))))
         (should-not (che-run-intervention-response-result
                      session response-ref))
         (setq record (che-run-intervention-current session run-id))
         (should (eq 'closed (che-run-intervention-state record)))
         (should (eq 'completed
                     (che-run-intervention-terminal-outcome record))))))))

(ert-deftest che-agent-records-final-request-budget-and-provider-usage ()
  "One model turn publishes the final request estimate, then exact usage."
  (che-test-with-temp-dir
   (let* ((che-session-directory temp-dir)
          (che-session-wire--sequences (make-hash-table :test 'equal))
          (che-session-wire--sizes (make-hash-table :test 'equal))
          (session (che-session-create "Agent budget" 'kimi-code "k3-256k"))
          (tools (list (list :name "budget-tool"
                             :description (make-string 400 ?d))))
          (tool-cost (che-context-budget-measure-tool-schemas tools))
          callback sent-messages run)
     (cl-letf (((symbol-function 'che-model-request-events)
                (lambda (_provider messages receiver _options)
                  (setq callback receiver
                        sent-messages messages)
                  'model-handle)))
       (setq run (che-agent-start
                  (list :provider 'kimi-code :model "k3-256k" :session session
                        :messages (list (che-agent-test--user-message))
                        :request-options (list :tools tools))))
       (che-test-store-wait (lambda () callback))
       (let ((estimated (che-context-budget-current-snapshot session)))
         (should estimated)
         (should (= (+ (che-context-total-tokens sent-messages) tool-cost)
                    (che-context-budget-snapshot-estimated-used estimated)))
         (should (eq 'estimated
                     (che-context-budget-snapshot-measurement estimated))))
       (funcall callback
                (che-model-event-create
                 :type 'completed
                 :payload '(:usage (:input-tokens 510 :output-tokens 30)
                            :result (:content "done"
                                     :usage (:input-tokens 510
                                             :output-tokens 30)))))
       (che-test-store-wait
        (lambda ()
          (when-let ((snapshot (che-context-budget-current-snapshot session)))
            (eq 'provider-reported
                (che-context-budget-snapshot-measurement snapshot)))))
       (let ((reported (che-context-budget-current-snapshot session)))
         (should (= 510
                    (che-context-budget-snapshot-provider-input reported)))
         (should (= 30
                    (che-context-budget-snapshot-provider-output reported)))
         (should (eq 'provider-reported
                     (che-context-budget-snapshot-measurement reported))))
       (che-test-store-wait (lambda () (che-agent-run-state-done run)))
       (should (eq 'completed (che-agent-run-state-status run)))))))

(ert-deftest che-agent-runtime-context-preserves-wire-history-prefix ()
  "Changing runtime state leaves the serialized growing history intact."
  (let* ((system (make-che-message :role :system :content "Standing contract"))
         (user (make-che-message :role :user :content (make-string 4096 ?u)))
         (assistant (make-che-message :role :assistant :content "Working"))
         (standing (make-che-message
                    :role :system :content "Project instructions"
                    :metadata '(:context-authority project)))
         (runtime-a (make-che-message
                     :role :system :content "Current step: 1"
                     :metadata '(:context-authority runtime)))
         (runtime-b (make-che-message
                     :role :system :content "Current step: 2"
                     :metadata '(:context-authority runtime)))
         (history (list system user))
         (first (che-agent--insert-context-messages
                 history (list runtime-a standing)))
         (second (che-agent--insert-context-messages
                  (append history (list assistant))
                  (list runtime-b standing)))
         (prefix (che-llm--format-messages (butlast first))))
    (should (equal (list system standing user runtime-a) first))
    (should (equal (list system standing user assistant runtime-b) second))
    (should (equal (json-encode prefix)
                   (json-encode
                    (seq-take (che-llm--format-messages second)
                              (length prefix)))))
    (should (equal (list system user) history))))

(ert-deftest che-agent-runtime-context-follows-complete-tool-exchange ()
  "Runtime projection neither splits tool exchanges nor changes their data."
  (let* ((call (make-che-message
                :role :assistant :content "" :tool-calls
                '((:id "call-1" :name "inspect" :arguments "{}"))))
         (result (make-che-message :role :tool :content "Evidence"
                                   :metadata '(:tool-call-id "call-1")))
         (facts (make-che-message :role :system :content "Runtime facts"
                                  :metadata '(:context-authority runtime)))
         (plan (make-che-message :role :system :content "Current Plan"
                                 :metadata '(:context-authority runtime)))
         (request (che-agent--insert-context-messages
                   (list call result) (list facts plan))))
    (should (equal (list call result facts plan) request))
    (should (equal '("assistant" "tool" "system" "system")
                   (mapcar (lambda (message) (alist-get 'role message))
                           (che-llm--format-messages request))))))

(ert-deftest che-agent-compacts-after-request-context-is-selected ()
  "Dynamic context and native schemas reduce the history budget together."
  (let ((calls (list nil))
        (tools (list (list :name "large-tool"
                           :description (make-string 760 ?d))))
        (che-context-reply-reserve-ratio 0.0)
        (che-context-compact-at-ratio 0.75))
    (cl-letf (((symbol-function 'che-context-window-for-model)
               (lambda (&rest _) 1000))
              ((symbol-function 'che-llm-request-async)
               (che-agent-test--stub-transport '((:content "done")) calls)))
      (che-agent-start
       (list :provider 'kimi-code
             :messages
             (list
              (make-che-message :role :user
                                 :content (make-string 1200 ?x))
              (make-che-message :role :assistant
                                 :content (make-string 1200 ?y))
              (make-che-message :role :user :content "latest request"))
             :context-fragments
             (list
              (che-context-fragment-create
               :id "large-context" :kind 'instruction :authority 'project
               :source-kind 'agents-file :source-id "rules"
               :scope 'directory :scope-id default-directory :priority 1
               :residency 'protected :budget-policy 'preserve
               :payload (make-string 800 ?r) :status 'active))
             :request-options (list :tools tools)))
      (let* ((sent (car (car calls)))
             (used (+ (che-context-total-tokens sent)
                      (che-context-budget-measure-tool-schemas tools))))
        (should (<= used 1000))
        (should (seq-some
                 (lambda (message)
                   (string-match-p "Earlier conversation summary"
                                   (or (che-message-content message) "")))
                 sent))))))

(ert-deftest che-agent-refuses-over-window-request-before-provider-dispatch ()
  "Non-compactable request overhead cannot reach the provider over budget."
  (let ((requests 0)
        (che-context-reply-reserve-ratio 0.0)
        (che-context-compact-at-ratio 0.75))
    (cl-letf (((symbol-function 'che-context-window-for-model)
               (lambda (&rest _) 128))
              ((symbol-function 'che-model-request-events)
               (lambda (&rest _arguments)
                 (cl-incf requests)))
              ((symbol-function 'che-llm-request-async)
               (lambda (&rest _arguments)
                 (cl-incf requests))))
      (let ((run
             (che-agent-start
              (list
               :provider 'kimi-code :model "k3-256k"
               :messages (list (che-agent-test--user-message))
               :request-options
               (list :tools
                     (list (list :name "oversized-tool"
                                 :description (make-string 2048 ?t))))
               :context-fragments
               (list
                (che-context-fragment-create
                 :id "protected-overhead" :kind 'instruction
                 :authority 'project :source-kind 'agents-file
                 :source-id "rules" :scope 'directory
                 :scope-id default-directory :priority 1
                 :residency 'protected :budget-policy 'preserve
                 :payload (make-string 1024 ?r) :status 'active))))))
        (should (eq 'error (che-agent-run-state-status run)))
        (should
         (string-match-p "exceeds the usable model window"
                         (che-agent-run-state-reason run)))))
    (should (zerop requests))))

(ert-deftest che-agent-control-api-pauses-and-resumes-exactly-once ()
  "Public controls are idempotent projections over one durable run record."
  (che-test-with-temp-dir
   (let ((session (che-session-create "Control API" 'kimi-code "k3-256k"))
         callback
         cancelled
         run)
     (cl-letf (((symbol-function 'che-model-request-events)
                (lambda (_provider _messages receiver _options)
                  (setq callback receiver)
                  (lambda () (setq cancelled t)))))
       (setq run
             (che-agent-start
              (list :provider 'kimi-code :model "k3-256k" :session session
                    :messages (list (che-agent-test--user-message)))))
       (che-test-store-wait (lambda () callback))
       (let* ((handle (che-agent-pause run))
              (run-id (che-agent-run-state-run-id run)))
         (should (che-session-store-handle-p handle))
         (should-not (che-agent-pause run))
         (che-test-store-wait
          (lambda () (che-session-store-handle-done-p handle)))
         (should (che-session-store-handle-committed-p handle))
         (let ((first (che-run-intervention-current session run-id)))
         (should (eq 'pause-pending
                     (che-run-intervention-state first)))
         (let ((revision (che-run-intervention-revision first)))
           (should-not (che-agent-pause run))
           (should (= revision
                      (che-run-intervention-revision
                       (che-run-intervention-current session run-id)))))))
       (should-not cancelled)
       (funcall callback
                (che-model-event-create
                 :type 'started :request-id "request-control"
                 :provider 'kimi-code :model "k3-256k"))
       (funcall callback
                (che-model-event-create
                 :type 'completed :payload '(:result (:content "done"))))
       (che-test-store-wait
        (lambda ()
          (eq 'paused
              (che-run-intervention-state
               (che-run-intervention-current
                session (che-agent-run-state-run-id run))))))
       (should (eq 'paused
                   (che-run-intervention-state
                    (che-run-intervention-current
                     session (che-agent-run-state-run-id run)))))
       (let ((handle (che-agent-resume run)))
         (should (che-session-store-handle-p handle))
         (should-not (che-agent-resume run))
         (che-test-store-wait (lambda () (che-agent-run-state-done run)))
         (should (che-session-store-handle-committed-p handle)))
       (should (equal "done" (che-agent-run-state-content run)))
       (should (eq 'completed (che-agent-run-state-status run)))
       (should (che-agent-run-state-done run))
       (should-not (che-agent-resume run))))))

(ert-deftest che-agent-force-stop-cancels-owned-work-without-late-effects ()
  "A force stop closes the run and ignores callbacks arriving afterward."
  (che-test-with-temp-dir
   (let ((che-tool-forge--registry (make-hash-table :test 'eq))
         (che-approval-mode 'dangerous)
         (session (che-session-create "Force stop" 'kimi-code "k3-256k"))
         (transport-calls (list nil))
         callbacks
         cancellations
         run)
     (che-test-register-tool
      (make-che-forged-tool
       :id 'stoppable-write :name "Stoppable Write" :language 'elisp
       :parameters '((:name "key" :type "string" :required t))
       :effects '(write)
       :async-function
       (lambda (argv success _error)
         (setq callbacks (append callbacks (list (cons (car argv) success))))
         (lambda () (setq cancellations (1+ (or cancellations 0)))))
       :is-active t))
     (cl-letf (((symbol-function 'che-llm-request-async)
                (che-agent-test--stub-transport
                 (list
                  '(:content "" :tool-calls
                             ((:id "stop-1" :name "stoppable-write"
                                   :arguments (("key" . "one")))
                              (:id "stop-2" :name "stoppable-write"
                                   :arguments (("key" . "two")))))
                  '(:content "must not run"))
                 transport-calls)))
       (setq run
             (che-agent-start
              (list :provider 'kimi-code :model "k3-256k" :session session
                    :messages (list (che-agent-test--user-message)))))
       (che-test-store-wait (lambda () callbacks))
       (should (equal '("one") (mapcar #'car callbacks)))
       (should (che-agent-stop run 'user-force-stop))
       (che-test-store-wait (lambda () (che-agent-run-state-done run)))
       (should (= 1 cancellations))
       (should (che-agent-run-state-done run))
       (should (eq 'stopped (che-agent-run-state-status run)))
       (should (= 1 (length (car transport-calls))))
       (let* ((record (che-run-intervention-current
                       session (che-agent-run-state-run-id run)))
              (batch (che-run-intervention-tool-batch record)))
         (should (eq 'stopped (che-run-intervention-state record)))
         (should (equal '("cancelled" "cancelled")
                        (mapcar (lambda (call) (alist-get 'status call))
                                (append (alist-get 'calls batch) nil)))))
       (funcall (cdr (car callbacks)) "late success")
       (should (= 1 (length (car transport-calls))))
       (should-not (che-agent-run-state-tool-results run))))))

(ert-deftest che-agent-force-stop-cancels-an-in-flight-model-request ()
  "Force stop invokes the event transport cancellation handle exactly once."
  (che-test-with-temp-dir
   (let ((session (che-session-create "Stop model" 'kimi-code "k3-256k"))
         receiver
         (cancel-count 0)
         run)
     (cl-letf (((symbol-function 'che-model-request-events)
                (lambda (_provider _messages callback _options)
                  (setq receiver callback)
                  (lambda () (cl-incf cancel-count)))))
       (setq run
             (che-agent-start
              (list :provider 'kimi-code :model "k3-256k" :session session
                    :messages (list (che-agent-test--user-message)))))
       (che-test-store-wait (lambda () (functionp (che-agent-run-state-handle run))))
       (should (che-agent-stop run 'user-force-stop))
       (che-test-store-wait (lambda () (che-agent-run-state-done run)))
       (should (= 1 cancel-count))
       (should (eq 'stopped (che-agent-run-state-status run)))
       (funcall receiver
                (che-model-event-create
                 :type 'completed :payload '(:result (:content "late"))))
       (should (eq 'stopped (che-agent-run-state-status run)))
       (should-not (che-agent-run-state-content run))))))

(ert-deftest che-agent-force-stop-preserves-model-cancellation-failure ()
  "A structured transport cancellation failure remains reconciliation work."
  (che-test-with-temp-dir
   (let ((session (che-session-create "Stop model failure" 'kimi-code "k3-256k"))
         run)
     (cl-letf (((symbol-function 'che-model-request-events)
                (lambda (_provider _messages _callback _options)
                  (lambda ()
                    '(:status failed :reason "transport owns request")))))
       (setq run
             (che-agent-start
              (list :provider 'kimi-code :model "k3-256k" :session session
                    :messages (list (che-agent-test--user-message)))))
       (che-test-store-wait (lambda () (functionp (che-agent-run-state-handle run))))
       (should (che-agent-stop run 'user-force-stop))
       (che-test-store-wait (lambda () (che-agent-run-state-done run)))
       (should (member "model-request"
                       (plist-get (che-agent-run-state-reason run)
                                  :uncancelled-operation-ids)))
       (should
        (eq 'effect-reconciliation-required
            (che-run-intervention-restart-classification
             (che-run-intervention-current
              session (che-agent-run-state-run-id run)))))))))

(ert-deftest che-agent-force-stop-preserves-failed-cancellation-as-unresolved ()
  "A failed tool cancellation remains explicit instead of becoming success."
  (che-test-with-temp-dir
   (let ((che-tool-forge--registry (make-hash-table :test 'eq))
         (che-approval-mode 'dangerous)
         (session (che-session-create "Partial stop" 'kimi-code "k3-256k"))
         (transport-calls (list nil))
         tool-started
         run)
     (che-test-register-tool
      (make-che-forged-tool
       :id 'uncancellable-write :name "Uncancellable Write" :language 'elisp
       :parameters '((:name "key" :type "string" :required t))
       :effects '(write)
       :async-function
       (lambda (_argv _success _error)
         (setq tool-started t)
         (lambda () (error "cancel refused")))
       :is-active t))
     (cl-letf (((symbol-function 'che-llm-request-async)
                (che-agent-test--stub-transport
                 (list
                  '(:content "" :tool-calls
                             ((:id "unresolved-1" :name "uncancellable-write"
                                   :arguments (("key" . "one")))
                              (:id "pending-2" :name "uncancellable-write"
                                   :arguments (("key" . "two")))))
                  '(:content "must not run"))
                 transport-calls)))
       (setq run
             (che-agent-start
              (list :provider 'kimi-code :model "k3-256k" :session session
                    :messages (list (che-agent-test--user-message)))))
       (che-test-store-wait (lambda () tool-started))
       (should (che-agent-stop run 'user-force-stop))
       (che-test-store-wait (lambda () (che-agent-run-state-done run)))
       (let* ((record (che-run-intervention-current
                       session (che-agent-run-state-run-id run)))
              (calls (append
                      (alist-get 'calls
                                 (che-run-intervention-tool-batch record))
                      nil)))
         (should (eq 'effect-reconciliation-required
                     (che-run-intervention-restart-classification record)))
         (should (equal '("running" "cancelled")
                        (mapcar (lambda (call) (alist-get 'status call)) calls)))
         (should (member "unresolved-1"
                         (plist-get (che-agent-run-state-reason run)
                                    :uncancelled-operation-ids))))
       (should (= 1 (length (car transport-calls))))))))

(ert-deftest che-agent-pause-after-parse-defers-tool-effects ()
  "A pause requested during parsing prevents tools until resume."
  (che-test-with-temp-dir
   (let ((che-tool-forge--registry (make-hash-table :test 'eq))
         (session (che-session-create "Pause parse" 'kimi-code "k3-256k"))
         (transport-calls (list nil))
         (executions (list 0))
         pause-requested
         run)
     (che-agent-test--register-demo-tool executions)
     (let ((original (symbol-function 'che-agent--collect-tool-calls)))
       (cl-letf (((symbol-function 'che-agent--collect-tool-calls)
                  (lambda (result content)
                    (let ((calls (funcall original result content)))
                      (unless pause-requested
                        (setq pause-requested t)
                        (let* ((seen-run run)
                               (record
                                (che-run-intervention-current
                                 session
                                 (che-agent-run-state-run-id seen-run))))
                          (che-run-intervention-request
                           session (che-agent-run-state-run-id seen-run)
                           (che-run-intervention-revision record)
                           'pause "pause-after-parse")))
                      calls)))
                 ((symbol-function 'che-llm-request-async)
                  (che-agent-test--stub-transport
                   (list
                    '(:content "" :tool-calls
			       ((:id "parsed-call" :name "demo-tool"
				     :arguments (("input" . "later")))))
                    '(:content "done"))
                   transport-calls)))
         ;; The parser callback runs synchronously, so expose the constructed
         ;; run through the event that precedes transport dispatch.
         (setq run
               (che-agent-start
                (list :provider 'kimi-code :model "k3-256k" :session session
                      :messages (list (che-agent-test--user-message))
                      :on-event
                      (lambda (event)
                        (setq run (plist-get event :run))))))
         (che-test-store-wait
          (lambda ()
            (when-let ((record (che-run-intervention-current
                                session (che-agent-run-state-run-id run))))
              (eq 'paused (che-run-intervention-state record)))))
         (cl-letf (((symbol-function 'che-llm-request-async)
                    (che-agent-test--stub-transport
                     '((:content "done")) transport-calls)))
           (let* ((run-id (che-agent-run-state-run-id run))
                  (record (che-run-intervention-current session run-id)))
	     (should (eq 'paused (che-run-intervention-state record)))
	     (should (= 0 (car executions)))
	     (che-agent-test--settle-storage (che-run-intervention-request
                                              session run-id (che-run-intervention-revision record)
                                              'resume "resume-after-parse"))
	     (should (che-agent-continue-intervention run))
             (che-test-store-wait (lambda () (che-agent-run-state-done run)))
	     (should (= 1 (car executions)))
	     (should (che-agent-run-state-done run))
	     (should (eq 'completed (che-agent-run-state-status run))))))))))

(ert-deftest che-agent-pause-between-tool-waves-does-not-start-next-call ()
  "Pause drains an active write and freezes the next serialized write."
  (che-test-with-temp-dir
   (let ((che-tool-forge--registry (make-hash-table :test 'eq))
         (che-approval-mode 'dangerous)
         (session (che-session-create "Pause tools" 'kimi-code "k3-256k"))
         (transport-calls (list nil))
         callbacks
         run)
     (che-test-register-tool
      (make-che-forged-tool
       :id 'pause-write :name "Pause Write" :language 'elisp
       :parameters '((:name "key" :type "string" :required t))
       :effects '(write)
       :async-function
       (lambda (argv success _error)
         (setq callbacks
               (append callbacks (list (cons (car argv) success))))
         #'ignore)
       :is-active t))
     (cl-letf (((symbol-function 'che-llm-request-async)
                (che-agent-test--stub-transport
                 (list
                  '(:content "" :tool-calls
			     ((:id "pause-write-1" :name "pause-write"
				   :arguments (("key" . "one")))
			      (:id "pause-write-2" :name "pause-write"
				   :arguments (("key" . "two")))))
                  '(:content "done"))
                 transport-calls)))
       (setq run
             (che-agent-start
              (list :provider 'kimi-code :model "k3-256k" :session session
                    :messages (list (che-agent-test--user-message)))))
       (che-test-store-wait (lambda () callbacks))
       (should (equal (mapcar #'car callbacks) '("one")))
       (cl-letf (((symbol-function 'che-llm-request-async)
                  (che-agent-test--stub-transport
                   '((:content "done")) transport-calls)))
         (let* ((run-id (che-agent-run-state-run-id run))
                (record (che-run-intervention-current session run-id))
                (batch (che-run-intervention-current-tool-batch session run-id)))
	   (should batch)
	   (should
            (equal '("running" "planned")
		   (mapcar (lambda (call) (alist-get 'status call))
			   (append (alist-get 'calls batch) nil))))
	   (che-agent-test--settle-storage (che-run-intervention-request
                                            session run-id (che-run-intervention-revision record)
                                            'pause "pause-tool-wave"))
	   (funcall (cdr (car callbacks)) "first")
           (che-test-store-wait
            (lambda ()
              (when-let ((record (che-run-intervention-current
                                  session (che-agent-run-state-run-id run))))
                (eq 'paused (che-run-intervention-state record)))))

	   (setq record (che-run-intervention-current session run-id))
	   (should (eq 'paused (che-run-intervention-state record)))
	   (should (equal (mapcar #'car callbacks) '("one")))
	   (setq batch (che-run-intervention-current-tool-batch session run-id))
	   (should
            (equal '("succeeded" "planned")
		   (mapcar (lambda (call) (alist-get 'status call))
			   (append (alist-get 'calls batch) nil))))
	   (che-agent-test--settle-storage (che-run-intervention-request
                                            session run-id (che-run-intervention-revision record)
                                            'resume "resume-tool-wave"))
	   (should (che-agent-continue-intervention run))
           (che-test-store-wait (lambda () (= 2 (length callbacks))))
	   (should (equal (mapcar #'car callbacks) '("one" "two")))
	   (setq batch (che-run-intervention-current-tool-batch session run-id))
	   (should
            (equal '("succeeded" "running")
		   (mapcar (lambda (call) (alist-get 'status call))
			   (append (alist-get 'calls batch) nil))))
	   (funcall (cdr (cadr callbacks)) "second")
           (che-test-store-wait (lambda () (che-agent-run-state-done run)))
	   (should (che-agent-run-state-done run))
	   (should (eq 'completed (che-agent-run-state-status run)))
	   (should
            (equal
             (mapcar
              (lambda (result)
                (should (string-match "\\`Evidence ID: \\([^[:space:]]+\\)\n" result))
                (let ((id (match-string 1 result))
                      (body (substring result (match-end 0))))
		  (should (che-work-plan-evidence-known-p session nil id))
		  body))
              (che-agent-run-state-tool-results run))
             '("Progress call ID: pause-write-1\nfirst"
               "Progress call ID: pause-write-2\nsecond")))
	   (setq batch (che-run-intervention-current-tool-batch session run-id))
	   (should (equal "completed" (alist-get 'state batch)))
	   (should (equal (che-agent-run-state-tool-results run)
			  (mapcar (lambda (call) (alist-get 'result call))
				  (append (alist-get 'calls batch) nil))))))))))

(ert-deftest che-agent-hold-before-next-request-preserves-incorporation-queue ()
  "Hold waits at dispatch and leaves queued incorporation untouched."
  (che-test-with-temp-dir
   (let ((che-tool-forge--registry (make-hash-table :test 'eq))
         (session (che-session-create "Hold next request" 'kimi-code "k3-256k"))
         (transport-calls (list nil))
         tool-success
         run)
     (che-test-register-tool
      (make-che-forged-tool
       :id 'hold-read :name "Hold Read" :language 'elisp
       :effects '(read)
       :async-function
       (lambda (_argv success _error)
         (setq tool-success success)
         #'ignore)
       :is-active t))
     (cl-letf (((symbol-function 'che-llm-request-async)
                (che-agent-test--stub-transport
                 (list
                  '(:content "" :tool-calls
                             ((:id "hold-read-1" :name "hold-read" :arguments nil)))
                  '(:content "continued"))
                 transport-calls)))
       (setq run
             (che-agent-start
              (list :provider 'kimi-code :model "k3-256k" :session session
                    :messages (list (che-agent-test--user-message)))))
       (che-test-store-wait (lambda () tool-success))
       (che-agent-incorporate
        run
        (make-che-message :id "incorporate-hold" :role :user
                          :content "new direction" :timestamp (current-time)))
       (che-test-store-wait
        (lambda ()
          (= 1 (length
                (append
                 (che-run-intervention-execution-context-get
                  (che-run-intervention-execution-context
                   (che-run-intervention-current
                    session (che-agent-run-state-run-id run)))
                  'incorporationQueue)
                 nil)))))
       (let* ((run-id (che-agent-run-state-run-id run))
              (record (che-run-intervention-current session run-id)))
         (che-agent-test--settle-storage (che-run-intervention-request
                                          session run-id (che-run-intervention-revision record)
                                          'hold "hold-before-request"))
         (funcall tool-success "observed")
         (che-test-store-wait
          (lambda ()
            (eq 'held (che-run-intervention-state
                       (che-run-intervention-current session run-id)))))

         (setq record (che-run-intervention-current session run-id))
         (should (eq 'held (che-run-intervention-state record)))
         (should (= 1 (length (che-agent-run-state-incorporation-queue run))))
         (should
          (= 1
             (length
              (append
               (che-run-intervention-execution-context-get
                (che-run-intervention-execution-context record)
                'incorporationQueue)
               nil))))
         (should (= 1 (length (car transport-calls))))
         (che-agent-test--settle-storage (che-run-intervention-request
                                          session run-id (che-run-intervention-revision record)
                                          'resume "resume-held-request"))
         (should (che-agent-continue-intervention run))
         (che-test-store-wait (lambda () (che-agent-run-state-done run)))
         (should (che-agent-run-state-done run))
         (should-not (che-agent-run-state-incorporation-queue run))
         (should (= 2 (length (car transport-calls)))))))))

(ert-deftest che-agent-incorporate-while-held-persists-and-resumes-once ()
  "Incorporation persists its queue and resumes one held continuation."
  (che-test-with-temp-dir
   (let ((che-tool-forge--registry (make-hash-table :test 'eq))
         (session (che-session-create "Incorporate from hold" 'kimi-code "k3-256k"))
         (transport-calls (list nil))
         tool-success
         run)
     (che-test-register-tool
      (make-che-forged-tool
       :id 'incorporate-hold-read :name "Incorporate Hold Read" :language 'elisp
       :effects '(read)
       :async-function
       (lambda (_argv success _error)
         (setq tool-success success)
         #'ignore)
       :is-active t))
     (cl-letf (((symbol-function 'che-llm-request-async)
                (che-agent-test--stub-transport
                 (list
                  '(:content "" :tool-calls
                             ((:id "incorporate-hold-read-1" :name "incorporate-hold-read"
                                   :arguments nil)))
                  '(:content "continued after incorporation"))
                 transport-calls)))
       (setq run
             (che-agent-start
              (list :provider 'kimi-code :model "k3-256k" :session session
                    :messages (list (che-agent-test--user-message)))))
       (che-test-store-wait (lambda () tool-success))
       (let* ((run-id (che-agent-run-state-run-id run))
              (record (che-run-intervention-current session run-id)))
         (che-agent-test--settle-storage (che-run-intervention-request
                                          session run-id (che-run-intervention-revision record)
                                          'hold "incorporate-hold-before-request"))
         (funcall tool-success "observed")
         (che-test-store-wait
          (lambda ()
            (eq 'held (che-run-intervention-state
                       (che-run-intervention-current session run-id)))))

         (setq record (che-run-intervention-current session run-id))
         (should (eq 'held (che-run-intervention-state record)))
         (should (= 1 (length (car transport-calls))))
         (che-agent-incorporate
          run
          (make-che-message :id "incorporate-from-hold" :role :user
                            :content "new direction"
                            :timestamp (current-time)))
         (che-test-store-wait (lambda () (che-agent-run-state-done run)))
         (should (che-agent-run-state-done run))
         (should-not (che-agent-run-state-incorporation-queue run))
         (should (= 2 (length (car transport-calls))))
         (should
          (seq-some
           (lambda (message)
             (and (eq :user (che-message-role message))
                  (string-match-p "new direction"
                                  (che-message-content message))))
           (cadr (car transport-calls)))))))))

(ert-deftest che-agent-restart-reattaches-in-flight-model-request ()
  "Restart resumes the same task and run by dispatching its open turn once."
  (che-test-with-temp-dir
   (let* ((session (che-session-create "Restart model" 'kimi-code "k3-256k"))
          (user-message (che-agent-test--user-message))
         receivers
         run)
     (che-session-add-message session user-message)
     (cl-letf (((symbol-function 'che-model-request-events)
                (lambda (_provider _messages receiver _options)
                  (setq receivers (append receivers (list receiver)))
                  (format "model-handle-%d" (length receivers)))))
       (setq run
             (che-agent-start
              (list :provider 'kimi-code :model "k3-256k" :session session
                    :messages (list user-message)
                    :track-task t)))
       (che-test-store-wait (lambda () (= 1 (length receivers))))
       (let ((run-id (che-agent-run-state-run-id run))
             (task-id (che-agent-run-state-task-id run)))
         (should (= 1 (length receivers)))
         (let* ((record (che-run-intervention-current session run-id))
                (sequence
                 (che-run-intervention-execution-context-get
                  (che-run-intervention-execution-context record)
                  'messageSequence)))
           (should (equal "user-1"
                          (che-run-intervention-execution-context-get
                           (aref sequence 0) 'ref))))
         (che-run-intervention-unregister-runtime session run-id run)
         (che-agent-test--reload-durable-tasks)
         (should (eq 'needs-attention
                     (che-task-status (che-task-get task-id))))
         (let* ((che-run-intervention-runtime-instance-id
                 "runtime-restart-model")
                (loaded (che-agent-test--load-settled-session (che-session-id session)))
                (record (che-run-intervention-current loaded run-id))
                (attached (che-agent-attach
                           (list :session loaded :run-id run-id))))
           (should (eq 'paused (che-run-intervention-state record)))
           (should (eq 'dispatch-model
                       (che-run-intervention-continuation-action record)))
           (should (equal task-id (che-agent-run-state-task-id attached)))
           (should (eq 'running
                       (che-task-status (che-task-get task-id))))
           (should-not (eq run attached))
           (should (eq attached
                       (che-run-intervention-runtime-run loaded run-id)))
           (che-agent-resume attached)
           (che-test-store-wait (lambda () (= 2 (length receivers))))
           (should (= 2 (length receivers)))
           (funcall
            (cadr receivers)
            (che-model-event-create
             :type 'completed :payload '(:result (:content "resumed"))))
           (che-test-store-wait (lambda () (che-agent-run-state-done attached)))
           (should (che-agent-run-state-done attached))
           (should (equal "resumed" (che-agent-run-state-content attached)))
           (should-not
            (che-run-intervention-runtime-run loaded run-id))))))))

(ert-deftest che-agent-durable-message-sequence-is-bounded-by-runtime-delta ()
  "A long session is retained by identity instead of copied into run state."
  (che-test-with-temp-dir
   (let* ((session (che-session-create "Bounded run state" 'kimi-code "k3-256k"))
          (messages
           (cl-loop for index below 200
                    collect
                    (make-che-message
                     :id (format "message-%d" index)
                     :role (if (zerop (% index 2)) :user :assistant)
                     :content (make-string 2048 (+ ?a (% index 20)))
                     :timestamp (current-time))))
          (run
           (che-agent--run-create
            :provider 'kimi-code :model "k3-256k" :session session
            :messages messages :run-id "bounded-run" :transport 'stream)))
     (setf (che-session-messages session) messages)
     (let* ((sequence (che-agent--durable-message-sequence run))
            (encoded (json-encode sequence)))
       (should (= 200 (length sequence)))
       (should
        (seq-every-p
         (lambda (entry)
           (stringp
            (che-run-intervention-execution-context-get entry 'ref)))
         (append sequence nil)))
       (should (< (string-bytes encoded) 10000))
       (let ((restored
              (che-agent--run-create
               :provider 'kimi-code :model "k3-256k" :session session
               :run-id "bounded-run" :transport 'stream)))
         (should
          (equal (mapcar #'che-message-id messages)
                 (mapcar #'che-message-id
                         (che-agent--restore-message-sequence
                          restored sequence)))))))))

(ert-deftest che-agent-tool-history-window-keeps-transcript-and-restart-context ()
  "Long tool payloads cannot grow the convenience snapshot without bound."
  (che-test-with-temp-dir
   (let* ((session (che-session-create "Recent tools" 'kimi-code "k3-256k"))
          (message (che-agent-test--user-message)) run)
     (che-session-add-message session message)
     (cl-letf (((symbol-function 'che-model-request-events)
                (lambda (&rest _) "no-model")))
       (setq run (che-agent-start
                  (list :provider 'kimi-code :model "k3-256k" :session session
                        :messages (list message))))
       (che-test-store-wait (lambda () (equal (che-agent-run-state-handle run) "no-model"))))
     (unwind-protect
         (progn
           (dotimes (i 20)
             (let* ((call (list :id (format "call-%d" i) :name "lookup"
                                :arguments `(("query" . ,(make-string 1024 ?q)))))
                    (result (concat (format "result-%d " i) (make-string 4000 ?r)))
                    (assistant (make-che-message :id (format "assistant-%d" i)
                                                 :role :assistant :content ""
                                                 :tool-calls (list call)))
                    (tool (che-agent--make-tool-message run call result)))
               (dolist (m (list assistant tool))
                 (che-agent-test--settle-storage (che-session-append-messages-async session (list m)))
                 (setf (che-agent-run-state-messages run)
                       (append (che-agent-run-state-messages run) (list m))))
               (che-agent--remember-tool-history run (list call) (list result))))
           (should (= 8 (length (che-agent-run-state-tool-calls run))))
           (should (equal "call-12" (plist-get (car (che-agent-run-state-tool-calls run)) :id)))
           (should (= 41 (length (che-agent-run-state-messages run))))
           (should (= 41 (length (che-session-messages session))))
           (let* ((context (che-agent--execution-context run))
                  (restored (che-agent--run-create
                             :session session :provider 'kimi-code :model "k3-256k"
                             :run-id (che-agent-run-state-run-id run) :transport 'stream)))
             (should (< (string-bytes
                         (json-encode
                          (list (cons 'calls (che-run-intervention-execution-context-get context 'toolCalls))
                                (cons 'results (che-run-intervention-execution-context-get context 'toolResults)))))
                        45000))
             (che-test-store-wait
              (lambda () (zerop (che-session-store-pending (che-session-storage session)))))
             (che-agent--restore-execution-context restored context)
             (should (equal (che-agent-run-state-tool-calls restored)
                            (che-agent-run-state-tool-calls run)))
             (should (equal (che-agent-run-state-tool-results restored)
                            (che-agent-run-state-tool-results run)))
             (should (= 41 (length (che-agent-run-state-messages restored))))))
       (che-agent-cancel run)))))

(ert-deftest che-agent-context-tool-call-codec-retains-empty-object-and-rejects-invalid-id ()
  "Context string keys belong to its codec rather than Session interned keys."
  (let ((call (che-run-intervention--json-value
               `((id . "call-empty") (name . "lookup")
                 (arguments . ,(make-hash-table :test 'equal))))))
    (should (equal (che-agent--restore-context-tool-call call)
                   '(:id "call-empty" :name "lookup" :arguments nil)))
    (should-error
     (che-agent--restore-context-tool-call
      '(("id") ("name" . "lookup") ("arguments"))))))

(ert-deftest che-agent-context-refresh-identical-state-skips-journal-publication ()
  "An exact validated duplicate is inert; stale and tampered input still refuse."
  (che-test-with-temp-dir
   (let* ((session (che-session-create "Context duplicate" 'kimi-code "k3-256k"))
          (message (che-agent-test--user-message)) run)
     (che-session-add-message session message)
     (cl-letf (((symbol-function 'che-model-request-events)
                (lambda (&rest _args) "model-handle")))
       (setq run (che-agent-start
                  (list :provider 'kimi-code :model "k3-256k" :session session
                        :messages (list message) :track-task t)))
       (che-test-store-wait
        (lambda () (equal "model-handle" (che-agent-run-state-handle run)))))
     (unwind-protect
         (let* ((run-id (che-agent-run-state-run-id run))
                (record (che-run-intervention-current session run-id))
                (revision (che-run-intervention-revision record))
                (context (che-run-intervention--deep-copy
                          (che-run-intervention-execution-context record)))
                (file (che-session--file-name (che-session-id session)))
                (bytes (file-attribute-size (file-attributes file)))
                (file-digest (lambda ()
                               (with-temp-buffer
                                 (insert-file-contents-literally file)
                                 (secure-hash 'sha256 (current-buffer)))))
                (digest-before (funcall file-digest))
                (before (che-run-intervention-to-alist record))
                (observed 0)
                (duplicate (che-run-intervention-set-execution-context
                            session run-id revision context
                            :committed-continuation (lambda (_record) (cl-incf observed)))))
           ;; Native schemas include empty JSON objects. Their detached hash
           ;; tables compare unequal with `equal', despite identical content.
           (should-not (equal context
                              (che-run-intervention-execution-context record)))
           (should-not duplicate)
           (should (= 1 observed))
           (should (equal (json-encode before)
                          (json-encode (che-run-intervention-to-alist
                                        (che-run-intervention-current session run-id)))))
           (should (= bytes (file-attribute-size (file-attributes file))))
           (should (equal digest-before (funcall file-digest)))
           (should-error
            (che-run-intervention-set-execution-context
             session run-id (1- revision) context)
            :type 'che-run-intervention-stale-revision)
           (let ((tampered (che-run-intervention--deep-copy context)))
             (setcdr (assoc "toolResults" tampered) ["changed without sealing"])
             (should-error
              (che-run-intervention-set-execution-context
               session run-id revision tampered)
              :type 'che-run-intervention-invalid))
           (should (= bytes (file-attribute-size (file-attributes file))))
           (should (equal digest-before (funcall file-digest)))
           (setq duplicate (che-run-intervention-current session run-id))
           (setf (che-run-intervention-next-action duplicate) 'mutated-copy)
           (should (equal (json-encode before)
                          (json-encode (che-run-intervention-to-alist
                                        (che-run-intervention-current session run-id)))))
           (setcdr (assoc "toolResults" context)
                   (vector (che-agent-test--retain-reference run "real new result")))
           (setq context (che-run-intervention-seal-execution-context context))
           (let* ((handle (che-run-intervention-set-execution-context
                           session run-id revision context))
                  (pending-observed 0)
                  (successor (che-run-intervention-set-execution-context
                              session run-id (1+ revision) context
                              :committed-continuation
                              (lambda (_record) (cl-incf pending-observed)))))
             (should (che-session-store-handle-p successor))
             (should (zerop pending-observed))
             (che-model-storage-test--settle handle)
             (che-model-storage-test--settle successor)
             (should (= 1 pending-observed))
             (let ((updated (che-run-intervention-current session run-id)))
             (should (= (+ 2 revision) (che-run-intervention-revision updated)))
             (should (> (file-attribute-size (file-attributes file)) bytes))
             (let ((reloaded (che-session-load (che-session-id session))))
               (should (equal (json-encode context)
                              (json-encode (che-run-intervention-execution-context
                                            (che-run-intervention-current reloaded run-id)))))))))
       (che-agent-stop run)))))

(ert-deftest che-agent-context-refresh-preserves-isolation-and-rejection ()
  "Refresh detaches new payloads and preserves durable state on refusal."
  (che-test-with-temp-dir
   (let* ((session (che-session-create "Refresh isolation" 'kimi-code "k3-256k"))
          (message (che-agent-test--user-message)) run)
     (che-session-add-message session message)
     (cl-letf (((symbol-function 'che-model-request-events)
                (lambda (&rest _args) "model-handle")))
       (setq run (che-agent-start
                  (list :provider 'kimi-code :model "k3-256k" :session session
                        :messages (list message) :track-task t)))
       (che-test-store-wait
        (lambda () (equal "model-handle" (che-agent-run-state-handle run)))))
     (unwind-protect
         (let* ((run-id (che-agent-run-state-run-id run))
                (previous (che-run-intervention-current session run-id))
                (old-context (che-run-intervention-execution-context previous))
                (old-copy (che-run-intervention--deep-copy old-context))
                (input (che-run-intervention--deep-copy old-context))
                (reference (che-agent-test--retain-reference run "fresh result")))
           (setcdr (assoc "toolResults" input) (vector reference))
           (setq input (che-run-intervention-seal-execution-context input))
           (let* ((revision (che-run-intervention-revision previous))
                  (updated
                   (progn
                     (che-agent-test--settle-storage
                      (che-run-intervention-set-execution-context
                       session run-id revision input))
                     (che-run-intervention-current session run-id))))
             (should (= (1+ revision) (che-run-intervention-revision updated)))
             (should (equal (json-encode old-copy) (json-encode old-context)))
             ;; Neither a caller's input nor the returned payload owns storage.
             (aset (cdr (assoc "toolResults" input)) 0 "caller mutation")
             (aset (cdr (assoc "toolResults"
                               (che-run-intervention-execution-context updated)))
                   0 "return mutation")
             (let* ((stored (che-run-intervention-current session run-id))
                    (context (che-run-intervention-execution-context stored))
                    (bad (che-run-intervention--deep-copy context)))
               (should (equal (vector reference)
                              (cdr (assoc "toolResults" context))))
               (should-error
                (che-run-intervention-set-execution-context
                 session run-id revision context)
                :type 'che-run-intervention-stale-revision)
               (setcdr (assoc "step" bad) (1+ (cdr (assoc "step" bad))))
               (should-error
                (che-run-intervention-set-execution-context
                 session run-id (che-run-intervention-revision stored) bad)
                :type 'che-run-intervention-invalid)
               (let ((loaded (che-session-load (che-session-id session))))
                 (should (equal
                          (json-encode
                           (che-run-intervention--json-value
                            (che-run-intervention-to-alist stored)))
                          (json-encode
                           (che-run-intervention--json-value
                            (che-run-intervention-to-alist
                             (che-run-intervention-current loaded run-id))))))))))
       (che-run-intervention-unregister-runtime
        session (che-agent-run-state-run-id run) run)))))

(ert-deftest che-agent-execution-context-normalizes-once-per-operation ()
  "Sealing and verification copy once while retaining restart integrity."
  (che-test-with-temp-dir
   (let* ((session (che-session-create "Context integrity" 'kimi-code "k3-256k"))
          (message (che-agent-test--user-message)) run context)
     (che-session-add-message session message)
     (cl-letf (((symbol-function 'che-model-request-events)
                (lambda (&rest _args) "model-handle")))
       (setq run (che-agent-start
                  (list :provider 'kimi-code :model "k3-256k" :session session
                        :messages (list message) :track-task t)))
       (che-test-store-wait
        (lambda () (equal "model-handle" (che-agent-run-state-handle run)))))
     (unwind-protect
         (let* ((run-id (che-agent-run-state-run-id run))
                (record (che-run-intervention-current session run-id))
                (task-id (che-run-intervention-task-id record))
                (session-id (che-session-id session))
                (original (symbol-function 'che-run-intervention--json-value))
                (depth 0) (copies 0) (entry-copies 0) entry)
           (setq context (che-run-intervention-execution-context record)
                 entry (elt (che-run-intervention--get context 'messageSequence) 0))
           (cl-letf (((symbol-function 'che-run-intervention--json-value)
                      (lambda (value)
                        (when (and (listp value) (= (length value) 1)
                                   (equal (che-run-intervention--get value 'ref)
                                          (che-run-intervention--get entry 'ref)))
                          (cl-incf entry-copies))
                        (when (and (zerop depth)
                                   (equal run-id
                                          (che-run-intervention--get value 'runId)))
                          (cl-incf copies))
                        (cl-incf depth)
                        (unwind-protect (funcall original value)
                          (cl-decf depth)))))
             (let ((sealed (che-run-intervention-seal-execution-context context)))
               (should (= copies 1))
               (should (= entry-copies 1))
               (should (equal (json-encode sealed) (json-encode context)))
               (should (che-run-intervention-execution-context-valid-p
                        sealed session-id run-id task-id))
               (should (= copies 2))
               (should (= entry-copies 2))
               (should (che-run-intervention-execution-context-valid-p
                        (che-session--decoded-json-value
                         (json-parse-string (json-encode sealed)
                                            :object-type 'hash-table :array-type 'array
                                            :null-object nil :false-object :json-false))
                        session-id run-id task-id))
               (should (= entry-copies 3))
               ;; A correctly sealed digest cannot authorize an unknown entry key.
               (let ((invalid (che-run-intervention--deep-copy context)))
                 (setcdr (assoc "messageSequence" invalid)
                         (vector (list (cons "unknown" "message-1"))))
                 (should-not
                  (che-run-intervention-execution-context-valid-p
                   (che-run-intervention-seal-execution-context invalid)
                   session-id run-id task-id)))
               (setcdr (assoc "step" sealed) (1+ (cdr (assoc "step" sealed))))
               (should-not (che-run-intervention-execution-context-valid-p
                            sealed session-id run-id task-id))
               (should (che-run-intervention-execution-context-valid-p
                        context session-id run-id task-id)))))
       (che-run-intervention-unregister-runtime
        session (che-agent-run-state-run-id run) run)))))

(ert-deftest che-agent-intervention-clone-copies-payloads-once-and-validates ()
  "Typed clones detach both payloads and still reject invalid state or digests."
  (che-test-with-temp-dir
   (let* ((session (che-session-create "Clone integrity" 'kimi-code "k3-256k"))
          (message (che-agent-test--user-message))
          (call '(:id "clone-call" :name "files_read"
                  :arguments (("path" . "README.md"))))
          run)
     (che-session-add-message session message)
     (cl-letf (((symbol-function 'che-model-request-events)
                (lambda (&rest _args) "model-handle")))
       (setq run (che-agent-start
                  (list :provider 'kimi-code :model "k3-256k" :session session
                        :messages (list message) :track-task t)))
       (che-test-store-wait
        (lambda () (equal "model-handle" (che-agent-run-state-handle run)))))
     (unwind-protect
         (let* ((run-id (che-agent-run-state-run-id run))
                (response-ref
                 (che-agent-test--persist-response
                  session run-id 1 "clone-response" "clone-request"
                  'kimi-code "k3-256k"
                  (list :content "" :finish-reason "tool_calls"
                        :tool-calls (list call))))
                record context batch copy
                (original (symbol-function 'che-run-intervention--deep-copy))
                (context-copies 0) (batch-copies 0))
           (che-agent-test--settle-storage (che-run-intervention-plan-tool-batch
            session run-id "clone-batch" response-ref 1
            (list (list :call call :idempotency 'read-only))))
           (setq record (che-run-intervention-current session run-id)
                 context (che-run-intervention-execution-context record)
                 batch (che-run-intervention-tool-batch record))
           (cl-letf (((symbol-function 'che-run-intervention--deep-copy)
                      (lambda (value)
                        (when (equal value context) (cl-incf context-copies))
                        (when (equal value batch) (cl-incf batch-copies))
                        (funcall original value))))
             (setq copy (che-run-intervention--clone record)))
           (should (= context-copies 1))
           (should (= batch-copies 1))
           (should (equal (json-encode (che-run-intervention-to-alist record))
                          (json-encode (che-run-intervention-to-alist copy))))
           (should-not (eq record copy))
           (should-not (eq context (che-run-intervention-execution-context copy)))
           (should-not (eq batch (che-run-intervention-tool-batch copy)))
           (let* ((copied-context (che-run-intervention-execution-context copy))
                  (copied-sequence (che-run-intervention--get copied-context
                                                            'messageSequence))
                  (source-sequence (che-run-intervention--get context
                                                            'messageSequence)))
             (should-not (eq copied-sequence source-sequence))
             (setcdr (assoc "ref" (elt copied-sequence 0)) "changed-reference")
             (should-not (equal copied-sequence source-sequence))
             (should-error (che-run-intervention--clone copy)
                           :type 'che-run-intervention-invalid))
           (setq copy (che-run-intervention--clone record))
           (let* ((copied-batch (che-run-intervention-tool-batch copy))
                  (copied-calls (che-run-intervention--get copied-batch 'calls))
                  (source-calls (che-run-intervention--get batch 'calls)))
             (should-not (eq copied-calls source-calls))
             (setcdr (assq 'argumentsDigest (elt copied-calls 0))
                     (make-string 64 ?0))
             (should-not (equal copied-calls source-calls))
             (should-error (che-run-intervention--clone copy)
                           :type 'che-run-intervention-invalid))
           (should (che-run-intervention-validate record))
           (setq copy (che-run-intervention--clone record))
           (setf (che-run-intervention-state copy) 'invalid-state)
           (should-error (che-run-intervention--clone copy)
                         :type 'che-run-intervention-invalid))
       (che-run-intervention-unregister-runtime
        session (che-agent-run-state-run-id run) run)))))

(ert-deftest che-agent-refuses-full-message-execution-context ()
  "A full-message run snapshot cannot become a second state shape."
  (che-test-with-temp-dir
   (let* ((session (che-session-create "Invalid run state" 'kimi-code "k3-256k"))
          (message (che-agent-test--user-message))
          run
          record
          context
          invalid-context
          stored)
     (che-session-add-message session message)
     (cl-letf (((symbol-function 'che-model-request-events)
                (lambda (&rest _args) "model-handle")))
       (setq run
             (che-agent-start
              (list :provider 'kimi-code :model "k3-256k" :session session
                    :messages (list message) :track-task t)))
       (che-test-store-wait
        (lambda () (equal "model-handle" (che-agent-run-state-handle run)))))
     (setq record
           (che-run-intervention-current
            session (che-agent-run-state-run-id run))
           context (che-run-intervention-execution-context record)
           invalid-context
           (che-run-intervention-seal-execution-context
            (append
             (cl-remove-if
              (lambda (entry)
                (member (car entry) '("messageSequence" "digest")))
              context)
             (list
              (cons "messages"
                    (vector (che-agent--durable-message message))))))
           stored (che-run-intervention-to-alist record))
     (setcdr (assq 'executionContext stored) invalid-context)
     (should-error (che-run-intervention-from-alist stored)
                   :type 'che-run-intervention-invalid)
     (che-session-metadata-set session 'runInterventions (vector stored))
     (should-error (che-run-intervention-list session)
                   :type 'che-run-intervention-invalid)
     (che-run-intervention-unregister-runtime
      session (che-agent-run-state-run-id run) run))))

(ert-deftest che-agent-restart-parses-persisted-response-without-request ()
  "A response persisted before parsing resumes without another model call."
  (che-test-with-temp-dir
   (let ((session (che-session-create "Restart response" 'kimi-code "k3-256k"))
         receiver
         (request-count 0)
         run)
     (cl-letf (((symbol-function 'che-model-request-events)
                (lambda (_provider _messages callback _options)
                  (cl-incf request-count)
                  (setq receiver callback)
                  'model-handle)))
       (setq run
             (che-agent-start
              (list :provider 'kimi-code :model "k3-256k" :session session
                    :messages (list (che-agent-test--user-message))
                    :track-task t)))
       (che-test-store-wait (lambda () receiver))
       (let* ((run-id (che-agent-run-state-run-id run))
              (task-id (che-agent-run-state-task-id run))
              (record (che-run-intervention-current session run-id)))
         (che-agent-test--settle-storage (che-run-intervention-request
          session run-id (che-run-intervention-revision record)
          'pause "pause-before-parse"))
         (funcall receiver
                  (che-model-event-create
                   :type 'completed
                   :payload '(:result (:content "persisted answer"))))
         (che-test-store-wait
          (lambda () (eq 'paused (che-run-intervention-state
                                  (che-run-intervention-current session run-id)))))
         (should (= 1 request-count))
         (che-run-intervention-unregister-runtime session run-id run)
         (che-agent-test--reload-durable-tasks)
         (should (eq 'needs-attention
                     (che-task-status (che-task-get task-id))))
         (let* ((che-run-intervention-runtime-instance-id
                 "runtime-restart-response")
                (loaded (che-agent-test--load-settled-session (che-session-id session)))
                (attached (che-agent-attach
                           (list :session loaded :run-id run-id))))
           (should (equal task-id (che-agent-run-state-task-id attached)))
           (che-agent-resume attached)
           (should (= 1 request-count))
           (che-test-store-wait (lambda () (che-agent-run-state-done attached)))
           (should (che-agent-run-state-done attached))
           (should (equal "persisted answer"
                          (che-agent-run-state-content attached)))
           (should (eq 'closed
                       (che-run-intervention-state
                       (che-run-intervention-current loaded run-id))))))))))

(ert-deftest che-agent-restart-attach-failure-restores-recoverable-task ()
  "A failed runtime attachment cannot leave its durable Task running."
  (che-test-with-temp-dir
   (let ((session (che-session-create "Restart attach failure" 'kimi-code "k3-256k"))
         (request-count 0)
         run)
     (cl-letf (((symbol-function 'che-model-request-events)
                (lambda (_provider _messages _receiver _options)
                  (cl-incf request-count)
                  'model-handle)))
       (setq run
             (che-agent-start
              (list :provider 'kimi-code :model "k3-256k" :session session
                    :messages (list (che-agent-test--user-message))
                    :track-task t)))
     (che-test-store-wait (lambda () (= 1 request-count)))
     (let ((run-id (che-agent-run-state-run-id run))
           (task-id (che-agent-run-state-task-id run)))
       (che-run-intervention-unregister-runtime session run-id run)
       (che-agent-test--reload-durable-tasks)
       (let* ((che-run-intervention-runtime-instance-id
               "runtime-restart-attach-failure")
              (loaded (che-agent-test--load-settled-session (che-session-id session))))
         (cl-letf (((symbol-function 'che-run-intervention-attach-runtime)
                    (lambda (&rest _args) (error "attach unavailable"))))
           (should-error
            (che-agent-attach (list :session loaded :run-id run-id))))
         (let ((task (che-task-get task-id)))
           (should (eq 'needs-attention (che-task-status task)))
           (should (equal "attach unavailable" (che-task-error task))))
         (should (= 1 request-count))
         (should-not
          (che-run-intervention-runtime-run loaded run-id))))))))

(ert-deftest che-agent-restart-refuses-exact-model-profile-drift ()
  "Restart refuses changed exact-model facts before another request or effect."
  (che-test-with-temp-dir
   (let ((che-model-capabilities--registry
          (copy-tree che-model-capabilities--registry))
         (session (che-session-create "Restart model drift" 'kimi-code "k3-256k"))
         (request-count 0)
         run)
     (cl-letf (((symbol-function 'che-model-request-events)
                (lambda (_provider _messages _receiver _options)
                  (cl-incf request-count)
                  'model-handle)))
       (setq run
             (che-agent-start
              (list :provider 'kimi-code :model "k3-256k" :session session
                    :messages (list (che-agent-test--user-message))
                    :track-task t)))
     (che-test-store-wait (lambda () (= 1 request-count)))
     (let ((run-id (che-agent-run-state-run-id run))
           (task-id (che-agent-run-state-task-id run)))
       (che-run-intervention-unregister-runtime session run-id run)
       (che-agent-test--reload-durable-tasks)
       (che-model-capabilities-register
        'kimi-code "k3-256k" '(:max-output-tokens 123) 'user 1 nil)
       (let* ((che-run-intervention-runtime-instance-id
               "runtime-restart-model-drift")
              (loaded (che-agent-test--load-settled-session (che-session-id session))))
         (should-error
          (che-agent-attach (list :session loaded :run-id run-id))
          :type 'error)
         (should (= 1 request-count))
         (should-not
          (che-run-intervention-runtime-run loaded run-id))
         (let ((task (che-task-get task-id)))
           (should (eq 'needs-attention (che-task-status task)))
           (should
            (string-match-p
             "Exact model profile changed"
             (or (che-task-error task) ""))))))))))

(ert-deftest che-agent-restart-tool-batch-runs-only-planned-remainder ()
  "A completed tool effect is retained and never replayed after restart."
  (che-test-with-temp-dir
   (let ((che-tool-forge--registry (make-hash-table :test 'eq))
         (che-approval-mode 'dangerous)
         (che-attachment-directory (expand-file-name "attachments/" temp-dir))
         (session (che-session-create "Restart tools" 'kimi-code "k3-256k"))
         (transport-calls (list nil))
         callbacks
         run)
     (che-test-register-tool
      (make-che-forged-tool
       :id 'restart-write :name "Restart Write" :language 'elisp
       :parameters '((:name "key" :type "string" :required t))
       :effects '(write)
       :async-function
       (lambda (argv success _error)
         (setq callbacks (append callbacks (list (cons (car argv) success))))
         #'ignore)
       :is-active t))
     (cl-letf (((symbol-function 'che-llm-request-async)
                (che-agent-test--stub-transport
                 (list
                  '(:content "" :tool-calls
                    ((:id "restart-1" :name "restart-write"
                      :arguments (("key" . "one")))
                     (:id "restart-2" :name "restart-write"
                      :arguments (("key" . "two")))))
                  '(:content "done"))
                 transport-calls)))
       (setq run
             (che-agent-start
              (list :provider 'kimi-code :model "k3-256k" :session session
                    :messages (list (che-agent-test--user-message))
                    :track-task t)))
     (che-test-store-wait (lambda () callbacks))
     (let* ((run-id (che-agent-run-state-run-id run))
            (record (che-run-intervention-current session run-id)))
       (should (equal '("one") (mapcar #'car callbacks)))
       (che-agent-test--settle-storage (che-run-intervention-request
        session run-id (che-run-intervention-revision record)
        'pause "pause-restart-tools"))
       (let ((artifact
              (che-content-attach-artifact
               "first bytes" "first.txt" "text/plain"
               (che-content-artifact-provenance-create
                'tool (che-session-id session) run-id "restart-1"))))
         (funcall
          (cdar callbacks)
          (che-content-tool-output-create
           :text "first" :parts (list artifact))))
       (che-test-store-wait
        (lambda () (eq 'paused (che-run-intervention-state
                                (che-run-intervention-current session run-id)))))
       (should (equal '("one") (mapcar #'car callbacks)))
       (che-run-intervention-unregister-runtime session run-id run)
       (let ((task-id (che-agent-run-state-task-id run)))
         (che-agent-test--reload-durable-tasks)
         (should (eq 'needs-attention
                     (che-task-status (che-task-get task-id)))))
       (let* ((che-run-intervention-runtime-instance-id
               "runtime-restart-tools")
              (loaded (che-agent-test--load-settled-session (che-session-id session)))
              (attached (che-agent-attach
                         (list :session loaded :run-id run-id))))
         (should (che-agent-run-state-connection-profile attached))
         (should
          (equal
           (che-run-capability--json-stable
            (che-connection-profile-public-facts
             (che-agent-run-state-connection-profile attached)))
           (alist-get
            'connectionProfile
            (che-run-capability-snapshot-facts
             (che-agent-run-state-capability-snapshot attached)))))
         (should
          (equal
           (che-run-capability-model-profile
            (che-agent-run-state-provider attached)
            (che-agent-run-state-model attached)
            (che-agent--options-for-turn attached))
           (alist-get
            'modelProfile
            (che-run-capability-snapshot-facts
             (che-agent-run-state-capability-snapshot attached)))))
         (che-agent-resume attached)
         (che-test-store-wait (lambda () (= 2 (length callbacks))))
         (should (equal '("one" "two") (mapcar #'car callbacks)))
         (funcall (cdr (cadr callbacks)) "second")
         (che-test-store-wait (lambda () (che-agent-run-state-done attached)))
           (should (che-agent-run-state-done attached))
         (let ((results (che-agent-run-state-tool-results attached)))
           (should (= 2 (length results)))
           (should (string-suffix-p "\nfirst" (nth 0 results)))
           (should (string-suffix-p "\nsecond" (nth 1 results))))
         (let* ((tool-message
                 (seq-find
                  (lambda (message)
                    (and (eq :tool (che-message-role message))
                         (equal "restart-1"
                                (plist-get (che-message-metadata message)
                                           :tool-call-id))))
                  (che-agent-run-state-messages attached))))
           (should tool-message)
           (should
            (equal '(text file)
                   (mapcar #'che-content-part-type
                           (che-message-parts tool-message)))))
         (should (eq 'completed (che-agent-run-state-status attached)))
         (should (= 2 (length (car transport-calls))))))))))

(ert-deftest che-agent-pre-tool-policy-blocks-execution-and-returns-a-result ()
  "A runtime refusal is fed back to the model without invoking the tool."
  (let ((che-tool-forge--registry (make-hash-table :test 'eq))
        (che-event-blocking-types '(pre-tool))
        (che-event-blocker-functions
         (list (lambda (event)
                 (when (eq (che-event-type event) 'pre-tool)
                   '(:decision block :reason "test policy refused")))))
        (exec-counter (list 0))
        (calls (list nil))
        run)
    (che-agent-test--register-demo-tool exec-counter)
    (cl-letf (((symbol-function 'che-llm-request-async)
               (che-agent-test--stub-transport
                (list (list :content che-agent-test--tool-call-mdp)
                      '(:content "used another route"))
                calls)))
      (setq run
            (che-agent-start
             (list :provider 'kimi-code
                   :messages (list (che-agent-test--user-message))))))
    (should (= 0 (car exec-counter)))
    (should (equal '("test policy refused")
                   (che-agent-run-state-tool-results run)))
    (should (equal "used another route"
                   (che-agent-run-state-content run)))))

(ert-deftest che-agent-policy-modification-recomputes-resource-conflicts ()
  "A modified call is scheduled by its new resources, not stale ones."
  (let ((che-tool-forge--registry (make-hash-table :test 'eq))
        (che-event-blocking-types '(pre-tool))
        (che-event-blocker-functions
         (list
          (lambda (event)
            (let ((call (che-event-subject event)))
              (when (equal (plist-get call :id) "read-1")
                (list :decision 'modify
                      :subject
                      (plist-put (copy-tree call) :arguments
                                 '(("key" . "shared")))))))))
        callbacks
        (transport-calls (list nil)))
    (che-test-register-tool
     (make-che-forged-tool
      :id 'async-read :name "Async Read" :language 'elisp
      :parameters '((:name "key" :type "string" :required t))
      :effects '(read)
      :resource-function
      (lambda (call)
        (list (list :resource
                    (cdr (assoc "key" (plist-get call :arguments)))
                    :mode 'write)))
      :async-function
      (lambda (argv success _error)
        (setq callbacks (append callbacks (list (cons (car argv) success))))
        #'ignore)
      :is-active t :usage-count 0))
    (cl-letf (((symbol-function 'che-llm-request-async)
               (che-agent-test--stub-transport
                (list
                 (list :content ""
                       :tool-calls
                       '((:id "read-1" :name "async-read"
                          :arguments (("key" . "one")))
                         (:id "read-2" :name "async-read"
                          :arguments (("key" . "shared")))))
                 '(:content "done"))
                transport-calls)))
      (che-agent-start
       (list :provider 'kimi-code
             :messages (list (che-agent-test--user-message)))))
    (should (equal (mapcar #'car callbacks) '("shared")))
    (funcall (cdr (car callbacks)) "first")
    (should (equal (mapcar #'car callbacks) '("shared" "shared")))
    (funcall (cdr (cadr callbacks)) "second")))

(ert-deftest che-agent-cancellation-propagates-to-async-tools ()
  "Test cancelling a run invokes every active async tool handle."
  (let ((che-tool-forge--registry (make-hash-table :test 'eq))
        (cancel-count 0)
        (transport-calls (list nil))
        run)
    (che-test-register-tool
     (make-che-forged-tool
      :id 'cancellable-read
      :name "Cancellable Read"
      :language 'elisp
      :parameters '((:name "key" :type "string" :required t))
      :effects '(read)
      :resource-function
      (lambda (call)
        (list (list :resource
                    (cdr (assoc "key" (plist-get call :arguments)))
                    :mode 'read)))
      :async-function
      (lambda (_argv _success _error)
        (lambda () (cl-incf cancel-count)))
      :is-active t
      :usage-count 0))
    (cl-letf (((symbol-function 'che-llm-request-async)
               (che-agent-test--stub-transport
                (list
                 (list :content ""
                       :tool-calls
                       '((:id "cancel-1" :name "cancellable-read"
                          :arguments (("key" . "one")))
                         (:id "cancel-2" :name "cancellable-read"
                          :arguments (("key" . "two"))))))
                transport-calls)))
      (setq run
            (che-agent-start
             (list :provider 'kimi-code
                   :messages (list (che-agent-test--user-message)))))
      (should (che-agent-cancel run))
      (should (= cancel-count 2))
      (should (eq (che-agent-run-state-status run) 'cancelled)))))

;; ------------------------------------------------------------------
;; Step budget reaching the request
;; ------------------------------------------------------------------

(defun che-agent-test--capturing-transport (responses calls options)
  "Like `che-agent-test--stub-transport' but also record request options.
RESPONSES are served in order, CALLS collects messages in its car and
OPTIONS collects the options plist of every request in its car."
  (let ((remaining responses))
    (lambda (_model messages success _error request-options)
      (setcar calls (append (car calls) (list messages)))
      (setcar options (append (car options) (list request-options)))
      (let ((next (pop remaining)))
        (when (functionp next)
          (setq next (funcall next)))
        (when next
          (funcall success next)))
      'stub-handle)))

(defun che-agent-test--budget-notes (messages)
  "Return the budget reminders present in MESSAGES."
  (cl-remove-if-not
   (lambda (message)
     (string-match-p "\\[step budget\\]" (or (che-message-content message) "")))
   messages))

(ert-deftest che-agent-says-nothing-about-a-budget-with-room-to-spare ()
  "No reminder is spent on a step that has plenty of budget left."
  (let ((calls (list nil))
        (che-agent-budget-disclosure 'nearing))
    (cl-letf (((symbol-function 'che-llm-request-async)
               (che-agent-test--stub-transport
                '((:content "done" :raw-request "r" :raw-response "s"))
                calls)))
      (che-agent-start
       (list :provider 'kimi-code
             :messages (list (che-agent-test--user-message))
             :max-steps 300
             :on-event #'ignore))
      (should-not (che-agent-test--budget-notes (car (car calls)))))))

(ert-deftest che-agent-appends-the-wrap-up-instruction-on-the-final-step ()
  "The last allowed step is told to answer, and told it at the end.

Placing it last is deliberate: a short instruction buried mid-context is
the one the model skips."
  (let ((calls (list nil)))
    (cl-letf (((symbol-function 'che-llm-request-async)
               (che-agent-test--stub-transport
                '((:content "done" :raw-request "r" :raw-response "s"))
                calls)))
      (che-agent-start
       (list :provider 'kimi-code
             :messages (list (che-agent-test--user-message))
             :max-steps 1
             :on-event #'ignore))
      (let* ((request (car (car calls)))
             (notes (che-agent-test--budget-notes request)))
        (should (equal (length notes) 1))
        (should (string-match-p "Final step (1 of 1)"
                                (che-message-content (car notes))))
        (should (eq (car (last request)) (car notes)))))))

(ert-deftest che-agent-withdraws-tools-on-the-final-step ()
  "Tools are not advertised on the step that has to produce an answer.

Asking a model to stop calling tools is far less reliable than giving it
nothing to call."
  (let ((calls (list nil))
        (options (list nil)))
    (cl-letf (((symbol-function 'che-llm-request-async)
               (che-agent-test--capturing-transport
                '((:content "done" :raw-request "r" :raw-response "s"))
                calls options))
              ((symbol-function 'che-tool-caller-provider-tools)
               (lambda () '((:name "demo")))))
      (che-agent-start
       (list :provider 'kimi-code
             :messages (list (che-agent-test--user-message))
             :max-steps 1
             :on-event #'ignore))
      (should-not (plist-get (car (car options)) :tools)))))

(ert-deftest che-agent-advertises-tools-while-budget-remains ()
  "A step with budget left still gets its tools."
  (let ((calls (list nil))
        (options (list nil)))
    (cl-letf (((symbol-function 'che-llm-request-async)
               (che-agent-test--capturing-transport
                '((:content "done" :raw-request "r" :raw-response "s"))
                calls options))
              ((symbol-function 'che-tool-caller-provider-tools)
               (lambda () '((:name "demo")))))
      (che-agent-start
       (list :provider 'kimi-code
             :messages (list (che-agent-test--user-message))
             :max-steps 10
             :on-event #'ignore))
      (should (plist-get (car (car options)) :tools)))))

(ert-deftest che-agent-refreshes-the-text-tool-contract-every-turn ()
  "The textual menu follows the same execution Session as native tools."
  (let* ((che-tool-forge--registry (make-hash-table :test 'eq))
         (execution
          (make-che-session
           :id "dynamic-tool-menu"
           :tool-config
           '(:enabled-tools
             (programming_plan_create programming_plan_transition)
             :advertised-tools (programming_plan_transition))))
         (message
          (make-che-message
           :id "system-tools" :role :system :content "stale create prompt"
           :timestamp (current-time)
           :metadata '(:tool-system-prompt-base "Base contract")))
         (run (che-agent--run-create
               :provider 'kimi-code :execution-session execution
               :max-steps 20 :messages (list message))))
    (dolist (id '(programming_plan_create programming_plan_transition))
      (che-test-register-tool
       (make-che-forged-tool
        :id id :name (symbol-name id) :language 'elisp
        :compiled-function #'ignore :is-active t)))
    (let* ((refreshed
            (che-agent--refresh-tool-system-messages run (list message)))
           (content (che-message-content (car refreshed))))
      (should (string-match-p "A durable plan already exists" content))
      (should (string-match-p
               "Do not call `programming_plan_create` again" content))
      (should (string-match-p "programming_plan_transition" content))
      (should (string-match-p "Run Stage starts as `working`" content))
      (should (string-match-p "run_stage_set" content))
      (should (string-match-p "progress_report" content))
      (should (string-match-p "repeat allowance" content))
      (should-not (string-match-p "Before the first gated action" content))
      (should (equal (che-message-content message) "stale create prompt")))))

(ert-deftest che-agent-receipt-calibration-budgets-history-and-schema-once ()
  "Request projection scales history and supplied schema cost, without leakage."
  (che-test-with-temp-dir
   (let* ((che-session-auto-save nil)
         (session (che-session-create "Request calibration" 'kimi "model"))
         (message (make-che-message :id "user" :role :user :content "abcd"))
         (run (che-agent--run-create :provider 'kimi :model "model"
                                    :progress-state (che-agent-progress-state-create)
                                    :session session :messages (list message)))
         (bundle (che-context-bundle-create :fragments nil)))
    (che-session-metadata-set
     session 'contextBudgetCalibration
     '((provider . "kimi") (model . "model") (scale . 2.0)
       (requestScale . 1.0) (requestEstimate . 100)))
    (cl-letf (((symbol-function 'che-agent--context-selection) (lambda (_) bundle))
              ((symbol-function 'che-context-window-for-model) (lambda (&rest _) 100000))
              ((symbol-function 'che-agent--work-plan-budget-reminder) (lambda (_) nil))
              ((symbol-function 'che-agent-progress-state-reminder) (lambda (_) nil))
              ((symbol-function 'che-agent-progress-review-reminder) (lambda (_) nil))
              ((symbol-function 'che-agent-budget-reminder) (lambda (&rest _) nil))
              ((symbol-function 'che-context-budget-reminder) (lambda (_) nil)))
      (che-agent--request-messages run 100)
      (che-test-store-wait
       (lambda () (che-context-budget-current-snapshot session)))
      (let ((snapshot (che-context-budget-current-snapshot session)))
        (should (= 206 (che-context-budget-snapshot-estimated-used snapshot)))
        (should (= 2.0 (alist-get 'requestScale
                                 (che-session-metadata-get
                                  session 'contextBudgetCalibration)))))
      (should (= 1 (che-context-count-tokens "abcd")))))))

(ert-deftest che-agent-open-plan-is-a-bounded-completion-barrier ()
  "A prose answer schedules plan settlement instead of reporting success."
  (che-test-with-temp-dir
   (let* ((che-session-directory temp-dir)
          (session (che-session-create "Plan barrier" 'kimi-code))
          (run (che-agent--run-create
                :provider 'kimi-code :session session :execution-session session
                :messages (list (che-agent-test--user-message))
                :step 2 :max-steps 6))
          continued events)
     (che-test-plan-mutate #'che-work-plan-create
      session "Finish the task"
      '(((id . "verify") (title . "Verify the change")
         (acceptance . "Focused test passes"))))
     (setf (che-agent-run-state-on-event run)
           (lambda (event) (push event events)))
     (cl-letf (((symbol-function 'che-agent--turn)
                (lambda (seen) (setq continued seen))))
       (che-agent--finish-or-finalize-work-plan run))
     (should (eq continued run))
     (should-not (che-agent-run-state-done run))
     (should (= 1 (che-agent-run-state-work-plan-finalization-attempts run)))
     (let ((message (car (last (che-agent-run-state-messages run)))))
       (should (plist-get (che-message-metadata message)
                          :work-plan-finalization))
       (should (string-match-p "Plan .* revision 1 is still active"
                               (che-message-content message)))
       (should (string-match-p "Do not create another plan"
                               (che-message-content message))))
     (should (seq-some
              (lambda (event)
                (and (eq (plist-get event :type) 'work-plan-finalization)
                     (eq (plist-get event :action) 'retry)))
              events)))))

(ert-deftest che-agent-open-plan-stops-when-no-tool-turn-remains ()
  "The final no-tools step cannot pretend an active plan was completed."
  (che-test-with-temp-dir
   (let* ((che-session-directory temp-dir)
          (session (che-session-create "Plan budget" 'kimi-code))
          (run (che-agent--run-create
                :provider 'kimi-code :session session :execution-session session
                :messages (list (che-agent-test--user-message))
                :step 4 :max-steps 5)))
     (che-test-plan-mutate #'che-work-plan-create
      session "Finish the task"
      '(((id . "verify") (title . "Verify")
         (acceptance . "Test passes"))))
     (che-agent-test--open-terminal-fixture run)
     (che-agent--finish-or-finalize-work-plan run)
     (che-test-store-wait (lambda () (che-agent-run-state-done run)))
     (should (che-agent-run-state-done run))
     (should (eq (che-agent-run-state-status run) 'stopped))
     (should (eq (che-agent-run-state-reason run) 'active-plan-unclosed)))))

(ert-deftest che-agent-blocked-plan-stops-with-its-real-reason ()
  "A blocked plan is a truthful stop, not a completed Agent run."
  (che-test-with-temp-dir
   (let* ((che-session-directory temp-dir)
          (session (che-session-create "Blocked plan" 'kimi-code))
          (run (che-agent--run-create
                :provider 'kimi-code :session session :execution-session session
                :messages (list (che-agent-test--user-message))
                :step 2 :max-steps 8))
          plan)
     (setq plan
           (che-test-plan-mutate #'che-work-plan-create
            session "Finish the task"
            '(((id . "verify") (title . "Verify")
               (acceptance . "Test passes")))))
     (setq plan
           (che-test-plan-mutate #'che-work-plan-transition-item
            session (che-work-plan-id plan) (che-work-plan-revision plan)
            "verify" 'in-progress))
     (che-test-plan-mutate #'che-work-plan-transition-item
      session (che-work-plan-id plan) (che-work-plan-revision plan)
      "verify" 'blocked :blocker-reason "Dependency unavailable")
     (che-agent-test--open-terminal-fixture run)
     (che-agent--finish-or-finalize-work-plan run)
     (che-test-store-wait (lambda () (che-agent-run-state-done run)))
     (should (eq (che-agent-run-state-status run) 'stopped))
     (should (eq (che-agent-run-state-reason run) 'work-plan-blocked)))))

(ert-deftest che-agent-terminal-plan-permits-normal-completion ()
  "A completed plan no longer holds the Agent completion barrier open."
  (che-test-with-temp-dir
   (let* ((che-session-directory temp-dir)
          (session (che-session-create "Completed plan" 'kimi-code))
          (run (che-agent--run-create
                :provider 'kimi-code :session session :execution-session session
                :messages (list (che-agent-test--user-message))
                :step 2 :max-steps 8))
          (che-work-plan-evidence-resolver-functions
           (list (lambda (candidate task-id evidence-id)
                   (and (eq candidate session)
                        (null task-id)
                        (equal evidence-id "test:passed")))))
          plan)
     (setq plan
           (che-test-plan-mutate #'che-work-plan-create
            session "Finish the task"
            '(((id . "verify") (title . "Verify")
               (acceptance . "Test passes")))))
     (setq plan
           (che-test-plan-mutate #'che-work-plan-transition-item
            session (che-work-plan-id plan) (che-work-plan-revision plan)
            "verify" 'in-progress))
     (che-test-plan-mutate #'che-work-plan-transition-item
      session (che-work-plan-id plan) (che-work-plan-revision plan)
      "verify" 'completed :evidence '("test:passed"))
     (che-agent-test--open-terminal-fixture run)
     (che-agent--finish-or-finalize-work-plan run)
     (che-test-store-wait (lambda () (che-agent-run-state-done run)))
     (should (che-agent-run-state-done run))
     (should (eq (che-agent-run-state-status run) 'completed))
     (should-not (che-agent-run-state-reason run)))))

(ert-deftest che-agent-refreshes-execution-session-from-durable-state ()
  "Transient policy Sessions cannot overwrite canonical durable state."
  (let* ((session (make-che-session :id "canonical"))
         (execution (copy-che-session session))
         (run (che-agent--run-create
               :session session :execution-session execution)))
    (che-session-metadata-set execution 'staleOnly "discarded")
    (che-session-metadata-set session 'activeWorkPlanId "plan-1")
    (che-agent--synchronize-execution-session run)
    (should (equal (che-session-metadata-get execution 'activeWorkPlanId)
                   "plan-1"))
    (should-not (che-session-metadata-get execution 'staleOnly))
    (should (equal (che-session-metadata-get session 'activeWorkPlanId)
                   "plan-1"))))

(ert-deftest che-agent-live-tool-path-keeps-created-plan-visible ()
  "A stateful tool's Plan survives the real Agent tool execution path."
  (che-test-with-temp-dir
   (let* ((che-session-directory temp-dir)
          (che-tool-forge--registry (make-hash-table :test 'eq))
          (che-approval-required-effects nil)
          (session (che-session-create "Plan state authority" 'kimi-code))
          (execution (copy-che-session session))
          (events nil)
          (calls (list nil))
          run)
     (setf (che-session-tool-config execution)
           '(:enabled-tools (create-test-plan)
             :advertised-tools (create-test-plan)))
     (che-test-register-tool
      (make-che-forged-tool
       :id 'create-test-plan :name "Create test plan" :language 'elisp
       :async-function
       (lambda (_argv success error-callback)
         (let* ((session che-tool-caller-current-state-session)
                (handle (che-work-plan-create
                         session "Finish the task"
                         '(((id . "verify") (title . "Verify")
                            (acceptance . "Focused test passes")))
                         :committed-continuation
                         (lambda (_plan) (funcall success "created")))))
           (che-session-store-handle-then
            handle (lambda (settled)
                     (unless (che-session-store-handle-committed-p settled)
                       (funcall error-callback "plan commit failed"))))
           #'ignore))
       :capability-fields '(plan)
       :is-active t :usage-count 0))
     (cl-letf (((symbol-function 'che-llm-request-async)
                (che-agent-test--stub-transport
                 '((:content "" :tool-calls
                             ((:id "plan-1" :name "create-test-plan"
                               :arguments nil)))
                   (:content "done"))
                 calls)))
       (setq run
             (che-agent-test--start-and-settle
              (list :provider 'kimi-code :session session
                    :execution-session execution
                    :messages (list (che-agent-test--user-message))
                    :max-steps 3
                    :on-event (lambda (event) (push event events))))))
     (ert-info ((format "status=%S reason=%S results=%S events=%S"
                        (che-agent-run-state-status run)
                        (che-agent-run-state-reason run)
                        (che-agent-run-state-tool-results run)
                        (mapcar (lambda (event) (plist-get event :type)) events)))
       (should (che-work-plan-current session))
       (should (che-work-plan-current execution))
       (should (eq (che-agent-run-state-status run) 'stopped))
       (should (eq (che-agent-run-state-reason run) 'active-plan-unclosed))
       (should
        (seq-some
         (lambda (event)
           (and (eq (plist-get event :type) 'work-plan-finalization)
                (eq (plist-get event :action) 'stopped)))
         events))))))

(ert-deftest che-agent-reminder-does-not-persist-into-the-transcript ()
  "A reminder describes one step and must not accumulate in the run.

Storing it would repeat a stale count in every later request and leave
budget chatter in the saved history."
  (let ((calls (list nil))
        run)
    (cl-letf (((symbol-function 'che-llm-request-async)
               (che-agent-test--stub-transport
                '((:content "done" :raw-request "r" :raw-response "s"))
                calls)))
      (setq run (che-agent-start
                 (list :provider 'kimi-code
                       :messages (list (che-agent-test--user-message))
                       :max-steps 1
                       :on-event #'ignore)))
      (should (che-agent-test--budget-notes (car (car calls))))
      (should-not (che-agent-test--budget-notes
                   (che-agent-run-state-messages run))))))

(ert-deftest che-agent-rebuilds-scoped-context-without-persisting-projections ()
  "Rules and notes survive reload but request projections stay ephemeral."
  (che-test-with-temp-dir
   (let* ((che-work-context-directory (expand-file-name "context/" temp-dir))
          (che-work-context--stores (make-hash-table :test 'equal))
          (session (make-che-session :id "context-session" :model-id 'kimi-code))
          (instruction
           (che-context-fragment-create
            :id "rule-1" :kind 'instruction :authority 'project
            :source-kind 'agents-file :source-id "AGENTS.md"
            :scope 'directory :scope-id temp-dir :priority 1
            :residency 'protected :budget-policy 'preserve
            :payload "Keep the table aligned." :status 'active))
          (calls (list nil))
          run)
     (che-session-set-working-directory session temp-dir)
     (che-work-note-upsert
      "context-session" "next-step" "Run the focused tests."
      :kind 'next-step :scope 'session :source-id "turn:1")
     ;; Simulate a fresh Emacs process: durable bytes, not the process cache,
     ;; are the source used for the request.
     (clrhash che-work-context--stores)
     (cl-letf (((symbol-function 'che-llm-request-async)
                (che-agent-test--stub-transport '((:content "done")) calls)))
       (setq run
             (che-agent-test--start-and-settle
              (list :provider 'kimi-code :session session
                    :messages (list (che-agent-test--user-message))
                    :project-root temp-dir :context-target-path temp-dir
                    :context-fragments (list instruction)))))
     (let* ((sent (car (car calls)))
            (context-messages
             (seq-filter
              (lambda (message)
                (plist-get (che-message-metadata message) :ephemeral))
              sent)))
       (should (= (length context-messages) 3))
       (should (seq-some
                (lambda (message)
                  (string-match-p "Keep the table aligned"
                                  (che-message-content message)))
                context-messages))
       (should (seq-some
                (lambda (message)
                  (string-match-p "Run the focused tests"
                                  (che-message-content message)))
                context-messages))
       (should-not
        (seq-some
         (lambda (message)
           (plist-get (che-message-metadata message) :ephemeral))
         (che-agent-run-state-messages run)))
       (let ((fragments
              (che-context-bundle-fragments
               (che-agent-run-state-last-context-bundle run))))
         (should (= (length fragments) 3))
         (should (seq-find
                  (lambda (fragment)
                    (eq 'session-runtime
                        (che-context-fragment-source-kind fragment)))
                  fragments)))))))

(ert-deftest che-agent-projects-goal-separately-from-plan-and-notes ()
  "A selected Goal remains a protected request fragment across turns."
  (che-test-with-temp-dir
   (let* ((che-work-context-directory (expand-file-name "context/" temp-dir))
          (che-work-context--stores (make-hash-table :test 'equal))
          (session (make-che-session :id "goal-context-session"
                                      :model-id 'kimi-code))
          (calls (list nil))
          run)
     (che-session-set-working-directory session temp-dir)
     (che-goal-test--mutate session #'che-goal-create "Finish the cross-turn Goal"
      '(((id . "verified") (title . "Verification passes")))
      "The required verification evidence is known")
     (che-work-note-upsert
      "goal-context-session" "next-step" "Run focused tests."
      :kind 'next-step :scope 'session :source-id "turn:1")
     (cl-letf (((symbol-function 'che-llm-request-async)
                (che-agent-test--stub-transport '((:content "done")) calls)))
       (setq run
             (che-agent-test--start-and-settle
              (list :provider 'kimi-code :session session
                    :messages (list (che-agent-test--user-message))
                    :project-root temp-dir :context-target-path temp-dir))))
     (let* ((fragments
             (che-context-bundle-fragments
              (che-agent-run-state-last-context-bundle run)))
            (goal-fragment
             (seq-find (lambda (fragment)
                         (eq (che-context-fragment-source-kind fragment) 'goal))
                       fragments)))
       (should (= 3 (length fragments)))
       (should goal-fragment)
       (should (seq-find
                (lambda (fragment)
                  (eq 'session-runtime
                      (che-context-fragment-source-kind fragment)))
                fragments))
       (should (eq 'protected
                   (che-context-fragment-residency goal-fragment)))
       (should (string-match-p "Finish the cross-turn Goal"
                               (che-context-fragment-payload goal-fragment)))
       (should (= 1 (che-agent-run-state-goal-projection-revision run)))))))

(ert-deftest che-agent-runs-with-an-unlimited-budget ()
  "An unlimited ceiling is a symbol, and the loop must not compare it as a number."
  (let ((calls (list nil))
        (events nil))
    (cl-letf (((symbol-function 'che-llm-request-async)
               (che-agent-test--stub-transport
                '((:content "done" :raw-request "r" :raw-response "s"))
                calls)))
      (che-agent-start
       (list :provider 'kimi-code
             :messages (list (che-agent-test--user-message))
             :max-steps 'unlimited
             :on-event (lambda (event) (setq events (append events (list event))))))
      (let ((end (car (last events))))
        (should (eq (plist-get end :status) 'completed))))))

;; ------------------------------------------------------------------
;; Stamping the record
;; ------------------------------------------------------------------
;;
;; The stamping API existed and only tests called it.  The loop built its
;; messages plain, so a multi-round run reached disk as a flat list and the
;; display had to infer turn, step and kind from roles -- which cannot tell
;; an intermediate step from a final answer.

(defun che-agent-test--appended (events)
  "Return the messages EVENTS appended, in order."
  (delq nil (mapcar (lambda (event)
                      (and (eq (plist-get event :type) 'message-appended)
                           (plist-get event :message)))
                    events)))

(ert-deftest che-agent-stamps-a-final-answer-as-final ()
  "A reply with no tool calls ends the run, so it is the answer."
  (let ((calls (list nil))
        (events nil))
    (cl-letf (((symbol-function 'che-llm-request-async)
               (che-agent-test--stub-transport
                '((:content "最终回答" :raw-request "r" :raw-response "s"))
                calls)))
      (che-agent-start
       (list :provider 'kimi-code
             :messages (list (che-agent-test--user-message))
             :on-event (lambda (event) (setq events (append events (list event))))))
      (let ((message (car (che-agent-test--appended events))))
        (should message)
        (should (eq (che-transcript-category message) 'ai-final))
        (should (= (che-transcript-step message) 1))
        (should (che-message-timestamp message))))))

(ert-deftest che-agent-stamps-a-step-that-calls-tools-as-progress ()
  "A reply carrying tool calls is a step of the turn, not its answer."
  (let ((che-tool-forge--registry (make-hash-table :test 'eq))
        (exec-counter (list 0))
        (calls (list nil))
        (events nil))
    (che-agent-test--register-demo-tool exec-counter)
    (cl-letf (((symbol-function 'che-llm-request-async)
               (che-agent-test--stub-transport
                (list (list :content che-agent-test--tool-call-mdp
                            :raw-request "r" :raw-response "s")
                      (list :content "最终回答"
                            :raw-request "r2" :raw-response "s2"))
                calls)))
      (che-agent-start
       (list :provider 'kimi-code
             :messages (list (che-agent-test--user-message))
             :on-event (lambda (event) (setq events (append events (list event))))))
      (let* ((messages (che-agent-test--appended events))
             (first-step (car messages))
             (tool-message (seq-find (lambda (m)
                                       (eq (che-message-role m) :tool))
                                     messages))
             (answer (car (last messages))))
        (should (eq (che-transcript-category first-step) 'ai-progress))
        (should (eq (che-transcript-work first-step) 'message))
        (should tool-message)
        (should (eq (che-transcript-category tool-message) 'ai-progress))
        (should (eq (che-transcript-work tool-message) 'tool-result))
        (should (eq (che-transcript-category answer) 'ai-final))
        ;; Two requests, so two steps, and they are numbered apart.
        (should (= (che-transcript-step first-step) 1))
        (should (= (che-transcript-step answer) 2))))))

(ert-deftest che-agent-keeps-one-turn-number-for-the-whole-run ()
  "Incorporation adds a user message mid-run; the turn must not advance.

The number is counted from the session's user messages, so recounting
after a incorporate would file the rest of this turn under the next one."
  (let* ((session (che-session-create "stamp" 'kimi-code))
         (run (che-agent--run-create :session session)))
    (che-session-add-message
     session (make-che-message :id "u1" :role :user :content "one"
                                :timestamp (current-time)))
    (should (= (che-agent--turn-number run) 1))
    (che-session-add-message
     session (make-che-message :id "u2" :role :user :content "incorporated"
                                :timestamp (current-time)))
    (should (= (che-agent--turn-number run) 1))))

(ert-deftest che-agent-numbers-the-second-turn-second ()
  "A fresh run over a session with one exchange answers turn two."
  (let ((session (che-session-create "stamp" 'kimi-code)))
    (dolist (id '("u1" "u2"))
      (che-session-add-message
       session (make-che-message :id id :role :user :content id
                                  :timestamp (current-time))))
    (should (= (che-agent--turn-number
                (che-agent--run-create :session session))
               2))))

(ert-deftest che-agent-puts-reasoning-on-the-step-that-produced-it ()
  "Reasoning belongs to its step, so no request path can send it back."
  (let ((calls (list nil))
        (events nil))
    (cl-letf (((symbol-function 'che-llm-request-async)
               (che-agent-test--stub-transport
                '((:content "答案" :reasoning "先想一想"
                            :raw-request "r" :raw-response "s"))
                calls)))
      (che-agent-start
       (list :provider 'kimi-code
             :messages (list (che-agent-test--user-message))
             :on-event (lambda (event) (setq events (append events (list event))))))
      (let ((message (car (che-agent-test--appended events))))
        (should (equal (che-transcript-reasoning message) "先想一想"))
        ;; On the metadata, not in the content the next request would carry.
        (should (equal (che-message-content message) "答案"))))))

;;; Stream accumulation

(defun che-agent-test--publish-all (pieces)
  "Feed PIECES through an accumulator, returning (DELTAS . ALL)."
  (let ((text (che-agent--stream-text-create))
        (deltas nil))
    (dolist (piece pieces)
      (when (che-agent--stream-add text piece)
        (push (car (che-agent--stream-publish text)) deltas)))
    ;; The tail that never reached the threshold, which the end of a run
    ;; flushes and which the deltas would otherwise be missing.
    (let ((tail (car (che-agent--stream-publish text))))
      (unless (string-empty-p tail)
        (push tail deltas)))
    (cons (nreverse deltas) (che-agent-stream-text-published text))))

(ert-deftest che-agent-a-held-back-piece-still-arrives ()
  "Holding pieces back is only allowed if none of them are lost.

The accumulator publishes less often as a reply grows, so the reply that
stops arriving before the next publication is the one that would silently
lose its tail."
  (let ((che-agent-stream-publish-fraction 8)
        (text (che-agent--stream-text-create)))
    ;; Long enough that the last pieces cannot reach the threshold.
    (dotimes (_ 400)
      (when (che-agent--stream-add text "0123456789")
        (che-agent--stream-publish text)))
    (should (equal (che-agent--stream-all text)
                   (mapconcat #'identity (make-list 400 "0123456789") "")))))

(ert-deftest che-agent-a-short-reply-publishes-every-piece ()
  "Backing off must not cost a normal-length reply its smooth arrival."
  (let* ((che-agent-stream-publish-fraction 8)
         (pieces (make-list 4 "word "))
         (published (che-agent-test--publish-all pieces)))
    (should (equal (car published) pieces))
    (should (equal (cdr published) "word word word word "))))

(ert-deftest che-agent-a-long-reply-is-not-copied-once-per-piece ()
  "The reply that cost 165 times its own size to accumulate.

Measured on the longest reply in a real log -- 340 pieces, 321KB -- the
`(concat all piece)' accumulator allocated 52MB, half a collection
threshold spent on one reply.  Publishing has to fall well short of once
per piece for that to stop being true."
  (let* ((che-agent-stream-publish-fraction 8)
         (pieces (make-list 340 (make-string 967 ?x)))
         (published (che-agent-test--publish-all pieces)))
    (should (< (length (car published)) 60))
    ;; Fewer, larger steps, carrying exactly what arrived.
    (should (equal (mapconcat #'identity (car published) "")
                   (cdr published)))
    (should (= (length (cdr published)) (* 340 967)))))

(ert-deftest che-agent-publishing-every-piece-remains-available ()
  "The back-off is a default, not a decision taken away from the reader."
  (let* ((che-agent-stream-publish-fraction 0)
         (pieces (make-list 50 "0123456789"))
         (published (che-agent-test--publish-all pieces)))
    (should (= (length (car published)) 50))))

(ert-deftest che-agent-checkpoint-ownership-requires-tool-success ()
  "Denied results never claim file ownership; successful results do."
  (dolist (case '(("Denied: policy refused" . 0)
                  ("written" . 1)))
    (che-test-with-temp-dir
     (let ((che-session-directory temp-dir)
           (classify (symbol-function 'che-agent--progress-tool-kind))
          (che-tool-forge--registry (make-hash-table :test 'eq))
          (session (make-che-session :id "checkpoint-agent"
                                      :name "Checkpoint agent"
                                      :model-id 'kimi-code))
          (calls (list nil))
          (before-count 0)
          (complete-count 0)
          (progress-count 0)
          observed-status
          (tool-result (car case)))
      (che-agent-test--register-demo-tool (list 0))
      (cl-letf (((symbol-function 'che-llm-request-async)
                 (che-agent-test--stub-transport
                  (list (list :content che-agent-test--tool-call-mdp)
                        '(:content "done"))
                  calls))
                ((symbol-function 'che-checkpoint-before-tool)
                 (lambda (&rest _args) (cl-incf before-count)))
                ((symbol-function 'che-checkpoint-complete-tool)
                 (lambda (&rest _args) (cl-incf complete-count)))
                ((symbol-function 'che-checkpoint-tool-change-status)
                 (lambda (&rest _args)
                   (cl-incf progress-count)
                   'changed))
                ((symbol-function 'che-agent--progress-tool-kind)
                 (lambda (call failed status)
                   (push status observed-status)
                   (funcall classify call failed status)))
                ((symbol-function 'che-tool-caller-execute-async)
                 (lambda (_call _session _observer success _error
                          &optional _context _state-session)
                   (funcall success tool-result)
                   'done)))
        (che-agent-test--start-and-settle
         (list :provider 'kimi-code
               :session session
               :messages (list (che-agent-test--user-message)))))
      (should (= before-count 1))
      (should (= complete-count (cdr case)))
      (should (= progress-count (cdr case)))
      (should (equal observed-status
                     (if (zerop (cdr case)) '(untracked) '(changed changed))))))))

(ert-deftest che-agent-plan-mode-refuses-write-before-plan-and-checkpoint-gates ()
  "Plan Mode is an execution boundary even when a work-plan item is active."
  (che-test-with-temp-dir
   (let ((che-tool-forge--registry (make-hash-table :test 'eq))
         (che-approval-required-effects nil)
         (session (che-session-create "Read-only planning" 'kimi-code))
         (calls (list nil))
         (executions 0)
         run)
     (che-session-metadata-set session 'code-enabled t)
     (che-test-plan-mutate #'che-work-plan-create
      session "Plan"
      '(((id . "change") (title . "Change")
         (acceptance . "Focused test passes"))))
     (let ((plan (che-work-plan-current session)))
       (che-test-plan-mutate #'che-work-plan-transition-item
        session (che-work-plan-id plan) (che-work-plan-revision plan)
        "change" 'in-progress))
     (che-test-mode-mutate #'che-plan-mode-enter session)
     (che-test-register-tool
      (make-che-forged-tool
       :id 'mutating-demo :name "Mutating Demo" :language 'elisp
       :effects '(write)
       :compiled-function (lambda () (cl-incf executions) "changed")
       :is-active t :usage-count 0))
     (cl-letf (((symbol-function 'che-llm-request-async)
                (che-agent-test--stub-transport
                 '((:content "" :tool-calls
                             ((:id "write-1" :name "mutating-demo"
                               :arguments nil)))
                   (:content "I will keep researching."))
                 calls)))
       (setq run
             (che-agent-test--start-and-settle
              (list :provider 'kimi-code :session session
                    :messages (list (che-agent-test--user-message))
                    :max-steps 2))))
     (should (= executions 0))
     (let ((tool-result
            (seq-find (lambda (message)
                        (eq :tool (che-message-role message)))
                      (cadr (car calls)))))
       (should tool-result)
       (should (string-match-p "Plan Mode is read-only"
                               (che-message-content tool-result))))
     (should
      (seq-some
       (lambda (message)
         (and (plist-get (che-message-metadata message) :ephemeral)
              (string-match-p "read-only research boundary"
                              (che-message-content message))))
       (car (car calls)))))))

(ert-deftest che-agent-active-plan-allows-write-and-projects-active-slice ()
  "An active plan admits the write and appears only in request context."
  (che-test-with-temp-dir
   (let ((che-tool-forge--registry (make-hash-table :test 'eq))
         (che-approval-required-effects nil)
         (session (che-session-create "Planned write" 'kimi-code))
         (calls (list nil))
         (executions 0)
         run)
     (che-session-metadata-set session 'code-enabled t)
     (che-test-plan-mutate #'che-work-plan-create
      session "Make the requested change"
      '(((id . "change") (title . "Change behavior")
         (acceptance . "Focused test passes"))))
     (let ((plan (che-work-plan-current session)))
       (che-test-plan-mutate #'che-work-plan-transition-item
        session (che-work-plan-id plan) (che-work-plan-revision plan)
        "change" 'in-progress))
     (che-test-register-tool
      (make-che-forged-tool
       :id 'mutating-demo :name "Mutating Demo" :language 'elisp
       :effects '(write)
       :compiled-function (lambda () (cl-incf executions) "changed")
       :is-active t :usage-count 0))
     (cl-letf (((symbol-function 'che-llm-request-async)
                (che-agent-test--stub-transport
                 '((:content "" :tool-calls
                             ((:id "write-1" :name "mutating-demo"
                               :arguments nil)))
                   (:content "done"))
                 calls)))
       (setq run
             (che-agent-test--start-and-settle
              (list :provider 'kimi-code :session session :profile 'all
                    :messages (list (che-agent-test--user-message))
                    :max-steps 2)))
       (should-not
        (seq-some
         (lambda (message)
           (plist-get (che-message-metadata message) :ephemeral))
         (che-agent-run-state-messages run))))
     (ert-info ((format "calls=%S results=%S status=%S reason=%S"
                        (car calls) (che-agent-run-state-tool-results run)
                        (che-agent-run-state-status run)
                        (che-agent-run-state-reason run)))
       (should (= executions 1)))
     (should
      (seq-some
       (lambda (message)
         (and (plist-get (che-message-metadata message) :ephemeral)
              (string-match-p "Current item 1/1: Change behavior"
                              (che-message-content message))))
       (car (car calls)))))))

(provide 'test-che-agent)
;;; test-che-agent.el ends here

(ert-deftest che-agent-closeout-preserves-live-checkpoint-owner-and-detached-recovery ()
  "Real closeout publication avoids live journal reads and preserves recovery."
  (require 'che-checkpoint)
  (dolist (live '(t nil))
    (che-test-with-temp-dir
     (let* ((che-task-directory (expand-file-name "tasks/" temp-dir))
            (che-task--registry (make-hash-table :test 'equal))
            (che-task--loaded-p nil)
            (che-checkpoint-directory (expand-file-name "checkpoints/" temp-dir))
            (che-checkpoint--registry (make-hash-table :test 'equal))
            (che-event-observer-functions (list #'che-checkpoint-observe-event))
            (session (che-session-create "Closeout ownership" 'test-model))
            (messages (che-session-messages session))
            (checkpoint (che-checkpoint-create-record
                         :id "closeout-checkpoint" :session-id (che-session-id session)
                         :turn-id 1 :reason 'user-turn :status 'active
                         :workspace-kind 'checkout :created-at 1))
            (task (che-task-adopt :id "closeout-task" :kind 'agent
                                 :status 'running :session-id (che-session-id session)))
            (lookup (symbol-function 'che-session-get))
            (reads 0))
       (che-checkpoint-save checkpoint)
       (che-session-metadata-set session 'latest-checkpoint-id "closeout-checkpoint")
       (che-session-save-state session)
       (cl-letf (((symbol-function 'che-session-get)
                  (lambda (id)
                    (cl-incf reads)
                    (funcall lookup id))))
         (should (eq 'completed
                     (che-agent--finish-task task '(:status completed :content "done")
                                             (and live session))))
         (should (= reads (if live 0 1)))
         (should (eq 'completed
                     (che-agent--finish-task task '(:status completed :content "done")
                                             (and live session))))
         (should (= reads (if live 0 1))))
       (should (eq messages (che-session-messages session)))
       (setq che-checkpoint--registry (make-hash-table :test 'equal))
       (let ((restored (che-checkpoint-get "closeout-checkpoint" (che-session-id session))))
         (should (= 1 (length (che-checkpoint-boundaries restored))))
         (should (equal "external-completion"
                        (alist-get 'type (car (che-checkpoint-boundaries restored)))))
         (should (equal "closeout-task"
                        (alist-get 'taskId (car (che-checkpoint-boundaries restored))))))))))

(ert-deftest che-agent-invalid-feedback-does-not-poison-live-queues ()
  "Reject untyped feedback before mutation; valid feedback still resumes."
  (dolist (admit '(che-agent-incorporate che-agent-follow-up))
    (let ((calls (list nil)) saved-success run)
      (cl-letf (((symbol-function 'che-llm-request-async)
                 (lambda (_model messages success _error _options)
                   (setcar calls (append (car calls) (list messages)))
                   (setq saved-success success)
                   'stub-handle)))
        (setq run (che-agent-start
                   (list :provider 'kimi-code :max-steps 8
                         :messages (list (che-agent-test--user-message)))))
        (let ((budget (che-agent-run-state-max-steps run)))
          (should-error (funcall admit run "untyped-controller-feedback")
                        :type 'wrong-type-argument)
          (dolist (invalid (list (make-che-message :role :user :content "missing id")
                                 (make-che-message :id "" :role :user :content "empty id")
                                 (make-che-message :id "bad-role" :role :bogus :content "text")
                                 (make-che-message :id "bad-content" :role :user :content 7)))
            (should-error (funcall admit run invalid)))
          (should-not (che-agent-run-state-incorporation-queue run))
          (should-not (che-agent-run-state-successor-incorporation-queue run))
          (should-not (che-agent-run-state-followup-queue run))
          (should (= budget (che-agent-run-state-max-steps run))))
        (funcall admit run (make-che-message :id "valid-feedback" :role :user
                                             :content "Continue once."))
        (funcall saved-success '(:content "first"))
        (should (= 2 (length (car calls))))
        (funcall saved-success '(:content "done"))
        (should (che-agent-run-state-done run))))))

(ert-deftest che-agent-completed-tool-history-bounds-count-with-full-results ()
  "Recent history stays at eight occurrences without truncating returned payloads."
  (let* ((large (concat "HEAD" (make-string 40000 ?x) "TAIL"))
         (run (che-agent--run-create)))
    (dotimes (i 12)
      (che-agent--remember-tool-history
       run (list (list :id (format "call-%d" i) :name "lookup")) (list large)))
    (should (= 8 (length (che-agent-run-state-tool-results run))))
    (should (= 8 (length (che-agent-run-state-tool-calls run))))
    (should (equal "call-4" (plist-get (car (che-agent-run-state-tool-calls run)) :id)))
    (should (equal large (car (che-agent-run-state-tool-results run))))))

(ert-deftest che-agent-task-admission-retains-live-session-on-start-and-failure ()
  "Native Task start and admission failure publish their captured Session."
  (dolist (fail '(nil t))
    (che-test-with-temp-dir
     (let* ((che-task--registry (make-hash-table :test 'equal))
            (che-task--loaded-p t) (che-task-auto-save nil)
            (session (che-session-create "Task admission" 'test-model))
            (open (symbol-function 'che-closeout-open))
            (reads 0) owners
            (che-event-observer-functions
             (list #'che-checkpoint-observe-event
                   (lambda (event)
                     (when (memq (che-event-type event) '(task-started task-ended))
                       (push (che-event-live-session event) owners))))))
       (cl-letf (((symbol-function 'che-session-get)
                  (lambda (&rest _) (cl-incf reads) (error "Unexpected Session read")))
                 ((symbol-function 'che-closeout-open)
                  (lambda (&rest args)
                    (if fail (error "Admission fixture failure") (apply open args)))))
         (let ((config (list :session session :provider 'test-model :model "test"
                             :run-id "admission-run" :task-id "admission-task")))
           (if fail
               (should-error (che-agent--create-task config))
             (should (eq 'running (che-task-status (che-agent--create-task config)))))
           (should (= reads 0))
           (should (= 1 (length owners)))
           (should (eq session (car owners)))))))))

(ert-deftest che-agent-start-failure-retains-live-task-owner ()
  "Failure before model dispatch closes the Task without restoring its Session."
  (che-test-with-temp-dir
   (let* ((che-task--registry (make-hash-table :test 'equal))
          (che-task--loaded-p t) (che-task-auto-save nil)
          (session (che-session-create "Startup failure" 'test-model))
          (che-event-observer-functions (list #'che-checkpoint-observe-event))
          (reads 0))
     (cl-letf (((symbol-function 'che-session-get)
                (lambda (&rest _) (cl-incf reads) (error "Unexpected Session read")))
               ((symbol-function 'che-agent--turn)
                (lambda (&rest _) (error "Startup fixture failure"))))
       (let ((run (che-agent-start
                   (list :session session :provider 'test-model :model "test"
                         :track-task t :task-id "startup-failed-task"))))
         (che-test-store-wait (lambda () (che-agent-run-state-done run)))
         (should (equal (che-agent-run-state-reason run) "Startup fixture failure")))
       (should (= reads 0))
       (should (eq 'failed (che-task-status (che-task-get "startup-failed-task"))))))))

(declare-function che-code--compose-system-prompt "che-code" ())

(ert-deftest che-agent-coding-admission-reaches-native-transport-on-every-turn ()
  "Raw and surface-prepared coding calls carry one complete runtime contract."
  (dolist (surface '(raw prepared))
    (che-test-with-temp-dir
     (let* ((che-tool-forge--registry (make-hash-table :test 'eq))
            (che-approval-mode 'dangerous)
            (session (che-session-create "Coding admission" 'kimi-code))
            (calls (list nil))
            (user (che-agent-test--user-message))
            (coding (progn (require 'che-code) (che-code--compose-system-prompt)))
            (messages (list user)))
       (che-session-metadata-set session 'code-enabled t)
       (che-test-register-tool
        (make-che-forged-tool :id 'read_fixture :name "Read Fixture"
                              :language 'elisp :effects '(read)
                              :compiled-function (lambda () "observed")
                              :is-active t))
       (when (eq surface 'prepared)
         (push (make-che-message
                :id "system-tools" :role :system :content "old projection"
                :metadata (list :tool-system-prompt-base coding
                                :tool-system-prompt-runtime-tail "Caller target note"))
               messages))
       (let ((original (and (eq surface 'prepared) (che-message-content (car messages)))))
         (cl-letf (((symbol-function 'che-llm-request-async)
                    (che-agent-test--stub-transport
                     '((:content "" :tool-calls
                                 ((:id "read-1" :name "read_fixture" :arguments nil)))
                       (:content "done")) calls)))
           (che-agent-test--start-and-settle
            (list :provider 'kimi-code :session session :messages messages)))
         (should (= (length (car calls)) 2))
         (dolist (request (car calls))
           (let ((systems
                  (seq-filter
                   (lambda (message)
                     (plist-get (che-message-metadata message) :tool-system-prompt-base))
                   request)))
             (should (= (length systems) 1))
             (should (string-match-p (regexp-quote coding)
                                    (che-message-content (car systems))))
             (should (string-match-p "progress_report" (che-message-content (car systems))))
             (when (eq surface 'prepared)
               (should (string-match-p "Caller target note"
                                      (che-message-content (car systems)))))))
         (when original (should (equal original (che-message-content (car messages)))))
       (should-not (seq-some (lambda (message) (eq (che-message-role message) :system))
                             (che-session-messages session)))))))
)

(ert-deftest che-agent-project-rules-reach-native-requests-without-copies ()
  "Raw callers obtain scoped rules and dependencies on first and follow-up requests."
  (che-test-with-temp-dir
   (let* ((che-project-global-agents-file (expand-file-name "absent" temp-dir))
          (che-project-agents-file-names '("AGENTS.md"))
          (che-project--graph-cache (make-hash-table :test 'equal))
          (che-tool-forge--registry (make-hash-table :test 'eq))
          (che-approval-mode 'dangerous)
          (session (che-session-create "Project rules" 'kimi-code))
          (root (expand-file-name "project/" temp-dir))
          (dependency (expand-file-name "rules.md" root))
          (calls (list nil)))
     (make-directory root t)
     (with-temp-file (expand-file-name "AGENTS.md" root)
       (insert "<!-- che-agents: {\"include\":[\"rules.md\"]} -->\nROOT-RULE"))
     (with-temp-file dependency (insert "INITIAL-DEPENDENCY"))
     (che-session-set-root-directory session root)
     (che-session-set-working-directory session root)
     (che-session-metadata-set session 'code-enabled t)
     (che-test-register-tool
      (make-che-forged-tool
       :id 'refresh_rule :name "Refresh rule" :language 'elisp :effects '(read)
       :compiled-function (lambda () "observed") :is-active t))
     (cl-letf (((symbol-function 'che-llm-request-async)
                (che-agent-test--stub-transport
                 '((:content "" :tool-calls
                             ((:id "refresh-1" :name "refresh_rule" :arguments nil)))
                   (:content "done")) calls)))
       (che-agent-test--start-and-settle
        (list :provider 'kimi-code :session session
              :messages (list (che-agent-test--user-message))
              :project-root root :context-target-path root)))
     (should (= (length (car calls)) 2))
     (let ((texts (mapcar (lambda (request)
                           (mapconcat #'che-message-content request "\n"))
                         (car calls))))
       (dolist (text texts)
         (should (string-match-p "ROOT-RULE" text))
         (should (string-match-p "INITIAL-DEPENDENCY" text))))
     (should-not (seq-some (lambda (m) (string-match-p "ROOT-RULE" (che-message-content m)))
                          (che-session-messages session))))))

(ert-deftest che-agent-owned-ancestor-rules-reach-the-native-request ()
  "Built-in discovery supplies inherited rules without a model file-read call."
  (che-project-test--with-owned-tree
   (let* ((session (che-session-create "Owned instructions" 'kimi-code))
          (che-approval-mode 'dangerous)
          (calls (list nil)) events
          (user (che-agent-test--user-message)))
     (with-temp-file (expand-file-name "AGENTS.md" source) (insert "STALE-SOURCE-RULE"))
     (with-temp-file (expand-file-name "AGENTS.md" work) (insert "CURRENT-WORKTREE-RULE"))
     (setf (che-workspace-session-id record) (che-session-id session))
     (puthash (che-session-id session) record che-workspace--registry)
     (che-session-set-root-directory session source)
     (che-session-set-working-directory session work)
     (che-session-metadata-set session 'code-enabled t)
     (setf (che-session-messages session) (list user))
     (cl-letf (((symbol-function 'che-llm-request-async)
                (che-agent-test--stub-transport
                 '((:content "fixture finished" :reasoning "RETURNED-REASONING-CHECKPOINT"))
                 calls)))
       (che-agent-test--start-and-settle
        (list :provider 'kimi-code :session session :messages (list user)
              :project-root source :context-target-path work :track-task t :max-steps 2
              :on-event (lambda (event) (push event events)))))
     (should (= (length (car calls)) 1))
     (let* ((request (car (car calls)))
            (rule (seq-find (lambda (message)
                              (string-match-p "ORIGIN-ANCESTOR-RULE"
                                              (che-message-content message))) request)))
       (should rule)
       (should (equal (plist-get (che-message-metadata rule) :context-source-id)
                      (file-truename (expand-file-name "AGENTS.md" parent))))
       (let ((text (mapconcat #'che-message-content request "\n")))
         (should (string-match-p "CURRENT-WORKTREE-RULE" text))
         (should-not (string-match-p "STALE-SOURCE-RULE" text))))
     (should (seq-some (lambda (message)
                        (equal (che-transcript-reasoning message)
                               "RETURNED-REASONING-CHECKPOINT"))
                      (che-agent-test--appended events)))
     (should-not (seq-some (lambda (message)
                            (string-match-p "ORIGIN-ANCESTOR-RULE"
                                            (che-message-content message)))
                          (che-session-messages session))))))

(ert-deftest che-agent-project-rules-follow-current-workspace-scope ()
  "A stale configured target cannot suppress the current workspace's rules."
  (che-test-with-temp-dir
   (let* ((che-project-global-agents-file (expand-file-name "absent" temp-dir))
          (che-project--graph-cache (make-hash-table :test 'equal))
          (root (expand-file-name "original/" temp-dir))
          (work (expand-file-name "workspace/" temp-dir))
          (session (make-che-session :id "workspace-rules" :model-id 'kimi-code)))
     (dolist (directory (list root work)) (make-directory directory t))
     (with-temp-file (expand-file-name "AGENTS.md" root) (insert "ORIGINAL-RULE"))
     (with-temp-file (expand-file-name "AGENTS.md" work) (insert "WORKSPACE-RULE"))
     (che-session-set-root-directory session root)
     (che-session-set-working-directory session work)
     (let* ((run (che-agent--run-create :session session :provider 'kimi-code
                    :project-root root :context-target-path root
                    :context-fragments (che-project-context-fragments (list work))))
            (bundle (che-agent--context-selection run))
            (text (che-context-bundle-render bundle)))
       (should (string-match-p "WORKSPACE-RULE" text))
       (should-not (string-match-p "ORIGINAL-RULE" text))
       (with-temp-file (expand-file-name "AGENTS.md" work) (insert "UPDATED-WORKSPACE-INSTRUCTION"))
       (let ((next (che-context-bundle-render (che-agent--context-selection run))))
         (should (string-match-p "UPDATED-WORKSPACE-INSTRUCTION" next))
         (should-not (string-match-p "WORKSPACE-RULE" next)))))))

(ert-deftest che-agent-coding-admission-invalid-owner-never-dispatches ()
  "Empty coding instructions and duplicate runtime owners refuse before I/O."
  (require 'che-code)
  (dolist (case '(blank duplicate))
    (che-test-with-temp-dir
     (let* ((session (che-session-create "Invalid coding owner" 'kimi-code))
            (messages (list (che-agent-test--user-message)))
            (compose (symbol-function 'che-code--compose-system-prompt))
            (dispatches 0))
       (che-session-metadata-set session 'code-enabled t)
       (when (eq case 'duplicate)
         (dotimes (n 2)
           (push (make-che-message
                  :id (format "owner-%s" n) :role :system :content "projection"
                  :metadata '(:tool-system-prompt-base "caller base")) messages)))
       (cl-letf (((symbol-function 'che-code--compose-system-prompt)
                  (if (eq case 'blank) (lambda () "") compose))
                 ((symbol-function 'che-llm-request-async)
                  (lambda (&rest _) (cl-incf dispatches))))
         (should-error
          (che-agent-start (list :provider 'kimi-code :session session :messages messages))))
       (should (= dispatches 0))))))
