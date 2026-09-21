;;; test-chat-agent.el --- Tests for chat-agent -*- lexical-binding: t -*-

(require 'ert)
(require 'cl-lib)
(require 'test-helper)
(require 'chat-agent)

(defun chat-agent-test--stub-transport (responses calls)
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

(defun chat-agent-test--register-demo-tool (counter)
  "Register a demo tool counting executions into the car of COUNTER."
  (chat-test-register-tool
   (make-chat-forged-tool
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

(defconst chat-agent-test--tool-call-mdp
  "- tool_call:\n  - name: demo-tool\n  - arguments:\n    - input: hi"
  "A valid demo tool call response.")

(defun chat-agent-test--user-message ()
  "Return one user message for agent tests."
  (make-chat-message
   :id "user-1"
   :role :user
   :content "测试请求"
   :timestamp (current-time)))

(defun chat-agent-test--reload-durable-tasks ()
  "Discard live Task objects and reload their durable registry."
  (setq chat-task--registry (make-hash-table :test 'equal)
        chat-task--loaded-p nil)
  (chat-task-load))

(ert-deftest chat-agent-completes-simple-answer ()
  "Test a plain answer finishes the run as completed in one step."
  (let ((calls (list nil))
        (events nil)
        run)
    (cl-letf (((symbol-function 'chat-llm-request-async)
               (chat-agent-test--stub-transport
                '((:content "最终回答" :raw-request "r" :raw-response "s"))
                calls)))
      (setq run (chat-agent-start
                 (list :provider 'kimi-code
                       :messages (list (chat-agent-test--user-message))
                       :on-event (lambda (event) (setq events (append events (list event)))))))
      (let ((end (car (last events))))
        (should (eq (plist-get end :type) 'agent-end))
        (should (eq (plist-get end :status) 'completed))
        (should (string= (plist-get end :content) "最终回答"))
        (should (= (plist-get end :steps) 1)))
      (should (= (length (car calls)) 1))
      (should (chat-agent-run-state-done run)))))

(ert-deftest chat-agent-binds-durable-task-and-tool-context-to-one-run ()
  "Tracked task payload and tool context use the run's stable identity."
  (let ((chat-tool-forge--registry (make-hash-table :test 'eq))
        (transport-calls (list nil))
        captured-context
        run)
    (chat-test-register-tool
     (make-chat-forged-tool
      :id 'capture-context
      :name "Capture Context"
      :language 'elisp
      :parameters nil
      :effects '(read)
      :async-function
      (lambda (_argv success _error)
        (setq captured-context
              (copy-sequence chat-tool-caller-current-execution-context))
        (funcall success "captured")
        #'ignore)
      :is-active t
      :usage-count 0))
    (cl-letf (((symbol-function 'chat-llm-request-async)
               (chat-agent-test--stub-transport
                (list
                 '(:content "" :tool-calls
                   ((:id "context-1" :name "capture-context"
                     :arguments nil)))
                 '(:content "done"))
                transport-calls)))
      (setq run
            (chat-agent-start
             (list :provider 'kimi-code :model "k3-256k" :track-task t
                   :messages (list (chat-agent-test--user-message))))))
    (let ((task (chat-task-get (chat-agent-run-state-task-id run))))
      (should (equal (alist-get 'runId (chat-task-payload task))
                     (chat-agent-run-state-run-id run)))
      (should (equal (plist-get captured-context :task-id)
                     (chat-task-id task)))
      (should (equal (plist-get captured-context :run-id)
                     (chat-agent-run-state-run-id run)))
      (should (= (plist-get captured-context :run-revision) 1))
      (should (equal
               (plist-get captured-context :capability-snapshot-id)
               (chat-run-capability-snapshot-id
                (chat-agent-run-state-capability-snapshot run)))))))

(ert-deftest chat-agent-runtime-task-metadata-cannot-be-overridden ()
  "Caller metadata cannot duplicate or replace runtime-owned identities."
  (chat-test-with-temp-dir
   (let* ((chat-task-directory temp-dir)
          (chat-task--registry (make-hash-table :test 'equal))
          (chat-task--loaded-p nil)
          (session (chat-session-create "Owned metadata" 'kimi-code "k3-256k"))
          run)
     (cl-letf (((symbol-function 'chat-llm-request-async)
                (chat-agent-test--stub-transport
                 '((:content "done")) (list nil))))
       (setq run
             (chat-agent-start
              (list :provider 'kimi-code :model "k3-256k" :session session
                    :track-task t
                    :task-metadata
                    '((runId . "caller-run")
                      ("restartPolicy" . "never")
                      (callerNote . "retained"))
                    :messages (list (chat-agent-test--user-message))))))
     (let* ((task-id (chat-agent-run-state-task-id run))
            (run-id (chat-agent-run-state-run-id run))
            (metadata (chat-task-metadata (chat-task-get task-id))))
       (should (equal run-id (alist-get 'runId metadata)))
       (should (equal "attach" (alist-get 'restartPolicy metadata)))
       (should (equal "retained" (alist-get 'callerNote metadata)))
       (dolist (key '("runId" "restartPolicy"))
         (should (= 1 (length (seq-filter
                               (lambda (entry)
                                 (equal key (format "%s" (car entry))))
                               metadata)))))
       (setq chat-task--registry (make-hash-table :test 'equal)
             chat-task--loaded-p nil)
       (chat-task-load)
       (let ((loaded-metadata
              (chat-task-metadata (chat-task-get task-id))))
         (should (equal run-id (alist-get 'runId loaded-metadata)))
         (should (equal "attach"
                        (alist-get 'restartPolicy loaded-metadata))))))))

(ert-deftest chat-agent-final-answer-appends-current-turn-verification-facts ()
  "A coding verification conclusion is projected from runtime evidence."
  (let ((events nil)
        (session (make-chat-session :id "verified-session" :model-id 'kimi-code)))
    (cl-letf (((symbol-function 'chat-llm-request-async)
               (chat-agent-test--stub-transport
                '((:content "Work complete")) (list nil)))
              ((symbol-function 'chat-code-verify-latest-for-session)
               (lambda (session-id turn-id)
                 (should (equal session-id "verified-session"))
                 (should (= turn-id 1))
                 'verification-evidence))
              ((symbol-function 'chat-code-verify-summary)
               (lambda (result)
                 (should (eq result 'verification-evidence))
                 "Verification: failed (0/1 steps passed)")))
      (chat-agent-start
       (list :provider 'kimi-code :session session
             :messages (list (chat-agent-test--user-message))
             :on-event (lambda (event) (push event events)))))
    (let ((end (seq-find (lambda (event)
                           (eq (plist-get event :type) 'agent-end))
                         events)))
      (should (string-match-p
               "Verification: failed"
               (plist-get end :content))))))

(ert-deftest chat-agent-cancelled-result-returns-from-completion-cleanly ()
  "A transport cancellation finishes without falling through or throwing."
  (let ((run (chat-agent--run-create))
        finished)
    (cl-letf (((symbol-function 'chat-agent--finish)
               (lambda (seen status reason)
                 (setq finished (list seen status reason)))))
      (should-not
       (chat-agent--complete-result run nil '(:cancelled t) nil)))
    (should (equal finished (list run 'cancelled nil)))))

(ert-deftest chat-agent-resumes-a-turn-cut-mid-stream ()
  "A transient cut after partial content re-sends the turn, bounded."
  (let (callbacks events scheduled run)
    (cl-letf (((symbol-function 'chat-model-request-events)
               (lambda (_provider _messages callback _options)
                 (push callback callbacks)
                 (intern (format "model-handle-%d" (length callbacks)))))
              ((symbol-function 'run-at-time)
               (lambda (delay _repeat function &rest arguments)
                 (setq scheduled (cons (cons delay function) arguments))
                 'retry-timer)))
      (setq run
            (chat-agent-start
             (list :provider 'kimi-code
                   :transport 'stream
                   :messages (list (chat-agent-test--user-message))
                   :on-event (lambda (event) (push event events)))))
      ;; Partial content arrived, then the connection died.
      (funcall
       (car callbacks)
       (chat-model-event-create :type 'text-delta :payload '(:delta "一半")))
      (funcall
       (car callbacks)
       (chat-model-event-create
        :type 'error
        :payload '(:message "Connection to provider.example closed mid-stream"
                   :class 'mid-stream-close)))
      ;; Not a hard failure: a resume is scheduled and the run continues.
      (should-not (chat-agent-run-state-done run))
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
       (chat-model-event-create
        :type 'completed
        :payload '(:result (:content "完整答案" :reasoning ""))))
      (should (chat-agent-run-state-done run))
      (should (eq (chat-agent-run-state-status run) 'completed)))))

(ert-deftest chat-agent-resume-is-bounded ()
  "Repeated mid-stream cuts eventually fail the turn for real."
  (let (callbacks run events)
    (cl-letf (((symbol-function 'chat-model-request-events)
               (lambda (_provider _messages callback _options)
                 (push callback callbacks)
                 'handle))
              ((symbol-function 'run-at-time)
               (lambda (_delay _repeat function &rest _arguments)
                 function)))
      (let ((chat-agent-model-stream-resume-retries 1))
        (setq run
              (chat-agent-start
               (list :provider 'kimi-code
                     :transport 'stream
                     :messages (list (chat-agent-test--user-message))
                     :on-event (lambda (event) (push event events)))))
        (dotimes (_ 2)
          (funcall
           (car callbacks)
           (chat-model-event-create :type 'text-delta
                                    :payload '(:delta "x")))
          (funcall
           (car callbacks)
           (chat-model-event-create
            :type 'error
            :payload '(:message "closed mid-stream"
                       :class 'mid-stream-close)))
          ;; Fire the scheduled resume, if any.
          (when (and (not (chat-agent-run-state-done run))
                     (chat-agent-run-state-handle run))
            (let ((timer (chat-agent-run-state-handle run)))
              (setf (chat-agent-run-state-handle run) nil)
              (when (functionp timer)
                (funcall timer)))))
        (should (chat-agent-run-state-done run))
        (should (eq (chat-agent-run-state-status run) 'error))))))

(ert-deftest chat-agent-transient-classification-accepts-transport-classes ()
  "The transport's own classes classify without parsing message text."
  (should (chat-agent--transient-model-error-p "anything" 'mid-stream-close))
  (should (chat-agent--transient-model-error-p "anything" 'connect))
  (should (chat-agent--transient-model-error-p "anything" 'dns))
  (should (chat-agent--transient-model-error-p "anything" 'tls))
  (should-not (chat-agent--transient-model-error-p "anything" 'http))
  (should-not (chat-agent--transient-model-error-p "anything" nil))
  ;; Message matching still covers the url.el transport's phrasing.
  (should (chat-agent--transient-model-error-p "connection reset" nil)))

(ert-deftest chat-agent-retries-transient-model-errors-before-payload ()
  "A connection-stage failure backs off without duplicating model output."
  (let (callbacks events scheduled retry-delay run)
    (cl-letf (((symbol-function 'chat-model-request-events)
               (lambda (_provider _messages callback _options)
                 (push callback callbacks)
                 (intern (format "model-handle-%d" (length callbacks)))))
              ((symbol-function 'run-at-time)
               (lambda (delay _repeat function &rest arguments)
                 (setq retry-delay delay
                       scheduled (cons function arguments))
                 'retry-timer)))
      (setq run
            (chat-agent-start
             (list :provider 'kimi-code
                   :transport 'stream
                   :messages (list (chat-agent-test--user-message))
                   :on-event (lambda (event) (push event events)))))
      (funcall
       (car callbacks)
       (chat-model-event-create
        :type 'error
        :payload '(:message "exited abnormally with code 16")))
      (should (= (length callbacks) 1))
      (should (= retry-delay 2.0))
      (apply (car scheduled) (cdr scheduled))
      (should (= (length callbacks) 2))
      (funcall
       (car callbacks)
       (chat-model-event-create
        :type 'completed
        :payload '(:result (:content "recovered" :reasoning ""))))
      (should (chat-agent-run-state-done run))
      (should (eq (chat-agent-run-state-status run) 'completed))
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

(ert-deftest chat-agent-urgent-deadline-blocks-before-transport-retry ()
  "A persisted urgent deadline stops the old task before retry dispatch."
  (chat-test-with-temp-dir
   (let* ((chat-session-directory temp-dir)
          (chat-user-input--sequences (make-hash-table :test 'equal))
          (chat-requirement--sequences (make-hash-table :test 'equal))
          (chat-session-wire--sequences (make-hash-table :test 'equal))
          (chat-session-wire--sizes (make-hash-table :test 'equal))
          (chat-task-directory temp-dir)
          (chat-task--registry (make-hash-table :test 'equal))
          (chat-task--loaded-p nil)
          (chat-agent-model-transport-retry-delays '(120))
          (session (chat-session-create "Deadline retry" 'kimi-code))
          callbacks scheduled events run)
     (cl-letf (((symbol-function 'chat-model-request-events)
                (lambda (_provider _messages callback _options)
                  (push callback callbacks)
                  (intern (format "model-handle-%d" (length callbacks)))))
               ((symbol-function 'run-at-time)
                (lambda (_delay _repeat function &rest arguments)
                  (setq scheduled (cons function arguments))
                  'retry-timer)))
       (setq run
             (chat-agent-start
              (list :provider 'kimi-code :transport 'stream :session session
                    :track-task t
                    :messages (list (chat-agent-test--user-message))
                    :on-event (lambda (event) (push event events)))))
       (funcall
        (car callbacks)
        (chat-model-event-create
         :type 'error
         :payload '(:message "exited abnormally with code 16")))
       (let* ((deadline
               (format-time-string
                "%Y-%m-%dT%H:%M:%SZ"
                (seconds-to-time (+ (float-time) 30)) t))
              (input
               (chat-user-input-record
                session (concat "/deadline " deadline " fix production")
                :message-id "deadline-retry" :outcome 'queued))
              (intake
               (chat-requirement-admit
                session input :active-run t :send-mode 'queue
                :command-name "deadline" :model-dispatch-p t
                :deadline-text deadline
                :safe-checkpoint (chat-agent-safe-checkpoint run))))
         (should (eq 'urgent-deadline
                     (chat-requirement-intake-preemption-class intake)))
         (should (equal (chat-agent-run-state-task-id run)
                        (chat-requirement-intake-preempted-task-id intake))))
       (apply (car scheduled) (cdr scheduled))
       (should (= 1 (length callbacks)))
       (should (chat-agent-run-state-done run))
       (should (eq 'stopped (chat-agent-run-state-status run)))
       (should (eq 'finished (chat-agent-run-state-phase run)))
       (should (eq 'blocked
                   (chat-task-status
                    (chat-task-get (chat-agent-run-state-task-id run)))))
       (should (seq-find (lambda (event)
                           (eq 'requirement-blocked
                               (plist-get event :type)))
                         events))))))

(ert-deftest chat-agent-cancel-stops-a-pending-transport-retry ()
  "Cancellation removes a retry timer and prevents another request."
  (let (callback scheduled timer-cancelled run)
    (cl-letf (((symbol-function 'chat-model-request-events)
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
            (chat-agent-start
             (list :provider 'kimi-code
                   :transport 'stream
                   :messages (list (chat-agent-test--user-message)))))
      (funcall callback
               (chat-model-event-create
                :type 'error
                :payload '(:message "exited abnormally with code 6")))
      (should (eq (chat-agent-run-state-handle run) 'retry-timer))
      (should (chat-agent-cancel run))
      (should (eq timer-cancelled 'retry-timer))
      (apply (car scheduled) (cdr scheduled))
      (should (chat-agent-run-state-done run))
      (should (eq (chat-agent-run-state-status run) 'cancelled)))))

(ert-deftest chat-agent-synchronous-transport-error-keeps-retry-timer ()
  "A callback fired before request return cannot overwrite its retry timer."
  (let (scheduled run)
    (cl-letf (((symbol-function 'chat-model-request-events)
               (lambda (_provider _messages callback _options)
                 (funcall callback
                          (chat-model-event-create
                           :type 'error
                           :payload '(:message
                                      "exited abnormally with code 6")))
                 'stale-model-handle))
              ((symbol-function 'run-at-time)
               (lambda (_delay _repeat function &rest arguments)
                 (setq scheduled (cons function arguments))
                 'retry-timer)))
      (setq run
            (chat-agent-start
             (list :provider 'kimi-code
                   :transport 'stream
                   :messages (list (chat-agent-test--user-message)))))
      (should scheduled)
      (should (eq (chat-agent-run-state-handle run) 'retry-timer)))))

(ert-deftest chat-agent-reasoning-only-stream-still-reaches-a-terminal-event ()
  "A completed provider stream cannot leave the run parked on Thinking."
  (let (callback events run)
    (cl-letf (((symbol-function 'chat-model-request-events)
               (lambda (_provider _messages fn _options)
                 (setq callback fn)
                 'reasoning-handle)))
      (setq run
            (chat-agent-start
             (list :provider 'kimi-code
                   :transport 'stream
                   :messages (list (chat-agent-test--user-message))
                   :on-event (lambda (event) (push event events)))))
      (funcall callback
               (chat-model-event-create
                :type 'reasoning-delta
                :payload '(:delta "仍在分析")))
      (should-not (chat-agent-run-state-done run))
      (funcall callback
               (chat-model-event-create
                :type 'completed
                :payload '(:result (:content "" :reasoning "仍在分析"))))
      (should (chat-agent-run-state-done run))
      (should (eq (chat-agent-run-state-status run) 'completed))
      (should (= 1 (seq-count
                    (lambda (event)
                      (eq (plist-get event :type) 'agent-end))
                    events))))))

(ert-deftest chat-agent-runs-own-isolated-read-sets ()
  "Every foreground or child run starts with an independent read set."
  (let ((calls-a (list nil))
        (calls-b (list nil))
        run-a
        run-b)
    (cl-letf (((symbol-function 'chat-llm-request-async)
               (chat-agent-test--stub-transport '((:content "done")) calls-a)))
      (setq run-a
            (chat-agent-start
             (list :provider 'kimi-code
                   :messages (list (chat-agent-test--user-message))))))
    (cl-letf (((symbol-function 'chat-llm-request-async)
               (chat-agent-test--stub-transport '((:content "done")) calls-b)))
      (setq run-b
            (chat-agent-start
             (list :provider 'kimi-code
                   :messages (list (chat-agent-test--user-message))))))
    (let ((read-set-a (chat-agent-run-state-read-set run-a))
          (read-set-b (chat-agent-run-state-read-set run-b)))
      (should (hash-table-p read-set-a))
      (should (hash-table-p read-set-b))
      (should-not (eq read-set-a read-set-b))
      (should (stringp (chat-agent-run-state-run-id run-a)))
      (should-not (equal (chat-agent-run-state-run-id run-a)
                         (chat-agent-run-state-run-id run-b)))
      (puthash "/tmp/only-a" 'observed read-set-a)
      (should-not (gethash "/tmp/only-a" read-set-b)))))

(ert-deftest chat-agent-tracked-run-is-a-durable-foreground-task ()
  "A UI-style run records one terminal task and clears its live marker."
  (chat-test-with-temp-dir
   (let* ((chat-task-directory temp-dir)
          (chat-task--registry (make-hash-table :test 'equal))
          (chat-task--loaded-p nil)
          (chat-task-auto-save t)
          (session (make-chat-session :id "tracked-session"
                                      :name "Tracked run"
                                      :model-id 'kimi-code))
          run)
     (cl-letf (((symbol-function 'chat-llm-request-async)
                (chat-agent-test--stub-transport
                 '((:content "done")) (list nil))))
       (setq run
             (chat-agent-start
              (list :provider 'kimi-code
                    :messages (list (chat-agent-test--user-message))
                    :session session
                    :track-task t))))
     (let ((task (chat-task-get (chat-agent-run-state-task-id run))))
       (should (eq (chat-task-kind task) 'agent))
       (should (eq (chat-task-status task) 'completed))
       (should (string= (chat-task-result task) "done"))
       (should-not (assoc 'activeTaskId (chat-session-metadata session)))))))

(ert-deftest chat-agent-tracked-blank-answer-is-partial-not-completed ()
  "A transport completion without a final answer cannot complete the task."
  (chat-test-with-temp-dir
   (let* ((chat-task-directory temp-dir)
          (chat-task--registry (make-hash-table :test 'equal))
          (chat-task--loaded-p nil)
          (events nil)
          run)
     (cl-letf (((symbol-function 'chat-llm-request-async)
                (chat-agent-test--stub-transport '((:content "")) (list nil))))
       (setq run
             (chat-agent-start
              (list :provider 'kimi-code :track-task t
                    :messages (list (chat-agent-test--user-message))
                    :on-event (lambda (event) (push event events))))))
     (let* ((task (chat-task-get (chat-agent-run-state-task-id run)))
            (end (seq-find (lambda (event)
                             (eq (plist-get event :type) 'agent-end))
                           events)))
       (should (eq (chat-agent-run-state-status run) 'completed))
       (should (eq (chat-task-status task) 'partial))
       (should (eq (plist-get end :task-outcome) 'partial))
       (should (string-match-p "without a final answer"
                               (chat-task-error task)))))))

(ert-deftest chat-agent-blocked-stop-persists-blocked-task-outcome ()
  "A plan barrier is a blocked task, never an optimistic completion."
  (chat-test-with-temp-dir
   (let* ((chat-task-directory temp-dir)
          (chat-task--registry (make-hash-table :test 'equal))
          (chat-task--loaded-p nil)
          (task (chat-task-register
                 (chat-task-create :id "blocked-task" :kind 'agent
                                   :title "Blocked"))))
     (chat-task-transition task 'running)
     (should (eq 'blocked
                 (chat-agent--finish-task
                  task '(:status stopped :reason work-plan-blocked))))
     (should (eq (chat-task-status task) 'blocked)))))

(ert-deftest chat-agent-links-and-closes-the-admitted-requirement ()
  "Successful execution links its task and closes exactly its own intake."
  (chat-test-with-temp-dir
   (let* ((chat-user-input--sequences (make-hash-table :test 'equal))
          (chat-requirement--sequences (make-hash-table :test 'equal))
          (chat-session-wire--sequences (make-hash-table :test 'equal))
          (chat-session-wire--sizes (make-hash-table :test 'equal))
          (chat-task-directory temp-dir)
          (chat-task--registry (make-hash-table :test 'equal))
          (chat-task--loaded-p nil)
          (session (chat-session-create "Requirement task" 'kimi-code))
          (input (chat-user-input-record
                  session "finish this" :message-id "msg-linked"
                  :outcome 'recorded))
          (intake (chat-requirement-admit
                   session input :active-run nil :model-dispatch-p t))
          run)
     (cl-letf (((symbol-function 'chat-llm-request-async)
                (chat-agent-test--stub-transport
                 '((:content "done")) (list nil))))
       (setq run
             (chat-agent-start
              (list
               :provider 'kimi-code :session session :track-task t
               :task-metadata
               `((sourceInputId . ,(chat-user-input-entry-id input))
                 (requirementIntakeId . ,(chat-requirement-intake-id intake)))
               :messages (list (chat-agent-test--user-message))))))
     (let* ((task (chat-task-get (chat-agent-run-state-task-id run)))
            (settled (chat-requirement-get
                      session (chat-requirement-intake-id intake))))
       (should (equal (chat-task-id task)
                      (chat-requirement-intake-task-id settled)))
       (should (eq (chat-task-status task) 'completed))
       (should (eq (chat-requirement-intake-status settled) 'completed))))))

(ert-deftest chat-agent-closeout-settles-later-same-task-intake ()
  "A successful run closes requirements admitted after dispatch began."
  (chat-test-with-temp-dir
   (let* ((chat-user-input--sequences (make-hash-table :test 'equal))
          (chat-requirement--sequences (make-hash-table :test 'equal))
          (chat-session-wire--sequences (make-hash-table :test 'equal))
          (chat-session-wire--sizes (make-hash-table :test 'equal))
          (chat-task-directory temp-dir)
          (chat-task--registry (make-hash-table :test 'equal))
          (chat-task--loaded-p nil)
          (session (chat-session-create "Multiple requirements" 'kimi-code))
          (input (chat-user-input-record
                  session "initial" :message-id "msg-initial"))
          (intake (chat-requirement-admit
                   session input :active-run nil :model-dispatch-p t))
          success run later)
     (cl-letf (((symbol-function 'chat-llm-request-async)
                (lambda (_model _messages callback _error _options)
                  (setq success callback)
                  'pending-request)))
       (setq run
             (chat-agent-start
              (list
               :provider 'kimi-code :session session :track-task t
               :task-metadata
               `((requirementIntakeId . ,(chat-requirement-intake-id intake)))
               :messages (list (chat-agent-test--user-message))))))
     (let* ((task-id (chat-agent-run-state-task-id run))
            (later-input (chat-user-input-record
                          session "later" :message-id "msg-later"
                          :task-id task-id)))
       (setq later
             (chat-requirement-admit
              session later-input :active-run t :send-mode 'incorporate
              :model-dispatch-p t :task-id task-id)))
     (funcall success '(:content "done"))
     (should (eq 'completed
                 (chat-task-status
                  (chat-task-get (chat-agent-run-state-task-id run)))))
     (dolist (id (list (chat-requirement-intake-id intake)
                       (chat-requirement-intake-id later)))
       (should (eq 'completed
                   (chat-requirement-intake-status
                    (chat-requirement-get session id))))))))

(ert-deftest chat-agent-blocks-after-model-return-before-tool-execution ()
  "A governed correction received in flight prevents returned tools from running."
  (chat-test-with-temp-dir
   (let* ((chat-session-directory temp-dir)
          (chat-user-input--sequences (make-hash-table :test 'equal))
          (chat-requirement--sequences (make-hash-table :test 'equal))
          (chat-session-wire--sequences (make-hash-table :test 'equal))
          (chat-session-wire--sizes (make-hash-table :test 'equal))
          (chat-task-directory temp-dir)
          (chat-task--registry (make-hash-table :test 'equal))
          (chat-task--loaded-p nil)
          (chat-tool-forge--registry (make-hash-table :test 'eq))
          (session (chat-session-create "Return boundary" 'kimi-code))
          (input (chat-user-input-record
                  session "Initial work" :message-id "return-boundary-input"))
          (intake (chat-requirement-admit
                   session input :active-run nil :model-dispatch-p t))
          (executions 0)
          success events run)
     (chat-agent-test--register-demo-tool (list 0))
     (setf (chat-forged-tool-compiled-function
            (chat-tool-forge-get 'demo-tool))
           (lambda (&rest _arguments)
             (cl-incf executions)
             "unexpected"))
     (cl-letf (((symbol-function 'chat-llm-request-async)
                (lambda (_model _messages callback _error _options)
                  (setq success callback)
                  'pending-model-request)))
       (setq run
             (chat-agent-start
              (list :provider 'kimi-code :session session :track-task t
                    :task-metadata
                    `((requirementIntakeId .
                                           ,(chat-requirement-intake-id intake)))
                    :messages (list (chat-agent-test--user-message))
                    :on-event (lambda (event) (push event events))))))
     (let* ((task-id (chat-agent-run-state-task-id run))
            (linked (chat-requirement-get
                     session (chat-requirement-intake-id intake))))
       (chat-requirement-confirm-preemption
        session (chat-requirement-intake-id linked)
        (chat-requirement-intake-revision linked)
        'blocking-correction "The target conflicts with the governing spec."
        :risk-category 'target :conflict-ids (list task-id)))
     (funcall success
              '(:content "" :tool-calls
                ((:id "must-not-run" :name "demo-tool"
                  :arguments (("input" . "hi"))))))
     (should (zerop executions))
     (should (chat-agent-run-state-done run))
     (should (eq (chat-agent-run-state-status run) 'stopped))
     (should (eq (chat-task-status
                  (chat-task-get (chat-agent-run-state-task-id run)))
                 'blocked))
     (should (seq-find (lambda (event)
                         (eq (plist-get event :type) 'requirement-blocked))
                       events)))))

(ert-deftest chat-agent-blocker-lets-running-tool-finish-but-skips-pending-tools ()
  "A safe-boundary blocker preserves the running result and starts no next tool."
  (chat-test-with-temp-dir
   (let* ((chat-session-directory temp-dir)
          (chat-user-input--sequences (make-hash-table :test 'equal))
          (chat-requirement--sequences (make-hash-table :test 'equal))
          (chat-session-wire--sequences (make-hash-table :test 'equal))
          (chat-session-wire--sizes (make-hash-table :test 'equal))
          (chat-task-directory temp-dir)
          (chat-task--registry (make-hash-table :test 'equal))
          (chat-task--loaded-p nil)
          (chat-tool-forge--registry (make-hash-table :test 'eq))
          (session (chat-session-create "Tool boundary" 'kimi-code))
          (input (chat-user-input-record
                  session "Run two writes" :message-id "tool-boundary-input"))
          (intake (chat-requirement-admit
                   session input :active-run nil :model-dispatch-p t))
          (starts 0)
          completions run)
     (chat-test-register-tool
      (make-chat-forged-tool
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
     (cl-letf (((symbol-function 'chat-llm-request-async)
                (chat-agent-test--stub-transport
                 (list
                  '(:content "" :tool-calls
                    ((:id "write-1" :name "deferred-write" :arguments nil)
                     (:id "write-2" :name "deferred-write" :arguments nil))))
                 (list nil))))
       (setq run
             (chat-agent-start
              (list :provider 'kimi-code :session session :track-task t
                    :task-metadata
                    `((requirementIntakeId .
                                           ,(chat-requirement-intake-id intake)))
                    :messages (list (chat-agent-test--user-message))))))
     (should (= starts 1))
     (let* ((task-id (chat-agent-run-state-task-id run))
            (linked (chat-requirement-get
                     session (chat-requirement-intake-id intake))))
       (chat-requirement-confirm-preemption
        session (chat-requirement-intake-id linked)
        (chat-requirement-intake-revision linked)
        'blocking-correction "The acceptance condition is invalid."
        :risk-category 'acceptance-condition :conflict-ids (list task-id)))
     (funcall (car completions) "first completed")
     (should (= starts 1))
     (should (chat-agent-run-state-done run))
     (should (eq (chat-agent-run-state-status run) 'stopped))
     (should (eq (chat-task-status
                  (chat-task-get (chat-agent-run-state-task-id run)))
                 'blocked)))))

(ert-deftest chat-agent-closeout-failure-downgrades-task-and-event ()
  "A requirement persistence conflict is visible as a partial task outcome."
  (chat-test-with-temp-dir
   (let* ((chat-user-input--sequences (make-hash-table :test 'equal))
          (chat-requirement--sequences (make-hash-table :test 'equal))
          (chat-session-wire--sequences (make-hash-table :test 'equal))
          (chat-session-wire--sizes (make-hash-table :test 'equal))
          (chat-task-directory temp-dir)
          (chat-task--registry (make-hash-table :test 'equal))
          (chat-task--loaded-p nil)
          (session (chat-session-create "Closeout conflict" 'kimi-code))
          (input (chat-user-input-record
                  session "finish this" :message-id "msg-conflict"
                  :outcome 'recorded))
          (intake (chat-requirement-admit
                   session input :active-run nil :model-dispatch-p t))
          success events run later)
     (cl-letf (((symbol-function 'chat-llm-request-async)
                (lambda (_model _messages callback _error _options)
                  (setq success callback)
                  'pending-request)))
       (setq run
             (chat-agent-start
              (list
               :provider 'kimi-code :session session :track-task t
               :task-metadata
               `((requirementIntakeId . ,(chat-requirement-intake-id intake)))
               :messages (list (chat-agent-test--user-message))
               :on-event (lambda (event) (push event events))))))
     (let* ((task-id (chat-agent-run-state-task-id run))
            (later-input (chat-user-input-record
                          session "later" :message-id "msg-conflict-later"
                          :task-id task-id)))
       (setq later
             (chat-requirement-admit
              session later-input :active-run t :send-mode 'incorporate
              :model-dispatch-p t :task-id task-id)))
     (let ((linked (chat-requirement-get
                    session (chat-requirement-intake-id intake))))
       (chat-requirement-transition
        session (chat-requirement-intake-id intake)
        (chat-requirement-intake-revision linked) 'rejected))
     (funcall success '(:content "done"))
     (let* ((task (chat-task-get (chat-agent-run-state-task-id run)))
            (end (seq-find (lambda (event)
                             (eq (plist-get event :type) 'agent-end))
                           events)))
       (should (eq (chat-task-status task) 'partial))
       (should (eq (plist-get end :task-outcome) 'partial))
       (should (equal (plist-get end :closeout-id)
                      (chat-agent--closeout-id task)))
       (should (equal (alist-get 'status (plist-get end :closeout))
                      "partial"))
       (should (string-match-p "Task closeout failed"
                               (chat-task-error task)))
       (should (eq 'active
                   (chat-requirement-intake-status
                    (chat-requirement-get
                     session (chat-requirement-intake-id later)))))))))

(ert-deftest chat-agent-reconciles-only-declared-completed-closeout ()
  "A recovered local settlement closes evidence without rewriting task history."
  (chat-test-with-temp-dir
   (let* ((chat-user-input--sequences (make-hash-table :test 'equal))
          (chat-requirement--sequences (make-hash-table :test 'equal))
          (chat-session-wire--sequences (make-hash-table :test 'equal))
          (chat-session-wire--sizes (make-hash-table :test 'equal))
          (chat-task-directory temp-dir)
          (chat-task--registry (make-hash-table :test 'equal))
          (chat-task--loaded-p t)
          (task
           (chat-task-adopt
            :id "task-reconcile" :kind 'agent :title "reconcile"
            :status 'partial :session-id "session-reconcile"
            :metadata '((closeoutId . "closeout-reconcile")
                        (closeoutOutcome . "completed"))))
          (closeout
           (chat-closeout-open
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
             (chat-closeout-record-condition
              "session-reconcile" "closeout-reconcile"
              (chat-closeout-revision closeout) (car entry) 'satisfied
              :evidence-id (cdr entry))))
     (setq closeout (chat-agent-reconcile-task-closeout task))
     (should (eq (chat-closeout-status closeout) 'completed))
     (should (eq (chat-task-status task) 'partial))
     (should-error
      (let ((other (copy-chat-task task)))
        (setf (chat-task-id other) "not-completed"
              (chat-task-metadata other)
              '((closeoutId . "closeout-reconcile")
                (closeoutOutcome . "failed")))
        (chat-agent-reconcile-task-closeout other))))))

(ert-deftest chat-agent-records-closeout-declaration-failure-before-dispatch ()
  "An invalid closeout declaration fails its task without model dispatch."
  (chat-test-with-temp-dir
   (let* ((chat-task-directory temp-dir)
          (chat-task--registry (make-hash-table :test 'equal))
          (chat-task--loaded-p nil)
          (session (chat-session-create "Invalid closeout" 'kimi-code))
          (requests 0))
     (cl-letf (((symbol-function 'chat-llm-request-async)
                (lambda (&rest _arguments)
                  (cl-incf requests))))
       (should-error
        (chat-agent-start
         (list :provider 'kimi-code :session session :track-task t
               :task-id "invalid-closeout-task"
               :closeout-postconditions
               '(((name . "agent-termination") (scope . "remote")))
               :messages (list (chat-agent-test--user-message))))
        :type 'chat-closeout-invalid))
     (should (zerop requests))
     (let ((task (chat-task-get "invalid-closeout-task")))
       (should (eq (chat-task-status task) 'failed))
       (should (string-match-p "invalid condition" (chat-task-error task)))))))

(ert-deftest chat-agent-refuses-an-unresolvable-requirement-before-dispatch ()
  "A declared intake link must resolve before any model request begins."
  (chat-test-with-temp-dir
   (let* ((chat-task-directory temp-dir)
          (chat-task--registry (make-hash-table :test 'equal))
          (chat-task--loaded-p nil)
          (session (chat-session-create "Missing intake" 'kimi-code))
          (requests 0))
     (cl-letf (((symbol-function 'chat-llm-request-async)
                (lambda (&rest _arguments)
                  (cl-incf requests))))
       (should-error
        (chat-agent-start
         (list :provider 'kimi-code :session session :track-task t
               :task-metadata '((requirementIntakeId . "missing-intake"))
               :messages (list (chat-agent-test--user-message))))))
     (should (zerop requests))
     (let ((task (car (chat-task-list (chat-session-id session)))))
       (should (eq (chat-task-status task) 'failed))
       (should (string-match-p "does not exist" (chat-task-error task)))))))

(ert-deftest chat-agent-runtime-task-cancels-the-live-run-once ()
  "Cancelling a foreground task cancels its attached agent run."
  (chat-test-with-temp-dir
   (let* ((chat-task-directory temp-dir)
          (chat-task--registry (make-hash-table :test 'equal))
          (chat-task--loaded-p nil)
          (session (make-chat-session :id "cancel-session"
                                      :name "Cancelable run"
                                      :model-id 'kimi-code))
          run)
     (cl-letf (((symbol-function 'chat-llm-request-async)
                (chat-agent-test--stub-transport nil (list nil))))
       (setq run
             (chat-agent-start
              (list :provider 'kimi-code
                    :messages (list (chat-agent-test--user-message))
                    :session session
                    :track-task t))))
     (chat-task-cancel (chat-agent-run-state-task-id run) "stop")
     (should (chat-agent-run-state-done run))
     (should (eq (chat-agent-run-state-status run) 'cancelled))
     (should (eq (chat-task-status
                 (chat-task-get (chat-agent-run-state-task-id run)))
                 'cancelled)))))

(ert-deftest chat-agent-successful-tool-result-exposes-scoped-evidence-id ()
  "A tracked Agent can cite a real post-tool event in its work plan."
  (chat-test-with-temp-dir
   (let* ((chat-task-directory temp-dir)
          (chat-task--registry (make-hash-table :test 'equal))
          (chat-task--loaded-p nil)
          (chat-tool-forge--registry (make-hash-table :test 'eq))
          (exec-counter (list 0))
          (calls (list nil))
          (session (make-chat-session :id "evidence-session"
                                      :name "Evidence run"
                                      :model-id 'kimi-code))
          run)
     (chat-agent-test--register-demo-tool exec-counter)
     (cl-letf (((symbol-function 'chat-llm-request-async)
                (chat-agent-test--stub-transport
                 (list (list :content chat-agent-test--tool-call-mdp)
                       '(:content "done"))
                 calls)))
       (setq run
             (chat-agent-start
              (list :provider 'kimi-code
                    :messages (list (chat-agent-test--user-message))
                    :session session
                    :track-task t))))
     (let ((result (car (chat-agent-run-state-tool-results run))))
       (should (string-match
                "\\`Evidence ID: \\([^[:space:]]+\\)\necho:hi\\'"
                result))
       (let ((evidence-id (match-string 1 result))
             (task-id (chat-agent-run-state-task-id run)))
         (should
          (chat-work-plan-evidence-known-p session task-id evidence-id))
         (let ((record
                (seq-find
                 (lambda (item)
                   (equal evidence-id (alist-get 'event_id item)))
                 (chat-session-wire-read-all (chat-session-id session)))))
           (should (equal task-id (alist-get 'agent_task_id record)))))))))

(ert-deftest chat-agent-executes-tool-and-feeds-result-back ()
  "Test a tool call is executed and its result drives a follow-up turn."
  (let ((chat-tool-forge--registry (make-hash-table :test 'eq))
        (exec-counter (list 0))
        (calls (list nil))
        (events nil))
    (chat-agent-test--register-demo-tool exec-counter)
    (cl-letf (((symbol-function 'chat-llm-request-async)
               (chat-agent-test--stub-transport
                (list (list :content chat-agent-test--tool-call-mdp)
                      '(:content "工具结果已收到"))
                calls)))
      (chat-agent-start
       (list :provider 'kimi-code
             :messages (list (chat-agent-test--user-message))
             :on-event (lambda (event) (setq events (append events (list event))))))
      (let ((end (car (last events))))
        (should (eq (plist-get end :status) 'completed))
        (should (string= (plist-get end :content) "工具结果已收到"))
        (should (equal (plist-get end :tool-results) '("echo:hi"))))
      (should (= (car exec-counter) 1))
      (should (= (length (car calls)) 2))
      (let ((followup (car (last (cadr (car calls))))))
        (should (eq (chat-message-role followup) :tool))
        (should (string-match-p "echo:hi" (chat-message-content followup)))))))

(ert-deftest chat-agent-structured-tool-format-survives-evidence-and-wire ()
  "MDP identity survives the evidence prefix, transcript and provider wire."
  (let* ((raw (chat-tool-caller--stringify-result
               '(:status "opened" :path "demo.el")))
         (with-evidence
          (chat-agent--result-with-evidence-id raw "evidence-1"))
         (run (chat-agent--run-create :turn 1 :step 2))
         (message
          (chat-agent--make-tool-message
           run '(:id "call-1" :name "open_file") with-evidence))
         (wire (chat-llm--format-one-message message)))
    (should (eq 'mdp
                (get-text-property
                 0 'chat-tool-result-format with-evidence)))
    (should (eq 'mdp
                (plist-get (chat-message-metadata message)
                           :content-format)))
    (should (equal "opened"
                   (cdr (assoc "status"
                               (chat-mdp-parse
                                (chat-message-text message))))))
    (should (equal (chat-message-text message)
                   (alist-get 'content wire)))
    (should (equal "call-1" (alist-get 'tool_call_id wire)))))

(ert-deftest chat-agent-truncated-tool-result-drops-structured-format ()
  "A character cut is readable evidence, not a valid MDP document."
  (let* ((chat-tool-caller-result-max-chars 24)
         (raw (chat-tool-caller--stringify-result
               '(:status "opened" :path "a/very/long/path.el")))
         (message
          (chat-agent--make-tool-message
           (chat-agent--run-create :turn 1 :step 1)
           '(:id "call-1" :name "open_file") raw)))
    (should (string-match-p (regexp-quote "characters omitted from the middle")
                            (chat-message-text message)))
    (should-not (plist-get (chat-message-metadata message)
                           :content-format))))

(ert-deftest chat-agent-retries-after-parse-error ()
  "Test a malformed tool call attempt triggers a parse error follow-up."
  (let ((calls (list nil))
        (events nil))
    (cl-letf (((symbol-function 'chat-llm-request-async)
               (chat-agent-test--stub-transport
                '((:content "- tool_call: not-an-object")
                  (:content "修复后的回答"))
                calls)))
      (chat-agent-start
       (list :provider 'kimi-code
             :messages (list (chat-agent-test--user-message))
             :on-event (lambda (event) (setq events (append events (list event))))))
      (should (= (length (car calls)) 2))
      (let ((followup (car (last (cadr (car calls))))))
        (should (string-match-p "could not be parsed"
                                (chat-message-content followup))))
      (should (eq (plist-get (car (last events)) :status) 'completed)))))

(ert-deftest chat-agent-stops-at-max-steps ()
  "Test the run stops with reason max-steps when the limit is reached."
  (let ((chat-tool-forge--registry (make-hash-table :test 'eq))
        (exec-counter (list 0))
        (calls (list nil))
        (events nil))
    (chat-agent-test--register-demo-tool exec-counter)
    (cl-letf (((symbol-function 'chat-llm-request-async)
               (chat-agent-test--stub-transport
                (make-list 3 (lambda ()
                               (list :content chat-agent-test--tool-call-mdp)))
                calls)))
      (chat-agent-start
       (list :provider 'kimi-code
             :messages (list (chat-agent-test--user-message))
             :max-steps 3
             :on-event (lambda (event) (setq events (append events (list event))))))
      (let ((end (car (last events))))
        (should (eq (plist-get end :status) 'stopped))
        (should (eq (plist-get end :reason) 'max-steps))
        (should (= (plist-get end :steps) 3)))
      (should (= (car exec-counter) 3)))))

(ert-deftest chat-agent-cancel-prevents-further-processing ()
  "Test cancelling a run emits agent-end once and ignores late responses."
  (let ((saved-success nil)
        (events nil)
        run)
    (cl-letf (((symbol-function 'chat-llm-request-async)
               (lambda (_model _messages success _error _options)
                 (setq saved-success success)
                 'stub-handle)))
      (setq run (chat-agent-start
                 (list :provider 'kimi-code
                       :messages (list (chat-agent-test--user-message))
                       :on-event (lambda (event) (setq events (append events (list event)))))))
      (should (chat-agent-active-p run))
      (should (chat-agent-cancel run))
      (should-not (chat-agent-active-p run))
      (let ((end (car (last events))))
        (should (eq (plist-get end :type) 'agent-end))
        (should (eq (plist-get end :status) 'cancelled)))
      ;; A late transport callback must be ignored.
      (funcall saved-success '(:content "迟到回答"))
      (should (= (length (cl-remove-if-not
                          (lambda (event) (eq (plist-get event :type) 'agent-end))
                          events))
                 1)))))

(ert-deftest chat-agent-refuses-tool-calls-from-truncated-response ()
  "Test tool calls in a length truncated response are refused, not executed."
  (let ((chat-tool-forge--registry (make-hash-table :test 'eq))
        (exec-counter (list 0))
        (calls (list nil))
        (events nil))
    (chat-agent-test--register-demo-tool exec-counter)
    (cl-letf (((symbol-function 'chat-llm-request-async)
               (chat-agent-test--stub-transport
                (list (list :content chat-agent-test--tool-call-mdp
                            :finish-reason "length")
                      '(:content "重新发出的回答"))
                calls)))
      (chat-agent-start
       (list :provider 'kimi-code
             :messages (list (chat-agent-test--user-message))
             :on-event (lambda (event) (setq events (append events (list event))))))
      (should (= (car exec-counter) 0))
      (should (cl-some (lambda (event)
                         (eq (plist-get event :type) 'truncated))
                       events))
      (let ((end (car (last events))))
        (should (eq (plist-get end :status) 'completed))
        (should (equal (plist-get end :tool-results)
                       (list chat-agent-truncated-tool-result-text))))
      (let ((followup (car (last (cadr (car calls))))))
        (should (eq (chat-message-role followup) :tool))
        (should (string-match-p "truncated"
                                (chat-message-content followup)))))))

(ert-deftest chat-agent-injects-incorporation-messages ()
  "Test incorporation messages are appended before the request is sent."
  (let ((calls (list nil))
        (incorporated nil))
    (cl-letf (((symbol-function 'chat-llm-request-async)
               (chat-agent-test--stub-transport
                '((:content "回答"))
                calls)))
      (chat-agent-start
       (list :provider 'kimi-code
             :messages (list (chat-agent-test--user-message))
             :incorporation-fn (lambda (_run)
                            (unless incorporated
                              (setq incorporated t)
                              (list (make-chat-message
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
                                (chat-message-content (cadr sent))))
        (should (string-match-p "^补充指令$"
                                (chat-message-content (cadr sent))))))))

(ert-deftest chat-agent-incorporation-marks-which-input-is-which ()
  "Several messages injected at once say how many there were and in
what order.  Three adjacent user turns with nothing to tell them apart
left the model unable to say which was the correction."
  (let ((calls (list nil))
        (incorporated nil))
    (cl-letf (((symbol-function 'chat-llm-request-async)
               (chat-agent-test--stub-transport '((:content "回答")) calls)))
      (chat-agent-start
       (list :provider 'kimi-code
             :messages (list (chat-agent-test--user-message))
             :incorporation-fn
             (lambda (_run)
               (unless incorporated
                 (setq incorporated t)
                 (list (make-chat-message :id "s1" :role :user
                                          :content "first"
                                          :timestamp (current-time))
                       (make-chat-message :id "s2" :role :user
                                          :content "second"
                                          :timestamp (current-time))))))))
    (let ((sent (caar calls)))
      (should (= 3 (length sent)))
      (should (string-match-p "^\\[input 1 of 2 · "
                              (chat-message-content (nth 1 sent))))
      (should (string-match-p "^\\[input 2 of 2 · "
                              (chat-message-content (nth 2 sent)))))))

(ert-deftest chat-agent-incorporation-leaves-the-session-copy-unmarked ()
  "The marker is on the wire, not on the message the user can see.
The same struct is in the session and on screen, where an explanation of
when it arrived is noise."
  (let ((calls (list nil))
        (incorporated nil)
        (original (make-chat-message :id "s1" :role :user
                                    :content "补充"
                                    :timestamp (current-time))))
    (cl-letf (((symbol-function 'chat-llm-request-async)
               (chat-agent-test--stub-transport '((:content "回答")) calls)))
      (chat-agent-start
       (list :provider 'kimi-code
             :messages (list (chat-agent-test--user-message))
             :incorporation-fn (lambda (_run)
                            (unless incorporated
                              (setq incorporated t)
                              (list original))))))
    (should (string= "补充" (chat-message-content original)))))

(ert-deftest chat-agent-incorporation-gives-the-budget-back ()
  "A message arriving mid-run gets as many steps as the first one did.
Incorporation used to spend the budget rather than bring any: six of eight
steps spent on the question left the correction two."
  (let ((run (chat-agent--run-create :max-steps 8 :step-budget 8 :step 5)))
    (chat-agent-incorporate run (make-chat-message :id "s1" :role :user
                                             :content "改一下"))
    (should (= 13 (chat-agent-run-state-max-steps run)))))

(ert-deftest chat-agent-custom-should-stop-overrides-default ()
  "Test a custom should-stop predicate ends the loop early."
  (let ((chat-tool-forge--registry (make-hash-table :test 'eq))
        (exec-counter (list 0))
        (calls (list nil))
        (events nil))
    (chat-agent-test--register-demo-tool exec-counter)
    (cl-letf (((symbol-function 'chat-llm-request-async)
               (chat-agent-test--stub-transport
                (list (list :content chat-agent-test--tool-call-mdp))
                calls)))
      (chat-agent-start
       (list :provider 'kimi-code
             :messages (list (chat-agent-test--user-message))
             :should-stop-fn (lambda (_run _processed) t)
             :on-event (lambda (event) (setq events (append events (list event))))))
      (should (= (car exec-counter) 1))
      (should (= (length (car calls)) 1))
      (should (eq (plist-get (car (last events)) :status) 'completed)))))

(ert-deftest chat-agent-default-followup-text-contract ()
  "Test the default follow-up text covers parse errors and tool results."
  (should (string-match-p
           "could not be parsed"
           (chat-agent--default-followup-text
            '(:tool-calls nil :parse-error t))))
  (let ((text (chat-agent--default-followup-text
               (list :tool-calls '((:name "files_read"
                                     :arguments (("path" . "/tmp/x"))))
                     :tool-results (list (make-string 50 ?x))
                     :parse-error nil))))
    (should (string-match-p "files_read" text))
    (should (string-match-p (make-string 50 ?x) text))))

(ert-deftest chat-agent-uses-followup-request-options-after-first-turn ()
  "Follow-up options merge without changing the immutable model identity."
  (let ((chat-tool-forge--registry (make-hash-table :test 'eq))
        (exec-counter (list 0))
        (seen-options nil)
        run)
    (chat-agent-test--register-demo-tool exec-counter)
    (cl-letf (((symbol-function 'chat-llm-request-async)
               (lambda (_model _messages success _error options)
                 (push options seen-options)
                 (funcall success (if (= (length seen-options) 1)
                                      (list :content chat-agent-test--tool-call-mdp)
                                    '(:content "done")))
                 'stub-handle)))
      (setq run
            (chat-agent-start
             (list :provider 'kimi-code
                   :model "k3-256k"
                   :messages (list (chat-agent-test--user-message))
                   :request-options
                   '(:model "wrong-first" :timeout 60 :temperature 1)
                   :followup-request-options
                   '(:model "wrong-followup" :timeout 300))))
      (should (eq 'kimi-code (chat-agent-run-state-provider run)))
      (should (equal "k3-256k" (chat-agent-run-state-model run)))
      (should (= (plist-get (car seen-options) :timeout) 300))
      (should (= (plist-get (cadr seen-options) :timeout) 60))
      (should (equal (plist-get (car seen-options) :temperature) 1))
      (should (cl-every
               (lambda (options)
                 (equal "k3-256k" (plist-get options :model)))
               seen-options)))))

(ert-deftest chat-agent-persists-exact-model-tuning-options ()
  "Restart-safe request state preserves every governed tuning control."
  (let* ((options
          '(:temperature 0.2 :top-p 0.8 :presence-penalty 0.1
            :frequency-penalty 0.3 :reasoning t :reasoning-effort high
            :thinking enabled :context-window 1048576
            :max-tokens 200 :timeout 60
            :connection-profile-id "profile-1"
            :api-key "must-not-persist"))
         (stored (chat-agent--durable-request-options options))
         (restored (chat-agent--restore-request-options stored)))
    (dolist (key chat-agent--durable-request-option-keys)
      (should (equal (plist-get options key) (plist-get restored key))))
    (should-not (plist-member restored :api-key))))

(ert-deftest chat-agent-refuses-a-run-without-concrete-model-identity ()
  "A provider without a model cannot start an untraceable Agent run."
  (let ((chat-llm-providers (copy-tree chat-llm-providers)))
    (chat-llm-register-provider 'identity-test-provider :name "Identity Test")
    (should-error
     (chat-agent-start
      (list :provider 'identity-test-provider
            :messages (list (chat-agent-test--user-message))))
     :type 'error)))

(ert-deftest chat-agent-transform-context-runs-before-dispatch ()
  "Test per-step context transforms rewrite messages before transport."
  (let ((calls (list nil)))
    (cl-letf (((symbol-function 'chat-llm-request-async)
               (chat-agent-test--stub-transport
                '((:content "ok"))
                calls)))
      (chat-agent-start
       (list :provider 'kimi-code
             :messages (list (chat-agent-test--user-message))
             :transform-context-fn
             (lambda (_run messages)
               (append messages
                       (list (make-chat-message
                              :id "context-1"
                              :role :system
                              :content "transformed"
                              :timestamp (current-time)))))))
      (let ((sent (caar calls)))
        (should (= (length sent) 2))
        (should (string= (chat-message-content (car (last sent)))
                         "transformed"))))))

(ert-deftest chat-agent-prepare-next-turn-appends-before-continuation ()
  "Test prepare-next-turn can append context before continued tool turns."
  (let ((chat-tool-forge--registry (make-hash-table :test 'eq))
        (exec-counter (list 0))
        (calls (list nil)))
    (chat-agent-test--register-demo-tool exec-counter)
    (cl-letf (((symbol-function 'chat-llm-request-async)
               (chat-agent-test--stub-transport
                (list (list :content chat-agent-test--tool-call-mdp)
                      '(:content "done"))
                calls)))
      (chat-agent-start
       (list :provider 'kimi-code
             :messages (list (chat-agent-test--user-message))
             :prepare-next-turn-fn
             (lambda (_run processed)
               (when (plist-get processed :tool-calls)
                 (list (make-chat-message
                        :id "prepared-1"
                        :role :system
                        :content "prepared context"
                        :timestamp (current-time)))))))
      (let ((second (cadr (car calls))))
        (should (string= (chat-message-content (car (last second)))
                         "prepared context"))))))

(ert-deftest chat-agent-lifo-queue-mode-delivers-newest-incorporation-first ()
  "Test LIFO queue mode changes incorporation delivery order."
  (let ((calls (list nil))
        saved-success
        run)
    (cl-letf (((symbol-function 'chat-llm-request-async)
               (lambda (_model messages success _error _options)
                 (setcar calls (append (car calls) (list messages)))
                 (setq saved-success success)
                 'stub-handle)))
      (setq run
            (chat-agent-start
             (list :provider 'kimi-code
                   :messages (list (chat-agent-test--user-message))
                   :queue-mode 'lifo)))
      (chat-agent-incorporate
       run
       (make-chat-message :id "incorporate-a" :role :user :content "first"))
      (chat-agent-incorporate
       run
       (make-chat-message :id "incorporate-b" :role :user :content "second"))
      (funcall saved-success '(:content "initial"))
      (let ((second-request (cadr (car calls))))
        ;; Matched rather than compared: each injected message now carries
        ;; a marker saying when it arrived and where it sat in the batch.
        (should (string-match-p "^second$"
                                (chat-message-content (nth 2 second-request))))
        (should (string-match-p "^first$"
                                (chat-message-content (nth 3 second-request))))
        (should (string-match-p "input 1 of 2"
                                (chat-message-content (nth 2 second-request))))
        (should (string-match-p "input 2 of 2"
                                (chat-message-content
                                 (nth 3 second-request))))))))

(ert-deftest chat-agent-cancel-runs-registered-cancel-functions ()
  "Test cancellation propagates through registered callbacks."
  (let ((saved-success nil)
        (cancelled nil)
        run)
    (cl-letf (((symbol-function 'chat-llm-request-async)
               (lambda (_model _messages success _error _options)
                 (setq saved-success success)
                 'stub-handle)))
      (setq run (chat-agent-start
                 (list :provider 'kimi-code
                       :messages (list (chat-agent-test--user-message)))))
      (chat-agent-add-cancel-function
       run
       (lambda (_run) (setq cancelled t)))
      (should (chat-agent-cancel run))
      (should cancelled)
      (funcall saved-success '(:content "late"))
      (should (eq (chat-agent-run-state-status run) 'cancelled)))))

(ert-deftest chat-agent-cancelled-tool-batch-stops-before-next-tool ()
  "Test cancellation after one tool prevents later tools from running."
  (let ((chat-tool-forge--registry (make-hash-table :test 'eq))
        (first-count 0)
        (second-count 0)
        (calls (list nil))
        run)
    (chat-test-register-tool
     (make-chat-forged-tool
      :id 'first-tool
      :name "First Tool"
      :description "First"
      :language 'elisp
      :compiled-function (lambda (&rest _)
                           (setq first-count (1+ first-count))
                           "first")
      :is-active t
      :usage-count 0))
    (chat-test-register-tool
     (make-chat-forged-tool
      :id 'second-tool
      :name "Second Tool"
      :description "Second"
      :language 'elisp
      :compiled-function (lambda (&rest _)
                           (setq second-count (1+ second-count))
                           "second")
      :is-active t
      :usage-count 0))
    (let ((chat-plugin-after-tool-call-functions
           (list (lambda (active-run _call _result)
                   (chat-agent-cancel active-run))))
          (responses
           (list (list :content ""
                       :tool-calls
                       (list (list :id "call-1"
                                   :name "first-tool"
                                   :arguments nil)
                             (list :id "call-2"
                                   :name "second-tool"
                                   :arguments nil))))))
      (cl-letf (((symbol-function 'chat-llm-request-async)
                 (chat-agent-test--stub-transport
                  responses
                  calls)))
        (setq run
              (chat-agent-start
               (list :provider 'kimi-code
                     :messages (list (chat-agent-test--user-message)))))))
    (should (= first-count 1))
    (should (= second-count 0))
    (should (eq (chat-agent-run-state-status run) 'cancelled))))

(ert-deftest chat-agent-executes-native-tool-calls ()
  "Test provider tool_calls are executed and returned as :tool messages."
  (let ((chat-tool-forge--registry (make-hash-table :test 'eq))
        (exec-counter (list 0))
        (calls (list nil))
        (events nil))
    (chat-agent-test--register-demo-tool exec-counter)
    (cl-letf (((symbol-function 'chat-llm-request-async)
               (chat-agent-test--stub-transport
                (list (list :content ""
                            :tool-calls (list (list :id "call-1"
                                                    :name "demo-tool"
                                                    :arguments '(("input" . "hi")))))
                      '(:content "native done"))
                calls)))
      (chat-agent-start
       (list :provider 'kimi-code
             :messages (list (chat-agent-test--user-message))
             :on-event (lambda (event) (setq events (append events (list event))))))
      (should (= (car exec-counter) 1))
      (should (= (length (car calls)) 2))
      (let* ((second (cadr (car calls)))
             (assistant (nth 1 second))
             (tool (nth 2 second)))
        (should (eq (chat-message-role assistant) :assistant))
        (should (equal (plist-get (car (chat-message-tool-calls assistant)) :name)
                       "demo-tool"))
        (should (eq (chat-message-role tool) :tool))
        (should (string= (plist-get (chat-message-metadata tool) :tool-call-id)
                         "call-1"))
        (should (string-match-p "echo:hi" (chat-message-content tool))))
      (should (eq (plist-get (car (last events)) :status) 'completed)))))

(ert-deftest chat-agent-refuses-unchanged-failed-tool-retries-before-execution ()
  "An unchanged failed call executes once and then ends blocked after refusals."
  (chat-test-with-temp-dir
   (let ((chat-tool-forge--registry (make-hash-table :test 'eq))
        (transport-calls (list nil))
        (executions 0)
        (events nil)
        (session (make-chat-session
                  :id "retry-refusal-session"
                  :name "Retry refusal"
                  :model-id 'kimi-code))
        run)
    (chat-test-register-tool
     (make-chat-forged-tool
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
      (cl-letf (((symbol-function 'chat-llm-request-async)
                 (chat-agent-test--stub-transport responses transport-calls)))
        (setq run
              (chat-agent-start
               (list :provider 'kimi-code
                     :session session
                     :messages (list (chat-agent-test--user-message))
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
            (chat-session-wire-read-all (chat-session-id session)))))
      (should (= 3 (length wire-refusals)))
      (should
       (equal '(1 2 3)
              (mapcar
               (lambda (record)
                 (alist-get 'repeat_count (alist-get 'payload record)))
               wire-refusals))))
    (should (eq (chat-agent-run-state-status run) 'error))
    (should (string-prefix-p "blocked:" (chat-agent-run-state-reason run)))
    (should (= 4 (length (chat-agent-run-state-tool-results run))))
    (should
     (string-match-p
      "Unchanged retry refused locally"
      (car (last (chat-agent-run-state-tool-results run))))))))

(ert-deftest chat-agent-incorporate-and-follow-up-queues ()
  "Test follow-up runs after the agent would otherwise stop."
  (let ((calls (list nil))
        (queued nil)
        run)
    (cl-letf (((symbol-function 'chat-llm-request-async)
               (chat-agent-test--stub-transport
                '((:content "first")
                  (:content "after follow-up"))
                calls)))
      (setq run (chat-agent-start
                 (list :provider 'kimi-code
                       :messages (list (chat-agent-test--user-message))
                       :on-event
                       (lambda (event)
                         (when (and (not queued)
                                    (eq (plist-get event :type) 'response))
                           (setq queued t)
                           (chat-agent-follow-up
                            (plist-get event :run)
                            (make-chat-message
                             :id "follow-1"
                             :role :user
                             :content "continue"
                             :timestamp (current-time))))))))
      (should (chat-agent-run-state-done run))
      (should (= (length (car calls)) 2))
      (should (string= (chat-message-content (car (last (cadr (car calls)))))
                       "continue")))))

(ert-deftest chat-agent-followup-callback-can-continue-a-natural-stop ()
  "A no-tool answer consults the caller continuation policy before finishing."
  (let ((calls (list nil))
        (continuations 0))
    (cl-letf (((symbol-function 'chat-llm-request-async)
               (chat-agent-test--stub-transport
                '((:content "checkpoint") (:content "done")) calls)))
      (chat-agent-start
       (list :provider 'kimi-code
             :messages (list (chat-agent-test--user-message))
             :followup-fn
             (lambda (_processed)
               (when (= continuations 0)
                 (setq continuations 1)
                 "Continue the active objective."))
             :on-event #'ignore)))
    (should (= 2 (length (car calls))))
    (should (string-match-p
             "Continue the active objective"
             (chat-message-content (car (last (cadr (car calls)))))))))

(ert-deftest chat-agent-no-tool-incorporate-runs-before-default-stop ()
  "Test mid-run incorporation continues even when the current turn has no tools."
  (let ((calls (list nil))
        (queued nil)
        run)
    (cl-letf (((symbol-function 'chat-llm-request-async)
               (chat-agent-test--stub-transport
                '((:content "first")
                  (:content "after incorporate"))
                calls)))
      (setq
       run
       (chat-agent-start
        (list
         :provider 'kimi-code
         :messages (list (chat-agent-test--user-message))
         :on-event
         (lambda (event)
           (when (and (not queued)
                      (eq (plist-get event :type) 'response))
             (setq queued t)
             (chat-agent-incorporate
              (plist-get event :run)
              (make-chat-message
               :id "incorporate-2"
               :role :user
               :content "new constraint"
               :timestamp (current-time))))))))
      (should (chat-agent-run-state-done run))
      (should (= (length (car calls)) 2))
      (should (string-match-p
               "^new constraint$"
               (chat-message-content (car (last (cadr (car calls))))))))))

(ert-deftest chat-agent-run-stage-control-is-kernel-owned ()
  "The summary declaration changes Run state without ordinary tool execution."
  (let ((calls (list nil))
        (events nil)
        (ordinary-execution nil)
        run)
    (cl-letf (((symbol-function 'chat-llm-request-async)
               (chat-agent-test--stub-transport
                '((:content "" :tool-calls
                   ((:id "stage-1" :name "run_stage_set"
                     :arguments (("stage" . "summary")))))
                  (:content "final synthesis"))
                calls))
              ((symbol-function 'chat-tool-caller-execute-async)
               (lambda (&rest _)
                 (setq ordinary-execution t)
                 (error "Kernel control reached ordinary tool execution"))))
      (setq run
            (chat-agent-start
             (list :provider 'kimi-code
                   :messages (list (chat-agent-test--user-message))
                   :on-event
                   (lambda (event) (setq events (append events (list event))))))))
    (should (chat-agent-run-state-done run))
    (should (eq 'summary (chat-agent-run-state-run-stage run)))
    (should-not ordinary-execution)
    (should (= 2 (length (car calls))))
    (let ((changed (seq-find
                    (lambda (event)
                      (eq 'run-stage-changed (plist-get event :type)))
                    events)))
      (should changed)
      (should (eq 'working (plist-get changed :previous)))
      (should (eq 'summary (plist-get changed :current))))))

(ert-deftest chat-agent-run-stage-control-replay-is-idempotent ()
  "Repeating summary records a replay without another state mutation."
  (let ((calls (list nil))
        events
        run)
    (cl-letf (((symbol-function 'chat-llm-request-async)
               (chat-agent-test--stub-transport
                '((:content "" :tool-calls
                   ((:id "stage-first" :name "run_stage_set"
                     :arguments (("stage" . "summary")))))
                  (:content "" :tool-calls
                   ((:id "stage-replay" :name "run_stage_set"
                     :arguments (("stage" . "summary")))))
                  (:content "final synthesis"))
                calls)))
      (setq run
            (chat-agent-start
             (list :provider 'kimi-code
                   :messages (list (chat-agent-test--user-message))
                   :on-event
                   (lambda (event) (setq events (append events (list event))))))))
    (should (chat-agent-run-state-done run))
    (let ((changes
           (seq-filter
            (lambda (event)
              (eq 'run-stage-changed (plist-get event :type)))
            events)))
      (should (= 2 (length changes)))
      (should-not (plist-get (car changes) :replayed))
      (should (plist-get (cadr changes) :replayed))
      (should (eq 'summary (plist-get (cadr changes) :previous))))))

(ert-deftest chat-agent-summary-stage-defers-input-to-successor-run ()
  "Input admitted after summary begins never enters the current Run context."
  (let ((request-count 0)
        second-success
        events
        run)
    (cl-letf (((symbol-function 'chat-llm-request-async)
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
            (chat-agent-start
             (list :provider 'kimi-code
                   :messages (list (chat-agent-test--user-message))
                   :on-event
                   (lambda (event) (setq events (append events (list event)))))))
      (should (eq 'summary (chat-agent-run-state-run-stage run)))
      (should second-success)
      (let ((message (make-chat-message
                      :id "successor-input" :role :user
                      :content "Handle this next"
                      :timestamp (current-time))))
        (chat-agent-incorporate run message)
        (should-not (chat-agent-run-state-incorporation-queue run))
        (should (equal (list message)
                       (chat-agent-run-state-successor-incorporation-queue run)))
        (funcall second-success '(:content "current run final"))
        (let ((end (car (last events))))
          (should (eq 'agent-end (plist-get end :type)))
          (should (equal (list message)
                         (plist-get end :successor-incorporations))))))))

(ert-deftest chat-agent-run-stage-control-rejects-mixed-output ()
  "A stage declaration cannot hide beside prose or another tool call."
  (let ((calls (list nil)) run)
    (cl-letf (((symbol-function 'chat-llm-request-async)
               (chat-agent-test--stub-transport
                '((:content "I am probably done" :tool-calls
                   ((:id "stage-mixed" :name "run_stage_set"
                     :arguments (("stage" . "summary"))))))
                calls)))
      (setq run
            (chat-agent-start
             (list :provider 'kimi-code
                   :messages (list (chat-agent-test--user-message))))))
    (should (chat-agent-run-state-done run))
    (should (eq 'error (chat-agent-run-state-status run)))
    (should (string-match-p "only content and tool call"
                            (chat-agent-run-state-reason run)))))

(ert-deftest chat-agent-plugin-can-block-tool-calls ()
  "Test before-tool-call hooks can block execution."
  (let ((chat-tool-forge--registry (make-hash-table :test 'eq))
        (exec-counter (list 0))
        (chat-plugin-before-tool-call-functions
         (list (lambda (_run _call)
                 '(:block t :reason "blocked by plugin"))))
        (calls (list nil)))
    (chat-agent-test--register-demo-tool exec-counter)
    (cl-letf (((symbol-function 'chat-llm-request-async)
               (chat-agent-test--stub-transport
                (list (list :content chat-agent-test--tool-call-mdp)
                      '(:content "blocked noted"))
                calls)))
      (chat-agent-start
       (list :provider 'kimi-code
             :messages (list (chat-agent-test--user-message))))
      (should (= (car exec-counter) 0))
      (let ((tool (car (last (cadr (car calls))))))
        (should (eq (chat-message-role tool) :tool))
        (should (string-match-p "blocked by plugin"
                                (chat-message-content tool)))))))

(ert-deftest chat-agent-scheduler-overlaps-reads-and-preserves-result-order ()
  "Test independent async reads overlap while results keep provider order."
  (let ((chat-tool-forge--registry (make-hash-table :test 'eq))
        callbacks
        (transport-calls (list nil))
        run)
    (chat-test-register-tool
     (make-chat-forged-tool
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
    (cl-letf (((symbol-function 'chat-llm-request-async)
               (chat-agent-test--stub-transport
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
            (chat-agent-start
             (list :provider 'kimi-code
                   :messages (list (chat-agent-test--user-message)))))
      (should (= (length callbacks) 2))
      (funcall (cdr (assoc "two" callbacks)) "second")
      (should-not (chat-agent-run-state-done run))
      (funcall (cdr (assoc "one" callbacks)) "first")
      (should (chat-agent-run-state-done run))
      (should (equal (chat-agent-run-state-tool-results run)
                     '("first" "second"))))))

(ert-deftest chat-agent-preparation-failure-continues-the-ordered-tool-batch ()
  "A malformed call is durable model feedback and does not strand later calls."
  (chat-test-with-temp-dir
   (let ((chat-tool-forge--registry (make-hash-table :test 'eq))
         (transport-calls (list nil))
         (executions 0)
         events
         run)
     (chat-test-register-tool
      (make-chat-forged-tool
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
     (chat-test-register-tool
      (make-chat-forged-tool
       :id 'healthy-read :name "Healthy Read" :language 'elisp
       :compiled-function (lambda () (cl-incf executions) "observed")
       :effects '(read) :is-active t))
     (let ((session (chat-session-create "Preparation boundary" 'kimi-code)))
       (cl-letf (((symbol-function 'chat-llm-request-async)
                  (chat-agent-test--stub-transport
                   '((:content "" :tool-calls
                               ((:id "bad-1" :name "revision-tool"
                                 :arguments nil)
                                (:id "good-2" :name "healthy-read"
                                 :arguments nil)))
                     (:content "recovered after the tool feedback"))
                   transport-calls)))
         (setq run
               (chat-agent-start
                (list :provider 'kimi-code :session session
                      :messages (list (chat-agent-test--user-message))
                      :on-event (lambda (event) (push event events))))))
       (should (chat-agent-run-state-done run))
       (should (equal (chat-agent-run-state-content run)
                      "recovered after the tool feedback"))
       (should (= executions 1))
       (should (= (length (car transport-calls)) 2))
       (let* ((followup (cadr (car transport-calls)))
              (tool-messages
               (seq-filter (lambda (message)
                             (eq (chat-message-role message) :tool))
                           followup)))
         (should (equal (mapcar (lambda (message)
                                  (plist-get (chat-message-metadata message)
                                             :tool-call-id))
                                tool-messages)
                        '("bad-1" "good-2")))
         (should (string-match-p
                  "preparation failed"
                  (chat-message-content (car tool-messages))))
         (should (string= "observed"
                          (chat-message-content (cadr tool-messages)))))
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
               (chat-session-wire-read-all (chat-session-id session)))))
         (should wire-error))))))

(ert-deftest chat-agent-preflight-failure-precedes-hooks-and-checkpoints ()
  "A rejected call performs no plugin or checkpoint side effect."
  (chat-test-with-temp-dir
   (let ((chat-tool-forge--registry (make-hash-table :test 'eq))
         (transport-calls (list nil))
         run)
     (chat-test-register-tool
      (make-chat-forged-tool
       :id 'invalid-before-effects :name "Invalid Before Effects"
       :language 'elisp
       :prepare-function (lambda (_tool _call) (error "invalid call"))
       :compiled-function #'ert-fail
       :effects '(write) :is-active t))
     (let ((session (chat-session-create "Preflight ordering" 'kimi-code)))
       (cl-letf (((symbol-function 'chat-llm-request-async)
                  (chat-agent-test--stub-transport
                   '((:content "" :tool-calls
                               ((:id "invalid-1"
                                 :name "invalid-before-effects"
                                 :arguments nil)))
                     (:content "continued"))
                   transport-calls))
                 ((symbol-function 'chat-agent--hook-until)
                  (lambda (&rest _args)
                    (ert-fail "preflight failure reached plugin hook")))
                 ((symbol-function 'chat-checkpoint-before-tool)
                  (lambda (&rest _args)
                    (ert-fail "preflight failure reached checkpoint"))))
         (setq run
               (chat-agent-start
                (list :provider 'kimi-code :session session
                      :messages (list (chat-agent-test--user-message)))))))
     (should (chat-agent-run-state-done run))
     (should (equal (chat-agent-run-state-content run) "continued"))
     (should (= (length (car transport-calls)) 2)))))

(ert-deftest chat-agent-scheduler-serializes-write-effects ()
  "Test async writes never overlap even when their targets differ."
  (let ((chat-tool-forge--registry (make-hash-table :test 'eq))
        (chat-approval-mode 'dangerous)
        callbacks
        (transport-calls (list nil)))
    (chat-test-register-tool
     (make-chat-forged-tool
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
    (cl-letf (((symbol-function 'chat-llm-request-async)
               (chat-agent-test--stub-transport
                (list
                 (list :content ""
                       :tool-calls
                       '((:id "write-1" :name "async-write"
                          :arguments (("key" . "one")))
                         (:id "write-2" :name "async-write"
                          :arguments (("key" . "two")))))
                 '(:content "done"))
                transport-calls)))
      (chat-agent-start
       (list :provider 'kimi-code
             :messages (list (chat-agent-test--user-message))))
      (should (equal (mapcar #'car callbacks) '("one")))
      (funcall (cdr (car callbacks)) "first")
      (should (equal (mapcar #'car callbacks) '("one" "two")))
      (funcall (cdr (cadr callbacks)) "second"))))

(ert-deftest chat-agent-pause-after-model-persists-before-parse ()
  "A completed request pauses durably before response parsing."
  (chat-test-with-temp-dir
   (let ((chat-attachment-directory
          (expand-file-name "attachments/" temp-dir))
         (session (chat-session-create "Pause response" 'kimi-code "k3-256k"))
         callback
         run)
     (cl-letf (((symbol-function 'chat-model-request-events)
                (lambda (_provider _messages receiver _options)
                  (setq callback receiver)
                  'model-handle)))
       (setq run
             (chat-agent-start
              (list :provider 'kimi-code :model "k3-256k" :session session
                    :messages (list (chat-agent-test--user-message)))))
       (funcall callback
                (chat-model-event-create
                 :type 'started :request-id "request-pause"
                 :provider 'kimi-code :model "k3-256k"))
       (let ((record (chat-run-intervention-current
                      session (chat-agent-run-state-run-id run))))
         (chat-run-intervention-request
          session (chat-agent-run-state-run-id run)
          (chat-run-intervention-revision record) 'pause "pause-response"))
       (funcall callback
                (chat-model-event-create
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
                    (chat-content-provider-text-part "durable answer")
                    (chat-content-provider-artifact-part
                     (base64-encode-string "durable bytes" t)
                     "answer.bin" "application/octet-stream"))))))
       (let* ((run-id (chat-agent-run-state-run-id run))
              (record (chat-run-intervention-current session run-id))
              (response-ref (chat-run-intervention-response-ref record))
              (loaded (chat-session-load (chat-session-id session)))
              (rebuilt
               (chat-run-intervention-response-result loaded response-ref)))
         (should (eq 'paused (chat-run-intervention-state record)))
         (should response-ref)
         (should-not (chat-agent-run-state-done run))
         (should-not (chat-agent-run-state-content run))
         (should (equal "durable answer" (plist-get rebuilt :content)))
         (should (equal '(text file)
                        (mapcar #'chat-content-part-type
                                (plist-get rebuilt :content-parts))))
         (should (file-regular-p
                  (chat-content-part-file
                   (nth 1 (plist-get rebuilt :content-parts)))))
         (should-not (plist-get rebuilt :raw-response))
         (setq record
               (chat-run-intervention-request
                session run-id (chat-run-intervention-revision record)
                'resume "resume-response"))
         (should (chat-agent-continue-intervention run))
         (should (chat-agent-run-state-done run))
         (should (equal "durable answer"
                        (chat-agent-run-state-content run)))
         (let ((assistant
                (seq-find
                 (lambda (message)
                   (eq :assistant (chat-message-role message)))
                 (reverse (chat-agent-run-state-messages run)))))
           (should (equal '(text file)
                          (mapcar #'chat-content-part-type
                                  (chat-message-content-parts assistant)))))
         (should-not (chat-run-intervention-response-result
                      session response-ref))
         (setq record (chat-run-intervention-current session run-id))
         (should (eq 'closed (chat-run-intervention-state record)))
         (should (eq 'completed
                     (chat-run-intervention-terminal-outcome record))))))))

(ert-deftest chat-agent-records-final-request-budget-and-provider-usage ()
  "One model turn publishes the final request estimate, then exact usage."
  (chat-test-with-temp-dir
   (let* ((chat-session-directory temp-dir)
          (chat-session-wire--sequences (make-hash-table :test 'equal))
          (chat-session-wire--sizes (make-hash-table :test 'equal))
          (session (chat-session-create "Agent budget" 'kimi-code "k3-256k"))
          (tools (list (list :name "budget-tool"
                             :description (make-string 400 ?d))))
          (tool-cost (chat-context-budget-measure-tool-schemas tools))
          callback sent-messages)
     (cl-letf (((symbol-function 'chat-model-request-events)
                (lambda (_provider messages receiver _options)
                  (setq callback receiver
                        sent-messages messages)
                  'model-handle))
               ((symbol-function 'chat-context-window-for-model)
                (lambda (&rest _) 1000)))
       (chat-agent-start
        (list :provider 'kimi-code :model "k3-256k" :session session
              :messages (list (chat-agent-test--user-message))
              :request-options (list :tools tools)))
       (let ((estimated (chat-context-budget-current-snapshot session)))
         (should estimated)
         (should (= (+ (chat-context-total-tokens sent-messages) tool-cost)
                    (chat-context-budget-snapshot-estimated-used estimated)))
         (should (eq 'estimated
                     (chat-context-budget-snapshot-measurement estimated))))
       (funcall callback
                (chat-model-event-create
                 :type 'completed
                 :payload '(:usage (:input-tokens 510 :output-tokens 30)
                            :result (:content "done"
                                     :usage (:input-tokens 510
                                             :output-tokens 30)))))
       (let ((reported (chat-context-budget-current-snapshot session)))
         (should (= 510
                    (chat-context-budget-snapshot-provider-input reported)))
         (should (= 30
                    (chat-context-budget-snapshot-provider-output reported)))
         (should (eq 'provider-reported
                     (chat-context-budget-snapshot-measurement reported))))))))

(ert-deftest chat-agent-compacts-after-request-context-is-selected ()
  "Dynamic context and native schemas reduce the history budget together."
  (let ((calls (list nil))
        (tools (list (list :name "large-tool"
                           :description (make-string 760 ?d))))
        (chat-context-reply-reserve-ratio 0.0)
        (chat-context-compact-at-ratio 0.75))
    (cl-letf (((symbol-function 'chat-context-window-for-model)
               (lambda (&rest _) 1000))
              ((symbol-function 'chat-llm-request-async)
               (chat-agent-test--stub-transport '((:content "done")) calls)))
      (chat-agent-start
       (list :provider 'kimi-code
             :messages
             (list
              (make-chat-message :role :user
                                 :content (make-string 1200 ?x))
              (make-chat-message :role :assistant
                                 :content (make-string 1200 ?y))
              (make-chat-message :role :user :content "latest request"))
             :context-fragments
             (list
              (chat-context-fragment-create
               :id "large-context" :kind 'instruction :authority 'project
               :source-kind 'agents-file :source-id "rules"
               :scope 'directory :scope-id default-directory :priority 1
               :residency 'protected :budget-policy 'preserve
               :payload (make-string 800 ?r) :status 'active))
             :request-options (list :tools tools)))
      (let* ((sent (car (car calls)))
             (used (+ (chat-context-total-tokens sent)
                      (chat-context-budget-measure-tool-schemas tools))))
        (should (<= used 1000))
        (should (seq-some
                 (lambda (message)
                   (string-match-p "Earlier conversation summary"
                                   (or (chat-message-content message) "")))
                 sent))))))

(ert-deftest chat-agent-refuses-over-window-request-before-provider-dispatch ()
  "Non-compactable request overhead cannot reach the provider over budget."
  (let ((requests 0)
        (chat-context-reply-reserve-ratio 0.0)
        (chat-context-compact-at-ratio 0.75))
    (cl-letf (((symbol-function 'chat-context-window-for-model)
               (lambda (&rest _) 128))
              ((symbol-function 'chat-model-request-events)
               (lambda (&rest _arguments)
                 (cl-incf requests)))
              ((symbol-function 'chat-llm-request-async)
               (lambda (&rest _arguments)
                 (cl-incf requests))))
      (let ((run
             (chat-agent-start
              (list
               :provider 'kimi-code :model "k3-256k"
               :messages (list (chat-agent-test--user-message))
               :request-options
               (list :tools
                     (list (list :name "oversized-tool"
                                 :description (make-string 2048 ?t))))
               :context-fragments
               (list
                (chat-context-fragment-create
                 :id "protected-overhead" :kind 'instruction
                 :authority 'project :source-kind 'agents-file
                 :source-id "rules" :scope 'directory
                 :scope-id default-directory :priority 1
                 :residency 'protected :budget-policy 'preserve
                 :payload (make-string 1024 ?r) :status 'active))))))
        (should (eq 'error (chat-agent-run-state-status run)))
        (should
         (string-match-p "exceeds the usable model window"
                         (chat-agent-run-state-reason run)))))
    (should (zerop requests))))

(ert-deftest chat-agent-control-api-pauses-and-resumes-exactly-once ()
  "Public controls are idempotent projections over one durable run record."
  (chat-test-with-temp-dir
   (let ((session (chat-session-create "Control API" 'kimi-code "k3-256k"))
         callback
         cancelled
         run)
     (cl-letf (((symbol-function 'chat-model-request-events)
                (lambda (_provider _messages receiver _options)
                  (setq callback receiver)
                  (lambda () (setq cancelled t)))))
       (setq run
             (chat-agent-start
              (list :provider 'kimi-code :model "k3-256k" :session session
                    :messages (list (chat-agent-test--user-message)))))
       (let ((first (chat-agent-pause run)))
         (should (eq 'pause-pending
                     (chat-run-intervention-state first)))
         (should (= (chat-run-intervention-revision first)
                    (chat-run-intervention-revision
                     (chat-agent-pause run)))))
       (should-not cancelled)
       (funcall callback
                (chat-model-event-create
                 :type 'started :request-id "request-control"
                 :provider 'kimi-code :model "k3-256k"))
       (funcall callback
                (chat-model-event-create
                 :type 'completed :payload '(:result (:content "done"))))
       (should (eq 'paused
                   (chat-run-intervention-state
                    (chat-run-intervention-current
                     session (chat-agent-run-state-run-id run)))))
       (should (chat-agent-resume run))
       (should (chat-agent-run-state-done run))
       (should-not (chat-agent-resume run))))))

(ert-deftest chat-agent-force-stop-cancels-owned-work-without-late-effects ()
  "A force stop closes the run and ignores callbacks arriving afterward."
  (chat-test-with-temp-dir
   (let ((chat-tool-forge--registry (make-hash-table :test 'eq))
         (chat-approval-mode 'dangerous)
         (session (chat-session-create "Force stop" 'kimi-code "k3-256k"))
         (transport-calls (list nil))
         callbacks
         cancellations
         run)
     (chat-test-register-tool
      (make-chat-forged-tool
       :id 'stoppable-write :name "Stoppable Write" :language 'elisp
       :parameters '((:name "key" :type "string" :required t))
       :effects '(write)
       :async-function
       (lambda (argv success _error)
         (setq callbacks (append callbacks (list (cons (car argv) success))))
         (lambda () (setq cancellations (1+ (or cancellations 0)))))
       :is-active t))
     (cl-letf (((symbol-function 'chat-llm-request-async)
                (chat-agent-test--stub-transport
                 (list
                  '(:content "" :tool-calls
                    ((:id "stop-1" :name "stoppable-write"
                      :arguments (("key" . "one")))
                     (:id "stop-2" :name "stoppable-write"
                      :arguments (("key" . "two")))))
                  '(:content "must not run"))
                 transport-calls)))
       (setq run
             (chat-agent-start
              (list :provider 'kimi-code :model "k3-256k" :session session
                    :messages (list (chat-agent-test--user-message))))))
     (should (equal '("one") (mapcar #'car callbacks)))
     (should (chat-agent-stop run 'user-force-stop))
     (should (= 1 cancellations))
     (should (chat-agent-run-state-done run))
     (should (eq 'stopped (chat-agent-run-state-status run)))
     (should (= 1 (length (car transport-calls))))
     (let* ((record (chat-run-intervention-current
                     session (chat-agent-run-state-run-id run)))
            (batch (chat-run-intervention-tool-batch record)))
       (should (eq 'stopped (chat-run-intervention-state record)))
       (should (equal '("cancelled" "cancelled")
                      (mapcar (lambda (call) (alist-get 'status call))
                              (append (alist-get 'calls batch) nil)))))
     (funcall (cdr (car callbacks)) "late success")
     (should (= 1 (length (car transport-calls))))
     (should-not (chat-agent-run-state-tool-results run)))))

(ert-deftest chat-agent-force-stop-cancels-an-in-flight-model-request ()
  "Force stop invokes the event transport cancellation handle exactly once."
  (chat-test-with-temp-dir
   (let ((session (chat-session-create "Stop model" 'kimi-code "k3-256k"))
         receiver
         (cancel-count 0)
         run)
     (cl-letf (((symbol-function 'chat-model-request-events)
                (lambda (_provider _messages callback _options)
                  (setq receiver callback)
                  (lambda () (cl-incf cancel-count)))))
       (setq run
             (chat-agent-start
              (list :provider 'kimi-code :model "k3-256k" :session session
                    :messages (list (chat-agent-test--user-message))))))
     (should (chat-agent-stop run 'user-force-stop))
     (should (= 1 cancel-count))
     (should (eq 'stopped (chat-agent-run-state-status run)))
     (funcall receiver
              (chat-model-event-create
               :type 'completed :payload '(:result (:content "late"))))
     (should (eq 'stopped (chat-agent-run-state-status run)))
     (should-not (chat-agent-run-state-content run)))))

(ert-deftest chat-agent-force-stop-preserves-model-cancellation-failure ()
  "A structured transport cancellation failure remains reconciliation work."
  (chat-test-with-temp-dir
   (let ((session (chat-session-create "Stop model failure" 'kimi-code "k3-256k"))
         run)
     (cl-letf (((symbol-function 'chat-model-request-events)
                (lambda (_provider _messages _callback _options)
                  (lambda ()
                    '(:status failed :reason "transport owns request")))))
       (setq run
             (chat-agent-start
              (list :provider 'kimi-code :model "k3-256k" :session session
                    :messages (list (chat-agent-test--user-message))))))
     (should (chat-agent-stop run 'user-force-stop))
     (should (member "model-request"
                     (plist-get (chat-agent-run-state-reason run)
                                :uncancelled-operation-ids)))
     (should
      (eq 'effect-reconciliation-required
          (chat-run-intervention-restart-classification
           (chat-run-intervention-current
            session (chat-agent-run-state-run-id run))))))))

(ert-deftest chat-agent-force-stop-preserves-failed-cancellation-as-unresolved ()
  "A failed tool cancellation remains explicit instead of becoming success."
  (chat-test-with-temp-dir
   (let ((chat-tool-forge--registry (make-hash-table :test 'eq))
         (chat-approval-mode 'dangerous)
         (session (chat-session-create "Partial stop" 'kimi-code "k3-256k"))
         (transport-calls (list nil))
         run)
     (chat-test-register-tool
      (make-chat-forged-tool
       :id 'uncancellable-write :name "Uncancellable Write" :language 'elisp
       :parameters '((:name "key" :type "string" :required t))
       :effects '(write)
       :async-function
       (lambda (_argv _success _error)
         (lambda () (error "cancel refused")))
       :is-active t))
     (cl-letf (((symbol-function 'chat-llm-request-async)
                (chat-agent-test--stub-transport
                 (list
                  '(:content "" :tool-calls
                    ((:id "unresolved-1" :name "uncancellable-write"
                      :arguments (("key" . "one")))
                     (:id "pending-2" :name "uncancellable-write"
                      :arguments (("key" . "two")))))
                  '(:content "must not run"))
                 transport-calls)))
       (setq run
             (chat-agent-start
              (list :provider 'kimi-code :model "k3-256k" :session session
                    :messages (list (chat-agent-test--user-message))))))
     (should (chat-agent-stop run 'user-force-stop))
     (let* ((record (chat-run-intervention-current
                     session (chat-agent-run-state-run-id run)))
            (calls (append
                    (alist-get 'calls
                               (chat-run-intervention-tool-batch record))
                    nil)))
       (should (eq 'effect-reconciliation-required
                   (chat-run-intervention-restart-classification record)))
       (should (equal '("running" "cancelled")
                      (mapcar (lambda (call) (alist-get 'status call)) calls)))
       (should (member "unresolved-1"
                       (plist-get (chat-agent-run-state-reason run)
                                  :uncancelled-operation-ids))))
     (should (= 1 (length (car transport-calls)))))))

(ert-deftest chat-agent-pause-after-parse-defers-tool-effects ()
  "A pause requested during parsing prevents tools until resume."
  (chat-test-with-temp-dir
   (let ((chat-tool-forge--registry (make-hash-table :test 'eq))
         (session (chat-session-create "Pause parse" 'kimi-code "k3-256k"))
         (transport-calls (list nil))
         (executions (list 0))
         pause-requested
         run)
     (chat-agent-test--register-demo-tool executions)
     (let ((original (symbol-function 'chat-agent--collect-tool-calls)))
       (cl-letf (((symbol-function 'chat-agent--collect-tool-calls)
                  (lambda (result content)
                    (let ((calls (funcall original result content)))
                      (unless pause-requested
                        (setq pause-requested t)
                        (let* ((seen-run run)
                               (record
                                (chat-run-intervention-current
                                 session
                                 (chat-agent-run-state-run-id seen-run))))
                          (chat-run-intervention-request
                           session (chat-agent-run-state-run-id seen-run)
                           (chat-run-intervention-revision record)
                           'pause "pause-after-parse")))
                      calls)))
                 ((symbol-function 'chat-llm-request-async)
                  (chat-agent-test--stub-transport
                   (list
                    '(:content "" :tool-calls
                      ((:id "parsed-call" :name "demo-tool"
                        :arguments (("input" . "later")))))
                    '(:content "done"))
                   transport-calls)))
         ;; The parser callback runs synchronously, so expose the constructed
         ;; run through the event that precedes transport dispatch.
         (setq run
               (chat-agent-start
                (list :provider 'kimi-code :model "k3-256k" :session session
                      :messages (list (chat-agent-test--user-message))
                      :on-event
                      (lambda (event)
                        (setq run (plist-get event :run))))))))
     (let* ((run-id (chat-agent-run-state-run-id run))
            (record (chat-run-intervention-current session run-id)))
       (should (eq 'paused (chat-run-intervention-state record)))
       (should (= 0 (car executions)))
       (chat-run-intervention-request
        session run-id (chat-run-intervention-revision record)
        'resume "resume-after-parse")
       (should (chat-agent-continue-intervention run))
       (should (= 1 (car executions)))
       (should (chat-agent-run-state-done run))))))

(ert-deftest chat-agent-pause-between-tool-waves-does-not-start-next-call ()
  "Pause drains an active write and freezes the next serialized write."
  (chat-test-with-temp-dir
   (let ((chat-tool-forge--registry (make-hash-table :test 'eq))
         (chat-approval-mode 'dangerous)
         (session (chat-session-create "Pause tools" 'kimi-code "k3-256k"))
         (transport-calls (list nil))
         callbacks
         run)
     (chat-test-register-tool
      (make-chat-forged-tool
       :id 'pause-write :name "Pause Write" :language 'elisp
       :parameters '((:name "key" :type "string" :required t))
       :effects '(write)
       :async-function
       (lambda (argv success _error)
         (setq callbacks
               (append callbacks (list (cons (car argv) success))))
         #'ignore)
       :is-active t))
     (cl-letf (((symbol-function 'chat-llm-request-async)
                (chat-agent-test--stub-transport
                 (list
                  '(:content "" :tool-calls
                    ((:id "pause-write-1" :name "pause-write"
                      :arguments (("key" . "one")))
                     (:id "pause-write-2" :name "pause-write"
                      :arguments (("key" . "two")))))
                  '(:content "done"))
                 transport-calls)))
       (setq run
             (chat-agent-start
              (list :provider 'kimi-code :model "k3-256k" :session session
                    :messages (list (chat-agent-test--user-message))))))
     (should (equal (mapcar #'car callbacks) '("one")))
     (let* ((run-id (chat-agent-run-state-run-id run))
            (record (chat-run-intervention-current session run-id))
            (batch (chat-run-intervention-current-tool-batch session run-id)))
       (should batch)
       (should
        (equal '("running" "planned")
               (mapcar (lambda (call) (alist-get 'status call))
                       (append (alist-get 'calls batch) nil))))
       (chat-run-intervention-request
        session run-id (chat-run-intervention-revision record)
        'pause "pause-tool-wave")
       (funcall (cdr (car callbacks)) "first")
       (setq record (chat-run-intervention-current session run-id))
       (should (eq 'paused (chat-run-intervention-state record)))
       (should (equal (mapcar #'car callbacks) '("one")))
       (setq batch (chat-run-intervention-current-tool-batch session run-id))
       (should
        (equal '("succeeded" "planned")
               (mapcar (lambda (call) (alist-get 'status call))
                       (append (alist-get 'calls batch) nil))))
       (chat-run-intervention-request
        session run-id (chat-run-intervention-revision record)
        'resume "resume-tool-wave")
       (should (chat-agent-continue-intervention run))
       (should (equal (mapcar #'car callbacks) '("one" "two")))
       (setq batch (chat-run-intervention-current-tool-batch session run-id))
       (should
        (equal '("succeeded" "running")
               (mapcar (lambda (call) (alist-get 'status call))
                       (append (alist-get 'calls batch) nil))))
       (funcall (cdr (cadr callbacks)) "second")
       (should (chat-agent-run-state-done run))
       (should (equal (chat-agent-run-state-tool-results run)
                      '("first" "second")))
       (setq batch (chat-run-intervention-current-tool-batch session run-id))
       (should (equal "completed" (alist-get 'state batch)))
       (should (equal '("first" "second")
                      (mapcar (lambda (call) (alist-get 'result call))
                              (append (alist-get 'calls batch) nil))))))))

(ert-deftest chat-agent-hold-before-next-request-preserves-incorporation-queue ()
  "Hold waits at dispatch and leaves queued incorporation untouched."
  (chat-test-with-temp-dir
   (let ((chat-tool-forge--registry (make-hash-table :test 'eq))
         (session (chat-session-create "Hold next request" 'kimi-code "k3-256k"))
         (transport-calls (list nil))
         tool-success
         run)
     (chat-test-register-tool
      (make-chat-forged-tool
       :id 'hold-read :name "Hold Read" :language 'elisp
       :effects '(read)
       :async-function
       (lambda (_argv success _error)
         (setq tool-success success)
         #'ignore)
       :is-active t))
     (cl-letf (((symbol-function 'chat-llm-request-async)
                (chat-agent-test--stub-transport
                 (list
                  '(:content "" :tool-calls
                    ((:id "hold-read-1" :name "hold-read" :arguments nil)))
                  '(:content "continued"))
                 transport-calls)))
       (setq run
             (chat-agent-start
              (list :provider 'kimi-code :model "k3-256k" :session session
                    :messages (list (chat-agent-test--user-message)))))
       (chat-agent-incorporate
        run
        (make-chat-message :id "incorporate-hold" :role :user
                           :content "new direction" :timestamp (current-time)))
       (let* ((run-id (chat-agent-run-state-run-id run))
              (record (chat-run-intervention-current session run-id)))
         (chat-run-intervention-request
          session run-id (chat-run-intervention-revision record)
          'hold "hold-before-request")
         (funcall tool-success "observed")
         (setq record (chat-run-intervention-current session run-id))
         (should (eq 'held (chat-run-intervention-state record)))
         (should (= 1 (length (chat-agent-run-state-incorporation-queue run))))
         (should
          (= 1
             (length
              (append
               (chat-run-intervention-execution-context-get
                (chat-run-intervention-execution-context record)
                'incorporationQueue)
               nil))))
         (should (= 1 (length (car transport-calls))))
         (chat-run-intervention-request
          session run-id (chat-run-intervention-revision record)
          'resume "resume-held-request")
         (should (chat-agent-continue-intervention run))
         (should (chat-agent-run-state-done run))
         (should-not (chat-agent-run-state-incorporation-queue run))
         (should (= 2 (length (car transport-calls)))))))))

(ert-deftest chat-agent-incorporate-while-held-persists-and-resumes-once ()
  "Incorporation persists its queue and resumes one held continuation."
  (chat-test-with-temp-dir
   (let ((chat-tool-forge--registry (make-hash-table :test 'eq))
         (session (chat-session-create "Incorporate from hold" 'kimi-code "k3-256k"))
         (transport-calls (list nil))
         tool-success
         run)
     (chat-test-register-tool
      (make-chat-forged-tool
       :id 'incorporate-hold-read :name "Incorporate Hold Read" :language 'elisp
       :effects '(read)
       :async-function
       (lambda (_argv success _error)
         (setq tool-success success)
         #'ignore)
       :is-active t))
     (cl-letf (((symbol-function 'chat-llm-request-async)
                (chat-agent-test--stub-transport
                 (list
                  '(:content "" :tool-calls
                    ((:id "incorporate-hold-read-1" :name "incorporate-hold-read"
                      :arguments nil)))
                  '(:content "continued after incorporation"))
                 transport-calls)))
       (setq run
             (chat-agent-start
              (list :provider 'kimi-code :model "k3-256k" :session session
                    :messages (list (chat-agent-test--user-message)))))
       (let* ((run-id (chat-agent-run-state-run-id run))
              (record (chat-run-intervention-current session run-id)))
         (chat-run-intervention-request
          session run-id (chat-run-intervention-revision record)
          'hold "incorporate-hold-before-request")
         (funcall tool-success "observed")
         (setq record (chat-run-intervention-current session run-id))
         (should (eq 'held (chat-run-intervention-state record)))
         (should (= 1 (length (car transport-calls))))
         (chat-agent-incorporate
          run
          (make-chat-message :id "incorporate-from-hold" :role :user
                             :content "new direction"
                             :timestamp (current-time)))
         (should (chat-agent-run-state-done run))
         (should-not (chat-agent-run-state-incorporation-queue run))
         (should (= 2 (length (car transport-calls))))
         (should
          (seq-some
           (lambda (message)
             (and (eq :user (chat-message-role message))
                  (string-match-p "new direction"
                                  (chat-message-content message))))
           (cadr (car transport-calls)))))))))

(ert-deftest chat-agent-restart-reattaches-in-flight-model-request ()
  "Restart resumes the same task and run by dispatching its open turn once."
  (chat-test-with-temp-dir
   (let* ((session (chat-session-create "Restart model" 'kimi-code "k3-256k"))
          (user-message (chat-agent-test--user-message))
         receivers
         run)
     (chat-session-add-message session user-message)
     (cl-letf (((symbol-function 'chat-model-request-events)
                (lambda (_provider _messages receiver _options)
                  (setq receivers (append receivers (list receiver)))
                  (format "model-handle-%d" (length receivers)))))
       (setq run
             (chat-agent-start
              (list :provider 'kimi-code :model "k3-256k" :session session
                    :messages (list user-message)
                    :track-task t)))
       (let ((run-id (chat-agent-run-state-run-id run))
             (task-id (chat-agent-run-state-task-id run)))
         (should (= 1 (length receivers)))
         (let* ((record (chat-run-intervention-current session run-id))
                (sequence
                 (chat-run-intervention-execution-context-get
                  (chat-run-intervention-execution-context record)
                  'messageSequence)))
           (should (equal "user-1"
                          (chat-run-intervention-execution-context-get
                           (aref sequence 0) 'ref))))
         (chat-run-intervention-unregister-runtime session run-id run)
         (chat-agent-test--reload-durable-tasks)
         (should (eq 'needs-attention
                     (chat-task-status (chat-task-get task-id))))
         (let* ((chat-run-intervention-runtime-instance-id
                 "runtime-restart-model")
                (loaded (chat-session-load (chat-session-id session)))
                (record (chat-run-intervention-current loaded run-id))
                (attached (chat-agent-attach
                           (list :session loaded :run-id run-id))))
           (should (eq 'paused (chat-run-intervention-state record)))
           (should (eq 'dispatch-model
                       (chat-run-intervention-continuation-action record)))
           (should (equal task-id (chat-agent-run-state-task-id attached)))
           (should (eq 'running
                       (chat-task-status (chat-task-get task-id))))
           (should-not (eq run attached))
           (should (eq attached
                       (chat-run-intervention-runtime-run loaded run-id)))
           (chat-agent-resume attached)
           (should (= 2 (length receivers)))
           (funcall
            (cadr receivers)
            (chat-model-event-create
             :type 'completed :payload '(:result (:content "resumed"))))
           (should (chat-agent-run-state-done attached))
           (should (equal "resumed" (chat-agent-run-state-content attached)))
           (should-not
            (chat-run-intervention-runtime-run loaded run-id))))))))

(ert-deftest chat-agent-durable-message-sequence-is-bounded-by-runtime-delta ()
  "A long session is retained by identity instead of copied into run state."
  (chat-test-with-temp-dir
   (let* ((session (chat-session-create "Bounded run state" 'kimi-code "k3-256k"))
          (messages
           (cl-loop for index below 200
                    collect
                    (make-chat-message
                     :id (format "message-%d" index)
                     :role (if (zerop (% index 2)) :user :assistant)
                     :content (make-string 2048 (+ ?a (% index 20)))
                     :timestamp (current-time))))
          (run
           (chat-agent--run-create
            :provider 'kimi-code :model "k3-256k" :session session
            :messages messages :run-id "bounded-run" :transport 'stream)))
     (setf (chat-session-messages session) messages)
     (let* ((sequence (chat-agent--durable-message-sequence run))
            (encoded (json-encode sequence)))
       (should (= 200 (length sequence)))
       (should
        (seq-every-p
         (lambda (entry)
           (stringp
            (chat-run-intervention-execution-context-get entry 'ref)))
         (append sequence nil)))
       (should (< (string-bytes encoded) 10000))
       (let ((restored
              (chat-agent--run-create
               :provider 'kimi-code :model "k3-256k" :session session
               :run-id "bounded-run" :transport 'stream)))
         (should
          (equal (mapcar #'chat-message-id messages)
                 (mapcar #'chat-message-id
                         (chat-agent--restore-message-sequence
                          restored sequence)))))))))

(ert-deftest chat-agent-refuses-full-message-execution-context ()
  "A full-message run snapshot cannot become a second state shape."
  (chat-test-with-temp-dir
   (let* ((session (chat-session-create "Invalid run state" 'kimi-code "k3-256k"))
          (message (chat-agent-test--user-message))
          run
          record
          context
          invalid-context
          stored)
     (chat-session-add-message session message)
     (cl-letf (((symbol-function 'chat-model-request-events)
                (lambda (&rest _args) "model-handle")))
       (setq run
             (chat-agent-start
              (list :provider 'kimi-code :model "k3-256k" :session session
                    :messages (list message) :track-task t))))
     (setq record
           (chat-run-intervention-current
            session (chat-agent-run-state-run-id run))
           context (chat-run-intervention-execution-context record)
           invalid-context
           (chat-run-intervention-seal-execution-context
            (append
             (cl-remove-if
              (lambda (entry)
                (member (car entry) '("messageSequence" "digest")))
              context)
             (list
              (cons "messages"
                    (vector (chat-agent--durable-message message))))))
           stored (chat-run-intervention-to-alist record))
     (setcdr (assq 'executionContext stored) invalid-context)
     (should-error (chat-run-intervention-from-alist stored)
                   :type 'chat-run-intervention-invalid)
     (chat-session-metadata-set session 'runInterventions (vector stored))
     (should-error (chat-run-intervention-list session)
                   :type 'chat-run-intervention-invalid)
     (chat-run-intervention-unregister-runtime
      session (chat-agent-run-state-run-id run) run))))

(ert-deftest chat-agent-restart-parses-persisted-response-without-request ()
  "A response persisted before parsing resumes without another model call."
  (chat-test-with-temp-dir
   (let ((session (chat-session-create "Restart response" 'kimi-code "k3-256k"))
         receiver
         (request-count 0)
         run)
     (cl-letf (((symbol-function 'chat-model-request-events)
                (lambda (_provider _messages callback _options)
                  (cl-incf request-count)
                  (setq receiver callback)
                  'model-handle)))
       (setq run
             (chat-agent-start
              (list :provider 'kimi-code :model "k3-256k" :session session
                    :messages (list (chat-agent-test--user-message))
                    :track-task t)))
       (let* ((run-id (chat-agent-run-state-run-id run))
              (task-id (chat-agent-run-state-task-id run))
              (record (chat-run-intervention-current session run-id)))
         (chat-run-intervention-request
          session run-id (chat-run-intervention-revision record)
          'pause "pause-before-parse")
         (funcall receiver
                  (chat-model-event-create
                   :type 'completed
                   :payload '(:result (:content "persisted answer"))))
         (should (= 1 request-count))
         (chat-run-intervention-unregister-runtime session run-id run)
         (chat-agent-test--reload-durable-tasks)
         (should (eq 'needs-attention
                     (chat-task-status (chat-task-get task-id))))
         (let* ((chat-run-intervention-runtime-instance-id
                 "runtime-restart-response")
                (loaded (chat-session-load (chat-session-id session)))
                (attached (chat-agent-attach
                           (list :session loaded :run-id run-id))))
           (should (equal task-id (chat-agent-run-state-task-id attached)))
           (chat-agent-resume attached)
           (should (= 1 request-count))
           (should (chat-agent-run-state-done attached))
           (should (equal "persisted answer"
                          (chat-agent-run-state-content attached)))
           (should (eq 'closed
                       (chat-run-intervention-state
                       (chat-run-intervention-current loaded run-id))))))))))

(ert-deftest chat-agent-restart-attach-failure-restores-recoverable-task ()
  "A failed runtime attachment cannot leave its durable Task running."
  (chat-test-with-temp-dir
   (let ((session (chat-session-create "Restart attach failure" 'kimi-code "k3-256k"))
         (request-count 0)
         run)
     (cl-letf (((symbol-function 'chat-model-request-events)
                (lambda (_provider _messages _receiver _options)
                  (cl-incf request-count)
                  'model-handle)))
       (setq run
             (chat-agent-start
              (list :provider 'kimi-code :model "k3-256k" :session session
                    :messages (list (chat-agent-test--user-message))
                    :track-task t))))
     (let ((run-id (chat-agent-run-state-run-id run))
           (task-id (chat-agent-run-state-task-id run)))
       (chat-run-intervention-unregister-runtime session run-id run)
       (chat-agent-test--reload-durable-tasks)
       (let* ((chat-run-intervention-runtime-instance-id
               "runtime-restart-attach-failure")
              (loaded (chat-session-load (chat-session-id session))))
         (cl-letf (((symbol-function 'chat-run-intervention-attach-runtime)
                    (lambda (&rest _args) (error "attach unavailable"))))
           (should-error
            (chat-agent-attach (list :session loaded :run-id run-id))))
         (let ((task (chat-task-get task-id)))
           (should (eq 'needs-attention (chat-task-status task)))
           (should (equal "attach unavailable" (chat-task-error task))))
         (should (= 1 request-count))
         (should-not
          (chat-run-intervention-runtime-run loaded run-id)))))))

(ert-deftest chat-agent-restart-refuses-exact-model-profile-drift ()
  "Restart refuses changed exact-model facts before another request or effect."
  (chat-test-with-temp-dir
   (let ((chat-model-capabilities--registry
          (copy-tree chat-model-capabilities--registry))
         (session (chat-session-create "Restart model drift" 'kimi-code "k3-256k"))
         (request-count 0)
         run)
     (cl-letf (((symbol-function 'chat-model-request-events)
                (lambda (_provider _messages _receiver _options)
                  (cl-incf request-count)
                  'model-handle)))
       (setq run
             (chat-agent-start
              (list :provider 'kimi-code :model "k3-256k" :session session
                    :messages (list (chat-agent-test--user-message))
                    :track-task t))))
     (let ((run-id (chat-agent-run-state-run-id run))
           (task-id (chat-agent-run-state-task-id run)))
       (chat-run-intervention-unregister-runtime session run-id run)
       (chat-agent-test--reload-durable-tasks)
       (chat-model-capabilities-register
        'kimi-code "k3-256k" '(:max-output-tokens 123) 'user 1 nil)
       (let* ((chat-run-intervention-runtime-instance-id
               "runtime-restart-model-drift")
              (loaded (chat-session-load (chat-session-id session))))
         (should-error
          (chat-agent-attach (list :session loaded :run-id run-id))
          :type 'error)
         (should (= 1 request-count))
         (should-not
          (chat-run-intervention-runtime-run loaded run-id))
         (let ((task (chat-task-get task-id)))
           (should (eq 'needs-attention (chat-task-status task)))
           (should
            (string-match-p
             "Exact model profile changed"
             (or (chat-task-error task) "")))))))))

(ert-deftest chat-agent-restart-tool-batch-runs-only-planned-remainder ()
  "A completed tool effect is retained and never replayed after restart."
  (chat-test-with-temp-dir
   (let ((chat-tool-forge--registry (make-hash-table :test 'eq))
         (chat-approval-mode 'dangerous)
         (chat-attachment-directory (expand-file-name "attachments/" temp-dir))
         (session (chat-session-create "Restart tools" 'kimi-code "k3-256k"))
         (transport-calls (list nil))
         callbacks
         run)
     (chat-test-register-tool
      (make-chat-forged-tool
       :id 'restart-write :name "Restart Write" :language 'elisp
       :parameters '((:name "key" :type "string" :required t))
       :effects '(write)
       :async-function
       (lambda (argv success _error)
         (setq callbacks (append callbacks (list (cons (car argv) success))))
         #'ignore)
       :is-active t))
     (cl-letf (((symbol-function 'chat-llm-request-async)
                (chat-agent-test--stub-transport
                 (list
                  '(:content "" :tool-calls
                    ((:id "restart-1" :name "restart-write"
                      :arguments (("key" . "one")))
                     (:id "restart-2" :name "restart-write"
                      :arguments (("key" . "two")))))
                  '(:content "done"))
                 transport-calls)))
       (setq run
             (chat-agent-start
              (list :provider 'kimi-code :model "k3-256k" :session session
                    :messages (list (chat-agent-test--user-message))
                    :track-task t)))
     (let* ((run-id (chat-agent-run-state-run-id run))
            (record (chat-run-intervention-current session run-id)))
       (should (equal '("one") (mapcar #'car callbacks)))
       (chat-run-intervention-request
        session run-id (chat-run-intervention-revision record)
        'pause "pause-restart-tools")
       (let ((artifact
              (chat-content-attach-artifact
               "first bytes" "first.txt" "text/plain"
               (chat-content-artifact-provenance-create
                'tool (chat-session-id session) run-id "restart-1"))))
         (funcall
          (cdar callbacks)
          (chat-content-tool-output-create
           :text "first" :parts (list artifact))))
       (should (equal '("one") (mapcar #'car callbacks)))
       (chat-run-intervention-unregister-runtime session run-id run)
       (let ((task-id (chat-agent-run-state-task-id run)))
         (chat-agent-test--reload-durable-tasks)
         (should (eq 'needs-attention
                     (chat-task-status (chat-task-get task-id)))))
       (let* ((chat-run-intervention-runtime-instance-id
               "runtime-restart-tools")
              (loaded (chat-session-load (chat-session-id session)))
              (attached (chat-agent-attach
                         (list :session loaded :run-id run-id))))
         (should (chat-agent-run-state-connection-profile attached))
         (should
          (equal
           (chat-run-capability--json-stable
            (chat-connection-profile-public-facts
             (chat-agent-run-state-connection-profile attached)))
           (alist-get
            'connectionProfile
            (chat-run-capability-snapshot-facts
             (chat-agent-run-state-capability-snapshot attached)))))
         (should
          (equal
           (chat-run-capability-model-profile
            (chat-agent-run-state-provider attached)
            (chat-agent-run-state-model attached)
            (chat-agent--options-for-turn attached))
           (alist-get
            'modelProfile
            (chat-run-capability-snapshot-facts
             (chat-agent-run-state-capability-snapshot attached)))))
         (chat-agent-resume attached)
         (should (equal '("one" "two") (mapcar #'car callbacks)))
         (funcall (cdr (cadr callbacks)) "second")
         (should (chat-agent-run-state-done attached))
         (let ((results (chat-agent-run-state-tool-results attached)))
           (should (= 2 (length results)))
           (should (string-suffix-p "\nfirst" (nth 0 results)))
           (should (string-suffix-p "\nsecond" (nth 1 results))))
         (let* ((tool-message
                 (seq-find
                  (lambda (message)
                    (and (eq :tool (chat-message-role message))
                         (equal "restart-1"
                                (plist-get (chat-message-metadata message)
                                           :tool-call-id))))
                  (chat-agent-run-state-messages attached))))
           (should tool-message)
           (should
            (equal '(text file)
                   (mapcar #'chat-content-part-type
                           (chat-message-parts tool-message)))))
         (should (eq 'completed (chat-agent-run-state-status attached)))
         (should (= 2 (length (car transport-calls))))))))))

(ert-deftest chat-agent-pre-tool-policy-blocks-execution-and-returns-a-result ()
  "A runtime refusal is fed back to the model without invoking the tool."
  (let ((chat-tool-forge--registry (make-hash-table :test 'eq))
        (chat-event-blocking-types '(pre-tool))
        (chat-event-blocker-functions
         (list (lambda (event)
                 (when (eq (chat-event-type event) 'pre-tool)
                   '(:decision block :reason "test policy refused")))))
        (exec-counter (list 0))
        (calls (list nil))
        run)
    (chat-agent-test--register-demo-tool exec-counter)
    (cl-letf (((symbol-function 'chat-llm-request-async)
               (chat-agent-test--stub-transport
                (list (list :content chat-agent-test--tool-call-mdp)
                      '(:content "used another route"))
                calls)))
      (setq run
            (chat-agent-start
             (list :provider 'kimi-code
                   :messages (list (chat-agent-test--user-message))))))
    (should (= 0 (car exec-counter)))
    (should (equal '("test policy refused")
                   (chat-agent-run-state-tool-results run)))
    (should (equal "used another route"
                   (chat-agent-run-state-content run)))))

(ert-deftest chat-agent-policy-modification-recomputes-resource-conflicts ()
  "A modified call is scheduled by its new resources, not stale ones."
  (let ((chat-tool-forge--registry (make-hash-table :test 'eq))
        (chat-event-blocking-types '(pre-tool))
        (chat-event-blocker-functions
         (list
          (lambda (event)
            (let ((call (chat-event-subject event)))
              (when (equal (plist-get call :id) "read-1")
                (list :decision 'modify
                      :subject
                      (plist-put (copy-tree call) :arguments
                                 '(("key" . "shared")))))))))
        callbacks
        (transport-calls (list nil)))
    (chat-test-register-tool
     (make-chat-forged-tool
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
    (cl-letf (((symbol-function 'chat-llm-request-async)
               (chat-agent-test--stub-transport
                (list
                 (list :content ""
                       :tool-calls
                       '((:id "read-1" :name "async-read"
                          :arguments (("key" . "one")))
                         (:id "read-2" :name "async-read"
                          :arguments (("key" . "shared")))))
                 '(:content "done"))
                transport-calls)))
      (chat-agent-start
       (list :provider 'kimi-code
             :messages (list (chat-agent-test--user-message)))))
    (should (equal (mapcar #'car callbacks) '("shared")))
    (funcall (cdr (car callbacks)) "first")
    (should (equal (mapcar #'car callbacks) '("shared" "shared")))
    (funcall (cdr (cadr callbacks)) "second")))

(ert-deftest chat-agent-cancellation-propagates-to-async-tools ()
  "Test cancelling a run invokes every active async tool handle."
  (let ((chat-tool-forge--registry (make-hash-table :test 'eq))
        (cancel-count 0)
        (transport-calls (list nil))
        run)
    (chat-test-register-tool
     (make-chat-forged-tool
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
    (cl-letf (((symbol-function 'chat-llm-request-async)
               (chat-agent-test--stub-transport
                (list
                 (list :content ""
                       :tool-calls
                       '((:id "cancel-1" :name "cancellable-read"
                          :arguments (("key" . "one")))
                         (:id "cancel-2" :name "cancellable-read"
                          :arguments (("key" . "two"))))))
                transport-calls)))
      (setq run
            (chat-agent-start
             (list :provider 'kimi-code
                   :messages (list (chat-agent-test--user-message)))))
      (should (chat-agent-cancel run))
      (should (= cancel-count 2))
      (should (eq (chat-agent-run-state-status run) 'cancelled)))))

;; ------------------------------------------------------------------
;; Step budget reaching the request
;; ------------------------------------------------------------------

(defun chat-agent-test--capturing-transport (responses calls options)
  "Like `chat-agent-test--stub-transport' but also record request options.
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

(defun chat-agent-test--budget-notes (messages)
  "Return the budget reminders present in MESSAGES."
  (cl-remove-if-not
   (lambda (message)
     (string-match-p "\\[step budget\\]" (or (chat-message-content message) "")))
   messages))

(ert-deftest chat-agent-says-nothing-about-a-budget-with-room-to-spare ()
  "No reminder is spent on a step that has plenty of budget left."
  (let ((calls (list nil))
        (chat-agent-budget-disclosure 'nearing))
    (cl-letf (((symbol-function 'chat-llm-request-async)
               (chat-agent-test--stub-transport
                '((:content "done" :raw-request "r" :raw-response "s"))
                calls)))
      (chat-agent-start
       (list :provider 'kimi-code
             :messages (list (chat-agent-test--user-message))
             :max-steps 300
             :on-event #'ignore))
      (should-not (chat-agent-test--budget-notes (car (car calls)))))))

(ert-deftest chat-agent-appends-the-wrap-up-instruction-on-the-final-step ()
  "The last allowed step is told to answer, and told it at the end.

Placing it last is deliberate: a short instruction buried mid-context is
the one the model skips."
  (let ((calls (list nil)))
    (cl-letf (((symbol-function 'chat-llm-request-async)
               (chat-agent-test--stub-transport
                '((:content "done" :raw-request "r" :raw-response "s"))
                calls)))
      (chat-agent-start
       (list :provider 'kimi-code
             :messages (list (chat-agent-test--user-message))
             :max-steps 1
             :on-event #'ignore))
      (let* ((request (car (car calls)))
             (notes (chat-agent-test--budget-notes request)))
        (should (equal (length notes) 1))
        (should (string-match-p "Final step (1 of 1)"
                                (chat-message-content (car notes))))
        (should (eq (car (last request)) (car notes)))))))

(ert-deftest chat-agent-withdraws-tools-on-the-final-step ()
  "Tools are not advertised on the step that has to produce an answer.

Asking a model to stop calling tools is far less reliable than giving it
nothing to call."
  (let ((calls (list nil))
        (options (list nil)))
    (cl-letf (((symbol-function 'chat-llm-request-async)
               (chat-agent-test--capturing-transport
                '((:content "done" :raw-request "r" :raw-response "s"))
                calls options))
              ((symbol-function 'chat-tool-caller-provider-tools)
               (lambda () '((:name "demo")))))
      (chat-agent-start
       (list :provider 'kimi-code
             :messages (list (chat-agent-test--user-message))
             :max-steps 1
             :on-event #'ignore))
      (should-not (plist-get (car (car options)) :tools)))))

(ert-deftest chat-agent-advertises-tools-while-budget-remains ()
  "A step with budget left still gets its tools."
  (let ((calls (list nil))
        (options (list nil)))
    (cl-letf (((symbol-function 'chat-llm-request-async)
               (chat-agent-test--capturing-transport
                '((:content "done" :raw-request "r" :raw-response "s"))
                calls options))
              ((symbol-function 'chat-tool-caller-provider-tools)
               (lambda () '((:name "demo")))))
      (chat-agent-start
       (list :provider 'kimi-code
             :messages (list (chat-agent-test--user-message))
             :max-steps 10
             :on-event #'ignore))
      (should (plist-get (car (car options)) :tools)))))

(ert-deftest chat-agent-refreshes-the-text-tool-contract-every-turn ()
  "The textual menu follows the same execution Session as native tools."
  (let* ((chat-tool-forge--registry (make-hash-table :test 'eq))
         (execution
          (make-chat-session
           :id "dynamic-tool-menu"
           :tool-config
           '(:enabled-tools
             (programming_plan_create programming_plan_transition)
             :advertised-tools (programming_plan_transition))))
         (message
          (make-chat-message
           :id "system-tools" :role :system :content "stale create prompt"
           :timestamp (current-time)
           :metadata '(:tool-system-prompt-base "Base contract")))
         (run (chat-agent--run-create
               :provider 'kimi-code :execution-session execution
               :max-steps 20 :messages (list message))))
    (dolist (id '(programming_plan_create programming_plan_transition))
      (chat-test-register-tool
       (make-chat-forged-tool
        :id id :name (symbol-name id) :language 'elisp
        :compiled-function #'ignore :is-active t)))
    (let* ((refreshed
            (chat-agent--refresh-tool-system-messages run (list message)))
           (content (chat-message-content (car refreshed))))
      (should (string-match-p "A durable plan already exists" content))
      (should (string-match-p
               "Do not call `programming_plan_create` again" content))
      (should (string-match-p "programming_plan_transition" content))
      (should (string-match-p "Run Stage starts as `working`" content))
      (should (string-match-p "run_stage_set" content))
      (should-not (string-match-p "Before the first gated action" content))
      (should (equal (chat-message-content message) "stale create prompt")))))

(ert-deftest chat-agent-open-plan-is-a-bounded-completion-barrier ()
  "A prose answer schedules plan settlement instead of reporting success."
  (chat-test-with-temp-dir
   (let* ((chat-session-directory temp-dir)
          (session (chat-session-create "Plan barrier" 'kimi-code))
          (run (chat-agent--run-create
                :provider 'kimi-code :session session :execution-session session
                :messages (list (chat-agent-test--user-message))
                :step 2 :max-steps 6))
          continued events)
     (chat-work-plan-create
      session "Finish the task"
      '(((id . "verify") (title . "Verify the change")
         (acceptance . "Focused test passes"))))
     (setf (chat-agent-run-state-on-event run)
           (lambda (event) (push event events)))
     (cl-letf (((symbol-function 'chat-agent--turn)
                (lambda (seen) (setq continued seen))))
       (chat-agent--finish-or-finalize-work-plan run))
     (should (eq continued run))
     (should-not (chat-agent-run-state-done run))
     (should (= 1 (chat-agent-run-state-work-plan-finalization-attempts run)))
     (let ((message (car (last (chat-agent-run-state-messages run)))))
       (should (plist-get (chat-message-metadata message)
                          :work-plan-finalization))
       (should (string-match-p "Plan .* revision 1 is still active"
                               (chat-message-content message)))
       (should (string-match-p "Do not create another plan"
                               (chat-message-content message))))
     (should (seq-some
              (lambda (event)
                (and (eq (plist-get event :type) 'work-plan-finalization)
                     (eq (plist-get event :action) 'retry)))
              events)))))

(ert-deftest chat-agent-open-plan-stops-when-no-tool-turn-remains ()
  "The final no-tools step cannot pretend an active plan was completed."
  (chat-test-with-temp-dir
   (let* ((chat-session-directory temp-dir)
          (session (chat-session-create "Plan budget" 'kimi-code))
          (run (chat-agent--run-create
                :provider 'kimi-code :session session :execution-session session
                :messages (list (chat-agent-test--user-message))
                :step 4 :max-steps 5)))
     (chat-work-plan-create
      session "Finish the task"
      '(((id . "verify") (title . "Verify")
         (acceptance . "Test passes"))))
     (chat-agent--finish-or-finalize-work-plan run)
     (should (chat-agent-run-state-done run))
     (should (eq (chat-agent-run-state-status run) 'stopped))
     (should (eq (chat-agent-run-state-reason run) 'active-plan-unclosed)))))

(ert-deftest chat-agent-blocked-plan-stops-with-its-real-reason ()
  "A blocked plan is a truthful stop, not a completed Agent run."
  (chat-test-with-temp-dir
   (let* ((chat-session-directory temp-dir)
          (session (chat-session-create "Blocked plan" 'kimi-code))
          (run (chat-agent--run-create
                :provider 'kimi-code :session session :execution-session session
                :messages (list (chat-agent-test--user-message))
                :step 2 :max-steps 8))
          plan)
     (setq plan
           (chat-work-plan-create
            session "Finish the task"
            '(((id . "verify") (title . "Verify")
               (acceptance . "Test passes")))))
     (setq plan
           (chat-work-plan-transition-item
            session (chat-work-plan-id plan) (chat-work-plan-revision plan)
            "verify" 'in-progress))
     (chat-work-plan-transition-item
      session (chat-work-plan-id plan) (chat-work-plan-revision plan)
      "verify" 'blocked :blocker-reason "Dependency unavailable")
     (chat-agent--finish-or-finalize-work-plan run)
     (should (eq (chat-agent-run-state-status run) 'stopped))
     (should (eq (chat-agent-run-state-reason run) 'work-plan-blocked)))))

(ert-deftest chat-agent-terminal-plan-permits-normal-completion ()
  "A completed plan no longer holds the Agent completion barrier open."
  (chat-test-with-temp-dir
   (let* ((chat-session-directory temp-dir)
          (session (chat-session-create "Completed plan" 'kimi-code))
          (run (chat-agent--run-create
                :provider 'kimi-code :session session :execution-session session
                :messages (list (chat-agent-test--user-message))
                :step 2 :max-steps 8))
          (chat-work-plan-evidence-resolver-functions
           (list (lambda (candidate task-id evidence-id)
                   (and (eq candidate session)
                        (null task-id)
                        (equal evidence-id "test:passed")))))
          plan)
     (setq plan
           (chat-work-plan-create
            session "Finish the task"
            '(((id . "verify") (title . "Verify")
               (acceptance . "Test passes")))))
     (setq plan
           (chat-work-plan-transition-item
            session (chat-work-plan-id plan) (chat-work-plan-revision plan)
            "verify" 'in-progress))
     (chat-work-plan-transition-item
      session (chat-work-plan-id plan) (chat-work-plan-revision plan)
      "verify" 'completed :evidence '("test:passed"))
     (chat-agent--finish-or-finalize-work-plan run)
     (should (chat-agent-run-state-done run))
     (should (eq (chat-agent-run-state-status run) 'completed))
     (should-not (chat-agent-run-state-reason run)))))

(ert-deftest chat-agent-refreshes-execution-session-from-durable-state ()
  "Transient policy Sessions cannot overwrite canonical durable state."
  (let* ((session (make-chat-session :id "canonical"))
         (execution (copy-chat-session session))
         (run (chat-agent--run-create
               :session session :execution-session execution)))
    (chat-session-metadata-set execution 'staleOnly "discarded")
    (chat-session-metadata-set session 'activeWorkPlanId "plan-1")
    (chat-agent--synchronize-execution-session run)
    (should (equal (chat-session-metadata-get execution 'activeWorkPlanId)
                   "plan-1"))
    (should-not (chat-session-metadata-get execution 'staleOnly))
    (should (equal (chat-session-metadata-get session 'activeWorkPlanId)
                   "plan-1"))))

(ert-deftest chat-agent-live-tool-path-keeps-created-plan-visible ()
  "A stateful tool's Plan survives the real Agent tool execution path."
  (chat-test-with-temp-dir
   (let* ((chat-session-directory temp-dir)
          (chat-tool-forge--registry (make-hash-table :test 'eq))
          (chat-approval-required-effects nil)
          (session (chat-session-create "Plan state authority" 'kimi-code))
          (execution (copy-chat-session session))
          (events nil)
          (calls (list nil))
          run)
     (setf (chat-session-tool-config execution)
           '(:enabled-tools (create-test-plan)
             :advertised-tools (create-test-plan)))
     (chat-test-register-tool
      (make-chat-forged-tool
       :id 'create-test-plan :name "Create test plan" :language 'elisp
       :compiled-function
       (lambda ()
         (chat-work-plan-create
          chat-tool-caller-current-state-session
          "Finish the task"
          '(((id . "verify") (title . "Verify")
             (acceptance . "Focused test passes"))))
         "created")
       :capability-fields '(plan)
       :is-active t :usage-count 0))
     (cl-letf (((symbol-function 'chat-llm-request-async)
                (chat-agent-test--stub-transport
                 '((:content "" :tool-calls
                             ((:id "plan-1" :name "create-test-plan"
                               :arguments nil)))
                   (:content "done"))
                 calls)))
       (setq run
             (chat-agent-start
              (list :provider 'kimi-code :session session
                    :execution-session execution
                    :messages (list (chat-agent-test--user-message))
                    :max-steps 3
                    :on-event (lambda (event) (push event events))))))
     (ert-info ((format "status=%S reason=%S results=%S events=%S"
                        (chat-agent-run-state-status run)
                        (chat-agent-run-state-reason run)
                        (chat-agent-run-state-tool-results run) events))
       (should (chat-work-plan-recover-current session))
       (should (chat-work-plan-recover-current execution))
       (should (eq (chat-agent-run-state-status run) 'stopped))
       (should (eq (chat-agent-run-state-reason run) 'active-plan-unclosed))
       (should
        (seq-some
         (lambda (event)
           (and (eq (plist-get event :type) 'work-plan-finalization)
                (eq (plist-get event :action) 'stopped)))
         events))))))

(ert-deftest chat-agent-reminder-does-not-persist-into-the-transcript ()
  "A reminder describes one step and must not accumulate in the run.

Storing it would repeat a stale count in every later request and leave
budget chatter in the saved history."
  (let ((calls (list nil))
        run)
    (cl-letf (((symbol-function 'chat-llm-request-async)
               (chat-agent-test--stub-transport
                '((:content "done" :raw-request "r" :raw-response "s"))
                calls)))
      (setq run (chat-agent-start
                 (list :provider 'kimi-code
                       :messages (list (chat-agent-test--user-message))
                       :max-steps 1
                       :on-event #'ignore)))
      (should (chat-agent-test--budget-notes (car (car calls))))
      (should-not (chat-agent-test--budget-notes
                   (chat-agent-run-state-messages run))))))

(ert-deftest chat-agent-rebuilds-scoped-context-without-persisting-projections ()
  "Rules and notes survive reload but request projections stay ephemeral."
  (chat-test-with-temp-dir
   (let* ((chat-work-context-directory (expand-file-name "context/" temp-dir))
          (chat-work-context--stores (make-hash-table :test 'equal))
          (session (make-chat-session :id "context-session" :model-id 'kimi-code))
          (instruction
           (chat-context-fragment-create
            :id "rule-1" :kind 'instruction :authority 'project
            :source-kind 'agents-file :source-id "AGENTS.md"
            :scope 'directory :scope-id temp-dir :priority 1
            :residency 'protected :budget-policy 'preserve
            :payload "Keep the table aligned." :status 'active))
          (calls (list nil))
          run)
     (chat-session-set-working-directory session temp-dir)
     (chat-work-note-upsert
      "context-session" "next-step" "Run the focused tests."
      :kind 'next-step :scope 'session :source-id "turn:1")
     ;; Simulate a fresh Emacs process: durable bytes, not the process cache,
     ;; are the source used for the request.
     (clrhash chat-work-context--stores)
     (cl-letf (((symbol-function 'chat-llm-request-async)
                (chat-agent-test--stub-transport '((:content "done")) calls)))
       (setq run
             (chat-agent-start
              (list :provider 'kimi-code :session session
                    :messages (list (chat-agent-test--user-message))
                    :project-root temp-dir :context-target-path temp-dir
                    :context-fragments (list instruction)))))
     (let* ((sent (car (car calls)))
            (context-messages
             (seq-filter
              (lambda (message)
                (plist-get (chat-message-metadata message) :ephemeral))
              sent)))
       (should (= (length context-messages) 3))
       (should (seq-some
                (lambda (message)
                  (string-match-p "Keep the table aligned"
                                  (chat-message-content message)))
                context-messages))
       (should (seq-some
                (lambda (message)
                  (string-match-p "Run the focused tests"
                                  (chat-message-content message)))
                context-messages))
       (should-not
        (seq-some
         (lambda (message)
           (plist-get (chat-message-metadata message) :ephemeral))
         (chat-agent-run-state-messages run)))
       (let ((fragments
              (chat-context-bundle-fragments
               (chat-agent-run-state-last-context-bundle run))))
         (should (= (length fragments) 3))
         (should (seq-find
                  (lambda (fragment)
                    (eq 'session-runtime
                        (chat-context-fragment-source-kind fragment)))
                  fragments)))))))

(ert-deftest chat-agent-projects-goal-separately-from-plan-and-notes ()
  "A selected Goal remains a protected request fragment across turns."
  (chat-test-with-temp-dir
   (let* ((chat-work-context-directory (expand-file-name "context/" temp-dir))
          (chat-work-context--stores (make-hash-table :test 'equal))
          (session (make-chat-session :id "goal-context-session"
                                      :model-id 'kimi-code))
          (calls (list nil))
          run)
     (chat-session-set-working-directory session temp-dir)
     (chat-goal-create
      session "Finish the cross-turn Goal"
      '(((id . "verified") (title . "Verification passes")))
      "The required verification evidence is known")
     (chat-work-note-upsert
      "goal-context-session" "next-step" "Run focused tests."
      :kind 'next-step :scope 'session :source-id "turn:1")
     (cl-letf (((symbol-function 'chat-llm-request-async)
                (chat-agent-test--stub-transport '((:content "done")) calls)))
       (setq run
             (chat-agent-start
              (list :provider 'kimi-code :session session
                    :messages (list (chat-agent-test--user-message))
                    :project-root temp-dir :context-target-path temp-dir))))
     (let* ((fragments
             (chat-context-bundle-fragments
              (chat-agent-run-state-last-context-bundle run)))
            (goal-fragment
             (seq-find (lambda (fragment)
                         (eq (chat-context-fragment-source-kind fragment) 'goal))
                       fragments)))
       (should (= 3 (length fragments)))
       (should goal-fragment)
       (should (seq-find
                (lambda (fragment)
                  (eq 'session-runtime
                      (chat-context-fragment-source-kind fragment)))
                fragments))
       (should (eq 'protected
                   (chat-context-fragment-residency goal-fragment)))
       (should (string-match-p "Finish the cross-turn Goal"
                               (chat-context-fragment-payload goal-fragment)))
       (should (= 1 (chat-agent-run-state-goal-projection-revision run)))))))

(ert-deftest chat-agent-runs-with-an-unlimited-budget ()
  "An unlimited ceiling is a symbol, and the loop must not compare it as a number."
  (let ((calls (list nil))
        (events nil))
    (cl-letf (((symbol-function 'chat-llm-request-async)
               (chat-agent-test--stub-transport
                '((:content "done" :raw-request "r" :raw-response "s"))
                calls)))
      (chat-agent-start
       (list :provider 'kimi-code
             :messages (list (chat-agent-test--user-message))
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

(defun chat-agent-test--appended (events)
  "Return the messages EVENTS appended, in order."
  (delq nil (mapcar (lambda (event)
                      (and (eq (plist-get event :type) 'message-appended)
                           (plist-get event :message)))
                    events)))

(ert-deftest chat-agent-stamps-a-final-answer-as-final ()
  "A reply with no tool calls ends the run, so it is the answer."
  (let ((calls (list nil))
        (events nil))
    (cl-letf (((symbol-function 'chat-llm-request-async)
               (chat-agent-test--stub-transport
                '((:content "最终回答" :raw-request "r" :raw-response "s"))
                calls)))
      (chat-agent-start
       (list :provider 'kimi-code
             :messages (list (chat-agent-test--user-message))
             :on-event (lambda (event) (setq events (append events (list event))))))
      (let ((message (car (chat-agent-test--appended events))))
        (should message)
        (should (eq (chat-transcript-category message) 'ai-final))
        (should (= (chat-transcript-step message) 1))
        (should (chat-message-timestamp message))))))

(ert-deftest chat-agent-stamps-a-step-that-calls-tools-as-progress ()
  "A reply carrying tool calls is a step of the turn, not its answer."
  (let ((chat-tool-forge--registry (make-hash-table :test 'eq))
        (exec-counter (list 0))
        (calls (list nil))
        (events nil))
    (chat-agent-test--register-demo-tool exec-counter)
    (cl-letf (((symbol-function 'chat-llm-request-async)
               (chat-agent-test--stub-transport
                (list (list :content chat-agent-test--tool-call-mdp
                            :raw-request "r" :raw-response "s")
                      (list :content "最终回答"
                            :raw-request "r2" :raw-response "s2"))
                calls)))
      (chat-agent-start
       (list :provider 'kimi-code
             :messages (list (chat-agent-test--user-message))
             :on-event (lambda (event) (setq events (append events (list event))))))
      (let* ((messages (chat-agent-test--appended events))
             (first-step (car messages))
             (tool-message (seq-find (lambda (m)
                                       (eq (chat-message-role m) :tool))
                                     messages))
             (answer (car (last messages))))
        (should (eq (chat-transcript-category first-step) 'ai-progress))
        (should (eq (chat-transcript-work first-step) 'message))
        (should tool-message)
        (should (eq (chat-transcript-category tool-message) 'ai-progress))
        (should (eq (chat-transcript-work tool-message) 'tool-result))
        (should (eq (chat-transcript-category answer) 'ai-final))
        ;; Two requests, so two steps, and they are numbered apart.
        (should (= (chat-transcript-step first-step) 1))
        (should (= (chat-transcript-step answer) 2))))))

(ert-deftest chat-agent-keeps-one-turn-number-for-the-whole-run ()
  "Incorporation adds a user message mid-run; the turn must not advance.

The number is counted from the session's user messages, so recounting
after a incorporate would file the rest of this turn under the next one."
  (let* ((session (chat-session-create "stamp" 'kimi-code))
         (run (chat-agent--run-create :session session)))
    (chat-session-add-message
     session (make-chat-message :id "u1" :role :user :content "one"
                                :timestamp (current-time)))
    (should (= (chat-agent--turn-number run) 1))
    (chat-session-add-message
     session (make-chat-message :id "u2" :role :user :content "incorporated"
                                :timestamp (current-time)))
    (should (= (chat-agent--turn-number run) 1))))

(ert-deftest chat-agent-numbers-the-second-turn-second ()
  "A fresh run over a session with one exchange answers turn two."
  (let ((session (chat-session-create "stamp" 'kimi-code)))
    (dolist (id '("u1" "u2"))
      (chat-session-add-message
       session (make-chat-message :id id :role :user :content id
                                  :timestamp (current-time))))
    (should (= (chat-agent--turn-number
                (chat-agent--run-create :session session))
               2))))

(ert-deftest chat-agent-puts-reasoning-on-the-step-that-produced-it ()
  "Reasoning belongs to its step, so no request path can send it back."
  (let ((calls (list nil))
        (events nil))
    (cl-letf (((symbol-function 'chat-llm-request-async)
               (chat-agent-test--stub-transport
                '((:content "答案" :reasoning "先想一想"
                            :raw-request "r" :raw-response "s"))
                calls)))
      (chat-agent-start
       (list :provider 'kimi-code
             :messages (list (chat-agent-test--user-message))
             :on-event (lambda (event) (setq events (append events (list event))))))
      (let ((message (car (chat-agent-test--appended events))))
        (should (equal (chat-transcript-reasoning message) "先想一想"))
        ;; On the metadata, not in the content the next request would carry.
        (should (equal (chat-message-content message) "答案"))))))

;;; Stream accumulation

(defun chat-agent-test--publish-all (pieces)
  "Feed PIECES through an accumulator, returning (DELTAS . ALL)."
  (let ((text (chat-agent--stream-text-create))
        (deltas nil))
    (dolist (piece pieces)
      (when (chat-agent--stream-add text piece)
        (push (car (chat-agent--stream-publish text)) deltas)))
    ;; The tail that never reached the threshold, which the end of a run
    ;; flushes and which the deltas would otherwise be missing.
    (let ((tail (car (chat-agent--stream-publish text))))
      (unless (string-empty-p tail)
        (push tail deltas)))
    (cons (nreverse deltas) (chat-agent-stream-text-published text))))

(ert-deftest chat-agent-a-held-back-piece-still-arrives ()
  "Holding pieces back is only allowed if none of them are lost.

The accumulator publishes less often as a reply grows, so the reply that
stops arriving before the next publication is the one that would silently
lose its tail."
  (let ((chat-agent-stream-publish-fraction 8)
        (text (chat-agent--stream-text-create)))
    ;; Long enough that the last pieces cannot reach the threshold.
    (dotimes (_ 400)
      (when (chat-agent--stream-add text "0123456789")
        (chat-agent--stream-publish text)))
    (should (equal (chat-agent--stream-all text)
                   (mapconcat #'identity (make-list 400 "0123456789") "")))))

(ert-deftest chat-agent-a-short-reply-publishes-every-piece ()
  "Backing off must not cost a normal-length reply its smooth arrival."
  (let* ((chat-agent-stream-publish-fraction 8)
         (pieces (make-list 4 "word "))
         (published (chat-agent-test--publish-all pieces)))
    (should (equal (car published) pieces))
    (should (equal (cdr published) "word word word word "))))

(ert-deftest chat-agent-a-long-reply-is-not-copied-once-per-piece ()
  "The reply that cost 165 times its own size to accumulate.

Measured on the longest reply in a real log -- 340 pieces, 321KB -- the
`(concat all piece)' accumulator allocated 52MB, half a collection
threshold spent on one reply.  Publishing has to fall well short of once
per piece for that to stop being true."
  (let* ((chat-agent-stream-publish-fraction 8)
         (pieces (make-list 340 (make-string 967 ?x)))
         (published (chat-agent-test--publish-all pieces)))
    (should (< (length (car published)) 60))
    ;; Fewer, larger steps, carrying exactly what arrived.
    (should (equal (mapconcat #'identity (car published) "")
                   (cdr published)))
    (should (= (length (cdr published)) (* 340 967)))))

(ert-deftest chat-agent-publishing-every-piece-remains-available ()
  "The back-off is a default, not a decision taken away from the reader."
  (let* ((chat-agent-stream-publish-fraction 0)
         (pieces (make-list 50 "0123456789"))
         (published (chat-agent-test--publish-all pieces)))
    (should (= (length (car published)) 50))))

(ert-deftest chat-agent-checkpoint-ownership-requires-tool-success ()
  "Denied results never claim file ownership; successful results do."
  (dolist (case '(("Denied: policy refused" . 0)
                  ("written" . 1)))
    (let ((classify (symbol-function 'chat-agent--progress-tool-kind))
          (chat-tool-forge--registry (make-hash-table :test 'eq))
          (session (make-chat-session :id "checkpoint-agent"
                                      :name "Checkpoint agent"
                                      :model-id 'kimi-code))
          (calls (list nil))
          (before-count 0)
          (complete-count 0)
          (progress-count 0)
          observed-status
          (tool-result (car case)))
      (chat-agent-test--register-demo-tool (list 0))
      (cl-letf (((symbol-function 'chat-llm-request-async)
                 (chat-agent-test--stub-transport
                  (list (list :content chat-agent-test--tool-call-mdp)
                        '(:content "done"))
                  calls))
                ((symbol-function 'chat-checkpoint-before-tool)
                 (lambda (&rest _args) (cl-incf before-count)))
                ((symbol-function 'chat-checkpoint-complete-tool)
                 (lambda (&rest _args) (cl-incf complete-count)))
                ((symbol-function 'chat-checkpoint-tool-change-status)
                 (lambda (&rest _args)
                   (cl-incf progress-count)
                   'changed))
                ((symbol-function 'chat-agent--progress-tool-kind)
                 (lambda (call failed status)
                   (push status observed-status)
                   (funcall classify call failed status)))
                ((symbol-function 'chat-tool-caller-execute-async)
                 (lambda (_call _session _observer success _error
                          &optional _context _state-session)
                   (funcall success tool-result)
                   'done)))
        (chat-agent-start
         (list :provider 'kimi-code
               :session session
               :messages (list (chat-agent-test--user-message)))))
      (should (= before-count 1))
      (should (= complete-count (cdr case)))
      (should (= progress-count (cdr case)))
      (should (equal observed-status
                     (list (if (zerop (cdr case)) 'untracked 'changed)))))))

(ert-deftest chat-agent-plan-mode-refuses-write-before-plan-and-checkpoint-gates ()
  "Plan Mode is an execution boundary even when a work-plan item is active."
  (chat-test-with-temp-dir
   (let ((chat-tool-forge--registry (make-hash-table :test 'eq))
         (chat-approval-required-effects nil)
         (session (chat-session-create "Read-only planning" 'kimi-code))
         (calls (list nil))
         (executions 0)
         run)
     (chat-session-metadata-set session 'code-enabled t)
     (chat-work-plan-create
      session "Plan"
      '(((id . "change") (title . "Change")
         (acceptance . "Focused test passes"))))
     (let ((plan (chat-work-plan-current session)))
       (chat-work-plan-transition-item
        session (chat-work-plan-id plan) (chat-work-plan-revision plan)
        "change" 'in-progress))
     (chat-plan-mode-enter session)
     (chat-test-register-tool
      (make-chat-forged-tool
       :id 'mutating-demo :name "Mutating Demo" :language 'elisp
       :effects '(write)
       :compiled-function (lambda () (cl-incf executions) "changed")
       :is-active t :usage-count 0))
     (cl-letf (((symbol-function 'chat-llm-request-async)
                (chat-agent-test--stub-transport
                 '((:content "" :tool-calls
                             ((:id "write-1" :name "mutating-demo"
                               :arguments nil)))
                   (:content "I will keep researching."))
                 calls)))
       (setq run
             (chat-agent-start
              (list :provider 'kimi-code :session session
                    :messages (list (chat-agent-test--user-message))
                    :max-steps 2))))
     (should (= executions 0))
     (let ((tool-result
            (seq-find (lambda (message)
                        (eq :tool (chat-message-role message)))
                      (cadr (car calls)))))
       (should tool-result)
       (should (string-match-p "Plan Mode is read-only"
                               (chat-message-content tool-result))))
     (should
      (seq-some
       (lambda (message)
         (and (plist-get (chat-message-metadata message) :ephemeral)
              (string-match-p "read-only research boundary"
                              (chat-message-content message))))
       (car (car calls)))))))

(ert-deftest chat-agent-active-plan-allows-write-and-projects-active-slice ()
  "An active plan admits the write and appears only in request context."
  (chat-test-with-temp-dir
   (let ((chat-tool-forge--registry (make-hash-table :test 'eq))
         (chat-approval-required-effects nil)
         (session (chat-session-create "Planned write" 'kimi-code))
         (calls (list nil))
         (executions 0)
         run)
     (chat-session-metadata-set session 'code-enabled t)
     (chat-work-plan-create
      session "Make the requested change"
      '(((id . "change") (title . "Change behavior")
         (acceptance . "Focused test passes"))))
     (let ((plan (chat-work-plan-current session)))
       (chat-work-plan-transition-item
        session (chat-work-plan-id plan) (chat-work-plan-revision plan)
        "change" 'in-progress))
     (chat-test-register-tool
      (make-chat-forged-tool
       :id 'mutating-demo :name "Mutating Demo" :language 'elisp
       :effects '(write)
       :compiled-function (lambda () (cl-incf executions) "changed")
       :is-active t :usage-count 0))
     (cl-letf (((symbol-function 'chat-llm-request-async)
                (chat-agent-test--stub-transport
                 '((:content "" :tool-calls
                             ((:id "write-1" :name "mutating-demo"
                               :arguments nil)))
                   (:content "done"))
                 calls)))
       (setq run
             (chat-agent-start
              (list :provider 'kimi-code :session session
                    :messages (list (chat-agent-test--user-message))
                    :max-steps 2)))
       (should-not
        (seq-some
         (lambda (message)
           (plist-get (chat-message-metadata message) :ephemeral))
         (chat-agent-run-state-messages run))))
     (ert-info ((format "calls=%S results=%S status=%S reason=%S"
                        (car calls) (chat-agent-run-state-tool-results run)
                        (chat-agent-run-state-status run)
                        (chat-agent-run-state-reason run)))
       (should (= executions 1)))
     (should
      (seq-some
       (lambda (message)
         (and (plist-get (chat-message-metadata message) :ephemeral)
              (string-match-p "Current item 1/1: Change behavior"
                              (chat-message-content message))))
       (car (car calls)))))))

(provide 'test-chat-agent)
;;; test-chat-agent.el ends here
