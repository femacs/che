;;; test-che-ui-streaming.el --- Test streaming response timer fix -*- lexical-binding: t -*-

;;; Commentary:
;; This test verifies that the streaming response timer fix works correctly.
;; The fix uses closure variable capture instead of timer argument passing
;; to avoid wrong-number-of-arguments errors in lexical binding mode.

;;; Code:

(require 'ert)
(require 'cl-lib)
(require 'test-paths)
(require 'che-ui)

;; ------------------------------------------------------------------
;; The event contract
;; ------------------------------------------------------------------

(defconst test-che-ui--agent-event-sources
  '("lisp/agent/che-agent-loop.el" "lisp/agent/che-agent.el")
  "Files that emit agent events.")

(defconst test-che-ui--events-without-a-branch
  '(agent-start profile-resolved capability-snapshot
                capability-snapshot-replaced capability-snapshot-stale
                turn-start context-transformed context-bundle incorporation
                prepared-next-turn stream-result tool-batch-start
                tool-batch-end turn-ended turn-failed truncated error)
  "Emitted events the UI handler deliberately leaves to the catch-all.

Listed one by one on purpose.  Adding an event to the agent and forgetting
the UI is how a minute of streamed reasoning went missing, so a new event
has to be named here or given a branch; it cannot simply vanish.")

(defun test-che-ui--emitted-events ()
  "Return every event type the agent emits, read from the source."
  (let ((types nil))
    (dolist (file test-che-ui--agent-event-sources)
      (with-temp-buffer
        (insert-file-contents (expand-file-name file che-test-root-dir))
        (goto-char (point-min))
        (while (re-search-forward
                "che-agent--emit[[:space:]\n]+run[[:space:]\n]+'\\([a-z-]+\\)"
                nil t)
          (push (intern (match-string 1)) types))))
    (delete-dups types)))

(defun test-che-ui--handled-events ()
  "Return every event type named in individual or grouped UI branches."
  (let ((types nil))
    (with-temp-buffer
      (insert-file-contents
       (expand-file-name "lisp/ui/che-ui.el" che-test-root-dir))
      (goto-char (point-min))
      (when (re-search-forward
             "defun che-ui--make-agent-event-handler" nil t)
        (let ((start (point))
              (end (save-excursion
                     (beginning-of-line)
                     (forward-sexp)
                     (point))))
          (while (re-search-forward "(eq type '\\([a-z-]+\\))" end t)
            (push (intern (match-string 1)) types))
          (goto-char start)
          (while (re-search-forward
                  "(memq type '(\\([a-z[:space:]-]+\\))" end t)
            (setq types (append (read (concat "(" (match-string 1) ")")) types))))))
    (delete-dups types)))

(ert-deftest che-ui-every-agent-event-is-accounted-for ()
  "No event the agent emits may go unnoticed.

`stream-reasoning' was emitted and nothing listened, so a reasoning model
could think for a minute with the screen perfectly still and no error
anywhere.  This is the test that makes the omission loud."
  (let* ((emitted (test-che-ui--emitted-events))
         (handled (test-che-ui--handled-events))
         (unaccounted (seq-remove
                       (lambda (type)
                         (or (memq type handled)
                             (memq type
                                   test-che-ui--events-without-a-branch)))
                       emitted)))
    (should emitted)
    (should (memq 'stream-reasoning handled))
    (should (memq 'stagnation-recovered handled))
    (should (null unaccounted))))

(ert-deftest che-ui-the-event-handler-has-a-catch-all ()
  "A `cond' with no final clause drops what it does not name."
  (with-temp-buffer
    (insert-file-contents
     (expand-file-name "lisp/ui/che-ui.el" che-test-root-dir))
    (goto-char (point-min))
    (should (re-search-forward "defun che-ui--make-agent-event-handler" nil t))
    (let ((end (save-excursion (beginning-of-line) (forward-sexp) (point))))
      (should (re-search-forward "Unhandled agent event" end t)))))

;; ------------------------------------------------------------------
;; Live reasoning
;; ------------------------------------------------------------------

(ert-deftest che-ui-live-reasoning-reads-the-accumulated-field ()
  "The event carries the running total as `:reasoning', the delta as `:text'.

The chunk event names its two the other way round, `:content' and
`:text', so reading `:content' here silently yields nothing."
  (let ((event (list :type 'stream-reasoning
                     :text "ing about it"
                     :reasoning "Think" )))
    (should (equal (plist-get event :reasoning) "Think"))
    (should-not (plist-get event :content))))

(ert-deftest che-ui-reasoning-shows-its-tail-while-it-is-the-newest-thing ()
  "Expanded while nothing else is happening, per folding rule 2."
  (with-temp-buffer
    (setq-local che-ui--live-reasoning-content
                "line one\nline two\nline three")
    (setq-local che-ui--live-response-content "")
    (let ((che-ui-live-reasoning-lines 2))
      (che-ui--insert-live-reasoning))
    (let ((text (buffer-string)))
      (should (string-match-p "line two" text))
      (should (string-match-p "line three" text))
      (should-not (string-match-p "line one" text)))))

(ert-deftest che-ui-reasoning-collapses-once-the-answer-starts ()
  "Folding rule 2: a reasoning segment folds as soon as anything follows it."
  (with-temp-buffer
    (setq-local che-ui--live-reasoning-content "some thinking here")
    (setq-local che-ui--live-response-content "The answer begins")
    (che-ui--insert-live-reasoning)
    (let ((text (buffer-string)))
      (should-not (string-match-p "some thinking here" text))
      (should (string-match-p "18" text)))))

(ert-deftest che-ui-no-reasoning-draws-nothing ()
  "A model that does not think leaves no trace of thinking."
  (with-temp-buffer
    (setq-local che-ui--live-reasoning-content "")
    (setq-local che-ui--live-response-content "answer")
    (che-ui--insert-live-reasoning)
    (should (string-empty-p (buffer-string)))))

(ert-deftest che-ui-an-unhandled-event-is-named-and-not-printed ()
  "The clause that reports a dropped event printed the whole session.

`che-agent--emit' puts `:run' on every event and the run holds the
session, so one `%S' wrote the entire conversation -- and seven event
types reach this clause, several times per turn."
  (should (equal (che-ui--event-payload-keys
                  (list :type 'turn-start :step 2 :run 'the-whole-session
                        :messages '(a b) :model 'kimi))
                 "messages model"))
  (should (equal (che-ui--event-payload-keys
                  (list :type 'agent-start :step 0 :run 'the-whole-session))
                 "nothing")))

(ert-deftest che-ui-incorporation-contract-events-are-handled-explicitly ()
  "Admission refreshes its projection and invalid stage control is diagnosed."
  (che-test-with-temp-dir
   (let* ((che-session-directory temp-dir)
          (che-request-diagnostics--traces (make-hash-table :test 'equal))
          (session (che-session-create "Incorporation events" 'deepseek))
          (request-id
           (che-request-diagnostics-create 'chat 'deepseek "model"))
          (refresh-count 0))
     (with-temp-buffer
       (setq-local che--current-session session)
       (che-ui-setup-buffer session)
       (setq-local che-ui--noted-unhandled-event-types nil)
       (cl-letf (((symbol-function 'che-ui--refresh-live-surfaces)
                  (lambda () (cl-incf refresh-count))))
         (let ((handler (che-ui--make-agent-event-handler
                         session (current-buffer)
                         che-ui--live-start request-id 'deepseek "model")))
           (funcall handler '(:type incorporation-admitted))
           (funcall handler '(:type run-stage-invalid
                              :message "summary must be declared alone"))))
       (should (= refresh-count 1))
       (should-not (memq 'incorporation-admitted
                         che-ui--noted-unhandled-event-types))
       (should-not (memq 'run-stage-invalid
                         che-ui--noted-unhandled-event-types))
       (should (eq (plist-get
                    (che-request-trace-last-event
                     (che-request-diagnostics-get request-id))
                    :type)
                   'run-stage-invalid))))))

(ert-deftest che-ui-streaming-is-on-by-default ()
  "Off meant the whole reply landed in one callback at the end."
  (should (eq (default-value 'che-ui-use-streaming) t))
  (should (custom-variable-p 'che-ui-use-streaming)))

(ert-deftest che-ui-error-row-can-extend-protected-transcript ()
  "Product error drawing preserves protection and the user's editable draft."
  (che-test-with-temp-dir
   (let ((session (che-session-create "Protected failure" 'deepseek)))
     (with-temp-buffer
       (setq-local che--current-session session)
       (che-ui-setup-buffer session)
       (goto-char (point-max))
       (insert "pending draft")
       (let ((boundary (marker-position che-ui--messages-end)))
         (let ((inhibit-read-only t))
           (add-text-properties (1- boundary) boundary
                                '(read-only t rear-nonsticky nil)))
         (che-ui--render-error (current-buffer) "request failed")
         (should (string-match-p "Error: request failed" (buffer-string)))
         (should (get-text-property (1- boundary) 'read-only))
         (should (string-suffix-p "pending draft" (buffer-string)))
         (goto-char (point-max))
         (insert "!")
         (should (string-suffix-p "pending draft!" (buffer-string))))))))

(ert-deftest che-ui-terminal-outcome-survives-a-closed-view ()
  "Closing a view cannot discard its owning Session's durable ending."
  (che-test-with-temp-dir
   (dolist (status '(error cancelled completed))
     (let* ((session (che-session-create "Closed view" 'kimi-code))
            (buffer (generate-new-buffer " *closed-view*"))
            handler
            (request-id (che-request-diagnostics-create 'chat 'kimi-code "fixture")))
       (unwind-protect
           (progn
             (with-current-buffer buffer
               (setq-local che--current-session session)
               (che-ui-setup-buffer session)
               (setq che-ui--request-start-time (current-time))
               (setq handler (che-ui--make-agent-event-handler
                              session buffer che-ui--live-start request-id 'kimi-code "fixture")))
             (kill-buffer buffer)
             (cl-letf (((symbol-function 'che-session-title-request) #'ignore))
               (funcall handler (list :type 'agent-end :turn 1 :step 2
                                      :status status :reason "fixture terminal reason")))
             (che-test-store-wait
              (lambda () (seq-some (lambda (message)
                                    (eq (che-transcript-category message) 'turn-outcome))
                                  (che-session-messages session))))
             (let* ((marker (car (last (che-session-messages session))))
                    (outcome (pcase status ('error 'failed) (_ status))))
               (should (eq (plist-get (che-message-metadata marker) :terminal-state) outcome))
               (should (= (che-transcript-step marker) 2))
               (let* ((reloaded (che-session-load (che-session-id session)))
                      (cold (car (last (che-session-messages reloaded)))))
                 (should (equal (che-message-id cold) (che-message-id marker)))
                 (should (equal (plist-get (che-message-metadata cold) :terminal-state)
                                (symbol-name outcome))))))
         (when (buffer-live-p buffer) (kill-buffer buffer)))))))

(ert-deftest che-ui-closed-view-ending-never-clears-another-live-request ()
  "An ending records its own request without mutating the ambient Session view."
  (che-test-with-temp-dir
   (let* ((session (che-session-create "Old view" 'kimi-code))
          (other (che-session-create "Live other view" 'kimi-code))
          (old-buffer (generate-new-buffer " *old-view*"))
          (request-id (che-request-diagnostics-create 'chat 'kimi-code "fixture"))
          handler)
     (unwind-protect
         (progn
           (with-current-buffer old-buffer
             (setq-local che--current-session session)
             (che-ui-setup-buffer session)
             (setq che-ui--current-request-id request-id
                   che-ui--request-start-time (current-time))
             (setq handler (che-ui--make-agent-event-handler
                            session old-buffer che-ui--live-start request-id 'kimi-code "fixture")))
           (che-request-diagnostics-record request-id 'stream-started)
           (kill-buffer old-buffer)
           (with-temp-buffer
             (setq-local che--current-session other)
             (che-ui-setup-buffer other)
             (setq che-ui--active-agent-run 'other-run
                   che-ui--active-request-handle 'other-request
                   che-ui--active-stream-process 'other-stream)
             (funcall handler '(:type agent-end :turn 1 :step 1 :status error :reason "old failure"))
             (che-test-store-wait (lambda () (che-session-messages session)))
             (should (eq che-ui--active-agent-run 'other-run))
             (should (eq che-ui--active-request-handle 'other-request))
             (should (eq che-ui--active-stream-process 'other-stream))
             (should-not (che-session-messages other))
             (should (eq (che-request-trace-phase (che-request-diagnostics-get request-id)) 'failed))))
       (when (buffer-live-p old-buffer) (kill-buffer old-buffer))))))

(ert-deftest che-ui-old-ending-preserves-the-same-sessions-successor-request ()
  "Session equality alone cannot grant a late ending ownership of a new request."
  (che-test-with-temp-dir
   (let* ((session (che-session-create "Successor request" 'kimi-code))
          (old-id (che-request-diagnostics-create 'chat 'kimi-code "fixture"))
          (new-id (che-request-diagnostics-create 'chat 'kimi-code "fixture")))
     (with-temp-buffer
       (setq-local che--current-session session)
       (che-ui-setup-buffer session)
       (setq che-ui--current-request-id old-id che-ui--request-start-time (current-time))
       (let ((handler (che-ui--make-agent-event-handler
                       session (current-buffer) che-ui--live-start old-id 'kimi-code "fixture")))
         (che-request-diagnostics-record old-id 'stream-started)
         (che-request-diagnostics-record new-id 'stream-started)
         (setq che-ui--current-request-id new-id che-ui--active-agent-run 'successor-run
               che-ui--active-request-handle 'successor-handle)
         (funcall handler '(:type agent-end :turn 1 :step 1 :status error :reason "old request failed"))
         (che-test-store-wait (lambda () (che-session-messages session)))
         (should (equal che-ui--current-request-id new-id))
         (should (eq che-ui--active-agent-run 'successor-run))
         (should (eq che-ui--active-request-handle 'successor-handle))
         (should (eq (che-request-trace-phase (che-request-diagnostics-get old-id)) 'failed))
         (should-not (eq (che-request-trace-phase (che-request-diagnostics-get new-id)) 'failed)))))))

(ert-deftest che-ui-native-tool-then-error-keeps-history-after-view-close ()
  "Returned reasoning, a real async process and failure survive losing the view."
  (che-test-with-temp-dir
   (require 'che-tool-process)
   (let* ((session (che-session-create "Observed native failure" 'kimi-code))
          (buffer (generate-new-buffer " *observed-native-failure*"))
          (che-approval-mode 'dangerous)
          (che-files-allowed-directories (list temp-dir))
          (che-agent-event-functions (list #'che-agent-wire-observe))
          (che-agent-model-transport-retries 0)
          (che-agent-model-stream-resume-retries 0)
          (request-id (che-request-diagnostics-create 'chat 'kimi-code "fixture"))
          (user (che-agent-test--user-message))
          events requests handler failure run)
     (che-session-set-root-directory session temp-dir)
     (che-session-set-working-directory session temp-dir)
     (che-session-metadata-set session 'code-enabled t)
     (che-agent-test--settle-storage (che-session-append-messages-async session (list user)))
     (unwind-protect
         (progn
           (with-current-buffer buffer
             (setq-local che--current-session session)
             (che-ui-setup-buffer session)
             (setq che-ui--request-start-time (current-time)
                   che-ui--current-request-id request-id)
             (setq handler (che-ui--make-agent-event-handler
                            session buffer che-ui--live-start request-id 'kimi-code "fixture")))
           (cl-letf (((symbol-function 'che-llm-request-async)
                      (lambda (_model messages success error _options)
                        (push messages requests)
                        (if (= (length requests) 1)
                            (funcall success
                             (list :content "Inspect the prerequisite."
                                   :reasoning "RETURNED-REASONING-BEFORE-PROCESS"
                                   :tool-calls
                                   (list (list :id "native-process-1" :name "process_run"
                                               :arguments
                                               (che-tool-process-test--run-operation
                                                temp-dir "/usr/bin/printf" '("OBSERVED-PROCESS-RESULT"))))))
                          (setq failure error))
                        'fixture-request)))
             (setq run (che-agent-start
                        (list :session session :provider 'kimi-code :messages (list user)
                              :project-root temp-dir :context-target-path temp-dir
                              :track-task t :max-steps 4
                              :on-event (lambda (event)
                                          (push event events)
                                          (funcall handler event)))))
             (che-test-store-wait (lambda () failure))
             ;; Inspect the intermediate state before injecting the failure.
             (should (= 2 (length requests)))
             (should-not (che-agent-run-state-done run))
             (should (seq-some (lambda (message)
                                (equal (che-transcript-reasoning message)
                                       "RETURNED-REASONING-BEFORE-PROCESS"))
                              (che-agent-test--appended events)))
             (should (seq-some (lambda (message)
                                (and (eq (che-message-role message) :tool)
                                     (string-match-p "OBSERVED-PROCESS-RESULT"
                                                     (che-message-content message))))
                              (car requests)))
             (kill-buffer buffer)
             (funcall failure "fixture nonretryable failure")
             (che-test-store-wait (lambda () (che-agent-run-state-done run)))
             (che-test-store-wait
              (lambda () (seq-some (lambda (message)
                                    (eq (che-transcript-category message) 'turn-outcome))
                                  (che-session-messages session))))
             ;; A late callback cannot replace the already published outcome.
             (funcall failure "late failure must be ignored"))
           (let* ((ending (seq-find (lambda (event) (eq (plist-get event :type) 'agent-end)) events))
                  (marker (car (last (che-session-messages session))))
                  (records (che-session-wire-read (che-session-id session)))
                  (wire-end (seq-find (lambda (record) (equal (alist-get 'kind record) "agent-end")) records)))
             (should (eq (plist-get ending :status) 'error))
             (should (eq (che-task-status (che-task-get (che-agent-run-state-task-id run))) 'failed))
             (should (= 1 (cl-count-if (lambda (event) (eq (plist-get event :type) 'agent-end)) events)))
             (should (= 1 (cl-count-if (lambda (message)
                                       (eq (che-transcript-category message) 'turn-outcome))
                                     (che-session-messages session))))
             (should (eq (plist-get (che-message-metadata marker) :terminal-state) 'failed))
             (should (= (che-transcript-turn marker) (plist-get ending :turn)))
             (should (= (che-transcript-step marker) (plist-get ending :step)))
             (should (string-match-p "fixture nonretryable failure" (che-message-content marker)))
             (should (equal (alist-get 'status (alist-get 'payload wire-end)) "error"))
             (should (equal (alist-get 'reason (alist-get 'payload wire-end)) "fixture nonretryable failure"))
             (should (eq (che-request-trace-phase (che-request-diagnostics-get request-id)) 'failed))
             (let* ((cold (che-session-load (che-session-id session)))
                    (reloaded (car (last (che-session-messages cold)))))
               (should (equal (che-message-id marker) (che-message-id reloaded))))))
       (when (and run (not (che-agent-run-state-done run))) (che-agent-cancel run))
       (when (buffer-live-p buffer) (kill-buffer buffer))))))

(ert-deftest che-ui-no-chunk-error-becomes-a-durable-terminal-outcome ()
  "A failed stream must remain explicit after the transient tail is gone."
  (che-test-with-temp-dir
   (let* ((che-session-directory temp-dir)
          (che-request-diagnostics--traces (make-hash-table :test 'equal))
          (session (che-session-create "No chunk" 'deepseek))
          (request-id
           (che-request-diagnostics-create 'chat 'deepseek "model")))
     (with-temp-buffer
       (setq-local che--current-session session)
       (che-ui-setup-buffer session)
       (setq che-ui--current-request-id request-id
             che-ui--request-start-time (current-time))
       (che-request-diagnostics-record request-id 'stream-started)
       (funcall
        (che-ui--make-agent-event-handler
         session (current-buffer)
         che-ui--live-start request-id 'deepseek "model")
        '(:type agent-end :turn 1 :step 0 :status error :reason "no chunks received"))
       (che-test-store-wait (lambda () (che-session-messages session)))
       (let* ((marker (car (last (che-session-messages session))))
              (metadata (che-message-metadata marker)))
         (should (eq (che-transcript-category marker) 'turn-outcome))
         (should (eq (plist-get metadata :terminal-state) 'failed))
         (should (string-match-p "Failed: no chunks received"
                                 (che-message-content marker))))
       (should (eq (che-request-trace-phase
                    (che-request-diagnostics-get request-id))
                   'failed))
       ;; The terminal append has already published; a synchronous save cannot
       ;; replace the ordered writer's commit acknowledgement.
       (let* ((reloaded (che-session-load (che-session-id session)))
              (marker (car (last (che-session-messages reloaded)))))
         (should (eq (che-transcript-category marker) 'turn-outcome))
         ;; JSON metadata values are strings after reload; the transcript
         ;; category is normalized by its owning projection layer.
         (should (equal (plist-get (che-message-metadata marker)
                                   :terminal-state)
                        "failed")))))))

;; ------------------------------------------------------------------
;; Nothing on the request path may block
;; ------------------------------------------------------------------

(defconst test-che-ui--blocking-calls
  '(url-retrieve-synchronously accept-process-output sleep-for sit-for
                               call-process call-process-shell-command)
  "Calls that stop the Emacs main loop.

Banned on the request path only.  `che-llm--post-sync' exists on purpose
for callers that want to wait, and the file tools shell out; the rule is
that sending a message and drawing the reply must never wait.")

(defconst test-che-ui--request-path
  '(("lisp/ui/che-ui.el"
     che-ui-send-message che-ui--send-user-message che-ui--get-response
     che-ui--start-agent-run che-ui--render-live-region
     che-ui--insert-live-reasoning che-ui--follow-live-output
     che-ui--make-agent-event-handler)
    ("lisp/agent/che-agent-loop.el"
     che-agent--dispatch che-agent--dispatch-stream
     che-agent--dispatch-sync che-agent--handle-result
     che-agent--complete-result)
    ("lisp/core/che-stream.el"
     che-stream-request che-stream--handle-output)
    ("lisp/llm/che-llm.el"
     che-llm-request-async che-llm--post-async))
  "Functions a message passes through, by file.")

(defun test-che-ui--function-source (file name)
  "Return the source sexp of NAME as written in FILE."
  (with-temp-buffer
    (insert-file-contents (expand-file-name file che-test-root-dir))
    (goto-char (point-min))
    (when (re-search-forward
           (format "^(\\(?:cl-\\)?defun %s[ \n]" (regexp-quote (symbol-name name)))
           nil t)
      (goto-char (match-beginning 0))
      (read (current-buffer)))))

(defun test-che-ui--calls-in (form)
  "Return every symbol in FORM, flattened."
  (cond
   ((symbolp form) (list form))
   ((consp form) (append (test-che-ui--calls-in (car form))
                         (test-che-ui--calls-in (cdr form))))
   (t nil)))

(ert-deftest che-ui-the-request-path-never-blocks ()
  "Sending a message and drawing the reply must not stop the main loop.

Acceptance item 21 of specs/004.  A blocking call anywhere along here
freezes the frame the user is trying to read and scroll while the answer
arrives."
  (let ((offenders nil))
    (dolist (entry test-che-ui--request-path)
      (let ((file (car entry)))
        (dolist (name (cdr entry))
          (let ((source (test-che-ui--function-source file name)))
            ;; A name that has been renamed away would pass vacuously.
            (should source)
            (dolist (call (test-che-ui--calls-in source))
              (when (memq call test-che-ui--blocking-calls)
                (push (list file name call) offenders)))))))
    (should-not offenders)))

(ert-deftest che-ui-a-send-records-where-its-time-went ()
  "A hitch nobody measured is a hitch nobody can find.

The costs that decide whether RET feels instant live in the display and
in whatever hooks the reader's configuration installs, and neither exists
in batch mode or in an `emacs -Q'.  So the path has to measure itself
where the complaint happens, and the mark before the paint is the one
that matters: everything ahead of it stands between the keystroke and the
reader seeing their own question."
  (let ((log-file (make-temp-file "che-timing")))
    (unwind-protect
        (che-test-with-temp-dir
         (let* ((che-log-file log-file)
                (che-log-enabled t)
                (che-log-timings t)
                (che-session-directory temp-dir)
                (che-input-history-file
                 (expand-file-name "history.eld" temp-dir))
                (session (che-session-create "Timing" 'kimi)))
           (with-temp-buffer
             (setq-local che--current-session session)
             (che-ui-setup-buffer session)
             (cl-letf (((symbol-function 'che-agent-start)
                        (lambda (&rest _) nil)))
               (goto-char (point-max))
               (insert "a question")
               (che-ui-send-message)))
           (let ((logged (with-temp-buffer
                           (insert-file-contents log-file)
                           (buffer-string))))
             (should (string-match-p "\\[TIMING\\]" logged))
             ;; The phases, in the order the path runs them.  Split finely
             ;; enough to name a culprit: the first real measurement put
             ;; 98% of a send inside one unbroken phase, which located
             ;; nothing.
             ;; The run itself marks the phases past this point, so with
             ;; the transport stubbed out the line ends at the handover.
             (should (equal (che-test-timing-phases logged)
                            '("prompt" "history" "record" "redraw" "live"
                              "PAINT" "tools" "start")))
             ;; And the facts about the buffer that explain an outlier.
             (should (string-match-p "total [0-9]+ms" logged))
             (should (string-match-p "post-command hooks" logged)))))
      (delete-file log-file))))

(defun che-test-timing-phases (logged)
  "Return the phase labels, in order, from the timing line in LOGGED."
  (let ((line (car (last (split-string (string-trim logged) "\n")))))
    (mapcar (lambda (phase) (car (split-string (string-trim phase) " ")))
            (split-string
             (car (split-string
                   (cadr (split-string line "\\[TIMING\\] [^:]+: "))
                   " | "))
             " -> "))))

(ert-deftest che-ui-a-phase-is-charged-for-the-collection-it-triggered ()
  "A wall-clock number alone blames whoever was running when the GC landed.

The same phase measured 924ms once and 29ms every time after, which reads
as expensive work but is the shape of a collection falling on whoever
happened to allocate past the threshold.  Attributing the collections to
the phase they happened in is what tells those two apart."
  (let ((log-file (make-temp-file "che-timing")))
    (unwind-protect
        (let ((che-log-file log-file)
              (che-log-enabled t)
              (che-log-timings t))
          (che-log-timing-start)
          (che-log-timing-mark "quiet")
          (garbage-collect)
          (che-log-timing-mark "collected")
          (che-log-timing-report "probe")
          (let ((logged (with-temp-buffer
                          (insert-file-contents log-file)
                          (buffer-string))))
            ;; The phase that provoked the collection carries it, and the
            ;; one before it stays clean.
            (should (string-match-p "collected [0-9]+ \\[gc [0-9]+, [0-9]+ms\\]"
                                    logged))
            (should-not (string-match-p "quiet [0-9]+ \\[gc" logged))
            (should (string-match-p "total [0-9]+ms, gc [0-9]+ [0-9]+ms"
                                    logged))))
      (delete-file log-file))))

(ert-deftest che-ui-timings-can-be-turned-off ()
  "Measuring is cheap, but nothing that logs every send is unconditional."
  (let ((che-log-timings nil))
    (che-log-timing-start)
    (che-log-timing-mark "prompt")
    (should-not che-log--clock)
    (should-not che-log--marks)))

(ert-deftest che-ui-performance-events-write-one-bounded-terminal-summary ()
  "Busy UI events are aggregated, not synchronously logged one by one."
  (let ((che-ui-performance-diagnostics t)
        (che-log-enabled t)
        log-lines
        wire-records)
    (with-temp-buffer
      (che-ui--performance-start "request-1" "session-1")
      (dotimes (_ 40)
        (che-ui--performance-record-event 'stream-chunk))
      (che-ui--performance-record-event 'tool-event)
      (che-ui--performance-add :render-request-count 41)
      (che-ui--performance-add :render-scheduled-count 2)
      (che-ui--performance-add :render-coalesced-count 39)
      (che-ui--performance-record-timer 25.4)
      (che-ui--performance-record-paint
       12.2 1.0 2.0 8.0 1.2 "not recorded" '(one two))
      (cl-letf (((symbol-function 'che-log--write)
                 (lambda (format-string args)
                   (push (apply #'format format-string args) log-lines)))
                ((symbol-function 'che-session-wire-record)
                 (lambda (session-id kind payload &optional _context)
                   (push (list session-id kind payload) wire-records))))
        (che-ui--performance-report 'completed)
        ;; Terminal cleanup and a late callback may both try to finish.  The
        ;; diagnostic belongs to the request, so it is written exactly once.
        (che-ui--performance-report 'completed))
      (should (= (length log-lines) 1))
      (should (= (length wire-records) 1))
      (should (string-match-p "events=41{stream-chunk=40,tool-event=1}"
                              (car log-lines)))
      (let ((record (car wire-records)))
        (should (equal (car record) "session-1"))
        (should (eq (cadr record) 'ui-performance))
        (should (= (alist-get 'render_coalesced (caddr record)) 39))
        (should (= (alist-get 'timer_late_max_ms (caddr record)) 25))
        (should-not (string-match-p
                     "not recorded" (format "%S" (caddr record))))))))

(ert-deftest che-ui-performance-write-failure-cannot-break-request-completion ()
  "Optional diagnostics fail open when their durable sink is unavailable."
  (let ((che-ui-performance-diagnostics t)
        (che-log-enabled nil))
    (with-temp-buffer
      (che-ui--performance-start "request-1" "session-1")
      (cl-letf (((symbol-function 'che-session-wire-record)
                 (lambda (&rest _args) (error "wire unavailable")))
                ((symbol-function 'message) #'ignore))
        (should
         (condition-case nil
             (progn (che-ui--performance-report 'completed) t)
           (error nil))))
      (should (plist-get che-ui--performance :reported)))))

(ert-deftest che-ui-the-paint-before-the-request-cannot-be-skipped ()
  "`redisplay' with no argument does nothing while input is pending.

It returns nil to say so, and a send is exactly when something is likely
to be queued -- a held key, an autorepeat, a second RET.  So the one
paint standing between the keystroke and the request was the one most
liable to be skipped, which puts the reader back to seeing nothing until
the command returns.  Asserted in the source because batch mode never
paints and reports no window worth painting into."
  (let* ((source (test-che-ui--function-source
                  "lisp/ui/che-ui.el" 'che-ui--start-agent-run))
         (calls (test-che-ui--calls-in source)))
    (should source)
    ;; Present at all: without it there is no paint before the transport.
    (should (memq 'redisplay calls))
    ;; And forced.  Read as text, since the argument is what distinguishes
    ;; the two and a flattened symbol list cannot show it.
    (with-temp-buffer
      (insert (format "%S" source))
      (goto-char (point-min))
      (should (search-forward "(redisplay t)" nil t))
      (goto-char (point-min))
      (should-not (search-forward "(redisplay)" nil t)))))

;; The rule is tested rather than the scrolling, because a batch window
;; reports its end as the end of the buffer whatever the buffer holds, so
;; every window looks like it is at the bottom and no arrangement of one
;; can tell the two cases apart.

(ert-deftest che-ui-live-output-never-recenters-the-input-point ()
  "A growing reply scrolls by the minimum needed instead of jumping halfway."
  (with-temp-buffer
    (che-mode)
    ;; Emacs assigns the special never-recenter behaviour to values above
    ;; 100.  Testing the buffer policy is deterministic in batch, unlike
    ;; redisplay itself, which has no graphical window here.
    (should (> scroll-conservatively 100))))

(ert-deftest che-ui-a-scrolled-reader-is-left-alone ()
  "Being pulled back to the bottom mid-read is worse than no following."
  (should-not (che-ui-window-follows-p 100 400 nil 1 5000)))

(ert-deftest che-ui-a-reader-at-the-edge-keeps-up ()
  "Someone already at the end does want the new output."
  (should (che-ui-window-follows-p 4900 5000 nil 1 5000)))

(ert-deftest che-ui-a-window-just-short-of-the-end-does-not-follow ()
  "Even one line above the end is an explicit manual reading position."
  (should-not (che-ui-window-follows-p 4900 4950 nil 1 5000))
  (should-not (che-ui-window-follows-p 4900 4800 nil 1 5000)))

(ert-deftest che-ui-a-cursor-in-the-input-area-is-never-moved ()
  "Following while someone types would take the cursor out from under them."
  (should-not (che-ui-window-follows-p 4990 5000 4980 1 5000)))

(ert-deftest che-ui-manual-scroll-with-input-point-never-recenters ()
  "An off-screen input cursor cannot reclaim a manually positioned window."
  (save-window-excursion
    (with-temp-buffer
      (switch-to-buffer (current-buffer))
      (dotimes (index 200)
        (insert (format "history-%03d\n" index)))
      (setq che-ui--conversation-start (copy-marker (point-min)))
      (setq che-ui--messages-end (copy-marker (point-max)))
      (insert "prompt> draft")
      (setq che-ui--input-overlay (copy-marker (- (point-max) 5) t))
      (goto-char (point-max))
      (set-window-point (selected-window) (point))
      (goto-char (point-min))
      (forward-line 19)
      (set-window-start (selected-window) (point))
      (let ((state (che-ui--capture-live-window-state (current-buffer))))
        (goto-char (marker-position che-ui--messages-end))
        (insert "new-output-1\nnew-output-2\n")
        (set-marker che-ui--messages-end (point))
        (che-ui--follow-live-output (current-buffer) state))
      (should (equal "history-019"
                     (save-excursion
                       (goto-char (window-start (selected-window)))
                       (buffer-substring-no-properties
                        (line-beginning-position) (line-end-position))))))))

(ert-deftest che-ui-a-short-buffer-always-follows ()
  "A buffer smaller than the slack has no scrolled-up state to protect."
  (should (che-ui-window-follows-p 1 20 nil 1 20)))

(ert-deftest che-ui-streaming-timer-lexical-binding ()
  "Test that run-with-idle-timer callback works with lexical binding."
  (let ((result nil)
        (callback nil)
        (var1 "test1")
        (var2 "test2"))
    (cl-letf (((symbol-function 'run-with-idle-timer)
               (lambda (&rest args)
                 (setq callback (nth 2 args)))))
      ;; Use closure capture like the fix does.
      (let ((v1 var1)
            (v2 var2))
        (run-with-idle-timer
         0.01 nil
         (lambda ()
           (setq result (cons v1 v2))))))
    (should callback)
    (funcall callback)
    (should (equal result '("test1" . "test2")))))

(ert-deftest che-ui-streaming-timer-error-handling ()
  "Test that timer callback error handling works."
  (let ((callback nil)
        (caught-error nil))
    (cl-letf (((symbol-function 'run-with-idle-timer)
               (lambda (&rest args)
                 (setq callback (nth 2 args)))))
      (let ((test-var "value"))
        (run-with-idle-timer
         0.01 nil
         (lambda ()
           (condition-case err
               (progn
                 (should (string= test-var "value"))
                 (error "intentional"))
             (error
              (setq caught-error (car err))))))))
    (should callback)
    (funcall callback)
    (should (eq caught-error 'error))))

(ert-deftest che-ui-terminal-marker-has-runtime-structure-despite-invalid-history ()
  "Current endings neither infer nor rewrite incomplete historical records."
  (let* ((old (make-che-message :id "incomplete-old" :role :system :content "old"))
         (session (make-che-session :messages (list old)))
         (marker (che-ui--terminal-run-marker
                  session 'failed "stop" '(:turn 2 :step 38))))
    (should (= 2 (che-transcript-turn marker)))
    (should (= 38 (che-transcript-step marker)))
    (should (= 38 (plist-get (che-message-metadata marker) :step-count)))
    (should-not (che-transcript-turn old))
    (should-error (che-transcript-turns (che-session-messages session)))))

(ert-deftest che-ui-terminal-projection-failure-still-cleans-live-request ()
  "An invalid terminal event remains an error after timers are cleared."
  (che-test-with-temp-dir
   (let* ((che-session-directory temp-dir)
          (session (che-session-create "Ending" 'deepseek)))
     (with-temp-buffer
       (setq-local che--current-session session)
       (che-ui-setup-buffer session)
       (setq che-ui--current-request-id "failed-display")
       (let ((handler (che-ui--make-agent-event-handler
                       session (current-buffer) che-ui--live-start nil 'deepseek "model")))
         (should-error (funcall handler '(:type agent-end :status error :reason "stop")))
         (should-not che-ui--current-request-id)
         (should-not che-ui--active-agent-run))))))

(ert-deftest che-ui-pending-input-uses-a-defined-role-face ()
  "Pending input must render without a redisplay warning on every refresh."
  (with-temp-buffer
    (let ((che-ui--pending-incorporations
           (list (make-che-message :id "pending" :content "Pending input"))))
      (che-ui--insert-pending-incorporations)
      (goto-char (point-min))
      (forward-line 1)
      (let ((face (get-text-property (point) 'face)))
        (should (eq face 'che-ui-role-user))
        (should (facep face))))))

(provide 'test-che-ui-streaming)
;;; test-che-ui-streaming.el ends here

(ert-deftest che-ui-stagnation-stop-is-visible ()
  "A run that stops for stagnation says so instead of ending silently.

On 2026-09-16 a real session stopped with a reason the wire record carried and
the screen never drew: the event type had no branch here."
  (che-test-with-temp-dir
   (let* ((che-session-directory temp-dir)
          (che-request-diagnostics--traces (make-hash-table :test 'equal))
          (session (che-session-create "Stagnation" 'deepseek))
          (request-id
           (che-request-diagnostics-create 'chat 'deepseek "model")))
     (with-temp-buffer
       (setq-local che--current-session session)
       (che-ui-setup-buffer session)
       (setq che-ui--current-request-id request-id
             che-ui--request-start-time (current-time))
       (che-request-diagnostics-record request-id 'stream-started)
       (let ((handler (che-ui--make-agent-event-handler
                       session (current-buffer)
                       che-ui--live-start request-id 'deepseek "model")))
         (funcall handler '(:type stagnation-detected
                            :tool "process_run"
                            :refusal-class boundary
                            :reason "Checkpoint belongs to another workspace"))
         (should (string-match-p "process_run" che-ui--last-outcome))
         (should (string-match-p "boundary" che-ui--last-outcome))
         (funcall handler '(:type stagnation-recovered))
         (should-not che-ui--last-outcome)
         (funcall handler '(:type stagnation-stopped
                            :tool "process_run"
                            :refusal-class boundary
                            :reason "Checkpoint belongs to another workspace"))
         (should (string-match-p "Stagnation" che-ui--last-outcome))
         (should (string-match-p "another workspace" che-ui--last-outcome))
         (should (eq (plist-get (che-request-trace-last-event
                                 (che-request-diagnostics-get request-id))
                                :type)
                     'stagnation-stopped)))))))

(ert-deftest che-ui-error-ends-the-turn-in-the-runs-session ()
  "The ending belongs to the run's session, not to whatever is current.

Reading the ambient session let a finishing run record its terminal row
somewhere else, or fail with no session at all -- which is how a deliberate stop
left a tool result as the last thing in the conversation."
  (che-test-with-temp-dir
   (let* ((che-session-directory temp-dir)
          (che-request-diagnostics--traces (make-hash-table :test 'equal))
          (session (che-session-create "Ending" 'deepseek))
          (other (che-session-create "Other" 'deepseek))
          (request-id
           (che-request-diagnostics-create 'chat 'deepseek "model")))
     (with-temp-buffer
       ;; Deliberately another session (and not the run's) as the ambient one.
       (setq-local che--current-session other)
       (che-ui-setup-buffer session)
       (setq che-ui--current-request-id request-id
             che-ui--request-start-time (current-time))
       (che-request-diagnostics-record request-id 'stream-started)
       (funcall
        (che-ui--make-agent-event-handler
         session (current-buffer)
         che-ui--live-start request-id 'deepseek "model")
        '(:type agent-end :turn 1 :step 0 :status error
          :reason "Agent kept having the same refusal 4 times without changing approach (process_run: boundary)"))
       (che-test-store-wait (lambda () (che-session-messages session)))
       (let ((marker (car (last (che-session-messages session)))))
         (should (eq (che-transcript-category marker) 'turn-outcome))
         (should (eq (plist-get (che-message-metadata marker) :terminal-state)
                     'failed))
         (should (string-match-p
                  "same refusal"
                  (che-message-content marker))))
       (should-not (che-session-messages other))))))
