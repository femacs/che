;;; test-che-ui.el --- Tests for che-ui.el -*- lexical-binding: t -*-

;; Copyright (C) 2026 che contributors

;; Author: che contributors
;; Keywords: tests

;; This file is not part of GNU Emacs.

;;; Commentary:

;; Unit tests for che-ui.el UI components.

;;; Code:

(require 'ert)
(require 'cl-lib)
(require 'test-helper)
(require 'che-ui)
(require 'che-shell-job)
(require 'che-request-diagnostics)

(defun che-ui-test--settle-run (session)
  "Await UI and storage settlement only inside the batch transport fixture."
  (che-test-store-wait
   (lambda ()
     (and (null che-ui--active-agent-run)
          (null che-ui--current-request-id)
          (null (che-session-pending-intents session))))))

(ert-deftest che-ui-setup-buffer-creates-correct-structure ()
  "Test that che-ui-setup-buffer creates proper buffer structure."
  (che-test-with-temp-dir
   (let* ((che-session-directory temp-dir)
          (session (che-session-create "Test Session" 'kimi)))
     (with-temp-buffer
       (setq-local che--current-session session)
       (che-ui-setup-buffer session)
       (goto-char (point-min))
       (should (search-forward "Test Session" nil t))
       (goto-char (point-min))
       (should (search-forward "kimi" nil t))
       (goto-char (point-max))
       (should (search-backward ">" nil t))))))

(ert-deftest che-set-model-prepares-and-persists-the-next-target ()
  "Prompt selection persists without changing the active session target."
  (che-test-with-temp-dir
   (let* ((che-session-auto-save t)
          (session (che-session-create "Switch Session" 'kimi)))
     (with-temp-buffer
       (setq-local che--current-session session)
       (che-ui-setup-buffer session)
       (che-test-silently (che-set-model 'kimi-code))
       (should (eq (che-session-model-id session) 'kimi))
       (should (eq 'kimi-code
                   (che-model-target-provider
                    (che-model-selection-prepared session))))
       (should (che-model-selection-dirty-p session))
       ;; Reload from disk: preparation has to survive a restart.
       (let ((reloaded (che-session-load (che-session-id session))))
         (should (eq 'kimi (che-session-model-id reloaded)))
         (should (eq 'kimi-code
                     (che-model-target-provider
                      (che-model-selection-prepared reloaded)))))))))

(ert-deftest che-set-model-slash-command-queues-a-boundary-switch ()
  "Test /model <name> creates a pending switch instead of being sent.

The help text has always advertised this command."
  (che-test-with-temp-dir
   (let* ((session (che-session-create "Slash Session" 'kimi))
          sent)
     (with-temp-buffer
       (setq-local che--current-session session)
       (che-ui-setup-buffer session)
       (goto-char (point-max))
       (insert "/model kimi-code")
       (cl-letf (((symbol-function 'che-ui--get-response)
                  (lambda () (setq sent t))))
         (che-test-silently (che-ui-send-message)))
       (should-not sent)
       (should-not (che-session-messages session))
       (should (eq (che-session-model-id session) 'kimi))
       (should (eq 'kimi-code
                   (che-model-target-provider
                    (che-model-selection-prepared session))))
       (should (che-model-selection-pending session))))))

(ert-deftest che-set-model-rejects-unknown-provider ()
  "Test switching to an unregistered provider leaves the session alone."
  (che-test-with-temp-dir
   (let ((session (che-session-create "Switch Session" 'kimi)))
     (with-temp-buffer
       (setq-local che--current-session session)
       (should-error (che-set-model 'no-such-provider) :type 'user-error)
       (should (eq (che-session-model-id session) 'kimi))))))

(ert-deftest che-set-model-prepares-while-response-is-in-flight ()
  "Prompt selection can prepare the next send without touching this reply."
  (che-test-with-temp-dir
   (let ((session (che-session-create "Switch Session" 'kimi)))
     (with-temp-buffer
       (setq-local che--current-session session)
       (setq-local che-ui--active-request-handle 'pending)
       (che-test-silently (che-set-model 'kimi-code))
       (should (eq (che-session-model-id session) 'kimi))
       (should (eq 'kimi-code
                   (che-model-target-provider
                    (che-model-selection-prepared session))))))))

(ert-deftest che-set-model-offers-enabled-providers-for-completion ()
  "Test completion candidates come from the enabled provider registry."
  (let ((che-llm-enabled-providers '(kimi kimi-code)))
    (should (equal (sort (mapcar #'symbol-name (che-llm-enabled-providers))
                         #'string<)
                   '("kimi" "kimi-code")))))

(ert-deftest che-ui-rename-command-persists-a-manual-session-name ()
  "The slash command updates durable identity and the open buffer together."
  (che-test-with-temp-dir
   (let* ((che-session-directory temp-dir)
          (session (che-test-silently (che-session-create nil 'kimi))))
     (with-temp-buffer
       (setq-local che--current-session session)
       (che-ui-setup-buffer session)
       (che-test-silently
        (che-ui--command-rename "Investigate session creation"))
       (should (equal "Investigate session creation"
                      (che-session-name session)))
       (should (eq 'manual
                   (che-session-metadata-get session 'name-origin)))
       (should (equal "*chat:Investigate session creation*"
                      (buffer-name)))))))

(ert-deftest che-ui-agent-end-titles-only-a-completed-task ()
  "Partial Agent termination cannot make an unfinished task look settled."
  (che-test-with-temp-dir
   (let* ((che-session-directory temp-dir)
          (session (che-test-silently (che-session-create nil 'deepseek)))
          (outcome 'partial)
          title-requests)
     (cl-letf (((symbol-function 'che-ui--agent-task-outcome)
                (lambda (_event) outcome))
               ((symbol-function 'che-ui--agent-outcome-summary)
                (lambda (&rest _) "outcome"))
               ((symbol-function 'che-ui--finalize-response)
                (lambda (&rest _) nil))
               ((symbol-function 'che-session-title-request)
                (lambda (_session provider model &optional _callback)
                  (push (list provider model) title-requests))))
       (let ((handler
              (che-ui--make-agent-event-handler
               session nil nil "request" 'deepseek
               "deepseek-flash")))
         (funcall handler '(:type agent-end :turn 1 :step 0 :status completed :content "partial"))
         (should-not title-requests)
         (setq outcome 'completed)
         (funcall handler '(:type agent-end :turn 1 :step 0 :status completed :content "done"))
         (should (equal title-requests
                        '((deepseek "deepseek-flash")))))))))

(ert-deftest che-ui-title-projection-preserves-live-transcript ()
  "A committed title changes only its header and keeps live-tail markers."
  (let ((session (make-che-session :id "title-projection" :name "Committed title")))
    (with-temp-buffer
      (setq-local che--current-session session)
      (insert (propertize "═══ Old ═══\n" 'face 'header-line))
      (let* ((tail "Assistant: active response\n")
             (start (copy-marker (point)))
             (end nil))
        (insert tail)
        (setq end (copy-marker (point)))
        (cl-letf (((symbol-function 'che-ui--redraw-conversation)
                   (lambda (&rest _) (ert-fail "Naming rebuilt the transcript"))))
          (che-ui--apply-generated-title session (current-buffer) "Committed title"))
        (should (equal tail (buffer-substring-no-properties start end)))
        (should (= (point) (marker-position end)))
        (should (string-prefix-p "═══ Committed title ═══\n" (buffer-string)))
        ;; A switched buffer cannot receive a prior Session's projection.
        (setq-local che--current-session (make-che-session :id "other" :name "Other"))
        (let ((before (buffer-string)))
          (che-ui--apply-generated-title session (current-buffer) "Late")
          (should (equal before (buffer-string))))))))

(ert-deftest che-ui-finalize-response-replaces-live-tool-payload ()
  "Finalization replaces a transient tool payload with its summary."
  (che-test-with-temp-dir
   (let* ((che-session-directory temp-dir)
          (session (che-session-create "Test Session" 'kimi))
          (che-ui--messages-end nil))
     (with-temp-buffer
       (setq-local che--current-session session)
       (che-ui-setup-buffer session)
       (goto-char che-ui--messages-end)
       (insert "Assistant:\n")
       (set-marker che-ui--messages-end (point))
       (let ((content-start (copy-marker (point))))
         (insert "- tool_call:\n  - name: demo\n  - arguments:\n    - input: hello")
         (set-marker che-ui--messages-end (point))
         (che-ui--finalize-response
          session
          (current-buffer)
          content-start
          '(:content ""
            :tool-events ((:type tool-call
                           :index 1
                           :tool "demo"
                           :arguments (("input" . "hello")))
                          (:type tool-result
                           :index 1
                           :tool "demo"
                           :result-summary "done"))
            :tool-calls ((:name "demo" :arguments (("input" . "hello"))))
            :tool-results ("done")))
         (should-not (search-backward "tool_call" nil t))
         (goto-char (point-min))
         (should-not (search-forward "Steps:" nil t))
         (should-not (che-session-messages session)))))))

(ert-deftest che-ui-agent-run-persists-ordered-tool-messages ()
  "Test agent runs persist assistant and tool messages in loop order."
  (che-test-with-temp-dir
   (let* ((che-session-directory temp-dir)
          (che-tool-forge--registry (make-hash-table :test 'eq))
          (session (che-session-create "Tool Session" 'kimi))
          (session-id (che-session-id session))
          (responses (list
                      '(:content "- tool_call:\n  - name: demo_tool\n  - arguments:\n    - input: hi"
                        :raw-request "{\"step\":1}"
                        :raw-response "{\"tool\":true}")
                      '(:content "done"
                        :raw-request "{\"step\":2}"
                        :raw-response "{\"done\":true}"))))
     (che-test-register-tool
      (make-che-forged-tool
       :id 'demo_tool
       :name "Demo Tool"
       :description "Echo one argument"
       :language 'elisp
       :parameters '((:name "input" :type "string" :required t))
       :compiled-function (lambda (input) (format "echo:%s" input))
       :is-active t
       :usage-count 0))
     (che-session-add-message
      session
      (che-transcript-stamp
       (make-che-message
        :id "user-1"
        :role :user
        :content "Use a tool"
        :timestamp (current-time))
       :turn 1 :step 0 :category 'user))
     (che-test-store-wait (lambda () (che-session-messages session)))
     (with-temp-buffer
       (setq-local che--current-session session)
       (che-ui-setup-buffer session)
       (cl-letf (((symbol-function 'che-llm-request-async)
                  (lambda (_model _messages success _error _options)
                    (funcall success (pop responses))
                    'request-handle)))
         (che-ui--get-response-sync)
         (che-ui-test--settle-run session))
       (let ((roles (mapcar #'che-message-role
                            (che-session-messages session))))
         ;; The trailing :system is the run's terminal marker.
         (should (equal roles '(:user :assistant :tool :assistant
                                    :system))))
       (let* ((messages (che-session-messages session))
              (assistant (nth 1 messages))
              (tool (nth 2 messages))
              (offered (plist-get (car (che-message-tool-calls assistant)) :id))
              (referred (plist-get (che-message-metadata tool) :tool-call-id)))
         ;; What matters is that the two halves name the same id, not what
         ;; it is spelled.  This used to assert the literal "call-1", which
         ;; is how two sides drifting onto different fallbacks went unseen:
         ;; the spelling was pinned on the path that worked.
         (should (stringp offered))
         (should (equal offered referred))
         (should (eq (che-message-role tool) :tool))
         (should (string-match-p "echo:hi" (che-message-content tool))))
       (che-test-close-owned-session-writers (list temp-dir))
       (let ((loaded (che-session-load session-id)))
         (should (equal (mapcar #'che-message-role
                                (che-session-messages loaded))
                        '(:user :assistant :tool :assistant
                                :system))))))))

(ert-deftest che-ui-tracked-agent-outcome-never-falls-back-to-completed ()
  "A missing durable outcome for a tracked task is visibly partial."
  (should (eq 'partial
              (che-ui--agent-task-outcome
               '(:status completed :task-id "task-without-outcome"))))
  (should (eq 'completed
              (che-ui--agent-task-outcome '(:status completed))))
  (should (eq 'blocked
              (che-ui--agent-task-outcome
               '(:status stopped :task-id "task" :task-outcome blocked)))))

(ert-deftest che-ui-task-metadata-uses-the-latest-admitted-user-input ()
  "Task creation receives the durable identities of the triggering input."
  (let ((messages
         (list
          (make-che-message :id "old" :role :user :content "old"
                             :metadata '(:source-input-id "input-old"))
          (make-che-message :id "assistant" :role :assistant :content "ok")
          (make-che-message
           :id "latest" :role :user :content "latest"
           :metadata '(:source-input-id "input-new"
                       :requirement-intake-id "intake-new")))))
    (should (equal '((sourceInputId . "input-new")
                     (requirementIntakeId . "intake-new"))
                   (che-ui--task-admission-metadata messages)))))

(ert-deftest che-ui-get-response-sync-uses-async-request-path ()
  "Test that non streaming UI requests go through the async LLM API."
  (che-test-with-temp-dir
   (let* ((che-session-directory temp-dir)
          (session (che-session-create "Async Session" 'kimi-code))
          (che-ui--messages-end nil)
          requested)
     (che-session-add-message
      session
      (che-transcript-stamp
       (make-che-message
        :id "user-1"
        :role :user
        :content "Hello"
        :timestamp (current-time))
       :turn 1 :step 0 :category 'user))
     (che-test-store-wait (lambda () (che-session-messages session)))
     (with-temp-buffer
       (setq-local che--current-session session)
       (che-ui-setup-buffer session)
       (cl-letf (((symbol-function 'che-llm-request-async)
                  (lambda (_model messages success _error _options)
                    (setq requested messages)
                    (funcall success
                             '(:content "Async answer"
                               :raw-request "{\"request\":true}"
                               :raw-response "{\"response\":true}"))
                    'request-handle)))
         (che-ui--get-response-sync)
         (let ((run che-ui--active-agent-run))
           (che-ui-test--settle-run session)
           (should (che-agent-run-state-done run)))
         (should requested)
         (let* ((messages (che-session-messages session))
                (saved (seq-find
                        (lambda (message)
                          (eq (che-message-role message) :assistant))
                        messages)))
           (should (string= (che-message-content saved) "Async answer"))
           ;; The run's terminal marker closes the record.
           (should (eq (che-message-role (car (last messages)))
                       :system))))))))

(ert-deftest che-ui-visible-response-start-is-deferred-past-submit-command ()
  "Visible UI submission returns before Agent request preparation starts."
  (let ((session (che-session-create "Deferred start" 'kimi))
        callback
        callback-args
        started
        (fake-timer (timer-create)))
    (with-temp-buffer
      (setq-local che--current-session session)
      (cl-letf (((symbol-function 'get-buffer-window) (lambda (&rest _) t))
                ((symbol-function 'run-at-time)
                 (lambda (_delay _repeat function &rest args)
                   (setq callback function
                         callback-args args)
                   fake-timer))
                ((symbol-function 'che-ui--start-agent-run)
                 (lambda (transport) (setq started transport))))
        (che-ui--get-response)
        (should-not started)
        (should (timerp che-ui--pending-agent-start-timer))
        (apply callback callback-args)
        (should (eq started (if che-ui-use-streaming 'stream 'sync)))
        (should-not che-ui--pending-agent-start-timer)))))

(ert-deftest che-ui-cancel-response-cancels-non-stream-request ()
  "Test cancelling also stops an active async request handle."
  (let ((che-ui--active-request-handle 'request-handle)
        cancelled)
    (cl-letf (((symbol-function 'che-llm-cancel-request)
               (lambda (handle)
                 (setq cancelled handle)
                 t)))
      (che-ui-cancel-response)
      (should (eq cancelled 'request-handle))
      (should-not che-ui--active-request-handle))))

(ert-deftest che-ui-send-message-blocks-while-request-is-active ()
  "Test sending a new message is blocked while another response is active."
  (che-test-with-temp-dir
   (let* ((che-session-directory temp-dir)
          (session (che-session-create "Busy Session" 'kimi))
          (che-ui--active-request-handle 'request-handle)
          sent)
     (with-temp-buffer
       (setq-local che--current-session session)
       (che-ui-setup-buffer session)
       (goto-char (point-max))
       (insert "Hello while busy")
       (cl-letf (((symbol-function 'che-ui--get-response)
                  (lambda ()
                    (setq sent t))))
         (che-ui-send-message)
         (should-not sent)
         (should-not (che-session-messages session)))))))

(ert-deftest che-ui-send-message-incorporates-into-active-agent-run ()
  "Test normal input during an agent run is queued as incorporation."
  (che-test-with-temp-dir
   (let* ((che-session-directory temp-dir)
          (session (che-session-create "Incorporate Session" 'kimi))
          (run (che-agent--run-create
                :provider 'kimi
                :messages nil
                :max-steps 10)))
     (with-temp-buffer
       (setq-local che--current-session session)
       (setq-local che-ui--active-agent-run run)
       (che-ui-setup-buffer session)
       (goto-char (point-max))
       (insert "Add this constraint")
       (che-ui-send-message)
       (should (= (length (che-agent-run-state-incorporation-queue run)) 1))
       (should-not (che-session-messages session))
       (should (= 1 (length che-ui--pending-incorporations)))
       (should (string= (che-message-content
                         (car (che-agent-run-state-incorporation-queue run)))
                        "Add this constraint"))))))

(ert-deftest che-ui-incorporation-binds-task-and-appends-current-plan-tail ()
  "Inserted follow-up work joins the active task and plan without preemption."
  (che-test-with-temp-dir
   (let* ((che-session-directory temp-dir)
          (session (che-session-create "Scoped incorporation" 'kimi))
          (run (che-agent--run-create
                :provider 'kimi :model "k3-256k" :messages nil
                :task-id "task-incorporation" :max-steps 10)))
     (che-session-metadata-set session 'activeTaskId "task-incorporation")
     (let ((plan
            (che-test-plan-mutate #'che-work-plan-create
             session "Current work"
             '(((id . "current") (title . "Current"))
               ((id . "future") (title . "Future")
                (dependencies . ["current"]))))))
       (setq plan
             (che-test-plan-mutate #'che-work-plan-transition-item
              session (che-work-plan-id plan) 1 "current" 'in-progress))
       (with-temp-buffer
         (setq-local che--current-session session)
         (setq-local che-ui--active-agent-run run)
         (che-ui-setup-buffer session)
         (goto-char (point-max))
         (insert "Add this acceptance check")
         (che-ui-send-message)
         (che-test-store-wait (lambda () (null (che-session-pending-intents session))))
         (let* ((intake (car (che-requirement-for-task
                              session "task-incorporation")))
                (updated (che-work-plan-current session))
                (appended (car (last (che-work-plan-items updated))))
                (refresh
                 (che-agent-run-state-capability-snapshot-refresh-required
                  run)))
           (should intake)
           (should (equal (che-work-plan-id plan)
                          (che-requirement-intake-plan-id intake)))
           (should (equal '("current" "future")
                          (mapcar #'che-work-plan-item-id
                                  (seq-take
                                   (che-work-plan-items updated) 2))))
           (should (equal '("future")
                          (che-work-plan-item-dependencies appended)))
           (should (equal (che-requirement-intake-id intake)
                          (alist-get
                           'requirementIntakeId
                           (che-work-plan-item-metadata appended))))
           (should (memq 'plan (plist-get refresh :allowed-fields)))))))))

(ert-deftest che-ui-queued-follow-up-does-not-inherit-current-task-scope ()
  "Queued work remains an independent future run, not current plan work."
  (che-test-with-temp-dir
   (let* ((che-session-directory temp-dir)
          (session (che-session-create "Queued scope" 'kimi))
          (run (che-agent--run-create
                :provider 'kimi :model "k3-256k" :messages nil
                :task-id "task-current" :max-steps 10)))
     (che-session-metadata-set session 'activeTaskId "task-current")
     (che-work-plan-create
      session "Current work" '(((id . "one") (title . "One"))))
     (with-temp-buffer
       (setq-local che--current-session session)
       (setq-local che-ui--active-agent-run run)
       (let ((che-ui--admission-boundary-active t)
             (che-ui--submitted-input-entry nil)
             (che-ui--submitted-requirement nil)
             (che-ui--submitted-raw-text "later work")
             (che-ui--submitted-command-name nil)
             (che-ui--submitted-model-target nil))
         (che-ui--ensure-admission
          "later work" nil nil :action 'send :model-dispatch-p t
          :send-mode 'queue
          :model-target
          (make-che-model-target :provider 'kimi :model "k3-256k"))
         (should-not
          (che-requirement-intake-task-id che-ui--submitted-requirement))
         (should-not
          (che-requirement-intake-plan-id
           che-ui--submitted-requirement)))))))

(ert-deftest che-ui-regenerate-last-response-creates-sibling-branch ()
  "Test regenerating branches without removing the original response."
  (che-test-with-temp-dir
   (let* ((che-session-directory temp-dir)
          (session (che-session-create "Replay Session" 'kimi))
          replayed)
     (che-session-add-message
      session
      (make-che-message :id "u1" :role :user :content "Question" :timestamp (current-time)))
     (che-session-add-message
      session
      (make-che-message :id "a1" :role :assistant :content "Old answer" :timestamp (current-time)))
     (with-temp-buffer
       (setq che-ui--active-request-handle nil)
       (setq che-ui--active-stream-process nil)
       (setq-local che--current-session session)
       (che-ui-setup-buffer session)
       (cl-letf (((symbol-function 'che-ui--get-response)
                  (lambda ()
                    (setq replayed t))))
         (che-ui-regenerate-last-response))
       (should replayed)
       (should (equal (mapcar #'che-message-id (che-session-messages session))
                      '("u1" "a1")))
       (should-not (eq che--current-session session))
       (should (equal (mapcar #'che-message-id
                              (che-session-messages che--current-session))
                      '("u1")))
       (should (equal (che-session-parent-session-id che--current-session)
                      (che-session-id session)))
       (goto-char (point-min))
       (should (search-forward "Question" nil t))
       (should-not (search-forward "Old answer" nil t))))))

(ert-deftest che-ui-edit-last-user-message-branches-and-restores-input ()
  "Test editing branches before restoring the last user message."
  (che-test-with-temp-dir
   (let* ((che-session-directory temp-dir)
          (session (che-session-create "Edit Session" 'kimi)))
     (che-session-add-message
      session
      (make-che-message :id "u1" :role :user :content "First" :timestamp (current-time)))
     (che-session-add-message
      session
      (make-che-message :id "a1" :role :assistant :content "Answer 1" :timestamp (current-time)))
     (che-session-add-message
      session
      (make-che-message :id "u2" :role :user :content "Second draft" :timestamp (current-time)))
     (che-session-add-message
      session
      (make-che-message :id "a2" :role :assistant :content "Answer 2" :timestamp (current-time)))
     (with-temp-buffer
       (setq-local che--current-session session)
       (che-ui-setup-buffer session)
       (che-ui-edit-last-user-message)
       (should (equal (mapcar #'che-message-id (che-session-messages session))
                      '("u1" "a1" "u2" "a2")))
       (should (equal (mapcar #'che-message-id
                              (che-session-messages che--current-session))
                      '("u1" "a1")))
       (should (string= (buffer-substring-no-properties
                         (marker-position che-ui--input-overlay)
                         (point-max))
                        "Second draft"))
       (goto-char (point-min))
       (should (search-forward "Answer 1" nil t))
       (should-not (search-forward "Second draft\n\nAssistant" nil t))
       (should-not (search-forward "Answer 2" nil t))))))

(ert-deftest che-ui-format-tool-events-renders-structured-lines ()
  "Test tool events are rendered as readable step lines."
  (let ((text (che-ui--format-tool-events
               '((:type thinking :summary "Scanning repository")
                 (:type tool-call :index 1 :tool "files_find" :arguments (("directory" . "fixture/project")))
                 (:type approval :index 1 :tool "shell_execute" :decision allow-session)
                 (:type tool-result :index 1 :tool "files_find" :result-summary "3 matches")
                 (:type tool-error :index 2 :tool "files_find" :result-summary "Access denied")))))
    (should (string-match-p "Thinking: Scanning repository" text))
    (should (string-match-p "Tool Call 1: files_find" text))
    (should (string-match-p "Approval 1: allow-session" text))
    (should (string-match-p "Tool Result 1: 3 matches" text))
    (should (string-match-p "Tool Error 2: Access denied" text))))

(ert-deftest che-ui-permission-failure-remains-explicit-in-the-transcript ()
  "A polished final answer cannot hide that the requested write was denied."
  (che-ui-auto-test--with-session
    (che-ui--render-response-state
     (current-buffer) che-ui--live-start "I finished the task."
     '((:type tool-error :index 1 :tool "files_write"
              :result-summary "Access denied outside the session workspace")))
    (should (string-match-p
             "Permission blocked files_write: Access denied"
             (buffer-substring-no-properties (point-min) (point-max))))))

(ert-deftest che-ui-get-response-sync-attaches-request-diagnostics ()
  "Test chat UI passes a request id into the async request path."
  (che-test-with-temp-dir
   (let* ((che-session-directory temp-dir)
          (session (che-session-create "Diag Session" 'kimi-code))
          (che-ui--messages-end nil)
          captured-options)
     (che-session-add-message
      session
      (che-transcript-stamp
       (make-che-message
        :id "user-1"
        :role :user
        :content "Hello"
        :timestamp (current-time))
       :turn 1 :step 0 :category 'user))
     (che-test-store-wait (lambda () (che-session-messages session)))
     (with-temp-buffer
       (setq-local che--current-session session)
       (che-ui-setup-buffer session)
       (cl-letf (((symbol-function 'che-llm-request-async)
                  (lambda (_model _messages success _error options)
                    (setq captured-options options)
                    (funcall success
                             '(:content "Async answer"
                               :raw-request "{\"request\":true}"
                               :raw-response "{\"response\":true}"))
                    'request-handle)))
         (che-ui--get-response-sync)
         (che-ui-test--settle-run session)
         (should (plist-get captured-options :request-id))
         (should-not che-ui--current-request-id))))))

(ert-deftest che-show-current-request-status-opens-diagnostics-buffer ()
  "Test the status command displays the current request diagnostics."
  (let ((che-request-diagnostics--traces (make-hash-table :test 'equal))
        shown-buffer)
    (puthash "req-ui"
             (make-che-request-trace
              :id "req-ui"
              :mode 'chat
              :provider 'kimi
              :model 'kimi
              :phase 'waiting
              :started-at (current-time)
              :updated-at (current-time))
             che-request-diagnostics--traces)
    (with-temp-buffer
      (setq-local che-ui--current-request-id "req-ui")
      (cl-letf (((symbol-function 'pop-to-buffer)
                 (lambda (buffer &rest _args)
                   (setq shown-buffer buffer)
                   buffer)))
        (che-show-current-request-status)
        (should (bufferp shown-buffer))
        (with-current-buffer shown-buffer
          (should (search-forward "Request: req-ui" nil t)))))))

(ert-deftest che-ui-toggle-request-panel-opens-panel-buffer ()
  "Test chat UI can toggle the structured request panel."
  (let ((che-request-diagnostics--traces (make-hash-table :test 'equal))
        shown-buffer)
    (puthash "req-ui"
             (make-che-request-trace
              :id "req-ui"
              :mode 'chat
              :provider 'kimi
              :model 'kimi
              :phase 'waiting
              :started-at (current-time)
              :updated-at (current-time))
             che-request-diagnostics--traces)
    (with-temp-buffer
      (setq-local che-ui--current-request-id "req-ui")
      (cl-letf (((symbol-function 'display-buffer-in-side-window)
                 (lambda (buffer _alist)
                   (setq shown-buffer buffer)
                   buffer)))
        (che-ui-toggle-request-panel)
        (should (bufferp shown-buffer))
        (with-current-buffer shown-buffer
          (should (search-forward "Request: req-ui" nil t)))))))

(ert-deftest che-ui-render-response-state-announces-approval-shortcuts ()
  "Test chat UI surfaces approval shortcuts in minibuffer feedback."
  (with-temp-buffer
    (let ((che-ui--messages-end (point-max-marker)))
      (should
       (string-match-p
        "Approval pending"
        (che-ui--maybe-announce-approval-shortcuts
         '((:type approval-pending
            :index 1
            :tool "shell_execute"
            :actions ("C-c C-a once"
                      "C-c C-s session"
                      "C-c C-r remember exact operation"
                      "C-c C-d deny"))))))
      (should-not
       (che-ui--maybe-announce-approval-shortcuts
       '((:type approval-pending
           :index 1
           :tool "shell_execute"
           :actions ("C-c C-a once"
                     "C-c C-s session"
                     "C-c C-r remember exact operation"
                     "C-c C-d deny"))))))))

(ert-deftest che-ui-status-line-shows-pending-approval ()
  "Test chat UI status line reflects pending approvals."
  (che-test-with-temp-dir
   (let* ((che-session-directory temp-dir)
          (session (che-session-create "Status Session" 'kimi)))
     (with-temp-buffer
       (setq-local che--current-session session)
       (che-ui-setup-buffer session)
       (setq-local che-ui--request-tool-events
                   '((:type approval-pending
                      :index 1
                      :tool "shell_execute"
                      :actions ("C-c C-a once"
                                "C-c C-s session"
                                "C-c C-r remember exact operation"
                                "C-c C-d deny"))))
       (should (string-match-p "Approval Pending"
                               (che-ui--status-line session)))
       (should (string-match-p "shell_execute"
                               (che-ui--status-line session)))))))

(ert-deftest che-ui-status-line-ignores-nonblocking-events ()
  "Test chat UI status line stays quiet for non-blocking tool events."
  (che-test-with-temp-dir
   (let* ((che-session-directory temp-dir)
          (session (che-session-create "Status Session" 'kimi)))
     (with-temp-buffer
       (setq-local che--current-session session)
       (che-ui-setup-buffer session)
       (setq-local che-ui--request-tool-events
                   '((:type thinking :summary "Scanning")
                     (:type tool-call :index 1 :tool "files_find")))
       (should (string= (che-ui--status-line session) "Model: kimi"))))))

(ert-deftest che-ui-request-live-detail-reflects-stream-chunks ()
  "Test chat UI builds a useful live label from stream diagnostics."
  (let* ((now (current-time))
         (label (che-ui--request-live-detail
                 (list :phase 'streaming
                       :stream-chunk-count 3
                       :last-chunk-at now))))
    (should (string-match-p "Receiving response (3 chunks" label))))

(ert-deftest che-ui-handle-request-diagnostics-update-refreshes-live-transcript ()
  "Test diagnostics updates refresh the transient live narrative in transcript."
  (let ((che-request-diagnostics--traces (make-hash-table :test 'equal)))
    (puthash "req-ui"
             (make-che-request-trace
              :id "req-ui"
              :mode 'chat
              :provider 'kimi
              :model 'kimi
              :phase 'tool-loop
              :started-at (current-time)
              :updated-at (current-time)
              :last-event '(:type tool-loop-step :summary "Resolving tool step 1"))
             che-request-diagnostics--traces)
    (with-temp-buffer
      (insert "Assistant:\n")
      (setq-local che-ui--messages-end (point-max-marker))
      (let ((content-start (point-marker)))
        (setq-local che-ui--live-start content-start)
        (setq-local che-ui--live-response-content "")
        (setq-local che-ui--current-request-id "req-ui")
        (che-ui--handle-request-diagnostics-update "req-ui" nil nil)
        (goto-char content-start)
        (should (search-forward "[Live] Resolving tool step 1" nil t))))))

(ert-deftest che-ui-stream-diagnostics-do-not-duplicate-live-paints ()
  "Content callbacks own stream paints; diagnostics only update counters."
  (with-temp-buffer
    (setq-local che-ui--current-request-id "req-ui")
    (let ((refreshes 0))
      (cl-letf (((symbol-function 'che-ui--refresh-live-surfaces)
                 (lambda (&rest _args) (setq refreshes (1+ refreshes))))
                ((symbol-function 'che-request-diagnostics-snapshot)
                 (lambda (_id) '(:phase streaming))))
        (che-ui--handle-request-diagnostics-update
         "req-ui" nil '(:type stream-chunk))
        (che-ui--handle-request-diagnostics-update
         "req-ui" nil '(:type stream-reasoning))
        (che-ui--handle-request-diagnostics-update
         "req-ui" nil '(:type tool-started))
        (should (= refreshes 1))))))

(ert-deftest che-ui-track-tool-targets-promotes-single-file-followup ()
  "Test tool activity stores a single file target for later follow-up requests."
  (che-test-with-temp-dir
   (let* ((che-session-directory temp-dir)
          (target-file (expand-file-name "docs/spec.md" temp-dir))
          (session (che-session-create "Track Session" 'kimi)))
     (make-directory (file-name-directory target-file) t)
     (with-temp-file target-file
       (insert "# Spec\n"))
     (with-temp-buffer
       (setq-local che--current-session session)
       (let ((handle
              (che-ui--track-tool-targets
               `((:type tool-call :tool "files_read"
                  :arguments (("path" . ,target-file)))))))
         (should-not (che-ui--session-metadata-get :che-ui-preferred-target-path))
         (che-test-store-wait (lambda () (che-session-store-handle-done-p handle)))
         (should (che-session-store-handle-published-p handle)))
       (should (equal (che-ui--session-metadata-get :che-ui-preferred-target-path)
                      (file-truename target-file)))
       (should (member (file-truename target-file)
                       (che-ui--session-metadata-get
                        :che-ui-recent-target-paths)))))))

(ert-deftest che-ui-track-tool-targets-does-not-resave-identical-state ()
  "Repeated paints do not rescan tools or rewrite the complete session."
  (che-test-with-temp-dir
   (let* ((che-session-directory temp-dir)
          (session (che-session-create "Track Once" 'kimi))
          (events '((:type tool-call :tool "files_read")))
          (more-events '((:type tool-call :tool "files_read")
                         (:type tool-result :tool "files_read")))
          (scans 0)
          (saves 0)
          (commit (symbol-function 'che-session-update-metadata-async)))
     (with-temp-buffer
       (setq-local che--current-session session)
       (cl-letf (((symbol-function 'che-request-surface-tool-targets)
                  (lambda (_events)
                    (setq scans (1+ scans))
                    (list :paths '("fixture/one.el")
                          :latest-single-target "fixture/one.el")))
                 ((symbol-function 'che-session-update-metadata-async)
                  (lambda (&rest args) (cl-incf saves) (apply commit args))))
         (che-ui--track-tool-targets events)
         (che-ui--track-tool-targets events)
         (che-ui--track-tool-targets more-events)
         (let ((store (che-session-storage session)))
           (che-test-store-wait (lambda () (= 0 (che-session-store-pending store))))
           (should-not (che-session-store-frozen-p store)))
         (should (= scans 2))
         (should (= saves 1)))))))

(ert-deftest che-ui-prepare-messages-with-tools-includes-followup-target-note ()
  "Test tool prompt carries the recent file target hint for vague follow-ups."
  (che-test-with-temp-dir
   (let* ((che-session-directory temp-dir)
          (target-file (expand-file-name "docs/spec.md" temp-dir))
          (session (che-session-create "Prompt Session" 'kimi))
          captured-prompt)
     (che-work-target-initialize-session session temp-dir)
     (with-temp-buffer
       (setq-local che--current-session session)
       (che-ui--session-metadata-set :che-ui-preferred-target-path target-file)
       (cl-letf (((symbol-function 'che-tool-caller-build-system-prompt)
                  (lambda (prompt &optional _step-limit _session _stable-tail runtime-tail)
                    (setq captured-prompt (if runtime-tail (concat prompt "\n\n" runtime-tail) prompt))
                    captured-prompt)))
         (che-ui--prepare-messages-with-tools nil))
       (should (string-match-p "Recent file target for follow-up requests" captured-prompt))
       (should (string-match-p (regexp-quote target-file) captured-prompt))))))

(ert-deftest che-ui-followup-target-note-excludes-an-inactive-work-target ()
  "A previous target cannot incorporate a request after the active target changes."
  (che-test-with-temp-dir
   (let* ((che-session-directory temp-dir)
          (active-root (expand-file-name "active" temp-dir))
          (old-root (expand-file-name "old" temp-dir))
          (old-file (expand-file-name "src/old.el" old-root))
          (session (che-session-create "Target switch" 'kimi)))
     (make-directory active-root t)
     (make-directory (file-name-directory old-file) t)
     (with-temp-file old-file (insert "old"))
     (che-work-target-initialize-session session active-root)
     (with-temp-buffer
       (setq-local che--current-session session)
       (che-ui--session-metadata-set :che-ui-preferred-target-path old-file)
       (should-not (che-ui--followup-target-note))))))

(ert-deftest che-ui-send-message-persists-history-and-keeps-input-open ()
  "Sending records the message and leaves the prompt editable."
  (che-test-with-temp-dir
   (let* ((che-session-directory temp-dir)
          (session (che-session-create "History Session" 'kimi))
          sent)
     (with-temp-buffer
       (setq-local che--current-session session)
       (che-ui-setup-buffer session)
       (goto-char (point-max))
       (insert "Fix this function")
       (cl-letf (((symbol-function 'che-ui--get-response)
                  (lambda () (setq sent t))))
         (che-ui-send-message)
         (should-not sent)
         (che-test-store-wait (lambda () sent)))
       (should sent)
       (should (= (length (che-session-messages session)) 1))
       (let ((saved (car (che-session-messages session))))
         (should (eq (che-message-role saved) :user))
         (should (string= (che-message-content saved) "Fix this function")))
       (should (= (marker-position che-ui--input-overlay) (point-max)))
       (goto-char (point-min))
       (should (search-forward "You:" nil t))
       (should (search-forward "Fix this function" nil t))))))

(ert-deftest che-ui-insert-newline-keeps-input-open ()
  "S-RET adds a line instead of sending."
  (che-test-with-temp-dir
   (let* ((che-session-directory temp-dir)
          (session (che-session-create "Newline Session" 'kimi))
          sent)
     (with-temp-buffer
       (setq-local che--current-session session)
       (che-ui-setup-buffer session)
       (goto-char (point-max))
       (insert "first line")
       (cl-letf (((symbol-function 'che-ui--get-response)
                  (lambda () (setq sent t))))
         (che-ui-insert-newline))
       (insert "second line")
       (should-not sent)
       (should (string= (buffer-substring-no-properties
                         (marker-position che-ui--input-overlay)
                         (point-max))
                        "first line\nsecond line"))))))

(ert-deftest che-ui-path-completion-at-point-detects-relative-path-token ()
  "Input completion offers files for a relative path fragment.

The candidates come from the project the session was pointed at, not
from wherever the buffer happens to sit."
  (che-test-with-temp-dir
   (let* ((che-session-directory temp-dir)
          (doc-dir (expand-file-name "docs" temp-dir))
          (session (che-session-create "Path Session" 'kimi)))
     (make-directory doc-dir t)
     (with-temp-file (expand-file-name "guide.md" doc-dir) (insert "hello"))
     (che-session-metadata-set session 'code-enabled t)
     (che-session-set-root-directory session temp-dir)
     (with-temp-buffer
       (setq-local che--current-session session)
       (setq-local default-directory "/")
       (che-ui-setup-buffer session)
       (goto-char (point-max))
       (insert "See docs/gu")
       (let* ((capf (che-ui--path-completion-at-point))
              (start (nth 0 capf))
              (end (nth 1 capf))
              (table (nth 2 capf))
              (candidates (all-completions "docs/gu" table)))
         (should capf)
         (should (string= (buffer-substring-no-properties start end) "docs/gu"))
         (should (member "docs/guide.md" candidates)))))))

(ert-deftest che-ui-fence-safe-prefix-length-tracks-unfinished-blocks ()
  "A streaming cut never lands inside a block that is still arriving.

Every block now, not only fenced ones.  A table gains columns as its
rows arrive and a list item gains its hanging indent, so a cut inside
either of those froze it half-drawn for the same reason a cut inside a
fence did."
  ;; A closed fence finishes a block, so everything up to it can be kept.
  (let ((closed "```el\n(one)\n```\ntail"))
    (should (= (che-ui--fence-safe-prefix-length closed)
               (length "```el\n(one)\n```\n"))))
  ;; An open one may still be reformatted, so nothing from it is kept.
  (should (= (che-ui--fence-safe-prefix-length "intro\n\n```el\n(part")
             (length "intro\n\n")))
  ;; A paragraph is finished by the blank line after it, and the one
  ;; still being written is not.
  (should (= (che-ui--fence-safe-prefix-length "done\n\nwriting")
             (length "done\n\n")))
  (should (= (che-ui--fence-safe-prefix-length "first words") 0)))

(ert-deftest che-ui-finalize-keeps-readable-mdp-at-loop-limit ()
  "A stalled tool loop keeps its readable payload and explains the stop."
  (che-test-with-temp-dir
   (let* ((che-session-directory temp-dir)
          (session (che-session-create "Loop Limit" 'kimi)))
     (with-temp-buffer
       (setq-local che--current-session session)
       (che-ui-setup-buffer session)
       (let ((content-start (copy-marker che-ui--messages-end)))
         (che-ui--finalize-response
          session (current-buffer) content-start
          '(:content "- tool_call:\n  - name: shell_execute\n  - arguments:\n    - command: pwd"
            :tool-calls ((:name "shell_execute"
                          :arguments (("command" . "pwd"))))
            :tool-results ("fixture/project")
            :tool-loop-limit-reached t)))
       (goto-char (point-min))
       (should (search-forward "tool_call" nil t))
       (goto-char (point-min))
       (should (search-forward "Tool loop stopped after reaching the safety limit."
                               nil t))))))

(ert-deftest che-ui-tool-summary-keeps-short-directory-lists-readable ()
  "A short directory listing keeps every file name visible."
  (let* ((result (mapcar (lambda (name)
                           (list :name name :path (concat "fixture/" name)
                                 :type 'file))
                         '("a.md" "b.md" "c.md" "d.md" "e.md")))
         (summary (che-ui--tool-result-summary (format "%S" result))))
    (should (string-match-p "a.md" summary))
    (should (string-match-p "e.md" summary))))

(ert-deftest che-ui-tool-summary-shows-files-find-matches ()
  "A search summary names what it matched."
  (let* ((result '(:directory "fixture/specs"
                   :pattern "voice|image"
                   :matches ("fixture/specs/a.md" "fixture/specs/b.md" "fixture/specs/c.md")
                   :match-count 3))
         (summary (che-ui--tool-result-summary (format "%S" result))))
    (should (string-match-p "3 matches" summary))
    (should (string-match-p "a.md" summary))
    (should (string-match-p "c.md" summary))))

(ert-deftest che-ui-tool-summary-shows-read-lines-content ()
  "A line-range read summary shows the lines, not just the path."
  (let* ((result '(:path "fixture/cmd/msg.go"
                   :lines ("package cmd" "func main() {}")
                   :start 1
                   :end 2))
         (summary (che-ui--tool-result-summary (format "%S" result))))
    (should (string-match-p "msg.go" summary))
    (should (string-match-p "package cmd" summary))))

(ert-deftest che-ui-tool-followup-summarizes-structured-results ()
  "Tool follow-up messages carry the real result content.

Structured results go back to the model up to
`che-tool-caller-result-max-chars', so it sees file contents rather
than a one-line description of them."
  (let* ((tool-calls '((:name "files_read"
                        :arguments (("path" . "fixture/demo.el")))))
         (tool-results
          '("(:path \"fixture/demo.el\" :content \"(message \\\"hello\\\")\\n(second-line)\" :size 24)"))
         (message (che-ui--tool-followup-message tool-calls tool-results)))
    (should (string-match-p (regexp-quote "(message \\\"hello\\\")") message))
    (should (string-match-p (regexp-quote "(second-line)") message))))

(ert-deftest che-ui-prepare-messages-carries-the-coding-prompt-for-a-code-session ()
  "A code-capable session gets its coding rules from the single pipeline.

Code capability used to imply a second request path, which is how code
sessions ended up never reading the project's own instructions.  Here
both arrive from the same place."
  (che-test-with-temp-dir
   (let* ((che-session-directory temp-dir)
          (che-project-instructions-max-chars 4000)
          (session (che-session-create "Code Session" 'kimi))
          captured-prompt captured-context)
     (write-region "Always run the linter.\n" nil
                   (expand-file-name "AGENTS.md" temp-dir))
     (che-session-metadata-set session 'code-enabled t)
     (with-temp-buffer
       (setq-local default-directory temp-dir)
       (setq-local che--current-session session)
       (cl-letf (((symbol-function 'che-tool-caller-build-system-prompt)
                  (lambda (prompt &optional _step-limit _session _stable-tail runtime-tail)
                    (setq captured-prompt (if runtime-tail (concat prompt "\n\n" runtime-tail) prompt))
                    captured-prompt))
                 ((symbol-function 'che-context-code-build)
                  (lambda (_session) 'context))
                 ((symbol-function 'che-context-code-to-string)
                  (lambda (_context) "Project files: main.el"))
                 ((symbol-function 'che-code-lsp-available-p) #'ignore))
         (che-ui--prepare-messages-with-tools nil)
         (setq captured-context (che-ui--code-context session)))
       ;; The coding rules replace the generic assistant preamble.
       (should (string-match-p "Non-negotiable rules" captured-prompt))
       (should-not (string-match-p "You are a helpful assistant"
                                   captured-prompt))
       ;; Code context remains typed until the Agent request boundary.
       (should-not (string-match-p "Project files: main.el" captured-prompt))
       (should
        (seq-some
         (lambda (fragment)
           (and (eq (che-context-fragment-kind fragment) 'code)
                (string-match-p "Project files: main.el"
                                (che-context-fragment-payload fragment))))
         captured-context))
       ;; Project rules remain typed and are projected by the Agent request
       ;; boundary instead of being merged into this generic prompt.
       (should-not (string-match-p "Always run the linter" captured-prompt))
       (should
        (seq-some
         (lambda (fragment)
           (string-match-p "Always run the linter"
                           (che-context-fragment-payload fragment)))
         (che-ui--project-context session)))))))

(ert-deftest che-ui-prepare-messages-leaves-a-plain-session-alone ()
  "A session without code capability keeps the generic preamble."
  (che-test-with-temp-dir
   (let* ((che-session-directory temp-dir)
          (session (che-session-create "Plain Session" 'kimi))
          captured-prompt)
     (with-temp-buffer
       (setq-local default-directory temp-dir)
       (setq-local che--current-session session)
       (cl-letf (((symbol-function 'che-tool-caller-build-system-prompt)
                  (lambda (prompt &optional _step-limit _session _stable-tail runtime-tail)
                    (setq captured-prompt (if runtime-tail (concat prompt "\n\n" runtime-tail) prompt))
                    captured-prompt)))
         (che-ui--prepare-messages-with-tools nil))
       (should (string-match-p "You are a helpful assistant" captured-prompt))
       (should-not (string-match-p "Editing protocol" captured-prompt))))))

(ert-deftest che-ui-handle-shell-command-cd-special-case ()
  "Test that a plain cd takes the directory-change path, not the shell."
  (che-test-with-temp-dir
   (let (shell-ran)
     (with-temp-buffer
       (cl-letf (((symbol-function 'che-ui--insert-system-message) #'ignore)
                 ((symbol-function 'che-ui--execute-shell-safe)
                  (lambda (_cmd callback) (setq shell-ran t) (funcall callback "out") nil)))
         (che-ui--handle-shell-command (concat "cd " temp-dir))
         (should-not shell-ran)
         (should (string= default-directory
                          (file-name-as-directory (expand-file-name temp-dir))))
         (che-ui--handle-shell-command (concat "cd " temp-dir " && ls"))
         (should shell-ran))))))

(ert-deftest che-ui-change-directory-persists-onto-the-session ()
  "A directory change records itself so a reopened session keeps it."
  (che-test-with-temp-dir
   (let* ((che-session-directory temp-dir)
          (che-session-auto-save t)
          (target (expand-file-name "target" temp-dir))
          (session (che-session-create "Cd Session" 'kimi)))
     (make-directory target t)
     (with-temp-buffer
       (setq-local che--current-session session)
       (cl-letf (((symbol-function 'che-ui--insert-system-message) #'ignore))
         (let ((before default-directory)
               (handle (che-ui--change-directory target)))
           (should (equal before default-directory))
           (che-test-store-wait (lambda () (che-session-store-handle-done-p handle)))
           (should (che-session-store-handle-committed-p handle)))
         (should (string= default-directory (file-name-as-directory target)))))
     (let ((loaded (che-session-load (che-session-id session))))
       (should (string= (file-name-as-directory target)
                        (che-session-working-directory loaded)))))))

(ert-deftest che-ui-change-directory-reports-a-missing-directory ()
  "A directory that does not exist is reported and changes nothing."
  (che-test-with-temp-dir
   (let ((messages nil))
     (with-temp-buffer
       (let ((original default-directory))
         (cl-letf (((symbol-function 'che-ui--insert-system-message)
                    (lambda (text) (push text messages))))
           (che-ui--change-directory (expand-file-name "missing-target/" temp-dir))
           (should (string= default-directory original))
           (should (string-match-p "not found" (car messages)))))))))

(ert-deftest che-ui-change-directory-accepts-fullwidth-path-punctuation ()
  "A path typed with fullwidth slash and tilde still resolves."
  (che-test-with-temp-dir
   (with-temp-buffer
     (cl-letf (((symbol-function 'che-ui--insert-system-message) #'ignore))
       (let* ((home (expand-file-name "home" temp-dir))
              (nested (expand-file-name "nested" home)))
         (make-directory nested t)
         (let ((process-environment (cons (concat "HOME=" home)
                                          process-environment)))
           (che-ui--change-directory "～／nested")
           (should (string= default-directory
                            (file-name-as-directory nested)))))))))

(ert-deftest che-ui-directory-command-target-reads-a-lone-cd ()
  "Only a lone cd is intercepted; a compound command reaches the shell."
  (should (equal "./fixture" (che-ui--directory-command-target "cd ./fixture")))
  (should (equal "~" (che-ui--directory-command-target "cd")))
  (should-not (che-ui--directory-command-target "cd ./fixture && ls"))
  (should-not (che-ui--directory-command-target "cd ./fixture; ls"))
  (should-not (che-ui--directory-command-target "cdate")))

(ert-deftest che-ui-cd-dash-goes-back-and-then-forward-again ()
  "Two `cd -' in a row return to where each started, as in a shell.

`-' used to be expanded as a path, so it named a directory called `-'
under the current one and the command reported it missing."
  (che-test-with-temp-dir
   (let ((first (file-name-as-directory (expand-file-name "one" temp-dir)))
         (second (file-name-as-directory (expand-file-name "two" temp-dir)))
         (messages nil))
     (make-directory first t)
     (make-directory second t)
     (with-temp-buffer
       (cl-letf (((symbol-function 'che-ui--insert-system-message)
                  (lambda (text) (push text messages))))
         (setq default-directory first)
         (che-ui--handle-shell-command (format "cd %s" second))
         (should (equal second default-directory))
         (che-ui--handle-shell-command "cd -")
         (should (equal first default-directory))
         (che-ui--handle-shell-command "cd -")
         (should (equal second default-directory)))))))

(ert-deftest che-ui-cd-dash-with-no-history-reports-instead-of-moving ()
  "And leaves the working directory alone."
  (che-test-with-temp-dir
   (let ((here (file-name-as-directory temp-dir))
         (messages nil))
     (with-temp-buffer
       (cl-letf (((symbol-function 'che-ui--insert-system-message)
                  (lambda (text) (push text messages))))
         (setq default-directory here)
         (setq che-shell-previous-directory nil)
         (che-ui--handle-shell-command "cd -")
         (should (equal here default-directory))
         (should (string-match-p "OLDPWD\\|上一个" (car messages))))))))

(ert-deftest che-ui-pushd-and-popd-walk-the-directory-stack ()
  "`pushd' remembers where it left and `popd' returns there."
  (che-test-with-temp-dir
   (let ((first (file-name-as-directory (expand-file-name "one" temp-dir)))
         (second (file-name-as-directory (expand-file-name "two" temp-dir)))
         (messages nil))
     (make-directory first t)
     (make-directory second t)
     (with-temp-buffer
       (cl-letf (((symbol-function 'che-ui--insert-system-message)
                  (lambda (text) (push text messages))))
         (setq default-directory first)
         (setq che-shell-directory-stack nil)
         (che-ui--handle-shell-command (format "pushd %s" second))
         (should (equal second default-directory))
         (che-ui--handle-shell-command "popd")
         (should (equal first default-directory))
         (che-ui--handle-shell-command "popd")
         (should (equal first default-directory))
         (should (string-match-p "popd\\|目录栈" (car messages))))))))

(ert-deftest che-ui-an-exported-variable-is-there-on-the-next-line ()
  "`export' is interpreted here, so it outlives the command that set it.

Sent to the shell it would set the variable in that one subshell and be
gone by the next command."
  (che-test-with-temp-dir
   (let ((seen nil)
         (messages nil))
     (with-temp-buffer
       (cl-letf (((symbol-function 'che-ui--insert-system-message)
                  (lambda (text) (push text messages)))
                 ((symbol-function 'che-ui--insert-shell-echo) #'ignore)
                 ((symbol-function 'che-ui--insert-shell-output) #'ignore)
                 ((symbol-function 'che-shell-job-start)
                  (lambda (_argv callback &optional _timeout)
                    (setq seen (getenv "CHAT_TEST_EXPORTED"))
                    (funcall callback "") nil)))
         (setq che-shell-environment nil)
         (che-ui--handle-shell-command "export CHAT_TEST_EXPORTED=yes")
         (che-ui--handle-shell-command "printenv CHAT_TEST_EXPORTED")
         (should (equal "yes" seen))
         (che-ui--handle-shell-command "unset CHAT_TEST_EXPORTED")
         (che-ui--handle-shell-command "printenv CHAT_TEST_EXPORTED")
         (should-not seen))))))

(ert-deftest che-ui-tab-never-starts-a-selection-session ()
  "TAB expands a prefix without giving RET a second meaning."
  (should (eq (lookup-key che-mode-map (kbd "TAB"))
              'che-ui-complete-input)))

(ert-deftest che-ui-repeat-shell-command-reruns-the-last-one ()
  "A doubled bang reruns the previous command and reports when there is none."
  (che-test-with-temp-dir
   (let ((ran nil)
         (messages nil))
     (with-temp-buffer
       (cl-letf (((symbol-function 'che-ui--insert-system-message)
                  (lambda (text) (push text messages)))
                 ((symbol-function 'che-ui--execute-shell-safe)
                  (lambda (cmd callback) (push cmd ran) (funcall callback "out") nil)))
         (che-ui--repeat-shell-command)
         (should-not ran)
         (should (string-match-p "repeat" (car messages)))
         (che-ui--handle-shell-command "echo one")
         (che-ui--repeat-shell-command)
         (should (equal '("echo one" "echo one") ran)))))))

(ert-deftest che-ui-shell-command-does-not-record-a-directory-change ()
  "A cd is not remembered as the command to repeat."
  (che-test-with-temp-dir
   (let ((ran nil))
     (with-temp-buffer
       (cl-letf (((symbol-function 'che-ui--insert-system-message) #'ignore)
                 ((symbol-function 'che-ui--execute-shell-safe)
                  (lambda (cmd callback) (push cmd ran) (funcall callback "out") nil)))
         (che-ui--handle-shell-command "echo one")
         (che-ui--handle-shell-command (concat "cd " temp-dir))
         (che-ui--repeat-shell-command)
         (should (equal '("echo one" "echo one") ran)))))))

(ert-deftest che-ui-execute-shell-safe-uses-a-real-shell-when-unrestricted ()
  "Typed pipes run asynchronously; restricted pipes retain the existing refusal."
  (che-test-with-shell-jobs
   (let ((che-ui-shell-unrestricted t) result job)
     (setq job (che-ui--execute-shell-safe "printf 'a\\nb\\n' | wc -l"
                                          (lambda (text) (setq result text))))
     (should-not result)
     (che-test-shell-job-wait (lambda () result))
     (should (string-match-p "\\`2" (string-trim result)))
     (should (che-shell-job-done job)))
   (let ((che-ui-shell-unrestricted nil) (che-tool-shell-enabled t) result)
     (should-not (che-ui--execute-shell-safe "printf x | wc -l" (lambda (text) (setq result text))))
     (should (string-prefix-p "Error:" result))
     (should (string-match-p "|" result))
     (should (string-match-p "own call" result)))))

(ert-deftest che-ui-slash-commands-cover-the-documented-names ()
  "Every command named in the help text has a handler."
  (dolist (name '("cancel" "pause" "hold" "resume" "stop"
                  "deadline" "help" "model" "send" "quick" "?" "cmd" "!"
                  "stage" "cd" "pwd" "new" "rename" "list" "save"
                  "clear" "goal" "plan" "repl" "auto"))
    (let ((handler (che-ui--command-handler name)))
      (should handler)
      (should (fboundp handler)))))

(ert-deftest che-ui-every-command-entry-is-complete ()
  "A table entry without a name or a callable handler is unreachable."
  (should che-ui--command-table)
  (dolist (entry che-ui--command-table)
    (let ((name (plist-get entry :name))
          (handler (plist-get entry :handler)))
      (should (stringp name))
      (should (not (string-empty-p name)))
      (should (fboundp handler)))))

(ert-deftest che-ui-control-command-limits-what-runs-during-a-response ()
  "Only explicitly independent controls run while a response is in flight."
  (should (che-ui--control-command (che-command-parse "/cancel")))
  (should (che-ui--control-command (che-command-parse "/pause")))
  (should (che-ui--control-command (che-command-parse "/hold")))
  (should (che-ui--control-command (che-command-parse "/resume")))
  (should (che-ui--control-command (che-command-parse "/stop")))
  (should (che-ui--control-command
           (che-command-parse "/deadline 2030-01-01T00:00:00Z repair")))
  (should (che-ui--control-command (che-command-parse "／model kimi")))
  (should (che-ui--control-command (che-command-parse "/repl status")))
  (should-not (che-ui--control-command (che-command-parse "/cd ./fixture")))
  (should-not (che-ui--control-command (che-command-parse "!ls")))
  (should-not (che-ui--control-command (che-command-parse "hello"))))

(ert-deftest che-ui-dispatch-routes-parsed-commands ()
  "Each command kind reaches its handler, and unknown slash names fail."
  (let ((calls nil))
    (cl-letf (((symbol-function 'che-ui--command-shell)
               (lambda (arg) (push (cons 'shell arg) calls)))
              ((symbol-function 'che-ui--repeat-shell-command)
               (lambda () (push '(repeat) calls)))
              ((symbol-function 'che-ui--command-quick)
               (lambda (arg) (push (cons 'quick arg) calls)))
              ((symbol-function 'che-ui--command-cd)
               (lambda (arg) (push (cons 'cd arg) calls)))
              ((symbol-function 'che-ui--send-user-message)
               (lambda (arg &optional _parts _metadata)
                 (push (cons 'message arg) calls))))
      (che-ui--dispatch-command (che-command-parse "！ls -l"))
      (che-ui--dispatch-command (che-command-parse "！！"))
      (che-ui--dispatch-command (che-command-parse "？why"))
      (che-ui--dispatch-command (che-command-parse "／cd ./fixture"))
      (should-error
       (che-ui--dispatch-command (che-command-parse "/wiki-lint now"))
       :type 'user-error)
      (che-ui--dispatch-command (che-command-parse "\\!literal"))
      (che-ui--dispatch-command (che-command-parse "plain text"))
      (should (equal '((shell . "ls -l")
                       (repeat)
                       (quick . "why")
                       (cd . "./fixture")
                       (message . "!literal")
                       (message . "plain text"))
                     (nreverse calls))))))

;; ------------------------------------------------------------------
;; Getting around the input area
;; ------------------------------------------------------------------

(ert-deftest che-ui-beginning-of-input-stops-after-the-prompt ()
  "The prompt is buffer text, so the line begins before it.

Landing there is not harmless: typing inserts outside the input area and
`C-k' takes the prompt with it."
  (with-temp-buffer
    (che-ui--setup-input-area)
    (insert "some text")
    (che-ui-beginning-of-input)
    (should (= (point) (marker-position che-ui--input-overlay)))
    (should-not (= (point) (line-beginning-position)))))

(ert-deftest che-ui-beginning-of-input-still-works-on-a-second-line ()
  "Inside a multi-line message the line start is what is wanted."
  (with-temp-buffer
    (che-ui--setup-input-area)
    (insert "first line\nsecond line")
    (che-ui-beginning-of-input)
    (should (= (point) (line-beginning-position)))
    (should (looking-at "second line"))))

(ert-deftest che-ui-beginning-of-input-outside-the-input-area ()
  "Above the prompt it is an ordinary movement command."
  (with-temp-buffer
    (insert "transcript line\n")
    (che-ui--setup-input-area)
    (goto-char (point-min))
    (end-of-line)
    (che-ui-beginning-of-input)
    (should (= (point) (point-min)))))

;; ------------------------------------------------------------------
;; Completing what you are typing
;; ------------------------------------------------------------------

(ert-deftest che-ui-a-leading-slash-offers-commands-not-directories ()
  "`/' at the prompt is a command, and answering with the root directory
is answering a different question."
  (with-temp-buffer
    (che-ui--setup-input-area)
    (insert "/")
    (let ((completion (che-ui--command-completion-at-point)))
      (should completion)
      (should (member "help" (nth 2 completion)))
      (should (member "cmd" (nth 2 completion))))
    ;; And the path completion declines it, so the two cannot both fire.
    (should-not (che-ui--path-completion-at-point))))

(ert-deftest che-ui-a-partial-command-narrows-to-it ()
  "Completion starts after the slash, so the names match directly."
  (with-temp-buffer
    (che-ui--setup-input-area)
    (insert "/he")
    (let ((completion (che-ui--command-completion-at-point)))
      (should completion)
      (should (equal (buffer-substring-no-properties (nth 0 completion)
                                                     (nth 1 completion))
                     "he")))))

(ert-deftest che-ui-passive-command-hints-use-prefix-and-lexical-order ()
  "The hint is a view of the command table, not a second command registry."
  (with-temp-buffer
    (che-ui--setup-input-area)
    (insert "/s")
    (let* ((che-input-hint-sort-order 'alphabetical)
           (model (che-ui--command-hint-model))
           (names (mapcar #'che-input-hint-candidate-display
                          (che-input-hint-visible-candidates model))))
      (should (equal names '("/save" "/send" "/stage" "/stop"
                              "/system-prompt"))))
    (insert " argument")
    (should-not (che-ui--command-hint-model))))

(ert-deftest che-ui-a-selection-in-the-live-tail-is-not-overwritten ()
  "Streaming waits for a reader who is selecting, then catches up.

A live redraw under an active selection destroys it: the reader who is about to
copy an answer watches the text change under the cursor.  The tail keeps still
while the selection lasts and the whole backlog is drawn when it is released."
  (che-test-with-temp-dir
   (let* ((che-session-directory temp-dir)
          (session (che-session-create "Copy" 'kimi)))
     (with-temp-buffer
       (setq-local che--current-session session)
       (che-ui-setup-buffer session)
       (setq-local che-ui--live-response-content "first half")
       (che-ui--render-live-region)
       (let ((before (buffer-substring-no-properties
                      (marker-position che-ui--live-start)
                      (marker-position che-ui--messages-end))))
         (should (string-match-p "first half" before))
         ;; The reader selects inside the live tail.
         (set-mark (marker-position che-ui--live-start))
         (goto-char (marker-position che-ui--messages-end))
         (activate-mark)
         ;; The next chunk arrives while the selection is held.
         (setq che-ui--live-response-content "first half and the rest")
         (che-ui--render-live-region)
         (should che-ui--live-redraw-pending)
         (should-not (string-match-p
                      "the rest"
                      (buffer-substring-no-properties
                       (marker-position che-ui--live-start)
                       (marker-position che-ui--messages-end))))
         ;; Letting go applies the backlog in one go.
         (deactivate-mark)
         (che-ui--flush-deferred-live-redraw)
         (should-not che-ui--live-redraw-pending)
         (should (string-match-p
                  "the rest"
                  (buffer-substring-no-properties
                   (marker-position che-ui--live-start)
                   (marker-position che-ui--messages-end)))))))))

(ert-deftest che-ui-a-slash-prefix-paints-the-matching-commands ()
  "Typing a slash prefix paints the command list, and narrows as it grows.

The hint model and the hint engine are both covered on their own; what this
covers is the link between them -- the overlay a reader actually sees -- because
a list that is computed and never painted is indistinguishable from no list at
all, which is what it looked like from outside."
  (with-temp-buffer
    ;; The hint is painted as an overlay positioned by screen rows, so the
    ;; buffer has to be in a window for the measurement to mean anything.
    (set-window-buffer (selected-window) (current-buffer))
    (che-ui--setup-input-area)
    ;; `che-mode' registers these; a bare buffer has to do it itself, which is
    ;; also the reminder that a buffer created before the wiring existed looks
    ;; exactly like a buffer where hints were never implemented.
    (setq-local che-input-hint-providers nil)
    (che-input-hint-register-provider #'che-ui--command-hint-model t)
    (let ((after-string (lambda ()
                          (and (overlayp che-input-hint--overlay)
                               (or (overlay-get che-input-hint--overlay 'after-string)
                                   (overlay-get che-input-hint--overlay 'before-string))))))
      ;; "/" offers the commands, not the root directory.  The list is capped
      ;; at ten rows, so the assertion names one that is inside the cap.
      (insert "/")
      (che-input-hint-refresh-after-command)
      (let ((text (funcall after-string)))
        (should text)
        (should (string-match-p "/approve" text))
        (should-not (string-match-p "projects" text)))
      ;; "/s" narrows to the commands that still match.
      (insert "s")
      (che-input-hint-refresh-after-command)
      (let ((text (funcall after-string)))
        (should text)
        (should (string-match-p "/send" text))
        (should (string-match-p "/stop" text))
        (should-not (string-match-p "/approve" text)))
      ;; A full-width solidus, which is what an input method produces for a
      ;; slash, behaves like a slash rather than like a path.
      (delete-char -2)
      (insert "／s")
      (che-input-hint-refresh-after-command)
      (let ((text (funcall after-string)))
        (should text)
        (should (string-match-p "/send" text)))
      (delete-char -2)
      ;; A prefix nothing matches paints nothing rather than an empty frame.
      (insert "/zzzz")
      (che-input-hint-refresh-after-command)
      (should-not (funcall after-string)))))

(ert-deftest che-ui-passive-command-hints-can-sort-by-session-frequency ()
  (che-test-with-temp-dir
   (let* ((che-session-directory temp-dir)
          (che-session-auto-save nil)
          (session (che-session-create "Hints" 'kimi)))
     (with-temp-buffer
       (setq-local che--current-session session)
       (che-ui--setup-input-area)
       (che-ui--record-command-usage "stage")
       (che-ui--record-command-usage "send")
       (che-ui--record-command-usage "send")
       (should (vectorp (che-session-metadata-get
                         session :che-ui-command-usage)))
       (insert "/s")
       (let* ((che-input-hint-sort-order 'frequency)
              (model (che-ui--command-hint-model))
              (names (mapcar #'che-input-hint-candidate-display
                             (che-input-hint-visible-candidates model))))
         (should (equal names '("/send" "/stage" "/save" "/stop"
                                "/system-prompt"))))))))

(ert-deftest che-ui-command-usage-discards-invalid-rebuildable-state ()
  (che-test-with-temp-dir
   (let* ((che-session-directory temp-dir)
          (che-session-auto-save nil)
          (session (che-session-create "Hints" 'kimi)))
     (che-session-metadata-set
      session :che-ui-command-usage
      '((obsoleteField . t) (counts . [])))
     (should-not (che-ui--command-usage-records session)))))

(ert-deftest che-ui-tab-completes-one-command-without-a-frontend ()
  (with-temp-buffer
    (che-ui--setup-input-area)
    (insert "/he")
    (setq-local completion-at-point-functions
                '(che-ui--command-completion-at-point))
    (let (frontend-called)
      (cl-letf (((symbol-function 'completion-at-point)
                 (lambda () (setq frontend-called t)))
                ((symbol-function 'completion-in-region)
                 (lambda (&rest _) (setq frontend-called t))))
        (che-ui-complete-input))
      (should-not frontend-called))
    (should (string-suffix-p "/help" (buffer-string)))))

(ert-deftest che-ui-tab-stops-at-the-longest-common-prefix ()
  (with-temp-buffer
    (insert "s")
    (setq-local completion-at-point-functions
                (list (lambda ()
                        (list (point-min) (point-max)
                              '("send" "sender" "sending")))))
    (che-ui-complete-input)
    (should (equal (buffer-string) "send"))
    ;; A second TAB has no additional common prefix and remains a no-op.
    (che-ui-complete-input)
    (should (equal (buffer-string) "send"))))

(ert-deftest che-ui-tab-completes-a-path-only-when-explicitly-pressed ()
  (che-test-with-temp-dir
   (let* ((doc-dir (expand-file-name "docs" temp-dir))
          (session (che-session-create "Path TAB" 'kimi)))
     (make-directory doc-dir t)
     (with-temp-file (expand-file-name "guide.md" doc-dir) (insert "hello"))
     (with-temp-buffer
       (setq-local che--current-session session)
       (setq-local default-directory temp-dir)
       (che-ui--setup-input-area)
       (insert "docs/gu")
       (setq-local completion-at-point-functions
                   '(che-ui--command-completion-at-point
                     che-ui--path-completion-at-point))
       (che-ui-complete-input)
       (should (string-suffix-p "docs/guide.md" (buffer-string)))))))

(ert-deftest che-ui-a-second-slash-makes-it-a-path-again ()
  "a full filesystem path is a path.  The ambiguity resolves as soon as it can."
  (with-temp-buffer
    (che-ui--setup-input-area)
    (insert temporary-file-directory)
    (should-not (che-ui--command-completion-at-point))
    (should (che-ui--path-completion-at-point))))

(ert-deftest che-ui-a-slash-mid-message-is-a-path ()
  "Only the slash that opens the input is a command."
  (with-temp-buffer
    (che-ui--setup-input-area)
    (insert "look at /")
    (should-not (che-ui--command-completion-at-point))
    (should (che-ui--path-completion-at-point))))

;; ------------------------------------------------------------------
;; Shell output
;; ------------------------------------------------------------------

(ert-deftest che-ui-expands-tabs-against-shell-tab-stops ()
  "`ls -C' pads columns with tabs and counts on stops every eight.

A buffer set to any other `tab-width' -- four is a common default --
renders that output ragged, so the tabs are expanded here instead."
  (should (equal (che-ui--expand-tabs "ab\tc") "ab      c"))
  (should (equal (che-ui--expand-tabs "abcdefgh\tc")
                 (concat "abcdefgh" (make-string 8 ?\s) "c")))
  ;; Two columns that started aligned stay aligned.
  (let* ((expanded (che-ui--expand-tabs "a\t\tx\nlonger-name\tx"))
         (lines (split-string expanded "\n")))
    (should (= (string-match "x" (nth 0 lines))
               (string-match "x" (nth 1 lines))))))

(ert-deftest che-ui-expands-tabs-by-display-width ()
  "A line of CJK output lands where the shell meant it to."
  (let* ((expanded (che-ui--expand-tabs "中文\tx"))
         (column (string-width (substring expanded
                                          0 (string-match "x" expanded)))))
    (should (= column 8))))

(ert-deftest che-ui-leaves-text-without-tabs-alone ()
  "The common case pays nothing."
  (should (equal (che-ui--expand-tabs "plain output\n") "plain output\n")))

(ert-deftest che-ui-shell-colour-becomes-a-face-not-noise ()
  "Tools emit SGR escapes when they think they have a terminal."
  (let ((decorated (che-ui--decorate-shell-text "\e[31mred\e[0m tail")))
    (should-not (string-match-p "\e\\[" decorated))
    (should (string-match-p "red" decorated))
    (should (string-match-p "tail" decorated))))

(ert-deftest che-ui-a-shell-line-is-marked-as-one ()
  "The command is what you search a transcript for, so it stands out."
  (with-temp-buffer
    (setq-local che-ui--messages-end (point-max-marker))
    (che-ui--insert-shell-echo "ls -l")
    (goto-char (point-min))
    (should (search-forward "ls -l" nil t))
    (let ((face (get-text-property (- (point) 1) 'face)))
      (should (eq face 'che-ui-shell-command-face)))))

(ert-deftest che-ui-shell-output-keeps-the-colour-it-asked-for ()
  "The base face is appended, so it sits under the output's own colour."
  (with-temp-buffer
    (setq-local che-ui--messages-end (point-max-marker))
    (che-ui--insert-shell-output "\e[31mred\e[0m plain")
    (goto-char (point-min))
    (should (search-forward "red" nil t))
    (let ((faces (get-text-property (- (point) 1) 'face)))
      ;; The output's colour is still there, with the base face behind it.
      (should (memq 'che-ui-shell-output-face (ensure-list faces)))
      (should (> (length (ensure-list faces)) 1)))
    (should (search-forward "plain" nil t))
    (should (memq 'che-ui-shell-output-face
                  (ensure-list (get-text-property (- (point) 1) 'face))))))

;; ------------------------------------------------------------------
;; Help
;; ------------------------------------------------------------------

(ert-deftest che-ui-help-is-a-command-you-can-type ()
  "`/help' is the first thing someone types when they are stuck.

It used to fall through to the model as ordinary text, which answered a
request for the command list with a tool error."
  (should (che-ui--command-handler "help"))
  (should (eq (che-ui--command-handler "help") 'che-ui--command-help)))

(ert-deftest che-ui-help-works-while-a-response-is-running ()
  "Being stuck is not less true while the model is talking."
  (should (che-ui--control-command (che-command-parse "/help"))))

(ert-deftest che-ui-help-on-a-topic-shows-the-lines-that-mention-it ()
  "The whole help is long; a topic is the way in."
  (with-temp-buffer
    (setq-local che-ui--messages-end (point-max-marker))
    (che-ui--command-help "auto")
    (let ((shown (buffer-substring-no-properties (point-min) (point-max))))
      (should (string-match-p "auto" shown))
      (should-not (string-match-p "Quote active region" shown)))))

(ert-deftest che-ui-help-takes-a-fullwidth-topic ()
  "A topic is matched against the help text, so it is folded like a name."
  (with-temp-buffer
    (setq-local che-ui--messages-end (point-max-marker))
    (che-ui--command-help "ａｕｔｏ")
    (let ((shown (buffer-substring-no-properties (point-min) (point-max))))
      (should (string-match-p "auto" shown))
      (should-not (string-match-p "Quote active region" shown)))))

(ert-deftest che-ui-help-on-an-unknown-topic-says-so ()
  "Silence would read as a broken command."
  (with-temp-buffer
    (setq-local che-ui--messages-end (point-max-marker))
    (che-ui--command-help "nonsense-topic")
    (should (string-match-p
             "Nothing in the help"
             (buffer-substring-no-properties (point-min) (point-max))))))

;; ------------------------------------------------------------------
;; The default command
;; ------------------------------------------------------------------

(defmacro che-ui-auto-test--with-session (&rest body)
  "Evaluate BODY in a buffer holding a saved session and a stubbed shell."
  (declare (indent 0))
  `(che-test-with-temp-dir
    (let* ((che-session-directory temp-dir)
           (session (che-session-create "Auto" 'kimi))
           (shell-calls nil)
           (sent nil))
      (with-temp-buffer
        (setq-local che--current-session session)
        (che-ui-setup-buffer session)
        (cl-letf (((symbol-function 'che-ui--handle-shell-command)
                  (lambda (command) (push command shell-calls)))
                  ((symbol-function 'che-ui--send-user-message)
                   (lambda (content &optional _parts metadata)
                     (when (plist-get metadata :staged-message-ids)
                       (che-ui--set-stage nil))
                     (push content sent))))
          ,@body)))))

(ert-deftest che-ui-a-blanked-transcript-is-rebuilt-from-the-record ()
  "A conversation region that lost its text does not stay blank.

An append-only draw believes what is on screen is already drawn, so text that
was removed under it stayed removed: the page showed the input prompt at the
top and nothing under it until the buffer was reopened.  The record is the
truth, so the screen is rebuilt from it and the repair is recorded."
  (che-test-with-temp-dir
   (let* ((che-session-directory temp-dir)
          (session (che-session-create "Blank repair" 'kimi))
          (events nil)
          (che-event-observer-functions
           (list (lambda (event) (push event events)))))
     (che-session-add-message
      session (make-che-message :id "u-blank" :role :user
                                 :content "第一问" :timestamp (current-time)))
     (che-session-add-message
      session (make-che-message :id "a-blank" :role :assistant
                                 :content "唯一回答" :timestamp (current-time)))
     (with-temp-buffer
       (setq-local che--current-session session)
       (che-ui-setup-buffer session)
       (should (string-match-p "唯一回答" (buffer-string)))
       ;; The drawn transcript goes away without the record changing, which is
       ;; what a torn redraw or an interrupted rewrite leaves behind.
       (let ((inhibit-read-only t))
         (delete-region (marker-position che-ui--conversation-start)
                        (marker-position che-ui--messages-end)))
       (should-not (string-match-p "唯一回答" (buffer-string)))
       (che-ui--repair-presentation-invariants)
       ;; Rebuilt from the record, with the prompt still below the messages.
       (should (string-match-p "唯一回答" (buffer-string)))
       (should (string-match-p
                "唯一回答"
                (buffer-substring-no-properties
                 (marker-position che-ui--conversation-start)
                 (marker-position che-ui--messages-end))))
       (should (> (marker-position che-ui--input-overlay)
                  (marker-position che-ui--messages-end)))
       (should (seq-find (lambda (event)
                           (eq (che-event-type event)
                               'presentation-invariant-repaired))
                         events))))))

(ert-deftest che-ui-programmatic-send-uses-canonical-admission ()
  "API sends are durable without consuming the visible editing state."
  (che-test-with-temp-dir
   (let* ((che-session-directory temp-dir)
          (session (che-session-create "Programmatic send" 'kimi))
          (pending-part
           (che-content-part-create
            :type 'file :attachment-id "attachment-pending"
            :name "pending.txt" :mime-type "text/plain"
            :size 7 :sha256 (make-string 64 ?a)))
          entry)
     (with-temp-buffer
       (setq-local che--current-session session)
       (che-ui-setup-buffer session)
       (goto-char (point-max))
       (insert "visible draft")
       (setq-local che-ui--pending-content-parts (list pending-part))
       (cl-letf (((symbol-function 'che-ui--get-response) #'ignore))
         (setq entry
               (che-ui-submit-message "  API message  " 'incorporate)))
       (should (che-user-input-entry-p entry))
       (should (equal "emacs-api"
                      (che-user-input-entry-source-surface entry)))
       (should (eq 'send (che-user-input-entry-action entry)))
       (should (eq 'executed (che-user-input-entry-outcome entry)))
       (should (equal "  API message  "
                      (che-user-input-entry-text entry)))
       (should (equal "API message"
                      (che-user-input-entry-dispatch-text entry)))
       (should (che-user-input-entry-checkpoint-id entry))
       (should (equal (list pending-part) che-ui--pending-content-parts))
       (should (string-suffix-p
                "visible draft"
                (buffer-substring-no-properties
                 (marker-position che-ui--input-overlay) (point-max))))
       (should (equal '("API message")
                      (mapcar #'che-message-content
                              (che-session-messages session))))))))

(ert-deftest che-ui-programmatic-command-uses-the-command-registry ()
  "API commands record one durable local operation and reject unknown names."
  (che-test-with-temp-dir
   (let* ((che-session-directory temp-dir)
          (session (che-session-create "Programmatic command" 'kimi))
          entry
          mode-entry)
     (with-temp-buffer
       (setq-local che--current-session session)
       (che-ui-setup-buffer session)
       (setq entry (che-ui-submit-command "pwd"))
       (should (che-user-input-entry-p entry))
       (should (equal "emacs-api"
                      (che-user-input-entry-source-surface entry)))
       (should (eq 'command (che-user-input-entry-action entry)))
       (should (eq 'executed (che-user-input-entry-outcome entry)))
       (should (equal "pwd" (che-user-input-entry-command-name entry)))
       (setq mode-entry (che-ui-submit-command "/send queue"))
       (should (eq 'command (che-user-input-entry-action mode-entry)))
       (should (eq 'executed (che-user-input-entry-outcome mode-entry)))
       (should (equal "send"
                      (che-user-input-entry-command-name mode-entry)))
       (should (eq 'queue (che-ui-send-mode)))
       (should-error (che-ui-submit-command "/does-not-exist")
                     :type 'user-error)
       (should (= 2 (length (plist-get
                             (che-user-input-query session :limit 10)
                             :entries))))))))

(ert-deftest che-ui-run-controls-share-command-and-button-paths ()
  "Slash commands and the shelf button invoke the same Agent controls."
  (che-ui-auto-test--with-session
    (let ((che-ui--active-agent-run 'live-run)
          calls)
      (cl-letf (((symbol-function 'che-agent-active-p) (lambda (_run &rest _arguments) t))
                ((symbol-function 'che-agent-pause)
                 (lambda (_run &rest _arguments) (push 'pause calls) 'paused))
                ((symbol-function 'che-agent-hold)
                 (lambda (_run &rest _arguments) (push 'hold calls) 'held))
                ((symbol-function 'che-agent-resume)
                 (lambda (_run &rest _arguments) (push 'resume calls) t))
                ((symbol-function 'che-agent-stop)
                 (lambda (_run &rest _arguments) (push 'stop calls) t))
                ((symbol-function 'che-ui--record-run-control-message)
                 (lambda (&rest _args) nil)))
        (che-ui--command-pause "")
        (che-ui--command-hold "")
        (che-ui--command-resume "")
        (che-ui--command-stop "")
        (che-ui--command-cancel "")
        (che-ui-stop-run-from-shelf nil)
        (should (equal '(stop stop stop resume hold pause) calls))))))

(ert-deftest che-ui-resume-lazily-attaches-a-durable-run ()
  "A reopened buffer can resume its paused run without a stale live pointer."
  (let ((session (make-che-session :id "session-attach"))
        (record
         (che-run-intervention-create-record
          :run-id "run-attach" :session-id "session-attach" :state 'paused
          :execution-context
          '((provider . "kimi") (model . "k3-256k")
            (transport . "sync"))))
        (fake-run 'attached-run)
        attached-config)
    (with-temp-buffer
      (setq-local che--current-session session)
      (setq-local che-ui--active-agent-run nil)
      (cl-letf (((symbol-function 'che-agent-active-p)
                 (lambda (run) (eq run fake-run)))
                ((symbol-function 'che-run-intervention-active)
                 (lambda (_session) record))
                ((symbol-function 'che-agent-attach)
                 (lambda (config)
                   (setq attached-config config)
                   fake-run))
                ((symbol-function 'che-ui--begin-request)
                 (lambda (&rest _args) "request-attach"))
                ((symbol-function 'che-ui--make-agent-event-handler)
                 (lambda (&rest _args) #'ignore)))
        (should (eq fake-run (che-ui--active-run-or-error 'resume)))
        (should (eq session (plist-get attached-config :session)))
        (should (equal "run-attach" (plist-get attached-config :run-id)))
        (should (eq fake-run che-ui--active-agent-run))))))

(ert-deftest che-ui-run-control-ack-keeps-original-session-after-switch ()
  "The accepted control stays with its Session after the UI switches."
  (let ((session (make-che-session :id "control-original"))
        (other (make-che-session :id "control-other"))
        callback recorded)
    (with-temp-buffer
      (setq-local che--current-session session)
      (cl-letf (((symbol-function 'che-ui--active-run-or-error)
                 (lambda (&rest _) 'owned-run))
                ((symbol-function 'che-agent-pause)
                 (lambda (_run _id continuation)
                   (setq callback continuation) 'pending-handle))
                ((symbol-function 'che-ui--record-run-control-message)
                 (lambda (operation record owner buffer)
                   (setq recorded (list operation record owner buffer)))))
        (should (eq 'pending-handle (che-ui--run-control 'pause)))
        (should-not recorded)
        (setq che--current-session other)
        (funcall callback 'committed-record)
        (should (equal (seq-take recorded 2) '(pause committed-record)))
        (should (eq session (nth 2 recorded)))
        (should (eq (current-buffer) (nth 3 recorded)))))))

(ert-deftest che-ui-run-control-persists-a-system-detail-record ()
  "An accepted control remains visible and auditable after buffer reload."
  (che-test-with-temp-dir
   (let* ((che-session-directory temp-dir)
          (che-session-auto-save t)
          (session (che-session-create "Control record" 'kimi))
          (run-id "run-control-record")
          (run (che-agent--run-create
                :provider 'kimi :session session :run-id run-id
                :messages nil :max-steps 10)))
     (che-test-response-open session run-id :phase 'model-request)
     (with-temp-buffer
       (setq-local che--current-session session)
       (setq-local che-ui--active-agent-run run)
       (che-ui-setup-buffer session)
       (che-ui--command-pause "")
       (should-not (che-session-messages session))
       ;; Pending repetition has no second acceptance report.
       (che-ui--command-pause "")
       (che-test-store-wait (lambda () (null (che-session-pending-intents session))))
       (should (= 1 (length (che-session-messages session))))
       (let* ((saved (car (last (che-session-messages session))))
              (metadata (che-message-metadata saved)))
         (should (eq :system (che-message-role saved)))
         (should (eq 'pause (plist-get metadata :run-control)))
         (should (equal run-id (plist-get metadata :run-id)))
         (should (string-match-p
                  "Run control accepted: pause"
                  (buffer-substring-no-properties (point-min) (point-max)))))
       (che-test-close-owned-session-writers (list temp-dir))
       (let* ((reloaded (che-session-load (che-session-id session)))
              (saved (car (last (che-session-messages reloaded)))))
         (should (equal "pause"
                        (plist-get (che-message-metadata saved)
                                   :run-control))))))))

(ert-deftest che-ui-window-anchors-mark-a-tail-window-as-riding-the-tail ()
  "A window start inside text about to be replaced is not a position.

It is a window riding the end of the buffer, and the marker that would have
named its line collapses onto the replaced range's start when that text goes."
  (with-temp-buffer
    (insert (make-string 200 ?x))
    (set-window-buffer (selected-window) (current-buffer))
    (set-window-start (selected-window) 50)
    (let ((anchors (che-ui--window-start-anchors 40 60)))
      (should (plist-get (car anchors) :tail))
      (should (= 50 (marker-position (plist-get (car anchors) :start)))))
    (let ((anchors (che-ui--window-start-anchors 60 80)))
      (should-not (plist-get (car anchors) :tail)))))

(ert-deftest che-ui-restoring-anchors-leaves-a-tail-window-to-redisplay ()
  "A tail-riding window is not moved at all, which is what keeps it on the end.

Restoring the collapsed marker would park the window on the boundary of the
text that was replaced -- and where that boundary is the input area, the prompt
becomes the first line of the window with the rest of the window past the end of
the buffer."
  (with-temp-buffer
    (insert (make-string 200 ?x))
    (set-window-buffer (selected-window) (current-buffer))
    (set-window-start (selected-window) 50)
    (let ((calls nil)
          (original (symbol-function 'set-window-start)))
      (cl-letf (((symbol-function 'set-window-start)
                 (lambda (window &optional start noredisplay)
                   (push start calls)
                   (funcall original window start noredisplay))))
        (che-ui--restore-window-start-anchors
         (che-ui--window-start-anchors 40 60)))
      (should-not calls))))

(ert-deftest che-ui-a-shelf-rewrite-does-not-park-the-window-on-the-prompt ()
  "A task ending rewrites the shelf; a reader at the bottom stays there.

The shelf is replaced whenever a task ends.  A window start inside the shelf
text used to be restored from a marker that collapsed to the shelf boundary,
leaving the reader on a page whose only text was the input prompt."
  (che-test-with-temp-dir
   (let* ((che-session-directory temp-dir)
          (session (che-session-create "Shelf anchor" 'kimi))
          (event (che-event-create :type 'run-intervention-boundary-reached))
          (calls nil)
          (original (symbol-function 'set-window-start)))
     (che-test-response-open session "run-anchor" :phase 'model-request)
     (che-run-intervention-register-runtime session "run-anchor" 'live-run)
     (unwind-protect
         (with-temp-buffer
           (set-window-buffer (selected-window) (current-buffer))
           (setq-local che--current-session session)
           (che-ui-setup-buffer session)
           (setq-local che-ui--work-shelf-open t)
           (che-ui--render-work-shelf)
           ;; The reader is at the bottom, so the window starts inside the
           ;; shelf text: the case a marker cannot name.
           (set-window-start (selected-window)
                             (marker-position che-ui--work-shelf-start))
           (cl-letf (((symbol-function 'set-window-start)
                      (lambda (window &optional start noredisplay)
                        (push start calls)
                        (funcall original window start noredisplay))))
             (che-ui--refresh-work-shelf-sections event))
           (should-not calls))
       (che-run-intervention-unregister-runtime
        session "run-anchor" 'live-run)))))

(ert-deftest che-ui-run-shelf-refresh-is-point-stable-at-high-frequency ()
  "A thousand Run refreshes preserve the input draft and cursor exactly."
  (che-test-with-temp-dir
   (let* ((che-session-directory temp-dir)
          (session (che-session-create "Run refresh" 'kimi))
          (event (che-event-create :type 'run-intervention-boundary-reached)))
     (che-test-response-open session "run-refresh" :phase 'model-request)
     (che-run-intervention-register-runtime session "run-refresh" 'live-run)
     (unwind-protect
         (with-temp-buffer
           (setq-local che--current-session session)
           (che-ui-setup-buffer session)
           (setq-local che-ui--work-shelf-open t)
           (che-ui--render-work-shelf)
           (goto-char (point-max))
           (insert "draft remains here")
           (let ((original-point (point)))
             (dotimes (_ 1000)
               (che-ui--refresh-work-shelf-sections event))
             (should (= original-point (point)))
             (should (equal "draft remains here" (che-ui--input-text))))
           (let ((rendered (buffer-substring-no-properties
                            che-ui--work-shelf-start che-ui--work-shelf-end)))
             (should (= 1 (how-many "Run \\[" (point-min) (point-max))))
             (should (string-match-p "■ Stop" rendered))))
       (che-run-intervention-unregister-runtime
        session "run-refresh" 'live-run)))))

(ert-deftest che-ui-context-shelf-refresh-is-point-and-window-stable ()
  "A thousand Context refreshes preserve draft, cursor, and reading position."
  (che-test-with-temp-dir
   (let* ((che-session-directory temp-dir)
          (che-session-wire--sequences (make-hash-table :test 'equal))
          (che-session-wire--sizes (make-hash-table :test 'equal))
          (session (che-session-create "Context refresh" 'kimi))
          (event (che-event-create :type 'context-budget-updated)))
     (che-context-budget-record-snapshot
      session '(:window 1000 :usable 850 :used 340 :protected 40
                :protected-cap 297 :compactable 300 :should-compact nil)
      'kimi "k3-256k")
     (che-test-store-wait (lambda () (null (che-session-pending-intents session))))
     (with-temp-buffer
       (setq-local che--current-session session)
       (che-ui-setup-buffer session)
       (setq-local che-ui--work-shelf-open t)
       (che-ui--render-work-shelf)
       (goto-char (point-max))
       (insert "context draft remains here")
       (let ((original-point (point))
             (original-window-start (window-start (selected-window))))
         (dotimes (_ 1000)
           (che-ui--refresh-work-shelf-sections event))
         (should (= original-point (point)))
         (should (= original-window-start (window-start (selected-window))))
         (should (equal "context draft remains here" (che-ui--input-text))))
       (should (= 1 (how-many "Context 40%" (point-min) (point-max))))))))

(ert-deftest che-ui-ret-sends-once-while-a-passive-hint-exists ()
  "A display overlay cannot turn RET into candidate acceptance."
  (che-ui-auto-test--with-session
    (goto-char (point-max))
    (insert "/send hello")
    (setq-local che-input-hint--overlay
                (make-overlay (point) (point)))
    (overlay-put che-input-hint--overlay 'after-string "\n  /send")
    (che-ui-send-message)
    (should (equal sent '("hello")))
    (should-not che-input-hint--overlay)))

(ert-deftest che-ui-auto-is-off-until-a-repeatable-command-runs ()
  "Plain input goes to the model until something claims it."
  (che-ui-auto-test--with-session
    (should (equal (che-ui-default-command) che-ui-baseline-command))
    (should-not (che-ui-default-command-claimed-p))
    (che-ui--dispatch-command (che-command-parse "hello there"))
    (should (equal sent '("hello there")))
    (should-not shell-calls)))

(ert-deftest che-ui-a-shell-command-claims-plain-input ()
  "Shell work comes in runs, so the prefix is needed once."
  (che-ui-auto-test--with-session
    (che-ui--dispatch-command (che-command-parse "!ls"))
    (should (equal (che-ui-default-command) "cmd"))
    (che-ui--dispatch-command (che-command-parse "pwd"))
    (should (equal shell-calls '("pwd" "ls")))
    ;; The model was never asked, which is the whole point and also the
    ;; risk: it has to be visible.
    (should-not sent)))

(ert-deftest che-ui-auto-takes-a-fullwidth-command-name ()
  "`/auto' reads its argument as a command name, so it folds it.

The parser cannot: the same position after `/cmd' is a shell body, where a
fullwidth character may be what was meant."
  (che-ui-auto-test--with-session
    (che-ui--dispatch-command (che-command-parse "／ａｕｔｏ\u3000ｃｍｄ"))
    (should (equal (che-ui-default-command) "cmd"))
    (che-ui--dispatch-command (che-command-parse "/auto ｏｆｆ"))
    (should-not (che-ui-default-command-claimed-p))))

(ert-deftest che-ui-auto-says-so-in-the-status-line ()
  "A mode nobody can see is a mode that eats prose."
  (che-ui-auto-test--with-session
    (che-ui--dispatch-command (che-command-parse "!ls"))
    (should (string-match-p "auto: /cmd" (che-ui--status-line session)))
    (should (string-match-p
             "auto: /cmd"
             (buffer-substring-no-properties (point-min) (point-max))))))

(ert-deftest che-ui-auto-off-returns-plain-input-to-the-model ()
  "There is a way back, and it is one command."
  (che-ui-auto-test--with-session
    (che-ui--dispatch-command (che-command-parse "!ls"))
    (che-ui--dispatch-command (che-command-parse "/auto off"))
    (should-not (che-ui-default-command-claimed-p))
    (che-ui--dispatch-command (che-command-parse "hello"))
    (should (equal sent '("hello")))
    (should (equal shell-calls '("ls")))
    (should-not (string-match-p "auto:" (che-ui--status-line session)))))

(ert-deftest che-ui-asking-the-model-gets-you-out-of-shell-mode ()
  "A question hands plain input back, whichever way it is asked.

This is the bug this design replaced.  With only `/cmd' able to hold
plain input, a session that had run one shell command stayed a shell: an
explicit question worked, and then the next line went to the shell again.
Every way of reaching the model now releases the claim."
  (che-ui-auto-test--with-session
    (cl-letf (((symbol-function 'che-ui--handle-direct-query) #'ignore))
      (che-ui--dispatch-command (che-command-parse "!ls"))
      (should (equal (che-ui-default-command) "cmd"))
      ;; The `?' shorthand, which is what a reader reaches for first.
      (che-ui--dispatch-command (che-command-parse "?what does ls do"))
      (should-not (che-ui-default-command-claimed-p))
      (che-ui--dispatch-command (che-command-parse "and what about du"))
      (should (equal sent '("and what about du")))
      (should (equal shell-calls '("ls")))
      ;; And again by name, to be sure the release is on the command
      ;; rather than on the prefix that reached it.
      (che-ui--dispatch-command (che-command-parse "!du"))
      (should (equal (che-ui-default-command) "cmd"))
      (che-ui--dispatch-command (che-command-parse "/quick why"))
      (should-not (che-ui-default-command-claimed-p)))))

(ert-deftest che-ui-sending-is-a-command-with-a-name ()
  "The main path is nameable, which is what auto returns to."
  (che-ui-auto-test--with-session
    (che-ui--dispatch-command (che-command-parse "!ls"))
    (che-ui--dispatch-command (che-command-parse "/send back to talking"))
    (should (equal sent '("back to talking")))
    (should-not (che-ui-default-command-claimed-p))))

(ert-deftest che-ui-there-is-one-name-for-each-way-of-asking ()
  "`/ask' and `/question' are gone, not reassigned.

Four names once reached the ephemeral aside and none reached the recorded
conversation.  Naming the conversation `/send' fixed the gap; deleting
these two fixed the ambiguity, which reassigning them would not have.
Both read equally well as either command, so whichever one they pointed
at, a reader would have had to remember which."
  (should (che-ui--command-handler "send"))
  (should (che-ui--command-handler "quick"))
  (should-not (eq (che-ui--command-handler "send")
                  (che-ui--command-handler "quick")))
  (should-not (che-ui--command-handler "ask"))
  (should-not (che-ui--command-handler "question"))
  ;; Only punctuation is a second spelling, because punctuation cannot be
  ;; mistaken for a word that means something slightly different.
  (should (eq (che-ui--command-handler "?")
              (che-ui--command-handler "quick")))
  (should (eq (che-ui--command-handler "!")
              (che-ui--command-handler "cmd"))))

(ert-deftest che-ui-a-deleted-command-name-is-an-error ()
  "Removing a command name must not silently send it to the model."
  (che-ui-auto-test--with-session
    (should-error
     (che-ui--dispatch-command (che-command-parse "/ask look at this"))
     :type 'user-error)
    (should-not sent)))

(defun che-ui-auto-test--drawn-prompt ()
  "Return the prompt as it stands in the buffer, without properties."
  (save-excursion
    (goto-char (marker-position che-ui--input-overlay))
    (buffer-substring-no-properties
     (line-beginning-position)
     (marker-position che-ui--input-overlay))))

(defun che-ui-auto-test--prompt-action-segment (&optional prompt)
  "Return PROMPT after its stable work-shelf disclosure segment."
  (substring (or prompt (che-ui--input-prompt)) 2))

(ert-deftest che-ui-the-prompt-says-which-command-holds-the-line ()
  "The status line is at the top; the cursor is at the bottom."
  (che-ui-auto-test--with-session
    (should-not (string-suffix-p "cmd> " (che-ui--input-prompt)))
    (che-ui--dispatch-command (che-command-parse "!ls"))
    (should (string-suffix-p "cmd> " (che-ui--input-prompt)))
    (should (string-match-p
             "cmd> "
             (buffer-substring-no-properties (point-min) (point-max))))
    ;; And the marker still points just past it, or C-a and sending would
    ;; both be off by the width of the word.
    (should (string-suffix-p "cmd> " (che-ui-auto-test--drawn-prompt)))
    (che-ui--dispatch-command (che-command-parse "/auto off"))
    (should-not (string-suffix-p "cmd> " (che-ui--input-prompt)))
    (should-not (string-match-p
                 "cmd> "
                 (buffer-substring-no-properties (point-min) (point-max))))))

(ert-deftest che-ui-the-prompt-names-the-model-it-will-reach ()
  "The window looking like one provider is how a question reaches another.

The name shown has to be the one the request carries, not the provider
symbol and not its display name."
  (che-ui-auto-test--with-session
    (let ((model (plist-get (che-llm-get-provider-config 'kimi) :model))
          (prompt (che-ui-auto-test--prompt-action-segment)))
      (should model)
      (should (string-match-p (regexp-quote model) prompt))
      ;; The provider's mark stands where a generic star would, and the
      ;; baseline command is still not announced by name.
      (should (string-prefix-p "K " prompt))
      (should-not (string-match-p "send" prompt)))))

(ert-deftest che-ui-the-prompt-draws-the-vendor-not-the-protocol-alias ()
  "Two transports for one vendor must select the same packaged logo."
  (let ((che--current-session t)
        drawn-provider)
    (cl-letf (((symbol-function 'che-model-selection-prepared)
               (lambda (_session)
                 (make-che-model-target
                  :provider 'deepseek-anthropic
                  :model "deepseek-flash")))
              ((symbol-function 'che-model-selection-dirty-p)
               (lambda (_session) nil))
              ((symbol-function 'che-llm-get-provider-config)
               (lambda (_provider) '(:name "DeepSeek (Anthropic)")))
              ((symbol-function 'che-llm-provider-vendor)
               (lambda (_provider) 'deepseek))
              ((symbol-function 'che-ui--model-choice-count)
               (lambda () 1))
              ((symbol-function 'che-mark-provider-image)
               (lambda (provider _glyph _face)
                 (setq drawn-provider provider)
                 nil)))
      (che-ui--prompt-model-segment)
      (should (eq drawn-provider 'deepseek)))))

(ert-deftest che-ui-a-shell-line-does-not-advertise-a-model ()
  "RET there does not reach one, and naming it would train the eye to skip."
  (che-ui-auto-test--with-session
    (che-ui--dispatch-command (che-command-parse "!ls"))
    (let ((prompt (che-ui-auto-test--prompt-action-segment)))
      (should (string-prefix-p "\u276F " prompt))
      (should (string-suffix-p "cmd> " prompt))
      (should-not (string-match-p
                   (regexp-quote
                    (plist-get (che-llm-get-provider-config 'kimi) :model))
                   prompt)))))

(ert-deftest che-ui-a-queued-line-carries-the-queue-mark ()
  "Runtime queue mode is visible without pretending it is a command."
  (che-ui-auto-test--with-session
    (che-ui--set-send-mode 'queue)
    (should (string-match-p " queue> \\'" (che-ui--input-prompt)))
    (should-not (string-match-p "queue> queue>" (che-ui--input-prompt)))))

(ert-deftest che-ui-a-drawn-mark-changes-pixels-and-nothing-else ()
  "The invariant that makes an image safe in the prompt.

The prompt's width is measured, its bounds are computed and the input area
starts after it.  An image inserted as a character of its own would move
all three; an image displayed over a character that stays where it was
moves none.  So the test is on the text, not on the picture: whatever is
drawn, the prompt still reads as the glyph, and a terminal frame, a build
without librsvg and a yank of the line get that text with no second path
written to hand it to them."
  (let* ((image '(image :type svg :data "<svg/>"))
         (plain (che-ui--prompt-mark "D" 'che-mark-brand-deepseek))
         (drawn (che-ui--prompt-mark "D" 'che-mark-brand-deepseek image)))
    (should (equal "D " (substring-no-properties drawn)))
    (should (equal (substring-no-properties plain)
                   (substring-no-properties drawn)))
    (should (equal image (get-text-property 0 'display drawn)))
    ;; One `display' property spanning a run draws one image for the whole
    ;; run, so covering the space too would replace it and set the badge
    ;; against the model name.
    (should-not (get-text-property 1 'display drawn))
    ;; The properties the prompt is protected and found by are still on
    ;; every character of it, including the one carrying the image.
    (should (get-text-property 0 'read-only drawn))
    (should (get-text-property 1 'read-only drawn))))

(ert-deftest che-ui-a-mode-with-no-mark-still-gets-a-prompt ()
  "An unmarked command is a supported state, not an error."
  (che-ui-auto-test--with-session
    (che-ui--set-default-command "stage")
    (should (equal "stage> " (che-ui-auto-test--prompt-action-segment)))))

(ert-deftest che-ui-an-undisplayable-mark-leaves-a-usable-prompt ()
  "On a frame that cannot draw the glyph, the prompt is the old one."
  (che-ui-auto-test--with-session
    (cl-letf (((symbol-function 'char-displayable-p) (lambda (_c) nil)))
      (che-ui--dispatch-command (che-command-parse "!ls"))
      (should (equal "cmd> " (che-ui-auto-test--prompt-action-segment)))
      (che-ui--set-default-command nil)
      ;; The provider mark goes too, and the model name is still there.
      (should (equal (concat (plist-get (che-llm-get-provider-config 'kimi)
                                        :model)
                             "> ")
                     (che-ui-auto-test--prompt-action-segment))))))

(ert-deftest che-ui-a-long-model-name-is-truncated-by-columns ()
  "Counted in columns, or a CJK name is measured at half its width."
  (che-ui-auto-test--with-session
    (cl-letf (((symbol-function 'che-llm-get-provider-config)
               (lambda (_provider)
                 (list :name "Wide" :protocol 'openai
                       :model "模型名字很长的那个")))
              ((symbol-function
                'che-model-capabilities-validate-configuration)
               (lambda (&rest _) nil)))
      (let* ((che-ui-prompt-model-width 8)
             (prompt (che-ui-auto-test--prompt-action-segment))
             (shown (string-remove-suffix "> " (substring prompt 2))))
        (should (<= (string-width shown) 8))
        ;; And what was cut is still readable on hover.
        (should (string-match-p
                 "模型名字很长的那个"
                 (or (get-text-property 2 'help-echo prompt) "")))))))

(defmacro che-ui-auto-test--with-providers (providers &rest body)
  "Evaluate BODY as though exactly PROVIDERS had a key configured.

Stated rather than inherited: several tests elsewhere register providers
with a key into the global registry and never take them out, so the real
answer during a full run depends on what ran first."
  (declare (indent 1))
  `(cl-letf (((symbol-function 'che-llm-configured-providers)
              (lambda () ,providers)))
     ,@body))

(ert-deftest che-ui-only-configured-providers-are-offered ()
  "che registers sixteen vendors; a machine reaches the ones with a key.

The register is a catalogue, not a choice, and the difference is what
someone sees when they go to switch."
  (che-ui-auto-test--with-session
    (che-ui-auto-test--with-providers '(kimi deepseek)
      (let ((offered (che-ui--offered-providers)))
        (should (equal '(kimi deepseek) offered))
        (should-not (memq 'openai offered))
        (should-not (memq 'gemini offered))))
    ;; Sensed, not declared: a key appearing counts immediately.
    (che-ui-auto-test--with-providers '(kimi deepseek claude)
      (should (memq 'claude (che-ui--offered-providers))))))

(ert-deftest che-ui-the-session-provider-is-offered-even-without-a-key ()
  "A session sitting on one has to see where it is and be able to leave."
  (che-ui-auto-test--with-session
    (che-ui-auto-test--with-providers '(deepseek)
      (let ((offered (che-ui--offered-providers)))
        (should (memq 'kimi offered))
        (should (memq 'deepseek offered))
        ;; And it is not listed twice once it does have a key.
        (che-ui-auto-test--with-providers '(kimi deepseek)
          (should (equal '(kimi deepseek) (che-ui--offered-providers))))))))

(ert-deftest che-ui-the-model-is-clickable-only-when-there-is-a-choice ()
  "A `mouse-face' over a menu of one promises a choice that does not exist."
  (che-ui-auto-test--with-session
    (che-ui-auto-test--with-providers '(kimi deepseek)
      (let ((prompt (che-ui-auto-test--prompt-action-segment)))
        (should (get-text-property 2 'keymap prompt))
        (should (get-text-property 2 'mouse-face prompt))))
    (che-ui-auto-test--with-providers '(kimi)
      (let ((prompt (che-ui-auto-test--prompt-action-segment)))
        (should-not (get-text-property 2 'keymap prompt))
        (should-not (get-text-property 2 'mouse-face prompt))))
    ;; Nothing configured at all is also not a choice.
    (che-ui-auto-test--with-providers nil
      (let ((prompt (che-ui-auto-test--prompt-action-segment)))
        (should-not (get-text-property 2 'keymap prompt))))))

(ert-deftest che-ui-a-clicked-model-is-marked-until-the-first-real-send ()
  "A click prepares a target and says so until a real message uses it.

The prompt names the model the next request will carry, so a switch that was
clicked but not yet used has to be visible as prepared -- `(*)' beside the
name -- while the session's own model stays unchanged until a real message
crosses that boundary.  Both halves matter: a mark with no boundary reads as
a switch that did not happen, and a boundary with no mark reads as a switch
that happened when it has not."
  (che-test-with-temp-dir
   (let* ((che-session-directory temp-dir)
          (session (che-session-create "Clicked" 'kimi))
          (response-count 0))
     (with-temp-buffer
       (setq-local che--current-session session)
       (che-ui-setup-buffer session)
       (che-ui-auto-test--with-providers '(kimi deepseek)
         ;; The click, through the menu a real click goes through.
         (cl-letf (((symbol-function 'display-popup-menus-p) (lambda () t))
                   ((symbol-function 'x-popup-menu)
                    (lambda (_position menu)
                      ;; The value of the first item that is not where the
                      ;; session already is, which is what a reader picking
                      ;; another model answers with.
                      (let (chosen)
                        (dolist (pane (cdr menu))
                          (dolist (item (cdr pane))
                            (when (and (not chosen)
                                       (not (eq (car (cdr item))
                                                (che-session-model-id session))))
                              (setq chosen (cdr item)))))
                        chosen))))
           (che-ui-switch-model '(mouse-1 (nil . 1)))))
       (let ((prepared (che-model-selection-prepared session)))
         ;; Prepared is shown and marked, and it is not the active target.
         (should (eq 'deepseek (che-model-target-provider prepared)))
         (should (string-match-p "(\\*)" (che-ui-auto-test--drawn-prompt))))
       (should (eq 'kimi (che-session-model-id session)))
       ;; One real message crosses the boundary, and the mark goes with it.
       (cl-letf (((symbol-function 'che-ui--checkpoint-user-message) #'ignore)
                 ((symbol-function 'che-ui--get-response)
                  (lambda () (setq response-count (1+ response-count)))))
         (che-ui--send-user-message "go"))
       (should (= 1 response-count))
       (should (eq 'deepseek (che-session-model-id session)))
       (should-not (string-match-p "(\\*)" (che-ui-auto-test--drawn-prompt)))))))

(ert-deftest che-ui-the-input-does-not-inherit-the-mouse-binding ()
  "A keymap that spread into the input would rebind clicks in the message."
  (che-ui-auto-test--with-session
    (goto-char (point-max))
    (insert-and-inherit "hello")
    (should-not (get-text-property (marker-position che-ui--input-overlay)
                                   'keymap))))

(ert-deftest che-ui-the-mark-is-as-protected-as-the-rest-of-the-prompt ()
  "The mark is part of the prompt, not decoration sitting beside it."
  (che-ui-auto-test--with-session
    (che-ui--dispatch-command (che-command-parse "!ls"))
    (let* ((start (car (che-ui--input-prompt-bounds)))
           (drawn (buffer-substring-no-properties
                   start (marker-position che-ui--input-overlay)))
           (mark-offset (string-search "\u276F " drawn))
           (mark-start (+ start mark-offset)))
      (should (string-prefix-p "▸ " drawn))
      (should (get-text-property mark-start 'che-ui-prompt))
      (should (get-text-property mark-start 'read-only))
      ;; The bounds cover both controls, so recovery redraws all of them.
      (should mark-offset))))

(ert-deftest che-ui-switching-provider-goes-through-the-command-that-checks ()
  "Not by setting the session field, which would skip its refusals."
  (che-ui-auto-test--with-session
    (che-ui-auto-test--with-providers '(kimi claude)
     (cl-letf (((symbol-function 'display-popup-menus-p) (lambda () nil))
               ((symbol-function 'completing-read)
                (lambda (_prompt collection &rest _)
                  (seq-find (lambda (label) (string-prefix-p "claude/" label))
                            collection))))
      (che-ui-switch-model)
      (should (eq 'kimi (che-session-model-id che--current-session)))
      (should (eq 'claude
                  (che-model-target-provider
                   (che-model-selection-prepared che--current-session))))
      ;; And the prompt says so, or the two places that name the model
      ;; would disagree.
      (should (string-match-p
               (regexp-quote (plist-get (che-llm-get-provider-config 'claude)
                                        :model))
               (che-ui-auto-test--drawn-prompt)))))))

(ert-deftest che-ui-the-popup-menu-is-shaped-the-way-emacs-expects ()
  "Batch mode never draws one, so the shape has to be asserted instead.

A malformed pane would fail only on a real click, in a build no test
runs."
  (che-ui-auto-test--with-session
   (che-ui-auto-test--with-providers '(kimi claude)
    (let ((menu nil))
      (cl-letf (((symbol-function 'display-popup-menus-p) (lambda () t))
                ((symbol-function 'x-popup-menu)
                 (lambda (_position m)
                   (setq menu m)
                   ;; Answer with a real item's value, the way a click
                   ;; does, so the pair has to survive the round trip.
                   (cdr (car (cdr (car (cdr m))))))))
        (che-ui-switch-model '(mouse-1 (nil . 1)))
        ;; (TITLE (PANE-TITLE (LABEL . VALUE) ...)) with one pane per
        ;; vendor, and each value the (PROVIDER . MODEL) pair, so the
        ;; click hands back both halves of the answer.
        (should (stringp (car menu)))
        (should (>= (length menu) 3))
        (dolist (pane (cdr menu))
          (should (stringp (car pane)))
          (dolist (item (cdr pane))
            (should (stringp (car item)))
            (should (symbolp (car (cdr item))))
            (should (stringp (cdr (cdr item))))))
        ;; Whichever vendor came first, both halves of its item landed.
        (let* ((prepared
                (che-model-selection-prepared che--current-session))
               (provider (che-model-target-provider prepared)))
          (should (memq provider '(kimi claude)))
          (should (member (che-model-target-model prepared)
                          (che-llm-provider-models provider)))))))))

(ert-deftest che-ui-an-event-type-the-handler-does-not-draw-is-logged-once ()
  "The first occurrence is the fact; the repetition is the noise.

A long tool loop repeats the same few types hundreds of times, and in a log
already past a hundred megabytes that repetition buries the one line that says a
type reached the UI at all.  Nothing is dropped: the event still reaches every
observer, and the first line keeps the payload detail."
  (che-test-with-temp-dir
   (let* ((che-session-directory temp-dir)
          (session (che-session-create "log once" 'kimi))
          (lines nil))
     (with-temp-buffer
       (setq-local che--current-session session)
       (che-ui-setup-buffer session)
       (let ((handler (che-ui--make-agent-event-handler
                       session (current-buffer) nil "req-log-once"
                       'kimi "k3-256k")))
         ;; `che-log' is a macro; the write behind it is what a test can see.
         (cl-letf (((symbol-function 'che-log--write)
                    (lambda (format-string arguments)
                      (push (apply #'format format-string arguments) lines))))
           (dotimes (_ 5)
             (funcall handler (list :type 'stream-result :step 1)))
           (funcall handler (list :type 'tool-batch-end :step 1)))
         (should (= 2 (length lines)))
         (should (= 1 (seq-count (lambda (line)
                                   (string-match-p "stream-result" line))
                                 lines)))
         (should (seq-find (lambda (line)
                             (string-match-p "tool-batch-end" line))
                           lines))
         ;; The notice says the repetition is deliberate, not an absence.
         (should (seq-every-p (lambda (line)
                                (string-match-p "further occurrences" line))
                              lines)))))))

(ert-deftest che-ui-a-model-that-cannot-be-prepared-is-marked ()
  "A menu that offers an unusable model turns a gap into a dead click.

The preflight a request runs is the one the menu asks, so a model it refuses is
one no reader can use; saying so in the label is the difference between a
configuration gap and a click that does nothing."
  (let ((che-llm-providers nil)
        (che-llm-enabled-providers nil))
    (che-llm-register-provider 'menu-unusable :name "Menu Unusable"
                                :model "only" :models '("only"))
    (che-llm-register-provider 'menu-usable :name "Menu Usable"
                                :model "fine" :models '("fine")
                                :context-window 128000)
    (cl-letf (((symbol-function 'che-llm-configured-vendors)
               (lambda () '(menu-unusable menu-usable)))
              ((symbol-function 'che-llm-vendor-primary-provider)
               (lambda (vendor) vendor)))
      (let* ((labels (apply #'append
                            (mapcar (lambda (group) (mapcar #'car (cdr group)))
                                    (che-ui--model-choices))))
             (unusable (seq-find (lambda (label) (string-match-p "only" label))
                                 labels))
             (usable (seq-find (lambda (label) (string-match-p "fine" label))
                               labels)))
        (should (string-match-p "(unavailable)" unusable))
        (should-not (string-match-p "(unavailable)" usable))))))

(ert-deftest che-ui-the-menu-groups-models-under-their-vendor ()
  "Vendor and model are two questions; a flat list answers neither.

A provider list read as one vendor per protocol variant and showed no
models at all, which is how four Kimi models and three DeepSeek ones were
invisible behind two entries that looked like two companies."
  (che-ui-auto-test--with-session
   (che-ui-auto-test--with-providers '(kimi claude)
    (let ((groups (che-ui--model-choices)))
      (should (= 2 (length groups)))
      (dolist (group groups)
        (should (stringp (car group)))
        (should (cdr group)))
      ;; Two vendors, one model each in the stub, so the count is the
      ;; number of choices rather than the number of vendors.
      (should (= 2 (che-ui--model-choice-count)))))))

(ert-deftest che-ui-a-vendor-with-two-protocols-appears-once ()
  "The protocol is not what someone choosing a model is choosing.

Kimi Code registers twice, once per protocol.  Listing both put \"Kimi
Code\" and \"Kimi Code (Anthropic)\" side by side as if they were two
companies."
  (che-ui-auto-test--with-session
   (che-ui-auto-test--with-providers '(kimi-code kimi-code-anthropic)
    ;; On this vendor already, so the session contributes no second group.
    (che-set-model 'kimi-code)
    (let ((groups (che-ui--model-choices)))
      (should (= 1 (length groups)))
      ;; The group is the vendor, so the protocol's parenthetical is not
      ;; part of its heading.
      (should (equal "Kimi Code" (car (car groups))))
      ;; And every model reached through the primary provider.
      (dolist (item (cdr (car groups)))
        (should (eq 'kimi-code (car (cdr item)))))
      (should (equal (che-llm-provider-models 'kimi-code)
                     (mapcar (lambda (item) (cdr (cdr item)))
                             (cdr (car groups)))))))))

(ert-deftest che-ui-the-other-protocol-is-still-reachable-by-name ()
  "Kept out of the menu, not out of reach: it is a different code path."
  (che-ui-auto-test--with-session
   (should (che-llm-get-provider-config 'kimi-code-anthropic))
   (che-set-model 'kimi-code-anthropic "k3")
   (should (eq 'kimi-code-anthropic
               (che-model-target-provider
                (che-model-selection-prepared che--current-session))))
   (should (equal "k3"
                  (che-model-target-model
                   (che-model-selection-prepared che--current-session))))))

(ert-deftest che-ui-the-menu-marks-where-the-session-already-is ()
  "The first question on opening the menu is where you already are."
  (che-ui-auto-test--with-session
   (che-set-model 'kimi-code "k3-256k")
   (let* ((groups (che-ui--model-choices))
          (marked (seq-filter
                   (lambda (item) (string-prefix-p "*" (car item)))
                   (apply #'append (mapcar #'cdr groups)))))
     (should (= 1 (length marked)))
     (should (equal "k3-256k" (cdr (cdr (car marked))))))))

(ert-deftest che-ui-the-prompt-names-the-model-the-session-pinned ()
  "Not the provider's default, which is a different answer once pinned.

A prompt naming something other than what the request carries stops
preventing mistakes and starts causing them."
  (che-ui-auto-test--with-session
   (che-set-model 'kimi-code "k3")
   (let ((prompt (che-ui-auto-test--drawn-prompt)))
     (should (string-match-p "k3" prompt))
     ;; And not the default it was pinned away from.
     (should-not
      (string-match-p
       (regexp-quote (plist-get (che-llm-get-provider-config 'kimi-code)
                                :model))
       prompt)))))

(ert-deftest che-ui-an-unpinned-choice-resolves-the-provider-default ()
  "A provider-only choice becomes one concrete prepared target."
  (che-ui-auto-test--with-session
   (che-set-model 'kimi-code)
   (should (equal (plist-get (che-llm-get-provider-config 'kimi-code) :model)
                  (che-model-target-model
                   (che-model-selection-prepared che--current-session))))))

(ert-deftest che-ui-switching-vendor-drops-the-old-vendor-model ()
  "A model id belongs to the vendor that serves it.

Carried over, `k3' would be sent to DeepSeek, which can only refuse it."
  (che-ui-auto-test--with-session
   (che-set-model 'kimi-code "k3")
   (che-set-model 'deepseek)
   (let ((prepared (che-model-selection-prepared che--current-session)))
     (should (eq 'deepseek (che-model-target-provider prepared)))
     (should-not (equal "k3" (che-model-target-model prepared))))))

(ert-deftest che-ui-a-model-the-provider-does-not-serve-is-refused ()
  "And the session is left where it was, not half-moved."
  (che-ui-auto-test--with-session
   (che-set-model 'kimi-code "k3")
   (should-error (che-set-model 'deepseek "k3") :type 'user-error)
   (let ((prepared (che-model-selection-prepared che--current-session)))
     (should (eq 'kimi-code (che-model-target-provider prepared)))
     (should (equal "k3" (che-model-target-model prepared))))))

(defun che-ui-auto-test--agent-config ()
  "Return the config the UI hands to the Agent kernel."
  (let ((captured nil))
    (cl-letf (((symbol-function 'che-agent-start)
               (lambda (config)
                 (setq captured config)
                 nil)))
      (che-ui--start-agent-run 'stream))
    captured))

(ert-deftest che-ui-the-pinned-model-is-what-the-request-carries ()
  "The point of pinning.  Read out of the same options the transport gets."
  (che-ui-auto-test--with-session
   (che-set-model 'kimi-code "k3-256k")
   (che-ui--activate-model-target
    (che-model-selection-prepared che--current-session))
   (let* ((config (che-ui-auto-test--agent-config))
          (diagnostics
           (che-request-diagnostics-snapshot che-ui--current-request-id)))
     (should (eq 'kimi-code (plist-get config :provider)))
     (should (equal "k3-256k" (plist-get config :model)))
     (should (eq 'kimi-code (plist-get diagnostics :provider)))
     (should (equal "k3-256k" (plist-get diagnostics :model)))))
  ;; An unpinned session resolves the provider default once when the run starts.
  (che-ui-auto-test--with-session
   (che-set-model 'kimi-code)
   (che-ui--activate-model-target
    (che-model-selection-prepared che--current-session))
   (should (equal (plist-get (che-llm-get-provider-config 'kimi-code) :model)
                  (plist-get (che-ui-auto-test--agent-config) :model)))))

(ert-deftest che-ui-request-options-do-not-invent-model-tuning ()
  "The UI supplies budgets and timing but no hidden model tuning default."
  (che-ui-auto-test--with-session
   (let* ((config (che-ui-auto-test--agent-config))
          (options (plist-get config :request-options)))
     (should (plist-member options :max-tokens))
     (should (plist-member options :timeout))
     (should-not (plist-member options :temperature))
     (should-not (plist-member options :top-p))
     (should-not (plist-member options :reasoning-effort))
     (should-not (plist-member options :thinking)))))

(ert-deftest che-ui-switching-provider-prepares-mid-response ()
  "The prompt can change while the active reply stays on its pinned model."
  (che-ui-auto-test--with-session
   (che-ui-auto-test--with-providers '(kimi claude)
    (cl-letf (((symbol-function 'display-popup-menus-p) (lambda () nil))
              ((symbol-function 'completing-read)
               (lambda (_prompt collection &rest _)
                 (seq-find (lambda (label) (string-prefix-p "claude/" label))
                           collection)))
              ((symbol-function 'che-ui--response-active-p) (lambda () t)))
      (che-ui-switch-model)
      (should (eq 'kimi (che-session-model-id che--current-session)))
      (should (eq 'claude
                  (che-model-target-provider
                   (che-model-selection-prepared che--current-session))))))))

(ert-deftest che-ui-switching-provider-says-so-when-there-is-nothing-to-pick ()
  "One provider is not a menu."
  (che-ui-auto-test--with-session
   (che-ui-auto-test--with-providers '(kimi)
    (che-ui-switch-model)
    (should (eq 'kimi (che-session-model-id che--current-session))))))

(ert-deftest che-ui-typing-survives-the-prompt-being-rewritten ()
  "The prompt is redrawn in a live input area, which may not be empty."
  (che-ui-auto-test--with-session
    (goto-char (point-max))
    (insert "half a thought")
    (che-ui--set-default-command "cmd")
    (che-ui--render-input-prompt)
    (should (equal "half a thought"
                   (buffer-substring-no-properties
                    (marker-position che-ui--input-overlay)
                    (point-max))))))

(ert-deftest che-ui-the-prompt-cannot-be-backspaced-away ()
  "The prompt sits where the reader types, so it has to defend itself."
  (che-ui-auto-test--with-session
    (che-ui--dispatch-command (che-command-parse "!ls"))
    (goto-char (point-max))
    (should-error (delete-char -1) :type 'text-read-only)
    (should (string-suffix-p "cmd> " (che-ui-auto-test--drawn-prompt)))))

(ert-deftest che-ui-typing-after-the-prompt-is-not-protected-too ()
  "Protection that spread to the input would make the input unusable."
  (che-ui-auto-test--with-session
    (che-ui--dispatch-command (che-command-parse "!ls"))
    (goto-char (point-max))
    (insert-and-inherit "echo hi")
    (should (equal "echo hi" (che-ui--input-text)))
    ;; Clearing what was typed must not be refused either.
    (che-ui--clear-input (marker-position che-ui--input-overlay) (point-max))
    (should (equal "" (che-ui--input-text)))))

(ert-deftest che-ui-typing-after-the-prompt-does-not-take-its-colour ()
  "The prompt is coloured to stand out; input wearing that colour undoes it."
  (che-ui-auto-test--with-session
    (che-ui--dispatch-command (che-command-parse "!ls"))
    (goto-char (point-max))
    (insert-and-inherit "echo hi")
    (should-not (get-text-property (marker-position che-ui--input-overlay)
                                  'face))))

(ert-deftest che-ui-the-prompt-cannot-be-deleted-from-in-front-of-it ()
  "Walking to it with the arrow keys and pressing delete is the other way in."
  (che-ui-auto-test--with-session
    (che-ui--dispatch-command (che-command-parse "!ls"))
    (goto-char (marker-position che-ui--input-overlay))
    (backward-char 3)
    (should-error (delete-char 1) :type 'text-read-only)
    (should-error (kill-line) :type 'text-read-only)
    (should (string-suffix-p "cmd> " (che-ui-auto-test--drawn-prompt)))))

(ert-deftest che-ui-claiming-the-line-leaves-the-cursor-after-the-prompt ()
  "`/cmd ls' widens the prompt under the cursor, which must not overtake it."
  (che-ui-auto-test--with-session
    (goto-char (point-max))
    (che-ui--dispatch-command (che-command-parse "/cmd ls"))
    (should (= (point) (marker-position che-ui--input-overlay)))
    ;; And what is typed next lands in the input, not in front of the prompt.
    (insert-and-inherit "x")
    (should (equal "x" (che-ui--input-text)))))

(ert-deftest che-ui-releasing-the-line-leaves-the-cursor-after-the-prompt ()
  "The prompt narrows on the way back out, and the cursor followed it out."
  (che-ui-auto-test--with-session
    (che-ui--dispatch-command (che-command-parse "!ls"))
    (goto-char (point-max))
    (che-ui--dispatch-command (che-command-parse "/send hello"))
    (should (= (point) (marker-position che-ui--input-overlay)))))

(ert-deftest che-ui-a-redrawn-prompt-keeps-the-cursor-where-it-was-typing ()
  "Point mid-word must stay mid-word, not jump to either end of the input."
  (che-ui-auto-test--with-session
    (goto-char (point-max))
    (insert "half a thought")
    (backward-char 7)
    (let ((offset (- (point) (marker-position che-ui--input-overlay))))
      (che-ui--set-default-command "cmd")
      (che-ui--render-input-prompt)
      (should (= offset (- (point) (marker-position che-ui--input-overlay)))))))

(ert-deftest che-ui-a-reader-above-the-input-is-not-pulled-down-to-it ()
  "Redrawing the prompt must not move a cursor that was not in the input."
  (che-ui-auto-test--with-session
    (goto-char (point-min))
    (let ((where (point)))
      (che-ui--set-default-command "cmd")
      (che-ui--render-input-prompt)
      (should (= where (point))))))

(ert-deftest che-ui-a-lost-prompt-comes-back-on-the-next-send ()
  "A prompt that goes missing used to stay missing for the life of the buffer.

Nothing on the send path drew it, so whatever ate it -- a completion UI
replacing a region, a kill that reached too far -- left a buffer with no
prompt and no way back short of reopening the session."
  (che-ui-auto-test--with-session
    (che-ui--dispatch-command (che-command-parse "!ls"))
    (let ((end (marker-position che-ui--input-overlay))
          (inhibit-read-only t))
      (goto-char end)
      (delete-region (line-beginning-position) end))
    (should (equal "" (buffer-substring-no-properties
                       (line-beginning-position)
                       (marker-position che-ui--input-overlay))))
    (goto-char (point-max))
    (insert "echo hi")
    (che-ui-send-message)
    (should (string-suffix-p "cmd> " (che-ui-auto-test--drawn-prompt)))
    ;; The repair must not have swallowed what was typed.
    (should (equal (car shell-calls) "echo hi"))))

(ert-deftest che-ui-half-a-prompt-is-repaired-rather-than-doubled ()
  "Recovery keys off what the prompt is, not off how wide it should be."
  (che-ui-auto-test--with-session
    (che-ui--dispatch-command (che-command-parse "!ls"))
    (let ((end (marker-position che-ui--input-overlay))
          (inhibit-read-only t))
      (delete-region (- end 2) end))
    (che-ui--render-input-prompt)
    (should (string-suffix-p "cmd> " (che-ui-auto-test--drawn-prompt)))))

(ert-deftest che-ui-live-output-repairs-a-missing-prompt-with-typed-input ()
  "The prompt cannot stay invisible while the input itself remains editable."
  (che-ui-auto-test--with-session
    (goto-char (point-max))
    (insert "still typing")
    (let ((end (marker-position che-ui--input-overlay))
          (inhibit-read-only t))
      (delete-region (line-beginning-position) end))
    (che-ui--render-response-state
     (current-buffer) che-ui--live-start "answer" nil)
    (should (che-ui--input-prompt-bounds))
    (should (equal "still typing" (che-ui--input-text)))))

(ert-deftest che-ui-prompt-reconstruction-is-a-single-durable-event ()
  "One missing projection produces one bounded diagnostic, not one per redraw."
  (che-ui-auto-test--with-session
    (let ((end (marker-position che-ui--input-overlay))
          (inhibit-read-only t))
      (delete-region (line-beginning-position) end))
    (che-ui--render-input-prompt)
    ;; A healthy redraw is silent.  Otherwise a post-command repair hook
    ;; would turn one incident into an unbounded stream of duplicate events.
    (che-ui--render-input-prompt)
    (let* ((records
            (che-session-wire-read
             (che-session-id session)
             '(presentation-invariant-repaired)))
           (record (car records))
           (payload (alist-get 'payload record)))
      (should (= 1 (length records)))
      (should (equal "che-ui" (alist-get 'source record)))
      (should (equal "input-prompt" (alist-get 'projection payload)))
      (should (equal "missing" (alist-get 'condition payload)))
      (should (equal "reconstructed" (alist-get 'repair payload)))
      (should-not (alist-get 'draft payload)))))

(ert-deftest che-ui-a-misplaced-prompt-cannot-submit-the-transcript ()
  "A stale input marker is repaired before an explicit command is parsed."
  (che-ui-auto-test--with-session
    (che-session-add-message
     session
     (make-che-message
      :id "history" :role :assistant :content "durable transcript text"
      :timestamp (current-time)))
    (che-ui--redraw-conversation)
    (let ((inhibit-read-only t))
      (goto-char (marker-position che-ui--conversation-start))
      (insert (propertize "stale> " 'che-ui-prompt t 'read-only t))
      (set-marker che-ui--input-overlay (point)))
    (should-not (che-ui--input-topology-valid-p))
    (che-ui--render-input-prompt)
    (should (che-ui--input-topology-valid-p))
    (should (> (marker-position che-ui--input-overlay)
               (marker-position che-ui--messages-end)))
    (goto-char (point-max))
    (insert "/cmd pwd")
    (che-ui-send-message)
    (should (equal shell-calls '("pwd")))
    (should-not sent)))

(ert-deftest che-ui-unknown-slash-command-never-reaches-the-model ()
  "Slash syntax is a command namespace, not an implicit model fallback."
  (che-ui-auto-test--with-session
    (goto-char (point-max))
    (insert "/does-not-exist payload")
    (should-error (che-ui-send-message) :type 'user-error)
    (should-not sent)))

(ert-deftest che-ui-presentation-repair-preserves-draft-point-and-window-start ()
  "The redraw repair boundary does not disturb writer or reader state."
  (save-window-excursion
    (che-ui-auto-test--with-session
      (che-session-add-message
       session
       (make-che-message
        :id "long-history" :role :assistant
        :content (mapconcat
                  (lambda (number) (format "history line %d" number))
                  (number-sequence 1 80) "\n")
        :timestamp (current-time)))
      (che-ui--redraw-conversation)
      (switch-to-buffer (current-buffer))
      (goto-char (point-max))
      (insert "draft remains exact")
      (let ((end (marker-position che-ui--input-overlay))
            (inhibit-read-only t))
        (delete-region (line-beginning-position) end))
      (let* ((history-start
              (save-excursion
                (goto-char (marker-position che-ui--conversation-start))
                (forward-line 12)
                (point)))
             (reader-point
              (save-excursion
                (goto-char history-start)
                (forward-line 3)
                (point))))
        (goto-char reader-point)
        (set-window-start (selected-window) history-start t)
        (let ((window-start-before (window-start)))
          ;; `che-ui--render-live-region' invokes this exact boundary after
          ;; each fixture redraw.  The follow state machine has separate
          ;; tests with deterministic window geometry; batch Emacs reports
          ;; its sole window as ending at `point-max' regardless of height.
          (che-ui--repair-presentation-invariants)
          (should (equal "draft remains exact" (che-ui--input-text)))
          (should (= reader-point (point)))
          (should (= window-start-before (window-start))))))))

(ert-deftest che-ui-sending-leaves-the-prompt-alone-when-it-is-intact ()
  "The common case must not churn the buffer on every RET."
  (che-ui-auto-test--with-session
    (che-ui--dispatch-command (che-command-parse "!ls"))
    (let ((before (marker-position che-ui--input-overlay)))
      (goto-char (point-max))
      (insert "echo hi")
      (che-ui-send-message)
      (should (= before (marker-position che-ui--input-overlay)))
      (should (string-suffix-p "cmd> " (che-ui-auto-test--drawn-prompt))))))

(ert-deftest che-ui-a-slash-command-still-runs-while-auto-is-on ()
  "Auto claims plain input only.  An explicit command still means itself."
  (che-ui-auto-test--with-session
    (che-ui--dispatch-command (che-command-parse "!ls"))
    (cl-letf (((symbol-function 'che-ui--command-pwd)
               (lambda (_arg) (push "pwd-command" sent))))
      (che-ui--dispatch-command (che-command-parse "/pwd")))
    (should (equal sent '("pwd-command")))
    (should (equal shell-calls '("ls")))))

(ert-deftest che-ui-the-literal-escape-outruns-auto ()
  "One line must always be able to reach the model unread."
  (che-ui-auto-test--with-session
    (che-ui--dispatch-command (che-command-parse "!ls"))
    (che-ui--dispatch-command (che-command-parse "\\what does ls do?"))
    (should (equal sent '("what does ls do?")))
    (should (equal shell-calls '("ls")))))

(ert-deftest che-ui-auto-survives-a-reopen ()
  "The default is on the session, so reopening does not silently drop it."
  (che-ui-auto-test--with-session
    (che-ui--dispatch-command (che-command-parse "!ls"))
    (che-session-save session)
    (let ((reloaded (che-session-load (che-session-id session))))
      (with-temp-buffer
        (setq-local che--current-session reloaded)
        (che-ui-setup-buffer reloaded)
        (should (equal (che-ui-default-command) "cmd"))
        ;; And the reopened buffer says so, rather than leaving auto on
        ;; with nothing on screen to explain it.
        (should (string-match-p
                 "auto: /cmd"
                 (buffer-substring-no-properties (point-min) (point-max))))))))

(ert-deftest che-ui-incorporation-a-live-run-outranks-auto ()
  "While a run is going, plain input is talking to it.

Auto claims plain input when nothing else has a claim on it.  A live
agent does: sending its input to a shell instead would race the run and
lose what you meant to tell it."
  (che-ui-auto-test--with-session
    (che-ui--dispatch-command (che-command-parse "!ls"))
    (let ((incorporated nil)
          (run (che-agent--run-create
                :run-id "auto-incorporation-run"
                :run-stage 'working)))
      (cl-letf (((symbol-function 'che-agent-active-p) (lambda (_run) t))
                ((symbol-function 'che-ui--incorporate-active-agent)
                 (lambda (content &optional _parts _target _metadata)
                   (push content incorporated))))
        (setq-local che-ui--active-agent-run run)
        (goto-char (point-max))
        (insert "also check the tests")
        (che-ui-send-message))
      (should (equal incorporated '("also check the tests")))
      (should (equal shell-calls '("ls"))))))

(ert-deftest che-ui-auto-refuses-a-command-that-cannot-be-default ()
  "Only repeatable commands may claim plain input."
  (che-ui-auto-test--with-session
    (che-ui--dispatch-command (che-command-parse "/auto cd"))
    (should-not (che-ui-default-command-claimed-p))
    (che-ui--dispatch-command (che-command-parse "/auto cmd"))
    (should (equal (che-ui-default-command) "cmd"))))

(ert-deftest che-ui-a-question-without-a-record-cannot-hold-plain-input ()
  "`/quick' releases the claim rather than taking it.

Taking it would be worse than the trap it replaces: every following line
would be answered and none of them written down, and nothing on screen
distinguishes an answer that was recorded from one that was not."
  (should-not (che-ui--command-repeatable-p "quick"))
  (should-not (che-ui--command-repeatable-p "?"))
  (should (eq (che-ui--command-default-effect "quick") 'reset))
  (should (eq (che-ui--command-default-effect "?") 'reset))
  ;; The recorded path may hold it, because holding it changes nothing.
  (should (che-ui--command-repeatable-p "send"))
  (should (che-ui--command-repeatable-p "cmd"))
  (should (che-ui--command-repeatable-p "stage"))
  ;; A command you reach for once says nothing about the next line.
  (should-not (che-ui--command-default-effect "cd"))
  (should-not (che-ui--command-default-effect "pwd"))
  (should-not (che-ui--command-default-effect "help")))

;; ------------------------------------------------------------------
;; Staging: several editable drafts, one turn
;; ------------------------------------------------------------------

(ert-deftest che-ui-a-staged-draft-does-not-reach-the-model ()
  "Collecting is the whole point: nothing goes out until it is flushed."
  (che-ui-auto-test--with-session
    (che-ui--dispatch-command (che-command-parse "/stage check the tests"))
    (should (equal (che-ui--stage-entries) '("check the tests")))
    (should-not sent)
    (che-ui--dispatch-command (che-command-parse "/stage and the docs"))
    (should (equal (che-ui--stage-entries) '("check the tests" "and the docs")))
    (should-not sent)))

(ert-deftest che-ui-staging-claims-plain-input ()
  "Notes come in runs, the same way shell commands do."
  (che-ui-auto-test--with-session
    (che-ui--dispatch-command (che-command-parse "/stage first"))
    (should (equal (che-ui-default-command) "stage"))
    (che-ui--dispatch-command (che-command-parse "second"))
    (che-ui--dispatch-command (che-command-parse "third"))
    (should (equal (che-ui--stage-entries) '("first" "second" "third")))
    (should-not sent)))

(ert-deftest che-ui-send-merges-and-empties-the-stage ()
  "One message rather than several: not every provider accepts two user
messages in a row, and a batch that works on some models is worse than
one that reads slightly less faithfully on all of them."
  (che-ui-auto-test--with-session
    (che-ui--dispatch-command (che-command-parse "/stage first"))
    (che-ui--dispatch-command (che-command-parse "second"))
    (che-ui--dispatch-command (che-command-parse "/send"))
    (should (= 1 (length sent)))
    (should (string-match-p "1\\. first" (car sent)))
    (should (string-match-p "2\\. second" (car sent)))
    (should-not (che-ui--stage-entries))
    ;; And plain input is back with the model, so the next line is not
    ;; silently queued after the batch went out.
    (should-not (che-ui-default-command-claimed-p))))

(ert-deftest che-ui-a-stage-of-one-is-not-numbered ()
  "Numbering a list of one is noise the model has to read past."
  (che-ui-auto-test--with-session
    (che-ui--dispatch-command (che-command-parse "/stage just this"))
    (che-ui--dispatch-command (che-command-parse "/send"))
    (should (equal sent '("just this")))))

(ert-deftest che-ui-send-can-add-a-last-staged-draft ()
  "The thought that makes you send is often the last item."
  (che-ui-auto-test--with-session
    (che-ui--dispatch-command (che-command-parse "/stage first"))
    (che-ui--dispatch-command (che-command-parse "/send and finally this"))
    (should (string-match-p "and finally this" (car sent)))
    (should-not (che-ui--stage-entries))))

(ert-deftest che-ui-send-with-no-argument-triggers-the-stage ()
  "Having collected notes, `send' is the word you reach for."
  (che-ui-auto-test--with-session
    (che-ui--dispatch-command (che-command-parse "/stage something"))
    (che-ui--dispatch-command (che-command-parse "/send"))
    (should (equal sent '("something")))))

(ert-deftest che-ui-send-appends-a-closing-note-to-the-staged-batch ()
  "A final thought belongs to the batch instead of replacing it."
  (che-ui-auto-test--with-session
    (che-ui--dispatch-command (che-command-parse "/stage first"))
    (che-ui--dispatch-command (che-command-parse "/send finally"))
    (should (= (length sent) 1))
    (should (string-match-p "1\\. first" (car sent)))
    (should (string-match-p "2\\. finally" (car sent)))))

(ert-deftest che-ui-stage-treats-send-mode-words-as-closing-text ()
  "A staged batch has one trigger and cannot be bypassed by mode parsing."
  (che-ui-auto-test--with-session
    (che-ui--dispatch-command (che-command-parse "/stage first"))
    (che-ui--dispatch-command (che-command-parse "/send queue finally"))
    (should (= (length sent) 1))
    (should (string-match-p "1\\. first" (car sent)))
    (should (string-match-p "2\\. queue finally" (car sent)))))

(ert-deftest che-ui-staged-send-waits-behind-an-active-run ()
  "Staging remains inert while its triggered turn waits in runtime queue."
  (che-ui-auto-test--with-session
    (che-ui--dispatch-command (che-command-parse "/stage after this"))
    (cl-letf (((symbol-function 'che-agent-active-p) (lambda (_) t)))
      (che-ui--send-stage ""))
    (should (equal (che-ui--stage-entries) '("after this")))
    (should (= (length che-ui--queued-sends) 1))
    (let ((draft (car che-ui--queued-sends)))
      (should (equal (che-ui--draft-text draft) "after this"))
      (should (= (plist-get (che-ui--draft-metadata draft)
                            :staged-message-count)
                 1)))))

(ert-deftest che-ui-staged-items-can-be-edited-moved-and-dropped-by-position ()
  (che-ui-auto-test--with-session
    (che-ui--dispatch-command (che-command-parse "/stage one"))
    (che-ui--dispatch-command (che-command-parse "two"))
    (che-ui--dispatch-command (che-command-parse "three"))
    (let* ((before (che-ui--stage-items))
           (one-id (che-message-stage-item-id (car before)))
           (one-order (che-message-stage-item-original-order (car before))))
      (che-ui--dispatch-command (che-command-parse "/stage edit 1 ONE"))
      (che-ui--dispatch-command (che-command-parse "/stage move 1 3"))
      (should (equal (che-ui--stage-entries) '("two" "three" "ONE")))
      (should (equal (che-message-stage-item-id
                      (car (last (che-ui--stage-items))))
                     one-id))
      (should (= (che-message-stage-item-original-order
                  (car (last (che-ui--stage-items))))
                 one-order))
      (che-ui--dispatch-command (che-command-parse "/stage drop 2"))
      (should (equal (che-ui--stage-entries) '("two" "ONE"))))))

(ert-deftest che-ui-staged-item-can-be-recalled-to-input ()
  (che-ui-auto-test--with-session
    (che-ui--dispatch-command (che-command-parse "/stage restore me"))
    (che-ui--dispatch-command (che-command-parse "/stage recall 1"))
    (should-not (che-ui--stage-items))
    (should (equal (che-ui--input-text) "restore me"))))

(ert-deftest che-ui-checkpoint-failure-keeps-the-staged-batch ()
  "A request that never becomes a turn must remain recoverable."
  (che-test-with-temp-dir
   (let* ((che-session-directory temp-dir)
          (session (che-session-create "Stage failure" 'kimi)))
     (with-temp-buffer
       (setq-local che--current-session session)
       (che-ui-setup-buffer session)
       (che-ui--command-stage "keep me")
       (cl-letf (((symbol-function 'che-ui--checkpoint-user-message)
                  (lambda (_message) (error "checkpoint unavailable"))))
         (che-ui--send-stage ""))
       (should (equal (che-ui--stage-entries) '("keep me")))
       (should-not (che-session-messages session))))))

(ert-deftest che-ui-recorded-staged-batch-keeps-provenance-and-clears ()
  "The canonical user message acknowledges the durable staged items."
  (che-test-with-temp-dir
   (let* ((che-session-directory temp-dir)
          (session (che-session-create "Stage success" 'kimi)))
     (with-temp-buffer
       (setq-local che--current-session session)
       (che-ui-setup-buffer session)
       (che-ui--command-stage "one")
       (che-ui--command-stage "two")
       (cl-letf (((symbol-function 'che-ui--checkpoint-user-message) #'ignore)
                 ((symbol-function 'che-ui--get-response) #'ignore))
         (che-ui--send-stage ""))
       (let* ((message (car (last (che-session-messages session))))
              (metadata (che-message-metadata message)))
         (should-not (che-ui--stage-items))
         (should (= (plist-get metadata :staged-message-count) 2))
         (should (= (length (plist-get metadata :staged-message-ids)) 2)))))))

(ert-deftest che-ui-dropping-takes-back-the-last-note ()
  (che-ui-auto-test--with-session
    (che-ui--dispatch-command (che-command-parse "/stage first"))
    (che-ui--dispatch-command (che-command-parse "second"))
    (che-ui--dispatch-command (che-command-parse "/stage drop"))
    (should (equal (che-ui--stage-entries) '("first")))
    (che-ui--dispatch-command (che-command-parse "/stage clear"))
    (should-not (che-ui--stage-entries))))

(ert-deftest che-ui-clearing-accepts-a-fullwidth-command ()
  "Fullwidth command syntax must still reach the canonical stage operation."
  (che-ui-auto-test--with-session
    (che-ui--dispatch-command (che-command-parse "/stage first"))
    (che-ui--dispatch-command (che-command-parse "second"))
    (che-ui--dispatch-command (che-command-parse "／ｓｔａｇｅ\u3000ｃｌｅａｒ"))
    (should-not (che-ui--stage-entries))))

(ert-deftest che-ui-a-staged-draft-keeps-its-fullwidth-characters ()
  "A note is data.  Folding it would rewrite what the user is sending."
  (che-ui-auto-test--with-session
    (che-ui--dispatch-command (che-command-parse "/stage 搜索 ＡＢＣ"))
    (should (equal (che-ui--stage-entries) '("搜索 ＡＢＣ")))))

(ert-deftest che-ui-the-stage-survives-a-reopen ()
  "Notes are on the session.  Losing them on reopen would lose typing."
  (che-ui-auto-test--with-session
    (che-ui--dispatch-command (che-command-parse "/stage remember this"))
    (che-session-save session)
    (let ((reloaded (che-session-load (che-session-id session))))
      (with-temp-buffer
        (setq-local che--current-session reloaded)
        (che-ui-setup-buffer reloaded)
        (should (equal (che-ui--stage-entries) '("remember this")))
        ;; A round trip through JSON hands a list of strings back as a
        ;; vector, and code that appended to it would fail here.
        (che-ui--command-stage "and this")
        (should (equal (che-ui--stage-entries)
                       '("remember this" "and this")))))))

(ert-deftest che-ui-the-stage-count-is-on-screen ()
  "Text that was typed and not sent has to be visible somewhere."
  (che-ui-auto-test--with-session
    (che-ui--dispatch-command (che-command-parse "/stage one"))
    (che-ui--dispatch-command (che-command-parse "two"))
    (should (string-match-p "staged: 2" (che-ui--status-line session)))
    (should (string-match-p
             "staged: 2"
             (buffer-substring-no-properties (point-min) (point-max))))))

(ert-deftest che-ui-tool-result-lines-truncate-long-results ()
  "Test oversized tool results are truncated with an omission marker."
  (let* ((che-tool-caller-result-max-chars 20)
         (lines (che-ui--tool-result-lines
                 '((:name "files_read" :arguments (("path" . "fixture/x"))))
                 (list (make-string 50 ?x)))))
    (should (string-match-p "characters omitted from the middle" (car lines)))
    ;; Both ends survive the cut; only the middle is gone.
    (should (string-match-p "x\\{8\\}" (car lines)))))

(ert-deftest che-ui-get-response-streaming-uses-stream-transport ()
  "Test streaming UI requests go through the agent stream transport."
  (che-test-with-temp-dir
   (let* ((che-session-directory temp-dir)
          (session (che-session-create "Stream Session" 'kimi))
          (che-ui--messages-end nil)
          captured-config)
     (che-session-add-message
      session
      (make-che-message
       :id "user-1"
       :role :user
       :content "Hello"
       :timestamp (current-time)))
     (with-temp-buffer
       (setq-local che--current-session session)
       (che-ui-setup-buffer session)
       (cl-letf (((symbol-function 'che-agent-start)
                  (lambda (config)
                    (setq captured-config config)
                    nil)))
         (che-ui--get-response-streaming)
         (should (eq (plist-get captured-config :transport) 'stream))
         (should (plist-get captured-config :on-event))
         (should (eq (plist-get captured-config :session) session)))))))

(ert-deftest che-ui-tool-system-message-keeps-its-rebuild-source ()
  "The Agent can rebuild the textual tool contract after the menu changes."
  (che-test-with-temp-dir
   (let* ((che-session-directory temp-dir)
          (session (che-session-create "Tool prompt" 'kimi)))
     (with-temp-buffer
       (setq-local che--current-session session)
       (cl-letf (((symbol-function 'che-tool-caller-build-system-prompt)
                  (lambda (base &optional _limit _session _stable-tail _runtime-tail)
                    (concat base "\nexpanded"))))
         (let* ((messages (che-ui--prepare-messages-with-tools nil))
                (system (car messages))
                (base (plist-get (che-message-metadata system)
                                 :tool-system-prompt-base)))
           (should (stringp base))
           (should (string-match-p "You are a helpful assistant" base))
           (should (string-suffix-p "expanded"
                                    (che-message-content system)))))))))

(ert-deftest che-ui-stop-summary-distinguishes-plan-barriers ()
  "A plan lifecycle stop is never described as generic step exhaustion."
  (should (equal (che-ui--agent-stop-summary 'active-plan-unclosed)
                 "Stopped because the durable work plan remains open"))
  (should (equal (che-ui--agent-stop-summary 'work-plan-blocked)
                 "Stopped because the durable work plan is blocked")))

(ert-deftest che-ui-stop-summary-explains-requirement-blockers ()
  "A requirement blocker must not be presented as a step-budget stop."
  (should (equal
           (che-ui--agent-stop-summary 'requirement-blocked)
           "Stopped because a governed requirement blocks continuation")))

(ert-deftest che-ui-the-waiting-state-is-drawn-before-the-transport ()
  "The reader has to see something between RET and the request going out.

Nothing painted a frame there: the question was in the buffer unpainted
and the live line waited on a refresh timer a second away, so both
arrived together once the request was already on the wire -- which reads
as the send having waited for it."
  (che-test-with-temp-dir
   (let* ((che-session-directory temp-dir)
          (session (che-session-create "Waiting" 'kimi))
          (drawn-before-preparing nil))
     (che-session-add-message
      session
      (che-transcript-stamp
       (make-che-message :id "user-1" :role :user :content "Hello"
                          :timestamp (current-time))
       :turn 1 :step 0 :category 'user))
     (with-temp-buffer
       (setq-local che--current-session session)
       (che-ui-setup-buffer session)
       (cl-letf* ((prepare (symbol-function 'che-ui--prepare-messages-with-tools))
                  ((symbol-function 'che-ui--prepare-messages-with-tools)
                   (lambda (messages)
                     (setq drawn-before-preparing
                           (buffer-substring-no-properties (point-min) (point-max)))
                     (funcall prepare messages)))
                  ((symbol-function 'che-agent-start) (lambda (_config) nil)))
         (che-ui--get-response-streaming))
       ;; The question and a waiting line naming the preparation phase,
       ;; both on screen before any of the request work has been done.
       (should (string-match-p "You:\nHello" drawn-before-preparing))
       (should (string-match-p "Preparing context and the tool prompt"
                               drawn-before-preparing))))))

(ert-deftest che-ui-get-response-sync-uses-sync-transport ()
  "Test non streaming UI requests go through the agent sync transport."
  (che-test-with-temp-dir
   (let* ((che-session-directory temp-dir)
          (session (che-session-create "Sync Session" 'kimi))
          (che-ui--messages-end nil)
          captured-config)
     (che-session-add-message
      session
      (make-che-message
       :id "user-1"
       :role :user
       :content "Hello"
       :timestamp (current-time)))
     (with-temp-buffer
       (setq-local che--current-session session)
       (che-ui-setup-buffer session)
       (cl-letf (((symbol-function 'che-agent-start)
                  (lambda (config)
                    (setq captured-config config)
                    nil)))
         (che-ui--get-response-sync)
         (should (eq (plist-get captured-config :transport) 'sync))
         (should (equal (plist-get captured-config :max-steps)
                        che-ui-tool-loop-max-steps)))))))

(ert-deftest che-ui-render-response-state-appends-only-delta-on-growth ()
  "Test growing content reuses the slot and only appends the delta."
  (che-test-with-temp-dir
   (let* ((che-session-directory temp-dir)
          (session (che-session-create "Render Session" 'kimi)))
     (with-temp-buffer
       (setq-local che--current-session session)
       (che-ui-setup-buffer session)
       (goto-char che-ui--messages-end)
       (insert "Assistant:\n")
       (set-marker che-ui--messages-end (point))
       (let ((content-start (copy-marker (point))))
         (che-ui--render-response-state (current-buffer) content-start "abc" nil)
         (che-ui--render-response-state (current-buffer) content-start "abcdef" nil)
         (should (string-match-p "abcdef" (buffer-string)))
         (should-not (string-match-p "abcabcdef" (buffer-string)))
         ;; Shrinking content falls back to a full replace.
         (che-ui--render-response-state (current-buffer) content-start "ab" nil)
         (should (string-match-p "Assistant (live):\nab\n\n"
                                 (buffer-string))))))))

(ert-deftest che-ui-live-render-parses-only-the-unstable-markdown-tail ()
  "Growing output does not repeatedly parse already stable Markdown blocks."
  (che-test-with-temp-dir
   (let* ((che-session-directory temp-dir)
          (session (che-session-create "Render Tail" 'kimi)))
     (with-temp-buffer
       (setq-local che--current-session session)
       (che-ui-setup-buffer session)
       (che-ui--render-response-state
        (current-buffer) nil "done\n\nwriting" nil)
       (let (parsed)
         (cl-letf (((symbol-function 'che-ui--fence-safe-prefix-length)
                    (lambda (text)
                      (push text parsed)
                      0)))
           (che-ui--render-response-state
            (current-buffer) nil "done\n\nwriting more" nil))
         (should (equal parsed '("writing more"))))))))

(ert-deftest che-ui-active-response-coalesces-live-paints ()
  "A burst of transport events schedules one paint with the newest state."
  (let (scheduled-callback scheduled-buffer paints)
    (with-temp-buffer
      (che-ui--performance-start "request" "session")
      (cl-letf (((symbol-function 'che-ui--response-active-p)
                 (lambda () t))
                ((symbol-function 'timerp)
                 (lambda (value) (eq value 'scheduled)))
                ((symbol-function 'run-at-time)
                 (lambda (_delay _repeat callback buffer)
                   (setq scheduled-callback callback)
                   (setq scheduled-buffer buffer)
                   'scheduled))
                ((symbol-function 'che-ui--render-response-state-now)
                 (lambda (_buffer _start content &rest _)
                   (push content paints))))
        (dotimes (index 100)
          (che-ui--render-response-state
           (current-buffer) nil (number-to-string index) nil))
        (should (eq che-ui--live-render-timer 'scheduled))
        (should-not paints)
        (funcall scheduled-callback scheduled-buffer)
        (should (equal paints '("99")))
        (should-not che-ui--live-render-timer)
        (should-not che-ui--pending-live-render)
        (should (= (plist-get che-ui--performance :render-request-count) 100))
        (should (= (plist-get che-ui--performance :render-scheduled-count) 1))
        (should (= (plist-get che-ui--performance :render-coalesced-count)
                   99))
        (should (= (plist-get che-ui--performance :timer-fire-count) 1))))))

(ert-deftest che-ui-performance-checkpoints-are-rate-limited ()
  "An active request emits bounded diagnostics only at its checkpoint cadence."
  (let ((now 29.0)
        (che-log-enabled t)
        writes)
    (with-temp-buffer
      (setq-local che-ui--performance
                  (list :request-id "request"
                        :started-at 0.0
                        :last-checkpoint-at 0.0
                        :start-gcs-done gcs-done
                        :start-gc-elapsed gc-elapsed))
      (cl-letf (((symbol-function 'float-time) (lambda (&optional _) now))
                ((symbol-function 'che-log--write)
                 (lambda (format-string args)
                   (push (apply #'format format-string args) writes))))
        (che-ui--performance-checkpoint)
        (should-not writes)
        (setq now 30.0)
        (che-ui--performance-checkpoint)
        (should (= (length writes) 1))
        (setq now 31.0)
        (che-ui--performance-checkpoint)
        (should (= (length writes) 1))
        (setq now 60.0)
        (che-ui--performance-checkpoint)
        (should (= (length writes) 2))
        (should (seq-every-p
                 (lambda (line) (string-prefix-p "[UI-PERF-LIVE]" line))
                 writes))))))

(ert-deftest che-ui-terminal-response-discards-pending-paint ()
  "Terminal rendering is synchronous and cannot be overwritten by a timer."
  (let ((active t)
        rendered
        cancelled)
    (with-temp-buffer
      (setq-local che-ui--live-render-timer 'scheduled)
      (setq-local che-ui--pending-live-render '(stale))
      (cl-letf (((symbol-function 'che-ui--response-active-p)
                 (lambda () active))
                ((symbol-function 'timerp)
                 (lambda (value) (eq value 'scheduled)))
                ((symbol-function 'cancel-timer)
                 (lambda (_timer) (setq cancelled t)))
                ((symbol-function 'che-ui--render-response-state-now)
                 (lambda (_buffer _start content &rest _)
                   (setq rendered content))))
        (setq active nil)
        (che-ui--render-response-state
         (current-buffer) nil "final" nil)
        (should cancelled)
        (should (equal rendered "final"))
        (should-not che-ui--live-render-timer)
        (should-not che-ui--pending-live-render)))))

(ert-deftest che-ui-diagnostics-refresh-does-not-paint-panel-twice ()
  "One diagnostics event enters the shared coalesced paint path only once."
  (let ((refreshes 0)
        (panel-updates 0))
    (with-temp-buffer
      (setq-local che-ui--current-request-id "request")
      (cl-letf (((symbol-function 'che-ui--refresh-live-response)
                 (lambda (&optional _snapshot) (setq refreshes (1+ refreshes))))
                ((symbol-function 'che-request-surface-update-panel-if-visible)
                 (lambda (&rest _) (setq panel-updates (1+ panel-updates)))))
        (che-ui--refresh-live-surfaces '(:status active))
        (should (= refreshes 1))
        (should (zerop panel-updates))))))

(ert-deftest che-ui-insertion-goes-through-the-one-renderer ()
  "Styling arrives with the text rather than from a pass over it after.

The pass that used to add headings and bold ran in one place, at the end
of a turn, so the next redraw -- a fold, a reopen, an appended message --
dropped what it had added.  There is nothing to re-run now: the styling
is a property of the rendering, and every path renders from the same
recorded Markdown."
  (with-temp-buffer
    (che-ui--insert-formatted-response
     "## Title\n\nA **bold** word.\n\n```elisp\n(code here)\n```")
    (goto-char (point-min))
    (search-forward "Title")
    (should (memq 'che-markdown-heading-1
                  (let ((face (get-text-property (1- (point)) 'face)))
                    (if (listp face) face (list face)))))
    (goto-char (point-min))
    (search-forward "bold")
    (should (memq 'bold (let ((face (get-text-property (1- (point)) 'face)))
                          (if (listp face) face (list face)))))
    (goto-char (point-min))
    (search-forward "(code here)")
    (should (memq 'che-code-block-face
                  (let ((face (get-text-property (line-beginning-position)
                                                 'face)))
                    (if (listp face) face (list face)))))
    ;; And the buffer still holds what the model wrote, hashes and stars
    ;; included, so copying a reply gives back its source.
    (should (string-match-p "## Title" (buffer-string)))
    (should (string-match-p "\\*\\*bold\\*\\*" (buffer-string)))))

(ert-deftest che-ui-role-colour-is-recoverable-from-semantic-state ()
  "Role labels retain enough identity to restore a lost face property."
  (with-temp-buffer
    (che-ui--insert-role-label 'assistant)
    (remove-text-properties (point-min) (point-max) '(face nil))
    (should-not (get-text-property (point-min) 'face))
    (che-ui--repair-role-faces (point-min) (point-max))
    (should (eq (get-text-property (point-min) 'face)
                'che-ui-role-assistant))))

(ert-deftest che-ui-navigation-has-no-presentation-repair-hook ()
  "Cursor motion and scrolling do not run transcript repair work."
  (with-temp-buffer
    (che-mode)
    (should-not (memq 'che-ui--repair-visible-presentation
                      post-command-hook))))

(ert-deftest che-ui-request-state-is-buffer-local-per-session ()
  "Test two chat buffers keep independent active run state."
  (with-temp-buffer
    (setq che-ui--active-agent-run 'run-a)
    (setq che-ui--active-request-handle 'handle-a)
    (with-temp-buffer
      (should-not che-ui--active-agent-run)
      (should-not che-ui--active-request-handle)
      (setq che-ui--active-agent-run 'run-b))
    (should (eq che-ui--active-agent-run 'run-a))
    (should (eq che-ui--active-request-handle 'handle-a))))

(ert-deftest che-ui-interleaved-session-buffers-keep-presentation-state-local ()
  "One thousand alternating live redraws cannot cross session boundaries."
  (che-test-with-temp-dir
   (let* ((che-session-directory temp-dir)
          (session-a (che-session-create "Presentation A" 'kimi))
          (session-b (che-session-create "Presentation B" 'deepseek))
          (buffer-a (generate-new-buffer " *chat presentation a*"))
          (buffer-b (generate-new-buffer " *chat presentation b*")))
     (unwind-protect
         (progn
           (with-current-buffer buffer-a
             (setq-local che--current-session session-a)
             (che-ui-setup-buffer session-a)
             (setq che-ui--opened-fold-groups '("fold-a"))
             (goto-char (point-max))
             (insert "draft-a"))
           (with-current-buffer buffer-b
             (setq-local che--current-session session-b)
             (che-ui-setup-buffer session-b)
             (setq che-ui--opened-fold-groups '("fold-b"))
             (goto-char (point-max))
             (insert "draft-b"))
           (dotimes (index 1000)
             (let ((buffer (if (zerop (% index 2)) buffer-a buffer-b))
                   (owner (if (zerop (% index 2)) "A" "B")))
               (with-current-buffer buffer
                 (setq che-ui--live-response-content
                       (format "## Session %s\n\nupdate %d" owner index))
                 ;; Model a display pass dropping a visible role colour.
                 (when (zerop (% index 100))
                   (remove-text-properties
                    (marker-position che-ui--live-start)
                    (marker-position che-ui--messages-end)
                    '(face nil)))
                 (che-ui--render-live-region))))
           (dolist (entry `((,buffer-a ,session-a "A" "draft-a" "fold-a")
                            (,buffer-b ,session-b "B" "draft-b" "fold-b")))
             (with-current-buffer (nth 0 entry)
               (should (eq che--current-session (nth 1 entry)))
               (should (equal (che-ui--input-text) (nth 3 entry)))
               (should (equal che-ui--opened-fold-groups
                              (list (nth 4 entry))))
               (goto-char (marker-position che-ui--live-start))
               (search-forward (format "Session %s" (nth 2 entry))
                               che-ui--messages-end)
               (let ((face (get-text-property (1- (point)) 'face)))
                 (should
                  (memq 'che-markdown-heading-1
                        (if (listp face) face (list face)))))
               (goto-char (marker-position che-ui--live-start))
               (search-forward (che-ui--role-label 'assistant-live)
                               che-ui--messages-end)
               (should (eq (get-text-property (1- (point)) 'face)
                           (alist-get 'assistant-live
                                      che-ui--role-faces))))))
       (when (buffer-live-p buffer-a) (kill-buffer buffer-a))
       (when (buffer-live-p buffer-b) (kill-buffer buffer-b))))))

(ert-deftest che-ui-follow-live-output-skips-scrolled-up-window ()
  "Test a scrolled-up window is never yanked to the response edge."
  (with-temp-buffer
    (insert (make-string 4000 ?x))
    (setq che-ui--messages-end (copy-marker (- (point-max) 4)))
    (setq che-ui--input-overlay (copy-marker (point-max)))
    (let (moved)
      (cl-letf (((symbol-function 'get-buffer-window-list)
                 (lambda (&rest _) (list 'fake-window)))
                ((symbol-function 'window-live-p) (lambda (_) t))
                ((symbol-function 'window-point) (lambda (_) 1))
                ((symbol-function 'window-end) (lambda (&rest _) 10))
                ((symbol-function 'set-window-point)
                 (lambda (_w pos) (setq moved pos))))
        (che-ui--follow-live-output (current-buffer))
        (should-not moved)))))

(ert-deftest che-ui-following-requires-the-exact-pre-render-edge ()
  "Being merely close to the bottom is still a manual reading position."
  (should-not (che-ui-window-follows-p 900 999 nil 1 1000))
  (should (che-ui-window-follows-p 900 1000 nil 1 1000))
  (should-not (che-ui-window-follows-p 1000 1000 900 1 1000)))

(ert-deftest che-ui-live-output-preserves-a-real-manual-scroll-anchor ()
  "Appending live output keeps the same historical line at the window top."
  (save-window-excursion
    (with-temp-buffer
      (switch-to-buffer (current-buffer))
      (dotimes (index 200)
        (insert (format "history-%03d\n" index)))
      (setq che-ui--messages-end (copy-marker (point-max)))
      (setq che-ui--input-overlay (copy-marker (point-max) t))
      (goto-char (point-min))
      (forward-line 19)
      (set-window-start (selected-window) (point))
      (forward-line 5)
      (set-window-point (selected-window) (point))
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

(ert-deftest che-ui-follow-live-output-follows-edge-window ()
  "Test a window near the bottom edge follows the response edge."
  (with-temp-buffer
    (insert (make-string 4000 ?x))
    (setq che-ui--messages-end (copy-marker (- (point-max) 4)))
    (setq che-ui--input-overlay (copy-marker (point-max)))
    (let (moved)
      (cl-letf (((symbol-function 'get-buffer-window-list)
                 (lambda (&rest _) (list 'fake-window)))
                ((symbol-function 'window-live-p) (lambda (_) t))
                ((symbol-function 'window-point)
                 (lambda (_) (- (point-max) 40)))
                ((symbol-function 'window-end)
                 (lambda (&rest _) (point-max)))
                ((symbol-function 'set-window-point)
                 (lambda (_w pos) (setq moved pos))))
        (che-ui--follow-live-output (current-buffer))
        (should (equal moved (marker-position che-ui--messages-end)))))))

(ert-deftest che-ui-follow-live-output-never-yanks-input-point ()
  "A window whose point is in the input area keeps its own point.
The view may re-anchor to keep the buffer end visible, but the cursor
stays where the person left it; it is never moved to the response edge."
  (with-temp-buffer
    (insert (make-string 4000 ?x))
    (setq che-ui--messages-end (copy-marker (- (point-max) 4)))
    (setq che-ui--input-overlay (copy-marker (- (point-max) 3)))
    (let (moved started)
      (cl-letf (((symbol-function 'get-buffer-window-list)
                 (lambda (&rest _) (list 'fake-window)))
                ((symbol-function 'window-live-p) (lambda (_) t))
                ((symbol-function 'window-point) (lambda (_) (point-max)))
                ((symbol-function 'window-start)
                 (lambda (&rest _) (- (point-max) 20)))
                ((symbol-function 'window-end)
                 (lambda (&rest _) (point-max)))
                ((symbol-function 'window-body-height) (lambda (_) 10))
                ((symbol-function 'set-window-start)
                 (lambda (_w pos &optional _noforce) (setq started pos)))
                ((symbol-function 'set-window-point)
                 (lambda (_w pos) (setq moved pos))))
        (let ((state (che-ui--capture-live-window-state (current-buffer))))
          (che-ui--follow-live-output (current-buffer) state))
        (should (equal moved (point-max)))
        (should started)))))

(ert-deftest che-ui-live-output-keeps-input-window-anchor ()
  "An input cursor does not authorize the renderer to scroll its window."
  (save-window-excursion
    (with-temp-buffer
      (switch-to-buffer (current-buffer))
      (dotimes (index 200)
        (insert (format "history-%03d\n" index)))
      (setq che-ui--live-start (copy-marker (point-max) nil))
      (insert "partial reply\n")
      (setq che-ui--messages-end (copy-marker (point-max)))
      (insert "PROMPT> ")
      (setq che-ui--input-overlay (copy-marker (point-max) t))
      ;; Idle at the bottom: cursor in the input, window start inside the
      ;; tail about to be redrawn.
      (goto-char (point-max))
      (set-window-point (selected-window) (point-max))
      (set-window-start (selected-window)
                        (marker-position che-ui--live-start) t)
      (redisplay t)
      (let ((state (che-ui--capture-live-window-state (current-buffer))))
        (goto-char (marker-position che-ui--live-start))
        (delete-region (point) che-ui--messages-end)
        (dotimes (index 30)
          (insert (format "reply line %02d\n" index)))
        (set-marker che-ui--messages-end (point))
        (che-ui--follow-live-output (current-buffer) state))
      (redisplay t)
      (should (= (window-start (selected-window))
                 (marker-position che-ui--live-start))))))

(ert-deftest che-ui-live-output-keeps-offset-for-a-tail-reading-position ()
  "A reading position inside the tail stays anchored to the same content offset."
  (with-temp-buffer
    (insert (make-string 4000 ?x))
    (setq che-ui--live-start (copy-marker (- (point-max) 100) nil))
    (setq che-ui--messages-end (copy-marker (- (point-max) 4)))
    (setq che-ui--input-overlay (copy-marker (- (point-max) 3)))
    (let (moved started)
      (cl-letf (((symbol-function 'get-buffer-window-list)
                 (lambda (&rest _) (list 'fake-window)))
                ((symbol-function 'window-live-p) (lambda (_) t))
                ;; Reading inside the tail, not at the bottom.
                ((symbol-function 'window-point)
                 (lambda (_) (marker-position che-ui--live-start)))
                ((symbol-function 'window-start)
                 (lambda (&rest _) (marker-position che-ui--live-start)))
                ((symbol-function 'window-end)
                 (lambda (&rest _) (- (point-max) 200)))
                ((symbol-function 'set-window-start)
                 (lambda (_w pos &optional _noforce) (setq started pos)))
                ((symbol-function 'set-window-point)
                 (lambda (_w pos) (setq moved pos))))
        (let ((state (che-ui--capture-live-window-state (current-buffer))))
          ;; Redraw the tail: delete and reinsert different content.
          (goto-char (marker-position che-ui--live-start))
          (delete-region (point) che-ui--messages-end)
          (dotimes (index 30)
            (insert (format "reply line %02d\n" index)))
          (set-marker che-ui--messages-end (point))
          (che-ui--follow-live-output (current-buffer) state)
          (should (equal started (marker-position che-ui--live-start)))
          (should (equal moved (marker-position che-ui--live-start))))))))

(ert-deftest che-ui-attachment-draft-is-visible-and-sends-without-text ()
  "A staged file is visible at the prompt and can form a message by itself."
  (che-test-with-temp-dir
   (let* ((che-attachment-directory (expand-file-name "attachments" temp-dir))
          (file (expand-file-name "screen.png" temp-dir))
          (session (che-session-create "attachments" 'kimi)))
     (with-temp-file file
       (set-buffer-multibyte nil)
       (insert "not-a-real-png"))
     (with-temp-buffer
       (setq-local che--current-session session)
       (che-ui-setup-buffer session)
       (che-test-silently (che-ui-attach-file file))
       (let ((prompt (che-ui--pending-attachments-prompt)))
         (should (string-match-p "Attachments (1)" prompt))
         (should (string-match-p "screen.png" prompt)))
       (cl-letf (((symbol-function 'che-ui--get-response) #'ignore))
         (che-test-silently (che-ui-send-message)))
       (let* ((message (car (che-session-messages session)))
              (parts (che-message-parts message)))
         (should (string-empty-p (che-message-text message)))
         (should (= 1 (length parts)))
         (should (eq 'image (che-content-part-type (car parts))))
         (should-not che-ui--pending-content-parts))))))

(ert-deftest che-ui-control-command-keeps-staged-attachments ()
  "A command beside a draft does not silently consume its attachment."
  (che-test-with-temp-dir
   (let* ((che-attachment-directory (expand-file-name "attachments" temp-dir))
          (file (expand-file-name "notes.txt" temp-dir))
          (session (che-session-create "attachments" 'kimi)))
     (with-temp-file file (insert "notes"))
     (with-temp-buffer
       (setq-local che--current-session session)
       (che-ui-setup-buffer session)
       (che-test-silently (che-ui-attach-file file))
       (goto-char (point-max))
       (insert "/pwd")
       (che-test-silently (che-ui-send-message))
       (should (= 1 (length che-ui--pending-content-parts)))))))

(ert-deftest che-ui-edit-resend-restores-message-attachments ()
  "Editing a user turn restores both its text and its attachment draft."
  (che-test-with-temp-dir
   (let* ((che-attachment-directory (expand-file-name "attachments" temp-dir))
          (file (expand-file-name "design.txt" temp-dir))
          (session (che-session-create "edit attachment" 'kimi)))
     (with-temp-file file (insert "design"))
     (let ((part (che-content-attach-file file)))
       (che-session-add-message
        session
        (make-che-message
         :id "user-with-file" :role :user :content "review this"
         :content-parts (list (che-content-text-part "review this") part))))
     (with-temp-buffer
       (setq-local che--current-session session)
       (che-ui-setup-buffer session)
       (che-ui-edit-last-user-message)
       (should (= 1 (length che-ui--pending-content-parts)))
       (should (equal "design.txt"
                      (che-content-part-name
                       (car che-ui--pending-content-parts))))
       (should (string= "review this"
                        (buffer-substring-no-properties
                         (marker-position che-ui--input-overlay)
                         (point-max))))))))

(ert-deftest che-ui-user-message-checkpoints-before-session-write ()
  "An accepted user Turn is recoverable before it enters session history."
  (che-test-with-temp-dir
   (let* ((che-checkpoint-directory
           (expand-file-name "checkpoints/" temp-dir))
          (che-checkpoint--registry (make-hash-table :test 'equal))
          (session (che-session-create "Checkpoint send" 'kimi))
          response-started)
     (che-session-set-working-directory session temp-dir)
     (with-temp-buffer
       (let ((default-directory (file-name-as-directory temp-dir)))
         (setq-local che--current-session session)
         (che-ui-setup-buffer session)
         (cl-letf (((symbol-function 'che-ui--redraw-conversation) #'ignore)
                   ((symbol-function 'che-ui--get-response)
                    (lambda () (setq response-started t))))
           (che-ui--send-user-message "recover me"))))
     (let* ((messages (che-session-messages session))
            (message (car messages))
            (checkpoint (car (che-checkpoint-list
                              (che-session-id session)))))
       (should response-started)
       (should (= (length messages) 1))
       (should checkpoint)
       (should-not (che-checkpoint-conversation-head-id checkpoint))
       (should (equal (plist-get (che-message-metadata message)
                                 :checkpoint-id)
                      (che-checkpoint-id checkpoint)))))))

(ert-deftest che-ui-checkpoint-failure-blocks-message-and-response ()
  "A failed pre-Turn checkpoint cannot leave an unprotected user message."
  (che-test-with-temp-dir
   (let ((session (che-session-create "Checkpoint failure" 'kimi))
         response-started)
     (che-session-set-working-directory session temp-dir)
     (with-temp-buffer
       (let ((default-directory (file-name-as-directory temp-dir)))
         (setq-local che--current-session session)
         (che-ui-setup-buffer session)
         (cl-letf (((symbol-function 'che-checkpoint-create)
                    (lambda (&rest _args) (error "snapshot unavailable")))
                   ((symbol-function 'che-ui--redraw-conversation) #'ignore)
                   ((symbol-function 'che-ui--get-response)
                    (lambda () (setq response-started t))))
           (che-test-silently
            (che-ui--send-user-message "must not send")))))
     (should-not response-started)
     (should-not (che-session-messages session)))))

(ert-deftest che-ui-command-root-moves-the-root-not-the-cwd ()
  "/root repoints the stable anchor; the working directory stays."
  (che-test-with-temp-dir
   (let* ((che-session-directory temp-dir)
          (che-session-auto-save t)
          (root (expand-file-name "root" temp-dir))
          (work (expand-file-name "work" temp-dir))
          (session (che-session-create "Root Session" 'kimi)))
     (make-directory root t)
     (make-directory work t)
     (che-session-set-working-directory session work)
     (with-temp-buffer
       (setq-local che--current-session session)
       (setq default-directory (file-name-as-directory work))
       (cl-letf (((symbol-function 'che-ui--insert-system-message) #'ignore))
         (che-ui--command-root root)
         (should (string= (file-name-as-directory root)
                          (che-session-root-directory session)))
         (should (string= (file-name-as-directory work)
                          (che-session-working-directory session)))
         (should (string= default-directory
                          (file-name-as-directory work))))))))

(ert-deftest che-ui-command-target-add-use-and-list-share-one-registry ()
  "The slash surface delegates target mutations to the durable owner."
  (che-test-with-temp-dir
   (let* ((che-session-directory (expand-file-name "sessions/" temp-dir))
          (root (expand-file-name "target with spaces" temp-dir))
          (session (che-session-create "Target command" 'kimi))
          output)
     (make-directory root t)
     (with-temp-file (expand-file-name "build.zig" root) (insert "test"))
     (with-temp-buffer
       (setq-local che--current-session session)
       (cl-letf (((symbol-function 'che-ui--insert-system-message)
                  (lambda (text) (push text output))))
         (che-ui--command-target (concat "add " root))
         (should-not (che-work-target-list session))
         (should-not output)
         (che-ui--command-target "use target with spaces")
         (che-test-store-wait (lambda () (che-work-target-active session)))
         (should (seq-find (lambda (text) (string-match-p "Registered work target" text)) output))
         (should (seq-find (lambda (text) (string-match-p "Active work target" text)) output))
         (che-ui--command-target "list"))
       (should (= 1 (length (che-work-target-list session))))
       (should (equal "target with spaces"
                      (che-work-target-name
                       (che-work-target-active session))))
       (should (string-match-p "Registered work targets"
                               (car output)))))))

(ert-deftest che-ui-command-target-write-failure-reports-without-success ()
  "The original buffer reports a native write failure without an eager success."
  (che-test-with-temp-dir
   (let* ((che-session-writer--worker-file
           (che-test-writer-wrapper
            temp-dir
            '(advice-add 'che-session-writer-worker--atomic :before
                         (lambda (file _bytes)
                           (when (string-suffix-p ".jsonl" file)
                             (error "Injected UI target failure"))))))
          (session (make-che-session
                    :id "ui-target-failure" :created-at (current-time)
                    :updated-at (current-time) :model-id 'kimi-code))
          output)
     (with-temp-buffer
       (setq-local che--current-session session)
       (cl-letf (((symbol-function 'che-ui--insert-system-message)
                  (lambda (text) (push text output))))
         (che-ui--command-target (concat "add " temp-dir))
         (should-not output)
         (che-test-store-wait (lambda () output))
         (should (= 1 (length output)))
         (should (string-match-p "Work-target update failed" (car output)))
         (should-not (che-work-target-list session)))))))

(ert-deftest che-ui-command-target-late-report-stays-with-original-session ()
  "A switched or killed buffer never receives another Session's late success."
  (dolist (abandon '(switch kill))
    (che-test-with-temp-dir
     (let* ((session (make-che-session
                      :id "ui-target-origin" :created-at (current-time)
                      :updated-at (current-time) :model-id 'kimi-code))
            (other (make-che-session :id "other-session" :model-id 'kimi-code))
            (buffer (generate-new-buffer " *target-origin*"))
            output)
       (unwind-protect
           (cl-letf (((symbol-function 'che-ui--insert-system-message)
                      (lambda (text) (push text output))))
             (with-current-buffer buffer
               (setq-local che--current-session session)
               (che-ui--command-target (concat "add " temp-dir))
               (should-not output)
               (when (eq abandon 'switch)
                 (setq-local che--current-session other)))
             (when (eq abandon 'kill) (kill-buffer buffer))
             (che-test-store-wait (lambda () (che-work-target-list session)))
             (should-not output)
             (should-not (che-work-target-list other)))
         (when (buffer-live-p buffer) (kill-buffer buffer)))))))

(ert-deftest che-ui-project-context-names-root-and-current-directory ()
  "The directories fragment names both directories and the AGENTS.md rule."
  (che-test-with-temp-dir
   (let* ((che-session-directory temp-dir)
          (root (expand-file-name "root" temp-dir))
          (work (expand-file-name "work" temp-dir))
          (session (che-session-create "Ctx Session" 'kimi)))
     (make-directory root t)
     (make-directory work t)
     (che-session-set-root-directory session root)
     (che-session-set-working-directory session work)
     (let* ((fragments (che-ui--project-context session))
            (fragment (car fragments))
            (payload (che-context-fragment-payload fragment)))
       (should (string-match-p (regexp-quote (file-name-as-directory root))
                               payload))
       (should (string-match-p (regexp-quote (file-name-as-directory work))
                               payload))
       (should (string-match-p "MUST read and obey AGENTS.md" payload))
       (should (eq (che-context-fragment-residency fragment) 'protected))))))

(ert-deftest che-ui-project-context-does-not-infer-root-from-cwd ()
  "A cwd-only Session reports an explicitly absent root."
  (che-test-with-temp-dir
   (let* ((che-session-directory temp-dir)
          (work (expand-file-name "work" temp-dir))
          (session (che-session-create "No root" 'kimi)))
     (make-directory work t)
     (che-session-set-working-directory session work)
     (let* ((fragment (car (che-ui--project-context session)))
            (payload (che-context-fragment-payload fragment))
            (metadata (che-context-fragment-metadata fragment)))
       (should (string-match-p "Root directory.*(none)" payload))
       (should (string-match-p (regexp-quote (file-name-as-directory work))
                               payload))
       (should-not (alist-get 'root metadata))))))

(ert-deftest che-ui-project-context-reads-agents-files-from-both-directories ()
  "Instructions come from the root and from a cwd outside it alike."
  (che-test-with-temp-dir
   (let* ((che-session-directory temp-dir)
          (root (expand-file-name "root" temp-dir))
          (work (expand-file-name "work" temp-dir))
          (session (che-session-create "Ctx Session" 'kimi)))
     (make-directory root t)
     (make-directory work t)
     (with-temp-file (expand-file-name "AGENTS.md" root)
       (insert "root-rules-unique-marker"))
     (with-temp-file (expand-file-name "AGENTS.md" work)
       (insert "work-rules-unique-marker"))
     (che-session-set-root-directory session root)
     (che-session-set-working-directory session work)
     (let* ((fragments (che-ui--project-context session))
            (payloads (mapconcat #'che-context-fragment-payload
                                 fragments "\n")))
       (should (string-match-p "root-rules-unique-marker" payloads))
       (should (string-match-p "work-rules-unique-marker" payloads))))))

(ert-deftest che-ui-project-context-keeps-active-target-in-its-own-scope ()
  "An active target contributes instructions without replacing root or cwd."
  (che-test-with-temp-dir
   (let* ((che-session-directory (expand-file-name "sessions/" temp-dir))
          (root (expand-file-name "root" temp-dir))
          (work (expand-file-name "work" temp-dir))
          (target-root (expand-file-name "target" temp-dir))
          (session (che-session-create "Scoped target" 'kimi)))
     (dolist (directory (list root work target-root))
       (make-directory directory t))
     (with-temp-file (expand-file-name "Cargo.toml" target-root)
       (insert "[package]"))
     (with-temp-file (expand-file-name "AGENTS.md" target-root)
       (insert "active-target-rule-marker"))
     (che-session-set-root-directory session root)
     (che-session-set-working-directory session work)
     (let ((target (che-work-target-test--mutate #'che-work-target-register session target-root)))
       (che-work-target-test--mutate #'che-work-target-select session (che-work-target-id target))
       (let* ((fragments (che-ui--project-context session))
              (directory-fragment (car fragments))
              (payloads (mapconcat #'che-context-fragment-payload
                                   fragments "\n")))
         (should (string-match-p "active-target-rule-marker" payloads))
         (should (equal (che-work-target-id target)
                        (alist-get
                         'activeTargetId
                         (che-context-fragment-metadata
                          directory-fragment)))))))))

(ert-deftest che-ui-a-request-that-came-back-empty-stops-refreshing ()
  "An abandoned attempt must not keep a timer alive.

A live session ticked once a second for sixty-six minutes, redrawing a duration
that only grew, because the request id of an attempt stopped from the outside was
never cleared.  With the Agent run gone and the tail not moving, the guard clears
the id and the timer clears itself."
  (with-temp-buffer
    (setq-local che-ui--current-request-id "req-1"
                che-ui--active-agent-run nil
                che-ui--request-refresh-idle-ticks 0)
    ;; Moving work: the run is active, so nothing is abandoned.
    (let ((che-ui--active-agent-run 'stub-run))
      (cl-letf (((symbol-function 'che-agent-active-p) (lambda (_run) t)))
        (should-not (che-ui--request-refresh-abandoned-p))
        (should (= 0 che-ui--request-refresh-idle-ticks))))
    ;; The run is gone: the first few ticks tolerate it, the next does not.
    (cl-letf (((symbol-function 'che-agent-active-p) (lambda (_run) nil)))
      (dotimes (_ che-ui--request-refresh-abandon-ticks)
        (should-not (che-ui--request-refresh-abandoned-p)))
      (should (che-ui--request-refresh-abandoned-p))
      (should-not che-ui--current-request-id))))

(ert-deftest che-ui-cancelling-a-run-clears-what-was-refreshing-it ()
  "A cancelled run leaves nothing ticking.

The run branch of the cancel command called `che-agent-cancel' and stopped
there: the live tail, the refresh timer and the request id it reads all stayed,
which is how a session went on counting time long after its run had ended.  The
request cleanup the stream branch already used is what the run branch needed too.
"
  (with-temp-buffer
    (setq-local che-ui--current-request-id "req-cancel"
                che-ui--live-response-content "half an answer"
                che-ui--live-trailers '(:stalled)
                che-ui--active-agent-run 'stub-run)
    (let ((cancelled nil) (timer-cleared nil))
    (cl-letf (((symbol-function 'che-agent-active-p) (lambda (_run) t))
              ((symbol-function 'che-agent-cancel) (lambda (_run) (setq cancelled t)))
              ((symbol-function 'che-ui--redraw-conversation) (lambda (&rest _) nil))
              ((symbol-function 'che-ui--set-runtime-status) (lambda (&rest _) nil))
              ((symbol-function 'che-ui--performance-report) (lambda (&rest _) nil))
              ((symbol-function 'che-request-surface-update-panel-if-visible)
               (lambda (&rest _) nil))
              ((symbol-function 'che-ui--unsubscribe-request-diagnostics)
               (lambda (&rest _) nil))
              ((symbol-function 'che-ui--clear-request-refresh-timer)
               (lambda () (setq timer-cleared t)))
              ((symbol-function 'che-ui--clear-live-render-timer) (lambda () nil))
              ((symbol-function 'che-ui--clear-request-hint-timer) (lambda () nil))
              ((symbol-function 'che-ui--clear-pending-agent-start) (lambda () nil)))
      (che-ui-cancel-response)
      (should cancelled)
      (should timer-cleared)
      (should-not che-ui--current-request-id)
      (should (equal "" che-ui--live-response-content))
      (should-not che-ui--live-trailers)))))

(ert-deftest che-ui-a-localized-command-list-still-matches-what-is-typed ()
  "The name a command is shown under is not the only name that finds it.

In a localized session the candidates are the translated names, so filtering only
by the displayed name made every prefix miss: `/cm' matched nothing, the list was
computed empty and cleared, and the reader saw no list and no completion at all.
The canonical name has to match too, and the completion table has to offer both."
  (let ((che-language 'zh-cn))
    (cl-letf (((symbol-function 'che-i18n-localized-name)
               (lambda (name) (if (equal name "cmd") "取消" name))))
      ;; The completion table offers the canonical name as well as the shown one.
      (let ((table (che-ui--command-completion-table)))
        (should (member "cmd" table))
        (should (member "取消" table)))
      (with-temp-buffer
        (che-ui--setup-input-area)
        (setq-local che-input-hint-providers nil)
        (che-input-hint-register-provider #'che-ui--command-hint-model t)
        (insert "/cm")
        (let* ((model (che-ui--command-hint-model))
               (visible (che-input-hint-visible-candidates model)))
          (should model)
          (should (= 1 (length visible)))
          (should (equal "cmd" (che-input-hint-candidate-key (car visible)))))))))


(ert-deftest che-ui-command-usage-owned-queued-counts-do-not-mutate-live-state ()
  "Usage increments compose from queued counts, preserving the live baseline."
  (che-test-with-temp-dir
   (let* ((che-session-directory temp-dir)
          (che-session-auto-save t)
          (session (che-session-create "owned usage" 'kimi)))
     (che-model-storage-test--settle (che-session-save-async session))
     (with-temp-buffer
       (setq-local che--current-session session)
       (let ((first (che-ui--record-command-usage "send"))
             (second (che-ui--record-command-usage "send")))
         (should (che-session-store-handle-p first))
         (should (che-session-store-handle-p second))
         (should (= 0 (che-ui--command-usage-count "send" session)))
         (che-model-storage-test--settle second)
         (should (che-session-store-handle-published-p first))
         (should (= 2 (che-ui--command-usage-count "send" session)))
         (should (= 2 (che-ui--command-usage-count
                       "send" (che-session-load (che-session-id session))))))))))

(ert-deftest che-ui-command-usage-owned-publication-waits-and-retains-every-increment ()
  "Statistics wait for a held publication; no command or count is replayed."
  (che-test-with-temp-dir
   (let* ((che-session-directory temp-dir)
          (che-session-auto-save t)
          (session (che-session-create "held usage" 'kimi)) resume)
     (che-model-storage-test--settle (che-session-save-async session))
     (with-temp-buffer
       (setq-local che--current-session session)
       (cl-letf (((symbol-function 'che-session-publication-check-create)
                  (lambda (&rest _)
                    (lambda (_value _handle done)
                      (setq resume (lambda () (funcall done 'verified))) nil))))
         (che-session-set-metadata-async session 'fixtureSource "confirmed")
         (che-test-store-wait (lambda () resume))
         (che-ui--record-command-usage "send")
         (che-ui--record-command-usage "send")
         (che-ui--record-command-usage "stage")
         (should-not (che-session-metadata-get session :che-ui-command-usage))
         ;; Ambient auto-save changes cannot turn a durable queued intent into
         ;; an unconfirmed live edit when the held publication settles.
         (let ((che-session-auto-save nil)) (funcall resume)))
       (let ((store (che-session-storage session)))
         (che-test-store-wait (lambda () (= 0 (che-session-store-pending store))))
         (should-not (che-session-store-frozen-p store)))
       (should (= 2 (che-ui--command-usage-count "send" session)))
       (should (= 1 (che-ui--command-usage-count "stage" session)))
       (should (equal "confirmed" (che-session-metadata-get session 'fixtureSource)))))))

(ert-deftest che-ui-command-usage-owned-admission-failure-is-passive ()
  "An accounting failure cannot make a successful command signal failure."
  (che-test-with-temp-dir
   (let* ((che-session-directory temp-dir)
          (che-session-auto-save t)
          (session (che-session-create "usage failure" 'kimi)))
     (with-temp-buffer
       (setq-local che--current-session session)
       (cl-letf (((symbol-function 'che-session-set-metadata-async)
                  (lambda (&rest _) (error "fixture accounting failure"))))
         (should-not (che-ui--record-command-usage "send")))
       (should (= 0 (che-ui--command-usage-count "send" session)))))))

(ert-deftest che-ui-command-usage-owned-native-failure-keeps-live-counter ()
  "Native refusal leaves the live and on-disk baseline unchanged."
  (che-test-with-temp-dir
   (let* ((che-session-directory temp-dir)
          (che-session-auto-save t)
          (che-session-writer--worker-file
           (che-test-writer-wrapper
            temp-dir
            '(advice-add 'write-region :before
              (lambda (start _end file &rest _)
                (when (and (stringp start) (stringp file)
                           (string-suffix-p ".jsonl" file)
                           (string-match-p "che-ui-command-usage" start))
                  (error "fixture usage append failure"))))))
          (session (che-session-create "usage append refusal" 'kimi)))
     (che-model-storage-test--settle (che-session-save-async session))
     (let* ((file (che-session--file-name (che-session-id session)))
            (before (che-test-store-read file)))
       (with-temp-buffer
         (setq-local che--current-session session)
         (let ((handle (che-ui--record-command-usage "send")))
           (che-test-store-wait (lambda () (che-session-store-handle-done-p handle)))
           (should-not (che-session-store-handle-published-p handle)))
         (should (= 0 (che-ui--command-usage-count "send" session))))
       (should (equal before (che-test-store-read file)))))))

(provide 'test-che-ui)
;;; test-che-ui.el ends here

(ert-deftest che-ui-target-state-appends-without-reencoding-history ()
  "Target tracking preserves journal history and restores durable target state."
  (che-test-with-temp-dir
   (let* ((che-session-directory temp-dir)
          (session (che-session-create "Target durability" 'test-model))
          (path (expand-file-name "target.el" temp-dir))
          (message (make-che-message :id "history-kept" :role :user
                                     :content "Keep this history"
                                     :timestamp (current-time))))
     (with-temp-file path (insert "(message \"hello\")"))
     (che-session-add-message session message)
     ;; This append-prefix fixture establishes an owned journal first.
     (let ((initial (che-session-save-async session)))
       (che-test-store-wait (lambda () (che-session-store-handle-done-p initial)))
       (should (che-session-store-handle-published-p initial)))
     (let* ((journal (che-session--file-name (che-session-id session)))
            (before (with-temp-buffer (insert-file-contents journal)
                                      (buffer-string))))
       (with-temp-buffer
         (setq-local che--current-session session)
         (cl-letf (((symbol-function 'che-session-save)
                    (lambda (&rest _) (error "History rewrite during live paint"))))
           (let ((handle
                  (che-ui--track-tool-targets
                   `((:type tool-call :tool "files_read"
                      :arguments (("path" . ,path)))))))
             (che-test-store-wait (lambda () (che-session-store-handle-done-p handle)))
             (should (che-session-store-handle-published-p handle)))))
       (let ((after (with-temp-buffer (insert-file-contents journal)
                                     (buffer-string)))
             (restored (che-session-load (che-session-id session))))
         (should (string-prefix-p before after))
         (should (> (length after) (length before)))
         (should (= 1 (length (che-session-messages restored))))
         (should (equal "history-kept"
                        (che-message-id (car (che-session-messages restored)))))
         (should (equal (file-truename path)
                        (che-session-metadata-get restored
                                                  :che-ui-preferred-target-path))))))))

(ert-deftest che-ui-raw-view-uses-only-own-request-diagnostics ()
  "Inspection never falls back to a historical message or foreign request."
  (let* ((che-request-diagnostics--traces (make-hash-table :test 'equal))
         (session (make-che-session :id "own-session"))
         (id (che-request-diagnostics-create
              'chat 'deepseek "model" '(:session-id "own-session")))
         displayed)
    (with-temp-buffer
      (setq-local che--current-session session)
      (setq-local che-ui--latest-diagnostic-request-id id)
      (cl-letf (((symbol-function 'che-ui--display-raw-diagnostics)
                 (lambda (request-id) (setq displayed request-id))))
        (che-view-raw-message)
        (should (equal displayed id))
        (setq displayed nil)
        (setf (che-request-trace-metadata (che-request-diagnostics-get id))
              '(:session-id "other-session"))
        (che-view-last-raw-exchange)
        (should-not displayed)
        (che-request-diagnostics-clear id)
        (che-view-raw-message)
        (should-not displayed)))))

(ert-deftest che-ui-raw-view-reopens-a-bounded-snapshot ()
  "Refresh works in view mode and exposes capture and truncation facts."
  (let* ((che-request-diagnostics--traces (make-hash-table :test 'equal))
         (che-request-diagnostics-raw-capture-enabled t)
         (che-request-diagnostics-raw-max-event-bytes 4)
         (id (che-request-diagnostics-create 'chat 'deepseek "model"))
         buffer)
    (unwind-protect
        (cl-letf (((symbol-function 'pop-to-buffer)
                   (lambda (value &rest _) (setq buffer value))))
          (che-request-diagnostics-record-raw id 'response "abcdefgh")
          (dotimes (_ 2) (che-ui--display-raw-diagnostics id))
          (with-current-buffer buffer
            (let* ((json-object-type 'plist)
                   (data (json-read-from-string (buffer-string))))
              (should (= 4 (plist-get data :retained-bytes)))
              (should (= 1 (plist-get data :truncated-events)))
              (should (plist-get data :capture-enabled))
              (should-not (string-match-p "abcdefgh" (buffer-string))))))
      (when (buffer-live-p buffer) (kill-buffer buffer)))))
