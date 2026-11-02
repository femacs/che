;;; test-che-cli.el --- Tests for the chat command -*- lexical-binding: t -*-

;; Copyright (C) 2026 che contributors

;;; Commentary:

;; The command parser and session resume path, without a network call.

;;; Code:

(require 'ert)
(require 'test-helper)
(require 'che-cli)
(require 'che-tui)

(unless (fboundp 'che-test-store-wait)
  (defun che-test-store-wait (predicate)
    "Pump the isolated event loop until PREDICATE returns non-nil."
    (with-timeout (30 (ert-fail "Ordered Session storage timeout"))
      (while (not (funcall predicate))
        (accept-process-output nil 0.001)))))

(unless (fboundp 'che-test-store-close)
  (defun che-test-store-close (store)
    "Close STORE's owned worker and pump until this runtime releases ownership."
    (when store
      (let* ((writer (che-session-store-writer store))
             (key (che-session-writer-key writer)))
        (che-session-store-close store)
        (che-test-store-wait
         (lambda ()
           (or (not (gethash key che-session-writer--owners))
               (memq (che-session-writer-status writer)
                     '(indeterminate failed closed)))))))))

(defun test-che-cli--session (name content)
  "Create a named session whose only user message is CONTENT."
  (let ((session (che-session-create name 'kimi "test-model")))
    (che-session-add-message
     session
     (make-che-message
      :id (che-session-new-message-id)
      :role :user
      :content content
      :timestamp (current-time)))
    session))

(ert-deftest che-cli-parses-resume-and-prompt ()
  (let ((parsed (che-cli-parse '("--resume" "abc" "--model" "deepseek/flash"
                                  "--runtime" "eliscript"
                                  "hello" "there"))))
    (should (equal (plist-get parsed :resume) "abc"))
    (should-not (plist-get parsed :continue))
    (should (equal (plist-get parsed :model) "deepseek/flash"))
    (should (equal (plist-get parsed :runtime) "eliscript"))
    (should (equal (plist-get parsed :prompt) "hello there")))
  (should (equal (plist-get (che-cli-parse '("--runtime=emacs" "hi")) :runtime)
                 "emacs"))
  (should-error (che-cli-parse '("--runtime" "invalid" "hi"))))

(ert-deftest che-cli-bare-resume-means-latest ()
  (let ((parsed (che-cli-parse '("--resume" "--model" "kimi/x" "next" "word"))))
    (should (plist-get parsed :continue))
    (should-not (plist-get parsed :resume))
    (should (equal (plist-get parsed :prompt) "next word"))))

(ert-deftest che-cli-rejects-continue-with-resume ()
  (should-error (che-cli-parse '("--continue" "--resume" "abc" "hi"))))

(ert-deftest che-cli-resumes-by-name-and-continue ()
  (let ((che-session-directory (make-temp-file "che-cli-" t)))
    (unwind-protect
        (let* ((older (cl-letf (((symbol-function 'current-time)
                                (let ((time (time-subtract (current-time) 2)))
                                  (lambda () time))))
                        (test-che-cli--session "older" "first")))
               (newer (test-che-cli--session "notes" "second"))
               (by-name (che-cli--resolve-session
                         (che-cli-parse '("--resume" "notes" "again"))))
               (latest (che-cli--resolve-session
                        (che-cli-parse '("--continue" "again")))))
          (should (equal (che-session-id by-name) (che-session-id newer)))
          (should (equal (che-session-id latest) (che-session-id newer)))
          (should (equal (che-session-id older)
                         (che-session-id older))))
      (delete-directory che-session-directory t))))

(ert-deftest che-cli-run-prints-reply-and-keeps-the-turn ()
  (let ((che-session-directory (make-temp-file "che-cli-" t))
        (che-ui-request-timeout 19)
        (che-ui-tool-followup-timeout 29))
    (unwind-protect
        (cl-letf (((symbol-function 'che-agent-start)
                   (lambda (config)
                     (let ((session (plist-get config :session)))
                       (let ((message (make-che-message
                                       :id (che-session-new-message-id)
                                       :role :assistant :content "saved reply"
                                       :timestamp (current-time))))
                         (let ((handle (che-session-append-messages-async session (list message))))
                           (che-test-store-wait (lambda () (che-session-store-handle-done-p handle)))
                           (should (che-session-store-handle-published-p handle)))
                         (funcall (plist-get config :on-event)
                                  (list :type 'message-appended :message message)))
                       (funcall (plist-get config :on-event)
                                (list :type 'agent-end
                                      :status 'completed
                                      :content "saved reply"))
                       (should (eq (plist-get config :transport) 'sync))
                       (should (= 19 (plist-get
                                      (plist-get config :request-options)
                                      :timeout)))
                       (should (= 29 (plist-get
                                      (plist-get config :followup-request-options)
                                      :timeout)))
                       session)))
                  ((symbol-function 'che-ui--prepare-messages-with-tools)
                   (lambda (messages) messages)))
          (let ((printed
                 (with-output-to-string
                   (should (eq 0 (che-cli-run
                                  (che-cli-parse '("--name" "cli-test"
                                                    "say something"))))))))
            (should (string-match-p "saved reply" printed))
            (che-cli--close-stores)
            (with-output-to-string
              (should (eq 0 (che-cli-run
                             (che-cli-parse '("--resume" "cli-test"
                                               "say more"))))))
            (che-cli--close-stores)
            (let* ((resumed (che-cli--resolve-session
                             (che-cli-parse '("--resume" "cli-test" "next"))))
                   (roles (mapcar #'che-message-role
                                  (che-session-messages resumed))))
              (should (equal roles '(:user :assistant :user :assistant))))))
      (che-cli--close-stores)
      (delete-directory che-session-directory t))))

(ert-deftest che-cli-waits-for-a-late-reply ()
  (let ((che-session-directory (make-temp-file "che-cli-" t)))
    (unwind-protect
        (cl-letf (((symbol-function 'che-agent-start)
                   (lambda (config)
                     (run-at-time
                      0.05 nil
                      (lambda ()
                        (funcall (plist-get config :on-event)
                                 (list :type 'agent-end
                                       :status 'completed
                                       :content "late reply"))))))
                  ((symbol-function 'che-ui--prepare-messages-with-tools)
                   (lambda (messages) messages)))
          (let ((printed
                 (with-output-to-string
                   (should (eq 0 (che-cli-run
                                  (che-cli-parse '("wait"))))))))
            (should (string-match-p "late reply" printed))))
      (che-cli--close-stores)
      (delete-directory che-session-directory t))))

(ert-deftest che-cli-record-user-persists-explicit-transcript-turn ()
  (che-test-with-temp-dir
   (let* ((che-session-directory temp-dir)
          (session (che-session-create "CLI classified" 'kimi-code))
          (first (che-cli--record-user session "First"))
          (second (che-cli--record-user session "Second")))
     (should (eq 'user (che-transcript-category first)))
     (should (= 1 (che-transcript-turn first)))
     (should (= 2 (che-transcript-turn second)))
     (che-cli--await-input session)
     (che-test-store-close (che-session-storage session))
     (should (string-match-p "Second"
                             (che-session-log-lookup
                              (list :session-id (che-session-id session) :turn 2)))))))

(ert-deftest che-cli-record-user-on-owned-session-publishes-before-request ()
  "An already-owned journal admits input without a synchronous side writer."
  (che-test-with-temp-dir
   (let* ((che-session-directory temp-dir)
          (session (che-session-create "Owned CLI input" 'kimi-code))
          (handle (che-session-save-async session)))
     (che-test-store-wait (lambda () (che-session-store-handle-done-p handle)))
     (should (che-session-store-handle-published-p handle))
     (let ((user (che-cli--record-user session "One input")))
       (che-cli--await-input session)
       (should (equal (che-message-id user)
                      (che-message-id (car (last (che-session-messages session))))))
       (che-test-store-close (che-session-storage session))
       (should (equal "One input"
                      (che-message-content
                       (car (last (che-session-messages
                                   (che-session-load (che-session-id session))))))))))))

(ert-deftest che-cli-record-user-refuses-unpublished-input ()
  "A terminal refusal without a frozen store never admits a model request."
  (che-test-with-temp-dir
   (let* ((che-session-directory temp-dir)
          (che-session-auto-save nil)
          (session (che-session-create "Refused input" 'kimi-code))
          (handle (che-session-store--handle-create
                   :id "refused-input" :session-id (che-session-id session)
                   :kind 'append-jsonl :status 'refused :reason "Writer startup refused"))
          (requests 0))
     (che-session-set-working-directory session temp-dir)
     (unwind-protect
         (cl-letf (((symbol-function 'che-cli--resolve-session)
                    (lambda (_) session))
                   ((symbol-function 'che-session-append-messages-async)
                    (lambda (&rest _) handle))
                   ((symbol-function 'che-agent-start)
                    (lambda (&rest _) (cl-incf requests))))
           (let ((failure (should-error
                           (che-cli-run (list :format "text" :prompt "Must publish first"))
                           :type 'error)))
             (should (string-match-p "Writer startup refused"
                                     (error-message-string failure))))
           (should (= 0 requests))
           (should-not (che-session-messages session)))
       (che-test-store-close (che-session-storage session))))))

(ert-deftest che-cli-record-user-returns-after-exact-publication ()
  "The returned ingress message is already in the committed live history."
  (che-test-with-temp-dir
   (let* ((che-session-directory temp-dir)
          (che-session-auto-save nil)
          (session (che-session-create "Published ingress" 'kimi-code)))
     (unwind-protect
         (let ((user (che-cli--record-user session "Publish this input")))
           (should (equal (che-message-id user)
                          (che-message-id
                           (car (last (che-session-messages session)))))))
       (che-test-store-close (che-session-storage session))))))

(defun test-che-cli--published-plan (session handle)
  "Return SESSION's Plan only after HANDLE confirms publication."
  (che-test-store-wait (lambda () (che-session-store-handle-done-p handle)))
  (should (che-session-store-handle-published-p handle))
  (che-work-plan-current session))

(ert-deftest che-cli-tool-evidence-survives-session-resume ()
  "Untracked CLI tool results expose durable, Session-scoped Plan evidence."
  (che-test-with-temp-dir
   (let* ((default-directory temp-dir)
          (che-session-auto-save t)
          (che-tool-forge--registry (make-hash-table :test 'eq))
          (session (che-session-create "CLI evidence" 'kimi-code))
          (responses
           (list '(:content "- tool_call:\n  - name: cli-evidence-echo\n  - arguments:\n    - input: observed")
                 '(:content "done")))
          (requests nil))
     (che-test-register-tool
      (make-che-forged-tool
       :id 'cli-evidence-echo :name "CLI evidence echo"
       :description "Return an observation" :language 'elisp
       :parameters '((:name "input" :type "string" :required t))
       :compiled-function (lambda (input) (concat "echo:" input))
       :is-active t :usage-count 0))
     (che-cli--record-user session "Inspect once")
     (cl-letf (((symbol-function 'che-ui--prepare-messages-with-tools)
                #'identity)
               ((symbol-function 'che-llm-request-async)
                (lambda (_provider messages success _error _options)
                  (push messages requests)
                  (funcall success (pop responses)))))
       (should (eq 'completed
                   (plist-get (che-cli--run-agent session) :status))))
     (should (= 2 (length requests)))
     (che-test-store-close (che-session-storage session))
     (let* ((loaded (che-session-load (che-session-id session)))
            (tool-message
             (seq-find (lambda (message) (eq :tool (che-message-role message)))
                       (che-session-messages loaded)))
            (text (and tool-message (che-message-text tool-message))))
       (should (stringp text))
       (should (string-match
                "\\`Evidence ID: \\([^[:space:]]+\\)\nProgress call ID: [^\n]+\necho:observed\\'"
                text))
       (let* ((id (match-string 1 text))
              (record (seq-find
                       (lambda (entry) (equal id (alist-get 'event_id entry)))
                       (che-session-wire-read-all (che-session-id loaded))))
              (plan (test-che-cli--published-plan loaded (che-work-plan-create
                     loaded "Close observed work"
                     '(((id . "inspect") (title . "Inspect")
                        (acceptance . "A saved tool observation is available"))))))
              (other (make-che-session :id "foreign-cli-session")))
         (should record)
         (should (equal "post-tool" (alist-get 'kind record)))
         (should-not (alist-get 'agent_task_id record))
         (should-not (che-work-plan-task-id plan))
         (should (che-work-plan-evidence-known-p loaded nil id))
         (should-not (che-work-plan-evidence-known-p other nil id))
         (setq plan (test-che-cli--published-plan loaded (che-work-plan-transition-item
                     loaded (che-work-plan-id plan) (che-work-plan-revision plan)
                     "inspect" 'in-progress)))
         (setq plan (test-che-cli--published-plan loaded (che-work-plan-transition-item
                     loaded (che-work-plan-id plan) (che-work-plan-revision plan)
                     "inspect" 'completed :evidence (list id))))
         (should (eq 'completed (che-work-plan-status plan)))
         (should (equal (list id)
                        (che-work-plan-item-evidence
                         (car (che-work-plan-items plan))))))))))


(defun test-che-cli--capture-result (session event format)
  "Capture CLI stdout, stderr and the success value for EVENT."
  (let (success output errors)
    (cl-letf (((symbol-function 'external-debugging-output)
               (lambda (character) (push character errors))))
      (setq output
            (with-output-to-string
              (setq success (che-cli--emit session event format)))))
    (list :success success :stdout output
          :stderr (apply #'string (nreverse errors)))))

(ert-deftest che-cli-real-tracked-blank-answer-is-not-success ()
  "A real partial Task must not become CLI success because its Run completed."
  (che-test-with-temp-dir
   (let ((default-directory temp-dir)
         (session (che-session-create "CLI empty answer" 'kimi-code))
         end run)
     (cl-letf (((symbol-function 'che-llm-request-async)
                (che-agent-test--stub-transport '((:content "")) (list nil))))
       (setq run
             (che-agent-start
              (list :provider 'kimi-code :session session :track-task t
                    :messages (list (che-agent-test--user-message))
                    :on-event (lambda (event)
                                (when (eq (plist-get event :type) 'agent-end)
                                  (setq end event))))))
       (che-test-store-wait (lambda () (che-agent-run-state-done run))))
     (let* ((task (che-task-get (che-agent-run-state-task-id run)))
            (captured (test-che-cli--capture-result session end "json"))
            (record (json-parse-string (plist-get captured :stdout)
                                       :object-type 'alist)))
       (should (eq (che-task-status task) 'partial))
       (should (eq (plist-get end :status) 'completed))
       (should-not (plist-get captured :success))
       (should (equal "partial" (alist-get 'status record)))
       (should (equal "completed" (alist-get 'runStatus record)))
       (should (equal (che-task-id task) (alist-get 'taskId record)))
       (should (equal "partial" (alist-get 'taskOutcome record)))
       (should (equal (che-task-error task) (alist-get 'reason record)))
       (should (string-match-p "without a final answer"
                               (plist-get captured :stderr))))
     (che-test-store-close (che-session-storage session)))))

(ert-deftest che-cli-tracked-missing-outcome-is-not-success ()
  "Missing Task outcome is unknown even if the runtime and text look complete."
  (let* ((session (make-che-session :id "cli-missing-outcome"))
         (captured (test-che-cli--capture-result
                    session '(:status completed :task-id "tracked-task"
                              :content "apparently finished") "json"))
         (record (json-parse-string (plist-get captured :stdout)
                                    :object-type 'alist :null-object nil)))
    (should-not (plist-get captured :success))
    (should (equal "error" (alist-get 'status record)))
    (should (equal "completed" (alist-get 'runStatus record)))
    (should (equal "tracked-task" (alist-get 'taskId record)))
    (should-not (alist-get 'taskOutcome record))
    (should (string-match-p "outcome is unavailable" (alist-get 'reason record)))
    (should (equal "apparently finished" (alist-get 'content record)))))

(ert-deftest che-cli-completed-task-json-preserves-content-and-identities ()
  "Successful tracked output retains both identities and exact result content."
  (let* ((session (make-che-session :id "cli-completed-task"))
         (content "完成\0\n\n")
         (captured (test-che-cli--capture-result
                    session (list :status 'completed :task-id "completed-task"
                                  :task-outcome 'completed :content content) "json"))
         (record (json-parse-string (plist-get captured :stdout)
                                    :object-type 'alist :null-object nil)))
    (should (plist-get captured :success))
    (should (equal "completed" (alist-get 'status record)))
    (should (equal "completed" (alist-get 'runStatus record)))
    (should (equal "completed-task" (alist-get 'taskId record)))
    (should (equal "completed" (alist-get 'taskOutcome record)))
    (should (equal content (alist-get 'content record)))
    (should-not (alist-get 'reason record))
    (should (string-empty-p (plist-get captured :stderr)))))

(ert-deftest che-cli-default-waiter-has-no-whole-turn-deadline ()
  "Advancing wall time cannot stop useful work under the default policy."
  (should-not (default-value 'che-cli--turn-timeout))
  (che-test-with-temp-dir
   (let* ((session (che-session-create "CLI unlimited" 'kimi-code))
          (owned (che-agent--run-create :session session))
          (che-cli--turn-timeout nil)
          (clock 0) (waits 0) callback)
     (cl-letf (((symbol-function 'che-session-storage) (lambda (_) 'fixture-store))
               ((symbol-function 'che-session-store-pending) (lambda (_) 0))
               ((symbol-function 'che-session-store-frozen-p) (lambda (_) nil))
               ((symbol-function 'che-ui--prepare-messages-with-tools) #'identity)
               ((symbol-function 'float-time)
                (lambda (&rest _) (cl-incf clock 10000)))
               ((symbol-function 'che-agent-start)
                (lambda (config)
                  (setq callback (plist-get config :on-event)) owned))
               ((symbol-function 'accept-process-output)
                (lambda (&rest _)
                  (cl-incf waits)
                  (when (= waits 2)
                    (setf (che-agent-run-state-done owned) t)
                    (funcall callback '(:type agent-end :status completed)))))
               ((symbol-function 'che-agent-stop)
                (lambda (&rest _) (ert-fail "Default waiter stopped work"))))
       (should (eq 'completed (plist-get (che-cli--run-agent session) :status))))
     (should (= waits 2)))))

(ert-deftest che-cli-deadline-stops-only-its-owned-run ()
  (che-test-with-temp-dir
   (let* ((session (che-session-create "CLI deadline" 'kimi-code))
          (owned (che-agent--run-create :session session))
          (foreign (che-agent--run-create :session session))
          (che-cli--turn-timeout 0.01)
          (kill-emacs-hook (list #'ignore))
          callback stopped)
     (cl-letf (((symbol-function 'che-session-storage) (lambda (_) 'fixture-store))
               ((symbol-function 'che-session-store-pending) (lambda (_) 0))
               ((symbol-function 'che-session-store-frozen-p) (lambda (_) nil))
               ((symbol-function 'che-ui--prepare-messages-with-tools) #'identity)
               ((symbol-function 'che-agent-start)
                (lambda (config)
                  (setq callback (plist-get config :on-event))
                  owned))
               ((symbol-function 'che-agent-stop)
                (lambda (run reason &optional _id)
                  (push (cons run reason) stopped)
                  (setf (che-agent-run-state-done run) t)
                  (funcall callback '(:type agent-end :status cancelled)))))
       (should (eq (plist-get (che-cli--run-agent session) :status) 'cancelled)))
     (should (= 1 (length stopped)))
     (should (eq (caar stopped) owned))
     (should (string-match-p "deadline" (cdar stopped)))
     (should (che-agent-active-p foreign))
     (should (equal kill-emacs-hook (list #'ignore))))))

(ert-deftest che-cli-waiter-error-cancels-owned-run-and-removes-hook ()
  (che-test-with-temp-dir
   (let* ((session (che-session-create "CLI wait error" 'kimi-code))
          (owned (che-agent--run-create :session session))
          (kill-emacs-hook (list #'ignore))
          stopped)
     (cl-letf (((symbol-function 'che-session-storage) (lambda (_) 'fixture-store))
               ((symbol-function 'che-session-store-pending) (lambda (_) 0))
               ((symbol-function 'che-session-store-frozen-p) (lambda (_) nil))
               ((symbol-function 'che-ui--prepare-messages-with-tools) #'identity)
               ((symbol-function 'che-agent-start) (lambda (_config) owned))
               ((symbol-function 'accept-process-output)
                (lambda (&rest _) (error "wait fixture failed")))
               ((symbol-function 'che-agent-stop)
                (lambda (run reason &optional _id)
                  (push (cons run reason) stopped)
                  (setf (che-agent-run-state-done run) t))))
       (should-error (che-cli--run-agent session) :type 'error))
     (should (= 1 (length stopped)))
     (should (eq (caar stopped) owned))
     (should (equal kill-emacs-hook (list #'ignore))))))

(ert-deftest che-cli-shutdown-hook-settles-run-before-nonzero-exit ()
  (che-test-with-temp-dir
   (let* ((session (che-session-create "CLI shutdown" 'kimi-code))
          (owned (che-agent--run-create :session session))
          (kill-emacs-hook (list #'ignore))
          stopped exits)
     (cl-letf (((symbol-function 'che-session-storage) (lambda (_) 'fixture-store))
               ((symbol-function 'che-session-store-pending) (lambda (_) 0))
               ((symbol-function 'che-session-store-frozen-p) (lambda (_) nil))
               ((symbol-function 'che-ui--prepare-messages-with-tools) #'identity)
               ((symbol-function 'che-agent-start) (lambda (_config) owned))
               ((symbol-function 'accept-process-output)
                (lambda (&rest _)
                  (run-hooks 'kill-emacs-hook)
                  (error "shutdown fixture finished")))
               ((symbol-function 'che-agent-stop)
                (lambda (run _reason &optional _id)
                  (push run stopped)
                  (setf (che-agent-run-state-done run) t)))
               ((symbol-function 'kill-emacs)
                (lambda (code &rest _)
                  (should (equal stopped (list owned)))
                  (should (equal kill-emacs-hook (list #'ignore)))
                  (push code exits))))
       (should-error (che-cli--run-agent session)))
     (should (equal stopped (list owned)))
     (should (equal exits '(1)))
     (should (equal kill-emacs-hook (list #'ignore))))))


(ert-deftest che-cli-shutdown-never-exits-success-when-cleanup-fails ()
  (che-test-with-temp-dir
   (let* ((session (che-session-create "CLI cleanup failure" 'kimi-code))
          (owned (che-agent--run-create :session session))
          (kill-emacs-hook (list #'ignore))
          stops exits)
     (cl-letf (((symbol-function 'che-ui--prepare-messages-with-tools) #'identity)
               ((symbol-function 'che-agent-start) (lambda (_config) owned))
               ((symbol-function 'accept-process-output)
                (lambda (&rest _) (run-hooks 'kill-emacs-hook)))
               ((symbol-function 'che-agent-stop)
                (lambda (run _reason &optional _id)
                  (push run stops)
                  (error "cleanup fixture failed")))
               ((symbol-function 'kill-emacs)
                (lambda (code &rest _) (push code exits))))
       (should-error (che-cli--run-agent session)))
     (should (equal stops (list owned)))
     (should (equal exits '(1)))
     (should (che-agent-active-p owned))
     (should (equal kill-emacs-hook (list #'ignore))))))

(ert-deftest che-cli-tui-flags-and-auto-entry ()
  (let ((parsed-short (che-cli-parse '("-i" "--resume" "s1")))
        (parsed-long (che-cli-parse '("--tui" "initial" "prompt")))
        (parsed-empty (che-cli-parse '()))
        (parsed-json (che-cli-parse '("--output-format" "json"))))
    (should (plist-get parsed-short :tui))
    (should (equal (plist-get parsed-short :resume) "s1"))
    (should (plist-get parsed-long :tui))
    (should (equal (plist-get parsed-long :prompt) "initial prompt"))
    (let ((process-environment (cons "CHE_TTY_STDIN=1" process-environment)))
      (should (che-cli--tty-stdin-p))
      (should (che-cli--should-enter-tui-p parsed-empty))
      (should-not (che-cli--should-enter-tui-p parsed-json))
      (should-not (che-cli--should-enter-tui-p (che-cli-parse '("one-shot")))))
    (let ((process-environment (cons "CHE_TTY_STDIN=0" process-environment)))
      (should-not (che-cli--tty-stdin-p))
      (should-not (che-cli--should-enter-tui-p parsed-empty))
      (should (che-cli--should-enter-tui-p parsed-short)))))

(ert-deftest che-cli-and-tui-emit-session-id-and-resume ()
  (let* ((tmp-root (make-temp-file "che-tui-" t))
         (che-session-directory (expand-file-name "sessions/" tmp-root))
         (che-checkpoint-directory (expand-file-name "checkpoints/" tmp-root))
         (che-tui--color-override :never))
    (make-directory che-session-directory t)
    (make-directory che-checkpoint-directory t)
    (unwind-protect
        (let ((inputs '("/model deepseek/deepseek-chat"
                        "/rename tui-demo"
                        "first turn in tui"
                        "/quit"))
              session-id)
          (cl-letf (((symbol-function 'read-from-minibuffer)
                     (lambda (_prompt &rest _)
                       (if inputs
                           (pop inputs)
                         (signal 'end-of-file nil))))
                    ((symbol-function 'che-ui--prepare-messages-with-tools)
                     #'identity)
                    ((symbol-function 'che-agent-start)
                     (lambda (config)
                       (let* ((session (plist-get config :session))
                              (on-event (plist-get config :on-event))
                              (reply (format "reply-%d"
                                             (length (che-session-messages session))))
                              (message (make-che-message
                                        :id (che-session-new-message-id)
                                        :role :assistant
                                        :content reply
                                        :timestamp (current-time))))
                         (let ((handle (che-session-append-messages-async session (list message))))
                           (che-test-store-wait (lambda () (che-session-store-handle-done-p handle)))
                           (should (che-session-store-handle-published-p handle)))
                         (funcall on-event (list :type 'stream-reasoning :text "thinking..."))
                         (funcall on-event (list :type 'tool-event
                                                 :event (list :type 'tool-call :tool "read_file")))
                         (funcall on-event (list :type 'tool-event
                                                 :event (list :type 'tool-result
                                                              :tool "read_file"
                                                              :result-summary "ok")))
                         (funcall on-event (list :type 'stream-chunk :text reply))
                         (funcall on-event (list :type 'model-usage
                                                 :usage '(:input-tokens 10 :output-tokens 5)))
                         (funcall on-event (list :type 'agent-end
                                                 :status 'completed
                                                 :content reply))
                         session))))
            (let ((tui-out
                   (with-output-to-string
                     (should (eq 0 (che-cli-run (che-cli-parse '("--tui"))))))))
              (should (string-match-p "Switched model to: deepseek/deepseek-chat" tui-out))
              (should (string-match-p "Renamed session to: tui-demo" tui-out))
              (should (string-match-p "reply-1" tui-out))
              (should (string-match "Session ID: \\([0-9-]+\\) (resume: che --resume \\1)" tui-out))
              (setq session-id (match-string 1 tui-out)))
            (che-cli--close-stores)
            (let ((cli-out
                   (with-output-to-string
                     (should (eq 0 (che-cli-run
                                    (che-cli-parse (list "--resume" session-id
                                                         "second turn in cli"))))))))
              (should (string-match-p "reply-3" cli-out))
              (should (string-match-p (format "Session ID: %s" session-id) cli-out)))
            (che-cli--close-stores)
            (let ((resumed (che-cli--resolve-session
                            (che-cli-parse (list "--resume" "tui-demo" "check")))))
              (should (equal (che-session-id resumed) session-id))
              (should (equal (che-session-model-id resumed) 'deepseek))
              (should (equal (che-session-model-name resumed) "deepseek-chat"))
              (should (= 4 (length (che-session-messages resumed)))))))
      (che-cli--close-stores)
      (delete-directory tmp-root t))))

(ert-deftest che-tui-p0-p3-workflows-and-rendering ()
  "Verify P0-P3 TUI rendering, @file mentions, approval, plan, rewind, and goal workflows."
  (che-test-with-temp-dir
   (let* ((che-session-directory (expand-file-name "sessions/" temp-dir))
          (che-checkpoint-directory (expand-file-name "checkpoints/" temp-dir))
          (ws-dir (expand-file-name "workspace/" temp-dir))
          (che-tui--color-override :never))
     (make-directory che-session-directory t)
     (make-directory che-checkpoint-directory t)
     (make-directory ws-dir t)
     ;; P0.1: Streaming Markdown & code block extraction
     (che-tui-render-reset-turn-state)
     (let* ((md (che-tui-render-make-md-state))
            (part1 (che-tui-render-markdown-chunk md "# Title\n> Quote\n- item\n"))
            (part2 (che-tui-render-markdown-chunk md "```elisp\n(defun f () 1)\n```\n"))
            (part3 (che-tui-render-markdown-flush md))
            (plain (che-tui--strip-ansi (concat part1 part2 part3))))
       (should (string-match-p "Title" plain))
       (should (string-match-p "▎ Quote" plain))
       (should (string-match-p "• item" plain))
       (should (string-match-p "elisp \\[block #1" plain))
       (should (= (length che-tui--last-code-blocks) 1))
       (should (equal (plist-get (car che-tui--last-code-blocks) :lang) "elisp")))

     ;; P0.2: Inline diff, tool execution cards, and /expand
     (che-tui-render-clear-expandables)
     (let* ((start-card (che-tui--strip-ansi
                         (che-tui-render-tool-event
                          (list :type 'tool-call
                                :id "c1"
                                :tool "edit_file"
                                :arguments '((path . "a.txt")
                                             (old_string . "old")
                                             (new_string . "new"))))))
            (end-card (che-tui--strip-ansi
                       (che-tui-render-tool-event
                        (list :type 'tool-result
                              :id "c1"
                              :tool "edit_file"
                              :result-summary "Updated a.txt"))))
            (expanded (che-tui--strip-ansi
                       (with-output-to-string
                         (che-tui-render-expand "1")))))
       (should (string-match-p "⚙ edit_file" start-card))
       (should (string-match-p "- old" end-card))
       (should (string-match-p "\\+ new" end-card))
       (should (string-match-p "\\[#1\\]" end-card))
       (should (string-match-p "Updated a.txt" expanded)))

     ;; P0.3, P1, P2, P3 workflows on a session
     (let* ((default-directory ws-dir)
            (session (che-session-create "tui-p0-p3" 'deepseek "deepseek-chat"))
            (state (list :session session)))
       (che-session-set-working-directory session ws-dir)
       (che-tui-render-record-usage session '(:input-tokens 500 :output-tokens 120))
       (let ((footer (che-tui--strip-ansi
                      (che-tui-render-footer session "deepseek/deepseek-chat"))))
         (should (string-match-p "Mode:" footer))
         (should (string-match-p "Tok:500↑/120↓" footer)))

       ;; P1.1 & P1.2: /mode, /approve, /plan, and interactive approval card
       (with-output-to-string (che-tui--handle-command "/mode plan" state))
       (should (che-plan-mode-active-p session))
       (with-output-to-string (che-tui--handle-command "/plan cancel" state))
       (should-not (che-plan-mode-active-p session))
       (with-output-to-string (che-tui--handle-command "/approve dangerous" state))
       (should (eq (che-approval-effective-mode session) 'dangerous))
       (let ((che-tui-approval-input-function (lambda (_t _a _s) "s"))
             decision)
         (with-output-to-string
           (setq decision (che-tui-workflow-approval-decide
                           'run_command '((command . "ls")) session)))
         (should (eq decision 'allow-session)))

       ;; P1.3: /rewind checkpoint rollback
       (let ((sample (expand-file-name "sample.txt" ws-dir)))
         (with-temp-file sample (insert "l1\nl2\nl3\n"))
         (let ((cp (che-tui-workflow-with-save-bridge
                    (lambda ()
                      (che-checkpoint-create session :turn-id "t1" :reason 'user-turn)))))
           (che-checkpoint-capture-path cp sample)
           (with-temp-file sample (insert "l1\nl2-changed\nl3\n"))
           (che-checkpoint-complete-paths cp (list sample))
           (with-output-to-string
             (che-tui--handle-command (format "/rewind %s code" (che-checkpoint-id cp)) state))
           (with-temp-buffer
             (insert-file-contents sample)
             (should (equal (buffer-string) "l1\nl2\nl3\n"))))

         ;; P1.4: @file#L1-L2 mention slice attachment
         (let (expanded)
           (with-output-to-string
             (setq expanded (che-tui-input-expand-mentions session "Read @sample.txt#L1-L2")))
           (should (string-match-p "l1" expanded))
           (should (string-match-p "l2" expanded))
           (should-not (string-match-p "l3" expanded))))

       ;; P2 & P3: fuzzy command hints, /goal, and /export
       (let ((hint-out (che-tui--strip-ansi
                        (with-output-to-string
                          (che-tui--handle-command "/compac" state)))))
         (should (string-match-p "/compact" hint-out)))
       (let ((goal-out (che-tui--strip-ansi
                        (with-output-to-string
                          (che-tui--handle-command "/goal Ship TUI :: Tests green" state)
                          (che-tui--handle-command "/goal show" state)
                          (che-tui--handle-command "/goal cancel" state)))))
         (should (string-match-p "Created session Goal" goal-out))
         (should (string-match-p "Ship TUI" goal-out))
         (should (string-match-p "Goal cancelled" goal-out)))
       (che-cli--record-user session "Exported turn")
       (let ((export-path (expand-file-name "out.md" temp-dir)))
         (with-output-to-string
           (che-tui--handle-command (format "/export %s" export-path) state))
         (should (file-exists-p export-path))))
     (che-cli--close-stores))))

(ert-deftest che-tui-fullscreen-viewport-and-overlays ()
  "Full-screen viewport TUI composes 4-zone frames, scrolls history, and completes overlays."
  (che-test-with-temp-dir
   (let* ((che-session-directory (expand-file-name "sessions/" temp-dir))
          (ws-dir (expand-file-name "workspace-screen" temp-dir))
          (default-directory ws-dir)
          (sent-frames nil)
          (che-tui-term-raw-output-function (lambda (s) (push s sent-frames)))
          (che-tui-term--live-cols 96)
          (che-tui-term--live-rows 24)
          session
          state)
     (make-directory che-session-directory t)
     (make-directory ws-dir t)
     (with-temp-file (expand-file-name "hello.py" ws-dir)
       (insert "def greet():\n    return 42\n"))
     (setq session (che-session-create "viewport-unit" 'deepseek "deepseek-chat"))
     (che-session-set-working-directory session ws-dir)
     (setq state (list :session session :model-label-fn #'che-tui--model-label))
     (unwind-protect
         (progn
           (setq che-tui-screen--active t
                 che-tui-screen--active-state state)
           (che-tui-screen-clear-scrollback)
           (che-tui-screen-with-output-capture
            (che-tui--render-banner session)
            (dotimes (i 40)
              (princ (format "Scrollback row %02d with content inside virtual viewport.\n" (1+ i)))))
           (che-tui-screen-render t)
           (let ((frame che-tui-screen--prev-frame)
                 (che-tui--color-override :always))
             (should (string-suffix-p "\033[0m\n" (che-tui--red "error line\n")))
             (should (= (length frame) 24))
             (should (= (che-tui--visible-width (aref frame 0)) 96))
             (should (= (che-tui--visible-width (aref frame 1)) 96))
             (should (string-match-p "che" (aref frame 0)))
             (should (string-match-p "\\[ACT\\]" (aref frame 0)))
             (should (string-match-p "Bottom" (aref frame 0)))
             ;; Middle viewport rows are borderless so mouse drag-selection copies clean text
             (should-not (string-prefix-p "│" (che-tui--strip-ansi (aref frame 10))))
             (should-not (string-suffix-p "│" (che-tui--strip-ansi (aref frame 10))))
             (should (string-match-p "Prompt" (aref frame 21)))
             (should (string-match-p "Session:" (aref frame 23))))
           ;; Scroll up via DECSET 1007 wheel burst + SGR mouse wheel + PageUp and verify scroll-back lock
           (che-tui-screen-feed-raw-input "\033[A\033[A\033[A\033[<64;10;10M\033[5~")
           (che-tui-screen-drain-events-during-stream)
           (should (> che-tui-screen--scroll-offset 0))
           (should (string-match-p "Viewing history" (aref che-tui-screen--prev-frame 20)))
           (let ((off-before che-tui-screen--scroll-offset))
             (che-tui-screen-append-output "Extra line 1\nExtra line 2\n")
             (should (>= che-tui-screen--scroll-offset (+ off-before 2))))
           ;; Live window resize
           (che-tui-screen-feed-raw-input "\033[8;30;104t")
           (che-tui-screen-drain-events-during-stream)
           (should (= che-tui-term--live-rows 30))
           (should (= che-tui-term--live-cols 104))
           (should (= (length che-tui-screen--prev-frame) 30))
           ;; `/` slash overlay + Tab completion
           (setq che-tui-screen--key-queue nil)
           (che-tui-screen-feed-raw-input "/pla\t\r")
           (should (equal (string-trim (che-tui-screen-read-input nil t)) "/plan"))
           ;; `@file` mention overlay + Tab completion
           (setq che-tui-screen--key-queue nil)
           (che-tui-screen-feed-raw-input "Inspect @hel\tnow\r")
           (should (equal (che-tui-screen-read-input nil t) "Inspect @hello.py now"))
           ;; Bracketed paste
           (setq che-tui-screen--key-queue nil)
           (che-tui-screen-feed-raw-input "\033[200~line A\r\nline B\033[201~\r")
           (should (equal (che-tui-screen-read-input nil t) "line A\nline B"))
           ;; CLI flags `--fullscreen' and `--inline'
           (should (eq (plist-get (che-cli-parse '("--fullscreen")) :screen-mode) :fullscreen))
           (should (eq (plist-get (che-cli-parse '("--inline")) :screen-mode) :inline)))
       (setq che-tui-screen--active nil)
       (che-cli--close-stores)))))

(ert-deftest test-che-tui-utf8-resume-and-intervention-recovery ()
  "Verify multi-cycle UTF-8 session resume, intervention recovery, and startup error handling."
  (require 'che-tui)
  (let* ((tmp-root (make-temp-file "che-tui-utf8-" t))
         (che-session-directory (expand-file-name "sessions/" tmp-root))
         (che-checkpoint-directory (expand-file-name "checkpoints/" tmp-root))
         (noninteractive t)
         (orig-runtime-id che-run-intervention-runtime-instance-id))
    (make-directory che-session-directory t)
    (make-directory che-checkpoint-directory t)
    (unwind-protect
        (let* ((s1 (che-cli--resolve-session
                    (list :name "中文测试会话" :provider "deepseek-intl")))
               (sid (che-session-id s1)))
          (che-cli--record-user s1 "看看这个项目")
          (let ((h-open (che-run-intervention-open
                         s1 "run-utf8-1"
                         :phase 'preparing
                         :next-action 'dispatch-model)))
            (che-cli--await-input s1 h-open))
          (che-run-intervention-persist-response-async
           s1 "run-utf8-1" 1 "resp-utf8-1" "req-utf8-1"
           'deepseek-intl "deepseek-chat"
           (list :content "这是模型的中文回复 · 包含特殊符号"
                 :reasoning "思考中文问题"
                 :tool-calls (list (list :id "call_1"
                                         :name "emacs_project"
                                         :arguments "{}")))
           #'ignore)
          (che-cli--await-input s1)
          (che-cli--close-stores)
          ;; Cycle 2: resume after restart and record another Chinese message
          (setq che-run-intervention-runtime-instance-id "runtime-test-restart-2")
          (let ((s2 (che-cli--resolve-session (list :resume sid))))
            (should (equal (mapcar #'che-message-content (che-session-messages s2))
                           '("看看这个项目")))
            (should (null (che-session-metadata-get
                           s2 che-run-intervention-recovery-error-key)))
            (let ((active (che-run-intervention-active s2)))
              (should active)
              (should (eq (che-run-intervention-state active) 'paused)))
            (let ((stored-resp (che-run-intervention-response-result s2 "resp-utf8-1")))
              (should (equal (plist-get stored-resp :content)
                             "这是模型的中文回复 · 包含特殊符号")))
            (che-cli--record-user s2 "你好，看一下项目")
            (che-cli--close-stores))
          ;; Cycle 3: resume again and verify no double-encoding mojibake
          (setq che-run-intervention-runtime-instance-id "runtime-test-restart-3")
          (let ((s3 (che-cli--resolve-session (list :resume sid))))
            (should (equal (mapcar #'che-message-content (che-session-messages s3))
                           '("看看这个项目" "你好，看一下项目")))
            (should (null (che-session-metadata-get
                           s3 che-run-intervention-recovery-error-key)))
            ;; Verify synchronous `che-agent-start' errors are caught cleanly in TUI
            (cl-letf (((symbol-function 'che-agent-start)
                       (lambda (_cfg)
                         (signal 'che-run-intervention-invalid
                                 '("simulated startup error")))))
              (let ((out (with-output-to-string
                           (let ((ev (che-tui--run-agent-streaming s3)))
                             (should (eq (plist-get ev :status) 'error))))))
                (should (string-match-p "simulated startup error" out))))))
      (setq che-run-intervention-runtime-instance-id orig-runtime-id)
      (che-cli--close-stores)
      (delete-directory tmp-root t))))

(ert-deftest test-che-tui-double-ctrl-d-bottom-align-and-sticky-user-pin ()
  "Verify double Ctrl+D quit confirmation, bottom-aligned viewport, and sticky top-pinned user message."
  (che-test-with-temp-dir
   (let* ((che-session-directory (expand-file-name "sessions/" temp-dir))
          (che-checkpoint-directory (expand-file-name "checkpoints/" temp-dir))
          (ws-dir (file-name-as-directory (expand-file-name "workspace-ux" temp-dir)))
          (sent-frames nil)
          (che-tui-term-raw-output-function (lambda (s) (push s sent-frames)))
          (che-tui-term--live-cols 80)
          (che-tui-term--live-rows 16)
          session
          state)
     (make-directory che-session-directory t)
     (make-directory che-checkpoint-directory t)
     (make-directory ws-dir t)
     (setq ws-dir (file-truename ws-dir))
     (let ((default-directory ws-dir))
       (setq session (che-cli--resolve-session (list :name "ux-unit" :provider "deepseek-intl"))))
     ;; Verify session directories, work-target, and code capability are initialized
     (should (equal (file-truename (che-session-working-directory session)) ws-dir))
     (should (equal (file-truename (che-session-root-directory session)) ws-dir))
     (should (che-work-target-active session))
     (should (che-code-session-p session))
     (setq state (list :session session :model-label-fn #'che-tui--model-label))
     (unwind-protect
         (progn
           (setq che-tui-screen--active t
                 che-tui-screen--active-state state)
           (che-tui-screen-clear-scrollback)
           ;; 1. Bottom-aligned viewport: short content sits directly above Prompt box (row 12)
           (che-tui-screen-pin-user-message "  [You] 看看这个项目")
           (che-tui-screen-render t)
           (let ((frame che-tui-screen--prev-frame))
             ;; Viewport is rows 2..12 (11 rows); top rows are blank padding, bottom row has [You]
             (should (string-empty-p (string-trim (che-tui--strip-ansi (aref frame 2)))))
             (should (string-match-p "\\[You\\] 看看这个项目"
                                     (che-tui--strip-ansi (aref frame 12)))))
           ;; 2. As output streams in and pushes [You] past the top, [You] stays pinned at top of viewport (row 2)
           (dotimes (i 20)
             (che-tui-screen-append-output (format "  Streaming output line %02d\n" (1+ i))))
           (che-tui-screen-render t)
           (let ((frame che-tui-screen--prev-frame))
             (should (string-match-p "\\[You\\] 看看这个项目"
                                     (che-tui--strip-ansi (aref frame 2))))
             (should (string-match-p "Streaming output line 20"
                                     (che-tui--strip-ansi (aref frame 12)))))
           ;; 3. Double Ctrl+D to quit: first Ctrl+D warns, typing resets, two Ctrl+Ds return :eof
           (setq che-tui-screen--key-queue nil
                 che-tui-screen--ctrl-d-pending nil)
           (che-tui-screen-feed-raw-input "\004next\r")
           (let ((submitted (che-tui-screen-read-input nil t)))
             (should (equal submitted "next"))
             (should-not che-tui-screen--ctrl-d-pending)
             ;; Submitting new input unpins the previous sticky user message
             (should-not che-tui-screen--pinned-user-vstart))
           (setq che-tui-screen--key-queue nil
                 che-tui-screen--ctrl-d-pending nil)
           (che-tui-screen-feed-raw-input "\004\004")
           (should (eq (che-tui-screen-read-input nil t) :eof))
           ;; 4. Header row 2 right border closes with horizontal box-drawing lines (`─╯`)
           (let ((row1-plain (che-tui--strip-ansi (aref che-tui-screen--prev-frame 1))))
             (should (string-prefix-p "╰─ " row1-plain))
             (should (string-suffix-p "───╯" row1-plain)))
           ;; 5. User message formatting highlights [You] badge and background
           (let* ((che-tui--color-override :always)
                  (formatted (che-tui-format-user-message "评价一下这个项目质量")))
             (should (string-match-p "48;5;195" formatted))
             (should (string-match-p "\\[You\\]" (che-tui--strip-ansi formatted))))
           ;; 6. Stream delta flush emits held-back tail (< 1/8 of published length)
           (let ((acc (che-agent--stream-text-create))
                 (chunks nil))
             (should (che-agent--stream-add acc (make-string 1600 ?a)))
             (push (car (che-agent--stream-publish acc)) chunks)
             ;; Append 100 chars (< 1600/8 = 200), so `che-agent--stream-add' returns nil
             (should-not (che-agent--stream-add acc (make-string 100 ?b)))
             (cl-letf (((symbol-function 'che-agent--emit)
                        (lambda (_run type &rest plist)
                          (when (eq type 'stream-chunk)
                            (push (plist-get plist :text) chunks)))))
               (che-agent--flush-model-delta nil 'stream-chunk acc))
             (should (= (length (apply #'concat (nreverse chunks))) 1700)))
           ;; 7. `che-files-list' supports glob patterns like "*" and "*.py"
           (with-temp-file (expand-file-name "sample.py" ws-dir)
             (insert "print(1)\n"))
           (let* ((che-files-allowed-directories (list ws-dir))
                  (all-files (che-files-list ws-dir nil "*"))
                  (py-files (che-files-list ws-dir nil "*.py")))
             (should (consp all-files))
             (should (= (length py-files) 1))))
       (setq che-tui-screen--active nil)
       (che-cli--close-stores)))))

(provide 'test-che-cli)
;;; test-che-cli.el ends here
