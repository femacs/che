;;; test-model-selection.el --- Delayed model switching tests -*- lexical-binding: t; -*-

(require 'ert)
(require 'test-helper)
(require 'che-ui)
(require 'che-model-selection)

(defun che-test-model-target (provider)
  "Return PROVIDER's configured concrete target for tests."
  (che-model-selection-target provider))

(defun che-test-model-mutation (operation session arguments)
  "Await OPERATION's native ACK and return its confirmed fixture value."
  (let (value)
    (let ((handle (apply operation session
                         (append arguments (list (lambda (confirmed) (setq value confirmed)))))))
      (when handle
        (che-model-storage-test--settle handle))
      value)))

(defun che-test-model-prepare (session target &optional keep-pending)
  (che-test-model-mutation #'che-model-selection-prepare session (list target keep-pending)))

(defun che-test-model-request (session target source)
  (che-test-model-mutation #'che-model-selection-request session (list target source)))

(defun che-test-model-activate (session target &optional operation-id)
  (che-test-model-mutation #'che-model-selection-activate session (list target operation-id)))

(defun che-test-model-load (session)
  "Close only fixture writers before its independent transcript read."
  (che-test-close-owned-session-writers (list che-state-dir))
  (che-session-load (che-session-id session)))

(defun che-test-ui-model-request (target source)
  (che-model-storage-test--settle (che-ui--request-model-switch target source))
  (che-model-selection-pending che--current-session))

(ert-deftest che-model-selection-preparation-is-not-activation ()
  "Prompt selection survives reopening without changing active requests."
  (che-test-with-temp-dir
   (let* ((che-session-auto-save t)
          (session (che-session-create "model-state" 'kimi))
          (target (che-test-model-target 'deepseek)))
     (che-test-model-prepare session target)
     (should (eq 'kimi (che-session-model-id session)))
     (should (che-model-selection-dirty-p session))
     (let* ((reloaded (che-test-model-load session))
            (prepared (che-model-selection-prepared reloaded)))
       (should (eq 'deepseek (che-model-target-provider prepared)))
       (should (che-model-selection-dirty-p reloaded))))))

(ert-deftest che-model-selection-rejects-invalid-context-before-preparation ()
  "An unsupported configured window cannot become a pending model target."
  (let ((che-llm-providers nil)
        (che-llm-enabled-providers nil)
        (che-model-capabilities--registry nil)
        (che-model-discovery--cache (make-hash-table :test 'eq))
        (che-model-discovery--loaded t)
        (che-model-discovery-cache-file nil))
    (che-llm-register-provider
     'small-context :protocol 'openai :model "small-model"
     :models '("small-model") :context-window 1048576
     :model-capabilities
     '(("small-model" . (:context-window 262144))))
    (should-error
     (che-model-selection-target 'small-context "small-model")
     :type 'user-error)))

(ert-deftest che-model-selection-pending-operation-is-consumed-once ()
  "A matching request boundary consumes one pending switch exactly once."
  (che-test-with-temp-dir
   (let* ((session (che-session-create "model-state" 'kimi))
          (target (che-test-model-target 'deepseek))
          (pending (che-test-model-request session target 'command)))
     (should (alist-get 'id pending))
     (should (che-model-selection-pending session))
     (should (equal pending (che-test-model-activate session target)))
     (should-not (che-model-selection-pending session))
     (should-not (che-model-selection-dirty-p session))
     (should-not (che-test-model-activate session target)))))

(ert-deftest che-model-selection-late-event-cannot-consume-newer-request ()
  "A late event cannot consume a newer request for the same target."
  (che-test-with-temp-dir
   (let* ((session (che-session-create "model-state" 'kimi))
          (target (che-test-model-target 'deepseek))
          (older (che-test-model-request session target 'command))
          (newer (che-test-model-request session target 'command)))
     (should-not
      (che-test-model-activate session target (alist-get 'id older)))
     (should (equal newer (che-model-selection-pending session)))
     (should (equal newer
                    (che-test-model-activate
                     session target (alist-get 'id newer))))
     (should-not (che-model-selection-pending session)))))

(ert-deftest che-model-selection-pending-switch-survives-session-reopen ()
  "Prepared and pending switch identity survive a persisted session reopen."
  (che-test-with-temp-dir
   (let* ((che-session-auto-save t)
          (session (che-session-create "pending-model-state" 'kimi))
          (target (che-test-model-target 'deepseek))
          (pending (che-test-model-request session target 'command))
          (reloaded (che-test-model-load session))
          (reloaded-pending (che-model-selection-pending reloaded)))
     (should (equal (alist-get 'id pending)
                    (alist-get 'id reloaded-pending)))
     (should (che-model-selection-target-equal-p
              target (che-model-selection-prepared reloaded)))
     (should (che-model-selection-target-equal-p
              target (che-model-selection-pending-target reloaded))))))

(ert-deftest che-ui-ambiguous-model-name-does-not-change-selection ()
  "A bare model shared by providers is refused without changing state."
  (che-test-with-temp-dir
   (let* ((session (che-session-create "ambiguous-model" 'kimi))
          (before (copy-tree (che-session-metadata session)))
          (shared-a (make-che-model-target :provider 'kimi :model "shared"))
          (shared-b (make-che-model-target
                     :provider 'deepseek :model "shared")))
     (with-temp-buffer
       (setq-local che--current-session session)
       (cl-letf (((symbol-function 'che-ui--model-target-candidates)
                  (lambda ()
                    (list (cons "kimi/shared" shared-a)
                          (cons "deepseek/shared" shared-b)))))
         (should-error (che-ui--resolve-model-target "shared")
                       :type 'user-error)))
     (should (equal before (che-session-metadata session)))
     (should-not (che-model-selection-pending session)))))

(ert-deftest che-ui-unknown-model-name-does-not-change-selection ()
  "An unknown target fails before it can dirty persisted session state."
  (che-test-with-temp-dir
   (let* ((session (che-session-create "unknown-model" 'kimi))
          (before (copy-tree (che-session-metadata session))))
     (with-temp-buffer
       (setq-local che--current-session session)
       (should-error (che-ui--resolve-model-target "missing-model")
                     :type 'user-error))
     (should (equal before (che-session-metadata session)))
     (should-not (che-model-selection-pending session)))))

(ert-deftest che-agent-model-switch-applies-at-next-turn-boundary ()
  "Scheduling does not mutate a run until the boundary function executes."
  (let* ((old (che-test-model-target 'kimi))
         (new (che-test-model-target 'deepseek))
         events
         (run (che-agent--run-create
               :provider (che-model-target-provider old)
               :model (che-model-target-model old)
               :request-options (list :model (che-model-target-model old))
               :on-event (lambda (event) (push event events)))))
    (che-agent-schedule-model-switch
     run (che-model-target-provider new) (che-model-target-model new)
     "switch-1" 'command '(:max-tokens 4242))
    (should (eq (che-model-target-provider old)
                (che-agent-run-state-provider run)))
    (che-agent--apply-pending-model-switch run)
    (should (eq (che-model-target-provider new)
                (che-agent-run-state-provider run)))
    (should (equal (che-model-target-model new)
                   (plist-get (che-agent-run-state-request-options run)
                              :model)))
    (should (= 4242
               (plist-get (che-agent-run-state-request-options run)
                          :max-tokens)))
    (should (eq 'model-switched (plist-get (car events) :type)))
    (should-not (che-agent--apply-pending-model-switch run))))

(ert-deftest che-ui-prompt-selection-cancels-the-superseded-run-switch ()
  "A newer prompt choice clears the matching session and Agent operation."
  (che-test-with-temp-dir
   (let* ((session (che-session-create "model-state" 'kimi))
          (old-target (che-test-model-target 'deepseek))
          (new-target (che-test-model-target 'kimi-code))
          (pending (che-model-selection-request session old-target 'command))
          (run (che-agent--run-create
                :provider 'kimi
                :model (che-model-target-model
                        (che-model-selection-active session)))))
     (che-agent-schedule-model-switch
      run (che-model-target-provider old-target)
      (che-model-target-model old-target) (alist-get 'id pending) 'command
      (list :model (che-model-target-model old-target)))
     (with-temp-buffer
       (setq-local che--current-session session)
       (setq-local che-ui--active-agent-run run)
       (che-ui-setup-buffer session)
       (che-test-silently
        (che-set-model (che-model-target-provider new-target)
                        (che-model-target-model new-target))))
     (should-not (che-model-selection-pending session))
     (should-not (che-agent-run-state-pending-model-switch run))
     (should (che-model-selection-target-equal-p
              new-target (che-model-selection-prepared session))))))

(ert-deftest che-ui-queued-run-keeps-its-target-then-schedules-later-command ()
  "A command newer than a queued message waits for that run's continuation."
  (che-test-with-temp-dir
   (let* ((session (che-session-create "model-state" 'kimi))
          (queued-target (che-model-selection-active session))
          (command-target (che-test-model-target 'deepseek))
          (pending (che-model-selection-request
                    session command-target 'command))
          (run (che-agent--run-create
                :provider (che-model-target-provider queued-target)
                :model (che-model-target-model queued-target)
                :request-options
                (list :model (che-model-target-model queued-target)))))
     (with-temp-buffer
       (setq-local che--current-session session)
       (che-ui--schedule-session-model-switch run))
     (should (che-model-selection-target-equal-p
              queued-target
              (make-che-model-target
               :provider (che-agent-run-state-provider run)
               :model (che-agent-run-state-model run))))
     (should (equal (alist-get 'id pending)
                    (plist-get
                     (che-agent-run-state-pending-model-switch run)
                     :operation-id)))
     (che-agent--apply-pending-model-switch run)
     (should (che-model-selection-target-equal-p
              command-target
              (make-che-model-target
               :provider (che-agent-run-state-provider run)
               :model (che-agent-run-state-model run)))))))

(ert-deftest che-ui-model-prompt-marks-prepared-target-dirty ()
  "Prompt selection shows its not-yet-active state without relabeling session."
  (che-test-with-temp-dir
   (let ((session (che-session-create "dirty-model" 'kimi)))
     (with-temp-buffer
       (setq-local che--current-session session)
       (che-ui-setup-buffer session)
       (che-set-model 'deepseek)
       (should (eq 'kimi (che-session-model-id session)))
       (should (string-match-p
                "(\\*)" (substring-no-properties
                           (che-ui--prompt-model-segment))))))))

(ert-deftest che-ui-send-modes-capture-the-prepared-target-at-submission ()
  "Idle, Incorporate and interrupt dispatch capture one prepared target."
  (che-test-with-temp-dir
   (let* ((session (che-session-create "model-state" 'kimi))
          (target (che-test-model-target 'deepseek))
          (run (che-agent--run-create
                :provider 'kimi
                :model (che-model-target-model
                        (che-model-selection-active session))))
          captured)
     (che-test-model-prepare session target)
     (with-temp-buffer
       (setq-local che--current-session session)
       (cl-letf (((symbol-function 'che-ui--send-user-message)
                  (lambda (&rest _)
                    (push (cons 'idle che-ui--submitted-model-target)
                          captured)))
                 ((symbol-function 'che-ui--incorporate-active-agent)
                  (lambda (&rest _)
                    (push (cons 'incorporate che-ui--submitted-model-target)
                          captured)))
                 ((symbol-function 'che-ui--interrupt-with)
                  (lambda (&rest _)
                    (push (cons 'interrupt che-ui--submitted-model-target)
                          captured))))
         (setq-local che-ui--active-agent-run nil)
         (che-ui--send-in-mode "idle" 'queue)
         (setq-local che-ui--active-agent-run run)
         (che-ui--send-in-mode "incorporate" 'incorporate)
         (che-ui--send-in-mode "interrupt" 'interrupt)))
     (should (= 3 (length captured)))
     (dolist (entry captured)
       (should (che-model-selection-target-equal-p target (cdr entry)))))))

(ert-deftest che-ui-model-command-becomes-one-display-only-record ()
  "Applying a command replaces transient state with durable UI-only history."
  (che-test-with-temp-dir
   (let* ((session (che-session-create "model-state" 'kimi))
          (target (che-test-model-target 'deepseek)))
     (with-temp-buffer
       (setq-local che--current-session session)
       (che-ui-setup-buffer session)
       (let* ((pending (che-ui--request-model-switch target 'command))
              (operation-id (alist-get 'id pending)))
         (che-ui--render-live-region)
         (goto-char (point-min))
         (should (text-property-search-forward
                  'che-ui-transient-model-switch operation-id t))
         (che-ui--activate-model-target target operation-id)
         (che-ui--redraw-conversation)
         (goto-char (point-min))
         (should-not (text-property-search-forward
                      'che-ui-transient-model-switch operation-id t))
         (let ((records
                (seq-filter
                 (lambda (message)
                   (eq 'command-reply (che-transcript-category message)))
                 (che-session-messages session))))
           (should (= 1 (length records)))
           (should (equal operation-id
                          (plist-get (che-message-metadata (car records))
                                     :model-switch-id)))))))))

(ert-deftest che-ui-idle-model-command-applies-on-next-real-send ()
  "An idle command waits without a request, then the next send consumes it."
  (che-test-with-temp-dir
   (let ((session (che-session-create "idle-model-command" 'kimi))
         (response-count 0))
     (with-temp-buffer
       (setq-local che--current-session session)
       (che-ui-setup-buffer session)
       (cl-letf (((symbol-function 'che-ui--checkpoint-user-message) #'ignore)
                 ((symbol-function 'che-ui--get-response)
                  (lambda () (setq response-count (1+ response-count)))))
         (che-ui--command-model "deepseek")
         (should (= response-count 0))
         (should (eq 'kimi (che-session-model-id session)))
         (should (eq 'deepseek
                     (che-model-target-provider
                      (che-model-selection-prepared session))))
         (should (che-model-selection-pending session))
         (should (che-model-selection-dirty-p session))
         (che-ui--send-user-message "continue")
         (should (= response-count 1))
         (should (eq 'deepseek (che-session-model-id session)))
         (should-not (che-model-selection-pending session))
         (should-not (che-model-selection-dirty-p session))
         (let ((records
                (seq-filter
                 (lambda (message)
                   (eq 'command-reply (che-transcript-category message)))
                 (che-session-messages session))))
           (should (= 1 (length records)))))))))

(ert-deftest che-ui-model-command-stays-after-live-output-before-work-shelf ()
  "The transient command floats below live prose and above an open shelf."
  (che-test-with-temp-dir
   (let* ((session (che-session-create "model-row-position" 'kimi))
          (target (che-test-model-target 'deepseek)))
     (che-session-metadata-set session 'code-enabled t)
     (che-test-plan-mutate #'che-work-plan-create
      session "Model placement"
      '(((id . "placement") (title . "Keep the model row above tools"))))
     (with-temp-buffer
       (setq-local che--current-session session)
       (che-ui-setup-buffer session)
       (setq-local che-ui--live-response-content "partial output")
       (let* ((pending (che-test-ui-model-request target 'command))
              (operation-id (alist-get 'id pending)))
         (che-ui--render-live-region)
         (che-ui-toggle-work-shelf)
         (dolist (content '("partial output" "partial output continued"))
           (setq-local che-ui--live-response-content content)
           (che-ui--render-live-region)
           (goto-char (point-min))
           (search-forward content)
           (let ((output-end (point)))
             (goto-char (point-min))
             (let ((match (text-property-search-forward
                           'che-ui-transient-model-switch operation-id t)))
               (should match)
               (should (< output-end (prop-match-beginning match)))
               (should (<= (prop-match-end match)
                           (marker-position che-ui--messages-end)))
               (should (<= (marker-position che-ui--messages-end)
                           (marker-position che-ui--work-shelf-start)))
               (should (< (marker-position che-ui--work-shelf-start)
                          (marker-position che-ui--work-shelf-end)))
               (should (<= (marker-position che-ui--work-shelf-end)
                           (marker-position che-ui--input-overlay)))
               (should (string-match-p
                        "TODO 0/1"
                        (buffer-substring-no-properties
                         che-ui--work-shelf-start
                         che-ui--work-shelf-end)))))))))))

(ert-deftest che-ui-model-command-pends-without-interrupting-active-run ()
  "The command schedules the next continuation and leaves this request alone."
  (che-test-with-temp-dir
   (let* ((session (che-session-create "pending-model" 'kimi))
          (old (che-test-model-target 'kimi))
          (run (che-agent--run-create
                :provider (che-model-target-provider old)
                :model (che-model-target-model old))))
     (with-temp-buffer
       (setq-local che--current-session session)
       (setq-local che-ui--active-agent-run run)
       (che-ui-setup-buffer session)
       (che-ui--command-model "deepseek")
       (should (eq 'kimi (che-agent-run-state-provider run)))
       (should (che-agent-run-state-pending-model-switch run))
       (should (che-model-selection-pending session))
       (should (string-match-p
                "Pending model switch: deepseek/"
                (buffer-substring-no-properties (point-min) (point-max))))))))

(ert-deftest che-ui-queued-send-captures-model-at-submission ()
  "A later prompt choice cannot retarget a message already queued."
  (che-test-with-temp-dir
   (let* ((session (che-session-create "queued-model" 'kimi))
          (run (che-agent--run-create :provider 'kimi :model "old")))
     (with-temp-buffer
       (setq-local che--current-session session)
       (setq-local che-ui--active-agent-run run)
       (setq-local che-ui--queued-sends nil)
       (che-model-selection-prepare session (che-test-model-target 'deepseek))
       (che-ui--send-in-mode "first" 'queue)
       (che-model-selection-prepare session (che-test-model-target 'kimi))
       (let ((captured (che-ui--draft-model-target
                        (car che-ui--queued-sends))))
         (should (eq 'deepseek (che-model-target-provider captured))))))))

(ert-deftest che-ui-model-argument-hints-and-completion-share-targets ()
  "Hints are passive while TAB completion exposes the same target names."
  (che-test-with-temp-dir
   (let ((session (che-session-create "model-hint" 'kimi)))
     (with-temp-buffer
       (setq-local che--current-session session)
       (che-ui-setup-buffer session)
       (goto-char (point-max))
       (insert "/model deep")
       (cl-letf (((symbol-function 'che-ui--model-target-candidates)
                  (lambda ()
                    (list (cons "deepseek/deepseek-flash"
                                (che-test-model-target 'deepseek))))))
         (let* ((hint (che-ui--model-argument-hint-model))
                (capf (che-ui--model-argument-completion-at-point))
                (names (mapcar #'che-input-hint-candidate-completion
                               (che-input-hint-visible-candidates hint))))
           (should hint)
           (should capf)
           (should (equal '("deepseek/deepseek-flash") names))))))))

(provide 'test-model-selection)
;;; test-model-selection.el ends here

(ert-deftest che-model-selection-persists-only-state-with-existing-history ()
  "Prepare, command and activation append state without re-encoding messages."
  (che-test-with-temp-dir
   (let* ((che-session-auto-save t)
          (session (che-session-create "bounded-model-state" 'kimi))
          (message (make-che-message :id "stable-message" :role :assistant
                                     :content "stable history"
                                     :raw-response "retained user history"
                                     :timestamp (current-time)))
          (target (che-test-model-target 'deepseek))
          (file (che-session-history-file session))
          before pending)
     (che-session-add-message session message)
     (setq before (with-temp-buffer
                    (insert-file-contents-literally file) (buffer-string)))
     (cl-letf (((symbol-function 'che-message--serialize)
                (lambda (&rest _) (error "Historical message was re-encoded"))))
       (che-model-selection-prepare session target)
       (setq pending (che-model-selection-request session target 'command))
       (should (equal pending (che-model-selection-activate session target))))
     (let ((after (with-temp-buffer
                    (insert-file-contents-literally file) (buffer-string)))
           (loaded (che-session-load (che-session-id session))))
       (should (string-prefix-p before after))
       (should (> (length after) (length before)))
       (should (= 1 (length (che-session-messages loaded))))
       (should (equal "stable-message"
                      (che-message-id (car (che-session-messages loaded)))))
       (should (equal "retained user history"
                      (che-message-raw-response (car (che-session-messages loaded)))))
       (should (che-model-selection-target-equal-p
                target (che-model-selection-active loaded)))
       (should (che-model-selection-target-equal-p
                target (che-model-selection-prepared loaded)))
       (should-not (che-model-selection-pending loaded))))))

(ert-deftest che-model-selection-initial-state-save-keeps-unsaved-history ()
  "A missing journal still uses the session writer's complete initial save."
  (che-test-with-temp-dir
   (let* ((che-session-auto-save nil)
          (session (che-session-create "initial-model-state" 'kimi))
          (target (che-test-model-target 'deepseek)))
     (che-session-add-message
      session (make-che-message :id "initial-message" :role :user
                                :content "before first save" :timestamp (current-time)))
     (let ((che-session-auto-save t))
       (che-test-model-prepare session target))
     (let ((loaded (che-test-model-load session)))
       (should (= 1 (length (che-session-messages loaded))))
       (should (equal "initial-message"
                      (che-message-id (car (che-session-messages loaded)))))
       (should (che-model-selection-target-equal-p
                target (che-model-selection-prepared loaded)))))))
