;;; test-che-work-plan-ui.el --- Input work-shelf UI tests -*- lexical-binding: t -*-

(require 'ert)
(require 'cl-lib)
(require 'test-helper)
(require 'che-ui)
(require 'che-work-plan)
(require 'che-goal)
(require 'che-plan-mode)
(require 'che-changed-files)

(defun che-work-plan-ui-test--session ()
  "Return one code-capable UI test session."
  (let ((session (che-session-create "Plan UI" 'kimi)))
    (che-session-metadata-set session 'code-enabled t)
    session))

(defun che-work-plan-ui-test--region ()
  "Return the visible input work-shelf region."
  (buffer-substring-no-properties
   che-ui--work-shelf-start che-ui--work-shelf-end))

(defun che-work-plan-ui-test--prompt-start ()
  "Return the first position in the visible input prompt."
  (car (che-ui--input-prompt-bounds)))

(ert-deftest che-work-shelf-defaults-closed-and-expands-without-key-focus ()
  "The two-level shelf is closed by default and owns no keyboard keys."
  (che-test-with-temp-dir
   (let ((session (che-work-plan-ui-test--session)))
     (che-work-plan-create
      session "完善聊天计划"
      '(((id . "inspect") (title . "分析现状"))
        ((id . "implement") (title . "实现功能")
         (dependencies . ["inspect"]))))
     (with-temp-buffer
       (setq-local che--current-session session)
       (che-ui-setup-buffer session)
       (should (string-empty-p (che-work-plan-ui-test--region)))
       (let* ((prompt-start (che-work-plan-ui-test--prompt-start))
              (map (get-text-property prompt-start 'keymap)))
         (should (equal "▸" (buffer-substring-no-properties
                             prompt-start (1+ prompt-start))))
         (should (eq (lookup-key map [mouse-1])
                     'che-ui-toggle-work-shelf))
         (should-not (lookup-key map (kbd "TAB")))
         (should-not (lookup-key map (kbd "RET")))
         (should-not (lookup-key map (kbd "<left>")))
         (should-not (lookup-key map "x")))
       (goto-char (point-max))
       (insert "draft 输入")
       (let ((input-offset (- (point)
                              (marker-position che-ui--input-overlay))))
         (che-ui-toggle-work-shelf)
         (should (= input-offset
                    (- (point)
                       (marker-position che-ui--input-overlay)))))
       (should (equal "▸ TODO 0/2 · 分析现状\n"
                      (che-work-plan-ui-test--region)))
       (goto-char che-ui--work-shelf-start)
       (let ((map (get-text-property (point) 'keymap)))
         (should (eq 'todo (get-text-property
                            (point) 'che-work-shelf-section)))
         (should (eq (lookup-key map [mouse-1])
                     'che-ui-toggle-work-shelf-section))
         (should-not (lookup-key map (kbd "TAB")))
         (should-not (lookup-key map (kbd "RET")))
         (should-not (lookup-key map (kbd "<down>")))
         (should-not (lookup-key map "x")))
       (goto-char (point-max))
       (let ((input-offset (- (point)
                              (marker-position che-ui--input-overlay))))
         (che-ui-toggle-work-shelf-section nil 'todo)
         (should (= input-offset
                    (- (point)
                       (marker-position che-ui--input-overlay)))))
       (let ((visible (che-work-plan-ui-test--region)))
         (should (string-match-p "▾ TODO 0/2" visible))
         (should (string-match-p (regexp-quote "[ ] 分析现状") visible))
         (should (string-match-p (regexp-quote "[ ] 实现功能") visible)))
       (che-ui-toggle-work-shelf)
       (should (string-empty-p (che-work-plan-ui-test--region)))
       (che-ui-toggle-work-shelf)
       (should (string-match-p "▾ TODO 0/2"
                               (che-work-plan-ui-test--region)))
       (che-ui-setup-buffer session)
       (should-not che-ui--work-shelf-open)
       (should (string-empty-p (che-work-plan-ui-test--region)))))))

(ert-deftest che-work-shelf-event-adds-section-without-transcript-redraw ()
  "A provider event refreshes only the open shelf of its bound session."
  (che-test-with-temp-dir
   (let ((session (che-work-plan-ui-test--session)))
     (with-temp-buffer
       (setq-local che--current-session session)
       (che-ui-setup-buffer session)
       (che-ui-toggle-work-shelf)
       (should (string-empty-p (che-work-plan-ui-test--region)))
       (let ((conversation-start (marker-position che-ui--conversation-start))
             (messages-end (marker-position che-ui--messages-end)))
         (che-work-plan-create
          session "Event"
          '(((id . "event") (title . "Event item"))))
         (should (equal "▸ TODO 0/1 · Event item\n"
                        (che-work-plan-ui-test--region)))
         (should (= conversation-start
                    (marker-position che-ui--conversation-start)))
         (should (= messages-end (marker-position che-ui--messages-end))))))))

(ert-deftest che-work-shelf-event-refreshes-only-affected-provider ()
  "A Goal event does not redraw sibling shelf sections."
  (che-test-with-temp-dir
   (let ((session (che-work-plan-ui-test--session)))
     (che-work-plan-create
      session "Work" '(((id . "work") (title . "Do work"))))
     (che-goal-test--mutate session #'che-goal-create "Goal" '(((id . "goal") (title . "Goal evidence")))
      "Goal evidence is known")
     (with-temp-buffer
       (setq-local che--current-session session)
       (che-ui-setup-buffer session)
       (che-ui-toggle-work-shelf)
       (let ((inserted nil)
             (original (symbol-function 'che-ui--insert-work-shelf-section)))
         (cl-letf (((symbol-function 'che-ui--insert-work-shelf-section)
                    (lambda (section)
                      (push (che-work-shelf-section-id section) inserted)
                      (funcall original section))))
           (che-event-emit
            'goal-progressed :session-id (che-session-id session)
            :source 'test :payload nil))
         (should (equal '(goal) inserted)))))))

(ert-deftest che-work-shelf-provider-order-and-independent-details ()
  "TODO, files, Goal and Plan appear in canonical independent sections."
  (che-test-with-temp-dir
   (let ((session (che-work-plan-ui-test--session)))
     (che-work-plan-create
      session "Work" '(((id . "work") (title . "Do work"))))
     (che-changed-files-record-success
      session "evidence-1"
      (list (list :path "lisp/work.el"
                  :canonical-path
                  (expand-file-name "lisp/work.el" default-directory)
                  :operation 'added :turn-id "turn-1"))
      '("lisp/work.el"))
     (che-goal-test--mutate session #'che-goal-create "完成跨轮目标"
      '(((id . "state") (title . "状态可恢复"))
        ((id . "tests") (title . "测试全部通过")))
      "全部必要条件都有可解析证据")
     (che-plan-mode-enter session)
     (with-temp-buffer
       (setq-local che--current-session session)
       (che-ui-setup-buffer session)
       (che-ui-toggle-work-shelf)
       (let* ((visible (che-work-plan-ui-test--region))
              (todo (string-match "TODO" visible))
              (files (string-match "Changed files" visible))
              (goal (string-match "Goal" visible))
              (plan (string-match (regexp-quote "Plan [researching]")
                                  visible)))
         (should (< todo files))
         (should (< files goal))
         (should (< goal plan)))
       (che-ui-toggle-work-shelf-section nil 'changed-files)
       (che-ui-toggle-work-shelf-section nil 'goal)
       (let ((visible (che-work-plan-ui-test--region)))
         (should (string-match-p (regexp-quote "[+] lisp/work.el") visible))
         (should (string-match-p
                  "Stop: 全部必要条件都有可解析证据" visible))
         (should (string-match-p (regexp-quote "[ ] 状态可恢复")
                                 visible)))))))

(ert-deftest che-goal-slash-command-creates-and-controls-user-lifecycle ()
  "Slash controls own pause, resume and clear without exposing Agent tools."
  (che-test-with-temp-dir
   (let ((session (che-work-plan-ui-test--session)))
     (with-temp-buffer
       (setq-local che--current-session session)
       (che-ui-setup-buffer session)
       (che-goal-test--wait (che-ui--command-goal "完成 Goal :: 验证测试通过"))
       (should (eq 'active (che-goal-status (che-goal-current session))))
       (che-goal-test--wait (che-ui--command-goal "pause"))
       (should (eq 'paused (che-goal-status (che-goal-current session))))
       (che-goal-test--wait (che-ui--command-goal "resume"))
       (should (eq 'active (che-goal-status (che-goal-current session))))
       (che-goal-test--wait (che-ui--command-goal "clear"))
       (should-not (che-goal-current session))
       (should (= 1 (length (che-goal-list session))))))))

(ert-deftest che-plan-mode-ui-and-slash-command-require-user-approval ()
  "Plan Mode stays visibly read-only until the user approves a ready plan."
  (che-test-with-temp-dir
   (let ((session (che-work-plan-ui-test--session)))
     (with-temp-buffer
       (setq-local che--current-session session)
       (che-ui-setup-buffer session)
       (let ((handle (che-ui--command-plan "on")))
         (che-test-store-wait (lambda () (che-session-store-handle-done-p handle)))
         (should (che-session-store-handle-committed-p handle))
         (should-not (che-session-store-handle-reason handle)))
       (che-ui-toggle-work-shelf)
       (should (string-match-p (regexp-quote
                                "Plan [researching] · revision 1")
                               (che-work-plan-ui-test--region)))
       (let ((plan
              (che-test-plan-mutate #'che-work-plan-create
               session "Approved plan"
               '(((id . "step") (title . "Step")
                  (acceptance . "Evidence is recorded"))))))
         (che-test-mode-mutate #'che-plan-mode-submit session (che-work-plan-id plan) 1))
       (should (string-match-p (regexp-quote "Plan [ready]")
                               (che-work-plan-ui-test--region)))
       (let ((handle (che-ui--command-plan "approve")))
         (che-test-store-wait (lambda () (che-session-store-handle-done-p handle)))
         (should (che-session-store-handle-committed-p handle))
         (should-not (che-session-store-handle-reason handle)))
       (should-not (che-plan-mode-active-p session))
       (should-not (string-match-p "Plan \\[[^]]+\\]"
                                   (che-work-plan-ui-test--region)))))))

(ert-deftest che-ui-terminal-run-respects-per-run-goal-exclusion ()
  "Terminal attention writes use the run policy without changing Goal lifecycle."
  (che-test-with-temp-dir
   (let ((che-session-auto-save nil))
     (dolist (case '((stopped nil) (stopped (programming_goal_progress))
                    (error nil) (error (programming_goal_progress))))
       (let ((status (car case)) (disabled (cadr case)))
       (let* ((session (che-work-plan-ui-test--session))
              (goal (che-goal-test--mutate session #'che-goal-create "Observe only"
                     '(((id . "done") (title . "Evidence is known")))
                     "Evidence is known"))
              (before (che-goal-revision goal))
              (prepared (che-agent-profile-restrict-config
                         (list :session session :disabled-tools disabled)))
              (run (che-agent--run-create
                    :session session
                    :execution-session (plist-get prepared :execution-session)))
              (handler (che-ui--make-agent-event-handler
                        session nil nil "scope-request" 'kimi-code "k3-256k")))
         (cl-letf (((symbol-function 'che-ui--finalize-response) #'ignore))
           (funcall handler (list :type 'agent-end :run run :status status :turn 1 :step 0
                                  :reason 'budget :content "scoped result")))
         (unless disabled
           (che-test-store-wait
            (lambda () (> (che-goal-revision (che-goal-current session)) before))))
         (let ((current (che-goal-current session)))
           (should (eq 'active (che-goal-status current)))
           (if disabled
               (progn (should (= before (che-goal-revision current)))
                      (should-not (che-goal--get (che-goal-metadata current)
                                                'needsAttention)))
             (should (= (1+ before) (che-goal-revision current)))
             (should (che-goal--get (che-goal-metadata current)
                                   'needsAttention))))))))))

(ert-deftest che-goal-successful-stream-retry-continues-the-same-run ()
  "Recovery reaches normal Goal continuation without a new Task or user input."
  (che-test-with-temp-dir
   (let* ((che-session-auto-save nil)
          (session (che-work-plan-ui-test--session))
          (goal (che-goal-test--mutate session #'che-goal-create "Continue after recovery"
                 '(((id . "done") (title . "Evidence is known")))
                 "Required evidence is known"))
          callbacks scheduled run)
     (cl-letf (((symbol-function 'che-model-request-events)
                (lambda (_provider _messages callback _options)
                  (push callback callbacks) 'model-handle))
               ((symbol-function 'run-at-time)
                (lambda (_delay _repeat function &rest arguments)
                  (setq scheduled (lambda () (apply function arguments)))
                  'retry-timer)))
       (setq run (che-agent-start
                  (list :provider 'kimi-code :transport 'stream
                        :messages (list (make-che-message :role :user :content "Work"))
                        :followup-fn (che-ui--goal-followup-function session))))
       (funcall (car callbacks)
                (che-model-event-create
                 :type 'error :payload '(:class idle-timeout :message "idle")))
       (should (functionp scheduled))
       (funcall scheduled)
       (funcall (car callbacks)
                (che-model-event-create
                 :type 'completed :payload '(:result (:content "Recovered step"))))
       (should (= 3 (length callbacks)))
       (should-not (che-agent-run-state-done run))
       (should (equal (che-goal-id goal) (che-goal-id (che-goal-current session))))
       (should-not (che-goal--get (che-goal-metadata (che-goal-current session))
                                 'needsAttention))
       (che-agent-cancel run)))))

(ert-deftest che-goal-automatic-continuation-is-bounded-and-auditable ()
  "Goal continuation stops at its own budget and leaves needs-attention state."
  (che-test-with-temp-dir
   (let* ((session (che-work-plan-ui-test--session))
          (che-goal-max-continuations-per-run 1))
     (che-goal-test--mutate session #'che-goal-create "Continue Goal"
      '(((id . "done") (title . "Evidence is known")))
      "Required evidence is known")
     (let ((callback (che-ui--goal-followup-function session)))
       (should (stringp (funcall callback nil)))
       (should-not (funcall callback nil)))
     (che-test-store-wait
      (lambda () (che-goal--get (che-goal-metadata (che-goal-current session)) 'needsAttention)))
     (let ((goal (che-goal-current session)))
       (should (eq 'active (che-goal-status goal)))
       (should (string-match-p
                "budget exhausted"
                (che-goal--get (che-goal-metadata goal) 'needsAttention)))
       (should (string-match-p
                "Needs attention"
                (che-context-fragment-payload
                 (che-goal-context-fragment session))))))))

(ert-deftest che-work-shelf-thousand-updates-preserve-input-and-window ()
  "Frequent shelf refreshes leave input, point and scroll anchors stable."
  (che-test-with-temp-dir
   (let ((session (che-work-plan-ui-test--session))
         (buffer (generate-new-buffer " *work-shelf-stability*")))
     (unwind-protect
         (save-window-excursion
           (switch-to-buffer buffer)
           (setq-local che--current-session session)
           (dotimes (index 250)
             (che-session-add-message
              session
              (make-che-message
               :id (format "m-%d" index) :role :user
               :content (format "transcript line %d" index)
               :timestamp (current-time))))
           (che-goal-test--mutate session #'che-goal-create "Stable Goal"
            '(((id . "stable-goal") (title . "Stable Goal evidence")))
            "Stable Goal evidence is known")
           (che-work-plan-create
            session "Stable"
            '(((id . "stable") (title . "Stable item"))))
           (che-plan-mode-enter session)
           (che-ui-setup-buffer session)
           (che-ui-toggle-work-shelf)
           (che-ui-toggle-work-shelf-section nil 'todo)
           (goto-char (point-max))
           (insert "draft 输入")
           (let* ((input-offset (- (point)
                                   (marker-position che-ui--input-overlay)))
                  (anchor (save-excursion
                            (goto-char (point-min))
                            (search-forward "transcript line 80")
                            (copy-marker (line-beginning-position) nil)))
                  (window (selected-window)))
             (set-window-start window anchor t)
             (cl-letf (((symbol-function 'run-at-time)
                        (lambda (&rest _)
                          (ert-fail "shelf rendering scheduled a timer"))))
               (dotimes (_ 1000)
                 (che-ui--render-work-shelf)))
             (should (= input-offset
                        (- (point)
                           (marker-position che-ui--input-overlay))))
             (should (equal "draft 输入"
                            (buffer-substring-no-properties
                             che-ui--input-overlay (point-max))))
             (should (= (marker-position anchor) (window-start window)))
             (should-not
              (overlays-in che-ui--work-shelf-start
                           che-ui--work-shelf-end))
             (set-marker anchor nil)))
       (when (buffer-live-p buffer)
         (kill-buffer buffer))))))

(provide 'test-che-work-plan-ui)
;;; test-che-work-plan-ui.el ends here
