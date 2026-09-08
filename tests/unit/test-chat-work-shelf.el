;;; test-chat-work-shelf.el --- Work-shelf provider tests -*- lexical-binding: t -*-

(require 'ert)
(require 'test-helper)
(require 'chat-closeout)
(require 'chat-requirement)
(require 'chat-timer)
(require 'chat-work-shelf)

(ert-deftest chat-work-shelf-provider-registry-orders-and-bounds-output ()
  "Providers are ordered deterministically and cannot return unbounded text."
  (let ((chat-work-shelf-providers nil)
        (chat-work-shelf-summary-width 8)
        (chat-work-shelf-detail-width 10)
        (chat-work-shelf-detail-limit 2))
    (chat-work-shelf-register-provider
     (chat-work-shelf-provider-create
      :id 'late :priority 20
      :project-fn (lambda (_session) 'late)
      :summary-fn (lambda (_projection) "long summary text")
      :details-fn (lambda (_projection)
                    '("first detail row" "second detail row" "third row"))
      :event-types '(late-updated)))
    (chat-work-shelf-register-provider
     (chat-work-shelf-provider-create
      :id 'early :priority 10
      :project-fn (lambda (_session) 'early)
      :summary-fn (lambda (_projection) "early")
      :details-fn (lambda (_projection) nil)
      :event-types '(early-updated)))
    (let ((sections (chat-work-shelf-project nil)))
      (should (equal '(early late)
                     (mapcar #'chat-work-shelf-section-id sections)))
      (let ((late (cadr sections)))
        (should (<= (string-width (chat-work-shelf-section-summary late)) 8))
        (should (= 3 (length (chat-work-shelf-section-detail-lines late))))
        (should (string-match-p
                 "more" (car (last
                               (chat-work-shelf-section-detail-lines late)))))
        (dolist (line (butlast
                       (chat-work-shelf-section-detail-lines late)))
          (should (<= (string-width line) 10)))))
    (let ((event (chat-event-create
                  :type 'late-updated :session-id "session"
                  :timestamp-ms 0 :source 'test)))
      (should (equal '(late)
                     (chat-work-shelf-provider-ids-for-event event))))))

(ert-deftest chat-work-shelf-projection-does-not-scan-files-or-run-processes ()
  "Built-in projection reads indexed session state without synchronous scans."
  (chat-test-with-temp-dir
   (let ((session (chat-session-create "No scan" 'kimi)))
     (chat-work-plan-create
      session "No scan" '(((id . "one") (title . "One"))))
     (cl-letf (((symbol-function 'directory-files)
                (lambda (&rest _args) (ert-fail "directory scan"))))
       (should (equal '(todo)
                      (mapcar #'chat-work-shelf-section-id
                              (chat-work-shelf-project session))))))))

(ert-deftest chat-work-shelf-context-provider-reads-only-the-durable-snapshot ()
  "Context rendering performs no transcript, file, or process discovery."
  (chat-test-with-temp-dir
   (let* ((chat-session-directory temp-dir)
          (chat-session-wire--sequences (make-hash-table :test 'equal))
          (chat-session-wire--sizes (make-hash-table :test 'equal))
          (session (chat-session-create "Context shelf" 'kimi "k3-256k")))
     (chat-context-budget-record-snapshot
      session '(:window 1000 :usable 850 :used 340 :protected 40
                :protected-cap 297 :compactable 300 :should-compact nil)
      'kimi "k3-256k")
     (cl-letf (((symbol-function 'chat-session-messages)
                (lambda (&rest _) (ert-fail "transcript scan")))
               ((symbol-function 'directory-files)
                (lambda (&rest _) (ert-fail "directory scan")))
               ((symbol-function 'process-file)
                (lambda (&rest _) (ert-fail "process discovery"))))
       (let* ((sections (chat-work-shelf-project session))
              (context
               (seq-find
                (lambda (section)
                  (eq 'context (chat-work-shelf-section-id section)))
                sections))
              (details (string-join
                        (chat-work-shelf-section-detail-lines context) "\n")))
         (should context)
         (should (equal 'context
                        (chat-work-shelf-section-id (car sections))))
         (should (string-match-p "Context 40% (estimated)"
                                 (chat-work-shelf-section-summary context)))
         (should (string-match-p "kimi/k3-256k" details))
         (should (string-match-p "Provider input: not reported" details))
         (should (<= (length (chat-work-shelf-section-detail-lines context))
                     chat-work-shelf-detail-limit)))))))

(ert-deftest chat-work-shelf-context-event-invalidates-only-context ()
  "A budget update redraws no unrelated work-shelf section."
  (let ((event (chat-event-create :type 'context-budget-updated)))
    (should (equal '(context)
                   (chat-work-shelf-provider-ids-for-event event)))))

(ert-deftest chat-work-shelf-projects-bounded-durable-requirements ()
  "Pending requirements appear from the durable index with bounded detail."
  (chat-test-with-temp-dir
   (let ((chat-user-input--sequences (make-hash-table :test 'equal))
         (chat-requirement--sequences (make-hash-table :test 'equal))
         (chat-session-wire--sequences (make-hash-table :test 'equal))
         (chat-session-wire--sizes (make-hash-table :test 'equal))
         (session (chat-session-create "requirement shelf")))
     (dotimes (index 4)
       (let ((input (chat-user-input-record
                     session (format "queued requirement %d" index)
                     :message-id (format "msg-shelf-%d" index)
                     :outcome 'queued)))
         (chat-requirement-admit
          session input :active-run t :send-mode 'queue
          :model-dispatch-p t)))
     (let ((section
            (seq-find
             (lambda (candidate)
               (eq (chat-work-shelf-section-id candidate) 'requirements))
             (chat-work-shelf-project session))))
       (should section)
       (should (string-match-p
                "4 pending" (chat-work-shelf-section-summary section)))
       (should (= 3 (length
                     (chat-work-shelf-section-detail-lines section))))
       (should (string-match-p
                "queued requirement 0"
                (car (chat-work-shelf-section-detail-lines section))))))))

(ert-deftest chat-work-shelf-surfaces-linked-partial-task-outcome ()
  "A pending requirement shows why its linked task did not complete it."
  (chat-test-with-temp-dir
   (let* ((chat-user-input--sequences (make-hash-table :test 'equal))
          (chat-requirement--sequences (make-hash-table :test 'equal))
          (chat-session-wire--sequences (make-hash-table :test 'equal))
          (chat-session-wire--sizes (make-hash-table :test 'equal))
          (chat-task-directory temp-dir)
          (chat-task--registry (make-hash-table :test 'equal))
          (chat-task--loaded-p nil)
          (session (chat-session-create "partial shelf"))
          (input (chat-user-input-record
                  session "finish the change" :message-id "msg-partial"
                  :outcome 'recorded))
          (intake (chat-requirement-admit
                   session input :active-run nil :model-dispatch-p t))
          (task (chat-task-register
                 (chat-task-create :id "partial-task" :kind 'agent
                                   :title "Partial task"))))
     (setq intake
           (chat-requirement-link-task
            session (chat-requirement-intake-id intake)
            (chat-requirement-intake-revision intake) (chat-task-id task)))
     (chat-task-transition task 'running)
     (chat-task-transition task 'partial :error "final answer missing")
     (let ((section
            (seq-find
             (lambda (candidate)
               (eq (chat-work-shelf-section-id candidate) 'requirements))
             (chat-work-shelf-project session))))
       (should (string-match-p
                "task partial" (chat-work-shelf-section-summary section)))
       (should (string-match-p
                "final answer missing"
                (car (chat-work-shelf-section-detail-lines section))))))))

(ert-deftest chat-work-shelf-projects-only-current-session-waits ()
  "Waits expose unresolved durable timers without crossing session scope."
  (chat-test-with-temp-dir
   (let ((chat-timer--registry (make-hash-table :test 'equal))
         (chat-timer--loaded-p t)
         (chat-task-directory temp-dir)
         (chat-task--registry (make-hash-table :test 'equal))
         (chat-task--loaded-p t)
         (session (chat-session-create "wait shelf")))
     (dolist (entry `(("timer-current" ,(chat-session-id session) armed)
                      ("timer-other" "another-session" failed)))
       (puthash
        (car entry)
        (chat-runtime-timer-create
         :id (car entry) :session-id (cadr entry)
         :owner-task-id (format "owner-%s" (car entry))
         :owner-run-id "run" :run-revision 1
         :target-task-id "target" :continuation-kind 'await
         :deadline-ms 2000000000000 :created-at-ms 1000
         :created-monotonic-ms 1000 :status (caddr entry))
        chat-timer--registry))
     (let ((section
            (seq-find
             (lambda (candidate)
               (eq (chat-work-shelf-section-id candidate) 'waits))
             (chat-work-shelf-project session))))
       (should section)
       (should (string-match-p
                "1 active" (chat-work-shelf-section-summary section)))
       (should (= 1 (length (chat-work-shelf-section-detail-lines section))))
       (should (string-match-p
                "owner-timer-current"
                (car (chat-work-shelf-section-detail-lines section))))
       (should-not (string-match-p
                    "timer-other"
                    (car (chat-work-shelf-section-detail-lines section))))))))

(ert-deftest chat-work-shelf-closeout-shows-blocker-and-disappears-on-success ()
  "Closeout remains visible only while a required condition is unresolved."
  (chat-test-with-temp-dir
   (let* ((chat-session-directory (expand-file-name "sessions/" temp-dir))
          (chat-session-wire--sequences (make-hash-table :test 'equal))
          (chat-session-wire--sizes (make-hash-table :test 'equal))
          (chat-task-directory temp-dir)
          (chat-task--registry (make-hash-table :test 'equal))
          (chat-task--loaded-p t)
          (session (chat-session-create "closeout shelf"))
          (task
           (chat-task-adopt
            :id "closeout-owner" :kind 'agent :title "Finish repository"
            :status 'partial :session-id (chat-session-id session)))
          (closeout
           (chat-closeout-open
            session (chat-task-id task) "run-closeout"
            '(((name . "workspace-released") (scope . "workspace")
               (required . t) (retryPolicy . "idempotent")))
            :id "closeout-shelf")))
     (setq closeout
           (chat-closeout-record-condition
            session (chat-closeout-id closeout)
            (chat-closeout-revision closeout) "workspace-released" 'failed
            :error "owned worktree still exists"))
     (let ((section
            (seq-find
             (lambda (candidate)
               (eq (chat-work-shelf-section-id candidate) 'closeout))
             (chat-work-shelf-project session))))
       (should section)
       (should (string-match-p
                "1 partial" (chat-work-shelf-section-summary section)))
       (should (string-match-p
                "owned worktree still exists"
                (car (chat-work-shelf-section-detail-lines section)))))
     (setq closeout
           (chat-closeout-record-condition
            session (chat-closeout-id closeout)
            (chat-closeout-revision closeout) "workspace-released" 'satisfied
            :evidence-id "workspace:absent"))
     (should-not
      (seq-find
       (lambda (candidate)
         (eq (chat-work-shelf-section-id candidate) 'closeout))
       (chat-work-shelf-project session))))))

(ert-deftest chat-work-shelf-runtime-events-invalidate-exact-sections ()
  "Timer and closeout events refresh only their own shelf providers."
  (let ((timer-event (chat-event-create :type 'timer-delivered))
        (closeout-event
         (chat-event-create :type 'closeout-condition-recorded)))
    (should (equal '(waits)
                   (chat-work-shelf-provider-ids-for-event timer-event)))
    (should (equal '(closeout)
                   (chat-work-shelf-provider-ids-for-event closeout-event)))))

(ert-deftest chat-work-shelf-projects-one-active-run-control-surface ()
  "A nonterminal Agent run appears before ordinary work projections."
  (chat-test-with-temp-dir
   (let* ((session (chat-session-create "run shelf" 'kimi "k3-256k"))
          (record (chat-run-intervention-open session "run-shelf")))
     (setq record
           (chat-run-intervention-request
            session "run-shelf" (chat-run-intervention-revision record)
            'hold "hold-shelf"))
     (chat-run-intervention-register-runtime session "run-shelf" 'live-run)
     (unwind-protect
         (let* ((sections (chat-work-shelf-project session))
                (section (car sections)))
           (should (eq 'run (chat-work-shelf-section-id section)))
           (should (string-match-p "hold-pending"
                                   (chat-work-shelf-section-summary section)))
           (should (seq-some
                    (lambda (line) (string-match-p "/stop" line))
                    (chat-work-shelf-section-detail-lines section))))
       (chat-run-intervention-unregister-runtime
        session "run-shelf" 'live-run)))))

(ert-deftest chat-work-shelf-does-not-advertise-controls-without-a-runtime ()
  "A restored record must describe its controls as unavailable."
  (let ((details
         (string-join
          (chat-work-shelf--run-details
           '(:pending-tools 0 :running-tools 0 :unknown-tools 1
             :live-runtime nil :stop-enabled t))
          "\n")))
    (should (string-match-p "unavailable until runtime attachment" details))
    (should-not (string-match-p "/pause" details))))

(ert-deftest chat-work-shelf-run-events-invalidate-only-run-section ()
  "Every durable run transition refreshes the Run projection."
  (dolist (type '(run-intervention-transitioned
                  run-intervention-boundary-reached
                  run-tool-call-transitioned))
    (let ((event (chat-event-create :type type)))
      (should (equal '(run)
                     (chat-work-shelf-provider-ids-for-event event))))))

(provide 'test-chat-work-shelf)
;;; test-chat-work-shelf.el ends here
