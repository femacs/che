;;; test-che-work-shelf.el --- Work-shelf provider tests -*- lexical-binding: t -*-

(require 'ert)
(require 'test-helper)
(require 'che-closeout)
(require 'che-requirement)
(require 'che-timer)
(require 'che-work-shelf)

(ert-deftest che-work-shelf-provider-registry-orders-and-bounds-output ()
  "Providers are ordered deterministically and cannot return unbounded text."
  (let ((che-work-shelf-providers nil)
        (che-work-shelf-summary-width 8)
        (che-work-shelf-detail-width 10)
        (che-work-shelf-detail-limit 2))
    (che-work-shelf-register-provider
     (che-work-shelf-provider-create
      :id 'late :priority 20
      :project-fn (lambda (_session) 'late)
      :summary-fn (lambda (_projection) "long summary text")
      :details-fn (lambda (_projection)
                    '("first detail row" "second detail row" "third row"))
      :event-types '(late-updated)))
    (che-work-shelf-register-provider
     (che-work-shelf-provider-create
      :id 'early :priority 10
      :project-fn (lambda (_session) 'early)
      :summary-fn (lambda (_projection) "early")
      :details-fn (lambda (_projection) nil)
      :event-types '(early-updated)))
    (let ((sections (che-work-shelf-project nil)))
      (should (equal '(early late)
                     (mapcar #'che-work-shelf-section-id sections)))
      (let ((late (cadr sections)))
        (should (<= (string-width (che-work-shelf-section-summary late)) 8))
        (should (= 3 (length (che-work-shelf-section-detail-lines late))))
        (should (string-match-p
                 "more" (car (last
                               (che-work-shelf-section-detail-lines late)))))
        (dolist (line (butlast
                       (che-work-shelf-section-detail-lines late)))
          (should (<= (string-width line) 10)))))
    (let ((event (che-event-create
                  :type 'late-updated :session-id "session"
                  :timestamp-ms 0 :source 'test)))
      (should (equal '(late)
                     (che-work-shelf-provider-ids-for-event event))))))

(ert-deftest che-work-shelf-projection-does-not-scan-files-or-run-processes ()
  "Built-in projection reads indexed session state without synchronous scans."
  (che-test-with-temp-dir
   (let ((session (che-session-create "No scan" 'kimi)))
     (che-work-plan-create
      session "No scan" '(((id . "one") (title . "One"))))
     (cl-letf (((symbol-function 'directory-files)
                (lambda (&rest _args) (ert-fail "directory scan"))))
       (should (equal '(todo)
                      (mapcar #'che-work-shelf-section-id
                              (che-work-shelf-project session))))))))

(ert-deftest che-work-shelf-context-provider-reads-only-the-durable-snapshot ()
  "Context rendering performs no transcript, file, or process discovery."
  (che-test-with-temp-dir
   (let* ((che-session-directory temp-dir)
          (che-session-wire--sequences (make-hash-table :test 'equal))
          (che-session-wire--sizes (make-hash-table :test 'equal))
          (session (che-session-create "Context shelf" 'kimi "k3-256k")))
     (che-context-budget-record-snapshot
      session '(:window 1000 :usable 850 :used 340 :protected 40
                :protected-cap 297 :compactable 300 :should-compact nil)
      'kimi "k3-256k")
     (cl-letf (((symbol-function 'che-session-messages)
                (lambda (&rest _) (ert-fail "transcript scan")))
               ((symbol-function 'directory-files)
                (lambda (&rest _) (ert-fail "directory scan")))
               ((symbol-function 'process-file)
                (lambda (&rest _) (ert-fail "process discovery"))))
       (let* ((sections (che-work-shelf-project session))
              (context
               (seq-find
                (lambda (section)
                  (eq 'context (che-work-shelf-section-id section)))
                sections))
              (details (string-join
                        (che-work-shelf-section-detail-lines context) "\n")))
         (should context)
         (should (equal 'context
                        (che-work-shelf-section-id (car sections))))
         (should (string-match-p "Context 40% (estimated)"
                                 (che-work-shelf-section-summary context)))
         (should (string-match-p "kimi/k3-256k" details))
         (should (string-match-p "Provider input: not reported" details))
         (should (<= (length (che-work-shelf-section-detail-lines context))
                     che-work-shelf-detail-limit)))))))

(ert-deftest che-work-shelf-context-event-invalidates-only-context ()
  "A budget update redraws no unrelated work-shelf section."
  (let ((event (che-event-create :type 'context-budget-updated)))
    (should (equal '(context)
                   (che-work-shelf-provider-ids-for-event event)))))

(ert-deftest che-work-shelf-projects-bounded-durable-requirements ()
  "Pending requirements appear from the durable index with bounded detail."
  (che-test-with-temp-dir
   (let ((che-user-input--sequences (make-hash-table :test 'equal))
         (che-requirement--sequences (make-hash-table :test 'equal))
         (che-session-wire--sequences (make-hash-table :test 'equal))
         (che-session-wire--sizes (make-hash-table :test 'equal))
         (session (che-session-create "requirement shelf")))
     (dotimes (index 4)
       (let ((input (che-user-input-record
                     session (format "queued requirement %d" index)
                     :message-id (format "msg-shelf-%d" index)
                     :outcome 'queued)))
         (che-requirement-admit
          session input :active-run t :send-mode 'queue
          :model-dispatch-p t)))
     (let ((section
            (seq-find
             (lambda (candidate)
               (eq (che-work-shelf-section-id candidate) 'requirements))
             (che-work-shelf-project session))))
       (should section)
       (should (string-match-p
                "4 pending" (che-work-shelf-section-summary section)))
       (should (= 3 (length
                     (che-work-shelf-section-detail-lines section))))
       (should (string-match-p
                "queued requirement 0"
                (car (che-work-shelf-section-detail-lines section))))))))

(ert-deftest che-work-shelf-surfaces-linked-partial-task-outcome ()
  "A pending requirement shows why its linked task did not complete it."
  (che-test-with-temp-dir
   (let* ((che-user-input--sequences (make-hash-table :test 'equal))
          (che-requirement--sequences (make-hash-table :test 'equal))
          (che-session-wire--sequences (make-hash-table :test 'equal))
          (che-session-wire--sizes (make-hash-table :test 'equal))
          (che-task-directory temp-dir)
          (che-task--registry (make-hash-table :test 'equal))
          (che-task--loaded-p nil)
          (session (che-session-create "partial shelf"))
          (input (che-user-input-record
                  session "finish the change" :message-id "msg-partial"
                  :outcome 'recorded))
          (intake (che-requirement-admit
                   session input :active-run nil :model-dispatch-p t))
          (task (che-task-register
                 (che-task-create :id "partial-task" :kind 'agent
                                   :title "Partial task"))))
     (setq intake
           (che-requirement-link-task
            session (che-requirement-intake-id intake)
            (che-requirement-intake-revision intake) (che-task-id task)))
     (che-task-transition task 'running)
     (che-task-transition task 'partial :error "final answer missing")
     (let ((section
            (seq-find
             (lambda (candidate)
               (eq (che-work-shelf-section-id candidate) 'requirements))
             (che-work-shelf-project session))))
       (should (string-match-p
                "task partial" (che-work-shelf-section-summary section)))
       (should (string-match-p
                "final answer missing"
                (car (che-work-shelf-section-detail-lines section))))))))

(ert-deftest che-work-shelf-projects-only-current-session-waits ()
  "Waits expose unresolved durable timers without crossing session scope."
  (che-test-with-temp-dir
   (let ((che-timer--registry (make-hash-table :test 'equal))
         (che-timer--loaded-p t)
         (che-task-directory temp-dir)
         (che-task--registry (make-hash-table :test 'equal))
         (che-task--loaded-p t)
         (session (che-session-create "wait shelf")))
     (dolist (entry `(("timer-current" ,(che-session-id session) armed)
                      ("timer-other" "another-session" failed)))
       (puthash
        (car entry)
        (che-runtime-timer-create
         :id (car entry) :session-id (cadr entry)
         :owner-task-id (format "owner-%s" (car entry))
         :owner-run-id "run" :run-revision 1
         :target-task-id "target" :continuation-kind 'await
         :deadline-ms 2000000000000 :created-at-ms 1000
         :created-monotonic-ms 1000 :status (caddr entry))
        che-timer--registry))
     (let ((section
            (seq-find
             (lambda (candidate)
               (eq (che-work-shelf-section-id candidate) 'waits))
             (che-work-shelf-project session))))
       (should section)
       (should (string-match-p
                "1 active" (che-work-shelf-section-summary section)))
       (should (= 1 (length (che-work-shelf-section-detail-lines section))))
       (should (string-match-p
                "owner-timer-current"
                (car (che-work-shelf-section-detail-lines section))))
       (should-not (string-match-p
                    "timer-other"
                    (car (che-work-shelf-section-detail-lines section))))))))

(ert-deftest che-work-shelf-closeout-shows-blocker-and-disappears-on-success ()
  "Closeout remains visible only while a required condition is unresolved."
  (che-test-with-temp-dir
   (let* ((che-session-directory (expand-file-name "sessions/" temp-dir))
          (che-session-wire--sequences (make-hash-table :test 'equal))
          (che-session-wire--sizes (make-hash-table :test 'equal))
          (che-task-directory temp-dir)
          (che-task--registry (make-hash-table :test 'equal))
          (che-task--loaded-p t)
          (session (che-session-create "closeout shelf"))
          (task
           (che-task-adopt
            :id "closeout-owner" :kind 'agent :title "Finish repository"
            :status 'partial :session-id (che-session-id session)))
          (closeout
           (che-closeout-open
            session (che-task-id task) "run-closeout"
            '(((name . "workspace-released") (scope . "workspace")
               (required . t) (retryPolicy . "idempotent")))
            :id "closeout-shelf")))
     (setq closeout
           (che-closeout-record-condition
            session (che-closeout-id closeout)
            (che-closeout-revision closeout) "workspace-released" 'failed
            :error "owned worktree still exists"))
     (let ((section
            (seq-find
             (lambda (candidate)
               (eq (che-work-shelf-section-id candidate) 'closeout))
             (che-work-shelf-project session))))
       (should section)
       (should (string-match-p
                "1 partial" (che-work-shelf-section-summary section)))
       (should (string-match-p
                "owned worktree still exists"
                (car (che-work-shelf-section-detail-lines section)))))
     (setq closeout
           (che-closeout-record-condition
            session (che-closeout-id closeout)
            (che-closeout-revision closeout) "workspace-released" 'satisfied
            :evidence-id "workspace:absent"))
     (should-not
      (seq-find
       (lambda (candidate)
         (eq (che-work-shelf-section-id candidate) 'closeout))
       (che-work-shelf-project session))))))

(ert-deftest che-work-shelf-runtime-events-invalidate-exact-sections ()
  "Timer and closeout events refresh only their own shelf providers."
  (let ((timer-event (che-event-create :type 'timer-delivered))
        (closeout-event
         (che-event-create :type 'closeout-condition-recorded)))
    (should (equal '(waits)
                   (che-work-shelf-provider-ids-for-event timer-event)))
    (should (equal '(closeout)
                   (che-work-shelf-provider-ids-for-event closeout-event)))))

(ert-deftest che-work-shelf-projects-one-active-run-control-surface ()
  "A nonterminal Agent run appears before ordinary work projections."
  (che-test-with-temp-dir
   (let* ((session (che-session-create "run shelf" 'kimi "k3-256k"))
          (record (che-run-intervention-open session "run-shelf")))
     (setq record
           (che-run-intervention-request
            session "run-shelf" (che-run-intervention-revision record)
            'hold "hold-shelf"))
     (che-run-intervention-register-runtime session "run-shelf" 'live-run)
     (unwind-protect
         (let* ((sections (che-work-shelf-project session))
                (section (car sections)))
           (should (eq 'run (che-work-shelf-section-id section)))
           (should (string-match-p "hold-pending"
                                   (che-work-shelf-section-summary section)))
           (should (seq-some
                    (lambda (line) (string-match-p "/stop" line))
                    (che-work-shelf-section-detail-lines section))))
       (che-run-intervention-unregister-runtime
        session "run-shelf" 'live-run)))))

(ert-deftest che-work-shelf-does-not-advertise-controls-without-a-runtime ()
  "A restored record must describe its controls as unavailable."
  (let ((details
         (string-join
          (che-work-shelf--run-details
           '(:pending-tools 0 :running-tools 0 :unknown-tools 1
             :live-runtime nil :stop-enabled t))
          "\n")))
    (should (string-match-p "unavailable until runtime attachment" details))
    (should-not (string-match-p "/pause" details))))

(ert-deftest che-work-shelf-run-events-invalidate-only-run-section ()
  "Every durable run transition refreshes the Run projection."
  (dolist (type '(run-intervention-transitioned
                  run-intervention-boundary-reached
                  run-tool-call-transitioned))
    (let ((event (che-event-create :type type)))
      (should (equal '(run)
                     (che-work-shelf-provider-ids-for-event event))))))

(provide 'test-che-work-shelf)
;;; test-che-work-shelf.el ends here
