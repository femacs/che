;;; test-che-requirement.el --- Requirement admission tests -*- lexical-binding: t; -*-

;;; Code:

(require 'ert)
(require 'test-helper)
(require 'che-requirement)
(require 'che-session)
(require 'che-session-wire)
(require 'che-user-input)

(defmacro che-requirement-test--with-session (&rest body)
  "Run BODY with isolated intake and input stores."
  `(che-test-with-temp-dir
    (let ((che-user-input--sequences (make-hash-table :test 'equal))
          (che-requirement--sequences (make-hash-table :test 'equal))
          (che-session-wire--sequences (make-hash-table :test 'equal))
          (che-session-wire--sizes (make-hash-table :test 'equal))
          (session (che-session-create "requirements")))
      ,@body)))

(ert-deftest che-requirement-classification-follows-explicit-send-semantics ()
  "Queue, Incorporate, interrupt, status and local commands stay distinct."
  (let ((queued (che-requirement-classify
                 :active-run t :send-mode 'queue :model-dispatch-p t))
        (incorporated (che-requirement-classify
                       :active-run t :send-mode 'incorporate
                       :model-dispatch-p t))
        (interrupted (che-requirement-classify
                      :active-run t :send-mode 'interrupt
                      :model-dispatch-p t))
        (status (che-requirement-classify
                 :command-name "status" :model-dispatch-p nil))
        (local (che-requirement-classify :model-dispatch-p nil)))
    (should (eq 'queue-after-current (plist-get queued :disposition)))
    (should (eq 'scheduled (plist-get queued :status)))
    (should (eq 'normal-follow-up (plist-get queued :preemption-class)))
    (should (eq 'merge-current (plist-get incorporated :disposition)))
    (should (eq 'preempt (plist-get interrupted :disposition)))
    (should (eq 'immediate (plist-get interrupted :urgency)))
    (should (eq 'explicit-preempt
                (plist-get interrupted :preemption-class)))
    (should (eq 'status-question (plist-get status :kind)))
    (should (eq 'answer-inline (plist-get status :disposition)))
    (should (eq 'conversation (plist-get local :kind)))
    (should (eq 'no-work (plist-get local :disposition)))
    (should (eq 'conversation-only
                (plist-get local :preemption-class)))))

(ert-deftest che-requirement-classification-rejects-policy-overrides ()
  "Callers cannot assign urgency, disposition or class at admission."
  (should-error
   (che-requirement-classify :model-dispatch-p t :urgency 'immediate))
  (che-requirement-test--with-session
   (let ((input (che-user-input-record
                 session "URGENT!!!" :message-id "msg-no-override")))
     (should-error
      (che-requirement-admit
       session input :model-dispatch-p t :disposition 'preempt)))))

(ert-deftest che-requirement-wording-never-creates-urgency ()
  "Capitalization, repetition and emotional wording remain normal input."
  (che-requirement-test--with-session
   (let* ((loud-input
           (che-user-input-record
            session "URGENT URGENT DO THIS NOW!!!" :message-id "msg-loud"))
          (calm-input
           (che-user-input-record
            session "Please add this later" :message-id "msg-calm"))
          (loud (che-requirement-admit
                 session loud-input :active-run t :send-mode 'queue
                 :model-dispatch-p t))
          (calm (che-requirement-admit
                 session calm-input :active-run t :send-mode 'queue
                 :model-dispatch-p t)))
     (dolist (intake (list loud calm))
       (should (eq 'normal (che-requirement-intake-urgency intake)))
       (should (eq 'normal-follow-up
                   (che-requirement-intake-preemption-class intake)))
       (should (eq 'queue-after-current
                   (che-requirement-intake-disposition intake)))))))

(ert-deftest che-requirement-deadline-parser-requires-valid-zoned-rfc3339 ()
  "Deadline evidence is absolute and rejects prose, local time and bad dates."
  (should (= (che-requirement-parse-deadline "2026-09-08T12:00:00+08:00")
             (che-requirement-parse-deadline "2026-09-08T04:00:00Z")))
  (should-error (che-requirement-parse-deadline "tomorrow")
                :type 'che-requirement-invalid)
  (should-error (che-requirement-parse-deadline "2026-09-08T12:00:00")
                :type 'che-requirement-invalid)
  (should-error (che-requirement-parse-deadline "2026-02-30T12:00:00Z")
                :type 'che-requirement-invalid))

(ert-deftest che-requirement-deadline-needs-a-bounded-runtime-checkpoint ()
  "A real deadline preempts only when typed runtime evidence proves a miss."
  (let* ((deadline (format-time-string
                    "%Y-%m-%dT%H:%M:%SZ"
                    (seconds-to-time (+ (float-time) 30)) t))
         (deadline-ms (che-requirement-parse-deadline deadline))
         (urgent
          (che-requirement-classify
           :active-run t :send-mode 'queue :command-name "deadline"
           :model-dispatch-p t :deadline-text deadline
           :safe-checkpoint
           (list :at-ms (1+ deadline-ms) :basis 'model-timeout
                 :phase 'model-request :task-id "task-current")))
         (early
          (che-requirement-classify
           :active-run t :send-mode 'queue :command-name "deadline"
           :model-dispatch-p t :deadline-text deadline
           :safe-checkpoint
           (list :at-ms (1- deadline-ms) :basis 'model-timeout
                 :phase 'model-request :task-id "task-current")))
         (unbounded
          (che-requirement-classify
           :active-run t :send-mode 'queue :command-name "deadline"
           :model-dispatch-p t :deadline-text deadline))
         (wrong-phase
          (che-requirement-classify
           :active-run t :send-mode 'queue :command-name "deadline"
           :model-dispatch-p t :deadline-text deadline
           :safe-checkpoint
           (list :at-ms (1+ deadline-ms) :basis 'model-timeout
                 :phase 'tool-batch :task-id "task-current"))))
    (should (eq 'urgent-deadline (plist-get urgent :preemption-class)))
    (should (eq 'preempt (plist-get urgent :disposition)))
    (should (equal "task-current" (plist-get urgent :preempted-task-id)))
    (dolist (classification (list early unbounded wrong-phase))
      (should (eq 'normal-follow-up
                  (plist-get classification :preemption-class)))
      (should (eq 'queue-after-current
                  (plist-get classification :disposition))))))

(ert-deftest che-requirement-urgent-deadline-persists-queue-and-blocker-scope ()
  "Urgent work blocks the old task, survives restart and can own the next task."
  (che-requirement-test--with-session
   (let* ((deadline (format-time-string
                     "%Y-%m-%dT%H:%M:%SZ"
                     (seconds-to-time (+ (float-time) 30)) t))
          (deadline-ms (che-requirement-parse-deadline deadline))
          (input (che-user-input-record
                  session (concat "/deadline " deadline " repair")
                  :message-id "msg-deadline" :outcome 'queued))
          (intake
           (che-requirement-admit
            session input :active-run t :send-mode 'queue
            :command-name "deadline" :model-dispatch-p t
            :deadline-text deadline
            :safe-checkpoint
            (list :at-ms (1+ deadline-ms) :basis 'retry-delay
                  :phase 'retry-wait :task-id "task-old"))))
     (should (equal intake
                    (che-requirement-blocker-for-task session "task-old")))
     (should (= 1 (length (che-requirement-scheduled-queue session))))
     (che-requirement-reset-cache (che-session-id session))
     (let ((restored (che-requirement-get
                      session (che-requirement-intake-id intake))))
       (should (= deadline-ms
                  (che-requirement-intake-deadline-at-ms restored)))
       (should (eq 'retry-delay
                   (che-requirement-intake-safe-checkpoint-basis restored)))
       (should (equal "task-old"
                      (che-requirement-intake-preempted-task-id restored)))
       (setq restored
             (che-requirement-link-task
              session (che-requirement-intake-id restored)
              (che-requirement-intake-revision restored) "task-new"))
       (should-not (che-requirement-blocker-for-task session "task-new"))
       (should (equal restored
                      (car (che-requirement-scheduled-queue session))))))))

(ert-deftest che-requirement-admission-links-ledger-index-and-wire ()
  "One admitted follow-up links every durable projection by identity."
  (che-requirement-test--with-session
   (let* ((input (che-user-input-record
                  session "Add the next check" :message-id "msg-a"
                  :outcome 'queued))
          (intake (che-requirement-admit
                   session input :active-run t :send-mode 'queue
                   :model-dispatch-p t :goal-id "goal-1"
                   :task-id "task-1"))
          (linked (che-user-input-get
                   session (che-user-input-entry-id input)))
          (wire (che-session-wire-read
                 (che-session-id session) '(requirement-admitted))))
     (should (= 1 (length (che-requirement-list session))))
     (should (eq 'scheduled (che-requirement-intake-status intake)))
     (should (equal "goal-1" (che-requirement-intake-goal-id intake)))
     (should (equal (che-requirement-intake-id intake)
                    (che-user-input-entry-intake-id linked)))
     (should (= 2 (che-user-input-entry-revision linked)))
     (should (= 1 (length wire)))
     (should (equal (che-requirement-intake-id intake)
                    (alist-get 'intake_id
                               (alist-get 'payload (car wire)))))
     (let ((index (che-requirement--read-json
                   (che-requirement--index-file session))))
       (should (= 1 (alist-get 'total index)))
       (should (= 1 (alist-get 'pending index)))))))

(ert-deftest che-requirement-persistence-has-one-unversioned-shape ()
  "Requirement records and their derived index expose no version envelope."
  (che-requirement-test--with-session
   (let* ((input (che-user-input-record
                  session "persist exactly" :message-id "msg-shape"))
          (intake (che-requirement-admit
                   session input :model-dispatch-p t))
          (record (che-requirement--to-record intake))
          (index (che-requirement--read-json
                  (che-requirement--index-file session))))
     (should-not (assoc 'schemaVersion record))
     (should-not (assoc 'schemaVersion index))
     (should (equal (sort (mapcar #'car record)
                          (lambda (left right)
                            (string< (symbol-name left) (symbol-name right))))
                    (sort (copy-sequence che-requirement-record-fields)
                          (lambda (left right)
                            (string< (symbol-name left) (symbol-name right)))))))))

(ert-deftest che-requirement-rejects-versioned-authoritative-records ()
  "A former version envelope is invalid instead of selecting an old reader."
  (che-requirement-test--with-session
   (let* ((input (che-user-input-record
                  session "old shape" :message-id "msg-old-shape"))
          (intake (che-requirement-admit
                   session input :model-dispatch-p t))
          (file (che-requirement--file session))
          (record (cons '(schemaVersion . 3)
                        (che-requirement--to-record intake))))
     (with-temp-file file
       (insert (json-encode record) "\n"))
     (should-error (che-requirement-list session)
                   :type 'che-requirement-invalid))))

(ert-deftest che-requirement-only-tolerates-a-torn-final-line ()
  "Malformed complete lines fail closed while a torn tail is ignored."
  (che-requirement-test--with-session
   (let* ((input (che-user-input-record
                  session "valid" :message-id "msg-valid"))
          (_intake (che-requirement-admit
                    session input :model-dispatch-p t))
          (file (che-requirement--file session)))
     (with-temp-buffer
       (insert-file-contents file)
       (goto-char (point-max))
       (insert "{\"torn\":")
       (write-region nil nil file nil 'silent))
     (should (= 1 (length (che-requirement-list session))))
     (with-temp-buffer
       (insert-file-contents file)
       (goto-char (point-max))
       (insert "\n")
       (write-region nil nil file nil 'silent))
     (should-error (che-requirement-list session)
                   :type 'che-requirement-invalid))))

(ert-deftest che-requirement-transition-is-cas-guarded-and-terminal ()
  "Only the current revision may transition and terminal state cannot reopen."
  (che-requirement-test--with-session
   (let* ((input (che-user-input-record
                  session "queued" :message-id "msg-cas" :outcome 'queued))
          (intake (che-requirement-admit
                   session input :active-run t :send-mode 'queue
                   :model-dispatch-p t))
          (active (che-requirement-transition
                   session (che-requirement-intake-id intake) 1 'active))
          (complete (che-requirement-transition
                     session (che-requirement-intake-id intake) 2 'completed
                     :evidence-ids '("evidence-1"))))
     (should (= 3 (che-requirement-intake-revision complete)))
     (should (equal '("evidence-1")
                    (che-requirement-intake-evidence-ids complete)))
     (should-error
      (che-requirement-transition
       session (che-requirement-intake-id intake) 1 'cancelled)
      :type 'che-requirement-stale)
     (should-error
      (che-requirement-transition
       session (che-requirement-intake-id intake) 3 'active)
      :type 'che-requirement-invalid-transition)
     (should (eq 'active (che-requirement-intake-status active)))
     (should-not (che-requirement-pending session))
     (let ((index (che-requirement--read-json
                   (che-requirement--index-file session))))
       (should (= 1 (alist-get 'total index)))
       (should (= 0 (alist-get 'pending index)))))))

(ert-deftest che-requirement-task-link-is-cas-guarded-and-immutable ()
  "A requirement acquires one durable task owner before execution."
  (che-requirement-test--with-session
   (let* ((input (che-user-input-record
                  session "run it" :message-id "msg-task" :outcome 'recorded))
          (intake (che-requirement-admit
                   session input :active-run nil :model-dispatch-p t))
          (linked (che-requirement-link-task
                   session (che-requirement-intake-id intake) 1 "task-a")))
     (should (= 2 (che-requirement-intake-revision linked)))
     (should (equal "task-a" (che-requirement-intake-task-id linked)))
     (should (equal linked
                    (che-requirement-link-task
                     session (che-requirement-intake-id intake) 2 "task-a")))
     (should-error
      (che-requirement-link-task
       session (che-requirement-intake-id intake) 1 "task-a")
      :type 'che-requirement-stale)
     (should-error
      (che-requirement-link-task
       session (che-requirement-intake-id intake) 2 "task-b")
      :type 'che-requirement-invalid))))

(ert-deftest che-requirement-settles-every-intake-owned-by-task ()
  "Task closeout reconciles initial and later admitted requirements together."
  (che-requirement-test--with-session
   (let (ids)
     (dolist (spec '(("initial" incorporate) ("later" queue)))
       (let* ((input (che-user-input-record
                      session (car spec)
                      :message-id (format "msg-%s" (car spec))
                      :task-id "task-a"))
              (intake (che-requirement-admit
                       session input :active-run t :send-mode (cadr spec)
                       :model-dispatch-p t :task-id "task-a")))
         (push (che-requirement-intake-id intake) ids)))
     (let ((settled
            (che-requirement-settle-task
             session "task-a" 'completed "task completed")))
       (should (= 2 (length settled)))
       (should (seq-every-p
                (lambda (intake)
                  (eq 'completed (che-requirement-intake-status intake)))
                settled)))
     (let ((replayed
            (che-requirement-settle-task
             session "task-a" 'completed "task completed")))
       (should (= 2 (length replayed)))
       (should (seq-every-p
                (lambda (intake)
                  (= 2 (che-requirement-intake-revision intake)))
                replayed))))))

(ert-deftest che-requirement-task-settlement-preflights-all-intakes ()
  "A terminal conflict prevents any other intake from being half-settled."
  (che-requirement-test--with-session
   (let (first second)
     (dolist (name '("first" "second"))
       (let* ((input (che-user-input-record
                      session name :message-id (format "msg-%s" name)
                      :task-id "task-b"))
              (intake (che-requirement-admit
                       session input :active-run t :send-mode 'incorporate
                       :model-dispatch-p t :task-id "task-b")))
         (if first (setq second intake) (setq first intake))))
     (che-requirement-transition
      session (che-requirement-intake-id first) 1 'rejected)
     (should-error
      (che-requirement-settle-task
       session "task-b" 'completed "must fail")
      :type 'che-requirement-invalid-transition)
     (should (eq 'active
                 (che-requirement-intake-status
                  (che-requirement-get
                   session (che-requirement-intake-id second))))))))

(ert-deftest che-requirement-pending-orders-urgency-then-age ()
  "Urgency wins and equal urgency retains arrival order without starvation."
  (che-requirement-test--with-session
   (let (intakes)
     (dolist (spec '(("normal one" "task-normal-1")
                     ("urgent" "task-urgent")
                     ("normal two" "task-normal-2")
                     ("high" "task-high")))
       (let ((input (che-user-input-record
                     session (car spec)
                     :message-id (concat "msg-" (replace-regexp-in-string
                                                  " " "-" (car spec)))
                     :task-id (cadr spec) :outcome 'queued)))
         (push (che-requirement-admit
                session input :active-run t :send-mode 'queue
                :model-dispatch-p t :task-id (cadr spec))
               intakes)))
     (setq intakes (nreverse intakes))
     (che-session-wire-record
      (che-session-id session) 'workspace-release-refused
      '((message . "runtime failure"))
      '((event_id . "event-urgent") (agent_task_id . "task-urgent")))
     (let ((urgent (nth 1 intakes))
           (high (nth 3 intakes)))
       (che-requirement-confirm-preemption
        session (che-requirement-intake-id urgent)
        (che-requirement-intake-revision urgent)
        'critical-runtime "continuing risks data loss"
        :risk-category 'irreversible-data-loss
        :evidence-ids '("event-urgent"))
       (che-requirement-confirm-preemption
        session (che-requirement-intake-id high)
        (che-requirement-intake-revision high)
        'blocking-correction "the accepted target is wrong"
        :risk-category 'target :conflict-ids '("task-high"))))
   (should (equal '("urgent" "high" "normal one" "normal two")
                  (mapcar #'che-requirement-intake-title
                          (che-requirement-pending session))))))

(ert-deftest che-requirement-critical-runtime-needs-current-task-evidence ()
  "Critical runtime policy rejects missing, foreign-session and foreign-task facts."
  (che-requirement-test--with-session
   (let* ((input (che-user-input-record
                  session "continue" :message-id "msg-critical"
                  :task-id "task-critical"))
          (intake (che-requirement-admit
                   session input :active-run t :send-mode 'incorporate
                   :model-dispatch-p t :task-id "task-critical"))
          (foreign (che-session-create "foreign")))
     (che-session-wire-record
      (che-session-id foreign) 'error nil
      '((event_id . "event-foreign-session")
        (agent_task_id . "task-critical")))
     (che-session-wire-record
      (che-session-id session) 'error nil
      '((event_id . "event-foreign-task")
        (agent_task_id . "task-other")))
     (che-session-wire-record
      (che-session-id session) 'error nil
      '((event_id . "event-untyped-error")
        (agent_task_id . "task-critical")))
     (dolist (evidence '(nil ("event-foreign-session")
                            ("event-foreign-task")
                            ("event-untyped-error")))
       (should-error
        (che-requirement-confirm-preemption
         session (che-requirement-intake-id intake) 1
         'critical-runtime "unsafe continuation"
         :risk-category 'security :evidence-ids evidence)
        :type 'che-requirement-invalid)))))

(ert-deftest che-requirement-critical-runtime-persists-and-replays ()
  "Valid critical evidence creates one restart-safe idempotent blocker."
  (che-requirement-test--with-session
   (let* ((input (che-user-input-record
                  session "continue" :message-id "msg-critical-ok"
                  :task-id "task-critical"))
          (intake (che-requirement-admit
                   session input :active-run t :send-mode 'incorporate
                   :model-dispatch-p t :task-id "task-critical")))
     (che-session-wire-record
      (che-session-id session) 'workspace-merge-conflicted nil
      '((event_id . "event-critical")
        (agent_task_id . "task-critical")))
     (let* ((confirmed
             (che-requirement-confirm-preemption
              session (che-requirement-intake-id intake) 1
              'critical-runtime "merge conflict risks invalid writes"
              :risk-category 'destructive-write
              :evidence-ids '("event-critical")))
            (replayed
             (che-requirement-confirm-preemption
              session (che-requirement-intake-id intake) 1
              'critical-runtime "merge conflict risks invalid writes"
              :risk-category 'destructive-write
              :evidence-ids '("event-critical"))))
       (should (= 2 (che-requirement-intake-revision confirmed)))
       (should (equal confirmed replayed))
       (che-requirement-reset-cache (che-session-id session))
       (let ((restored (che-requirement-blocker-for-task
                        session "task-critical")))
         (should (eq 'critical-runtime
                     (che-requirement-intake-preemption-class restored)))
         (should (eq 'preempt
                     (che-requirement-intake-disposition restored))))))))

(ert-deftest che-requirement-blocking-correction-needs-governed-conflict ()
  "A design correction must name the current task, plan or Goal scope."
  (che-requirement-test--with-session
   (let* ((input (che-user-input-record
                  session "the design is wrong" :message-id "msg-correction"
                  :task-id "task-c" :plan-id "plan-c"))
          (intake (che-requirement-admit
                   session input :active-run t :send-mode 'incorporate
                   :model-dispatch-p t :task-id "task-c" :plan-id "plan-c")))
     (should-error
      (che-requirement-confirm-preemption
       session (che-requirement-intake-id intake) 1
       'blocking-correction "wrong repository target"
       :risk-category 'repository :conflict-ids '("unrelated"))
      :type 'che-requirement-invalid)
     (let ((confirmed
            (che-requirement-confirm-preemption
             session (che-requirement-intake-id intake) 1
             'blocking-correction "wrong repository target"
             :risk-category 'repository :conflict-ids '("plan-c"))))
       (should (eq 'high (che-requirement-intake-urgency confirmed)))
       (should (eq 'block-current
                   (che-requirement-intake-disposition confirmed)))
       (should (eq 'agent-proposal-confirmed
                   (che-requirement-intake-classifier-source confirmed)))
       (should (equal confirmed
                      (che-requirement-blocker-for-task session "task-c")))
       (should-not (che-requirement-blocker-for-task session "task-other"))))))

(ert-deftest che-requirement-projection-is-bounded-to-three-titles ()
  "The resident projection carries a count, blocker and at most three rows."
  (che-requirement-test--with-session
   (dotimes (index 5)
     (let ((input (che-user-input-record
                   session (format "requirement %d" index)
                   :message-id (format "msg-p-%d" index)
                   :outcome 'queued)))
       (che-requirement-admit
        session input :active-run t :send-mode 'queue :model-dispatch-p t)))
   (let ((projection (che-requirement-projection session)))
     (should (= 5 (plist-get projection :pending-count)))
     (should (= 3 (length (plist-get projection :next))))
     (should-not (plist-get projection :immediate-blocker)))))

(ert-deftest che-requirement-restart-recovers-next-sequence ()
  "A fresh in-memory cache continues after durable intake history."
  (che-requirement-test--with-session
   (let* ((first-input (che-user-input-record
                        session "first" :message-id "msg-first"))
          (_first (che-requirement-admit
                   session first-input :model-dispatch-p t)))
     (che-requirement-reset-cache (che-session-id session))
     (let* ((second-input (che-user-input-record
                           session "second" :message-id "msg-second"))
            (second (che-requirement-admit
                     session second-input :model-dispatch-p t)))
       (should (= 2 (che-requirement-intake-sequence second)))))))

(provide 'test-che-requirement)
;;; test-che-requirement.el ends here
