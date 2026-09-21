;;; test-chat-requirement.el --- Requirement admission tests -*- lexical-binding: t; -*-

;;; Code:

(require 'ert)
(require 'test-helper)
(require 'chat-requirement)
(require 'chat-session)
(require 'chat-session-wire)
(require 'chat-user-input)

(defmacro chat-requirement-test--with-session (&rest body)
  "Run BODY with isolated intake and input stores."
  `(chat-test-with-temp-dir
    (let ((chat-user-input--sequences (make-hash-table :test 'equal))
          (chat-requirement--sequences (make-hash-table :test 'equal))
          (chat-session-wire--sequences (make-hash-table :test 'equal))
          (chat-session-wire--sizes (make-hash-table :test 'equal))
          (session (chat-session-create "requirements")))
      ,@body)))

(ert-deftest chat-requirement-classification-follows-explicit-send-semantics ()
  "Queue, Incorporate, interrupt, status and local commands stay distinct."
  (let ((queued (chat-requirement-classify
                 :active-run t :send-mode 'queue :model-dispatch-p t))
        (incorporated (chat-requirement-classify
                       :active-run t :send-mode 'incorporate
                       :model-dispatch-p t))
        (interrupted (chat-requirement-classify
                      :active-run t :send-mode 'interrupt
                      :model-dispatch-p t))
        (status (chat-requirement-classify
                 :command-name "status" :model-dispatch-p nil))
        (local (chat-requirement-classify :model-dispatch-p nil)))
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

(ert-deftest chat-requirement-classification-rejects-policy-overrides ()
  "Callers cannot assign urgency, disposition or class at admission."
  (should-error
   (chat-requirement-classify :model-dispatch-p t :urgency 'immediate))
  (chat-requirement-test--with-session
   (let ((input (chat-user-input-record
                 session "URGENT!!!" :message-id "msg-no-override")))
     (should-error
      (chat-requirement-admit
       session input :model-dispatch-p t :disposition 'preempt)))))

(ert-deftest chat-requirement-wording-never-creates-urgency ()
  "Capitalization, repetition and emotional wording remain normal input."
  (chat-requirement-test--with-session
   (let* ((loud-input
           (chat-user-input-record
            session "URGENT URGENT DO THIS NOW!!!" :message-id "msg-loud"))
          (calm-input
           (chat-user-input-record
            session "Please add this later" :message-id "msg-calm"))
          (loud (chat-requirement-admit
                 session loud-input :active-run t :send-mode 'queue
                 :model-dispatch-p t))
          (calm (chat-requirement-admit
                 session calm-input :active-run t :send-mode 'queue
                 :model-dispatch-p t)))
     (dolist (intake (list loud calm))
       (should (eq 'normal (chat-requirement-intake-urgency intake)))
       (should (eq 'normal-follow-up
                   (chat-requirement-intake-preemption-class intake)))
       (should (eq 'queue-after-current
                   (chat-requirement-intake-disposition intake)))))))

(ert-deftest chat-requirement-deadline-parser-requires-valid-zoned-rfc3339 ()
  "Deadline evidence is absolute and rejects prose, local time and bad dates."
  (should (= (chat-requirement-parse-deadline "2026-09-08T12:00:00+08:00")
             (chat-requirement-parse-deadline "2026-09-08T04:00:00Z")))
  (should-error (chat-requirement-parse-deadline "tomorrow")
                :type 'chat-requirement-invalid)
  (should-error (chat-requirement-parse-deadline "2026-09-08T12:00:00")
                :type 'chat-requirement-invalid)
  (should-error (chat-requirement-parse-deadline "2026-02-30T12:00:00Z")
                :type 'chat-requirement-invalid))

(ert-deftest chat-requirement-deadline-needs-a-bounded-runtime-checkpoint ()
  "A real deadline preempts only when typed runtime evidence proves a miss."
  (let* ((deadline (format-time-string
                    "%Y-%m-%dT%H:%M:%SZ"
                    (seconds-to-time (+ (float-time) 30)) t))
         (deadline-ms (chat-requirement-parse-deadline deadline))
         (urgent
          (chat-requirement-classify
           :active-run t :send-mode 'queue :command-name "deadline"
           :model-dispatch-p t :deadline-text deadline
           :safe-checkpoint
           (list :at-ms (1+ deadline-ms) :basis 'model-timeout
                 :phase 'model-request :task-id "task-current")))
         (early
          (chat-requirement-classify
           :active-run t :send-mode 'queue :command-name "deadline"
           :model-dispatch-p t :deadline-text deadline
           :safe-checkpoint
           (list :at-ms (1- deadline-ms) :basis 'model-timeout
                 :phase 'model-request :task-id "task-current")))
         (unbounded
          (chat-requirement-classify
           :active-run t :send-mode 'queue :command-name "deadline"
           :model-dispatch-p t :deadline-text deadline))
         (wrong-phase
          (chat-requirement-classify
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

(ert-deftest chat-requirement-urgent-deadline-persists-queue-and-blocker-scope ()
  "Urgent work blocks the old task, survives restart and can own the next task."
  (chat-requirement-test--with-session
   (let* ((deadline (format-time-string
                     "%Y-%m-%dT%H:%M:%SZ"
                     (seconds-to-time (+ (float-time) 30)) t))
          (deadline-ms (chat-requirement-parse-deadline deadline))
          (input (chat-user-input-record
                  session (concat "/deadline " deadline " repair")
                  :message-id "msg-deadline" :outcome 'queued))
          (intake
           (chat-requirement-admit
            session input :active-run t :send-mode 'queue
            :command-name "deadline" :model-dispatch-p t
            :deadline-text deadline
            :safe-checkpoint
            (list :at-ms (1+ deadline-ms) :basis 'retry-delay
                  :phase 'retry-wait :task-id "task-old"))))
     (should (equal intake
                    (chat-requirement-blocker-for-task session "task-old")))
     (should (= 1 (length (chat-requirement-scheduled-queue session))))
     (chat-requirement-reset-cache (chat-session-id session))
     (let ((restored (chat-requirement-get
                      session (chat-requirement-intake-id intake))))
       (should (= deadline-ms
                  (chat-requirement-intake-deadline-at-ms restored)))
       (should (eq 'retry-delay
                   (chat-requirement-intake-safe-checkpoint-basis restored)))
       (should (equal "task-old"
                      (chat-requirement-intake-preempted-task-id restored)))
       (setq restored
             (chat-requirement-link-task
              session (chat-requirement-intake-id restored)
              (chat-requirement-intake-revision restored) "task-new"))
       (should-not (chat-requirement-blocker-for-task session "task-new"))
       (should (equal restored
                      (car (chat-requirement-scheduled-queue session))))))))

(ert-deftest chat-requirement-admission-links-ledger-index-and-wire ()
  "One admitted follow-up links every durable projection by identity."
  (chat-requirement-test--with-session
   (let* ((input (chat-user-input-record
                  session "Add the next check" :message-id "msg-a"
                  :outcome 'queued))
          (intake (chat-requirement-admit
                   session input :active-run t :send-mode 'queue
                   :model-dispatch-p t :goal-id "goal-1"
                   :task-id "task-1"))
          (linked (chat-user-input-get
                   session (chat-user-input-entry-id input)))
          (wire (chat-session-wire-read
                 (chat-session-id session) '(requirement-admitted))))
     (should (= 1 (length (chat-requirement-list session))))
     (should (eq 'scheduled (chat-requirement-intake-status intake)))
     (should (equal "goal-1" (chat-requirement-intake-goal-id intake)))
     (should (equal (chat-requirement-intake-id intake)
                    (chat-user-input-entry-intake-id linked)))
     (should (= 2 (chat-user-input-entry-revision linked)))
     (should (= 1 (length wire)))
     (should (equal (chat-requirement-intake-id intake)
                    (alist-get 'intake_id
                               (alist-get 'payload (car wire)))))
     (let ((index (chat-requirement--read-json
                   (chat-requirement--index-file session))))
       (should (= 1 (alist-get 'total index)))
       (should (= 1 (alist-get 'pending index)))))))

(ert-deftest chat-requirement-persistence-has-one-unversioned-shape ()
  "Requirement records and their derived index expose no version envelope."
  (chat-requirement-test--with-session
   (let* ((input (chat-user-input-record
                  session "persist exactly" :message-id "msg-shape"))
          (intake (chat-requirement-admit
                   session input :model-dispatch-p t))
          (record (chat-requirement--to-record intake))
          (index (chat-requirement--read-json
                  (chat-requirement--index-file session))))
     (should-not (assoc 'schemaVersion record))
     (should-not (assoc 'schemaVersion index))
     (should (equal (sort (mapcar #'car record)
                          (lambda (left right)
                            (string< (symbol-name left) (symbol-name right))))
                    (sort (copy-sequence chat-requirement-record-fields)
                          (lambda (left right)
                            (string< (symbol-name left) (symbol-name right)))))))))

(ert-deftest chat-requirement-rejects-versioned-authoritative-records ()
  "A former version envelope is invalid instead of selecting an old reader."
  (chat-requirement-test--with-session
   (let* ((input (chat-user-input-record
                  session "old shape" :message-id "msg-old-shape"))
          (intake (chat-requirement-admit
                   session input :model-dispatch-p t))
          (file (chat-requirement--file session))
          (record (cons '(schemaVersion . 3)
                        (chat-requirement--to-record intake))))
     (with-temp-file file
       (insert (json-encode record) "\n"))
     (should-error (chat-requirement-list session)
                   :type 'chat-requirement-invalid))))

(ert-deftest chat-requirement-only-tolerates-a-torn-final-line ()
  "Malformed complete lines fail closed while a torn tail is ignored."
  (chat-requirement-test--with-session
   (let* ((input (chat-user-input-record
                  session "valid" :message-id "msg-valid"))
          (_intake (chat-requirement-admit
                    session input :model-dispatch-p t))
          (file (chat-requirement--file session)))
     (with-temp-buffer
       (insert-file-contents file)
       (goto-char (point-max))
       (insert "{\"torn\":")
       (write-region nil nil file nil 'silent))
     (should (= 1 (length (chat-requirement-list session))))
     (with-temp-buffer
       (insert-file-contents file)
       (goto-char (point-max))
       (insert "\n")
       (write-region nil nil file nil 'silent))
     (should-error (chat-requirement-list session)
                   :type 'chat-requirement-invalid))))

(ert-deftest chat-requirement-transition-is-cas-guarded-and-terminal ()
  "Only the current revision may transition and terminal state cannot reopen."
  (chat-requirement-test--with-session
   (let* ((input (chat-user-input-record
                  session "queued" :message-id "msg-cas" :outcome 'queued))
          (intake (chat-requirement-admit
                   session input :active-run t :send-mode 'queue
                   :model-dispatch-p t))
          (active (chat-requirement-transition
                   session (chat-requirement-intake-id intake) 1 'active))
          (complete (chat-requirement-transition
                     session (chat-requirement-intake-id intake) 2 'completed
                     :evidence-ids '("evidence-1"))))
     (should (= 3 (chat-requirement-intake-revision complete)))
     (should (equal '("evidence-1")
                    (chat-requirement-intake-evidence-ids complete)))
     (should-error
      (chat-requirement-transition
       session (chat-requirement-intake-id intake) 1 'cancelled)
      :type 'chat-requirement-stale)
     (should-error
      (chat-requirement-transition
       session (chat-requirement-intake-id intake) 3 'active)
      :type 'chat-requirement-invalid-transition)
     (should (eq 'active (chat-requirement-intake-status active)))
     (should-not (chat-requirement-pending session))
     (let ((index (chat-requirement--read-json
                   (chat-requirement--index-file session))))
       (should (= 1 (alist-get 'total index)))
       (should (= 0 (alist-get 'pending index)))))))

(ert-deftest chat-requirement-task-link-is-cas-guarded-and-immutable ()
  "A requirement acquires one durable task owner before execution."
  (chat-requirement-test--with-session
   (let* ((input (chat-user-input-record
                  session "run it" :message-id "msg-task" :outcome 'recorded))
          (intake (chat-requirement-admit
                   session input :active-run nil :model-dispatch-p t))
          (linked (chat-requirement-link-task
                   session (chat-requirement-intake-id intake) 1 "task-a")))
     (should (= 2 (chat-requirement-intake-revision linked)))
     (should (equal "task-a" (chat-requirement-intake-task-id linked)))
     (should (equal linked
                    (chat-requirement-link-task
                     session (chat-requirement-intake-id intake) 2 "task-a")))
     (should-error
      (chat-requirement-link-task
       session (chat-requirement-intake-id intake) 1 "task-a")
      :type 'chat-requirement-stale)
     (should-error
      (chat-requirement-link-task
       session (chat-requirement-intake-id intake) 2 "task-b")
      :type 'chat-requirement-invalid))))

(ert-deftest chat-requirement-settles-every-intake-owned-by-task ()
  "Task closeout reconciles initial and later admitted requirements together."
  (chat-requirement-test--with-session
   (let (ids)
     (dolist (spec '(("initial" incorporate) ("later" queue)))
       (let* ((input (chat-user-input-record
                      session (car spec)
                      :message-id (format "msg-%s" (car spec))
                      :task-id "task-a"))
              (intake (chat-requirement-admit
                       session input :active-run t :send-mode (cadr spec)
                       :model-dispatch-p t :task-id "task-a")))
         (push (chat-requirement-intake-id intake) ids)))
     (let ((settled
            (chat-requirement-settle-task
             session "task-a" 'completed "task completed")))
       (should (= 2 (length settled)))
       (should (seq-every-p
                (lambda (intake)
                  (eq 'completed (chat-requirement-intake-status intake)))
                settled)))
     (let ((replayed
            (chat-requirement-settle-task
             session "task-a" 'completed "task completed")))
       (should (= 2 (length replayed)))
       (should (seq-every-p
                (lambda (intake)
                  (= 2 (chat-requirement-intake-revision intake)))
                replayed))))))

(ert-deftest chat-requirement-task-settlement-preflights-all-intakes ()
  "A terminal conflict prevents any other intake from being half-settled."
  (chat-requirement-test--with-session
   (let (first second)
     (dolist (name '("first" "second"))
       (let* ((input (chat-user-input-record
                      session name :message-id (format "msg-%s" name)
                      :task-id "task-b"))
              (intake (chat-requirement-admit
                       session input :active-run t :send-mode 'incorporate
                       :model-dispatch-p t :task-id "task-b")))
         (if first (setq second intake) (setq first intake))))
     (chat-requirement-transition
      session (chat-requirement-intake-id first) 1 'rejected)
     (should-error
      (chat-requirement-settle-task
       session "task-b" 'completed "must fail")
      :type 'chat-requirement-invalid-transition)
     (should (eq 'active
                 (chat-requirement-intake-status
                  (chat-requirement-get
                   session (chat-requirement-intake-id second))))))))

(ert-deftest chat-requirement-pending-orders-urgency-then-age ()
  "Urgency wins and equal urgency retains arrival order without starvation."
  (chat-requirement-test--with-session
   (let (intakes)
     (dolist (spec '(("normal one" "task-normal-1")
                     ("urgent" "task-urgent")
                     ("normal two" "task-normal-2")
                     ("high" "task-high")))
       (let ((input (chat-user-input-record
                     session (car spec)
                     :message-id (concat "msg-" (replace-regexp-in-string
                                                  " " "-" (car spec)))
                     :task-id (cadr spec) :outcome 'queued)))
         (push (chat-requirement-admit
                session input :active-run t :send-mode 'queue
                :model-dispatch-p t :task-id (cadr spec))
               intakes)))
     (setq intakes (nreverse intakes))
     (chat-session-wire-record
      (chat-session-id session) 'workspace-release-refused
      '((message . "runtime failure"))
      '((event_id . "event-urgent") (agent_task_id . "task-urgent")))
     (let ((urgent (nth 1 intakes))
           (high (nth 3 intakes)))
       (chat-requirement-confirm-preemption
        session (chat-requirement-intake-id urgent)
        (chat-requirement-intake-revision urgent)
        'critical-runtime "continuing risks data loss"
        :risk-category 'irreversible-data-loss
        :evidence-ids '("event-urgent"))
       (chat-requirement-confirm-preemption
        session (chat-requirement-intake-id high)
        (chat-requirement-intake-revision high)
        'blocking-correction "the accepted target is wrong"
        :risk-category 'target :conflict-ids '("task-high"))))
   (should (equal '("urgent" "high" "normal one" "normal two")
                  (mapcar #'chat-requirement-intake-title
                          (chat-requirement-pending session))))))

(ert-deftest chat-requirement-critical-runtime-needs-current-task-evidence ()
  "Critical runtime policy rejects missing, foreign-session and foreign-task facts."
  (chat-requirement-test--with-session
   (let* ((input (chat-user-input-record
                  session "continue" :message-id "msg-critical"
                  :task-id "task-critical"))
          (intake (chat-requirement-admit
                   session input :active-run t :send-mode 'incorporate
                   :model-dispatch-p t :task-id "task-critical"))
          (foreign (chat-session-create "foreign")))
     (chat-session-wire-record
      (chat-session-id foreign) 'error nil
      '((event_id . "event-foreign-session")
        (agent_task_id . "task-critical")))
     (chat-session-wire-record
      (chat-session-id session) 'error nil
      '((event_id . "event-foreign-task")
        (agent_task_id . "task-other")))
     (chat-session-wire-record
      (chat-session-id session) 'error nil
      '((event_id . "event-untyped-error")
        (agent_task_id . "task-critical")))
     (dolist (evidence '(nil ("event-foreign-session")
                            ("event-foreign-task")
                            ("event-untyped-error")))
       (should-error
        (chat-requirement-confirm-preemption
         session (chat-requirement-intake-id intake) 1
         'critical-runtime "unsafe continuation"
         :risk-category 'security :evidence-ids evidence)
        :type 'chat-requirement-invalid)))))

(ert-deftest chat-requirement-critical-runtime-persists-and-replays ()
  "Valid critical evidence creates one restart-safe idempotent blocker."
  (chat-requirement-test--with-session
   (let* ((input (chat-user-input-record
                  session "continue" :message-id "msg-critical-ok"
                  :task-id "task-critical"))
          (intake (chat-requirement-admit
                   session input :active-run t :send-mode 'incorporate
                   :model-dispatch-p t :task-id "task-critical")))
     (chat-session-wire-record
      (chat-session-id session) 'workspace-merge-conflicted nil
      '((event_id . "event-critical")
        (agent_task_id . "task-critical")))
     (let* ((confirmed
             (chat-requirement-confirm-preemption
              session (chat-requirement-intake-id intake) 1
              'critical-runtime "merge conflict risks invalid writes"
              :risk-category 'destructive-write
              :evidence-ids '("event-critical")))
            (replayed
             (chat-requirement-confirm-preemption
              session (chat-requirement-intake-id intake) 1
              'critical-runtime "merge conflict risks invalid writes"
              :risk-category 'destructive-write
              :evidence-ids '("event-critical"))))
       (should (= 2 (chat-requirement-intake-revision confirmed)))
       (should (equal confirmed replayed))
       (chat-requirement-reset-cache (chat-session-id session))
       (let ((restored (chat-requirement-blocker-for-task
                        session "task-critical")))
         (should (eq 'critical-runtime
                     (chat-requirement-intake-preemption-class restored)))
         (should (eq 'preempt
                     (chat-requirement-intake-disposition restored))))))))

(ert-deftest chat-requirement-blocking-correction-needs-governed-conflict ()
  "A design correction must name the current task, plan or Goal scope."
  (chat-requirement-test--with-session
   (let* ((input (chat-user-input-record
                  session "the design is wrong" :message-id "msg-correction"
                  :task-id "task-c" :plan-id "plan-c"))
          (intake (chat-requirement-admit
                   session input :active-run t :send-mode 'incorporate
                   :model-dispatch-p t :task-id "task-c" :plan-id "plan-c")))
     (should-error
      (chat-requirement-confirm-preemption
       session (chat-requirement-intake-id intake) 1
       'blocking-correction "wrong repository target"
       :risk-category 'repository :conflict-ids '("unrelated"))
      :type 'chat-requirement-invalid)
     (let ((confirmed
            (chat-requirement-confirm-preemption
             session (chat-requirement-intake-id intake) 1
             'blocking-correction "wrong repository target"
             :risk-category 'repository :conflict-ids '("plan-c"))))
       (should (eq 'high (chat-requirement-intake-urgency confirmed)))
       (should (eq 'block-current
                   (chat-requirement-intake-disposition confirmed)))
       (should (eq 'agent-proposal-confirmed
                   (chat-requirement-intake-classifier-source confirmed)))
       (should (equal confirmed
                      (chat-requirement-blocker-for-task session "task-c")))
       (should-not (chat-requirement-blocker-for-task session "task-other"))))))

(ert-deftest chat-requirement-projection-is-bounded-to-three-titles ()
  "The resident projection carries a count, blocker and at most three rows."
  (chat-requirement-test--with-session
   (dotimes (index 5)
     (let ((input (chat-user-input-record
                   session (format "requirement %d" index)
                   :message-id (format "msg-p-%d" index)
                   :outcome 'queued)))
       (chat-requirement-admit
        session input :active-run t :send-mode 'queue :model-dispatch-p t)))
   (let ((projection (chat-requirement-projection session)))
     (should (= 5 (plist-get projection :pending-count)))
     (should (= 3 (length (plist-get projection :next))))
     (should-not (plist-get projection :immediate-blocker)))))

(ert-deftest chat-requirement-restart-recovers-next-sequence ()
  "A fresh in-memory cache continues after durable intake history."
  (chat-requirement-test--with-session
   (let* ((first-input (chat-user-input-record
                        session "first" :message-id "msg-first"))
          (_first (chat-requirement-admit
                   session first-input :model-dispatch-p t)))
     (chat-requirement-reset-cache (chat-session-id session))
     (let* ((second-input (chat-user-input-record
                           session "second" :message-id "msg-second"))
            (second (chat-requirement-admit
                     session second-input :model-dispatch-p t)))
       (should (= 2 (chat-requirement-intake-sequence second)))))))

(provide 'test-chat-requirement)
;;; test-chat-requirement.el ends here
