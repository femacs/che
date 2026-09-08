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
  "Queue, append, interrupt, status and local commands stay distinct."
  (let ((queued (chat-requirement-classify
                 :active-run t :send-mode 'queue :model-dispatch-p t))
        (inserted (chat-requirement-classify
                   :active-run t :send-mode 'insert :model-dispatch-p t))
        (interrupted (chat-requirement-classify
                      :active-run t :send-mode 'interrupt
                      :model-dispatch-p t))
        (status (chat-requirement-classify
                 :command-name "status" :model-dispatch-p nil))
        (local (chat-requirement-classify :model-dispatch-p nil)))
    (should (eq 'queue-after-current (plist-get queued :disposition)))
    (should (eq 'scheduled (plist-get queued :status)))
    (should (eq 'merge-current (plist-get inserted :disposition)))
    (should (eq 'preempt (plist-get interrupted :disposition)))
    (should (eq 'immediate (plist-get interrupted :urgency)))
    (should (eq 'status-question (plist-get status :kind)))
    (should (eq 'answer-inline (plist-get status :disposition)))
    (should (eq 'conversation (plist-get local :kind)))
    (should (eq 'no-work (plist-get local :disposition)))))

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
     (dolist (spec '(("initial" insert) ("later" queue)))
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
                       session input :active-run t :send-mode 'insert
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
   (dolist (spec '(("normal one" normal)
                   ("urgent" immediate)
                   ("normal two" normal)
                   ("high" high)))
     (let ((input (chat-user-input-record
                   session (car spec)
                   :message-id (concat "msg-" (replace-regexp-in-string
                                                " " "-" (car spec)))
                   :outcome 'queued)))
       (chat-requirement-admit
        session input :active-run t :send-mode 'queue :model-dispatch-p t
        :urgency (cadr spec))))
   (should (equal '("urgent" "high" "normal one" "normal two")
                  (mapcar #'chat-requirement-intake-title
                          (chat-requirement-pending session))))))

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
