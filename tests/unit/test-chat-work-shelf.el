;;; test-chat-work-shelf.el --- Work-shelf provider tests -*- lexical-binding: t -*-

(require 'ert)
(require 'test-helper)
(require 'chat-requirement)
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

(provide 'test-chat-work-shelf)
;;; test-chat-work-shelf.el ends here
