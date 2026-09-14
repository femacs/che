;;; test-chat-task.el --- Durable task contract tests -*- lexical-binding: t -*-

(require 'ert)
(require 'test-helper)
(require 'chat-task)

(defmacro chat-task-test--isolated (&rest body)
  "Run BODY with an isolated durable task registry."
  `(chat-test-with-temp-dir
    (let ((chat-task-directory temp-dir)
          (chat-task--registry (make-hash-table :test 'equal))
          (chat-task--loaded-p t)
          (chat-task--scheduling-p nil)
          (chat-task-auto-save t)
          (chat-task-max-parallel 4)
          (chat-event-observer-functions nil)
          (chat-event-blocker-functions nil))
      ,@body)))

(defun chat-task-test--task (id &rest fields)
  "Return queued test task ID with FIELDS."
  (apply #'chat-task-create :id id :kind 'test :title id fields))

(ert-deftest chat-task-terminal-state-is-idempotent-and-exclusive ()
  "One task emits one terminal state and cannot change its ending."
  (chat-task-test--isolated
   (let ((task (chat-task-register (chat-task-test--task "one"))))
     (chat-task-transition task 'running)
     (chat-task-transition task 'completed :result "done")
     (should (eq (chat-task-status task) 'completed))
     (should (eq (chat-task-status
                  (chat-task-transition task 'completed :result "done"))
                 'completed))
     (should-error (chat-task-transition task 'failed :error "late")
                   :type 'chat-task-terminal-conflict))))

(ert-deftest chat-task-same-state-checkpoint-is-an-observable-update ()
  "Updating live task data advances its timestamp and emits an update."
  (chat-task-test--isolated
   (let ((task (chat-task-register (chat-task-test--task "updating")))
         events)
     (chat-task-transition task 'running)
     (setf (chat-task-updated-at task) "before")
     (chat-event-add-observer (lambda (event) (push event events)))
     (chat-task-transition task 'running
                           :checkpoint '((stepIndex . 2)))
     (should-not (equal (chat-task-updated-at task) "before"))
     (should (equal (chat-task-checkpoint task) '((stepIndex . 2))))
     (should (equal (mapcar #'chat-event-type events) '(task-updated))))))

(ert-deftest chat-task-cancellation-token-runs-callbacks-once ()
  "Cancellation callbacks observe one stable reason exactly once."
  (let ((token (chat-cancellation-token-create :id "token"))
        calls)
    (chat-cancellation-token-add-callback
     token (lambda (reason) (push reason calls)))
    (chat-cancellation-token-cancel token "stop")
    (chat-cancellation-token-cancel token "again")
    (should (equal calls '("stop")))
    (should (equal (chat-cancellation-token-reason token) "stop"))))

(ert-deftest chat-task-scheduler-parallelizes-reads-and-serializes-writes ()
  "Resource conflicts hold writers while independent readers can run."
  (chat-task-test--isolated
   (let ((callbacks (make-hash-table :test 'equal))
         started)
     (dolist (entry '(("read-a" read) ("read-b" read) ("write" write)))
       (chat-task-submit
        (chat-task-test--task
         (car entry)
         :resources (list (list :key "repo" :mode (cadr entry))))
        (lambda (task complete _fail _attention)
          (push (chat-task-id task) started)
          (puthash (chat-task-id task) complete callbacks)
          :async)))
     (should (equal (sort (copy-sequence started) #'string<)
                    '("read-a" "read-b")))
     (should (eq (chat-task-status (chat-task-get "write")) 'queued))
     (funcall (gethash "read-a" callbacks) "a")
     (should (eq (chat-task-status (chat-task-get "write")) 'queued))
     (funcall (gethash "read-b" callbacks) "b")
     (should (eq (chat-task-status (chat-task-get "write")) 'running)))))

(ert-deftest chat-task-waiting-releases-a-slot-and-resumes-same-attempt ()
  "A suspended continuation is not running work or a fresh attempt."
  (chat-task-test--isolated
   (let ((chat-task-max-parallel 1)
         callbacks)
     (dolist (id '("first" "second"))
       (chat-task-submit
        (chat-task-test--task id)
        (lambda (task complete _fail _attention)
          (push (cons (chat-task-id task) complete) callbacks)
          :async)))
     (let ((first (chat-task-get "first"))
           (second (chat-task-get "second")))
       (should (eq (chat-task-status first) 'running))
       (should (eq (chat-task-status second) 'queued))
       (chat-task-transition first 'waiting :checkpoint '((timerId . "t")))
       (should (eq (chat-task-status second) 'running))
       (should (= (chat-task-attempt first) 1))
       (chat-task-transition first 'running :checkpoint nil)
       (should (= (chat-task-attempt first) 1))))))

(ert-deftest chat-task-waiting-round-trips-without-false-interruption ()
  "A durable waiter remains waiting because no live process was lost."
  (chat-task-test--isolated
   (let ((task (chat-task-register (chat-task-test--task "waiting"))))
     (chat-task-transition task 'running)
     (chat-task-transition task 'waiting :checkpoint '((timerId . "t")))
     (setq chat-task--registry (make-hash-table :test 'equal)
           chat-task--loaded-p nil)
     (chat-task-load)
     (let ((loaded (chat-task-get "waiting")))
       (should (eq (chat-task-status loaded) 'waiting))
       (should (equal (chat-task-checkpoint loaded) '((timerId . "t"))))))))

(ert-deftest chat-task-parent-cancellation-cascades-by-policy ()
  "Cancel policy reaches active children and stays idempotent."
  (chat-task-test--isolated
   (let ((parent (chat-task-register
                  (chat-task-test--task "parent" :child-policy 'cancel))))
     (chat-task-register
      (chat-task-test--task "child" :parent-id "parent"))
     (chat-task-cancel "parent" "stop tree")
     (should (eq (chat-task-status parent) 'cancelled))
     (should (eq (chat-task-status (chat-task-get "child")) 'cancelled))
     (should (eq (chat-task-status (chat-task-cancel "parent")) 'cancelled)))))

(ert-deftest chat-task-round-trip-marks-stale-running-work-partial ()
  "Durable loading keeps intent but never resurrects a live runner."
  (chat-task-test--isolated
   (let ((task (chat-task-register (chat-task-test--task "durable"))))
     (chat-task-transition task 'running)
     (setq chat-task--registry (make-hash-table :test 'equal)
           chat-task--loaded-p nil)
     (chat-task-load)
     (let ((loaded (chat-task-get "durable")))
       (should (eq (chat-task-status loaded) 'partial))
       (should (string-match-p "Runtime owner was lost"
                               (chat-task-error loaded)))
       (should-not (chat-task-runner loaded))
       (let ((file (expand-file-name "tasks.json" temp-dir)))
         (should (file-exists-p file))
         (with-temp-buffer
           (insert-file-contents file)
           (should (string-match-p "\"status\":\"partial\""
                                   (buffer-string)))))))))

(ert-deftest chat-task-round-trip-parks-attachable-running-work ()
  "Durable loading parks attachable work until its runtime is rebuilt."
  (chat-task-test--isolated
   (let ((task
          (chat-task-register
           (chat-task-test--task
            "attachable"
            :metadata '((restartPolicy . "attach"))))))
     (chat-task-transition task 'running)
     (setq chat-task--registry (make-hash-table :test 'equal)
           chat-task--loaded-p nil)
     (chat-task-load)
     (let ((loaded (chat-task-get "attachable")))
       (should (eq (chat-task-status loaded) 'needs-attention))
       (should (string-match-p "attachment is required"
                               (chat-task-error loaded)))
       (should-not (chat-task-ended-at loaded))
       (should-not (chat-task-runner loaded))
       (with-temp-buffer
         (insert-file-contents (expand-file-name "tasks.json" temp-dir))
         (should (string-match-p "\"status\":\"needs-attention\""
                                 (buffer-string))))))))

(ert-deftest chat-task-rejects-duplicate-restart-policy-owners ()
  "Symbol and string spellings cannot create two restart-policy owners."
  (chat-task-test--isolated
   (should-error
    (chat-task-register
     (chat-task-test--task
      "duplicate-restart-policy"
      :metadata '((restartPolicy . "attach")
                  ("restartPolicy" . "attach")))))))

(ert-deftest chat-task-round-trip-marks-interrupted-closeout-partial ()
  "A persisted closing task exposes owner loss without claiming completion."
  (chat-task-test--isolated
   (let ((task (chat-task-register (chat-task-test--task "closing"))))
     (chat-task-transition task 'running)
     (chat-task-transition task 'closing)
     (setq chat-task--registry (make-hash-table :test 'equal)
           chat-task--loaded-p nil)
     (chat-task-load)
     (let ((loaded (chat-task-get "closing")))
       (should (eq (chat-task-status loaded) 'partial))
       (should (string-match-p "composed closeout"
                               (chat-task-error loaded)))))))

(ert-deftest chat-task-queued-task-can-fail-during-initialization ()
  "Initialization failure reaches a truthful terminal state."
  (chat-task-test--isolated
   (let ((task (chat-task-register (chat-task-test--task "init-failure"))))
     (chat-task-transition task 'failed :error "closeout declaration failed")
     (should (eq (chat-task-status task) 'failed))
     (should (equal (chat-task-error task) "closeout declaration failed")))))

(ert-deftest chat-task-discards-invalid-rebuildable-registry ()
  "Invalid task registries are discarded without parsing their contents."
  (chat-task-test--isolated
   (let ((file (expand-file-name "tasks.json" temp-dir)))
     (with-temp-file file
       (insert "{\"obsoleteField\":true,\"tasks\":[]}"))
     (setq chat-task--loaded-p nil)
     (should (= 0 (chat-task-load)))
     (should-not (file-exists-p file)))))

(ert-deftest chat-task-persisted-record-requires-exact-values ()
  "The unversioned task record never fills missing or obsolete values."
  (let ((record (chat-task--to-json (chat-task-test--task "exact"))))
    (dolist (mutation '((kind . nil)
                        (status . "ready")
                        (attempt . nil)
                        (priority . nil)
                        (childPolicy . nil)))
      (let ((invalid (copy-tree record)))
        (setf (alist-get (car mutation) invalid) (cdr mutation))
        (should-error (chat-task--from-json invalid))))
    (let ((invalid (copy-tree record)))
      (setf (alist-get 'resources invalid)
            '(((key . "repo") (mode . nil))))
      (should-error (chat-task--from-json invalid)))))

(ert-deftest chat-task-invalid-record-discards-whole-registry ()
  "One malformed task cannot leave a partially loaded registry behind."
  (chat-task-test--isolated
   (let* ((file (expand-file-name "tasks.json" temp-dir))
          (valid (chat-task--to-json (chat-task-test--task "valid")))
          (invalid (chat-task--to-json (chat-task-test--task "invalid"))))
     (setf (alist-get 'childPolicy invalid) nil)
     (with-temp-file file
       (insert (json-encode `((tasks . ,(vector valid invalid))))))
     (setq chat-task--loaded-p nil)
     (should (= 0 (chat-task-load)))
     (should (= 0 (hash-table-count chat-task--registry)))
     (should-not (file-exists-p file)))))

(provide 'test-chat-task)
;;; test-chat-task.el ends here
