;;; test-che-task.el --- Durable task contract tests -*- lexical-binding: t -*-

(require 'ert)
(require 'test-helper)
(require 'che-task)

(defmacro che-task-test--isolated (&rest body)
  "Run BODY with an isolated durable task registry."
  `(che-test-with-temp-dir
    (let ((che-task-directory temp-dir)
          (che-task--registry (make-hash-table :test 'equal))
          (che-task--loaded-p t)
          (che-task--scheduling-p nil)
          (che-task-auto-save t)
          (che-task-max-parallel 4)
          (che-event-observer-functions nil)
          (che-event-blocker-functions nil))
      ,@body)))

(defun che-task-test--task (id &rest fields)
  "Return queued test task ID with FIELDS."
  (apply #'che-task-create :id id :kind 'test :title id fields))

(ert-deftest che-task-terminal-state-is-idempotent-and-exclusive ()
  "One task emits one terminal state and cannot change its ending."
  (che-task-test--isolated
   (let ((task (che-task-register (che-task-test--task "one"))))
     (che-task-transition task 'running)
     (che-task-transition task 'completed :result "done")
     (should (eq (che-task-status task) 'completed))
     (should (eq (che-task-status
                  (che-task-transition task 'completed :result "done"))
                 'completed))
     (should-error (che-task-transition task 'failed :error "late")
                   :type 'che-task-terminal-conflict))))

(ert-deftest che-task-same-state-checkpoint-is-an-observable-update ()
  "Updating live task data advances its timestamp and emits an update."
  (che-task-test--isolated
   (let ((task (che-task-register (che-task-test--task "updating")))
         events)
     (che-task-transition task 'running)
     (setf (che-task-updated-at task) "before")
     (che-event-add-observer (lambda (event) (push event events)))
     (che-task-transition task 'running
                           :checkpoint '((stepIndex . 2)))
     (should-not (equal (che-task-updated-at task) "before"))
     (should (equal (che-task-checkpoint task) '((stepIndex . 2))))
     (should (equal (mapcar #'che-event-type events) '(task-updated))))))

(ert-deftest che-task-cancellation-token-runs-callbacks-once ()
  "Cancellation callbacks observe one stable reason exactly once."
  (let ((token (che-cancellation-token-create :id "token"))
        calls)
    (che-cancellation-token-add-callback
     token (lambda (reason) (push reason calls)))
    (che-cancellation-token-cancel token "stop")
    (che-cancellation-token-cancel token "again")
    (should (equal calls '("stop")))
    (should (equal (che-cancellation-token-reason token) "stop"))))

(ert-deftest che-task-scheduler-parallelizes-reads-and-serializes-writes ()
  "Resource conflicts hold writers while independent readers can run."
  (che-task-test--isolated
   (let ((callbacks (make-hash-table :test 'equal))
         started)
     (dolist (entry '(("read-a" read) ("read-b" read) ("write" write)))
       (che-task-submit
        (che-task-test--task
         (car entry)
         :resources (list (list :key "repo" :mode (cadr entry))))
        (lambda (task complete _fail _attention)
          (push (che-task-id task) started)
          (puthash (che-task-id task) complete callbacks)
          :async)))
     (should (equal (sort (copy-sequence started) #'string<)
                    '("read-a" "read-b")))
     (should (eq (che-task-status (che-task-get "write")) 'queued))
     (funcall (gethash "read-a" callbacks) "a")
     (should (eq (che-task-status (che-task-get "write")) 'queued))
     (funcall (gethash "read-b" callbacks) "b")
     (should (eq (che-task-status (che-task-get "write")) 'running)))))

(ert-deftest che-task-waiting-releases-a-slot-and-resumes-same-attempt ()
  "A suspended continuation is not running work or a fresh attempt."
  (che-task-test--isolated
   (let ((che-task-max-parallel 1)
         callbacks)
     (dolist (id '("first" "second"))
       (che-task-submit
        (che-task-test--task id)
        (lambda (task complete _fail _attention)
          (push (cons (che-task-id task) complete) callbacks)
          :async)))
     (let ((first (che-task-get "first"))
           (second (che-task-get "second")))
       (should (eq (che-task-status first) 'running))
       (should (eq (che-task-status second) 'queued))
       (che-task-transition first 'waiting :checkpoint '((timerId . "t")))
       (should (eq (che-task-status second) 'running))
       (should (= (che-task-attempt first) 1))
       (che-task-transition first 'running :checkpoint nil)
       (should (= (che-task-attempt first) 1))))))

(ert-deftest che-task-waiting-round-trips-without-false-interruption ()
  "A durable waiter remains waiting because no live process was lost."
  (che-task-test--isolated
   (let ((task (che-task-register (che-task-test--task "waiting"))))
     (che-task-transition task 'running)
     (che-task-transition task 'waiting :checkpoint '((timerId . "t")))
     (setq che-task--registry (make-hash-table :test 'equal)
           che-task--loaded-p nil)
     (che-task-load)
     (let ((loaded (che-task-get "waiting")))
       (should (eq (che-task-status loaded) 'waiting))
       (should (equal (che-task-checkpoint loaded) '((timerId . "t"))))))))

(ert-deftest che-task-parent-cancellation-cascades-by-policy ()
  "Cancel policy reaches active children and stays idempotent."
  (che-task-test--isolated
   (let ((parent (che-task-register
                  (che-task-test--task "parent" :child-policy 'cancel))))
     (che-task-register
      (che-task-test--task "child" :parent-id "parent"))
     (che-task-cancel "parent" "stop tree")
     (should (eq (che-task-status parent) 'cancelled))
     (should (eq (che-task-status (che-task-get "child")) 'cancelled))
     (should (eq (che-task-status (che-task-cancel "parent")) 'cancelled)))))

(ert-deftest che-task-round-trip-marks-stale-running-work-partial ()
  "Durable loading keeps intent but never resurrects a live runner."
  (che-task-test--isolated
   (let ((task (che-task-register (che-task-test--task "durable"))))
     (che-task-transition task 'running)
     (setq che-task--registry (make-hash-table :test 'equal)
           che-task--loaded-p nil)
     (che-task-load)
     (let ((loaded (che-task-get "durable")))
       (should (eq (che-task-status loaded) 'partial))
       (should (string-match-p "Runtime owner was lost"
                               (che-task-error loaded)))
       (should-not (che-task-runner loaded))
       (let ((file (expand-file-name "tasks.json" temp-dir)))
         (should (file-exists-p file))
         (with-temp-buffer
           (insert-file-contents file)
           (should (string-match-p "\"status\":\"partial\""
                                   (buffer-string)))))))))

(ert-deftest che-task-round-trip-parks-attachable-running-work ()
  "Durable loading parks attachable work until its runtime is rebuilt."
  (che-task-test--isolated
   (let ((task
          (che-task-register
           (che-task-test--task
            "attachable"
            :metadata '((restartPolicy . "attach"))))))
     (che-task-transition task 'running)
     (setq che-task--registry (make-hash-table :test 'equal)
           che-task--loaded-p nil)
     (che-task-load)
     (let ((loaded (che-task-get "attachable")))
       (should (eq (che-task-status loaded) 'needs-attention))
       (should (string-match-p "attachment is required"
                               (che-task-error loaded)))
       (should-not (che-task-ended-at loaded))
       (should-not (che-task-runner loaded))
       (with-temp-buffer
         (insert-file-contents (expand-file-name "tasks.json" temp-dir))
         (should (string-match-p "\"status\":\"needs-attention\""
                                 (buffer-string))))))))

(ert-deftest che-task-rejects-duplicate-restart-policy-owners ()
  "Symbol and string spellings cannot create two restart-policy owners."
  (che-task-test--isolated
   (should-error
    (che-task-register
     (che-task-test--task
      "duplicate-restart-policy"
      :metadata '((restartPolicy . "attach")
                  ("restartPolicy" . "attach")))))))

(ert-deftest che-task-round-trip-marks-interrupted-closeout-partial ()
  "A persisted closing task exposes owner loss without claiming completion."
  (che-task-test--isolated
   (let ((task (che-task-register (che-task-test--task "closing"))))
     (che-task-transition task 'running)
     (che-task-transition task 'closing)
     (setq che-task--registry (make-hash-table :test 'equal)
           che-task--loaded-p nil)
     (che-task-load)
     (let ((loaded (che-task-get "closing")))
       (should (eq (che-task-status loaded) 'partial))
       (should (string-match-p "composed closeout"
                               (che-task-error loaded)))))))

(ert-deftest che-task-queued-task-can-fail-during-initialization ()
  "Initialization failure reaches a truthful terminal state."
  (che-task-test--isolated
   (let ((task (che-task-register (che-task-test--task "init-failure"))))
     (che-task-transition task 'failed :error "closeout declaration failed")
     (should (eq (che-task-status task) 'failed))
     (should (equal (che-task-error task) "closeout declaration failed")))))

(ert-deftest che-task-discards-invalid-rebuildable-registry ()
  "Invalid task registries are discarded without parsing their contents."
  (che-task-test--isolated
   (let ((file (expand-file-name "tasks.json" temp-dir)))
     (with-temp-file file
       (insert "{\"obsoleteField\":true,\"tasks\":[]}"))
     (setq che-task--loaded-p nil)
     (should (= 0 (che-task-load)))
     (should-not (file-exists-p file)))))

(ert-deftest che-task-persisted-record-requires-exact-values ()
  "The unversioned task record never fills missing or obsolete values."
  (let ((record (che-task--to-json (che-task-test--task "exact"))))
    (dolist (mutation '((kind . nil)
                        (status . "ready")
                        (attempt . nil)
                        (priority . nil)
                        (childPolicy . nil)))
      (let ((invalid (copy-tree record)))
        (setf (alist-get (car mutation) invalid) (cdr mutation))
        (should-error (che-task--from-json invalid))))
    (let ((invalid (copy-tree record)))
      (setf (alist-get 'resources invalid)
            '(((key . "repo") (mode . nil))))
      (should-error (che-task--from-json invalid)))))

(ert-deftest che-task-invalid-record-discards-whole-registry ()
  "One malformed task cannot leave a partially loaded registry behind."
  (che-task-test--isolated
   (let* ((file (expand-file-name "tasks.json" temp-dir))
          (valid (che-task--to-json (che-task-test--task "valid")))
          (invalid (che-task--to-json (che-task-test--task "invalid"))))
     (setf (alist-get 'childPolicy invalid) nil)
     (with-temp-file file
       (insert (json-encode `((tasks . ,(vector valid invalid))))))
     (setq che-task--loaded-p nil)
     (should (= 0 (che-task-load)))
     (should (= 0 (hash-table-count che-task--registry)))
     (should-not (file-exists-p file)))))


(ert-deftest che-task-async-completion-publishes-explicit-session-owner ()
  "Detached callbacks preserve checkpoint ownership without journal replay."
  (che-task-test--isolated
   (let* ((owner (make-che-session :id "async-owner"))
          (foreign (make-che-session :id "foreign"))
          (task (che-task-test--task "async-owned" :session-id "async-owner"))
          complete fail observed)
     (che-event-add-observer
      (lambda (event)
        (when (eq (che-event-type event) 'task-ended)
          (push (che-event-live-session event) observed))))
     (che-task-submit task
                      (lambda (_task done failed _attention)
                        (setq complete done fail failed) :async))
     (let ((che-tool-caller-current-session foreign))
       (should-error (funcall complete "wrong" foreign))
       (should (eq (che-task-status task) 'running))
       (funcall complete "done" owner)
       (funcall fail "late" foreign))
     (should (equal observed (list owner)))
     (should (equal (che-task-result task) "done"))
     (should-not (che-event-live-session
                  (che-event-create :type 'task-ended :session-id "async-owner"))))))

(ert-deftest che-task-cancel-scopes-live-owner-across-mixed-session-children ()
  "Tree cancellation publishes the owner only for matching Session identities."
  (che-task-test--isolated
   (let* ((owner (make-che-session :id "owner"))
          (foreign (make-che-session :id "foreign"))
          (parent (che-task-register
                   (che-task-test--task "parent" :session-id "owner")))
          (same (che-task-register
                 (che-task-test--task "same" :session-id "owner" :parent-id "parent")))
          (other (che-task-register
                  (che-task-test--task "other" :session-id "other" :parent-id "parent")))
          observed)
     (che-event-add-observer
      (lambda (event)
        (when (eq (che-event-type event) 'task-ended)
          (push (cons (che-event-task-id event) (che-event-live-session event)) observed))))
     (should-error (che-task-cancel "parent" "wrong" foreign))
     (should (cl-every (lambda (task) (eq (che-task-status task) 'queued))
                       (list parent same other)))
     (che-task-cancel "parent" "stop" owner)
     (should (eq (cdr (assoc "parent" observed)) owner))
     (should (eq (cdr (assoc "same" observed)) owner))
     (should (assoc "other" observed))
     (should-not (cdr (assoc "other" observed)))
     (che-task-cancel "parent" "duplicate" owner)
     (should (= (length observed) 3)))))


(ert-deftest che-task-resumed-admission-rejects-stale-runner-callbacks ()
  "Old completion, failure and attention cannot mutate a resumed admission."
  (che-task-test--isolated
   (let (calls events)
     (che-event-add-observer (lambda (event) (push event events)))
     (let ((task (che-task-submit
                  (che-task-test--task "resumed")
                  (lambda (_task complete fail attention)
                    (push (list complete fail attention) calls) :async))))
       (let ((old (car calls)))
         (funcall (nth 2 old) 'needs-attention '((reason . "pause")))
         (che-task-resume "resumed")
         (should (= (length calls) 2))
         (should (= (che-task-attempt task) 2))
         (funcall (nth 0 old) "stale success")
         (funcall (nth 1 old) "stale failure")
         (funcall (nth 2 old) 'needs-attention '((reason . "stale pause")))
         (should (eq (che-task-status task) 'running))
         (should-not (che-task-result task))
         (should-not (che-task-error task))
         (should-not (che-task-checkpoint task))
         (funcall (caar calls) "current success")
         (should (eq (che-task-status task) 'completed))
         (should (equal (che-task-result task) "current success"))
         (should (= (length (seq-filter (lambda (event) (eq (che-event-type event) 'task-ended)) events)) 1)))))))

(ert-deftest che-task-replaced-registry-object-rejects-old-runner-callback ()
  "A same-ID replacement cannot be completed or announced by its predecessor."
  (che-task-test--isolated
   (let (old-complete new-complete events)
     (che-event-add-observer (lambda (event) (push event events)))
     (let* ((old (che-task-submit (che-task-test--task "replaced")
                                  (lambda (_task complete _fail _attention)
                                    (setq old-complete complete) :async)))
            (new (che-task-test--task "replaced")))
       (che-task-transition old 'needs-attention)
       (setf (che-task-runner new)
             (lambda (_task complete _fail _attention) (setq new-complete complete) :async))
       (che-task-register new t)
       (che-task-schedule)
       ;; An obsolete transport can still hold and change its old object locally.
       (setf (che-task-status old) 'running)
       (let ((before (length events)))
         (funcall old-complete "obsolete result")
         (should (= before (length events))))
       (should (eq (che-task-get "replaced") new))
       (should (eq (che-task-status new) 'running))
       (should-not (che-task-result new))
       (funcall new-complete "new result")
       (should (equal (che-task-result new) "new result"))))))

(ert-deftest che-task-duplicate-submission-preserves-running-owner ()
  "Rejecting the same live object must not queue it again or replace its adapter."
  (che-task-test--isolated
   (let ((starts 0) (duplicates 0) complete
         (cancel (lambda (&rest _) nil)))
     (let* ((runner (lambda (_task done _fail _attention)
                      (cl-incf starts) (setq complete done) :async))
            (task (che-task-submit (che-task-test--task "duplicate") runner cancel)))
       (should-error (che-task-submit task (lambda (&rest _) (cl-incf duplicates)) #'ignore))
       (should (eq (che-task-status task) 'running))
       (should (eq (che-task-runner task) runner))
       (should (eq (che-task-cancel-function task) cancel))
       (che-task-schedule)
       (should (= starts 1))
       (should (= duplicates 0))
       (should-error (che-task--start task) :type 'che-task-invalid-transition)
       (funcall complete "original completion")
       (should (equal (che-task-result task) "original completion"))))))

(ert-deftest che-task-reentrant-start-publication-cancel-prevents-runner ()
  "Cancellation during running publication cannot be followed by new effects."
  (che-task-test--isolated
   (let ((starts 0))
     (che-event-add-observer
      (lambda (event)
        (when (eq (che-event-type event) 'task-started)
          (che-task-cancel "cancel-at-start" "reentrant cancellation"))))
     (let ((task (che-task-submit (che-task-test--task "cancel-at-start")
                                  (lambda (&rest _) (cl-incf starts) :async))))
       (should (= starts 0))
       (should (eq (che-task-status task) 'cancelled))))))

(ert-deftest che-task-waiting-continuation-retains-runner-ownership ()
  "Ordinary waiting resumes its original admission rather than starting another."
  (che-task-test--isolated
   (let ((starts 0) complete)
     (let ((task (che-task-submit (che-task-test--task "waiting-owner")
                                  (lambda (_task done _fail _attention)
                                    (cl-incf starts) (setq complete done) :async))))
       (che-task-transition task 'waiting)
       (che-task-transition task 'running)
       (funcall complete "same attempt")
       (should (= starts 1))
       (should (= (che-task-attempt task) 1))
       (should (eq (che-task-status task) 'completed))
       (should (equal (che-task-result task) "same attempt"))))))

(provide 'test-che-task)
;;; test-che-task.el ends here
