;;; test-chat-timer.el --- Durable timer and waiter tests -*- lexical-binding: t -*-

(require 'ert)
(require 'test-helper)
(require 'chat-timer)

(defmacro chat-timer-test--isolated (&rest body)
  "Run BODY with isolated durable timers and deterministic live scheduling."
  `(chat-test-with-temp-dir
    (let ((chat-timer-heartbeat-interval nil)
          (chat-timer-auto-save t)
          (chat-event-observer-functions nil)
          (chat-event-blocker-functions nil)
          (chat-session-wire--sequences (make-hash-table :test 'equal))
          (chat-session-wire--sizes (make-hash-table :test 'equal)))
      ,@body)))

(defun chat-timer-test--owner (id run-id)
  "Register running owner task ID for RUN-ID."
  (let ((task
         (chat-task-register
          (chat-task-create
           :id id :kind 'agent :status 'queued
           :payload `((runId . ,run-id))))))
    (chat-task-transition task 'running)
    task))

(ert-deftest chat-timer-callback-dispatches-after-committed-event-once ()
  "A typed callback observes its committed event id and deduplicates it."
  (chat-timer-test--isolated
   (let ((now 1000)
         scheduled
         observed
         event-types)
     (chat-timer-test--owner "owner" "run")
     (chat-event-add-observer
      (lambda (event) (push (chat-event-type event) event-types)))
     (setq chat-timer-now-function (lambda () now)
           chat-timer-schedule-function
           (lambda (delay function &rest args)
             (setq scheduled (list delay function args))
             'deadline-handle)
           chat-timer-cancel-function #'ignore)
     (chat-timer-register-continuation-handler
      'record
      (lambda (descriptor event-id _timer)
        (setq observed
              (list descriptor event-id
                    (mapcar (lambda (entry) (alist-get 'event_id entry))
                            (chat-session-wire-read "session"))))))
     (let* ((timer
             (chat-timer-create-callback
              :session-id "session" :owner-task-id "owner"
              :owner-run-id "run" :run-revision 3 :deadline-ms 601000
              :descriptor '((type . "record") (value . "done"))))
            (id (chat-runtime-timer-id timer))
            (revision (chat-runtime-timer-revision timer)))
       (should (= (car scheduled) 600.0))
       (setq now 601000)
       (chat-timer-fire id revision 'deadline)
       (should (equal (caar observed) '(type . "record")))
       (should (member (cadr observed) (caddr observed)))
       (should (eq (chat-runtime-timer-status timer) 'delivered))
       (should (memq 'timer-delivered event-types))
       (should (= (chat-runtime-timer-dispatch-attempts timer) 1))
       (should-not (chat-timer-fire id revision 'deadline))
       (should (= (chat-runtime-timer-dispatch-attempts timer) 1))))))

(ert-deftest chat-timer-await-delivery-is-durable-and-run-scoped ()
  "Await delivery closes durably and refuses a different owning run."
  (chat-timer-test--isolated
   (let ((chat-timer-now-function (lambda () 1000))
         (chat-timer-schedule-function
          (lambda (&rest _args) 'deadline-handle))
         (chat-timer-cancel-function #'ignore)
         delivered)
     (let ((owner (chat-timer-test--owner "owner" "run")))
       (chat-task-transition owner 'waiting)
       (let* ((timer
               (chat-timer-create-await
                :owner-task-id "owner" :owner-run-id "run" :run-revision 1
                :target-task-id "target" :deadline-ms 2000
                :success (lambda (_timer event)
                           (setq delivered (chat-event-id event)))
                :error #'ignore))
              (revision (chat-runtime-timer-revision timer)))
         (chat-timer-fire (chat-runtime-timer-id timer) revision 'deadline)
         (should (eq (chat-runtime-timer-status timer) 'delivered))
         (should (eq (chat-runtime-timer-dispatch-state timer) 'delivered))
         (should (member delivered
                         (chat-runtime-timer-delivered-event-ids timer)))
         (should (= (chat-runtime-timer-dispatch-attempts timer) 1))))
     (let* ((owner (chat-timer-test--owner "stale-owner" "new-run"))
            (timer
             (chat-timer-create-await
              :owner-task-id "stale-owner" :owner-run-id "old-run"
              :run-revision 1 :target-task-id "target" :deadline-ms 2000
              :success (lambda (&rest _args) (ert-fail "stale run resumed"))
              :error #'ignore))
            (revision (chat-runtime-timer-revision timer)))
       (chat-task-transition owner 'waiting)
       (chat-timer-fire (chat-runtime-timer-id timer) revision 'deadline)
       (should (eq (chat-runtime-timer-status timer) 'canceled))
       (should (eq (chat-runtime-timer-reason timer) 'owner-terminal))))))

(ert-deftest chat-timer-cancel-wins-over-stale-fire ()
  "Cancel and fire race through one revisioned durable transition."
  (chat-timer-test--isolated
   (let ((chat-timer-now-function (lambda () 1000))
         (chat-timer-schedule-function
          (lambda (&rest _args) 'deadline-handle))
         (chat-timer-cancel-function #'ignore))
     (chat-timer-test--owner "owner" "run")
     (let* ((timer
             (chat-timer-create-await
              :owner-task-id "owner" :owner-run-id "run" :run-revision 1
              :target-task-id "target" :deadline-ms 2000
              :success #'ignore :error #'ignore))
            (id (chat-runtime-timer-id timer))
            (revision (chat-runtime-timer-revision timer)))
       (should (chat-timer-cancel id revision 'user-canceled))
       (should-not (chat-timer-fire id revision 'deadline))
       (should (eq (chat-runtime-timer-status timer) 'canceled))
       (should (eq (chat-runtime-timer-reason timer) 'user-canceled))))))

(ert-deftest chat-timer-restart-rearms-future-and-fires-overdue-once ()
  "Recovery rearms future intent and emits one late event for overdue intent."
  (chat-timer-test--isolated
   (let ((now 1000)
         scheduled)
     (chat-timer-test--owner "owner-a" "run-a")
     (chat-timer-test--owner "owner-b" "run-b")
     (setq chat-timer-now-function (lambda () now)
           chat-timer-schedule-function
           (lambda (delay function &rest args)
             (push (list delay function args) scheduled)
             (list 'handle (length scheduled)))
           chat-timer-cancel-function #'ignore)
     (let ((future
            (chat-timer-create-await
             :owner-task-id "owner-a" :owner-run-id "run-a"
             :run-revision 1 :target-task-id "target-a"
             :deadline-ms 10000 :success #'ignore :error #'ignore))
           (overdue
            (chat-timer-create-await
             :owner-task-id "owner-b" :owner-run-id "run-b"
             :run-revision 1 :target-task-id "target-b"
             :deadline-ms 2000 :success #'ignore :error #'ignore)))
       (chat-task-transition (chat-task-get "owner-a") 'waiting)
       (chat-task-transition (chat-task-get "owner-b") 'waiting)
       (setq now 3000
             scheduled nil
             chat-timer--registry (make-hash-table :test 'equal)
             chat-timer--loaded-p nil)
       (chat-timer-load)
       (let ((loaded-future (chat-timer-get (chat-runtime-timer-id future)))
             (loaded-overdue (chat-timer-get (chat-runtime-timer-id overdue))))
         (should (eq (chat-runtime-timer-status loaded-future) 'armed))
         (should (seq-some (lambda (entry) (= (car entry) 7.0)) scheduled))
         (should (eq (chat-runtime-timer-status loaded-overdue) 'fired))
         (should (eq (chat-runtime-timer-reason loaded-overdue) 'overdue))
         (should (= (chat-runtime-timer-lateness-ms loaded-overdue) 1000))
         (let ((event-id (chat-runtime-timer-event-id loaded-overdue))
               (revision (chat-runtime-timer-revision loaded-overdue)))
           (should-not
            (chat-timer-fire (chat-runtime-timer-id loaded-overdue)
                             revision 'overdue))
           (should (equal event-id
                          (chat-runtime-timer-event-id loaded-overdue)))))))))

(ert-deftest chat-timer-callback-failure-is-durable-and-visible ()
  "A callback exception becomes durable state and a correlated event."
  (chat-timer-test--isolated
   (let ((chat-timer-now-function (lambda () 1000))
         (chat-timer-schedule-function
          (lambda (&rest _args) 'deadline-handle))
         (chat-timer-cancel-function #'ignore))
     (chat-timer-test--owner "owner" "run")
     (chat-timer-register-continuation-handler
      'explode (lambda (&rest _args) (error "callback exploded")))
     (let* ((timer
             (chat-timer-create-callback
              :owner-task-id "owner" :owner-run-id "run" :run-revision 1
              :deadline-ms 2000 :descriptor '((type . "explode"))))
            (revision (chat-runtime-timer-revision timer)))
       (chat-timer-fire (chat-runtime-timer-id timer) revision 'deadline)
       (should (eq (chat-runtime-timer-status timer) 'failed))
       (should (eq (chat-runtime-timer-dispatch-state timer) 'failed))
       (should (equal (chat-runtime-timer-error timer) "callback exploded"))))))

(ert-deftest chat-timer-refuses-live-values-in-callback-descriptor ()
  "Persisted callback descriptors cannot smuggle closures or processes."
  (chat-timer-test--isolated
   (chat-timer-test--owner "owner" "run")
   (should-error
    (chat-timer-create-callback
     :owner-task-id "owner" :owner-run-id "run" :run-revision 1
     :deadline-ms 2000
     :descriptor `((type . "bad") (closure . ,(lambda () t)))))))

(ert-deftest chat-timer-store-has-one-exact-unversioned-shape ()
  "Timer persistence emits and accepts only the current exact structure."
  (chat-timer-test--isolated
   (chat-timer-test--owner "owner" "run")
   (let ((chat-timer-now-function (lambda () 1000))
         (chat-timer-schedule-function
          (lambda (&rest _args) 'deadline-handle))
         (chat-timer-cancel-function #'ignore))
     (chat-timer-create-await
      :owner-task-id "owner" :owner-run-id "run" :run-revision 1
      :target-task-id "target" :deadline-ms 2000
      :success #'ignore :error #'ignore)
     (let ((json (with-temp-buffer
                   (insert-file-contents (chat-timer--state-file))
                   (buffer-string))))
       (should-not (string-match-p "schemaVersion" json)))
     (with-temp-file (chat-timer--state-file)
       (insert "{\"schemaVersion\":1,\"timers\":[]}\n"))
     (setq chat-timer--loaded-p nil)
     ;; The versioned store is still refused as state; what changed is that
     ;; refusing it sets it aside instead of aborting the package load.
     (should (equal 0 (chat-timer-load)))
     (should chat-timer--loaded-p)
     (should (= 1 (length (directory-files
                           (file-name-directory (chat-timer--state-file)) t
                           "timers\\.json\\.obsolete-")))))))

(ert-deftest chat-timer-an-unreadable-store-does-not-stop-loading ()
  "A store this version cannot read is set aside, not fatal.

The timer registry is opened while the package loads.  Refusing to load because
an older or damaged file is present would cost the session its chat client, and
a callback that cannot be read cannot be trusted to fire anyway."
  (chat-timer-test--isolated
   (let ((file (chat-timer--state-file)))
     (make-directory (file-name-directory file) t)
     (with-temp-file file
       (insert (json-encode
                `((schemaVersion . 1)
                  (timers . [((schemaVersion . 1)
                              (id . "timer-old")
                              (status . "armed"))])))))
     ;; Loading reports and continues instead of signalling.
     (should (equal 0 (chat-timer-load)))
     (should chat-timer--loaded-p)
     (should (= 0 (hash-table-count chat-timer--registry)))
     ;; The old store is kept, named after the moment it was set aside; the
     ;; live file is rewritten empty afterwards, which is the point.
     (let ((set-aside (directory-files (file-name-directory file) t
                                       "timers\\.json\\.obsolete-")))
       (should (= 1 (length set-aside)))
       (with-temp-buffer
         (insert-file-contents (car set-aside))
         (should (string-match-p "timer-old" (buffer-string))))))))

(ert-deftest chat-timer-a-damaged-store-is-set-aside-too ()
  "Malformed JSON is the same case as an unknown shape: report and continue."
  (chat-timer-test--isolated
   (let ((file (chat-timer--state-file)))
     (make-directory (file-name-directory file) t)
     (with-temp-file file (insert "{not json at all"))
     (should (equal 0 (chat-timer-load)))
     (should chat-timer--loaded-p)
     (should (= 1 (length (directory-files (file-name-directory file) t
                                           "timers\\.json\\.obsolete-")))))))

(provide 'test-chat-timer)
;;; test-chat-timer.el ends here
