;;; test-che-timer.el --- Durable timer and waiter tests -*- lexical-binding: t -*-

(require 'ert)
(require 'test-helper)
(require 'che-timer)

(defmacro che-timer-test--isolated (&rest body)
  "Run BODY with isolated durable timers and deterministic live scheduling."
  `(che-test-with-temp-dir
    (let ((che-timer-heartbeat-interval nil)
          (che-timer-auto-save t)
          (che-event-observer-functions nil)
          (che-event-blocker-functions nil)
          (che-session-wire--sequences (make-hash-table :test 'equal))
          (che-session-wire--sizes (make-hash-table :test 'equal)))
      ,@body)))

(defun che-timer-test--owner (id run-id)
  "Register running owner task ID for RUN-ID."
  (let ((task
         (che-task-register
          (che-task-create
           :id id :kind 'agent :status 'queued
           :payload `((runId . ,run-id))))))
    (che-task-transition task 'running)
    task))

(ert-deftest che-timer-callback-dispatches-after-committed-event-once ()
  "A typed callback observes its committed event id and deduplicates it."
  (che-timer-test--isolated
   (let ((now 1000)
         scheduled
         observed
         event-types)
     (che-timer-test--owner "owner" "run")
     (che-event-add-observer
      (lambda (event) (push (che-event-type event) event-types)))
     (setq che-timer-now-function (lambda () now)
           che-timer-schedule-function
           (lambda (delay function &rest args)
             (setq scheduled (list delay function args))
             'deadline-handle)
           che-timer-cancel-function #'ignore)
     (che-timer-register-continuation-handler
      'record
      (lambda (descriptor event-id _timer)
        (setq observed
              (list descriptor event-id
                    (mapcar (lambda (entry) (alist-get 'event_id entry))
                            (che-session-wire-read "session"))))))
     (let* ((timer
             (che-timer-create-callback
              :session-id "session" :owner-task-id "owner"
              :owner-run-id "run" :run-revision 3 :deadline-ms 601000
              :descriptor '((type . "record") (value . "done"))))
            (id (che-runtime-timer-id timer))
            (revision (che-runtime-timer-revision timer)))
       (should (= (car scheduled) 600.0))
       (setq now 601000)
       (che-timer-fire id revision 'deadline)
       (should (equal (caar observed) '(type . "record")))
       (should (member (cadr observed) (caddr observed)))
       (should (eq (che-runtime-timer-status timer) 'delivered))
       (should (memq 'timer-delivered event-types))
       (should (= (che-runtime-timer-dispatch-attempts timer) 1))
       (should-not (che-timer-fire id revision 'deadline))
       (should (= (che-runtime-timer-dispatch-attempts timer) 1))))))

(ert-deftest che-timer-await-delivery-is-durable-and-run-scoped ()
  "Await delivery closes durably and refuses a different owning run."
  (che-timer-test--isolated
   (let ((che-timer-now-function (lambda () 1000))
         (che-timer-schedule-function
          (lambda (&rest _args) 'deadline-handle))
         (che-timer-cancel-function #'ignore)
         delivered)
     (let ((owner (che-timer-test--owner "owner" "run")))
       (che-task-transition owner 'waiting)
       (let* ((timer
               (che-timer-create-await
                :owner-task-id "owner" :owner-run-id "run" :run-revision 1
                :target-task-id "target" :deadline-ms 2000
                :success (lambda (_timer event)
                           (setq delivered (che-event-id event)))
                :error #'ignore))
              (revision (che-runtime-timer-revision timer)))
         (che-timer-fire (che-runtime-timer-id timer) revision 'deadline)
         (should (eq (che-runtime-timer-status timer) 'delivered))
         (should (eq (che-runtime-timer-dispatch-state timer) 'delivered))
         (should (member delivered
                         (che-runtime-timer-delivered-event-ids timer)))
         (should (= (che-runtime-timer-dispatch-attempts timer) 1))))
     (let* ((owner (che-timer-test--owner "stale-owner" "new-run"))
            (timer
             (che-timer-create-await
              :owner-task-id "stale-owner" :owner-run-id "old-run"
              :run-revision 1 :target-task-id "target" :deadline-ms 2000
              :success (lambda (&rest _args) (ert-fail "stale run resumed"))
              :error #'ignore))
            (revision (che-runtime-timer-revision timer)))
       (che-task-transition owner 'waiting)
       (che-timer-fire (che-runtime-timer-id timer) revision 'deadline)
       (should (eq (che-runtime-timer-status timer) 'canceled))
       (should (eq (che-runtime-timer-reason timer) 'owner-terminal))))))

(ert-deftest che-timer-cancel-wins-over-stale-fire ()
  "Cancel and fire race through one revisioned durable transition."
  (che-timer-test--isolated
   (let ((che-timer-now-function (lambda () 1000))
         (che-timer-schedule-function
          (lambda (&rest _args) 'deadline-handle))
         (che-timer-cancel-function #'ignore))
     (che-timer-test--owner "owner" "run")
     (let* ((timer
             (che-timer-create-await
              :owner-task-id "owner" :owner-run-id "run" :run-revision 1
              :target-task-id "target" :deadline-ms 2000
              :success #'ignore :error #'ignore))
            (id (che-runtime-timer-id timer))
            (revision (che-runtime-timer-revision timer)))
       (should (che-timer-cancel id revision 'user-canceled))
       (should-not (che-timer-fire id revision 'deadline))
       (should (eq (che-runtime-timer-status timer) 'canceled))
       (should (eq (che-runtime-timer-reason timer) 'user-canceled))))))

(ert-deftest che-timer-restart-rearms-future-and-fires-overdue-once ()
  "Recovery rearms future intent and emits one late event for overdue intent."
  (che-timer-test--isolated
   (let ((now 1000)
         scheduled)
     (che-timer-test--owner "owner-a" "run-a")
     (che-timer-test--owner "owner-b" "run-b")
     (setq che-timer-now-function (lambda () now)
           che-timer-schedule-function
           (lambda (delay function &rest args)
             (push (list delay function args) scheduled)
             (list 'handle (length scheduled)))
           che-timer-cancel-function #'ignore)
     (let ((future
            (che-timer-create-await
             :owner-task-id "owner-a" :owner-run-id "run-a"
             :run-revision 1 :target-task-id "target-a"
             :deadline-ms 10000 :success #'ignore :error #'ignore))
           (overdue
            (che-timer-create-await
             :owner-task-id "owner-b" :owner-run-id "run-b"
             :run-revision 1 :target-task-id "target-b"
             :deadline-ms 2000 :success #'ignore :error #'ignore)))
       (che-task-transition (che-task-get "owner-a") 'waiting)
       (che-task-transition (che-task-get "owner-b") 'waiting)
       (setq now 3000
             scheduled nil
             che-timer--registry (make-hash-table :test 'equal)
             che-timer--loaded-p nil)
       (che-timer-load)
       (let ((loaded-future (che-timer-get (che-runtime-timer-id future)))
             (loaded-overdue (che-timer-get (che-runtime-timer-id overdue))))
         (should (eq (che-runtime-timer-status loaded-future) 'armed))
         (should (seq-some (lambda (entry) (= (car entry) 7.0)) scheduled))
         (should (eq (che-runtime-timer-status loaded-overdue) 'fired))
         (should (eq (che-runtime-timer-reason loaded-overdue) 'overdue))
         (should (= (che-runtime-timer-lateness-ms loaded-overdue) 1000))
         (let ((event-id (che-runtime-timer-event-id loaded-overdue))
               (revision (che-runtime-timer-revision loaded-overdue)))
           (should-not
            (che-timer-fire (che-runtime-timer-id loaded-overdue)
                             revision 'overdue))
           (should (equal event-id
                          (che-runtime-timer-event-id loaded-overdue)))))))))

(ert-deftest che-timer-callback-failure-is-durable-and-visible ()
  "A callback exception becomes durable state and a correlated event."
  (che-timer-test--isolated
   (let ((che-timer-now-function (lambda () 1000))
         (che-timer-schedule-function
          (lambda (&rest _args) 'deadline-handle))
         (che-timer-cancel-function #'ignore))
     (che-timer-test--owner "owner" "run")
     (che-timer-register-continuation-handler
      'explode (lambda (&rest _args) (error "callback exploded")))
     (let* ((timer
             (che-timer-create-callback
              :owner-task-id "owner" :owner-run-id "run" :run-revision 1
              :deadline-ms 2000 :descriptor '((type . "explode"))))
            (revision (che-runtime-timer-revision timer)))
       (che-timer-fire (che-runtime-timer-id timer) revision 'deadline)
       (should (eq (che-runtime-timer-status timer) 'failed))
       (should (eq (che-runtime-timer-dispatch-state timer) 'failed))
       (should (equal (che-runtime-timer-error timer) "callback exploded"))))))

(ert-deftest che-timer-refuses-live-values-in-callback-descriptor ()
  "Persisted callback descriptors cannot smuggle closures or processes."
  (che-timer-test--isolated
   (che-timer-test--owner "owner" "run")
   (should-error
    (che-timer-create-callback
     :owner-task-id "owner" :owner-run-id "run" :run-revision 1
     :deadline-ms 2000
     :descriptor `((type . "bad") (closure . ,(lambda () t)))))))

(ert-deftest che-timer-store-has-one-exact-unversioned-shape ()
  "Timer persistence emits and accepts only the current exact structure."
  (che-timer-test--isolated
   (che-timer-test--owner "owner" "run")
   (let ((che-timer-now-function (lambda () 1000))
         (che-timer-schedule-function
          (lambda (&rest _args) 'deadline-handle))
         (che-timer-cancel-function #'ignore))
     (che-timer-create-await
      :owner-task-id "owner" :owner-run-id "run" :run-revision 1
      :target-task-id "target" :deadline-ms 2000
      :success #'ignore :error #'ignore)
     (let ((json (with-temp-buffer
                   (insert-file-contents (che-timer--state-file))
                   (buffer-string))))
       (should-not (string-match-p "schemaVersion" json)))
     (with-temp-file (che-timer--state-file)
       (insert "{\"schemaVersion\":1,\"timers\":[]}\n"))
     (setq che-timer--loaded-p nil)
     ;; The versioned store is still refused as state; what changed is that
     ;; refusing it sets it aside instead of aborting the package load.
     (should (equal 0 (che-timer-load)))
     (should che-timer--loaded-p)
     (should (= 1 (length (directory-files
                           (file-name-directory (che-timer--state-file)) t
                           "timers\\.json\\.obsolete-")))))))

(ert-deftest che-timer-an-unreadable-store-does-not-stop-loading ()
  "A store this version cannot read is set aside, not fatal.

The timer registry is opened while the package loads.  Refusing to load because
an older or damaged file is present would cost the session its chat client, and
a callback that cannot be read cannot be trusted to fire anyway."
  (che-timer-test--isolated
   (let ((file (che-timer--state-file)))
     (make-directory (file-name-directory file) t)
     (with-temp-file file
       (insert (json-encode
                `((schemaVersion . 1)
                  (timers . [((schemaVersion . 1)
                              (id . "timer-old")
                              (status . "armed"))])))))
     ;; Loading reports and continues instead of signalling.
     (should (equal 0 (che-timer-load)))
     (should che-timer--loaded-p)
     (should (= 0 (hash-table-count che-timer--registry)))
     ;; The old store is kept, named after the moment it was set aside; the
     ;; live file is rewritten empty afterwards, which is the point.
     (let ((set-aside (directory-files (file-name-directory file) t
                                       "timers\\.json\\.obsolete-")))
       (should (= 1 (length set-aside)))
       (with-temp-buffer
         (insert-file-contents (car set-aside))
         (should (string-match-p "timer-old" (buffer-string))))))))

(ert-deftest che-timer-a-damaged-store-is-set-aside-too ()
  "Malformed JSON is the same case as an unknown shape: report and continue."
  (che-timer-test--isolated
   (let ((file (che-timer--state-file)))
     (make-directory (file-name-directory file) t)
     (with-temp-file file (insert "{not json at all"))
     (should (equal 0 (che-timer-load)))
     (should che-timer--loaded-p)
     (should (= 1 (length (directory-files (file-name-directory file) t
                                           "timers\\.json\\.obsolete-")))))))

(provide 'test-che-timer)
;;; test-che-timer.el ends here
