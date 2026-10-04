;;; test-che-execution.el --- Execution backend contract tests -*- lexical-binding: t -*-

(require 'ert)
(require 'test-helper)
(require 'che-execution)

(defun che-execution-test--wait (record)
  "Wait for RECORD's terminal publication, including after process exit."
  (let ((deadline (+ (float-time) 3)))
    (while (and (memq (che-execution-record-status record) '(pending running))
                (< (float-time) deadline))
      (accept-process-output nil 0.01)))
  (should-not (memq (che-execution-record-status record) '(pending running)))
  record)

(defun che-execution-test--settled (record)
  "Await only this batch fixture's pending persistence continuation."
  (let ((deadline (+ (float-time) 5)))
    (while (and (or (che-execution-record-pending-start record)
                    (che-execution-record-pending-finish record))
                (< (float-time) deadline))
      (accept-process-output nil 0.01)))
  (should-not (che-execution-record-pending-start record))
  (should-not (che-execution-record-pending-finish record))
  (should-not (che-execution-record-settlement-error record)))

(defun che-execution-test--save ()
  "Commit fixture records through the sole real per-record writer."
  (let ((pending 0) outcomes)
    (maphash (lambda (_id record)
               (cl-incf pending)
               (che-execution-save record (lambda (status)
                                            (cl-decf pending) (push status outcomes))))
             che-execution--records)
    (let ((deadline (+ (float-time) 5)))
      (while (and (> pending 0) (< (float-time) deadline)) (accept-process-output nil 0.01)))
    (should (= pending 0))
    (should (cl-every (lambda (status) (eq status 'committed)) outcomes))))

(ert-deftest che-execution-wait-observes-terminal-publication-after-process-exit ()
  "An exited handle does not substitute for the asynchronous durable outcome."
  (let* ((process (make-pipe-process :name "execution-wait-fixture" :noquery t))
         (record (che-execution-record-create :status 'running
                                               :native-handle process))
         timer)
    (delete-process process)
    (setq timer (run-at-time 0.01 nil
                             (lambda ()
                               (setf (che-execution-record-status record)
                                     'completed))))
    (unwind-protect
        (progn
          (should-not (process-live-p process))
          (che-execution-test--wait record)
          (should (eq (che-execution-record-status record) 'completed)))
      (when (timerp timer) (cancel-timer timer)))))

(ert-deftest che-execution-initialize-preserves-live-records-on-repeat ()
  "Repeated optional-entry initialization performs no restore or backend reset."
  (che-test-with-temp-dir
   (let ((che-execution-directory (expand-file-name "executions/" temp-dir))
         (che-execution--records (make-hash-table :test 'equal))
         (che-execution--backends (make-hash-table :test 'eq))
         (che-execution--initialized-context nil)
         (che-execution-auto-save nil) record)
     (should (= 0 (che-execution-initialize)))
     (setq record (che-execution-start
                   (che-execution-request-create :command '("/bin/cat") :directory temp-dir)))
     (let ((backend (gethash 'local che-execution--backends))
           (native (che-execution-native-handle record)))
       (unwind-protect
           (cl-letf (((symbol-function 'che-execution-load)
                      (lambda () (error "Must not restore over live execution")))
                     ((symbol-function 'che-execution-install-local-backend)
                      (lambda () (error "Must not replace active backend"))))
             (should (= 1 (che-execution-initialize)))
             (should (eq record (che-execution-get (che-execution-record-id record))))
             (should (eq backend (gethash 'local che-execution--backends)))
             (should (eq native (che-execution-native-handle record)))
             (should (eq (che-execution-record-status record) 'running))
             (should (process-live-p native))
             (let ((che-execution-directory (expand-file-name "other/" temp-dir)))
               (should-error (che-execution-initialize) :type 'che-execution-invalid-request))
             (should (process-live-p native)))
         (when (che-execution-live-p record) (che-execution-cancel record)))))))

(ert-deftest che-execution-initialize-refuses-unowned-nonempty-registry ()
  "Initialization must not infer restart when existing records own processes."
  (che-test-with-temp-dir
   (let ((che-execution-directory (expand-file-name "executions/" temp-dir))
         (che-execution--records (make-hash-table :test 'equal))
         (che-execution--backends (make-hash-table :test 'eq))
         (che-execution--initialized-context nil)
         (che-execution-auto-save nil) record loaded)
     (che-execution-install-local-backend)
     (setq record (che-execution-start
                   (che-execution-request-create :command '("/bin/cat") :directory temp-dir)))
     (unwind-protect
         (cl-letf (((symbol-function 'che-execution-load)
                    (lambda () (setq loaded t) (error "Unexpected restore"))))
           (should-error (che-execution-initialize) :type 'che-execution-invalid-request)
           (should-not loaded)
           (should-not che-execution--initialized-context)
           (should (eq record (che-execution-get (che-execution-record-id record))))
           (should (che-execution-live-p record)))
       (when (che-execution-live-p record) (che-execution-cancel record))))))

(ert-deftest che-execution-initialize-failed-restore-does-not-mark-context ()
  "An unsuccessful empty-scope restore can be retried without a false cache hit."
  (let ((che-execution--records (make-hash-table :test 'equal))
        (che-execution--backends (make-hash-table :test 'eq))
        (che-execution--initialized-context nil)
        (calls 0))
    (cl-letf (((symbol-function 'che-execution-load)
               (lambda () (cl-incf calls) (error "Malformed store"))))
      (dotimes (_ 2) (should-error (che-execution-initialize)))
      (should (= calls 2))
      (should-not che-execution--initialized-context)
      (should (zerop (hash-table-count che-execution--records))))))

(ert-deftest che-execution-error-notification-settles-once-without-native-handle ()
  "A failed backend notifies once and preserves the original synchronous error."
  (let ((che-execution-auto-save nil)
        (che-execution--records (make-hash-table :test 'equal))
        (che-execution--backends (make-hash-table :test 'eq))
        (calls 0) record reason)
    (che-execution-install-local-backend)
    (let ((options (list :on-error
                         (lambda (failed message)
                           (cl-incf calls) (setq record failed reason message)))))
      (cl-letf (((symbol-function 'che-execution--local-start)
                 (lambda (&rest _) (error "native start refused"))))
        (should-error (apply #'che-execution-start
                             (che-execution-request-create :command '("/bin/cat")) options)))
      (should (= calls 1))
      (should (equal reason "native start refused"))
      (should (eq (che-execution-record-status record) 'failed))
      (should-not (che-execution-record-native-handle record))
      (che-execution--notify-error record options "duplicate failure")
      (should (= calls 1)))))

(ert-deftest che-execution-persistence-rejection-notifies-before-native-effects ()
  "A failed pre-effect save cannot create a backend or strand its caller."
  (let ((che-execution-auto-save t)
        (che-execution--records (make-hash-table :test 'equal))
        (che-execution--backends (make-hash-table :test 'eq))
        started record reason (calls 0))
    (che-execution-install-local-backend)
    (cl-letf (((symbol-function 'che-execution--maybe-save)
               (lambda (&rest _) (error "durability unavailable")))
              ((symbol-function 'che-execution--local-start)
               (lambda (&rest _) (setq started t))))
      (should-error
       (che-execution-start (che-execution-request-create :command '("/bin/cat"))
                            :on-error (lambda (failed message)
                                        (cl-incf calls) (setq record failed reason message)))))
    (should-not started)
    (should (= calls 1))
    (should (eq (che-execution-record-status record) 'failed))
    (should (string-match-p "durability unavailable" reason))))

(ert-deftest che-execution-error-callback-cannot-replace-backend-error ()
  "A consumer callback exception neither changes the error nor record outcome."
  (let ((che-execution-auto-save nil)
        (che-execution--records (make-hash-table :test 'equal))
        (che-execution--backends (make-hash-table :test 'eq)))
    (che-execution-install-local-backend)
    (cl-letf (((symbol-function 'che-execution--local-start)
               (lambda (&rest _) (error "backend failure"))))
      (should (equal
               (cadr (should-error
                      (che-execution-start
                       (che-execution-request-create :id "error-owned" :command '("/bin/cat"))
                       :on-error (lambda (&rest _) (error "consumer failure")))))
               "backend failure")))
    (should (eq (che-execution-record-status (che-execution-get "error-owned")) 'failed))))


(ert-deftest che-execution-terminal-save-failure-notifies-without-success ()
  "Native exit followed by failed persistence never delivers a success sentinel."
  (let ((che-execution-auto-save t)
        (che-execution--records (make-hash-table :test 'equal))
        (che-execution--backends (make-hash-table :test 'eq))
        (saves 0) (errors 0) (successes 0) reason record)
    (che-execution-install-local-backend)
    (cl-letf (((symbol-function 'che-execution--maybe-save)
               (lambda (_record callback)
                 (if (> (cl-incf saves) 1) (error "terminal write rejected")
                   (funcall callback 'committed)))))
      (setq record (che-execution-start
                    (che-execution-request-create :command '("/usr/bin/true") :idempotency 'read-only)
                    :on-error (lambda (_record message) (cl-incf errors) (setq reason message))
                    :sentinel (lambda (&rest _) (cl-incf successes))))
      (let ((deadline (+ (float-time) 3)))
        (while (and (= errors 0) (< (float-time) deadline)) (accept-process-output nil 0.01)))
      (should (= errors 1))
      (should (= successes 0))
      (should (equal reason "terminal write rejected"))
      (should (che-execution-record-settlement-error record))
      (should-not (che-execution-record-start-options record))
      (should-not (che-execution-live-p record))
      (should-error (che-execution-retry record)))))

(ert-deftest che-execution-cancel-save-failure-still-closes-native ()
  "Cancellation closes its actual owner despite a rejected terminal write."
  (let ((che-execution-auto-save t)
        (che-execution--records (make-hash-table :test 'equal))
        (che-execution--backends (make-hash-table :test 'eq))
        (saves 0) (errors 0) (sentinels 0) record native)
    (che-execution-install-local-backend)
    (cl-letf (((symbol-function 'che-execution--maybe-save)
               (lambda (_record callback)
                 (if (> (cl-incf saves) 1) (error "cancel write rejected")
                   (funcall callback 'committed)))))
      (unwind-protect
          (progn
            (setq record (che-execution-start
                          (che-execution-request-create :command '("/bin/cat"))
                          :on-error (lambda (&rest _) (cl-incf errors))
                          :sentinel (lambda (&rest _) (cl-incf sentinels)))
                  native (che-execution-native-handle record))
            (should-error (che-execution-cancel record))
            (should-not (process-live-p native))
            (should (= errors 1))
            (should (= sentinels 0))
            (should (che-execution-record-settlement-error record))
            (should-error (che-execution-retry record :renewed-permission t)))
        (when (and native (process-live-p native)) (delete-process native))))))

(ert-deftest che-execution-start-publication-failure-closes-created-native ()
  "A post-creation publication failure cannot strand the live backend."
  (let ((che-execution-auto-save nil)
        (che-execution--records (make-hash-table :test 'equal))
        (che-execution--backends (make-hash-table :test 'eq))
        (errors 0) (ready 0) (sentinels 0) record native)
    (che-execution-install-local-backend)
    (cl-letf (((symbol-function 'che-execution--event)
               (lambda (value type &rest _)
                 (when (eq type 'execution-started)
                   (setq native (che-execution-native-handle value))
                   (error "start publication rejected")))))
      (should-error
       (che-execution-start
        (che-execution-request-create :id "publication-failed" :command '("/bin/cat"))
        :on-start (lambda (&rest _) (cl-incf ready))
        :on-error (lambda (value _message)
                    (cl-incf errors) (setq record value))
        :sentinel (lambda (&rest _) (cl-incf sentinels))))
      (should (processp native))
      (should (= errors 1))
      (should (= ready 0))
      (should (= sentinels 0))
      (should-not (and native (process-live-p native)))
      (should (eq (che-execution-record-status record) 'failed))
      (should-not (che-execution-record-start-options record)))))

(ert-deftest che-execution-cancel-cleanup-failure-retains-native-owner ()
  "A cleanup exception retains the handle and permits another owned cancellation."
  (let ((che-execution-auto-save nil)
        (che-execution--records (make-hash-table :test 'equal))
        (che-execution--backends (make-hash-table :test 'eq)) record native)
    (che-execution-install-local-backend)
    (unwind-protect
        (progn
          (setq record (che-execution-start (che-execution-request-create :command '("/bin/cat")))
                native (che-execution-native-handle record))
          (cl-letf (((symbol-function 'che-execution--local-cancel)
                     (lambda (_native) (error "cleanup rejected"))))
            (should-error (che-execution-cancel record)))
          (should (eq native (che-execution-native-handle record)))
          (should (che-execution-live-p record))
          (should-error (che-execution-retry record :renewed-permission t))
          (che-execution-cancel record)
          (should-not (process-live-p native)))
      (when (and native (process-live-p native)) (delete-process native)))))

(ert-deftest che-execution-start-notification-preserves-native-ownership ()
  "Readiness is published once; consumer errors do not fail a live backend."
  (che-test-with-temp-dir
   (let ((che-execution-auto-save nil)
         (che-execution--records (make-hash-table :test 'equal))
         (che-execution--backends (make-hash-table :test 'eq)))
     (che-execution-install-local-backend)
     (dolist (callback-error '(nil t))
       (let ((calls 0) started published-before-ready observed native record)
         (cl-letf (((symbol-function 'che-event-emit)
                    (lambda (type &rest _args)
                      (when (eq type 'execution-started) (setq started t)))))
           (unwind-protect
               (progn
                 (setq record
                       (che-execution-start
                        (che-execution-request-create
                         :command '("sleep" "2") :directory temp-dir :timeout 1)
                        :on-start (lambda (value process)
                                    (cl-incf calls)
                                    (setq observed value native process
                                          published-before-ready started)
                                    (when callback-error (error "consumer failure")))))
                 (should (= calls 1))
                 (should published-before-ready)
                 (should (eq observed record))
                 (should (eq native (che-execution-native-handle record)))
                 (should (che-execution-live-p record))
                 (should (eq (che-execution-record-status record) 'running)))
             (when (and record (che-execution-live-p record))
               (che-execution-cancel record)))
           (should (= calls 1))
           (should-not (process-live-p native))))))))

(ert-deftest che-execution-local-honors-request-timeout ()
  "Exact host permission does not discard the declared process deadline."
  (che-test-with-temp-dir
   (let ((che-execution-auto-save nil)
         (che-execution--records (make-hash-table :test 'equal))
         (che-execution--backends (make-hash-table :test 'eq)))
     (che-execution-install-local-backend)
     (let* ((record (che-execution-start
                     (che-execution-request-create
                      :command '("sleep" "10") :directory temp-dir
                      :timeout 0.05)))
            (native (che-execution-native-handle record)))
       (unwind-protect
           (progn
             (che-execution-test--wait record)
             (should (eq (che-execution-record-status record) 'timed-out))
             (should (equal (plist-get (che-execution--last-attempt record) :reason)
                            "backend timeout"))
             (should-not (process-live-p native))
             (should-not (process-get native 'che-execution-timeout-timer)))
         (when (che-execution-live-p record) (che-execution-cancel record)))))))

(ert-deftest che-execution-local-cleans-deadline-after-completion ()
  "A completed host command retains no callback that can affect a later call."
  (che-test-with-temp-dir
   (let ((che-execution-auto-save nil)
         (che-execution--records (make-hash-table :test 'equal))
         (che-execution--backends (make-hash-table :test 'eq)))
     (che-execution-install-local-backend)
     (let* ((record (che-execution-start
                     (che-execution-request-create
                      :command '("true") :directory temp-dir :timeout 1)))
            (native (che-execution-native-handle record)))
       (che-execution-test--wait record)
       (should (eq (che-execution-record-status record) 'completed))
       (should-not (process-get native 'che-execution-timeout-timer))))))

(ert-deftest che-execution-local-cancel-clears-only-owned-deadline ()
  "Cancellation clears one deadline while the event loop keeps another alive."
  (che-test-with-temp-dir
   (let ((che-execution-auto-save nil)
         (che-execution--records (make-hash-table :test 'equal))
         (che-execution--backends (make-hash-table :test 'eq))
         tick timer)
     (che-execution-install-local-backend)
     (let* ((record (che-execution-start
                     (che-execution-request-create
                      :command '("sleep" "10") :directory temp-dir :timeout 1)))
            (native (che-execution-native-handle record)))
       (unwind-protect
           (progn
             (should (timerp (process-get native 'che-execution-timeout-timer)))
             (setq timer (run-at-time 0.01 nil (lambda () (setq tick t))))
             (let ((deadline (+ (float-time) 1)))
               (while (and (not tick) (< (float-time) deadline))
                 (accept-process-output nil 0.01)))
             (should tick)
             (should (che-execution-live-p record))
             (che-execution-cancel record "owned cancellation")
             (should (eq (che-execution-record-status record) 'canceled))
             (should-not (process-get native 'che-execution-timeout-timer))
             (should-not (process-live-p native)))
         (when (timerp timer) (cancel-timer timer))
         (when (che-execution-live-p record) (che-execution-cancel record)))))))

(ert-deftest che-execution-local-owned-group-capability-and-cancellation ()
  "Host cancellation cleans its private children while leaving a sibling alive."
  (skip-unless (eq system-type 'darwin))
  (che-test-with-temp-dir
   (let ((che-execution-auto-save nil)
         (che-execution--records (make-hash-table :test 'equal))
         (che-execution--backends (make-hash-table :test 'eq))
         record native child sibling)
     (che-execution-install-local-backend)
     (unwind-protect
         (progn
           (should (che-execution-capabilities-process-tree-cleanup
                    (che-execution-backend-capabilities
                     (che-execution-get-backend 'local))))
           (setq sibling (make-process :name "owned-sibling-fixture"
                                       :command '("sleep" "30")
                                       :connection-type 'pipe :noquery t)
                 record (che-execution-start
                         (che-execution-request-create
                          :command '("/bin/sh" "-c" "sleep 30 & echo $! > child.pid; wait")
                          :directory temp-dir :timeout 5
                          :require-process-tree-cleanup t))
                 native (che-execution-native-handle record))
           (let ((deadline (+ (float-time) 1))
                 (path (expand-file-name "child.pid" temp-dir)))
             (while (and (not (file-exists-p path)) (< (float-time) deadline))
               (accept-process-output nil 0.01))
             (should (file-exists-p path))
             (setq child (string-to-number
                          (with-temp-buffer (insert-file-contents path)
                                            (buffer-string)))))
           (cl-letf (((symbol-function 'accept-process-output)
                      (lambda (&rest _) (ert-fail "host cancellation waited"))))
             (che-execution-cancel record "owned group cancellation"))
           (let ((deadline (+ (float-time) 1)))
             (while (and (process-attributes child) (< (float-time) deadline))
               (accept-process-output nil 0.01)))
           (should-not (process-attributes child))
           (should (process-live-p sibling))
           (should (eq (che-execution-record-status record) 'canceled)))
       (when (and native (process-live-p native)) (delete-process native))
       (when (and child (process-attributes child))
         (ignore-errors (signal-process child 'SIGKILL)))
       (when (and sibling (process-live-p sibling)) (delete-process sibling))))))

(ert-deftest che-execution-local-required-cleanup-refuses-nonpipe-before-spawn ()
  "An unmeasured process topology cannot acquire a cleanup guarantee."
  (skip-unless (eq system-type 'darwin))
  (che-test-with-temp-dir
   (let ((che-execution-auto-save nil)
         (che-execution--records (make-hash-table :test 'equal))
         (che-execution--backends (make-hash-table :test 'eq)))
     (che-execution-install-local-backend)
     (cl-letf (((symbol-function 'make-process)
                (lambda (&rest _) (ert-fail "spawned before topology check"))))
       (should-error
        (che-execution-start
         (che-execution-request-create :command '("sleep" "30")
                                       :directory temp-dir
                                       :require-process-tree-cleanup t)
         :connection-type 'pty)
        :type 'che-execution-capability-unavailable)))))

(ert-deftest che-execution-local-terminal-cleanup-closes-owned-children ()
  "A normally exited leader cannot leave its required-cleanup children running."
  (skip-unless (eq system-type 'darwin))
  (che-test-with-temp-dir
   (let ((che-execution-auto-save nil)
         (che-execution--records (make-hash-table :test 'equal))
         (che-execution--backends (make-hash-table :test 'eq))
         record native child)
     (che-execution-install-local-backend)
     (unwind-protect
         (progn
           (setq record (che-execution-start
                         (che-execution-request-create
                          :command '("/bin/sh" "-c" "sleep 30 & echo $! > child.pid; exit 0")
                          :directory temp-dir :timeout 5
                          :require-process-tree-cleanup t))
                 native (che-execution-native-handle record))
           (che-execution-test--wait record)
           (should (eq (che-execution-record-status record) 'completed))
           (setq child (string-to-number
                        (with-temp-buffer
                          (insert-file-contents (expand-file-name "child.pid" temp-dir))
                          (buffer-string))))
           (let ((deadline (+ (float-time) 1)))
             (while (and (process-attributes child) (< (float-time) deadline))
               (accept-process-output nil 0.01)))
           (should-not (process-attributes child))
           (should-not (process-get native 'che-execution-owned-process-group)))
       (when (and native (process-live-p native)) (delete-process native))
       (when (and child (process-attributes child))
         (ignore-errors (signal-process child 'SIGKILL)))))))

(ert-deftest che-execution-local-attempt-is-durable-and-correlated ()
  "A local attempt records identity without persisting environment values."
  (che-test-with-temp-dir
   (let ((che-execution-directory (expand-file-name "executions/" che-state-dir))
         (che-execution--records (make-hash-table :test 'equal))
         (che-execution--backends (make-hash-table :test 'eq)))
     (che-execution-install-local-backend)
     (let* ((request
             (che-execution-request-create
              :command (list shell-file-name shell-command-switch "printf ok")
              :directory temp-dir
              :environment '("VISIBLE_NAME=secret-value")
              :session-id "session-execution"
              :turn-id 7
              :task-id "task-execution"
              :idempotency 'read-only))
            (record (che-execution-start request :name "test-execution")))
       (che-execution-test--wait record)
       (should (eq (che-execution-record-status record) 'completed))
       (should (= (length (che-execution-record-attempts record)) 1))
       (should (= (plist-get (car (che-execution-record-attempts record))
                             :exit-code)
                  0))
       (with-temp-buffer
         (insert-file-contents (che-execution--record-file (che-execution-record-id record)))
         (should (search-forward "VISIBLE_NAME" nil t))
         (should-not (search-forward "secret-value" nil t)))))))

(ert-deftest che-execution-restart-records-unknown-without-starting-anything ()
  "Missing terminal evidence cannot prove interruption or launch a replay."
  (che-test-with-temp-dir
   (let ((che-execution-directory (expand-file-name "executions/" che-state-dir))
         (che-execution--records (make-hash-table :test 'equal))
         (che-execution--backends (make-hash-table :test 'eq)))
     (che-execution-install-local-backend)
     (let* ((request (che-execution-request-create
                      :id "execution-stale"
                      :command '("printf" "never")
                      :directory temp-dir
                      :idempotency 'idempotent))
            (record (che-execution-record-create
                     :id "execution-stale"
                     :request request
                     :status 'running
                     :created-at 1
                     :updated-at 1
                     :attempts (list (list :number 1 :status 'running
                                          :started-at 1)))))
       (puthash "execution-stale" record che-execution--records)
       (che-execution-test--save)
       (clrhash che-execution--records)
       (let ((started nil))
         (cl-letf (((symbol-function 'make-process)
                    (lambda (&rest _args)
                      (setq started t)
                      (error "must not start"))))
           (should (= (che-execution-load) 1))
           (che-execution-test--settled (che-execution-get "execution-stale")))
         (should-not started))
       (let ((loaded (che-execution-get "execution-stale")))
         (should (eq (che-execution-record-status loaded) 'unknown-after-restart))
         (should (eq (plist-get (car (che-execution-record-attempts loaded))
                                :status)
                     'unknown-after-restart))
         (should-not (plist-get (che-execution--last-attempt loaded) :ended-at))
         (should-not (plist-get (che-execution--last-attempt loaded) :exit-code))
         (should-not (che-execution-record-native-handle loaded))
         (let ((attempts (copy-tree (che-execution-record-attempts loaded)))
               (saved (with-temp-buffer
                        (insert-file-contents-literally (che-execution--record-file "execution-stale"))
                        (buffer-string))))
           (cl-letf (((symbol-function 'make-process)
                      (lambda (&rest _args) (error "must not replay")))
                     ((symbol-function 'che-event-emit)
                      (lambda (&rest _args) (error "must not repeat recovery"))))
             (should (= (che-execution-load) 1)))
           (should (equal attempts (che-execution-record-attempts
                                   (che-execution-get "execution-stale"))))
           (should (equal saved (with-temp-buffer
                                 (insert-file-contents-literally (che-execution--record-file "execution-stale"))
                                 (buffer-string))))))))))

(ert-deftest che-execution-restart-preserves-known-completion-and-event-uncertainty ()
  "Known exit evidence survives; only the stale running record emits recovery."
  (che-test-with-temp-dir
   (let ((che-execution-directory (expand-file-name "executions/" che-state-dir))
         (che-execution--records (make-hash-table :test 'equal))
         (che-execution--backends (make-hash-table :test 'eq)) events)
     (che-execution-install-local-backend)
     (dolist (status '(completed running))
       (let* ((id (symbol-name status))
              (request (che-execution-request-create
                        :id id :command '("printf" "never") :directory temp-dir
                        :idempotency 'non-idempotent))
              (attempt (list :number 1 :status status :started-at 1
                             :ended-at (and (eq status 'completed) 2)
                             :exit-code (and (eq status 'completed) 0))))
         (puthash id (che-execution-record-create
                      :id id :request request :status status :created-at 1
                      :updated-at 2 :attempts (list attempt))
                  che-execution--records)))
     (che-execution-test--save)
     (clrhash che-execution--records)
     (cl-letf (((symbol-function 'che-event-emit)
                (lambda (type &rest fields) (push (cons type fields) events)))
               ((symbol-function 'make-process)
                (lambda (&rest _args) (error "must not start"))))
       (should (= (che-execution-load) 2))
       (che-execution-test--settled (che-execution-get "running")))
     (let ((known (che-execution-get "completed")))
       (should (eq (che-execution-record-status known) 'completed))
       (should (= (plist-get (che-execution--last-attempt known) :ended-at) 2))
       (should (= (plist-get (che-execution--last-attempt known) :exit-code) 0)))
     (should (= (length events) 1))
     (should (eq (caar events) 'execution-interrupted))
     (should (equal (alist-get 'status (plist-get (cdar events) :payload))
                    "unknown-after-restart"))
     (should-error (che-execution-retry (che-execution-get "running"))
                   :type 'che-execution-renewal-required))))

(ert-deftest che-execution-restart-refuses-malformed-running-attempt-before-publication ()
  "Recovery cannot manufacture an attempt or replace current state on refusal."
  (che-test-with-temp-dir
   (let ((che-execution-directory (expand-file-name "executions/" che-state-dir))
         (che-execution--records (make-hash-table :test 'equal))
         (che-execution--backends (make-hash-table :test 'eq)))
     (che-execution-install-local-backend)
     (dolist (attempts '(nil
                        ((:number 1 :status completed :started-at 1 :exit-code 0))
                        ((:number 1 :status running :started-at 1 :ended-at 2 :exit-code 0))))
       (let* ((request (che-execution-request-create
                        :id "stale" :command '("printf" "never") :directory temp-dir))
              (record (che-execution-record-create
                       :id "stale" :request request :status 'running
                       :created-at 1 :updated-at 1 :attempts attempts))
              (current (che-execution-record-create :id "current")))
         (clrhash che-execution--records)
         (puthash "stale" record che-execution--records)
         (che-execution-test--save)
         (clrhash che-execution--records)
         (puthash "current" current che-execution--records)
         (should (equal
                  (cdr (should-error (che-execution-load)
                                     :type 'che-execution-invalid-request))
                  '("running execution requires a running latest attempt without terminal evidence")))
         (should (= (hash-table-count che-execution--records) 1))
         (should (eq current (che-execution-get "current"))))))))

(ert-deftest che-execution-load-rejects-unknown-durable-fields ()
  "Execution persistence accepts only its sole current structure."
  (che-test-with-temp-dir
   (let ((che-execution-directory (expand-file-name "executions/" che-state-dir))
         (che-execution--records (make-hash-table :test 'equal))
         (live (che-execution-record-create :id "live")))
     (puthash "live" live che-execution--records)
     (make-directory che-execution-directory t)
     (with-temp-file (expand-file-name "records.json" che-execution-directory)
       (insert "{\"records\":[],\"unexpected\":true}"))
     (should-error (che-execution-load)
                   :type 'che-execution-invalid-request)
     (should (eq live (gethash "live" che-execution--records)))
     (should (file-exists-p (expand-file-name "records.json" che-execution-directory))))))

(ert-deftest che-execution-decoders-reject-unknown-durable-fields ()
  "Nested execution structures cannot silently discard unknown data."
  (let ((request
         (append
          (che-execution--request-to-json
           (che-execution-request-create
            :id "execution-current" :command '("true") :directory "/tmp"))
          '((unexpected . t))))
        (attempt
         '((number . 1) (status . "completed") (startedAt . 1) (endedAt . 2)
           (exitCode . 0) (reason . nil) (unexpected . t))))
    (should-error (che-execution--request-from-json request)
                  :type 'che-execution-invalid-request)
    (should-error (che-execution--attempt-from-json attempt)
                  :type 'che-execution-invalid-request)))

(ert-deftest che-execution-decoders-never-fill-obsolete-defaults ()
  "Missing persisted values cannot become local or interrupted execution."
  (let ((request
         (che-execution--request-to-json
          (che-execution-request-create
           :id "execution-current" :command '("true") :directory "/tmp")))
        (attempt
         '((number . 1) (status . "completed") (startedAt . 1) (endedAt . 2)
           (exitCode . 0) (reason . nil))))
    (dolist (field '(id backend idempotency policy))
      (let ((invalid (copy-tree request)))
        (setf (alist-get field invalid) nil)
        (should-error (che-execution--request-from-json invalid)
                      :type 'che-execution-invalid-request)))
    (dolist (field '(number status))
      (let ((invalid (copy-tree attempt)))
        (setf (alist-get field invalid) nil)
        (should-error (che-execution--attempt-from-json invalid)
                      :type 'che-execution-invalid-request)))))

(ert-deftest che-execution-non-idempotent-retry-needs-renewed-permission ()
  "A completed external effect cannot be repeated by a bare retry."
  (che-test-with-temp-dir
   (let ((che-execution-directory (expand-file-name "executions/" che-state-dir))
         (che-execution--records (make-hash-table :test 'equal))
         (che-execution--backends (make-hash-table :test 'eq)))
     (che-execution-install-local-backend)
     (let* ((request
             (che-execution-request-create
              :command (list shell-file-name shell-command-switch "exit 0")
              :directory temp-dir
              :idempotency 'non-idempotent))
            (record (che-execution-start request)))
       (che-execution-test--wait record)
       (should-error (che-execution-retry record)
                     :type 'che-execution-renewal-required)
       (che-execution-retry record :renewed-permission t)
       (che-execution-test--wait record)
       (should (eq (che-execution-record-status record) 'completed))
       (should (= (length (che-execution-record-attempts record)) 2))))))

(ert-deftest che-execution-cancel-wins-over-the-process-sentinel ()
  "Cancellation remains canceled even when deleting the process runs sentinel."
  (che-test-with-temp-dir
   (let ((che-execution-directory (expand-file-name "executions/" che-state-dir))
         (che-execution--records (make-hash-table :test 'equal))
         (che-execution--backends (make-hash-table :test 'eq)))
     (che-execution-install-local-backend)
     (let ((record
            (che-execution-start
             (che-execution-request-create
              :command (list shell-file-name shell-command-switch "sleep 5")
              :directory temp-dir
              :idempotency 'idempotent))))
       (should (che-execution-live-p record))
       (che-execution-test--settled record)
       (let ((native (che-execution-native-handle record)))
         (should (process-live-p native))
         (che-execution-cancel record "test cancellation")
         (should-not (process-live-p native)))
       (che-execution-test--settled record)
       (should (eq (che-execution-record-status record) 'canceled))
       (should-not (che-execution-live-p record))))))

(ert-deftest che-execution-task-adapters-have-no-private-process-creation ()
  "Task adapters route process creation through the execution backend."
  (dolist (file '("lisp/tools/che-tool-shell.el"
                  "lisp/tools/che-work.el"
                  "lisp/tools/che-subagent.el"
                  "lisp/tools/che-mcp.el"))
    (with-temp-buffer
      (insert-file-contents file)
      (should-not (re-search-forward "(make-process\\_>" nil t)))))

(provide 'test-che-execution)
;;; test-che-execution.el ends here
