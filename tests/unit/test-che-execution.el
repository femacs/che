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
         (insert-file-contents (che-execution--state-file))
         (should (search-forward "VISIBLE_NAME" nil t))
         (should-not (search-forward "secret-value" nil t)))))))

(ert-deftest che-execution-restart-interrupts-without-starting-anything ()
  "Loading a running attempt records interruption and creates no process."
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
       (che-execution-save)
       (clrhash che-execution--records)
       (let ((started nil))
         (cl-letf (((symbol-function 'make-process)
                    (lambda (&rest _args)
                      (setq started t)
                      (error "must not start"))))
           (should (= (che-execution-load) 1)))
         (should-not started))
       (let ((loaded (che-execution-get "execution-stale")))
         (should (eq (che-execution-record-status loaded) 'interrupted))
         (should (eq (plist-get (car (che-execution-record-attempts loaded))
                                :status)
                     'interrupted))
         (should-not (che-execution-record-native-handle loaded)))))))

(ert-deftest che-execution-load-rejects-unknown-durable-fields ()
  "Execution persistence accepts only its sole current structure."
  (che-test-with-temp-dir
   (let ((che-execution-directory (expand-file-name "executions/" che-state-dir))
         (che-execution--records (make-hash-table :test 'equal))
         (live (che-execution-record-create :id "live")))
     (puthash "live" live che-execution--records)
     (make-directory che-execution-directory t)
     (with-temp-file (che-execution--state-file)
       (insert "{\"records\":[],\"unexpected\":true}"))
     (should-error (che-execution-load)
                   :type 'che-execution-invalid-request)
     (should (eq live (gethash "live" che-execution--records)))
     (should (file-exists-p (che-execution--state-file))))))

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
       (che-execution-cancel record "test cancellation")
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
