;;; test-che-execution-persistence.el --- Native persistence integration -*- lexical-binding: t; -*-
(require 'ert)
(require 'test-helper)
(require 'che-execution)
(declare-function che-execution-store-test--wait "test-che-execution-store" (predicate))
(declare-function che-execution-store-test--fault-worker "test-che-execution-store" (root forms))

(defmacro che-execution-persistence-test--fixture (&rest body)
  "Run BODY with owned native effects and an isolated persistence root."
  (declare (indent 0))
  `(che-test-with-temp-dir
    (let ((che-execution--records (make-hash-table :test 'equal))
          (che-execution--backends (make-hash-table :test 'eq))
          (che-execution-auto-save t))
      (che-execution-install-local-backend)
      (unwind-protect (progn ,@body)
        (maphash (lambda (_id record)
                   (when (che-execution-live-p record) (ignore-errors (che-execution-cancel record))))
                 che-execution--records)))))

(defun che-execution-persistence-test--read (id)
  "Read the exact committed fixture record for ID."
  (with-temp-buffer
    (insert-file-contents (che-execution--record-file id))
    (json-parse-string (buffer-string) :object-type 'alist)))

(ert-deftest che-execution-persistence-native-ack-and-responsive-ordered-close ()
  "No parent disk writes/history scan; native and success follow separate ACKs."
  (che-execution-persistence-test--fixture
    (let* ((root che-execution-directory)
           (che-execution-store--worker-file
            (che-execution-store-test--fault-worker
             temp-dir '((advice-add 'write-region :before
                                    (lambda (_start _end file &rest _)
                                      (when (string-match-p "\\.record-" file) (sleep-for 0.15)))))))
           (serializer (symbol-function 'che-execution--record-to-json))
           (serializations 0) (ticks 0) timer record ready outcomes)
      (dotimes (index 250)
        (puthash (format "history-%s" index)
                 (che-execution-record-create :id (format "history-%s" index) :status 'completed)
                 che-execution--records))
      (should-not (file-exists-p root))
      (unwind-protect
          (cl-letf (((symbol-function 'write-region) (lambda (&rest _) (ert-fail "Parent disk write")))
                    ((symbol-function 'directory-files) (lambda (&rest _) (ert-fail "Parent history scan")))
                    ((symbol-function 'che-event-emit) #'ignore)
                    ((symbol-function 'che-execution--record-to-json)
                     (lambda (value)
                       (should (equal (che-execution-record-id value) "fresh"))
                       (cl-incf serializations) (funcall serializer value))))
            (setq timer (run-at-time .005 .005 (lambda () (cl-incf ticks))))
            (cl-letf (((symbol-function 'accept-process-output)
                       (lambda (&rest _) (ert-fail "Admission blocked the event loop"))))
              (setq record (che-execution-start
                            (che-execution-request-create :id "fresh" :command '("/usr/bin/true"))
                            :on-start (lambda (_record _native) (setq ready t))
                            :sentinel (lambda (&rest _) (push 'completed outcomes)))))
            (should (che-execution-record-pending-start record))
            (should (che-execution-live-p record))
            (should-not (che-execution-native-handle record))
            (should-error (che-execution-close #'ignore))
            (should-error (che-execution-load) :type 'che-execution-invalid-request)
            ;; Directory and persistence settings can change outside the owning attempt.
            (let ((che-execution-directory (expand-file-name "foreign/" temp-dir))
                  (che-execution-auto-save nil))
              (che-execution-store-test--wait (lambda () (che-execution-record-pending-finish record)))
              (should ready)
              (should-not outcomes)
              (should (eq (che-execution-record-status record) 'running))
              (let ((che-execution-directory root))
                (che-execution-close (lambda (status) (push status outcomes))))
              (che-execution-store-test--wait (lambda () (memq 'closed outcomes)))
              (should-not (file-exists-p che-execution-directory)))
            (should (= serializations 2))
            (should (> ticks 20))
            (should (equal (nreverse outcomes) '(completed closed)))
            (should (eq (che-execution-record-status record) 'completed)))
        (when timer (cancel-timer timer)))
      (should (= (file-modes root) #o700))
      (should (= (file-modes (expand-file-name "records" root)) #o700))
      (should (= (file-modes (che-execution--record-file "fresh")) #o600))
      (should (equal (alist-get 'status (che-execution-persistence-test--read "fresh")) "completed")))))

(ert-deftest che-execution-persistence-native-cancel-before-admission-no-effects ()
  "Cancel a logical owner before native readiness; late ACK cannot create effects."
  (che-execution-persistence-test--fixture
    (let* ((marker (expand-file-name "must-not-exist" temp-dir)) ready closed
           (record (che-execution-start
                    (che-execution-request-create :id "pending-cancel" :command (list "/usr/bin/touch" marker))
                    :on-start (lambda (&rest _) (setq ready t)))))
      (should (che-execution-live-p record))
      (cl-letf (((symbol-function 'accept-process-output) (lambda (&rest _) (ert-fail "Cancellation waited"))))
        (che-execution-cancel record))
      (should-not (che-execution-record-pending-start record))
      (should (che-execution-record-pending-finish record))
      (should-error (che-execution-retry record :renewed-permission t))
      (che-execution-close (lambda (status) (setq closed status)))
      (che-execution-store-test--wait (lambda () closed))
      (should (eq closed 'closed))
      (should-not ready)
      (should-not (file-exists-p marker))
      (should (eq (che-execution-record-status record) 'canceled))
      (should (equal (alist-get 'status (che-execution-persistence-test--read "pending-cancel")) "canceled")))))

(ert-deftest che-execution-persistence-native-lost-admission-ack-blocks-effects ()
  "A visible running record and worker exit zero cannot authorize native effects."
  (che-execution-persistence-test--fixture
    (let* ((che-execution-store--worker-file
            (che-execution-store-test--fault-worker
             temp-dir '((advice-add 'rename-file :after
                                    (lambda (_source target &rest _)
                                      (when (string-suffix-p ".json" target) (kill-emacs 0)))))))
           (marker (expand-file-name "must-not-exist" temp-dir))
           (errors 0) ready
           (record (che-execution-start
                    (che-execution-request-create :id "unknown-admission" :command (list "/usr/bin/touch" marker)
                                                  :idempotency 'read-only)
                    :on-start (lambda (&rest _) (setq ready t))
                    :on-error (lambda (&rest _) (cl-incf errors)))))
      (che-execution-store-test--wait (lambda () (> errors 0)))
      (should (= errors 1))
      (should-not ready)
      (should-not (file-exists-p marker))
      (should (che-execution-record-settlement-error record))
      (should-not (che-execution-live-p record))
      (should-error (che-execution-retry record :renewed-permission t))
      (should (equal (alist-get 'status (che-execution-persistence-test--read "unknown-admission")) "running"))
      (should (file-directory-p (expand-file-name ".writer" che-execution-directory))))))

(ert-deftest che-execution-persistence-native-lost-terminal-ack-no-success-replay ()
  "An actual effect and committed-looking terminal file still need the exact ACK."
  (che-execution-persistence-test--fixture
    (let* ((che-execution-store--worker-file
            (che-execution-store-test--fault-worker
             temp-dir '((defvar fixture-record-writes 0)
                        (advice-add 'rename-file :after
                                    (lambda (_source target &rest _)
                                      (when (and (string-suffix-p ".json" target)
                                                 (= (cl-incf fixture-record-writes) 2))
                                        (kill-emacs 0)))))))
           (marker (expand-file-name "actual-effect" temp-dir))
           (errors 0) (successes 0)
           (record (che-execution-start
                    (che-execution-request-create :id "unknown-terminal" :command (list "/usr/bin/touch" marker))
                    :on-error (lambda (&rest _) (cl-incf errors))
                    :sentinel (lambda (&rest _) (cl-incf successes)))))
      (che-execution-store-test--wait (lambda () (> errors 0)))
      (should (file-exists-p marker))
      (should (= errors 1))
      (should (= successes 0))
      (should (che-execution-record-settlement-error record))
      (should-not (che-execution-record-pending-finish record))
      (should-error (che-execution-retry record :renewed-permission t))
      (should (equal (alist-get 'status (che-execution-persistence-test--read "unknown-terminal")) "completed")))))

(ert-deftest che-execution-persistence-native-preserves-refused-aggregate-state ()
  "The new writer cannot quietly discard or migrate noncanonical history."
  (che-execution-persistence-test--fixture
    (make-directory che-execution-directory)
    (let ((file (expand-file-name "records.json" che-execution-directory)) (errors 0))
      (with-temp-file file (insert "retained historical evidence"))
      (should-error (che-execution-load) :type 'che-execution-invalid-request)
      (let ((record (che-execution-start
                     (che-execution-request-create :id "refused" :command '("/usr/bin/true"))
                     :on-error (lambda (&rest _) (cl-incf errors)))))
        (che-execution-store-test--wait (lambda () (> errors 0)))
        (should-not (che-execution-native-handle record))
        (should (che-execution-record-settlement-error record)))
      (with-temp-buffer (insert-file-contents file)
                        (should (equal (buffer-string) "retained historical evidence")))
      (should-not (file-directory-p (expand-file-name "records" che-execution-directory))))))


(ert-deftest che-execution-persistence-native-freezes-inherited-spawn-environment ()
  "A deferred spawn uses admission-time environment, excluded from durable bytes."
  (che-execution-persistence-test--fixture
    (let* ((marker (expand-file-name "environment-result" temp-dir)) record)
      (let ((process-environment (cons "CHE_FIXTURE_ENV=before" process-environment)))
        (setq record
              (che-execution-start
               (che-execution-request-create
                :id "frozen-environment"
                :command (list "/bin/sh" "-c"
                               (concat "printf %s \"$CHE_FIXTURE_ENV\" > " (shell-quote-argument marker)))))))
      (let ((process-environment (cons "CHE_FIXTURE_ENV=after" process-environment)))
        (che-execution-store-test--wait (lambda () (eq (che-execution-record-status record) 'completed))))
      (with-temp-buffer (insert-file-contents marker)
                        (should (equal (buffer-string) "before")))
      (with-temp-buffer (insert-file-contents (che-execution--record-file "frozen-environment"))
                        (should-not (search-forward "CHE_FIXTURE_ENV=before" nil t))))))


(ert-deftest che-execution-persistence-native-freezes-caller-owned-request ()
  "Mutation after admission cannot replace the command or change request metadata."
  (che-execution-persistence-test--fixture
    (let* ((marker (expand-file-name "approved-effect" temp-dir))
           (other (expand-file-name "changed-effect" temp-dir))
           (metadata (list (cons 'fixture "before")))
           (request (che-execution-request-create
                     :id "frozen-request" :command (list "/usr/bin/touch" marker) :metadata metadata))
           (record (che-execution-start request)))
      (setf (che-execution-request-command request) (list "/usr/bin/touch" other))
      (setcdr (car metadata) "after")
      (che-execution-store-test--wait (lambda () (eq (che-execution-record-status record) 'completed)))
      (should (file-exists-p marker))
      (should-not (file-exists-p other))
      (should (equal (alist-get 'fixture (che-execution-request-metadata
                                         (che-execution-record-request record))) "before")))))

(provide 'test-che-execution-persistence)
;;; test-che-execution-persistence.el ends here
