;;; test-che-closeout.el --- Composed closeout tests -*- lexical-binding: t; -*-

(require 'ert)
(require 'test-helper)
(require 'che-closeout)

(defconst che-closeout-test--conditions
  '(((name . "remote-merged") (scope . "remote")
     (required . t) (retryPolicy . "observe"))
    ((name . "workspace-released") (scope . "workspace")
     (required . t) (retryPolicy . "idempotent"))))

(defmacro che-closeout-test--isolated (&rest body)
  "Run BODY with isolated closeout and wire persistence."
  `(che-test-with-temp-dir
    (let ((che-session-wire--sequences (make-hash-table :test 'equal))
          (che-session-wire--sizes (make-hash-table :test 'equal)))
      ,@body)))

(ert-deftest che-closeout-composes-independent-postconditions-across-reload ()
  "Independent results remain partial until every required condition passes."
  (che-closeout-test--isolated
   (let* ((opened (che-closeout-open
                   "session-a" "task-a" "run-a"
                   che-closeout-test--conditions :id "closeout-a"))
          (remote (che-closeout-record-condition
                   "session-a" "closeout-a"
                   (che-closeout-revision opened) "remote-merged" 'satisfied
                   :evidence-id "remote:merge:abc"))
          (partial (che-closeout-record-condition
                    "session-a" "closeout-a"
                    (che-closeout-revision remote) "workspace-released" 'failed
                    :error "workspace still exists")))
     (should (eq (che-closeout-status partial) 'partial))
     (let ((loaded (che-closeout-get "session-a" "closeout-a")))
       (should (= (che-closeout-revision loaded) 3))
       (should (eq (che-closeout-status loaded) 'partial))))))

(ert-deftest che-closeout-persistence-has-one-unversioned-shape ()
  "Closeout snapshots have exact fields and reject the former envelope."
  (che-closeout-test--isolated
   (let* ((opened (che-closeout-open
                   "session-shape" "task-shape" "run-shape"
                   che-closeout-test--conditions :id "closeout-shape"))
          (record (che-closeout-to-alist opened)))
     (should-not (assoc 'schemaVersion record))
     (should (equal (sort (mapcar #'car record)
                          (lambda (left right)
                            (string< (symbol-name left) (symbol-name right))))
                    (sort (copy-sequence che-closeout-record-fields)
                          (lambda (left right)
                            (string< (symbol-name left) (symbol-name right))))))
     (should-error
      (che-closeout-from-alist (cons '(schemaVersion . 1) record))
      :type 'che-closeout-invalid))))

(ert-deftest che-closeout-idempotent-retry-observes-before-execution ()
  "Recovery observes first and executes an idempotent effect at most once."
  (che-closeout-test--isolated
   (let* ((opened (che-closeout-open
                   "session-a" "task-a" "run-a"
                   che-closeout-test--conditions :id "closeout-a"))
          (remote (che-closeout-record-condition
                   "session-a" "closeout-a"
                   (che-closeout-revision opened) "remote-merged" 'satisfied
                   :evidence-id "remote:merge:abc"))
          (failed (che-closeout-record-condition
                   "session-a" "closeout-a"
                   (che-closeout-revision remote) "workspace-released" 'failed
                   :error "not released"))
          (released nil)
          calls)
     (let ((completed
            (che-closeout-retry-condition
             "session-a" "closeout-a" (che-closeout-revision failed)
             "workspace-released"
             (lambda ()
               (push 'observe calls)
               (if released
                   '(:satisfied t :evidence-id "workspace:absent")
                 '(:satisfied nil)))
             (lambda ()
               (push 'execute calls)
               (setq released t)))))
       (should (equal (nreverse calls) '(observe execute observe)))
       (should (eq (che-closeout-status completed) 'completed))
       (should (equal
                (che-closeout-condition-evidence-id
                 (che-closeout--condition completed "workspace-released"))
                "workspace:absent"))
       (setq calls nil)
       (should
        (equal
         (che-closeout-to-alist completed)
         (che-closeout-to-alist
          (che-closeout-retry-condition
           "session-a" "closeout-a"
           (che-closeout-revision completed) "workspace-released"
           (lambda () (push 'observe calls) t)
           (lambda () (push 'execute calls))))))
       (should-not calls)))))

(ert-deftest che-closeout-observe-policy-never-executes-an-effect ()
  "An observe-only retry reports absence without invoking an executor."
  (che-closeout-test--isolated
   (let* ((opened (che-closeout-open
                   "session-a" "task-a" "run-a"
                   che-closeout-test--conditions :id "closeout-a"))
          executed
          (failed
           (che-closeout-retry-condition
            "session-a" "closeout-a" (che-closeout-revision opened)
            "remote-merged" (lambda () '(:satisfied nil :summary "absent"))
            (lambda () (setq executed t)))))
     (should-not executed)
     (should (eq (che-closeout-status failed) 'partial))
     (should (equal
              (che-closeout-condition-error
               (che-closeout--condition failed "remote-merged"))
              "Observed postcondition is not satisfied.")))))

(ert-deftest che-closeout-refuses-unsafe-and-stale-retries ()
  "Non-idempotent and stale recovery attempts cannot perform effects."
  (che-closeout-test--isolated
   (let* ((conditions
           '(((name . "agent-ended") (scope . "remote")
              (required . t) (retryPolicy . "never"))))
          (opened (che-closeout-open
                   "session-a" "task-a" "run-a" conditions
                   :id "closeout-a"))
          executed)
     (should-error
      (che-closeout-retry-condition
       "session-a" "closeout-a" (che-closeout-revision opened)
       "agent-ended" (lambda () nil) (lambda () (setq executed t)))
      :type 'che-closeout-unsafe-retry)
     (should-not executed)
     (let ((failed (che-closeout-record-condition
                    "session-a" "closeout-a"
                    (che-closeout-revision opened) "agent-ended" 'failed
                    :error "owner lost")))
       (should-error
        (che-closeout-record-condition
         "session-a" "closeout-a" (che-closeout-revision opened)
         "agent-ended" 'satisfied :evidence-id "late:evidence")
        :type 'che-closeout-stale)
       (should (= (che-closeout-revision failed)
                  (che-closeout-revision
                   (che-closeout-get "session-a" "closeout-a"))))))))

(ert-deftest che-closeout-open-replays-only-the-same-declaration ()
  "A reused identity is idempotent only for an identical declaration."
  (che-closeout-test--isolated
   (let ((opened (che-closeout-open
                  "session-a" "task-a" "run-a"
                  che-closeout-test--conditions :id "closeout-a"
                  :plan-id "plan-a" :workspace-id "workspace-a")))
     (should (equal
              (che-closeout-to-alist opened)
              (che-closeout-to-alist
               (che-closeout-open
                "session-a" "task-a" "run-a"
                che-closeout-test--conditions :id "closeout-a"
                :plan-id "plan-a" :workspace-id "workspace-a"))))
     (should-error
     (che-closeout-open
       "session-a" "task-b" "run-a" che-closeout-test--conditions
       :id "closeout-a" :plan-id "plan-a" :workspace-id "workspace-a")
      :type 'che-closeout-invalid)
     (should-not (file-locked-p (che-closeout--file "session-a"))))))

(ert-deftest che-closeout-satisfied-evidence-is-immutable ()
  "A satisfied condition accepts exact replay but rejects evidence rewriting."
  (che-closeout-test--isolated
   (let* ((opened (che-closeout-open
                   "session-a" "task-a" "run-a"
                   che-closeout-test--conditions :id "closeout-a"))
          (satisfied
           (che-closeout-record-condition
            "session-a" "closeout-a" (che-closeout-revision opened)
            "remote-merged" 'satisfied :evidence-id "remote:merge:abc")))
     (should (= (che-closeout-revision satisfied)
                (che-closeout-revision
                 (che-closeout-record-condition
                  "session-a" "closeout-a"
                  (che-closeout-revision satisfied) "remote-merged" 'satisfied
                  :evidence-id "remote:merge:abc"))))
     (should-error
      (che-closeout-record-condition
       "session-a" "closeout-a" (che-closeout-revision satisfied)
       "remote-merged" 'satisfied :evidence-id "remote:merge:def")
      :type 'che-closeout-invalid-transition))))

(ert-deftest che-closeout-only-ignores-an-unterminated-torn-tail ()
  "A malformed complete record fails closed instead of disappearing."
  (che-closeout-test--isolated
   (let* ((closeout
           (che-closeout-open
            "session-tail" "task-tail" "run-tail"
            '(((name . "agent-termination") (scope . "remote")
               (required . t) (retryPolicy . "never")))))
          (file (che-closeout--file "session-tail")))
     (write-region "{\"torn\":" nil file t 'silent)
     (should (equal (che-closeout-id closeout)
                    (che-closeout-id
                     (che-closeout-get "session-tail"
                                        (che-closeout-id closeout)))))
     (write-region "}\n" nil file t 'silent)
     (should-error (che-closeout-list "session-tail")
                   :type 'che-closeout-invalid))))

(ert-deftest che-closeout-bounds-one-declaration ()
  "A caller cannot make event and shelf projections unbounded."
  (che-closeout-test--isolated
   (let ((che-closeout-max-conditions 1))
     (should-error
      (che-closeout-open
       "session-bounded" "task-bounded" "run-bounded"
       '(((name . "first") (scope . "local")
          (required . t) (retryPolicy . "never"))
         ((name . "second") (scope . "local")
          (required . t) (retryPolicy . "never"))))
      :type 'che-closeout-invalid))))

(provide 'test-che-closeout)
;;; test-che-closeout.el ends here
