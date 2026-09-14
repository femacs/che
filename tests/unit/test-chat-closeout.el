;;; test-chat-closeout.el --- Composed closeout tests -*- lexical-binding: t; -*-

(require 'ert)
(require 'test-helper)
(require 'chat-closeout)

(defconst chat-closeout-test--conditions
  '(((name . "remote-merged") (scope . "remote")
     (required . t) (retryPolicy . "observe"))
    ((name . "workspace-released") (scope . "workspace")
     (required . t) (retryPolicy . "idempotent"))))

(defmacro chat-closeout-test--isolated (&rest body)
  "Run BODY with isolated closeout and wire persistence."
  `(chat-test-with-temp-dir
    (let ((chat-session-wire--sequences (make-hash-table :test 'equal))
          (chat-session-wire--sizes (make-hash-table :test 'equal)))
      ,@body)))

(ert-deftest chat-closeout-composes-independent-postconditions-across-reload ()
  "Independent results remain partial until every required condition passes."
  (chat-closeout-test--isolated
   (let* ((opened (chat-closeout-open
                   "session-a" "task-a" "run-a"
                   chat-closeout-test--conditions :id "closeout-a"))
          (remote (chat-closeout-record-condition
                   "session-a" "closeout-a"
                   (chat-closeout-revision opened) "remote-merged" 'satisfied
                   :evidence-id "remote:merge:abc"))
          (partial (chat-closeout-record-condition
                    "session-a" "closeout-a"
                    (chat-closeout-revision remote) "workspace-released" 'failed
                    :error "workspace still exists")))
     (should (eq (chat-closeout-status partial) 'partial))
     (let ((loaded (chat-closeout-get "session-a" "closeout-a")))
       (should (= (chat-closeout-revision loaded) 3))
       (should (eq (chat-closeout-status loaded) 'partial))))))

(ert-deftest chat-closeout-persistence-has-one-unversioned-shape ()
  "Closeout snapshots have exact fields and reject the former envelope."
  (chat-closeout-test--isolated
   (let* ((opened (chat-closeout-open
                   "session-shape" "task-shape" "run-shape"
                   chat-closeout-test--conditions :id "closeout-shape"))
          (record (chat-closeout-to-alist opened)))
     (should-not (assoc 'schemaVersion record))
     (should (equal (sort (mapcar #'car record)
                          (lambda (left right)
                            (string< (symbol-name left) (symbol-name right))))
                    (sort (copy-sequence chat-closeout-record-fields)
                          (lambda (left right)
                            (string< (symbol-name left) (symbol-name right))))))
     (should-error
      (chat-closeout-from-alist (cons '(schemaVersion . 1) record))
      :type 'chat-closeout-invalid))))

(ert-deftest chat-closeout-idempotent-retry-observes-before-execution ()
  "Recovery observes first and executes an idempotent effect at most once."
  (chat-closeout-test--isolated
   (let* ((opened (chat-closeout-open
                   "session-a" "task-a" "run-a"
                   chat-closeout-test--conditions :id "closeout-a"))
          (remote (chat-closeout-record-condition
                   "session-a" "closeout-a"
                   (chat-closeout-revision opened) "remote-merged" 'satisfied
                   :evidence-id "remote:merge:abc"))
          (failed (chat-closeout-record-condition
                   "session-a" "closeout-a"
                   (chat-closeout-revision remote) "workspace-released" 'failed
                   :error "not released"))
          (released nil)
          calls)
     (let ((completed
            (chat-closeout-retry-condition
             "session-a" "closeout-a" (chat-closeout-revision failed)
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
       (should (eq (chat-closeout-status completed) 'completed))
       (should (equal
                (chat-closeout-condition-evidence-id
                 (chat-closeout--condition completed "workspace-released"))
                "workspace:absent"))
       (setq calls nil)
       (should
        (equal
         (chat-closeout-to-alist completed)
         (chat-closeout-to-alist
          (chat-closeout-retry-condition
           "session-a" "closeout-a"
           (chat-closeout-revision completed) "workspace-released"
           (lambda () (push 'observe calls) t)
           (lambda () (push 'execute calls))))))
       (should-not calls)))))

(ert-deftest chat-closeout-observe-policy-never-executes-an-effect ()
  "An observe-only retry reports absence without invoking an executor."
  (chat-closeout-test--isolated
   (let* ((opened (chat-closeout-open
                   "session-a" "task-a" "run-a"
                   chat-closeout-test--conditions :id "closeout-a"))
          executed
          (failed
           (chat-closeout-retry-condition
            "session-a" "closeout-a" (chat-closeout-revision opened)
            "remote-merged" (lambda () '(:satisfied nil :summary "absent"))
            (lambda () (setq executed t)))))
     (should-not executed)
     (should (eq (chat-closeout-status failed) 'partial))
     (should (equal
              (chat-closeout-condition-error
               (chat-closeout--condition failed "remote-merged"))
              "Observed postcondition is not satisfied.")))))

(ert-deftest chat-closeout-refuses-unsafe-and-stale-retries ()
  "Non-idempotent and stale recovery attempts cannot perform effects."
  (chat-closeout-test--isolated
   (let* ((conditions
           '(((name . "agent-ended") (scope . "remote")
              (required . t) (retryPolicy . "never"))))
          (opened (chat-closeout-open
                   "session-a" "task-a" "run-a" conditions
                   :id "closeout-a"))
          executed)
     (should-error
      (chat-closeout-retry-condition
       "session-a" "closeout-a" (chat-closeout-revision opened)
       "agent-ended" (lambda () nil) (lambda () (setq executed t)))
      :type 'chat-closeout-unsafe-retry)
     (should-not executed)
     (let ((failed (chat-closeout-record-condition
                    "session-a" "closeout-a"
                    (chat-closeout-revision opened) "agent-ended" 'failed
                    :error "owner lost")))
       (should-error
        (chat-closeout-record-condition
         "session-a" "closeout-a" (chat-closeout-revision opened)
         "agent-ended" 'satisfied :evidence-id "late:evidence")
        :type 'chat-closeout-stale)
       (should (= (chat-closeout-revision failed)
                  (chat-closeout-revision
                   (chat-closeout-get "session-a" "closeout-a"))))))))

(ert-deftest chat-closeout-open-replays-only-the-same-declaration ()
  "A reused identity is idempotent only for an identical declaration."
  (chat-closeout-test--isolated
   (let ((opened (chat-closeout-open
                  "session-a" "task-a" "run-a"
                  chat-closeout-test--conditions :id "closeout-a"
                  :plan-id "plan-a" :workspace-id "workspace-a")))
     (should (equal
              (chat-closeout-to-alist opened)
              (chat-closeout-to-alist
               (chat-closeout-open
                "session-a" "task-a" "run-a"
                chat-closeout-test--conditions :id "closeout-a"
                :plan-id "plan-a" :workspace-id "workspace-a"))))
     (should-error
     (chat-closeout-open
       "session-a" "task-b" "run-a" chat-closeout-test--conditions
       :id "closeout-a" :plan-id "plan-a" :workspace-id "workspace-a")
      :type 'chat-closeout-invalid)
     (should-not (file-locked-p (chat-closeout--file "session-a"))))))

(ert-deftest chat-closeout-satisfied-evidence-is-immutable ()
  "A satisfied condition accepts exact replay but rejects evidence rewriting."
  (chat-closeout-test--isolated
   (let* ((opened (chat-closeout-open
                   "session-a" "task-a" "run-a"
                   chat-closeout-test--conditions :id "closeout-a"))
          (satisfied
           (chat-closeout-record-condition
            "session-a" "closeout-a" (chat-closeout-revision opened)
            "remote-merged" 'satisfied :evidence-id "remote:merge:abc")))
     (should (= (chat-closeout-revision satisfied)
                (chat-closeout-revision
                 (chat-closeout-record-condition
                  "session-a" "closeout-a"
                  (chat-closeout-revision satisfied) "remote-merged" 'satisfied
                  :evidence-id "remote:merge:abc"))))
     (should-error
      (chat-closeout-record-condition
       "session-a" "closeout-a" (chat-closeout-revision satisfied)
       "remote-merged" 'satisfied :evidence-id "remote:merge:def")
      :type 'chat-closeout-invalid-transition))))

(ert-deftest chat-closeout-only-ignores-an-unterminated-torn-tail ()
  "A malformed complete record fails closed instead of disappearing."
  (chat-closeout-test--isolated
   (let* ((closeout
           (chat-closeout-open
            "session-tail" "task-tail" "run-tail"
            '(((name . "agent-termination") (scope . "remote")
               (required . t) (retryPolicy . "never")))))
          (file (chat-closeout--file "session-tail")))
     (write-region "{\"torn\":" nil file t 'silent)
     (should (equal (chat-closeout-id closeout)
                    (chat-closeout-id
                     (chat-closeout-get "session-tail"
                                        (chat-closeout-id closeout)))))
     (write-region "}\n" nil file t 'silent)
     (should-error (chat-closeout-list "session-tail")
                   :type 'chat-closeout-invalid))))

(ert-deftest chat-closeout-bounds-one-declaration ()
  "A caller cannot make event and shelf projections unbounded."
  (chat-closeout-test--isolated
   (let ((chat-closeout-max-conditions 1))
     (should-error
      (chat-closeout-open
       "session-bounded" "task-bounded" "run-bounded"
       '(((name . "first") (scope . "local")
          (required . t) (retryPolicy . "never"))
         ((name . "second") (scope . "local")
          (required . t) (retryPolicy . "never"))))
      :type 'chat-closeout-invalid))))

(provide 'test-chat-closeout)
;;; test-chat-closeout.el ends here
