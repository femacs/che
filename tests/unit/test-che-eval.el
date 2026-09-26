;;; test-che-eval.el --- Tests for deterministic evaluations -*- lexical-binding: t; -*-

(require 'ert)
(require 'test-helper)
(require 'che-eval)

(defmacro che-eval-test-with-runtime (&rest body)
  "Run BODY with isolated registry, result files, clock and IDs."
  `(che-test-with-temp-dir
    (let ((che-eval--registry (make-hash-table :test 'equal))
          (che-eval-directory (expand-file-name "evals/" temp-dir))
          (che-eval-auto-save t)
          (che-eval-clock-function
           (let ((times '(100 125 200 240 300 350)))
             (lambda () (or (pop times) 999))))
          (che-eval-id-function
           (let ((ids '("r1" "r2" "r3")))
             (lambda () (or (pop ids) "r-last")))))
      ,@body)))

(defun che-eval-test--scenario (id function &optional revision live)
  "Return a test scenario."
  (che-eval-scenario-create-record
   :schema-version che-eval-scenario-schema-version
   :id id :revision (or revision 1) :category "runtime"
   :description id :fixture-id (concat id "-fixture")
   :fixture `((value . 7)) :tags '("offline")
   :live-p live :function function))

(ert-deftest che-eval-registry-is-versioned-sorted-and-excludes-live ()
  "Offline listing is deterministic and live checks remain opt-in."
  (che-eval-test-with-runtime
   (che-eval-register
    (che-eval-test--scenario "b" (lambda (_fixture) nil)))
   (che-eval-register
    (che-eval-test--scenario "a" (lambda (_fixture) nil)))
   (che-eval-register
    (che-eval-test--scenario "live" (lambda (_fixture) nil) 1 t))
   (should (equal '("a" "b")
                  (mapcar #'che-eval-scenario-id
                          (che-eval-scenarios))))
   (should (= 3 (length (che-eval-scenarios t))))
   (should-error
    (che-eval-register
     (che-eval-test--scenario "a" (lambda (_fixture) nil))))
   (should-error
    (che-eval-register
     (che-eval-test--scenario "a" (lambda (_fixture) nil) 0)
     t))))

(ert-deftest che-eval-run-persists-an-immutable-round-trip ()
  "A result identifies its fixture and cannot overwrite prior evidence."
  (che-eval-test-with-runtime
   (che-eval-register
    (che-eval-test--scenario
     "pass"
     (lambda (fixture)
       (list (che-eval-check
              "fixture-value" (= 7 (alist-get 'value fixture))
              7 (alist-get 'value fixture))))))
   (let* ((result (che-eval-run "pass"))
          (loaded (che-eval-load-result (che-eval-result-id result))))
     (should (eq 'passed (che-eval-result-status result)))
     (should (= 25 (che-eval-result-duration-ms result)))
     (should (= 64 (length (che-eval-result-fixture-digest result))))
     (should (equal (che-eval-result-fixture-digest result)
                    (che-eval-result-fixture-digest loaded)))
     (should-error (che-eval-save-result result)))))

(ert-deftest che-eval-record-result-supports-asynchronous-producers ()
  "External runners can persist their own timing and terminal status."
  (che-eval-test-with-runtime
   (let* ((result
           (che-eval-record-result
            :scenario-id "coding-task"
            :scenario-revision 3
            :category "coding"
            :fixture-id "fixture-a"
            :fixture-digest (make-string 64 ?a)
            :started-at 40
            :finished-at 85
            :status 'timed-out
            :checks (list (che-eval-check
                           "executor" nil "completed" "timed-out"))
            :metadata '((taskId . "task-a"))))
          (loaded (che-eval-load-result (che-eval-result-id result))))
     (should (= 45 (che-eval-result-duration-ms loaded)))
     (should (eq 'timed-out (che-eval-result-status loaded)))
     (should (equal "task-a"
                    (alist-get 'taskId
                               (che-eval-result-metadata loaded)))))))

(ert-deftest che-eval-scenario-errors-fail-one-result-not-the-suite ()
  "One broken scenario does not prevent later scenarios from running."
  (che-eval-test-with-runtime
   (let ((che-eval-auto-save nil))
     (che-eval-register
      (che-eval-test--scenario
       "broken" (lambda (_fixture) (error "fixture failed"))))
     (che-eval-register
      (che-eval-test--scenario
       "working"
       (lambda (_fixture)
         (list (che-eval-check "works" t t t)))))
     (let ((results (che-eval-run-all)))
       (should (= 2 (length results)))
       (should (eq 'failed (che-eval-result-status (car results))))
       (should (eq 'passed (che-eval-result-status (cadr results))))))))

(ert-deftest che-eval-values-are-redacted-and-bounded-before-persistence ()
  "Credential-like and oversized actual values do not enter result files."
  (che-eval-test-with-runtime
   (let ((che-eval-max-value-bytes 80))
     (che-eval-register
      (che-eval-test--scenario
       "bounded"
       (lambda (_fixture)
         (list
          (che-eval-check "secret" t nil "api_key=abcdefghijklmnop")
          (che-eval-check "large" t nil (make-string 1000 ?x))))))
     (let* ((result (che-eval-run "bounded"))
            (checks (che-eval-result-checks result))
            (json (with-temp-buffer
                    (insert-file-contents
                     (che-eval--result-file (che-eval-result-id result)))
                    (buffer-string))))
       (should (equal "[redacted]" (che-eval-check-actual (car checks))))
       (should (eq t (alist-get 'truncated
                                (che-eval-check-actual (cadr checks)))))
       (should-not (string-match-p "abcdefghijklmnop" json))
       (should-not (string-match-p (make-string 100 ?x) json))))))

(ert-deftest che-eval-metadata-keeps-structure-when-one-leaf-is-oversized ()
  "Large diagnostics cannot erase durable campaign and request identity."
  (che-eval-test-with-runtime
   (let ((che-eval-max-value-bytes 80))
     (che-eval-register
      (che-eval-test--scenario
       "structured-metadata"
       (lambda (_fixture)
         (list (che-eval-check "works" t t t)))))
     (let* ((result
             (che-eval-run
              "structured-metadata"
              `((taskId . "elisp-failing-test")
                (executor
                 (provider . "deepseek")
                 (model . "deepseek-flash")
                 (requestModels
                  . [((provider . "deepseek")
                      (model . "deepseek-flash")
                      (requestId . "request-1"))]))
                (diagnostic . ,(make-string 1000 ?x)))))
            (loaded (che-eval-load-result
                     (che-eval--result-file (che-eval-result-id result))))
            (metadata (che-eval-result-metadata loaded))
            (executor (alist-get 'executor metadata))
            (request (car (alist-get 'requestModels executor))))
       (should (equal "elisp-failing-test" (alist-get 'taskId metadata)))
       (should (equal "deepseek" (alist-get 'provider executor)))
       (should (equal "deepseek-flash" (alist-get 'model request)))
       (should (eq t (alist-get 'truncated
                                (alist-get 'diagnostic metadata))))))))

(ert-deftest che-eval-values-bound-collection-size-and-depth ()
  "Structural bounds emit evidence instead of retaining unbounded containers."
  (let* ((che-eval-max-collection-items 2)
         (che-eval-max-value-depth 2)
         (collection (che-eval--sanitize-value '(1 2 3 4)))
         (nested (che-eval--sanitize-value '(((value . "deep"))))))
    (should (= 3 (length collection)))
    (should (= 2 (alist-get 'omittedItems (car (last collection)))))
    (should (string-match-p "maxDepth" (prin1-to-string nested)))))

(ert-deftest che-eval-export-is-public-bounded-and-redacted ()
  "Result export uses the same bounded privacy projection as persistence."
  (che-eval-test-with-runtime
   (let ((che-eval-auto-save nil)
         (che-eval-max-value-bytes 80))
     (che-eval-register
      (che-eval-test--scenario
       "export"
       (lambda (_fixture)
         (list
          (che-eval-check "secret" t nil "token=abcdefghijklmnop")
          (che-eval-check "large" t nil (make-string 1000 ?x))))))
     (let ((json (che-eval-export-json (che-eval-run "export"))))
       (should (string-match-p "fixtureDigest" json))
       (should (string-match-p "redacted" json))
       (should (string-match-p "originalBytes" json))
       (should-not (string-match-p "abcdefghijklmnop" json))
       (should-not (string-match-p (make-string 100 ?x) json))))))

(ert-deftest che-eval-comparison-requires-one-scenario-revision ()
  "Comparison reports changed checks and rejects revision mixing."
  (che-eval-test-with-runtime
   (let ((che-eval-auto-save nil)
         (value 1))
     (che-eval-register
      (che-eval-test--scenario
       "compare"
       (lambda (_fixture)
         (list (che-eval-check "value" (= value 1) 1 value)))))
     (let ((left (che-eval-run "compare")))
       (setq value 2)
       (let* ((right (che-eval-run "compare"))
              (comparison (che-eval-compare left right)))
         (should (eq t (alist-get 'statusChanged comparison)))
         (should (equal '("value")
                        (mapcar (lambda (entry) (alist-get 'name entry))
                                (alist-get 'changedChecks comparison))))
         (setf (che-eval-result-scenario-revision right) 2)
         (should-error (che-eval-compare left right)))))))

(ert-deftest che-eval-built-in-scenarios-cover-the-five-runtime-contracts ()
  "The offline Agent suite is registered and passes without providers."
  (che-eval-test-with-runtime
   (let ((che-eval-auto-save nil))
     (che-eval-register-built-ins)
     (should (equal
              '("compaction-resident-order"
                "editing-owned-file"
                "guard-permanent-floor"
                "provider-normalized-events"
                "recovery-external-drift")
              (mapcar #'che-eval-scenario-id
                      (che-eval-scenarios))))
     (let ((results (che-eval-run-all)))
       (should (= 5 (length results)))
       (should (seq-every-p
                (lambda (result)
                  (eq 'passed (che-eval-result-status result)))
                results))))))

(provide 'test-che-eval)
;;; test-che-eval.el ends here
