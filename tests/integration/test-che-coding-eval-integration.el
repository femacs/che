;;; test-che-coding-eval-integration.el --- Coding eval integration -*- lexical-binding: t; -*-

(require 'ert)
(require 'test-helper)
(require 'che-coding-eval)

(ert-deftest che-coding-eval-integration-all-fixtures-repeat-cleanly ()
  "Every baseline task can repeat setup, deterministic judging and cleanup."
  (che-test-with-temp-dir
   (let* ((che-eval-auto-save nil)
          (che-coding-eval-workspace-directory
           (expand-file-name "coding-workspaces/" temp-dir))
          (manifest (expand-file-name "coding-eval/manifest.json"
                                      che-test-fixtures-dir))
          (tasks
           (mapcar
            (lambda (task)
              (let ((copy (copy-che-coding-eval-task task)))
                (setf (che-coding-eval-task-judges copy)
                      '(((type . "no-change") (name . "fixture-unchanged"))))
                copy))
            (che-coding-eval-load-suite manifest)))
          results completed suite)
     (setq suite
           (che-coding-eval-run-suite
      tasks
      (lambda (_task _workspace done)
        (funcall done 'completed "fixture inspected" '((executor . "fixed"))))
      :repetitions 2
      :on-complete
      (lambda (values _state)
        (setq results values completed t))))
     (let ((deadline (+ (float-time) 60)))
       (while (and (not completed) (< (float-time) deadline))
         (accept-process-output nil 0.01)))
     (ert-info ((format "pending=%d results=%d current=%S"
                        (length (che-coding-eval-suite-state-pending suite))
                        (length (che-coding-eval-suite-state-results suite))
                        (and (che-coding-eval-suite-state-current suite)
                             (che-coding-eval-task-id
                              (che-coding-eval-run-state-task
                               (che-coding-eval-suite-state-current suite))))))
       (should completed))
     (should (= 60 (length results)))
     (should (= 30 (cl-count
                    1 results
                    :key (lambda (result)
                           (alist-get 'repetition
                                      (che-eval-result-metadata result))))))
     (should (= 30 (cl-count
                    2 results
                    :key (lambda (result)
                           (alist-get 'repetition
                                      (che-eval-result-metadata result))))))
     (should (seq-every-p
              (lambda (result)
                (and (eq 'passed (che-eval-result-status result))
                     (= 40 (length
                            (alist-get 'fixtureRevision
                                       (che-eval-result-metadata result))))))
              results))
     (let ((large-results
            (seq-filter
             (lambda (result)
               (equal "python-locate"
                      (alist-get 'taskId
                                 (che-eval-result-metadata result))))
             results)))
       (should (= 2 (length large-results)))
       (should
        (seq-every-p
         (lambda (result)
           (let ((metadata (che-eval-result-metadata result)))
             (and (= 10001 (alist-get 'fixtureFileCount metadata))
                  (= 10000 (alist-get 'fixtureIndexedFileCount metadata))
                  (= 64 (length
                         (alist-get 'fixtureGeneratorDigest metadata))))))
         large-results)))
     (should-not
      (directory-files che-coding-eval-workspace-directory nil "-[[:alnum:]]+\\'")))))

(provide 'test-che-coding-eval-integration)
;;; test-che-coding-eval-integration.el ends here
