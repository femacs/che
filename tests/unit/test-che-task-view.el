;;; test-che-task-view.el --- Tests for task projections -*- lexical-binding: t -*-

(require 'ert)
(require 'test-helper)
(require 'che-task-view)

(ert-deftest che-task-view-flattens-parents-before-children ()
  "The native task projection preserves stable parent-child structure."
  (che-test-with-temp-dir
   (let ((che-task-directory temp-dir)
         (che-task--registry (make-hash-table :test 'equal))
         (che-task--loaded-p nil)
         (che-task-auto-save nil))
     (che-task-adopt :id "parent" :kind 'agent :title "Parent"
                      :status 'running)
     (che-task-adopt :id "child" :parent-id "parent" :kind 'workflow
                      :title "Child" :status 'waiting-approval)
     (let ((items (che-task-view--tree-items)))
       (should (equal (mapcar (lambda (item)
                               (che-task-id (car item)))
                             items)
                      '("parent" "child")))
       (should (equal (mapcar #'cdr items) '(0 1)))))))

(ert-deftest che-task-view-detail-shows-checkpoint-and-outcome ()
  "Task details expose durable recovery and outcome fields."
  (che-test-with-temp-dir
   (let ((che-task-directory temp-dir)
         (che-task--registry (make-hash-table :test 'equal))
         (che-task--loaded-p nil)
         (che-task-auto-save nil))
     (che-task-adopt
      :id "detail" :kind 'workflow :title "Inspect me"
      :status 'needs-attention
      :checkpoint '((stepIndex . 2) (error . "retry"))
      :error "temporary failure")
     (with-temp-buffer
       (che-task-view-detail-mode)
       (setq che-task-view-detail-task-id "detail")
       (che-task-view-detail-refresh)
       (should (string-match-p "Inspect me" (buffer-string)))
       (should (string-match-p "stepIndex" (buffer-string)))
       (should (string-match-p "temporary failure" (buffer-string)))))))

(provide 'test-che-task-view)
;;; test-che-task-view.el ends here
