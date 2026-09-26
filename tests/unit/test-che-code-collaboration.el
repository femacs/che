;;; test-che-code-collaboration.el --- Coding collaboration tests -*- lexical-binding: t; -*-

(require 'ert)
(require 'test-helper)
(require 'che-code-collaboration)

(defun che-code-collaboration-test--git (root &rest args)
  "Run Git ARGS in ROOT for test setup."
  (with-temp-buffer
    (let ((exit (apply #'process-file "git" nil t nil "-C" root args)))
      (unless (zerop exit) (error "%s" (buffer-string)))
      (string-trim (buffer-string)))))

(defun che-code-collaboration-test--repo (root)
  "Create a two-file committed repository at ROOT."
  (che-code-collaboration-test--git root "init" "-q")
  (che-code-collaboration-test--git root "config" "user.name" "Collab Test")
  (che-code-collaboration-test--git root "config" "user.email"
                                    "collab@example.invalid")
  (with-temp-file (expand-file-name "a.txt" root) (insert "a0\n"))
  (with-temp-file (expand-file-name "b.txt" root) (insert "b0\n"))
  (che-code-collaboration-test--git root "add" ".")
  (che-code-collaboration-test--git root "commit" "-qm" "base"))

(defmacro che-code-collaboration-test--isolated (&rest body)
  "Run BODY with isolated durable collaboration registries."
  (declare (indent 0) (debug t))
  `(let ((che-llm-providers (copy-tree che-llm-providers))
         (che-task-directory (expand-file-name "tasks/" che-state-dir))
         (che-task--registry (make-hash-table :test 'equal))
         (che-task--loaded-p t)
         (che-task-auto-save nil)
         (che-task--scheduling-p nil)
         (che-workspace-directory (expand-file-name "workspaces/" che-state-dir))
         (che-worktree-directory (expand-file-name "worktrees/" che-state-dir))
         (che-workspace--registry (make-hash-table :test 'equal))
         (che-code-collaboration--children (make-hash-table :test 'equal))
         (che-event-observer-functions nil)
         (che-event-blocker-functions nil))
     (che-llm-register-provider
      'test-model :name "Test Model" :model "test-model-v1")
     ,@body))

(defun che-code-collaboration-test--prepared-child
    (parent root path replacement)
  "Return completed child owning PATH with REPLACEMENT content."
  (let* ((child (che-code-collaboration-declare
                 parent (format "Edit %s" path) (list path)))
         (child-session (che-session-create "Child" 'test-model))
         (workspace (che-workspace-enable-worktree
                     child-session root
                     :revision (che-code-child-base-revision child))))
    (with-temp-file (expand-file-name path (che-workspace-path workspace))
      (insert replacement))
    (setf (che-code-child-child-session child) child-session
          (che-code-child-workspace child) workspace
          (che-code-child-status child) 'completed
          (che-code-child-changed-files child) (list path)
          (che-code-child-summary child) "bounded child summary")
    child))

(ert-deftest che-code-collaboration-path-locks-are-hierarchical ()
  "Parent and descendant write scopes conflict; siblings remain parallel."
  (should
   (che-task-resources-conflict-p
    '((:key "path:/repo/src" :mode write))
    '((:key "path:/repo/src/lib/a.el" :mode write))))
  (should-not
   (che-task-resources-conflict-p
    '((:key "path:/repo/src/a" :mode write))
    '((:key "path:/repo/src/b" :mode write)))))

(ert-deftest che-code-collaboration-nonconflicting-children-merge-and-verify ()
  "Independent worktrees merge without overwrite and each reruns verification."
  (che-test-with-temp-dir
   (che-code-collaboration-test--repo temp-dir)
   (che-code-collaboration-test--isolated
     (let ((parent (che-session-create "Parent" 'test-model))
           calls children)
       (che-session-set-working-directory parent temp-dir)
       (setq children
             (list
              (che-code-collaboration-test--prepared-child
               parent temp-dir "a.txt" "a1\n")
              (che-code-collaboration-test--prepared-child
               parent temp-dir "b.txt" "b1\n")))
       (let ((che-code-collaboration-verification-function
              (lambda (_root changed _session-id)
                (push changed calls)
                (list :id (format "verify-%d" (length calls))
                      :status 'passed))))
         (dolist (child children)
           (should (eq (che-code-merge-result-status
                        (che-code-collaboration-merge child temp-dir))
                       'merged))))
       (should (= (length calls) 2))
       (should (equal (with-temp-buffer
                        (insert-file-contents (expand-file-name "a.txt" temp-dir))
                        (buffer-string))
                      "a1\n"))
       (should (equal (with-temp-buffer
                        (insert-file-contents (expand-file-name "b.txt" temp-dir))
                        (buffer-string))
                      "b1\n"))))))

(ert-deftest che-code-collaboration-conflict-never-overwrites-parent ()
  "A parent edit on a child-owned file is detected before patch application."
  (che-test-with-temp-dir
   (che-code-collaboration-test--repo temp-dir)
   (che-code-collaboration-test--isolated
     (let* ((parent (che-session-create "Parent" 'test-model))
            child)
       (che-session-set-working-directory parent temp-dir)
       (setq child
             (che-code-collaboration-test--prepared-child
              parent temp-dir "a.txt" "child\n"))
       (with-temp-file (expand-file-name "a.txt" temp-dir)
         (insert "parent\n"))
       (let ((result (che-code-collaboration-merge child temp-dir)))
         (should (eq (che-code-merge-result-status result) 'conflicted))
         (should (equal (with-temp-buffer
                          (insert-file-contents
                           (expand-file-name "a.txt" temp-dir))
                          (buffer-string))
                        "parent\n")))
       (che-workspace-release (che-code-child-child-session child) t)))))

(ert-deftest che-code-collaboration-stale-base-is-conflicted ()
  "A moved source HEAD blocks the merge without selecting either version."
  (che-test-with-temp-dir
   (che-code-collaboration-test--repo temp-dir)
   (che-code-collaboration-test--isolated
     (let* ((parent (che-session-create "Parent" 'test-model))
            child)
       (che-session-set-working-directory parent temp-dir)
       (setq child
             (che-code-collaboration-test--prepared-child
              parent temp-dir "a.txt" "child\n"))
       (with-temp-file (expand-file-name "b.txt" temp-dir) (insert "b1\n"))
       (che-code-collaboration-test--git temp-dir "add" "b.txt")
       (che-code-collaboration-test--git temp-dir "commit" "-qm" "advance")
       (let ((result (che-code-collaboration-merge child temp-dir)))
         (should (eq (che-code-merge-result-status result) 'conflicted))
         (should (equal (with-temp-buffer
                          (insert-file-contents
                           (expand-file-name "a.txt" temp-dir))
                          (buffer-string))
                        "a0\n")))
       (che-workspace-release (che-code-child-child-session child) t)))))

(ert-deftest che-code-collaboration-post-completion-drift-is-conflicted ()
  "Worktree drift after completion evidence is detected before source writes."
  (che-test-with-temp-dir
   (che-code-collaboration-test--repo temp-dir)
   (che-code-collaboration-test--isolated
     (let* ((parent (che-session-create "Parent" 'test-model))
            child)
       (che-session-set-working-directory parent temp-dir)
       (setq child
             (che-code-collaboration-test--prepared-child
              parent temp-dir "a.txt" "child\n"))
       (with-temp-file
           (expand-file-name
            "b.txt" (che-workspace-path (che-code-child-workspace child)))
         (insert "late drift\n"))
       (let ((result (che-code-collaboration-merge child temp-dir)))
         (should (eq (che-code-merge-result-status result) 'conflicted))
         (should (string-match-p "after completion"
                                 (che-code-merge-result-reason result)))
         (should (equal (with-temp-buffer
                          (insert-file-contents
                           (expand-file-name "a.txt" temp-dir))
                          (buffer-string))
                        "a0\n")))
       (che-workspace-release (che-code-child-child-session child) t)))))

(ert-deftest che-code-collaboration-parent-result-excludes-transcript ()
  "Parent-visible child data is bounded and contains no transcript field."
  (let* ((child (che-code-child-create
                 :id "child" :status 'completed
                 :summary (make-string 10000 ?x)
                 :changed-files '("a.el") :checkpoint-ids '("cp-1")))
         (data (che-code-collaboration-child-data child)))
    (should (<= (length (alist-get 'summary data))
                che-code-collaboration-summary-limit))
    (should-not (assq 'transcript data))
    (should (equal (alist-get 'changedFiles data) '("a.el")))
    (should (equal (alist-get 'checkpointIds data) '("cp-1")))))

(ert-deftest che-code-collaboration-freezes-child-model-identity ()
  "A declared child carries provider and concrete model as separate fields."
  (che-test-with-temp-dir
   (che-code-collaboration-test--repo temp-dir)
   (che-code-collaboration-test--isolated
     (let ((parent (che-session-create "Parent" 'test-model)))
       (che-session-set-working-directory parent temp-dir)
       (let ((child (che-code-collaboration-declare
                     parent "Edit a.txt" '("a.txt"))))
         (should (eq 'test-model (che-code-child-provider child)))
         (should (equal "test-model-v1" (che-code-child-model child))))))))

(provide 'test-che-code-collaboration)
;;; test-che-code-collaboration.el ends here
