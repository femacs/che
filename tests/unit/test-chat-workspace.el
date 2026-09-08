;;; test-chat-workspace.el --- Worktree ownership tests -*- lexical-binding: t -*-

(require 'ert)
(require 'test-helper)
(require 'chat-workspace)

(defun chat-workspace-test--git (root &rest args)
  "Run Git ARGS at ROOT and return trimmed output."
  (with-temp-buffer
    (let ((status (apply #'process-file "git" nil t nil "-C" root args)))
      (unless (zerop status)
        (error "Git test setup failed: %s" (buffer-string)))
      (string-trim (buffer-string)))))

(defun chat-workspace-test--repository (root)
  "Initialize a committed repository at ROOT."
  (chat-workspace-test--git root "init" "-q")
  (chat-workspace-test--git root "config" "user.name" "Chat Test")
  (chat-workspace-test--git root "config" "user.email" "chat@example.invalid")
  (with-temp-file (expand-file-name "tracked.txt" root) (insert "base"))
  (chat-workspace-test--git root "add" ".")
  (chat-workspace-test--git root "commit" "-qm" "base"))

(ert-deftest chat-workspace-worktree-protects-source-dirt-and-cleans-explicitly ()
  "Owned worktree lifecycle never rewrites dirty source checkout content."
  (chat-test-with-temp-dir
   (chat-workspace-test--repository temp-dir)
   (with-temp-file (expand-file-name "tracked.txt" temp-dir)
     (insert "source dirty"))
   (let* ((chat-workspace-directory
           (expand-file-name "workspaces/" chat-state-dir))
          (chat-worktree-directory
           (expand-file-name "worktrees/" chat-state-dir))
          (chat-workspace--registry (make-hash-table :test 'equal))
          (session (chat-session-create "Workspace" 'test-model))
          (workspace (chat-workspace-enable-worktree session temp-dir))
          (worktree-file (expand-file-name
                          "tracked.txt" (chat-workspace-path workspace))))
     (should (eq (chat-workspace-status workspace) 'owned-active))
     (should (equal (with-temp-buffer
                      (insert-file-contents worktree-file)
                      (buffer-string))
                    "base"))
     (should (equal (with-temp-buffer
                      (insert-file-contents
                       (expand-file-name "tracked.txt" temp-dir))
                      (buffer-string))
                    "source dirty"))
     (with-temp-file worktree-file (insert "worktree dirty"))
     (should (eq (chat-workspace-observation-state
                  (chat-workspace-inspect session))
                 'dirty))
     (should-error (chat-workspace-release session)
                   :type 'chat-workspace-dirty)
     (should (eq (chat-workspace-status workspace) 'dirty))
     (let* ((before (chat-workspace-inspect session))
            (released
             (chat-workspace-release
              session t (chat-workspace-id workspace)
              (chat-workspace-observation-revision before))))
       (should (eq (chat-workspace-observation-state released) 'released)))
     (should (eq (chat-workspace-status workspace) 'released))
     (should-not (file-exists-p (chat-workspace-path workspace)))
     (should (eq (chat-workspace-observation-state
                  (chat-workspace-release
                   session nil (chat-workspace-id workspace)))
                 'released))
     (should (equal (with-temp-buffer
                      (insert-file-contents
                       (expand-file-name "tracked.txt" temp-dir))
                      (buffer-string))
                    "source dirty")))))

(ert-deftest chat-workspace-restart-reconciles-missing-owned-path ()
  "A missing worktree becomes attention state instead of being recreated."
  (chat-test-with-temp-dir
   (chat-workspace-test--repository temp-dir)
   (let* ((chat-workspace-directory
           (expand-file-name "workspaces/" chat-state-dir))
          (chat-worktree-directory
           (expand-file-name "worktrees/" chat-state-dir))
          (chat-workspace--registry (make-hash-table :test 'equal))
          (session (chat-session-create "Workspace restart" 'test-model))
          (workspace (chat-workspace-enable-worktree session temp-dir))
          (path (chat-workspace-path workspace)))
     (chat-workspace-test--git temp-dir "worktree" "remove" "--force" path)
     (chat-workspace-save)
     (should (= (logand #o777
                        (file-modes (chat-workspace--state-file)))
                #o600))
     (clrhash chat-workspace--registry)
     (should (= (chat-workspace-load) 1))
     (let ((loaded (chat-workspace-get session)))
       (should loaded)
       (chat-workspace-reconcile loaded session)
       (should (eq (chat-workspace-status loaded) 'missing-path))
       (should-not (file-directory-p path))))))

(ert-deftest chat-workspace-observation-revision-guards-mutations ()
  "A mutation must use the exact state revision returned by inspection."
  (chat-test-with-temp-dir
   (chat-workspace-test--repository temp-dir)
   (let* ((chat-workspace-directory
           (expand-file-name "workspaces/" chat-state-dir))
          (chat-worktree-directory
           (expand-file-name "worktrees/" chat-state-dir))
          (chat-workspace--registry (make-hash-table :test 'equal))
          (session (chat-session-create "Workspace revision" 'test-model))
          (absent (chat-workspace-inspect session)))
     (should (eq (chat-workspace-observation-state absent) 'absent))
     (should (equal (chat-workspace-observation-revision absent)
                    (chat-workspace-observation-revision
                     (chat-workspace-inspect session))))
     (let* ((workspace
             (chat-workspace-enable-worktree
              session temp-dir
              :expected-revision
              (chat-workspace-observation-revision absent)))
            (active (chat-workspace-inspect session)))
       (should (eq (chat-workspace-observation-state active) 'owned-active))
       (should-error
        (chat-workspace-release
         session nil (chat-workspace-id workspace)
         (chat-workspace-observation-revision absent))
        :type 'chat-workspace-stale-observation)
       (chat-workspace-release
        session nil (chat-workspace-id workspace)
        (chat-workspace-observation-revision active))))))

(ert-deftest chat-workspace-refuses-foreign-ownership ()
  "A session cannot attach or release another session's workspace id."
  (chat-test-with-temp-dir
   (chat-workspace-test--repository temp-dir)
   (let* ((chat-workspace-directory
           (expand-file-name "workspaces/" chat-state-dir))
          (chat-worktree-directory
           (expand-file-name "worktrees/" chat-state-dir))
          (chat-workspace--registry (make-hash-table :test 'equal))
          (owner (chat-session-create "Owner" 'test-model))
          (foreign (chat-session-create "Foreign" 'test-model))
          (workspace (chat-workspace-enable-worktree owner temp-dir))
          (observation
           (chat-workspace-inspect foreign (chat-workspace-id workspace))))
     (should (eq (chat-workspace-observation-state observation)
                 'foreign-active))
     (should-error
      (chat-workspace-release
       foreign t (chat-workspace-id workspace)
       (chat-workspace-observation-revision observation))
      :type 'chat-workspace-ownership-mismatch)
     (should (file-directory-p (chat-workspace-path workspace)))
     (chat-workspace-release owner t))))

(ert-deftest chat-workspace-distinguishes-stale-registration ()
  "An owned path without Git registration is reported without deletion."
  (chat-test-with-temp-dir
   (chat-workspace-test--repository temp-dir)
   (let* ((chat-workspace-directory
           (expand-file-name "workspaces/" chat-state-dir))
          (chat-worktree-directory
           (expand-file-name "worktrees/" chat-state-dir))
          (chat-workspace--registry (make-hash-table :test 'equal))
          (session (chat-session-create "Stale registration" 'test-model))
          (workspace (chat-workspace-enable-worktree session temp-dir))
          (path (chat-workspace-path workspace)))
     (chat-workspace-test--git temp-dir "worktree" "remove" "--force" path)
     (make-directory path t)
     (let ((observation (chat-workspace-inspect session)))
       (should (eq (chat-workspace-observation-state observation)
                   'stale-registration))
       (should-error
        (chat-workspace-release
         session t (chat-workspace-id workspace)
         (chat-workspace-observation-revision observation))
        :type 'chat-workspace-ownership-mismatch)
       (should (file-directory-p path))))))

(ert-deftest chat-workspace-retries-an-owned-partial-release ()
  "A persisted releasing record may finish already-completed postconditions."
  (chat-test-with-temp-dir
   (chat-workspace-test--repository temp-dir)
   (let* ((chat-workspace-directory
           (expand-file-name "workspaces/" chat-state-dir))
          (chat-worktree-directory
           (expand-file-name "worktrees/" chat-state-dir))
          (chat-workspace--registry (make-hash-table :test 'equal))
          (session (chat-session-create "Partial release" 'test-model))
          (workspace (chat-workspace-enable-worktree session temp-dir))
          (path (chat-workspace-path workspace)))
     (setf (chat-workspace-status workspace) 'releasing)
     (chat-workspace-test--git temp-dir "worktree" "remove" "--force" path)
     (make-directory path t)
     (with-temp-file (expand-file-name "leftover" path) (insert "owned"))
     (let* ((partial (chat-workspace-inspect session))
            (released
             (chat-workspace-release
              session t (chat-workspace-id workspace)
              (chat-workspace-observation-revision partial))))
       (should (eq (chat-workspace-observation-state partial)
                   'stale-registration))
       (should (eq (chat-workspace-observation-state released) 'released))
       (should-not (file-exists-p path))))))

(ert-deftest chat-workspace-create-rolls-back-when-ownership-cannot-persist ()
  "A failed ownership write cannot leave an untracked runtime worktree."
  (chat-test-with-temp-dir
   (chat-workspace-test--repository temp-dir)
   (let* ((chat-workspace-directory
           (expand-file-name "workspaces/" chat-state-dir))
          (chat-worktree-directory
           (expand-file-name "worktrees/" chat-state-dir))
          (chat-workspace--registry (make-hash-table :test 'equal))
          (session (chat-session-create "Persistence failure" 'test-model)))
     (cl-letf (((symbol-function 'chat-workspace-save)
                (lambda () (error "simulated persistence failure"))))
       (should-error (chat-workspace-enable-worktree session temp-dir)))
     (should-not (chat-workspace-get session))
     (should (= (length (chat-workspace--registered-paths temp-dir)) 1)))))

(provide 'test-chat-workspace)
;;; test-chat-workspace.el ends here
