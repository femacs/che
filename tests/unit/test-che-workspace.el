;;; test-che-workspace.el --- Worktree ownership tests -*- lexical-binding: t -*-

(require 'ert)
(require 'test-helper)
(require 'che-work-target)
(require 'che-workspace)

(defun che-workspace-test--git (root &rest args)
  "Run Git ARGS at ROOT and return trimmed output."
  (with-temp-buffer
    (let ((status (apply #'process-file "git" nil t nil "-C" root args)))
      (unless (zerop status)
        (error "Git test setup failed: %s" (buffer-string)))
      (string-trim (buffer-string)))))

(defun che-workspace-test--repository (root)
  "Initialize a committed repository at ROOT."
  (che-workspace-test--git root "init" "-q")
  (che-workspace-test--git root "config" "user.name" "Chat Test")
  (che-workspace-test--git root "config" "user.email" "chat@example.invalid")
  (with-temp-file (expand-file-name "tracked.txt" root) (insert "base"))
  (che-workspace-test--git root "add" ".")
  (che-workspace-test--git root "commit" "-qm" "base"))

(defun che-workspace-test--settle (function &rest arguments)
  "Await real publication only at this batch fixture boundary."
  (let ((che-workspace--session-publication-handle nil)
        (che-workspace--session-publication-continuation nil)
        failure result)
    (let ((che-workspace--session-publication-error
           (lambda (message) (setq failure message))))
      (setq result (apply function arguments))
      (with-timeout (30 (ert-fail "Workspace publication timeout"))
        (while (and che-workspace--session-publication-handle
                    (not (che-session-store-handle-done-p
                          che-workspace--session-publication-handle)))
          (accept-process-output nil 0.001))))
    (when failure (error "%s" failure))
    (if (eq function #'che-workspace-release)
        (che-workspace-inspect (car arguments))
      result)))

(defun che-workspace-test--set-root (session directory)
  "Commit a selected root through the owned fixture writer."
  (che-workspace-test--settle
   (lambda ()
     (setq che-workspace--session-publication-handle
           (che-session-update-metadata-async
            session (list (cons 'root-directory directory)) nil)))))

(defun che-workspace-test--set-working-directory (session directory)
  "Commit a selected working directory through the owned fixture writer."
  (che-workspace-test--settle
   (lambda ()
     (setq che-workspace--session-publication-handle
           (che-session-update-metadata-async
            session (list (cons 'working-directory
                                (file-name-as-directory directory))) nil)))))

(ert-deftest che-workspace-discards-invalid-rebuildable-registry ()
  "Invalid workspace registries are discarded without parsing their contents."
  (che-test-with-temp-dir
   (let* ((che-workspace-directory
           (expand-file-name "workspaces/" che-state-dir))
          (che-workspace--registry (make-hash-table :test 'equal))
          (file (che-workspace--state-file)))
     (make-directory che-workspace-directory t)
     (with-temp-file file
       (insert "{\"obsoleteField\":true,\"records\":[]}"))
     (should (= 0 (che-workspace-load)))
     (should-not (file-exists-p file)))))

(ert-deftest che-workspace-worktree-protects-source-dirt-and-cleans-explicitly ()
  "Owned worktree lifecycle never rewrites dirty source checkout content."
  (che-test-with-temp-dir
   (che-workspace-test--repository temp-dir)
   (with-temp-file (expand-file-name "tracked.txt" temp-dir)
     (insert "source dirty"))
   (let* ((che-workspace-directory
           (expand-file-name "workspaces/" che-state-dir))
          (che-worktree-directory
           (expand-file-name "worktrees/" che-state-dir))
          (che-workspace--registry (make-hash-table :test 'equal))
          (session (che-session-create "Workspace" 'test-model))
          (workspace (che-workspace-test--settle #'che-workspace-enable-worktree session temp-dir))
          (worktree-file (expand-file-name
                          "tracked.txt" (che-workspace-path workspace))))
     (should (eq (che-workspace-status workspace) 'owned-active))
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
     (should (eq (che-workspace-observation-state
                  (che-workspace-inspect session))
                 'dirty))
     (should-error (che-workspace-test--settle #'che-workspace-release session)
                   :type 'che-workspace-dirty)
     (should (eq (che-workspace-status workspace) 'dirty))
     (let* ((before (che-workspace-inspect session))
            (released
             (che-workspace-test--settle #'che-workspace-release
              session t (che-workspace-id workspace)
              (che-workspace-observation-revision before))))
       (should (eq (che-workspace-observation-state released) 'released)))
     (should (eq (che-workspace-status workspace) 'released))
     (should-not (file-exists-p (che-workspace-path workspace)))
     (should (eq (che-workspace-observation-state
                  (che-workspace-test--settle #'che-workspace-release
                   session nil (che-workspace-id workspace)))
                 'released))
     (should (equal (with-temp-buffer
                      (insert-file-contents
                       (expand-file-name "tracked.txt" temp-dir))
                      (buffer-string))
                    "source dirty")))))

(ert-deftest che-workspace-startup-does-not-open-session-writers ()
  "Registry startup cannot load and mutate cold Sessions before admission."
  (che-test-with-temp-dir
   (che-workspace-test--repository temp-dir)
   (let* ((che-workspace-directory (expand-file-name "workspaces/" che-state-dir))
          (che-worktree-directory (expand-file-name "worktrees/" che-state-dir))
          (che-workspace--registry (make-hash-table :test 'equal))
          (session (che-session-create "Cold workspace" 'test-model))
          (workspace (che-workspace-test--settle #'che-workspace-enable-worktree session temp-dir)))
     (che-workspace-save)
     (clrhash che-workspace--registry)
     (cl-letf (((symbol-function 'che-session-get)
                (lambda (&rest _) (ert-fail "Startup loaded an unadmitted Session"))))
       (che-workspace-initialize))
     (should (= 1 (hash-table-count che-workspace--registry)))
     (should (equal (che-workspace-id workspace)
                    (che-workspace-id (che-workspace-get (che-session-id session)))))
     (should (eq 'owned-active (che-workspace-status (che-workspace-get session)))))))

(ert-deftest che-workspace-restart-reconciles-missing-owned-path ()
  "A missing worktree becomes attention state instead of being recreated."
  (che-test-with-temp-dir
   (che-workspace-test--repository temp-dir)
   (let* ((che-workspace-directory
           (expand-file-name "workspaces/" che-state-dir))
          (che-worktree-directory
           (expand-file-name "worktrees/" che-state-dir))
          (che-workspace--registry (make-hash-table :test 'equal))
          (session (che-session-create "Workspace restart" 'test-model))
          (workspace (che-workspace-test--settle #'che-workspace-enable-worktree session temp-dir))
          (path (che-workspace-path workspace)))
     (che-workspace-test--git temp-dir "worktree" "remove" "--force" path)
     (che-workspace-save)
     (should (= (logand #o777
                        (file-modes (che-workspace--state-file)))
                #o600))
     (clrhash che-workspace--registry)
     (should (= (che-workspace-load) 1))
     (let ((loaded (che-workspace-get session)))
       (should loaded)
       (che-workspace-test--settle #'che-workspace-reconcile loaded session)
       (should (eq (che-workspace-status loaded) 'missing-path))
       (should-not (file-directory-p path))))))

(ert-deftest che-workspace-reconcile-preserves-explicit-session-directory ()
  "Inspecting an owned workspace never reselects it behind the user's back."
  (che-test-with-temp-dir
   (let ((source (expand-file-name "source" temp-dir))
         (outside (expand-file-name "outside" temp-dir))
         (che-workspace-directory
          (expand-file-name "workspaces/" che-state-dir))
         (che-worktree-directory
          (expand-file-name "worktrees/" che-state-dir))
         (che-workspace--registry (make-hash-table :test 'equal)))
     (make-directory source)
     (make-directory outside)
     (che-workspace-test--repository source)
     (let* ((session (che-session-create "Workspace selection" 'test-model))
            (workspace (che-workspace-test--settle #'che-workspace-enable-worktree session source))
            (tracked (expand-file-name "tracked.txt"
                                       (che-workspace-path workspace))))
       (che-workspace-test--set-working-directory session outside)
       (che-session-metadata-set session 'project-root
                                  (file-name-as-directory outside))
       (with-temp-file tracked (insert "workspace dirty"))
       (should (eq (che-workspace-observation-state
                    (che-workspace-test--settle #'che-workspace-reconcile workspace session))
                   'dirty))
       (should (equal (file-name-as-directory outside)
                      (che-session-working-directory session)))
       (should (equal (file-name-as-directory outside)
                      (che-session-metadata-get session 'project-root)))
       (should (equal "dirty"
                      (alist-get
                       'status (che-session-metadata-get session 'workspace))))
       (che-workspace-test--settle #'che-workspace-release session t)))))

(ert-deftest che-workspace-restart-accepts-released-record-with-vanished-source ()
  "A released record never makes startup depend on its removed source tree."
  (che-test-with-temp-dir
   (let* ((source (expand-file-name "source" temp-dir))
          (che-workspace-directory
           (expand-file-name "workspaces/" che-state-dir))
          (che-worktree-directory
           (expand-file-name "worktrees/" che-state-dir))
          (che-workspace--registry (make-hash-table :test 'equal)))
     (make-directory source)
     (che-workspace-test--repository source)
     (let* ((session (che-session-create "Released restart" 'test-model))
            (workspace (che-workspace-test--settle #'che-workspace-enable-worktree session source)))
       (che-workspace-test--settle #'che-workspace-release session t)
       (delete-directory source t)
       (clrhash che-workspace--registry)
       (should (= (che-workspace-load) 1))
       (let ((loaded (che-workspace-get session)))
         (should (eq 'released (che-workspace-status loaded)))
         (should (eq 'released
                     (che-workspace-observation-state
                      (che-workspace-test--settle #'che-workspace-reconcile loaded session)))))))))

(ert-deftest che-workspace-observation-revision-guards-mutations ()
  "A mutation must use the exact state revision returned by inspection."
  (che-test-with-temp-dir
   (che-workspace-test--repository temp-dir)
   (let* ((che-workspace-directory
           (expand-file-name "workspaces/" che-state-dir))
          (che-worktree-directory
           (expand-file-name "worktrees/" che-state-dir))
          (che-workspace--registry (make-hash-table :test 'equal))
          (session (che-session-create "Workspace revision" 'test-model))
          (absent (che-workspace-inspect session)))
     (should (eq (che-workspace-observation-state absent) 'absent))
     (should (equal (che-workspace-observation-revision absent)
                    (che-workspace-observation-revision
                     (che-workspace-inspect session))))
     (let* ((workspace
             (che-workspace-test--settle #'che-workspace-enable-worktree
              session temp-dir
              :expected-revision
              (che-workspace-observation-revision absent)))
            (active (che-workspace-inspect session)))
       (should (eq (che-workspace-observation-state active) 'owned-active))
       (should-error
        (che-workspace-test--settle #'che-workspace-release
         session nil (che-workspace-id workspace)
         (che-workspace-observation-revision absent))
        :type 'che-workspace-stale-observation)
       (che-workspace-test--settle #'che-workspace-release
        session nil (che-workspace-id workspace)
        (che-workspace-observation-revision active))))))

(ert-deftest che-workspace-refuses-foreign-ownership ()
  "A session cannot attach or release another session's workspace id."
  (che-test-with-temp-dir
   (che-workspace-test--repository temp-dir)
   (let* ((che-workspace-directory
           (expand-file-name "workspaces/" che-state-dir))
          (che-worktree-directory
           (expand-file-name "worktrees/" che-state-dir))
          (che-workspace--registry (make-hash-table :test 'equal))
          (owner (che-session-create "Owner" 'test-model))
          (foreign (che-session-create "Foreign" 'test-model))
          (workspace (che-workspace-test--settle #'che-workspace-enable-worktree owner temp-dir))
          (observation
           (che-workspace-inspect foreign (che-workspace-id workspace))))
     (should (eq (che-workspace-observation-state observation)
                 'foreign-active))
     (should-error
      (che-workspace-test--settle #'che-workspace-release
       foreign t (che-workspace-id workspace)
       (che-workspace-observation-revision observation))
      :type 'che-workspace-ownership-mismatch)
     (should (file-directory-p (che-workspace-path workspace)))
     (che-workspace-test--settle #'che-workspace-release owner t))))

(ert-deftest che-workspace-distinguishes-stale-registration ()
  "An owned path without Git registration is reported without deletion."
  (che-test-with-temp-dir
   (che-workspace-test--repository temp-dir)
   (let* ((che-workspace-directory
           (expand-file-name "workspaces/" che-state-dir))
          (che-worktree-directory
           (expand-file-name "worktrees/" che-state-dir))
          (che-workspace--registry (make-hash-table :test 'equal))
          (session (che-session-create "Stale registration" 'test-model))
          (workspace (che-workspace-test--settle #'che-workspace-enable-worktree session temp-dir))
          (path (che-workspace-path workspace)))
     (che-workspace-test--git temp-dir "worktree" "remove" "--force" path)
     (make-directory path t)
     (let ((observation (che-workspace-inspect session)))
       (should (eq (che-workspace-observation-state observation)
                   'stale-registration))
       (should-error
        (che-workspace-test--settle #'che-workspace-release
         session t (che-workspace-id workspace)
         (che-workspace-observation-revision observation))
        :type 'che-workspace-ownership-mismatch)
       (should (file-directory-p path))))))

(ert-deftest che-workspace-retries-an-owned-partial-release ()
  "A persisted releasing record may finish already-completed postconditions."
  (che-test-with-temp-dir
   (che-workspace-test--repository temp-dir)
   (let* ((che-workspace-directory
           (expand-file-name "workspaces/" che-state-dir))
          (che-worktree-directory
           (expand-file-name "worktrees/" che-state-dir))
          (che-workspace--registry (make-hash-table :test 'equal))
          (session (che-session-create "Partial release" 'test-model))
          (workspace (che-workspace-test--settle #'che-workspace-enable-worktree session temp-dir))
          (path (che-workspace-path workspace)))
     (setf (che-workspace-status workspace) 'releasing)
     (che-workspace-test--git temp-dir "worktree" "remove" "--force" path)
     (make-directory path t)
     (with-temp-file (expand-file-name "leftover" path) (insert "owned"))
     (let* ((partial (che-workspace-inspect session))
            (released
             (che-workspace-test--settle #'che-workspace-release
              session t (che-workspace-id workspace)
              (che-workspace-observation-revision partial))))
       (should (eq (che-workspace-observation-state partial)
                   'stale-registration))
       (should (eq (che-workspace-observation-state released) 'released))
       (should-not (file-exists-p path))))))

(ert-deftest che-workspace-create-rolls-back-when-ownership-cannot-persist ()
  "A failed ownership write cannot leave an untracked runtime worktree."
  (che-test-with-temp-dir
   (che-workspace-test--repository temp-dir)
   (let* ((che-workspace-directory
           (expand-file-name "workspaces/" che-state-dir))
          (che-worktree-directory
           (expand-file-name "worktrees/" che-state-dir))
          (che-workspace--registry (make-hash-table :test 'equal))
          (session (che-session-create "Persistence failure" 'test-model)))
     (cl-letf (((symbol-function 'che-workspace-save)
                (lambda () (error "simulated persistence failure"))))
       (should-error (che-workspace-test--settle #'che-workspace-enable-worktree session temp-dir)))
     (should-not (che-workspace-get session))
     (should (= (length (che-workspace--registered-paths temp-dir)) 1)))))

(ert-deftest che-workspace-release-returns-every-session-directory-first ()
  "Release persists safe session references before removing the workspace."
  (che-test-with-temp-dir
   (che-workspace-test--repository temp-dir)
   (let* ((che-workspace-directory
           (expand-file-name "workspaces/" che-state-dir))
          (che-worktree-directory
           (expand-file-name "worktrees/" che-state-dir))
          (che-workspace--registry (make-hash-table :test 'equal))
          (session (che-session-create "Atomic return" 'test-model))
          (workspace (che-workspace-test--settle #'che-workspace-enable-worktree session temp-dir))
          (path (che-workspace-path workspace)))
     (che-workspace-test--set-root session path)
     (with-temp-buffer
       (setq-local che--current-session session)
       (setq-local default-directory path)
       (che-workspace-test--settle #'che-workspace-release session)
       (should (equal (file-name-as-directory (file-truename temp-dir))
                      (che-session-root-directory session)))
       (should (equal (file-name-as-directory (file-truename temp-dir))
                      (che-session-working-directory session)))
       (should (equal (file-name-as-directory (file-truename temp-dir))
                      (che-session-metadata-get session 'project-root)))
       (should (equal (file-name-as-directory (file-truename temp-dir))
                      default-directory)))
     (should-not (file-exists-p path))
     (should (equal "released"
                    (alist-get
                     'status (che-session-metadata-get session 'workspace)))))))

(ert-deftest che-workspace-release-failure-keeps-returned-session-retryable ()
  "A failed remove leaves a releasing record after the session is safe."
  (che-test-with-temp-dir
   (che-workspace-test--repository temp-dir)
   (let* ((che-workspace-directory
           (expand-file-name "workspaces/" che-state-dir))
          (che-worktree-directory
           (expand-file-name "worktrees/" che-state-dir))
          (che-workspace--registry (make-hash-table :test 'equal))
          (session (che-session-create "Failed remove" 'test-model))
          (workspace (che-workspace-test--settle #'che-workspace-enable-worktree session temp-dir))
          (path (che-workspace-path workspace))
          (original (symbol-function 'che-workspace--git)))
     (che-workspace-test--set-root session path)
     (cl-letf (((symbol-function 'che-workspace--git)
                (lambda (root &rest arguments)
                  (if (equal (seq-take arguments 2)
                             '("worktree" "remove"))
                      (error "simulated remove failure")
                    (apply original root arguments)))))
       (should-error (che-workspace-test--settle #'che-workspace-release session)))
     (should (file-directory-p path))
     (should (eq 'releasing (che-workspace-status workspace)))
     (should (equal (file-name-as-directory (file-truename temp-dir))
                    (che-session-root-directory session)))
     (should (equal (file-name-as-directory (file-truename temp-dir))
                    (che-session-working-directory session)))
     (che-workspace-test--settle #'che-workspace-release session t))))

(ert-deftest che-workspace-release-preserves-directories-outside-workspace ()
  "Release changes only session references that still point into the workspace."
  (che-test-with-temp-dir
   (che-workspace-test--repository temp-dir)
   (let* ((outside (expand-file-name "outside" che-state-dir))
          (che-workspace-directory
           (expand-file-name "workspaces/" che-state-dir))
          (che-worktree-directory
           (expand-file-name "worktrees/" che-state-dir))
          (che-workspace--registry (make-hash-table :test 'equal))
          (session (che-session-create "Preserve explicit cwd" 'test-model))
          (workspace (che-workspace-test--settle #'che-workspace-enable-worktree session temp-dir)))
     (make-directory outside t)
     (che-workspace-test--set-working-directory session outside)
     (che-session-metadata-set session 'project-root
                                (file-name-as-directory outside))
     (che-workspace-test--settle #'che-workspace-release session)
     (should (equal (file-name-as-directory outside)
                    (che-session-working-directory session)))
     (should (equal (file-name-as-directory outside)
                    (che-session-metadata-get session 'project-root)))
     (should (eq 'released (che-workspace-status workspace))))))

(ert-deftest che-workspace-release-does-not-delete-before-session-save ()
  "A return persistence failure leaves the owned path untouched."
  (che-test-with-temp-dir
   (che-workspace-test--repository temp-dir)
   (let* ((che-workspace-directory
           (expand-file-name "workspaces/" che-state-dir))
          (che-worktree-directory
           (expand-file-name "worktrees/" che-state-dir))
          (che-workspace--registry (make-hash-table :test 'equal))
          (session (che-session-create "Failed return save" 'test-model))
          (workspace (che-workspace-test--settle #'che-workspace-enable-worktree session temp-dir))
          (path (che-workspace-path workspace)))
     (che-workspace-test--set-root session path)
     (cl-letf (((symbol-function 'che-session-update-metadata-async)
                (lambda (&rest _args) (error "simulated session publication failure"))))
       (should-error (che-workspace-test--settle #'che-workspace-release session)))
     (should (file-directory-p path))
     (should (eq 'releasing (che-workspace-status workspace)))
     (should (equal path (che-session-root-directory session)))
     (che-workspace-test--settle #'che-workspace-release session t))))

(ert-deftest che-workspace-missing-source-returns-to-root-needing-attention ()
  "A vanished source reanchors the session without deleting the workspace."
  (che-test-with-temp-dir
   (let* ((source (expand-file-name "source" temp-dir))
          (fallback (expand-file-name "fallback" temp-dir))
          (che-workspace-directory
           (expand-file-name "workspaces/" che-state-dir))
          (che-worktree-directory
           (expand-file-name "worktrees/" che-state-dir))
          (che-workspace--registry (make-hash-table :test 'equal)))
     (make-directory source)
     (make-directory fallback)
     (che-workspace-test--repository source)
     (let* ((session (che-session-create "Missing source" 'test-model))
            (workspace (che-workspace-test--settle #'che-workspace-enable-worktree session source))
            (path (che-workspace-path workspace)))
       (che-workspace-test--set-root session fallback)
       (delete-directory source t)
       (let ((result (che-workspace-test--settle #'che-workspace-release session t)))
         (should (eq 'needs-attention
                     (che-workspace-observation-state result))))
       (should (file-directory-p path))
       (should (eq 'needs-attention (che-workspace-status workspace)))
       (should (equal (file-name-as-directory (file-truename fallback))
                      (che-session-working-directory session)))
       (should (equal (file-name-as-directory (file-truename fallback))
                      (che-session-metadata-get session 'project-root)))))))

(ert-deftest che-workspace-release-refuses-a-target-inside-owned-path ()
  "Cleanup cannot leave a registered target pointing at a removed workspace."
  (che-test-with-temp-dir
   (che-workspace-test--repository temp-dir)
   (let* ((che-workspace-directory
           (expand-file-name "workspaces/" che-state-dir))
          (che-worktree-directory
           (expand-file-name "worktrees/" che-state-dir))
          (che-workspace--registry (make-hash-table :test 'equal))
          (session (che-session-create "Target guard" 'test-model))
          (workspace (che-workspace-test--settle #'che-workspace-enable-worktree session temp-dir))
          (path (che-workspace-path workspace)))
     (che-work-target-test--mutate #'che-work-target-register session path)
     (should-error (che-workspace-test--settle #'che-workspace-release session)
                   :type 'che-workspace-return-invalid)
     (should (file-directory-p path))
     (should (eq 'owned-active (che-workspace-status workspace))))))

(provide 'test-che-workspace)
;;; test-che-workspace.el ends here
