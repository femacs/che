;;; test-che-tool-workspace.el --- Typed workspace tool tests -*- lexical-binding: t; -*-

(require 'ert)
(require 'test-helper)
(require 'che-tool-workspace)
(require 'che-capability-packs)

(defun che-tool-workspace-test--git (root &rest args)
  "Run Git ARGS at ROOT for workspace tool tests."
  (with-temp-buffer
    (let ((status (apply #'process-file "git" nil t nil "-C" root args)))
      (unless (zerop status)
        (error "Git test setup failed: %s" (buffer-string)))
      (string-trim (buffer-string)))))

(defun che-tool-workspace-test--repository (root)
  "Create one committed Git repository at ROOT."
  (che-tool-workspace-test--git root "init" "-q")
  (che-tool-workspace-test--git root "config" "user.name" "Chat Test")
  (che-tool-workspace-test--git
   root "config" "user.email" "chat@example.invalid")
  (with-temp-file (expand-file-name "tracked.txt" root) (insert "base"))
  (che-tool-workspace-test--git root "add" ".")
  (che-tool-workspace-test--git root "commit" "-qm" "base"))

(defun che-tool-workspace-test--settle (plan)
  "Await the actual asynchronous tool in this batch fixture."
  (let (done result failure)
    (che-tool-workspace--run-async
     (list plan) (lambda (value) (setq result value done t))
     (lambda (message) (setq failure message done t)))
    (with-timeout (30 (ert-fail "Workspace tool publication timeout"))
      (while (not done) (accept-process-output nil 0.001)))
    (when failure (error "%s" failure))
    result))

(ert-deftest che-tool-workspace-registers-one-closed-operation-tool ()
  "Workspace authority is exposed as one typed capability tool."
  (let ((tool (che-tool-forge-get 'vcs_workspace)))
    (should tool)
    (should (equal (che-forged-tool-capability-fields tool)
                   '(workspace workingDirectory)))
    (should (member 'vcs_workspace che-capability-programming-workspace-tools))))

(ert-deftest che-tool-workspace-prepares-exact-operation-and-effects ()
  "Preparation binds approval to the exact workspace mutation."
  (let* ((tool (che-tool-forge-get 'vcs_workspace))
         (call '(:id "call-1" :name "vcs_workspace"
                     :arguments (("operation" . "release")
                                 ("workspace_id" . "workspace-1")
                                 ("observation_revision" . "revision-1"))))
         (prepared (che-tool-workspace--prepare tool call))
         (derived (plist-get prepared :tool))
         (plan (cdr (assoc "__normalized_plan"
                           (plist-get (plist-get prepared :call) :arguments)))))
    (should (equal (alist-get 'operation plan) "workspace.release"))
    (should (equal (che-forged-tool-effects derived)
                   '(read write destructive state)))
    (should (equal (che-tool-workspace--resources
                    (plist-get prepared :call))
                   '((:resource "workspace:workspace-1"
                      :mode write :exclusive t))))))

(ert-deftest che-tool-workspace-binds-state-to-the-persistent-session ()
  "Workspace operations ignore an ephemeral execution-session projection."
  (che-test-with-temp-dir
   (che-tool-workspace-test--repository temp-dir)
   (let* ((che-workspace-directory
           (expand-file-name "workspaces/" che-state-dir))
          (che-worktree-directory
           (expand-file-name "worktrees/" che-state-dir))
          (che-workspace--registry (make-hash-table :test 'equal))
          (state-session (che-session-create "State" 'test-model))
          (execution-session (che-session-create "Projection" 'test-model))
          (che-tool-caller-current-session execution-session)
          (che-tool-caller-current-state-session state-session)
          (result (che-tool-workspace-test--settle '((action . "inspect")))))
     (should (equal (alist-get 'sessionId (alist-get 'observation result))
                    (che-session-id state-session))))))

(ert-deftest che-tool-workspace-preparation-freezes-create-revision ()
  "Create approval receives a canonical repository and exact commit."
  (che-test-with-temp-dir
   (che-tool-workspace-test--repository temp-dir)
   (let* ((tool (che-tool-forge-get 'vcs_workspace))
          (call `(:id "call-create" :name "vcs_workspace"
                  :arguments (("operation" . "create")
                              ("source_root" . ,temp-dir)
                              ("observation_revision" . "absent-revision"))))
          (prepared (che-tool-workspace--prepare tool call))
          (plan (cdr (assoc "__normalized_plan"
                            (plist-get (plist-get prepared :call) :arguments)))))
     (should (equal (alist-get 'sourceRoot plan)
                    (file-name-as-directory (file-truename temp-dir))))
     (should (equal (alist-get 'baseRevision plan)
                    (che-tool-workspace-test--git temp-dir "rev-parse" "HEAD"))))))

(ert-deftest che-tool-workspace-runs-inspect-create-release-sequence ()
  "The normal capability path uses revision-bound workspace transitions."
  (che-test-with-temp-dir
   (che-tool-workspace-test--repository temp-dir)
   (let* ((che-workspace-directory
           (expand-file-name "workspaces/" che-state-dir))
          (che-worktree-directory
           (expand-file-name "worktrees/" che-state-dir))
          (che-workspace--registry (make-hash-table :test 'equal))
          (session (che-session-create "Workspace tool" 'test-model))
          (che-tool-caller-current-session session)
          (absent (che-tool-workspace-test--settle '((action . "inspect"))))
          (revision (alist-get 'revision (alist-get 'observation absent)))
          (created
           (che-tool-workspace-test--settle
            `((action . "create")
              (sourceRoot . ,temp-dir)
              (observationRevision . ,revision))))
          (created-observation (alist-get 'observation created))
          (workspace-id (alist-get 'workspaceId created-observation)))
     (should (equal (alist-get 'state created-observation) "owned-active"))
     (let ((refused
            (che-tool-workspace-test--settle
             `((action . "create")
               (sourceRoot . ,temp-dir)
               (observationRevision
                . ,(alist-get 'revision created-observation))))))
       (should (equal (alist-get 'status refused) "refused"))
       (should (equal (alist-get 'errorType refused) "che-workspace-occupied"))
       (dolist (field '(workspaceId revision state sourceRoot path))
         (should (equal (alist-get field (alist-get 'observation refused))
                        (alist-get field created-observation))))
       (should (equal (che-workspace-id (che-workspace-get session)) workspace-id)))
     (let ((released
            (che-tool-workspace-test--settle
             `((action . "release")
               (workspaceId . ,workspace-id)
               (observationRevision
                . ,(alist-get 'revision created-observation))
               (discardChanges . nil)))))
       (should (equal (alist-get 'state (alist-get 'observation released))
                      "released"))))))

(ert-deftest che-tool-workspace-owned-session-awaits-atomic-path-publication ()
  "Creation and release fence real tool completion on ordered Session ACK."
  (che-test-with-temp-dir
   (che-tool-workspace-test--repository temp-dir)
   (let* ((che-workspace-directory (expand-file-name "workspaces/" che-state-dir))
          (che-worktree-directory (expand-file-name "worktrees/" che-state-dir))
          (che-workspace--registry (make-hash-table :test 'equal))
          (session (che-session-create "Owned writer" 'test-model))
          (che-tool-caller-current-state-session session)
          (initial (che-session-save-async session))
          done result failure (calls 0))
     (with-timeout (30 (ert-fail "Initial publication timeout"))
       (while (not (che-session-store-handle-done-p initial))
         (accept-process-output nil 0.001)))
     (should (che-session-store-handle-published-p initial))
     (let* ((before (copy-tree (che-session-metadata session)))
            (observation (che-workspace-inspect session)))
       (cl-letf (((symbol-function 'che-session-save)
                  (lambda (&rest _) (ert-fail "Synchronous workspace Session save"))))
         (che-tool-workspace--run-async
          (list `((action . "create") (sourceRoot . ,temp-dir)
                  (observationRevision . ,(che-workspace-observation-revision observation))))
          (lambda (value) (setq result value done t) (cl-incf calls))
          (lambda (message) (setq failure message done t)))
         (should-not done)
         (should (equal before (che-session-metadata session)))
         (with-timeout (30 (ert-fail "Create publication timeout"))
           (while (not done) (accept-process-output nil 0.001)))
         (should-not failure)
         (should (= calls 1))
         (let* ((created (alist-get 'observation result))
                (path (alist-get 'path created)))
           (should (equal path (file-truename (che-session-metadata-get session 'working-directory))))
           (should (equal path (file-truename (che-session-metadata-get session 'project-root))))
           (setq done nil)
           (che-tool-workspace--run-async
            (list `((action . "release")
                    (workspaceId . ,(alist-get 'workspaceId created))
                    (observationRevision . ,(alist-get 'revision created))))
            (lambda (value) (setq result value done t) (cl-incf calls))
            (lambda (message) (setq failure message done t)))
           (should-not done)
           (should (file-directory-p path))
           (with-timeout (30 (ert-fail "Release publication timeout"))
             (while (not done) (accept-process-output nil 0.001)))
           (should-not failure)
           (should (= calls 2))
           (should-not (file-directory-p path))
           (should (equal "released" (alist-get 'state (alist-get 'observation result))))))))))

(ert-deftest che-tool-workspace-release-cancellation-and-conflict-preserve-path ()
  "A cancelled or conflicted return never admits the physical deletion."
  (dolist (mode '(cancel conflict))
    (che-test-with-temp-dir
     (che-tool-workspace-test--repository temp-dir)
     (let* ((che-workspace-directory (expand-file-name "workspaces/" che-state-dir))
            (che-worktree-directory (expand-file-name "worktrees/" che-state-dir))
            (che-workspace--registry (make-hash-table :test 'equal))
            (session (che-session-create "Release fence" 'test-model))
            (che-tool-caller-current-state-session session)
            (absent (che-workspace-inspect session))
            (created (che-tool-workspace-test--settle
                      `((action . "create") (sourceRoot . ,temp-dir)
                        (observationRevision . ,(che-workspace-observation-revision absent)))))
            (observation (alist-get 'observation created))
            (path (alist-get 'path observation))
            (store (che-session-storage session))
            (successes 0) (failures 0)
            (cancel
             (che-tool-workspace--run-async
              (list `((action . "release")
                      (workspaceId . ,(alist-get 'workspaceId observation))
                      (observationRevision . ,(alist-get 'revision observation))))
              (lambda (_) (cl-incf successes))
              (lambda (_) (cl-incf failures)))))
       (if (eq mode 'cancel) (funcall cancel)
         (setf (che-session-name session) "Concurrent change"))
       (with-timeout (30 (ert-fail "Release refusal timeout"))
         (while (> (che-session-store-pending store) 0)
           (accept-process-output nil 0.001)))
       (should (= successes 0))
       (should (= failures (if (eq mode 'cancel) 0 1)))
       (should (file-directory-p path))
       (should (equal "owned-active"
                      (alist-get 'status (che-session-metadata-get session 'workspace))))))))

(provide 'test-che-tool-workspace)
;;; test-che-tool-workspace.el ends here
