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
          (result (che-tool-workspace-run '((action . "inspect")))))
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
          (absent (che-tool-workspace-run '((action . "inspect"))))
          (revision (alist-get 'revision (alist-get 'observation absent)))
          (created
           (che-tool-workspace-run
            `((action . "create")
              (sourceRoot . ,temp-dir)
              (observationRevision . ,revision))))
          (created-observation (alist-get 'observation created))
          (workspace-id (alist-get 'workspaceId created-observation)))
     (should (equal (alist-get 'state created-observation) "owned-active"))
     (let ((refused
            (che-tool-workspace-run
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
            (che-tool-workspace-run
             `((action . "release")
               (workspaceId . ,workspace-id)
               (observationRevision
                . ,(alist-get 'revision created-observation))
               (discardChanges . nil)))))
       (should (equal (alist-get 'state (alist-get 'observation released))
                      "released"))))))

(provide 'test-che-tool-workspace)
;;; test-che-tool-workspace.el ends here
