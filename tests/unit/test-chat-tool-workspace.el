;;; test-chat-tool-workspace.el --- Typed workspace tool tests -*- lexical-binding: t; -*-

(require 'ert)
(require 'test-helper)
(require 'chat-tool-workspace)
(require 'chat-capability-packs)

(defun chat-tool-workspace-test--git (root &rest args)
  "Run Git ARGS at ROOT for workspace tool tests."
  (with-temp-buffer
    (let ((status (apply #'process-file "git" nil t nil "-C" root args)))
      (unless (zerop status)
        (error "Git test setup failed: %s" (buffer-string)))
      (string-trim (buffer-string)))))

(defun chat-tool-workspace-test--repository (root)
  "Create one committed Git repository at ROOT."
  (chat-tool-workspace-test--git root "init" "-q")
  (chat-tool-workspace-test--git root "config" "user.name" "Chat Test")
  (chat-tool-workspace-test--git
   root "config" "user.email" "chat@example.invalid")
  (with-temp-file (expand-file-name "tracked.txt" root) (insert "base"))
  (chat-tool-workspace-test--git root "add" ".")
  (chat-tool-workspace-test--git root "commit" "-qm" "base"))

(ert-deftest chat-tool-workspace-registers-one-closed-operation-tool ()
  "Workspace authority is exposed as one typed capability tool."
  (let ((tool (chat-tool-forge-get 'vcs_workspace)))
    (should tool)
    (should (equal (chat-forged-tool-capability-fields tool)
                   '(workspace workingDirectory)))
    (should (member 'vcs_workspace chat-capability-programming-workspace-tools))))

(ert-deftest chat-tool-workspace-prepares-exact-operation-and-effects ()
  "Preparation binds approval to the exact workspace mutation."
  (let* ((tool (chat-tool-forge-get 'vcs_workspace))
         (call '(:id "call-1" :name "vcs_workspace"
                     :arguments (("operation" . "release")
                                 ("workspace_id" . "workspace-1")
                                 ("observation_revision" . "revision-1"))))
         (prepared (chat-tool-workspace--prepare tool call))
         (derived (plist-get prepared :tool))
         (plan (cdr (assoc "__normalized_plan"
                           (plist-get (plist-get prepared :call) :arguments)))))
    (should (equal (alist-get 'operation plan) "workspace.release"))
    (should (equal (chat-forged-tool-effects derived)
                   '(read write destructive state)))
    (should (equal (chat-tool-workspace--resources
                    (plist-get prepared :call))
                   '((:resource "workspace:workspace-1"
                      :mode write :exclusive t))))))

(ert-deftest chat-tool-workspace-binds-state-to-the-persistent-session ()
  "Workspace operations ignore an ephemeral execution-session projection."
  (chat-test-with-temp-dir
   (chat-tool-workspace-test--repository temp-dir)
   (let* ((chat-workspace-directory
           (expand-file-name "workspaces/" chat-state-dir))
          (chat-worktree-directory
           (expand-file-name "worktrees/" chat-state-dir))
          (chat-workspace--registry (make-hash-table :test 'equal))
          (state-session (chat-session-create "State" 'test-model))
          (execution-session (chat-session-create "Projection" 'test-model))
          (chat-tool-caller-current-session execution-session)
          (chat-tool-caller-current-state-session state-session)
          (result (chat-tool-workspace-run '((action . "inspect")))))
     (should (equal (alist-get 'sessionId (alist-get 'observation result))
                    (chat-session-id state-session))))))

(ert-deftest chat-tool-workspace-preparation-freezes-create-revision ()
  "Create approval receives a canonical repository and exact commit."
  (chat-test-with-temp-dir
   (chat-tool-workspace-test--repository temp-dir)
   (let* ((tool (chat-tool-forge-get 'vcs_workspace))
          (call `(:id "call-create" :name "vcs_workspace"
                  :arguments (("operation" . "create")
                              ("source_root" . ,temp-dir)
                              ("observation_revision" . "absent-revision"))))
          (prepared (chat-tool-workspace--prepare tool call))
          (plan (cdr (assoc "__normalized_plan"
                            (plist-get (plist-get prepared :call) :arguments)))))
     (should (equal (alist-get 'sourceRoot plan)
                    (file-name-as-directory (file-truename temp-dir))))
     (should (equal (alist-get 'baseRevision plan)
                    (chat-tool-workspace-test--git temp-dir "rev-parse" "HEAD"))))))

(ert-deftest chat-tool-workspace-runs-inspect-create-release-sequence ()
  "The normal capability path uses revision-bound workspace transitions."
  (chat-test-with-temp-dir
   (chat-tool-workspace-test--repository temp-dir)
   (let* ((chat-workspace-directory
           (expand-file-name "workspaces/" chat-state-dir))
          (chat-worktree-directory
           (expand-file-name "worktrees/" chat-state-dir))
          (chat-workspace--registry (make-hash-table :test 'equal))
          (session (chat-session-create "Workspace tool" 'test-model))
          (chat-tool-caller-current-session session)
          (absent (chat-tool-workspace-run '((action . "inspect"))))
          (revision (alist-get 'revision (alist-get 'observation absent)))
          (created
           (chat-tool-workspace-run
            `((action . "create")
              (sourceRoot . ,temp-dir)
              (observationRevision . ,revision))))
          (created-observation (alist-get 'observation created))
          (workspace-id (alist-get 'workspaceId created-observation)))
     (should (equal (alist-get 'state created-observation) "owned-active"))
     (let ((released
            (chat-tool-workspace-run
             `((action . "release")
               (workspaceId . ,workspace-id)
               (observationRevision
                . ,(alist-get 'revision created-observation))
               (discardChanges . nil)))))
       (should (equal (alist-get 'state (alist-get 'observation released))
                      "released"))))))

(provide 'test-chat-tool-workspace)
;;; test-chat-tool-workspace.el ends here
