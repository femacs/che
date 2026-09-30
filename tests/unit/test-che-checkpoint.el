;;; test-che-checkpoint.el --- Owned recovery tests -*- lexical-binding: t -*-

(require 'ert)
(require 'test-helper)
(require 'che-checkpoint)
(require 'che-files)

(defun che-checkpoint-test--git (root &rest args)
  "Run Git ARGS in ROOT for checkpoint tests."
  (with-temp-buffer
    (let ((status (apply #'process-file "git" nil t nil "-C" root args)))
      (unless (zerop status)
        (error "Git test setup failed: %s" (buffer-string)))
      (string-trim (buffer-string)))))

(defun che-checkpoint-test--repository (root)
  "Initialize a committed repository at ROOT."
  (che-checkpoint-test--git root "init" "-q")
  (che-checkpoint-test--git root "config" "user.name" "Chat Test")
  (che-checkpoint-test--git root "config" "user.email" "chat@example.invalid")
  (with-temp-file (expand-file-name "owned.txt" root) (insert "before"))
  (with-temp-file (expand-file-name "user.txt" root) (insert "base"))
  (che-checkpoint-test--git root "add" ".")
  (che-checkpoint-test--git root "commit" "-qm" "base"))

(defun che-checkpoint-test--session (root)
  "Return a saved code-capable session rooted at ROOT."
  (let ((session (che-session-create "Checkpoint" 'test-model)))
    (che-session-metadata-set session 'project-root
                               (file-name-as-directory root))
    (che-session-metadata-set session 'working-directory
                               (file-name-as-directory root))
    (che-session-save session)
    session))

(ert-deftest che-checkpoint-rejects-unknown-durable-fields ()
  "Checkpoint and owned-file records require their exact current shapes."
  (let* ((file (che-checkpoint-file-create
                :path "owned.txt" :status 'captured :original-kind 'absent))
         (checkpoint (che-checkpoint-create-record
                      :id "checkpoint-test" :session-id "session-test"
                      :turn-id 1 :reason 'user-turn :status 'active
                      :workspace-kind 'checkout :files (list file)))
         (file-record (che-checkpoint--file-to-json file))
         (record (che-checkpoint--to-json checkpoint)))
    (should-error
     (che-checkpoint--file-from-json
      (append file-record '((unexpected . t))))
     :type 'che-checkpoint-invalid)
    (should-error
     (che-checkpoint--from-json
      (append record '((unexpected . t))))
     :type 'che-checkpoint-invalid)))

(ert-deftest che-checkpoint-create-normalizes-persisted-id-vectors ()
  "A decoded checkpoint ID array remains appendable on the next Turn."
  (che-test-with-temp-dir
   (che-checkpoint-test--repository temp-dir)
   (let* ((che-checkpoint-directory
           (expand-file-name "checkpoints/" che-state-dir))
          (che-checkpoint--registry (make-hash-table :test 'equal))
          (default-directory temp-dir)
          (session (che-checkpoint-test--session temp-dir))
          (prior-ids ["checkpoint-old-1" "checkpoint-old-2"]))
     (che-session-metadata-set session 'checkpoint-ids prior-ids)
     (let ((checkpoint (che-checkpoint-create session :turn-id 3))
           (ids (che-session-metadata-get session 'checkpoint-ids)))
       (should (listp ids))
       (should (equal ids
                      (list "checkpoint-old-1"
                            "checkpoint-old-2"
                            (che-checkpoint-id checkpoint))))))))

(ert-deftest che-checkpoint-bounds-large-untracked-status-observation ()
  "Checkpoint diagnostics never persist an unbounded porcelain listing."
  (che-test-with-temp-dir
   (che-checkpoint-test--repository temp-dir)
   (let* ((che-checkpoint-directory
           (expand-file-name "checkpoints/" che-state-dir))
          (che-checkpoint--registry (make-hash-table :test 'equal))
          (generated (expand-file-name "generated/" temp-dir))
          (session (che-checkpoint-test--session temp-dir)))
     (make-directory generated t)
     (dotimes (index 100)
       (with-temp-file (expand-file-name (format "%03d.out" index) generated)
         (insert (make-string 1024 ?x))))
     (let* ((checkpoint (che-checkpoint-create session :turn-id 1))
            (summary (che-checkpoint-git-status checkpoint))
            (sample (alist-get 'sample summary)))
       (should (= 1 (alist-get 'entryCount summary)))
       (should (= 64 (length (alist-get 'digest summary))))
       (should (<= (length sample) che-checkpoint-git-status-sample-limit))
       (should (< (string-bytes (json-encode summary)) 4096))))))

(ert-deftest che-checkpoint-binds-the-managed-workspace-id ()
  "Checkpoint paths remain bound to the exact owned workspace identity."
  (che-test-with-temp-dir
   (che-checkpoint-test--repository temp-dir)
   (let* ((che-checkpoint-directory
           (expand-file-name "checkpoints/" che-state-dir))
          (che-workspace-directory
           (expand-file-name "workspaces/" che-state-dir))
          (che-worktree-directory
           (expand-file-name "worktrees/" che-state-dir))
          (che-checkpoint--registry (make-hash-table :test 'equal))
          (che-workspace--registry (make-hash-table :test 'equal))
          (session (che-checkpoint-test--session temp-dir))
          (workspace (che-workspace-enable-worktree session temp-dir))
          (checkpoint (che-checkpoint-create session :turn-id 1))
          (path (expand-file-name "owned.txt"
                                  (che-workspace-path workspace))))
     (should (equal (che-checkpoint-workspace-id checkpoint)
                    (che-workspace-id workspace)))
     (should (eq (che-checkpoint-workspace-kind checkpoint) 'worktree))
     (che-checkpoint-capture-path checkpoint path)
     (setf (che-workspace-id workspace) "workspace-replaced")
     (should-error (che-checkpoint-capture-path checkpoint path)
                   :type 'che-checkpoint-workspace-mismatch)
     (setf (che-workspace-id workspace)
           (che-checkpoint-workspace-id checkpoint))
     (che-workspace-release session t))))

(ert-deftest che-checkpoint-refuses-an-unregistered-lookalike-workspace ()
  "An ordinary directory at an old worktree path has no recovery authority."
  (che-test-with-temp-dir
   (che-checkpoint-test--repository temp-dir)
   (let* ((che-checkpoint-directory
           (expand-file-name "checkpoints/" che-state-dir))
          (che-workspace-directory
           (expand-file-name "workspaces/" che-state-dir))
          (che-worktree-directory
           (expand-file-name "worktrees/" che-state-dir))
          (che-checkpoint--registry (make-hash-table :test 'equal))
          (che-workspace--registry (make-hash-table :test 'equal))
          (session (che-checkpoint-test--session temp-dir))
          (workspace (che-workspace-enable-worktree session temp-dir))
          (checkpoint (che-checkpoint-create session :turn-id 1))
          (worktree (che-workspace-path workspace))
          (path (expand-file-name "owned.txt" worktree)))
     (che-checkpoint-test--git temp-dir "worktree" "remove" "--force" worktree)
     (make-directory worktree t)
     (with-temp-file path (insert "lookalike"))
     (should-error (che-checkpoint-capture-path checkpoint path)
                   :type 'che-checkpoint-workspace-mismatch)
     (should (equal (with-temp-buffer
                      (insert-file-contents path)
                      (buffer-string))
                    "lookalike")))))

(ert-deftest che-checkpoint-owned-rollback-preserves-preexisting-dirty-work ()
  "Rollback restores one owned file and leaves unrelated user dirt intact."
  (che-test-with-temp-dir
   (che-checkpoint-test--repository temp-dir)
   (let* ((che-checkpoint-directory
           (expand-file-name "checkpoints/" che-state-dir))
          (che-checkpoint--registry (make-hash-table :test 'equal))
          (che-files-allowed-directories (list temp-dir))
          (default-directory temp-dir)
          (session (che-checkpoint-test--session temp-dir))
          (owned (expand-file-name "owned.txt" temp-dir))
          (user-file (expand-file-name "user.txt" temp-dir)))
     (with-temp-file user-file (insert "user dirty before turn"))
     (let ((checkpoint (che-checkpoint-create session :turn-id 1)))
       (che-checkpoint-capture-path checkpoint owned)
       (with-temp-file owned (insert "agent change"))
       (che-checkpoint-complete-paths checkpoint (list owned))
       (let ((loaded (che-checkpoint-get
                      (che-checkpoint-id checkpoint)
                      (che-session-id session))))
         (should loaded)
         (che-checkpoint-rollback-code loaded)
         (should (equal (with-temp-buffer
                          (insert-file-contents owned)
                          (buffer-string))
                        "before"))
         (should (equal (with-temp-buffer
                          (insert-file-contents user-file)
                          (buffer-string))
                        "user dirty before turn")))))))

(ert-deftest che-checkpoint-observes-each-direct-write-state-transition ()
  "A repeated no-op write is not semantic progress after an earlier mutation."
  (che-test-with-temp-dir
   (che-checkpoint-test--repository temp-dir)
   (let* ((che-checkpoint-directory
           (expand-file-name "checkpoints/" che-state-dir))
          (che-checkpoint--registry (make-hash-table :test 'equal))
          (che-files-allowed-directories (list temp-dir))
          (default-directory temp-dir)
          (session (che-checkpoint-test--session temp-dir))
          (path (expand-file-name "owned.txt" temp-dir))
          (call `(:name "files_write" :arguments (("path" . ,path)))))
     (che-checkpoint-create session :turn-id 1)
     (che-checkpoint-before-tool session 1 call)
     (with-temp-file path (insert "first"))
     (should (eq (che-checkpoint-tool-change-status session 1 call) 'changed))
     (che-checkpoint-complete-tool session 1 call)
     (che-checkpoint-before-tool session 1 call)
     (with-temp-file path (insert "first"))
     (should (eq (che-checkpoint-tool-change-status session 1 call)
                 'unchanged))
     (che-checkpoint-complete-tool session 1 call)
     (che-checkpoint-before-tool session 1 call)
     (with-temp-file path (insert "second"))
     (should (eq (che-checkpoint-tool-change-status session 1 call)
                 'changed)))))

(ert-deftest che-checkpoint-external-drift-refuses-before-overwrite ()
  "Current bytes differing from the runtime post-digest block rollback."
  (che-test-with-temp-dir
   (che-checkpoint-test--repository temp-dir)
   (let* ((che-checkpoint-directory
           (expand-file-name "checkpoints/" che-state-dir))
          (che-checkpoint--registry (make-hash-table :test 'equal))
          (session (che-checkpoint-test--session temp-dir))
          (path (expand-file-name "owned.txt" temp-dir))
          (checkpoint (che-checkpoint-create session :turn-id 1)))
     (che-checkpoint-capture-path checkpoint path)
     (with-temp-file path (insert "agent change"))
     (che-checkpoint-complete-paths checkpoint (list path))
     (with-temp-file path (insert "external change"))
     (should-error (che-checkpoint-rollback-code checkpoint)
                   :type 'che-checkpoint-external-drift)
     (should (equal (with-temp-buffer
                      (insert-file-contents path)
                      (buffer-string))
                    "external change"))
     (che-checkpoint-rollback-code checkpoint t)
     (should (equal (with-temp-buffer
                      (insert-file-contents path)
                      (buffer-string))
                    "before")))))

(ert-deftest che-checkpoint-restores-new-deleted-binary-and-executable-paths ()
  "Owned snapshots preserve absence, bytes, links and executable mode."
  (che-test-with-temp-dir
   (che-checkpoint-test--repository temp-dir)
   (let* ((che-checkpoint-directory
           (expand-file-name "checkpoints/" che-state-dir))
          (che-checkpoint--registry (make-hash-table :test 'equal))
          (session (che-checkpoint-test--session temp-dir))
          (new-file (expand-file-name "new.bin" temp-dir))
          (deleted (expand-file-name "owned.txt" temp-dir))
          (executable (expand-file-name "run.sh" temp-dir))
          (link (expand-file-name "owned-link" temp-dir))
          (checkpoint (che-checkpoint-create session :turn-id 1)))
     (with-temp-file executable (insert "#!/bin/sh\nexit 0\n"))
     (set-file-modes executable #o755)
     (make-symbolic-link "owned.txt" link)
     (che-checkpoint-capture-paths checkpoint
                                    (list new-file deleted executable link))
     (with-temp-buffer
       (set-buffer-multibyte nil)
       (insert (unibyte-string 0 1 2 255))
       (write-region (point-min) (point-max) new-file nil 'silent))
     (delete-file deleted)
     (with-temp-file executable (insert "changed\n"))
     (set-file-modes executable #o644)
     (delete-file link)
     (make-symbolic-link "user.txt" link)
     (che-checkpoint-complete-paths checkpoint
                                     (list new-file deleted executable link))
     (che-checkpoint-rollback-code checkpoint)
     (should-not (file-exists-p new-file))
     (should (equal (with-temp-buffer
                      (insert-file-contents deleted)
                      (buffer-string))
                    "before"))
     (should (= (logand (file-modes executable) #o777) #o755))
     (should (equal (with-temp-buffer
                      (insert-file-contents executable)
                      (buffer-string))
                    "#!/bin/sh\nexit 0\n"))
     (should (equal (file-symlink-p link) "owned.txt")))))

(ert-deftest che-checkpoint-refuses-a-forged-path-outside-the-workspace ()
  "A reloaded or corrupted entry cannot escape its checkpoint root."
  (che-test-with-temp-dir
   (che-checkpoint-test--repository temp-dir)
   (let* ((che-checkpoint-directory
           (expand-file-name "checkpoints/" che-state-dir))
          (che-checkpoint--registry (make-hash-table :test 'equal))
          (session (che-checkpoint-test--session temp-dir))
          (owned (expand-file-name "owned.txt" temp-dir))
          (outside (expand-file-name "outside.txt"
                                     (file-name-directory temp-dir)))
          (checkpoint (che-checkpoint-create session :turn-id 1)))
     (unwind-protect
         (progn
           (with-temp-file outside (insert "outside"))
           (che-checkpoint-capture-path checkpoint owned)
           (with-temp-file owned (insert "agent change"))
           (che-checkpoint-complete-paths checkpoint (list owned))
           (setf (che-checkpoint-file-path
                  (car (che-checkpoint-files checkpoint)))
                 "../outside.txt")
           (should-error (che-checkpoint-rollback-code checkpoint t)
                         :type 'che-checkpoint-workspace-mismatch)
           (should (equal (with-temp-buffer
                            (insert-file-contents outside)
                            (buffer-string))
                          "outside")))
       (when (file-exists-p outside)
         (delete-file outside))))))

(ert-deftest che-checkpoint-conversation-rollback-branches-without-truncation ()
  "Conversation recovery creates a sibling from the saved head."
  (che-test-with-temp-dir
   (che-checkpoint-test--repository temp-dir)
   (let* ((che-checkpoint-directory
           (expand-file-name "checkpoints/" che-state-dir))
          (che-checkpoint--registry (make-hash-table :test 'equal))
          (session (che-checkpoint-test--session temp-dir))
          (first (make-che-message :id "before-turn" :role :assistant
                                    :content "before")))
     (che-session-add-message session first)
     (let ((checkpoint (che-checkpoint-create session :turn-id 2)))
       (che-session-add-message
        session (make-che-message :id "user-turn" :role :user :content "do"))
       (che-session-add-message
        session (make-che-message :id "answer" :role :assistant :content "done"))
       (let ((branch (che-checkpoint-rollback-conversation checkpoint session)))
         (should (= (length (che-session-messages session)) 3))
         (should (= (length (che-session-messages branch)) 1))
         (should (equal (che-message-id
                         (car (che-session-messages branch)))
                        "before-turn"))
         (should (equal (che-session-parent-session-id branch)
                        (che-session-id session))))))))

(ert-deftest che-checkpoint-failed-new-turn-does-not-mutate-previous-turn ()
  "A lifecycle failure without its own checkpoint leaves the prior one alone."
  (che-test-with-temp-dir
   (che-checkpoint-test--repository temp-dir)
   (let* ((che-checkpoint-directory
           (expand-file-name "checkpoints/" che-state-dir))
          (che-checkpoint--registry (make-hash-table :test 'equal))
          (session (che-checkpoint-test--session temp-dir))
          (checkpoint (che-checkpoint-create session :turn-id 1))
          (event (che-event-create
                  :type 'turn-failed
                  :session-id (che-session-id session)
                  :turn-id 2)))
     (che-checkpoint-observe-event event)
     (should-not (che-checkpoint-boundaries checkpoint))
     (should-not (che-checkpoint-for-turn session 2)))))

(provide 'test-che-checkpoint)
;;; test-che-checkpoint.el ends here

(ert-deftest che-checkpoint-records-a-declared-write-outside-the-workspace ()
  "A declared write outside the root is a recorded gap, not a refused call.

The declaration is a capture instruction.  Refusing it would trade the model's
task for a capability the checkpoint never had, so the path is recorded as an
`unowned-write' limitation and the call goes on (Spec 018)."
  (che-test-with-temp-dir
   (che-checkpoint-test--repository temp-dir)
   (let* ((che-checkpoint-directory
           (expand-file-name "checkpoints/" che-state-dir))
          (che-checkpoint--registry (make-hash-table :test 'equal))
          (che-files-allowed-directories (list temp-dir))
          (default-directory temp-dir)
          (session (che-checkpoint-test--session temp-dir))
          (inside (expand-file-name "owned.txt" temp-dir))
          (outside (expand-file-name "outside.txt" che-state-dir))
          (outside-call `(:name "files_write"
                          :arguments (("path" . ,outside))))
          (inside-call `(:name "files_write"
                         :arguments (("path" . ,inside)))))
     (che-checkpoint-create session :turn-id 1)
     (should (che-checkpoint-before-tool session 1 outside-call))
     (let* ((checkpoint (che-checkpoint-for-turn session 1))
            (limits (che-checkpoint-limitations checkpoint)))
       (should (member "unowned-write"
                       (mapcar (lambda (entry) (alist-get 'kind entry))
                               limits)))
       (should-not (che-checkpoint-files checkpoint)))
     ;; An unowned target cannot be observed, and says so instead of failing.
     (should (eq (che-checkpoint-tool-change-status session 1 outside-call)
                 'untracked))
     (should (che-checkpoint-complete-tool session 1 outside-call))
     ;; A target inside the root is still owned and compared as before.
     (che-checkpoint-before-tool session 1 inside-call)
     (with-temp-file inside (insert "first"))
     (should (eq (che-checkpoint-tool-change-status session 1 inside-call)
                 'changed))
     (che-checkpoint-complete-tool session 1 inside-call)
     (should (che-checkpoint--find-file (che-checkpoint-for-turn session 1)
                                         "owned.txt")))))

(provide 'test-che-checkpoint)

(ert-deftest che-checkpoint-approval-uses-explicit-live-session-without-reload ()
  "Actual approval publication preserves boundaries without journal reads."
  (che-test-with-temp-dir
   (let* ((che-checkpoint-directory
           (expand-file-name "checkpoints/" che-state-dir))
          (che-checkpoint--registry (make-hash-table :test 'equal))
          (che-event-observer-functions (list #'che-checkpoint-observe-event))
          (session (che-session-create "Live approval" 'test-model))
          (checkpoint (che-checkpoint-create-record
                       :id "live-checkpoint" :session-id (che-session-id session)
                       :turn-id 1 :reason 'user-turn :status 'active
                       :workspace-kind 'checkout :created-at 1)))
     (che-checkpoint-save checkpoint)
     (che-session-metadata-set session 'latest-checkpoint-id
                                (che-checkpoint-id checkpoint))
     (cl-letf (((symbol-function 'che-session-get)
                (lambda (&rest _) (error "Unexpected full journal reload"))))
       (che-approval--emit-lifecycle-request
        'process_run nil 'dangerous session '(:id "call-live") nil))
     (let ((restored (che-checkpoint-get "live-checkpoint")))
       (should (= 1 (length (che-checkpoint-boundaries restored))))
       (should (equal "waiting-approval"
                      (alist-get 'type (car (che-checkpoint-boundaries restored)))))
       (should (equal "call-live"
                      (alist-get 'taskId (car (che-checkpoint-boundaries restored)))))))))
