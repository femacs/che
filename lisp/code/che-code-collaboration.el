;;; che-code-collaboration.el --- Isolated coding-agent collaboration -*- lexical-binding: t; -*-

;; Copyright (C) 2026 che contributors
;; License: 1PL (One Public License) - https://license.pub/1pl/

;;; Commentary:

;; Coding children declare path ownership and run in session-owned worktrees.
;; Their parent receives only bounded outcomes.  A merge gate validates base
;; revision, ownership, parent drift and patch applicability before changing the
;; source checkout, then reruns project verification.

;;; Code:

(require 'cl-lib)
(require 'seq)
(require 'subr-x)
(require 'che-event)
(require 'che-session)
(require 'che-task)
(require 'che-workspace)

(defgroup che-code-collaboration nil
  "Isolated coding-agent collaboration."
  :group 'chat)

(defcustom che-code-collaboration-summary-limit 4000
  "Maximum child summary characters retained by the parent."
  :type 'integer
  :group 'che-code-collaboration)

(define-error 'che-code-collaboration-invalid "Invalid coding child contract")

(cl-defstruct (che-code-child
               (:constructor che-code-child-create))
  id task-id goal allowed-paths resources provider model profile budget evidence
  base-revision parent-session child-session workspace status summary
  changed-files verification-id checkpoint-ids error)

(cl-defstruct (che-code-merge-result
               (:constructor che-code-merge-result-create))
  child-id status changed-files verification-id reason)

(defvar che-code-collaboration--children (make-hash-table :test 'equal)
  "Coding children keyed by stable id.")

(defvar che-code-collaboration-start-agent-function
  #'che-subagent-start-agent
  "Function used to start coding children.")

(defvar che-code-collaboration-verification-function
  #'che-code-collaboration--verify
  "Function called with project root, changed files and session id after merge.")

(defun che-code-collaboration--new-id ()
  "Return a stable coding child identifier."
  (che-session-new-message-id "coding-child"))

(defun che-code-collaboration--bounded (value)
  "Return VALUE as bounded parent-visible text."
  (let ((text (if (stringp value) value (prin1-to-string value))))
    (truncate-string-to-width
     text che-code-collaboration-summary-limit nil nil t)))

(defun che-code-collaboration--git (root &rest args)
  "Run Git ARGS in ROOT and return stdout."
  (let ((default-directory (file-name-as-directory (expand-file-name root))))
    (with-temp-buffer
      (let ((exit (apply #'process-file "git" nil t nil args)))
        (unless (zerop exit)
          (error "git %s failed: %s"
                 (string-join args " ") (string-trim (buffer-string))))
        (buffer-string)))))

(defun che-code-collaboration--root (directory)
  "Return canonical Git root containing DIRECTORY."
  (file-name-as-directory
   (file-truename
    (string-trim
     (che-code-collaboration--git
      directory "rev-parse" "--show-toplevel")))))

(defun che-code-collaboration--relative-path (root value)
  "Validate VALUE beneath ROOT and return a normalized relative path."
  (unless (and (stringp value) (not (string-blank-p value)))
    (signal 'che-code-collaboration-invalid (list "empty allowed path")))
  (let ((absolute (expand-file-name value root)))
    (unless (file-in-directory-p absolute root)
      (signal 'che-code-collaboration-invalid
              (list (format "path escapes project: %s" value))))
    (directory-file-name (file-relative-name absolute root))))

(defun che-code-collaboration--path-owned-p (path allowed)
  "Return non-nil when PATH belongs to one of ALLOWED scopes."
  (seq-some
   (lambda (scope)
     (or (equal path scope)
         (string-prefix-p (file-name-as-directory scope) path)))
   allowed))

(defun che-code-collaboration--resources (root allowed resources)
  "Return normalized RESOURCES plus write locks for ALLOWED paths in ROOT."
  (append
   (mapcar (lambda (path)
             (list :key (concat "path:" (expand-file-name path root))
                   :mode 'write))
           allowed)
   (copy-tree resources)))

(cl-defun che-code-collaboration-declare
    (parent-session goal allowed-paths
                    &key resources provider model (profile 'code) (budget 12)
                    evidence base-revision)
  "Declare one coding child with explicit ownership and completion evidence."
  (unless (che-session-p parent-session)
    (signal 'che-code-collaboration-invalid (list "missing parent session")))
  (unless (and (stringp goal) (not (string-blank-p goal)))
    (signal 'che-code-collaboration-invalid (list "missing child goal")))
  (unless (and (listp allowed-paths) allowed-paths)
    (signal 'che-code-collaboration-invalid
            (list "allowed paths must be non-empty")))
  (unless (and (integerp budget) (> budget 0))
    (signal 'che-code-collaboration-invalid (list "invalid child budget")))
  (let* ((provider (or provider (che-session-model-id parent-session)))
         (model (or model
                    (and (eq provider (che-session-model-id parent-session))
                         (che-session-model-name parent-session))
                    (plist-get (che-llm-get-provider-config provider) :model)))
         (_identity
          (unless (and (symbolp provider)
                       (stringp model)
                       (not (string-blank-p model)))
            (signal 'che-code-collaboration-invalid
                    (list "child requires provider and concrete model"))))
         (root (che-code-collaboration--root
                (che-session-working-directory parent-session)))
         (allowed (delete-dups
                   (mapcar (lambda (path)
                             (che-code-collaboration--relative-path root path))
                           allowed-paths)))
         (id (che-code-collaboration--new-id))
         (base (or base-revision
                   (string-trim
                    (che-code-collaboration--git root "rev-parse" "HEAD"))))
         (child
          (che-code-child-create
           :id id :task-id id :goal goal :allowed-paths allowed
           :resources (che-code-collaboration--resources
                       root allowed resources)
           :provider provider :model model :profile profile
           :budget budget :evidence evidence
           :base-revision base :parent-session parent-session
           :status 'declared)))
    (puthash id child che-code-collaboration--children)
    child))

(defun che-code-collaboration-child-data (child)
  "Return the bounded parent-visible contract for CHILD."
  `((id . ,(che-code-child-id child))
    (status . ,(symbol-name (che-code-child-status child)))
    (provider . ,(and (che-code-child-provider child)
                      (symbol-name (che-code-child-provider child))))
    (model . ,(che-code-child-model child))
    (summary . ,(and (che-code-child-summary child)
                     (che-code-collaboration--bounded
                      (che-code-child-summary child))))
    (changedFiles . ,(copy-sequence (che-code-child-changed-files child)))
    (verificationId . ,(che-code-child-verification-id child))
    (checkpointIds . ,(copy-sequence
                       (che-code-child-checkpoint-ids child)))
    (error . ,(che-code-child-error child))))

(defun che-code-collaboration--prompt (child)
  "Build the bounded child prompt for CHILD."
  (format
   (concat
    "GOAL\n%s\n\nALLOWED WRITE PATHS\n%s\n\nCOMPLETION EVIDENCE\n%s\n\n"
    "Work only inside the assigned worktree. Do not modify paths outside the "
    "allowed list. Return a concise summary and verification facts; do not "
    "return the full transcript.")
   (che-code-child-goal child)
   (string-join (che-code-child-allowed-paths child) "\n")
   (che-code-collaboration--bounded
    (or (che-code-child-evidence child) "No additional evidence declared."))))

(defun che-code-collaboration--split-nul (value)
  "Split NUL-delimited VALUE into non-empty strings."
  (split-string value "\0" t))

(defun che-code-collaboration-changed-files (child)
  "Return canonical changed paths from CHILD's owned worktree."
  (let* ((workspace (che-code-child-workspace child))
         (root (and workspace (che-workspace-path workspace)))
         (base (che-code-child-base-revision child)))
    (unless (and workspace root (file-directory-p root))
      (signal 'che-code-collaboration-invalid
              (list "child has no active worktree")))
    (sort
     (delete-dups
      (append
       (che-code-collaboration--split-nul
        (che-code-collaboration--git
         root "diff" "--name-only" "-z" base "--"))
       (che-code-collaboration--split-nul
        (che-code-collaboration--git
         root "ls-files" "--others" "--exclude-standard" "-z"))))
     #'string<)))

(defun che-code-collaboration--finish-child
    (child complete summary)
  "Validate and finish CHILD, invoking task COMPLETE with bounded SUMMARY."
  (condition-case err
      (let ((changed (che-code-collaboration-changed-files child)))
        (unless (cl-every
                 (lambda (path)
                   (che-code-collaboration--path-owned-p
                    path (che-code-child-allowed-paths child)))
                 changed)
          (signal 'che-code-collaboration-invalid
                  (list "child changed a path it does not own" changed)))
        (setf (che-code-child-status child) 'completed
              (che-code-child-summary child)
              (che-code-collaboration--bounded summary)
              (che-code-child-changed-files child) changed)
        (funcall complete (che-code-collaboration-child-data child)))
    (error
     (setf (che-code-child-status child) 'blocked
           (che-code-child-error child) (error-message-string err))
     (signal (car err) (cdr err)))))

(defun che-code-collaboration-start (child)
  "Queue declared CHILD for conflict-aware isolated execution."
  (unless (eq (che-code-child-status child) 'declared)
    (signal 'che-code-collaboration-invalid
            (list "child is not declared" (che-code-child-status child))))
  (let* ((parent (che-code-child-parent-session child))
         (root (che-code-collaboration--root
                (che-session-working-directory parent)))
         (task
          (che-task-create
           :id (che-code-child-task-id child) :kind 'coding-child
           :title (che-code-child-goal child) :status 'queued
           :session-id (che-session-id parent) :source 'code-collaboration
           :resources (che-code-child-resources child)
           :payload
           `((goal . ,(che-code-collaboration--bounded
                       (che-code-child-goal child)))
             (allowedPaths . ,(che-code-child-allowed-paths child))
             (baseRevision . ,(che-code-child-base-revision child))
             (profile . ,(symbol-name (che-code-child-profile child)))
             (budget . ,(che-code-child-budget child))))))
    (che-task-submit
     task
     (lambda (_task complete fail _attention)
       (setf (che-code-child-status child) 'running)
       (condition-case err
           (let ((handle
                  (funcall
                   che-code-collaboration-start-agent-function
                   (format "Coding child %s" (che-code-child-id child))
                   (che-code-collaboration--prompt child) parent
                   (lambda (response)
                     (condition-case callback-error
                         (che-code-collaboration--finish-child
                          child complete
                          (or (alist-get 'summary response) response))
                       (error
                        (setf (che-code-child-status child) 'blocked
                              (che-code-child-error child)
                              (error-message-string callback-error))
                        (funcall fail (che-code-child-error child)))))
                   (lambda (message)
                     (setf (che-code-child-status child) 'failed
                           (che-code-child-error child) message)
                     (funcall fail message))
                   (che-code-child-budget child)
                   (list :profile (che-code-child-profile child)
                         :provider (che-code-child-provider child)
                         :model (che-code-child-model child)
                         :project-root root
                         :base-revision (che-code-child-base-revision child)))))
             (setf (che-code-child-child-session child)
                   (plist-get handle :child-session)
                   (che-code-child-workspace child)
                   (plist-get handle :workspace))
             :async)
         (error
          (let ((message (error-message-string err)))
            (setf (che-code-child-status child) 'failed
                  (che-code-child-error child) message)
            (funcall fail message)))))
     (lambda (_task reason)
       (setf (che-code-child-status child) 'canceled
             (che-code-child-error child) reason)))
    child))

(defun che-code-collaboration--parent-changed-files (root base)
  "Return parent paths changed from BASE in ROOT."
  (sort
   (delete-dups
    (append
     (che-code-collaboration--split-nul
      (che-code-collaboration--git
       root "diff" "--name-only" "-z" base "--"))
     (che-code-collaboration--split-nul
      (che-code-collaboration--git
       root "ls-files" "--others" "--exclude-standard" "-z"))))
   #'string<))

(defun che-code-collaboration--intersects-p (left right)
  "Return non-nil when path lists LEFT and RIGHT intersect."
  (seq-some (lambda (path) (member path right)) left))

(defun che-code-collaboration--patch (child)
  "Return a binary patch for CHILD including untracked files."
  (let* ((root (che-workspace-path (che-code-child-workspace child)))
         (untracked
          (che-code-collaboration--split-nul
           (che-code-collaboration--git
            root "ls-files" "--others" "--exclude-standard" "-z"))))
    (when untracked
      (apply #'che-code-collaboration--git root
             "add" "--intent-to-add" "--" untracked))
    (che-code-collaboration--git
     root "diff" "--binary" (che-code-child-base-revision child) "--")))

(defun che-code-collaboration--apply-patch (root patch check-only)
  "Apply PATCH in ROOT, or only validate it when CHECK-ONLY is non-nil."
  (let ((default-directory (file-name-as-directory root)))
    (with-temp-buffer
      (insert patch)
      (let ((output (generate-new-buffer " *che-git-apply*")))
        (unwind-protect
            (let ((exit
                   (apply #'call-process-region
                          (point-min) (point-max) "git" nil output nil
                          (append (list "apply")
                                  (when check-only (list "--check"))
                                  (list "--binary" "--whitespace=nowarn" "-")))))
              (unless (zerop exit)
                (with-current-buffer output
                  (error "git apply%s failed: %s"
                         (if check-only " --check" "")
                         (string-trim (buffer-string))))))
          (kill-buffer output))))))

(defun che-code-collaboration--verify (root changed session-id)
  "Plan and run required verification for CHANGED paths in ROOT."
  (require 'che-code-verify)
  (let* ((profile (che-code-verify-plan
                   root changed (list :session-id session-id)))
         (result (che-code-verify-run-sync
                  profile (list :session-id session-id
                                :changed-files changed))))
    (list :id (che-code-verify-result-id result)
          :status (che-code-verify-result-status result)
          :data (che-code-verify-result-data result))))

(defun che-code-collaboration--emit-merge (type child status &optional reason)
  "Emit bounded merge TYPE for CHILD with STATUS and optional REASON."
  (let ((session (che-code-child-parent-session child)))
    (che-event-emit
     type :session-id (and session (che-session-id session))
     :task-id (che-code-child-task-id child) :source 'code-collaboration
     :subject child
     :payload
     `((child_id . ,(che-code-child-id child))
       (status . ,(symbol-name status))
       (changed_count . ,(length (che-code-child-changed-files child)))
       ,@(when reason
           `((reason . ,(che-code-collaboration--bounded reason))))))))

(defun che-code-collaboration--conflict (child changed reason)
  "Return and record a conflicted merge result for CHILD."
  (setf (che-code-child-status child) 'conflicted
        (che-code-child-error child) reason)
  (che-code-collaboration--emit-merge
   'workspace-merge-conflicted child 'conflicted reason)
  (che-code-merge-result-create
   :child-id (che-code-child-id child) :status 'conflicted
   :changed-files changed :reason reason))

(defun che-code-collaboration-merge (child &optional source-root)
  "Validate, merge and verify completed CHILD into SOURCE-ROOT.

Conflicts are returned as typed results before source bytes are changed."
  (let* ((session (che-code-child-parent-session child))
         (root (che-code-collaboration--root
                (or source-root (che-session-working-directory session))))
         (base (che-code-child-base-revision child))
         (expected (che-code-child-changed-files child))
         (workspace (che-code-child-workspace child))
         (workspace-available
          (and workspace
               (memq (che-workspace-status workspace) '(owned-active dirty))
               (file-directory-p (che-workspace-path workspace))))
         (changed (and workspace-available
                       (che-code-collaboration-changed-files child))))
    (che-code-collaboration--emit-merge
     'workspace-merge-started child 'running)
    (cond
     ((not (eq (che-code-child-status child) 'completed))
      (che-code-collaboration--conflict
       child changed "child is not completed"))
     ((not (equal
            base
            (string-trim
             (che-code-collaboration--git root "rev-parse" "HEAD"))))
      (che-code-collaboration--conflict
       child changed "source HEAD no longer matches child base revision"))
     ((not (and workspace-available
                (che-workspace--registered-p workspace)))
      (che-code-collaboration--conflict
       child changed "child worktree ownership is unavailable"))
     ((and expected (not (equal expected changed)))
      (che-code-collaboration--conflict
       child changed "child worktree changed after completion evidence"))
     ((not (cl-every
            (lambda (path)
              (che-code-collaboration--path-owned-p
               path (che-code-child-allowed-paths child)))
            changed))
      (che-code-collaboration--conflict
       child changed "child changed a path outside its ownership"))
     ((che-code-collaboration--intersects-p
       changed (che-code-collaboration--parent-changed-files root base))
      (che-code-collaboration--conflict
       child changed "source checkout changed one of the child paths"))
     (t
      (condition-case err
          (let ((patch (che-code-collaboration--patch child)))
            (che-code-collaboration--apply-patch root patch t)
            (che-code-collaboration--apply-patch root patch nil)
            (let* ((verification
                    (funcall che-code-collaboration-verification-function
                             root changed (che-session-id session)))
                   (verification-id (plist-get verification :id))
                   (status (plist-get verification :status)))
              (setf (che-code-child-verification-id child) verification-id)
              (if (memq status '(passed not-run))
                  (progn
                    (setf (che-code-child-status child) 'merged)
                    (che-workspace-release
                     (che-code-child-child-session child) t)
                    (che-code-collaboration--emit-merge
                     'workspace-merge-completed child 'merged)
                    (che-code-merge-result-create
                     :child-id (che-code-child-id child) :status 'merged
                     :changed-files changed :verification-id verification-id))
                (setf (che-code-child-status child) 'blocked
                      (che-code-child-error child)
                      "post-merge verification did not pass")
                (che-code-merge-result-create
                 :child-id (che-code-child-id child) :status 'blocked
                 :changed-files changed :verification-id verification-id
                 :reason (che-code-child-error child)))))
        (error
         (che-code-collaboration--conflict
          child changed (error-message-string err))))))))

(defun che-code-collaboration-get (id)
  "Return coding child ID."
  (gethash id che-code-collaboration--children))

(provide 'che-code-collaboration)
;;; che-code-collaboration.el ends here
