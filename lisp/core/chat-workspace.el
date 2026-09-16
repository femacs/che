;;; chat-workspace.el --- Session-owned worktree lifecycle -*- lexical-binding: t -*-

;; Copyright (C) 2026 chat.el contributors
;; License: 1PL (One Public License) - https://license.pub/1pl/

;;; Commentary:

;; Optional worktree sessions protect the source checkout without pretending
;; to provide operating-system isolation.  Ownership and cleanup conditions
;; are durable and verified before Git is asked to remove anything.

;;; Code:

(require 'cl-lib)
(require 'json)
(require 'seq)
(require 'subr-x)
(require 'chat-durable-state)
(require 'chat-event)
(require 'chat-session)

(declare-function chat-code-session-set-project-root
                  "chat-code" (session value))

(defgroup chat-workspace nil
  "Session workspace ownership and worktree lifecycle."
  :group 'chat)

(defcustom chat-workspace-directory
  (expand-file-name "workspaces/" (expand-file-name "~/.chat/"))
  "Directory containing durable workspace ownership records."
  :type 'directory
  :group 'chat-workspace)

(defcustom chat-worktree-directory
  (expand-file-name "worktrees/" (expand-file-name "~/.chat/"))
  "Root under which runtime-owned Git worktrees are created."
  :type 'directory
  :group 'chat-workspace)

(defcustom chat-workspace-auto-save t
  "When non-nil, persist workspace records after every transition."
  :type 'boolean
  :group 'chat-workspace)

(define-error 'chat-workspace-invalid "Invalid workspace ownership record")
(define-error 'chat-workspace-dirty "Owned worktree contains changes")
(define-error 'chat-workspace-ownership-mismatch
  "Worktree ownership could not be verified")
(define-error 'chat-workspace-stale-observation
  "Workspace state changed after it was inspected")
(define-error 'chat-workspace-return-invalid
  "Session cannot return safely from its owned workspace")

(cl-defstruct
    (chat-workspace
     (:constructor chat-workspace-create-record
                   (&key id session-id (kind 'worktree) source-root path
                         base-revision (status 'owned-active) created-at
                         reconciled-at released-at dirty metadata)))
  "One durable session workspace ownership record."
  id session-id kind source-root path base-revision status
  created-at reconciled-at released-at dirty metadata)

(cl-defstruct
    (chat-workspace-observation
     (:constructor chat-workspace-observation-create
                   (&key revision workspace-id session-id state kind
                         source-root path base-revision path-exists registered
                         dirty reason sampled-at)))
  "One immutable sample of registry, filesystem and Git workspace state."
  revision workspace-id session-id state kind source-root path base-revision
  path-exists registered dirty reason sampled-at)

(defvar chat-workspace--registry (make-hash-table :test 'equal)
  "Workspace records keyed by owner session ID.")

(defvar chat-workspace--id-sequence 0
  "Process-local suffix for workspace IDs.")

(defun chat-workspace--timestamp-ms ()
  "Return the current Unix time in milliseconds."
  (round (* 1000 (float-time))))

(defun chat-workspace-new-id ()
  "Return a fresh workspace ownership ID."
  (format "workspace-%d-%d"
          (chat-workspace--timestamp-ms)
          (cl-incf chat-workspace--id-sequence)))

(defun chat-workspace--symbol (value &optional fallback)
  "Return VALUE as a symbol, or FALLBACK."
  (cond ((symbolp value) value)
        ((and (stringp value) (not (string-empty-p value))) (intern value))
        (t fallback)))

(defun chat-workspace--canonical-directory (path)
  "Return a stable absolute directory name for PATH."
  (when (and (stringp path) (not (string-empty-p path)))
    (let* ((expanded (directory-file-name (expand-file-name path)))
           (ancestor expanded))
      (while (and (not (file-exists-p ancestor))
                  (not (equal ancestor "/")))
        (setq ancestor
              (directory-file-name (file-name-directory ancestor))))
      (file-name-as-directory
       (expand-file-name (file-relative-name expanded ancestor)
                         (file-truename ancestor))))))

(defun chat-workspace--digest (value)
  "Return a deterministic digest for VALUE."
  (secure-hash 'sha256 (encode-coding-string (prin1-to-string value) 'utf-8)))

(defun chat-workspace--git (root &rest args)
  "Run Git ARGS at ROOT and return output, signaling on failure."
  (with-temp-buffer
    (let ((status (apply #'process-file "git" nil t nil
                         "-C" root args))
          output)
      (setq output (string-trim-right (buffer-string)))
      (unless (zerop status)
        (error "Git failed (%d): %s" status output))
      output)))

(defun chat-workspace--git-root (path)
  "Return canonical Git root containing PATH."
  (let ((root (chat-workspace--git
               (expand-file-name path) "rev-parse" "--show-toplevel")))
    (file-name-as-directory (file-truename root))))

(defun chat-workspace-resolve-source (source-root &optional revision)
  "Resolve SOURCE-ROOT and REVISION to one exact workspace source plan."
  (let* ((root (chat-workspace--git-root source-root))
         (base (chat-workspace--git
                root "rev-parse" "--verify" (or revision "HEAD"))))
    (list :source-root root :base-revision base)))

(defun chat-workspace--default-path (source-root session-id)
  "Return owned worktree path for SOURCE-ROOT and SESSION-ID."
  (let ((repo-key (substring (secure-hash 'sha256 source-root) 0 16)))
    (file-name-as-directory
     (expand-file-name
      session-id
      (expand-file-name repo-key chat-worktree-directory)))))

(defun chat-workspace--state-file ()
  "Return durable workspace state file."
  (expand-file-name "records.json" chat-workspace-directory))

(defun chat-workspace--to-json (workspace)
  "Return JSON-friendly data for WORKSPACE."
  `((id . ,(chat-workspace-id workspace))
    (sessionId . ,(chat-workspace-session-id workspace))
    (kind . ,(symbol-name (chat-workspace-kind workspace)))
    (sourceRoot . ,(chat-workspace-source-root workspace))
    (path . ,(chat-workspace-path workspace))
    (baseRevision . ,(chat-workspace-base-revision workspace))
    (status . ,(symbol-name (chat-workspace-status workspace)))
    (createdAt . ,(chat-workspace-created-at workspace))
    (reconciledAt . ,(chat-workspace-reconciled-at workspace))
    (releasedAt . ,(chat-workspace-released-at workspace))
    (dirty . ,(and (chat-workspace-dirty workspace) t))
    (metadata . ,(chat-workspace-metadata workspace))))

(defconst chat-workspace--record-keys
  '(id sessionId kind sourceRoot path baseRevision status createdAt reconciledAt
    releasedAt dirty metadata)
  "Exact fields in one durable workspace record.")

(defun chat-workspace--assert-json-keys (data expected label)
  "Require DATA to contain exactly EXPECTED keys for LABEL."
  (unless (and (listp data) (seq-every-p #'consp data))
    (signal 'chat-workspace-invalid (list (format "invalid %s" label))))
  (let ((actual (mapcar #'car data)))
    (unless (and (= (length actual) (length (delete-dups (copy-sequence actual))))
                 (equal (sort actual
                              (lambda (left right)
                                (string-lessp (format "%s" left)
                                              (format "%s" right))))
                        (sort (copy-sequence expected)
                              (lambda (left right)
                                (string-lessp (format "%s" left)
                                              (format "%s" right))))))
      (signal 'chat-workspace-invalid
              (list (format "invalid %s fields" label)))))
  data)

(defun chat-workspace--from-json (data)
  "Return a workspace record decoded from DATA."
  (chat-workspace--assert-json-keys
   data chat-workspace--record-keys "workspace record")
  (chat-workspace-create-record
     :id (alist-get 'id data)
     :session-id (alist-get 'sessionId data)
     :kind (chat-workspace--symbol (alist-get 'kind data) 'worktree)
     :source-root (alist-get 'sourceRoot data)
     :path (alist-get 'path data)
     :base-revision (alist-get 'baseRevision data)
     :status (chat-workspace--symbol (alist-get 'status data) 'needs-attention)
     :created-at (alist-get 'createdAt data)
     :reconciled-at (alist-get 'reconciledAt data)
     :released-at (alist-get 'releasedAt data)
     :dirty (eq (alist-get 'dirty data) t)
     :metadata (alist-get 'metadata data)))

(defun chat-workspace-save ()
  "Atomically persist all workspace records."
  (make-directory chat-workspace-directory t)
  (let* ((target (chat-workspace--state-file))
         (temp (make-temp-file
                (expand-file-name ".workspaces-" chat-workspace-directory)))
         records)
    (unwind-protect
        (progn
          (maphash (lambda (_session-id workspace)
                     (push workspace records))
                   chat-workspace--registry)
          (setq records
                (sort records
                      (lambda (left right)
                        (string< (chat-workspace-session-id left)
                                 (chat-workspace-session-id right)))))
          (with-temp-file temp
            (insert
             (json-encode
              `((records . ,(mapcar #'chat-workspace--to-json records))))))
          (set-file-modes temp #o600)
          (rename-file temp target t))
      (when (file-exists-p temp)
        (delete-file temp))))
  t)

(defun chat-workspace--maybe-save ()
  "Persist workspace records when automatic saving is enabled."
  (when chat-workspace-auto-save
    (chat-workspace-save)))

(defun chat-workspace-load ()
  "Load durable workspace records without creating or removing worktrees."
  (clrhash chat-workspace--registry)
  (let ((file (chat-workspace--state-file)))
    (when (file-exists-p file)
      (condition-case err
          (let* ((json-array-type 'list)
                 (data (with-temp-buffer
                         (insert-file-contents file)
                         (json-read-from-string (buffer-string)))))
            (chat-workspace--assert-json-keys
             data '(records) "workspace registry")
            (dolist (entry (alist-get 'records data))
              (let ((workspace (chat-workspace--from-json entry)))
                (puthash (chat-workspace-session-id workspace)
                         workspace chat-workspace--registry))))
        (error
         ;; Rebuildable: a workspace that cannot be read is one the session
         ;; will register again, and the file is kept for inspection.
         (clrhash chat-workspace--registry)
         (chat-durable-state-quarantine file "workspace registry"
                                        (error-message-string err))))))
  (hash-table-count chat-workspace--registry))

(defun chat-workspace-get (session-or-id)
  "Return workspace owned by SESSION-OR-ID, or nil."
  (gethash (if (chat-session-p session-or-id)
               (chat-session-id session-or-id)
             session-or-id)
           chat-workspace--registry))

(defun chat-workspace-list ()
  "Return workspace records ordered by creation time."
  (let (records)
    (maphash (lambda (_id workspace) (push workspace records))
             chat-workspace--registry)
    (sort records
          (lambda (left right)
            (< (or (chat-workspace-created-at left) 0)
               (or (chat-workspace-created-at right) 0))))))

(defun chat-workspace-find-by-id (workspace-id)
  "Return the durable record bearing WORKSPACE-ID, or nil."
  (seq-find (lambda (workspace)
              (equal (chat-workspace-id workspace) workspace-id))
            (chat-workspace-list)))

(defun chat-workspace-observation-to-alist (observation)
  "Return a JSON-friendly representation of OBSERVATION."
  `((revision . ,(chat-workspace-observation-revision observation))
    (workspaceId . ,(chat-workspace-observation-workspace-id observation))
    (sessionId . ,(chat-workspace-observation-session-id observation))
    (state . ,(symbol-name (chat-workspace-observation-state observation)))
    (kind . ,(and (chat-workspace-observation-kind observation)
                  (symbol-name (chat-workspace-observation-kind observation))))
    (sourceRoot . ,(chat-workspace-observation-source-root observation))
    (path . ,(chat-workspace-observation-path observation))
    (baseRevision . ,(chat-workspace-observation-base-revision observation))
    (pathExists . ,(and (chat-workspace-observation-path-exists observation) t))
    (registered . ,(and (chat-workspace-observation-registered observation) t))
    (dirty . ,(and (chat-workspace-observation-dirty observation) t))
    (reason . ,(chat-workspace-observation-reason observation))
    (sampledAt . ,(chat-workspace-observation-sampled-at observation))))

(defun chat-workspace--event (workspace type &optional reason observation)
  "Publish TYPE for WORKSPACE with optional REASON and OBSERVATION."
  (chat-event-emit
   type
   :session-id (chat-workspace-session-id workspace)
   :source 'workspace
   :payload
   (delq nil
         (list (cons 'workspace_id (chat-workspace-id workspace))
               (cons 'kind (symbol-name (chat-workspace-kind workspace)))
               (cons 'status (symbol-name (chat-workspace-status workspace)))
               (cons 'dirty (and (chat-workspace-dirty workspace) t))
               (and observation
                    (cons 'observation_revision
                          (chat-workspace-observation-revision observation)))
               (and observation
                    (cons 'observed_state
                          (symbol-name
                           (chat-workspace-observation-state observation))))
               (and observation
                    (cons 'path_exists
                          (and (chat-workspace-observation-path-exists
                                observation)
                               t)))
               (and observation
                    (cons 'registered
                          (and (chat-workspace-observation-registered observation)
                               t)))
               (and reason
                    (cons 'reason
                          (truncate-string-to-width
                           (format "%s" reason) 512 nil nil t)))))))

(defun chat-workspace--metadata (workspace)
  "Return session metadata representation for WORKSPACE."
  `((id . ,(chat-workspace-id workspace))
    (kind . ,(symbol-name (chat-workspace-kind workspace)))
    (sourceRoot . ,(chat-workspace-source-root workspace))
    (path . ,(chat-workspace-path workspace))
    (baseRevision . ,(chat-workspace-base-revision workspace))
    (status . ,(symbol-name (chat-workspace-status workspace)))))

(defun chat-workspace--record-session-state (session workspace)
  "Persist WORKSPACE lifecycle state on SESSION without selecting its path."
  (chat-session-metadata-set session 'workspace
                             (chat-workspace--metadata workspace))
  (chat-session-save session)
  session)

(defun chat-workspace--update-session (session workspace directory)
  "Update SESSION for WORKSPACE and active DIRECTORY."
  (chat-session-metadata-set session 'workspace
                             (chat-workspace--metadata workspace))
  (chat-session-metadata-set session 'working-directory
                             (file-name-as-directory directory))
  (if (fboundp 'chat-code-session-set-project-root)
      (chat-code-session-set-project-root
       session (file-name-as-directory directory))
    (chat-session-metadata-set session 'project-root
                               (file-name-as-directory directory)))
  (chat-session-save session)
  session)

(defun chat-workspace--directory-inside-p (directory root)
  "Return non-nil when DIRECTORY is ROOT or lies below it."
  (when (and (stringp directory) (stringp root))
    (let ((directory (chat-workspace--canonical-directory directory))
          (root (chat-workspace--canonical-directory root)))
      (and directory root
           (or (equal directory root)
               (string-prefix-p root directory))))))

(defun chat-workspace--target-root-inside-p (session workspace-path)
  "Return the first registered target root below WORKSPACE-PATH in SESSION."
  (seq-some
   (lambda (record)
     (let ((root (or (alist-get 'root record)
                     (cdr (assoc "root" record)))))
       (and (chat-workspace--directory-inside-p root workspace-path)
            root)))
   (append (chat-session-metadata-get session 'workTargets) nil)))

(defun chat-workspace--return-plan (session workspace)
  "Return a safe session return plan for WORKSPACE owned by SESSION."
  (let* ((workspace-path (chat-workspace-path workspace))
         (source-root (chat-workspace-source-root workspace))
         (session-root (chat-session-metadata-get session 'root-directory)))
    (when-let* ((target-root
                (chat-workspace--target-root-inside-p
                 session workspace-path)))
      (signal 'chat-workspace-return-invalid
              (list "registered work target is inside the workspace"
                    target-root)))
    (cond
     ((and (file-directory-p source-root)
           (not (chat-workspace--directory-inside-p
                 source-root workspace-path)))
      (list :directory (file-name-as-directory (file-truename source-root))))
     ((and (file-directory-p session-root)
           (not (chat-workspace--directory-inside-p
                 session-root workspace-path)))
      (list :directory (file-name-as-directory (file-truename session-root))
            :needs-attention t
            :reason "workspace source root is unavailable or unsafe"))
     (t
      (signal 'chat-workspace-return-invalid
              (list "workspace source and stable session root are unavailable"
                    source-root session-root))))))

(defun chat-workspace--update-live-buffer-directory
    (session workspace-path return-directory)
  "Move SESSION's live buffer directory out of WORKSPACE-PATH."
  (dolist (buffer (buffer-list))
    (when (buffer-live-p buffer)
      (with-current-buffer buffer
        (when (and (boundp 'chat--current-session)
                   (chat-session-p chat--current-session)
                   (equal (chat-session-id chat--current-session)
                          (chat-session-id session))
                   (chat-workspace--directory-inside-p
                    default-directory workspace-path))
          (setq-local default-directory return-directory))))))

(defun chat-workspace--persist-session-workspace (session workspace)
  "Persist WORKSPACE metadata in SESSION with in-memory rollback on failure."
  (let ((previous (copy-tree (chat-session-metadata session))))
    (condition-case err
        (progn
          (chat-session-metadata-set session 'workspace
                                     (chat-workspace--metadata workspace))
          (chat-session-save session))
      (error
       (setf (chat-session-metadata session) previous)
       (signal (car err) (cdr err)))))
  session)

(defun chat-workspace--return-session (session workspace plan)
  "Persist SESSION's references away from WORKSPACE according to PLAN."
  (let* ((workspace-path (chat-workspace-path workspace))
         (return-directory (plist-get plan :directory))
         (previous (copy-tree (chat-session-metadata session)))
         (changed nil))
    (condition-case err
        (progn
          (chat-session-metadata-set session 'workspace
                                     (chat-workspace--metadata workspace))
          (dolist (key '(root-directory working-directory project-root))
            (when (chat-workspace--directory-inside-p
                   (chat-session-metadata-get session key) workspace-path)
              (chat-session-metadata-set session key return-directory)
              (setq changed t)))
          (chat-session-save session))
      (error
       (setf (chat-session-metadata session) previous)
       (signal (car err) (cdr err))))
    (chat-workspace--update-live-buffer-directory
     session workspace-path return-directory)
    (chat-workspace--event
     workspace 'workspace-session-returned
     (or (plist-get plan :reason)
         (and changed "session references returned before workspace cleanup")))
    session))

(defun chat-workspace--registered-paths (source-root)
  "Return canonical worktree paths registered under SOURCE-ROOT."
  (let ((output (chat-workspace--git
                 source-root "worktree" "list" "--porcelain"))
        paths)
    (dolist (line (split-string output "\n" t))
      (when (string-prefix-p "worktree " line)
        (let ((path (substring line (length "worktree "))))
          (push (chat-workspace--canonical-directory path) paths))))
    (nreverse paths)))

(defun chat-workspace--path-under-owned-root-p (path)
  "Return non-nil when PATH is under `chat-worktree-directory'."
  (let ((root (file-name-as-directory
               (chat-workspace--canonical-directory
                chat-worktree-directory)))
        (expanded (file-name-as-directory
                   (if (file-exists-p path)
                       (file-truename path)
                     (expand-file-name path)))))
    (string-prefix-p root expanded)))

(defun chat-workspace--registered-p (workspace)
  "Return non-nil when Git registers WORKSPACE at its owned path."
  (member (chat-workspace--canonical-directory
           (chat-workspace-path workspace))
          (chat-workspace--registered-paths
           (chat-workspace-source-root workspace))))

(defun chat-workspace--dirty-p (workspace)
  "Return non-nil when WORKSPACE worktree contains changes."
  (and (file-directory-p (chat-workspace-path workspace))
       (not (string-empty-p
             (chat-workspace--git
              (chat-workspace-path workspace)
              "status" "--porcelain=v1" "--untracked-files=all")))))

(defun chat-workspace--inspection-record (session workspace-id)
  "Resolve the record visible to SESSION for optional WORKSPACE-ID."
  (let* ((session-id (if (chat-session-p session)
                         (chat-session-id session)
                       session))
         (owned (chat-workspace-get session-id))
         (named (and workspace-id (chat-workspace-find-by-id workspace-id))))
    (cond
     ((and named (not (equal (chat-workspace-session-id named) session-id)))
      (cons named 'foreign-active))
     ((and workspace-id owned
           (not (equal (chat-workspace-id owned) workspace-id)))
      (cons owned 'foreign-active))
     (named (cons named nil))
     (owned (cons owned nil))
     (t nil))))

(defun chat-workspace-inspect (session &optional workspace-id)
  "Sample SESSION's workspace and return one immutable observation.

When WORKSPACE-ID names another session's record, return `foreign-active'
without exposing authority to mutate it.  Git registration is sampled once."
  (unless (or (chat-session-p session) (stringp session))
    (signal 'chat-workspace-invalid (list "session" session)))
  (let* ((session-id (if (chat-session-p session)
                         (chat-session-id session)
                       session))
         (resolved (chat-workspace--inspection-record session workspace-id))
         (workspace (car-safe resolved))
         (forced-state (cdr-safe resolved))
         (path (and workspace
                    (chat-workspace--canonical-directory
                     (chat-workspace-path workspace))))
         (source-root (and workspace
                           (chat-workspace--canonical-directory
                            (chat-workspace-source-root workspace))))
         (path-exists (and path (file-exists-p path)))
         (under-owned-root
          (and workspace (chat-workspace--path-under-owned-root-p path)))
         (registered-paths
          (and workspace source-root (file-directory-p source-root)
               (condition-case nil
                   (chat-workspace--registered-paths source-root)
                 (error nil))))
         (registered (and path (member path registered-paths)))
         (dirty (and workspace (file-directory-p path) registered
                     (condition-case nil
                         (chat-workspace--dirty-p workspace)
                       (error nil))))
         (record-status (and workspace (chat-workspace-status workspace)))
         state reason)
    (cond
     ((null workspace)
      (setq state 'absent))
     (forced-state
      (setq state forced-state
            reason "workspace ownership belongs to another session"))
     ((not under-owned-root)
      (setq state 'needs-attention
            reason "path is outside the runtime-owned root"))
     ((eq record-status 'needs-attention)
      (setq state 'needs-attention
            reason "workspace requires explicit recovery"))
     ((and path-exists registered (eq record-status 'releasing))
      (setq state 'releasing))
     ((and path-exists registered dirty)
      (setq state 'dirty))
     ((and path-exists registered)
      (setq state 'owned-active))
     ((and (not path-exists) registered)
      (setq state 'missing-path
            reason "Git registration remains but the owned path is missing"))
     ((and path-exists (not registered))
      (setq state 'stale-registration
            reason "owned path exists without a Git worktree registration"))
     ((eq record-status 'released)
      (setq state 'released))
     ((eq record-status 'releasing)
      (setq state 'released))
     (t
      (setq state 'missing-path
            reason "owned path and Git registration are missing")))
    (let* ((facts
            (list session-id
                  (and workspace (chat-workspace-id workspace))
                  state source-root path
                  (and workspace (chat-workspace-base-revision workspace))
                  (and path-exists t) (and registered t) (and dirty t) reason))
           (revision (chat-workspace--digest facts)))
      (chat-workspace-observation-create
       :revision revision
       :workspace-id (and workspace (chat-workspace-id workspace))
       :session-id session-id
       :state state
       :kind (and workspace (chat-workspace-kind workspace))
       :source-root source-root
       :path path
       :base-revision (and workspace (chat-workspace-base-revision workspace))
       :path-exists (and path-exists t)
       :registered (and registered t)
       :dirty (and dirty t)
       :reason reason
       :sampled-at (chat-workspace--timestamp-ms)))))

(defun chat-workspace--assert-revision (observation expected-revision)
  "Require OBSERVATION to match EXPECTED-REVISION when it is non-nil."
  (when (and expected-revision
             (not (equal expected-revision
                         (chat-workspace-observation-revision observation))))
    (signal 'chat-workspace-stale-observation
            (list expected-revision
                  (chat-workspace-observation-revision observation)))))

(defun chat-workspace--apply-observation (workspace observation)
  "Apply OBSERVATION facts to durable WORKSPACE."
  (setf (chat-workspace-status workspace)
        (chat-workspace-observation-state observation)
        (chat-workspace-dirty workspace)
        (chat-workspace-observation-dirty observation)
        (chat-workspace-reconciled-at workspace)
        (chat-workspace--timestamp-ms))
  workspace)

(cl-defun chat-workspace-enable-worktree
    (session source-root &key revision expected-revision)
  "Create and assign an owned worktree to SESSION from SOURCE-ROOT.

REVISION defaults to the source repository HEAD.  Source working-tree changes
are neither copied nor modified.  EXPECTED-REVISION, when supplied, must match
the latest `absent' or `released' observation."
  (unless (chat-session-p session)
    (signal 'chat-workspace-invalid (list "session" session)))
  (let ((before (chat-workspace-inspect session)))
    (chat-workspace--assert-revision before expected-revision)
    (unless (memq (chat-workspace-observation-state before) '(absent released))
      (error "Session workspace is %s"
             (chat-workspace-observation-state before))))
  (let* ((source (chat-workspace-resolve-source source-root revision))
         (source-root (plist-get source :source-root))
         (base (plist-get source :base-revision))
         (path (chat-workspace--default-path
                source-root (chat-session-id session)))
         (now (chat-workspace--timestamp-ms))
         (session-id (chat-session-id session))
         (previous (chat-workspace-get session))
         workspace)
    (when (file-exists-p path)
      (signal 'chat-workspace-ownership-mismatch
              (list "owned path already exists" path)))
    (make-directory (file-name-directory (directory-file-name path)) t)
    (chat-workspace--git
     source-root "worktree" "add" "--detach" path base)
    (setq workspace
          (chat-workspace-create-record
           :id (chat-workspace-new-id)
           :session-id (chat-session-id session)
           :source-root source-root
           :path path
           :base-revision base
           :status 'owned-active
           :created-at now
           :reconciled-at now
           :dirty nil))
    (unless (and (chat-workspace--path-under-owned-root-p path)
                 (chat-workspace--registered-p workspace))
      (ignore-errors
        (chat-workspace--git source-root "worktree" "remove" "--force" path))
      (signal 'chat-workspace-ownership-mismatch (list path)))
    (condition-case err
        (progn
          (puthash session-id workspace chat-workspace--registry)
          (chat-workspace--maybe-save))
      (error
       (if previous
           (puthash session-id previous chat-workspace--registry)
         (remhash session-id chat-workspace--registry))
       (ignore-errors
         (chat-workspace--git source-root "worktree" "remove" "--force" path))
       (signal (car err) (cdr err))))
    (chat-workspace--update-session session workspace path)
    (let ((observation (chat-workspace-inspect session
                                               (chat-workspace-id workspace))))
      (unless (eq (chat-workspace-observation-state observation) 'owned-active)
        (remhash (chat-session-id session) chat-workspace--registry)
        (ignore-errors
          (chat-workspace--git source-root "worktree" "remove" "--force" path))
        (signal 'chat-workspace-ownership-mismatch
                (list (chat-workspace-observation-state observation))))
      (chat-workspace--event workspace 'workspace-created nil observation))
    workspace))

(defun chat-workspace-attach-owned (session workspace-id &optional expected-revision)
  "Attach SESSION to its durable WORKSPACE-ID after exact ownership checks."
  (let* ((observation (chat-workspace-inspect session workspace-id))
         (workspace (chat-workspace-get session)))
    (chat-workspace--assert-revision observation expected-revision)
    (unless (and workspace
                 (equal workspace-id (chat-workspace-id workspace))
                 (memq (chat-workspace-observation-state observation)
                       '(owned-active dirty)))
      (signal 'chat-workspace-ownership-mismatch
              (list workspace-id
                    (chat-workspace-observation-state observation))))
    (chat-workspace--apply-observation workspace observation)
    (chat-workspace--maybe-save)
    (chat-workspace--update-session
     session workspace (chat-workspace-observation-path observation))
    (chat-workspace--event workspace 'workspace-attached nil observation)
    observation))

(defun chat-workspace-reconcile (workspace &optional session expected-revision)
  "Reconcile durable WORKSPACE from one observation.

SESSION, when non-nil, must own WORKSPACE.  EXPECTED-REVISION provides an
optional compare-and-swap guard for callers acting on a prior inspection.

Reconciliation updates workspace lifecycle state only.  Creating or explicitly
attaching a workspace selects its directory; a later health check must not
overwrite a working directory the user selected after that."
  (let* ((prior-status (chat-workspace-status workspace))
         (owner-id (chat-workspace-session-id workspace))
         (session (or session (chat-session-get owner-id)))
         (subject (or session owner-id))
         (observation (chat-workspace-inspect
                       subject (chat-workspace-id workspace))))
    (chat-workspace--assert-revision observation expected-revision)
    (when (eq (chat-workspace-observation-state observation) 'foreign-active)
      (signal 'chat-workspace-ownership-mismatch
              (list (chat-workspace-id workspace))))
    (chat-workspace--apply-observation workspace observation)
    (when (eq (chat-workspace-observation-state observation) 'released)
      (setf (chat-workspace-released-at workspace)
            (or (chat-workspace-released-at workspace)
                (chat-workspace--timestamp-ms))))
    (chat-workspace--maybe-save)
    (when (and session
               (memq (chat-workspace-observation-state observation)
                     '(owned-active dirty)))
      (chat-workspace--record-session-state session workspace))
    (when (and session
               (eq (chat-workspace-observation-state observation) 'released)
               (not (eq prior-status 'released)))
      (chat-workspace--return-session
       session workspace (chat-workspace--return-plan session workspace)))
    (chat-workspace--event
     workspace 'workspace-reconciled
     (chat-workspace-observation-reason observation) observation)
    observation))

(defun chat-workspace-reconcile-all ()
  "Reconcile every loaded workspace without creating live resources."
  (dolist (workspace (chat-workspace-list))
    (chat-workspace-reconcile
     workspace
     (chat-session-get (chat-workspace-session-id workspace))))
  (chat-workspace-list))

(cl-defun chat-workspace-release
    (session &optional discard-changes workspace-id expected-revision)
  "Idempotently release SESSION's exact owned workspace.

DISCARD-CHANGES permits removal of a dirty worktree.  WORKSPACE-ID and
EXPECTED-REVISION bind the mutation to an inspected ownership record."
  (let* ((before (chat-workspace-inspect session workspace-id))
         (state (chat-workspace-observation-state before))
         (workspace (chat-workspace-get session))
         return-plan)
    (chat-workspace--assert-revision before expected-revision)
    (when (memq state '(absent released))
      (cl-return-from chat-workspace-release before))
    (unless (and workspace
                 (or (null workspace-id)
                     (equal workspace-id (chat-workspace-id workspace)))
                 (not (eq state 'foreign-active)))
      (signal 'chat-workspace-ownership-mismatch
              (list workspace-id state)))
    (when (and (eq state 'dirty) (not discard-changes))
      (chat-workspace--apply-observation workspace before)
      (chat-workspace--maybe-save)
      (chat-workspace--event workspace 'workspace-release-refused
                             "worktree is dirty")
      (signal 'chat-workspace-dirty (list (chat-workspace-path workspace))))
    (unless (or (memq state '(owned-active dirty releasing))
                (and (eq (chat-workspace-status workspace) 'releasing)
                     (memq state '(missing-path stale-registration)))
                (and (eq state 'stale-registration)
                     (not (file-directory-p
                           (chat-workspace-source-root workspace)))
                     (chat-workspace--path-under-owned-root-p
                      (chat-workspace-path workspace)))
                (and (eq (chat-workspace-status workspace) 'needs-attention)
                     (eq state 'needs-attention)
                     (chat-workspace--path-under-owned-root-p
                      (chat-workspace-path workspace))))
      (chat-workspace--apply-observation workspace before)
      (chat-workspace--maybe-save)
      (signal 'chat-workspace-ownership-mismatch
              (list (chat-workspace-path workspace) state)))
    (setq return-plan (chat-workspace--return-plan session workspace))
    (setf (chat-workspace-status workspace)
          (if (plist-get return-plan :needs-attention)
              'needs-attention
            'releasing))
    (chat-workspace--maybe-save)
    (chat-workspace--return-session session workspace return-plan)
    (when (plist-get return-plan :needs-attention)
      (cl-return-from chat-workspace-release
        (chat-workspace-inspect session (chat-workspace-id workspace))))
    (condition-case err
        (if (eq state 'stale-registration)
            (delete-directory (chat-workspace-path workspace) t)
          (apply #'chat-workspace--git
                 (chat-workspace-source-root workspace)
                 "worktree" "remove"
                 (append (when (or discard-changes
                                   (eq state 'missing-path))
                           (list "--force"))
                         (list (chat-workspace-path workspace)))))
      (error
       (let ((after-error (chat-workspace-inspect
                           session (chat-workspace-id workspace))))
         (unless (eq (chat-workspace-observation-state after-error) 'released)
           (chat-workspace--apply-observation workspace after-error)
           (setf (chat-workspace-status workspace) 'releasing)
           (chat-workspace--maybe-save)
           (signal (car err) (cdr err))))))
    (let ((after (chat-workspace-inspect session
                                         (chat-workspace-id workspace))))
      (unless (and (not (chat-workspace-observation-path-exists after))
                   (not (chat-workspace-observation-registered after)))
        (chat-workspace--apply-observation workspace after)
        (setf (chat-workspace-status workspace) 'releasing)
        (chat-workspace--maybe-save)
        (signal 'chat-workspace-ownership-mismatch
                (list "release postconditions incomplete"
                      (chat-workspace-observation-to-alist after))))
      (setf (chat-workspace-status workspace) 'released
            (chat-workspace-released-at workspace) (chat-workspace--timestamp-ms)
            (chat-workspace-reconciled-at workspace) (chat-workspace--timestamp-ms)
            (chat-workspace-dirty workspace) nil)
      (chat-workspace--maybe-save)
      (chat-workspace--persist-session-workspace session workspace)
      (setq after (chat-workspace-inspect session (chat-workspace-id workspace)))
      (chat-workspace--event workspace 'workspace-released nil after)
      after)))

(defun chat-workspace-initialize ()
  "Load and reconcile durable workspace ownership records."
  (chat-workspace-load)
  (chat-workspace-reconcile-all))

(provide 'chat-workspace)
;;; chat-workspace.el ends here
