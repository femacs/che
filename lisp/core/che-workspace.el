;;; che-workspace.el --- Session-owned worktree lifecycle -*- lexical-binding: t -*-

;; Copyright (C) 2026 che contributors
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
(require 'che-durable-state)
(require 'che-event)
(require 'che-session)

(defgroup che-workspace nil
  "Session workspace ownership and worktree lifecycle."
  :group 'chat)

(defcustom che-workspace-directory
  (expand-file-name "workspaces/" (expand-file-name "~/.che/"))
  "Directory containing durable workspace ownership records."
  :type 'directory
  :group 'che-workspace)

(defcustom che-worktree-directory
  (expand-file-name "worktrees/" (expand-file-name "~/.che/"))
  "Root under which runtime-owned Git worktrees are created."
  :type 'directory
  :group 'che-workspace)

(defcustom che-workspace-auto-save t
  "When non-nil, persist workspace records after every transition."
  :type 'boolean
  :group 'che-workspace)

(define-error 'che-workspace-invalid "Invalid workspace ownership record")
(define-error 'che-workspace-occupied "Session already owns a workspace")
(define-error 'che-workspace-dirty "Owned worktree contains changes")
(define-error 'che-workspace-ownership-mismatch
  "Worktree ownership could not be verified")
(define-error 'che-workspace-stale-observation
  "Workspace state changed after it was inspected")
(define-error 'che-workspace-return-invalid
  "Session cannot return safely from its owned workspace")

(cl-defstruct
    (che-workspace
     (:constructor che-workspace-create-record
                   (&key id session-id (kind 'worktree) source-root path
                         base-revision (status 'owned-active) created-at
                         reconciled-at released-at dirty metadata)))
  "One durable session workspace ownership record."
  id session-id kind source-root path base-revision status
  created-at reconciled-at released-at dirty metadata)

(cl-defstruct
    (che-workspace-observation
     (:constructor che-workspace-observation-create
                   (&key revision workspace-id session-id state kind
                         source-root path base-revision path-exists registered
                         dirty reason sampled-at)))
  "One immutable sample of registry, filesystem and Git workspace state."
  revision workspace-id session-id state kind source-root path base-revision
  path-exists registered dirty reason sampled-at)

(defvar che-workspace--registry (make-hash-table :test 'equal)
  "Workspace records keyed by owner session ID.")

(defvar che-workspace--id-sequence 0
  "Process-local suffix for workspace IDs.")

(defun che-workspace--timestamp-ms ()
  "Return the current Unix time in milliseconds."
  (round (* 1000 (float-time))))

(defun che-workspace-new-id ()
  "Return a fresh workspace ownership ID."
  (format "workspace-%d-%d"
          (che-workspace--timestamp-ms)
          (cl-incf che-workspace--id-sequence)))

(defun che-workspace--symbol (value &optional fallback)
  "Return VALUE as a symbol, or FALLBACK."
  (cond ((symbolp value) value)
        ((and (stringp value) (not (string-empty-p value))) (intern value))
        (t fallback)))

(defun che-workspace--canonical-directory (path)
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

(defun che-workspace--digest (value)
  "Return a deterministic digest for VALUE."
  (secure-hash 'sha256 (encode-coding-string (prin1-to-string value) 'utf-8)))

(defun che-workspace--git (root &rest args)
  "Run Git ARGS at ROOT and return output, signaling on failure."
  (with-temp-buffer
    (let ((status (apply #'process-file "git" nil t nil
                         "-C" root args))
          output)
      (setq output (string-trim-right (buffer-string)))
      (unless (zerop status)
        (error "Git failed (%d): %s" status output))
      output)))

(defun che-workspace--git-root (path)
  "Return canonical Git root containing PATH."
  (let ((root (che-workspace--git
               (expand-file-name path) "rev-parse" "--show-toplevel")))
    (file-name-as-directory (file-truename root))))

(defun che-workspace-resolve-source (source-root &optional revision)
  "Resolve SOURCE-ROOT and REVISION to one exact workspace source plan."
  (let* ((root (che-workspace--git-root source-root))
         (base (che-workspace--git
                root "rev-parse" "--verify" (or revision "HEAD"))))
    (list :source-root root :base-revision base)))

(defun che-workspace--default-path (source-root session-id)
  "Return owned worktree path for SOURCE-ROOT and SESSION-ID."
  (let ((repo-key (substring (secure-hash 'sha256 source-root) 0 16)))
    (file-name-as-directory
     (expand-file-name
      session-id
      (expand-file-name repo-key che-worktree-directory)))))

(defun che-workspace--state-file ()
  "Return durable workspace state file."
  (expand-file-name "records.json" che-workspace-directory))

(defun che-workspace--to-json (workspace)
  "Return JSON-friendly data for WORKSPACE."
  `((id . ,(che-workspace-id workspace))
    (sessionId . ,(che-workspace-session-id workspace))
    (kind . ,(symbol-name (che-workspace-kind workspace)))
    (sourceRoot . ,(che-workspace-source-root workspace))
    (path . ,(che-workspace-path workspace))
    (baseRevision . ,(che-workspace-base-revision workspace))
    (status . ,(symbol-name (che-workspace-status workspace)))
    (createdAt . ,(che-workspace-created-at workspace))
    (reconciledAt . ,(che-workspace-reconciled-at workspace))
    (releasedAt . ,(che-workspace-released-at workspace))
    (dirty . ,(and (che-workspace-dirty workspace) t))
    (metadata . ,(che-workspace-metadata workspace))))

(defconst che-workspace--record-keys
  '(id sessionId kind sourceRoot path baseRevision status createdAt reconciledAt
    releasedAt dirty metadata)
  "Exact fields in one durable workspace record.")

(defun che-workspace--assert-json-keys (data expected label)
  "Require DATA to contain exactly EXPECTED keys for LABEL."
  (unless (and (listp data) (seq-every-p #'consp data))
    (signal 'che-workspace-invalid (list (format "invalid %s" label))))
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
      (signal 'che-workspace-invalid
              (list (format "invalid %s fields" label)))))
  data)

(defun che-workspace--from-json (data)
  "Return a workspace record decoded from DATA."
  (che-workspace--assert-json-keys
   data che-workspace--record-keys "workspace record")
  (che-workspace-create-record
     :id (alist-get 'id data)
     :session-id (alist-get 'sessionId data)
     :kind (che-workspace--symbol (alist-get 'kind data) 'worktree)
     :source-root (alist-get 'sourceRoot data)
     :path (alist-get 'path data)
     :base-revision (alist-get 'baseRevision data)
     :status (che-workspace--symbol (alist-get 'status data) 'needs-attention)
     :created-at (alist-get 'createdAt data)
     :reconciled-at (alist-get 'reconciledAt data)
     :released-at (alist-get 'releasedAt data)
     :dirty (eq (alist-get 'dirty data) t)
     :metadata (alist-get 'metadata data)))

(defun che-workspace-save ()
  "Atomically persist all workspace records."
  (make-directory che-workspace-directory t)
  (let* ((target (che-workspace--state-file))
         (temp (make-temp-file
                (expand-file-name ".workspaces-" che-workspace-directory)))
         records)
    (unwind-protect
        (progn
          (maphash (lambda (_session-id workspace)
                     (push workspace records))
                   che-workspace--registry)
          (setq records
                (sort records
                      (lambda (left right)
                        (string< (che-workspace-session-id left)
                                 (che-workspace-session-id right)))))
          (with-temp-file temp
            (insert
             (json-encode
              `((records . ,(mapcar #'che-workspace--to-json records))))))
          (set-file-modes temp #o600)
          (rename-file temp target t))
      (when (file-exists-p temp)
        (delete-file temp))))
  t)

(defun che-workspace--maybe-save ()
  "Persist workspace records when automatic saving is enabled."
  (when che-workspace-auto-save
    (che-workspace-save)))

(defun che-workspace-load ()
  "Load durable workspace records without creating or removing worktrees."
  (clrhash che-workspace--registry)
  (let ((file (che-workspace--state-file)))
    (when (file-exists-p file)
      (condition-case err
          (let* ((json-array-type 'list)
                 (data (with-temp-buffer
                         (insert-file-contents file)
                         (json-read-from-string (buffer-string)))))
            (che-workspace--assert-json-keys
             data '(records) "workspace registry")
            (dolist (entry (alist-get 'records data))
              (let ((workspace (che-workspace--from-json entry)))
                (puthash (che-workspace-session-id workspace)
                         workspace che-workspace--registry))))
        (error
         ;; Rebuildable: a workspace that cannot be read is one the session
         ;; will register again, and the file is kept for inspection.
         (clrhash che-workspace--registry)
         (che-durable-state-quarantine file "workspace registry"
                                        (error-message-string err))))))
  (hash-table-count che-workspace--registry))

(defun che-workspace-get (session-or-id)
  "Return workspace owned by SESSION-OR-ID, or nil."
  (gethash (if (che-session-p session-or-id)
               (che-session-id session-or-id)
             session-or-id)
           che-workspace--registry))

(defun che-workspace-list ()
  "Return workspace records ordered by creation time."
  (let (records)
    (maphash (lambda (_id workspace) (push workspace records))
             che-workspace--registry)
    (sort records
          (lambda (left right)
            (< (or (che-workspace-created-at left) 0)
               (or (che-workspace-created-at right) 0))))))

(defun che-workspace-find-by-id (workspace-id)
  "Return the durable record bearing WORKSPACE-ID, or nil."
  (seq-find (lambda (workspace)
              (equal (che-workspace-id workspace) workspace-id))
            (che-workspace-list)))

(defun che-workspace-observation-to-alist (observation)
  "Return a JSON-friendly representation of OBSERVATION."
  `((revision . ,(che-workspace-observation-revision observation))
    (workspaceId . ,(che-workspace-observation-workspace-id observation))
    (sessionId . ,(che-workspace-observation-session-id observation))
    (state . ,(symbol-name (che-workspace-observation-state observation)))
    (kind . ,(and (che-workspace-observation-kind observation)
                  (symbol-name (che-workspace-observation-kind observation))))
    (sourceRoot . ,(che-workspace-observation-source-root observation))
    (path . ,(che-workspace-observation-path observation))
    (baseRevision . ,(che-workspace-observation-base-revision observation))
    (pathExists . ,(and (che-workspace-observation-path-exists observation) t))
    (registered . ,(and (che-workspace-observation-registered observation) t))
    (dirty . ,(and (che-workspace-observation-dirty observation) t))
    (reason . ,(che-workspace-observation-reason observation))
    (sampledAt . ,(che-workspace-observation-sampled-at observation))))

(defun che-workspace--event (workspace type &optional reason observation)
  "Publish TYPE for WORKSPACE with optional REASON and OBSERVATION."
  (che-event-emit
   type
   :session-id (che-workspace-session-id workspace)
   :source 'workspace
   :payload
   (delq nil
         (list (cons 'workspace_id (che-workspace-id workspace))
               (cons 'kind (symbol-name (che-workspace-kind workspace)))
               (cons 'status (symbol-name (che-workspace-status workspace)))
               (cons 'dirty (and (che-workspace-dirty workspace) t))
               (and observation
                    (cons 'observation_revision
                          (che-workspace-observation-revision observation)))
               (and observation
                    (cons 'observed_state
                          (symbol-name
                           (che-workspace-observation-state observation))))
               (and observation
                    (cons 'path_exists
                          (and (che-workspace-observation-path-exists
                                observation)
                               t)))
               (and observation
                    (cons 'registered
                          (and (che-workspace-observation-registered observation)
                               t)))
               (and reason
                    (cons 'reason
                          (truncate-string-to-width
                           (format "%s" reason) 512 nil nil t)))))))

(defun che-workspace--metadata (workspace)
  "Return session metadata representation for WORKSPACE."
  `((id . ,(che-workspace-id workspace))
    (kind . ,(symbol-name (che-workspace-kind workspace)))
    (sourceRoot . ,(che-workspace-source-root workspace))
    (path . ,(che-workspace-path workspace))
    (baseRevision . ,(che-workspace-base-revision workspace))
    (status . ,(symbol-name (che-workspace-status workspace)))))

(defvar che-workspace--session-publication-handle nil
  "Handle for the current workspace operation's ordered Session publication.")

(defvar che-workspace--session-publication-error nil
  "Optional error callback for every publication in a workspace operation.")

(defvar che-workspace--session-publication-continuation nil
  "Optional ACK continuation dynamically supplied by a workspace operation.")

(defun che-workspace--publish-session (session updates)
  "Publish UPDATES atomically without mutating SESSION before storage ACK."
  (setq che-workspace--session-publication-handle
        (che-session-update-metadata-async
         session updates nil che-workspace--session-publication-continuation))
  (when che-workspace--session-publication-error
    (let ((failure che-workspace--session-publication-error))
      (che-session-store-handle-then
       che-workspace--session-publication-handle
       (lambda (handle)
         (when (or (not (che-session-store-handle-committed-p handle))
                   (che-session-store-handle-reason handle))
           (funcall failure
                    (format "Workspace Session publication %s: %s; inspect ownership before retrying"
                            (che-session-store-handle-status handle)
                            (or (che-session-store-handle-reason handle) "not committed"))))))))
  session)

(defun che-workspace--record-session-state (session workspace)
  "Publish WORKSPACE lifecycle state without selecting its path."
  (che-workspace--publish-session
   session (list (cons 'workspace (che-workspace--metadata workspace)))))

(defun che-workspace--update-session (session workspace directory)
  "Publish WORKSPACE and active DIRECTORY as one Session transaction."
  (che-workspace--publish-session
   session `((workspace . ,(che-workspace--metadata workspace))
             (working-directory . ,(file-name-as-directory directory))
             (project-root . ,(file-name-as-directory directory)))))

(defun che-workspace--directory-inside-p (directory root)
  "Return non-nil when DIRECTORY is ROOT or lies below it."
  (when (and (stringp directory) (stringp root))
    (let ((directory (che-workspace--canonical-directory directory))
          (root (che-workspace--canonical-directory root)))
      (and directory root
           (or (equal directory root)
               (string-prefix-p root directory))))))

(defun che-workspace--target-root-inside-p (session workspace-path)
  "Return the first registered target root below WORKSPACE-PATH in SESSION."
  (seq-some
   (lambda (record)
     (let ((root (or (alist-get 'root record)
                     (cdr (assoc "root" record)))))
       (and (che-workspace--directory-inside-p root workspace-path)
            root)))
   (append (che-session-metadata-get session 'workTargets) nil)))

(defun che-workspace--return-plan (session workspace)
  "Return a safe session return plan for WORKSPACE owned by SESSION."
  (let* ((workspace-path (che-workspace-path workspace))
         (source-root (che-workspace-source-root workspace))
         (session-root (che-session-metadata-get session 'root-directory)))
    (when-let* ((target-root
                (che-workspace--target-root-inside-p
                 session workspace-path)))
      (signal 'che-workspace-return-invalid
              (list "registered work target is inside the workspace"
                    target-root)))
    (cond
     ((and (file-directory-p source-root)
           (not (che-workspace--directory-inside-p
                 source-root workspace-path)))
      (list :directory (file-name-as-directory (file-truename source-root))))
     ((and (file-directory-p session-root)
           (not (che-workspace--directory-inside-p
                 session-root workspace-path)))
      (list :directory (file-name-as-directory (file-truename session-root))
            :needs-attention t
            :reason "workspace source root is unavailable or unsafe"))
     (t
      (signal 'che-workspace-return-invalid
              (list "workspace source and stable session root are unavailable"
                    source-root session-root))))))

(defun che-workspace--update-live-buffer-directory
    (session workspace-path return-directory)
  "Move SESSION's live buffer directory out of WORKSPACE-PATH."
  (dolist (buffer (buffer-list))
    (when (buffer-live-p buffer)
      (with-current-buffer buffer
        (when (and (boundp 'che--current-session)
                   (che-session-p che--current-session)
                   (equal (che-session-id che--current-session)
                          (che-session-id session))
                   (che-workspace--directory-inside-p
                    default-directory workspace-path))
          (setq-local default-directory return-directory))))))

(defun che-workspace--persist-session-workspace (session workspace)
  "Publish WORKSPACE metadata without changing SESSION before ACK."
  (che-workspace--record-session-state session workspace))

(defun che-workspace--return-session (session workspace plan &optional continuation)
  "Publish SESSION references away from WORKSPACE before CONTINUATION."
  (let* ((workspace-path (che-workspace-path workspace))
         (return-directory (plist-get plan :directory))
         (updates (list (cons 'workspace (che-workspace--metadata workspace))))
         (outer che-workspace--session-publication-continuation))
    (dolist (key '(root-directory working-directory project-root))
      (when (che-workspace--directory-inside-p
             (che-session-metadata-get session key) workspace-path)
        (push (cons key return-directory) updates)))
    (let ((che-workspace--session-publication-continuation
           (lambda (_session handle)
             (che-workspace--update-live-buffer-directory
              session workspace-path return-directory)
             (che-workspace--event workspace 'workspace-session-returned
                                   (plist-get plan :reason))
             (if continuation (funcall continuation handle)
               (when outer (funcall outer session handle))))))
      (che-workspace--publish-session session updates))))

(defvar che-workspace--registered-paths-cache nil
  "Optional hash table caching registered worktree paths per source root.")

(defun che-workspace--registered-paths (source-root)
  "Return canonical worktree paths registered under SOURCE-ROOT."
  (let* ((canonical-root (che-workspace--canonical-directory source-root))
         (cached (if (and (hash-table-p che-workspace--registered-paths-cache)
                          canonical-root)
                     (gethash canonical-root
                              che-workspace--registered-paths-cache
                              :missing)
                   :missing)))
    (if (not (eq cached :missing))
        cached
      (let ((output (che-workspace--git
                     source-root "worktree" "list" "--porcelain"))
            paths)
        (dolist (line (split-string output "\n" t))
          (when (string-prefix-p "worktree " line)
            (let ((path (substring line (length "worktree "))))
              (push (che-workspace--canonical-directory path) paths))))
        (setq paths (nreverse paths))
        (when (and (hash-table-p che-workspace--registered-paths-cache)
                   canonical-root)
          (puthash canonical-root paths che-workspace--registered-paths-cache))
        paths))))

(defun che-workspace--path-under-owned-root-p (path)
  "Return non-nil when PATH is under `che-worktree-directory'."
  (let ((root (file-name-as-directory
               (che-workspace--canonical-directory
                che-worktree-directory)))
        (expanded (file-name-as-directory
                   (if (file-exists-p path)
                       (file-truename path)
                     (expand-file-name path)))))
    (string-prefix-p root expanded)))

(defun che-workspace--registered-p (workspace)
  "Return non-nil when Git registers WORKSPACE at its owned path."
  (member (che-workspace--canonical-directory
           (che-workspace-path workspace))
          (che-workspace--registered-paths
           (che-workspace-source-root workspace))))

(defun che-workspace--dirty-p (workspace)
  "Return non-nil when WORKSPACE worktree contains changes."
  (and (file-directory-p (che-workspace-path workspace))
       (not (string-empty-p
             (che-workspace--git
              (che-workspace-path workspace)
              "status" "--porcelain=v1" "--untracked-files=all")))))

(defun che-workspace--inspection-record (session workspace-id)
  "Resolve the record visible to SESSION for optional WORKSPACE-ID."
  (let* ((session-id (if (che-session-p session)
                         (che-session-id session)
                       session))
         (owned (che-workspace-get session-id))
         (named (and workspace-id (che-workspace-find-by-id workspace-id))))
    (cond
     ((and named (not (equal (che-workspace-session-id named) session-id)))
      (cons named 'foreign-active))
     ((and workspace-id owned
           (not (equal (che-workspace-id owned) workspace-id)))
      (cons owned 'foreign-active))
     (named (cons named nil))
     (owned (cons owned nil))
     (t nil))))

(defun che-workspace-inspect (session &optional workspace-id)
  "Sample SESSION's workspace and return one immutable observation.

When WORKSPACE-ID names another session's record, return `foreign-active'
without exposing authority to mutate it.  Git registration is sampled once."
  (unless (or (che-session-p session) (stringp session))
    (signal 'che-workspace-invalid (list "session" session)))
  (let* ((session-id (if (che-session-p session)
                         (che-session-id session)
                       session))
         (resolved (che-workspace--inspection-record session workspace-id))
         (workspace (car-safe resolved))
         (forced-state (cdr-safe resolved))
         (path (and workspace
                    (che-workspace--canonical-directory
                     (che-workspace-path workspace))))
         (source-root (and workspace
                           (che-workspace--canonical-directory
                            (che-workspace-source-root workspace))))
         (path-exists (and path (file-exists-p path)))
         (under-owned-root
          (and workspace (che-workspace--path-under-owned-root-p path)))
         (registered-paths
          (and workspace source-root (file-directory-p source-root)
               (condition-case nil
                   (che-workspace--registered-paths source-root)
                 (error nil))))
         (registered (and path (member path registered-paths)))
         (dirty (and workspace (file-directory-p path) registered
                     (condition-case nil
                         (che-workspace--dirty-p workspace)
                       (error nil))))
         (record-status (and workspace (che-workspace-status workspace)))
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
                  (and workspace (che-workspace-id workspace))
                  state source-root path
                  (and workspace (che-workspace-base-revision workspace))
                  (and path-exists t) (and registered t) (and dirty t) reason))
           (revision (che-workspace--digest facts)))
      (che-workspace-observation-create
       :revision revision
       :workspace-id (and workspace (che-workspace-id workspace))
       :session-id session-id
       :state state
       :kind (and workspace (che-workspace-kind workspace))
       :source-root source-root
       :path path
       :base-revision (and workspace (che-workspace-base-revision workspace))
       :path-exists (and path-exists t)
       :registered (and registered t)
       :dirty (and dirty t)
       :reason reason
       :sampled-at (che-workspace--timestamp-ms)))))

(defun che-workspace--assert-revision (observation expected-revision)
  "Require OBSERVATION to match EXPECTED-REVISION when it is non-nil."
  (when (and expected-revision
             (not (equal expected-revision
                         (che-workspace-observation-revision observation))))
    (signal 'che-workspace-stale-observation
            (list expected-revision
                  (che-workspace-observation-revision observation)))))

(defun che-workspace--apply-observation (workspace observation)
  "Apply OBSERVATION facts to durable WORKSPACE."
  (setf (che-workspace-status workspace)
        (che-workspace-observation-state observation)
        (che-workspace-dirty workspace)
        (che-workspace-observation-dirty observation)
        (che-workspace-reconciled-at workspace)
        (che-workspace--timestamp-ms))
  workspace)

(cl-defun che-workspace-enable-worktree
    (session source-root &key revision expected-revision)
  "Create and assign an owned worktree to SESSION from SOURCE-ROOT.

REVISION defaults to the source repository HEAD.  Source working-tree changes
are neither copied nor modified.  EXPECTED-REVISION, when supplied, must match
the latest `absent' or `released' observation."
  (unless (che-session-p session)
    (signal 'che-workspace-invalid (list "session" session)))
  (let ((before (che-workspace-inspect session)))
    (che-workspace--assert-revision before expected-revision)
    (unless (memq (che-workspace-observation-state before) '(absent released))
      (signal 'che-workspace-occupied
              (list (che-workspace-observation-state before)))))
  (let* ((source (che-workspace-resolve-source source-root revision))
         (source-root (plist-get source :source-root))
         (base (plist-get source :base-revision))
         (path (che-workspace--default-path
                source-root (che-session-id session)))
         (now (che-workspace--timestamp-ms))
         (session-id (che-session-id session))
         (previous (che-workspace-get session))
         workspace)
    (when (file-exists-p path)
      (signal 'che-workspace-ownership-mismatch
              (list "owned path already exists" path)))
    (make-directory (file-name-directory (directory-file-name path)) t)
    (che-workspace--git
     source-root "worktree" "add" "--detach" path base)
    (setq workspace
          (che-workspace-create-record
           :id (che-workspace-new-id)
           :session-id (che-session-id session)
           :source-root source-root
           :path path
           :base-revision base
           :status 'owned-active
           :created-at now
           :reconciled-at now
           :dirty nil))
    (unless (and (che-workspace--path-under-owned-root-p path)
                 (che-workspace--registered-p workspace))
      (ignore-errors
        (che-workspace--git source-root "worktree" "remove" "--force" path))
      (signal 'che-workspace-ownership-mismatch (list path)))
    (condition-case err
        (progn
          (puthash session-id workspace che-workspace--registry)
          (che-workspace--maybe-save))
      (error
       (if previous
           (puthash session-id previous che-workspace--registry)
         (remhash session-id che-workspace--registry))
       (ignore-errors
         (che-workspace--git source-root "worktree" "remove" "--force" path))
       (signal (car err) (cdr err))))
    (che-workspace--update-session session workspace path)
    (let ((observation (che-workspace-inspect session
                                               (che-workspace-id workspace))))
      (unless (eq (che-workspace-observation-state observation) 'owned-active)
        (remhash (che-session-id session) che-workspace--registry)
        (ignore-errors
          (che-workspace--git source-root "worktree" "remove" "--force" path))
        (signal 'che-workspace-ownership-mismatch
                (list (che-workspace-observation-state observation))))
      (che-workspace--event workspace 'workspace-created nil observation))
    workspace))

(defun che-workspace-attach-owned (session workspace-id &optional expected-revision)
  "Attach SESSION to its durable WORKSPACE-ID after exact ownership checks."
  (let* ((observation (che-workspace-inspect session workspace-id))
         (workspace (che-workspace-get session)))
    (che-workspace--assert-revision observation expected-revision)
    (unless (and workspace
                 (equal workspace-id (che-workspace-id workspace))
                 (memq (che-workspace-observation-state observation)
                       '(owned-active dirty)))
      (signal 'che-workspace-ownership-mismatch
              (list workspace-id
                    (che-workspace-observation-state observation))))
    (che-workspace--apply-observation workspace observation)
    (che-workspace--maybe-save)
    (che-workspace--update-session
     session workspace (che-workspace-observation-path observation))
    (che-workspace--event workspace 'workspace-attached nil observation)
    observation))

(defun che-workspace-reconcile (workspace &optional session expected-revision)
  "Reconcile durable WORKSPACE from one observation.

SESSION, when non-nil, must own WORKSPACE.  EXPECTED-REVISION provides an
optional compare-and-swap guard for callers acting on a prior inspection.

Reconciliation updates workspace lifecycle state only.  Creating or explicitly
attaching a workspace selects its directory; a later health check must not
overwrite a working directory the user selected after that."
  (let* ((prior-status (che-workspace-status workspace))
         (owner-id (che-workspace-session-id workspace))
         (subject (or session owner-id))
         (observation (che-workspace-inspect
                       subject (che-workspace-id workspace))))
    (che-workspace--assert-revision observation expected-revision)
    (when (eq (che-workspace-observation-state observation) 'foreign-active)
      (signal 'che-workspace-ownership-mismatch
              (list (che-workspace-id workspace))))
    (che-workspace--apply-observation workspace observation)
    (when (eq (che-workspace-observation-state observation) 'released)
      (setf (che-workspace-released-at workspace)
            (or (che-workspace-released-at workspace)
                (che-workspace--timestamp-ms))))
    (che-workspace--maybe-save)
    (when (and session
               (memq (che-workspace-observation-state observation)
                     '(owned-active dirty)))
      (che-workspace--record-session-state session workspace))
    (when (and session
               (eq (che-workspace-observation-state observation) 'released)
               (not (eq prior-status 'released)))
      (che-workspace--return-session
       session workspace (che-workspace--return-plan session workspace)))
    (che-workspace--event
     workspace 'workspace-reconciled
     (che-workspace-observation-reason observation) observation)
    observation))

(defun che-workspace-reconcile-all ()
  "Reconcile every loaded workspace without creating live resources."
  (let ((workspaces (che-workspace-list))
        (che-workspace--registered-paths-cache (make-hash-table :test 'equal)))
    (when workspaces
      (let ((che-workspace-auto-save nil))
        (dolist (workspace workspaces)
          (che-workspace-reconcile workspace)))
      (che-workspace--maybe-save))
    workspaces))

(cl-defun che-workspace-release
    (session &optional discard-changes workspace-id expected-revision)
  "Idempotently release SESSION's exact owned workspace.

DISCARD-CHANGES permits removal of a dirty worktree.  WORKSPACE-ID and
EXPECTED-REVISION bind the mutation to an inspected ownership record."
  (let* ((before (che-workspace-inspect session workspace-id))
         (state (che-workspace-observation-state before))
         (workspace (che-workspace-get session))
         return-plan)
    (che-workspace--assert-revision before expected-revision)
    (when (memq state '(absent released))
      (cl-return-from che-workspace-release before))
    (unless (and workspace
                 (or (null workspace-id)
                     (equal workspace-id (che-workspace-id workspace)))
                 (not (eq state 'foreign-active)))
      (signal 'che-workspace-ownership-mismatch
              (list workspace-id state)))
    (when (and (eq state 'dirty) (not discard-changes))
      (che-workspace--apply-observation workspace before)
      (che-workspace--maybe-save)
      (che-workspace--event workspace 'workspace-release-refused
                             "worktree is dirty")
      (signal 'che-workspace-dirty (list (che-workspace-path workspace))))
    (unless (or (memq state '(owned-active dirty releasing))
                (and (eq (che-workspace-status workspace) 'releasing)
                     (memq state '(missing-path stale-registration)))
                (and (eq state 'stale-registration)
                     (not (file-directory-p
                           (che-workspace-source-root workspace)))
                     (che-workspace--path-under-owned-root-p
                      (che-workspace-path workspace)))
                (and (eq (che-workspace-status workspace) 'needs-attention)
                     (eq state 'needs-attention)
                     (che-workspace--path-under-owned-root-p
                      (che-workspace-path workspace))))
      (che-workspace--apply-observation workspace before)
      (che-workspace--maybe-save)
      (signal 'che-workspace-ownership-mismatch
              (list (che-workspace-path workspace) state)))
    (setq return-plan (che-workspace--return-plan session workspace))
    (setf (che-workspace-status workspace)
          (if (plist-get return-plan :needs-attention)
              'needs-attention
            'releasing))
    (che-workspace--maybe-save)
    (let ((outer che-workspace--session-publication-continuation)
          (failure che-workspace--session-publication-error))
      (che-workspace--return-session
       session workspace return-plan
       (unless (plist-get return-plan :needs-attention)
         (lambda (_handle)
           (let ((che-workspace--session-publication-continuation outer)
                 (che-workspace--session-publication-error failure))
             (condition-case err
                 (che-workspace--finish-release
                  session workspace state discard-changes)
               (error
                (if failure (funcall failure (error-message-string err))
                  (message "Workspace cleanup failed: %s" (error-message-string err)))))))))
      (che-workspace-inspect session (che-workspace-id workspace)))))

(defun che-workspace--finish-release (session workspace state discard-changes)
  "Remove the owned worktree only after Session return publication ACK."
    (condition-case err
        (if (eq state 'stale-registration)
            (delete-directory (che-workspace-path workspace) t)
          (apply #'che-workspace--git
                 (che-workspace-source-root workspace)
                 "worktree" "remove"
                 (append (when (or discard-changes
                                   (eq state 'missing-path))
                           (list "--force"))
                         (list (che-workspace-path workspace)))))
      (error
       (let ((after-error (che-workspace-inspect
                           session (che-workspace-id workspace))))
         (unless (eq (che-workspace-observation-state after-error) 'released)
           (che-workspace--apply-observation workspace after-error)
           (setf (che-workspace-status workspace) 'releasing)
           (che-workspace--maybe-save)
           (signal (car err) (cdr err))))))
    (let ((after (che-workspace-inspect session
                                         (che-workspace-id workspace))))
      (unless (and (not (che-workspace-observation-path-exists after))
                   (not (che-workspace-observation-registered after)))
        (che-workspace--apply-observation workspace after)
        (setf (che-workspace-status workspace) 'releasing)
        (che-workspace--maybe-save)
        (signal 'che-workspace-ownership-mismatch
                (list "release postconditions incomplete"
                      (che-workspace-observation-to-alist after))))
      (setf (che-workspace-status workspace) 'released
            (che-workspace-released-at workspace) (che-workspace--timestamp-ms)
            (che-workspace-reconciled-at workspace) (che-workspace--timestamp-ms)
            (che-workspace-dirty workspace) nil)
      (che-workspace--maybe-save)
      (che-workspace--persist-session-workspace session workspace)
      (setq after (che-workspace-inspect session (che-workspace-id workspace)))
      (che-workspace--event workspace 'workspace-released nil after)
      after))

(defun che-workspace-initialize ()
  "Load and reconcile durable workspace ownership records."
  (che-workspace-load)
  (che-workspace-reconcile-all))

(provide 'che-workspace)
;;; che-workspace.el ends here
