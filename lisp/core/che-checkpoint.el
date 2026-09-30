;;; che-checkpoint.el --- Owned file and conversation recovery -*- lexical-binding: t -*-

;; Copyright (C) 2026 che contributors
;; License: 1PL (One Public License) - https://license.pub/1pl/

;;; Commentary:

;; A checkpoint exists before a user Turn.  Direct file targets are captured
;; lazily, but always before their first write.  Rollback restores only those
;; owned paths and refuses when the same path changed outside the runtime.

;;; Code:

(require 'cl-lib)
(require 'json)
(require 'seq)
(require 'subr-x)
(require 'che-event)
(require 'che-files)
(require 'che-changed-files)
(require 'che-session)
(require 'che-workspace)

(declare-function che-code-session-project-root "che-code" (session))
(declare-function che-files--tool-target-paths "che-files" (tool-id arguments))
(declare-function che-tool-process-call-write-paths "che-tool-process" (call))
(declare-function che-transcript-turn "che-transcript" (message))

(defgroup che-checkpoint nil
  "Checkpointed recovery for runtime-owned changes."
  :group 'chat)

(defconst che-checkpoint-git-status-sample-limit 20
  "Maximum number of porcelain entries retained for checkpoint diagnosis.")

(defcustom che-checkpoint-directory
  (expand-file-name "checkpoints/" (expand-file-name "~/.che/"))
  "Directory containing durable checkpoint records and file snapshots."
  :type 'directory
  :group 'che-checkpoint)

(defcustom che-checkpoint-auto-save t
  "When non-nil, persist a checkpoint after every state transition."
  :type 'boolean
  :group 'che-checkpoint)

(define-error 'che-checkpoint-invalid "Invalid checkpoint")
(define-error 'che-checkpoint-workspace-mismatch
  "Checkpoint belongs to another workspace")
(define-error 'che-checkpoint-external-drift
  "Runtime-owned files changed outside the checkpoint")

(cl-defstruct
    (che-checkpoint-file
     (:constructor che-checkpoint-file-create
                   (&key path status original-kind original-digest
                         original-mode original-link snapshot
                         post-kind post-digest captured-at updated-at)))
  "One path captured and optionally owned by a checkpoint."
  path status original-kind original-digest original-mode
  original-link snapshot post-kind post-digest captured-at updated-at)

(cl-defstruct
    (che-checkpoint
     (:constructor che-checkpoint-create-record
                   (&key id session-id turn-id reason (status 'active)
                         created-at updated-at conversation-head-id
                         workspace-id workspace-kind workspace-root git-head git-status
                         files boundaries limitations rollbacks metadata)))
  "One durable recovery point."
  id session-id turn-id reason status created-at updated-at
  conversation-head-id workspace-id workspace-kind workspace-root git-head git-status
  files boundaries limitations rollbacks metadata)

(defvar che-checkpoint--registry (make-hash-table :test 'equal)
  "Loaded checkpoints by stable ID.")

(defvar che-checkpoint--id-sequence 0
  "Process-local suffix for checkpoint IDs created in one millisecond.")

(defconst che-checkpoint--file-fields
  '("path" "status" "originalKind" "originalDigest" "originalMode"
    "originalLink" "snapshot" "postKind" "postDigest" "capturedAt"
    "updatedAt")
  "Exact fields accepted by a durable checkpoint file record.")

(defconst che-checkpoint--fields
  '("id" "sessionId" "turnId" "reason" "status" "createdAt" "updatedAt"
    "conversationHeadId" "workspaceId" "workspaceKind" "workspaceRoot"
    "gitHead" "gitStatus" "files" "boundaries" "limitations" "rollbacks"
    "metadata")
  "Exact fields accepted by a durable checkpoint record.")

(defun che-checkpoint--timestamp-ms ()
  "Return the current Unix time in milliseconds."
  (round (* 1000 (float-time))))

(defun che-checkpoint-new-id ()
  "Return a fresh checkpoint ID."
  (format "checkpoint-%d-%d"
          (che-checkpoint--timestamp-ms)
          (cl-incf che-checkpoint--id-sequence)))

(defun che-checkpoint--symbol (value &optional fallback)
  "Return VALUE as a symbol, or FALLBACK."
  (cond ((symbolp value) value)
        ((and (stringp value) (not (string-empty-p value))) (intern value))
        (t fallback)))

(defun che-checkpoint--record-shape-p (data fields)
  "Return non-nil when DATA contains exactly FIELDS."
  (and (proper-list-p data)
       (seq-every-p
        (lambda (entry)
          (and (consp entry)
               (or (symbolp (car entry)) (stringp (car entry)))))
        data)
       (let ((keys (mapcar (lambda (entry)
                             (if (symbolp (car entry))
                                 (symbol-name (car entry))
                               (car entry)))
                           data)))
         (equal (sort keys #'string<)
                (sort (copy-sequence fields) #'string<)))))

(defun che-checkpoint--safe-id-p (value)
  "Return non-nil when VALUE is safe as one directory component."
  (and (stringp value)
       (string-match-p "\\`[[:alnum:]_.-]+\\'" value)))

(defun che-checkpoint--checkpoint-directory (session-id checkpoint-id)
  "Return directory for SESSION-ID and CHECKPOINT-ID."
  (unless (and (che-checkpoint--safe-id-p session-id)
               (che-checkpoint--safe-id-p checkpoint-id))
    (signal 'che-checkpoint-invalid
            (list "unsafe checkpoint identity" session-id checkpoint-id)))
  (expand-file-name
   (concat checkpoint-id "/")
   (expand-file-name (concat session-id "/") che-checkpoint-directory)))

(defun che-checkpoint--record-file (checkpoint)
  "Return CHECKPOINT's JSON record path."
  (expand-file-name
   "checkpoint.json"
   (che-checkpoint--checkpoint-directory
    (che-checkpoint-session-id checkpoint)
    (che-checkpoint-id checkpoint))))

(defun che-checkpoint--snapshot-directory (checkpoint)
  "Return CHECKPOINT's file snapshot directory."
  (expand-file-name
   "files/"
   (che-checkpoint--checkpoint-directory
    (che-checkpoint-session-id checkpoint)
    (che-checkpoint-id checkpoint))))

(defun che-checkpoint--canonical-root (root)
  "Return ROOT as a canonical existing directory, or nil."
  (when (and root (file-directory-p root))
    (file-name-as-directory (file-truename root))))

(defun che-checkpoint--workspace-identity (session)
  "Return the frozen workspace identity currently owned by SESSION."
  (let* ((observation (che-workspace-inspect session))
         (state (che-workspace-observation-state observation)))
    (if (memq state '(owned-active dirty))
        (list :id (che-workspace-observation-workspace-id observation)
              :kind (che-workspace-observation-kind observation)
              :root (che-workspace-observation-path observation))
      (let ((root
             (che-checkpoint--canonical-root
              (or (che-session-working-directory session)
                  (and (fboundp 'che-code-session-project-root)
                       (che-code-session-project-root session))))))
        (list :id (and root
                       (concat "checkout-"
                               (secure-hash 'sha256 root)))
              :kind 'checkout
              :root root)))))

(defun che-checkpoint--assert-workspace-identity (checkpoint)
  "Refuse CHECKPOINT use after its managed workspace identity changed."
  (let ((root (che-checkpoint--canonical-root
               (che-checkpoint-workspace-root checkpoint))))
    (if (eq (che-checkpoint-workspace-kind checkpoint) 'worktree)
        (let ((observation
               (che-workspace-inspect
                (che-checkpoint-session-id checkpoint)
                (che-checkpoint-workspace-id checkpoint))))
          (unless (and root
                       (equal (che-checkpoint-workspace-id checkpoint)
                              (che-workspace-observation-workspace-id
                               observation))
                       (equal root
                              (che-checkpoint--canonical-root
                               (che-workspace-observation-path observation)))
                       (memq (che-workspace-observation-state observation)
                             '(owned-active dirty)))
            (signal 'che-checkpoint-workspace-mismatch
                    (list (che-checkpoint-workspace-id checkpoint) root))))
      (unless (equal (che-checkpoint-workspace-id checkpoint)
                     (and root
                          (concat "checkout-" (secure-hash 'sha256 root))))
        (signal 'che-checkpoint-workspace-mismatch
                (list (che-checkpoint-workspace-id checkpoint) root))))))

(defun che-checkpoint--git-output (root &rest args)
  "Return trimmed Git output for ROOT and ARGS, or nil on failure."
  (when root
    (with-temp-buffer
      (let ((default-directory root))
        (when (zerop (apply #'process-file "git" nil t nil
                            "-C" root args))
          (string-trim-right (buffer-string)))))))

(defun che-checkpoint--git-status-summary (status)
  "Return bounded diagnostic facts for porcelain STATUS."
  (let* ((lines (split-string (or status "") "\n" t))
         (sample (seq-take lines che-checkpoint-git-status-sample-limit)))
    `((entryCount . ,(length lines))
      (digest . ,(secure-hash 'sha256 (or status "")))
      (sample . ,(vconcat sample))
      (truncated . ,(if (> (length lines) (length sample)) t :json-false)))))

(defun che-checkpoint--git-observation (root)
  "Return Git HEAD and bounded porcelain status facts observed at ROOT."
  (when (che-checkpoint--git-output root "rev-parse" "--show-toplevel")
    (let ((status
           (che-checkpoint--git-output
            root "status" "--porcelain=v1" "--untracked-files=normal")))
      (list
       (che-checkpoint--git-output root "rev-parse" "--verify" "HEAD")
       (che-checkpoint--git-status-summary status)))))

(defun che-checkpoint--file-digest (file)
  "Return SHA-256 digest for regular FILE bytes."
  (che-files--digest-file file))

(defun che-checkpoint--path-state (path)
  "Return the recoverable current state of PATH."
  (cond
   ((file-symlink-p path)
    (let ((target (file-symlink-p path)))
      (list :kind 'symlink
            :digest (secure-hash 'sha256 target)
            :link target)))
   ((file-regular-p path)
    (list :kind 'file
          :digest (che-checkpoint--file-digest path)
          :mode (file-modes path)))
   ((not (file-exists-p path))
    (list :kind 'absent :digest nil))
   (t
    (signal 'che-checkpoint-invalid
            (list "unsupported checkpoint path type" path)))))

(defun che-checkpoint--resolved-target (path)
  "Return PATH with its containing directory resolved and its name preserved.

A symlink is an owned object in its own right; following the final component
here would checkpoint its target under the wrong relative name."
  (let* ((expanded (expand-file-name path))
         (parent (file-name-directory expanded)))
    (if (file-directory-p parent)
        (expand-file-name (file-name-nondirectory expanded)
                          (file-truename parent))
      (let ((ancestor parent))
        (while (and (not (file-exists-p ancestor))
                    (not (string= ancestor "/")))
          (setq ancestor
                (directory-file-name (file-name-directory ancestor))))
        (expand-file-name
         (file-relative-name expanded ancestor)
         (file-truename ancestor))))))

(defun che-checkpoint--contained-target (checkpoint path)
  "Return resolved PATH when CHECKPOINT's root contains it, otherwise nil.

Containment is the whole question this answers.  Nothing is signalled, because
the caller decides what an outside path means: a declared write target is a
recorded coverage limitation, while an internal entry that must round-trip
remains a hard error."
  (let* ((root (che-checkpoint-workspace-root checkpoint))
         (root (and root (file-name-as-directory (file-truename root))))
         (target (che-checkpoint--resolved-target path)))
    (and root
         (string-prefix-p root (file-name-as-directory target))
         target)))

(defun che-checkpoint--relative-path (checkpoint path)
  "Return PATH relative to CHECKPOINT workspace after containment checks."
  (che-checkpoint--assert-workspace-identity checkpoint)
  (let ((target (che-checkpoint--contained-target checkpoint path)))
    (unless target
      (signal 'che-checkpoint-workspace-mismatch
              (list (expand-file-name path)
                    (che-checkpoint-workspace-root checkpoint))))
    (file-relative-name target (che-checkpoint-workspace-root checkpoint))))

(defun che-checkpoint-note-unowned-paths (checkpoint paths)
  "Record declared write targets PATHS as coverage limitations.

A declared write outside the workspace root is an effect this checkpoint cannot
restore or attribute.  Recording it keeps the gap in the record instead of
trading the model's task for a capability the checkpoint never had."
  (dolist (path paths)
    (che-checkpoint-add-limitation
     checkpoint 'unowned-write
     (file-name-as-directory (che-checkpoint--resolved-target path))))
  checkpoint)

(defun che-checkpoint--partition-paths (checkpoint paths)
  "Return (OWNED . UNOWNED) declared PATHS relative to CHECKPOINT's root."
  (let (owned unowned)
    (dolist (path (delete-dups paths))
      (if (che-checkpoint--contained-target checkpoint path)
          (push path owned)
          (push path unowned)))
    (cons (nreverse owned) (nreverse unowned))))

(defun che-checkpoint--absolute-path (checkpoint entry)
  "Return absolute path for checkpoint file ENTRY."
  (let* ((relative (che-checkpoint-file-path entry))
         (root (che-checkpoint-workspace-root checkpoint))
         (path (and (stringp relative)
                    root
                    (expand-file-name relative root))))
    (unless (and path
                 (not (file-name-absolute-p relative))
                 (equal relative
                        (che-checkpoint--relative-path checkpoint path)))
      (signal 'che-checkpoint-workspace-mismatch
              (list relative root)))
    path))

(defun che-checkpoint--snapshot-name (relative-path)
  "Return stable snapshot file name for RELATIVE-PATH."
  (secure-hash 'sha256 relative-path))

(defun che-checkpoint--file-to-json (entry)
  "Return JSON-friendly data for file ENTRY."
  `((path . ,(che-checkpoint-file-path entry))
    (status . ,(symbol-name (che-checkpoint-file-status entry)))
    (originalKind . ,(symbol-name (che-checkpoint-file-original-kind entry)))
    (originalDigest . ,(che-checkpoint-file-original-digest entry))
    (originalMode . ,(che-checkpoint-file-original-mode entry))
    (originalLink . ,(che-checkpoint-file-original-link entry))
    (snapshot . ,(che-checkpoint-file-snapshot entry))
    (postKind . ,(and (che-checkpoint-file-post-kind entry)
                      (symbol-name (che-checkpoint-file-post-kind entry))))
    (postDigest . ,(che-checkpoint-file-post-digest entry))
    (capturedAt . ,(che-checkpoint-file-captured-at entry))
    (updatedAt . ,(che-checkpoint-file-updated-at entry))))

(defun che-checkpoint--file-from-json (data)
  "Return a checkpoint file entry decoded from DATA."
  (unless (che-checkpoint--record-shape-p
           data che-checkpoint--file-fields)
    (signal 'che-checkpoint-invalid
            '("checkpoint file record does not match the current contract")))
  (che-checkpoint-file-create
     :path (alist-get 'path data)
     :status (che-checkpoint--symbol (alist-get 'status data) 'captured)
     :original-kind (che-checkpoint--symbol
                     (alist-get 'originalKind data) 'absent)
     :original-digest (alist-get 'originalDigest data)
     :original-mode (alist-get 'originalMode data)
     :original-link (alist-get 'originalLink data)
     :snapshot (alist-get 'snapshot data)
     :post-kind (che-checkpoint--symbol (alist-get 'postKind data) nil)
     :post-digest (alist-get 'postDigest data)
     :captured-at (alist-get 'capturedAt data)
     :updated-at (alist-get 'updatedAt data)))

(defun che-checkpoint--to-json (checkpoint)
  "Return JSON-friendly data for CHECKPOINT."
  `((id . ,(che-checkpoint-id checkpoint))
    (sessionId . ,(che-checkpoint-session-id checkpoint))
    (turnId . ,(che-checkpoint-turn-id checkpoint))
    (reason . ,(symbol-name (che-checkpoint-reason checkpoint)))
    (status . ,(symbol-name (che-checkpoint-status checkpoint)))
    (createdAt . ,(che-checkpoint-created-at checkpoint))
    (updatedAt . ,(che-checkpoint-updated-at checkpoint))
    (conversationHeadId . ,(che-checkpoint-conversation-head-id checkpoint))
    (workspaceId . ,(che-checkpoint-workspace-id checkpoint))
    (workspaceKind . ,(symbol-name
                       (che-checkpoint-workspace-kind checkpoint)))
    (workspaceRoot . ,(che-checkpoint-workspace-root checkpoint))
    (gitHead . ,(che-checkpoint-git-head checkpoint))
    (gitStatus . ,(che-checkpoint-git-status checkpoint))
    (files . ,(mapcar #'che-checkpoint--file-to-json
                      (che-checkpoint-files checkpoint)))
    (boundaries . ,(che-checkpoint-boundaries checkpoint))
    (limitations . ,(che-checkpoint-limitations checkpoint))
    (rollbacks . ,(che-checkpoint-rollbacks checkpoint))
    (metadata . ,(che-checkpoint-metadata checkpoint))))

(defun che-checkpoint--from-json (data)
  "Return a checkpoint decoded from DATA."
  (unless (che-checkpoint--record-shape-p data che-checkpoint--fields)
    (signal 'che-checkpoint-invalid
            '("checkpoint record does not match the current contract")))
  (che-checkpoint-create-record
     :id (alist-get 'id data)
     :session-id (alist-get 'sessionId data)
     :turn-id (alist-get 'turnId data)
     :reason (che-checkpoint--symbol (alist-get 'reason data) 'user-turn)
     :status (che-checkpoint--symbol (alist-get 'status data) 'active)
     :created-at (alist-get 'createdAt data)
     :updated-at (alist-get 'updatedAt data)
     :conversation-head-id (alist-get 'conversationHeadId data)
     :workspace-id (alist-get 'workspaceId data)
     :workspace-kind (che-checkpoint--symbol
                      (alist-get 'workspaceKind data) 'checkout)
     :workspace-root (alist-get 'workspaceRoot data)
     :git-head (alist-get 'gitHead data)
     :git-status (alist-get 'gitStatus data)
     :files (mapcar #'che-checkpoint--file-from-json
                    (alist-get 'files data))
     :boundaries (alist-get 'boundaries data)
     :limitations (alist-get 'limitations data)
     :rollbacks (alist-get 'rollbacks data)
     :metadata (alist-get 'metadata data)))

(defun che-checkpoint-save (checkpoint)
  "Atomically persist CHECKPOINT and return it."
  (setf (che-checkpoint-updated-at checkpoint)
        (che-checkpoint--timestamp-ms))
  (let* ((target (che-checkpoint--record-file checkpoint))
         (directory (file-name-directory target)))
    (make-directory directory t)
    (let ((temp (make-temp-file (expand-file-name ".checkpoint-" directory))))
      (unwind-protect
          (progn
            (with-temp-file temp
              (insert (json-encode (che-checkpoint--to-json checkpoint))))
            (rename-file temp target t))
        (when (file-exists-p temp)
          (delete-file temp)))))
  (puthash (che-checkpoint-id checkpoint)
           checkpoint che-checkpoint--registry)
  checkpoint)

(defun che-checkpoint--maybe-save (checkpoint)
  "Persist CHECKPOINT when automatic saving is enabled."
  (when che-checkpoint-auto-save
    (che-checkpoint-save checkpoint))
  checkpoint)

(defun che-checkpoint-load-file (file)
  "Load one checkpoint JSON FILE."
  (let* ((json-array-type 'list)
         (data (with-temp-buffer
                 (insert-file-contents file)
                 (json-read-from-string (buffer-string))))
         (checkpoint (che-checkpoint--from-json data)))
    (puthash (che-checkpoint-id checkpoint)
             checkpoint che-checkpoint--registry)
    checkpoint))

(defun che-checkpoint-list (&optional session-id)
  "Return checkpoints, optionally limited to SESSION-ID, newest first."
  (let* ((root (if session-id
                   (expand-file-name (concat session-id "/")
                                     che-checkpoint-directory)
                 che-checkpoint-directory))
         checkpoints)
    (when (file-directory-p root)
      (dolist (file (directory-files-recursively
                     root "\\`checkpoint\\.json\\'"))
        (condition-case nil
            (push (che-checkpoint-load-file file) checkpoints)
          (error nil))))
    (sort (delete-dups checkpoints)
          (lambda (left right)
            (> (or (che-checkpoint-created-at left) 0)
               (or (che-checkpoint-created-at right) 0))))))

(defun che-checkpoint-get (id &optional session-id)
  "Return checkpoint ID, loading SESSION-ID records when needed."
  (or (gethash id che-checkpoint--registry)
      (seq-find (lambda (checkpoint)
                  (equal (che-checkpoint-id checkpoint) id))
                (che-checkpoint-list session-id))))

(defun che-checkpoint--event (checkpoint type &optional extra)
  "Publish TYPE for CHECKPOINT with bounded EXTRA payload entries."
  (che-event-emit
   type
   :session-id (che-checkpoint-session-id checkpoint)
   :turn-id (che-checkpoint-turn-id checkpoint)
   :source 'checkpoint
   :payload
   (append
    (list (cons 'checkpoint_id (che-checkpoint-id checkpoint))
          (cons 'reason (symbol-name (che-checkpoint-reason checkpoint)))
          (cons 'status (symbol-name (che-checkpoint-status checkpoint)))
          (cons 'owned_files
                (seq-count
                 (lambda (entry)
                   (eq (che-checkpoint-file-status entry) 'owned))
                 (che-checkpoint-files checkpoint))))
    extra)))

(cl-defun che-checkpoint-create
    (session &key turn-id (reason 'user-turn) metadata)
  "Create and persist a checkpoint for SESSION before TURN-ID."
  (unless (che-session-p session)
    (signal 'che-checkpoint-invalid (list "session" session)))
  (let* ((workspace (che-checkpoint--workspace-identity session))
         (root (plist-get workspace :root))
         (git (che-checkpoint--git-observation root))
         (messages (che-session-messages session))
         (now (che-checkpoint--timestamp-ms))
         (checkpoint
          (che-checkpoint-create-record
           :id (che-checkpoint-new-id)
           :session-id (che-session-id session)
           :turn-id turn-id
           :reason reason
           :created-at now
           :updated-at now
           :conversation-head-id
           (and messages (che-message-id (car (last messages))))
           :workspace-id (plist-get workspace :id)
           :workspace-kind (plist-get workspace :kind)
           :workspace-root root
           :git-head (car git)
           :git-status (cadr git)
           :metadata metadata)))
    (che-checkpoint-save checkpoint)
    (let ((ids (append
                (or (che-session-metadata-get session 'checkpoint-ids) nil)
                nil)))
      (unless (member (che-checkpoint-id checkpoint) ids)
        (setq ids (append ids (list (che-checkpoint-id checkpoint)))))
      (che-session-metadata-set session 'checkpoint-ids ids)
      (che-session-metadata-set session 'latest-checkpoint-id
                                 (che-checkpoint-id checkpoint)))
    (che-session-save-state session)
    (che-checkpoint--event checkpoint 'checkpoint-created)
    checkpoint))

(defun che-checkpoint-for-turn (session turn-id)
  "Return SESSION checkpoint for TURN-ID, or its latest checkpoint."
  (let* ((session-id (che-session-id session))
         (checkpoints (che-checkpoint-list session-id)))
    (or (seq-find (lambda (checkpoint)
                    (equal (che-checkpoint-turn-id checkpoint) turn-id))
                  checkpoints)
        (when (null turn-id)
          (when-let* ((id (che-session-metadata-get
                           session 'latest-checkpoint-id)))
            (che-checkpoint-get id session-id))))))

(defun che-checkpoint--find-file (checkpoint relative-path)
  "Return CHECKPOINT file entry for RELATIVE-PATH."
  (seq-find (lambda (entry)
              (equal (che-checkpoint-file-path entry) relative-path))
            (che-checkpoint-files checkpoint)))

(defun che-checkpoint-capture-path (checkpoint path)
  "Capture PATH before its first direct write in CHECKPOINT."
  (let* ((relative (che-checkpoint--relative-path checkpoint path))
         (existing (che-checkpoint--find-file checkpoint relative)))
    (when (and existing
               (eq (che-checkpoint-file-status existing) 'owned)
               (not (che-checkpoint--current-matches-post-p
                     existing (che-checkpoint--path-state path))))
      (signal 'che-checkpoint-external-drift (list relative)))
    (or existing
        (let* ((state (che-checkpoint--path-state path))
               (kind (plist-get state :kind))
               (snapshot-name
                (and (eq kind 'file)
                     (che-checkpoint--snapshot-name relative)))
               (entry
                (che-checkpoint-file-create
                 :path relative
                 :status 'captured
                 :original-kind kind
                 :original-digest (plist-get state :digest)
                 :original-mode (plist-get state :mode)
                 :original-link (plist-get state :link)
                 :snapshot snapshot-name
                 :captured-at (che-checkpoint--timestamp-ms))))
          (when snapshot-name
            (let ((snapshot (expand-file-name
                             snapshot-name
                             (che-checkpoint--snapshot-directory checkpoint))))
              (make-directory (file-name-directory snapshot) t)
              (copy-file path snapshot t t t)))
          (setf (che-checkpoint-files checkpoint)
                (append (che-checkpoint-files checkpoint) (list entry)))
          (che-checkpoint--maybe-save checkpoint)
          (che-checkpoint--event
           checkpoint 'checkpoint-file-captured
           (list (cons 'path relative) (cons 'original_kind kind)))
          entry))))

(defun che-checkpoint-capture-paths (checkpoint paths)
  "Capture every PATH in CHECKPOINT before execution."
  (mapcar (lambda (path)
            (che-checkpoint-capture-path checkpoint path))
          (delete-dups paths)))

(defun che-checkpoint--write-tool-p (tool-id)
  "Return non-nil when TOOL-ID has precise direct file targets."
  (memq tool-id '(files_write files_replace apply_patch
                  process_run process_pipeline)))

(defun che-checkpoint--opaque-tool-p (tool-id)
  "Return non-nil when TOOL-ID may change files without precise targets."
  (memq tool-id '(background_task_start workflow_execute
                  subagent_start subagent_external_start)))

(defun che-checkpoint--call-tool-id (call)
  "Return CALL's tool ID symbol."
  (che-checkpoint--symbol (plist-get call :name)))

(defun che-checkpoint--call-arguments (call)
  "Return CALL arguments as an alist."
  (let ((arguments (plist-get call :arguments)))
    (cond ((hash-table-p arguments)
           (let (alist)
             (maphash (lambda (key value)
                        (push (cons (format "%s" key) value) alist))
                      arguments)
             (nreverse alist)))
          ((listp arguments) arguments)
          (t nil))))

(defun che-checkpoint--call-target-paths (tool-id call)
  "Return precise write targets for TOOL-ID and CALL."
  (if (memq tool-id '(process_run process_pipeline))
      (progn
        (unless (require 'che-tool-process nil t)
          (error "Typed process tools are unavailable for checkpoint capture"))
        (che-tool-process-call-write-paths call))
    (che-files--tool-target-paths
     tool-id (che-checkpoint--call-arguments call))))

(defun che-checkpoint-add-limitation (checkpoint kind &optional detail)
  "Record coverage limitation KIND and bounded DETAIL on CHECKPOINT."
  (let* ((short-detail
          (and detail
               (truncate-string-to-width
                (format "%s" detail) 512 nil nil t)))
         (entry
          `((kind . ,(symbol-name kind))
            (detail . ,short-detail)
            (timestamp . ,(che-checkpoint--timestamp-ms)))))
    (unless (seq-some
             (lambda (existing)
               (and (equal (alist-get 'kind existing) (symbol-name kind))
                    (equal (alist-get 'detail existing) short-detail)))
             (che-checkpoint-limitations checkpoint))
      (setf (che-checkpoint-limitations checkpoint)
            (append (che-checkpoint-limitations checkpoint) (list entry)))
      (che-checkpoint--maybe-save checkpoint))
    checkpoint))

(defun che-checkpoint-before-tool (session turn-id call)
  "Capture precise targets for CALL before it executes in SESSION TURN-ID."
  (when-let* ((checkpoint (che-checkpoint-for-turn session turn-id)))
    (let ((tool-id (che-checkpoint--call-tool-id call)))
      (cond
       ((che-checkpoint--write-tool-p tool-id)
        (unless (require 'che-files nil t)
          (error "File tools are unavailable for checkpoint capture"))
        (let* ((paths (che-checkpoint--call-target-paths tool-id call))
               (parts (and paths
                           (che-checkpoint--partition-paths checkpoint paths)))
               (owned (car parts))
               (unowned (cdr parts)))
          (unless (or paths (memq tool-id '(process_run process_pipeline)))
            (error "Checkpoint could not resolve targets for %s" tool-id))
          (when owned
            (che-checkpoint-capture-paths checkpoint owned))
          (when unowned
            (che-checkpoint-note-unowned-paths checkpoint unowned))))
       ((che-checkpoint--opaque-tool-p tool-id)
        (che-checkpoint-add-limitation
         checkpoint 'opaque-execution
         (format "%s may modify paths outside direct file ownership" tool-id))))
      checkpoint)))

(defun che-checkpoint--patch-rename-pairs (checkpoint tool-id arguments)
  "Return collapsed relative rename pairs for TOOL-ID and ARGUMENTS.
Each result is (ORIGINAL . FINAL) inside CHECKPOINT's workspace."
  (when (eq tool-id 'apply_patch)
    (when-let ((patch-text (cdr (assoc "patch" arguments))))
      (let ((origins (make-hash-table :test 'equal)))
        (dolist (operation (che-files--parse-apply-patch patch-text))
          (when-let* ((source (plist-get operation :path))
                      (target (plist-get operation :move-to)))
            (let* ((source-relative
                    (che-checkpoint--relative-path
                     checkpoint
                     (expand-file-name
                      source (che-checkpoint-workspace-root checkpoint))))
                   (target-relative
                    (che-checkpoint--relative-path
                     checkpoint
                     (expand-file-name
                      target (che-checkpoint-workspace-root checkpoint))))
                   (origin (or (gethash source-relative origins)
                               source-relative)))
              (remhash source-relative origins)
              (puthash target-relative origin origins))))
        (let (pairs)
          (maphash (lambda (target origin)
                     (push (cons origin target) pairs))
                   origins)
          (sort pairs (lambda (left right) (string< (cdr left) (cdr right)))))))))

(defun che-checkpoint--changed-operation (entry)
  "Return the net changed-file operation for checkpoint file ENTRY."
  (let ((original-kind (che-checkpoint-file-original-kind entry))
        (post-kind (che-checkpoint-file-post-kind entry)))
    (cond
     ((and (eq original-kind post-kind)
           (equal (che-checkpoint-file-original-digest entry)
                  (che-checkpoint-file-post-digest entry)))
      nil)
     ((and (eq original-kind 'absent) (not (eq post-kind 'absent))) 'added)
     ((and (not (eq original-kind 'absent)) (eq post-kind 'absent)) 'deleted)
     (t 'modified))))

(defun che-checkpoint--changed-file-fact
    (checkpoint entry operation &optional rename-from)
  "Return one changed-file fact for CHECKPOINT ENTRY and OPERATION."
  (let ((relative (che-checkpoint-file-path entry)))
    (list :path relative
          :canonical-path
          (expand-file-name relative (che-checkpoint-workspace-root checkpoint))
          :operation operation
          :turn-id (che-checkpoint-turn-id checkpoint)
          :updated-at (or (che-checkpoint-file-updated-at entry)
                          (che-checkpoint--timestamp-ms))
          :rename-from rename-from)))

(defun che-checkpoint--successful-change-facts
    (checkpoint paths rename-pairs)
  "Return successful changed-file facts for CHECKPOINT PATHS and RENAME-PAIRS."
  (let ((relative-paths
         (mapcar (lambda (path)
                   (che-checkpoint--relative-path checkpoint path))
                 paths))
        rename-targets
        rename-sources
        facts)
    (dolist (pair rename-pairs)
      (let* ((source (car pair))
             (target (cdr pair))
             (source-entry (che-checkpoint--find-file checkpoint source))
             (target-entry (che-checkpoint--find-file checkpoint target)))
        (when (and source-entry target-entry
                   (not (eq (che-checkpoint-file-original-kind source-entry)
                            'absent))
                   (not (eq (che-checkpoint-file-post-kind target-entry)
                            'absent)))
          (push target rename-targets)
          (when (eq (che-checkpoint-file-post-kind source-entry) 'absent)
            (push source rename-sources))
          (push (che-checkpoint--changed-file-fact
                 checkpoint target-entry 'renamed source)
                facts))))
    (dolist (relative relative-paths)
      (unless (or (member relative rename-targets)
                  (member relative rename-sources))
        (when-let* ((entry (che-checkpoint--find-file checkpoint relative))
                    (operation (che-checkpoint--changed-operation entry)))
          (push (che-checkpoint--changed-file-fact
                 checkpoint entry operation)
                facts))))
    (nreverse facts)))

(defun che-checkpoint-tool-change-status (session turn-id call)
  "Return the observable direct-file change status for CALL.
The result is `changed', `unchanged', or `untracked'.  Comparison is against
each target's state immediately before this tool, rather than the checkpoint's
original state, so a repeated no-op write cannot masquerade as new progress."
  (if-let* ((checkpoint (che-checkpoint-for-turn session turn-id))
            (tool-id (che-checkpoint--call-tool-id call))
            ((che-checkpoint--write-tool-p tool-id)))
      (let* ((declared (che-checkpoint--call-target-paths tool-id call))
             (parts (and declared
                         (che-checkpoint--partition-paths checkpoint declared)))
             (paths (car parts))
             changed)
        (unless (or declared (memq tool-id '(process_run process_pipeline)))
          (error "Checkpoint could not resolve targets for %s" tool-id))
        (when (cdr parts)
          (che-checkpoint-note-unowned-paths checkpoint (cdr parts)))
        (if (null paths)
            'untracked
          (dolist (path paths)
            (let* ((relative (che-checkpoint--relative-path checkpoint path))
                   (entry (che-checkpoint--find-file checkpoint relative))
                   (state (che-checkpoint--path-state path))
                   (owned (and entry
                               (eq (che-checkpoint-file-status entry) 'owned)))
                   (prior-kind
                    (and entry
                         (if owned
                             (che-checkpoint-file-post-kind entry)
                           (che-checkpoint-file-original-kind entry))))
                   (prior-digest
                    (and entry
                         (if owned
                             (che-checkpoint-file-post-digest entry)
                           (che-checkpoint-file-original-digest entry)))))
              (unless entry
                (error "Checkpoint target was not captured before write: %s"
                       relative))
              (unless (and (eq prior-kind (plist-get state :kind))
                           (equal prior-digest (plist-get state :digest)))
                (setq changed t))))
          (if changed 'changed 'unchanged)))
    'untracked))

(defun che-checkpoint-complete-tool (session turn-id call)
  "Mark successfully written CALL targets as owned in SESSION TURN-ID."
  (when-let* ((checkpoint (che-checkpoint-for-turn session turn-id)))
    (let* ((tool-id (che-checkpoint--call-tool-id call))
           (arguments (che-checkpoint--call-arguments call)))
      (when (che-checkpoint--write-tool-p tool-id)
        (let* ((declared (che-checkpoint--call-target-paths tool-id call))
               (paths (car (che-checkpoint--partition-paths
                            checkpoint declared)))
               (rename-pairs
                (che-checkpoint--patch-rename-pairs
                 checkpoint tool-id arguments)))
          (when paths
            (che-checkpoint-complete-paths checkpoint paths)
            (che-changed-files-record-success
             session
             (che-checkpoint-id checkpoint)
             (che-checkpoint--successful-change-facts
              checkpoint paths rename-pairs)
             (mapcar (lambda (path)
                       (che-checkpoint--relative-path checkpoint path))
                     paths)))))
      checkpoint)))

(defun che-checkpoint-complete-paths (checkpoint paths)
  "Mark successfully written PATHS as owned by CHECKPOINT."
  (dolist (path paths)
    (let* ((relative (che-checkpoint--relative-path checkpoint path))
           (entry (che-checkpoint--find-file checkpoint relative))
           (state (che-checkpoint--path-state path)))
      (unless entry
        (error "Checkpoint target was not captured before write: %s"
               relative))
      (setf (che-checkpoint-file-status entry) 'owned
            (che-checkpoint-file-post-kind entry) (plist-get state :kind)
            (che-checkpoint-file-post-digest entry) (plist-get state :digest)
            (che-checkpoint-file-updated-at entry)
            (che-checkpoint--timestamp-ms))))
  (che-checkpoint--maybe-save checkpoint)
  (che-checkpoint--event checkpoint 'checkpoint-updated)
  checkpoint)

(defun che-checkpoint-add-boundary (checkpoint type event)
  "Append lifecycle boundary TYPE from EVENT to CHECKPOINT."
  (let ((entry
         (delq nil
               (list (cons 'type (symbol-name type))
                     (cons 'eventId (che-event-id event))
                     (cons 'taskId (che-event-task-id event))
                     (cons 'timestamp (che-event-timestamp-ms event))))))
    (setf (che-checkpoint-boundaries checkpoint)
          (append (che-checkpoint-boundaries checkpoint) (list entry)))
    (che-checkpoint--maybe-save checkpoint)
    checkpoint))

(defun che-checkpoint-observe-event (event)
  "Attach relevant lifecycle EVENT boundaries to the current checkpoint."
  (when (memq (che-event-type event)
              '(permission-requested task-ended turn-failed))
    (when-let* ((session-id (che-event-session-id event))
                (session (or (che-event-live-session event)
                             (che-session-get session-id)))
                (checkpoint (che-checkpoint-for-turn
                             session (che-event-turn-id event))))
      (che-checkpoint-add-boundary
       checkpoint (pcase (che-event-type event)
                    ('permission-requested 'waiting-approval)
                    ('task-ended 'external-completion)
                    (_ 'interruption))
       event))))

(defun che-checkpoint-install ()
  "Install checkpoint lifecycle observation once."
  (che-event-add-observer #'che-checkpoint-observe-event))

(defun che-checkpoint--current-matches-post-p (entry state)
  "Return non-nil when ENTRY post-state equals current STATE."
  (and (eq (che-checkpoint-file-post-kind entry)
           (plist-get state :kind))
       (equal (che-checkpoint-file-post-digest entry)
              (plist-get state :digest))))

(defun che-checkpoint--restore-entry (checkpoint entry)
  "Restore owned ENTRY from CHECKPOINT."
  (let* ((path (che-checkpoint--absolute-path checkpoint entry))
         (kind (che-checkpoint-file-original-kind entry)))
    (when (or (file-exists-p path) (file-symlink-p path))
      (if (file-directory-p path)
          (signal 'che-checkpoint-invalid
                  (list "refusing to replace directory" path))
        (delete-file path)))
    (pcase kind
      ('absent nil)
      ('file
       (let ((snapshot
              (expand-file-name
               (che-checkpoint-file-snapshot entry)
               (che-checkpoint--snapshot-directory checkpoint))))
         (unless (file-regular-p snapshot)
           (signal 'che-checkpoint-invalid
                   (list "missing checkpoint snapshot" snapshot)))
         (make-directory (file-name-directory path) t)
         (copy-file snapshot path t t t)
         (when (che-checkpoint-file-original-mode entry)
           (set-file-modes path (che-checkpoint-file-original-mode entry)))))
      ('symlink
       (make-directory (file-name-directory path) t)
       (make-symbolic-link (che-checkpoint-file-original-link entry)
                           path))
      (_ (signal 'che-checkpoint-invalid (list "original kind" kind))))
    path))

(defun che-checkpoint--original-restored-p (checkpoint entry)
  "Return non-nil when ENTRY original state is restored in CHECKPOINT."
  (let ((state (che-checkpoint--path-state
                (che-checkpoint--absolute-path checkpoint entry))))
    (and (eq (che-checkpoint-file-original-kind entry)
             (plist-get state :kind))
         (equal (che-checkpoint-file-original-digest entry)
                (plist-get state :digest))
         (or (not (eq (che-checkpoint-file-original-kind entry) 'file))
             (= (che-checkpoint-file-original-mode entry)
                (plist-get state :mode))))))

(defun che-checkpoint--record-rollback
    (checkpoint scope status &optional details)
  "Record CHECKPOINT rollback SCOPE, STATUS and DETAILS."
  (let ((entry
         `((scope . ,(symbol-name scope))
           (status . ,(symbol-name status))
           (timestamp . ,(che-checkpoint--timestamp-ms))
           (details . ,details))))
    (setf (che-checkpoint-rollbacks checkpoint)
          (append (che-checkpoint-rollbacks checkpoint) (list entry)))
    (when (eq status 'completed)
      (setf (che-checkpoint-status checkpoint) 'rolled-back))
    (che-checkpoint--maybe-save checkpoint)
    (che-checkpoint--event
     checkpoint 'checkpoint-rolled-back
     (list (cons 'scope (symbol-name scope))
           (cons 'rollback_status (symbol-name status))))
    entry))

(defun che-checkpoint-rollback-code (checkpoint &optional force)
  "Restore CHECKPOINT owned files, refusing drift unless FORCE is non-nil."
  (che-checkpoint--assert-workspace-identity checkpoint)
  (let ((root (che-checkpoint-workspace-root checkpoint))
        (owned (seq-filter
                (lambda (entry)
                  (eq (che-checkpoint-file-status entry) 'owned))
                (che-checkpoint-files checkpoint)))
        drift)
    (unless (and root (file-directory-p root))
      (signal 'che-checkpoint-workspace-mismatch (list root)))
    (dolist (entry owned)
      (let* ((path (che-checkpoint--absolute-path checkpoint entry))
             (state (che-checkpoint--path-state path)))
        (unless (or (che-checkpoint--current-matches-post-p entry state)
                    (che-checkpoint--original-restored-p checkpoint entry))
          (push (che-checkpoint-file-path entry) drift))))
    (when (and drift (not force))
      (che-checkpoint--record-rollback
       checkpoint 'code 'refused
       `((externalDrift . ,(nreverse drift))))
      (signal 'che-checkpoint-external-drift (list (nreverse drift))))
    (dolist (entry owned)
      (che-checkpoint--restore-entry checkpoint entry))
    (let ((failed
           (delq nil
                 (mapcar
                  (lambda (entry)
                    (unless (che-checkpoint--original-restored-p
                             checkpoint entry)
                      (che-checkpoint-file-path entry)))
                  owned))))
      (when failed
        (che-checkpoint--record-rollback
         checkpoint 'code 'failed `((verificationFailed . ,failed)))
        (signal 'che-checkpoint-invalid
                (list "rollback verification failed" failed))))
    (che-checkpoint--record-rollback
     checkpoint 'code 'completed
     `((restoredFiles . ,(length owned))
       (forced . ,(and force t))))
    (let ((session (che-session-get (che-checkpoint-session-id checkpoint))))
      (unless session
        (signal 'che-checkpoint-invalid
                (list "checkpoint session is unavailable"
                      (che-checkpoint-session-id checkpoint))))
      (che-changed-files-rollback-evidence
       session (che-checkpoint-id checkpoint)))
    (list :checkpoint-id (che-checkpoint-id checkpoint)
          :scope 'code
          :restored-files (length owned)
          :forced (and force t)
          :limitations (che-checkpoint-limitations checkpoint))))

(defun che-checkpoint-rollback-conversation (checkpoint session)
  "Create a conversation branch of SESSION at CHECKPOINT."
  (unless (equal (che-checkpoint-session-id checkpoint)
                 (che-session-id session))
    (signal 'che-checkpoint-invalid
            (list "checkpoint session mismatch")))
  (let ((branch
         (che-session-create-branch
          session
          (che-checkpoint-conversation-head-id checkpoint)
          (format "%s / recovery" (che-session-display-name session))
          `((rollback-checkpoint-id . ,(che-checkpoint-id checkpoint))))))
    (che-checkpoint--record-rollback
     checkpoint 'conversation 'completed
     `((branchSessionId . ,(che-session-id branch))))
    branch))

(defun che-checkpoint-rollback-both (checkpoint session &optional force)
  "Roll back CHECKPOINT code, then create a SESSION conversation branch."
  (let ((code-result (che-checkpoint-rollback-code checkpoint force))
        (branch (che-checkpoint-rollback-conversation checkpoint session)))
    (list :checkpoint-id (che-checkpoint-id checkpoint)
          :scope 'both
          :code code-result
          :branch branch)))

(provide 'che-checkpoint)
;;; che-checkpoint.el ends here
