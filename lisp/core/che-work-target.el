;;; che-work-target.el --- Session work-target topology -*- lexical-binding: t; -*-

;; Copyright (C) 2026 che contributors
;; License: 1PL (One Public License) - https://license.pub/1pl/

;;; Commentary:

;; A session root is an instruction anchor and a working directory is where
;; relative operations run.  Neither one proves which external source trees a
;; session is allowed to treat as work.  This module owns that third concept as
;; a bounded, durable registry.  Detection is read-only; registration grants no
;; filesystem authority.

;;; Code:

(require 'cl-lib)
(require 'json)
(require 'seq)
(require 'subr-x)
(require 'che-project)
(require 'che-session)
(require 'che-session-wire)
(require 'che-task)
(require 'che-work-plan)
(require 'che-workspace)

(defconst che-work-target-max-targets 64
  "Maximum registered work targets in one session.")

(defconst che-work-target-discovery-max-depth 2
  "Maximum directory depth inspected by bounded target discovery.")

(defconst che-work-target-discovery-max-directories 256
  "Maximum directories inspected by one discovery pass.")

(defconst che-work-target-marker-files
  '("Cargo.toml" "build.zig" "go.mod" "package.json" "pyproject.toml"
    "pom.xml" "build.gradle" "settings.gradle" "deps.edn" "project.clj"
    "CMakeLists.txt" "Makefile" "Gemfile" "composer.json" "mix.exs")
  "Direct child files recognized as project evidence.")

(defvar che-work-target-before-change-functions nil
  "Functions run before a work-target registry change is persisted.
Each function receives SESSION, EVENT and PAYLOAD.  An error aborts the change,
so runtime owners can persist a matching safe-boundary transition first.")

(defconst che-work-target--durable-fields
  '("id" "revision" "name" "root" "kind" "confidence" "vcsId" "vcsRoot"
    "evidence" "instructionRoots" "detectedAt" "updatedAt")
  "Exact fields accepted by a durable work-target record.")

(define-error 'che-work-target-error "Invalid work target")
(define-error 'che-work-target-not-found "Work target not found"
  'che-work-target-error)
(define-error 'che-work-target-ambiguous "Work target reference is ambiguous"
  'che-work-target-error)
(define-error 'che-work-target-in-use "Work target is in use"
  'che-work-target-error)
(define-error 'che-work-target-path-missing "Work target path is missing"
  'che-work-target-error)

(cl-defstruct
  (che-work-target
     (:constructor che-work-target-create-record)
     (:copier nil))
  id revision name root kind confidence vcs-id vcs-root
  evidence instruction-roots detected-at updated-at)

(defun che-work-target--stored-value (data key)
  "Return KEY from durable alist DATA."
  (or (cdr (assq key data))
      (cdr (assoc (symbol-name key) data))))

(defun che-work-target--current-record-p (data)
  "Return non-nil when DATA has exactly the current durable fields."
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
                (sort (copy-sequence che-work-target--durable-fields)
                      #'string<)))))

(defun che-work-target-canonical-directory (directory)
  "Return DIRECTORY as an existing canonical directory."
  (unless (and (stringp directory) (not (string-blank-p directory)))
    (signal 'che-work-target-error '("directory is empty")))
  (let ((expanded (expand-file-name directory)))
    (unless (file-directory-p expanded)
      (signal 'che-work-target-error
              (list (format "directory does not exist: %s" directory))))
    (file-name-as-directory (file-truename expanded))))

(defun che-work-target--direct-markers (directory)
  "Return recognized marker files directly inside DIRECTORY."
  (seq-filter #'file-regular-p
              (mapcar (lambda (name) (expand-file-name name directory))
                      che-work-target-marker-files)))

(defun che-work-target--git-root (directory)
  "Return the nearest canonical Git root containing DIRECTORY, or nil."
  (when-let* ((root (locate-dominating-file directory ".git")))
    (file-name-as-directory (file-truename root))))

(defun che-work-target--instruction-roots (root)
  "Return canonical instruction sources currently scoped to ROOT."
  (when-let* ((graph (che-project-instruction-graph root)))
    (vconcat
     (mapcar #'file-truename (plist-get graph :source-files)))))

(defun che-work-target--target-id (root)
  "Return a stable local target identity for canonical ROOT."
  (concat "target-" (substring (secure-hash 'sha256 root) 0 20)))

(defun che-work-target--display-name (root)
  "Return a bounded default display name for ROOT."
  (let ((name (file-name-nondirectory (directory-file-name root))))
    (truncate-string-to-width (if (string-empty-p name) root name) 120 nil nil t)))

(defun che-work-target-detect-directory (directory)
  "Return a read-only work-target candidate detected from DIRECTORY.

Direct project markers preserve an explicit nested boundary.  Without one,
the nearest Git root is the canonical target.  A directory with neither form
of evidence remains an explicit source-tree candidate; detection alone never
registers it or grants write authority."
  (let* ((requested (che-work-target-canonical-directory directory))
         (markers (che-work-target--direct-markers requested))
         (git-root (che-work-target--git-root requested))
         (root (if markers requested (or git-root requested)))
         (root-markers (che-work-target--direct-markers root))
         (direct-git (file-exists-p (expand-file-name ".git" root)))
         (kind (cond (direct-git 'repository)
                     (root-markers 'project)
                     (git-root 'repository)
                     (t 'source-tree)))
         (confidence (cond (direct-git 100)
                           (root-markers 90)
                           (git-root 80)
                           (t 50)))
         (vcs-id (and git-root
                      (secure-hash 'sha256 (concat "git:" git-root))))
         (now (round (* 1000 (float-time))))
         (evidence
          (append
           (list `((type . "explicit-directory") (path . ,requested)))
           (and git-root
                (list `((type . "vcs") (kind . "git")
                        (path . ,(expand-file-name ".git" git-root)))))
           (mapcar (lambda (path)
                     `((type . "marker") (path . ,path)))
                   root-markers))))
    (che-work-target-create-record
     :id (che-work-target--target-id root)
     :revision 1
     :name (che-work-target--display-name root)
     :root root
     :kind kind
     :confidence confidence
     :vcs-id vcs-id
     :vcs-root git-root
     :evidence evidence
     :instruction-roots (che-work-target--instruction-roots root)
     :detected-at now
     :updated-at now)))

(defun che-work-target-to-alist (target)
  "Return TARGET as a JSON-safe durable record."
  `((id . ,(che-work-target-id target))
    (revision . ,(che-work-target-revision target))
    (name . ,(che-work-target-name target))
    (root . ,(che-work-target-root target))
    (kind . ,(symbol-name (che-work-target-kind target)))
    (confidence . ,(che-work-target-confidence target))
    (vcsId . ,(che-work-target-vcs-id target))
    (vcsRoot . ,(che-work-target-vcs-root target))
    (evidence . ,(vconcat (che-work-target-evidence target)))
    (instructionRoots . ,(vconcat (che-work-target-instruction-roots target)))
    (detectedAt . ,(che-work-target-detected-at target))
    (updatedAt . ,(che-work-target-updated-at target))))

(defun che-work-target-from-alist (data)
  "Rebuild and validate one work target from durable DATA."
  (unless (che-work-target--current-record-p data)
    (signal 'che-work-target-error
            '("work-target record does not match the current contract")))
  (let* ((id (che-work-target--stored-value data 'id))
         (revision (che-work-target--stored-value data 'revision))
         (name (che-work-target--stored-value data 'name))
         (root (che-work-target--stored-value data 'root))
         (kind-name (che-work-target--stored-value data 'kind))
         (confidence (che-work-target--stored-value data 'confidence))
         (vcs-id (che-work-target--stored-value data 'vcsId))
         (vcs-root (che-work-target--stored-value data 'vcsRoot))
         (evidence (append (che-work-target--stored-value data 'evidence) nil))
         (instruction-roots
          (append (che-work-target--stored-value data 'instructionRoots) nil))
         (detected-at (che-work-target--stored-value data 'detectedAt))
         (updated-at (che-work-target--stored-value data 'updatedAt))
         (kind (and (stringp kind-name) (intern kind-name))))
    (unless (and (stringp id) (not (string-empty-p id))
                 (integerp revision) (> revision 0)
                 (stringp name) (not (string-blank-p name))
                 (<= (length name) 120)
                 (stringp root) (file-name-absolute-p root)
                 (equal root (file-name-as-directory
                              (expand-file-name root)))
                 (equal id (che-work-target--target-id root))
                 (memq kind '(repository project source-tree))
                 (integerp confidence) (<= 0 confidence 100)
                 (or (null vcs-id) (stringp vcs-id))
                 (or (null vcs-root) (stringp vcs-root))
                 (seq-every-p #'stringp instruction-roots)
                 (integerp detected-at) (integerp updated-at))
      (signal 'che-work-target-error '("invalid durable target record")))
    (che-work-target-create-record
     :id id :revision revision :name name :root root
     :kind kind :confidence confidence :vcs-id vcs-id :vcs-root vcs-root
     :evidence evidence :instruction-roots instruction-roots
     :detected-at detected-at :updated-at updated-at)))

(defun che-work-target-list (session)
  "Return validated registered targets for SESSION in stable order."
  (let* ((stored (append
                  (che-session-metadata-get session 'workTargets) nil))
         (targets (mapcar #'che-work-target-from-alist stored))
         (ids (make-hash-table :test 'equal))
         (roots (make-hash-table :test 'equal)))
    (when (> (length targets) che-work-target-max-targets)
      (signal 'che-work-target-error '("session target registry is oversized")))
    (dolist (target targets)
      (let ((id (che-work-target-id target))
            (root (che-work-target-root target)))
        (when (or (gethash id ids) (gethash root roots))
          (signal 'che-work-target-error
                  '("session target registry contains duplicate identity")))
        (puthash id t ids)
        (puthash root t roots)))
    (sort targets
          (lambda (left right)
            (string< (che-work-target-id left)
                     (che-work-target-id right))))))

(defun che-work-target-registry-revision (session)
  "Return the current target registry revision for SESSION."
  (let ((revision
         (che-session-metadata-get session 'workTargetRegistryRevision)))
    (if (and (integerp revision) (>= revision 0)) revision 0)))

(defun che-work-target--save (session targets active-id event payload)
  "Persist TARGETS and ACTIVE-ID for SESSION, then audit EVENT with PAYLOAD."
  (run-hook-with-args
   'che-work-target-before-change-functions session event payload)
  (let ((revision (1+ (che-work-target-registry-revision session))))
    (che-session-metadata-set
     session 'workTargets
     (vconcat (mapcar #'che-work-target-to-alist targets)))
    (che-session-metadata-set session 'activeWorkTargetId active-id)
    (che-session-metadata-set session 'workTargetRegistryRevision revision)
    (setf (che-session-updated-at session) (current-time))
    (when che-session-auto-save (che-session-save session))
    (che-session-wire-record
     (che-session-id session) event
     (append `((registryRevision . ,revision)
               (activeTargetId . ,active-id))
             payload))
    revision))

(defun che-work-target-initialize-session (session directory)
  "Initialize new SESSION at explicit DIRECTORY and return its active target.

This is the directory-first creation transaction.  It accepts only a session
whose work-target registry has never been initialized, then records the chosen
session root, working directory, registered target and active target before the
session is persisted."
  (when (or (che-work-target-list session)
            (che-session-metadata-get session 'activeWorkTargetId)
            (> (che-work-target-registry-revision session) 0))
    (signal 'che-work-target-error
            '("session work-target topology is already initialized")))
  (let* ((selected-directory
          (che-work-target-canonical-directory directory))
         (target (che-work-target-detect-directory selected-directory))
         (target-id (che-work-target-id target))
         (auto-save che-session-auto-save))
    (let ((che-session-auto-save nil))
      (che-session-set-root-directory session selected-directory)
      (che-session-set-working-directory session selected-directory)
      (che-work-target--save
       session (list target) target-id 'work-target-selected
       `((targetId . ,target-id)
         (root . ,(che-work-target-root target))
         (kind . ,(symbol-name (che-work-target-kind target)))
         (source . "session-creation"))))
    (when auto-save
      (che-session-save session))
    target))

(defvar che-work-target--prepared-changes nil
  "Registry changes retained by the current detached preparation scope.")

(defun che-work-target--preparation-session (session)
  "Return SESSION's owned preparation head without starting an idle writer."
  (let* ((store (che-session-store-get (car (che-session--authority-key session)) (che-session-id session)))
         (predecessor (and store (che-session--owned-predecessor store))))
    (if predecessor
        (plist-get (che-session-store-candidate-sealed predecessor) :session)
      session)))

(defun che-work-target--prepare-save (session targets active-id event payload)
  "Prepare registry fields and retain EVENT in the detached mutation scope."
  (let ((revision (1+ (che-work-target-registry-revision session))))
    (che-session-metadata-set session 'workTargets
                              (vconcat (mapcar #'che-work-target-to-alist targets)))
    (che-session-metadata-set session 'activeWorkTargetId active-id)
    (che-session-metadata-set session 'workTargetRegistryRevision revision)
    (push (list event revision active-id
                (che-session-store--copy-detached payload))
          che-work-target--prepared-changes)))

(defun che-work-target--commit-mutation (session prepare continuation)
  "Validate PREPARE on the owned head, then publish target CONTINUATION after ACK."
  (unless (or (null continuation) (functionp continuation))
    (signal 'che-work-target-error '("invalid target continuation")))
  (let* ((source (che-work-target--preparation-session session))
         (candidate (che-session--detached-session source))
         (che-work-target--prepared-changes nil)
         (target (funcall prepare candidate)))
    (when che-work-target--prepared-changes
      (let ((changes (nreverse che-work-target--prepared-changes))
            (record (and target (che-session-store--copy-detached
                                 (che-work-target-to-alist target)))))
        (dolist (change changes)
          (run-hook-with-args 'che-work-target-before-change-functions
                              session (nth 0 change) (nth 3 change)))
        (che-session-update-metadata-async
         session
         (mapcar (lambda (key) (cons key (che-session-metadata-get candidate key)))
                 '(workTargets activeWorkTargetId workTargetRegistryRevision))
         nil
         (lambda (&rest _args)
           (dolist (change changes)
             (che-session-wire-record
              (che-session-id session) (nth 0 change)
              (append `((registryRevision . ,(nth 1 change))
                        (activeTargetId . ,(nth 2 change))) (nth 3 change))))
           (when continuation
             (funcall continuation (and record (che-work-target-from-alist
                                               (che-session-store--copy-detached record)))))))))))

(defun che-work-target-ensure-active (session &optional continuation)
  "Commit SESSION's explicit root target and return its owned handle, or nil.
An existing active target or missing root causes no write or callback."
  (unless (or (null continuation) (functionp continuation))
    (signal 'che-work-target-error '("invalid target continuation")))
  (let ((source (che-work-target--preparation-session session)))
    (unless (or (che-work-target-active source)
                (null (che-session-root-directory source)))
      (che-work-target--commit-mutation
       session #'che-work-target--prepare-ensure-active continuation))))

(defun che-work-target--prepare-ensure-active (session)
  "Prepare SESSION's explicit root target without publishing it."
  (unless (che-work-target-active session)
    (when-let* ((directory (che-session-root-directory session))
                (candidate (che-work-target-detect-directory directory)))
      (let* ((targets (che-work-target-list session))
             (target (or (seq-find (lambda (existing)
                                    (equal (che-work-target-root existing)
                                           (che-work-target-root candidate))) targets)
                         candidate))
             (id (che-work-target-id target)))
        (unless (memq target targets)
          (when (>= (length targets) che-work-target-max-targets)
            (signal 'che-work-target-error '("session target registry is full")))
          (setq targets (sort (cons target targets)
                              (lambda (left right)
                                (string< (che-work-target-id left)
                                         (che-work-target-id right))))))
        (che-work-target--prepare-save
         session targets id 'work-target-selected
         `((targetId . ,id) (root . ,(che-work-target-root target))
           (kind . ,(symbol-name (che-work-target-kind target)))
           (source . "capability-capture")))
        target))))

(defun che-work-target-register (session directory &optional continuation)
  "Commit DIRECTORY's registration and return its owned handle, or nil unchanged."
  (che-work-target--commit-mutation
   session (lambda (candidate) (che-work-target--prepare-register candidate directory))
   continuation))

(defun che-work-target-select (session reference &optional continuation)
  "Commit REFERENCE's selection and return its owned handle, or nil unchanged."
  (che-work-target--commit-mutation
   session (lambda (candidate) (che-work-target--prepare-select candidate reference))
   continuation))

(defun che-work-target-remove (session reference &optional continuation)
  "Commit exact REFERENCE removal and report its target only after ACK."
  (che-work-target--commit-mutation
   session (lambda (candidate) (che-work-target--prepare-remove candidate reference))
   continuation))

(defun che-work-target--prepare-register (session directory)
  "Detect and register DIRECTORY in SESSION, returning its target.
Repeated registration of the same canonical root is idempotent."
  (let* ((candidate (che-work-target-detect-directory directory))
         (targets (che-work-target-list session))
         (existing
          (seq-find
           (lambda (target)
             (equal (che-work-target-root target)
                    (che-work-target-root candidate)))
           targets)))
    (if existing
        existing
      (when (>= (length targets) che-work-target-max-targets)
        (signal 'che-work-target-error '("session target registry is full")))
      (when-let* ((collision
                   (seq-find
                    (lambda (target)
                      (equal (che-work-target-id target)
                             (che-work-target-id candidate)))
                    targets)))
        (signal 'che-work-target-error
                (list (format "target identity collision: %s"
                              (che-work-target-root collision)))))
      (setq targets (sort (cons candidate targets)
                          (lambda (left right)
                            (string< (che-work-target-id left)
                                     (che-work-target-id right)))))
      (che-work-target--prepare-save
       session targets
       (che-session-metadata-get session 'activeWorkTargetId)
       'work-target-registered
       `((targetId . ,(che-work-target-id candidate))
         (root . ,(che-work-target-root candidate))
         (kind . ,(symbol-name (che-work-target-kind candidate)))))
      candidate)))

(defun che-work-target-resolve (session reference)
  "Resolve REFERENCE as an exact id or unambiguous name in SESSION."
  (unless (and (stringp reference) (not (string-blank-p reference)))
    (signal 'che-work-target-not-found '("target reference is empty")))
  (let* ((targets (che-work-target-list session))
         (by-id (seq-find (lambda (target)
                            (equal reference (che-work-target-id target)))
                          targets)))
    (or by-id
        (let ((matches
               (seq-filter (lambda (target)
                             (equal reference (che-work-target-name target)))
                           targets)))
          (pcase (length matches)
            (1 (car matches))
            (0 (signal 'che-work-target-not-found
                       (list (format "work target not found: %s" reference))))
            (_ (signal 'che-work-target-ambiguous
                       (list (format "work target name is ambiguous: %s"
                                     reference)))))))))

(defun che-work-target-active (session)
  "Return SESSION's active work target, or nil."
  (when-let* ((id (che-session-metadata-get session 'activeWorkTargetId)))
    (seq-find (lambda (target) (equal id (che-work-target-id target)))
              (che-work-target-list session))))

(defun che-work-target-active-root (session)
  "Return the canonical root of SESSION's active target, or nil."
  (when-let* ((target (che-work-target-active session)))
    (che-work-target-root target)))

(defun che-work-target--prepare-select (session reference)
  "Select REFERENCE as SESSION's active work target."
  (let* ((target (che-work-target-resolve session reference))
         (id (che-work-target-id target)))
    (unless (equal id (che-session-metadata-get session 'activeWorkTargetId))
      (che-work-target--prepare-save
       session (che-work-target-list session) id 'work-target-selected
       `((targetId . ,id) (root . ,(che-work-target-root target)))))
    target))

(defun che-work-target--workspace-uses-p (session target)
  "Return non-nil when SESSION's owned workspace belongs to TARGET."
  (when-let* ((workspace (che-workspace-get session))
              (source-root (che-workspace-source-root workspace))
              ((stringp source-root)))
    (equal (file-name-as-directory
            (expand-file-name source-root))
           (che-work-target-root target))))

(defun che-work-target--metadata-value (metadata key)
  "Return KEY from durable METADATA with symbol or string keys."
  (or (cdr (assq key metadata))
      (cdr (assoc (symbol-name key) metadata))))

(defun che-work-target--dependent-task (session target-id)
  "Return SESSION's first nonterminal task bound to TARGET-ID."
  (seq-find
   (lambda (task)
     (and (not (che-task-terminal-p task))
          (equal target-id
                 (che-work-target--metadata-value
                  (che-task-metadata task) 'workTargetId))))
   (che-task-list (che-session-id session))))

(defun che-work-target--dependent-plan (session target-id)
  "Return SESSION's first open work plan bound to TARGET-ID."
  (seq-find
   (lambda (plan)
     (and (memq (che-work-plan-status plan) '(active blocked))
          (equal target-id
                 (che-work-target--metadata-value
                  (che-work-plan-metadata plan) 'workTargetId))))
   (che-work-plan-list session)))

(defun che-work-target--prepare-remove (session reference)
  "Remove exact target id REFERENCE without deleting files or workspaces."
  (let* ((targets (che-work-target-list session))
         (target (seq-find (lambda (candidate)
                             (equal reference (che-work-target-id candidate)))
                           targets)))
    (unless target
      (signal 'che-work-target-not-found
              (list (format "work target id not found: %s" reference))))
    (let ((id (che-work-target-id target)))
      (when (equal id (che-session-metadata-get session 'activeWorkTargetId))
        (signal 'che-work-target-in-use '("cannot remove the active target")))
      (when (che-work-target--workspace-uses-p session target)
        (signal 'che-work-target-in-use
                '("cannot remove a target with an owned workspace")))
      (when-let* ((task (che-work-target--dependent-task session id)))
        (signal 'che-work-target-in-use
                (list "cannot remove a target used by an open task"
                      (che-task-id task))))
      (when-let* ((plan (che-work-target--dependent-plan session id)))
        (signal 'che-work-target-in-use
                (list "cannot remove a target used by an open plan"
                      (che-work-plan-id plan))))
      (che-work-target--prepare-save
       session
       (seq-remove (lambda (candidate)
                     (equal id (che-work-target-id candidate)))
                   targets)
       (che-session-metadata-get session 'activeWorkTargetId)
       'work-target-removed
       `((targetId . ,id) (root . ,(che-work-target-root target))))
      target)))

(defun che-work-target--candidate-directory-p (directory)
  "Return non-nil when DIRECTORY has direct target evidence."
  (or (file-exists-p (expand-file-name ".git" directory))
      (che-work-target--direct-markers directory)))

(defun che-work-target-detect-session (session)
  "Return bounded read-only target candidates under SESSION's root.

The breadth-first scan is capped by both depth and directory count.  It does
not register, select or write anything."
  (let* ((root (che-session-root-directory session))
         (queue (and root (list (cons root 0))))
         (seen (make-hash-table :test 'equal))
         candidates
         (visited 0))
    (while (and queue (< visited che-work-target-discovery-max-directories))
      (pcase-let* ((`(,directory . ,depth) (pop queue))
                   (canonical (ignore-errors
                                (che-work-target-canonical-directory directory))))
        (when (and canonical (not (gethash canonical seen)))
          (puthash canonical t seen)
          (setq visited (1+ visited))
          (when (che-work-target--candidate-directory-p canonical)
            (push (che-work-target-detect-directory canonical) candidates))
          (when (< depth che-work-target-discovery-max-depth)
            (let ((remaining
                   (- che-work-target-discovery-max-directories visited)))
              (when (> remaining 0)
                (dolist
                    (child
                     (sort
                      (seq-filter
                       (lambda (path)
                         (and (file-directory-p path)
                              (not (file-symlink-p path))))
                       (or
                        (ignore-errors
                          (directory-files
                           canonical t directory-files-no-dot-files-regexp
                           t remaining))
                        nil))
                      #'string<))
                  (setq queue
                        (append queue (list (cons child (1+ depth))))))))))))
    (let ((by-root (make-hash-table :test 'equal))
          unique)
      (dolist (candidate candidates)
        (puthash (che-work-target-root candidate) candidate by-root))
      (maphash (lambda (_root candidate) (push candidate unique)) by-root)
      (sort unique
            (lambda (left right)
              (string< (che-work-target-root left)
                       (che-work-target-root right)))))))

(defun che-work-target-instruction-digest (target)
  "Return the current scoped instruction-graph digest for TARGET."
  (when-let* ((graph (che-project-instruction-graph
                      (che-work-target-root target))))
    (secure-hash
     'sha256
     (prin1-to-string
      (mapcar
       (lambda (fragment)
         (list (che-context-fragment-source-id fragment)
               (che-context-fragment-scope fragment)
               (che-context-fragment-scope-id fragment)
               (secure-hash 'sha256
                            (che-context-fragment-payload fragment))))
       (plist-get graph :fragments))))))

(defun che-work-target-public-facts (target)
  "Return bounded non-secret identity facts for TARGET."
  `((id . ,(che-work-target-id target))
    (revision . ,(che-work-target-revision target))
    (name . ,(che-work-target-name target))
    (root . ,(che-work-target-root target))
    (kind . ,(symbol-name (che-work-target-kind target)))
    (confidence . ,(che-work-target-confidence target))
    (vcsId . ,(che-work-target-vcs-id target))))

(defun che-work-target-evidence-summary (target)
  "Return stable evidence type names recorded for TARGET."
  (sort
   (delete-dups
    (delq nil
          (mapcar
           (lambda (entry)
             (let ((type (che-work-target--stored-value entry 'type)))
               (and (stringp type) type)))
           (che-work-target-evidence target))))
   #'string<))

(defun che-work-target-registry-facts (session)
  "Return immutable-ready target registry facts for SESSION."
  (let* ((targets (che-work-target-list session))
         (stored-active-id
          (che-session-metadata-get session 'activeWorkTargetId))
         (active (and stored-active-id
                      (seq-find
                       (lambda (target)
                         (equal stored-active-id (che-work-target-id target)))
                       targets)))
         (records (mapcar #'che-work-target-public-facts targets))
         (revision (che-work-target-registry-revision session))
         (active-id (and active (che-work-target-id active))))
    (when (and stored-active-id (not active))
      (signal 'che-work-target-not-found
              (list (format "active work target not found: %s"
                            stored-active-id))))
    (dolist (target targets)
      (unless (file-directory-p (che-work-target-root target))
        (signal 'che-work-target-path-missing
                (list (che-work-target-id target)
                      (che-work-target-root target)))))
    `((revision . ,revision)
      (digest . ,(secure-hash
                  'sha256
                  (prin1-to-string
                   (list revision active-id
                         (mapcar #'che-work-target-to-alist targets)))))
      (registered . ,(vconcat records))
      (activeTargetId . ,active-id)
      (activeTargetRoot . ,(and active (che-work-target-root active)))
      (instructionGraphDigest
       . ,(and active (che-work-target-instruction-digest active))))))

(provide 'che-work-target)
;;; che-work-target.el ends here
