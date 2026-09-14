;;; chat-work-target.el --- Session work-target topology -*- lexical-binding: t; -*-

;; Copyright (C) 2026 chat.el contributors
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
(require 'chat-project)
(require 'chat-session)
(require 'chat-session-wire)
(require 'chat-task)
(require 'chat-work-plan)
(require 'chat-workspace)

(defconst chat-work-target-max-targets 64
  "Maximum registered work targets in one session.")

(defconst chat-work-target-discovery-max-depth 2
  "Maximum directory depth inspected by bounded target discovery.")

(defconst chat-work-target-discovery-max-directories 256
  "Maximum directories inspected by one discovery pass.")

(defconst chat-work-target-marker-files
  '("Cargo.toml" "build.zig" "go.mod" "package.json" "pyproject.toml"
    "pom.xml" "build.gradle" "settings.gradle" "deps.edn" "project.clj"
    "CMakeLists.txt" "Makefile" "Gemfile" "composer.json" "mix.exs")
  "Direct child files recognized as project evidence.")

(defvar chat-work-target-before-change-functions nil
  "Functions run before a work-target registry change is persisted.
Each function receives SESSION, EVENT and PAYLOAD.  An error aborts the change,
so runtime owners can persist a matching safe-boundary transition first.")

(defconst chat-work-target--durable-fields
  '("id" "revision" "name" "root" "kind" "confidence" "vcsId" "vcsRoot"
    "evidence" "instructionRoots" "detectedAt" "updatedAt")
  "Exact fields accepted by a durable work-target record.")

(define-error 'chat-work-target-error "Invalid work target")
(define-error 'chat-work-target-not-found "Work target not found"
  'chat-work-target-error)
(define-error 'chat-work-target-ambiguous "Work target reference is ambiguous"
  'chat-work-target-error)
(define-error 'chat-work-target-in-use "Work target is in use"
  'chat-work-target-error)
(define-error 'chat-work-target-path-missing "Work target path is missing"
  'chat-work-target-error)

(cl-defstruct
  (chat-work-target
     (:constructor chat-work-target-create-record)
     (:copier nil))
  id revision name root kind confidence vcs-id vcs-root
  evidence instruction-roots detected-at updated-at)

(defun chat-work-target--stored-value (data key)
  "Return KEY from durable alist DATA."
  (or (cdr (assq key data))
      (cdr (assoc (symbol-name key) data))))

(defun chat-work-target--current-record-p (data)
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
                (sort (copy-sequence chat-work-target--durable-fields)
                      #'string<)))))

(defun chat-work-target-canonical-directory (directory)
  "Return DIRECTORY as an existing canonical directory."
  (unless (and (stringp directory) (not (string-blank-p directory)))
    (signal 'chat-work-target-error '("directory is empty")))
  (let ((expanded (expand-file-name directory)))
    (unless (file-directory-p expanded)
      (signal 'chat-work-target-error
              (list (format "directory does not exist: %s" directory))))
    (file-name-as-directory (file-truename expanded))))

(defun chat-work-target--direct-markers (directory)
  "Return recognized marker files directly inside DIRECTORY."
  (seq-filter #'file-regular-p
              (mapcar (lambda (name) (expand-file-name name directory))
                      chat-work-target-marker-files)))

(defun chat-work-target--git-root (directory)
  "Return the nearest canonical Git root containing DIRECTORY, or nil."
  (when-let* ((root (locate-dominating-file directory ".git")))
    (file-name-as-directory (file-truename root))))

(defun chat-work-target--instruction-roots (root)
  "Return canonical instruction sources currently scoped to ROOT."
  (when-let* ((graph (chat-project-instruction-graph root)))
    (vconcat
     (mapcar #'file-truename (plist-get graph :source-files)))))

(defun chat-work-target--target-id (root)
  "Return a stable local target identity for canonical ROOT."
  (concat "target-" (substring (secure-hash 'sha256 root) 0 20)))

(defun chat-work-target--display-name (root)
  "Return a bounded default display name for ROOT."
  (let ((name (file-name-nondirectory (directory-file-name root))))
    (truncate-string-to-width (if (string-empty-p name) root name) 120 nil nil t)))

(defun chat-work-target-detect-directory (directory)
  "Return a read-only work-target candidate detected from DIRECTORY.

Direct project markers preserve an explicit nested boundary.  Without one,
the nearest Git root is the canonical target.  A directory with neither form
of evidence remains an explicit source-tree candidate; detection alone never
registers it or grants write authority."
  (let* ((requested (chat-work-target-canonical-directory directory))
         (markers (chat-work-target--direct-markers requested))
         (git-root (chat-work-target--git-root requested))
         (root (if markers requested (or git-root requested)))
         (root-markers (chat-work-target--direct-markers root))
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
    (chat-work-target-create-record
     :id (chat-work-target--target-id root)
     :revision 1
     :name (chat-work-target--display-name root)
     :root root
     :kind kind
     :confidence confidence
     :vcs-id vcs-id
     :vcs-root git-root
     :evidence evidence
     :instruction-roots (chat-work-target--instruction-roots root)
     :detected-at now
     :updated-at now)))

(defun chat-work-target-to-alist (target)
  "Return TARGET as a JSON-safe durable record."
  `((id . ,(chat-work-target-id target))
    (revision . ,(chat-work-target-revision target))
    (name . ,(chat-work-target-name target))
    (root . ,(chat-work-target-root target))
    (kind . ,(symbol-name (chat-work-target-kind target)))
    (confidence . ,(chat-work-target-confidence target))
    (vcsId . ,(chat-work-target-vcs-id target))
    (vcsRoot . ,(chat-work-target-vcs-root target))
    (evidence . ,(vconcat (chat-work-target-evidence target)))
    (instructionRoots . ,(vconcat (chat-work-target-instruction-roots target)))
    (detectedAt . ,(chat-work-target-detected-at target))
    (updatedAt . ,(chat-work-target-updated-at target))))

(defun chat-work-target-from-alist (data)
  "Rebuild and validate one work target from durable DATA."
  (unless (chat-work-target--current-record-p data)
    (signal 'chat-work-target-error
            '("work-target record does not match the current contract")))
  (let* ((id (chat-work-target--stored-value data 'id))
         (revision (chat-work-target--stored-value data 'revision))
         (name (chat-work-target--stored-value data 'name))
         (root (chat-work-target--stored-value data 'root))
         (kind-name (chat-work-target--stored-value data 'kind))
         (confidence (chat-work-target--stored-value data 'confidence))
         (vcs-id (chat-work-target--stored-value data 'vcsId))
         (vcs-root (chat-work-target--stored-value data 'vcsRoot))
         (evidence (append (chat-work-target--stored-value data 'evidence) nil))
         (instruction-roots
          (append (chat-work-target--stored-value data 'instructionRoots) nil))
         (detected-at (chat-work-target--stored-value data 'detectedAt))
         (updated-at (chat-work-target--stored-value data 'updatedAt))
         (kind (and (stringp kind-name) (intern kind-name))))
    (unless (and (stringp id) (not (string-empty-p id))
                 (integerp revision) (> revision 0)
                 (stringp name) (not (string-blank-p name))
                 (<= (length name) 120)
                 (stringp root) (file-name-absolute-p root)
                 (equal root (file-name-as-directory
                              (expand-file-name root)))
                 (equal id (chat-work-target--target-id root))
                 (memq kind '(repository project source-tree))
                 (integerp confidence) (<= 0 confidence 100)
                 (or (null vcs-id) (stringp vcs-id))
                 (or (null vcs-root) (stringp vcs-root))
                 (seq-every-p #'stringp instruction-roots)
                 (integerp detected-at) (integerp updated-at))
      (signal 'chat-work-target-error '("invalid durable target record")))
    (chat-work-target-create-record
     :id id :revision revision :name name :root root
     :kind kind :confidence confidence :vcs-id vcs-id :vcs-root vcs-root
     :evidence evidence :instruction-roots instruction-roots
     :detected-at detected-at :updated-at updated-at)))

(defun chat-work-target-list (session)
  "Return validated registered targets for SESSION in stable order."
  (let* ((stored (append
                  (chat-session-metadata-get session 'workTargets) nil))
         (targets (mapcar #'chat-work-target-from-alist stored))
         (ids (make-hash-table :test 'equal))
         (roots (make-hash-table :test 'equal)))
    (when (> (length targets) chat-work-target-max-targets)
      (signal 'chat-work-target-error '("session target registry is oversized")))
    (dolist (target targets)
      (let ((id (chat-work-target-id target))
            (root (chat-work-target-root target)))
        (when (or (gethash id ids) (gethash root roots))
          (signal 'chat-work-target-error
                  '("session target registry contains duplicate identity")))
        (puthash id t ids)
        (puthash root t roots)))
    (sort targets
          (lambda (left right)
            (string< (chat-work-target-id left)
                     (chat-work-target-id right))))))

(defun chat-work-target-registry-revision (session)
  "Return the current target registry revision for SESSION."
  (let ((revision
         (chat-session-metadata-get session 'workTargetRegistryRevision)))
    (if (and (integerp revision) (>= revision 0)) revision 0)))

(defun chat-work-target--save (session targets active-id event payload)
  "Persist TARGETS and ACTIVE-ID for SESSION, then audit EVENT with PAYLOAD."
  (run-hook-with-args
   'chat-work-target-before-change-functions session event payload)
  (let ((revision (1+ (chat-work-target-registry-revision session))))
    (chat-session-metadata-set
     session 'workTargets
     (vconcat (mapcar #'chat-work-target-to-alist targets)))
    (chat-session-metadata-set session 'activeWorkTargetId active-id)
    (chat-session-metadata-set session 'workTargetRegistryRevision revision)
    (setf (chat-session-updated-at session) (current-time))
    (when chat-session-auto-save (chat-session-save session))
    (chat-session-wire-record
     (chat-session-id session) event
     (append `((registryRevision . ,revision)
               (activeTargetId . ,active-id))
             payload))
    revision))

(defun chat-work-target-initialize-session (session directory)
  "Initialize new SESSION at explicit DIRECTORY and return its active target.

This is the directory-first creation transaction.  It accepts only a session
whose work-target registry has never been initialized, then records the chosen
session root, working directory, registered target and active target before the
session is persisted."
  (when (or (chat-work-target-list session)
            (chat-session-metadata-get session 'activeWorkTargetId)
            (> (chat-work-target-registry-revision session) 0))
    (signal 'chat-work-target-error
            '("session work-target topology is already initialized")))
  (let* ((selected-directory
          (chat-work-target-canonical-directory directory))
         (target (chat-work-target-detect-directory selected-directory))
         (target-id (chat-work-target-id target))
         (auto-save chat-session-auto-save))
    (let ((chat-session-auto-save nil))
      (chat-session-set-root-directory session selected-directory)
      (chat-session-set-working-directory session selected-directory)
      (chat-work-target--save
       session (list target) target-id 'work-target-selected
       `((targetId . ,target-id)
         (root . ,(chat-work-target-root target))
         (kind . ,(symbol-name (chat-work-target-kind target)))
         (source . "session-creation"))))
    (when auto-save
      (chat-session-save session))
    target))

(defun chat-work-target-ensure-active (session)
  "Return SESSION's active target, establishing its current root when absent.

Capability capture calls this before freezing a run.  A session opened before
the target topology existed must not produce a permanently unusable snapshot:
its explicit root is already the user's selected work identity, so register
and select that root in one durable transition."
  (or (chat-work-target-active session)
      (let* ((directory (or (chat-session-root-directory session)
                            (chat-session-working-directory session)))
             (candidate
              (and directory
                   (chat-work-target-detect-directory directory)))
             (targets (chat-work-target-list session))
             (target
              (and candidate
                   (or (seq-find
                        (lambda (existing)
                          (equal (chat-work-target-root existing)
                                 (chat-work-target-root candidate)))
                        targets)
                       candidate))))
        (when target
          (unless (memq target targets)
            (when (>= (length targets) chat-work-target-max-targets)
              (signal 'chat-work-target-error '("session target registry is full")))
            (setq targets
                  (sort (cons target targets)
                        (lambda (left right)
                          (string< (chat-work-target-id left)
                                   (chat-work-target-id right))))))
          (chat-work-target--save
           session targets (chat-work-target-id target)
           'work-target-selected
           `((targetId . ,(chat-work-target-id target))
             (root . ,(chat-work-target-root target))
             (kind . ,(symbol-name (chat-work-target-kind target)))
             (source . "capability-capture")))
          target))))

(defun chat-work-target-register (session directory)
  "Detect and register DIRECTORY in SESSION, returning its target.
Repeated registration of the same canonical root is idempotent."
  (let* ((candidate (chat-work-target-detect-directory directory))
         (targets (chat-work-target-list session))
         (existing
          (seq-find
           (lambda (target)
             (equal (chat-work-target-root target)
                    (chat-work-target-root candidate)))
           targets)))
    (if existing
        existing
      (when (>= (length targets) chat-work-target-max-targets)
        (signal 'chat-work-target-error '("session target registry is full")))
      (when-let* ((collision
                   (seq-find
                    (lambda (target)
                      (equal (chat-work-target-id target)
                             (chat-work-target-id candidate)))
                    targets)))
        (signal 'chat-work-target-error
                (list (format "target identity collision: %s"
                              (chat-work-target-root collision)))))
      (setq targets (sort (cons candidate targets)
                          (lambda (left right)
                            (string< (chat-work-target-id left)
                                     (chat-work-target-id right)))))
      (chat-work-target--save
       session targets
       (chat-session-metadata-get session 'activeWorkTargetId)
       'work-target-registered
       `((targetId . ,(chat-work-target-id candidate))
         (root . ,(chat-work-target-root candidate))
         (kind . ,(symbol-name (chat-work-target-kind candidate)))))
      candidate)))

(defun chat-work-target-resolve (session reference)
  "Resolve REFERENCE as an exact id or unambiguous name in SESSION."
  (unless (and (stringp reference) (not (string-blank-p reference)))
    (signal 'chat-work-target-not-found '("target reference is empty")))
  (let* ((targets (chat-work-target-list session))
         (by-id (seq-find (lambda (target)
                            (equal reference (chat-work-target-id target)))
                          targets)))
    (or by-id
        (let ((matches
               (seq-filter (lambda (target)
                             (equal reference (chat-work-target-name target)))
                           targets)))
          (pcase (length matches)
            (1 (car matches))
            (0 (signal 'chat-work-target-not-found
                       (list (format "work target not found: %s" reference))))
            (_ (signal 'chat-work-target-ambiguous
                       (list (format "work target name is ambiguous: %s"
                                     reference)))))))))

(defun chat-work-target-active (session)
  "Return SESSION's active work target, or nil."
  (when-let* ((id (chat-session-metadata-get session 'activeWorkTargetId)))
    (seq-find (lambda (target) (equal id (chat-work-target-id target)))
              (chat-work-target-list session))))

(defun chat-work-target-active-root (session)
  "Return the canonical root of SESSION's active target, or nil."
  (when-let* ((target (chat-work-target-active session)))
    (chat-work-target-root target)))

(defun chat-work-target-select (session reference)
  "Select REFERENCE as SESSION's active work target."
  (let* ((target (chat-work-target-resolve session reference))
         (id (chat-work-target-id target)))
    (unless (equal id (chat-session-metadata-get session 'activeWorkTargetId))
      (chat-work-target--save
       session (chat-work-target-list session) id 'work-target-selected
       `((targetId . ,id) (root . ,(chat-work-target-root target)))))
    target))

(defun chat-work-target--workspace-uses-p (session target)
  "Return non-nil when SESSION's owned workspace belongs to TARGET."
  (when-let* ((workspace (chat-workspace-get session))
              (source-root (chat-workspace-source-root workspace))
              ((stringp source-root)))
    (equal (file-name-as-directory
            (expand-file-name source-root))
           (chat-work-target-root target))))

(defun chat-work-target--metadata-value (metadata key)
  "Return KEY from durable METADATA with symbol or string keys."
  (or (cdr (assq key metadata))
      (cdr (assoc (symbol-name key) metadata))))

(defun chat-work-target--dependent-task (session target-id)
  "Return SESSION's first nonterminal task bound to TARGET-ID."
  (seq-find
   (lambda (task)
     (and (not (chat-task-terminal-p task))
          (equal target-id
                 (chat-work-target--metadata-value
                  (chat-task-metadata task) 'workTargetId))))
   (chat-task-list (chat-session-id session))))

(defun chat-work-target--dependent-plan (session target-id)
  "Return SESSION's first open work plan bound to TARGET-ID."
  (seq-find
   (lambda (plan)
     (and (memq (chat-work-plan-status plan) '(active blocked))
          (equal target-id
                 (chat-work-target--metadata-value
                  (chat-work-plan-metadata plan) 'workTargetId))))
   (chat-work-plan-list session)))

(defun chat-work-target-remove (session reference)
  "Remove exact target id REFERENCE without deleting files or workspaces."
  (let* ((targets (chat-work-target-list session))
         (target (seq-find (lambda (candidate)
                             (equal reference (chat-work-target-id candidate)))
                           targets)))
    (unless target
      (signal 'chat-work-target-not-found
              (list (format "work target id not found: %s" reference))))
    (let ((id (chat-work-target-id target)))
      (when (equal id (chat-session-metadata-get session 'activeWorkTargetId))
        (signal 'chat-work-target-in-use '("cannot remove the active target")))
      (when (chat-work-target--workspace-uses-p session target)
        (signal 'chat-work-target-in-use
                '("cannot remove a target with an owned workspace")))
      (when-let* ((task (chat-work-target--dependent-task session id)))
        (signal 'chat-work-target-in-use
                (list "cannot remove a target used by an open task"
                      (chat-task-id task))))
      (when-let* ((plan (chat-work-target--dependent-plan session id)))
        (signal 'chat-work-target-in-use
                (list "cannot remove a target used by an open plan"
                      (chat-work-plan-id plan))))
      (chat-work-target--save
       session
       (seq-remove (lambda (candidate)
                     (equal id (chat-work-target-id candidate)))
                   targets)
       (chat-session-metadata-get session 'activeWorkTargetId)
       'work-target-removed
       `((targetId . ,id) (root . ,(chat-work-target-root target))))
      target)))

(defun chat-work-target--candidate-directory-p (directory)
  "Return non-nil when DIRECTORY has direct target evidence."
  (or (file-exists-p (expand-file-name ".git" directory))
      (chat-work-target--direct-markers directory)))

(defun chat-work-target-detect-session (session)
  "Return bounded read-only target candidates under SESSION's root.

The breadth-first scan is capped by both depth and directory count.  It does
not register, select or write anything."
  (let* ((root (chat-session-root-directory session))
         (queue (and root (list (cons root 0))))
         (seen (make-hash-table :test 'equal))
         candidates
         (visited 0))
    (while (and queue (< visited chat-work-target-discovery-max-directories))
      (pcase-let* ((`(,directory . ,depth) (pop queue))
                   (canonical (ignore-errors
                                (chat-work-target-canonical-directory directory))))
        (when (and canonical (not (gethash canonical seen)))
          (puthash canonical t seen)
          (setq visited (1+ visited))
          (when (chat-work-target--candidate-directory-p canonical)
            (push (chat-work-target-detect-directory canonical) candidates))
          (when (< depth chat-work-target-discovery-max-depth)
            (let ((remaining
                   (- chat-work-target-discovery-max-directories visited)))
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
        (puthash (chat-work-target-root candidate) candidate by-root))
      (maphash (lambda (_root candidate) (push candidate unique)) by-root)
      (sort unique
            (lambda (left right)
              (string< (chat-work-target-root left)
                       (chat-work-target-root right)))))))

(defun chat-work-target-instruction-digest (target)
  "Return the current scoped instruction-graph digest for TARGET."
  (when-let* ((graph (chat-project-instruction-graph
                      (chat-work-target-root target))))
    (secure-hash
     'sha256
     (prin1-to-string
      (mapcar
       (lambda (fragment)
         (list (chat-context-fragment-source-id fragment)
               (chat-context-fragment-scope fragment)
               (chat-context-fragment-scope-id fragment)
               (secure-hash 'sha256
                            (chat-context-fragment-payload fragment))))
       (plist-get graph :fragments))))))

(defun chat-work-target-public-facts (target)
  "Return bounded non-secret identity facts for TARGET."
  `((id . ,(chat-work-target-id target))
    (revision . ,(chat-work-target-revision target))
    (name . ,(chat-work-target-name target))
    (root . ,(chat-work-target-root target))
    (kind . ,(symbol-name (chat-work-target-kind target)))
    (confidence . ,(chat-work-target-confidence target))
    (vcsId . ,(chat-work-target-vcs-id target))))

(defun chat-work-target-evidence-summary (target)
  "Return stable evidence type names recorded for TARGET."
  (sort
   (delete-dups
    (delq nil
          (mapcar
           (lambda (entry)
             (let ((type (chat-work-target--stored-value entry 'type)))
               (and (stringp type) type)))
           (chat-work-target-evidence target))))
   #'string<))

(defun chat-work-target-registry-facts (session)
  "Return immutable-ready target registry facts for SESSION."
  (let* ((targets (chat-work-target-list session))
         (stored-active-id
          (chat-session-metadata-get session 'activeWorkTargetId))
         (active (and stored-active-id
                      (seq-find
                       (lambda (target)
                         (equal stored-active-id (chat-work-target-id target)))
                       targets)))
         (records (mapcar #'chat-work-target-public-facts targets))
         (revision (chat-work-target-registry-revision session))
         (active-id (and active (chat-work-target-id active))))
    (when (and stored-active-id (not active))
      (signal 'chat-work-target-not-found
              (list (format "active work target not found: %s"
                            stored-active-id))))
    (dolist (target targets)
      (unless (file-directory-p (chat-work-target-root target))
        (signal 'chat-work-target-path-missing
                (list (chat-work-target-id target)
                      (chat-work-target-root target)))))
    `((revision . ,revision)
      (digest . ,(secure-hash
                  'sha256
                  (prin1-to-string
                   (list revision active-id
                         (mapcar #'chat-work-target-to-alist targets)))))
      (registered . ,(vconcat records))
      (activeTargetId . ,active-id)
      (activeTargetRoot . ,(and active (chat-work-target-root active)))
      (instructionGraphDigest
       . ,(and active (chat-work-target-instruction-digest active))))))

(provide 'chat-work-target)
;;; chat-work-target.el ends here
