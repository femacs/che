;;; che-files.el --- File operations for AI agent -*- lexical-binding: t -*-

;; Copyright (C) 2026 che contributors
;; License: 1PL (One Public License) - https://license.pub/1pl/

;; Author: che contributors
;; Keywords: files, tools, ai

;; This file is not part of GNU Emacs.

;;; Commentary:

;; This module provides file operation capabilities for the AI agent.
;; It wraps Emacs built-in functions with a unified interface suitable
;; for AI tool invocation, including read, search, modify, and transform
;; operations.

;;; Code:

(require 'cl-lib)
(require 'diff)
(require 'seq)
(require 'subr-x)
(require 'che-tool-forge)
(require 'che-file-search)
(require 'che-search-query)

;; ------------------------------------------------------------------
;; Customization
;; ------------------------------------------------------------------

(defgroup che-files nil
  "File operations for che AI agent."
  :group 'chat)

(defcustom che-files-max-size (* 1024 1024)
  "Maximum file size in bytes that can be read."
  :type 'integer
  :group 'che-files)

(defcustom che-files-search-max-matches 200
  "Maximum matches returned by one in-memory grep; incomplete scans are marked."
  :type 'integer :group 'che-files)

(defcustom che-files-search-max-entries 5000
  "Maximum directory entries visited by one recursive content search."
  :type 'integer :group 'che-files)

(defcustom che-files-search-max-bytes (* 64 1024 1024)
  "Maximum total bytes read by one recursive content search."
  :type 'integer :group 'che-files)

(defcustom che-files-search-ignored-directory-names
  '(".git" "node_modules" ".venv" "venv" "__pycache__" ".mypy_cache" ".pytest_cache")
  "Generated directories skipped by ordinary recursive content search."
  :type '(repeat string) :group 'che-files)

(defcustom che-files-allowed-directories
  '("./" "/tmp/" "/var/tmp/" "~/.che/scratch/")
  "Directories that AI is allowed to access.
Can be overridden per-session.

The scratch root is included because it exists for the model to write
in: describing it in the system prompt while the file tools refuse it
would produce a run that keeps trying and cannot say why it fails."
  :type '(repeat directory)
  :group 'che-files)

(defcustom che-files-deny-patterns
  '("\\.gpg$" "\\.key$" "\\.pem$" "\\.p12$" "id_rsa" "\\.env")
  "File patterns that should never be accessed."
  :type '(repeat string)
  :group 'che-files)

(define-error 'che-files-refused "File access refused")

(define-error 'che-files-consistency-error
  "Agent file consistency check failed")
(define-error 'che-files-file-not-read
  "File must be read before it is modified"
  'che-files-consistency-error)
(define-error 'che-files-stale-file
  "File changed after it was read"
  'che-files-consistency-error)
(define-error 'che-files-version-mismatch
  "Requested file version does not match the observed version"
  'che-files-consistency-error)

(cl-defstruct
    (che-file-observation
     (:constructor che-file-observation-create
                   (&key path kind digest size observed-at session-id
                         turn-id run-id version)))
  "One immutable-in-practice file state observed by an Agent run."
  path kind digest size observed-at session-id turn-id run-id version)

(defvar che-files-current-read-set nil
  "Run-local hash table of canonical paths to observed file versions.")

(defvar che-files-enforce-read-set nil
  "When non-nil, existing files must be observed before modification.")

(defvar che-files-current-observation-context nil
  "Correlation plist attached to observations made by the current run.")

;; ------------------------------------------------------------------
;; Security and Validation
;; ------------------------------------------------------------------

(defun che-files--existing-ancestor (path)
  "Return the nearest existing ancestor for PATH."
  (let ((current (expand-file-name path)))
    (while (and current
                (not (file-exists-p current))
                (not (string= current "/")))
      (setq current (directory-file-name (file-name-directory current))))
    (if (file-exists-p current)
        current
      "/")))

(defun che-files--resolved-path (path)
  "Return a normalized PATH with symlinks resolved."
  (let* ((expanded (expand-file-name path))
         (exists (file-exists-p expanded)))
    (if exists
        (file-truename expanded)
      (let* ((ancestor (che-files--existing-ancestor expanded))
             (ancestor-truename (file-truename ancestor))
             (relative (file-relative-name expanded ancestor)))
        (expand-file-name relative ancestor-truename)))))

(defun che-files--safe-path-p (path)
  "Check if PATH is safe to access.
Returns nil if path matches deny patterns or is outside allowed directories."
  (let ((expanded (che-files--resolved-path path)))
    ;; Check deny patterns
    (when (seq-find (lambda (pat)
                      (string-match-p pat expanded))
                    che-files-deny-patterns)
      (signal 'che-files-refused (list 'sensitive-pattern expanded)))
    ;; Check allowed directories
    (unless (seq-find (lambda (dir)
                        (let ((allowed-root (file-name-as-directory
                                             (che-files--resolved-path dir))))
                          (or (string= expanded (directory-file-name allowed-root))
                              (string-prefix-p allowed-root
                                               (file-name-as-directory expanded)))))
                      che-files-allowed-directories)
      (signal 'che-files-refused (list 'outside-allowed-roots expanded)))
    expanded))

(defun che-files--check-size (path)
  "Check if file at PATH is within size limits."
  (let ((attributes (file-attributes path)))
    (unless attributes
      (signal 'file-missing (list "Cannot inspect file" path)))
    (when (> (file-attribute-size attributes) che-files-max-size)
      (error "File too large: %s exceeds %d bytes"
             path che-files-max-size))))

(defun che-files--tool-target-paths (tool-id arguments)
  "Return canonical file targets for TOOL-ID and ARGUMENTS.
Returns nil when TOOL-ID does not point at specific files."
  (pcase tool-id
    ((or 'files_read 'files_read_lines 'files_grep 'open_file
         'files_write 'files_replace)
     (when-let ((path (cdr (assoc "path" arguments))))
       (list (che-files--resolved-path path))))
    ((or 'files_list 'files_find)
     (when-let* ((directory (cdr (assoc "directory" arguments))))
       (list (che-files--resolved-path directory))))
    ('apply_patch
     (when-let ((patch-text (cdr (assoc "patch" arguments))))
       (let (paths)
         (dolist (operation (che-files--parse-apply-patch patch-text))
           (when-let ((path (plist-get operation :path)))
             (push (che-files--resolved-path
                    (expand-file-name path default-directory))
                   paths))
           (when-let ((move-to (plist-get operation :move-to)))
             (push (che-files--resolved-path
                    (expand-file-name move-to default-directory))
                   paths)))
         (delete-dups (nreverse paths)))))))

;; Exact authorization needs to know which files a call will touch, and this is
;; where that is known.  Handing the function over keeps the authorization
;; store from depending on file tools to answer a question about them.
;; ------------------------------------------------------------------
;; Basic File Operations
;; ------------------------------------------------------------------

(defun che-files--digest-file (path)
  "Return the SHA-256 digest of the literal bytes at PATH."
  (with-temp-buffer
    (set-buffer-multibyte nil)
    (insert-file-contents-literally path)
    (secure-hash 'sha256 (current-buffer))))

(defun che-files--version-token (kind digest)
  "Return a stable public token for KIND and DIGEST."
  (if digest
      (format "%s:sha256:%s" kind digest)
    (symbol-name kind)))

(defun che-files--path-version (path &optional include-buffer)
  "Return a version record for canonical PATH.
When INCLUDE-BUFFER is non-nil, an unsaved visiting buffer is reported
as a distinct state so it can never be overwritten silently."
  (let ((buffer (and include-buffer (find-buffer-visiting path))))
    (cond
     ((and (buffer-live-p buffer)
           (buffer-modified-p buffer))
      (let ((digest (with-current-buffer buffer
                      (secure-hash 'sha256
                                   (buffer-substring-no-properties
                                    (point-min) (point-max))))))
        (list :kind 'modified-buffer
              :digest digest
              :size (with-current-buffer buffer (buffer-size))
              :version (che-files--version-token 'modified-buffer digest)
              :path path)))
     ((file-directory-p path)
      (list :kind 'directory :digest nil
            :size nil :version "directory" :path path))
     ((file-exists-p path)
      (let ((digest (che-files--digest-file path)))
        (list :kind 'file
              :digest digest
              :size (file-attribute-size (file-attributes path))
              :version (che-files--version-token 'file digest)
              :path path)))
     (t
      (list :kind 'absent :digest nil
            :size 0 :version "absent" :path path)))))

(defun che-files--same-version-p (left right)
  "Return non-nil when version records LEFT and RIGHT identify one state."
  (and left right
       (eq (if (che-file-observation-p left)
               (che-file-observation-kind left)
             (plist-get left :kind))
           (if (che-file-observation-p right)
               (che-file-observation-kind right)
             (plist-get right :kind)))
       (equal (if (che-file-observation-p left)
                  (che-file-observation-digest left)
                (plist-get left :digest))
              (if (che-file-observation-p right)
                  (che-file-observation-digest right)
                (plist-get right :digest)))))

(defun che-files--observation-plist (observation)
  "Return public plist projection of OBSERVATION."
  (list :path (che-file-observation-path observation)
        :kind (che-file-observation-kind observation)
        :digest (che-file-observation-digest observation)
        :size (che-file-observation-size observation)
        :observed-at (che-file-observation-observed-at observation)
        :session-id (che-file-observation-session-id observation)
        :turn-id (che-file-observation-turn-id observation)
        :run-id (che-file-observation-run-id observation)
        :version (che-file-observation-version observation)))

(defun che-files-read-set-to-alist (read-set)
  "Return a deterministic JSON-safe projection of READ-SET."
  (let (entries)
    (when (hash-table-p read-set)
      (maphash
       (lambda (path observation)
         (unless (and (stringp path)
                      (che-file-observation-p observation)
                      (equal path (che-file-observation-path observation)))
           (error "Invalid Agent file observation"))
         (push
          `((path . ,path)
            (kind . ,(symbol-name (che-file-observation-kind observation)))
            (digest . ,(che-file-observation-digest observation))
            (size . ,(che-file-observation-size observation))
            (observedAt . ,(che-file-observation-observed-at observation))
            (sessionId . ,(che-file-observation-session-id observation))
            (turnId . ,(che-file-observation-turn-id observation))
            (runId . ,(che-file-observation-run-id observation))
            (version . ,(che-file-observation-version observation)))
          entries))
       read-set))
    (vconcat
     (sort entries
           (lambda (left right)
             (string< (alist-get 'path left) (alist-get 'path right)))))))

(defun che-files-read-set-from-alist (data)
  "Rebuild a run-local read set from durable DATA."
  (unless (or (null data) (vectorp data) (listp data))
    (error "Invalid durable Agent read set"))
  (let ((read-set (make-hash-table :test 'equal)))
    (dolist (stored (append data nil))
      (let* ((get (lambda (key) (or (cdr (assq key stored))
                                    (cdr (assoc (symbol-name key) stored)))))
             (path (funcall get 'path))
             (kind-value (funcall get 'kind))
             (kind (and (stringp kind-value) (intern kind-value)))
             (digest (funcall get 'digest))
             (size (funcall get 'size))
             (observed-at (funcall get 'observedAt))
             (session-id (funcall get 'sessionId))
             (turn-id (funcall get 'turnId))
             (run-id (funcall get 'runId))
             (version (funcall get 'version)))
        (unless (and (stringp path) (file-name-absolute-p path)
                     (memq kind '(file directory absent modified-buffer))
                     (or (null digest) (stringp digest))
                     (or (null size) (and (integerp size) (>= size 0)))
                     (integerp observed-at) (>= observed-at 0)
                     (or (null session-id) (stringp session-id))
                     (or (null turn-id) (integerp turn-id) (stringp turn-id))
                     (or (null run-id) (stringp run-id))
                     (or (null version) (stringp version))
                     (not (gethash path read-set)))
          (error "Invalid durable Agent file observation"))
        (puthash
         path
         (che-file-observation-create
          :path path :kind kind :digest digest :size size
          :observed-at observed-at :session-id session-id
          :turn-id turn-id :run-id run-id :version version)
         read-set)))
    read-set))

(defun che-files--record-observation (path &optional version)
  "Record and return PATH's disk VERSION in the current read set."
  (let* ((canonical (che-files--resolved-path path))
         (state (or version (che-files--path-version canonical nil)))
         (observed
          (che-file-observation-create
           :path canonical
           :kind (plist-get state :kind)
           :digest (plist-get state :digest)
           :size (plist-get state :size)
           :observed-at (round (* 1000 (float-time)))
           :session-id (plist-get che-files-current-observation-context
                                  :session-id)
           :turn-id (plist-get che-files-current-observation-context :turn-id)
           :run-id (plist-get che-files-current-observation-context :run-id)
           :version (plist-get state :version))))
    (when (hash-table-p che-files-current-read-set)
      (puthash canonical observed che-files-current-read-set))
    observed))

(defun che-files--signal-consistency (type path message)
  "Signal consistency error TYPE for PATH with MESSAGE."
  (signal type (list (format "%s: %s" message path))))

(defun che-files--validate-observed-version (path &optional expected-version)
  "Validate PATH against the current run's read set.
EXPECTED-VERSION, when supplied by a caller, must match the version that
the runtime itself observed.  It cannot create an observation."
  (when che-files-enforce-read-set
    (unless (hash-table-p che-files-current-read-set)
      (error "File consistency enforcement requires a run-local read set"))
    (let* ((missing (make-symbol "missing"))
           (observed (gethash path che-files-current-read-set missing))
           (current (che-files--path-version path t)))
      ;; A missing destination is observed by the runtime at write time.  This
      ;; permits new files while retaining a state that can be revalidated.
      (when (and (eq observed missing)
                 (eq (plist-get current :kind) 'absent))
        (setq observed (che-files--record-observation path current)))
      (when (eq observed missing)
        (che-files--signal-consistency
         'che-files-file-not-read path "file-not-read"))
      (when (and expected-version
                 (not (equal expected-version
                             (che-file-observation-version observed))))
        (che-files--signal-consistency
         'che-files-version-mismatch path "version-mismatch"))
      (when (eq (plist-get current :kind) 'modified-buffer)
        (che-files--signal-consistency
         'che-files-stale-file path "stale-file (unsaved visiting buffer)"))
      (unless (che-files--same-version-p observed current)
        (che-files--signal-consistency
         'che-files-stale-file path "stale-file"))
      observed)))

(defun che-files--refresh-observation (path)
  "Refresh PATH in the current read set after a successful mutation."
  (che-files--record-observation
   path (che-files--path-version path nil)))

(defun che-files--refresh-clean-visiting-buffer (path)
  "Return PATH's visiting buffer after reconciling it with disk.
Reject every buffer with unsaved edits instead of overwriting it or entering
an interactive revert query."
  (when-let ((buffer (find-buffer-visiting path)))
    (when (buffer-modified-p buffer)
      (che-files--signal-consistency
       'che-files-stale-file path
       "stale-file (unsaved visiting buffer)"))
    (unless (verify-visited-file-modtime buffer)
      (with-current-buffer buffer
        (revert-buffer t t t)))
    buffer))

(defun che-files--validate-paths (paths)
  "Validate every canonical path in PATHS before any mutation begins."
  (dolist (path (delete-dups (copy-sequence paths)))
    (che-files--refresh-clean-visiting-buffer path)
    (che-files--validate-observed-version path)))

;;;###autoload
(defun che-files-read (path &optional offset limit encoding)
  "Read content of file at PATH.

OFFSET is the starting position (default 0).
LIMIT is max characters to read (default nil = all).
ENCODING specifies the file encoding (default utf-8).

Returns a plist with :content, :size, :lines, :encoding and the whole
file's own :file-bytes and :file-lines."
  (let* ((safe-path (che-files--safe-path-p path))
         (_ (che-files--check-size safe-path))
         (coding-system (or encoding 'utf-8)))
    (with-temp-buffer
      (let ((coding-system-for-read coding-system))
        (insert-file-contents safe-path))
      ;; The whole file's size and line count are measured before the slice is
      ;; cut.  Without them a model that receives a truncated read cannot tell
      ;; whether it has seen the file, how much is left, or where to continue.
      (let* ((total (list :file-bytes (buffer-size)
                          :file-lines (count-lines (point-min) (point-max)))))
        (when offset
          (delete-region 1 (min (1+ offset) (point-max))))
        (when limit
          (delete-region (min (1+ limit) (point-max)) (point-max)))
        (let* ((content (buffer-string))
               (version (che-files--record-observation
                         safe-path (che-files--path-version safe-path nil))))
          (append
           (list :content content
                 :size (length content)
                 :lines (count-lines (point-min) (point-max))
                 :encoding coding-system
                 :path safe-path
                 :version (che-file-observation-version version)
                 :version-info (che-files--observation-plist version))
           total))))))

;;;###autoload
(defun che-files-read-lines (path &optional start-line num-lines)
  "Read specific lines from file at PATH.

START-LINE is the first line to read (1-based, default 1).
NUM-LINES is how many lines to read (default nil = to end).

Returns a plist with :lines (list of strings), :start, :end, :total-lines."
  (let* ((safe-path (che-files--safe-path-p path))
         (_ (che-files--check-size safe-path))
         (requested-start (or start-line 1)))
    (with-temp-buffer
      (insert-file-contents safe-path)
      (let* ((total (count-lines (point-min) (point-max)))
             (start (max 1 (min requested-start (1+ total))))
             (end (if num-lines
                      (min (+ start num-lines -1) total)
                    total))
             (lines '()))
        (goto-char (point-min))
        (forward-line (1- start))
        (dotimes (_ (1+ (- end start)))
          (push (buffer-substring-no-properties
                 (line-beginning-position)
                 (line-end-position))
                lines)
          (forward-line 1))
        (let ((version (che-files--record-observation
                        safe-path (che-files--path-version safe-path nil))))
          (list :lines (nreverse lines)
              :start start
              :end end
              :total-lines total
              :path safe-path
              :version (che-file-observation-version version)
              :version-info (che-files--observation-plist version)))))))

;;;###autoload
(defun che-files-exists-p (path)
  "Check if file or directory at PATH exists."
  (let ((safe-path (che-files--safe-path-p path)))
    (list :exists (file-exists-p safe-path)
          :type (cond ((file-directory-p safe-path) 'directory)
                      ((file-regular-p safe-path) 'file)
                      (t 'other))
          :path safe-path)))

(defun che-files--normalize-list-pattern (pattern)
  "Normalize PATTERN for `che-files-list', converting leading-wildcard globs."
  (cond
   ((or (null pattern) (not (stringp pattern)) (string-empty-p pattern)
        (equal pattern "*"))
    ".*")
   ((string-prefix-p "*." pattern)
    (concat "\\." (regexp-quote (substring pattern 2)) "\\'"))
   ((string-prefix-p "*" pattern)
    (concat ".*" (regexp-quote (substring pattern 1))))
   (t pattern)))

;;;###autoload
(defun che-files-list (directory &optional pattern recursive)
  "List files in DIRECTORY.

PATTERN is an optional regex (or leading-wildcard glob) to filter filenames.
If RECURSIVE is non-nil, list recursively.

Returns a list of plists with :name, :path, :size, :mtime, :type."
  (let* ((safe-dir (che-files--safe-path-p directory))
         (filter-pattern (che-files--normalize-list-pattern pattern))
         (files '()))
    (if recursive
        (progn
          (dolist (full-path (directory-files-recursively safe-dir filter-pattern))
            (push (list :name (file-name-nondirectory full-path)
                        :path full-path
                        :size (file-attribute-size (file-attributes full-path))
                        :mtime (file-attribute-modification-time
                                (file-attributes full-path))
                        :type 'file)
                  files))
          (nreverse files))
      (progn
        (dolist (name (directory-files safe-dir nil filter-pattern))
          (unless (member name '("." ".."))
            (let ((full-path (expand-file-name name safe-dir)))
              (push (list :name name
                         :path full-path
                         :size (file-attribute-size
                                (file-attributes full-path))
                         :mtime (file-attribute-modification-time
                                 (file-attributes full-path))
                         :type (if (file-directory-p full-path)
                                  'directory
                                'file))
                    files))))
        (nreverse files)))))

;; ------------------------------------------------------------------
;; File Movement and Organization
;; ------------------------------------------------------------------

;;;###autoload
(defun che-files-move (source dest &optional overwrite expected-source-version expected-dest-version)
  "Move or rename file from SOURCE to DEST.
If OVERWRITE is non-nil, overwrite existing file at DEST."
  (let ((safe-source (che-files--safe-path-p source))
        (safe-dest (che-files--safe-path-p dest)))
    (che-files--validate-observed-version safe-source expected-source-version)
    (che-files--validate-observed-version safe-dest expected-dest-version)
    (when (and (file-exists-p safe-dest) (not overwrite))
      (error "Destination exists and overwrite is nil: %s" safe-dest))
    (che-files--validate-observed-version safe-source expected-source-version)
    (che-files--validate-observed-version safe-dest expected-dest-version)
    (rename-file safe-source safe-dest overwrite)
    (let ((source-version (che-files--refresh-observation safe-source))
          (dest-version (che-files--refresh-observation safe-dest)))
      (list :source safe-source
            :destination safe-dest
            :operation 'move
            :source-version (che-file-observation-version source-version)
            :version (che-file-observation-version dest-version)))))

;;;###autoload
(defun che-files-copy (source dest &optional overwrite)
  "Copy file from SOURCE to DEST.
If OVERWRITE is non-nil, overwrite existing file at DEST."
  (let ((safe-source (che-files--safe-path-p source))
        (safe-dest (che-files--safe-path-p dest)))
    (when (and (file-exists-p safe-dest) (not overwrite))
      (error "Destination exists and overwrite is nil: %s" safe-dest))
    (copy-file safe-source safe-dest overwrite)
    (list :source safe-source
          :destination safe-dest
          :operation 'copy)))

;;;###autoload
(defun che-files-delete (path &optional recursive expected-version)
  "Delete file or directory at PATH.
If RECURSIVE is non-nil and PATH is a directory, delete recursively."
  (let ((safe-path (che-files--safe-path-p path)))
    (che-files--validate-observed-version safe-path expected-version)
    (if (file-directory-p safe-path)
        (delete-directory safe-path recursive)
      (delete-file safe-path))
    (let ((version (che-files--refresh-observation safe-path)))
      (list :path safe-path
            :operation 'delete
            :recursive recursive
            :version (che-file-observation-version version)))))

;;;###autoload
(defun che-files-mkdir (path &optional parents)
  "Create directory at PATH.
If PARENTS is non-nil, create parent directories as needed."
  (let ((safe-path (che-files--safe-path-p path)))
    (make-directory safe-path parents)
    (list :path safe-path
          :operation 'mkdir
          :parents parents)))

;; ------------------------------------------------------------------
;; Search Operations
;; ------------------------------------------------------------------

;;;###autoload
(defun che-files-grep (terms path &optional context-lines mode)
  "Search literal TERMS in file at PATH using MODE.

Matching is case-sensitive and line-local.
CONTEXT-LINES specifies lines of context around each match (default 2).

Returns a list of match plists with :line-num, :content, :context-before, 
:context-after, :match-start, :match-end."
  (let* ((query (che-search-query-normalize terms mode))
         (safe-path (che-files--safe-path-p path))
         (_ (che-files--check-size safe-path))
         (context (min 20 (max 0 (or context-lines 2))))
         (limit (max 1 che-files-search-max-matches))
         (count 0)
         (result-bytes 0)
         (truncated nil)
         reason
         (matches '()))
    (with-temp-buffer
      ;; The file may grow after the stat; bound the actual read as well.
      ;; Search physical file contents, never expand compressed/encrypted
      ;; handlers behind the pre-read byte limit. Normal decoding remains.
      (let ((file-name-handler-alist nil)
            (coding-system-for-read 'utf-8-unix))
        (insert-file-contents safe-path nil 0 (1+ che-files-max-size)))
      (when (> (buffer-size) che-files-max-size)
        (error "File grew beyond the search size limit"))
      (che-files--check-size safe-path)
      (goto-char (point-min))
      (let ((line-num 1))
        (while (and (not (eobp)) (< count limit) (not reason))
          (let* ((line-start (line-beginning-position))
                 (line-end (line-end-position))
                 (line-content (buffer-substring line-start line-end))
                 (span (che-search-query-span query line-content)))
            (when span
              (let* ((match-start (car span))
                     (match-end (cdr span))
                     (before (che-files--context-at-point context 'before))
                     (after (che-files--context-at-point context 'after))
                     (size (+ (string-bytes line-content)
                              (string-bytes before) (string-bytes after))))
                ;; Repeated contexts must not multiply a bounded file into
                ;; an unbounded tool result or model history.
                (if (> (+ result-bytes size) 65536)
                    (setq reason "output-limit")
                  (cl-incf count)
                  (cl-incf result-bytes size)
                  (push (list :line-num line-num :content line-content
                              :match-start match-start :match-end match-end
                              :context-before before :context-after after)
                        matches)))))
          (forward-line 1)
          (cl-incf line-num))
        (setq truncated (or reason (not (eobp))))))
    (append query (list :path safe-path
          :match-count (length matches)
          :truncated (and truncated t) :limit-reason reason
          :context-lines context :result-bytes result-bytes
          :matches (nreverse matches)))))

(defun che-files--context-at-point (num-lines direction)
  "Read context around the current line without rescanning the file prefix."
  (save-excursion
    (beginning-of-line)
    (if (eq direction 'before)
        (let ((end (point)))
          (forward-line (- num-lines))
          (buffer-substring (point) end))
      (forward-line 1)
      (let ((start (point)))
        (forward-line num-lines)
        (buffer-substring start (point))))))

;;;###autoload
(defun che-files-find (directory terms &optional filename-suffix include-ignored mode)
  "Recursively search literal TERMS in DIRECTORY using MODE.

FILENAME-SUFFIX optionally filters basenames by literal suffix.
Returns a list of file paths with matches."
  (let* ((query (che-search-query-normalize terms mode))
         (safe-dir (che-files--safe-path-p directory))
         (pending (list safe-dir))
         (entries 0) (bytes 0) (scanned 0) (matched 0)
         (skipped 0) reason results)
    (unless (or (null filename-suffix)
                (and (stringp filename-suffix) (<= 1 (length filename-suffix) 1024)))
      (error "Invalid literal filename suffix"))
    (while (and pending (not reason))
      (let* ((dir (pop pending))
             (leaves (directory-files
                      dir t directory-files-no-dot-files-regexp t
                      (1+ (max 0 (- che-files-search-max-entries entries))))))
        (while (and leaves (not reason))
          (let ((file (pop leaves)))
            (if (>= entries che-files-search-max-entries)
                (setq reason "entry-limit")
              (cl-incf entries)
              (cond
               ((file-symlink-p file) (cl-incf skipped))
               ((file-directory-p file)
                (when (or (eq include-ignored t)
                          (not (member (file-name-nondirectory file)
                                       che-files-search-ignored-directory-names)))
                  (push file pending)))
               ((and (file-regular-p file) (not (backup-file-name-p file))
                     (or (null filename-suffix)
                         (string-suffix-p filename-suffix (file-name-nondirectory file))))
                (condition-case nil
                    (let* ((safe-file (che-files--safe-path-p file))
                           (_ (che-files--check-size safe-file))
                           (room (min che-files-max-size
                                      (- che-files-search-max-bytes bytes))))
                      (if (<= room 0)
                          (setq reason "byte-limit")
                        (with-temp-buffer
                          (insert-file-contents-literally safe-file nil 0 (1+ room))
                          (if (> (buffer-size) room)
                              (setq reason "byte-limit")
                            (cl-incf bytes (buffer-size))
                            (cl-incf scanned)
                            (if (search-forward "\0" (min (point-max) 4097) t)
                                (cl-incf skipped)
                              (let ((decoded (decode-coding-string
                                              (string-as-unibyte (buffer-string))
                                              'utf-8-unix t)))
                                (erase-buffer)
                                (insert decoded))
                              (goto-char (point-min))
                              (let (found)
                                (while (and (not found) (not (eobp)))
                                  (setq found (che-search-query-span
                                               query (buffer-substring-no-properties
                                                      (line-beginning-position)
                                                      (line-end-position))))
                                  (forward-line 1))
                                (when found
                                  (push file results)
                                  (when (>= (cl-incf matched) che-files-search-max-matches)
                                    (setq reason "match-limit")))))))))
                  (error (cl-incf skipped))))))))))
    (append query (list :directory safe-dir
          :filename-suffix filename-suffix
          :match-count (length results)
          :skipped-files skipped
          :visited-entries entries :scanned-files scanned :scanned-bytes bytes
          :truncated (and reason t) :limit-reason reason
          :ignored-directory-names (unless (eq include-ignored t)
                                     che-files-search-ignored-directory-names)
          :matches (nreverse results)))))

;; ------------------------------------------------------------------
;; Content Extraction and Slicing
;; ------------------------------------------------------------------

;;;###autoload
(defun che-files-extract (path start end)
  "Extract content from PATH between START and END positions.
START and END can be:
- Integers (character positions)
- Plists with :line and :column
- Line numbers (if integer and small)

Returns a plist with :content, :start, :end, :length."
  (let* ((safe-path (che-files--safe-path-p path))
         (start-pos (che-files--normalize-position start safe-path))
         (end-pos (che-files--normalize-position end safe-path)))
    (with-temp-buffer
      (insert-file-contents safe-path)
      (let ((content (buffer-substring start-pos end-pos)))
        (list :content content
              :start start-pos
              :end end-pos
              :length (length content)
              :path safe-path)))))

(defun che-files--normalize-position (pos path)
  "Convert POS to buffer position.
POS can be :line/:column plist, line number, or character position."
  (cond
   ((integerp pos)
    (if (< pos 1000)  ; Assume line number if small
        (with-temp-buffer
          (insert-file-contents path)
          (goto-char (point-min))
          (forward-line (1- pos))
          (point))
      pos))
   ((and (listp pos) (plist-get pos :line))
    (with-temp-buffer
      (insert-file-contents path)
      (goto-char (point-min))
      (forward-line (1- (plist-get pos :line)))
      (when (plist-get pos :column)
        (forward-char (plist-get pos :column)))
      (point)))
   (t (error "Invalid position specification: %s" pos))))

;;;###autoload
(defun che-files-head (path n)
  "Get first N lines of file at PATH."
  (che-files-read-lines path 1 n))

;;;###autoload
(defun che-files-tail (path n)
  "Get last N lines of file at PATH."
  (let* ((safe-path (che-files--safe-path-p path))
         (total (with-temp-buffer
                  (insert-file-contents safe-path)
                  (count-lines (point-min) (point-max)))))
    (che-files-read-lines path (max 1 (- total n -1)) n)))

;;;###autoload
(defun che-files-slice (path line-ranges)
  "Extract specific line ranges from PATH.
LINE-RANGES is a list of (start-line . end-line) cons cells.
Useful for extracting non-contiguous sections.

Returns a plist with :slices (list of :content, :start, :end)."
  (let* ((safe-path (che-files--safe-path-p path))
         (slices '()))
    (with-temp-buffer
      (insert-file-contents safe-path)
      (dolist (range line-ranges)
        (let ((start (car range))
              (end (cdr range)))
          (goto-char (point-min))
          (forward-line (1- start))
          (let ((slice-start (point)))
            (forward-line (1+ (- end start)))
            (push (list :content (buffer-substring slice-start (point))
                       :start-line start
                       :end-line end)
                  slices)))))
    (list :path safe-path
          :slices (nreverse slices))))

;; ------------------------------------------------------------------
;; Content Modification
;; ------------------------------------------------------------------

;;;###autoload
(defun che-files-write (path content &optional append encoding expected-version)
  "Write CONTENT to file at PATH.
If APPEND is non-nil, append to existing content.
ENCODING specifies the file encoding (default utf-8)."
  (let ((safe-path (che-files--safe-path-p path))
        (coding-system (or encoding 'utf-8)))
    (che-files--ensure-direct-edit-path safe-path)
    (che-files--refresh-clean-visiting-buffer safe-path)
    (che-files--validate-observed-version safe-path expected-version)
    (make-directory (file-name-directory safe-path) t)
    (with-temp-buffer
      (when (and append (file-exists-p safe-path))
        (insert-file-contents safe-path))
      (goto-char (point-max))
      (insert content)
      (let ((observed (che-files--validate-observed-version
                       safe-path expected-version))
            (coding-system-for-write coding-system))
        (write-region (point-min) (point-max) safe-path nil nil nil
                      (and observed
                           (eq (che-file-observation-kind observed) 'absent)
                           'excl))))
    (let ((version (che-files--refresh-observation safe-path)))
      (che-files--refresh-clean-visiting-buffer safe-path)
      (list :path safe-path
            :operation (if append 'append 'write)
            :bytes-written (length content)
            :encoding coding-system
            :version (che-file-observation-version version)))))

(defun che-files--line-number-at-position (content position)
  "Return the 1-based line number for POSITION within CONTENT."
  (1+ (cl-count ?\n (substring content 0 position))))

(defun che-files--collect-replace-matches (content search regexp)
  "Collect SEARCH matches from CONTENT.
When REGEXP is non-nil, treat SEARCH as a regular expression."
  (condition-case err
      (with-temp-buffer
        (insert content)
        (goto-char (point-min))
        (let ((case-fold-search nil)
              matches)
          (while (if regexp
                     (re-search-forward search nil t)
                   (search-forward search nil t))
            (push (list :start (match-beginning 0)
                        :end (match-end 0)
                        :line (line-number-at-pos (match-beginning 0)))
                  matches))
          (nreverse matches)))
    (invalid-regexp
     (error "Replace failed: invalid regexp %S" search))))

(defun che-files--validate-replace-pattern (search regexp)
  "Validate SEARCH before replace operations.
When REGEXP is non-nil, SEARCH must be a valid regexp that cannot match
the empty string."
  (unless (stringp search)
    (error "Replace failed: search text must be a string"))
  (when (string-empty-p search)
    (error "Replace failed: empty search text is not allowed"))
  (when regexp
    (condition-case nil
        (when (string-match-p search "")
          (error "Replace failed: regexp %S matches empty text" search))
      (invalid-regexp
       (error "Replace failed: invalid regexp %S" search)))))

(defun che-files--replace-scope-label (line-hint)
  "Return a human-readable scope label for LINE-HINT."
  (if line-hint
      (format " on line %d" line-hint)
    ""))

(defun che-files--validate-replace-selectors (all expected-count line-hint)
  "Validate ALL, EXPECTED-COUNT and LINE-HINT selector values."
  (when (and expected-count
             (not (and (integerp expected-count)
                       (> expected-count 0))))
    (error "Replace failed: expected_count must be a positive integer"))
  (when (and line-hint
             (not (and (integerp line-hint)
                       (> line-hint 0))))
    (error "Replace failed: line_hint must be a positive integer"))
  (when (and expected-count all)
    (error "Replace failed: all and expected_count cannot be combined")))

(defun che-files--signal-edit-error (format-string &rest args)
  "Signal a stable direct-edit error using FORMAT-STRING and ARGS."
  (error "Edit failed: %s" (apply #'format format-string args)))

(defun che-files--normalize-edit-error (err)
  "Re-signal ERR inside the stable direct-edit error family."
  (let ((message (error-message-string err)))
    (if (or (memq (car err) '(che-files-file-not-read
                              che-files-stale-file
                              che-files-version-mismatch))
            (string-prefix-p "Edit failed:" message))
        (signal (car err) (cdr err))
      (che-files--signal-edit-error "%s" message))))

(defmacro che-files--with-edit-errors (&rest body)
  "Run BODY and normalize unexpected direct-edit failures."
  `(condition-case err
       (progn ,@body)
     (error
      (che-files--normalize-edit-error err))))

(defconst che-files--fuzzy-fold-alist
  '(("\u201C" . "\"") ("\u201D" . "\"") ("\u201E" . "\"") ("\u201F" . "\"")
    ("\u2018" . "'") ("\u2019" . "'") ("\u201A" . "'") ("\u201B" . "'")
    ("\u2014" . "-") ("\u2013" . "-") ("\u2015" . "-")
    ("\u2026" . "...")
    ("\u00A0" . " ") ("\u2007" . " ") ("\u202F" . " ")
    ("\uFEFF" . ""))
  "Character folds applied by fuzzy replace matching.")

(defun che-files--fuzzy-normalize-line (line level)
  "Normalize LINE for fuzzy matching at LEVEL.
Level 1 strips trailing whitespace.  Level 2 also folds Unicode
punctuation and spacing to ASCII.  Level 3 also strips leading
whitespace."
  (let ((result (string-trim-right line)))
    (when (>= level 2)
      (dolist (pair che-files--fuzzy-fold-alist)
        (setq result (replace-regexp-in-string
                      (regexp-quote (car pair))
                      (cdr pair)
                      result
                      t
                      t))))
    (when (>= level 3)
      (setq result (string-trim-left result)))
    result))

(defun che-files--fuzzy-line-matches (content search-lines level)
  "Return 0-based line indices where SEARCH-LINES match CONTENT at LEVEL.
Matching is line based: every search line must equal the
corresponding content line after normalization."
  (let* ((content-lines (split-string content "\n"))
         (needle-count (length search-lines))
         (normalized-needle
          (mapcar (lambda (line)
                    (che-files--fuzzy-normalize-line line level))
                  search-lines))
         (total (length content-lines))
         (matches nil)
         (index 0))
    (when (and (> needle-count 0) (>= total needle-count))
      (while (<= index (- total needle-count))
        (when (cl-every
               (lambda (content-line needle-line)
                 (string= (che-files--fuzzy-normalize-line content-line level)
                          needle-line))
               (seq-take (nthcdr index content-lines) needle-count)
               normalized-needle)
          (push index matches))
        (setq index (1+ index))))
    (nreverse matches)))

(defun che-files--line-index-region (content index line-count)
  "Return a match plist covering LINE-COUNT lines of CONTENT from INDEX.
The region includes the trailing newline of the last line, reported
as :eol, so replacements can preserve the file line ending style."
  (with-temp-buffer
    (insert content)
    (goto-char (point-min))
    (forward-line index)
    (let ((start (point)))
      (forward-line (1- line-count))
      (let* ((line-end (line-end-position))
             (has-newline (< line-end (point-max)))
             (crlf (and (> line-end start)
                        (eq (char-before line-end) ?\r)))
             (eol (if has-newline
                      (if crlf "\r\n" "\n")
                    "")))
        (list :start start
              :end (if has-newline (1+ line-end) line-end)
              :line (1+ index)
              :eol eol)))))

(defun che-files--cascade-replace-matches (content search)
  "Return (MATCHES . MODE) for SEARCH in CONTENT via the fuzzy cascade.
Modes are tried in order: whitespace, unicode, indentation.  The
first mode yielding any candidate wins.  Returns nil when nothing
matches at any level."
  (let ((search-lines (split-string search "\n"))
        (modes '(whitespace unicode indentation))
        (level 1)
        (found nil))
    (while (and (<= level 3) (null found))
      (let ((indices (che-files--fuzzy-line-matches content search-lines level)))
        (when indices
          (setq found
                (cons (mapcar (lambda (index)
                                (che-files--line-index-region
                                 content index (length search-lines)))
                              indices)
                      (nth (1- level) modes)))))
      (setq level (1+ level)))
    found))

(defun che-files--replace-content (content search replace &optional all expected-count regexp line-hint)
  "Return updated CONTENT after replacing SEARCH with REPLACE."
  (che-files--validate-replace-pattern search regexp)
  (unless (stringp replace)
    (error "Replace failed: replacement text must be a string"))
  (che-files--validate-replace-selectors all expected-count line-hint)
  (let* ((case-fold-search nil)
         (matches (che-files--collect-replace-matches content search regexp))
         (match-mode 'exact))
    (when (and (not regexp) (null matches))
      (let ((cascaded (che-files--cascade-replace-matches content search)))
        (when cascaded
          (setq matches (car cascaded)
                match-mode (cdr cascaded))
          ;; Keep the file line ending convention inside the replaced block.
          (when (and (string-match-p "\r\n" content)
                     (not (string-match-p "\r" replace)))
            (setq replace (replace-regexp-in-string "\n" "\r\n" replace t t))))))
    (let* ((filtered (if line-hint
                         (seq-filter (lambda (match)
                                       (= (plist-get match :line) line-hint))
                                     matches)
                       matches))
           (match-count (length filtered))
           (scope-label (che-files--replace-scope-label line-hint))
           (selected (cond
                      ((zerop match-count)
                       (error "Replace failed: no matches for %S%s" search scope-label))
                      (expected-count
                       (unless (= match-count expected-count)
                         (error "Replace failed: expected %d matches for %S%s but found %d"
                                expected-count search scope-label match-count))
                       filtered)
                      (all
                       filtered)
                      ((> match-count 1)
                       (error "Replace failed: %d matches for %S%s; refine the search or use expected_count/all"
                              match-count search scope-label))
                      (t
                       (list (car filtered))))))
      (with-temp-buffer
        (insert content)
        (dolist (match (reverse selected))
          (goto-char (plist-get match :start))
          (if regexp
              (progn
                (re-search-forward search (plist-get match :end) t)
                (replace-match replace t nil))
            (delete-region (plist-get match :start)
                           (plist-get match :end))
            (goto-char (plist-get match :start))
            (insert (if (eq match-mode 'exact)
                        replace
                      (concat replace (or (plist-get match :eol) ""))))))
        (let ((updated-content (buffer-string)))
          (when (string= updated-content content)
            (error "Replace failed: replacement would not change file content"))
          (list :content updated-content
                :replacements-made (length selected)
                :match-count match-count
                :match-mode match-mode))))))

(defun che-files--with-diff (path original-content new-content operation &optional extra)
  "Build a result plist for PATH from ORIGINAL-CONTENT to NEW-CONTENT."
  (let ((diff (che-files--diff-strings path original-content new-content)))
    (append
     (list :path path
           :operation operation
           :diff diff)
     extra)))

;;;###autoload
(defun che-files-replace (path search replace &optional all expected-count regexp line-hint expected-version)
  "Replace SEARCH pattern with REPLACE text in file at PATH.
SEARCH is matched literally unless REGEXP is non-nil.
When ALL is non-nil, replace all matches.
When EXPECTED-COUNT is non-nil, require exactly that many matches.
When LINE-HINT is non-nil, only consider matches on that line."
  (che-files--with-edit-errors
    (let* ((safe-path (che-files--safe-path-p path))
           (_ (che-files--validate-observed-version safe-path expected-version))
           (original-content (che-files--read-edit-target-content safe-path))
           (result (che-files--replace-content
                    original-content search replace all expected-count regexp line-hint))
           (new-content (plist-get result :content)))
      (che-files--validate-observed-version safe-path expected-version)
      (with-temp-file safe-path
        (insert new-content))
      (let ((version (che-files--refresh-observation safe-path)))
        (che-files--refresh-clean-visiting-buffer safe-path)
        (che-files--with-diff
         safe-path
         original-content
         new-content
         'replace
         (append
          (list :replacements-made (plist-get result :replacements-made)
                :search search
                :replace replace
                :version (che-file-observation-version version))
          (let ((mode (plist-get result :match-mode)))
            (and mode
                 (not (eq mode 'exact))
                 (list :match-mode mode)))))))))

;;;###autoload
(defun che-files-insert-at (path position text &optional expected-version)
  "Insert TEXT at POSITION in file at PATH.
POSITION can be :beginning, :end, a line number, or a character position."
  (che-files--with-edit-errors
    (let ((safe-path (che-files--safe-path-p path)))
      (che-files--validate-observed-version safe-path expected-version)
      (with-temp-buffer
        (insert (che-files--read-edit-target-content safe-path))
        (cond
         ((eq position :beginning)
          (goto-char (point-min)))
         ((eq position :end)
          (goto-char (point-max)))
         ((and (integerp position)
               (> position 0))
          (goto-char (point-min))
          (forward-line (1- position)))
         (t
          (che-files--signal-edit-error
           "insert position must be :beginning, :end, or a positive integer")))
        (insert text)
        (che-files--validate-observed-version safe-path expected-version)
        (write-region (point-min) (point-max) safe-path))
      (let ((version (che-files--refresh-observation safe-path)))
        (che-files--refresh-clean-visiting-buffer safe-path)
        (list :path safe-path
              :operation 'insert
              :position position
              :bytes-inserted (length text)
              :version (che-file-observation-version version))))))

(defun che-files--split-content-lines (content)
  "Return CONTENT as a plist with line data."
  (let* ((ends-with-newline (string-suffix-p "\n" content))
         (raw-lines (split-string content "\n" nil)))
    (when (and ends-with-newline raw-lines)
      (setq raw-lines (butlast raw-lines)))
    (list :lines raw-lines
          :ends-with-newline ends-with-newline)))

(defun che-files--join-content-lines (state)
  "Join line STATE back into a string."
  (let ((lines (plist-get state :lines)))
    (if (null lines)
        ""
      (let ((body (string-join lines "\n")))
        (if (plist-get state :ends-with-newline)
            (concat body "\n")
          body)))))

(defun che-files--patch-operation-content (operation)
  "Return OPERATION content with patch newline semantics."
  (che-files--join-content-lines
   (list :lines (if (string-empty-p (plist-get operation :content))
                    nil
                  (split-string (plist-get operation :content) "\n"))
         :ends-with-newline (plist-get operation :ends-with-newline))))

(defun che-files--no-newline-marker-p (line)
  "Return non-nil when LINE is a patch no-newline marker."
  (or (equal line "*** End of File")
      (equal line "\\ No newline at end of file")))

(defun che-files--patch-metadata-line-p (line)
  "Return non-nil when LINE is ignorable patch metadata."
  (or (string-prefix-p "diff --git " line)
      (string-prefix-p "index " line)
      (string-prefix-p "--- " line)
      (string-prefix-p "+++ " line)
      (string-prefix-p "old mode " line)
      (string-prefix-p "new mode " line)
      (string-prefix-p "deleted file mode " line)
      (string-prefix-p "new file mode " line)
      (string-prefix-p "similarity index " line)
      (string-prefix-p "rename from " line)
      (string-prefix-p "rename to " line)))

(defun che-files--valid-hunk-line-p (line)
  "Return non-nil when LINE is a valid unified diff hunk payload line."
  (and (> (length line) 0)
       (member (substring line 0 1) '(" " "+" "-"))))

(defun che-files--subsequence-match-positions (haystack needle)
  "Return all positions where NEEDLE appears in HAYSTACK."
  (let ((haystack-length (length haystack))
        (needle-length (length needle))
        positions)
    (cond
     ((zerop needle-length)
      (setq positions nil))
     (t
      (dotimes (index (1+ (- haystack-length needle-length)))
        (when (equal (cl-subseq haystack index (+ index needle-length)) needle)
          (push index positions)))))
    (nreverse positions)))

(defun che-files--patch-hunk-old-lines (hunk-lines)
  "Return the source-side lines for HUNK-LINES."
  (let (result)
    (dolist (line hunk-lines)
      (let ((prefix (substring line 0 1))
            (text (substring line 1)))
        (when (member prefix '(" " "-"))
          (push text result))))
    (nreverse result)))

(defun che-files--patch-hunk-new-lines (hunk-lines)
  "Return the destination-side lines for HUNK-LINES."
  (let (result)
    (dolist (line hunk-lines)
      (let ((prefix (substring line 0 1))
            (text (substring line 1)))
        (when (member prefix '(" " "+"))
          (push text result))))
    (nreverse result)))

(defun che-files--actual-hunk-counts (hunk-lines)
  "Return actual old and new line counts for HUNK-LINES."
  (list :old-count (length (che-files--patch-hunk-old-lines hunk-lines))
        :new-count (length (che-files--patch-hunk-new-lines hunk-lines))))

(defun che-files--effective-hunk-header-data (hunk)
  "Return HUNK header data adjusted to actual payload counts."
  (when-let ((header-data (plist-get hunk :header-data)))
    (let ((actual-counts (che-files--actual-hunk-counts (plist-get hunk :lines))))
      (list :old-start (plist-get header-data :old-start)
            :new-start (plist-get header-data :new-start)
            :old-count (plist-get actual-counts :old-count)
            :new-count (plist-get actual-counts :new-count)))))

(defun che-files--apply-hunk-to-lines (lines hunk-lines)
  "Apply HUNK-LINES to LINES and return updated lines."
  (let* ((old-lines (che-files--patch-hunk-old-lines hunk-lines))
         (new-lines (che-files--patch-hunk-new-lines hunk-lines))
         (positions (che-files--subsequence-match-positions lines old-lines)))
    (cond
     ((null old-lines)
      (error "Patch hunk has no matchable source context"))
     ((null positions)
      (error "Patch hunk could not be applied"))
     ((> (length positions) 1)
      (error "Patch hunk is ambiguous"))
     (t
      (let ((start (car positions)))
        (append (cl-subseq lines 0 start)
                new-lines
                (cl-subseq lines (+ start (length old-lines)))))))))

(defun che-files--valid-hunk-header-p (header)
  "Return non-nil when HEADER is a supported unified diff hunk header."
  (or (equal header "@@")
      (che-files--parse-hunk-header header)))

(defun che-files--parse-hunk-header (header)
  "Parse unified diff HUNK HEADER."
  (when (string-match
         "^@@ -\\([0-9]+\\)\\(?:,\\([0-9]+\\)\\)? +\\+\\([0-9]+\\)\\(?:,\\([0-9]+\\)\\)? @@"
         header)
    (list :old-start (string-to-number (match-string 1 header))
          :old-count (if (match-string 2 header)
                         (string-to-number (match-string 2 header))
                       1)
          :new-start (string-to-number (match-string 3 header))
          :new-count (if (match-string 4 header)
                         (string-to-number (match-string 4 header))
                       1))))

(defun che-files--choose-hunk-position (positions preferred-start)
  "Choose from POSITIONS using PREFERRED-START when possible."
  (cond
   ((null positions)
    nil)
   ((null preferred-start)
    (if (= (length positions) 1)
        (car positions)
      :ambiguous))
   ((member preferred-start positions)
    preferred-start)
   ((= (length positions) 1)
    (car positions))
   (t
    :ambiguous)))

(defun che-files--apply-hunk-to-lines-at-position (lines hunk-lines preferred-start)
  "Apply HUNK-LINES to LINES using PREFERRED-START when possible."
  (let* ((old-lines (che-files--patch-hunk-old-lines hunk-lines))
         (new-lines (che-files--patch-hunk-new-lines hunk-lines))
         (positions (che-files--subsequence-match-positions lines old-lines))
         (start (che-files--choose-hunk-position positions preferred-start)))
    (cond
     ((null old-lines)
      (if (and (integerp preferred-start)
               (>= preferred-start 0)
               (<= preferred-start (length lines)))
          (append (cl-subseq lines 0 preferred-start)
                  new-lines
                  (cl-subseq lines preferred-start))
        (error "Patch hunk could not be applied")))
     ((null start)
      (error "Patch hunk could not be applied"))
     ((eq start :ambiguous)
      (error "Patch hunk is ambiguous"))
     (t
      (append (cl-subseq lines 0 start)
              new-lines
              (cl-subseq lines (+ start (length old-lines))))))))

(defun che-files--parse-apply-patch (patch-text)
  "Parse PATCH-TEXT in structured apply_patch format."
  (let* ((lines (split-string patch-text "\n"))
         (index 0)
         (saw-end-patch nil)
         operations)
    (unless (equal (nth index lines) "*** Begin Patch")
      (error "apply_patch verification failed: missing *** Begin Patch"))
    (setq index (1+ index))
    (while (< index (length lines))
      (let ((line (nth index lines)))
        (cond
         ((equal line "*** End Patch")
          (setq saw-end-patch t)
          (setq index (length lines)))
         ((string-prefix-p "*** Add File: " line)
          (let ((path (string-remove-prefix "*** Add File: " line))
                file-lines
                ends-with-newline)
            (setq index (1+ index))
            (setq ends-with-newline t)
            (while (and (< index (length lines))
                        (not (string-prefix-p "*** " (nth index lines)))
                        (not (che-files--no-newline-marker-p (nth index lines))))
              (let ((payload (nth index lines)))
                (unless (string-prefix-p "+" payload)
                  (error "apply_patch verification failed: invalid add line"))
                (push (substring payload 1) file-lines))
              (setq index (1+ index)))
            (when (and (< index (length lines))
                       (che-files--no-newline-marker-p (nth index lines)))
              (setq ends-with-newline nil)
              (setq index (1+ index)))
            (push (list :type 'add
                        :path path
                        :content (string-join (nreverse file-lines) "\n")
                        :ends-with-newline ends-with-newline)
                  operations)))
         ((string-prefix-p "*** Delete File: " line)
          (push (list :type 'delete
                      :path (string-remove-prefix "*** Delete File: " line))
                operations)
          (setq index (1+ index)))
         ((string-prefix-p "*** Update File: " line)
          (let ((path (string-remove-prefix "*** Update File: " line))
                move-to
                hunks
                ends-with-newline-specified
                ends-with-newline)
            (setq index (1+ index))
            (when (and (< index (length lines))
                       (string-prefix-p "*** Move to: " (nth index lines)))
              (setq move-to (string-remove-prefix "*** Move to: " (nth index lines)))
              (setq index (1+ index)))
            (while (and (< index (length lines))
                        (che-files--patch-metadata-line-p (nth index lines)))
              (setq index (1+ index)))
            (while (and (< index (length lines))
                        (string-prefix-p "@@" (nth index lines)))
                (let ((header (nth index lines))
                    hunk-lines
                    header-data)
                (unless (che-files--valid-hunk-header-p header)
                  (error "apply_patch verification failed: invalid hunk header %S" header))
                (setq header-data (che-files--parse-hunk-header header))
                (setq index (1+ index))
                (while (and (< index (length lines))
                            (not (string-prefix-p "@@" (nth index lines)))
                            (not (string-prefix-p "*** " (nth index lines)))
                            (not (che-files--no-newline-marker-p (nth index lines))))
                  (let ((hunk-line (nth index lines)))
                    (unless (che-files--valid-hunk-line-p hunk-line)
                      (error "apply_patch verification failed: invalid hunk line %S" hunk-line))
                    (push hunk-line hunk-lines))
                  (setq index (1+ index)))
                (when (and (< index (length lines))
                           (che-files--no-newline-marker-p (nth index lines)))
                  (setq ends-with-newline-specified t)
                  (setq ends-with-newline nil)
                  (setq index (1+ index)))
                (push (list :header header
                            :header-data header-data
                            :lines (nreverse hunk-lines))
                      hunks)))
            (when (and (null hunks)
                       (null move-to))
              (error "apply_patch verification failed: update file requires at least one hunk"))
            (push (list :type 'update
                        :path path
                        :move-to move-to
                        :ends-with-newline-specified ends-with-newline-specified
                        :ends-with-newline ends-with-newline
                        :hunks (nreverse hunks))
                  operations)))
         ((string-empty-p line)
          (setq index (1+ index)))
         (t
          (error "apply_patch verification failed: unexpected line %S" line)))))
    (unless saw-end-patch
      (error "apply_patch verification failed: missing *** End Patch"))
    (nreverse operations)))

(defun che-files--with-apply-patch-errors (fn)
  "Run FN and normalize patch application errors."
  (condition-case err
      (funcall fn)
    (error
     (let ((message (error-message-string err)))
       (if (or (memq (car err) '(che-files-file-not-read
                                 che-files-stale-file
                                 che-files-version-mismatch))
               (string-prefix-p "apply_patch verification failed:" message))
           (signal (car err) (cdr err))
         (error "apply_patch verification failed: %s" message))))))

(defun che-files--diff-split-lines (text)
  "Split TEXT into lines, dropping the phantom line after a trailing newline."
  (let ((lines (split-string (or text "") "\n")))
    (if (and lines (string-empty-p (car (last lines))))
        (butlast lines)
      lines)))

(defun che-files--diff-ops (old-lines new-lines)
  "Return the line edit script from OLD-LINES to NEW-LINES.
Each op is (type line old-no new-no) with 1-based line numbers;
old-no is nil for additions and new-no is nil for deletions."
  (let* ((old-v (vconcat old-lines))
         (new-v (vconcat new-lines))
         (n (length old-v))
         (m (length new-v)))
    (if (> (* n m) 1000000)
        ;; Too large for the LCS table; fall back to a whole-file change.
        (append (cl-loop for i from 0 below n
                         collect (list 'delete (aref old-v i) (1+ i) nil))
                (cl-loop for j from 0 below m
                         collect (list 'add (aref new-v j) nil (1+ j))))
      (let ((table (make-vector (1+ n) nil)))
        (dotimes (i (1+ n))
          (aset table i (make-vector (1+ m) 0)))
        (cl-loop for i downfrom (1- n) to 0 do
          (cl-loop for j downfrom (1- m) to 0 do
            (aset (aref table i) j
                  (if (string= (aref old-v i) (aref new-v j))
                      (1+ (aref (aref table (1+ i)) (1+ j)))
                    (max (aref (aref table (1+ i)) j)
                         (aref (aref table i) (1+ j)))))))
        (let ((i 0)
              (j 0)
              (ops nil))
          (while (and (< i n) (< j m))
            (cond
             ((string= (aref old-v i) (aref new-v j))
              (push (list 'context (aref old-v i) (1+ i) (1+ j)) ops)
              (setq i (1+ i)
                    j (1+ j)))
             ((>= (aref (aref table (1+ i)) j)
                 (aref (aref table i) (1+ j)))
              (push (list 'delete (aref old-v i) (1+ i) nil) ops)
              (setq i (1+ i)))
             (t
              (push (list 'add (aref new-v j) nil (1+ j)) ops)
              (setq j (1+ j)))))
          (while (< i n)
            (push (list 'delete (aref old-v i) (1+ i) nil) ops)
            (setq i (1+ i)))
          (while (< j m)
            (push (list 'add (aref new-v j) nil (1+ j)) ops)
            (setq j (1+ j)))
          (nreverse ops))))))

(defun che-files--ops-to-hunks (ops context)
  "Group OPS into hunks with CONTEXT lines of surrounding context."
  (let* ((vec (vconcat ops))
         (len (length vec))
         (include (make-vector len nil))
         (hunks nil)
         (current nil))
    (dotimes (i len)
      (unless (eq (car (aref vec i)) 'context)
        (cl-loop for k from (max 0 (- i context))
                 to (min (1- len) (+ i context))
                 do (aset include k t))))
    (dotimes (i len)
      (if (aref include i)
          (push (aref vec i) current)
        (when current
          (push (nreverse current) hunks)
          (setq current nil))))
    (when current
      (push (nreverse current) hunks))
    (nreverse hunks)))

(defun che-files--hunk-range (start count)
  "Format the START,COUNT pair of a hunk header."
  (if (= count 1)
      (format "%d" start)
    (format "%d,%d" start count)))

(defun che-files--format-hunk (hunk)
  "Format HUNK as unified diff text."
  (let* ((old-nos (delq nil (mapcar (lambda (op) (nth 2 op)) hunk)))
         (new-nos (delq nil (mapcar (lambda (op) (nth 3 op)) hunk)))
         ;; Pure additions report the old line before the insertion,
         ;; pure deletions the new line before the deletion.
         (old-start (if old-nos
                        (car old-nos)
                      (max 0 (1- (or (car new-nos) 1)))))
         (new-start (if new-nos
                        (car new-nos)
                      (max 0 (1- (or (car old-nos) 1)))))
         (header (format "@@ -%s +%s @@"
                         (che-files--hunk-range old-start (length old-nos))
                         (che-files--hunk-range new-start (length new-nos))))
         (lines
          (mapcar (lambda (op)
                    (pcase (car op)
                      ('context (concat " " (nth 1 op)))
                      ('delete (concat "-" (nth 1 op)))
                      ('add (concat "+" (nth 1 op)))))
                  hunk)))
    (string-join (cons header lines) "\n")))

(defun che-files--unified-diff (old-label new-label original new &optional context)
  "Return a unified diff between ORIGINAL and NEW.
OLD-LABEL and NEW-LABEL label the --- and +++ headers.  CONTEXT
defaults to 3 lines.  Returns an empty string when inputs match."
  (if (string= (or original "") (or new ""))
      ""
    (let* ((ops (che-files--diff-ops
                 (che-files--diff-split-lines original)
                 (che-files--diff-split-lines new)))
           (hunks (che-files--ops-to-hunks ops (or context 3)))
           (parts (list (format "--- %s\n+++ %s" old-label new-label))))
      (dolist (hunk hunks)
        (push (che-files--format-hunk hunk) parts))
      (string-join (nreverse parts) "\n"))))

(defun che-files--diff-strings (path original-content new-content)
  "Return a unified diff for PATH from ORIGINAL-CONTENT to NEW-CONTENT.
Uses the external diff command when available and falls back to the
built in implementation otherwise."
  (if (not (executable-find "diff"))
      (che-files--unified-diff
       (if (null original-content) "/dev/null" path)
       (if (null new-content) "/dev/null" path)
       (or original-content "")
       (or new-content ""))
    (let ((old-file (make-temp-file "che-old-"))
          (new-file (make-temp-file "che-new-")))
    (unwind-protect
        (progn
          (with-temp-file old-file
            (insert (or original-content "")))
          (with-temp-file new-file
            (insert (or new-content "")))
          (let* ((default-directory (file-name-as-directory
                                     (or (file-name-directory old-file)
                                         temporary-file-directory)))
                 (raw-diff (with-temp-buffer
                             (call-process "diff" nil t nil "-u" old-file new-file)
                             (buffer-string)))
                 (lines (split-string raw-diff "\n"))
                 (old-label (if (null original-content) "/dev/null" path))
                 (new-label (if (null new-content) "/dev/null" path)))
            (cond
             ((string-empty-p raw-diff)
              "")
             ((>= (length lines) 2)
              (string-join
               (append (list (format "--- %s" old-label)
                             (format "+++ %s" new-label))
                       (nthcdr 2 lines))
               "\n"))
             (t
              raw-diff))))
      (delete-file old-file)
        (delete-file new-file)))))

(defun che-files--apply-update-operation (content operation)
  "Apply update OPERATION to CONTENT."
  (let* ((state (che-files--split-content-lines content))
         (lines (plist-get state :lines))
         (line-delta 0))
    (dolist (hunk (plist-get operation :hunks))
      (let* ((header-data (che-files--effective-hunk-header-data hunk))
             (old-count (and header-data (plist-get header-data :old-count)))
             (preferred-start (and header-data
                                   (+ (if (= old-count 0)
                                          (plist-get header-data :old-start)
                                        (1- (plist-get header-data :old-start)))
                                      line-delta))))
        (setq lines
              (che-files--apply-hunk-to-lines-at-position
               lines
               (plist-get hunk :lines)
               preferred-start))
        (when header-data
          (setq line-delta
                (+ line-delta
                   (- (plist-get header-data :new-count)
                      (plist-get header-data :old-count)))))))
    (che-files--join-content-lines
     (list :lines lines
           :ends-with-newline (if (plist-get operation :ends-with-newline-specified)
                                  (plist-get operation :ends-with-newline)
                                (plist-get state :ends-with-newline))))))

(defun che-files--ensure-nondirectory-path (path)
  "Reject PATH when it points to a directory."
  (when (file-directory-p path)
    (error "apply_patch verification failed: path is a directory: %s" path)))

(defun che-files--ensure-direct-edit-path (path)
  "Reject PATH when direct edit operations cannot target it."
  (when (file-directory-p path)
    (error "Edit failed: path is a directory: %s" path)))

(defun che-files--read-edit-target-content (path)
  "Return file content for editable PATH after stable path validation."
  (che-files--ensure-direct-edit-path path)
  (che-files--refresh-clean-visiting-buffer path)
  (unless (file-exists-p path)
    (error "Edit failed: file does not exist: %s" path))
  (with-temp-buffer
    (insert-file-contents path)
    (buffer-string)))

(defun che-files--commit-apply-patch-operation (operation)
  "Execute parsed apply_patch OPERATION."
  (pcase (plist-get operation :type)
    ('add
     (let* ((target-path (che-files--safe-path-p
                          (expand-file-name (plist-get operation :path) default-directory)))
            (content (che-files--patch-operation-content operation)))
       (che-files--ensure-nondirectory-path target-path)
       (when (file-exists-p target-path)
         (error "apply_patch verification failed: file already exists: %s" target-path))
       (make-directory (file-name-directory target-path) t)
       (with-temp-file target-path
         (insert content))
       (list :path target-path
             :operation 'add
             :diff (che-files--diff-strings target-path nil content))))
    ('delete
     (let* ((target-path (che-files--safe-path-p
                          (expand-file-name (plist-get operation :path) default-directory)))
            (original-content (with-temp-buffer
                                (che-files--ensure-nondirectory-path target-path)
                                (insert-file-contents target-path)
                                (buffer-string))))
       (delete-file target-path)
       (list :path target-path
             :operation 'delete
             :diff (che-files--diff-strings target-path original-content nil))))
    ('update
     (let* ((source-path (che-files--safe-path-p
                          (expand-file-name (plist-get operation :path) default-directory)))
            (original-content (with-temp-buffer
                                (che-files--ensure-nondirectory-path source-path)
                                (insert-file-contents source-path)
                                (buffer-string)))
            (updated-content (che-files--apply-update-operation original-content operation))
            (target-path (if-let ((move-to (plist-get operation :move-to)))
                             (che-files--safe-path-p
                              (expand-file-name move-to default-directory))
                           source-path)))
       (che-files--ensure-nondirectory-path target-path)
       (when (and (not (equal target-path source-path))
                  (file-exists-p target-path))
         (error "apply_patch verification failed: move target exists: %s" target-path))
       (unless (equal target-path source-path)
         (delete-file source-path))
       (make-directory (file-name-directory target-path) t)
       (with-temp-file target-path
         (insert updated-content))
       (list :path target-path
             :operation (if (equal target-path source-path) 'update 'move)
             :diff (che-files--diff-strings target-path original-content updated-content))))
    (_
     (error "apply_patch verification failed: unsupported operation"))))

(defun che-files--planned-file-state (path states)
  "Return the planned file state for PATH from STATES."
  (or (gethash path states)
      (let ((state (cond
                    ((file-directory-p path)
                     (list :exists t :directory t :content nil))
                    ((file-exists-p path)
                     (list :exists t
                           :directory nil
                           :content (with-temp-buffer
                                      (insert-file-contents path)
                                      (buffer-string))))
                    (t
                     (list :exists nil :directory nil :content nil)))))
        (puthash path state states)
        state)))

(defun che-files--planned-file-exists-p (path states)
  "Return non-nil when PATH exists in the planned STATES."
  (plist-get (che-files--planned-file-state path states) :exists))

(defun che-files--planned-file-content (path states)
  "Return the planned file content for PATH from STATES."
  (plist-get (che-files--planned-file-state path states) :content))

(defun che-files--planned-file-directory-p (path states)
  "Return non-nil when PATH is a directory in planned STATES."
  (plist-get (che-files--planned-file-state path states) :directory))

(defun che-files--planned-set-file-state (path exists content states)
  "Store planned EXISTS and CONTENT for PATH in STATES."
  (puthash path (list :exists exists :content content) states))

(defun che-files--plan-apply-patch-operation (operation states)
  "Plan parsed apply_patch OPERATION against STATES."
  (pcase (plist-get operation :type)
    ('add
     (let* ((target-path (che-files--safe-path-p
                          (expand-file-name (plist-get operation :path) default-directory)))
            (content (che-files--patch-operation-content operation)))
       (when (che-files--planned-file-directory-p target-path states)
         (error "apply_patch verification failed: path is a directory: %s" target-path))
       (when (che-files--planned-file-exists-p target-path states)
         (error "apply_patch verification failed: file already exists: %s" target-path))
       (che-files--planned-set-file-state target-path t content states)
       (list :path target-path
             :operation 'add
             :diff (che-files--diff-strings target-path nil content))))
    ('delete
     (let* ((target-path (che-files--safe-path-p
                          (expand-file-name (plist-get operation :path) default-directory)))
            (original-content (che-files--planned-file-content target-path states)))
       (when (che-files--planned-file-directory-p target-path states)
         (error "apply_patch verification failed: path is a directory: %s" target-path))
       (unless (che-files--planned-file-exists-p target-path states)
         (error "apply_patch verification failed: file does not exist: %s" target-path))
       (che-files--planned-set-file-state target-path nil nil states)
       (list :path target-path
             :operation 'delete
             :diff (che-files--diff-strings target-path original-content nil))))
    ('update
     (let* ((source-path (che-files--safe-path-p
                          (expand-file-name (plist-get operation :path) default-directory)))
            (source-content (che-files--planned-file-content source-path states))
            (target-path (if-let ((move-to (plist-get operation :move-to)))
                             (che-files--safe-path-p
                              (expand-file-name move-to default-directory))
                           source-path)))
       (when (che-files--planned-file-directory-p source-path states)
         (error "apply_patch verification failed: path is a directory: %s" source-path))
       (unless (che-files--planned-file-exists-p source-path states)
         (error "apply_patch verification failed: file does not exist: %s" source-path))
       (let ((updated-content (che-files--apply-update-operation source-content operation)))
         (when (che-files--planned-file-directory-p target-path states)
           (error "apply_patch verification failed: path is a directory: %s" target-path))
         (when (and (not (equal target-path source-path))
                    (che-files--planned-file-exists-p target-path states))
           (error "apply_patch verification failed: move target exists: %s" target-path))
         (unless (equal target-path source-path)
           (che-files--planned-set-file-state source-path nil nil states))
         (che-files--planned-set-file-state target-path t updated-content states)
         (list :path target-path
               :operation (if (equal target-path source-path) 'update 'move)
               :diff (che-files--diff-strings target-path source-content updated-content)))))
    (_
     (error "apply_patch verification failed: unsupported operation"))))

(defun che-files--commit-planned-file-states (states &optional consistency-paths)
  "Commit planned file STATES to disk.
CONSISTENCY-PATHS are revalidated as one set before the first write."
  (che-files--validate-paths consistency-paths)
  (maphash
   (lambda (path state)
     (if (plist-get state :exists)
         (progn
           (make-directory (file-name-directory path) t)
           (with-temp-file path
             (insert (or (plist-get state :content) ""))))
       (when (file-exists-p path)
         (delete-file path))))
   states)
  (maphash (lambda (path _state)
             (che-files--refresh-observation path)
             (che-files--refresh-clean-visiting-buffer path))
           states))

(defun che-files--apply-patch-consistency-paths (operations)
  "Return canonical source and destination paths touched by OPERATIONS."
  (let (paths)
    (dolist (operation operations)
      (push (che-files--safe-path-p
             (expand-file-name (plist-get operation :path)
                               default-directory))
            paths)
      (when-let ((move-to (plist-get operation :move-to)))
        (push (che-files--safe-path-p
               (expand-file-name move-to default-directory))
              paths)))
    (delete-dups (nreverse paths))))

(defun che-files-apply-patch (patch)
  "Apply structured PATCH text atomically."
  (che-files--with-apply-patch-errors
   (lambda ()
     (let* ((operations (che-files--parse-apply-patch patch))
            (consistency-paths
             (che-files--apply-patch-consistency-paths operations))
            (states (make-hash-table :test 'equal))
            results)
       (che-files--validate-paths consistency-paths)
       (dolist (operation operations)
         (push (che-files--plan-apply-patch-operation operation states) results))
       (che-files--commit-planned-file-states states consistency-paths)
       (list :operations (nreverse results)
             :status 'success
             :diff (mapconcat (lambda (result)
                                (plist-get result :diff))
                              (nreverse results)
                              "\n"))))))

;; ------------------------------------------------------------------
;; File Concatenation and Assembly
;; ------------------------------------------------------------------

;;;###autoload
(defun che-files-concat (output sources &optional separator)
  "Concatenate multiple files into OUTPUT.
SOURCES is a list of file paths.
SEPARATOR is an optional string to insert between files.

Returns a plist with :output, :sources, :total-size."
  (let ((safe-output (che-files--safe-path-p output))
        (safe-sources (mapcar #'che-files--safe-path-p sources))
        (total-size 0))
    (with-temp-buffer
      (dolist (source safe-sources)
        (insert-file-contents source)
        (when separator
          (insert separator))
        (cl-incf total-size (file-attribute-size
                             (file-attributes source))))
      (write-region (point-min) (point-max) safe-output))
    (list :output safe-output
          :sources safe-sources
          :total-size total-size
          :separator separator)))

;;;###autoload
(defun che-files-split (path output-dir chunk-size &optional prefix)
  "Split file at PATH into chunks of CHUNK-SIZE lines.
Chunks are written to OUTPUT-DIR with optional PREFIX.

Returns a plist with :chunks (list of output paths), :lines-per-chunk."
  (let* ((safe-path (che-files--safe-path-p path))
         (safe-dir (che-files--safe-path-p output-dir))
         (prefix (or prefix "chunk-"))
         (chunk-num 0)
         (chunks '()))
    (unless (file-directory-p safe-dir)
      (make-directory safe-dir t))
    (with-temp-buffer
      (insert-file-contents safe-path)
      (goto-char (point-min))
      (while (not (eobp))
        (let ((chunk-path (expand-file-name
                          (format "%s%04d.txt" prefix chunk-num)
                          safe-dir)))
          (with-temp-file chunk-path
            (dotimes (_ chunk-size)
              (unless (eobp)
                (insert (buffer-substring (line-beginning-position)
                                         (1+ (line-end-position))))
                (forward-line 1))))
          (push chunk-path chunks)
          (cl-incf chunk-num))))
    (list :source safe-path
          :output-dir safe-dir
          :chunks (nreverse chunks)
          :chunk-count (length chunks)
          :lines-per-chunk chunk-size)))

;; ------------------------------------------------------------------
;; Summary and Statistics
;; ------------------------------------------------------------------

;;;###autoload
(defun che-files-stat (path)
  "Get detailed statistics about file at PATH."
  (let* ((safe-path (che-files--safe-path-p path))
         (attrs (file-attributes safe-path)))
    (with-temp-buffer
      (insert-file-contents safe-path)
      (let ((content (buffer-string)))
        (list :path safe-path
              :size (file-attribute-size attrs)
              :lines (count-lines (point-min) (point-max))
              :words (count-words (point-min) (point-max))
              :characters (length content)
              :mtime (file-attribute-modification-time attrs)
              :atime (file-attribute-access-time attrs)
              :mode (file-attribute-modes attrs)
              :is-directory (file-directory-p safe-path)
              :is-symlink (file-symlink-p safe-path))))))

;;;###autoload
(defun che-files-summary (paths)
  "Generate a summary of multiple files.
Returns total size, line count, and file type distribution."
  (let ((total-size 0)
        (total-lines 0)
        (types (make-hash-table :test 'equal)))
    (dolist (path paths)
      (let* ((stat (che-files-stat path))
             (ext (file-name-extension path)))
        (cl-incf total-size (plist-get stat :size))
        (cl-incf total-lines (plist-get stat :lines))
        (puthash (or ext "none")
                 (1+ (gethash (or ext "none") types 0))
                 types)))
    (list :files (length paths)
          :total-size total-size
          :total-lines total-lines
          :type-distribution (che-files--hash-to-plist types))))

(defun che-files--hash-to-plist (hash)
  "Convert hash table to plist."
  (let (result)
    (maphash (lambda (k v) (setq result (cons k (cons v result)))) hash)
    result))

;; ------------------------------------------------------------------
;; Built In Tool Registration
;; ------------------------------------------------------------------

(defun che-files--register-built-in-tool
    (id name description parameters effects function)
  "Register one built in file tool."
  (che-tool-forge-register
   (make-che-forged-tool
    :id id
    :name name
    :description description
    :language 'elisp
    :parameters parameters
    :owner 'files
    :sensitivity 'project
    :effects effects
    :compiled-function function
    :is-active t
    :usage-count 0)))

(defun che-files-open-file (path &optional line column)
  "Open PATH in Emacs and optionally move to LINE and COLUMN."
  (let* ((safe-path (che-files--safe-path-p path))
         (buffer (or (che-files--refresh-clean-visiting-buffer safe-path)
                     (find-file-noselect safe-path)))
         actual-line
         actual-column)
    (with-current-buffer buffer
      (goto-char (point-min))
      (when (and line (integerp line) (> line 0))
        (forward-line (1- line)))
      (when (and column (integerp column) (> column 0))
        (move-to-column (1- column)))
      (setq actual-line (line-number-at-pos))
      (setq actual-column (1+ (current-column))))
    (pop-to-buffer buffer)
    (list :status "opened"
          :path safe-path
          :line actual-line
          :column actual-column)))

(defun che-files--search-parameters (operation)
  "Return the sole neutral search schema for OPERATION."
  (let ((terms '(:name "terms" :type "array" :required t
                :items ((type . "string")) :min-items 1
                :description "1–64 nonempty literal strings; punctuation is literal, case-sensitive. Each <=1024 characters, total <=4096. No newlines."))
        (mode '(:name "match" :type "string" :enum ("any" "all" "prefix" "suffix")
               :description "Default any: any term on a line; all: every term on the same line. Prefix/suffix require one term.")))
    (if (eq operation 'grep)
        (list terms '(:name "path" :type "string" :required t)
              '(:name "context_lines" :type "integer") mode)
      (list '(:name "directory" :type "string" :required t) terms
            '(:name "filename_suffix" :type "string" :description "Literal, case-sensitive basename suffix, e.g. .py")
            '(:name "include_ignored" :type "boolean") mode))))

(defun che-files-register-built-in-tools ()
  "Register the core file tools used by tool calling."
  (che-files--register-built-in-tool
   'files_read
   "Read File"
   "Read content and a version token from a file before editing it"
   '((:name "path" :type "string" :required t)
     (:name "offset" :type "integer")
     (:name "limit" :type "integer"))
   '(read)
   (lambda (path &optional offset limit)
     (che-files-read path offset limit)))
  (che-files--register-built-in-tool
   'files_read_lines
   "Read File Lines"
   "Read a line range and the whole-file version token before editing it"
   '((:name "path" :type "string" :required t)
     (:name "start_line" :type "integer")
     (:name "num_lines" :type "integer"))
   '(read)
   (lambda (path &optional start-line num-lines)
     (che-files-read-lines path start-line num-lines)))
  (che-files--register-built-in-tool
   'open_file
   "Open File"
   "Open a file in Emacs and optionally jump to a line and column"
   '((:name "path" :type "string" :required t)
     (:name "line" :type "integer")
     (:name "column" :type "integer"))
   '(read)
   (lambda (path &optional line column)
     (che-files-open-file path line column)))
  (che-files--register-built-in-tool
   'files_list
   "List Files"
   "List files in a directory"
   '((:name "directory" :type "string" :required t)
     (:name "pattern" :type "string")
     (:name "recursive" :type "boolean"))
   '(read)
   (lambda (directory &optional pattern recursive)
     (che-files-list directory pattern recursive)))
  (che-files--register-built-in-tool
   'files_grep "Search File"
   "Search one file for case-sensitive literal terms; matches are line-local and truncated results are incomplete."
   (che-files--search-parameters 'grep) '(read) #'che-files-grep)
  (setf (che-forged-tool-async-function (che-tool-forge-get 'files_grep))
        #'che-file-grep-async)
  (che-files--register-built-in-tool
   'files_find "Find In Directory"
   "Find files containing literal terms asynchronously; narrow directory or filename_suffix if truncated."
   (che-files--search-parameters 'find) '(read) #'che-files-find)
  (setf (che-forged-tool-async-function (che-tool-forge-get 'files_find))
        #'che-file-search-async)
  (che-files--register-built-in-tool
   'files_write
   "Write File"
   "Write content; existing files must have been read in this run"
   '((:name "path" :type "string" :required t)
     (:name "content" :type "string" :required t)
     (:name "append" :type "boolean")
     (:name "expected_version" :type "string"))
   '(write)
   (lambda (path content &optional append expected-version)
     (che-files-write path content append nil expected-version)))
  (che-files--register-built-in-tool
   'files_replace
   "Replace File Text"
   "Replace exact text or regex matches inside a file"
   '((:name "path" :type "string" :required t)
     (:name "search" :type "string" :required t)
     (:name "replace" :type "string" :required t)
     (:name "all" :type "boolean")
     (:name "expected_count" :type "integer")
     (:name "regexp" :type "boolean")
     (:name "line_hint" :type "integer")
     (:name "expected_version" :type "string"))
   '(write)
   (lambda (path search replace &optional all expected-count regexp line-hint expected-version)
     (che-files-replace path search replace all expected-count regexp line-hint expected-version)))
  (che-files--register-built-in-tool
   'apply_patch
   "Apply Patch"
   "Apply structured-style patch text for targeted file edits"
   '((:name "patch" :type "string" :required t))
   '(write)
   (lambda (patch)
     (che-files-apply-patch patch))))

;; ------------------------------------------------------------------
;; Tool Interface for AI
;; ------------------------------------------------------------------

;;;###autoload
(defun che-files-as-tool-spec ()
  "Return the file operations tool specification for LLM.
This describes available file operations to the AI."
  (list
   (list :name "files_read"
         :description "Read content and a version token before editing"
         :parameters '((:name "path" :type "string" :required t)
                       (:name "offset" :type "integer")
                       (:name "limit" :type "integer")))
   (list :name "files_read_lines"
         :description "Read a line range and the whole-file version token"
         :parameters '((:name "path" :type "string" :required t)
                       (:name "start_line" :type "integer")
                       (:name "num_lines" :type "integer")))
   (list :name "open_file"
         :description "Open a file in Emacs and optionally jump to a line and column"
         :parameters '((:name "path" :type "string" :required t)
                       (:name "line" :type "integer")
                       (:name "column" :type "integer")))
   (list :name "files_grep"
         :description "Search case-sensitive literal terms in one file; matches are line-local"
         :parameters (che-files--search-parameters 'grep))
   (list :name "files_find"
         :description "Find files containing literal terms in an asynchronous bounded scan"
         :parameters (che-files--search-parameters 'find))
   (list :name "files_list"
         :description "List files in a directory"
         :parameters '((:name "directory" :type "string" :required t)
                       (:name "pattern" :type "string")
                       (:name "recursive" :type "boolean")))
   (list :name "files_write"
         :description "Write content after reading an existing file in this run"
         :parameters '((:name "path" :type "string" :required t)
                       (:name "content" :type "string" :required t)
                       (:name "append" :type "boolean")
                       (:name "expected_version" :type "string")))
   (list :name "files_replace"
         :description "Replace exact text or regex matches in a file"
         :parameters '((:name "path" :type "string" :required t)
                       (:name "search" :type "string" :required t)
                       (:name "replace" :type "string" :required t)
                       (:name "all" :type "boolean")
                       (:name "expected_count" :type "integer")
                       (:name "regexp" :type "boolean")
                       (:name "line_hint" :type "integer")
                       (:name "expected_version" :type "string")))
   (list :name "apply_patch"
         :description "Apply structured-style patch text to one or more files"
         :parameters '((:name "patch" :type "string" :required t)))))

;; ------------------------------------------------------------------
;; Additional Operations (Extended)
;; ------------------------------------------------------------------

;;;###autoload
(defun che-files-diff (path1 path2 &optional context)
  "Compare two files and return differences.
CONTEXT specifies number of context lines (default 3).
Returns unified diff format as string."
  (let* ((safe-path1 (che-files--safe-path-p path1))
         (safe-path2 (che-files--safe-path-p path2))
         (ctx (or context 3)))
    (with-temp-buffer
      (let ((exit-code (call-process
                        "diff"
                        nil
                        t
                        nil
                        (format "-u%d" ctx)
                        safe-path1
                        safe-path2)))
        (cond
         ((or (eq exit-code 0)
              (eq exit-code 1))
          (buffer-string))
         (t
          (error "Diff failed for %s and %s" safe-path1 safe-path2)))))))

;;;###autoload
(defun che-files-checksum (path &optional algorithm)
  "Calculate checksum of file at PATH.
ALGORITHM can be 'md5, 'sha1, 'sha256 (default 'sha256).
Returns plist with :hash, :algorithm, :path."
  (let* ((safe-path (che-files--safe-path-p path))
         (algo (or algorithm 'sha256))
         hash)
    (with-temp-buffer
      (set-buffer-multibyte nil)
      (insert-file-contents-literally safe-path)
      (setq hash (secure-hash algo (current-buffer))))
    (list :hash hash
          :algorithm algo
          :path safe-path
          :short-hash (substring hash 0 16))))

;;;###autoload
(defun che-files-encode (path target-encoding &optional output-path)
  "Convert file encoding.
TARGET-ENCODING is the desired encoding (e.g., 'utf-8, 'gbk).
If OUTPUT-PATH is nil, overwrite original file."
  (let* ((safe-path (che-files--safe-path-p path))
         (output (or output-path safe-path)))
    (with-temp-buffer
      (let ((coding-system-for-read 'undecided))
        (insert-file-contents safe-path))
      (let ((coding-system-for-write target-encoding))
        (write-region (point-min) (point-max) output)))
    (list :source safe-path
          :output output
          :encoding target-encoding)))

;;;###autoload
(defun che-files-backup (path &optional backup-dir)
  "Create a backup of file at PATH.
BACKUP-DIR defaults to same directory with .bak extension."
  (let* ((safe-path (che-files--safe-path-p path))
         (backup (or backup-dir
                    (concat safe-path ".bak." 
                            (format-time-string "%Y%m%d%H%M%S")))))
    (copy-file safe-path backup t)
    (list :original safe-path
          :backup backup
          :size (file-attribute-size (file-attributes safe-path)))))

;;;###autoload
(defun che-files-restore (backup-path target-path)
  "Restore file from BACKUP-PATH to TARGET-PATH."
  (let ((safe-backup (che-files--safe-path-p backup-path))
        (safe-target (che-files--safe-path-p target-path)))
    (copy-file safe-backup safe-target t)
    (list :restored-from safe-backup
          :target safe-target
          :status 'success)))

;;;###autoload
(defun che-files-batch-rename (directory pattern replacement &optional dry-run)
  "Batch rename files in DIRECTORY matching PATTERN to REPLACEMENT.
If DRY-RUN is non-nil, only show what would be done without executing.
PATTERN is a regex, REPLACEMENT can use \1, \2 etc for capture groups."
  (let* ((safe-dir (che-files--safe-path-p directory))
         (files (directory-files safe-dir nil pattern))
         (operations '()))
    (dolist (file files)
      (let* ((old-path (expand-file-name file safe-dir))
             (new-name (replace-regexp-in-string pattern replacement file))
             (new-path (expand-file-name new-name safe-dir)))
        (unless (string= old-path new-path)
          (push (list :from old-path :to new-path) operations))))
    (unless dry-run
      (dolist (op operations)
        (rename-file (plist-get op :from) (plist-get op :to) t)))
    (list :directory safe-dir
          :pattern pattern
          :replacement replacement
          :dry-run dry-run
          :operations (nreverse operations)
          :count (length operations))))

;;;###autoload
(defun che-files-touch (path)
  "Create empty file or update timestamp of existing file at PATH."
  (let ((safe-path (che-files--safe-path-p path)))
    (if (file-exists-p safe-path)
        (set-file-times safe-path)
      (with-temp-file safe-path))
    (list :path safe-path
          :existed (file-exists-p safe-path)
          :mtime (file-attribute-modification-time
                  (file-attributes safe-path)))))

;;;###autoload
(defun che-files-symlink (target link-path &optional symbolic)
  "Create a link at LINK-PATH pointing to TARGET.
If SYMBOLIC is nil, creates hard link; if t, creates symbolic link."
  (let ((safe-target (che-files--safe-path-p target))
        (safe-link (che-files--safe-path-p link-path)))
    (if symbolic
        (make-symbolic-link safe-target safe-link t)
      (add-name-to-file safe-target safe-link t))
    (list :target safe-target
          :link safe-link
          :type (if symbolic 'symbolic 'hard))))

;;;###autoload
(defun che-files-truncate (path max-lines &optional keep-end)
  "Truncate file to MAX-LINES.
If KEEP-END is non-nil, keep the end of file; otherwise keep the beginning."
  (let* ((safe-path (che-files--safe-path-p path))
         (backup (che-files-backup safe-path)))
    (condition-case err
        (with-temp-buffer
          (insert-file-contents safe-path)
          (let ((total-lines (count-lines (point-min) (point-max))))
            (when (> total-lines max-lines)
              (if keep-end
                  (progn
                    (goto-char (point-max))
                    (forward-line (- max-lines total-lines))
                    (delete-region (point-min) (point)))
                (goto-char (point-min))
                (forward-line max-lines)
                (delete-region (point) (point-max))))
            (write-region (point-min) (point-max) safe-path)
            (list :path safe-path
                  :original-lines total-lines
                  :kept-lines (min total-lines max-lines)
                  :keep-end keep-end
                  :backup (plist-get backup :backup))))
      (error
       (che-files-restore (plist-get backup :backup) safe-path)
       (error "Truncate failed, restored from backup: %s" 
              (error-message-string err))))))

;;;###autoload
(defun che-files-rotate (path &optional max-backups)
  "Rotate log files, keeping MAX-BACKUPS versions.
Default is 5 backups: file -> file.1 -> file.2 -> ..."
  (let* ((safe-path (che-files--safe-path-p path))
         (max (or max-backups 5)))
    ;; Delete oldest backup
    (let ((oldest (format "%s.%d" safe-path max)))
      (when (file-exists-p oldest)
        (delete-file oldest)))
    ;; Shift backups
    (cl-loop for i from (1- max) downto 1 do
             (let ((old (format "%s.%d" safe-path i))
                   (new (format "%s.%d" safe-path (1+ i))))
               (when (file-exists-p old)
                 (rename-file old new t))))
    ;; Move current to .1
    (when (file-exists-p safe-path)
      (rename-file safe-path (format "%s.1" safe-path) t))
    ;; Create new empty file
    (che-files-touch safe-path)
    (list :path safe-path
          :max-backups max
          :status 'rotated)))

;;;###autoload
(defun che-files-format (path &optional format-type)
  "Auto-format file content based on file type or FORMAT-TYPE.
Supports: 'json, 'xml, 'elisp, 'python, etc."
  (let* ((safe-path (che-files--safe-path-p path))
         (type (or format-type
                   (pcase (file-name-extension path)
                     ("json" 'json)
                     ("xml" 'xml)
                     ("el" 'elisp)
                     ("py" 'python)
                     (_ nil)))))
    (with-temp-buffer
      (insert-file-contents safe-path)
      (pcase type
        ('json
         (json-pretty-print-buffer))
        ('xml
         (xml-mode)
         (indent-region (point-min) (point-max)))
        ('elisp
         (emacs-lisp-mode)
         (indent-region (point-min) (point-max)))
        (_
         (error "Unknown format type: %s" type)))
      (write-region (point-min) (point-max) safe-path))
    (list :path safe-path
          :format type
          :status 'formatted)))

;;;###autoload
(defun che-files-archive (output-archive sources &optional format)
  "Create archive from SOURCES.
FORMAT can be 'tar, 'zip (default 'tar).
OUTPUT-ARCHIVE is the resulting archive path."
  (let* ((safe-output (che-files--safe-path-p output-archive))
         (safe-sources (mapcar #'che-files--safe-path-p sources))
         (fmt (or format 'tar)))
    (pcase fmt
      ('tar
       (apply #'call-process "tar" nil nil nil
              "-cf" safe-output
              (mapcar (lambda (s) (file-relative-name s default-directory))
                      safe-sources)))
      ('zip
       (apply #'call-process "zip" nil nil nil
              "-r" safe-output
              (mapcar (lambda (s) (file-relative-name s default-directory))
                      safe-sources))))
    (list :archive safe-output
          :format fmt
          :sources safe-sources
          :size (file-attribute-size (file-attributes safe-output)))))

;;;###autoload
(defun che-files-with-temp (fn &rest args)
  "Execute FN with a temporary file, clean up afterwards.
Returns the result of FN, which receives temp path as first argument."
  (let ((temp (make-temp-file "che-files-")))
    (unwind-protect
        (apply fn temp args)
      (when (file-exists-p temp)
        (delete-file temp)))))

;;;###autoload
(defun che-files-preview (path &optional max-lines)
  "Generate a preview of file suitable for AI context.
Includes file header, structure outline, and sample content."
  (let* ((safe-path (che-files--safe-path-p path))
         (max (or max-lines 50))
         (stat (che-files-stat safe-path)))
    (with-temp-buffer
      (insert-file-contents safe-path)
      (let* ((lines (split-string (buffer-string) "\n" t))
             (total (length lines))
             (head (seq-take lines (min 20 max)))
             (tail (when (> total max)
                     (seq-take (reverse lines) 10)))
             (outline (che-files--extract-outline safe-path)))
        (list :path safe-path
              :size (plist-get stat :size)
              :total-lines total
              :preview-lines (min max total)
              :head head
              :tail (reverse tail)
              :outline outline
              :file-type (file-name-extension safe-path))))))

(defun che-files--extract-outline (path)
  "Extract structural outline from file (functions, classes, sections)."
  (with-temp-buffer
    (insert-file-contents path)
    (let ((ext (file-name-extension path))
          (outline '()))
      (cond
       ;; Emacs Lisp
       ((string= ext "el")
        (goto-char (point-min))
        (while (re-search-forward "^(def\\(un\\|macro\\|var\\|custom\\|class\\)\\s-+(\\([^ )]+\\)" nil t)
          (push (list :type (match-string 1)
                     :name (match-string 2)
                     :line (line-number-at-pos))
                outline)))
       ;; Python
       ((string= ext "py")
        (goto-char (point-min))
        (while (re-search-forward "^\\(def\\|class\\)\\s-+(\\([^(:]+\\)" nil t)
          (push (list :type (match-string 1)
                     :name (match-string 2)
                     :line (line-number-at-pos))
                outline)))
       ;; Markdown / Org
       ((member ext '("md" "org"))
        (goto-char (point-min))
        (while (re-search-forward "^\\(#+\\|\\*+\\)\\s-+\\(.+\\)$" nil t)
          (push (list :type 'heading
                     :level (length (match-string 1))
                     :title (match-string 2)
                     :line (line-number-at-pos))
                outline))))
      (nreverse outline))))

(provide 'che-files)
;;; che-files.el ends here
