;;; che-system-prompt.el --- Frozen session custom system prompts -*- lexical-binding: t -*-

;; Copyright (C) 2026 che contributors
;; License: 1PL (One Public License) - https://license.pub/1pl/

;;; Commentary:

;; A session reads one project-owned prompt file once.  The persisted snapshot,
;; not the live file, is projected into later requests until explicit reload.

;;; Code:

(require 'cl-lib)
(require 'subr-x)
(require 'che-log)
(require 'che-session)
(require 'che-work-context)

(defgroup che-system-prompt nil
  "Session-scoped custom system prompts."
  :group 'chat)

(defconst che-system-prompt-file-name ".che-system-prompt.md"
  "Canonical custom system prompt filename in a session root.")

(defcustom che-system-prompt-max-bytes (* 64 1024)
  "Maximum encoded size of one custom system prompt source."
  :type 'integer
  :group 'che-system-prompt)

(defconst che-system-prompt--metadata-key 'custom-system-prompt-snapshot)
(defconst che-system-prompt--snapshot-keys
  '(content digest loadedAt sourceRoot state))

(define-error 'che-system-prompt-error "Custom system prompt error")
(define-error 'che-system-prompt-stale-write
  "Custom system prompt changed since it was read"
  'che-system-prompt-error)

(cl-defstruct
    (che-system-prompt-source
     (:constructor che-system-prompt-source-create
                   (&key state content digest path root bytes)))
  "One validated observation of the canonical prompt source."
  state content digest path root bytes)

(defun che-system-prompt--digest (content)
  "Return the source digest for CONTENT or the absent state."
  (secure-hash 'sha256 (or content "")))

(defun che-system-prompt--accessible-root (session)
  "Return SESSION's canonical stable root, or nil when it has none.

A session whose recorded root no longer exists reads as having no root, so
this query never turns a moved or deleted project directory into an error."
  (when (che-session-p session)
    (let ((root (che-session-root-directory session)))
      (when (and (stringp root) (file-directory-p root))
        (file-name-as-directory (file-truename root))))))

(defun che-system-prompt--root (session)
  "Return SESSION's canonical stable root or signal an explicit error."
  (unless (che-session-p session)
    (signal 'che-system-prompt-error '("A chat session is required")))
  (or (che-system-prompt--accessible-root session)
      (signal 'che-system-prompt-error
              '("The session does not have an accessible stable root"))))

(defun che-system-prompt-file-path (session)
  "Return the canonical custom system prompt path for SESSION.

Nil when SESSION has no accessible stable root, because then there is no
canonical location to name."
  (when-let ((root (che-system-prompt--accessible-root session)))
    (expand-file-name che-system-prompt-file-name root)))

(defun che-system-prompt--validate-content (content)
  "Validate source CONTENT and return it."
  (unless (stringp content)
    (signal 'che-system-prompt-error '("Prompt content must be text")))
  (when (string-match-p "\0" content)
    (signal 'che-system-prompt-error '("Prompt content contains a NUL byte")))
  (when (> (string-bytes content) che-system-prompt-max-bytes)
    (signal 'che-system-prompt-error
            (list (format "Prompt exceeds the %d-byte limit"
                          che-system-prompt-max-bytes))))
  content)

(defun che-system-prompt-read (session)
  "Read and validate SESSION's canonical prompt source.

Return a `che-system-prompt-source'.  Missing and whitespace-only files
produce an `absent' source."
  (let* ((root (che-system-prompt--root session))
         (path (expand-file-name che-system-prompt-file-name root)))
    (if (not (file-exists-p path))
        (che-system-prompt-source-create
         :state 'absent :content nil :digest (che-system-prompt--digest nil)
         :path path :root root :bytes 0)
      (when (file-symlink-p path)
        (signal 'che-system-prompt-error
                '("The custom system prompt must not be a symbolic link")))
      (unless (file-regular-p path)
        (signal 'che-system-prompt-error
                '("The custom system prompt must be a regular file")))
      (unless (file-readable-p path)
        (signal 'che-system-prompt-error
                '("The custom system prompt is not readable")))
      (let ((size (file-attribute-size (file-attributes path))))
        (when (> size che-system-prompt-max-bytes)
          (signal 'che-system-prompt-error
                  (list (format "Prompt exceeds the %d-byte limit"
                                che-system-prompt-max-bytes))))
        (let ((coding-system-for-read 'utf-8-unix)
              content)
          (with-temp-buffer
            (insert-file-contents path)
            (setq content (buffer-string)))
          (che-system-prompt--validate-content content)
          (if (string-blank-p content)
              (che-system-prompt-source-create
               :state 'absent :content nil
               :digest (che-system-prompt--digest nil)
               :path path :root root :bytes size)
            (che-system-prompt-source-create
             :state 'present :content content
             :digest (che-system-prompt--digest content)
             :path path :root root :bytes size)))))))

(defun che-system-prompt-write (session content &optional expected-digest)
  "Atomically write CONTENT to SESSION's canonical prompt source.

Blank CONTENT removes the source.  When EXPECTED-DIGEST is non-nil, reject
the write unless it matches the source returned by the latest read.  Return
the newly read `che-system-prompt-source'."
  (let* ((current (che-system-prompt-read session))
         (root (che-system-prompt-source-root current))
         (path (che-system-prompt-source-path current))
         (content (or content "")))
    (che-system-prompt--validate-content content)
    (when (and expected-digest
               (not (equal expected-digest
                           (che-system-prompt-source-digest current))))
      (signal 'che-system-prompt-stale-write
              '("The source changed; read it again before writing")))
    (if (string-blank-p content)
        (when (file-exists-p path)
          (delete-file path))
      (let ((temp-file (make-temp-file
                        (expand-file-name ".che-system-prompt-" root))))
        (unwind-protect
            (let ((coding-system-for-write 'utf-8-unix))
              (with-temp-file temp-file
                (insert content))
              (rename-file temp-file path t))
          (when (file-exists-p temp-file)
            (delete-file temp-file)))))
    (che-system-prompt-read session)))

(defun che-system-prompt--snapshot-present-p (session)
  "Return non-nil when SESSION contains the snapshot metadata key."
  (let ((metadata (che-session-metadata session)))
    (and (proper-list-p metadata)
         (consp (car metadata))
         (assq che-system-prompt--metadata-key metadata))))

(defun che-system-prompt--snapshot-record (source)
  "Return the exact persisted snapshot record for SOURCE."
  `((content . ,(or (che-system-prompt-source-content source) ""))
    (digest . ,(che-system-prompt-source-digest source))
    (loadedAt . ,(round (* 1000 (float-time))))
    (sourceRoot . ,(che-system-prompt-source-root source))
    (state . ,(symbol-name (che-system-prompt-source-state source)))))

(defun che-system-prompt--snapshot-keys (snapshot)
  "Return sorted field names from SNAPSHOT, or nil for malformed data."
  (when (and (proper-list-p snapshot)
             (seq-every-p (lambda (entry)
                            (and (consp entry) (symbolp (car entry))))
                          snapshot))
    (sort (mapcar #'car snapshot)
          (lambda (left right)
            (string-lessp (symbol-name left) (symbol-name right))))))

(defun che-system-prompt--validate-snapshot (snapshot)
  "Validate and return persisted SNAPSHOT."
  (unless (equal (che-system-prompt--snapshot-keys snapshot)
                 che-system-prompt--snapshot-keys)
    (signal 'che-system-prompt-error
            '("Invalid custom system prompt snapshot fields")))
  (let ((content (alist-get 'content snapshot))
        (digest (alist-get 'digest snapshot))
        (loaded-at (alist-get 'loadedAt snapshot))
        (root (alist-get 'sourceRoot snapshot))
        (state (alist-get 'state snapshot)))
    (unless (and (stringp content)
                 (stringp digest)
                 (natnump loaded-at)
                 (stringp root)
                 (file-name-absolute-p root)
                 (member state '("absent" "present")))
      (signal 'che-system-prompt-error
              '("Invalid custom system prompt snapshot values")))
    (che-system-prompt--validate-content content)
    (unless (and (equal digest (che-system-prompt--digest content))
                 (if (equal state "present")
                     (not (string-blank-p content))
                   (string-empty-p content)))
      (signal 'che-system-prompt-error
              '("Custom system prompt snapshot digest or state is invalid")))
    snapshot))

(defun che-system-prompt--snapshot (session)
  "Return SESSION's validated persisted snapshot, or nil when it has none.

An uninitialized conversation and a conversation with no custom prompt both
read as nil.  A snapshot that exists but cannot be validated still fails
loudly instead of being rebuilt or ignored."
  (when (che-system-prompt--snapshot-present-p session)
    (che-system-prompt--validate-snapshot
     (che-session-metadata-get session che-system-prompt--metadata-key))))

(defun che-system-prompt-reload (session)
  "Replace SESSION's frozen snapshot from the current canonical source."
  (let* ((source (che-system-prompt-read session))
         (snapshot (che-system-prompt--snapshot-record source)))
    (che-system-prompt--validate-snapshot snapshot)
    (che-session-metadata-set session che-system-prompt--metadata-key snapshot)
    (setf (che-session-updated-at session) (current-time))
    (when che-session-auto-save
      (che-session-save-state session))
    (che-log "Custom system prompt reloaded: session=%s state=%s bytes=%d digest=%s"
              (che-session-id session)
              (che-system-prompt-source-state source)
              (che-system-prompt-source-bytes source)
              (substring (che-system-prompt-source-digest source) 0 12))
    source))

(defun che-system-prompt-initialize-session (session)
  "Capture SESSION's prompt source once, or validate its existing snapshot.

A session without an accessible stable root has no source to freeze yet, so
opening it leaves the snapshot uninitialized rather than failing the open."
  (when (che-system-prompt--accessible-root session)
    (if (che-system-prompt--snapshot-present-p session)
        (progn
          (che-system-prompt--snapshot session)
          nil)
      (che-system-prompt-reload session))))

(defun che-system-prompt-current (session)
  "Return SESSION's frozen custom system prompt, or nil when absent."
  (when-let ((snapshot (che-system-prompt--snapshot session)))
    (when (equal (alist-get 'state snapshot) "present")
      (alist-get 'content snapshot))))

(defun che-system-prompt-context-fragment (session)
  "Return SESSION's frozen prompt as one typed context fragment, or nil."
  (let* ((snapshot (che-system-prompt--snapshot session))
         (content (and (equal (alist-get 'state snapshot) "present")
                       (alist-get 'content snapshot))))
    (when content
      (che-context-fragment-validate
       (che-context-fragment-create
        :id (format "custom-system-prompt:%s" (che-session-id session))
        :kind 'system :authority 'user
        :source-kind 'custom-system-prompt
        :source-id "session-custom-system-prompt"
        :source-path (expand-file-name
                      che-system-prompt-file-name
                      (alist-get 'sourceRoot snapshot))
        :scope 'session :scope-id (che-session-id session)
        :priority 100 :residency 'protected :budget-policy 'resident
        :payload content :digest (alist-get 'digest snapshot)
        :created-at (alist-get 'loadedAt snapshot)
        :updated-at (alist-get 'loadedAt snapshot)
        :metadata `((loadedAt . ,(alist-get 'loadedAt snapshot))
                    (sourceDigest . ,(alist-get 'digest snapshot))))))))

(provide 'che-system-prompt)
;;; che-system-prompt.el ends here
