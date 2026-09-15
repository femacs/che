;;; chat-system-prompt.el --- Frozen session custom system prompts -*- lexical-binding: t -*-

;; Copyright (C) 2026 chat.el contributors
;; License: 1PL (One Public License) - https://license.pub/1pl/

;;; Commentary:

;; A session reads one project-owned prompt file once.  The persisted snapshot,
;; not the live file, is projected into later requests until explicit reload.

;;; Code:

(require 'cl-lib)
(require 'subr-x)
(require 'chat-log)
(require 'chat-session)
(require 'chat-work-context)

(defgroup chat-system-prompt nil
  "Session-scoped custom system prompts."
  :group 'chat)

(defconst chat-system-prompt-file-name ".chat-system-prompt.md"
  "Canonical custom system prompt filename in a session root.")

(defcustom chat-system-prompt-max-bytes (* 64 1024)
  "Maximum encoded size of one custom system prompt source."
  :type 'integer
  :group 'chat-system-prompt)

(defconst chat-system-prompt--metadata-key 'custom-system-prompt-snapshot)
(defconst chat-system-prompt--snapshot-keys
  '(content digest loadedAt sourceRoot state))

(define-error 'chat-system-prompt-error "Custom system prompt error")
(define-error 'chat-system-prompt-stale-write
  "Custom system prompt changed since it was read"
  'chat-system-prompt-error)

(cl-defstruct
    (chat-system-prompt-source
     (:constructor chat-system-prompt-source-create
                   (&key state content digest path root bytes)))
  "One validated observation of the canonical prompt source."
  state content digest path root bytes)

(defun chat-system-prompt--digest (content)
  "Return the source digest for CONTENT or the absent state."
  (secure-hash 'sha256 (or content "")))

(defun chat-system-prompt--accessible-root (session)
  "Return SESSION's canonical stable root, or nil when it has none.

A session whose recorded root no longer exists reads as having no root, so
this query never turns a moved or deleted project directory into an error."
  (when (chat-session-p session)
    (let ((root (chat-session-root-directory session)))
      (when (and (stringp root) (file-directory-p root))
        (file-name-as-directory (file-truename root))))))

(defun chat-system-prompt--root (session)
  "Return SESSION's canonical stable root or signal an explicit error."
  (unless (chat-session-p session)
    (signal 'chat-system-prompt-error '("A chat session is required")))
  (or (chat-system-prompt--accessible-root session)
      (signal 'chat-system-prompt-error
              '("The session does not have an accessible stable root"))))

(defun chat-system-prompt-file-path (session)
  "Return the canonical custom system prompt path for SESSION.

Nil when SESSION has no accessible stable root, because then there is no
canonical location to name."
  (when-let ((root (chat-system-prompt--accessible-root session)))
    (expand-file-name chat-system-prompt-file-name root)))

(defun chat-system-prompt--validate-content (content)
  "Validate source CONTENT and return it."
  (unless (stringp content)
    (signal 'chat-system-prompt-error '("Prompt content must be text")))
  (when (string-match-p "\0" content)
    (signal 'chat-system-prompt-error '("Prompt content contains a NUL byte")))
  (when (> (string-bytes content) chat-system-prompt-max-bytes)
    (signal 'chat-system-prompt-error
            (list (format "Prompt exceeds the %d-byte limit"
                          chat-system-prompt-max-bytes))))
  content)

(defun chat-system-prompt-read (session)
  "Read and validate SESSION's canonical prompt source.

Return a `chat-system-prompt-source'.  Missing and whitespace-only files
produce an `absent' source."
  (let* ((root (chat-system-prompt--root session))
         (path (expand-file-name chat-system-prompt-file-name root)))
    (if (not (file-exists-p path))
        (chat-system-prompt-source-create
         :state 'absent :content nil :digest (chat-system-prompt--digest nil)
         :path path :root root :bytes 0)
      (when (file-symlink-p path)
        (signal 'chat-system-prompt-error
                '("The custom system prompt must not be a symbolic link")))
      (unless (file-regular-p path)
        (signal 'chat-system-prompt-error
                '("The custom system prompt must be a regular file")))
      (unless (file-readable-p path)
        (signal 'chat-system-prompt-error
                '("The custom system prompt is not readable")))
      (let ((size (file-attribute-size (file-attributes path))))
        (when (> size chat-system-prompt-max-bytes)
          (signal 'chat-system-prompt-error
                  (list (format "Prompt exceeds the %d-byte limit"
                                chat-system-prompt-max-bytes))))
        (let ((coding-system-for-read 'utf-8-unix)
              content)
          (with-temp-buffer
            (insert-file-contents path)
            (setq content (buffer-string)))
          (chat-system-prompt--validate-content content)
          (if (string-blank-p content)
              (chat-system-prompt-source-create
               :state 'absent :content nil
               :digest (chat-system-prompt--digest nil)
               :path path :root root :bytes size)
            (chat-system-prompt-source-create
             :state 'present :content content
             :digest (chat-system-prompt--digest content)
             :path path :root root :bytes size)))))))

(defun chat-system-prompt-write (session content &optional expected-digest)
  "Atomically write CONTENT to SESSION's canonical prompt source.

Blank CONTENT removes the source.  When EXPECTED-DIGEST is non-nil, reject
the write unless it matches the source returned by the latest read.  Return
the newly read `chat-system-prompt-source'."
  (let* ((current (chat-system-prompt-read session))
         (root (chat-system-prompt-source-root current))
         (path (chat-system-prompt-source-path current))
         (content (or content "")))
    (chat-system-prompt--validate-content content)
    (when (and expected-digest
               (not (equal expected-digest
                           (chat-system-prompt-source-digest current))))
      (signal 'chat-system-prompt-stale-write
              '("The source changed; read it again before writing")))
    (if (string-blank-p content)
        (when (file-exists-p path)
          (delete-file path))
      (let ((temp-file (make-temp-file
                        (expand-file-name ".chat-system-prompt-" root))))
        (unwind-protect
            (let ((coding-system-for-write 'utf-8-unix))
              (with-temp-file temp-file
                (insert content))
              (rename-file temp-file path t))
          (when (file-exists-p temp-file)
            (delete-file temp-file)))))
    (chat-system-prompt-read session)))

(defun chat-system-prompt--snapshot-present-p (session)
  "Return non-nil when SESSION contains the snapshot metadata key."
  (let ((metadata (chat-session-metadata session)))
    (and (proper-list-p metadata)
         (consp (car metadata))
         (assq chat-system-prompt--metadata-key metadata))))

(defun chat-system-prompt--snapshot-record (source)
  "Return the exact persisted snapshot record for SOURCE."
  `((content . ,(or (chat-system-prompt-source-content source) ""))
    (digest . ,(chat-system-prompt-source-digest source))
    (loadedAt . ,(round (* 1000 (float-time))))
    (sourceRoot . ,(chat-system-prompt-source-root source))
    (state . ,(symbol-name (chat-system-prompt-source-state source)))))

(defun chat-system-prompt--snapshot-keys (snapshot)
  "Return sorted field names from SNAPSHOT, or nil for malformed data."
  (when (and (proper-list-p snapshot)
             (seq-every-p (lambda (entry)
                            (and (consp entry) (symbolp (car entry))))
                          snapshot))
    (sort (mapcar #'car snapshot)
          (lambda (left right)
            (string-lessp (symbol-name left) (symbol-name right))))))

(defun chat-system-prompt--validate-snapshot (snapshot)
  "Validate and return persisted SNAPSHOT."
  (unless (equal (chat-system-prompt--snapshot-keys snapshot)
                 chat-system-prompt--snapshot-keys)
    (signal 'chat-system-prompt-error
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
      (signal 'chat-system-prompt-error
              '("Invalid custom system prompt snapshot values")))
    (chat-system-prompt--validate-content content)
    (unless (and (equal digest (chat-system-prompt--digest content))
                 (if (equal state "present")
                     (not (string-blank-p content))
                   (string-empty-p content)))
      (signal 'chat-system-prompt-error
              '("Custom system prompt snapshot digest or state is invalid")))
    snapshot))

(defun chat-system-prompt--snapshot (session)
  "Return SESSION's validated persisted snapshot, or nil when it has none.

An uninitialized conversation and a conversation with no custom prompt both
read as nil.  A snapshot that exists but cannot be validated still fails
loudly instead of being rebuilt or ignored."
  (when (chat-system-prompt--snapshot-present-p session)
    (chat-system-prompt--validate-snapshot
     (chat-session-metadata-get session chat-system-prompt--metadata-key))))

(defun chat-system-prompt-reload (session)
  "Replace SESSION's frozen snapshot from the current canonical source."
  (let* ((source (chat-system-prompt-read session))
         (snapshot (chat-system-prompt--snapshot-record source)))
    (chat-system-prompt--validate-snapshot snapshot)
    (chat-session-metadata-set session chat-system-prompt--metadata-key snapshot)
    (setf (chat-session-updated-at session) (current-time))
    (when chat-session-auto-save
      (chat-session-save-state session))
    (chat-log "Custom system prompt reloaded: session=%s state=%s bytes=%d digest=%s"
              (chat-session-id session)
              (chat-system-prompt-source-state source)
              (chat-system-prompt-source-bytes source)
              (substring (chat-system-prompt-source-digest source) 0 12))
    source))

(defun chat-system-prompt-initialize-session (session)
  "Capture SESSION's prompt source once, or validate its existing snapshot.

A session without an accessible stable root has no source to freeze yet, so
opening it leaves the snapshot uninitialized rather than failing the open."
  (when (chat-system-prompt--accessible-root session)
    (if (chat-system-prompt--snapshot-present-p session)
        (progn
          (chat-system-prompt--snapshot session)
          nil)
      (chat-system-prompt-reload session))))

(defun chat-system-prompt-current (session)
  "Return SESSION's frozen custom system prompt, or nil when absent."
  (when-let ((snapshot (chat-system-prompt--snapshot session)))
    (when (equal (alist-get 'state snapshot) "present")
      (alist-get 'content snapshot))))

(defun chat-system-prompt-context-fragment (session)
  "Return SESSION's frozen prompt as one typed context fragment, or nil."
  (let* ((snapshot (chat-system-prompt--snapshot session))
         (content (and (equal (alist-get 'state snapshot) "present")
                       (alist-get 'content snapshot))))
    (when content
      (chat-context-fragment-validate
       (chat-context-fragment-create
        :id (format "custom-system-prompt:%s" (chat-session-id session))
        :kind 'system :authority 'user
        :source-kind 'custom-system-prompt
        :source-id "session-custom-system-prompt"
        :source-path (expand-file-name
                      chat-system-prompt-file-name
                      (alist-get 'sourceRoot snapshot))
        :scope 'session :scope-id (chat-session-id session)
        :priority 100 :residency 'protected :budget-policy 'resident
        :payload content :digest (alist-get 'digest snapshot)
        :created-at (alist-get 'loadedAt snapshot)
        :updated-at (alist-get 'loadedAt snapshot)
        :metadata `((loadedAt . ,(alist-get 'loadedAt snapshot))
                    (sourceDigest . ,(alist-get 'digest snapshot))))))))

(provide 'chat-system-prompt)
;;; chat-system-prompt.el ends here
