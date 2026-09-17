;;; chat-session.el --- Session management for chat.el -*- lexical-binding: t -*-

;; Copyright (C) 2026 chat.el contributors
;; License: 1PL (One Public License) - https://license.pub/1pl/

;; Author: chat.el contributors
;; Keywords: chat, session, conversation

;; This file is not part of GNU Emacs.

;;; Commentary:

;; This module provides session management for chat.el.
;; A session represents a single conversation with context,
;; messages, and configuration.

;;; Code:

(declare-function chat-log "chat-log" (format-string &rest arguments))

(require 'cl-lib)
(require 'json)
(require 'subr-x)
(require 'chat-approval-mode)
(require 'chat-content)

;; ------------------------------------------------------------------
;; Customization
;; ------------------------------------------------------------------

(defgroup chat-session nil
  "Session management for chat.el."
  :group 'chat)

(defcustom chat-session-directory
  (expand-file-name "~/.chat/sessions/")
  "Directory where session files are stored."
  :type 'directory
  :group 'chat-session)

(defcustom chat-session-auto-save t
  "Whether to automatically save sessions after modifications."
  :type 'boolean
  :group 'chat-session)

(defcustom chat-session-display-name-prefix "Untitled"
  "Prefix used to display an anonymous session before it has a title."
  :type 'string
  :group 'chat-session)

(defvar chat-session-after-load-functions nil
  "Functions called with a session immediately after it is loaded.")

;; ------------------------------------------------------------------
;; Data Structures
;; ------------------------------------------------------------------

(cl-defstruct chat-session
  id                    ; Unique identifier string
  name                  ; Display name
  created-at            ; Creation timestamp
  updated-at            ; Last update timestamp
  model-id              ; Provider symbol: how to reach the vendor
  model-name            ; Remote model id string, or nil for the provider default
  messages              ; List of chat-message structs
  prompt-stack          ; Multi-level prompt stack
  context-window        ; Context window settings
  tool-config           ; Tool configuration
  parent-session-id     ; Optional parent session for branch trees
  branch-id             ; Optional branch identifier
  leaf-message-id       ; Current leaf message ID for branch UIs
  summaries             ; Durable compaction or branch summary records
  recovery-state        ; Computed interrupted-run recovery metadata
  (approval-mode 'inherit) ; manual, guarded, dangerous, or inherit
  authorizations        ; Session-scoped exact authorizations; never persisted
  metadata)             ; Additional metadata alist keyed by symbols

(cl-defstruct chat-message
  id                    ; Unique identifier
  role                  ; :user :assistant :system :tool
  content               ; Message content string
  content-parts         ; Optional typed chat-content-part list
  timestamp             ; Message timestamp
  parent-id             ; Parent message ID for branching
  branch-ids            ; List of branch message IDs
  metadata              ; Additional metadata
  tool-calls            ; Tool call requests
  raw-request           ; Raw API request JSON (for user messages)
  raw-response)         ; Raw API response JSON (for assistant messages)

;; ------------------------------------------------------------------
;; Session Metadata
;; ------------------------------------------------------------------

;; Metadata is stored as an alist keyed by plain symbols because that is
;; the shape a JSON round trip produces.  A keyword plist written here
;; reads back as this alist after `chat-session-load', so its keys would
;; silently stop matching once a session is reopened.

(defun chat-session-metadata-get (session key)
  "Return the metadata entry KEY of SESSION, or nil.
KEY may be a keyword or a plain symbol."
  (when session
    (let ((metadata (chat-session-metadata session))
          (symbol (chat-session--metadata-key key)))
      (cond
       ((null metadata) nil)
       ((consp (car metadata)) (cdr (assq symbol metadata)))
       ;; A plist can only come from a caller that ran before this API
       ;; existed, within one Emacs process; on disk it is always an alist.
       (t (or (plist-get metadata key)
              (plist-get metadata symbol)))))))

(defun chat-session-metadata-set (session key value)
  "Store VALUE under KEY in the metadata of SESSION.
KEY may be a keyword or a plain symbol.  Returns the updated metadata."
  (when session
    (let* ((symbol (chat-session--metadata-key key))
           (metadata (chat-session--metadata-as-alist
                      (chat-session-metadata session)))
           (entry (assq symbol metadata)))
      (if entry
          (setcdr entry value)
        (setq metadata (cons (cons symbol value) metadata)))
      (setf (chat-session-metadata session) metadata))))

(defun chat-session-metadata-remove (session key)
  "Remove KEY from SESSION metadata and return the removed value.
KEY may be a keyword or a plain symbol."
  (when session
    (let* ((symbol (chat-session--metadata-key key))
           (metadata (chat-session--metadata-as-alist
                      (chat-session-metadata session)))
           (entry (assq symbol metadata)))
      (when entry
        (setf (chat-session-metadata session)
              (assq-delete-all symbol metadata))
        (cdr entry)))))

(defun chat-session-metadata-merge (session overrides)
  "Return SESSION metadata with OVERRIDES applied over a copy of it.

A branch is a continuation of a session, so what the session knew about
itself continues with it.  Replacing the whole alist with the branch's
own entries drops the working directory and every other recorded
property, which is invisible until a shell command runs in the wrong
place after a regenerate."
  (let ((merged (copy-alist
                 (chat-session--metadata-as-alist
                  (and session (chat-session-metadata session))))))
    (dolist (entry (chat-session--metadata-as-alist overrides))
      (let* ((symbol (chat-session--metadata-key (car entry)))
             (existing (assq symbol merged)))
        (if existing
            (setcdr existing (cdr entry))
          (setq merged (cons (cons symbol (cdr entry)) merged)))))
    merged))

(defun chat-session-anonymous-p (session)
  "Return non-nil when SESSION has no durable name yet."
  (let ((name (and session (chat-session-name session))))
    (or (null name)
        (and (stringp name) (string-blank-p name)))))

(defun chat-session-display-name (session)
  "Return the non-empty, unique display name for SESSION.

Anonymous sessions derive a temporary label from their stable id.  The
derived label is never persisted as the session name, so automatic title
generation can still distinguish an unnamed session from one named by a
person."
  (if (not (chat-session-anonymous-p session))
      (chat-session-name session)
    (let* ((id (or (and session (chat-session-id session)) "new"))
           (suffix-width (min 8 (length id)))
           (suffix (substring id (- (length id) suffix-width))))
      (format "%s %s" chat-session-display-name-prefix suffix))))

(defun chat-session-set-name (session name &optional origin)
  "Set SESSION to the validated NAME and persist it.

ORIGIN records who owns the decision and defaults to `manual'.  A manual
name also closes any pending automatic-title request so a delayed callback
cannot overwrite it."
  (let ((normalized
         (replace-regexp-in-string
          "[[:space:]\n\r]+" " " (string-trim (or name "")))))
    (when (string-empty-p normalized)
      (user-error "Session name cannot be empty"))
    (setf (chat-session-name session) normalized
          (chat-session-updated-at session) (current-time))
    (chat-session-metadata-set session 'name-origin (or origin 'manual))
    (chat-session-metadata-set session 'auto-title-state 'complete)
    (chat-session-metadata-set session 'auto-title-requested-at nil)
    (when chat-session-auto-save
      (chat-session-save-state session))
    normalized))

(defun chat-session-working-directory (session)
  "Return the working directory recorded for SESSION, or nil.
A recorded directory that no longer exists reads as nil so a stale value
cannot redirect commands at a missing path."
  (let ((directory (chat-session-metadata-get session 'working-directory)))
    (when (and (stringp directory) (file-directory-p directory))
      (file-name-as-directory directory))))

(defun chat-session-set-working-directory (session directory)
  "Record DIRECTORY as the working directory of SESSION.
Saves the session when `chat-session-auto-save' is enabled, so the
directory survives reopening.  Returns the stored directory."
  (let ((expanded (file-name-as-directory (expand-file-name directory))))
    (chat-session-metadata-set session 'working-directory expanded)
    (when (and session chat-session-auto-save)
      (chat-session-save-state session))
    expanded))

(defun chat-session-root-directory (session)
  "Return the stable root directory of SESSION, or nil.

The root anchors project instructions, goals and project scope; it does
not follow /cd and is never inferred from another directory identity."
  (let ((directory (chat-session-metadata-get session 'root-directory)))
    (and (stringp directory)
         (file-directory-p directory)
         (file-name-as-directory directory))))

(defun chat-session-set-root-directory (session directory)
  "Record DIRECTORY as the stable root directory of SESSION.

The root changes only through this setter -- never through /cd -- so the
model's picture of where the project lives cannot drift with shell work.
Saves the session when `chat-session-auto-save' is enabled.  Returns the
stored directory."
  (let ((expanded (file-name-as-directory (expand-file-name directory))))
    (chat-session-metadata-set session 'root-directory expanded)
    (when (and session chat-session-auto-save)
      (chat-session-save-state session))
    expanded))

(defun chat-session--metadata-key (key)
  "Return KEY as the plain symbol used in stored metadata."
  (if (keywordp key)
      (intern (substring (symbol-name key) 1))
    key))

(defun chat-session--metadata-as-alist (metadata)
  "Return METADATA as an alist keyed by plain symbols."
  (if (or (null metadata) (consp (car metadata)))
      metadata
    (let ((converted nil))
      (while (and metadata (cdr metadata))
        (push (cons (chat-session--metadata-key (car metadata))
                    (cadr metadata))
              converted)
        (setq metadata (cddr metadata)))
      (nreverse converted))))

;; ------------------------------------------------------------------
;; Session Lifecycle
;; ------------------------------------------------------------------

(defun chat-session--file-name (session-id)
  "Return the JSONL session file name for SESSION-ID."
  (expand-file-name (format "%s.jsonl" session-id)
                    chat-session-directory))

(defvar chat-session--id-counter 0
  "Monotonic counter for unique session identifiers.")

(defun chat-session--generate-id ()
  "Return a session id that no live or stored session already owns.

The second-resolution timestamp keeps ids sortable, the process counter
makes two sessions created in the same second distinct, and the stored-file
check keeps a second Emacs from claiming a file this one already wrote."
  (let (id)
    (while (progn
             (setq id (format "%s-%s"
                              (format-time-string "%Y%m%d%H%M%S")
                              (cl-incf chat-session--id-counter)))
             (file-exists-p (chat-session--file-name id))))
    id))

(defun chat-session--ensure-directory ()
  "Ensure session directory exists."
  (unless (file-directory-p chat-session-directory)
    (make-directory chat-session-directory t)))

(defun chat-session-create (&optional name model-id model-name)
  "Create a new chat session with optional NAME and MODEL-ID.

Nil or blank NAME creates an anonymous session.  Its temporary display
label is derived from the stable session id and is replaced only by an
automatic first-turn title or an explicit rename.
MODEL-ID is the provider symbol to reach, defaults to
chat-default-model if nil.
MODEL-NAME is the remote model id to ask that provider for.  Left nil,
the session follows whatever the provider's default is at the time of
each request, which is what most sessions want: pinning a name here
would freeze one snapshot of a setting the configuration may change.

Returns the newly created chat-session struct."
  (chat-session--ensure-directory)
  (let* ((id (chat-session--generate-id))
         (now (current-time))
         (normalized-name
          (and (stringp name)
               (let ((trimmed (string-trim name)))
                 (unless (string-empty-p trimmed) trimmed))))
         (session (make-chat-session
                   :id id
                   :name normalized-name
                   :created-at now
                   :updated-at now
                   :model-id (or model-id (bound-and-true-p chat-default-model) 'kimi)
                   :model-name model-name
                   :messages nil
                   :prompt-stack nil
                   :tool-config nil
                   :parent-session-id nil
                   :branch-id id
                   :leaf-message-id nil
                   :summaries nil
                   :recovery-state nil
                   :metadata
                   (list (cons 'name-origin
                               (if normalized-name 'explicit 'anonymous))
                         (cons 'auto-title-state
                               (if normalized-name 'complete 'pending))))))
    (when chat-session-auto-save
      (chat-session-save session))
    session))

(defvar chat-session--message-counter 0
  "Monotonic counter for unique message identifiers.")

(defun chat-session-new-message-id (&optional prefix)
  "Return a message id that is unique within this Emacs process.
PREFIX defaults to \"msg\"."
  (format "%s-%s-%d"
          (or prefix "msg")
          (format-time-string "%Y%m%d%H%M%S")
          (cl-incf chat-session--message-counter)))

(defconst chat-session--header-json-keys
  '(type id name createdAt modelId)
  "Exact keys in the sole current Session header record.")

(defconst chat-session--state-json-keys
  '(type name updatedAt modelId modelName approvalMode toolConfig
    parentSessionId branchId leafMessageId summaries metadata)
  "Exact keys in the sole current Session state record.")

(defconst chat-session--message-json-keys
  '(type id role content contentParts timestamp parentId branchIds metadata
    toolCalls rawRequest rawResponse)
  "Exact keys in the sole current Session message record.")

(defconst chat-session--tool-config-key-map
  '(("default" . :default)
    ("disabled-tools" . :disabled-tools)
    ("enabled-tools" . :enabled-tools)
    ("packs" . :packs)
    ("profile" . :profile)
    ("subagent-max-depth" . :subagent-max-depth))
  "Closed map of durable Session tool configuration keys.")

(defconst chat-session--message-role-map
  '((":user" . :user)
    (":assistant" . :assistant)
    (":system" . :system)
    (":tool" . :tool))
  "Closed map of roles in durable Session message records.")

(defun chat-session--assert-json-keys (data expected label)
  "Require DATA to contain exactly EXPECTED keys for LABEL."
  (let ((actual (and (listp data) (mapcar #'car data))))
    (unless (and actual
                 (= (length actual) (length expected))
                 (null (cl-set-exclusive-or actual expected :test #'eq)))
      (error "Invalid %s keys: %S" label actual))))

(defun chat-session-history-file (session)
  "Return the absolute path of the file holding SESSION's history.

Derived rather than stored.  A path written into the record would keep
pointing at the old location after the session directory is moved or
renamed, and a stale absolute path is worse than none.  Public because
asking a session where its own history lives should not require a caller
to know the naming scheme."
  (and session (chat-session--file-name (chat-session-id session))))

(defun chat-session--header-entry (session)
  "Return the JSONL header entry for SESSION."
  (list (cons 'type "header")
        (cons 'id (chat-session-id session))
        (cons 'name (chat-session-name session))
        (cons 'createdAt (format-time-string
                          "%Y-%m-%dT%H:%M:%S"
                          (chat-session-created-at session)))
        (cons 'modelId (symbol-name (chat-session-model-id session)))))

(defun chat-session--state-entry (session)
  "Return the JSONL state entry for SESSION.

Which provider and model a session runs on is state, not identity: both
can change mid-session, and only a full rewrite refreshes the header.
`modelId' therefore appears in both, and the loader prefers this one."
  (list (cons 'type "state")
        (cons 'name (chat-session-name session))
        (cons 'updatedAt (format-time-string
                          "%Y-%m-%dT%H:%M:%S"
                          (chat-session-updated-at session)))
        (cons 'modelId (symbol-name (chat-session-model-id session)))
        (cons 'modelName (chat-session-model-name session))
        (cons 'approvalMode (chat-session--approval-mode-wire session))
        (cons 'toolConfig (chat-session--plist-to-alist
                           (chat-session--durable-tool-config
                            (chat-session-tool-config session))))
        (cons 'parentSessionId (chat-session-parent-session-id session))
        (cons 'branchId (chat-session-branch-id session))
        (cons 'leafMessageId (chat-session-leaf-message-id session))
        (cons 'summaries (or (chat-session-summaries session) nil))
        (cons 'metadata (or (chat-session-metadata session) nil))))

(defun chat-session--message-entry (message)
  "Return the JSONL message entry for MESSAGE."
  (cons (cons 'type "message")
        (chat-message--serialize message)))

(defvar chat-session-after-save-functions nil
  "Functions called with a session once it has reached disk.

For things derived from a session rather than part of it -- an index of
what exists, for instance.  Errors are swallowed: nothing derived may
turn a successful save into a failed one.")

(defun chat-session--after-save (session)
  "Tell `chat-session-after-save-functions' that SESSION was written."
  (dolist (fn chat-session-after-save-functions)
    (condition-case nil (funcall fn session) (error nil))))

(defun chat-session-save (session)
  "Save SESSION to disk as a JSONL file.

The file holds a header entry, a state entry, and one entry per
message.  The write is atomic: content goes to a temporary file first
and is renamed over the target, so a crash mid-save cannot corrupt
the previous session file.
Returns t on success, nil on failure."
  (chat-session--ensure-directory)
  (let* ((filename (chat-session--file-name (chat-session-id session)))
         (temp-file (make-temp-file
                     (expand-file-name ".session-" chat-session-directory)
                     nil ".jsonl")))
    (unwind-protect
        (progn
          (with-temp-file temp-file
            (insert (json-encode (chat-session--header-entry session)) "\n")
            (insert (json-encode (chat-session--state-entry session)) "\n")
            (dolist (message (chat-session-messages session))
              (insert (json-encode (chat-session--message-entry message)) "\n")))
          (rename-file temp-file filename t)
          (chat-session--after-save session)
          t)
      (when (file-exists-p temp-file)
        (delete-file temp-file)))))

(defun chat-session--append-message (session message)
  "Append MESSAGE and a fresh state entry to the session JSONL file.
Falls back to a full save when the file is missing."
  (let ((filename (chat-session--file-name (chat-session-id session))))
    (if (not (file-exists-p filename))
        (chat-session-save session)
      (chat-session--append-jsonl-records
       filename
       (concat (json-encode (chat-session--message-entry message)) "\n"
               (json-encode (chat-session--state-entry session)) "\n"))
      (chat-session--after-save session)
      t)))

(defun chat-session-save-state (session)
  "Append SESSION's latest mutable state without copying message history.

Falls back to `chat-session-save' when the session file does not exist.  State
entries are snapshots: the loader uses the last complete one, so a torn append
cannot corrupt the preceding durable state."
  (let ((filename (chat-session--file-name (chat-session-id session))))
    (if (not (file-exists-p filename))
        (chat-session-save session)
      (chat-session--append-jsonl-records
       filename
       (concat (json-encode (chat-session--state-entry session)) "\n"))
      (chat-session--after-save session)
      t)))

(defun chat-session--append-jsonl-records (filename records)
  "Append complete JSONL RECORDS to FILENAME without copying its history.

Session files grow for the lifetime of a conversation.  Copying the whole
file for every message makes persistence linear in transcript size and blocks
the Emacs UI.  A torn final line is tolerated by the loader, while the boundary
repair below prevents it from being joined to the next valid record."
  (chat-session--ensure-jsonl-boundary filename)
  (write-region records nil filename 'append 'silent))

(defun chat-session--ensure-jsonl-boundary (filename)
  "Ensure FILENAME ends at a JSONL record boundary before appending."
  (when (and (file-exists-p filename)
             (> (file-attribute-size (file-attributes filename)) 0))
    (with-temp-buffer
      (let ((size (file-attribute-size (file-attributes filename))))
        (insert-file-contents-literally filename nil (1- size) size)
        (unless (eq (char-before (point-max)) ?\n)
          (write-region "\n" nil filename 'append 'silent))))))

(defun chat-session--load-jsonl (filename)
  "Load a session from the JSONL file FILENAME.
Later state entries override earlier ones.  Corrupt lines are
skipped."
  (with-temp-buffer
    (insert-file-contents filename)
    (goto-char (point-min))
    (let (header state message-datas)
      (while (not (eobp))
        (let ((line (string-trim
                     (buffer-substring-no-properties
                      (line-beginning-position)
                      (line-end-position)))))
          (unless (string-empty-p line)
            (let ((entry (condition-case nil
                             (json-read-from-string line)
                           (error nil))))
              (when entry
                (pcase (cdr (assoc 'type entry))
                  ("header"
                   (chat-session--assert-json-keys
                    entry chat-session--header-json-keys "Session header")
                   (when header
                     (error "Duplicate Session header"))
                   (setq header entry))
                  ("state"
                   (chat-session--assert-json-keys
                    entry chat-session--state-json-keys "Session state")
                   (setq state entry))
                  ("message"
                   (chat-session--assert-json-keys
                    entry chat-session--message-json-keys "Session message")
                   (push entry message-datas)))))))
        (forward-line 1))
      (unless header
        (error "Session header is required"))
      (unless state
        (error "Session state is required"))
      (chat-session--deserialize
       (list (cons 'id (cdr (assoc 'id header)))
             (cons 'name (cdr (assoc 'name state)))
             (cons 'createdAt (cdr (assoc 'createdAt header)))
             (cons 'updatedAt (cdr (assoc 'updatedAt state)))
             (cons 'modelId (cdr (assoc 'modelId state)))
             (cons 'modelName (cdr (assoc 'modelName state)))
             (cons 'messages (nreverse message-datas))
             (cons 'approvalMode (cdr (assoc 'approvalMode state)))
             (cons 'toolConfig (cdr (assoc 'toolConfig state)))
             (cons 'parentSessionId (cdr (assoc 'parentSessionId state)))
             (cons 'branchId (cdr (assoc 'branchId state)))
             (cons 'leafMessageId (cdr (assoc 'leafMessageId state)))
             (cons 'summaries (cdr (assoc 'summaries state)))
             (cons 'metadata (cdr (assoc 'metadata state))))))))

(defvar chat-session--unreadable-files nil
  "Session files the last listing refused, as (ID . REASON).

A file written by an earlier version is refused on purpose; this project does
not migrate.  What must not happen is that the refusal looks like an empty
history, which is what it looked like until the reason was kept.")

(defun chat-session--load-with-reason (session-id)
  "Return (SESSION . REASON) for SESSION-ID; exactly one of them is non-nil.

One read answers both questions, so a listing can say which files it refused
without reading them twice."
  (let ((filename (chat-session--file-name session-id))
        session
        reason)
    (when (file-exists-p filename)
      (condition-case err
          (setq session (chat-session--load-jsonl filename))
        (error (setq reason (error-message-string err)))))
    (if session
        (progn
          (run-hook-with-args 'chat-session-after-load-functions session)
          (cons session nil))
      (cons nil (or reason "the session file is missing")))))

(defun chat-session-load (session-id)
  "Load session with SESSION-ID from disk.

Returns the chat-session struct, or nil if not found or unreadable."
  (car (chat-session--load-with-reason session-id)))

(defun chat-session-load-error (session-id)
  "Return the reason SESSION-ID cannot be read, or nil when it can."
  (cdr (chat-session--load-with-reason session-id)))

(defun chat-session-unreadable-report ()
  "Return one line describing session files the last listing refused, or nil.

Refusing them is the project's clean-break rule; saying so is what keeps a
refusal from being indistinguishable from having no history at all."
  (when chat-session--unreadable-files
    (let* ((count (length chat-session--unreadable-files))
           (first (car chat-session--unreadable-files))
           (dir (file-name-as-directory
                 (directory-file-name chat-session-directory))))
      (format (concat "%d session file%s could not be read and %s kept in %s"
                      " (first: %s — %s)")
              count (if (= count 1) "" "s") (if (= count 1) "is" "are")
              dir (car first) (cdr first)))))

(defun chat-session-delete (session-id)
  "Delete session with SESSION-ID from disk.

Returns t if deleted, nil if file did not exist."
  (let ((filename (chat-session--file-name session-id))
        (deleted nil))
    (when (file-exists-p filename)
      (delete-file filename)
      (setq deleted t))
    deleted))

(defun chat-session-rename (session-id new-name)
  "Rename session with SESSION-ID to NEW-NAME."
  (let ((session (chat-session-load session-id)))
    (when session
      (chat-session-set-name session new-name 'manual)
      t)))

;; ------------------------------------------------------------------
;; Session Listing
;; ------------------------------------------------------------------

(defun chat-session-list ()
  "Return a list of all saved sessions.

Returns a list of chat-session structs, sorted by updated-at descending."
  (chat-session--ensure-directory)
  (let (sessions
        unreadable
        (seen (make-hash-table :test 'equal)))
    (dolist (file (directory-files
                   chat-session-directory
                   t
                   "\\.jsonl$"))
      ;; A dotfile here is a writer's temp artifact from an interrupted save,
      ;; not a session: counting it as one reported the store as damaged.
      (unless (string-prefix-p "." (file-name-nondirectory file))
       (let ((id (file-name-base file)))
        (unless (gethash id seen)
          (puthash id t seen)
          (let ((result (chat-session--load-with-reason id)))
            (if (car result)
                (push (car result) sessions)
              (push (cons id (cdr result)) unreadable)))))))
    (setq chat-session--unreadable-files (nreverse unreadable))
    (when chat-session--unreadable-files
      (chat-log "[SESSION] %s" (chat-session-unreadable-report)))
    (sort sessions
          (lambda (a b)
            (time-less-p
             (chat-session-updated-at b)
             (chat-session-updated-at a))))))

;; ------------------------------------------------------------------
;; Message Management
;; ------------------------------------------------------------------

(defun chat-session-add-message (session message)
  "Add MESSAGE to SESSION.

SESSION is a chat-session struct.
MESSAGE is a chat-message struct."
  (setf (chat-session-messages session)
        (append (chat-session-messages session)
                (list message)))
  (setf (chat-session-leaf-message-id session)
        (chat-message-id message))
  (setf (chat-session-updated-at session)
        (current-time))
  (when chat-session-auto-save
    (chat-session--append-message session message)))

(defun chat-session-get-messages (session &optional limit)
  "Get messages from SESSION, optionally limited to LIMIT most recent.

Returns a list of chat-message structs."
  (let ((messages (chat-session-messages session)))
    (if limit
        (last messages limit)
      messages)))

(defun chat-session-clear-messages (session)
  "Clear all messages from SESSION."
  (setf (chat-session-messages session) nil)
  (setf (chat-session-updated-at session)
        (current-time))
  (when chat-session-auto-save
    (chat-session-save session)))

(defun chat-session-find-last-message (session &optional predicate)
  "Return the last message in SESSION matching PREDICATE."
  (let ((messages (reverse (chat-session-messages session)))
        found)
    (while (and messages (not found))
      (when (or (null predicate)
                (funcall predicate (car messages)))
        (setq found (car messages)))
      (setq messages (cdr messages)))
    found))

(defun chat-session-find-last-message-by-role (session role)
  "Return the last message in SESSION whose role is ROLE."
  (chat-session-find-last-message
   session
   (lambda (message)
     (eq (chat-message-role message) role))))

(defun chat-session-truncate-after-message (session message-id &optional include-message)
  "Truncate SESSION after MESSAGE-ID.
When INCLUDE-MESSAGE is non nil, also remove the matching message."
  (let* ((messages (chat-session-messages session))
         (index (cl-position message-id
                             messages
                             :key #'chat-message-id
                             :test #'equal)))
    (when index
      (setf (chat-session-messages session)
            (cl-subseq messages 0 (if include-message index (1+ index))))
      (setf (chat-session-leaf-message-id session)
            (when-let ((last-message (car (last (chat-session-messages session)))))
              (chat-message-id last-message)))
      (setf (chat-session-updated-at session) (current-time))
      (when chat-session-auto-save
        (chat-session-save session))
      t)))

(defun chat-session--copy-message (message)
  "Return an isolated copy of MESSAGE for a new branch."
  (let ((copy (copy-chat-message message)))
    (setf (chat-message-branch-ids copy)
          (copy-sequence (chat-message-branch-ids message))
          (chat-message-metadata copy)
          (copy-tree (chat-message-metadata message))
          (chat-message-tool-calls copy)
          (copy-tree (chat-message-tool-calls message)))
    copy))

(defun chat-session-create-branch
    (session &optional through-message-id name metadata)
  "Create and persist a sibling branch from SESSION.
The child copies history through THROUGH-MESSAGE-ID. When it is nil the
branch starts with no messages. SESSION is never truncated."
  (let* ((messages (chat-session-messages session))
         (index (and through-message-id
                     (cl-position through-message-id messages
                                  :key #'chat-message-id
                                  :test #'equal))))
    (when (and through-message-id (null index))
      (error "Branch point not found: %s" through-message-id))
    (let* ((id (chat-session--generate-id))
           (now (current-time))
           (copied
            (mapcar #'chat-session--copy-message
                    (if index (cl-subseq messages 0 (1+ index)) nil)))
           (branch
            (make-chat-session
             :id id
             :name (or name
                       (format "%s / branch"
                               (chat-session-display-name session)))
             :created-at now
             :updated-at now
             :model-id (chat-session-model-id session)
             :model-name (chat-session-model-name session)
             :messages copied
             :prompt-stack (copy-tree (chat-session-prompt-stack session))
             :context-window (copy-tree (chat-session-context-window session))
             :tool-config (copy-tree (chat-session-tool-config session))
             :parent-session-id (chat-session-id session)
             :branch-id id
             :leaf-message-id (and copied
                                   (chat-message-id (car (last copied))))
             :summaries nil
             :recovery-state nil
             :approval-mode (chat-session-approval-mode session)
             :metadata (chat-session-metadata-merge session metadata))))
      (when index
        (let ((parent-message (nth index messages)))
          (cl-pushnew id (chat-message-branch-ids parent-message)
                      :test #'equal)
          (setf (chat-session-updated-at session) now)
          (chat-session-save session)))
      (chat-session-save branch)
      branch)))

(defun chat-session-create-branch-before-message
    (session message-id &optional name metadata)
  "Create a branch of SESSION immediately before MESSAGE-ID."
  (let* ((messages (chat-session-messages session))
         (index (cl-position message-id messages
                             :key #'chat-message-id
                             :test #'equal)))
    (unless index
      (error "Branch message not found: %s" message-id))
    (chat-session-create-branch
     session
     (when (> index 0)
       (chat-message-id (nth (1- index) messages)))
     name metadata)))

(defun chat-session-replace-message-content (session message-id new-content)
  "Replace SESSION message MESSAGE-ID content with NEW-CONTENT."
  (let ((message (cl-find message-id
                          (chat-session-messages session)
                          :key #'chat-message-id
                          :test #'equal)))
    (when message
      (setf (chat-message-content message) new-content
            (chat-message-content-parts message)
            (chat-content-parts-with-text
             (chat-message-parts message) new-content))
      (setf (chat-session-updated-at session) (current-time))
      (when chat-session-auto-save
        (chat-session-save session))
      message)))

;; ------------------------------------------------------------------
;; Serialization
;; ------------------------------------------------------------------

(defun chat-session--durable-tool-config (config)
  "Return CONFIG without its transient provider tool menu.

The advertised menu is rebuilt for every request from the execution
Session's durable contract, so it is never session state (Spec 022);
persisting it froze one run's narrowing into the session forever, and
the next run could not see the tools that narrowing hid."
  (let (durable)
    (cl-loop for (key value) on config by #'cddr
             unless (eq key :advertised-tools)
             do (setq durable (append durable (list key value))))
    durable))

(defun chat-session--plist-to-alist (plist)
  "Convert the exact durable tool-config PLIST to a JSON-friendly alist."
  (when plist
    (let (items)
      (while plist
        (let ((key (pop plist))
              (value (pop plist)))
          (unless (memq key (mapcar #'cdr chat-session--tool-config-key-map))
            (error "Invalid durable Session tool-config key: %S" key))
          (push (cons (if (keywordp key)
                          (substring (symbol-name key) 1)
                        (symbol-name key))
                      (cond
                       ((eq value nil) :json-false)
                       ((and (listp value)
                             (cl-every #'symbolp value))
                        (vconcat (mapcar #'symbol-name value)))
                       (t value)))
                items)))
      (nreverse items))))

(defun chat-session--alist-to-plist (alist)
  "Decode the exact durable tool-config ALIST without interning names."
  (let (plist)
    (dolist (entry alist)
      (let* ((raw (car entry))
             (name (and (symbolp raw) (symbol-name raw)))
             (key (cdr (assoc name chat-session--tool-config-key-map)))
            (value (cdr entry)))
        (unless key
          (error "Invalid persisted Session tool-config key: %S" raw))
        (push key plist)
        (push (cond
               ((eq value :json-false) nil)
               ((vectorp value)
                (mapcar #'chat-session--known-symbol (append value nil)))
               ((and (listp value)
                     (cl-every #'stringp value))
                (mapcar #'chat-session--known-symbol value))
               ((and (eq key :profile) (stringp value))
                (chat-session--known-symbol value))
               (t value))
              plist)))
    (nreverse plist)))

(defun chat-session--known-symbol (value)
  "Return already-known symbol named by VALUE, or reject it."
  (let ((symbol (and (stringp value) (intern-soft value))))
    (unless symbol
      (error "Unknown persisted Session symbol: %S" value))
    symbol))

(defun chat-message--serialize (message)
  "Convert MESSAGE struct to JSON-serializable alist."
  `((id . ,(chat-message-id message))
    (role . ,(symbol-name (chat-message-role message)))
    (content . ,(chat-message-text message))
    (contentParts . ,(mapcar #'chat-content-part-to-json
                             (chat-message-parts message)))
    (timestamp . ,(format-time-string
                   "%Y-%m-%dT%H:%M:%S"
                   (or (chat-message-timestamp message)
                       (current-time))))
    (parentId . ,(chat-message-parent-id message))
    (branchIds . ,(or (chat-message-branch-ids message) nil))
    (metadata . ,(chat-session--message-metadata-to-json
                  (chat-message-metadata message)))
    (toolCalls . ,(mapcar #'chat-session--serialize-tool-call
                          (or (chat-message-tool-calls message) nil)))
    (rawRequest . ,(chat-message-raw-request message))
    (rawResponse . ,(chat-message-raw-response message))))

(defun chat-session--message-metadata-to-json (metadata)
  "Convert message METADATA to a JSON object."
  (cond
   ((null metadata) nil)
   ((keywordp (car-safe metadata))
    (let (entries)
      (while metadata
        (let ((key (pop metadata))
              (value (pop metadata)))
          (push (cons (substring (symbol-name key) 1)
                      (if (symbolp value) (symbol-name value) value))
                entries)))
      (nreverse entries)))
   (t metadata)))

(defun chat-session--message-metadata-from-json (metadata)
  "Decode current JSON object METADATA to a plist."
  (cond
   ((null metadata) nil)
   ((and (listp metadata) (consp (car-safe metadata)))
    (let (plist)
      (dolist (entry metadata)
        (unless (symbolp (car entry))
          (error "Invalid persisted message metadata key: %S" (car entry)))
        (push (intern (format ":%s" (symbol-name (car entry)))) plist)
        (push (cdr entry) plist))
      (nreverse plist)))
   (t (error "Invalid persisted message metadata: %S" metadata))))

(defun chat-session--alist-get (alist key)
  "Get value for KEY from ALIST."
  (cdr (assoc key alist)))

(defun chat-session--serialize-tool-call (call)
  "Convert tool CALL plist to an alist."
  (let ((id (plist-get call :id))
        (name (plist-get call :name)))
    (unless (and (stringp id) (not (string-empty-p id))
                 (stringp name) (not (string-empty-p name)))
      (error "Invalid Session tool call: %S" call))
    (list (cons 'id id)
          (cons 'name name)
          (cons 'arguments (plist-get call :arguments)))))

(defun chat-session--normalize-tool-call (call)
  "Decode the sole current JSON CALL shape into a plist."
  (chat-session--assert-json-keys call '(id name arguments)
                                  "Session tool call")
  (let ((id (cdr (assq 'id call)))
        (name (cdr (assq 'name call))))
    (unless (and (stringp id) (not (string-empty-p id))
                 (stringp name) (not (string-empty-p name)))
      (error "Invalid persisted Session tool call: %S" call))
    (list :id id
          :name name
          :arguments (chat-session--normalize-tool-arguments
                      (cdr (assq 'arguments call))))))

(defun chat-session--normalize-tool-calls (calls)
  "Normalize decoded JSON CALLS list."
  (mapcar #'chat-session--normalize-tool-call calls))

(defun chat-session--normalize-tool-arguments (arguments)
  "Normalize tool ARGUMENTS keys to strings."
  (mapcar (lambda (entry)
            (unless (symbolp (car entry))
              (error "Invalid persisted tool argument key: %S" (car entry)))
            (cons (symbol-name (car entry))
                  (cdr entry)))
          arguments))

(defun chat-session--normalize-list (value)
  "Convert VALUE vectors to lists."
  (cond
   ((vectorp value) (append value nil))
   ((listp value) value)
   ((null value) nil)
   (t (error "Invalid persisted Session list: %S" value))))

(defun chat-session--approval-mode-wire (session)
  "Return SESSION's approval mode for the wire format."
  (let* ((mode (chat-session-approval-mode session))
         (normalized (chat-approval-normalize-mode mode)))
    (cond
     ((eq mode 'inherit) "inherit")
     (normalized (symbol-name normalized))
     (t (error "Invalid Session approval mode: %S" mode)))))

(defun chat-session--approval-mode-from-wire (mode)
  "Decode exact persisted approval MODE without fallback."
  (cond
   ((equal mode "inherit") 'inherit)
   ((chat-approval-normalize-mode mode))
   (t (error "Invalid persisted Session approval mode: %S" mode))))

(defun chat-session--deserialize (data)
  "Convert JSON-parsed DATA to chat-session struct."
  (chat-session--assert-json-keys
   data '(id name createdAt updatedAt modelId modelName messages approvalMode
         toolConfig parentSessionId branchId leafMessageId summaries metadata)
   "Session projection")
  (let ((branch-id (chat-session--alist-get data 'branchId))
        (leaf-id (chat-session--alist-get data 'leafMessageId)))
    (unless (and (stringp branch-id) (not (string-empty-p branch-id)))
      (error "Invalid persisted Session branch id: %S" branch-id))
    (unless (or (null leaf-id)
                (eq leaf-id :json-null)
                (and (stringp leaf-id) (not (string-empty-p leaf-id))))
      (error "Invalid persisted Session leaf message id: %S" leaf-id))
    (let ((session
           (make-chat-session
            :id (chat-session--alist-get data 'id)
            :name (chat-session--alist-get data 'name)
            :created-at (chat-session--parse-timestamp
                         (chat-session--alist-get data 'createdAt))
            :updated-at (chat-session--parse-timestamp
                         (chat-session--alist-get data 'updatedAt))
            :model-id (chat-session--known-symbol
                       (chat-session--alist-get data 'modelId))
            ;; JSON null reads back as :json-null under some readers and
            ;; nil under others.  Both mean "no model pinned".
            :model-name (let ((name (chat-session--alist-get data 'modelName)))
                          (and (stringp name)
                               (not (string-empty-p name))
                               name))
            :messages (mapcar #'chat-message--deserialize
                              (chat-session--alist-get data 'messages))
            :tool-config (chat-session--alist-to-plist
                          (chat-session--alist-get data 'toolConfig))
            :parent-session-id (chat-session--alist-get data 'parentSessionId)
            :branch-id branch-id
            :leaf-message-id (unless (eq leaf-id :json-null) leaf-id)
            :summaries (chat-session--normalize-list
                        (chat-session--alist-get data 'summaries))
            :approval-mode (chat-session--approval-mode-from-wire
                            (chat-session--alist-get data 'approvalMode))
            :metadata (chat-session--alist-get data 'metadata))))
      (setf (chat-session-recovery-state session)
            (chat-session-detect-interrupted-run session))
      session)))

(defun chat-session-set-tool-config (session config)
  "Set SESSION tool CONFIG and persist the session state."
  (setf (chat-session-tool-config session) config)
  (setf (chat-session-updated-at session) (current-time))
  (when chat-session-auto-save
    (chat-session-save-state session))
  config)

(defun chat-session-tool-enabled-p (session tool-id)
  "Return non-nil when TOOL-ID is allowed by SESSION tool config."
  (let* ((config (and session (chat-session-tool-config session)))
         (enabled (plist-get config :enabled-tools))
         (disabled (plist-get config :disabled-tools)))
    (and (or (not (plist-member config :enabled-tools))
             (memq tool-id enabled))
         (not (memq tool-id disabled)))))

(defun chat-session-set-tree-info (session &rest plist)
  "Set SESSION tree metadata from PLIST.
Recognized keys are `:parent-session-id', `:branch-id', and
`:leaf-message-id'."
  (when (plist-member plist :parent-session-id)
    (setf (chat-session-parent-session-id session)
          (plist-get plist :parent-session-id)))
  (when (plist-member plist :branch-id)
    (setf (chat-session-branch-id session)
          (plist-get plist :branch-id)))
  (when (plist-member plist :leaf-message-id)
    (setf (chat-session-leaf-message-id session)
          (plist-get plist :leaf-message-id)))
  (setf (chat-session-updated-at session) (current-time))
  (when chat-session-auto-save
    (chat-session-save-state session))
  session)

(defun chat-session-add-summary (session summary &optional metadata)
  "Append durable SUMMARY with optional METADATA to SESSION."
  (let ((entry `((id . ,(chat-session-new-message-id "summary"))
                 (createdAt . ,(format-time-string
                                "%Y-%m-%dT%H:%M:%S"
                                (current-time)))
                 (leafMessageId . ,(chat-session-leaf-message-id session))
                 (summary . ,summary)
                 (metadata . ,(or metadata nil)))))
    (setf (chat-session-summaries session)
          (append (chat-session-summaries session) (list entry)))
    (setf (chat-session-updated-at session) (current-time))
    (when chat-session-auto-save
      (chat-session-save-state session))
    entry))

(defun chat-session--tool-call-ids (message)
  "Return tool call ids declared by assistant MESSAGE."
  (delq nil
        (mapcar (lambda (call)
                  (plist-get call :id))
                (or (chat-message-tool-calls message) nil))))

(defun chat-session--tool-result-id (message)
  "Return tool call id satisfied by tool MESSAGE."
  (plist-get (chat-message-metadata message) :tool-call-id))

(defun chat-session-detect-interrupted-run (session)
  "Return recovery metadata when SESSION ends with unfinished tool calls."
  (let ((pending nil)
        last-assistant-id)
    (dolist (message (chat-session-messages session))
      (pcase (chat-message-role message)
        (:assistant
         (let ((ids (chat-session--tool-call-ids message)))
           (when ids
             (setq pending ids
                   last-assistant-id (chat-message-id message)))))
        (:tool
         (when-let ((id (chat-session--tool-result-id message)))
           (setq pending (cl-remove id pending :test #'equal))))))
    (when pending
      (list :type 'interrupted-tool-run
            :assistant-message-id last-assistant-id
            :missing-tool-call-ids pending))))

(defconst chat-session-interrupted-tool-result-text
  "Tool call interrupted before completion; no successful result was recorded."
  "Recovery result used for an unfinished tool call.")

(defun chat-session-recover-interrupted-run (session action)
  "Resolve SESSION interrupted-run state according to ACTION.
`mark-failed' appends explicit failed tool results. `discard' removes the
unfinished assistant turn. `keep' leaves the session unchanged."
  (let ((recovery (or (chat-session-recovery-state session)
                      (chat-session-detect-interrupted-run session))))
    (unless recovery
      (error "Session has no interrupted tool run"))
    (pcase action
      ('keep recovery)
      ('mark-failed
       (dolist (tool-call-id (plist-get recovery :missing-tool-call-ids))
         (chat-session-add-message
          session
          (make-chat-message
           :id (chat-session-new-message-id "recovery-tool")
           :role :tool
           :content chat-session-interrupted-tool-result-text
           :timestamp (current-time)
           :parent-id (plist-get recovery :assistant-message-id)
           :metadata (list :tool-call-id tool-call-id
                           :recovery t
                           :status 'failed))))
       (setf (chat-session-recovery-state session) nil)
       (when chat-session-auto-save
         (chat-session-save session))
       nil)
      ('discard
       (chat-session-truncate-after-message
        session (plist-get recovery :assistant-message-id) t)
       (setf (chat-session-recovery-state session) nil)
       nil)
      (_
       (error "Unknown recovery action: %s" action)))))

(defun chat-session-tool-pair-safe-cut-index (session max-index)
  "Return the largest safe compaction cut index not above MAX-INDEX.
The returned index never cuts between an assistant tool call and its
matching `:tool' result."
  (let ((messages (chat-session-messages session))
        (index -1)
        (pending nil)
        safe-index)
    (dolist (message messages)
      (when (<= (cl-incf index) max-index)
        (pcase (chat-message-role message)
          (:assistant
           (setq pending
                 (append pending (chat-session--tool-call-ids message))))
          (:tool
           (when-let ((id (chat-session--tool-result-id message)))
             (setq pending (cl-remove id pending :test #'equal)))))
        (unless pending
          (setq safe-index index))))
    safe-index))

(defun chat-session--parse-timestamp (text)
  "Return the time value TEXT was serialized from.

`parse-time-string' already returns a decoded time, and this used to hand
that straight to `decode-time', which reads its argument as a time value
instead: the leading seconds and minutes were taken for the high and low
halves of an epoch offset, so every message came back from disk dated a
few weeks into 1970.  Serialization was fine, so the damage only appeared
once a session had been reopened -- and then got written back."
  (when (stringp text)
    (ignore-errors
      (encode-time (parse-time-string text)))))

(defun chat-message--deserialize (data)
  "Convert JSON-parsed DATA to chat-message struct."
  (let* ((content (chat-session--alist-get data 'content))
         (parts-data (chat-session--alist-get data 'contentParts))
         (parts (and parts-data
                     (chat-content-parts-normalize nil parts-data))))
    (make-chat-message
     :id (chat-session--alist-get data 'id)
     :role (or (cdr (assoc (chat-session--alist-get data 'role)
                           chat-session--message-role-map))
               (error "Invalid persisted Session role: %S"
                      (chat-session--alist-get data 'role)))
     :content (if (stringp content)
                  content
                (chat-content-parts-text parts))
     :content-parts parts
     :timestamp (chat-session--parse-timestamp
                 (chat-session--alist-get data 'timestamp))
     :parent-id (chat-session--alist-get data 'parentId)
     :branch-ids (chat-session--normalize-list
                  (chat-session--alist-get data 'branchIds))
     :metadata (chat-session--message-metadata-from-json
                (chat-session--alist-get data 'metadata))
     :tool-calls (chat-session--normalize-tool-calls
                  (chat-session--alist-get data 'toolCalls))
     :raw-request (chat-session--alist-get data 'rawRequest)
     :raw-response (chat-session--alist-get data 'rawResponse))))

(defun chat-message-parts (message)
  "Return MESSAGE content as validated typed parts."
  (chat-content-parts-normalize
   (chat-message-content message)
   (chat-message-content-parts message)))

(defun chat-message-text (message)
  "Return MESSAGE's stable ordinary text projection."
  (let ((content (chat-message-content message)))
    (if (stringp content)
        content
      (chat-content-parts-text (chat-message-parts message)))))

;; ------------------------------------------------------------------
;; Utility Functions
;; ------------------------------------------------------------------

(defun chat-session-get (session-id)
  "Get session by SESSION-ID, loading from disk if necessary.

Returns the chat-session struct, or nil if not found."
  (chat-session-load session-id))

(defun chat-session-exists-p (session-id)
  "Check if session with SESSION-ID exists on disk."
  (file-exists-p (chat-session--file-name session-id)))

(defun chat-session-set-approval-mode (session mode)
  "Set SESSION's approval MODE.
MODE is `manual', `guarded', `dangerous' or `inherit'."
  (let ((normalized
         (if (eq mode 'inherit)
             'inherit
           (or (chat-approval-normalize-mode mode)
               (user-error "Unknown Session approval mode: %S" mode)))))
    (setf (chat-session-approval-mode session) normalized)
    (setf (chat-session-updated-at session) (current-time))
    (when chat-session-auto-save
      (chat-session-save-state session))
    normalized))

(defun chat-session-set-authorizations (session records)
  "Set SESSION's session-scoped exact authorization RECORDS.

These are deliberately not saved.  \"Allow for this session\" is a
judgement about the session in front of the person who made it; carrying
it into a reloaded session would outlive what they agreed to."
  (setf (chat-session-authorizations session) records))

(provide 'chat-session)
;;; chat-session.el ends here
