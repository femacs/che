;;; che-session.el --- Session management for che -*- lexical-binding: t -*-

;; Copyright (C) 2026 che contributors
;; License: 1PL (One Public License) - https://license.pub/1pl/

;; Author: che contributors
;; Keywords: chat, session, conversation

;; This file is not part of GNU Emacs.

;;; Commentary:

;; This module provides session management for che.
;; A session represents a single conversation with context,
;; messages, and configuration.

;;; Code:


(require 'cl-lib)
(require 'json)
(require 'che-log)
(require 'subr-x)
(require 'che-approval-mode)
(require 'che-content)
(require 'che-session-store)
(require 'che-session-delta)

;; ------------------------------------------------------------------
;; Customization
;; ------------------------------------------------------------------

(defgroup che-session nil
  "Session management for che."
  :group 'chat)

(defcustom che-session-directory
  (expand-file-name "~/.che/sessions/")
  "Directory where session files are stored."
  :type 'directory
  :group 'che-session)

(defcustom che-session-auto-save t
  "Whether to automatically save sessions after modifications."
  :type 'boolean
  :group 'che-session)

(defcustom che-session-display-name-prefix "Untitled"
  "Prefix used to display an anonymous session before it has a title."
  :type 'string
  :group 'che-session)

(defvar che-session-after-load-functions nil
  "Functions called with a session immediately after it is loaded.")

;; ------------------------------------------------------------------
;; Data Structures
;; ------------------------------------------------------------------

(cl-defstruct che-session
  id                    ; Unique identifier string
  name                  ; Display name
  (created-at (current-time)) ; Immutable construction timestamp
  (updated-at (current-time)) ; Last update timestamp
  model-id              ; Provider symbol: how to reach the vendor
  model-name            ; Remote model id string, or nil for the provider default
  messages              ; List of che-message structs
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
  metadata              ; Additional metadata alist keyed by symbols
  storage-root          ; Transient, frozen ordered-owner root; never persisted
  result-values)        ; Private verified payload lookup; never persisted

(cl-defstruct che-message
  id                    ; Unique identifier
  role                  ; :user :assistant :system :tool
  content               ; Message content string
  content-parts         ; Optional typed che-content-part list
  (timestamp (current-time)) ; Message timestamp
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
;; reads back as this alist after `che-session-load', so its keys would
;; silently stop matching once a session is reopened.

(defun che-session-metadata-get (session key)
  "Return the metadata entry KEY of SESSION, or nil.
KEY may be a keyword or a plain symbol."
  (when session
    (let ((metadata (che-session-metadata session))
          (symbol (che-session--metadata-key key)))
      (cond
       ((null metadata) nil)
       ((consp (car metadata)) (cdr (assq symbol metadata)))
       ;; A plist can only come from a caller that ran before this API
       ;; existed, within one Emacs process; on disk it is always an alist.
       (t (or (plist-get metadata key)
              (plist-get metadata symbol)))))))

(defun che-session-metadata-set (session key value)
  "Store VALUE under KEY in the metadata of SESSION.
KEY may be a keyword or a plain symbol.  Returns the updated metadata."
  (when session
    (let* ((symbol (che-session--metadata-key key))
           (metadata (che-session--metadata-as-alist
                      (che-session-metadata session)))
           (entry (assq symbol metadata)))
      (if entry
          (setcdr entry value)
        (setq metadata (cons (cons symbol value) metadata)))
      (setf (che-session-metadata session) metadata))))

(defun che-session-metadata-remove (session key)
  "Remove KEY from SESSION metadata and return the removed value.
KEY may be a keyword or a plain symbol."
  (when session
    (let* ((symbol (che-session--metadata-key key))
           (metadata (che-session--metadata-as-alist
                      (che-session-metadata session)))
           (entry (assq symbol metadata)))
      (when entry
        (setf (che-session-metadata session)
              (assq-delete-all symbol metadata))
        (cdr entry)))))

(defun che-session-metadata-merge (session overrides)
  "Return SESSION metadata with OVERRIDES applied over a copy of it.

A branch is a continuation of a session, so what the session knew about
itself continues with it.  Replacing the whole alist with the branch's
own entries drops the working directory and every other recorded
property, which is invisible until a shell command runs in the wrong
place after a regenerate."
  (let ((merged (copy-alist
                 (che-session--metadata-as-alist
                  (and session (che-session-metadata session))))))
    (dolist (entry (che-session--metadata-as-alist overrides))
      (let* ((symbol (che-session--metadata-key (car entry)))
             (existing (assq symbol merged)))
        (if existing
            (setcdr existing (cdr entry))
          (setq merged (cons (cons symbol (cdr entry)) merged)))))
    merged))

(defun che-session-anonymous-p (session)
  "Return non-nil when SESSION has no durable name yet."
  (let ((name (and session (che-session-name session))))
    (or (null name)
        (and (stringp name) (string-blank-p name)))))

(defun che-session-display-name (session)
  "Return the non-empty, unique display name for SESSION.

Anonymous sessions derive a temporary label from their stable id.  The
derived label is never persisted as the session name, so automatic title
generation can still distinguish an unnamed session from one named by a
person."
  (if (not (che-session-anonymous-p session))
      (che-session-name session)
    (let* ((id (or (and session (che-session-id session)) "new"))
           (suffix-width (min 8 (length id)))
           (suffix (substring id (- (length id) suffix-width))))
      (format "%s %s" che-session-display-name-prefix suffix))))

(defun che-session-set-name (session name &optional origin continuation)
  "Commit NAME and its ownership for SESSION through the ordered writer.
Return the storage handle.  CONTINUATION receives the name only after ACK.
A queued manual name also supersedes an automatic-title request."
  (unless (or (null continuation) (functionp continuation))
    (error "Invalid name publication continuation"))
  (let ((normalized
         (replace-regexp-in-string
          "[[:space:]\n\r]+" " " (string-trim (or name "")))))
    (setq normalized (copy-sequence normalized))
    (when (string-empty-p normalized)
      (user-error "Session name cannot be empty"))
    (che-session--update-state-async
     session (list (cons 'name-origin (or origin 'manual))
                   (cons 'auto-title-state 'complete)
                   (cons 'auto-title-requested-at nil))
     '(auto-title-request-id)
     (and continuation (lambda (_value _handle) (funcall continuation normalized)))
     normalized)))

(defun che-session-working-directory (session)
  "Return the working directory recorded for SESSION, or nil.
A recorded directory that no longer exists reads as nil so a stale value
cannot redirect commands at a missing path."
  (let ((directory (che-session-metadata-get session 'working-directory)))
    (when (and (stringp directory) (file-directory-p directory))
      (file-name-as-directory directory))))

(defun che-session-set-working-directory (session directory)
  "Record DIRECTORY as the working directory of SESSION.
Saves the session when `che-session-auto-save' is enabled, so the
directory survives reopening.  Returns the stored directory."
  (let ((expanded (file-name-as-directory (expand-file-name directory))))
    (che-session-metadata-set session 'working-directory expanded)
    (when (and session che-session-auto-save)
      (che-session-save-state session))
    expanded))

(defun che-session-root-directory (session)
  "Return the stable root directory of SESSION, or nil.

The root anchors project instructions, goals and project scope; it does
not follow /cd and is never inferred from another directory identity."
  (let ((directory (che-session-metadata-get session 'root-directory)))
    (and (stringp directory)
         (file-directory-p directory)
         (file-name-as-directory directory))))

(defun che-session-set-root-directory (session directory)
  "Record DIRECTORY as the stable root directory of SESSION.

The root changes only through this setter -- never through /cd -- so the
model's picture of where the project lives cannot drift with shell work.
Saves the session when `che-session-auto-save' is enabled.  Returns the
stored directory."
  (let ((expanded (file-name-as-directory (expand-file-name directory))))
    (che-session-metadata-set session 'root-directory expanded)
    (when (and session che-session-auto-save)
      (che-session-save-state session))
    expanded))

(defun che-session-set-directory-async (session key directory &optional continuation)
  "Commit DIRECTORY under KEY without publishing it before ACK.
KEY is `working-directory' or `root-directory'.  CONTINUATION receives the
normalized directory after publication; return the owned storage handle."
  (unless (memq key '(working-directory root-directory))
    (error "Invalid Session directory field"))
  (unless (or (null continuation) (functionp continuation))
    (error "Invalid directory publication continuation"))
  (unless (and (stringp directory) (file-directory-p directory))
    (user-error "Session directory does not exist"))
  (let ((canonical (file-name-as-directory (expand-file-name directory))))
    (che-session-set-metadata-async
     session key canonical
     (and continuation
          (lambda (_value _handle) (funcall continuation canonical))))))

(defun che-session--metadata-key (key)
  "Return KEY as the plain symbol used in stored metadata."
  (if (keywordp key)
      (intern (substring (symbol-name key) 1))
    key))

(defun che-session--metadata-as-alist (metadata)
  "Return METADATA as an alist keyed by plain symbols."
  (if (or (null metadata) (consp (car metadata)))
      metadata
    (let ((converted nil))
      (while (and metadata (cdr metadata))
        (push (cons (che-session--metadata-key (car metadata))
                    (cadr metadata))
              converted)
        (setq metadata (cddr metadata)))
      (nreverse converted))))

;; ------------------------------------------------------------------
;; Session Lifecycle
;; ------------------------------------------------------------------

(defun che-session--file-name (session-id)
  "Return the JSONL session file name for SESSION-ID."
  (expand-file-name (format "%s.jsonl" session-id)
                    che-session-directory))

(defvar che-session--id-counter 0
  "Monotonic counter for unique session identifiers.")

(defun che-session--generate-id ()
  "Return a session id that no live or stored session already owns.

The second-resolution timestamp keeps ids sortable, the process counter
makes two sessions created in the same second distinct, and the stored-file
check keeps a second Emacs from claiming a file this one already wrote."
  (let (id)
    (while (progn
             (setq id (format "%s-%s"
                              (format-time-string "%Y%m%d%H%M%S")
                              (cl-incf che-session--id-counter)))
             (file-exists-p (che-session--file-name id))))
    id))

(defun che-session--ensure-directory ()
  "Ensure session directory exists."
  (unless (file-directory-p che-session-directory)
    (make-directory che-session-directory t)))

(defun che-session-create (&optional name model-id model-name)
  "Create a new chat session with optional NAME and MODEL-ID.

Nil or blank NAME creates an anonymous session.  Its temporary display
label is derived from the stable session id and is replaced only by an
automatic first-turn title or an explicit rename.
MODEL-ID is the provider symbol to reach, defaults to
che-default-model if nil.
MODEL-NAME is the remote model id to ask that provider for.  Left nil,
the session follows whatever the provider's default is at the time of
each request, which is what most sessions want: pinning a name here
would freeze one snapshot of a setting the configuration may change.

Returns the newly created che-session struct."
  (che-session--ensure-directory)
  (let* ((id (che-session--generate-id))
         (now (current-time))
         (normalized-name
          (and (stringp name)
               (let ((trimmed (string-trim name)))
                 (unless (string-empty-p trimmed) trimmed))))
         (session (make-che-session
                   :id id
                   :name normalized-name
                   :created-at now
                   :updated-at now
                   :model-id (or model-id (bound-and-true-p che-default-model) 'kimi)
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
    (when che-session-auto-save
      (che-session-save session))
    session))

(defvar che-session--message-counter 0
  "Monotonic counter for unique message identifiers.")

(defun che-session-new-message-id (&optional prefix)
  "Return a message id that is unique within this Emacs process.
PREFIX defaults to \"msg\"."
  (format "%s-%s-%d"
          (or prefix "msg")
          (format-time-string "%Y%m%d%H%M%S")
          (cl-incf che-session--message-counter)))

(defconst che-session--header-json-keys
  '(type id createdAt)
  "Exact keys in the sole current Session header record.")

(defconst che-session--state-json-keys
  '(type name updatedAt modelId modelName approvalMode toolConfig
    parentSessionId branchId leafMessageId summaries metadata)
  "Exact keys in the sole current Session state record.")

(defconst che-session--message-json-keys
  '(type id role content contentParts timestamp parentId branchIds metadata
    toolCalls rawRequest rawResponse)
  "Exact keys in the sole current Session message record.")

(defconst che-session--tool-config-key-map
  '(("default" . :default)
    ("disabled-tools" . :disabled-tools)
    ("enabled-tools" . :enabled-tools)
    ("packs" . :packs)
    ("profile" . :profile)
    ("subagent-max-depth" . :subagent-max-depth))
  "Closed map of durable Session tool configuration keys.")

(defconst che-session--message-role-map
  '((":user" . :user)
    (":assistant" . :assistant)
    (":system" . :system)
    (":tool" . :tool))
  "Closed map of roles in durable Session message records.")

(defun che-session--assert-json-keys (data expected label)
  "Require DATA to contain exactly EXPECTED keys for LABEL."
  (let ((actual (and (listp data) (mapcar #'car data))))
    (unless (and actual
                 (= (length actual) (length expected))
                 (null (cl-set-exclusive-or actual expected :test #'eq)))
      (error "Invalid %s keys: %S" label actual))))

(defun che-session-history-file (session)
  "Return the absolute path of the file holding SESSION's history.

Derived rather than stored.  A path written into the record would keep
pointing at the old location after the session directory is moved or
renamed, and a stale absolute path is worse than none.  Public because
asking a session where its own history lives should not require a caller
to know the naming scheme."
  (and session (che-session--file-name (che-session-id session))))

(defun che-session--header-entry (session)
  "Return the JSONL header entry for SESSION."
  (list (cons 'type "header")
        (cons 'id (che-session-id session))
        (cons 'createdAt (format-time-string
                          "%Y-%m-%dT%H:%M:%S"
                          (che-session-created-at session)))))

(defun che-session--state-entry (session)
  "Return the JSONL state entry for SESSION.

Provider, model and name are mutable state. The immutable header contains
only the Session identity and creation time; model selection never rewrites it."
  (list (cons 'type "state")
        (cons 'name (che-session-name session))
        (cons 'updatedAt (format-time-string
                          "%Y-%m-%dT%H:%M:%S"
                          (che-session-updated-at session)))
        (cons 'modelId (symbol-name (che-session-model-id session)))
        (cons 'modelName (che-session-model-name session))
        (cons 'approvalMode (che-session--approval-mode-wire session))
        (cons 'toolConfig (che-session--plist-to-alist
                           (che-session--durable-tool-config
                            (che-session-tool-config session))))
        (cons 'parentSessionId (che-session-parent-session-id session))
        (cons 'branchId (che-session-branch-id session))
        (cons 'leafMessageId (che-session-leaf-message-id session))
        (cons 'summaries (or (che-session-summaries session) nil))
        (cons 'metadata (or (che-session-metadata session) nil))))

(defun che-session--message-entry (message)
  "Return the JSONL message entry for MESSAGE."
  (cons (cons 'type "message")
        (che-message--serialize message)))

(defvar che-session-after-save-functions nil
  "Functions called with a session once it has reached disk.

For things derived from a session rather than part of it -- an index of
what exists, for instance.  Errors are swallowed: nothing derived may
turn a successful save into a failed one.")

(defun che-session--after-save (session)
  "Tell `che-session-after-save-functions' that SESSION was written."
  (dolist (fn che-session-after-save-functions)
    (condition-case nil (funcall fn session) (error nil))))

(defun che-session-save (session)
  "Save SESSION to disk as a JSONL file.

The file holds a header entry, a state entry, and one entry per
message.  The write is atomic: content goes to a temporary file first
and is renamed over the target, so a crash mid-save cannot corrupt
the previous session file.
Returns t on success, nil on failure."
  (che-session--assert-ordered-p session)
  (che-session--ensure-directory)
  (let* ((filename (che-session--file-name (che-session-id session)))
         (temp-file (make-temp-file
                     (expand-file-name ".session-" che-session-directory)
                     nil ".jsonl")))
    (unwind-protect
        (progn
          (with-temp-file temp-file
            (insert (json-encode (che-session--header-entry session)) "\n")
            (insert (json-encode (che-session--state-entry session)) "\n")
            (dolist (message (che-session-messages session))
              (insert (json-encode (che-session--message-entry message)) "\n")))
          (rename-file temp-file filename t)
          (che-session--after-save session)
          t)
      (when (file-exists-p temp-file)
        (delete-file temp-file)))))

(defun che-session--append-message (session message)
  "Append MESSAGE and a fresh state entry to the session JSONL file.
Falls back to a full save when the file is missing."
  (che-session--assert-ordered-p session)
  (let ((filename (che-session--file-name (che-session-id session))))
    (if (not (file-exists-p filename))
        (che-session-save session)
      (che-session--append-jsonl-records
       filename
       (concat (json-encode (che-session--message-entry message)) "\n"
               (json-encode (che-session--state-entry session)) "\n"))
      (che-session--after-save session)
      t)))

(defun che-session-save-state (session)
  "Append SESSION's latest mutable state without copying message history.

Falls back to `che-session-save' when the session file does not exist.  State
entries are snapshots: the loader uses the last complete one, so a torn append
cannot corrupt the preceding durable state."
  (che-session--assert-ordered-p session)
  (let ((filename (che-session--file-name (che-session-id session))))
    (if (not (file-exists-p filename))
        (che-session-save session)
      (che-session--append-jsonl-records
       filename
       (concat (json-encode (che-session--state-entry session)) "\n"))
      (che-session--after-save session)
      t)))

;; ------------------------------------------------------------------
;; Detached Committed Candidates
;; ------------------------------------------------------------------

(defvar che-session-committed-revisions (make-hash-table :test #'equal)
  "Last committed journal revision per exact store key in this runtime.")

(defvar che-session--committed-views (make-hash-table :test #'equal)
  "Sealed committed logical view per exact store key in this runtime.

A view is a plist of JSON-ready records (:header :state :messages).  It is the
authority a candidate is sealed against and the content a commit adopts, and it
is never a live `che-session' object.")

(defun che-session--assert-ordered-p (session)
  "Refuse a synchronous write once SESSION owns an ordered writer.
One journal has one write owner.  As soon as a Session is on the ordered path,
the previous synchronous implementation must not append beside it."
  (when (che-session-store-get (car (che-session--authority-key session)) (che-session-id session))
    (error "Session journal has an ordered storage owner")))

(defun che-session--authority-key (session)
  "Return SESSION's exact runtime storage identity without opening a writer."
  (che-session-store--key (or (che-session-storage-root session)
                             che-session-directory)
                          (che-session-id session)))

(defun che-session-storage (session)
  "Return SESSION's ordered writer, freezing its root after successful admission."
  (let* ((key (che-session--authority-key session))
         (store (che-session-store-open (cdr key) (car key))))
    (setf (che-session-storage-root session) (copy-sequence (car key)))
    store))

(defconst che-session-storage-context-metadata-key 'sessionStoreContext
  "Committed state metadata key recording a Session's storage context.")

(defun che-session--logical-view (session &optional context)
  "Return a detached logical view of SESSION as JSON-ready records.

The view holds exactly the header, state and message records a full save writes,
deep-copied away from SESSION so that no later caller mutation can reach it.
CONTEXT, when supplied, is recorded in the view's committed state record."
  (che-session-store--copy-detached
   (list :header (che-session--header-entry session)
         :state (che-session--storage-state-entry session context)
         :messages (mapcar #'che-session--message-entry (che-session-messages session)))))

(defun che-session--entry-line (entry)
  "Return one complete JSONL record line for ENTRY."
  (concat (json-encode entry) "\n"))

(defun che-session--entries-bytes (entries)
  "Return detached ENTRIES as complete journal bytes."
  (apply #'concat (mapcar #'che-session--entry-line entries)))

(defun che-session--view-bytes (view)
  "Return detached VIEW as complete journal bytes."
  (concat (che-session--entry-line (plist-get view :header))
          (che-session--entry-line (plist-get view :state))
          (che-session--entries-bytes (plist-get view :messages))))

(defun che-session--view-compose (view entries)
  "Return a temporary read-only projection of VIEW with ENTRIES applied.
Both inputs are owned detached records. Borrow their bodies only for immediate
serialized comparison; never publish or retain this result across a yield.
The fresh outer view and message spine do not mutate either input."
  (let ((composed (copy-sequence view)) appended)
    (dolist (entry entries)
      (let ((type (cdr (assq 'type entry))))
        (cond
         ((equal type "header") (setq composed (plist-put composed :header entry)))
         ((equal type "state") (setq composed (plist-put composed :state entry)))
         (t (push entry appended)))))
    (setq composed (plist-put composed :messages
                              (append (plist-get composed :messages)
                                      (nreverse appended))))
    composed))

(defun che-session-result-key (reference)
  "Return the four-field data lookup key for normalized REFERENCE."
  (mapcar (lambda (key) (alist-get key reference)) '(sessionId runId sha256 bytes)))

(defun che-session-remember-result (session reference text)
  "Retain verified TEXT for REFERENCE privately, without granting effect authority."
  (unless (and (equal (che-session-id session) (alist-get 'sessionId reference))
               (stringp text))
    (error "Foreign Session result value"))
  (unless (hash-table-p (che-session-result-values session))
    (setf (che-session-result-values session) (make-hash-table :test #'equal)))
  (let* ((table (che-session-result-values session))
         (key (che-session-result-key reference)))
    (when (and (>= (hash-table-count table) 65536) (not (gethash key table)))
      (error "Excessive Session result values"))
    (puthash key text table)))

(defun che-session-result-value (session reference)
  "Return privately verified REFERENCE bytes, never re-reading or authorizing effects."
  (let* ((table (che-session-result-values session))
         (value (and (hash-table-p table)
                     (gethash (che-session-result-key reference) table 'missing))))
    (unless (stringp value) (error "Unattached Session result value"))
    value))

(defun che-session--detached-session (session)
  "Return SESSION with independently owned mutable durable values.
The observer copy cannot alias the sealed candidate or the caller's strings,
message records, nested metadata or vectors."
  (let ((source (copy-che-session session)))
    (setf (che-session-result-values source) nil)
    (che-session-store--copy-detached source)))

(defun che-session--storage-context (context)
  "Return CONTEXT as committed storage context, or nil when none was supplied.

CONTEXT is the caller's Task/Run/profile identity.  Each supplied value is a
bounded non-empty string; nothing here is ever taken from a worker
acknowledgement."
  (let (recorded)
    (dolist (pair (list (cons 'runId (cons (plist-get context :run-id) "Run"))
                        (cons 'taskId (cons (plist-get context :task-id) "task"))
                        (cons 'profileId (cons (plist-get context :profile) "profile"))))
      (let ((value (car (cdr pair))))
        (unless (null value)
          (unless (and (stringp value) (< 0 (length value) 257))
            (error "Invalid Session storage %s identity" (cdr (cdr pair))))
          (push (cons (car pair) (copy-sequence value)) recorded))))
    (nreverse recorded)))

(defun che-session--stamp-storage-revision (entry revision)
  "Return detached ENTRY carrying REVISION as its committed journal revision.

The revision is stamped into the state record the mutation writes, so
the committed bytes carry the revision that was committed instead of a
number a reader would have to infer from the record count."
  (unless (and (integerp revision) (<= 0 revision))
    (error "Invalid Session storage revision"))
  (let* ((stamp (che-session-store--copy-detached entry))
         (cell (assq 'metadata stamp))
         (metadata (and cell (cdr cell))))
    (if cell
        (let ((existing (assq che-session-storage-context-metadata-key metadata)))
          (if existing
              (let ((revision-cell (assq 'revision (cdr existing))))
                (if revision-cell
                    (setcdr revision-cell revision)
                  (setcdr existing (cons (cons 'revision revision) (cdr existing)))))
            (setcdr cell (cons (cons che-session-storage-context-metadata-key
                                     (list (cons 'revision revision)))
                               metadata))))
      (setq stamp (cons (cons 'metadata
                              (list (cons che-session-storage-context-metadata-key
                                          (list (cons 'revision revision)))))
                        stamp)))
    stamp))

(defun che-session--stamped-view (view revision)
  "Return VIEW whose staged state record records REVISION when any."
  (if (null revision)
      view
    (plist-put view :state
               (che-session--stamp-storage-revision (plist-get view :state) revision))))

(defun che-session--stamped-entries (entries revision)
  "Return staged ENTRIES whose state record records REVISION when any."
  (if (null revision)
      entries
    (mapcar (lambda (entry)
              (if (equal (cdr (assq 'type entry)) "state")
                  (che-session--stamp-storage-revision entry revision)
                entry))
            entries)))

(defun che-session--storage-state-entry (session context)
  "Return SESSION's detached state record, carrying committed CONTEXT when any."
  (let ((entry (che-session-store--copy-detached (che-session--state-entry session)))
        (recorded (che-session--storage-context context)))
    (if (null recorded)
        entry
      (let* ((metadata (or (cdr (assq 'metadata entry)) nil))
             (existing (assq che-session-storage-context-metadata-key metadata)))
        (if existing
            (setcdr existing recorded)
          (setcdr (assq 'metadata entry)
                  (cons (cons che-session-storage-context-metadata-key recorded)
                        metadata)))
        entry))))

(defun che-session--journal-content (session)
  "Return SESSION's complete journal content exactly as a full save writes it.

The content carries the revision this Session's next journal mutation commits,
so it is byte-identical to what that save writes rather than a
revision-free view."
  (che-session--view-bytes
   (che-session--stamped-view
    (che-session--logical-view session)
    (1+ (che-session-store-base-revision (che-session-storage session))))))

(defun che-session-committed-revision (session)
  "Return SESSION's committed journal revision in this runtime, if any."
  (and session (gethash (che-session--authority-key session) che-session-committed-revisions)))

(defun che-session-committed-view (session)
  "Return a detached copy of SESSION's committed logical view, or nil.

The view is the candidate adopted at the last commit acknowledgement: its
header, state and message records as JSON-ready data.  It is not the live
Session, so a mutation made after a candidate was sealed is not in it.  A
runtime that adopted an existing journal without committing through this
Session has no view yet."
  (and session (che-session-store--copy-detached (gethash (che-session--authority-key session) che-session--committed-views))))

(defun che-session-pending-intents (session)
  "Return SESSION's staged, uncommitted intents in write order.

Pending intent is not committed Session state: it is not published, cannot
authorize an effect and is not in `che-session-committed-view'."
  (let ((store (che-session-store-get (car (che-session--authority-key session)) (che-session-id session))))
    (and store (che-session-store-pending-intents store))))

(defun che-session--owned-predecessor (store)
  "Return STORE's last queued journal candidate for preparation, never effects."
  (che-session-store--assert-owner store)
  (when (che-session-store-publication store)
    (error "Session preparation awaits its owned publication verification"))
  (when (che-session-store-frozen-p store)
    (error "Session preparation owner is frozen"))
  (let ((predecessor (car (last (che-session-store--pending-mutations store)))))
    (when predecessor
      (let* ((seal (che-session-store-candidate-sealed predecessor))
             (session (plist-get seal :session)))
        (unless (and (eq 'queued (che-session-store-candidate-status predecessor))
                     (= (che-session-store-candidate-revision predecessor)
                        (che-session-store-base-revision store))
                     (equal (plist-get seal :session-id)
                            (che-session-store-session-id store))
                     (che-session-p session)
                     (equal (che-session-id session)
                            (che-session-store-session-id store)))
          (error "Session preparation predecessor identity mismatch"))))
    predecessor))

(defun che-session--seal-candidate (session kind entries context &optional deferred)
  "Return a detached candidate seal for SESSION, or refuse a stale one.

The candidate is computed against the owned candidate-chain revision: its
detached logical view, its exact append delta, its committed bytes and the
Task/Run/profile context it was computed under are all sealed here.  An append
delta must be exactly the owned predecessor view plus the caller's mutation
before writer dispatch. Immediate sealing checks it here; deferred sealing
checks it under the same store preparation reservation.  Nothing in the seal is re-read from
SESSION afterwards, so a caller mutation during a delayed commit cannot change
what is published.  A delta that removes history must be staged as a full
replacement instead. DEFERRED reserves complete detached records without
encoding; its owner must validate composition and bytes before writer dispatch."
  (let* ((store (che-session-storage session))
         (base (che-session-store-base-revision store))
         (revision (and (che-session-store-journal-mutation-kind-p kind) (1+ base)))
         (delta (and (eq kind 'append-jsonl)
                     (che-session--stamped-entries
                      (che-session-store--copy-detached entries) revision)))
         (predecessor (che-session--owned-predecessor store))
         (committed (if predecessor
                        (plist-get (che-session-store-candidate-sealed predecessor) :view)
                      (gethash (che-session--authority-key session) che-session--committed-views)))
         (view (che-session--stamped-view (che-session--logical-view session context)
                                          revision))
         (bytes nil))
    (when (and (not deferred) committed delta
               (not (equal (che-session--view-bytes view)
                           (che-session--view-bytes
                            (che-session--view-compose committed delta)))))
      ;; A staged delta must be the committed revision plus the caller's own
      ;; mutation; anything else would publish or drop state that was never
      ;; staged.
      (error "Session candidate does not extend its committed revision"))
    (let ((seal (list :session-id (copy-sequence (che-session-id session))
          :store-key (che-session-store--copy-detached (che-session-store-key store))
          :kind kind
          :base-revision base
          :digest (and bytes (secure-hash 'sha256 (encode-coding-string bytes 'utf-8-unix)))
          :predecessor-view (and committed delta
                                 (che-session-store--copy-detached committed))
          :context (che-session-store--copy-detached context)
          :view view
          :entries delta
          :session (che-session--detached-session session))))
      (unless deferred
        (setq bytes (che-session--entries-bytes (che-session--journal-entries seal)))
        (setf (plist-get seal :digest)
              (secure-hash 'sha256 (encode-coding-string bytes 'utf-8-unix))))
      seal)))

(defun che-session--journal-entries (seal)
  "Derive physical append records from SEAL's admitted logical predecessor.
Metadata references are scoped to the immediately preceding state, never files."
  (if (eq (plist-get seal :kind) 'replace-jsonl)
      (let ((view (plist-get seal :view)))
        (cons (plist-get view :header)
              (cons (plist-get view :state) (plist-get view :messages))))
    (let ((previous (plist-get (plist-get seal :predecessor-view) :state)) records)
      (dolist (entry (plist-get seal :entries))
        (if (not (equal (alist-get 'type entry) "state"))
            (push entry records)
          (unless previous (error "Incremental state requires its admitted predecessor"))
          (let* ((old (alist-get 'metadata previous))
                 (metadata (alist-get 'metadata entry))
                 (base (alist-get 'revision (alist-get che-session-storage-context-metadata-key old)))
                 (delta (mapcar (lambda (member) (cons (car member) (cdr member))) entry))
                 changed reused patched order)
            (unless (and (integerp base) (> base 0))
              (error "Incremental state requires a recorded predecessor revision"))
            (dolist (member metadata)
              (let ((prior (assq (car member) old))
                    (name (symbol-name (car member))))
                (push name order)
                (cond
                 ((and prior (equal (cdr prior) (cdr member))) (push name reused))
                 ((and prior (not (eq (car member) che-session-storage-context-metadata-key))
                       (or (consp (cdr member)) (vectorp (cdr member))
                                 (hash-table-p (cdr member))))
                  (push (list (cons 'name name)
                              (cons 'patch (che-session-delta-build (cdr member) (cdr prior)))) patched))
                 (t (push member changed)))))
            (setcdr (assq 'type delta) "state-delta")
            (setcdr (assq 'metadata delta) (nreverse changed))
            (push (append delta
                          (list (cons 'baseRevision base)
                                (cons 'metadataReuse (vconcat (nreverse reused)))
                                (cons 'metadataPatches (vconcat (nreverse patched)))
                                (cons 'metadataOrder (vconcat (nreverse order))))) records)
            (setq previous entry))))
      (nreverse records))))

(defun che-session--expand-state-delta (raw previous)
  "Validate physical RAW against PREVIOUS and return one full raw JSON state.
Neither input is mutated. This runs in the owned reader for executable restore."
  (unless (and (hash-table-p raw) (hash-table-p previous))
    (error "Incremental state has no predecessor"))
  (let ((keys (append che-session--state-json-keys
                      '(baseRevision metadataReuse metadataPatches metadataOrder))))
    (unless (and (= (hash-table-count raw) (length keys))
                 (cl-every (lambda (key) (not (eq (gethash (symbol-name key) raw :absent) :absent))) keys))
      (error "Invalid incremental state keys")))
  (let* ((old (gethash "metadata" previous))
         (changes (gethash "metadata" raw))
         (context (and (hash-table-p old) (gethash "sessionStoreContext" old)))
         (base (and (hash-table-p context) (gethash "revision" context)))
         (reuse (gethash "metadataReuse" raw))
         (patches (gethash "metadataPatches" raw))
         (resolved (make-hash-table :test #'equal))
         (order (gethash "metadataOrder" raw))
         (seen (make-hash-table :test #'equal))
         (metadata (make-hash-table :test #'equal))
         (state (copy-hash-table raw)))
    (unless (and (integerp base) (> base 0) (equal base (gethash "baseRevision" raw))
                 (or (null changes) (hash-table-p changes))
                 (vectorp reuse) (vectorp patches) (vectorp order))
      (error "Invalid incremental state predecessor or members"))
    (seq-doseq (name reuse)
      (unless (and (stringp name) (not (gethash name seen))
                   (not (eq (gethash name old :absent) :absent)))
        (error "Invalid reused metadata member"))
      (puthash name t seen))
    (when changes
      (maphash (lambda (name _value)
                 (when (gethash name seen) (error "Overlapping metadata members"))
                 (puthash name t seen)) changes))
    (seq-doseq (member patches)
      (che-session-delta--keys member '("name" "patch"))
      (let ((name (gethash "name" member)))
        (unless (and (stringp name) (not (gethash name seen))
                     (not (eq (gethash name old :absent) :absent)))
          (error "Invalid patched metadata member"))
        (puthash name t seen)
        (puthash name (che-session-delta-expand (gethash "patch" member) (gethash name old)) resolved)))
    (unless (= (length order) (hash-table-count seen))
      (error "Incomplete metadata member order"))
    (seq-doseq (name order)
      (unless (and (stringp name) (gethash name seen))
        (error "Invalid or duplicate metadata member order"))
      (remhash name seen)
      (puthash name (cond ((not (eq (gethash name resolved :absent) :absent)) (gethash name resolved))
                          ((and changes (not (eq (gethash name changes :absent) :absent))) (gethash name changes))
                          (t (gethash name old))) metadata))
    (dolist (key '("baseRevision" "metadataReuse" "metadataPatches" "metadataOrder")) (remhash key state))
    (puthash "type" "state" state)
    (puthash "metadata" (and (> (hash-table-count metadata) 0) metadata) state)
    state))

(defun che-session--commit-publication (verification &optional adoption)
  "Return the callback adopting the owned VERIFICATION's sealed snapshot.
Exact byte and predecessor comparisons run before this callback. The final
source recheck precedes adoption, committed authority and detached observers.
This is a storage outcome; effects use the candidate's continuation."
  (lambda (_value handle)
    (let* ((seal (che-session-publication-seal-take verification))
           (store-key (plist-get seal :store-key))
           (view (plist-get seal :view)))
      (when adoption
        (funcall adoption (plist-get seal :session) handle))
      (puthash store-key (che-session-store--copy-detached view) che-session--committed-views)
      (puthash store-key (che-session-store-handle-revision-committed handle)
               che-session-committed-revisions)
      (che-session--after-save (che-session--detached-session
                                (plist-get seal :session))))))

(defun che-session--commit-seal (store seal continuation &optional adoption publication-check preparation)
  "Queue frozen SEAL on STORE without reading its source Session.
PREPARATION optionally completes a private seal, bytes and caller checker under
STORE's preparation lifecycle. ADOPTION runs only after exact ACK verification."
  (require 'che-session-publication-seal)
  (che-session-store--assert-owner store)
  (unless (and (equal (che-session-store-session-id store) (plist-get seal :session-id))
               (equal (che-session-store-key store) (plist-get seal :store-key)))
    (error "Session seal belongs to another storage owner"))
  (let* ((kind (plist-get seal :kind))
         (bytes (unless preparation
                  (che-session--entries-bytes (che-session--journal-entries seal))))
         (verification (and bytes (che-session-publication-seal-create
                                   seal (encode-coding-string bytes 'utf-8-unix))))
         (publish (and verification (che-session--commit-publication verification adoption)))
         (caller-check publication-check))
    (che-session-store-submit
     store kind bytes
     :base-revision (plist-get seal :base-revision)
     :context (che-session-store--copy-detached (plist-get seal :context))
     :sealed seal
     :intent (list :kind kind :revision (1+ (plist-get seal :base-revision))
                   :entries (plist-get seal :entries))
     :preparation
     (and preparation
          (lambda (owned intent done)
            (funcall preparation owned intent
                     (lambda (completed payload extra-check)
                       (condition-case nil
                           (if (null completed) (funcall done nil)
                             (unless (and (equal (plist-get completed :session-id)
                                                 (plist-get seal :session-id))
                                          (equal (plist-get completed :store-key)
                                                 (che-session-store-key store))
                                          (eq (plist-get completed :kind) kind)
                                          (equal (plist-get completed :base-revision)
                                                 (plist-get seal :base-revision))
                                          (che-session-p (plist-get completed :session))
                                          (equal (che-session-id (plist-get completed :session))
                                                 (plist-get seal :session-id)))
                               (error "Session prepared seal identity mismatch"))
                             (setq verification (che-session-publication-seal-create completed payload)
                                   publish (che-session--commit-publication verification adoption)
                                   caller-check (if (and publication-check extra-check)
                                                    (che-session-publication-seal-compose
                                                     publication-check extra-check)
                                                  (or publication-check extra-check)))
                             (funcall done payload))
                         (error (funcall done nil)))))))
     :publication-check
     (lambda (value handle done)
       (unless verification (error "Session preparation has no verified seal"))
       (funcall (che-session-publication-seal-compose
                 (che-session-publication-seal-check verification) caller-check)
                value handle done))
     :publish
     (lambda (value handle)
       (che-session-store--assert-owner store)
       (when (che-session-store-frozen-p store) (error "Session publication owner is frozen"))
       (unless (and (equal (che-session-store-handle-session-id handle) (plist-get seal :session-id))
                    (eq (che-session-store-handle-kind handle) kind)
                    (= (che-session-store-handle-revision-committed handle)
                       (1+ (plist-get seal :base-revision))))
         (error "Session publication identity does not match its seal"))
       (funcall publish value handle))
     :continuation continuation)))

(defun che-session--commit-candidate (session kind entries continuation context)
  "Queue KIND for SESSION as a detached candidate and return its handle.
CONTINUATION runs once after the exact sealed commit has been published."
  (che-session--commit-seal
   (che-session-storage session)
   (che-session--seal-candidate session kind entries context) continuation))

(defun che-session-commit-records (session entries &optional continuation context)
  "Queue ENTRIES as SESSION's next journal candidate and return its handle.

ENTRIES is the staged append delta as detached JSON-ready records.  A Session
whose journal is not yet known committed queues a complete detached save rather
than an append, because an append cannot supply its own header.  The candidate
is not committed Session state: its publication runs only after the commit
acknowledgement, and CONTINUATION runs at most once, after publication, only for
a committed candidate."
  (let* ((store (che-session-storage session))
         (established (che-session-store-established-p store)))
    (che-session--commit-candidate session
                                   (if established 'append-jsonl 'replace-jsonl)
                                   entries continuation context)))

(defun che-session-save-async (session &optional continuation context)
  "Queue a detached complete-save candidate for SESSION and return its handle.

The candidate's whole content is sealed from SESSION here, so a later caller
mutation is not part of it.  CONTINUATION runs at most once, after publication."
  (che-session--commit-candidate session 'replace-jsonl nil continuation context))

(defun che-session-save-state-async (session &optional continuation context)
  "Queue SESSION's latest state as a detached committed candidate."
  (che-session-commit-records
   session (list (che-session--storage-state-entry session context))
   continuation context))

(defun che-session-set-metadata-async (session key value &optional continuation)
  "Commit KEY and VALUE without publishing SESSION metadata before ACK."
  (che-session-update-metadata-async session (list (cons key value)) nil continuation))

(defun che-session-update-metadata-async (session updates removals &optional continuation)
  "Commit alist UPDATES and REMOVALS atomically after ACK and publication CAS.
Keys use canonical Session symbol identity and cannot occur more than once.
CONTINUATION reports publication after the existing save observers."
  (che-session--update-state-async session updates removals continuation))

(defun che-session--owned-storage-context (session predecessor)
  "Detach only SESSION's context fields from its exact owned PREDECESSOR.
Read the private immutable view synchronously; never retain its history or expose
it to callers. This projection is not a content baseline or publication proof."
  (let* ((view (if predecessor
                   (plist-get (che-session-store-candidate-sealed predecessor) :view)
                 (gethash (che-session--authority-key session)
                          che-session--committed-views)))
         (recorded (alist-get che-session-storage-context-metadata-key
                              (alist-get 'metadata (plist-get view :state)))))
    (che-session-store--copy-detached
     (list :run-id (alist-get 'runId recorded)
           :task-id (alist-get 'taskId recorded)
           :profile (alist-get 'profileId recorded)))))

(defun che-session--update-state-async (session updates removals continuation &optional name tool-config-update)
  "Commit metadata and optional NAME/TOOL-CONFIG-UPDATE as one owned state.
TOOL-CONFIG-UPDATE is nil or a one-element list, allowing an explicit nil config."
  (require 'che-session-publication-check)
  (require 'che-session-model-preparation)
  (unless (or (null continuation) (functionp continuation))
    (error "Invalid metadata publication continuation"))
  (unless (and (proper-list-p updates) (proper-list-p removals)
               (seq-every-p #'consp updates))
    (error "Invalid metadata transaction"))
  (let (seen)
    (dolist (key (append (mapcar #'car updates) removals))
      (unless (symbolp key) (error "Invalid metadata transaction key"))
      (let ((canonical (che-session--metadata-key key)))
        (when (memq canonical seen)
          (error "Duplicate metadata transaction key"))
        (push canonical seen))))
  (let* ((store (che-session-storage session))
         (predecessor (che-session--owned-predecessor store))
         (source (if predecessor
                     (plist-get (che-session-store-candidate-sealed predecessor) :session)
                   session))
         (context (che-session--owned-storage-context session predecessor))
         (baseline (che-session--logical-view source))
         (candidate (che-session--detached-session source)))
    (dolist (entry updates)
      (che-session-metadata-set
       candidate (car entry) (che-session-store--copy-detached (cdr entry))))
    (dolist (key removals) (che-session-metadata-remove candidate key))
    (when name (setf (che-session-name candidate) name))
    (when tool-config-update
      (setf (che-session-tool-config candidate)
            (che-session-store--copy-detached (car tool-config-update))))
    (setf (che-session-updated-at candidate) (current-time))
    (let* ((kind (if (che-session-store-established-p store) 'append-jsonl 'replace-jsonl))
           (seal (che-session--seal-candidate
                  candidate kind (list (che-session--storage-state-entry candidate context))
                  context t)))
      (che-session--commit-seal
       store seal continuation
       (lambda (committed _handle)
         (when name
           (setf (che-session-name session)
                 (che-session-store--copy-detached (che-session-name committed))))
         (when tool-config-update
           (setf (che-session-tool-config session)
                 (che-session-store--copy-detached (che-session-tool-config committed))))
         (setf (che-session-metadata session)
               (che-session-store--copy-detached (che-session-metadata committed))
               (che-session-updated-at session)
               (che-session-store--copy-detached (che-session-updated-at committed))))
       nil
       (lambda (owned _intent complete)
         (che-session-model-preparation-run
          owned baseline
          (lambda (completed payload expected)
            (funcall complete completed payload
                     (and completed
                          (che-session-publication-check-create session expected))))))))))

(defun che-session-append-messages-async (session messages &optional continuation context)
  "Commit ordered MESSAGES from the owned head, adopting live history after ACK.
Exact duplicates return nil without notifications; conflicting IDs refuse the
whole batch. CONTINUATION receives the acknowledgement value and committed
handle after publication. Its arity is admitted before any storage acquisition."
  (require 'che-session-publication-check)
  (require 'che-session-model-preparation)
  (unless (and (proper-list-p messages) messages
               (or (null continuation) (functionp continuation)))
    (error "Invalid Session message batch"))
  (when continuation
    (let ((arity (func-arity continuation)))
      (unless (and (<= (car arity) 2)
                   (or (eq (cdr arity) 'many) (>= (cdr arity) 2)))
        (error "Session message continuation must accept value and handle"))))
  (let* ((store (che-session-storage session))
         (predecessor (che-session--owned-predecessor store))
         (source (if predecessor
                     (plist-get (che-session-store-candidate-sealed predecessor) :session)
                   session))
         (baseline (che-session--logical-view source))
         (candidate (che-session--detached-session source))
         entries)
    (dolist (message messages)
      (unless (and (che-message-p message)
                   (stringp (che-message-id message))
                   (not (string-empty-p (che-message-id message))))
        (error "Invalid Session message identity"))
      (let ((existing (cl-find (che-message-id message)
                               (che-session-messages candidate)
                               :key #'che-message-id :test #'equal)))
        (if existing
            (unless (equal (che-session--message-entry existing)
                           (che-session--message-entry message))
              (error "Conflicting Session message identity"))
          (let ((che-session-auto-save nil)
                (owned (che-session-store--copy-detached message)))
            (che-session-add-message candidate owned)
            (push (che-session--message-entry owned) entries)))))
    (when entries
      (let* ((kind (if (che-session-store-established-p store) 'append-jsonl 'replace-jsonl))
             (seal (che-session--seal-candidate
                    candidate kind
                    (append (nreverse entries)
                            (list (che-session--storage-state-entry candidate context)))
                    context t)))
        (che-session--commit-seal
         store seal continuation
         (lambda (committed _handle)
           (setf (che-session-messages session)
                 (che-session-store--copy-detached (che-session-messages committed))
                 (che-session-metadata session)
                 (che-session-store--copy-detached (che-session-metadata committed))
                 (che-session-leaf-message-id session)
                 (che-session-store--copy-detached (che-session-leaf-message-id committed))
                 (che-session-updated-at session)
                 (che-session-store--copy-detached (che-session-updated-at committed))))
         nil
         (lambda (owned _intent complete)
           (che-session-model-preparation-run
            owned baseline
            (lambda (completed payload expected)
              (funcall complete completed payload
                       (and completed
                            (che-session-publication-check-create session expected)))))))))))

(defun che-session-adopt-storage (session expectation callback)
  "Admit SESSION's committed journal through its ordered asynchronous reader.

EXPECTATION is the captured baseline: the digest, size, revision and context
identity captured before the read.  CALLBACK receives the store and the
admission result exactly once, and runs only after the owned reader has
returned a complete result that matched it.  Admission reads no journal on the
parent thread, queues no job, replays no finished tool and authorizes no
effect; it continues SESSION's write order from the journal's own revision."
  (unless (functionp callback)
    (error "Ordered Session admission requires a callback"))
  (let* ((id (che-session-id session))
         (key (che-session--authority-key session)))
    (unless (and (stringp id) (< 0 (length id)))
      (error "Ordered Session storage requires a Session identity"))
    (che-session-store-adopt-async
     id (car key) expectation
     (lambda (store admission)
       (when store
         (setf (che-session-storage-root session) (copy-sequence (car key)))
         (puthash key (plist-get admission :revision) che-session-committed-revisions))
       (funcall callback store admission)))))

(defun che-session--append-jsonl-records (filename records)
  "Append complete JSONL RECORDS to FILENAME without copying its history.

Session files grow for the lifetime of a conversation.  Copying the whole
file for every message makes persistence linear in transcript size and blocks
the Emacs UI.  A torn final line is tolerated by the loader, while the boundary
repair below prevents it from being joined to the next valid record."
  (che-session--ensure-jsonl-boundary filename)
  (write-region records nil filename 'append 'silent))

(defun che-session--ensure-jsonl-boundary (filename)
  "Ensure FILENAME ends at a JSONL record boundary before appending."
  (when (and (file-exists-p filename)
             (> (file-attribute-size (file-attributes filename)) 0))
    (with-temp-buffer
      (let ((size (file-attribute-size (file-attributes filename))))
        (insert-file-contents-literally filename nil (1- size) size)
        (unless (eq (char-before (point-max)) ?\n)
          (write-region "\n" nil filename 'append 'silent))))))

(defun che-session--decoded-json-value (value)
  "Normalize parsed JSON VALUE to alists while preserving empty objects."
  (cond
   ((hash-table-p value)
    (if (zerop (hash-table-count value))
        value
      (let (entries)
        (maphash (lambda (key item)
                   (push (cons (intern key)
                               (che-session--decoded-json-value item)) entries))
                 value)
        (nreverse entries))))
   ((vectorp value)
    (vconcat (mapcar #'che-session--decoded-json-value (append value nil))))
   (t value)))

(defconst che-session--read-chunk-bytes (* 1024 1024))
(defconst che-session--read-record-max-bytes (* 64 1024 1024))

(defun che-session--map-jsonl-lines (filename callback)
  "Visit UTF-8 records in FILENAME with bounded byte reads.
Memory holds one bounded record, not the entire journal."
  (let* ((before (file-attributes filename))
         (size (file-attribute-size before))
         (offset 0) (bytes 0) parts)
    (cl-labels ((part (text final)
                  (cl-incf bytes (length text))
                  (when (> bytes che-session--read-record-max-bytes)
                    (error "Session record exceeds decoder bound"))
                  (push text parts)
                  (when final
                    (funcall callback (string-trim
                                       (decode-coding-string
					(apply #'concat (nreverse parts)) 'utf-8)))
                    (setq parts nil bytes 0))))
	       (with-temp-buffer
		 (set-buffer-multibyte nil)
		 (while (< offset size)
		   (erase-buffer)
		   (let ((end (min size (+ offset che-session--read-chunk-bytes))))
		     (insert-file-contents-literally filename nil offset end)
		     (setq offset end))
		   (goto-char (point-min))
		   (let ((start (point)))
		     (while (search-forward "\n" nil t)
		       (part (buffer-substring-no-properties start (1- (point))) t)
		       (setq start (point)))
		     (when (< start (point-max))
		       (part (buffer-substring-no-properties start (point-max)) nil)))))
	       (when parts (part "" t)))
    (let ((after (file-attributes filename)))
      (unless (and (equal (file-attribute-inode-number before)
                          (file-attribute-inode-number after))
                   (equal (file-attribute-device-number before)
                          (file-attribute-device-number after))
                   (equal size (file-attribute-size after))
                   (equal (file-attribute-modification-time before)
                          (file-attribute-modification-time after)))
        (error "Session journal changed during restoration")))))

(defun che-session--load-jsonl (filename)
  "Load FILENAME without retaining the complete journal in memory.
Later state entries override earlier ones. Corrupt lines are skipped."
  (let (header state message-datas)
    (che-session--map-jsonl-lines
     filename
     (lambda (line)
       (unless (string-empty-p line)
         (let ((entry (condition-case nil
                          (json-parse-string line
                                             :object-type 'hash-table
                                             :array-type 'array
                                             :null-object nil
                                             :false-object :json-false)
                        (error nil))))
           (when (hash-table-p entry)
             ;; Every state's top-level schema is checked, but only the
             ;; final state needs recursive value conversion. Old states
             ;; can contain large historical run snapshots.
             (let ((kind (gethash "type" entry)))
               (when (equal kind "state-delta")
                 (setq entry (che-session--expand-state-delta entry state) kind "state"))
               (unless (equal kind "state")
                 (setq entry (che-session--decoded-json-value entry)))
               (pcase kind
                 ("header"
                  (che-session--assert-json-keys
                   entry che-session--header-json-keys "Session header")
                  (when header
                    (error "Duplicate Session header"))
                  (setq header entry))
                 ("state"
                  (let (keys)
                    (maphash (lambda (key _value) (push (cons (intern key) nil) keys)) entry)
                    (che-session--assert-json-keys
                     keys che-session--state-json-keys "Session state"))
                  (setq state entry))
                 ("message"
                  (che-session--assert-json-keys
                   entry che-session--message-json-keys "Session message")
                  (push entry message-datas)))))))))
    (unless header
      (error "Session header is required"))
    (unless state
      (error "Session state is required"))
    (setq state (che-session--decoded-json-value state))
    (che-session--deserialize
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
           (cons 'metadata (cdr (assoc 'metadata state)))))))
(defvar che-session--unreadable-files nil
  "Session files the last listing refused, as (ID . REASON).

A file written by an earlier version is refused on purpose; this project does
not migrate.  What must not happen is that the refusal looks like an empty
history, which is what it looked like until the reason was kept.")

(defun che-session--load-with-reason (session-id)
  "Return (SESSION . REASON) for SESSION-ID; exactly one of them is non-nil.

One read answers both questions, so a listing can say which files it refused
without reading them twice."
  (let ((filename (che-session--file-name session-id))
        session
        reason)
    (when (file-exists-p filename)
      (condition-case err
          (setq session (che-session--load-jsonl filename))
        (error (setq reason (error-message-string err)))))
    (if session
        (progn
          (run-hook-with-args 'che-session-after-load-functions session)
          (cons session nil))
      (cons nil (or reason "the session file is missing")))))

(defun che-session-load (session-id)
  "Load session with SESSION-ID from disk.

Returns the che-session struct, or nil if not found or unreadable."
  (car (che-session--load-with-reason session-id)))

(defun che-session-load-error (session-id)
  "Return the reason SESSION-ID cannot be read, or nil when it can."
  (cdr (che-session--load-with-reason session-id)))

(defun che-session-unreadable-report ()
  "Return one line describing session files the last listing refused, or nil.

Refusing them is the project's clean-break rule; saying so is what keeps a
refusal from being indistinguishable from having no history at all."
  (when che-session--unreadable-files
    (let* ((count (length che-session--unreadable-files))
           (first (car che-session--unreadable-files))
           (dir (file-name-as-directory
                 (directory-file-name che-session-directory))))
      (format (concat "%d session file%s could not be read and %s kept in %s"
                      " (first: %s — %s)")
              count (if (= count 1) "" "s") (if (= count 1) "is" "are")
              dir (car first) (cdr first)))))

(defun che-session-delete (session-id)
  "Delete session with SESSION-ID from disk.

Returns t if deleted, nil if file did not exist."
  (let ((filename (che-session--file-name session-id))
        (deleted nil))
    (when (file-exists-p filename)
      (delete-file filename)
      (setq deleted t))
    deleted))

(defun che-session-rename (session-id new-name)
  "Queue NEW-NAME for SESSION-ID and return its storage handle.
The legacy cold lookup remains synchronous; naming itself publishes after ACK."
  (let ((session (che-session-load session-id)))
    (when session
      (che-session-set-name session new-name 'manual))))

;; ------------------------------------------------------------------
;; Session Listing
;; ------------------------------------------------------------------

(defun che-session-list ()
  "Return a list of all saved sessions.

Returns a list of che-session structs, sorted by updated-at descending."
  (che-session--ensure-directory)
  (let (sessions
        unreadable
        (seen (make-hash-table :test 'equal)))
    (dolist (file (directory-files
                   che-session-directory
                   t
                   "\\.jsonl$"))
      ;; A dotfile here is a writer's temp artifact from an interrupted save,
      ;; not a session: counting it as one reported the store as damaged.
      (unless (string-prefix-p "." (file-name-nondirectory file))
       (let ((id (file-name-base file)))
        (unless (gethash id seen)
          (puthash id t seen)
          (let ((result (che-session--load-with-reason id)))
            (if (car result)
                (push (car result) sessions)
              (push (cons id (cdr result)) unreadable)))))))
    (setq che-session--unreadable-files (nreverse unreadable))
    (when che-session--unreadable-files
      (che-log "[SESSION] %s" (che-session-unreadable-report)))
    (sort sessions
          (lambda (a b)
            (time-less-p
             (che-session-updated-at b)
             (che-session-updated-at a))))))

;; ------------------------------------------------------------------
;; Message Management
;; ------------------------------------------------------------------

(defun che-session-add-message (session message)
  "Add MESSAGE to SESSION.

SESSION is a che-session struct.
MESSAGE is a che-message struct."
  (setf (che-session-messages session)
        (append (che-session-messages session)
                (list message)))
  (setf (che-session-leaf-message-id session)
        (che-message-id message))
  (setf (che-session-updated-at session)
        (current-time))
  (when che-session-auto-save
    (che-session--append-message session message)))

(defun che-session-get-messages (session &optional limit)
  "Get messages from SESSION, optionally limited to LIMIT most recent.

Returns a list of che-message structs."
  (let ((messages (che-session-messages session)))
    (if limit
        (last messages limit)
      messages)))

(defun che-session-clear-messages (session)
  "Clear all messages from SESSION."
  (setf (che-session-messages session) nil)
  (setf (che-session-updated-at session)
        (current-time))
  (when che-session-auto-save
    (che-session-save session)))

(defun che-session-clear-messages-async (session &optional continuation)
  "Commit an empty conversation for SESSION, adopting it only after ACK.
Return the owned handle; CONTINUATION receives the confirmed Session and handle.
History, leaf and compaction summaries reset together. Identity/configuration and
Task/Run metadata remain intact; no tool result or effect is replayed."
  (require 'che-session-publication-check)
  (require 'che-session-model-preparation)
  (unless (or (null continuation) (functionp continuation))
    (error "Invalid clear publication continuation"))
  (let* ((store (che-session-storage session))
         (predecessor (che-session--owned-predecessor store))
         (source (if predecessor
                     (plist-get (che-session-store-candidate-sealed predecessor) :session)
                   session))
         (baseline (che-session--logical-view source))
         ;; Reset fields on a private record shell before deep detachment.
         ;; The old history is still in BASELINE for the live publication check;
         ;; copying it into a candidate just to discard it provides no ownership.
         (candidate (let ((empty (copy-che-session source)))
                      (setf (che-session-messages empty) nil
                            (che-session-leaf-message-id empty) nil
                            (che-session-summaries empty) nil)
                      (che-session--detached-session empty)))
         (recorded (che-session-metadata-get source che-session-storage-context-metadata-key))
         (context (list :run-id (alist-get 'runId recorded)
                        :task-id (alist-get 'taskId recorded)
                        :profile (alist-get 'profileId recorded))))
    (setf (che-session-messages candidate) nil
          (che-session-leaf-message-id candidate) nil
          (che-session-summaries candidate) nil
          (che-session-updated-at candidate) (current-time))
    (let ((seal (che-session--seal-candidate candidate 'replace-jsonl nil context t)))
      (che-session--commit-seal
       store seal
       (and continuation
            (lambda (_value handle) (funcall continuation session handle)))
       (lambda (committed _handle)
         (setf (che-session-messages session) nil
               (che-session-leaf-message-id session) nil
               (che-session-summaries session) nil
               (che-session-metadata session)
               (che-session-store--copy-detached (che-session-metadata committed))
               (che-session-updated-at session)
               (che-session-store--copy-detached (che-session-updated-at committed))))
       nil
       (lambda (owned _intent complete)
         (che-session-model-preparation-run
          owned baseline
          (lambda (completed payload expected)
            (funcall complete completed payload
                     (and completed
                          (che-session-publication-check-create session expected))))))))))

(defun che-session-find-last-message (session &optional predicate)
  "Return the last message in SESSION matching PREDICATE."
  (let ((messages (reverse (che-session-messages session)))
        found)
    (while (and messages (not found))
      (when (or (null predicate)
                (funcall predicate (car messages)))
        (setq found (car messages)))
      (setq messages (cdr messages)))
    found))

(defun che-session-find-last-message-by-role (session role)
  "Return the last message in SESSION whose role is ROLE."
  (che-session-find-last-message
   session
   (lambda (message)
     (eq (che-message-role message) role))))

(defun che-session-truncate-after-message (session message-id &optional include-message)
  "Truncate SESSION after MESSAGE-ID.
When INCLUDE-MESSAGE is non nil, also remove the matching message."
  (let* ((messages (che-session-messages session))
         (index (cl-position message-id
                             messages
                             :key #'che-message-id
                             :test #'equal)))
    (when index
      (setf (che-session-messages session)
            (cl-subseq messages 0 (if include-message index (1+ index))))
      (setf (che-session-leaf-message-id session)
            (when-let ((last-message (car (last (che-session-messages session)))))
              (che-message-id last-message)))
      (setf (che-session-updated-at session) (current-time))
      (when che-session-auto-save
        (che-session-save session))
      t)))

(defun che-session--copy-message (message)
  "Return an isolated copy of MESSAGE for a new branch."
  (let ((copy (copy-che-message message)))
    (setf (che-message-branch-ids copy)
          (copy-sequence (che-message-branch-ids message))
          (che-message-metadata copy)
          (copy-tree (che-message-metadata message))
          (che-message-tool-calls copy)
          (copy-tree (che-message-tool-calls message)))
    copy))

(defun che-session-create-branch
    (session &optional through-message-id name metadata)
  "Create and persist a sibling branch from SESSION.
The child copies history through THROUGH-MESSAGE-ID. When it is nil the
branch starts with no messages. SESSION is never truncated."
  (let* ((messages (che-session-messages session))
         (index (and through-message-id
                     (cl-position through-message-id messages
                                  :key #'che-message-id
                                  :test #'equal))))
    (when (and through-message-id (null index))
      (error "Branch point not found: %s" through-message-id))
    (let* ((id (che-session--generate-id))
           (now (current-time))
           (copied
            (mapcar #'che-session--copy-message
                    (if index (cl-subseq messages 0 (1+ index)) nil)))
           (branch
            (make-che-session
             :id id
             :name (or name
                       (format "%s / branch"
                               (che-session-display-name session)))
             :created-at now
             :updated-at now
             :model-id (che-session-model-id session)
             :model-name (che-session-model-name session)
             :messages copied
             :prompt-stack (copy-tree (che-session-prompt-stack session))
             :context-window (copy-tree (che-session-context-window session))
             :tool-config (copy-tree (che-session-tool-config session))
             :parent-session-id (che-session-id session)
             :branch-id id
             :leaf-message-id (and copied
                                   (che-message-id (car (last copied))))
             :summaries nil
             :recovery-state nil
             :approval-mode (che-session-approval-mode session)
             :metadata (che-session-metadata-merge session metadata))))
      (when index
        (let ((parent-message (nth index messages)))
          (cl-pushnew id (che-message-branch-ids parent-message)
                      :test #'equal)
          (setf (che-session-updated-at session) now)
          (che-session-save session)))
      (che-session-save branch)
      branch)))

(defun che-session-create-branch-before-message
    (session message-id &optional name metadata)
  "Create a branch of SESSION immediately before MESSAGE-ID."
  (let* ((messages (che-session-messages session))
         (index (cl-position message-id messages
                             :key #'che-message-id
                             :test #'equal)))
    (unless index
      (error "Branch message not found: %s" message-id))
    (che-session-create-branch
     session
     (when (> index 0)
       (che-message-id (nth (1- index) messages)))
     name metadata)))

(defun che-session-replace-message-content (session message-id new-content)
  "Replace SESSION message MESSAGE-ID content with NEW-CONTENT."
  (let ((message (cl-find message-id
                          (che-session-messages session)
                          :key #'che-message-id
                          :test #'equal)))
    (when message
      (setf (che-message-content message) new-content
            (che-message-content-parts message)
            (che-content-parts-with-text
             (che-message-parts message) new-content))
      (setf (che-session-updated-at session) (current-time))
      (when che-session-auto-save
        (che-session-save session))
      message)))

;; ------------------------------------------------------------------
;; Serialization
;; ------------------------------------------------------------------

(defun che-session--durable-tool-config (config)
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

(defun che-session--plist-to-alist (plist)
  "Convert the exact durable tool-config PLIST to a JSON-friendly alist."
  (when plist
    (let (items)
      (while plist
        (let ((key (pop plist))
              (value (pop plist)))
          (unless (memq key (mapcar #'cdr che-session--tool-config-key-map))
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

(defun che-session--alist-to-plist (alist)
  "Decode the exact durable tool-config ALIST without interning names."
  (let (plist)
    (dolist (entry alist)
      (let* ((raw (car entry))
             (name (and (symbolp raw) (symbol-name raw)))
             (key (cdr (assoc name che-session--tool-config-key-map)))
            (value (cdr entry)))
        (unless key
          (error "Invalid persisted Session tool-config key: %S" raw))
        (push key plist)
        (push (cond
               ((eq value :json-false) nil)
               ((vectorp value)
                (mapcar #'che-session--known-symbol (append value nil)))
               ((and (listp value)
                     (cl-every #'stringp value))
                (mapcar #'che-session--known-symbol value))
               ((and (eq key :profile) (stringp value))
                (che-session--known-symbol value))
               (t value))
              plist)))
    (nreverse plist)))

(defun che-session--known-symbol (value)
  "Return already-known symbol named by VALUE, or reject it."
  (let ((symbol (and (stringp value) (intern-soft value))))
    (unless symbol
      (error "Unknown persisted Session symbol: %S" value))
    symbol))

(defun che-message--serialize (message)
  "Convert MESSAGE struct to JSON-serializable alist."
  (unless (che-message-timestamp message)
    (error "Message timestamp is missing"))
  `((id . ,(che-message-id message))
    (role . ,(symbol-name (che-message-role message)))
    (content . ,(che-message-text message))
    (contentParts . ,(mapcar #'che-content-part-to-json
                             (che-message-parts message)))
    (timestamp . ,(format-time-string
                   "%Y-%m-%dT%H:%M:%S"
                   (che-message-timestamp message)))
    (parentId . ,(che-message-parent-id message))
    (branchIds . ,(or (che-message-branch-ids message) nil))
    (metadata . ,(che-session--message-metadata-to-json
                  (che-message-metadata message)))
    (toolCalls . ,(mapcar #'che-session--serialize-tool-call
                          (or (che-message-tool-calls message) nil)))
    (rawRequest . ,(che-message-raw-request message))
    (rawResponse . ,(che-message-raw-response message))))

(defun che-session--message-metadata-value-to-json (value)
  "Preserve JSON primitives in VALUE; stringify symbolic enumeration values."
  (if (and (symbolp value) (not (memq value '(nil t :json-false))))
      (symbol-name value)
    value))

(defun che-session--message-metadata-to-json (metadata)
  "Convert message METADATA to a JSON object."
  (cond
   ((null metadata) nil)
   ((keywordp (car-safe metadata))
    (let (entries)
      (while metadata
        (let ((key (pop metadata))
              (value (pop metadata)))
          (push (cons (substring (symbol-name key) 1)
                      (che-session--message-metadata-value-to-json value))
                entries)))
      (nreverse entries)))
   (t metadata)))

(defun che-session--message-metadata-from-json (metadata)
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

(defun che-session--alist-get (alist key)
  "Get value for KEY from ALIST."
  (cdr (assoc key alist)))

(defun che-session--serialize-tool-call (call)
  "Convert tool CALL plist to an alist."
  (let ((id (plist-get call :id))
        (name (plist-get call :name)))
    (unless (and (stringp id) (not (string-empty-p id))
                 (stringp name) (not (string-empty-p name)))
      (error "Invalid Session tool call: %S" call))
    (list (cons 'id id)
          (cons 'name name)
          (cons 'arguments (plist-get call :arguments)))))

(defun che-session--normalize-tool-call (call)
  "Decode the sole current JSON CALL shape into a plist."
  (che-session--assert-json-keys call '(id name arguments)
                                  "Session tool call")
  (let ((id (cdr (assq 'id call)))
        (name (cdr (assq 'name call))))
    (unless (and (stringp id) (not (string-empty-p id))
                 (stringp name) (not (string-empty-p name)))
      (error "Invalid persisted Session tool call: %S" call))
    (list :id id
          :name name
          :arguments (che-session--normalize-tool-arguments
                      (cdr (assq 'arguments call))))))

(defun che-session--normalize-tool-calls (calls)
  "Normalize decoded JSON CALLS list."
  (mapcar #'che-session--normalize-tool-call calls))

(defun che-session--normalize-tool-arguments (arguments)
  "Normalize tool ARGUMENTS keys to strings."
  (mapcar (lambda (entry)
            (unless (symbolp (car entry))
              (error "Invalid persisted tool argument key: %S" (car entry)))
            (cons (symbol-name (car entry))
                  (cdr entry)))
          arguments))

(defun che-session--normalize-list (value)
  "Convert VALUE vectors to lists."
  (cond
   ((vectorp value) (append value nil))
   ((listp value) value)
   ((null value) nil)
   (t (error "Invalid persisted Session list: %S" value))))

(defun che-session--approval-mode-wire (session)
  "Return SESSION's approval mode for the wire format."
  (let* ((mode (che-session-approval-mode session))
         (normalized (che-approval-normalize-mode mode)))
    (cond
     ((eq mode 'inherit) "inherit")
     (normalized (symbol-name normalized))
     (t (error "Invalid Session approval mode: %S" mode)))))

(defun che-session--approval-mode-from-wire (mode)
  "Decode exact persisted approval MODE without fallback."
  (cond
   ((equal mode "inherit") 'inherit)
   ((che-approval-normalize-mode mode))
   (t (error "Invalid persisted Session approval mode: %S" mode))))

(defun che-session--deserialize (data)
  "Convert JSON-parsed DATA to che-session struct."
  (che-session--assert-json-keys
   data '(id name createdAt updatedAt modelId modelName messages approvalMode
         toolConfig parentSessionId branchId leafMessageId summaries metadata)
   "Session projection")
  (let ((branch-id (che-session--alist-get data 'branchId))
        (leaf-id (che-session--alist-get data 'leafMessageId)))
    (unless (and (stringp branch-id) (not (string-empty-p branch-id)))
      (error "Invalid persisted Session branch id: %S" branch-id))
    (unless (or (null leaf-id)
                (eq leaf-id :json-null)
                (and (stringp leaf-id) (not (string-empty-p leaf-id))))
      (error "Invalid persisted Session leaf message id: %S" leaf-id))
    (let ((session
           (make-che-session
            :id (che-session--alist-get data 'id)
            :name (che-session--alist-get data 'name)
            :created-at (che-session--parse-timestamp
                         (che-session--alist-get data 'createdAt))
            :updated-at (che-session--parse-timestamp
                         (che-session--alist-get data 'updatedAt))
            :model-id (che-session--known-symbol
                       (che-session--alist-get data 'modelId))
            ;; JSON null reads back as :json-null under some readers and
            ;; nil under others.  Both mean "no model pinned".
            :model-name (let ((name (che-session--alist-get data 'modelName)))
                          (and (stringp name)
                               (not (string-empty-p name))
                               name))
            :messages (mapcar #'che-message--deserialize
                              (che-session--alist-get data 'messages))
            :tool-config (che-session--alist-to-plist
                          (che-session--alist-get data 'toolConfig))
            :parent-session-id (che-session--alist-get data 'parentSessionId)
            :branch-id branch-id
            :leaf-message-id (unless (eq leaf-id :json-null) leaf-id)
            :summaries (che-session--normalize-list
                        (che-session--alist-get data 'summaries))
            :approval-mode (che-session--approval-mode-from-wire
                            (che-session--alist-get data 'approvalMode))
            :metadata (che-session--alist-get data 'metadata))))
      (setf (che-session-recovery-state session)
            (che-session-detect-interrupted-run session))
      session)))

(defun che-session-set-tool-config (session config)
  "Set SESSION tool CONFIG and persist the session state."
  (setf (che-session-tool-config session) config)
  (setf (che-session-updated-at session) (current-time))
  (when che-session-auto-save
    (che-session-save-state session))
  config)

(defun che-session-set-tool-config-async (session config &optional continuation)
  "Commit CONFIG from owned Session state; return the actual storage handle.
CONTINUATION receives the confirmed Session and handle after publication."
  (unless (and (proper-list-p config) (zerop (% (length config) 2)))
    (error "Invalid Session tool configuration"))
  (unless (or (null continuation) (functionp continuation))
    (error "Invalid tool configuration continuation"))
  (che-session--update-state-async
   session nil nil
   (and continuation
        (lambda (_value handle) (funcall continuation session handle)))
   nil (list (che-session-store--copy-detached config))))

(defun che-session-tool-enabled-p (session tool-id)
  "Return non-nil when TOOL-ID is allowed by SESSION tool config."
  (let* ((config (and session (che-session-tool-config session)))
         (enabled (plist-get config :enabled-tools))
         (disabled (plist-get config :disabled-tools)))
    (and (or (not (plist-member config :enabled-tools))
             (memq tool-id enabled))
         (not (memq tool-id disabled)))))

(defun che-session-set-tree-info (session &rest plist)
  "Set SESSION tree metadata from PLIST.
Recognized keys are `:parent-session-id', `:branch-id', and
`:leaf-message-id'."
  (when (plist-member plist :parent-session-id)
    (setf (che-session-parent-session-id session)
          (plist-get plist :parent-session-id)))
  (when (plist-member plist :branch-id)
    (setf (che-session-branch-id session)
          (plist-get plist :branch-id)))
  (when (plist-member plist :leaf-message-id)
    (setf (che-session-leaf-message-id session)
          (plist-get plist :leaf-message-id)))
  (setf (che-session-updated-at session) (current-time))
  (when che-session-auto-save
    (che-session-save-state session))
  session)

(defun che-session--commit-summary-mutation (session prepare continuation)
  "Prepare a summary change against the owned head and publish it after ACK."
  (require 'che-session-publication-check)
  (require 'che-session-model-preparation)
  (unless (or (null continuation) (functionp continuation))
    (error "Invalid summary publication continuation"))
  (let* ((store (che-session-storage session))
         (predecessor (che-session--owned-predecessor store))
         (source (if predecessor
                     (plist-get (che-session-store-candidate-sealed predecessor) :session)
                   session))
         (context (che-session--owned-storage-context session predecessor))
         (baseline (che-session--logical-view source))
         (candidate (che-session--detached-session source))
         (entry (funcall prepare candidate)))
    (unless (equal (json-encode (che-session-summaries source))
                   (json-encode (che-session-summaries candidate)))
      (setf (che-session-updated-at candidate) (current-time))
      (let* ((kind (if (che-session-store-established-p store) 'append-jsonl 'replace-jsonl))
             (seal (che-session--seal-candidate
                    candidate kind (list (che-session--storage-state-entry candidate context)) context t))
             (record (che-session-store--copy-detached entry)))
        (che-session--commit-seal
         store seal
         (when continuation
           (lambda (&rest _args)
             (funcall continuation (che-session-store--copy-detached record))))
         (lambda (committed _handle)
           (setf (che-session-summaries session)
                 (che-session-store--copy-detached (che-session-summaries committed))
                 (che-session-updated-at session)
                 (che-session-store--copy-detached (che-session-updated-at committed))))
         nil
         (lambda (owned _intent complete)
           (che-session-model-preparation-run
            owned baseline
            (lambda (completed payload expected)
              (funcall complete completed payload
                       (and completed
                            (che-session-publication-check-create session expected)))))))))))

(defun che-session-add-summary (session summary &optional metadata continuation)
  "Commit SUMMARY and METADATA, returning its owned storage handle.
CONTINUATION receives the detached summary entry only after ACK publication."
  (che-session--commit-summary-mutation
   session
   (lambda (candidate)
     (let ((entry `((id . ,(che-session-new-message-id "summary"))
                    (createdAt . ,(format-time-string "%Y-%m-%dT%H:%M:%S" (current-time)))
                    (leafMessageId . ,(che-session-leaf-message-id candidate))
                    (summary . ,(che-session-store--copy-detached summary))
                    (metadata . ,(che-session-store--copy-detached metadata)))))
       (setf (che-session-summaries candidate)
             (append (che-session-summaries candidate) (list entry)))
       entry))
   continuation))

(defun che-session-update-summary-metadata (session summary-id updates &optional continuation)
  "Commit UPDATES for exact SUMMARY-ID, or return nil when unchanged."
  (che-session--commit-summary-mutation
   session
   (lambda (candidate)
     (let ((entry (seq-find (lambda (summary)
                             (equal summary-id (alist-get 'id summary)))
                           (che-session-summaries candidate))))
       (unless entry (error "Summary identity is not registered"))
       (dolist (update updates)
         (let* ((metadata (alist-get 'metadata entry))
                (cell (assoc (car update) metadata))
                (value (che-session-store--copy-detached (cdr update))))
           (if cell (setcdr cell value)
             (setf (alist-get 'metadata entry) (append metadata (list (cons (car update) value)))))))
       entry))
   continuation))

(defun che-session--tool-call-ids (message)
  "Return tool call ids declared by assistant MESSAGE."
  (delq nil
        (mapcar (lambda (call)
                  (plist-get call :id))
                (or (che-message-tool-calls message) nil))))

(defun che-session--tool-result-id (message)
  "Return tool call id satisfied by tool MESSAGE."
  (plist-get (che-message-metadata message) :tool-call-id))

(defun che-session-detect-interrupted-run (session)
  "Return recovery metadata when SESSION ends with unfinished tool calls."
  (let ((pending nil)
        last-assistant-id)
    (dolist (message (che-session-messages session))
      (pcase (che-message-role message)
        (:assistant
         (let ((ids (che-session--tool-call-ids message)))
           (when ids
             (setq pending ids
                   last-assistant-id (che-message-id message)))))
        (:tool
         (when-let ((id (che-session--tool-result-id message)))
           (setq pending (cl-remove id pending :test #'equal))))))
    (when pending
      (list :type 'interrupted-tool-run
            :assistant-message-id last-assistant-id
            :missing-tool-call-ids pending))))

(defconst che-session-interrupted-tool-result-text
  "Tool call interrupted before completion; no successful result was recorded."
  "Recovery result used for an unfinished tool call.")

(defun che-session-recover-interrupted-run (session action)
  "Resolve SESSION interrupted-run state according to ACTION.
`mark-failed' appends explicit failed tool results. `discard' removes the
unfinished assistant turn. `keep' leaves the session unchanged."
  (let ((recovery (or (che-session-recovery-state session)
                      (che-session-detect-interrupted-run session))))
    (unless recovery
      (error "Session has no interrupted tool run"))
    (pcase action
      ('keep recovery)
      ('mark-failed
       (dolist (tool-call-id (plist-get recovery :missing-tool-call-ids))
         (che-session-add-message
          session
          (make-che-message
           :id (che-session-new-message-id "recovery-tool")
           :role :tool
           :content che-session-interrupted-tool-result-text
           :timestamp (current-time)
           :parent-id (plist-get recovery :assistant-message-id)
           :metadata (list :tool-call-id tool-call-id
                           :recovery t
                           :status 'failed))))
       (setf (che-session-recovery-state session) nil)
       (when che-session-auto-save
         (che-session-save session))
       nil)
      ('discard
       (che-session-truncate-after-message
        session (plist-get recovery :assistant-message-id) t)
       (setf (che-session-recovery-state session) nil)
       nil)
      (_
       (error "Unknown recovery action: %s" action)))))

(defun che-session-tool-pair-safe-cut-index (session max-index)
  "Return the largest safe compaction cut index not above MAX-INDEX.
The returned index never cuts between an assistant tool call and its
matching `:tool' result."
  (let ((messages (che-session-messages session))
        (index -1)
        (pending nil)
        safe-index)
    (dolist (message messages)
      (when (<= (cl-incf index) max-index)
        (pcase (che-message-role message)
          (:assistant
           (setq pending
                 (append pending (che-session--tool-call-ids message))))
          (:tool
           (when-let ((id (che-session--tool-result-id message)))
             (setq pending (cl-remove id pending :test #'equal)))))
        (unless pending
          (setq safe-index index))))
    safe-index))

(defun che-session--parse-timestamp (text)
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

(defun che-message--deserialize (data)
  "Convert JSON-parsed DATA to che-message struct."
  (let* ((content (che-session--alist-get data 'content))
         (parts-data (che-session--alist-get data 'contentParts))
         (parts (and parts-data
                     (che-content-parts-normalize nil parts-data))))
    (make-che-message
     :id (che-session--alist-get data 'id)
     :role (or (cdr (assoc (che-session--alist-get data 'role)
                           che-session--message-role-map))
               (error "Invalid persisted Session role: %S"
                      (che-session--alist-get data 'role)))
     :content (if (stringp content)
                  content
                (che-content-parts-text parts))
     :content-parts parts
     :timestamp (che-session--parse-timestamp
                 (che-session--alist-get data 'timestamp))
     :parent-id (che-session--alist-get data 'parentId)
     :branch-ids (che-session--normalize-list
                  (che-session--alist-get data 'branchIds))
     :metadata (che-session--message-metadata-from-json
                (che-session--alist-get data 'metadata))
     :tool-calls (che-session--normalize-tool-calls
                  (che-session--alist-get data 'toolCalls))
     :raw-request (che-session--alist-get data 'rawRequest)
     :raw-response (che-session--alist-get data 'rawResponse))))

(defun che-message-parts (message)
  "Return MESSAGE content as validated typed parts."
  (che-content-parts-normalize
   (che-message-content message)
   (che-message-content-parts message)))

(defun che-message-text (message)
  "Return MESSAGE's stable ordinary text projection."
  (let ((content (che-message-content message)))
    (if (stringp content)
        content
      (che-content-parts-text (che-message-parts message)))))

;; ------------------------------------------------------------------
;; Utility Functions
;; ------------------------------------------------------------------

(defun che-session-get (session-id)
  "Get session by SESSION-ID, loading from disk if necessary.

Returns the che-session struct, or nil if not found."
  (che-session-load session-id))

(defun che-session-exists-p (session-id)
  "Check if session with SESSION-ID exists on disk."
  (file-exists-p (che-session--file-name session-id)))

(defun che-session-set-approval-mode (session mode)
  "Set SESSION's approval MODE.
MODE is `manual', `guarded', `dangerous' or `inherit'."
  (let ((normalized
         (if (eq mode 'inherit)
             'inherit
           (or (che-approval-normalize-mode mode)
               (user-error "Unknown Session approval mode: %S" mode)))))
    (setf (che-session-approval-mode session) normalized)
    (setf (che-session-updated-at session) (current-time))
    (when che-session-auto-save
      (che-session-save-state session))
    normalized))

(defun che-session-set-authorizations (session records)
  "Set SESSION's session-scoped exact authorization RECORDS.

These are deliberately not saved.  \"Allow for this session\" is a
judgement about the session in front of the person who made it; carrying
it into a reloaded session would outlive what they agreed to."
  (setf (che-session-authorizations session) records))

(provide 'che-session)
;;; che-session.el ends here
