;;; chat-memory.el --- Attributable long term memory -*- lexical-binding: t; -*-

;; Copyright (C) 2026 chat.el contributors
;; License: 1PL (One Public License) - https://license.pub/1pl/

;; Author: chat.el contributors
;; Keywords: chat, memory

;; This file is not part of GNU Emacs.

;;; Commentary:

;; Long term memory has two explicit sources.  `memory.md' is the
;; user-curated global note.  Structured items add provenance, scope,
;; importance, retention class and sensitivity without rewriting that note.
;;
;; Forgetting is derived, never stored.  An item keeps an importance, a
;; decay class, a last recall time and a recall count; strength and tier are
;; pure functions of those fields and one injected time.  Nothing ages out of
;; the document: an item that stops being recalled is demoted, so it stops
;; entering the prompt while remaining reachable.  No timer, hook or
;; maintenance pass changes this file, and the ranking path never reads the
;; wall clock.
;;
;; Capacity refusals are explicit.  A write that would exceed a limit is
;; rejected instead of evicting another item, because silent eviction would be
;; a second forgetting mechanism with no record of what it decided.

;;; Code:

(require 'cl-lib)
(require 'json)
(require 'seq)
(require 'subr-x)

(defconst chat-memory--document-fields
  '(automaticEnabled items)
  "Exact fields in the durable structured memory document.")

(defconst chat-memory--item-fields
  '(id content sourceKind sourceId scope scopeId importance confidence decay
       createdAt updatedAt recalledAt recallCount expiresAt sensitivity status
       metadata)
  "Exact fields in one durable structured memory item.")

(defconst chat-memory--source-kinds '(user inferred note knowledge)
  "Closed set of memory source kinds.")

(defconst chat-memory--scopes '(global project session)
  "Closed set of memory scopes.")

(defconst chat-memory--decay-classes '(durable normal ephemeral)
  "Closed set of memory decay classes.")

(defconst chat-memory--sensitivities '(normal sensitive)
  "Closed set of memory sensitivity classes.")

(defconst chat-memory--statuses '(active archived rejected)
  "Closed set of memory lifecycle states.")

(defcustom chat-memory-file (expand-file-name "memory.md" "~/.chat/")
  "User-curated global memory injected into system prompts."
  :type 'file
  :group 'chat)

(defcustom chat-memory-directory (expand-file-name "memory/" "~/.chat/")
  "Directory holding the one structured memory document."
  :type 'directory
  :group 'chat)

(defcustom chat-memory-max-chars 8000
  "Maximum total characters of memory injected into a prompt."
  :type 'integer
  :group 'chat)

(defcustom chat-memory-max-item-chars 800
  "Maximum characters in one structured memory item.

The item limit is deliberately small: memory holds the claim that would have
to be worked out again, and anything longer belongs in a note."
  :type 'integer
  :group 'chat)

(defcustom chat-memory-max-items 1000
  "Maximum structured memory items retained in one document."
  :type 'integer
  :group 'chat)

(defcustom chat-memory-max-metadata-bytes 4096
  "Maximum encoded bytes in one memory item's metadata."
  :type 'integer
  :group 'chat)

(defcustom chat-memory-max-document-bytes 4194304
  "Maximum encoded bytes of the whole structured memory document."
  :type 'integer
  :group 'chat)

(defcustom chat-memory-decay-half-lives
  '((durable . 1440) (normal . 336) (ephemeral . 48))
  "Half-life in hours for each memory decay class."
  :type '(alist :key-type symbol :value-type number)
  :group 'chat)

(defcustom chat-memory-decay-floor 0.2
  "Lowest recency factor time alone can produce.

A floor above zero is what makes forgetting a demotion: an item can become
unlikely to be recalled, but never reaches zero strength by ageing."
  :type 'number
  :group 'chat)

(defcustom chat-memory-reinforcement-gain 0.5
  "Strength gain per natural log of one plus the recall count."
  :type 'number
  :group 'chat)

(defcustom chat-memory-reinforcement-cap 1.0
  "Largest reinforcement multiplier a recall history can add."
  :type 'number
  :group 'chat)

(defcustom chat-memory-recall-threshold 0.15
  "Strength below which an item is dormant rather than recallable."
  :type 'number
  :group 'chat)

(defcustom chat-memory-resident-max-items 12
  "How many recallable items may enter the resident prompt block."
  :type 'integer
  :group 'chat)

(defcustom chat-memory-resident-max-chars 2400
  "Maximum characters the resident item block may occupy."
  :type 'integer
  :group 'chat)

(defcustom chat-memory-automatic-enabled nil
  "Default automatic-memory state when no durable preference exists."
  :type 'boolean
  :group 'chat)

(defcustom chat-memory-default-retention-days 30
  "Days an automatically captured memory candidate remains expiring."
  :type 'integer
  :group 'chat)

(defcustom chat-memory-secret-patterns
  '("-----BEGIN [A-Z ]*PRIVATE KEY-----"
    "\\(?:api[_-]?key\\|password\\|secret\\|token\\)[[:space:]]*[:=][[:space:]]*[^[:space:]]\\{12,\\}"
    "\\_<AKIA[[:alnum:]]\\{16\\}\\_>")
  "Patterns that a runtime memory or note write refuses to persist.

One pattern set covers every layer that persists runtime text.  These are a
last-resort boundary, not a complete secret scanner."
  :type '(repeat regexp)
  :group 'chat)

(cl-defstruct (chat-memory-item
               (:constructor chat-memory-item-create-record))
  "One attributable, scoped memory item.

Derived quantities are not slots.  Strength, tier and residency are computed
from these fields and an injected time by `chat-memory-strength',
`chat-memory-tier' and `chat-memory-resident-items'."
  id content source-kind source-id scope scope-id importance confidence decay
  created-at updated-at recalled-at recall-count expires-at sensitivity status
  metadata)

(defun chat-memory--items-file ()
  "Return the structured memory document path."
  (expand-file-name "items.json" chat-memory-directory))

(defun chat-memory--timestamp-ms ()
  "Return the current Unix time in milliseconds."
  (round (* 1000 (float-time))))

(defun chat-memory--new-id ()
  "Return a new memory item identifier."
  (format "memory-%s-%06x"
          (format-time-string "%Y%m%dT%H%M%S%N" nil t)
          (random #x1000000)))

(defun chat-memory--assert-json-fields (data expected label)
  "Require DATA to contain exactly EXPECTED fields for LABEL."
  (unless (and (listp data) data (seq-every-p #'consp data))
    (error "Invalid %s: expected an object" label))
  (let ((actual (mapcar #'car data)))
    (unless (and (= (length actual) (length expected))
                 (= (length actual)
                    (length (delete-dups (copy-sequence actual))))
                 (null (cl-set-exclusive-or actual expected :test #'eq)))
      (error "Invalid %s fields: %S (required: %S)" label actual expected)))
  data)

(defun chat-memory--closed-symbol (value allowed field)
  "Return VALUE as a member of ALLOWED, or reject FIELD."
  (let* ((name (cond ((symbolp value) (symbol-name value))
                     ((stringp value) value)
                     (t nil)))
         (result (and name
                      (seq-find (lambda (candidate)
                                  (equal name (symbol-name candidate)))
                                allowed))))
    (or result (error "Unsupported memory %s: %S" field value))))

(defun chat-memory-secret-like-p (content)
  "Return non-nil when CONTENT matches a configured secret pattern.

Every layer that persists runtime text uses this one predicate, so there is
exactly one definition of what a runtime write refuses to store."
  (and (stringp content)
       (seq-some (lambda (pattern) (string-match-p pattern content))
                 chat-memory-secret-patterns)))

(defun chat-memory--secret-like-p (content)
  "Return non-nil when CONTENT matches a configured secret pattern."
  (chat-memory-secret-like-p content))

(defun chat-memory--clamp01 (value)
  "Return VALUE limited to the closed interval zero to one."
  (min 1.0 (max 0.0 value)))

(defun chat-memory--half-life-hours (decay)
  "Return the decay half-life in hours for DECAY."
  (let ((entry (assq decay chat-memory-decay-half-lives)))
    (unless (and entry (numberp (cdr entry)) (> (cdr entry) 0))
      (error "Unsupported memory decay: %s" decay))
    (float (cdr entry))))

(defun chat-memory--canonical-project (directory)
  "Return a canonical project identity for DIRECTORY."
  (when (and (stringp directory) (not (string-empty-p directory)))
    (file-name-as-directory
     (if (file-exists-p directory)
         (file-truename directory)
       (expand-file-name directory)))))

(defun chat-memory--session-id (session)
  "Return SESSION's identifier, accepting an identifier string too."
  (cond ((stringp session) session)
        ((and session (fboundp 'chat-session-id))
         (chat-session-id session))))

(defun chat-memory--session-project (session)
  "Return SESSION's canonical project identity, or nil."
  (when (and session (not (stringp session))
             (fboundp 'chat-session-working-directory))
    (chat-memory--canonical-project
     (chat-session-working-directory session))))

(defun chat-memory--normalize-scope-id (scope scope-id)
  "Return normalized SCOPE-ID for SCOPE."
  (pcase scope
    ('global nil)
    ('project (chat-memory--canonical-project scope-id))
    ('session (and scope-id (format "%s" scope-id)))
    (_ scope-id)))

(defun chat-memory--normalize-content (content)
  "Return CONTENT with surrounding space and internal runs collapsed.

This is the comparison form used for duplicate refusal.  It is not a rewrite:
the stored content keeps the writer's own spacing."
  (when (stringp content)
    (string-trim (replace-regexp-in-string "[[:space:]]+" " " content))))

(defun chat-memory--validate-item (item)
  "Validate ITEM against the memory contract and return it."
  (unless (chat-memory-item-p item)
    (error "Not a memory item"))
  (let ((id (chat-memory-item-id item))
        (content (and (stringp (chat-memory-item-content item))
                      (chat-memory--normalize-content
                       (chat-memory-item-content item))))
        (source-id (chat-memory-item-source-id item))
        (source-kind (chat-memory-item-source-kind item))
        (scope (chat-memory-item-scope item))
        (importance (chat-memory-item-importance item))
        (confidence (chat-memory-item-confidence item))
        (decay (chat-memory-item-decay item))
        (recalled-at (chat-memory-item-recalled-at item))
        (recall-count (chat-memory-item-recall-count item))
        (sensitivity (chat-memory-item-sensitivity item))
        (status (chat-memory-item-status item)))
    (unless (and (stringp id) (not (string-empty-p id))
                 (<= (length id) 256))
      (error "Memory item id is missing or too long"))
    (unless (and content (not (string-empty-p content)))
      (error "Memory item content is empty"))
    (when (> (length content) chat-memory-max-item-chars)
      (error "Memory item exceeds %d characters" chat-memory-max-item-chars))
    (when (chat-memory-secret-like-p content)
      (error "Memory item looks like a secret and was not persisted"))
    (unless (memq source-kind chat-memory--source-kinds)
      (error "Unsupported memory source kind: %s" source-kind))
    (unless (and (stringp source-id) (not (string-empty-p source-id))
                 (<= (length source-id) 512))
      (error "Memory source id is missing or too long"))
    (unless (memq scope chat-memory--scopes)
      (error "Unsupported memory scope: %s" scope))
    (when (and (memq scope '(project session))
               (not (and (stringp (chat-memory-item-scope-id item))
                         (not (string-empty-p
                               (chat-memory-item-scope-id item))))))
      (error "%s memory requires a scope id" scope))
    (unless (and (numberp importance) (<= 0 importance) (<= importance 1))
      (error "Memory importance must be between zero and one"))
    (unless (and (numberp confidence) (<= 0 confidence) (<= confidence 1))
      (error "Memory confidence must be between zero and one"))
    (unless (memq decay chat-memory--decay-classes)
      (error "Unsupported memory decay: %s" decay))
    (unless (and (integerp (chat-memory-item-created-at item))
                 (>= (chat-memory-item-created-at item) 0)
                 (integerp (chat-memory-item-updated-at item))
                 (>= (chat-memory-item-updated-at item)
                     (chat-memory-item-created-at item)))
      (error "Memory timestamps are invalid"))
    (unless (or (null recalled-at)
                (and (integerp recalled-at) (>= recalled-at 0)))
      (error "Memory recall timestamp is invalid"))
    (unless (and (integerp recall-count) (>= recall-count 0))
      (error "Memory recall count is invalid"))
    (unless (or (null (chat-memory-item-expires-at item))
                (and (integerp (chat-memory-item-expires-at item))
                     (>= (chat-memory-item-expires-at item) 0)))
      (error "Memory expiry timestamp is invalid"))
    (unless (memq sensitivity chat-memory--sensitivities)
      (error "Unsupported memory sensitivity: %s" sensitivity))
    (unless (memq status chat-memory--statuses)
      (error "Unsupported memory status: %s" status))
    (when (> (string-bytes (json-encode (chat-memory-item-metadata item)))
             chat-memory-max-metadata-bytes)
      (error "Memory metadata exceeds %d bytes"
             chat-memory-max-metadata-bytes))
    (setf (chat-memory-item-content item)
          (string-trim (chat-memory-item-content item))
          (chat-memory-item-scope-id item)
          (chat-memory--normalize-scope-id
           scope (chat-memory-item-scope-id item)))
    item))

(defun chat-memory--item-to-json (item)
  "Return JSON-friendly data for ITEM."
  `((id . ,(chat-memory-item-id item))
    (content . ,(chat-memory-item-content item))
    (sourceKind . ,(symbol-name (chat-memory-item-source-kind item)))
    (sourceId . ,(chat-memory-item-source-id item))
    (scope . ,(symbol-name (chat-memory-item-scope item)))
    (scopeId . ,(chat-memory-item-scope-id item))
    (importance . ,(chat-memory-item-importance item))
    (confidence . ,(chat-memory-item-confidence item))
    (decay . ,(symbol-name (chat-memory-item-decay item)))
    (createdAt . ,(chat-memory-item-created-at item))
    (updatedAt . ,(chat-memory-item-updated-at item))
    (recalledAt . ,(chat-memory-item-recalled-at item))
    (recallCount . ,(chat-memory-item-recall-count item))
    (expiresAt . ,(chat-memory-item-expires-at item))
    (sensitivity . ,(symbol-name (chat-memory-item-sensitivity item)))
    (status . ,(symbol-name (chat-memory-item-status item)))
    (metadata . ,(chat-memory-item-metadata item))))

(defun chat-memory--item-from-json (data)
  "Return a validated memory item decoded from DATA."
  (chat-memory--assert-json-fields data chat-memory--item-fields "memory item")
  (chat-memory--validate-item
   (chat-memory-item-create-record
    :id (alist-get 'id data)
    :content (alist-get 'content data)
    :source-kind (chat-memory--closed-symbol
                  (alist-get 'sourceKind data)
                  chat-memory--source-kinds "source kind")
    :source-id (alist-get 'sourceId data)
    :scope (chat-memory--closed-symbol
            (alist-get 'scope data) chat-memory--scopes "scope")
    :scope-id (alist-get 'scopeId data)
    :importance (alist-get 'importance data)
    :confidence (alist-get 'confidence data)
    :decay (chat-memory--closed-symbol
            (alist-get 'decay data) chat-memory--decay-classes "decay")
    :created-at (alist-get 'createdAt data)
    :updated-at (alist-get 'updatedAt data)
    :recalled-at (alist-get 'recalledAt data)
    :recall-count (alist-get 'recallCount data)
    :expires-at (alist-get 'expiresAt data)
    :sensitivity (chat-memory--closed-symbol
                  (alist-get 'sensitivity data)
                  chat-memory--sensitivities "sensitivity")
    :status (chat-memory--closed-symbol
             (alist-get 'status data) chat-memory--statuses "status")
    :metadata (alist-get 'metadata data))))

(defun chat-memory--empty-state ()
  "Return a new in-memory state plist."
  (list :automatic chat-memory-automatic-enabled :items nil))

(defun chat-memory--load-state ()
  "Read and validate the structured memory document.

Validation is all or nothing: a document with a missing, repeated, unknown or
obsolete field is refused as a whole rather than partly loaded."
  (let ((file (chat-memory--items-file)))
    (if (not (file-exists-p file))
        (chat-memory--empty-state)
      (let* ((json-object-type 'alist)
             (json-array-type 'list)
             (json-key-type 'symbol)
             (data (json-read-file file))
             (raw-items (alist-get 'items data)))
        (chat-memory--assert-json-fields
         data chat-memory--document-fields "memory document")
        (unless (memq (alist-get 'automaticEnabled data) '(t :json-false))
          (error "Invalid automatic memory state"))
        (unless (listp raw-items)
          (error "Invalid memory item collection"))
        (when (> (length raw-items) chat-memory-max-items)
          (error "Memory document exceeds %d items" chat-memory-max-items))
        (list :automatic (eq t (alist-get 'automaticEnabled data))
              :items (mapcar #'chat-memory--item-from-json raw-items))))))

(defun chat-memory--document-bytes (state)
  "Return the encoded byte size of structured memory STATE."
  (string-bytes
   (json-encode
    `((automaticEnabled . ,(if (plist-get state :automatic) t :json-false))
      (items . ,(mapcar #'chat-memory--item-to-json
                        (plist-get state :items)))))))

(defun chat-memory--save-state (state)
  "Atomically persist structured memory STATE and return STATE.

Exceeding any capacity refuses the write.  Nothing else is evicted to make
room, because an eviction nobody reviewed would be forgetting without a
record."
  (let ((items (plist-get state :items)))
    (when (> (length items) chat-memory-max-items)
      (error "Memory document exceeds %d items" chat-memory-max-items))
    (mapc #'chat-memory--validate-item items)
    (let ((bytes (chat-memory--document-bytes state)))
      (when (> bytes chat-memory-max-document-bytes)
        (error "Memory document exceeds %d bytes" chat-memory-max-document-bytes)))
    (make-directory chat-memory-directory t)
    (let* ((target (chat-memory--items-file))
           (temp (make-temp-file
                  (expand-file-name ".memory-" chat-memory-directory))))
      (unwind-protect
          (progn
            (with-temp-file temp
              (let ((coding-system-for-write 'utf-8))
                (insert
                 (json-encode
                  `((automaticEnabled
                     . ,(if (plist-get state :automatic) t :json-false))
                    (items . ,(mapcar #'chat-memory--item-to-json items)))))))
            (rename-file temp target t))
        (when (file-exists-p temp)
          (delete-file temp)))))
  state)

;; ------------------------------------------------------------------
;; Derived state
;; ------------------------------------------------------------------

(defun chat-memory-last-activity (item)
  "Return the later of ITEM's update time and its last recall time."
  (max (or (chat-memory-item-updated-at item) 0)
       (or (chat-memory-item-recalled-at item) 0)))

(defun chat-memory-recency (item &optional now)
  "Return ITEM's recency factor at NOW.

The factor halves every half-life of the item's decay class and never falls
below `chat-memory-decay-floor'."
  (let* ((stamp (or now (chat-memory--timestamp-ms)))
         (hours (/ (- stamp (chat-memory-last-activity item)) 3600000.0))
         (half-life (chat-memory--half-life-hours
                     (chat-memory-item-decay item))))
    (max (expt 2.0 (- (/ hours half-life))) chat-memory-decay-floor)))

(defun chat-memory-boost (item)
  "Return ITEM's bounded reinforcement multiplier."
  (+ 1.0 (min chat-memory-reinforcement-cap
              (* (log (1+ (or (chat-memory-item-recall-count item) 0)))
                 chat-memory-reinforcement-gain))))

(defun chat-memory-strength (item &optional now)
  "Return ITEM's derived strength at NOW, between zero and one.

Strength is never persisted: it is this function applied to stored facts."
  (chat-memory--clamp01
   (* (chat-memory-item-importance item)
      (chat-memory-recency item now)
      (chat-memory-boost item))))

(defun chat-memory-tier (item &optional now)
  "Return ITEM's per-item tier at NOW: `dormant' or `recall'.

Residency is positional, not per-item: `chat-memory-resident-items' marks the
strongest recallable items of one selection."
  (let ((stamp (or now (chat-memory--timestamp-ms))))
    (cond
     ((not (eq (chat-memory-item-status item) 'active)) 'dormant)
     ((and (numberp (chat-memory-item-expires-at item))
           (<= (chat-memory-item-expires-at item) stamp)) 'dormant)
     ((< (chat-memory-strength item stamp) chat-memory-recall-threshold)
      'dormant)
     (t 'recall))))

(defun chat-memory--scope-specificity (item)
  "Return ITEM's scope specificity rank."
  (pcase (chat-memory-item-scope item)
    ('session 3) ('project 2) (_ 1)))

(defun chat-memory--scope-matches-p (item session)
  "Return non-nil when ITEM applies to SESSION."
  (pcase (chat-memory-item-scope item)
    ('global t)
    ('project
     (equal (chat-memory-item-scope-id item)
            (chat-memory--session-project session)))
    ('session
     (equal (chat-memory-item-scope-id item)
            (chat-memory--session-id session)))
    (_ nil)))

(defun chat-memory-rank-items (items session &optional now)
  "Return the recallable ITEMS for SESSION at NOW in contract order.

The order is scope specificity, then strength, then update time, then id, so
the same stored facts and the same NOW always produce the same sequence."
  (let ((stamp (or now (chat-memory--timestamp-ms))))
    (sort
     (seq-filter
      (lambda (item)
        (and (eq (chat-memory-tier item stamp) 'recall)
             (eq (chat-memory-item-sensitivity item) 'normal)
             (chat-memory--scope-matches-p item session)))
      (copy-sequence items))
     (lambda (left right)
       (let ((ls (chat-memory--scope-specificity left))
             (rs (chat-memory--scope-specificity right)))
         (cond ((/= ls rs) (> ls rs))
               ((/= (chat-memory-strength left stamp)
                    (chat-memory-strength right stamp))
                (> (chat-memory-strength left stamp)
                   (chat-memory-strength right stamp)))
               ((/= (or (chat-memory-item-updated-at left) 0)
                    (or (chat-memory-item-updated-at right) 0))
                (> (or (chat-memory-item-updated-at left) 0)
                   (or (chat-memory-item-updated-at right) 0)))
               (t (string< (chat-memory-item-id left)
                           (chat-memory-item-id right)))))))))

(defun chat-memory-resident-items (&optional session now)
  "Return the items that belong in the resident prompt block.

Residency is the strongest recallable items of one selection, capped by
`chat-memory-resident-max-items'.  The character cap is applied by
`chat-memory-snippet', which is the only caller that knows the block."
  (let ((ranked (chat-memory-rank-items (chat-memory-list t) session now)))
    (if (and (integerp chat-memory-resident-max-items)
             (> chat-memory-resident-max-items 0))
        (seq-take ranked chat-memory-resident-max-items)
      ranked)))

;; ------------------------------------------------------------------
;; Reading and writing
;; ------------------------------------------------------------------

(defun chat-memory-list (&optional include-inactive)
  "Return structured memory items in deterministic order.

When INCLUDE-INACTIVE is nil, return active items only."
  (let ((items (copy-sequence (plist-get (chat-memory--load-state) :items))))
    (unless include-inactive
      (setq items (seq-filter (lambda (item)
                                (eq (chat-memory-item-status item) 'active))
                              items)))
    (sort items
          (lambda (left right)
            (let ((lu (or (chat-memory-item-updated-at left) 0))
                  (ru (or (chat-memory-item-updated-at right) 0)))
              (if (= lu ru)
                  (string< (chat-memory-item-id left)
                           (chat-memory-item-id right))
                (> lu ru)))))))

(defun chat-memory-get (id)
  "Return the structured memory item named ID, or nil."
  (seq-find (lambda (item) (equal id (chat-memory-item-id item)))
            (chat-memory-list t)))

(defun chat-memory--duplicate-p (state content scope scope-id ignore-id)
  "Return non-nil when STATE already holds CONTENT for the same scope.

IGNORE-ID names the item being updated, which cannot duplicate itself."
  (let ((normalized (chat-memory--normalize-content content)))
    (seq-find (lambda (item)
                (and (not (equal ignore-id (chat-memory-item-id item)))
                     (eq scope (chat-memory-item-scope item))
                     (equal (chat-memory--normalize-scope-id scope scope-id)
                            (chat-memory-item-scope-id item))
                     (equal normalized
                            (chat-memory--normalize-content
                             (chat-memory-item-content item)))))
              (plist-get state :items))))

(cl-defun chat-memory-add
    (content &key (source-kind 'user) source-id (scope 'global) scope-id
             (importance 1.0) (confidence 1.0) (decay 'normal)
             expires-at (sensitivity 'normal) (status 'active) metadata id)
  "Create, persist and return one structured memory item for CONTENT."
  (let* ((state (chat-memory--load-state))
         (now (chat-memory--timestamp-ms))
         (item (chat-memory-item-create-record
                :id (or id (chat-memory--new-id))
                :content content
                :source-kind source-kind
                :source-id (or source-id "user:manual")
                :scope scope
                :scope-id (chat-memory--normalize-scope-id scope scope-id)
                :importance importance
                :confidence confidence
                :decay decay
                :created-at now
                :updated-at now
                :recalled-at nil
                :recall-count 0
                :expires-at expires-at
                :sensitivity sensitivity
                :status status
                :metadata metadata)))
    (chat-memory--validate-item item)
    (when (seq-some (lambda (existing)
                      (equal (chat-memory-item-id existing)
                             (chat-memory-item-id item)))
                    (plist-get state :items))
      (error "Memory item already exists: %s" (chat-memory-item-id item)))
    (when (chat-memory--duplicate-p state (chat-memory-item-content item)
                                    (chat-memory-item-scope item)
                                    (chat-memory-item-scope-id item)
                                    (chat-memory-item-id item))
      (error "Memory item duplicates an existing item in this scope"))
    (setf (plist-get state :items)
          (cons item (plist-get state :items)))
    (chat-memory--save-state state)
    item))

(defun chat-memory--apply-change (item key value)
  "Set ITEM field named by KEY to VALUE."
  (pcase key
    (:content (setf (chat-memory-item-content item) value))
    (:source-kind (setf (chat-memory-item-source-kind item) value))
    (:source-id (setf (chat-memory-item-source-id item) value))
    (:scope (setf (chat-memory-item-scope item) value))
    (:scope-id (setf (chat-memory-item-scope-id item) value))
    (:importance (setf (chat-memory-item-importance item) value))
    (:confidence (setf (chat-memory-item-confidence item) value))
    (:decay (setf (chat-memory-item-decay item) value))
    (:recalled-at (setf (chat-memory-item-recalled-at item) value))
    (:recall-count (setf (chat-memory-item-recall-count item) value))
    (:expires-at (setf (chat-memory-item-expires-at item) value))
    (:sensitivity (setf (chat-memory-item-sensitivity item) value))
    (:status (setf (chat-memory-item-status item) value))
    (:metadata (setf (chat-memory-item-metadata item) value))
    (_ (error "Unsupported memory update field: %s" key))))

(defun chat-memory-update (id changes)
  "Apply CHANGES plist to memory item ID, persist and return it."
  (let* ((state (chat-memory--load-state))
         (item (seq-find (lambda (candidate)
                           (equal id (chat-memory-item-id candidate)))
                         (plist-get state :items))))
    (unless item
      (error "Unknown memory item: %s" id))
    (let ((rest changes))
      (while rest
        (unless (cdr rest)
          (error "Memory update plist has no value for %s" (car rest)))
        (chat-memory--apply-change item (car rest) (cadr rest))
        (setq rest (cddr rest))))
    (setf (chat-memory-item-updated-at item) (chat-memory--timestamp-ms)
          (chat-memory-item-scope-id item)
          (chat-memory--normalize-scope-id
           (chat-memory-item-scope item)
           (chat-memory-item-scope-id item)))
    (chat-memory--validate-item item)
    (when (chat-memory--duplicate-p state (chat-memory-item-content item)
                                    (chat-memory-item-scope item)
                                    (chat-memory-item-scope-id item)
                                    (chat-memory-item-id item))
      (error "Memory item duplicates an existing item in this scope"))
    (chat-memory--save-state state)
    item))

(defun chat-memory-archive (id)
  "Archive memory item ID and return it."
  (chat-memory-update id '(:status archived)))

(defun chat-memory-delete (id)
  "Delete memory item ID and return non-nil when it existed.

Deletion is the only action that removes content, and it is a user action.
Ageing never calls this."
  (let* ((state (chat-memory--load-state))
         (items (plist-get state :items))
         (remaining (seq-remove
                     (lambda (item) (equal id (chat-memory-item-id item)))
                     items)))
    (when (= (length items) (length remaining))
      (error "Unknown memory item: %s" id))
    (setf (plist-get state :items) remaining)
    (chat-memory--save-state state)
    t))

(defun chat-memory--shortest-decay (decays)
  "Return the decay class with the shortest half-life in DECAYS."
  (seq-reduce
   (lambda (left right)
     (if (< (chat-memory--half-life-hours left)
            (chat-memory--half-life-hours right))
         left
       right))
   decays 'durable))

(cl-defun chat-memory-merge (ids content &key scope scope-id importance)
  "Merge memory IDS into one attributable item containing CONTENT.

The merged item keeps the strongest importance, the weakest confidence, the
shortest decay class and the earliest expiry among its sources: a merge may not
make a claim look more durable or more certain than the parts it came from."
  (let* ((state (chat-memory--load-state))
         (items (plist-get state :items))
         (sources (mapcar
                   (lambda (id)
                     (or (seq-find
                          (lambda (item) (equal id (chat-memory-item-id item)))
                          items)
                         (error "Unknown memory item: %s" id)))
                   (delete-dups (copy-sequence ids)))))
    (unless (> (length sources) 1)
      (error "Merging memory requires at least two items"))
    (let ((source-scopes
           (delete-dups
            (mapcar (lambda (item)
                      (cons (chat-memory-item-scope item)
                            (chat-memory-item-scope-id item)))
                    sources))))
      (when (and (> (length source-scopes) 1) (null scope))
        (error "Cross-scope memory merge requires an explicit target scope")))
    (let* ((now (chat-memory--timestamp-ms))
           (expiries (delq nil (mapcar #'chat-memory-item-expires-at sources)))
           (item (chat-memory-item-create-record
                  :id (chat-memory--new-id)
                  :content content
                  :source-kind 'user
                  :source-id
                  (concat "merge:"
                          (secure-hash
                           'sha256
                           (mapconcat #'chat-memory-item-id sources "\n")))
                  :scope (or scope (chat-memory-item-scope (car sources)))
                  :scope-id (or scope-id
                                (chat-memory-item-scope-id (car sources)))
                  :importance (or importance
                                  (apply #'max
                                         (mapcar #'chat-memory-item-importance
                                                 sources)))
                  :confidence (apply #'min
                                     (mapcar #'chat-memory-item-confidence
                                             sources))
                  :decay (chat-memory--shortest-decay
                          (mapcar #'chat-memory-item-decay sources))
                  :created-at now :updated-at now
                  :recalled-at nil :recall-count 0
                  :expires-at (and expiries (apply #'min expiries))
                  :sensitivity (if (seq-some
                                    (lambda (source)
                                      (eq (chat-memory-item-sensitivity source)
                                          'sensitive))
                                    sources)
                                   'sensitive
                                 'normal)
                  :status 'active
                  :metadata `((mergedFrom . ,(mapcar #'chat-memory-item-id
                                                     sources))))))
      (chat-memory--validate-item item)
      (dolist (source sources)
        (setf (chat-memory-item-status source) 'archived
              (chat-memory-item-updated-at source) now))
      (setf (plist-get state :items) (cons item items))
      (chat-memory--save-state state)
      item)))

(defun chat-memory-auto-enabled-p ()
  "Return the durable automatic-memory preference."
  (plist-get (chat-memory--load-state) :automatic))

(defun chat-memory-set-automatic (enabled)
  "Persist automatic-memory state ENABLED and return its boolean value."
  (let ((state (chat-memory--load-state)))
    (setf (plist-get state :automatic) (and enabled t))
    (chat-memory--save-state state)
    (plist-get state :automatic)))

(cl-defun chat-memory-capture-candidate
    (content &key source-id (scope 'global) scope-id (importance 0.5)
             (confidence 0.5) (decay 'ephemeral) expires-at
             (sensitivity 'normal) metadata)
  "Persist an inferred CONTENT candidate when automatic memory is enabled.

A candidate enters as a weak, short-lived claim: low importance, an ephemeral
decay class and an expiry horizon, so it has to earn its place by being
recalled.  It never enters with review-free permanence."
  (when (chat-memory-auto-enabled-p)
    (let ((deadline
           (or expires-at
               (+ (chat-memory--timestamp-ms)
                  (* chat-memory-default-retention-days 24 60 60 1000)))))
      (chat-memory-add content
                       :source-kind 'inferred
                       :source-id (or source-id "inferred:unknown")
                       :scope scope :scope-id scope-id
                       :importance importance :confidence confidence
                       :decay decay
                       :expires-at deadline
                       :sensitivity sensitivity :status 'active
                       :metadata metadata))))

(defun chat-memory-effective-items (&optional session now)
  "Return prompt-eligible structured items for SESSION at NOW.

Sensitive, inactive, expired, out-of-scope and dormant items are omitted; the
survivors are ordered by `chat-memory-rank-items'."
  (chat-memory-rank-items (chat-memory-list t) session now))

(defun chat-memory-read ()
  "Return the curated memory note content, or nil when empty."
  (when (file-exists-p chat-memory-file)
    (let ((content (string-trim
                    (with-temp-buffer
                      (insert-file-contents chat-memory-file)
                      (buffer-string)))))
      (unless (string-empty-p content)
        (if (> (length content) chat-memory-max-chars)
            (concat (substring content 0 chat-memory-max-chars)
                    "\n... [memory truncated]")
          content)))))

(defun chat-memory--item-prompt-line (item now tier)
  "Return one attributable prompt line for ITEM at NOW in TIER."
  (format "- [%s/%s; strength=%.2f; confidence=%.2f; source=%s:%s] %s"
          (chat-memory-item-scope item)
          tier
          (chat-memory-strength item now)
          (chat-memory-item-confidence item)
          (chat-memory-item-source-kind item)
          (chat-memory-item-source-id item)
          (chat-memory-item-content item)))

;; ------------------------------------------------------------------
;; Recall and injection
;; ------------------------------------------------------------------

(defcustom chat-memory-recall-max-results 20
  "How many items one ranked memory recall may return."
  :type 'integer
  :group 'chat)

(defvar chat-memory--reinforced (make-hash-table :test 'equal)
  "Recall guard of (SESSION-ID . ITEM-ID) pairs already counted.")

(defvar chat-memory--last-injection nil
  "The most recent `chat-memory-injection' report, for diagnostics.")

(cl-defstruct (chat-memory-hit (:constructor chat-memory-hit-create))
  "One recalled memory item with the derived facts it was chosen by."
  item tier strength reason)

(defun chat-memory--matches-p (item query)
  "Return non-nil when ITEM matches QUERY, an empty query matching all."
  (or (not (stringp query)) (string-empty-p query)
      (string-match-p (regexp-quote (downcase query))
                      (downcase (chat-memory-item-content item)))))

(defun chat-memory--exclusion-reason (item session now)
  "Return why ITEM cannot be recalled for SESSION at NOW, or nil.

The order is the contract's filter order, so the reported reason is the first
condition that applies."
  (cond
   ((not (eq (chat-memory-item-status item) 'active)) 'status)
   ((and (numberp (chat-memory-item-expires-at item))
         (<= (chat-memory-item-expires-at item) now))
    'expired)
   ((< (chat-memory-strength item now) chat-memory-recall-threshold) 'dormant)
   ((eq (chat-memory-item-sensitivity item) 'sensitive) 'sensitivity)
   ((not (chat-memory--scope-matches-p item session)) 'scope)
   (t nil)))

(defun chat-memory-hits (query &optional session now)
  "Return one `chat-memory-hit' per matching item, recallable first.

Excluded items are returned after the recallable ones and carry their reason:
an exhaustive search has to be able to say what it did not surface."
  (let* ((stamp (or now (chat-memory--timestamp-ms)))
         (hits
          (mapcar
           (lambda (item)
             (chat-memory-hit-create
              :item item
              :tier (chat-memory-tier item stamp)
              :strength (chat-memory-strength item stamp)
              :reason (chat-memory--exclusion-reason item session stamp)))
           (seq-filter (lambda (item) (chat-memory--matches-p item query))
                       (chat-memory-list t)))))
    (sort hits
          (lambda (left right)
            (let ((lr (if (chat-memory-hit-reason left) 1 0))
                  (rr (if (chat-memory-hit-reason right) 1 0)))
              (cond
               ((/= lr rr) (< lr rr))
               ((/= (chat-memory-hit-strength left)
                    (chat-memory-hit-strength right))
                (> (chat-memory-hit-strength left)
                   (chat-memory-hit-strength right)))
               ((/= (chat-memory--scope-specificity (chat-memory-hit-item left))
                    (chat-memory--scope-specificity (chat-memory-hit-item right)))
                (> (chat-memory--scope-specificity (chat-memory-hit-item left))
                   (chat-memory--scope-specificity (chat-memory-hit-item right))))
               ((/= (or (chat-memory-item-updated-at
                         (chat-memory-hit-item left)) 0)
                    (or (chat-memory-item-updated-at
                         (chat-memory-hit-item right)) 0))
                (> (or (chat-memory-item-updated-at
                        (chat-memory-hit-item left)) 0)
                   (or (chat-memory-item-updated-at
                        (chat-memory-hit-item right)) 0)))
               (t (string< (chat-memory-item-id (chat-memory-hit-item left))
                           (chat-memory-item-id (chat-memory-hit-item right))))))))))

(defun chat-memory--reinforce (items session now)
  "Record one recall of ITEMS for SESSION at NOW and return the counted ids.

Every returned item has its recall time refreshed; its recall count rises at
most once per item per session interaction, so repeating a recall inside one
run cannot inflate the strength that reinforcement grants."
  (let* ((guard-key (or (chat-memory--session-id session) "session:none"))
         (state (chat-memory--load-state))
         (counted nil)
         (touched nil))
    (dolist (item items)
      (let* ((id (chat-memory-item-id item))
             (stored (seq-find (lambda (candidate)
                                 (equal id (chat-memory-item-id candidate)))
                               (plist-get state :items))))
        (when stored
          (push id touched)
          (setf (chat-memory-item-recalled-at stored) now)
          (unless (gethash (cons guard-key id) chat-memory--reinforced)
            (puthash (cons guard-key id) t chat-memory--reinforced)
            (setf (chat-memory-item-recall-count stored)
                  (1+ (or (chat-memory-item-recall-count stored) 0)))
            (push id counted)))))
    (when touched
      (chat-memory--save-state state))
    (nreverse counted)))

(defun chat-memory-recall (&optional query mode session now)
  "Return (HITS COUNTED) for QUERY in MODE.

MODE `exhaustive' returns every matching item including dormant, archived and
expired ones, reports each exclusion reason and reinforces nothing.  Any other
mode returns recallable items only, up to `chat-memory-recall-max-results',
and counts one recall per item."
  (let* ((stamp (or now (chat-memory--timestamp-ms)))
         (exhaustive (equal mode "exhaustive"))
         (hits (chat-memory-hits query session stamp))
         (recallable (seq-remove (lambda (hit) (chat-memory-hit-reason hit))
                                 hits))
         (selected (if exhaustive
                       hits
                     (seq-take recallable chat-memory-recall-max-results))))
    (list selected
          (if exhaustive
              nil
            (chat-memory--reinforce
             (mapcar #'chat-memory-hit-item selected) session stamp)))))

(defun chat-memory-format-hits (hits &optional exhaustive)
  "Return HITS as bounded text for a model, or nil when empty.

A sensitive item's body is never handed out through this path: the line states
that the item exists and why it was not surfaced instead."
  (when hits
    (mapconcat
     #'identity
     (mapcar
      (lambda (hit)
        (let* ((item (chat-memory-hit-item hit))
               (reason (chat-memory-hit-reason hit))
               (body (if (eq reason 'sensitivity)
                         "[sensitive: content withheld]"
                       (chat-memory-item-content item)))
               (facts (format "%s/%s; strength=%.2f; confidence=%.2f; source=%s:%s"
                              (chat-memory-item-scope item)
                              (chat-memory-hit-tier hit)
                              (chat-memory-hit-strength hit)
                              (chat-memory-item-confidence item)
                              (chat-memory-item-source-kind item)
                              (chat-memory-item-source-id item))))
          (if (and exhaustive reason)
              (format "- [%s; not recalled: %s] %s" facts reason body)
            (format "- [%s] %s" facts body))))
      hits)
     "\n")))

(defun chat-memory--document-refusal ()
  "Return why the structured document cannot be used, or nil.

A refused document is a reported condition, not a crash: the curated note
still applies, the run continues with no structured items, and every write
keeps failing against the same refusal."
  (condition-case err
      (progn (chat-memory--load-state) nil)
    (error (error-message-string err))))

(defun chat-memory--touch-residents (resident now)
  "Record that RESIDENT items were in front of the run at NOW.

Being injected keeps an item from decaying out from under the run, which is why
this writes the recall time; it deliberately does not count as a use, because
being permanently present and being repeatedly recalled are two different
facts and only the second one should raise strength."
  (when resident
    (let* ((state (chat-memory--load-state))
           (ids (mapcar (lambda (hit)
                          (chat-memory-item-id (chat-memory-hit-item hit)))
                        resident))
           (touched nil))
      (dolist (item (plist-get state :items))
        (when (member (chat-memory-item-id item) ids)
          (setf (chat-memory-item-recalled-at item) now)
          (setq touched t)))
      (when touched
        (chat-memory--save-state state)))))

(defun chat-memory-injection (&optional session now)
  "Return the prompt block for SESSION at NOW and the decision behind it.

The plist carries `:block', the injected `:resident' ids, the recallable but
not injected `:recall' ids, `:omitted' as (ID . REASON) pairs for the items
that could not be recalled at all, and `:refused' when the structured document
had to be turned away.  Every candidate that did not reach the prompt appears
in one of them, so a prompt that grew can always be explained."
  (let* ((stamp (or now (chat-memory--timestamp-ms)))
         (refusal (chat-memory--document-refusal))
         (hits (unless refusal (chat-memory-hits "" session stamp)))
         (excluded (seq-filter (lambda (hit) (chat-memory-hit-reason hit)) hits))
         (recallable (seq-remove (lambda (hit) (chat-memory-hit-reason hit))
                                 hits))
         (resident nil)
         (dropped nil)
         (used 0))
    (dolist (hit recallable)
      (let ((size (1+ (length (chat-memory--item-prompt-line
                               (chat-memory-hit-item hit) stamp 'resident)))))
        (cond
         ((and (integerp chat-memory-resident-max-items)
               (> chat-memory-resident-max-items 0)
               (>= (length resident) chat-memory-resident-max-items))
          (push hit dropped))
         ((and resident (> (+ used size) chat-memory-resident-max-chars))
          (push hit dropped))
         (t (push hit resident)
            (setq used (+ used size))))))
    (setq resident (nreverse resident)
          dropped (nreverse dropped))
    (chat-memory--touch-residents resident stamp)
    (let* ((curated (chat-memory-read))
           (structured
            (when resident
              (concat "Structured long term memory (scoped and attributable):\n"
                      (mapconcat
                       (lambda (hit)
                         (chat-memory--item-prompt-line
                          (chat-memory-hit-item hit) stamp 'resident))
                       resident "\n"))))
           (sections (delq nil
                           (list (and curated
                                      (concat "Long term memory curated by the user:\n"
                                              curated))
                                 structured)))
           (content (and sections (string-join sections "\n\n")))
           (block (cond ((null content) nil)
                        ((> (length content) chat-memory-max-chars)
                         (concat (substring content 0 chat-memory-max-chars)
                                 "\n... [memory truncated]"))
                        (t content)))
           (report
            (list :block block
                  :refused refusal
                  :resident (mapcar (lambda (hit)
                                      (chat-memory-item-id
                                       (chat-memory-hit-item hit)))
                                    resident)
                  :recall (mapcar (lambda (hit)
                                    (chat-memory-item-id
                                     (chat-memory-hit-item hit)))
                                  (seq-remove
                                   (lambda (hit) (memq hit resident))
                                   recallable))
                  :omitted (mapcar (lambda (hit)
                                     (cons (chat-memory-item-id
                                            (chat-memory-hit-item hit))
                                           (chat-memory-hit-reason hit)))
                                   excluded))))
      (setq chat-memory--last-injection report)
      report)))

(defun chat-memory-snippet (&optional session)
  "Return the prompt section for memory applicable to SESSION, or nil."
  (plist-get (chat-memory-injection session) :block))

;; ------------------------------------------------------------------
;; Tools
;; ------------------------------------------------------------------

(defun chat-memory--tool-scope (scope)
  "Return the memory scope named by SCOPE, defaulting to global."
  (let ((name (downcase (string-trim (or scope "")))))
    (cond ((string-empty-p name) 'global)
          ((member name '("global" "project" "session")) (intern name))
          (t (error "Unknown memory scope: %s" scope)))))

(defun chat-memory--tool-scope-id (scope)
  "Return the scope id that SCOPE needs from the current session, or nil."
  (let ((session (and (boundp 'chat-tool-caller-current-session)
                      chat-tool-caller-current-session)))
    (pcase scope
      ('project (chat-memory--session-project session))
      ('session (chat-memory--session-id session))
      (_ nil))))

(defun chat-memory-tool-write (content &optional scope importance decay)
  "Write one memory item for a tool call and return the outcome.

IMPORTANCE and DECAY arrive as strings because a tool argument is text.  The
item is created through the same public write path a person uses, so the
secret fence, the capacity limits and the validation all still apply."
  (let* ((memory-scope (chat-memory--tool-scope scope))
         (item (chat-memory-add
                content
                :scope memory-scope
                :scope-id (chat-memory--tool-scope-id memory-scope)
                :importance (if (and importance
                                      (not (string-empty-p
                                            (string-trim importance))))
                                (string-to-number importance)
                              1.0)
                :decay (if (and decay
                                (not (string-empty-p (string-trim decay))))
                           (intern (downcase (string-trim decay)))
                         'normal)
                :source-kind 'user
                :source-id "model:memory_write")))
    (format "Wrote memory %s (%s, importance %.2f, decay %s)."
            (chat-memory-item-id item)
            (chat-memory-item-scope item)
            (chat-memory-item-importance item)
            (chat-memory-item-decay item))))

(defun chat-memory-tool-recall (&optional query mode)
  "Return the memory text a tool call asked for.

MODE `exhaustive' reports everything, including the items that stopped being
recalled, with the reason each of them was not surfaced.  Bodies classified as
sensitive are withheld in both modes."
  (let* ((exhaustive (equal (downcase (string-trim (or mode "")))
                            "exhaustive"))
         (session (and (boundp 'chat-tool-caller-current-session)
                       chat-tool-caller-current-session))
         (result (chat-memory-recall (or query "")
                                     (if exhaustive "exhaustive" "ranked")
                                     session))
         (hits (car result))
         (text (chat-memory-format-hits hits exhaustive)))
    (or text
        (if exhaustive
            "No memory item matches."
          "No recallable memory item matches."))))

(defun chat-memory-tool-archive (id)
  "Archive the memory item named ID and return the outcome."
  (let ((item (chat-memory-archive (string-trim id))))
    (format "Archived memory %s. It stays reachable by exhaustive search."
            (chat-memory-item-id item))))

(defun chat-memory-register-tools ()
  "Register the long term memory tools."
  (when (fboundp 'chat-tool-forge-register)
    (chat-tool-forge-register
     (make-chat-forged-tool
      :id 'memory_write :name "Memory Write"
      :description
      (concat "Keep one compact claim in long term memory. Memory is small "
              "and always near the top of what a run knows, so write the "
              "claim that would have to be worked out again, not the story "
              "of how you got there. Anything derivable from the current "
              "code, files or git history does not belong here, and neither "
              "does detail that needs more than one sentence: write a note "
              "for that. One claim per item. scope is global, project or "
              "session; importance is a decimal string from 0 to 1; decay is "
              "durable, normal or ephemeral and says how fast the claim "
              "should lose priority when nothing recalls it.")
      :language 'elisp
      :parameters '((:name "content" :type "string" :required t)
                    (:name "scope" :type "string" :required nil)
                    (:name "importance" :type "string" :required nil)
                    (:name "decay" :type "string" :required nil))
      :owner 'memory :sensitivity 'project :effects '(write)
      :compiled-function #'chat-memory-tool-write
      :is-active t :usage-count 0))
    (chat-tool-forge-register
     (make-chat-forged-tool
      :id 'memory_recall :name "Memory Recall"
      :description
      (concat "Look something up in long term memory. The default mode "
              "returns the strongest matching items and counts as using "
              "them. mode \"exhaustive\" returns everything that matches, "
              "including items that stopped being recalled and archived "
              "ones, and reports why each was not surfaced; it is a search "
              "of last resort, not a way to make something stronger.")
      :language 'elisp
      :parameters '((:name "query" :type "string" :required t)
                    (:name "mode" :type "string" :required nil))
      :owner 'memory :sensitivity 'project :effects '(read)
      :compiled-function #'chat-memory-tool-recall
      :is-active t :usage-count 0))
    (chat-tool-forge-register
     (make-chat-forged-tool
      :id 'memory_archive :name "Memory Archive"
      :description
      (concat "Withdraw a memory item that turned out to be wrong or no "
              "longer useful. Archiving keeps it reachable by exhaustive "
              "search; it is not deletion, and the person can still delete "
              "it.")
      :language 'elisp
      :parameters '((:name "id" :type "string" :required t))
      :owner 'memory :sensitivity 'project :effects '(write)
      :compiled-function #'chat-memory-tool-archive
      :is-active t :usage-count 0))))

;; ------------------------------------------------------------------
;; Command
;; ------------------------------------------------------------------

(defun chat-memory--report (format-string &rest args)
  "Show FORMAT-STRING with ARGS where the reader is looking."
  (let ((text (apply #'format format-string args)))
    (if (and (fboundp 'chat-ui--insert-system-message)
             (derived-mode-p 'chat-mode))
        (chat-ui--insert-system-message text)
      (message "%s" text))))

(defun chat-memory--usage ()
  "Return the `/memory' usage text."
  (chat-i18n
   'memory-usage
   (concat "Usage: /memory <subcommand>\n"
           "  status              - Counts, automatic state, tier breakdown\n"
           "  list                - Open the memory view\n"
           "  show <id>           - Show one item with its provenance\n"
           "  edit                - Edit the curated memory note\n"
           "  archive <id>        - Withdraw an item, keeping it findable\n"
           "  delete <id>         - Remove an item for good\n"
           "  auto on|off         - Enable or disable automatic capture\n"
           "  recall <text>       - Strongest matching items\n"
           "  exhaustive <text>   - Everything matching, with reasons\n")))

(defun chat-memory--sub-status (rest)
  "Report memory counts, tiers and automatic state.  REST is unused."
  (ignore rest)
  (let ((now (chat-memory--timestamp-ms)))
    (let ((injection (chat-memory-injection nil now))
          (items (chat-memory-list t)))
      (chat-memory--report
       (chat-i18n
        'memory-status
        "Memory: %d items, %d injected, %d recallable, %d omitted; automatic %s.")
       (length items)
       (length (plist-get injection :resident))
       (length (plist-get injection :recall))
       (length (plist-get injection :omitted))
       (if (chat-memory-auto-enabled-p) "on" "off")))))

(defun chat-memory--sub-list (rest)
  "Open the memory view.  REST is unused."
  (ignore rest)
  (if (fboundp 'chat-memory-view-open)
      (chat-memory-view-open)
    (chat-memory--report "%s" (chat-memory-format-hits
                              (car (chat-memory-recall "" "exhaustive")) t))))

(defun chat-memory--sub-show (rest)
  "Show one item with its provenance.  REST names the item."
  (let* ((id (string-trim rest))
         (item (and (not (string-empty-p id)) (chat-memory-get id))))
    (unless item
      (user-error "No memory item named %s" id))
    (chat-memory--report
     "%s\n%s"
     (format "%s (%s/%s, importance %.2f, confidence %.2f, decay %s, status %s)"
             (chat-memory-item-id item)
             (chat-memory-item-scope item)
             (chat-memory-tier item)
             (chat-memory-item-importance item)
             (chat-memory-item-confidence item)
             (chat-memory-item-decay item)
             (chat-memory-item-status item))
     (format "source %s:%s, recalled %d times%s\n%s"
             (chat-memory-item-source-kind item)
             (chat-memory-item-source-id item)
             (chat-memory-item-recall-count item)
             (if (chat-memory-item-recalled-at item)
                 (format-time-string
                  " (last %Y-%m-%d %H:%M)"
                  (seconds-to-time (/ (chat-memory-item-recalled-at item)
                                      1000.0)))
               "")
             (chat-memory-item-content item)))))

(defun chat-memory--sub-edit (rest)
  "Open the curated memory note.  REST is unused."
  (ignore rest)
  (chat-edit-memory))

(defun chat-memory--sub-archive (rest)
  "Archive the item named by REST."
  (let ((id (string-trim rest)))
    (when (string-empty-p id)
      (user-error "%s" (chat-memory--usage)))
    (chat-memory-archive id)
    (chat-memory--report "Archived %s. It stays reachable by exhaustive search."
                         id)))

(defun chat-memory--sub-delete (rest)
  "Delete the item named by REST."
  (let ((id (string-trim rest)))
    (when (string-empty-p id)
      (user-error "%s" (chat-memory--usage)))
    (chat-memory-delete id)
    (chat-memory--report "Deleted %s for good." id)))

(defun chat-memory--sub-auto (rest)
  "Turn automatic capture on or off.  REST is on, off or empty."
  (let ((argument (downcase (string-trim rest))))
    (pcase argument
      ("on" (chat-memory-set-automatic t)
            (chat-memory--report "Automatic memory capture is on."))
      ("off" (chat-memory-set-automatic nil)
             (chat-memory--report "Automatic memory capture is off."))
      (_ (chat-memory--report "Automatic memory capture is %s."
                              (if (chat-memory-auto-enabled-p) "on" "off"))))))

(defun chat-memory--sub-recall (rest)
  "Report the strongest matches for REST."
  (let* ((result (chat-memory-recall rest "ranked"))
         (hits (car result)))
    (chat-memory--report "%s"
                         (or (chat-memory-format-hits hits)
                             "No recallable memory item matches."))))

(defun chat-memory--sub-exhaustive (rest)
  "Report every match for REST with its exclusion reason."
  (let* ((result (chat-memory-recall rest "exhaustive"))
         (hits (car result)))
    (chat-memory--report "%s"
                         (or (chat-memory-format-hits hits t)
                             "No memory item matches."))))

(defconst chat-memory--subcommands
  '(("status" . chat-memory--sub-status)
    ("list" . chat-memory--sub-list)
    ("show" . chat-memory--sub-show)
    ("edit" . chat-memory--sub-edit)
    ("archive" . chat-memory--sub-archive)
    ("delete" . chat-memory--sub-delete)
    ("auto" . chat-memory--sub-auto)
    ("recall" . chat-memory--sub-recall)
    ("exhaustive" . chat-memory--sub-exhaustive))
  "What each `/memory' subcommand runs.

The handler takes the rest of the line, which may be empty.")

(defconst chat-memory--subcommand-aliases
  '(("状态" . "status")
    ("列表" . "list")
    ("查看" . "show")
    ("编辑" . "edit")
    ("归档" . "archive")
    ("删除" . "delete")
    ("自动" . "auto")
    ("检索" . "recall")
    ("彻底查找" . "exhaustive"))
  "Localized names for `/memory' subcommands.")

(defun chat-memory-dispatch (arg)
  "Run the `/memory' subcommand at the head of ARG.

The subcommand name belongs to this program's vocabulary, so it folds from
fullwidth, matches case-insensitively and accepts a localized alias.  What
follows it is the subcommand's own argument and is passed on untouched: an id,
a word or a phrase is data, and folding data is how you corrupt it."
  (let* ((text (string-trim (or arg "")))
         (split (string-match "[ \t]" text))
         (head (if split (substring text 0 split) text))
         (rest (if split (string-trim (substring text split)) ""))
         (name (downcase (chat-command-fold-name head)))
         (canonical (or (cdr (assoc name chat-memory--subcommand-aliases)) name))
         (handler (cdr (assoc canonical chat-memory--subcommands))))
    (cond
     ((string-empty-p name)
      (chat-memory--report "%s" (chat-memory--usage)))
     ((null handler)
      (chat-memory--report
       "%s\n%s"
       (chat-i18n 'memory-unknown-subcommand
                  "No /memory subcommand called %s." head)
       (chat-memory--usage)))
     (t (funcall handler rest)))))

;;;###autoload
(defun chat-edit-memory ()
  "Open the user-curated memory note for editing."
  (interactive)
  (find-file chat-memory-file))

(provide 'chat-memory)
;;; chat-memory.el ends here
