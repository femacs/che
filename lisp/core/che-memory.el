;;; che-memory.el --- Attributable long term memory -*- lexical-binding: t; -*-

;; Copyright (C) 2026 che contributors
;; License: 1PL (One Public License) - https://license.pub/1pl/

;; Author: che contributors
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

(require 'che-session)
(require 'cl-lib)
(require 'json)
(require 'seq)
(require 'subr-x)

(defconst che-memory--document-fields
  '(items)
  "Exact fields in the durable structured memory document.

There is deliberately no switch in here.  Recording happens while work is
happening, so there is no background pass for a switch to turn on: the program
is either not started or working, and nothing runs in between.")

(defconst che-memory--item-fields
  '(id content sourceKind sourceId scope scopeId importance confidence decay
       createdAt updatedAt recalledAt recallCount expiresAt sensitivity status
       metadata)
  "Exact fields in one durable structured memory item.")

(defconst che-memory--source-kinds '(user inferred note knowledge)
  "Closed set of memory source kinds.")

(defconst che-memory--scopes '(global project session)
  "Closed set of memory scopes.")

(defconst che-memory--decay-classes '(durable normal ephemeral)
  "Closed set of memory decay classes.")

(defconst che-memory--sensitivities '(normal sensitive)
  "Closed set of memory sensitivity classes.")

(defconst che-memory--statuses '(active archived rejected)
  "Closed set of memory lifecycle states.")

(defcustom che-memory-file (expand-file-name "memory.md" "~/.che/")
  "User-curated global memory injected into system prompts."
  :type 'file
  :group 'chat)

(defcustom che-memory-directory (expand-file-name "memory/" "~/.che/")
  "Directory holding the one structured memory document."
  :type 'directory
  :group 'chat)

(defcustom che-memory-max-chars 8000
  "Maximum total characters of memory injected into a prompt."
  :type 'integer
  :group 'chat)

(defcustom che-memory-max-item-chars 800
  "Maximum characters in one structured memory item.

The item limit is deliberately small: memory holds the claim that would have
to be worked out again, and anything longer belongs in a note."
  :type 'integer
  :group 'chat)

(defcustom che-memory-max-items 1000
  "Maximum structured memory items retained in one document."
  :type 'integer
  :group 'chat)

(defcustom che-memory-max-metadata-bytes 4096
  "Maximum encoded bytes in one memory item's metadata."
  :type 'integer
  :group 'chat)

(defcustom che-memory-max-document-bytes 4194304
  "Maximum encoded bytes of the whole structured memory document."
  :type 'integer
  :group 'chat)

(defcustom che-memory-decay-half-lives
  '((durable . 1440) (normal . 336) (ephemeral . 48))
  "Half-life in hours for each memory decay class."
  :type '(alist :key-type symbol :value-type number)
  :group 'chat)

(defcustom che-memory-decay-floor 0.2
  "Lowest recency factor time alone can produce.

A floor above zero is what makes forgetting a demotion: an item can become
unlikely to be recalled, but never reaches zero strength by ageing."
  :type 'number
  :group 'chat)

(defcustom che-memory-reinforcement-gain 0.5
  "Strength gain per natural log of one plus the recall count."
  :type 'number
  :group 'chat)

(defcustom che-memory-reinforcement-cap 1.0
  "Largest reinforcement multiplier a recall history can add."
  :type 'number
  :group 'chat)

(defcustom che-memory-recall-threshold 0.15
  "Strength below which an item is dormant rather than recallable."
  :type 'number
  :group 'chat)

(defcustom che-memory-resident-max-items 12
  "How many recallable items may enter the resident prompt block."
  :type 'integer
  :group 'chat)

(defcustom che-memory-resident-max-chars 2400
  "Maximum characters the resident item block may occupy."
  :type 'integer
  :group 'chat)

(defcustom che-memory-automatic-enabled nil
  "Default automatic-memory state when no durable preference exists."
  :type 'boolean
  :group 'chat)

(defcustom che-memory-default-retention-days 30
  "Days an automatically captured memory candidate remains expiring."
  :type 'integer
  :group 'chat)

(defcustom che-memory-secret-patterns
  '("-----BEGIN [A-Z ]*PRIVATE KEY-----"
    "\\(?:api[_-]?key\\|password\\|secret\\|token\\)[[:space:]]*[:=][[:space:]]*[^[:space:]]\\{12,\\}"
    "\\_<AKIA[[:alnum:]]\\{16\\}\\_>")
  "Patterns that a runtime memory or note write refuses to persist.

One pattern set covers every layer that persists runtime text.  These are a
last-resort boundary, not a complete secret scanner."
  :type '(repeat regexp)
  :group 'chat)

(cl-defstruct (che-memory-item
               (:constructor che-memory-item-create-record))
  "One attributable, scoped memory item.

Derived quantities are not slots.  Strength, tier and residency are computed
from these fields and an injected time by `che-memory-strength',
`che-memory-tier' and `che-memory-resident-items'."
  id content source-kind source-id scope scope-id importance confidence decay
  created-at updated-at recalled-at recall-count expires-at sensitivity status
  metadata)

(defun che-memory--items-file ()
  "Return the structured memory document path."
  (expand-file-name "items.json" che-memory-directory))

(defun che-memory--timestamp-ms ()
  "Return the current Unix time in milliseconds."
  (round (* 1000 (float-time))))

(defun che-memory--new-id ()
  "Return a new memory item identifier."
  (format "memory-%s-%06x"
          (format-time-string "%Y%m%dT%H%M%S%N" nil t)
          (random #x1000000)))

(defun che-memory--assert-json-fields (data expected label)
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

(defun che-memory--closed-symbol (value allowed field)
  "Return VALUE as a member of ALLOWED, or reject FIELD."
  (let* ((name (cond ((symbolp value) (symbol-name value))
                     ((stringp value) value)
                     (t nil)))
         (result (and name
                      (seq-find (lambda (candidate)
                                  (equal name (symbol-name candidate)))
                                allowed))))
    (or result (error "Unsupported memory %s: %S" field value))))

(defun che-memory-secret-like-p (content)
  "Return non-nil when CONTENT matches a configured secret pattern.

Every layer that persists runtime text uses this one predicate, so there is
exactly one definition of what a runtime write refuses to store."
  (and (stringp content)
       (seq-some (lambda (pattern) (string-match-p pattern content))
                 che-memory-secret-patterns)))

(defun che-memory--secret-like-p (content)
  "Return non-nil when CONTENT matches a configured secret pattern."
  (che-memory-secret-like-p content))

(defun che-memory--clamp01 (value)
  "Return VALUE limited to the closed interval zero to one."
  (min 1.0 (max 0.0 value)))

(defun che-memory--half-life-hours (decay)
  "Return the decay half-life in hours for DECAY."
  (let ((entry (assq decay che-memory-decay-half-lives)))
    (unless (and entry (numberp (cdr entry)) (> (cdr entry) 0))
      (error "Unsupported memory decay: %s" decay))
    (float (cdr entry))))

(defun che-memory--canonical-project (directory)
  "Return a canonical project identity for DIRECTORY."
  (when (and (stringp directory) (not (string-empty-p directory)))
    (file-name-as-directory
     (if (file-exists-p directory)
         (file-truename directory)
       (expand-file-name directory)))))

(defun che-memory--session-id (session)
  "Return SESSION's identifier, accepting an identifier string too."
  (cond ((stringp session) session)
        ((and session (fboundp 'che-session-id))
         (che-session-id session))))

(defun che-memory--session-project (session)
  "Return SESSION's canonical project identity, or nil."
  (when (and session (not (stringp session))
             (fboundp 'che-session-working-directory))
    (che-memory--canonical-project
     (che-session-working-directory session))))

(defun che-memory--normalize-scope-id (scope scope-id)
  "Return normalized SCOPE-ID for SCOPE."
  (pcase scope
    ('global nil)
    ('project (che-memory--canonical-project scope-id))
    ('session (and scope-id (format "%s" scope-id)))
    (_ scope-id)))

(defun che-memory--normalize-content (content)
  "Return CONTENT with surrounding space and internal runs collapsed.

This is the comparison form used for duplicate refusal.  It is not a rewrite:
the stored content keeps the writer's own spacing."
  (when (stringp content)
    (string-trim (replace-regexp-in-string "[[:space:]]+" " " content))))

(defun che-memory--validate-item (item)
  "Validate ITEM against the memory contract and return it."
  (unless (che-memory-item-p item)
    (error "Not a memory item"))
  (let ((id (che-memory-item-id item))
        (content (and (stringp (che-memory-item-content item))
                      (che-memory--normalize-content
                       (che-memory-item-content item))))
        (source-id (che-memory-item-source-id item))
        (source-kind (che-memory-item-source-kind item))
        (scope (che-memory-item-scope item))
        (importance (che-memory-item-importance item))
        (confidence (che-memory-item-confidence item))
        (decay (che-memory-item-decay item))
        (recalled-at (che-memory-item-recalled-at item))
        (recall-count (che-memory-item-recall-count item))
        (sensitivity (che-memory-item-sensitivity item))
        (status (che-memory-item-status item)))
    (unless (and (stringp id) (not (string-empty-p id))
                 (<= (length id) 256))
      (error "Memory item id is missing or too long"))
    (unless (and content (not (string-empty-p content)))
      (error "Memory item content is empty"))
    (when (> (length content) che-memory-max-item-chars)
      (error "Memory item exceeds %d characters" che-memory-max-item-chars))
    (when (che-memory-secret-like-p content)
      (error "Memory item looks like a secret and was not persisted"))
    (unless (memq source-kind che-memory--source-kinds)
      (error "Unsupported memory source kind: %s" source-kind))
    (unless (and (stringp source-id) (not (string-empty-p source-id))
                 (<= (length source-id) 512))
      (error "Memory source id is missing or too long"))
    (unless (memq scope che-memory--scopes)
      (error "Unsupported memory scope: %s" scope))
    (when (and (memq scope '(project session))
               (not (and (stringp (che-memory-item-scope-id item))
                         (not (string-empty-p
                               (che-memory-item-scope-id item))))))
      (error "%s memory requires a scope id" scope))
    (unless (and (numberp importance) (<= 0 importance) (<= importance 1))
      (error "Memory importance must be between zero and one"))
    (unless (and (numberp confidence) (<= 0 confidence) (<= confidence 1))
      (error "Memory confidence must be between zero and one"))
    (unless (memq decay che-memory--decay-classes)
      (error "Unsupported memory decay: %s" decay))
    (unless (and (integerp (che-memory-item-created-at item))
                 (>= (che-memory-item-created-at item) 0)
                 (integerp (che-memory-item-updated-at item))
                 (>= (che-memory-item-updated-at item)
                     (che-memory-item-created-at item)))
      (error "Memory timestamps are invalid"))
    (unless (or (null recalled-at)
                (and (integerp recalled-at) (>= recalled-at 0)))
      (error "Memory recall timestamp is invalid"))
    (unless (and (integerp recall-count) (>= recall-count 0))
      (error "Memory recall count is invalid"))
    (unless (or (null (che-memory-item-expires-at item))
                (and (integerp (che-memory-item-expires-at item))
                     (>= (che-memory-item-expires-at item) 0)))
      (error "Memory expiry timestamp is invalid"))
    (unless (memq sensitivity che-memory--sensitivities)
      (error "Unsupported memory sensitivity: %s" sensitivity))
    (unless (memq status che-memory--statuses)
      (error "Unsupported memory status: %s" status))
    (when (> (string-bytes (json-encode (che-memory-item-metadata item)))
             che-memory-max-metadata-bytes)
      (error "Memory metadata exceeds %d bytes"
             che-memory-max-metadata-bytes))
    (setf (che-memory-item-content item)
          (string-trim (che-memory-item-content item))
          (che-memory-item-scope-id item)
          (che-memory--normalize-scope-id
           scope (che-memory-item-scope-id item)))
    item))

(defun che-memory--item-to-json (item)
  "Return JSON-friendly data for ITEM."
  `((id . ,(che-memory-item-id item))
    (content . ,(che-memory-item-content item))
    (sourceKind . ,(symbol-name (che-memory-item-source-kind item)))
    (sourceId . ,(che-memory-item-source-id item))
    (scope . ,(symbol-name (che-memory-item-scope item)))
    (scopeId . ,(che-memory-item-scope-id item))
    (importance . ,(che-memory-item-importance item))
    (confidence . ,(che-memory-item-confidence item))
    (decay . ,(symbol-name (che-memory-item-decay item)))
    (createdAt . ,(che-memory-item-created-at item))
    (updatedAt . ,(che-memory-item-updated-at item))
    (recalledAt . ,(che-memory-item-recalled-at item))
    (recallCount . ,(che-memory-item-recall-count item))
    (expiresAt . ,(che-memory-item-expires-at item))
    (sensitivity . ,(symbol-name (che-memory-item-sensitivity item)))
    (status . ,(symbol-name (che-memory-item-status item)))
    (metadata . ,(che-memory-item-metadata item))))

(defun che-memory--item-from-json (data)
  "Return a validated memory item decoded from DATA."
  (che-memory--assert-json-fields data che-memory--item-fields "memory item")
  (che-memory--validate-item
   (che-memory-item-create-record
    :id (alist-get 'id data)
    :content (alist-get 'content data)
    :source-kind (che-memory--closed-symbol
                  (alist-get 'sourceKind data)
                  che-memory--source-kinds "source kind")
    :source-id (alist-get 'sourceId data)
    :scope (che-memory--closed-symbol
            (alist-get 'scope data) che-memory--scopes "scope")
    :scope-id (alist-get 'scopeId data)
    :importance (alist-get 'importance data)
    :confidence (alist-get 'confidence data)
    :decay (che-memory--closed-symbol
            (alist-get 'decay data) che-memory--decay-classes "decay")
    :created-at (alist-get 'createdAt data)
    :updated-at (alist-get 'updatedAt data)
    :recalled-at (alist-get 'recalledAt data)
    :recall-count (alist-get 'recallCount data)
    :expires-at (alist-get 'expiresAt data)
    :sensitivity (che-memory--closed-symbol
                  (alist-get 'sensitivity data)
                  che-memory--sensitivities "sensitivity")
    :status (che-memory--closed-symbol
             (alist-get 'status data) che-memory--statuses "status")
    :metadata (alist-get 'metadata data))))

(defun che-memory--empty-state ()
  "Return a new in-memory state plist."
  (list :items nil))

(defun che-memory--load-state ()
  "Read and validate the structured memory document.

Validation is all or nothing: a document with a missing, repeated, unknown or
obsolete field is refused as a whole rather than partly loaded."
  (let ((file (che-memory--items-file)))
    (if (not (file-exists-p file))
        (che-memory--empty-state)
      (let* ((json-object-type 'alist)
             (json-array-type 'list)
             (json-key-type 'symbol)
             (data (json-read-file file))
             (raw-items (alist-get 'items data)))
        (che-memory--assert-json-fields
         data che-memory--document-fields "memory document")
        (unless (listp raw-items)
          (error "Invalid memory item collection"))
        (when (> (length raw-items) che-memory-max-items)
          (error "Memory document exceeds %d items" che-memory-max-items))
        (list :items (mapcar #'che-memory--item-from-json raw-items))))))

(defun che-memory--document-bytes (state)
  "Return the encoded byte size of structured memory STATE."
  (string-bytes
   (json-encode
    `((items . ,(mapcar #'che-memory--item-to-json
                        (plist-get state :items)))))))

(defun che-memory--save-state (state)
  "Atomically persist structured memory STATE and return STATE.

Exceeding any capacity refuses the write.  Nothing else is evicted to make
room, because an eviction nobody reviewed would be forgetting without a
record."
  (let ((items (plist-get state :items)))
    (when (> (length items) che-memory-max-items)
      (error "Memory document exceeds %d items" che-memory-max-items))
    (mapc #'che-memory--validate-item items)
    (let ((bytes (che-memory--document-bytes state)))
      (when (> bytes che-memory-max-document-bytes)
        (error "Memory document exceeds %d bytes" che-memory-max-document-bytes)))
    (make-directory che-memory-directory t)
    (let* ((target (che-memory--items-file))
           (temp (make-temp-file
                  (expand-file-name ".memory-" che-memory-directory))))
      (unwind-protect
          (progn
            (with-temp-file temp
              (let ((coding-system-for-write 'utf-8))
                (insert
                 (json-encode
                  `((items . ,(mapcar #'che-memory--item-to-json items)))))))
            (rename-file temp target t))
        (when (file-exists-p temp)
          (delete-file temp)))))
  state)

;; ------------------------------------------------------------------
;; Derived state
;; ------------------------------------------------------------------

(defun che-memory-last-activity (item)
  "Return the later of ITEM's update time and its last recall time."
  (max (or (che-memory-item-updated-at item) 0)
       (or (che-memory-item-recalled-at item) 0)))

(defun che-memory-recency (item &optional now)
  "Return ITEM's recency factor at NOW.

The factor halves every half-life of the item's decay class and never falls
below `che-memory-decay-floor'."
  (let* ((stamp (or now (che-memory--timestamp-ms)))
         (hours (/ (- stamp (che-memory-last-activity item)) 3600000.0))
         (half-life (che-memory--half-life-hours
                     (che-memory-item-decay item))))
    (max (expt 2.0 (- (/ hours half-life))) che-memory-decay-floor)))

(defun che-memory-boost (item)
  "Return ITEM's bounded reinforcement multiplier."
  (+ 1.0 (min che-memory-reinforcement-cap
              (* (log (1+ (or (che-memory-item-recall-count item) 0)))
                 che-memory-reinforcement-gain))))

(defun che-memory-strength (item &optional now)
  "Return ITEM's derived strength at NOW, between zero and one.

Strength is never persisted: it is this function applied to stored facts."
  (che-memory--clamp01
   (* (che-memory-item-importance item)
      (che-memory-recency item now)
      (che-memory-boost item))))

(defun che-memory-tier (item &optional now)
  "Return ITEM's per-item tier at NOW: `dormant' or `recall'.

Residency is positional, not per-item: `che-memory-resident-items' marks the
strongest recallable items of one selection."
  (let ((stamp (or now (che-memory--timestamp-ms))))
    (cond
     ((not (eq (che-memory-item-status item) 'active)) 'dormant)
     ((and (numberp (che-memory-item-expires-at item))
           (<= (che-memory-item-expires-at item) stamp)) 'dormant)
     ((< (che-memory-strength item stamp) che-memory-recall-threshold)
      'dormant)
     (t 'recall))))

(defun che-memory--scope-specificity (item)
  "Return ITEM's scope specificity rank."
  (pcase (che-memory-item-scope item)
    ('session 3) ('project 2) (_ 1)))

(defun che-memory--scope-matches-p (item session)
  "Return non-nil when ITEM applies to SESSION."
  (pcase (che-memory-item-scope item)
    ('global t)
    ('project
     (equal (che-memory-item-scope-id item)
            (che-memory--session-project session)))
    ('session
     (equal (che-memory-item-scope-id item)
            (che-memory--session-id session)))
    (_ nil)))

(defun che-memory-rank-items (items session &optional now)
  "Return the recallable ITEMS for SESSION at NOW in contract order.

The order is scope specificity, then strength, then update time, then id, so
the same stored facts and the same NOW always produce the same sequence."
  (let ((stamp (or now (che-memory--timestamp-ms))))
    (sort
     (seq-filter
      (lambda (item)
        (and (eq (che-memory-tier item stamp) 'recall)
             (eq (che-memory-item-sensitivity item) 'normal)
             (che-memory--scope-matches-p item session)))
      (copy-sequence items))
     (lambda (left right)
       (let ((ls (che-memory--scope-specificity left))
             (rs (che-memory--scope-specificity right)))
         (cond ((/= ls rs) (> ls rs))
               ((/= (che-memory-strength left stamp)
                    (che-memory-strength right stamp))
                (> (che-memory-strength left stamp)
                   (che-memory-strength right stamp)))
               ((/= (or (che-memory-item-updated-at left) 0)
                    (or (che-memory-item-updated-at right) 0))
                (> (or (che-memory-item-updated-at left) 0)
                   (or (che-memory-item-updated-at right) 0)))
               (t (string< (che-memory-item-id left)
                           (che-memory-item-id right)))))))))

(defun che-memory-resident-items (&optional session now)
  "Return the items that belong in the resident prompt block.

Residency is the strongest recallable items of one selection, capped by
`che-memory-resident-max-items'.  The character cap is applied by
`che-memory-snippet', which is the only caller that knows the block."
  (let ((ranked (che-memory-rank-items (che-memory-list t) session now)))
    (if (and (integerp che-memory-resident-max-items)
             (> che-memory-resident-max-items 0))
        (seq-take ranked che-memory-resident-max-items)
      ranked)))

;; ------------------------------------------------------------------
;; Reading and writing
;; ------------------------------------------------------------------

(defun che-memory-list (&optional include-inactive)
  "Return structured memory items in deterministic order.

When INCLUDE-INACTIVE is nil, return active items only."
  (let ((items (copy-sequence (plist-get (che-memory--load-state) :items))))
    (unless include-inactive
      (setq items (seq-filter (lambda (item)
                                (eq (che-memory-item-status item) 'active))
                              items)))
    (sort items
          (lambda (left right)
            (let ((lu (or (che-memory-item-updated-at left) 0))
                  (ru (or (che-memory-item-updated-at right) 0)))
              (if (= lu ru)
                  (string< (che-memory-item-id left)
                           (che-memory-item-id right))
                (> lu ru)))))))

(defun che-memory-get (id)
  "Return the structured memory item named ID, or nil."
  (seq-find (lambda (item) (equal id (che-memory-item-id item)))
            (che-memory-list t)))

(defun che-memory--duplicate-p (state content scope scope-id ignore-id)
  "Return non-nil when STATE already holds CONTENT for the same scope.

IGNORE-ID names the item being updated, which cannot duplicate itself."
  (let ((normalized (che-memory--normalize-content content)))
    (seq-find (lambda (item)
                (and (not (equal ignore-id (che-memory-item-id item)))
                     (eq scope (che-memory-item-scope item))
                     (equal (che-memory--normalize-scope-id scope scope-id)
                            (che-memory-item-scope-id item))
                     (equal normalized
                            (che-memory--normalize-content
                             (che-memory-item-content item)))))
              (plist-get state :items))))

(cl-defun che-memory-add
    (content &key (source-kind 'user) source-id (scope 'global) scope-id
             (importance 1.0) (confidence 1.0) (decay 'normal)
             expires-at (sensitivity 'normal) (status 'active) metadata id)
  "Create, persist and return one structured memory item for CONTENT."
  (let* ((state (che-memory--load-state))
         (now (che-memory--timestamp-ms))
         (item (che-memory-item-create-record
                :id (or id (che-memory--new-id))
                :content content
                :source-kind source-kind
                :source-id (or source-id "user:manual")
                :scope scope
                :scope-id (che-memory--normalize-scope-id scope scope-id)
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
    (che-memory--validate-item item)
    (when (seq-some (lambda (existing)
                      (equal (che-memory-item-id existing)
                             (che-memory-item-id item)))
                    (plist-get state :items))
      (error "Memory item already exists: %s" (che-memory-item-id item)))
    (when (che-memory--duplicate-p state (che-memory-item-content item)
                                    (che-memory-item-scope item)
                                    (che-memory-item-scope-id item)
                                    (che-memory-item-id item))
      (error "Memory item duplicates an existing item in this scope"))
    (setf (plist-get state :items)
          (cons item (plist-get state :items)))
    (che-memory--save-state state)
    item))

(defun che-memory--apply-change (item key value)
  "Set ITEM field named by KEY to VALUE."
  (pcase key
    (:content (setf (che-memory-item-content item) value))
    (:source-kind (setf (che-memory-item-source-kind item) value))
    (:source-id (setf (che-memory-item-source-id item) value))
    (:scope (setf (che-memory-item-scope item) value))
    (:scope-id (setf (che-memory-item-scope-id item) value))
    (:importance (setf (che-memory-item-importance item) value))
    (:confidence (setf (che-memory-item-confidence item) value))
    (:decay (setf (che-memory-item-decay item) value))
    (:recalled-at (setf (che-memory-item-recalled-at item) value))
    (:recall-count (setf (che-memory-item-recall-count item) value))
    (:expires-at (setf (che-memory-item-expires-at item) value))
    (:sensitivity (setf (che-memory-item-sensitivity item) value))
    (:status (setf (che-memory-item-status item) value))
    (:metadata (setf (che-memory-item-metadata item) value))
    (_ (error "Unsupported memory update field: %s" key))))

(defun che-memory-update (id changes)
  "Apply CHANGES plist to memory item ID, persist and return it."
  (let* ((state (che-memory--load-state))
         (item (seq-find (lambda (candidate)
                           (equal id (che-memory-item-id candidate)))
                         (plist-get state :items))))
    (unless item
      (error "Unknown memory item: %s" id))
    (let ((rest changes))
      (while rest
        (unless (cdr rest)
          (error "Memory update plist has no value for %s" (car rest)))
        (che-memory--apply-change item (car rest) (cadr rest))
        (setq rest (cddr rest))))
    (setf (che-memory-item-updated-at item) (che-memory--timestamp-ms)
          (che-memory-item-scope-id item)
          (che-memory--normalize-scope-id
           (che-memory-item-scope item)
           (che-memory-item-scope-id item)))
    (che-memory--validate-item item)
    (when (che-memory--duplicate-p state (che-memory-item-content item)
                                    (che-memory-item-scope item)
                                    (che-memory-item-scope-id item)
                                    (che-memory-item-id item))
      (error "Memory item duplicates an existing item in this scope"))
    (che-memory--save-state state)
    item))

(defun che-memory-archive (id)
  "Archive memory item ID and return it."
  (che-memory-update id '(:status archived)))

(defun che-memory-delete (id)
  "Delete memory item ID and return non-nil when it existed.

Deletion is the only action that removes content, and it is a user action.
Ageing never calls this."
  (let* ((state (che-memory--load-state))
         (items (plist-get state :items))
         (remaining (seq-remove
                     (lambda (item) (equal id (che-memory-item-id item)))
                     items)))
    (when (= (length items) (length remaining))
      (error "Unknown memory item: %s" id))
    (setf (plist-get state :items) remaining)
    (che-memory--save-state state)
    t))

(defun che-memory--shortest-decay (decays)
  "Return the decay class with the shortest half-life in DECAYS."
  (seq-reduce
   (lambda (left right)
     (if (< (che-memory--half-life-hours left)
            (che-memory--half-life-hours right))
         left
       right))
   decays 'durable))

(cl-defun che-memory-merge (ids content &key scope scope-id importance)
  "Merge memory IDS into one attributable item containing CONTENT.

The merged item keeps the strongest importance, the weakest confidence, the
shortest decay class and the earliest expiry among its sources: a merge may not
make a claim look more durable or more certain than the parts it came from."
  (let* ((state (che-memory--load-state))
         (items (plist-get state :items))
         (sources (mapcar
                   (lambda (id)
                     (or (seq-find
                          (lambda (item) (equal id (che-memory-item-id item)))
                          items)
                         (error "Unknown memory item: %s" id)))
                   (delete-dups (copy-sequence ids)))))
    (unless (> (length sources) 1)
      (error "Merging memory requires at least two items"))
    (let ((source-scopes
           (delete-dups
            (mapcar (lambda (item)
                      (cons (che-memory-item-scope item)
                            (che-memory-item-scope-id item)))
                    sources))))
      (when (and (> (length source-scopes) 1) (null scope))
        (error "Cross-scope memory merge requires an explicit target scope")))
    (let* ((now (che-memory--timestamp-ms))
           (expiries (delq nil (mapcar #'che-memory-item-expires-at sources)))
           (item (che-memory-item-create-record
                  :id (che-memory--new-id)
                  :content content
                  :source-kind 'user
                  :source-id
                  (concat "merge:"
                          (secure-hash
                           'sha256
                           (mapconcat #'che-memory-item-id sources "\n")))
                  :scope (or scope (che-memory-item-scope (car sources)))
                  :scope-id (or scope-id
                                (che-memory-item-scope-id (car sources)))
                  :importance (or importance
                                  (apply #'max
                                         (mapcar #'che-memory-item-importance
                                                 sources)))
                  :confidence (apply #'min
                                     (mapcar #'che-memory-item-confidence
                                             sources))
                  :decay (che-memory--shortest-decay
                          (mapcar #'che-memory-item-decay sources))
                  :created-at now :updated-at now
                  :recalled-at nil :recall-count 0
                  :expires-at (and expiries (apply #'min expiries))
                  :sensitivity (if (seq-some
                                    (lambda (source)
                                      (eq (che-memory-item-sensitivity source)
                                          'sensitive))
                                    sources)
                                   'sensitive
                                 'normal)
                  :status 'active
                  :metadata `((mergedFrom . ,(mapcar #'che-memory-item-id
                                                     sources))))))
      (che-memory--validate-item item)
      (dolist (source sources)
        (setf (che-memory-item-status source) 'archived
              (che-memory-item-updated-at source) now))
      (setf (plist-get state :items) (cons item items))
      (che-memory--save-state state)
      item)))

(defun che-memory-accept (id)
  "Adopt the inferred memory item named ID as the person's own and return it.

The review is the act.  An inferred candidate cannot enter the resident block,
which is the part of memory that reaches every request, so a person adopts what
is worth keeping by saying so.  Accepting changes where the claim came from, not
what it says: the content, importance and history are untouched."
  (che-memory-update id '(:source-kind user :source-id "user:accepted")))

(defun che-memory-effective-items (&optional session now)
  "Return prompt-eligible structured items for SESSION at NOW.

Sensitive, inactive, expired, out-of-scope and dormant items are omitted; the
survivors are ordered by `che-memory-rank-items'."
  (che-memory-rank-items (che-memory-list t) session now))

(defun che-memory-read ()
  "Return the curated memory note content, or nil when empty."
  (when (file-exists-p che-memory-file)
    (let ((content (string-trim
                    (with-temp-buffer
                      (insert-file-contents che-memory-file)
                      (buffer-string)))))
      (unless (string-empty-p content)
        (if (> (length content) che-memory-max-chars)
            (concat (substring content 0 che-memory-max-chars)
                    "\n... [memory truncated]")
          content)))))

(defun che-memory--item-prompt-line (item now tier)
  "Return one attributable prompt line for ITEM at NOW in TIER."
  (format "- [%s/%s; strength=%.2f; confidence=%.2f; source=%s:%s] %s"
          (che-memory-item-scope item)
          tier
          (che-memory-strength item now)
          (che-memory-item-confidence item)
          (che-memory-item-source-kind item)
          (che-memory-item-source-id item)
          (che-memory-item-content item)))

;; ------------------------------------------------------------------
;; Recall and injection
;; ------------------------------------------------------------------

(defcustom che-memory-recall-max-results 20
  "How many items one ranked memory recall may return."
  :type 'integer
  :group 'chat)

(defvar che-memory--reinforced (make-hash-table :test 'equal)
  "Recall guard of (SESSION-ID . ITEM-ID) pairs already counted.")

(defvar che-memory--last-injection nil
  "The most recent `che-memory-injection' report, for diagnostics.")

(cl-defstruct (che-memory-hit (:constructor che-memory-hit-create))
  "One recalled memory item with the derived facts it was chosen by."
  item tier strength reason)

(defun che-memory--matches-p (item query)
  "Return non-nil when ITEM matches QUERY, an empty query matching all."
  (or (not (stringp query)) (string-empty-p query)
      (string-match-p (regexp-quote (downcase query))
                      (downcase (che-memory-item-content item)))))

(defun che-memory--exclusion-reason (item session now)
  "Return why ITEM cannot be recalled for SESSION at NOW, or nil.

The order is the contract's filter order, so the reported reason is the first
condition that applies."
  (cond
   ((not (eq (che-memory-item-status item) 'active)) 'status)
   ((and (numberp (che-memory-item-expires-at item))
         (<= (che-memory-item-expires-at item) now))
    'expired)
   ((< (che-memory-strength item now) che-memory-recall-threshold) 'dormant)
   ((eq (che-memory-item-sensitivity item) 'sensitive) 'sensitivity)
   ((not (che-memory--scope-matches-p item session)) 'scope)
   (t nil)))

(defun che-memory-hits (query &optional session now)
  "Return one `che-memory-hit' per matching item, recallable first.

Excluded items are returned after the recallable ones and carry their reason:
an exhaustive search has to be able to say what it did not surface."
  (let* ((stamp (or now (che-memory--timestamp-ms)))
         (hits
          (mapcar
           (lambda (item)
             (che-memory-hit-create
              :item item
              :tier (che-memory-tier item stamp)
              :strength (che-memory-strength item stamp)
              :reason (che-memory--exclusion-reason item session stamp)))
           (seq-filter (lambda (item) (che-memory--matches-p item query))
                       (che-memory-list t)))))
    (sort hits
          (lambda (left right)
            (let ((lr (if (che-memory-hit-reason left) 1 0))
                  (rr (if (che-memory-hit-reason right) 1 0)))
              (cond
               ((/= lr rr) (< lr rr))
               ((/= (che-memory-hit-strength left)
                    (che-memory-hit-strength right))
                (> (che-memory-hit-strength left)
                   (che-memory-hit-strength right)))
               ((/= (che-memory--scope-specificity (che-memory-hit-item left))
                    (che-memory--scope-specificity (che-memory-hit-item right)))
                (> (che-memory--scope-specificity (che-memory-hit-item left))
                   (che-memory--scope-specificity (che-memory-hit-item right))))
               ((/= (or (che-memory-item-updated-at
                         (che-memory-hit-item left)) 0)
                    (or (che-memory-item-updated-at
                         (che-memory-hit-item right)) 0))
                (> (or (che-memory-item-updated-at
                        (che-memory-hit-item left)) 0)
                   (or (che-memory-item-updated-at
                        (che-memory-hit-item right)) 0)))
               (t (string< (che-memory-item-id (che-memory-hit-item left))
                           (che-memory-item-id (che-memory-hit-item right))))))))))

(defun che-memory--reinforce (items session now)
  "Record one recall of ITEMS for SESSION at NOW and return the counted ids.

Every returned item has its recall time refreshed; its recall count rises at
most once per item per session interaction, so repeating a recall inside one
run cannot inflate the strength that reinforcement grants."
  (let* ((guard-key (or (che-memory--session-id session) "session:none"))
         (state (che-memory--load-state))
         (counted nil)
         (touched nil))
    (dolist (item items)
      (let* ((id (che-memory-item-id item))
             (stored (seq-find (lambda (candidate)
                                 (equal id (che-memory-item-id candidate)))
                               (plist-get state :items))))
        (when stored
          (push id touched)
          (setf (che-memory-item-recalled-at stored) now)
          (unless (gethash (cons guard-key id) che-memory--reinforced)
            (puthash (cons guard-key id) t che-memory--reinforced)
            (setf (che-memory-item-recall-count stored)
                  (1+ (or (che-memory-item-recall-count stored) 0)))
            (push id counted)))))
    (when touched
      (che-memory--save-state state))
    (nreverse counted)))

(defun che-memory-recall (&optional query mode session now)
  "Return (HITS COUNTED) for QUERY in MODE.

MODE `exhaustive' returns every matching item including dormant, archived and
expired ones, reports each exclusion reason and reinforces nothing.  Any other
mode returns recallable items only, up to `che-memory-recall-max-results',
and counts one recall per item."
  (let* ((stamp (or now (che-memory--timestamp-ms)))
         (exhaustive (equal mode "exhaustive"))
         (hits (che-memory-hits query session stamp))
         (recallable (seq-remove (lambda (hit) (che-memory-hit-reason hit))
                                 hits))
         (selected (if exhaustive
                       hits
                     (seq-take recallable che-memory-recall-max-results))))
    (list selected
          (if exhaustive
              nil
            (che-memory--reinforce
             (mapcar #'che-memory-hit-item selected) session stamp)))))

(defun che-memory-format-hits (hits &optional exhaustive)
  "Return HITS as bounded text for a model, or nil when empty.

A sensitive item's body is never handed out through this path: the line states
that the item exists and why it was not surfaced instead."
  (when hits
    (mapconcat
     #'identity
     (mapcar
      (lambda (hit)
        (let* ((item (che-memory-hit-item hit))
               (reason (che-memory-hit-reason hit))
               (body (if (eq reason 'sensitivity)
                         "[sensitive: content withheld]"
                       (che-memory-item-content item)))
               (facts (format "%s/%s; strength=%.2f; confidence=%.2f; source=%s:%s"
                              (che-memory-item-scope item)
                              (che-memory-hit-tier hit)
                              (che-memory-hit-strength hit)
                              (che-memory-item-confidence item)
                              (che-memory-item-source-kind item)
                              (che-memory-item-source-id item))))
          (if (and exhaustive reason)
              (format "- [%s; not recalled: %s] %s" facts reason body)
            (format "- [%s] %s" facts body))))
      hits)
     "\n")))

(defun che-memory--document-refusal ()
  "Return why the structured document cannot be used, or nil.

A refused document is a reported condition, not a crash: the curated note
still applies, the run continues with no structured items, and every write
keeps failing against the same refusal."
  (condition-case err
      (progn (che-memory--load-state) nil)
    (error (error-message-string err))))

(defun che-memory--touch-residents (resident now)
  "Record that RESIDENT items were in front of the run at NOW.

Being injected keeps an item from decaying out from under the run, which is why
this writes the recall time; it deliberately does not count as a use, because
being permanently present and being repeatedly recalled are two different
facts and only the second one should raise strength."
  (when resident
    (let* ((state (che-memory--load-state))
           (ids (mapcar (lambda (hit)
                          (che-memory-item-id (che-memory-hit-item hit)))
                        resident))
           (touched nil))
      (dolist (item (plist-get state :items))
        (when (member (che-memory-item-id item) ids)
          (setf (che-memory-item-recalled-at item) now)
          (setq touched t)))
      (when touched
        (che-memory--save-state state)))))

(defun che-memory-injection (&optional session now)
  "Return the prompt block for SESSION at NOW and the decision behind it.

The plist carries `:block', the injected `:resident' ids, the recallable but
not injected `:recall' ids, `:omitted' as (ID . REASON) pairs for the items
that could not be recalled at all, and `:refused' when the structured document
had to be turned away.  Every candidate that did not reach the prompt appears
in one of them, so a prompt that grew can always be explained."
  (let* ((stamp (or now (che-memory--timestamp-ms)))
         (refusal (che-memory--document-refusal))
         (hits (unless refusal (che-memory-hits "" session stamp)))
         (excluded (seq-filter (lambda (hit) (che-memory-hit-reason hit)) hits))
         (recallable (seq-remove (lambda (hit) (che-memory-hit-reason hit))
                                 hits))
         (resident nil)
         (dropped nil)
         (used 0))
    (dolist (hit recallable)
      (let ((size (1+ (length (che-memory--item-prompt-line
                               (che-memory-hit-item hit) stamp 'resident)))))
        (cond
         ;; An inferred candidate was proposed, not adopted.  It stays
         ;; recallable and appears in the report, but the block every request
         ;; carries is reserved for claims a person has accepted.
         ((eq 'inferred (che-memory-item-source-kind
                         (che-memory-hit-item hit)))
          nil)
         ((and (integerp che-memory-resident-max-items)
               (> che-memory-resident-max-items 0)
               (>= (length resident) che-memory-resident-max-items))
          (push hit dropped))
         ((and resident (> (+ used size) che-memory-resident-max-chars))
          (push hit dropped))
         (t (push hit resident)
            (setq used (+ used size))))))
    (setq resident (nreverse resident)
          dropped (nreverse dropped))
    (che-memory--touch-residents resident stamp)
    (let* ((curated (che-memory-read))
           (structured
            (when resident
              (concat "Structured long term memory (scoped and attributable):\n"
                      (mapconcat
                       (lambda (hit)
                         (che-memory--item-prompt-line
                          (che-memory-hit-item hit) stamp 'resident))
                       resident "\n"))))
           (sections (delq nil
                           (list (and curated
                                      (concat "Long term memory curated by the user:\n"
                                              curated))
                                 structured)))
           (content (and sections (string-join sections "\n\n")))
           (block (cond ((null content) nil)
                        ((> (length content) che-memory-max-chars)
                         (concat (substring content 0 che-memory-max-chars)
                                 "\n... [memory truncated]"))
                        (t content)))
           (report
            (list :block block
                  :refused refusal
                  :resident (mapcar (lambda (hit)
                                      (che-memory-item-id
                                       (che-memory-hit-item hit)))
                                    resident)
                  :recall (mapcar (lambda (hit)
                                    (che-memory-item-id
                                     (che-memory-hit-item hit)))
                                  (seq-remove
                                   (lambda (hit) (memq hit resident))
                                   recallable))
                  :omitted (mapcar (lambda (hit)
                                     (cons (che-memory-item-id
                                            (che-memory-hit-item hit))
                                           (che-memory-hit-reason hit)))
                                   excluded))))
      (setq che-memory--last-injection report)
      report)))

(defun che-memory-snippet (&optional session)
  "Return the prompt section for memory applicable to SESSION, or nil."
  (plist-get (che-memory-injection session) :block))

;; ------------------------------------------------------------------
;; Tools
;; ------------------------------------------------------------------

(defun che-memory--tool-scope (scope)
  "Return the memory scope named by SCOPE, defaulting to global."
  (let ((name (downcase (string-trim (or scope "")))))
    (cond ((string-empty-p name) 'global)
          ((member name '("global" "project" "session")) (intern name))
          (t (error "Unknown memory scope: %s" scope)))))

(defun che-memory--tool-scope-id (scope)
  "Return the scope id that SCOPE needs from the current session, or nil."
  (let ((session (and (boundp 'che-tool-caller-current-session)
                      che-tool-caller-current-session)))
    (pcase scope
      ('project (che-memory--session-project session))
      ('session (che-memory--session-id session))
      (_ nil))))

(defun che-memory-tool-write (content &optional scope importance decay origin)
  "Write one memory item for a tool call and return the outcome.

IMPORTANCE and DECAY arrive as strings because a tool argument is text.  The
item is created through the same public write path a person uses, so the
secret fence, the capacity limits and the validation all still apply."
  (let* ((memory-scope (che-memory--tool-scope scope))
         (item (che-memory-add
                content
                :scope memory-scope
                :scope-id (che-memory--tool-scope-id memory-scope)
                :importance (if (and importance
                                      (not (string-empty-p
                                            (string-trim importance))))
                                (string-to-number importance)
                              1.0)
                :decay (if (and decay
                                (not (string-empty-p (string-trim decay))))
                           (intern (downcase (string-trim decay)))
                         'normal)
                :source-kind (if (equal (downcase
                                         (string-trim (or origin "")))
                                        "inferred")
                                 'inferred
                               'user)
                :source-id (if (equal (downcase
                                       (string-trim (or origin "")))
                                      "inferred")
                               "inferred:model"
                             "model:memory_write"))))
    (format "Wrote memory %s (%s, importance %.2f, decay %s%s)."
            (che-memory-item-id item)
            (che-memory-item-scope item)
            (che-memory-item-importance item)
            (che-memory-item-decay item)
            (if (eq 'inferred (che-memory-item-source-kind item))
                "; waiting for the person to accept it"
              ""))))

(defun che-memory-tool-recall (&optional query mode)
  "Return the memory text a tool call asked for.

MODE `exhaustive' reports everything, including the items that stopped being
recalled, with the reason each of them was not surfaced.  Bodies classified as
sensitive are withheld in both modes."
  (let* ((exhaustive (equal (downcase (string-trim (or mode "")))
                            "exhaustive"))
         (session (and (boundp 'che-tool-caller-current-session)
                       che-tool-caller-current-session))
         (result (che-memory-recall (or query "")
                                     (if exhaustive "exhaustive" "ranked")
                                     session))
         (hits (car result))
         (text (che-memory-format-hits hits exhaustive)))
    (or text
        (if exhaustive
            "No memory item matches."
          "No recallable memory item matches."))))

(defun che-memory-tool-archive (id)
  "Archive the memory item named ID and return the outcome."
  (let ((item (che-memory-archive (string-trim id))))
    (format "Archived memory %s. It stays reachable by exhaustive search."
            (che-memory-item-id item))))

(defun che-memory-register-tools ()
  "Register the long term memory tools."
  (when (fboundp 'che-tool-forge-register)
    (che-tool-forge-register
     (make-che-forged-tool
      :id 'memory_write :name "Memory Write"
      :description
      (concat "Keep one compact claim in long term memory, while you are "
              "working: memory is small and always near the top of what a run "
              "knows, so write the claim that would have to be worked out "
              "again, not the story of how you got there. Anything derivable "
              "from the current code, files or git history does not belong "
              "here, and neither does detail that needs more than one "
              "sentence: write a note for that. One claim per item. scope is "
              "global, project or session; importance is a decimal string from "
              "0 to 1; decay is durable, normal or ephemeral and says how fast "
              "the claim should lose priority when nothing recalls it. origin "
              "is \"user\" when the person told you or you verified it, and "
              "\"inferred\" when it is your own conclusion: an inferred item "
              "waits for the person to accept it before it can reach every "
              "request, so use it for what you worked out rather than what you "
              "were told.")
      :language 'elisp
      :parameters '((:name "content" :type "string" :required t)
                    (:name "scope" :type "string" :required nil)
                    (:name "importance" :type "string" :required nil)
                    (:name "decay" :type "string" :required nil)
                    (:name "origin" :type "string" :required nil))
      :owner 'memory :sensitivity 'project :effects '(write)
      :compiled-function #'che-memory-tool-write
      :is-active t :usage-count 0))
    (che-tool-forge-register
     (make-che-forged-tool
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
      :compiled-function #'che-memory-tool-recall
      :is-active t :usage-count 0))
    (che-tool-forge-register
     (make-che-forged-tool
      :id 'memory_archive :name "Memory Archive"
      :description
      (concat "Withdraw a memory item that turned out to be wrong or no "
              "longer useful. Archiving keeps it reachable by exhaustive "
              "search; it is not deletion, and the person can still delete "
              "it.")
      :language 'elisp
      :parameters '((:name "id" :type "string" :required t))
      :owner 'memory :sensitivity 'project :effects '(write)
      :compiled-function #'che-memory-tool-archive
      :is-active t :usage-count 0))))

;; ------------------------------------------------------------------
;; Command
;; ------------------------------------------------------------------

(defun che-memory--report (format-string &rest args)
  "Show FORMAT-STRING with ARGS where the reader is looking."
  (let ((text (apply #'format format-string args)))
    (if (and (fboundp 'che-ui--insert-system-message)
             (derived-mode-p 'che-mode))
        (che-ui--insert-system-message text)
      (message "%s" text))))

(defun che-memory--usage ()
  "Return the `/memory' usage text."
  (che-i18n
   'memory-usage
   (concat "Usage: /memory <subcommand>\n"
           "  status              - Counts, automatic state, tier breakdown\n"
           "  list                - Open the memory view\n"
           "  show <id>           - Show one item with its provenance\n"
           "  edit                - Edit the curated memory note\n"
           "  archive <id>        - Withdraw an item, keeping it findable\n"
           "  accept <id>         - Adopt an inferred item a run proposed\n"
           "  delete <id>         - Remove an item for good\n"

           "  recall <text>       - Strongest matching items\n"
           "  exhaustive <text>   - Everything matching, with reasons\n")))

(defun che-memory--sub-status (rest)
  "Report memory counts, tiers and automatic state.  REST is unused."
  (ignore rest)
  (let ((now (che-memory--timestamp-ms)))
    (let ((injection (che-memory-injection nil now))
          (items (che-memory-list t)))
      (che-memory--report
       (che-i18n
        'memory-status
        "Memory: %d items, %d injected, %d recallable, %d omitted, %d waiting to be accepted.")
       (length items)
       (length (plist-get injection :resident))
       (length (plist-get injection :recall))
       (length (plist-get injection :omitted))
       (seq-count (lambda (item)
                    (eq 'inferred (che-memory-item-source-kind item)))
                  items)))))

(defun che-memory--sub-list (rest)
  "Open the memory view.  REST is unused."
  (ignore rest)
  (if (fboundp 'che-memory-view-open)
      (che-memory-view-open)
    (che-memory--report "%s" (che-memory-format-hits
                              (car (che-memory-recall "" "exhaustive")) t))))

(defun che-memory--sub-show (rest)
  "Show one item with its provenance.  REST names the item."
  (let* ((id (string-trim rest))
         (item (and (not (string-empty-p id)) (che-memory-get id))))
    (unless item
      (user-error "No memory item named %s" id))
    (che-memory--report
     "%s\n%s"
     (format "%s (%s/%s, importance %.2f, confidence %.2f, decay %s, status %s)"
             (che-memory-item-id item)
             (che-memory-item-scope item)
             (che-memory-tier item)
             (che-memory-item-importance item)
             (che-memory-item-confidence item)
             (che-memory-item-decay item)
             (che-memory-item-status item))
     (format "source %s:%s, recalled %d times%s\n%s"
             (che-memory-item-source-kind item)
             (che-memory-item-source-id item)
             (che-memory-item-recall-count item)
             (if (che-memory-item-recalled-at item)
                 (format-time-string
                  " (last %Y-%m-%d %H:%M)"
                  (seconds-to-time (/ (che-memory-item-recalled-at item)
                                      1000.0)))
               "")
             (che-memory-item-content item)))))

(defun che-memory--sub-edit (rest)
  "Open the curated memory note.  REST is unused."
  (ignore rest)
  (che-edit-memory))

(defun che-memory--sub-archive (rest)
  "Archive the item named by REST."
  (let ((id (string-trim rest)))
    (when (string-empty-p id)
      (user-error "%s" (che-memory--usage)))
    (che-memory-archive id)
    (che-memory--report "Archived %s. It stays reachable by exhaustive search."
                         id)))

(defun che-memory--sub-delete (rest)
  "Delete the item named by REST."
  (let ((id (string-trim rest)))
    (when (string-empty-p id)
      (user-error "%s" (che-memory--usage)))
    (che-memory-delete id)
    (che-memory--report "Deleted %s for good." id)))

(defun che-memory--sub-accept (rest)
  "Adopt the inferred item named by REST."
  (let ((id (string-trim rest)))
    (when (string-empty-p id)
      (user-error "%s" (che-memory--usage)))
    (che-memory-accept id)
    (che-memory--report "Accepted %s: it may become resident now." id)))

(defun che-memory--sub-recall (rest)
  "Report the strongest matches for REST."
  (let* ((result (che-memory-recall rest "ranked"))
         (hits (car result)))
    (che-memory--report "%s"
                         (or (che-memory-format-hits hits)
                             "No recallable memory item matches."))))

(defun che-memory--sub-exhaustive (rest)
  "Report every match for REST with its exclusion reason."
  (let* ((result (che-memory-recall rest "exhaustive"))
         (hits (car result)))
    (che-memory--report "%s"
                         (or (che-memory-format-hits hits t)
                             "No memory item matches."))))

(defconst che-memory--subcommands
  '(("status" . che-memory--sub-status)
    ("list" . che-memory--sub-list)
    ("show" . che-memory--sub-show)
    ("edit" . che-memory--sub-edit)
    ("archive" . che-memory--sub-archive)
    ("delete" . che-memory--sub-delete)
    ("accept" . che-memory--sub-accept)
    ("recall" . che-memory--sub-recall)
    ("exhaustive" . che-memory--sub-exhaustive))
  "What each `/memory' subcommand runs.

The handler takes the rest of the line, which may be empty.")

(defconst che-memory--subcommand-aliases
  '(("接受" . "accept")
    ("状态" . "status")
    ("列表" . "list")
    ("查看" . "show")
    ("编辑" . "edit")
    ("归档" . "archive")
    ("删除" . "delete")
    ("检索" . "recall")
    ("彻底查找" . "exhaustive"))
  "Localized names for `/memory' subcommands.")

(defun che-memory-dispatch (arg)
  "Run the `/memory' subcommand at the head of ARG.

The subcommand name belongs to this program's vocabulary, so it folds from
fullwidth, matches case-insensitively and accepts a localized alias.  What
follows it is the subcommand's own argument and is passed on untouched: an id,
a word or a phrase is data, and folding data is how you corrupt it."
  (let* ((text (string-trim (or arg "")))
         (split (string-match "[ \t]" text))
         (head (if split (substring text 0 split) text))
         (rest (if split (string-trim (substring text split)) ""))
         (name (downcase (che-command-fold-name head)))
         (canonical (or (cdr (assoc name che-memory--subcommand-aliases)) name))
         (handler (cdr (assoc canonical che-memory--subcommands))))
    (cond
     ((string-empty-p name)
      (che-memory--report "%s" (che-memory--usage)))
     ((null handler)
      (che-memory--report
       "%s\n%s"
       (che-i18n 'memory-unknown-subcommand
                  "No /memory subcommand called %s." head)
       (che-memory--usage)))
     (t (funcall handler rest)))))

;;;###autoload
(defun che-edit-memory ()
  "Open the user-curated memory note for editing."
  (interactive)
  (find-file che-memory-file))

(provide 'che-memory)
;;; che-memory.el ends here
