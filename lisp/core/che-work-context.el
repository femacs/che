;;; che-work-context.el --- Scoped context and working notes -*- lexical-binding: t -*-

;; Copyright (C) 2026 che contributors
;; License: 1PL (One Public License) - https://license.pub/1pl/

;;; Commentary:

;; Typed context remains structured until the provider boundary.  Working notes
;; are session/task evidence with optimistic revisions; they are neither
;; project instructions nor long-term memory.

;;; Code:

(require 'cl-lib)
(require 'json)
(require 'seq)
(require 'subr-x)
(require 'che-event)

(defgroup che-work-context nil
  "Structured context and short-lived working notes."
  :group 'chat)

(defconst che-context-fragment-kinds
  '(system instruction objective working-note history code tool-schema
           runtime-fact verification artifact))
(defconst che-context-authorities
  '(system user project runtime agent untrusted))
(defconst che-context-scopes
  '(global project directory path profile work-target session turn task
           child-task))
(defconst che-work-note-kinds
  '(fact decision constraint hypothesis artifact blocker next-step note))
(defconst che-work-note-statuses
  '(active resolved superseded archived))

(defcustom che-work-context-directory
  (expand-file-name "work-context/" (expand-file-name "~/.che/"))
  "Directory containing session-owned work context."
  :type 'directory :group 'che-work-context)

(defcustom che-work-context-max-notes 512
  "Maximum notes retained for one session."
  :type 'integer :group 'che-work-context)

(defcustom che-work-context-max-value-bytes (* 32 1024)
  "Maximum encoded value size for one note."
  :type 'integer :group 'che-work-context)

(defcustom che-work-context-max-metadata-bytes 4096
  "Maximum encoded metadata size for one note or fragment."
  :type 'integer :group 'che-work-context)

(defcustom che-work-context-max-projection-chars 32768
  "Maximum compactable characters projected into one Agent request.
Protected fragments are retained even when they exceed this limit; the
bundle records that overflow so it remains visible to diagnostics."
  :type 'integer :group 'che-work-context)

(define-error 'che-work-context-invalid "Invalid work context")
(define-error 'che-work-context-stale-revision "Stale work note revision")

(cl-defstruct
    (che-context-fragment
     (:constructor che-context-fragment-create
                   (&key id kind authority source-kind source-id source-path
                         source-range scope scope-id priority residency
                         budget-policy payload digest created-at updated-at
                         (status 'active) metadata)))
  "One attributable and scoped context region."
  id kind authority source-kind source-id source-path
  source-range scope scope-id priority residency budget-policy payload digest
  created-at updated-at status metadata)

(cl-defstruct
    (che-context-bundle
     (:constructor che-context-bundle-create
                   (&key session-id turn-id task-id project-root target-path
                         profile-id work-target-ids
                         fragments omitted measured-chars digest diagnostics)))
  "One deterministic context selection."
  session-id turn-id task-id project-root target-path profile-id
  work-target-ids fragments omitted measured-chars digest diagnostics)

(cl-defstruct
    (che-work-note
     (:constructor che-work-note-create-record
                   (&key id key (revision 1) kind value display tags related-ids
                         session-id task-id scope scope-id source-kind source-id
                         confidence verification (status 'active) created-at
                         updated-at metadata)))
  "One revisioned item in a session's working memory."
  id key revision kind value display tags related-ids session-id
  task-id scope scope-id source-kind source-id confidence verification status
  created-at updated-at metadata)

(defvar che-work-context--stores (make-hash-table :test 'equal))
(defvar che-work-context--indexes (make-hash-table :test 'equal))

(defun che-work-context--timestamp ()
  "Return the current Unix time in milliseconds."
  (round (* 1000 (float-time))))

(defun che-work-context--symbol (value)
  "Return VALUE as a symbol when possible."
  (cond ((symbolp value) value)
        ((and (stringp value) (not (string-empty-p value))) (intern value))))

(defun che-work-context--json-bytes (value)
  "Return the encoded byte count of VALUE."
  (string-bytes (json-encode value)))

(defun che-work-context--canonical-path (path)
  "Return a stable canonical representation of PATH."
  (when (and (stringp path) (not (string-empty-p path)))
    (let ((expanded (expand-file-name path)))
      (if (file-exists-p expanded)
          (file-truename expanded)
        (let ((parent (file-name-directory expanded)))
          (expand-file-name
           (file-name-nondirectory expanded)
           (if (and parent (file-exists-p parent))
               (file-truename parent)
             parent)))))))

(defun che-work-context--normalize-scope-id
    (scope scope-id session-id task-id)
  "Return canonical SCOPE-ID for SCOPE, SESSION-ID and TASK-ID."
  (pcase scope
    ('global nil)
    ('session (or scope-id session-id))
    ((or 'project 'directory)
     (when-let* ((path (che-work-context--canonical-path scope-id)))
       (file-name-as-directory path)))
    ('path (che-work-context--canonical-path scope-id))
    ((or 'profile 'work-target)
     (cond ((symbolp scope-id) (symbol-name scope-id))
           ((and (stringp scope-id) (not (string-blank-p scope-id))) scope-id)))
    ('task (or scope-id task-id))
    ('child-task (or scope-id task-id))
    ('turn
     (let ((value (or scope-id (and session-id (cons session-id nil)))))
       (cond ((vectorp value) (append value nil))
             ((consp value) value)
             (t value))))
    (_ scope-id)))

(defun che-work-context--inside-p (path directory)
  "Return non-nil when canonical PATH is inside DIRECTORY."
  (let ((path (che-work-context--canonical-path path))
        (directory (and directory
                        (file-name-as-directory
                         (che-work-context--canonical-path directory)))))
    (and path directory
         (or (equal (file-name-as-directory path) directory)
             (string-prefix-p directory path)))))

(defun che-context-scope-matches-p (scope scope-id context)
  "Return non-nil when SCOPE and SCOPE-ID apply to CONTEXT.
CONTEXT is a plist with project, path, session, turn, task and task lineage."
  (pcase scope
    ('global t)
    ('project
     (equal (che-work-context--canonical-path scope-id)
            (che-work-context--canonical-path
             (plist-get context :project-root))))
    ('directory
     (che-work-context--inside-p (plist-get context :target-path) scope-id))
    ('path
     (equal (che-work-context--canonical-path scope-id)
            (che-work-context--canonical-path
             (plist-get context :target-path))))
    ('profile
     (equal scope-id (plist-get context :profile-id)))
    ('work-target
     (member scope-id (plist-get context :work-target-ids)))
    ('session (equal scope-id (plist-get context :session-id)))
    ('turn (equal scope-id
                  (cons (plist-get context :session-id)
                        (plist-get context :turn-id))))
    ('task (equal scope-id (plist-get context :task-id)))
    ('child-task
     (or (equal scope-id (plist-get context :task-id))
         (member scope-id (plist-get context :task-lineage))))
    (_ nil)))

(defun che-work-context--fragment-digest (fragment)
  "Return a deterministic digest for FRAGMENT."
  (secure-hash
   'sha256
   (prin1-to-string
    (list (che-context-fragment-kind fragment)
          (che-context-fragment-authority fragment)
          (che-context-fragment-source-id fragment)
          (che-context-fragment-scope fragment)
          (che-context-fragment-scope-id fragment)
          (che-context-fragment-payload fragment)))))

(defun che-context-fragment-validate (fragment)
  "Validate and return FRAGMENT."
  (unless (che-context-fragment-p fragment)
    (signal 'che-work-context-invalid '("not a context fragment")))
  (unless (memq (che-context-fragment-kind fragment)
                che-context-fragment-kinds)
    (signal 'che-work-context-invalid '("invalid fragment kind")))
  (unless (memq (che-context-fragment-authority fragment)
                che-context-authorities)
    (signal 'che-work-context-invalid '("invalid fragment authority")))
  (unless (memq (che-context-fragment-scope fragment) che-context-scopes)
    (signal 'che-work-context-invalid '("invalid fragment scope")))
  (unless (and (stringp (che-context-fragment-id fragment))
               (stringp (che-context-fragment-source-id fragment)))
    (signal 'che-work-context-invalid '("fragment identity missing")))
  (setf (che-context-fragment-scope-id fragment)
        (che-work-context--normalize-scope-id
         (che-context-fragment-scope fragment)
         (che-context-fragment-scope-id fragment) nil nil))
  (when (> (che-work-context--json-bytes
            (che-context-fragment-metadata fragment))
           che-work-context-max-metadata-bytes)
    (signal 'che-work-context-invalid '("fragment metadata too large")))
  (setf (che-context-fragment-digest fragment)
        (or (che-context-fragment-digest fragment)
            (che-work-context--fragment-digest fragment)))
  fragment)

(defun che-work-context--authority-rank (value)
  "Return ordering rank for authority VALUE."
  (or (seq-position che-context-authorities value) 99))

(defun che-work-context--scope-rank (value)
  "Return descending specificity rank for scope VALUE."
  (or (cdr (assq value '((global . 0) (project . 1) (directory . 2)
                          (path . 3) (profile . 4) (work-target . 5)
                          (session . 6) (turn . 7) (task . 8)
                          (child-task . 9))))
      -1))

(defun che-work-context--residency-rank (value)
  "Return ordering rank for residency VALUE."
  (pcase value ('protected 0) ('partitioned 1) ('compactable 2) (_ 3)))

(defun che-work-context--fragment-less-p (left right)
  "Return non-nil when LEFT precedes RIGHT."
  (let ((la (che-work-context--authority-rank
             (che-context-fragment-authority left)))
        (ra (che-work-context--authority-rank
             (che-context-fragment-authority right)))
        (ls (che-work-context--scope-rank
             (che-context-fragment-scope left)))
        (rs (che-work-context--scope-rank
             (che-context-fragment-scope right)))
        (lr (che-work-context--residency-rank
             (che-context-fragment-residency left)))
        (rr (che-work-context--residency-rank
             (che-context-fragment-residency right)))
        (lp (or (che-context-fragment-priority left) 0))
        (rp (or (che-context-fragment-priority right) 0)))
    (cond ((/= la ra) (< la ra))
          ((/= ls rs) (< ls rs))
          ((/= lr rr) (< lr rr))
          ((/= lp rp) (> lp rp))
          (t (string< (che-context-fragment-id left)
                      (che-context-fragment-id right))))))

(defun che-work-context--fragment-deduplication-key
    (fragment session-id task-id)
  "Return FRAGMENT's scope-aware content identity.
SESSION-ID and TASK-ID normalize implicit scope owners without changing the
attributable fragment retained in the bundle."
  (prin1-to-string
   (list (che-context-fragment-scope fragment)
         (che-work-context--normalize-scope-id
          (che-context-fragment-scope fragment)
          (che-context-fragment-scope-id fragment)
          session-id task-id)
         (che-context-fragment-digest fragment))))

(cl-defun che-context-bundle-build
    (fragments &key session-id turn-id task-id task-lineage project-root
               target-path profile-id work-target-ids max-chars)
  "Build a deterministic scoped bundle from FRAGMENTS."
  (let ((context (list :session-id session-id :turn-id turn-id :task-id task-id
                       :task-lineage task-lineage :project-root project-root
                       :target-path target-path :profile-id profile-id
                       :work-target-ids work-target-ids))
        selected omitted diagnostics (used 0))
    (dolist (fragment fragments)
      (che-context-fragment-validate fragment)
      (cond
       ((not (eq (che-context-fragment-status fragment) 'active))
        (let ((item (list :id (che-context-fragment-id fragment)
                          :reason 'inactive)))
          (push item omitted)
          (push item diagnostics)))
       ((not (che-context-scope-matches-p
              (che-context-fragment-scope fragment)
              (che-context-fragment-scope-id fragment) context))
        (let ((item (list :id (che-context-fragment-id fragment)
                          :reason 'scope-mismatch)))
          (push item omitted)
          (push item diagnostics)))
       (t (push fragment selected))))
    (setq selected (sort selected #'che-work-context--fragment-less-p))
    (let ((seen (make-hash-table :test 'equal))
          unique)
      (dolist (fragment selected)
        (let* ((key (che-work-context--fragment-deduplication-key
                     fragment session-id task-id))
               (retained (gethash key seen)))
          (if retained
              (let ((item (list :id (che-context-fragment-id fragment)
                                :reason 'duplicate
                                :duplicate-of
                                (che-context-fragment-id retained))))
                (push item omitted)
                (push item diagnostics))
            (puthash key fragment seen)
            (push fragment unique))))
      (setq selected (nreverse unique)))
    (when max-chars
      (let (kept)
        (dolist (fragment selected)
          (let ((size (length (format "%s"
                                     (che-context-fragment-payload fragment)))))
            (if (or (eq (che-context-fragment-residency fragment) 'protected)
                    (<= (+ used size) max-chars))
                (progn
                  (setq used (+ used size))
                  (push fragment kept)
                  (push (list :id (che-context-fragment-id fragment)
                              :reason 'selected)
                        diagnostics))
              (let ((item (list :id (che-context-fragment-id fragment)
                                :reason 'budget)))
                (push item omitted)
                (push item diagnostics)))))
        (setq selected (nreverse kept))))
    (unless max-chars
      (setq used
            (apply #'+
                   (mapcar
                    (lambda (fragment)
                      (push (list :id (che-context-fragment-id fragment)
                                  :reason 'selected)
                            diagnostics)
                      (length (format "%s"
                                      (che-context-fragment-payload fragment))))
                    selected))))
    (when (and max-chars (> used max-chars))
      (push (list :reason 'protected-overflow
                  :measured-chars used :max-chars max-chars)
            diagnostics))
    (let ((bundle
           (che-context-bundle-create
            :session-id session-id :turn-id turn-id :task-id task-id
            :project-root project-root :target-path target-path
            :profile-id profile-id :work-target-ids work-target-ids
            :fragments selected :omitted (nreverse omitted)
            :measured-chars used :diagnostics (nreverse diagnostics)
            :digest (secure-hash
                     'sha256
                     (mapconcat #'che-context-fragment-digest selected "\n")))))
      (when (and session-id (fboundp 'che-event-publish))
        (che-event-publish
         (che-event-create
          :type 'context-bundle-built :session-id session-id :task-id task-id
          :source 'work-context
          :payload `((digest . ,(che-context-bundle-digest bundle))
                     (candidateCount . ,(length fragments))
                     (selectedCount . ,(length selected))
                     (omittedCount . ,(length omitted))
                     (measuredChars . ,used)))))
      bundle)))

(defun che-context-bundle-render (bundle)
  "Render BUNDLE at the provider serialization boundary."
  (mapconcat
   (lambda (fragment)
     (format "[%s; authority=%s; scope=%s; source=%s]\n%s"
             (che-context-fragment-kind fragment)
             (che-context-fragment-authority fragment)
             (che-context-fragment-scope fragment)
             (che-context-fragment-source-id fragment)
             (che-context-fragment-payload fragment)))
   (che-context-bundle-fragments bundle) "\n\n"))

(defun che-work-context--file (session-id)
  "Return the durable state path for SESSION-ID."
  (expand-file-name
   (concat (secure-hash 'sha256 (format "%s" session-id)) ".json")
   che-work-context-directory))

(defconst che-work-context--note-json-keys
  '(id key revision kind value display tags relatedIds sessionId taskId scope
    scopeId sourceKind sourceId confidence verification status createdAt
    updatedAt metadata)
  "Exact fields in one durable work note.")

(defconst che-work-context--state-json-keys '(sessionId notes)
  "Exact fields in one durable work-context document.")

(defun che-work-context--assert-json-keys (data expected label)
  "Require DATA to contain exactly EXPECTED field names for LABEL."
  (unless (and (proper-list-p data) (seq-every-p #'consp data))
    (signal 'che-work-context-invalid (list (format "invalid %s" label))))
  (let ((actual (mapcar (lambda (entry) (format "%s" (car entry))) data))
        (wanted (mapcar (lambda (key) (format "%s" key)) expected)))
    (unless (and (= (length actual) (length (delete-dups (copy-sequence actual))))
                 (equal (sort actual #'string-lessp)
                        (sort wanted #'string-lessp)))
      (signal 'che-work-context-invalid
              (list (format "invalid %s fields" label)))))
  data)

(defun che-work-context--note-to-json (note)
  "Return JSON-safe data for NOTE."
  `((id . ,(che-work-note-id note)) (key . ,(che-work-note-key note))
    (revision . ,(che-work-note-revision note))
    (kind . ,(symbol-name (che-work-note-kind note)))
    (value . ,(che-work-note-value note)) (display . ,(che-work-note-display note))
    (tags . ,(vconcat (or (che-work-note-tags note) nil)))
    (relatedIds . ,(vconcat (or (che-work-note-related-ids note) nil)))
    (sessionId . ,(che-work-note-session-id note))
    (taskId . ,(che-work-note-task-id note))
    (scope . ,(symbol-name (che-work-note-scope note)))
    (scopeId . ,(che-work-note-scope-id note))
    (sourceKind . ,(symbol-name (che-work-note-source-kind note)))
    (sourceId . ,(che-work-note-source-id note))
    (confidence . ,(che-work-note-confidence note))
    (verification . ,(che-work-note-verification note))
    (status . ,(symbol-name (che-work-note-status note)))
    (createdAt . ,(che-work-note-created-at note))
    (updatedAt . ,(che-work-note-updated-at note))
    (metadata . ,(che-work-note-metadata note))))

(defun che-work-context--note-from-json (data)
  "Decode and validate note DATA."
  (che-work-context--assert-json-keys
   data che-work-context--note-json-keys "work note")
  (che-work-note-validate
   (che-work-note-create-record
    :id (alist-get 'id data) :key (alist-get 'key data)
    :revision (alist-get 'revision data)
    :kind (che-work-context--symbol (alist-get 'kind data))
    :value (alist-get 'value data) :display (alist-get 'display data)
    :tags (mapcar #'che-work-context--symbol
                  (append (alist-get 'tags data) nil))
    :related-ids (append (alist-get 'relatedIds data) nil)
    :session-id (alist-get 'sessionId data) :task-id (alist-get 'taskId data)
    :scope (che-work-context--symbol (alist-get 'scope data))
    :scope-id (alist-get 'scopeId data)
    :source-kind (che-work-context--symbol (alist-get 'sourceKind data))
    :source-id (alist-get 'sourceId data)
    :confidence (alist-get 'confidence data)
    :verification (alist-get 'verification data)
    :status (che-work-context--symbol (alist-get 'status data))
    :created-at (alist-get 'createdAt data) :updated-at (alist-get 'updatedAt data)
    :metadata (alist-get 'metadata data))))

(defun che-work-context--scope-key (scope scope-id key)
  "Return the deterministic index key for SCOPE, SCOPE-ID and KEY."
  (prin1-to-string (list scope scope-id key)))

(defun che-work-context--index-add (table key id)
  "Add ID to KEY in index TABLE without duplication."
  (puthash key (cons id (delete id (gethash key table))) table))

(defun che-work-context--build-indexes (table)
  "Build bounded secondary indexes for note TABLE."
  (let ((scope-key (make-hash-table :test 'equal))
        (kind (make-hash-table :test 'eq))
        (tag (make-hash-table :test 'eq)))
    (maphash
     (lambda (id note)
       (when (eq (che-work-note-status note) 'active)
         (puthash
          (che-work-context--scope-key
           (che-work-note-scope note) (che-work-note-scope-id note)
           (che-work-note-key note))
          id scope-key)
         (che-work-context--index-add kind (che-work-note-kind note) id)
         (dolist (item (che-work-note-tags note))
           (che-work-context--index-add tag item id))))
     table)
    (list :scope-key scope-key :kind kind :tag tag)))

(defun che-work-note-validate (note)
  "Validate and return NOTE."
  (unless (che-work-note-p note)
    (signal 'che-work-context-invalid '("not a work note")))
  (unless (and (stringp (che-work-note-id note))
               (stringp (che-work-note-key note))
               (not (string-empty-p (che-work-note-key note)))
               (stringp (che-work-note-session-id note)))
    (signal 'che-work-context-invalid '("note identity missing")))
  (unless (and (integerp (che-work-note-revision note))
               (> (che-work-note-revision note) 0))
    (signal 'che-work-context-invalid '("invalid note revision")))
  (unless (memq (che-work-note-kind note) che-work-note-kinds)
    (signal 'che-work-context-invalid '("invalid note kind")))
  (unless (memq (che-work-note-status note) che-work-note-statuses)
    (signal 'che-work-context-invalid '("invalid note status")))
  (unless (memq (che-work-note-scope note) che-context-scopes)
    (signal 'che-work-context-invalid '("invalid note scope")))
  (unless (or (eq (che-work-note-scope note) 'global)
              (che-work-note-scope-id note))
    (signal 'che-work-context-invalid '("note scope identity missing")))
  (when (and (eq (che-work-note-scope note) 'session)
             (not (equal (che-work-note-scope-id note)
                         (che-work-note-session-id note))))
    (signal 'che-work-context-invalid '("session note scope mismatch")))
  (unless (memq (che-work-note-source-kind note)
                '(user agent runtime imported))
    (signal 'che-work-context-invalid '("invalid note source")))
  (unless (and (numberp (che-work-note-confidence note))
               (<= 0 (che-work-note-confidence note) 1))
    (signal 'che-work-context-invalid '("invalid note confidence")))
  (when (> (che-work-context--json-bytes (che-work-note-value note))
           che-work-context-max-value-bytes)
    (signal 'che-work-context-invalid '("note value too large")))
  (when (> (che-work-context--json-bytes (che-work-note-metadata note))
           che-work-context-max-metadata-bytes)
    (signal 'che-work-context-invalid '("note metadata too large")))
  (setf (che-work-note-tags note)
        (delete-dups
         (mapcar #'che-work-context--symbol
                 (or (che-work-note-tags note) nil))))
  note)

(defun che-work-context--load (session-id)
  "Return SESSION-ID's note table, loading it once."
  (or (gethash session-id che-work-context--stores)
      (let ((table (make-hash-table :test 'equal))
            (file (che-work-context--file session-id)))
        (when (file-exists-p file)
          (let ((data (json-parse-string
                       (with-temp-buffer
                         (insert-file-contents file) (buffer-string))
                       :object-type 'alist :array-type 'list
                       :null-object nil :false-object nil)))
            (che-work-context--assert-json-keys
             data che-work-context--state-json-keys "work-context document")
            (unless (equal session-id (alist-get 'sessionId data))
              (signal 'che-work-context-invalid
                      '("work-context session identity mismatch")))
            (dolist (item (alist-get 'notes data))
              (let ((note (che-work-context--note-from-json item)))
                (puthash (che-work-note-id note) note table)))))
        (puthash session-id table che-work-context--stores)
        (puthash session-id (che-work-context--build-indexes table)
                 che-work-context--indexes)
        table)))

(defun che-work-context--save (session-id table)
  "Atomically save SESSION-ID's note TABLE."
  (make-directory che-work-context-directory t)
  (let* ((file (che-work-context--file session-id))
         (temp (make-temp-file
                (expand-file-name ".work-context-" che-work-context-directory)))
         notes)
    (maphash (lambda (_id note) (push note notes)) table)
    (setq notes (sort notes (lambda (left right)
                              (string< (che-work-note-id left)
                                       (che-work-note-id right)))))
    (unwind-protect
        (progn
          (with-temp-file temp
            (insert (json-encode
                     `((sessionId . ,session-id)
                       (notes . ,(vconcat
                                  (mapcar #'che-work-context--note-to-json
                                          notes)))))))
          (rename-file temp file t))
      (when (file-exists-p temp) (delete-file temp))))
  (puthash session-id (che-work-context--build-indexes table)
           che-work-context--indexes))

(defun che-work-context--emit-note (note type)
  "Publish bounded lifecycle TYPE for NOTE."
  (when (fboundp 'che-event-publish)
    (let ((event (che-event-create
                  :type type :session-id (che-work-note-session-id note)
                  :task-id (che-work-note-task-id note) :source 'work-context
                  :payload `((id . ,(che-work-note-id note))
                             (key . ,(che-work-note-key note))
                             (revision . ,(che-work-note-revision note))
                             (kind . ,(che-work-note-kind note))
                             (status . ,(che-work-note-status note))))))
      (che-event-publish event))))

(defun che-work-context--revision-conflict (note)
  "Emit a bounded revision conflict for NOTE and signal it."
  (che-work-context--emit-note note 'work-note-conflict)
  (signal 'che-work-context-stale-revision
          (list (che-work-note-id note)
                (che-work-note-revision note))))

(cl-defun che-work-note-upsert
    (session-id key value &key expected-revision task-id (kind 'note) tags
                related-ids (scope 'session) scope-id (source-kind 'agent)
                source-id (confidence 0.5) verification display metadata)
  "Create or update KEY in SESSION-ID with optimistic revision control."
  (setq scope-id
        (che-work-context--normalize-scope-id scope scope-id session-id task-id))
  (let* ((table (che-work-context--load session-id))
         (indexes (or (gethash session-id che-work-context--indexes)
                      (che-work-context--build-indexes table)))
         (existing-id
          (gethash (che-work-context--scope-key scope scope-id key)
                   (plist-get indexes :scope-key)))
         (existing (and existing-id (gethash existing-id table))))
    (when (and existing
               (not (equal expected-revision
                           (che-work-note-revision existing))))
      (che-work-context--revision-conflict existing))
    (when (and (null existing) expected-revision)
      (signal 'che-work-context-stale-revision (list nil 0)))
    (when (and (null existing)
               (>= (hash-table-count table) che-work-context-max-notes))
      (signal 'che-work-context-invalid '("note limit reached")))
    (let* ((now (che-work-context--timestamp))
           (note (che-work-note-create-record
                  :id (if existing (che-work-note-id existing)
                        (format "work-note-%s-%06x" now (random #x1000000)))
                  :key key :revision (if existing (1+ expected-revision) 1)
                  :kind kind :value value :display display :tags tags
                  :related-ids related-ids :session-id session-id :task-id task-id
                  :scope scope :scope-id scope-id
                  :source-kind source-kind
                  :source-id (or source-id "agent:unknown")
                  :confidence confidence :verification verification :status 'active
                  :created-at (if existing (che-work-note-created-at existing) now)
                  :updated-at now :metadata metadata)))
      (che-work-note-validate note)
      (puthash (che-work-note-id note) note table)
      (che-work-context--save session-id table)
      (che-work-context--emit-note note
                                    (if existing 'work-note-updated
                                      'work-note-created))
      note)))

(cl-defun che-work-note-list (session-id &key task-id kind tag status context)
  "Return deterministically ordered notes matching filters."
  (let* ((table (che-work-context--load session-id))
         (indexes (or (gethash session-id che-work-context--indexes)
                      (che-work-context--build-indexes table)))
         (candidate-ids
          (cond
           ((and kind tag)
            (seq-intersection (gethash kind (plist-get indexes :kind))
                              (gethash tag (plist-get indexes :tag)) #'equal))
           (kind (copy-sequence (gethash kind (plist-get indexes :kind))))
           (tag (copy-sequence (gethash tag (plist-get indexes :tag))))
           (t (let (ids) (maphash (lambda (id _note) (push id ids)) table) ids))))
         notes)
    (dolist (id candidate-ids)
      (let ((note (gethash id table)))
       (when (and (or (null task-id) (equal task-id (che-work-note-task-id note)))
                  (or (null kind) (eq kind (che-work-note-kind note)))
                  (or (null tag) (member tag (che-work-note-tags note)))
                  (or (null status) (eq status (che-work-note-status note)))
                  (or (null context)
                      (che-context-scope-matches-p
                       (che-work-note-scope note)
                       (che-work-note-scope-id note) context)))
          (push note notes))))
    (sort notes (lambda (left right)
                  (let ((lu (che-work-note-updated-at left))
                        (ru (che-work-note-updated-at right)))
                    (if (/= lu ru) (> lu ru)
                      (string< (che-work-note-id left)
                               (che-work-note-id right))))))))

(defun che-work-note-get (session-id id)
  "Return note ID in SESSION-ID."
  (gethash id (che-work-context--load session-id)))

(defun che-work-note-set-status (session-id id expected-revision status)
  "Set note ID to STATUS when EXPECTED-REVISION matches."
  (unless (memq status che-work-note-statuses)
    (signal 'che-work-context-invalid '("invalid note status")))
  (let* ((table (che-work-context--load session-id))
         (note (gethash id table)))
    (unless note (signal 'che-work-context-invalid '("unknown note")))
    (unless (= expected-revision (che-work-note-revision note))
      (che-work-context--revision-conflict note))
    (setf (che-work-note-status note) status
          (che-work-note-revision note) (1+ expected-revision)
          (che-work-note-updated-at note) (che-work-context--timestamp))
    (che-work-context--save session-id table)
    (che-work-context--emit-note note
                                  (intern (format "work-note-%s" status)))
    note))

(defun che-work-note-resolve (session-id id expected-revision)
  "Resolve note ID in SESSION-ID at EXPECTED-REVISION."
  (che-work-note-set-status session-id id expected-revision 'resolved))

(cl-defun che-work-note-supersede
    (session-id id expected-revision key value
                &key kind tags related-ids source-kind source-id confidence
                verification display metadata)
  "Supersede note ID and create a distinct active replacement atomically."
  (let* ((table (che-work-context--load session-id))
         (old (gethash id table)))
    (unless old (signal 'che-work-context-invalid '("unknown note")))
    (unless (= expected-revision (che-work-note-revision old))
      (che-work-context--revision-conflict old))
    (when (>= (hash-table-count table) che-work-context-max-notes)
      (signal 'che-work-context-invalid '("note limit reached")))
    (let* ((now (che-work-context--timestamp))
           (replacement
            (che-work-note-create-record
             :id (format "work-note-%s-%06x" now (random #x1000000))
             :key key :revision 1 :kind (or kind (che-work-note-kind old))
             :value value :display display
             :tags (or tags (che-work-note-tags old))
             :related-ids (delete-dups
                           (cons id (append related-ids
                                            (che-work-note-related-ids old))))
             :session-id session-id :task-id (che-work-note-task-id old)
             :scope (che-work-note-scope old)
             :scope-id (che-work-note-scope-id old)
             :source-kind (or source-kind 'agent)
             :source-id (or source-id "agent:unknown")
             :confidence (or confidence (che-work-note-confidence old))
             :verification (or verification (che-work-note-verification old))
             :status 'active :created-at now :updated-at now :metadata metadata)))
      (che-work-note-validate replacement)
      (setf (che-work-note-status old) 'superseded
            (che-work-note-revision old) (1+ expected-revision)
            (che-work-note-updated-at old) now)
      (puthash (che-work-note-id replacement) replacement table)
      (che-work-context--save session-id table)
      (che-work-context--emit-note old 'work-note-superseded)
      (che-work-context--emit-note replacement 'work-note-created)
      replacement)))

(defun che-work-note-delete (session-id id expected-revision)
  "Delete note ID when EXPECTED-REVISION matches."
  (let* ((table (che-work-context--load session-id))
         (note (gethash id table)))
    (unless note (signal 'che-work-context-invalid '("unknown note")))
    (unless (= expected-revision (che-work-note-revision note))
      (che-work-context--revision-conflict note))
    (remhash id table)
    (che-work-context--save session-id table)
    (che-work-context--emit-note note 'work-note-deleted)
    t))

(defun che-work-note-fragments (session-id context)
  "Return active scoped note fragments for SESSION-ID and CONTEXT."
  (mapcar
   (lambda (note)
     (che-context-fragment-create
      :id (concat "fragment:" (che-work-note-id note))
      :kind 'working-note :authority 'agent :source-kind 'work-note
      :source-id (che-work-note-id note) :scope (che-work-note-scope note)
      :scope-id (che-work-note-scope-id note) :priority 50
      :residency (if (memq (che-work-note-kind note)
                            '(blocker decision constraint next-step))
                     'protected 'compactable)
      :budget-policy 'compact
      :payload (format "%s=%s%s"
                       (che-work-note-key note)
                       (or (che-work-note-display note)
                           (format "%s" (che-work-note-value note)))
                       (if (eq (che-work-note-kind note) 'hypothesis)
                           " [unverified]" ""))
      :status 'active :metadata `((revision . ,(che-work-note-revision note)))))
   (che-work-note-list session-id :status 'active :context context)))

(defun che-work-note-to-alist (note)
  "Return a bounded public projection of NOTE."
  `((id . ,(che-work-note-id note)) (key . ,(che-work-note-key note))
    (revision . ,(che-work-note-revision note))
    (kind . ,(symbol-name (che-work-note-kind note)))
    (value . ,(che-work-note-value note)) (display . ,(che-work-note-display note))
    (tags . ,(vconcat (mapcar #'symbol-name (or (che-work-note-tags note) nil))))
    (relatedIds . ,(vconcat (or (che-work-note-related-ids note) nil)))
    (sessionId . ,(che-work-note-session-id note))
    (taskId . ,(che-work-note-task-id note))
    (scope . ,(symbol-name (che-work-note-scope note)))
    (scopeId . ,(che-work-note-scope-id note))
    (sourceKind . ,(symbol-name (che-work-note-source-kind note)))
    (sourceId . ,(che-work-note-source-id note))
    (confidence . ,(che-work-note-confidence note))
    (verification . ,(che-work-note-verification note))
    (status . ,(symbol-name (che-work-note-status note)))
    (createdAt . ,(che-work-note-created-at note))
    (updatedAt . ,(che-work-note-updated-at note))))

(provide 'che-work-context)
;;; che-work-context.el ends here
