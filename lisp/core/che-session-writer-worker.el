;;; che-session-writer-worker.el --- Owned batch persistence worker -*- lexical-binding: t -*-

;; Copyright (C) 2026 che contributors
;; License: 1PL (One Public License) - https://license.pub/1pl/
;; Blocking input and filesystem operations below run only in an owned batch
;; process.  Merely loading this file never starts a worker or touches a store.

(require 'cl-lib)
(require 'json)
(require 'subr-x)
(require 'che-session)
(require 'che-session-restore-codec)

(defun che-session-writer-worker--keys (value keys)
  "Require VALUE to have exactly KEYS, including no duplicates."
  (unless (and (listp value) (= (length value) (length keys))
               (null (cl-set-exclusive-or (mapcar #'car value) keys)))
    (error "invalid object")))

(defun che-session-writer-worker--read ()
  "Read one bounded, data-only frame from the parent pipe."
  (let ((line (read-from-minibuffer "")))
    (when (> (string-bytes line) 4096) (error "oversized frame"))
    (json-parse-string line :object-type 'alist :array-type 'array
                       :null-object nil :false-object :json-false)))

(defun che-session-writer-worker--reply (token job kind seq &optional fields)
  "Emit a bounded reply for TOKEN, JOB, KIND and SEQ, with FIELDS."
  (let ((line (json-encode (append `((token . ,token) (jobId . ,job)
                                    (kind . ,kind) (seq . ,seq)) fields))))
    (when (> (string-bytes line) 4096) (error "oversized reply"))
    (princ line) (terpri)))

(defun che-session-writer-worker--directory (path)
  "Create private PATH when absent and reject symlink ownership."
  (when (file-symlink-p (directory-file-name path)) (error "symlink directory"))
  (unless (file-exists-p path)
    (che-session-writer-worker--mkdir path t)
    (set-file-modes path #o700))
  (unless (file-directory-p path) (error "invalid directory")))

(defun che-session-writer-worker--mkdir (path &optional parents)
  "Create PATH atomically with private modes; PARENTS allows ancestors."
  (let ((previous (default-file-modes)))
    (unwind-protect
        (progn (set-default-file-modes #o700) (make-directory path parents))
      (set-default-file-modes previous))))

(defun che-session-writer-worker--file (path)
  "Reject a symlink or nonregular existing PATH."
  (when (or (file-symlink-p path)
            (and (file-exists-p path) (not (file-regular-p path))))
    (error "invalid file"))
  path)

(defun che-session-writer-worker--bytes (file &optional start end)
  "Read bounded range START through END of FILE as exact bytes."
  (with-temp-buffer
    (set-buffer-multibyte nil)
    (insert-file-contents-literally (che-session-writer-worker--file file) nil start end)
    (buffer-string)))

(defun che-session-writer-worker--observe (file)
  "Observe FILE size, identity, timestamp and a bounded tail digest."
  (che-session-writer-worker--file file)
  (if-let* ((attrs (file-attributes file)))
      (let ((size (file-attribute-size attrs)))
        `((size . ,size) (inode . ,(format "%s" (file-attribute-inode-number attrs)))
          (modified . ,(format "%S" (file-attribute-modification-time attrs)))
          (tail . ,(secure-hash 'sha256
                               (che-session-writer-worker--bytes file (max 0 (- size 8192)) size)))))
    nil))

(defun che-session-writer-worker--atomic (file bytes)
  "Atomically write private BYTES to FILE in this worker."
  (che-session-writer-worker--file file)
  (let ((temporary (make-temp-file (expand-file-name ".write-" (file-name-directory file))))
        (coding-system-for-write 'binary) (write-region-inhibit-fsync nil))
    (unwind-protect
        (progn
          (set-file-modes temporary #o600)
          (write-region bytes nil temporary nil 'silent)
          (rename-file temporary file t))
      (when (file-exists-p temporary) (delete-file temporary)))))

(defun che-session-writer-worker--receipt (lease owner job)
  "Store the single OWNER/JOB receipt privately below LEASE."
  (let* ((value (append owner `((job . ,job))))
         (digest (secure-hash 'sha256 (encode-coding-string (json-encode value) 'utf-8-unix))))
    (che-session-writer-worker--atomic
     (expand-file-name "receipt.json" lease)
     (encode-coding-string (json-encode (append value `((digest . ,digest)))) 'utf-8-unix))))

(defun che-session-writer-worker--text (bytes)
  "Decode exact UTF-8 BYTES, refusing raw byte characters."
  (let ((text (decode-coding-string bytes 'utf-8-unix)))
    (unless (and (equal bytes (encode-coding-string text 'utf-8-unix))
                 (not (string-match-p (concat "[" (string #x110000) "-" (string #x3fffff) "]") text)))
      (error "invalid UTF-8"))
    text))

(defun che-session-writer-worker--records (bytes session-id replace existing)
  "Validate journal BYTES one bounded record at a time before any write."
  (unless (and (> (length bytes) 0) (= (aref bytes (1- (length bytes))) ?\n))
    (error "incomplete records"))
  (let ((headers 0) (records 0) (offset 0))
    (while (< offset (length bytes))
      (let ((end (string-match "\n" bytes offset)))
        (unless (and end (< offset end) (<= (- end offset) (* 8 1024 1024)))
          (error "invalid journal record size"))
        (let* ((text (che-session-writer-worker--text (substring bytes offset end)))
               (record (json-parse-string text :object-type 'alist :array-type 'array
                                          :null-object nil :false-object :json-false))
               (type (alist-get 'type record)))
          (che-session-restore-codec-check-json-keys text)
          (pcase type
            ("header"
             (che-session--assert-json-keys record che-session--header-json-keys "Session header")
             (unless (and (= headers 0) (= records 0) (equal (alist-get 'id record) session-id)
                          (or replace (not existing))) (error "foreign header"))
             (cl-incf headers))
            ("state" (che-session--assert-json-keys record che-session--state-json-keys "Session state"))
            ("state-delta"
             (unless (and existing (not replace)) (error "delta requires an existing journal"))
             (che-session--assert-json-keys
              record (append che-session--state-json-keys '(baseRevision metadataReuse metadataPatches metadataOrder))
              "Session incremental state")
             (unless (and (integerp (alist-get 'baseRevision record))
                          (> (alist-get 'baseRevision record) 0)
                          (vectorp (alist-get 'metadataReuse record))
                          (vectorp (alist-get 'metadataPatches record))
                          (vectorp (alist-get 'metadataOrder record))
                          (seq-every-p #'stringp (alist-get 'metadataReuse record))
                          (seq-every-p #'stringp (alist-get 'metadataOrder record)))
               (error "invalid delta members")))
            ("message" (che-session--assert-json-keys record che-session--message-json-keys "Session message"))
            (_ (error "unknown record")))
          (cl-incf records))
        (setq offset (1+ end))))
    (when (and (or replace (not existing)) (/= headers 1)) (error "missing header"))))

(defun che-session-writer-worker--digest-p (value)
  "Return non-nil for canonical SHA-256 VALUE."
  (and (stringp value) (string-match-p "\\`[0-9a-f]\\{64\\}\\'" value)))

(defun che-session-writer-worker--result-path (root session-id digest)
  "Derive a private payload path from ROOT, SESSION-ID and DIGEST."
  (unless (che-session-writer-worker--digest-p digest) (error "invalid digest"))
  (let* ((parent (expand-file-name "results/" root))
         (directory (expand-file-name session-id parent)))
    (che-session-writer-worker--directory parent)
    (che-session-writer-worker--directory directory)
    (che-session-writer-worker--file (expand-file-name digest directory))))

(defun che-session-writer-worker--resolve (bytes root session-id run-id limit)
  "Resolve ordered descriptors in BYTES under ROOT with exact ownership."
  (let ((refs (json-parse-string (che-session-writer-worker--text bytes)
                                 :object-type 'alist :array-type 'array :null-object nil))
        (total 0) results)
    (unless (vectorp refs) (error "invalid reference sequence"))
    (seq-doseq (ref refs)
      (if (null ref)
          (push nil results)
        (che-session-writer-worker--keys ref '(sessionId runId sha256 bytes))
        (let ((digest (alist-get 'sha256 ref)) (size (alist-get 'bytes ref)))
          (unless (and (equal (alist-get 'sessionId ref) session-id)
                       (equal (alist-get 'runId ref) run-id)
                       (che-session-writer-worker--digest-p digest)
                       (integerp size) (>= size 0) (<= (cl-incf total size) limit))
            (error "invalid reference"))
          (let* ((path (che-session-writer-worker--result-path root session-id digest))
                 (attrs (file-attributes path)))
            (unless (and attrs (= (file-attribute-size attrs) size)) (error "missing result"))
            (let ((payload (che-session-writer-worker--bytes path)))
              (unless (equal (secure-hash 'sha256 payload) digest) (error "changed result"))
              (push (che-session-writer-worker--text payload) results))))))
    (let ((output (encode-coding-string (json-encode (vconcat (nreverse results))) 'utf-8-unix)))
      (when (> (length output) limit) (error "excessive result output"))
      output)))

(defconst che-session-writer-worker-summary-limit 8192
  "Maximum bytes one bounded journal admission summary may occupy.")

(defconst che-session-writer-worker-context-key "sessionStoreContext"
  "Committed journal metadata key holding a Session's storage context.")

(define-error 'che-session-writer-worker-journal-error
  "Invalid Session journal" 'error)

(defconst che-session-writer-worker-context-fields
  '(revision runId taskId profileId capabilitySnapshotId observer)
  "Closed committed storage context fields one journal state record may carry.")

(defconst che-session-writer-worker-observers '("running" "pause" "hold" "stop")
  "Closed observer interruptions a committed storage context may record.")

(defun che-session-writer-worker--field (record name)
  "Return field NAME of JSON RECORD, accepting symbol or string keys."
  (and (listp record)
       (cdr (or (assq name record) (assoc (symbol-name name) record)))))

(defun che-session-writer-worker--refuse (reason)
  "Signal the closed journal refusal REASON without exposing a private path."
  (signal 'che-session-writer-worker-journal-error (list reason)))

(defun che-session-writer-worker--committed-context (record)
  "Return the closed committed storage context RECORD records, or nil.

Every value is read back from the committed record.  Unknown fields and
malformed values make the whole context unusable rather than partially trusted.
"
  (let* ((metadata (che-session-writer-worker--field record 'metadata))
         (context (and (listp metadata)
                       (che-session-writer-worker--field
                        metadata (intern che-session-writer-worker-context-key)))))
    (when context
      (unless (and (listp context) (proper-list-p context))
        (che-session-writer-worker--refuse "invalid committed context"))
      (dolist (pair context)
        (unless (consp pair)
          (che-session-writer-worker--refuse "invalid committed context"))
        (let ((key (car pair)) (value (cdr pair)))
          (cond
           ((eq key 'revision)
            (unless (and (integerp value) (<= 0 value))
              (che-session-writer-worker--refuse "invalid committed revision")))
           ((memq key '(runId taskId profileId capabilitySnapshotId))
            (unless (and (stringp value) (< 0 (length value) 257))
              (che-session-writer-worker--refuse "invalid committed identity")))
           ((eq key 'observer)
            (unless (member value che-session-writer-worker-observers)
              (che-session-writer-worker--refuse "invalid committed observer")))
           (t (che-session-writer-worker--refuse "unknown committed context field")))))
      (unless (assq 'revision context)
        (che-session-writer-worker--refuse "context records no revision"))
      context)))

(defun che-session-writer-worker--context-json (context)
  "Return CONTEXT as a bounded JSON-ready object of the closed field names."
  (when context
    (mapcar (lambda (name)
              (cons (symbol-name name)
                    (che-session-writer-worker--field context name)))
            che-session-writer-worker-context-fields)))

(defun che-session-writer-worker--context-wanted (want observed)
  "Return non-nil when every field WANT names equals OBSERVED's value."
  (let ((ok t))
    (dolist (name che-session-writer-worker-context-fields)
      (let ((wanted (che-session-writer-worker--field want name)))
        (when (and wanted
                   (not (equal wanted (che-session-writer-worker--field observed name))))
          (setq ok nil))))
    ok))

(defun che-session-writer-worker--captured-p (captured)
  "Return non-nil when CAPTURED is exactly one closed captured baseline.

The request schema is closed: sha256, bytes, revision and context, and nothing
else.  Identity is required, not optional: the context must name the Run the
baseline was captured under.  A request that is merely well shaped is not a
captured baseline."
  (and (listp captured) (proper-list-p captured)
       (null (cl-set-difference (mapcar #'car captured)
                                '(sha256 bytes revision context)))
       (let ((sha (che-session-writer-worker--field captured 'sha256))
             (size (che-session-writer-worker--field captured 'bytes))
             (revision (che-session-writer-worker--field captured 'revision))
             (context (che-session-writer-worker--field captured 'context)))
         (and (che-session-writer-worker--digest-p sha)
              (integerp size) (<= 0 size)
              (integerp revision) (<= 0 revision)
              (listp context) (proper-list-p context)
              (let ((run (che-session-writer-worker--field context 'runId)))
                (and (stringp run) (< 0 (length run) 257)))
              (cl-every
               (lambda (pair)
                 (and (consp pair)
                      (memq (car pair)
                            '(runId taskId profileId capabilitySnapshotId observer))
                      (pcase (car pair)
                        ((or 'taskId 'profileId 'capabilitySnapshotId)
                         (let ((value (cdr pair)))
                           (or (null value)
                               (and (stringp value) (< 0 (length value) 257)))))
                        ('observer (or (null (cdr pair))
                                       (member (cdr pair) che-session-writer-worker-observers)))
                        (_ t))))
               context)))))

(defun che-session-writer-worker--read-stable-attributes (attributes)
  "Select identity and change attributes, excluding read-updated access time."
  (when attributes
    (mapcar (lambda (accessor) (funcall accessor attributes))
            '(file-attribute-type file-attribute-link-number
              file-attribute-user-id file-attribute-group-id
              file-attribute-modification-time file-attribute-status-change-time
              file-attribute-size file-attribute-modes
              file-attribute-inode-number file-attribute-device-number))))

(defun che-session-writer-worker--memory-check (limit &optional allocation)
  "Require valid local worker RSS plus ALLOCATION to fit positive LIMIT."
  (let* ((default-directory "/")
         (rss (alist-get 'rss (process-attributes (emacs-pid)))))
    (unless (and (integerp limit) (> limit 0)
                 (numberp rss) (> rss 0)
                 (integerp (or allocation 0)) (>= (or allocation 0) 0)
                 (<= (+ (* 1024 rss) (or allocation 0)) limit))
      (error "Worker memory admission refused"))))

(defun che-session-writer-worker--read-references (records root session-id memory-limit)
  "Resolve RECORDS' ordered result descriptors without creating paths under ROOT."
  (let ((total 0) output)
    (cl-labels
        ((walk (value run)
           (cond
            ((hash-table-p value)
             (let ((owner (or (gethash "runId" value) run)))
               (maphash
                (lambda (key item)
                  (if (equal key "toolResults")
                      (progn
                        (unless (vectorp item) (error "Invalid result reference list"))
                        (seq-doseq (ref item)
                          (when ref
                            (unless (and (hash-table-p ref) (= (hash-table-count ref) 4)
                                         (cl-every (lambda (name) (gethash name ref))
                                                   '("sessionId" "runId" "sha256" "bytes"))
                                         (equal (gethash "sessionId" ref) session-id)
                                         (stringp owner) (equal (gethash "runId" ref) owner))
                              (error "Foreign result reference"))
                            (let* ((sha (gethash "sha256" ref)) (size (gethash "bytes" ref))
                                   (parent (expand-file-name "results/" root))
                                   (directory (expand-file-name session-id parent)))
                              (unless (and (che-session-writer-worker--digest-p sha)
                                           (integerp size) (<= 0 size)
                                           (<= (cl-incf total size) (* 64 1024 1024))
                                           (not (file-symlink-p (directory-file-name parent)))
                                           (not (file-symlink-p (directory-file-name directory))))
                                (error "Invalid result reference"))
                              (let* ((path (che-session-writer-worker--file
                                            (expand-file-name sha directory)))
                                     (attrs (file-attributes path)))
                                (unless (and attrs (= (file-attribute-size attrs) size))
                                  (error "Missing result reference"))
                                (che-session-writer-worker--memory-check memory-limit size)
                                (let ((bytes (che-session-writer-worker--bytes path)))
                                  (unless (and (= (length bytes) size)
                                               (equal (secure-hash 'sha256 bytes) sha)
                                               (equal (che-session-writer-worker--read-stable-attributes attrs)
                                                      (che-session-writer-worker--read-stable-attributes
                                                       (file-attributes path))))
                                    (error "Changed result reference"))
                                  (let ((record (make-hash-table :test #'equal)))
                                    (puthash "type" "resolved-result" record)
                                    (puthash "descriptor" ref record)
                                    (puthash "content" (che-session-writer-worker--text bytes) record)
                                    (push record output))))))))
                    (walk item owner))) value)))
            ((vectorp value) (seq-doseq (item value) (walk item run))))))
      (dolist (record records) (walk record nil)))
    (cons (nreverse output) total)))

(defun che-session-writer-worker--timestamp-p (value)
  "Return non-nil for an exact serialized calendar timestamp VALUE."
  (and (stringp value)
       (string-match-p "\\`[0-9]\\{4\\}-[0-9]\\{2\\}-[0-9]\\{2\\}T[0-9]\\{2\\}:[0-9]\\{2\\}:[0-9]\\{2\\}\\'" value)
       (let ((time (che-session--parse-timestamp value)))
         (and time (equal value (format-time-string "%Y-%m-%dT%H:%M:%S" time))))))

(defun che-session-writer-worker--optional-id-p (value)
  "Return non-nil for null or a nonempty identity VALUE."
  (or (null value) (and (stringp value) (> (length value) 0))))

(defun che-session-writer-worker--state-values (raw)
  "Validate current state RAW values without normalizing or dropping JSON."
  (unless (and (stringp (gethash "name" raw))
               (che-session-writer-worker--timestamp-p (gethash "updatedAt" raw))
               (let ((model (gethash "modelId" raw)))
                 (and (stringp model) (> (length model) 0) (not (equal model "nil"))))
               (let ((name (gethash "modelName" raw)))
                 (or (null name) (stringp name)))
               (let ((branch (gethash "branchId" raw)))
                 (and (stringp branch) (> (length branch) 0)))
               (cl-every (lambda (key)
                           (che-session-writer-worker--optional-id-p (gethash key raw)))
                         '("parentSessionId" "leafMessageId"))
               (let ((summaries (gethash "summaries" raw)))
                 (or (null summaries) (vectorp summaries)))
               (let ((metadata (gethash "metadata" raw)))
                 (or (null metadata) (hash-table-p metadata)))
               (let ((config (gethash "toolConfig" raw)))
                 (or (null config) (hash-table-p config))))
    (error "Invalid state values"))
  (che-session--approval-mode-from-wire (gethash "approvalMode" raw))
  (let ((config (gethash "toolConfig" raw)))
    (when config
      (maphash (lambda (key _value)
                 (unless (assoc key che-session--tool-config-key-map)
                   (error "Invalid state tool configuration key"))) config))))

(defun che-session-writer-worker--journal-read (journal payload session-id limit memory-limit)
  "Validate JOURNAL and emit one full owned projection within source LIMIT."
  (let (captured digest context revision previous last-header last-state messages
                 records encoded reason (chain "increasing")
                 (total 0) (headers 0) (states 0) (message-count 0) (unrecorded 0)
                 (logical-bytes 0) (reference-bytes 0) (reference-count 0)
                 (ids (make-hash-table :test #'equal)))
    (condition-case nil
        (progn
          (setq captured (json-parse-string (che-session-writer-worker--text payload)
                                           :object-type 'alist :array-type 'array :null-object nil))
          (che-session-writer-worker--file journal)
          (let* ((attrs (file-attributes journal))
                 (size (and attrs (file-attribute-size attrs))))
            (unless (and (integerp size) (<= 1 size limit)) (error "Source quota"))
            (che-session-writer-worker--memory-check memory-limit (+ size (* 256 1024 1024)))
            (with-temp-buffer
              (set-buffer-multibyte nil)
              (insert-file-contents-literally journal)
              (che-session-writer-worker--memory-check memory-limit)
              (unless (and (= size (buffer-size)) (eq (char-before (point-max)) ?\n))
                (error "Torn or changed journal"))
              (setq total size digest (secure-hash 'sha256 (current-buffer)))
              (goto-char (point-min))
              (while (< (point) (point-max))
                (when (= (% (+ headers states message-count) 64) 0)
                  (che-session-writer-worker--memory-check memory-limit))
                (let* ((begin (point))
                       (end (progn (search-forward "\n") (1- (point)))))
                  (unless (<= 1 (- end begin) (* 8 1024 1024)) (error "Record quota"))
                  (let* ((text (che-session-writer-worker--text
                                (buffer-substring-no-properties begin end)))
                         (raw (json-parse-string text
                               :object-type 'hash-table :array-type 'array
                               :null-object nil :false-object :json-false))
                         ;; Native hash parsing collapses duplicates. Validate their
                         ;; raw membership before decoded records can be trusted.
                         (_keys (che-session-restore-codec-check-json-keys text))
                         (record (che-session--decoded-json-value raw))
                         (kind (and (hash-table-p raw) (gethash "type" raw))))
                    (when (equal kind "state-delta")
                      (setq raw (che-session--expand-state-delta raw last-state)
                            record nil kind "state")
                      ;; Keep reused large values in their already parsed JSON form.
                      ;; Historical validation needs the closed root schema and
                      ;; small storage context, not another recursive normalization.
                      (maphash (lambda (key value)
                                 (push (cons (intern key)
                                             (unless (equal key "metadata") value)) record)) raw)
                      (let* ((metadata (gethash "metadata" raw))
                             (context (and (hash-table-p metadata)
                                           (gethash che-session-writer-worker-context-key metadata))))
                        (setcdr (assq 'metadata record)
                                (and context (list (cons (intern che-session-writer-worker-context-key)
                                                        (che-session--decoded-json-value context)))))))
                    (unless (or last-header (equal kind "header")) (error "Missing header"))
                    (pcase kind
                      ("header"
                       (che-session--assert-json-keys record che-session--header-json-keys "header")
                       (unless (and (= headers 0) (equal (gethash "id" raw) session-id))
                         (error "Foreign or repeated header"))
                       (unless (che-session-writer-worker--timestamp-p (gethash "createdAt" raw))
                         (error "Invalid header timestamp"))
                       (setq headers 1 last-header raw))
                      ("state"
                       (che-session--assert-json-keys record che-session--state-json-keys "state")
                       (che-session-writer-worker--state-values raw)
                       (cl-incf states)
                       (setq last-state raw)
                       (let* ((observed (che-session-writer-worker--committed-context record))
                              (value (and observed (alist-get 'revision observed))))
                         (if (null observed) (cl-incf unrecorded)
                           (when (and previous (<= value previous)) (setq chain "non-monotone"))
                           (setq previous value revision value context observed))))
                      ("message"
                       (che-session--assert-json-keys record che-session--message-json-keys "message")
                       (let ((id (gethash "id" raw)))
                         (unless (and (stringp id) (> (length id) 0) (not (gethash id ids)))
                           (error "Invalid message identity"))
                         (puthash id t ids))
                       (unless (and (che-session-writer-worker--timestamp-p (gethash "timestamp" raw))
                                    (che-session-writer-worker--optional-id-p (gethash "parentId" raw))
                                    (let ((branches (gethash "branchIds" raw)))
                                      (or (null branches)
                                          (and (vectorp branches)
                                               (seq-every-p (lambda (id) (and (stringp id) (> (length id) 0))) branches)))))
                         (error "Invalid message values"))
                       (che-message--deserialize record)
                       (when (> (cl-incf message-count) 100000) (error "Message quota"))
                       (push raw messages))
                      (_ (error "Unknown record")))))))
            (unless (and last-state (equal (che-session-writer-worker--read-stable-attributes attrs)
                                                      (che-session-writer-worker--read-stable-attributes
                                                       (file-attributes journal))))
              (error "Changed or incomplete journal")))
          (when (> unrecorded 0) (setq chain "unrecorded"))
          (unless (equal chain "increasing")
            (setq reason (if (> unrecorded 0)
                             "journal predates the durable revision contract"
                           "journal revision chain is not strictly increasing"))
            (error "Unrecorded or unordered revisions"))
          (setq records (append (list last-header last-state) (nreverse messages))))
      (error (setq reason (or reason "Invalid or excessive journal") records nil)))
    (let ((status
           (cond
            (reason "refused")
            ((not (che-session-writer-worker--captured-p captured)) "unknown")
            ((or (not (equal digest (alist-get 'sha256 captured)))
                 (/= total (alist-get 'bytes captured)))
             (setq reason "captured expectation does not match the committed bytes")
             "conflict")
            ((/= revision (alist-get 'revision captured))
             (setq reason "captured revision does not match the committed journal")
             "conflict")
            ((not (che-session-writer-worker--context-wanted (alist-get 'context captured) context))
             (setq reason "captured context does not match the committed journal")
             "conflict")
            (t "complete")))
          projection-hash)
      (when (equal status "complete")
        (condition-case nil
            (progn
              (che-session-writer-worker--memory-check memory-limit)
              (let ((refs (che-session-writer-worker--read-references
                           records (file-name-directory journal) session-id memory-limit)))
                (setq reference-count (length (car refs)) reference-bytes (cdr refs)
                      records (append records (car refs))))
              (with-temp-buffer
                (set-buffer-multibyte nil)
                (dolist (record records)
                  (let ((bytes (encode-coding-string (concat (json-encode record) "\n") 'utf-8-unix)))
                    (when (> (+ (buffer-size) (length bytes)) (* 64 1024 1024))
                      (error "Logical projection quota"))
                    (insert bytes)))
                (setq logical-bytes (buffer-size) projection-hash (secure-hash 'sha256 (current-buffer))))
              (che-session-writer-worker--memory-check memory-limit)
              (setq encoded (che-session-restore-codec-encode records))
              (che-session-writer-worker--memory-check memory-limit))
          (error (setq status "refused" reason "Invalid or excessive restoration" encoded nil))))
      (let ((packets (plist-get encoded :packets)))
        (list :packets packets
              :manifest
              `((status . ,status) (reason . ,reason) (chain . ,chain)
                (sha256 . ,digest) (bytes . ,total) (revision . ,revision)
                (context . ,(che-session-writer-worker--context-json context))
                (records . ((header . ,headers) (state . ,states) (message . ,message-count)
                            (unrecorded . ,unrecorded)))
                (projectionBytes . ,logical-bytes) (projectionSha256 . ,projection-hash)
                (resultCount . ,reference-count) (resultBytes . ,reference-bytes)
                (projectionRecordCount . ,(if encoded (length records) 0))
                (wireBytes . ,(or (plist-get encoded :bytes) 0))
                (packetCount . ,(or (plist-get encoded :packet-count) 0))
                (wireSha256 . ,(and encoded (secure-hash 'sha256 (apply #'concat packets))))
                (packetChain . ,(plist-get encoded :chain))))))))

(defun che-session-writer-worker-run (root session-id token runtime limit read-source-limit read-memory-limit)
  "Serve the registered ROOT/SESSION-ID owner TOKEN/RUNTIME with LIMIT bytes."
  (let* ((root (file-name-as-directory (expand-file-name root)))
         (journal (expand-file-name (concat session-id ".jsonl") root))
         (leases (expand-file-name ".writers/" root))
         (lease (expand-file-name session-id leases))
         (owner `((sessionId . ,session-id) (runtimeId . ,runtime) (token . ,token) (pid . ,(emacs-pid))))
         (buffer (generate-new-buffer " *Session write input*"))
         (write-region-inhibit-fsync nil)
         (claimed nil) (current nil) (sequence -1) (last-ordinal 0) output restoration (output-position 0))
    (condition-case nil
        (progn
          (unless (and (file-name-absolute-p root)
                       (string-match-p "\\`[A-Za-z0-9_-]+\\'" session-id)
                       (<= (length token) 256) (> limit 0)
                       (integerp read-source-limit) (<= 1 read-source-limit (* 4 1024 1024 1024))
                       (integerp read-memory-limit) (> read-memory-limit 0)) (error "invalid owner"))
          (che-session-writer-worker--directory root)
          (setq root (file-name-as-directory (file-truename root))
                journal (expand-file-name (concat session-id ".jsonl") root)
                leases (expand-file-name ".writers/" root)
                lease (expand-file-name session-id leases))
          (che-session-writer-worker--file journal)
          (che-session-writer-worker--directory leases)
          ;; Atomic directory creation is the exclusive claim.  Never steal it.
          (che-session-writer-worker--mkdir lease)
          (setq claimed t)
          (set-file-modes lease #o700)
          (che-session-writer-worker--receipt lease owner nil)
          (with-current-buffer buffer (set-buffer-multibyte nil))
          (che-session-writer-worker--reply token nil "hello" -1)
          (while t
            (let* ((frame (che-session-writer-worker--read))
                   (op (alist-get 'op frame)) (id (alist-get 'jobId frame))
                   (seq (alist-get 'seq frame)))
              (unless (equal (alist-get 'token frame) token) (error "foreign token"))
              (cond
               ((and (equal op "close") (null current))
                (che-session-writer-worker--keys frame '(op token jobId seq))
                (unless (and (null id) (eq seq -1)) (error "invalid close"))
                (delete-file (expand-file-name "receipt.json" lease))
                (delete-directory lease)
                (setq claimed nil)
                (che-session-writer-worker--reply token nil "closed" -1)
                (kill-buffer buffer) (kill-emacs 0))
               ((and (equal op "begin") (null current))
                (che-session-writer-worker--keys frame '(op token jobId seq kind bytes sha256 runId))
                (unless (and (stringp id) (<= (length id) 256)
                             (string-match (concat "\\`" (regexp-quote token) "\\.\\([1-9][0-9]*\\)\\'") id)
                             (> (string-to-number (match-string 1 id)) last-ordinal)
                             (eq seq 0) (member (alist-get 'kind frame)
                                               '("append-jsonl" "replace-jsonl" "put-result"
                                                 "resolve-results" "read-journal"))
                             (integerp (alist-get 'bytes frame))
                             (<= 0 (alist-get 'bytes frame) limit)
                             (che-session-writer-worker--digest-p (alist-get 'sha256 frame)))
                  (error "invalid begin"))
                (setq last-ordinal (string-to-number (car (last (split-string id "\\.")))))
                (when (member (alist-get 'kind frame) '("put-result" "resolve-results"))
                  (unless (and (stringp (alist-get 'runId frame))
                               (< 0 (length (alist-get 'runId frame)) 257)) (error "missing Run")))
                (setq current (append frame `((before . ,(che-session-writer-worker--observe journal))))
                      sequence 1 output nil restoration nil output-position 0)
                (with-current-buffer buffer (erase-buffer))
                (che-session-writer-worker--receipt lease owner (append current '((status . "received"))))
                (che-session-writer-worker--reply token id "begun" 0))
               ((and current (equal id (alist-get 'jobId current)) (integerp seq) (= seq sequence))
                (pcase op
                  ("chunk"
                   (che-session-writer-worker--keys frame '(op token jobId seq data))
                   (when output (error "unexpected input"))
                   (let ((bytes (base64-decode-string (alist-get 'data frame))))
                     (unless (and (<= (length bytes) 2048)
                                  (<= (+ (with-current-buffer buffer (buffer-size)) (length bytes))
                                      (alist-get 'bytes current))) (error "excessive chunk"))
                     (with-current-buffer buffer (goto-char (point-max)) (insert bytes)))
                   (che-session-writer-worker--reply token id "credit" seq))
                  ("commit"
                   (che-session-writer-worker--keys frame '(op token jobId seq))
                   (when output (error "duplicate commit"))
                   (let* ((bytes (with-current-buffer buffer (buffer-string)))
                          (kind (alist-get 'kind current))
                          (digest (alist-get 'sha256 current)))
                     (unless (and (= (length bytes) (alist-get 'bytes current))
                                  (equal (secure-hash 'sha256 bytes) digest)) (error "input mismatch"))
                     (cond
                      ((member kind '("append-jsonl" "replace-jsonl"))
                       (unless (equal (alist-get 'before current) (che-session-writer-worker--observe journal))
                         (error "journal conflict"))
                       (che-session-writer-worker--records bytes session-id (equal kind "replace-jsonl")
                                                          (let ((attrs (file-attributes journal)))
                                                            (and attrs (> (file-attribute-size attrs) 0))))
                       (if (equal kind "replace-jsonl")
                           (che-session-writer-worker--atomic journal bytes)
                         (when (and (file-exists-p journal) (> (file-attribute-size (file-attributes journal)) 0)
                                    (not (equal (che-session-writer-worker--bytes
                                                 journal (1- (file-attribute-size (file-attributes journal)))) "\n")))
                           (let ((coding-system-for-write 'binary)) (write-region "\n" nil journal 'append 'silent)))
                         (let ((coding-system-for-write 'binary) (old-mode (default-file-modes)))
                           (unwind-protect
                               (progn (set-default-file-modes #o600) (write-region bytes nil journal 'append 'silent))
                             (set-default-file-modes old-mode)))))
                      ((equal kind "put-result")
                       (che-session-writer-worker--text bytes)
                       (let ((file (che-session-writer-worker--result-path root session-id digest)))
                         (if (file-exists-p file)
                             (unless (and (= (file-attribute-size (file-attributes file)) (length bytes))
                                          (equal (secure-hash 'sha256 (che-session-writer-worker--bytes file)) digest))
                               (error "changed existing result"))
                           (che-session-writer-worker--atomic file bytes))))
                      ((equal kind "resolve-results")
                       (setq output (che-session-writer-worker--resolve bytes root session-id
                                                                       (alist-get 'runId current) limit)))
                      ((equal kind "read-journal")
                       (setq restoration (che-session-writer-worker--journal-read
                                          journal bytes session-id read-source-limit read-memory-limit)
                             output (plist-get restoration :packets))))
                     (che-session-writer-worker--receipt lease owner (append current '((status . "committed"))))
                     (if restoration
                         (che-session-writer-worker--reply token id "restore-ready" seq
                                                          `((manifest . ,(plist-get restoration :manifest))))
                       (if output
                         (che-session-writer-worker--reply token id "result-ready" seq
                                                          `((bytes . ,(length output))
                                                            (sha256 . ,(secure-hash 'sha256 output))))
                       (che-session-writer-worker--reply token id "committed" seq)
                       (setq current nil)))))
                  ("pull"
                   (che-session-writer-worker--keys frame '(op token jobId seq))
                   (unless (or output restoration) (error "unexpected read"))
                   (if restoration
                       (if (null output)
                           (progn (che-session-writer-worker--reply token id "read-complete" seq)
                                  (setq current nil restoration nil))
                         (che-session-writer-worker--reply
                          token id "data" seq `((data . ,(base64-encode-string (pop output) t)))))
                     (if (= output-position (length output))
                       (progn (che-session-writer-worker--reply token id "read-complete" seq) (setq current nil))
                     (let ((end (min (length output) (+ output-position 2048))))
                       (che-session-writer-worker--reply token id "data" seq
                                                        `((data . ,(base64-encode-string
                                                                    (substring output output-position end) t))))
                       (setq output-position end)))))
                  (_ (error "invalid operation")))
                (cl-incf sequence))
               (t (error "invalid phase"))))))
      (error
       ;; Keep claimed ownership and its last receipt for reconciliation.
       (che-session-writer-worker--reply token (and current (alist-get 'jobId current))
                                        (if claimed "failed" "owner-refused") sequence)
       (when (buffer-live-p buffer) (kill-buffer buffer))
       (kill-emacs 1)))))

(provide 'che-session-writer-worker)

(when (equal (car command-line-args-left) "--che-session-worker")
  (let ((args (cdr command-line-args-left)))
    (che-session-writer-worker-run (nth 0 args) (nth 1 args) (nth 2 args) (nth 3 args)
                                   (string-to-number (or (nth 4 args) "0"))
                                   (string-to-number (or (nth 5 args) "0"))
                                   (string-to-number (or (nth 6 args) "0")))))

;;; che-session-writer-worker.el ends here
