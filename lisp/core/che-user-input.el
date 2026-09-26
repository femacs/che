;;; che-user-input.el --- Durable per-session user input ledger -*- lexical-binding: t; -*-

;; Copyright (C) 2026 che contributors
;; License: 1PL (One Public License) - https://license.pub/1pl/

;;; Commentary:

;; This is the immutable user-only side of a session.  It records accepted
;; input before dispatch, then appends outcome transitions without rewriting
;; the original text.  It is a recall store, not a second editable transcript.

;;; Code:

(require 'cl-lib)
(require 'json)
(require 'seq)
(require 'subr-x)
(require 'che-content)

(defgroup che-user-input nil
  "Durable user-only input history."
  :group 'che-session)

(defcustom che-user-input-segment-max-bytes (* 4 1024 1024)
  "Maximum bytes in one user input ledger segment."
  :type 'integer
  :group 'che-user-input)

(defcustom che-user-input-default-query-limit 20
  "Default number of user input records returned by a query."
  :type 'integer
  :group 'che-user-input)

(defconst che-user-input-hard-query-limit 100
  "Maximum number of user input records returned by one query.")

(defconst che-user-input-actions
  '(send quick command stage approval-response edit-resend incorporation
         automation collaboration)
  "Accepted input action values.")

(defconst che-user-input-outcomes
  '(recorded staged queued incorporating incorporated needs-attention
             interrupted executed refused failed cancelled superseded)
  "Accepted input dispatch outcomes.")

(defconst che-user-input-manifest-fields '(sessionId segments)
  "Exact fields in the user-input manifest.")

(defconst che-user-input-index-fields
  '(sessionId lastSequence entryCount segmentCount)
  "Exact fields in the rebuildable user-input index.")

(defconst che-user-input-entry-fields
  '(recordType inputId revision sequence sessionId messageId topicId turnId
               taskId goalId planId intakeId receivedAtMs timezoneOffset text
               dispatchText contentDigest utf8Bytes characters lines
               tokenEstimate action outcome commandName attachmentReferences
               modelProvider modelName dispatchMetadata sourceSurface
               relatedInputIds policyId checkpointId requestId errorEventId)
  "Exact fields in one immutable user-input entry record.")

(defconst che-user-input-transition-fields
  '(recordType inputId revision sequence sessionId timestampMs outcome intakeId
               policyId checkpointId requestId errorEventId)
  "Exact fields in one user-input transition record.")

(define-error 'che-user-input-invalid "Invalid user input record")
(define-error 'che-user-input-not-found "User input record not found")
(define-error 'che-user-input-stale "Stale user input transition")

(cl-defstruct
    (che-user-input-entry
     (:constructor che-user-input-entry-create
                   (&key id revision sequence session-id message-id topic-id
                         turn-id task-id goal-id plan-id intake-id received-at-ms
                         timezone-offset text dispatch-text content-digest
                         utf8-bytes characters
                         lines token-estimate action outcome command-name
                         attachment-references model-provider model-name
                         dispatch-metadata source-surface related-input-ids
                         policy-id checkpoint-id request-id error-event-id)))
  "One immutable user input plus its latest dispatch projection."
  id revision sequence session-id message-id topic-id turn-id
  task-id goal-id plan-id intake-id received-at-ms timezone-offset text
  dispatch-text content-digest utf8-bytes characters lines token-estimate action outcome
  command-name attachment-references model-provider model-name dispatch-metadata
  source-surface related-input-ids policy-id checkpoint-id request-id
  error-event-id)

(defvar che-user-input--sequences (make-hash-table :test 'equal)
  "Session id to last allocated input sequence.")

(declare-function che-session-id "che-session" (session))
(declare-function che-context-count-tokens "che-context" (text))

(defun che-user-input--symbol (value)
  "Return VALUE as a symbol when it is a nonempty string or symbol."
  (cond ((symbolp value) value)
        ((and (stringp value) (not (string-empty-p value))) (intern value))))

(defun che-user-input--enum (value allowed field)
  "Return VALUE's member of ALLOWED without interning unknown FIELD values."
  (let ((result
         (cond
          ((memq value allowed) value)
          ((stringp value)
           (seq-find (lambda (candidate)
                       (equal value (symbol-name candidate)))
                     allowed)))))
    (unless result
      (signal 'che-user-input-invalid (list field value)))
    result))

(defun che-user-input--validate-fields (data expected label)
  "Require DATA to contain each EXPECTED field exactly once for LABEL."
  (unless (and (listp data)
               (seq-every-p (lambda (entry) (consp entry)) data))
    (signal 'che-user-input-invalid (list label "not an object")))
  (let ((actual (mapcar (lambda (entry) (format "%s" (car entry))) data))
        (required (mapcar #'symbol-name expected)))
    (unless (= (length actual) (length required))
      (signal 'che-user-input-invalid (list label "wrong field count")))
    (dolist (field actual)
      (unless (member field required)
        (signal 'che-user-input-invalid
                (list label "unknown field" field))))
    (dolist (field required)
      (unless (= 1 (cl-count field actual :test #'equal))
        (signal 'che-user-input-invalid
                (list label "field must occur exactly once" field)))))
  data)

(defun che-user-input--safe-id-p (value)
  "Return non-nil when VALUE is safe as an identity and path component."
  (and (stringp value)
       (string-match-p "\\`[[:alnum:]_.-]+\\'" value)))

(defun che-user-input--session-id (session-or-id)
  "Return a validated session id from SESSION-OR-ID."
  (let ((id (if (stringp session-or-id)
                session-or-id
              (and session-or-id (che-session-id session-or-id)))))
    (unless (che-user-input--safe-id-p id)
      (signal 'che-user-input-invalid (list "sessionId" id)))
    id))

(defun che-user-input--root ()
  "Return the root directory of user-only session ledgers."
  (expand-file-name
   "user-input/"
   (if (boundp 'che-session-directory)
       (symbol-value 'che-session-directory)
     (expand-file-name "~/.che/sessions/"))))

(defun che-user-input-directory (session-or-id)
  "Return the ledger directory for SESSION-OR-ID."
  (expand-file-name (concat (che-user-input--session-id session-or-id) "/")
                    (che-user-input--root)))

(defun che-user-input--manifest-file (session-or-id)
  "Return the manifest path for SESSION-OR-ID."
  (expand-file-name "manifest.json"
                    (che-user-input-directory session-or-id)))

(defun che-user-input--index-file (session-or-id)
  "Return the index path for SESSION-OR-ID."
  (expand-file-name "index.json"
                    (che-user-input-directory session-or-id)))

(defun che-user-input--segment-name (number)
  "Return the segment file name for NUMBER."
  (format "entries-%06d.jsonl" number))

(defun che-user-input--atomic-json-write (file value)
  "Atomically write JSON VALUE to FILE."
  (let* ((directory (file-name-directory file))
         (temp nil)
         (json-encoding-pretty-print t))
    (make-directory directory t)
    (setq temp (make-temp-file (expand-file-name ".input-" directory)
                               nil ".json"))
    (unwind-protect
        (progn
          (with-temp-file temp
            (insert (json-encode value) "\n"))
          (rename-file temp file t))
      (when (and temp (file-exists-p temp))
        (delete-file temp)))))

(defun che-user-input--read-json (file)
  "Read JSON FILE as an alist, or nil when it does not exist."
  (when (file-exists-p file)
    (with-temp-buffer
      (insert-file-contents file)
      (let ((json-object-type 'alist)
            (json-array-type 'list)
            (json-key-type 'symbol))
        (json-read-from-string (buffer-string))))))

(defun che-user-input--manifest (session-or-id)
  "Return or create the manifest for SESSION-OR-ID."
  (let* ((session-id (che-user-input--session-id session-or-id))
         (file (che-user-input--manifest-file session-id))
         (manifest (che-user-input--read-json file)))
    (if manifest
        (progn
          (che-user-input--validate-fields
           manifest che-user-input-manifest-fields "manifest")
          (unless (and (equal session-id (alist-get 'sessionId manifest))
                       (consp (alist-get 'segments manifest))
                       (seq-every-p
                        (lambda (name)
                          (and (stringp name)
                               (string-match-p
                                "\\`entries-[0-9]\\{6\\}\\.jsonl\\'" name)))
                        (alist-get 'segments manifest)))
            (signal 'che-user-input-invalid
                    (list "manifest" "invalid values"))))
      (setq manifest
            `((sessionId . ,session-id)
              (segments . (,(che-user-input--segment-name 1)))))
      (che-user-input--atomic-json-write file manifest))
    manifest))

(defun che-user-input--segment-files (session-or-id)
  "Return ledger segment paths for SESSION-OR-ID in chronological order."
  (let* ((session-id (che-user-input--session-id session-or-id))
         (manifest (che-user-input--manifest session-id)))
    (mapcar (lambda (name)
              (expand-file-name name (che-user-input-directory session-id)))
            (alist-get 'segments manifest))))

(defun che-user-input--parse-line (line)
  "Parse one ledger LINE, returning nil for an invalid or torn record."
  (unless (string-empty-p line)
    (condition-case nil
        (let ((json-object-type 'alist)
              (json-array-type 'list)
              (json-key-type 'symbol))
          (json-read-from-string line))
      (error nil))))

(defun che-user-input--validate-record (record session-id)
  "Validate and return RECORD owned by SESSION-ID."
  (let ((record-type (alist-get 'recordType record)))
    (pcase record-type
      ("entry"
       (che-user-input--validate-fields
        record che-user-input-entry-fields "entry record")
       (che-user-input--enum (alist-get 'action record)
                              che-user-input-actions "action"))
      ("transition"
       (che-user-input--validate-fields
        record che-user-input-transition-fields "transition record"))
      (_ (signal 'che-user-input-invalid
                 (list "recordType" record-type))))
    (che-user-input--enum (alist-get 'outcome record)
                           che-user-input-outcomes "outcome")
    (unless (and (che-user-input--safe-id-p (alist-get 'inputId record))
                 (equal session-id (alist-get 'sessionId record))
                 (integerp (alist-get 'revision record))
                 (> (alist-get 'revision record) 0)
                 (integerp (alist-get 'sequence record))
                 (> (alist-get 'sequence record) 0))
      (signal 'che-user-input-invalid (list "record identity" record)))
    record))

(defun che-user-input--read-records (session-or-id)
  "Return valid ledger records for SESSION-OR-ID in sequence order."
  (let ((session-id (che-user-input--session-id session-or-id)) records)
    (dolist (file (che-user-input--segment-files session-id))
      (when (file-exists-p file)
        (with-temp-buffer
          (insert-file-contents file)
          (goto-char (point-min))
          (while (not (eobp))
            (let* ((line-end (line-end-position))
                   (record
                    (che-user-input--parse-line
                     (buffer-substring-no-properties
                      (line-beginning-position) line-end))))
              (cond
               (record
                (push (che-user-input--validate-record record session-id)
                      records))
               ((= line-end (point-max))
                nil)
               (t
                (signal 'che-user-input-invalid
                        (list "invalid ledger line" file
                              (line-number-at-pos))))))
            (forward-line 1)))))
    (sort records
          (lambda (left right)
            (< (or (alist-get 'sequence left) 0)
               (or (alist-get 'sequence right) 0))))))

(defun che-user-input--last-sequence (session-or-id)
  "Return the last durable sequence for SESSION-OR-ID."
  (let ((last 0))
    (dolist (record (che-user-input--read-records session-or-id))
      (setq last (max last (or (alist-get 'sequence record) 0))))
    last))

(defun che-user-input--next-sequence (session-or-id)
  "Return the next sequence for SESSION-OR-ID."
  (let* ((session-id (che-user-input--session-id session-or-id))
         (last (or (gethash session-id che-user-input--sequences)
                   (puthash session-id
                            (che-user-input--last-sequence session-id)
                            che-user-input--sequences))))
    (puthash session-id (1+ last) che-user-input--sequences)))

(defun che-user-input--current-segment (session-or-id incoming-bytes)
  "Return writable segment for SESSION-OR-ID and INCOMING-BYTES."
  (let* ((session-id (che-user-input--session-id session-or-id))
         (manifest (che-user-input--manifest session-id))
         (segments (alist-get 'segments manifest))
         (name (car (last segments)))
         (file (expand-file-name name (che-user-input-directory session-id))))
    (when (and (file-exists-p file)
               (> (+ (file-attribute-size (file-attributes file)) incoming-bytes)
                  che-user-input-segment-max-bytes))
      (setq name (che-user-input--segment-name (1+ (length segments))))
      (setf (alist-get 'segments manifest) (append segments (list name)))
      (che-user-input--atomic-json-write
       (che-user-input--manifest-file session-id) manifest)
      (setq file (expand-file-name name
                                   (che-user-input-directory session-id))))
    file))

(defun che-user-input--rebuild-index (session-or-id)
  "Rebuild and return the small atomic index for SESSION-OR-ID."
  (let* ((session-id (che-user-input--session-id session-or-id))
         (records (che-user-input--read-records session-id))
         (entries 0)
         (last 0))
    (dolist (record records)
      (setq last (max last (or (alist-get 'sequence record) 0)))
      (when (equal (alist-get 'recordType record) "entry")
        (setq entries (1+ entries))))
    (let ((index
           `((sessionId . ,session-id)
             (lastSequence . ,last)
             (entryCount . ,entries)
             (segmentCount .
                           ,(length
                             (che-user-input--segment-files session-id))))))
      (che-user-input--atomic-json-write
       (che-user-input--index-file session-id) index)
      index)))

(defun che-user-input--index (session-or-id &optional expected-last)
  "Return a valid index for SESSION-OR-ID.
Rebuild when it is absent, invalid or does not match EXPECTED-LAST."
  (let* ((session-id (che-user-input--session-id session-or-id))
         (index (che-user-input--read-json
                 (che-user-input--index-file session-id)))
         (cached-last (and index (alist-get 'lastSequence index))))
    (if (and
         (condition-case nil
             (progn
               (che-user-input--validate-fields
                index che-user-input-index-fields "index")
               t)
           (che-user-input-invalid nil))
         (equal (alist-get 'sessionId index) session-id)
         (integerp cached-last)
         (integerp (alist-get 'entryCount index))
         (integerp (alist-get 'segmentCount index))
         (or (null expected-last) (= cached-last expected-last)))
        index
      (che-user-input--rebuild-index session-id))))

(defun che-user-input--advance-index (session-or-id record index)
  "Advance SESSION-OR-ID INDEX after appending RECORD."
  (let* ((session-id (che-user-input--session-id session-or-id))
         (index (copy-tree index)))
    (setf (alist-get 'lastSequence index) (alist-get 'sequence record)
          (alist-get 'segmentCount index)
          (length (che-user-input--segment-files session-id)))
    (when (equal (alist-get 'recordType record) "entry")
      (setf (alist-get 'entryCount index)
            (1+ (or (alist-get 'entryCount index) 0))))
    (che-user-input--atomic-json-write
     (che-user-input--index-file session-id) index)))

(defun che-user-input--append (session-or-id record)
  "Append RECORD to SESSION-OR-ID and refresh its index."
  (let* ((session-id (che-user-input--session-id session-or-id))
         (line (concat (json-encode record) "\n"))
         (file (che-user-input--current-segment session-id
                                                 (string-bytes line)))
         (index (che-user-input--index
                 session-id (1- (alist-get 'sequence record))))
         (coding-system-for-write 'utf-8))
    (make-directory (file-name-directory file) t)
    (write-region line nil file t 'silent)
    (che-user-input--advance-index session-id record index)
    record))

(defun che-user-input--attachment-references (parts)
  "Return durable attachment references from PARTS."
  (delq nil
        (mapcar
         (lambda (part)
           (when (memq (che-content-part-type part) '(image file))
             `((type . ,(symbol-name (che-content-part-type part)))
               (attachmentId . ,(che-content-part-attachment-id part))
               (name . ,(che-content-part-name part))
               (mimeType . ,(che-content-part-mime-type part))
               (size . ,(che-content-part-size part))
               (sha256 . ,(che-content-part-sha256 part)))))
         parts)))

(defun che-user-input--line-count (text)
  "Return the number of logical lines in TEXT."
  (if (string-empty-p text) 0 (1+ (cl-count ?\n text))))

(defun che-user-input--new-id (message-id)
  "Return a new input id, incorporating MESSAGE-ID when available."
  (let ((suffix (or (and (che-user-input--safe-id-p message-id) message-id)
                    (format "%s-%d" (format-time-string "%Y%m%d%H%M%S")
                            (random most-positive-fixnum)))))
    (concat "input-" suffix)))

(defun che-user-input--entry-to-record (entry)
  "Return the JSON record for ENTRY."
  `((recordType . "entry")
    (inputId . ,(che-user-input-entry-id entry))
    (revision . ,(che-user-input-entry-revision entry))
    (sequence . ,(che-user-input-entry-sequence entry))
    (sessionId . ,(che-user-input-entry-session-id entry))
    (messageId . ,(che-user-input-entry-message-id entry))
    (topicId . ,(che-user-input-entry-topic-id entry))
    (turnId . ,(che-user-input-entry-turn-id entry))
    (taskId . ,(che-user-input-entry-task-id entry))
    (goalId . ,(che-user-input-entry-goal-id entry))
    (planId . ,(che-user-input-entry-plan-id entry))
    (intakeId . ,(che-user-input-entry-intake-id entry))
    (receivedAtMs . ,(che-user-input-entry-received-at-ms entry))
    (timezoneOffset . ,(che-user-input-entry-timezone-offset entry))
    (text . ,(che-user-input-entry-text entry))
    (dispatchText . ,(che-user-input-entry-dispatch-text entry))
    (contentDigest . ,(che-user-input-entry-content-digest entry))
    (utf8Bytes . ,(che-user-input-entry-utf8-bytes entry))
    (characters . ,(che-user-input-entry-characters entry))
    (lines . ,(che-user-input-entry-lines entry))
    (tokenEstimate . ,(che-user-input-entry-token-estimate entry))
    (action . ,(symbol-name (che-user-input-entry-action entry)))
    (outcome . ,(symbol-name (che-user-input-entry-outcome entry)))
    (commandName . ,(che-user-input-entry-command-name entry))
    (attachmentReferences . ,(che-user-input-entry-attachment-references entry))
    (modelProvider . ,(and (che-user-input-entry-model-provider entry)
                           (symbol-name
                            (che-user-input-entry-model-provider entry))))
    (modelName . ,(che-user-input-entry-model-name entry))
    (dispatchMetadata . ,(che-user-input-entry-dispatch-metadata entry))
    (sourceSurface . ,(che-user-input-entry-source-surface entry))
    (relatedInputIds . ,(che-user-input-entry-related-input-ids entry))
    (policyId . ,(che-user-input-entry-policy-id entry))
    (checkpointId . ,(che-user-input-entry-checkpoint-id entry))
    (requestId . ,(che-user-input-entry-request-id entry))
    (errorEventId . ,(che-user-input-entry-error-event-id entry))))

(defun che-user-input--record-to-entry (record &optional transition)
  "Return an entry decoded from RECORD and optional latest TRANSITION."
  (let ((session-id (alist-get 'sessionId record)))
    (che-user-input--validate-record record session-id)
    (when transition
      (che-user-input--validate-record transition session-id)
      (unless (equal (alist-get 'inputId record)
                     (alist-get 'inputId transition))
        (signal 'che-user-input-invalid
                (list "transition inputId mismatch"
                      (alist-get 'inputId record)
                      (alist-get 'inputId transition)))))
    (che-user-input-entry-create
     :id (alist-get 'inputId record)
     :revision (or (and transition (alist-get 'revision transition))
                   (alist-get 'revision record))
     :sequence (alist-get 'sequence record)
     :session-id (alist-get 'sessionId record)
     :message-id (alist-get 'messageId record)
     :topic-id (alist-get 'topicId record)
     :turn-id (alist-get 'turnId record)
     :task-id (alist-get 'taskId record)
     :goal-id (alist-get 'goalId record)
     :plan-id (alist-get 'planId record)
     :intake-id (or (and transition (alist-get 'intakeId transition))
                    (alist-get 'intakeId record))
     :received-at-ms (alist-get 'receivedAtMs record)
     :timezone-offset (alist-get 'timezoneOffset record)
     :text (alist-get 'text record)
     :dispatch-text (alist-get 'dispatchText record)
     :content-digest (alist-get 'contentDigest record)
     :utf8-bytes (alist-get 'utf8Bytes record)
     :characters (alist-get 'characters record)
     :lines (alist-get 'lines record)
     :token-estimate (alist-get 'tokenEstimate record)
     :action (che-user-input--enum (alist-get 'action record)
                                    che-user-input-actions "action")
     :outcome (che-user-input--enum
               (or (and transition (alist-get 'outcome transition))
                   (alist-get 'outcome record))
               che-user-input-outcomes "outcome")
     :command-name (alist-get 'commandName record)
     :attachment-references (alist-get 'attachmentReferences record)
     :model-provider (che-user-input--symbol (alist-get 'modelProvider record))
     :model-name (alist-get 'modelName record)
     :dispatch-metadata (alist-get 'dispatchMetadata record)
     :source-surface (alist-get 'sourceSurface record)
     :related-input-ids (alist-get 'relatedInputIds record)
     :policy-id (or (and transition (alist-get 'policyId transition))
                    (alist-get 'policyId record))
     :checkpoint-id (or (and transition (alist-get 'checkpointId transition))
                        (alist-get 'checkpointId record))
     :request-id (or (and transition (alist-get 'requestId transition))
                     (alist-get 'requestId record))
     :error-event-id (or (and transition (alist-get 'errorEventId transition))
                         (alist-get 'errorEventId record)))))

(cl-defun che-user-input-record
    (session-or-id text &key parts message-id topic-id turn-id task-id goal-id
                   plan-id action outcome command-name source-surface
                   related-input-ids policy-id checkpoint-id request-id
                   error-event-id model-provider model-name dispatch-text
                   dispatch-metadata)
  "Record accepted TEXT and typed PARTS before dispatch.
Returns the new `che-user-input-entry'."
  (let* ((session-id (che-user-input--session-id session-or-id))
         (text (or text ""))
         (parts (che-content-parts-normalize text parts))
         (action (or action 'send))
         (outcome (or outcome 'recorded)))
    (unless (memq action che-user-input-actions)
      (signal 'che-user-input-invalid (list "action" action)))
    (unless (memq outcome che-user-input-outcomes)
      (signal 'che-user-input-invalid (list "outcome" outcome)))
    (let* ((id (che-user-input--new-id message-id))
           (entry
            (che-user-input-entry-create
             :id id :revision 1
             :sequence (che-user-input--next-sequence session-id)
             :session-id session-id :message-id message-id :topic-id topic-id
             :turn-id turn-id :task-id task-id :goal-id goal-id :plan-id plan-id
             :received-at-ms (round (* 1000 (float-time)))
             :timezone-offset (format-time-string "%z")
             :text text :dispatch-text (or dispatch-text text)
             :content-digest (secure-hash 'sha256 text)
             :utf8-bytes (string-bytes text) :characters (length text)
             :lines (che-user-input--line-count text)
             :token-estimate (and (fboundp 'che-context-count-tokens)
                                  (che-context-count-tokens text))
             :action action :outcome outcome :command-name command-name
             :attachment-references
             (che-user-input--attachment-references parts)
             :model-provider model-provider :model-name model-name
             :dispatch-metadata (copy-tree dispatch-metadata)
             :source-surface (or source-surface "chat")
             :related-input-ids related-input-ids :policy-id policy-id
             :checkpoint-id checkpoint-id :request-id request-id
             :error-event-id error-event-id)))
      (che-user-input--append session-id
                               (che-user-input--entry-to-record entry))
      entry)))

(defun che-user-input--latest-projection (session-or-id)
  "Return latest entries for SESSION-OR-ID keyed by input id."
  (let ((entries (make-hash-table :test 'equal))
        (transitions (make-hash-table :test 'equal)))
    (dolist (record (che-user-input--read-records session-or-id))
      (pcase (alist-get 'recordType record)
        ("entry" (puthash (alist-get 'inputId record) record entries))
        ("transition"
         (puthash (alist-get 'inputId record) record transitions))))
    (let (result)
      (maphash
       (lambda (id record)
         (push (che-user-input--record-to-entry
                record (gethash id transitions))
               result))
       entries)
      (sort result
            (lambda (left right)
              (> (che-user-input-entry-sequence left)
                 (che-user-input-entry-sequence right)))))))

(defun che-user-input-get (session-or-id input-id)
  "Return INPUT-ID from SESSION-OR-ID, or nil."
  (seq-find (lambda (entry)
              (equal input-id (che-user-input-entry-id entry)))
            (che-user-input--latest-projection session-or-id)))

(cl-defun che-user-input-transition
    (session-or-id input-id expected-revision outcome
                   &key intake-id policy-id checkpoint-id request-id error-event-id)
  "Append an OUTCOME transition for INPUT-ID at EXPECTED-REVISION."
  (let* ((session-id (che-user-input--session-id session-or-id))
         (entry (che-user-input-get session-id input-id)))
    (unless entry
      (signal 'che-user-input-not-found (list input-id)))
    (unless (= expected-revision (che-user-input-entry-revision entry))
      (signal 'che-user-input-stale
              (list input-id expected-revision
                    (che-user-input-entry-revision entry))))
    (unless (memq outcome che-user-input-outcomes)
      (signal 'che-user-input-invalid (list "outcome" outcome)))
    (let ((record
           `((recordType . "transition")
             (inputId . ,input-id)
             (revision . ,(1+ expected-revision))
             (sequence . ,(che-user-input--next-sequence session-id))
             (sessionId . ,session-id)
             (timestampMs . ,(round (* 1000 (float-time))))
             (outcome . ,(symbol-name outcome))
             ;; Every transition is a complete latest projection.  Readers
             ;; intentionally need only the last transition, so omitting a
             ;; value here would erase evidence attached by an earlier one.
             (intakeId . ,(or intake-id
                              (che-user-input-entry-intake-id entry)))
             (policyId . ,(or policy-id
                              (che-user-input-entry-policy-id entry)))
             (checkpointId . ,(or checkpoint-id
                                  (che-user-input-entry-checkpoint-id entry)))
             (requestId . ,(or request-id
                               (che-user-input-entry-request-id entry)))
             (errorEventId . ,(or error-event-id
                                   (che-user-input-entry-error-event-id
                                    entry))))))
      (che-user-input--append session-id record)
      (che-user-input-get session-id input-id))))

(defun che-user-input-content-parts (entry)
  "Rebuild durable attachment parts referenced by user input ENTRY."
  (unless (che-user-input-entry-p entry)
    (signal 'che-user-input-invalid (list "entry" entry)))
  (mapcar
   (lambda (reference)
     (che-content-part-validate
      (che-content-part-create
       :type (che-user-input--symbol (alist-get 'type reference))
       :attachment-id (alist-get 'attachmentId reference)
       :name (alist-get 'name reference)
       :mime-type (alist-get 'mimeType reference)
       :size (alist-get 'size reference)
       :sha256 (alist-get 'sha256 reference))))
   (che-user-input-entry-attachment-references entry)))

(cl-defun che-user-input-query
    (session-or-id &key input-id before-sequence after-sequence action outcome
                   exact-text terms (limit che-user-input-default-query-limit))
  "Return a bounded metadata-first query result for SESSION-OR-ID.
Results are newest first.  Full text remains available only through the
explicit `che-user-input-get' operation."
  (let* ((limit (max 1 (min che-user-input-hard-query-limit limit)))
         (terms (mapcar #'downcase (or terms nil)))
         (matches
          (seq-filter
           (lambda (entry)
             (and (or (null input-id)
                      (equal input-id (che-user-input-entry-id entry)))
                  (or (null before-sequence)
                      (< (che-user-input-entry-sequence entry)
                         before-sequence))
                  (or (null after-sequence)
                      (> (che-user-input-entry-sequence entry)
                         after-sequence))
                  (or (null action)
                      (eq action (che-user-input-entry-action entry)))
                  (or (null outcome)
                      (eq outcome (che-user-input-entry-outcome entry)))
                  (or (null exact-text)
                      (equal exact-text (che-user-input-entry-text entry)))
                  (or (null terms)
                      (let ((haystack
                             (downcase (che-user-input-entry-text entry))))
                        (cl-every (lambda (term)
                                    (string-match-p (regexp-quote term) haystack))
                                  terms)))))
           (che-user-input--latest-projection session-or-id)))
         (returned (seq-take matches limit))
         (omitted (max 0 (- (length matches) (length returned)))))
    (list :entries
          (mapcar
           (lambda (entry)
             (list :id (che-user-input-entry-id entry)
                   :revision (che-user-input-entry-revision entry)
                   :sequence (che-user-input-entry-sequence entry)
                   :received-at-ms
                   (che-user-input-entry-received-at-ms entry)
                   :action (che-user-input-entry-action entry)
                   :outcome (che-user-input-entry-outcome entry)
                   :command-name (che-user-input-entry-command-name entry)
                   :content-digest (che-user-input-entry-content-digest entry)
                   :characters (che-user-input-entry-characters entry)
                   :utf8-bytes (che-user-input-entry-utf8-bytes entry)
                   :attachment-count
                   (length
                    (che-user-input-entry-attachment-references entry))
                   :excerpt
                   (truncate-string-to-width
                    (che-user-input-entry-text entry) 512 nil nil t)))
           returned)
          :omitted omitted
          :next-cursor
          (and (> omitted 0)
               (che-user-input-entry-sequence (car (last returned)))))))

(defun che-user-input-reset-cache (&optional session-id)
  "Forget sequence cache for SESSION-ID, or for every session when nil."
  (if session-id
      (remhash session-id che-user-input--sequences)
    (clrhash che-user-input--sequences)))

(provide 'che-user-input)
;;; che-user-input.el ends here
