;;; chat-user-input.el --- Durable per-session user input ledger -*- lexical-binding: t; -*-

;; Copyright (C) 2026 chat.el contributors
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
(require 'chat-content)

(defgroup chat-user-input nil
  "Durable user-only input history."
  :group 'chat-session)

(defcustom chat-user-input-segment-max-bytes (* 4 1024 1024)
  "Maximum bytes in one user input ledger segment."
  :type 'integer
  :group 'chat-user-input)

(defcustom chat-user-input-default-query-limit 20
  "Default number of user input records returned by a query."
  :type 'integer
  :group 'chat-user-input)

(defconst chat-user-input-hard-query-limit 100
  "Maximum number of user input records returned by one query.")

(defconst chat-user-input-actions
  '(send quick command stage approval-response edit-resend incorporation
         automation collaboration)
  "Accepted input action values.")

(defconst chat-user-input-outcomes
  '(recorded staged queued incorporating incorporated needs-attention
             interrupted executed refused failed cancelled superseded)
  "Accepted input dispatch outcomes.")

(defconst chat-user-input-manifest-fields '(sessionId segments)
  "Exact fields in the user-input manifest.")

(defconst chat-user-input-index-fields
  '(sessionId lastSequence entryCount segmentCount)
  "Exact fields in the rebuildable user-input index.")

(defconst chat-user-input-entry-fields
  '(recordType inputId revision sequence sessionId messageId topicId turnId
               taskId goalId planId intakeId receivedAtMs timezoneOffset text
               dispatchText contentDigest utf8Bytes characters lines
               tokenEstimate action outcome commandName attachmentReferences
               modelProvider modelName dispatchMetadata sourceSurface
               relatedInputIds policyId checkpointId requestId errorEventId)
  "Exact fields in one immutable user-input entry record.")

(defconst chat-user-input-transition-fields
  '(recordType inputId revision sequence sessionId timestampMs outcome intakeId
               policyId checkpointId requestId errorEventId)
  "Exact fields in one user-input transition record.")

(define-error 'chat-user-input-invalid "Invalid user input record")
(define-error 'chat-user-input-not-found "User input record not found")
(define-error 'chat-user-input-stale "Stale user input transition")

(cl-defstruct
    (chat-user-input-entry
     (:constructor chat-user-input-entry-create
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

(defvar chat-user-input--sequences (make-hash-table :test 'equal)
  "Session id to last allocated input sequence.")

(declare-function chat-session-id "chat-session" (session))
(declare-function chat-context-count-tokens "chat-context" (text))

(defun chat-user-input--symbol (value)
  "Return VALUE as a symbol when it is a nonempty string or symbol."
  (cond ((symbolp value) value)
        ((and (stringp value) (not (string-empty-p value))) (intern value))))

(defun chat-user-input--enum (value allowed field)
  "Return VALUE's member of ALLOWED without interning unknown FIELD values."
  (let ((result
         (cond
          ((memq value allowed) value)
          ((stringp value)
           (seq-find (lambda (candidate)
                       (equal value (symbol-name candidate)))
                     allowed)))))
    (unless result
      (signal 'chat-user-input-invalid (list field value)))
    result))

(defun chat-user-input--validate-fields (data expected label)
  "Require DATA to contain each EXPECTED field exactly once for LABEL."
  (unless (and (listp data)
               (seq-every-p (lambda (entry) (consp entry)) data))
    (signal 'chat-user-input-invalid (list label "not an object")))
  (let ((actual (mapcar (lambda (entry) (format "%s" (car entry))) data))
        (required (mapcar #'symbol-name expected)))
    (unless (= (length actual) (length required))
      (signal 'chat-user-input-invalid (list label "wrong field count")))
    (dolist (field actual)
      (unless (member field required)
        (signal 'chat-user-input-invalid
                (list label "unknown field" field))))
    (dolist (field required)
      (unless (= 1 (cl-count field actual :test #'equal))
        (signal 'chat-user-input-invalid
                (list label "field must occur exactly once" field)))))
  data)

(defun chat-user-input--safe-id-p (value)
  "Return non-nil when VALUE is safe as an identity and path component."
  (and (stringp value)
       (string-match-p "\\`[[:alnum:]_.-]+\\'" value)))

(defun chat-user-input--session-id (session-or-id)
  "Return a validated session id from SESSION-OR-ID."
  (let ((id (if (stringp session-or-id)
                session-or-id
              (and session-or-id (chat-session-id session-or-id)))))
    (unless (chat-user-input--safe-id-p id)
      (signal 'chat-user-input-invalid (list "sessionId" id)))
    id))

(defun chat-user-input--root ()
  "Return the root directory of user-only session ledgers."
  (expand-file-name
   "user-input/"
   (if (boundp 'chat-session-directory)
       (symbol-value 'chat-session-directory)
     (expand-file-name "~/.chat/sessions/"))))

(defun chat-user-input-directory (session-or-id)
  "Return the ledger directory for SESSION-OR-ID."
  (expand-file-name (concat (chat-user-input--session-id session-or-id) "/")
                    (chat-user-input--root)))

(defun chat-user-input--manifest-file (session-or-id)
  "Return the manifest path for SESSION-OR-ID."
  (expand-file-name "manifest.json"
                    (chat-user-input-directory session-or-id)))

(defun chat-user-input--index-file (session-or-id)
  "Return the index path for SESSION-OR-ID."
  (expand-file-name "index.json"
                    (chat-user-input-directory session-or-id)))

(defun chat-user-input--segment-name (number)
  "Return the segment file name for NUMBER."
  (format "entries-%06d.jsonl" number))

(defun chat-user-input--atomic-json-write (file value)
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

(defun chat-user-input--read-json (file)
  "Read JSON FILE as an alist, or nil when it does not exist."
  (when (file-exists-p file)
    (with-temp-buffer
      (insert-file-contents file)
      (let ((json-object-type 'alist)
            (json-array-type 'list)
            (json-key-type 'symbol))
        (json-read-from-string (buffer-string))))))

(defun chat-user-input--manifest (session-or-id)
  "Return or create the manifest for SESSION-OR-ID."
  (let* ((session-id (chat-user-input--session-id session-or-id))
         (file (chat-user-input--manifest-file session-id))
         (manifest (chat-user-input--read-json file)))
    (if manifest
        (progn
          (chat-user-input--validate-fields
           manifest chat-user-input-manifest-fields "manifest")
          (unless (and (equal session-id (alist-get 'sessionId manifest))
                       (consp (alist-get 'segments manifest))
                       (seq-every-p
                        (lambda (name)
                          (and (stringp name)
                               (string-match-p
                                "\\`entries-[0-9]\\{6\\}\\.jsonl\\'" name)))
                        (alist-get 'segments manifest)))
            (signal 'chat-user-input-invalid
                    (list "manifest" "invalid values"))))
      (setq manifest
            `((sessionId . ,session-id)
              (segments . (,(chat-user-input--segment-name 1)))))
      (chat-user-input--atomic-json-write file manifest))
    manifest))

(defun chat-user-input--segment-files (session-or-id)
  "Return ledger segment paths for SESSION-OR-ID in chronological order."
  (let* ((session-id (chat-user-input--session-id session-or-id))
         (manifest (chat-user-input--manifest session-id)))
    (mapcar (lambda (name)
              (expand-file-name name (chat-user-input-directory session-id)))
            (alist-get 'segments manifest))))

(defun chat-user-input--parse-line (line)
  "Parse one ledger LINE, returning nil for an invalid or torn record."
  (unless (string-empty-p line)
    (condition-case nil
        (let ((json-object-type 'alist)
              (json-array-type 'list)
              (json-key-type 'symbol))
          (json-read-from-string line))
      (error nil))))

(defun chat-user-input--validate-record (record session-id)
  "Validate and return RECORD owned by SESSION-ID."
  (let ((record-type (alist-get 'recordType record)))
    (pcase record-type
      ("entry"
       (chat-user-input--validate-fields
        record chat-user-input-entry-fields "entry record")
       (chat-user-input--enum (alist-get 'action record)
                              chat-user-input-actions "action"))
      ("transition"
       (chat-user-input--validate-fields
        record chat-user-input-transition-fields "transition record"))
      (_ (signal 'chat-user-input-invalid
                 (list "recordType" record-type))))
    (chat-user-input--enum (alist-get 'outcome record)
                           chat-user-input-outcomes "outcome")
    (unless (and (chat-user-input--safe-id-p (alist-get 'inputId record))
                 (equal session-id (alist-get 'sessionId record))
                 (integerp (alist-get 'revision record))
                 (> (alist-get 'revision record) 0)
                 (integerp (alist-get 'sequence record))
                 (> (alist-get 'sequence record) 0))
      (signal 'chat-user-input-invalid (list "record identity" record)))
    record))

(defun chat-user-input--read-records (session-or-id)
  "Return valid ledger records for SESSION-OR-ID in sequence order."
  (let ((session-id (chat-user-input--session-id session-or-id)) records)
    (dolist (file (chat-user-input--segment-files session-id))
      (when (file-exists-p file)
        (with-temp-buffer
          (insert-file-contents file)
          (goto-char (point-min))
          (while (not (eobp))
            (let* ((line-end (line-end-position))
                   (record
                    (chat-user-input--parse-line
                     (buffer-substring-no-properties
                      (line-beginning-position) line-end))))
              (cond
               (record
                (push (chat-user-input--validate-record record session-id)
                      records))
               ((= line-end (point-max))
                nil)
               (t
                (signal 'chat-user-input-invalid
                        (list "invalid ledger line" file
                              (line-number-at-pos))))))
            (forward-line 1)))))
    (sort records
          (lambda (left right)
            (< (or (alist-get 'sequence left) 0)
               (or (alist-get 'sequence right) 0))))))

(defun chat-user-input--last-sequence (session-or-id)
  "Return the last durable sequence for SESSION-OR-ID."
  (let ((last 0))
    (dolist (record (chat-user-input--read-records session-or-id))
      (setq last (max last (or (alist-get 'sequence record) 0))))
    last))

(defun chat-user-input--next-sequence (session-or-id)
  "Return the next sequence for SESSION-OR-ID."
  (let* ((session-id (chat-user-input--session-id session-or-id))
         (last (or (gethash session-id chat-user-input--sequences)
                   (puthash session-id
                            (chat-user-input--last-sequence session-id)
                            chat-user-input--sequences))))
    (puthash session-id (1+ last) chat-user-input--sequences)))

(defun chat-user-input--current-segment (session-or-id incoming-bytes)
  "Return writable segment for SESSION-OR-ID and INCOMING-BYTES."
  (let* ((session-id (chat-user-input--session-id session-or-id))
         (manifest (chat-user-input--manifest session-id))
         (segments (alist-get 'segments manifest))
         (name (car (last segments)))
         (file (expand-file-name name (chat-user-input-directory session-id))))
    (when (and (file-exists-p file)
               (> (+ (file-attribute-size (file-attributes file)) incoming-bytes)
                  chat-user-input-segment-max-bytes))
      (setq name (chat-user-input--segment-name (1+ (length segments))))
      (setf (alist-get 'segments manifest) (append segments (list name)))
      (chat-user-input--atomic-json-write
       (chat-user-input--manifest-file session-id) manifest)
      (setq file (expand-file-name name
                                   (chat-user-input-directory session-id))))
    file))

(defun chat-user-input--rebuild-index (session-or-id)
  "Rebuild and return the small atomic index for SESSION-OR-ID."
  (let* ((session-id (chat-user-input--session-id session-or-id))
         (records (chat-user-input--read-records session-id))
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
                             (chat-user-input--segment-files session-id))))))
      (chat-user-input--atomic-json-write
       (chat-user-input--index-file session-id) index)
      index)))

(defun chat-user-input--index (session-or-id &optional expected-last)
  "Return a valid index for SESSION-OR-ID.
Rebuild when it is absent, invalid or does not match EXPECTED-LAST."
  (let* ((session-id (chat-user-input--session-id session-or-id))
         (index (chat-user-input--read-json
                 (chat-user-input--index-file session-id)))
         (cached-last (and index (alist-get 'lastSequence index))))
    (if (and
         (condition-case nil
             (progn
               (chat-user-input--validate-fields
                index chat-user-input-index-fields "index")
               t)
           (chat-user-input-invalid nil))
         (equal (alist-get 'sessionId index) session-id)
         (integerp cached-last)
         (integerp (alist-get 'entryCount index))
         (integerp (alist-get 'segmentCount index))
         (or (null expected-last) (= cached-last expected-last)))
        index
      (chat-user-input--rebuild-index session-id))))

(defun chat-user-input--advance-index (session-or-id record index)
  "Advance SESSION-OR-ID INDEX after appending RECORD."
  (let* ((session-id (chat-user-input--session-id session-or-id))
         (index (copy-tree index)))
    (setf (alist-get 'lastSequence index) (alist-get 'sequence record)
          (alist-get 'segmentCount index)
          (length (chat-user-input--segment-files session-id)))
    (when (equal (alist-get 'recordType record) "entry")
      (setf (alist-get 'entryCount index)
            (1+ (or (alist-get 'entryCount index) 0))))
    (chat-user-input--atomic-json-write
     (chat-user-input--index-file session-id) index)))

(defun chat-user-input--append (session-or-id record)
  "Append RECORD to SESSION-OR-ID and refresh its index."
  (let* ((session-id (chat-user-input--session-id session-or-id))
         (line (concat (json-encode record) "\n"))
         (file (chat-user-input--current-segment session-id
                                                 (string-bytes line)))
         (index (chat-user-input--index
                 session-id (1- (alist-get 'sequence record))))
         (coding-system-for-write 'utf-8))
    (make-directory (file-name-directory file) t)
    (write-region line nil file t 'silent)
    (chat-user-input--advance-index session-id record index)
    record))

(defun chat-user-input--attachment-references (parts)
  "Return durable attachment references from PARTS."
  (delq nil
        (mapcar
         (lambda (part)
           (when (memq (chat-content-part-type part) '(image file))
             `((type . ,(symbol-name (chat-content-part-type part)))
               (attachmentId . ,(chat-content-part-attachment-id part))
               (name . ,(chat-content-part-name part))
               (mimeType . ,(chat-content-part-mime-type part))
               (size . ,(chat-content-part-size part))
               (sha256 . ,(chat-content-part-sha256 part)))))
         parts)))

(defun chat-user-input--line-count (text)
  "Return the number of logical lines in TEXT."
  (if (string-empty-p text) 0 (1+ (cl-count ?\n text))))

(defun chat-user-input--new-id (message-id)
  "Return a new input id, incorporating MESSAGE-ID when available."
  (let ((suffix (or (and (chat-user-input--safe-id-p message-id) message-id)
                    (format "%s-%d" (format-time-string "%Y%m%d%H%M%S")
                            (random most-positive-fixnum)))))
    (concat "input-" suffix)))

(defun chat-user-input--entry-to-record (entry)
  "Return the JSON record for ENTRY."
  `((recordType . "entry")
    (inputId . ,(chat-user-input-entry-id entry))
    (revision . ,(chat-user-input-entry-revision entry))
    (sequence . ,(chat-user-input-entry-sequence entry))
    (sessionId . ,(chat-user-input-entry-session-id entry))
    (messageId . ,(chat-user-input-entry-message-id entry))
    (topicId . ,(chat-user-input-entry-topic-id entry))
    (turnId . ,(chat-user-input-entry-turn-id entry))
    (taskId . ,(chat-user-input-entry-task-id entry))
    (goalId . ,(chat-user-input-entry-goal-id entry))
    (planId . ,(chat-user-input-entry-plan-id entry))
    (intakeId . ,(chat-user-input-entry-intake-id entry))
    (receivedAtMs . ,(chat-user-input-entry-received-at-ms entry))
    (timezoneOffset . ,(chat-user-input-entry-timezone-offset entry))
    (text . ,(chat-user-input-entry-text entry))
    (dispatchText . ,(chat-user-input-entry-dispatch-text entry))
    (contentDigest . ,(chat-user-input-entry-content-digest entry))
    (utf8Bytes . ,(chat-user-input-entry-utf8-bytes entry))
    (characters . ,(chat-user-input-entry-characters entry))
    (lines . ,(chat-user-input-entry-lines entry))
    (tokenEstimate . ,(chat-user-input-entry-token-estimate entry))
    (action . ,(symbol-name (chat-user-input-entry-action entry)))
    (outcome . ,(symbol-name (chat-user-input-entry-outcome entry)))
    (commandName . ,(chat-user-input-entry-command-name entry))
    (attachmentReferences . ,(chat-user-input-entry-attachment-references entry))
    (modelProvider . ,(and (chat-user-input-entry-model-provider entry)
                           (symbol-name
                            (chat-user-input-entry-model-provider entry))))
    (modelName . ,(chat-user-input-entry-model-name entry))
    (dispatchMetadata . ,(chat-user-input-entry-dispatch-metadata entry))
    (sourceSurface . ,(chat-user-input-entry-source-surface entry))
    (relatedInputIds . ,(chat-user-input-entry-related-input-ids entry))
    (policyId . ,(chat-user-input-entry-policy-id entry))
    (checkpointId . ,(chat-user-input-entry-checkpoint-id entry))
    (requestId . ,(chat-user-input-entry-request-id entry))
    (errorEventId . ,(chat-user-input-entry-error-event-id entry))))

(defun chat-user-input--record-to-entry (record &optional transition)
  "Return an entry decoded from RECORD and optional latest TRANSITION."
  (let ((session-id (alist-get 'sessionId record)))
    (chat-user-input--validate-record record session-id)
    (when transition
      (chat-user-input--validate-record transition session-id)
      (unless (equal (alist-get 'inputId record)
                     (alist-get 'inputId transition))
        (signal 'chat-user-input-invalid
                (list "transition inputId mismatch"
                      (alist-get 'inputId record)
                      (alist-get 'inputId transition)))))
    (chat-user-input-entry-create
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
     :action (chat-user-input--enum (alist-get 'action record)
                                    chat-user-input-actions "action")
     :outcome (chat-user-input--enum
               (or (and transition (alist-get 'outcome transition))
                   (alist-get 'outcome record))
               chat-user-input-outcomes "outcome")
     :command-name (alist-get 'commandName record)
     :attachment-references (alist-get 'attachmentReferences record)
     :model-provider (chat-user-input--symbol (alist-get 'modelProvider record))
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

(cl-defun chat-user-input-record
    (session-or-id text &key parts message-id topic-id turn-id task-id goal-id
                   plan-id action outcome command-name source-surface
                   related-input-ids policy-id checkpoint-id request-id
                   error-event-id model-provider model-name dispatch-text
                   dispatch-metadata)
  "Record accepted TEXT and typed PARTS before dispatch.
Returns the new `chat-user-input-entry'."
  (let* ((session-id (chat-user-input--session-id session-or-id))
         (text (or text ""))
         (parts (chat-content-parts-normalize text parts))
         (action (or action 'send))
         (outcome (or outcome 'recorded)))
    (unless (memq action chat-user-input-actions)
      (signal 'chat-user-input-invalid (list "action" action)))
    (unless (memq outcome chat-user-input-outcomes)
      (signal 'chat-user-input-invalid (list "outcome" outcome)))
    (let* ((id (chat-user-input--new-id message-id))
           (entry
            (chat-user-input-entry-create
             :id id :revision 1
             :sequence (chat-user-input--next-sequence session-id)
             :session-id session-id :message-id message-id :topic-id topic-id
             :turn-id turn-id :task-id task-id :goal-id goal-id :plan-id plan-id
             :received-at-ms (round (* 1000 (float-time)))
             :timezone-offset (format-time-string "%z")
             :text text :dispatch-text (or dispatch-text text)
             :content-digest (secure-hash 'sha256 text)
             :utf8-bytes (string-bytes text) :characters (length text)
             :lines (chat-user-input--line-count text)
             :token-estimate (and (fboundp 'chat-context-count-tokens)
                                  (chat-context-count-tokens text))
             :action action :outcome outcome :command-name command-name
             :attachment-references
             (chat-user-input--attachment-references parts)
             :model-provider model-provider :model-name model-name
             :dispatch-metadata (copy-tree dispatch-metadata)
             :source-surface (or source-surface "chat")
             :related-input-ids related-input-ids :policy-id policy-id
             :checkpoint-id checkpoint-id :request-id request-id
             :error-event-id error-event-id)))
      (chat-user-input--append session-id
                               (chat-user-input--entry-to-record entry))
      entry)))

(defun chat-user-input--latest-projection (session-or-id)
  "Return latest entries for SESSION-OR-ID keyed by input id."
  (let ((entries (make-hash-table :test 'equal))
        (transitions (make-hash-table :test 'equal)))
    (dolist (record (chat-user-input--read-records session-or-id))
      (pcase (alist-get 'recordType record)
        ("entry" (puthash (alist-get 'inputId record) record entries))
        ("transition"
         (puthash (alist-get 'inputId record) record transitions))))
    (let (result)
      (maphash
       (lambda (id record)
         (push (chat-user-input--record-to-entry
                record (gethash id transitions))
               result))
       entries)
      (sort result
            (lambda (left right)
              (> (chat-user-input-entry-sequence left)
                 (chat-user-input-entry-sequence right)))))))

(defun chat-user-input-get (session-or-id input-id)
  "Return INPUT-ID from SESSION-OR-ID, or nil."
  (seq-find (lambda (entry)
              (equal input-id (chat-user-input-entry-id entry)))
            (chat-user-input--latest-projection session-or-id)))

(cl-defun chat-user-input-transition
    (session-or-id input-id expected-revision outcome
                   &key intake-id policy-id checkpoint-id request-id error-event-id)
  "Append an OUTCOME transition for INPUT-ID at EXPECTED-REVISION."
  (let* ((session-id (chat-user-input--session-id session-or-id))
         (entry (chat-user-input-get session-id input-id)))
    (unless entry
      (signal 'chat-user-input-not-found (list input-id)))
    (unless (= expected-revision (chat-user-input-entry-revision entry))
      (signal 'chat-user-input-stale
              (list input-id expected-revision
                    (chat-user-input-entry-revision entry))))
    (unless (memq outcome chat-user-input-outcomes)
      (signal 'chat-user-input-invalid (list "outcome" outcome)))
    (let ((record
           `((recordType . "transition")
             (inputId . ,input-id)
             (revision . ,(1+ expected-revision))
             (sequence . ,(chat-user-input--next-sequence session-id))
             (sessionId . ,session-id)
             (timestampMs . ,(round (* 1000 (float-time))))
             (outcome . ,(symbol-name outcome))
             ;; Every transition is a complete latest projection.  Readers
             ;; intentionally need only the last transition, so omitting a
             ;; value here would erase evidence attached by an earlier one.
             (intakeId . ,(or intake-id
                              (chat-user-input-entry-intake-id entry)))
             (policyId . ,(or policy-id
                              (chat-user-input-entry-policy-id entry)))
             (checkpointId . ,(or checkpoint-id
                                  (chat-user-input-entry-checkpoint-id entry)))
             (requestId . ,(or request-id
                               (chat-user-input-entry-request-id entry)))
             (errorEventId . ,(or error-event-id
                                   (chat-user-input-entry-error-event-id
                                    entry))))))
      (chat-user-input--append session-id record)
      (chat-user-input-get session-id input-id))))

(defun chat-user-input-content-parts (entry)
  "Rebuild durable attachment parts referenced by user input ENTRY."
  (unless (chat-user-input-entry-p entry)
    (signal 'chat-user-input-invalid (list "entry" entry)))
  (mapcar
   (lambda (reference)
     (chat-content-part-validate
      (chat-content-part-create
       :type (chat-user-input--symbol (alist-get 'type reference))
       :attachment-id (alist-get 'attachmentId reference)
       :name (alist-get 'name reference)
       :mime-type (alist-get 'mimeType reference)
       :size (alist-get 'size reference)
       :sha256 (alist-get 'sha256 reference))))
   (chat-user-input-entry-attachment-references entry)))

(cl-defun chat-user-input-query
    (session-or-id &key input-id before-sequence after-sequence action outcome
                   exact-text terms (limit chat-user-input-default-query-limit))
  "Return a bounded metadata-first query result for SESSION-OR-ID.
Results are newest first.  Full text remains available only through the
explicit `chat-user-input-get' operation."
  (let* ((limit (max 1 (min chat-user-input-hard-query-limit limit)))
         (terms (mapcar #'downcase (or terms nil)))
         (matches
          (seq-filter
           (lambda (entry)
             (and (or (null input-id)
                      (equal input-id (chat-user-input-entry-id entry)))
                  (or (null before-sequence)
                      (< (chat-user-input-entry-sequence entry)
                         before-sequence))
                  (or (null after-sequence)
                      (> (chat-user-input-entry-sequence entry)
                         after-sequence))
                  (or (null action)
                      (eq action (chat-user-input-entry-action entry)))
                  (or (null outcome)
                      (eq outcome (chat-user-input-entry-outcome entry)))
                  (or (null exact-text)
                      (equal exact-text (chat-user-input-entry-text entry)))
                  (or (null terms)
                      (let ((haystack
                             (downcase (chat-user-input-entry-text entry))))
                        (cl-every (lambda (term)
                                    (string-match-p (regexp-quote term) haystack))
                                  terms)))))
           (chat-user-input--latest-projection session-or-id)))
         (returned (seq-take matches limit))
         (omitted (max 0 (- (length matches) (length returned)))))
    (list :entries
          (mapcar
           (lambda (entry)
             (list :id (chat-user-input-entry-id entry)
                   :revision (chat-user-input-entry-revision entry)
                   :sequence (chat-user-input-entry-sequence entry)
                   :received-at-ms
                   (chat-user-input-entry-received-at-ms entry)
                   :action (chat-user-input-entry-action entry)
                   :outcome (chat-user-input-entry-outcome entry)
                   :command-name (chat-user-input-entry-command-name entry)
                   :content-digest (chat-user-input-entry-content-digest entry)
                   :characters (chat-user-input-entry-characters entry)
                   :utf8-bytes (chat-user-input-entry-utf8-bytes entry)
                   :attachment-count
                   (length
                    (chat-user-input-entry-attachment-references entry))
                   :excerpt
                   (truncate-string-to-width
                    (chat-user-input-entry-text entry) 512 nil nil t)))
           returned)
          :omitted omitted
          :next-cursor
          (and (> omitted 0)
               (chat-user-input-entry-sequence (car (last returned)))))))

(defun chat-user-input-reset-cache (&optional session-id)
  "Forget sequence cache for SESSION-ID, or for every session when nil."
  (if session-id
      (remhash session-id chat-user-input--sequences)
    (clrhash chat-user-input--sequences)))

(provide 'chat-user-input)
;;; chat-user-input.el ends here
