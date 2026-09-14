;;; chat-content.el --- Typed message content and attachments -*- lexical-binding: t -*-

;; Copyright (C) 2026 chat.el contributors
;; License: 1PL (One Public License) - https://license.pub/1pl/

;;; Commentary:

;; Typed content parts are the canonical message content.  Ordinary text is a
;; derived projection, while binary payloads live outside session JSONL files
;; and are addressed by content hash.

;;; Code:

(require 'cl-lib)
(require 'json)
(require 'mailcap)
(require 'seq)
(require 'subr-x)

(defgroup chat-content nil
  "Typed message content and durable attachments."
  :group 'chat)

(defconst chat-content-part-types
  '(text image file reasoning tool-call tool-result)
  "Content part types understood by the runtime.")

(defconst chat-content-part-fields
  '(type text attachmentId name mimeType size sha256 metadata)
  "Exact fields in one durable content part.")

(defconst chat-content-artifact-producers '(assistant tool)
  "Runtime producers allowed to create generated artifacts.")

(defconst chat-content-assistant-provenance-fields
  '(producer sessionId runId)
  "Exact fields in assistant-generated artifact provenance.")

(defconst chat-content-tool-provenance-fields
  '(producer sessionId runId toolCallId)
  "Exact fields in tool-generated artifact provenance.")

(defcustom chat-attachment-directory
  (expand-file-name "attachments/" (expand-file-name "~/.chat/"))
  "Content-addressed attachment storage directory."
  :type 'directory
  :group 'chat-content)

(defcustom chat-attachment-max-bytes (* 25 1024 1024)
  "Largest file copied into the local attachment store."
  :type 'integer
  :group 'chat-content)

(define-error 'chat-content-invalid-part "Invalid content part")
(define-error 'chat-content-attachment-too-large "Attachment is too large")
(define-error 'chat-content-attachment-missing "Attachment payload is missing")

(cl-defstruct
    (chat-content-part
     (:constructor
      chat-content-part-create
      (&key type text attachment-id name mime-type size sha256 metadata)))
  "One exact message content part."
  type text attachment-id name mime-type size sha256 metadata)

(cl-defstruct
    (chat-content-tool-output
     (:constructor chat-content-tool-output-create (&key text parts)))
  "One tool result with bounded model text and durable generated parts."
  text parts)

(cl-defstruct
    (chat-content-provider-part
     (:constructor
      chat-content-provider-part-create
      (&key type text bytes name mime-type)))
  "One transient provider output part before durable ownership is assigned."
  type text bytes name mime-type)

(defun chat-content--canonical-object (object allowed label)
  "Return OBJECT with ALLOWED keys canonicalized, or signal for LABEL."
  (unless (proper-list-p object)
    (signal 'chat-content-invalid-part
            (list (format "%s is not an object" label))))
  (let (result)
    (dolist (entry object)
      (unless (consp entry)
        (signal 'chat-content-invalid-part
                (list (format "%s has a malformed field" label))))
      (let ((key (chat-content--closed-symbol (car entry) allowed)))
        (unless key
          (signal 'chat-content-invalid-part
                  (list (format "%s has unknown field: %S"
                                label (car entry)))))
        (push (cons key (cdr entry)) result)))
    (nreverse result)))

(defun chat-content--validate-object-fields (object fields label)
  "Return OBJECT canonicalized with every FIELDS member exactly once."
  (let* ((object (chat-content--canonical-object object fields label))
         (keys (mapcar #'car object)))
    (dolist (field fields)
      (unless (= 1 (seq-count (lambda (key) (eq key field)) keys))
        (signal 'chat-content-invalid-part
                (list (format "%s must contain field exactly once: %S"
                              label field)))))
    object))

(defun chat-content--closed-symbol (value allowed)
  "Return VALUE as a member of ALLOWED without interning unknown strings."
  (cond
   ((memq value allowed) value)
   ((stringp value)
    (seq-find (lambda (candidate)
                (equal value (symbol-name candidate)))
              allowed))))

(defun chat-content--safe-display-string-p (value)
  "Return non-nil when VALUE is a nonempty string without control bytes."
  (and (stringp value)
       (not (string-empty-p value))
       (cl-every (lambda (character)
                   (and (>= character 32) (/= character 127)))
                 value)))

(defun chat-content--bounded-id-p (value)
  "Return non-nil when VALUE is a bounded durable identity."
  (and (chat-content--safe-display-string-p value)
       (<= (length value) 256)))

(defun chat-content-artifact-provenance-create
    (producer session-id run-id &optional tool-call-id)
  "Return validated provenance for a generated artifact.

PRODUCER is `assistant' or `tool'.  SESSION-ID and RUN-ID are required.
TOOL-CALL-ID is required exactly for tool-produced artifacts."
  (let ((producer (chat-content--closed-symbol
                   producer chat-content-artifact-producers)))
    (unless (and (memq producer chat-content-artifact-producers)
                 (chat-content--bounded-id-p session-id)
                 (chat-content--bounded-id-p run-id)
                 (if (eq producer 'tool)
                     (chat-content--bounded-id-p tool-call-id)
                   (null tool-call-id)))
      (signal 'chat-content-invalid-part
              (list "invalid artifact provenance")))
    (delq nil
          `((producer . ,(symbol-name producer))
            (sessionId . ,session-id)
            (runId . ,run-id)
            ,(when tool-call-id (cons 'toolCallId tool-call-id))))))

(defun chat-content--artifact-provenance-normalize (value)
  "Return validated generated artifact provenance VALUE."
  (let* ((value (chat-content--canonical-object
                 value chat-content-tool-provenance-fields
                 "artifact provenance"))
         (keys (mapcar #'car value)))
    (unless (= 1 (seq-count (lambda (key) (eq key 'producer)) keys))
      (signal 'chat-content-invalid-part
              (list "artifact provenance must contain producer exactly once")))
    (let* ((producer (chat-content--closed-symbol
                      (alist-get 'producer value)
                      chat-content-artifact-producers))
           (expected-keys
            (if (eq producer 'tool)
                chat-content-tool-provenance-fields
              chat-content-assistant-provenance-fields))
           (value (chat-content--validate-object-fields
                   value expected-keys "artifact provenance")))
      (chat-content-artifact-provenance-create
       producer
       (alist-get 'sessionId value)
       (alist-get 'runId value)
       (alist-get 'toolCallId value)))))

(defun chat-content-artifact-metadata
    (producer session-id run-id &optional tool-call-id)
  "Return exact attachment metadata for a generated artifact."
  `((provenance .
                ,(chat-content-artifact-provenance-create
                  producer session-id run-id tool-call-id))))

(defun chat-content--attachment-metadata-normalize (metadata)
  "Return validated attachment METADATA without path-bearing extensions."
  (cond
   ((null metadata) nil)
   (t
    (let ((metadata (chat-content--validate-object-fields
                     metadata '(provenance) "attachment metadata")))
      `((provenance .
                    ,(chat-content--artifact-provenance-normalize
                      (alist-get 'provenance metadata))))))))

(defun chat-content--safe-name (name)
  "Return NAME with control characters replaced for transcript display."
  (let ((safe (apply #'string
                     (mapcar (lambda (character)
                               (if (or (< character 32) (= character 127))
                                   ?_
                                 character))
                             (string-to-list name)))))
    (if (string-empty-p safe) "attachment" safe)))

(defun chat-content--artifact-name-p (value)
  "Return non-nil when VALUE is a display name rather than a local path."
  (and (chat-content--safe-display-string-p value)
       (not (string-match-p "[/\\\\]" value))
       (not (member value '("." "..")))))

(defun chat-content-part-validate (part)
  "Validate and return PART."
  (unless (chat-content-part-p part)
    (signal 'chat-content-invalid-part (list part)))
  (let ((type (chat-content--closed-symbol
               (chat-content-part-type part) chat-content-part-types)))
    (unless (memq type chat-content-part-types)
      (signal 'chat-content-invalid-part (list "type" type)))
    (setf (chat-content-part-type part) type)
    (pcase type
      ((or 'text 'reasoning 'tool-result)
       (unless (stringp (chat-content-part-text part))
         (signal 'chat-content-invalid-part (list type "requires text"))))
      ((or 'image 'file)
       (let ((attachment-id (chat-content-part-attachment-id part))
             (mime-type (chat-content-part-mime-type part)))
         (unless (and (stringp attachment-id)
                      (string-match-p "\\`[0-9a-f]\\{64\\}\\'" attachment-id)
                      (equal attachment-id (chat-content-part-sha256 part))
                      (chat-content--safe-display-string-p
                       (chat-content-part-name part))
                      (chat-content--safe-display-string-p mime-type)
                      (or (eq type 'file)
                          (string-prefix-p "image/" mime-type))
                      (integerp (chat-content-part-size part))
                      (>= (chat-content-part-size part) 0))
           (signal 'chat-content-invalid-part
                   (list type "requires a content-addressed attachment")))
         (setf (chat-content-part-metadata part)
               (chat-content--attachment-metadata-normalize
                (chat-content-part-metadata part)))))))
  part)

(defun chat-content-text-part (text &optional metadata)
  "Return a validated text part for TEXT and optional METADATA."
  (chat-content-part-validate
   (chat-content-part-create :type 'text :text text :metadata metadata)))

(defun chat-content-part-to-json (part)
  "Return JSON-friendly data for PART."
  (chat-content-part-validate part)
  `((type . ,(symbol-name (chat-content-part-type part)))
    (text . ,(chat-content-part-text part))
    (attachmentId . ,(chat-content-part-attachment-id part))
    (name . ,(chat-content-part-name part))
    (mimeType . ,(chat-content-part-mime-type part))
    (size . ,(chat-content-part-size part))
    (sha256 . ,(chat-content-part-sha256 part))
    (metadata . ,(chat-content-part-metadata part))))

(defun chat-content-part-from-json (data)
  "Return a validated content part decoded from DATA."
  (let ((data (chat-content--validate-object-fields
               data chat-content-part-fields "content part")))
    (chat-content-part-validate
     (chat-content-part-create
      :type (chat-content--closed-symbol
             (alist-get 'type data) chat-content-part-types)
      :text (alist-get 'text data)
      :attachment-id (alist-get 'attachmentId data)
      :name (alist-get 'name data)
      :mime-type (alist-get 'mimeType data)
      :size (alist-get 'size data)
      :sha256 (alist-get 'sha256 data)
      :metadata (alist-get 'metadata data)))))

(defun chat-content-parts-normalize (content parts)
  "Return validated PARTS, falling back to text CONTENT."
  (let ((parts (cond ((vectorp parts) (append parts nil))
                     ((listp parts) parts)
                     ((null parts) nil)
                     (t (list parts)))))
    (if parts
        (mapcar (lambda (part)
                  (chat-content-part-validate
                   (if (chat-content-part-p part)
                       part
                     (chat-content-part-from-json part))))
                parts)
      (when (stringp content)
        (list (chat-content-text-part content))))))

(defun chat-content-parts-text (parts)
  "Return the ordinary text projection of PARTS."
  (mapconcat
   #'identity
   (delq nil
         (mapcar (lambda (part)
                   (when (eq (chat-content-part-type part) 'text)
                     (chat-content-part-text part)))
                 parts))
   ""))

(defun chat-content-parts-with-text (parts text)
  "Return PARTS with ordinary text parts replaced by TEXT."
  (let ((non-text
         (seq-remove (lambda (part)
                       (eq (chat-content-part-type part) 'text))
                     parts)))
    (if (string-empty-p (or text ""))
        non-text
      (cons (chat-content-text-part text) non-text))))

(defun chat-content-parts-reconcile-text (parts text)
  "Return PARTS with their text projection reconciled to TEXT.

Provider output order is retained.  TEXT may remove trailing provider text or
append a suffix such as a verification summary; unrelated rewrites fail
instead of silently moving artifacts around."
  (let* ((parts (chat-content-parts-normalize nil parts))
         (source (chat-content-parts-text parts))
         (base (string-trim-right source))
         (target (or text ""))
         (prefix
          (cond
           ((equal source target) source)
           ((string-prefix-p base target) base)
           ((string-prefix-p target source) target)
           (t
            (signal 'chat-content-invalid-part
                    '("message text does not match ordered content parts")))))
         (remaining (length prefix))
         reconciled)
    (dolist (part parts)
      (if (eq (chat-content-part-type part) 'text)
          (let* ((value (chat-content-part-text part))
                 (count (min remaining (length value))))
            (when (> count 0)
              (push (chat-content-text-part
                     (substring value 0 count)
                     (chat-content-part-metadata part))
                    reconciled))
            (setq remaining (- remaining count)))
        (push part reconciled)))
    (unless (zerop remaining)
      (signal 'chat-content-invalid-part
              '("message text prefix exceeds content parts")))
    (setq reconciled (nreverse reconciled))
    (let ((suffix (substring target (length prefix))))
      (if (string-empty-p suffix)
          reconciled
        (append reconciled (list (chat-content-text-part suffix)))))))

(defun chat-content-parts-modalities (parts)
  "Return the distinct input modalities required by PARTS."
  (delete-dups
   (mapcar (lambda (part)
             (pcase (chat-content-part-type part)
               ('image 'image)
               ('file 'file)
               (_ 'text)))
           parts)))

(defun chat-content-provider-part-validate (part)
  "Validate and return transient provider output PART."
  (unless (chat-content-provider-part-p part)
    (signal 'chat-content-invalid-part '("invalid provider output part")))
  (pcase (chat-content-provider-part-type part)
    ('text
     (unless (and (stringp (chat-content-provider-part-text part))
                  (null (chat-content-provider-part-bytes part))
                  (null (chat-content-provider-part-name part))
                  (null (chat-content-provider-part-mime-type part)))
       (signal 'chat-content-invalid-part
               '("provider text part contains invalid fields"))))
    ((or 'image 'file)
     (let ((bytes (chat-content-provider-part-bytes part)))
       (unless (and (stringp bytes)
                    (<= (string-bytes bytes) chat-attachment-max-bytes)
                    (chat-content--artifact-name-p
                     (chat-content-provider-part-name part))
                    (chat-content--safe-display-string-p
                     (chat-content-provider-part-mime-type part))
                    (null (chat-content-provider-part-text part)))
         (signal 'chat-content-invalid-part
                 '("provider artifact part contains invalid fields")))))
    (_
     (signal 'chat-content-invalid-part
             (list "unsupported provider output type"
                   (chat-content-provider-part-type part)))))
  part)

(defun chat-content-provider-text-part (text)
  "Return a validated transient provider text part for TEXT."
  (chat-content-provider-part-validate
   (chat-content-provider-part-create :type 'text :text text)))

(defun chat-content-provider-artifact-part
    (base64 name mime-type &optional type)
  "Decode BASE64 into a validated transient provider artifact part.

NAME is display-only.  MIME-TYPE is required and TYPE is inferred as `image'
or `file' when omitted.  Encoded input is bounded before decoding."
  (unless (and (stringp base64)
               (<= (length base64)
                   (* 4 (ceiling chat-attachment-max-bytes 3))))
    (signal 'chat-content-attachment-too-large
            (list (and (stringp base64) (length base64))
                  chat-attachment-max-bytes)))
  (let ((bytes
         (condition-case nil
             (base64-decode-string base64)
           (error
            (signal 'chat-content-invalid-part
                    '("provider artifact is not valid base64"))))))
    (unless (equal base64 (base64-encode-string bytes t))
      (signal 'chat-content-invalid-part
              '("provider artifact is not canonical base64")))
    (chat-content-provider-part-validate
     (chat-content-provider-part-create
      :type (chat-content--attachment-type type mime-type)
      :bytes bytes :name name :mime-type mime-type))))

(defun chat-content-provider-parts-normalize (parts)
  "Return validated transient provider output PARTS."
  (mapcar #'chat-content-provider-part-validate
          (cond ((vectorp parts) (append parts nil))
                ((listp parts) parts)
                ((null parts) nil)
                (t (list parts)))))

(defun chat-content-provider-parts-text (parts)
  "Return the ordinary text projection of transient provider PARTS."
  (mapconcat
   (lambda (part)
     (if (eq (chat-content-provider-part-type part) 'text)
         (chat-content-provider-part-text part)
       ""))
   (chat-content-provider-parts-normalize parts)
   ""))

(defun chat-content-materialize-provider-parts
    (parts session-id run-id)
  "Store transient provider PARTS for SESSION-ID and RUN-ID.

The returned list contains only durable `chat-content-part' values."
  (let ((provenance
         (chat-content-artifact-provenance-create
          'assistant session-id run-id)))
    (mapcar
     (lambda (part)
       (pcase (chat-content-provider-part-type part)
         ('text (chat-content-text-part
                 (chat-content-provider-part-text part)))
         ((or 'image 'file)
          (chat-content-attach-artifact
           (chat-content-provider-part-bytes part)
           (chat-content-provider-part-name part)
           (chat-content-provider-part-mime-type part)
           provenance
           (chat-content-provider-part-type part)))))
     (chat-content-provider-parts-normalize parts))))

(defun chat-content-tool-output-validate (output)
  "Validate and return generated tool OUTPUT."
  (unless (and (chat-content-tool-output-p output)
               (stringp (chat-content-tool-output-text output)))
    (signal 'chat-content-invalid-part '("invalid tool output")))
  (let ((parts
         (chat-content-parts-normalize
          nil (chat-content-tool-output-parts output))))
    (dolist (part parts)
      (let* ((type (chat-content-part-type part))
             (metadata (chat-content-part-metadata part))
             (provenance (and metadata (alist-get 'provenance metadata))))
        (unless (and (memq type '(image file))
                     (equal "tool" (alist-get 'producer provenance)))
          (signal 'chat-content-invalid-part
                  '("tool output parts require tool provenance")))))
    (setf (chat-content-tool-output-text output)
          (substring-no-properties (chat-content-tool-output-text output))
          (chat-content-tool-output-parts output) parts))
  output)

(defun chat-content--file-size (file)
  "Return FILE size in bytes, signaling when it is unavailable."
  (let ((attributes (file-attributes file 'string)))
    (unless (and attributes (not (eq t (car attributes))))
      (error "Attachment is not a regular file: %s" file))
    (file-attribute-size attributes)))

(defun chat-content--file-sha256 (file)
  "Return FILE's SHA-256 digest after its size has been bounded."
  (with-temp-buffer
    (set-buffer-multibyte nil)
    (insert-file-contents-literally file)
    (secure-hash 'sha256 (current-buffer))))

(defun chat-content--mime-type (file)
  "Return a best-effort MIME type for FILE."
  (or (and-let* ((extension (file-name-extension file)))
        (mailcap-extension-to-mime (downcase extension)))
      "application/octet-stream"))

(defun chat-content--attachment-type (type mime-type)
  "Return validated attachment TYPE for MIME-TYPE."
  (let ((resolved (or type
                      (if (string-prefix-p "image/" mime-type)
                          'image
                        'file))))
    (unless (memq resolved '(image file))
      (signal 'chat-content-invalid-part
              (list "attachment type" resolved)))
    resolved))

(defun chat-content-attachment-path (attachment-id)
  "Return the local payload path for ATTACHMENT-ID."
  (expand-file-name "content"
                    (expand-file-name attachment-id
                                      chat-attachment-directory)))

(defun chat-content-part-file (part)
  "Return PART's local attachment path, signaling when it is absent."
  (chat-content-part-validate part)
  (let ((file (chat-content-attachment-path
               (chat-content-part-attachment-id part))))
    (unless (file-regular-p file)
      (signal 'chat-content-attachment-missing
              (list (chat-content-part-attachment-id part) file)))
    (let ((actual-size (chat-content--file-size file)))
      (unless (and (= actual-size (chat-content-part-size part))
                   (<= actual-size chat-attachment-max-bytes))
        (signal 'chat-content-invalid-part
                (list "attachment size mismatch"
                      (chat-content-part-size part) actual-size)))
      (let ((actual-sha256 (chat-content--file-sha256 file)))
        (unless (equal actual-sha256
                       (chat-content-part-attachment-id part))
          (signal 'chat-content-invalid-part
                  (list "attachment digest mismatch"
                        (chat-content-part-attachment-id part)
                        actual-sha256)))))
    file))

(defun chat-content--commit-attachment
    (temp name mime-type type metadata)
  "Commit bounded TEMP bytes and return their durable attachment part."
  (let ((stored-size (chat-content--file-size temp)))
    (when (> stored-size chat-attachment-max-bytes)
      (signal 'chat-content-attachment-too-large
              (list stored-size chat-attachment-max-bytes)))
    (let* ((sha256 (chat-content--file-sha256 temp))
           (target (chat-content-attachment-path sha256))
           (part
            (chat-content-part-validate
             (chat-content-part-create
              :type (chat-content--attachment-type type mime-type)
              :attachment-id sha256
              :name (chat-content--safe-name name)
              :mime-type mime-type
              :size stored-size
              :sha256 sha256
              :metadata metadata))))
      (make-directory (file-name-directory target) t)
      (unless (file-exists-p target)
        (rename-file temp target t))
      (chat-content-part-file part)
      part)))

(defun chat-content-attach-file (file &optional type)
  "Copy FILE into durable storage and return an image or file part.

TYPE may be `image' or `file'.  When omitted it is inferred from MIME type."
  (let* ((file (expand-file-name file))
         (size (chat-content--file-size file)))
    (when (> size chat-attachment-max-bytes)
      (signal 'chat-content-attachment-too-large
              (list file size chat-attachment-max-bytes)))
    (let ((mime-type (chat-content--mime-type file)))
      (make-directory chat-attachment-directory t)
      (let ((temp (make-temp-file
                   (expand-file-name ".attachment-"
                                     chat-attachment-directory))))
        (unwind-protect
            (progn
              ;; Address the copied snapshot, not a source that may change
              ;; between hashing and copying.
              (copy-file file temp t)
              (chat-content--commit-attachment
               temp (file-name-nondirectory file) mime-type type nil))
          (when (file-exists-p temp)
            (delete-file temp)))))))

(defun chat-content-attach-artifact
    (bytes name mime-type provenance &optional type)
  "Store generated BYTES and return a durable artifact content part.

NAME is display-only, MIME-TYPE is explicit, and PROVENANCE must come from
`chat-content-artifact-provenance-create'.  TYPE may be `image' or `file'."
  (unless (and (stringp bytes)
               (chat-content--artifact-name-p name)
               (chat-content--safe-display-string-p mime-type))
    (signal 'chat-content-invalid-part
            (list "artifact bytes, name and MIME type are required")))
  (let ((size (string-bytes bytes)))
    (when (> size chat-attachment-max-bytes)
      (signal 'chat-content-attachment-too-large
              (list size chat-attachment-max-bytes)))
    (make-directory chat-attachment-directory t)
    (let ((temp (make-temp-file
                 (expand-file-name ".artifact-" chat-attachment-directory))))
      (unwind-protect
          (progn
            (with-temp-buffer
              (set-buffer-multibyte nil)
              (insert (encode-coding-string bytes 'binary t))
              (let ((coding-system-for-write 'binary))
                (write-region (point-min) (point-max) temp nil 'silent)))
            (chat-content--commit-attachment
             temp name mime-type type `((provenance . ,provenance))))
        (when (file-exists-p temp)
          (delete-file temp))))))

(defun chat-content-part-base64 (part)
  "Return PART's attachment payload as unibyte base64 text."
  (with-temp-buffer
    (set-buffer-multibyte nil)
    (insert-file-contents-literally (chat-content-part-file part))
    (base64-encode-string (buffer-string) t)))

(defun chat-content-part-text-file-p (part)
  "Return non-nil when file PART can be represented as text."
  (and (eq (chat-content-part-type part) 'file)
       (let ((mime (chat-content-part-mime-type part)))
         (or (string-prefix-p "text/" mime)
             (member mime '("application/json"
                            "application/xml"
                            "application/javascript"))))))

(defun chat-content-part-file-text (part)
  "Return textual attachment PART as a decoded string."
  (unless (chat-content-part-text-file-p part)
    (error "Attachment is not a text file: %s"
           (chat-content-part-name part)))
  (with-temp-buffer
    (insert-file-contents (chat-content-part-file part))
    (buffer-string)))

(defun chat-content-part-file-prompt (part)
  "Return textual file PART as a named prompt block."
  (format "Attachment: %s\n\n%s"
          (chat-content-part-name part)
          (chat-content-part-file-text part)))

(defun chat-content-part-required-modality (part)
  "Return the model input modality required by PART."
  (pcase (chat-content-part-type part)
    ('image 'image)
    ('file (if (chat-content-part-text-file-p part) 'text 'file))
    (_ 'text)))

(provide 'chat-content)
;;; chat-content.el ends here
