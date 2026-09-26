;;; che-content.el --- Typed message content and attachments -*- lexical-binding: t -*-

;; Copyright (C) 2026 che contributors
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

(defgroup che-content nil
  "Typed message content and durable attachments."
  :group 'chat)

(defconst che-content-part-types
  '(text image file reasoning tool-call tool-result)
  "Content part types understood by the runtime.")

(defconst che-content-part-fields
  '(type text attachmentId name mimeType size sha256 metadata)
  "Exact fields in one durable content part.")

(defconst che-content-artifact-producers '(assistant tool)
  "Runtime producers allowed to create generated artifacts.")

(defconst che-content-assistant-provenance-fields
  '(producer sessionId runId)
  "Exact fields in assistant-generated artifact provenance.")

(defconst che-content-tool-provenance-fields
  '(producer sessionId runId toolCallId)
  "Exact fields in tool-generated artifact provenance.")

(defcustom che-attachment-directory
  (expand-file-name "attachments/" (expand-file-name "~/.che/"))
  "Content-addressed attachment storage directory."
  :type 'directory
  :group 'che-content)

(defcustom che-attachment-max-bytes (* 25 1024 1024)
  "Largest file copied into the local attachment store."
  :type 'integer
  :group 'che-content)

(define-error 'che-content-invalid-part "Invalid content part")
(define-error 'che-content-attachment-too-large "Attachment is too large")
(define-error 'che-content-attachment-missing "Attachment payload is missing")

(cl-defstruct
    (che-content-part
     (:constructor
      che-content-part-create
      (&key type text attachment-id name mime-type size sha256 metadata)))
  "One exact message content part."
  type text attachment-id name mime-type size sha256 metadata)

(cl-defstruct
    (che-content-tool-output
     (:constructor che-content-tool-output-create (&key text parts)))
  "One tool result with bounded model text and durable generated parts."
  text parts)

(cl-defstruct
    (che-content-provider-part
     (:constructor
      che-content-provider-part-create
      (&key type text bytes name mime-type)))
  "One transient provider output part before durable ownership is assigned."
  type text bytes name mime-type)

(defun che-content--canonical-object (object allowed label)
  "Return OBJECT with ALLOWED keys canonicalized, or signal for LABEL."
  (unless (proper-list-p object)
    (signal 'che-content-invalid-part
            (list (format "%s is not an object" label))))
  (let (result)
    (dolist (entry object)
      (unless (consp entry)
        (signal 'che-content-invalid-part
                (list (format "%s has a malformed field" label))))
      (let ((key (che-content--closed-symbol (car entry) allowed)))
        (unless key
          (signal 'che-content-invalid-part
                  (list (format "%s has unknown field: %S"
                                label (car entry)))))
        (push (cons key (cdr entry)) result)))
    (nreverse result)))

(defun che-content--validate-object-fields (object fields label)
  "Return OBJECT canonicalized with every FIELDS member exactly once."
  (let* ((object (che-content--canonical-object object fields label))
         (keys (mapcar #'car object)))
    (dolist (field fields)
      (unless (= 1 (seq-count (lambda (key) (eq key field)) keys))
        (signal 'che-content-invalid-part
                (list (format "%s must contain field exactly once: %S"
                              label field)))))
    object))

(defun che-content--closed-symbol (value allowed)
  "Return VALUE as a member of ALLOWED without interning unknown strings."
  (cond
   ((memq value allowed) value)
   ((stringp value)
    (seq-find (lambda (candidate)
                (equal value (symbol-name candidate)))
              allowed))))

(defun che-content--safe-display-string-p (value)
  "Return non-nil when VALUE is a nonempty string without control bytes."
  (and (stringp value)
       (not (string-empty-p value))
       (cl-every (lambda (character)
                   (and (>= character 32) (/= character 127)))
                 value)))

(defun che-content--bounded-id-p (value)
  "Return non-nil when VALUE is a bounded durable identity."
  (and (che-content--safe-display-string-p value)
       (<= (length value) 256)))

(defun che-content-artifact-provenance-create
    (producer session-id run-id &optional tool-call-id)
  "Return validated provenance for a generated artifact.

PRODUCER is `assistant' or `tool'.  SESSION-ID and RUN-ID are required.
TOOL-CALL-ID is required exactly for tool-produced artifacts."
  (let ((producer (che-content--closed-symbol
                   producer che-content-artifact-producers)))
    (unless (and (memq producer che-content-artifact-producers)
                 (che-content--bounded-id-p session-id)
                 (che-content--bounded-id-p run-id)
                 (if (eq producer 'tool)
                     (che-content--bounded-id-p tool-call-id)
                   (null tool-call-id)))
      (signal 'che-content-invalid-part
              (list "invalid artifact provenance")))
    (delq nil
          `((producer . ,(symbol-name producer))
            (sessionId . ,session-id)
            (runId . ,run-id)
            ,(when tool-call-id (cons 'toolCallId tool-call-id))))))

(defun che-content--artifact-provenance-normalize (value)
  "Return validated generated artifact provenance VALUE."
  (let* ((value (che-content--canonical-object
                 value che-content-tool-provenance-fields
                 "artifact provenance"))
         (keys (mapcar #'car value)))
    (unless (= 1 (seq-count (lambda (key) (eq key 'producer)) keys))
      (signal 'che-content-invalid-part
              (list "artifact provenance must contain producer exactly once")))
    (let* ((producer (che-content--closed-symbol
                      (alist-get 'producer value)
                      che-content-artifact-producers))
           (expected-keys
            (if (eq producer 'tool)
                che-content-tool-provenance-fields
              che-content-assistant-provenance-fields))
           (value (che-content--validate-object-fields
                   value expected-keys "artifact provenance")))
      (che-content-artifact-provenance-create
       producer
       (alist-get 'sessionId value)
       (alist-get 'runId value)
       (alist-get 'toolCallId value)))))

(defun che-content-artifact-metadata
    (producer session-id run-id &optional tool-call-id)
  "Return exact attachment metadata for a generated artifact."
  `((provenance .
                ,(che-content-artifact-provenance-create
                  producer session-id run-id tool-call-id))))

(defun che-content--attachment-metadata-normalize (metadata)
  "Return validated attachment METADATA without path-bearing extensions."
  (cond
   ((null metadata) nil)
   (t
    (let ((metadata (che-content--validate-object-fields
                     metadata '(provenance) "attachment metadata")))
      `((provenance .
                    ,(che-content--artifact-provenance-normalize
                      (alist-get 'provenance metadata))))))))

(defun che-content--safe-name (name)
  "Return NAME with control characters replaced for transcript display."
  (let ((safe (apply #'string
                     (mapcar (lambda (character)
                               (if (or (< character 32) (= character 127))
                                   ?_
                                 character))
                             (string-to-list name)))))
    (if (string-empty-p safe) "attachment" safe)))

(defun che-content--artifact-name-p (value)
  "Return non-nil when VALUE is a display name rather than a local path."
  (and (che-content--safe-display-string-p value)
       (not (string-match-p "[/\\\\]" value))
       (not (member value '("." "..")))))

(defun che-content-part-validate (part)
  "Validate and return PART."
  (unless (che-content-part-p part)
    (signal 'che-content-invalid-part (list part)))
  (let ((type (che-content--closed-symbol
               (che-content-part-type part) che-content-part-types)))
    (unless (memq type che-content-part-types)
      (signal 'che-content-invalid-part (list "type" type)))
    (setf (che-content-part-type part) type)
    (pcase type
      ((or 'text 'reasoning 'tool-result)
       (unless (stringp (che-content-part-text part))
         (signal 'che-content-invalid-part (list type "requires text"))))
      ((or 'image 'file)
       (let ((attachment-id (che-content-part-attachment-id part))
             (mime-type (che-content-part-mime-type part)))
         (unless (and (stringp attachment-id)
                      (string-match-p "\\`[0-9a-f]\\{64\\}\\'" attachment-id)
                      (equal attachment-id (che-content-part-sha256 part))
                      (che-content--safe-display-string-p
                       (che-content-part-name part))
                      (che-content--safe-display-string-p mime-type)
                      (or (eq type 'file)
                          (string-prefix-p "image/" mime-type))
                      (integerp (che-content-part-size part))
                      (>= (che-content-part-size part) 0))
           (signal 'che-content-invalid-part
                   (list type "requires a content-addressed attachment")))
         (setf (che-content-part-metadata part)
               (che-content--attachment-metadata-normalize
                (che-content-part-metadata part)))))))
  part)

(defun che-content-text-part (text &optional metadata)
  "Return a validated text part for TEXT and optional METADATA."
  (che-content-part-validate
   (che-content-part-create :type 'text :text text :metadata metadata)))

(defun che-content-part-to-json (part)
  "Return JSON-friendly data for PART."
  (che-content-part-validate part)
  `((type . ,(symbol-name (che-content-part-type part)))
    (text . ,(che-content-part-text part))
    (attachmentId . ,(che-content-part-attachment-id part))
    (name . ,(che-content-part-name part))
    (mimeType . ,(che-content-part-mime-type part))
    (size . ,(che-content-part-size part))
    (sha256 . ,(che-content-part-sha256 part))
    (metadata . ,(che-content-part-metadata part))))

(defun che-content-part-from-json (data)
  "Return a validated content part decoded from DATA."
  (let ((data (che-content--validate-object-fields
               data che-content-part-fields "content part")))
    (che-content-part-validate
     (che-content-part-create
      :type (che-content--closed-symbol
             (alist-get 'type data) che-content-part-types)
      :text (alist-get 'text data)
      :attachment-id (alist-get 'attachmentId data)
      :name (alist-get 'name data)
      :mime-type (alist-get 'mimeType data)
      :size (alist-get 'size data)
      :sha256 (alist-get 'sha256 data)
      :metadata (alist-get 'metadata data)))))

(defun che-content-parts-normalize (content parts)
  "Return validated PARTS, falling back to text CONTENT."
  (let ((parts (cond ((vectorp parts) (append parts nil))
                     ((listp parts) parts)
                     ((null parts) nil)
                     (t (list parts)))))
    (if parts
        (mapcar (lambda (part)
                  (che-content-part-validate
                   (if (che-content-part-p part)
                       part
                     (che-content-part-from-json part))))
                parts)
      (when (stringp content)
        (list (che-content-text-part content))))))

(defun che-content-parts-text (parts)
  "Return the ordinary text projection of PARTS."
  (mapconcat
   #'identity
   (delq nil
         (mapcar (lambda (part)
                   (when (eq (che-content-part-type part) 'text)
                     (che-content-part-text part)))
                 parts))
   ""))

(defun che-content-parts-with-text (parts text)
  "Return PARTS with ordinary text parts replaced by TEXT."
  (let ((non-text
         (seq-remove (lambda (part)
                       (eq (che-content-part-type part) 'text))
                     parts)))
    (if (string-empty-p (or text ""))
        non-text
      (cons (che-content-text-part text) non-text))))

(defun che-content-parts-reconcile-text (parts text)
  "Return PARTS with their text projection reconciled to TEXT.

Provider output order is retained.  TEXT may remove trailing provider text or
append a suffix such as a verification summary; unrelated rewrites fail
instead of silently moving artifacts around."
  (let* ((parts (che-content-parts-normalize nil parts))
         (source (che-content-parts-text parts))
         (base (string-trim-right source))
         (target (or text ""))
         (prefix
          (cond
           ((equal source target) source)
           ((string-prefix-p base target) base)
           ((string-prefix-p target source) target)
           (t
            (signal 'che-content-invalid-part
                    '("message text does not match ordered content parts")))))
         (remaining (length prefix))
         reconciled)
    (dolist (part parts)
      (if (eq (che-content-part-type part) 'text)
          (let* ((value (che-content-part-text part))
                 (count (min remaining (length value))))
            (when (> count 0)
              (push (che-content-text-part
                     (substring value 0 count)
                     (che-content-part-metadata part))
                    reconciled))
            (setq remaining (- remaining count)))
        (push part reconciled)))
    (unless (zerop remaining)
      (signal 'che-content-invalid-part
              '("message text prefix exceeds content parts")))
    (setq reconciled (nreverse reconciled))
    (let ((suffix (substring target (length prefix))))
      (if (string-empty-p suffix)
          reconciled
        (append reconciled (list (che-content-text-part suffix)))))))

(defun che-content-parts-modalities (parts)
  "Return the distinct input modalities required by PARTS."
  (delete-dups
   (mapcar (lambda (part)
             (pcase (che-content-part-type part)
               ('image 'image)
               ('file 'file)
               (_ 'text)))
           parts)))

(defun che-content-provider-part-validate (part)
  "Validate and return transient provider output PART."
  (unless (che-content-provider-part-p part)
    (signal 'che-content-invalid-part '("invalid provider output part")))
  (pcase (che-content-provider-part-type part)
    ('text
     (unless (and (stringp (che-content-provider-part-text part))
                  (null (che-content-provider-part-bytes part))
                  (null (che-content-provider-part-name part))
                  (null (che-content-provider-part-mime-type part)))
       (signal 'che-content-invalid-part
               '("provider text part contains invalid fields"))))
    ((or 'image 'file)
     (let ((bytes (che-content-provider-part-bytes part)))
       (unless (and (stringp bytes)
                    (<= (string-bytes bytes) che-attachment-max-bytes)
                    (che-content--artifact-name-p
                     (che-content-provider-part-name part))
                    (che-content--safe-display-string-p
                     (che-content-provider-part-mime-type part))
                    (null (che-content-provider-part-text part)))
         (signal 'che-content-invalid-part
                 '("provider artifact part contains invalid fields")))))
    (_
     (signal 'che-content-invalid-part
             (list "unsupported provider output type"
                   (che-content-provider-part-type part)))))
  part)

(defun che-content-provider-text-part (text)
  "Return a validated transient provider text part for TEXT."
  (che-content-provider-part-validate
   (che-content-provider-part-create :type 'text :text text)))

(defun che-content-provider-artifact-part
    (base64 name mime-type &optional type)
  "Decode BASE64 into a validated transient provider artifact part.

NAME is display-only.  MIME-TYPE is required and TYPE is inferred as `image'
or `file' when omitted.  Encoded input is bounded before decoding."
  (unless (and (stringp base64)
               (<= (length base64)
                   (* 4 (ceiling che-attachment-max-bytes 3))))
    (signal 'che-content-attachment-too-large
            (list (and (stringp base64) (length base64))
                  che-attachment-max-bytes)))
  (let ((bytes
         (condition-case nil
             (base64-decode-string base64)
           (error
            (signal 'che-content-invalid-part
                    '("provider artifact is not valid base64"))))))
    (unless (equal base64 (base64-encode-string bytes t))
      (signal 'che-content-invalid-part
              '("provider artifact is not canonical base64")))
    (che-content-provider-part-validate
     (che-content-provider-part-create
      :type (che-content--attachment-type type mime-type)
      :bytes bytes :name name :mime-type mime-type))))

(defun che-content-provider-parts-normalize (parts)
  "Return validated transient provider output PARTS."
  (mapcar #'che-content-provider-part-validate
          (cond ((vectorp parts) (append parts nil))
                ((listp parts) parts)
                ((null parts) nil)
                (t (list parts)))))

(defun che-content-provider-parts-text (parts)
  "Return the ordinary text projection of transient provider PARTS."
  (mapconcat
   (lambda (part)
     (if (eq (che-content-provider-part-type part) 'text)
         (che-content-provider-part-text part)
       ""))
   (che-content-provider-parts-normalize parts)
   ""))

(defun che-content-materialize-provider-parts
    (parts session-id run-id)
  "Store transient provider PARTS for SESSION-ID and RUN-ID.

The returned list contains only durable `che-content-part' values."
  (let ((provenance
         (che-content-artifact-provenance-create
          'assistant session-id run-id)))
    (mapcar
     (lambda (part)
       (pcase (che-content-provider-part-type part)
         ('text (che-content-text-part
                 (che-content-provider-part-text part)))
         ((or 'image 'file)
          (che-content-attach-artifact
           (che-content-provider-part-bytes part)
           (che-content-provider-part-name part)
           (che-content-provider-part-mime-type part)
           provenance
           (che-content-provider-part-type part)))))
     (che-content-provider-parts-normalize parts))))

(defun che-content-tool-output-validate (output)
  "Validate and return generated tool OUTPUT."
  (unless (and (che-content-tool-output-p output)
               (stringp (che-content-tool-output-text output)))
    (signal 'che-content-invalid-part '("invalid tool output")))
  (let ((parts
         (che-content-parts-normalize
          nil (che-content-tool-output-parts output))))
    (dolist (part parts)
      (let* ((type (che-content-part-type part))
             (metadata (che-content-part-metadata part))
             (provenance (and metadata (alist-get 'provenance metadata))))
        (unless (and (memq type '(image file))
                     (equal "tool" (alist-get 'producer provenance)))
          (signal 'che-content-invalid-part
                  '("tool output parts require tool provenance")))))
    (setf (che-content-tool-output-text output)
          (substring-no-properties (che-content-tool-output-text output))
          (che-content-tool-output-parts output) parts))
  output)

(defun che-content--file-size (file)
  "Return FILE size in bytes, signaling when it is unavailable."
  (let ((attributes (file-attributes file 'string)))
    (unless (and attributes (not (eq t (car attributes))))
      (error "Attachment is not a regular file: %s" file))
    (file-attribute-size attributes)))

(defun che-content--file-sha256 (file)
  "Return FILE's SHA-256 digest after its size has been bounded."
  (with-temp-buffer
    (set-buffer-multibyte nil)
    (insert-file-contents-literally file)
    (secure-hash 'sha256 (current-buffer))))

(defun che-content--mime-type (file)
  "Return a best-effort MIME type for FILE."
  (or (and-let* ((extension (file-name-extension file)))
        (mailcap-extension-to-mime (downcase extension)))
      "application/octet-stream"))

(defun che-content--attachment-type (type mime-type)
  "Return validated attachment TYPE for MIME-TYPE."
  (let ((resolved (or type
                      (if (string-prefix-p "image/" mime-type)
                          'image
                        'file))))
    (unless (memq resolved '(image file))
      (signal 'che-content-invalid-part
              (list "attachment type" resolved)))
    resolved))

(defun che-content-attachment-path (attachment-id)
  "Return the local payload path for ATTACHMENT-ID."
  (expand-file-name "content"
                    (expand-file-name attachment-id
                                      che-attachment-directory)))

(defun che-content-part-file (part)
  "Return PART's local attachment path, signaling when it is absent."
  (che-content-part-validate part)
  (let ((file (che-content-attachment-path
               (che-content-part-attachment-id part))))
    (unless (file-regular-p file)
      (signal 'che-content-attachment-missing
              (list (che-content-part-attachment-id part) file)))
    (let ((actual-size (che-content--file-size file)))
      (unless (and (= actual-size (che-content-part-size part))
                   (<= actual-size che-attachment-max-bytes))
        (signal 'che-content-invalid-part
                (list "attachment size mismatch"
                      (che-content-part-size part) actual-size)))
      (let ((actual-sha256 (che-content--file-sha256 file)))
        (unless (equal actual-sha256
                       (che-content-part-attachment-id part))
          (signal 'che-content-invalid-part
                  (list "attachment digest mismatch"
                        (che-content-part-attachment-id part)
                        actual-sha256)))))
    file))

(defun che-content--commit-attachment
    (temp name mime-type type metadata)
  "Commit bounded TEMP bytes and return their durable attachment part."
  (let ((stored-size (che-content--file-size temp)))
    (when (> stored-size che-attachment-max-bytes)
      (signal 'che-content-attachment-too-large
              (list stored-size che-attachment-max-bytes)))
    (let* ((sha256 (che-content--file-sha256 temp))
           (target (che-content-attachment-path sha256))
           (part
            (che-content-part-validate
             (che-content-part-create
              :type (che-content--attachment-type type mime-type)
              :attachment-id sha256
              :name (che-content--safe-name name)
              :mime-type mime-type
              :size stored-size
              :sha256 sha256
              :metadata metadata))))
      (make-directory (file-name-directory target) t)
      (unless (file-exists-p target)
        (rename-file temp target t))
      (che-content-part-file part)
      part)))

(defun che-content-attach-file (file &optional type)
  "Copy FILE into durable storage and return an image or file part.

TYPE may be `image' or `file'.  When omitted it is inferred from MIME type."
  (let* ((file (expand-file-name file))
         (size (che-content--file-size file)))
    (when (> size che-attachment-max-bytes)
      (signal 'che-content-attachment-too-large
              (list file size che-attachment-max-bytes)))
    (let ((mime-type (che-content--mime-type file)))
      (make-directory che-attachment-directory t)
      (let ((temp (make-temp-file
                   (expand-file-name ".attachment-"
                                     che-attachment-directory))))
        (unwind-protect
            (progn
              ;; Address the copied snapshot, not a source that may change
              ;; between hashing and copying.
              (copy-file file temp t)
              (che-content--commit-attachment
               temp (file-name-nondirectory file) mime-type type nil))
          (when (file-exists-p temp)
            (delete-file temp)))))))

(defun che-content-attach-artifact
    (bytes name mime-type provenance &optional type)
  "Store generated BYTES and return a durable artifact content part.

NAME is display-only, MIME-TYPE is explicit, and PROVENANCE must come from
`che-content-artifact-provenance-create'.  TYPE may be `image' or `file'."
  (unless (and (stringp bytes)
               (che-content--artifact-name-p name)
               (che-content--safe-display-string-p mime-type))
    (signal 'che-content-invalid-part
            (list "artifact bytes, name and MIME type are required")))
  (let ((size (string-bytes bytes)))
    (when (> size che-attachment-max-bytes)
      (signal 'che-content-attachment-too-large
              (list size che-attachment-max-bytes)))
    (make-directory che-attachment-directory t)
    (let ((temp (make-temp-file
                 (expand-file-name ".artifact-" che-attachment-directory))))
      (unwind-protect
          (progn
            (with-temp-buffer
              (set-buffer-multibyte nil)
              (insert (encode-coding-string bytes 'binary t))
              (let ((coding-system-for-write 'binary))
                (write-region (point-min) (point-max) temp nil 'silent)))
            (che-content--commit-attachment
             temp name mime-type type `((provenance . ,provenance))))
        (when (file-exists-p temp)
          (delete-file temp))))))

(defun che-content-part-base64 (part)
  "Return PART's attachment payload as unibyte base64 text."
  (with-temp-buffer
    (set-buffer-multibyte nil)
    (insert-file-contents-literally (che-content-part-file part))
    (base64-encode-string (buffer-string) t)))

(defun che-content-part-text-file-p (part)
  "Return non-nil when file PART can be represented as text."
  (and (eq (che-content-part-type part) 'file)
       (let ((mime (che-content-part-mime-type part)))
         (or (string-prefix-p "text/" mime)
             (member mime '("application/json"
                            "application/xml"
                            "application/javascript"))))))

(defun che-content-part-file-text (part)
  "Return textual attachment PART as a decoded string."
  (unless (che-content-part-text-file-p part)
    (error "Attachment is not a text file: %s"
           (che-content-part-name part)))
  (with-temp-buffer
    (insert-file-contents (che-content-part-file part))
    (buffer-string)))

(defun che-content-part-file-prompt (part)
  "Return textual file PART as a named prompt block."
  (format "Attachment: %s\n\n%s"
          (che-content-part-name part)
          (che-content-part-file-text part)))

(defun che-content-part-required-modality (part)
  "Return the model input modality required by PART."
  (pcase (che-content-part-type part)
    ('image 'image)
    ('file (if (che-content-part-text-file-p part) 'text 'file))
    (_ 'text)))

(provide 'che-content)
;;; che-content.el ends here
