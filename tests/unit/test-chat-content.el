;;; test-chat-content.el --- Typed content and attachment tests -*- lexical-binding: t -*-

(require 'ert)
(require 'test-helper)
(require 'chat-content)

(ert-deftest chat-content-text-input-normalizes-to-one-typed-part ()
  "Current text input gains the canonical typed-content projection."
  (let ((parts (chat-content-parts-normalize "hello" nil)))
    (should (= (length parts) 1))
    (should (eq (chat-content-part-type (car parts)) 'text))
    (should (equal (chat-content-parts-text parts) "hello"))))

(ert-deftest chat-content-part-json-round-trip-keeps-exact-fields ()
  "Typed parts preserve their contract across JSON-shaped data."
  (let* ((part (chat-content-text-part "hello" '((language . "en"))))
         (json (chat-content-part-to-json part))
         (loaded (chat-content-part-from-json json)))
    (should-not (assq 'schemaVersion json))
    (should (equal (mapcar #'car json) chat-content-part-fields))
    (should (eq (chat-content-part-type loaded) 'text))
    (should (equal (chat-content-part-text loaded) "hello"))
    (should (equal (chat-content-part-metadata loaded)
                   '((language . "en"))))))

(ert-deftest chat-content-part-refuses-versioned-records ()
  "A former version envelope is invalid instead of selecting an old reader."
  (should-error
   (chat-content-part-from-json
    '((schemaVersion . 1)
      (type . "text") (text . "old") (attachmentId)
      (name) (mimeType) (size) (sha256) (metadata)))
   :type 'chat-content-invalid-part))

(ert-deftest chat-content-part-requires-exact-fields ()
  "Unknown, missing, and duplicate fields cannot enter durable content."
  (let ((valid '((type . "text") (text . "hello") (attachmentId)
                 (name) (mimeType) (size) (sha256) (metadata))))
    (should-error
     (chat-content-part-from-json (append valid '((extra . t))))
     :type 'chat-content-invalid-part)
    (should-error
     (chat-content-part-from-json (butlast valid))
     :type 'chat-content-invalid-part)
    (should-error
     (chat-content-part-from-json (cons '(type . "text") valid))
     :type 'chat-content-invalid-part)))

(ert-deftest chat-content-part-does-not-intern-unknown-types ()
  "Invalid persisted values cannot grow the process symbol table."
  (let ((type-name "chat-content-unknown-type-904e9367"))
    (should-not (intern-soft type-name))
    (should-error
     (chat-content-part-from-json
      `((type . ,type-name) (text . "bad") (attachmentId)
        (name) (mimeType) (size) (sha256) (metadata)))
     :type 'chat-content-invalid-part)
    (should-not (intern-soft type-name))))

(ert-deftest chat-content-attachment-store-is-durable-and-deduplicated ()
  "Equal attachment bytes resolve to one content-addressed payload."
  (chat-test-with-temp-dir
   (let* ((chat-attachment-directory (expand-file-name "attachments/" temp-dir))
          (source-a (expand-file-name "a.txt" temp-dir))
          (source-b (expand-file-name "b.txt" temp-dir)))
     (with-temp-file source-a (insert "same bytes"))
     (with-temp-file source-b (insert "same bytes"))
     (let ((left (chat-content-attach-file source-a))
           (right (chat-content-attach-file source-b)))
       (should (eq (chat-content-part-type left) 'file))
       (should (equal (chat-content-part-attachment-id left)
                      (chat-content-part-attachment-id right)))
       (should (file-regular-p (chat-content-part-file left)))
       (should (equal (chat-content-part-file-text left) "same bytes"))))))

(ert-deftest chat-content-attachment-limit-fails-before-copying ()
  "Oversized input is rejected before it enters durable storage."
  (chat-test-with-temp-dir
   (let* ((chat-attachment-directory (expand-file-name "attachments/" temp-dir))
          (chat-attachment-max-bytes 3)
          (source (expand-file-name "large.txt" temp-dir)))
     (with-temp-file source (insert "four"))
     (should-error (chat-content-attach-file source)
                   :type 'chat-content-attachment-too-large)
     (should-not (file-directory-p chat-attachment-directory)))))

(ert-deftest chat-content-attachment-id-cannot-escape-the-store ()
  "A session cannot turn an attachment reference into an arbitrary file read."
  (should-error
   (chat-content-part-validate
    (chat-content-part-create
     :type 'file :attachment-id "../../etc/passwd" :name "passwd"
     :mime-type "text/plain" :size 1 :sha256 "../../etc/passwd"))
   :type 'chat-content-invalid-part))

(ert-deftest chat-content-image-parts-require-an-image-mime-type ()
  "An image display claim cannot carry an unrelated MIME type."
  (let ((digest (make-string 64 ?a)))
    (should-error
     (chat-content-part-validate
      (chat-content-part-create
       :type 'image :attachment-id digest :name "report.txt"
       :mime-type "text/plain" :size 1 :sha256 digest))
     :type 'chat-content-invalid-part)))

(ert-deftest chat-content-resolve-rejects-a-size-mismatch ()
  "A changed or forged payload is rejected before request encoding reads it."
  (chat-test-with-temp-dir
   (let* ((chat-attachment-directory (expand-file-name "attachments/" temp-dir))
          (source (expand-file-name "stable.txt" temp-dir)))
     (with-temp-file source (insert "stable"))
     (let ((part (chat-content-attach-file source)))
       (setf (chat-content-part-size part) 999)
       (should-error (chat-content-part-file part)
                     :type 'chat-content-invalid-part)))))

(ert-deftest chat-content-resolve-rejects-an-equal-size-digest-mismatch ()
  "Content-addressed payloads reject equal-size tampering before encoding."
  (chat-test-with-temp-dir
   (let* ((chat-attachment-directory (expand-file-name "attachments/" temp-dir))
          (source (expand-file-name "stable.txt" temp-dir)))
     (with-temp-file source (insert "stable"))
     (let* ((part (chat-content-attach-file source))
            (stored (chat-content-attachment-path
                     (chat-content-part-attachment-id part))))
       (with-temp-file stored (insert "forged"))
       (should (= (chat-content-part-size part)
                  (chat-content--file-size stored)))
       (should-error (chat-content-part-file part)
                     :type 'chat-content-invalid-part)))))

(ert-deftest chat-content-generated-artifact-persists-exact-provenance ()
  "Generated bytes persist by digest without source paths or binary JSON."
  (chat-test-with-temp-dir
   (let* ((chat-attachment-directory (expand-file-name "attachments/" temp-dir))
          (provenance
           (chat-content-artifact-provenance-create
            'tool "session-1" "run-1" "call-1"))
          (part
           (chat-content-attach-artifact
            (encode-coding-string "\x89PNG\r\n\x1a\n" 'binary t)
            "chart.png" "image/png" provenance))
          (json (json-encode (chat-content-part-to-json part)))
          (loaded
           (chat-content-part-from-json
            (json-parse-string json :object-type 'alist
                               :array-type 'list))))
     (should (eq 'image (chat-content-part-type loaded)))
     (should (= 8 (chat-content-part-size loaded)))
     (should (equal provenance
                    (alist-get 'provenance
                               (chat-content-part-metadata loaded))))
     (should (file-regular-p (chat-content-part-file loaded)))
     (should-not (string-match-p (regexp-quote temp-dir) json))
     (should-not
      (string-match-p "\\\"\\(?:data\\|bytes\\|base64\\)\\\"" json)))))

(ert-deftest chat-content-generated-artifact-requires-exact-provenance ()
  "Generated artifact metadata rejects ambiguous or path-bearing fields."
  (should-error
   (chat-content-artifact-provenance-create
    'tool "session-1" "run-1" nil)
   :type 'chat-content-invalid-part)
  (should-error
   (chat-content-artifact-provenance-create
    'assistant "session-1" "run-1" "call-1")
   :type 'chat-content-invalid-part)
  (chat-test-with-temp-dir
   (let ((chat-attachment-directory (expand-file-name "attachments/" temp-dir)))
     (should-error
      (chat-content-attach-artifact
       "secret" "/private/tmp/result.txt" "text/plain"
       (chat-content-artifact-provenance-create
        'assistant "session-1" "run-1"))
      :type 'chat-content-invalid-part)))
  (should-error
   (chat-content-part-validate
    (chat-content-part-create
     :type 'file
     :attachment-id (make-string 64 ?a)
     :name "result.txt"
     :mime-type "text/plain"
     :size 4
     :sha256 (make-string 64 ?a)
     :metadata
     '((provenance . ((producer . "assistant")
                      (sessionId . "session-1")
                      (runId . "run-1")))
       (sourcePath . "/private/tmp/result.txt"))))
   :type 'chat-content-invalid-part))

(ert-deftest chat-content-generated-artifact-refuses-versioned-provenance ()
  "Former provenance envelopes are not accepted as current state."
  (let ((digest (make-string 64 ?a)))
    (should-error
     (chat-content-part-validate
      (chat-content-part-create
       :type 'file
       :attachment-id digest
       :name "result.txt"
       :mime-type "text/plain"
       :size 4
       :sha256 digest
       :metadata
       '((provenance . ((schemaVersion . 1)
                        (producer . "assistant")
                        (sessionId . "session-1")
                        (runId . "run-1"))))))
     :type 'chat-content-invalid-part)))

(ert-deftest chat-content-tool-output-requires-generated-tool-parts ()
  "Tool outputs retain only file/image parts carrying tool provenance."
  (chat-test-with-temp-dir
   (let* ((chat-attachment-directory (expand-file-name "attachments/" temp-dir))
          (part
           (chat-content-attach-artifact
            "report" "report.txt" "text/plain"
            (chat-content-artifact-provenance-create
             'tool "session-1" "run-1" "call-1")))
          (output
           (chat-content-tool-output-validate
            (chat-content-tool-output-create
             :text (propertize "saved" 'face 'bold)
             :parts (list part)))))
     (should (equal "saved" (chat-content-tool-output-text output)))
     (should-not
      (text-properties-at 0 (chat-content-tool-output-text output)))
     (should (equal (list part) (chat-content-tool-output-parts output)))
     (should-error
      (chat-content-tool-output-validate
       (chat-content-tool-output-create
        :text "bad" :parts (list (chat-content-text-part "inline"))))
      :type 'chat-content-invalid-part))))

(ert-deftest chat-content-materializes-ordered-provider-artifacts ()
  "Provider bytes become ordered, assistant-owned durable parts."
  (chat-test-with-temp-dir
   (let* ((chat-attachment-directory (expand-file-name "attachments/" temp-dir))
          (parts
           (list
            (chat-content-provider-text-part "before")
            (chat-content-provider-artifact-part
             (base64-encode-string "image bytes" t)
             "chart.png" "image/png")
            (chat-content-provider-text-part "after")
            (chat-content-provider-artifact-part
             (base64-encode-string "file bytes" t)
             "report.bin" "application/octet-stream")))
          (durable
           (chat-content-materialize-provider-parts
            parts "session-provider" "run-provider")))
     (should (equal '(text image text file)
                    (mapcar #'chat-content-part-type durable)))
     (should (equal "beforeafter" (chat-content-parts-text durable)))
     (dolist (part (seq-filter
                    (lambda (part)
                      (memq (chat-content-part-type part) '(image file)))
                    durable))
       (should
        (equal
         '((producer . "assistant")
           (sessionId . "session-provider")
           (runId . "run-provider"))
         (alist-get 'provenance (chat-content-part-metadata part))))))))

(ert-deftest chat-content-provider-artifact-rejects-invalid-or-oversized-base64 ()
  "Provider output is bounded and decoded before durable storage begins."
  (let ((chat-attachment-max-bytes 64))
    (should-error
     (chat-content-provider-artifact-part
      "not base64!" "bad.bin" "application/octet-stream")
     :type 'chat-content-invalid-part))
  (let ((chat-attachment-max-bytes 3))
    (should-error
     (chat-content-provider-artifact-part
      (base64-encode-string "four" t) "large.bin"
      "application/octet-stream")
     :type 'chat-content-attachment-too-large)))

(ert-deftest chat-content-reconciles-text-without-moving-artifacts ()
  "Trailing text edits retain the provider's mixed-part order."
  (chat-test-with-temp-dir
   (let* ((chat-attachment-directory (expand-file-name "attachments/" temp-dir))
          (artifact
           (chat-content-attach-artifact
            "bytes" "chart.png" "image/png"
            (chat-content-artifact-provenance-create
             'assistant "session-order" "run-order")))
          (parts (list (chat-content-text-part "before") artifact
                       (chat-content-text-part "after  \n")))
          (reconciled
           (chat-content-parts-reconcile-text
            parts "beforeafter\n\nverified")))
     (should (equal '(text image text text)
                    (mapcar #'chat-content-part-type reconciled)))
     (should (eq artifact (nth 1 reconciled)))
     (should (equal "beforeafter\n\nverified"
                    (chat-content-parts-text reconciled))))))

(provide 'test-chat-content)
;;; test-chat-content.el ends here
