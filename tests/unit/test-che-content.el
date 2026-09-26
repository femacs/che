;;; test-che-content.el --- Typed content and attachment tests -*- lexical-binding: t -*-

(require 'ert)
(require 'test-helper)
(require 'che-content)

(ert-deftest che-content-text-input-normalizes-to-one-typed-part ()
  "Current text input gains the canonical typed-content projection."
  (let ((parts (che-content-parts-normalize "hello" nil)))
    (should (= (length parts) 1))
    (should (eq (che-content-part-type (car parts)) 'text))
    (should (equal (che-content-parts-text parts) "hello"))))

(ert-deftest che-content-part-json-round-trip-keeps-exact-fields ()
  "Typed parts preserve their contract across JSON-shaped data."
  (let* ((part (che-content-text-part "hello" '((language . "en"))))
         (json (che-content-part-to-json part))
         (loaded (che-content-part-from-json json)))
    (should-not (assq 'schemaVersion json))
    (should (equal (mapcar #'car json) che-content-part-fields))
    (should (eq (che-content-part-type loaded) 'text))
    (should (equal (che-content-part-text loaded) "hello"))
    (should (equal (che-content-part-metadata loaded)
                   '((language . "en"))))))

(ert-deftest che-content-part-refuses-versioned-records ()
  "A former version envelope is invalid instead of selecting an old reader."
  (should-error
   (che-content-part-from-json
    '((schemaVersion . 1)
      (type . "text") (text . "old") (attachmentId)
      (name) (mimeType) (size) (sha256) (metadata)))
   :type 'che-content-invalid-part))

(ert-deftest che-content-part-requires-exact-fields ()
  "Unknown, missing, and duplicate fields cannot enter durable content."
  (let ((valid '((type . "text") (text . "hello") (attachmentId)
                 (name) (mimeType) (size) (sha256) (metadata))))
    (should-error
     (che-content-part-from-json (append valid '((extra . t))))
     :type 'che-content-invalid-part)
    (should-error
     (che-content-part-from-json (butlast valid))
     :type 'che-content-invalid-part)
    (should-error
     (che-content-part-from-json (cons '(type . "text") valid))
     :type 'che-content-invalid-part)))

(ert-deftest che-content-part-does-not-intern-unknown-types ()
  "Invalid persisted values cannot grow the process symbol table."
  (let ((type-name "che-content-unknown-type-904e9367"))
    (should-not (intern-soft type-name))
    (should-error
     (che-content-part-from-json
      `((type . ,type-name) (text . "bad") (attachmentId)
        (name) (mimeType) (size) (sha256) (metadata)))
     :type 'che-content-invalid-part)
    (should-not (intern-soft type-name))))

(ert-deftest che-content-attachment-store-is-durable-and-deduplicated ()
  "Equal attachment bytes resolve to one content-addressed payload."
  (che-test-with-temp-dir
   (let* ((che-attachment-directory (expand-file-name "attachments/" temp-dir))
          (source-a (expand-file-name "a.txt" temp-dir))
          (source-b (expand-file-name "b.txt" temp-dir)))
     (with-temp-file source-a (insert "same bytes"))
     (with-temp-file source-b (insert "same bytes"))
     (let ((left (che-content-attach-file source-a))
           (right (che-content-attach-file source-b)))
       (should (eq (che-content-part-type left) 'file))
       (should (equal (che-content-part-attachment-id left)
                      (che-content-part-attachment-id right)))
       (should (file-regular-p (che-content-part-file left)))
       (should (equal (che-content-part-file-text left) "same bytes"))))))

(ert-deftest che-content-attachment-limit-fails-before-copying ()
  "Oversized input is rejected before it enters durable storage."
  (che-test-with-temp-dir
   (let* ((che-attachment-directory (expand-file-name "attachments/" temp-dir))
          (che-attachment-max-bytes 3)
          (source (expand-file-name "large.txt" temp-dir)))
     (with-temp-file source (insert "four"))
     (should-error (che-content-attach-file source)
                   :type 'che-content-attachment-too-large)
     (should-not (file-directory-p che-attachment-directory)))))

(ert-deftest che-content-attachment-id-cannot-escape-the-store ()
  "A session cannot turn an attachment reference into an arbitrary file read."
  (should-error
   (che-content-part-validate
    (che-content-part-create
     :type 'file :attachment-id "../../etc/passwd" :name "passwd"
     :mime-type "text/plain" :size 1 :sha256 "../../etc/passwd"))
   :type 'che-content-invalid-part))

(ert-deftest che-content-image-parts-require-an-image-mime-type ()
  "An image display claim cannot carry an unrelated MIME type."
  (let ((digest (make-string 64 ?a)))
    (should-error
     (che-content-part-validate
      (che-content-part-create
       :type 'image :attachment-id digest :name "report.txt"
       :mime-type "text/plain" :size 1 :sha256 digest))
     :type 'che-content-invalid-part)))

(ert-deftest che-content-resolve-rejects-a-size-mismatch ()
  "A changed or forged payload is rejected before request encoding reads it."
  (che-test-with-temp-dir
   (let* ((che-attachment-directory (expand-file-name "attachments/" temp-dir))
          (source (expand-file-name "stable.txt" temp-dir)))
     (with-temp-file source (insert "stable"))
     (let ((part (che-content-attach-file source)))
       (setf (che-content-part-size part) 999)
       (should-error (che-content-part-file part)
                     :type 'che-content-invalid-part)))))

(ert-deftest che-content-resolve-rejects-an-equal-size-digest-mismatch ()
  "Content-addressed payloads reject equal-size tampering before encoding."
  (che-test-with-temp-dir
   (let* ((che-attachment-directory (expand-file-name "attachments/" temp-dir))
          (source (expand-file-name "stable.txt" temp-dir)))
     (with-temp-file source (insert "stable"))
     (let* ((part (che-content-attach-file source))
            (stored (che-content-attachment-path
                     (che-content-part-attachment-id part))))
       (with-temp-file stored (insert "forged"))
       (should (= (che-content-part-size part)
                  (che-content--file-size stored)))
       (should-error (che-content-part-file part)
                     :type 'che-content-invalid-part)))))

(ert-deftest che-content-generated-artifact-persists-exact-provenance ()
  "Generated bytes persist by digest without source paths or binary JSON."
  (che-test-with-temp-dir
   (let* ((che-attachment-directory (expand-file-name "attachments/" temp-dir))
          (provenance
           (che-content-artifact-provenance-create
            'tool "session-1" "run-1" "call-1"))
          (part
           (che-content-attach-artifact
            (encode-coding-string "\x89PNG\r\n\x1a\n" 'binary t)
            "chart.png" "image/png" provenance))
          (json (json-encode (che-content-part-to-json part)))
          (loaded
           (che-content-part-from-json
            (json-parse-string json :object-type 'alist
                               :array-type 'list))))
     (should (eq 'image (che-content-part-type loaded)))
     (should (= 8 (che-content-part-size loaded)))
     (should (equal provenance
                    (alist-get 'provenance
                               (che-content-part-metadata loaded))))
     (should (file-regular-p (che-content-part-file loaded)))
     (should-not (string-match-p (regexp-quote temp-dir) json))
     (should-not
      (string-match-p "\\\"\\(?:data\\|bytes\\|base64\\)\\\"" json)))))

(ert-deftest che-content-generated-artifact-requires-exact-provenance ()
  "Generated artifact metadata rejects ambiguous or path-bearing fields."
  (should-error
   (che-content-artifact-provenance-create
    'tool "session-1" "run-1" nil)
   :type 'che-content-invalid-part)
  (should-error
   (che-content-artifact-provenance-create
    'assistant "session-1" "run-1" "call-1")
   :type 'che-content-invalid-part)
  (che-test-with-temp-dir
   (let ((che-attachment-directory (expand-file-name "attachments/" temp-dir)))
     (should-error
      (che-content-attach-artifact
       "secret" "/private/tmp/result.txt" "text/plain"
       (che-content-artifact-provenance-create
        'assistant "session-1" "run-1"))
      :type 'che-content-invalid-part)))
  (should-error
   (che-content-part-validate
    (che-content-part-create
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
   :type 'che-content-invalid-part))

(ert-deftest che-content-generated-artifact-refuses-versioned-provenance ()
  "Former provenance envelopes are not accepted as current state."
  (let ((digest (make-string 64 ?a)))
    (should-error
     (che-content-part-validate
      (che-content-part-create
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
     :type 'che-content-invalid-part)))

(ert-deftest che-content-tool-output-requires-generated-tool-parts ()
  "Tool outputs retain only file/image parts carrying tool provenance."
  (che-test-with-temp-dir
   (let* ((che-attachment-directory (expand-file-name "attachments/" temp-dir))
          (part
           (che-content-attach-artifact
            "report" "report.txt" "text/plain"
            (che-content-artifact-provenance-create
             'tool "session-1" "run-1" "call-1")))
          (output
           (che-content-tool-output-validate
            (che-content-tool-output-create
             :text (propertize "saved" 'face 'bold)
             :parts (list part)))))
     (should (equal "saved" (che-content-tool-output-text output)))
     (should-not
      (text-properties-at 0 (che-content-tool-output-text output)))
     (should (equal (list part) (che-content-tool-output-parts output)))
     (should-error
      (che-content-tool-output-validate
       (che-content-tool-output-create
        :text "bad" :parts (list (che-content-text-part "inline"))))
      :type 'che-content-invalid-part))))

(ert-deftest che-content-materializes-ordered-provider-artifacts ()
  "Provider bytes become ordered, assistant-owned durable parts."
  (che-test-with-temp-dir
   (let* ((che-attachment-directory (expand-file-name "attachments/" temp-dir))
          (parts
           (list
            (che-content-provider-text-part "before")
            (che-content-provider-artifact-part
             (base64-encode-string "image bytes" t)
             "chart.png" "image/png")
            (che-content-provider-text-part "after")
            (che-content-provider-artifact-part
             (base64-encode-string "file bytes" t)
             "report.bin" "application/octet-stream")))
          (durable
           (che-content-materialize-provider-parts
            parts "session-provider" "run-provider")))
     (should (equal '(text image text file)
                    (mapcar #'che-content-part-type durable)))
     (should (equal "beforeafter" (che-content-parts-text durable)))
     (dolist (part (seq-filter
                    (lambda (part)
                      (memq (che-content-part-type part) '(image file)))
                    durable))
       (should
        (equal
         '((producer . "assistant")
           (sessionId . "session-provider")
           (runId . "run-provider"))
         (alist-get 'provenance (che-content-part-metadata part))))))))

(ert-deftest che-content-provider-artifact-rejects-invalid-or-oversized-base64 ()
  "Provider output is bounded and decoded before durable storage begins."
  (let ((che-attachment-max-bytes 64))
    (should-error
     (che-content-provider-artifact-part
      "not base64!" "bad.bin" "application/octet-stream")
     :type 'che-content-invalid-part))
  (let ((che-attachment-max-bytes 3))
    (should-error
     (che-content-provider-artifact-part
      (base64-encode-string "four" t) "large.bin"
      "application/octet-stream")
     :type 'che-content-attachment-too-large)))

(ert-deftest che-content-reconciles-text-without-moving-artifacts ()
  "Trailing text edits retain the provider's mixed-part order."
  (che-test-with-temp-dir
   (let* ((che-attachment-directory (expand-file-name "attachments/" temp-dir))
          (artifact
           (che-content-attach-artifact
            "bytes" "chart.png" "image/png"
            (che-content-artifact-provenance-create
             'assistant "session-order" "run-order")))
          (parts (list (che-content-text-part "before") artifact
                       (che-content-text-part "after  \n")))
          (reconciled
           (che-content-parts-reconcile-text
            parts "beforeafter\n\nverified")))
     (should (equal '(text image text text)
                    (mapcar #'che-content-part-type reconciled)))
     (should (eq artifact (nth 1 reconciled)))
     (should (equal "beforeafter\n\nverified"
                    (che-content-parts-text reconciled))))))

(provide 'test-che-content)
;;; test-che-content.el ends here
