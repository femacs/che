;;; test-che-session-restore-codec.el --- Restoration grammar regression -*- lexical-binding: t -*-

(require 'ert)
(require 'che-session-restore-codec)

(defun che-test-restore-packet (events)
  "Encode independent JSON node EVENTS as exact packet bytes."
  (encode-coding-string (json-encode (vconcat events)) 'utf-8-unix))

(ert-deftest che-restore-codec-independent-chain-vector-and-once-only-finish ()
  (let* ((codec (che-session-restore-codec-create))
         (packet "[[\"record-start\",0],[\"value\",null],[\"record-end\",0]]"))
    (should (equal (che-session-restore-codec-feed codec packet) '(nil)))
    ;; Independent hashlib/uint64 vector, not derived through the implementation.
    (should (equal (che-session-restore-codec-chain-hex codec)
                   "ba152ba2b6d6159d926d2ed15f4e66ea86be91b75e51cae9207e29594b93d3d9"))
    (should (che-session-restore-codec-finish
             codec (length packet) 1 1 (che-session-restore-codec-chain-hex codec)))
    (should-error (che-session-restore-codec-finish codec (length packet) 1 1
                                                   (che-session-restore-codec-chain-hex codec)))
    (should-error (che-session-restore-codec-feed codec packet))))

(ert-deftest che-restore-codec-preserves-json-types-and-split-unicode ()
  (let ((codec (che-session-restore-codec-create)) value)
    (should-not
     (che-session-restore-codec-feed
      codec (che-test-restore-packet
             '(["record-start" 0] ["array-start" 7] ["object-start" 0]
               ["object-end" nil] ["array-start" 0] ["array-end" nil]
               ["value" nil] ["value" :json-false] ["value" t]
               ["string-start" [0 0]] ["string-end" nil]
               ["string-start" [5 10]] ["string-part" "中😀"]))))
    (setq value (car (che-session-restore-codec-feed
                      codec (che-test-restore-packet
                             '(["string-part" "\0  "] ["string-end" nil]
                               ["array-end" nil] ["record-end" 0])))))
    (should (and (vectorp value) (= (length value) 7)))
    (should (hash-table-p (aref value 0)))
    (should (equal (aref value 1) []))
    (should-not (aref value 2))
    (should (eq (aref value 3) :json-false))
    (should (eq (aref value 4) t))
    (should (equal (aref value 5) ""))
    (should (equal (aref value 6) "中😀\0  "))))

(ert-deftest che-restore-codec-rejects-duplicate-null-key-values ()
  (let ((codec (che-session-restore-codec-create)))
    (should-error
     (che-session-restore-codec-feed
      codec (che-test-restore-packet
             '(["record-start" 0] ["object-start" 2]
               ["string-start" [1 1]] ["string-part" "k"] ["string-end" nil]
               ["value" nil] ["string-start" [1 1]] ["string-part" "k"]
               ["string-end" nil]))))
    (should (che-session-restore-codec-closed codec))
    (should-not (che-session-restore-codec-stack codec))))

(ert-deftest che-restore-codec-refuses-malformed-counts-ends-and-scalars ()
  (dolist (events '((["record-start" 1])
                    (["record-start" 0] ["array-start" 1] ["array-end" nil])
                    (["record-start" 0] ["string-start" [1 1]] ["string-part" "中"])
                    (["record-start" 0] ["value" "invalid"])
                    (["record-start" 0] ["object-start" 0] ["array-end" nil])
                    (["record-start" 0] ["value" nil] ["record-end" 1])
                    (["record-start" 0] ["unknown" nil])
                    (["record-start" 0 nil])))
    (let ((codec (che-session-restore-codec-create)))
      (should-error (che-session-restore-codec-feed codec (che-test-restore-packet events)))
      (should (che-session-restore-codec-closed codec)))))

(ert-deftest che-restore-codec-refuses-incomplete-and-wrong-manifest ()
  (let ((codec (che-session-restore-codec-create)))
    (che-session-restore-codec-feed codec (che-test-restore-packet '(["record-start" 0])))
    (should-error (che-session-restore-codec-finish
                   codec (che-session-restore-codec-bytes codec) 1 0
                   (che-session-restore-codec-chain-hex codec)))
    (should (che-session-restore-codec-closed codec)))
  (dolist (change '(bytes packets records chain))
    (let ((codec (che-session-restore-codec-create)))
      (che-session-restore-codec-feed
       codec (che-test-restore-packet '(["record-start" 0] ["value" nil] ["record-end" 0])))
      (should-error
       (che-session-restore-codec-finish
        codec (+ (che-session-restore-codec-bytes codec) (if (eq change 'bytes) 1 0))
        (if (eq change 'packets) 2 1) (if (eq change 'records) 2 1)
        (if (eq change 'chain) (make-string 64 ?0)
          (che-session-restore-codec-chain-hex codec)))))))

(ert-deftest che-restore-codec-enforces-wire-node-and-allocation-quotas ()
  (dolist (configuration '((:wire-limit 2) (:member-limit 0)
                            (:string-limit 0) (:depth-limit 0) (:record-limit 0)))
    (let ((codec (apply #'che-session-restore-codec-create configuration)))
      (should-error
       (che-session-restore-codec-feed
        codec (che-test-restore-packet
               '(["record-start" 0] ["array-start" 1] ["string-start" [1 1]]))))))
  (dolist (packet (list (make-string 2049 ?x) (unibyte-string 255)
                        (che-test-restore-packet (make-list 65 '["record-start" 0]))))
    (let ((codec (che-session-restore-codec-create)))
      (should-error (che-session-restore-codec-feed codec packet))
      (should (che-session-restore-codec-closed codec)))))

(ert-deftest che-restore-codec-tampered-wire-conflicts-with-captured-chain ()
  (let ((first (che-session-restore-codec-create))
        (second (che-session-restore-codec-create))
        (null-value (che-test-restore-packet '(["record-start" 0] ["value" nil] ["record-end" 0])))
        (true-value (che-test-restore-packet '(["record-start" 0] ["value" t] ["record-end" 0]))))
    (che-session-restore-codec-feed first null-value)
    (che-session-restore-codec-feed second true-value)
    (should-error (che-session-restore-codec-finish
                   second (length true-value) 1 1 (che-session-restore-codec-chain-hex first)))))

(ert-deftest che-restore-codec-native-producer-roundtrip-and-packet-boundaries ()
  (let* ((object (make-hash-table :test #'equal))
         (text (concat (make-string 3000 ?中) "\0尾部  "))
         (records nil) output (codec (che-session-restore-codec-create)))
    (puthash "text" text object)
    (puthash "empty" (make-hash-table :test #'equal) object)
    (puthash "values" [nil :json-false t "" []] object)
    (setq records (list object nil object)
          output (che-session-restore-codec-encode records))
    (let (decoded)
      (dolist (packet (plist-get output :packets))
        (should (<= (length packet) 2048))
        (setq decoded (append decoded (che-session-restore-codec-feed codec packet))))
      (should (> (plist-get output :packet-count) 1))
      (should (= (length decoded) 3))
      (should (equal (json-encode decoded) (json-encode records)))
      (should (equal (gethash "text" (car decoded)) text))
      (should (che-session-restore-codec-finish
               codec (plist-get output :bytes) (plist-get output :packet-count)
               (plist-get output :records) (plist-get output :chain))))))

(ert-deftest che-restore-codec-native-producer-refuses-invalid-objects-and-quotas ()
  (let ((bad (make-hash-table :test #'equal)))
    (puthash 'symbol-key nil bad)
    (should-error (che-session-restore-codec-encode (list bad))))
  (should-error (che-session-restore-codec-encode '(unsupported-symbol)))
  (should-error (che-session-restore-codec-encode
                 '("too large") (che-session-restore-codec-create :string-limit 1)))
  (should-error (che-session-restore-codec-encode
                 '(nil nil) (che-session-restore-codec-create :record-limit 1)))
  (should-error (che-session-restore-codec-encode
                 '(nil) (che-session-restore-codec-create :wire-limit 1))))

(ert-deftest che-restore-codec-valid-reordered-packets-cannot-settle ()
  (let* ((start (che-test-restore-packet '(["record-start" 0] ["string-start" [2 2]])))
         (a (che-test-restore-packet '(["string-part" "a"])))
         (b (che-test-restore-packet '(["string-part" "b"])))
         (end (che-test-restore-packet '(["string-end" nil] ["record-end" 0])))
         (original (che-session-restore-codec-create))
         (reordered (che-session-restore-codec-create)))
    (dolist (packet (list start a b end)) (che-session-restore-codec-feed original packet))
    (dolist (packet (list start b a)) (che-session-restore-codec-feed reordered packet))
    (should (equal (che-session-restore-codec-feed reordered end) '("ba")))
    (should-error
     (che-session-restore-codec-finish
      reordered (che-session-restore-codec-bytes original) 4 1
      (che-session-restore-codec-chain-hex original)))
    (should (che-session-restore-codec-closed reordered))))

(ert-deftest che-restore-codec-raw-json-key-scan-preserves-values-and-object-scopes ()
  (dolist (value (list nil t :json-false 123 "quoted { [ , ] } \" tail" [] (make-hash-table :test #'equal)
                      '((a . nil) (b . :json-false) (c . t) (nested . [((a . 1)) ((a . 2))]))
                      (list (cons "a\\\"" "braces {}, arrays[] and quoted \"keys\""))
                      (list (cons "\\u0061" 1) (cons "a" 2))))
    (let ((text (json-encode value)))
      (ignore (json-parse-string text :object-type 'hash-table))
      (should (che-session-restore-codec-check-json-keys text)))))

(ert-deftest che-restore-codec-raw-json-key-scan-refuses-decoded-duplicates ()
  (dolist (text '("{\"a\":null,\"a\":false}" "{\"a\":1,\"\\u0061\":2}"
                  "{\"outer\":[{\"x\":1,\"x\":2}]}"
                  "{\"😀\":null,\"\\ud83d\\ude00\":true}"
                  "{\"\\u0000\":1,\"\\u0000\":2}" "{\"\":1,\"\":2}"
                  "{\"a\\\"\":1,\"a\\\"\":2}"))
    ;; Native parsing accepts and collapses the duplicates, which is the defect.
    (should (hash-table-p (json-parse-string text :object-type 'hash-table)))
    (should-error (che-session-restore-codec-check-json-keys text))))

(ert-deftest che-restore-codec-raw-json-key-scan-honors-backslash-run-parity ()
  (dolist (count '(0 1 2 3 4 9 64 1000 1023 1024 1025 8192))
    (let* ((key (concat "key" (make-string count ?\\) "\""))
           (one (json-encode (list (cons key "quoted \"\" and } ["))))
           (duplicate (json-encode (list (cons key nil) (cons key t)))))
      (should (che-session-restore-codec-check-json-keys one))
      (should-error (che-session-restore-codec-check-json-keys duplicate)))))

(ert-deftest che-restore-codec-raw-json-key-scan-bounds-depth-members-and-source ()
  (should-error (che-session-restore-codec-check-json-keys (make-string (+ (* 8 1024 1024) 1) ?x)))
  (should-error (che-session-restore-codec-check-json-keys (concat (make-string 129 ?\[) "0" (make-string 129 ?\]))))
  (let (members)
    (dotimes (i 65537) (push (cons (format "key-%d" i) nil) members))
    (should-error (che-session-restore-codec-check-json-keys (json-encode members)))))

(provide 'test-che-session-restore-codec)
;;; test-che-session-restore-codec.el ends here
