;;; test-che-session-read.el --- Native journal read and admission -*- lexical-binding: t -*-

;; Spec 059 reader/context phase.  These tests exercise the closed
;; `read-journal' operation through the public store admission API: the owned
;; worker performs the disk read, the full-journal JSON parse and the digest
;; computation, and transfers full private records after captured integrity checks.

;;; Code:

(require 'ert)
(require 'test-helper)
(require 'che-session-store)
(require 'che-session-writer-worker)

(require 'che-test-session-read-helpers)

(ert-deftest che-session-store-read-completes-and-adopts-a-matched-baseline ()
  "A matched captured baseline completes; only then is the journal adopted."
  (che-test-with-temp-dir
   (che-test-read-isolated
    (let* ((id "read-one")
           (place (che-test-read-setup id 1 "run-1"))
           (file (car place))
           (root (cdr place))
           settled store admission)
      (let ((result (che-test-read-admit id root (che-test-read-captured file 1 "run-1"))))
        (setq store (car result)
              admission (cdr result)))
      (unwind-protect
          (progn
            ;; A matched expectation must report complete, never a null status.
            (should (plist-get admission :complete))
            (should (eq 'complete (plist-get admission :status)))
            (should (= 1 (plist-get admission :revision)))
            (should (equal "run-1" (plist-get (plist-get admission :context) :run-id)))
            (should (= 1 (plist-get (plist-get admission :records) :state)))
            (should (equal "increasing" (plist-get admission :chain)))
            (should (equal 'captured-baseline (plist-get admission :verified-from)))
            (should (= (length (che-test-read-bytes file))
                       (plist-get admission :bytes)))
            (should (equal (che-test-read-digest file) (plist-get admission :digest)))
            (should store)
            (should (= 1 (che-session-store-revision store))))
        (che-test-read-close store))))))

(ert-deftest che-session-store-read-callback-cannot-mutate-adopted-authority ()
  "Callback values cannot alter the baseline or manufacture commit entries."
  (che-test-with-temp-dir
   (che-test-read-isolated
    (let* ((id "read-callback-owner")
           (place (che-test-read-setup id 1 "run-1"))
           (file (car place))
           (root (cdr place))
           (expectation (che-test-read-captured file 1 "run-1"))
           store admission)
      (let ((result (che-test-read-admit id root expectation)))
        (setq store (car result) admission (cdr result)))
      (unwind-protect
          (progn
            (should (plist-get admission :complete))
            (setf (plist-get admission :revision) 99)
            (aset (plist-get (plist-get admission :context) :run-id) 0 ?X)
            (aset (plist-get admission :digest) 0 ?x)
            (let ((baseline (che-session-store-adopted-baseline store))
                  (ack (che-session-store-expectation-committed id root)))
              (should (= 1 (plist-get baseline :revision)))
              (should (equal "run-1" (plist-get (plist-get baseline :context) :run-id)))
              (should (equal (plist-get expectation :digest) (plist-get ack :digest)))
              (should (equal "run-1" (plist-get ack :run-id))))
            (should-not (che-session-store-committed-ledger store)))
        (che-test-read-close store))))))

(ert-deftest che-session-store-read-reopen-reports-committed-acknowledgement ()
  "A later admission identifies the acknowledged boundary it checked."
  (che-test-with-temp-dir
   (che-test-read-isolated
    (let* ((id "read-reopen-source")
           (place (che-test-read-setup id 1 "run-1"))
           (file (car place))
           (root (cdr place))
           store result)
      (unwind-protect
          (progn
            (setq result (che-test-read-admit id root (che-test-read-captured file 1 "run-1"))
                  store (car result))
            (should (eq 'captured-baseline (plist-get (cdr result) :verified-from)))
            (che-test-read-close store)
            (setq store nil)
            (setq result (che-test-read-admit
                          id root (che-session-store-expectation-committed id root))
                  store (car result))
            (should (plist-get (cdr result) :complete))
            (should (eq 'committed-acknowledgement
                        (plist-get (cdr result) :verified-from))))
        (che-test-read-close store))))))

(ert-deftest che-session-store-invalid-expectation-has-no-owner-effects ()
  "Malformed read expectations cannot open or close any storage owner."
  (che-test-with-temp-dir
   (che-test-read-isolated
    (let ((opens 0)
          (original (symbol-function 'che-session-store-open)))
      (unwind-protect
          (progn
            (cl-letf (((symbol-function 'che-session-store-open)
                       (lambda (&rest args)
                         (cl-incf opens)
                         (apply original args))))
              (should-error
               (che-session-store-adopt-async
                "bad-expectation" temp-dir
                '(:digest "invalid" :bytes 1 :revision 1 :run-id "run-1")
                #'ignore)))
            (should (= 0 opens))
            (should (= 0 (hash-table-count che-session-store--stores)))
            (should (= 0 (hash-table-count che-session-writer--owners))))
        (mapc #'che-session-writer-close
              (hash-table-values che-session-writer--owners))
        (che-test-read-wait
         (lambda () (= 0 (hash-table-count che-session-writer--owners)))))))))

(ert-deftest che-session-store-read-truncated-valid-prefix-is-refused ()
  "A complete older prefix is still monotone, and is refused."
  (che-test-with-temp-dir
   (che-test-read-isolated
    (let* ((id "read-prefix")
           (place (che-test-read-setup id 1 "run-1"))
           (file (car place))
           (root (cdr place))
           (prefix (che-test-read-bytes file))
           captured store admission)
      (che-test-read-write file (concat prefix (che-test-read-record id 2 "run-2")))
      (setq captured (che-test-read-captured file 2 "run-2"))
      ;; Truncate to the complete older prefix.  Every remaining revision is
      ;; still strictly increasing, so the chain alone cannot detect this.
      (che-test-read-write file prefix)
      (let ((result (che-test-read-admit id root captured)))
        (setq store (car result)
              admission (cdr result)))
      (unwind-protect
          (progn
            (should-not (plist-get admission :complete))
            (should (eq 'conflict (plist-get admission :status)))
            ;; The remainder really was monotone: the read still reports the
            ;; last recorded revision of the truncated bytes.
            (should (= 1 (plist-get admission :revision)))
            (should (equal "increasing" (plist-get admission :chain)))
            (should-not store))
        (che-test-read-close store))))))

(ert-deftest che-session-store-read-mutated-body-keeps-order-and-is-refused ()
  "Rewriting a record body keeps every revision and its order, and is refused."
  (che-test-with-temp-dir
   (che-test-read-isolated
    (let* ((id "read-body")
           (place (che-test-read-setup id 1 "run-1"))
           (file (car place))
           (root (cdr place))
           original captured store admission)
      (che-test-read-write file (concat (che-test-read-bytes file)
                                        (che-test-read-record id 2 "run-2")))
      (setq original (che-test-read-bytes file))
      (setq captured (che-test-read-captured file 2 "run-2"))
      ;; Rewrite one record body only.  Both revisions and their order survive.
      (che-test-read-write
       file (replace-regexp-in-string "\"hello\"" "\"forged\"" original t t))
      (let ((result (che-test-read-admit id root captured)))
        (setq store (car result)
              admission (cdr result)))
      (unwind-protect
          (progn
            (should-not (plist-get admission :complete))
            (should (eq 'conflict (plist-get admission :status)))
            (should (= 2 (plist-get admission :revision)))
            (should (= 2 (plist-get (plist-get admission :records) :state)))
            (should (equal "increasing" (plist-get admission :chain)))
            (should-not store))
        (che-test-read-close store))))))

(ert-deftest che-session-store-read-recomputed-caller-digest-is-not-authority ()
  "A later admission is bound to this runtime's acknowledgement, not to a digest
recomputed from the altered bytes."
  (che-test-with-temp-dir
   (che-test-read-isolated
    (let* ((id "read-authority")
           (place (che-test-read-setup id 1 "run-1"))
           (file (car place))
           (root (cdr place))
           original acknowledged)
      (setq original (che-test-read-bytes file))
      (let ((first (che-test-read-admit id root (che-test-read-captured file 1 "run-1"))))
        (unwind-protect
            (should (plist-get (cdr first) :complete))
          (che-test-read-close (car first))))
      ;; The bytes are altered with their revision order preserved, and the
      ;; digest is freshly recomputed from exactly those altered bytes.
      (che-test-read-write
       file (replace-regexp-in-string "\"hello\"" "\"altered\"" original t t))
      (should-error
       (che-test-read-admit id root (che-test-read-captured file 1 "run-1"))
       :type 'error)
      ;; The runtime's own acknowledged baseline still names the original bytes.
      (setq acknowledged (che-session-store-expectation-committed id root))
      (should (equal "run-1" (plist-get acknowledged :run-id)))
      (should-not (equal (plist-get acknowledged :digest)
                         (che-test-read-digest file)))))))

(ert-deftest che-session-store-read-unknown-and-conflict-are-not-adoptable ()
  "An admission with no captured expectation never adopts a journal."
  (che-test-with-temp-dir
   (che-test-read-isolated
    (let* ((id "read-unknown")
           (place (che-test-read-setup id 1 "run-1"))
           (root (cdr place))
           store admission)
      ;; A baseline whose digest names other bytes is a conflict, not an
      ;; adoption, and an expectation without identity is refused outright.
      (let ((result (che-test-read-admit
                     id root (list :digest (make-string 64 ?a) :bytes 1
                                   :revision 1 :run-id "run-1"))))
        (setq store (car result)
              admission (cdr result)))
      (unwind-protect
          (progn
            (should-not (plist-get admission :complete))
            (should (eq 'conflict (plist-get admission :status)))
            (should-not store))
        (che-test-read-close store))
      (should-error
       (che-test-read-admit id root (list :digest (make-string 64 ?a) :bytes 1
                                          :revision 1))
       :type 'error)))))

(ert-deftest che-session-store-read-refuses-missing-corrupt-and-foreign-journals ()
  "A missing, unparsable or foreign journal is a refusal, not an adoption."
  (che-test-with-temp-dir
   (che-test-read-isolated
    (let* ((id "read-refuse")
           (root (file-name-as-directory che-session-directory))
           (file (che-session-store-journal-path root id))
           (foreign (che-test-read-journal "another-session" 1 "run-1"))
           (captured (list :digest (make-string 64 ?b) :bytes 1
                           :revision 1 :run-id "run-1")))
      ;; Missing.
      (let ((result (che-test-read-admit id root captured)))
        (should-not (plist-get (cdr result) :complete))
        (should (eq 'refused (plist-get (cdr result) :status)))
        (che-test-read-close (car result)))
      ;; Unparsable.
      (che-test-read-write file "{not json\n")
      (let ((result (che-test-read-admit id root captured)))
        (should (eq 'refused (plist-get (cdr result) :status)))
        (che-test-read-close (car result)))
      ;; Foreign header identity.
      (che-test-read-write file foreign)
      (let ((result (che-test-read-admit id root (che-test-read-captured file 1 "run-1"))))
        (should (eq 'refused (plist-get (cdr result) :status)))
        (should-not (car result)))
      (should-not (che-session-store-get root id))))))

(ert-deftest che-session-store-read-preserves-nil-empty-order-duplicates-unicode-and-trailing-bytes ()
  "The reader hashes the exact committed bytes and rewrites nothing."
  (che-test-with-temp-dir
   (che-test-read-isolated
    (let* ((id "read-bytes")
           (root (file-name-as-directory che-session-directory))
           (file (che-session-store-journal-path root id))
           (text (concat (json-encode (che-session--header-entry
                                      (che-test-read-session id 1 "run-1"))) "\n"
                         (json-encode (che-test-read-message "m-1" "a\0bünï⎇   ")) "\n"
                         (json-encode (che-test-read-message "m-2" "a\0bünï⎇   ")) "\n"
                         (che-test-read-record id 1 "run-1")))
           before after store admission)
      (che-test-read-write file text)
      (setq before (che-test-read-bytes file))
      (let ((result (che-test-read-admit id root (che-test-read-captured file 1 "run-1"))))
        (setq store (car result)
              admission (cdr result)))
      (unwind-protect
          (progn
            (should (plist-get admission :complete))
            (should (equal (secure-hash 'sha256 before) (plist-get admission :digest)))
            (should (= (length before) (plist-get admission :bytes)))
            (should (= 2 (plist-get (plist-get admission :records) :message))))
        (che-test-read-close store))
      ;; The read rewrote nothing: the bytes on disk are byte-identical.
      (setq after (che-test-read-bytes file))
      (should (equal before after))))))

(ert-deftest che-session-store-read-completes-only-after-announced-bytes ()
  "The admission is reported exactly once, with a completed result."
  (che-test-with-temp-dir
   (che-test-read-isolated
    (let* ((id "read-once")
           (place (che-test-read-setup id 1 "run-1"))
           (file (car place))
           (root (cdr place))
           calls store admission)
      (che-session-store-adopt-async
       id root (che-test-read-captured file 1 "run-1")
       (lambda (store-value admission-value)
         (setq calls (1+ (or calls 0))
               store store-value
               admission admission-value)))
      (che-test-read-wait (lambda () admission))
      (unwind-protect
          (progn
            (should (= 1 calls))
            (should (plist-get admission :complete))
            (should (= (plist-get admission :bytes)
                       (length (che-test-read-bytes file)))))
        (che-test-read-close store))))))

(ert-deftest che-session-store-read-keeps-parent-timers-responsive ()
  "A native read leaves parent timers running while the child reads the journal."
  (che-test-with-temp-dir
   (che-test-read-isolated
    (let* ((id "read-timer")
           (root (file-name-as-directory che-session-directory))
           (file (che-session-store-journal-path root id))
           (ticks 0)
           timer store admission)
      (che-test-read-write
       file (concat (che-test-read-journal id 1 "run-1")
                    (let (parts)
                      (dotimes (index 4000)
                        (push (json-encode
                               (che-test-read-message (format "m-%d" (+ index 2))
                                                      "0123456789012345678901234567890123456789"))
                              parts))
                      (concat (mapconcat #'identity (nreverse parts) "\n") "\n"))
                    (che-test-read-record id 2 "run-2")))
      (setq timer (run-with-timer 0.01 0.01 (lambda () (setq ticks (1+ ticks)))))
      (unwind-protect
          (progn
            (let ((result (che-test-read-admit id root (che-test-read-captured file 2 "run-2"))))
              (setq store (car result)
                    admission (cdr result)))
            (should (plist-get admission :complete))
            (should (> (length (che-test-read-bytes file)) 200000))
            (should (>= ticks 1)))
        (when (timerp timer) (cancel-timer timer))
        (che-test-read-close store))))))

(ert-deftest che-session-worker-read-decodes-one-record-at-a-time ()
  "Admission validates every Unicode record without decoding the whole journal."
  (require 'che-session-writer-worker)
  (che-test-with-temp-dir
   (let* ((id "read-record-decoding")
          (file (expand-file-name "journal.jsonl" temp-dir))
          (text (concat (json-encode (che-session--header-entry
                                     (che-test-read-session id 0 "run-1"))) "\n"))
          (original (symbol-function 'che-session-writer-worker--text))
          (largest 0) result)
     (dotimes (index 128)
       (let ((record (che-session--state-entry (che-test-read-session id index "run-1"))))
         (setcdr (assq 'name record) (make-string 1024 ?中))
         (setq text (concat text (json-encode record) "\n"))))
     (che-test-read-write file text)
     (cl-letf (((symbol-function 'che-session-writer-worker--text)
                (lambda (bytes)
                  (setq largest (max largest (length bytes)))
                  (funcall original bytes))))
       (setq result (plist-get (che-session-writer-worker--journal-read
                               file "{}" id 1048576 (* 4 1024 1024 1024)) :manifest)))
     (should (equal "unknown" (alist-get 'status result)))
     (should (equal (che-test-read-digest file) (alist-get 'sha256 result)))
     (should (= 128 (alist-get 'state (alist-get 'records result))))
     (should (= 127 (alist-get 'revision result)))
     (should (< largest 4096)))))

(ert-deftest che-session-worker-read-refuses-invalid-utf8-in-historical-record ()
  "A valid final state cannot conceal malformed bytes in older record bodies."
  (require 'che-session-writer-worker)
  (che-test-with-temp-dir
   (let* ((id "read-old-encoding")
          (file (expand-file-name "journal.jsonl" temp-dir))
          (bytes (concat (encode-coding-string
                          (concat (json-encode (che-session--header-entry
                                               (che-test-read-session id 1 "run-1")))
                                  "\n{\"type\":\"message\",\"body\":\"")
                          'utf-8-unix)
                         (unibyte-string 255)
                         (encode-coding-string
                          (concat "\"}\n" (che-test-read-record id 1 "run-1"))
                          'utf-8-unix)))
          result)
     (let ((coding-system-for-write 'binary))
       (write-region bytes nil file nil 'silent))
     (setq result (plist-get (che-session-writer-worker--journal-read file "{}" id 4096 (* 4 1024 1024 1024)) :manifest))
     (should (equal "refused" (alist-get 'status result)))
     (should (= 0 (alist-get 'packetCount result)))
     (should (= 0 (alist-get 'projectionRecordCount result))))))

;;; test-che-session-read.el ends here
