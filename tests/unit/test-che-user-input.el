;;; test-che-user-input.el --- User-only input ledger tests -*- lexical-binding: t; -*-

;;; Code:

(require 'ert)
(require 'test-helper)
(require 'che-content)
(require 'che-session)
(require 'che-user-input)

(defmacro che-user-input-test--with-session (&rest body)
  "Run BODY with an isolated session and empty ledger caches."
  `(che-test-with-temp-dir
    (let ((che-user-input--sequences (make-hash-table :test 'equal))
          (session (che-session-create "input-ledger")))
      ,@body)))

(ert-deftest che-user-input-records-exact-text-and-typed-attachment-reference ()
  "The immutable entry keeps exact text and only attachment metadata."
  (che-user-input-test--with-session
   (let* ((digest (make-string 64 ?a))
          (part (che-content-part-create
                 :type 'image :attachment-id digest :name "screen.png"
                 :mime-type "image/png" :size 42 :sha256 digest))
          (entry (che-user-input-record
                  session "  exact\ntext  " :parts (list part)
                  :message-id "msg-1" :action 'send :outcome 'recorded
                  :dispatch-text "exact\ntext"
                  :model-provider 'deepseek :model-name "deepseek-flash"
                  :dispatch-metadata '((stagedContentId . "staged-1"))
                  :source-surface "chat"))
          (loaded (che-user-input-get
                   (che-session-id session)
                   (che-user-input-entry-id entry))))
     (should (equal "  exact\ntext  "
                    (che-user-input-entry-text loaded)))
     (should (equal "exact\ntext"
                    (che-user-input-entry-dispatch-text loaded)))
     (should (eq 'deepseek
                 (che-user-input-entry-model-provider loaded)))
     (should (equal "deepseek-flash"
                    (che-user-input-entry-model-name loaded)))
     (should (equal "staged-1"
                    (alist-get 'stagedContentId
                               (che-user-input-entry-dispatch-metadata
                                loaded))))
     (should (= 14 (che-user-input-entry-utf8-bytes loaded)))
     (should (= 2 (che-user-input-entry-lines loaded)))
     (should (equal (secure-hash 'sha256 "  exact\ntext  ")
                    (che-user-input-entry-content-digest loaded)))
     (should (= 1 (length
                   (che-user-input-entry-attachment-references loaded))))
     (should (equal digest
                    (alist-get
                     'attachmentId
                     (car (che-user-input-entry-attachment-references
                           loaded)))))
     (let ((rebuilt (car (che-user-input-content-parts loaded))))
       (should (eq 'image (che-content-part-type rebuilt)))
       (should (equal digest (che-content-part-attachment-id rebuilt)))
       (should (equal "screen.png" (che-content-part-name rebuilt))))
     (should (file-exists-p
              (expand-file-name "manifest.json"
                                (che-user-input-directory session))))
     (should (file-exists-p
              (expand-file-name "index.json"
                                (che-user-input-directory session))))
     (dolist (file (append
                    (list (che-user-input--manifest-file session)
                          (che-user-input--index-file session))
                    (che-user-input--segment-files session)))
       (should-not
        (string-match-p
         "schemaVersion"
         (with-temp-buffer
           (insert-file-contents file)
           (buffer-string))))))))

(ert-deftest che-user-input-transition-is-append-only-and-cas-guarded ()
  "Outcome updates preserve source text and reject stale revisions."
  (che-user-input-test--with-session
   (let* ((entry (che-user-input-record
                  session "queued work" :message-id "msg-2"
                  :outcome 'queued))
          (updated (che-user-input-transition
                    session (che-user-input-entry-id entry) 1 'executed
                    :intake-id "intake-1" :request-id "request-1")))
     (should (= 2 (che-user-input-entry-revision updated)))
     (should (eq 'executed (che-user-input-entry-outcome updated)))
     (should (equal "queued work" (che-user-input-entry-text updated)))
     (should (equal "intake-1" (che-user-input-entry-intake-id updated)))
     (should-error
      (che-user-input-transition
       session (che-user-input-entry-id entry) 1 'failed)
      :type 'che-user-input-stale)
     (should (= 2 (length
                   (che-user-input--read-records session)))))))

(ert-deftest che-user-input-transition-preserves-cumulative-evidence ()
  "Later outcome changes retain evidence linked by earlier transitions."
  (che-user-input-test--with-session
   (let* ((entry (che-user-input-record
                  session "durable evidence" :message-id "msg-evidence"))
          (linked (che-user-input-transition
                   session (che-user-input-entry-id entry) 1 'recorded
                   :intake-id "intake-1"))
          (checkpointed (che-user-input-transition
                         session (che-user-input-entry-id entry) 2 'executed
                         :checkpoint-id "checkpoint-1"))
          (requested (che-user-input-transition
                      session (che-user-input-entry-id entry) 3 'executed
                      :request-id "request-1")))
     (should (= 4 (che-user-input-entry-revision requested)))
     (should (equal "intake-1"
                    (che-user-input-entry-intake-id linked)))
     (should (equal "intake-1"
                    (che-user-input-entry-intake-id checkpointed)))
     (should (equal "checkpoint-1"
                    (che-user-input-entry-checkpoint-id requested)))
     (should (equal "request-1"
                    (che-user-input-entry-request-id requested))))))

(ert-deftest che-user-input-query-is-bounded-and-metadata-first ()
  "Queries return excerpts and stable cursors without complete entry objects."
  (che-user-input-test--with-session
   (dotimes (index 4)
     (che-user-input-record
      session (format "task %d with searchable term" index)
      :message-id (format "msg-q-%d" index)
      :action 'send :outcome 'recorded))
   (let* ((result (che-user-input-query
                   session :terms '("searchable" "term") :limit 2))
          (entries (plist-get result :entries)))
     (should (= 2 (length entries)))
     (should (= 2 (plist-get result :omitted)))
     (should (integerp (plist-get result :next-cursor)))
     (should (stringp (plist-get (car entries) :excerpt)))
     (should-not (che-user-input-entry-p (car entries))))))

(ert-deftest che-user-input-rotates-segments-and-resumes-sequence ()
  "Rotation and a fresh process cache preserve monotonic session order."
  (che-user-input-test--with-session
   (let ((che-user-input-segment-max-bytes 1))
     (che-user-input-record session "first" :message-id "msg-r-1")
     (che-user-input-record session "second" :message-id "msg-r-2")
     (should (= 2 (length (che-user-input--segment-files session))))
     (che-user-input-reset-cache (che-session-id session))
     (let ((third (che-user-input-record
                   session "third" :message-id "msg-r-3")))
       (should (= 3 (che-user-input-entry-sequence third)))))))

(ert-deftest che-user-input-skips-a-torn-tail-record ()
  "A crash-torn final line does not hide earlier accepted input."
  (che-user-input-test--with-session
   (let* ((entry (che-user-input-record
                  session "survives" :message-id "msg-torn"))
          (file (car (last (che-user-input--segment-files session)))))
     (write-region "{torn" nil file t 'silent)
     (che-user-input-reset-cache (che-session-id session))
     (should (equal "survives"
                    (che-user-input-entry-text
                     (che-user-input-get
                      session (che-user-input-entry-id entry))))))))

(ert-deftest che-user-input-rejects-versioned-manifest-and-records ()
  "Durable user input has one exact shape and no versioned alternative."
  (che-user-input-test--with-session
   (let* ((entry (che-user-input-record
                  session "current" :message-id "msg-current"))
          (session-id (che-session-id session))
          (segment (car (che-user-input--segment-files session)))
          (record (car (che-user-input--read-records session))))
     (with-temp-file segment
       (insert (json-encode (cons '(schemaVersion . 1) record)) "\n"))
     (should-error
      (che-user-input-get session (che-user-input-entry-id entry))
      :type 'che-user-input-invalid)
     (with-temp-file (che-user-input--manifest-file session)
       (insert
        (json-encode
         `((schemaVersion . 1)
           (sessionId . ,session-id)
           (segments . ["entries-000001.jsonl"])))
        "\n"))
     (should-error (che-user-input--manifest session)
                   :type 'che-user-input-invalid))))

(provide 'test-che-user-input)
;;; test-che-user-input.el ends here
