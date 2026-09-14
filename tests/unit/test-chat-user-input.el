;;; test-chat-user-input.el --- User-only input ledger tests -*- lexical-binding: t; -*-

;;; Code:

(require 'ert)
(require 'test-helper)
(require 'chat-content)
(require 'chat-session)
(require 'chat-user-input)

(defmacro chat-user-input-test--with-session (&rest body)
  "Run BODY with an isolated session and empty ledger caches."
  `(chat-test-with-temp-dir
    (let ((chat-user-input--sequences (make-hash-table :test 'equal))
          (session (chat-session-create "input-ledger")))
      ,@body)))

(ert-deftest chat-user-input-records-exact-text-and-typed-attachment-reference ()
  "The immutable entry keeps exact text and only attachment metadata."
  (chat-user-input-test--with-session
   (let* ((digest (make-string 64 ?a))
          (part (chat-content-part-create
                 :type 'image :attachment-id digest :name "screen.png"
                 :mime-type "image/png" :size 42 :sha256 digest))
          (entry (chat-user-input-record
                  session "  exact\ntext  " :parts (list part)
                  :message-id "msg-1" :action 'send :outcome 'recorded
                  :dispatch-text "exact\ntext"
                  :model-provider 'deepseek :model-name "deepseek-flash"
                  :dispatch-metadata '((stagedContentId . "staged-1"))
                  :source-surface "chat"))
          (loaded (chat-user-input-get
                   (chat-session-id session)
                   (chat-user-input-entry-id entry))))
     (should (equal "  exact\ntext  "
                    (chat-user-input-entry-text loaded)))
     (should (equal "exact\ntext"
                    (chat-user-input-entry-dispatch-text loaded)))
     (should (eq 'deepseek
                 (chat-user-input-entry-model-provider loaded)))
     (should (equal "deepseek-flash"
                    (chat-user-input-entry-model-name loaded)))
     (should (equal "staged-1"
                    (alist-get 'stagedContentId
                               (chat-user-input-entry-dispatch-metadata
                                loaded))))
     (should (= 14 (chat-user-input-entry-utf8-bytes loaded)))
     (should (= 2 (chat-user-input-entry-lines loaded)))
     (should (equal (secure-hash 'sha256 "  exact\ntext  ")
                    (chat-user-input-entry-content-digest loaded)))
     (should (= 1 (length
                   (chat-user-input-entry-attachment-references loaded))))
     (should (equal digest
                    (alist-get
                     'attachmentId
                     (car (chat-user-input-entry-attachment-references
                           loaded)))))
     (let ((rebuilt (car (chat-user-input-content-parts loaded))))
       (should (eq 'image (chat-content-part-type rebuilt)))
       (should (equal digest (chat-content-part-attachment-id rebuilt)))
       (should (equal "screen.png" (chat-content-part-name rebuilt))))
     (should (file-exists-p
              (expand-file-name "manifest.json"
                                (chat-user-input-directory session))))
     (should (file-exists-p
              (expand-file-name "index.json"
                                (chat-user-input-directory session))))
     (dolist (file (append
                    (list (chat-user-input--manifest-file session)
                          (chat-user-input--index-file session))
                    (chat-user-input--segment-files session)))
       (should-not
        (string-match-p
         "schemaVersion"
         (with-temp-buffer
           (insert-file-contents file)
           (buffer-string))))))))

(ert-deftest chat-user-input-transition-is-append-only-and-cas-guarded ()
  "Outcome updates preserve source text and reject stale revisions."
  (chat-user-input-test--with-session
   (let* ((entry (chat-user-input-record
                  session "queued work" :message-id "msg-2"
                  :outcome 'queued))
          (updated (chat-user-input-transition
                    session (chat-user-input-entry-id entry) 1 'executed
                    :intake-id "intake-1" :request-id "request-1")))
     (should (= 2 (chat-user-input-entry-revision updated)))
     (should (eq 'executed (chat-user-input-entry-outcome updated)))
     (should (equal "queued work" (chat-user-input-entry-text updated)))
     (should (equal "intake-1" (chat-user-input-entry-intake-id updated)))
     (should-error
      (chat-user-input-transition
       session (chat-user-input-entry-id entry) 1 'failed)
      :type 'chat-user-input-stale)
     (should (= 2 (length
                   (chat-user-input--read-records session)))))))

(ert-deftest chat-user-input-transition-preserves-cumulative-evidence ()
  "Later outcome changes retain evidence linked by earlier transitions."
  (chat-user-input-test--with-session
   (let* ((entry (chat-user-input-record
                  session "durable evidence" :message-id "msg-evidence"))
          (linked (chat-user-input-transition
                   session (chat-user-input-entry-id entry) 1 'recorded
                   :intake-id "intake-1"))
          (checkpointed (chat-user-input-transition
                         session (chat-user-input-entry-id entry) 2 'executed
                         :checkpoint-id "checkpoint-1"))
          (requested (chat-user-input-transition
                      session (chat-user-input-entry-id entry) 3 'executed
                      :request-id "request-1")))
     (should (= 4 (chat-user-input-entry-revision requested)))
     (should (equal "intake-1"
                    (chat-user-input-entry-intake-id linked)))
     (should (equal "intake-1"
                    (chat-user-input-entry-intake-id checkpointed)))
     (should (equal "checkpoint-1"
                    (chat-user-input-entry-checkpoint-id requested)))
     (should (equal "request-1"
                    (chat-user-input-entry-request-id requested))))))

(ert-deftest chat-user-input-query-is-bounded-and-metadata-first ()
  "Queries return excerpts and stable cursors without complete entry objects."
  (chat-user-input-test--with-session
   (dotimes (index 4)
     (chat-user-input-record
      session (format "task %d with searchable term" index)
      :message-id (format "msg-q-%d" index)
      :action 'send :outcome 'recorded))
   (let* ((result (chat-user-input-query
                   session :terms '("searchable" "term") :limit 2))
          (entries (plist-get result :entries)))
     (should (= 2 (length entries)))
     (should (= 2 (plist-get result :omitted)))
     (should (integerp (plist-get result :next-cursor)))
     (should (stringp (plist-get (car entries) :excerpt)))
     (should-not (chat-user-input-entry-p (car entries))))))

(ert-deftest chat-user-input-rotates-segments-and-resumes-sequence ()
  "Rotation and a fresh process cache preserve monotonic session order."
  (chat-user-input-test--with-session
   (let ((chat-user-input-segment-max-bytes 1))
     (chat-user-input-record session "first" :message-id "msg-r-1")
     (chat-user-input-record session "second" :message-id "msg-r-2")
     (should (= 2 (length (chat-user-input--segment-files session))))
     (chat-user-input-reset-cache (chat-session-id session))
     (let ((third (chat-user-input-record
                   session "third" :message-id "msg-r-3")))
       (should (= 3 (chat-user-input-entry-sequence third)))))))

(ert-deftest chat-user-input-skips-a-torn-tail-record ()
  "A crash-torn final line does not hide earlier accepted input."
  (chat-user-input-test--with-session
   (let* ((entry (chat-user-input-record
                  session "survives" :message-id "msg-torn"))
          (file (car (last (chat-user-input--segment-files session)))))
     (write-region "{torn" nil file t 'silent)
     (chat-user-input-reset-cache (chat-session-id session))
     (should (equal "survives"
                    (chat-user-input-entry-text
                     (chat-user-input-get
                      session (chat-user-input-entry-id entry))))))))

(ert-deftest chat-user-input-rejects-versioned-manifest-and-records ()
  "Durable user input has one exact shape and no versioned alternative."
  (chat-user-input-test--with-session
   (let* ((entry (chat-user-input-record
                  session "current" :message-id "msg-current"))
          (session-id (chat-session-id session))
          (segment (car (chat-user-input--segment-files session)))
          (record (car (chat-user-input--read-records session))))
     (with-temp-file segment
       (insert (json-encode (cons '(schemaVersion . 1) record)) "\n"))
     (should-error
      (chat-user-input-get session (chat-user-input-entry-id entry))
      :type 'chat-user-input-invalid)
     (with-temp-file (chat-user-input--manifest-file session)
       (insert
        (json-encode
         `((schemaVersion . 1)
           (sessionId . ,session-id)
           (segments . ["entries-000001.jsonl"])))
        "\n"))
     (should-error (chat-user-input--manifest session)
                   :type 'chat-user-input-invalid))))

(provide 'test-chat-user-input)
;;; test-chat-user-input.el ends here
