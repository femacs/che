;;; test-che-changed-files.el --- Session changed-file ledger tests -*- lexical-binding: t -*-

(require 'ert)
(require 'test-helper)
(require 'che-changed-files)
(require 'che-checkpoint)
(require 'che-files)

(defun che-changed-files-test--session (root)
  "Return a saved session rooted at ROOT."
  (let ((session (che-session-create "Changed files" 'test-model)))
    (che-session-metadata-set session 'project-root
                               (file-name-as-directory root))
    (che-session-metadata-set session 'working-directory
                               (file-name-as-directory root))
    (che-session-save session)
    session))

(defun che-changed-files-test--fact
    (root path operation turn &optional rename-from timestamp)
  "Return a changed-file fact rooted at ROOT."
  (list :path path
        :canonical-path (expand-file-name path root)
        :operation operation :turn-id turn
        :updated-at (or timestamp (* 1000 turn))
        :rename-from rename-from))

(ert-deftest che-changed-files-derives-net-effects-and-deduplicates-writes ()
  "Repeated writes update one entry and an added-then-deleted path disappears."
  (che-test-with-temp-dir
   (let* ((che-changed-files--registry (make-hash-table :test 'equal))
          (session (che-changed-files-test--session temp-dir)))
     (che-changed-files-record-success
      session "checkpoint-1"
      (list (che-changed-files-test--fact temp-dir "new.txt" 'added 1))
      '("new.txt"))
     (che-changed-files-record-success
      session "checkpoint-2"
      (list (che-changed-files-test--fact temp-dir "new.txt" 'modified 2))
      '("new.txt"))
     (let ((entry (car (che-changed-file-ledger-entries
                        (che-changed-files-current session)))))
       (should (eq (che-changed-file-entry-operation entry) 'added))
       (should (= (che-changed-file-entry-first-turn entry) 1))
       (should (= (che-changed-file-entry-last-turn entry) 2))
       (should (equal (che-changed-file-entry-latest-evidence-id entry)
                      "checkpoint-2")))
     (che-changed-files-record-success
      session "checkpoint-3"
      (list (che-changed-files-test--fact temp-dir "new.txt" 'deleted 3))
      '("new.txt"))
     (should-not (che-changed-file-ledger-entries
                  (che-changed-files-current session))))))

(ert-deftest che-changed-files-preserves-execution-order-at-one-timestamp ()
  "Equal timestamps never reorder successful contributions by derived ID."
  (che-test-with-temp-dir
   (let* ((che-changed-files--registry (make-hash-table :test 'equal))
          (session (che-changed-files-test--session temp-dir))
          (timestamp 1000))
     ;; These evidence names deliberately make the delete contribution's
     ;; stable hash sort before the add contribution's stable hash.
     (che-changed-files-record-success
      session "add-0"
      (list (che-changed-files-test--fact
             temp-dir "same.txt" 'added 1 nil timestamp))
      '("same.txt"))
     (che-changed-files-record-success
      session "delete-0"
      (list (che-changed-files-test--fact
             temp-dir "same.txt" 'deleted 2 nil timestamp))
      '("same.txt"))
     (should-not (che-changed-file-ledger-entries
                  (che-changed-files-current session))))))

(ert-deftest che-changed-files-rename-retains-source-and-rollback-rederives ()
  "A rename replaces the visible source and rollback restores prior projection."
  (che-test-with-temp-dir
   (let* ((che-changed-files--registry (make-hash-table :test 'equal))
          (session (che-changed-files-test--session temp-dir)))
     (che-changed-files-record-success
      session "checkpoint-before"
      (list (che-changed-files-test--fact temp-dir "old.txt" 'modified 1))
      '("old.txt"))
     (che-changed-files-record-success
      session "checkpoint-rename"
      (list (che-changed-files-test--fact
             temp-dir "new.txt" 'renamed 2 "old.txt"))
      '("old.txt" "new.txt"))
     (let* ((ledger (che-changed-files-current session))
            (entry (car (che-changed-file-ledger-entries ledger))))
       (should (= (length (che-changed-file-ledger-entries ledger)) 1))
       (should (equal (che-changed-file-entry-path entry) "new.txt"))
       (should (eq (che-changed-file-entry-operation entry) 'renamed))
       (should (equal (che-changed-file-entry-rename-history entry)
                      '("old.txt"))))
     (che-changed-files-rollback-evidence session "checkpoint-rename")
     (let ((entry (car (che-changed-file-ledger-entries
                        (che-changed-files-current session)))))
       (should (equal (che-changed-file-entry-path entry) "old.txt"))
       (should (eq (che-changed-file-entry-operation entry) 'modified))))))

(ert-deftest che-changed-files-added-then-renamed-remains-an-addition ()
  "Renaming a conversation-created file keeps its net added operation."
  (che-test-with-temp-dir
   (let* ((che-changed-files--registry (make-hash-table :test 'equal))
          (session (che-changed-files-test--session temp-dir)))
     (che-changed-files-record-success
      session "checkpoint-add"
      (list (che-changed-files-test--fact temp-dir "draft.txt" 'added 1))
      '("draft.txt"))
     (che-changed-files-record-success
      session "checkpoint-rename"
      (list (che-changed-files-test--fact
             temp-dir "final.txt" 'renamed 2 "draft.txt"))
      '("draft.txt" "final.txt"))
     (let ((entry (car (che-changed-file-ledger-entries
                        (che-changed-files-current session)))))
       (should (equal "final.txt" (che-changed-file-entry-path entry)))
       (should (eq 'added (che-changed-file-entry-operation entry)))
       (should (equal '("draft.txt")
                      (che-changed-file-entry-rename-history entry)))))))

(ert-deftest che-changed-files-appends-durable-state-before-events ()
  "Successful writes and rollback retain history and publish durable revisions."
  (che-test-with-temp-dir
   (let* ((che-session-directory temp-dir)
          (che-changed-files--registry (make-hash-table :test 'equal))
          (session (che-changed-files-test--session temp-dir))
          (message (make-che-message :id "retained-change-history" :role :user
                                    :content "Keep this message"
                                    :timestamp (current-time)))
          (events 0))
     (che-session-add-message session message)
     (che-session-save session)
     (let* ((file (che-session--file-name (che-session-id session)))
            (before (with-temp-buffer (insert-file-contents file)
                                      (buffer-string))))
       (cl-letf (((symbol-function 'che-session-save)
                  (lambda (&rest _) (error "Changed files rewrote history")))
                 ((symbol-function 'che-event-emit)
                  (lambda (_type &rest args)
                    (let* ((che-changed-files--registry
                            (make-hash-table :test 'equal))
                           (loaded (che-session-load (che-session-id session)))
                           (ledger (che-changed-files-current loaded)))
                      (should (= (alist-get 'revision (plist-get args :payload))
                                 (che-changed-file-ledger-revision ledger)))
                      (cl-incf events)))))
         (che-changed-files-record-success
          session "checkpoint-append"
          (list (che-changed-files-test--fact temp-dir "first.txt" 'added 1))
          '("first.txt"))
         (che-changed-files-record-success
          session "checkpoint-later"
          (list (che-changed-files-test--fact temp-dir "second.txt" 'added 2))
          '("second.txt"))
         (che-changed-files-rollback-evidence session "checkpoint-later"))
       (let* ((after (with-temp-buffer (insert-file-contents file)
                                      (buffer-string)))
              (che-changed-files--registry (make-hash-table :test 'equal))
              (loaded (che-session-load (che-session-id session)))
              (ledger (che-changed-files-current loaded)))
         (should (string-prefix-p before after))
         (should (> (length after) (length before)))
         (should (= 3 events))
         (should (= 3 (che-changed-file-ledger-revision ledger)))
         (should (equal '("first.txt")
                        (mapcar #'che-changed-file-entry-path
                                (che-changed-file-ledger-entries ledger))))
         (should (= 1 (length (che-session-messages loaded))))
         (should (equal "retained-change-history"
                        (che-message-id (car (che-session-messages loaded))))))))))

(ert-deftest che-changed-files-persists-one-exact-shape ()
  "The session round trip preserves the ledger and rejects versioned data."
  (che-test-with-temp-dir
   (let* ((che-changed-files--registry (make-hash-table :test 'equal))
          (session (che-changed-files-test--session temp-dir)))
     (che-changed-files-record-success
      session "checkpoint-1"
      (list (che-changed-files-test--fact temp-dir "persist.txt" 'modified 1))
      '("persist.txt"))
     (clrhash che-changed-files--registry)
     (let* ((reloaded (che-session-load (che-session-id session)))
            (entry (car (che-changed-file-ledger-entries
                         (che-changed-files-current reloaded)))))
       (should (equal (che-changed-file-entry-path entry) "persist.txt")))
     (let ((persisted
            (che-session-metadata-get session 'changed-file-ledger)))
       (should-not (assoc 'schemaVersion persisted))
       (should-not (assoc 'schemaVersion
                          (aref (alist-get 'contributions persisted) 0)))
       (should-not (assoc 'schemaVersion
                          (aref (alist-get 'entries persisted) 0))))
     (clrhash che-changed-files--registry)
     (che-session-metadata-set
      session 'changed-file-ledger
      '((schemaVersion . 1) (revision . 1)
        (contributions . []) (entries . [])))
     (should-error (che-changed-files-current session)
                   :type 'che-changed-files-error))))

(ert-deftest che-checkpoint-success-is-the-changed-file-attribution-boundary ()
  "Only completed direct writes enter the ledger; unrelated dirt does not."
  (che-test-with-temp-dir
   (let* ((che-checkpoint-directory
           (expand-file-name "checkpoints/" che-state-dir))
          (che-checkpoint--registry (make-hash-table :test 'equal))
          (che-changed-files--registry (make-hash-table :test 'equal))
          (che-files-allowed-directories (list temp-dir))
          (default-directory temp-dir)
          (session (che-changed-files-test--session temp-dir))
          (written (expand-file-name "written.txt" temp-dir))
          (captured-only (expand-file-name "captured-only.txt" temp-dir))
          (unrelated (expand-file-name "unrelated.txt" temp-dir))
          (write-call `(:name "files_write"
                        :arguments (("path" . ,written))))
          (captured-call `(:name "files_write"
                           :arguments (("path" . ,captured-only)))))
     (che-checkpoint-create session :turn-id 1)
     (che-checkpoint-before-tool session 1 write-call)
     (with-temp-file written (insert "owned"))
     (with-temp-file unrelated (insert "user dirt"))
     (che-checkpoint-complete-tool session 1 write-call)
     (che-checkpoint-before-tool session 1 captured-call)
     (let ((entries (che-changed-file-ledger-entries
                     (che-changed-files-current session))))
       (should (= (length entries) 1))
       (should (equal (che-changed-file-entry-path (car entries))
                      "written.txt"))
       (should (eq (che-changed-file-entry-operation (car entries)) 'added))))))

(ert-deftest che-checkpoint-rename-and-rollback-update-the-ledger ()
  "A completed move is one rename entry and code rollback removes its evidence."
  (che-test-with-temp-dir
   (let* ((che-checkpoint-directory
           (expand-file-name "checkpoints/" che-state-dir))
          (che-checkpoint--registry (make-hash-table :test 'equal))
          (che-changed-files--registry (make-hash-table :test 'equal))
          (che-files-allowed-directories (list temp-dir))
          (default-directory temp-dir)
          (session (che-changed-files-test--session temp-dir))
          (source (expand-file-name "old.txt" temp-dir))
          (target (expand-file-name "new.txt" temp-dir))
          (patch (mapconcat
                  #'identity
                  '("*** Begin Patch"
                    "*** Update File: old.txt"
                    "*** Move to: new.txt"
                    "*** End Patch")
                  "\n"))
          (call `(:name "apply_patch" :arguments (("patch" . ,patch)))))
     (with-temp-file source (insert "content\n"))
     (let ((checkpoint (che-checkpoint-create session :turn-id 1)))
       (che-checkpoint-before-tool session 1 call)
       (rename-file source target)
       (che-checkpoint-complete-tool session 1 call)
       (let ((entry (car (che-changed-file-ledger-entries
                          (che-changed-files-current session)))))
         (should (equal (che-changed-file-entry-path entry) "new.txt"))
         (should (eq (che-changed-file-entry-operation entry) 'renamed))
         (should (equal (che-changed-file-entry-rename-history entry)
                        '("old.txt"))))
       (che-checkpoint-rollback-code
        (che-checkpoint-get (che-checkpoint-id checkpoint)
                             (che-session-id session)))
       (should (file-exists-p source))
       (should-not (file-exists-p target))
       (should-not (che-changed-file-ledger-entries
                    (che-changed-files-current session)))))))

(provide 'test-che-changed-files)
;;; test-che-changed-files.el ends here
