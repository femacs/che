;;; test-che-files.el --- Tests for che-files.el -*- lexical-binding: t -*-

;; Copyright (C) 2026 che contributors

;; Author: che contributors
;; Keywords: tests

;; This file is not part of GNU Emacs.

;;; Commentary:

;; Unit tests for che-files.el file operations module.

;;; Code:

(require 'ert)
(require 'cl-lib)
(require 'test-helper)
(require 'che-files)

;; ------------------------------------------------------------------
;; Security and Path Validation
;; ------------------------------------------------------------------

(ert-deftest che-files-safe-path-allows-valid-paths ()
  "Test that valid paths are accepted."
  (let ((che-files-allowed-directories '("~/test/"))
        (che-files-deny-patterns nil))
    (should (che-files--safe-path-p "~/test/file.txt"))))

(ert-deftest che-files-safe-path-rejects-outside-allowed ()
  "Test that paths outside allowed directories are rejected."
  (let ((che-files-allowed-directories '("~/safe/")))
    (should-error (che-files--safe-path-p "~/outside/file.txt"))))

(ert-deftest che-files-safe-path-rejects-denied-patterns ()
  "Test that denied file patterns are rejected."
  (let ((che-files-allowed-directories '("~/"))
        (che-files-deny-patterns '("\\.key$")))
    (should-error (che-files--safe-path-p "~/secret.key"))))

(ert-deftest che-files-safe-path-rejects-symlink-escaping-allowed-root ()
  "Test that symlinks cannot escape the allowed root."
  (skip-unless (fboundp 'make-symbolic-link))
  (che-test-with-temp-dir
   (let* ((outside-dir (make-temp-file "che-outside-" t))
          (link-path (expand-file-name "escape-link" temp-dir))
          (che-files-allowed-directories (list temp-dir)))
     (unwind-protect
         (progn
           (make-symbolic-link outside-dir link-path t)
           (should-error (che-files--safe-path-p (expand-file-name "secret.txt" link-path))))
       (when (file-directory-p outside-dir)
         (delete-directory outside-dir t))))))

(ert-deftest che-files-default-allowed-directories-do-not-include-home-root ()
  "Test default file access is not the entire home directory."
  (should-not (member "~/" che-files-allowed-directories)))

;; ------------------------------------------------------------------
;; Basic File Operations
;; ------------------------------------------------------------------

(ert-deftest che-files-read-existing-file ()
  "Test reading content from existing file."
  (che-test-with-temp-dir
   (let* ((test-file (expand-file-name "test.txt" temp-dir))
          (che-files-allowed-directories (list temp-dir)))
     (with-temp-file test-file
       (insert "Hello World"))
     (let ((result (che-files-read test-file)))
       (should (plistp result))
       (should (string= (plist-get result :content) "Hello World"))
       (should (equal (plist-get result :path) (file-truename test-file)))))))

(ert-deftest che-files-read-respects-offset-and-limit ()
  "Test partial reads apply both OFFSET and LIMIT."
  (che-test-with-temp-dir
   (let* ((test-file (expand-file-name "test.txt" temp-dir))
          (che-files-allowed-directories (list temp-dir)))
     (with-temp-file test-file
       (insert "0123456789"))
     (let ((result (che-files-read test-file 2 4)))
       (should (string= (plist-get result :content) "2345"))
       (should (= (plist-get result :size) 4))))))

(ert-deftest che-files-read-rejects-oversized-file ()
  "Test reads fail when the file exceeds the configured size limit."
  (che-test-with-temp-dir
   (let* ((test-file (expand-file-name "large.txt" temp-dir))
          (che-files-allowed-directories (list temp-dir))
          (che-files-max-size 4))
     (with-temp-file test-file
       (insert "12345"))
     (should-error (che-files-read test-file)))))

(ert-deftest che-files-read-lines-specific-range ()
  "Test reading specific line range."
  (che-test-with-temp-dir
   (let* ((test-file (expand-file-name "test.txt" temp-dir))
          (che-files-allowed-directories (list temp-dir)))
     (with-temp-file test-file
       (insert "line1\nline2\nline3\nline4\nline5\n"))
     (let ((result (che-files-read-lines test-file 2 3)))
       (should (= (plist-get result :start) 2))
       (should (= (plist-get result :end) 4))
       (should (= (length (plist-get result :lines)) 3))
       (should (string= (car (plist-get result :lines)) "line2"))))))

(ert-deftest che-files-read-lines-clamps-nonpositive-start-line ()
  "Test read-lines normalizes nonpositive start lines to the first line."
  (che-test-with-temp-dir
   (let* ((test-file (expand-file-name "test.txt" temp-dir))
          (che-files-allowed-directories (list temp-dir)))
     (with-temp-file test-file
       (insert "line1\nline2\nline3\n"))
     (let ((result (che-files-read-lines test-file 0 2)))
       (should (= (plist-get result :start) 1))
       (should (= (plist-get result :end) 2))
       (should (equal (plist-get result :lines) '("line1" "line2")))))))

(ert-deftest che-files-read-lines-beyond-eof-returns-coherent-empty-range ()
  "Test read-lines returns an empty but coherent range beyond EOF."
  (che-test-with-temp-dir
   (let* ((test-file (expand-file-name "test.txt" temp-dir))
          (che-files-allowed-directories (list temp-dir)))
     (with-temp-file test-file
       (insert "line1\nline2\nline3\n"))
     (let ((result (che-files-read-lines test-file 10 2)))
       (should (= (plist-get result :start) 4))
       (should (= (plist-get result :end) 3))
       (should (equal (plist-get result :lines) nil))))))

(ert-deftest che-files-read-lines-zero-length-request-returns-empty-range ()
  "Test read-lines keeps empty requests coherent."
  (che-test-with-temp-dir
   (let* ((test-file (expand-file-name "test.txt" temp-dir))
          (che-files-allowed-directories (list temp-dir)))
     (with-temp-file test-file
       (insert "line1\nline2\nline3\n"))
     (let ((result (che-files-read-lines test-file 2 0)))
       (should (= (plist-get result :start) 2))
       (should (= (plist-get result :end) 1))
       (should (equal (plist-get result :lines) nil))))))

;; ------------------------------------------------------------------
;; Run-local read-set consistency
;; ------------------------------------------------------------------

(defmacro che-test-with-enforced-read-set (&rest body)
  "Run BODY with a fresh, enforced file observation set."
  (declare (indent 0) (debug t))
  `(let ((che-files-current-read-set (make-hash-table :test 'equal))
         (che-files-enforce-read-set t))
     ,@body))

(ert-deftest che-files-read-set-allows-unchanged-write ()
  "An observed file can be changed while its version remains current."
  (che-test-with-temp-dir
   (let* ((path (expand-file-name "observed.txt" temp-dir))
          (che-files-allowed-directories (list temp-dir)))
     (with-temp-file path (insert "old"))
     (che-test-with-enforced-read-set
       (let* ((che-files-current-observation-context
               '(:session-id "session-1" :turn-id 3 :run-id "run-4"))
              (read-result (che-files-read path))
              (version-info (plist-get read-result :version-info))
              (write-result
               (che-files-write path "new" nil nil
                                 (plist-get read-result :version))))
         (should (string-prefix-p "file:sha256:"
                                  (plist-get read-result :version)))
         (should (string-prefix-p "file:sha256:"
                                  (plist-get write-result :version)))
         (should-not (plist-member version-info :schema-version))
         (should (integerp (plist-get version-info :observed-at)))
         (should (equal (plist-get version-info :session-id) "session-1"))
         (should (= (plist-get version-info :turn-id) 3))
         (should (equal (plist-get version-info :run-id) "run-4"))
         (should (string= (with-temp-buffer
                            (insert-file-contents path)
                            (buffer-string))
                          "new")))))))

(ert-deftest che-files-read-set-durable-roundtrip-preserves-observations ()
  "Restart retains exact file evidence instead of silently rereading disk."
  (che-test-with-temp-dir
   (let* ((path (expand-file-name "observed.txt" temp-dir))
          (che-files-allowed-directories (list temp-dir)))
     (with-temp-file path (insert "observed"))
     (che-test-with-enforced-read-set
       (let ((che-files-current-observation-context
              '(:session-id "session-1" :turn-id 3 :run-id "run-4")))
         (che-files-read path))
       (let* ((stored (che-files-read-set-to-alist
                       che-files-current-read-set))
              (restored (che-files-read-set-from-alist stored))
              (observation (gethash (file-truename path) restored)))
         (should (= 1 (hash-table-count restored)))
         (should (eq 'file (che-file-observation-kind observation)))
         (should (equal "session-1"
                        (che-file-observation-session-id observation)))
         (should (equal (che-file-observation-digest
                         (gethash (file-truename path)
                                  che-files-current-read-set))
                        (che-file-observation-digest observation))))))))

(ert-deftest che-files-read-set-rejects-existing-write-without-read ()
  "An existing file cannot be changed without a run-local observation."
  (che-test-with-temp-dir
   (let* ((path (expand-file-name "unread.txt" temp-dir))
          (che-files-allowed-directories (list temp-dir)))
     (with-temp-file path (insert "original"))
     (che-test-with-enforced-read-set
       (should-error (che-files-write path "replacement")
                     :type 'che-files-file-not-read))
     (should (string= (with-temp-buffer
                        (insert-file-contents path)
                        (buffer-string))
                      "original")))))

(ert-deftest che-files-read-set-rejects-external-edit-after-read ()
  "A disk change after reading is rejected without overwriting it."
  (che-test-with-temp-dir
   (let* ((path (expand-file-name "stale.txt" temp-dir))
          (che-files-allowed-directories (list temp-dir)))
     (with-temp-file path (insert "original"))
     (che-test-with-enforced-read-set
       (che-files-read-lines path 1 1)
       (with-temp-file path (insert "external"))
       (should-error (che-files-replace path "external" "agent")
                     :type 'che-files-stale-file))
     (should (string= (with-temp-buffer
                        (insert-file-contents path)
                        (buffer-string))
                      "external")))))

(ert-deftest che-files-read-set-rejects-modified-visiting-buffer ()
  "Unsaved user edits in a visiting buffer are never overwritten."
  (che-test-with-temp-dir
   (let* ((path (expand-file-name "buffer.txt" temp-dir))
          (che-files-allowed-directories (list temp-dir))
          buffer)
     (with-temp-file path (insert "disk"))
     (unwind-protect
         (che-test-with-enforced-read-set
           (che-files-read path)
           (setq buffer (find-file-noselect path))
           (with-current-buffer buffer
             (goto-char (point-max))
             (insert " unsaved"))
           (should-error (che-files-write path "agent")
                         :type 'che-files-stale-file))
       (when (buffer-live-p buffer)
         (with-current-buffer buffer (set-buffer-modified-p nil))
         (kill-buffer buffer)))
     (should (string= (with-temp-buffer
                        (insert-file-contents path)
                        (buffer-string))
                      "disk")))))

(ert-deftest che-files-read-set-new-file-and-competing-creation ()
  "New files work, while a path observed absent rejects later creation."
  (che-test-with-temp-dir
   (let* ((fresh (expand-file-name "fresh.txt" temp-dir))
          (contended (expand-file-name "contended.txt" temp-dir))
          (che-files-allowed-directories (list temp-dir)))
     (che-test-with-enforced-read-set
       (che-files-write fresh "created")
       (should (string= (with-temp-buffer
                          (insert-file-contents fresh)
                          (buffer-string))
                        "created"))
       (che-files--record-observation
        contended (che-files--path-version contended nil))
       (with-temp-file contended (insert "competitor"))
       (should-error (che-files-write contended "agent")
                     :type 'che-files-stale-file))
     (should (string= (with-temp-buffer
                        (insert-file-contents contended)
                        (buffer-string))
                      "competitor")))))

(ert-deftest che-files-read-set-rejects-model-version-mismatch ()
  "A caller-provided token must agree with the runtime observation."
  (che-test-with-temp-dir
   (let* ((path (expand-file-name "token.txt" temp-dir))
          (che-files-allowed-directories (list temp-dir)))
     (with-temp-file path (insert "original"))
     (che-test-with-enforced-read-set
       (che-files-read path)
       (should-error (che-files-write path "agent" nil nil "file:sha256:wrong")
                     :type 'che-files-version-mismatch)))))

(ert-deftest che-files-read-set-keeps-multi-file-patch-atomic-on-drift ()
  "One stale file rejects a multi-file patch before any file is changed."
  (che-test-with-temp-dir
   (let* ((default-directory temp-dir)
          (path-a (expand-file-name "a.txt" temp-dir))
          (path-b (expand-file-name "b.txt" temp-dir))
          (che-files-allowed-directories (list temp-dir))
          (patch (mapconcat
                  #'identity
                  '("*** Begin Patch"
                    "*** Update File: a.txt"
                    "@@"
                    "-alpha"
                    "+ALPHA"
                    "*** Update File: b.txt"
                    "@@"
                    "-external"
                    "+BETA"
                    "*** End Patch")
                  "\n")))
     (with-temp-file path-a (insert "alpha\n"))
     (with-temp-file path-b (insert "beta\n"))
     (che-test-with-enforced-read-set
       (che-files-read path-a)
       (che-files-read path-b)
       (with-temp-file path-b (insert "external\n"))
       (should-error (che-files-apply-patch patch)
                     :type 'che-files-stale-file))
     (should (string= (with-temp-buffer
                        (insert-file-contents path-a)
                        (buffer-string))
                      "alpha\n"))
     (should (string= (with-temp-buffer
                        (insert-file-contents path-b)
                        (buffer-string))
                      "external\n")))))

(ert-deftest che-files-read-set-revalidates-multi-file-patch-at-commit ()
  "Drift between planning and commit rejects the entire patch."
  (che-test-with-temp-dir
   (let* ((default-directory temp-dir)
          (path-a (expand-file-name "commit-a.txt" temp-dir))
          (path-b (expand-file-name "commit-b.txt" temp-dir))
          (che-files-allowed-directories (list temp-dir))
          (patch (mapconcat
                  #'identity
                  '("*** Begin Patch"
                    "*** Update File: commit-a.txt"
                    "@@"
                    "-alpha"
                    "+ALPHA"
                    "*** Update File: commit-b.txt"
                    "@@"
                    "-beta"
                    "+BETA"
                    "*** End Patch")
                  "\n"))
          (original-commit
           (symbol-function 'che-files--commit-planned-file-states)))
     (with-temp-file path-a (insert "alpha\n"))
     (with-temp-file path-b (insert "beta\n"))
     (che-test-with-enforced-read-set
       (che-files-read path-a)
       (che-files-read path-b)
       (cl-letf (((symbol-function 'che-files--commit-planned-file-states)
                  (lambda (states &optional paths)
                    (with-temp-file path-b (insert "external\n"))
                    (funcall original-commit states paths))))
         (should-error (che-files-apply-patch patch)
                       :type 'che-files-stale-file)))
     (should (string= (with-temp-buffer
                        (insert-file-contents path-a)
                        (buffer-string))
                      "alpha\n"))
     (should (string= (with-temp-buffer
                        (insert-file-contents path-b)
                        (buffer-string))
                      "external\n")))))

(ert-deftest che-files-read-set-validates-move-source-and-target ()
  "Moves require a current source and an unchanged absent destination."
  (che-test-with-temp-dir
   (let* ((source (expand-file-name "source.txt" temp-dir))
          (target (expand-file-name "target.txt" temp-dir))
          (che-files-allowed-directories (list temp-dir)))
     (with-temp-file source (insert "source"))
     (che-test-with-enforced-read-set
       (che-files-read source)
       (che-files--record-observation
        target (che-files--path-version target nil))
       (with-temp-file target (insert "competitor"))
       (should-error (che-files-move source target)
                     :type 'che-files-stale-file))
     (should (file-exists-p source))
     (should (string= (with-temp-buffer
                        (insert-file-contents target)
                        (buffer-string))
                      "competitor")))))

(ert-deftest che-files-read-set-allows-observed-delete ()
  "An unchanged observed file can be deleted and becomes absent."
  (che-test-with-temp-dir
   (let* ((path (expand-file-name "delete.txt" temp-dir))
          (che-files-allowed-directories (list temp-dir)))
     (with-temp-file path (insert "delete me"))
     (che-test-with-enforced-read-set
       (che-files-read path)
       (let ((result (che-files-delete path)))
         (should (equal (plist-get result :version) "absent"))))
     (should-not (file-exists-p path)))))

(ert-deftest che-files-read-set-allows-delete-then-add-in-one-patch ()
  "A read existing path can be replaced through delete then add."
  (che-test-with-temp-dir
   (let* ((default-directory temp-dir)
          (path (expand-file-name "replace.txt" temp-dir))
          (che-files-allowed-directories (list temp-dir))
          (patch (mapconcat
                  #'identity
                  '("*** Begin Patch"
                    "*** Delete File: replace.txt"
                    "*** Add File: replace.txt"
                    "+new"
                    "*** End Patch")
                  "\n")))
     (with-temp-file path (insert "old\n"))
     (che-test-with-enforced-read-set
       (che-files-read path)
       (che-files-apply-patch patch))
     (should (string= (with-temp-buffer
                        (insert-file-contents path)
                        (buffer-string))
                      "new\n")))))

(ert-deftest che-files-read-set-allows-observed-move-chain ()
  "A read source can move through initially absent intermediate paths."
  (che-test-with-temp-dir
   (let* ((default-directory temp-dir)
          (source (expand-file-name "source.txt" temp-dir))
          (target (expand-file-name "target.txt" temp-dir))
          (che-files-allowed-directories (list temp-dir))
          (patch (mapconcat
                  #'identity
                  '("*** Begin Patch"
                    "*** Update File: source.txt"
                    "*** Move to: middle.txt"
                    "*** Update File: middle.txt"
                    "*** Move to: target.txt"
                    "*** End Patch")
                  "\n")))
     (with-temp-file source (insert "content\n"))
     (che-test-with-enforced-read-set
       (che-files-read source)
       (che-files-apply-patch patch))
     (should-not (file-exists-p source))
     (should-not (file-exists-p (expand-file-name "middle.txt" temp-dir)))
     (should (string= (with-temp-buffer
                        (insert-file-contents target)
                        (buffer-string))
                      "content\n")))))

(ert-deftest che-files-exists-p-checks-file ()
  "Test file existence check."
  (che-test-with-temp-dir
   (let* ((test-file (expand-file-name "exists.txt" temp-dir))
          (che-files-allowed-directories (list temp-dir)))
     (with-temp-file test-file nil)
     (let ((result (che-files-exists-p test-file)))
       (should (plist-get result :exists))
       (should (eq (plist-get result :type) 'file))))))

(ert-deftest che-files-exists-p-checks-directory ()
  "Test existence check reports directory type."
  (che-test-with-temp-dir
   (let ((test-dir (expand-file-name "exists-dir" temp-dir))
         (che-files-allowed-directories (list temp-dir)))
     (make-directory test-dir)
     (let ((result (che-files-exists-p test-dir)))
       (should (plist-get result :exists))
       (should (eq (plist-get result :type) 'directory))))))

(ert-deftest che-files-list-directory ()
  "Test listing directory contents."
  (che-test-with-temp-dir
   (let ((che-files-allowed-directories (list temp-dir)))
     (with-temp-file (expand-file-name "file1.txt" temp-dir) nil)
     (with-temp-file (expand-file-name "file2.txt" temp-dir) nil)
     (make-directory (expand-file-name "subdir" temp-dir))
     (let ((result (che-files-list temp-dir)))
       (should (= (length result) 3))))))

(ert-deftest che-files-list-directory-applies-pattern-filter ()
  "Test non recursive listing filters by filename pattern."
  (che-test-with-temp-dir
   (let ((che-files-allowed-directories (list temp-dir)))
     (with-temp-file (expand-file-name "keep.txt" temp-dir) nil)
     (with-temp-file (expand-file-name "skip.md" temp-dir) nil)
     (let ((result (che-files-list temp-dir "\\.txt$")))
       (should (= (length result) 1))
       (should (string= (plist-get (car result) :name) "keep.txt"))))))

(ert-deftest che-files-list-recursive-keeps-plist-shape ()
  "Test recursive listing returns plist entries like non recursive mode."
  (che-test-with-temp-dir
   (let ((che-files-allowed-directories (list temp-dir)))
     (make-directory (expand-file-name "sub" temp-dir))
     (with-temp-file (expand-file-name "sub/file.txt" temp-dir) nil)
     (let ((result (che-files-list temp-dir "file\\.txt$" t)))
       (should (= (length result) 1))
       (should (plist-get (car result) :path))
       (should (equal (plist-get (car result) :type) 'file))))))

;; ------------------------------------------------------------------
;; File Movement
;; ------------------------------------------------------------------

(ert-deftest che-files-move-renames-file ()
  "Test moving or renaming a file."
  (che-test-with-temp-dir
   (let* ((source (expand-file-name "old.txt" temp-dir))
          (dest (expand-file-name "new.txt" temp-dir))
          (che-files-allowed-directories (list temp-dir)))
     (with-temp-file source
       (insert "content"))
     (che-files-move source dest)
     (should-not (file-exists-p source))
     (should (file-exists-p dest))
     (should (string= (with-temp-buffer
                        (insert-file-contents dest)
                        (buffer-string))
                      "content")))))

(ert-deftest che-files-move-canonicalizes-dotdot-destination ()
  "Test move reports a canonical destination path when dot segments are used."
  (che-test-with-temp-dir
   (let* ((source (expand-file-name "old.txt" temp-dir))
          (che-files-allowed-directories (list temp-dir))
          result)
     (with-temp-file source
       (insert "content"))
     (let ((default-directory temp-dir))
       (setq result
             (che-files-move "./old.txt" "./nested/../new.txt")))
     (should (equal (plist-get result :source)
                    (file-truename source)))
     (should (equal (plist-get result :destination)
                    (file-truename (expand-file-name "new.txt" temp-dir))))
     (should (file-exists-p (expand-file-name "new.txt" temp-dir)))
     (should-not (file-exists-p source)))))

(ert-deftest che-files-move-rejects-existing-destination-without-overwrite ()
  "Test move fails if destination exists and overwrite is nil."
  (che-test-with-temp-dir
   (let* ((source (expand-file-name "old.txt" temp-dir))
          (dest (expand-file-name "new.txt" temp-dir))
          (che-files-allowed-directories (list temp-dir)))
     (with-temp-file source
       (insert "source"))
     (with-temp-file dest
       (insert "dest"))
     (should-error (che-files-move source dest))
     (should (string= (with-temp-buffer
                        (insert-file-contents source)
                        (buffer-string))
                      "source"))
     (should (string= (with-temp-buffer
                        (insert-file-contents dest)
                        (buffer-string))
                      "dest")))))

(ert-deftest che-files-copy-duplicates-file ()
  "Test copying a file."
  (che-test-with-temp-dir
   (let* ((source (expand-file-name "source.txt" temp-dir))
          (dest (expand-file-name "dest.txt" temp-dir))
          (che-files-allowed-directories (list temp-dir)))
     (with-temp-file source
       (insert "original"))
     (che-files-copy source dest)
     (should (file-exists-p source))
     (should (file-exists-p dest))
     (should (string= (with-temp-buffer
                        (insert-file-contents dest)
                        (buffer-string))
                      "original")))))

(ert-deftest che-files-copy-rejects-existing-destination-without-overwrite ()
  "Test copy fails if destination exists and overwrite is nil."
  (che-test-with-temp-dir
   (let* ((source (expand-file-name "source.txt" temp-dir))
          (dest (expand-file-name "dest.txt" temp-dir))
          (che-files-allowed-directories (list temp-dir)))
     (with-temp-file source
       (insert "source"))
     (with-temp-file dest
       (insert "dest"))
     (should-error (che-files-copy source dest))
     (should (string= (with-temp-buffer
                        (insert-file-contents source)
                        (buffer-string))
                      "source"))
     (should (string= (with-temp-buffer
                        (insert-file-contents dest)
                        (buffer-string))
                      "dest")))))

(ert-deftest che-files-delete-removes-file ()
  "Test deleting a file."
  (che-test-with-temp-dir
   (let* ((test-file (expand-file-name "delete.txt" temp-dir))
          (che-files-allowed-directories (list temp-dir)))
     (with-temp-file test-file nil)
     (should (file-exists-p test-file))
     (che-files-delete test-file)
     (should-not (file-exists-p test-file)))))

(ert-deftest che-files-delete-removes-directory-recursively ()
  "Test deleting a directory tree with RECURSIVE."
  (che-test-with-temp-dir
   (let* ((test-dir (expand-file-name "tree" temp-dir))
          (nested-file (expand-file-name "tree/sub/file.txt" temp-dir))
          (che-files-allowed-directories (list temp-dir)))
     (make-directory (file-name-directory nested-file) t)
     (with-temp-file nested-file
       (insert "content"))
     (che-files-delete test-dir t)
     (should-not (file-exists-p test-dir)))))

(ert-deftest che-files-mkdir-creates-directory ()
  "Test creating a directory."
  (che-test-with-temp-dir
   (let* ((new-dir (expand-file-name "newdir" temp-dir))
          (che-files-allowed-directories (list temp-dir)))
     (che-files-mkdir new-dir)
     (should (file-directory-p new-dir)))))

(ert-deftest che-files-mkdir-creates-parent-directories ()
  "Test creating nested directories when PARENTS is non nil."
  (che-test-with-temp-dir
   (let* ((new-dir (expand-file-name "a/b/c" temp-dir))
          (che-files-allowed-directories (list temp-dir)))
     (che-files-mkdir new-dir t)
     (should (file-directory-p new-dir)))))

;; ------------------------------------------------------------------
;; Content Modification
;; ------------------------------------------------------------------

(ert-deftest che-files-write-creates-file ()
  "Test writing content to new file."
  (che-test-with-temp-dir
   (let* ((test-file (expand-file-name "write.txt" temp-dir))
          (che-files-allowed-directories (list temp-dir)))
     (che-files-write test-file "new content")
     (should (file-exists-p test-file))
     (should (string= (with-temp-buffer
                        (insert-file-contents test-file)
                        (buffer-string))
                      "new content")))))

(ert-deftest che-files-write-creates-parent-directories ()
  "Test writing a new file also creates missing parent directories."
  (che-test-with-temp-dir
   (let* ((test-file (expand-file-name "nested/path/write.txt" temp-dir))
          (che-files-allowed-directories (list temp-dir)))
     (che-files-write test-file "new content")
     (should (file-exists-p test-file))
     (should (string= (with-temp-buffer
                        (insert-file-contents test-file)
                        (buffer-string))
                      "new content")))))

(ert-deftest che-files-write-canonicalizes-dot-segment-paths ()
  "Test writes normalize dot segments before reporting the saved path."
  (che-test-with-temp-dir
   (let* ((che-files-allowed-directories (list temp-dir))
          (relative-path "./nested/../target.txt")
          (result (let ((default-directory temp-dir))
                    (che-files-write relative-path "hello"))))
     (should (equal (plist-get result :path)
                    (file-truename (expand-file-name "target.txt" temp-dir))))
     (should (file-exists-p (expand-file-name "target.txt" temp-dir))))))

(ert-deftest che-files-write-appends-content ()
  "Test appending content to file."
  (che-test-with-temp-dir
   (let* ((test-file (expand-file-name "append.txt" temp-dir))
          (che-files-allowed-directories (list temp-dir)))
     (che-files-write test-file "first ")
     (che-files-write test-file "second" t)
     (should (string= (with-temp-buffer
                        (insert-file-contents test-file)
                        (buffer-string))
                      "first second")))))

(ert-deftest che-files-write-rejects-directory-path ()
  "Test writes reject directory targets with a stable error."
  (che-test-with-temp-dir
   (let ((target-dir (expand-file-name "target" temp-dir))
         (che-files-allowed-directories (list temp-dir)))
     (make-directory target-dir)
     (should
      (string-match-p
       "Edit failed: path is a directory"
       (error-message-string
        (should-error (che-files-write target-dir "hello")))))
     (should (file-directory-p target-dir)))))

(ert-deftest che-files-write-append-creates-missing-file ()
  "Test append mode can create a new file when none exists yet."
  (che-test-with-temp-dir
   (let* ((test-file (expand-file-name "nested/append.txt" temp-dir))
          (che-files-allowed-directories (list temp-dir)))
     (che-files-write test-file "first" t)
     (should (file-exists-p test-file))
     (should (string= (with-temp-buffer
                        (insert-file-contents test-file)
                        (buffer-string))
                      "first")))))

(ert-deftest che-files-open-file-reports-actual-eof-position ()
  "Test open file reports the actual landing position beyond EOF."
  (che-test-with-temp-dir
   (let* ((test-file (expand-file-name "open.txt" temp-dir))
          (che-files-allowed-directories (list temp-dir))
          opened-buffer)
     (with-temp-file test-file
       (insert "abc\nxy\n"))
     (unwind-protect
         (cl-letf (((symbol-function 'pop-to-buffer)
                    (lambda (buffer &rest _args)
                      (setq opened-buffer buffer)
                      buffer)))
           (let ((result (che-files-open-file test-file 99)))
             (should (string= (plist-get result :status) "opened"))
             (should (= (plist-get result :line) 3))
             (should (= (plist-get result :column) 1))
             (with-current-buffer opened-buffer
               (should (= (line-number-at-pos) 3))
               (should (= (current-column) 0)))))
       (when (buffer-live-p opened-buffer)
         (kill-buffer opened-buffer))))))

(ert-deftest che-files-open-file-clamps-column-to-line-end ()
  "Test open file reports the actual landing column past line end."
  (che-test-with-temp-dir
   (let* ((test-file (expand-file-name "open.txt" temp-dir))
          (che-files-allowed-directories (list temp-dir))
          opened-buffer)
     (with-temp-file test-file
       (insert "abc\nxy\n"))
     (unwind-protect
         (cl-letf (((symbol-function 'pop-to-buffer)
                    (lambda (buffer &rest _args)
                      (setq opened-buffer buffer)
                      buffer)))
           (let ((result (che-files-open-file test-file 2 99)))
             (should (= (plist-get result :line) 2))
             (should (= (plist-get result :column) 3))
             (with-current-buffer opened-buffer
               (should (= (line-number-at-pos) 2))
               (should (= (current-column) 2)))))
       (when (buffer-live-p opened-buffer)
         (kill-buffer opened-buffer))))))

(ert-deftest che-files-open-file-without-position-reports-point-min ()
  "Test open file defaults to the first line and first column."
  (che-test-with-temp-dir
   (let* ((test-file (expand-file-name "open.txt" temp-dir))
          (che-files-allowed-directories (list temp-dir))
          opened-buffer)
     (with-temp-file test-file
       (insert "abc\nxy\n"))
     (unwind-protect
         (cl-letf (((symbol-function 'pop-to-buffer)
                    (lambda (buffer &rest _args)
                      (setq opened-buffer buffer)
                      buffer)))
           (let ((result (che-files-open-file test-file)))
             (should (= (plist-get result :line) 1))
             (should (= (plist-get result :column) 1))
             (with-current-buffer opened-buffer
               (should (= (line-number-at-pos) 1))
               (should (= (current-column) 0)))))
       (when (buffer-live-p opened-buffer)
         (kill-buffer opened-buffer))))))

(ert-deftest che-files-open-file-refreshes-stale-clean-buffer-without-prompt ()
  "A clean visiting buffer follows disk changes without interactive input."
  (che-test-with-temp-dir
   (let* ((test-file (expand-file-name "stale-open.txt" temp-dir))
          (che-files-allowed-directories (list temp-dir))
          (buffer nil))
     (with-temp-file test-file
       (insert "old\n"))
     (unwind-protect
         (progn
           (setq buffer (find-file-noselect test-file))
           (with-temp-file test-file
             (insert "new\n"))
           (set-file-times test-file (time-add (current-time) 2))
           (cl-letf (((symbol-function 'pop-to-buffer) #'identity)
                     ((symbol-function 'yes-or-no-p)
                      (lambda (&rest _args) (ert-fail "unexpected prompt")))
                     ((symbol-function 'y-or-n-p)
                      (lambda (&rest _args) (ert-fail "unexpected prompt"))))
             (che-files-open-file test-file))
           (with-current-buffer buffer
             (should (string= (buffer-string) "new\n"))
             (should-not (buffer-modified-p))
             (should (verify-visited-file-modtime buffer))))
       (when (buffer-live-p buffer)
         (kill-buffer buffer))))))

(ert-deftest che-files-open-file-refuses-stale-buffer-with-unsaved-edits ()
  "Opening never discards unsaved edits after the disk file changes."
  (che-test-with-temp-dir
   (let* ((test-file (expand-file-name "modified-open.txt" temp-dir))
          (che-files-allowed-directories (list temp-dir))
          (buffer nil))
     (with-temp-file test-file
       (insert "old\n"))
     (unwind-protect
         (progn
           (setq buffer (find-file-noselect test-file))
           (with-current-buffer buffer
             (goto-char (point-max))
             (insert "unsaved\n"))
           (with-temp-file test-file
             (insert "external\n"))
           (set-file-times test-file (time-add (current-time) 2))
           (should-error (che-files-open-file test-file)
                         :type 'che-files-stale-file)
           (with-current-buffer buffer
             (should (string= (buffer-string) "old\nunsaved\n"))
             (should (buffer-modified-p))))
       (when (buffer-live-p buffer)
         (with-current-buffer buffer
           (set-buffer-modified-p nil))
         (kill-buffer buffer))))))

(ert-deftest che-files-direct-mutations-refresh-open-buffer-without-prompt ()
  "Every direct mutation keeps an open clean buffer synchronized."
  (che-test-with-temp-dir
   (let ((che-files-allowed-directories (list temp-dir)))
     (dolist (case
              `(("write.txt" ,(lambda (path)
                                (che-files-write path "write\n"))
                 "write\n")
                ("replace.txt" ,(lambda (path)
                                  (che-files-replace path "old" "replace"))
                 "replace\n")
                ("insert.txt" ,(lambda (path)
                                 (che-files-insert-at path :end "insert\n"))
                 "old\ninsert\n")
                ("apply-patch.txt"
                 ,(lambda (_path)
                    (let ((default-directory temp-dir))
                      (che-files-apply-patch
                       (concat "*** Begin Patch\n"
                               "*** Update File: apply-patch.txt\n"
                               "@@\n"
                               "-old\n"
                               "+apply-patch\n"
                               "*** End Patch\n"))))
                 "apply-patch\n")))
       (let* ((path (expand-file-name (nth 0 case) temp-dir))
              (mutate (nth 1 case))
              (expected (nth 2 case))
              buffer)
         (with-temp-file path
           (insert "old\n"))
         (unwind-protect
             (progn
               (setq buffer (find-file-noselect path))
               (cl-letf (((symbol-function 'yes-or-no-p)
                          (lambda (&rest _args)
                            (ert-fail "unexpected yes-or-no prompt")))
                         ((symbol-function 'y-or-n-p)
                          (lambda (&rest _args)
                            (ert-fail "unexpected y-or-n prompt")))
                         ((symbol-function 'ask-user-about-supersession-threat)
                          (lambda (&rest _args)
                            (ert-fail "unexpected supersession prompt"))))
                 (funcall mutate path)
                 (with-current-buffer buffer
                   (should (string= (buffer-string) expected))
                   (should-not (buffer-modified-p))
                   (should (verify-visited-file-modtime buffer))
                   (goto-char (point-max))
                   (insert "local"))))
           (when (buffer-live-p buffer)
             (with-current-buffer buffer
               (set-buffer-modified-p nil))
             (kill-buffer buffer))))))))

(ert-deftest che-files-direct-mutations-refuse-unsaved-buffer-without-read-set ()
  "Direct mutations fail closed on unsaved buffers without read-set mode."
  (che-test-with-temp-dir
   (let ((che-files-allowed-directories (list temp-dir))
         (index 0))
     (dolist (mutate
              (list (lambda (path) (che-files-write path "agent\n"))
                    (lambda (path)
                      (che-files-replace path "disk" "agent"))
                    (lambda (path)
                      (che-files-insert-at path :end "agent\n"))))
       (let ((path (expand-file-name
                    (format "dirty-%d.txt" (cl-incf index)) temp-dir))
             buffer)
         (with-temp-file path
           (insert "disk\n"))
         (unwind-protect
             (progn
               (setq buffer (find-file-noselect path))
               (with-current-buffer buffer
                 (goto-char (point-max))
                 (insert "unsaved\n"))
               (should-error (funcall mutate path)
                             :type 'che-files-stale-file)
               (should (string= (with-temp-buffer
                                  (insert-file-contents path)
                                  (buffer-string))
                                "disk\n")))
           (when (buffer-live-p buffer)
             (with-current-buffer buffer
               (set-buffer-modified-p nil))
             (kill-buffer buffer))))))))

(ert-deftest che-files-apply-patch-refuses-unsaved-buffer-without-read-set ()
  "Transactional patching rejects unsaved buffers before its first write."
  (che-test-with-temp-dir
   (let* ((path (expand-file-name "dirty-apply.txt" temp-dir))
          (che-files-allowed-directories (list temp-dir))
          (default-directory temp-dir)
          buffer)
     (with-temp-file path
       (insert "disk\n"))
     (unwind-protect
         (progn
           (setq buffer (find-file-noselect path))
           (with-current-buffer buffer
             (goto-char (point-max))
             (insert "unsaved\n"))
           (should-error
            (che-files-apply-patch
             (concat "*** Begin Patch\n"
                     "*** Update File: dirty-apply.txt\n"
                     "@@\n"
                     "-disk\n"
                     "+agent\n"
                     "*** End Patch\n"))
            :type 'che-files-stale-file)
           (should (string= (with-temp-buffer
                              (insert-file-contents path)
                              (buffer-string))
                            "disk\n")))
       (when (buffer-live-p buffer)
         (with-current-buffer buffer
           (set-buffer-modified-p nil))
         (kill-buffer buffer))))))

(ert-deftest che-files-insert-at-rejects-directory-path ()
  "Test insert-at rejects directory targets with a stable error."
  (che-test-with-temp-dir
   (let ((target-dir (expand-file-name "insert-target" temp-dir))
         (che-files-allowed-directories (list temp-dir)))
     (make-directory target-dir)
     (should
      (string-match-p
       "Edit failed: path is a directory"
       (error-message-string
        (should-error (che-files-insert-at target-dir :end "hello")))))
     (should (file-directory-p target-dir)))))

(ert-deftest che-files-insert-at-rejects-missing-file-path ()
  "Test insert-at rejects missing files with a stable error."
  (che-test-with-temp-dir
   (let ((target-file (expand-file-name "missing-insert.txt" temp-dir))
         (che-files-allowed-directories (list temp-dir)))
     (should
      (string-match-p
       "file does not exist"
       (error-message-string
        (should-error (che-files-insert-at target-file :end "hello")))))
     (should-not (file-exists-p target-file)))))

(ert-deftest che-files-insert-at-rejects-invalid-position-with-stable-family ()
  "Test insert-at rejects unsupported positions without leaking internals."
  (che-test-with-temp-dir
   (let* ((test-file (expand-file-name "insert.txt" temp-dir))
          (che-files-allowed-directories (list temp-dir)))
     (with-temp-file test-file
       (insert "hello\n"))
     (should
      (string-match-p
       "Edit failed: insert position must be :beginning, :end, or a positive integer"
       (error-message-string
        (should-error (che-files-insert-at test-file 0 "oops"))))))))

(ert-deftest che-files-replace-modifies-content ()
  "Test replacing text in file."
  (che-test-with-temp-dir
   (let* ((test-file (expand-file-name "replace.txt" temp-dir))
          (che-files-allowed-directories (list temp-dir)))
     (with-temp-file test-file
       (insert "old text here"))
     (che-files-replace test-file "old" "new")
     (should (string= (with-temp-buffer
                        (insert-file-contents test-file)
                        (buffer-string))
                      "new text here")))))

(ert-deftest che-files-replace-rejects-ambiguous-match-without-constraints ()
  "Test replacing ambiguous text fails unless caller narrows the match."
  (che-test-with-temp-dir
   (let* ((test-file (expand-file-name "ambiguous.txt" temp-dir))
          (che-files-allowed-directories (list temp-dir)))
     (with-temp-file test-file
       (insert "repeat\nrepeat\n"))
     (should-error (che-files-replace test-file "repeat" "done"))
     (should (string= (with-temp-buffer
                        (insert-file-contents test-file)
                        (buffer-string))
                      "repeat\nrepeat\n")))))

(ert-deftest che-files-replace-all-preserves-differently-cased-text ()
  "Literal all replacement changes only the exact requested casing."
  (che-test-with-temp-dir
   (let* ((test-file (expand-file-name "case-sensitive.txt" temp-dir))
          (che-files-allowed-directories (list temp-dir))
          (case-fold-search t))
     (with-temp-file test-file (insert "Label\nlabel\nLABEL\nlabel\n"))
     (che-files-replace test-file "label" "newLabel" t)
     (should (string= (with-temp-buffer
                       (insert-file-contents test-file) (buffer-string))
                     "Label\nnewLabel\nLABEL\nnewLabel\n")))))

(ert-deftest che-files-replace-case-only-mismatch-leaves-file-unchanged ()
  "Fallback matching must not turn different casing into a writable match."
  (che-test-with-temp-dir
   (let* ((test-file (expand-file-name "case-mismatch.txt" temp-dir))
          (che-files-allowed-directories (list temp-dir))
          (case-fold-search t))
     (with-temp-file test-file (insert "Label\n"))
     (should-error (che-files-replace test-file "label" "new"))
     (should (string= (with-temp-buffer
                       (insert-file-contents test-file) (buffer-string))
                     "Label\n")))))

(ert-deftest che-files-replace-regexp-preserves-supplied-casing ()
  "Regexp matching is case-sensitive and capture expansion never capitalizes data."
  (che-test-with-temp-dir
   (let* ((test-file (expand-file-name "regexp-case.txt" temp-dir))
          (che-files-allowed-directories (list temp-dir))
          (case-fold-search t)
          (case-replace t))
     (with-temp-file test-file (insert "TAG\ntag\n"))
     (che-files-replace test-file "\\(TAG\\)" "new-\\1" t nil t)
     (should (string= (with-temp-buffer
                       (insert-file-contents test-file) (buffer-string))
                     "new-TAG\ntag\n")))))

(ert-deftest che-files-replace-regexp-supports-capture-groups ()
  "Test regexp replacement expands backreferences."
  (che-test-with-temp-dir
   (let* ((test-file (expand-file-name "regexp.txt" temp-dir))
          (che-files-allowed-directories (list temp-dir)))
     (with-temp-file test-file
       (insert "foobar\n"))
     (che-files-replace test-file "\\(foo\\)\\(bar\\)" "\\2\\1" nil nil t)
     (should (string= (with-temp-buffer
                        (insert-file-contents test-file)
                        (buffer-string))
                      "barfoo\n")))))

(ert-deftest che-files-replace-line-hint-handles-unicode-content ()
  "Test line-hinted replacements work on multibyte text."
  (che-test-with-temp-dir
   (let* ((test-file (expand-file-name "unicode.txt" temp-dir))
          (che-files-allowed-directories (list temp-dir)))
     (with-temp-file test-file
       (insert "标题\n你好 世界\n尾声\n"))
     (che-files-replace test-file "你好" "您好" nil nil nil 2)
     (should (string= (with-temp-buffer
                        (insert-file-contents test-file)
                        (buffer-string))
                      "标题\n您好 世界\n尾声\n")))))

(ert-deftest che-files-replace-invalid-regexp-fails-cleanly ()
  "Test invalid regexp replacement errors without touching the file."
  (che-test-with-temp-dir
   (let* ((test-file (expand-file-name "regexp-invalid.txt" temp-dir))
          (che-files-allowed-directories (list temp-dir)))
     (with-temp-file test-file
       (insert "foobar\n"))
     (should-error
      (che-files-replace test-file "\\(" "x" nil nil t)
      :type 'error)
     (should (string= (with-temp-buffer
                        (insert-file-contents test-file)
                        (buffer-string))
                      "foobar\n")))))

(ert-deftest che-files-replace-rejects-empty-search-text ()
  "Test replace rejects empty literal search text."
  (che-test-with-temp-dir
   (let* ((test-file (expand-file-name "empty-search.txt" temp-dir))
          (che-files-allowed-directories (list temp-dir)))
     (with-temp-file test-file
       (insert "foobar\n"))
     (should-error
      (che-files-replace test-file "" "x")
      :type 'error)
     (should (string= (with-temp-buffer
                        (insert-file-contents test-file)
                        (buffer-string))
                      "foobar\n")))))

(ert-deftest che-files-replace-rejects-nonstring-search-text ()
  "Test replace rejects non-string search values with a stable error."
  (che-test-with-temp-dir
   (let* ((test-file (expand-file-name "nonstring-search.txt" temp-dir))
          (che-files-allowed-directories (list temp-dir)))
     (with-temp-file test-file
       (insert "foobar\n"))
     (should
      (string-match-p
       "Replace failed: search text must be a string"
       (error-message-string
        (should-error (che-files-replace test-file nil "x")))))
     (should (string= (with-temp-buffer
                        (insert-file-contents test-file)
                        (buffer-string))
                      "foobar\n")))))

(ert-deftest che-files-replace-rejects-nonstring-replacement-text ()
  "Test replace rejects non-string replacement values with a stable error."
  (che-test-with-temp-dir
   (let* ((test-file (expand-file-name "nonstring-replace.txt" temp-dir))
          (che-files-allowed-directories (list temp-dir)))
     (with-temp-file test-file
       (insert "foobar\n"))
     (should
      (string-match-p
       "Replace failed: replacement text must be a string"
       (error-message-string
        (should-error (che-files-replace test-file "foo" nil)))))
     (should (string= (with-temp-buffer
                        (insert-file-contents test-file)
                        (buffer-string))
                      "foobar\n")))))

(ert-deftest che-files-replace-rejects-directory-path ()
  "Test replace rejects directory targets with a stable error."
  (che-test-with-temp-dir
   (let ((target-dir (expand-file-name "replace-target" temp-dir))
         (che-files-allowed-directories (list temp-dir)))
     (make-directory target-dir)
     (should
      (string-match-p
       "Edit failed: path is a directory"
       (error-message-string
        (should-error (che-files-replace target-dir "a" "b")))))
     (should (file-directory-p target-dir)))))

(ert-deftest che-files-replace-rejects-missing-file-path ()
  "Test replace rejects missing files with a stable error."
  (che-test-with-temp-dir
   (let ((target-file (expand-file-name "missing.txt" temp-dir))
         (che-files-allowed-directories (list temp-dir)))
     (should
      (string-match-p
       "file does not exist"
       (error-message-string
        (should-error (che-files-replace target-file "a" "b")))))
     (should-not (file-exists-p target-file)))))

(ert-deftest che-files-replace-rejects-empty-matching-regexp ()
  "Test replace rejects regexps that can match empty text."
  (che-test-with-temp-dir
   (let* ((test-file (expand-file-name "empty-regexp.txt" temp-dir))
          (che-files-allowed-directories (list temp-dir)))
     (with-temp-file test-file
       (insert "foobar\n"))
     (should-error
      (che-files-replace test-file ".*" "x" nil nil t)
      :type 'error)
     (should (string= (with-temp-buffer
                        (insert-file-contents test-file)
                        (buffer-string))
                      "foobar\n")))))

(ert-deftest che-files-replace-line-hint-narrows-ambiguous-match ()
  "Test line hints allow replacing one otherwise ambiguous match."
  (che-test-with-temp-dir
   (let* ((test-file (expand-file-name "line-hint.txt" temp-dir))
          (che-files-allowed-directories (list temp-dir)))
     (with-temp-file test-file
       (insert "repeat\nrepeat\n"))
     (che-files-replace test-file "repeat" "done" nil nil nil 2)
     (should (string= (with-temp-buffer
                        (insert-file-contents test-file)
                        (buffer-string))
                      "repeat\ndone\n")))))

(ert-deftest che-files-replace-rejects-nonpositive-line-hint ()
  "Test line_hint must be a positive line number."
  (che-test-with-temp-dir
   (let* ((test-file (expand-file-name "line-hint-invalid.txt" temp-dir))
          (che-files-allowed-directories (list temp-dir)))
     (with-temp-file test-file
       (insert "repeat\n"))
     (should
      (string-match-p
       "Replace failed: line_hint must be a positive integer"
       (error-message-string
        (should-error
         (che-files-replace test-file "repeat" "done" nil nil nil 0)))))
     (should (string= (with-temp-buffer
                        (insert-file-contents test-file)
                        (buffer-string))
                      "repeat\n")))))

(ert-deftest che-files-replace-line-hint-participates-in-count-validation ()
  "Test expected_count validation applies after line-hint filtering."
  (che-test-with-temp-dir
   (let* ((test-file (expand-file-name "line-hint-count.txt" temp-dir))
          (che-files-allowed-directories (list temp-dir)))
     (with-temp-file test-file
       (insert "repeat\nrepeat\n"))
     (should
      (string-match-p
       "Replace failed: no matches for \"repeat\" on line 3"
       (error-message-string
        (should-error (che-files-replace test-file "repeat" "done" nil 1 nil 3)))))
     (should (string= (with-temp-buffer
                        (insert-file-contents test-file)
                        (buffer-string))
                      "repeat\nrepeat\n")))))

(ert-deftest che-files-replace-line-hint-still-rejects-multiple-matches-on-one-line ()
  "Test line hints do not silently choose among multiple same-line matches."
  (che-test-with-temp-dir
   (let* ((test-file (expand-file-name "line-hint-ambiguous.txt" temp-dir))
          (che-files-allowed-directories (list temp-dir)))
     (with-temp-file test-file
       (insert "repeat repeat\nother\n"))
     (should
      (string-match-p
       "Replace failed: 2 matches for \"repeat\" on line 1; refine the search or use expected_count/all"
       (error-message-string
        (should-error
         (che-files-replace test-file "repeat" "done" nil nil nil 1)))))
     (should (string= (with-temp-buffer
                        (insert-file-contents test-file)
                        (buffer-string))
                      "repeat repeat\nother\n")))))

(ert-deftest che-files-replace-line-hint-reports-line-scoped-count-mismatches ()
  "Test expected_count mismatches preserve line-hint scope in the error."
  (che-test-with-temp-dir
   (let* ((test-file (expand-file-name "line-hint-count-mismatch.txt" temp-dir))
          (che-files-allowed-directories (list temp-dir)))
     (with-temp-file test-file
       (insert "repeat repeat\nother\n"))
     (should
      (string-match-p
       "Replace failed: expected 1 matches for \"repeat\" on line 1 but found 2"
       (error-message-string
        (should-error
         (che-files-replace test-file "repeat" "done" nil 1 nil 1)))))
     (should (string= (with-temp-buffer
                        (insert-file-contents test-file)
                        (buffer-string))
                      "repeat repeat\nother\n")))))

(ert-deftest che-files-replace-all-updates-every-match ()
  "Test replace-all updates every matching occurrence."
  (che-test-with-temp-dir
   (let* ((test-file (expand-file-name "replace-all.txt" temp-dir))
          (che-files-allowed-directories (list temp-dir)))
     (with-temp-file test-file
       (insert "repeat\nrepeat\n"))
     (let ((result (che-files-replace test-file "repeat" "done" t)))
       (should (= (plist-get result :replacements-made) 2))
       (should (string-match-p "-repeat" (plist-get result :diff)))
       (should (string-match-p "+done" (plist-get result :diff))))
     (should (string= (with-temp-buffer
                        (insert-file-contents test-file)
                        (buffer-string))
                      "done\ndone\n")))))

(ert-deftest che-files-replace-rejects-no-op-edit ()
  "Test replace refuses edits that would not change file content."
  (che-test-with-temp-dir
   (let* ((test-file (expand-file-name "replace-noop.txt" temp-dir))
          (che-files-allowed-directories (list temp-dir)))
     (with-temp-file test-file
       (insert "repeat\n"))
     (should
      (string-match-p
       "Replace failed: replacement would not change file content"
       (error-message-string
        (should-error (che-files-replace test-file "repeat" "repeat")))))
     (should (string= (with-temp-buffer
                        (insert-file-contents test-file)
                        (buffer-string))
                      "repeat\n")))))

(ert-deftest che-files-replace-regexp-rejects-no-op-edit ()
  "Test regexp replace also refuses no-op edits."
  (che-test-with-temp-dir
   (let* ((test-file (expand-file-name "replace-regexp-noop.txt" temp-dir))
          (che-files-allowed-directories (list temp-dir)))
     (with-temp-file test-file
       (insert "foo1\n"))
     (should
      (string-match-p
       "Replace failed: replacement would not change file content"
       (error-message-string
        (should-error
         (che-files-replace test-file "foo\\([0-9]\\)" "foo\\1" nil nil t)))))
     (should (string= (with-temp-buffer
                        (insert-file-contents test-file)
                        (buffer-string))
                      "foo1\n")))))

(ert-deftest che-files-replace-expected-count-succeeds-for-exact-match-set ()
  "Test expected_count can authorize a multi-match replace."
  (che-test-with-temp-dir
   (let* ((test-file (expand-file-name "replace-count.txt" temp-dir))
          (che-files-allowed-directories (list temp-dir)))
     (with-temp-file test-file
       (insert "repeat\nrepeat\n"))
     (let ((result (che-files-replace test-file "repeat" "done" nil 2)))
       (should (= (plist-get result :replacements-made) 2)))
     (should (string= (with-temp-buffer
                        (insert-file-contents test-file)
                        (buffer-string))
                      "done\ndone\n")))))

(ert-deftest che-files-replace-rejects-nonpositive-expected-count ()
  "Test expected_count must be a positive integer."
  (che-test-with-temp-dir
   (let* ((test-file (expand-file-name "replace-count-invalid.txt" temp-dir))
          (che-files-allowed-directories (list temp-dir)))
     (with-temp-file test-file
       (insert "repeat\nrepeat\n"))
     (should
      (string-match-p
       "Replace failed: expected_count must be a positive integer"
       (error-message-string
        (should-error
         (che-files-replace test-file "repeat" "done" nil 0)))))
     (should (string= (with-temp-buffer
                        (insert-file-contents test-file)
                        (buffer-string))
                      "repeat\nrepeat\n")))))

(ert-deftest che-files-replace-rejects-all-with-expected-count ()
  "Test replace rejects combining all with expected_count."
  (che-test-with-temp-dir
   (let* ((test-file (expand-file-name "replace-selector-conflict.txt" temp-dir))
          (che-files-allowed-directories (list temp-dir)))
     (with-temp-file test-file
       (insert "repeat\nrepeat\n"))
     (should
      (string-match-p
       "Replace failed: all and expected_count cannot be combined"
       (error-message-string
        (should-error
         (che-files-replace test-file "repeat" "done" t 2))))))))

(ert-deftest che-files-replace-expected-count-and-line-hint-select-single-line-scope ()
  "Test expected_count still works after line_hint narrows the match set."
  (che-test-with-temp-dir
   (let* ((test-file (expand-file-name "replace-line-count.txt" temp-dir))
          (che-files-allowed-directories (list temp-dir)))
     (with-temp-file test-file
       (insert "repeat\nrepeat\n"))
     (let ((result (che-files-replace test-file "repeat" "done" nil 1 nil 2)))
       (should (= (plist-get result :replacements-made) 1)))
     (should (string= (with-temp-buffer
                        (insert-file-contents test-file)
                        (buffer-string))
                      "repeat\ndone\n")))))

(ert-deftest che-files-replace-regexp-all-respects-line-hint ()
  "Test regexp replace-all still narrows through line-hint."
  (che-test-with-temp-dir
   (let* ((test-file (expand-file-name "replace-regexp-line.txt" temp-dir))
          (che-files-allowed-directories (list temp-dir)))
     (with-temp-file test-file
       (insert "foo1\nfoo2\nfoo3\n"))
     (let ((result (che-files-replace test-file "foo\\([0-9]\\)" "bar\\1" t nil t 2)))
       (should (= (plist-get result :replacements-made) 1)))
     (should (string= (with-temp-buffer
                        (insert-file-contents test-file)
                        (buffer-string))
                      "foo1\nbar2\nfoo3\n")))))

(ert-deftest che-files-replace-regexp-expected-count-can-authorize-line-filtered-matches ()
  "Test regexp expected_count succeeds after line filtering."
  (che-test-with-temp-dir
   (let* ((test-file (expand-file-name "replace-regexp-count.txt" temp-dir))
          (che-files-allowed-directories (list temp-dir)))
     (with-temp-file test-file
       (insert "foo1\nfoo2\nfoo3\n"))
     (let ((result (che-files-replace test-file "foo\\([0-9]\\)" "bar\\1" nil 1 t 3)))
       (should (= (plist-get result :replacements-made) 1)))
     (should (string= (with-temp-buffer
                        (insert-file-contents test-file)
                        (buffer-string))
                      "foo1\nfoo2\nbar3\n")))))

(ert-deftest che-files-apply-patch-parses-structured-style-patch-text ()
  "Test structured-style patch text updates a file."
  (che-test-with-temp-dir
   (let* ((default-directory temp-dir)
          (test-file (expand-file-name "demo.txt" temp-dir))
          (che-files-allowed-directories (list temp-dir))
          (patch-text (mapconcat
                       #'identity
                       '("*** Begin Patch"
                         "*** Update File: demo.txt"
                         "@@"
                         "-beta"
                         "+gamma"
                         "*** End Patch")
                       "\n")))
     (with-temp-file test-file
       (insert "alpha\nbeta\n"))
     (let ((result (che-files-apply-patch patch-text)))
       (should (eq (plist-get result :status) 'success))
       (should (string-match-p "+gamma" (plist-get result :diff))))
     (should (string= (with-temp-buffer
                        (insert-file-contents test-file)
                        (buffer-string))
                      "alpha\ngamma\n")))))

(ert-deftest che-files-apply-patch-supports-end-of-file-marker ()
  "Test structured patches can include an EOF marker."
  (che-test-with-temp-dir
   (let* ((default-directory temp-dir)
          (test-file (expand-file-name "demo.txt" temp-dir))
          (che-files-allowed-directories (list temp-dir))
          (patch-text (mapconcat
                       #'identity
                       '("*** Begin Patch"
                         "*** Update File: demo.txt"
                         "@@"
                         "-beta"
                         "+gamma"
                         "*** End of File"
                         "*** End Patch")
                       "\n")))
     (with-temp-file test-file
       (insert "alpha\nbeta"))
     (let ((result (che-files-apply-patch patch-text)))
       (should (eq (plist-get result :status) 'success)))
     (should (string= (with-temp-buffer
                        (insert-file-contents test-file)
                        (buffer-string))
                      "alpha\ngamma")))))

(ert-deftest che-files-apply-patch-supports-standard-no-newline-marker ()
  "Test unified patches can use the standard no-newline marker."
  (che-test-with-temp-dir
   (let* ((default-directory temp-dir)
          (test-file (expand-file-name "demo.txt" temp-dir))
          (che-files-allowed-directories (list temp-dir))
          (patch-text (mapconcat
                       #'identity
                       '("*** Begin Patch"
                         "*** Update File: demo.txt"
                         "@@"
                         "-beta"
                         "+gamma"
                         "\\ No newline at end of file"
                         "*** End Patch")
                       "\n")))
     (with-temp-file test-file
       (insert "alpha\nbeta"))
     (che-files-apply-patch patch-text)
     (should (string= (with-temp-buffer
                        (insert-file-contents test-file)
                        (buffer-string))
                      "alpha\ngamma")))))

(ert-deftest che-files-apply-patch-end-of-file-marker-removes-trailing-newline ()
  "Test EOF markers can remove a trailing newline from an updated file."
  (che-test-with-temp-dir
   (let* ((default-directory temp-dir)
          (test-file (expand-file-name "demo.txt" temp-dir))
          (che-files-allowed-directories (list temp-dir))
          (patch-text (mapconcat
                       #'identity
                       '("*** Begin Patch"
                         "*** Update File: demo.txt"
                         "@@"
                         "-beta"
                         "+gamma"
                         "*** End of File"
                         "*** End Patch")
                       "\n")))
     (with-temp-file test-file
       (insert "alpha\nbeta\n"))
     (che-files-apply-patch patch-text)
     (should (string= (with-temp-buffer
                        (insert-file-contents test-file)
                        (buffer-string))
                      "alpha\ngamma")))))

(ert-deftest che-files-apply-patch-can-delete-file-content-to-empty-file ()
  "Test update patches can rewrite a file to truly empty bytes."
  (che-test-with-temp-dir
   (let* ((default-directory temp-dir)
          (test-file (expand-file-name "demo.txt" temp-dir))
          (che-files-allowed-directories (list temp-dir))
          (patch-text (mapconcat
                       #'identity
                       '("*** Begin Patch"
                         "*** Update File: demo.txt"
                         "@@ -1 +0,0 @@"
                         "-hello"
                         "*** End Patch")
                       "\n")))
     (with-temp-file test-file
       (insert "hello\n"))
     (che-files-apply-patch patch-text)
     (should (= (nth 7 (file-attributes test-file)) 0))
     (should (string= (with-temp-buffer
                        (insert-file-contents test-file)
                        (buffer-string))
                      "")))))

(ert-deftest che-files-apply-patch-add-file-supports-end-of-file-marker ()
  "Test add-file patches can omit the trailing newline."
  (che-test-with-temp-dir
   (let* ((default-directory temp-dir)
          (test-file (expand-file-name "demo.txt" temp-dir))
          (che-files-allowed-directories (list temp-dir))
          (patch-text (mapconcat
                       #'identity
                       '("*** Begin Patch"
                         "*** Add File: demo.txt"
                         "+hello"
                         "*** End of File"
                         "*** End Patch")
                       "\n")))
     (che-files-apply-patch patch-text)
     (should (string= (with-temp-buffer
                        (insert-file-contents test-file)
                        (buffer-string))
                      "hello")))))

(ert-deftest che-files-apply-patch-add-file-supports-standard-no-newline-marker ()
  "Test add-file patches accept the standard no-newline marker."
  (che-test-with-temp-dir
   (let* ((default-directory temp-dir)
          (test-file (expand-file-name "demo.txt" temp-dir))
          (che-files-allowed-directories (list temp-dir))
          (patch-text (mapconcat
                       #'identity
                       '("*** Begin Patch"
                         "*** Add File: demo.txt"
                         "+hello"
                         "\\ No newline at end of file"
                         "*** End Patch")
                       "\n")))
     (che-files-apply-patch patch-text)
     (should (string= (with-temp-buffer
                        (insert-file-contents test-file)
                        (buffer-string))
                      "hello")))))

(ert-deftest che-files-apply-patch-add-file-adds-trailing-newline-by-default ()
  "Test add-file patches keep the default trailing newline."
  (che-test-with-temp-dir
   (let* ((default-directory temp-dir)
          (test-file (expand-file-name "demo.txt" temp-dir))
          (che-files-allowed-directories (list temp-dir))
          (patch-text (mapconcat
                       #'identity
                       '("*** Begin Patch"
                         "*** Add File: demo.txt"
                         "+hello"
                         "*** End Patch")
                       "\n")))
     (che-files-apply-patch patch-text)
     (should (string= (with-temp-buffer
                        (insert-file-contents test-file)
                        (buffer-string))
                      "hello\n")))))

(ert-deftest che-files-apply-patch-canonicalizes-dot-segment-target-paths ()
  "Test apply-patch accepts dot-segment paths and lands on the canonical file."
  (che-test-with-temp-dir
   (let* ((default-directory temp-dir)
          (test-file (expand-file-name "demo.txt" temp-dir))
          (che-files-allowed-directories (list temp-dir))
          (patch-text (mapconcat
                       #'identity
                       '("*** Begin Patch"
                         "*** Add File: ./nested/../demo.txt"
                         "+hello"
                         "*** End Patch")
                       "\n")))
     (che-files-apply-patch patch-text)
     (should (file-exists-p test-file))
     (should (string= (with-temp-buffer
                        (insert-file-contents test-file)
                        (buffer-string))
                      "hello\n")))))

(ert-deftest che-files-apply-patch-add-file-can-create-empty-file ()
  "Test add-file patches can create an empty file without stray bytes."
  (che-test-with-temp-dir
   (let* ((default-directory temp-dir)
          (test-file (expand-file-name "empty.txt" temp-dir))
          (che-files-allowed-directories (list temp-dir))
          (patch-text (mapconcat
                       #'identity
                       '("*** Begin Patch"
                         "*** Add File: empty.txt"
                         "*** End Patch")
                       "\n")))
     (che-files-apply-patch patch-text)
     (should (file-exists-p test-file))
     (should (= (nth 7 (file-attributes test-file)) 0))
     (should (string= (with-temp-buffer
                        (insert-file-contents test-file)
                        (buffer-string))
                      "")))))

(ert-deftest che-files-apply-patch-rejects-invalid-add-file-line ()
  "Test add-file patches reject payload lines without a plus prefix."
  (che-test-with-temp-dir
   (let* ((default-directory temp-dir)
          (test-file (expand-file-name "demo.txt" temp-dir))
          (che-files-allowed-directories (list temp-dir))
          (patch-text (mapconcat
                       #'identity
                       '("*** Begin Patch"
                         "*** Add File: demo.txt"
                         "hello"
                         "*** End Patch")
                       "\n")))
     (should-error (che-files-apply-patch patch-text))
     (should-not (file-exists-p test-file)))))

(ert-deftest che-files-apply-patch-add-file-creates-parent-directories ()
  "Test add-file patches can create nested parent directories."
  (che-test-with-temp-dir
   (let* ((default-directory temp-dir)
          (test-file (expand-file-name "nested/path/demo.txt" temp-dir))
          (che-files-allowed-directories (list temp-dir))
          (patch-text (mapconcat
                       #'identity
                       '("*** Begin Patch"
                         "*** Add File: nested/path/demo.txt"
                         "+hello"
                         "*** End Patch")
                       "\n")))
     (che-files-apply-patch patch-text)
     (should (file-exists-p test-file))
     (should (string= (with-temp-buffer
                        (insert-file-contents test-file)
                        (buffer-string))
                      "hello\n")))))

(ert-deftest che-files-apply-patch-moves-updated-file ()
  "Test move-to patches rename files and keep updated content."
  (che-test-with-temp-dir
   (let* ((default-directory temp-dir)
          (source-file (expand-file-name "demo.txt" temp-dir))
          (target-file (expand-file-name "moved.txt" temp-dir))
          (che-files-allowed-directories (list temp-dir))
          (patch-text (mapconcat
                       #'identity
                       '("*** Begin Patch"
                         "*** Update File: demo.txt"
                         "*** Move to: moved.txt"
                         "@@ -1 +1 @@"
                         "-hello"
                         "+hello world"
                         "*** End Patch")
                       "\n")))
     (with-temp-file source-file
       (insert "hello\n"))
     (che-files-apply-patch patch-text)
     (should-not (file-exists-p source-file))
     (should (string= (with-temp-buffer
                        (insert-file-contents target-file)
                        (buffer-string))
                      "hello world\n")))))

(ert-deftest che-files-apply-patch-move-target-exists-is-atomic ()
  "Test move-to failure keeps both source and target unchanged."
  (che-test-with-temp-dir
   (let* ((default-directory temp-dir)
          (source-file (expand-file-name "demo.txt" temp-dir))
          (target-file (expand-file-name "moved.txt" temp-dir))
          (che-files-allowed-directories (list temp-dir))
          (patch-text (mapconcat
                       #'identity
                       '("*** Begin Patch"
                         "*** Update File: demo.txt"
                         "*** Move to: moved.txt"
                         "@@ -1 +1 @@"
                         "-hello"
                         "+hello world"
                         "*** End Patch")
                       "\n")))
     (with-temp-file source-file
       (insert "hello\n"))
     (with-temp-file target-file
       (insert "already here\n"))
     (should-error (che-files-apply-patch patch-text))
     (should (string= (with-temp-buffer
                        (insert-file-contents source-file)
                        (buffer-string))
                      "hello\n"))
     (should (string= (with-temp-buffer
                        (insert-file-contents target-file)
                        (buffer-string))
                      "already here\n")))))

(ert-deftest che-files-apply-patch-add-existing-file-is-atomic ()
  "Test add-file refuses existing targets without touching them."
  (che-test-with-temp-dir
   (let* ((default-directory temp-dir)
          (target-file (expand-file-name "demo.txt" temp-dir))
          (che-files-allowed-directories (list temp-dir))
          (patch-text (mapconcat
                       #'identity
                       '("*** Begin Patch"
                         "*** Add File: demo.txt"
                         "+replacement"
                         "*** End Patch")
                       "\n")))
     (with-temp-file target-file
       (insert "original\n"))
     (should
      (string-match-p
       "apply_patch verification failed: file already exists"
       (error-message-string
        (should-error (che-files-apply-patch patch-text)))))
     (should (string= (with-temp-buffer
                        (insert-file-contents target-file)
                        (buffer-string))
                      "original\n")))))

(ert-deftest che-files-apply-patch-delete-missing-file-fails-cleanly ()
  "Test delete-file refuses missing targets with a stable error."
  (che-test-with-temp-dir
   (let* ((default-directory temp-dir)
          (che-files-allowed-directories (list temp-dir))
          (patch-text (mapconcat
                       #'identity
                       '("*** Begin Patch"
                         "*** Delete File: missing.txt"
                         "*** End Patch")
                       "\n")))
     (should
      (string-match-p
       "apply_patch verification failed: file does not exist"
       (error-message-string
        (should-error (che-files-apply-patch patch-text))))))))

(ert-deftest che-files-apply-patch-move-missing-source-fails-cleanly ()
  "Test move-only updates refuse missing source files with a stable error."
  (che-test-with-temp-dir
   (let* ((default-directory temp-dir)
          (target-file (expand-file-name "moved.txt" temp-dir))
          (che-files-allowed-directories (list temp-dir))
          (patch-text (mapconcat
                       #'identity
                       '("*** Begin Patch"
                         "*** Update File: demo.txt"
                         "*** Move to: moved.txt"
                         "*** End Patch")
                       "\n")))
     (should
      (string-match-p
       "apply_patch verification failed: file does not exist"
       (error-message-string
        (should-error (che-files-apply-patch patch-text)))))
     (should-not (file-exists-p target-file)))))

(ert-deftest che-files-apply-patch-supports-move-only-update ()
  "Test update patches can rename a file without content hunks."
  (che-test-with-temp-dir
   (let* ((default-directory temp-dir)
          (source-file (expand-file-name "demo.txt" temp-dir))
          (target-file (expand-file-name "moved.txt" temp-dir))
          (che-files-allowed-directories (list temp-dir))
          (patch-text (mapconcat
                       #'identity
                       '("*** Begin Patch"
                         "*** Update File: demo.txt"
                         "*** Move to: moved.txt"
                         "*** End Patch")
                       "\n")))
     (with-temp-file source-file
       (insert "hello\n"))
     (che-files-apply-patch patch-text)
     (should-not (file-exists-p source-file))
     (should (string= (with-temp-buffer
                        (insert-file-contents target-file)
                        (buffer-string))
                      "hello\n")))))

(ert-deftest che-files-apply-patch-move-creates-parent-directories ()
  "Test move-only updates can create nested target directories."
  (che-test-with-temp-dir
   (let* ((default-directory temp-dir)
          (source-file (expand-file-name "demo.txt" temp-dir))
          (target-file (expand-file-name "nested/path/moved.txt" temp-dir))
          (che-files-allowed-directories (list temp-dir))
          (patch-text (mapconcat
                       #'identity
                       '("*** Begin Patch"
                         "*** Update File: demo.txt"
                         "*** Move to: nested/path/moved.txt"
                         "*** End Patch")
                       "\n")))
     (with-temp-file source-file
       (insert "hello\n"))
     (che-files-apply-patch patch-text)
     (should-not (file-exists-p source-file))
     (should (file-exists-p target-file))
     (should (string= (with-temp-buffer
                        (insert-file-contents target-file)
                        (buffer-string))
                      "hello\n")))))

(ert-deftest che-files-apply-patch-uses-hunk-header-to-resolve-duplicate-context ()
  "Test hunk headers disambiguate repeated source blocks."
  (che-test-with-temp-dir
   (let* ((default-directory temp-dir)
          (test-file (expand-file-name "demo.txt" temp-dir))
          (che-files-allowed-directories (list temp-dir))
          (patch-text (mapconcat
                       #'identity
                       '("*** Begin Patch"
                         "*** Update File: demo.txt"
                         "@@ -4,3 +4,3 @@"
                         "-alpha"
                         "+ALPHA"
                         " keep"
                         " omega"
                         "*** End Patch")
                       "\n")))
     (with-temp-file test-file
       (insert "alpha\nkeep\nomega\nalpha\nkeep\nomega\n"))
     (che-files-apply-patch patch-text)
     (should (string= (with-temp-buffer
                        (insert-file-contents test-file)
                        (buffer-string))
                      "alpha\nkeep\nomega\nALPHA\nkeep\nomega\n")))))

(ert-deftest che-files-apply-patch-handles-multiple-hunks-in-one-file ()
  "Test multiple hunks update one file in sequence."
  (che-test-with-temp-dir
   (let* ((default-directory temp-dir)
          (test-file (expand-file-name "demo.txt" temp-dir))
          (che-files-allowed-directories (list temp-dir))
          (patch-text (mapconcat
                       #'identity
                       '("*** Begin Patch"
                         "*** Update File: demo.txt"
                         "@@ -2,2 +2,2 @@"
                         "-beta"
                         "+BETA"
                         " gamma"
                         "@@ -5,2 +5,2 @@"
                         "-epsilon"
                         "+EPSILON"
                         " zeta"
                         "*** End Patch")
                       "\n")))
     (with-temp-file test-file
       (insert "alpha\nbeta\ngamma\ndelta\nepsilon\nzeta\n"))
     (che-files-apply-patch patch-text)
     (should (string= (with-temp-buffer
                        (insert-file-contents test-file)
                        (buffer-string))
                      "alpha\nBETA\ngamma\ndelta\nEPSILON\nzeta\n")))))

(ert-deftest che-files-apply-patch-accepts-unified-diff-file-labels ()
  "Test update patches can include standard unified-diff file labels."
  (che-test-with-temp-dir
   (let* ((default-directory temp-dir)
          (test-file (expand-file-name "demo.txt" temp-dir))
          (che-files-allowed-directories (list temp-dir))
          (patch-text (mapconcat
                       #'identity
                       '("*** Begin Patch"
                         "*** Update File: demo.txt"
                         "--- a/demo.txt"
                         "+++ b/demo.txt"
                         "@@ -1 +1 @@"
                         "-hello"
                         "+hello world"
                         "*** End Patch")
                       "\n")))
     (with-temp-file test-file
       (insert "hello\n"))
     (che-files-apply-patch patch-text)
     (should (string= (with-temp-buffer
                        (insert-file-contents test-file)
                        (buffer-string))
                      "hello world\n")))))

(ert-deftest che-files-apply-patch-accepts-git-diff-metadata-before-hunks ()
  "Test update patches can include git-style diff metadata before hunks."
  (che-test-with-temp-dir
   (let* ((default-directory temp-dir)
          (test-file (expand-file-name "demo.txt" temp-dir))
          (che-files-allowed-directories (list temp-dir))
          (patch-text (mapconcat
                       #'identity
                       '("*** Begin Patch"
                         "*** Update File: demo.txt"
                         "diff --git a/demo.txt b/demo.txt"
                         "index 1111111..2222222 100644"
                         "--- a/demo.txt"
                         "+++ b/demo.txt"
                         "@@ -2 +2 @@"
                         "-beta"
                         "+BETA"
                         "*** End Patch")
                       "\n")))
     (with-temp-file test-file
       (insert "alpha\nbeta\n"))
     (che-files-apply-patch patch-text)
     (should (string= (with-temp-buffer
                        (insert-file-contents test-file)
                        (buffer-string))
                      "alpha\nBETA\n")))))

(ert-deftest che-files-apply-patch-rejects-invalid-hunk-lines ()
  "Test update patches reject malformed hunk payload lines."
  (che-test-with-temp-dir
   (let* ((default-directory temp-dir)
          (test-file (expand-file-name "demo.txt" temp-dir))
          (che-files-allowed-directories (list temp-dir))
          (patch-text (mapconcat
                       #'identity
                       '("*** Begin Patch"
                         "*** Update File: demo.txt"
                         "@@ -1 +1 @@"
                         "hello world"
                         "*** End Patch")
                       "\n")))
     (with-temp-file test-file
       (insert "hello\n"))
     (should-error
      (che-files-apply-patch patch-text)
      :type 'error)
     (should (string= (with-temp-buffer
                        (insert-file-contents test-file)
                        (buffer-string))
                      "hello\n")))))

(ert-deftest che-files-apply-patch-rejects-ndiff-style-helper-lines ()
  "Test update patches reject non-unified helper lines."
  (che-test-with-temp-dir
   (let* ((default-directory temp-dir)
          (test-file (expand-file-name "demo.txt" temp-dir))
          (che-files-allowed-directories (list temp-dir))
          (patch-text (mapconcat
                       #'identity
                       '("*** Begin Patch"
                         "*** Update File: demo.txt"
                         "@@ -1 +1 @@"
                         "-hello"
                         "?     ^"
                         "+hullo"
                         "*** End Patch")
                       "\n")))
     (with-temp-file test-file
       (insert "hello\n"))
     (should-error
      (che-files-apply-patch patch-text)
      :type 'error)
     (should (string= (with-temp-buffer
                        (insert-file-contents test-file)
                        (buffer-string))
                      "hello\n")))))

(ert-deftest che-files-apply-patch-rejects-invalid-hunk-header ()
  "Test update patches reject malformed hunk headers."
  (che-test-with-temp-dir
   (let* ((default-directory temp-dir)
          (test-file (expand-file-name "demo.txt" temp-dir))
          (che-files-allowed-directories (list temp-dir))
          (patch-text (mapconcat
                       #'identity
                       '("*** Begin Patch"
                         "*** Update File: demo.txt"
                         "@@ not-a-real-header @@"
                         "-hello"
                         "+hullo"
                         "*** End Patch")
                       "\n")))
     (with-temp-file test-file
       (insert "hello\n"))
     (should-error (che-files-apply-patch patch-text))
     (should (string= (with-temp-buffer
                        (insert-file-contents test-file)
                        (buffer-string))
                      "hello\n")))))

(ert-deftest che-files-apply-patch-rejects-missing-end-envelope ()
  "Test apply_patch requires the closing patch envelope."
  (che-test-with-temp-dir
   (let* ((default-directory temp-dir)
          (test-file (expand-file-name "demo.txt" temp-dir))
          (che-files-allowed-directories (list temp-dir))
          (patch-text (mapconcat
                       #'identity
                       '("*** Begin Patch"
                         "*** Update File: demo.txt"
                         "@@"
                         "-hello"
                         "+hullo")
                       "\n")))
     (with-temp-file test-file
       (insert "hello\n"))
     (should
      (string-match-p
       "apply_patch verification failed: missing \\*\\*\\* End Patch"
       (error-message-string
        (should-error (che-files-apply-patch patch-text)))))
     (should (string= (with-temp-buffer
                        (insert-file-contents test-file)
                        (buffer-string))
                      "hello\n")))))

(ert-deftest che-files-apply-patch-rejects-empty-patch-text ()
  "Test apply_patch rejects an empty patch body with the begin-envelope error."
  (che-test-with-temp-dir
   (let ((che-files-allowed-directories (list temp-dir))
         (default-directory temp-dir))
     (should
      (string-match-p
       "apply_patch verification failed: missing \\*\\*\\* Begin Patch"
       (error-message-string
        (should-error (che-files-apply-patch ""))))))))

(ert-deftest che-files-apply-patch-rejects-whitespace-only-patch-text ()
  "Test apply_patch rejects whitespace-only patch text with the begin-envelope error."
  (che-test-with-temp-dir
   (let ((che-files-allowed-directories (list temp-dir))
         (default-directory temp-dir))
     (should
      (string-match-p
       "apply_patch verification failed: missing \\*\\*\\* Begin Patch"
       (error-message-string
        (should-error (che-files-apply-patch "   \n\t"))))))))

(ert-deftest che-files-apply-patch-rejects-move-line-outside-update-block ()
  "Test move directives outside update blocks fail cleanly."
  (che-test-with-temp-dir
   (let* ((default-directory temp-dir)
          (che-files-allowed-directories (list temp-dir))
          (patch-text (mapconcat
                       #'identity
                       '("*** Begin Patch"
                         "*** Move to: moved.txt"
                         "*** End Patch")
                       "\n")))
     (should
      (string-match-p
       "apply_patch verification failed: unexpected line"
       (error-message-string
        (should-error (che-files-apply-patch patch-text))))))))

(ert-deftest che-files-apply-patch-rejects-update-without-hunks ()
  "Test update patches require at least one hunk or a move."
  (che-test-with-temp-dir
   (let* ((default-directory temp-dir)
          (test-file (expand-file-name "demo.txt" temp-dir))
          (che-files-allowed-directories (list temp-dir))
          (patch-text (mapconcat
                       #'identity
                       '("*** Begin Patch"
                         "*** Update File: demo.txt"
                         "--- a/demo.txt"
                         "+++ b/demo.txt"
                         "*** End Patch")
                       "\n")))
     (with-temp-file test-file
       (insert "hello\n"))
     (should-error (che-files-apply-patch patch-text))
     (should (string= (with-temp-buffer
                        (insert-file-contents test-file)
                        (buffer-string))
                      "hello\n")))))

(ert-deftest che-files-apply-patch-prefixes-hunk-application-failures ()
  "Test hunk application failures use the apply_patch verification prefix."
  (che-test-with-temp-dir
   (let* ((default-directory temp-dir)
          (test-file (expand-file-name "demo.txt" temp-dir))
          (che-files-allowed-directories (list temp-dir))
          (patch-text (mapconcat
                       #'identity
                       '("*** Begin Patch"
                         "*** Update File: demo.txt"
                         "@@ -1 +1 @@"
                         "-missing"
                         "+hullo"
                         "*** End Patch")
                       "\n")))
     (with-temp-file test-file
       (insert "hello\n"))
     (should
      (string-match-p
       "apply_patch verification failed: Patch hunk could not be applied"
       (error-message-string
        (should-error (che-files-apply-patch patch-text)))))
     (should (string= (with-temp-buffer
                        (insert-file-contents test-file)
                        (buffer-string))
                      "hello\n")))))

(ert-deftest che-files-apply-patch-prefixes-ambiguous-hunk-failures ()
  "Test ambiguous hunk failures use the verification prefix."
  (che-test-with-temp-dir
   (let* ((default-directory temp-dir)
          (test-file (expand-file-name "demo.txt" temp-dir))
          (che-files-allowed-directories (list temp-dir))
          (patch-text (mapconcat
                       #'identity
                       '("*** Begin Patch"
                         "*** Update File: demo.txt"
                         "@@"
                         "-alpha"
                         "+ALPHA"
                         " keep"
                         "*** End Patch")
                       "\n")))
     (with-temp-file test-file
       (insert "alpha\nkeep\nalpha\nkeep\n"))
     (should
      (string-match-p
       "apply_patch verification failed: Patch hunk is ambiguous"
       (error-message-string
        (should-error (che-files-apply-patch patch-text)))))
     (should (string= (with-temp-buffer
                        (insert-file-contents test-file)
                        (buffer-string))
                      "alpha\nkeep\nalpha\nkeep\n")))))

(ert-deftest che-files-apply-patch-pure-insert-invalid-location-uses-apply-family ()
  "Test invalid pure-insert locations use the standard apply failure family."
  (che-test-with-temp-dir
   (let* ((default-directory temp-dir)
          (test-file (expand-file-name "demo.txt" temp-dir))
          (che-files-allowed-directories (list temp-dir))
          (patch-text (mapconcat
                       #'identity
                       '("*** Begin Patch"
                         "*** Update File: demo.txt"
                         "@@ -10,0 +10 @@"
                         "+inserted"
                         "*** End Patch")
                       "\n")))
     (with-temp-file test-file
       (insert "alpha\n"))
     (should
      (string-match-p
       "apply_patch verification failed: Patch hunk could not be applied"
       (error-message-string
        (should-error (che-files-apply-patch patch-text)))))
     (should (string= (with-temp-buffer
                        (insert-file-contents test-file)
                        (buffer-string))
                      "alpha\n")))))

(ert-deftest che-files-apply-patch-supports-pure-insert-hunk-at-file-start ()
  "Test unified hunks can insert lines into an empty prefix."
  (che-test-with-temp-dir
   (let* ((default-directory temp-dir)
          (test-file (expand-file-name "demo.txt" temp-dir))
          (che-files-allowed-directories (list temp-dir))
          (patch-text (mapconcat
                       #'identity
                       '("*** Begin Patch"
                         "*** Update File: demo.txt"
                         "@@ -0,0 +1 @@"
                         "+alpha"
                         "*** End Patch")
                       "\n")))
     (with-temp-file test-file
       (insert "beta\n"))
     (che-files-apply-patch patch-text)
     (should (string= (with-temp-buffer
                        (insert-file-contents test-file)
                        (buffer-string))
                      "alpha\nbeta\n")))))

(ert-deftest che-files-apply-patch-supports-pure-insert-hunk-in-middle ()
  "Test unified hunks can insert lines in the middle of a file."
  (che-test-with-temp-dir
   (let* ((default-directory temp-dir)
          (test-file (expand-file-name "demo.txt" temp-dir))
          (che-files-allowed-directories (list temp-dir))
          (patch-text (mapconcat
                       #'identity
                       '("*** Begin Patch"
                         "*** Update File: demo.txt"
                         "@@ -2,0 +3 @@"
                         "+inserted"
                         "*** End Patch")
                       "\n")))
     (with-temp-file test-file
       (insert "alpha\nbeta\ngamma\n"))
     (che-files-apply-patch patch-text)
     (should (string= (with-temp-buffer
                        (insert-file-contents test-file)
                        (buffer-string))
                      "alpha\nbeta\ninserted\ngamma\n")))))

(ert-deftest che-files-apply-patch-supports-pure-insert-hunk-at-file-end ()
  "Test unified hunks can append lines at the end of a file."
  (che-test-with-temp-dir
   (let* ((default-directory temp-dir)
          (test-file (expand-file-name "demo.txt" temp-dir))
          (che-files-allowed-directories (list temp-dir))
          (patch-text (mapconcat
                       #'identity
                       '("*** Begin Patch"
                         "*** Update File: demo.txt"
                         "@@ -3,0 +4 @@"
                         "+delta"
                         "*** End Patch")
                       "\n")))
     (with-temp-file test-file
       (insert "alpha\nbeta\ngamma\n"))
     (che-files-apply-patch patch-text)
     (should (string= (with-temp-buffer
                        (insert-file-contents test-file)
                        (buffer-string))
                      "alpha\nbeta\ngamma\ndelta\n")))))

(ert-deftest che-files-apply-patch-supports-pure-delete-hunk ()
  "Test unified hunks can delete lines without replacement text."
  (che-test-with-temp-dir
   (let* ((default-directory temp-dir)
          (test-file (expand-file-name "demo.txt" temp-dir))
          (che-files-allowed-directories (list temp-dir))
          (patch-text (mapconcat
                       #'identity
                       '("*** Begin Patch"
                         "*** Update File: demo.txt"
                         "@@ -2,1 +2,0 @@"
                         "-beta"
                         "*** End Patch")
                       "\n")))
     (with-temp-file test-file
       (insert "alpha\nbeta\ngamma\n"))
     (che-files-apply-patch patch-text)
     (should (string= (with-temp-buffer
                        (insert-file-contents test-file)
                        (buffer-string))
                      "alpha\ngamma\n")))))

(ert-deftest che-files-apply-patch-adjusts-later-hunks-after-pure-insert ()
  "Test later hunks still land correctly after a pure insert hunk."
  (che-test-with-temp-dir
   (let* ((default-directory temp-dir)
          (test-file (expand-file-name "demo.txt" temp-dir))
          (che-files-allowed-directories (list temp-dir))
          (patch-text (mapconcat
                       #'identity
                       '("*** Begin Patch"
                         "*** Update File: demo.txt"
                         "@@ -2,0 +3 @@"
                         "+inserted"
                         "@@ -3,1 +4,1 @@"
                         "-gamma"
                         "+GAMMA"
                         "*** End Patch")
                       "\n")))
     (with-temp-file test-file
       (insert "alpha\nbeta\ngamma\n"))
     (che-files-apply-patch patch-text)
     (should (string= (with-temp-buffer
                        (insert-file-contents test-file)
                        (buffer-string))
                      "alpha\nbeta\ninserted\nGAMMA\n")))))

(ert-deftest che-files-apply-patch-adjusts-later-hunks-after-pure-delete ()
  "Test later hunks still land correctly after a pure delete hunk."
  (che-test-with-temp-dir
   (let* ((default-directory temp-dir)
          (test-file (expand-file-name "demo.txt" temp-dir))
          (che-files-allowed-directories (list temp-dir))
          (patch-text (mapconcat
                       #'identity
                       '("*** Begin Patch"
                         "*** Update File: demo.txt"
                         "@@ -2,1 +2,0 @@"
                         "-beta"
                         "@@ -3,1 +2,1 @@"
                         "-gamma"
                         "+GAMMA"
                         "*** End Patch")
                       "\n")))
     (with-temp-file test-file
       (insert "alpha\nbeta\ngamma\n"))
     (che-files-apply-patch patch-text)
     (should (string= (with-temp-buffer
                        (insert-file-contents test-file)
                        (buffer-string))
                      "alpha\nGAMMA\n")))))

(ert-deftest che-files-apply-patch-tolerates-inaccurate-header-counts ()
  "Test patch application uses actual hunk payload counts when headers drift."
  (che-test-with-temp-dir
   (let* ((default-directory temp-dir)
          (test-file (expand-file-name "demo.txt" temp-dir))
          (che-files-allowed-directories (list temp-dir))
          (patch-text (mapconcat
                       #'identity
                       '("*** Begin Patch"
                         "*** Update File: demo.txt"
                         "@@ -2,99 +2,99 @@"
                         "-beta"
                         "+BETA"
                         "@@ -3,50 +3,50 @@"
                         "-gamma"
                         "+GAMMA"
                         "*** End Patch")
                       "\n")))
     (with-temp-file test-file
       (insert "alpha\nbeta\ngamma\n"))
     (che-files-apply-patch patch-text)
     (should (string= (with-temp-buffer
                        (insert-file-contents test-file)
                        (buffer-string))
                      "alpha\nBETA\nGAMMA\n")))))

(ert-deftest che-files-apply-patch-uses-actual-hunk-delta-when-headers-drift ()
  "Test later hunks still land when earlier header counts are wrong."
  (che-test-with-temp-dir
   (let* ((default-directory temp-dir)
          (test-file (expand-file-name "demo.txt" temp-dir))
          (che-files-allowed-directories (list temp-dir))
          (patch-text (mapconcat
                       #'identity
                       '("*** Begin Patch"
                         "*** Update File: demo.txt"
                         "@@ -1,9 +1,99 @@"
                         " pre"
                         "+intro"
                         "@@ -6,3 +7,3 @@"
                         "-alpha"
                         "+ALPHA"
                         " keep"
                         " omega"
                         "*** End Patch")
                       "\n")))
     (with-temp-file test-file
       (insert "pre\nalpha\nkeep\nomega\nmiddle\nalpha\nkeep\nomega\n"))
     (che-files-apply-patch patch-text)
     (should (string= (with-temp-buffer
                        (insert-file-contents test-file)
                        (buffer-string))
                      "pre\nintro\nalpha\nkeep\nomega\nmiddle\nALPHA\nkeep\nomega\n")))))

(ert-deftest che-files-apply-patch-falls-back-to-unique-match-when-header-start-drifts ()
  "Test a wrong preferred hunk start can still use one unique source match."
  (che-test-with-temp-dir
   (let* ((default-directory temp-dir)
          (test-file (expand-file-name "demo.txt" temp-dir))
          (che-files-allowed-directories (list temp-dir))
          (patch-text (mapconcat
                       #'identity
                       '("*** Begin Patch"
                         "*** Update File: demo.txt"
                         "@@ -20,2 +20,2 @@"
                         "-alpha"
                         "+ALPHA"
                         " keep"
                         "*** End Patch")
                       "\n")))
     (with-temp-file test-file
       (insert "prefix\nalpha\nkeep\nsuffix\n"))
     (che-files-apply-patch patch-text)
     (should (string= (with-temp-buffer
                        (insert-file-contents test-file)
                        (buffer-string))
                      "prefix\nALPHA\nkeep\nsuffix\n")))))

(ert-deftest che-files-apply-patch-is-atomic-across-multiple-updates ()
  "Test apply patch does not leave partial edits behind on failure."
  (che-test-with-temp-dir
   (let* ((default-directory temp-dir)
          (file-a (expand-file-name "a.txt" temp-dir))
          (file-b (expand-file-name "b.txt" temp-dir))
          (che-files-allowed-directories (list temp-dir))
          (patch-text (mapconcat
                       #'identity
                       '("*** Begin Patch"
                         "*** Update File: a.txt"
                         "@@"
                         "-alpha"
                         "+ALPHA"
                         "*** Update File: b.txt"
                         "@@"
                         "-missing"
                         "+X"
                         "*** End Patch")
                       "\n")))
     (with-temp-file file-a
       (insert "alpha\n"))
     (with-temp-file file-b
       (insert "beta\n"))
     (should-error (che-files-apply-patch patch-text))
     (should (string= (with-temp-buffer
                        (insert-file-contents file-a)
                        (buffer-string))
                      "alpha\n"))
     (should (string= (with-temp-buffer
                        (insert-file-contents file-b)
                        (buffer-string))
                      "beta\n")))))

(ert-deftest che-files-apply-patch-is-atomic-when-add-followed-by-failure ()
  "Test apply patch does not leave newly added files behind on failure."
  (che-test-with-temp-dir
   (let* ((default-directory temp-dir)
          (existing-file (expand-file-name "demo.txt" temp-dir))
          (new-file (expand-file-name "new.txt" temp-dir))
          (che-files-allowed-directories (list temp-dir))
          (patch-text (mapconcat
                       #'identity
                       '("*** Begin Patch"
                         "*** Add File: new.txt"
                         "+hello"
                         "*** Update File: demo.txt"
                         "@@"
                         "-missing"
                         "+X"
                         "*** End Patch")
                       "\n")))
     (with-temp-file existing-file
       (insert "demo\n"))
     (should-error (che-files-apply-patch patch-text))
     (should-not (file-exists-p new-file))
     (should (string= (with-temp-buffer
                        (insert-file-contents existing-file)
                        (buffer-string))
                      "demo\n")))))

(ert-deftest che-files-apply-patch-failure-does-not-create-nested-add-paths ()
  "Test failed patches do not leave nested add directories behind."
  (che-test-with-temp-dir
   (let* ((default-directory temp-dir)
          (existing-file (expand-file-name "demo.txt" temp-dir))
          (new-file (expand-file-name "nested/path/new.txt" temp-dir))
          (new-dir (file-name-directory new-file))
          (che-files-allowed-directories (list temp-dir))
          (patch-text (mapconcat
                       #'identity
                       '("*** Begin Patch"
                         "*** Add File: nested/path/new.txt"
                         "+hello"
                         "*** Update File: demo.txt"
                         "@@"
                         "-missing"
                         "+X"
                         "*** End Patch")
                       "\n")))
     (with-temp-file existing-file
       (insert "demo\n"))
     (should-error (che-files-apply-patch patch-text))
     (should-not (file-exists-p new-file))
     (should-not (file-directory-p new-dir))
     (should (string= (with-temp-buffer
                        (insert-file-contents existing-file)
                        (buffer-string))
                      "demo\n")))))

(ert-deftest che-files-apply-patch-allows-delete-then-add-same-path ()
  "Test delete and add can replace one file within one patch."
  (che-test-with-temp-dir
   (let* ((default-directory temp-dir)
          (target-file (expand-file-name "demo.txt" temp-dir))
          (che-files-allowed-directories (list temp-dir))
          (patch-text (mapconcat
                       #'identity
                       '("*** Begin Patch"
                         "*** Delete File: demo.txt"
                         "*** Add File: demo.txt"
                         "+new content"
                         "*** End Patch")
                       "\n")))
     (with-temp-file target-file
       (insert "old content\n"))
     (che-files-apply-patch patch-text)
     (should (string= (with-temp-buffer
                        (insert-file-contents target-file)
                        (buffer-string))
                      "new content\n")))))

(ert-deftest che-files-apply-patch-allows-add-then-update-same-path ()
  "Test add and update can build a file in multiple operations."
  (che-test-with-temp-dir
   (let* ((default-directory temp-dir)
          (target-file (expand-file-name "demo.txt" temp-dir))
          (che-files-allowed-directories (list temp-dir))
          (patch-text (mapconcat
                       #'identity
                       '("*** Begin Patch"
                         "*** Add File: demo.txt"
                         "+hello"
                         "*** Update File: demo.txt"
                         "@@ -1 +1 @@"
                         "-hello"
                         "+hello world"
                         "*** End Patch")
                       "\n")))
     (che-files-apply-patch patch-text)
     (should (string= (with-temp-buffer
                        (insert-file-contents target-file)
                        (buffer-string))
                      "hello world\n")))))

(ert-deftest che-files-apply-patch-allows-move-then-update-new-path ()
  "Test a later operation can update the path created by an earlier move."
  (che-test-with-temp-dir
   (let* ((default-directory temp-dir)
          (source-file (expand-file-name "demo.txt" temp-dir))
          (target-file (expand-file-name "moved.txt" temp-dir))
          (che-files-allowed-directories (list temp-dir))
          (patch-text (mapconcat
                       #'identity
                       '("*** Begin Patch"
                         "*** Update File: demo.txt"
                         "*** Move to: moved.txt"
                         "*** Update File: moved.txt"
                         "@@ -1 +1 @@"
                         "-hello"
                         "+hello world"
                         "*** End Patch")
                       "\n")))
     (with-temp-file source-file
       (insert "hello\n"))
     (che-files-apply-patch patch-text)
     (should-not (file-exists-p source-file))
     (should (string= (with-temp-buffer
                        (insert-file-contents target-file)
                        (buffer-string))
                      "hello world\n")))))

(ert-deftest che-files-apply-patch-allows-move-then-add-old-path ()
  "Test a moved source path can be recreated later in the same patch."
  (che-test-with-temp-dir
   (let* ((default-directory temp-dir)
          (source-file (expand-file-name "demo.txt" temp-dir))
          (target-file (expand-file-name "moved.txt" temp-dir))
          (che-files-allowed-directories (list temp-dir))
          (patch-text (mapconcat
                       #'identity
                       '("*** Begin Patch"
                         "*** Update File: demo.txt"
                         "*** Move to: moved.txt"
                         "*** Add File: demo.txt"
                         "+replacement"
                         "*** End Patch")
                       "\n")))
     (with-temp-file source-file
       (insert "hello\n"))
     (che-files-apply-patch patch-text)
     (should (string= (with-temp-buffer
                        (insert-file-contents source-file)
                        (buffer-string))
                      "replacement\n"))
     (should (string= (with-temp-buffer
                        (insert-file-contents target-file)
                        (buffer-string))
                      "hello\n")))))

(ert-deftest che-files-apply-patch-allows-add-then-delete-same-path ()
  "Test add then delete leaves no file behind."
  (che-test-with-temp-dir
   (let* ((default-directory temp-dir)
          (target-file (expand-file-name "demo.txt" temp-dir))
          (che-files-allowed-directories (list temp-dir))
          (patch-text (mapconcat
                       #'identity
                       '("*** Begin Patch"
                         "*** Add File: demo.txt"
                         "+hello"
                         "*** Delete File: demo.txt"
                         "*** End Patch")
                       "\n")))
     (che-files-apply-patch patch-text)
     (should-not (file-exists-p target-file)))))

(ert-deftest che-files-apply-patch-allows-move-then-delete-new-path ()
  "Test a moved path can be deleted later in the same patch."
  (che-test-with-temp-dir
   (let* ((default-directory temp-dir)
          (source-file (expand-file-name "demo.txt" temp-dir))
          (target-file (expand-file-name "moved.txt" temp-dir))
          (che-files-allowed-directories (list temp-dir))
          (patch-text (mapconcat
                       #'identity
                       '("*** Begin Patch"
                         "*** Update File: demo.txt"
                         "*** Move to: moved.txt"
                         "*** Delete File: moved.txt"
                         "*** End Patch")
                       "\n")))
     (with-temp-file source-file
       (insert "hello\n"))
     (che-files-apply-patch patch-text)
     (should-not (file-exists-p source-file))
     (should-not (file-exists-p target-file)))))

(ert-deftest che-files-apply-patch-allows-chained-moves-across-intermediate-paths ()
  "Test multiple move operations can reuse intermediate paths."
  (che-test-with-temp-dir
   (let* ((default-directory temp-dir)
          (source-file (expand-file-name "demo.txt" temp-dir))
          (middle-file (expand-file-name "middle.txt" temp-dir))
          (target-file (expand-file-name "final.txt" temp-dir))
          (che-files-allowed-directories (list temp-dir))
          (patch-text (mapconcat
                       #'identity
                       '("*** Begin Patch"
                         "*** Update File: demo.txt"
                         "*** Move to: middle.txt"
                         "*** Update File: middle.txt"
                         "*** Move to: final.txt"
                         "*** End Patch")
                       "\n")))
     (with-temp-file source-file
       (insert "hello\n"))
     (che-files-apply-patch patch-text)
     (should-not (file-exists-p source-file))
     (should-not (file-exists-p middle-file))
     (should (string= (with-temp-buffer
                        (insert-file-contents target-file)
                        (buffer-string))
                      "hello\n")))))

(ert-deftest che-files-apply-patch-rejects-directory-update-path ()
  "Test update patches reject directory targets with a stable error."
  (che-test-with-temp-dir
   (let* ((default-directory temp-dir)
          (target-dir (expand-file-name "demo.txt" temp-dir))
          (che-files-allowed-directories (list temp-dir))
          (patch-text (mapconcat
                       #'identity
                       '("*** Begin Patch"
                         "*** Update File: demo.txt"
                         "@@ -1 +1 @@"
                         "-hello"
                         "+hullo"
                         "*** End Patch")
                       "\n")))
     (make-directory target-dir)
     (should
      (string-match-p
       "path is a directory"
       (error-message-string
        (should-error (che-files-apply-patch patch-text)))))
     (should (file-directory-p target-dir)))))

(ert-deftest che-files-apply-patch-rejects-directory-delete-path-atomically ()
  "Test delete patches reject directory paths without touching other operations."
  (che-test-with-temp-dir
   (let* ((default-directory temp-dir)
          (target-dir (expand-file-name "demo.txt" temp-dir))
          (other-file (expand-file-name "other.txt" temp-dir))
          (new-file (expand-file-name "new.txt" temp-dir))
          (che-files-allowed-directories (list temp-dir))
          (patch-text (mapconcat
                       #'identity
                       '("*** Begin Patch"
                         "*** Add File: new.txt"
                         "+hello"
                         "*** Delete File: demo.txt"
                         "*** End Patch")
                       "\n")))
     (make-directory target-dir)
     (with-temp-file other-file
       (insert "keep\n"))
     (should
      (string-match-p
       "path is a directory"
       (error-message-string
        (should-error (che-files-apply-patch patch-text)))))
     (should (file-directory-p target-dir))
     (should-not (file-exists-p new-file))
     (should (string= (with-temp-buffer
                        (insert-file-contents other-file)
                        (buffer-string))
                      "keep\n")))))

(ert-deftest che-files-tool-target-paths-resolves-single-path-tools ()
  "Test tool target path extraction resolves canonical file paths."
  (che-test-with-temp-dir
   (let* ((default-directory temp-dir)
          (target-file (expand-file-name "docs/spec.md" temp-dir))
          (che-files-allowed-directories (list temp-dir)))
     (make-directory (file-name-directory target-file) t)
     (with-temp-file target-file
       (insert "# Spec\n"))
     (should (equal (che-files--tool-target-paths
                     'files_read
                     `(("path" . ,target-file)))
                    (list (file-truename target-file)))))))

(ert-deftest che-files-tool-target-paths-parses-apply-patch-targets ()
  "Test tool target path extraction covers apply_patch source and destination files."
  (che-test-with-temp-dir
   (let* ((default-directory temp-dir)
          (target-file (expand-file-name "docs/spec.md" temp-dir))
          (moved-file (expand-file-name "docs/spec-v2.md" temp-dir))
          (che-files-allowed-directories (list temp-dir))
          (patch-text (mapconcat
                       #'identity
                       '("*** Begin Patch"
                         "*** Update File: docs/spec.md"
                         "*** Move to: docs/spec-v2.md"
                         "@@"
                         "-old"
                         "+new"
                         "*** End Patch")
                       "\n")))
     (make-directory (file-name-directory target-file) t)
     (with-temp-file target-file
       (insert "old\n"))
     (should (equal (che-files--tool-target-paths
                     'apply_patch
                     `(("patch" . ,patch-text)))
                    (list (file-truename target-file)
                          (file-truename moved-file)))))))

;; ------------------------------------------------------------------
;; Statistics
;; ------------------------------------------------------------------

(ert-deftest che-files-stat-returns-file-info ()
  "Test getting file statistics."
  (che-test-with-temp-dir
   (let* ((test-file (expand-file-name "stats.txt" temp-dir))
          (che-files-allowed-directories (list temp-dir)))
     (with-temp-file test-file
       (insert "line1\nline2\n"))
     (let ((result (che-files-stat test-file)))
       (should (plist-get result :size))
       (should (plist-get result :lines))
       (should (= (plist-get result :lines) 2))
       (should (plist-get result :mtime))))))

(ert-deftest che-files-replace-cascade-tolerates-trailing-whitespace ()
  "Test fuzzy level 1 matches blocks differing only in trailing whitespace."
  (let* ((content "alpha  \nbeta\n")
         (result (che-files--replace-content content "alpha\nbeta" "gamma\ndelta")))
    (should (string= (plist-get result :content) "gamma\ndelta\n"))
    (should (eq (plist-get result :match-mode) 'whitespace))))

(ert-deftest che-files-replace-cascade-folds-unicode-punctuation ()
  "Test fuzzy level 2 folds smart quotes and dashes."
  (let* ((content (concat "(message \u201Chello\u201D \u2014 done)\n"))
         (result (che-files--replace-content
                  content "(message \"hello\" - done)" "(message \"hi\")")))
    (should (string= (plist-get result :content) "(message \"hi\")\n"))
    (should (eq (plist-get result :match-mode) 'unicode))))

(ert-deftest che-files-replace-cascade-tolerates-indentation ()
  "Test fuzzy level 3 matches blocks with different leading whitespace."
  (let* ((content "if ready:\n    x = 1\n    return x\n")
         (result (che-files--replace-content
                  content "x = 1\nreturn x" "y = 2\nreturn y")))
    ;; The matched block is replaced with the new text verbatim.
    (should (string= (plist-get result :content) "if ready:\ny = 2\nreturn y\n"))
    (should (eq (plist-get result :match-mode) 'indentation))))

(ert-deftest che-files-replace-cascade-keeps-crlf-endings ()
  "Test fuzzy replacement preserves CRLF line endings in the block."
  (let* ((content "alpha \r\nbeta\r\ngamma\r\n")
         (result (che-files--replace-content
                  content "alpha\nbeta" "one\ntwo")))
    (should (string= (plist-get result :content) "one\r\ntwo\r\ngamma\r\n"))))

(ert-deftest che-files-replace-cascade-rejects-ambiguous-fuzzy-match ()
  "Test ambiguous fuzzy matches still fail with the stable error family."
  (let ((content "foo  \nx\nfoo  \nx\n"))
    (should-error (che-files--replace-content content "foo\nx" "bar\nx")
                  :type 'error)))

(ert-deftest che-files-replace-cascade-still-rejects-no-match ()
  "Test content with no candidate at any level still fails."
  (should-error (che-files--replace-content "alpha\n" "zzz" "yyy")
                :type 'error))

(ert-deftest che-files-replace-exact-match-stays-exact ()
  "Test exact matches keep exact mode and do not invoke the cascade."
  (let* ((result (che-files--replace-content "alpha\nbeta\n" "beta" "gamma")))
    (should (eq (plist-get result :match-mode) 'exact))
    (should (string= (plist-get result :content) "alpha\ngamma\n"))))


(ert-deftest che-files-read-carries-the-whole-files-own-size ()
  "A sliced read still says how big the file is, so the model can continue.

The slice's own size cannot answer \"is there more?\", which is the question a
truncated read leaves behind."
  (che-test-with-temp-dir
   (let* ((test-file (expand-file-name "long.txt" temp-dir))
          (che-files-allowed-directories (list temp-dir)))
     (with-temp-file test-file
       (insert (mapconcat (lambda (n) (format "line %d" n))
                          (number-sequence 1 500) "\n")))
     (let ((result (che-files-read test-file nil 40)))
       (should (< (plist-get result :size) (plist-get result :file-bytes)))
       (should (= (plist-get result :file-lines) 500))
       (should (= (plist-get result :file-bytes)
                  (file-attribute-size (file-attributes test-file))))))))

(provide 'test-che-files)
;;; test-che-files.el ends here

(ert-deftest che-files-large-search-refuses-before-reading ()
  "Grep and line reads enforce the same size bound as ordinary reads."
  (che-test-with-temp-dir
   (let* ((che-files-allowed-directories (list temp-dir))
          (che-files-max-size 8)
          (file (expand-file-name "large.log" temp-dir))
          (reads 0))
     (with-temp-file file (insert "0123456789"))
     (cl-letf (((symbol-function 'insert-file-contents)
                (lambda (&rest _) (cl-incf reads) (error "Unexpected whole-file read"))))
       (should-error (che-files-grep ["0"] file))
       (should-error (che-files-read-lines file 1 1)))
     (should (= reads 0)))))

(ert-deftest che-files-grep-marks-bounded-scan ()
  (che-test-with-temp-dir
   (let* ((che-files-allowed-directories (list temp-dir))
          (che-files-search-max-matches 2)
          (file (expand-file-name "sample.txt" temp-dir)))
     (with-temp-file file (insert "needle\nneedle\nneedle\nneedle\n"))
     (let ((result (che-files-grep ["needle"] file 20000)))
       (should (= (plist-get result :match-count) 2))
       (should (plist-get result :truncated))
       (should (= (plist-get result :context-lines) 20))))))

(ert-deftest che-files-find-skips-generated-and-binary-by-default ()
  (che-test-with-temp-dir
   (let ((che-files-allowed-directories (list temp-dir)))
     (make-directory (expand-file-name ".venv" temp-dir))
     (dolist (file '("source.txt" ".venv/dependency.txt"))
       (with-temp-file (expand-file-name file temp-dir) (insert "needle")))
     (with-temp-file (expand-file-name "binary.bin" temp-dir) (insert "\0needle"))
     (should (= (plist-get (che-files-find temp-dir ["needle"]) :match-count) 1))
     (should (= (plist-get (che-files-find temp-dir ["needle"] nil t) :match-count) 2)))))

(ert-deftest che-files-grep-context-preserves-adjacent-lines ()
  (che-test-with-temp-dir
   (let* ((che-files-allowed-directories (list temp-dir))
          (file (expand-file-name "context.txt" temp-dir)))
     (with-temp-file file (insert "before\nneedle\nafter\nend\n"))
     (let* ((result (che-files-grep ["needle"] file 1))
            (match (car (plist-get result :matches))))
       (should-not (plist-get result :truncated))
       (should (= (plist-get match :line-num) 2))
       (should (equal (plist-get match :context-before) "before\n"))
       (should (equal (plist-get match :context-after) "after\n"))))))


(ert-deftest che-files-search-schemas-and-native-dispatch-use-neutral-terms ()
  "Published schemas agree, accept neutral terms, and reject old raw patterns."
  (let ((che-tool-forge--registry (make-hash-table :test 'eq)))
    (che-files-register-built-in-tools)
    (dolist (name '(files_grep files_find))
      (let* ((tool (che-tool-forge-get name))
             (spec (seq-find (lambda (item) (equal (symbol-name name) (plist-get item :name)))
                             (che-files-as-tool-spec)))
             (params (che-forged-tool-parameters tool)))
        (should (equal params (plist-get spec :parameters)))
        (should (equal "array" (plist-get (seq-find (lambda (p) (equal "terms" (plist-get p :name))) params) :type)))
        (should-not (seq-find (lambda (p) (member (plist-get p :name) '("pattern" "file_pattern"))) params))
        (should-error (che-tool-caller--arguments-to-argv
                       tool `((,(if (eq name 'files_grep) "path" "directory") . ".")
                              ("pattern" . "alpha|beta"))))
        (let ((argv (che-tool-caller--arguments-to-argv
                     tool `((,(if (eq name 'files_grep) "path" "directory") . ".")
                            ("terms" . ["alpha" "beta"]) ("match" . "all")))))
          (should (equal "all" (car (last argv)))))))))

(ert-deftest che-files-read-missing-path-is-actionable ()
  "Missing files report a filesystem error rather than a numeric type error."
  (che-test-with-temp-dir
   (let* ((path (expand-file-name "absent-instructions.md" temp-dir))
          (che-files-allowed-directories (list temp-dir)))
     (dolist (reader '(che-files-read che-files-read-lines))
       (let ((failure (should-error (funcall reader path) :type 'file-missing)))
         (should (member (che-files--resolved-path path) (cdr failure))))))))
