;;; test-session-index.el --- The session index -*- lexical-binding: t; -*-

;;; Commentary:

;; The index is a cache, and the tests are mostly about it being one:
;; reconstructible from the sessions, skippable when absent, and never the
;; only place something is written down.

;;; Code:

(require 'ert)
(require 'test-helper)
(require 'che-session)
(require 'che-session-index)

(defmacro che-test-with-index (&rest body)
  "Run BODY with a session directory and index of its own."
  `(che-test-with-temp-dir
    (let ((che-session-index--written (make-hash-table :test 'equal))
          (che-session-index-enabled t))
      ,@body)))

(ert-deftest che-index-holds-what-a-list-shows ()
  "An entry names the session without holding its messages."
  (che-test-with-index
   (let ((session (che-session-create "关于索引")))
     (che-session-add-message
      session (make-che-message :id "m1" :role :user :content "问题"))
     (che-session-save session)
     (let ((entry (car (che-session-index-read))))
       (should-not (assq 'schema_version entry))
       (should (equal (che-session-id session)
                      (alist-get 'session_id entry)))
       (should (equal "关于索引" (alist-get 'title entry)))
       (should (equal 1 (alist-get 'turn_count entry)))
       (should (> (alist-get 'context_bytes entry) 0))))))

(ert-deftest che-index-lives-clear-of-the-session-files ()
  "The index is not somewhere `che-session-list' will find it.
It globs `*.jsonl' in the session directory and hands each base name to
`che-session-load', so an index in there would be offered to the rebuild
that reads it as though it were a session."
  (che-test-with-index
   (should-not (equal (file-name-directory (che-session-index-file))
                      (file-name-as-directory
                       (expand-file-name che-session-directory))))))

(ert-deftest che-index-one-line-per-turn-not-per-message ()
  "Saving each message of a turn does not add a line for each.
A save happens per message; an index line per message would make the
index grow with the conversation it exists to summarise.  Five saves here
-- the session's own, then four messages -- and two lines: the session
appearing, and its first turn."
  (che-test-with-index
   (let ((session (che-session-create "turns")))
     (che-session-add-message
      session (make-che-message :id "m1" :role :user :content "ask"))
     (che-session-save session)
     (dolist (id '("m2" "m3" "m4"))
       (che-session-add-message
        session (make-che-message :id id :role :assistant :content "step"))
       (che-session-save session))
     (let ((lines (with-temp-buffer
                    (insert-file-contents (che-session-index-file))
                    (count-lines (point-min) (point-max)))))
       (should (= 2 lines))))))

(ert-deftest che-index-can-be-rebuilt-from-the-sessions ()
  "Losing the index loses nothing.
The reason it can be written cheaply: it is derived, so it cannot be the
copy that mattered."
  (che-test-with-index
   (dolist (name '("one" "two" "three"))
     (let ((session (che-session-create name)))
       (che-session-add-message
        session (make-che-message :id (concat name "-m") :role :user
                                   :content "x"))
       (che-session-save session)))
   (delete-file (che-session-index-file))
   (should (= 3 (che-session-index-rebuild)))
   (should (equal '("one" "three" "two")
                  (sort (mapcar (lambda (e) (alist-get 'title e))
                                (che-session-index-read))
                        #'string<)))))

(ert-deftest che-index-a-later-line-wins-for-the-same-session ()
  "A renamed session reads as its new name, not both names."
  (che-test-with-index
   (let ((session (che-session-create "before")))
     (che-session-add-message
      session (make-che-message :id "m1" :role :user :content "x"))
     (che-session-save session)
     (setf (che-session-name session) "after")
     (che-session-add-message
      session (make-che-message :id "m2" :role :user :content "y"))
     (che-session-save session)
     (let ((entries (che-session-index-read)))
       (should (= 1 (length entries)))
       (should (equal "after" (alist-get 'title (car entries))))))))

(ert-deftest che-index-ignores-versioned-and-inexact-cache-lines ()
  "Disposable cache lines must use the sole current unversioned shape."
  (che-test-with-index
   (let* ((session (che-session-create "current"))
          (entry (che-session-index-entry session)))
     (dolist (invalid
              (list (cons '(schema_version . 1) entry)
                    (cdr entry)
                    (cons (car entry) entry)
                    (append entry '((invented_field . t)))))
       (che-session-index--append invalid))
     (che-session-index--append entry)
     (let ((records (che-session-index-read)))
       (should (= 1 (length records)))
       (should (equal "current" (alist-get 'title (car records))))))))

(ert-deftest che-index-off-leaves-no-file ()
  "Turning it off means no index, not an empty one."
  (che-test-with-index
   ;; `let*': a session saves itself as it is created, so binding the
   ;; switch and creating the session in one `let' creates it while the
   ;; switch still holds its old value.
   (let* ((che-session-index-enabled nil)
          (session (che-session-create "quiet")))
     (che-session-save session)
     (should-not (file-exists-p (che-session-index-file))))))

(ert-deftest che-index-failed-append-does-not-suppress-later-save ()
  "An unconfirmed cache write must not be remembered as successfully indexed."
  (che-test-with-index
   (let* ((che-session-auto-save nil) (session (che-session-create "retry-cache"))
          (append-function (symbol-function 'che-session-index--append)) (attempts 0))
     (cl-letf (((symbol-function 'che-session-index--append)
                (lambda (entry)
                  (cl-incf attempts)
                  (if (= attempts 1) (error "Owned fixture disk failure")
                    (funcall append-function entry)))))
       (should-not (che-session-index-update session))
       (should (= (hash-table-count che-session-index--written) 0))
       (should (che-session-index-update session))
       (should (che-session-index-update session))
       (should (= attempts 2))
       (should (equal "retry-cache" (alist-get 'title (car (che-session-index-read)))))))))

(ert-deftest che-index-identical-session-in-another-store-is-not-suppressed ()
  "Disposable cache deduplication belongs to its exact store, not just an id."
  (che-test-with-index
   (let* ((che-session-auto-save nil) (session (che-session-create "two-stores"))
          (first-index (che-session-index-file)))
     (should (che-session-index-update session))
     (let ((che-session-directory (expand-file-name "second/sessions/" temp-dir)))
       (should-not (file-exists-p (che-session-index-file)))
       (should (che-session-index-update session))
       (should (equal "two-stores" (alist-get 'title (car (che-session-index-read)))))
       (should (= (hash-table-count che-session-index--written) 2)))
     (should (file-exists-p first-index)))))

(ert-deftest che-index-native-ack-observer-retains-admitted-store-root ()
  "A later default directory cannot redirect the original owner's index ACK."
  (che-test-with-index
   (let* ((che-session-auto-save nil)
          (che-session-store--stores (make-hash-table :test #'equal))
          (che-session-writer--owners (make-hash-table :test #'equal))
          (che-session--committed-views (make-hash-table :test #'equal))
          (che-session-committed-revisions (make-hash-table :test #'equal))
          (left-root (expand-file-name "left/sessions/" temp-dir))
          (right-root (expand-file-name "right/sessions/" temp-dir))
          (che-session-directory left-root)
          (session (make-che-session :id "index-owned" :name "left owner"))
          (store (che-session-storage session))
          (left-index (che-session-index-file))
          (right-index (let ((che-session-directory right-root)) (che-session-index-file))))
     (unwind-protect
         (let ((handle (che-session-save-async session)))
           (should-not (file-exists-p left-index))
           (let ((che-session-directory right-root))
             (che-test-store-wait (lambda () (che-session-store-handle-done-p handle))))
           (should (che-session-store-handle-published-p handle))
           (should (file-exists-p left-index))
           (should-not (file-exists-p right-index))
           (let* ((entry (car (che-session-index-read)))
                  (journal (che-session--file-name (che-session-id session))))
             (should (equal "left owner" (alist-get 'title entry)))
             (should (= (file-attribute-size (file-attributes journal))
                        (alist-get 'context_bytes entry)))))
       (che-test-store-close store)))))

(provide 'test-session-index)
;;; test-session-index.el ends here
