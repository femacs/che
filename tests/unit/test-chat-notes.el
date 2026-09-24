;;; test-chat-notes.el --- Tests for chat-notes -*- lexical-binding: t; -*-

(require 'ert)
(require 'test-helper)
(require 'chat-notes)
(require 'chat-memory)

(defmacro chat-notes-test-with-store (&rest body)
  "Run BODY with an isolated notes directory and memory store."
  `(chat-test-with-temp-dir
    (let ((chat-notes-directory (expand-file-name "notes/" temp-dir))
          (chat-memory-directory (expand-file-name "memory/" temp-dir))
          (chat-memory-file (expand-file-name "memory.md" temp-dir)))
      ,@body)))

(defun chat-notes-test--file-text (path)
  "Return PATH's bytes as text."
  (with-temp-buffer
    (insert-file-contents path)
    (buffer-string)))

(ert-deftest chat-notes-store-keeps-only-the-two-contracted-shapes ()
  "The store holds note files one level deep and one derived index."
  (chat-notes-test-with-store
   (chat-notes-create "build" "The build needs --release" "Body one.\n")
   (chat-notes-index-rebuild)
   (let ((entries (directory-files-recursively chat-notes-directory "" t)))
     (dolist (path entries)
       (should (or (file-directory-p path)
                   (string-suffix-p ".md" path)
                   (equal (file-name-nondirectory path) "index.json"))))
     (should (equal '("index.json")
                    (sort (mapcar #'file-name-nondirectory
                                  (seq-remove (lambda (path)
                                                (or (file-directory-p path)
                                                    (string-suffix-p
                                                     ".md" path)))
                                              entries))
                          #'string<))))))

(ert-deftest chat-notes-category-and-slug-rules-are-deterministic ()
  "Categories are structural keys and slugs come from the title once."
  (chat-notes-test-with-store
   (should-error (chat-notes-create "Build" "title" "body"))
   (should-error (chat-notes-create "with space" "title" "body"))
   (should-error (chat-notes-create "-leading" "title" "body"))
   (should-error (chat-notes-create "" "title" "body"))
   (should-error (chat-notes-create (make-string 33 ?a) "title" "body"))
   (let ((created (chat-notes-create "build" "The Build Needs --release"
                                     "Body.\n")))
     (should (equal "the-build-needs-release"
                    (chat-notes-note-slug created)))
     ;; A second note with the same title gets the next free name.
     (let ((second (chat-notes-create "build" "The build needs --release"
                                      "Other.\n")))
       (should (equal "the-build-needs-release-2"
                      (chat-notes-note-slug second))))
     ;; A title with nothing usable still names a file.
     (should (equal "note" (chat-notes--slug "!!!"))))))

(ert-deftest chat-notes-header-states-are-one-outcome-each ()
  "Valid, absent and invalid headers each resolve one way."
  (chat-notes-test-with-store
   (chat-notes-create "build" "Release build" "Keep it simple.\n"
                      :kind 'lesson :topics '("release" "build"))
   (let ((note (chat-notes-get "build" "release-build")))
     (should (eq 'valid (chat-notes-note-state note)))
     (should (eq 'lesson (chat-notes-note-kind note)))
     (should (equal '("release" "build") (chat-notes-note-topics note)))
     (should (chat-notes-note-header note)))
   ;; A note without a header is still a note.
   (make-directory (expand-file-name "build" chat-notes-directory) t)
   (with-temp-file (expand-file-name "build/handwritten.md"
                                     chat-notes-directory)
     (insert "Handwritten title\n\nBody text.\n"))
   (let ((note (chat-notes-get "build" "handwritten")))
     (should (eq 'absent (chat-notes-note-state note)))
     (should (equal "Handwritten title" (chat-notes-note-title note)))
     (should (eq 'note (chat-notes-note-kind note))))
   ;; An invalid header is reported with its reason instead of repaired.
   (with-temp-file (expand-file-name "build/broken.md" chat-notes-directory)
     (insert "<!-- chat-note: {\"title\":\"Broken\",\"kind\":\"poem\"} -->\nBody\n"))
   (let ((note (chat-notes-get "build" "broken")))
     (should (eq 'invalid (chat-notes-note-state note)))
     (should (stringp (chat-notes-note-error note)))
     (should (chat-notes-note-body note)))))

(ert-deftest chat-notes-invalid-headers-stay-out-of-the-prompt-index ()
  "A prompt index lists valid notes only; the others remain readable."
  (chat-notes-test-with-store
   (chat-notes-create "build" "Kept note" "Body.\n")
   (make-directory (expand-file-name "build" chat-notes-directory) t)
   (with-temp-file (expand-file-name "build/broken.md" chat-notes-directory)
     (insert "<!-- chat-note: {not json} -->\nBody\n"))
   (let ((index (chat-notes-prompt-index)))
     (should (string-match-p "Kept note" index))
     (should-not (string-match-p "broken" index)))
   (should (eq 'invalid (chat-notes-note-state
                         (chat-notes-get "build" "broken"))))
   (should (string-match-p "Body" (chat-notes-read "build" "broken")))
   (let* ((document (chat-notes-index-rebuild))
          (entry (seq-find (lambda (candidate)
                             (equal "broken"
                                    (cdr (assq 'slug candidate))))
                           (alist-get 'notes document))))
     (should (equal "invalid" (cdr (assq 'header entry))))
     (should (cdr (assq 'headerError entry))))))

(ert-deftest chat-notes-index-rebuild-is-idempotent-and-inert ()
  "Rebuilding writes the same bytes and never touches a note."
  (chat-notes-test-with-store
   (chat-notes-create "build" "First note" "One.\n")
   (chat-notes-create "debug" "Second note" "Two.\n")
   (chat-notes-index-rebuild)
   (let* ((index (chat-notes-index-path))
          (notes (chat-notes--note-files))
          (index-before (chat-notes-test--file-text index))
          (notes-before (mapcar #'chat-notes-test--file-text notes)))
     (chat-notes-index-rebuild)
     (should (equal index-before (chat-notes-test--file-text index)))
     (should (equal notes-before
                    (mapcar #'chat-notes-test--file-text
                            (chat-notes--note-files)))))))

(ert-deftest chat-notes-index-carries-no-timestamp ()
  "The index records files, not the moment it was built."
  (chat-notes-test-with-store
   (chat-notes-create "build" "A note" "Body.\n")
   (let* ((document (chat-notes-index-rebuild))
          (entry (car (alist-get 'notes document))))
     (should (null (assq 'generatedAt document)))
     (should (null (assq 'updatedAt document)))
     (should (equal chat-notes--required-index-entry-fields
                    (seq-take (mapcar #'car entry)
                              (length chat-notes--required-index-entry-fields)))))))

(ert-deftest chat-notes-search-narrows-by-index-then-by-body ()
  "Search matches indexed fields and bodies, with a fixed order and cap."
  (chat-notes-test-with-store
   (chat-notes-create "build" "Release flags" "Use --release.\n"
                      :topics '("release"))
   (chat-notes-create "debug" "Breakpoints" "The release build is slower.\n")
   (chat-notes-create "ops" "Deploys" "Nothing relevant.\n")
   (let ((by-topic (mapcar #'chat-notes-note-slug
                           (chat-notes-search "release"))))
     (should (member "release-flags" by-topic))
     (should (member "breakpoints" by-topic))
     (should-not (member "deploys" by-topic)))
   (should (= 1 (length (chat-notes-search "release" 1))))
   ;; Case folding is ours to apply, because we are the ones comparing.
   (should (= (length (chat-notes-search "RELEASE"))
              (length (chat-notes-search "release"))))
   (should (equal (mapcar #'chat-notes-note-slug (chat-notes-search "note"))
                  (mapcar #'chat-notes-note-slug (chat-notes-search "note"))))))

(ert-deftest chat-notes-backlinks-are-derived-from-wikilinks ()
  "A link in a body produces a backlink without being declared anywhere."
  (chat-notes-test-with-store
   (chat-notes-create "know" "Ownership" "Ownership is a concept.\n")
   (chat-notes-create "know" "Borrowing"
                      "Borrowing relates to [[ownership]].\n")
   (let* ((document (chat-notes-index-rebuild))
          (entry (seq-find (lambda (candidate)
                             (equal "ownership" (cdr (assq 'slug candidate))))
                           (alist-get 'notes document))))
     (should (equal '("know/borrowing.md")
                    (cdr (assq 'backlinks entry)))))))

(ert-deftest chat-notes-writes-refuse-without-partial-effect ()
  "Capacity, secrets and bad references are refused before anything is written."
  (chat-notes-test-with-store
   (chat-notes-create "build" "Safe note" "Body.\n")
   (let ((path (expand-file-name "build/safe-note.md" chat-notes-directory))
         (before (chat-notes-test--file-text
                  (expand-file-name "build/safe-note.md" chat-notes-directory))))
     (let ((chat-notes-note-max-chars 20))
       (should-error (chat-notes-append "build" "safe-note" (make-string 40 ?x))))
     (should-error (chat-notes-append "build" "safe-note"
                                      "api_key=abcdefghijklmnop"))
     (should-error (chat-notes-replace "build" "safe-note"
                                       "token=abcdefghijklmnop"))
     (should (equal before (chat-notes-test--file-text path))))
   (should-error (chat-notes-append "build" "no-such-note" "text"))
   (should-error (chat-notes-replace "build" "no-such-note" "text"))
   (should-error (chat-notes-create "build" "Bad" "body"
                                    :sources '("nonsense:thing")))
   (should-error (chat-notes-create "build" "Bad kind" "body" :kind 'poem))
   (should-error (chat-notes-create "build" "Too many topics" "body"
                                    :topics (number-sequence 1 13)))))

(ert-deftest chat-notes-append-keeps-existing-lines ()
  "Appending adds a section and rewrites nothing above it."
  (chat-notes-test-with-store
   (chat-notes-create "build" "Growing note" "First section.\n")
   (let* ((path (expand-file-name "build/growing-note.md" chat-notes-directory))
          (before (chat-notes-test--file-text path))
          (note (chat-notes-append "build" "growing-note" "Second section.\n"))
          (after (chat-notes-test--file-text path)))
     (should (string-prefix-p (chat-notes-note-body
                               (chat-notes-get "build" "growing-note"))
                              (concat (chat-notes-note-body note) "")))
     (should (string-match-p "First section." after))
     (should (string-match-p "Second section." after))
     (should (string-prefix-p
              (car (split-string before "\n"))
              after)))))

(ert-deftest chat-notes-absorb-archives-memory-and-records-the-source ()
  "Merging memory into a note moves the detail and keeps the record."
  (chat-notes-test-with-store
   (chat-notes-create "build" "Release notes" "Detail lives here.\n")
   (let ((item (chat-memory-add "The build needs --release." :id "release")))
     (let ((note (chat-notes-absorb "build" "release-notes"
                                    (list (chat-memory-item-id item)))))
       (should (member (format "memory:%s" (chat-memory-item-id item))
                       (chat-notes-note-sources note)))
       (should (eq 'archived
                   (chat-memory-item-status
                    (chat-memory-get (chat-memory-item-id item)))))))
   (should-error (chat-notes-absorb "build" "no-such-note" '("a")))))

(ert-deftest chat-notes-prompt-index-is-bounded-and-body-free ()
  "Only a bounded index reaches a prompt, never a body."
  (chat-notes-test-with-store
   (dotimes (n 5)
     (chat-notes-create "build" (format "Note %d" n)
                        (format "Secret body %d.\n" n)))
   (let ((chat-notes-index-max-lines 2))
     (let ((index (chat-notes-prompt-index)))
       (should (string-match-p "3 further notes are not listed here" index))
       (should (= 2 (length (seq-filter (lambda (line)
                                          (string-prefix-p "- " line))
                                        (split-string index "\n")))))
       (should-not (string-match-p "Secret body" index))))
   (let* ((chat-notes-index-max-chars 60)
          (index (chat-notes-prompt-index)))
     (should (<= (length index) 200)))))

(provide 'test-chat-notes)
;;; test-chat-notes.el ends here
