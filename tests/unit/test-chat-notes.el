;;; test-chat-notes.el --- Tests for chat-notes -*- lexical-binding: t; -*-

(require 'ert)
(require 'test-helper)
(require 'chat-notes)
(require 'chat-memory)
(require 'chat-event)
(require 'chat-tool-forge)
(require 'chat-tool-caller)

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

(ert-deftest chat-notes-invalid-header-names-the-field-set ()
  "An invalid header reports which fields a header must have."
  (chat-notes-test-with-store
   (make-directory (expand-file-name "build" chat-notes-directory) t)
   (with-temp-file (expand-file-name "build/short.md" chat-notes-directory)
     (insert "<!-- chat-note: {\"title\":\"Short\",\"kind\":\"note\"} -->\nBody\n"))
   (let ((note (chat-notes-get "build" "short")))
     (should (eq 'invalid (chat-notes-note-state note)))
     (should (string-match-p "required" (chat-notes-note-error note)))
     (should (string-match-p "sources" (chat-notes-note-error note))))))

(ert-deftest chat-notes-search-order-is-category-then-time-then-slug ()
  "The order is fixed: category, then modification time, then slug."
  (chat-notes-test-with-store
   (chat-notes-create "build" "Older build note" "Body.\n")
   (chat-notes-create "build" "Newer build note" "Body.\n")
   (chat-notes-create "debug" "A debug note" "Body.\n")
   (let ((epoch (seconds-to-time 1700000000)))
     (set-file-times (expand-file-name "build/older-build-note.md"
                                       chat-notes-directory)
                     (seconds-to-time 1600000000))
     (set-file-times (expand-file-name "build/newer-build-note.md"
                                       chat-notes-directory)
                     (seconds-to-time 1700000000))
     (set-file-times (expand-file-name "debug/a-debug-note.md"
                                       chat-notes-directory)
                     (seconds-to-time 1650000000))
     (ignore epoch))
   (should (equal '("build/newer-build-note" "build/older-build-note"
                    "debug/a-debug-note")
                  (mapcar (lambda (note)
                            (format "%s/%s"
                                    (chat-notes-note-category note)
                                    (chat-notes-note-slug note)))
                          (chat-notes-search "note"))))))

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
  "Appending adds a section and rewrites nothing above it.

What must not change is the content and the creation time, not the raw first
byte: the header's `updated` field is expected to move, and asserting on the
header line would make this test depend on whether the two writes happened to
land in the same second."
  (chat-notes-test-with-store
   (chat-notes-create "build" "Growing note" "First section.\n")
   (let* ((path (expand-file-name "build/growing-note.md" chat-notes-directory))
          (created (chat-notes-note-created
                    (chat-notes-get "build" "growing-note")))
          (note (chat-notes-append "build" "growing-note" "Second section.\n"))
          (after (chat-notes-test--file-text path))
          (reread (chat-notes-get "build" "growing-note")))
     (should (equal created (chat-notes-note-created reread)))
     (should (equal (chat-notes-note-body note)
                    (chat-notes-note-body reread)))
     (should (string-match-p "First section." after))
     (should (string-match-p "Second section." after))
     (should (< (string-match "First section." after)
                (string-match "Second section." after))))))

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

;; ------------------------------------------------------------------
;; Tools
;; ------------------------------------------------------------------

(ert-deftest chat-notes-tools-are-registered-with-their-effects ()
  "The four note tools exist and declare what they do."
  (chat-notes-register-tools)
  (dolist (id '(note_read note_write note_search note_list))
    (let ((tool (chat-tool-forge-get id)))
      (should tool)
      (should (eq 'notes (chat-forged-tool-owner tool)))
      (should (chat-forged-tool-is-active tool))))
  (should (equal '(read)
                 (chat-forged-tool-effects (chat-tool-forge-get 'note_read))))
  (should (equal '(write)
                 (chat-forged-tool-effects (chat-tool-forge-get 'note_write)))))

(ert-deftest chat-notes-tools-create-read-list-and-search ()
  "The tool surface writes, reads back, lists and searches."
  (chat-notes-test-with-store
   (should (string-match-p
            "Created note build/release-flags"
            (chat-notes-tool-write "build" "Release flags" "Use --release.\n"
                                   nil nil "lesson" "release, build")))
   (should (string-match-p "use --release"
                           (downcase (chat-notes-tool-read
                                      "build" "release-flags"))))
   (should (string-match-p "lesson" (chat-notes-tool-read
                                     "build" "release-flags")))
   (should (string-match-p "build/release-flags"
                           (chat-notes-tool-list)))
   (should (string-match-p "build/release-flags"
                           (chat-notes-tool-list "build")))
   (should (string-match-p "No notes yet"
                           (chat-notes-tool-list "nothing")))
   (should (string-match-p "build/release-flags"
                           (chat-notes-tool-search "release")))
   (should (string-match-p "No note matches"
                           (chat-notes-tool-search "unrelated")))
   (should (string-match-p
            "Appended to note build/release-flags"
            (chat-notes-tool-write "build" "Release flags" "More.\n"
                                   "append")))
   (should (string-match-p
            "Replaced note build/release-flags"
            (chat-notes-tool-write "build" "Release flags" "Rewritten.\n"
                                   "replace")))
   (should (string-match-p "Rewritten"
                           (chat-notes-tool-read "build" "release-flags")))))

(ert-deftest chat-notes-tools-refuse-what-the-store-refuses ()
  "A tool call cannot write past the store's rules."
  (chat-notes-test-with-store
   (should-error (chat-notes-tool-write "" "Title" "body"))
   (should-error (chat-notes-tool-write "Build" "Title" "body"))
   (should-error (chat-notes-tool-write "build" "Title" "api_key=abcdefghijklmnop"))
   (should-error (chat-notes-tool-write "build" "Title" "body" "nonsense"))
   (should-error (chat-notes-tool-write "build" "Title" "body" nil nil "poem"))
   (should-error (chat-notes-tool-read "build" "no-such-note"))
   (should-not (file-exists-p (chat-notes-index-path)))))

;; ------------------------------------------------------------------
;; Command
;; ------------------------------------------------------------------

(ert-deftest chat-notes-command-dispatches-subcommands ()
  "The command lists, reads, searches and refuses unknown subcommands."
  (chat-notes-test-with-store
   (let (reported)
     (cl-letf (((symbol-function 'chat-notes--report)
                (lambda (format-string &rest args)
                  (setq reported (apply #'format format-string args)))))
       (chat-notes-create "build" "A note worth keeping" "Body.\n")
       (chat-notes-dispatch "list")
       (should (string-match-p "build/a-note-worth-keeping" reported))
       (chat-notes-dispatch "read build/a-note-worth-keeping")
       (should (string-match-p "Body." reported))
       (chat-notes-dispatch "search note")
       (should (string-match-p "a-note-worth-keeping" reported))
       (chat-notes-dispatch "index rebuild")
       (should (string-match-p "1 entries indexed" reported))
       (chat-notes-dispatch "ingest some-source")
       (should (string-match-p "some-source" reported))
       (chat-notes-dispatch "列表")
       (should (string-match-p "build/a-note-worth-keeping" reported))
       (chat-notes-dispatch "nonsense")
       (should (string-match-p "No /notes subcommand" reported))
       (chat-notes-dispatch "")
       (should (string-match-p "Usage: /notes" reported))
       (should-error (chat-notes-dispatch "index nonsense"))
       (should-error (chat-notes-dispatch "read without-a-slash"))))))

;; ------------------------------------------------------------------
;; Prompt wiring
;; ------------------------------------------------------------------

(ert-deftest chat-notes-index-report-counts-lines-and-elisions ()
  "The report explains the index without anyone reading it."
  (chat-notes-test-with-store
   (dotimes (n 4)
     (chat-notes-create "build" (format "Note %d" n) (format "Body %d.\n" n)))
   (make-directory (expand-file-name "build" chat-notes-directory) t)
   (with-temp-file (expand-file-name "build/broken.md" chat-notes-directory)
     (insert "<!-- chat-note: {oops} -->\nBody\n"))
   (let ((chat-notes-index-max-lines 2))
     (let ((report (chat-notes-index-report)))
       (should (= 2 (plist-get report :lines)))
       (should (= 4 (plist-get report :total)))
       (should (= 2 (plist-get report :elided)))
       (should (= 1 (plist-get report :invalid)))
       (should (string-match-p "Notes (4" (plist-get report :text)))))))

(ert-deftest chat-notes-index-reaches-the-prompt-and-the-budget ()
  "The index is its own prompt block and its own measured category."
  (chat-notes-test-with-store
   (chat-notes-create "build" "Release flags" "Use --release.\n")
   (let* ((chat-tool-caller-current-session nil)
          (prompt (chat-tool-caller-build-system-prompt "Base.")))
     (should (string-match-p "Notes (1, index only" prompt))
     (should (string-match-p "build/release-flags" prompt))
     (should-not (string-match-p "Use --release." prompt)))
   (let ((measured (chat-context-budget-measurements nil)))
     (should (assq 'notes-index measured))
     (should (> (cdr (assq 'notes-index measured)) 0)))))

(ert-deftest chat-notes-index-decision-is-recorded-on-the-wire ()
  "Building a prompt publishes what the notes index did."
  (chat-notes-test-with-store
   (let* ((session (chat-session-create "notes-wire"))
          (chat-tool-caller-current-session session)
          (published nil))
     (chat-notes-create "build" "Release flags" "Use --release.\n")
     (cl-letf (((symbol-function 'chat-event-publish)
                (lambda (event)
                  (push event published)
                  (list :decision 'observe))))
       (chat-tool-caller-build-system-prompt "Base."))
     (let ((event (seq-find (lambda (candidate)
                              (eq 'notes-index (chat-event-type candidate)))
                            published)))
       (should event)
       (should (equal (chat-session-id session)
                      (chat-event-session-id event)))
       (should (= 1 (plist-get (chat-event-payload event) :lines)))
       (should (= 1 (plist-get (chat-event-payload event) :total)))
       (should (= 0 (plist-get (chat-event-payload event) :elided))))
     (should (memq 'notes-index chat-event-lifecycle-types)))))

(ert-deftest chat-notes-a-corrupt-index-is-rebuilt-not-trusted ()
  "The index is a cache: nobody can read it, so it is built again."
  (chat-notes-test-with-store
   (chat-notes-create "build" "A note" "Body.\n")
   (chat-notes-index-rebuild)
   (with-temp-file (chat-notes-index-path)
     (insert "{ not json"))
   (let ((document (chat-notes-index)))
     (should (= 1 (length (alist-get 'notes document)))))
   (should (string-match-p "build/a-note" (chat-notes-prompt-index)))))

(provide 'test-chat-notes)
;;; test-chat-notes.el ends here
