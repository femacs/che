;;; test-che-notes.el --- Tests for che-notes -*- lexical-binding: t; -*-

(require 'ert)
(require 'test-helper)
(require 'che-notes)
(require 'che-memory)
(require 'che-event)
(require 'che-tool-forge)
(require 'che-tool-caller)

(defmacro che-notes-test-with-store (&rest body)
  "Run BODY with an isolated notes directory and memory store."
  `(che-test-with-temp-dir
    (let ((che-notes-directory (expand-file-name "notes/" temp-dir))
          (che-memory-directory (expand-file-name "memory/" temp-dir))
          (che-memory-file (expand-file-name "memory.md" temp-dir)))
      ,@body)))

(defun che-notes-test--file-text (path)
  "Return PATH's bytes as text."
  (with-temp-buffer
    (insert-file-contents path)
    (buffer-string)))

(ert-deftest che-notes-store-keeps-only-the-two-contracted-shapes ()
  "The store holds note files one level deep and one derived index."
  (che-notes-test-with-store
   (che-notes-create "build" "The build needs --release" "Body one.\n")
   (che-notes-index-rebuild)
   (let ((entries (directory-files-recursively che-notes-directory "" t)))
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

(ert-deftest che-notes-category-and-slug-rules-are-deterministic ()
  "Categories are structural keys and slugs come from the title once."
  (che-notes-test-with-store
   (should-error (che-notes-create "Build" "title" "body"))
   (should-error (che-notes-create "with space" "title" "body"))
   (should-error (che-notes-create "-leading" "title" "body"))
   (should-error (che-notes-create "" "title" "body"))
   (should-error (che-notes-create (make-string 33 ?a) "title" "body"))
   (let ((created (che-notes-create "build" "The Build Needs --release"
                                     "Body.\n")))
     (should (equal "the-build-needs-release"
                    (che-notes-note-slug created)))
     ;; A second note with the same title gets the next free name.
     (let ((second (che-notes-create "build" "The build needs --release"
                                      "Other.\n")))
       (should (equal "the-build-needs-release-2"
                      (che-notes-note-slug second))))
     ;; A title with nothing usable still names a file.
     (should (equal "note" (che-notes--slug "!!!"))))))

(ert-deftest che-notes-header-states-are-one-outcome-each ()
  "Valid, absent and invalid headers each resolve one way."
  (che-notes-test-with-store
   (che-notes-create "build" "Release build" "Keep it simple.\n"
                      :kind 'lesson :topics '("release" "build"))
   (let ((note (che-notes-get "build" "release-build")))
     (should (eq 'valid (che-notes-note-state note)))
     (should (eq 'lesson (che-notes-note-kind note)))
     (should (equal '("release" "build") (che-notes-note-topics note)))
     (should (che-notes-note-header note)))
   ;; A note without a header is still a note.
   (make-directory (expand-file-name "build" che-notes-directory) t)
   (with-temp-file (expand-file-name "build/handwritten.md"
                                     che-notes-directory)
     (insert "Handwritten title\n\nBody text.\n"))
   (let ((note (che-notes-get "build" "handwritten")))
     (should (eq 'absent (che-notes-note-state note)))
     (should (equal "Handwritten title" (che-notes-note-title note)))
     (should (eq 'note (che-notes-note-kind note))))
   ;; An invalid header is reported with its reason instead of repaired.
   (with-temp-file (expand-file-name "build/broken.md" che-notes-directory)
     (insert "<!-- che-note: {\"title\":\"Broken\",\"kind\":\"poem\"} -->\nBody\n"))
   (let ((note (che-notes-get "build" "broken")))
     (should (eq 'invalid (che-notes-note-state note)))
     (should (stringp (che-notes-note-error note)))
     (should (che-notes-note-body note)))))

(ert-deftest che-notes-invalid-headers-stay-out-of-the-prompt-index ()
  "A prompt index lists valid notes only; the others remain readable."
  (che-notes-test-with-store
   (che-notes-create "build" "Kept note" "Body.\n")
   (make-directory (expand-file-name "build" che-notes-directory) t)
   (with-temp-file (expand-file-name "build/broken.md" che-notes-directory)
     (insert "<!-- che-note: {not json} -->\nBody\n"))
   (let ((index (che-notes-prompt-index)))
     (should (string-match-p "Kept note" index))
     (should-not (string-match-p "broken" index)))
   (should (eq 'invalid (che-notes-note-state
                         (che-notes-get "build" "broken"))))
   (should (string-match-p "Body" (che-notes-read "build" "broken")))
   (let* ((document (che-notes-index-rebuild))
          (entry (seq-find (lambda (candidate)
                             (equal "broken"
                                    (cdr (assq 'slug candidate))))
                           (alist-get 'notes document))))
     (should (equal "invalid" (cdr (assq 'header entry))))
     (should (cdr (assq 'headerError entry))))))

(ert-deftest che-notes-invalid-header-names-the-field-set ()
  "An invalid header reports which fields a header must have."
  (che-notes-test-with-store
   (make-directory (expand-file-name "build" che-notes-directory) t)
   (with-temp-file (expand-file-name "build/short.md" che-notes-directory)
     (insert "<!-- che-note: {\"title\":\"Short\",\"kind\":\"note\"} -->\nBody\n"))
   (let ((note (che-notes-get "build" "short")))
     (should (eq 'invalid (che-notes-note-state note)))
     (should (string-match-p "required" (che-notes-note-error note)))
     (should (string-match-p "sources" (che-notes-note-error note))))))

(ert-deftest che-notes-search-order-is-category-then-time-then-slug ()
  "The order is fixed: category, then modification time, then slug."
  (che-notes-test-with-store
   (che-notes-create "build" "Older build note" "Body.\n")
   (che-notes-create "build" "Newer build note" "Body.\n")
   (che-notes-create "debug" "A debug note" "Body.\n")
   (let ((epoch (seconds-to-time 1700000000)))
     (set-file-times (expand-file-name "build/older-build-note.md"
                                       che-notes-directory)
                     (seconds-to-time 1600000000))
     (set-file-times (expand-file-name "build/newer-build-note.md"
                                       che-notes-directory)
                     (seconds-to-time 1700000000))
     (set-file-times (expand-file-name "debug/a-debug-note.md"
                                       che-notes-directory)
                     (seconds-to-time 1650000000))
     (ignore epoch))
   (should (equal '("build/newer-build-note" "build/older-build-note"
                    "debug/a-debug-note")
                  (mapcar (lambda (note)
                            (format "%s/%s"
                                    (che-notes-note-category note)
                                    (che-notes-note-slug note)))
                          (che-notes-search "note"))))))

(ert-deftest che-notes-index-rebuild-is-idempotent-and-inert ()
  "Rebuilding writes the same bytes and never touches a note."
  (che-notes-test-with-store
   (che-notes-create "build" "First note" "One.\n")
   (che-notes-create "debug" "Second note" "Two.\n")
   (che-notes-index-rebuild)
   (let* ((index (che-notes-index-path))
          (notes (che-notes--note-files))
          (index-before (che-notes-test--file-text index))
          (notes-before (mapcar #'che-notes-test--file-text notes)))
     (che-notes-index-rebuild)
     (should (equal index-before (che-notes-test--file-text index)))
     (should (equal notes-before
                    (mapcar #'che-notes-test--file-text
                            (che-notes--note-files)))))))

(ert-deftest che-notes-index-carries-no-timestamp ()
  "The index records files, not the moment it was built."
  (che-notes-test-with-store
   (che-notes-create "build" "A note" "Body.\n")
   (let* ((document (che-notes-index-rebuild))
          (entry (car (alist-get 'notes document))))
     (should (null (assq 'generatedAt document)))
     (should (null (assq 'updatedAt document)))
     (should (equal che-notes--required-index-entry-fields
                    (seq-take (mapcar #'car entry)
                              (length che-notes--required-index-entry-fields)))))))

(ert-deftest che-notes-search-narrows-by-index-then-by-body ()
  "Search matches indexed fields and bodies, with a fixed order and cap."
  (che-notes-test-with-store
   (che-notes-create "build" "Release flags" "Use --release.\n"
                      :topics '("release"))
   (che-notes-create "debug" "Breakpoints" "The release build is slower.\n")
   (che-notes-create "ops" "Deploys" "Nothing relevant.\n")
   (let ((by-topic (mapcar #'che-notes-note-slug
                           (che-notes-search "release"))))
     (should (member "release-flags" by-topic))
     (should (member "breakpoints" by-topic))
     (should-not (member "deploys" by-topic)))
   (should (= 1 (length (che-notes-search "release" 1))))
   ;; Case folding is ours to apply, because we are the ones comparing.
   (should (= (length (che-notes-search "RELEASE"))
              (length (che-notes-search "release"))))
   (should (equal (mapcar #'che-notes-note-slug (che-notes-search "note"))
                  (mapcar #'che-notes-note-slug (che-notes-search "note"))))))

(ert-deftest che-notes-backlinks-are-derived-from-wikilinks ()
  "A link in a body produces a backlink without being declared anywhere."
  (che-notes-test-with-store
   (che-notes-create "know" "Ownership" "Ownership is a concept.\n")
   (che-notes-create "know" "Borrowing"
                      "Borrowing relates to [[ownership]].\n")
   (let* ((document (che-notes-index-rebuild))
          (entry (seq-find (lambda (candidate)
                             (equal "ownership" (cdr (assq 'slug candidate))))
                           (alist-get 'notes document))))
     (should (equal '("know/borrowing.md")
                    (cdr (assq 'backlinks entry)))))))

(ert-deftest che-notes-writes-refuse-without-partial-effect ()
  "Capacity, secrets and bad references are refused before anything is written."
  (che-notes-test-with-store
   (che-notes-create "build" "Safe note" "Body.\n")
   (let ((path (expand-file-name "build/safe-note.md" che-notes-directory))
         (before (che-notes-test--file-text
                  (expand-file-name "build/safe-note.md" che-notes-directory))))
     (let ((che-notes-note-max-chars 20))
       (should-error (che-notes-append "build" "safe-note" (make-string 40 ?x))))
     (should-error (che-notes-append "build" "safe-note"
                                      "api_key=abcdefghijklmnop"))
     (should-error (che-notes-replace "build" "safe-note"
                                       "token=abcdefghijklmnop"))
     (should (equal before (che-notes-test--file-text path))))
   (should-error (che-notes-append "build" "no-such-note" "text"))
   (should-error (che-notes-replace "build" "no-such-note" "text"))
   (should-error (che-notes-create "build" "Bad" "body"
                                    :sources '("nonsense:thing")))
   (should-error (che-notes-create "build" "Bad kind" "body" :kind 'poem))
   (should-error (che-notes-create "build" "Too many topics" "body"
                                    :topics (number-sequence 1 13)))))

(ert-deftest che-notes-append-keeps-existing-lines ()
  "Appending adds a section and rewrites nothing above it.

What must not change is the content and the creation time, not the raw first
byte: the header's `updated` field is expected to move, and asserting on the
header line would make this test depend on whether the two writes happened to
land in the same second."
  (che-notes-test-with-store
   (che-notes-create "build" "Growing note" "First section.\n")
   (let* ((path (expand-file-name "build/growing-note.md" che-notes-directory))
          (created (che-notes-note-created
                    (che-notes-get "build" "growing-note")))
          (note (che-notes-append "build" "growing-note" "Second section.\n"))
          (after (che-notes-test--file-text path))
          (reread (che-notes-get "build" "growing-note")))
     (should (equal created (che-notes-note-created reread)))
     (should (equal (che-notes-note-body note)
                    (che-notes-note-body reread)))
     (should (string-match-p "First section." after))
     (should (string-match-p "Second section." after))
     (should (< (string-match "First section." after)
                (string-match "Second section." after))))))

(ert-deftest che-notes-absorb-archives-memory-and-records-the-source ()
  "Merging memory into a note moves the detail and keeps the record."
  (che-notes-test-with-store
   (che-notes-create "build" "Release notes" "Detail lives here.\n")
   (let ((item (che-memory-add "The build needs --release." :id "release")))
     (let ((note (che-notes-absorb "build" "release-notes"
                                    (list (che-memory-item-id item)))))
       (should (member (format "memory:%s" (che-memory-item-id item))
                       (che-notes-note-sources note)))
       (should (eq 'archived
                   (che-memory-item-status
                    (che-memory-get (che-memory-item-id item)))))))
   (should-error (che-notes-absorb "build" "no-such-note" '("a")))))

(ert-deftest che-notes-prompt-index-is-bounded-and-body-free ()
  "Only a bounded index reaches a prompt, never a body."
  (che-notes-test-with-store
   (dotimes (n 5)
     (che-notes-create "build" (format "Note %d" n)
                        (format "Secret body %d.\n" n)))
   (let ((che-notes-index-max-lines 2))
     (let ((index (che-notes-prompt-index)))
       (should (string-match-p "3 further notes are not listed here" index))
       (should (= 2 (length (seq-filter (lambda (line)
                                          (string-prefix-p "- " line))
                                        (split-string index "\n")))))
       (should-not (string-match-p "Secret body" index))))
   (let* ((che-notes-index-max-chars 60)
          (index (che-notes-prompt-index)))
     (should (<= (length index) 200)))))

;; ------------------------------------------------------------------
;; Tools
;; ------------------------------------------------------------------

(ert-deftest che-notes-tools-are-registered-with-their-effects ()
  "The four note tools exist and declare what they do."
  (che-notes-register-tools)
  (dolist (id '(note_read note_write note_search note_list))
    (let ((tool (che-tool-forge-get id)))
      (should tool)
      (should (eq 'notes (che-forged-tool-owner tool)))
      (should (che-forged-tool-is-active tool))))
  (should (equal '(read)
                 (che-forged-tool-effects (che-tool-forge-get 'note_read))))
  (should (equal '(write)
                 (che-forged-tool-effects (che-tool-forge-get 'note_write)))))

(ert-deftest che-notes-tools-create-read-list-and-search ()
  "The tool surface writes, reads back, lists and searches."
  (che-notes-test-with-store
   (should (string-match-p
            "Created note build/release-flags"
            (che-notes-tool-write "build" "Release flags" "Use --release.\n"
                                   nil nil "lesson" "release, build")))
   (should (string-match-p "use --release"
                           (downcase (che-notes-tool-read
                                      "build" "release-flags"))))
   (should (string-match-p "lesson" (che-notes-tool-read
                                     "build" "release-flags")))
   (should (string-match-p "build/release-flags"
                           (che-notes-tool-list)))
   (should (string-match-p "build/release-flags"
                           (che-notes-tool-list "build")))
   (should (string-match-p "No notes yet"
                           (che-notes-tool-list "nothing")))
   (should (string-match-p "build/release-flags"
                           (che-notes-tool-search "release")))
   (should (string-match-p "No note matches"
                           (che-notes-tool-search "unrelated")))
   (should (string-match-p
            "Appended to note build/release-flags"
            (che-notes-tool-write "build" "Release flags" "More.\n"
                                   "append")))
   (should (string-match-p
            "Replaced note build/release-flags"
            (che-notes-tool-write "build" "Release flags" "Rewritten.\n"
                                   "replace")))
   (should (string-match-p "Rewritten"
                           (che-notes-tool-read "build" "release-flags")))))

(ert-deftest che-notes-tools-refuse-what-the-store-refuses ()
  "A tool call cannot write past the store's rules."
  (che-notes-test-with-store
   (should-error (che-notes-tool-write "" "Title" "body"))
   (should-error (che-notes-tool-write "Build" "Title" "body"))
   (should-error (che-notes-tool-write "build" "Title" "api_key=abcdefghijklmnop"))
   (should-error (che-notes-tool-write "build" "Title" "body" "nonsense"))
   (should-error (che-notes-tool-write "build" "Title" "body" nil nil "poem"))
   (should-error (che-notes-tool-read "build" "no-such-note"))
   (should-not (file-exists-p (che-notes-index-path)))))

;; ------------------------------------------------------------------
;; Command
;; ------------------------------------------------------------------

(ert-deftest che-notes-command-dispatches-subcommands ()
  "The command lists, reads, searches and refuses unknown subcommands."
  (che-notes-test-with-store
   (let (reported)
     (cl-letf (((symbol-function 'che-notes--report)
                (lambda (format-string &rest args)
                  (setq reported (apply #'format format-string args)))))
       (che-notes-create "build" "A note worth keeping" "Body.\n")
       (che-notes-dispatch "list")
       (should (string-match-p "build/a-note-worth-keeping" reported))
       (che-notes-dispatch "read build/a-note-worth-keeping")
       (should (string-match-p "Body." reported))
       (che-notes-dispatch "search note")
       (should (string-match-p "a-note-worth-keeping" reported))
       (che-notes-dispatch "index rebuild")
       (should (string-match-p "1 entries indexed" reported))
       (che-notes-dispatch "ingest some-source")
       (should (string-match-p "some-source" reported))
       (che-notes-dispatch "列表")
       (should (string-match-p "build/a-note-worth-keeping" reported))
       (che-notes-dispatch "nonsense")
       (should (string-match-p "No /notes subcommand" reported))
       (che-notes-dispatch "")
       (should (string-match-p "Usage: /notes" reported))
       (should-error (che-notes-dispatch "index nonsense"))
       (should-error (che-notes-dispatch "read without-a-slash"))))))

;; ------------------------------------------------------------------
;; Prompt wiring
;; ------------------------------------------------------------------

(ert-deftest che-notes-index-report-counts-lines-and-elisions ()
  "The report explains the index without anyone reading it."
  (che-notes-test-with-store
   (dotimes (n 4)
     (che-notes-create "build" (format "Note %d" n) (format "Body %d.\n" n)))
   (make-directory (expand-file-name "build" che-notes-directory) t)
   (with-temp-file (expand-file-name "build/broken.md" che-notes-directory)
     (insert "<!-- che-note: {oops} -->\nBody\n"))
   (let ((che-notes-index-max-lines 2))
     (let ((report (che-notes-index-report)))
       (should (= 2 (plist-get report :lines)))
       (should (= 4 (plist-get report :total)))
       (should (= 2 (plist-get report :elided)))
       (should (= 1 (plist-get report :invalid)))
       (should (string-match-p "Notes (4" (plist-get report :text)))))))

(ert-deftest che-notes-index-reaches-the-prompt-and-the-budget ()
  "The index is its own prompt block and its own measured category."
  (che-notes-test-with-store
   (che-notes-create "build" "Release flags" "Use --release.\n")
   (let* ((che-tool-caller-current-session nil)
          (prompt (che-tool-caller-build-system-prompt "Base.")))
     (should (string-match-p "Notes (1, index only" prompt))
     (should (string-match-p "build/release-flags" prompt))
     (should-not (string-match-p "Use --release." prompt)))
   (let ((measured (che-context-budget-measurements nil)))
     (should (assq 'notes-index measured))
     (should (> (cdr (assq 'notes-index measured)) 0)))))

(ert-deftest che-notes-index-decision-is-recorded-on-the-wire ()
  "Building a prompt publishes what the notes index did."
  (che-notes-test-with-store
   (let* ((session (che-session-create "notes-wire"))
          (che-tool-caller-current-session session)
          (published nil))
     (che-notes-create "build" "Release flags" "Use --release.\n")
     (cl-letf (((symbol-function 'che-event-publish)
                (lambda (event &optional _session)
                  (push event published)
                  (list :decision 'observe))))
       (che-tool-caller-build-system-prompt "Base."))
     (let ((event (seq-find (lambda (candidate)
                              (eq 'notes-index (che-event-type candidate)))
                            published)))
       (should event)
       (should (equal (che-session-id session)
                      (che-event-session-id event)))
       (should (= 1 (plist-get (che-event-payload event) :lines)))
       (should (= 1 (plist-get (che-event-payload event) :total)))
       (should (= 0 (plist-get (che-event-payload event) :elided))))
     (should (memq 'notes-index che-event-lifecycle-types)))))

(ert-deftest che-notes-a-corrupt-index-is-rebuilt-not-trusted ()
  "The index is a cache: nobody can read it, so it is built again."
  (che-notes-test-with-store
   (che-notes-create "build" "A note" "Body.\n")
   (che-notes-index-rebuild)
   (with-temp-file (che-notes-index-path)
     (insert "{ not json"))
   (let ((document (che-notes-index)))
     (should (= 1 (length (alist-get 'notes document)))))
   (should (string-match-p "build/a-note" (che-notes-prompt-index)))))

(provide 'test-che-notes)
;;; test-che-notes.el ends here
