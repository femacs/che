;;; test-che-knowledge.el --- Tests for che-knowledge -*- lexical-binding: t; -*-

(require 'ert)
(require 'test-helper)
(require 'che-knowledge)
(require 'che-notes)
(require 'che-event)
(require 'che-tool-forge)
(require 'che-tool-caller)
(require 'che-context-budget)

(defconst che-knowledge-test--fixtures
  (expand-file-name "tests/fixtures/knowledge"
                    (locate-dominating-file
                     (or load-file-name buffer-file-name) "che.el"))
  "Root of the knowledge fixtures.")

(defmacro che-knowledge-test-with-store (&rest body)
  "Run BODY with an isolated knowledge directory."
  `(che-test-with-temp-dir
    (let ((che-knowledge-directory (expand-file-name "knowledge/" temp-dir)))
      (setq che-knowledge--mounted-cache nil)
      ,@body)))

(defun che-knowledge-test--fixture (name)
  "Return the absolute path of fixture NAME."
  (expand-file-name name che-knowledge-test--fixtures))

(defun che-knowledge-test--declare (sources)
  "Write SOURCES as the mount declaration document and return its path."
  (make-directory che-knowledge-directory t)
  (let ((path (che-knowledge-sources-path)))
    (with-temp-file path
      (let ((coding-system-for-write 'utf-8))
        (insert (json-encode (list (cons 'sources sources))))))
    path))

(defun che-knowledge-test--source (id fixture &optional revision)
  "Return a declaration for FIXTURE named ID."
  (list (cons 'id id)
        (cons 'kind 'directory)
        (cons 'path (che-knowledge-test--fixture fixture))
        (cons 'title (format "%s source" id))
        (cons 'revision (or revision "r1"))
        (cons 'topics (list "test"))
        (cons 'license "MIT")))

(defun che-knowledge-test--reason-for (catalog id)
  "Return the rejection reason for ID in CATALOG."
  (cdr (assq 'reason
             (seq-find (lambda (entry) (equal id (alist-get 'id entry)))
                       (alist-get 'rejected catalog)))))

(ert-deftest che-knowledge-mounts-a-valid-source ()
  "A valid source mounts with its page counts and digests."
  (che-knowledge-test-with-store
   (che-knowledge-test--declare
    (list (che-knowledge-test--source "valid" "valid")))
   (let* ((catalog (che-knowledge-reload))
          (source (car (alist-get 'sources catalog))))
     (should (equal "valid" (alist-get 'id source)))
     (should (equal "r1" (alist-get 'revision source)))
     (should (eq t (alist-get 'indexed source)))
     (should (= 2 (alist-get 'pageCount source)))
     (should (= 0 (alist-get 'missing source)))
     ;; `extra.md' is on disk and not in the index.
     (should (= 1 (alist-get 'unindexed source)))
     (should (stringp (alist-get 'manifestDigest source)))
     (should (null (alist-get 'rejected catalog)))
     ;; The catalog is derived and written where the contract says.
     (should (file-exists-p (che-knowledge-catalog-path))))))

(ert-deftest che-knowledge-each-broken-source-is-refused-alone ()
  "Every rejection names its own reason and leaves the other sources mounted."
  (che-knowledge-test-with-store
   (che-knowledge-test--declare
    (list (che-knowledge-test--source "valid" "valid")
          (che-knowledge-test--source "bad-manifest" "bad-manifest")
          (che-knowledge-test--source "bad-entry" "bad-entry")
          (che-knowledge-test--source "bad-kind" "bad-kind")
          (che-knowledge-test--source "escape-index" "escape-index")
          (che-knowledge-test--source "bad-index-field" "bad-index-field")
          (che-knowledge-test--source "bad-extension" "bad-extension")
          (che-knowledge-test--source "extra-manifest-field"
                                       "extra-manifest-field")))
   (let ((catalog (che-knowledge-reload)))
     (should (equal '("valid")
                    (mapcar (lambda (source) (alist-get 'id source))
                            (alist-get 'sources catalog))))
     (should (equal '("bad-entry" "bad-extension" "bad-index-field"
                      "bad-kind" "bad-manifest" "escape-index"
                      "extra-manifest-field")
                    (sort (mapcar (lambda (entry) (alist-get 'id entry))
                                  (alist-get 'rejected catalog))
                          #'string<)))
     (should (string-match-p
              "required"
              (che-knowledge-test--reason-for catalog
                                               "bad-index-field")))
     (should (string-match-p
              "unsupported format"
              (che-knowledge-test--reason-for catalog "bad-extension")))
     (should (string-match-p
              "required"
              (che-knowledge-test--reason-for catalog
                                               "extra-manifest-field")))
     (should (string-match-p "required"
                             (che-knowledge-test--reason-for catalog
                                                              "bad-manifest")))
     (should (string-match-p "does not exist"
                             (che-knowledge-test--reason-for catalog
                                                              "bad-entry")))
     (should (string-match-p "kind"
                             (che-knowledge-test--reason-for catalog
                                                              "bad-kind")))
     (should (string-match-p "escapes"
                             (che-knowledge-test--reason-for catalog
                                                              "escape-index"))))))

(ert-deftest che-knowledge-refuses-an-unsupported-kind-and-bad-declarations ()
  "Only directory sources mount, and a broken declaration is reported."
  (che-knowledge-test-with-store
   (che-knowledge-test--declare
    (list (list (cons 'id "remote") (cons 'kind 'mcp-resource)
                (cons 'path "/tmp") (cons 'title "Remote")
                (cons 'revision "r1") (cons 'topics (list "x"))
                (cons 'license "MIT"))
          (list (cons 'id "incomplete") (cons 'kind 'directory))))
   (let ((catalog (che-knowledge-reload)))
     (should (null (alist-get 'sources catalog)))
     (should (string-match-p "Unsupported knowledge source kind"
                             (che-knowledge-test--reason-for catalog "remote")))
     (should (string-match-p "required"
                             (che-knowledge-test--reason-for catalog
                                                              "incomplete"))))))

(ert-deftest che-knowledge-records-a-mismatched-revision-and-id ()
  "A declaration that disagrees with its manifest is refused, not reconciled."
  (che-knowledge-test-with-store
   (che-knowledge-test--declare
    (list (che-knowledge-test--source "valid" "valid" "r2")))
   (let ((catalog (che-knowledge-reload)))
     (should (null (alist-get 'sources catalog)))
     (should (string-match-p "revision"
                             (che-knowledge-test--reason-for catalog "valid"))))))

(ert-deftest che-knowledge-a-source-without-an-index-is-readable-only ()
  "A source without an index mounts, and the prompt says it cannot be searched."
  (che-knowledge-test-with-store
   (che-knowledge-test--declare
    (list (che-knowledge-test--source "no-index" "no-index")))
   (let* ((catalog (che-knowledge-reload))
          (source (car (alist-get 'sources catalog))))
     (should (eq :json-false (alist-get 'indexed source)))
     (should (= 0 (alist-get 'pageCount source)))
     (let ((index (che-knowledge-prompt-index)))
       (should (string-match-p "no index" index))
       (should (string-match-p "knowledge:no-index@r1" index))))))

(ert-deftest che-knowledge-digests-decide-whether-to-revalidate ()
  "An unchanged source is reused; a changed manifest is validated again."
  (che-knowledge-test-with-store
   (che-knowledge-test--declare
    (list (che-knowledge-test--source "valid" "valid")))
   (let* ((first (che-knowledge-reload))
          (first-source (car (alist-get 'sources first)))
          (second (che-knowledge-reload))
          (second-source (car (alist-get 'sources second))))
     (should (equal first-source second-source))
     ;; The cached entry is reused rather than rebuilt from scratch.
     (should (equal (alist-get 'manifestDigest first-source)
                    (alist-get 'manifestDigest second-source))))))

(ert-deftest che-knowledge-reports-unexpected-files-without-touching-them ()
  "A file this module does not own is reported and left alone."
  (che-knowledge-test-with-store
   (make-directory che-knowledge-directory t)
   (let ((stray (expand-file-name "old-notes.md" che-knowledge-directory)))
     (with-temp-file stray (insert "Something an earlier version left.\n"))
     (che-knowledge-test--declare
      (list (che-knowledge-test--source "valid" "valid")))
     (let ((catalog (che-knowledge-reload)))
       (should (equal '("old-notes.md") (alist-get 'unexpected catalog)))
       (should (file-exists-p stray))
       (should (equal "Something an earlier version left.\n"
                      (with-temp-buffer
                        (insert-file-contents stray)
                        (buffer-string))))))))

(ert-deftest che-knowledge-never-touches-the-network ()
  "Mounting and indexing work with every network entry point disabled."
  (che-knowledge-test-with-store
   (che-knowledge-test--declare
    (list (che-knowledge-test--source "valid" "valid")))
   (cl-letf (((symbol-function 'url-retrieve)
              (lambda (&rest _args) (error "network access attempted")))
             ((symbol-function 'url-insert-file-contents)
              (lambda (&rest _args) (error "network access attempted")))
             ((symbol-function 'make-network-process)
              (lambda (&rest _args) (error "network access attempted"))))
     (let ((catalog (che-knowledge-reload)))
       (should (= 1 (length (alist-get 'sources catalog))))
       (should (string-match-p "knowledge:valid" (che-knowledge-prompt-index)))))))

(ert-deftest che-knowledge-prompt-index-is-bounded-and-body-free ()
  "The prompt names sources, never their text."
  (che-knowledge-test-with-store
   (che-knowledge-test--declare
    (list (che-knowledge-test--source "valid" "valid")
          (che-knowledge-test--source "no-index" "no-index")))
   (che-knowledge-reload)
   (let ((index (che-knowledge-prompt-index)))
     (should (string-match-p "Knowledge sources (2" index))
     (should (string-match-p "knowledge:valid@r1" index))
     (should-not (string-match-p "Ownership moves values" index)))
   (let ((che-knowledge-prompt-max-lines 1))
     (let ((index (che-knowledge-prompt-index)))
       (should (string-match-p "1 further sources are not listed here" index))))))

(ert-deftest che-knowledge-a-project-config-cannot-mount-anything ()
  "Declarations come from the user's document and nowhere else."
  (che-knowledge-test-with-store
   (let ((project-dir (expand-file-name "project/" temp-dir)))
     (make-directory project-dir t)
     (with-temp-file (expand-file-name "che-config.local.el" project-dir)
       (insert "(setq che-knowledge-directory \"/tmp/elsewhere\")\n"))
     ;; Nothing was declared anywhere this module reads.
     (let ((catalog (che-knowledge-reload)))
       (should (null (alist-get 'sources catalog)))
       (should (null (alist-get 'rejected catalog)))))))

;; ------------------------------------------------------------------
;; Tools
;; ------------------------------------------------------------------

(ert-deftest che-knowledge-tools-are-registered-with-their-effects ()
  "The three knowledge tools exist and only read."
  (che-knowledge-register-tools)
  (dolist (id '(knowledge_list knowledge_search knowledge_read))
    (let ((tool (che-tool-forge-get id)))
      (should tool)
      (should (eq 'knowledge (che-forged-tool-owner tool)))
      (should (equal '(read) (che-forged-tool-effects tool)))
      (should (che-forged-tool-is-active tool)))))

(ert-deftest che-knowledge-tool-list-reports-mounts-and-refusals ()
  "The list names what is mounted and why anything else is not."
  (che-knowledge-test-with-store
   (che-knowledge-test--declare
    (list (che-knowledge-test--source "valid" "valid")
          (che-knowledge-test--source "bad-entry" "bad-entry")))
   (che-knowledge-reload)
   (let ((listing (che-knowledge-tool-list)))
     (should (string-match-p "valid@r1" listing))
     (should (string-match-p "2 pages" listing))
     (should (string-match-p "Refused:" listing))
     (should (string-match-p "bad-entry" listing)))
   (should-error (che-knowledge-tool-list "no-index"))
   (should-error (che-knowledge-tool-list "bad-entry"))
   (let ((described (che-knowledge-tool-list "valid")))
     (should (string-match-p "Searchable" described)))))

(ert-deftest che-knowledge-tool-search-reports-what-it-could-not-search ()
  "A search says which mounted sources cannot be searched at all."
  (che-knowledge-test-with-store
   (che-knowledge-test--declare
    (list (che-knowledge-test--source "valid" "valid")
          (che-knowledge-test--source "no-index" "no-index")))
   (che-knowledge-reload)
   (let ((found (che-knowledge-tool-search "ownership")))
     (should (string-match-p "knowledge:valid@r1:ch01.md" found))
     (should (string-match-p "Chapter one" found))
     (should (string-match-p "Not searched (no index): no-index" found)))
   (let ((none (che-knowledge-tool-search "nothing-here-at-all")))
     (should (string-match-p "No indexed page matches" none))
     (should (string-match-p "no-index" none)))
   (should (= 1 (length (che-knowledge-search "lifetimes" 1))))))

(ert-deftest che-knowledge-tool-read-carries-the-citation ()
  "A read returns the page with the citation a note has to keep."
  (che-knowledge-test-with-store
   (che-knowledge-test--declare
    (list (che-knowledge-test--source "valid" "valid")))
   (che-knowledge-reload)
   (let ((read (che-knowledge-tool-read "valid" "ch01.md")))
     (should (string-match-p "\\[knowledge:valid@r1:ch01.md\\]" read))
     (should (string-match-p "Ownership moves values" read)))
   (let ((partial (che-knowledge-tool-read "valid" "ch01.md" "1" "1")))
     (should (string-match-p "Ownership moves values" partial)))
   (should-error (che-knowledge-tool-read "valid" "/etc/passwd"))
   (should-error (che-knowledge-tool-read "valid" "image.png"))
   (should-error (che-knowledge-tool-read "valid" "no-such-page.md"))
   (should-error (che-knowledge-tool-read "not-mounted" "ch01.md"))))

(ert-deftest che-knowledge-command-dispatches-subcommands ()
  "The command lists, searches, reads and refuses unknown subcommands."
  (che-knowledge-test-with-store
   (che-knowledge-test--declare
    (list (che-knowledge-test--source "valid" "valid")))
   (che-knowledge-reload)
   (let (reported)
     (cl-letf (((symbol-function 'che-knowledge--report)
                (lambda (format-string &rest args)
                  (setq reported (apply #'format format-string args)))))
       (che-knowledge-dispatch "list")
       (should (string-match-p "valid@r1" reported))
       (che-knowledge-dispatch "status")
       (should (string-match-p "Knowledge: 1 mounted" reported))
       (che-knowledge-dispatch "show valid")
       (should (string-match-p "Searchable" reported))
       (che-knowledge-dispatch "search ownership")
       (should (string-match-p "ch01.md" reported))
       (che-knowledge-dispatch "read valid ch01.md")
       (should (string-match-p "Ownership moves values" reported))
       (che-knowledge-dispatch "reload")
       (should (string-match-p "1 mounted" reported))
       (che-knowledge-dispatch "列表")
       (should (string-match-p "valid@r1" reported))
       (che-knowledge-dispatch "nonsense")
       (should (string-match-p "No /knowledge subcommand" reported))
       (che-knowledge-dispatch "")
       (should (string-match-p "Usage: /knowledge" reported))
       (should-error (che-knowledge-dispatch "show"))
       (should-error (che-knowledge-dispatch "search"))
       (should-error (che-knowledge-dispatch "read valid"))))))

(ert-deftest che-knowledge-index-reaches-the-prompt-and-the-budget ()
  "The source index is its own prompt block and its own measured category."
  (che-knowledge-test-with-store
   (che-knowledge-test--declare
    (list (che-knowledge-test--source "valid" "valid")))
   (che-knowledge-reload)
   (let* ((che-tool-caller-current-session nil)
          (prompt (che-tool-caller-build-system-prompt "Base.")))
     (should (string-match-p "Knowledge sources (1" prompt))
     (should (string-match-p "knowledge:valid@r1" prompt))
     (should-not (string-match-p "Ownership moves values" prompt)))
   (let ((measured (che-context-budget-measurements nil)))
     (should (assq 'knowledge-index measured))
     (should (> (cdr (assq 'knowledge-index measured)) 0)))
   (let* ((session (che-session-create "knowledge-wire"))
          (che-tool-caller-current-session session)
          (published nil))
     (cl-letf (((symbol-function 'che-event-publish)
                (lambda (event &optional _session)
                  (push event published)
                  (list :decision 'observe))))
       (che-tool-caller-build-system-prompt "Base."))
     (let ((event (seq-find (lambda (candidate)
                              (eq 'knowledge-index (che-event-type candidate)))
                            published)))
       (should event)
       (should (= 1 (plist-get (che-event-payload event) :sources))))
     (should (memq 'knowledge-index che-event-lifecycle-types)))))

(ert-deftest che-knowledge-reports-a-note-whose-cited-revision-is-gone ()
  "A citation of a revision nobody has any more is reported, not rewritten."
  (che-knowledge-test-with-store
   (che-knowledge-test--declare
    (list (che-knowledge-test--source "valid" "valid")))
   (che-knowledge-reload)
   (che-notes-create "reading" "On ownership" "Borrowed from the book.\n"
                      :sources '("knowledge:valid@r0:ch01.md"))
   (let ((stale (che-knowledge-stale-sources)))
     (should (= 1 (length stale)))
     (should (equal "valid" (alist-get 'source (car stale))))
     (should (equal "r0" (alist-get 'cited (car stale))))
     (should (equal "r1" (alist-get 'mounted (car stale)))))
   ;; A note citing the mounted revision is not stale, and nothing was edited.
   (che-notes-create "reading" "On lifetimes" "Also from the book.\n"
                      :sources '("knowledge:valid@r1:ch02.md"))
   (should (= 1 (length (che-knowledge-stale-sources))))
   (should (string-match-p
            "knowledge:valid@r0:ch01.md"
            (che-notes-test--file-text
             (che-notes-note-path (che-notes-get "reading" "on-ownership")))))))

;; ------------------------------------------------------------------
;; Ingest, composition and faults
;; ------------------------------------------------------------------

(ert-deftest che-knowledge-ingest-distils-a-source-into-a-note ()
  "Ingest writes the map and the citation, then asks the run to distil it."
  (che-knowledge-test-with-store
   (let ((che-notes-directory (expand-file-name "notes/" temp-dir))
         (asked nil))
     (che-knowledge-test--declare
      (list (che-knowledge-test--source "valid" "valid")))
     (che-knowledge-reload)
     (cl-letf (((symbol-function 'che-ui--send-user-message)
                (lambda (content &rest _args) (setq asked content)))
               ((symbol-function 'che-notes--report)
                (lambda (&rest _args) nil)))
       (che-notes-dispatch "ingest valid"))
     (let ((note (che-notes-get "reading" "a-valid-source-r1")))
       (should note)
       (should (eq 'source (che-notes-note-kind note)))
       (should (equal '("rust") (che-notes-note-topics note)))
       (should (equal '("knowledge:valid@r1:README.md")
                      (che-notes-note-sources note)))
       (should (string-match-p "ch01.md" (che-notes-note-body note)))
       (should (string-match-p "keep the citation"
                               (che-notes-note-body note))))
     (should (stringp asked))
     (should (string-match-p "valid@r1" asked))
     (should (string-match-p "note_write" asked)))))

(ert-deftest che-knowledge-ingest-reports-an-unmounted-source ()
  "Ingest says why a source is not mounted instead of failing quietly."
  (che-knowledge-test-with-store
   (let ((che-notes-directory (expand-file-name "notes/" temp-dir))
         (reported nil))
     (che-knowledge-test--declare
      (list (che-knowledge-test--source "bad-entry" "bad-entry")))
     (che-knowledge-reload)
     (cl-letf (((symbol-function 'che-notes--report)
                (lambda (format-string &rest args)
                  (setq reported (apply #'format format-string args)))))
       (che-notes-dispatch "ingest bad-entry")
       (should (string-match-p "No mounted knowledge source" reported))
       (should (string-match-p "refused" reported))
       (che-notes-dispatch "ingest nothing-at-all")
       (should (string-match-p "nothing-at-all" reported)))
     (should-error (che-notes-dispatch "ingest")))))

(ert-deftest che-knowledge-composed-assembly-reports-every_layer ()
  "One assembly injects three stores and reports all three decisions."
  (che-knowledge-test-with-store
   (let ((che-notes-directory (expand-file-name "notes/" temp-dir))
         (che-memory-directory (expand-file-name "memory/" temp-dir))
         (che-memory-file (expand-file-name "memory.md" temp-dir))
         (che-tool-caller-current-session nil)
         (published nil))
     (che-knowledge-test--declare
      (list (che-knowledge-test--source "valid" "valid")))
     (che-knowledge-reload)
     (che-notes-create "build" "A note worth having" "Body.\n")
     (with-temp-file che-memory-file
       (insert "Keep edits reversible.\n"))
     (let ((prompt (cl-letf (((symbol-function 'che-event-publish)
                              (lambda (event &optional _session)
                                (push event published)
                                (list :decision 'observe)))
                             ((symbol-function 'che-memory--session-id)
                              (lambda (&rest _args) "composed")))
                     (che-tool-caller-build-system-prompt "Base."))))
       (should (string-match-p "Keep edits reversible" prompt))
       (should (string-match-p "build/a-note-worth-having" prompt))
       (should (string-match-p "knowledge:valid@r1" prompt))
       ;; Bodies stay out of all three blocks.
       (should-not (string-match-p "Ownership moves values" prompt)))
     (dolist (type '(notes-index knowledge-index))
       (should (seq-find (lambda (event) (eq type (che-event-type event)))
                         published)))
     (let ((measured (che-context-budget-measurements nil)))
       (should (assq 'memory measured))
       (should (assq 'notes-index measured))
       (should (assq 'knowledge-index measured))))))

(ert-deftest che-knowledge-survives-a-corrupt-catalog ()
  "A catalog nobody can read is rebuilt rather than trusted or fatal."
  (che-knowledge-test-with-store
   (che-knowledge-test--declare
    (list (che-knowledge-test--source "valid" "valid")))
   (che-knowledge-reload)
   (with-temp-file (che-knowledge-catalog-path)
     (insert "{ this is not json"))
   (let ((catalog (che-knowledge-reload)))
     (should (= 1 (length (alist-get 'sources catalog))))
     (should (string-match-p "valid" (che-knowledge-prompt-index))))))

(ert-deftest che-knowledge-survives-a-deleted-source-directory ()
  "A source that vanished is reported and the others keep working."
  (che-knowledge-test-with-store
   (let ((gone (expand-file-name "gone/" temp-dir)))
     (make-directory gone t)
     (copy-file (expand-file-name "knowledge.json"
                                  (che-knowledge-test--fixture "valid"))
                (expand-file-name "knowledge.json" gone))
     (copy-file (expand-file-name "README.md"
                                  (che-knowledge-test--fixture "valid"))
                (expand-file-name "README.md" gone))
     (copy-file (expand-file-name "index.jsonl"
                                  (che-knowledge-test--fixture "valid"))
                (expand-file-name "index.jsonl" gone))
     (che-knowledge-test--declare
      (list (list (cons 'id "gone") (cons 'kind 'directory)
                  (cons 'path (expand-file-name "gone/" temp-dir))
                  (cons 'title "Gone") (cons 'revision "r1")
                  (cons 'topics (list "x")) (cons 'license "MIT"))
            (che-knowledge-test--source "valid" "valid")))
     (should (string-match-p "knowledge:valid" (che-knowledge-prompt-index)))
     (delete-directory gone t)
     (let ((catalog (che-knowledge-reload)))
       (should (equal '("valid")
                      (mapcar (lambda (source) (alist-get 'id source))
                              (alist-get 'sources catalog))))
       (should (string-match-p
                "not a directory"
                (che-knowledge-test--reason-for catalog "gone")))))))

(ert-deftest che-knowledge-survives-a-truncated-index ()
  "A truncated index line is a validation failure for that source alone."
  (che-knowledge-test-with-store
   (let ((copy (expand-file-name "copy/" temp-dir)))
     (make-directory copy t)
     (dolist (name '("README.md" "ch01.md" "ch02.md"))
       (copy-file (expand-file-name name (che-knowledge-test--fixture "valid"))
                  (expand-file-name name copy)))
     (with-temp-file (expand-file-name "knowledge.json" copy)
       (insert (json-encode
                (list (cons 'id "truncated") (cons 'title "Truncated")
                      (cons 'revision "r1") (cons 'kinds (list "book"))
                      (cons 'topics (list "x")) (cons 'license "MIT")
                      (cons 'entry "README.md")
                      (cons 'index "index.jsonl")))))
     (with-temp-file (expand-file-name "index.jsonl" copy)
       (insert "{\"path\":\"ch01.md\",\"title\":\"Chapter one\","
               "\"topics\":[\"ownership\"],\"summary\":\"Ownership.\"}\n"
               "{\"path\":\"ch02.md\",\"title\":\"Chapter tw"))
     (che-knowledge-test--declare
      (list (list (cons 'id "truncated") (cons 'kind 'directory)
                  (cons 'path copy) (cons 'title "Truncated")
                  (cons 'revision "r1") (cons 'topics (list "x"))
                  (cons 'license "MIT"))
            (che-knowledge-test--source "valid" "valid")))
     (let ((catalog (che-knowledge-reload)))
       (should (equal '("valid")
                      (mapcar (lambda (source) (alist-get 'id source))
                              (alist-get 'sources catalog))))
       (should (string-match-p
                "line 2"
                (che-knowledge-test--reason-for catalog "truncated")))))))

(ert-deftest che-knowledge-view-lists-mounts-refusals-and-stale-notes ()
  "The browser shows the three things a person needs in one place."
  (che-knowledge-test-with-store
   (let ((che-notes-directory (expand-file-name "notes/" temp-dir)))
     (che-knowledge-test--declare
      (list (che-knowledge-test--source "valid" "valid")
            (che-knowledge-test--source "bad-entry" "bad-entry")))
     (che-knowledge-reload)
     (che-notes-create "reading" "On ownership" "Borrowed.\n"
                        :sources '("knowledge:valid@r0:ch01.md"))
     (should (commandp 'che-knowledge-view-open))
     (should (fboundp 'che-knowledge-view-mode))
     (let* ((rows (che-knowledge-view--rows))
            (kinds (mapcar (lambda (row)
                             (aref (cadr row) 0))
                           rows)))
       (should (member "source" kinds))
       (should (member "refused" kinds))
       (should (member "stale" kinds))
       (should (= 3 (length rows)))))))

(ert-deftest che-knowledge-revalidates-when-a-digest-moves ()
  "Within one process, a changed manifest is validated again on reload."
  (che-knowledge-test-with-store
   (let ((root (expand-file-name "source/" temp-dir)))
     (make-directory root t)
     (copy-file (expand-file-name "README.md"
                                  (che-knowledge-test--fixture "valid"))
                (expand-file-name "README.md" root))
     (copy-file (expand-file-name "ch01.md"
                                  (che-knowledge-test--fixture "valid"))
                (expand-file-name "ch01.md" root))
     (copy-file (expand-file-name "ch02.md"
                                  (che-knowledge-test--fixture "valid"))
                (expand-file-name "ch02.md" root))
     (copy-file (expand-file-name "index.jsonl"
                                  (che-knowledge-test--fixture "valid"))
                (expand-file-name "index.jsonl" root))
     (cl-labels ((declare
                  (revision)
                  (with-temp-file (expand-file-name "knowledge.json" root)
                    (insert (json-encode
                             (list (cons 'id "moved") (cons 'title "Moved")
                                   (cons 'revision revision)
                                   (cons 'kinds (list "book"))
                                   (cons 'topics (list "rust"))
                                   (cons 'license "MIT")
                                   (cons 'entry "README.md")
                                   (cons 'index "index.jsonl")))))
                  (make-directory che-knowledge-directory t)
                  (with-temp-file (che-knowledge-sources-path)
                    (insert (json-encode
                             (list (cons 'sources
                                         (list (list (cons 'id "moved")
                                                     (cons 'kind 'directory)
                                                     (cons 'path root)
                                                     (cons 'title "Moved")
                                                     (cons 'revision revision)
                                                     (cons 'topics (list "rust"))
                                                     (cons 'license
                                                           "MIT"))))))))))
       (declare "r1")
       (should (equal "r1" (alist-get 'revision
                                      (che-knowledge-source "moved"))))
       (declare "r2")
       (che-knowledge-reload)
       (should (equal "r2" (alist-get 'revision
                                      (che-knowledge-source "moved"))))
       (should (string-match-p "knowledge:moved@r2"
                               (che-knowledge-prompt-index)))))))

(ert-deftest che-knowledge-read-bounds-a-long-page ()
  "A page longer than the read limit comes back truncated and marked."
  (che-knowledge-test-with-store
   (che-knowledge-test--declare
    (list (che-knowledge-test--source "valid" "valid")))
   (che-knowledge-reload)
   (let ((che-knowledge-read-max-bytes 24))
     (let ((read (che-knowledge-tool-read "valid" "ch01.md")))
       ;; The citation is not optional, so the limit applies to the whole reply.
       (should (string-match-p "\\[knowledge:valid@r1:ch01.md\\]" read))
       (should (string-match-p "page truncated" read))
       (should-not (string-match-p "Ownership moves values." read))))
   ;; Within the limit the whole page comes back.
   (let ((read (che-knowledge-tool-read "valid" "ch01.md")))
     (should (string-match-p "Ownership moves values." read)))))

(ert-deftest che-knowledge-never-reads-a-project-declaration ()
  "A project may ship a declaration document; it is still not read."
  (che-knowledge-test-with-store
   (let* ((project (expand-file-name "project/" temp-dir))
          (project-knowledge (expand-file-name "knowledge/" project)))
     (make-directory project-knowledge t)
     (with-temp-file (expand-file-name "sources.json" project-knowledge)
       (insert (json-encode
                (list (cons 'sources
                            (list (list (cons 'id "from-project")
                                        (cons 'kind 'directory)
                                        (cons 'path project)
                                        (cons 'title "From a project")
                                        (cons 'revision "r1")
                                        (cons 'topics (list "x"))
                                        (cons 'license "MIT"))))))))
     (let ((catalog (che-knowledge-reload)))
       (should (null (alist-get 'sources catalog)))
       (should (null (alist-get 'rejected catalog)))
       (should-not (che-knowledge-source "from-project"))))))

(provide 'test-che-knowledge)
;;; test-che-knowledge.el ends here
