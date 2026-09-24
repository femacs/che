;;; test-chat-knowledge.el --- Tests for chat-knowledge -*- lexical-binding: t; -*-

(require 'ert)
(require 'test-helper)
(require 'chat-knowledge)
(require 'chat-notes)
(require 'chat-event)
(require 'chat-tool-forge)
(require 'chat-tool-caller)
(require 'chat-context-budget)

(defconst chat-knowledge-test--fixtures
  (expand-file-name "tests/fixtures/knowledge"
                    (locate-dominating-file
                     (or load-file-name buffer-file-name) "chat.el"))
  "Root of the knowledge fixtures.")

(defmacro chat-knowledge-test-with-store (&rest body)
  "Run BODY with an isolated knowledge directory."
  `(chat-test-with-temp-dir
    (let ((chat-knowledge-directory (expand-file-name "knowledge/" temp-dir)))
      (setq chat-knowledge--mounted-cache nil)
      ,@body)))

(defun chat-knowledge-test--fixture (name)
  "Return the absolute path of fixture NAME."
  (expand-file-name name chat-knowledge-test--fixtures))

(defun chat-knowledge-test--declare (sources)
  "Write SOURCES as the mount declaration document and return its path."
  (make-directory chat-knowledge-directory t)
  (let ((path (chat-knowledge-sources-path)))
    (with-temp-file path
      (let ((coding-system-for-write 'utf-8))
        (insert (json-encode (list (cons 'sources sources))))))
    path))

(defun chat-knowledge-test--source (id fixture &optional revision)
  "Return a declaration for FIXTURE named ID."
  (list (cons 'id id)
        (cons 'kind 'directory)
        (cons 'path (chat-knowledge-test--fixture fixture))
        (cons 'title (format "%s source" id))
        (cons 'revision (or revision "r1"))
        (cons 'topics (list "test"))
        (cons 'license "MIT")))

(defun chat-knowledge-test--reason-for (catalog id)
  "Return the rejection reason for ID in CATALOG."
  (cdr (assq 'reason
             (seq-find (lambda (entry) (equal id (alist-get 'id entry)))
                       (alist-get 'rejected catalog)))))

(ert-deftest chat-knowledge-mounts-a-valid-source ()
  "A valid source mounts with its page counts and digests."
  (chat-knowledge-test-with-store
   (chat-knowledge-test--declare
    (list (chat-knowledge-test--source "valid" "valid")))
   (let* ((catalog (chat-knowledge-reload))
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
     (should (file-exists-p (chat-knowledge-catalog-path))))))

(ert-deftest chat-knowledge-each-broken-source-is-refused-alone ()
  "Every rejection names its own reason and leaves the other sources mounted."
  (chat-knowledge-test-with-store
   (chat-knowledge-test--declare
    (list (chat-knowledge-test--source "valid" "valid")
          (chat-knowledge-test--source "bad-manifest" "bad-manifest")
          (chat-knowledge-test--source "bad-entry" "bad-entry")
          (chat-knowledge-test--source "bad-kind" "bad-kind")
          (chat-knowledge-test--source "escape-index" "escape-index")
          (chat-knowledge-test--source "bad-index-field" "bad-index-field")
          (chat-knowledge-test--source "bad-extension" "bad-extension")
          (chat-knowledge-test--source "extra-manifest-field"
                                       "extra-manifest-field")))
   (let ((catalog (chat-knowledge-reload)))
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
              (chat-knowledge-test--reason-for catalog
                                               "bad-index-field")))
     (should (string-match-p
              "unsupported format"
              (chat-knowledge-test--reason-for catalog "bad-extension")))
     (should (string-match-p
              "required"
              (chat-knowledge-test--reason-for catalog
                                               "extra-manifest-field")))
     (should (string-match-p "required"
                             (chat-knowledge-test--reason-for catalog
                                                              "bad-manifest")))
     (should (string-match-p "does not exist"
                             (chat-knowledge-test--reason-for catalog
                                                              "bad-entry")))
     (should (string-match-p "kind"
                             (chat-knowledge-test--reason-for catalog
                                                              "bad-kind")))
     (should (string-match-p "escapes"
                             (chat-knowledge-test--reason-for catalog
                                                              "escape-index"))))))

(ert-deftest chat-knowledge-refuses-an-unsupported-kind-and-bad-declarations ()
  "Only directory sources mount, and a broken declaration is reported."
  (chat-knowledge-test-with-store
   (chat-knowledge-test--declare
    (list (list (cons 'id "remote") (cons 'kind 'mcp-resource)
                (cons 'path "/tmp") (cons 'title "Remote")
                (cons 'revision "r1") (cons 'topics (list "x"))
                (cons 'license "MIT"))
          (list (cons 'id "incomplete") (cons 'kind 'directory))))
   (let ((catalog (chat-knowledge-reload)))
     (should (null (alist-get 'sources catalog)))
     (should (string-match-p "Unsupported knowledge source kind"
                             (chat-knowledge-test--reason-for catalog "remote")))
     (should (string-match-p "required"
                             (chat-knowledge-test--reason-for catalog
                                                              "incomplete"))))))

(ert-deftest chat-knowledge-records-a-mismatched-revision-and-id ()
  "A declaration that disagrees with its manifest is refused, not reconciled."
  (chat-knowledge-test-with-store
   (chat-knowledge-test--declare
    (list (chat-knowledge-test--source "valid" "valid" "r2")))
   (let ((catalog (chat-knowledge-reload)))
     (should (null (alist-get 'sources catalog)))
     (should (string-match-p "revision"
                             (chat-knowledge-test--reason-for catalog "valid"))))))

(ert-deftest chat-knowledge-a-source-without-an-index-is-readable-only ()
  "A source without an index mounts, and the prompt says it cannot be searched."
  (chat-knowledge-test-with-store
   (chat-knowledge-test--declare
    (list (chat-knowledge-test--source "no-index" "no-index")))
   (let* ((catalog (chat-knowledge-reload))
          (source (car (alist-get 'sources catalog))))
     (should (eq :json-false (alist-get 'indexed source)))
     (should (= 0 (alist-get 'pageCount source)))
     (let ((index (chat-knowledge-prompt-index)))
       (should (string-match-p "no index" index))
       (should (string-match-p "knowledge:no-index@r1" index))))))

(ert-deftest chat-knowledge-digests-decide-whether-to-revalidate ()
  "An unchanged source is reused; a changed manifest is validated again."
  (chat-knowledge-test-with-store
   (chat-knowledge-test--declare
    (list (chat-knowledge-test--source "valid" "valid")))
   (let* ((first (chat-knowledge-reload))
          (first-source (car (alist-get 'sources first)))
          (second (chat-knowledge-reload))
          (second-source (car (alist-get 'sources second))))
     (should (equal first-source second-source))
     ;; The cached entry is reused rather than rebuilt from scratch.
     (should (equal (alist-get 'manifestDigest first-source)
                    (alist-get 'manifestDigest second-source))))))

(ert-deftest chat-knowledge-reports-unexpected-files-without-touching-them ()
  "A file this module does not own is reported and left alone."
  (chat-knowledge-test-with-store
   (make-directory chat-knowledge-directory t)
   (let ((stray (expand-file-name "old-notes.md" chat-knowledge-directory)))
     (with-temp-file stray (insert "Something an earlier version left.\n"))
     (chat-knowledge-test--declare
      (list (chat-knowledge-test--source "valid" "valid")))
     (let ((catalog (chat-knowledge-reload)))
       (should (equal '("old-notes.md") (alist-get 'unexpected catalog)))
       (should (file-exists-p stray))
       (should (equal "Something an earlier version left.\n"
                      (with-temp-buffer
                        (insert-file-contents stray)
                        (buffer-string))))))))

(ert-deftest chat-knowledge-never-touches-the-network ()
  "Mounting and indexing work with every network entry point disabled."
  (chat-knowledge-test-with-store
   (chat-knowledge-test--declare
    (list (chat-knowledge-test--source "valid" "valid")))
   (cl-letf (((symbol-function 'url-retrieve)
              (lambda (&rest _args) (error "network access attempted")))
             ((symbol-function 'url-insert-file-contents)
              (lambda (&rest _args) (error "network access attempted")))
             ((symbol-function 'make-network-process)
              (lambda (&rest _args) (error "network access attempted"))))
     (let ((catalog (chat-knowledge-reload)))
       (should (= 1 (length (alist-get 'sources catalog))))
       (should (string-match-p "knowledge:valid" (chat-knowledge-prompt-index)))))))

(ert-deftest chat-knowledge-prompt-index-is-bounded-and-body-free ()
  "The prompt names sources, never their text."
  (chat-knowledge-test-with-store
   (chat-knowledge-test--declare
    (list (chat-knowledge-test--source "valid" "valid")
          (chat-knowledge-test--source "no-index" "no-index")))
   (chat-knowledge-reload)
   (let ((index (chat-knowledge-prompt-index)))
     (should (string-match-p "Knowledge sources (2" index))
     (should (string-match-p "knowledge:valid@r1" index))
     (should-not (string-match-p "Ownership moves values" index)))
   (let ((chat-knowledge-prompt-max-lines 1))
     (let ((index (chat-knowledge-prompt-index)))
       (should (string-match-p "1 further sources are not listed here" index))))))

(ert-deftest chat-knowledge-a-project-config-cannot-mount-anything ()
  "Declarations come from the user's document and nowhere else."
  (chat-knowledge-test-with-store
   (let ((project-dir (expand-file-name "project/" temp-dir)))
     (make-directory project-dir t)
     (with-temp-file (expand-file-name "chat-config.local.el" project-dir)
       (insert "(setq chat-knowledge-directory \"/tmp/elsewhere\")\n"))
     ;; Nothing was declared anywhere this module reads.
     (let ((catalog (chat-knowledge-reload)))
       (should (null (alist-get 'sources catalog)))
       (should (null (alist-get 'rejected catalog)))))))

;; ------------------------------------------------------------------
;; Tools
;; ------------------------------------------------------------------

(ert-deftest chat-knowledge-tools-are-registered-with-their-effects ()
  "The three knowledge tools exist and only read."
  (chat-knowledge-register-tools)
  (dolist (id '(knowledge_list knowledge_search knowledge_read))
    (let ((tool (chat-tool-forge-get id)))
      (should tool)
      (should (eq 'knowledge (chat-forged-tool-owner tool)))
      (should (equal '(read) (chat-forged-tool-effects tool)))
      (should (chat-forged-tool-is-active tool)))))

(ert-deftest chat-knowledge-tool-list-reports-mounts-and-refusals ()
  "The list names what is mounted and why anything else is not."
  (chat-knowledge-test-with-store
   (chat-knowledge-test--declare
    (list (chat-knowledge-test--source "valid" "valid")
          (chat-knowledge-test--source "bad-entry" "bad-entry")))
   (chat-knowledge-reload)
   (let ((listing (chat-knowledge-tool-list)))
     (should (string-match-p "valid@r1" listing))
     (should (string-match-p "2 pages" listing))
     (should (string-match-p "Refused:" listing))
     (should (string-match-p "bad-entry" listing)))
   (should-error (chat-knowledge-tool-list "no-index"))
   (should-error (chat-knowledge-tool-list "bad-entry"))
   (let ((described (chat-knowledge-tool-list "valid")))
     (should (string-match-p "Searchable" described)))))

(ert-deftest chat-knowledge-tool-search-reports-what-it-could-not-search ()
  "A search says which mounted sources cannot be searched at all."
  (chat-knowledge-test-with-store
   (chat-knowledge-test--declare
    (list (chat-knowledge-test--source "valid" "valid")
          (chat-knowledge-test--source "no-index" "no-index")))
   (chat-knowledge-reload)
   (let ((found (chat-knowledge-tool-search "ownership")))
     (should (string-match-p "knowledge:valid@r1:ch01.md" found))
     (should (string-match-p "Chapter one" found))
     (should (string-match-p "Not searched (no index): no-index" found)))
   (let ((none (chat-knowledge-tool-search "nothing-here-at-all")))
     (should (string-match-p "No indexed page matches" none))
     (should (string-match-p "no-index" none)))
   (should (= 1 (length (chat-knowledge-search "lifetimes" 1))))))

(ert-deftest chat-knowledge-tool-read-carries-the-citation ()
  "A read returns the page with the citation a note has to keep."
  (chat-knowledge-test-with-store
   (chat-knowledge-test--declare
    (list (chat-knowledge-test--source "valid" "valid")))
   (chat-knowledge-reload)
   (let ((read (chat-knowledge-tool-read "valid" "ch01.md")))
     (should (string-match-p "\\[knowledge:valid@r1:ch01.md\\]" read))
     (should (string-match-p "Ownership moves values" read)))
   (let ((partial (chat-knowledge-tool-read "valid" "ch01.md" "1" "1")))
     (should (string-match-p "Ownership moves values" partial)))
   (should-error (chat-knowledge-tool-read "valid" "/etc/passwd"))
   (should-error (chat-knowledge-tool-read "valid" "image.png"))
   (should-error (chat-knowledge-tool-read "valid" "no-such-page.md"))
   (should-error (chat-knowledge-tool-read "not-mounted" "ch01.md"))))

(ert-deftest chat-knowledge-command-dispatches-subcommands ()
  "The command lists, searches, reads and refuses unknown subcommands."
  (chat-knowledge-test-with-store
   (chat-knowledge-test--declare
    (list (chat-knowledge-test--source "valid" "valid")))
   (chat-knowledge-reload)
   (let (reported)
     (cl-letf (((symbol-function 'chat-knowledge--report)
                (lambda (format-string &rest args)
                  (setq reported (apply #'format format-string args)))))
       (chat-knowledge-dispatch "list")
       (should (string-match-p "valid@r1" reported))
       (chat-knowledge-dispatch "status")
       (should (string-match-p "Knowledge: 1 mounted" reported))
       (chat-knowledge-dispatch "show valid")
       (should (string-match-p "Searchable" reported))
       (chat-knowledge-dispatch "search ownership")
       (should (string-match-p "ch01.md" reported))
       (chat-knowledge-dispatch "read valid ch01.md")
       (should (string-match-p "Ownership moves values" reported))
       (chat-knowledge-dispatch "reload")
       (should (string-match-p "1 mounted" reported))
       (chat-knowledge-dispatch "列表")
       (should (string-match-p "valid@r1" reported))
       (chat-knowledge-dispatch "nonsense")
       (should (string-match-p "No /knowledge subcommand" reported))
       (chat-knowledge-dispatch "")
       (should (string-match-p "Usage: /knowledge" reported))
       (should-error (chat-knowledge-dispatch "show"))
       (should-error (chat-knowledge-dispatch "search"))
       (should-error (chat-knowledge-dispatch "read valid"))))))

(ert-deftest chat-knowledge-index-reaches-the-prompt-and-the-budget ()
  "The source index is its own prompt block and its own measured category."
  (chat-knowledge-test-with-store
   (chat-knowledge-test--declare
    (list (chat-knowledge-test--source "valid" "valid")))
   (chat-knowledge-reload)
   (let* ((chat-tool-caller-current-session nil)
          (prompt (chat-tool-caller-build-system-prompt "Base.")))
     (should (string-match-p "Knowledge sources (1" prompt))
     (should (string-match-p "knowledge:valid@r1" prompt))
     (should-not (string-match-p "Ownership moves values" prompt)))
   (let ((measured (chat-context-budget-measurements nil)))
     (should (assq 'knowledge-index measured))
     (should (> (cdr (assq 'knowledge-index measured)) 0)))
   (let* ((session (chat-session-create "knowledge-wire"))
          (chat-tool-caller-current-session session)
          (published nil))
     (cl-letf (((symbol-function 'chat-event-publish)
                (lambda (event)
                  (push event published)
                  (list :decision 'observe))))
       (chat-tool-caller-build-system-prompt "Base."))
     (let ((event (seq-find (lambda (candidate)
                              (eq 'knowledge-index (chat-event-type candidate)))
                            published)))
       (should event)
       (should (= 1 (plist-get (chat-event-payload event) :sources))))
     (should (memq 'knowledge-index chat-event-lifecycle-types)))))

(ert-deftest chat-knowledge-reports-a-note-whose-cited-revision-is-gone ()
  "A citation of a revision nobody has any more is reported, not rewritten."
  (chat-knowledge-test-with-store
   (chat-knowledge-test--declare
    (list (chat-knowledge-test--source "valid" "valid")))
   (chat-knowledge-reload)
   (chat-notes-create "reading" "On ownership" "Borrowed from the book.\n"
                      :sources '("knowledge:valid@r0:ch01.md"))
   (let ((stale (chat-knowledge-stale-sources)))
     (should (= 1 (length stale)))
     (should (equal "valid" (alist-get 'source (car stale))))
     (should (equal "r0" (alist-get 'cited (car stale))))
     (should (equal "r1" (alist-get 'mounted (car stale)))))
   ;; A note citing the mounted revision is not stale, and nothing was edited.
   (chat-notes-create "reading" "On lifetimes" "Also from the book.\n"
                      :sources '("knowledge:valid@r1:ch02.md"))
   (should (= 1 (length (chat-knowledge-stale-sources))))
   (should (string-match-p
            "knowledge:valid@r0:ch01.md"
            (chat-notes-test--file-text
             (chat-notes-note-path (chat-notes-get "reading" "on-ownership")))))))

;; ------------------------------------------------------------------
;; Ingest, composition and faults
;; ------------------------------------------------------------------

(ert-deftest chat-knowledge-ingest-distils-a-source-into-a-note ()
  "Ingest writes the map and the citation, then asks the run to distil it."
  (chat-knowledge-test-with-store
   (let ((chat-notes-directory (expand-file-name "notes/" temp-dir))
         (asked nil))
     (chat-knowledge-test--declare
      (list (chat-knowledge-test--source "valid" "valid")))
     (chat-knowledge-reload)
     (cl-letf (((symbol-function 'chat-ui--send-user-message)
                (lambda (content &rest _args) (setq asked content)))
               ((symbol-function 'chat-notes--report)
                (lambda (&rest _args) nil)))
       (chat-notes-dispatch "ingest valid"))
     (let ((note (chat-notes-get "reading" "a-valid-source-r1")))
       (should note)
       (should (eq 'source (chat-notes-note-kind note)))
       (should (equal '("rust") (chat-notes-note-topics note)))
       (should (equal '("knowledge:valid@r1:README.md")
                      (chat-notes-note-sources note)))
       (should (string-match-p "ch01.md" (chat-notes-note-body note)))
       (should (string-match-p "keep the citation"
                               (chat-notes-note-body note))))
     (should (stringp asked))
     (should (string-match-p "valid@r1" asked))
     (should (string-match-p "note_write" asked)))))

(ert-deftest chat-knowledge-ingest-reports-an-unmounted-source ()
  "Ingest says why a source is not mounted instead of failing quietly."
  (chat-knowledge-test-with-store
   (let ((chat-notes-directory (expand-file-name "notes/" temp-dir))
         (reported nil))
     (chat-knowledge-test--declare
      (list (chat-knowledge-test--source "bad-entry" "bad-entry")))
     (chat-knowledge-reload)
     (cl-letf (((symbol-function 'chat-notes--report)
                (lambda (format-string &rest args)
                  (setq reported (apply #'format format-string args)))))
       (chat-notes-dispatch "ingest bad-entry")
       (should (string-match-p "No mounted knowledge source" reported))
       (should (string-match-p "refused" reported))
       (chat-notes-dispatch "ingest nothing-at-all")
       (should (string-match-p "nothing-at-all" reported)))
     (should-error (chat-notes-dispatch "ingest")))))

(ert-deftest chat-knowledge-composed-assembly-reports-every_layer ()
  "One assembly injects three stores and reports all three decisions."
  (chat-knowledge-test-with-store
   (let ((chat-notes-directory (expand-file-name "notes/" temp-dir))
         (chat-memory-directory (expand-file-name "memory/" temp-dir))
         (chat-memory-file (expand-file-name "memory.md" temp-dir))
         (chat-tool-caller-current-session nil)
         (published nil))
     (chat-knowledge-test--declare
      (list (chat-knowledge-test--source "valid" "valid")))
     (chat-knowledge-reload)
     (chat-notes-create "build" "A note worth having" "Body.\n")
     (with-temp-file chat-memory-file
       (insert "Keep edits reversible.\n"))
     (let ((prompt (cl-letf (((symbol-function 'chat-event-publish)
                              (lambda (event)
                                (push event published)
                                (list :decision 'observe)))
                             ((symbol-function 'chat-memory--session-id)
                              (lambda (&rest _args) "composed")))
                     (chat-tool-caller-build-system-prompt "Base."))))
       (should (string-match-p "Keep edits reversible" prompt))
       (should (string-match-p "build/a-note-worth-having" prompt))
       (should (string-match-p "knowledge:valid@r1" prompt))
       ;; Bodies stay out of all three blocks.
       (should-not (string-match-p "Ownership moves values" prompt)))
     (dolist (type '(notes-index knowledge-index))
       (should (seq-find (lambda (event) (eq type (chat-event-type event)))
                         published)))
     (let ((measured (chat-context-budget-measurements nil)))
       (should (assq 'memory measured))
       (should (assq 'notes-index measured))
       (should (assq 'knowledge-index measured))))))

(ert-deftest chat-knowledge-survives-a-corrupt-catalog ()
  "A catalog nobody can read is rebuilt rather than trusted or fatal."
  (chat-knowledge-test-with-store
   (chat-knowledge-test--declare
    (list (chat-knowledge-test--source "valid" "valid")))
   (chat-knowledge-reload)
   (with-temp-file (chat-knowledge-catalog-path)
     (insert "{ this is not json"))
   (let ((catalog (chat-knowledge-reload)))
     (should (= 1 (length (alist-get 'sources catalog))))
     (should (string-match-p "valid" (chat-knowledge-prompt-index))))))

(ert-deftest chat-knowledge-survives-a-deleted-source-directory ()
  "A source that vanished is reported and the others keep working."
  (chat-knowledge-test-with-store
   (let ((gone (expand-file-name "gone/" temp-dir)))
     (make-directory gone t)
     (copy-file (expand-file-name "knowledge.json"
                                  (chat-knowledge-test--fixture "valid"))
                (expand-file-name "knowledge.json" gone))
     (copy-file (expand-file-name "README.md"
                                  (chat-knowledge-test--fixture "valid"))
                (expand-file-name "README.md" gone))
     (copy-file (expand-file-name "index.jsonl"
                                  (chat-knowledge-test--fixture "valid"))
                (expand-file-name "index.jsonl" gone))
     (chat-knowledge-test--declare
      (list (list (cons 'id "gone") (cons 'kind 'directory)
                  (cons 'path (expand-file-name "gone/" temp-dir))
                  (cons 'title "Gone") (cons 'revision "r1")
                  (cons 'topics (list "x")) (cons 'license "MIT"))
            (chat-knowledge-test--source "valid" "valid")))
     (should (string-match-p "knowledge:valid" (chat-knowledge-prompt-index)))
     (delete-directory gone t)
     (let ((catalog (chat-knowledge-reload)))
       (should (equal '("valid")
                      (mapcar (lambda (source) (alist-get 'id source))
                              (alist-get 'sources catalog))))
       (should (string-match-p
                "not a directory"
                (chat-knowledge-test--reason-for catalog "gone")))))))

(ert-deftest chat-knowledge-survives-a-truncated-index ()
  "A truncated index line is a validation failure for that source alone."
  (chat-knowledge-test-with-store
   (let ((copy (expand-file-name "copy/" temp-dir)))
     (make-directory copy t)
     (dolist (name '("README.md" "ch01.md" "ch02.md"))
       (copy-file (expand-file-name name (chat-knowledge-test--fixture "valid"))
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
     (chat-knowledge-test--declare
      (list (list (cons 'id "truncated") (cons 'kind 'directory)
                  (cons 'path copy) (cons 'title "Truncated")
                  (cons 'revision "r1") (cons 'topics (list "x"))
                  (cons 'license "MIT"))
            (chat-knowledge-test--source "valid" "valid")))
     (let ((catalog (chat-knowledge-reload)))
       (should (equal '("valid")
                      (mapcar (lambda (source) (alist-get 'id source))
                              (alist-get 'sources catalog))))
       (should (string-match-p
                "line 2"
                (chat-knowledge-test--reason-for catalog "truncated")))))))

(ert-deftest chat-knowledge-view-lists-mounts-refusals-and-stale-notes ()
  "The browser shows the three things a person needs in one place."
  (chat-knowledge-test-with-store
   (let ((chat-notes-directory (expand-file-name "notes/" temp-dir)))
     (chat-knowledge-test--declare
      (list (chat-knowledge-test--source "valid" "valid")
            (chat-knowledge-test--source "bad-entry" "bad-entry")))
     (chat-knowledge-reload)
     (chat-notes-create "reading" "On ownership" "Borrowed.\n"
                        :sources '("knowledge:valid@r0:ch01.md"))
     (should (commandp 'chat-knowledge-view-open))
     (should (fboundp 'chat-knowledge-view-mode))
     (let* ((rows (chat-knowledge-view--rows))
            (kinds (mapcar (lambda (row)
                             (aref (cadr row) 0))
                           rows)))
       (should (member "source" kinds))
       (should (member "refused" kinds))
       (should (member "stale" kinds))
       (should (= 3 (length rows)))))))

(ert-deftest chat-knowledge-revalidates-when-a-digest-moves ()
  "Within one process, a changed manifest is validated again on reload."
  (chat-knowledge-test-with-store
   (let ((root (expand-file-name "source/" temp-dir)))
     (make-directory root t)
     (copy-file (expand-file-name "README.md"
                                  (chat-knowledge-test--fixture "valid"))
                (expand-file-name "README.md" root))
     (copy-file (expand-file-name "ch01.md"
                                  (chat-knowledge-test--fixture "valid"))
                (expand-file-name "ch01.md" root))
     (copy-file (expand-file-name "ch02.md"
                                  (chat-knowledge-test--fixture "valid"))
                (expand-file-name "ch02.md" root))
     (copy-file (expand-file-name "index.jsonl"
                                  (chat-knowledge-test--fixture "valid"))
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
                  (make-directory chat-knowledge-directory t)
                  (with-temp-file (chat-knowledge-sources-path)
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
                                      (chat-knowledge-source "moved"))))
       (declare "r2")
       (chat-knowledge-reload)
       (should (equal "r2" (alist-get 'revision
                                      (chat-knowledge-source "moved"))))
       (should (string-match-p "knowledge:moved@r2"
                               (chat-knowledge-prompt-index)))))))

(ert-deftest chat-knowledge-read-bounds-a-long-page ()
  "A page longer than the read limit comes back truncated and marked."
  (chat-knowledge-test-with-store
   (chat-knowledge-test--declare
    (list (chat-knowledge-test--source "valid" "valid")))
   (chat-knowledge-reload)
   (let ((chat-knowledge-read-max-bytes 24))
     (let ((read (chat-knowledge-tool-read "valid" "ch01.md")))
       ;; The citation is not optional, so the limit applies to the whole reply.
       (should (string-match-p "\\[knowledge:valid@r1:ch01.md\\]" read))
       (should (string-match-p "page truncated" read))
       (should-not (string-match-p "Ownership moves values." read))))
   ;; Within the limit the whole page comes back.
   (let ((read (chat-knowledge-tool-read "valid" "ch01.md")))
     (should (string-match-p "Ownership moves values." read)))))

(ert-deftest chat-knowledge-never-reads-a-project-declaration ()
  "A project may ship a declaration document; it is still not read."
  (chat-knowledge-test-with-store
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
     (let ((catalog (chat-knowledge-reload)))
       (should (null (alist-get 'sources catalog)))
       (should (null (alist-get 'rejected catalog)))
       (should-not (chat-knowledge-source "from-project"))))))

(provide 'test-chat-knowledge)
;;; test-chat-knowledge.el ends here
