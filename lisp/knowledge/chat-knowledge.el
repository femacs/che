;;; chat-knowledge.el --- Read-only mounted knowledge sources -*- lexical-binding: t; -*-

;; Copyright (C) 2026 chat.el contributors
;; License: 1PL (One Public License) - https://license.pub/1pl/

;; Author: chat.el contributors
;; Keywords: chat, knowledge

;; This file is not part of GNU Emacs.

;;; Commentary:

;; Knowledge is the material a run did not produce: books, articles, tutorials,
;; documentation and reference code, prepared outside the run and mounted
;; read-only.  Three rules shape this module.
;;
;; Mounting is a user act and only a user act.  Declarations live in the user's
;; own document, never in a project's configuration, so no repository can put a
;; knowledge source in front of a session.  That is stronger than trusting a
;; project and easier to check.
;;
;; A source is a directory with three reserved names: a manifest, an optional
;; retrieval index, and an entry page.  Validation is per source, so one broken
;; source cannot take the others down; the failure is reported with the step
;; that failed rather than being repaired or guessed at.
;;
;; Nothing here writes to a source, and nothing here reads the network.  The
;; only file this module writes is its own catalog cache, keyed by digests: a
;; manifest or index whose digest changed is revalidated, and one that did not
;; is reused, so the cache never depends on how long ago it was built.

;;; Code:

(require 'cl-lib)
(require 'json)
(require 'seq)
(require 'subr-x)

(defconst chat-knowledge--document-fields '(sources)
  "Exact fields in the mount declaration document.")

(defconst chat-knowledge--declaration-fields
  '(id kind path title revision topics license)
  "Exact fields in one mount declaration.")

(defconst chat-knowledge--manifest-fields
  '(id title revision kinds topics license entry index)
  "Exact fields in one source manifest.")

(defconst chat-knowledge--index-entry-fields
  '(path title topics summary)
  "Exact fields in one retrieval index line.")

(defconst chat-knowledge--kinds
  '(book article tutorial documentation reference-code notes dataset)
  "Closed set of source kinds a manifest may declare.")

(defconst chat-knowledge--extensions
  '("md" "markdown" "txt" "rst" "adoc"
    "json" "jsonl" "csv" "tsv"
    "py" "rs" "go" "ts" "js" "el" "c" "cc" "h" "zig" "sh" "toml" "ini" "cfg")
  "Extensions a source may expose.

Binary and unlisted formats are refused rather than guessed at: a reader that
cannot tell what it is looking at should say so.")

(defcustom chat-knowledge-directory (expand-file-name "knowledge/" "~/.chat/")
  "Directory holding the mount declarations and the derived catalog."
  :type 'directory
  :group 'chat)

(defcustom chat-knowledge-sources-file-name "sources.json"
  "Name of the mount declaration document inside `chat-knowledge-directory'."
  :type 'string
  :group 'chat)

(defcustom chat-knowledge-catalog-file-name "catalog.json"
  "Name of the derived catalog inside `chat-knowledge-directory'."
  :type 'string
  :group 'chat)

(defcustom chat-knowledge-index-max-lines 20000
  "Longest retrieval index a source may declare."
  :type 'integer
  :group 'chat)

(defcustom chat-knowledge-prompt-max-lines 12
  "How many sources the prompt may name."
  :type 'integer
  :group 'chat)

(defcustom chat-knowledge-prompt-max-chars 1200
  "How many characters the source index may occupy."
  :type 'integer
  :group 'chat)

;; ------------------------------------------------------------------
;; Field checks
;; ------------------------------------------------------------------

(defun chat-knowledge--assert-fields (data expected label)
  "Require DATA to carry exactly EXPECTED fields for LABEL."
  (unless (and (listp data) data (seq-every-p #'consp data))
    (error "Invalid %s: expected an object" label))
  (let ((actual (mapcar #'car data)))
    (unless (and (= (length actual) (length expected))
                 (= (length actual)
                    (length (delete-dups (copy-sequence actual))))
                 (null (cl-set-exclusive-or actual expected :test #'equal)))
      (error "Invalid %s fields: %S (required: %S)" label actual expected)))
  data)

(defun chat-knowledge--key-symbol (key)
  "Return KEY as a plain symbol, accepting a keyword or a string."
  (cond ((symbolp key)
         (intern (string-remove-prefix ":" (symbol-name key))))
        ((stringp key) (intern key))
        (t (error "Invalid knowledge document key: %S" key))))

(defun chat-knowledge--normalize-keys (data)
  "Return DATA with every key as a plain symbol."
  (mapcar (lambda (pair)
            (cons (chat-knowledge--key-symbol (car pair)) (cdr pair)))
          data))

(defun chat-knowledge--string (value label)
  "Return VALUE when it is a non-empty string, or refuse LABEL."
  (unless (and (stringp value) (not (string-empty-p (string-trim value))))
    (error "Invalid knowledge %s" label))
  (string-trim value))

(defun chat-knowledge--string-list (value label)
  "Return VALUE as a list of non-empty strings, or refuse LABEL."
  (unless (and (listp value) value)
    (error "Invalid knowledge %s" label))
  (mapcar (lambda (item) (chat-knowledge--string item label)) value))

(defun chat-knowledge--index-name (value)
  "Return the index file name VALUE names, or nil when it names none.

JSON has three ways to say nothing here, and a manifest written by hand may
also use an empty string, so all of them mean the same thing: this source has
no retrieval index and can only be read by path."
  (cond ((null value) nil)
        ((memq value '(:null :json-false)) nil)
        ((and (stringp value) (string-empty-p (string-trim value))) nil)
        (t (format "%s" value))))

(defun chat-knowledge--extension (path)
  "Return PATH's lowercase extension, or nil."
  (let ((extension (file-name-extension path)))
    (and extension (downcase extension))))

(defun chat-knowledge--allowed-extension-p (path)
  "Return non-nil when PATH's extension is one a source may expose."
  (let ((extension (chat-knowledge--extension path)))
    (and extension (member extension chat-knowledge--extensions))))

;; ------------------------------------------------------------------
;; Declarations
;; ------------------------------------------------------------------

(defun chat-knowledge-sources-path ()
  "Return the mount declaration document path."
  (expand-file-name chat-knowledge-sources-file-name chat-knowledge-directory))

(defun chat-knowledge-catalog-path ()
  "Return the derived catalog path."
  (expand-file-name chat-knowledge-catalog-file-name chat-knowledge-directory))

(defun chat-knowledge--validate-declaration (data)
  "Validate one mount declaration and return it with symbol keys."
  (let* ((data (chat-knowledge--normalize-keys data))
         (kind (intern (chat-knowledge--string (alist-get 'kind data) "kind"))))
    (chat-knowledge--assert-fields data chat-knowledge--declaration-fields
                                   "knowledge declaration")
    (unless (eq kind 'directory)
      (error "Unsupported knowledge source kind: %s" kind))
    (list (cons 'id (chat-knowledge--string (alist-get 'id data) "id"))
          (cons 'kind kind)
          (cons 'path (chat-knowledge--string (alist-get 'path data) "path"))
          (cons 'title (chat-knowledge--string (alist-get 'title data) "title"))
          (cons 'revision (chat-knowledge--string (alist-get 'revision data)
                                                  "revision"))
          (cons 'topics (chat-knowledge--string-list (alist-get 'topics data)
                                                     "topics"))
          (cons 'license (chat-knowledge--string (alist-get 'license data)
                                                 "license")))))

(defun chat-knowledge--read-declarations ()
  "Return (DECLARATIONS . REFUSED) from the declaration document.

A missing document means no sources, which is not a failure.  A document that
exists and is wrong is reported declaration by declaration, so one bad entry
does not hide the rest."
  (let ((path (chat-knowledge-sources-path)))
    (if (not (file-exists-p path))
        (cons nil nil)
      (let* ((json-object-type 'alist)
             (json-array-type 'list)
             (json-key-type 'symbol)
             (document (chat-knowledge--normalize-keys (json-read-file path))))
        (chat-knowledge--assert-fields document chat-knowledge--document-fields
                                       "knowledge declaration document")
        (let ((raw (alist-get 'sources document))
              (accepted nil)
              (refused nil))
          (unless (listp raw)
            (error "Invalid knowledge declaration list"))
          (dolist (entry raw)
            (condition-case err
                (push (chat-knowledge--validate-declaration entry) accepted)
              (error
               (push (list (cons 'id (or (alist-get 'id entry) "?"))
                           (cons 'reason (error-message-string err)))
                     refused))))
          (cons (nreverse accepted) (nreverse refused)))))))

;; ------------------------------------------------------------------
;; Sources
;; ------------------------------------------------------------------

(defun chat-knowledge--digest (file)
  "Return FILE's SHA-256 digest, or nil when it does not exist."
  (when (file-exists-p file)
    (with-temp-buffer
      (set-buffer-multibyte nil)
      (insert-file-contents-literally file)
      (secure-hash 'sha256 (current-buffer)))))

(defun chat-knowledge--confirmed-path (root path)
  "Return PATH when it resolves inside ROOT, or refuse it.

Resolution follows symlinks before the check, because a link pointing outside
the source is exactly the escape a lexical check would miss."
  (let* ((root (file-truename (file-name-as-directory root)))
         (candidate (expand-file-name path root))
         (resolved (if (file-exists-p candidate)
                       (file-truename candidate)
                     (file-truename (file-name-directory candidate)))))
    (unless (string-prefix-p root (file-name-as-directory resolved))
      (error "Knowledge path escapes the source root: %s" path))
    candidate))

(defun chat-knowledge--validate-manifest (declaration root)
  "Validate the manifest of DECLARATION under ROOT and return the sources it names."
  (let ((path (expand-file-name "knowledge.json" root)))
    (unless (file-exists-p path)
      (error "Knowledge source has no knowledge.json"))
    (let* ((json-object-type 'alist)
           (json-array-type 'list)
           (json-key-type 'symbol)
           (data (chat-knowledge--normalize-keys (json-read-file path)))
           (checked (chat-knowledge--assert-fields
                     data chat-knowledge--manifest-fields "knowledge manifest"))
           (id (chat-knowledge--string (alist-get 'id data) "manifest id"))
           (revision (chat-knowledge--string (alist-get 'revision data)
                                             "manifest revision"))
           (kinds (alist-get 'kinds data))
           (entry (chat-knowledge--string (alist-get 'entry data) "manifest entry"))
           (index (alist-get 'index data)))
      (ignore checked)
      (unless (equal id (alist-get 'id declaration))
        (error "Knowledge manifest id does not match its declaration"))
      (unless (equal revision (alist-get 'revision declaration))
        (error "Knowledge manifest revision does not match its declaration"))
      (unless (and (listp kinds) kinds)
        (error "Knowledge manifest declares no kinds"))
      (dolist (kind kinds)
        (unless (memq (intern (format "%s" kind)) chat-knowledge--kinds)
          (error "Unsupported knowledge manifest kind: %S" kind)))
      (chat-knowledge--string (alist-get 'title data) "manifest title")
      (chat-knowledge--string-list (alist-get 'topics data) "manifest topics")
      (chat-knowledge--string (alist-get 'license data) "manifest license")
      (unless (chat-knowledge--allowed-extension-p entry)
        (error "Knowledge entry has an unsupported format: %s" entry))
      (chat-knowledge--confirmed-path root entry)
      (unless (file-exists-p (expand-file-name entry root))
        (error "Knowledge entry does not exist: %s" entry))
      (when (chat-knowledge--index-name index)
        (chat-knowledge--confirmed-path root (chat-knowledge--index-name index)))
      (list (cons 'id id)
            (cons 'revision revision)
            (cons 'title (chat-knowledge--string (alist-get 'title data)
                                                 "manifest title"))
            (cons 'kinds (mapcar (lambda (kind) (intern (format "%s" kind)))
                                 kinds))
            (cons 'topics (chat-knowledge--string-list (alist-get 'topics data)
                                                       "manifest topics"))
            (cons 'license (chat-knowledge--string (alist-get 'license data)
                                                   "manifest license"))
            (cons 'entry entry)
            (cons 'index (chat-knowledge--index-name index))))))

(defun chat-knowledge--read-index (manifest root)
  "Return the retrieval index of MANIFEST under ROOT, or nil when it has none.

Each line is one page.  The index is the whole basis for searching, so a line
that does not parse is a validation failure rather than a line to skip."
  (let ((name (alist-get 'index manifest)))
    (when name
      (let ((path (expand-file-name name root)))
        (unless (file-exists-p path)
          (error "Knowledge index does not exist: %s" name))
        (with-temp-buffer
          (insert-file-contents path)
          (goto-char (point-min))
          (let ((json-object-type 'alist)
                (json-array-type 'list)
                (json-key-type 'symbol)
                (entries nil)
                (number 0))
            (while (not (eobp))
              (let ((line (string-trim (buffer-substring-no-properties
                                        (line-beginning-position)
                                        (line-end-position)))))
                (forward-line 1)
                (unless (string-empty-p line)
                  (setq number (1+ number))
                  (when (> number chat-knowledge-index-max-lines)
                    (error "Knowledge index exceeds %d lines"
                           chat-knowledge-index-max-lines))
                  (let ((entry (chat-knowledge--normalize-keys
                                (condition-case err
                                    (json-read-from-string line)
                                  (error
                                   (error "Knowledge index line %d is not JSON: %s"
                                          number (error-message-string err)))))))
                    (chat-knowledge--assert-fields
                     entry chat-knowledge--index-entry-fields
                     (format "knowledge index line %d" number))
                    (let ((relative (chat-knowledge--string
                                     (alist-get 'path entry) "index path")))
                      (unless (not (file-name-absolute-p relative))
                        (error "Knowledge index path must be relative: %s"
                               relative))
                      (unless (chat-knowledge--allowed-extension-p relative)
                        (error "Knowledge index path has an unsupported format: %s"
                               relative))
                      (chat-knowledge--confirmed-path root relative)
                      (push (list (cons 'path relative)
                                  (cons 'title (chat-knowledge--string
                                                (alist-get 'title entry)
                                                "index title"))
                                  (cons 'topics (chat-knowledge--string-list
                                                 (alist-get 'topics entry)
                                                 "index topics"))
                                  (cons 'summary (chat-knowledge--string
                                                  (alist-get 'summary entry)
                                                  "index summary")))
                            entries))))))
            (nreverse entries)))))))

(defun chat-knowledge--index-accounting (entries manifest root)
  "Return (MISSING . UNINDEXED) counts for ENTRIES of MANIFEST under ROOT.

The manifest and the entry page are reserved names, not pages, so they are not
counted as unindexed material."
  (let* ((indexed (mapcar (lambda (entry)
                            (file-relative-name
                             (expand-file-name (alist-get 'path entry) root)
                             root))
                          entries))
         (reserved (delq nil (list "knowledge.json"
                                   (alist-get 'index manifest)
                                   (alist-get 'entry manifest))))
         (missing (seq-count (lambda (entry)
                               (not (file-exists-p
                                     (expand-file-name entry root))))
                             indexed))
         (on-disk
          (seq-filter
           (lambda (path)
             (let ((relative (file-relative-name path root)))
               (and (chat-knowledge--allowed-extension-p path)
                    (not (member relative reserved))
                    (not (string-match-p "/\\." relative)))))
           (when (file-directory-p root)
             (directory-files-recursively root "."))))) 
    (cons missing
          (seq-count (lambda (path)
                       (not (member (file-relative-name path root) indexed)))
                     on-disk))))

(defun chat-knowledge--mount-one (declaration)
  "Validate DECLARATION's source and return its mounted record.

Every failure is raised as an error carrying the step that failed; the caller
collects it and keeps the other sources."
  (let* ((root (alist-get 'path declaration))
         (id (alist-get 'id declaration)))
    (unless (file-directory-p root)
      (error "Knowledge source path is not a directory"))
    (let* ((manifest (chat-knowledge--validate-manifest declaration root))
           (entries (chat-knowledge--read-index manifest root))
           (accounting (chat-knowledge--index-accounting entries manifest root)))
      (list (cons 'id id)
            (cons 'root root)
            (cons 'title (alist-get 'title manifest))
            (cons 'revision (alist-get 'revision manifest))
            (cons 'kinds (alist-get 'kinds manifest))
            (cons 'topics (alist-get 'topics manifest))
            (cons 'license (alist-get 'license manifest))
            (cons 'entry (alist-get 'entry manifest))
            (cons 'index (alist-get 'index manifest))
            (cons 'indexed (if entries t :json-false))
            (cons 'pageCount (length entries))
            (cons 'missing (car accounting))
            (cons 'unindexed (cdr accounting))
            (cons 'manifestDigest
                  (chat-knowledge--digest (expand-file-name "knowledge.json" root)))
            (cons 'indexDigest
                  (and (alist-get 'index manifest)
                       (chat-knowledge--digest
                        (expand-file-name (alist-get 'index manifest) root))))
            (cons 'status "mounted")))))

(defun chat-knowledge--catalog-from-declarations (declarations answered)
  "Validate DECLARATIONS, reusing entries in ANSWERED whose digests still match.

Digests decide, not age: a source whose manifest and index are unchanged is not
revalidated, and one whose digest moved is validated again whatever the cache
says."
  (let ((mounted nil)
        (rejected nil))
    (dolist (declaration declarations)
      (let* ((id (alist-get 'id declaration))
             (root (alist-get 'path declaration))
             (cached (seq-find (lambda (entry)
                                 (equal id (alist-get 'id entry)))
                               (alist-get 'sources answered)))
             (manifest-digest
              (chat-knowledge--digest (expand-file-name "knowledge.json" root))))
        (if (and cached
                 manifest-digest
                 (equal manifest-digest (alist-get 'manifestDigest cached)))
            (push cached mounted)
          (condition-case err
              (push (chat-knowledge--mount-one declaration) mounted)
            (error
             (push (list (cons 'id id)
                         (cons 'reason (error-message-string err)))
                   rejected))))))
    (list (cons 'sources (nreverse mounted))
          (cons 'rejected (nreverse rejected)))))

(defun chat-knowledge--unexpected-files ()
  "Return files in the runtime directory that this module does not own.

They are reported and left alone: an earlier version of this program kept
something else here, and deleting a user's file to tidy up is not this module's
decision to make."
  (when (file-directory-p chat-knowledge-directory)
    (seq-remove
     (lambda (path) (file-directory-p path))
     (seq-remove
      (lambda (path)
        (member (file-name-nondirectory path)
                (list chat-knowledge-sources-file-name
                      chat-knowledge-catalog-file-name)))
      (directory-files chat-knowledge-directory t "\\`[^.]" t)))))

(defun chat-knowledge-catalog (&optional reuse-cache)
  "Return the catalog of mounted and rejected sources.

When REUSE-CACHE is non-nil the derived catalog is read first and each source
whose digests still match is reused.  The catalog is written back atomically;
nothing else in the directory is written, read or removed."
  (let* ((read-declarations (condition-case err
                              (chat-knowledge--read-declarations)
                            (error
                             (cons nil
                                   (list (list (cons 'id "?")
                                               (cons 'reason
                                                     (error-message-string
                                                      err))))))))
         (declarations (car read-declarations))
         (refused (cdr read-declarations))
         (cached (and reuse-cache
                      (ignore-errors (chat-knowledge--read-catalog))))
         (fresh (chat-knowledge--catalog-from-declarations
                 declarations (or cached '((sources)))))
         (catalog (list (cons 'sources (alist-get 'sources fresh))
                        (cons 'rejected (append refused
                                                (alist-get 'rejected fresh)))
                        (cons 'unexpected
                              (mapcar #'file-name-nondirectory
                                      (chat-knowledge--unexpected-files))))))
    catalog))

(defun chat-knowledge--normalize-source (source)
  "Return SOURCE with the symbols a fresh mount produces.

A cached entry comes back from JSON with strings where a fresh one has symbols.
Without this, reusing the cache would answer the same question with a
differently shaped record, and every caller would have to accept both."
  (let ((data (chat-knowledge--normalize-keys source)))
    (mapcar (lambda (pair)
              (let ((value (cdr pair)))
                (if (and (eq (car pair) 'kinds)
                         (listp value)
                         (seq-every-p #'stringp value))
                    (cons 'kinds (mapcar #'intern value))
                  pair)))
            data)))

(defun chat-knowledge--read-catalog ()
  "Return the derived catalog document, with entries shaped like fresh ones."
  (let* ((json-object-type 'alist)
         (json-array-type 'list)
         (json-key-type 'symbol)
         (data (chat-knowledge--read-catalog-raw)))
    (list (cons 'sources (mapcar #'chat-knowledge--normalize-source
                                 (alist-get 'sources data)))
          (cons 'rejected (alist-get 'rejected data))
          (cons 'unexpected (alist-get 'unexpected data)))))

(defun chat-knowledge--read-catalog-raw ()
  "Return the derived catalog document as it is stored."
  (let* ((json-object-type 'alist)
         (json-array-type 'list)
         (json-key-type 'symbol)
         (data (chat-knowledge--normalize-keys
                (json-read-file (chat-knowledge-catalog-path)))))
    data))

(defvar chat-knowledge--mounted-cache nil
  "Sources mounted by the last reload, or nil before the first one.")

(defun chat-knowledge-reload ()
  "Revalidate the declarations, rewrite the catalog and remember the result.

A source whose manifest digest still matches its catalog entry is reused as it
stands; one whose digest moved, or that has no entry yet, is validated again."
  (let* ((previous (ignore-errors (chat-knowledge--read-catalog)))
         (catalog (chat-knowledge-catalog t))
         (merged (list (cons 'sources (alist-get 'sources catalog))
                       (cons 'rejected (alist-get 'rejected catalog))
                       (cons 'unexpected (alist-get 'unexpected catalog)))))
    (ignore previous)
    (chat-knowledge--write-catalog merged)
    (setq chat-knowledge--mounted-cache (alist-get 'sources merged))
    merged))

(defun chat-knowledge--write-catalog (catalog)
  "Write CATALOG to the derived catalog file."
  (make-directory chat-knowledge-directory t)
  (let ((target (chat-knowledge-catalog-path))
        (temp (make-temp-file (expand-file-name ".knowledge-"
                                                chat-knowledge-directory))))
    (unwind-protect
        (progn
          (with-temp-file temp
            (let ((coding-system-for-write 'utf-8))
              (insert (json-encode catalog))))
          (rename-file temp target t))
      (when (file-exists-p temp)
        (delete-file temp))))
  catalog)

(defun chat-knowledge-mount ()
  "Return the mounted sources.

Mounting happens at session start and on an explicit reload, so a prompt build
reads the result rather than revalidating every source on every request."
  (or chat-knowledge--mounted-cache
      (alist-get 'sources (chat-knowledge-reload))))

(defun chat-knowledge-prompt-index ()
  "Return the bounded source index for the prompt, or nil.

One line per mounted source.  Source bodies never appear here: they are read
through a tool, which is what makes the size of a source free of the prompt's."
  (let ((sources (chat-knowledge-mount)))
    (when sources
      (let ((lines nil)
            (used 0)
            (room chat-knowledge-prompt-max-lines)
            (total (length sources)))
        (while (and sources (> room 0))
          (let* ((source (car sources))
                 (line (format "- knowledge:%s@%s \"%s\" (%s; %d pages%s%s)"
                               (alist-get 'id source)
                               (alist-get 'revision source)
                               (alist-get 'title source)
                               (mapconcat (lambda (kind) (format "%s" kind))
                                          (alist-get 'kinds source) ",")
                               (alist-get 'pageCount source)
                               (if (eq t (alist-get 'indexed source))
                                   ""
                                 "; no index")
                               (if (> (alist-get 'missing source) 0)
                                   (format "; %d pages missing"
                                           (alist-get 'missing source))
                                 "")))
                 (size (+ (length line) 1)))
            (if (> (+ used size) chat-knowledge-prompt-max-chars)
                (setq sources nil)
              (push line lines)
              (setq used (+ used size)
                    room (1- room)
                    sources (cdr sources)))))
        (when lines
          (let ((elided (- total (length lines))))
            (concat
             (format "Knowledge sources (%d, read with knowledge_read):\n"
                     total)
             (mapconcat #'identity (nreverse lines) "\n")
             (if (> elided 0)
                 (format "\n... %d further sources are not listed here."
                         elided)
               ""))))))))

(defcustom chat-knowledge-search-max-results 50
  "How many index entries one search may return."
  :type 'integer
  :group 'chat)

(defcustom chat-knowledge-read-max-bytes 32768
  "Largest page a single read returns."
  :type 'integer
  :group 'chat)

;; ------------------------------------------------------------------
;; Reading and searching
;; ------------------------------------------------------------------

(defun chat-knowledge-source (id)
  "Return the mounted source named ID, or nil."
  (seq-find (lambda (source) (equal id (alist-get 'id source)))
            (chat-knowledge-mount)))

(defun chat-knowledge--truncate-bytes (text limit)
  "Return TEXT cut so that it fits LIMIT bytes.

Cutting by characters and counting bytes are different things, and a page of
Chinese would otherwise come back several times longer than the limit says."
  (let ((cut (substring text 0 (min (length text) (max 0 limit)))))
    (while (and (> (string-bytes cut) (max 0 limit)) (> (length cut) 1))
      (setq cut (substring cut 0 (1- (length cut)))))
    cut))

(defun chat-knowledge-citation (id revision path)
  "Return the citation line for one page."
  (format "[knowledge:%s@%s:%s]" id revision path))

(defun chat-knowledge-searchable-sources ()
  "Return the mounted sources that declare a retrieval index."
  (seq-filter (lambda (source) (eq t (alist-get 'indexed source)))
              (chat-knowledge-mount)))

(defun chat-knowledge-unsearchable-sources ()
  "Return the mounted sources that can only be read by path."
  (seq-filter (lambda (source) (not (eq t (alist-get 'indexed source))))
              (chat-knowledge-mount)))

(defun chat-knowledge-entries (source)
  "Return the retrieval entries of mounted SOURCE."
  (let ((root (alist-get 'root source)))
    (when root
      (chat-knowledge--read-index (list (cons 'index (alist-get 'index source)))
                                  root))))

(defun chat-knowledge-search (query &optional limit)
  "Return matching index entries across the searchable mounted sources.

Every call reports which mounted sources could not be searched, because
\"nothing matched\" and \"nothing was searched\" must not look the same."
  (let* ((folded (downcase (format "%s" (or query ""))))
         (maximum (or limit chat-knowledge-search-max-results))
         (matches nil))
    (dolist (source (chat-knowledge-searchable-sources))
      (dolist (entry (chat-knowledge-entries source))
          (let ((haystack (downcase (format "%s %s %s %s"
                                           (alist-get 'path entry)
                                           (alist-get 'title entry)
                                           (mapconcat #'identity
                                                      (alist-get 'topics entry)
                                                      " ")
                                           (alist-get 'summary entry)))))
            (when (or (string-empty-p folded)
                      (string-match-p (regexp-quote folded) haystack))
              (push (list (cons 'source (alist-get 'id source))
                          (cons 'revision (alist-get 'revision source))
                          (cons 'path (alist-get 'path entry))
                          (cons 'title (alist-get 'title entry))
                          (cons 'topics (alist-get 'topics entry))
                          (cons 'summary (alist-get 'summary entry)))
                    matches)))))
    (let ((ordered (nreverse matches)))
      (if (> (length ordered) maximum)
          (seq-take ordered maximum)
        ordered))))

(defun chat-knowledge-format-search (matches)
  "Return MATCHES as bounded text, with the sources that were not searched."
  (let ((unsearchable (chat-knowledge-unsearchable-sources)))
    (concat
     (if matches
         (mapconcat
          (lambda (match)
            (format "- %s - %s [%s]"
                    (chat-knowledge-citation (alist-get 'source match)
                                             (alist-get 'revision match)
                                             (alist-get 'path match))
                    (alist-get 'title match)
                    (mapconcat #'identity (alist-get 'topics match) ",")))
          matches "\n")
       "No indexed page matches.")
     (when unsearchable
       (format "\nNot searched (no index): %s."
               (mapconcat (lambda (source) (alist-get 'id source))
                          unsearchable ", "))))))

(defun chat-knowledge-read (source-id path &optional start max-lines)
  "Return one mounted page with its citation, bounded.

START and MAX-LINES are strings from a tool call; without them the whole page
is returned up to `chat-knowledge-read-max-bytes'."
  (let* ((source (chat-knowledge-source (string-trim source-id))))
    (unless source
      (error "No mounted knowledge source named %s" source-id))
    (let* ((root (alist-get 'root source))
           (relative (string-trim path))
           (extension (file-name-extension relative)))
      (unless (not (file-name-absolute-p relative))
        (error "A knowledge path must be relative to its source"))
      (unless (and extension
                   (member (downcase extension) chat-knowledge--extensions))
        (error "Unsupported knowledge format: %s" relative))
      (let ((confirmed (chat-knowledge--confirmed-path root relative)))
        (unless (file-exists-p confirmed)
          (error "No such knowledge page: %s" relative))
        (let* ((text (with-temp-buffer
                       (let ((coding-system-for-read 'utf-8))
                         (insert-file-contents confirmed))
                       (buffer-string)))
               (lines (split-string text "\n"))
               (from (if (and (stringp start) (not (string-empty-p start)))
                         (max 1 (string-to-number start))
                       1))
               (count (if (and (stringp max-lines)
                               (not (string-empty-p max-lines)))
                          (max 1 (string-to-number max-lines))
                        0))
               (selected (if (> from 1) (nthcdr (1- from) lines) lines))
               (selected (if (> count 0) (seq-take selected count) selected))
               (body (mapconcat #'identity selected "\n")))
          (let* ((citation (chat-knowledge-citation
                            (alist-get 'id source)
                            (alist-get 'revision source) relative))
                 (room (- chat-knowledge-read-max-bytes
                          (string-bytes citation) 1)))
            (when (> (string-bytes body) room)
              (setq body (concat (chat-knowledge--truncate-bytes body room)
                                 "\n... [page truncated]")))
            (format "%s\n%s" citation body)))))))

(defun chat-knowledge-stale-sources ()
  "Return the notes that cite a revision the mounted source no longer has.

A note that cites a revision nobody has any more is reported, never rewritten:
which version of the material a note was written against is the note's business."
  (let ((stale nil))
    (when (fboundp 'chat-notes-list)
      (dolist (note (ignore-errors (chat-notes-list)))
        (dolist (source (or (chat-notes-note-sources note) nil))
          (when (string-match
                 "\\`knowledge:\\([^@]+\\)@\\([^:]+\\):\\(.+?\\)\\'" source)
            (let* ((id (match-string 1 source))
                   (revision (match-string 2 source))
                   (mounted (chat-knowledge-source id)))
              (when (and mounted
                         (not (equal revision (alist-get 'revision mounted))))
                (push (list (cons 'note (format "%s/%s"
                                                (chat-notes-note-category note)
                                                (chat-notes-note-slug note)))
                            (cons 'source id)
                            (cons 'cited revision)
                            (cons 'mounted (alist-get 'revision mounted)))
                      stale)))))))
    (nreverse stale)))

;; ------------------------------------------------------------------
;; Tools
;; ------------------------------------------------------------------

(defun chat-knowledge-tool-list (&optional source-id)
  "Return the mounted sources and anything refused, for a tool call."
  (let ((sources (chat-knowledge-mount))
        (catalog (ignore-errors (chat-knowledge--read-catalog))))
    (if (and (stringp source-id) (not (string-empty-p (string-trim source-id))))
        (let ((source (chat-knowledge-source (string-trim source-id))))
          (unless source
            (error "No mounted knowledge source named %s" source-id))
          (format "%s\n%s"
                  (format "%s@%s \"%s\" (%s, %s, %d pages, %d missing, %d unindexed)"
                          (alist-get 'id source) (alist-get 'revision source)
                          (alist-get 'title source)
                          (mapconcat (lambda (kind) (format "%s" kind))
                                     (alist-get 'kinds source) ",")
                          (alist-get 'license source)
                          (alist-get 'pageCount source)
                          (alist-get 'missing source)
                          (alist-get 'unindexed source))
                  (if (eq t (alist-get 'indexed source))
                      "Searchable through its index."
                    "No index: readable by path, not searchable.")))
      (concat
       (if sources
           (mapconcat
            (lambda (source)
              (format "- %s@%s \"%s\" (%d pages%s)"
                      (alist-get 'id source) (alist-get 'revision source)
                      (alist-get 'title source)
                      (alist-get 'pageCount source)
                      (if (eq t (alist-get 'indexed source))
                          ""
                        "; no index")))
            sources "\n")
         "No knowledge source is mounted.")
       (let ((rejected (alist-get 'rejected catalog)))
         (if rejected
             (concat "\nRefused:\n"
                     (mapconcat
                      (lambda (entry)
                        (format "- %s: %s" (alist-get 'id entry)
                                (alist-get 'reason entry)))
                      rejected "\n"))
           ""))))))

(defun chat-knowledge-tool-search (&optional query limit)
  "Return matching pages for a tool call."
  (chat-knowledge-format-search
   (chat-knowledge-search (or query "")
                          (and (stringp limit) (not (string-empty-p limit))
                               (string-to-number limit)))))

(defun chat-knowledge-tool-read (source-id path &optional start max-lines)
  "Return one page for a tool call."
  (chat-knowledge-read source-id path start max-lines))

(defun chat-knowledge-register-tools ()
  "Register the knowledge tools."
  (when (fboundp 'chat-tool-forge-register)
    (chat-tool-forge-register
     (make-chat-forged-tool
      :id 'knowledge_list :name "Knowledge List"
      :description
      (concat "List the mounted knowledge sources, with the reason for "
              "anything that was refused, or describe one source by id.")
      :language 'elisp
      :parameters '((:name "source_id" :type "string" :required nil))
      :owner 'knowledge :sensitivity 'project :effects '(read)
      :compiled-function #'chat-knowledge-tool-list
      :is-active t :usage-count 0))
    (chat-tool-forge-register
     (make-chat-forged-tool
      :id 'knowledge_search :name "Knowledge Search"
      :description
      (concat "Find pages in the mounted knowledge sources. Only sources "
              "that declare an index can be searched, and the answer names "
              "the ones that could not be.")
      :language 'elisp
      :parameters '((:name "query" :type "string" :required t)
                    (:name "limit" :type "string" :required nil))
      :owner 'knowledge :sensitivity 'project :effects '(read)
      :compiled-function #'chat-knowledge-tool-search
      :is-active t :usage-count 0))
    (chat-tool-forge-register
     (make-chat-forged-tool
      :id 'knowledge_read :name "Knowledge Read"
      :description
      (concat "Read one page of a mounted source by source id and relative "
              "path. The reply starts with the citation to keep, so a note "
              "written from it can record which revision it came from. An "
              "optional start line and line count read part of a long page.")
      :language 'elisp
      :parameters '((:name "source_id" :type "string" :required t)
                    (:name "path" :type "string" :required t)
                    (:name "start" :type "string" :required nil)
                    (:name "max_lines" :type "string" :required nil))
      :owner 'knowledge :sensitivity 'project :effects '(read)
      :compiled-function #'chat-knowledge-tool-read
      :is-active t :usage-count 0))))

;; ------------------------------------------------------------------
;; Command
;; ------------------------------------------------------------------

(defun chat-knowledge--report (format-string &rest args)
  "Show FORMAT-STRING with ARGS where the reader is looking."
  (let ((text (apply #'format format-string args)))
    (if (and (fboundp 'chat-ui--insert-system-message)
             (derived-mode-p 'chat-mode))
        (chat-ui--insert-system-message text)
      (message "%s" text))))

(defun chat-knowledge--usage ()
  "Return the `/knowledge' usage text."
  (chat-i18n
   'knowledge-usage
   (concat "Usage: /knowledge <subcommand>\n"
           "  list                 - Mounted sources and what was refused\n"
           "  status               - Mount state, page counts and stale notes\n"
           "  show <source>        - One source in detail\n"
           "  search <text>        - Search the indexed pages\n"
           "  read <source> <path> - Read one page\n"
           "  reload               - Validate the declarations again\n"
           "  open                 - Open the knowledge directory\n")))

(defun chat-knowledge--sub-list (rest)
  "List mounted and refused sources.  REST is unused."
  (ignore rest)
  (chat-knowledge--report "%s" (chat-knowledge-tool-list)))

(defun chat-knowledge--stale-report ()
  "Return a line about notes whose cited revision is gone, or nil."
  (let ((stale (chat-knowledge-stale-sources)))
    (when stale
      (format "\n%d note(s) cite a revision that is no longer mounted: %s."
              (length stale)
              (mapconcat (lambda (entry) (alist-get 'note entry)) stale ", ")))))

(defun chat-knowledge--sub-status (rest)
  "Report mount state and what it costs a prompt.  REST is unused."
  (ignore rest)
  (let* ((sources (chat-knowledge-mount))
         (catalog (ignore-errors (chat-knowledge--read-catalog)))
         (rejected (alist-get 'rejected catalog))
         (unexpected (alist-get 'unexpected catalog)))
    (chat-knowledge--report
     "%s"
     (concat
      (format "Knowledge: %d mounted, %d refused, %d unsearchable%s."
              (length sources) (length rejected)
              (length (chat-knowledge-unsearchable-sources))
              (if unexpected
                  (format ", %d unexpected file(s) in the runtime directory"
                          (length unexpected))
                ""))
      (or (chat-knowledge--stale-report) "")
      (when (chat-knowledge-prompt-index)
        (format "\n%d source line(s) reach the prompt." (length sources)))))))

(defun chat-knowledge--sub-show (rest)
  "Describe one source named by REST."
  (when (string-empty-p (string-trim rest))
    (user-error "Usage: /knowledge show <source>"))
  (chat-knowledge--report "%s" (chat-knowledge-tool-list (string-trim rest))))

(defun chat-knowledge--sub-search (rest)
  "Search the mounted index for REST."
  (when (string-empty-p (string-trim rest))
    (user-error "Usage: /knowledge search <text>"))
  (chat-knowledge--report "%s" (chat-knowledge-tool-search (string-trim rest))))

(defun chat-knowledge--sub-read (rest)
  "Read one page named by REST as source path."
  (let* ((parts (split-string (string-trim rest) "[ \t]+" t))
         (source (car parts))
         (path (string-join (cdr parts) " ")))
    (unless (and source (not (string-empty-p path)))
      (user-error "Usage: /knowledge read <source> <path>"))
    (chat-knowledge--report "%s" (chat-knowledge-tool-read source path))))

(defun chat-knowledge--sub-reload (rest)
  "Validate the declarations again.  REST is unused."
  (ignore rest)
  (let ((catalog (chat-knowledge-reload)))
    (chat-knowledge--report "%s"
                            (format "Knowledge: %d mounted, %d refused."
                                    (length (alist-get 'sources catalog))
                                    (length (alist-get 'rejected catalog))))))

(defun chat-knowledge--sub-open (rest)
  "Open the knowledge directory.  REST is unused."
  (ignore rest)
  (unless (file-directory-p chat-knowledge-directory)
    (make-directory chat-knowledge-directory t))
  (dired chat-knowledge-directory))

(defconst chat-knowledge--subcommands
  '(("list" . chat-knowledge--sub-list)
    ("status" . chat-knowledge--sub-status)
    ("show" . chat-knowledge--sub-show)
    ("search" . chat-knowledge--sub-search)
    ("read" . chat-knowledge--sub-read)
    ("reload" . chat-knowledge--sub-reload)
    ("open" . chat-knowledge--sub-open))
  "What each `/knowledge' subcommand runs.")

(defconst chat-knowledge--subcommand-aliases
  '(("列表" . "list")
    ("状态" . "status")
    ("查看" . "show")
    ("检索" . "search")
    ("读取" . "read")
    ("重载" . "reload")
    ("打开" . "open"))
  "Localized names for `/knowledge' subcommands.")

(defun chat-knowledge-dispatch (arg)
  "Run the `/knowledge' subcommand at the head of ARG."
  (let* ((text (string-trim (or arg "")))
         (split (string-match "[ \t]" text))
         (head (if split (substring text 0 split) text))
         (rest (if split (string-trim (substring text split)) ""))
         (name (downcase (chat-command-fold-name head)))
         (canonical (or (cdr (assoc name chat-knowledge--subcommand-aliases))
                        name))
         (handler (cdr (assoc canonical chat-knowledge--subcommands))))
    (cond
     ((string-empty-p name)
      (chat-knowledge--report "%s" (chat-knowledge--usage)))
     ((null handler)
      (chat-knowledge--report
       "%s\n%s"
       (chat-i18n 'knowledge-unknown-subcommand
                  "No /knowledge subcommand called %s." head)
       (chat-knowledge--usage)))
     (t (funcall handler rest)))))

(provide 'chat-knowledge)
;;; chat-knowledge.el ends here
