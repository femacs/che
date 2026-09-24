;;; chat-notes.el --- Topical notes that trade speed for capacity -*- lexical-binding: t; -*-

;; Copyright (C) 2026 chat.el contributors
;; License: 1PL (One Public License) - https://license.pub/1pl/

;; Author: chat.el contributors
;; Keywords: chat, notes

;; This file is not part of GNU Emacs.

;;; Commentary:

;; A note is one Markdown file under one category, plus one derived index.
;; Notes are the large half of what a run keeps: they hold the experience, the
;; lessons, the information, the comparison and the synthesis that would be too
;; long for memory, and nothing about them decays.
;;
;; Two rules shape the whole module.
;;
;; The files are the truth.  The index is a cache that can be deleted and
;; rebuilt, it carries no timestamp so that rebuilding it over unchanged notes
;; is byte-identical, and a rebuild never writes a note.
;;
;; The machine-readable fields live in one JSON comment on the first line.
;; A note without that line is still a note: the title comes from the first
;; non-empty line and the rest is empty, which is one deterministic outcome per
;; input rather than a guess.  A header that exists and is wrong is reported as
;; invalid instead of being repaired silently.
;;
;; Retrieval is deliberately slower than memory's: the index narrows, the
;; bodies are scanned, and there is no embedding or remote service anywhere.

;;; Code:

(require 'cl-lib)
(require 'json)
(require 'seq)
(require 'subr-x)

(defconst chat-notes--index-fields '(notes)
  "Exact fields in the derived notes index.")

(defconst chat-notes--index-entry-fields
  '(path category slug title kind topics sources bytes lines mtime backlinks
    header headerError)
  "Exact fields in one index entry.")

(defconst chat-notes--required-index-entry-fields
  '(path category slug title kind topics sources bytes lines mtime backlinks
    header)
  "Fields every index entry always carries; `headerError' only for invalid ones.")

(defconst chat-notes--header-fields
  '(title kind topics created updated sources)
  "Exact fields in a note's JSON comment header.")

(defconst chat-notes--kinds
  '(note lesson experience reference entity concept source comparison synthesis)
  "Closed set of note kinds.")

(defcustom chat-notes-directory (expand-file-name "notes/" "~/.chat/")
  "Directory holding note files and their derived index."
  :type 'directory
  :group 'chat)

(defcustom chat-notes-index-file-name "index.json"
  "Name of the derived index inside `chat-notes-directory'."
  :type 'string
  :group 'chat)

(defcustom chat-notes-note-max-chars 200000
  "Longest note body a write accepts.

A note larger than this is a book, and a book belongs in a knowledge source."
  :type 'integer
  :group 'chat)

(defcustom chat-notes-search-max-results 50
  "How many notes one search may return."
  :type 'integer
  :group 'chat)

(defcustom chat-notes-index-max-lines 60
  "How many note lines the prompt index may carry."
  :type 'integer
  :group 'chat)

(defcustom chat-notes-index-max-chars 2400
  "How many characters the prompt index may occupy."
  :type 'integer
  :group 'chat)

(defcustom chat-notes-topic-max-chars 32
  "Longest single topic label."
  :type 'integer
  :group 'chat)

(defcustom chat-notes-topics-max 12
  "How many topics one note may declare."
  :type 'integer
  :group 'chat)

;; ------------------------------------------------------------------
;; Names
;; ------------------------------------------------------------------

(defun chat-notes--valid-category-p (category)
  "Return non-nil when CATEGORY is a valid structural key.

Categories are ASCII on purpose: they sort and they appear in the prompt index,
so they have to be comparable without a locale.  The vocabulary a person wants
belongs in topics, which are free text.

The match is case-sensitive because the key is structure, not prose: without
that, case folding would quietly accept `Build' and file it beside `build'."
  (and (stringp category)
       (let ((length (length category))
             (case-fold-search nil))
         (and (>= length 1) (<= length 32)
              (string-match-p "\\`[a-z0-9]+\\(?:-[a-z0-9]+\\)*\\'"
                              category)))))

(defun chat-notes--assert-category (category)
  "Return CATEGORY when it is valid, or refuse it."
  (unless (chat-notes--valid-category-p category)
    (error "Invalid note category: %S" category))
  category)

(defun chat-notes--slug (title)
  "Return the deterministic slug for TITLE.

Letters and digits of any script survive; every other run becomes one hyphen.
The result is normalized to NFC and capped by codepoints, so the same title
always names the same file."
  (let* ((normalized (if (fboundp 'string-to-nfc)
                         (string-to-nfc (format "%s" (or title "")))
                       (format "%s" (or title ""))))
         (lowered (downcase normalized))
         (dashed (replace-regexp-in-string
                  "[^[:alnum:]]+" "-" lowered))
         (trimmed (string-trim dashed "-+" "-+"))
         (capped (if (> (length trimmed) 64)
                     (substring trimmed 0 64)
                   trimmed)))
    (if (string-empty-p capped) "note" capped)))

(defun chat-notes-file-path (category slug)
  "Return the file path for CATEGORY and SLUG."
  (expand-file-name
   (concat (chat-notes--assert-category category)
           "/" slug ".md")
   chat-notes-directory))

(defun chat-notes--unique-slug (category title)
  "Return a slug for TITLE in CATEGORY that no note occupies yet."
  (let* ((base (chat-notes--slug title))
         (candidate base)
         (suffix 1))
    (while (file-exists-p (chat-notes-file-path category candidate))
      (setq suffix (1+ suffix)
            candidate (format "%s-%d" base suffix)))
    candidate))

;; ------------------------------------------------------------------
;; Header
;; ------------------------------------------------------------------

(defconst chat-notes--header-regexp
  "\\`<!--[ \t]*chat-note:[ \t]*\\(.*\\)-->[ \t]*\n?"
  "Shape of the first-line JSON comment header.")

(defun chat-notes--assert-fields (data expected label)
  "Require DATA to carry exactly EXPECTED fields for LABEL.

A note or index with a field this build does not know is reported rather than
partly read: the shape of a record is a contract, not a suggestion."
  (unless (and (listp data) data (seq-every-p #'consp data))
    (error "Invalid %s: expected an object" label))
  (let ((actual (mapcar #'car data)))
    (unless (and (= (length actual) (length expected))
                 (= (length actual)
                    (length (delete-dups (copy-sequence actual))))
                 (null (cl-set-exclusive-or actual expected :test #'equal)))
      (error "Invalid %s fields: %S (required: %S)" label actual expected)))
  data)

(defun chat-notes--encode-header (header)
  "Return HEADER as the first-line comment."
  (concat "<!-- chat-note: " (json-encode header) " -->\n"))

(defun chat-notes--decode-header (text)
  "Return (STATE HEADER REST) for note TEXT.

STATE is `valid', `absent' or `invalid'; HEADER carries the decoded fields for
`valid' and the failure reason as `:error' for `invalid'.  REST is the body."
  (if (not (string-match chat-notes--header-regexp text))
      (list 'absent nil text)
    (let* ((raw (match-string 1 text))
           (rest (substring text (match-end 0))))
      (condition-case err
          (let* ((json-object-type 'alist)
                 (json-array-type 'list)
                 (json-key-type 'keyword)
                 (data (json-read-from-string raw)))
            (list 'valid (chat-notes--validate-header data) rest))
        (error
         (list 'invalid (list :error (error-message-string err)) rest))))))

(defun chat-notes--key-symbol (key)
  "Return KEY as a plain symbol, accepting a keyword or a string."
  (cond ((symbolp key)
         (intern (string-remove-prefix ":" (symbol-name key))))
        ((stringp key) (intern key))
        (t (error "Invalid note header key: %S" key))))

(defun chat-notes--validate-header (data)
  "Validate decoded header DATA and return it with keyword keys.

Keys are normalized before the field set is checked, because a header written
by this build and a header read back from JSON disagree about the colon and
nothing else."
  (setq data (mapcar (lambda (pair)
                       (cons (chat-notes--key-symbol (car pair)) (cdr pair)))
                     data))
  (chat-notes--assert-fields data chat-notes--header-fields "note header")
  (let ((title (alist-get 'title data))
        (kind (alist-get 'kind data))
        (topics (alist-get 'topics data))
        (sources (alist-get 'sources data)))
    (unless (and (stringp title) (not (string-empty-p (string-trim title)))
                 (<= (length title) 200))
      (error "Note title is missing or too long"))
    (unless (memq (chat-notes--kind-symbol kind) chat-notes--kinds)
      (error "Unsupported note kind: %S" kind))
    (unless (listp topics)
      (error "Note topics must be a list"))
    (when (> (length topics) chat-notes-topics-max)
      (error "Note declares more than %d topics" chat-notes-topics-max))
    (dolist (topic topics)
      (unless (and (stringp topic)
                   (not (string-empty-p (string-trim topic)))
                   (<= (length topic) chat-notes-topic-max-chars))
        (error "Invalid note topic: %S" topic)))
    (unless (listp sources)
      (error "Note sources must be a list"))
    (dolist (source sources)
      (unless (chat-notes--valid-source-reference-p source)
        (error "Invalid note source reference: %S" source)))
    (list (cons 'title title)
          (cons 'kind (chat-notes--kind-symbol kind))
          (cons 'topics (delete-dups (copy-sequence topics)))
          (cons 'created (alist-get 'created data))
          (cons 'updated (alist-get 'updated data))
          (cons 'sources (delete-dups (copy-sequence sources))))))

(defun chat-notes--kind-symbol (kind)
  "Return KIND as a symbol when it names one."
  (cond ((symbolp kind) kind)
        ((stringp kind) (intern kind))
        (t nil)))

(defun chat-notes--valid-source-reference-p (source)
  "Return non-nil when SOURCE is one of the four contracted reference forms."
  (and (stringp source)
       (let ((case-fold-search nil))
         (or (string-match-p "\\`memory:[^[:space:]]+\\'" source)
             (string-match-p
              "\\`knowledge:[^[:space:]@]+@[^[:space:]:]+:[^[:space:]]+\\'"
              source)
             (string-match-p "\\`note:[a-z0-9-]+/[^[:space:]]+\\'" source)
             (string-match-p "\\`user:[^[:space:]]+\\'" source)))))

(defun chat-notes--derive-title (body)
  "Return the title a headerless note gets from BODY."
  (let* ((lines (split-string body "\n"))
         (first (seq-find (lambda (line)
                            (not (string-empty-p (string-trim line))))
                          lines)))
    (if first
        (let ((trimmed (string-trim first)))
          (if (> (length trimmed) 120) (substring trimmed 0 120) trimmed))
      "")))

;; ------------------------------------------------------------------
;; Files
;; ------------------------------------------------------------------

(defun chat-notes-index-path ()
  "Return the derived index path."
  (expand-file-name chat-notes-index-file-name chat-notes-directory))

(defun chat-notes--note-files ()
  "Return every note file, sorted, ignoring anything else in the directory."
  (when (file-directory-p chat-notes-directory)
    (sort
     (seq-filter
      (lambda (path)
        (and (string-suffix-p ".md" path)
             (not (file-directory-p path))
             ;; Exactly one category level, and no hidden entries.
             (string-match-p "\\`[^/]+/[^/]+\\.md\\'" 
                            (file-relative-name path chat-notes-directory))
             (not (string-match-p "/\\." (file-relative-name
                                            path chat-notes-directory)))))
      (directory-files-recursively chat-notes-directory "" t))
     #'string<)))

(defun chat-notes--category-of (path)
  "Return the category PATH is filed under."
  (let ((relative (file-relative-name path chat-notes-directory)))
    (car (split-string relative "/"))))

(defun chat-notes--atomic-write (path text)
  "Write TEXT to PATH through a temporary file in the same directory."
  (make-directory (file-name-directory path) t)
  (let ((temp (make-temp-file
               (expand-file-name ".chat-note-" (file-name-directory path)))))
    (unwind-protect
        (progn
          (with-temp-file temp
            (let ((coding-system-for-write 'utf-8))
              (insert text)))
          (rename-file temp path t))
      (when (file-exists-p temp)
        (delete-file temp)))))

(defun chat-notes--read-file (path)
  "Return the raw text of PATH."
  (with-temp-buffer
    (insert-file-contents path)
    (buffer-string)))

(defun chat-notes--mtime-ms (path)
  "Return PATH's modification time in milliseconds, or nil."
  (let ((attributes (file-attributes path)))
    (when (nth 5 attributes)
      (round (* 1000 (float-time (nth 5 attributes)))))))

;; ------------------------------------------------------------------
;; Notes
;; ------------------------------------------------------------------

(cl-defstruct (chat-notes-note (:constructor chat-notes-note-create))
  "One note as the store sees it."
  path category slug title kind topics sources header body state error created
  updated bytes lines mtime)

(defun chat-notes--note-from-file (path)
  "Return the note record for PATH, whether or not its header is valid."
  (let* ((raw (chat-notes--read-file path))
         (decoded (chat-notes--decode-header raw))
         (state (nth 0 decoded))
         (header (nth 1 decoded))
         (body (nth 2 decoded))
         (slug (file-name-base path)))
    (chat-notes-note-create
     :path path
     :category (chat-notes--category-of path)
     :slug slug
     :title (pcase state
              ('valid (alist-get 'title header))
              (_ (chat-notes--derive-title raw)))
     :kind (pcase state
             ('valid (alist-get 'kind header))
             (_ 'note))
     :topics (and (eq state 'valid) (alist-get 'topics header))
     :sources (and (eq state 'valid) (alist-get 'sources header))
     :header (and (eq state 'valid) header)
     :body body
     :state state
     :error (and (eq state 'invalid) (plist-get header :error))
     :created (and (eq state 'valid) (alist-get 'created header))
     :updated (and (eq state 'valid) (alist-get 'updated header))
     :bytes (string-bytes raw)
     :lines (length (split-string raw "\n"))
     :mtime (chat-notes--mtime-ms path))))

(defun chat-notes-list ()
  "Return every note in the store, in category order.

Files are the truth, so this reads them: the index exists to answer questions
without reading every body, not to become a second source of truth."
  (mapcar #'chat-notes--note-from-file (chat-notes--note-files)))

(defun chat-notes-get (category slug)
  "Return the note at CATEGORY and SLUG, or nil."
  (let ((path (chat-notes-file-path category slug)))
    (when (file-exists-p path)
      (chat-notes--note-from-file path))))

(defun chat-notes-read (category slug)
  "Return the body of the note at CATEGORY and SLUG."
  (let ((note (chat-notes-get category slug)))
    (unless note
      (error "No note at %s/%s" category slug))
    (chat-notes-note-body note)))

;; ------------------------------------------------------------------
;; Index
;; ------------------------------------------------------------------

(defun chat-notes--relative-path (path)
  "Return PATH relative to the notes directory.

The index describes the store, not this machine: absolute paths would make it
depend on where the store happens to live."
  (file-relative-name path chat-notes-directory))

(defun chat-notes--backlinks (notes)
  "Return an alist of relative note path to the relative paths linking to it."
  (let ((by-name (make-hash-table :test 'equal))
        (backlinks (make-hash-table :test 'equal)))
    (dolist (note notes)
      (puthash (format "%s/%s" (chat-notes-note-category note)
                       (chat-notes-note-slug note))
               note by-name)
      ;; A link may name a note by its slug alone or with its category.
      (unless (gethash (chat-notes-note-slug note) by-name)
        (puthash (chat-notes-note-slug note) note by-name)))
    (dolist (note notes)
      (let ((seen nil))
        (let ((rest (chat-notes-note-body note)))
          (while (string-match "\\[\\[\\([^]]+\\)\\]\\]" rest)
            (let* ((target (string-trim (match-string 1 rest)))
                   (found (gethash target by-name)))
              (when (and found (not (member target seen)))
                (push target seen)
                (let ((owner (chat-notes--relative-path
                              (chat-notes-note-path found))))
                  (puthash owner
                           (cons (chat-notes--relative-path
                                  (chat-notes-note-path note))
                                 (gethash owner backlinks))
                           backlinks))))
            (setq rest (substring rest (match-end 0)))))))
    (cl-loop for path being the hash-keys of backlinks using (hash-value paths)
             collect (cons path (sort (delete-dups paths) #'string<)))))

(defun chat-notes--index-entry (note backlinks)
  "Return the index entry for NOTE with BACKLINKS."
  (let ((entry
         (list (cons 'path (file-relative-name (chat-notes-note-path note)
                                               chat-notes-directory))
               (cons 'category (chat-notes-note-category note))
               (cons 'slug (chat-notes-note-slug note))
               (cons 'title (chat-notes-note-title note))
               (cons 'kind (symbol-name (chat-notes-note-kind note)))
               (cons 'topics (or (chat-notes-note-topics note) nil))
               (cons 'sources (or (chat-notes-note-sources note) nil))
               (cons 'bytes (chat-notes-note-bytes note))
               (cons 'lines (chat-notes-note-lines note))
               (cons 'mtime (chat-notes-note-mtime note))
               (cons 'backlinks (cdr (assoc (chat-notes--relative-path
                                             (chat-notes-note-path note))
                                            backlinks)))
               (cons 'header (symbol-name (chat-notes-note-state note))))))
    (if (chat-notes-note-error note)
        (append entry (list (cons 'headerError (chat-notes-note-error note))))
      entry)))

(defun chat-notes-index-build ()
  "Build the index document from the note files."
  (let* ((notes (chat-notes-list))
         (backlinks (chat-notes--backlinks notes)))
    (list (cons 'notes
                (mapcar (lambda (note)
                          (chat-notes--index-entry note backlinks))
                        (sort notes
                              (lambda (left right)
                                (let ((lc (chat-notes-note-category left))
                                      (rc (chat-notes-note-category right)))
                                  (if (equal lc rc)
                                      (string< (chat-notes-note-slug left)
                                               (chat-notes-note-slug right))
                                    (string< lc rc)))))))))) 

(defun chat-notes-index-rebuild ()
  "Rewrite the derived index and return it.

The index carries no timestamp, so rebuilding it over unchanged notes writes
the same bytes.  No note file is touched here."
  (let* ((document (chat-notes-index-build))
         (text (concat (json-encode document) "\n")))
    (chat-notes--atomic-write (chat-notes-index-path) text)
    document))

(defun chat-notes-index ()
  "Return the index, rebuilding it when it is missing or unreadable.

A corrupt index is rebuilt rather than reported as an error: it is a cache, and
the files it describes are intact."
  (let ((path (chat-notes-index-path)))
    (if (not (file-exists-p path))
        (chat-notes-index-rebuild)
      (condition-case nil
          (let* ((json-object-type 'alist)
                 (json-array-type 'list)
                 (json-key-type 'symbol)
                 (data (json-read-file path)))
            (chat-notes--assert-fields data chat-notes--index-fields
                                       "notes index")
            data)
        (error (chat-notes-index-rebuild))))))

;; ------------------------------------------------------------------
;; Search
;; ------------------------------------------------------------------

(defun chat-notes--folded (text)
  "Return TEXT folded for comparison."
  (downcase (format "%s" (or text ""))))

(defun chat-notes--index-matches-p (note query)
  "Return non-nil when NOTE's indexed fields match QUERY."
  (let ((folded (chat-notes--folded query)))
    (or (string-match-p (regexp-quote folded)
                        (chat-notes--folded (chat-notes-note-title note)))
        (string-match-p (regexp-quote folded)
                        (chat-notes--folded (chat-notes-note-slug note)))
        (string-match-p (regexp-quote folded)
                        (chat-notes-note-category note))
        (seq-some (lambda (topic)
                    (string-match-p (regexp-quote folded)
                                    (chat-notes--folded topic)))
                  (chat-notes-note-topics note)))))

(defun chat-notes--body-match-line (note query)
  "Return the first line number in NOTE matching QUERY, or nil."
  (let ((folded (chat-notes--folded query))
        (lines (split-string (chat-notes-note-body note) "\n"))
        (number 1)
        (found nil))
    (while (and lines (not found))
      (when (string-match-p (regexp-quote folded)
                            (chat-notes--folded (car lines)))
        (setq found number))
      (setq lines (cdr lines)
            number (1+ number)))
    found))

(defun chat-notes-search (query &optional limit)
  "Return matching notes for QUERY, indexed hits first.

Ordering is fixed: category, then modification time descending, then slug, so
the same store and the same query always produce the same sequence."
  (let* ((maximum (or limit chat-notes-search-max-results))
         (matches
          (seq-filter
           (lambda (note)
             (or (not (stringp query)) (string-empty-p query)
                 (chat-notes--index-matches-p note query)
                 (chat-notes--body-match-line note query)))
           (chat-notes-list)))
         (ordered
          (sort matches
                (lambda (left right)
                  (let ((lc (chat-notes-note-category left))
                        (rc (chat-notes-note-category right)))
                    (cond ((not (equal lc rc)) (string< lc rc))
                          ((/= (or (chat-notes-note-mtime left) 0)
                               (or (chat-notes-note-mtime right) 0))
                           (> (or (chat-notes-note-mtime left) 0)
                              (or (chat-notes-note-mtime right) 0)))
                          (t (string< (chat-notes-note-slug left)
                                      (chat-notes-note-slug right)))))))))
    (if (> (length ordered) maximum)
        (seq-take ordered maximum)
      ordered)))

;; ------------------------------------------------------------------
;; Writing
;; ------------------------------------------------------------------

(defun chat-notes--assert-note-text (text)
  "Refuse TEXT when it is too long or looks like a credential."
  (when (> (length text) chat-notes-note-max-chars)
    (error "Note exceeds %d characters" chat-notes-note-max-chars))
  (when (and (fboundp 'chat-memory-secret-like-p)
             (chat-memory-secret-like-p text))
    (error "Note looks like a secret and was not persisted")))

(defun chat-notes--compose (header body)
  "Return the file text for HEADER and BODY."
  (concat (if header (chat-notes--encode-header header) "")
          (if (string-suffix-p "\n" body) body (concat body "\n"))))

(cl-defun chat-notes-create
    (category title body &key kind topics sources)
  "Create a note in CATEGORY and return it."
  (chat-notes--assert-category category)
  (let* ((slug (chat-notes--unique-slug category title))
         (path (chat-notes-file-path category slug))
         (now (format-time-string "%Y-%m-%dT%H:%M:%S%z"))
         (header (list (cons 'title title)
                       (cons 'kind (or kind 'note))
                       (cons 'topics (or topics nil))
                       (cons 'created now)
                       (cons 'updated now)
                       (cons 'sources (or sources nil)))))
    (let ((text (chat-notes--compose
                 (chat-notes--validate-header header) body)))
      (chat-notes--assert-note-text text)
      (chat-notes--atomic-write path text))
    (chat-notes--note-from-file path)))

(defun chat-notes-append (category slug text)
  "Append TEXT to the note at CATEGORY and SLUG as a new section.

Nothing already in the file is rewritten: a note is the reader's document as
much as the writer's."
  (let ((note (chat-notes-get category slug)))
    (unless note
      (error "No note at %s/%s" category slug))
    (when (eq (chat-notes-note-state note) 'invalid)
      (error "Note %s/%s has an invalid header: %s"
             category slug (chat-notes-note-error note)))
    (let* ((addition (concat (if (string-suffix-p "\n" text) text (concat text "\n"))))
           (header (copy-sequence (chat-notes-note-header note)))
           (updated (list (cons 'updated
                                (format-time-string "%Y-%m-%dT%H:%M:%S%z")))))
      (chat-notes--assert-note-text addition)
      (dolist (pair updated)
        (setf (alist-get (car pair) header) (cdr pair)))
      (chat-notes--atomic-write
       (chat-notes-note-path note)
       (chat-notes--compose (chat-notes--validate-header header)
                            (concat (chat-notes-note-body note)
                                    (if (string-empty-p
                                         (string-trim (chat-notes-note-body note)))
                                        ""
                                      "\n")
                                    addition)))
      (chat-notes--note-from-file (chat-notes-note-path note)))))

(defun chat-notes-replace (category slug body)
  "Replace the body of the note at CATEGORY and SLUG."
  (let ((note (chat-notes-get category slug)))
    (unless note
      (error "No note at %s/%s" category slug))
    (when (eq (chat-notes-note-state note) 'invalid)
      (error "Note %s/%s has an invalid header: %s"
             category slug (chat-notes-note-error note)))
    (let* ((header (copy-sequence (chat-notes-note-header note))))
      (setf (alist-get 'updated header)
            (format-time-string "%Y-%m-%dT%H:%M:%S%z"))
      (chat-notes--assert-note-text body)
      (chat-notes--atomic-write
       (chat-notes-note-path note)
       (chat-notes--compose (chat-notes--validate-header header) body))
      (chat-notes--note-from-file (chat-notes-note-path note)))))

(defun chat-notes-absorb (category slug memory-ids &optional text)
  "Merge MEMORY-IDS into the note at CATEGORY and SLUG.

The memory items are archived rather than deleted, and their ids become part of
the note's sources, so the detail moved out of memory while the record of where
it came from stayed."
  (let* ((note (chat-notes-get category slug)))
    (unless (and note (eq (chat-notes-note-state note) 'valid))
      (error "Absorbing into a note needs a valid note at %s/%s"
             category slug))
    (let* ((header (copy-sequence (chat-notes-note-header note)))
           (sources (append (chat-notes-note-sources note)
                            (mapcar (lambda (id) (concat "memory:" id))
                                    memory-ids))))
    (setf (alist-get 'sources header) (delete-dups sources)
          (alist-get 'updated header)
          (format-time-string "%Y-%m-%dT%H:%M:%S%z"))
    (when text
      (chat-notes--assert-note-text text))
    (chat-notes--atomic-write
     (chat-notes-note-path note)
     (chat-notes--compose (chat-notes--validate-header header)
                          (if text
                              (concat (chat-notes-note-body note) "\n" text)
                            (chat-notes-note-body note))))
      (when (fboundp 'chat-memory-archive)
        (dolist (id memory-ids)
          (ignore-errors (chat-memory-archive id))))
      (chat-notes--note-from-file (chat-notes-note-path note)))))

;; ------------------------------------------------------------------
;; Prompt index
;; ------------------------------------------------------------------

(defun chat-notes--prompt-line (note)
  "Return the prompt index line for NOTE."
  (let ((topics (chat-notes-note-topics note)))
    (format "- %s/%s - %s%s (%s, %dB)"
            (chat-notes-note-category note)
            (chat-notes-note-slug note)
            (chat-notes-note-title note)
            (if topics
                (format " [topics: %s]" (mapconcat #'identity topics ","))
              "")
            (chat-notes-note-kind note)
            (chat-notes-note-bytes note))))

(defun chat-notes-index-report ()
  "Return the prompt index and the numbers behind it.

The plist carries `:text', the number of `:lines' that made it, the `:total'
number of valid notes, the `:invalid' notes with a broken header, and the
`:elided' count the text itself only hints at.  A prompt that grew has to be
explainable by numbers, not by reading it."
  (let* ((notes (seq-filter
                 (lambda (note) (eq (chat-notes-note-state note) 'valid))
                 (chat-notes-list)))
         (invalid (seq-filter
                   (lambda (note) (eq (chat-notes-note-state note) 'invalid))
                   (chat-notes-list)))
         (ordered
          (sort notes
                (lambda (left right)
                  (let ((lc (chat-notes-note-category left))
                        (rc (chat-notes-note-category right)))
                    (cond ((not (equal lc rc)) (string< lc rc))
                          ((/= (or (chat-notes-note-mtime left) 0)
                               (or (chat-notes-note-mtime right) 0))
                           (> (or (chat-notes-note-mtime left) 0)
                              (or (chat-notes-note-mtime right) 0)))
                          (t (string< (chat-notes-note-slug left)
                                      (chat-notes-note-slug right)))))))))
    (list :text (chat-notes--prompt-index-text ordered)
          :lines (length (or (chat-notes--prompt-index-lines ordered) nil))
          :total (length notes)
          :invalid (length invalid)
          :elided (- (length notes)
                     (length (or (chat-notes--prompt-index-lines ordered)
                                 nil))))))

(defun chat-notes--prompt-index-lines (ordered)
  "Return the lines of the prompt index for ORDERED notes."
  (let ((lines nil)
        (used 0)
        (room chat-notes-index-max-lines))
    (while (and ordered (> room 0))
      (let* ((line (chat-notes--prompt-line (car ordered)))
             (size (+ (length line) 1)))
        (if (> (+ used size) chat-notes-index-max-chars)
            (setq ordered nil)
          (push line lines)
          (setq used (+ used size)
                room (1- room)
                ordered (cdr ordered)))))
    (nreverse lines)))

(defun chat-notes--prompt-index-text (ordered)
  "Return the prompt index text for ORDERED notes, or nil."
  (let* ((lines (chat-notes--prompt-index-lines ordered))
         (elided (- (length ordered) (length lines))))
    (when lines
      (concat
       (format "Notes (%d, index only; use note_search and note_read):\n"
               (length ordered))
       (mapconcat #'identity lines "\n")
       (if (> elided 0)
           (format "\n... %d further notes are not listed here." elided)
         "")))))

(defun chat-notes-prompt-index ()
  "Return the bounded prompt index for the store, or nil.

Only valid notes appear.  The bodies never do: a note is read through a tool,
which is what makes the store's capacity free of the prompt's."
  (plist-get (chat-notes-index-report) :text))

(defun chat-notes--tool-category (category)
  "Return CATEGORY as a string a tool argument can carry."
  (when (or (not (stringp category)) (string-empty-p (string-trim category)))
    (error "A note needs a category"))
  (string-trim category))

(defun chat-notes--tool-topics (topics)
  "Return TOPICS, a comma separated tool argument, as a list."
  (when (and (stringp topics) (not (string-empty-p (string-trim topics))))
    (delete-dups
     (seq-remove #'string-empty-p
                 (mapcar #'string-trim (split-string topics ","))))))

(defun chat-notes-tool-read (category slug)
  "Return one note for a tool call, with its header state."
  (let ((note (chat-notes-get (chat-notes--tool-category category)
                              (string-trim slug))))
    (unless note
      (error "No note at %s/%s" category slug))
    (format "%s/%s [%s, %s, %s]\n%s"
            (chat-notes-note-category note)
            (chat-notes-note-slug note)
            (symbol-name (chat-notes-note-kind note))
            (symbol-name (chat-notes-note-state note))
            (if (chat-notes-note-topics note)
                (mapconcat #'identity (chat-notes-note-topics note) ",")
              "no topics")
            (chat-notes-note-body note))))

(defun chat-notes-tool-write (category title content &optional mode slug kind
                                       topics)
  "Write a note for a tool call and return the outcome.

MODE is `create' unless it says `append' or `replace', in which case SLUG names
the note to extend and the title only has to match when it is the slug source."
  (let* ((category (chat-notes--tool-category category))
         (mode (downcase (string-trim (or mode "create"))))
         (slug (and (stringp slug) (not (string-empty-p (string-trim slug)))
                    (string-trim slug))))
    (pcase mode
      ("append"
       (let ((note (chat-notes-append category (or slug
                                                   (chat-notes--slug title))
                                      content)))
         (format "Appended to note %s/%s."
                 (chat-notes-note-category note)
                 (chat-notes-note-slug note))))
      ("replace"
       (let ((note (chat-notes-replace category (or slug
                                                    (chat-notes--slug title))
                                       content)))
         (format "Replaced note %s/%s."
                 (chat-notes-note-category note)
                 (chat-notes-note-slug note))))
      ((or "create" "")
       (let ((note (chat-notes-create category title content
                                      :kind (and kind
                                                 (not (string-empty-p
                                                       (string-trim kind)))
                                                 (intern (downcase
                                                          (string-trim kind))))
                                      :topics (chat-notes--tool-topics topics))))
         (format "Created note %s/%s."
                 (chat-notes-note-category note)
                 (chat-notes-note-slug note))))
      (_ (error "Unknown note write mode: %s" mode)))))

(defun chat-notes-tool-search (&optional query limit)
  "Return matching notes for a tool call, or say that none matched."
  (let* ((matches (chat-notes-search (or query "")
                                     (and (stringp limit)
                                          (not (string-empty-p limit))
                                          (string-to-number limit))))
         (lines (mapcar (lambda (note)
                          (format "- %s/%s - %s [%s]"
                                  (chat-notes-note-category note)
                                  (chat-notes-note-slug note)
                                  (chat-notes-note-title note)
                                  (symbol-name
                                   (chat-notes-note-state note))))
                        matches)))
    (if lines
        (concat (mapconcat #'identity lines "\n")
                "\nUse note_read with a category and slug to read one.")
      "No note matches.")))

(defun chat-notes-tool-list (&optional category)
  "Return the note index for a tool call, optionally for one CATEGORY."
  (let* ((notes (seq-filter
                 (lambda (note)
                   (or (not (and (stringp category)
                                 (not (string-empty-p
                                       (string-trim category)))))
                       (equal (string-trim category)
                              (chat-notes-note-category note))))
                 (chat-notes-list))))
    (if (null notes)
        "No notes yet."
      (let ((invalid (seq-filter (lambda (note)
                                   (eq (chat-notes-note-state note) 'invalid))
                                 notes)))
        (concat
         (format "%d notes%s.\n" (length notes)
                 (if invalid
                     (format ", %d with an invalid header" (length invalid))
                   ""))
         (mapconcat
          (lambda (note)
            (format "- %s/%s - %s (%s, %s)"
                    (chat-notes-note-category note)
                    (chat-notes-note-slug note)
                    (chat-notes-note-title note)
                    (symbol-name (chat-notes-note-kind note))
                    (symbol-name (chat-notes-note-state note))))
          notes "\n"))))))

(defun chat-notes-register-tools ()
  "Register the note tools."
  (when (fboundp 'chat-tool-forge-register)
    (chat-tool-forge-register
     (make-chat-forged-tool
      :id 'note_read :name "Note Read"
      :description
      (concat "Read one note by category and slug. The system prompt lists "
              "only an index, so this is how a note's body is read. A note "
              "whose header is invalid is still readable here; the reply "
              "says so.")
      :language 'elisp
      :parameters '((:name "category" :type "string" :required t)
                    (:name "slug" :type "string" :required t))
      :owner 'notes :sensitivity 'project :effects '(read)
      :compiled-function #'chat-notes-tool-read
      :is-active t :usage-count 0))
    (chat-tool-forge-register
     (make-chat-forged-tool
      :id 'note_write :name "Note Write"
      :description
      (concat "Write or extend a topical note. Notes are the large half of "
              "what outlives a session: experience, lessons, information, "
              "comparisons and synthesis that would be too long for memory. "
              "Nothing about them decays, so they must stay desensitized: "
              "no project or repository names, paths, hostnames, internal "
              "identifiers or credentials. Prefer what stays true away from "
              "the work that produced it. mode is create by default; use "
              "append to add a section to an existing note without "
              "rewriting it, and replace to rewrite one body. kind is one "
              "of note, lesson, experience, reference, entity, concept, "
              "source, comparison, synthesis. topics is a comma separated "
              "list.")
      :language 'elisp
      :parameters '((:name "category" :type "string" :required t)
                    (:name "title" :type "string" :required t)
                    (:name "content" :type "string" :required t)
                    (:name "mode" :type "string" :required nil)
                    (:name "slug" :type "string" :required nil)
                    (:name "kind" :type "string" :required nil)
                    (:name "topics" :type "string" :required nil))
      :owner 'notes :sensitivity 'project :effects '(write)
      :compiled-function #'chat-notes-tool-write
      :is-active t :usage-count 0))
    (chat-tool-forge-register
     (make-chat-forged-tool
      :id 'note_search :name "Note Search"
      :description
      (concat "Find notes by title, topic, category or body text. Search "
              "narrows by the index first and then scans bodies, so it stays "
              "deterministic and has no embedding behind it.")
      :language 'elisp
      :parameters '((:name "query" :type "string" :required t)
                    (:name "limit" :type "string" :required nil))
      :owner 'notes :sensitivity 'project :effects '(read)
      :compiled-function #'chat-notes-tool-search
      :is-active t :usage-count 0))
    (chat-tool-forge-register
     (make-chat-forged-tool
      :id 'note_list :name "Note List"
      :description
      "List the note index, optionally for one category."
      :language 'elisp
      :parameters '((:name "category" :type "string" :required nil))
      :owner 'notes :sensitivity 'project :effects '(read)
      :compiled-function #'chat-notes-tool-list
      :is-active t :usage-count 0))))

;; ------------------------------------------------------------------
;; Command
;; ------------------------------------------------------------------

(defun chat-notes--report (format-string &rest args)
  "Show FORMAT-STRING with ARGS where the reader is looking."
  (let ((text (apply #'format format-string args)))
    (if (and (fboundp 'chat-ui--insert-system-message)
             (derived-mode-p 'chat-mode))
        (chat-ui--insert-system-message text)
      (message "%s" text))))

(defun chat-notes--usage ()
  "Return the `/notes' usage text."
  (chat-i18n
   'notes-usage
   (concat "Usage: /notes <subcommand>\n"
           "  list                - List the note index\n"
           "  read <category/slug> - Read one note\n"
           "  new <category> <title> - Create a note and edit its body\n"
           "  search <text>       - Find notes by index fields or body\n"
           "  index rebuild       - Rebuild the derived index\n"
           "  open                - Open the notes directory in Dired\n"
           "  ingest <source>     - Distil a knowledge source into a note\n")))

(defun chat-notes--sub-list (rest)
  "List the index, optionally for one category named by REST."
  (let ((category (and (not (string-empty-p (string-trim rest)))
                       (string-trim rest))))
    (chat-notes--report "%s" (chat-notes-tool-list category))))

(defun chat-notes--split-reference (rest)
  "Return the (CATEGORY . SLUG) REST names, or nil."
  (let ((text (string-trim rest)))
    (when (string-match "\\`\\([^/]+\\)/\\([^/]+\\)\\'" text)
      (cons (match-string 1 text) (match-string 2 text)))))

(defun chat-notes--sub-read (rest)
  "Read one note named by REST as category/slug."
  (let ((reference (chat-notes--split-reference rest)))
    (unless reference
      (user-error "Name a note as category/slug"))
    (chat-notes--report "%s"
                        (chat-notes-tool-read (car reference)
                                              (cdr reference)))))

(defun chat-notes--sub-new (rest)
  "Create a note in the category named by REST and open it for editing."
  (let* ((parts (split-string (string-trim rest) "[ \t]+" t))
         (category (car parts))
         (title (string-join (cdr parts) " ")))
    (unless (and category (not (string-empty-p title)))
      (user-error "Usage: /notes new <category> <title>"))
    (let ((note (chat-notes-create category title "")))
      (chat-notes-index-rebuild)
      (find-file (chat-notes-note-path note))
      (chat-notes--report "Created %s/%s."
                          (chat-notes-note-category note)
                          (chat-notes-note-slug note)))))

(defun chat-notes--sub-search (rest)
  "Search the notes for REST."
  (if (string-empty-p (string-trim rest))
      (user-error "Usage: /notes search <text>")
    (chat-notes--report "%s"
                        (chat-notes-tool-search (string-trim rest)))))

(defun chat-notes--sub-index (rest)
  "Rebuild the index.  REST may name the rebuild subcommand."
  (let ((argument (downcase (string-trim rest))))
    (unless (or (string-empty-p argument) (equal argument "rebuild"))
      (user-error "%s" (chat-notes--usage)))
    (let* ((document (chat-notes-index-rebuild))
           (entries (alist-get 'notes document))
           (invalid (seq-count
                     (lambda (entry)
                       (equal "invalid" (cdr (assq 'header entry))))
                     entries)))
      (chat-notes--report "Notes: %d entries indexed, %d with an invalid header."
                          (length entries) invalid))))

(defun chat-notes--sub-open (rest)
  "Open the notes directory.  REST is unused."
  (ignore rest)
  (chat-notes-open))

(defun chat-notes--mounted-source (id)
  "Return the mounted knowledge source named ID, or nil."
  (when (fboundp 'chat-knowledge-source)
    (ignore-errors (chat-knowledge-source id))))

(defun chat-notes--knowledge-refusal (id)
  "Return why the knowledge source ID is not mounted, or nil."
  (when (fboundp 'chat-knowledge-catalog)
    (let ((catalog (ignore-errors (chat-knowledge--read-catalog))))
      (cdr (assq 'reason
                 (seq-find (lambda (entry) (equal id (alist-get 'id entry)))
                           (alist-get 'rejected catalog)))))))

(defun chat-notes--ingest-skeleton (source)
  "Return the note body that maps SOURCE before anything is distilled.

The command writes the map and the citation; the distillation is the model's
work, asked for as a recorded turn so both the request and the tool calls that
answer it end up on screen."
  (let ((pages (and (fboundp 'chat-knowledge-entries)
                    (ignore-errors (chat-knowledge-entries source)))))
    (concat
     (format "Source: %s@%s — %s (%s).\n"
             (alist-get 'id source) (alist-get 'revision source)
             (alist-get 'title source)
             (alist-get 'license source))
     (if pages
         (concat "\nPages:\n"
                 (mapconcat
                  (lambda (entry)
                    (format "- %s — %s"
                            (alist-get 'path entry) (alist-get 'title entry)))
                  pages "\n")
                 "\n\n")
       "\nNo index: read the entry page and then the pages you need by path.\n\n")
     "Distil what is worth keeping, in your own words, and keep the citation:\n")))

(defun chat-notes--sub-ingest (rest)
  "Distil a mounted knowledge source into a note named by REST.

REST is `<source>` or `<source> <category>`.  The note is created with the
source's citation and its page map, and the model is then asked, as a recorded
turn, to read the pages it needs and write what is worth keeping.  Nothing is
fetched from the network and nothing is written into the source."
  (let* ((parts (split-string (string-trim rest) "[ \t]+" t))
         (id (car parts))
         (category (or (cadr parts) "reading"))
         (source (and id (chat-notes--mounted-source id))))
    (cond
     ((or (null id) (string-empty-p id))
      (user-error "Usage: /notes ingest <source> [category]"))
     ((null source)
      (chat-notes--report
       "%s"
       (chat-i18n
        'notes-ingest-unmounted
        (format "No mounted knowledge source called %s%s."
                id
                (if-let ((reason (chat-notes--knowledge-refusal id)))
                    (format " It was refused: %s" reason)
                  "")))))
     (t
      (condition-case err
          (let* ((title (format "%s@%s" (alist-get 'title source)
                                (alist-get 'revision source)))
                 (note (chat-notes-create
                        category title
                        (chat-notes--ingest-skeleton source)
                        :kind 'source
                        :topics (alist-get 'topics source)
                        :sources (list (format "knowledge:%s@%s:%s"
                                               (alist-get 'id source)
                                               (alist-get 'revision source)
                                               (or (alist-get 'entry source)
                                                   "README.md"))))))
            (chat-notes-index-rebuild)
            (chat-notes--report
             "Created %s/%s from %s@%s."
             (chat-notes-note-category note) (chat-notes-note-slug note)
             (alist-get 'id source) (alist-get 'revision source))
            (if (fboundp 'chat-ui--send-user-message)
                (chat-ui--send-user-message
                 (chat-i18n
                  'notes-ingest-request
                  (concat "Distil the knowledge source %s@%s into the note "
                          "%s/%s. Read the pages you need with knowledge_read, "
                          "keep the citation on anything you take from them, "
                          "and use note_write with mode append. Leave out "
                          "anything that is not worth keeping.")
                  (alist-get 'id source) (alist-get 'revision source)
                  (chat-notes-note-category note)
                  (chat-notes-note-slug note)))
              (chat-notes--report
               "%s"
               (chat-i18n 'notes-no-surface
                          "Open a chat buffer to have it distilled."))))
        (error (chat-notes--report "%s" (error-message-string err))))))))

(defconst chat-notes--subcommands
  '(("list" . chat-notes--sub-list)
    ("read" . chat-notes--sub-read)
    ("new" . chat-notes--sub-new)
    ("search" . chat-notes--sub-search)
    ("index" . chat-notes--sub-index)
    ("open" . chat-notes--sub-open)
    ("ingest" . chat-notes--sub-ingest))
  "What each `/notes' subcommand runs.

The handler takes the rest of the line, which may be empty.")

(defconst chat-notes--subcommand-aliases
  '(("列表" . "list")
    ("查看" . "read")
    ("新建" . "new")
    ("检索" . "search")
    ("索引" . "index")
    ("打开" . "open")
    ("导入" . "ingest"))
  "Localized names for `/notes' subcommands.")

(defun chat-notes-dispatch (arg)
  "Run the `/notes' subcommand at the head of ARG.

The subcommand name belongs to this program's vocabulary, so it folds from
fullwidth, matches case-insensitively and accepts a localized alias.  What
follows it is the subcommand's own argument and is passed on untouched: a
category, a title or a phrase is data, and folding data is how you corrupt it."
  (let* ((text (string-trim (or arg "")))
         (split (string-match "[ \t]" text))
         (head (if split (substring text 0 split) text))
         (rest (if split (string-trim (substring text split)) ""))
         (name (downcase (chat-command-fold-name head)))
         (canonical (or (cdr (assoc name chat-notes--subcommand-aliases)) name))
         (handler (cdr (assoc canonical chat-notes--subcommands))))
    (cond
     ((string-empty-p name)
      (chat-notes--report "%s" (chat-notes--usage)))
     ((null handler)
      (chat-notes--report
       "%s\n%s"
       (chat-i18n 'notes-unknown-subcommand
                  "No /notes subcommand called %s." head)
       (chat-notes--usage)))
     (t (funcall handler rest)))))

;;;###autoload
(defun chat-notes-open ()
  "Open the notes directory."
  (interactive)
  (unless (file-directory-p chat-notes-directory)
    (make-directory chat-notes-directory t))
  (dired chat-notes-directory))

;;;###autoload
(defun chat-notes-index-rebuild-command ()
  "Rebuild the derived notes index and report what it found."
  (interactive)
  (let* ((document (chat-notes-index-rebuild))
         (entries (alist-get 'notes document))
         (invalid (seq-count
                   (lambda (entry)
                     (equal "invalid" (cdr (assq 'header entry))))
                   entries)))
    (message "Notes: %d entries indexed, %d with an invalid header."
             (length entries) invalid)))

(provide 'chat-notes)
;;; chat-notes.el ends here
