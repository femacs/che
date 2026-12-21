;;; che-memory-fts.el --- Async sqlite3 FTS5 indexer & pure-Elisp fallback -*- lexical-binding: t; -*-

;;; Commentary:
;; Rebuilds and queries a profile-scoped SQLite FTS5 index asynchronously via
;; `che-host-spawn' without touching caller threads, falling back seamlessly
;; to an equivalent in-memory inverted search when `sqlite3' is absent or the
;; on-disk index has been deleted.

;;; Code:

(require 'cl-lib)
(require 'subr-x)
(require 'che-host)
(require 'che-types)
(require 'che-config)

(defvar che-memory-fts--mem-docs (make-hash-table :test 'equal)
  "Per-profile-dir cached document lists for pure-Elisp fallback search.")

(defun che-memory-fts-db-path (profile &optional root)
  "Return SQLite FTS5 database file path for PROFILE under ROOT."
  (expand-file-name "index.sqlite3"
                    (che-config-profile-subdir profile "memory" root)))

(defun che-memory-fts--sqlite3-bin ()
  "Return path to `sqlite3' executable if installed, or nil."
  (che-host-executable-find "sqlite3"))

(defun che-memory-fts--run-argv (argv timeout-sec done-fn)
  "Run async subprocess ARGV with TIMEOUT-SEC and pass result plist to DONE-FN."
  (let ((out-chunks nil)
        (err-chunks nil)
        (done nil)
        (timer nil)
        (proc nil))
    (setq proc
          (che-host-spawn
           (list :argv argv)
           (lambda (c) (push c out-chunks))
           (lambda (c) (push c err-chunks))
           (lambda (code _sig)
             (unless done
               (setq done t)
               (when timer (che-host-timer-cancel timer))
               (funcall done-fn
                        (list :exit-code (or code 1)
                              :stdout (mapconcat #'identity (nreverse out-chunks) "")
                              :stderr (mapconcat #'identity (nreverse err-chunks) "")))))))
    (setq timer
          (che-host-timer-after
           (or timeout-sec 8.0)
           (lambda ()
             (unless done
               (setq done t)
               (ignore-errors (funcall (plist-get proc :kill)))
               (funcall done-fn (list :exit-code 124 :stdout "" :stderr "timeout"))))))))

(defun che-memory-fts--sql-escape (text)
  "Escape single quotes inside TEXT for SQLite string literals."
  (replace-regexp-in-string "'" "''" (or text "") t t))

(defun che-memory-fts--sanitize-query (query)
  "Normalize user QUERY into a safe FTS5 query expression."
  (let* ((raw (replace-regexp-in-string "[^[:alnum:]_]+" " " (or query "")))
         (tokens (split-string raw "[ \t\n\r]+" t)))
    (if tokens
        (mapconcat (lambda (tok) (format "\"%s\"" tok)) tokens " OR ")
      "\"\"")))

(defun che-memory-fts--fallback-search (docs query limit)
  "Score and filter DOCS alists by token matches against QUERY up to LIMIT."
  (let* ((q (downcase (or query "")))
         (tokens (split-string (replace-regexp-in-string "[^[:alnum:]_]+" " " q)
                               "[ \t\n\r]+" t))
         (scored nil))
    (dolist (doc docs)
      (let* ((txt (or (alist-get 'text doc) ""))
             (low (downcase txt))
             (hits 0))
        (if (null tokens)
            (setq hits 1)
          (dolist (tok tokens)
            (when (string-search tok low)
              (setq hits (1+ hits)))))
        (when (> hits 0)
          (push (cons hits doc) scored))))
    (setq scored (sort scored (lambda (a b) (> (car a) (car b)))))
    (let ((out nil)
          (cap (max 1 (or limit 20))))
      (dolist (pair scored)
        (when (< (length out) cap)
          (push (cdr pair) out)))
      (nreverse out))))

(defun che-memory-fts-rebuild-async (profile docs &optional root done-fn)
  "Rebuild FTS5 index for PROFILE from DOCS asynchronously and call DONE-FN."
  (let* ((pdir (che-config-ensure-profile profile root))
         (db (che-memory-fts-db-path profile root))
         (bin (che-memory-fts--sqlite3-bin))
         (sql-file (expand-file-name
                    (format "memory/.rebuild-%s.sql" (che-host-random-hex 6))
                    pdir)))
    (puthash pdir docs che-memory-fts--mem-docs)
    (if (not bin)
        (when done-fn
          (funcall done-fn (list :ok t :backend 'elisp :count (length docs) :db db)))
      (let ((stmts
             (list
              "CREATE VIRTUAL TABLE docs USING fts5(doc_id UNINDEXED, layer UNINDEXED, tags, content);"
              "DROP TABLE IF EXISTS docs;"
              "BEGIN IMMEDIATE;"
              "PRAGMA busy_timeout = 5000;")))
        (dolist (d docs)
          (let ((id (che-memory-fts--sql-escape (or (alist-get 'id d) "")))
                (layer (che-memory-fts--sql-escape (or (alist-get 'layer d) "")))
                (tags (che-memory-fts--sql-escape (or (alist-get 'tags_text d) "")))
                (txt (che-memory-fts--sql-escape (or (alist-get 'text d) ""))))
            (push (format "INSERT INTO docs(doc_id, layer, tags, content) VALUES ('%s', '%s', '%s', '%s');"
                          id layer tags txt)
                  stmts)))
        (push "COMMIT;" stmts)
        (che-host-write-file sql-file (mapconcat #'identity (nreverse stmts) "\n"))
        (che-memory-fts--run-argv
         (list "sh" "-c"
               (format "%s %s < %s"
                       (shell-quote-argument bin)
                       (shell-quote-argument db)
                       (shell-quote-argument sql-file)))
         10.0
         (lambda (res)
           (ignore-errors (delete-file sql-file))
           (when done-fn
             (funcall done-fn
                      (list :ok (= (or (plist-get res :exit-code) 1) 0)
                            :backend (if (= (or (plist-get res :exit-code) 1) 0) 'sqlite3 'elisp)
                            :count (length docs)
                            :db db
                            :stderr (plist-get res :stderr))))))))))

(defun che-memory-fts-search-async (profile docs query &optional root limit done-fn)
  "Query FTS5 DB asynchronously for PROFILE matching QUERY; fallback to DOCS."
  (let* ((pdir (che-config-profile-dir profile root))
         (db (che-memory-fts-db-path profile root))
         (bin (che-memory-fts--sqlite3-bin))
         (cap (max 1 (or limit 20)))
         (safe-q (che-memory-fts--sanitize-query query)))
    (puthash pdir docs che-memory-fts--mem-docs)
    (cond
     ((and bin (file-regular-p db) (not (string-empty-p (string-trim (or query "")))))
      (let* ((sql (format "SELECT doc_id, layer, substr(content, 1, 240) FROM docs WHERE docs MATCH '%s' ORDER BY rank LIMIT %d;"
                          (che-memory-fts--sql-escape safe-q) cap)))
        (che-memory-fts--run-argv
         (list bin "-json" db sql)
         8.0
         (lambda (res)
           (if (/= (or (plist-get res :exit-code) 1) 0)
               (when done-fn
                 (funcall done-fn
                          (list :ok t :backend 'elisp
                                :hits (che-memory-fts--fallback-search docs query cap))))
             (let* ((raw (string-trim (or (plist-get res :stdout) "")))
                    (parsed (if (string-empty-p raw)
                                nil
                              (ignore-errors (che-host-json-decode raw))))
                    (by-id (make-hash-table :test 'equal))
                    (hits nil))
               (dolist (d docs)
                 (puthash (alist-get 'id d) d by-id))
               (when (listp parsed)
                 (dolist (row parsed)
                   (let* ((did (che-types-alist-get row 'doc_id))
                          (full (and did (gethash did by-id))))
                     (push (or full
                               (list (cons 'id did)
                                     (cons 'layer (che-types-alist-get row 'layer))
                                     (cons 'text (or (che-types-alist-get row 'content)
                                                     (che-types-alist-get row 'substr)))))
                           hits))))
               (when done-fn
                 (funcall done-fn
                          (list :ok t :backend 'sqlite3 :hits (nreverse hits))))))))))
     (t
      (when done-fn
        (funcall done-fn
                 (list :ok t :backend 'elisp
                       :hits (che-memory-fts--fallback-search docs query cap))))))))

(provide 'che-memory-fts)
;;; che-memory-fts.el ends here
