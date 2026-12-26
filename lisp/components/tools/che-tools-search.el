;;; che-tools-search.el --- Bounded async glob & grep search tools -*- lexical-binding: t; -*-

;;; Commentary:
;; Provides `glob' and `grep' tools preferring external `fd'/`rg' via async
;; `che-host-spawn' with bounded pure-Elisp timer-chunked fallback, 200-match and
;; 128KB caps, and cooperative cancellation.

;;; Code:

(require 'cl-lib)
(require 'che-host)
(require 'che-types)

(defconst che-tools-search-max-matches 200
  "Maximum number of matching lines or files returned.")

(defconst che-tools-search-max-bytes (* 128 1024)
  "Maximum bytes read from search subprocesses.")

(defun che-tools-search--glob-to-regexp (glob)
  "Translate simple GLOB pattern into an Emacs regexp."
  (let ((i 0)
        (len (length glob))
        (rx ""))
    (while (< i len)
      (let ((ch (aref glob i)))
        (cond
         ((and (= ch ?*)
               (< (+ i 2) len)
               (= (aref glob (1+ i)) ?*)
               (= (aref glob (+ i 2)) ?/))
          (setq rx (concat rx "\\(?:.*/\\)?")
                i (+ i 3)))
         ((and (= ch ?*) (< (1+ i) len) (= (aref glob (1+ i)) ?*))
          (setq rx (concat rx ".*")
                i (+ i 2)))
         ((= ch ?*)
          (setq rx (concat rx "[^/]*")
                i (1+ i)))
         ((= ch ??)
          (setq rx (concat rx "[^/]")
                i (1+ i)))
         (t
          (setq rx (concat rx (regexp-quote (char-to-string ch)))
                i (1+ i))))))
    (concat "\\`" rx "\\'")))

(defun che-tools-search--collect-files (root &optional filter-fn cap hidden)
  "Collect up to CAP files under ROOT matching FILTER-FN.
Include dotfiles if HIDDEN is non-nil."
  (let ((queue (list (directory-file-name (expand-file-name root))))
        (out nil)
        (limit (or cap 2000)))
    (while (and queue (< (length out) limit))
      (let ((dir (pop queue)))
        (when (file-directory-p dir)
          (dolist (entry (sort (directory-files dir t (unless hidden "^[^.]\\|^\\.che\\'")) #'string<))
            (let ((base (file-name-nondirectory entry)))
              (unless (or (file-symlink-p entry) (member base '("." ".." ".git" "node_modules")))
                (cond
                 ((file-directory-p entry)
                  (push entry queue))
                 ((and (file-regular-p entry)
                       (or (null filter-fn) (funcall filter-fn entry)))
                  (push entry out)))))))))
    (nreverse out)))

(defun che-tools-search-glob (call-id args ctx-plist done-fn)
  "Execute `glob' tool for CALL-ID with ARGS and CTX-PLIST."
  (let* ((raw-pat (or (che-types-alist-get args 'pattern) "*"))
         (norm-pat (if (string-prefix-p "./" raw-pat)
                       (substring raw-pat 2)
                     raw-pat))
         (has-slash (and (string-search "/" norm-pat) t))
         (hidden (or (string-prefix-p "." norm-pat) (string-search "/." norm-pat)))
         (anchored-slash (and has-slash (not (string-prefix-p "**/" norm-pat))))
         (base (expand-file-name
                (or (che-types-alist-get args 'path) ".")
                (or (plist-get ctx-plist :cwd) default-directory)))
         (fd (che-host-executable-find "fd"))
         (cancelled nil))
    (if (not (file-directory-p base))
        (progn
          (funcall done-fn
                   (che-tool-result-create
                    :call-id call-id :name "glob" :ok nil
                    :content (format "Directory not found: %s" base)))
          (list :cancel #'ignore))
      (if fd
          (let ((out-acc nil) (errors nil)
                (finished nil)
                (proc nil)
                (rx (and anchored-slash (che-tools-search--glob-to-regexp norm-pat)))
                (fd-argv
                 (append (list fd "--type" "f" "--max-results"
                               (number-to-string (* (if has-slash 4 1) che-tools-search-max-matches)))
                         (when hidden '("--hidden" "--exclude" ".git" "--exclude" "node_modules"))
                         (when has-slash '("--full-path"))
                         (list "--glob" "--" (if anchored-slash (concat "**/" norm-pat) norm-pat) "."))))
            (cl-labels
                ((finish (code)
                   (unless finished
                     (setq finished t)
                     (let* ((raw (apply #'concat (nreverse out-acc)))
                            (lines (mapcar (lambda (ln)
                                             (if (string-prefix-p "./" ln)
                                                 (substring ln 2)
                                               ln))
                                           (delq nil (split-string raw "\n" t))))
                            (filtered (if rx
                                          (cl-remove-if-not
                                           (lambda (ln) (string-match-p rx ln))
                                           lines)
                                        lines))
                            (capped (if (> (length filtered) che-tools-search-max-matches)
                                        (cl-subseq filtered 0 che-tools-search-max-matches)
                                      filtered)))
                       (funcall done-fn
                                (che-tool-result-create
                                 :call-id call-id :name "glob" :ok (eql code 0)
                                 :content (cond
                                           ((not (eql code 0))
                                            (format "glob failed (%s): %s" code
                                                    (apply #'concat (nreverse errors))))
                                           (capped (mapconcat #'identity capped "\n"))
                                           (t "No matching files"))))))))
              (setq proc
                    (che-host-spawn
                     (list :argv fd-argv
                           :cwd base
                           :max-output-bytes che-tools-search-max-bytes)
                     (lambda (c) (push c out-acc))
                     (lambda (c) (push c errors))
                     (lambda (code sig) (finish (if sig 130 code)))))
              (list :cancel
                    (lambda ()
                      (unless finished
                        (setq cancelled t)
                        (when proc (funcall (plist-get proc :kill)))
                        (finish 130))))))
        (let ((timer nil))
          (setq timer
                (che-host-timer-after
                 0.001
                 (lambda ()
                   (unless cancelled
                     (let* ((rx (che-tools-search--glob-to-regexp norm-pat))
                            (root-len (length (file-name-as-directory base)))
                            (files (che-tools-search--collect-files
                                    base
                                    (lambda (f)
                                      (let ((rel (substring f root-len)))
                                        (if has-slash
                                            (string-match-p rx rel)
                                          (or (string-match-p rx rel)
                                              (string-match-p rx (file-name-nondirectory f))))))
                                    che-tools-search-max-matches hidden)))
                       (funcall done-fn
                                (che-tool-result-create
                                 :call-id call-id :name "glob" :ok t
                                 :content (if files
                                              (mapconcat (lambda (f) (substring f root-len))
                                                         files "\n")
                                            "No matching files"))))))))
          (list :cancel (lambda ()
                          (setq cancelled t)
                          (when timer (che-host-timer-cancel timer)))))))))

(defun che-tools-search--matches (matches files-only)
  "Render MATCHES as lines or one safely quoted path per file for FILES-ONLY."
  (concat
   (mapconcat (lambda (item)
                (if (and files-only (string-match-p "[\n\r\t]" item))
                    (che-host-json-encode item) item))
              matches "\n")
   (when (>= (length matches) che-tools-search-max-matches)
     "\n[Result limit reached. Narrow the search.]")))

(defun che-tools-search-grep (call-id args ctx-plist done-fn)
  "Execute `grep' tool for CALL-ID with ARGS and CTX-PLIST."
  (let* ((pattern (or (che-types-alist-get args 'pattern) ""))
         (base (expand-file-name
                (or (che-types-alist-get args 'path) ".")
                (or (plist-get ctx-plist :cwd) default-directory)))
         (glob (che-types-alist-get args 'glob))
         (literal (eq t (che-types-alist-get args 'literal)))
         (fold (eq t (che-types-alist-get args 'ignore_case)))
         (files-only (eq t (che-types-alist-get args 'files_only)))
         (rg (che-host-executable-find "rg"))
         (cancelled nil))
    (cond
     ((and (not rg) (not literal)
           (condition-case nil (progn (string-match-p pattern "") nil)
             (invalid-regexp t)))
      (funcall done-fn (che-tool-result-create :call-id call-id :name "grep" :ok nil
                                               :content "Invalid regular expression"))
      (list :cancel #'ignore))
     ((string-empty-p pattern)
      (funcall done-fn
               (che-tool-result-create
                :call-id call-id :name "grep" :ok nil
                :content "grep requires non-empty `pattern'"))
      (list :cancel #'ignore))
     ((not (file-exists-p base))
      (funcall done-fn
               (che-tool-result-create
                :call-id call-id :name "grep" :ok nil
                :content (format "Path not found: %s" base)))
      (list :cancel #'ignore))
     (rg
      (let* ((argv (append (list rg "--no-heading" "--color" "never")
                           (if files-only '("--files-with-matches" "--null")
                             '("--line-number" "--max-count" "50" "--with-filename"))
                           (when literal '("--fixed-strings"))
                           (when fold '("--ignore-case"))
                           (when (and (stringp glob) (not (string-empty-p glob)))
                             (list "--glob" glob))
                           (list "--" pattern ".")))
             (cwd (if (file-directory-p base) base (file-name-directory base)))
             (target-argv (if (file-directory-p base)
                              argv
                            (append (butlast argv)
                                    (list (file-name-nondirectory base)))))
             (out-acc nil) (errors nil)
             (finished nil)
             (proc nil))
        (cl-labels
            ((finish (code)
               (unless finished
                 (setq finished t)
                 (let* ((raw (apply #'concat (nreverse out-acc)))
                        (lines (split-string raw (if files-only "\0" "\n") t))
                        (capped (if (> (length lines) che-tools-search-max-matches)
                                    (cl-subseq lines 0 che-tools-search-max-matches)
                                  lines)))
                   (funcall done-fn
                            (che-tool-result-create
                             :call-id call-id :name "grep" :ok (and (memq code '(0 1)) t)
                             :content (cond
                                       ((not (memq code '(0 1)))
                                        (format "grep failed (%s): %s" code
                                                (apply #'concat (nreverse errors))))
                                       (capped (che-tools-search--matches capped files-only))
                                       (t "No matches found"))))))))
          (setq proc
                (che-host-spawn
                 (list :argv target-argv
                       :cwd cwd
                       :max-output-bytes che-tools-search-max-bytes)
                 (lambda (c) (push c out-acc))
                 (lambda (c) (push c errors))
                 (lambda (code sig) (finish (if sig 130 code)))))
          (list :cancel
                (lambda ()
                  (unless finished
                    (setq cancelled t)
                    (when proc (funcall (plist-get proc :kill)))
                    (finish 130)))))))
     (t
      (let ((timer nil))
        (setq timer
              (che-host-timer-after
               0.001
               (lambda ()
                 (unless cancelled
                   (let* ((case-fold-search fold)
                          (pattern (if literal (regexp-quote pattern) pattern))
                          (glob-rx (when (and (stringp glob) (not (string-empty-p glob)))
                                     (che-tools-search--glob-to-regexp glob)))
                          (files (if (file-regular-p base)
                                     (list base)
                                   (che-tools-search--collect-files
                                    base
                                    (lambda (f)
                                      (or (null glob-rx)
                                          (string-match-p glob-rx (if (string-search "/" glob)
                                                                      (file-relative-name f base)
                                                                    (file-name-nondirectory f)))))
                                    500)))
                          (matches nil))
                     (cl-block scan
                       (dolist (f files)
                         (condition-case nil
                             (let ((txt (che-host-read-file f (* 256 1024)))
                                   (lnum 1))
                               (catch 'next-file
                                 (dolist (ln (split-string txt "\n"))
                                   (when (string-match-p pattern ln)
                                     (let ((name (if (file-directory-p base)
                                                     (file-relative-name f base) f)))
                                       (push (if files-only name (format "%s:%d:%s" name lnum ln))
                                             matches))
                                     (when (>= (length matches) che-tools-search-max-matches)
                                       (cl-return-from scan nil))
                                     (when files-only (throw 'next-file t)))
                                   (setq lnum (1+ lnum)))))
                           (error nil))))
                     (funcall done-fn
                              (che-tool-result-create
                               :call-id call-id :name "grep" :ok t
                               :content (if matches
                                            (che-tools-search--matches (nreverse matches) files-only)
                                          "No matches found"))))))))
        (list :cancel (lambda ()
                        (setq cancelled t)
                        (when timer (che-host-timer-cancel timer)))))))))

(provide 'che-tools-search)
;;; che-tools-search.el ends here
