;;; che-markdown-emacs.el --- Emacs rich Markdown buffer renderer -*- lexical-binding: t; -*-

;;; Commentary:
;; Converts `che-markdown-parse' IR into propertized Emacs buffer text:
;;   - `'invisible' raw syntax delimiters for 100% lossless kill-ring copy
;;   - LRU fontification cache (max 128) for syntax-highlighted code blocks
;;   - CJK-aligned Unicode box-drawing tables with top/bottom borders
;;   - Clickable file#L10-L20 links and inline [Copy] / [Fold] buttons

;;; Code:

(require 'cl-lib)
(require 'che-host)

(defvar che-markdown-emacs--fontify-cache (make-hash-table :test 'equal)
  "LRU-bounded cache mapping (lang . sha256) to fontified code strings.")

(defvar che-markdown-emacs--fontify-order nil
  "Insertion/access key queue for LRU eviction.")

(defconst che-markdown-emacs-cache-max 128
  "Maximum number of cached fontified code blocks.")

(defun che-markdown-emacs--display-width (s)
  "Compute Emacs column width of string S."
  (string-width (or s "")))

(defun che-markdown-emacs--mode-for-lang (lang)
  "Return major-mode symbol/function for fenced code block LANG, or nil."
  (pcase (downcase (or lang ""))
    ((or "elisp" "emacs-lisp" "el" "lisp" "cl" "common-lisp" "eliscript" "eli")
     (and (fboundp 'emacs-lisp-mode) #'emacs-lisp-mode))
    ((or "python" "py" "python3")
     (and (fboundp 'python-mode) #'python-mode))
    ((or "json" "jsonc")
     (cond ((fboundp 'js-json-mode) #'js-json-mode)
           ((fboundp 'json-mode) #'json-mode)
           ((fboundp 'js-mode) #'js-mode)))
    ((or "js" "javascript" "mjs" "cjs" "jsx")
     (cond ((fboundp 'js-mode) #'js-mode)
           ((fboundp 'javascript-mode) #'javascript-mode)))
    ((or "ts" "typescript" "tsx")
     (cond ((fboundp 'typescript-ts-mode) #'typescript-ts-mode)
           ((fboundp 'typescript-mode) #'typescript-mode)
           ((fboundp 'js-mode) #'js-mode)))
    ((or "sh" "bash" "zsh" "shell" "posix")
     (and (fboundp 'sh-mode) #'sh-mode))
    ((or "c" "h")
     (and (fboundp 'c-mode) #'c-mode))
    ((or "cpp" "c++" "cc" "hpp" "cxx")
     (and (fboundp 'c++-mode) #'c++-mode))
    ((or "rust" "rs")
     (cond ((fboundp 'rust-ts-mode) #'rust-ts-mode)
           ((fboundp 'rust-mode) #'rust-mode)))
    ((or "go" "golang")
     (cond ((fboundp 'go-ts-mode) #'go-ts-mode)
           ((fboundp 'go-mode) #'go-mode)))
    ((or "java")
     (and (fboundp 'java-mode) #'java-mode))
    ((or "ruby" "rb")
     (and (fboundp 'ruby-mode) #'ruby-mode))
    ((or "css" "scss" "less")
     (and (fboundp 'css-mode) #'css-mode))
    ((or "html" "xml" "svg" "xhtml")
     (cond ((fboundp 'html-mode) #'html-mode)
           ((fboundp 'xml-mode) #'xml-mode)))
    ((or "sql")
     (and (fboundp 'sql-mode) #'sql-mode))
    ((or "yaml" "yml")
     (cond ((fboundp 'yaml-ts-mode) #'yaml-ts-mode)
           ((fboundp 'yaml-mode) #'yaml-mode)))
    ((or "toml" "ini" "conf")
     (cond ((fboundp 'toml-ts-mode) #'toml-ts-mode)
           ((fboundp 'conf-mode) #'conf-mode)))
    ((or "makefile" "make")
     (and (fboundp 'makefile-mode) #'makefile-mode))
    ((or "diff" "patch")
     (and (fboundp 'diff-mode) #'diff-mode))
    (_ nil)))

(defun che-markdown-emacs--fontify-code (code lang)
  "Fontify CODE string using major mode for LANG with true LRU caching."
  (let* ((clean-lang (downcase (or lang "")))
         (key (concat clean-lang ":" (che-host-sha256 (or code ""))))
         (hit (gethash key che-markdown-emacs--fontify-cache)))
    (if hit
        (progn
          ;; True LRU: promote accessed key to MRU head.
          (setq che-markdown-emacs--fontify-order
                (cons key (delete key che-markdown-emacs--fontify-order)))
          hit)
      (let* ((mode-fn (che-markdown-emacs--mode-for-lang clean-lang))
             (out (if mode-fn
                      (condition-case nil
                          (with-temp-buffer
                            (insert (or code ""))
                            (delay-mode-hooks (funcall mode-fn))
                            (font-lock-ensure)
                            (buffer-string))
                        (error (copy-sequence (or code ""))))
                    (copy-sequence (or code "")))))
        (puthash key out che-markdown-emacs--fontify-cache)
        (setq che-markdown-emacs--fontify-order
              (cons key (delete key che-markdown-emacs--fontify-order)))
        (while (> (hash-table-count che-markdown-emacs--fontify-cache)
                  che-markdown-emacs-cache-max)
          (let ((evict (car (last che-markdown-emacs--fontify-order))))
            (setq che-markdown-emacs--fontify-order
                  (butlast che-markdown-emacs--fontify-order))
            (when evict
              (remhash evict che-markdown-emacs--fontify-cache))))
        out))))

(defun che-markdown-emacs--link-button-action (btn)
  "Open target path#L10-L20 or external http(s) URL when link BTN is clicked."
  (let ((target (button-get btn 'che-link-target))
        (line (button-get btn 'che-link-line))
        (url (button-get btn 'che-link-url)))
    (cond
     ((and (stringp target) (file-exists-p target))
      (find-file-other-window target)
      (when (integerp line)
        (goto-char (point-min))
        (forward-line (1- line))))
     ((and (stringp url)
           (string-match-p "\\`https?://" url)
           (fboundp 'browse-url))
      (browse-url url)))))

(defun che-markdown-emacs--parse-file-ref (url)
  "Return (path . start-line) when URL points to a file with optional #L line."
  (when (stringp url)
    (let ((clean (if (string-prefix-p "file://" url) (substring url 7) url)))
      (cond
       ((string-match "\\`\\([^#]+\\)#L\\([0-9]+\\)\\(?:-L?[0-9]+\\)?\\'" clean)
        (cons (match-string 1 clean) (string-to-number (match-string 2 clean))))
       ((file-exists-p clean)
        (cons clean nil))
       (t nil)))))

(defun che-markdown-emacs--invis (text)
  "Mark raw delimiter TEXT as `'invisible' so kill-ring preserves lossless source."
  (propertize text 'invisible 'che-md-raw))

(defun che-markdown-emacs--insert-inlines (inlines)
  "Insert formatted INLINES IR nodes preserving `'invisible' raw delimiters."
  (dolist (node inlines)
    (pcase (plist-get node :kind)
      ('text (insert (plist-get node :text)))
      ('code
       (let ((m (or (plist-get node :marker) "`")))
         (insert (che-markdown-emacs--invis m)
                 (propertize (plist-get node :text) 'face 'font-lock-constant-face)
                 (che-markdown-emacs--invis m))))
      ('bold
       (let ((m (or (plist-get node :marker) "**")))
         (insert (che-markdown-emacs--invis m))
         (let ((beg (point)))
           (che-markdown-emacs--insert-inlines (plist-get node :children))
           (add-face-text-property beg (point) 'bold))
         (insert (che-markdown-emacs--invis m))))
      ('italic
       (let ((m (or (plist-get node :marker) "*")))
         (insert (che-markdown-emacs--invis m))
         (let ((beg (point)))
           (che-markdown-emacs--insert-inlines (plist-get node :children))
           (add-face-text-property beg (point) 'italic))
         (insert (che-markdown-emacs--invis m))))
      ('strike
       (insert (che-markdown-emacs--invis "~~"))
       (let ((beg (point)))
         (che-markdown-emacs--insert-inlines (plist-get node :children))
         (add-face-text-property beg (point) '(:strike-through t)))
       (insert (che-markdown-emacs--invis "~~")))
      ('math
       (insert (propertize (or (plist-get node :raw) "") 'face 'font-lock-string-face)))
      ('image
       (let* ((alt (or (plist-get node :alt) ""))
              (url (or (plist-get node :url) ""))
              (raw (or (plist-get node :raw) (format "![%s](%s)" alt url)))
              (label (propertize (format "[image: %s]" (if (string-empty-p alt) url alt))
                                 'face 'font-lock-constant-face)))
         (insert (propertize raw 'display label 'help-echo url))))
      ('link
       (let* ((url (or (plist-get node :url) ""))
              (ref (che-markdown-emacs--parse-file-ref url))
              (http-p (string-match-p "\\`https?://" url)))
         (insert (che-markdown-emacs--invis "["))
         (let ((beg (point)))
           (che-markdown-emacs--insert-inlines (plist-get node :children))
           (cond
            (ref
             (make-text-button beg (point)
                               'action #'che-markdown-emacs--link-button-action
                               'che-link-target (car ref)
                               'che-link-line (cdr ref)
                               'che-link-url url
                               'face 'link
                               'help-echo (format "Open %s" url)))
            (http-p
             (make-text-button beg (point)
                               'action #'che-markdown-emacs--link-button-action
                               'che-link-url url
                               'face 'link
                               'help-echo (format "Browse %s" url)))
            (t
             (add-face-text-property beg (point) 'link)
             (add-text-properties beg (point) (list 'help-echo url)))))
         (insert (che-markdown-emacs--invis (format "](%s)" url))))))))

(defun che-markdown-emacs--inlines-to-text (cell)
  "Flatten string or inline IR node list CELL to plain text."
  (cond
   ((stringp cell) cell)
   ((listp cell)
    (mapconcat
     (lambda (node)
       (if (plistp node)
           (or (plist-get node :text)
               (plist-get node :raw)
               (che-markdown-emacs--inlines-to-text (plist-get node :children))
               "")
         ""))
     cell ""))
   (t (format "%s" (or cell "")))))

(defun che-markdown-emacs--render-table (headers rows &optional aligns)
  "Insert Unicode box-drawing table with aligned CJK columns for HEADERS & ROWS.
Respects optional ALIGNS list (`left', `center', `right')."
  (let* ((ncols (max 1 (length headers)))
         (widths (make-vector ncols 1))
         (norm-headers (mapcar #'che-markdown-emacs--inlines-to-text headers))
         (norm-rows (mapcar (lambda (r) (mapcar #'che-markdown-emacs--inlines-to-text r))
                            rows)))
    (dolist (row (cons norm-headers norm-rows))
      (dotimes (c ncols)
        (let ((cell (or (nth c row) "")))
          (aset widths c (max (aref widths c)
                              (che-markdown-emacs--display-width cell))))))
    (cl-labels ((hline (left mid right)
                  (let ((parts nil))
                    (dotimes (c ncols)
                      (push (make-string (+ 2 (aref widths c)) ?─) parts))
                    (concat left (string-join (nreverse parts) mid) right "\n")))
                (row-line (row &optional hdr-p)
                  (let ((cells nil))
                    (dotimes (c ncols)
                      (let* ((txt (or (nth c row) ""))
                             (gap (max 0 (- (aref widths c)
                                            (che-markdown-emacs--display-width txt))))
                             (align (or (nth c aligns) 'left))
                             (styled (if hdr-p (propertize txt 'face 'bold) txt))
                             (padded (pcase align
                                       ('right (concat (make-string gap ?\s) styled))
                                       ('center (let ((l (/ gap 2)))
                                                  (concat (make-string l ?\s) styled (make-string (- gap l) ?\s))))
                                       (_ (concat styled (make-string gap ?\s))))))
                        (push (concat " " padded " ") cells)))
                    (concat "│" (string-join (nreverse cells) "│") "│\n"))))
      (insert (hline "┌" "┬" "┐"))
      (insert (row-line norm-headers t))
      (insert (hline "├" "┼" "┤"))
      (dolist (r norm-rows)
        (insert (row-line r)))
      (insert (hline "└" "┴" "┘")))))

(defun che-markdown-emacs--toggle-fold (btn)
  "Toggle visibility of code block body attached to fold button BTN."
  (let* ((ov (button-get btn 'che-fold-ov))
         (hidden (overlay-get ov 'invisible)))
    (overlay-put ov 'invisible (not hidden))
    (let ((inhibit-read-only t))
      (save-excursion
        (goto-char (button-start btn))
        (delete-region (button-start btn) (button-end btn))
        (insert-text-button (if hidden "[Fold]" "[Expand]")
                            'action #'che-markdown-emacs--toggle-fold
                            'che-fold-ov ov
                            'face 'button)))))

(defun che-markdown-emacs--insert-prefixed-children (children raw-prefix vis-prefix face)
  "Render block CHILDREN with lossless RAW-PREFIX displayed as VIS-PREFIX."
  (let ((rendered (with-temp-buffer
                    (che-markdown-emacs-insert-blocks children)
                    (buffer-string))))
    (dolist (ln (split-string (string-trim-right rendered "\n") "\n"))
      (insert (propertize raw-prefix 'display (propertize vis-prefix 'face face))
              ln "\n"))))

(defun che-markdown-emacs-insert-blocks (blocks)
  "Insert parsed Markdown BLOCKS into current Emacs buffer with rich properties."
  (unless (and (listp buffer-invisibility-spec)
               (memq 'che-md-raw buffer-invisibility-spec))
    (add-to-invisibility-spec 'che-md-raw))
  (dolist (b blocks)
    (pcase (plist-get b :kind)
      ('heading
       (let ((lvl (max 1 (min 6 (or (plist-get b :level) 1))))
             (beg (point)))
         (insert (che-markdown-emacs--invis (concat (make-string lvl ?#) " ")))
         (che-markdown-emacs--insert-inlines (plist-get b :inlines))
         (add-face-text-property beg (point) (list :weight 'bold :height (max 1.0 (- 1.35 (* 0.06 lvl)))))
         (insert "\n")))
      ('paragraph
       (che-markdown-emacs--insert-inlines (plist-get b :inlines))
       (insert "\n"))
      ('blank
       (insert "\n"))
      ('rule
       (insert (propertize (or (plist-get b :raw) "---")
                           'display (propertize (make-string 56 ?─) 'face 'shadow))
               "\n"))
      ('math-block
       (let ((delim (or (plist-get b :delim) "$$"))
             (raw (or (plist-get b :raw) "")))
         (if (string= delim "\\[")
             (insert (propertize "\\[\n" 'face 'shadow)
                     (propertize raw 'face 'font-lock-string-face)
                     (propertize "\n\\]\n" 'face 'shadow))
           (insert (propertize "$$\n" 'face 'shadow)
                   (propertize raw 'face 'font-lock-string-face)
                   (propertize "\n$$\n" 'face 'shadow)))))
      ('list-item
       (let* ((depth (or (plist-get b :depth) 0))
              (pad (make-string (* depth 2) ?\s))
              (marker (or (plist-get b :marker) "•"))
              (chk (plist-get b :checkbox))
              (raw-prefix (or (plist-get b :raw-prefix)
                              (concat pad
                                      (if (string= marker "•") "- " (concat marker " "))
                                      (pcase chk
                                        ('checked "[x] ")
                                        ('unchecked "[ ] ")
                                        (_ "")))))
              (vis-marker (concat pad marker " "
                                  (pcase chk
                                    ('checked "☑ ")
                                    ('unchecked "☐ ")
                                    (_ "")))))
         (insert (propertize raw-prefix
                             'display (propertize vis-marker 'face 'font-lock-keyword-face)))
         (che-markdown-emacs--insert-inlines (plist-get b :inlines))
         (insert "\n")))
      ('quote
       (let ((children (plist-get b :children)))
         (if children
             (che-markdown-emacs--insert-prefixed-children children "> " "┃ " 'shadow)
           (insert (propertize "> " 'display (propertize "┃ " 'face 'shadow)))
           (che-markdown-emacs--insert-inlines (plist-get b :inlines))
           (insert "\n"))))
      ('callout
       (let* ((tag (upcase (or (plist-get b :callout) "NOTE")))
              (face (pcase tag
                      ("WARNING" 'warning)
                      ("CAUTION" 'error)
                      ("TIP" 'success)
                      ("IMPORTANT" 'font-lock-keyword-face)
                      (_ 'font-lock-constant-face)))
              (children (plist-get b :children)))
         (insert (propertize (format "> [!%s]\n" tag)
                             'display (propertize (format "┌─ [%s]\n" tag)
                                                  'face (list :inherit face :weight 'bold))))
         (if children
             (che-markdown-emacs--insert-prefixed-children children "> " "│ " face)
           (dolist (ln (plist-get b :lines))
             (insert (propertize "> " 'display (propertize "│ " 'face face)) ln "\n")))
         (when (> (point) (point-min))
           (let ((ov (make-overlay (1- (point)) (point))))
             (overlay-put ov 'after-string (propertize "└─\n" 'face face))))))
      ('table
       (che-markdown-emacs--render-table (plist-get b :headers)
                                         (plist-get b :rows)
                                         (plist-get b :aligns)))
      ('code
       (let* ((lang (or (plist-get b :lang) ""))
              (code (string-join (plist-get b :lines) "\n"))
              (fontified (che-markdown-emacs--fontify-code code lang))
              (open-fence (or (plist-get b :fence-open)
                              (format "%s%s" (or (plist-get b :fence) "```") lang)))
              (close-fence (or (plist-get b :fence-close)
                               (when (plist-get b :closed-p)
                                 (or (plist-get b :fence) "```")))))
         (insert (che-markdown-emacs--invis (concat open-fence "\n")))
         (insert (propertize (format "─── %s " (if (string-empty-p lang) "code" lang))
                             'face 'shadow))
         (insert-text-button "[Copy]"
                             'action (lambda (_btn)
                                       (when (fboundp 'kill-new) (kill-new code))
                                       (message "Copied %d chars" (length code)))
                             'face 'button)
         (insert " ")
         (let ((fold-btn (insert-text-button "[Fold]" 'face 'button)))
           (insert "\n")
           (let ((body-beg (point)))
             (insert fontified "\n")
             (let ((ov (make-overlay body-beg (point))))
               (button-put fold-btn 'action #'che-markdown-emacs--toggle-fold)
               (button-put fold-btn 'che-fold-ov ov))))
         (when close-fence
           (insert (che-markdown-emacs--invis (concat close-fence "\n"))))))
      (_
       (insert (format "%s\n" (or (plist-get b :raw) (plist-get b :text) "")))))))

(provide 'che-markdown-emacs)
;;; che-markdown-emacs.el ends here
