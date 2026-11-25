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

(defun che-markdown-emacs--fontify-code (code lang)
  "Fontify CODE string using major mode for LANG with LRU caching."
  (let* ((clean-lang (downcase (or lang "")))
         (key (concat clean-lang ":" (che-host-sha256 (or code ""))))
         (hit (gethash key che-markdown-emacs--fontify-cache)))
    (if hit
        hit
      (let* ((mode-fn
              (pcase clean-lang
                ((or "elisp" "emacs-lisp" "el") (and (fboundp 'emacs-lisp-mode) #'emacs-lisp-mode))
                ("python" (and (fboundp 'python-mode) #'python-mode))
                ("json" (and (fboundp 'js-json-mode) #'js-json-mode))
                ((or "sh" "bash" "zsh") (and (fboundp 'sh-mode) #'sh-mode))
                (_ nil)))
             (out (if mode-fn
                      (with-temp-buffer
                        (insert (or code ""))
                        (delay-mode-hooks (funcall mode-fn))
                        (font-lock-ensure)
                        (buffer-string))
                    (copy-sequence (or code "")))))
        (puthash key out che-markdown-emacs--fontify-cache)
        (push key che-markdown-emacs--fontify-order)
        (when (> (hash-table-count che-markdown-emacs--fontify-cache)
                 che-markdown-emacs-cache-max)
          (let ((evict (car (last che-markdown-emacs--fontify-order))))
            (setq che-markdown-emacs--fontify-order
                  (butlast che-markdown-emacs--fontify-order))
            (when evict
              (remhash evict che-markdown-emacs--fontify-cache))))
        out))))

(defun che-markdown-emacs--link-button-action (btn)
  "Open target path#L10-L20 when file link button BTN is clicked."
  (let ((target (button-get btn 'che-link-target))
        (line (button-get btn 'che-link-line)))
    (when (and (stringp target) (file-exists-p target))
      (find-file-other-window target)
      (when (integerp line)
        (goto-char (point-min))
        (forward-line (1- line))))))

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
      ('link
       (let* ((url (plist-get node :url))
              (ref (che-markdown-emacs--parse-file-ref url))
              (beg (point)))
         (che-markdown-emacs--insert-inlines (plist-get node :children))
         (if ref
             (make-text-button beg (point)
                               'action #'che-markdown-emacs--link-button-action
                               'che-link-target (car ref)
                               'che-link-line (cdr ref)
                               'face 'link
                               'help-echo (format "Open %s" url))
           (add-face-text-property beg (point) 'link)
           (add-text-properties beg (point) (list 'help-echo url))))))))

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

(defun che-markdown-emacs--render-table (headers rows)
  "Insert Unicode box-drawing table with aligned CJK columns for HEADERS & ROWS."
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
                             (pad (max 0 (- (aref widths c)
                                            (che-markdown-emacs--display-width txt))))
                             (styled (if hdr-p (propertize txt 'face 'bold) txt)))
                        (push (concat " " styled (make-string pad ?\s) " ") cells)))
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
         (insert "\n\n")))
      ('paragraph
       (che-markdown-emacs--insert-inlines (plist-get b :inlines))
       (insert "\n\n"))
      ('list-item
       (insert "  • ")
       (che-markdown-emacs--insert-inlines (plist-get b :inlines))
       (insert "\n"))
      ('blockquote
       (insert (propertize "┃ " 'face 'shadow))
       (che-markdown-emacs--insert-inlines (plist-get b :inlines))
       (insert "\n"))
      ('callout
       (let ((tag (upcase (or (plist-get b :callout) "NOTE"))))
         (insert (propertize (format "┌─ [%s]\n" tag) 'face 'bold))
         (dolist (ln (plist-get b :lines))
           (insert (propertize "│ " 'face 'bold) ln "\n"))
         (insert (propertize "└─\n\n" 'face 'bold))))
      ('table
       (che-markdown-emacs--render-table (plist-get b :headers) (plist-get b :rows))
       (insert "\n"))
      ('code
       (let* ((lang (or (plist-get b :lang) ""))
              (code (string-join (plist-get b :lines) "\n"))
              (fontified (che-markdown-emacs--fontify-code code lang))
              (fence (or (plist-get b :fence) "```")))
         (insert (che-markdown-emacs--invis (format "%s%s\n" fence lang)))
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
         (insert (che-markdown-emacs--invis (format "%s\n" fence)))
         (insert "\n")))
      (_
       (insert (format "%s\n" (or (plist-get b :text) "")))))))

(provide 'che-markdown-emacs)
;;; che-markdown-emacs.el ends here
