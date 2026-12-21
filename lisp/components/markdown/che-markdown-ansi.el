;;; che-markdown-ansi.el --- ANSI/OSC-8 & CJK box-table terminal Markdown backend -*- lexical-binding: t; -*-

;;; Commentary:
;; Renders `che-markdown' structured IR into clean ANSI output with:
;;   - CJK wide-char aligned Unicode box tables
;;   - Colored semantic Callout cards (NOTE/TIP/IMPORTANT/WARNING/CAUTION)
;;   - Code block headers `[#N · lang · M lines · /copy N]' & syntax tinting
;;   - OSC 8 clickable links and line-range file links
;;   - Distinct inline/display LaTeX styling without mistaking currency like $100.

;;; Code:

(require 'cl-lib)
(require 'subr-x)

(defvar che-markdown-ansi-color-p t
  "When non-nil, emit ANSI SGR styling sequences.")

(defvar che-markdown-ansi-osc8-p t
  "When non-nil, emit OSC 8 terminal hyperlinks.")

(defvar che-markdown-ansi-max-width nil
  "Optional default maximum column width for ANSI box lines, rules, and tables.")

(defun che-markdown-ansi--sgr (code text)
  "Wrap TEXT in ANSI SGR CODE when colors are enabled."
  (if che-markdown-ansi-color-p
      (format "\033[%sm%s\033[0m" code text)
    text))

(defun che-markdown-ansi--osc8 (url label)
  "Format clickable OSC 8 hyperlink with fallback for plain terminals."
  (if che-markdown-ansi-osc8-p
      (format "\033]8;;%s\033\\%s\033]8;;\033\\" url (che-markdown-ansi--sgr "4;36" label))
    (format "%s (%s)" (che-markdown-ansi--sgr "36" label) url)))

(defun che-markdown-ansi-render-inlines (inlines)
  "Render parsed inline IR nodes INLINES to ANSI string."
  (mapconcat
   (lambda (node)
     (pcase (plist-get node :kind)
       ('text (plist-get node :text))
       ('code (che-markdown-ansi--sgr "36" (concat "`" (plist-get node :text) "`")))
       ('bold (che-markdown-ansi--sgr "1" (che-markdown-ansi-render-inlines (plist-get node :children))))
       ('italic (che-markdown-ansi--sgr "3" (che-markdown-ansi-render-inlines (plist-get node :children))))
       ('strike (che-markdown-ansi--sgr "9;90" (che-markdown-ansi-render-inlines (plist-get node :children))))
       ('math (che-markdown-ansi--sgr "35" (plist-get node :raw)))
       ('link
        (che-markdown-ansi--osc8
         (plist-get node :url)
         (che-markdown-ansi-render-inlines (plist-get node :children))))
       ('image (format "[image: %s]" (or (plist-get node :alt) (plist-get node :url))))
       (_ (or (plist-get node :text) (plist-get node :raw) ""))))
   inlines ""))

(defun che-markdown-ansi--pad (str width align)
  "Pad STR of display width to WIDTH respecting ALIGN (`left', `center', `right')."
  (let* ((w (string-width str))
         (gap (max 0 (- width w))))
    (pcase align
      ('right (concat (make-string gap ?\s) str))
      ('center (let ((l (/ gap 2)))
                 (concat (make-string l ?\s) str (make-string (- gap l) ?\s))))
      (_ (concat str (make-string gap ?\s))))))

(defun che-markdown-ansi--strip-ansi (str)
  "Strip ANSI SGR/OSC8 escapes for display width measurement."
  (let ((s (replace-regexp-in-string "\033\\]8;;[^\033]*\033\\\\" "" (or str ""))))
    (replace-regexp-in-string "\033\\[[0-9;]*m" "" s)))

(defun che-markdown-ansi--render-table (block &optional max-width)
  "Render table IR BLOCK with Unicode box borders and exact CJK width alignment.
When MAX-WIDTH is non-nil, gracefully caps column widths to fit terminal."
  (let* ((headers (plist-get block :headers))
         (aligns (plist-get block :aligns))
         (rows (plist-get block :rows))
         (all-rows (if headers (cons headers rows) rows))
         (ncols (apply #'max 1 (mapcar #'length all-rows)))
         (widths (make-vector ncols 1))
         (rendered-rows nil))
    (dolist (row all-rows)
      (let ((r nil))
        (dotimes (col ncols)
          (let* ((cell (nth col row))
                 (txt (if cell (che-markdown-ansi-render-inlines cell) ""))
                 (w (string-width (che-markdown-ansi--strip-ansi txt))))
            (when (> w (aref widths col))
              (aset widths col w))
            (push txt r)))
        (push (nreverse r) rendered-rows)))
    ;; Shrink widest columns when total rendered width exceeds MAX-WIDTH
    (when (and max-width (> max-width 20))
      (let* ((chrome (+ 4 (* ncols 3) 1))
             (avail (max ncols (- max-width chrome)))
             (total (cl-loop for c from 0 below ncols sum (aref widths c))))
        (while (> total avail)
          (let ((max-i 0))
            (dotimes (c ncols)
              (when (> (aref widths c) (aref widths max-i))
                (setq max-i c)))
            (if (<= (aref widths max-i) 4)
                (setq total avail)
              (aset widths max-i (1- (aref widths max-i)))
              (setq total (1- total)))))))
    (setq rendered-rows (nreverse rendered-rows))
    (cl-labels
        ((clip-cell (cell max-w)
           (let ((plain (che-markdown-ansi--strip-ansi cell)))
             (if (<= (string-width plain) max-w)
                 cell
               (let ((out nil) (w 0) (i 0) (len (length plain)))
                 (while (and (< i len) (<= (+ w (char-width (aref plain i))) (max 1 (1- max-w))))
                   (push (aref plain i) out)
                   (setq w (+ w (char-width (aref plain i))) i (1+ i)))
                 (concat (apply #'string (nreverse out)) "…")))))
         (hline (left mid right)
           (che-markdown-ansi--sgr
            "90"
            (concat "  " left
                    (mapconcat (lambda (w) (make-string (+ w 2) ?─))
                               (append widths nil)
                               mid)
                    right "\n")))
         (fmt-row (cells header-p)
           (concat
            "  " (che-markdown-ansi--sgr "90" "│ ")
            (mapconcat
             (lambda (idx)
               (let* ((w (aref widths idx))
                      (cell (clip-cell (or (nth idx cells) "") w))
                      (vis-w (string-width (che-markdown-ansi--strip-ansi cell)))
                      (gap (max 0 (- w vis-w)))
                      (align (or (nth idx aligns) 'left))
                      (padded (pcase align
                                ('right (concat (make-string gap ?\s) cell))
                                ('center (let ((l (/ gap 2)))
                                           (concat (make-string l ?\s) cell (make-string (- gap l) ?\s))))
                                (_ (concat cell (make-string gap ?\s))))))
                 (if header-p (che-markdown-ansi--sgr "1" padded) padded)))
             (number-sequence 0 (1- ncols))
             (che-markdown-ansi--sgr "90" " │ "))
            (che-markdown-ansi--sgr "90" " │") "\n")))
      (let ((out (list (hline "┌" "┬" "┐"))))
        (when headers
          (push (fmt-row (car rendered-rows) t) out)
          (push (hline "├" "┼" "┤") out)
          (setq rendered-rows (cdr rendered-rows)))
        (dolist (r rendered-rows)
          (push (fmt-row r nil) out))
        (push (hline "└" "┴" "┘") out)
        (apply #'concat (nreverse out))))))

(defun che-markdown-ansi--highlight-line (line &optional lang)
  "Lightweight ANSI keyword/comment tinting for code LINE in LANG.
Only colors leading `+'/`-' as diff lines when LANG is `diff' or `patch'."
  (let ((trimmed (string-trim-left line))
        (is-diff (member (downcase (or lang "")) '("diff" "patch"))))
    (cond
     ((and is-diff (string-prefix-p "+" line)) (che-markdown-ansi--sgr "32" line))
     ((and is-diff (string-prefix-p "-" line)) (che-markdown-ansi--sgr "31" line))
     ((and is-diff (string-prefix-p "@@" line)) (che-markdown-ansi--sgr "36" line))
     ((or (string-prefix-p ";;" trimmed)
          (string-prefix-p "//" trimmed)
          (string-prefix-p "# " trimmed))
      (che-markdown-ansi--sgr "90" line))
     (t (replace-regexp-in-string
         "\\_<\\(defun\\|cl-defstruct\\|let\\*\\|let\\|when\\|unless\\|pcase\\|cond\\|if\\|lambda\\|require\\|provide\\|return\\|async\\|await\\|function\\|const\\|class\\|def\\|fn\\|pub\\|struct\\|impl\\|import\\|export\\)\\_>"
         (lambda (m) (che-markdown-ansi--sgr "35" m))
         line t t)))))

(defun che-markdown-ansi-render-blocks (blocks &optional max-width)
  "Render parsed Markdown IR BLOCKS into terminal ANSI string.
Optional MAX-WIDTH adapts box borders, horizontal rules, and table widths."
  (let ((out nil)
        (box-w (max 24 (or max-width che-markdown-ansi-max-width 76))))
    (dolist (b blocks)
      (push
       (pcase (plist-get b :kind)
         ('heading
          (let ((lvl (plist-get b :level))
                (txt (che-markdown-ansi-render-inlines (plist-get b :inlines))))
            (if (= lvl 1)
                (concat "\n" (che-markdown-ansi--sgr "1;36" (format "▍ %s" txt)) "\n")
              (concat (che-markdown-ansi--sgr "1;32" (format "%s %s" (make-string lvl ?#) txt)) "\n"))))
         ('code
          (let* ((idx (or (plist-get b :index) 1))
                 (lang (let ((l (plist-get b :lang)))
                         (if (and l (not (string-empty-p l))) l "code")))
                 (lines (plist-get b :lines))
                 (nlines (length lines))
                 (hdr (format "  ╭─ #%d · %s · %d line%s · /copy %d "
                              idx lang nlines (if (= nlines 1) "" "s") idx))
                 (pad-n (max 2 (- box-w (string-width hdr))))
                 (bot-n (max 10 (- box-w 3))))
            (concat
             (che-markdown-ansi--sgr "90" (concat hdr (make-string pad-n ?─) "\n"))
             (mapconcat (lambda (ln)
                          (concat (che-markdown-ansi--sgr "90" "  │ ")
                                  (che-markdown-ansi--highlight-line ln lang) "\n"))
                        lines "")
             (che-markdown-ansi--sgr "90" (concat "  ╰" (make-string bot-n ?─) "\n")))))
         ('callout
          (let* ((ckind (plist-get b :callout))
                 (sgr (pcase ckind
                        ("NOTE" "36")
                        ("TIP" "32")
                        ("IMPORTANT" "35")
                        ("WARNING" "33")
                        ("CAUTION" "31")
                        (_ "34"))))
            (concat
             (che-markdown-ansi--sgr (concat "1;" sgr) (format "  ▎ [%s]\n" ckind))
             (mapconcat (lambda (child-b)
                          (let ((s (che-markdown-ansi-render-blocks (list child-b) (max 20 (- box-w 4)))))
                            (mapconcat (lambda (ln)
                                         (if (string-empty-p ln) ""
                                           (concat (che-markdown-ansi--sgr sgr "  ▎ ") ln "\n")))
                                       (split-string s "\n" t) "")))
                        (plist-get b :children) ""))))
         ('quote
          (let ((inner (che-markdown-ansi-render-blocks (plist-get b :children) (max 20 (- box-w 4)))))
            (mapconcat (lambda (ln)
                         (if (string-empty-p ln) ""
                           (concat (che-markdown-ansi--sgr "90" "  ▎ ")
                                   (che-markdown-ansi--sgr "3" ln) "\n")))
                       (split-string inner "\n" t) "")))
         ('table (che-markdown-ansi--render-table b box-w))
         ('list-item
          (let* ((depth (or (plist-get b :depth) 0))
                 (pad (make-string (* depth 2) ?\s))
                 (mark (or (plist-get b :marker) "•"))
                 (chk (plist-get b :checkbox))
                 (txt (che-markdown-ansi-render-inlines (plist-get b :inlines))))
            (format "  %s%s %s%s\n"
                    pad
                    (che-markdown-ansi--sgr "36" mark)
                    (if chk (format "%s " (if (eq chk 'checked) "☑" "☐")) "")
                    txt)))
         ('math-block
          (concat (che-markdown-ansi--sgr "90" "  $$\n")
                  (che-markdown-ansi--sgr "35" (format "  %s\n" (plist-get b :raw)))
                  (che-markdown-ansi--sgr "90" "  $$\n")))
         ('rule (che-markdown-ansi--sgr "90" (concat "  " (make-string (max 16 (- box-w 4)) ?─) "\n")))
         ('blank "\n")
         ('paragraph
          (concat (che-markdown-ansi-render-inlines (plist-get b :inlines)) "\n"))
         (_ (concat (or (plist-get b :raw) "") "\n")))
       out))
    (apply #'concat (nreverse out))))

(provide 'che-markdown-ansi)
;;; che-markdown-ansi.el ends here
