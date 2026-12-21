;;; che-markdown.el --- Unified O(N) Markdown parser, IR, streaming split & frontends -*- lexical-binding: t; -*-

;;; Commentary:
;; Pure, dual-host Markdown engine built around an O(N) vector-indexed block
;; & inline parser returning a backend-independent IR.
;; Supports:
;;   - Strict nested fences (same fence char, length >= opener, empty info string)
;;   - Multi-backtick inline code spans (e.g., ``a ` b``) & CJK emphasis edges
;;   - Nested blockquotes & GFM Callouts (`> [!NOTE|TIP|IMPORTANT|WARNING|CAUTION]')
;;   - GFM tables with optional trailing pipe tolerance & alignment rows
;;   - Display & inline LaTeX distinguishing math from currency (`$100`)
;;   - Incremental O(tail) streaming boundary detection (`che-markdown-stable-prefix-length')

;;; Code:

(require 'cl-lib)
(require 'subr-x)
(require 'che-host)
(require 'che-markdown-ansi)
(when (eq (che-host-kind) 'emacs)
  (require 'che-markdown-emacs nil t))

(defun che-markdown--fence-open-p (line)
  "If LINE opens a code fence, return (CHAR LEN LANG), else nil."
  (when (string-match "\\`[ \t]*\\(```+\\|~~~+\\)[ \t]*\\([^ \t\n]*\\)[ \t]*\\'" line)
    (let ((run (match-string 1 line))
          (lang (match-string 2 line)))
      (list (aref run 0) (length run) (or lang "")))))

(defun che-markdown--fence-close-p (line ch min-len)
  "Return non-nil when LINE validly closes a fence opened with CH and MIN-LEN."
  (when (string-match "\\`[ \t]*\\(```+\\|~~~+\\)[ \t]*\\'" line)
    (let ((run (match-string 1 line)))
      (and (= (aref run 0) ch)
           (>= (length run) min-len)))))

(defun che-markdown--table-separator-p (line)
  "Return non-nil if LINE is a GFM table separator row (trailing pipe optional)."
  (string-match-p "\\`[ \t]*|?[ \t:|-]*-[ \t:|-]*|?[ \t]*\\'" line))

(defun che-markdown--table-row-p (line)
  "Return non-nil if LINE looks like a pipe table row."
  (let ((tr (string-trim line)))
    (and (string-prefix-p "|" tr)
         (not (string= tr "|")))))

(defun che-markdown--split-table-cells (line)
  "Split table LINE into cell strings ignoring escaped pipes and code pipes."
  (let* ((tr (string-trim line))
         (inner (replace-regexp-in-string "|[ \t]*\\'" "" (replace-regexp-in-string "\\`|" "" tr)))
         (n (length inner))
         (i 0)
         (cur nil)
         (cells nil)
         (tick-run nil))
    (while (< i n)
      (let ((c (aref inner i)))
        (cond
         ((and (= c ?\\) (< (1+ i) n))
          (push (substring inner i (+ i 2)) cur)
          (setq i (+ i 2)))
         ((= c ?`)
          (let ((e i))
            (while (and (< e n) (= (aref inner e) ?`)) (setq e (1+ e)))
            (let ((run (substring inner i e)))
              (push run cur)
              (cond ((null tick-run) (setq tick-run run))
                    ((string= run tick-run) (setq tick-run nil)))
              (setq i e))))
         ((and (= c ?|) (null tick-run))
          (push (string-trim (apply #'concat (nreverse cur))) cells)
          (setq cur nil i (1+ i)))
         (t
          (push (char-to-string c) cur)
          (setq i (1+ i))))))
    (push (string-trim (apply #'concat (nreverse cur))) cells)
    (nreverse cells)))

(defun che-markdown--parse-alignments (sep-line)
  "Return list of `'left', `'center', `'right' from SEP-LINE."
  (mapcar (lambda (c)
            (cond ((and (string-prefix-p ":" c) (string-suffix-p ":" c)) 'center)
                  ((string-suffix-p ":" c) 'right)
                  (t 'left)))
          (che-markdown--split-table-cells sep-line)))

;; ------------------------------------------------------------------
;; O(N) Inline Parser (Multi-backtick code, CJK edges, LaTeX vs $100)
;; ------------------------------------------------------------------

(defun che-markdown--currency-dollar-p (text pos)
  "Return non-nil when `$' at POS in TEXT is currency or unclosed."
  (let ((n (length text)))
    (or (and (< (1+ pos) n)
             (= (aref text (1+ pos)) ?\s))
        ;; Currency heuristic: `$100` where digits end cleanly without closing `$` containing math operators
        (let ((close (string-search "$" text (1+ pos))))
          (or (null close)
              (let ((between (substring text (1+ pos) close)))
                (or (string-empty-p between)
                    (string-match-p "\n" between)
                    (and (string-match-p "\\`[0-9]" between)
                         (not (string-match-p "[=+\\-*/^_{}\\\\]" between))))))))))

(defun che-markdown--word-char-p (ch)
  "Return non-nil when ASCII alphanumeric CH blocks underscore intra-word emphasis."
  (or (and (>= ch ?a) (<= ch ?z))
      (and (>= ch ?A) (<= ch ?Z))
      (and (>= ch ?0) (<= ch ?9))))

(defun che-markdown-parse-inlines (text)
  "Parse inline Markdown constructs in TEXT into IR list in single linear pass."
  (let* ((s (or text ""))
         (n (length s))
         (i 0)
         (nodes nil)
         (plain-buf nil))
    (cl-labels
        ((flush-plain ()
           (when plain-buf
             (push (list :kind 'text :text (apply #'concat (nreverse plain-buf))) nodes)
             (setq plain-buf nil)))
         (find-substr (sub from)
           (string-match (regexp-quote sub) s from)))
      (while (< i n)
        (let ((ch (aref s i)))
          (cond
           ;; Backslash inline math \(...\) or backslash escape
           ((and (= ch ?\\) (< (1+ i) n) (= (aref s (1+ i)) ?\())
            (let ((close (find-substr "\\)" (+ i 2))))
              (if (and close (> close (+ i 2)))
                  (progn
                    (flush-plain)
                    (push (list :kind 'math
                                :raw (substring s i (+ close 2))
                                :expr (substring s (+ i 2) close))
                          nodes)
                    (setq i (+ close 2)))
                (push "\\(" plain-buf)
                (setq i (+ i 2)))))

           ;; Backslash escape
           ((and (= ch ?\\) (< (1+ i) n))
            (push (char-to-string (aref s (1+ i))) plain-buf)
            (setq i (+ i 2)))

           ;; Multi-backtick inline code (``a ` b`` or `code`)
           ((= ch ?`)
            (let ((tick-end i))
              (while (and (< tick-end n) (= (aref s tick-end) ?`))
                (setq tick-end (1+ tick-end)))
              (let* ((run (substring s i tick-end))
                     (close (let ((search-pos tick-end)
                                  (hit nil))
                              (while (and (null hit)
                                          (setq search-pos (find-substr run search-pos)))
                                (let ((after (+ search-pos (length run))))
                                  (if (or (>= after n) (/= (aref s after) ?`))
                                      (setq hit search-pos)
                                    (while (and (< after n) (= (aref s after) ?`))
                                      (setq after (1+ after)))
                                    (setq search-pos after))))
                              hit)))
                (if close
                    (let* ((inner (substring s tick-end close))
                           (trimmed (if (and (>= (length inner) 2)
                                             (string-prefix-p " " inner)
                                             (string-suffix-p " " inner)
                                             (string-match-p "[^ ]" inner))
                                        (substring inner 1 -1)
                                      inner)))
                      (flush-plain)
                      (push (list :kind 'code :text trimmed :marker run) nodes)
                      (setq i (+ close (length run))))
                  (push run plain-buf)
                  (setq i tick-end)))))

           ;; Inline LaTeX: $...$ (strictly avoids currency $100) or \(...\)
           ((and (= ch ?$)
                 (or (= i 0) (/= (aref s (1- i)) ?\\))
                 (< (1+ i) n)
                 (/= (aref s (1+ i)) ?$)
                 (not (che-markdown--currency-dollar-p s i)))
            (let ((close (string-search "$" s (1+ i))))
              (if close
                  (progn
                    (flush-plain)
                    (push (list :kind 'math :raw (substring s i (1+ close))
                                :expr (substring s (1+ i) close))
                          nodes)
                    (setq i (1+ close)))
                (push "$" plain-buf)
                (setq i (1+ i)))))

           ;; Image ![alt](url)
           ((and (= ch ?!)
                 (< (1+ i) n)
                 (= (aref s (1+ i)) ?\[)
                 (eq i (string-match "!\\[\\([^]\n]*\\)\\](\\([^)\n]+\\))" s i)))
            (let ((alt (match-string 1 s))
                  (url (match-string 2 s))
                  (mend (match-end 0)))
              (flush-plain)
              (push (list :kind 'image :alt alt :url url
                          :raw (substring s i mend))
                    nodes)
              (setq i mend)))

           ;; Link [label](url)
           ((and (= ch ?\[)
                 (eq i (string-match "\\[\\([^]\n]+\\)\\](\\([^)\n]+\\))" s i)))
            (let ((lbl (match-string 1 s))
                  (url (match-string 2 s))
                  (mend (match-end 0)))
              (flush-plain)
              (push (list :kind 'link :url url :children (che-markdown-parse-inlines lbl)) nodes)
              (setq i mend)))

           ;; Bold **...** / __...__
           ((or (and (< (1+ i) n) (= ch ?*) (= (aref s (1+ i)) ?*))
                (and (< (1+ i) n) (= ch ?_) (= (aref s (1+ i)) ?_)
                     (or (= i 0) (not (che-markdown--word-char-p (aref s (1- i)))))))
            (let* ((marker (substring s i (+ i 2)))
                   (close (find-substr marker (+ i 2))))
              (if (and close (> close (+ i 2)))
                  (progn
                    (flush-plain)
                    (push (list :kind 'bold :marker marker
                                :children (che-markdown-parse-inlines (substring s (+ i 2) close)))
                          nodes)
                    (setq i (+ close 2)))
                (push marker plain-buf)
                (setq i (+ i 2)))))

           ;; Strike ~~...~~
           ((and (< (1+ i) n) (= ch ?~) (= (aref s (1+ i)) ?~))
            (let ((close (find-substr "~~" (+ i 2))))
              (if (and close (> close (+ i 2)))
                  (progn
                    (flush-plain)
                    (push (list :kind 'strike :marker "~~"
                                :children (che-markdown-parse-inlines (substring s (+ i 2) close)))
                          nodes)
                    (setq i (+ close 2)))
                (push "~~" plain-buf)
                (setq i (+ i 2)))))

           ;; Italic *...* or _..._ (respecting intra-word underscore)
           ((or (= ch ?*)
                (and (= ch ?_) (or (= i 0) (not (che-markdown--word-char-p (aref s (1- i)))))))
            (let* ((marker (char-to-string ch))
                   (close (find-substr marker (1+ i))))
              (if (and close
                       (> close (1+ i))
                       (or (= ch ?*)
                           (= (1+ close) n)
                           (not (che-markdown--word-char-p (aref s (1+ close))))))
                  (progn
                    (flush-plain)
                    (push (list :kind 'italic :marker marker
                                :children (che-markdown-parse-inlines (substring s (1+ i) close)))
                          nodes)
                    (setq i (1+ close)))
                (push marker plain-buf)
                (setq i (1+ i)))))

           (t
            (push (char-to-string ch) plain-buf)
            (setq i (1+ i))))))
      (flush-plain)
      (nreverse nodes))))

;; ------------------------------------------------------------------
;; O(N) Vector-Indexed Block Parser
;; ------------------------------------------------------------------

(defun che-markdown-parse (source)
  "Parse Markdown SOURCE into structured IR block list in O(N) time."
  (let* ((vec (vconcat (split-string (or source "") "\n")))
         (n (length vec))
         (i 0)
         (code-idx 0)
         (blocks nil))
    (while (< i n)
      (let ((line (aref vec i)))
        (cond
         ;; Blank line
         ((string-empty-p (string-trim line))
          (push (list :kind 'blank :raw line) blocks)
          (setq i (1+ i)))

         ;; Fenced code block (strict char + length nesting)
         ((when-let* ((open (che-markdown--fence-open-p line)))
            (let ((ch (nth 0 open))
                  (min-len (nth 1 open))
                  (lang (nth 2 open))
                  (end (1+ i))
                  (closed nil)
                  (body nil))
              (while (and (< end n) (not closed))
                (if (che-markdown--fence-close-p (aref vec end) ch min-len)
                    (setq closed t)
                  (push (aref vec end) body))
                (setq end (1+ end)))
              (setq code-idx (1+ code-idx))
              (push (list :kind 'code :index code-idx :lang lang
                          :closed-p closed :lines (nreverse body)
                          :fence-open line
                          :fence-close (when closed (aref vec (1- end))))
                    blocks)
              (setq i end)
              t)))

         ;; Display math block $$ ... $$
         ((string-match-p "\\`[ \t]*\\$\\$[ \t]*\\'" line)
          (let ((end (1+ i))
                (body nil)
                (closed nil))
            (while (and (< end n) (not closed))
              (if (string-match-p "\\`[ \t]*\\$\\$[ \t]*\\'" (aref vec end))
                  (setq closed t)
                (push (aref vec end) body))
              (setq end (1+ end)))
            (push (list :kind 'math-block
                        :delim "$$"
                        :closed-p closed
                        :raw (string-join (nreverse body) "\n"))
                  blocks)
            (setq i end)))

         ;; Display math block \[ ... \] (single-line or multi-line)
         ((string-match-p "\\`[ \t]*\\\\\\[" line)
          (if (string-match "\\`[ \t]*\\\\\\[\\(.*\\)\\\\\\][ \t]*\\'" line)
              (progn
                (push (list :kind 'math-block
                            :delim "\\["
                            :closed-p t
                            :raw (string-trim (match-string 1 line)))
                      blocks)
                (setq i (1+ i)))
            (let ((end (1+ i))
                  (body nil)
                  (closed nil)
                  (first-rest (replace-regexp-in-string "\\`[ \t]*\\\\\\[" "" line)))
              (unless (string-empty-p (string-trim first-rest))
                (push first-rest body))
              (while (and (< end n) (not closed))
                (let ((cur (aref vec end)))
                  (if (string-match "\\(.*\\)\\\\\\][ \t]*\\'" cur)
                      (let ((tail (match-string 1 cur)))
                        (unless (string-empty-p (string-trim tail))
                          (push tail body))
                        (setq closed t))
                    (push cur body)))
                (setq end (1+ end)))
              (push (list :kind 'math-block
                          :delim "\\["
                          :closed-p closed
                          :raw (string-join (nreverse body) "\n"))
                    blocks)
              (setq i end))))

         ;; Horizontal rule
         ((string-match-p "\\`[ \t]*\\(?:---+[ \t]*\\|\\*\\*\\*+[ \t]*\\|___+[ \t]*\\)\\'" line)
          (push (list :kind 'rule :raw line) blocks)
          (setq i (1+ i)))

         ;; ATX heading
         ((string-match "\\`\\(#\\{1,6\\}\\)[ \t]+\\(.*\\)\\'" line)
          (let ((lvl (length (match-string 1 line)))
                (title (replace-regexp-in-string "[ \t]+#+[ \t]*\\'" "" (match-string 2 line))))
            (push (list :kind 'heading :level lvl :raw line
                        :inlines (che-markdown-parse-inlines title))
                  blocks)
            (setq i (1+ i))))

         ;; GFM Table (row + separator row)
         ((and (che-markdown--table-row-p line)
               (< (1+ i) n)
               (che-markdown--table-separator-p (aref vec (1+ i))))
          (let ((hdr (mapcar #'che-markdown-parse-inlines
                             (che-markdown--split-table-cells line)))
                (aligns (che-markdown--parse-alignments (aref vec (1+ i))))
                (sep-line (aref vec (1+ i)))
                (rows nil)
                (end (+ i 2)))
            (while (and (< end n) (che-markdown--table-row-p (aref vec end)))
              (push (mapcar #'che-markdown-parse-inlines
                            (che-markdown--split-table-cells (aref vec end)))
                    rows)
              (setq end (1+ end)))
            (push (list :kind 'table :headers hdr :aligns aligns :sep-raw sep-line
                        :rows (nreverse rows)
                        :raw-lines (cl-loop for k from i below end collect (aref vec k)))
                  blocks)
            (setq i end)))

         ;; Blockquote / GFM Callout (> [!NOTE])
         ((string-match-p "\\`[ \t]*>" line)
          (let ((qlines nil)
                (end i))
            (while (and (< end n) (string-match-p "\\`[ \t]*>" (aref vec end)))
              (push (replace-regexp-in-string "\\`[ \t]*>[ \t]?" "" (aref vec end)) qlines)
              (setq end (1+ end)))
            (setq qlines (nreverse qlines))
            (if (and qlines
                     (string-match "\\`\\[!\n?\\(NOTE\\|TIP\\|IMPORTANT\\|WARNING\\|CAUTION\\)\\][ \t]*\\'"
                                   (string-trim (car qlines))))
                (let ((ckind (match-string 1 (string-trim (car qlines)))))
                  (push (list :kind 'callout :callout ckind
                              :children (che-markdown-parse (string-join (cdr qlines) "\n")))
                        blocks))
              (push (list :kind 'quote
                          :children (che-markdown-parse (string-join qlines "\n")))
                    blocks))
            (setq i end)))

         ;; Unordered list item (+ optional checkbox)
         ((string-match "\\`\\(\\([ \t]*\\)[-*+][ \t]+\\(\\[[ xX]\\][ \t]+\\)?\\)\\(.*\\)\\'" line)
          (let* ((raw-pfx (match-string 1 line))
                 (indent (match-string 2 line))
                 (chk (match-string 3 line))
                 (body (match-string 4 line))
                 (depth (/ (string-width indent) 2)))
            (push (list :kind 'list-item :depth depth :marker "•"
                        :raw-prefix raw-pfx
                        :checkbox (when chk (if (string-match-p "[xX]" chk) 'checked 'unchecked))
                        :inlines (che-markdown-parse-inlines body))
                  blocks)
            (setq i (1+ i))))

         ;; Ordered list item
         ((string-match "\\`\\(\\([ \t]*\\)\\([0-9]+[.)]\\)[ \t]+\\)\\(.*\\)\\'" line)
          (let* ((raw-pfx (match-string 1 line))
                 (indent (match-string 2 line))
                 (num (match-string 3 line))
                 (body (match-string 4 line))
                 (depth (/ (string-width indent) 2)))
            (push (list :kind 'list-item :depth depth :marker num
                        :raw-prefix raw-pfx
                        :inlines (che-markdown-parse-inlines body))
                  blocks)
            (setq i (1+ i))))

         ;; Paragraph (coalesce consecutive plain lines)
         (t
          (let ((plines (list line))
                (end (1+ i)))
            (while (and (< end n)
                        (let ((nx (aref vec end)))
                          (and (not (string-empty-p (string-trim nx)))
                               (not (che-markdown--fence-open-p nx))
                               (not (string-match-p "\\`[ \t]*\\$\\$[ \t]*\\'" nx))
                               (not (string-match-p "\\`[ \t]*\\\\\\[" nx))
                               (not (string-match-p "\\`[ \t]*\\(?:---+[ \t]*\\|\\*\\*\\*+[ \t]*\\|___+[ \t]*\\)\\'" nx))
                               (not (string-match-p "\\`#\\{1,6\\}[ \t]+" nx))
                               (not (string-match-p "\\`[ \t]*>" nx))
                               (not (string-match-p "\\`[ \t]*[-*+][ \t]+" nx))
                               (not (string-match-p "\\`[ \t]*[0-9]+[.)][ \t]+" nx))
                               (not (and (che-markdown--table-row-p nx)
                                         (< (1+ end) n)
                                         (che-markdown--table-separator-p (aref vec (1+ end))))))))
              (push (aref vec end) plines)
              (setq end (1+ end)))
            (let ((joined (string-join (nreverse plines) "\n")))
              (push (list :kind 'paragraph :raw joined
                          :inlines (che-markdown-parse-inlines joined))
                    blocks))
            (setq i end))))))
    (nreverse blocks)))

(defun che-markdown-extract-code-blocks (source)
  "Extract code blocks from SOURCE as list of (:index N :lang L :code STR)."
  (let ((out nil))
    (dolist (b (che-markdown-parse source))
      (when (eq (plist-get b :kind) 'code)
        (push (list :index (plist-get b :index)
                    :lang (plist-get b :lang)
                    :code (string-join (plist-get b :lines) "\n"))
              out)))
    (nreverse out)))

(defun che-markdown-stable-prefix-length (source)
  "Return char length of finalized blocks in streaming SOURCE.
Guards unclosed code fences, display math blocks ($$ / \\[), pipe tables,
and blockquotes so incremental renderers never commit partial constructs."
  (let* ((vec (vconcat (split-string (or source "") "\n")))
         (n (length vec))
         (i 0)
         (consumed 0)
         (stable 0))
    (while (< i n)
      (let ((line (aref vec i)))
        (cond
         ;; Code fence
         ((when-let* ((open (che-markdown--fence-open-p line)))
            (let ((ch (nth 0 open))
                  (min-len (nth 1 open))
                  (end (1+ i))
                  (closed nil)
                  (w (1+ (length line))))
              (while (and (< end n) (not closed))
                (setq w (+ w 1 (length (aref vec end))))
                (when (che-markdown--fence-close-p (aref vec end) ch min-len)
                  (setq closed t))
                (setq end (1+ end)))
              (setq consumed (+ consumed w)
                    i end)
              (when closed (setq stable consumed))
              t)))
         ;; Display math $$...$$
         ((string-match-p "\\`[ \t]*\\$\\$[ \t]*\\'" line)
          (let ((end (1+ i))
                (closed nil)
                (w (1+ (length line))))
            (while (and (< end n) (not closed))
              (setq w (+ w 1 (length (aref vec end))))
              (when (string-match-p "\\`[ \t]*\\$\\$[ \t]*\\'" (aref vec end))
                (setq closed t))
              (setq end (1+ end)))
            (setq consumed (+ consumed w)
                  i end)
            (when closed (setq stable consumed))))
         ;; Display math \[...\]
         ((string-match-p "\\`[ \t]*\\\\\\[" line)
          (let ((single (string-match-p "\\\\\\][ \t]*\\'" line)))
            (if single
                (progn
                  (setq consumed (+ consumed 1 (length line))
                        i (1+ i))
                  (when (< i n) (setq stable consumed)))
              (let ((end (1+ i))
                    (closed nil)
                    (w (1+ (length line))))
                (while (and (< end n) (not closed))
                  (setq w (+ w 1 (length (aref vec end))))
                  (when (string-match-p "\\\\\\][ \t]*\\'" (aref vec end))
                    (setq closed t))
                  (setq end (1+ end)))
                (setq consumed (+ consumed w)
                      i end)
                (when closed (setq stable consumed))))))
         ;; Pipe table: only finalize once followed by a non-table line
         ((and (che-markdown--table-row-p line)
               (< (1+ i) n)
               (che-markdown--table-separator-p (aref vec (1+ i))))
          (let ((end (+ i 2))
                (w (+ 2 (length line) (length (aref vec (1+ i))))))
            (while (and (< end n) (che-markdown--table-row-p (aref vec end)))
              (setq w (+ w 1 (length (aref vec end)))
                    end (1+ end)))
            (setq consumed (+ consumed w)
                  i end)
            (when (< i n) (setq stable consumed))))
         ;; Blockquote: only finalize once followed by a non-quote line
         ((string-match-p "\\`[ \t]*>" line)
          (let ((end i)
                (w 0))
            (while (and (< end n) (string-match-p "\\`[ \t]*>" (aref vec end)))
              (setq w (+ w 1 (length (aref vec end)))
                    end (1+ end)))
            (setq consumed (+ consumed w)
                  i end)
            (when (< i n) (setq stable consumed))))
         (t
          (setq consumed (+ consumed 1 (length line))
                i (1+ i))
          (when (and (< i n)
                     (or (string-empty-p (string-trim line))
                         (string-match-p "\\`#" line)))
            (setq stable consumed))))))
    (min (length (or source "")) stable)))

(defun che-markdown-render-ansi (source &optional max-width)
  "Render Markdown SOURCE using the terminal ANSI backend.
Optional MAX-WIDTH caps rules, code boxes, and tables."
  (che-markdown-ansi-render-blocks (che-markdown-parse source) max-width))

(defun che-markdown-insert-emacs (source)
  "Insert Markdown SOURCE using rich Emacs frontend, or plain text fallback."
  (let ((blocks (che-markdown-parse source)))
    (if (fboundp 'che-markdown-emacs-insert-blocks)
        (che-markdown-emacs-insert-blocks blocks)
      (insert (or source "")))))

(provide 'che-markdown)
;;; che-markdown.el ends here
