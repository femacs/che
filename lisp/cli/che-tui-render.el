;;; che-tui-render.el --- Streaming Markdown, tool cards, inline diff, and footer for che TUI -*- lexical-binding: t -*-

;; Copyright (C) 2026 che contributors
;; License: 1PL (One Public License) - https://license.pub/1pl/

;;; Commentary:

;; P0 visual rendering layer for the che TUI, shared 100% across the Eliscript
;; and Emacs runtimes:
;;   - Line-buffered streaming Markdown formatter with syntax-labeled code
;;     fences, headings, blockquotes, lists, inline code/bold/links, and
;;     automatic extraction of code blocks for `/copy [n]'.
;;   - Structured tool execution cards with elapsed timing, key argument
;;     summaries, inline colored Unified Diff previews for file edits/writes,
;;     and `/expand [n]' detail storage for full reasoning and tool payloads.
;;   - Persistent bottom Footer status bar displaying Mode (Act/Plan/Auto),
;;     Approval mode, Model, Git branch (*dirty), Work Plan progress,
;;     Context budget %, and Token usage.

;;; Code:

(require 'cl-lib)
(require 'subr-x)
(require 'seq)
(require 'che-tui-term)

(declare-function che-session-id "che-session" (session))
(declare-function che-session-model-id "che-session" (session))
(declare-function che-session-model-name "che-session" (session))
(declare-function che-session-working-directory "che-session" (session))
(declare-function che-session-messages "che-session" (session))
(declare-function che-plan-mode-active-p "che-plan-mode" (&optional session))
(declare-function che-approval-effective-mode "che-approval-mode" (&optional session))
(declare-function che-context-budget-percent "che-context-budget" (&optional session))
(declare-function che-context-budget-state "che-context-budget" (&optional session))
(declare-function che-context-total-tokens "che-context" (msgs))
(declare-function che-work-plan-current "che-work-plan" (session))
(declare-function che-work-plan-active-slice "che-work-plan" (plan))

(defcustom che-tui-render-footer-enabled t
  "When non-nil, render the status footer bar before each interactive prompt."
  :type 'boolean
  :group 'chat)

(defcustom che-tui-diff-max-lines 24
  "Maximum diff lines shown inline in a tool execution card before folding."
  :type 'integer
  :group 'chat)

(defvar che-tui--last-reply-text ""
  "Full raw text of the most recent assistant reply (used by `/copy').")

(defvar che-tui--last-code-blocks nil
  "List of plists `(:index N :lang LANG :code TEXT)' from the latest reply.")

(defvar che-tui--expand-items nil
  "List of expandable detail plists `(:id N :kind KIND :title TITLE :body TEXT)'.")

(defvar che-tui--tool-start-times (make-hash-table :test 'equal)
  "Map from tool call key to `(float-time)' start timestamp and arguments.")

(defvar che-tui--session-tokens (make-hash-table :test 'equal)
  "Map from session-id to cumulative `(:input N :output M)' token counts.")

(defvar che-tui--git-badge-cache (make-hash-table :test 'equal)
  "Cache of `(TIMESTAMP . BADGE)' keyed by canonical directory.")

;; ------------------------------------------------------------------
;; Expandable Detail Store (/expand [n])
;; ------------------------------------------------------------------

(defun che-tui-render-reset-turn-state ()
  "Reset per-turn code blocks while retaining session expandable history."
  (setq che-tui--last-reply-text ""
        che-tui--last-code-blocks nil))

(defun che-tui-render-clear-expandables ()
  "Clear all recorded expandable detail entries."
  (setq che-tui--expand-items nil)
  (clrhash che-tui--tool-start-times))

(defun che-tui-render-record-expandable (kind title body)
  "Record a foldable detail entry of KIND with TITLE and BODY, returning its 1-based ID."
  (let ((id (1+ (length che-tui--expand-items))))
    (setq che-tui--expand-items
          (append che-tui--expand-items
                  (list (list :id id
                              :kind kind
                              :title (or title (format "%s" kind))
                              :body (or body "")
                              :timestamp (format-time-string "%H:%M:%S")))))
    id))

(defun che-tui-render-expand (&optional arg)
  "Render expanded detail for ARG (`nil' = latest, `\"all\"', or 1-based number)."
  (let ((trimmed (string-trim (or arg ""))))
    (cond
     ((null che-tui--expand-items)
      (princ (concat (che-tui--dim "  No expandable reasoning or tool details recorded yet.\n"))))
     ((equal (downcase trimmed) "all")
      (dolist (item che-tui--expand-items)
        (che-tui-render--print-expand-item item)))
     ((or (string-empty-p trimmed) (equal trimmed "last"))
      (che-tui-render--print-expand-item (car (last che-tui--expand-items))))
     ((string-match-p "\\`#?[0-9]+\\'" trimmed)
      (let* ((num (string-to-number (string-remove-prefix "#" trimmed)))
             (item (seq-find (lambda (it) (= (plist-get it :id) num))
                             che-tui--expand-items)))
        (if item
            (che-tui-render--print-expand-item item)
          (princ (che-tui--red
                  (format "  No expandable item #%d (available: 1..%d)\n"
                          num (length che-tui--expand-items)))))))
     (t
      (princ (che-tui--red "Usage: /expand [number|all]\n"))))))

(defun che-tui-render--print-expand-item (item)
  "Print one expandable detail plist ITEM inside a styled box."
  (let* ((id (plist-get item :id))
         (kind (plist-get item :kind))
         (title (plist-get item :title))
         (ts (plist-get item :timestamp))
         (body (string-trim-right (or (plist-get item :body) "(empty)")))
         (header (format "#%d [%s] %s (%s)" id kind title (or ts ""))))
    (princ (concat "\n"
                   (che-tui-term-labeled-rule header)
                   "\n"
                   body
                   "\n"
                   (che-tui-term-rule)
                   "\n"))))

;; ------------------------------------------------------------------
;; Inline Unified Diff Formatting
;; ------------------------------------------------------------------

(defun che-tui-render-compute-line-diff (old-text new-text &optional path)
  "Compute a compact unified-style line diff between OLD-TEXT and NEW-TEXT for PATH.
Returns a plist `(:added N :removed M :lines LIST-OF-STRINGS :raw DIFF-STRING)'."
  (let* ((old-lines (if (or (null old-text) (string-empty-p old-text))
                        nil
                      (split-string old-text "\n")))
         (new-lines (if (or (null new-text) (string-empty-p new-text))
                        nil
                      (split-string new-text "\n")))
         (prefix 0)
         (old-len (length old-lines))
         (new-len (length new-lines)))
    (while (and (< prefix old-len)
                (< prefix new-len)
                (equal (nth prefix old-lines) (nth prefix new-lines)))
      (setq prefix (1+ prefix)))
    (let ((old-end old-len)
          (new-end new-len))
      (while (and (> old-end prefix)
                  (> new-end prefix)
                  (equal (nth (1- old-end) old-lines)
                         (nth (1- new-end) new-lines)))
        (setq old-end (1- old-end)
              new-end (1- new-end)))
      (let* ((ctx-start (max 0 (- prefix 2)))
             (removed (- old-end prefix))
             (added (- new-end prefix))
             (hunk-header (format "@@ -%d,%d +%d,%d @@%s"
                                  (1+ ctx-start)
                                  (max 0 (- old-end ctx-start))
                                  (1+ ctx-start)
                                  (max 0 (- new-end ctx-start))
                                  (if path (format " %s" path) "")))
             (styled-lines (list (che-tui--cyan (concat "    " hunk-header))))
             (raw-lines (list hunk-header)))
        (cl-loop for i from ctx-start below prefix
                 for line = (nth i old-lines)
                 do (push (che-tui--dim (format "    %4d   %s" (1+ i) line)) styled-lines)
                    (push (format " %s" line) raw-lines))
        (cl-loop for i from prefix below old-end
                 for line = (nth i old-lines)
                 do (push (che-tui--red (format "    %4d - %s" (1+ i) line)) styled-lines)
                    (push (format "-%s" line) raw-lines))
        (cl-loop for i from prefix below new-end
                 for line = (nth i new-lines)
                 do (push (che-tui--green (format "    %4d + %s" (1+ i) line)) styled-lines)
                    (push (format "+%s" line) raw-lines))
        (cl-loop for i from old-end below (min old-len (+ old-end 2))
                 for line = (nth i old-lines)
                 do (push (che-tui--dim (format "    %4d   %s" (1+ i) line)) styled-lines)
                    (push (format " %s" line) raw-lines))
        (list :added added
              :removed removed
              :lines (nreverse styled-lines)
              :raw (string-join (nreverse raw-lines) "\n"))))))

(defun che-tui-render-colorize-unified-diff (diff-text &optional indent)
  "Colorize raw unified DIFF-TEXT with optional INDENT string."
  (let ((pad (or indent "  "))
        (out nil))
    (dolist (line (split-string (or diff-text "") "\n"))
      (push
       (cond
        ((or (string-prefix-p "+++" line)
             (string-prefix-p "---" line))
         (concat pad (che-tui--bold line)))
        ((string-prefix-p "@@" line)
         (concat pad (che-tui--cyan line)))
        ((string-prefix-p "+" line)
         (concat pad (che-tui--green line)))
        ((string-prefix-p "-" line)
         (concat pad (che-tui--red line)))
        (t
         (concat pad (che-tui--dim line))))
       out))
    (string-join (nreverse out) "\n")))

;; ------------------------------------------------------------------
;; Tool Execution Cards
;; ------------------------------------------------------------------

(defun che-tui-render--alist-or-plist-get (obj key)
  "Read KEY (symbol or string) from alist or plist OBJ."
  (when obj
    (let ((sym (if (symbolp key) key (intern key)))
          (kw (if (keywordp key) key (intern (concat ":" (if (symbolp key) (symbol-name key) key)))))
          (str (if (stringp key) key (symbol-name key))))
      (cond
       ((and (listp obj) (consp (car obj)))
        (or (cdr (assq sym obj))
            (cdr (assoc str obj))))
       ((listp obj)
        (or (plist-get obj kw)
            (plist-get obj sym)))
       (t nil)))))

(defun che-tui-render--tool-arg-summary (tool args)
  "Build a concise one-line target description from TOOL and ARGS."
  (let* ((path (or (che-tui-render--alist-or-plist-get args 'path)
                   (che-tui-render--alist-or-plist-get args 'file_path)
                   (che-tui-render--alist-or-plist-get args 'file)
                   (che-tui-render--alist-or-plist-get args 'filename)))
         (cmd (or (che-tui-render--alist-or-plist-get args 'command)
                  (che-tui-render--alist-or-plist-get args 'cmd)))
         (pattern (or (che-tui-render--alist-or-plist-get args 'pattern)
                      (che-tui-render--alist-or-plist-get args 'query))))
    (cond
     ((and (stringp path) (not (string-empty-p path)))
      (che-tui-term-file-link path path))
     ((and (stringp cmd) (not (string-empty-p cmd)))
      (let ((one-line (replace-regexp-in-string "[\n\r]+" " " (string-trim cmd))))
        (che-tui--bold
         (if (> (length one-line) 64)
             (concat (substring one-line 0 64) "...")
           one-line))))
     ((and (stringp pattern) (not (string-empty-p pattern)))
      (format "%S" pattern))
     (t ""))))

(defun che-tui-render--extract-edit-diff (tool args)
  "If TOOL and ARGS describe a file edit or write, compute an inline diff plist."
  (let* ((name (format "%s" (or tool "")))
         (path (or (che-tui-render--alist-or-plist-get args 'path)
                   (che-tui-render--alist-or-plist-get args 'file_path)
                   (che-tui-render--alist-or-plist-get args 'file)))
         (old-str (or (che-tui-render--alist-or-plist-get args 'old_string)
                      (che-tui-render--alist-or-plist-get args 'old_text)
                      (che-tui-render--alist-or-plist-get args 'target)))
         (new-str (or (che-tui-render--alist-or-plist-get args 'new_string)
                      (che-tui-render--alist-or-plist-get args 'new_text)
                      (che-tui-render--alist-or-plist-get args 'replacement)))
         (content (che-tui-render--alist-or-plist-get args 'content)))
    (cond
     ((and (stringp old-str) (stringp new-str))
      (che-tui-render-compute-line-diff old-str new-str path))
     ((and (stringp content)
           (string-match-p "write\\|create\\|edit" name))
      (let ((existing (and (stringp path)
                           (file-exists-p path)
                           (file-regular-p path)
                           (condition-case nil
                               (with-temp-buffer
                                 (insert-file-contents path nil 0 32768)
                                 (buffer-string))
                             (error "")))))
        (che-tui-render-compute-line-diff (or existing "") content path)))
     (t nil))))

(defun che-tui-render-tool-event (inner)
  "Render one INNER tool event plist as a rich TUI card and record `/expand' detail."
  (let* ((kind (plist-get inner :type))
         (tool (or (plist-get inner :tool) "tool"))
         (call-id (or (plist-get inner :id) (plist-get inner :call-id) tool))
         (args (or (plist-get inner :arguments) (plist-get inner :args)))
         (arg-label (che-tui-render--tool-arg-summary tool args))
         (summary (string-trim (or (plist-get inner :result-summary)
                                   (plist-get inner :error)
                                   "")))
         (short-summary (if (> (length summary) 100)
                            (concat (substring summary 0 100) "...")
                          summary)))
    (pcase kind
      ('tool-call
       (let ((diff-info (che-tui-render--extract-edit-diff tool args)))
         (puthash call-id
                  (list :start (float-time)
                        :tool tool
                        :args args
                        :diff diff-info)
                  che-tui--tool-start-times)
         (concat (che-tui--yellow (format "  ╭─ ⚙ %s" tool))
                 (if (string-empty-p arg-label) "" (format " %s" arg-label))
                 "\n")))
      ('tool-result
       (let* ((saved (gethash call-id che-tui--tool-start-times))
              (t0 (and saved (plist-get saved :start)))
              (elapsed (if t0 (format " %.2fs" (- (float-time) t0)) ""))
              (saved-args (or args (and saved (plist-get saved :args))))
              (diff-info (or (and saved (plist-get saved :diff))
                             (che-tui-render--extract-edit-diff tool saved-args)))
              (diff-lines (and diff-info (plist-get diff-info :lines)))
              (stats-str (if diff-info
                             (format " (%s %s)"
                                     (che-tui--green (format "+%d" (plist-get diff-info :added)))
                                     (che-tui--red (format "-%d" (plist-get diff-info :removed))))
                           ""))
              (detail-body
               (string-join
                (delq nil
                      (list (format "Tool: %s%s" tool elapsed)
                            (when saved-args (format "Arguments: %S" saved-args))
                            (when (not (string-empty-p summary))
                              (format "Result:\n%s" summary))
                            (when diff-info
                              (format "Diff:\n%s" (plist-get diff-info :raw)))))
                "\n\n"))
              (expand-id (che-tui-render-record-expandable
                          'tool
                          (format "%s %s" tool (che-tui--strip-ansi arg-label))
                          detail-body))
              (shown-diff
               (when diff-lines
                 (let* ((max-l (or che-tui-diff-max-lines 24))
                        (clipped (seq-take diff-lines max-l))
                        (more (- (length diff-lines) (length clipped))))
                   (concat (string-join clipped "\n") "\n"
                           (if (> more 0)
                               (concat (che-tui--dim
                                        (format "    ... (%d more diff lines · /expand %d)\n"
                                                more expand-id)))
                             ""))))))
         (remhash call-id che-tui--tool-start-times)
         (concat (or shown-diff "")
                 (che-tui--green (format "  ╰─ ✓ %s" tool))
                 stats-str
                 (che-tui--dim
                  (format "%s%s [#%d]\n"
                          elapsed
                          (if (string-empty-p short-summary)
                              ""
                            (format " · %s"
                                    (replace-regexp-in-string "[\n\r]+" " " short-summary)))
                          expand-id)))))
      ('tool-error
       (let* ((saved (gethash call-id che-tui--tool-start-times))
              (t0 (and saved (plist-get saved :start)))
              (elapsed (if t0 (format " %.2fs" (- (float-time) t0)) ""))
              (saved-args (or args (and saved (plist-get saved :args))))
              (expand-id (che-tui-render-record-expandable
                          'tool-error
                          (format "%s (failed)" tool)
                          (format "Tool: %s\nArguments: %S\nError:\n%s"
                                  tool saved-args summary))))
         (remhash call-id che-tui--tool-start-times)
         (concat (che-tui--red
                  (format "  ╰─ ✗ %s%s%s [#%d]\n"
                          tool
                          elapsed
                          (if (string-empty-p short-summary)
                              ""
                            (format ": %s"
                                    (replace-regexp-in-string "[\n\r]+" " " short-summary)))
                          expand-id)))))
      (_ nil))))

;; ------------------------------------------------------------------
;; Streaming Markdown & Code Block Formatter
;; ------------------------------------------------------------------

(defun che-tui-render-make-md-state ()
  "Create a fresh streaming Markdown state plist."
  (list :buffer ""
        :in-code nil
        :code-lang ""
        :code-lines nil
        :code-index 0
        :raw-text ""))

(defun che-tui-render--format-inline-markdown (line)
  "Apply inline Markdown ANSI styling (code, bold, italic, links) to LINE."
  (let ((out line))
    ;; Markdown links [label](url) -> OSC 8 hyperlink or styled label (url)
    (setq out
          (replace-regexp-in-string
           "\\[\\([^]\n]+\\)\\](\\([^)\n]+\\))"
           (lambda (m)
             (let ((lbl (match-string 1 m))
                   (url (match-string 2 m)))
               (if (che-tui--osc8-enabled-p)
                   (che-tui-term-osc8-link url (che-tui--underline (che-tui--cyan lbl)))
                 (concat (che-tui--cyan lbl) (che-tui--dim (format " (%s)" url))))))
           out t t))
    ;; Inline code `code`
    (setq out
          (replace-regexp-in-string
           "`\\([^`\n]+\\)`"
           (lambda (m)
             (che-tui--cyan (concat "`" (match-string 1 m) "`")))
           out t t))
    ;; Bold **text**
    (setq out
          (replace-regexp-in-string
           "\\*\\*\\([^*\n]+\\)\\*\\*"
           (lambda (m)
             (che-tui--bold (match-string 1 m)))
           out t t))
    out))

(defun che-tui-render--highlight-code-line (line _lang)
  "Apply lightweight syntax coloring to a single code LINE."
  (let ((trimmed (string-trim-left line)))
    (cond
     ((or (string-prefix-p ";" trimmed)
          (string-prefix-p "#" trimmed)
          (string-prefix-p "//" trimmed))
      (che-tui--dim line))
     ((string-prefix-p "+" line)
      (che-tui--green line))
     ((string-prefix-p "-" line)
      (che-tui--red line))
     (t
      (let ((out line))
        (setq out
              (replace-regexp-in-string
               "\\_<\\(defun\\|defmacro\\|defvar\\|defconst\\|defcustom\\|cl-defun\\|cl-defstruct\\|let\\*\\|let\\|when\\|unless\\|cond\\|pcase\\|if\\|lambda\\|require\\|provide\\|function\\|const\\|return\\|async\\|await\\|import\\|export\\|def\\|class\\|fn\\|pub\\|struct\\|impl\\)\\_>"
               (lambda (m) (che-tui--magenta (match-string 1 m)))
               out t t))
        out)))))

(defun che-tui-render--format-md-line (line state)
  "Format one complete line LINE using and mutating streaming Markdown STATE."
  (let ((in-code (plist-get state :in-code)))
    (cond
     ;; Opening or closing a ``` code fence
     ((string-match "\\`[ \t]*```\\([[:alnum:]_+-]*\\)[ \t]*\\'" line)
      (if (not in-code)
          (let* ((lang (match-string 1 line))
                 (idx (1+ (plist-get state :code-index)))
                 (label (if (and lang (not (string-empty-p lang)))
                            lang
                          "code")))
            (plist-put state :in-code t)
            (plist-put state :code-lang label)
            (plist-put state :code-lines nil)
            (plist-put state :code-index idx)
            (concat (che-tui--dim
                     (format "  ╭─ %s [block #%d · /copy %d] ────────────────────────"
                             (che-tui--bold-cyan label) idx idx))
                    "\n"))
        (let* ((idx (plist-get state :code-index))
               (lang (plist-get state :code-lang))
               (code-body (string-join (nreverse (plist-get state :code-lines)) "\n")))
          (plist-put state :in-code nil)
          (setq che-tui--last-code-blocks
                (append che-tui--last-code-blocks
                        (list (list :index idx :lang lang :code code-body))))
          (concat (che-tui--dim "  ╰────────────────────────────────────────────────────")
                  "\n"))))
     ;; Inside a code fence
     (in-code
      (plist-put state :code-lines (cons line (plist-get state :code-lines)))
      (concat (che-tui--dim "  │ ")
              (che-tui-render--highlight-code-line line (plist-get state :code-lang))
              "\n"))
     ;; Horizontal rule
     ((string-match-p "\\`[ \t]*\\(?:---\\|\\*\\*\\*\\|___\\)[ \t]*\\'" line)
      (concat "  " (che-tui-term-rule 64) "\n"))
     ;; Headings
     ((string-match "\\`\\(#+\\)[ \t]+\\(.*\\)\\'" line)
      (let ((hashes (match-string 1 line))
            (title (match-string 2 line)))
        (if (= (length hashes) 1)
            (concat "\n" (che-tui--bold-cyan (format "▍ %s" title)) "\n")
          (concat (che-tui--bold-green (format "%s %s" hashes title)) "\n"))))
     ;; Blockquote
     ((string-match "\\`[ \t]*>[ \t]?\\(.*\\)\\'" line)
      (concat (che-tui--dim "  ▎ ")
              (che-tui--italic (che-tui-render--format-inline-markdown (match-string 1 line)))
              "\n"))
     ;; Bullet list
     ((string-match "\\`\\([ \t]*\\)[-*][ \t]+\\(.*\\)\\'" line)
      (concat (match-string 1 line)
              (che-tui--cyan "  • ")
              (che-tui-render--format-inline-markdown (match-string 2 line))
              "\n"))
     ;; Numbered list
     ((string-match "\\`\\([ \t]*\\)\\([0-9]+\\.\\)[ \t]+\\(.*\\)\\'" line)
      (concat (match-string 1 line)
              "  "
              (che-tui--cyan (match-string 2 line))
              " "
              (che-tui-render--format-inline-markdown (match-string 3 line))
              "\n"))
     ;; Regular paragraph line
     (t
      (concat (che-tui-render--format-inline-markdown line) "\n")))))

(defun che-tui-render-markdown-chunk (state chunk)
  "Feed streaming text CHUNK into STATE and return formatted complete lines."
  (when (and (stringp chunk) (not (string-empty-p chunk)))
    (plist-put state :raw-text (concat (plist-get state :raw-text) chunk))
    (setq che-tui--last-reply-text (plist-get state :raw-text))
    (let* ((combined (concat (plist-get state :buffer) chunk))
           (parts (split-string combined "\n"))
           (complete (butlast parts))
           (tail (car (last parts)))
           (out nil))
      (plist-put state :buffer (or tail ""))
      (dolist (line complete)
        (push (che-tui-render--format-md-line line state) out))
      (apply #'concat (nreverse out)))))

(defun che-tui-render-markdown-flush (state)
  "Flush any remaining buffered partial line or unclosed fence in STATE."
  (let ((rem (plist-get state :buffer))
        (out ""))
    (plist-put state :buffer "")
    (when (and (stringp rem) (not (string-empty-p rem)))
      (setq out (che-tui-render--format-md-line rem state)))
    (when (plist-get state :in-code)
      (setq out (concat out (che-tui-render--format-md-line "```" state))))
    out))

(defun che-tui-render-markdown-text (text)
  "Render a complete Markdown string TEXT for terminal display."
  (let ((state (che-tui-render-make-md-state)))
    (concat (or (che-tui-render-markdown-chunk state text) "")
            (or (che-tui-render-markdown-flush state) ""))))

;; ------------------------------------------------------------------
;; Persistent Bottom Status Bar (Footer)
;; ------------------------------------------------------------------

(defun che-tui-render-record-usage (session usage)
  "Accumulate token USAGE plist `(:input-tokens N :output-tokens M)' for SESSION."
  (when (and session usage)
    (let* ((sid (che-session-id session))
           (prev (or (gethash sid che-tui--session-tokens)
                     (list :input 0 :output 0)))
           (in-tok (or (plist-get usage :input-tokens) 0))
           (out-tok (or (plist-get usage :output-tokens) 0)))
      (puthash sid
               (list :input (+ (plist-get prev :input) in-tok)
                     :output (+ (plist-get prev :output) out-tok))
               che-tui--session-tokens))))

(defun che-tui-render--git-badge (dir)
  "Return a short Git branch + dirty indicator for DIR (cached for 2 seconds)."
  (let* ((canon (expand-file-name (or dir default-directory)))
         (cached (gethash canon che-tui--git-badge-cache))
         (now (float-time)))
    (if (and cached (< (- now (car cached)) 2.0))
        (cdr cached)
      (let ((badge nil))
        (condition-case nil
            (with-temp-buffer
              (let ((default-directory (file-name-as-directory canon)))
                (when (eql (call-process "git" nil t nil
                                         "status" "--porcelain" "-b" "--untracked-files=no")
                           0)
                  (let* ((lines (split-string (string-trim (buffer-string)) "\n" t))
                         (head-line (or (car lines) ""))
                         (dirty (> (length lines) 1))
                         (branch
                          (cond
                           ((string-match "\\`## \\([^. \n]+\\)" head-line)
                            (match-string 1 head-line))
                           (t "HEAD"))))
                    (setq badge
                          (concat "⎇ " branch
                                  (if dirty (che-tui--yellow "*") "")))))))
          (error nil))
        (puthash canon (cons now badge) che-tui--git-badge-cache)
        badge))))

(defun che-tui-render-footer (session &optional model-label)
  "Render the single-line TUI status footer for SESSION."
  (let* ((plan-active (and (fboundp 'che-plan-mode-active-p)
                           (ignore-errors (che-plan-mode-active-p session))))
         (approval (or (and (fboundp 'che-approval-effective-mode)
                            (ignore-errors (che-approval-effective-mode session)))
                       'manual))
         (mode-badge
          (cond
           (plan-active (che-tui--bold-yellow "Mode:Plan"))
           ((eq approval 'dangerous) (che-tui--bold-red "Mode:Auto(dangerous)"))
           ((eq approval 'guarded) (che-tui--bold-magenta "Mode:Auto(guarded)"))
           (t (che-tui--bold-cyan "Mode:Act"))))
         (app-badge
          (pcase approval
            ('dangerous (che-tui--red "Approval:dangerous"))
            ('guarded (che-tui--magenta "Approval:guarded"))
            (_ (che-tui--dim "Approval:manual"))))
         (model-str (che-tui--green (or model-label "default")))
         (git-str (che-tui-render--git-badge
                   (or (che-session-working-directory session) default-directory)))
         (ctx-pct (or (and (fboundp 'che-context-budget-percent)
                           (ignore-errors (che-context-budget-percent session)))
                      0))
         (ctx-state (or (and (fboundp 'che-context-budget-state)
                             (ignore-errors (che-context-budget-state session)))
                        'normal))
         (ctx-str
          (let ((txt (format "Ctx:%.0f%%" (float ctx-pct))))
            (pcase ctx-state
              ('critical (che-tui--red txt))
              ('warning (che-tui--yellow txt))
              (_ (che-tui--dim txt)))))
         (plan-obj (and (fboundp 'che-work-plan-current)
                        (ignore-errors (che-work-plan-current session))))
         (plan-slice (and plan-obj
                          (fboundp 'che-work-plan-active-slice)
                          (ignore-errors (che-work-plan-active-slice plan-obj))))
         (plan-str (when plan-slice
                     (che-tui--yellow
                      (format "Plan:%d/%d"
                              (or (plist-get plan-slice :completed) 0)
                              (or (plist-get plan-slice :total) 0)))))
         (tok-totals (gethash (che-session-id session) che-tui--session-tokens))
         (tok-str (when tok-totals
                    (che-tui--dim
                     (format "Tok:%d↑/%d↓"
                             (plist-get tok-totals :input)
                             (plist-get tok-totals :output)))))
         (parts (delq nil (list mode-badge
                                app-badge
                                model-str
                                git-str
                                plan-str
                                ctx-str
                                tok-str))))
    (concat (che-tui--dim "  ┌─ ")
            (string-join parts (che-tui--dim " · "))
            "\n")))

(provide 'che-tui-render)
;;; che-tui-render.el ends here
