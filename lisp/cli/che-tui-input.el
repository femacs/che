;;; che-tui-input.el --- Input, history, multi-line, @file mentions, and completion for che TUI -*- lexical-binding: t -*-

;; Copyright (C) 2026 che contributors
;; License: 1PL (One Public License) - https://license.pub/1pl/

;;; Commentary:

;; P1.4 & P2 input and context attachment layer for the che TUI, shared 100%
;; across the Eliscript and Emacs runtimes:
;;   - Cross-session persistent input history via `che-input-history'.
;;   - Multi-line input continuation (`\' at end of line, `"""' fences, or `/paste').
;;   - External `$EDITOR' prompt composition (`/edit').
;;   - Slash-command registry and fuzzy command hints.
;;   - `@path/to/file' and `@path/to/file#L10-L20' automatic file context
;;     expansion and fuzzy project file search.

;;; Code:

(require 'cl-lib)
(require 'subr-x)
(require 'seq)
(require 'che-tui-term)

(declare-function che-session-working-directory "che-session" (session))
(declare-function che-input-history-add "che-input-history" (text))
(declare-function che-input-history-entries "che-input-history" ())
(declare-function che-input-history-load "che-input-history" ())

(defcustom che-tui-mention-max-bytes 32768
  "Maximum bytes read from a single `@file' mention."
  :type 'integer
  :group 'chat)

(defconst che-tui-command-catalog
  '(("/help"      "/help [topic]"                     "Show command reference or filter by topic")
    ("/status"    "/status"                           "Show current session, mode, model, workdir, and stats")
    ("/mode"      "/mode [act|plan|manual|guarded|dangerous]" "Show or switch execution/approval mode")
    ("/approve"   "/approve [manual|guarded|dangerous]" "Show or switch tool approval mode")
    ("/plan"      "/plan [show|on|approve|reject|cancel]" "Inspect or control Plan Mode and active Work Plan")
    ("/diff"      "/diff [file]"                      "Show Git / session changed files and colored Unified Diff")
    ("/rewind"    "/rewind [id] [code|chat|both]"     "Rewind code and/or conversation to a checkpoint")
    ("/undo"      "/undo [code|chat|both]"            "Rewind to the most recent session checkpoint")
    ("/context"   "/context"                          "Show context window budget bar and category breakdown")
    ("/compact"   "/compact [digest|llm]"             "Compact older conversation history to free context budget")
    ("/expand"    "/expand [N|all]"                   "Expand folded reasoning or tool execution detail #N")
    ("/copy"      "/copy [N]"                         "Copy last assistant reply or code block #N to clipboard")
    ("/export"    "/export [file.md]"                 "Export current session transcript to Markdown")
    ("/edit"      "/edit [initial text]"              "Compose multi-line prompt in $VISUAL / $EDITOR")
    ("/editor"    "/editor [initial text]"            "Alias for /edit: compose prompt in external editor")
    ("/screen"    "/screen [fullscreen|inline|toggle]" "Switch between full-screen viewport and inline mode")
    ("/paste"     "/paste"                            "Enter multi-line paste block (end with /end or .)")
    ("/files"     "/files [query]"                    "Fuzzy-find project files and preview/attach @file")
    ("/tasks"     "/tasks [id|cancel <id>|resume <id>]" "List, inspect, cancel, or resume durable tasks")
    ("/jobs"      "/jobs [id|kill <id>]"              "List, inspect, or terminate background shell jobs")
    ("/timers"    "/timers [cancel <id>]"             "List or cancel durable runtime timers")
    ("/goal"      "/goal [show|set <obj> :: <cond>|pause|resume|cancel]" "Inspect or manage session Goal")
    ("/skills"    "/skills [id]"                      "List discovered skills or inspect one skill manifest")
    ("/worktree"  "/worktree [status|enable|release]" "Inspect, create, or release session Git worktree")
    ("/new"       "/new [name]"                       "Create and switch to a new session")
    ("/list"      "/list"                             "List saved sessions (most recent first)")
    ("/resume"    "/resume [id|name]"                 "Resume a saved session (interactive picker when omitted)")
    ("/continue"  "/continue"                         "Resume the most recently updated session")
    ("/rename"    "/rename <name>"                    "Rename the current session")
    ("/model"     "/model [provider/model]"           "Switch model (interactive picker when omitted)")
    ("/provider"  "/provider [symbol]"                "Show or switch LLM provider symbol")
    ("/history"   "/history [count|inputs]"           "Show recent messages or persistent input history")
    ("/recall"    "/recall [N]"                       "Recall entry #N from persistent input history")
    ("/cd"        "/cd [dir]"                         "Change session working directory")
    ("/pwd"       "/pwd"                              "Print current working directory")
    ("/clear"     "/clear"                            "Clear conversation messages in current session")
    ("/cmd"       "/cmd <command>"                    "Execute a shell command in the working directory")
    ("/quit"      "/quit"                             "Exit che and print Session ID"))
  "Catalog of `(COMMAND SYNTAX DESCRIPTION)' supported in interactive sessions.")

;; ------------------------------------------------------------------
;; Persistent Input History Integration
;; ------------------------------------------------------------------

(defvar che-tui--local-input-history nil
  "Fallback in-memory input history list when `che-input-history' is not loaded.")

(defun che-tui-input-init-history ()
  "Ensure `che-input-history' is loaded."
  (when (and (not (fboundp 'che-input-history-add))
             (locate-library "che-input-history"))
    (ignore-errors (require 'che-input-history)))
  (when (fboundp 'che-input-history-load)
    (ignore-errors (che-input-history-load))))

(defun che-tui-input-record-history (text)
  "Record non-empty user input TEXT in persistent input history."
  (let ((clean (string-trim (or text ""))))
    (when (not (string-empty-p clean))
      (setq che-tui--local-input-history
            (cons clean (delete clean che-tui--local-input-history)))
      (when (fboundp 'che-input-history-add)
        (ignore-errors (che-input-history-add clean))))))

(defun che-tui-input-history-list (&optional limit)
  "Return up to LIMIT recent persistent input history entries."
  (let ((entries (or (and (fboundp 'che-input-history-entries)
                          (ignore-errors (che-input-history-entries)))
                     che-tui--local-input-history)))
    (if limit
        (seq-take entries limit)
      entries)))

(defun che-tui-input-render-history (&optional limit)
  "Print recent persistent input history entries with 1-based recall numbers."
  (let ((entries (che-tui-input-history-list (or limit 15))))
    (if (null entries)
        (princ (che-tui--dim "  (No input history recorded yet)\n"))
      (princ (concat (che-tui--bold "Recent Input History (use /recall N to resend):") "\n"))
      (cl-loop for item in entries
               for idx from 1
               for one-line = (replace-regexp-in-string "[\n\r]+" " ↵ " item)
               do (princ (format "  %s %s\n"
                                 (che-tui--cyan (format "[%2d]" idx))
                                 (if (> (length one-line) 96)
                                     (concat (substring one-line 0 96) "...")
                                   one-line)))))))

;; ------------------------------------------------------------------
;; Multi-line Input Reader
;; ------------------------------------------------------------------

(defun che-tui-input-read (prompt-str)
  "Read a single or multi-line input from the user with PROMPT-STR.
Supports:
  - Trailing `\\' at the end of a line to continue on the next line.
  - Entering `\"\"\"' or `'''` to start a fenced multi-line block.
Returns the complete input string, or nil on EOF."
  (let ((first-line (condition-case nil
                        (read-from-minibuffer prompt-str)
                      (end-of-file
                       (princ "\n")
                       nil))))
    (cond
     ((null first-line) nil)
     ;; Fenced multi-line block starting with """ or '''
     ((or (string-prefix-p "\"\"\"" (string-trim-left first-line))
          (string-prefix-p "'''" (string-trim-left first-line)))
      (let* ((trimmed (string-trim-left first-line))
             (fence (substring trimmed 0 3))
             (after-open (substring trimmed 3)))
        (if (and (> (length after-open) 3)
                 (string-suffix-p fence (string-trim-right after-open)))
            (substring (string-trim-right after-open) 0 -3)
          (che-tui-input-read-multiline-block
           fence
           (unless (string-empty-p after-open) (list after-open))))))
     ;; Trailing backslash continuation (but not a single `\cmd' escape)
     ((and (string-suffix-p "\\" first-line)
           (> (length (string-trim first-line)) 1)
           (not (and (string-prefix-p "\\" (string-trim first-line))
                     (not (string-suffix-p "\\\\" first-line)))))
      (let ((lines (list (substring first-line 0 -1)))
            (more t))
        (while more
          (let ((next (condition-case nil
                          (read-from-minibuffer (che-tui--dim "  ... > "))
                        (end-of-file nil))))
            (cond
             ((null next)
              (setq more nil))
             ((string-suffix-p "\\" next)
              (push (substring next 0 -1) lines))
             (t
              (push next lines)
              (setq more nil)))))
        (string-join (nreverse lines) "\n")))
     (t first-line))))

(defun che-tui-input-read-multiline-block (&optional terminator initial-lines)
  "Read lines until TERMINATOR (default `/end' or `.') is entered on its own line."
  (let ((term (or terminator "/end"))
        (lines (copy-sequence initial-lines))
        (done nil))
    (princ (che-tui--dim
            (format "  [Multi-line input: type %s or . on a line by itself to finish]\n"
                    term)))
    (while (not done)
      (let ((line (condition-case nil
                      (read-from-minibuffer (che-tui--dim "  │ "))
                    (end-of-file nil))))
        (if (or (null line)
                (equal (string-trim line) term)
                (equal (string-trim line) ".")
                (equal (string-trim line) "/end"))
            (setq done t)
          (push line lines))))
    (string-join (nreverse lines) "\n")))

;; ------------------------------------------------------------------
;; Slash Command Hints & Fuzzy Matching
;; ------------------------------------------------------------------

(defun che-tui-input-match-commands (query)
  "Return command catalog entries matching prefix or substring QUERY."
  (let* ((clean (downcase (string-trim (or query ""))))
         (with-slash (if (string-prefix-p "/" clean) clean (concat "/" clean))))
    (let ((prefix-matches
           (seq-filter
            (lambda (entry)
              (string-prefix-p with-slash (downcase (car entry))))
            che-tui-command-catalog))
          (substr-matches
           (seq-filter
            (lambda (entry)
              (or (string-match-p (regexp-quote clean) (downcase (car entry)))
                  (string-match-p (regexp-quote clean) (downcase (nth 2 entry)))))
            che-tui-command-catalog)))
      (seq-uniq (append prefix-matches substr-matches)))))

(defun che-tui-input-render-help (&optional topic)
  "Print the categorized TUI command reference, optionally filtered by TOPIC."
  (let ((clean (string-trim (or topic ""))))
    (if (not (string-empty-p clean))
        (let ((matches (che-tui-input-match-commands clean)))
          (if (null matches)
              (princ (che-tui--yellow (format "  No commands matching %S.\n" clean)))
            (princ (concat (che-tui--bold (format "Commands matching %S:" clean)) "\n"))
            (dolist (entry matches)
              (princ (format "  %-36s %s\n"
                             (che-tui--cyan (nth 1 entry))
                             (che-tui--dim (nth 2 entry)))))))
      (princ (concat
              "\n"
              (che-tui-term-labeled-rule "che Commands & Workflows") "\n"
              (che-tui--bold "  Mode, Approval & Planning:\n")
              "    " (che-tui--cyan "/mode [act|plan|manual|guarded|dangerous]") "  Switch execution or approval mode\n"
              "    " (che-tui--cyan "/approve [manual|guarded|dangerous]") "       Configure tool call approval policy\n"
              "    " (che-tui--cyan "/plan [show|on|approve|reject|cancel]") "     Control Plan Mode & inspect Work Plan\n"
              "\n"
              (che-tui--bold "  Code Diff, Checkpoints & Context:\n")
              "    " (che-tui--cyan "/diff [file]") "                              Show changed files & colored Unified Diff\n"
              "    " (che-tui--cyan "/rewind [id] [code|chat|both]") "             Rewind code and/or chat to a checkpoint\n"
              "    " (che-tui--cyan "/undo [code|chat|both]") "                    Quick rewind to latest checkpoint\n"
              "    " (che-tui--cyan "/context") "                                  Show context window budget & breakdown\n"
              "    " (che-tui--cyan "/compact [digest|llm]") "                     Compact earlier turns into a summary\n"
              "    " (che-tui--cyan "@path/to/file[#L10-L20]") "                   Attach file or line slice to your prompt\n"
              "    " (che-tui--cyan "/files [query]") "                            Fuzzy-search project files\n"
              "\n"
              (che-tui--bold "  Output, Editor & Input:\n")
              "    " (che-tui--cyan "/expand [N|all]") "                           Expand folded reasoning or tool detail #N\n"
              "    " (che-tui--cyan "/copy [N]") "                                 Copy last reply or code block #N to clipboard\n"
              "    " (che-tui--cyan "/export [file.md]") "                         Export session transcript to Markdown\n"
              "    " (che-tui--cyan "/edit [text]") "                              Compose multi-line prompt in $EDITOR\n"
              "    " (che-tui--cyan "/paste") "                                    Enter multi-line block (finish with /end)\n"
              "    " (che-tui--cyan "/history [count|inputs]") "                   View recent messages or input history\n"
              "    " (che-tui--cyan "/recall [N]") "                               Recall & run input history entry #N\n"
              "\n"
              (che-tui--bold "  Sessions, Models & Platform:\n")
              "    " (che-tui--cyan "/status") " · " (che-tui--cyan "/new [name]") " · " (che-tui--cyan "/list") " · " (che-tui--cyan "/resume [id]") " · " (che-tui--cyan "/continue") " · " (che-tui--cyan "/rename <name>") "\n"
              "    " (che-tui--cyan "/model [provider/model]") " · " (che-tui--cyan "/provider [sym]") " · " (che-tui--cyan "/cd [dir]") " · " (che-tui--cyan "/pwd") " · " (che-tui--cyan "/clear") "\n"
              "    " (che-tui--cyan "/tasks") " · " (che-tui--cyan "/jobs") " · " (che-tui--cyan "/timers") " · " (che-tui--cyan "/goal") " · " (che-tui--cyan "/skills") " · " (che-tui--cyan "/worktree") "\n"
              "    " (che-tui--cyan "!<cmd>") " / " (che-tui--cyan "/cmd <cmd>") "                        Run shell command in working directory\n"
              "    " (che-tui--cyan "/quit") " / " (che-tui--cyan "/exit") " / " (che-tui--cyan "Ctrl-D") "                    Exit che and print Session ID\n"
              (che-tui-term-rule) "\n")))))

;; ------------------------------------------------------------------
;; Project File Listing & @file Mention Expansion (P1.4)
;; ------------------------------------------------------------------

(defun che-tui-input-project-files (root &optional query limit)
  "Return project relative file paths under ROOT matching optional QUERY."
  (let* ((dir (file-name-as-directory (expand-file-name (or root default-directory))))
         (max-count (or limit 200))
         (files nil))
    (condition-case nil
        (with-temp-buffer
          (let ((default-directory dir))
            (when (eql (call-process "git" nil t nil "ls-files" "--cached" "--others" "--exclude-standard") 0)
              (setq files (split-string (buffer-string) "\n" t)))))
      (error nil))
    (unless files
      (condition-case nil
          (dolist (entry (directory-files dir nil "\\`[^.]" t))
            (let ((full (expand-file-name entry dir)))
              (if (file-directory-p full)
                  (unless (member entry '("node_modules" "dist" "build" "target" "vendor"))
                    (dolist (sub (ignore-errors (directory-files full nil "\\`[^.]" t)))
                      (push (concat entry "/" sub) files)))
                (push entry files))))
        (error nil))
      (setq files (nreverse files)))
    (when (and query (not (string-empty-p (string-trim query))))
      (let ((q (downcase (string-trim query))))
        (setq files
              (seq-filter
               (lambda (f)
                 (string-match-p (regexp-quote q) (downcase f)))
               files))))
    (seq-take files max-count)))

(defun che-tui-input--parse-mention-token (token)
  "Parse `path/to/file#L10-L20' or `path/to/file:10-20' into `(:path P :start S :end E)'."
  (cond
   ((string-match "\\`\\(.+\\)#L\\([0-9]+\\)\\(?:-L?\\([0-9]+\\)\\)?\\'" token)
    (let ((p (match-string 1 token))
          (s (string-to-number (match-string 2 token)))
          (e (and (match-string 3 token) (string-to-number (match-string 3 token)))))
      (list :path p :start s :end (or e s))))
   ((string-match "\\`\\(.+\\):\\([0-9]+\\)\\(?:-\\([0-9]+\\)\\)?\\'" token)
    (let ((p (match-string 1 token))
          (s (string-to-number (match-string 2 token)))
          (e (and (match-string 3 token) (string-to-number (match-string 3 token)))))
      (list :path p :start s :end (or e s))))
   (t
    (list :path token :start nil :end nil))))

(defun che-tui-input--read-file-slice (full-path start-line end-line)
  "Read FULL-PATH (or lines START-LINE..END-LINE) bounded by `che-tui-mention-max-bytes'."
  (with-temp-buffer
    (insert-file-contents full-path nil 0 (or che-tui-mention-max-bytes 32768))
    (let ((raw (buffer-string)))
      (if (and (integerp start-line) (> start-line 0))
          (let* ((lines (split-string raw "\n"))
                 (s (max 1 start-line))
                 (e (min (length lines) (max s (or end-line s))))
                 (slice (cl-subseq lines (1- s) e)))
            (list :content (string-join slice "\n")
                  :lines (format "L%d-L%d" s e)
                  :bytes (string-bytes (string-join slice "\n"))))
        (list :content raw
              :lines nil
              :bytes (string-bytes raw))))))

(defun che-tui-input-expand-mentions (session prompt)
  "Expand `@file' and `@file#L10-L20' mentions in PROMPT for SESSION.
Prints attachment badges for resolved files and appends a `<referenced-files>'
context block to the returned prompt."
  (if (not (and (stringp prompt) (string-match-p "@" prompt)))
      prompt
    (let* ((root (file-name-as-directory
                  (expand-file-name
                   (or (and session (che-session-working-directory session))
                       default-directory))))
           (pos 0)
           (seen (make-hash-table :test 'equal))
           (attachments nil))
      (while (string-match "\\(?:\\`\\|[[:space:]]\\)@\\([^[:space:]\"'<>]+\\)" prompt pos)
        (let* ((raw-token (match-string 1 prompt))
               (next-pos (match-end 0))
               (clean-token (replace-regexp-in-string "[,.;:!?)\\]]+\\'" "" raw-token))
               (parsed (che-tui-input--parse-mention-token clean-token))
               (rel-path (plist-get parsed :path))
               (start-l (plist-get parsed :start))
               (end-l (plist-get parsed :end))
               (full-path (and (stringp rel-path)
                               (not (string-empty-p rel-path))
                               (expand-file-name rel-path root)))
               (key (format "%s:%s:%s" full-path start-l end-l)))
          (setq pos next-pos)
          (when (and full-path
                     (not (gethash key seen))
                     (file-exists-p full-path)
                     (file-regular-p full-path)
                     (file-readable-p full-path))
            (puthash key t seen)
            (condition-case nil
                (let* ((slice (che-tui-input--read-file-slice full-path start-l end-l))
                       (line-tag (plist-get slice :lines))
                       (bytes (plist-get slice :bytes)))
                  (princ (format "  %s %s%s %s\n"
                                 (che-tui--cyan "📎 Attached:")
                                 (che-tui-term-file-link full-path rel-path start-l)
                                 (if line-tag (che-tui--dim (format " (%s)" line-tag)) "")
                                 (che-tui--dim (format "[%d bytes]" bytes))))
                  (push (format "<file path=%S%s>\n%s\n</file>"
                                rel-path
                                (if line-tag (format " lines=%S" line-tag) "")
                                (string-trim-right (plist-get slice :content)))
                        attachments))
              (error nil)))))
      (if (null attachments)
          prompt
        (concat prompt
                "\n\n<referenced-files>\n"
                (string-join (nreverse attachments) "\n\n")
                "\n</referenced-files>")))))

(provide 'che-tui-input)
;;; che-tui-input.el ends here
