;;; che-tui-term.el --- Terminal primitives for che TUI -*- lexical-binding: t -*-

;; Copyright (C) 2026 che contributors
;; License: 1PL (One Public License) - https://license.pub/1pl/

;;; Commentary:

;; Shared terminal primitive layer for the che TUI across both the Eliscript
;; and Emacs runtimes.  Provides ANSI SGR styling, visible width calculation,
;; dynamic terminal width/height detection, box and progress-bar drawing,
;; OSC 8 clickable file hyperlinks, system clipboard copy (pbcopy / wl-copy /
;; xclip / OSC 52), external $EDITOR composition, and interactive numbered /
;; filtered candidate selection.

;;; Code:

(require 'cl-lib)
(require 'subr-x)
(require 'seq)

(defvar che-tui--color-override nil
  "When non-nil, `:always' or `:never' overrides automatic ANSI color detection.")

(defvar che-tui--osc8-override nil
  "When non-nil, `:always' or `:never' overrides OSC 8 hyperlink emission.")

(defvar che-tui-select-input-function nil
  "Optional test hook called as (PROMPT CANDIDATES) to supply selector input.")

(defvar che-tui--last-copied-text nil
  "Most recent text copied via `che-tui-term-copy-to-clipboard'.")

(defvar che-tui-term--live-cols nil
  "Live terminal column count updated by the full-screen TTY bridge.")

(defvar che-tui-term--live-rows nil
  "Live terminal row count updated by the full-screen TTY bridge.")

(defvar che-tui-term-raw-output-function nil
  "Optional override function `(lambda (str) ...)' for raw terminal output.")

(defun che-tui-term-send-raw (str)
  "Write raw terminal control/frame string STR directly to the terminal."
  (when (and (stringp str) (not (string-empty-p str)))
    (cond
     ((functionp che-tui-term-raw-output-function)
      (funcall che-tui-term-raw-output-function str))
     ((fboundp 'send-string-to-terminal)
      (send-string-to-terminal str))
     (t
      (let ((standard-output t))
        (princ str))))))

(defun che-tui--color-enabled-p ()
  "Return non-nil when ANSI escape sequences should be emitted."
  (cond
   ((eq che-tui--color-override :always) t)
   ((eq che-tui--color-override :never) nil)
   ((getenv "NO_COLOR") nil)
   ((equal (getenv "TERM") "dumb") nil)
   (t t)))

(defun che-tui--osc8-enabled-p ()
  "Return non-nil when OSC 8 terminal hyperlinks should be emitted."
  (cond
   ((eq che-tui--osc8-override :always) t)
   ((eq che-tui--osc8-override :never) nil)
   ((not (che-tui--color-enabled-p)) nil)
   (t t)))

(defun che-tui--ansi (code text)
  "Wrap TEXT in ANSI SGR CODE when color is enabled.
Places the SGR reset sequence before any trailing newlines so color attributes
never bleed across line breaks in full-screen or terminal scrollback."
  (if (and (stringp text) (not (string-empty-p text)) (che-tui--color-enabled-p))
      (if (string-match "\\(\n+\\)\\'" text)
          (let ((nls (match-string 1 text))
                (body (substring text 0 (match-beginning 1))))
            (if (string-empty-p body)
                text
              (format "\033[%sm%s\033[0m%s" code body nls)))
        (format "\033[%sm%s\033[0m" code text))
    (or text "")))

(defun che-tui--bold (text) (che-tui--ansi "1" text))
(defun che-tui--dim (text) (che-tui--ansi "2" text))
(defun che-tui--italic (text) (che-tui--ansi "3" text))
(defun che-tui--underline (text) (che-tui--ansi "4" text))
(defun che-tui--cyan (text) (che-tui--ansi "36" text))
(defun che-tui--bold-cyan (text) (che-tui--ansi "1;36" text))
(defun che-tui--green (text) (che-tui--ansi "32" text))
(defun che-tui--bold-green (text) (che-tui--ansi "1;32" text))
(defun che-tui--yellow (text) (che-tui--ansi "33" text))
(defun che-tui--bold-yellow (text) (che-tui--ansi "1;33" text))
(defun che-tui--red (text) (che-tui--ansi "31" text))
(defun che-tui--bold-red (text) (che-tui--ansi "1;31" text))
(defun che-tui--magenta (text) (che-tui--ansi "35" text))
(defun che-tui--bold-magenta (text) (che-tui--ansi "1;35" text))
(defun che-tui--blue (text) (che-tui--ansi "34" text))
(defun che-tui--bold-blue (text) (che-tui--ansi "1;34" text))

(defun che-tui-format-user-message (text &optional tag)
  "Format user prompt TEXT with a highlighted badge TAG and soft background tint."
  (let* ((badge-str (or tag "[You]"))
         (lines (split-string (or text "") "\n"))
         (first-line (or (car lines) ""))
         (rest-lines (cdr lines)))
    (if (not (che-tui--color-enabled-p))
        (mapconcat #'identity
                   (cons (format "%s %s" badge-str first-line)
                         (mapcar (lambda (l) (concat "      " l)) rest-lines))
                   "\n")
      (let ((badge (che-tui--ansi "1;7;36" (format " %s " badge-str)))
            (body-tint (lambda (s)
                         (che-tui--ansi "1;38;5;234;48;5;195" (format " %s " s))))
            (cont-badge (che-tui--ansi "1;36" "  ▎   ")))
        (mapconcat #'identity
                   (cons (concat badge (funcall body-tint first-line))
                         (mapcar (lambda (l)
                                   (concat cont-badge (funcall body-tint l)))
                                 rest-lines))
                   "\n")))))

(defun che-tui--strip-ansi (text)
  "Remove ANSI CSI and OSC 8 escape sequences from TEXT."
  (if (not (stringp text))
      ""
    (let* ((no-osc (replace-regexp-in-string
                    "\033\\]8;;[^\033\a]*\\(?:\033\\\\\\|\a\\)" "" text))
           (no-csi (replace-regexp-in-string
                    "\033\\[[0-9;?]*[ -/]*[@-~]" "" no-osc)))
      no-csi)))

(defun che-tui--visible-width (text)
  "Return the visible display column width of TEXT without ANSI escapes."
  (let ((plain (che-tui--strip-ansi (or text ""))))
    (if (fboundp 'string-width)
        (string-width plain)
      (length plain))))

(defun che-tui-term-width (&optional default-cols)
  "Return current terminal width in columns, clamped between 48 and 240."
  (let* ((env-cols (getenv "COLUMNS"))
         (parsed (and (stringp env-cols) (string-to-number env-cols)))
         (fw (and (fboundp 'frame-width) (ignore-errors (frame-width))))
         (raw (cond
               ((and (integerp che-tui-term--live-cols) (> che-tui-term--live-cols 0))
                che-tui-term--live-cols)
               ((and (integerp parsed) (> parsed 0)) parsed)
               ((and (integerp fw) (> fw 10) (not (= fw 80))) fw)
               ((and (integerp fw) (> fw 0)) fw)
               ((integerp default-cols) default-cols)
               (t 80))))
    (max 48 (min 240 raw))))

(defun che-tui-term-height (&optional default-rows)
  "Return current terminal height in rows."
  (let* ((env-rows (getenv "LINES"))
         (parsed (and (stringp env-rows) (string-to-number env-rows)))
         (fh (and (fboundp 'frame-height) (ignore-errors (frame-height))))
         (raw (cond
               ((and (integerp che-tui-term--live-rows) (> che-tui-term--live-rows 0))
                che-tui-term--live-rows)
               ((and (integerp parsed) (> parsed 0)) parsed)
               ((and (integerp fh) (> fh 0)) fh)
               ((integerp default-rows) default-rows)
               (t 24))))
    (max 12 raw)))

(defun che-tui-term-rule (&optional width char)
  "Return a dimmed horizontal rule of WIDTH columns using CHAR (default `─')."
  (let ((w (or width (min 88 (- (che-tui-term-width) 2))))
        (ch (or char ?─)))
    (che-tui--dim (make-string (max 8 w) ch))))

(defun che-tui-term-labeled-rule (label &optional width)
  "Return a horizontal rule with embedded LABEL."
  (let* ((w (or width (min 88 (- (che-tui-term-width) 2))))
         (clean-label (string-trim (or label "")))
         (vis-len (che-tui--visible-width clean-label))
         (rem (max 4 (- w vis-len 5))))
    (concat (che-tui--dim "── ")
            (che-tui--bold clean-label)
            " "
            (che-tui--dim (make-string rem ?─)))))

(defun che-tui-term-box (title lines &optional width border-color-fn)
  "Render a Unicode rounded box with TITLE and body LINES."
  (let* ((w (or width (min 88 (- (che-tui-term-width) 2))))
         (inner-w (max 20 (- w 4)))
         (color-fn (or border-color-fn #'che-tui--dim))
         (title-str (if (and title (not (string-empty-p title)))
                        (format " %s " title)
                      ""))
         (title-vis (che-tui--visible-width title-str))
         (top-dashes (max 1 (- w 2 title-vis)))
         (top-line (concat (funcall color-fn "╭─")
                           (if (string-empty-p title-str)
                               (funcall color-fn "─")
                             (che-tui--bold title-str))
                           (funcall color-fn (make-string (max 1 (1- top-dashes)) ?─))
                           (funcall color-fn "╮\n")))
         (bot-line (concat (funcall color-fn "╰")
                           (funcall color-fn (make-string (- w 2) ?─))
                           (funcall color-fn "╯\n")))
         (body-out nil))
    (dolist (line lines)
      (let* ((sublines (split-string (or line "") "\n"))
             (bar (funcall color-fn "│")))
        (dolist (sub sublines)
          (let* ((vis (che-tui--visible-width sub))
                 (pad (max 0 (- inner-w vis))))
            (push (concat bar " " sub (make-string pad ?\s) " " bar "\n")
                  body-out)))))
    (concat top-line (apply #'concat (nreverse body-out)) bot-line)))

(defun che-tui-term-progress-bar (percent &optional width)
  "Render an ASCII/Unicode progress bar for PERCENT (0..100) of WIDTH chars."
  (let* ((w (max 6 (or width 16)))
         (pct (max 0 (min 100 (round (or percent 0)))))
         (filled (round (* (/ pct 100.0) w)))
         (empty (max 0 (- w filled)))
         (bar (concat (make-string filled ?█) (make-string empty ?░))))
    (cond
     ((>= pct 85) (che-tui--red bar))
     ((>= pct 65) (che-tui--yellow bar))
     (t (che-tui--green bar)))))

(defun che-tui-term-osc8-link (url label)
  "Wrap LABEL in an OSC 8 terminal hyperlink pointing to URL."
  (if (and (stringp url) (not (string-empty-p url))
           (stringp label) (not (string-empty-p label))
           (che-tui--osc8-enabled-p))
      (format "\033]8;;%s\033\\%s\033]8;;\033\\" url label)
    (or label url "")))

(defun che-tui-term-file-link (path &optional display-label line)
  "Format PATH (and optional LINE) as a clickable OSC 8 `file://' hyperlink."
  (let* ((abs (expand-file-name path))
         (url (concat "file://" abs (if line (format "#L%d" line) "")))
         (label (or display-label
                    (concat path (if line (format ":%d" line) "")))))
    (che-tui-term-osc8-link url (che-tui--cyan label))))

(defun che-tui-term-copy-to-clipboard (text)
  "Copy TEXT to the system clipboard or emit OSC 52.
Returns a plist `(:ok t :method METHOD :bytes N)'."
  (let ((payload (or text "")))
    (setq che-tui--last-copied-text payload)
    (let ((method nil)
          (copied nil))
      (dolist (cand '(("pbcopy")
                      ("wl-copy")
                      ("xclip" "-selection" "clipboard")
                      ("xsel" "--clipboard" "--input")
                      ("clip.exe")))
        (when (and (not copied) (executable-find (car cand)))
          (condition-case nil
              (with-temp-buffer
                (insert payload)
                (let ((status (apply #'call-process-region
                                     (point-min) (point-max)
                                     (car cand) nil nil nil (cdr cand))))
                  (when (eql status 0)
                    (setq copied t
                          method (car cand)))))
            (error nil))))
      (unless copied
        (when (and (fboundp 'base64-encode-string) (che-tui--color-enabled-p))
          (let ((b64 (base64-encode-string
                      (encode-coding-string payload 'utf-8) t)))
            (princ (format "\033]52;c;%s\a" b64))
            (setq copied t
                  method "osc52"))))
      (list :ok copied
            :method (or method "memory")
            :bytes (string-bytes payload)))))

(defun che-tui-term--scratch-dir ()
  "Return a persistent scratch directory under `~/.che/scratch/'."
  (let ((dir (expand-file-name "scratch/" (expand-file-name "~/.che/"))))
    (unless (file-directory-p dir)
      (make-directory dir t))
    dir))

(defun che-tui-term-edit-external (&optional initial-text suffix)
  "Open INITIAL-TEXT in `$VISUAL' or `$EDITOR' and return the edited string.
Uses `~/.che/scratch/' for temporary buffer storage and deletes the file on exit."
  (let* ((dir (che-tui-term--scratch-dir))
         (ext (or suffix ".md"))
         (file (expand-file-name
                (format "tui-edit-%d-%04x%s"
                        (round (float-time))
                        (random #xffff)
                        ext)
                dir))
         (editor (or (getenv "VISUAL")
                     (getenv "EDITOR")
                     (and (executable-find "nvim") "nvim")
                     (and (executable-find "vim") "vim")
                     (and (executable-find "nano") "nano")
                     "vi")))
    (unwind-protect
        (progn
          (with-temp-file file
            (when (and (stringp initial-text) (not (string-empty-p initial-text)))
              (insert initial-text)))
          (let* ((was-screen (and (boundp 'che-tui-screen--active)
                                  (symbol-value 'che-tui-screen--active)))
                 (shell (or (getenv "SHELL") "/bin/sh"))
                 (cmd (format "%s %s" editor (shell-quote-argument file)))
                 status)
            (unwind-protect
                (progn
                  (when (and was-screen (fboundp 'che-tui-screen-suspend))
                    (funcall 'che-tui-screen-suspend))
                  (setq status (call-process shell nil t nil "-c" cmd)))
              (when (and was-screen (fboundp 'che-tui-screen-resume))
                (funcall 'che-tui-screen-resume)))
            (if (and (eql status 0) (file-exists-p file))
                (with-temp-buffer
                  (insert-file-contents file)
                  (string-trim (buffer-string)))
              nil)))
      (when (file-exists-p file)
        (ignore-errors (delete-file file))))))

(defun che-tui-term-select (prompt candidates &optional max-visible)
  "Interactively select one entry from CANDIDATES in the terminal.
CANDIDATES may be a list of strings or `(LABEL . VALUE)' cons cells.
Supports selecting by 1-based index (`1'..`N'), substring filter (`/text'
or plain text), or `q' / empty to cancel.
Returns the selected VALUE (or string), or nil when cancelled."
  (let* ((normalized
          (mapcar (lambda (c)
                    (if (consp c) c (cons (format "%s" c) c)))
                  candidates))
         (filtered normalized)
         (limit (or max-visible 12))
         (done nil)
         (selected nil))
    (if (null normalized)
        nil
      (while (not done)
        (let ((shown (seq-take filtered limit))
              (total (length filtered)))
          (princ (concat "\n" (che-tui--bold prompt) "\n"))
          (cl-loop for item in shown
                   for idx from 1
                   do (princ (format "  %s %s\n"
                                     (che-tui--bold-cyan (format "[%2d]" idx))
                                     (car item))))
          (when (> total limit)
            (princ (che-tui--dim
                    (format "  ... (%d more; type text to filter)\n"
                            (- total limit)))))
          (let* ((ask (che-tui--dim
                       "Select [1-N, filter text, or Enter/q to cancel]: "))
                 (raw (if che-tui-select-input-function
                          (funcall che-tui-select-input-function prompt filtered)
                        (condition-case nil
                            (read-from-minibuffer ask)
                          (end-of-file nil))))
                 (input (string-trim (or raw ""))))
            (cond
             ((or (null raw)
                  (string-empty-p input)
                  (member (downcase input) '("q" "quit" "cancel")))
              (setq done t
                    selected nil))
             ((string-match-p "\\`[0-9]+\\'" input)
              (let ((idx (1- (string-to-number input))))
                (if (and (>= idx 0) (< idx (length filtered)))
                    (setq selected (cdr (nth idx filtered))
                          done t)
                  (princ (che-tui--red
                          (format "  Invalid selection #%s (1-%d)\n"
                                  input (length filtered)))))))
             (t
              (let* ((query (downcase (string-remove-prefix "/" input)))
                     (matches
                      (seq-filter
                       (lambda (item)
                         (string-match-p (regexp-quote query)
                                         (downcase (car item))))
                       normalized)))
                (cond
                 ((= (length matches) 1)
                  (setq selected (cdar matches)
                        done t))
                 ((> (length matches) 1)
                  (setq filtered matches))
                 (t
                  (princ (che-tui--yellow
                          (format "  No match for %S; showing all %d items.\n"
                                  input (length normalized))))
                  (setq filtered normalized)))))))))
      selected)))

(provide 'che-tui-term)
;;; che-tui-term.el ends here
