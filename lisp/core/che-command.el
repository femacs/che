;;; che-command.el --- Chat input command parsing -*- lexical-binding: t -*-

;;; Commentary:
;; Parses a line of chat input into a command description.  Input methods
;; that produce fullwidth characters must reach the same commands as
;; ASCII, so fullwidth forms are folded -- letters and digits as well as
;; punctuation, because an input method left in fullwidth mode turns a
;; typed `/help' into `／ｈｅｌｐ' and the name is as affected as the slash.
;;
;; What gets folded is decided by ownership, not by appearance: a string is
;; folded when this program is the thing that interprets it.  The prefix,
;; the command name and the separator are ours.  A shell body is not: `！'
;; is our command -- it is shorthand for `/cmd' -- but the `ls' after it is
;; that command's argument, the content handed to whatever executes it, and
;; we have no more authority to rewrite it than we have to interpret it.
;; The same goes for a prompt, a queued note and literal text.
;;
;; That leaves the arguments we do read: the command name after `/auto', the
;; keyword after `/drop', a model id, a help topic.  Those never leave the
;; program, so they are folded -- by their handlers, through
;; `che-command-fold-name', because the parser cannot tell them from the
;; prompt sitting in the same position one command along.
;;
;; See decision 0014.

;;; Code:

(require 'subr-x)

(defconst che-command--whitespace-regexp "[ \t\n\r\u3000]"
  "Whitespace that can separate a command name from its argument.")

(defconst che-command--fullwidth-offset #xFEE0
  "Distance from a fullwidth form to the ASCII character it stands for.
The Halfwidth and Fullwidth Forms block lays U+FF01 to U+FF5E out in the
same order as ASCII #x21 to #x7E, so one subtraction covers the whole
range.")

(defun che-command--fullwidth-ascii (char)
  "Return the ASCII character CHAR is the fullwidth form of, or nil.

Letters and digits are included, not only punctuation.  An input method
left in fullwidth mode produces `／ｈｅｌｐ' for a typed `/help', and
listing punctuation alone got the slash but left the name unreadable, so
the command was not found and the line was sent to the model as text.

Deliberately limited to this one block: CJK ideographs are outside it, so
a command named in Chinese is not touched."
  (cond
   ((eq char ?\u3000) ?\s)
   ((and (>= char ?\uFF01) (<= char ?\uFF5E))
    (- char che-command--fullwidth-offset))))

(defun che-command-trim (text)
  "Return TEXT without surrounding whitespace.
Trims the ideographic space as well as ASCII whitespace."
  (let ((pattern (concat che-command--whitespace-regexp "+")))
    (string-trim (or text "") pattern pattern)))

(defun che-command-fold-char (char)
  "Return the ASCII character CHAR stands for in command syntax."
  (or (che-command--fullwidth-ascii char) char))

(defun che-command-fold-syntax (text)
  "Return TEXT with fullwidth forms folded to ASCII.
Only call this on text this program interprets, never on a shell body or a
prompt: those are content on their way out, and folding them would rewrite
what was meant."
  (apply #'string (mapcar #'che-command-fold-char (string-to-list (or text "")))))

(defun che-command-fold-name (text)
  "Return TEXT folded to ASCII, for an argument read as a name.

For the arguments a command interprets rather than passes on: the command
name after `/auto', the keyword after `/drop', a model id, a help topic.
These belong to this program's own vocabulary even though they sit in an
argument position, so they fold.

The parser cannot do it, because the same position in the next command
holds a shell body or a prompt, and there a fullwidth character may be
exactly what was meant.  Hence the division: the parser folds syntax, and
a handler folds an argument it is going to compare against a fixed name.

Case is left alone; callers that match case-insensitively already
`downcase' on top of this."
  (che-command-fold-syntax (che-command-trim text)))

(defun che-command-fold-path (path)
  "Return PATH with fullwidth slash and tilde folded to ASCII.
Other fullwidth characters stay, because a directory name may contain
them."
  (replace-regexp-in-string
   "～" "~" (replace-regexp-in-string "／" "/" (or path ""))))

(defun che-command-parse (input)
  "Parse INPUT into a plist describing the requested command.

The plist always carries `:kind', one of these symbols:

`empty'         nothing to send
`literal'       `:arg' must be sent verbatim, with no interpretation
`shell-repeat'  run the previous shell command again
`shell'         run `:arg' as a shell command
`query'         ask the AI `:arg' without recording it in the session
`slash'         run the command named `:name' with `:arg'
`note'          ordinary message text in `:arg'

`:text' always holds the trimmed input, which a caller needs when it
decides to treat an unrecognized command as ordinary text.

Arguments are returned as typed.  Only prefixes and slash command names
are folded to ASCII."
  (let ((text (che-command-trim input)))
    (append
     (if (string-empty-p text)
         (list :kind 'empty)
       (let ((lead (che-command-fold-char (aref text 0)))
             (rest (substring text 1)))
         (cond
          ((eq lead ?\\) (list :kind 'literal :arg rest))
          ((eq lead ?!) (che-command--parse-bang rest))
          ((eq lead ??) (list :kind 'query :arg (che-command-trim rest)))
          ((eq lead ?/) (che-command--parse-slash rest))
          (t (list :kind 'note :arg text)))))
     (list :text text))))

(defun che-command--parse-bang (rest)
  "Parse REST, the input that followed a leading bang."
  (if (and (not (string-empty-p rest))
           (eq (che-command-fold-char (aref rest 0)) ?!)
           ;; Only a bare doubled bang repeats history; `!!foo' stays a
           ;; shell body so it fails in the shell instead of silently
           ;; running something else.
           (string-empty-p (che-command-trim (substring rest 1))))
      (list :kind 'shell-repeat)
    (list :kind 'shell :arg (che-command-trim rest))))

(defun che-command--parse-slash (rest)
  "Parse REST, the input that followed a leading slash."
  (let* ((split (or (string-match che-command--whitespace-regexp rest)
                    (length rest)))
         (name (downcase (che-command-fold-syntax (substring rest 0 split)))))
    (list :kind 'slash
          :name name
          :arg (che-command-trim (substring rest split)))))

(provide 'che-command)
;;; che-command.el ends here
