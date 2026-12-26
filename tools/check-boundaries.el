;;; check-boundaries.el --- Static architecture, async, and hygiene gate -*- lexical-binding: t; -*-

;;; Commentary:
;; Enforces three non-negotiable invariants across the repository:
;;   1. Component / Base / Assembly layering boundaries and acyclic DAG.
;;   2. Zero synchronous/blocking calls outside `che-host-common.el'.
;;   3. Zero external reference architecture/library names, personal paths, or secrets.

;;; Code:

(require 'cl-lib)
(require 'subr-x)

(defconst che-check--root
  (file-name-directory
   (directory-file-name
    (file-name-directory (or load-file-name buffer-file-name default-directory))))
  "Repository root directory.")

(defun che-check--read-file (path)
  "Read UTF-8 file contents at PATH."
  (with-temp-buffer
    (insert-file-contents path)
    (buffer-string)))

(defun che-check--elisp-files (dir)
  "Return sorted `.el' files recursively under DIR inside repo root."
  (let ((abs (expand-file-name dir che-check--root)))
    (if (file-directory-p abs)
        (sort (directory-files-recursively abs "\\.el\\'") #'string<)
      nil)))

(defun che-check--strip-elisp-comments-and-strings (text)
  "Return code TEXT with comments and string literals stripped in O(N) time."
  (let* ((len (length text))
         (i 0)
         (out nil))
    (while (< i len)
      (let ((c (aref text i)))
        (cond
         ((= c ?\;)
          (while (and (< i len) (/= (aref text i) ?\n))
            (setq i (1+ i))))
         ((= c ?\")
          (setq i (1+ i))
          (while (and (< i len) (/= (aref text i) ?\"))
            (if (= (aref text i) ?\\)
                (setq i (+ i 2))
              (setq i (1+ i))))
          (when (< i len) (setq i (1+ i))))
         ((and (= c ??) (< (1+ i) len))
          (push c out)
          (push (aref text (1+ i)) out)
          (setq i (+ i 2)))
         (t
          (push c out)
          (setq i (1+ i))))))
    (apply #'string (nreverse out))))

(defun che-check--extract-requires (path)
  "Return list of required feature symbols in Elisp file PATH."
  (let ((reqs nil))
    (with-temp-buffer
      (insert-file-contents path)
      (goto-char (point-min))
      (condition-case nil
          (while t
            (let ((form (read (current-buffer))))
              (when (and (consp form)
                         (eq (car form) 'require)
                         (consp (cdr form))
                         (consp (cadr form))
                         (eq (car (cadr form)) 'quote)
                         (symbolp (cadr (cadr form))))
                (push (symbol-name (cadr (cadr form))) reqs))))
        (end-of-file nil)))
    (nreverse reqs)))

(defun che-check--component-dir-name (path)
  "Extract component name for PATH under `lisp/components/<name>/', or nil."
  (let ((rel (file-relative-name path che-check--root)))
    (when (string-match "\\`lisp/components/\\([^/]+\\)/" rel)
      (match-string 1 rel))))

(defun che-check--layer-and-dag (errors)
  "Check Component / Base / Assembly boundaries and acyclic component DAG.
Appends violations to ERRORS list symbol."
  (let* ((comp-files (che-check--elisp-files "lisp/components"))
         (base-files (che-check--elisp-files "lisp/bases"))
         (asm-files (che-check--elisp-files "lisp/assemblies"))
         (comp-names (delete-dups (delq nil (mapcar #'che-check--component-dir-name comp-files))))
         (dag (make-hash-table :test 'equal)))
    (dolist (c comp-names) (puthash c nil dag))
    ;; Components
    (dolist (file comp-files)
      (let* ((rel (file-relative-name file che-check--root))
             (self-comp (che-check--component-dir-name file))
             (self-pub (concat "che-" self-comp))
             (reqs (che-check--extract-requires file)))
        (dolist (r reqs)
          (cond
           ((or (string-prefix-p "che-base-" r)
                (string-prefix-p "che-assembly-" r))
            (push (format "[BOUNDARY] %s illegally requires upper layer '%s" rel r)
                  (symbol-value errors)))
           ((and (string-prefix-p "che-" r)
                 (not (string-equal r self-pub))
                 (not (string-prefix-p (concat self-pub "-") r)))
            (if (member (substring r 4) comp-names)
                (let ((dep (substring r 4)))
                  (unless (member dep (gethash self-comp dag))
                    (puthash self-comp (cons dep (gethash self-comp dag)) dag)))
              (push (format "[BOUNDARY] %s requires non-public internal/unknown module '%s" rel r)
                    (symbol-value errors))))))))
    ;; Cycle detection on component DAG
    (let ((state (make-hash-table :test 'equal)))
      (cl-labels ((visit (node path)
                    (let ((s (gethash node state)))
                      (cond
                       ((eq s 'visiting)
                        (push (format "[DAG-CYCLE] Component dependency cycle: %s"
                                      (string-join (reverse (cons node path)) " -> "))
                              (symbol-value errors)))
                       ((null s)
                        (puthash node 'visiting state)
                        (dolist (nxt (gethash node dag))
                          (visit nxt (cons node path)))
                        (puthash node 'done state))))))
        (dolist (c comp-names) (visit c nil))))
    ;; Bases & Assemblies cannot cross-require other components' internals
    (dolist (file (append base-files asm-files))
      (let* ((rel (file-relative-name file che-check--root))
             (reqs (che-check--extract-requires file)))
        (dolist (r reqs)
          (when (and (string-prefix-p "che-" r)
                     (not (string-prefix-p "che-base-" r))
                     (not (string-prefix-p "che-assembly-" r))
                     (not (member (substring r 4) comp-names)))
            (push (format "[BOUNDARY] %s requires private component module '%s" rel r)
                  (symbol-value errors))))))))

(defun che-check--full-async (errors)
  "Check that no file in `lisp/' outside `che-host-common.el' uses blocking primitives."
  (let ((banned '("url-retrieve-synchronously"
                  "call-process"
                  "call-process-region"
                  "shell-command"
                  "shell-command-to-string"
                  "sleep-for"
                  "accept-process-output")))
    (dolist (file (che-check--elisp-files "lisp"))
      (let ((rel (file-relative-name file che-check--root)))
        (unless (string-equal rel "lisp/components/host/che-host-common.el")
          (let ((code (che-check--strip-elisp-comments-and-strings
                       (che-check--read-file file))))
            (when (string-match-p "\\_<che-host-drain-events\\_>" code)
              (with-temp-buffer
                (insert (che-check--read-file file))
                (goto-char (point-min))
                (condition-case nil
                    (while t
                      (let ((form (read (current-buffer))))
                        (when (and (consp form) (memq 'che-host-drain-events (flatten-tree form))
                                   (not (and (eq (car form) 'defun)
                                             (memq (cadr form)
                                                   '(che-base-tui-start che-base-acp-serve-stdio
                                                     che-base-cli--cmd-run che-base-daemon-cli-main)))))
                          (push (format "[SYNC-BAN] %s spins the host event loop" rel)
                                (symbol-value errors)))))
                  (end-of-file nil))))
            (dolist (fn banned)
              (when (string-match-p (format "\\_<%s\\_>" (regexp-quote fn)) code)
                (push (format "[SYNC-BAN] %s references forbidden blocking primitive `%s'" rel fn)
                      (symbol-value errors))))))))))

(defun che-check--hygiene (errors-list)
  "Verify zero third-party architecture/library names, personal paths, or secrets."
  (let* ((banned-words
          (list (concat "poly" "lith")
                (concat "cor" "dis")
                (concat "koi" "shi")
                (concat "open" "claw")
                (concat "her" "mes")
                (concat "rr" "ule")
                (concat "ical" "endar")
                (concat "qua" "rtz")
                (concat "sys" "temd")
                (concat "later" "\\.js")
                (concat "date" "util")
                (concat "cro" "nex")
                (concat "pi-" "agent")
                (concat "deepseek-" "harness")
                (concat "agent-" "shell")
                (concat "claude" "[_-]code")
                (concat "group" "ultra")
                (concat "xing" "ren")
                (concat "agen" "tex")
                (concat "agen" "tix")
                (concat "frame" "work")
                (concat "termini-" "platform")
                (concat "emacs\\." "chat")
                (concat "bjl" "clc")
                (concat "open" "code")))
         (banned-re (concat "\\b\\(" (string-join banned-words "\\|") "\\)\\b"))
         (files (cl-remove-if
                 (lambda (p)
                   (let ((rel (file-relative-name p che-check--root)))
                     (or (string-prefix-p ".git/" rel)
                         (string-prefix-p ".local/" rel)
                         (string-prefix-p "assets/" rel)
                         (string-equal rel "tools/check-boundaries.el"))))
                 (directory-files-recursively che-check--root ".*"))))
    (dolist (file files)
      (when (and (file-regular-p file)
                 (string-match-p "\\.\\(el\\|eli\\|html\\|css\\|md\\|txt\\|sh\\|json\\|yml\\)\\'\\|\\`\\(Makefile\\|AGENTS\\.md\\|README\\.md\\|che\\)\\'"
                                 (file-name-nondirectory file)))
        (let ((rel (file-relative-name file che-check--root))
              (text (che-check--read-file file))
              (case-fold-search t))
          (when (string-match-p banned-re text)
            (push (format "[HYGIENE] %s contains forbidden external reference term" rel)
                  errors-list))
          (when (string-match-p (concat "/User" "s/[a-zA-Z0-9._-]+/") text)
            (push (format "[HYGIENE] %s contains personal absolute /Users/ path" rel)
                  errors-list))
          (let ((case-fold-search nil))
            (when (string-match-p (concat "\\(?:\\`\\|[^A-Za-z0-9_./-]\\)/ho" "me/[a-z0-9._-]+/") text)
              (push (format "[HYGIENE] %s contains personal absolute /home/ path" rel)
                    errors-list)))
          (when (string-match-p "\\_<\\(sk-[A-Za-z0-9]\\{20,\\}\\|ghp_[A-Za-z0-9]\\{20,\\}\\|AKIA[0-9A-Z]\\{16\\}\\)\\_>" text)
            (push (format "[SECRET] %s contains potential hardcoded credential" rel)
                  errors-list)))))
    errors-list))

(defvar che-check--errors nil)

(defun che-check-main ()
  "Run all boundary, async, and hygiene gates."
  (setq che-check--errors nil)
  (che-check--layer-and-dag 'che-check--errors)
  (che-check--full-async 'che-check--errors)
  (setq che-check--errors (che-check--hygiene che-check--errors))
  (if che-check--errors
      (progn
        (dolist (e (nreverse che-check--errors))
          (princ (concat e "\n")))
        (kill-emacs 1))
    (princ "check-boundaries: OK (layer/DAG + full-async + hygiene passed)\n")
    (kill-emacs 0)))

(che-check-main)
;;; check-boundaries.el ends here
