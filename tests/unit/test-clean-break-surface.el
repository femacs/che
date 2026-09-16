;;; test-clean-break-surface.el --- No dead compatibility shims -*- lexical-binding: t -*-

;; Copyright (C) 2026 chat.el contributors

;;; Commentary:

;; This project replaces its internal designs outright rather than carrying the
;; old ones beside the new: obsolete state is refused, obsolete entry points are
;; deleted.  What that rule cannot do by itself is notice a shim that was left
;; behind after its last caller moved on -- nothing references it, nothing fails,
;; and it accumulates.
;;
;; The guard is narrow on purpose.  It looks only at *internal* definitions (the
;; double-dash names) whose names advertise the fact that they exist for
;; compatibility, and asks that something still uses them.  Provider
;; compatibility factories (`chat-llm-register-openai-compatible-provider' and
;; friends) are public API and deliberately outside it, as is interactive
;; recovery tooling, and both are named accordingly.

;;; Code:

(require 'ert)
(require 'test-helper)

(defconst test-clean-break--root
  ;; This file lives in tests/unit/, so the product root is two levels up.
  (file-name-as-directory
   (expand-file-name "../.." (file-name-directory load-file-name))))

(defun test-clean-break--elisp-files ()
  "Return every Emacs Lisp file in the product."
  (seq-filter (lambda (file) (string-suffix-p ".el" file))
              (directory-files-recursively
               (expand-file-name "lisp" test-clean-break--root)
               "")))

(ert-deftest test-clean-break-leaves-no-unused-compatibility-helper ()
  "Every internal helper whose name says \"compatibility\" is used somewhere.

An internal helper nobody calls is the residue of a design that has already been
replaced, which is exactly what this project deletes rather than keeps."
  (let ((sources (mapcar (lambda (file)
                           (cons file (with-temp-buffer
                                        (insert-file-contents file)
                                        (buffer-string))))
                         (test-clean-break--elisp-files)))
        (orphans nil))
    (dolist (entry sources)
      (let* ((file (car entry))
             (text (cdr entry))
             (names (let (found)
                      (with-temp-buffer
                        (insert text)
                        (goto-char (point-min))
                        (while (re-search-forward
                                "^(\\(?:defun\\|defmacro\\|defsubst\\|defvar\\|defconst\\|defcustom\\)[ \t]+\\([a-z][a-z0-9-]*\\)"
                                nil t)
                          (let ((name (match-string 1)))
                            (when (and (string-match-p "--" name)
                                       (string-match-p
                                        "compat\\|legacy\\|deprecat\\|obsolete"
                                        name))
                              (push name found)))))
                      found)))
        (dolist (name names)
          (let ((references 0))
            (dolist (other sources)
              (with-temp-buffer
                (insert (cdr other))
                (goto-char (point-min))
                (while (re-search-forward (format "\\b%s\\b" (regexp-quote name)) nil t)
                  (cl-incf references))))
            ;; One reference is the definition itself.
            (when (<= references 1)
              (push (format "%s (%s)" name (file-name-nondirectory file)) orphans))))))
    (should-not orphans)))

(provide 'test-clean-break-surface)
;;; test-clean-break-surface.el ends here
