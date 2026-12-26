;;; che-rules.el --- Hierarchical AGENTS.md rules loader -*- lexical-binding: t; -*-

;;; Commentary:
;; Discovers and loads hierarchical instruction files (profile AGENTS.md plus
;; ancestor-to-cwd AGENTS.md and .che/rules/*.md) deterministically without
;; duplicate entries.

;;; Code:

(require 'cl-lib)
(require 'che-host)
(require 'che-config)
(require 'che-kernel)

(defun che-rules--ancestor-chain (root-dir cwd)
  "Return directory list from ROOT-DIR down to CWD inclusive.
Signal if the explicit root is outside the ancestor chain."
  (let* ((abs-cwd (directory-file-name (file-truename (expand-file-name cwd))))
         (abs-root (when (and (stringp root-dir) (file-directory-p root-dir))
                     (directory-file-name (file-truename (expand-file-name root-dir)))))
         (cur abs-cwd)
         (acc nil))
    (unless (or (equal abs-cwd abs-root)
                (and abs-root (file-in-directory-p abs-cwd abs-root)))
      (error "Rule root must contain the working directory"))
    (while cur
      (push cur acc)
      (let ((parent (directory-file-name (file-name-directory cur))))
        (cond
         ((and abs-root (string= cur abs-root))
          (setq cur nil))
         ((or (null parent) (string= parent cur))
          (setq cur nil))
         (t
          (setq cur parent)))))
    acc))

(defun che-rules--add-if-file (path scope seen acc)
  "If PATH is a readable regular file not in SEEN, append rule entry to ACC."
  (if (and (stringp path) (file-regular-p path) (file-readable-p path))
      (let ((real (file-truename path)))
        (if (member real seen)
            (cons seen acc)
          (let ((content (che-host-read-file real)))
            (cons (cons real seen)
                  (append acc
                          (list (list (cons 'path real)
                                      (cons 'scope scope)
                                      (cons 'sha256 (che-host-sha256 content))
                                      (cons 'content content))))))))
    (cons seen acc)))

(defun che-rules-load (cwd &optional profile project-root root-dir)
  "Load ordered rules for CWD under PROFILE and optional PROJECT-ROOT.
ROOT-DIR overrides config profile storage root for isolated tests.
Returns list of alists with `path', `scope', `sha256', and `content'."
  (let* ((pdir (che-config-profile-dir (or profile "default") root-dir))
         ;; A nested rules directory must not shadow the repository policy.
         (proj (or project-root (locate-dominating-file cwd ".git")
                   (che-config-find-project-root cwd)))
         (dirs (che-rules--ancestor-chain (or proj cwd) cwd))
         (seen nil)
         (acc nil))
    ;; Profile-level global AGENTS.md
    (let ((res (che-rules--add-if-file
                (expand-file-name "AGENTS.md" pdir) 'profile seen acc)))
      (setq seen (car res) acc (cdr res)))
    ;; Profile-level rules/*.md
    (let ((prules (expand-file-name "rules" pdir)))
      (when (file-directory-p prules)
        (dolist (f (sort (directory-files prules t "\\.md\\'") #'string<))
          (let ((res (che-rules--add-if-file f 'profile-rule seen acc)))
            (setq seen (car res) acc (cdr res))))))
    ;; Ancestor project-root -> cwd AGENTS.md & .che/rules/*.md
    (dolist (dir dirs)
      (let ((res (che-rules--add-if-file
                  (expand-file-name "AGENTS.md" dir) 'workspace seen acc)))
        (setq seen (car res) acc (cdr res)))
      (let ((local-rules (expand-file-name ".che/rules" dir)))
        (when (file-directory-p local-rules)
          (dolist (f (sort (directory-files local-rules t "\\.md\\'") #'string<))
            (let ((res (che-rules--add-if-file f 'workspace-rule seen acc)))
              (setq seen (car res) acc (cdr res)))))))
    acc))

(defun che-rules-format (rules)
  "Format RULES alist list into a deterministic prompt section."
  (if (null rules)
      ""
    (mapconcat
     (lambda (r)
       (format "### Rule (%s): %s\n%s"
               (alist-get 'scope r)
               (alist-get 'path r)
               (string-trim (alist-get 'content r))))
     rules
     "\n\n")))

(defun che-rules-register (ctx)
  "Register the hierarchical rules loader on kernel context CTX."
  (che-kernel-register
   ctx
   (list :name 'rules
         :purpose "Resolve ordered profile and workspace instructions."
         :provides '(rules)
         :requires '()
         :activate
         (lambda (_fiber)
           (list
            (cons 'rules
                  (lambda (op &rest args)
                    (pcase op
                      ('load (apply #'che-rules-load args))
                      ('format (apply #'che-rules-format args))
                      (_ (error "Unknown rules op: %S" op))))))))))

(provide 'che-rules)
;;; che-rules.el ends here
