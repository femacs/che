;;; che-skills.el --- Progressive SKILL.md discovery and on-demand loading -*- lexical-binding: t; -*-

;;; Commentary:
;; Discovers SKILL.md manifests across profile and project skill roots,
;; parses YAML frontmatter metadata into compact `che-skill-entry' descriptors,
;; and loads full skill bodies only on explicit `che-skills-load'.

;;; Code:

(require 'cl-lib)
(require 'che-host)
(require 'che-types)
(require 'che-config)
(require 'che-kernel)

(defun che-skills--strip-quotes (s)
  "Trim surrounding quotes and whitespace from scalar string S."
  (let ((trim (string-trim s)))
    (if (and (>= (length trim) 2)
             (or (and (string-prefix-p "\"" trim) (string-suffix-p "\"" trim))
                 (and (string-prefix-p "'" trim) (string-suffix-p "'" trim))))
        (substring trim 1 -1)
      trim)))

(defun che-skills--parse-frontmatter (text)
  "Parse leading YAML frontmatter from TEXT.
Returns `(metadata-alist . body-string)'."
  (if (string-match "\\`---[ \t]*\n\\(\\(?:.\\|\n\\)*?\\)\n---[ \t]*\n?" text)
      (let* ((raw-fm (match-string 1 text))
             (body (substring text (match-end 0)))
             (meta nil)
             (cur-list-key nil))
        (dolist (line (split-string raw-fm "\n"))
          (cond
           ((string-match "^[ \t]*-[ \t]+\\(.+\\)$" line)
            (when cur-list-key
              (let ((val (che-skills--strip-quotes (match-string 1 line)))
                    (cell (assq cur-list-key meta)))
                (when cell
                  (setcdr cell (append (cdr cell) (list val)))))))
           ((string-match "^\\([A-Za-z0-9_-]+\\):[ \t]*\\(.*\\)$" line)
            (let* ((k (intern (match-string 1 line)))
                   (v (string-trim (match-string 2 line))))
              (if (string-empty-p v)
                  (progn
                    (setq cur-list-key k)
                    (push (cons k nil) meta))
                (setq cur-list-key nil)
                (push (cons k (che-skills--strip-quotes v)) meta))))))
        (cons (nreverse meta) body))
    (cons nil text)))

(defun che-skills--collect-files (dir)
  "Find SKILL.md files up to 2 levels under DIR."
  (when (and (stringp dir) (file-directory-p dir))
    (let ((out nil))
      (dolist (entry (sort (directory-files dir t "^[^.]") #'string<))
        (cond
         ((and (file-regular-p entry) (string= (file-name-nondirectory entry) "SKILL.md"))
          (push entry out))
         ((file-directory-p entry)
          (let ((sub (expand-file-name "SKILL.md" entry)))
            (when (file-regular-p sub)
              (push sub out))))))
      (nreverse out))))

(defun che-skills-discover (&optional cwd profile extra-dirs root-dir)
  "Discover available skills across profile and project directories.
Returns a list of `che-skill-entry' structs with metadata only."
  (let* ((pdir (che-config-profile-dir (or profile "default") root-dir))
         (proj (when cwd (che-config-find-project-root cwd)))
         (roots (delq nil
                      (append
                       (list (cons 'profile (expand-file-name "skills" pdir))
                             (when proj
                               (cons 'project (expand-file-name ".che/skills" proj)))
                             (when cwd
                               (cons 'workspace (expand-file-name ".che/skills" cwd))))
                       (mapcar (lambda (d) (cons 'extra d)) extra-dirs))))
         (by-name (make-hash-table :test 'equal))
         (result nil))
    (dolist (pair roots)
      (let ((scope (car pair))
            (dir (cdr pair)))
        (dolist (file (che-skills--collect-files dir))
          (let* ((raw (che-host-read-file file 32768))
                 (parsed (che-skills--parse-frontmatter raw))
                 (meta (car parsed))
                 (fallback-name (file-name-nondirectory
                                 (directory-file-name (file-name-directory file))))
                 (name (or (alist-get 'name meta) fallback-name))
                 (desc (or (alist-get 'description meta) ""))
                 (tools (alist-get 'allowed-tools meta))
                 (norm-tools (if (listp tools) tools
                               (when (stringp tools)
                                 (split-string tools "[, ]+" t))))
                 (entry (che-skill-entry-create
                         :name name
                         :description desc
                         :path (file-truename file)
                         :dir (file-name-directory (file-truename file))
                         :metadata (list :scope scope
                                         :allowed-tools norm-tools
                                         :loaded-p nil))))
            (puthash name entry by-name)))))
    (maphash (lambda (_k v) (push v result)) by-name)
    (sort result (lambda (a b)
                   (string< (che-skill-entry-name a)
                            (che-skill-entry-name b))))))

(defun che-skills-format-index (entries)
  "Format ENTRIES into a compact metadata-only index for system prompts."
  (if (null entries)
      ""
    (mapconcat
     (lambda (e)
       (format "- `%s` (%s): %s"
               (che-skill-entry-name e)
               (or (plist-get (che-skill-entry-metadata e) :scope) 'profile)
               (che-skill-entry-description e)))
     entries
     "\n")))

(defun che-skills-load (entries name)
  "Load full SKILL.md content for skill NAME from discovered ENTRIES."
  (when-let* ((entry (cl-find-if (lambda (e) (string= (che-skill-entry-name e) name))
                                 entries)))
    (let* ((raw (che-host-read-file (che-skill-entry-path entry)))
           (parsed (che-skills--parse-frontmatter raw))
           (meta (che-skill-entry-metadata entry)))
      (setf (che-skill-entry-metadata entry) (plist-put (copy-sequence meta) :loaded-p t))
      (list (cons 'name (che-skill-entry-name entry))
            (cons 'description (che-skill-entry-description entry))
            (cons 'path (che-skill-entry-path entry))
            (cons 'allowed-tools (plist-get meta :allowed-tools))
            (cons 'content (string-trim (cdr parsed)))))))

(defun che-skills-register (ctx)
  "Register progressive skill discovery/loader on kernel context CTX."
  (che-kernel-register
   ctx
   (list :name 'skills
         :purpose "Discover workflow metadata and load selected bodies."
         :provides '(skills)
         :requires '()
         :activate
         (lambda (_fiber)
           (list
            (cons 'skills
                  (lambda (op &rest args)
                    (pcase op
                      ('discover (apply #'che-skills-discover args))
                      ('format-index (apply #'che-skills-format-index args))
                      ('load (apply #'che-skills-load args))
                      (_ (error "Unknown skills op: %S" op))))))))))

(provide 'che-skills)
;;; che-skills.el ends here
