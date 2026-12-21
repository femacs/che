;;; che-config.el --- Profile isolation, layered config, and credential lookup -*- lexical-binding: t; -*-

;;; Commentary:
;; Manages physically isolated profile directories (`~/.che/profiles/<p>/'),
;; layered configuration evaluation, and credential resolution (`config` ->
;; `auth-source` / `~/.authinfo` -> environment variables) without hardcoding keys.

;;; Code:

(require 'cl-lib)
(require 'subr-x)
(require 'che-host)
(require 'che-types)
(require 'auth-source nil t)

(defvar che-config-root-directory
  (expand-file-name "~/.che")
  "Root directory for che state and profiles.")

(defun che-config-validate-profile (profile)
  "Validate and normalize PROFILE name, rejecting path-traversal segments."
  (let ((p (if (and (stringp profile) (not (string-empty-p (string-trim profile))))
               (string-trim profile)
             "default")))
    (when (or (string-search ".." p)
              (string-search "/" p)
              (string-search "\\" p))
      (error "Invalid profile name: %s" p))
    p))

(defun che-config-profile-kind (profile)
  "Classify validated PROFILE into `personal', `work', `team', or `default'."
  (let ((p (che-config-validate-profile profile)))
    (cond
     ((string= p "personal") 'personal)
     ((string= p "work") 'work)
     ((string-prefix-p "team-" p) 'team)
     (t 'default))))

(defun che-config-profile-dir (profile &optional root)
  "Return physical directory for PROFILE under ROOT."
  (let* ((p (che-config-validate-profile profile))
         (base (expand-file-name (or root che-config-root-directory))))
    (expand-file-name (concat "profiles/" p "/") base)))

(defun che-config-profile-subdir (profile sub &optional root)
  "Return subdirectory SUB inside PROFILE directory."
  (expand-file-name (file-name-as-directory sub)
                    (che-config-profile-dir profile root)))

(defun che-config-ensure-profile (profile &optional root)
  "Ensure physical directories for PROFILE exist and return profile dir."
  (let ((p (che-config-validate-profile profile))
        (pdir (che-config-profile-dir profile root)))
    (dolist (sub '("sessions" "skills" "logs" "memory" "memory/notes" "knowledge" "calendars" "bot"))
      (let ((d (expand-file-name sub pdir)))
        (unless (file-directory-p d)
          (make-directory d t))))
    (let ((meta-path (expand-file-name "profile.json" pdir)))
      (unless (file-regular-p meta-path)
        (che-host-write-file
         meta-path
         (che-host-json-encode
          `((profile . ,p)
            (kind . ,(symbol-name (che-config-profile-kind p)))
            (created_at . ,(che-host-iso8601)))))))
    pdir))

(defun che-config-find-project-root (&optional cwd)
  "Locate nearest enclosing `.git' or `.che' root from CWD, or nil."
  (let ((dir (expand-file-name (or cwd default-directory)))
        (found nil))
    (while (and dir (not found))
      (if (or (file-exists-p (expand-file-name ".git" dir))
              (file-directory-p (expand-file-name ".che" dir)))
          (setq found (directory-file-name dir))
        (let ((parent (file-name-directory (directory-file-name dir))))
          (if (or (null parent) (string= parent dir))
              (setq dir nil)
            (setq dir parent)))))
    found))

(defun che-config-load (profile &optional cwd root)
  "Load layered configuration files (global -> profile -> project local)."
  (let* ((base (expand-file-name (or root che-config-root-directory)))
         (pdir (che-config-profile-dir profile base))
         (candidates
          (delq nil
                (list (expand-file-name "config.el" base)
                      (expand-file-name "config.el" pdir)
                      (when (and cwd (file-directory-p cwd))
                        (expand-file-name ".che/config.local.el" cwd))))))
    (dolist (f candidates)
      (when (file-regular-p f)
        (load f nil t)))
    (list (cons 'profile profile)
          (cons 'profile_dir pdir)
          (cons 'default_provider (let ((p (if (boundp 'che-default-provider)
                                               che-default-provider
                                             "openai")))
                                    (if (symbolp p) (symbol-name p) p)))
          (cons 'default_model (or (when (boundp 'che-default-model) che-default-model) :null))
          (cons 'default_base_url (when (boundp 'che-default-base-url) che-default-base-url))
          (cons 'default_api_key (when (boundp 'che-default-api-key) che-default-api-key))
          (cons 'mcp_servers (when (boundp 'che-mcp-servers) che-mcp-servers))
          (cons 'approve_mode (let ((m (if (boundp 'che-default-approve-mode)
                                           che-default-approve-mode
                                         'auto-workspace)))
                                (if (symbolp m) (symbol-name m) m))))))

(defun che-config--parse-authinfo (host-candidates)
  "Pure-Elisp fallback parser for `~/.authinfo' matching HOST-CANDIDATES."
  (let ((file (expand-file-name "~/.authinfo"))
        (found nil))
    (when (file-regular-p file)
      (dolist (line (split-string (che-host-read-file file) "\n" t))
        (let ((trimmed (string-trim line)))
          (when (and (not (string-empty-p trimmed))
                     (not (string-prefix-p "#" trimmed))
                     (not found))
            (let ((tokens (split-string trimmed "[ \t]+" t))
                  (machine nil)
                  (password nil))
              (while tokens
                (let ((k (pop tokens))
                      (v (pop tokens)))
                  (cond ((string= k "machine") (setq machine v))
                        ((string= k "password") (setq password v)))))
              (when (and machine password
                         (cl-some (lambda (h) (string= (downcase machine) (downcase h)))
                                  host-candidates))
                (setq found password)))))))
    found))

(defun che-config-resolve-api-key (provider &optional explicit env-vars hosts)
  "Resolve API key for PROVIDER via EXPLICIT fn/string, `auth-source', or ENV-VARS.
Never throws when optional auth backends are absent."
  (or (cond ((stringp explicit) (unless (string-empty-p explicit) explicit))
            ((functionp explicit) (funcall explicit))
            (t nil))
      (let ((env-hit nil))
        (dolist (ev env-vars)
          (unless env-hit
            (let ((val (getenv ev)))
              (when (and (stringp val) (not (string-empty-p val)))
                (setq env-hit val)))))
        env-hit)
      (when (fboundp 'auth-source-search)
        (let ((cands (or hosts (list (symbol-name provider)))))
          (cl-loop for h in cands
                   for hit = (car (ignore-errors
                                    (auth-source-search :host h :max 1 :require '(:secret))))
                   for sec = (and hit (plist-get hit :secret))
                   for val = (if (functionp sec) (funcall sec) sec)
                   when (and (stringp val) (not (string-empty-p val)))
                   return val)))
      (che-config--parse-authinfo (or hosts (list (symbol-name provider))))))

(provide 'che-config)
;;; che-config.el ends here
