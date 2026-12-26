;;; che.el --- Root bootstrap and load-path initializer for che -*- lexical-binding: t; -*-

;; URL: https://github.com/femacs/che
;; Keywords: tools ai agent convenience
;; Package-Requires: ((emacs "31.1"))

;;; Commentary:
;; Initializes relative `load-path' entries for components, bases, and
;; assemblies without embedding host-specific paths.

;;; Code:

(defconst che-root-dir
  (file-name-directory (or load-file-name buffer-file-name default-directory))
  "Root directory of the che checkout.")

(defun che-init-load-path (&optional root)
  "Register all che Lisp subdirectories onto `load-path' relative to ROOT."
  (let* ((base (expand-file-name "lisp" (or root che-root-dir)))
         (groups '("assemblies"
                   "bases/cli" "bases/tui" "bases/emacs"
                   "bases/daemon" "bases/acp-server" "bases/webhook"
                   "components/host" "components/kernel" "components/self-model"
                   "components/types" "components/config" "components/session"
                   "components/telemetry" "components/markdown" "components/llm"
                   "components/policy" "components/spill" "components/rules"
                   "components/skills" "components/context" "components/tools" "components/patch"
                   "components/loop" "components/mcp" "components/mailbox"
                   "components/acp-client" "components/memory"
                   "components/scheduler" "components/bot")))
    (add-to-list 'load-path (or root che-root-dir))
    (dolist (g groups)
      (let ((dir (expand-file-name g base)))
        (when (file-directory-p dir)
          (add-to-list 'load-path dir)))))
  load-path)

(che-init-load-path che-root-dir)

(declare-function che-assembly-emacs-client-create "che-assembly-emacs-client")
(declare-function che-emacs-open "che-base-emacs")
(declare-function che-config-find-project-root "che-config")
(declare-function che-config-profile-subdir "che-config")
(declare-function che-session-list "che-session")

;;;###autoload
(defun che (&optional dir profile)
  "Open the interactive CH.E Emacs workbench buffer.
With optional DIR and PROFILE, connects to that workspace and isolated profile."
  (interactive)
  (require 'che-assembly-emacs-client)
  (require 'che-base-emacs)
  (let* ((cwd (or dir default-directory))
         (prof (or profile "default"))
         (rt (che-assembly-emacs-client-create (list :profile prof :cwd cwd))))
    (che-emacs-open rt "*che*")))

;;;###autoload
(defun che-new-session (&optional dir profile)
  "Start a fresh CH.E session in a new workbench buffer."
  (interactive)
  (require 'che-assembly-emacs-client)
  (require 'che-base-emacs)
  (let* ((cwd (or dir default-directory))
         (prof (or profile "default"))
         (rt (che-assembly-emacs-client-create (list :profile prof :cwd cwd))))
    (che-emacs-open rt (generate-new-buffer-name "*che*"))))

;;;###autoload
(defun che-list-sessions (&optional profile)
  "Display saved CH.E sessions for PROFILE."
  (interactive)
  (require 'che-config)
  (require 'che-session)
  (let* ((prof (or profile "default"))
         (items (che-session-list prof))
         (buf (get-buffer-create "*che-sessions*")))
    (with-current-buffer buf
      (let ((inhibit-read-only t))
        (erase-buffer)
        (insert (format "CH.E Sessions (profile: %s)\n\n" prof))
        (if (null items)
            (insert "(no saved sessions)\n")
          (dolist (it items)
            (insert (format "- %s  %s  [%s]  %s\n"
                            (or (cdr (assq 'session_id it)) "?")
                            (or (cdr (assq 'title it)) "untitled")
                            (or (cdr (assq 'model it)) "")
                            (or (cdr (assq 'cwd it)) ""))))))
      (goto-char (point-min)))
    (unless noninteractive (pop-to-buffer buf))
    buf))

;;;###autoload
(defun che-code-start (&optional dir profile)
  "Open CH.E workbench rooted at the enclosing project for DIR."
  (interactive)
  (require 'che-config)
  (let ((root (or dir (che-config-find-project-root default-directory) default-directory)))
    (che root profile)))

;;;###autoload
(defun che-edit-memory (&optional profile)
  "Open the long-term memory file for PROFILE."
  (interactive)
  (require 'che-config)
  (let* ((prof (or profile "default"))
         (dir (che-config-profile-subdir prof "memory"))
         (file (expand-file-name "memory.md" dir)))
    (unless (file-directory-p dir)
      (make-directory dir t))
    (find-file file)))

(provide 'che)
;;; che.el ends here
