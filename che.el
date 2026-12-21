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
                   "components/skills" "components/context" "components/tools"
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

(provide 'che)
;;; che.el ends here
