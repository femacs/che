;;; compile-eliscript-runtime.el --- Build Eliscript + Emacs Lisp dual-host runtime -*- lexical-binding: t -*-
;; Copyright (C) 2026 che contributors
;; License: 1PL (One Public License) - https://license.pub/1pl/

(require 'cl-lib)

(let* ((root (file-name-directory
              (directory-file-name
               (file-name-directory
                (directory-file-name (file-name-directory load-file-name))))))
       (state (make-temp-file "che-eliscript-build-state-" t))
       (load-prefer-newer t))
  (unwind-protect
      (progn
        (dolist (dir '("lisp/core" "lisp/llm" "lisp/tools" "lisp/ui" "lisp/code"
                       "lisp/agent" "lisp/knowledge" "lisp/plugin" "lisp/cli"))
          (add-to-list 'load-path (expand-file-name dir root)))
        ;; Compilation is an isolated batch operation, never the user's runtime.
        ;; Bind owned state locations before dependencies may be loaded.
        (dolist (entry '((che-state-dir . "") (che-session-directory . "sessions/")
                         (che-task-directory . "tasks/")
                         (che-execution-directory . "executions/")
                         (che-tool-forge-directory . "tools/")
                         (che-edit-backup-directory . "backups/")
                         (che-code-intel-index-directory . "index/")
                         (che-timer-directory . "timers/")
                         (che-log-file . "chat.log")))
          (set (car entry) (expand-file-name (cdr entry) state)))
        (require 'che-eliscript)
        (let ((output (che-eliscript-compile-runtime t root)))
          (message "Compiled %d che Eliscript + Emacs Lisp dual-host modules -> %s"
                   (length (che-eliscript-source-files root))
                   (file-relative-name output root))))
    (delete-directory state t)))

;;; compile-eliscript-runtime.el ends here
