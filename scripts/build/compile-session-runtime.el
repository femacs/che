;;; compile-session-runtime.el --- Build Session bytecode -*- lexical-binding: t -*-
;; Copyright (C) 2026 che contributors
;; License: 1PL (One Public License) - https://license.pub/1pl/

(require 'bytecomp)
(require 'cl-lib)

(let* ((root (file-name-directory
              (directory-file-name
               (file-name-directory
                (directory-file-name (file-name-directory load-file-name))))))
       (modules '("che-session-publication-capture" "che-session-publication-view"
                  "che-session-publication-json" "che-session-publication-check"
                  "che-session-publication-seal" "che-session-delta" "che-session-store" "che-session"
                  "che-session-model-preparation"))
       (stage (make-temp-file "che-session-build-" t))
       (state (make-temp-file "che-session-build-state-" t))
       (load-prefer-newer t)
       sources hashes)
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
        (setq sources (mapcar (lambda (name)
                               (expand-file-name (concat "lisp/core/" name ".el") root))
                             modules))
        (cl-labels ((digest (file)
                      (with-temp-buffer
                        (set-buffer-multibyte nil)
                        (insert-file-contents-literally file)
                        (secure-hash 'sha256 (current-buffer)))))
          (setq hashes (mapcar #'digest sources))
          (let ((byte-compile-dest-file-function
                 (lambda (file)
                   (expand-file-name (concat (file-name-nondirectory file) "c") stage))))
            (dolist (source sources)
              (unless (byte-compile-file source)
                (error "Session runtime compilation failed: %s" source))))
          (unless (equal hashes (mapcar #'digest sources))
            (error "Session source changed during compilation; nothing installed")))
        ;; A failed compilation leaves every previous artifact untouched.
        ;; Install only after the whole group and source stability check pass.
        (dolist (source sources)
          (rename-file (expand-file-name (concat (file-name-nondirectory source) "c") stage)
                       (concat source "c") t))
        (message "Compiled %d Session runtime modules; no runtime was reloaded" (length modules)))
    (delete-directory stage t)
    (delete-directory state t)))

;;; compile-session-runtime.el ends here
