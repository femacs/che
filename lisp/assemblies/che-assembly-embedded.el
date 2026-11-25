;;; che-assembly-embedded.el --- Standalone CLI & TUI runtime assembly -*- lexical-binding: t; -*-

;;; Commentary:
;; Whips up the embedded CLI and double-buffered TUI over `che-assembly-core'.

;;; Code:

(require 'che-assembly-core)
(require 'che-base-cli)
(require 'che-base-tui)

(defun che-assembly-embedded-create (&optional opts)
  "Create embedded runtime plist extending `che-assembly-core-create' with OPTS."
  (let ((rt (che-assembly-core-create opts)))
    (plist-put rt :start-tui
               (lambda (&optional tui-opts)
                 (che-base-tui-start (append tui-opts rt))))
    (plist-put rt :run-cli
               (lambda (args)
                 (che-base-cli-main args rt)))
    rt))

(defun che-assembly-embedded-main (&optional args)
  "Main standalone CLI/TUI entrypoint accepting command-line ARGS."
  (che-base-cli-main args))

(provide 'che-assembly-embedded)
;;; che-assembly-embedded.el ends here
