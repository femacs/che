;;; che-assembly-daemon.el --- Headless daemon runtime assembly -*- lexical-binding: t; -*-

;;; Commentary:
;; Composes `che-assembly-core', `che-mcp', `che-acp-client', `che-mailbox',
;; and `che-base-daemon'.

;;; Code:

(require 'che-assembly-core)
(require 'che-kernel)
(require 'che-mcp)
(require 'che-acp-client)
(require 'che-mailbox)
(require 'che-base-daemon)

(defun che-assembly-daemon-create (&optional opts)
  "Instantiate headless daemon runtime extending `che-assembly-core-create'."
  (let* ((rt (che-assembly-core-create opts))
         (ctx (plist-get rt :kernel)))
    (che-mcp-register ctx)
    (che-acp-client-register ctx)
    (che-mailbox-register ctx)
    (che-kernel-reconcile ctx)
    (plist-put rt :start-daemon
               (lambda (&optional daemon-opts)
                 (che-base-daemon-start rt daemon-opts)))
    rt))

(provide 'che-assembly-daemon)
;;; che-assembly-daemon.el ends here
