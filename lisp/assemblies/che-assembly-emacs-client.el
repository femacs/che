;;; che-assembly-emacs-client.el --- Emacs rich client assembly -*- lexical-binding: t; -*-

;;; Commentary:
;; Composes `che-assembly-core', optional MCP client, reverse Emacs editor
;; tools, and the `che-base-emacs' workbench.

;;; Code:

(require 'che-assembly-core)
(require 'che-kernel)
(require 'che-mcp)
(require 'che-base-emacs-tools)
(require 'che-base-emacs)

(defun che-assembly-emacs-client-create (&optional opts)
  "Instantiate the Emacs workbench runtime over `che-assembly-core-create'."
  (let* ((rt (che-assembly-core-create opts))
         (ctx (plist-get rt :kernel))
         (tool-reg (che-kernel-call ctx 'tools 'registry)))
    (che-mcp-register ctx)
    (che-kernel-reconcile ctx)
    (che-base-emacs-register-tools tool-reg)
    (when-let* ((mcp-list (che-types-alist-get (plist-get rt :config) 'mcp_servers)))
      (when (listp mcp-list)
        (dolist (entry mcp-list)
          (when (and (consp entry) (stringp (car entry)) (listp (cdr entry)))
            (ignore-errors
              (che-kernel-call
               ctx 'mcp 'connect (car entry) (cdr entry)
               (lambda (srv)
                 (when (eq (che-mcp-server-status srv) 'ready)
                   (ignore-errors (che-kernel-call ctx 'mcp 'sync tool-reg))))))))))
    (plist-put rt :open-workbench
               (lambda (&optional buf-name)
                 (che-emacs-open rt buf-name)))
    rt))

(provide 'che-assembly-emacs-client)
;;; che-assembly-emacs-client.el ends here
