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
(require 'che-bot)
(require 'che-base-webhook)
(require 'che-base-daemon)

(defun che-assembly-daemon-create (&optional opts)
  "Instantiate headless daemon runtime extending `che-assembly-core-create'."
  (let* ((rt (che-assembly-core-create opts))
         (ctx (plist-get rt :kernel))
         (self-reg (plist-get rt :self-registry))
         (prof (plist-get rt :profile))
         (root (plist-get rt :root-dir)))
    (che-mcp-register ctx)
    (che-acp-client-register ctx)
    (che-mailbox-register ctx)
    (che-bot-register ctx self-reg prof root)
    (che-kernel-reconcile ctx)
    (plist-put rt :start-daemon
               (lambda (&optional daemon-opts)
                 (let* ((hooks (or (plist-get daemon-opts :hooks)
                                   (plist-get opts :hooks)))
                        (eh (or (plist-get daemon-opts :extra-http-handler)
                                (when hooks
                                  (lambda (conn m p h b)
                                    (che-base-webhook-handle-http
                                     (list :profile prof :root-dir root :hooks hooks)
                                     conn m p h b)))))
                        (merged (if eh
                                    (append daemon-opts (list :extra-http-handler eh))
                                  daemon-opts)))
                   (che-base-daemon-start rt merged))))
    rt))

(provide 'che-assembly-daemon)
;;; che-assembly-daemon.el ends here
