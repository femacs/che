;;; che-assembly-acp-stdio.el --- Bidirectional ACP server runtime assembly -*- lexical-binding: t; -*-

;;; Commentary:
;; Wires `che-assembly-core', `che-acp-client', `che-mailbox', and
;; `che-base-acp-server' for stdio/TCP ACP hosting.

;;; Code:

(require 'che-assembly-core)
(require 'che-kernel)
(require 'che-acp-client)
(require 'che-mailbox)
(require 'che-base-acp-server)

(defun che-assembly-acp-stdio-create (&optional opts)
  "Create ACP server runtime over `che-assembly-core-create' with OPTS."
  (let* ((rt (che-assembly-core-create opts))
         (ctx (plist-get rt :kernel)))
    (che-acp-client-register ctx)
    (che-mailbox-register ctx)
    (che-kernel-reconcile ctx)
    (plist-put rt :serve-tcp
               (lambda (&optional host port)
                 (che-base-acp-serve-tcp rt host port)))
    rt))

(provide 'che-assembly-acp-stdio)
;;; che-assembly-acp-stdio.el ends here
