;;; che-host.el --- Public Host Adapter Port for che -*- lexical-binding: t; -*-

;;; Commentary:
;; Public boundary interface for L0 host operations. All higher components,
;; bases, and assemblies depend exclusively on `che-host'.

;;; Code:

(require 'che-host-common)

(when (eq (che-host-kind) 'emacs)
  (require 'che-host-emacs nil t))

(provide 'che-host)
;;; che-host.el ends here
