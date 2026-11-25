;;; che-kernel-loader.el --- Declarative assembly loader & proxy bindings -*- lexical-binding: t; -*-

;;; Commentary:
;; Mounts ordered component entries into a Context, applies config patches,
;; reconciles dependencies, and creates transparent proxy bindings for remote Ports.

;;; Code:

(require 'cl-lib)
(require 'che-kernel-context)
(require 'che-kernel-fiber)

(defun che-kernel-loader-mount (ctx entries)
  "Mount ordered component ENTRIES onto CTX and reconcile activations.
Each entry is a plist matching `che-kernel-fiber-register'."
  (let ((mounted nil))
    (dolist (spec entries)
      (unless (plist-get spec :disabled)
        (push (che-kernel-fiber-register ctx spec) mounted)))
    (che-kernel-fiber-reconcile ctx)
    (nreverse mounted)))

(defun che-kernel-loader-dispose (ctx)
  "Deactivate and dispose all fibers in CTX tree (children first)."
  (dolist (child (copy-sequence (che-kernel-context-children ctx)))
    (che-kernel-loader-dispose child))
  (let ((fibers nil))
    (maphash (lambda (_k f) (push f fibers)) (che-kernel-context-fibers ctx))
    (dolist (f fibers)
      (che-kernel-fiber-deactivate f t)))
  (setf (che-kernel-context-disposed-p ctx) t)
  t)

(defun che-kernel-loader-make-proxy-binding (port provider-id rpc-call-fn &optional owner-fiber healthy-fn)
  "Create remote `'loopback-rpc' binding keeping failure/unknown states."
  (che-port-binding-create
   :port port
   :provider-id provider-id
   :transport 'loopback-rpc
   :dispatch-fn rpc-call-fn
   :healthy-fn healthy-fn
   :owner-fiber owner-fiber))

(provide 'che-kernel-loader)
;;; che-kernel-loader.el ends here
