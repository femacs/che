;;; che-kernel-context.el --- Scoped context, port bindings, and safe swap -*- lexical-binding: t; -*-

;;; Commentary:
;; Manages hierarchical plugin Contexts, `isolate' child scopes, Port Binding
;; lookup (local direct functions or loopback proxy), and atomic online swap.

;;; Code:

(require 'cl-lib)
(require 'subr-x)

(defvar che-kernel--serial 0)

(defun che-kernel-ctx-id (prefix)
  "Return a process-local identity with PREFIX, independent of the host."
  (format "%s-%x-%x" prefix (emacs-pid) (cl-incf che-kernel--serial)))

(cl-defstruct (che-port-binding (:constructor che-port-binding-create))
  port
  provider-id
  (transport 'direct) ; 'direct | 'loopback-rpc
  (generation 1)
  dispatch-fn
  healthy-fn
  owner-fiber)

(cl-defstruct (che-kernel-context (:constructor che-kernel-context-create-record))
  id
  name
  parent
  children
  bindings      ; hash-table: port-sym -> che-port-binding
  fibers        ; hash-table: component-sym -> che-fiber
  listeners     ; hash-table: event-sym -> list of listener plists
  pending-swaps ; cancellation functions for preparations owned by this scope
  closing-p
  disposed-p
  (generation 0))

(defun che-kernel-ctx-open (ctx)
  "Reject mutation of a closed CTX."
  (when (or (che-kernel-context-disposed-p ctx) (che-kernel-context-closing-p ctx))
    (error "Context is closed")))

(defun che-kernel-ctx-make (&optional name parent)
  "Create a Context named NAME with optional PARENT context."
  (when parent (che-kernel-ctx-open parent))
  (let ((ctx (che-kernel-context-create-record
              :id (che-kernel-ctx-id "ctx")
              :name (or name 'root)
              :parent parent
              :bindings (make-hash-table :test 'eq)
              :fibers (make-hash-table :test 'eq)
              :listeners (make-hash-table :test 'eq)
              :disposed-p nil)))
    (when parent
      (push ctx (che-kernel-context-children parent)))
    ctx))

(defun che-kernel-ctx-isolate (parent name)
  "Create a write-isolated child Context under PARENT."
  (che-kernel-ctx-make name parent))

(defun che-kernel-ctx-lookup-binding (ctx port &optional local-only)
  "Resolve binding for PORT starting in CTX (ancestors unless LOCAL-ONLY)."
  (let ((cur (unless (che-kernel-context-disposed-p ctx) ctx))
        (found nil))
    (while (and cur (null found))
      (setq found (gethash port (che-kernel-context-bindings cur)))
      (setq cur (if local-only nil (che-kernel-context-parent cur))))
    found))

(defun che-kernel-ctx-provide-binding (ctx port binding)
  "Register BINDING for PORT in CTX. Signals if duplicate active provider exists."
  (when (che-kernel-context-disposed-p ctx)
    (error "Cannot provide port %S on disposed context" port))
  (let ((existing (gethash port (che-kernel-context-bindings ctx))))
    (when existing
      (error "Duplicate provider for port %S in context %S"
             port (che-kernel-context-name ctx)))
    (puthash port binding (che-kernel-context-bindings ctx))
    binding))

(defun che-kernel-ctx-remove-binding (ctx port &optional owner-fiber)
  "Unpublish PORT in CTX if owned by OWNER-FIBER (or unconditionally when nil)."
  (let ((existing (gethash port (che-kernel-context-bindings ctx))))
    (when (and existing
               (or (null owner-fiber)
                   (eq (che-port-binding-owner-fiber existing) owner-fiber)))
      (remhash port (che-kernel-context-bindings ctx))
      t)))

(defun che-kernel-ctx-call (ctx port op &rest args)
  "Invoke OP on PORT resolved in CTX with ARGS (transparent direct vs proxy)."
  (let ((binding (che-kernel-ctx-lookup-binding ctx port)))
    (unless binding
      (error "Port unavailable: %S (context: %S)"
             port (che-kernel-context-name ctx)))
    (apply (che-port-binding-dispatch-fn binding) op args)))

(provide 'che-kernel-context)
;;; che-kernel-context.el ends here
