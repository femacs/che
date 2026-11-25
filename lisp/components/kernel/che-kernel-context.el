;;; che-kernel-context.el --- Scoped context, port bindings, and safe swap -*- lexical-binding: t; -*-

;;; Commentary:
;; Manages hierarchical plugin Contexts, `isolate' child scopes, Port Binding
;; lookup (local direct functions or loopback proxy), and atomic online swap.

;;; Code:

(require 'cl-lib)
(require 'subr-x)
(require 'che-host)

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
  disposed-p
  (generation 0))

(defun che-kernel-ctx-make (&optional name parent)
  "Create a Context named NAME with optional PARENT context."
  (let ((ctx (che-kernel-context-create-record
              :id (che-host-uuid "ctx")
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
  (let ((cur ctx)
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

(defun che-kernel-ctx-swap (ctx port make-new-binding-fn drain-old-fn)
  "Atomically replace PORT in CTX, preserving old binding on failure."
  (let* ((old (gethash port (che-kernel-context-bindings ctx)))
         (next-gen (if old (1+ (che-port-binding-generation old)) 1))
         (new-binding nil))
    (condition-case err
        (progn
          (setq new-binding (funcall make-new-binding-fn next-gen))
          (unless (che-port-binding-p new-binding)
            (error "Swap prepare did not return a che-port-binding for %S" port))
          (setf (che-port-binding-generation new-binding) next-gen)
          (puthash port new-binding (che-kernel-context-bindings ctx))
          (setf (che-kernel-context-generation ctx)
                (1+ (che-kernel-context-generation ctx)))
          (when (and old drain-old-fn)
            (funcall drain-old-fn old))
          (list :ok t :generation next-gen :binding new-binding))
      (error
       ;; Preserve old binding untouched if prepare failed
       (when old
         (puthash port old (che-kernel-context-bindings ctx)))
       (list :ok nil :error (error-message-string err) :kept-old (and old t))))))

(defun che-kernel-ctx-call (ctx port op &rest args)
  "Invoke OP on PORT resolved in CTX with ARGS (transparent direct vs proxy)."
  (let ((binding (che-kernel-ctx-lookup-binding ctx port)))
    (unless binding
      (error "Port unavailable: %S (context: %S)"
             port (che-kernel-context-name ctx)))
    (apply (che-port-binding-dispatch-fn binding) op args)))

(provide 'che-kernel-context)
;;; che-kernel-context.el ends here
