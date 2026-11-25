;;; che-kernel.el --- Public Scoped Plugin Microkernel interface -*- lexical-binding: t; -*-

;;; Commentary:
;; Public component boundary interface for `components/kernel'.
;; Exports Context creation/isolation, Port bindings/swap, Fiber registration/
;; deactivation, owned Effects, Event/Signal bus, and declarative Loader.

;;; Code:

(require 'che-kernel-context)
(require 'che-kernel-fiber)
(require 'che-kernel-bus)
(require 'che-kernel-loader)

(defun che-kernel-create-context (&optional name parent)
  "Create a root or child plugin Context."
  (che-kernel-ctx-make name parent))

(defun che-kernel-isolate (parent name)
  "Create a write-isolated child Context under PARENT."
  (che-kernel-ctx-isolate parent name))

(defun che-kernel-register (ctx spec)
  "Register a component Fiber SPEC on CTX."
  (che-kernel-fiber-register ctx spec))

(defun che-kernel-deactivate (fiber &optional dispose-p)
  "Deactivate FIBER (optionally disposing it cleanly)."
  (che-kernel-fiber-deactivate fiber dispose-p))

(defun che-kernel-reconcile (ctx)
  "Reconcile pending Fibers across CTX tree."
  (che-kernel-fiber-reconcile ctx))

(defun che-kernel-effect (fiber label cleanup-fn &optional effect-class)
  "Register an owned cleanup effect on FIBER."
  (che-kernel-fiber-add-effect fiber label cleanup-fn effect-class))

(defun che-kernel-get-binding (ctx port &optional local-only)
  "Return active Port binding for PORT in CTX."
  (che-kernel-ctx-lookup-binding ctx port local-only))

(defun che-kernel-call (ctx port op &rest args)
  "Call OP on PORT resolved in CTX with ARGS."
  (apply #'che-kernel-ctx-call ctx port op args))

(defun che-kernel-swap (ctx port make-new-binding-fn &optional drain-old-fn)
  "Safely swap provider binding for PORT in CTX."
  (che-kernel-ctx-swap ctx port make-new-binding-fn drain-old-fn))

(defun che-kernel-on (ctx event fn &optional priority owner-fiber)
  "Subscribe FN to EVENT/SIGNAL on CTX."
  (che-kernel-bus-on ctx event fn priority owner-fiber))

(defun che-kernel-emit (ctx event &rest args)
  "Emit committed immutable EVENT on CTX."
  (apply #'che-kernel-bus-emit ctx event args))

(defun che-kernel-waterfall (ctx signal payload &optional final-fn)
  "Run middleware waterfall on SIGNAL with PAYLOAD ending at FINAL-FN."
  (che-kernel-bus-waterfall ctx signal payload final-fn))

(defun che-kernel-bail (ctx signal payload)
  "Run SIGNAL handlers stopping at first non-nil result."
  (che-kernel-bus-bail ctx signal payload))

(defun che-kernel-parallel (ctx signal payload)
  "Run all SIGNAL handlers in parallel semantics."
  (che-kernel-bus-parallel ctx signal payload))

(defun che-kernel-load-assembly (ctx entries)
  "Mount ENTRIES onto CTX."
  (che-kernel-loader-mount ctx entries))

(defun che-kernel-dispose-context (ctx)
  "Cleanly dispose CTX tree and all owned effects."
  (che-kernel-loader-dispose ctx))

(defun che-kernel-make-proxy-binding (port provider-id rpc-call-fn &optional owner-fiber healthy-fn)
  "Construct a remote loopback proxy Port binding."
  (che-kernel-loader-make-proxy-binding port provider-id rpc-call-fn owner-fiber healthy-fn))

(provide 'che-kernel)
;;; che-kernel.el ends here
