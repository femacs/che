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
  "Commit an in-memory swap of PORT in CTX.  Callbacks must never wait.
For asynchronous preparation use `che-kernel-swap-async'."
  (che-kernel-fiber-swap ctx port make-new-binding-fn drain-old-fn))

(defun che-kernel-swap-async (ctx port prepare done &optional drain timeout)
  "Asynchronously replace PORT in CTX and return a :cancel handle.
PREPARE receives the next generation and a callback (BINDING &optional
ERROR).  It starts nonblocking work and may return a :cancel handle.
DONE receives a swap result once.  DRAIN starts release of the prior
binding after commit.  TIMEOUT is in seconds and defaults to 30."
  (che-kernel-ctx-open ctx)
  (unless (and (functionp prepare) (functionp done)
               (or (null drain) (functionp drain))
               (or (null timeout) (and (numberp timeout) (> timeout 0))))
    (error "Invalid async swap callbacks or timeout"))
  (let* ((old (che-kernel-get-binding ctx port t))
         (next (if old (1+ (che-port-binding-generation old)) 1))
         (pending t) timer start handle cancel failed)
    (cl-labels
        ((stop ()
           (when-let* ((abort (and (listp handle) (plist-get handle :cancel))))
             (setq handle nil)
             (ignore-errors (funcall abort))))
         (finish (binding reason)
           (when pending
             (setq pending nil)
             (when timer (cancel-timer timer))
             (when start (cancel-timer start))
             (setf (che-kernel-context-pending-swaps ctx)
                   (delq cancel (che-kernel-context-pending-swaps ctx)))
             (let* ((same (eq old (che-kernel-get-binding ctx port t)))
                    (result
                     (if (and same (not reason))
                         (che-kernel-swap ctx port (lambda (_generation) binding))
                       (list :ok nil :error (or reason 'stale) :kept-old (and same old t)))))
               (setq failed (not (plist-get result :ok)))
               (when failed (stop))
               (run-at-time 0 nil done result)
               (when (and (not failed) old drain)
                 (run-at-time 0 nil drain old))))))
      (setq cancel (lambda () (finish nil 'cancelled))
            timer (run-at-time (or timeout 30) nil #'finish nil 'timeout)
            start (run-at-time
                   0 nil
                   (lambda ()
                     (when pending
                       (condition-case err
                           (progn
                             (setq handle (funcall prepare next
                                                   (lambda (value &optional error)
                                                     (finish value error))))
                             (when failed (stop)))
                         (error (finish nil (error-message-string err))))))))
      (push cancel (che-kernel-context-pending-swaps ctx))
      (list :cancel cancel))))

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

(defun che-kernel-patch-entries (entries patches)
  "Return ENTRIES with ordered PATCHES applied without mutating the inputs."
  (che-kernel-loader-patch entries patches))

(defun che-kernel-load-assembly (ctx entries &optional patches)
  "Apply PATCHES to ENTRIES and mount the validated plan onto CTX."
  (che-kernel-loader-mount ctx (che-kernel-patch-entries entries patches)))

(defun che-kernel-dispose-context (ctx)
  "Cleanly dispose CTX tree and all owned effects."
  (che-kernel-loader-dispose ctx))

(defun che-kernel-make-proxy-binding (port provider-id rpc-call-fn &optional owner-fiber healthy-fn)
  "Construct a remote loopback proxy Port binding."
  (che-kernel-loader-make-proxy-binding port provider-id rpc-call-fn owner-fiber healthy-fn))

(provide 'che-kernel)
;;; che-kernel.el ends here
