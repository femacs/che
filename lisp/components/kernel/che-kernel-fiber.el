;;; che-kernel-fiber.el --- Fiber lifecycle, dependency graph, and Effect cleanup -*- lexical-binding: t; -*-

;;; Commentary:
;; Implements declarative plugin activation (`declared -> pending -> activating ->
;; active -> deactivating -> disposed | failed'), cycle detection, cascading
;; consumer deactivation, provider restoration reactivation, and LIFO Effects.

;;; Code:

(require 'cl-lib)
(require 'subr-x)
(require 'seq)
(require 'che-host)
(require 'che-kernel-context)

(cl-defstruct (che-effect (:constructor che-effect-create))
  id
  owner-uid
  label
  (effect-class 'reversible) ; 'reversible | 'restorable | 'compensatable | 'irreversible
  cleanup-fn
  (cleaned-p nil)
  error)

(cl-defstruct (che-fiber (:constructor che-fiber-create))
  uid
  name        ; component symbol
  ctx         ; che-kernel-context
  raw-config
  effective-config
  descriptor
  purpose     ; public component intent, no configuration values
  provides    ; list of port symbols
  requires    ; list of required port symbols
  optional    ; list of optional port symbols
  activate-fn ; (lambda (fiber) -> alist of (port . binding-or-dispatch-fn))
  (state 'declared) ; 'declared | 'pending | 'activating | 'active | 'deactivating | 'disposed | 'failed
  bound-ports ; list of che-port-binding provided by this fiber
  effects     ; LIFO list of che-effect
  (generation 0)
  (cleanup-state 'none) ; 'none | 'clean | 'incomplete
  error)

(defun che-kernel-fiber--check-cycles (ctx new-name provides requires)
  "Signal if registering NEW-NAME with PROVIDES/REQUIRES adds a cycle."
  (when (cl-intersection provides requires)
    (error "Component %S cannot both provide and require the same port" new-name))
  (let ((provider-of (make-hash-table :test 'eq))
        (reqs-of (make-hash-table :test 'eq)))
    (maphash (lambda (cname f)
               (puthash cname (che-fiber-requires f) reqs-of)
               (dolist (p (che-fiber-provides f))
                 (puthash p cname provider-of)))
             (che-kernel-context-fibers ctx))
    (puthash new-name requires reqs-of)
    (dolist (p provides)
      (when-let* ((other (gethash p provider-of)))
        (unless (eq other new-name)
          (error "Duplicate provider for port %S: %S and %S" p other new-name)))
      (puthash p new-name provider-of))
    (let ((visited (make-hash-table :test 'eq)))
      (cl-labels ((dfs (comp stack)
                    (let ((mark (gethash comp visited)))
                      (cond
                       ((eq mark 'visiting)
                        (error "Dependency cycle detected: %S" (reverse (cons comp stack))))
                       ((null mark)
                        (puthash comp 'visiting visited)
                        (dolist (r (gethash comp reqs-of))
                          (when-let* ((prov (gethash r provider-of)))
                            (dfs prov (cons comp stack))))
                        (puthash comp 'done visited))))))
        (dfs new-name nil)))))

(defun che-kernel-fiber-register (ctx spec)
  "Register component SPEC on CTX as a Fiber and reconcile dependencies."
  (let* ((name (plist-get spec :name))
         (provides (plist-get spec :provides))
         (requires (plist-get spec :requires))
         (optional (plist-get spec :optional))
         (fibers (che-kernel-context-fibers ctx)))
    (unless name (error "Plugin fiber requires :name"))
    (che-kernel-fiber--check-cycles ctx name provides requires)
    (when-let* ((old (gethash name fibers)))
      (che-kernel-fiber-deactivate old t))
    (let ((fiber (che-fiber-create
                  :uid (che-host-uuid (format "fib-%s" name))
                  :name name
                  :ctx ctx
                  :raw-config (plist-get spec :config)
                  :effective-config (plist-get spec :config)
                  :descriptor (plist-get spec :descriptor)
                  :purpose (plist-get spec :purpose)
                  :provides provides
                  :requires requires
                  :optional optional
                  :activate-fn (plist-get spec :activate)
                  :state 'pending)))
      (puthash name fiber fibers)
      (che-kernel-fiber-reconcile ctx)
      fiber)))

(defun che-kernel-fiber-add-effect (fiber label cleanup-fn &optional effect-class)
  "Attach an owned resource cleanup CLEANUP-FN onto FIBER (LIFO order)."
  (when (memq (che-fiber-state fiber) '(deactivating disposed))
    (error "Cannot register effect %S on %S fiber %S"
           label (che-fiber-state fiber) (che-fiber-name fiber)))
  (let ((eff (che-effect-create
              :id (che-host-uuid "eff")
              :owner-uid (che-fiber-uid fiber)
              :label label
              :effect-class (or effect-class 'reversible)
              :cleanup-fn cleanup-fn)))
    (push eff (che-fiber-effects fiber))
    eff))

(defun che-kernel-fiber--release-effects (fiber)
  "Run all FIBER effects in strict LIFO order. Return non-nil if ALL succeeded."
  (let ((all-ok t))
    (dolist (eff (che-fiber-effects fiber))
      (unless (che-effect-cleaned-p eff)
        (condition-case err
            (let ((res (funcall (che-effect-cleanup-fn eff))))
              (if (eq res :incomplete)
                  (progn
                    (setq all-ok nil)
                    (setf (che-effect-error eff) "cleanup returned :incomplete"))
                (setf (che-effect-cleaned-p eff) t)))
          (error
           (setq all-ok nil)
           (setf (che-effect-error eff) (error-message-string err))))))
    (setf (che-fiber-cleanup-state fiber) (if all-ok 'clean 'incomplete))
    all-ok))

(defun che-kernel-fiber--deps-ready-p (fiber)
  "Return non-nil when every required Port of FIBER has an active binding."
  (let ((ctx (che-fiber-ctx fiber)))
    (cl-every
     (lambda (port)
       (when-let* ((b (che-kernel-ctx-lookup-binding ctx port))
                   (owner (che-port-binding-owner-fiber b)))
         (eq (che-fiber-state owner) 'active)))
     (che-fiber-requires fiber))))

(defun che-kernel-fiber--consumers-of (ctx owner)
  "Return consumers actually bound to OWNER, respecting child overrides."
  (let ((out nil))
    (maphash (lambda (_k f)
               (when (and (memq (che-fiber-state f) '(activating active))
                          (cl-some
                           (lambda (port)
                             (when-let* ((b (che-kernel-ctx-lookup-binding ctx port)))
                               (eq owner (che-port-binding-owner-fiber b))))
                           (che-fiber-requires f)))
                 (push f out)))
             (che-kernel-context-fibers ctx))
    (dolist (child (che-kernel-context-children ctx))
      (setq out (append out (che-kernel-fiber--consumers-of child owner))))
    out))

(defun che-kernel-fiber-deactivate (fiber &optional dispose-p)
  "Deactivate FIBER safely (consumers first) and free owned effects."
  (let ((ctx (che-fiber-ctx fiber)))
    (when (memq (che-fiber-state fiber) '(activating active deactivating))
      (setf (che-fiber-state fiber) 'deactivating)
      ;; 1. Cascade stop consumers first
      (dolist (consumer (che-kernel-fiber--consumers-of ctx fiber))
        (unless (eq consumer fiber)
          (che-kernel-fiber-deactivate consumer nil)))
      ;; 2. Unpublish provided bindings immediately so no new calls arrive
      (dolist (b (che-fiber-bound-ports fiber))
        (che-kernel-ctx-remove-binding ctx (che-port-binding-port b) fiber))
      (setf (che-fiber-bound-ports fiber) nil)
      ;; 3. Run LIFO cleanup effects
      (let ((clean-ok (che-kernel-fiber--release-effects fiber)))
        (if (not clean-ok)
            (progn
              (setf (che-fiber-state fiber) 'failed)
              (setf (che-fiber-error fiber) "Incomplete effect cleanup"))
          (setf (che-fiber-effects fiber) nil)
          (setf (che-fiber-state fiber) (if dispose-p 'disposed 'pending)))))
    (when (and dispose-p (eq (che-fiber-state fiber) 'pending))
      (setf (che-fiber-state fiber) 'disposed))
    (when dispose-p
      (remhash (che-fiber-name fiber) (che-kernel-context-fibers ctx)))
    (che-fiber-state fiber)))

(defun che-kernel-fiber--activate (fiber)
  "Activate pending FIBER; roll back effects if activation fails."
  (let ((ctx (che-fiber-ctx fiber)))
    (setf (che-fiber-state fiber) 'activating
          (che-fiber-error fiber) nil
          (che-fiber-generation fiber) (1+ (che-fiber-generation fiber)))
    (condition-case err
        (let* ((provided (when (che-fiber-activate-fn fiber)
                           (funcall (che-fiber-activate-fn fiber) fiber)))
               (ports (mapcar #'car provided)))
          (unless (and (= (length ports) (length (delete-dups (copy-sequence ports))))
                       (not (cl-set-difference (che-fiber-provides fiber) ports))
                       (not (cl-set-difference ports (che-fiber-provides fiber))))
            (error "Published ports do not match declaration for %s" (che-fiber-name fiber)))
          (dolist (entry provided)
            (let* ((port (car entry))
                   (val (cdr entry))
                   (binding (if (che-port-binding-p val)
                                val
                              (che-port-binding-create
                               :port port
                               :provider-id (che-fiber-name fiber)
                               :transport 'direct
                               :generation (che-fiber-generation fiber)
                               :dispatch-fn (if (plistp val) (plist-get val :dispatch) val)
                               :healthy-fn (and (plistp val) (plist-get val :healthy-fn))
                               :owner-fiber fiber))))
              (unless (and (eq port (che-port-binding-port binding))
                           (functionp (che-port-binding-dispatch-fn binding)))
                (error "Invalid binding for %s" port))
              (setf (che-port-binding-owner-fiber binding) fiber)
              (che-kernel-ctx-provide-binding ctx port binding)
              ;; Record each successful publication before the next can fail.
              (push binding (che-fiber-bound-ports fiber))))
          (setf (che-fiber-bound-ports fiber) (nreverse (che-fiber-bound-ports fiber)))
          (setf (che-fiber-state fiber) 'active)
          t)
      (error
       (dolist (b (che-fiber-bound-ports fiber))
         (che-kernel-ctx-remove-binding ctx (che-port-binding-port b) fiber))
       (setf (che-fiber-bound-ports fiber) nil)
       (che-kernel-fiber--release-effects fiber)
       (setf (che-fiber-state fiber) 'failed)
       (setf (che-fiber-error fiber) (error-message-string err))
       nil))))

(defun che-kernel-fiber-reconcile (ctx)
  "Activate all ready pending fibers in CTX and child contexts until fixed point."
  (let ((progress t))
    (while progress
      (setq progress nil)
      (maphash (lambda (_k fiber)
                 (when (and (eq (che-fiber-state fiber) 'pending)
                            (che-kernel-fiber--deps-ready-p fiber))
                   (when (che-kernel-fiber--activate fiber)
                     (setq progress t))))
               (che-kernel-context-fibers ctx)))
    (dolist (child (che-kernel-context-children ctx))
      (che-kernel-fiber-reconcile child))))

(provide 'che-kernel-fiber)
;;; che-kernel-fiber.el ends here
