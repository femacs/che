;;; che-self-model-registry.el --- Component self-description, 8-dim assessment & DTO filtering -*- lexical-binding: t; -*-

;;; Commentary:
;; Aggregates component-owned ModuleDescriptors directly from live Fibers in a
;; Context (never maintaining a second static truth table). Computes 8-dimension
;; CapabilityAssessments and constructs bounded, secret-free inspection views.

;;; Code:

(require 'cl-lib)
(require 'subr-x)
(require 'che-host)
(require 'che-types)
(require 'che-kernel)

(cl-defstruct (che-module-descriptor (:constructor che-module-descriptor-create))
  component-id
  purpose
  provides
  requires
  optional
  config-schema
  actions
  effect-classes
  (disclosure 'internal))

(cl-defstruct (che-module-observation (:constructor che-module-observation-create))
  component-id
  instance-id
  lifecycle
  healthy        ; t | nil | 'unknown
  observed-at-ms
  freshness      ; 'live | 'cached | 'stale | 'unknown
  effect-count
  cleanup-state
  error
  reasons)

(cl-defstruct (che-capability-assessment (:constructor che-capability-assessment-create))
  target
  declared-p
  implemented-p
  bound-p
  healthy        ; t | nil | 'unknown
  authorized-p   ; t | nil | 'unknown
  enabled-p
  confirmation   ; 'none | 'ask | 'deny
  freshness
  transport      ; 'direct | 'loopback-rpc | 'none
  reasons)

(cl-defstruct (che-action-descriptor (:constructor che-action-descriptor-create))
  name
  component-id
  description
  input-schema
  policy-scope
  (effect-class 'reversible)
  manual-cli
  available-fn
  execute-fn)

(cl-defstruct (che-self-registry (:constructor che-self-registry-create))
  (descriptors (make-hash-table :test 'eq))  ; component-id -> che-module-descriptor
  (actions (make-hash-table :test 'equal))   ; action-name -> che-action-descriptor
  (traces nil)                               ; newest-first bounded ring (max 200)
  (reflect-candidates nil))

(defun che-self-secret-key-p (key schema)
  "Return non-nil when KEY is sensitive according to SCHEMA or naming."
  (let* ((kname (downcase (if (symbolp key) (symbol-name key) (format "%s" key))))
         (clean (string-remove-prefix ":" kname))
         (spec (and schema (or (assq (if (symbolp key) key (intern clean)) schema)
                               (assoc clean schema)))))
    (or (and (consp spec) (plist-get (cdr spec) :secret))
        (string-match-p "key\\|token\\|secret\\|password\\|passwd\\|credential\\|auth" clean))))

(defun che-self-sanitize-config (cfg &optional schema)
  "Return safe projection of CFG omitting secret keys at build time."
  (cond
   ((null cfg) nil)
   ((and (listp cfg) (keywordp (car cfg)))
    (let ((out nil)
          (rest cfg))
      (while rest
        (let ((k (car rest))
              (v (cadr rest)))
          (unless (che-self-secret-key-p k schema)
            (setq out (append out (list k (if (listp v) (che-self-sanitize-config v nil) v)))))
          (setq rest (cddr rest))))
      out))
   ((and (listp cfg) (consp (car cfg)))
    (delq nil
          (mapcar (lambda (pair)
                    (when (consp pair)
                      (unless (che-self-secret-key-p (car pair) schema)
                        (cons (car pair) (che-self-sanitize-config (cdr pair) nil)))))
                  cfg)))
   (t cfg)))

(defun che-self-register-descriptor (registry descriptor)
  "Register component-owned DESCRIPTOR and its declared actions in REGISTRY."
  (let ((cid (che-module-descriptor-component-id descriptor)))
    (puthash cid descriptor (che-self-registry-descriptors registry))
    (dolist (act (che-module-descriptor-actions descriptor))
      (puthash (che-action-descriptor-name act) act (che-self-registry-actions registry))))
  descriptor)

(defun che-self-observe-fiber (fiber)
  "Collect live observation for FIBER without side effects or probes."
  (let* ((state (che-fiber-state fiber))
         (bindings (che-fiber-bound-ports fiber))
         (now (che-host-now-ms))
         (healthy t)
         (freshness 'live)
         (reasons nil))
    (cond
     ((memq state '(declared pending))
      (setq healthy nil)
      (push (format "lifecycle=%s (dependencies unresolved or unstarted)" state) reasons))
     ((eq state 'failed)
      (setq healthy nil)
      (push (or (che-fiber-error fiber) "fiber failed") reasons))
     ((memq state '(deactivating disposed))
      (setq healthy nil)
      (push (format "lifecycle=%s" state) reasons))
     ((eq state 'active)
      (dolist (b bindings)
        (when-let* ((hfn (che-port-binding-healthy-fn b)))
          (condition-case err
              (let ((res (funcall hfn)))
                (cond
                 ((eq (plist-get res :healthy) 'unknown)
                  (when (eq healthy t) (setq healthy 'unknown))
                  (setq freshness (or (plist-get res :freshness) 'unknown))
                  (when-let* ((r (plist-get res :reason))) (push r reasons)))
                 ((not (plist-get res :healthy))
                  (setq healthy nil)
                  (when-let* ((r (plist-get res :reason))) (push r reasons)))))
            (error
             (setq healthy 'unknown freshness 'unknown)
             (push (error-message-string err) reasons)))))))
    (che-module-observation-create
     :component-id (che-fiber-name fiber)
     :instance-id (che-fiber-uid fiber)
     :lifecycle state
     :healthy healthy
     :observed-at-ms now
     :freshness freshness
     :effect-count (length (che-fiber-effects fiber))
     :cleanup-state (che-fiber-cleanup-state fiber)
     :error (che-fiber-error fiber)
     :reasons (nreverse reasons))))

(defun che-self-collect-fibers (ctx)
  "Collect all Fibers across CTX and its isolated children."
  (let ((out nil))
    (maphash (lambda (_k f) (push f out)) (che-kernel-context-fibers ctx))
    (dolist (c (che-kernel-context-children ctx))
      (setq out (append out (che-self-collect-fibers c))))
    (sort out (lambda (a b) (string< (symbol-name (che-fiber-name a))
                                     (symbol-name (che-fiber-name b)))))))

(defun che-self-explain-capability (ctx registry target &optional policy-eval-fn session)
  "Produce 8-dimension `che-capability-assessment' for action or tool TARGET."
  (let* ((act (gethash target (che-self-registry-actions registry)))
         (tools-b (che-kernel-get-binding ctx 'tools))
         (tool-obj (when tools-b
                     (ignore-errors (che-kernel-call ctx 'tools 'get target))))
         (declared-p (or (and act t) (and tool-obj t)))
         (implemented-p (or (and act (functionp (che-action-descriptor-execute-fn act)))
                            (and tool-obj (functionp (che-tool-fn tool-obj)))))
         (bound-p nil)
         (healthy 'unknown)
         (transport 'none)
         (reasons nil))
    (cond
     (act
      (let* ((cid (che-action-descriptor-component-id act))
             (fib (seq-find (lambda (f) (eq (che-fiber-name f) cid))
                            (che-self-collect-fibers ctx))))
        (if (null fib)
            (progn (setq healthy nil) (push "component fiber not registered" reasons))
          (let ((obs (che-self-observe-fiber fib)))
            (setq bound-p (eq (che-fiber-state fib) 'active)
                  healthy (che-module-observation-healthy obs)
                  transport 'direct)
            (setq reasons (append reasons (che-module-observation-reasons obs)))
            (when (and bound-p (che-action-descriptor-available-fn act))
              (condition-case err
                  (let ((avail (funcall (che-action-descriptor-available-fn act) ctx nil)))
                    (unless (eq avail t)
                      (push (if (stringp avail) avail "action preconditions not met") reasons)
                      (setq healthy nil)))
                (error (setq healthy 'unknown) (push (error-message-string err) reasons))))))))
     (tool-obj
      (let* ((comp-fib (seq-find
                        (lambda (f)
                          (let ((nm (symbol-name (che-fiber-name f))))
                            (or (string= target nm)
                                (string-prefix-p (concat nm "_") target)
                                (string-prefix-p (concat nm ".") target))))
                        (che-self-collect-fibers ctx)))
             (obs (and comp-fib (che-self-observe-fiber comp-fib))))
        (if obs
            (setq bound-p (eq (che-module-observation-lifecycle obs) 'active)
                  healthy (che-module-observation-healthy obs)
                  transport (if bound-p (che-port-binding-transport tools-b) 'none)
                  reasons (append reasons (che-module-observation-reasons obs)))
          (setq bound-p t healthy t transport (che-port-binding-transport tools-b)))))
     (t
      (setq healthy nil)
      (push "capability not declared" reasons)))
    (let* ((pol (if policy-eval-fn
                    (funcall policy-eval-fn
                             (list :kind (if act 'action 'tool)
                                   :name target
                                   :scope (and act (che-action-descriptor-policy-scope act))
                                   :tool tool-obj)
                             session)
                  (list :decision 'allow :reason nil)))
           (dec (plist-get pol :decision))
           (auth-p (cond ((eq dec 'deny) nil)
                         ((memq dec '(allow ask)) t)
                         (t 'unknown)))
           (conf (if (eq dec 'ask) 'ask (if (eq dec 'deny) 'deny 'none))))
      (when (plist-get pol :reason)
        (push (plist-get pol :reason) reasons))
      (che-capability-assessment-create
       :target target
       :declared-p declared-p
       :implemented-p implemented-p
       :bound-p bound-p
       :healthy healthy
       :authorized-p auth-p
       :enabled-p (and declared-p implemented-p bound-p (eq healthy t) (eq auth-p t))
       :confirmation conf
       :freshness (list :observed-at (che-host-now-ms) :consistency 'live)
       :transport transport
       :reasons (nreverse reasons)))))

(provide 'che-self-model-registry)
;;; che-self-model-registry.el ends here
