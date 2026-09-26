;;; che-runtime-hook.el --- Runtime hook declarations -*- lexical-binding: t -*-

;; Copyright (C) 2026 che contributors
;; License: 1PL (One Public License) - https://license.pub/1pl/

;;; Commentary:

;; Runtime hooks are named declarations over `che-event'.  A declaration
;; says which lifecycle events it observes or blocks, who owns it and where it
;; belongs in the deterministic order.  It does not create another hook bus.

;;; Code:

(require 'cl-lib)
(require 'seq)
(require 'che-event)
(require 'che-extension-trust)

(cl-defstruct
    (che-runtime-hook
     (:constructor che-runtime-hook-create
                   (&key
                    id phase events handler (priority 0) owner description
                    source project-root timeout wrapper)))
  "One named declaration backed by the lifecycle event bus."
  id phase events handler priority owner description source
  project-root timeout wrapper)

(defvar che-runtime-hook--registry (make-hash-table :test 'eq)
  "Runtime hook declarations keyed by id.")

(defvar che-runtime-hook--blocker-wrappers nil
  "Generated blocker symbols currently installed on `che-event'.")

(defvar che-runtime-hook--observer-wrappers nil
  "Generated observer symbols currently installed on `che-event'.")

(defun che-runtime-hook--wrapper-symbol (id)
  "Return the stable wrapper symbol for hook ID."
  (intern (format "che-runtime-hook/%s" id)))

(defun che-runtime-hook--normalize (declaration)
  "Validate and return runtime hook DECLARATION."
  (unless (che-runtime-hook-p declaration)
    (error "Not a runtime hook declaration: %S" declaration))
  (let ((id (che-runtime-hook-id declaration))
        (phase (che-runtime-hook-phase declaration))
        (events (che-runtime-hook-events declaration))
        (handler (che-runtime-hook-handler declaration))
        (priority (che-runtime-hook-priority declaration))
        (source (che-runtime-hook-source declaration))
        (project-root (che-runtime-hook-project-root declaration))
        (timeout (che-runtime-hook-timeout declaration)))
    (unless (symbolp id)
      (error "Runtime hook id must be a symbol: %S" id))
    (unless (memq phase '(blocker observer))
      (error "Runtime hook phase must be blocker or observer: %S" phase))
    (unless (and (listp events) events (seq-every-p #'symbolp events))
      (error "Runtime hook events must be a non-empty symbol list"))
    (when (and (eq phase 'blocker)
               (seq-some (lambda (event)
                           (not (memq event che-event-blocking-types)))
                         events))
      (error "Blocker hook %s names a non-blocking lifecycle event" id))
    (unless (functionp handler)
      (error "Runtime hook handler must be callable: %S" handler))
    (unless (numberp priority)
      (error "Runtime hook priority must be numeric: %S" priority))
    (unless (or (null timeout) (and (numberp timeout) (> timeout 0)))
      (error "Runtime hook timeout must be a positive number or nil"))
    (when (and (eq source 'project)
               (not (che-extension-project-trusted-p project-root)))
      (error "Project runtime hook %s is outside the trusted roots" id)))
  declaration)

(defun che-runtime-hook--invoke (declaration event)
  "Invoke DECLARATION for EVENT with its optional timeout."
  (let ((timeout (che-runtime-hook-timeout declaration))
        (handler (che-runtime-hook-handler declaration)))
    (if timeout
        (with-timeout
            (timeout
             (list :failure 'timeout
                   :reason (format "runtime hook %s timed out after %.3fs"
                                   (che-runtime-hook-id declaration)
                                   timeout)))
          (funcall handler event))
      (funcall handler event))))

(defun che-runtime-hook--less-p (left right)
  "Return non-nil when LEFT runs before RIGHT."
  (let ((lp (che-runtime-hook-priority left))
        (rp (che-runtime-hook-priority right)))
    (if (= lp rp)
        (string< (symbol-name (che-runtime-hook-id left))
                 (symbol-name (che-runtime-hook-id right)))
      (< lp rp))))

(defun che-runtime-hook--declarations (phase)
  "Return registered declarations for PHASE in execution order."
  (let (items)
    (maphash
     (lambda (_id declaration)
       (when (eq phase (che-runtime-hook-phase declaration))
         (push declaration items)))
     che-runtime-hook--registry)
    (sort items #'che-runtime-hook--less-p)))

(defun che-runtime-hook--remove-installed (phase)
  "Remove generated wrappers installed for PHASE."
  (let ((wrappers (if (eq phase 'blocker)
                      che-runtime-hook--blocker-wrappers
                    che-runtime-hook--observer-wrappers)))
    (dolist (wrapper wrappers)
      (if (eq phase 'blocker)
          (che-event-remove-blocker wrapper)
        (che-event-remove-observer wrapper)))
    (if (eq phase 'blocker)
        (setq che-runtime-hook--blocker-wrappers nil)
      (setq che-runtime-hook--observer-wrappers nil))))

(defun che-runtime-hook--install-wrapper (declaration)
  "Install the generated event wrapper for DECLARATION."
  (let* ((id (che-runtime-hook-id declaration))
         (phase (che-runtime-hook-phase declaration))
         (wrapper (che-runtime-hook--wrapper-symbol id)))
    (fset wrapper
          (lambda (event)
            (let ((current (gethash id che-runtime-hook--registry)))
              (when (and current
                         (memq (che-event-type event)
                               (che-runtime-hook-events current)))
                (che-runtime-hook--invoke current event)))))
    (setf (che-runtime-hook-wrapper declaration) wrapper)
    (if (eq phase 'blocker)
        (progn
          (che-event-add-blocker wrapper)
          (setq che-runtime-hook--blocker-wrappers
                (append che-runtime-hook--blocker-wrappers (list wrapper))))
      (che-event-add-observer wrapper)
      (setq che-runtime-hook--observer-wrappers
            (append che-runtime-hook--observer-wrappers (list wrapper))))))

(defun che-runtime-hook--rebuild (phase)
  "Rebuild generated wrappers for PHASE in declaration order."
  (che-runtime-hook--remove-installed phase)
  (dolist (declaration (che-runtime-hook--declarations phase))
    (che-runtime-hook--install-wrapper declaration)))

(defun che-runtime-hook-register (declaration)
  "Register runtime hook DECLARATION."
  (che-runtime-hook--normalize declaration)
  (let* ((id (che-runtime-hook-id declaration))
         (old (gethash id che-runtime-hook--registry))
         (old-phase (and old (che-runtime-hook-phase old))))
    (puthash id declaration che-runtime-hook--registry)
    (when old-phase
      (che-runtime-hook--rebuild old-phase))
    (unless (eq old-phase (che-runtime-hook-phase declaration))
      (che-runtime-hook--rebuild (che-runtime-hook-phase declaration)))
    declaration))

(defun che-runtime-hook-unregister (id)
  "Unregister runtime hook ID and return non-nil when it existed."
  (when-let* ((declaration (gethash id che-runtime-hook--registry)))
    (let ((phase (che-runtime-hook-phase declaration))
          (wrapper (che-runtime-hook-wrapper declaration)))
      (remhash id che-runtime-hook--registry)
      (che-runtime-hook--rebuild phase)
      (when (and wrapper (fboundp wrapper))
        (fmakunbound wrapper))
      t)))

(defun che-runtime-hook-unregister-owner (owner)
  "Unregister every runtime hook owned by OWNER and return their ids."
  (let (ids)
    (maphash
     (lambda (id declaration)
       (when (equal owner (che-runtime-hook-owner declaration))
         (push id ids)))
     che-runtime-hook--registry)
    (dolist (id ids)
      (che-runtime-hook-unregister id))
    (sort ids (lambda (left right)
                (string< (symbol-name left) (symbol-name right))))))

(defun che-runtime-hook-get (id)
  "Return the runtime hook declaration named ID."
  (gethash id che-runtime-hook--registry))

(defun che-runtime-hook-list ()
  "Return all runtime hook declarations in deterministic order."
  (append (che-runtime-hook--declarations 'blocker)
          (che-runtime-hook--declarations 'observer)))

(provide 'che-runtime-hook)
;;; che-runtime-hook.el ends here
