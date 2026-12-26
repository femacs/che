;;; che-kernel-loader.el --- Declarative assembly loader & proxy bindings -*- lexical-binding: t; -*-

;;; Commentary:
;; Mounts ordered component entries into a Context, applies config patches,
;; reconciles dependencies, and creates transparent proxy bindings for remote Ports.

;;; Code:

(require 'cl-lib)
(require 'che-kernel-context)
(require 'che-kernel-fiber)

(defun che-kernel-loader--index (entries)
  "Validate ENTRIES, including disabled entries, and index their positions."
  (let ((index (make-hash-table :test 'eq)) (pos 0))
    (dolist (entry entries)
      (let ((name (plist-get entry :name)))
        (unless (and (plistp entry) name (symbolp name)
                     (not (keywordp name)) (not (gethash name index)))
          (error "Invalid or duplicate plugin name: %S" name))
        (puthash name pos index)
        (cl-incf pos)))
    index))

(defun che-kernel-loader-patch (entries patches)
  "Apply ordered insert, remove, and update PATCHES to copies of ENTRIES."
  (let* ((index (che-kernel-loader--index entries))
         (result (mapcar #'copy-sequence entries)))
    (dolist (patch patches)
      (unless (plistp patch) (error "Invalid plugin patch"))
      (let* ((insert (plist-member patch :insert))
             (before (plist-member patch :before))
             (after (plist-member patch :after))
             (key (if insert (cadr (or before after)) (plist-get patch :name)))
             (pos (gethash key index)))
        (when (or (and before after) (and (or before after) (not insert))
                  (and insert (or (plist-member patch :name) (plist-member patch :remove))))
          (error "Ambiguous plugin patch"))
        (when (and (or (not insert) before after) (null pos))
          (error "Unknown plugin entry: %S" key))
        (cond
         (insert
          (let* ((value (cadr insert))
                 (items (if (keywordp (car-safe value)) (list value) value))
                 (at (if pos (+ pos (if after 1 0)) (length result))))
            (unless (and items (proper-list-p items)) (error "Empty or invalid insertion"))
            (setq result (append (seq-take result at) (mapcar #'copy-sequence items)
                                 (nthcdr at result)))))
         ((plist-get patch :remove)
          (setq result (delq (nth pos result) result)))
         (t
          (let ((tail patch) (entry (nth pos result)))
            (while tail
              (let ((prop (pop tail)) (value (pop tail)))
                (unless (eq prop :remove) (setq entry (plist-put entry prop value)))))
            (setf (nth pos result) entry))))
        (setq index (che-kernel-loader--index result))))
    result))

(defun che-kernel-loader-mount (ctx entries)
  "Declare all enabled ENTRIES before any activation on CTX.
A declaration error rolls back the entire batch.  Activation failures
remain inspectable as failed fibers."
  (che-kernel-ctx-open ctx)
  (let ((mounted nil) (ready nil))
    (unwind-protect
        (progn
          (dolist (spec entries)
            (unless (plist-get spec :disabled)
              (push (che-kernel-fiber-register ctx spec t) mounted)))
          (setq ready t))
      (unless ready
        (dolist (fiber mounted)
          (remhash (che-fiber-name fiber) (che-kernel-context-fibers ctx)))))
    (che-kernel-fiber-reconcile ctx)
    (nreverse mounted)))

(defun che-kernel-loader-dispose (ctx)
  "Close CTX and its children, detach the subtree and release listeners."
  (unless (or (che-kernel-context-disposed-p ctx) (che-kernel-context-closing-p ctx))
    (setf (che-kernel-context-closing-p ctx) t)
    (dolist (cancel (che-kernel-context-pending-swaps ctx))
      (funcall cancel))
    (dolist (child (copy-sequence (che-kernel-context-children ctx)))
      (che-kernel-loader-dispose child))
    (let ((fibers nil))
      (maphash (lambda (_k f) (push f fibers)) (che-kernel-context-fibers ctx))
      (dolist (f fibers)
        (che-kernel-fiber-deactivate f t)))
    (setf (che-kernel-context-disposed-p ctx) t (che-kernel-context-closing-p ctx) nil)
    (clrhash (che-kernel-context-listeners ctx))
    (clrhash (che-kernel-context-bindings ctx))
    (when-let* ((parent (che-kernel-context-parent ctx)))
      (setf (che-kernel-context-children parent)
            (delq ctx (che-kernel-context-children parent))
            (che-kernel-context-parent ctx) nil)))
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
