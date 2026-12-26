;;; che-kernel-bus.el --- Immutable Events & Signal dispatch bus -*- lexical-binding: t; -*-

;;; Commentary:
;; Separates committed immutable Events (`emit') from transient coordination
;; Signals (`parallel', `serial', `bail', `waterfall') with snapshot isolation
;; and listener ownership disposers.

;;; Code:

(require 'cl-lib)
(require 'che-kernel-context)
(require 'che-kernel-fiber)

(defun che-kernel-bus-on (ctx event fn &optional priority owner-fiber)
  "Subscribe FN to EVENT on CTX with numeric PRIORITY. Return disposer fn.
If OWNER-FIBER is supplied, automatically attach disposal as an Effect."
  (che-kernel-ctx-open ctx)
  (let* ((table (che-kernel-context-listeners ctx))
         (entry (list :id (che-kernel-ctx-id "lst")
                      :priority (or priority 50)
                      :fn fn
                      :active t))
         (cur (gethash event table))
         (next (sort (cons entry (copy-sequence cur))
                     (lambda (a b) (< (plist-get a :priority) (plist-get b :priority)))))
         (disposer (lambda ()
                     (plist-put entry :active nil)
                     (puthash event
                              (cl-remove-if (lambda (x) (eq x entry))
                                            (gethash event table))
                              table)
                     t)))
    (when owner-fiber
      (che-kernel-fiber-add-effect owner-fiber (format "listener:%s" event) disposer 'reversible))
    (puthash event next table)
    disposer))

(defun che-kernel-bus--snapshot (ctx event)
  "Collect listener entries along CTX ancestor chain in priority order."
  (let ((all nil)
        (cur ctx))
    (while cur
      (dolist (e (gethash event (che-kernel-context-listeners cur)))
        (when (plist-get e :active)
          (push e all)))
      (setq cur (che-kernel-context-parent cur)))
    (sort all (lambda (a b) (< (plist-get a :priority) (plist-get b :priority))))))

(defun che-kernel-bus-emit (ctx event &rest args)
  "Synchronously notify all EVENT listeners with ARGS (snapshot isolated).
Listener failures are captured per-listener without crashing sibling listeners."
  (let ((snap (che-kernel-bus--snapshot ctx event))
        (errors nil))
    (dolist (entry snap)
      (when (plist-get entry :active)
        (condition-case err
            (apply (plist-get entry :fn) args)
          (error (push (error-message-string err) errors)))))
    (list :notified (length snap) :errors (nreverse errors))))

(defun che-kernel-bus-bail (ctx signal payload)
  "Invoke SIGNAL listeners in priority order; stop at first non-nil result."
  (let ((snap (che-kernel-bus--snapshot ctx signal))
        (result nil))
    (while (and snap (null result))
      (let ((entry (pop snap)))
        (when (plist-get entry :active)
          (setq result (funcall (plist-get entry :fn) payload)))))
    result))

(defun che-kernel-bus-serial (ctx signal payload)
  "Run SIGNAL listeners sequentially until a non-nil result arrives."
  (che-kernel-bus-bail ctx signal payload))

(defun che-kernel-bus-waterfall (ctx signal payload &optional final-fn)
  "Compose SIGNAL listeners as middleware around FINAL-FN over PAYLOAD."
  (let* ((snap (che-kernel-bus--snapshot ctx signal))
         (chain (or final-fn (lambda (p) p))))
    (dolist (entry (reverse snap))
      (let ((listener (plist-get entry :fn))
            (next chain))
        (setq chain (lambda (p) (funcall listener p next)))))
    (funcall chain payload)))

(defun che-kernel-bus-parallel (ctx signal payload)
  "Run all SIGNAL listeners with PAYLOAD, collecting results and errors."
  (let ((snap (che-kernel-bus--snapshot ctx signal))
        (results nil)
        (errors nil))
    (dolist (entry snap)
      (when (plist-get entry :active)
        (condition-case err
            (push (funcall (plist-get entry :fn) payload) results)
          (error (push (error-message-string err) errors)))))
    (list :results (nreverse results) :errors (nreverse errors))))

(provide 'che-kernel-bus)
;;; che-kernel-bus.el ends here
