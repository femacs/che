;;; che-tools-todo.el --- Session task list and plan mode tools -*- lexical-binding: t; -*-

;;; Commentary:
;; Implements `todo', `plan_enter', and `plan_exit' tools over session state.

;;; Code:

(require 'cl-lib)
(require 'che-types)
(require 'che-session)

(defun che-tools-todo--format (items)
  "Format todo ITEMS vector/list into readable markdown checklist."
  (if (or (null items) (zerop (length items)))
      "No active todos."
    (mapconcat
     (lambda (it)
       (if (listp it)
           (let ((st (or (che-types-alist-get it 'status) "pending"))
                 (txt (or (che-types-alist-get it 'content)
                          (che-types-alist-get it 'title)
                          "")))
             (format "- [%s] %s"
                     (pcase st
                       ("completed" "x")
                       ("in_progress" "~")
                       (_ " "))
                     txt))
         (format "- [ ] %s" it)))
     (if (vectorp items) (append items nil) items)
     "\n")))

(defun che-tools-todo-run (call-id args ctx-plist done-fn)
  "Execute `todo' tool for CALL-ID with ARGS and CTX-PLIST."
  (let* ((session (plist-get ctx-plist :session))
         (op (or (che-types-alist-get args 'action) "list"))
         (items (che-types-alist-get args 'items))
         (cur (and session (che-session-todos session))))
    (cond
     ((and (member op '("set" "write")) (or (listp items) (vectorp items)))
      (let ((norm (if (vectorp items) (append items nil) items)))
        (when session
          (setf (che-session-todos session) norm)
          (che-session-append session 'todos (list (cons 'items (vconcat norm)))))
        (funcall done-fn
                 (che-tool-result-create
                  :call-id call-id :name "todo" :ok t
                  :content (che-tools-todo--format norm)))))
     (t
      (funcall done-fn
               (che-tool-result-create
                :call-id call-id :name "todo" :ok t
                :content (che-tools-todo--format cur)))))))

(defun che-tools-plan-enter (call-id args ctx-plist done-fn)
  "Enter read-only plan mode on the current session."
  (let ((session (plist-get ctx-plist :session))
        (reason (or (che-types-alist-get args 'reason) "Entering plan mode")))
    (when session
      (unless (eq (che-session-approve-mode session) 'readonly)
        (setf (che-session-runtime-meta session)
              (plist-put (che-session-runtime-meta session)
                         :pre-plan-mode (che-session-approve-mode session))))
      (setf (che-session-approve-mode session) 'readonly)
      (che-session-append session 'mode_change
                          (list (cons 'mode "readonly") (cons 'reason reason))))
    (funcall done-fn
             (che-tool-result-create
              :call-id call-id :name "plan_enter" :ok t
              :content (format "Entered readonly plan mode (%s)." reason)))))

(defun che-tools-plan-exit (call-id _args ctx-plist done-fn)
  "Restore only the permission mode saved by plan entry for CALL-ID."
  (let* ((session (plist-get ctx-plist :session))
         (prev (and session (eq (che-session-approve-mode session) 'readonly)
                    (plist-get (che-session-runtime-meta session) :pre-plan-mode))))
    (when prev
      (che-session-append session 'mode_change
                          (list (cons 'mode (symbol-name prev))
                                (cons 'reason "Exited plan mode")))
      (setf (che-session-approve-mode session) prev
            (che-session-runtime-meta session)
            (plist-put (che-session-runtime-meta session) :pre-plan-mode nil)))
    (funcall done-fn
             (che-tool-result-create
              :call-id call-id :name "plan_exit" :ok (and prev t)
              :content (if prev (format "Exited plan mode; restored %s." prev)
                         "No previous execution mode to restore.")))))

(provide 'che-tools-todo)
;;; che-tools-todo.el ends here
