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

(defun che-tools-plan-exit (call-id args ctx-plist done-fn)
  "Exit plan mode back to target or pre-plan execution mode."
  (let* ((session (plist-get ctx-plist :session))
         (req-mode (che-types-alist-get args 'mode))
         (prev (and session (plist-get (che-session-runtime-meta session) :pre-plan-mode)))
         (next-mode (cond
                     ((and (stringp req-mode) (not (string-empty-p req-mode))) (intern req-mode))
                     ((and req-mode (symbolp req-mode)) req-mode)
                     (prev prev)
                     (t 'default))))
    (when session
      (setf (che-session-approve-mode session) next-mode)
      (che-session-append session 'mode_change
                          (list (cons 'mode (symbol-name next-mode))
                                (cons 'reason "Exited plan mode"))))
    (funcall done-fn
             (che-tool-result-create
              :call-id call-id :name "plan_exit" :ok t
              :content (format "Exited plan mode; active mode is `%s'." next-mode)))))

(provide 'che-tools-todo)
;;; che-tools-todo.el ends here
