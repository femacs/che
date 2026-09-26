;;; che-task-view.el --- Native task tree and details -*- lexical-binding: t -*-

;; Copyright (C) 2026 che contributors
;; License: 1PL (One Public License) - https://license.pub/1pl/

;;; Commentary:

;; A compact Emacs-native projection of durable runtime tasks.  The list is
;; intentionally bounded; payloads, checkpoints, and outcomes live in a
;; separate read-only detail buffer.

;;; Code:

(require 'cl-lib)
(require 'pp)
(require 'subr-x)
(require 'tabulated-list)
(require 'che-session)
(require 'che-task)
(require 'che-work)

(defvar-local che-task-view-session-id nil
  "Optional session id filter for the current task list.")

(defvar-local che-task-view-detail-task-id nil
  "Task shown in the current detail buffer.")

(defun che-task-view--status-face (status)
  "Return an existing face suitable for STATUS."
  (pcase status
    ('running 'success)
    ((or 'waiting-approval 'needs-attention) 'warning)
    ((or 'failed 'blocked) 'error)
    ('partial 'warning)
    ((or 'cancelled 'queued) 'shadow)
    (_ 'default)))

(defun che-task-view--tree-items (&optional session-id)
  "Return (TASK . DEPTH) items, optionally filtered by SESSION-ID."
  (let* ((tasks (che-task-list session-id))
         (known (make-hash-table :test 'equal))
         (children (make-hash-table :test 'equal))
         (visited (make-hash-table :test 'equal))
         roots
         items)
    (dolist (task tasks)
      (puthash (che-task-id task) task known))
    (dolist (task tasks)
      (let ((parent-id (che-task-parent-id task)))
        (if (and parent-id (gethash parent-id known))
            (puthash parent-id
                     (append (gethash parent-id children) (list task))
                     children)
          (setq roots (append roots (list task))))))
    (cl-labels
        ((walk (task depth)
           (unless (gethash (che-task-id task) visited)
             (puthash (che-task-id task) t visited)
             (setq items (append items (list (cons task depth))))
             (dolist (child (gethash (che-task-id task) children))
               (walk child (1+ depth))))))
      (dolist (root roots)
        (walk root 0))
      ;; Corrupt or cyclic parent links must remain inspectable.
      (dolist (task tasks)
        (walk task 0)))
    items))

(defun che-task-view--row (item)
  "Return a tabulated row for task tree ITEM."
  (let* ((task (car item))
         (depth (cdr item))
         (status (che-task-status task))
         (title (or (che-task-title task) (che-task-id task))))
    (list
     (che-task-id task)
     (vector
      (concat (make-string (* 2 depth) ?\s) title)
      (propertize (symbol-name status)
                  'face (che-task-view--status-face status))
      (symbol-name (che-task-kind task))
      (number-to-string (length (che-task-child-ids task)))
      (or (che-task-updated-at task) "")))))

(defun che-task-view-refresh ()
  "Refresh the current task tree."
  (interactive)
  (setq tabulated-list-entries
        (mapcar #'che-task-view--row
                (che-task-view--tree-items che-task-view-session-id)))
  (tabulated-list-print t))

(defun che-task-view-task-at-point ()
  "Return the durable task represented by the current row."
  (when-let* ((id (tabulated-list-get-id)))
    (che-task-get id)))

(defun che-task-view--insert-value (label value)
  "Insert detail LABEL and VALUE."
  (insert (propertize (concat label "\n") 'face 'bold))
  (insert (if (stringp value) value (pp-to-string value)))
  (unless (bolp) (insert "\n"))
  (insert "\n"))

(define-derived-mode che-task-view-detail-mode special-mode "Chat Task"
  "Major mode for one durable task record.")

(defun che-task-view-detail-refresh ()
  "Refresh the current task detail buffer."
  (interactive)
  (let ((task (che-task-get che-task-view-detail-task-id))
        (inhibit-read-only t))
    (unless task
      (user-error "Task no longer exists"))
    (erase-buffer)
    (insert (propertize (or (che-task-title task) (che-task-id task))
                        'face '(:height 1.25 :weight bold))
            "\n\n")
    (che-task-view--insert-value "Identity" (che-task-summary task))
    (che-task-view--insert-value "Resources" (che-task-resources task))
    (che-task-view--insert-value "Checkpoint" (che-task-checkpoint task))
    (che-task-view--insert-value "Result" (che-task-result task))
    (che-task-view--insert-value "Error" (che-task-error task))
    (che-task-view--insert-value "Payload" (che-task-payload task))
    (che-task-view--insert-value "Metadata" (che-task-metadata task))
    (goto-char (point-min))))

(defun che-task-view-show-detail ()
  "Open the task at point in a read-only detail buffer."
  (interactive)
  (let ((task (che-task-view-task-at-point)))
    (unless task
      (user-error "No task at point"))
    (let ((buffer (get-buffer-create
                   (format "*chat task %s*" (che-task-id task)))))
      (with-current-buffer buffer
        (che-task-view-detail-mode)
        (setq che-task-view-detail-task-id (che-task-id task))
        (che-task-view-detail-refresh))
      (pop-to-buffer buffer))))

(defun che-task-view--session (task)
  "Load TASK's session when it is available."
  (when-let* ((session-id (che-task-session-id task)))
    (condition-case nil
        (che-session-load session-id)
      (error nil))))

(defun che-task-view-cancel ()
  "Cancel the task at point through its owning adapter."
  (interactive)
  (let ((task (che-task-view-task-at-point)))
    (unless task
      (user-error "No task at point"))
    (when (che-task-terminal-p task)
      (user-error "Task is already %s" (che-task-status task)))
    (when (yes-or-no-p (format "Cancel task %s? " (che-task-id task)))
      (if (eq (che-task-kind task) 'workflow)
          (let ((che-tool-caller-current-session
                 (che-task-view--session task)))
            (che-work-workflow-cancel (che-task-id task)))
        (che-task-cancel (che-task-id task) "cancelled from task view"))
      (che-task-view-refresh))))

(defun che-task-view-resume ()
  "Resume the recoverable task at point through its owning adapter."
  (interactive)
  (let ((task (che-task-view-task-at-point)))
    (unless task
      (user-error "No task at point"))
    (if (eq (che-task-kind task) 'workflow)
        (let* ((che-tool-caller-current-session
                (che-task-view--session task))
               (checkpoint (che-task-checkpoint task))
               (decision
                (when (equal (alist-get 'kind checkpoint) "approval")
                  (completing-read "Checkpoint: " '("approve" "reject")
                                   nil t))))
          (che-work-workflow-resume (che-task-id task) decision))
      (che-task-resume (che-task-id task)))
    (che-task-view-refresh)))

(define-derived-mode che-task-view-mode tabulated-list-mode "Chat Tasks"
  "Major mode for browsing durable runtime tasks."
  (setq tabulated-list-format
        [("Task" 40 t)
         ("State" 18 t)
         ("Kind" 12 t)
         ("Children" 8 nil)
         ("Updated" 24 t)])
  (setq tabulated-list-padding 2)
  (tabulated-list-init-header))

(define-key che-task-view-mode-map (kbd "g") #'che-task-view-refresh)
(define-key che-task-view-mode-map (kbd "RET") #'che-task-view-show-detail)
(define-key che-task-view-mode-map (kbd "k") #'che-task-view-cancel)
(define-key che-task-view-mode-map (kbd "r") #'che-task-view-resume)
(define-key che-task-view-detail-mode-map (kbd "g")
            #'che-task-view-detail-refresh)

;;;###autoload
(defun che-task-view-open (&optional session-id)
  "Open the durable task tree, optionally filtered by SESSION-ID."
  (interactive)
  (let ((buffer (get-buffer-create "*chat tasks*")))
    (with-current-buffer buffer
      (che-task-view-mode)
      (setq che-task-view-session-id session-id)
      (che-task-view-refresh))
    (pop-to-buffer buffer)))

(provide 'che-task-view)
;;; che-task-view.el ends here
