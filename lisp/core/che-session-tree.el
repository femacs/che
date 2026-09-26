;;; che-session-tree.el --- Session tree browser for che -*- lexical-binding: t -*-

;; Copyright (C) 2026 che contributors

;; Author: che contributors
;; Keywords: chat, sessions

;; This file is not part of GNU Emacs.

;;; Commentary:

;; Build and browse parent/branch session trees without changing the
;; existing JSONL format version.

;;; Code:

(require 'cl-lib)
(require 'tabulated-list)
(require 'che-session)
(require 'che-session-export)

(cl-defstruct che-session-tree-node
  session
  children
  (depth 0))

(defun che-session-tree--parent-id (session)
  "Return parent id for SESSION."
  (che-session-parent-session-id session))

(defun che-session-tree--newer-node-p (a b)
  "Return non-nil when node A is newer than node B."
  (time-less-p
   (che-session-updated-at (che-session-tree-node-session b))
   (che-session-updated-at (che-session-tree-node-session a))))

(defun che-session-tree-build (&optional sessions)
  "Build session tree roots from SESSIONS or all saved sessions."
  (let* ((all (or sessions (che-session-list)))
         (by-id (make-hash-table :test 'equal))
         (roots nil))
    (dolist (session all)
      (puthash (che-session-id session)
               (make-che-session-tree-node :session session)
               by-id))
    (dolist (session all)
      (let* ((node (gethash (che-session-id session) by-id))
             (parent-id (che-session-tree--parent-id session))
             (parent (and parent-id (gethash parent-id by-id))))
        (if parent
            (push node (che-session-tree-node-children parent))
          (push node roots))))
    (cl-labels ((sort-node (node depth)
                  (setf (che-session-tree-node-depth node) depth)
                  (setf (che-session-tree-node-children node)
                        (sort (che-session-tree-node-children node)
                              #'che-session-tree--newer-node-p))
                  (dolist (child (che-session-tree-node-children node))
                    (sort-node child (1+ depth)))))
      (setq roots (sort roots #'che-session-tree--newer-node-p))
      (dolist (root roots)
        (sort-node root 0)))
    roots))

(defun che-session-tree-flatten (&optional sessions)
  "Return tree nodes from SESSIONS in display order."
  (let (nodes)
    (cl-labels ((walk
                 (node)
                 (push node nodes)
                 (dolist (child (che-session-tree-node-children node))
                   (walk child))))
      (dolist (root (che-session-tree-build sessions))
        (walk root)))
    (nreverse nodes)))

(defvar-local che-session-tree--sessions nil
  "Sessions shown in the current tree buffer.")

(defun che-session-tree--row (node)
  "Return a tabulated-list row for NODE."
  (let* ((session (che-session-tree-node-session node))
         (depth (che-session-tree-node-depth node))
         (prefix (make-string (* 2 depth) ?\s))
         (name (concat prefix (che-session-display-name session)))
         (updated (format-time-string
                   "%Y-%m-%d %H:%M"
                   (che-session-updated-at session))))
    (list
     (che-session-id session)
     (vector name
             (or (che-session-branch-id session) "")
             (or (che-session-leaf-message-id session) "")
             (or (che-session-parent-session-id session) "")
             updated))))

(defun che-session-tree-refresh ()
  "Refresh the current session tree buffer."
  (setq tabulated-list-entries
        (mapcar #'che-session-tree--row
                (che-session-tree-flatten che-session-tree--sessions)))
  (tabulated-list-print t))

(defun che-session-tree-session-at-point ()
  "Return the session represented by the current row."
  (when-let ((id (tabulated-list-get-id)))
    (che-session-load id)))

(defun che-session-tree-recover-interrupted ()
  "Resolve the interrupted tool run for the session at point."
  (interactive)
  (let ((session (che-session-tree-session-at-point)))
    (unless session
      (user-error "No session at point"))
    (unless (che-session-recovery-state session)
      (user-error "Session has no interrupted tool run"))
    (let ((action
           (intern
            (completing-read
             "Recovery action: "
             '("mark-failed" "discard" "keep")
             nil t nil nil "mark-failed"))))
      (che-session-recover-interrupted-run session action)
      (setq che-session-tree--sessions (che-session-list))
      (che-session-tree-refresh)
      (message "Recovery action applied: %s" action))))

(defun che-session-tree-export ()
  "Export the public transcript for the session at point."
  (interactive)
  (che-session-export-interactive
   (che-session-tree-session-at-point)))

(define-derived-mode che-session-tree-mode tabulated-list-mode "Chat Session Tree"
  "Major mode for browsing chat session branches."
  (setq tabulated-list-format
        [("Name" 32 t)
         ("Branch" 20 t)
         ("Leaf" 24 t)
         ("Parent" 20 t)
         ("Updated" 16 t)])
  (setq tabulated-list-padding 2)
  (define-key che-session-tree-mode-map
              (kbd "R") #'che-session-tree-recover-interrupted)
  (define-key che-session-tree-mode-map
              (kbd "e") #'che-session-tree-export)
  (tabulated-list-init-header))

;;;###autoload
(defun che-session-tree-open ()
  "Open a tabulated-list browser for saved chat sessions."
  (interactive)
  (let ((buffer (get-buffer-create "*chat sessions tree*")))
    (with-current-buffer buffer
      (che-session-tree-mode)
      (setq che-session-tree--sessions (che-session-list))
      (che-session-tree-refresh))
    (pop-to-buffer buffer)))

(provide 'che-session-tree)
;;; che-session-tree.el ends here
