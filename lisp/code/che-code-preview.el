;;; che-code-preview.el --- Preview buffer for code edits -*- lexical-binding: t -*-

;; Copyright (C) 2026 che contributors
;; License: 1PL (One Public License) - https://license.pub/1pl/

;; Author: che contributors
;; Keywords: chat, code, preview, diff

;; This file is not part of GNU Emacs.

;;; Commentary:

;; This module provides a preview buffer for reviewing AI-generated code edits.
;; Uses diff-mode for displaying changes.
;;
;; Design principle: Preview is shown in a separate buffer that users
;; can switch to manually. No forced window splits.

;;; Code:

(require 'cl-lib)
(require 'diff-mode)
(require 'che-edit)
(require 'che-files)

;; ------------------------------------------------------------------
;; Customization
;; ------------------------------------------------------------------

(defgroup che-code-preview nil
  "Preview buffer for code edits."
  :group 'che-code
  :prefix "che-code-preview-")

(defcustom che-code-preview-buffer-name "*che-preview*"
  "Name of the preview buffer."
  :type 'string
  :group 'che-code-preview)

(defcustom che-code-preview-side-by-side nil
  "Whether to use side-by-side diff view.
If nil, use unified diff format."
  :type 'boolean
  :group 'che-code-preview)

;; ------------------------------------------------------------------
;; Data Structures
;; ------------------------------------------------------------------

(cl-defstruct che-code-preview-data
  "Data for a preview."
  edit-id               ; Edit identifier
  file-path             ; Target file path
  original-content      ; Original file content
  new-content           ; New content
  description           ; Edit description
  diff-content          ; Pre-computed diff
  timestamp)            ; Creation time

;; ------------------------------------------------------------------
;; Buffer Management
;; ------------------------------------------------------------------

(defvar che-code-preview--current-data nil
  "Current preview data in this buffer.")

(defvar che-code-preview--accept-callback nil
  "Callback to call when user accepts the edit.")

(defvar che-code-preview--reject-callback nil
  "Callback to call when user rejects the edit.")

(defun che-code-preview-get-buffer ()
  "Get or create the preview buffer."
  (let ((buffer (get-buffer-create che-code-preview-buffer-name)))
    (with-current-buffer buffer
      (unless (derived-mode-p 'che-code-preview-mode)
        (setq buffer-read-only nil)
        (che-code-preview-mode))
      (setq-local diff-mode-read-only nil))
    buffer))

(defun che-code-preview-show (file-path original new &optional description)
  "Show preview of editing FILE-PATH from ORIGINAL to NEW.
Optional DESCRIPTION explains the change.
Returns the preview buffer."
  (let* ((buffer (che-code-preview-get-buffer))
         (diff (che-code-preview--generate-diff
                file-path original new description)))
    (with-current-buffer buffer
      (setq-local che-code-preview--current-data
                  (make-che-code-preview-data
                   :edit-id (format "edit-%s" (random 100000))
                   :file-path file-path
                   :original-content original
                   :new-content new
                   :description description
                   :diff-content diff
                   :timestamp (current-time)))
      (let ((inhibit-read-only t))
        (erase-buffer)
        ;; Insert header
        (che-code-preview--insert-header file-path description)
        ;; Insert diff
        (insert diff)
        ;; Finalize
        (goto-char (point-min))
        (forward-line 3)) ;; Skip header lines
      (message "Preview created. Press 'a' to accept, 'r' to reject, 'q' to quit"))
    buffer))

(defun che-code-preview--insert-header (file-path description)
  "Insert header for preview."
  (insert (propertize
           "════════════════════════════════════════════════════════════════════\n"
           'face '(:weight bold)))
  (insert (propertize
           (format "Preview: %s\n" (abbreviate-file-name file-path))
           'face '(:weight bold :height 1.1)))
  (when description
    (insert (propertize
             (format "Description: %s\n" description)
             'face 'shadow)))
  (insert (propertize
           "Commands: [a]ccept  [r]eject  [q]uit  [n]ext  [p]revious\n"
           'face '(:weight bold)))
  (insert (propertize
           "════════════════════════════════════════════════════════════════════\n\n"
           'face '(:weight bold))))

;; ------------------------------------------------------------------
;; Diff Generation
;; ------------------------------------------------------------------

(defun che-code-preview--generate-diff (file-path original new &optional description)
  "Generate unified diff for FILE-PATH from ORIGINAL to NEW."
  (with-temp-buffer
    (let* ((orig-file (make-temp-file "che-code-orig-"))
           (new-file (make-temp-file "che-code-new-")))
      (unwind-protect
          (progn
            ;; Write original content
            (with-temp-file orig-file
              (insert original))
            ;; Write new content
            (with-temp-file new-file
              (insert new))
            ;; Generate diff
            (if (executable-find "diff")
                (let ((default-directory (file-name-as-directory
                                          (or (file-name-directory orig-file)
                                              temporary-file-directory))))
                  (with-temp-buffer
                    (call-process "diff" nil t nil
                                  "-u"
                                  "-L" (format "a/%s" file-path)
                                  "-L" (format "b/%s" file-path)
                                  orig-file
                                  new-file)
                    (buffer-string)))
              (che-code-preview--generate-diff-internal original new)))
        ;; Cleanup
        (when (file-exists-p orig-file)
          (delete-file orig-file))
        (when (file-exists-p new-file)
          (delete-file new-file))))))

(defun che-code-preview--generate-diff-internal (original new)
  "Generate a unified diff without relying on an external diff command."
  (che-files--unified-diff "a/original" "b/new" original new))

;; ------------------------------------------------------------------
;; Mode Definition
;; ------------------------------------------------------------------

(defvar che-code-preview-mode-map
  (let ((map (make-sparse-keymap)))
    ;; Accept/Reject
    (define-key map (kbd "a") 'che-code-preview-accept)
    (define-key map (kbd "r") 'che-code-preview-reject)
    (define-key map (kbd "q") 'che-code-preview-quit)
    ;; Navigation
    (define-key map (kbd "n") 'che-code-preview-next-change)
    (define-key map (kbd "p") 'che-code-preview-previous-change)
    ;; Edit
    (define-key map (kbd "e") 'che-code-preview-edit)
    ;; Standard diff-mode keys
    (set-keymap-parent map diff-mode-map)
    map)
  "Keymap for code preview mode.")

(define-derived-mode che-code-preview-mode diff-mode "Chat-Preview"
  "Major mode for previewing AI-generated code changes.

Commands:
  a - Accept the changes
  r - Reject the changes
  q - Quit preview (return to previous buffer)
  n - Next change
  p - Previous change
  e - Edit the changes manually

This buffer shows a diff view of proposed changes.
Press 'a' to accept and apply the changes to the file.
Press 'r' to discard the changes.

The preview respects your window layout - you can switch
back to the code buffer with C-x b or continue browsing here."
  :group 'che-code-preview
  (setq buffer-read-only t)
  (setq-local diff-mode-read-only nil)
  (setq truncate-lines nil))

;; ------------------------------------------------------------------
;; Commands
;; ------------------------------------------------------------------

(defun che-code-preview-accept ()
  "Accept the current previewed changes."
  (interactive)
  (if che-code-preview--current-data
      (progn
        (when che-code-preview--accept-callback
          (funcall che-code-preview--accept-callback
                   che-code-preview--current-data))
        (message "Changes accepted")
        ;; Close preview buffer
        (che-code-preview-quit))
    (message "No preview data available")))

(defun che-code-preview-reject ()
  "Reject the current previewed changes."
  (interactive)
  (if che-code-preview--current-data
      (progn
        (when che-code-preview--reject-callback
          (funcall che-code-preview--reject-callback
                   che-code-preview--current-data))
        (message "Changes rejected")
        (che-code-preview-quit))
    (message "No preview data available")))

(defun che-code-preview-quit ()
  "Quit preview buffer and return to previous buffer."
  (interactive)
  (quit-window))

(defun che-code-preview-next-change ()
  "Navigate to next change in diff."
  (interactive)
  (forward-line 1)
  (if (re-search-forward "^\\+\\([^+]\\|$\\)\\|^-\\([^-]\\|$\\)" nil t)
      (beginning-of-line)
    (message "No more changes")))

(defun che-code-preview-previous-change ()
  "Navigate to previous change in diff."
  (interactive)
  (forward-line -1)
  (if (re-search-backward "^\\+\\([^+]\\|$\\)\\|^-\\([^-]\\|$\\)" nil t)
      (beginning-of-line)
    (message "No previous changes")))

(defun che-code-preview-edit ()
  "Edit the new content manually."
  (interactive)
  (if che-code-preview--current-data
      (let* ((data che-code-preview--current-data)
             (new-content (che-code-preview-data-new-content data))
             (edit-buffer (get-buffer-create "*che-code-edit*")))
        (with-current-buffer edit-buffer
          (erase-buffer)
          (insert new-content)
          (set-buffer-modified-p nil)
          (goto-char (point-min))
          (local-set-key (kbd "C-c C-c") #'che-code-preview--confirm-edit)
          (local-set-key (kbd "C-c C-k") #'che-code-preview--cancel-edit))
        (pop-to-buffer edit-buffer)
        (message "Edit content, then C-c C-c to confirm, C-c C-k to cancel"))
    (message "No preview data available")))

(defun che-code-preview--confirm-edit ()
  "Confirm manual edits and refresh the preview with them."
  (interactive)
  (let* ((content (buffer-string))
         (preview-buffer (get-buffer che-code-preview-buffer-name))
         (data (and preview-buffer
                    (with-current-buffer preview-buffer
                      che-code-preview--current-data))))
    (unless data
      (user-error "No preview data available"))
    (quit-window t)
    (che-code-preview-show (che-code-preview-data-file-path data)
                            (che-code-preview-data-original-content data)
                            content
                            (che-code-preview-data-description data))
    (pop-to-buffer preview-buffer)
    (message "Preview updated with manual edits")))

(defun che-code-preview--cancel-edit ()
  "Discard manual edits and return to the preview."
  (interactive)
  (quit-window t)
  (message "Manual edit cancelled"))

;; ------------------------------------------------------------------
;; Callback Setup
;; ------------------------------------------------------------------

(defun che-code-preview-set-callbacks (accept-fn reject-fn)
  "Set ACCEPT-FN and REJECT-FN callbacks for the current preview.
Callbacks will be called with the preview data when user accepts or rejects."
  (setq-local che-code-preview--accept-callback accept-fn)
  (setq-local che-code-preview--reject-callback reject-fn))

;; ------------------------------------------------------------------
;; Integration Helpers
;; ------------------------------------------------------------------

(defun che-code-preview-for-edit (edit &optional accept-callback)
  "Show preview for EDIT struct (from che-edit).

When ACCEPT-CALLBACK is non-nil, invoke it with EDIT from the preview
buffer.  This lets a session-owned editing workflow preserve its authority
and bookkeeping instead of applying the file as an ambient global action."
  (let ((buffer (che-code-preview-show
                 (che-edit-file edit)
                 (che-edit-original-content edit)
                 (che-edit-new-content edit)
                 (che-edit-description edit))))
    (with-current-buffer buffer
      (setq-local che-code-preview--accept-callback
                  (or accept-callback
                      (lambda (_)
                        (che-edit-apply edit))))
      (setq-local che-code-preview--reject-callback
                  (lambda (_)
                    (message "Edit rejected"))))
    (setf (che-edit-preview-shown-p edit) t)
    buffer))

;; ------------------------------------------------------------------
;; Provide
;; ------------------------------------------------------------------

(provide 'che-code-preview)
;;; che-code-preview.el ends here
