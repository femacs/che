;;; che-system-prompt-editor.el --- Native custom prompt editor -*- lexical-binding: t -*-

;; Copyright (C) 2026 che contributors
;; License: 1PL (One Public License) - https://license.pub/1pl/

;;; Commentary:

;; Ordinary text-buffer UI over the canonical custom prompt read/write service.

;;; Code:

(require 'subr-x)
(require 'che-session)
(require 'che-system-prompt)

(defvar che--current-session)

(defvar-local che-system-prompt-editor-session nil)
(defvar-local che-system-prompt-editor-source-digest nil)

(defvar che-system-prompt-edit-mode-map
  (let ((map (make-sparse-keymap)))
    (set-keymap-parent map text-mode-map)
    (define-key map (kbd "C-c C-c") #'che-system-prompt-editor-save)
    (define-key map (kbd "C-c C-k") #'che-system-prompt-editor-discard)
    map)
  "Keymap for `che-system-prompt-edit-mode'.")

(define-derived-mode che-system-prompt-edit-mode text-mode "Chat-System-Prompt"
  "Edit one session root's canonical custom system prompt."
  (setq-local require-final-newline nil)
  (setq-local header-line-format
              " Custom system prompt  C-c C-c Save  C-c C-k Discard "))

(defun che-system-prompt-editor-save ()
  "Save this editor through the canonical prompt write service."
  (interactive)
  (unless (che-session-p che-system-prompt-editor-session)
    (user-error "This buffer is not attached to a chat session"))
  (let ((source
         (che-system-prompt-write
          che-system-prompt-editor-session
          (buffer-substring-no-properties (point-min) (point-max))
          che-system-prompt-editor-source-digest)))
    (setq che-system-prompt-editor-source-digest
          (che-system-prompt-source-digest source))
    (set-buffer-modified-p nil)
    (message "Custom system prompt source saved; run /system-prompt reload to apply it to this conversation.")))

(defun che-system-prompt-editor-discard ()
  "Discard this editor buffer without changing the prompt source."
  (interactive)
  (set-buffer-modified-p nil)
  (kill-buffer (current-buffer)))

;;;###autoload
(defun che-system-prompt-edit (&optional session)
  "Edit SESSION's canonical custom system prompt through its service API."
  (interactive)
  (let* ((session (or session
                      (and (boundp 'che--current-session)
                           che--current-session)))
         (_ (unless (che-session-p session)
              (user-error "No chat session is active")))
         (name (format "*che-system-prompt:%s*" (che-session-id session)))
         (existing (get-buffer name)))
    (if existing
        (pop-to-buffer existing)
      (let ((source (che-system-prompt-read session))
            (buffer (generate-new-buffer name)))
        (with-current-buffer buffer
          (che-system-prompt-edit-mode)
          (setq che-system-prompt-editor-session session
                che-system-prompt-editor-source-digest
                (che-system-prompt-source-digest source)
                default-directory (che-system-prompt-source-root source))
          (insert (or (che-system-prompt-source-content source) ""))
          (set-buffer-modified-p nil))
        (pop-to-buffer buffer)))))

(provide 'che-system-prompt-editor)
;;; che-system-prompt-editor.el ends here
