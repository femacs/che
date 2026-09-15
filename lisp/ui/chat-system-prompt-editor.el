;;; chat-system-prompt-editor.el --- Native custom prompt editor -*- lexical-binding: t -*-

;; Copyright (C) 2026 chat.el contributors
;; License: 1PL (One Public License) - https://license.pub/1pl/

;;; Commentary:

;; Ordinary text-buffer UI over the canonical custom prompt read/write service.

;;; Code:

(require 'subr-x)
(require 'chat-session)
(require 'chat-system-prompt)

(defvar chat--current-session)

(defvar-local chat-system-prompt-editor-session nil)
(defvar-local chat-system-prompt-editor-source-digest nil)

(defvar chat-system-prompt-edit-mode-map
  (let ((map (make-sparse-keymap)))
    (set-keymap-parent map text-mode-map)
    (define-key map (kbd "C-c C-c") #'chat-system-prompt-editor-save)
    (define-key map (kbd "C-c C-k") #'chat-system-prompt-editor-discard)
    map)
  "Keymap for `chat-system-prompt-edit-mode'.")

(define-derived-mode chat-system-prompt-edit-mode text-mode "Chat-System-Prompt"
  "Edit one session root's canonical custom system prompt."
  (setq-local require-final-newline nil)
  (setq-local header-line-format
              " Custom system prompt  C-c C-c Save  C-c C-k Discard "))

(defun chat-system-prompt-editor-save ()
  "Save this editor through the canonical prompt write service."
  (interactive)
  (unless (chat-session-p chat-system-prompt-editor-session)
    (user-error "This buffer is not attached to a chat session"))
  (let ((source
         (chat-system-prompt-write
          chat-system-prompt-editor-session
          (buffer-substring-no-properties (point-min) (point-max))
          chat-system-prompt-editor-source-digest)))
    (setq chat-system-prompt-editor-source-digest
          (chat-system-prompt-source-digest source))
    (set-buffer-modified-p nil)
    (message "Custom system prompt source saved; run /system-prompt reload to apply it to this conversation.")))

(defun chat-system-prompt-editor-discard ()
  "Discard this editor buffer without changing the prompt source."
  (interactive)
  (set-buffer-modified-p nil)
  (kill-buffer (current-buffer)))

;;;###autoload
(defun chat-system-prompt-edit (&optional session)
  "Edit SESSION's canonical custom system prompt through its service API."
  (interactive)
  (let* ((session (or session
                      (and (boundp 'chat--current-session)
                           chat--current-session)))
         (_ (unless (chat-session-p session)
              (user-error "No chat session is active")))
         (name (format "*chat-system-prompt:%s*" (chat-session-id session)))
         (existing (get-buffer name)))
    (if existing
        (pop-to-buffer existing)
      (let ((source (chat-system-prompt-read session))
            (buffer (generate-new-buffer name)))
        (with-current-buffer buffer
          (chat-system-prompt-edit-mode)
          (setq chat-system-prompt-editor-session session
                chat-system-prompt-editor-source-digest
                (chat-system-prompt-source-digest source)
                default-directory (chat-system-prompt-source-root source))
          (insert (or (chat-system-prompt-source-content source) ""))
          (set-buffer-modified-p nil))
        (pop-to-buffer buffer)))))

(provide 'chat-system-prompt-editor)
;;; chat-system-prompt-editor.el ends here
