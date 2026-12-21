;;; che-base-emacs-tools.el --- Reverse Emacs editor tools for che -*- lexical-binding: t; -*-

;;; Commentary:
;; Provides 5 interactive Emacs reverse editor tools bound into `che-tools' when
;; running inside Emacs:
;;   - `emacs_buffer_read'
;;   - `emacs_diagnostics'
;;   - `emacs_jump'
;;   - `emacs_diff_preview'
;;   - `emacs_eval_read' (bounded read-only introspection expressions)

;;; Code:

(require 'cl-lib)
(require 'che-host)
(require 'che-types)
(require 'che-tools)
(require 'flymake nil t)

(defconst che-base-emacs-safe-eval-heads
  '(symbol-value symbol-function boundp fboundp featurep buffer-list
                 buffer-name buffer-file-name major-mode version
                 emacs-version load-path)
  "Safe read-only Elisp heads permitted by `emacs_eval_read'.")

(defun che-base-emacs-tool--eval-read (call-id args _ctx done-fn)
  "Evaluate a strictly bounded read-only Elisp inquiry expression."
  (condition-case err
      (let* ((expr-str (or (che-types-alist-get args 'expr) ""))
             (form (car (read-from-string expr-str)))
             (allowed (or (symbolp form)
                          (and (consp form)
                               (memq (car form) che-base-emacs-safe-eval-heads)))))
        (if (not allowed)
            (funcall done-fn
                     (che-tool-result-create
                      :call-id call-id :name "emacs_eval_read" :ok nil
                      :content "emacs_eval_read only permits safe read-only inquiry symbols/calls"))
          (let ((val (eval form t)))
            (funcall done-fn
                     (che-tool-result-create
                      :call-id call-id :name "emacs_eval_read" :ok t
                      :content (format "%S" val))))))
    (error
     (funcall done-fn
              (che-tool-result-create
               :call-id call-id :name "emacs_eval_read" :ok nil
               :content (format "emacs_eval_read error: %s" (error-message-string err)))))))

(defun che-base-emacs-tool--buffer-read (call-id args _ctx done-fn)
  "Read contents and cursor location from an open Emacs buffer."
  (let* ((bname (che-types-alist-get args 'buffer))
         (buf (if (and bname (not (string-empty-p bname)))
                  (get-buffer bname)
                (current-buffer)))
         (max-chars (max 256 (min 32768 (or (che-types-alist-get args 'max_chars) 8192)))))
    (if (not (buffer-live-p buf))
        (funcall done-fn
                 (che-tool-result-create
                  :call-id call-id :name "emacs_buffer_read" :ok nil
                  :content (format "Buffer not found: %s" bname)))
      (with-current-buffer buf
        (let* ((txt (buffer-substring-no-properties (point-min) (point-max)))
               (clipped (if (> (length txt) max-chars)
                            (concat (substring txt 0 max-chars) "\n...[truncated]")
                          txt)))
          (funcall done-fn
                   (che-tool-result-create
                    :call-id call-id :name "emacs_buffer_read" :ok t
                    :content (format "Buffer: %s (mode=%s, line=%d)\n%s"
                                     (buffer-name buf) major-mode
                                     (line-number-at-pos) clipped))))))))

(defun che-base-emacs-tool--diagnostics (call-id args _ctx done-fn)
  "Collect flymake diagnostics from target or all live Emacs buffers."
  (let* ((bname (che-types-alist-get args 'buffer))
         (targets (if bname (delq nil (list (get-buffer bname))) (buffer-list)))
         (rows nil))
    (dolist (buf targets)
      (when (buffer-live-p buf)
        (with-current-buffer buf
          (when (and (boundp 'flymake-mode) flymake-mode (fboundp 'flymake-diagnostics))
            (dolist (d (flymake-diagnostics))
              (push (format "%s:%d:%s"
                            (buffer-name buf)
                            (line-number-at-pos (flymake-diagnostic-beg d))
                            (flymake-diagnostic-text d))
                    rows))))))
    (funcall done-fn
             (che-tool-result-create
              :call-id call-id :name "emacs_diagnostics" :ok t
              :content (if rows (string-join (nreverse rows) "\n") "No active diagnostics.")))))

(defun che-base-emacs-tool--jump (call-id args _ctx done-fn)
  "Open FILE at optional LINE/COL inside Emacs without blocking."
  (let ((file (che-types-alist-get args 'path))
        (line (or (che-types-alist-get args 'line) 1)))
    (if (not (and (stringp file) (file-exists-p file)))
        (funcall done-fn
                 (che-tool-result-create
                  :call-id call-id :name "emacs_jump" :ok nil
                  :content (format "File not found: %s" file)))
      (let ((buf (find-file-noselect file)))
        (with-current-buffer buf
          (goto-char (point-min))
          (forward-line (max 0 (1- line))))
        (funcall done-fn
                 (che-tool-result-create
                  :call-id call-id :name "emacs_jump" :ok t
                  :content (format "Positioned buffer %s at line %d" (buffer-name buf) line)))))))

(defun che-base-emacs-tool--diff-preview (call-id args _ctx done-fn)
  "Prepare a non-destructive unified diff preview buffer in Emacs."
  (let* ((path (or (che-types-alist-get args 'path) "preview"))
         (old-txt (or (che-types-alist-get args 'old_text) ""))
         (new-txt (or (che-types-alist-get args 'new_text) ""))
         (buf (get-buffer-create (format "*che-diff:%s*" (file-name-nondirectory path)))))
    (with-current-buffer buf
      (let ((inhibit-read-only t))
        (erase-buffer)
        (insert (format "--- %s\n+++ %s (proposed)\n- %s\n+ %s\n"
                        path path
                        (string-replace "\n" "\n- " old-txt)
                        (string-replace "\n" "\n+ " new-txt)))))
    (funcall done-fn
             (che-tool-result-create
              :call-id call-id :name "emacs_diff_preview" :ok t
              :content (format "Diff preview prepared in buffer %s" (buffer-name buf))))))

(defun che-base-emacs-tool--apply-diff-review (call-id args ctx-plist done-fn)
  "Prepare interactive diff review buffer with [Apply]/[Reject] buttons.
When `auto_apply' is true, applies the replacement immediately."
  (condition-case err
      (let* ((cwd (or (plist-get ctx-plist :cwd) default-directory))
             (raw-path (or (che-types-alist-get args 'path) ""))
             (path (if (file-name-absolute-p raw-path) raw-path (expand-file-name raw-path cwd)))
             (old-txt (or (che-types-alist-get args 'old_text) ""))
             (new-txt (or (che-types-alist-get args 'new_text) ""))
             (auto-p (eq (che-types-alist-get args 'auto_apply) t))
             (buf (get-buffer-create (format "*che-diff-review:%s*" (file-name-nondirectory path))))
             (apply-fn
              (lambda ()
                (if (not (file-regular-p path))
                    (list :ok nil :msg (format "File not found: %s" path))
                  (let ((orig (che-host-read-file path)))
                    (if (not (and (not (string-empty-p old-txt))
                                  (string-search old-txt orig)))
                        (list :ok nil :msg (format "`old_text' not found in %s" path))
                      (let* ((idx (string-search old-txt orig))
                             (updated (concat (substring orig 0 idx)
                                              new-txt
                                              (substring orig (+ idx (length old-txt))))))
                        (che-host-write-file path updated)
                        (list :ok t :msg (format "Applied diff review to %s" path)))))))))
        (with-current-buffer buf
          (let ((inhibit-read-only t))
            (erase-buffer)
            (insert (propertize (format "Diff Review: %s\n\n" path) 'face 'bold))
            (insert-text-button
             "[Apply]" 'face 'button
             'action (lambda (_b)
                       (let ((r (funcall apply-fn)))
                         (message "%s" (plist-get r :msg)))))
            (insert " ")
            (insert-text-button
             "[Reject]" 'face 'button
             'action (lambda (_b)
                       (message "Rejected diff review for %s" path)
                       (kill-buffer buf)))
            (insert (format "\n\n--- %s\n+++ %s\n- %s\n+ %s\n"
                            path path
                            (string-replace "\n" "\n- " old-txt)
                            (string-replace "\n" "\n+ " new-txt)))))
        (if auto-p
            (let ((r (funcall apply-fn)))
              (funcall done-fn
                       (che-tool-result-create
                        :call-id call-id :name "emacs_apply_diff_review"
                        :ok (plist-get r :ok)
                        :content (plist-get r :msg))))
          (funcall done-fn
                   (che-tool-result-create
                    :call-id call-id :name "emacs_apply_diff_review" :ok t
                    :metadata `((buffer . ,(buffer-name buf)) (path . ,path))
                    :content (format "Diff review ready in %s (use [Apply] or [Reject])"
                                     (buffer-name buf))))))
    (error
     (funcall done-fn
              (che-tool-result-create
               :call-id call-id :name "emacs_apply_diff_review" :ok nil
               :content (format "emacs_apply_diff_review error: %s" (error-message-string err)))))))

(defun che-base-emacs-register-tools (tool-registry)
  "Register all 6 reverse Emacs editor tools with full JSON Schemas."
  (dolist
      (tl
       (list
        (che-tool-create
         :name "emacs_eval_read" :concurrency 'parallel :read-only-p t :risk 'safe
         :description "Evaluate bounded read-only Elisp state query."
         :parameters-schema (che-tools--schema
                             '(("expr" . ((type . "string")
                                          (description . "Safe read-only Elisp expression"))))
                             '("expr"))
         :fn #'che-base-emacs-tool--eval-read)
        (che-tool-create
         :name "emacs_buffer_read" :concurrency 'parallel :read-only-p t :risk 'safe
         :description "Read an open Emacs buffer and line position."
         :parameters-schema (che-tools--schema
                             '(("buffer" . ((type . "string")))
                               ("max_chars" . ((type . "integer"))))
                             '())
         :fn #'che-base-emacs-tool--buffer-read)
        (che-tool-create
         :name "emacs_diagnostics" :concurrency 'parallel :read-only-p t :risk 'safe
         :description "List Flymake diagnostics across open Emacs buffers."
         :parameters-schema (che-tools--schema
                             '(("buffer" . ((type . "string"))))
                             '())
         :fn #'che-base-emacs-tool--diagnostics)
        (che-tool-create
         :name "emacs_jump" :concurrency 'serial :read-only-p nil :risk 'safe
         :description "Visit a file at a specific line in Emacs."
         :parameters-schema (che-tools--schema
                             '(("path" . ((type . "string")))
                               ("line" . ((type . "integer"))))
                             '("path"))
         :fn #'che-base-emacs-tool--jump)
        (che-tool-create
         :name "emacs_diff_preview" :concurrency 'serial :read-only-p t :risk 'safe
         :description "Render non-destructive proposed diff preview in Emacs buffer."
         :parameters-schema (che-tools--schema
                             '(("path" . ((type . "string")))
                               ("old_text" . ((type . "string")))
                               ("new_text" . ((type . "string"))))
                             '("path" "old_text" "new_text"))
         :fn #'che-base-emacs-tool--diff-preview)
        (che-tool-create
         :name "emacs_apply_diff_review" :concurrency 'serial :read-only-p nil :risk 'normal
         :description "Open interactive diff review buffer with [Apply]/[Reject] buttons."
         :parameters-schema (che-tools--schema
                             '(("path" . ((type . "string")))
                               ("old_text" . ((type . "string")))
                               ("new_text" . ((type . "string")))
                               ("auto_apply" . ((type . "boolean"))))
                             '("path" "old_text" "new_text"))
         :fn #'che-base-emacs-tool--apply-diff-review)))
    (che-tools-register-tool tool-registry tl))
  tool-registry)

(provide 'che-base-emacs-tools)
;;; che-base-emacs-tools.el ends here
