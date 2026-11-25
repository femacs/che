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

(defun che-base-emacs-register-tools (tool-registry)
  "Register all 5 reverse Emacs editor tools into TOOL-REGISTRY."
  (dolist
      (tl
       (list
        (che-tool-create
         :name "emacs_eval_read" :concurrency 'parallel :read-only-p t :risk 'safe
         :description "Evaluate bounded read-only Elisp state query."
         :parameters-schema nil :fn #'che-base-emacs-tool--eval-read)
        (che-tool-create
         :name "emacs_buffer_read" :concurrency 'parallel :read-only-p t :risk 'safe
         :description "Read an open Emacs buffer and line position."
         :parameters-schema nil :fn #'che-base-emacs-tool--buffer-read)
        (che-tool-create
         :name "emacs_diagnostics" :concurrency 'parallel :read-only-p t :risk 'safe
         :description "List Flymake diagnostics across open Emacs buffers."
         :parameters-schema nil :fn #'che-base-emacs-tool--diagnostics)
        (che-tool-create
         :name "emacs_jump" :concurrency 'serial :read-only-p nil :risk 'safe
         :description "Visit a file at a specific line in Emacs."
         :parameters-schema nil :fn #'che-base-emacs-tool--jump)
        (che-tool-create
         :name "emacs_diff_preview" :concurrency 'serial :read-only-p t :risk 'safe
         :description "Render non-destructive proposed diff preview in Emacs buffer."
         :parameters-schema nil :fn #'che-base-emacs-tool--diff-preview)))
    (che-tools-register-tool tool-registry tl))
  tool-registry)

(provide 'che-base-emacs-tools)
;;; che-base-emacs-tools.el ends here
