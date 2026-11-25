;;; che-base-emacs-ui.el --- Emacs workbench buffer UI, throttling & action bar -*- lexical-binding: t; -*-

;;; Commentary:
;; Implements 60ms coalesced stream rendering, scroll-position lock when browsing
;; history, turn footer Action Bar ([Copy] / [⏱] / [⚙] / [📁] / [Raw]), Work Shelf,
;; and SVG/Dingbat status header line.

;;; Code:

(require 'cl-lib)
(require 'che-host)
(require 'che-types)
(require 'che-markdown)
(require 'che-base-emacs-logs)

(defconst che-base-emacs-render-interval 0.060
  "Minimum coalescing interval (60ms) between UI re-renders.")

(defvar-local che-base-emacs--state nil
  "Buffer-local workbench state plist.")

(defun che-base-emacs-ui--status-badge (status)
  "Render status badge using optional Emacs SVG or Dingbats fallback."
  (if (fboundp 'che-host-emacs-status-badge)
      (che-host-emacs-status-badge status)
    (format "[%s]" status)))

(defun che-base-emacs-ui-user-scrolled-up-p (buf)
  "Return non-nil when any live window showing BUF has scrolled away from end."
  (let ((scrolled nil))
    (dolist (win (get-buffer-window-list buf nil t))
      (when (< (window-point win) (- (buffer-size buf) 4))
        (setq scrolled t)))
    scrolled))

(defun che-base-emacs-ui--insert-action-bar (answer summary raw-mode-p profile root-dir)
  "Insert turn footer Action Bar with [Copy], [Timing], [Tools], [Files], [Raw]."
  (insert "\n")
  (insert-text-button
   "[Copy]"
   'face 'button
   'action (lambda (_btn)
             (che-host-clipboard-write answer nil nil)
             (message "Copied %d chars" (length answer))))
  (insert " ")
  (insert-text-button
   (format "[⏱ %.2fs | %d steps]"
           (/ (or (che-types-alist-get summary 'total_duration_ms) 0) 1000.0)
           (or (che-types-alist-get summary 'steps) 0))
   'face 'button
   'action (lambda (_btn)
             (message "TTFT=%dms think=%dms (%dch)"
                      (or (che-types-alist-get summary 'ttft_ms) 0)
                      (or (che-types-alist-get summary 'thinking_ms) 0)
                      (or (che-types-alist-get summary 'thinking_chars) 0))))
  (insert " ")
  (insert-text-button
   (format "[⚙ %d tools]" (or (che-types-alist-get summary 'tool_call_count) 0))
   'face 'button
   'action (lambda (_btn)
             (che-base-emacs-logs-open profile '(:limit 50) root-dir)))
  (insert " ")
  (let* ((files (let ((fv (che-types-alist-get summary 'files_changed)))
                  (if (vectorp fv) (append fv nil) fv))))
    (insert-text-button
     (format "[📁 %d files]" (length files))
     'face 'button
     'action (lambda (_btn)
               (let ((wbuf (get-buffer-create "*che-work-shelf*")))
                 (with-current-buffer wbuf
                   (let ((inhibit-read-only t))
                     (erase-buffer)
                     (insert (propertize "che Work Shelf\n\n" 'face 'bold))
                     (dolist (f files)
                       (insert (format "%-8s +%d -%d  %s\n"
                                       (or (che-types-alist-get f 'op) "mod")
                                       (or (che-types-alist-get f 'added) 0)
                                       (or (che-types-alist-get f 'removed) 0)
                                       (or (che-types-alist-get f 'path) ""))))))
                 (unless noninteractive (display-buffer wbuf))))))
  (insert " ")
  (insert-text-button
   (if raw-mode-p "[Rendered]" "[Raw]")
   'face 'button
   'action (lambda (_btn)
             (when (plist-get che-base-emacs--state :toggle-raw-fn)
               (funcall (plist-get che-base-emacs--state :toggle-raw-fn)))))
  (insert "\n"))

(defun che-base-emacs-ui-render-now (buf)
  "Re-render workbench transcript BUF respecting scroll lock."
  (when (buffer-live-p buf)
    (with-current-buffer buf
      (let* ((st che-base-emacs--state)
             (scrolled-up (che-base-emacs-ui-user-scrolled-up-p buf))
             (saved-win-pts
              (mapcar (lambda (w) (cons w (window-point w)))
                      (get-buffer-window-list buf nil t)))
             (inhibit-read-only t))
        (erase-buffer)
        (insert (che-base-emacs-ui--status-badge (or (plist-get st :status) 'idle))
                (propertize (format "  profile:%s\n" (or (plist-get st :profile) "default"))
                            'face 'shadow)
                (make-string 60 ?─) "\n\n")
        (dolist (turn (reverse (plist-get st :turns)))
          (insert (propertize (format "> %s\n\n" (plist-get turn :prompt)) 'face 'bold))
          (let ((ans (or (plist-get turn :answer) ""))
                (raw-p (plist-get st :raw-mode)))
            (if raw-p
                (insert ans "\n")
              (che-markdown-insert-emacs ans))
            (when-let* ((sum (plist-get turn :summary)))
              (che-base-emacs-ui--insert-action-bar
               ans sum raw-p (plist-get st :profile) (plist-get st :root-dir))))
          (insert "\n"))
        (let ((live-th (plist-get st :stream-thinking))
              (live-txt (plist-get st :stream-text)))
          (when (and live-th (not (string-empty-p live-th)))
            (insert (propertize (format "[thinking]\n%s\n\n" live-th) 'face 'shadow)))
          (when (and live-txt (not (string-empty-p live-txt)))
            (if (plist-get st :raw-mode)
                (insert live-txt "\n")
              (che-markdown-insert-emacs live-txt))))
        (if scrolled-up
            (dolist (pair saved-win-pts)
              (when (window-live-p (car pair))
                (set-window-point (car pair) (min (point-max) (cdr pair)))))
          (goto-char (point-max))
          (dolist (w (get-buffer-window-list buf nil t))
            (set-window-point w (point-max))))))))

(defun che-base-emacs-ui-schedule-render (buf)
  "Coalesce stream render updates for BUF at >= 60ms cadence."
  (when (buffer-live-p buf)
    (with-current-buffer buf
      (unless (plist-get che-base-emacs--state :render-timer)
        (let ((tmr (che-host-timer-after
                    che-base-emacs-render-interval
                    (lambda ()
                      (when (buffer-live-p buf)
                        (with-current-buffer buf
                          (setq che-base-emacs--state
                                (plist-put che-base-emacs--state :render-timer nil)))
                        (che-base-emacs-ui-render-now buf))))))
          (setq che-base-emacs--state
                (plist-put che-base-emacs--state :render-timer tmr)))))))

(provide 'che-base-emacs-ui)
;;; che-base-emacs-ui.el ends here
