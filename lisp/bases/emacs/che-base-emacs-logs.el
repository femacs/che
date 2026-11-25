;;; che-base-emacs-logs.el --- Interactive telemetry log viewer buffer -*- lexical-binding: t; -*-

;;; Commentary:
;; Provides `*che-logs*' (`che-log-view') querying rotating JSONL logs by
;; level, category, run_id, and minimum duration.

;;; Code:

(require 'cl-lib)
(require 'che-types)
(require 'che-telemetry)

(defvar che-log-view-mode-map
  (let ((map (make-sparse-keymap)))
    (define-key map (kbd "g") #'che-base-emacs-logs-refresh)
    (define-key map (kbd "q") #'quit-window)
    map)
  "Keymap for `che-log-view-mode'.")

(define-derived-mode che-log-view-mode special-mode "che-Logs"
  "Major mode for browsing filtered redacted `che' operational logs.")

(defvar-local che-base-emacs-logs--profile "default")
(defvar-local che-base-emacs-logs--filters nil)
(defvar-local che-base-emacs-logs--root nil)

(defun che-base-emacs-logs-refresh ()
  "Reload log entries in the active `*che-logs*' buffer."
  (interactive)
  (let ((rows (che-telemetry-query che-base-emacs-logs--profile
                                   (or che-base-emacs-logs--filters '(:limit 100))
                                   che-base-emacs-logs--root))
        (inhibit-read-only t))
    (erase-buffer)
    (insert (propertize (format "che Operational Logs (profile=%s, count=%d)\n"
                                che-base-emacs-logs--profile (length rows))
                        'face 'bold))
    (insert (make-string 60 ?─) "\n")
    (if (null rows)
        (insert "No matching log records.\n")
      (dolist (r rows)
        (insert (format "%s [%s/%s] %s\n"
                        (or (che-types-alist-get r 'ts) "")
                        (or (che-types-alist-get r 'level) "info")
                        (or (che-types-alist-get r 'category) "system")
                        (or (che-types-alist-get r 'msg) "")))))
    (goto-char (point-min))))

(defun che-base-emacs-logs-open (&optional profile filters root-dir)
  "Open or update the `*che-logs*' viewer buffer for PROFILE & FILTERS."
  (interactive)
  (let ((buf (get-buffer-create "*che-logs*")))
    (with-current-buffer buf
      (che-log-view-mode)
      (setq che-base-emacs-logs--profile (or profile "default")
            che-base-emacs-logs--filters filters
            che-base-emacs-logs--root root-dir)
      (che-base-emacs-logs-refresh))
    (unless noninteractive (pop-to-buffer buf))
    buf))

(provide 'che-base-emacs-logs)
;;; che-base-emacs-logs.el ends here
