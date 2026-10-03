;;; che-token-log-worker.el --- Private usage receipt writer -*- lexical-binding: t; -*-
(require 'json)
(let ((file (car (last command-line-args-left))))
  (setq command-line-args-left nil)
  (set-default-file-modes #o700)
  (make-directory (file-name-directory file) t)
  (set-file-modes (file-name-directory file) #o700)
  (set-default-file-modes #o600)
  (condition-case nil
      (while t
        (let* ((line (read-string ""))
               (record (json-parse-string line :object-type 'alist)))
          (unless (and (< (string-bytes line) 8192) (assoc 'phase record))
            (error "Invalid token receipt"))
          (let ((coding-system-for-write 'utf-8-unix))
            (write-region (concat line "\n") nil file t 'silent))
          (princ "written\n")))
    (end-of-file nil)
    (error (message "Token receipt writer failed") (kill-emacs 1))))
