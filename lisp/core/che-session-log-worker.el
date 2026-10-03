;;; che-session-log-worker.el --- Isolated transcript query -*- lexical-binding: t; -*-
(let ((root (expand-file-name ".." (file-name-directory (or load-file-name buffer-file-name)))))
  (dolist (path (directory-files root t "\\`[^.]"))
    (when (file-directory-p path) (add-to-list 'load-path path))))
(require 'che-session-log)

(when (member "--che-session-log-worker" command-line-args-left)
  (let ((row (condition-case nil
                 (let* ((request (read (with-temp-buffer
                                        (insert-file-contents-literally "/dev/stdin")
                                        (unless (<= (buffer-size) 16384) (error "Query input exceeds bound"))
                                        (buffer-string))))
                        (che-session-directory (plist-get request :directory))
                        (che-session-log-content-max-chars (plist-get request :excerpt))
                        (result (che-session-log-lookup (plist-get request :filters))))
                   `((status . "ok") (result . ,result)))
               (error '((status . "error") (reason . "Transcript query failed"))))))
    (princ (json-encode row))
    (kill-emacs (if (equal (alist-get 'status row) "ok") 0 1))))
(provide 'che-session-log-worker)
;;; che-session-log-worker.el ends here
