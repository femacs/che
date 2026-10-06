;;; che-file-search-worker.el --- Native bounded file search -*- lexical-binding: t; -*-

(require 'json)
(let ((root (file-name-directory load-file-name)))
  (add-to-list 'load-path root)
  (add-to-list 'load-path (expand-file-name "../core/" root)))
(require 'che-files)

(defun che-file-search-worker-main ()
  "Read one bounded JSON request and print one result packet."
  (condition-case err
      (let* ((input (with-temp-buffer
                      (set-buffer-multibyte nil)
                      (insert-file-contents-literally "/dev/stdin")
                      (decode-coding-string (buffer-string) 'utf-8-unix t)))
             (_ (unless (<= (string-bytes input) 16384) (error "Search input exceeds bound")))
             (request (json-parse-string input :object-type 'alist :array-type 'list
                                         :null-object nil :false-object nil))
             (directory (alist-get 'directory request))
             (che-files-allowed-directories
              (list (if (equal (alist-get 'operation request) "grep")
                        (file-name-directory directory) directory)))
             (case-fold-search (alist-get 'caseFold request))
             (che-files-max-size (alist-get 'maxFileBytes request))
             (che-files-search-max-entries (alist-get 'maxEntries request))
             (che-files-search-max-bytes (alist-get 'maxBytes request))
             (che-files-search-max-matches (alist-get 'maxMatches request))
             (che-files-search-ignored-directory-names (alist-get 'ignored request))
             (che-files-deny-patterns (alist-get 'denied request)))
        (dolist (limit (list che-files-max-size che-files-search-max-entries
                             che-files-search-max-bytes che-files-search-max-matches))
          (unless (and (integerp limit) (> limit 0)) (error "Invalid search limit")))
        (let ((result (if (equal (alist-get 'operation request) "grep")
                          (che-files-grep (alist-get 'pattern request) directory
                                          (alist-get 'contextLines request))
                        (che-files-find directory (alist-get 'pattern request)
                                        (alist-get 'filePattern request)
                                        (alist-get 'includeIgnored request)))))
          (setf (plist-get result :matches) (vconcat (plist-get result :matches))
                (plist-get result :ignored-directory-names)
                (vconcat (plist-get result :ignored-directory-names))
                (plist-get result :truncated)
                (if (plist-get result :truncated) t :json-false))
          (princ (json-encode `((status . "ok") (result . ,result)))))
        (kill-emacs 0))
    (error (princ (json-encode `((status . "error") (error . ,(error-message-string err)))))
           (kill-emacs 1))))

(when (member "--che-file-search-worker" command-line-args)
  (che-file-search-worker-main))
(provide 'che-file-search-worker)
