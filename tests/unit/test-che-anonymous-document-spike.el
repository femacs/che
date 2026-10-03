;;; test-che-anonymous-document-spike.el --- Anonymous transport probe -*- lexical-binding: t; -*-

(require 'ert)
(require 'cl-lib)
(require 'rx)
(load (expand-file-name "../spike/20261003-anonymous-document-reader.el"
                        (file-name-directory (or load-file-name buffer-file-name))) nil t)

(ert-deftest che-anonymous-document-spike-refuses-unbounded-address-forms ()
  "Reject unsupported request forms before transport starts."
  (let ((requests 0))
    (cl-letf (((symbol-function 'url-retrieve-synchronously)
               (lambda (&rest _) (cl-incf requests))))
      (dolist (url '("http://example.invalid/manual"
                     "https://user:secret@example.invalid/manual"
                     "https://example.invalid/manual?payload=value"
                     "file:///private/fixture"))
        (should-error (che-spike-document-read url))))
    (should (zerop requests))))

(ert-deftest che-anonymous-document-spike-isolates-authentication-and-response ()
  "Native child policy excludes credentials, cookies, redirects and headers."
  (let ((process-environment (copy-sequence process-environment))
        (filter-before (symbol-function 'url-http-generic-filter)) result)
    (setenv "HTTPS_PROXY" "http://private-proxy.invalid")
    (cl-letf (((symbol-function 'url-retrieve-synchronously)
               (lambda (_url silent inhibit timeout)
                 (should silent) (should inhibit) (should (= timeout 15))
                 (should-not url-request-data)
                 (should-not url-cookie-storage)
                 (should-not url-cookie-secure-storage)
                 (should-not url-proxy-services)
                 (should-not auth-sources)
                 (should-not (getenv "HTTPS_PROXY"))
                 (should (eq url-privacy-level 'paranoid))
                 (should (= url-max-redirections 0))
                 (should (equal "" (url-cookie-generate-header-lines "example.invalid" "/manual" t)))
                 (should-error (url-http-handle-authentication nil))
                 (let ((buffer (generate-new-buffer " *anonymous-document-fixture*")))
                   (with-current-buffer buffer
                     (setq-local url-http-response-status 200)
                     (insert "HTTP/1.1 200 OK\r\nSet-Cookie: private-fixture\r\n\r\n")
                     (insert "<html><body><p>Public documentation</p></body></html>"))
                   buffer))))
      (setq result (che-spike-document-read "https://example.invalid/manual")))
    (should (equal "ok" (alist-get 'status result)))
    (should (string-match-p "Public documentation" (alist-get 'content result)))
    (should-not (string-match-p (rx (or "Set-Cookie" "private-fixture")) (alist-get 'content result)))
    (should (eq filter-before (symbol-function 'url-http-generic-filter)))))

(provide 'test-che-anonymous-document-spike)
;;; test-che-anonymous-document-spike.el ends here
