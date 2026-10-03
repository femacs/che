;;; che-documentation-worker.el --- Anonymous document worker -*- lexical-binding: t; -*-

(require 'cl-lib)
(require 'seq)
(require 'json)
(require 'url)
(require 'url-http)
(require 'url-expand)
(require 'shr)
(require 'gnutls)

(defvar url-http-response-status)

(defun che-documentation-worker--http-refusal (address code header-end)
  "Return closed HTTP CODE facts and at most one untrusted Location candidate."
  (let (redirect)
    (when (<= 300 code 399)
      (save-excursion
        (goto-char (point-min))
        (let ((case-fold-search t))
          (when (and (re-search-forward "^Location:[ \t]*\\([^\r\n]*\\)" header-end t)
                     (<= (- (match-end 1) (match-beginning 1)) 2048))
            (let* ((location (match-string-no-properties 1))
                   (candidate (condition-case nil (url-expand-file-name location address) (error nil))))
              (when (and (stringp candidate) (<= (length candidate) 2048)
                         (not (string-match-p "\0" candidate))
                         (string-match-p "\\`https://[a-zA-Z0-9-]+\\(?:\\.[a-zA-Z0-9-]+\\)*\\.[a-zA-Z][a-zA-Z]+/[^?#[:space:]]*\\'" candidate))
                (setq redirect candidate)))))))
    (append `((status . "refused") (reason . "http-status") (httpStatus . ,code))
            (and redirect (list (cons 'redirectUrl redirect))))))

(cl-defun che-documentation-worker-read (address &optional limit)
  "Read one anonymous HTTPS ADDRESS in this batch child only."
  (unless (and (stringp address) (<= (length address) 2048)
               (not (string-match-p "\0" address))
               (string-match-p "\\`https://[a-zA-Z0-9-]+\\(?:\\.[a-zA-Z0-9-]+\\)*\\.[a-zA-Z][a-zA-Z]+/[^?#[:space:]]*\\'" address))
    (error "Invalid anonymous document address"))
  (unless (and (gnutls-available-p)
               (integerp (or limit 20000)) (<= 1 (or limit 20000) 50000))
    (error "Invalid document worker limits or TLS backend"))
  (dolist (key '("HTTP_PROXY" "HTTPS_PROXY" "ALL_PROXY" "http_proxy" "https_proxy" "all_proxy"))
    (setenv key nil))
  (let ((url-cookie-file nil)
        (url-cookie-storage nil) (url-cookie-secure-storage nil)
        (url-proxy-services nil) (auth-sources nil)
        (url-privacy-level 'paranoid) (url-max-redirections 0)
        (url-request-method "GET") (url-request-data nil)
        (url-mime-encoding-string "identity")
        (url-request-extra-headers '(("Accept" . "text/html,text/plain")))
        (gnutls-verify-error t) (shr-inhibit-images t) (shr-use-fonts nil)
        source filter)
    (url-setup-privacy-info)
    (cl-letf (((symbol-function 'zlib-decompress-region)
               (lambda (&rest _) (error "Compressed document refused")))
              ((symbol-function 'url-http-handle-authentication)
               (lambda (&rest _) (error "Anonymous authentication refusal")))
              ((symbol-function 'url-cookie-generate-header-lines)
               (lambda (&rest _) "")))
      (setq filter
                  (lambda (process bytes)
                    (when (or (> (string-bytes bytes) (* 2 1024 1024))
                              (with-current-buffer (process-buffer process)
                                (> (+ (buffer-size) (string-bytes bytes))
                                   (* 2 1024 1024))))
                      (delete-process process)
                      (error "Document response exceeds bound"))))
      (advice-add 'url-http-generic-filter :before filter)
      (unwind-protect
          (progn
            (setq source (url-retrieve-synchronously address t t 15))
            (unless (buffer-live-p source) (error "Document unavailable"))
            (with-current-buffer source
              (when (> (buffer-size) (* 2 1024 1024))
                (error "Document response exceeds bound"))
              (unless (and (boundp 'url-http-response-status)
                           (integerp url-http-response-status) (<= 100 url-http-response-status 599))
                (error "Document status invalid"))
              (goto-char (point-min))
              (unless (re-search-forward "\r?\n\r?\n" nil t)
                (error "Document headers invalid"))
              (unless (= url-http-response-status 200)
                (cl-return-from che-documentation-worker-read
                  (che-documentation-worker--http-refusal address url-http-response-status (point))))
              (let ((body (decode-coding-string
                           (buffer-substring-no-properties (point) (point-max)) 'utf-8)))
                (when (seq-some (lambda (char) (> char #x10ffff)) body)
                  (error "Unsupported document encoding"))
                (with-temp-buffer
                  (insert body)
                  (shr-render-region (point-min) (point-max))
                  (let ((text (buffer-string)))
                    `((status . "ok") (url . ,address)
                      (content . ,(substring text 0 (min (or limit 20000) (length text))))))))))
        (when (buffer-live-p source) (kill-buffer source))
        (advice-remove 'url-http-generic-filter filter)))))

(provide 'che-documentation-worker)

(when (member "--che-documentation-worker" command-line-args-left)
  (let* ((address (cadr (member "--che-documentation-worker" command-line-args-left)))
         (result (condition-case err
                     (che-documentation-worker-read
                      address (string-to-number (or (caddr (member "--che-documentation-worker" command-line-args-left)) "20000")))
                   (error
                    (list (cons 'status "refused")
                          (cons 'reason
                                (or (cdr (assoc (error-message-string err)
                                                '(("Document unavailable" . "transport-unavailable")
                                                  ("Document headers invalid" . "invalid-headers")
                                                  ("Invalid anonymous document address" . "invalid-address")
                                                  ("Anonymous authentication refusal" . "authentication-refused")
                                                  ("Document response exceeds bound" . "response-limit")
                                                  ("Compressed document refused" . "compressed-response")
                                                  ("Unsupported document encoding" . "unsupported-encoding"))))
                                    "unclassified")))))))
    (princ (json-encode result))
    (kill-emacs (if (equal (alist-get 'status result) "ok") 0 1))))

;;; che-documentation-worker.el ends here
