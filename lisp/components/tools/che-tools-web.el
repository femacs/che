;;; che-tools-web.el --- Asynchronous web_fetch and web_search tools -*- lexical-binding: t; -*-

;;; Commentary:
;; Provides full-async `web_fetch' and `web_search' backed by
;; `che-host-http-stream' with HTML-to-text sanitization and spill safety.

;;; Code:

(require 'cl-lib)
(require 'che-host)
(require 'che-types)

(defvar che-tools-web-search-endpoint
  "https://html.duckduckgo.com/html/?q=%s"
  "Format URL used by `web_search' when no custom endpoint is supplied.")

(defun che-tools-web--html-to-text (html)
  "Strip scripts/styles/tags and decode common entities from HTML."
  (let ((s (or html "")))
    (setq s (replace-regexp-in-string "<script[^>]*>\\(?:.\\|\n\\)*?</script>" " " s))
    (setq s (replace-regexp-in-string "<style[^>]*>\\(?:.\\|\n\\)*?</style>" " " s))
    (setq s (replace-regexp-in-string "<\\(br\\|/p\\|/div\\|/li\\|/h[1-6]\\|/tr\\)[^>]*>" "\n" s))
    (setq s (replace-regexp-in-string "<[^>]+>" "" s))
    (setq s (string-replace "&amp;" "&" s))
    (setq s (string-replace "&lt;" "<" s))
    (setq s (string-replace "&gt;" ">" s))
    (setq s (string-replace "&quot;" "\"" s))
    (setq s (string-replace "&#39;" "'" s))
    (setq s (string-replace "&nbsp;" " " s))
    (setq s (replace-regexp-in-string "[ \t]+" " " s))
    (setq s (replace-regexp-in-string "\n[ \t\n]+" "\n\n" s))
    (string-trim s)))

(defun che-tools-web-fetch (call-id args ctx-plist done-fn)
  "Execute async `web_fetch' for CALL-ID with ARGS and CTX-PLIST."
  (let* ((url (or (che-types-alist-get args 'url) ""))
         (raw-mode (eq (che-types-alist-get args 'raw) t))
         (fetcher (or (plist-get ctx-plist :http-stream-fn) #'che-host-http-stream)))
    (if (not (string-match-p "\\`https?://" url))
        (progn
          (funcall done-fn
                   (che-tool-result-create
                    :call-id call-id :name "web_fetch" :ok nil
                    :content (format "web_fetch requires http(s) URL, got: %s" url)))
          (list :cancel #'ignore))
      (let ((status-code nil)
            (chunks nil)
            (finished nil))
        (funcall
         fetcher
         (list :url url :method "GET"
               :headers '(("User-Agent" . "che-agent/0.1")
                          ("Accept" . "text/markdown, text/html, application/json, */*"))
               :first-byte-timeout 20
               :idle-timeout 15)
         (lambda (st _hdrs) (setq status-code st))
         (lambda (c) (push c chunks))
         (lambda ()
           (unless finished
             (setq finished t)
             (let* ((body (apply #'concat (nreverse chunks)))
                    (out (if raw-mode body (che-tools-web--html-to-text body))))
               (funcall done-fn
                        (che-tool-result-create
                         :call-id call-id :name "web_fetch"
                         :ok (or (null status-code) (< status-code 400))
                         :content (format "HTTP %s (%s)\n\n%s"
                                          (or status-code 200) url out))))))
         (lambda (err)
           (unless finished
             (setq finished t)
             (funcall done-fn
                      (che-tool-result-create
                       :call-id call-id :name "web_fetch" :ok nil
                       :content (format "web_fetch error (%s): %s"
                                        url (or (plist-get err :message) err)))))))))))

(defun che-tools-web--extract-links-or-text (body limit)
  "Extract clean search summary snippets from HTML or JSON BODY up to LIMIT."
  (let ((clean (che-tools-web--html-to-text body)))
    (if (> (length clean) limit)
        (substring clean 0 limit)
      clean)))

(defun che-tools-web-search (call-id args ctx-plist done-fn)
  "Execute async `web_search' for CALL-ID with ARGS and CTX-PLIST."
  (let* ((query (or (che-types-alist-get args 'query) ""))
         (limit (max 1 (min 15 (or (che-types-alist-get args 'limit) 5))))
         (endpoint (or (che-types-alist-get args 'endpoint)
                       (plist-get ctx-plist :web-search-endpoint)
                       che-tools-web-search-endpoint))
         (fetcher (or (plist-get ctx-plist :http-stream-fn) #'che-host-http-stream)))
    (if (string-empty-p (string-trim query))
        (progn
          (funcall done-fn
                   (che-tool-result-create
                    :call-id call-id :name "web_search" :ok nil
                    :content "web_search requires non-empty `query'"))
          (list :cancel #'ignore))
      (let ((url (format endpoint (url-hexify-string query)))
            (status-code nil)
            (chunks nil)
            (finished nil))
        (funcall
         fetcher
         (list :url url :method "GET"
               :headers '(("User-Agent" . "che-agent/0.1")
                          ("Accept" . "application/json, text/html"))
               :first-byte-timeout 20
               :idle-timeout 15)
         (lambda (st _hdrs) (setq status-code st))
         (lambda (c) (push c chunks))
         (lambda ()
           (unless finished
             (setq finished t)
             (let* ((body (apply #'concat (nreverse chunks)))
                    (out (che-tools-web--extract-links-or-text body (* limit 1200))))
               (funcall done-fn
                        (che-tool-result-create
                         :call-id call-id :name "web_search"
                         :ok (or (null status-code) (< status-code 400))
                         :content (format "Search results for `%s`:\n\n%s" query out))))))
         (lambda (err)
           (unless finished
             (setq finished t)
             (funcall done-fn
                      (che-tool-result-create
                       :call-id call-id :name "web_search" :ok nil
                       :content (format "web_search error: %s"
                                        (or (plist-get err :message) err)))))))))))

(provide 'che-tools-web)
;;; che-tools-web.el ends here
