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

(defvar che-tools-web--search-providers (make-hash-table :test 'equal)
  "Registry of pluggable search provider specs keyed by provider name.")

(defun che-tools-web-register-search-provider (name spec)
  "Register pluggable web search provider NAME with plist SPEC.
SPEC keys: :endpoint (format URL with %s) :parser (fn body limit -> string)."
  (puthash (downcase (format "%s" name)) spec che-tools-web--search-providers)
  spec)

(defun che-tools-web-list-search-providers ()
  "Return sorted list of registered search provider names."
  (let ((names nil))
    (maphash (lambda (k _v) (push k names)) che-tools-web--search-providers)
    (sort names #'string<)))

(defun che-tools-web--decode-entities (s)
  "Decode common HTML entities in S."
  (setq s (string-replace "&amp;" "&" s))
  (setq s (string-replace "&lt;" "<" s))
  (setq s (string-replace "&gt;" ">" s))
  (setq s (string-replace "&quot;" "\"" s))
  (setq s (string-replace "&#39;" "'" s))
  (string-replace "&nbsp;" " " s))

(defun che-tools-web--html-to-markdown (html)
  "Convert HTML to structured Markdown (headings, links, lists, code)."
  (let ((s (or html "")))
    (setq s (replace-regexp-in-string "<script[^>]*>\\(?:.\\|\n\\)*?</script>" " " s))
    (setq s (replace-regexp-in-string "<style[^>]*>\\(?:.\\|\n\\)*?</style>" " " s))
    (setq s (replace-regexp-in-string "<nav[^>]*>\\(?:.\\|\n\\)*?</nav>" " " s))
    (setq s (replace-regexp-in-string "<footer[^>]*>\\(?:.\\|\n\\)*?</footer>" " " s))
    ;; Code blocks <pre><code>...</code></pre>
    (setq s (replace-regexp-in-string
             "<pre[^>]*>\\s-*<code[^>]*>\\(\\(?:.\\|\n\\)*?\\)</code>\\s-*</pre>"
             "\n```\n\\1\n```\n" s))
    (setq s (replace-regexp-in-string "<code[^>]*>\\([^<]*\\)</code>" "`\\1`" s))
    ;; Headings
    (setq s (replace-regexp-in-string "<h1[^>]*>\\([^<]*\\)</h1>" "\n# \\1\n" s))
    (setq s (replace-regexp-in-string "<h2[^>]*>\\([^<]*\\)</h2>" "\n## \\1\n" s))
    (setq s (replace-regexp-in-string "<h3[^>]*>\\([^<]*\\)</h3>" "\n### \\1\n" s))
    ;; Links
    (setq s (replace-regexp-in-string
             "<a[^>]*href=[\"']\\([^\"']+\\)[\"'][^>]*>\\([^<]*\\)</a>"
             "[\\2](\\1)" s))
    ;; List items & breaks
    (setq s (replace-regexp-in-string "<li[^>]*>" "\n- " s))
    (setq s (replace-regexp-in-string "<\\(br\\|/p\\|/div\\|/li\\|/h[1-6]\\|/tr\\)[^>]*>" "\n" s))
    (setq s (replace-regexp-in-string "<[^>]+>" "" s))
    (setq s (che-tools-web--decode-entities s))
    (setq s (replace-regexp-in-string "[ \t]+" " " s))
    (setq s (replace-regexp-in-string "\n[ \t\n]+" "\n\n" s))
    (string-trim s)))

(defun che-tools-web--html-to-text (html)
  "Convert HTML to cleaned Markdown text."
  (che-tools-web--html-to-markdown html))

(defun che-tools-web--parse-json-results (body limit)
  "Format JSON search API BODY (array or `{results:[...]}') up to LIMIT chars."
  (let ((parsed (condition-case nil (che-host-json-decode body) (error nil))))
    (if (not (listp parsed))
        (che-tools-web--html-to-markdown body)
      (let* ((raw-items (or (che-types-alist-get parsed 'results)
                            (che-types-alist-get parsed 'items)
                            parsed))
             (items (if (vectorp raw-items) (append raw-items nil) raw-items))
             (lines nil))
        (dolist (it items)
          (when (listp it)
            (let ((title (or (che-types-alist-get it 'title) ""))
                  (url (or (che-types-alist-get it 'url) ""))
                  (snip (or (che-types-alist-get it 'snippet)
                            (che-types-alist-get it 'content) "")))
              (push (format "- [%s](%s)%s"
                            title url
                            (if (string-empty-p snip) "" (concat "\n  " snip)))
                    lines))))
        (let ((txt (if lines (string-join (nreverse lines) "\n")
                     (che-tools-web--html-to-markdown body))))
          (if (> (length txt) limit) (substring txt 0 limit) txt))))))

(defun che-tools-web--register-default-providers ()
  "Register built-in `html' and `json' search providers."
  (che-tools-web-register-search-provider
   "html"
   (list :endpoint che-tools-web-search-endpoint
         :parser (lambda (body limit)
                   (let ((clean (che-tools-web--html-to-markdown body)))
                     (if (> (length clean) limit) (substring clean 0 limit) clean)))))
  (che-tools-web-register-search-provider
   "json"
   (list :endpoint che-tools-web-search-endpoint
         :parser #'che-tools-web--parse-json-results)))

(che-tools-web--register-default-providers)

(defconst che-tools-web-max-bytes (* 2 1024 1024)
  "Maximum response body bytes accepted by `web_fetch' (2 MiB).")

(defun che-tools-web--binary-content-type-p (ctype)
  "Return non-nil when Content-Type header CTYPE denotes binary payloads."
  (when (and (stringp ctype) (not (string-empty-p ctype)))
    (let ((norm (downcase (car (split-string ctype ";")))))
      (or (string-prefix-p "image/" (string-trim norm))
          (string-prefix-p "video/" (string-trim norm))
          (string-prefix-p "audio/" (string-trim norm))
          (member (string-trim norm)
                  '("application/octet-stream"
                    "application/zip"
                    "application/gzip"
                    "application/x-gzip"
                    "application/pdf"
                    "application/wasm"))))))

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
            (total-bytes 0)
            (capped nil)
            (finished nil)
            (req-handle nil))
        (setq req-handle
              (funcall
               fetcher
               (list :url url :method "GET"
                     :headers '(("User-Agent" . "che-agent/0.1")
                                ("Accept" . "text/markdown, text/html, application/json, */*"))
                     :first-byte-timeout 20
                     :idle-timeout 15)
               (lambda (st hdrs)
                 (setq status-code st)
                 (let ((ctype (and (listp hdrs) (cdr (assoc "content-type" hdrs)))))
                   (when (and (not finished)
                              (che-tools-web--binary-content-type-p ctype))
                     (setq finished t)
                     (when (and req-handle (plist-get req-handle :cancel))
                       (ignore-errors (funcall (plist-get req-handle :cancel))))
                     (funcall done-fn
                              (che-tool-result-create
                               :call-id call-id :name "web_fetch" :ok nil
                               :content (format "Refused binary Content-Type (%s) from %s"
                                                ctype url))))))
               (lambda (c)
                 (unless (or finished capped)
                   (let ((cb (string-bytes c)))
                     (if (<= (+ total-bytes cb) che-tools-web-max-bytes)
                         (progn
                           (setq total-bytes (+ total-bytes cb))
                           (push c chunks))
                       (let* ((remain (max 0 (- che-tools-web-max-bytes total-bytes)))
                              (piece (if (> remain 0)
                                         (substring c 0 (min (length c) remain))
                                       "")))
                         (when (> (length piece) 0)
                           (push piece chunks))
                         (setq total-bytes che-tools-web-max-bytes
                               capped t
                               finished t)
                         (when (and req-handle (plist-get req-handle :cancel))
                           (ignore-errors (funcall (plist-get req-handle :cancel))))
                         (let* ((body (apply #'concat (nreverse chunks)))
                                (out (if raw-mode body (che-tools-web--html-to-text body))))
                           (funcall done-fn
                                    (che-tool-result-create
                                     :call-id call-id :name "web_fetch"
                                     :ok (or (null status-code) (< status-code 400))
                                     :truncated-p t
                                     :content (format "HTTP %s (%s)\n\n%s\n\n[truncated at 2MB]"
                                                      (or status-code 200) url out)))))))))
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
                                              url (or (plist-get err :message) err))))))))))))

(defun che-tools-web--extract-links-or-text (body limit)
  "Extract clean search summary snippets from HTML or JSON BODY up to LIMIT."
  (let ((clean (che-tools-web--html-to-text body)))
    (if (> (length clean) limit)
        (substring clean 0 limit)
      clean)))

(defun che-tools-web-search (call-id args ctx-plist done-fn)
  "Execute async `web_search' via pluggable provider registry."
  (let* ((query (or (che-types-alist-get args 'query) ""))
         (limit (max 1 (min 15 (or (che-types-alist-get args 'limit) 5))))
         (prov-name (downcase (or (che-types-alist-get args 'provider)
                                  (plist-get ctx-plist :web-search-provider)
                                  "html")))
         (prov (or (gethash prov-name che-tools-web--search-providers)
                   (gethash "html" che-tools-web--search-providers)))
         (endpoint (or (che-types-alist-get args 'endpoint)
                       (plist-get ctx-plist :web-search-endpoint)
                       (plist-get prov :endpoint)
                       che-tools-web-search-endpoint))
         (parser (or (plist-get prov :parser) #'che-tools-web--extract-links-or-text))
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
                    (out (funcall parser body (* limit 1200))))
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
