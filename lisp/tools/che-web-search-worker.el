;;; che-web-search-worker.el --- Search extraction in owned child -*- lexical-binding: t; -*-

(require 'cl-lib)
(require 'json)
(require 'seq)
(require 'url-util)

(defun che-web-search-worker--text (value max-chars)
  "Bound a provider VALUE to MAX-CHARS without evaluating it."
  (if (stringp value) (substring value 0 (min max-chars (length value))) ""))

(defun che-web-search-worker--url (engine query limit site key &optional kind)
  "Build one fixed-provider URL for validated arguments."
  (let ((q (url-hexify-string
            (cond (site (concat query " site:" site))
                  ((equal kind "issues") (concat query " is:issue"))
                  ((equal kind "prs") (concat query " is:pr"))
                  (t query)))))
    (pcase engine
      ("github" (format "https://api.github.com/search/%s?q=%s&per_page=%d"
                        (if (member kind '("issues" "prs")) "issues" "repositories")
                        q limit))
      ("stackoverflow" (format "https://api.stackexchange.com/2.3/search/advanced?site=stackoverflow&sort=relevance&filter=withbody&pagesize=%d&q=%s" limit q))
      ((or "google" "baidu")
       (unless (and (stringp key) (> (length key) 0)) (error "Missing search credential"))
       (format "https://serpapi.com/search.json?engine=%s&q=%s&%s=%d&api_key=%s"
               engine q (if (equal engine "baidu") "rn" "num") limit
               (url-hexify-string key)))
      (_ (error "Unknown search engine")))))

(defun che-web-search-worker--fetch (url)
  "Fetch URL only inside the child, with bounded curl transport."
  (unless (executable-find "curl") (error "Search transport unavailable"))
  (with-temp-buffer
    (insert (format "url = %s\n" (json-encode-string url)))
    (let ((status (call-process-region
                   (point-min) (point-max) "curl" t t nil
                   "--disable" "--config" "-" "--silent" "--fail" "--compressed"
                   "--max-time" "20" "--max-filesize" "1048576"
                   "--proto" "=https" "--proxy" "" "--user-agent" "che-web-search/1")))
      (unless (and (eq status 0) (<= (buffer-size) 1048576))
        (error "Search provider transport failed"))
      (json-parse-string (buffer-string) :object-type 'alist :array-type 'list
                         :null-object nil :false-object :json-false))))

(defun che-web-search-worker--extract (engine data limit)
  "Extract bounded common results from provider DATA."
  (when (or (alist-get 'error data) (alist-get 'error_id data)
            (alist-get 'message data))
    (error "Search provider rejected request"))
  (let* ((items (if (member engine '("google" "baidu"))
                    (alist-get 'organic_results data) (alist-get 'items data)))
         (rank 0) results)
    (unless (and (listp items)
                 (assq (if (member engine '("google" "baidu"))
                           'organic_results 'items) data))
      (error "Invalid search result collection"))
    (dolist (item (seq-take items limit))
      (let ((url (or (alist-get 'html_url item) (alist-get 'link item)))
            (title (or (alist-get 'full_name item) (alist-get 'title item))))
        (unless (and (stringp url) (<= (length url) 4096)
                     (string-match-p "\\`https?://[^[:space:]]+\\'" url)
                     (stringp title))
          (error "Invalid search result"))
        (push `((rank . ,(cl-incf rank))
                (title . ,(che-web-search-worker--text title 256))
                (url . ,url)
                (snippet . ,(che-web-search-worker--text
                             (or (alist-get 'description item)
                                 (alist-get 'snippet item)
                                 (alist-get 'body item)) 800))) results)))
    (append `((results . ,(vconcat (nreverse results))))
            (cl-loop for field in '(has_more quota_remaining backoff total_count incomplete_results)
                     when (assq field data) collect (assq field data)))))

(defun che-web-search-worker-run (request)
  "Run one validated REQUEST and return content-free provider errors."
  (let* ((engine (alist-get 'engine request)) (query (alist-get 'query request))
         (limit (alist-get 'limit request)) (site (alist-get 'site request))
         (key (alist-get 'key request))
         (kind (or (alist-get 'kind request)
                   (and (equal engine "github") "repositories"))))
    (unless (and (member engine '("google" "baidu" "github" "stackoverflow"))
                 (stringp query) (<= 1 (length query) 1024)
                 (integerp limit) (<= 1 limit 10)
                 (if (equal engine "github")
                     (member kind '("repositories" "issues" "prs"))
                   (null kind))
                 (or (null site)
                     (and (member engine '("google" "baidu")) (stringp site)
                          (<= (length site) 253)
                          (string-match-p "\\`[A-Za-z0-9-]+\\(?:\\.[A-Za-z0-9-]+\\)+\\'" site))))
      (error "Invalid search request"))
    (let ((data (che-web-search-worker--fetch
                 (che-web-search-worker--url engine query limit site key kind))))
      (append `((engine . ,engine) (query . ,query) (site . ,site) (kind . ,kind)
                (source . ,(pcase engine
                            ("github" "api.github.com")
                            ("stackoverflow" "api.stackexchange.com")
                            (_ "serpapi.com")))
                (retrievedAt . ,(format-time-string "%FT%TZ" nil t)))
              (che-web-search-worker--extract engine data limit)))))

(provide 'che-web-search-worker)

(when (member "--che-web-search-worker" command-line-args-left)
  (let ((row (condition-case nil
                 (let ((input (with-temp-buffer
                                (insert-file-contents-literally "/dev/stdin")
                                (unless (<= (buffer-size) 16384) (error "Search input exceeds bound"))
                                (buffer-string))))
                   `((status . "ok")
                     (result . ,(che-web-search-worker-run
                                 (json-parse-string input :object-type 'alist
                                                    :null-object nil
                                                    :false-object :json-false)))))
               (error '((status . "error") (reason . "Search request failed"))))))
    (princ (json-encode row))
    (kill-emacs (if (equal (alist-get 'status row) "ok") 0 1))))
;;; che-web-search-worker.el ends here
