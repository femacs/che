;;; che-web-search.el --- Bounded asynchronous search -*- lexical-binding: t; -*-

(require 'cl-lib)
(require 'json)
(require 'auth-source)

(defvar che-web-search--cache (make-hash-table :test 'equal))
(defvar che-web-search--backoff (make-hash-table :test 'equal))

(defconst che-web-search-worker-file
  (expand-file-name "che-web-search-worker.el"
                    (file-name-directory (or load-file-name buffer-file-name))))

(defun che-web-search--key ()
  "Resolve the configured search-service credential without creating one."
  (let* ((entry (car (auth-source-search :host "serpapi.com" :user "apikey"
                                        :max 1 :require '(:secret) :create nil)))
         (secret (plist-get entry :secret)))
    (if (functionp secret) (funcall secret) secret)))

(defun che-web-search-async (argv success failure)
  "Search ARGV asynchronously and return an owned cancel handle."
  (let* ((engine (nth 0 argv)) (query (nth 1 argv))
        (limit (or (nth 2 argv) 5)) (site (nth 3 argv))
        (kind (or (nth 4 argv) (and (equal (nth 0 argv) "github") "repositories")))
        process stderr timer done chunks cache-key
        (backoff-key (if (member engine '("stackoverflow" "stackexchange"))
                         "stackexchange" engine)) (bytes 0))
    (cl-labels
        ((retire ()
           (when (timerp timer) (cancel-timer timer))
           (when (and (processp process) (process-live-p process)) (delete-process process))
           (when (and (processp stderr) (process-live-p stderr)) (delete-process stderr))
           (setq chunks nil))
         (finish (value reason)
           (unless done
             (setq done t)
             (retire)
             (if value (funcall success value) (funcall failure reason))))
         (settle (worker)
           (condition-case nil
               (let* ((row (json-parse-string (apply #'concat (nreverse chunks))
                                              :object-type 'alist))
                      (result (alist-get 'result row)))
                 (unless (and (eq (process-exit-status worker) 0)
                              (equal (alist-get 'status row) "ok")
                              (equal engine (alist-get 'engine result))
                              (equal query (alist-get 'query result))
                              (equal kind (let ((value (alist-get 'kind result)))
                                            (if (eq value :null) nil value)))
                              (vectorp (alist-get 'results result))
                              (<= (length (alist-get 'results result)) limit))
                   (error "Invalid worker search output"))
                 (when-let* ((backoff (alist-get 'backoff result)))
                   (unless (and (integerp backoff) (<= 0 backoff 86400))
                     (error "Invalid provider backoff"))
                   (puthash backoff-key (+ (float-time) backoff) che-web-search--backoff))
                 (when (>= (hash-table-count che-web-search--cache) 32)
                   (clrhash che-web-search--cache))
                 (puthash cache-key (cons (+ (float-time) 60) (copy-tree result t))
                          che-web-search--cache)
                 (finish result nil))
             (error (finish nil "Search provider failed; no automatic retry")))))
      (condition-case nil
          (progn
            (unless (and (listp argv) (<= 2 (length argv) 5)
                         (member engine '("github" "stackoverflow" "stackexchange" "google" "baidu" "bing" "npm"))
                         (stringp query) (<= 1 (length query) 1024)
                         (integerp limit) (<= 1 limit 10)
                         (if (equal engine "github")
                             (member kind '("repositories" "issues" "prs"))
                           (null kind))
                         (if (equal engine "stackexchange")
                             (member site '("stackoverflow" "softwareengineering" "codereview"
                                            "ux" "graphicdesign" "superuser" "serverfault"))
                           (or (null site)
                             (and (member engine '("google" "baidu" "bing"))
                                  (stringp site) (<= (length site) 253)
                                  (string-match-p "\\`[A-Za-z0-9-]+\\(?:\\.[A-Za-z0-9-]+\\)+\\'" site)))))
              (error "Invalid search arguments"))
            (let* ((key (and (member engine '("google" "baidu" "bing")) (che-web-search--key)))
                   (input (json-encode `((engine . ,engine) (query . ,query)
                                         (limit . ,limit) (site . ,site) (kind . ,kind) (key . ,key)))))
              (when (and (member engine '("google" "baidu" "bing"))
                         (not (and (stringp key) (< 0 (length key) 8192))))
                (error "Missing configured search key"))
              (unless (<= (string-bytes input) 16384) (error "Search input exceeds bound"))
              (setq cache-key (list engine query limit site kind
                                    (and key (secure-hash 'sha256 key))))
              (let ((cached (gethash cache-key che-web-search--cache)))
                (cond ((and cached (> (car cached) (float-time)))
                       (finish (copy-tree (cdr cached) t) nil))
                      ((> (gethash backoff-key che-web-search--backoff 0) (float-time))
                       (finish nil "Search provider backoff is active; retry later"))))
              (unless done
              (setq stderr (make-pipe-process :name "che-search-stderr" :noquery t :filter #'ignore))
              (setq process
                    (make-process
                     :name "che-web-search" :noquery t :connection-type 'pipe
                     :coding 'utf-8-unix :stderr stderr
                     :command (list (expand-file-name invocation-name invocation-directory)
                                    "-Q" "--batch" "-l" che-web-search-worker-file
                                    "--che-web-search-worker")
                     :filter (lambda (_worker chunk)
                               (unless done
                                 (cl-incf bytes (string-bytes chunk))
                                 (if (> bytes 131072) (finish nil "Search output exceeds bound")
                                   (push chunk chunks))))
                     :sentinel (lambda (worker _event)
                                 (when (and (not done)
                                            (memq (process-status worker) '(exit signal)))
                                   (settle worker)))))
              (process-send-string process input)
              (process-send-eof process)
              (unless done
                (setq timer (run-at-time 25 nil
                                         (lambda () (finish nil "Search timed out"))))))))
        (error (finish nil "Invalid search arguments or missing search-service credential")))
      (list :cancel (lambda () (unless done (setq done t) (retire)))))))

(provide 'che-web-search)
;;; che-web-search.el ends here
