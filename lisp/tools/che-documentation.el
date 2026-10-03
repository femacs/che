;;; che-documentation.el --- Owned anonymous document reads -*- lexical-binding: t; -*-

(require 'cl-lib)
(require 'json)

(defconst che-documentation-worker-file
  (expand-file-name "che-documentation-worker.el"
                    (file-name-directory (or load-file-name buffer-file-name))))

(defun che-documentation--validate (url limit)
  "Validate anonymous URL and bounded text LIMIT before transport."
  (unless (and (stringp url) (<= (length url) 2048)
               (not (string-match-p "\0" url))
               (string-match-p "\\`https://[a-zA-Z0-9-]+\\(?:\\.[a-zA-Z0-9-]+\\)*\\.[a-zA-Z][a-zA-Z]+/[^?#[:space:]]*\\'" url)
               (integerp limit) (<= 1 limit 50000))
    (error "Invalid anonymous documentation request")))

(defun che-documentation-read-async (argv success failure)
  "Read ARGV in one owned child; never wait or render in the parent."
  (let ((url (car argv)) (limit (or (cadr argv) 20000))
        process stderr timer done chunks (bytes 0))
    (cl-labels
        ((finish (value reason)
           (unless done
             (setq done t)
             (when (timerp timer) (cancel-timer timer))
             (when (and (processp process) (process-live-p process)) (delete-process process))
             (when (and (processp stderr) (process-live-p stderr)) (delete-process stderr))
             (setq chunks nil)
             (if value (funcall success value) (funcall failure reason))))
         (settle (exit-code)
           (condition-case nil
               (let* ((row (json-parse-string (apply #'concat (nreverse chunks))
                                              :object-type 'alist))
                      (status (alist-get 'status row)))
                 (when (and (equal status "refused")
                            (equal (alist-get 'reason row) "http-status"))
                   (let ((code (alist-get 'httpStatus row)) (redirect (alist-get 'redirectUrl row)))
                     (unless (and (integerp code) (<= 100 code 599) (/= code 200)
                                  (equal (sort (mapcar #'car row) #'string-lessp)
                                         (if redirect '(httpStatus reason redirectUrl status)
                                           '(httpStatus reason status))))
                       (error "Invalid HTTP refusal"))
                     (when redirect
                       (unless (<= 300 code 399) (error "Invalid redirect status"))
                       (che-documentation--validate redirect 20000))
                     (finish nil
                             (concat (format "Anonymous documentation HTTP %d; not an authorization refusal. No redirect followed." code)
                                     (if redirect
                                         (format " Location candidate (untrusted): %s; a new request requires fresh adjudication." redirect)
                                       " No eligible Location candidate.")))))
                 (when (and (equal status "refused") (= (length row) 2)
                            (member (alist-get 'reason row)
                                    '("transport-unavailable" "invalid-headers"
                                      "invalid-address" "authentication-refused" "response-limit"
                                      "compressed-response" "unsupported-encoding" "unclassified")))
                   (finish nil (format "Anonymous documentation refused [%s]"
                                       (alist-get 'reason row))))
                 (unless (and (zerop exit-code) (equal status "ok") (= (length row) 3)
                              (equal url (alist-get 'url row))
                              (stringp (alist-get 'content row))
                              (<= (length (alist-get 'content row)) limit)
                              (equal (sort (mapcar #'car row) #'string-lessp)
                                     '(content status url)))
                   (error "Worker result refused"))
                 (finish (list (cons 'url url) (cons 'content (alist-get 'content row))) nil))
             (error (finish nil "Anonymous documentation worker refused or returned invalid data")))))
      (condition-case nil
          (progn
            (unless (and (listp argv) (<= 1 (length argv) 2))
              (error "Invalid worker arguments"))
            (che-documentation--validate url limit)
            (setq stderr (make-pipe-process :name "che-documentation-stderr"
                                             :noquery t :filter #'ignore))
            (setq process
                  (make-process
                   :name "che-documentation" :noquery t :connection-type 'pipe
                   :coding 'utf-8-unix :stderr stderr
                   :command (list (expand-file-name invocation-name invocation-directory)
                                  "-Q" "--batch" "-l" che-documentation-worker-file
                                  "--che-documentation-worker" url (number-to-string limit))
                   :filter (lambda (_process chunk)
                             (unless done
                               (cl-incf bytes (string-bytes chunk))
                               (if (> bytes (* 1024 1024))
                                   (finish nil "Anonymous documentation output exceeds bound")
                                 (push chunk chunks))))
                   :sentinel (lambda (worker _event)
                               (when (and (not done) (memq (process-status worker) '(exit signal)))
                                 (settle (process-exit-status worker))))))
            (unless done
              (setq timer (run-at-time 20 nil
                                      (lambda () (finish nil "Anonymous documentation timed out"))))))
        (error (finish nil "Anonymous documentation request could not start")))
      (list :cancel (lambda ()
                      (unless done
                        (setq done t chunks nil)
                        (when (timerp timer) (cancel-timer timer))
                        (when (and (processp process) (process-live-p process)) (delete-process process))
                        (when (and (processp stderr) (process-live-p stderr)) (delete-process stderr))))))))

(provide 'che-documentation)
;;; che-documentation.el ends here
