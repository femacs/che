;;; test-che-documentation.el --- Anonymous reader settlement -*- lexical-binding: t; -*-

(require 'ert)
(require 'che-documentation)
(require 'che-tool-caller)
(require 'che-capability-packs)
(require 'che-documentation-worker)
(require 'che-approval-guard)

(defmacro che-doc-test--with-temp-dir (&rest body)
  "Run BODY in a private directory after owned worker cleanup."
  (declare (indent 0))
  `(let ((temp-dir (make-temp-file "che-documentation-fixture-" t)))
     (unwind-protect (progn ,@body)
       (delete-directory temp-dir t))))

(defun che-doc-test--await (predicate)
  "Await PREDICATE only in the batch harness."
  (let ((deadline (+ (float-time) 3)))
    (while (and (not (funcall predicate)) (< (float-time) deadline))
      (accept-process-output nil 0.01))
    (should (funcall predicate))))

(defun che-doc-test--script (path response)
  "Create one delayed RESPONSE fixture worker at PATH."
  (with-temp-file path
    (insert ";;; fixture.el --- Owned test child -*- lexical-binding: t; -*-\n")
    (prin1 `(progn (require 'json) (sleep-for 0.2)
                   (princ (json-encode ',response)) (kill-emacs 0)) (current-buffer))))

(ert-deftest che-documentation-parent-yields-and-validates-worker-identity ()
  (che-doc-test--with-temp-dir
    (let* ((che-documentation-worker-file (expand-file-name "worker.el" temp-dir))
           (ticks 0) (callbacks 0) value failed timer handle)
      (che-doc-test--script che-documentation-worker-file
                           '((status . "ok") (url . "https://docs.example.org/manual")
                             (content . "Public 文档")))
      (unwind-protect
          (progn
            (setq timer (run-at-time 0.01 0.01 (lambda () (cl-incf ticks))))
            (setq handle (che-documentation-read-async
                          '("https://docs.example.org/manual")
                          (lambda (row) (cl-incf callbacks) (setq value row))
                          (lambda (reason) (cl-incf callbacks) (setq failed reason))))
            (che-doc-test--await (lambda () (> callbacks 0)))
            (should (> ticks 5)) (should (= callbacks 1)) (should-not failed)
            (should (equal "Public 文档" (alist-get 'content value))))
        (when handle (funcall (plist-get handle :cancel)))
        (when (timerp timer) (cancel-timer timer))))))

(ert-deftest che-documentation-parent-refuses-wrong-url-and-preserves-foreign-worker ()
  (che-doc-test--with-temp-dir
    (let* ((che-documentation-worker-file (expand-file-name "worker.el" temp-dir))
           foreign handle failed success)
      (che-doc-test--script che-documentation-worker-file
                           '((status . "ok") (url . "https://foreign.example.org/manual") (content . "x")))
      (unwind-protect
          (progn
            (setq foreign (make-process :name "che-doc-foreign-fixture" :noquery t
                                        :command (list (expand-file-name invocation-name invocation-directory)
                                                       "-Q" "--batch" "--eval" "(sleep-for 5)")))
            (setq handle (che-documentation-read-async
                          '("https://docs.example.org/manual" 100)
                          (lambda (_) (setq success t)) (lambda (reason) (setq failed reason))))
            (che-doc-test--await (lambda () failed))
            (should-not success) (should (process-live-p foreign)))
        (when handle (funcall (plist-get handle :cancel)))
        (when (and (processp foreign) (process-live-p foreign)) (delete-process foreign))))))

(ert-deftest che-documentation-cancel-revokes-late-success ()
  (che-doc-test--with-temp-dir
    (let* ((che-documentation-worker-file (expand-file-name "worker.el" temp-dir))
           handle (callbacks 0))
      (che-doc-test--script che-documentation-worker-file
                           '((status . "ok") (url . "https://docs.example.org/manual") (content . "late")))
      (unwind-protect
          (progn
            (setq handle (che-documentation-read-async
                          '("https://docs.example.org/manual" 100)
                          (lambda (_) (cl-incf callbacks)) (lambda (_) (cl-incf callbacks))))
            (funcall (plist-get handle :cancel))
            (let ((until (+ (float-time) 0.35)))
              (while (< (float-time) until) (accept-process-output nil 0.01)))
            (should (zerop callbacks)))
        (when handle (funcall (plist-get handle :cancel)))))))

(ert-deftest che-documentation-worker-renders-utf8-and-strips-response-headers ()
  (cl-letf (((symbol-function 'url-retrieve-synchronously)
             (lambda (&rest _)
               (let ((buffer (generate-new-buffer " *doc-worker-response*")))
                 (with-current-buffer buffer
                   (set-buffer-multibyte nil)
                   (setq-local url-http-response-status 200)
                   (insert "HTTP/1.1 200 OK\r\nSet-Cookie: private-fixture\r\n\r\n")
                   (insert (encode-coding-string "<html><body>Café 中文</body></html>" 'utf-8)))
                 buffer))))
    (let ((row (che-documentation-worker-read "https://docs.example.org/manual" 100)))
      (should (string-match-p "Café 中文" (alist-get 'content row)))
      (should-not (string-match-p "private-fixture" (alist-get 'content row))))))

(ert-deftest che-documentation-bounds-refuse-before-worker-start ()
  (let ((starts 0) (failures 0))
    (cl-letf (((symbol-function 'make-process) (lambda (&rest _) (cl-incf starts))))
      (dolist (argv '(("http://docs.example.org/manual" 100)
                      ("https://user:secret@docs.example.org/manual" 100)
                      ("https://127.0.0.1/manual" 100)
                      ("https://docs.example.org/manual?data=x" 100)
                      ("https://docs.example.org/manual" 50001)))
        (che-documentation-read-async argv #'ert-fail (lambda (_) (cl-incf failures)))))
    (should (zerop starts)) (should (= failures 5))))

(ert-deftest che-documentation-guard-surface-keeps-anonymous-scope ()
  (should (eq 'anonymous-documentation
              (plist-get (che-approval-guard--tool-execution-facts 'web_eww_read) :policy)))
  (should (seq-some (lambda (rule) (string-match-p "recognizable public technical documentation" rule))
                    che-approval-guard--builtin-rules)))

(ert-deftest che-documentation-timeout-cleans-owned-worker ()
  (che-doc-test--with-temp-dir
    (let* ((che-documentation-worker-file (expand-file-name "worker.el" temp-dir))
           (schedule (symbol-function 'run-at-time)) handle reason value)
      (che-doc-test--script che-documentation-worker-file
                           '((status . "ok") (url . "https://docs.example.org/manual") (content . "late")))
      (unwind-protect
          (progn
            (cl-letf (((symbol-function 'run-at-time)
                       (lambda (time repeat function &rest args)
                         (apply schedule (if (equal time 20) 0.05 time) repeat function args))))
              (setq handle (che-documentation-read-async
                            '("https://docs.example.org/manual" 100)
                            (lambda (row) (setq value row)) (lambda (error) (setq reason error)))))
            (che-doc-test--await (lambda () reason))
            (should-not value)
            (should (equal "Anonymous documentation timed out" reason)))
        (when handle (funcall (plist-get handle :cancel)))))))

(ert-deftest che-documentation-worker-refuses-response-and-encoding-bounds ()
  (cl-letf (((symbol-function 'url-retrieve-synchronously)
             (lambda (&rest _)
               (let ((buffer (generate-new-buffer " *doc-over-limit*")))
                 (with-current-buffer buffer
                   (setq-local url-http-response-status 200)
                   (insert (make-string (1+ (* 2 1024 1024)) ?x)))
                 buffer))))
    (should-error (che-documentation-worker-read "https://docs.example.org/manual" 100)))
  (cl-letf (((symbol-function 'url-retrieve-synchronously)
             (lambda (&rest _) (zlib-decompress-region (point-min) (point-max)))))
    (should-error (che-documentation-worker-read "https://docs.example.org/manual" 100))))

(ert-deftest che-documentation-parent-refuses-oversized-and-unknown-results ()
  (che-doc-test--with-temp-dir
    (let* ((che-documentation-worker-file (expand-file-name "worker.el" temp-dir)) handle)
      (unwind-protect
          (dolist (row (list '((status . "ok") (url . "https://docs.example.org/manual") (content . "exceeds"))
                             '((status . "ok") (url . "https://docs.example.org/manual") (content . "ok") (extra . "untrusted"))
                             (list '(status . "ok") '(url . "https://docs.example.org/manual")
                                   (cons 'content (make-string (+ 1 (* 1024 1024)) ?x)))))
            (let (failure success)
              (che-doc-test--script che-documentation-worker-file row)
              (setq handle (che-documentation-read-async
                            '("https://docs.example.org/manual" 2)
                            (lambda (_) (setq success t)) (lambda (reason) (setq failure reason))))
              (che-doc-test--await (lambda () failure))
              (should-not success)
              (funcall (plist-get handle :cancel))))
        (when handle (funcall (plist-get handle :cancel)))))))

(ert-deftest che-documentation-live-native-reader ()
  "Opt-in actual transport through the registered native caller, no model verdict fixture proof."
  (skip-unless (getenv "CHE_DOC_LIVE_URL"))
  (let* ((url (getenv "CHE_DOC_LIVE_URL"))
         (session (make-che-session :id "documentation-native-live"))
         (che-tool-forge--registry (make-hash-table :test 'eq))
         (deadline (+ (float-time) 21)) handle result failed)
    (che-capability-register-tools)
    (setf (che-session-tool-config session) '(:advertised-tools (web_eww_read)))
    (unwind-protect
        (cl-letf (((symbol-function 'che-approval-authorize-async)
                   (lambda (_tool _call _session _observer callback)
                     (funcall callback 'human "explicit anonymous transport probe" nil)
                     (list :cancel #'ignore))))
          (setq handle (che-tool-caller-execute-async
                        (list :id "anonymous-doc-live" :name "web_eww_read"
                              :arguments (list (cons "url" url) (cons "max_chars" 1000)))
                        session #'ignore (lambda (value) (setq result value))
                        (lambda (reason) (setq failed reason))))
          (while (and (not result) (not failed) (< (float-time) deadline))
            (accept-process-output nil 0.02))
          (should-not failed) (should result)
          (let ((text (che-tool-caller--execution-result-text result)))
            (should (string-match-p (regexp-quote url) text))
            (should (string-match-p "Python" text))
            (should-not (string-prefix-p "Error:" text))))
      (when handle (che-tool-caller-cancel-handle handle)))))

(ert-deftest che-documentation-worker-reports-http-status-and-untrusted-redirect ()
  "A received redirect is transport evidence, never authorization failure."
  (cl-letf (((symbol-function 'url-retrieve-synchronously)
             (lambda (&rest _)
               (let ((buffer (generate-new-buffer " *doc-status-fixture*")))
                 (with-current-buffer buffer
                   (setq-local url-http-response-status 301)
                   (insert "HTTP/1.1 301 Moved\r\nLocation: /new-manual\r\nSet-Cookie: private-fixture\r\n\r\nprivate body"))
                 buffer))))
    (let ((row (che-documentation-worker-read "https://docs.example.org/manual" 100)))
      (should (equal "refused" (alist-get 'status row)))
      (should (equal "http-status" (alist-get 'reason row)))
      (should (= 301 (alist-get 'httpStatus row)))
      (should (equal "https://docs.example.org/new-manual" (alist-get 'redirectUrl row)))
      (should-not (alist-get 'content row))
      (should-not (string-match-p "private" (json-encode row))))))

(ert-deftest che-documentation-worker-omits-ineligible-redirects ()
  "Only a bounded eligible HTTPS Location is exposed; no request follows it."
  (dolist (location '("http://docs.example.org/manual" "https://user:secret@docs.example.org/manual"
                      "https://docs.example.org/manual?secret=value"))
    (let ((requests 0))
      (cl-letf (((symbol-function 'url-retrieve-synchronously)
                 (lambda (&rest _)
                   (cl-incf requests)
                   (let ((buffer (generate-new-buffer " *doc-redirect-fixture*")))
                     (with-current-buffer buffer
                       (setq-local url-http-response-status 302)
                       (insert (concat "HTTP/1.1 302 Found\r\nLocation: " location "\r\n\r\n")))
                     buffer))))
        (let ((row (che-documentation-worker-read "https://docs.example.org/manual" 100)))
          (should (= 302 (alist-get 'httpStatus row)))
          (should-not (alist-get 'redirectUrl row))))
      (should (= 1 requests)))))

(ert-deftest che-documentation-parent-distinguishes-http-result-from-policy ()
  (che-doc-test--with-temp-dir
    (let* ((che-documentation-worker-file (expand-file-name "worker.el" temp-dir))
           reason success handle)
      (che-doc-test--script che-documentation-worker-file
                           '((status . "refused") (reason . "http-status") (httpStatus . 301)
                             (redirectUrl . "https://docs.example.org/new-manual")))
      (unwind-protect
          (progn
            (setq handle (che-documentation-read-async
                          '("https://docs.example.org/manual" 100)
                          (lambda (_) (setq success t)) (lambda (value) (setq reason value))))
            (che-doc-test--await (lambda () reason))
            (should-not success)
            (should (string-match-p "HTTP 301" reason))
            (should (string-match-p "not an authorization refusal" reason))
            (should (string-match-p "untrusted.*https://docs.example.org/new-manual" reason))
            (should (string-match-p "fresh adjudication" reason)))
        (when handle (funcall (plist-get handle :cancel)))))))

(ert-deftest che-documentation-parent-refuses-malformed-http-facts ()
  "Closed diagnostic fields cannot disclose arbitrary headers or grant success."
  (che-doc-test--with-temp-dir
    (let* ((che-documentation-worker-file (expand-file-name "worker.el" temp-dir)) handle)
      (unwind-protect
          (dolist (row '(((status . "refused") (reason . "http-status") (httpStatus . 200))
                         ((status . "refused") (reason . "http-status") (httpStatus . 301) (headers . "private-secret"))
                         ((status . "refused") (reason . "http-status") (httpStatus . 302)
                          (redirectUrl . "https://user:private-secret@docs.example.org/manual"))))
            (let (reason success)
              (che-doc-test--script che-documentation-worker-file row)
              (setq handle (che-documentation-read-async
                            '("https://docs.example.org/manual" 100)
                            (lambda (_) (setq success t)) (lambda (value) (setq reason value))))
              (che-doc-test--await (lambda () reason))
              (should-not success)
              (should (equal "Anonymous documentation worker refused or returned invalid data" reason))
              (should-not (string-match-p "private-secret" reason))
              (funcall (plist-get handle :cancel))))
        (when handle (funcall (plist-get handle :cancel)))))))

(provide 'test-che-documentation)
;;; test-che-documentation.el ends here
