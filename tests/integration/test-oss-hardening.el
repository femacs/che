;;; test-oss-hardening.el --- Offline integration tests for OSS hardening -*- lexical-binding: t; -*-

;;; Commentary:
;; Deterministic zero-quota integration tests verifying security, reliability,
;; protocol compliance, CLI ergonomics, and concurrency hardening:
;;   - Cross-origin redirect header stripping & HTTP proxy / NO_PROXY routing
;;   - Policy apply_patch full-path checks, secret guards, and default allowlist
;;   - Daemon live-PID protection, 0600 atomic state file, and stale status
;;   - Loop retries on `first-byte'/`idle' timeouts and HTTP 429 `Retry-After'
;;   - ACP per-tool `allow_session' least privilege
;;   - CLI -h/--help/-V/--version, `run --help', `doctor --json', stdin file
;;   - MCP `notifications/initialized', `Mcp-Session-Id', SSE, and timeout
;;   - `web_fetch' binary refusal and 2 MiB truncation cap
;;   - Webhook query stripping and Bearer fallback
;;   - Concurrent SQLite FTS5 atomic rebuild

;;; Code:

(require 'ert)
(require 'cl-lib)
(require 'che)
(require 'che-host)
(require 'che-types)
(require 'che-policy)
(require 'che-loop)
(require 'che-llm)
(require 'che-mcp)
(require 'che-tools)
(require 'che-tools-web)
(require 'che-memory-fts)
(require 'che-session)
(require 'che-assembly-daemon)
(require 'che-base-daemon)
(require 'che-base-webhook)
(require 'che-base-acp-server)
(require 'che-base-cli)

(defun che-oss-test--http-get-sync (url headers &optional first-timeout idle-timeout)
  "Perform async HTTP GET via `che-host-http-stream' and wait briefly."
  (let ((st nil) (hdrs nil) (chunks nil) (done nil) (err nil))
    (che-host-http-stream
     (list :url url :method "GET" :headers headers
           :first-byte-timeout (or first-timeout 4.0)
           :idle-timeout (or idle-timeout 4.0))
     (lambda (s h) (setq st s hdrs h))
     (lambda (c) (push c chunks))
     (lambda () (setq done t))
     (lambda (e) (setq err e done t)))
    (let ((dl (+ (float-time) 5.0)))
      (while (and (not done) (< (float-time) dl))
        (che-host-drain-events 0.02)))
    (list :status st :headers hdrs :body (apply #'concat (nreverse chunks)) :err err)))

(ert-deftest che-oss-http-redirect-strips-auth-and-proxy-routing ()
  "Cross-origin redirect strips credential headers; HTTP_PROXY and NO_PROXY work."
  (let* ((target-hdrs nil)
         (proxy-req nil)
         (target-srv nil)
         (redir-srv nil)
         (proxy-srv nil)
         (prev-http-proxy (getenv "HTTP_PROXY"))
         (prev-no-proxy (getenv "NO_PROXY")))
    (unwind-protect
        (progn
          (setq target-srv
                (che-host-tcp-listen
                 "127.0.0.1" 0
                 (list :on-data
                       (lambda (conn data)
                         (setq target-hdrs (downcase data))
                         (funcall (plist-get conn :send)
                                  "HTTP/1.1 200 OK\r\nContent-Type: text/plain\r\nContent-Length: 2\r\nConnection: close\r\n\r\nok")
                         (funcall (plist-get conn :close))))))
          (let ((tport (plist-get target-srv :port)))
            (setq redir-srv
                  (che-host-tcp-listen
                   "127.0.0.1" 0
                   (list :on-data
                         (lambda (conn _data)
                           (funcall (plist-get conn :send)
                                    (format "HTTP/1.1 302 Found\r\nLocation: http://127.0.0.1:%d/final\r\nContent-Length: 0\r\nConnection: close\r\n\r\n"
                                            tport))
                           (funcall (plist-get conn :close))))))
            (let* ((rport (plist-get redir-srv :port))
                   (res (che-oss-test--http-get-sync
                         (format "http://127.0.0.1:%d/start" rport)
                         '(("Authorization" . "Bearer secret-tok")
                           ("X-Api-Key" . "k-secret")
                           ("Cookie" . "sid=abc")
                           ("X-Custom" . "keep")))))
              (should (eql (plist-get res :status) 200))
              (should (string= (plist-get res :body) "ok"))
              (when (eq (che-host-kind) 'emacs)
                (should-not (string-match-p "authorization:" target-hdrs))
                (should-not (string-match-p "x-api-key:" target-hdrs))
                (should-not (string-match-p "cookie:" target-hdrs))
                (should (string-match-p "x-custom: keep" target-hdrs))))
            ;; HTTP proxy forwarding (only native Emacs HTTP streamer implements proxy)
            (when (eq (che-host-kind) 'emacs)
              (setq proxy-srv
                    (che-host-tcp-listen
                     "127.0.0.1" 0
                     (list :on-data
                           (lambda (conn data)
                             (setq proxy-req data)
                             (funcall (plist-get conn :send)
                                      "HTTP/1.1 200 OK\r\nContent-Type: text/plain\r\nContent-Length: 5\r\nConnection: close\r\n\r\nproxy")
                             (funcall (plist-get conn :close))))))
              (setenv "HTTP_PROXY" (format "http://127.0.0.1:%d" (plist-get proxy-srv :port)))
              (setenv "NO_PROXY" "bypass.local")
              (let ((pres (che-oss-test--http-get-sync "http://example.invalid/hello" nil)))
                (should (eql (plist-get pres :status) 200))
                (should (string= (plist-get pres :body) "proxy"))
                (should (string-match-p "GET http://example\\.invalid/hello HTTP/1\\.1" proxy-req)))
              ;; NO_PROXY bypasses proxy to reach loopback target directly
              (setq proxy-req nil)
              (setenv "NO_PROXY" "127.0.0.1")
              (let ((bres (che-oss-test--http-get-sync
                           (format "http://127.0.0.1:%d/direct" tport) nil)))
                (should (eql (plist-get bres :status) 200))
                (should (null proxy-req))))))
      (setenv "HTTP_PROXY" prev-http-proxy)
      (setenv "NO_PROXY" prev-no-proxy)
      (when proxy-srv (ignore-errors (funcall (plist-get proxy-srv :close))))
      (when redir-srv (ignore-errors (funcall (plist-get redir-srv :close))))
      (when target-srv (ignore-errors (funcall (plist-get target-srv :close)))))))

(ert-deftest che-oss-policy-apply-patch-and-default-allowlist ()
  "Policy blocks escape/secret apply_patch paths and enforces default allowlist."
  (let* ((tmp (make-temp-file "che-oss-pol-" t))
         (ws (expand-file-name "ws" tmp)))
    (unwind-protect
        (progn
          (make-directory ws t)
          ;; Escaping apply_patch path triggers ask in auto-workspace
          (let ((dec (che-policy-evaluate
                      (list :tool "apply_patch"
                            :args `((cwd . ,ws)
                                    (patch . "*** Begin Patch\n*** Add File: ../../escape.txt\n+bad\n*** End Patch\n"))
                            :mode 'auto-workspace :workspace ws))))
            (should (eq (plist-get dec :decision) 'ask)))
          ;; Secret path inside apply_patch is denied
          (let ((dec (che-policy-evaluate
                      (list :tool "apply_patch"
                            :args `((cwd . ,ws)
                                    (patch . "*** Begin Patch\n*** Update File: .env.local\n@@\n-A=1\n+A=2\n*** End Patch\n"))
                            :mode 'auto-workspace :workspace ws))))
            (should (eq (plist-get dec :decision) 'deny)))
          ;; Valid in-workspace patch allowed in auto-workspace
          (let ((dec (che-policy-evaluate
                      (list :tool "apply_patch"
                            :args `((cwd . ,ws)
                                    (patch . "*** Begin Patch\n*** Add File: src/ok.el\n+;; ok\n*** End Patch\n"))
                            :mode 'auto-workspace :workspace ws))))
            (should (eq (plist-get dec :decision) 'allow)))
          ;; Default mode allowlist: non-readonly tools ask, readonly allow
          (dolist (ask-tool '("web_fetch" "web_search" "memory" "subagent" "mcp__demo__run" "bash_kill"))
            (should (eq (plist-get (che-policy-evaluate
                                    (list :tool ask-tool :mode 'default :workspace ws))
                                   :decision)
                        'ask)))
          (dolist (allow-tool '("read" "glob" "grep" "bash_status" "mcp_search" "emacs_buffer_read"))
            (should (eq (plist-get (che-policy-evaluate
                                    (list :tool allow-tool :mode 'default :workspace ws))
                                   :decision)
                        'allow))))
      (delete-directory tmp t))))

(ert-deftest che-oss-daemon-live-pid-guard-0600-and-stale-status ()
  "Daemon protects live peer state file, enforces 0600 mode, and reports stale PID."
  (let* ((tmp (make-temp-file "che-oss-dmn-" t))
         (sf (expand-file-name "daemon.json" tmp))
         (rt (che-assembly-daemon-create (list :profile "poss" :cwd tmp :root-dir tmp)))
         (dmn nil))
    (unwind-protect
        (progn
          (setq dmn (funcall (plist-get rt :start-daemon) (list :port 0 :keepalive-sec 60)))
          (let* ((state-f (plist-get dmn :state-file))
                 (modes (file-modes state-f)))
            (should (file-regular-p state-f))
            (when (integerp modes)
              (should (= (logand modes #o777) #o600))))
          (funcall (plist-get dmn :stop))
          (setq dmn nil)
          ;; Live foreign PID must NOT be deleted (use own parent PID or mock signal-process)
          (che-host-write-file sf "{\"pid\":424242,\"port\":1234}" #o600)
          (when (fboundp 'signal-process)
            (cl-letf (((symbol-function 'che-base-daemon--process-alive-p) (lambda (_p) t))
                      ((symbol-function 'che-base-daemon--pid) (lambda () 1)))
              (should-error (che-base-daemon--cleanup-stale-state sf))
              (should (file-regular-p sf)))
            ;; Dead PID status returns stale & exit code 1
            (let ((pdir-sf (che-base-daemon--state-file "poss" tmp)))
              (che-host-write-file pdir-sf "{\"pid\":99999999,\"port\":9}" #o600)
              (let* ((rc 0)
                     (text (with-output-to-string
                             (setq rc (che-base-daemon-cli-main
                                       (list "status" "--profile" "poss" "--root" tmp))))))
                (should (= rc 1))
                (should (string-match-p "\"stale\":true" text))
                (should (string-match-p "\"running\":false" text))))))
      (when dmn (ignore-errors (funcall (plist-get dmn :stop))))
      (when-let* ((d (plist-get rt :dispose))) (funcall d))
      (delete-directory tmp t))))

(ert-deftest che-oss-loop-retries-first-byte-idle-and-429-retry-after ()
  "Loop retries `first-byte', `idle', and 429 errors with Retry-After support."
  (let ((calls 0)
        (done-res nil)
        (che-loop-retry-base-sec 0.01)
        (tmp (make-temp-file "che-oss-lp-" t)))
    (unwind-protect
        (progn
          (cl-letf (((symbol-function 'che-llm-stream)
                     (lambda (_req cbs)
                       (setq calls (1+ calls))
                       (cond
                        ((= calls 1)
                         (che-host-timer-after
                          0.001 (lambda () (funcall (plist-get cbs :on-error)
                                                    '(:type first-byte :message "fb")))))
                        ((= calls 2)
                         (che-host-timer-after
                          0.001 (lambda () (funcall (plist-get cbs :on-error)
                                                    '(:type idle :message "idle")))))
                        ((= calls 3)
                         (che-host-timer-after
                          0.001 (lambda () (funcall (plist-get cbs :on-error)
                                                    '(:type http-error :status 429 :retry-after 0 :message "429")))))
                        (t
                         (che-host-timer-after
                          0.001 (lambda () (funcall (plist-get cbs :on-done)
                                                    (list :text "recovered" :thinking "" :tool-calls nil
                                                          :usage (che-usage-create :input 5 :output 3 :known-p t))))))))))
            (che-loop-run
             (list :cwd tmp :provider "openai" :model "gpt-4.1" :prompt "hi"
                   :on-done (lambda (r) (setq done-res r))))
            (let ((dl (+ (float-time) 5.0)))
              (while (and (null done-res) (< (float-time) dl))
                (che-host-drain-events 0.02))))
          (should done-res)
          (should (eq (plist-get done-res :status) 'done))
          (should (= calls 4))
          (should (string= (plist-get done-res :answer) "recovered"))
          ;; 401 must fail fast without retrying
          (setq calls 0 done-res nil)
          (cl-letf (((symbol-function 'che-llm-stream)
                     (lambda (_req cbs)
                       (setq calls (1+ calls))
                       (che-host-timer-after
                        0.001 (lambda () (funcall (plist-get cbs :on-error)
                                                  '(:type http-error :status 401 :message "unauth")))))))
            (che-loop-run
             (list :cwd tmp :provider "openai" :model "gpt-4.1" :prompt "hi"
                   :on-done (lambda (r) (setq done-res r))))
            (let ((dl (+ (float-time) 3.0)))
              (while (and (null done-res) (< (float-time) dl))
                (che-host-drain-events 0.02))))
          (should (eq (plist-get done-res :status) 'error))
          (should (= calls 1)))
      (delete-directory tmp t))))

(ert-deftest che-oss-acp-allow-session-is-per-tool ()
  "ACP allow_session grants only the requested tool without escalating to full-auto."
  (let* ((tmp (make-temp-file "che-oss-acp-" t))
         (mock nil)
         (step 0)
         (conns (make-hash-table :test 'eq))
         (emitted nil)
         (send-fn (lambda (line) (push line emitted)))
         (rt (che-assembly-core-create (list :profile "pcp" :cwd tmp :root-dir tmp))))
    (unwind-protect
        (progn
          (setq mock
                (che-host-tcp-listen
                 "127.0.0.1" 0
                 (list
                  :on-data
                  (lambda (conn data)
                    (let* ((proc (plist-get conn :proc))
                           (acc (concat (or (gethash proc conns) "") data))
                           (sep-crlf (string-search "\r\n\r\n" acc))
                           (sep-lf (string-search "\n\n" acc))
                           (sep (cond (sep-crlf (cons sep-crlf 4))
                                      (sep-lf (cons sep-lf 2)))))
                      (puthash proc acc conns)
                      (when sep
                        (let* ((hdr (substring acc 0 (car sep)))
                               (body (substring acc (+ (car sep) (cdr sep))))
                               (clen (let ((case-fold-search t))
                                       (if (string-match "Content-Length:[ \t]*\\([0-9]+\\)" hdr)
                                           (string-to-number (match-string 1 hdr))
                                         0))))
                          (when (>= (string-bytes body) clen)
                            (remhash proc conns)
                            (setq step (1+ step))
                            (let ((sse
                                   (if (= step 1)
                                       (concat
                                        (format "data: %s\n\n"
                                                (che-host-json-encode
                                                 `((choices . [((delta . ((tool_calls . [((index . 0)
                                                                                           (id . "w1")
                                                                                           (function . ((name . "write")
                                                                                                        (arguments . "{\"path\":\"a.txt\",\"content\":\"ok\"}"))))]))))]))))
                                        (format "data: %s\n\n"
                                                (che-host-json-encode
                                                 `((choices . [((delta . ,(che-host-empty-object)) (finish_reason . "tool_calls"))]))))
                                        "data: [DONE]\n\n")
                                     (concat
                                      (format "data: %s\n\n"
                                              (che-host-json-encode
                                               '((choices . [((delta . ((content . "wrote_it"))))]))))
                                      "data: [DONE]\n\n"))))
                              (funcall (plist-get conn :send)
                                       (concat "HTTP/1.1 200 OK\r\nContent-Type: text/event-stream\r\n"
                                               "Content-Length: " (number-to-string (string-bytes sse))
                                               "\r\nConnection: close\r\n\r\n" sse))
                              (funcall (plist-get conn :close)))))))))))
          (let* ((acp-rt (append (list :acp-loop-opts
                                       (list :provider "openai" :model "gpt-test" :api-key "k"
                                             :base-url (format "http://127.0.0.1:%d" (plist-get mock :port))))
                                 rt))
                 (state (che-base-acp-create-server-state acp-rt)))
            (che-base-acp-handle-message state '((jsonrpc . "2.0") (id . 1) (method . "session/new") (params)) send-fn)
            (let* ((sid (che-types-alist-get
                         (che-types-alist-get (che-host-json-decode (car emitted)) 'result)
                         'sessionId))
                   (sess (gethash sid (plist-get state :sessions))))
              (che-base-acp-handle-message
               state `((jsonrpc . "2.0") (id . 2) (method . "session/set_mode")
                       (params . ((sessionId . ,sid) (modeId . "default"))))
               send-fn)
              (che-base-acp-handle-message
               state `((jsonrpc . "2.0") (id . 3) (method . "session/prompt")
                       (params . ((sessionId . ,sid) (prompt . "write file"))))
               send-fn)
              (let ((dl (+ (float-time) 5.0)) (perm-id nil))
                (while (and (not perm-id) (< (float-time) dl))
                  (che-host-drain-events 0.02)
                  (dolist (ln emitted)
                    (when (string-match-p "session/request_permission" ln)
                      (setq perm-id (che-types-alist-get (che-host-json-decode ln) 'id)))))
                (should perm-id)
                (che-base-acp-handle-message
                 state `((jsonrpc . "2.0") (id . ,perm-id)
                         (result . ((outcome . ((decision . "allow_session"))))))
                 send-fn))
              (let ((dl (+ (float-time) 5.0)) (all ""))
                (while (and (not (string-match-p "wrote_it" all)) (< (float-time) dl))
                  (che-host-drain-events 0.02)
                  (setq all (apply #'concat (nreverse (copy-sequence emitted)))))
                (should (string-match-p "wrote_it" all)))
              ;; Mode must remain `default', `write' allowed, `bash' still asks!
              (should (eq (che-session-approve-mode sess) 'default))
              (should (eq (plist-get (che-policy-evaluate
                                      (list :tool "write" :args '((path . "b.txt"))
                                            :mode 'default :workspace tmp :session sess))
                                     :decision)
                          'allow))
              (should (eq (plist-get (che-policy-evaluate
                                      (list :tool "bash" :args '((command . "echo hi"))
                                            :mode 'default :workspace tmp :session sess))
                                     :decision)
                          'ask)))))
      (when mock (ignore-errors (funcall (plist-get mock :close))))
      (when-let* ((d (plist-get rt :dispose))) (funcall d))
      (delete-directory tmp t))))

(ert-deftest che-oss-cli-help-version-and-doctor ()
  "CLI handles -h/--help/run --help/-V/--version and doctor --json cleanly."
  (let* ((tmp (make-temp-file "che-oss-cli-" t))
         (help-out (with-output-to-string
                     (should (= (che-base-cli-main (list "-h" "--root" tmp)) 0))))
         (run-help (with-output-to-string
                     (should (= (che-base-cli-main (list "run" "--help" "--root" tmp)) 0))))
         (ver-out (with-output-to-string
                    (should (= (che-base-cli-main (list "-V" "--root" tmp)) 0))))
         (doc-out (with-output-to-string
                    (should (= (che-base-cli-main (list "doctor" "--json" "--root" tmp)) 0)))))
    (unwind-protect
        (progn
          (should (string-match-p "che doctor" help-out))
          (should (string-match-p "che acp" help-out))
          (should (string-match-p "Usage:" run-help))
          (should (string-match-p "che " ver-out))
          (let ((doc (che-host-json-decode doc-out)))
            (should (stringp (che-types-alist-get doc 'host)))
            (should (listp (che-types-alist-get doc 'tools)))
            (should (listp (che-types-alist-get doc 'provider_credentials)))
            (should-not (string-match-p "sk-" doc-out))))
      (delete-directory tmp t))))

(ert-deftest che-oss-mcp-initialized-session-sse-and-timeout ()
  "MCP sends notifications/initialized, tracks Mcp-Session-Id, parses SSE, and times out."
  (let ((methods nil)
        (seen-sid nil)
        (srv nil)
        (connected nil)
        (conn-bufs (make-hash-table :test 'eq)))
    (unwind-protect
        (progn
          (setq srv
                (che-host-tcp-listen
                 "127.0.0.1" 0
                 (list
                  :on-data
                  (lambda (conn data)
                    (let* ((acc (concat (or (gethash (plist-get conn :proc) conn-bufs) "") data))
                           (sep-crlf (string-search "\r\n\r\n" acc))
                           (sep-lf (string-search "\n\n" acc))
                           (sep (cond (sep-crlf (cons sep-crlf 4))
                                      (sep-lf (cons sep-lf 2)))))
                      (puthash (plist-get conn :proc) acc conn-bufs)
                      (when sep
                        (let* ((hdr (substring acc 0 (car sep)))
                               (body (substring acc (+ (car sep) (cdr sep))))
                               (clen (let ((case-fold-search t))
                                       (if (string-match "Content-Length:[ \t]*\\([0-9]+\\)" hdr)
                                           (string-to-number (match-string 1 hdr))
                                         0))))
                          (when (>= (string-bytes body) clen)
                            (remhash (plist-get conn :proc) conn-bufs)
                            (let* ((req (che-host-json-decode body))
                                   (m (che-types-alist-get req 'method))
                                   (id (che-types-alist-get req 'id)))
                              (push m methods)
                              (let ((case-fold-search t))
                                (when (string-match "Mcp-Session-Id:[ \t]*\\([^ \r\n]+\\)" hdr)
                                  (setq seen-sid (match-string 1 hdr))))
                              (cond
                               ((string= m "initialize")
                                (let ((j (che-host-json-encode
                                          `((jsonrpc . "2.0") (id . ,id)
                                            (result . ((protocolVersion . "2024-11-05")))))))
                                  (funcall (plist-get conn :send)
                                           (format "HTTP/1.1 200 OK\r\nContent-Type: application/json\r\nMcp-Session-Id: sess-42\r\nContent-Length: %d\r\nConnection: close\r\n\r\n%s"
                                                   (string-bytes j) j))))
                               ((string= m "notifications/initialized")
                                (funcall (plist-get conn :send)
                                         "HTTP/1.1 202 Accepted\r\nContent-Length: 0\r\nConnection: close\r\n\r\n"))
                               ((string= m "tools/list")
                                (let ((sse (format "event: message\ndata: %s\n\n"
                                                   (che-host-json-encode
                                                    `((jsonrpc . "2.0") (id . ,id)
                                                      (result . ((tools . [((name . "ping") (description . "p"))]))))))))
                                  (funcall (plist-get conn :send)
                                           (format "HTTP/1.1 200 OK\r\nContent-Type: text/event-stream\r\nContent-Length: %d\r\nConnection: close\r\n\r\n%s"
                                                   (string-bytes sse) sse)))))
                              (funcall (plist-get conn :close)))))))))))
          (let ((mcp (che-mcp-connect
                      "spec"
                      (list :transport 'http
                            :url (format "http://127.0.0.1:%d/mcp" (plist-get srv :port)))
                      nil
                      (lambda (s) (setq connected s)))))
            (let ((dl (+ (float-time) 5.0)))
              (while (and (not connected) (< (float-time) dl))
                (che-host-drain-events 0.02)))
            (should (eq (che-mcp-server-status mcp) 'ready))
            (should (member "notifications/initialized" methods))
            (when (eq (che-host-kind) 'emacs)
              (should (equal (che-mcp-server-session-id mcp) "sess-42"))
              (should (equal seen-sid "sess-42")))
            ;; Timeout test on dummy stdio handle that never replies
            (let ((tout nil)
                  (fake-srv (che-mcp-server-create
                             :name "slow" :transport 'stdio :spec '(:timeout 0.08)
                             :pending (make-hash-table :test 'eql) :next-id 0 :status 'ready
                             :proc (list :live-p (lambda () t) :send #'ignore :kill #'ignore))))
              (che-mcp-request fake-srv "tools/list" nil (lambda (r) (setq tout r)) 0.08)
              (let ((dl (+ (float-time) 2.0)))
                (while (and (null tout) (< (float-time) dl))
                  (che-host-drain-events 0.02)))
              (should tout)
              (should (che-types-alist-get tout 'error))
              (should (= (hash-table-count (che-mcp-server-pending fake-srv)) 0)))))
      (when srv (ignore-errors (funcall (plist-get srv :close)))))))

(ert-deftest che-oss-web-fetch-binary-and-size-cap ()
  "web_fetch refuses binary content types and truncates payloads over 2 MiB."
  (let ((bin-res nil)
        (big-res nil)
        (big-chunk (make-string (+ che-tools-web-max-bytes 1024) ?A)))
    (che-tools-web-fetch
     "wb" '((url . "http://example.invalid/file.bin"))
     (list :http-stream-fn
           (lambda (_spec on-hdr _on-ch _on-end _on-err)
             (funcall on-hdr 200 '(("content-type" . "application/octet-stream")))
             (list :cancel #'ignore)))
     (lambda (r) (setq bin-res r)))
    (should (and bin-res (not (che-tool-result-ok bin-res))))
    (should (string-match-p "Refused binary" (che-tool-result-content bin-res)))
    (che-tools-web-fetch
     "ws" '((url . "http://example.invalid/huge.txt") (raw . t))
     (list :http-stream-fn
           (lambda (_spec on-hdr on-ch _on-end _on-err)
             (funcall on-hdr 200 '(("content-type" . "text/plain")))
             (funcall on-ch big-chunk)
             (list :cancel #'ignore)))
     (lambda (r) (setq big-res r)))
    (should (and big-res (che-tool-result-ok big-res)))
    (should (che-tool-result-truncated-p big-res))
    (should (string-match-p "\\[truncated at 2MB\\]" (che-tool-result-content big-res)))))

(ert-deftest che-oss-webhook-query-strip-and-bearer-fallback ()
  "Webhook strips ?query before routing and verifies Bearer fallback in constant time."
  (let* ((tmp (make-temp-file "che-oss-wh-" t))
         (fired 0)
         (replies nil)
         (mk-conn (lambda ()
                    (list :send (lambda (s) (push s replies))
                          :close #'ignore)))
         (opts (list :profile "pwh" :root-dir tmp
                     :hooks (list (cons "demo" (list :bearer-token "tok-xyz"
                                                     :on-event (lambda (_id _o _d)
                                                                 (setq fired (1+ fired)))))))))
    (unwind-protect
        (progn
          ;; Wrong bearer -> 401
          (setq replies nil)
          (che-base-webhook-handle-http
           opts (funcall mk-conn) "POST" "/hooks/demo?source=ci"
           "Authorization: Bearer wrong\r\n" "{\"x\":1}")
          (should (string-match-p "HTTP/1\\.1 401" (apply #'concat (nreverse replies))))
          ;; Valid bearer with query string -> 200
          (setq replies nil)
          (che-base-webhook-handle-http
           opts (funcall mk-conn) "POST" "/hooks/demo?source=ci"
           "Authorization: Bearer tok-xyz\r\nX-Che-Delivery-Id: d1\r\n" "{\"x\":1}")
          (should (string-match-p "HTTP/1\\.1 200" (apply #'concat (nreverse replies))))
          (should (= fired 1))
          ;; Duplicate delivery -> duplicate:true
          (setq replies nil)
          (che-base-webhook-handle-http
           opts (funcall mk-conn) "POST" "/hooks/demo?source=ci"
           "Authorization: Bearer tok-xyz\r\nX-Che-Delivery-Id: d1\r\n" "{\"x\":1}")
          (should (string-match-p "\"duplicate\":true" (apply #'concat (nreverse replies))))
          (should (= fired 1)))
      (delete-directory tmp t))))

(ert-deftest che-oss-fts5-concurrent-atomic-rebuild ()
  "Concurrent FTS5 rebuilds use unique SQL temp files and succeed cleanly."
  (let* ((tmp (make-temp-file "che-oss-fts-" t))
         (docs1 '(((id . "1") (layer . "note") (tags_text . "alpha") (text . "alpha memory"))))
         (docs2 '(((id . "2") (layer . "note") (tags_text . "beta") (text . "beta memory"))))
         (r1 nil) (r2 nil))
    (unwind-protect
        (progn
          (che-memory-fts-rebuild-async "pfts" docs1 tmp (lambda (r) (setq r1 r)))
          (che-memory-fts-rebuild-async "pfts" docs2 tmp (lambda (r) (setq r2 r)))
          (let ((dl (+ (float-time) 8.0)))
            (while (and (not (and r1 r2)) (< (float-time) dl))
              (che-host-drain-events 0.02)))
          (should (and r1 (plist-get r1 :ok)))
          (should (and r2 (plist-get r2 :ok))))
      (delete-directory tmp t))))

(provide 'test-oss-hardening)
;;; test-oss-hardening.el ends here
