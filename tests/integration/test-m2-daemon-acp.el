;;; test-m2-daemon-acp.el --- M2 integration tests for Daemon HTTP/RPC/SSE & bidirectional ACP -*- lexical-binding: t; -*-

;;; Code:

(require 'ert)
(require 'che)
(require 'che-host)
(require 'che-types)
(require 'che-kernel)
(require 'che-telemetry)
(require 'che-assembly-daemon)
(require 'che-assembly-acp-stdio)
(require 'che-base-daemon)
(require 'che-base-acp-server)
(require 'che-acp-client)

(defun che-test--http-post (url headers body)
  "Perform async HTTP POST via `che-host-http-stream' and wait for (status . body)."
  (let ((st nil) (chunks nil) (done nil) (err nil))
    (che-host-http-stream
     (list :url url :method "POST" :headers headers :body body
           :first-byte-timeout 5 :idle-timeout 5)
     (lambda (s _h) (setq st s))
     (lambda (c) (push c chunks))
     (lambda () (setq done t))
     (lambda (e) (setq err e done t)))
    (let ((dl (+ (float-time) 5.0)))
      (while (and (not done) (< (float-time) dl))
        (che-host-drain-events 0.01)))
    (list :status st :body (apply #'concat (nreverse chunks)) :err err)))

(defun che-test--proxy-ping (proxy)
  "Wait at the test boundary only.  Dispatch itself must yield immediately."
  (let* ((result nil)
         (deadline (+ (float-time) 6.5))
         (request (funcall (che-port-binding-dispatch-fn proxy)
                           'ping (lambda (reply) (setq result reply)))))
    (should (functionp (plist-get request :cancel)))
    (should-not result)
    (while (and (not result) (< (float-time) deadline))
      (che-host-drain-events 0.01))
    result))

(ert-deftest che-m2-daemon-auth-413-logs-and-proxy-unknown-on-disconnect ()
  "Daemon cleans stale daemon.json, enforces 0600 token & 401/413, serves logs RPC, and reports unknown on disconnect."
  (let* ((tmp (make-temp-file "che-dmn-" t))
         (ws (expand-file-name "ws" tmp))
         (pdir (expand-file-name "profiles/pdmn/" tmp))
         (stale-file (expand-file-name "daemon.json" pdir))
         (rt nil)
         (dmn nil))
    (unwind-protect
        (progn
          (make-directory ws t)
          (make-directory pdir t)
          ;; Stale dead daemon.json must be cleaned up on start
          (che-host-write-file stale-file "{\"pid\":99999999,\"port\":1,\"token\":\"bad\"}")
          (setq rt (che-assembly-daemon-create (list :profile "pdmn" :cwd ws :root-dir tmp)))
          (che-telemetry-log "pdmn" 'info 'rpc "Daemon log entry check" (list :root tmp))
          (setq dmn (funcall (plist-get rt :start-daemon) (list :max-body-bytes 4096)))
          (let* ((url (plist-get dmn :url))
                 (tok (plist-get dmn :token))
                 (sf (plist-get dmn :state-file)))
            (should (file-regular-p sf))
            ;; 401 when missing Bearer token
            (let ((r401 (che-test--http-post
                         (concat url "/rpc") '(("Content-Type" . "application/json"))
                         "{\"jsonrpc\":\"2.0\",\"id\":1,\"method\":\"health\"}")))
              (should (eql (plist-get r401 :status) 401)))
            ;; 413 when oversized Content-Length
            (let ((r413 (che-test--http-post
                         (concat url "/rpc")
                         (list '("Content-Type" . "application/json")
                               (cons "Authorization" (concat "Bearer " tok)))
                         (make-string 5000 ?x))))
              (should (eql (plist-get r413 :status) 413)))
            ;; Authorized health & logs.query RPC
            (let* ((rlog (che-test--http-post
                          (concat url "/rpc")
                          (list '("Content-Type" . "application/json")
                                (cons "Authorization" (concat "Bearer " tok)))
                          "{\"jsonrpc\":\"2.0\",\"id\":2,\"method\":\"logs.query\",\"params\":{\"level\":\"info\"}}"))
                   (dec (che-host-json-decode (plist-get rlog :body)))
                   (res (che-types-alist-get dec 'result))
                   (entries (che-types-alist-get res 'entries)))
              (should (eql (plist-get rlog :status) 200))
              (should (>= (length entries) 1)))
            ;; Remote loopback-rpc proxy binding succeeds live, then reports `unknown' honestly after stop
            (let ((proxy (che-base-daemon-make-proxy-binding
                          'daemon-health url tok (lambda (_op) "health"))))
              (let ((live-res (che-test--proxy-ping proxy)))
                (should (eq (che-types-alist-get live-res 'ok) t)))
              (funcall (plist-get dmn :stop))
              (setq dmn nil)
              (let ((down-res (che-test--proxy-ping proxy)))
                (should (eq (plist-get down-res :outcome) 'unknown))))))
      (when dmn (ignore-errors (funcall (plist-get dmn :stop))))
      (when rt (when-let* ((d (plist-get rt :dispose))) (funcall d)))
      (delete-directory tmp t))))

(ert-deftest che-m2-acp-server-lifecycle-and-fast-cancel ()
  "ACP TCP server supports initialize/session/new/prompt/fork/set_mode and <200ms session/cancel."
  (let* ((tmp (make-temp-file "che-acp-" t))
         (ws (expand-file-name "ws" tmp))
         (mock-llm nil)
         (rt nil)
         (acp-srv nil)
         (replies nil)
         (client nil)
         (sid nil)
         (cancel-reply nil)
         (t-cancel-start nil)
         (t-cancel-done nil))
    (unwind-protect
        (progn
          (make-directory ws t)
          ;; Slow mock SSE server that stalls forever so cancel aborts active LLM HTTP stream!
          (setq mock-llm
                (che-host-tcp-listen
                 "127.0.0.1" 0
                 (list :on-data (lambda (conn _d)
                                  (funcall (plist-get conn :send)
                                           "HTTP/1.1 200 OK\r\nContent-Type: text/event-stream\r\n\r\ndata: {\"choices\":[{\"delta\":{\"content\":\"slow...\"}}]}\n\n")))))
          (setq rt (che-assembly-acp-stdio-create (list :profile "pacp" :cwd ws :root-dir tmp)))
          (plist-put rt :acp-loop-opts
                     (list :provider "openai" :model "mock" :api-key "k"
                           :base-url (format "http://127.0.0.1:%d/v1" (plist-get mock-llm :port))))
          (setq acp-srv (funcall (plist-get rt :serve-tcp) "127.0.0.1" 0))
          (let ((acc ""))
            (setq client
                  (che-host-tcp-connect
                   "127.0.0.1" (plist-get acp-srv :port)
                   (list :on-data
                         (lambda (_c chunk)
                           (setq acc (concat acc chunk))
                           (let ((pos 0))
                             (while (string-match "\n" acc pos)
                               (let* ((mbeg (match-beginning 0))
                                      (mend (match-end 0))
                                      (ln (string-trim (substring acc pos mbeg))))
                                 (setq pos mend)
                                 (unless (string-empty-p ln)
                                   (let ((obj (che-host-json-decode ln)))
                                     (push obj replies)
                                     (when (eql (che-types-alist-get obj 'id) 4)
                                       (setq cancel-reply obj
                                             t-cancel-done (che-host-now-ms)))))))
                             (setq acc (substring acc pos)))))))
            (let ((dl (+ (float-time) 2.0)))
              (while (and (< (float-time) dl)
                          (not (process-live-p (plist-get client :proc))))
                (che-host-drain-events 0.01)))
            (funcall (plist-get client :send)
                     "{\"jsonrpc\":\"2.0\",\"id\":1,\"method\":\"initialize\",\"params\":{\"protocolVersion\":1}}\n")
            (funcall (plist-get client :send)
                     "{\"jsonrpc\":\"2.0\",\"id\":2,\"method\":\"session/new\",\"params\":{}}\n")
            (let ((dl (+ (float-time) 2.0)))
              (while (and (< (float-time) dl) (< (length replies) 2))
                (che-host-drain-events 0.01)))
            (let ((new-resp (cl-find-if (lambda (m) (eql (che-types-alist-get m 'id) 2)) replies)))
              (setq sid (che-types-alist-get (che-types-alist-get new-resp 'result) 'sessionId)))
            (should (stringp sid))
            ;; Start slow prompt id=3, then immediately send session/cancel id=4
            (funcall (plist-get client :send)
                     (concat
                      (che-host-json-encode
                       `((jsonrpc . "2.0") (id . 3) (method . "session/prompt")
                         (params . ((sessionId . ,sid)
                                    (prompt . [((type . "text") (text . "hi"))])))))
                      "\n"))
            (let ((dl (+ (float-time) 0.05)))
              (while (< (float-time) dl) (che-host-drain-events 0.01)))
            (setq t-cancel-start (che-host-now-ms))
            (funcall (plist-get client :send)
                     (concat
                      (che-host-json-encode
                       `((jsonrpc . "2.0") (id . 4) (method . "session/cancel")
                         (params . ((sessionId . ,sid)))))
                      "\n"))
            (let ((dl (+ (float-time) 2.0)))
              (while (and (< (float-time) dl)
                          (not (and cancel-reply
                                    (cl-find-if (lambda (m) (eql (che-types-alist-get m 'id) 3))
                                                replies))))
                (che-host-drain-events 0.01)))
            (should cancel-reply)
            (should (< (- t-cancel-done t-cancel-start) 200))
            (let ((p-resp (cl-find-if (lambda (m) (eql (che-types-alist-get m 'id) 3)) replies)))
              (should p-resp)
              (should (equal (che-types-alist-get (che-types-alist-get p-resp 'result) 'stopReason)
                             "cancelled")))
            ;; Verify session/set_mode, request_permission, fork, resume (A26)
            (funcall (plist-get client :send)
                     (concat
                      (che-host-json-encode
                       `((jsonrpc . "2.0") (id . 5) (method . "session/set_mode")
                         (params . ((sessionId . ,sid) (modeId . "readonly")))))
                      "\n"
                      (che-host-json-encode
                       `((jsonrpc . "2.0") (id . 6) (method . "session/request_permission")
                         (params . ((sessionId . ,sid) (toolName . "bash")))))
                      "\n"
                      (che-host-json-encode
                       `((jsonrpc . "2.0") (id . 7) (method . "session/fork")
                         (params . ((sessionId . ,sid)))))
                      "\n"
                      (che-host-json-encode
                       `((jsonrpc . "2.0") (id . 8) (method . "session/resume")
                         (params . ((sessionId . ,sid)))))
                      "\n"))
            (let ((dl (+ (float-time) 2.0)))
              (while (and (< (float-time) dl)
                          (not (and (cl-find-if (lambda (m) (eql (che-types-alist-get m 'id) 5)) replies)
                                    (cl-find-if (lambda (m) (eql (che-types-alist-get m 'id) 6)) replies)
                                    (cl-find-if (lambda (m) (eql (che-types-alist-get m 'id) 7)) replies)
                                    (cl-find-if (lambda (m) (eql (che-types-alist-get m 'id) 8)) replies))))
                (che-host-drain-events 0.01)))
            (let ((r5 (cl-find-if (lambda (m) (eql (che-types-alist-get m 'id) 5)) replies))
                  (r6 (cl-find-if (lambda (m) (eql (che-types-alist-get m 'id) 6)) replies))
                  (r7 (cl-find-if (lambda (m) (eql (che-types-alist-get m 'id) 7)) replies))
                  (r8 (cl-find-if (lambda (m) (eql (che-types-alist-get m 'id) 8)) replies)))
              (should (equal (che-types-alist-get (che-types-alist-get r5 'result) 'modeId) "readonly"))
              (should (equal (che-types-alist-get (che-types-alist-get (che-types-alist-get r6 'result) 'outcome) 'decision) "deny"))
              (should (stringp (che-types-alist-get (che-types-alist-get r7 'result) 'sessionId)))
              (should (equal (che-types-alist-get (che-types-alist-get r8 'result) 'sessionId) sid)))))
      (when client (ignore-errors (funcall (plist-get client :close))))
      (when acp-srv (ignore-errors (funcall (plist-get acp-srv :stop))))
      (when mock-llm (ignore-errors (funcall (plist-get mock-llm :close))))
      (when rt (when-let* ((d (plist-get rt :dispose))) (funcall d)))
      (delete-directory tmp t))))

(ert-deftest che-m2-acp-client-handles-subprocess-crash-cleanly ()
  "External ACP client invokes LIFO Fiber cleanup and propagates crash errors cleanly."
  (let* ((ctx (che-kernel-create-context "acpc"))
         (fib nil)
         (done nil)
         (conn nil))
    (unwind-protect
        (progn
          (setq fib
                (che-kernel-register
                 ctx (list :name 'acpc-test :provides '(acpc-test)
                           :activate (lambda (f)
                                       (setq conn
                                             (che-acp-client-connect
                                              "crash-child"
                                              '("/bin/sh" "-c" "IFS= read -r line || true; exit 42")
                                              (list :fiber f)
                                              (lambda (_c) (setq done t))))
                                       (list (cons 'acpc-test (lambda (&rest _) t)))))))
          (ignore fib)
          (let ((dl (+ (float-time) 3.0)))
            (while (and (not (and done (eq (che-acp-conn-status conn) 'crashed))) (< (float-time) dl))
              (che-host-drain-events 0.01)))
          (should done)
          (should (eq (che-acp-conn-status conn) 'crashed))
          (should (eql (che-acp-conn-exit-code conn) 42))
          (should (= (hash-table-count (che-acp-conn-pending conn)) 0)))
      (che-kernel-dispose-context ctx))))

(provide 'test-m2-daemon-acp)
;;; test-m2-daemon-acp.el ends here
