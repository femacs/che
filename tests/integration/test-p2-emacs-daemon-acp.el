;;; test-p2-emacs-daemon-acp.el --- P2 integration tests for Emacs tools, Daemon & ACP -*- lexical-binding: t; -*-

;;; Commentary:
;; Zero-quota offline integration acceptance covering:
;;   - All 6 reverse Emacs tools with full JSON Schemas + diff review apply + Work Shelf
;;   - Daemon generation UUID, monotonic seq SSE ring, ?after=<seq> catch-up,
;;     session.page cursor pagination, run.steer/queue/cancel/status, 409 stale generation
;;   - ACP session/update (thought, message, tool_call, tool_call_update) +
;;     bidirectional session/request_permission roundtrip + <200ms session/cancel

;;; Code:

(require 'ert)
(require 'cl-lib)
(require 'che)
(require 'che-host)
(require 'che-types)
(require 'che-session)
(require 'che-tools)
(require 'che-assembly-core)
(require 'che-assembly-daemon)
(require 'che-base-daemon)
(require 'che-base-acp-server)

(defun che-p2-test--http-raw (port req-str &optional wait-sec)
  "Send raw HTTP REQ-STR to 127.0.0.1:PORT and return accumulated response string."
  (let ((acc nil)
        (closed nil)
        (c nil))
    (setq c (che-host-tcp-connect
             "127.0.0.1" port
             (list
              :on-open (lambda (h) (funcall (plist-get h :send) req-str))
              :on-data (lambda (_h ch) (push ch acc))
              :on-close (lambda (_h _r) (setq closed t)))))
    (let ((dl (+ (float-time) (or wait-sec 2.0))))
      (while (and (not closed) (< (float-time) dl))
        (che-host-drain-events 0.02)
        (let ((joined (apply #'concat (nreverse (copy-sequence acc)))))
          (when (or (string-search "\r\n\r\n" joined)
                    (string-search "\n\n" joined))
            (let* ((sep (if (string-search "\r\n\r\n" joined)
                            (+ (string-search "\r\n\r\n" joined) 4)
                          (+ (string-search "\n\n" joined) 2)))
                   (hdr (substring joined 0 sep))
                   (body (substring joined sep))
                   (case-fold-search t))
              (when (and (string-match "Content-Length:[ \t]*\\([0-9]+\\)" hdr)
                         (>= (string-bytes body) (string-to-number (match-string 1 hdr))))
                (setq closed t)))))))
    (ignore-errors (funcall (plist-get c :close)))
    (apply #'concat (nreverse acc))))

(defun che-p2-test--rpc (port token method params &optional expected-gen)
  "Send JSON-RPC POST /rpc to 127.0.0.1:PORT and return (HTTP-STATUS . BODY-STR)."
  (let* ((obj `((jsonrpc . "2.0")
                (id . "r1")
                (method . ,method)
                (params . ,(or params (che-host-empty-object)))))
         (full (if expected-gen
                   (append obj (list (cons 'expected_generation expected-gen)))
                 obj))
         (body (che-host-json-encode full))
         (req (concat "POST /rpc HTTP/1.1\r\nHost: 127.0.0.1\r\n"
                      "Content-Type: application/json\r\n"
                      "Authorization: Bearer " token "\r\n"
                      "Content-Length: " (number-to-string (string-bytes body))
                      "\r\nConnection: close\r\n\r\n" body))
         (raw (che-p2-test--http-raw port req 3.0))
         (st (if (string-match "HTTP/1\\.[01] \\([0-9]+\\)" raw)
                 (string-to-number (match-string 1 raw))
               0))
         (sep (or (and (string-search "\r\n\r\n" raw) (+ (string-search "\r\n\r\n" raw) 4))
                  (and (string-search "\n\n" raw) (+ (string-search "\n\n" raw) 2))
                  0)))
    (cons st (substring raw sep))))

(ert-deftest che-p2-emacs-six-reverse-tools-schemas-and-diff-review ()
  "All 6 reverse Emacs tools expose JSON Schemas and diff review applies edits."
  (when (eq (che-host-kind) 'emacs)
    (require 'che-assembly-emacs-client)
    (require 'che-base-emacs-tools)
    (require 'che-base-emacs)
    (let* ((tmp (make-temp-file "che-p2-em-" t))
           (f (expand-file-name "demo.el" tmp))
           (rt (che-assembly-emacs-client-create (list :profile "p2e" :cwd tmp :root-dir tmp)))
           (reg (che-kernel-call (plist-get rt :kernel) 'tools 'registry))
           (names '("emacs_eval_read" "emacs_buffer_read" "emacs_diagnostics"
                    "emacs_jump" "emacs_diff_preview" "emacs_apply_diff_review")))
      (unwind-protect
          (progn
            (che-host-write-file f "(defun old-fn () 1)\n")
            ;; All 6 tools have non-nil object JSON Schemas
            (dolist (nm names)
              (let ((tl (che-tools-get reg nm)))
                (should tl)
                (should (listp (che-tool-parameters-schema tl)))
                (should (string= (che-types-alist-get (che-tool-parameters-schema tl) 'type) "object"))))
            ;; Interactive diff review buffer created when auto_apply is false
            (let ((r1 nil) (r2 nil))
              (che-tools-dispatch
               reg (che-tool-call-create
                    :id "dr1" :name "emacs_apply_diff_review"
                    :arguments `((path . ,f) (old_text . "old-fn") (new_text . "new-fn")))
               (list :cwd tmp) (lambda (r) (setq r1 r)))
              (should (and r1 (che-tool-result-ok r1)))
              (should (string-match-p "Diff review ready" (che-tool-result-content r1)))
              ;; Auto-apply commits edit cleanly
              (che-tools-dispatch
               reg (che-tool-call-create
                    :id "dr2" :name "emacs_apply_diff_review"
                    :arguments `((path . ,f) (old_text . "old-fn") (new_text . "new-fn")
                                 (auto_apply . t)))
               (list :cwd tmp) (lambda (r) (setq r2 r)))
              (should (and r2 (che-tool-result-ok r2)))
              (should (string-match-p "new-fn" (che-host-read-file f)))))
            ;; Work Shelf real unified diff buffer
            (let ((dbuf (che-base-emacs-ui--show-file-diff
                         f "update" 1 1 "--- demo.el\n+++ demo.el\n@@ -1,1 +1,1 @@\n-(defun old-fn () 1)\n+(defun new-fn () 1)\n")))
              (should (buffer-live-p dbuf))
              (with-current-buffer dbuf
                (should (string-match-p "@@ -1,1 \\+1,1 @@" (buffer-string))))
              (kill-buffer dbuf))
        (when-let* ((d (plist-get rt :dispose))) (funcall d))
        (delete-directory tmp t)))))

(ert-deftest che-p2-daemon-seq-catchup-pagination-run-ctrl-and-409 ()
  "Daemon provides generation fencing (409), seq SSE catch-up, session.page, and run.* RPC."
  (let* ((tmp (make-temp-file "che-p2-dm-" t))
         (rt (che-assembly-daemon-create (list :profile "p2d" :cwd tmp :root-dir tmp)))
         (handle (funcall (plist-get rt :start-daemon) (list :port 0 :keepalive-sec 60)))
         (port (plist-get handle :port))
         (tok (plist-get handle :token))
         (gen (plist-get handle :generation))
         (bcast (plist-get handle :broadcast)))
    (unwind-protect
        (progn
          ;; 1. health exposes generation UUID, pid, and cwd
          (let* ((h (che-p2-test--rpc port tok "health" nil))
                 (res (che-types-alist-get (che-host-json-decode (cdr h)) 'result)))
            (should (= (car h) 200))
            (should (string= (che-types-alist-get res 'generation) gen))
            (should (integerp (che-types-alist-get res 'pid)))
            (should (stringp (che-types-alist-get res 'cwd))))
          ;; 2. 409 Conflict via BOTH body expected_generation AND HTTP header X-Che-Generation
          (let ((stale (che-p2-test--rpc port tok "session.create" '((title . "bad")) "gen-stale-000")))
            (should (= (car stale) 409))
            (should (string-match-p "stale_generation" (cdr stale))))
          (let* ((body (che-host-json-encode '((jsonrpc . "2.0") (id . "hg") (method . "session.create") (params . ((title . "hdrbad"))))))
                 (raw (che-p2-test--http-raw
                       port
                       (concat "POST /rpc HTTP/1.1\r\nHost: 127.0.0.1\r\n"
                               "Content-Type: application/json\r\n"
                               "Authorization: Bearer " tok "\r\n"
                               "X-Che-Generation: hdr-stale-999\r\n"
                               "Content-Length: " (number-to-string (string-bytes body))
                               "\r\nConnection: close\r\n\r\n" body)
                       2.0)))
            (should (string-match-p "HTTP/1\\.1 409" raw))
            (should (string-match-p "stale_generation" raw)))
          ;; 3. Create session (idempotent), get, rename, list runtime_state, append 5 entries, verify session.page
          (let* ((cr (che-p2-test--rpc port tok "session.create"
                                       '((title . "paged") (provider . "deepseek")
                                         (model . "deepseek-reasoner") (idempotency_key . "idem-c1"))
                                       gen))
                 (cr-dup (che-p2-test--rpc port tok "session.create"
                                           '((title . "paged") (idempotency_key . "idem-c1"))
                                           gen))
                 (sid (che-types-alist-get (che-types-alist-get (che-host-json-decode (cdr cr)) 'result) 'session_id))
                 (sid-dup (che-types-alist-get (che-types-alist-get (che-host-json-decode (cdr cr-dup)) 'result) 'session_id))
                 (sdir (expand-file-name sid (che-config-profile-subdir "p2d" "sessions" tmp)))
                 (sess (che-session-open sdir tmp)))
            (should (string= sid sid-dup))
            (let* ((rn (che-p2-test--rpc port tok "session.rename" `((session_id . ,sid) (title . "renamed-paged")) gen))
                   (rn-res (che-types-alist-get (che-host-json-decode (cdr rn)) 'result))
                   (gt (che-p2-test--rpc port tok "session.get" `((session_id . ,sid))))
                   (gt-res (che-types-alist-get (che-host-json-decode (cdr gt)) 'result))
                   (ls (che-p2-test--rpc port tok "session.list" '((cursor . 0) (limit . 10))))
                   (ls-res (che-types-alist-get (che-host-json-decode (cdr ls)) 'result)))
              (should (= (car rn) 200))
              (should (string= (che-types-alist-get rn-res 'title) "renamed-paged"))
              (should (= (car gt) 200))
              (should (string= (che-types-alist-get gt-res 'title) "renamed-paged"))
              (should (string= (che-types-alist-get gt-res 'runtime_state) "idle"))
              (should (eq (che-types-alist-get gt-res 'live_receiver) t))
              (should (= (car ls) 200))
              (should (>= (che-types-alist-get ls-res 'total) 1)))
            (dotimes (i 5)
              (che-session-append sess 'user `((text . ,(format "msg-%d" i)))))
            (let* ((p1 (che-p2-test--rpc port tok "session.page" `((session_id . ,sid) (cursor . 0) (limit . 3))))
                   (r1 (che-types-alist-get (che-host-json-decode (cdr p1)) 'result))
                   (next (che-types-alist-get r1 'next_cursor)))
              (should (= (car p1) 200))
              (should (= (length (che-types-alist-get r1 'entries)) 3))
              (should (= next 3))
              (should (eq (che-types-alist-get r1 'has_more) t))
              (should (integerp (che-types-alist-get r1 'as_of_seq)))
              (let* ((p2 (che-p2-test--rpc port tok "session.page" `((session_id . ,sid) (after . 2) (limit . 10))))
                     (r2 (che-types-alist-get (che-host-json-decode (cdr p2)) 'result)))
                (should (= (car p2) 200))
                (should (= (length (che-types-alist-get r2 'entries)) 3))
                (should (eq (che-types-alist-get r2 'has_more) :false))
                (should (eq (che-types-alist-get r2 'next_cursor) :null)))))
          ;; 4. Monotonic seq SSE event ring (1..20) + GET /events?after=5 exact 6..20 + rich payload
          (dotimes (i 20)
            (funcall bcast (list :type 'tool_output_delta
                                 :text (format "ev-%d" (1+ i))
                                 :stream 'stdout
                                 :call-id (format "c%d" (1+ i))
                                 :run-id "r1" :session-id "s1")))
          (let* ((sse-raw (che-p2-test--http-raw
                           port
                           (concat "GET /events?after=5 HTTP/1.1\r\nHost: 127.0.0.1\r\n"
                                   "Authorization: Bearer " tok "\r\n\r\n")
                           0.3)))
            (should-not (string-match-p "\"text\":\"ev-5\"" sse-raw))
            (should (string-match-p "id: 6" sse-raw))
            (should (string-match-p "\"text\":\"ev-6\"" sse-raw))
            (should (string-match-p "\"stream\":\"stdout\"" sse-raw))
            (should (string-match-p "id: 20" sse-raw))
            (should (string-match-p "\"text\":\"ev-20\"" sse-raw)))
          ;; 4b. Persistent seq survives daemon restart
          (funcall (plist-get handle :stop))
          (setq handle (funcall (plist-get rt :start-daemon) (list :port 0 :keepalive-sec 60))
                port (plist-get handle :port)
                tok (plist-get handle :token)
                gen (plist-get handle :generation)
                bcast (plist-get handle :broadcast))
          (funcall bcast (list :type 'text_delta :text "after-restart" :run-id "r2" :session-id "s1"))
          (let ((sse-r (che-p2-test--http-raw
                        port
                        (concat "GET /events?after=19 HTTP/1.1\r\nHost: 127.0.0.1\r\n"
                                "Authorization: Bearer " tok "\r\n\r\n")
                        0.3)))
            (should (string-match-p "id: 20" sse-r))
            (should (string-match-p "id: 21" sse-r))
            (should (string-match-p "\"text\":\"after-restart\"" sse-r)))
          ;; 5. run.start / run.status / run.steer / run.queue / run.cancel via delayed mock server
          (let ((held nil)
                (mock-srv nil))
            (unwind-protect
                (progn
                  (setq mock-srv
                        (che-host-tcp-listen
                         "127.0.0.1" 0
                         (list :on-data (lambda (conn _d) (push conn held)))))
                  (let* ((rs (che-p2-test--rpc
                              port tok "run.start"
                              `((prompt . "wait")
                                (provider . "openai")
                                (model . "gpt-test")
                                (api_key . "k")
                                (idempotency_key . "idem-r1")
                                (base_url . ,(format "http://127.0.0.1:%d" (plist-get mock-srv :port))))
                              gen))
                         (rs-dup (che-p2-test--rpc
                                  port tok "run.start"
                                  `((prompt . "wait") (idempotency_key . "idem-r1"))
                                  gen))
                         (rs-res (che-types-alist-get (che-host-json-decode (cdr rs)) 'result))
                         (rid (che-types-alist-get rs-res 'run_id))
                         (rs-sid (che-types-alist-get rs-res 'session_id))
                         (rid-dup (che-types-alist-get
                                   (che-types-alist-get (che-host-json-decode (cdr rs-dup)) 'result)
                                   'run_id)))
                    (should (= (car rs) 200))
                    (should (stringp rid))
                    (should (string= rid rid-dup))
                    (should (= (car (che-p2-test--rpc port tok "run.status" `((run_id . ,rid)))) 200))
                    (should (= (car (che-p2-test--rpc port tok "run.steer" `((session_id . ,rs-sid) (text . "hint")) gen)) 200))
                    (should (= (car (che-p2-test--rpc port tok "run.queue" `((run_id . ,rid) (text . "next")) gen)) 200))
                    (let ((cr (che-p2-test--rpc port tok "run.cancel" `((run_id . ,rid)) gen)))
                      (should (= (car cr) 200))
                      (should (string-match-p "cancelled" (cdr cr))))))
              (dolist (c held) (ignore-errors (funcall (plist-get c :close))))
              (when mock-srv (funcall (plist-get mock-srv :close))))))
      (funcall (plist-get handle :stop))
      (when-let* ((d (plist-get rt :dispose))) (funcall d))
      (delete-directory tmp t))))

(ert-deftest che-p2-acp-full-updates-bidirectional-permission-and-cancel ()
  "ACP emits thought/tool session/update events and roundtrips session/request_permission."
  (let* ((tmp (make-temp-file "che-p2-acp-" t))
         (mock nil)
         (step 0)
         (conns (make-hash-table :test 'eq))
         (emitted nil)
         (send-fn (lambda (line) (push line emitted)))
         (rt (che-assembly-core-create (list :profile "p2a" :cwd tmp :root-dir tmp))))
    (unwind-protect
        (progn
          ;; Mock OpenAI SSE emitting thinking + bash tool call + final reply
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
                                                   '((choices . [((delta . ((reasoning_content . "planning"))))]))))
                                          (format "data: %s\n\n"
                                                  (che-host-json-encode
                                                   `((choices . [((delta . ((tool_calls . [((index . 0)
                                                                                            (id . "tc1")
                                                                                            (function . ((name . "bash")
                                                                                                         (arguments . "{\"command\":\"echo perm_ok\"}"))))]))))]))))
                                          (format "data: %s\n\n"
                                                  (che-host-json-encode
                                                   `((choices . [((delta . ,(che-host-empty-object)) (finish_reason . "tool_calls"))]))))
                                          "data: [DONE]\n\n")
                                       (concat
                                        (format "data: %s\n\n"
                                                (che-host-json-encode
                                                 '((choices . [((delta . ((content . "acp_bidir_done"))))]))))
                                        "data: [DONE]\n\n"))))
                                (funcall (plist-get conn :send)
                                         (concat "HTTP/1.1 200 OK\r\nContent-Type: text/event-stream\r\n"
                                                 "Content-Length: " (number-to-string (string-bytes sse))
                                                 "\r\nConnection: close\r\n\r\n" sse))
                                (funcall (plist-get conn :close))))))))))))
          (let* ((acp-rt (append (list :acp-loop-opts
                                       (list :provider "openai" :model "gpt-test" :api-key "k"
                                             :base-url (format "http://127.0.0.1:%d" (plist-get mock :port))))
                                 rt))
                 (state (che-base-acp-create-server-state acp-rt)))
            ;; Create session and switch to `default' so bash requires permission!
            (che-base-acp-handle-message
             state '((jsonrpc . "2.0") (id . 1) (method . "session/new") (params . nil)) send-fn)
            (let* ((new-resp (che-host-json-decode (car emitted)))
                   (sid (che-types-alist-get (che-types-alist-get new-resp 'result) 'sessionId)))
              (che-base-acp-handle-message
               state `((jsonrpc . "2.0") (id . 2) (method . "session/set_mode")
                       (params . ((sessionId . ,sid) (modeId . "default"))))
               send-fn)
              ;; Start prompt -> waits on outbound session/request_permission!
              (che-base-acp-handle-message
               state `((jsonrpc . "2.0") (id . 3) (method . "session/prompt")
                       (params . ((sessionId . ,sid) (prompt . "run bash"))))
               send-fn)
              ;; Drain until server emits session/request_permission
              (let ((dl (+ (float-time) 5.0))
                    (perm-req-id nil))
                (while (and (not perm-req-id) (< (float-time) dl))
                  (che-host-drain-events 0.02)
                  (dolist (line emitted)
                    (when (string-match-p "session/request_permission" line)
                      (let ((obj (che-host-json-decode line)))
                        (setq perm-req-id (che-types-alist-get obj 'id))))))
                (should perm-req-id)
                ;; Respond with allow!
                (che-base-acp-handle-message
                 state `((jsonrpc . "2.0") (id . ,perm-req-id)
                         (result . ((outcome . ((decision . "allow"))))))
                 send-fn))
              ;; Wait for final end_turn reply
              (let ((dl (+ (float-time) 6.0))
                    (all-txt ""))
                (while (and (not (string-match-p "acp_bidir_done" all-txt)) (< (float-time) dl))
                  (che-host-drain-events 0.02)
                  (setq all-txt (apply #'concat (nreverse (copy-sequence emitted)))))
                (should (string-match-p "agent_thought_chunk" all-txt))
                (should (string-match-p "tool_call" all-txt))
                (should (string-match-p "tool_call_update" all-txt))
                (should (string-match-p "acp_bidir_done" all-txt)))
              ;; Test <200ms session/cancel while blocked on pending session/request_permission!
              (setq step 0
                    emitted nil)
              (che-base-acp-handle-message
               state `((jsonrpc . "2.0") (id . 4) (method . "session/prompt")
                       (params . ((sessionId . ,sid) (prompt . "cancel during perm"))))
               send-fn)
              (let ((dl (+ (float-time) 5.0))
                    (got-perm nil))
                (while (and (not got-perm) (< (float-time) dl))
                  (che-host-drain-events 0.02)
                  (dolist (line emitted)
                    (when (string-match-p "session/request_permission" line)
                      (setq got-perm t))))
                (should got-perm)
                (should (= (hash-table-count (plist-get state :pending-permissions)) 1))
                (let ((t0 (che-host-now-ms)))
                  (che-base-acp-handle-message
                   state `((jsonrpc . "2.0") (id . 5) (method . "session/cancel")
                           (params . ((sessionId . ,sid))))
                   send-fn)
                  (let ((elapsed (- (che-host-now-ms) t0)))
                    (should (< elapsed 200))))
                (should (= (hash-table-count (plist-get state :pending-permissions)) 0))
                (should (null (gethash sid (plist-get state :active-runs))))))))
      (when mock (funcall (plist-get mock :close)))
      (when-let* ((d (plist-get rt :dispose))) (funcall d))
      (delete-directory tmp t))))

(provide 'test-p2-emacs-daemon-acp)
;;; test-p2-emacs-daemon-acp.el ends here
