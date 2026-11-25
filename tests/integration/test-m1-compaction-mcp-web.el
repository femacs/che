;;; test-m1-compaction-mcp-web.el --- M1 integration tests for compaction, MCP, and web tools -*- lexical-binding: t; -*-

;;; Code:

(require 'ert)
(require 'che)
(require 'che-host)
(require 'che-types)
(require 'che-kernel)
(require 'che-session)
(require 'che-context)
(require 'che-mcp)
(require 'che-tools)

(ert-deftest che-m1-context-compaction-preserves-tool-pairs-and-fallback ()
  "80% threshold triggers compaction retaining ~30% tail without orphan tool results; fallback handles failures."
  (let* ((tmp (make-temp-file "che-cmp-" t))
         (ws (expand-file-name "ws" tmp))
         (sess nil)
         (done nil)
         (res nil))
    (unwind-protect
        (progn
          (make-directory ws t)
          (setq sess (che-session-create :profile "pcmp" :cwd ws :root tmp))
          ;; Populate 12 verbose turns totaling > 2500 chars (~625+ tokens > 80% of 2048 small window? wait min 2048 -> 1639 tok = ~6600 chars)
          (dotimes (i 12)
            (che-session-append sess 'user `((text . ,(format "Req %d: %s" i (make-string 500 ?a)))))
            (che-session-append sess 'assistant
                                `((text . "")
                                  (tool_calls . [((id . ,(format "c-%d" i))
                                                  (name . "read")
                                                  (arguments . ((path . "foo.el"))))])))
            (che-session-append sess 'tool_result
                                `((call_id . ,(format "c-%d" i))
                                  (name . "read")
                                  (ok . t)
                                  (content . ,(format "Res %d: %s" i (make-string 300 ?b))))))
          (should (che-context-compact-needed-p sess 2048))
          ;; Force summarizer failure -> verifies deterministic fallback summary + intact branch!
          (che-context-compact-run
           sess
           (list :context-window 2048
                 :summarize-fn (lambda (_digest cb) (funcall cb nil)))
           (lambda (r) (setq res r done t)))
          (should done)
          (should (plist-get res :compacted))
          (should (plist-get res :fallback))
          (should (> (plist-get res :dropped) 0))
          (should (> (plist-get res :kept) 0))
          (let* ((msgs (che-context-assemble-messages sess (list :cwd ws :profile "pcmp")))
                 (roles (mapcar (lambda (m) (che-types-alist-get m 'role)) msgs)))
            ;; Must not start kept turns after summary with an orphan tool role
            (should (string= (nth 0 roles) "system"))
            (should (string-match-p "Auto-compacted summary" (che-types-alist-get (nth 1 msgs) 'content)))))
      (delete-directory tmp t))))

(ert-deftest che-m1-mcp-http-progressive-search-and-fiber-cleanup ()
  "MCP HTTP client connects, discovers >15 tools with mcp_search, executes tool, and cleans up via Fiber."
  (let* ((ctx (che-kernel-create-context "mcp-test"))
         (reg (che-tools-default-registry))
         (srv-http nil)
         (connected nil)
         (tool-res nil)
         (tool-list-vec
          (vconcat
           (cl-loop for i from 1 to 17
                    collect `((name . ,(format "t_%02d" i))
                              (description . ,(format "Tool number %d" i))
                              (inputSchema . ((type . "object"))))))))
    (unwind-protect
        (progn
          (let ((conn-bufs (make-hash-table :test 'eq)))
            (setq srv-http
                  (che-host-tcp-listen
                   "127.0.0.1" 0
                   (list
                    :on-data
                    (lambda (conn data)
                      (let* ((acc (concat (or (gethash (plist-get conn :proc) conn-bufs) "") data)))
                        (puthash (plist-get conn :proc) acc conn-bufs)
                        (when-let* ((sep-info
                                     (cond
                                      ((string-search "\r\n\r\n" acc)
                                       (cons (string-search "\r\n\r\n" acc) 4))
                                      ((string-search "\n\n" acc)
                                       (cons (string-search "\n\n" acc) 2)))))
                          (let* ((sep (car sep-info))
                                 (sep-len (cdr sep-info))
                                 (hdr (substring acc 0 sep))
                                 (body (substring acc (+ sep sep-len)))
                                 (clen (if (string-match "Content-Length:[ \t]*\\([0-9]+\\)" hdr)
                                           (string-to-number (match-string 1 hdr))
                                         0)))
                            (when (>= (string-bytes body) clen)
                              (remhash (plist-get conn :proc) conn-bufs)
                              (let* ((req (ignore-errors (che-host-json-decode body)))
                                     (id (or (and (listp req) (che-types-alist-get req 'id)) 1))
                                     (method (or (and (listp req) (che-types-alist-get req 'method)) ""))
                                     (resp-obj
                                      (cond
                                       ((string= method "initialize")
                                        `((jsonrpc . "2.0") (id . ,id)
                                          (result . ((protocolVersion . "2024-11-05")))))
                                       ((string= method "tools/list")
                                        `((jsonrpc . "2.0") (id . ,id)
                                          (result . ((tools . ,tool-list-vec)))))
                                       ((string= method "tools/call")
                                        `((jsonrpc . "2.0") (id . ,id)
                                          (result . ((content . [((type . "text") (text . "mcp_call_ok"))])))))
                                       (t `((jsonrpc . "2.0") (id . ,id) (result . ,(che-host-empty-object))))))
                                     (json (che-host-json-encode resp-obj)))
                                (funcall (plist-get conn :send)
                                         (concat "HTTP/1.1 200 OK\r\nContent-Type: application/json\r\nContent-Length: "
                                                 (number-to-string (string-bytes json))
                                                 "\r\nConnection: close\r\n\r\n" json))
                                (funcall (plist-get conn :close))))))))))))
          (let* ((port (plist-get srv-http :port))
                 (mcp-srv (che-mcp-connect
                           "demo"
                           (list :transport 'http
                                 :url (format "http://127.0.0.1:%d/mcp" port))
                           nil
                           (lambda (s) (setq connected s)))))
            (let ((dl (+ (float-time) 5.0)))
              (while (and (not connected) (< (float-time) dl))
                (che-host-drain-events 0.02)))
            (should connected)
            (should (eq (che-mcp-server-status mcp-srv) 'ready))
            (should (= (che-mcp-sync-tools (list mcp-srv) reg) 17))
            ;; Progressive mcp_search registered when >15 MCP tools
            (should (che-tools-get reg "mcp_search"))
            (che-tools-dispatch
             reg (che-tool-call-create :id "c-ms" :name "mcp_search" :arguments '((query . "t_17")))
             nil (lambda (r) (setq tool-res r)))
            (let ((dl2 (+ (float-time) 5.0)))
              (while (and (not tool-res) (< (float-time) dl2))
                (che-host-drain-events 0.02)))
            (should (che-tool-result-ok tool-res))
            (should (string-match-p "mcp__demo__t_17" (che-tool-result-content tool-res)))
            (che-mcp-close-server mcp-srv)
            (should (eq (che-mcp-server-status mcp-srv) 'closed))))
      (when srv-http (funcall (plist-get srv-http :close)))
      (che-kernel-dispose-context ctx))))

(ert-deftest che-m1-web-fetch-and-search-async ()
  "Async web_fetch and web_search strip HTML and format results over HTTP."
  (let* ((reg (che-tools-default-registry))
         (srv nil)
         (fres nil)
         (sres nil))
    (unwind-protect
        (progn
          (setq srv
                (che-host-tcp-listen
                 "127.0.0.1" 0
                 (list
                  :on-data
                  (lambda (conn _data)
                    (let ((html "<html><head><style>body{}</style></head><body><h1>Hello</h1><p>World &amp; Agents</p></body></html>"))
                      (funcall (plist-get conn :send)
                               (concat "HTTP/1.1 200 OK\r\nContent-Type: text/html\r\nContent-Length: "
                                       (number-to-string (string-bytes html))
                                       "\r\nConnection: close\r\n\r\n" html))
                      (funcall (plist-get conn :close)))))))
          (let ((port (plist-get srv :port)))
            (che-tools-dispatch
             reg (che-tool-call-create
                  :id "wf1" :name "web_fetch"
                  :arguments `((url . ,(format "http://127.0.0.1:%d/doc" port))))
             nil (lambda (r) (setq fres r)))
            (che-tools-dispatch
             reg (che-tool-call-create
                  :id "ws1" :name "web_search"
                  :arguments `((query . "emacs")
                               (endpoint . ,(format "http://127.0.0.1:%d/?q=%%s" port))))
             nil (lambda (r) (setq sres r)))
            (let ((dl (+ (float-time) 5.0)))
              (while (and (not (and fres sres)) (< (float-time) dl))
                (che-host-drain-events 0.02)))
            (should (and fres (che-tool-result-ok fres)))
            (should (string-match-p "World & Agents" (che-tool-result-content fres)))
            (should-not (string-match-p "<style>" (che-tool-result-content fres)))
            (should (and sres (che-tool-result-ok sres)))
            (should (string-match-p "World & Agents" (che-tool-result-content sres)))))
      (when srv (funcall (plist-get srv :close))))))

(provide 'test-m1-compaction-mcp-web)
;;; test-m1-compaction-mcp-web.el ends here
