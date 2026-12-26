;;; che-mcp.el --- Full-async stdio & Streamable HTTP MCP Client -*- lexical-binding: t; -*-

;;; Commentary:
;; Asynchronous Model Context Protocol (MCP) client supporting stdio subprocess
;; servers and HTTP JSON-RPC servers.  Mounts into `che-kernel' with owned
;; LIFO cleanup effects, registers discovered tools into `che-tools', and enables
;; progressive `mcp_search' discovery when active MCP tools exceed 15.

;;; Code:

(require 'cl-lib)
(require 'che-host)
(require 'che-types)
(require 'che-kernel)
(require 'che-tools)

(defconst che-mcp-progressive-threshold 15
  "Register `mcp_search' progressive discovery above this tool count.")

(defconst che-mcp-default-timeout 30.0
  "Default timeout in seconds for MCP JSON-RPC requests.")

(cl-defstruct (che-mcp-server (:constructor che-mcp-server-create))
  name
  transport     ; 'stdio | 'http
  spec          ; plist (:argv :url :headers :cwd :timeout)
  proc          ; che-host-spawn handle for stdio
  pending       ; hash-table id -> plist (:cb fn :timer tmr)
  next-id
  buf
  session-id    ; optional Mcp-Session-Id from Streamable HTTP server
  tools         ; list of discovered tool alists
  status)       ; 'connecting | 'ready | 'closed | 'error

(defun che-mcp--jsonrpc-req (id method &optional params)
  "Encode one JSON-RPC 2.0 request line for ID, METHOD, and PARAMS."
  (let ((obj (list (cons 'jsonrpc "2.0")
                   (cons 'id id)
                   (cons 'method method))))
    (when params
      (setq obj (append obj (list (cons 'params params)))))
    (che-host-json-encode obj)))

(defun che-mcp--jsonrpc-notification (method &optional params)
  "Encode one JSON-RPC 2.0 notification line (without `id')."
  (let ((obj (list (cons 'jsonrpc "2.0")
                   (cons 'method method))))
    (when params
      (setq obj (append obj (list (cons 'params params)))))
    (che-host-json-encode obj)))

(defun che-mcp--parse-http-body (raw)
  "Extract JSON response string from plain JSON or multi-line SSE RAW body."
  (let ((trimmed (string-trim (or raw ""))))
    (cond
     ((string-empty-p trimmed) "")
     ((or (string-prefix-p "{" trimmed) (string-prefix-p "[" trimmed)) trimmed)
     (t
      (let ((events (split-string trimmed "\r?\n\r?\n" t))
            (last-json nil))
        (dolist (ev events)
          (let ((data-lines nil))
            (dolist (ln (split-string ev "\r?\n"))
              (when (string-prefix-p "data:" ln)
                (push (string-trim (substring ln 5)) data-lines)))
            (when data-lines
              (let ((joined (mapconcat #'identity (nreverse data-lines) "\n")))
                (when (and (not (string-empty-p joined))
                           (not (string= joined "[DONE]")))
                  (setq last-json joined))))))
        (or last-json trimmed))))))

(defun che-mcp--dispatch-response (srv msg)
  "Route incoming JSON-RPC response alist MSG on SRV."
  (let ((id (che-types-alist-get msg 'id)))
    (when-let* ((entry (and id (gethash id (che-mcp-server-pending srv)))))
      (remhash id (che-mcp-server-pending srv))
      (let ((cb (if (listp entry) (plist-get entry :cb) entry))
            (tmr (and (listp entry) (plist-get entry :timer))))
        (when tmr (che-host-timer-cancel tmr))
        (when cb (funcall cb msg))))))

(defun che-mcp-notify (srv method &optional params)
  "Send a JSON-RPC 2.0 notification METHOD with PARAMS on SRV (no reply)."
  (let ((payload (che-mcp--jsonrpc-notification method params)))
    (if (eq (che-mcp-server-transport srv) 'stdio)
        (let ((proc (che-mcp-server-proc srv)))
          (when (and proc (funcall (plist-get proc :live-p)))
            (funcall (plist-get proc :send) (concat payload "\n"))))
      (let* ((spec (che-mcp-server-spec srv))
             (url (plist-get spec :url))
             (sid (che-mcp-server-session-id srv))
             (hdrs (append '(("Content-Type" . "application/json")
                             ("Accept" . "application/json, text/event-stream"))
                           (when (and (stringp sid) (not (string-empty-p sid)))
                             (list (cons "Mcp-Session-Id" sid)))
                           (plist-get spec :headers))))
        (when (and (stringp url) (not (string-empty-p url)))
          (che-host-http-stream
           (list :url url :method "POST" :headers hdrs :body payload
                 :first-byte-timeout 5 :idle-timeout 5)
           (lambda (_st resp-hdrs)
             (when-let* ((new-sid (and (listp resp-hdrs) (cdr (assoc "mcp-session-id" resp-hdrs)))))
               (when (and (stringp new-sid) (not (string-empty-p new-sid)))
                 (setf (che-mcp-server-session-id srv) new-sid))))
           #'ignore #'ignore #'ignore)))))
  t)

(defun che-mcp-request (srv method params done-fn &optional timeout-sec)
  "Send async JSON-RPC request METHOD with PARAMS on SRV, invoking DONE-FN."
  (let* ((id (setf (che-mcp-server-next-id srv) (1+ (che-mcp-server-next-id srv))))
         (payload (che-mcp--jsonrpc-req id method params))
         (tsec (or timeout-sec
                   (plist-get (che-mcp-server-spec srv) :timeout)
                   che-mcp-default-timeout))
         (timer nil)
         (resolve (lambda (resp)
                    (when timer
                      (che-host-timer-cancel timer)
                      (setq timer nil))
                    (funcall done-fn resp))))
    (setq timer
          (che-host-timer-after
           tsec
           (lambda ()
             (when-let* ((entry (gethash id (che-mcp-server-pending srv))))
               (remhash id (che-mcp-server-pending srv))
               (let ((cb (if (listp entry) (plist-get entry :cb) entry)))
                 (when cb
                   (funcall cb `((error . ((message . ,(format "MCP request timed out (%s)" method))))))))))))
    (puthash id (list :cb resolve :timer timer) (che-mcp-server-pending srv))
    (if (eq (che-mcp-server-transport srv) 'stdio)
        (let ((proc (che-mcp-server-proc srv)))
          (if (and proc (funcall (plist-get proc :live-p)))
              (funcall (plist-get proc :send) (concat payload "\n"))
            (remhash id (che-mcp-server-pending srv))
            (funcall resolve `((error . ((message . "MCP stdio server not live")))))))
      ;; Streamable HTTP transport
      (let* ((spec (che-mcp-server-spec srv))
             (url (plist-get spec :url))
             (sid (che-mcp-server-session-id srv))
             (hdrs (append '(("Content-Type" . "application/json")
                             ("Accept" . "application/json, text/event-stream"))
                           (when (and (stringp sid) (not (string-empty-p sid)))
                             (list (cons "Mcp-Session-Id" sid)))
                           (plist-get spec :headers)))
             (acc nil))
        (che-host-http-stream
         (list :url url :method "POST" :headers hdrs :body payload)
         (lambda (_st resp-hdrs)
           (when-let* ((new-sid (and (listp resp-hdrs) (cdr (assoc "mcp-session-id" resp-hdrs)))))
             (when (and (stringp new-sid) (not (string-empty-p new-sid)))
               (setf (che-mcp-server-session-id srv) new-sid))))
         (lambda (chunk) (push chunk acc))
         (lambda ()
           (remhash id (che-mcp-server-pending srv))
           (let ((raw (che-mcp--parse-http-body (apply #'concat (nreverse acc)))))
             (condition-case err
                 (funcall resolve (che-host-json-decode raw))
               (error
                (funcall resolve `((error . ((message . ,(error-message-string err))))))))))
         (lambda (err)
           (remhash id (che-mcp-server-pending srv))
           (funcall resolve `((error . ((message . ,(or (plist-get err :message)
                                                        "MCP HTTP error"))))))))))))

(defun che-mcp-close-server (srv)
  "Cleanly close MCP server handle SRV."
  (setf (che-mcp-server-status srv) 'closed)
  (when-let* ((proc (che-mcp-server-proc srv)))
    (ignore-errors (funcall (plist-get proc :kill)))
    (setf (che-mcp-server-proc srv) nil))
  (maphash (lambda (_k entry)
             (let ((cb (if (listp entry) (plist-get entry :cb) entry))
                   (tmr (and (listp entry) (plist-get entry :timer))))
               (when tmr (che-host-timer-cancel tmr))
               (when cb (funcall cb '((error . ((message . "MCP server closed"))))))))
           (che-mcp-server-pending srv))
  (clrhash (che-mcp-server-pending srv))
  t)

(defun che-mcp--handle-stdio-chunk (srv chunk)
  "Buffer CHUNK from stdio MCP server SRV and parse newline JSON-RPC messages."
  (setf (che-mcp-server-buf srv) (concat (or (che-mcp-server-buf srv) "") chunk))
  (let ((buf (che-mcp-server-buf srv))
        (pos 0))
    (while (string-match "\n" buf pos)
      (let* ((mbeg (match-beginning 0))
             (mend (match-end 0))
             (line (string-trim (substring buf pos mbeg))))
        (setq pos mend)
        (unless (string-empty-p line)
          (condition-case nil
              (let ((msg (che-host-json-decode line)))
                (when (listp msg)
                  (che-mcp--dispatch-response srv msg)))
            (error nil)))))
    (setf (che-mcp-server-buf srv) (substring buf pos))))

(defun che-mcp-connect (name spec &optional fiber done-fn)
  "Connect asynchronously to MCP server NAME described by SPEC plist.
SPEC keys: :transport (`stdio'|`http'), :argv, :cwd, :url, :headers.
Registers cleanup on optional kernel FIBER and calls DONE-FN with SRV."
  (let* ((tr (or (plist-get spec :transport)
                 (if (plist-get spec :url) 'http 'stdio)))
         (srv (che-mcp-server-create
               :name name :transport tr :spec spec
               :pending (make-hash-table :test 'eql)
               :next-id 0 :buf "" :status 'connecting)))
    (when fiber
      (che-kernel-effect fiber (format "mcp:%s" name)
                         (lambda () (che-mcp-close-server srv))))
    (when (eq tr 'stdio)
      (setf (che-mcp-server-proc srv)
            (che-host-spawn
             (list :argv (plist-get spec :argv)
                   :cwd (or (plist-get spec :cwd) default-directory))
             (lambda (chunk) (che-mcp--handle-stdio-chunk srv chunk))
             #'ignore
             (lambda (_code _st) (che-mcp-close-server srv)))))
    ;; Perform initialize -> tools/list handshake
    (che-mcp-request
     srv "initialize"
     `((protocolVersion . "2024-11-05")
       (capabilities . ,(che-host-empty-object))
       (clientInfo . ((name . "che") (version . "0.1.0"))))
       (lambda (init-resp)
         (if (che-types-alist-get init-resp 'error)
             (progn
               (setf (che-mcp-server-status srv) 'error)
               (when done-fn (funcall done-fn srv)))
           (che-mcp-notify srv "notifications/initialized")
           (che-mcp-request
            srv "tools/list" nil
            (lambda (list-resp)
              (let* ((res (che-types-alist-get list-resp 'result))
                     (raw-tools (and (listp res) (che-types-alist-get res 'tools)))
                     (tools (if (vectorp raw-tools) (append raw-tools nil) raw-tools)))
                (setf (che-mcp-server-tools srv) tools
                      (che-mcp-server-status srv) 'ready)
                (when done-fn (funcall done-fn srv))))))))
    srv))

(defun che-mcp--make-tool-struct (srv sname orig-name full-name desc schema)
  "Build a `che-tool' struct forwarding calls to MCP server SRV."
  (let ((cur-srv srv)
        (tname orig-name))
    (che-tool-create
     :name full-name
     :description (format "[MCP:%s] %s" sname desc)
     :parameters-schema schema
     :concurrency 'serial
     :read-only-p nil
     :risk 'normal
     :fn (lambda (call-id args _ctx done-fn)
           (che-mcp-request
            cur-srv "tools/call"
            `((name . ,tname)
              (arguments . ,(or args (che-host-empty-object))))
            (lambda (resp)
              (let* ((err (che-types-alist-get resp 'error))
                     (res (che-types-alist-get resp 'result))
                     (content (and (listp res) (che-types-alist-get res 'content)))
                     (is-err (or err (and (listp res) (eq (che-types-alist-get res 'isError) t))))
                     (txt (cond
                           (err (format "MCP error: %s" (or (che-types-alist-get err 'message) err)))
                           ((listp content)
                            (mapconcat (lambda (c) (or (che-types-alist-get c 'text) ""))
                                       content "\n"))
                           (t (che-host-json-encode (or res (che-host-empty-object)))))))
                (funcall done-fn
                         (che-tool-result-create
                          :call-id call-id :name full-name
                          :ok (not is-err) :content txt)))))))))

(defun che-mcp-sync-tools (servers registry &optional publisher)
  "Register discovered MCP tools from SERVERS into REGISTRY via PUBLISHER.
Above `che-mcp-progressive-threshold' (15), defers concrete tools and
registers only `mcp_search' and `mcp_activate'.
Returns the total number of discovered MCP tools."
  (let ((tool-registry (make-hash-table :test 'equal))
        (publish (or publisher (che-tools-publisher registry nil)))
        (all-entries nil)
        (deferred-map (make-hash-table :test 'equal)))
    (dolist (srv servers)
      (let ((sname (che-mcp-server-name srv)))
        (dolist (td (che-mcp-server-tools srv))
          (let* ((tname (or (che-types-alist-get td 'name) "tool"))
                 (full-name (format "mcp__%s__%s" sname tname))
                 (desc (or (che-types-alist-get td 'description) ""))
                 (schema (or (che-types-alist-get td 'inputSchema)
                             (che-host-empty-object)))
                 (tool-obj (che-mcp--make-tool-struct srv sname tname full-name desc schema)))
            (when (gethash full-name deferred-map)
              (error "Duplicate server tool: %s" full-name))
            (push (list :name full-name :server sname :tool tname
                        :description desc :schema schema)
                  all-entries)
            (puthash full-name tool-obj deferred-map)))))
    (if (<= (length all-entries) che-mcp-progressive-threshold)
        (maphash (lambda (_k tl) (che-tools-register-tool tool-registry tl)) deferred-map)
      ;; True Deferred MCP: expose only `mcp_search' and `mcp_activate' initially.
      (let ((snapshot (reverse all-entries)))
        (che-tools-register-tool
         tool-registry
         (che-tool-create
          :name "mcp_search" :concurrency 'parallel :read-only-p t :risk 'safe
          :description "Search deferred MCP tools by keyword before activating them."
          :parameters-schema (che-tools--schema
                              '(("query" . ((type . "string")))
                                ("limit" . ((type . "integer"))))
                              '("query"))
          :fn (lambda (call-id args _ctx done-fn)
                (let* ((q (downcase (or (che-types-alist-get args 'query) "")))
                       (lim (or (che-types-alist-get args 'limit) 15))
                       (hits (cl-remove-if-not
                              (lambda (it)
                                (or (string-empty-p q)
                                    (string-search q (downcase (plist-get it :name)))
                                    (string-search q (downcase (plist-get it :description)))))
                              snapshot))
                       (clipped (if (> (length hits) lim) (cl-subseq hits 0 lim) hits)))
                  (funcall done-fn
                           (che-tool-result-create
                            :call-id call-id :name "mcp_search" :ok t
                            :content (if clipped
                                         (mapconcat
                                          (lambda (it)
                                            (format "- `%s`: %s" (plist-get it :name)
                                                    (plist-get it :description)))
                                          clipped "\n")
                                       "No matching MCP tools.")))))))
        (che-tools-register-tool
         tool-registry
         (che-tool-create
          :name "mcp_activate" :concurrency 'serial :read-only-p nil :risk 'safe
          :description "Activate deferred MCP tool(s) by name so they can be called directly."
          :parameters-schema (che-tools--schema
                              '(("name" . ((type . "string")))
                                ("names" . ((type . "array"))))
                              '())
          :fn (lambda (call-id args ctx done-fn)
                (let* ((single (che-types-alist-get args 'name))
                       (raw-many (che-types-alist-get args 'names))
                       (many (cond ((vectorp raw-many) (append raw-many nil))
                                   ((listp raw-many) raw-many)
                                   (t nil)))
                       (targets (delete-dups (delq nil (cons single many))))
                       (activated nil)
                       (missing nil))
                  (dolist (nm targets)
                    (if (and (gethash nm deferred-map)
                             (not (plist-get ctx :restricted-tools)))
                        (push nm activated)
                      (push nm missing)))
                  (when (and activated (not missing))
                    (funcall publish (mapcar (lambda (nm) (gethash nm deferred-map)) activated) t))
                  (when missing (setq activated nil))
                  (funcall done-fn
                           (che-tool-result-create
                            :call-id call-id :name "mcp_activate"
                            :ok (and (not (null activated)) (null missing))
                            :content (format "Activated: %s%s"
                                             (if activated (string-join (nreverse activated) ", ") "none")
                                             (if missing
                                                 (format " | Missing: %s" (string-join (nreverse missing) ", "))
                                               ""))))))))))
    (funcall publish (che-tools-list tool-registry))
    (length all-entries)))

(defun che-mcp-register (ctx)
  "Register the MCP client manager component on kernel context CTX."
  (let ((servers nil)
        (publishers (make-hash-table :test 'eq)))
    (che-kernel-register
     ctx
     (list :name 'mcp
           :purpose "Connect external tool servers and publish their tools."
           :provides '(mcp)
           :requires '(tools)
           :activate
           (lambda (fiber)
             (che-kernel-effect fiber "mcp:all"
                                (lambda ()
                                  (dolist (s servers) (che-mcp-close-server s))
                                  (clrhash publishers)
                                  (setq servers nil)))
             (list
              (cons 'mcp
                    (lambda (op &rest args)
                      (pcase op
                        ('connect
                         (let* ((name (nth 0 args))
                                (spec (nth 1 args))
                                (done (nth 2 args))
                                (srv (che-mcp-connect name spec fiber done)))
                           (push srv servers)
                           srv))
                        ('sync
                         (let ((reg (or (car args) (che-kernel-call ctx 'tools 'registry))))
                           (unless (gethash reg publishers)
                             (puthash reg (che-tools-publisher reg fiber) publishers))
                           (che-mcp-sync-tools servers reg (gethash reg publishers))))
                        ('servers servers)
                        (_ (error "Unknown mcp op: %S" op)))))))))))

(provide 'che-mcp)
;;; che-mcp.el ends here
