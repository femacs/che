;;; che-mcp.el --- MCP clients and remote tools for che -*- lexical-binding: t -*-

;; Copyright (C) 2026 che contributors

;; Author: che contributors
;; Keywords: chat, mcp, json-rpc

;; This file is not part of GNU Emacs.

;;; Commentary:

;; Optional stdio and Streamable HTTP JSON-RPC clients.  Configured
;; servers are exposed through generic management tools; discovery also
;; registers each remote capability as a schema-aware forged tool.

;;; Code:

(require 'cl-lib)
(require 'json)
(require 'subr-x)
(require 'url)
(require 'url-http)
(require 'che-execution)
(require 'che-session)
(require 'che-tool-forge)

(defgroup che-mcp nil
  "Model Context Protocol integration for che."
  :group 'chat)

(defcustom che-mcp-servers nil
  "Configured MCP servers.
Each entry is a plist with `:id', `:transport', and either `:command'
for stdio or `:endpoint' for HTTP.  Servers are not connected until the
user or agent invokes the connect tool."
  :type 'sexp
  :group 'che-mcp)

(defcustom che-mcp-request-timeout 30
  "Default timeout in seconds for MCP requests."
  :type 'number
  :group 'che-mcp)

(cl-defstruct che-mcp-client
  id
  transport
  endpoint
  command
  process
  execution
  (generation 0)
  start-error
  status
  next-id
  buffer
  pending
  responses
  remote-tools
  notifications
  session-id)

(defvar che-mcp--clients (make-hash-table :test 'equal)
  "Configured MCP clients keyed by server id.")

(defun che-mcp-client-create (&rest plist)
  "Create an MCP client from PLIST."
  (make-che-mcp-client
   :id (or (plist-get plist :id)
           (che-session-new-message-id "mcp"))
   :transport (plist-get plist :transport)
   :endpoint (plist-get plist :endpoint)
   :command (plist-get plist :command)
   :status 'created
   :next-id 0
   :buffer ""
   :pending (make-hash-table :test 'equal)
   :responses (make-hash-table :test 'equal)
   :remote-tools nil
   :notifications nil))

(defun che-mcp--next-id (client)
  "Return CLIENT's next JSON-RPC id."
  (setf (che-mcp-client-next-id client)
        (1+ (che-mcp-client-next-id client)))
  (number-to-string (che-mcp-client-next-id client)))

(defun che-mcp--request (client method &optional params)
  "Build a JSON-RPC request for CLIENT METHOD and PARAMS."
  `((jsonrpc . "2.0")
    (id . ,(che-mcp--next-id client))
    (method . ,method)
    (params . ,(or params nil))))

(defun che-mcp--notification (method &optional params)
  "Build a JSON-RPC notification for METHOD and PARAMS."
  `((jsonrpc . "2.0")
    (method . ,method)
    (params . ,(or params nil))))

(defun che-mcp--decode-line (line)
  "Decode one JSON-RPC LINE."
  (let ((json-object-type 'alist)
        (json-array-type 'list))
    (json-read-from-string line)))

(defun che-mcp--decode-http-body (body)
  "Decode JSON or SSE BODY into one JSON-RPC message."
  (let ((trimmed (string-trim body)))
    (if (string-prefix-p "event:" trimmed)
        (let (payload)
          (dolist (line (split-string trimmed "\n"))
            (when (string-prefix-p "data:" line)
              (setq payload
                    (string-trim (substring line (length "data:"))))))
          (unless payload
            (error "MCP SSE response has no data event"))
          (che-mcp--decode-line payload))
      (che-mcp--decode-line trimmed))))

(defun che-mcp--http-response-body (client)
  "Read current HTTP response body and update CLIENT session id."
  (goto-char (point-min))
  (let ((case-fold-search t))
    (when (re-search-forward
           "^mcp-session-id:[ \t]*\\([^\r\n]+\\)" nil t)
      (setf (che-mcp-client-session-id client)
            (string-trim (match-string 1)))))
  (goto-char (point-min))
  (unless (re-search-forward "\r?\n\r?\n" nil t)
    (error "Malformed MCP HTTP response"))
  (buffer-substring-no-properties (point) (point-max)))

(defun che-mcp--http-headers (client)
  "Return Streamable HTTP headers for CLIENT."
  (append
   '(("Content-Type" . "application/json")
     ("Accept" . "application/json, text/event-stream")
     ("MCP-Protocol-Version" . "2024-11-05"))
   (when-let ((session-id (che-mcp-client-session-id client)))
     `(("Mcp-Session-Id" . ,session-id)))))

(defun che-mcp--handle-message (client message)
  "Record JSON-RPC MESSAGE for CLIENT."
  (if-let ((id (cdr (assoc 'id message))))
      (let* ((key (format "%s" id))
             (pending (gethash key (che-mcp-client-pending client))))
        (puthash key message (che-mcp-client-responses client))
        (when pending
          (remhash key (che-mcp-client-pending client))
          (when-let ((timer (plist-get pending :timer)))
            (cancel-timer timer))
          (if-let ((rpc-error (cdr (assoc 'error message))))
              (funcall (plist-get pending :error)
                       (format "%s" rpc-error))
            (funcall (plist-get pending :success) message))))
    (push message (che-mcp-client-notifications client)))
  message)

(defun che-mcp--handle-line (client line)
  "Decode and record one JSON-RPC LINE for CLIENT."
  (che-mcp--handle-message client (che-mcp--decode-line line)))

(defun che-mcp--filter (client _process chunk)
  "Accumulate stdio CHUNK for CLIENT."
  (setf (che-mcp-client-buffer client)
        (concat (che-mcp-client-buffer client) chunk))
  (let ((parts (split-string (che-mcp-client-buffer client) "\n")))
    (setf (che-mcp-client-buffer client) (car (last parts)))
    (dolist (line (butlast parts))
      (unless (string-empty-p (string-trim line))
        (che-mcp--handle-line client line)))))

(defun che-mcp-stdio-start (client &optional ready error-callback)
  "Start CLIENT and notify READY only when its owned native handle is available."
  (unless (che-mcp-client-command client)
    (error "Missing stdio command"))
  (when (memq (che-mcp-client-status client) '(starting running ready))
    (error "MCP client is already connecting or running"))
  (let ((generation (cl-incf (che-mcp-client-generation client))))
    (setf (che-mcp-client-status client) 'starting
          (che-mcp-client-process client) nil
          (che-mcp-client-execution client) nil
          (che-mcp-client-start-error client) error-callback)
    (condition-case err
        (let ((record
               (che-execution-start
                (che-execution-request-from-context
                 (che-mcp-client-command client)
                 :idempotency 'non-idempotent
                 :metadata `((kind . "stdio-extension")
                             (clientId . ,(che-mcp-client-id client))))
                :name (format "che-mcp-%s" (che-mcp-client-id client))
                :buffer nil :connection-type 'pipe :noquery t
                :on-error
                (lambda (execution reason)
                  (when (= generation (che-mcp-client-generation client))
                    (setf (che-mcp-client-execution client) execution
                          (che-mcp-client-start-error client) nil)
                    (che-mcp-stop client)
                    (when error-callback (funcall error-callback reason))))
                :on-start
                (lambda (execution process)
                  (if (and (= generation (che-mcp-client-generation client))
                           (eq (che-mcp-client-status client) 'starting))
                      (progn
                        (setf (che-mcp-client-execution client) execution
                              (che-mcp-client-process client) process
                              (che-mcp-client-status client) 'running
                              (che-mcp-client-start-error client) nil)
                        (when ready (funcall ready client)))
                    (che-execution-cancel execution "MCP connection superseded")))
                :filter (lambda (process chunk)
                          (when (= generation (che-mcp-client-generation client))
                            (che-mcp--filter client process chunk)))
                :sentinel
                (lambda (process _event)
                  (when (and (= generation (che-mcp-client-generation client))
                             (not (process-live-p process)))
                    (che-mcp-stop client))))))
          (when (= generation (che-mcp-client-generation client))
            (setf (che-mcp-client-execution client) record)))
      (error
       (when (= generation (che-mcp-client-generation client))
         (che-mcp-stop client))
       (signal (car err) (cdr err))))
    client))

(defun che-mcp-stop (client)
  "Stop CLIENT, invalidate callbacks and cancel only its owned execution."
  (let ((start-error (che-mcp-client-start-error client))
        (record (che-mcp-client-execution client))
        pending)
    (cl-incf (che-mcp-client-generation client))
    (setf (che-mcp-client-status client) 'stopped
          (che-mcp-client-start-error client) nil
          (che-mcp-client-process client) nil
          (che-mcp-client-execution client) nil)
    (maphash (lambda (_id value) (push value pending))
             (che-mcp-client-pending client))
    (clrhash (che-mcp-client-pending client))
    (when record (che-execution-cancel record "MCP client stopped"))
    (when start-error (funcall start-error "MCP client stopped"))
    (dolist (value pending)
      (when-let ((timer (plist-get value :timer))) (cancel-timer timer))
      (funcall (plist-get value :error) "MCP client stopped")))
  client)

(defun che-mcp-reconnect (client)
  "Reconnect a stopped stdio CLIENT."
  (che-mcp-stop client)
  (clrhash (che-mcp-client-responses client))
  (clrhash (che-mcp-client-pending client))
  (setf (che-mcp-client-buffer client) "")
  (pcase (che-mcp-client-transport client)
    ('stdio (che-mcp-stdio-start client))
    (_ client)))

(defun che-mcp-stdio-request (client method &optional params timeout)
  "Send METHOD with PARAMS to stdio CLIENT and wait for response."
  (unless (and (che-mcp-client-process client)
               (process-live-p (che-mcp-client-process client)))
    (error "MCP client is not running"))
  (let* ((request (che-mcp--request client method params))
         (id (cdr (assoc 'id request)))
         (deadline (+ (float-time) (or timeout 5))))
    (process-send-string
     (che-mcp-client-process client)
     (concat (json-encode request) "\n"))
    (while (and (not (gethash id (che-mcp-client-responses client)))
                (< (float-time) deadline)
                (process-live-p (che-mcp-client-process client)))
      (accept-process-output (che-mcp-client-process client) 0.05))
    (or (gethash id (che-mcp-client-responses client))
        (error "Timed out waiting for MCP response %s" id))))

(defun che-mcp--request-timeout (client id)
  "Fail pending CLIENT request ID after its timeout."
  (when-let ((pending (gethash id (che-mcp-client-pending client))))
    (remhash id (che-mcp-client-pending client))
    (funcall (plist-get pending :error)
             (format "Timed out waiting for MCP response %s" id))))

(defun che-mcp-stdio-request-async
    (client method params success error-callback &optional timeout)
  "Send asynchronous stdio METHOD with PARAMS through CLIENT."
  (unless (and (che-mcp-client-process client)
               (process-live-p (che-mcp-client-process client)))
    (error "MCP client is not running"))
  (let* ((request (che-mcp--request client method params))
         (id (cdr (assoc 'id request)))
         (timer (run-at-time
                 (or timeout che-mcp-request-timeout) nil
                 #'che-mcp--request-timeout client id)))
    (puthash id (list :success success :error error-callback :timer timer)
             (che-mcp-client-pending client))
    (process-send-string
     (che-mcp-client-process client)
     (concat (json-encode request) "\n"))
    (list
     :cancel
     (lambda ()
       (when-let ((pending (gethash id (che-mcp-client-pending client))))
         (when-let ((pending-timer (plist-get pending :timer)))
           (cancel-timer pending-timer))
         (remhash id (che-mcp-client-pending client))
         (che-mcp-cancel client id))))))

(defun che-mcp-http-client-request (client method &optional params)
  "Send one JSON-RPC METHOD through HTTP CLIENT."
  (let* ((endpoint (che-mcp-client-endpoint client))
         (url-request-method "POST")
         (url-request-extra-headers (che-mcp--http-headers client))
         (url-request-data (json-encode
                            (che-mcp--request client method params)))
         (buffer (url-retrieve-synchronously endpoint t t 10)))
    (unless buffer
      (error "No response from MCP endpoint"))
    (unwind-protect
        (with-current-buffer buffer
          (che-mcp--decode-http-body
           (che-mcp--http-response-body client)))
      (kill-buffer buffer))))

(defun che-mcp-http-request (endpoint method &optional params)
  "Send one JSON-RPC request to HTTP ENDPOINT."
  (che-mcp-http-client-request
   (che-mcp-client-create :transport 'http :endpoint endpoint)
   method params))

(defun che-mcp-send-notification (client method &optional params)
  "Send JSON-RPC notification METHOD through CLIENT."
  (let ((payload (concat
                  (json-encode (che-mcp--notification method params))
                  "\n")))
    (pcase (che-mcp-client-transport client)
      ('stdio
       (unless (and (che-mcp-client-process client)
                    (process-live-p (che-mcp-client-process client)))
         (error "MCP client is not running"))
       (process-send-string (che-mcp-client-process client) payload))
      ('http
       (let* ((url-request-method "POST")
              (url-request-extra-headers (che-mcp--http-headers client))
              (url-request-data (string-trim-right payload))
              (buffer
               (url-retrieve-synchronously
                (che-mcp-client-endpoint client) t t 10)))
         (when (buffer-live-p buffer)
           (kill-buffer buffer))))
      (_ (error "Unsupported MCP transport: %s"
                (che-mcp-client-transport client)))))
  t)

(defun che-mcp-send-notification-async
    (client method params success error-callback)
  "Send notification METHOD through CLIENT without blocking."
  (let ((payload (json-encode (che-mcp--notification method params))))
    (pcase (che-mcp-client-transport client)
      ('stdio
       (condition-case err
           (progn
             (unless (and (che-mcp-client-process client)
                          (process-live-p
                           (che-mcp-client-process client)))
               (error "MCP client is not running"))
             (process-send-string
              (che-mcp-client-process client) (concat payload "\n"))
             (funcall success t)
             nil)
         (error
          (funcall error-callback (error-message-string err))
          nil)))
      ('http
       (let* ((url-request-method "POST")
              (url-request-extra-headers (che-mcp--http-headers client))
              (url-request-data payload)
              (done nil)
              buffer
              timer)
         (setq
          buffer
          (url-retrieve
           (che-mcp-client-endpoint client)
           (lambda (status)
             (unless done
               (setq done t)
               (when (timerp timer) (cancel-timer timer))
               (unwind-protect
                   (if-let ((failure (plist-get status :error)))
                       (funcall error-callback (format "%s" failure))
                     (funcall success t))
                 (when (buffer-live-p (current-buffer))
                   (kill-buffer (current-buffer))))))))
         (setq timer
               (run-at-time
                che-mcp-request-timeout nil
                (lambda ()
                  (unless done
                    (setq done t)
                    (when (buffer-live-p buffer) (kill-buffer buffer))
                    (funcall error-callback
                             "Timed out sending MCP notification")))))
         (list :cancel
               (lambda ()
                 (unless done
                   (setq done t)
                   (when (timerp timer) (cancel-timer timer))
                   (when (buffer-live-p buffer)
                     (kill-buffer buffer)))))))
      (_
       (funcall error-callback
                (format "Unsupported MCP transport: %s"
                        (che-mcp-client-transport client)))
       nil))))

(defun che-mcp-http-request-async
    (client method params success error-callback &optional timeout)
  "Send asynchronous JSON-RPC METHOD through HTTP CLIENT."
  (let* ((endpoint (che-mcp-client-endpoint client))
         (url-request-method "POST")
         (url-request-extra-headers (che-mcp--http-headers client))
         (url-request-data
          (json-encode (che-mcp--request client method params)))
         (done nil)
         buffer
         timer)
    (setq
     buffer
     (url-retrieve
      endpoint
      (lambda (status)
        (unless done
          (setq done t)
          (when (timerp timer)
            (cancel-timer timer))
          (unwind-protect
              (if-let ((failure (plist-get status :error)))
                  (funcall error-callback (format "%s" failure))
                (condition-case err
                    (progn
                      (goto-char (point-min))
                      (let ((message
                             (che-mcp--decode-http-body
                              (che-mcp--http-response-body client))))
                        (if-let ((rpc-error (cdr (assoc 'error message))))
                            (funcall error-callback (format "%s" rpc-error))
                          (funcall success message))))
                  (error
                   (funcall error-callback
                            (error-message-string err)))))
            (when (buffer-live-p (current-buffer))
              (kill-buffer (current-buffer))))))))
    (setq timer
          (run-at-time
           (or timeout che-mcp-request-timeout) nil
           (lambda ()
             (unless done
               (setq done t)
               (when (buffer-live-p buffer)
                 (kill-buffer buffer))
               (funcall error-callback "Timed out waiting for MCP response")))))
    (list :cancel
          (lambda ()
            (unless done
              (setq done t)
              (when (timerp timer)
                (cancel-timer timer))
              (when (buffer-live-p buffer)
                (kill-buffer buffer)))))))

(defun che-mcp-request-async
    (client method params success error-callback &optional timeout)
  "Send asynchronous METHOD with PARAMS through CLIENT."
  (pcase (che-mcp-client-transport client)
    ('stdio
     (che-mcp-stdio-request-async
      client method params success error-callback timeout))
    ('http
     (che-mcp-http-request-async
      client method params success error-callback timeout))
    (_ (error "Unsupported MCP transport: %s"
              (che-mcp-client-transport client)))))

(defun che-mcp-initialize (client)
  "Send initialize to MCP CLIENT."
  (let ((response
         (pcase (che-mcp-client-transport client)
           ('stdio
            (che-mcp-stdio-request
             client "initialize" '((protocolVersion . "2024-11-05"))))
           ('http
            (che-mcp-http-client-request
             client "initialize"
             '((protocolVersion . "2024-11-05")))))))
    (che-mcp-send-notification client "notifications/initialized")
    response))

(defun che-mcp-list-tools (client)
  "List tools for MCP CLIENT."
  (pcase (che-mcp-client-transport client)
    ('stdio (che-mcp-stdio-request client "tools/list"))
    ('http (che-mcp-http-client-request client "tools/list"))))

(defun che-mcp-call-tool (client name &optional arguments)
  "Call MCP tool NAME with ARGUMENTS."
  (let ((params `((name . ,name) (arguments . ,(or arguments nil)))))
    (pcase (che-mcp-client-transport client)
      ('stdio (che-mcp-stdio-request client "tools/call" params))
      ('http (che-mcp-http-client-request client "tools/call" params)))))

(defun che-mcp-call-tool-async
    (client name arguments success error-callback)
  "Call MCP tool NAME asynchronously with ARGUMENTS."
  (che-mcp-request-async
   client "tools/call"
   `((name . ,name) (arguments . ,(or arguments nil)))
   success error-callback))

(defun che-mcp-cancel (client request-id)
  "Send a cancellation notification for REQUEST-ID."
  (let ((notification (che-mcp--notification
                      "$/cancelRequest"
                      `((id . ,request-id)))))
    (when (and (che-mcp-client-process client)
               (process-live-p (che-mcp-client-process client)))
      (process-send-string
       (che-mcp-client-process client)
       (concat (json-encode notification) "\n")))
    notification))

(defun che-mcp-configure-servers ()
  "Create clients for `che-mcp-servers' without connecting them."
  (clrhash che-mcp--clients)
  (dolist (config che-mcp-servers)
    (let* ((id (plist-get config :id))
           (client
            (che-mcp-client-create
             :id id
             :transport (plist-get config :transport)
             :command (plist-get config :command)
             :endpoint (plist-get config :endpoint))))
      (unless (and (stringp id) (not (string-empty-p id)))
        (error "MCP server config requires a string :id"))
      (puthash id client che-mcp--clients)))
  (hash-table-count che-mcp--clients))

(defun che-mcp-client-get (id)
  "Return configured MCP client ID."
  (or (gethash id che-mcp--clients)
      (error "MCP server not configured: %s" id)))

(defun che-mcp-server-list ()
  "Return configured MCP server summaries."
  (let (servers)
    (maphash
     (lambda (id client)
       (push `((id . ,id)
               (transport . ,(symbol-name
                              (che-mcp-client-transport client)))
               (status . ,(symbol-name (che-mcp-client-status client)))
               (tools . ,(length (che-mcp-client-remote-tools client))))
             servers))
     che-mcp--clients)
    (nreverse servers)))

(defun che-mcp--response-result (response)
  "Return result from JSON-RPC RESPONSE or signal its error."
  (if-let ((rpc-error (cdr (assoc 'error response))))
      (error "MCP error: %s" rpc-error)
    (cdr (assoc 'result response))))

(defun che-mcp--tool-id (server-id remote-name)
  "Return local tool id for SERVER-ID and REMOTE-NAME."
  (intern
   (concat
    "mcp_"
    (replace-regexp-in-string "[^[:alnum:]_]+" "_" server-id)
    "_"
    (replace-regexp-in-string "[^[:alnum:]_]+" "_" remote-name))))

(defun che-mcp--schema-parameters (schema)
  "Convert MCP input SCHEMA into forged-tool parameters."
  (let* ((properties (or (cdr (assoc 'properties schema)) nil))
         (required (mapcar (lambda (item) (format "%s" item))
                           (or (cdr (assoc 'required schema)) nil))))
    (mapcar
     (lambda (property)
       (let* ((name (format "%s" (car property)))
              (definition (cdr property))
              (type (or (cdr (assoc 'type definition)) "string"))
              (enum (cdr (assoc 'enum definition))))
         (append
          (list :name name :type (format "%s" type)
                :required (not (null (member name required))))
          (when enum (list :enum (append enum nil))))))
     properties)))

(defun che-mcp--arguments-from-argv (parameters argv)
  "Build MCP argument object from PARAMETERS and ARGV."
  (cl-loop for parameter in parameters
           for value in argv
           when (not (null value))
           collect (cons (plist-get parameter :name) value)))

(defun che-mcp--remote-result-text (response)
  "Return stable text for remote tool RESPONSE."
  (let ((result (che-mcp--response-result response)))
    (if (stringp result)
        result
      (json-encode result))))

(defun che-mcp--register-remote-tool (client tool-definition)
  "Register TOOL-DEFINITION discovered from CLIENT."
  (let* ((server-id (che-mcp-client-id client))
         (remote-name (format "%s"
                              (cdr (assoc 'name tool-definition))))
         (description (or (cdr (assoc 'description tool-definition))
                          "Remote MCP tool"))
         (schema (or (cdr (assoc 'inputSchema tool-definition))
                     '((type . "object") (properties))))
         (parameters (che-mcp--schema-parameters schema))
         (annotations (cdr (assoc 'annotations tool-definition)))
         (destructive (eq (cdr (assoc 'destructiveHint annotations)) t))
         (read-only (eq (cdr (assoc 'readOnlyHint annotations)) t))
         (effects (cond (destructive '(destructive outbound))
                        (read-only '(read outbound))
                        (t '(write outbound))))
         (id (che-mcp--tool-id server-id remote-name))
         (sync-fn
          (lambda (&rest argv)
            (che-mcp--remote-result-text
             (che-mcp-call-tool
              client remote-name
              (che-mcp--arguments-from-argv parameters argv)))))
         (async-fn
          (lambda (argv success error-callback)
            (che-mcp-call-tool-async
             client remote-name
             (che-mcp--arguments-from-argv parameters argv)
             (lambda (response)
               (condition-case err
                   (funcall success
                            (che-mcp--remote-result-text response))
                 (error
                  (funcall error-callback
                           (error-message-string err)))))
             error-callback))))
    (che-tool-forge-register
     (make-che-forged-tool
      :id id
      :name (format "MCP %s %s" server-id remote-name)
      :description description
      :language 'elisp
      :parameters parameters
      :owner (intern (format "mcp:%s" server-id))
      :sensitivity 'network
      :effects effects
      :compiled-function sync-fn
      :async-function async-fn
      :is-active t
      :usage-count 0))
    id))

(defun che-mcp-register-discovered-tools (client response)
  "Register tools in list-tools RESPONSE for CLIENT."
  (let* ((result (che-mcp--response-result response))
         (tools (or (cdr (assoc 'tools result)) nil))
         ids)
    (dolist (tool tools)
      (push (che-mcp--register-remote-tool client tool) ids))
    (setf (che-mcp-client-remote-tools client) (nreverse ids))
    (che-mcp-client-remote-tools client)))

(defun che-mcp-connect-server (server-id)
  "Connect configured SERVER-ID, initialize it, and register its tools."
  (let ((client (che-mcp-client-get server-id)))
    (when (and (eq (che-mcp-client-transport client) 'stdio)
               (not (and (che-mcp-client-process client)
                         (process-live-p
                          (che-mcp-client-process client)))))
      (che-mcp-stdio-start client))
    (che-mcp-initialize client)
    (let ((ids
           (che-mcp-register-discovered-tools
            client (che-mcp-list-tools client))))
      (setf (che-mcp-client-status client) 'ready)
      `((serverId . ,server-id)
        (status . "ready")
        (tools . ,(mapcar #'symbol-name ids))))))

(defun che-mcp-connect-server-async (argv success error-callback)
  "Connect configured MCP server from tool ARGV without blocking."
  (let* ((server-id (car argv))
         (client (condition-case err
                     (che-mcp-client-get server-id)
                   (error
                    (funcall error-callback
                             (error-message-string err))
                    nil)))
         current
         cancelled
         settled
         owned-generation)
    (when client
      (condition-case err
          (progn
            (cl-labels
                ((fail (message)
                   (unless (or cancelled settled)
                     (setq settled t)
                     (when (and owned-generation
                                (= owned-generation (che-mcp-client-generation client)))
                       (che-mcp-stop client))
                     (funcall error-callback message)))
                 (list-tools (_ignored)
                   (unless (or cancelled settled)
                     (setq
                      current
                      (che-mcp-request-async
                       client "tools/list" nil
                       (lambda (response)
                         (unless (or cancelled settled)
                           (condition-case inner
                               (let ((ids
                                      (che-mcp-register-discovered-tools
                                       client response)))
                                 (setf (che-mcp-client-status client)
                                       'ready)
                                 (setq settled t)
                                 (funcall
                                  success
                                  `((serverId . ,server-id)
                                    (status . "ready")
                                    (tools
                                     . ,(mapcar #'symbol-name ids)))))
                             (error
                              (fail (error-message-string inner))))))
                       #'fail))))
                 (initialized (response)
                   (unless (or cancelled settled)
                     (condition-case inner
                         (progn
                           (che-mcp--response-result response)
                           (setq
                            current
                            (che-mcp-send-notification-async
                             client "notifications/initialized" nil
                             #'list-tools #'fail)))
                       (error
                        (fail (error-message-string inner))))))
                 (begin (_client)
                   (unless (or cancelled settled)
                     (condition-case inner
                         (setq current
                               (che-mcp-request-async
                                client "initialize"
                                '((protocolVersion . "2024-11-05"))
                                #'initialized #'fail))
                       (error (fail (error-message-string inner)))))))
              (if (and (eq (che-mcp-client-transport client) 'stdio)
                       (not (and (che-mcp-client-process client)
                                 (process-live-p (che-mcp-client-process client)))))
                  (progn
                    (setq owned-generation (1+ (che-mcp-client-generation client)))
                    (che-mcp-stdio-start client #'begin #'fail))
                (begin client))))
        (error
         (unless (or cancelled settled)
           (setq settled t)
           (funcall error-callback (error-message-string err))))))
    (list :cancel
          (lambda ()
            (setq cancelled t)
            (when (and (not settled) client owned-generation
                       (= owned-generation (che-mcp-client-generation client)))
              (che-mcp-stop client))
            (cond
             ((functionp current) (funcall current))
             ((processp current)
              (when (process-live-p current) (delete-process current)))
             ((functionp (plist-get current :cancel))
              (funcall (plist-get current :cancel))))))))

(defun che-mcp-generic-call (server-id name arguments-json)
  "Call NAME on SERVER-ID with ARGUMENTS-JSON synchronously."
  (let ((json-object-type 'alist)
        (json-array-type 'list)
        (json-key-type 'string))
    (che-mcp--remote-result-text
     (che-mcp-call-tool
      (che-mcp-client-get server-id) name
      (json-read-from-string (or arguments-json "{}"))))))

(defun che-mcp-generic-call-async (argv success error-callback)
  "Asynchronously invoke generic MCP call ARGV."
  (pcase-let ((`(,server-id ,name ,arguments-json) argv))
    (condition-case err
        (let ((json-object-type 'alist)
              (json-array-type 'list)
              (json-key-type 'string))
          (che-mcp-call-tool-async
           (che-mcp-client-get server-id) name
           (json-read-from-string (or arguments-json "{}"))
           (lambda (response)
             (condition-case inner
                 (funcall success
                          (che-mcp--remote-result-text response))
               (error
                (funcall error-callback
                         (error-message-string inner)))))
           error-callback))
      (error
       (funcall error-callback (error-message-string err))))))

(defun che-mcp--register-tool
    (id name description parameters fn effects &optional async-fn)
  "Register one MCP integration tool."
  (che-tool-forge-register
   (make-che-forged-tool
    :id id :name name :description description :language 'elisp
    :parameters parameters :owner 'mcp :sensitivity 'network
    :effects effects :compiled-function fn :async-function async-fn
    :is-active t :usage-count 0)))

(defun che-mcp-register-tools ()
  "Register MCP lifecycle and generic call tools."
  (che-mcp--register-tool
   'mcp_server_list "MCP Server List"
   "List MCP servers configured by the user."
   nil #'che-mcp-server-list '(read))
  (che-mcp--register-tool
   'mcp_connect "MCP Connect"
   "Connect one configured MCP server and discover schema-aware tools."
   '((:name "server_id" :type "string" :required t))
   #'che-mcp-connect-server '(execute outbound)
   #'che-mcp-connect-server-async)
  (che-mcp--register-tool
   'mcp_call "MCP Call"
   "Call a tool on a connected MCP server using JSON arguments."
   '((:name "server_id" :type "string" :required t)
     (:name "name" :type "string" :required t)
     (:name "arguments_json" :type "string" :required t))
   #'che-mcp-generic-call '(write outbound)
   #'che-mcp-generic-call-async))

(provide 'che-mcp)
;;; che-mcp.el ends here
