;;; che-base-acp-server.el --- Bidirectional standard ACP JSON-RPC 2.0 server -*- lexical-binding: t; -*-

;;; Commentary:
;; Implements the Agent Client Protocol (ACP) server over newline-delimited
;; JSON-RPC 2.0 supporting `initialize', `session/new', `session/prompt',
;; fast `<200ms' in-flight `session/cancel', `session/fork', `session/resume',
;; `session/set_mode', and `session/request_permission' over loopback TCP or
;; async stdio transport.

;;; Code:

(require 'cl-lib)
(require 'che-host)
(require 'che-types)
(require 'che-config)
(require 'che-session)
(require 'che-policy)
(require 'che-loop)

(defun che-base-acp-create-server-state (runtime)
  "Create mutable ACP protocol server state bound to RUNTIME."
  (list :runtime runtime
        :sessions (make-hash-table :test 'equal)
        :active-runs (make-hash-table :test 'equal)
        :pending-permissions (make-hash-table :test 'equal)
        :next-perm-id 0))

(defun che-base-acp--reply (send-fn id result)
  "Emit JSON-RPC 2.0 success response for ID with RESULT via SEND-FN."
  (funcall send-fn
           (concat (che-host-json-encode
                    `((jsonrpc . "2.0") (id . ,id) (result . ,result)))
                   "\n")))

(defun che-base-acp--notify (send-fn method params)
  "Emit JSON-RPC 2.0 notification for METHOD with PARAMS via SEND-FN."
  (funcall send-fn
           (concat (che-host-json-encode
                    `((jsonrpc . "2.0") (method . ,method) (params . ,params)))
                   "\n")))

(defun che-base-acp--error (send-fn id code msg)
  "Emit JSON-RPC 2.0 error response for ID with CODE and MSG via SEND-FN."
  (funcall send-fn
           (concat (che-host-json-encode
                    `((jsonrpc . "2.0") (id . ,id)
                      (error . ((code . ,code) (message . ,msg)))))
                   "\n")))

(defun che-base-acp--prompt-text (params)
  "Extract combined text from ACP `prompt' block vector/list in PARAMS."
  (let ((blocks (che-types-alist-get params 'prompt)))
    (cond
     ((stringp blocks) blocks)
     ((listp blocks)
      (mapconcat (lambda (b) (or (che-types-alist-get b 'text) "")) blocks "\n"))
     (t ""))))

(cl-defun che-base-acp-handle-message (state msg send-fn)
  "Dispatch decoded ACP JSON-RPC MSG against STATE, emitting replies via SEND-FN."
  (let* ((rt (plist-get state :runtime))
         (sessions (plist-get state :sessions))
         (runs (plist-get state :active-runs))
         (perms (plist-get state :pending-permissions))
         (id (che-types-alist-get msg 'id))
         (method (che-types-alist-get msg 'method))
         (params (che-types-alist-get msg 'params))
         (prof (plist-get rt :profile))
         (root (plist-get rt :root-dir))
         (cwd (plist-get rt :cwd)))
    ;; Handle client JSON-RPC responses to outbound `session/request_permission'
    (when (and (null method) id perms)
      (let* ((key (format "%s" id))
             (entry (gethash key perms)))
        (when entry
          (remhash key perms)
          (let* ((cont (if (and (listp entry) (plist-get entry :cont))
                           (plist-get entry :cont)
                         entry))
                 (res (che-types-alist-get msg 'result))
                 (outcome (and (listp res) (che-types-alist-get res 'outcome)))
                 (dec (or (and (listp outcome) (che-types-alist-get outcome 'decision))
                          (and (listp res) (che-types-alist-get res 'decision))
                          "deny")))
            (funcall cont dec)))
        (cl-return-from che-base-acp-handle-message nil)))
    (setq method (or method ""))
    (condition-case err
        (pcase method
          ("initialize"
           (che-base-acp--reply
            send-fn id
            `((protocolVersion . 1)
              (agentCapabilities . ((loadSession . t) (forkSession . t)))
              (agentInfo . ((name . "che") (version . "0.1.0"))))))
          ("session/new"
           (let* ((scwd (or (che-types-alist-get params 'cwd) cwd))
                  (sess (che-session-create :profile prof :cwd scwd :root root
                                            :approve-mode 'auto-workspace))
                  (sid (che-session-id sess)))
             (puthash sid sess sessions)
             (che-base-acp--reply send-fn id `((sessionId . ,sid)))))
          ("session/resume"
           (let* ((sid (che-types-alist-get params 'sessionId))
                  (dir (and sid (expand-file-name
                                 sid (che-config-profile-subdir prof "sessions" root))))
                  (sess (or (gethash sid sessions)
                            (and dir (file-directory-p dir)
                                 (che-session-open dir root)))))
             (if (null sess)
                 (che-base-acp--error send-fn id -32001 "Session not found")
               (puthash (che-session-id sess) sess sessions)
               (che-base-acp--reply send-fn id `((sessionId . ,(che-session-id sess)))))))
          ("session/fork"
           (let* ((sid (che-types-alist-get params 'sessionId))
                  (parent (gethash sid sessions)))
             (if (null parent)
                 (che-base-acp--error send-fn id -32001 "Session not found")
               (let ((child (che-session-fork parent (che-session-head-id parent) "acp-fork")))
                 (puthash (che-session-id child) child sessions)
                 (che-base-acp--reply send-fn id `((sessionId . ,(che-session-id child))))))))
          ("session/set_mode"
           (let* ((sid (che-types-alist-get params 'sessionId))
                  (mode (che-policy-normalize-mode
                         (or (che-types-alist-get params 'modeId) "default")))
                  (sess (gethash sid sessions)))
             (if (null sess)
                 (che-base-acp--error send-fn id -32001 "Session not found")
               (setf (che-session-approve-mode sess) mode)
               (che-base-acp--reply send-fn id `((modeId . ,(symbol-name mode)))))))
          ("session/request_permission"
           (let* ((sid (che-types-alist-get params 'sessionId))
                  (tool (or (che-types-alist-get params 'toolName) "read"))
                  (sess (gethash sid sessions))
                  (dec (che-policy-evaluate
                        (list :tool tool
                              :mode (if sess (che-session-approve-mode sess) 'default)
                              :workspace cwd :session sess))))
             (che-base-acp--reply
              send-fn id `((outcome . ((decision . ,(symbol-name (plist-get dec :decision)))
                                       (reason . ,(or (plist-get dec :reason) ""))))))))
          ("session/cancel"
           (let* ((sid (che-types-alist-get params 'sessionId))
                  (handle (gethash sid runs))
                  (stale-keys nil))
             (maphash (lambda (k entry)
                        (when (and (listp entry) (equal (plist-get entry :session-id) sid))
                          (push k stale-keys)))
                      perms)
             (dolist (k stale-keys)
               (let ((entry (gethash k perms)))
                 (remhash k perms)
                 (when-let* ((cont (and (listp entry) (plist-get entry :cont))))
                   (ignore-errors (funcall cont "deny")))))
             (when handle
               (funcall (plist-get handle :abort))
               (remhash sid runs))
             (when id
               (che-base-acp--reply send-fn id `((cancelled . ,(if (or handle stale-keys) t :false)))))))
          ("session/prompt"
           (let* ((sid (che-types-alist-get params 'sessionId))
                  (sess (gethash sid sessions))
                  (prompt (che-base-acp--prompt-text params)))
             (if (null sess)
                 (che-base-acp--error send-fn id -32001 "Session not found")
               (let ((handle
                      (che-loop-run
                       (append
                        (list :kernel (plist-get rt :kernel)
                              :self-registry (plist-get rt :self-registry)
                              :session sess
                              :prompt prompt
                              :profile prof
                              :cwd (che-session-cwd sess)
                              :approve-fn
                              (lambda (req reply)
                                (let* ((pid (1+ (or (plist-get state :next-perm-id) 0)))
                                       (req-id (format "perm-%d" pid))
                                       (tool (or (plist-get req :tool) "tool"))
                                       (args (plist-get req :args)))
                                  (plist-put state :next-perm-id pid)
                                  (puthash req-id
                                           (list :session-id sid
                                                 :cont
                                                 (lambda (decision)
                                                   (pcase (downcase (format "%s" decision))
                                                     ((or "allow" "allow_once" "selected")
                                                      (funcall reply t "approved by ACP client"))
                                                     ("allow_session"
                                                      (che-policy-allow-tool-for-session sess tool)
                                                      (funcall reply t (format "approved %s for session by ACP client" tool)))
                                                     (_
                                                      (funcall reply nil "denied by ACP client")))))
                                           perms)
                                  (funcall send-fn
                                           (concat (che-host-json-encode
                                                    `((jsonrpc . "2.0")
                                                      (id . ,req-id)
                                                      (method . "session/request_permission")
                                                      (params . ((sessionId . ,sid)
                                                                 (toolName . ,tool)
                                                                 (arguments . ,(or args (che-host-empty-object)))))))
                                                   "\n"))))
                              :on-event
                              (lambda (ev)
                                (pcase (plist-get ev :type)
                                  ('thinking_delta
                                   (che-base-acp--notify
                                    send-fn "session/update"
                                    `((sessionId . ,sid)
                                      (update . ((sessionUpdate . "agent_thought_chunk")
                                                 (content . ((type . "text")
                                                             (text . ,(or (plist-get ev :text) "")))))))))
                                  ('text_delta
                                   (che-base-acp--notify
                                    send-fn "session/update"
                                    `((sessionId . ,sid)
                                      (update . ((sessionUpdate . "agent_message_chunk")
                                                 (content . ((type . "text")
                                                             (text . ,(or (plist-get ev :text) "")))))))))
                                  ('tool_start
                                   (che-base-acp--notify
                                    send-fn "session/update"
                                    `((sessionId . ,sid)
                                      (update . ((sessionUpdate . "tool_call")
                                                 (toolCallId . ,(or (plist-get ev :call-id) ""))
                                                 (title . ,(or (plist-get ev :name) "tool"))
                                                 (status . "in_progress"))))))
                                  ('tool_output_delta
                                   (che-base-acp--notify
                                    send-fn "session/update"
                                    `((sessionId . ,sid)
                                      (update . ((sessionUpdate . "tool_call_update")
                                                 (toolCallId . ,(or (plist-get ev :call-id) ""))
                                                 (status . "in_progress")
                                                 (content . ((type . "text")
                                                             (text . ,(or (plist-get ev :text) "")))))))))
                                  ('tool_done
                                   (let ((tr (plist-get ev :result)))
                                     (che-base-acp--notify
                                      send-fn "session/update"
                                      `((sessionId . ,sid)
                                        (update . ((sessionUpdate . "tool_call_update")
                                                   (toolCallId . ,(or (and tr (che-tool-result-call-id tr)) ""))
                                                   (status . ,(if (and tr (che-tool-result-ok tr))
                                                                  "completed" "failed"))))))))))
                              :on-done
                              (lambda (res)
                                (remhash sid runs)
                                (let ((sr (pcase (plist-get res :status)
                                            ('cancelled "cancelled")
                                            ('max-steps "max_turn_requests")
                                            (_ "end_turn"))))
                                  (che-base-acp--reply
                                   send-fn id `((stopReason . ,sr)
                                                (answer . ,(or (plist-get res :answer) "")))))))
                        (plist-get rt :acp-loop-opts)))))
                 (puthash sid handle runs)))))
          (_
           (when id
             (che-base-acp--error send-fn id -32601 (format "Method not found: %s" method)))))
      (error
       (when id
         (che-base-acp--error send-fn id -32603 (error-message-string err)))))))

(defun che-base-acp-serve-tcp (runtime &optional host port)
  "Start loopback TCP ACP JSON-RPC 2.0 server for RUNTIME.
Returns plist (:host :port :state :stop)."
  (let* ((state (che-base-acp-create-server-state runtime))
         (conns (make-hash-table :test 'eq))
         (srv
          (che-host-tcp-listen
           (or host "127.0.0.1") (or port 0)
           (list
            :on-data
            (lambda (conn data)
              (let* ((proc (plist-get conn :proc))
                     (acc (concat (or (gethash proc conns) "") data))
                     (pos 0))
                (while (string-match "\n" acc pos)
                  (let* ((mbeg (match-beginning 0))
                         (mend (match-end 0))
                         (line (string-trim (substring acc pos mbeg))))
                    (setq pos mend)
                    (unless (string-empty-p line)
                      (condition-case nil
                          (let ((msg (che-host-json-decode line)))
                            (when (listp msg)
                              (che-base-acp-handle-message
                               state msg (plist-get conn :send))))
                        (error nil)))))
                (puthash proc (substring acc pos) conns)))
            :on-close
            (lambda (conn _reason)
              (remhash (plist-get conn :proc) conns))))))
    (list :host (plist-get srv :host)
          :port (plist-get srv :port)
          :state state
          :stop (plist-get srv :close))))

(defun che-base-acp-serve-stdio (runtime)
  "Serve ACP JSON-RPC 2.0 non-blockingly over stdin/stdout for RUNTIME."
  (let* ((state (che-base-acp-create-server-state runtime))
         (acc "")
         (eof-p nil)
         (send-fn (lambda (line)
                    (princ line)))
         (reader
          (che-host-spawn
           (list :argv (list (or (che-host-executable-find "cat") "/bin/cat")))
           (lambda (chunk)
             (setq acc (concat acc chunk))
             (let ((pos 0))
               (while (string-match "\n" acc pos)
                 (let* ((mbeg (match-beginning 0))
                        (mend (match-end 0))
                        (line (string-trim (substring acc pos mbeg))))
                   (setq pos mend)
                   (unless (string-empty-p line)
                     (condition-case nil
                         (let ((msg (che-host-json-decode line)))
                           (when (listp msg)
                             (che-base-acp-handle-message state msg send-fn)))
                       (error nil)))))
               (setq acc (substring acc pos))))
           #'ignore
           (lambda (_code _st) (setq eof-p t)))))
    (while (not eof-p)
      (che-host-drain-events 0.02))
    (ignore reader)
    0))

(provide 'che-base-acp-server)
;;; che-base-acp-server.el ends here
