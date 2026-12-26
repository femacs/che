;;; che-acp-client.el --- Full-async external ACP agent client -*- lexical-binding: t; -*-

;;; Commentary:
;; Manages external ACP agent subprocesses via `che-host-spawn' using newline
;; JSON-RPC 2.0 framing, kernel Fiber LIFO effect cleanup, and clean error
;; reporting on unexpected subprocess exit.

;;; Code:

(require 'cl-lib)
(require 'che-host)
(require 'che-types)
(require 'che-kernel)

(cl-defstruct (che-acp-conn (:constructor che-acp-conn-create))
  name
  proc
  pending      ; id -> done-fn
  next-id
  buf
  on-notify
  status       ; 'connecting | 'ready | 'closed | 'crashed
  exit-code)

(defun che-acp-client--send-rpc (conn method params done-fn)
  "Send JSON-RPC request METHOD with PARAMS on CONN, invoking DONE-FN."
  (let* ((id (setf (che-acp-conn-next-id conn) (1+ (che-acp-conn-next-id conn))))
         (req `((jsonrpc . "2.0") (id . ,id) (method . ,method)))
         (proc (che-acp-conn-proc conn)))
    (when params
      (setq req (append req (list (cons 'params params)))))
    (if (and proc (funcall (plist-get proc :live-p)))
        (progn
          (puthash id done-fn (che-acp-conn-pending conn))
          (unless (funcall (plist-get proc :send) (concat (che-host-json-encode req) "\n"))
            (remhash id (che-acp-conn-pending conn))
            (funcall done-fn `((error . ((message . "ACP subprocess not live")))))))
      (funcall done-fn `((error . ((message . "ACP subprocess not live")))))))
  nil)

(defun che-acp-client--handle-chunk (conn chunk)
  "Buffer CHUNK from ACP subprocess CONN and dispatch JSON-RPC lines."
  (setf (che-acp-conn-buf conn) (concat (or (che-acp-conn-buf conn) "") chunk))
  (let ((buf (che-acp-conn-buf conn))
        (pos 0))
    (while (string-match "\n" buf pos)
      (let* ((mbeg (match-beginning 0))
             (mend (match-end 0))
             (line (string-trim (substring buf pos mbeg))))
        (setq pos mend)
        (unless (string-empty-p line)
          (condition-case nil
              (let* ((msg (che-host-json-decode line))
                     (id (che-types-alist-get msg 'id)))
                (if id
                    (when-let* ((cb (gethash id (che-acp-conn-pending conn))))
                      (remhash id (che-acp-conn-pending conn))
                      (funcall cb msg))
                  (when-let* ((nfn (che-acp-conn-on-notify conn)))
                    (funcall nfn msg))))
            (error nil)))))
    (setf (che-acp-conn-buf conn) (substring buf pos))))

(defun che-acp-client-close (conn &optional crashed-p code)
  "Close ACP client connection CONN and fail any pending requests cleanly."
  (setf (che-acp-conn-status conn) (if crashed-p 'crashed 'closed)
        (che-acp-conn-exit-code conn) code)
  (when-let* ((proc (che-acp-conn-proc conn)))
    (when (ignore-errors (funcall (plist-get proc :live-p)))
      (ignore-errors (funcall (plist-get proc :kill))))
    (setf (che-acp-conn-proc conn) nil))
  (let ((cbs nil))
    (maphash (lambda (_k cb) (push cb cbs))
             (che-acp-conn-pending conn))
    (clrhash (che-acp-conn-pending conn))
    (dolist (cb (nreverse cbs))
      (funcall cb `((error . ((message . ,(if crashed-p
                                              (format "ACP child crashed (exit %s)" code)
                                            "ACP connection closed"))))))))
  t)

(defun che-acp-client-connect (name argv &optional opts done-fn)
  "Spawn external ACP agent NAME with ARGV asynchronously.
OPTS keys: :cwd :fiber :on-notify. Invokes DONE-FN with CONN after initialize."
  (let* ((fiber (plist-get opts :fiber))
         (conn (che-acp-conn-create
                :name name
                :pending (make-hash-table :test 'eql)
                :next-id 0 :buf ""
                :on-notify (plist-get opts :on-notify)
                :status 'connecting)))
    (when fiber
      (che-kernel-effect fiber (format "acp-client:%s" name)
                         (lambda () (che-acp-client-close conn nil))))
    (let ((spawned-proc
           (che-host-spawn
            (list :argv argv :cwd (or (plist-get opts :cwd) default-directory))
            (lambda (chunk) (che-acp-client--handle-chunk conn chunk))
            #'ignore
            (lambda (code _st)
              (unless (eq (che-acp-conn-status conn) 'closed)
                (che-acp-client-close conn t code))))))
      (if (memq (che-acp-conn-status conn) '(closed crashed))
          (when done-fn (funcall done-fn conn))
        (setf (che-acp-conn-proc conn) spawned-proc)
        (che-acp-client--send-rpc
         conn "initialize"
         `((protocolVersion . 1)
           (clientInfo . ((name . "che") (version . "0.1.0"))))
         (lambda (resp)
           (if (che-types-alist-get resp 'error)
               (progn
                 (setf (che-acp-conn-status conn) 'crashed)
                 (when done-fn (funcall done-fn conn)))
             (setf (che-acp-conn-status conn) 'ready)
             (when done-fn (funcall done-fn conn)))))))
    conn))

(defun che-acp-client-new-session (conn cwd done-fn)
  "Request `session/new' on ACP CONN rooted at CWD, passing response to DONE-FN."
  (che-acp-client--send-rpc conn "session/new" `((cwd . ,cwd)) done-fn))

(defun che-acp-client-prompt (conn session-id text done-fn)
  "Send `session/prompt' on CONN for SESSION-ID with TEXT, invoking DONE-FN."
  (che-acp-client--send-rpc
   conn "session/prompt"
   `((sessionId . ,session-id)
     (prompt . [((type . "text") (text . ,text))]))
   done-fn))

(defun che-acp-client-cancel (conn session-id done-fn)
  "Send `session/cancel' on CONN for SESSION-ID, invoking DONE-FN."
  (che-acp-client--send-rpc conn "session/cancel" `((sessionId . ,session-id)) done-fn))

(defun che-acp-client-register (ctx)
  "Register external ACP client component on kernel context CTX."
  (let ((conns nil))
    (che-kernel-register
     ctx
     (list :name 'acp-client
           :purpose "Connect to external agent sessions."
           :provides '(acp-client)
           :requires '()
           :activate
           (lambda (fiber)
             (che-kernel-effect fiber "acp-client:all"
                                (lambda ()
                                  (dolist (c conns) (che-acp-client-close c nil))
                                  (setq conns nil)))
             (list
              (cons 'acp-client
                    (lambda (op &rest args)
                      (pcase op
                        ('connect
                         (let* ((name (nth 0 args))
                                (argv (nth 1 args))
                                (opts (plist-put (copy-sequence (nth 2 args)) :fiber fiber))
                                (done (nth 3 args))
                                (c (che-acp-client-connect name argv opts done)))
                           (push c conns)
                           c))
                        ('prompt (apply #'che-acp-client-prompt args))
                        ('cancel (apply #'che-acp-client-cancel args))
                        ('close (apply #'che-acp-client-close args))
                        ('conns conns)
                        (_ (error "Unknown acp-client op: %S" op)))))))))))

(provide 'che-acp-client)
;;; che-acp-client.el ends here
