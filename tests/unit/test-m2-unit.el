;;; test-m2-unit.el --- Protective unit tests for M2 Daemon, ACP, Mailbox & Subagent -*- lexical-binding: t; -*-

;;; Code:

(require 'ert)
(require 'che)
(require 'che-host)
(require 'che-types)
(require 'che-kernel)
(require 'che-config)
(require 'che-mailbox)
(require 'che-mailbox-subagent)
(require 'che-base-daemon)
(require 'che-base-acp-server)
(require 'che-assembly-acp-stdio)

(ert-deftest che-m2-proxy-cancel-ignores-late-response ()
  (let ((replies nil) (stopped 0) late)
    (cl-letf (((symbol-function 'che-host-http-stream)
               (lambda (_spec _headers chunk end _err)
                 (setq late (lambda () (funcall chunk "{}") (funcall end)))
                 (list :cancel (lambda () (cl-incf stopped))))))
      (let* ((proxy (che-base-daemon-make-proxy-binding 'test "unused" "fixture"))
             (request (funcall (che-port-binding-dispatch-fn proxy)
                               'ping (lambda (r) (push r replies))))
             (deadline (+ (float-time) 1)))
        (funcall (plist-get request :cancel))
        (funcall (plist-get request :cancel))
        (funcall late)
        (while (and (not replies) (< (float-time) deadline)) (che-host-drain-events 0.01))
        (should (= stopped 1))
        (should (equal replies '((:outcome unknown :reason "cancelled"))))))))

(ert-deftest che-m2-unit-daemon-stale-cleanup-and-rpc-errors ()
  "Stale daemon.json with bogus PID is deleted; unknown RPC methods return error."
  (let* ((tmp (make-temp-file "che-m2u-d-" t))
         (sf (expand-file-name "daemon.json" tmp)))
    (unwind-protect
        (progn
          (che-host-write-file sf "{\"pid\":99999999,\"port\":9}")
          (should (file-regular-p sf))
          (che-base-daemon--cleanup-stale-state sf)
          (should-not (file-regular-p sf))
          (let ((rt (che-assembly-acp-stdio-create (list :profile "pm2u" :root-dir tmp :cwd tmp))))
            (unwind-protect
                (should-error (che-base-daemon--dispatch-rpc rt "no.such.method" nil))
              (when-let* ((d (plist-get rt :dispose))) (funcall d)))))
      (delete-directory tmp t))))

(ert-deftest che-m2-unit-acp-handlers-and-error-codes ()
  "ACP message dispatcher validates missing sessions and unknown methods."
  (let* ((tmp (make-temp-file "che-m2u-a-" t))
         (rt (che-assembly-acp-stdio-create (list :profile "pm2ua" :root-dir tmp :cwd tmp)))
         (st (che-base-acp-create-server-state rt))
         (sent nil)
         (send-fn (lambda (s) (push (che-host-json-decode (string-trim s)) sent))))
    (unwind-protect
        (progn
          (che-base-acp-handle-message
           st '((jsonrpc . "2.0") (id . 1) (method . "session/set_mode")
                (params . ((sessionId . "missing-sid") (modeId . "readonly"))))
           send-fn)
          (should (eql (che-types-alist-get (che-types-alist-get (car sent) 'error) 'code) -32001))
          (che-base-acp-handle-message
           st '((jsonrpc . "2.0") (id . 2) (method . "session/unknown") (params))
           send-fn)
          (should (eql (che-types-alist-get (che-types-alist-get (car sent) 'error) 'code) -32601))
          (che-base-acp-handle-message
           st '((jsonrpc . "2.0") (id . 3) (method . "session/request_permission")
                (params . ((toolName . "read"))))
           send-fn)
          (should (equal (che-types-alist-get
                          (che-types-alist-get
                           (che-types-alist-get (car sent) 'result) 'outcome)
                          'decision)
                         "allow")))
      (when-let* ((d (plist-get rt :dispose))) (funcall d))
      (delete-directory tmp t))))

(ert-deftest che-m2-unit-subagent-depth-limit-and-mailbox-ack ()
  "Subagent enforces depth limit; mailbox send persists, queues, and acks cleanly."
  (let* ((tmp (make-temp-file "che-m2u-m-" t))
         (ctx (che-kernel-create-context "m2u"))
         (rejected nil))
    (unwind-protect
        (progn
          (che-subagent-spawn
           ctx (list :depth che-subagent-max-depth :prompt "too-deep")
           (lambda (r) (setq rejected r)))
          (should (eq (plist-get rejected :status) 'rejected))
          (let ((res (che-mailbox-send
                      (list :profile "pm2um" :root tmp
                            :from "local://a" :to "local://b" :mode 'queue :text "ping"))))
            (should (stringp (plist-get res :id)))
            (should-not (plist-get res :delivered))
            (should (= (length (che-mailbox-list-undelivered "pm2um" "local://b" tmp)) 1))
            (che-mailbox-ack "pm2um" (plist-get res :id) tmp)
            (should (= (length (che-mailbox-list-undelivered "pm2um" "local://b" tmp)) 0))))
      (che-kernel-dispose-context ctx)
      (delete-directory tmp t))))

(provide 'test-m2-unit)
;;; test-m2-unit.el ends here
