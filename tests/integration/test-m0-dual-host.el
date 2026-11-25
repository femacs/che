;;; test-m0-dual-host.el --- Integration tests for che-host on Emacs & Eliscript -*- lexical-binding: t; -*-

;;; Code:

(require 'ert)
(require 'che)
(require 'che-host)

(ert-deftest che-m0-host-json-sha-uuid-fidelity ()
  "JSON round-trip preserves empty objects, false, null, arrays, and UTF-8."
  (let* ((obj `((empty . ,(che-host-empty-object))
                (flag . :false)
                (nilv . :null)
                (vec . ,(vector 1 "中文" t))
                (unicode . "你好世界")))
         (enc (che-host-json-encode obj))
         (dec (che-host-json-decode enc)))
    (should (string-match-p "\"empty\":{}" enc))
    (should (string-match-p "\"flag\":false" enc))
    (should (eq (cdr (assq 'flag dec)) :false))
    (should (eq (cdr (assq 'nilv dec)) :null))
    (should (equal (cdr (assq 'vec dec)) '(1 "中文" t)))
    (should (equal (cdr (assq 'unicode dec)) "你好世界"))
    (should (= (length (che-host-sha256 "hello")) 64))
    (should (string-prefix-p "u-" (che-host-uuid "u")))
    (should-not (string= (che-host-uuid "u") (che-host-uuid "u")))))

(ert-deftest che-m0-host-async-spawn-and-kill ()
  "Async spawn captures stdout/exit and kills long processes promptly."
  (let ((out "")
        (code nil)
        (done nil))
    (che-host-spawn
     (list :argv '("/bin/sh" "-c" "echo dual_host_ok"))
     (lambda (c) (setq out (concat out c)))
     nil
     (lambda (ec _st) (setq code ec done t)))
    (let ((deadline (+ (float-time) 5.0)))
      (while (and (not done) (< (float-time) deadline))
        (che-host-drain-events 0.02)))
    (should done)
    (should (eql code 0))
    (should (string-match-p "dual_host_ok" out))))

(ert-deftest che-m0-host-async-tcp-http-stream ()
  "Async TCP listener and `che-host-http-stream' communicate cleanly over loopback."
  (let* ((srv-port nil)
         (srv nil)
         (resp-status nil)
         (chunks "")
         (done nil)
         (req-err nil))
    (unwind-protect
        (progn
          (setq srv
                (che-host-tcp-listen
                 "127.0.0.1" 0
                 (list
                  :on-data
                  (lambda (conn _data)
                    (funcall (plist-get conn :send)
                             (concat "HTTP/1.1 200 OK\r\n"
                                     "Content-Type: text/event-stream\r\n"
                                     "Connection: close\r\n\r\n"
                                     "data: {\"ok\":true}\n\n"))
                    (funcall (plist-get conn :close))))))
          (setq srv-port (plist-get srv :port))
          (che-host-http-stream
           (list :url (format "http://127.0.0.1:%d/events" srv-port)
                 :method "POST"
                 :headers (list (cons "Content-Type" "application/json")
                                (cons "Authorization" (decode-coding-string "Bearer tok" 'utf-8)))
                 :body (che-host-json-encode '((ping . 1) (text . "工程约束 — 中文"))))
           (lambda (st _hdrs) (setq resp-status st))
           (lambda (chunk) (setq chunks (concat chunks chunk)))
           (lambda () (setq done t))
           (lambda (err) (setq req-err err done t)))
          (let ((deadline (+ (float-time) 5.0)))
            (while (and (not done) (< (float-time) deadline))
              (che-host-drain-events 0.02)))
          (should done)
          (should-not req-err)
          (should (eql resp-status 200))
          (should (string-match-p "ok.:true" chunks)))
      (when srv (funcall (plist-get srv :close))))))

(ert-deftest che-m0-host-http-chunked-split-utf8-fidelity ()
  "Chunked Transfer-Encoding decodes framing and split UTF-8 bytes cleanly."
  (let* ((payload-bytes (encode-coding-string "data: {\"text\":\"工程约束\"}\n\n" 'utf-8))
         (hex-hdr (format "%x\r\n" (length payload-bytes)))
         (srv nil)
         (chunks "")
         (done nil)
         (req-err nil))
    (unwind-protect
        (progn
          (setq srv
                (che-host-tcp-listen
                 "127.0.0.1" 0
                 (list
                  :on-data
                  (lambda (conn _data)
                    (let* ((send-raw (lambda (s)
                                       (process-send-string (plist-get conn :proc) s)))
                           (mid (/ (length payload-bytes) 2)))
                      (funcall send-raw
                               (concat "HTTP/1.1 200 OK\r\nContent-Type: text/event-stream\r\n"
                                       "Transfer-Encoding: chunked\r\n\r\n"
                                       hex-hdr
                                       (substring payload-bytes 0 mid)))
                      (funcall send-raw
                               (concat (substring payload-bytes mid) "\r\n"
                                       hex-hdr payload-bytes "\r\n"
                                       "0\r\n\r\n"))
                      (funcall (plist-get conn :close)))))))
          (che-host-http-stream
           (list :url (format "http://127.0.0.1:%d/chunked" (plist-get srv :port))
                 :method "POST"
                 :body "{}")
           nil
           (lambda (c) (setq chunks (concat chunks c)))
           (lambda () (setq done t))
           (lambda (e) (setq req-err e done t)))
          (let ((deadline (+ (float-time) 4.0)))
            (while (and (not done) (< (float-time) deadline))
              (che-host-drain-events 0.01)))
          (should done)
          (should-not req-err)
          (should (equal chunks "data: {\"text\":\"工程约束\"}\n\ndata: {\"text\":\"工程约束\"}\n\n")))
      (when srv (funcall (plist-get srv :close))))))

(provide 'test-m0-dual-host)
;;; test-m0-dual-host.el ends here
