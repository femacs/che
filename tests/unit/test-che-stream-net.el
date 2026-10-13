;;; test-che-stream-net.el --- Tests for the in-process transport -*- lexical-binding: t -*-

;; Copyright (C) 2026 che contributors

;; Author: che contributors
;; Keywords: tests

;; This file is not part of GNU Emacs.

;;; Commentary:

;; Unit tests for che-stream-net, the in-process HTTP/1.1 streaming
;; transport.  The server side is an Emacs in-process TCP server, so no
;; test here touches the network.

;;; Code:

(require 'ert)
(require 'cl-lib)
(require 'test-helper)
(require 'che-stream-net)

;; ------------------------------------------------------------------
;; Test server
;; ------------------------------------------------------------------

(defun test-che-stream-net--server (responder)
  "Start a TCP server on 127.0.0.1:0 and return (SERVER . PORT).

RESPONDER is called with the client process once a full request has
arrived (headers plus Content-Length body bytes)."
  (let ((requests (make-hash-table)))
    (letrec
        ((server
          (make-network-process
           :name "test-che-stream-net-server"
           :server t :host "127.0.0.1" :service 0 :family 'ipv4
           :noquery t
           :filter
           (lambda (proc chunk)
             (puthash proc (concat (gethash proc requests) chunk) requests)
             (let ((text (gethash proc requests)))
               (when (and (string-match "\r\n\r\n" text)
                          (let* ((headers (substring text 0 (match-beginning 0)))
                                 (length (if (string-match
                                              "[Cc]ontent-[Ll]ength: \\([0-9]+\\)"
                                              headers)
                                             (string-to-number
                                              (match-string 1 headers))
                                           0)))
                            (>= (length text)
                                (+ (match-end 0) length))))
                 (funcall responder proc)))))))
      (cons server (cadr (process-contact server))))))

(defun test-che-stream-net--await (predicate)
  "Wait until PREDICATE is non-nil, failing after five seconds."
  (let ((deadline (+ (float-time) 5)))
    (while (and (not (funcall predicate)) (< (float-time) deadline))
      (accept-process-output nil 0.05 nil t)
      (sleep-for 0.05))
    (funcall predicate)))

(defmacro test-che-stream-net--with-server (responder &rest body)
  "Run BODY with a scripted server; `port' is bound to its port."
  (declare (indent 1))
  `(let ((server+port (test-che-stream-net--server ,responder)))
     (unwind-protect
         (let ((port (cdr server+port)))
           (che-stream-net-endpoint-health-clear)
           ,@body)
       (delete-process (car server+port))
       (che-stream-net-endpoint-health-clear))))

;; ------------------------------------------------------------------
;; Transport scenarios
;; ------------------------------------------------------------------

(ert-deftest che-stream-net-complete-chunked-stream-is-ok ()
  "A chunked body closed by its terminal chunk settles as ok."
  (test-che-stream-net--with-server
   (lambda (proc)
     (process-send-string
      proc
      (concat "HTTP/1.1 200 OK\r\n"
              "Content-Type: text/event-stream\r\n"
              "Transfer-Encoding: chunked\r\n\r\n"))
     (dolist (sse '("data: {\"a\":1}\n" "data: {\"b\":2}\n"))
       (process-send-string
        proc (format "%x\r\n%s\r\n" (string-bytes sse) sse)))
     (process-send-string proc "0\r\n\r\n")
     ;; Close after a beat so the client reads first.
     (run-at-time 0.2 nil #'delete-process proc))
   (let (chunks terminal)
     (che-stream-net-post
      (format "http://127.0.0.1:%d/v1/chat/completions" port)
      '(("Content-Type" . "application/json"))
      "{}"
      (lambda (_proc chunk) (push chunk chunks))
      (lambda (_proc term) (setq terminal term)))
     (should (test-che-stream-net--await (lambda () terminal)))
     (should (eq (plist-get terminal :status) 'ok))
     (should (equal (nreverse chunks)
                    '("data: {\"a\":1}\n" "data: {\"b\":2}\n"))))))

(ert-deftest che-stream-net-mid-stream-close-is-classified ()
  "EOF before the terminal chunk, with data received, is mid-stream-close."
  (test-che-stream-net--with-server
   (lambda (proc)
     (process-send-string
      proc
      (concat "HTTP/1.1 200 OK\r\n"
              "Content-Type: text/event-stream\r\n"
              "Transfer-Encoding: chunked\r\n\r\n"))
     (let ((sse "data: {\"a\":1}\n"))
       (process-send-string
        proc (format "%x\r\n%s\r\n" (string-bytes sse) sse)))
     ;; Cut the connection without the terminal chunk.
     (run-at-time 0.2 nil #'delete-process proc))
   (let (chunks terminal)
     (che-stream-net-post
      (format "http://127.0.0.1:%d/v1/chat/completions" port)
      nil "{}"
      (lambda (_proc chunk) (push chunk chunks))
      (lambda (_proc term) (setq terminal term)))
     (should (test-che-stream-net--await (lambda () terminal)))
     (should (eq (plist-get terminal :status) 'error))
     (should (eq (plist-get terminal :class) 'mid-stream-close))
     (should (string-match-p "closed mid-stream"
                             (plist-get terminal :message)))
     ;; What arrived before the cut was delivered, not lost.
     (should (equal (nreverse chunks) '("data: {\"a\":1}\n"))))))

(ert-deftest che-stream-net-http-error-body-carries-its-message ()
  "A non-2xx response surfaces the provider's error message."
  (test-che-stream-net--with-server
   (lambda (proc)
     (process-send-string
      proc
      (concat "HTTP/1.1 429 Too Many Requests\r\n"
              "Content-Type: application/json\r\n\r\n"
              "{\"error\":{\"message\":\"slow down\"}}"))
     (run-at-time 0.2 nil #'delete-process proc))
   (let (terminal)
     (che-stream-net-post
      (format "http://127.0.0.1:%d/v1/chat/completions" port)
      nil "{}"
      #'ignore
      (lambda (_proc term) (setq terminal term)))
     (should (test-che-stream-net--await (lambda () terminal)))
     (should (eq (plist-get terminal :class) 'http))
     (should (equal (plist-get terminal :message) "slow down")))))

(defun test-che-stream-net--deleted-outcome (&optional response classified)
  "Return terminal observations after a deleted event, preserving CLASSIFIED."
  (let ((pipe (make-pipe-process :name "stream-net-deleted-stub" :noquery t))
        observations)
    (unwind-protect
        (cl-letf (((symbol-function 'open-network-stream)
                   (lambda (&rest _) pipe)))
          (che-stream-net-post "http://192.0.2.1:81/v1/x" nil "{}" #'ignore
                               (lambda (_proc terminal) (push terminal observations)))
          (when response (che-stream-net--filter pipe response))
          (when classified (process-put pipe 'che-stream-terminal classified))
          (che-stream-net--sentinel pipe "deleted\n")
          (che-stream-net--sentinel pipe "deleted\n")
          observations)
      (che-stream-net-endpoint-health-clear)
      (when (process-live-p pipe) (delete-process pipe)))))

(ert-deftest che-stream-net-unclassified-delete-reports-connection-failure ()
  "A deletion without a named terminal result must settle rather than disappear."
  (let ((outcomes (test-che-stream-net--deleted-outcome)))
    (should (= 1 (length outcomes)))
    (should (eq 'error (plist-get (car outcomes) :status)))
    (should (eq 'connect (plist-get (car outcomes) :class)))
    (should (string-match-p "before any response" (plist-get (car outcomes) :message)))))

(ert-deftest che-stream-net-delete-preserves-buffered-http-error ()
  "A deletion cannot hide a received provider rejection."
  (let ((outcomes (test-che-stream-net--deleted-outcome
                   (concat "HTTP/1.1 400 Bad Request\r\n"
                           "Content-Type: application/json\r\n\r\n"
                           "{\"error\":{\"message\":\"request rejected\"}}"))))
    (should (= 1 (length outcomes)))
    (should (eq 'http (plist-get (car outcomes) :class)))
    (should (equal "request rejected" (plist-get (car outcomes) :message)))))

(ert-deftest che-stream-net-delete-preserves-non-json-http-error ()
  "Plaintext rejection and empty error bodies must settle without parser errors."
  (dolist (case '(("provider unavailable" . "provider unavailable")
                  (" \r\n\t" . "HTTP 404")))
    (let ((outcomes (test-che-stream-net--deleted-outcome
                     (concat "HTTP/1.1 404 Not Found\r\n\r\n" (car case)))))
      (should (= 1 (length outcomes)))
      (should (eq 'http (plist-get (car outcomes) :class)))
      (should (equal (cdr case) (plist-get (car outcomes) :message))))))

(ert-deftest che-stream-net-request-keeps-required-headers-before-body ()
  "An empty optional-header list cannot terminate required headers early."
  (dolist (headers '(nil (("Content-Type" . "application/json"))))
    (let* ((request (che-stream-net--build-request "example.invalid" 443 "/" headers "{}"))
           (boundary (string-match "\r\n\r\n" request))
           (head (substring request 0 boundary))
           (body (substring request (+ boundary 4))))
      (should (string-match-p "Content-Length: 2" head))
      (should (string-match-p "Connection: close" head))
      (should (string-match-p "Accept-Encoding: identity" head))
      (should (equal "{}" body)))))

(ert-deftest che-stream-net-delete-preserves-explicit-terminal ()
  "Cancellation or a previously named error stays authoritative and once-only."
  (dolist (terminal '((:status cancelled) (:status error :class timeout :message "timed out")))
    (let ((outcomes (test-che-stream-net--deleted-outcome nil terminal)))
      (should (= 1 (length outcomes)))
      (should (equal terminal (car outcomes))))))

(ert-deftest che-stream-net-connect-failure-classifies-by-event ()
  "A refused or unresolvable connection classifies from the sentinel event."
  (dolist (case '(("failed with code 61\n" . connect)
                  ("failed to resolve name\n" . dns)))
    (let ((pipe (make-pipe-process :name "stream-net-fail-stub" :noquery t))
          terminal)
      (unwind-protect
          (cl-letf (((symbol-function 'open-network-stream)
                     (lambda (&rest _) pipe)))
            (che-stream-net-endpoint-health-clear)
            (che-stream-net-post "http://192.0.2.1:81/v1/x" nil "{}"
                                  #'ignore
                                  (lambda (_proc term) (setq terminal term)))
            ;; The connection never opens; the OS refusal arrives instead.
            (che-stream-net--sentinel pipe (car case))
            (should terminal)
            (should (eq (plist-get terminal :class) (cdr case)))
            (should (eq (plist-get terminal :status) 'error)))
        (che-stream-net-endpoint-health-clear)
        (when (process-live-p pipe)
          (delete-process pipe))))))

(ert-deftest che-stream-net-eof-before-headers-is-a-transport-failure ()
  "A server that closes without answering is not an empty success."
  (test-che-stream-net--with-server
   (lambda (proc)
     ;; Answer nothing; just hang up.
     (delete-process proc))
   (let (terminal)
     (che-stream-net-post
      (format "http://127.0.0.1:%d/v1/chat/completions" port)
      nil "{}"
      #'ignore
      (lambda (_proc term) (setq terminal term)))
     (should (test-che-stream-net--await (lambda () terminal)))
     (should (eq (plist-get terminal :status) 'error))
     (should (memq (plist-get terminal :class) '(connect mid-stream-close))))))

(ert-deftest che-stream-net-connect-timeout-hands-the-process-to-its-timer ()
  "The connect timer's callback receives the process it guards.
The lambda declared the argument and never got it, so the timeout path
itself errored with wrong-number-of-arguments instead of reporting the
timeout."
  (let* ((che-stream-connect-timeout 0.2)
         (che-stream-slow-check-interval 60)
         (pipe (make-pipe-process :name "stream-net-connect-stub"
                                  :noquery t))
         terminal)
    (unwind-protect
        (cl-letf (((symbol-function 'open-network-stream)
                   (lambda (&rest _) pipe)))
          (che-stream-net-endpoint-health-clear)
          (che-stream-net-post "http://192.0.2.1:81/v1/x" nil "{}"
                                #'ignore
                                (lambda (_proc term) (setq terminal term)))
          (should (test-che-stream-net--await (lambda () terminal)))
          (should (eq (plist-get terminal :class) 'connect))
          (should (string-match-p "no connection after"
                                  (plist-get terminal :message))))
      (che-stream-net-endpoint-health-clear)
      (when (process-live-p pipe)
        (delete-process pipe)))))

(ert-deftest che-stream-net-disabled-idle-limit-only-notices-a-slow-stream ()
  "Disabling the idle boundary preserves indefinite slowness notices."
  (test-che-stream-net--with-server
   (lambda (_proc)
     ;; Accept the request and then say nothing for a long time.
     )
   (let ((che-stream-idle-timeout nil)
         (che-stream-slow-notice-seconds 0.5)
         (che-stream-slow-check-interval 0.2))
     ;; Bound before posting: `let' would evaluate the request with the
     ;; defaults, arming the watcher with the production interval.
     (let ((proc (che-stream-net-post
                  (format "http://127.0.0.1:%d/v1/chat/completions" port)
                  nil "{}"
                  #'ignore
                  #'ignore)))
       (unwind-protect
           (progn
             (sleep-for 1.5)
             (accept-process-output nil 0.1 nil t)
             ;; Still connected, still waiting, no terminal verdict.
             (should (process-live-p proc))
             (should (null (process-get proc 'che-stream-terminal)))
             (should (process-get proc 'che-stream-net-slow-noticed)))
         (when (process-live-p proc)
           (delete-process proc)))))))

(ert-deftest che-stream-net-stream-arrives-incrementally ()
  "Chunks reach the callback as they arrive, not in one lump at the end."
  (test-che-stream-net--with-server
   (lambda (proc)
     (process-send-string
      proc (concat "HTTP/1.1 200 OK\r\n"
                   "Content-Type: text/event-stream\r\n"
                   "Transfer-Encoding: chunked\r\n\r\n"))
     (dotimes (i 3)
       (let* ((sse (format "data: {\"n\":%d}\n" i))
              (delay (* 0.3 (1+ i))))
         (run-at-time delay nil
                      (lambda (p line)
                        (when (process-live-p p)
                          (process-send-string
                           p (format "%x\r\n%s\r\n"
                                     (string-bytes line) line))))
                      proc sse)))
     (run-at-time 1.3 nil
                  (lambda (p)
                    (when (process-live-p p)
                      (process-send-string p "0\r\n\r\n")
                      (run-at-time 0.2 nil #'delete-process p)))
                  proc))
   (let (arrivals terminal proc)
     (setq proc
           (che-stream-net-post
            (format "http://127.0.0.1:%d/v1/chat/completions" port)
            nil "{}"
            (lambda (_p chunk)
              (push (float-time) arrivals))
            (lambda (_p term) (setq terminal term))))
     (unwind-protect
         (progn
           (should (test-che-stream-net--await (lambda () terminal)))
           (should (eq (plist-get terminal :status) 'ok))
           ;; Three lines arrived over ~1s; a lumped delivery would record
           ;; them all at the final instant.
           (should (= (length arrivals) 3))
           ;; Arrivals are newest-first; snapshot one reversal so the two
           ;; nths do not reverse the same list twice in place.  The
           ;; reversed list is ascending (earliest first), so the latest
           ;; arrival minus the earliest must exceed the inter-chunk gap.
           (let ((timestamps (nreverse arrivals)))
             (should (> (- (nth 2 timestamps) (nth 0 timestamps)) 0.2))))
       (when (process-live-p proc)
         (delete-process proc))))))

(ert-deftest che-stream-net-multibyte-arrives-unsplit ()
  "A multibyte character split across chunks is delivered whole.

The delivery is line-aligned, so a UTF-8 sequence is never cut at a
chunk boundary."
  (test-che-stream-net--with-server
   (lambda (proc)
     (let* ((text (encode-coding-string "中文内容\n" 'utf-8))
            (first (substring text 0 3))
            (second (substring text 3)))
       (process-send-string
        proc
        (format
         "HTTP/1.1 200 OK\r\nConnection: close\r\nContent-Length: %d\r\n\r\n"
         (length text)))
       (process-send-string proc first)
       (run-at-time 0.1 nil
                    (lambda ()
                      (process-send-string proc second)
                      (run-at-time 0.2 nil #'delete-process proc)))))
   (let ((received nil) terminal)
     (che-stream-net-post
      (format "http://127.0.0.1:%d/" port)
      nil "{}"
      (lambda (_proc chunk)
        (push (decode-coding-string chunk 'utf-8) received))
      (lambda (_proc term) (setq terminal term)))
     (should (test-che-stream-net--await (lambda () terminal)))
     (should (equal (nreverse received) '("中文内容\n"))))))

(ert-deftest che-stream-net-content-length-completes-without-final-newline ()
  "EOF flush counts a complete final body line toward HTTP framing."
  (test-che-stream-net--with-server
   (lambda (proc)
     (process-send-string
      proc "HTTP/1.1 200 OK\r\nContent-Length: 2\r\nConnection: close\r\n\r\n{}")
     (run-at-time 0.05 nil #'delete-process proc))
   (let (chunks terminal)
     (che-stream-net-post
      (format "http://127.0.0.1:%d/" port) nil "{}"
      (lambda (_proc chunk) (push chunk chunks))
      (lambda (_proc term) (setq terminal term)))
     (should (test-che-stream-net--await (lambda () terminal)))
     (should (eq (plist-get terminal :status) 'ok))
     (should (equal (apply #'concat (nreverse chunks)) "{}")))))

(ert-deftest che-stream-net-chunked-eof-cannot-use-content-length ()
  "Content-Length cannot replace the missing terminal chunk."
  (test-che-stream-net--with-server
   (lambda (proc)
     (process-send-string
      proc (concat "HTTP/1.1 200 OK\r\nTransfer-Encoding: chunked\r\n"
                   "Content-Length: 2\r\nConnection: close\r\n\r\n2\r\n{}\r\n"))
     (run-at-time 0.05 nil #'delete-process proc))
   (let (terminal)
     (che-stream-net-post
      (format "http://127.0.0.1:%d/" port) nil "{}" #'ignore
      (lambda (_proc term) (setq terminal term)))
     (should (test-che-stream-net--await (lambda () terminal)))
     (should (eq (plist-get terminal :status) 'error))
     (should (eq (plist-get terminal :class) 'mid-stream-close)))))

(ert-deftest che-stream-net-incomplete-content-length-remains-truncated ()
  "Flushing a partial line cannot complete a response missing body bytes."
  (test-che-stream-net--with-server
   (lambda (proc)
     (process-send-string
      proc "HTTP/1.1 200 OK\r\nContent-Length: 3\r\nConnection: close\r\n\r\n{}")
     (run-at-time 0.05 nil #'delete-process proc))
   (let (terminal)
     (che-stream-net-post
      (format "http://127.0.0.1:%d/" port) nil "{}" #'ignore
      (lambda (_proc term) (setq terminal term)))
     (should (test-che-stream-net--await (lambda () terminal)))
     (should (eq (plist-get terminal :status) 'error))
     (should (eq (plist-get terminal :class) 'mid-stream-close)))))

;; ------------------------------------------------------------------
;; Endpoint health
;; ------------------------------------------------------------------

(ert-deftest che-stream-net-endpoint-cools-down-after-repeated-failures ()
  "Consecutive failures past the threshold cool an endpoint down."
  (che-stream-net-endpoint-health-clear)
  (let ((che-stream-endpoint-failure-threshold 3)
        (che-stream-endpoint-cooldown-seconds 60))
    (dotimes (_ 2)
      (che-stream-net-endpoint-record-failure "a:443" 'connect))
    (should (che-stream-net-endpoint-available-p "a:443"))
    (che-stream-net-endpoint-record-failure "a:443" 'connect)
    (should-not (che-stream-net-endpoint-available-p "a:443"))
    ;; The cooldown expiry is the half-open trial: available again.
    (should (che-stream-net-endpoint-available-p
             "a:443" (+ (float-time) 120))))
  (che-stream-net-endpoint-health-clear))

(ert-deftest che-stream-net-endpoint-success-clears-the-record ()
  "A clean completion resets consecutive failure counting."
  (che-stream-net-endpoint-health-clear)
  (let ((che-stream-endpoint-failure-threshold 3))
    (dotimes (_ 4)
      (che-stream-net-endpoint-record-failure "b:443" 'stall))
    (should-not (che-stream-net-endpoint-available-p "b:443"))
    (che-stream-net-endpoint-record-success "b:443")
    (should (che-stream-net-endpoint-available-p "b:443"))
    (should (null (gethash "b:443"
                           che-stream-net--endpoint-health))))
  (che-stream-net-endpoint-health-clear))

(ert-deftest che-stream-net-choose-skips-a-cooling-endpoint ()
  "The first available base URL wins; a cooling one is skipped."
  (che-stream-net-endpoint-health-clear)
  (let ((che-stream-endpoint-failure-threshold 2))
    (dotimes (_ 2)
      (che-stream-net-endpoint-record-failure "hot:443" 'connect))
    (should (equal (che-stream-net-choose-base-url
                    '("https://hot/v1" "https://cold/v1"))
                   "https://cold/v1"))
    ;; When everything is cooling, the earliest cooldown wins the
    ;; half-open trial rather than the request failing outright.
    (dotimes (_ 2)
      (che-stream-net-endpoint-record-failure "cold:443" 'connect))
    (should (member (che-stream-net-choose-base-url
                     '("https://hot/v1" "https://cold/v1"))
                    '("https://hot/v1" "https://cold/v1"))))
  (che-stream-net-endpoint-health-clear))

(ert-deftest che-stream-net-defines-each-setting-once ()
  "Every `defcustom' in the transport is one contract, not two.

A duplicated `defcustom che-stream-connect-timeout' survived for as long
as the second copy shadowed the first: a reader who changed the documented
one was changing nothing, and the two copies had already drifted apart in
their documentation.  Naming each setting once is asserted from the source
rather than reviewed, which is how the duplicate stayed invisible."
  (with-temp-buffer
    (insert-file-contents
     (expand-file-name "lisp/core/che-stream-net.el" che-test-root-dir))
    (let ((names nil))
      (goto-char (point-min))
      (while (re-search-forward "^(defcustom \\([a-z0-9-]+\\)" nil t)
        (push (match-string 1) names))
      (should names)
      (should (equal (length names) (length (delete-dups (copy-sequence names))))))))

(ert-deftest che-stream-net-cooldown-doubles-with-failures ()
  "Each failure past the threshold doubles the cooldown, capped."
  (che-stream-net-endpoint-health-clear)
  (let ((che-stream-endpoint-failure-threshold 1)
        (che-stream-endpoint-cooldown-seconds 60)
        (che-stream-endpoint-cooldown-max-seconds 1800))
    (che-stream-net-endpoint-record-failure "c:443" 'connect)
    (let ((first (plist-get (gethash "c:443" che-stream-net--endpoint-health)
                            :cooldown-until)))
      (che-stream-net-endpoint-record-failure "c:443" 'connect)
      (let ((second
             (plist-get (gethash "c:443" che-stream-net--endpoint-health)
                        :cooldown-until)))
        (should (> (- second (float-time)) 90))
        (should (> (- second (float-time)) (- first (float-time)))))))
  (che-stream-net-endpoint-health-clear))

(ert-deftest che-stream-net-idle-timeout-settles-once-and-cleans-watchdog ()
  "A connected silent request is finite and owns its terminal timer."
  (test-che-stream-net--with-server
   #'ignore
   (let ((che-stream-idle-timeout 0.15)
         (che-stream-slow-check-interval 0.02)
         (terminals 0) terminal proc)
     (unwind-protect
         (progn
           (setq proc
                 (che-stream-net-post
                  (format "http://127.0.0.1:%d/v1/chat/completions" port)
                  nil "{}" #'ignore
                  (lambda (_proc value)
                    (cl-incf terminals) (setq terminal value))))
           (should (test-che-stream-net--await (lambda () terminal)))
           (should (eq 'idle-timeout (plist-get terminal :class)))
           (should-not (process-live-p proc))
           (che-stream-net--finalize proc)
           (should (= 1 terminals))
           (should-not (memq (process-get proc 'che-stream-net-watchdog)
                             timer-list)))
       (when (and proc (process-live-p proc)) (delete-process proc))))))

(ert-deftest che-stream-net-idle-heartbeats-reset-the-frozen-limit ()
  "Raw SSE heartbeats keep a request alive beyond its original idle limit."
  (test-che-stream-net--with-server
   #'ignore
   (let ((che-stream-idle-timeout 0.3)
         (che-stream-slow-check-interval 0.02)
         proc terminal)
     (unwind-protect
         (progn
           (setq proc (che-stream-net-post
                       (format "http://127.0.0.1:%d/v1/x" port) nil "{}" #'ignore
                       (lambda (_proc value) (setq terminal value))))
           (should (test-che-stream-net--await
                    (lambda () (process-get proc 'che-stream-net-started-at))))
           (should (= 0.3 (process-get proc 'che-stream-net-idle-timeout)))
           ;; Changing preferences after admission cannot change this request.
           (setq che-stream-idle-timeout 0.01)
           (che-stream-net--filter proc "HTTP/1.1 200 OK\r\nContent-Type: text/event-stream\r\n\r\n")
           (dotimes (_ 6)
             (sleep-for 0.08)
             (che-stream-net--filter proc ": heartbeat\n\n")
             (should (process-live-p proc))
             (should-not terminal))
           (should (test-che-stream-net--await (lambda () terminal)))
           (should (eq 'idle-timeout (plist-get terminal :class))))
       (when (and proc (process-live-p proc)) (delete-process proc))))))

(ert-deftest che-stream-net-idle-watch-cannot-revive-cancelled-request ()
  "A late owned watchdog callback cannot alter cancellation or fire twice."
  (test-che-stream-net--with-server
   #'ignore
   (let ((che-stream-idle-timeout 0.3)
         (che-stream-slow-check-interval 0.02)
         proc terminal (count 0))
     (unwind-protect
         (progn
           (setq proc (che-stream-net-post
                       (format "http://127.0.0.1:%d/v1/x" port) nil "{}" #'ignore
                       (lambda (_proc value) (cl-incf count) (setq terminal value))))
           (should (test-che-stream-net--await
                    (lambda () (process-get proc 'che-stream-net-started-at))))
           (let* ((watchdog (process-get proc 'che-stream-net-watchdog))
                  (callback (timer--function watchdog))
                  (arguments (timer--args watchdog)))
             (process-put proc 'che-stream-terminal '(:status cancelled))
             (delete-process proc)
             (che-stream-net--finalize proc)
             (apply callback arguments)
             (should (= 1 count))
             (should (eq 'cancelled (plist-get terminal :status)))
             (should-not (memq watchdog timer-list))))
       (when (and proc (process-live-p proc)) (delete-process proc))))))

(provide 'test-che-stream-net)
;;; test-che-stream-net.el ends here
