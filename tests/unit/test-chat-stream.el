;;; test-chat-stream.el --- Tests for streaming response -*- lexical-binding: t -*-

;; Copyright (C) 2026 chat.el contributors

;; Author: chat.el contributors
;; Keywords: tests

;; This file is not part of GNU Emacs.

;;; Commentary:

;; Unit tests for streaming response functionality.

;;; Code:

(require 'ert)
(require 'cl-lib)
(require 'test-helper)
(require 'chat-stream)
(require 'chat-request-diagnostics)

(ert-deftest chat-stream-parse-sse-line-extracts-data ()
  "Test parsing SSE format line."
  (let ((result (chat-stream--parse-sse-line "data: {\"content\": \"hello\"}")))
    (should (stringp result))
    (should (string= result "{\"content\": \"hello\"}"))))

(ert-deftest chat-stream-parse-sse-line-ignores-other ()
  "Test that non-data lines are ignored."
  (should-not (chat-stream--parse-sse-line "event: message"))
  (should-not (chat-stream--parse-sse-line "id: 123"))
  (should-not (chat-stream--parse-sse-line ""))
  (should-not (chat-stream--parse-sse-line ": comment")))

(ert-deftest chat-stream-extract-content-from-kimi-chunk ()
  "Test extracting content from Kimi stream chunk."
  ;; Build JSON string properly
  (let* ((json-data '(("choices" . ((("delta" . (("content" . " world"))))))))
         (chunk (json-encode json-data)))
    (should (string= (chat-stream--extract-content chunk 'kimi) " world"))))

(ert-deftest chat-stream-extract-content-uses-provider-stream-hook ()
  "Test stream extraction honors provider specific parser hooks."
  (chat-llm-register-provider 'stream-hook-test
                              :protocol 'openai
                              :stream-fn (lambda (json-data)
                                           (cdr (assoc 'text json-data))))
  (should (string=
           (chat-stream--extract-content "{\"text\":\"hooked\"}" 'stream-hook-test)
           "hooked")))

(ert-deftest chat-stream-extract-content-returns-nil-on-done ()
  "Test that [DONE] signal returns nil."
  (should-not (chat-stream--extract-content "[DONE]" 'kimi))
  (should-not (chat-stream--extract-content "data: [DONE]" 'kimi)))

(ert-deftest chat-stream-handle-output-joins-partial-lines ()
  "Test that partial SSE lines are buffered across chunks."
  (let ((buffer (generate-new-buffer " *chat-stream-test*"))
        (received nil))
    (unwind-protect
        (let ((proc (make-pipe-process :name "chat-stream-test"
                                       :buffer buffer
                                       :noquery t)))
          (with-current-buffer buffer
            (setq-local chat-stream--partial-line ""))
          (chat-stream--handle-output
           proc
           "data: {\"choices\":[{\"delta\":{\"content\":\"hel"
           'kimi
           (lambda (chunk)
             (push chunk received)))
          (should (null received))
          (chat-stream--handle-output
           proc
           "lo\"}}]}\n"
           'kimi
           (lambda (chunk)
             (push chunk received)))
          (should (equal received '("hello")))
          (delete-process proc))
      (when (buffer-live-p buffer)
        (kill-buffer buffer)))))

(ert-deftest chat-stream-handle-output-exposes-complete-payloads ()
  "The normalized runtime can observe each complete raw SSE payload."
  (let ((buffer (generate-new-buffer " *chat-stream-payload-test*"))
        payloads)
    (unwind-protect
        (let ((proc (make-pipe-process :name "chat-stream-payload-test"
                                       :buffer buffer :noquery t)))
          (with-current-buffer buffer
            (setq-local chat-stream--partial-line ""))
          (chat-stream--handle-output
           proc "data: {\"choices\":[{\"delta\":{\"content\":\"ok\"}}]}\n"
           'kimi #'ignore nil
           (lambda (payload) (push payload payloads)))
          (should (= (length payloads) 1))
          (should (string-match-p "\\\"content\\\":\\\"ok\\\""
                                  (car payloads)))
          (delete-process proc))
      (when (buffer-live-p buffer)
        (kill-buffer buffer)))))

(ert-deftest chat-stream-handle-output-does-not-log-every-process-chunk ()
  "Busy stream filters keep metrics in memory instead of writing per chunk."
  (let ((buffer (generate-new-buffer " *chat-stream-log-test*"))
        (writes 0))
    (unwind-protect
        (let ((proc (make-pipe-process :name "chat-stream-log-test"
                                       :buffer buffer :noquery t)))
          (with-current-buffer buffer
            (setq-local chat-stream--partial-line ""))
          (cl-letf (((symbol-function 'chat-log--write)
                     (lambda (&rest _args) (setq writes (1+ writes)))))
            (chat-stream--handle-output
             proc "data: {\"choices\":[{\"delta\":{\"content\":\"a\"}}]}\n"
             'kimi #'ignore)
            (chat-stream--handle-output
             proc "data: {\"choices\":[{\"delta\":{\"content\":\"b\"}}]}\n"
             'kimi #'ignore))
          (should (= writes 0))
          (should (= (process-get proc 'chat-stream-input-chunks) 2))
          (should (> (process-get proc 'chat-stream-input-bytes) 0))
          (delete-process proc))
      (when (buffer-live-p buffer)
        (kill-buffer buffer)))))

(ert-deftest chat-stream-handle-output-records-stream-diagnostics ()
  "Test stream output updates diagnostics chunk counters."
  (let ((buffer (generate-new-buffer " *chat-stream-diag*"))
        (chat-request-diagnostics--traces (make-hash-table :test 'equal))
        snapshot)
    (unwind-protect
        (let ((proc (make-pipe-process :name "chat-stream-diag"
                                       :buffer buffer
                                       :noquery t)))
          (puthash "req-stream"
                   (make-chat-request-trace
                    :id "req-stream"
                    :mode 'chat
                    :provider 'kimi
                    :model 'kimi
                    :phase 'streaming
                    :started-at (current-time)
                    :updated-at (current-time))
                   chat-request-diagnostics--traces)
          (process-put proc 'chat-request-id "req-stream")
          (with-current-buffer buffer
            (setq-local chat-stream--partial-line ""))
          (chat-stream--handle-output
           proc
           "data: {\"choices\":[{\"delta\":{\"content\":\"hello\"}}]}\n"
           'kimi
           (lambda (_chunk)))
          (setq snapshot (chat-request-diagnostics-snapshot "req-stream"))
          (should (= (plist-get snapshot :stream-chunk-count) 1))
          (delete-process proc))
      (when (buffer-live-p buffer)
        (kill-buffer buffer)))))

(ert-deftest chat-stream-raw-payload-is-opt-in-and-separate ()
  "A complete SSE payload enters only the bounded raw diagnostic view."
  (let ((buffer (generate-new-buffer " *chat-stream-raw-diag*"))
        (chat-request-diagnostics--traces (make-hash-table :test 'equal))
        (chat-request-diagnostics-raw-capture-enabled t))
    (unwind-protect
        (let* ((id (chat-request-diagnostics-create 'chat 'kimi "model"))
               (proc (make-pipe-process :name "chat-stream-raw-diag"
                                        :buffer buffer :noquery t))
               (payload "{\"choices\":[{\"delta\":{\"content\":\"private stream\"}}]}"))
          (process-put proc 'chat-request-id id)
          (with-current-buffer buffer
            (setq-local chat-stream--partial-line ""))
          (chat-stream--handle-output
           proc (concat "data: " payload "\n") 'kimi #'ignore)
          (let ((raw (chat-request-diagnostics-raw-snapshot id)))
            (should (= 1 (length (plist-get raw :events))))
            (should (equal payload
                           (plist-get (car (plist-get raw :events)) :data)))
            (should-not
             (string-match-p
              "private stream"
              (prin1-to-string (chat-request-diagnostics-snapshot id)))))
          (delete-process proc))
      (when (buffer-live-p buffer)
        (kill-buffer buffer)))))

(ert-deftest chat-stream-request-records-its-bounded-raw-request ()
  "The streaming request body uses the same explicit raw diagnostic path."
  (let* ((chat-request-diagnostics--traces (make-hash-table :test 'equal))
         (chat-request-diagnostics-raw-capture-enabled t)
         (id (chat-request-diagnostics-create 'chat 'deepseek "model"))
         (stand-in (make-pipe-process :name "chat-stream-raw-request"
                                      :noquery t)))
    (unwind-protect
        (cl-letf (((symbol-function 'chat-llm-get-provider)
                   (lambda (&rest _)
                     '(:model "model"
                       :base-url "https://example.invalid")))
                  ((symbol-function 'chat-llm--make-headers)
                   (lambda (&rest _) nil))
                  ((symbol-function 'chat-llm--build-request)
                   (lambda (&rest _)
                     '((messages . [((content . "private stream request"))]))))
                  ((symbol-function 'chat-stream-net-post)
                   (lambda (&rest _) stand-in)))
          (chat-stream-request 'deepseek nil #'ignore (list :request-id id))
          (let* ((raw (chat-request-diagnostics-raw-snapshot id))
                 (events (plist-get raw :events)))
            (should (= 1 (length events)))
            (should (eq 'request (plist-get (car events) :direction)))
            (should (string-match-p "private stream request"
                                    (plist-get (car events) :data)))))
      (when (process-live-p stand-in)
        (delete-process stand-in)))))

(ert-deftest chat-stream-handle-output-does-not-require-diagnostics-trace ()
  "An optional request id must not make diagnostics part of the data path."
  (let ((buffer (generate-new-buffer " *chat-stream-no-trace*"))
        (chat-request-diagnostics--traces (make-hash-table :test 'equal))
        payloads
        chunks)
    (unwind-protect
        (let ((proc (make-pipe-process :name "chat-stream-no-trace"
                                       :buffer buffer
                                       :noquery t)))
          (process-put proc 'chat-request-id "unregistered-request")
          (with-current-buffer buffer
            (setq-local chat-stream--partial-line ""))
          (chat-stream--handle-output
           proc
           (concat
            "data: {\"choices\":[{\"delta\":{\"content\":\"first\"}}]}\n"
            "data: {\"choices\":[{\"delta\":{\"content\":\" second\"}}]}\n")
           'kimi
           (lambda (chunk) (push chunk chunks))
           nil
           (lambda (payload) (push payload payloads)))
          (should (equal (nreverse chunks) '("first" " second")))
          (should (= (length payloads) 2))
          (delete-process proc))
      (when (buffer-live-p buffer)
        (kill-buffer buffer)))))

(ert-deftest chat-stream-captures-http-error-payload ()
  "Test non-SSE JSON error bodies are captured for the sentinel."
  (let ((buffer (generate-new-buffer " *stream-err-test*"))
        (proc nil))
    (unwind-protect
        (progn
          (setq proc (start-process "stream-err-test" buffer "true"))
          (chat-stream--handle-output
           proc
           "{\"error\":{\"message\":\"bad key\",\"type\":\"invalid_authentication_error\"}}\n"
           'kimi
           #'ignore)
          (should (equal (process-get proc 'chat-stream-http-error)
                         "bad key")))
      (when (and proc (process-live-p proc))
        (delete-process proc))
      (when (buffer-live-p buffer)
        (kill-buffer buffer)))))

(ert-deftest chat-stream-preserves-provider-error-envelope-details ()
  "Known provider envelopes retain their bounded diagnostic text."
  (let ((buffer (generate-new-buffer " *stream-provider-errors*"))
        proc)
    (unwind-protect
        (progn
          (setq proc (start-process "stream-provider-errors" buffer "true"))
          (dolist (case
                   '(("{\"type\":\"error\",\"error\":\"quota exhausted\"}"
                      . "quota exhausted")
                     ("{\"kind\":\"error\",\"payload\":{\"message\":\"context too long\"}}"
                      . "context too long")
                     ("{\"error\":{\"detail\":\"bad request shape\"}}"
                      . "bad request shape")))
            (chat-stream-accumulate-payload proc (car case))
            (should (equal (process-get proc 'chat-stream-http-error)
                           (cdr case)))))
      (when (and proc (process-live-p proc))
        (delete-process proc))
      (when (buffer-live-p buffer)
        (kill-buffer buffer)))))

(ert-deftest chat-stream-accumulates-native-tool-calls ()
  "Test streamed tool_call deltas are merged into a native result."
  (let ((buffer (generate-new-buffer " *chat-stream-tools*"))
        (proc nil))
    (unwind-protect
        (progn
          (setq proc (start-process "chat-stream-tools" buffer "true"))
          (chat-stream-accumulate-payload
           proc
           "{\"choices\":[{\"delta\":{\"tool_calls\":[{\"index\":0,\"id\":\"call-1\",\"function\":{\"name\":\"demo-tool\",\"arguments\":\"{\\\"in\"}}]}}]}")
          (chat-stream-accumulate-payload
           proc
           "{\"choices\":[{\"delta\":{\"tool_calls\":[{\"index\":0,\"function\":{\"arguments\":\"put\\\":\\\"hi\\\"}\"}}]},\"finish_reason\":\"tool_calls\"}]}")
          (let ((result (chat-stream-native-result proc)))
            (should (string= (plist-get result :finish-reason) "tool_calls"))
            (should (= (length (plist-get result :tool-calls)) 1))
            (should (string= (plist-get (car (plist-get result :tool-calls)) :name)
                             "demo-tool"))
            (should (equal (plist-get (car (plist-get result :tool-calls)) :arguments)
                           '(("input" . "hi"))))))
      (when (and proc (process-live-p proc))
        (delete-process proc))
      (when (buffer-live-p buffer)
        (kill-buffer buffer)))))

(ert-deftest chat-stream-tool-call-arguments-stay-fragmented-until-complete ()
  "Tool argument deltas do not rebuild the full string while streaming."
  (let ((acc nil))
    (dotimes (_ 200)
      (setq acc
            (chat-stream--merge-tool-call-delta
             acc '((index . 0) (function . ((arguments . "x")))))))
    (let ((item (aref acc 0)))
      (should-not (plist-member item :arguments))
      (should (= (length (plist-get item :argument-parts)) 200)))))

(ert-deftest chat-stream-accumulates-anthropic-tool-and-stop-deltas ()
  "Test native tool input and nested stop reasons share the stream contract."
  (let ((buffer (generate-new-buffer " *chat-stream-anthropic-tools*"))
        proc)
    (unwind-protect
        (progn
          (setq proc (start-process "chat-stream-anthropic-tools" buffer "true"))
          (chat-stream-accumulate-payload
           proc
           "{\"type\":\"content_block_start\",\"index\":1,\"content_block\":{\"type\":\"tool_use\",\"id\":\"tool-1\",\"name\":\"demo-tool\",\"input\":{}}}")
          (chat-stream-accumulate-payload
           proc
           "{\"type\":\"content_block_delta\",\"index\":1,\"delta\":{\"type\":\"input_json_delta\",\"partial_json\":\"{\\\"input\\\":\\\"hi\\\"}\"}}")
          (chat-stream-accumulate-payload
           proc
           "{\"type\":\"message_delta\",\"delta\":{\"stop_reason\":\"max_tokens\"}}")
          (let* ((result (chat-stream-native-result proc))
                 (call (car (plist-get result :tool-calls))))
            (should (equal (plist-get result :finish-reason) "length"))
            (should (equal (plist-get call :id) "tool-1"))
            (should (equal (plist-get call :name) "demo-tool"))
            (should (equal (plist-get call :arguments)
                           '(("input" . "hi"))))))
      (when (and proc (process-live-p proc))
        (delete-process proc))
      (when (buffer-live-p buffer)
        (kill-buffer buffer)))))

(ert-deftest chat-stream-accumulates-reasoning-and-terminal-errors ()
  "Test reasoning deltas and provider error events remain typed."
  (let ((buffer (generate-new-buffer " *chat-stream-reasoning*"))
        proc)
    (unwind-protect
        (progn
          (setq proc (start-process "chat-stream-reasoning" buffer "true"))
          (chat-stream-accumulate-payload
           proc
           "{\"type\":\"content_block_delta\",\"index\":0,\"delta\":{\"type\":\"thinking_delta\",\"thinking\":\"check inputs\"}}")
          (chat-stream-accumulate-payload
           proc
           "{\"type\":\"error\",\"error\":{\"message\":\"stream failed\"}}")
          (should
           (equal (plist-get (chat-stream-native-result proc) :reasoning)
                  "check inputs"))
          (should
           (equal (process-get proc 'chat-stream-http-error)
                  "stream failed")))
      (when (and proc (process-live-p proc))
        (delete-process proc))
      (when (buffer-live-p buffer)
        (kill-buffer buffer)))))

(ert-deftest chat-stream-reasoning-deltas-keep-their-order ()
  "Reasoning is collected per delta and read once, at the end.

Rebuilding the whole trace on every delta made a long one quadratic to
collect, so the deltas are pushed onto a list instead -- which puts them
in the wrong order unless the read reverses them."
  (let ((buffer (generate-new-buffer " *chat-stream-reasoning-order*"))
        proc)
    (unwind-protect
        (progn
          (setq proc (start-process "chat-stream-order" buffer "true"))
          (dolist (thought '("first" " then" " last"))
            (chat-stream-accumulate-payload
             proc
             (format "{\"type\":\"content_block_delta\",\"index\":0,\"delta\":{\"type\":\"thinking_delta\",\"thinking\":\"%s\"}}"
                     thought)))
          (should (equal (plist-get (chat-stream-native-result proc) :reasoning)
                         "first then last")))
      (when (and proc (process-live-p proc))
        (delete-process proc))
      (when (buffer-live-p buffer)
        (kill-buffer buffer)))))

(ert-deftest chat-stream-a-request-marks-its-own-phases ()
  "Timing the send only from the UI left a phase nothing could explain.

Two hundred milliseconds of every send sat inside one call into the
transport, where the pieces differ by kind: building a payload, encoding
it, appending to the log, and connecting -- and connecting is the one
cost that cannot be measured anywhere but the sender's own Emacs."
  (let ((log-file (make-temp-file "chat-stream-timing")))
    (unwind-protect
        (let ((chat-log-file log-file)
              (chat-log-enabled t)
              (chat-log-timings t)
              (stand-in (make-pipe-process :name "chat-stream-timing"
                                           :noquery t))
              posted)
          (unwind-protect
              (cl-letf
                  (((symbol-function 'chat-llm-get-provider)
                    (lambda (&rest _)
                      '(:model "test" :base-url "https://example.invalid")))
                   ((symbol-function 'chat-llm--make-headers)
                    (lambda (&rest _) '(("Authorization" . "Bearer x"))))
                   ((symbol-function 'chat-llm--build-request)
                    (lambda (&rest _) '(:messages [])))
                   ((symbol-function 'chat-stream-net-post)
                   (lambda (url headers body _on-data _on-terminal
                                &optional _connect-timeout)
                      (setq posted (list :url url :headers headers
                                         :body body))
                      stand-in)))
                (chat-log-timing-start)
                (chat-stream-request 'deepseek nil #'ignore)
                (chat-log-timing-report "stream send")
                (let ((logged (with-temp-buffer
                                (insert-file-contents log-file)
                                (buffer-string))))
                  (dolist (phase '("headers" "build" "encode" "log"
                                   "spawn" "diagnostics"))
                    (should (string-match-p (concat phase " [0-9]+")
                                            logged))))
                ;; In-process transport: the request went straight to the
                ;; network layer -- no curl config file, no command line
                ;; carrying the token.
                (should (string-match-p "messages" (plist-get posted :body)))
                (should (equal (plist-get posted :url)
                               "https://example.invalid/chat/completions")))
            (when (process-live-p stand-in)
              (delete-process stand-in))))
      (delete-file log-file))))

(ert-deftest chat-stream-direct-profile-passes-frozen-connect-timeout ()
  "The in-process stream receives the request-local connect timeout."
  (let ((stand-in (make-pipe-process :name "chat-stream-connect-timeout"
                                     :noquery t))
        observed)
    (unwind-protect
        (cl-letf (((symbol-function 'chat-llm--make-headers)
                   (lambda (&rest _) nil))
                  ((symbol-function 'chat-llm--build-request)
                   (lambda (&rest _) '(:messages [])))
                  ((symbol-function 'chat-stream-net-post)
                   (lambda (_url _headers _body _on-data _on-terminal
                                 &optional connect-timeout)
                     (setq observed connect-timeout)
                     stand-in)))
          (chat-stream-request
           'deepseek nil #'ignore
           '(:provider-config
             (:provider deepseek :model "fixture"
              :base-url "https://provider.example/v1"
              :connection-profile
              (:proxy-mode direct :connect-timeout 9))))
          (should (= observed 9)))
      (when (process-live-p stand-in)
        (delete-process stand-in)))))

(ert-deftest chat-stream-request-timeout-settles-and-stops-the-transport ()
  "A configured stream deadline becomes one terminal timeout."
  (let ((stand-in (make-pipe-process :name "chat-stream-request-timeout"
                                     :noquery t))
        diagnostics)
    (unwind-protect
        (cl-letf (((symbol-function 'chat-llm--make-headers)
                   (lambda (&rest _) nil))
                  ((symbol-function 'chat-llm--build-request)
                   (lambda (&rest _) '(:messages [])))
                  ((symbol-function 'chat-stream-net-post)
                   (lambda (_url _headers _body _on-data _on-terminal
                                 &optional _connect-timeout)
                     stand-in))
                  ((symbol-function 'chat-request-diagnostics-record)
                   (lambda (_id event &rest facts)
                     (push (cons event facts) diagnostics))))
          (let ((process
                 (chat-stream-request
                  'deepseek nil #'ignore
                  '(:request-id "stream-timeout"
                    :timeout 0.01
                    :provider-config
                    (:provider deepseek :model "fixture"
                     :base-url "https://provider.example/v1"
                     :connection-profile
                     (:proxy-mode direct :connect-timeout 9))))))
            (while (process-live-p process)
              (accept-process-output nil 0.02))
            (let ((terminal (process-get process 'chat-stream-terminal)))
              (should (eq 'error (plist-get terminal :status)))
              (should (eq 'timeout (plist-get terminal :class)))
              (should (string-match-p "0.01 seconds"
                                      (plist-get terminal :message))))
            (should (process-get process 'chat-stream-request-settled))
            (should-not (process-get process 'chat-stream-response-timer))
            (should (= 1 (cl-count 'timeout-armed diagnostics :key #'car)))
            (should (= 1 (cl-count 'error diagnostics :key #'car)))))
      (when (process-live-p stand-in)
        (delete-process stand-in)))))

(ert-deftest chat-stream-terminal-cancels-request-timeout ()
  "A normal terminal callback disarms the stream deadline."
  (let ((stand-in (make-pipe-process :name "chat-stream-terminal-timeout"
                                     :noquery t))
        terminal-callback)
    (unwind-protect
        (cl-letf (((symbol-function 'chat-llm--make-headers)
                   (lambda (&rest _) nil))
                  ((symbol-function 'chat-llm--build-request)
                   (lambda (&rest _) '(:messages [])))
                  ((symbol-function 'chat-stream-net-post)
                   (lambda (_url _headers _body _on-data on-terminal
                                 &optional _connect-timeout)
                     (setq terminal-callback on-terminal)
                     stand-in)))
          (chat-stream-request
           'deepseek nil #'ignore
           '(:timeout 30
             :provider-config
             (:provider deepseek :model "fixture"
              :base-url "https://provider.example/v1"
              :connection-profile
              (:proxy-mode direct :connect-timeout 9))))
          (should (timerp
                   (process-get stand-in 'chat-stream-response-timer)))
          (funcall terminal-callback stand-in '(:status ok))
          (should (process-get stand-in 'chat-stream-request-settled))
          (should-not (process-get stand-in 'chat-stream-response-timer))
          (should (eq 'ok
                      (plist-get (process-get stand-in 'chat-stream-terminal)
                                 :status))))
      (when (process-live-p stand-in)
        (delete-process stand-in)))))

(ert-deftest chat-stream-provider-error-overrides-successful-transport-close ()
  "An SSE error event owns terminal state even when the socket closed cleanly."
  (let ((stand-in (make-pipe-process :name "chat-stream-provider-terminal"
                                     :noquery t))
        terminal-callback)
    (unwind-protect
        (cl-letf (((symbol-function 'chat-llm--make-headers)
                   (lambda (&rest _) nil))
                  ((symbol-function 'chat-llm--build-request)
                   (lambda (&rest _) '(:messages [])))
                  ((symbol-function 'chat-stream-net-post)
                   (lambda (_url _headers _body _on-data on-terminal
                                 &optional _connect-timeout)
                     (setq terminal-callback on-terminal)
                     stand-in)))
          (chat-stream-request
           'deepseek nil #'ignore
           '(:provider-config
             (:provider deepseek :model "fixture"
              :base-url "https://provider.example/v1"
              :connection-profile
              (:proxy-mode direct :connect-timeout 9))))
          (process-put stand-in 'chat-stream-http-error "context too long")
          (funcall terminal-callback stand-in '(:status ok))
          (let ((terminal (process-get stand-in 'chat-stream-terminal)))
            (should (eq 'error (plist-get terminal :status)))
            (should (eq 'provider (plist-get terminal :class)))
            (should (equal "context too long"
                           (plist-get terminal :message)))))
      (when (process-live-p stand-in)
        (delete-process stand-in)))))

(ert-deftest chat-stream-explicit-proxy-uses-private-curl-transport ()
  "An explicit proxy never enters the direct in-process stream path."
  (let ((stand-in (make-pipe-process :name "chat-stream-explicit-proxy"
                                     :noquery t))
        dispatched)
    (unwind-protect
        (cl-letf (((symbol-function 'chat-llm--make-headers)
                   (lambda (&rest _) nil))
                  ((symbol-function 'chat-llm--build-request)
                   (lambda (&rest _) '(:messages [])))
                  ((symbol-function 'chat-stream--curl-post)
                   (lambda (&rest _args)
                     (setq dispatched 'curl)
                     stand-in))
                  ((symbol-function 'chat-stream-net-post)
                   (lambda (&rest _args)
                     (setq dispatched 'in-process)
                     stand-in)))
          (chat-stream-request
           'deepseek nil #'ignore
           '(:provider-config
             (:provider deepseek :model "fixture"
              :base-url "https://provider.example/v1"
              :connection-profile
              (:proxy-mode explicit :proxy-scheme http
               :proxy-host "proxy.example" :proxy-port 8080
               :connect-timeout 9 :request-timeout 60))))
          (should (eq dispatched 'curl)))
      (when (process-live-p stand-in)
        (delete-process stand-in)))))

(ert-deftest chat-stream-curl-classifies-http-failure-and-enables-fail-with-body ()
  "Proxy streams expose HTTP rejection instead of reporting false success."
  (should (eq 'http (chat-stream--curl-error-class 22)))
  (should
   (string-match-p
    "fail-with-body"
    (chat-llm--curl-post-config
     "https://provider.example/v1/chat/completions" nil t nil
     '(:connection-profile (:proxy-mode explicit
                            :proxy-scheme http
                            :proxy-host "proxy.example"
                            :proxy-port 8080)))))
  (should-not
   (string-match-p
    "fail-with-body"
    (chat-llm--curl-post-config
     "https://provider.example/v1/chat/completions" nil nil t
     '(:connection-profile (:proxy-mode direct))))))

(ert-deftest chat-stream-content-parser-stays-frozen-after-dispatch ()
  "A provider registry change cannot replace an in-flight stream parser."
  (let ((frozen-called nil)
        (mutable-called nil)
        (payload "{\"choices\":[]}"))
    (cl-letf (((symbol-function 'chat-llm-get-provider)
               (lambda (_provider)
                 (list :stream-fn
                       (lambda (_data)
                         (setq mutable-called t)
                         "mutable")))))
      (should
       (equal
        "frozen"
        (chat-stream--extract-content
         payload 'fixture
         (list :stream-fn
               (lambda (_data)
                 (setq frozen-called t)
                 "frozen")))))
      (should frozen-called)
      (should-not mutable-called))))

(ert-deftest chat-stream-private-curl-keeps-body-and-headers-out-of-argv ()
  "The streaming curl process receives secrets only through private channels."
  (let ((stand-in (make-pipe-process :name "chat-stream-private-curl"
                                     :noquery t))
        command config-file stderr-buffer sent-body result-buffer)
    (unwind-protect
        (cl-letf (((symbol-function 'executable-find)
                   (lambda (_program) "/usr/bin/curl"))
                  ((symbol-function 'make-process)
                   (lambda (&rest args)
                     (setq command (plist-get args :command)
                           stderr-buffer (plist-get args :stderr))
                     stand-in))
                  ((symbol-function 'process-send-string)
                   (lambda (_process value) (setq sent-body value)))
                  ((symbol-function 'process-send-eof) #'ignore))
          (setq result-buffer (generate-new-buffer " *chat-stream-private*"))
          (should
           (eq stand-in
               (chat-stream--curl-post
                (chat-llm-request-build-envelope
                 :provider 'fixture
                 :model "model"
                 :protocol 'openai
                 :url "https://provider.example/v1/chat/completions"
                 :headers '(("Authorization" . "Bearer private-stream-token"))
                 :body "{\"private\":\"stream body\"}"
                 :timeout 60
                 :transport-policy
                 '(:connection-profile
                   (:proxy-mode direct :connect-timeout 5
                    :request-timeout 60)))
                result-buffer #'ignore #'ignore)))
          (setq config-file (nth 2 command))
          (should-not
           (string-match-p "private-stream-token"
                           (mapconcat #'identity command " ")))
          (should-not
           (string-match-p "stream body"
                           (mapconcat #'identity command " ")))
          (should (= (logand (file-modes config-file) #o777) #o600))
          (should (string-match-p "stream body" sent-body)))
      (when (process-live-p stand-in)
        (delete-process stand-in))
      (chat-llm--delete-curl-config-file config-file)
      (when (buffer-live-p stderr-buffer)
        (kill-buffer stderr-buffer))
      (when (buffer-live-p result-buffer)
        (kill-buffer result-buffer)))))

(provide 'test-chat-stream)
;;; test-stream.el ends here
