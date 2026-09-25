;;; chat-stream.el --- Streaming response handling -*- lexical-binding: t -*-

;; Copyright (C) 2026 chat.el contributors
;; License: 1PL (One Public License) - https://license.pub/1pl/

;; Author: chat.el contributors
;; Keywords: stream, sse, realtime

;; This file is not part of GNU Emacs.

;;; Commentary:

;; This module handles streaming (SSE) responses from LLM APIs.
;; It provides real-time display of AI responses character by character.

;;; Code:

(require 'cl-lib)
(require 'json)
(require 'seq)
(require 'subr-x)
(require 'chat-log)
(require 'chat-request-diagnostics)
(require 'chat-llm-request)
(require 'chat-stream-net)

(declare-function chat-llm-get-provider "chat-llm" (provider))
(declare-function chat-llm--request-config "chat-llm" (provider options))
(declare-function chat-llm--prepare-request "chat-llm" (provider messages options))
(declare-function chat-llm--curl-required-p "chat-llm" (config url))
(declare-function chat-llm--connection-profile "chat-llm" (config))
(declare-function chat-llm--curl-post-config
                  "chat-llm" (url headers &optional stream include config))
(declare-function chat-llm--make-curl-config-file "chat-llm" (config))
(declare-function chat-llm--send-curl-body "chat-llm" (process body))
(declare-function chat-llm--cleanup-curl-config "chat-llm" (process))
(declare-function chat-llm--delete-curl-config-file "chat-llm" (file))

;; ------------------------------------------------------------------
;; Variables
;; ------------------------------------------------------------------

(defvar-local chat-stream--partial-line ""
  "Incomplete SSE line carried between process filter calls.")

;; ------------------------------------------------------------------
;; SSE Parsing
;; ------------------------------------------------------------------

(defun chat-stream--parse-sse-line (line)
  "Parse a single SSE LINE.

Returns the data payload if this is a data line, nil otherwise.
Handles format: data: {...} or data:{...} (with or without space)"
  (cond
   ;; Standard format: "data: {...}"
   ((string-prefix-p "data: " line)
    (let ((data (substring line 6)))
      (unless (string= data "[DONE]")
        data)))
   ;; Non-standard format: "data:{...}" (no space)
   ((string-prefix-p "data:" line)
    (let ((data (substring line 5)))
      (unless (string= data "[DONE]")
        data)))))

(defun chat-stream--extract-content (json-string provider &optional config)
  "Extract content from JSON-STRING using request-local CONFIG for PROVIDER."
  (condition-case nil
      (let* ((json-object-type 'alist)
             (json-array-type 'list)
             (json-key-type 'symbol)
             (data (json-read-from-string json-string))
               (config (or config (chat-llm-get-provider provider)))
             (parser (or (plist-get config :stream-fn)
                         #'chat-stream--extract-openai-content)))
        (funcall parser data))
    (error nil)))

(defun chat-stream--extract-openai-content (data)
  "Extract stream content from OpenAI-compatible DATA."
  (let* ((choices (or (cdr (assoc 'choices data))
                      (cdr (assoc "choices" data))))
         (first-choice (car-safe choices))
         (delta (and (listp first-choice)
                     (or (cdr (assoc 'delta first-choice))
                         (cdr (assoc "delta" first-choice)))))
         (content (and (listp delta)
                       (or (cdr (assoc 'content delta))
                           (cdr (assoc "content" delta))))))
    (and (stringp content) content)))

(defun chat-stream--alist-get (alist key)
  "Return KEY from ALIST, accepting symbol or string keys."
  (or (cdr (assq key alist))
      (cdr (assoc key alist))
      (cdr (assoc (symbol-name key) alist))))

(defun chat-stream--ensure-call-acc (acc index)
  "Grow ACC so INDEX is a valid slot."
  (let ((vec (or acc (vector))))
    (while (<= (length vec) index)
      (setq vec
            (vconcat vec
                     (vector (list :id nil :name nil :argument-parts nil)))))
    vec))

(defun chat-stream--merge-tool-call-delta (acc call)
  "Merge one streamed CALL into ACC and return the new vector."
  (let* ((index (or (chat-stream--alist-get call 'index) 0))
         (function (chat-stream--alist-get call 'function))
         (id (chat-stream--alist-get call 'id))
         (name (or (and (listp function) (chat-stream--alist-get function 'name))
                   (chat-stream--alist-get call 'name)))
         (arguments (or (and (listp function)
                             (chat-stream--alist-get function 'arguments))
                        (chat-stream--alist-get call 'arguments)
                        ""))
         (vec (chat-stream--ensure-call-acc acc index))
         (current (aref vec index)))
    (when (and (stringp id) (not (string-empty-p id)))
      (setq current (plist-put current :id id)))
    (when (and (stringp name) (not (string-empty-p name)))
      (setq current (plist-put current :name name)))
    ;; Keep fragments newest first and join once after the stream ends.
    ;; Rebuilding the complete immutable argument string for every delta is
    ;; quadratic; a large apply_patch call can otherwise allocate gigabytes
    ;; before the model has finished sending a few hundred kilobytes.
    (when (and (stringp arguments) (not (string-empty-p arguments)))
      (setq current
            (plist-put current :argument-parts
                       (cons arguments (plist-get current :argument-parts)))))
    (aset vec index current)
    vec))

(defun chat-stream--normalize-finish-reason (reason)
  "Normalize provider REASON to the agent finish contract."
  (pcase reason
    ((or "max_tokens" "length") "length")
    ("tool_use" "tool_calls")
    (_ reason)))

(defun chat-stream--anthropic-tool-start (data)
  "Return an OpenAI-shaped tool delta for Anthropic start DATA."
  (let* ((index (or (chat-stream--alist-get data 'index) 0))
         (block (chat-stream--alist-get data 'content_block)))
    (when (and (listp block)
               (equal (chat-stream--alist-get block 'type) "tool_use"))
      `((index . ,index)
        (id . ,(chat-stream--alist-get block 'id))
        (name . ,(chat-stream--alist-get block 'name))
        (arguments . ,(let ((input (chat-stream--alist-get block 'input)))
                        (if (or (null input)
                                (and (hash-table-p input)
                                     (zerop (hash-table-count input))))
                            ""
                          (json-encode input))))))))

(defun chat-stream--anthropic-tool-delta (data)
  "Return an OpenAI-shaped tool delta for Anthropic delta DATA."
  (let ((delta (chat-stream--alist-get data 'delta)))
    (when (and (listp delta)
               (equal (chat-stream--alist-get delta 'type)
                      "input_json_delta"))
      `((index . ,(or (chat-stream--alist-get data 'index) 0))
        (arguments . ,(or (chat-stream--alist-get delta 'partial_json)
                          ""))))))

(defun chat-stream--extract-reasoning-data (data)
  "Return a reasoning text delta from decoded stream DATA."
  (let* ((choices (chat-stream--alist-get data 'choices))
         (first (car-safe choices))
         (openai-delta (and (listp first)
                            (chat-stream--alist-get first 'delta)))
         (delta (or openai-delta (chat-stream--alist-get data 'delta))))
    (when (listp delta)
      (let ((text (or (chat-stream--alist-get delta 'reasoning_content)
                      (chat-stream--alist-get delta 'reasoning)
                      (chat-stream--alist-get delta 'thinking))))
        (and (stringp text) text)))))

(defun chat-stream--bounded-error-text (value)
  "Return bounded single-line error text from VALUE, or nil."
  (when (and (stringp value) (not (string-empty-p value)))
    (replace-regexp-in-string
     "[[:space:]]+" " "
     (string-trim (substring value 0 (min (length value) 2048))))))

(defun chat-stream--provider-error-message (data)
  "Return the most specific provider error message in decoded DATA."
  (let* ((error-data (chat-stream--alist-get data 'error))
         (payload (chat-stream--alist-get data 'payload))
         (payload-error (and (listp payload)
                             (chat-stream--alist-get payload 'error))))
    (seq-some
     #'chat-stream--bounded-error-text
     (list
      (and (listp error-data) (chat-stream--alist-get error-data 'message))
      (and (listp error-data) (chat-stream--alist-get error-data 'detail))
      error-data
      (chat-stream--alist-get data 'message)
      (chat-stream--alist-get data 'detail)
      (and (listp payload-error)
           (chat-stream--alist-get payload-error 'message))
      (and (listp payload-error)
           (chat-stream--alist-get payload-error 'detail))
      payload-error
      (and (listp payload) (chat-stream--alist-get payload 'message))
      (and (listp payload) (chat-stream--alist-get payload 'detail))))))

(defun chat-stream-accumulate-payload (proc json-string)
  "Accumulate native stream metadata from JSON-STRING onto PROC."
  (when (and proc (stringp json-string) (not (string-empty-p json-string)))
    (condition-case nil
        (let* ((json-object-type 'alist)
               (json-array-type 'list)
               (json-key-type 'symbol)
               (data (json-read-from-string json-string))
               (choices (chat-stream--alist-get data 'choices))
               (first (car-safe choices))
               (delta (and (listp first) (chat-stream--alist-get first 'delta)))
               (message-delta (chat-stream--alist-get data 'delta))
               (reason
                (or (and (listp first)
                         (chat-stream--alist-get first 'finish_reason))
                    (and (listp message-delta)
                         (chat-stream--alist-get message-delta 'stop_reason))
                    (chat-stream--alist-get data 'stop_reason)))
               (calls
                (or (and (listp delta)
                         (chat-stream--alist-get delta 'tool_calls))
                    (and (listp first)
                         (let ((message (chat-stream--alist-get first 'message)))
                           (and (listp message)
                                (chat-stream--alist-get message 'tool_calls))))
                    (when-let ((start (chat-stream--anthropic-tool-start data)))
                      (list start))
                    (when-let ((tool-delta
                                (chat-stream--anthropic-tool-delta data)))
                      (list tool-delta))))
               (reasoning (chat-stream--extract-reasoning-data data))
               (event-type (or (chat-stream--alist-get data 'type)
                               (chat-stream--alist-get data 'kind))))
          (when (and (stringp reason) (not (string-empty-p reason)))
            (process-put proc 'chat-stream-finish-reason
                         (chat-stream--normalize-finish-reason reason)))
          (when (and (stringp reasoning) (not (string-empty-p reasoning)))
            ;; Pushed rather than concatenated: this is read once, when the
            ;; stream ends, and rebuilding all of it per delta made a long
            ;; reasoning trace quadratic to collect.
            (process-put proc 'chat-stream-reasoning-parts
                         (cons reasoning
                               (process-get proc
                                            'chat-stream-reasoning-parts))))
          (let ((error-data (chat-stream--alist-get data 'error))
                (provider-error (chat-stream--provider-error-message data)))
            (when (or (equal event-type "error") error-data provider-error)
              (process-put proc 'chat-stream-http-error
                           (or provider-error "Provider stream error"))))
          (dolist (call (if (listp calls) calls nil))
            (when (listp call)
              (process-put proc 'chat-stream-tool-calls-acc
                           (chat-stream--merge-tool-call-delta
                            (process-get proc 'chat-stream-tool-calls-acc)
                            call)))))
      (error nil))))

(defun chat-stream--parse-arguments (raw)
  "Parse streamed tool ARGUMENTS JSON into an alist."
  (cond
   ((and (stringp raw) (not (string-empty-p raw)))
    (condition-case nil
        (let ((json-object-type 'alist)
              (json-array-type 'list)
              (json-key-type 'string))
          (json-read-from-string raw))
      (error nil)))
   ((listp raw) raw)
   (t nil)))

(defun chat-stream--reasoning-text (proc)
  "Return the reasoning PROC accumulated, in arrival order."
  (when-let ((parts (and proc (process-get proc
                                           'chat-stream-reasoning-parts))))
    (apply #'concat (reverse parts))))

(defun chat-stream-raw-request (proc)
  "Return the request body PROC sent, or nil."
  (and proc (process-get proc 'chat-stream-raw-request)))

(defun chat-stream-raw-response (proc)
  "Return the response events PROC received, as one JSON array."
  (when-let ((parts (and proc (process-get proc 'chat-stream-raw-response-parts))))
    (concat "[\n" (mapconcat #'identity (nreverse parts) ",\n") "\n]")))

(defun chat-stream-native-result (proc)
  "Return accumulated native tool-calls and finish-reason from PROC."
  (let* ((acc (and proc (process-get proc 'chat-stream-tool-calls-acc)))
         (reason (and proc (process-get proc 'chat-stream-finish-reason)))
         (reasoning (chat-stream--reasoning-text proc))
         (calls nil))
    (when acc
      (dotimes (index (length acc))
        (let* ((item (aref acc index))
               (name (plist-get item :name))
               (raw (apply #'concat
                           (reverse (plist-get item :argument-parts)))))
          (when (and (stringp name) (not (string-empty-p name)))
            (push (list :id (or (plist-get item :id)
                                (format "call-%d" (1+ index)))
                        :name name
                        :arguments (or (chat-stream--parse-arguments raw) nil))
                  calls)))))
    (append (when calls (list :tool-calls (nreverse calls)))
            (when reason (list :finish-reason reason))
            (when reasoning (list :reasoning reasoning)))))

;; ------------------------------------------------------------------
;; Buffer Insertion
;; ------------------------------------------------------------------

;; ------------------------------------------------------------------
;; Main Stream Function
;; ------------------------------------------------------------------

(defun chat-stream--curl-error-class (status)
  "Return a transport error class for curl exit STATUS."
  (cond
   ((memq status '(5 6)) 'dns)
   ((memq status '(7 28)) 'connect)
   ((eq status 22) 'http)
   ((memq status '(35 51 58 59 60 64 77 80 83 90 91)) 'tls)
   (t 'transport)))

(defun chat-stream--curl-stderr-detail (buffer)
  "Return a bounded trimmed error detail from BUFFER."
  (when (buffer-live-p buffer)
    (with-current-buffer buffer
      (string-trim
       (buffer-substring-no-properties
        (point-min) (min (point-max) 4097))))))

(defun chat-stream--curl-finish (process stderr-buffer on-data on-terminal)
  "Settle curl PROCESS once and release STDERR-BUFFER."
  (when (and (memq (process-status process) '(exit signal))
             (not (process-get process 'chat-stream-curl-settled)))
    (process-put process 'chat-stream-curl-settled t)
    (chat-llm--cleanup-curl-config process)
    (when (and (buffer-live-p (process-buffer process))
               (with-current-buffer (process-buffer process)
                 (and (stringp chat-stream--partial-line)
                      (not (string-empty-p chat-stream--partial-line)))))
      (funcall on-data process "\n"))
    (let* ((status (process-exit-status process))
           (detail (chat-stream--curl-stderr-detail stderr-buffer))
           (terminal
            (if (and (eq (process-status process) 'exit)
                     (zerop status))
                '(:status ok)
              (list
               :status 'error
               :class (chat-stream--curl-error-class status)
               :message
               (format "curl stream failed with exit %s%s"
                       status
                       (if (string-empty-p (or detail ""))
                           ""
                         (concat ": " detail)))))))
      (when (buffer-live-p stderr-buffer)
        (kill-buffer stderr-buffer))
      (funcall on-terminal process terminal))))

(defun chat-stream--curl-post
    (envelope buffer on-data on-terminal)
  "Stream one curl POST for ENVELOPE into BUFFER."
  (let* ((url (chat-llm-request-envelope-url envelope))
         (headers (chat-llm-request-envelope-headers envelope))
         (body (chat-llm-request-envelope-body-bytes envelope))
         (config (chat-llm-request-envelope-transport-policy envelope))
         (curl (or (executable-find "curl")
                   (error "curl executable not found in PATH")))
         (stderr-buffer (generate-new-buffer " *chat-stream-curl-error*"))
         (curl-config
          (chat-llm--curl-post-config url headers t nil config))
         (curl-config-file (chat-llm--make-curl-config-file curl-config))
         process)
    (condition-case err
        (progn
          (setq process
                (make-process
                 :name "chat-stream-curl"
                 :buffer buffer
                 :command (list curl "--config" curl-config-file
                                "--data-binary" "@-")
                 :coding 'binary
                 :connection-type 'pipe
                 :noquery t
                 :stderr stderr-buffer
                 :filter on-data
                 :sentinel
                 (lambda (proc _event)
                   (chat-stream--curl-finish
                    proc stderr-buffer on-data on-terminal))))
          (process-put process 'chat-curl-config-file curl-config-file)
          (chat-llm--send-curl-body process body)
          process)
      (error
       (when (and process (process-live-p process))
         (delete-process process))
       (chat-llm--delete-curl-config-file curl-config-file)
       (when (buffer-live-p stderr-buffer)
         (kill-buffer stderr-buffer))
       (signal (car err) (cdr err))))))

(defun chat-stream--cancel-response-timer (process)
  "Cancel PROCESS's request deadline timer, if any."
  (when-let ((timer (process-get process 'chat-stream-response-timer)))
    (cancel-timer timer)
    (process-put process 'chat-stream-response-timer nil)))

(defun chat-stream-request (provider messages callback &optional options)
  "Make streaming request to PROVIDER with MESSAGES.

CALLBACK is called with each content chunk as it arrives.
OPTIONS is an optional plist of request parameters.
Returns the network process.

Direct requests use the in-process TLS and HTTP/1.1 transport.  Explicit or
active inherited proxies use curl with a private request config and stdin body.
Both paths return structured terminal state on the process."
  ;; Check dependencies
  (unless (fboundp 'chat-llm-get-provider)
    (error "chat-llm-get-provider not defined - check chat-llm.el is loaded"))
  (unless (fboundp 'chat-llm--prepare-request)
    (error "chat-llm--prepare-request not defined - check chat-llm.el is loaded"))
  (let* ((_ (chat-log-timing-mark "headers"))
         (opts (plist-put (copy-tree options) :stream t))
         (envelope (chat-llm--prepare-request provider messages opts))
         (config (chat-llm-request-envelope-transport-policy envelope))
         (url (chat-llm-request-envelope-url envelope))
         (headers (chat-llm-request-envelope-headers envelope))
         (body-encoded (chat-llm-request-envelope-body-bytes envelope))
         (request-id (plist-get (chat-llm-request-envelope-identity envelope)
                                :request-id))
         (reasoning-callback (plist-get options :on-reasoning))
         (payload-callback (plist-get options :on-payload))
         (timeout (chat-llm-request-envelope-timeout envelope))
         (_ (chat-log-timing-mark "build"))
         (body-str (chat-llm-request-body-text envelope))
         (_ (chat-log-timing-mark "encode"))
         ;; Buffer for the SSE layer's partial-line state
         (buffer (generate-new-buffer " *chat-stream*"))
         (use-curl (chat-llm--curl-required-p config url))
         (process nil))

    (with-current-buffer buffer
      (setq-local chat-stream--partial-line ""))

    (chat-log "[REQUEST] %s | %d bytes | %d messages | transport %s"
              url
              (string-bytes body-encoded)
              (length messages)
              (if use-curl "private-curl" "in-process"))
    (when request-id
      (chat-request-diagnostics-record-raw
       request-id 'request body-str "application/json"))
    (chat-log-timing-mark "log")
    (condition-case err
        (progn
          (let ((on-data
                 (lambda (proc chunk)
                   ;; A stream that reached its completion marker is
                   ;; transport-complete even when the body framing was
                   ;; close-delimited and never said so.
                   (when (string-match-p
                          "^data: ?\\[DONE\\]\\s-*$\\|\"type\": ?\"message_stop\""
                          chunk)
                     (process-put proc 'chat-stream-net-saw-done t))
                   (chat-stream--handle-output
                    proc chunk provider callback reasoning-callback
                    payload-callback config)))
                (on-terminal
                 (lambda (proc terminal)
                   (unless (process-get proc 'chat-stream-request-settled)
                     (let* ((provider-error
                             (process-get proc 'chat-stream-http-error))
                            (settled-terminal
                             (if provider-error
                                 (list :status 'error :class 'provider
                                       :message provider-error)
                               terminal)))
                       (process-put proc 'chat-stream-request-settled t)
                       (chat-stream--cancel-response-timer proc)
                       (process-put proc 'chat-stream-terminal settled-terminal)
                       (when (eq (plist-get settled-terminal :status) 'error)
                         (process-put proc 'chat-stream-http-error
                                      (plist-get settled-terminal :message)))
                       (chat-log
                        "[STREAM] Input complete: %d chunks, %d bytes, status %s"
                        (or (process-get proc 'chat-stream-input-chunks) 0)
                        (or (process-get proc 'chat-stream-input-bytes) 0)
                        (or (plist-get settled-terminal :status) 'unknown))
                       (let ((process-buffer (process-buffer proc)))
                         (when (buffer-live-p process-buffer)
                           (kill-buffer process-buffer))))))))
            (setq process
                  (if use-curl
                      (chat-stream--curl-post
                       envelope buffer on-data on-terminal)
                    (chat-stream-net-post
                     url headers body-encoded on-data on-terminal
                     (plist-get
                      (chat-llm--connection-profile config)
                      :connect-timeout))))
            (unless use-curl
              (set-process-buffer process buffer))
            (when (and (numberp timeout) (> timeout 0))
              (process-put
               process 'chat-stream-response-timer
               (run-at-time
                timeout nil
                (lambda (proc seconds)
                  (unless (process-get proc 'chat-stream-request-settled)
                    (let ((terminal
                           (list :status 'error :class 'timeout
                                 :message
                                 (format "Model request timed out after %s seconds"
                                         seconds))))
                      (when-let ((id (process-get proc 'chat-request-id)))
                        (chat-request-diagnostics-record
                         id 'error :process proc :timeout seconds
                         :error (plist-get terminal :message)
                         :summary "Streaming request timed out"))
                      (funcall on-terminal proc terminal)
                      (when (process-live-p proc)
                        (delete-process proc)))))
                process timeout)))))
      (error
       (when request-id
         (chat-request-diagnostics-record
          request-id
          'error
          :error (error-message-string err)
          :summary "Failed to start stream"))
       (chat-log "[STREAM] connect FAILED: %s" (error-message-string err))
       (kill-buffer buffer)
       (signal (car err) (cdr err))))
    (chat-log-timing-mark "spawn")
    (process-put process 'chat-stream-raw-request body-str)
    (when request-id
      (process-put process 'chat-request-id request-id)
      (chat-request-diagnostics-record
       request-id
       'stream-started
       :process process
       :transport 'stream
       :summary (format "Started streaming request to %s" provider)))
    (when (and request-id (numberp timeout) (> timeout 0))
      (chat-request-diagnostics-record
       request-id 'timeout-armed
       :process process :timeout timeout
       :summary (format "Streaming timeout armed for %s seconds" timeout)))
    (chat-log "[STREAM] Process started: %S" process)
    (chat-log-timing-mark "diagnostics")
    process))

(defun chat-stream--handle-output
    (proc string provider callback
          &optional reasoning-callback payload-callback config)
  "Handle output STRING from process PROC."
  ;; Per-process-filter file writes made a burst of tiny provider chunks do
  ;; hundreds of synchronous write-region calls on Emacs's UI thread.  Keep
  ;; counters on the process and emit one bounded terminal summary instead.
  (process-put proc 'chat-stream-input-chunks
               (1+ (or (process-get proc 'chat-stream-input-chunks) 0)))
  (process-put proc 'chat-stream-input-bytes
               (+ (or (process-get proc 'chat-stream-input-bytes) 0)
                  (string-bytes string)))
  (condition-case err
      (let ((decoded-str (decode-coding-string string 'utf-8)))
        (with-current-buffer (process-buffer proc)
          (let* ((combined (concat (or chat-stream--partial-line "") decoded-str))
                 (complete-lines (split-string combined "\n"))
                 (has-trailing-newline (string-suffix-p "\n" combined))
                 (request-id (process-get proc 'chat-request-id)))
            (setq chat-stream--partial-line
                  (if has-trailing-newline
                      ""
                    (car (last complete-lines))))
            (unless has-trailing-newline
              (setq complete-lines (butlast complete-lines)))
            (dolist (line complete-lines)
              (let* ((clean-line (string-trim-right line "\r"))
                     (data (chat-stream--parse-sse-line clean-line)))
                (if data
                    (progn
                      (process-put proc 'chat-stream-raw-response-parts
                                   (cons data
                                         (process-get
                                          proc 'chat-stream-raw-response-parts)))
                      (when request-id
                        (chat-request-diagnostics-record-raw
                         request-id 'response data "text/event-stream"))
                      (chat-stream-accumulate-payload proc data)
                      (when payload-callback
                        (condition-case callback-error
                            (funcall payload-callback data)
                          (error
                           (chat-log
                            "[STREAM] Payload callback error: %s"
                            (error-message-string callback-error)))))
                      (when reasoning-callback
                        (let* ((json-object-type 'alist)
                               (json-array-type 'list)
                               (decoded (condition-case nil
                                            (json-read-from-string data)
                                          (error nil)))
                               (reasoning
                                (and decoded
                                     (chat-stream--extract-reasoning-data
                                      decoded))))
                          (when (and (stringp reasoning)
                                     (not (string-empty-p reasoning)))
                            ;; Recorded nowhere before, so a model thinking
                            ;; for a minute registered as a request that had
                            ;; produced nothing at all.
                            (when request-id
                              (chat-request-diagnostics-record
                               request-id
                               'stream-reasoning
                               :process proc
                               :chars (length reasoning)
                               :summary "Receiving reasoning"))
                            (condition-case callback-error
                                (funcall reasoning-callback reasoning)
                              (error
                               (chat-log
                                "[STREAM] Reasoning callback error: %s"
                                (error-message-string callback-error)))))))
                      (let ((content
                             (chat-stream--extract-content
                              data provider config)))
                        (when (and (stringp content) (not (string-empty-p content)))
                          (when-let* ((trace
                                       (and request-id
                                            (chat-request-diagnostics-get
                                             request-id))))
                            (chat-request-diagnostics-record
                             request-id
                             'stream-chunk
                             :process proc
                             :summary (format "Received %d streamed chunks"
                                              (1+ (or (chat-request-trace-stream-chunk-count
                                                       trace)
                                                      0)))))
                          (condition-case callback-error
                              (funcall callback content)
                            (error
                             (chat-log "[STREAM] Callback error: %s"
                                       (error-message-string callback-error)))))))
                  ;; Not an SSE data line: an HTTP error body arrives as a
                  ;; plain JSON object, so capture its message for the
                  ;; sentinel to surface.
                  (unless (string-empty-p clean-line)
                    (when request-id
                      (chat-request-diagnostics-record-raw
                       request-id 'response clean-line "application/json"))
                    (chat-stream-accumulate-payload proc clean-line))))))))
    (error
     (when-let ((request-id (process-get proc 'chat-request-id)))
       (chat-request-diagnostics-record
        request-id
        'error
        :process proc
        :error (error-message-string err)
        :summary "Failed to process stream output"))
     (chat-log "[STREAM] Error in handle-output: %s" (error-message-string err)))))

(provide 'chat-stream)
;;; chat-stream.el ends here
