;;; che-model-runtime.el --- Unified model capability and transport runtime -*- lexical-binding: t -*-

;; Copyright (C) 2026 che contributors
;; Author: che contributors
;; Keywords: llm, runtime, streaming

;;; Commentary:

;; This is the one high-level request boundary.  SSE and asynchronous HTTP
;; both project into `che-model-event'.  Low-level transports remain
;; available to adapters, not application code.

;;; Code:

(require 'cl-lib)
(require 'json)
(require 'seq)
(require 'subr-x)
(require 'che-log)
(require 'che-llm)
(require 'che-stream)
(require 'che-model-capabilities)
(require 'che-connection-profile)
(require 'che-model-event)

(declare-function che-session-id "che-session" (session))
(declare-function che-session-root-directory "che-session" (session))
(declare-function che-session-parent-session-id "che-session" (session))
(declare-function che-session-metadata-get "che-session" (session key))

(defun che-model-runtime--session-identity-options (session)
  "Return request identity options projected from SESSION."
  (let (options)
    (when (and session (fboundp 'che-session-id))
      (setq options (plist-put options :session-id (che-session-id session)))
      (let ((bounded (lambda (value)
                       (and (stringp value) (< 0 (length value) 257) (copy-sequence value)))))
        (setq options
              (plist-put options :receipt-parent-facts
                         (list :session-id (che-session-id session)
                               :parent-session-id (funcall bounded (che-session-parent-session-id session))
                               :parent-task-id (funcall bounded (che-session-metadata-get session 'parentTaskId)))))))
    (when-let ((root (and session
                          (fboundp 'che-session-root-directory)
                          (che-session-root-directory session))))
      (setq options (plist-put options :project-root root)))
    options))

(defun che-model-runtime--deliver-event (observer callback event)
  "Deliver EVENT to request OBSERVER and then application CALLBACK.

An observer is diagnostic and cannot alter request delivery.  Its failures are
logged and the application callback still receives the original event."
  (when (functionp observer)
    (condition-case err
        (funcall observer event)
      (error
       (che-log "[MODEL] Request event observer failed: %s"
                 (error-message-string err)))))
  (funcall callback event))

(defun che-model-runtime--transport-options (options)
  "Return a copy of OPTIONS without runtime-internal controls."
  (let ((transport-options (copy-tree options))
        (identity-options
         (che-model-runtime--session-identity-options
          (plist-get options :connection-session))))
    (cl-remf transport-options :event-observer)
    (cl-remf transport-options :connection-session)
    (cl-remf transport-options :receipt-parent-facts)
    (while identity-options
      (setq transport-options
            (plist-put transport-options
                       (pop identity-options)
                       (pop identity-options))))
    transport-options))

(defun che-model-runtime--request-id ()
  "Return a process-local model request id."
  (format "request-%x-%x" (truncate (* 1000 (float-time)))
          (random most-positive-fixnum)))

(defun che-model-runtime--json (json-string)
  "Decode JSON-STRING into symbol-keyed alists and lists."
  (che-stream--decode-payload json-string))

(defun che-model-runtime--tool-deltas (data)
  "Return normalized raw tool deltas from stream DATA."
  (let* ((choices (che-stream--alist-get data 'choices))
         (first (car-safe choices))
         (delta (and (listp first) (che-stream--alist-get first 'delta)))
         (calls
          (or (and (listp delta)
                   (che-stream--alist-get delta 'tool_calls))
              (when-let* ((start (che-stream--anthropic-tool-start data)))
                (list start))
              (when-let* ((part (che-stream--anthropic-tool-delta data)))
                (list part)))))
    (mapcar
     (lambda (call)
       (let* ((fn (che-stream--alist-get call 'function))
              (index (or (che-stream--alist-get call 'index) 0)))
         (list :index index
               :id (che-stream--alist-get call 'id)
               :name (or (and (listp fn)
                              (che-stream--alist-get fn 'name))
                         (che-stream--alist-get call 'name))
               :arguments-delta
               (or (and (listp fn)
                        (che-stream--alist-get fn 'arguments))
                   (che-stream--alist-get call 'arguments)))))
     (cond ((vectorp calls) (append calls nil))
           ((listp calls) calls)
           (t nil)))))

(defun che-model-runtime--stream-error (data)
  "Return a normalized provider error payload from stream DATA."
  (let ((error-data (che-stream--alist-get data 'error))
        (type (che-stream--alist-get data 'type)))
    (when (or error-data (equal type "error"))
      (list :message
            (or (and (listp error-data)
                     (che-stream--alist-get error-data 'message))
                "Provider stream error")
            :type (and (listp error-data)
                       (che-stream--alist-get error-data 'type))
            :code (and (listp error-data)
                       (che-stream--alist-get error-data 'code))))))

(defun che-model-runtime--merge-usage (current update)
  "Merge partial normalized usage UPDATE into CURRENT."
  (let ((merged (copy-tree current)))
    (dolist (key '(:input-tokens :output-tokens :total-tokens
                   :cache-read-tokens :cache-write-tokens :raw))
      (when (plist-member update key)
        (setq merged (plist-put merged key (plist-get update key)))))
    (unless (plist-get merged :total-tokens)
      (when (and (numberp (plist-get merged :input-tokens))
                 (numberp (plist-get merged :output-tokens)))
        (setq merged
              (plist-put merged :total-tokens
                         (+ (plist-get merged :input-tokens)
                            (plist-get merged :output-tokens))))))
    merged))

(cl-defun che-model-runtime--stream-payload
    (provider config json-string emit record-text record-reasoning
              record-provider-parts record-usage record-error
              &optional (decoded nil decoded-p))
  "Normalize one stream payload and report through callbacks.
Transport callers supply DECODED; direct helper callers supply JSON-STRING."
  (condition-case err
      (let* ((data (if decoded-p decoded (che-model-runtime--json json-string)))
             (_ (when (eq data :invalid-json)
                  (error "Malformed stream JSON payload")))
             (provider-parts
              (when-let* ((parser (che-llm--content-parts-parser config)))
                (che-content-provider-parts-normalize
                 (funcall parser data))))
             (reasoning (che-stream--extract-reasoning-data data))
             (text (if provider-parts
                       (che-content-provider-parts-text provider-parts)
                     (che-stream--extract-content-data data provider config)))
             (usage (che-model-event-normalize-usage data))
             (provider-error (che-model-runtime--stream-error data)))
        (when provider-parts
          (funcall record-provider-parts provider-parts))
        (when (and (stringp reasoning) (not (string-empty-p reasoning)))
          (funcall record-reasoning reasoning)
          (funcall emit 'reasoning-delta (list :delta reasoning)))
        (when (and (stringp text) (not (string-empty-p text)))
          (funcall record-text text)
          (funcall emit 'text-delta (list :delta text)))
        (dolist (delta (che-model-runtime--tool-deltas data))
          (funcall emit 'tool-call-delta delta))
        (when usage
          (funcall record-usage usage)
          (funcall emit 'usage usage))
        (when provider-error
          (funcall record-error (plist-get provider-error :message))))
    (error
     (funcall record-error (error-message-string err)))))

(defun che-model-runtime--response-events (result emit)
  "Emit normalized non-streaming delta events for RESULT."
  (when-let* ((reasoning (plist-get result :reasoning)))
    (unless (string-empty-p reasoning)
      (funcall emit 'reasoning-delta (list :delta reasoning))))
  (when-let* ((content (plist-get result :content)))
    (unless (string-empty-p content)
      (funcall emit 'text-delta (list :delta content))))
  (dolist (call (plist-get result :tool-calls))
    (funcall emit 'tool-call-delta
             (list :index nil
                   :id (plist-get call :id)
                   :name (plist-get call :name)
                   :arguments (plist-get call :arguments))))
  (when-let* ((usage (plist-get result :usage)))
    (funcall emit 'usage usage)))

(defun che-model-request-events (provider messages callback &optional options)
  "Request PROVIDER with MESSAGES and send every normalized event to CALLBACK.

OPTIONS selects `:stream', model and provider request controls.  The internal
`:event-observer' receives the same normalized events before CALLBACK and is
removed before capability preparation and provider transport.  Known
incompatible capabilities fail before a network process or buffer is made.
Returns the low-level cancellable request handle, or nil after a preflight
failure."
  (let* ((config (che-llm--ensure-provider provider))
         (event-observer (plist-get options :event-observer))
         (connection-session (plist-get options :connection-session))
         (transport-options
          (che-model-runtime--transport-options options))
         (model (or (plist-get transport-options :model)
                    (plist-get config :model)))
         (request-id (or (plist-get transport-options :request-id)
                         (che-model-runtime--request-id)))
         (sequence 0)
         (finished nil)
         ;; Stream accumulators live here, not in the streaming branch's
         ;; let, so a mid-stream failure can report the partial content it
         ;; managed to receive.
         (text-parts nil)
         (reasoning-parts nil)
         (provider-parts nil)
         (payload-error nil)
         (usage nil)
         (emit
          (lambda (type &optional payload)
            (unless finished
              (che-token-log-event type request-id payload)
              (setq sequence (1+ sequence))
              (che-model-runtime--deliver-event
               event-observer callback
               (che-model-event-make
                type provider model request-id sequence payload)))))
         (finish
          (lambda (type payload)
            (unless finished
              ;; Close first so callback re-entry cannot emit a second
              ;; terminal event for the same request.
              (when (and (eq type 'completed) (plist-get payload :result))
                (let ((result (copy-sequence (plist-get payload :result))))
                  (cl-remf result :raw-request)
                  (cl-remf result :raw-response)
                  (setq payload (plist-put (copy-sequence payload) :result result))))
              (che-token-log-event type request-id payload)
              (setq finished t
                    sequence (1+ sequence))
              (che-model-runtime--deliver-event
               event-observer callback
               (che-model-event-make
                type provider model request-id sequence payload)))))
         (finish-error
          (lambda (message &optional class)
            (funcall
             finish 'error
             (append
              (list :message message)
              (and class (list :class class))
              (and text-parts
                   (list :partial-content
                         (apply #'concat (nreverse text-parts))))
              (and reasoning-parts
                   (list :partial-reasoning
                         (apply #'concat (nreverse reasoning-parts))))))))
         connection
         model-profile
         prepared)
    (condition-case err
        (progn
          (unless (or (null event-observer) (functionp event-observer))
            (error "Model event observer must be a function"))
          (che-model-capabilities-validate-messages provider model messages)
          (setq connection
                (or (plist-get transport-options :connection-profile)
                    (che-connection-profile-resolve
                     provider model transport-options connection-session)))
          (che-connection-profile-assert-resolved
           connection provider (che-llm-provider-protocol provider))
          (cl-remf transport-options :connection-profile-id)
          (setq transport-options
                (plist-put transport-options :timeout
                           (che-llm--request-timeout
                            (list :connection-profile connection)
                            transport-options)))
          (setq prepared
                (che-model-capabilities-prepare-options
                 provider model (plist-put transport-options
                                           :request-id request-id)))
          (setq model-profile
                (che-model-capabilities-effective-facts
                 provider model prepared))
          (setq prepared
                (plist-put prepared :connection-profile
                           (copy-tree connection)))
          (setq prepared
                (plist-put
                 prepared :provider-config
                 (che-connection-profile-apply-provider-config
                  connection config))))
      (error
       (funcall finish-error (error-message-string err))))
    (when prepared
      (funcall emit 'started
               (list :stream (and (plist-get prepared :stream) t)
                     :connection-profile
                     (che-connection-profile-public-facts connection)
                     :model-profile model-profile
                     :capabilities
                     (che-model-capabilities-resolve provider model)))
      (if (plist-get prepared :stream)
          (let (proc)
            (condition-case err
                (progn
                  (setq
                   proc
                   (che-stream-request
                    provider messages #'ignore
                    (plist-put
                     (plist-put (copy-tree prepared) :on-reasoning nil)
                     :on-decoded-payload
                     (lambda (json-string decoded)
                       (che-model-runtime--stream-payload
                        provider (plist-get prepared :provider-config)
                        json-string emit
                        (lambda (text) (push text text-parts))
                        (lambda (reasoning) (push reasoning reasoning-parts))
                        (lambda (parts) (push parts provider-parts))
                        (lambda (update)
                          (setq usage
                                (che-model-runtime--merge-usage usage update)))
                        (lambda (message) (setq payload-error message))
                        decoded)))))
                  (let ((inner (process-sentinel proc)))
                    (set-process-sentinel
                     proc
                     (lambda (process event)
                       (when inner
                         (condition-case nil
                             (funcall inner process event)
                           (error nil)))
                       (unless finished
                         ;; The transport settles its own terminal state on
                         ;; the `che-stream-terminal' property; event
                         ;; strings are transport-specific and read here
                         ;; only as a fallback for a transport that never
                         ;; settled.
                         (let ((terminal
                                (process-get process 'che-stream-terminal)))
                           (cond
                            ((eq (plist-get terminal :status) 'error)
                             (funcall finish-error
                                      (or (plist-get terminal :message)
                                          payload-error)
                                      (plist-get terminal :class)))
                            ((eq (plist-get terminal :status) 'ok)
                             (let ((stream-error
                                    (or payload-error
                                        (process-get
                                         process
                                         'che-stream-http-error))))
                               (if stream-error
                                   (funcall finish-error stream-error)
                                 (let* ((native
                                         (che-stream-native-result process))
                                        (content
                                         (apply #'concat
                                                (nreverse text-parts)))
                                        (reasoning
                                         (apply #'concat
                                                (nreverse reasoning-parts)))
                                        (result
                                         (append
                                          (list :content content
                                                :reasoning reasoning
                                                :provider-parts
                                                (apply #'append
                                                       (nreverse
                                                        provider-parts))
                                                :usage usage)
                                          native)))
                                   (funcall finish 'completed
                                            (list
                                             :finish-reason
                                             (plist-get native :finish-reason)
                                             :usage usage
                                             :result result))))))
                            ((string-match-p
                              "abnormally\\|failed\\|killed\\|deleted\\|connection broken"
                              event)
                             (funcall finish-error
                                      (or payload-error
                                          (string-trim event))))))))))
                  proc)
              (error
               (funcall finish-error (error-message-string err))
               nil)))
        (condition-case err
            (che-llm-request-async
             provider messages
             (lambda (result)
               (unless finished
                 (che-model-runtime--response-events result emit)
                 (funcall finish 'completed
                          (list :finish-reason
                                (plist-get result :finish-reason)
                                :usage (plist-get result :usage)
                                :result result))))
             (lambda (message) (funcall finish-error message))
             prepared)
          (error
           (funcall finish-error (error-message-string err))
           nil))))))

(provide 'che-model-runtime)
;;; che-model-runtime.el ends here
