;;; chat-model-runtime.el --- Unified model capability and transport runtime -*- lexical-binding: t -*-

;; Copyright (C) 2026 chat.el contributors
;; Author: chat.el contributors
;; Keywords: llm, runtime, streaming

;;; Commentary:

;; This is the one high-level request boundary.  SSE, asynchronous HTTP and
;; the compatibility streaming API all project into `chat-model-event'.
;; Low-level transports remain available to adapters, not application code.

;;; Code:

(require 'cl-lib)
(require 'json)
(require 'seq)
(require 'subr-x)
(require 'chat-log)
(require 'chat-llm)
(require 'chat-stream)
(require 'chat-model-capabilities)
(require 'chat-connection-profile)
(require 'chat-model-event)

(defconst chat-model-event-observer-protocol-version 1
  "Version of the request-scoped normalized event observer contract.")

(defun chat-model-runtime--deliver-event (observer callback event)
  "Deliver EVENT to request OBSERVER and then application CALLBACK.

An observer is diagnostic and cannot alter request delivery.  Its failures are
logged and the application callback still receives the original event."
  (when (functionp observer)
    (condition-case err
        (funcall observer event)
      (error
       (chat-log "[MODEL] Request event observer failed: %s"
                 (error-message-string err)))))
  (funcall callback event))

(defun chat-model-runtime--transport-options (options)
  "Return a copy of OPTIONS without runtime-internal controls."
  (let ((transport-options (copy-tree options)))
    (cl-remf transport-options :event-observer)
    (cl-remf transport-options :connection-session)
    transport-options))

(defun chat-model-runtime--request-id ()
  "Return a process-local model request id."
  (format "request-%x-%x" (truncate (* 1000 (float-time)))
          (random most-positive-fixnum)))

(defun chat-model-runtime--json (json-string)
  "Decode JSON-STRING into symbol-keyed alists and lists."
  (let ((json-object-type 'alist)
        (json-array-type 'list)
        (json-key-type 'symbol))
    (json-read-from-string json-string)))

(defun chat-model-runtime--tool-deltas (data)
  "Return normalized raw tool deltas from stream DATA."
  (let* ((choices (chat-stream--alist-get data 'choices))
         (first (car-safe choices))
         (delta (and (listp first) (chat-stream--alist-get first 'delta)))
         (calls
          (or (and (listp delta)
                   (chat-stream--alist-get delta 'tool_calls))
              (when-let* ((start (chat-stream--anthropic-tool-start data)))
                (list start))
              (when-let* ((part (chat-stream--anthropic-tool-delta data)))
                (list part)))))
    (mapcar
     (lambda (call)
       (let* ((fn (chat-stream--alist-get call 'function))
              (index (or (chat-stream--alist-get call 'index) 0)))
         (list :index index
               :id (chat-stream--alist-get call 'id)
               :name (or (and (listp fn)
                              (chat-stream--alist-get fn 'name))
                         (chat-stream--alist-get call 'name))
               :arguments-delta
               (or (and (listp fn)
                        (chat-stream--alist-get fn 'arguments))
                   (chat-stream--alist-get call 'arguments)))))
     (cond ((vectorp calls) (append calls nil))
           ((listp calls) calls)
           (t nil)))))

(defun chat-model-runtime--stream-error (data)
  "Return a normalized provider error payload from stream DATA."
  (let ((error-data (chat-stream--alist-get data 'error))
        (type (chat-stream--alist-get data 'type)))
    (when (or error-data (equal type "error"))
      (list :message
            (or (and (listp error-data)
                     (chat-stream--alist-get error-data 'message))
                "Provider stream error")
            :type (and (listp error-data)
                       (chat-stream--alist-get error-data 'type))
            :code (and (listp error-data)
                       (chat-stream--alist-get error-data 'code))))))

(defun chat-model-runtime--merge-usage (current update)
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

(defun chat-model-runtime--stream-payload
    (provider config json-string emit record-text record-reasoning
              record-provider-parts record-usage record-error)
  "Normalize one stream JSON-STRING and report through callbacks."
  (condition-case err
      (let* ((data (chat-model-runtime--json json-string))
             (provider-parts
              (when-let* ((parser (chat-llm--content-parts-parser config)))
                (chat-content-provider-parts-normalize
                 (funcall parser data))))
             (reasoning (chat-stream--extract-reasoning-data data))
             (text (if provider-parts
                       (chat-content-provider-parts-text provider-parts)
                     (chat-stream--extract-content json-string provider)))
             (usage (chat-model-event-normalize-usage data))
             (provider-error (chat-model-runtime--stream-error data)))
        (when provider-parts
          (funcall record-provider-parts provider-parts))
        (when (and (stringp reasoning) (not (string-empty-p reasoning)))
          (funcall record-reasoning reasoning)
          (funcall emit 'reasoning-delta (list :delta reasoning)))
        (when (and (stringp text) (not (string-empty-p text)))
          (funcall record-text text)
          (funcall emit 'text-delta (list :delta text)))
        (dolist (delta (chat-model-runtime--tool-deltas data))
          (funcall emit 'tool-call-delta delta))
        (when usage
          (funcall record-usage usage)
          (funcall emit 'usage usage))
        (when provider-error
          (funcall record-error (plist-get provider-error :message))))
    (error
     (funcall record-error (error-message-string err)))))

(defun chat-model-runtime--response-events (result emit)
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

(defun chat-model-request-events (provider messages callback &optional options)
  "Request PROVIDER with MESSAGES and send every normalized event to CALLBACK.

OPTIONS selects `:stream', model and provider request controls.  The internal
`:event-observer' receives the same normalized events before CALLBACK and is
removed before capability preparation and provider transport.  Known
incompatible capabilities fail before a network process or buffer is made.
Returns the low-level cancellable request handle, or nil after a preflight
failure."
  (let* ((config (chat-llm--ensure-provider provider))
         (event-observer (plist-get options :event-observer))
         (connection-session (plist-get options :connection-session))
         (transport-options
          (chat-model-runtime--transport-options options))
         (model (or (plist-get transport-options :model)
                    (plist-get config :model)))
         (request-id (or (plist-get transport-options :request-id)
                         (chat-model-runtime--request-id)))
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
              (setq sequence (1+ sequence))
              (chat-model-runtime--deliver-event
               event-observer callback
               (chat-model-event-make
                type provider model request-id sequence payload)))))
         (finish
          (lambda (type payload)
            (unless finished
              ;; Close first so callback re-entry cannot emit a second
              ;; terminal event for the same request.
              (setq finished t
                    sequence (1+ sequence))
              (chat-model-runtime--deliver-event
               event-observer callback
               (chat-model-event-make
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
          (chat-model-capabilities-validate-messages provider model messages)
          (setq connection
                (or (plist-get transport-options :connection-profile)
                    (chat-connection-profile-resolve
                     provider model transport-options connection-session)))
          (chat-connection-profile-assert-resolved
           connection provider (chat-llm-provider-protocol provider))
          (cl-remf transport-options :connection-profile-id)
          (unless (plist-member transport-options :timeout)
            (setq transport-options
                  (plist-put transport-options :timeout
                             (plist-get connection :request-timeout))))
          (setq prepared
                (chat-model-capabilities-prepare-options
                 provider model (plist-put transport-options
                                           :request-id request-id)))
          (setq model-profile
                (chat-model-capabilities-effective-facts
                 provider model prepared))
          (setq prepared
                (plist-put prepared :connection-profile
                           (copy-tree connection)))
          (setq prepared
                (plist-put
                 prepared :provider-config
                 (chat-connection-profile-apply-provider-config
                  connection config))))
      (error
       (funcall finish-error (error-message-string err))))
    (when prepared
      (funcall emit 'started
               (list :stream (and (plist-get prepared :stream) t)
                     :connection-profile
                     (chat-connection-profile-public-facts connection)
                     :model-profile model-profile
                     :capabilities
                     (chat-model-capabilities-resolve provider model)))
      (if (plist-get prepared :stream)
          (let (proc)
            (condition-case err
                (progn
                  (setq
                   proc
                   (chat-stream-request
                    provider messages #'ignore
                    (plist-put
                     (plist-put (copy-tree prepared) :on-reasoning nil)
                     :on-payload
                     (lambda (json-string)
                       (chat-model-runtime--stream-payload
                        provider (plist-get prepared :provider-config)
                        json-string emit
                        (lambda (text) (push text text-parts))
                        (lambda (reasoning) (push reasoning reasoning-parts))
                        (lambda (parts) (push parts provider-parts))
                        (lambda (update)
                          (setq usage
                                (chat-model-runtime--merge-usage usage update)))
                        (lambda (message) (setq payload-error message)))))))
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
                         ;; the `chat-stream-terminal' property; event
                         ;; strings are transport-specific and read here
                         ;; only as a fallback for a transport that never
                         ;; settled.
                         (let ((terminal
                                (process-get process 'chat-stream-terminal)))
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
                                         'chat-stream-http-error))))
                               (if stream-error
                                   (funcall finish-error stream-error)
                                 (let* ((native
                                         (chat-stream-native-result process))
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
                                                :usage usage
                                                :raw-request nil
                                                :raw-response nil)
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
            (chat-llm-request-async
             provider messages
             (lambda (result)
               (unless finished
                 (chat-model-runtime--response-events result emit)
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

(defun chat-model-request-result
    (provider messages success-callback error-callback &optional options)
  "Compatibility result API implemented over normalized model events."
  (chat-model-request-events
   provider messages
   (lambda (event)
     (pcase (chat-model-event-type event)
       ('completed
        (funcall success-callback
                 (plist-get (chat-model-event-payload event) :result)))
       ('error
        (funcall error-callback
                 (plist-get (chat-model-event-payload event) :message)))))
   (plist-put (copy-tree options) :stream nil)))

(defun chat-model-stream
    (provider messages callback &optional options)
  "Compatibility chunk API implemented over normalized model events."
  (chat-model-request-events
   provider messages
   (lambda (event)
     (pcase (chat-model-event-type event)
       ('text-delta
        (funcall callback
                 (plist-get (chat-model-event-payload event) :delta)))
       ('completed (funcall callback nil))
       ('error
        (funcall callback nil)
        (error "%s" (plist-get (chat-model-event-payload event) :message)))))
   (plist-put (copy-tree options) :stream t)))

(provide 'chat-model-runtime)
;;; chat-model-runtime.el ends here
