;;; test-chat-model-runtime.el --- Unified model runtime tests -*- lexical-binding: t -*-

;; Copyright (C) 2026 chat.el contributors

;;; Code:

(require 'ert)
(require 'cl-lib)
(require 'test-helper)
(require 'chat-model-runtime)
(require 'chat-llm-claude)

(defmacro test-chat-model-runtime--isolated (&rest body)
  "Evaluate BODY with private provider and capability state."
  (declare (indent 0))
  `(let ((chat-llm-providers nil)
         (chat-llm-enabled-providers nil)
         (chat-connection-profile-file nil)
         (chat-connection-profile--loaded-p t)
         (chat-connection-profile--profiles nil)
         (chat-connection-profile--application-default nil)
         (chat-connection-profile--provider-bindings nil)
         (chat-model-capabilities--registry nil)
         (chat-model-discovery--cache (make-hash-table :test 'eq))
         (chat-model-discovery--loaded t)
         (chat-model-discovery-cache-file nil))
     ,@body))

(defun test-chat-model-runtime--register (&optional capabilities)
  "Register the fixture provider with CAPABILITIES."
  (let* ((capabilities
          (or capabilities
              '(:stream t :tools t :tool-choice (auto) :reasoning t
                :input-modalities (text)
                :structured-output (json-object))))
         (window (or (plist-get capabilities :context-window) 262144)))
    (unless (plist-member capabilities :context-window)
      (setq capabilities
            (plist-put capabilities :context-window window)))
    (chat-llm-register-provider
     'model-runtime-fixture
     :protocol 'openai
     :base-url "https://model-runtime.example/v1"
     :model "fixture-model"
     :context-window window
     :capabilities capabilities)))

(ert-deftest chat-model-runtime-normalizes-async-result-events ()
  "One async result becomes ordered deltas, usage and one completion."
  (test-chat-model-runtime--isolated
    (test-chat-model-runtime--register)
    (let (events)
      (cl-letf (((symbol-function 'chat-llm-request-async)
                 (lambda (_provider _messages success _error _options)
                   (funcall
                    success
                    '(:content "answer" :reasoning "thought"
                      :tool-calls ((:id "call-1" :name "read"
                                    :arguments ((path . "README"))))
                      :finish-reason "tool_calls"
                      :usage (:input-tokens 3 :output-tokens 4
                              :total-tokens 7)))
                   'fixture-handle)))
        (should
         (eq (chat-model-request-events
              'model-runtime-fixture nil
              (lambda (event) (push event events)))
             'fixture-handle)))
      (setq events (nreverse events))
      (should (equal (mapcar #'chat-model-event-type events)
                     '(started reasoning-delta text-delta tool-call-delta
                       usage completed)))
      (should (equal (mapcar #'chat-model-event-sequence events)
                     '(1 2 3 4 5 6)))
      (should (= (length (delete-dups
                          (mapcar #'chat-model-event-request-id events)))
                 1))
      (should (equal
               (plist-get
                (plist-get (chat-model-event-payload (car (last events)))
                           :result)
                :content)
               "answer")))))

(ert-deftest chat-model-runtime-freezes-connection-facts-and-timeout ()
  "The request boundary freezes one profile and hides selection controls."
  (test-chat-model-runtime--isolated
    (test-chat-model-runtime--register)
    (let (events transport-options)
      (cl-letf (((symbol-function 'chat-llm-request-async)
                 (lambda (_provider _messages success _error options)
                   (setq transport-options options)
                   (funcall success '(:content "answer"))
                   'fixture-handle)))
        (chat-model-request-events
         'model-runtime-fixture nil
         (lambda (event) (push event events))))
      (setq events (nreverse events))
      (let* ((started (car events))
             (facts (plist-get (chat-model-event-payload started)
                               :connection-profile))
             (frozen (plist-get transport-options :connection-profile))
             (provider-config
              (plist-get transport-options :provider-config)))
        (should (equal "provider:model-runtime-fixture"
                       (alist-get 'id facts)))
        (should (equal (alist-get 'digest facts)
                       (plist-get frozen :digest)))
        (should (= 60 (plist-get transport-options :timeout)))
        (should (equal "https://model-runtime.example/v1"
                       (plist-get provider-config :base-url)))
        (should (equal (plist-get frozen :digest)
                       (plist-get
                        (plist-get provider-config :connection-profile)
                        :digest)))
        (should-not (plist-member transport-options :connection-profile-id))
        (should-not (plist-member transport-options :connection-session))))))

(ert-deftest chat-model-runtime-projects-session-identity-into-transport ()
  "An owning session reaches the canonical request layer as identity facts."
  (test-chat-model-runtime--isolated
    (test-chat-model-runtime--register)
    (chat-test-with-temp-dir
     (let ((session (chat-session-create "runtime-session"
                                         'model-runtime-fixture))
           transport-options)
       (chat-session-set-root-directory session temp-dir)
       (cl-letf (((symbol-function 'chat-llm-request-async)
                  (lambda (_provider _messages success _error options)
                    (setq transport-options options)
                    (funcall success '(:content "answer"))
                    'fixture-handle)))
         (chat-model-request-events
          'model-runtime-fixture nil #'ignore
          (list :connection-session session)))
       (should (equal (plist-get transport-options :session-id)
                      (chat-session-id session)))
       (should (equal (plist-get transport-options :project-root)
                      (chat-session-root-directory session)))
       (should-not (plist-member transport-options :connection-session))))))

(ert-deftest chat-model-runtime-business-modules-use-event-boundary ()
  "Application code must not call low-level request APIs directly."
  (let* ((root (file-name-as-directory default-directory))
         (allowed
          (mapcar
           (lambda (path) (file-truename (expand-file-name path root)))
           '("lisp/llm/chat-llm.el"
             "lisp/llm/chat-model-runtime.el"
             "lisp/core/chat-stream.el")))
         (patterns '("(chat-llm-request-async"
                     "(chat-llm-request "
                     "(chat-stream-request")))
    (dolist (file (directory-files-recursively
                   (expand-file-name "lisp" root) "\\.el\\'"))
      (unless (member (file-truename file) allowed)
        (with-temp-buffer
          (insert-file-contents file)
          (dolist (pattern patterns)
            (goto-char (point-min))
            (should-not (search-forward pattern nil t))))))))

(ert-deftest chat-model-runtime-observer-is-request-scoped-and-internal ()
  "A request observer sees normalized events without reaching the provider."
  (test-chat-model-runtime--isolated
    (test-chat-model-runtime--register)
    (let (observed delivered transport-options)
      (cl-letf (((symbol-function 'chat-llm-request-async)
                 (lambda (_provider _messages success _error options)
                   (push options transport-options)
                   (funcall success '(:content "answer"))
                   'fixture-handle)))
        (chat-model-request-events
         'model-runtime-fixture nil
         (lambda (event) (push event delivered))
         (list :event-observer (lambda (event) (push event observed))
               :request-id "observed-request"))
        (chat-model-request-events
         'model-runtime-fixture nil #'ignore
         '(:request-id "unobserved-request")))
      (setq observed (nreverse observed)
            delivered (nreverse delivered))
      (should (equal (mapcar #'chat-model-event-type observed)
                     '(started text-delta completed)))
      (should (equal observed delivered))
      (should (seq-every-p
               (lambda (event)
                 (equal "observed-request"
                        (chat-model-event-request-id event)))
               observed))
      (should (= 2 (length transport-options)))
      (should (seq-every-p
               (lambda (options)
                 (not (plist-member options :event-observer)))
               transport-options)))))

(ert-deftest chat-model-runtime-observer-failure-does-not-break-delivery ()
  "A diagnostic observer cannot interrupt the application event stream."
  (test-chat-model-runtime--isolated
    (test-chat-model-runtime--register)
    (let (delivered)
      (cl-letf (((symbol-function 'chat-llm-request-async)
                 (lambda (_provider _messages success _error _options)
                   (funcall success '(:content "answer"))
                   'fixture-handle))
                ((symbol-function 'chat-log) #'ignore))
        (chat-model-request-events
         'model-runtime-fixture nil
         (lambda (event) (push event delivered))
         (list :event-observer (lambda (_event) (error "observer failed")))))
      (should (equal (mapcar #'chat-model-event-type (nreverse delivered))
                     '(started text-delta completed))))))

(ert-deftest chat-model-runtime-emits-one-terminal-error ()
  "Late duplicate callbacks cannot close one request twice."
  (test-chat-model-runtime--isolated
    (test-chat-model-runtime--register)
    (let (events)
      (cl-letf (((symbol-function 'chat-llm-request-async)
                 (lambda (_provider _messages success error _options)
                   (funcall error "first")
                   (funcall error "second")
                   (funcall success '(:content "late"))
                   'fixture-handle)))
        (chat-model-request-events
         'model-runtime-fixture nil
         (lambda (event) (push event events))))
      (should (equal (mapcar #'chat-model-event-type (nreverse events))
                     '(started error))))))

(ert-deftest chat-model-runtime-stream-timeout-emits-one-terminal-error ()
  "A stream deadline closes the public request with one typed error."
  (test-chat-model-runtime--isolated
    (test-chat-model-runtime--register)
    (let ((stand-in (make-pipe-process
                     :name "chat-model-runtime-stream-timeout" :noquery t))
          events)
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
                     #'ignore))
            (let ((process
                   (chat-model-request-events
                    'model-runtime-fixture nil
                    (lambda (event) (push event events))
                    '(:stream t :timeout 0.01))))
              (while (and (process-live-p process)
                          (< (length events) 2))
                (accept-process-output nil 0.02)))
            (setq events (nreverse events))
            (should (equal (mapcar #'chat-model-event-type events)
                           '(started error)))
            (should (eq 'timeout
                        (plist-get
                         (chat-model-event-payload (car (last events)))
                         :class))))
        (when (process-live-p stand-in)
          (delete-process stand-in))))))

(ert-deftest chat-model-runtime-preflight-stops-incompatible-dispatch ()
  "Capability rejection happens before the low-level transport is called."
  (test-chat-model-runtime--isolated
    (test-chat-model-runtime--register '(:tools nil))
    (let ((dispatched nil)
          events)
      (cl-letf (((symbol-function 'chat-llm-request-async)
                 (lambda (&rest _args) (setq dispatched t))))
        (chat-model-request-events
         'model-runtime-fixture nil
         (lambda (event) (push event events))
         '(:tools [((type . "function"))])))
      (should-not dispatched)
      (should (equal (mapcar #'chat-model-event-type events) '(error))))))

(ert-deftest chat-model-runtime-dispatches-one-effective-exact-profile ()
  "Fixed tuning reaches transport and the started event as one exact profile."
  (test-chat-model-runtime--isolated
    (test-chat-model-runtime--register
     '(:stream t :tools t :reasoning t :input-modalities (text)
       :supported-options (:temperature :max-tokens)
       :fixed-options (:temperature 1)
       :context-window 200 :max-output-tokens 50))
    (let (events transport-options)
      (cl-letf (((symbol-function 'chat-llm-request-async)
                 (lambda (_provider _messages success _error options)
                   (setq transport-options options)
                   (funcall success '(:content "answer"))
                   'fixture-handle)))
        (chat-model-request-events
         'model-runtime-fixture nil
         (lambda (event) (push event events))
         '(:max-tokens 20)))
      (setq events (nreverse events))
      (let* ((profile
              (plist-get (chat-model-event-payload (car events))
                         :model-profile))
             (effective (alist-get 'effectiveOptions profile)))
        (should (= 1 (plist-get transport-options :temperature)))
        (should (= 20 (plist-get transport-options :max-tokens)))
        (should (= 200 (alist-get 'contextWindow profile)))
        (should (= 1 (alist-get 'temperature effective)))
        (should (= 20 (alist-get 'max-tokens effective)))))))

(ert-deftest chat-model-runtime-rejects-fixed-option-conflict-before-transport ()
  "A caller cannot bypass an exact fixed value through request options."
  (test-chat-model-runtime--isolated
    (test-chat-model-runtime--register
     '(:input-modalities (text) :supported-options (:temperature)
       :fixed-options (:temperature 1)))
    (let (events dispatched)
      (cl-letf (((symbol-function 'chat-llm-request-async)
                 (lambda (&rest _args) (setq dispatched t))))
        (chat-model-request-events
         'model-runtime-fixture nil
         (lambda (event) (push event events))
         '(:temperature 0.7)))
      (should-not dispatched)
      (should (equal '(error)
                     (mapcar #'chat-model-event-type events))))))

(ert-deftest chat-model-runtime-normalizes-openai-stream-fixture ()
  "OpenAI-shaped SSE preserves reasoning, text, tools and usage."
  (test-chat-model-runtime--isolated
    (test-chat-model-runtime--register)
    (let (types text reasoning usage error)
      (chat-model-runtime--stream-payload
       'model-runtime-fixture
       (chat-llm--ensure-provider 'model-runtime-fixture)
       "{\"choices\":[{\"delta\":{\"reasoning_content\":\"why\",\"content\":\"yes\",\"tool_calls\":[{\"index\":0,\"id\":\"c1\",\"function\":{\"name\":\"read\",\"arguments\":\"{\\\"path\\\":\"}}]}}],\"usage\":{\"prompt_tokens\":0,\"completion_tokens\":2,\"total_tokens\":2}}"
       (lambda (type _payload) (push type types))
       (lambda (piece) (setq text piece))
       (lambda (piece) (setq reasoning piece))
       #'ignore
       (lambda (value) (setq usage value))
       (lambda (message) (setq error message)))
      (should (equal (nreverse types)
                     '(reasoning-delta text-delta tool-call-delta usage)))
      (should (equal text "yes"))
      (should (equal reasoning "why"))
      (should (= (plist-get usage :input-tokens) 0))
      (should-not error))))

(ert-deftest chat-model-runtime-normalizes-anthropic-stream-fixtures ()
  "Anthropic-shaped SSE maps onto the same event vocabulary."
  (test-chat-model-runtime--isolated
    (chat-llm-register-provider
     'anthropic-fixture :model "fixture-model"
     :stream-fn
     (lambda (data)
       (let ((delta (alist-get 'delta data)))
         (when (equal (alist-get 'type delta) "text_delta")
           (alist-get 'text delta)))))
    (let (types text reasoning usage error)
      (dolist
          (payload
           '("{\"type\":\"content_block_delta\",\"index\":0,\"delta\":{\"type\":\"thinking_delta\",\"thinking\":\"why\"}}"
             "{\"type\":\"content_block_delta\",\"index\":1,\"delta\":{\"type\":\"text_delta\",\"text\":\"yes\"}}"
             "{\"type\":\"content_block_start\",\"index\":2,\"content_block\":{\"type\":\"tool_use\",\"id\":\"c1\",\"name\":\"read\",\"input\":{}}}"
             "{\"type\":\"message_delta\",\"usage\":{\"input_tokens\":3,\"output_tokens\":4}}"))
        (chat-model-runtime--stream-payload
         'anthropic-fixture
         (chat-llm--ensure-provider 'anthropic-fixture) payload
         (lambda (type _value) (push type types))
         (lambda (piece) (setq text piece))
         (lambda (piece) (setq reasoning piece))
         #'ignore
         (lambda (value) (setq usage value))
         (lambda (message) (setq error message))))
      (should (equal (nreverse types)
                     '(reasoning-delta text-delta tool-call-delta usage)))
      (should (equal text "yes"))
      (should (equal reasoning "why"))
      (should (= (plist-get usage :total-tokens) 7))
      (should-not error))))

(ert-deftest chat-model-runtime-normalizes-multipart-stream-parts-in-order ()
  "A multipart stream event drives both text and transient artifact output."
  (test-chat-model-runtime--isolated
    (chat-llm-register-provider
     'multipart-fixture :model "fixture-model"
     :stream-fn #'chat-llm-parse-openai-compatible-stream
     :content-parts-fn #'chat-llm-parse-openai-compatible-content-parts)
    (let (text parts error)
      (chat-model-runtime--stream-payload
       'multipart-fixture
       (chat-llm--ensure-provider 'multipart-fixture)
       (format
        "{\"choices\":[{\"delta\":{\"content\":[{\"type\":\"text\",\"text\":\"before\"},{\"type\":\"image_url\",\"name\":\"chart.png\",\"image_url\":{\"url\":\"data:image/png;base64,%s\"}},{\"type\":\"text\",\"text\":\"after\"}]}}]}"
        (base64-encode-string "png" t))
       #'ignore
       (lambda (piece) (setq text piece))
       #'ignore
       (lambda (value) (setq parts value))
       #'ignore
       (lambda (message) (setq error message)))
      (should (equal "beforeafter" text))
      (should (equal '(text image text)
                     (mapcar #'chat-content-provider-part-type parts)))
      (should-not error))))

(ert-deftest chat-model-runtime-reports-multipart-stream-normalization-errors ()
  "Malformed provider artifacts terminate through the payload error channel."
  (test-chat-model-runtime--isolated
    (chat-llm-register-provider
     'multipart-error-fixture :model "fixture-model"
     :content-parts-fn #'chat-llm-parse-openai-compatible-content-parts)
    (let (error)
      (chat-model-runtime--stream-payload
       'multipart-error-fixture
       (chat-llm--ensure-provider 'multipart-error-fixture)
       "{\"choices\":[{\"delta\":{\"content\":[{\"type\":\"image_url\",\"image_url\":{\"url\":\"https://example.invalid/a.png\"}}]}}]}"
       #'ignore #'ignore #'ignore #'ignore #'ignore
       (lambda (message) (setq error message)))
      (should (string-match-p "unsupported remote" error)))))

(ert-deftest chat-model-runtime-decode-preserves-reasoning-and-usage ()
  "Non-streaming decoding keeps model reasoning and token counters."
  (let* ((config '(:response-parser chat-llm-parse-openai-compatible-response))
         (result
          (chat-llm--decode-response
           config "{}"
           "{\"choices\":[{\"message\":{\"content\":\"yes\",\"reasoning_content\":\"why\"},\"finish_reason\":\"stop\"}],\"usage\":{\"prompt_tokens\":2,\"completion_tokens\":3}}"
           200)))
    (should (equal (plist-get result :reasoning) "why"))
    (should (= (plist-get (plist-get result :usage) :total-tokens) 5))))

(ert-deftest chat-model-runtime-exposes-only-the-event-request-boundary ()
  "Removed result and chunk request APIs never return as compatibility paths."
  (should (fboundp 'chat-model-request-events))
  (should-not (fboundp 'chat-model-request-result))
  (should-not (fboundp 'chat-model-stream)))

(provide 'test-chat-model-runtime)
;;; test-chat-model-runtime.el ends here
