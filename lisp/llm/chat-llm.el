;;; chat-llm.el --- LLM API abstraction layer -*- lexical-binding: t -*-

;; Copyright (C) 2026 chat.el contributors
;; License: 1PL (One Public License) - https://license.pub/1pl/

;; Author: chat.el contributors
;; Keywords: llm, api, ai

;; This file is not part of GNU Emacs.

;;; Commentary:

;; This module provides an abstraction layer for LLM API providers.
;; It supports multiple providers with a unified interface.

;;; Code:

(require 'cl-lib)
(require 'json)
(require 'seq)
(require 'url)
(require 'subr-x)
(require 'chat-content)
(require 'chat-log)
(require 'chat-request-diagnostics)
(require 'chat-model-capabilities)
(require 'chat-model-event)
(require 'chat-llm-request)
(require 'chat-llm-provider-router)

;; Declared rather than required: `chat-session' defines the message
;; struct and sits above this layer, so requiring it here would close a
;; loop.
(declare-function chat-message-id "chat-session" (message))
(declare-function chat-message-role "chat-session" (message))
(declare-function chat-message-content "chat-session" (message))
(declare-function chat-message-parts "chat-session" (message))
(declare-function chat-message-text "chat-session" (message))
(declare-function chat-message-metadata "chat-session" (message))
(declare-function chat-message-tool-calls "chat-session" (message))
(declare-function chat-connection-profile-proxy-authorization
                  "chat-connection-profile" (resolved))
(declare-function chat-connection-profile-proxy-url
                  "chat-connection-profile" (resolved))
(declare-function chat-stream-net-choose-base-url
                  "chat-stream-net" (base-urls))

(defgroup chat-llm nil
  "LLM provider abstraction for chat.el."
  :group 'chat)

(defcustom chat-llm-enabled-providers nil
  "Enabled LLM providers.
When nil, all registered providers are enabled.
When non-nil, only the listed provider symbols are available."
  :type '(choice (const :tag "Enable all registered providers" nil)
                 (repeat :tag "Enabled providers" symbol))
  :group 'chat-llm)

(defvar-local chat-llm--timeout-timer nil
  "Timeout timer for the current async request buffer.")

(defvar-local chat-llm--callback-finished nil
  "Whether the async request buffer has already completed.")

(defvar-local chat-llm--request-id nil
  "Diagnostics request id for the current async request buffer.")

;; ------------------------------------------------------------------
;; Provider Registry
;; ------------------------------------------------------------------

(defvar chat-llm-providers nil
  "Alist of registered LLM providers.
Each entry is a pair of (SYMBOL . CONFIG-PLIST).")

(defun chat-llm-get-provider-config (symbol)
  "Return raw configuration for provider SYMBOL."
  (cdr (assoc symbol chat-llm-providers)))

(defun chat-llm-provider-enabled-p (symbol)
  "Return non-nil when provider SYMBOL is enabled."
  (and (chat-llm-get-provider-config symbol)
       (or (null chat-llm-enabled-providers)
           (memq symbol chat-llm-enabled-providers))))

(defun chat-llm-enabled-providers ()
  "Return the list of enabled provider symbols.

Enabled is not the same as usable.  chat.el registers every provider it
knows how to speak to at load time, so by default this is all of them --
sixteen vendors nobody has an account with.  Use
`chat-llm-configured-providers' to offer someone a choice."
  (nreverse
   (mapcar #'car
           (seq-filter
            (lambda (entry)
              (chat-llm-provider-enabled-p (car entry)))
            chat-llm-providers))))

(defun chat-llm-provider-configured-p (symbol)
  "Return non-nil when provider SYMBOL is enabled and can authenticate.

Most providers require a key.  A provider may explicitly declare
`:auth-required' nil when its protocol endpoint is intentionally unauthenticated,
as with a local Ollama runtime.  Such a provider must also declare at least one
concrete model before it is offered as configured.

Answered afresh each time rather than remembered, so a key set halfway
through a session counts from the next look.  That costs a call to the
provider's key function, which is why one should be cheap or cache its
own answer -- the request path already calls it per request.

A key function that fails answers no.  This runs while drawing, and a
provider whose key cannot be fetched is unusable either way, so the
error belongs to the request that tries it rather than to the prompt."
  (let ((config (chat-llm-get-provider-config symbol)))
    (and (chat-llm-provider-enabled-p symbol)
         (if (chat-llm--authentication-required-p config)
             (not (null (condition-case nil
                            (chat-llm--get-api-key symbol config)
                          (error nil))))
           (or (and (stringp (plist-get config :model))
                    (not (string-empty-p (plist-get config :model))))
               (seq-some (lambda (model)
                           (and (stringp model) (not (string-empty-p model))))
                         (plist-get config :models)))))))

(defun chat-llm-provider-selection-owner (provider)
  "Return PROVIDER's public selection owner."
  (or (plist-get (chat-llm-get-provider-config provider) :selection-owner)
      provider))

(defun chat-llm-provider-hidden-p (provider)
  "Return non-nil when PROVIDER is not a direct UI selection target."
  (let ((owner (chat-llm-provider-selection-owner provider)))
    (and owner (not (eq owner provider)))))

(defun chat-llm-configured-providers ()
  "Return the enabled provider symbols that can authenticate.

What to offer someone choosing a provider.  A list of every vendor chat.el
was built to speak to is not a choice; it is a catalogue."
  (seq-filter (lambda (provider)
                (and (chat-llm-provider-configured-p provider)
                     (not (chat-llm-provider-hidden-p provider))))
              (chat-llm-enabled-providers)))

;; ------------------------------------------------------------------
;; Vendor, protocol, models
;; ------------------------------------------------------------------
;;
;; A provider symbol answers three questions at once: which vendor, over
;; which protocol, running which model.  That is why one vendor speaking
;; two protocols reads as two vendors, and why the several models a vendor
;; offers are nowhere to be seen.  These three read the questions apart
;; again, each with a default that leaves an existing registration alone.

(defun chat-llm-provider-vendor (provider)
  "Return the vendor symbol PROVIDER belongs to.

Itself, unless the registration says otherwise.  A vendor reachable over
two protocols registers twice and names the same vendor in both, which is
what stops it from looking like two companies."
  (or (plist-get (chat-llm-get-provider-config provider) :vendor)
      provider))

(defun chat-llm-provider-protocol (provider)
  "Return the explicitly declared wire protocol spoken by PROVIDER."
  (or (plist-get (chat-llm-get-provider-config provider) :protocol)
      (error "Provider %s does not declare a wire protocol" provider)))

(defun chat-llm-provider-models (provider)
  "Return the model ids PROVIDER offers, its default first if listed alone.

The one place to ask, so that discovering this from the vendor rather than
reading it from the registration is a change in one function instead of
everywhere a menu is built.

A registration that lists nothing offers exactly its default model.  That
is not a claim about the vendor -- most of them serve many more -- it is
the honest extent of what was written down."
  (chat-model-discovery-models provider))

(defun chat-llm-resolve-selection-target (provider &optional model)
  "Resolve public PROVIDER and MODEL to concrete provider/model facts."
  (let* ((config (chat-llm-get-provider-config provider))
         (model (or model (plist-get config :model)))
         (routes (plist-get config :model-routes))
         (concrete-provider (or (cdr (assoc model routes)) provider)))
    (list :provider concrete-provider :model model)))

(defun chat-llm-vendor-providers (vendor)
  "Return the providers belonging to VENDOR.

Which vendor a provider belongs to is a fact about the registration;
whether it has a key is a separate question, asked by
`chat-llm-configured-vendors'.  Keeping them apart is what lets a session
sitting on a keyless provider still see which models that vendor serves,
which is exactly when it needs to."
  (seq-filter (lambda (provider)
                (eq (chat-llm-provider-vendor provider) vendor))
              (chat-llm-enabled-providers)))

(defun chat-llm-vendor-primary-provider (vendor)
  "Return the provider to reach VENDOR through by default.

The OpenAI-shaped one where there is a choice, because that is the path
everything else in chat.el is exercised against; the only one otherwise.

A vendor's other protocol is still reachable by name through
`chat-set-model'.  It is kept out of menus because the protocol is not
what someone choosing a model is choosing -- \"I want k3\" is the
request, and which wire format carries it is not."
  (let ((providers (chat-llm-vendor-providers vendor)))
    (or (seq-find (lambda (provider)
                    (eq (chat-llm-provider-protocol provider) 'openai))
                  providers)
        (car providers))))

(defun chat-llm-configured-vendors ()
  "Return the vendors with a configured provider, in registration order."
  (delete-dups (mapcar #'chat-llm-provider-vendor
                       (chat-llm-configured-providers))))

(defun chat-llm-register-provider (symbol &rest config)
  "Register a new LLM provider with SYMBOL and CONFIG.

CONFIG is a plist with keys:
  :name - Display name
  :protocol - Required wire protocol identity at request boundaries
  :base-url - API base URL
  :request-path - API path appended to base URL
  :request-url-fn - Function computing full request URL
  :api-key - API key string
  :api-key-fn - Function to retrieve API key
  :auth-required - Explicit nil only for intentionally unauthenticated endpoints
  :auth-source-host - Host name for auth-source lookup
  :auth-headers-fn - Function building authentication headers
  :model - Default model name
  :headers - Additional HTTP headers
  :request-fn - Function to build request payload
  :response-fn - Function to parse response text
  :content-parts-fn - Function to parse ordered provider output parts"
  (setq chat-llm-providers
        (cons (cons symbol config)
              (assq-delete-all symbol chat-llm-providers)))
  (chat-model-capabilities-register-provider symbol config))

(defun chat-llm-get-provider (symbol)
  "Get configuration for provider SYMBOL."
  (when (chat-llm-provider-enabled-p symbol)
    (chat-llm-get-provider-config symbol)))

(defun chat-llm--ensure-provider (symbol)
  "Return enabled provider config for SYMBOL or signal an error."
  (or (chat-llm-get-provider symbol)
      (if (chat-llm-get-provider-config symbol)
          (error "Provider is disabled: %s" symbol)
        (error "Unknown provider: %s" symbol))))

(defun chat-llm--request-config (provider options)
  "Return a private provider CONFIG for PROVIDER and request OPTIONS."
  (let ((config (or (plist-get options :provider-config)
                    (chat-llm--ensure-provider provider))))
    (unless (and (listp config)
                 (or (null (plist-get config :provider))
                     (eq provider (plist-get config :provider))))
      (error "Invalid request-local provider configuration for %s" provider))
    (copy-tree config)))

(defun chat-llm-provider-option (symbol key)
  "Get provider config KEY for SYMBOL."
  (plist-get (chat-llm--ensure-provider symbol) key))

;; ------------------------------------------------------------------
;; API Key Management
;; ------------------------------------------------------------------

(defun chat-llm--authentication-required-p (config)
  "Return non-nil unless CONFIG explicitly disables authentication."
  (not (and (plist-member config :auth-required)
            (null (plist-get config :auth-required)))))

(defun chat-llm--get-api-key (provider &optional config)
  "Get API key for PROVIDER.

Checks in order:
1. api-key-fn from config
2. api-key from config
3. auth-source lookup"
  (let ((config (or config (chat-llm--ensure-provider provider))))
    (or (when-let ((fn (plist-get config :api-key-fn)))
          (funcall fn))
        (plist-get config :api-key)
        (chat-llm--auth-source-lookup provider config))))

(defun chat-llm--auth-source-lookup (provider &optional config)
  "Look up API key for PROVIDER in auth-source using CONFIG."
  (when (require 'auth-source nil t)
    (let ((result (auth-source-search
                   :host (or (plist-get config :auth-source-host)
                             (format "%s-api" provider))
                   :user "api-key"
                   :require '(:secret)
                   :max 1)))
      (when result
        (let ((secret (plist-get (car result) :secret)))
          (if (functionp secret)
              (funcall secret)
            secret))))))

(defun chat-llm--require-api-key (provider &optional config)
  "Return API key for PROVIDER or signal a helpful error."
  (let ((config (or config (chat-llm--ensure-provider provider))))
    (when (chat-llm--authentication-required-p config)
      (or (chat-llm--get-api-key provider config)
          (error "No API key configured for provider: %s" provider)))))

;; ------------------------------------------------------------------
;; Request Building
;; ------------------------------------------------------------------

(defun chat-llm--field (obj key)
  "Return KEY from alist or plist OBJ."
  (cond
   ((null obj) nil)
   ((consp (car-safe obj))
    (or (cdr (assq key obj))
        (cdr (assoc key obj))
        (cdr (assoc (symbol-name key) obj))))
   (t
    (plist-get obj (intern (concat ":" (symbol-name key)))))))

(defun chat-llm--tool-call-id (call)
  "Return CALL's required non-empty id."
  (let ((id (plist-get call :id)))
    (unless (and (stringp id) (not (string-empty-p id)))
      (error "Tool call has no valid id: %S" call))
    id))

(defun chat-llm--tool-call-payload (call)
  "Encode CALL as an OpenAI tool_calls item."
  (let* ((name (or (plist-get call :name) ""))
         (id (chat-llm--tool-call-id call))
         (arguments (plist-get call :arguments))
         (encoded (cond
                   ((stringp arguments) arguments)
                   (arguments (json-encode arguments))
                   (t "{}"))))
    `((id . ,id)
      (type . "function")
      (function . ((name . ,name)
                   (arguments . ,encoded))))))

(defun chat-llm--openai-content-part (part)
  "Encode typed PART for an OpenAI-compatible user message."
  (pcase (chat-content-part-type part)
    ('text
     `((type . "text") (text . ,(chat-content-part-text part))))
    ('image
     `((type . "image_url")
       (image_url
        . ((url . ,(format "data:%s;base64,%s"
                           (chat-content-part-mime-type part)
                           (chat-content-part-base64 part)))))))
    ('file
     (if (chat-content-part-text-file-p part)
         `((type . "text")
           (text . ,(chat-content-part-file-prompt part)))
       (error "OpenAI-compatible chat cannot inline file attachment: %s"
              (chat-content-part-name part))))
    (_
     (error "Content part %s is not valid user input"
            (chat-content-part-type part)))))

(defun chat-llm--openai-content (msg)
  "Return MSG content in OpenAI-compatible wire form."
  (let* ((parts (chat-message-parts msg))
         (non-text (seq-some
                    (lambda (part)
                      (not (eq (chat-content-part-type part) 'text)))
                    parts)))
    (if (not non-text)
        (chat-message-text msg)
      (unless (eq (chat-message-role msg) :user)
        (error "Only user messages may contain input attachments"))
      (vconcat (mapcar #'chat-llm--openai-content-part parts)))))

(defun chat-llm--format-one-message (msg &optional reasoning-replay)
  "Convert one chat-message MSG to a provider payload alist.

REASONING-REPLAY is `tool-calls', `all-assistant' or `unknown'.  The
first mode includes recorded reasoning only on assistant tool-call
messages.  The second includes it on every assistant message that has
recorded reasoning.  Unknown transports receive no continuation field."
  (let* ((role (chat-message-role msg))
         (content (or (chat-message-text msg) ""))
         (calls (chat-message-tool-calls msg))
         (metadata (chat-message-metadata msg))
         (replay-reasoning
          (and (eq role :assistant)
               (or (eq reasoning-replay 'all-assistant)
                   (and (eq reasoning-replay 'tool-calls) calls))))
         (reasoning
          (when replay-reasoning
            (let ((recorded (plist-get metadata :reasoning)))
              (if (stringp recorded) recorded "")))))
    (cond
     ((eq role :tool)
      (let ((id (plist-get metadata :tool-call-id)))
        (unless (and (stringp id) (not (string-empty-p id)))
          (error "Tool message has no valid tool-call-id: %S"
                 (chat-message-id msg)))
        `((role . "tool")
          (tool_call_id . ,id)
          (content . ,content))))
     ((and (eq role :assistant) (string-blank-p content)
           (null calls) (null reasoning))
      nil)
     ((eq role :assistant)
      `((role . "assistant")
        (content . ,(if (and calls (string-blank-p content))
                        json-null
                      (chat-llm--openai-content msg)))
        ,@(when replay-reasoning
            `((reasoning_content . ,reasoning)))
        ,@(when calls
            `((tool_calls .
                          ,(vconcat
                            (mapcar #'chat-llm--tool-call-payload calls)))))))
     (t
      `((role . ,(if (keywordp role)
                     (substring (symbol-name role) 1)
                   (symbol-name role)))
        (content . ,(chat-llm--openai-content msg)))))))

(defun chat-llm--format-messages (messages &optional reasoning-replay)
  "Convert chat MESSAGE structs to API format.
This is the convertToLlm boundary: empty assistant messages are
dropped, :tool messages keep tool_call_id, and assistant tool
calls become provider tool_calls.  REASONING-REPLAY is forwarded to
`chat-llm--format-one-message'."
  (let (out)
    (dolist (msg messages)
      (let ((formatted (chat-llm--format-one-message
                        msg reasoning-replay)))
        (when formatted
          (push formatted out))))
    (vconcat (nreverse out))))

(defun chat-llm--reasoning-replay-mode (provider model)
  "Return the explicit reasoning continuation mode for PROVIDER MODEL.

An unknown capability does not authorize adding a provider-specific
request field."
  (let ((mode (chat-model-capabilities-reasoning-replay
               (chat-model-capabilities-resolve provider model))))
    (if (memq mode '(tool-calls all-assistant)) mode 'unknown)))

(defun chat-llm--request-builder (config)
  "Return the request builder function from CONFIG."
  (or (plist-get config :build-request-fn)
      (plist-get config :request-fn)))

(defun chat-llm--response-parser (config)
  "Return the response parser function from CONFIG."
  (or (plist-get config :response-fn)
      #'chat-llm--default-parse-response))

(defun chat-llm--content-parts-parser (config)
  "Return the optional provider content-parts parser from CONFIG."
  (plist-get config :content-parts-fn))

(defun chat-llm--message-shape (messages)
  "Describe MESSAGES by count, size and roles, for a log line."
  (let ((chars 0)
        (roles nil))
    (dolist (msg messages)
      (cl-incf chars (length (or (chat-message-content msg) "")))
      (let* ((role (chat-message-role msg))
             (cell (assq role roles)))
        (if cell
            (cl-incf (cdr cell))
          (push (cons role 1) roles))))
    (format "%d messages, %dk chars, %s"
            (length messages)
            (/ chars 1024)
            (mapconcat (lambda (cell)
                         (format "%s:%d"
                                 (string-remove-prefix ":" (symbol-name (car cell)))
                                 (cdr cell)))
                       (nreverse roles) " "))))

(defun chat-llm--build-request (provider messages options)
  "Build request payload for PROVIDER with MESSAGES and OPTIONS."
  (let* ((config (chat-llm--request-config provider options))
         (builder (chat-llm--request-builder config))
         (model (or (plist-get options :model)
                    (plist-get config :model)))
         (max-tokens (plist-get options :max-tokens))
         (stream (plist-get options :stream)))
    ;; The whole payload used to go through `%S' here on every request,
    ;; which formatted the messages an extra time, printed a quarter of a
    ;; megabyte and appended it to a log already past a hundred megabytes
    ;; -- on the keystroke path, for a line nobody reads.  What a reader
    ;; needs is the shape; the content is in the session file already.
    (chat-log "[BUILD-REQUEST] Provider: %s, Model: %s, %s"
              provider model (chat-llm--message-shape messages))
    (if builder
        (funcall builder messages options)
      (let ((payload
             (list :model model
                   :messages
                   (chat-llm--format-messages
                    messages
                    (chat-llm--reasoning-replay-mode provider model))
                   :stream stream
                   :max_tokens max-tokens)))
        (when (plist-member options :temperature)
          (setq payload
                (plist-put payload :temperature
                           (plist-get options :temperature))))
        payload))))

(defun chat-llm--request-url (provider &optional options)
  "Return the request URL for PROVIDER using OPTIONS."
  (let* ((config (chat-llm--request-config provider options))
         (request-url-fn (plist-get config :request-url-fn))
         (base-url
          (if (and (plist-get options :stream)
                   (plist-get config :base-urls)
                   (fboundp 'chat-stream-net-choose-base-url))
              (chat-stream-net-choose-base-url
               (plist-get config :base-urls))
            (plist-get config :base-url)))
         (request-path (or (plist-get config :request-path)
                           "/chat/completions")))
    (if request-url-fn
        (funcall request-url-fn provider config options)
      (concat base-url request-path))))

;; ------------------------------------------------------------------
;; HTTP Utilities
;; ------------------------------------------------------------------

(defun chat-llm--extra-headers (config)
  "Return provider extra headers from CONFIG."
  (let ((extra-headers-raw (plist-get config :headers)))
    (if (functionp extra-headers-raw)
        (funcall extra-headers-raw)
      extra-headers-raw)))

(defun chat-llm--auth-headers (provider config)
  "Return protocol authentication headers for PROVIDER and CONFIG."
  (let* ((auth-required (chat-llm--authentication-required-p config))
         (auth-headers-fn (plist-get config :auth-headers-fn))
         (api-key (when (and auth-required (not auth-headers-fn))
                    (chat-llm--require-api-key provider config))))
    (cond
     ((not auth-required) nil)
     (auth-headers-fn
      (funcall auth-headers-fn
               (chat-llm--require-api-key provider config)
               provider
               config))
     (api-key
      (list (cons "Authorization" (format "Bearer %s" api-key)))))))

(defun chat-llm--make-headers (provider &optional config service-headers)
  "Generate canonical HTTP headers for PROVIDER."
  (let* ((config (or config (chat-llm--ensure-provider provider)))
         (auth-headers (chat-llm--auth-headers provider config))
         (extra-headers (chat-llm--extra-headers config)))
    (chat-llm-request-canonical-headers
     auth-headers extra-headers service-headers)))

(defun chat-llm--request-identity (options)
  "Return request identity facts from OPTIONS."
  (list :request-id (plist-get options :request-id)
        :session-id (plist-get options :session-id)
        :project-id (plist-get options :project-id)
        :project-root (plist-get options :project-root)))

(defun chat-llm--prepare-request (provider messages options)
  "Prepare one canonical request envelope for PROVIDER."
  (let* ((options (copy-tree options))
         (config (chat-llm--request-config provider options))
         (request-body (chat-llm--build-request provider messages options))
         (timeout (chat-llm--request-timeout config options))
         (body-bytes (chat-llm-request-encode-body request-body))
         (model (or (plist-get options :model)
                    (plist-get config :model)))
         (protocol (chat-llm-provider-protocol provider))
         (url (chat-llm--request-url provider options))
         (identity (chat-llm--request-identity options))
         (service-policy
          (chat-llm-provider-router-route
           (list :provider provider
                 :model model
                 :protocol protocol
                 :url url
                 :identity identity)))
         (service-headers (plist-get service-policy :headers))
         (headers (chat-llm--make-headers provider config service-headers))
         (identity (or (plist-get service-policy :identity) identity)))
    (chat-llm-request-build-envelope
     :provider provider
     :model model
     :protocol protocol
     :url url
     :headers headers
     :body body-bytes
     :timeout timeout
     :transport-policy config
     :identity identity
     :connection-public-facts
     (list :base-url (plist-get config :base-url)
           :request-path (plist-get config :request-path)
           :async-transport (plist-get config :async-transport)
           :service (plist-get service-policy :service)))))

(defun chat-llm--curl-args-for-headers (headers)
  "Build curl `-H` arguments for HEADERS."
  (apply #'append
         (mapcar (lambda (header)
                   (list "-H" (format "%s: %s" (car header) (cdr header))))
                 headers)))

(defun chat-llm--curl-config-escape (value)
  "Escape VALUE for one double-quoted curl config argument."
  (let ((text (format "%s" value)))
    (setq text (replace-regexp-in-string "\\\\" "\\\\\\\\" text t t))
    (setq text (replace-regexp-in-string "\"" "\\\\\"" text t t))
    (setq text (replace-regexp-in-string "\r" "\\\\r" text t t))
    (setq text (replace-regexp-in-string "\n" "\\\\n" text t t))
    (setq text (replace-regexp-in-string "\t" "\\\\t" text t t))
    text))

(defun chat-llm--curl-config-option (name value)
  "Return curl config option NAME with quoted VALUE."
  (format "%s = \"%s\"\n" name (chat-llm--curl-config-escape value)))

(defun chat-llm--connection-profile (config)
  "Return CONFIG's frozen connection profile, or nil."
  (plist-get config :connection-profile))

(defun chat-llm--request-timeout (config options)
  "Return the effective response timeout from CONFIG and OPTIONS."
  (or (plist-get (chat-llm--connection-profile config) :request-timeout)
      (plist-get options :timeout)
      60))

(defun chat-llm--proxy-mode (config)
  "Return the request-local proxy mode for CONFIG."
  (or (plist-get (chat-llm--connection-profile config) :proxy-mode)
      'inherit))

(defun chat-llm--url-scheme (url)
  "Return the normalized scheme from URL."
  (downcase (or (url-type (url-generic-parse-url url)) "https")))

(defun chat-llm--configured-inherited-proxy (url)
  "Return Emacs' inherited proxy URL for URL, or nil."
  (when-let* ((entry (assoc (chat-llm--url-scheme url)
                            url-proxy-services))
              (address (cdr entry)))
    (if (string-match-p "\\`[[:alpha:]][[:alnum:]+.-]*://" address)
        address
      (concat "http://" address))))

(defun chat-llm--ambient-proxy-p (url)
  "Return non-nil when URL has an inherited Emacs or process proxy."
  (let* ((scheme (chat-llm--url-scheme url))
         (upper (upcase scheme)))
    (or (chat-llm--configured-inherited-proxy url)
        (getenv (concat upper "_PROXY"))
        (getenv (concat scheme "_proxy"))
        (getenv "ALL_PROXY")
        (getenv "all_proxy"))))

(defun chat-llm--curl-required-p (config url)
  "Return non-nil when CONFIG requires curl proxy handling for URL."
  (when (chat-llm--connection-profile config)
    (pcase (chat-llm--proxy-mode config)
      ('explicit t)
      ('inherit (and (chat-llm--ambient-proxy-p url) t))
      (_ nil))))

(defun chat-llm--proxy-authorization (config)
  "Resolve CONFIG's request-local explicit proxy authorization value."
  (let ((profile (chat-llm--connection-profile config)))
    (when (and profile (eq (plist-get profile :proxy-mode) 'explicit))
      (unless (fboundp 'chat-connection-profile-proxy-authorization)
        (error "Connection-profile proxy resolver is unavailable"))
      (chat-connection-profile-proxy-authorization profile))))

(defun chat-llm--curl-transport-config (url config stream)
  "Return private curl options for URL under CONFIG.

STREAM requests retain their existing unbounded response wait; both streaming
and non-streaming requests enforce the frozen connection timeout."
  (let* ((profile (chat-llm--connection-profile config))
         (mode (chat-llm--proxy-mode config))
         (connect-timeout (plist-get profile :connect-timeout))
         (request-timeout (plist-get profile :request-timeout))
         (proxy-url
          (pcase mode
            ('explicit
             (unless (fboundp 'chat-connection-profile-proxy-url)
               (error "Connection-profile proxy resolver is unavailable"))
             (chat-connection-profile-proxy-url profile))
            ('inherit (chat-llm--configured-inherited-proxy url)))))
    (when profile
      (concat
       (when (eq mode 'direct)
         (chat-llm--curl-config-option "noproxy" "*"))
       (when proxy-url
         (chat-llm--curl-config-option "proxy" proxy-url))
       (when-let ((authorization (chat-llm--proxy-authorization config)))
         (chat-llm--curl-config-option
          "proxy-header" (concat "Proxy-Authorization: " authorization)))
       (when connect-timeout
         (chat-llm--curl-config-option "connect-timeout" connect-timeout))
       (when (and request-timeout (not stream))
         (chat-llm--curl-config-option "max-time" request-timeout))))))

(defun chat-llm--curl-post-config
    (url headers &optional stream include config)
  "Return a curl config for posting to URL with HEADERS.

STREAM requests disable output buffering.  INCLUDE requests retain response
headers for the non-streaming HTTP parser.  Authentication belongs in this
config, never in the process command line."
  (when (string-match-p "[\r\n]" url)
    (error "Request URL contains a newline"))
  (dolist (header headers)
    (when (or (string-match-p "[\r\n]" (format "%s" (car header)))
              (string-match-p "[\r\n]" (format "%s" (cdr header))))
      (error "Request header contains a newline")))
  (concat
   "silent\nshow-error\n"
   (when stream "no-buffer\n")
   (when stream "fail-with-body\n")
   (when include "include\n")
   (chat-llm--curl-transport-config url config stream)
   (chat-llm--curl-config-option "request" "POST")
   (mapconcat
    (lambda (header)
      (chat-llm--curl-config-option
       "header" (format "%s: %s" (car header) (cdr header))))
    headers "")
   (chat-llm--curl-config-option "url" url)))

(defun chat-llm--make-curl-config-file (config)
  "Write CONFIG to a private temporary file and return its path."
  (let ((file (make-temp-file "chat-curl-" nil ".conf")))
    (condition-case err
        (progn
          (let ((coding-system-for-write 'utf-8-unix))
            (write-region config nil file nil 'silent))
          (set-file-modes file #o600)
          file)
      (error
       (when (file-exists-p file)
         (delete-file file))
       (signal (car err) (cdr err))))))

(defun chat-llm--delete-curl-config-file (file)
  "Delete private curl config FILE when it still exists."
  (when (and (stringp file) (file-exists-p file))
    (condition-case err
        (delete-file file)
      (file-error
       (chat-log "[CURL] Failed to delete private config: %s"
                 (error-message-string err))))))

(defun chat-llm--cleanup-curl-config (process)
  "Delete PROCESS's private curl config and clear its reference."
  (when process
    (let ((file (process-get process 'chat-curl-config-file)))
      (process-put process 'chat-curl-config-file nil)
      (chat-llm--delete-curl-config-file file))))

(defun chat-llm--send-curl-body (process body)
  "Send request BODY to curl PROCESS and close its input pipe."
  (process-send-string process (encode-coding-string body 'utf-8))
  (process-send-eof process))

(defun chat-llm--post-sync (envelope)
  "Make synchronous POST request for ENVELOPE.

Returns (BODY . STATUS-CODE) on success, or signals error on failure."
  (let* ((url (chat-llm-request-envelope-url envelope))
         (headers (chat-llm-request-envelope-headers envelope))
         (body (chat-llm-request-envelope-body-bytes envelope))
         (timeout-secs (chat-llm-request-envelope-timeout envelope))
         (config (chat-llm-request-envelope-transport-policy envelope)))
    (chat-log "[LLM] POST to %s" url)
    (chat-log "[LLM] Body length: %d bytes" (length body))
    (let ((url-request-method "POST")
          (url-request-extra-headers
         ;; A header value is text too: a non-ASCII one (a title, a project
         ;; name) is enough to make `url-http' refuse the whole request, and the
         ;; refusal names neither the header nor the reason.
          (mapcar (lambda (header)
                    (cons (car header)
                          (let ((value (cdr header)))
                            (if (and (stringp value) (multibyte-string-p value))
                                (encode-coding-string value 'utf-8)
                              value))))
                  headers))
          (url-proxy-services
           (if (eq (chat-llm--proxy-mode config) 'direct)
               nil
             url-proxy-services))
          (url-request-data body)
          (url-user-agent (chat-llm-request-header-value envelope "User-Agent"))
          response-buffer status-code response-body)
      (chat-log "[LLM] Header names: %s"
                (mapconcat #'car headers ", "))
      (chat-log "[LLM] User-Agent: %s" url-user-agent)
      (condition-case err
          (progn
            (setq response-buffer
                  (with-timeout (timeout-secs
                                 (error "Request timeout after %d seconds"
                                        timeout-secs))
                    (url-retrieve-synchronously url nil t timeout-secs)))
            (unless (buffer-live-p response-buffer)
              (error "HTTP request returned no response from %s" url))
            (unwind-protect
                (with-current-buffer response-buffer
                  (goto-char (point-min))
                  ;; Parse HTTP status
                  (when (looking-at "HTTP/[^ ]+ \\([0-9]+\\)")
                    (setq status-code (string-to-number (match-string 1)))
                    (chat-log "[LLM] HTTP status code: %d" status-code))
                  (unless (integerp status-code)
                    (error "Malformed HTTP response from %s: missing status code"
                           url))
                  ;; Extract body and decode UTF-8
                  (if (re-search-forward "\n\n" nil t)
                      (let ((raw-body (buffer-substring (point) (point-max))))
                        ;; Decode UTF-8 response to handle Chinese characters
                        (setq response-body
                              (decode-coding-string raw-body 'utf-8)))
                    (setq response-body ""))
                  (chat-log "[LLM] Response body length: %d bytes"
                            (length response-body))
                  (cons response-body status-code))
              (kill-buffer response-buffer)))
        (error
         (when response-buffer (kill-buffer response-buffer))
         (signal (car err) (cdr err)))))))

(defun chat-llm--parse-http-response-buffer ()
  "Parse the current HTTP response buffer.
Returns a cons cell of raw response body and status code."
  (goto-char (point-min))
  (let (status-code response-body)
    (when (looking-at "HTTP/[^ ]+ \\([0-9]+\\)")
      (setq status-code (string-to-number (match-string 1)))
      (chat-log "[LLM] HTTP status code: %d" status-code))
    (if (re-search-forward "\r?\n\r?\n" nil t)
        (let ((raw-body (buffer-substring (point) (point-max))))
          (setq response-body (decode-coding-string raw-body 'utf-8)))
      (setq response-body ""))
    (chat-log "[LLM] Response body length: %d bytes" (length response-body))
    (cons response-body status-code)))

(defun chat-llm--post-sync-curl (envelope)
  "Make a synchronous curl POST for ENVELOPE."
  (let* ((url (chat-llm-request-envelope-url envelope))
         (headers (chat-llm-request-envelope-headers envelope))
         (body (chat-llm-request-envelope-body-bytes envelope))
         (config (chat-llm-request-envelope-transport-policy envelope))
         (curl (or (executable-find "curl")
                   (error "curl executable not found in PATH")))
         (response-buffer (generate-new-buffer " *chat-llm-curl-sync*"))
         (error-file (make-temp-file "chat-curl-error-"))
         (curl-config
          (chat-llm--curl-post-config url headers nil t config))
         (curl-config-file (chat-llm--make-curl-config-file curl-config))
         exit-status)
    (unwind-protect
        (progn
          (with-temp-buffer
            (insert body)
            (setq exit-status
                  (call-process-region
                   (point-min) (point-max) curl nil
                   (list response-buffer error-file) nil
                   "--config" curl-config-file "--data-binary" "@-")))
          (unless (and (integerp exit-status) (zerop exit-status))
            (let ((detail
                   (with-temp-buffer
                     (insert-file-contents error-file nil 0 4096)
                     (string-trim (buffer-string)))))
              (error "curl request failed with exit %s%s"
                     exit-status
                     (if (string-empty-p detail) ""
                       (concat ": " detail)))))
          (with-current-buffer response-buffer
            (chat-llm--parse-http-response-buffer)))
      (chat-llm--delete-curl-config-file curl-config-file)
      (when (file-exists-p error-file)
        (delete-file error-file))
      (when (buffer-live-p response-buffer)
        (kill-buffer response-buffer)))))

(defun chat-llm--post-sync-dispatch (envelope)
  "Send one synchronous request using ENVELOPE transport policy."
  (let ((config (chat-llm-request-envelope-transport-policy envelope))
        (url (chat-llm-request-envelope-url envelope)))
    (if (chat-llm--curl-required-p config url)
        (chat-llm--post-sync-curl envelope)
      (chat-llm--post-sync envelope))))

(defun chat-llm--header-value (headers name)
  "Return header NAME from HEADERS."
  (cdr (assoc name headers)))

(defun chat-llm--redact-request-error (message)
  "Return MESSAGE with request credentials removed.

`url-http' reports a request it refuses by printing the request, headers and
all -- which includes the Authorization header it was just handed.  A provider
error travels on into the log, the transcript and the next request, so the one
place that can stop a key from being copied into all three is here."
  (let ((text (format "%s" message)))
    (setq text (replace-regexp-in-string
                "\\(Proxy-\\)?Authorization:[^\r\n]*" "\\1Authorization: [redacted]"
                text))
    ;; A bare bearer token that arrived without its header name still has the
    ;; provider's key shape, and a key pasted into a message is not our business
    ;; to keep either.
    (replace-regexp-in-string "\\bsk-[A-Za-z0-9_-]\\{8,\\}"
                              "[redacted-key]" text)))

(defun chat-llm--post-async
    (envelope success error)
  "Make asynchronous POST request for ENVELOPE.
SUCCESS receives RAW-BODY and STATUS-CODE.
ERROR receives a string message."
  (let* ((url (chat-llm-request-envelope-url envelope))
         (headers (chat-llm-request-envelope-headers envelope))
         (body (chat-llm-request-envelope-body-bytes envelope))
         (timeout-secs (chat-llm-request-envelope-timeout envelope))
         (config (chat-llm-request-envelope-transport-policy envelope)))
    (chat-log "[LLM] Async POST to %s" url)
    (let ((url-request-method "POST")
          (url-request-extra-headers headers)
          (url-proxy-services
           (if (eq (chat-llm--proxy-mode config) 'direct)
               nil
             url-proxy-services))
          (url-request-data body)
          (url-user-agent (chat-llm-request-header-value envelope "User-Agent")))
      (let ((request-buffer
             (url-retrieve
              url
              (lambda (status success-callback error-callback)
                (let ((response-buffer (current-buffer)))
                  (unwind-protect
                      (unless chat-llm--callback-finished
                        (setq chat-llm--callback-finished t)
                        (when chat-llm--timeout-timer
                          (cancel-timer chat-llm--timeout-timer)
                          (setq chat-llm--timeout-timer nil))
                        (condition-case err
                            (if-let ((request-error (plist-get status :error)))
                                (funcall error-callback
                                         (chat-llm--redact-request-error
                                          (format "%s" request-error)))
                              (let* ((parsed
                                      (chat-llm--parse-http-response-buffer))
                                     (raw-body (car parsed))
                                     (status-code (cdr parsed)))
                                (funcall success-callback raw-body status-code)))
                          (error
                           (funcall error-callback
                                    (chat-llm--redact-request-error
                                     (error-message-string err))))))
                    (when (buffer-live-p response-buffer)
                      (kill-buffer response-buffer)))))
              (list success error)
              t
              t)))
        (when (buffer-live-p request-buffer)
          (with-current-buffer request-buffer
            (setq-local chat-llm--callback-finished nil)
            (when timeout-secs
              (setq-local
               chat-llm--timeout-timer
               (run-at-time
                timeout-secs nil
                (lambda (buffer error-callback timeout-value)
                  (when (buffer-live-p buffer)
                    (with-current-buffer buffer
                      (unless chat-llm--callback-finished
                        (setq chat-llm--callback-finished t)
                        (let ((proc (get-buffer-process buffer)))
                          (when (process-live-p proc)
                            (delete-process proc)))
                        (funcall
                         error-callback
                         (format "Request timeout after %d seconds"
                                 timeout-value))
                        (kill-buffer buffer)))))
                request-buffer
                error
                timeout-secs)))))
        request-buffer))))

(defun chat-llm--post-async-curl
    (envelope success error)
  "Make asynchronous POST request for ENVELOPE with curl.
SUCCESS receives RAW-BODY and STATUS-CODE.
ERROR receives a string message."
(let* ((url (chat-llm-request-envelope-url envelope))
       (headers (chat-llm-request-envelope-headers envelope))
       (body (chat-llm-request-envelope-body-bytes envelope))
       (timeout-secs (chat-llm-request-envelope-timeout envelope))
       (config (chat-llm-request-envelope-transport-policy envelope))
       (curl (or (executable-find "curl")
                   (error "curl executable not found in PATH")))
         (request-buffer (generate-new-buffer " *chat-llm-curl*"))
         (curl-config (chat-llm--curl-post-config url headers nil t config))
         (curl-config-file (chat-llm--make-curl-config-file curl-config))
         (curl-command
          (list curl "--config" curl-config-file
                "--data-binary" "@-"))
         (process nil)
         (sentinel
          (lambda (proc event)
            (when (memq (process-status proc) '(exit signal))
              (chat-llm--cleanup-curl-config proc)
              (let ((response-buffer (process-buffer proc)))
                (when (buffer-live-p response-buffer)
                  (with-current-buffer response-buffer
                    (unless chat-llm--callback-finished
                      (setq chat-llm--callback-finished t)
                      (when chat-llm--timeout-timer
                        (cancel-timer chat-llm--timeout-timer)
                        (setq chat-llm--timeout-timer nil))
                      (condition-case parse-error
                          (let* ((parsed (chat-llm--parse-http-response-buffer))
                                 (raw-body (car parsed))
                                 (status-code (cdr parsed)))
                            (if status-code
                                (funcall success raw-body status-code)
                              (funcall error
                                       (format "curl request failed: %s"
                                               (string-trim event)))))
                        (error
                         (funcall error
                                  (if (> (process-exit-status proc) 0)
                                      (format "curl request failed: %s"
                                              (string-trim event))
                                    (error-message-string parse-error))))))
                    (kill-buffer response-buffer))))))))
    (with-current-buffer request-buffer
      (setq-local chat-llm--callback-finished nil)
      (when timeout-secs
        (setq-local
         chat-llm--timeout-timer
         (run-at-time
          timeout-secs nil
          (lambda (buffer error-callback timeout-value)
            (when (buffer-live-p buffer)
              (with-current-buffer buffer
                (unless chat-llm--callback-finished
                  (setq chat-llm--callback-finished t)
                  (let ((proc (get-buffer-process buffer)))
                    (when (process-live-p proc)
                      (delete-process proc)))
                  (funcall error-callback
                           (format "Request timeout after %d seconds" timeout-value))
                  (kill-buffer buffer)))))
          request-buffer
          error
          timeout-secs))))
    (condition-case err
        (progn
          (setq process
                (make-process
                 :name "chat-llm-curl"
                 :buffer request-buffer
                 :command curl-command
                 :coding 'binary
                 :connection-type 'pipe
                 :noquery t
                 :sentinel sentinel))
          (process-put process 'chat-curl-config-file curl-config-file)
          (chat-llm--send-curl-body process body)
          request-buffer)
      (error
       (when (and process (process-live-p process))
         (delete-process process))
       (chat-llm--delete-curl-config-file curl-config-file)
       (when (buffer-live-p request-buffer)
         (kill-buffer request-buffer))
       (signal (car err) (cdr err))))))

(defcustom chat-llm-url-transport-max-bytes 4096
  "Largest body sent through the `url' transport when it contains non-ASCII.

Measured rather than guessed: a summarization body of about 18 kB containing
Chinese was refused by `url-http's own multibyte guard, while a body of about
3 kB went through.  The mechanism is the re-send path, which reads the body back
out of a text buffer; below the bound the same body is small enough that no
re-send happens in practice.  Above it, curl writes bytes to a file and cannot
make the mistake at all."
  :type 'integer
  :group 'chat-llm)

(defun chat-llm--post-async-dispatch (envelope success error)
  "Send one async request using ENVELOPE transport policy."
  (let ((config (chat-llm-request-envelope-transport-policy envelope))
        (url (chat-llm-request-envelope-url envelope)))
    (if (or (eq (plist-get config :async-transport) 'curl)
            (chat-llm--curl-required-p config url))
        (chat-llm--post-async-curl envelope success error)
      (chat-llm--post-async envelope success error))))

(defun chat-llm--json-list (value)
  "Normalize VALUE to a list when it is a vector."
  (cond
   ((vectorp value) (append value nil))
   ((listp value) value)
   (t nil)))

(defun chat-llm--parse-tool-arguments (arguments)
  "Parse tool ARGUMENTS from a JSON string or alist."
  (cond
   ((stringp arguments)
    (condition-case nil
        (let ((json-object-type 'alist)
              (json-array-type 'list)
              (json-key-type 'string))
          (json-read-from-string arguments))
      (error nil)))
   ((listp arguments) arguments)
   (t nil)))

(defvar chat-llm--tool-call-counter 0
  "Counter behind `chat-llm-new-tool-call-id'.")

(defun chat-llm-new-tool-call-id (name)
  "Mint an id for a call to NAME that no other call will claim.

Needed because a provider may omit the id, and the two halves of a tool
call have to agree on one.  Deriving it from NAME instead is what this
replaces: a turn that reads a long file in three chunks calls one tool
three times, and all three then answer to the same id."
  (format "call-%s-%d"
          (or name "tool")
          (cl-incf chat-llm--tool-call-counter)))

(defun chat-llm--normalize-tool-call (id name arguments)
  "Return a tool-call plist for ID, NAME, and ARGUMENTS."
  (when (and (stringp name) (not (string-empty-p name)))
    (list :id (or (and (stringp id) id)
                  (chat-llm-new-tool-call-id name))
          :name name
          :arguments (or (chat-llm--parse-tool-arguments arguments) nil))))

(defun chat-llm--extract-openai-tool-calls (json-data)
  "Extract OpenAI-style tool_calls from JSON-DATA."
  (let* ((choices (chat-llm--json-list (cdr (assoc 'choices json-data))))
         (first (car choices))
         (message (and first (cdr (assoc 'message first))))
         (calls (and message (chat-llm--json-list
                              (cdr (assoc 'tool_calls message)))))
         out)
    (dolist (call calls)
      (let* ((function (cdr (assoc 'function call)))
             (normalized
              (chat-llm--normalize-tool-call
               (cdr (assoc 'id call))
               (or (and function (cdr (assoc 'name function)))
                   (cdr (assoc 'name call)))
               (or (and function (cdr (assoc 'arguments function)))
                   (cdr (assoc 'arguments call))
                   (cdr (assoc 'input call))))))
        (when normalized
          (push normalized out))))
    (nreverse out)))

(defun chat-llm--extract-anthropic-tool-calls (json-data)
  "Extract Anthropic tool_use blocks from JSON-DATA."
  (let ((blocks (chat-llm--json-list (cdr (assoc 'content json-data))))
        out)
    (dolist (block blocks)
      (when (equal (cdr (assoc 'type block)) "tool_use")
        (let ((normalized
               (chat-llm--normalize-tool-call
                (cdr (assoc 'id block))
                (cdr (assoc 'name block))
                (cdr (assoc 'input block)))))
          (when normalized
            (push normalized out)))))
    (nreverse out)))

(defun chat-llm--extract-tool-calls (json-data)
  "Extract native tool calls from OpenAI or Anthropic JSON-DATA."
  (or (chat-llm--extract-openai-tool-calls json-data)
      (chat-llm--extract-anthropic-tool-calls json-data)))

(defun chat-llm--extract-finish-reason (json-data)
  "Extract the finish reason from JSON-DATA, or nil.
Handles the OpenAI style `finish_reason' inside choices and the
Anthropic style top level `stop_reason', normalizing
`max_tokens' to \"length\"."
  (let* ((choices (cdr (assoc 'choices json-data)))
         (first-choice (and choices
                            (if (vectorp choices)
                                (and (> (length choices) 0)
                                     (aref choices 0))
                              (car choices))))
         (openai-reason (and first-choice
                             (cdr (assoc 'finish_reason first-choice))))
         (reason (or (and (stringp openai-reason) openai-reason)
                     (cdr (assoc 'stop_reason json-data)))))
    (cond
     ((equal reason "max_tokens") "length")
     ((stringp reason) reason)
     (t nil))))

(defun chat-llm--extract-reasoning (json-data)
  "Extract reasoning text from OpenAI or Anthropic JSON-DATA."
  (let* ((choices (chat-llm--json-list (cdr (assoc 'choices json-data))))
         (first (car choices))
         (message (and first (cdr (assoc 'message first))))
         (openai
          (and (listp message)
               (or (cdr (assoc 'reasoning_content message))
                   (cdr (assoc 'reasoning message))
                   (cdr (assoc 'thinking message)))))
         (blocks (chat-llm--json-list (cdr (assoc 'content json-data))))
         (thoughts nil))
    (dolist (block blocks)
      (when (and (listp block)
                 (member (cdr (assoc 'type block)) '("thinking" "reasoning")))
        (when-let* ((text (or (cdr (assoc 'thinking block))
                              (cdr (assoc 'reasoning block))
                              (cdr (assoc 'text block)))))
          (push text thoughts))))
    (cond
     ((and (stringp openai) (not (string-empty-p openai))) openai)
     (thoughts (mapconcat #'identity (nreverse thoughts) "")))))

(defun chat-llm--extract-usage (json-data)
  "Extract normalized token usage from JSON-DATA."
  (chat-model-event-normalize-usage json-data))

(defun chat-llm--decode-response (config raw-request raw-response status-code)
  "Decode one response using CONFIG and request metadata."
  (let ((parser (chat-llm--response-parser config)))
    (if (not (and (integerp status-code)
                  (>= status-code 200)
                  (< status-code 300)))
        (error "HTTP error %d: %s" status-code raw-response)
      (let ((json-data (json-read-from-string raw-response)))
        (list :content (funcall parser json-data)
              :provider-parts
              (when-let* ((parts-parser
                           (chat-llm--content-parts-parser config)))
                (chat-content-provider-parts-normalize
                 (funcall parts-parser json-data)))
              :reasoning (chat-llm--extract-reasoning json-data)
              :tool-calls (chat-llm--extract-tool-calls json-data)
              :finish-reason (chat-llm--extract-finish-reason json-data)
              :usage (chat-llm--extract-usage json-data)
              :raw-request raw-request
              :raw-response raw-response)))))

;; ------------------------------------------------------------------
;; Main API
;; ------------------------------------------------------------------

(defun chat-llm-request (provider messages &optional options)
  "Send request to PROVIDER with MESSAGES.

PROVIDER is a symbol identifying the provider.
MESSAGES is a list of chat-message structs.
OPTIONS is an optional plist of request parameters.

Returns a plist with :content, :raw-request and :raw-response."
  (chat-log "[LLM] Starting request to provider: %s" provider)
  (let* ((envelope (chat-llm--prepare-request provider messages options))
         (config (chat-llm-request-envelope-transport-policy envelope))
         (raw-request (chat-llm-request-body-text envelope))
         (request-id (plist-get (chat-llm-request-envelope-identity envelope)
                                :request-id)))
    (chat-log "[LLM] Base URL: %s" (plist-get config :base-url))
    (chat-log "[LLM] Request body: %d bytes"
              (string-bytes (chat-llm-request-envelope-body-bytes envelope)))
    (chat-log "[LLM] Headers present: %s"
              (if (chat-llm-request-envelope-headers envelope) "yes" "no"))
    (when request-id
      (chat-request-diagnostics-record-raw
       request-id 'request raw-request "application/json"))
    (let* ((result (chat-llm--post-sync-dispatch envelope)))
      (unless (and (consp result)
                   (stringp (car result))
                   (integerp (cdr result)))
        (error "Invalid synchronous HTTP response contract"))
      (let ((raw-response (car result))
            (status-code (cdr result)))
        (chat-log "[LLM] Got response body: %d bytes"
                  (string-bytes raw-response))
        (when request-id
          (chat-request-diagnostics-record-raw
           request-id 'response raw-response "application/json"))
        (chat-llm--decode-response
         config raw-request raw-response status-code)))))

(defun chat-llm-request-async (provider messages success-callback error-callback &optional options)
  "Send an asynchronous request to PROVIDER with MESSAGES.
SUCCESS-CALLBACK receives the response plist.
ERROR-CALLBACK receives an error string.
Returns a request handle."
  (chat-log "[LLM] Starting async request to provider: %s" provider)
  (let* ((envelope (chat-llm--prepare-request provider messages options))
         (config (chat-llm-request-envelope-transport-policy envelope))
         (timeout (chat-llm-request-envelope-timeout envelope))
         (raw-request (chat-llm-request-body-text envelope))
         (request-id (plist-get (chat-llm-request-envelope-identity envelope)
                                :request-id))
         handle)
    (chat-log "[LLM] Async request body: %d bytes"
              (string-bytes (chat-llm-request-envelope-body-bytes envelope)))
    (when request-id
      (chat-request-diagnostics-record-raw
       request-id 'request raw-request "application/json"))
    (when request-id
      (chat-request-diagnostics-record
       request-id
       'request-dispatched
       :transport
       (if (or (eq (plist-get config :async-transport) 'curl)
               (chat-llm--curl-required-p
                config (chat-llm-request-envelope-url envelope)))
           'curl
         'url)
       :timeout timeout
       :summary (format "Dispatching request to %s" provider)))
    (when request-id
      (chat-request-diagnostics-record
       request-id
       'timeout-armed
       :timeout timeout
       :summary (format "Timeout armed for %s seconds" timeout)))
    (setq handle
          (chat-llm--post-async-dispatch
           envelope
           (lambda (raw-response status-code)
             (when request-id
               (chat-request-diagnostics-record-raw
                request-id 'response raw-response "application/json")
               (chat-request-diagnostics-record
                request-id
                'response-received
                :handle handle
                :summary (format "Received HTTP %s" status-code)))
             (condition-case err
                 (funcall success-callback
                          (chat-llm--decode-response config raw-request raw-response status-code))
               (error
                (when request-id
                  (chat-request-diagnostics-record
                   request-id
                   'error
                   :handle handle
                   :error (error-message-string err)
                   :summary "Failed to decode response"))
                (funcall error-callback (error-message-string err)))))
           (lambda (err)
             (let ((message (if (stringp err)
                                err
                              (error-message-string err))))
               (when request-id
                 (chat-request-diagnostics-record
                  request-id
                  'error
                  :handle handle
                  :error message
                  :summary "Request failed"))
               (funcall error-callback message)))))
    (when (and request-id
               (buffer-live-p handle))
      (with-current-buffer handle
        (setq-local chat-llm--request-id request-id))
      (chat-request-diagnostics-record
       request-id
       'request-dispatched
       :handle handle
       :phase (and (chat-request-diagnostics-get request-id)
                   (chat-request-trace-phase
                    (chat-request-diagnostics-get request-id)))
       :summary "Request handle attached"))
    handle))

(defun chat-llm-cancel-request (handle)
  "Cancel asynchronous request HANDLE."
  (when (buffer-live-p handle)
    (let (request-id)
      (with-current-buffer handle
        (setq request-id chat-llm--request-id))
      (when request-id
        (chat-request-diagnostics-record
         request-id
         'cancelled
         :handle handle
         :summary "Cancelled by user")))
    (with-current-buffer handle
      (when chat-llm--timeout-timer
        (cancel-timer chat-llm--timeout-timer)
        (setq chat-llm--timeout-timer nil))
      (setq chat-llm--callback-finished t))
    (let ((proc (get-buffer-process handle)))
      (when (process-live-p proc)
        (delete-process proc)))
    (kill-buffer handle)
    t))

(defun chat-llm-stream (provider messages callback &optional options)
  "Stream response from PROVIDER with MESSAGES to CALLBACK.

CALLBACK is called with each chunk of the response.
OPTIONS is an optional plist of request parameters."
  (chat-llm-request-async
   provider
   messages
   (lambda (result)
     (funcall callback (plist-get result :content))
     (funcall callback nil))
   (lambda (err)
     (funcall callback nil)
     (error "%s" err))
   (plist-put (copy-tree options) :stream t)))

(defun chat-llm--normalize-content (content)
  "Return CONTENT as a string, treating JSON null as empty."
  (cond
   ((null content) "")
   ((eq content json-null) "")
   ((eq content :json-null) "")
   ((stringp content) content)
   (t (error "Unexpected message content: %S" content))))

(defun chat-llm--artifact-extension (mime-type)
  "Return a stable file extension for MIME-TYPE."
  (or (cdr (assoc-string
            mime-type
            '(("image/png" . "png")
              ("image/jpeg" . "jpg")
              ("image/webp" . "webp")
              ("image/gif" . "gif")
              ("image/avif" . "avif")
              ("application/pdf" . "pdf")
              ("application/json" . "json")
              ("text/plain" . "txt"))))
      "bin"))

(defun chat-llm--generated-artifact-name (index mime-type)
  "Return a deterministic display name for artifact INDEX and MIME-TYPE."
  (format "generated-%d.%s" index (chat-llm--artifact-extension mime-type)))

(defun chat-llm--provider-part-from-data-url
    (url index &optional name type)
  "Return a transient provider part decoded from data URL.

INDEX supplies a deterministic name when NAME is absent.  TYPE may constrain
the result to `image' or `file'.  Remote URLs fail explicitly."
  (unless (and (stringp url)
               (string-match
                "\\`data:\\([^;,[:space:]]+\\);base64,\\(.+\\)\\'" url))
    (error "Provider output uses an unsupported remote or malformed data URL"))
  (let ((mime-type (match-string 1 url))
        (base64 (match-string 2 url)))
    (chat-content-provider-artifact-part
     base64
     (or name (chat-llm--generated-artifact-name index mime-type))
     mime-type type)))

(defun chat-llm--openai-response-content (json-data)
  "Return OpenAI-compatible message or delta content from JSON-DATA."
  (let* ((choices (chat-llm--json-list (chat-llm--field json-data 'choices)))
         (first (car choices))
         (message (and first (chat-llm--field first 'message)))
         (delta (and first (chat-llm--field first 'delta))))
    (or (and message (chat-llm--field message 'content))
        (and delta (chat-llm--field delta 'content)))))

(defun chat-llm-parse-openai-compatible-content-parts (json-data)
  "Parse ordered OpenAI-compatible content parts from JSON-DATA.

String content stays on the ordinary text path.  Array content accepts text,
base64 data-URL images and base64 data-URL files."
  (let ((content (chat-llm--openai-response-content json-data))
        (index 0)
        parts)
    (when (or (vectorp content)
              (and (listp content) content))
      (dolist (wire-part (chat-llm--json-list content))
        (setq index (1+ index))
        (let ((kind (chat-llm--field wire-part 'type)))
          (pcase kind
            ((or "text" "output_text")
             (let ((text (chat-llm--field wire-part 'text)))
               (unless (stringp text)
                 (error "OpenAI-compatible text output is malformed"))
               (push (chat-content-provider-text-part text) parts)))
            ((or "image" "image_url")
             (let* ((image (or (chat-llm--field wire-part 'image_url)
                               (chat-llm--field wire-part 'image)))
                    (url (or (chat-llm--field image 'url)
                             (and (stringp image) image))))
               (push (chat-llm--provider-part-from-data-url
                      url index (chat-llm--field wire-part 'name) 'image)
                     parts)))
            ("file"
             (let* ((file (chat-llm--field wire-part 'file))
                    (url (or (chat-llm--field file 'file_data)
                             (chat-llm--field file 'url)))
                    (name (or (chat-llm--field file 'filename)
                              (chat-llm--field wire-part 'name))))
               (push (chat-llm--provider-part-from-data-url
                      url index name 'file)
                     parts)))
            (_
             (error "Unsupported OpenAI-compatible output part: %S" kind)))))
      (nreverse parts))))

(defun chat-llm--default-parse-response (json-data)
  "Default response parser for JSON-DATA."
  ;; Check for API error response
  (when-let ((error-obj (cdr (assoc 'error json-data))))
    (let ((err-msg (cdr (assoc 'message error-obj)))
          (err-type (cdr (assoc 'type error-obj))))
      (error "API error: %s (%s)" (or err-msg "Unknown") (or err-type "unknown"))))
  ;; Parse normal response
  (let* ((choices (cdr (assoc 'choices json-data)))
         (first-choice (and choices
                            (if (vectorp choices)
                                (aref choices 0)
                              (car choices))))
         (message (and first-choice (cdr (assoc 'message first-choice)))))
    (unless message
      (error "Unexpected response format: %s"
             (json-encode json-data)))
    (let ((content (cdr (assoc 'content message))))
      (if (or (vectorp content) (and (listp content) content))
          (chat-content-provider-parts-text
           (chat-llm-parse-openai-compatible-content-parts json-data))
        (chat-llm--normalize-content content)))))

(defun chat-llm-build-openai-compatible-request (provider messages options)
  "Build an OpenAI compatible request for PROVIDER."
  (let* ((config (chat-llm--ensure-provider provider))
         (model (or (plist-get options :model)
                    (plist-get config :model)))
         (max-tokens (or (plist-get options :max-tokens)
                         (plist-get config :max-output-tokens)))
         (stream (plist-get options :stream)))
    (let ((payload (list :model model
                         :messages
                         (chat-llm--format-messages
                          messages
                          (chat-llm--reasoning-replay-mode provider model))
                         :max_tokens max-tokens
                         :stream stream))
          (tools (plist-get options :tools)))
      (dolist (mapping '((:temperature . :temperature)
                         (:top-p . :top_p)
                         (:presence-penalty . :presence_penalty)
                         (:frequency-penalty . :frequency_penalty)
                         (:reasoning-effort . :reasoning_effort)))
        (when (plist-member options (car mapping))
          (setq payload
                (plist-put payload (cdr mapping)
                           (plist-get options (car mapping))))))
      (when (plist-member options :thinking)
        (let ((mode (plist-get options :thinking)))
          (setq payload
                (plist-put
                 payload :thinking
                 (list :type
                       (cond ((eq mode t) 'enabled)
                             ((null mode) 'disabled)
                             (t mode)))))))
      (if tools
          (append payload
                  (list :tools tools
                        ;; "auto" is the portable default: some thinking
                        ;; models reject forced tool calls.  Callers that
                        ;; require structure must validate the response.
                        :tool_choice (or (plist-get options :tool-choice)
                                         "auto")))
        payload))))

(defun chat-llm-parse-openai-compatible-response (json-data)
  "Parse an OpenAI compatible response from JSON-DATA."
  (chat-llm--default-parse-response json-data))

(defun chat-llm-parse-openai-compatible-stream (json-data)
  "Parse an OpenAI compatible stream chunk from JSON-DATA."
  (let* ((choices (cdr (assoc 'choices json-data)))
         (first-choice (and choices
                            (if (vectorp choices)
                                (aref choices 0)
                              (car choices))))
         (delta (and first-choice (cdr (assoc 'delta first-choice)))))
    (cdr (assoc 'content delta))))

(defun chat-llm-register-openai-compatible-provider (symbol name base-url model &rest options)
  "Register SYMBOL as an OpenAI compatible provider.
NAME is the display name.
BASE-URL is the provider API base URL.
MODEL is the default remote model name.
OPTIONS are appended to the provider plist."
  (let ((capabilities
         (if (plist-member options :capabilities)
             (plist-get options :capabilities)
           '(:stream t :tools t :tool-choice (auto)
             :reasoning unknown :input-modalities (text)
             :structured-output unknown
             :supported-options (:temperature :max-tokens)))))
    (apply #'chat-llm-register-provider
           symbol
           :name name
           :base-url base-url
           :model model
           :protocol 'openai
           :capabilities capabilities
           :request-fn (lambda (messages request-options)
                         (chat-llm-build-openai-compatible-request
                          symbol messages request-options))
           :response-fn #'chat-llm-parse-openai-compatible-response
           :content-parts-fn #'chat-llm-parse-openai-compatible-content-parts
           :stream-fn #'chat-llm-parse-openai-compatible-stream
           options)))

;; ------------------------------------------------------------------
;; Provider Implementations
;; ------------------------------------------------------------------

;; Default providers will be defined in separate files
;; chat-llm-kimi.el, chat-llm-openai.el, etc.

(provide 'chat-llm)
;;; chat-llm.el ends here
