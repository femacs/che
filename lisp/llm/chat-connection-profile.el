;;; chat-connection-profile.el --- Frozen provider connection profiles -*- lexical-binding: t; -*-

;; Copyright (C) 2026 chat.el contributors
;; License: 1PL (One Public License) - https://license.pub/1pl/

;;; Commentary:

;; Connection profiles own endpoint and network transport policy.  Provider
;; adapters continue to own protocol translation, while auth-source owns
;; secrets.  Resolution chooses one whole profile at a request boundary; it
;; never merges partially matching records or mutates an in-flight request.

;;; Code:

(require 'cl-lib)
(require 'base64)
(require 'json)
(require 'seq)
(require 'subr-x)
(require 'url-parse)
(require 'chat-session)

(declare-function chat-llm-get-provider-config "chat-llm" (symbol))
(declare-function chat-llm-provider-protocol "chat-llm" (provider))

(defgroup chat-connection-profile nil
  "Versioned model-provider connection profiles."
  :group 'chat)

(defconst chat-connection-profile-schema-version 1)
(defconst chat-connection-profile-record-limit 256)
(defconst chat-connection-profile-id-max-chars 128)
(defconst chat-connection-profile-string-max-chars 1024)
(defconst chat-connection-profile-top-level-fields
  '(schemaVersion applicationDefault providerBindings profiles))
(defconst chat-connection-profile-fields
  '(schemaVersion id revision provider protocol endpoint networkPolicy
                  proxyMode proxyScheme proxyHost proxyPort
                  proxyAuthSourceHost tlsPolicy authSourceHost connectTimeout
                  requestTimeout digest createdAt updatedAt))

(defcustom chat-connection-profile-file
  (expand-file-name "connection-profiles.json" (expand-file-name "~/.chat/"))
  "Application-owned connection profile file."
  :type 'file
  :group 'chat-connection-profile)

(define-error 'chat-connection-profile-invalid
  "Invalid chat connection profile")
(define-error 'chat-connection-profile-unsupported-schema
  "Unsupported chat connection profile schema"
  'chat-connection-profile-invalid)
(define-error 'chat-connection-profile-stale-revision
  "Stale chat connection profile revision"
  'chat-connection-profile-invalid)
(define-error 'chat-connection-profile-not-found
  "Chat connection profile not found"
  'chat-connection-profile-invalid)
(define-error 'chat-connection-profile-offline
  "Chat connection profile denies network dispatch"
  'chat-connection-profile-invalid)

(cl-defstruct
    (chat-connection-profile
     (:constructor chat-connection-profile-create-record)
     (:copier copy-chat-connection-profile))
  schema-version id revision provider protocol endpoint network-policy
  proxy-mode proxy-scheme proxy-host proxy-port proxy-auth-source-host
  tls-policy auth-source-host connect-timeout request-timeout digest
  created-at updated-at)

(defvar chat-connection-profile--loaded-p nil)
(defvar chat-connection-profile--profiles nil)
(defvar chat-connection-profile--application-default nil)
(defvar chat-connection-profile--provider-bindings nil)

(defun chat-connection-profile--timestamp ()
  "Return current Unix time in milliseconds."
  (round (* 1000 (float-time))))

(defun chat-connection-profile--stored-value (data key)
  "Return KEY from decoded durable DATA."
  (or (cdr (assq key data))
      (cdr (assoc (symbol-name key) data))))

(defun chat-connection-profile--stored-present-p (data key)
  "Return non-nil when decoded DATA explicitly contains KEY."
  (or (assq key data) (assoc (symbol-name key) data)))

(defun chat-connection-profile--validate-fields (data allowed label)
  "Require DATA to contain exactly ALLOWED fields for LABEL."
  (unless (and (listp data)
               (seq-every-p (lambda (entry) (consp entry)) data))
    (signal 'chat-connection-profile-invalid
            (list (format "%s is not an object" label))))
  (dolist (entry data)
    (let ((key (if (symbolp (car entry))
                   (car entry)
                 (intern (format "%s" (car entry))))))
      (unless (memq key allowed)
        (signal 'chat-connection-profile-invalid
                (list (format "%s has unknown field: %s" label key))))))
  (dolist (key allowed)
    (unless (chat-connection-profile--stored-present-p data key)
      (signal 'chat-connection-profile-invalid
              (list (format "%s is missing field: %s" label key)))))
  data)

(defun chat-connection-profile--symbol (value field)
  "Return VALUE as a nonempty symbol for FIELD."
  (let ((result (cond ((symbolp value) value)
                      ((and (stringp value) (not (string-blank-p value)))
                       (intern value)))))
    (unless result
      (signal 'chat-connection-profile-invalid
              (list (format "%s must be a symbol" field))))
    result))

(defun chat-connection-profile--optional-string (value field)
  "Validate and return optional string VALUE for FIELD."
  (unless (or (null value)
              (and (stringp value) (not (string-blank-p value))
                   (<= (length value)
                       chat-connection-profile-string-max-chars)
                   (not (string-match-p "[\r\n]" value))))
    (signal 'chat-connection-profile-invalid
            (list (format "invalid %s" field))))
  value)

(defun chat-connection-profile--endpoint (endpoint)
  "Validate and normalize ENDPOINT as an HTTP origin plus optional path."
  (chat-connection-profile--optional-string endpoint "endpoint")
  (unless endpoint
    (signal 'chat-connection-profile-invalid '("endpoint is required")))
  (let* ((parsed (url-generic-parse-url endpoint))
         (scheme (downcase (or (url-type parsed) "")))
         (host (url-host parsed)))
    (unless (and (member scheme '("http" "https"))
                 (stringp host) (not (string-blank-p host))
                 (null (url-user parsed))
                 (null (url-password parsed))
                 (not (string-match-p "[?#]" endpoint)))
      (signal 'chat-connection-profile-invalid
              '("endpoint must be an http(s) URL without credentials, query or fragment")))
    (replace-regexp-in-string "/+\\'" "" endpoint)))

(defun chat-connection-profile--positive-timeout (value field)
  "Validate and return positive timeout VALUE for FIELD."
  (unless (and (numberp value) (> value 0) (<= value 3600))
    (signal 'chat-connection-profile-invalid
            (list (format "%s must be between 0 and 3600 seconds" field))))
  value)

(defun chat-connection-profile--digest-value (profile)
  "Return deterministic non-secret digest for PROFILE."
  (secure-hash
   'sha256
   (encode-coding-string
    (prin1-to-string
     (list
      (chat-connection-profile-schema-version profile)
      (chat-connection-profile-id profile)
      (chat-connection-profile-revision profile)
      (chat-connection-profile-provider profile)
      (chat-connection-profile-protocol profile)
      (chat-connection-profile-endpoint profile)
      (chat-connection-profile-network-policy profile)
      (chat-connection-profile-proxy-mode profile)
      (chat-connection-profile-proxy-scheme profile)
      (chat-connection-profile-proxy-host profile)
      (chat-connection-profile-proxy-port profile)
      (chat-connection-profile-proxy-auth-source-host profile)
      (chat-connection-profile-tls-policy profile)
      (chat-connection-profile-auth-source-host profile)
      (chat-connection-profile-connect-timeout profile)
      (chat-connection-profile-request-timeout profile)
      (chat-connection-profile-created-at profile)
      (chat-connection-profile-updated-at profile)))
    'utf-8)))

(defun chat-connection-profile-validate (profile)
  "Validate and normalize PROFILE, then return it."
  (unless (chat-connection-profile-p profile)
    (signal 'chat-connection-profile-invalid '("not a connection profile")))
  (unless (= (or (chat-connection-profile-schema-version profile) 0)
             chat-connection-profile-schema-version)
    (signal 'chat-connection-profile-unsupported-schema
            (list (chat-connection-profile-schema-version profile))))
  (let* ((id (chat-connection-profile-id profile))
         (revision (chat-connection-profile-revision profile))
         (provider (chat-connection-profile--symbol
                    (chat-connection-profile-provider profile) "provider"))
         (protocol (chat-connection-profile--symbol
                    (chat-connection-profile-protocol profile) "protocol"))
         (endpoint (chat-connection-profile--endpoint
                    (chat-connection-profile-endpoint profile)))
         (scheme (url-type (url-generic-parse-url endpoint)))
         (network (chat-connection-profile--symbol
                   (chat-connection-profile-network-policy profile)
                   "network policy"))
         (proxy (chat-connection-profile--symbol
                 (chat-connection-profile-proxy-mode profile) "proxy mode"))
         (tls (chat-connection-profile--symbol
               (chat-connection-profile-tls-policy profile) "TLS policy"))
         (created (chat-connection-profile-created-at profile))
         (updated (chat-connection-profile-updated-at profile)))
    (unless (and (stringp id) (not (string-blank-p id))
                 (<= (length id) chat-connection-profile-id-max-chars)
                 (integerp revision) (> revision 0))
      (signal 'chat-connection-profile-invalid
              '("invalid connection profile identity")))
    (unless (memq network '(online offline))
      (signal 'chat-connection-profile-invalid '("invalid network policy")))
    (unless (memq proxy '(inherit direct explicit))
      (signal 'chat-connection-profile-invalid '("invalid proxy mode")))
    (unless (memq tls '(verify plain))
      (signal 'chat-connection-profile-invalid '("invalid TLS policy")))
    (unless (or (and (string= scheme "https") (eq tls 'verify))
                (and (string= scheme "http") (eq tls 'plain)))
      (signal 'chat-connection-profile-invalid
              '("TLS policy does not match endpoint scheme")))
    (if (eq proxy 'explicit)
        (progn
          (unless (memq (chat-connection-profile--symbol
                         (chat-connection-profile-proxy-scheme profile)
                         "proxy scheme")
                        '(http https))
            (signal 'chat-connection-profile-invalid
                    '("explicit proxy scheme must be http or https")))
          (chat-connection-profile--optional-string
           (chat-connection-profile-proxy-host profile) "proxy host")
          (unless (and (integerp (chat-connection-profile-proxy-port profile))
                       (<= 1 (chat-connection-profile-proxy-port profile) 65535))
            (signal 'chat-connection-profile-invalid '("invalid proxy port")))
          (chat-connection-profile--optional-string
           (chat-connection-profile-proxy-auth-source-host profile)
           "proxy auth-source host"))
      (when (or (chat-connection-profile-proxy-scheme profile)
                (chat-connection-profile-proxy-host profile)
                (chat-connection-profile-proxy-port profile)
                (chat-connection-profile-proxy-auth-source-host profile))
        (signal 'chat-connection-profile-invalid
                '("non-explicit proxy cannot contain proxy fields"))))
    (chat-connection-profile--optional-string
     (chat-connection-profile-auth-source-host profile) "auth-source host")
    (chat-connection-profile--positive-timeout
     (chat-connection-profile-connect-timeout profile) "connect timeout")
    (chat-connection-profile--positive-timeout
     (chat-connection-profile-request-timeout profile) "request timeout")
    (unless (and (integerp created) (integerp updated) (<= created updated))
      (signal 'chat-connection-profile-invalid '("invalid profile timestamps")))
    (setf (chat-connection-profile-provider profile) provider
          (chat-connection-profile-protocol profile) protocol
          (chat-connection-profile-endpoint profile) endpoint
          (chat-connection-profile-network-policy profile) network
          (chat-connection-profile-proxy-mode profile) proxy
          (chat-connection-profile-tls-policy profile) tls)
    (let ((expected (chat-connection-profile--digest-value profile)))
      (when (and (chat-connection-profile-digest profile)
                 (not (equal expected (chat-connection-profile-digest profile))))
        (signal 'chat-connection-profile-invalid '("profile digest mismatch")))
      (setf (chat-connection-profile-digest profile) expected))
    profile))

(cl-defun chat-connection-profile-create
    (id provider protocol endpoint
        &key (network-policy 'online) (proxy-mode 'inherit)
        proxy-scheme proxy-host proxy-port proxy-auth-source-host
        (tls-policy (if (string-prefix-p "https://" endpoint) 'verify 'plain))
        auth-source-host (connect-timeout 15) (request-timeout 60))
  "Create, persist and return a connection profile."
  (chat-connection-profile--ensure-loaded)
  (when (chat-connection-profile-get id nil)
    (signal 'chat-connection-profile-invalid
            (list (format "connection profile already exists: %s" id))))
  (when (>= (length chat-connection-profile--profiles)
            chat-connection-profile-record-limit)
    (signal 'chat-connection-profile-invalid '("connection profile limit reached")))
  (let* ((now (chat-connection-profile--timestamp))
         (profile
          (chat-connection-profile-validate
           (chat-connection-profile-create-record
            :schema-version chat-connection-profile-schema-version
            :id id :revision 1 :provider provider :protocol protocol
            :endpoint endpoint :network-policy network-policy
            :proxy-mode proxy-mode :proxy-scheme proxy-scheme
            :proxy-host proxy-host :proxy-port proxy-port
            :proxy-auth-source-host proxy-auth-source-host
            :tls-policy tls-policy :auth-source-host auth-source-host
            :connect-timeout connect-timeout :request-timeout request-timeout
            :created-at now :updated-at now))))
    (push profile chat-connection-profile--profiles)
    (chat-connection-profile--save)
    (copy-chat-connection-profile profile)))

(defun chat-connection-profile-get (id &optional error-if-missing)
  "Return a private copy of profile ID.
Signal when ERROR-IF-MISSING is non-nil and ID does not exist."
  (chat-connection-profile--ensure-loaded)
  (let ((profile (seq-find
                  (lambda (item) (equal id (chat-connection-profile-id item)))
                  chat-connection-profile--profiles)))
    (when (and error-if-missing (null profile))
      (signal 'chat-connection-profile-not-found (list id)))
    (and profile (copy-chat-connection-profile profile))))

(defun chat-connection-profile-list ()
  "Return private copies of all profiles sorted by id."
  (chat-connection-profile--ensure-loaded)
  (mapcar #'copy-chat-connection-profile
          (sort (copy-sequence chat-connection-profile--profiles)
                (lambda (left right)
                  (string< (chat-connection-profile-id left)
                           (chat-connection-profile-id right))))))

(cl-defun chat-connection-profile-update
    (id expected-revision
        &key (endpoint nil endpoint-p)
        (network-policy nil network-policy-p)
        (proxy-mode nil proxy-mode-p)
        (proxy-scheme nil proxy-scheme-p)
        (proxy-host nil proxy-host-p)
        (proxy-port nil proxy-port-p)
        (proxy-auth-source-host nil proxy-auth-source-host-p)
        (tls-policy nil tls-policy-p)
        (auth-source-host nil auth-source-host-p)
        (connect-timeout nil connect-timeout-p)
        (request-timeout nil request-timeout-p))
  "Replace mutable fields of profile ID at EXPECTED-REVISION."
  (chat-connection-profile--ensure-loaded)
  (let* ((current (chat-connection-profile-get id t))
         (stored (seq-find
                  (lambda (item) (equal id (chat-connection-profile-id item)))
                  chat-connection-profile--profiles)))
    (unless (= expected-revision (chat-connection-profile-revision current))
      (signal 'chat-connection-profile-stale-revision
              (list id expected-revision
                    (chat-connection-profile-revision current))))
    (when endpoint-p
      (setf (chat-connection-profile-endpoint current) endpoint))
    (when network-policy-p
      (setf (chat-connection-profile-network-policy current) network-policy))
    (when proxy-mode-p
      (setf (chat-connection-profile-proxy-mode current) proxy-mode)
      (unless (eq proxy-mode 'explicit)
        (setf (chat-connection-profile-proxy-scheme current) nil
              (chat-connection-profile-proxy-host current) nil
              (chat-connection-profile-proxy-port current) nil
              (chat-connection-profile-proxy-auth-source-host current) nil)))
    (when proxy-scheme-p
      (setf (chat-connection-profile-proxy-scheme current) proxy-scheme))
    (when proxy-host-p
      (setf (chat-connection-profile-proxy-host current) proxy-host))
    (when proxy-port-p
      (setf (chat-connection-profile-proxy-port current) proxy-port))
    (when proxy-auth-source-host-p
      (setf (chat-connection-profile-proxy-auth-source-host current)
            proxy-auth-source-host))
    (when tls-policy-p
      (setf (chat-connection-profile-tls-policy current) tls-policy))
    (when auth-source-host-p
      (setf (chat-connection-profile-auth-source-host current) auth-source-host))
    (when connect-timeout-p
      (setf (chat-connection-profile-connect-timeout current) connect-timeout))
    (when request-timeout-p
      (setf (chat-connection-profile-request-timeout current) request-timeout))
    (setf (chat-connection-profile-revision current) (1+ expected-revision)
          (chat-connection-profile-updated-at current)
          (chat-connection-profile--timestamp)
          (chat-connection-profile-digest current) nil)
    (chat-connection-profile-validate current)
    (setq chat-connection-profile--profiles
          (mapcar (lambda (profile)
                    (if (eq profile stored) current profile))
                  chat-connection-profile--profiles))
    (chat-connection-profile--save)
    (copy-chat-connection-profile current)))

(defun chat-connection-profile--bindable (id)
  "Return validated profile ID or nil."
  (when id
    (unless (stringp id)
      (signal 'chat-connection-profile-invalid '("profile binding must be a string")))
    (chat-connection-profile-get id t)
    id))

(defun chat-connection-profile-bind-application (id)
  "Bind profile ID as the application default, or clear with nil."
  (chat-connection-profile--ensure-loaded)
  (setq chat-connection-profile--application-default
        (chat-connection-profile--bindable id))
  (chat-connection-profile--save)
  id)

(defun chat-connection-profile-bind-provider (provider id)
  "Bind profile ID to PROVIDER, or clear that binding with nil."
  (chat-connection-profile--ensure-loaded)
  (setq provider (chat-connection-profile--symbol provider "provider"))
  (setq chat-connection-profile--provider-bindings
        (assq-delete-all provider chat-connection-profile--provider-bindings))
  (when id
    (let ((profile (chat-connection-profile-get id t)))
      (unless (eq provider (chat-connection-profile-provider profile))
        (signal 'chat-connection-profile-invalid
                '("provider binding identity mismatch")))
      (push (cons provider id) chat-connection-profile--provider-bindings)))
  (chat-connection-profile--save)
  id)

(defun chat-connection-profile-bind-session (session id)
  "Bind profile ID to SESSION, or clear that binding with nil."
  (unless (chat-session-p session)
    (signal 'chat-connection-profile-invalid '("session binding requires a session")))
  (chat-connection-profile--bindable id)
  (chat-session-metadata-set session 'connection-profile-id id)
  (chat-session-save session)
  id)

(defun chat-connection-profile--provider-default (provider)
  "Return an ephemeral profile from PROVIDER registration facts."
  (let* ((config (chat-llm-get-provider-config provider))
         (endpoint (or (plist-get config :base-url)
                       (car-safe (plist-get config :base-urls))))
         (protocol (chat-llm-provider-protocol provider))
         (tls (if (and (stringp endpoint)
                       (string-prefix-p "https://" endpoint))
                  'verify
                'plain)))
    (chat-connection-profile-validate
     (chat-connection-profile-create-record
      :schema-version chat-connection-profile-schema-version
      :id (format "provider:%s" provider) :revision 1
      :provider provider :protocol protocol :endpoint endpoint
      :network-policy 'online :proxy-mode 'inherit :tls-policy tls
      :auth-source-host (plist-get config :auth-source-host)
      :connect-timeout 15 :request-timeout 60
      :created-at 0 :updated-at 0))))

(defun chat-connection-profile--resolved (profile source)
  "Return immutable request-local facts for PROFILE selected from SOURCE."
  (list :id (chat-connection-profile-id profile)
        :revision (chat-connection-profile-revision profile)
        :digest (chat-connection-profile-digest profile)
        :source source
        :provider (chat-connection-profile-provider profile)
        :protocol (chat-connection-profile-protocol profile)
        :endpoint (chat-connection-profile-endpoint profile)
        :network-policy (chat-connection-profile-network-policy profile)
        :proxy-mode (chat-connection-profile-proxy-mode profile)
        :proxy-scheme (chat-connection-profile-proxy-scheme profile)
        :proxy-host (chat-connection-profile-proxy-host profile)
        :proxy-port (chat-connection-profile-proxy-port profile)
        :proxy-auth-source-host
        (chat-connection-profile-proxy-auth-source-host profile)
        :tls-policy (chat-connection-profile-tls-policy profile)
        :auth-source-host (chat-connection-profile-auth-source-host profile)
        :connect-timeout (chat-connection-profile-connect-timeout profile)
        :request-timeout (chat-connection-profile-request-timeout profile)))

(defun chat-connection-profile-resolve
    (provider &optional _model options session)
  "Resolve and freeze one connection profile for PROVIDER.

Selection order is run OPTIONS, SESSION, provider binding, application default,
then the provider registration baseline."
  (chat-connection-profile--ensure-loaded)
  (let* ((run-id (plist-get options :connection-profile-id))
         (session-id (and session
                          (chat-session-metadata-get
                           session 'connection-profile-id)))
         (provider-id (alist-get provider
                                 chat-connection-profile--provider-bindings))
         (selected-id (or run-id session-id provider-id
                          chat-connection-profile--application-default))
         (source (cond (run-id 'run)
                       (session-id 'session)
                       (provider-id 'provider)
                       (chat-connection-profile--application-default
                        'application)
                       (t 'provider-registration)))
         (profile (if selected-id
                      (chat-connection-profile-get selected-id t)
                    (chat-connection-profile--provider-default provider)))
         (registered-protocol (chat-llm-provider-protocol provider)))
    (unless (and (eq provider (chat-connection-profile-provider profile))
                 (eq registered-protocol
                     (chat-connection-profile-protocol profile)))
      (signal 'chat-connection-profile-invalid
              '("selected profile provider or protocol does not match request")))
    (when (eq (chat-connection-profile-network-policy profile) 'offline)
      (signal 'chat-connection-profile-offline
              (list (chat-connection-profile-id profile))))
    (chat-connection-profile--resolved profile source)))

(defun chat-connection-profile-public-facts (resolved)
  "Return bounded non-sensitive facts from RESOLVED."
  `((id . ,(plist-get resolved :id))
    (revision . ,(plist-get resolved :revision))
    (digest . ,(plist-get resolved :digest))
    (source . ,(symbol-name (plist-get resolved :source)))
    (networkPolicy . ,(symbol-name (plist-get resolved :network-policy)))
    (proxyMode . ,(symbol-name (plist-get resolved :proxy-mode)))
    (tlsPolicy . ,(symbol-name (plist-get resolved :tls-policy)))
    (connectTimeout . ,(plist-get resolved :connect-timeout))
    (requestTimeout . ,(plist-get resolved :request-timeout))))

(defun chat-connection-profile-assert-resolved
    (resolved provider protocol)
  "Validate request-local RESOLVED identity for PROVIDER and PROTOCOL."
  (unless (and (listp resolved)
               (stringp (plist-get resolved :id))
               (integerp (plist-get resolved :revision))
               (> (plist-get resolved :revision) 0)
               (stringp (plist-get resolved :digest))
               (= (length (plist-get resolved :digest)) 64)
               (eq provider (plist-get resolved :provider))
               (eq protocol (plist-get resolved :protocol))
               (memq (plist-get resolved :source)
                     '(run session provider application provider-registration))
               (memq (plist-get resolved :network-policy) '(online offline))
               (eq (plist-get resolved :network-policy) 'online)
               (memq (plist-get resolved :proxy-mode)
                     '(inherit direct explicit))
               (memq (plist-get resolved :tls-policy) '(verify plain))
               (numberp (plist-get resolved :connect-timeout))
               (> (plist-get resolved :connect-timeout) 0)
               (numberp (plist-get resolved :request-timeout))
               (> (plist-get resolved :request-timeout) 0))
    (signal 'chat-connection-profile-invalid
            '("invalid frozen connection profile")))
  resolved)

(defun chat-connection-profile-apply-provider-config (resolved config)
  "Apply request-local RESOLVED endpoint and credential source to CONFIG.

The returned provider config is a private copy.  An explicit auth-source
reference replaces provider-local key owners for this dispatch only; no secret
is resolved or retained here."
  (let ((effective (copy-tree config))
        (endpoint (plist-get resolved :endpoint))
        (auth-source-host (plist-get resolved :auth-source-host)))
    (setq effective (plist-put effective :provider
                               (plist-get resolved :provider))
          effective (plist-put effective :protocol
                               (plist-get resolved :protocol))
          effective (plist-put effective :base-url endpoint)
          effective (plist-put effective :base-urls (list endpoint))
          effective (plist-put effective :connection-profile
                               (copy-tree resolved)))
    (when auth-source-host
      (setq effective (plist-put effective :api-key nil)
            effective (plist-put effective :api-key-fn nil)
            effective (plist-put effective :auth-source-host
                                 auth-source-host)))
    effective))

(defun chat-connection-profile-proxy-url (resolved)
  "Return the explicit proxy URL for RESOLVED, or nil."
  (when (eq (plist-get resolved :proxy-mode) 'explicit)
    (format "%s://%s:%d"
            (symbol-name (plist-get resolved :proxy-scheme))
            (plist-get resolved :proxy-host)
            (plist-get resolved :proxy-port))))

(defun chat-connection-profile-proxy-credentials (resolved)
  "Resolve and return proxy credentials for RESOLVED, or nil.

The returned value is (USER . SECRET).  It is request-local and must never be
persisted, logged or projected into diagnostics."
  (when-let* ((host (plist-get resolved :proxy-auth-source-host)))
    (unless (require 'auth-source nil t)
      (signal 'chat-connection-profile-invalid
              '("auth-source is unavailable for explicit proxy")))
    (let ((result (car (auth-source-search
                        :host host :user t :require '(:user :secret) :max 1))))
      (unless result
        (signal 'chat-connection-profile-invalid
                '("explicit proxy credentials were not found")))
      (let* ((user (plist-get result :user))
             (secret-value (plist-get result :secret))
             (secret (if (functionp secret-value)
                         (funcall secret-value)
                       secret-value)))
        (unless (and (stringp user) (not (string-empty-p user))
                     (stringp secret))
          (signal 'chat-connection-profile-invalid
                  '("explicit proxy credentials are invalid")))
        (cons user secret)))))

(defun chat-connection-profile-proxy-authorization (resolved)
  "Return a Basic Proxy-Authorization value for RESOLVED, or nil."
  (when-let* ((credentials
               (chat-connection-profile-proxy-credentials resolved)))
    (concat "Basic "
            (base64-encode-string
             (concat (car credentials) ":" (cdr credentials)) t))))

(defun chat-connection-profile--to-alist (profile)
  "Return strict JSON-safe representation of PROFILE."
  `((schemaVersion . ,(chat-connection-profile-schema-version profile))
    (id . ,(chat-connection-profile-id profile))
    (revision . ,(chat-connection-profile-revision profile))
    (provider . ,(symbol-name (chat-connection-profile-provider profile)))
    (protocol . ,(symbol-name (chat-connection-profile-protocol profile)))
    (endpoint . ,(chat-connection-profile-endpoint profile))
    (networkPolicy . ,(symbol-name (chat-connection-profile-network-policy profile)))
    (proxyMode . ,(symbol-name (chat-connection-profile-proxy-mode profile)))
    (proxyScheme . ,(and (chat-connection-profile-proxy-scheme profile)
                         (symbol-name (chat-connection-profile-proxy-scheme profile))))
    (proxyHost . ,(chat-connection-profile-proxy-host profile))
    (proxyPort . ,(chat-connection-profile-proxy-port profile))
    (proxyAuthSourceHost . ,(chat-connection-profile-proxy-auth-source-host profile))
    (tlsPolicy . ,(symbol-name (chat-connection-profile-tls-policy profile)))
    (authSourceHost . ,(chat-connection-profile-auth-source-host profile))
    (connectTimeout . ,(chat-connection-profile-connect-timeout profile))
    (requestTimeout . ,(chat-connection-profile-request-timeout profile))
    (digest . ,(chat-connection-profile-digest profile))
    (createdAt . ,(chat-connection-profile-created-at profile))
    (updatedAt . ,(chat-connection-profile-updated-at profile))))

(defun chat-connection-profile--from-alist (data)
  "Decode and validate profile DATA."
  (chat-connection-profile--validate-fields
   data chat-connection-profile-fields "connection profile")
  (chat-connection-profile-validate
   (chat-connection-profile-create-record
    :schema-version (chat-connection-profile--stored-value data 'schemaVersion)
    :id (chat-connection-profile--stored-value data 'id)
    :revision (chat-connection-profile--stored-value data 'revision)
    :provider (chat-connection-profile--stored-value data 'provider)
    :protocol (chat-connection-profile--stored-value data 'protocol)
    :endpoint (chat-connection-profile--stored-value data 'endpoint)
    :network-policy (chat-connection-profile--stored-value data 'networkPolicy)
    :proxy-mode (chat-connection-profile--stored-value data 'proxyMode)
    :proxy-scheme (chat-connection-profile--stored-value data 'proxyScheme)
    :proxy-host (chat-connection-profile--stored-value data 'proxyHost)
    :proxy-port (chat-connection-profile--stored-value data 'proxyPort)
    :proxy-auth-source-host
    (chat-connection-profile--stored-value data 'proxyAuthSourceHost)
    :tls-policy (chat-connection-profile--stored-value data 'tlsPolicy)
    :auth-source-host (chat-connection-profile--stored-value data 'authSourceHost)
    :connect-timeout (chat-connection-profile--stored-value data 'connectTimeout)
    :request-timeout (chat-connection-profile--stored-value data 'requestTimeout)
    :digest (chat-connection-profile--stored-value data 'digest)
    :created-at (chat-connection-profile--stored-value data 'createdAt)
    :updated-at (chat-connection-profile--stored-value data 'updatedAt))))

(defun chat-connection-profile--binding-alist ()
  "Return sorted JSON-safe provider bindings."
  (mapcar (lambda (entry)
            `((provider . ,(symbol-name (car entry))) (profileId . ,(cdr entry))))
          (sort (copy-sequence chat-connection-profile--provider-bindings)
                (lambda (left right)
                  (string< (symbol-name (car left))
                           (symbol-name (car right)))))))

(defun chat-connection-profile--save ()
  "Atomically save all connection profiles and bindings."
  (let* ((file (expand-file-name chat-connection-profile-file))
         (directory (file-name-directory file))
         temporary)
    (make-directory directory t)
    (setq temporary
          (make-temp-file (expand-file-name ".connection-profiles-" directory)))
    (unwind-protect
        (progn
          (with-temp-file temporary
            (insert
             (json-encode
              `((schemaVersion . ,chat-connection-profile-schema-version)
                (applicationDefault . ,chat-connection-profile--application-default)
                (providerBindings . ,(vconcat
                                      (chat-connection-profile--binding-alist)))
                (profiles . ,(vconcat
                              (mapcar #'chat-connection-profile--to-alist
                                      (chat-connection-profile-list)))))))
            (insert "\n"))
          (set-file-modes temporary #o600)
          (rename-file temporary file t)
          (setq temporary nil))
      (when (and temporary (file-exists-p temporary))
        (delete-file temporary)))))

(defun chat-connection-profile--load ()
  "Load the strict profile store without rewriting invalid data."
  (if (not (and chat-connection-profile-file
                (file-readable-p chat-connection-profile-file)))
      (setq chat-connection-profile--profiles nil
            chat-connection-profile--application-default nil
            chat-connection-profile--provider-bindings nil
            chat-connection-profile--loaded-p t)
    (let* ((json-object-type 'alist)
           (json-array-type 'list)
           (json-key-type 'symbol)
           (json-false nil)
           (document (json-read-file chat-connection-profile-file)))
      (chat-connection-profile--validate-fields
       document chat-connection-profile-top-level-fields
       "connection profile store")
      (let ((schema (chat-connection-profile--stored-value
                     document 'schemaVersion)))
        (unless (= (or schema 0) chat-connection-profile-schema-version)
          (signal 'chat-connection-profile-unsupported-schema (list schema))))
      (let* ((profiles
              (mapcar #'chat-connection-profile--from-alist
                      (append (chat-connection-profile--stored-value
                               document 'profiles)
                              nil)))
             (bindings
              (mapcar
               (lambda (entry)
                 (chat-connection-profile--validate-fields
                  entry '(provider profileId) "provider binding")
                 (cons
                  (chat-connection-profile--symbol
                   (chat-connection-profile--stored-value entry 'provider)
                   "binding provider")
                  (chat-connection-profile--stored-value entry 'profileId)))
               (append (chat-connection-profile--stored-value
                        document 'providerBindings)
                       nil)))
             (application
              (chat-connection-profile--stored-value
               document 'applicationDefault))
             (ids (mapcar #'chat-connection-profile-id profiles)))
        (unless (and (<= (length profiles) chat-connection-profile-record-limit)
                     (= (length ids) (length (delete-dups (copy-sequence ids))))
                     (or (null application) (member application ids))
                     (seq-every-p (lambda (entry) (member (cdr entry) ids)) bindings)
                     (= (length bindings)
                        (length (delete-dups (mapcar #'car bindings)))))
          (signal 'chat-connection-profile-invalid
                  '("invalid connection profile store references")))
        (setq chat-connection-profile--profiles profiles
              chat-connection-profile--provider-bindings bindings
              chat-connection-profile--application-default application
              chat-connection-profile--loaded-p t)))))

(defun chat-connection-profile--ensure-loaded ()
  "Load connection profiles once."
  (unless chat-connection-profile--loaded-p
    (chat-connection-profile--load)))

(defun chat-connection-profile-reset-cache ()
  "Forget in-memory profile state so the next read reloads disk."
  (setq chat-connection-profile--loaded-p nil
        chat-connection-profile--profiles nil
        chat-connection-profile--application-default nil
        chat-connection-profile--provider-bindings nil))

(provide 'chat-connection-profile)
;;; chat-connection-profile.el ends here
