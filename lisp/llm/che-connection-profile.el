;;; che-connection-profile.el --- Frozen provider connection profiles -*- lexical-binding: t; -*-

;; Copyright (C) 2026 che contributors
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
(require 'che-session)

(declare-function che-llm-get-provider-config "che-llm" (symbol))
(declare-function che-llm-provider-protocol "che-llm" (provider))

(defgroup che-connection-profile nil
  "Model-provider connection profiles."
  :group 'chat)

(defconst che-connection-profile-record-limit 256)
(defconst che-connection-profile-id-max-chars 128)
(defconst che-connection-profile-string-max-chars 1024)
(defconst che-connection-profile-top-level-fields
  '(applicationDefault providerBindings profiles))
(defconst che-connection-profile-fields
  '(id revision provider protocol endpoint networkPolicy
                  proxyMode proxyScheme proxyHost proxyPort
                  proxyAuthSourceHost tlsPolicy authSourceHost connectTimeout
                  requestTimeout digest createdAt updatedAt))

(defcustom che-connection-profile-file
  (expand-file-name "connection-profiles.json" (expand-file-name "~/.che/"))
  "Application-owned connection profile file."
  :type 'file
  :group 'che-connection-profile)

(define-error 'che-connection-profile-invalid
  "Invalid chat connection profile")
(define-error 'che-connection-profile-stale-revision
  "Stale chat connection profile revision"
  'che-connection-profile-invalid)
(define-error 'che-connection-profile-not-found
  "Chat connection profile not found"
  'che-connection-profile-invalid)
(define-error 'che-connection-profile-offline
  "Chat connection profile denies network dispatch"
  'che-connection-profile-invalid)

(cl-defstruct
    (che-connection-profile
     (:constructor che-connection-profile-create-record)
     (:copier copy-che-connection-profile))
  id revision provider protocol endpoint network-policy
  proxy-mode proxy-scheme proxy-host proxy-port proxy-auth-source-host
  tls-policy auth-source-host connect-timeout request-timeout digest
  created-at updated-at)

(defvar che-connection-profile--loaded-p nil)
(defvar che-connection-profile--profiles nil)
(defvar che-connection-profile--application-default nil)
(defvar che-connection-profile--provider-bindings nil)

(defun che-connection-profile--timestamp ()
  "Return current Unix time in milliseconds."
  (round (* 1000 (float-time))))

(defun che-connection-profile--stored-value (data key)
  "Return KEY from decoded durable DATA."
  (or (cdr (assq key data))
      (cdr (assoc (symbol-name key) data))))

(defun che-connection-profile--validate-fields (data allowed label)
  "Require DATA to contain exactly ALLOWED fields for LABEL."
  (unless (and (listp data)
               (seq-every-p (lambda (entry) (consp entry)) data))
    (signal 'che-connection-profile-invalid
            (list (format "%s is not an object" label))))
  (let ((actual (mapcar (lambda (entry) (format "%s" (car entry))) data))
        (expected (mapcar #'symbol-name allowed)))
    (unless (= (length actual) (length expected))
      (signal 'che-connection-profile-invalid
              (list (format "%s has the wrong field count" label))))
    (dolist (field actual)
      (unless (member field expected)
        (signal 'che-connection-profile-invalid
                (list (format "%s has unknown field: %s" label field)))))
    (dolist (field expected)
      (unless (= 1 (cl-count field actual :test #'equal))
        (signal 'che-connection-profile-invalid
                (list (format "%s requires exactly one %s field"
                              label field))))))
  data)

(defun che-connection-profile--symbol (value field)
  "Return VALUE as a nonempty symbol for FIELD."
  (let ((result (cond ((symbolp value) value)
                      ((and (stringp value) (not (string-blank-p value)))
                       (intern value)))))
    (unless result
      (signal 'che-connection-profile-invalid
              (list (format "%s must be a symbol" field))))
    result))

(defun che-connection-profile--optional-string (value field)
  "Validate and return optional string VALUE for FIELD."
  (unless (or (null value)
              (and (stringp value) (not (string-blank-p value))
                   (<= (length value)
                       che-connection-profile-string-max-chars)
                   (not (string-match-p "[\r\n]" value))))
    (signal 'che-connection-profile-invalid
            (list (format "invalid %s" field))))
  value)

(defun che-connection-profile--endpoint (endpoint)
  "Validate and normalize ENDPOINT as an HTTP origin plus optional path."
  (che-connection-profile--optional-string endpoint "endpoint")
  (unless endpoint
    (signal 'che-connection-profile-invalid '("endpoint is required")))
  (let* ((parsed (url-generic-parse-url endpoint))
         (scheme (downcase (or (url-type parsed) "")))
         (host (url-host parsed)))
    (unless (and (member scheme '("http" "https"))
                 (stringp host) (not (string-blank-p host))
                 (null (url-user parsed))
                 (null (url-password parsed))
                 (not (string-match-p "[?#]" endpoint)))
      (signal 'che-connection-profile-invalid
              '("endpoint must be an http(s) URL without credentials, query or fragment")))
    (replace-regexp-in-string "/+\\'" "" endpoint)))

(defun che-connection-profile--positive-timeout (value field)
  "Validate and return positive timeout VALUE for FIELD."
  (unless (and (numberp value) (> value 0) (<= value 3600))
    (signal 'che-connection-profile-invalid
            (list (format "%s must be between 0 and 3600 seconds" field))))
  value)

(defun che-connection-profile--digest-value (profile)
  "Return deterministic non-secret digest for PROFILE."
  (secure-hash
   'sha256
   (encode-coding-string
    (prin1-to-string
     (list
      (che-connection-profile-id profile)
      (che-connection-profile-revision profile)
      (che-connection-profile-provider profile)
      (che-connection-profile-protocol profile)
      (che-connection-profile-endpoint profile)
      (che-connection-profile-network-policy profile)
      (che-connection-profile-proxy-mode profile)
      (che-connection-profile-proxy-scheme profile)
      (che-connection-profile-proxy-host profile)
      (che-connection-profile-proxy-port profile)
      (che-connection-profile-proxy-auth-source-host profile)
      (che-connection-profile-tls-policy profile)
      (che-connection-profile-auth-source-host profile)
      (che-connection-profile-connect-timeout profile)
      (che-connection-profile-request-timeout profile)
      (che-connection-profile-created-at profile)
      (che-connection-profile-updated-at profile)))
    'utf-8)))

(defun che-connection-profile-validate (profile)
  "Validate and normalize PROFILE, then return it."
  (unless (che-connection-profile-p profile)
    (signal 'che-connection-profile-invalid '("not a connection profile")))
  (let* ((id (che-connection-profile-id profile))
         (revision (che-connection-profile-revision profile))
         (provider (che-connection-profile--symbol
                    (che-connection-profile-provider profile) "provider"))
         (protocol (che-connection-profile--symbol
                    (che-connection-profile-protocol profile) "protocol"))
         (endpoint (che-connection-profile--endpoint
                    (che-connection-profile-endpoint profile)))
         (scheme (url-type (url-generic-parse-url endpoint)))
         (network (che-connection-profile--symbol
                   (che-connection-profile-network-policy profile)
                   "network policy"))
         (proxy (che-connection-profile--symbol
                 (che-connection-profile-proxy-mode profile) "proxy mode"))
         (tls (che-connection-profile--symbol
               (che-connection-profile-tls-policy profile) "TLS policy"))
         (created (che-connection-profile-created-at profile))
         (updated (che-connection-profile-updated-at profile)))
    (unless (and (stringp id) (not (string-blank-p id))
                 (<= (length id) che-connection-profile-id-max-chars)
                 (integerp revision) (> revision 0))
      (signal 'che-connection-profile-invalid
              '("invalid connection profile identity")))
    (unless (memq network '(online offline))
      (signal 'che-connection-profile-invalid '("invalid network policy")))
    (unless (memq proxy '(inherit direct explicit))
      (signal 'che-connection-profile-invalid '("invalid proxy mode")))
    (unless (memq tls '(verify plain))
      (signal 'che-connection-profile-invalid '("invalid TLS policy")))
    (unless (or (and (string= scheme "https") (eq tls 'verify))
                (and (string= scheme "http") (eq tls 'plain)))
      (signal 'che-connection-profile-invalid
              '("TLS policy does not match endpoint scheme")))
    (if (eq proxy 'explicit)
        (progn
          (unless (memq (che-connection-profile--symbol
                         (che-connection-profile-proxy-scheme profile)
                         "proxy scheme")
                        '(http https))
            (signal 'che-connection-profile-invalid
                    '("explicit proxy scheme must be http or https")))
          (che-connection-profile--optional-string
           (che-connection-profile-proxy-host profile) "proxy host")
          (unless (and (integerp (che-connection-profile-proxy-port profile))
                       (<= 1 (che-connection-profile-proxy-port profile) 65535))
            (signal 'che-connection-profile-invalid '("invalid proxy port")))
          (che-connection-profile--optional-string
           (che-connection-profile-proxy-auth-source-host profile)
           "proxy auth-source host"))
      (when (or (che-connection-profile-proxy-scheme profile)
                (che-connection-profile-proxy-host profile)
                (che-connection-profile-proxy-port profile)
                (che-connection-profile-proxy-auth-source-host profile))
        (signal 'che-connection-profile-invalid
                '("non-explicit proxy cannot contain proxy fields"))))
    (che-connection-profile--optional-string
     (che-connection-profile-auth-source-host profile) "auth-source host")
    (che-connection-profile--positive-timeout
     (che-connection-profile-connect-timeout profile) "connect timeout")
    (che-connection-profile--positive-timeout
     (che-connection-profile-request-timeout profile) "request timeout")
    (unless (and (integerp created) (integerp updated) (<= created updated))
      (signal 'che-connection-profile-invalid '("invalid profile timestamps")))
    (setf (che-connection-profile-provider profile) provider
          (che-connection-profile-protocol profile) protocol
          (che-connection-profile-endpoint profile) endpoint
          (che-connection-profile-network-policy profile) network
          (che-connection-profile-proxy-mode profile) proxy
          (che-connection-profile-tls-policy profile) tls)
    (let ((expected (che-connection-profile--digest-value profile)))
      (when (and (che-connection-profile-digest profile)
                 (not (equal expected (che-connection-profile-digest profile))))
        (signal 'che-connection-profile-invalid '("profile digest mismatch")))
      (setf (che-connection-profile-digest profile) expected))
    profile))

(cl-defun che-connection-profile-create
    (id provider protocol endpoint
        &key (network-policy 'online) (proxy-mode 'inherit)
        proxy-scheme proxy-host proxy-port proxy-auth-source-host
        (tls-policy (if (string-prefix-p "https://" endpoint) 'verify 'plain))
        auth-source-host (connect-timeout 15) (request-timeout 60))
  "Create, persist and return a connection profile."
  (che-connection-profile--ensure-loaded)
  (when (che-connection-profile-get id nil)
    (signal 'che-connection-profile-invalid
            (list (format "connection profile already exists: %s" id))))
  (when (>= (length che-connection-profile--profiles)
            che-connection-profile-record-limit)
    (signal 'che-connection-profile-invalid '("connection profile limit reached")))
  (let* ((now (che-connection-profile--timestamp))
         (profile
          (che-connection-profile-validate
           (che-connection-profile-create-record
            :id id :revision 1 :provider provider :protocol protocol
            :endpoint endpoint :network-policy network-policy
            :proxy-mode proxy-mode :proxy-scheme proxy-scheme
            :proxy-host proxy-host :proxy-port proxy-port
            :proxy-auth-source-host proxy-auth-source-host
            :tls-policy tls-policy :auth-source-host auth-source-host
            :connect-timeout connect-timeout :request-timeout request-timeout
            :created-at now :updated-at now))))
    (push profile che-connection-profile--profiles)
    (che-connection-profile--save)
    (copy-che-connection-profile profile)))

(defun che-connection-profile-get (id &optional error-if-missing)
  "Return a private copy of profile ID.
Signal when ERROR-IF-MISSING is non-nil and ID does not exist."
  (che-connection-profile--ensure-loaded)
  (let ((profile (seq-find
                  (lambda (item) (equal id (che-connection-profile-id item)))
                  che-connection-profile--profiles)))
    (when (and error-if-missing (null profile))
      (signal 'che-connection-profile-not-found (list id)))
    (and profile (copy-che-connection-profile profile))))

(defun che-connection-profile-list ()
  "Return private copies of all profiles sorted by id."
  (che-connection-profile--ensure-loaded)
  (mapcar #'copy-che-connection-profile
          (sort (copy-sequence che-connection-profile--profiles)
                (lambda (left right)
                  (string< (che-connection-profile-id left)
                           (che-connection-profile-id right))))))

(cl-defun che-connection-profile-update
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
  (che-connection-profile--ensure-loaded)
  (let* ((current (che-connection-profile-get id t))
         (stored (seq-find
                  (lambda (item) (equal id (che-connection-profile-id item)))
                  che-connection-profile--profiles)))
    (unless (= expected-revision (che-connection-profile-revision current))
      (signal 'che-connection-profile-stale-revision
              (list id expected-revision
                    (che-connection-profile-revision current))))
    (when endpoint-p
      (setf (che-connection-profile-endpoint current) endpoint))
    (when network-policy-p
      (setf (che-connection-profile-network-policy current) network-policy))
    (when proxy-mode-p
      (setf (che-connection-profile-proxy-mode current) proxy-mode)
      (unless (eq proxy-mode 'explicit)
        (setf (che-connection-profile-proxy-scheme current) nil
              (che-connection-profile-proxy-host current) nil
              (che-connection-profile-proxy-port current) nil
              (che-connection-profile-proxy-auth-source-host current) nil)))
    (when proxy-scheme-p
      (setf (che-connection-profile-proxy-scheme current) proxy-scheme))
    (when proxy-host-p
      (setf (che-connection-profile-proxy-host current) proxy-host))
    (when proxy-port-p
      (setf (che-connection-profile-proxy-port current) proxy-port))
    (when proxy-auth-source-host-p
      (setf (che-connection-profile-proxy-auth-source-host current)
            proxy-auth-source-host))
    (when tls-policy-p
      (setf (che-connection-profile-tls-policy current) tls-policy))
    (when auth-source-host-p
      (setf (che-connection-profile-auth-source-host current) auth-source-host))
    (when connect-timeout-p
      (setf (che-connection-profile-connect-timeout current) connect-timeout))
    (when request-timeout-p
      (setf (che-connection-profile-request-timeout current) request-timeout))
    (setf (che-connection-profile-revision current) (1+ expected-revision)
          (che-connection-profile-updated-at current)
          (che-connection-profile--timestamp)
          (che-connection-profile-digest current) nil)
    (che-connection-profile-validate current)
    (setq che-connection-profile--profiles
          (mapcar (lambda (profile)
                    (if (eq profile stored) current profile))
                  che-connection-profile--profiles))
    (che-connection-profile--save)
    (copy-che-connection-profile current)))

(defun che-connection-profile--bindable (id)
  "Return validated profile ID or nil."
  (when id
    (unless (stringp id)
      (signal 'che-connection-profile-invalid '("profile binding must be a string")))
    (che-connection-profile-get id t)
    id))

(defun che-connection-profile-bind-application (id)
  "Bind profile ID as the application default, or clear with nil."
  (che-connection-profile--ensure-loaded)
  (setq che-connection-profile--application-default
        (che-connection-profile--bindable id))
  (che-connection-profile--save)
  id)

(defun che-connection-profile-bind-provider (provider id)
  "Bind profile ID to PROVIDER, or clear that binding with nil."
  (che-connection-profile--ensure-loaded)
  (setq provider (che-connection-profile--symbol provider "provider"))
  (setq che-connection-profile--provider-bindings
        (assq-delete-all provider che-connection-profile--provider-bindings))
  (when id
    (let ((profile (che-connection-profile-get id t)))
      (unless (eq provider (che-connection-profile-provider profile))
        (signal 'che-connection-profile-invalid
                '("provider binding identity mismatch")))
      (push (cons provider id) che-connection-profile--provider-bindings)))
  (che-connection-profile--save)
  id)

(defun che-connection-profile-bind-session (session id)
  "Bind profile ID to SESSION, or clear that binding with nil."
  (unless (che-session-p session)
    (signal 'che-connection-profile-invalid '("session binding requires a session")))
  (che-connection-profile--bindable id)
  (che-session-metadata-set session 'connection-profile-id id)
  (che-session-save session)
  id)

(defun che-connection-profile--provider-default (provider)
  "Return an ephemeral profile from PROVIDER registration facts."
  (let* ((config (che-llm-get-provider-config provider))
         (endpoint (or (plist-get config :base-url)
                       (car-safe (plist-get config :base-urls))))
         (protocol (che-llm-provider-protocol provider))
         (tls (if (and (stringp endpoint)
                       (string-prefix-p "https://" endpoint))
                  'verify
                'plain)))
    (che-connection-profile-validate
     (che-connection-profile-create-record
      :id (format "provider:%s" provider) :revision 1
      :provider provider :protocol protocol :endpoint endpoint
      :network-policy 'online :proxy-mode 'inherit :tls-policy tls
      :auth-source-host (plist-get config :auth-source-host)
      :connect-timeout 15 :request-timeout 60
      :created-at 0 :updated-at 0))))

(defun che-connection-profile--resolved (profile source)
  "Return immutable request-local facts for PROFILE selected from SOURCE."
  (list :id (che-connection-profile-id profile)
        :revision (che-connection-profile-revision profile)
        :digest (che-connection-profile-digest profile)
        :source source
        :provider (che-connection-profile-provider profile)
        :protocol (che-connection-profile-protocol profile)
        :endpoint (che-connection-profile-endpoint profile)
        :network-policy (che-connection-profile-network-policy profile)
        :proxy-mode (che-connection-profile-proxy-mode profile)
        :proxy-scheme (che-connection-profile-proxy-scheme profile)
        :proxy-host (che-connection-profile-proxy-host profile)
        :proxy-port (che-connection-profile-proxy-port profile)
        :proxy-auth-source-host
        (che-connection-profile-proxy-auth-source-host profile)
        :tls-policy (che-connection-profile-tls-policy profile)
        :auth-source-host (che-connection-profile-auth-source-host profile)
        :connect-timeout (che-connection-profile-connect-timeout profile)
        :request-timeout (che-connection-profile-request-timeout profile)))

(defun che-connection-profile-resolve
    (provider &optional _model options session)
  "Resolve and freeze one connection profile for PROVIDER.

Selection order is run OPTIONS, SESSION, provider binding, application default,
then the provider registration baseline."
  (che-connection-profile--ensure-loaded)
  (let* ((run-id (plist-get options :connection-profile-id))
         (session-id (and session
                          (che-session-metadata-get
                           session 'connection-profile-id)))
         (provider-id (alist-get provider
                                 che-connection-profile--provider-bindings))
         (selected-id (or run-id session-id provider-id
                          che-connection-profile--application-default))
         (source (cond (run-id 'run)
                       (session-id 'session)
                       (provider-id 'provider)
                       (che-connection-profile--application-default
                        'application)
                       (t 'provider-registration)))
         (profile (if selected-id
                      (che-connection-profile-get selected-id t)
                    (che-connection-profile--provider-default provider)))
         (registered-protocol (che-llm-provider-protocol provider)))
    (unless (and (eq provider (che-connection-profile-provider profile))
                 (eq registered-protocol
                     (che-connection-profile-protocol profile)))
      (signal 'che-connection-profile-invalid
              '("selected profile provider or protocol does not match request")))
    (when (eq (che-connection-profile-network-policy profile) 'offline)
      (signal 'che-connection-profile-offline
              (list (che-connection-profile-id profile))))
    (che-connection-profile--resolved profile source)))

(defun che-connection-profile-public-facts (resolved)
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

(defun che-connection-profile-assert-resolved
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
    (signal 'che-connection-profile-invalid
            '("invalid frozen connection profile")))
  resolved)

(defun che-connection-profile-apply-provider-config (resolved config)
  "Apply request-local RESOLVED endpoint and credential source to CONFIG.

The returned provider config is a private copy.  An explicitly selected
profile's auth-source reference replaces provider-local key owners for this
dispatch only.  The registration baseline carries the provider's own fallback
host instead of an operator decision, so it leaves the registered key owners
and their resolution order untouched.  No secret is resolved or retained here."
  (let ((effective (copy-tree config))
        (endpoint (plist-get resolved :endpoint))
        (auth-source-host
         (unless (eq (plist-get resolved :source) 'provider-registration)
           (plist-get resolved :auth-source-host))))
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

(defun che-connection-profile-proxy-url (resolved)
  "Return the explicit proxy URL for RESOLVED, or nil."
  (when (eq (plist-get resolved :proxy-mode) 'explicit)
    (format "%s://%s:%d"
            (symbol-name (plist-get resolved :proxy-scheme))
            (plist-get resolved :proxy-host)
            (plist-get resolved :proxy-port))))

(defun che-connection-profile-proxy-credentials (resolved)
  "Resolve and return proxy credentials for RESOLVED, or nil.

The returned value is (USER . SECRET).  It is request-local and must never be
persisted, logged or projected into diagnostics."
  (when-let* ((host (plist-get resolved :proxy-auth-source-host)))
    (unless (require 'auth-source nil t)
      (signal 'che-connection-profile-invalid
              '("auth-source is unavailable for explicit proxy")))
    (let ((result (car (auth-source-search
                        :host host :user t :require '(:user :secret) :max 1))))
      (unless result
        (signal 'che-connection-profile-invalid
                '("explicit proxy credentials were not found")))
      (let* ((user (plist-get result :user))
             (secret-value (plist-get result :secret))
             (secret (if (functionp secret-value)
                         (funcall secret-value)
                       secret-value)))
        (unless (and (stringp user) (not (string-empty-p user))
                     (stringp secret))
          (signal 'che-connection-profile-invalid
                  '("explicit proxy credentials are invalid")))
        (cons user secret)))))

(defun che-connection-profile-proxy-authorization (resolved)
  "Return a Basic Proxy-Authorization value for RESOLVED, or nil."
  (when-let* ((credentials
               (che-connection-profile-proxy-credentials resolved)))
    (concat "Basic "
            (base64-encode-string
             (concat (car credentials) ":" (cdr credentials)) t))))

(defun che-connection-profile--to-alist (profile)
  "Return strict JSON-safe representation of PROFILE."
  `((id . ,(che-connection-profile-id profile))
    (revision . ,(che-connection-profile-revision profile))
    (provider . ,(symbol-name (che-connection-profile-provider profile)))
    (protocol . ,(symbol-name (che-connection-profile-protocol profile)))
    (endpoint . ,(che-connection-profile-endpoint profile))
    (networkPolicy . ,(symbol-name (che-connection-profile-network-policy profile)))
    (proxyMode . ,(symbol-name (che-connection-profile-proxy-mode profile)))
    (proxyScheme . ,(and (che-connection-profile-proxy-scheme profile)
                         (symbol-name (che-connection-profile-proxy-scheme profile))))
    (proxyHost . ,(che-connection-profile-proxy-host profile))
    (proxyPort . ,(che-connection-profile-proxy-port profile))
    (proxyAuthSourceHost . ,(che-connection-profile-proxy-auth-source-host profile))
    (tlsPolicy . ,(symbol-name (che-connection-profile-tls-policy profile)))
    (authSourceHost . ,(che-connection-profile-auth-source-host profile))
    (connectTimeout . ,(che-connection-profile-connect-timeout profile))
    (requestTimeout . ,(che-connection-profile-request-timeout profile))
    (digest . ,(che-connection-profile-digest profile))
    (createdAt . ,(che-connection-profile-created-at profile))
    (updatedAt . ,(che-connection-profile-updated-at profile))))

(defun che-connection-profile--from-alist (data)
  "Decode and validate profile DATA."
  (che-connection-profile--validate-fields
   data che-connection-profile-fields "connection profile")
  (che-connection-profile-validate
   (che-connection-profile-create-record
    :id (che-connection-profile--stored-value data 'id)
    :revision (che-connection-profile--stored-value data 'revision)
    :provider (che-connection-profile--stored-value data 'provider)
    :protocol (che-connection-profile--stored-value data 'protocol)
    :endpoint (che-connection-profile--stored-value data 'endpoint)
    :network-policy (che-connection-profile--stored-value data 'networkPolicy)
    :proxy-mode (che-connection-profile--stored-value data 'proxyMode)
    :proxy-scheme (che-connection-profile--stored-value data 'proxyScheme)
    :proxy-host (che-connection-profile--stored-value data 'proxyHost)
    :proxy-port (che-connection-profile--stored-value data 'proxyPort)
    :proxy-auth-source-host
    (che-connection-profile--stored-value data 'proxyAuthSourceHost)
    :tls-policy (che-connection-profile--stored-value data 'tlsPolicy)
    :auth-source-host (che-connection-profile--stored-value data 'authSourceHost)
    :connect-timeout (che-connection-profile--stored-value data 'connectTimeout)
    :request-timeout (che-connection-profile--stored-value data 'requestTimeout)
    :digest (che-connection-profile--stored-value data 'digest)
    :created-at (che-connection-profile--stored-value data 'createdAt)
    :updated-at (che-connection-profile--stored-value data 'updatedAt))))

(defun che-connection-profile--binding-alist ()
  "Return sorted JSON-safe provider bindings."
  (mapcar (lambda (entry)
            `((provider . ,(symbol-name (car entry))) (profileId . ,(cdr entry))))
          (sort (copy-sequence che-connection-profile--provider-bindings)
                (lambda (left right)
                  (string< (symbol-name (car left))
                           (symbol-name (car right)))))))

(defun che-connection-profile--save ()
  "Atomically save all connection profiles and bindings."
  (let* ((file (expand-file-name che-connection-profile-file))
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
              `((applicationDefault . ,che-connection-profile--application-default)
                (providerBindings . ,(vconcat
                                      (che-connection-profile--binding-alist)))
                (profiles . ,(vconcat
                              (mapcar #'che-connection-profile--to-alist
                                      (che-connection-profile-list)))))))
            (insert "\n"))
          (set-file-modes temporary #o600)
          (rename-file temporary file t)
          (setq temporary nil))
      (when (and temporary (file-exists-p temporary))
        (delete-file temporary)))))

(defun che-connection-profile--load ()
  "Load the strict profile store without rewriting invalid data."
  (if (not (and che-connection-profile-file
                (file-readable-p che-connection-profile-file)))
      (setq che-connection-profile--profiles nil
            che-connection-profile--application-default nil
            che-connection-profile--provider-bindings nil
            che-connection-profile--loaded-p t)
    (let* ((json-object-type 'alist)
           (json-array-type 'list)
           (json-key-type 'symbol)
           (json-false nil)
           (document (json-read-file che-connection-profile-file)))
      (che-connection-profile--validate-fields
       document che-connection-profile-top-level-fields
       "connection profile store")
      (let* ((profiles
              (mapcar #'che-connection-profile--from-alist
                      (append (che-connection-profile--stored-value
                               document 'profiles)
                              nil)))
             (bindings
              (mapcar
               (lambda (entry)
                 (che-connection-profile--validate-fields
                  entry '(provider profileId) "provider binding")
                 (cons
                  (che-connection-profile--symbol
                   (che-connection-profile--stored-value entry 'provider)
                   "binding provider")
                  (che-connection-profile--stored-value entry 'profileId)))
               (append (che-connection-profile--stored-value
                        document 'providerBindings)
                       nil)))
             (application
              (che-connection-profile--stored-value
               document 'applicationDefault))
             (ids (mapcar #'che-connection-profile-id profiles)))
        (unless (and (<= (length profiles) che-connection-profile-record-limit)
                     (= (length ids) (length (delete-dups (copy-sequence ids))))
                     (or (null application) (member application ids))
                     (seq-every-p (lambda (entry) (member (cdr entry) ids)) bindings)
                     (= (length bindings)
                        (length (delete-dups (mapcar #'car bindings)))))
          (signal 'che-connection-profile-invalid
                  '("invalid connection profile store references")))
        (setq che-connection-profile--profiles profiles
              che-connection-profile--provider-bindings bindings
              che-connection-profile--application-default application
              che-connection-profile--loaded-p t)))))

(defun che-connection-profile--ensure-loaded ()
  "Load connection profiles once."
  (unless che-connection-profile--loaded-p
    (che-connection-profile--load)))

(defun che-connection-profile-reset-cache ()
  "Forget in-memory profile state so the next read reloads disk."
  (setq che-connection-profile--loaded-p nil
        che-connection-profile--profiles nil
        che-connection-profile--application-default nil
        che-connection-profile--provider-bindings nil))

(provide 'che-connection-profile)
;;; che-connection-profile.el ends here
