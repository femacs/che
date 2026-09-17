;;; chat-llm-request.el --- Canonical LLM request envelopes -*- lexical-binding: t -*-

;; Copyright (C) 2026 chat.el contributors
;; License: 1PL (One Public License) - https://license.pub/1pl/

;;; Commentary:

;; This module owns transient request envelopes shared by LLM transports.

;;; Code:

(require 'cl-lib)
(require 'json)
(require 'seq)
(require 'subr-x)

(defvar chat-version)

(defconst chat-llm-request--reserved-extra-headers
  '("content-type" "user-agent" "authorization" "x-api-key"
    "anthropic-version")
  "Headers provider extra configuration is not allowed to own.")

(defvar chat-llm-request--service-reserved-extra-headers nil
  "Service-owned headers provider extra configuration is not allowed to own.")

(defconst chat-llm-request--canonical-header-names
  '(("content-type" . "Content-Type")
    ("user-agent" . "User-Agent")
    ("authorization" . "Authorization")
    ("x-api-key" . "x-api-key")
    ("anthropic-version" . "anthropic-version"))
  "Preferred spelling for headers owned by request or protocol layers.")

(defun chat-llm-request-register-reserved-extra-headers (headers)
  "Reserve service-owned HEADERS from provider extra configuration."
  (dolist (header headers)
    (unless (chat-llm-request--header-token-p header)
      (error "invalid reserved request header name: %s" header))
    (push (downcase header) chat-llm-request--service-reserved-extra-headers))
  (setq chat-llm-request--service-reserved-extra-headers
        (delete-dups chat-llm-request--service-reserved-extra-headers)))

(cl-defstruct (chat-llm-request-envelope
               (:constructor chat-llm-request--make-envelope)
               (:copier nil))
  provider
  model
  protocol
  url
  method
  headers
  body-bytes
  timeout
  transport-policy
  identity
  connection-public-facts)

(defun chat-llm-request--user-agent ()
  "Return the canonical chat.el user agent."
  (unless (boundp 'chat-version)
    (error "chat-version is not loaded before request preparation"))
  (format "chat.el/%s" chat-version))

(defun chat-llm-request--header-token-p (value)
  "Return non-nil when VALUE is a valid HTTP header token."
  (and (stringp value)
       (string-match-p "\\`[!#$%&'*+.^_`|~0-9A-Za-z-]+\\'" value)))

(defun chat-llm-request--header-clean-p (value)
  "Return non-nil when VALUE contains no prohibited header bytes."
  (not (string-match-p "[\r\n\0]" (format "%s" value))))

(defun chat-llm-request--canonical-header-name (name)
  "Return the preferred spelling for header NAME."
  (or (cdr (assoc (downcase name) chat-llm-request--canonical-header-names))
      name))

(defun chat-llm-request--normalize-header (header source)
  "Return normalized HEADER from SOURCE."
  (unless (and (consp header)
               (stringp (car header)))
    (error "invalid request header: %S" header))
  (let* ((name (car header))
         (value (cdr header))
         (lower (downcase name)))
    (unless (chat-llm-request--header-token-p name)
      (error "invalid request header name: %s" name))
    (unless (and (chat-llm-request--header-clean-p name)
                 (chat-llm-request--header-clean-p value))
      (error "invalid request header value for %s" name))
    (when (and (eq source 'extra)
               (member lower
                       (append chat-llm-request--reserved-extra-headers
                               chat-llm-request--service-reserved-extra-headers)))
      (error "reserved request header cannot be set by provider config: %s"
             name))
    (cons (chat-llm-request--canonical-header-name name)
          (format "%s" value))))

(defun chat-llm-request--put-header (table out header source)
  "Insert HEADER from SOURCE into TABLE and OUT.

Returns the updated OUT list."
  (let* ((normalized (chat-llm-request--normalize-header header source))
         (lower (downcase (car normalized)))
         (previous (gethash lower table)))
    (cond
     ((null previous)
      (puthash lower normalized table)
      (append out (list normalized)))
     ((equal (cdr previous) (cdr normalized))
      out)
     (t
      (error "conflicting request header values for %s" (car normalized))))))

(defun chat-llm-request-canonical-headers
    (&optional auth-headers extra-headers service-headers)
  "Return canonical headers from AUTH-HEADERS, EXTRA-HEADERS and SERVICE-HEADERS."
  (let ((table (make-hash-table :test 'equal))
        (out nil))
    (dolist (header `(("Content-Type" . "application/json")
                      ("User-Agent" . ,(chat-llm-request--user-agent))))
      (setq out (chat-llm-request--put-header table out header 'core)))
    (dolist (header auth-headers)
      (setq out (chat-llm-request--put-header table out header 'auth)))
    (dolist (header extra-headers)
      (setq out (chat-llm-request--put-header table out header 'extra)))
    (dolist (header service-headers)
      (setq out (chat-llm-request--put-header table out header 'service)))
    out))

(defun chat-llm-request-encode-body (body)
  "Return BODY JSON encoded exactly once as UTF-8 bytes."
  (let ((json-text (json-encode body)))
    (if (multibyte-string-p json-text)
        (encode-coding-string json-text 'utf-8)
      json-text)))

(defun chat-llm-request-build-envelope (&rest properties)
  "Build a transient immutable-by-convention request envelope."
  (let ((provider (plist-get properties :provider))
        (model (plist-get properties :model))
        (protocol (plist-get properties :protocol))
        (url (plist-get properties :url))
        (headers (plist-get properties :headers))
        (body (plist-get properties :body))
        (timeout (plist-get properties :timeout))
        (transport-policy (plist-get properties :transport-policy))
        (identity (plist-get properties :identity))
        (connection-public-facts
         (plist-get properties :connection-public-facts)))
    (unless (and (symbolp provider) provider)
      (error "Request envelope requires a concrete provider"))
    (unless (and (stringp model) (not (string-empty-p model)))
      (error "Request envelope requires a concrete model"))
    (unless (and (stringp url) (not (string-empty-p url)))
      (error "Request envelope requires a final URL"))
    (chat-llm-request--make-envelope
     :provider provider
     :model model
     :protocol protocol
     :url url
     :method "POST"
     :headers (copy-tree headers)
     :body-bytes (copy-sequence body)
     :timeout timeout
     :transport-policy (copy-tree transport-policy)
     :identity (copy-tree identity)
     :connection-public-facts (copy-tree connection-public-facts))))

(defun chat-llm-request-body-text (envelope)
  "Return ENVELOPE body bytes decoded as UTF-8 text."
  (decode-coding-string
   (chat-llm-request-envelope-body-bytes envelope)
   'utf-8))

(defun chat-llm-request-header-value (envelope name)
  "Return ENVELOPE header NAME, matched case-insensitively."
  (cdr (seq-find
        (lambda (header)
          (string= (downcase (car header)) (downcase name)))
        (chat-llm-request-envelope-headers envelope))))

(provide 'chat-llm-request)
;;; chat-llm-request.el ends here
