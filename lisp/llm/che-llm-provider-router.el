;;; che-llm-provider-router.el --- Service-client routing -*- lexical-binding: t -*-

;; Copyright (C) 2026 che contributors
;; License: 1PL (One Public License) - https://license.pub/1pl/

;;; Commentary:

;; This module routes already-addressed provider requests to service-owned
;; request policy.  It does not own any provider-specific URL constants.

;;; Code:

(require 'cl-lib)
(require 'seq)

(cl-defstruct (che-llm-provider-router-service
               (:constructor che-llm-provider-router--make-service)
               (:copier nil))
  name
  match-fn
  policy-fn)

(defvar che-llm-provider-router--services nil
  "Registered service clients for final-URL request policy.")

(defun che-llm-provider-router-register-service (name match-fn policy-fn)
  "Register service NAME with MATCH-FN and POLICY-FN.

MATCH-FN receives a request context plist and returns nil or a service-specific
match plist.  POLICY-FN receives the match plist and the same request context,
and returns request policy additions."
  (unless (symbolp name)
    (error "Service client name must be a symbol: %S" name))
  (unless (functionp match-fn)
    (error "Service client matcher must be callable: %S" name))
  (unless (functionp policy-fn)
    (error "Service client policy must be callable: %S" name))
  (setq che-llm-provider-router--services
        (cons
         (che-llm-provider-router--make-service
          :name name
          :match-fn match-fn
          :policy-fn policy-fn)
         (seq-remove
          (lambda (service)
            (eq (che-llm-provider-router-service-name service) name))
          che-llm-provider-router--services))))

(defun che-llm-provider-router--matches (context)
  "Return service matches for CONTEXT."
  (let (matches)
    (dolist (service che-llm-provider-router--services)
      (when-let ((match (funcall
                         (che-llm-provider-router-service-match-fn service)
                         context)))
        (push (cons service match) matches)))
    (nreverse matches)))

(defun che-llm-provider-router-route (context)
  "Return service policy for CONTEXT, nil for generic routing.

More than one matching service client is a local configuration error."
  (let ((matches (che-llm-provider-router--matches context)))
    (pcase (length matches)
      (0 nil)
      (1 (let* ((entry (car matches))
                (service (car entry))
                (match (cdr entry)))
           (funcall (che-llm-provider-router-service-policy-fn service)
                    match context)))
      (_ (error "Multiple service clients match URL: %s"
                (or (plist-get context :url) "<unknown>"))))))

(provide 'che-llm-provider-router)
;;; che-llm-provider-router.el ends here
