;;; che-model-selection.el --- Delayed model selection state -*- lexical-binding: t; -*-

;; Copyright (C) 2026 che contributors
;; License: 1PL (One Public License) - https://license.pub/1pl/

;;; Commentary:

;; A chat has three model identities: the active target used by requests,
;; the prepared target shown at the prompt, and an optional pending switch
;; waiting for a request boundary.  Keeping them separate lets a reader
;; choose or command a new model without mutating a request already in flight.

;;; Code:

(require 'cl-lib)
(require 'subr-x)
(require 'che-session)
(require 'che-llm)

(cl-defstruct che-model-target provider model)

(defconst che-model-selection-metadata-key 'modelSelection
  "Session metadata key for prepared and pending model state.")

(defun che-model-selection--provider (value)
  "Return VALUE as a provider symbol, or nil."
  (cond ((symbolp value) value)
        ((and (stringp value) (not (string-empty-p value))) (intern value))
        (t nil)))

(defun che-model-selection-target (provider &optional model)
  "Return a validated concrete target for PROVIDER and MODEL."
  (setq provider (che-model-selection--provider provider))
  (let ((config (and provider (che-llm-get-provider-config provider))))
    (unless config
      (user-error "Unknown provider: %s" provider))
    (setq model (or model (plist-get config :model)))
    (unless (and (stringp model) (not (string-empty-p model)))
      (user-error "Provider %s has no concrete model" provider))
    (when (and (che-llm-provider-models provider)
               (not (member model (che-llm-provider-models provider))))
      (user-error "Provider %s does not serve model %s" provider model))
    (let* ((route (che-llm-resolve-selection-target provider model))
           (concrete-provider (plist-get route :provider))
           (concrete-model (plist-get route :model)))
      (unless (che-llm-get-provider-config concrete-provider)
        (user-error "Unknown concrete provider: %s" concrete-provider))
      (when (and (che-llm-provider-models concrete-provider)
                 (not (member concrete-model
                              (che-llm-provider-models concrete-provider))))
        (user-error "Provider %s does not serve model %s"
                    concrete-provider concrete-model))
      (condition-case err
          (che-model-capabilities-validate-configuration
           concrete-provider concrete-model)
        (error
         (user-error "Invalid configuration for %s/%s: %s"
                     concrete-provider concrete-model
                     (error-message-string err))))
      (make-che-model-target :provider concrete-provider
                              :model concrete-model))))

(defun che-model-selection-unavailable-reason (provider &optional model)
  "Return why PROVIDER and MODEL cannot be prepared, or nil when they can.

The preflight a request runs is the one a menu asks, so a target it refuses is
one no reader can use.  Offering it anyway turns a configuration gap into a
click that does nothing; naming it turns the same gap into something the reader
can go and fix."
  (condition-case err
      (progn (che-model-selection-target provider model) nil)
    (error (error-message-string err))))

(defun che-model-selection-target-equal-p (left right)
  "Return non-nil when LEFT and RIGHT name the same provider and model."
  (and (che-model-target-p left)
       (che-model-target-p right)
       (eq (che-model-target-provider left)
           (che-model-target-provider right))
       (equal (che-model-target-model left)
              (che-model-target-model right))))

(defun che-model-selection--target-to-alist (target)
  "Encode TARGET for session metadata."
  `((provider . ,(symbol-name (che-model-target-provider target)))
    (model . ,(che-model-target-model target))))

(defun che-model-selection--target-from-alist (value)
  "Decode a model target from metadata VALUE, or nil."
  (when (listp value)
    (let ((provider (che-model-selection--provider
                     (alist-get 'provider value)))
          (model (alist-get 'model value)))
      (when (and provider (stringp model) (not (string-empty-p model)))
        (make-che-model-target :provider provider :model model)))))

(defun che-model-selection-active (session)
  "Return SESSION's concrete active request target."
  (che-model-selection-target
   (che-session-model-id session)
   (che-session-model-name session)))

(defun che-model-selection--state (session)
  "Return SESSION's model-selection metadata alist."
  (let ((state (che-session-metadata-get
                session che-model-selection-metadata-key)))
    (and (listp state) state)))

(defun che-model-selection-prepared (session)
  "Return SESSION's prepared target, falling back to its active target."
  (or (che-model-selection--target-from-alist
       (alist-get 'prepared (che-model-selection--state session)))
      (che-model-selection-active session)))

(defun che-model-selection-pending (session)
  "Return SESSION's pending switch record, or nil."
  (let ((pending (alist-get 'pending (che-model-selection--state session))))
    (and (listp pending) pending)))

(defun che-model-selection-pending-target (session)
  "Return the target of SESSION's pending switch, or nil."
  (che-model-selection--target-from-alist
   (che-model-selection-pending session)))

(defun che-model-selection-dirty-p (session)
  "Return non-nil when SESSION's prompt target is not active yet."
  (not (che-model-selection-target-equal-p
        (che-model-selection-active session)
        (che-model-selection-prepared session))))

(defun che-model-selection--save-state (session prepared pending)
  "Persist PREPARED and PENDING selection state for SESSION."
  (che-session-metadata-set
   session che-model-selection-metadata-key
   (delq nil
         (list (cons 'prepared
                     (che-model-selection--target-to-alist prepared))
               (and pending (cons 'pending pending)))))
  (setf (che-session-updated-at session) (current-time))
  (when (and (boundp 'che-session-auto-save) che-session-auto-save)
    (che-session-save-state session))
  prepared)

(defun che-model-selection-prepare (session target &optional keep-pending)
  "Prepare TARGET for SESSION without changing its active target.
Unless KEEP-PENDING is non-nil, an earlier commanded switch is superseded."
  (che-model-selection--save-state
   session target
   (and keep-pending (che-model-selection-pending session))))

(defun che-model-selection-request (session target source)
  "Prepare TARGET and create SESSION's pending switch from SOURCE."
  (let ((pending
         `((id . ,(che-session-new-message-id "model-switch"))
           (provider . ,(symbol-name (che-model-target-provider target)))
           (model . ,(che-model-target-model target))
           (source . ,(symbol-name source))
           (requestedAt . ,(format-time-string "%Y-%m-%dT%H:%M:%S%z")))))
    (che-model-selection--save-state session target pending)
    pending))

(defun che-model-selection-activate (session target &optional operation-id)
  "Make TARGET active for SESSION and return a matching pending record.

When OPERATION-ID is non-nil, consume pending state only when its identifier
matches.  This prevents a late event from consuming a newer request for the
same target.

A prepared target newer than TARGET is preserved.  This matters for queued
messages: each one owns the model captured when it was sent, while the prompt
may already be preparing a later message for another model."
  (let* ((prepared (che-model-selection-prepared session))
         (pending (che-model-selection-pending session))
         (pending-target (che-model-selection--target-from-alist pending))
         (consumed (and (or (null operation-id)
                            (equal operation-id (alist-get 'id pending)))
                        (che-model-selection-target-equal-p
                         target pending-target)
                        pending)))
    (setf (che-session-model-id session) (che-model-target-provider target)
          (che-session-model-name session) (che-model-target-model target))
    (che-model-selection--save-state
     session
     (if (or consumed
             (che-model-selection-target-equal-p prepared target))
         target
       prepared)
     (unless consumed pending))
    consumed))

(provide 'che-model-selection)
;;; che-model-selection.el ends here
