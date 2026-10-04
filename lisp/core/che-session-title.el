;;; che-session-title.el --- Automatic session titles -*- lexical-binding: t -*-

;; Copyright (C) 2026 che contributors
;; License: 1PL (One Public License) - https://license.pub/1pl/

;;; Commentary:

;; Anonymous sessions receive one short title after their first completed
;; model run.  Title generation is deliberately separate from the Agent run:
;; it cannot alter the transcript, consume a tool step, or turn a naming
;; failure into a task failure.

;;; Code:

(require 'cl-lib)
(require 'seq)
(require 'subr-x)
(require 'che-session)
(require 'che-model-runtime)
(require 'che-model-event)
(require 'che-log)

(defgroup che-session-title nil
  "Automatic naming for anonymous chat sessions."
  :group 'che-session)

(defcustom che-session-title-max-width 48
  "Maximum display width of an automatically generated session title."
  :type 'integer
  :group 'che-session-title)

(defcustom che-session-title-max-source-width 2000
  "Maximum first-message width sent to the title request."
  :type 'integer
  :group 'che-session-title)

(defcustom che-session-title-timeout 30
  "Timeout in seconds for the independent title request."
  :type 'integer
  :group 'che-session-title)

(defcustom che-session-title-max-attempts 2
  "Maximum title requests allowed for one anonymous session."
  :type 'integer
  :group 'che-session-title)

(defun che-session-title--state (session)
  "Return SESSION's automatic-title state as a symbol."
  (let ((state (che-session-metadata-get session 'auto-title-state)))
    (cond ((symbolp state) state)
          ((stringp state) (intern state))
          (t 'pending))))

(defun che-session-title--attempts (session)
  "Return the number of title requests made for SESSION."
  (let ((attempts (che-session-metadata-get session 'auto-title-attempts)))
    (if (and (integerp attempts) (>= attempts 0)) attempts 0)))

(defun che-session-title--request-live-p (session)
  "Return non-nil when SESSION has a non-stale title request in flight."
  (when (eq (che-session-title--state session) 'requesting)
    (let ((requested-at
           (che-session-metadata-get session 'auto-title-requested-at)))
      (when (numberp requested-at)
        (let ((age (- (float-time) requested-at)))
          (and (>= age 0)
               (< age che-session-title-timeout)))))))

(defun che-session-title--first-user-text (session)
  "Return the first non-empty user text in SESSION, or nil."
  (when-let* ((message
               (seq-find
                (lambda (candidate)
                  (and (eq (che-message-role candidate) :user)
                       (not (string-blank-p
                             (or (che-message-content candidate) "")))))
                (che-session-messages session))))
    (truncate-string-to-width
     (string-trim (che-message-content message))
     che-session-title-max-source-width nil nil t)))

(defun che-session-title--planning-source (session)
  "Return the owned preparation head, which never authorizes a request."
  (let* ((key (che-session--authority-key session))
         (store (che-session-store-get (car key) (cdr key)))
         (predecessor (and store (che-session--owned-predecessor store))))
    (if predecessor
        (plist-get (che-session-store-candidate-sealed predecessor) :session)
      session)))

(defun che-session-title-needed-p (session)
  "Return whether the owned head needs naming, including queued manual intent."
  (condition-case nil
      (let ((source (che-session-title--planning-source session)))
    (and (che-session-anonymous-p source)
         (che-session-title--first-user-text source)
         (< (che-session-title--attempts source) che-session-title-max-attempts)
         (not (che-session-title--request-live-p source))))
    (error nil)))

(defun che-session-title--normalize (value)
  "Return VALUE as a safe bounded one-line title, or nil."
  (when (stringp value)
    (let* ((line (car (seq-filter
                       (lambda (candidate)
                         (not (string-blank-p candidate)))
                       (split-string value "[\n\r]+"))))
           (plain (and line (string-trim line)))
           (plain (and plain
                       (replace-regexp-in-string
                        "\\`[Tt]itle[[:space:]]*:[[:space:]]*" "" plain)))
           (plain (and plain
                       (string-trim plain
                                    "[[:space:]#>*`_\"'-]+"
                                    "[[:space:]#>*`_\"']+")))
           (plain (and plain
                       (replace-regexp-in-string
                        "\\`[Tt]itle[[:space:]]*:[[:space:]]*" "" plain)))
           (plain (and plain
                       (string-trim plain
                                    "[[:space:]#>*`_\"'-]+"
                                    "[[:space:]#>*`_\"']+")))
           (bounded (and plain
                         (truncate-string-to-width
                          plain che-session-title-max-width nil nil t))))
      (and bounded (not (string-blank-p bounded)) bounded))))

(defun che-session-title--current-p (session request-id)
  "Return whether REQUEST-ID still owns the latest prepared title state."
  (let ((source (che-session-title--planning-source session)))
    (and (che-session-anonymous-p source)
         (eq (che-session-title--state source) 'requesting)
         (equal request-id
                (che-session-metadata-get source 'auto-title-request-id)))))

(defun che-session-title--finish (session request-id title callback deadline owner-key)
  "Publish one owned title result; resume on settlement during publication CAS.
Never dispatch another model request, and never overwrite a newer intent."
  (let* ((key (che-session--authority-key session))
         (store (che-session-store-get (car key) (cdr key))))
    (cond
     ((or (not (equal key owner-key)) (null store)
          (che-session-store-frozen-p store)) nil)
     ((che-session-store-publication store)
      (when (< (float-time) deadline)
        (che-session-store-handle-then
         (che-session-store-candidate-handle (che-session-store-publication store))
         (lambda (handle)
           (when (and (che-session-store-handle-published-p handle)
                      (< (float-time) deadline))
             (che-session-title--finish
              session request-id title callback deadline owner-key))))))
     (t
      (condition-case err
          (when (che-session-title--current-p session request-id)
            (if title
                (che-session-set-name session title 'automatic callback)
              (che-session-update-metadata-async
               session '((auto-title-state . failed) (auto-title-requested-at))
               '(auto-title-request-id))))
        (error (che-log "[Session] Automatic title publication refused: %s"
                        (error-message-string err))))))))

(defun che-session-title--request-messages (source)
  "Return the isolated title-generation messages for SOURCE."
  (list
   (make-che-message
    :id (che-session-new-message-id "title-system")
    :role :system
    :content
    (format
     (concat "Create a concise title for this chat. Use the user's language. "
             "Return plain text only: one line, no quotes, no Markdown, no "
             "explanation, at most %d display characters.")
     che-session-title-max-width))
   (make-che-message
    :id (che-session-new-message-id "title-user")
    :role :user
    :content source)))

(defun che-session-title-request (session provider model &optional callback)
  "Admit a bounded title request through SESSION's ordered writer.
Return the storage admission handle, or nil when no request is needed.
PROVIDER and MODEL remain the exact completed-run route.  Dispatch happens
only after the request marker commits; CALLBACK runs only after name ACK."
  (unless (or (null callback) (functionp callback))
    (error "Invalid automatic title callback"))
  (when (che-session-title-needed-p session)
    (let* ((head (che-session-title--planning-source session))
           (source (copy-sequence (che-session-title--first-user-text head)))
           (model (copy-sequence model))
           (owner-key (che-session--authority-key session))
           (attempt (1+ (che-session-title--attempts head)))
           (request-id (che-session-new-message-id "title-request"))
           settled)
      (che-session-update-metadata-async
       session (list (cons 'auto-title-attempts attempt)
                     (cons 'auto-title-requested-at (float-time))
                     (cons 'auto-title-request-id request-id)
                     (cons 'auto-title-state 'requesting)) nil
       (lambda (_value _handle)
         (when (che-session-title--current-p session request-id)
           (condition-case err
               (che-model-request-events
                provider (che-session-title--request-messages source)
                (lambda (event)
                  (when (and (not settled)
                             (memq (che-model-event-type event) '(completed error)))
                    (setq settled t)
                    (che-session-title--finish
                     session request-id
                     (and (eq (che-model-event-type event) 'completed)
                          (che-session-title--normalize
                           (plist-get (plist-get (che-model-event-payload event) :result)
                                      :content)))
                     callback (+ (float-time) che-session-title-timeout) owner-key)))
                (list :model model :max-tokens 64
                      :timeout che-session-title-timeout :stream nil
                      :purpose 'session-title :connection-session session))
             (error
              (unless settled
                (setq settled t)
                (che-session-title--finish
                 session request-id nil nil (+ (float-time) che-session-title-timeout) owner-key))
              (che-log "[Session] Automatic title dispatch failed: %s"
                       (error-message-string err))))))))))

(provide 'che-session-title)
;;; che-session-title.el ends here
