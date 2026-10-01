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

(defun che-session-title-needed-p (session)
  "Return non-nil when SESSION should make an automatic title request."
  (and (che-session-anonymous-p session)
       (che-session-title--first-user-text session)
       (< (che-session-title--attempts session)
          che-session-title-max-attempts)
       (not (che-session-title--request-live-p session))))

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

(defun che-session-title--save-state (session state)
  "Persist automatic title STATE for SESSION."
  (che-session-metadata-set session 'auto-title-state state)
  (unless (eq state 'requesting)
    (che-session-metadata-set session 'auto-title-requested-at nil))
  (when che-session-auto-save
    (che-session-save-state session)))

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
  "Request and apply a title for anonymous SESSION.

PROVIDER and MODEL are the exact route used by the completed first run.
CALLBACK receives the applied title.  The request is isolated from the
conversation and returns its asynchronous transport handle, or nil when no
request is needed or dispatch fails synchronously."
  (when (che-session-title-needed-p session)
    (let* ((source (che-session-title--first-user-text session))
           (attempt (1+ (che-session-title--attempts session))))
      (che-session-metadata-set session 'auto-title-attempts attempt)
      (che-session-metadata-set session 'auto-title-requested-at (float-time))
      (che-session-title--save-state session 'requesting)
      (condition-case err
          (che-model-request-events
           provider
           (che-session-title--request-messages source)
           (lambda (model-event)
             (pcase (che-model-event-type model-event)
               ('completed
                (let* ((payload (che-model-event-payload model-event))
                       (response (plist-get payload :result))
                       (title (che-session-title--normalize
                               (plist-get response :content))))
                  (cond
                   ((not (che-session-anonymous-p session))
                    (che-session-title--save-state session 'complete))
                   (title
                    (che-session-set-name session title 'automatic)
                    (when callback (funcall callback title)))
                   (t
                    (che-session-title--save-state session 'failed)))))
               ('error
                (che-session-title--save-state session 'failed))))
           (list :model model
                 :max-tokens 64
                 :timeout che-session-title-timeout
                 :stream nil
                 :connection-session session))
        (error
         (che-session-title--save-state session 'failed)
         (che-log "[Session] Automatic title dispatch failed: %s"
                   (error-message-string err))
         nil)))))

(provide 'che-session-title)
;;; che-session-title.el ends here
