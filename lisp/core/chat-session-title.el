;;; chat-session-title.el --- Automatic session titles -*- lexical-binding: t -*-

;; Copyright (C) 2026 chat.el contributors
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
(require 'chat-session)
(require 'chat-model-runtime)
(require 'chat-model-event)
(require 'chat-log)

(defgroup chat-session-title nil
  "Automatic naming for anonymous chat sessions."
  :group 'chat-session)

(defcustom chat-session-title-max-width 48
  "Maximum display width of an automatically generated session title."
  :type 'integer
  :group 'chat-session-title)

(defcustom chat-session-title-max-source-width 2000
  "Maximum first-message width sent to the title request."
  :type 'integer
  :group 'chat-session-title)

(defcustom chat-session-title-timeout 30
  "Timeout in seconds for the independent title request."
  :type 'integer
  :group 'chat-session-title)

(defcustom chat-session-title-max-attempts 2
  "Maximum title requests allowed for one anonymous session."
  :type 'integer
  :group 'chat-session-title)

(defun chat-session-title--state (session)
  "Return SESSION's automatic-title state as a symbol."
  (let ((state (chat-session-metadata-get session 'auto-title-state)))
    (cond ((symbolp state) state)
          ((stringp state) (intern state))
          (t 'pending))))

(defun chat-session-title--attempts (session)
  "Return the number of title requests made for SESSION."
  (let ((attempts (chat-session-metadata-get session 'auto-title-attempts)))
    (if (and (integerp attempts) (>= attempts 0)) attempts 0)))

(defun chat-session-title--request-live-p (session)
  "Return non-nil when SESSION has a non-stale title request in flight."
  (when (eq (chat-session-title--state session) 'requesting)
    (let ((requested-at
           (chat-session-metadata-get session 'auto-title-requested-at)))
      (when (numberp requested-at)
        (let ((age (- (float-time) requested-at)))
          (and (>= age 0)
               (< age chat-session-title-timeout)))))))

(defun chat-session-title--first-user-text (session)
  "Return the first non-empty user text in SESSION, or nil."
  (when-let* ((message
               (seq-find
                (lambda (candidate)
                  (and (eq (chat-message-role candidate) :user)
                       (not (string-blank-p
                             (or (chat-message-content candidate) "")))))
                (chat-session-messages session))))
    (truncate-string-to-width
     (string-trim (chat-message-content message))
     chat-session-title-max-source-width nil nil t)))

(defun chat-session-title-needed-p (session)
  "Return non-nil when SESSION should make an automatic title request."
  (and (chat-session-anonymous-p session)
       (chat-session-title--first-user-text session)
       (< (chat-session-title--attempts session)
          chat-session-title-max-attempts)
       (not (chat-session-title--request-live-p session))))

(defun chat-session-title--normalize (value)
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
                          plain chat-session-title-max-width nil nil t))))
      (and bounded (not (string-blank-p bounded)) bounded))))

(defun chat-session-title--save-state (session state)
  "Persist automatic title STATE for SESSION."
  (chat-session-metadata-set session 'auto-title-state state)
  (unless (eq state 'requesting)
    (chat-session-metadata-set session 'auto-title-requested-at nil))
  (when chat-session-auto-save
    (chat-session-save session)))

(defun chat-session-title--request-messages (source)
  "Return the isolated title-generation messages for SOURCE."
  (list
   (make-chat-message
    :id (chat-session-new-message-id "title-system")
    :role :system
    :content
    (format
     (concat "Create a concise title for this chat. Use the user's language. "
             "Return plain text only: one line, no quotes, no Markdown, no "
             "explanation, at most %d display characters.")
     chat-session-title-max-width))
   (make-chat-message
    :id (chat-session-new-message-id "title-user")
    :role :user
    :content source)))

(defun chat-session-title-request (session provider model &optional callback)
  "Request and apply a title for anonymous SESSION.

PROVIDER and MODEL are the exact route used by the completed first run.
CALLBACK receives the applied title.  The request is isolated from the
conversation and returns its asynchronous transport handle, or nil when no
request is needed or dispatch fails synchronously."
  (when (chat-session-title-needed-p session)
    (let* ((source (chat-session-title--first-user-text session))
           (attempt (1+ (chat-session-title--attempts session))))
      (chat-session-metadata-set session 'auto-title-attempts attempt)
      (chat-session-metadata-set session 'auto-title-requested-at (float-time))
      (chat-session-title--save-state session 'requesting)
      (condition-case err
          (chat-model-request-events
           provider
           (chat-session-title--request-messages source)
           (lambda (model-event)
             (pcase (chat-model-event-type model-event)
               ('completed
                (let* ((payload (chat-model-event-payload model-event))
                       (response (plist-get payload :result))
                       (title (chat-session-title--normalize
                               (plist-get response :content))))
                  (cond
                   ((not (chat-session-anonymous-p session))
                    (chat-session-title--save-state session 'complete))
                   (title
                    (chat-session-set-name session title 'automatic)
                    (when callback (funcall callback title)))
                   (t
                    (chat-session-title--save-state session 'failed)))))
               ('error
                (chat-session-title--save-state session 'failed))))
           (list :model model
                 :max-tokens 64
                 :timeout chat-session-title-timeout
                 :stream nil
                 :connection-session session))
        (error
         (chat-session-title--save-state session 'failed)
         (chat-log "[Session] Automatic title dispatch failed: %s"
                   (error-message-string err))
         nil)))))

(provide 'chat-session-title)
;;; chat-session-title.el ends here
