;;; chat-context-view.el --- Collapsed request and response exchange -*- lexical-binding: t; -*-

;;; Commentary:

;; One page for a session's model round trips.  Each user message and each
;; assistant step contributes two folds: the request body that went out and
;; the response body that came back.  Both start closed.  RET, TAB or a
;; click opens one of them and shows the complete JSON.

;;; Code:

(require 'json)
(require 'subr-x)
(require 'chat-i18n)
(require 'chat-session)
(require 'chat-transcript)

(defconst chat-context-view-invisible 'chat-context-view
  "Invisibility spec used while an exchange body is folded.")

(defvar-local chat-context-view-session nil
  "Session whose exchanges the current buffer shows.")

(defvar-local chat-context-view--open nil
  "Fold identifiers currently expanded.")

(defvar chat-context-view-header-map
  (let ((map (make-sparse-keymap)))
    (define-key map (kbd "RET") #'chat-context-view-toggle)
    (define-key map (kbd "TAB") #'chat-context-view-toggle)
    (define-key map [mouse-1] #'chat-context-view-toggle-mouse)
    map)
  "Keymap on a collapsed or expanded exchange header.")

(defun chat-context-view--fold-id-at (position)
  "Return the fold identifier covering POSITION, or nil."
  (get-text-property position 'chat-context-view-fold))

(defun chat-context-view-toggle-mouse (event)
  "Toggle the exchange fold EVENT landed on."
  (interactive "e")
  (mouse-set-point event)
  (chat-context-view-toggle))

(defun chat-context-view-toggle ()
  "Open or close the exchange fold at point."
  (interactive)
  (let ((id (chat-context-view--fold-id-at (point))))
    (unless id
      (user-error "No exchange at point"))
    (if (member id chat-context-view--open)
        (setq chat-context-view--open (delete id chat-context-view--open))
      (push id chat-context-view--open))
    (chat-context-view-refresh)
    (chat-context-view--goto-fold id)))

(defun chat-context-view--goto-fold (id)
  "Move point to the header of fold ID."
  (goto-char (point-min))
  (let ((pos (point-min)))
    (while (and pos
                (not (equal (get-text-property pos 'chat-context-view-header) id)))
      (setq pos (next-single-property-change pos 'chat-context-view-header)))
    (when pos
      (goto-char pos))))

(defun chat-context-view--pretty-json (text)
  "Return TEXT pretty-printed when it is a JSON value."
  (if (not (and (stringp text) (not (string-empty-p (string-trim text)))))
      nil
    (condition-case nil
        (with-temp-buffer
          (insert text)
          (json-pretty-print-buffer)
          (buffer-string))
      (error text))))

(defun chat-context-view--body (message slot)
  "Return the complete JSON for MESSAGE SLOT, either request or response."
  (chat-context-view--pretty-json
   (if (eq slot 'request)
       (chat-message-raw-request message)
     (chat-message-raw-response message))))

(defun chat-context-view--role-label (user-turn)
  "Return the visible label for a model call.
USER-TURN is non-nil for the call that answers the user's message."
  (if user-turn
      (chat-i18n 'context-view-user "User request")
    (chat-i18n 'context-view-assistant "Assistant request")))

(defun chat-context-view--summary (message user-turn)
  "Return the one-line header for MESSAGE.
USER-TURN selects the label of the call that answers the user."
  (let* ((turn (chat-transcript-turn message))
         (step (chat-transcript-step message))
         (stamp (chat-message-timestamp message)))
    (concat
     (chat-context-view--role-label user-turn)
     (when turn (format " · %s %s" (chat-i18n 'context-view-turn "turn") turn))
     (when step (format " · %s %s" (chat-i18n 'context-view-step "step") step))
     (when (chat-message-id message)
       (format " · %s" (chat-message-id message)))
     (when stamp
       (format " · %s" (format-time-string "%Y-%m-%d %H:%M:%S" stamp))))))

(defun chat-context-view--exchanges (session)
  "Return SESSION model calls as (MESSAGE USER-TURN).
The first assistant message of a turn is the user's request.  Later
assistant messages are requests the assistant made itself."
  (let ((seen (make-hash-table :test 'equal))
        rows)
    (dolist (message (chat-session-messages session))
      (when (eq (chat-message-role message) :assistant)
        (let* ((turn (or (chat-transcript-turn message) 0))
               (user-turn (not (gethash turn seen))))
          (puthash turn t seen)
          (push (list message user-turn) rows))))
    (nreverse rows)))

(defun chat-context-view--insert-fold (id label body open)
  "Insert one fold ID titled LABEL, showing BODY when OPEN."
  (insert (propertize
           (concat (if open "▾ " "▸ ") label "\n")
           'chat-context-view-fold id
           'chat-context-view-header id
           'keymap chat-context-view-header-map
           'mouse-face 'highlight
           'face 'bold
           'help-echo (if open
                          (chat-i18n 'fold-echo-close "RET or mouse-1 to fold")
                        (chat-i18n 'fold-echo-open "RET or mouse-1 to expand"))))
  (let ((start (point)))
    (insert (or body (chat-i18n 'context-view-missing "Not recorded")) "\n\n")
    (unless open
      (add-text-properties start (point)
                           `(invisible ,chat-context-view-invisible
                             chat-context-view-fold ,id)))))

(defun chat-context-view--insert-message (message user-turn)
  "Insert MESSAGE as a request fold followed by a response fold.
USER-TURN labels the call that answers the user."
  (let* ((base (or (chat-message-id message) "message"))
         (summary (chat-context-view--summary message user-turn)))
    (insert (propertize (concat summary "\n") 'face 'shadow))
    (dolist (slot '(request response))
      (let ((id (format "%s:%s" base slot)))
        (chat-context-view--insert-fold
         id
         (if (eq slot 'request)
             (chat-i18n 'context-view-request "Request")
           (chat-i18n 'context-view-response "Response"))
         (chat-context-view--body message slot)
         (member id chat-context-view--open))))
    (insert "\n")))

(defun chat-context-view-refresh ()
  "Redraw the exchange page from its session."
  (interactive)
  (let ((inhibit-read-only t)
        (session chat-context-view-session))
    (erase-buffer)
    (insert (propertize
             (concat (chat-i18n 'context-view-title "Context exchanges") "\n\n")
             'face '(:height 1.1 :weight bold)))
    (cond
     ((null session)
      (insert (chat-i18n 'context-view-no-session "No session") "\n"))
     ((null (chat-context-view--exchanges session))
      (insert (chat-i18n 'context-view-empty "No exchanges") "\n"))
     (t
      (dolist (row (chat-context-view--exchanges session))
        (chat-context-view--insert-message (car row) (cadr row)))))
    (goto-char (point-min))))

(define-derived-mode chat-context-view-mode special-mode "Chat Context"
  "Major mode for folded request and response JSON."
  (add-to-invisibility-spec chat-context-view-invisible)
  (setq-local chat-context-view--open nil))

(define-key chat-context-view-mode-map (kbd "RET") #'chat-context-view-toggle)
(define-key chat-context-view-mode-map (kbd "TAB") #'chat-context-view-toggle)
(define-key chat-context-view-mode-map (kbd "g") #'chat-context-view-refresh)

;;;###autoload
(defun chat-context-view-open (&optional session)
  "Open the folded request and response page for SESSION.

SESSION defaults to the current chat session."
  (interactive)
  (let ((buffer (get-buffer-create "*chat context*"))
        (chosen (or session
                    (and (boundp 'chat--current-session)
                         chat--current-session))))
    (unless chosen
      (user-error "No active chat session"))
    (with-current-buffer buffer
      (chat-context-view-mode)
      (setq chat-context-view-session chosen)
      (chat-context-view-refresh))
    (pop-to-buffer buffer)))

(provide 'chat-context-view)
;;; chat-context-view.el ends here
