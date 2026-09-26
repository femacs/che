;;; che-context-view.el --- Collapsed request and response exchange -*- lexical-binding: t; -*-

;;; Commentary:

;; One page for a session's model round trips.  Each user message and each
;; assistant step contributes two folds: the request body that went out and
;; the response body that came back.  Both start closed.  RET, TAB or a
;; click opens one of them and shows the complete JSON.

;;; Code:

(require 'json)
(require 'subr-x)
(require 'che-i18n)
(require 'che-session)
(require 'che-transcript)

(defconst che-context-view-invisible 'che-context-view
  "Invisibility spec used while an exchange body is folded.")

(defvar-local che-context-view-session nil
  "Session whose exchanges the current buffer shows.")

(defvar-local che-context-view--open nil
  "Fold identifiers currently expanded.")

(defvar che-context-view-header-map
  (let ((map (make-sparse-keymap)))
    (define-key map (kbd "RET") #'che-context-view-toggle)
    (define-key map (kbd "TAB") #'che-context-view-toggle)
    (define-key map [mouse-1] #'che-context-view-toggle-mouse)
    map)
  "Keymap on a collapsed or expanded exchange header.")

(defun che-context-view--fold-id-at (position)
  "Return the fold identifier covering POSITION, or nil."
  (get-text-property position 'che-context-view-fold))

(defun che-context-view-toggle-mouse (event)
  "Toggle the exchange fold EVENT landed on."
  (interactive "e")
  (mouse-set-point event)
  (che-context-view-toggle))

(defun che-context-view-toggle ()
  "Open or close the exchange fold at point."
  (interactive)
  (let ((id (che-context-view--fold-id-at (point))))
    (unless id
      (user-error "No exchange at point"))
    (if (member id che-context-view--open)
        (setq che-context-view--open (delete id che-context-view--open))
      (push id che-context-view--open))
    (che-context-view-refresh)
    (che-context-view--goto-fold id)))

(defun che-context-view--goto-fold (id)
  "Move point to the header of fold ID."
  (goto-char (point-min))
  (let ((pos (point-min)))
    (while (and pos
                (not (equal (get-text-property pos 'che-context-view-header) id)))
      (setq pos (next-single-property-change pos 'che-context-view-header)))
    (when pos
      (goto-char pos))))

(defun che-context-view--pretty-json (text)
  "Return TEXT pretty-printed when it is a JSON value."
  (if (not (and (stringp text) (not (string-empty-p (string-trim text)))))
      nil
    (condition-case nil
        (with-temp-buffer
          (insert text)
          (json-pretty-print-buffer)
          (buffer-string))
      (error text))))

(defun che-context-view--body (message slot)
  "Return the complete JSON for MESSAGE SLOT, either request or response."
  (che-context-view--pretty-json
   (if (eq slot 'request)
       (che-message-raw-request message)
     (che-message-raw-response message))))

(defun che-context-view--role-label (user-turn)
  "Return the visible label for a model call.
USER-TURN is non-nil for the call that answers the user's message."
  (if user-turn
      (che-i18n 'context-view-user "User request")
    (che-i18n 'context-view-assistant "Assistant request")))

(defun che-context-view--summary (message user-turn)
  "Return the one-line header for MESSAGE.
USER-TURN selects the label of the call that answers the user."
  (let* ((turn (che-transcript-turn message))
         (step (che-transcript-step message))
         (stamp (che-message-timestamp message)))
    (concat
     (che-context-view--role-label user-turn)
     (when turn (format " · %s %s" (che-i18n 'context-view-turn "turn") turn))
     (when step (format " · %s %s" (che-i18n 'context-view-step "step") step))
     (when (che-message-id message)
       (format " · %s" (che-message-id message)))
     (when stamp
       (format " · %s" (format-time-string "%Y-%m-%d %H:%M:%S" stamp))))))

(defun che-context-view--exchanges (session)
  "Return SESSION model calls as (MESSAGE USER-TURN).
The first assistant message of a turn is the user's request.  Later
assistant messages are requests the assistant made itself."
  (let ((seen (make-hash-table :test 'equal))
        rows)
    (dolist (message (che-session-messages session))
      (when (eq (che-message-role message) :assistant)
        (let* ((turn (or (che-transcript-turn message) 0))
               (user-turn (not (gethash turn seen))))
          (puthash turn t seen)
          (push (list message user-turn) rows))))
    (nreverse rows)))

(defun che-context-view--insert-fold (id label body open)
  "Insert one fold ID titled LABEL, showing BODY when OPEN."
  (insert (propertize
           (concat (if open "▾ " "▸ ") label "\n")
           'che-context-view-fold id
           'che-context-view-header id
           'keymap che-context-view-header-map
           'mouse-face 'highlight
           'face 'bold
           'help-echo (if open
                          (che-i18n 'fold-echo-close "RET or mouse-1 to fold")
                        (che-i18n 'fold-echo-open "RET or mouse-1 to expand"))))
  (let ((start (point)))
    (insert (or body (che-i18n 'context-view-missing "Not recorded")) "\n\n")
    (unless open
      (add-text-properties start (point)
                           `(invisible ,che-context-view-invisible
                             che-context-view-fold ,id)))))

(defun che-context-view--insert-message (message user-turn)
  "Insert MESSAGE as a request fold followed by a response fold.
USER-TURN labels the call that answers the user."
  (let* ((base (or (che-message-id message) "message"))
         (summary (che-context-view--summary message user-turn)))
    (insert (propertize (concat summary "\n") 'face 'shadow))
    (dolist (slot '(request response))
      (let ((id (format "%s:%s" base slot)))
        (che-context-view--insert-fold
         id
         (if (eq slot 'request)
             (che-i18n 'context-view-request "Request")
           (che-i18n 'context-view-response "Response"))
         (che-context-view--body message slot)
         (member id che-context-view--open))))
    (insert "\n")))

(defun che-context-view-refresh ()
  "Redraw the exchange page from its session."
  (interactive)
  (let ((inhibit-read-only t)
        (session che-context-view-session))
    (erase-buffer)
    (insert (propertize
             (concat (che-i18n 'context-view-title "Context exchanges") "\n\n")
             'face '(:height 1.1 :weight bold)))
    (cond
     ((null session)
      (insert (che-i18n 'context-view-no-session "No session") "\n"))
     ((null (che-context-view--exchanges session))
      (insert (che-i18n 'context-view-empty "No exchanges") "\n"))
     (t
      (dolist (row (che-context-view--exchanges session))
        (che-context-view--insert-message (car row) (cadr row)))))
    (goto-char (point-min))))

(define-derived-mode che-context-view-mode special-mode "Chat Context"
  "Major mode for folded request and response JSON."
  (add-to-invisibility-spec che-context-view-invisible)
  (setq-local che-context-view--open nil))

(define-key che-context-view-mode-map (kbd "RET") #'che-context-view-toggle)
(define-key che-context-view-mode-map (kbd "TAB") #'che-context-view-toggle)
(define-key che-context-view-mode-map (kbd "g") #'che-context-view-refresh)

;;;###autoload
(defun che-context-view-open (&optional session)
  "Open the folded request and response page for SESSION.

SESSION defaults to the current chat session."
  (interactive)
  (let ((buffer (get-buffer-create "*chat context*"))
        (chosen (or session
                    (and (boundp 'che--current-session)
                         che--current-session))))
    (unless chosen
      (user-error "No active chat session"))
    (with-current-buffer buffer
      (che-context-view-mode)
      (setq che-context-view-session chosen)
      (che-context-view-refresh))
    (pop-to-buffer buffer)))

(provide 'che-context-view)
;;; che-context-view.el ends here
