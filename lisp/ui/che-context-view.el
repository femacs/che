;;; che-context-view.el --- Collapsed request and response exchange -*- lexical-binding: t; -*-

;;; Commentary:

;; One page for a session's model round trips.  Each user message and each
;; assistant step contributes two folds: the request body that went out and
;; the response body that came back.  Both start closed, and the JSON stays
;; out of the buffer until that fold is opened.  The first open pretty-prints
;; that one body; later open and close only change its visibility.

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

(defvar-local che-context-view--folds nil
  "Fold id to markers and the raw JSON, built by a refresh.")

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
    (unwind-protect
        (che-context-view--set-fold-open
         id (not (member id che-context-view--open)))
      (che-context-view--goto-fold id))))

(defun che-context-view--set-fold-open (id open)
  "Show fold ID when OPEN, after building its body the first time."
  (if open
      (unless (member id che-context-view--open)
        (push id che-context-view--open))
    (setq che-context-view--open (delete id che-context-view--open)))
  (when open
    (che-context-view--materialize id))
  (che-context-view--set-arrow id open)
  (che-context-view--set-invisible id (not open)))

(defun che-context-view--goto-fold (id)
  "Move point to the header of fold ID."
  (goto-char (point-min))
  (let ((pos (point-min)))
    (while (and pos
                (not (equal (get-text-property pos 'che-context-view-header) id)))
      (setq pos (next-single-property-change pos 'che-context-view-header)))
    (when pos
      (goto-char pos)
      (dolist (window (get-buffer-window-list nil nil t))
        (set-window-point window pos)
        (set-window-start window pos)))))

(defun che-context-view--insert-indent (width)
  "Insert WIDTH spaces."
  (insert-char ?\s width))

(defun che-context-view--insert-json (value indent)
  "Insert VALUE as pretty JSON, indented INDENT spaces."
  (cond
   ((eq value t) (insert "true"))
   ((eq value :false) (insert "false"))
   ((eq value :null) (insert "null"))
   ((or (numberp value) (stringp value))
    ;; json-serialize returns raw UTF-8 bytes.  Inserting those into a
    ;; multibyte buffer shows them as octal escapes.
    (json-insert value))
   ((vectorp value)
    (if (zerop (length value))
        (insert "[]")
      (insert "[\n")
      (let ((child (+ indent 2))
            (index 0)
            (count (length value)))
        (while (< index count)
          (che-context-view--insert-indent child)
          (che-context-view--insert-json (aref value index) child)
          (setq index (1+ index))
          (unless (= index count) (insert ","))
          (insert "\n")))
      (che-context-view--insert-indent indent)
      (insert "]")))
   ((null value) (insert "{}"))
   ((listp value)
    (insert "{\n")
    (let ((child (+ indent 2))
          (tail value))
      (while tail
        (che-context-view--insert-indent child)
        (json-insert (symbol-name (caar tail)))
        (insert ": ")
        (che-context-view--insert-json (cdar tail) child)
        (setq tail (cdr tail))
        (when tail (insert ","))
        (insert "\n")))
    (che-context-view--insert-indent indent)
    (insert "}"))
   (t (json-insert (format "%s" value)))))

(defun che-context-view--insert-body (text)
  "Insert TEXT as pretty JSON, or unchanged when it is not JSON."
  (if (not (and (stringp text) (> (length text) 0)))
      (insert (che-i18n 'context-view-missing "Not recorded"))
    (condition-case nil
        (che-context-view--insert-json
         (json-parse-string text
                            :object-type 'alist
                            :array-type 'array
                            :null-object :null
                            :false-object :false)
         0)
      (error (insert text)))))

(defun che-context-view--raw (message slot)
  "Return the raw JSON for MESSAGE SLOT, either request or response."
  (if (eq slot 'request)
      (che-message-raw-request message)
    (che-message-raw-response message)))

(defun che-context-view--fold (id)
  "Return the marker record for fold ID."
  (gethash id che-context-view--folds))

(defun che-context-view--materialize (id)
  "Pretty-print fold ID the first time it is opened."
  (let ((fold (che-context-view--fold id)))
    (when (and fold (not (plist-get fold :ready)))
      (let ((start (plist-get fold :body))
            (end (plist-get fold :body-end))
            (gc-cons-threshold (max gc-cons-threshold (* 64 1024 1024))))
        (with-silent-modifications
          (set-marker-insertion-type end t)
          (delete-region start end)
          (goto-char start)
          (che-context-view--insert-body (plist-get fold :raw))
          (insert "\n\n")
          (set-marker-insertion-type end nil)
          (put-text-property start end 'che-context-view-fold id))
        (setq fold (plist-put fold :ready t))
        (puthash id fold che-context-view--folds)))))

(defun che-context-view--set-arrow (id open)
  "Set fold ID's header marker to the open or closed arrow."
  (let* ((fold (che-context-view--fold id))
         (header (plist-get fold :header)))
    (with-silent-modifications
      (let ((arrow (char-after header)))
        (when (memq arrow '(?▸ ?▾))
          (subst-char-in-region header (1+ header)
                                arrow
                                (if open ?▾ ?▸)
                                t)))
      (put-text-property header (plist-get fold :body)
                         'help-echo
                         (if open
                             (che-i18n 'fold-echo-close "RET or mouse-1 to fold")
                           (che-i18n 'fold-echo-open "RET or mouse-1 to expand"))))))

(defun che-context-view--set-invisible (id invisible)
  "Hide fold ID's body when INVISIBLE."
  (let* ((fold (che-context-view--fold id))
         (start (plist-get fold :body))
         (end (plist-get fold :body-end)))
    (when (> end start)
      (with-silent-modifications
        (if invisible
            (put-text-property start end 'invisible che-context-view-invisible)
          (remove-text-properties start end '(invisible nil)))))))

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

(defun che-context-view--insert-fold (id label raw)
  "Insert a closed fold ID titled LABEL for RAW JSON."
  (let ((header-at (point)))
    (insert (propertize
             (concat "▸ " label "\n")
             'rear-nonsticky t
             'che-context-view-fold id
             'che-context-view-header id
             'keymap che-context-view-header-map
             'mouse-face 'highlight
             'face 'bold
             'help-echo (che-i18n 'fold-echo-open "RET or mouse-1 to expand")))
    ;; The header marker advances with text inserted at the arrow.  A nil
    ;; insertion type stays behind that text, so opening the previous fold
    ;; parks this marker on the previous JSON and the next click lands at
    ;; the end of the new body.
    (let ((header (copy-marker header-at t))
          (start (copy-marker (point) nil)))
      (insert "\n\n")
      (let ((end (copy-marker (point) nil)))
        (add-text-properties start end
                             `(invisible ,che-context-view-invisible
                               che-context-view-fold ,id))
        (puthash id (list :header header
                          :body start
                          :body-end end
                          :raw raw
                          :ready nil)
                 che-context-view--folds)))))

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
         (che-context-view--raw message slot))))
    (insert "\n")))

(defun che-context-view-refresh ()
  "Redraw the exchange page from its session."
  (interactive)
  (let ((inhibit-read-only t)
        (session che-context-view-session)
        (open che-context-view--open))
    (setq che-context-view--folds (make-hash-table :test 'equal))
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
    (dolist (id open)
      (when (che-context-view--fold id)
        (che-context-view--set-fold-open id t)))
    (goto-char (point-min))))

(define-derived-mode che-context-view-mode special-mode "Chat Context"
  "Major mode for folded request and response JSON."
  (add-to-invisibility-spec che-context-view-invisible)
  (buffer-disable-undo)
  (setq-local bidi-paragraph-direction 'left-to-right)
  (setq-local che-context-view--open nil)
  (setq-local che-context-view--folds (make-hash-table :test 'equal)))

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
