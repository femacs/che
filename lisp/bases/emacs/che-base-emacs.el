;;; che-base-emacs.el --- Interactive unified Emacs workbench & input page -*- lexical-binding: t; -*-

;;; Commentary:
;; Single-buffer unified Emacs workbench combining read-only streaming
;; Markdown transcript, collapsible input-adjacent Work Shelf, inline approval
;; buttons, and a natively editable bottom input draft area.

;;; Code:

(require 'cl-lib)
(require 'che-host)
(require 'che-types)
(require 'che-session)
(require 'che-rules)
(require 'che-skills)
(require 'che-policy)
(require 'che-context)
(require 'che-llm)
(require 'che-loop)
(require 'che-base-emacs-ui)
(require 'che-base-emacs-logs)

(defvar che-workbench-mode-map
  (let ((map (make-sparse-keymap)))
    (define-key map (kbd "RET") #'che-emacs-ret)
    (define-key map (kbd "C-c C-c") #'che-emacs-submit-input)
    (define-key map (kbd "S-RET") #'che-emacs-input-newline)
    (define-key map (kbd "<S-return>") #'che-emacs-input-newline)
    (define-key map (kbd "C-j") #'che-emacs-input-newline)
    (define-key map (kbd "M-p") #'che-emacs-history-prev)
    (define-key map (kbd "M-n") #'che-emacs-history-next)
    (define-key map (kbd "C-c C-k") #'che-emacs-abort)
    (define-key map (kbd "C-c C-l") #'che-emacs-logs)
    (define-key map (kbd "C-c C-r") #'che-emacs-toggle-raw)
    (define-key map (kbd "C-c C-s") #'che-emacs-toggle-shelf)
    (define-key map (kbd "C-c C-m") #'che-emacs-switch-mode)
    map)
  "Keymap for `che-workbench-mode'.")

(defun che-workbench--suppress-font-lock ()
  "Keep the CH.E workbench buffer free of global font-lock refontification.
CH.E owns its text faces; font-lock unfontification would remove them."
  (when (derived-mode-p 'che-workbench-mode)
    (when (and (fboundp 'font-lock-mode)
               (bound-and-true-p font-lock-mode))
      (font-lock-mode -1))
    (when (and (fboundp 'jit-lock-mode)
               (bound-and-true-p jit-lock-mode))
      (jit-lock-mode -1))))

(define-derived-mode che-workbench-mode text-mode "CH.E"
  "Major mode for the unified `che' Emacs AI workbench."
  (setq-local buffer-read-only nil)
  (setq-local font-lock-defaults nil)
  (add-hook 'font-lock-mode-hook #'che-workbench--suppress-font-lock nil t)
  (che-workbench--suppress-font-lock))

(defun che-emacs--tool-detail (args)
  "Return short human-readable detail from tool call ARGS alist."
  (let ((d (or (che-types-alist-get args 'path)
               (che-types-alist-get args 'command)
               (che-types-alist-get args 'pattern)
               (che-types-alist-get args 'query)
               (che-types-alist-get args 'url))))
    (if (and (stringp d) (not (string-empty-p d)))
        (if (> (length d) 64) (concat (substring d 0 61) "...") d)
      "")))

(defun che-emacs-open (runtime &optional buffer-name)
  "Create or switch to the `che' Emacs workbench buffer bound to RUNTIME."
  (let* ((buf (get-buffer-create (or buffer-name "*che*")))
         (prof (plist-get runtime :profile))
         (cwd (plist-get runtime :cwd))
         (root-dir (plist-get runtime :root-dir))
         (cfg (plist-get runtime :config))
         (prov (or (che-types-alist-get cfg 'default_provider) "openai"))
         (sess (or (plist-get runtime :resume-session)
                   (che-session-create
                    :profile prof :cwd cwd
                    :provider (if (symbolp prov) prov (intern prov))
                    :model (let ((m (che-types-alist-get cfg 'default_model)))
                             (unless (eq m :null) m))
                    :approve-mode (che-policy-normalize-mode
                                   (or (che-types-alist-get cfg 'approve_mode) 'auto-workspace))
                    :root root-dir))))
    (with-current-buffer buf
      (when (and (stringp cwd) (not (string-empty-p cwd)))
        (setq default-directory (file-name-as-directory (expand-file-name cwd))))
      (che-workbench-mode)
      (setq che-base-emacs--state
            (list :runtime runtime
                  :session sess
                  :profile prof
                  :cwd cwd
                  :root-dir root-dir
                  :status 'idle
                  :turns nil
                  :rendered-turn-count 0
                  :stream-text ""
                  :stream-thinking ""
                  :stream-stable-len 0
                  :pending-prompt nil
                  :active-tools nil
                  :pending-approval nil
                  :staged-attachments nil
                  :recent-files nil
                  :file-diffs (make-hash-table :test 'equal)
                  :shelf-open nil
                  :reasoning-effort nil
                  :input-history nil
                  :history-idx -1
                  :raw-mode nil
                  :active-run nil
                  :render-timer nil
                  :toggle-raw-fn (lambda () (che-emacs-toggle-raw buf))))
      (che-base-emacs-ui-render-now buf t))
    (unless noninteractive (pop-to-buffer buf))
    buf))

(defun che-emacs-ret ()
  "Submit input when point is inside the bottom draft area, else push button."
  (interactive)
  (if (>= (point) (che-base-emacs-ui-input-start))
      (che-emacs-submit-input)
    (if (and (fboundp 'button-at) (button-at (point)))
        (push-button)
      (che-emacs-submit-input))))

(defun che-emacs-input-newline ()
  "Insert a newline inside the bottom editable input page."
  (interactive)
  (when (< (point) (che-base-emacs-ui-input-start))
    (goto-char (point-max)))
  (insert "\n"))

(defun che-emacs-history-prev ()
  "Recall previous prompt from workbench input history."
  (interactive)
  (let* ((hist (plist-get che-base-emacs--state :input-history))
         (idx (or (plist-get che-base-emacs--state :history-idx) -1))
         (next (1+ idx)))
    (when (and hist (< next (length hist)))
      (setq che-base-emacs--state
            (plist-put che-base-emacs--state :history-idx next))
      (che-base-emacs-ui-set-input-text (nth next hist)))))

(defun che-emacs-history-next ()
  "Recall next prompt from workbench input history."
  (interactive)
  (let* ((hist (plist-get che-base-emacs--state :input-history))
         (idx (or (plist-get che-base-emacs--state :history-idx) -1))
         (next (1- idx)))
    (cond
     ((>= next 0)
      (setq che-base-emacs--state
            (plist-put che-base-emacs--state :history-idx next))
      (che-base-emacs-ui-set-input-text (nth next hist)))
     ((= next -1)
      (setq che-base-emacs--state
            (plist-put che-base-emacs--state :history-idx -1))
      (che-base-emacs-ui-set-input-text "")))))

(defun che-emacs-toggle-shelf (&optional buf)
  "Toggle the input-adjacent collapsible Work Shelf in BUF."
  (interactive)
  (let ((target (or buf (current-buffer))))
    (with-current-buffer target
      (setq che-base-emacs--state
            (plist-put che-base-emacs--state :shelf-open
                       (not (plist-get che-base-emacs--state :shelf-open))))
      (che-base-emacs-ui-render-now target))))

(defun che-emacs-switch-mode (&optional mode)
  "Switch active approval MODE for current workbench session."
  (interactive)
  (let* ((sess (plist-get che-base-emacs--state :session))
         (chosen (or mode
                     (intern (completing-read "Approve mode: "
                                              '("readonly" "default" "auto-workspace" "full-auto")
                                              nil t)))))
    (when sess
      (setf (che-session-approve-mode sess) (che-policy-normalize-mode chosen))
      (che-base-emacs-ui-render-now (current-buffer)))))

(defun che-emacs--handle-slash (text buf)
  "Handle slash command TEXT in workbench BUF.  Return non-nil if consumed."
  (let* ((parts (split-string (string-trim text) " " t))
         (cmd (car parts))
         (arg (cadr parts))
         (sess (plist-get che-base-emacs--state :session)))
    (pcase cmd
      ("/clear"
       (setq che-base-emacs--state
             (plist-put che-base-emacs--state :turns nil))
       (che-base-emacs-ui-render-now buf t)
       t)
      ("/copy"
       (let* ((turns (plist-get che-base-emacs--state :turns))
              (ans (or (and turns (plist-get (car turns) :answer)) "")))
         (if (string-empty-p ans)
             (message "CH.E: nothing to copy")
           (che-host-clipboard-write ans nil nil)
           (message "CH.E: copied %d chars" (length ans))))
       t)
      ("/files"
       (setq che-base-emacs--state
             (plist-put che-base-emacs--state :shelf-open t))
       (che-base-emacs-ui-render-now buf)
       t)
      ("/branch"
       (if (not sess)
           (message "CH.E: no active session")
         (let* ((entries (che-session-entries sess))
                (last-e (car (last entries)))
                (leaf (and last-e (che-session-entry-id last-e))))
           (message "CH.E branch leaf=%s (entries=%d)" (or leaf "root") (length entries))))
       t)
      ("/raw" (che-emacs-toggle-raw buf) t)
      ("/shelf" (che-emacs-toggle-shelf buf) t)
      ("/logs" (che-emacs-logs) t)
      ("/mode"
       (when (and sess arg)
         (setf (che-session-approve-mode sess) (che-policy-normalize-mode arg))
         (che-base-emacs-ui-render-now buf))
       t)
      ("/model"
       (when (and sess arg)
         (setf (che-session-model sess) arg)
         (che-base-emacs-ui-render-now buf))
       t)
      ("/effort"
       (when arg
         (setq che-base-emacs--state
               (plist-put che-base-emacs--state :reasoning-effort
                          (if (string= arg "off") nil arg)))
         (che-base-emacs-ui-render-now buf))
       t)
      ("/attach"
       (when arg
         (let ((atts (plist-get che-base-emacs--state :staged-attachments)))
           (setq che-base-emacs--state
                 (plist-put che-base-emacs--state :staged-attachments
                            (append atts (list arg))))
           (setq che-base-emacs--state
                 (plist-put che-base-emacs--state :shelf-open t))
           (che-base-emacs-ui-render-now buf)))
       t)
      ("/compact"
       (when sess
         (let ((win (che-llm-model-context-window
                     (che-session-model sess)
                     (che-session-provider sess))))
           (che-context-compact-run
            sess
            (list :context-window win
                  :summarize-fn (lambda (_d cb) (funcall cb nil)))
            (lambda (res)
              (message "Compaction: dropped=%d kept=%d"
                       (or (plist-get res :dropped) 0)
                       (or (plist-get res :kept) 0))))))
       t)
      (_ nil))))

(defun che-emacs-submit-input (&optional buf)
  "Submit draft text from bottom editable input area of BUF (or steer active run)."
  (interactive)
  (let ((target (or buf (current-buffer))))
    (with-current-buffer target
      (let* ((raw (che-base-emacs-ui-input-text target))
             (text (string-trim raw)))
        (unless (string-empty-p text)
          (che-base-emacs-ui-set-input-text "" target)
          (cond
           ((and (string-prefix-p "/" text)
                 (che-emacs--handle-slash text target))
            nil)
           ((when-let* ((run (plist-get che-base-emacs--state :active-run)))
              (funcall (plist-get run :steer) text)
              (let ((hist (plist-get che-base-emacs--state :input-history)))
                (setq che-base-emacs--state
                      (plist-put che-base-emacs--state :input-history (cons text hist))))
              t))
           (t
            (let* ((hist (plist-get che-base-emacs--state :input-history))
                   (atts (plist-get che-base-emacs--state :staged-attachments))
                   (prompt (if atts
                               (concat (mapconcat (lambda (p) (format "[attached: %s]" p)) atts "\n")
                                       "\n\n" text)
                             text)))
              (setq che-base-emacs--state
                    (plist-put che-base-emacs--state :input-history (cons text hist)))
              (setq che-base-emacs--state
                    (plist-put che-base-emacs--state :history-idx -1))
              (setq che-base-emacs--state
                    (plist-put che-base-emacs--state :staged-attachments nil))
              (che-emacs-send prompt target)))))))))

(defun che-emacs--commit-turn (target prompt res)
  "Commit completed run RES for PROMPT into workbench TARGET."
  (when (buffer-live-p target)
    (with-current-buffer target
      (let* ((st2 che-base-emacs--state)
             (sum (plist-get res :summary))
             (files (let ((fv (and sum (che-types-alist-get sum 'files_changed))))
                      (if (vectorp fv) (append fv nil) fv)))
             (err-str (plist-get res :error))
             (raw-ans (or (plist-get res :answer) ""))
             (display-ans (if (and (stringp err-str) (not (string-empty-p err-str)))
                              (if (string-empty-p raw-ans)
                                  (concat "[error] " err-str)
                                (concat raw-ans "\n\n[error] " err-str))
                            raw-ans))
             (turn (list :prompt prompt
                         :answer display-ans
                         :summary sum)))
        (when-let* ((tmr (plist-get st2 :render-timer)))
          (che-host-timer-cancel tmr))
        (setq st2 (plist-put st2 :turns (cons turn (plist-get st2 :turns))))
        (when files
          (setq st2 (plist-put st2 :recent-files files)))
        (setq st2 (plist-put st2 :status (or (plist-get res :status) 'done)))
        (setq st2 (plist-put st2 :stream-text ""))
        (setq st2 (plist-put st2 :stream-thinking ""))
        (setq st2 (plist-put st2 :stream-stable-len 0))
        (setq st2 (plist-put st2 :active-tools nil))
        (setq st2 (plist-put st2 :pending-approval nil))
        (setq st2 (plist-put st2 :active-run nil))
        (setq st2 (plist-put st2 :pending-prompt nil))
        (setq st2 (plist-put st2 :render-timer nil))
        (setq che-base-emacs--state st2))
      (che-base-emacs-ui-render-now target))))

(defun che-emacs-send (prompt &optional buf override-opts)
  "Submit PROMPT into `che' workbench BUF asynchronously."
  (interactive "sCH.E Prompt: ")
  (let ((target (or buf (get-buffer "*che*"))))
    (unless (buffer-live-p target)
      (error "No live *che* buffer"))
    (with-current-buffer target
      (let* ((st che-base-emacs--state)
             (rt (plist-get st :runtime))
             (sess (plist-get st :session))
             (prof (plist-get st :profile))
             (cwd (plist-get st :cwd))
             (root-dir (plist-get st :root-dir))
             (cfg (plist-get rt :config))
             (provider (or (plist-get override-opts :provider)
                           (che-types-alist-get cfg 'default_provider)
                           "openai"))
             (model (or (plist-get override-opts :model)
                        (and sess (che-session-model sess))
                        (let ((m (che-types-alist-get cfg 'default_model)))
                          (unless (eq m :null) m))))
             (base-url (or (plist-get override-opts :base-url)
                           (che-types-alist-get cfg 'default_base_url)))
             (api-key (or (plist-get override-opts :api-key)
                          (che-types-alist-get cfg 'default_api_key)))
             (effort (or (plist-get override-opts :reasoning-effort)
                         (plist-get st :reasoning-effort))))
        (setq st (plist-put st :status 'running))
        (setq st (plist-put st :stream-text ""))
        (setq st (plist-put st :stream-thinking ""))
        (setq st (plist-put st :stream-stable-len 0))
        (setq st (plist-put st :pending-prompt prompt))
        (setq st (plist-put st :active-tools nil))
        (setq st (plist-put st :pending-approval nil))
        (setq che-base-emacs--state st)
        (che-base-emacs-ui-render-now target)
        (let ((run-handle
               (condition-case err
                   (che-loop-run
                    (append
                     (list :kernel (plist-get rt :kernel)
                       :self-registry (plist-get rt :self-registry)
                       :session sess
                       :prompt prompt
                       :provider provider
                       :model model
                       :base-url base-url
                       :api-key api-key
                       :reasoning-effort effort
                       :profile prof
                       :cwd cwd
                       :rules (che-rules-load cwd prof nil root-dir)
                       :skills (che-skills-discover cwd prof nil root-dir)
                       :approve-fn
                       (lambda (req reply)
                         (when (buffer-live-p target)
                           (with-current-buffer target
                             (let* ((tool (or (plist-get req :tool) "tool"))
                                    (det (che-emacs--tool-detail (plist-get req :args)))
                                    (resolver
                                     (lambda (dec)
                                       (when (buffer-live-p target)
                                         (with-current-buffer target
                                           (setq che-base-emacs--state
                                                 (plist-put che-base-emacs--state :pending-approval nil))
                                           (che-base-emacs-ui-render-now target)))
                                       (pcase dec
                                         ('once (funcall reply t "approved once"))
                                         ('session
                                          (when sess
                                            (che-policy-allow-tool-for-session sess tool))
                                          (funcall reply t "approved tool for session"))
                                         (_ (funcall reply nil "denied by user"))))))
                               (setq che-base-emacs--state
                                     (plist-put che-base-emacs--state :pending-approval
                                                (list :tool tool :detail det :resolve-fn resolver
                                                      :proposal (when (member tool '("apply_patch" "edit" "write"))
                                                                  (che-tools-review-args (plist-get req :args) sess)))))
                               (che-base-emacs-ui-render-now target)))))
                       :on-event
                       (lambda (ev)
                         (when (buffer-live-p target)
                           (with-current-buffer target
                             (pcase (plist-get ev :type)
                               ('thinking_delta
                                (setq che-base-emacs--state
                                      (plist-put che-base-emacs--state :stream-thinking
                                                 (concat (plist-get che-base-emacs--state :stream-thinking)
                                                         (plist-get ev :text))))
                                (che-base-emacs-ui-schedule-render target))
                               ('text_delta
                                (setq che-base-emacs--state
                                      (plist-put che-base-emacs--state :stream-text
                                                 (concat (plist-get che-base-emacs--state :stream-text)
                                                         (plist-get ev :text))))
                                (che-base-emacs-ui-schedule-render target))
                               ('tool_start
                                (let ((cid (plist-get ev :call-id))
                                      (nm (plist-get ev :name))
                                      (det (che-emacs--tool-detail (plist-get ev :arguments))))
                                  (setq che-base-emacs--state
                                        (plist-put che-base-emacs--state :active-tools
                                                   (cons (cons cid (list :name nm :detail det :tail ""))
                                                         (plist-get che-base-emacs--state :active-tools))))
                                  (che-base-emacs-ui-schedule-render target)))
                               ('tool_output_delta
                                (let* ((cid (plist-get ev :call-id))
                                       (chunk (or (plist-get ev :text) ""))
                                       (slot (cdr (assoc cid (plist-get che-base-emacs--state :active-tools)))))
                                  (when slot
                                    (let* ((combined (concat (or (plist-get slot :tail) "") chunk))
                                           (clipped (if (> (length combined) 160)
                                                        (substring combined (- (length combined) 160))
                                                      combined)))
                                      (plist-put slot :tail clipped)))
                                  (che-base-emacs-ui-schedule-render target)))
                               ('tool_done
                                (let* ((res (plist-get ev :result))
                                       (cid (and res (che-tool-result-call-id res)))
                                       (ds (and res (che-tool-result-diff-stats res)))
                                       (fdiffs (plist-get che-base-emacs--state :file-diffs)))
                                  (when (and ds (hash-table-p fdiffs))
                                    (dolist (f (or (plist-get ds :files) (list ds)))
                                      (when-let* ((fp (and (listp f) (plist-get f :path)))
                                                  (df (and (listp f) (plist-get f :diff))))
                                        (puthash fp df fdiffs))))
                                  (setq che-base-emacs--state
                                        (plist-put che-base-emacs--state :active-tools
                                                   (cl-remove-if (lambda (it) (equal (car it) cid))
                                                                 (plist-get che-base-emacs--state :active-tools))))
                                  (che-base-emacs-ui-schedule-render target)))
                               ('context_compacted
                                (message "CH.E compacted context (dropped=%d kept=%d)"
                                         (or (plist-get ev :dropped) 0)
                                         (or (plist-get ev :kept) 0))
                                (che-base-emacs-ui-schedule-render target))))))
                       :on-done
                       (lambda (res)
                         (che-emacs--commit-turn target prompt res)))
                     override-opts))
                 (error
                  (when (buffer-live-p target)
                    (che-emacs--commit-turn
                     target prompt
                     (list :status 'error :answer "" :summary nil
                           :error (error-message-string err))))
                  nil))))
          (when (and run-handle
                     (buffer-live-p target)
                     (eq (plist-get che-base-emacs--state :status) 'running))
            (setq che-base-emacs--state
                  (plist-put che-base-emacs--state :active-run run-handle)))
          run-handle)))))

(defun che-emacs-abort ()
  "Abort active run in current workbench buffer."
  (interactive)
  (when-let* ((run (plist-get che-base-emacs--state :active-run)))
    (funcall (plist-get run :abort))))

(defun che-emacs-toggle-raw (&optional buf)
  "Toggle between rendered Markdown and raw source view in BUF."
  (interactive)
  (let ((target (or buf (current-buffer))))
    (with-current-buffer target
      (setq che-base-emacs--state
            (plist-put che-base-emacs--state :raw-mode
                       (not (plist-get che-base-emacs--state :raw-mode))))
      (che-base-emacs-ui-render-now target t))))

(defun che-emacs-logs ()
  "Open `*che-logs*' telemetry log viewer for current profile."
  (interactive)
  (che-base-emacs-logs-open
   (plist-get che-base-emacs--state :profile)
   '(:limit 50)
   (plist-get che-base-emacs--state :root-dir)))

(defun che-emacs-schedule ()
  "Open `*che-schedule*' showing persistent scheduled jobs and next slots."
  (interactive)
  (let* ((prof (or (plist-get che-base-emacs--state :profile) "default"))
         (root (plist-get che-base-emacs--state :root-dir))
         (jobs (if (fboundp 'che-scheduler-list)
                   (che-scheduler-list prof root)
                 nil))
         (buf (get-buffer-create "*che-schedule*")))
    (with-current-buffer buf
      (let ((inhibit-read-only t))
        (erase-buffer)
        (insert (format "che Schedule Dashboard (profile: %s)\n\n" prof))
        (if (null jobs)
            (insert "(no scheduled jobs)\n")
          (dolist (j jobs)
            (let* ((id (che-types-alist-get j 'id))
                   (mode (che-types-alist-get j 'mode))
                   (next (when (fboundp 'che-scheduler-preview)
                           (car (che-scheduler-preview prof j nil 1 root)))))
              (insert (format "- %s [%s] next=%s\n"
                              id mode (or (che-types-alist-get next 'iso) "none")))))))
      (goto-char (point-min)))
    (pop-to-buffer buf)))

(provide 'che-base-emacs)
;;; che-base-emacs.el ends here
