;;; che-base-emacs.el --- Interactive Emacs workbench commands & mode -*- lexical-binding: t; -*-

;;; Commentary:
;; Top-level Emacs workbench buffer, mode, keymap, prompt submission, run
;; cancellation, Work Shelf drawer, and log inspection command.

;;; Code:

(require 'cl-lib)
(require 'che-host)
(require 'che-types)
(require 'che-session)
(require 'che-rules)
(require 'che-skills)
(require 'che-policy)
(require 'che-loop)
(require 'che-base-emacs-ui)
(require 'che-base-emacs-logs)

(defvar che-workbench-mode-map
  (let ((map (make-sparse-keymap)))
    (define-key map (kbd "C-c C-k") #'che-emacs-abort)
    (define-key map (kbd "C-c C-l") #'che-emacs-logs)
    (define-key map (kbd "C-c C-r") #'che-emacs-toggle-raw)
    map)
  "Keymap for `che-workbench-mode'.")

(define-derived-mode che-workbench-mode special-mode "che"
  "Major mode for the `che' Emacs AI workbench."
  (setq-local buffer-read-only t))

(defun che-emacs-open (runtime &optional buffer-name)
  "Create or switch to the `che' Emacs workbench buffer bound to RUNTIME."
  (let* ((buf (get-buffer-create (or buffer-name "*che*")))
         (prof (plist-get runtime :profile))
         (cwd (plist-get runtime :cwd))
         (root-dir (plist-get runtime :root-dir))
         (cfg (plist-get runtime :config))
         (prov (or (che-types-alist-get cfg 'default_provider) "openai"))
         (sess (che-session-create
                :profile prof :cwd cwd
                :provider (if (symbolp prov) prov (intern prov))
                :model (let ((m (che-types-alist-get cfg 'default_model)))
                         (unless (eq m :null) m))
                :approve-mode (che-policy-normalize-mode
                               (or (che-types-alist-get cfg 'approve_mode) 'auto-workspace))
                :root root-dir)))
    (with-current-buffer buf
      (che-workbench-mode)
      (setq che-base-emacs--state
            (list :runtime runtime
                  :session sess
                  :profile prof
                  :cwd cwd
                  :root-dir root-dir
                  :status 'idle
                  :turns nil
                  :stream-text ""
                  :stream-thinking ""
                  :raw-mode nil
                  :active-run nil
                  :render-timer nil
                  :toggle-raw-fn (lambda () (che-emacs-toggle-raw buf))))
      (che-base-emacs-ui-render-now buf))
    (unless noninteractive (pop-to-buffer buf))
    buf))

(defun che-emacs-send (prompt &optional buf override-opts)
  "Submit PROMPT into `che' workbench BUF asynchronously."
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
                        (let ((m (che-types-alist-get cfg 'default_model)))
                          (unless (eq m :null) m)))))
        (setq che-base-emacs--state
              (plist-put st :status 'running))
        (setq che-base-emacs--state
              (plist-put che-base-emacs--state :stream-text ""))
        (setq che-base-emacs--state
              (plist-put che-base-emacs--state :stream-thinking ""))
        (che-base-emacs-ui-render-now target)
        (let ((run-handle
               (che-loop-run
                (append
                 (list :kernel (plist-get rt :kernel)
                       :self-registry (plist-get rt :self-registry)
                       :session sess
                       :prompt prompt
                       :provider provider
                       :model model
                       :profile prof
                       :cwd cwd
                       :rules (che-rules-load cwd prof nil root-dir)
                       :skills (che-skills-discover cwd prof nil root-dir)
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
                                (che-base-emacs-ui-schedule-render target))))))
                       :on-done
                       (lambda (res)
                         (when (buffer-live-p target)
                           (with-current-buffer target
                             (let* ((st2 che-base-emacs--state)
                                    (turn (list :prompt prompt
                                                :answer (or (plist-get res :answer) "")
                                                :summary (plist-get res :summary))))
                               (setq st2 (plist-put st2 :turns (cons turn (plist-get st2 :turns))))
                               (setq st2 (plist-put st2 :status (or (plist-get res :status) 'done)))
                               (setq st2 (plist-put st2 :stream-text ""))
                               (setq st2 (plist-put st2 :stream-thinking ""))
                               (setq st2 (plist-put st2 :active-run nil))
                               (setq che-base-emacs--state st2))
                             (che-base-emacs-ui-render-now target)))))
                 override-opts))))
          (setq che-base-emacs--state
                (plist-put che-base-emacs--state :active-run run-handle))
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
      (che-base-emacs-ui-render-now target))))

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
