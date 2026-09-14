;;; chat-settings-view.el --- Native settings buffers -*- lexical-binding: t; -*-

;; Copyright (C) 2026 chat.el contributors
;; License: 1PL (One Public License) - https://license.pub/1pl/

;;; Commentary:

;; One ordinary Emacs surface manages personalization and general Agent rules.
;; Editing happens in a native widget buffer with explicit Save and Discard
;; actions; every write still passes through `chat-settings'.

;;; Code:

(require 'button)
(require 'seq)
(require 'subr-x)
(require 'widget)
(require 'wid-edit)
(require 'chat-i18n)
(require 'chat-session)
(require 'chat-settings)
(require 'chat-work-target)

(defvar-local chat-settings-view-session nil)
(defvar-local chat-settings-view-records nil)
(defvar-local chat-settings-edit-type nil)
(defvar-local chat-settings-edit-record nil)
(defvar-local chat-settings-edit-parent-buffer nil)
(defvar-local chat-settings-edit-widgets nil)

(defun chat-settings-view--text (key fallback &rest args)
  "Return localized KEY with FALLBACK formatted by ARGS."
  (apply #'chat-i18n key fallback args))

(defun chat-settings-view--record-at-point ()
  "Return the setting record represented at point."
  (or (get-text-property (point) 'chat-settings-record)
      (and (> (point) (point-min))
           (get-text-property (1- (point)) 'chat-settings-record))))

(defun chat-settings-view--type-at-point ()
  "Return the setting type represented at point."
  (when-let* ((record (chat-settings-view--record-at-point)))
    (chat-settings--record-type record)))

(defun chat-settings-view--insert-action (label action record)
  "Insert LABEL button invoking ACTION for RECORD."
  (insert "  ")
  (insert-text-button
   label 'follow-link t 'help-echo label
   'action (lambda (_button) (funcall action record))))

(defun chat-settings-view--insert-record (record)
  "Insert one actionable RECORD row."
  (let ((start (point))
        (scope (chat-settings--record-scope record))
        (scope-id (chat-settings--record-scope-id record)))
    (insert (format "  [%s] %-28s  %-12s  rev %-4d"
                    (if (chat-settings--record-enabled record) "on " "off")
                    (truncate-string-to-width
                     (chat-settings--record-label record) 28 nil nil t)
                    (if scope-id
                        (format "%s:%s" scope
                                (truncate-string-to-width scope-id 18 nil nil t))
                      (symbol-name scope))
                    (chat-settings--record-revision record)))
    (chat-settings-view--insert-action
     (chat-settings-view--text 'settings-edit "Edit")
     #'chat-settings-view-edit-record record)
    (chat-settings-view--insert-action
     (if (chat-settings--record-enabled record)
         (chat-settings-view--text 'settings-disable "Disable")
       (chat-settings-view--text 'settings-enable "Enable"))
     #'chat-settings-view-toggle-record record)
    (chat-settings-view--insert-action
     (chat-settings-view--text 'settings-inspect "Inspect")
     #'chat-settings-view-inspect-record record)
    (chat-settings-view--insert-action
     (chat-settings-view--text 'settings-delete "Delete")
     #'chat-settings-view-delete-record record)
    (insert "\n")
    (add-text-properties start (point)
                         (list 'chat-settings-record record))))

(defun chat-settings-view-refresh ()
  "Refresh the native settings surface."
  (interactive)
  (let ((inhibit-read-only t)
        (personalizations (chat-personalization-list))
        (rules (chat-agent-rule-list)))
    (setq chat-settings-view-records (append personalizations rules))
    (erase-buffer)
    (insert (propertize
             (chat-settings-view--text 'settings-title "Chat Settings")
             'face '(:height 1.35 :weight bold))
            "\n\n")
    (insert-text-button
     (chat-settings-view--text 'settings-add-personalization
                               "Add Personalization")
     'follow-link t 'action (lambda (_button)
                              (chat-settings-view-add-personalization)))
    (insert "  ")
    (insert-text-button
     (chat-settings-view--text 'settings-add-rule "Add Agent Rule")
     'follow-link t 'action (lambda (_button)
                              (chat-settings-view-add-rule)))
    (insert "  ")
    (insert-text-button
     (chat-settings-view--text 'settings-preview "Effective Preview")
     'follow-link t 'action (lambda (_button)
                              (chat-settings-view-preview)))
    (insert "\n\n")
    (insert (propertize
             (chat-settings-view--text 'settings-personalization
                                       "Personalization")
             'face '(:weight bold :height 1.15)) "\n")
    (if personalizations
        (mapc #'chat-settings-view--insert-record personalizations)
      (insert "  " (chat-settings-view--text 'settings-none "None") "\n"))
    (insert "\n" (propertize
                    (chat-settings-view--text 'settings-agent-rules
                                              "General Agent Rules")
                    'face '(:weight bold :height 1.15)) "\n")
    (if rules
        (mapc #'chat-settings-view--insert-record rules)
      (insert "  " (chat-settings-view--text 'settings-none "None") "\n"))
    (insert "\n")
    (goto-char (point-min))))

(defun chat-settings-view--record-detail (record)
  "Return a bounded readable projection of RECORD."
  (let ((base
         `((type . ,(chat-settings--record-type record))
           (id . ,(chat-settings--record-id record))
           (revision . ,(chat-settings--record-revision record))
           (label . ,(chat-settings--record-label record))
           (enabled . ,(chat-settings--record-enabled record))
           (scope . ,(chat-settings--record-scope record))
           (scope-id . ,(chat-settings--record-scope-id record)))))
    (append
     base
     (if (chat-personalization-p record)
         `((preferences . ,(chat-personalization-preferences record))
           (digest . ,(chat-personalization-digest record)))
       `((content . ,(chat-agent-rule-content record))
         (digest . ,(chat-agent-rule-digest record)))))))

(defun chat-settings-view-inspect-record (&optional record)
  "Inspect RECORD, defaulting to the record at point."
  (interactive)
  (setq record (or record (chat-settings-view--record-at-point)))
  (unless record (user-error "No setting at point"))
  (let ((buffer (get-buffer-create
                 (format "*chat setting %s*"
                         (chat-settings--record-id record)))))
    (with-current-buffer buffer
      (special-mode)
      (let ((inhibit-read-only t))
        (erase-buffer)
        (insert (pp-to-string (chat-settings-view--record-detail record)))
        (goto-char (point-min))))
    (pop-to-buffer buffer)))

(defun chat-settings-view-validate (&optional record)
  "Validate RECORD, defaulting to the record at point."
  (interactive)
  (setq record (or record (chat-settings-view--record-at-point)))
  (unless record (user-error "No setting at point"))
  (chat-settings-record-validate record)
  (message "%s"
           (chat-settings-view--text 'settings-valid "Setting is valid")))

(defun chat-settings-view-toggle-record (&optional record)
  "Toggle RECORD, defaulting to the record at point."
  (interactive)
  (setq record (or record (chat-settings-view--record-at-point)))
  (unless record (user-error "No setting at point"))
  (chat-settings-set-enabled
   (chat-settings--record-type record)
   (chat-settings--record-id record)
   (chat-settings--record-revision record)
   (not (chat-settings--record-enabled record)))
  (chat-settings-view-refresh))

(defun chat-settings-view-delete-record (&optional record)
  "Delete RECORD after confirmation."
  (interactive)
  (setq record (or record (chat-settings-view--record-at-point)))
  (unless record (user-error "No setting at point"))
  (when (yes-or-no-p
         (format "%s %s? "
                 (chat-settings-view--text 'settings-delete "Delete")
                 (chat-settings--record-label record)))
    (chat-settings-delete
     (chat-settings--record-type record)
     (chat-settings--record-id record)
     (chat-settings--record-revision record))
    (chat-settings-view-refresh)))

(defun chat-settings-edit--widget (key)
  "Return edit widget KEY."
  (alist-get key chat-settings-edit-widgets))

(defun chat-settings-edit--value (key)
  "Return current value of edit widget KEY."
  (widget-value (chat-settings-edit--widget key)))

(defun chat-settings-edit--scope-choices (type)
  "Return menu choices for setting TYPE."
  (mapcar
   (lambda (scope)
     `(choice-item :tag ,(symbol-name scope) :value ,scope))
   (if (eq type 'personalization)
       chat-settings-personalization-scopes
     chat-settings-rule-scopes)))

(defun chat-settings-edit--put-widget (key widget)
  "Register WIDGET under KEY."
  (push (cons key widget) chat-settings-edit-widgets)
  widget)

(defun chat-settings-edit--field (key label value &optional size)
  "Insert editable field KEY with LABEL, VALUE and optional SIZE."
  (widget-insert label ": ")
  (chat-settings-edit--put-widget
   key (widget-create 'editable-field :size (or size 60)
                      :format "%v" (or value "")))
  (widget-insert "\n"))

(defun chat-settings-edit--menu (key label value choices)
  "Insert menu KEY with LABEL, VALUE and CHOICES."
  (widget-insert label ": ")
  (chat-settings-edit--put-widget
   key (apply #'widget-create 'menu-choice :value value :format "%[%t%]: %v"
              choices))
  (widget-insert "\n"))

(defun chat-settings-edit--lines (value)
  "Return nonblank trimmed lines from VALUE."
  (mapcar #'string-trim (split-string (or value "") "\n" t "[ \t]+")))

(defun chat-settings-edit-save ()
  "Validate and atomically save the current edit form."
  (interactive)
  (let* ((type chat-settings-edit-type)
         (record chat-settings-edit-record)
         (label (string-trim (chat-settings-edit--value 'label)))
         (enabled (chat-settings-edit--value 'enabled))
         (scope (chat-settings-edit--value 'scope))
         (raw-scope-id (string-trim
                        (chat-settings-edit--value 'scope-id)))
         (scope-id (unless (or (eq scope 'global)
                               (string-empty-p raw-scope-id))
                     raw-scope-id)))
    (if (eq type 'personalization)
        (let ((language (string-trim
                         (chat-settings-edit--value 'response-language)))
              (density (chat-settings-edit--value 'explanation-density))
              (interaction (chat-settings-edit--lines
                            (chat-settings-edit--value 'interaction-defaults)))
              (workflow (chat-settings-edit--lines
                         (chat-settings-edit--value 'workflow-preferences))))
          (let ((preferences
                 (delq nil
                       (list
                        (unless (string-empty-p language)
                          (cons 'responseLanguage language))
                        (unless (eq density 'unspecified)
                          (cons 'explanationDensity (symbol-name density)))
                        (and interaction
                             (cons 'interactionDefaults (vconcat interaction)))
                        (and workflow
                             (cons 'workflowPreferences (vconcat workflow)))))))
            (if record
                (chat-personalization-update
                 (chat-personalization-id record)
                 (chat-personalization-revision record)
                 :label label :enabled enabled :scope scope :scope-id scope-id
                 :preferences preferences)
              (chat-personalization-create
               label preferences :enabled enabled :scope scope
               :scope-id scope-id))))
      (let ((content (string-trim (chat-settings-edit--value 'content))))
        (if record
            (chat-agent-rule-update
             (chat-agent-rule-id record) (chat-agent-rule-revision record)
             :label label :enabled enabled :scope scope :scope-id scope-id
             :content content)
          (chat-agent-rule-create
           label content :enabled enabled :scope scope :scope-id scope-id))))
    (let ((parent chat-settings-edit-parent-buffer))
      (kill-buffer (current-buffer))
      (when (buffer-live-p parent)
        (with-current-buffer parent (chat-settings-view-refresh))
        (pop-to-buffer parent)))))

(defun chat-settings-edit-discard ()
  "Discard the current unsaved settings form."
  (interactive)
  (let ((parent chat-settings-edit-parent-buffer))
    (kill-buffer (current-buffer))
    (when (buffer-live-p parent) (pop-to-buffer parent))))

(define-derived-mode chat-settings-edit-mode special-mode "Chat Setting Edit"
  "Major mode for an explicit settings draft."
  (setq-local truncate-lines nil))

(define-key chat-settings-edit-mode-map (kbd "C-c C-c")
            #'chat-settings-edit-save)
(define-key chat-settings-edit-mode-map (kbd "C-c C-k")
            #'chat-settings-edit-discard)

(defun chat-settings-view--open-editor (type &optional record)
  "Open a native edit form for TYPE and optional RECORD."
  (let* ((parent (current-buffer))
         (buffer (get-buffer-create
                  (format "*chat %s setting%s*"
                          (symbol-name type)
                          (if record
                              (concat " " (chat-settings--record-id record))
                            " new")))))
    (with-current-buffer buffer
      (chat-settings-edit-mode)
      (let ((inhibit-read-only t)
            (scope (if record (chat-settings--record-scope record) 'global)))
        (erase-buffer)
        (remove-overlays)
        (setq chat-settings-edit-type type
              chat-settings-edit-record record
              chat-settings-edit-parent-buffer parent
              chat-settings-edit-widgets nil)
        (widget-insert
         (propertize
          (if record
              (chat-settings-view--text 'settings-edit "Edit")
            (chat-settings-view--text 'settings-create "Create"))
          'face '(:height 1.25 :weight bold))
         "\n\n")
        (chat-settings-edit--field
         'label (chat-settings-view--text 'settings-label "Label")
         (and record (chat-settings--record-label record)))
        (widget-insert (chat-settings-view--text 'settings-enabled "Enabled")
                       ": ")
        (chat-settings-edit--put-widget
         'enabled
         (widget-create 'checkbox
                        (if record (chat-settings--record-enabled record) t)))
        (widget-insert "\n")
        (chat-settings-edit--menu
         'scope (chat-settings-view--text 'settings-scope "Scope") scope
         (chat-settings-edit--scope-choices type))
        (chat-settings-edit--field
         'scope-id (chat-settings-view--text 'settings-scope-id "Scope ID")
         (and record (chat-settings--record-scope-id record)))
        (if (eq type 'personalization)
            (let ((preferences
                   (and record (chat-personalization-preferences record))))
              (chat-settings-edit--field
               'response-language
               (chat-settings-view--text 'settings-response-language
                                         "Response language")
               (alist-get 'responseLanguage preferences))
              (chat-settings-edit--menu
               'explanation-density
               (chat-settings-view--text 'settings-explanation-density
                                         "Explanation density")
               (let ((density (alist-get 'explanationDensity preferences)))
                 (if density
                     (chat-settings--enum
                      density chat-settings-explanation-densities
                      "explanation density")
                   'unspecified))
               '((choice-item :tag "unspecified" :value unspecified)
                 (choice-item :tag "concise" :value concise)
                 (choice-item :tag "balanced" :value balanced)
                 (choice-item :tag "detailed" :value detailed)))
              (chat-settings-edit--field
               'interaction-defaults
               (chat-settings-view--text 'settings-interaction-defaults
                                         "Interaction defaults, one per line")
               (mapconcat #'identity
                          (append (alist-get 'interactionDefaults preferences)
                                  nil)
                          "\n") 72)
              (chat-settings-edit--field
               'workflow-preferences
               (chat-settings-view--text 'settings-workflow-preferences
                                         "Workflow preferences, one per line")
               (mapconcat #'identity
                          (append (alist-get 'workflowPreferences preferences)
                                  nil)
                          "\n") 72))
          (chat-settings-edit--field
           'content (chat-settings-view--text 'settings-content "Rule")
           (and record (chat-agent-rule-content record)) 72))
        (widget-insert "\n")
        (widget-create 'push-button
                       :notify (lambda (&rest _ignore)
                                 (chat-settings-edit-save))
                       (chat-settings-view--text 'settings-save "Save"))
        (widget-insert "  ")
        (widget-create 'push-button
                       :notify (lambda (&rest _ignore)
                                 (chat-settings-edit-discard))
                       (chat-settings-view--text 'settings-discard "Discard"))
        (widget-insert "\n")
        (use-local-map widget-keymap)
        (local-set-key (kbd "C-c C-c") #'chat-settings-edit-save)
        (local-set-key (kbd "C-c C-k") #'chat-settings-edit-discard)
        (widget-setup)
        (goto-char (point-min))))
    (pop-to-buffer buffer)))

(defun chat-settings-view-add-personalization ()
  "Open a new personalization draft."
  (interactive)
  (chat-settings-view--open-editor 'personalization))

(defun chat-settings-view-add-rule ()
  "Open a new general Agent rule draft."
  (interactive)
  (chat-settings-view--open-editor 'agent-rule))

(defun chat-settings-view-edit-record (&optional record)
  "Edit RECORD, defaulting to the record at point."
  (interactive)
  (setq record (or record (chat-settings-view--record-at-point)))
  (unless record (user-error "No setting at point"))
  (chat-settings-view--open-editor
   (chat-settings--record-type record) record))

(defun chat-settings-view-preview ()
  "Open an effective settings preview for this view's Session."
  (interactive)
  (let* ((session chat-settings-view-session)
         (session-id (and session (chat-session-id session)))
         (profile (and session
                       (plist-get (chat-session-tool-config session) :profile)))
         (target (and session (chat-work-target-active session)))
         (preview
          (chat-settings-preview
           :session-id session-id
           :profile-id (and profile (format "%s" profile))
           :work-target-ids (and target (list (chat-work-target-id target)))
           :project-root (and session (chat-session-root-directory session))
           :target-path (and session (chat-session-working-directory session))))
         (buffer (get-buffer-create "*chat settings preview*")))
    (with-current-buffer buffer
      (special-mode)
      (let ((inhibit-read-only t))
        (erase-buffer)
        (insert (propertize
                 (chat-settings-view--text 'settings-preview
                                           "Effective Preview")
                 'face '(:height 1.25 :weight bold))
                "\n\n")
        (insert (format "%s: %d\n\n"
                        (chat-settings-view--text 'settings-context-cost
                                                  "Context characters")
                        (plist-get preview :context-chars)))
        (insert (propertize
                 (chat-settings-view--text 'settings-selected "Selected")
                 'face 'bold) "\n")
        (if-let* ((selected (plist-get preview :selected)))
            (dolist (item selected)
              (insert (format "  %d. %s  rev %s  authority=%s  %s%s  priority=%s  %s chars\n"
                              (alist-get 'precedence item)
                              (alist-get 'sourceId item)
                              (alist-get 'revision item)
                              (alist-get 'authority item)
                              (alist-get 'scope item)
                              (if-let* ((scope-id (alist-get 'scopeId item)))
                                  (concat ":" scope-id) "")
                              (alist-get 'priority item)
                              (alist-get 'chars item))))
          (insert "  " (chat-settings-view--text 'settings-none "None") "\n"))
        (insert "\n" (propertize
                        (chat-settings-view--text 'settings-omitted "Omitted")
                        'face 'bold) "\n")
        (if-let* ((omitted (plist-get preview :omitted)))
            (dolist (item omitted)
              (insert (format "  %s  %s\n"
                              (plist-get item :id)
                              (plist-get item :reason))))
          (insert "  " (chat-settings-view--text 'settings-none "None") "\n"))
        (goto-char (point-min))))
    (pop-to-buffer buffer)))

(define-derived-mode chat-settings-view-mode special-mode "Chat Settings"
  "Major mode for native user and Agent settings."
  (setq-local truncate-lines nil))

(define-key chat-settings-view-mode-map (kbd "g") #'chat-settings-view-refresh)
(define-key chat-settings-view-mode-map (kbd "RET")
            #'chat-settings-view-inspect-record)
(define-key chat-settings-view-mode-map (kbd "e")
            #'chat-settings-view-edit-record)
(define-key chat-settings-view-mode-map (kbd "t")
            #'chat-settings-view-toggle-record)
(define-key chat-settings-view-mode-map (kbd "v")
            #'chat-settings-view-validate)
(define-key chat-settings-view-mode-map (kbd "p")
            #'chat-settings-view-preview)
(define-key chat-settings-view-mode-map (kbd "a")
            #'chat-settings-view-add-personalization)
(define-key chat-settings-view-mode-map (kbd "A")
            #'chat-settings-view-add-rule)

;;;###autoload
(defun chat-settings (&optional session)
  "Open native settings for optional SESSION."
  (interactive)
  (let ((buffer (get-buffer-create "*chat settings*")))
    (with-current-buffer buffer
      (chat-settings-view-mode)
      (setq chat-settings-view-session
            (or session
                (and (boundp 'chat--current-session)
                     chat--current-session)))
      (chat-settings-view-refresh))
    (pop-to-buffer buffer)))

(chat-i18n-register
 'zh-CN
 '((settings-title . "Chat 设置")
   (settings-personalization . "个性化")
   (settings-agent-rules . "通用 Agent 规则")
   (settings-add-personalization . "新增个性化")
   (settings-add-rule . "新增 Agent 规则")
   (settings-preview . "生效预览")
   (settings-edit . "编辑")
   (settings-enable . "启用")
   (settings-disable . "停用")
   (settings-inspect . "查看")
   (settings-delete . "删除")
   (settings-none . "无")
   (settings-valid . "设置校验通过")
   (settings-create . "新建")
   (settings-label . "名称")
   (settings-enabled . "启用")
   (settings-scope . "作用域")
   (settings-scope-id . "作用域 ID")
   (settings-response-language . "回复语言")
   (settings-explanation-density . "解释密度")
   (settings-interaction-defaults . "交互偏好，每行一项")
   (settings-workflow-preferences . "工作流偏好，每行一项")
   (settings-content . "规则")
   (settings-save . "保存")
   (settings-discard . "放弃")
   (settings-context-cost . "上下文字符数")
   (settings-selected . "已选择")
   (settings-omitted . "未选择")))

(provide 'chat-settings-view)
;;; chat-settings-view.el ends here
