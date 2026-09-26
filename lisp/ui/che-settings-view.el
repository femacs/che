;;; che-settings-view.el --- Native settings buffers -*- lexical-binding: t; -*-

;; Copyright (C) 2026 che contributors
;; License: 1PL (One Public License) - https://license.pub/1pl/

;;; Commentary:

;; One ordinary Emacs surface manages personalization and general Agent rules.
;; Editing happens in a native widget buffer with explicit Save and Discard
;; actions; every write still passes through `che-settings'.

;;; Code:

(require 'button)
(require 'seq)
(require 'subr-x)
(require 'widget)
(require 'wid-edit)
(require 'che-i18n)
(require 'che-session)
(require 'che-settings)
(require 'che-work-target)

(defvar-local che-settings-view-session nil)
(defvar-local che-settings-view-records nil)
(defvar-local che-settings-edit-type nil)
(defvar-local che-settings-edit-record nil)
(defvar-local che-settings-edit-parent-buffer nil)
(defvar-local che-settings-edit-widgets nil)

(defun che-settings-view--text (key fallback &rest args)
  "Return localized KEY with FALLBACK formatted by ARGS."
  (apply #'che-i18n key fallback args))

(defun che-settings-view--record-at-point ()
  "Return the setting record represented at point."
  (or (get-text-property (point) 'che-settings-record)
      (and (> (point) (point-min))
           (get-text-property (1- (point)) 'che-settings-record))))

(defun che-settings-view--type-at-point ()
  "Return the setting type represented at point."
  (when-let* ((record (che-settings-view--record-at-point)))
    (che-settings--record-type record)))

(defun che-settings-view--insert-action (label action record)
  "Insert LABEL button invoking ACTION for RECORD."
  (insert "  ")
  (insert-text-button
   label 'follow-link t 'help-echo label
   'action (lambda (_button) (funcall action record))))

(defun che-settings-view--insert-record (record)
  "Insert one actionable RECORD row."
  (let ((start (point))
        (scope (che-settings--record-scope record))
        (scope-id (che-settings--record-scope-id record)))
    (insert (format "  [%s] %-28s  %-12s  rev %-4d"
                    (if (che-settings--record-enabled record) "on " "off")
                    (truncate-string-to-width
                     (che-settings--record-label record) 28 nil nil t)
                    (if scope-id
                        (format "%s:%s" scope
                                (truncate-string-to-width scope-id 18 nil nil t))
                      (symbol-name scope))
                    (che-settings--record-revision record)))
    (che-settings-view--insert-action
     (che-settings-view--text 'settings-edit "Edit")
     #'che-settings-view-edit-record record)
    (che-settings-view--insert-action
     (if (che-settings--record-enabled record)
         (che-settings-view--text 'settings-disable "Disable")
       (che-settings-view--text 'settings-enable "Enable"))
     #'che-settings-view-toggle-record record)
    (che-settings-view--insert-action
     (che-settings-view--text 'settings-inspect "Inspect")
     #'che-settings-view-inspect-record record)
    (che-settings-view--insert-action
     (che-settings-view--text 'settings-delete "Delete")
     #'che-settings-view-delete-record record)
    (insert "\n")
    (add-text-properties start (point)
                         (list 'che-settings-record record))))

(defun che-settings-view-refresh ()
  "Refresh the native settings surface."
  (interactive)
  (let ((inhibit-read-only t)
        (personalizations (che-personalization-list))
        (rules (che-agent-rule-list)))
    (setq che-settings-view-records (append personalizations rules))
    (erase-buffer)
    (insert (propertize
             (che-settings-view--text 'settings-title "Chat Settings")
             'face '(:height 1.35 :weight bold))
            "\n\n")
    (insert-text-button
     (che-settings-view--text 'settings-add-personalization
                               "Add Personalization")
     'follow-link t 'action (lambda (_button)
                              (che-settings-view-add-personalization)))
    (insert "  ")
    (insert-text-button
     (che-settings-view--text 'settings-add-rule "Add Agent Rule")
     'follow-link t 'action (lambda (_button)
                              (che-settings-view-add-rule)))
    (insert "  ")
    (insert-text-button
     (che-settings-view--text 'settings-preview "Effective Preview")
     'follow-link t 'action (lambda (_button)
                              (che-settings-view-preview)))
    (insert "\n\n")
    (insert (propertize
             (che-settings-view--text 'settings-personalization
                                       "Personalization")
             'face '(:weight bold :height 1.15)) "\n")
    (if personalizations
        (mapc #'che-settings-view--insert-record personalizations)
      (insert "  " (che-settings-view--text 'settings-none "None") "\n"))
    (insert "\n" (propertize
                    (che-settings-view--text 'settings-agent-rules
                                              "General Agent Rules")
                    'face '(:weight bold :height 1.15)) "\n")
    (if rules
        (mapc #'che-settings-view--insert-record rules)
      (insert "  " (che-settings-view--text 'settings-none "None") "\n"))
    (insert "\n")
    (goto-char (point-min))))

(defun che-settings-view--record-detail (record)
  "Return a bounded readable projection of RECORD."
  (let ((base
         `((type . ,(che-settings--record-type record))
           (id . ,(che-settings--record-id record))
           (revision . ,(che-settings--record-revision record))
           (label . ,(che-settings--record-label record))
           (enabled . ,(che-settings--record-enabled record))
           (scope . ,(che-settings--record-scope record))
           (scope-id . ,(che-settings--record-scope-id record)))))
    (append
     base
     (if (che-personalization-p record)
         `((preferences . ,(che-personalization-preferences record))
           (digest . ,(che-personalization-digest record)))
       `((content . ,(che-agent-rule-content record))
         (digest . ,(che-agent-rule-digest record)))))))

(defun che-settings-view-inspect-record (&optional record)
  "Inspect RECORD, defaulting to the record at point."
  (interactive)
  (setq record (or record (che-settings-view--record-at-point)))
  (unless record (user-error "No setting at point"))
  (let ((buffer (get-buffer-create
                 (format "*chat setting %s*"
                         (che-settings--record-id record)))))
    (with-current-buffer buffer
      (special-mode)
      (let ((inhibit-read-only t))
        (erase-buffer)
        (insert (pp-to-string (che-settings-view--record-detail record)))
        (goto-char (point-min))))
    (pop-to-buffer buffer)))

(defun che-settings-view-validate (&optional record)
  "Validate RECORD, defaulting to the record at point."
  (interactive)
  (setq record (or record (che-settings-view--record-at-point)))
  (unless record (user-error "No setting at point"))
  (che-settings-record-validate record)
  (message "%s"
           (che-settings-view--text 'settings-valid "Setting is valid")))

(defun che-settings-view-toggle-record (&optional record)
  "Toggle RECORD, defaulting to the record at point."
  (interactive)
  (setq record (or record (che-settings-view--record-at-point)))
  (unless record (user-error "No setting at point"))
  (che-settings-set-enabled
   (che-settings--record-type record)
   (che-settings--record-id record)
   (che-settings--record-revision record)
   (not (che-settings--record-enabled record)))
  (che-settings-view-refresh))

(defun che-settings-view-delete-record (&optional record)
  "Delete RECORD after confirmation."
  (interactive)
  (setq record (or record (che-settings-view--record-at-point)))
  (unless record (user-error "No setting at point"))
  (when (yes-or-no-p
         (format "%s %s? "
                 (che-settings-view--text 'settings-delete "Delete")
                 (che-settings--record-label record)))
    (che-settings-delete
     (che-settings--record-type record)
     (che-settings--record-id record)
     (che-settings--record-revision record))
    (che-settings-view-refresh)))

(defun che-settings-edit--widget (key)
  "Return edit widget KEY."
  (alist-get key che-settings-edit-widgets))

(defun che-settings-edit--value (key)
  "Return current value of edit widget KEY."
  (widget-value (che-settings-edit--widget key)))

(defun che-settings-edit--scope-choices (type)
  "Return menu choices for setting TYPE."
  (mapcar
   (lambda (scope)
     `(choice-item :tag ,(symbol-name scope) :value ,scope))
   (if (eq type 'personalization)
       che-settings-personalization-scopes
     che-settings-rule-scopes)))

(defun che-settings-edit--put-widget (key widget)
  "Register WIDGET under KEY."
  (push (cons key widget) che-settings-edit-widgets)
  widget)

(defun che-settings-edit--field (key label value &optional size)
  "Insert editable field KEY with LABEL, VALUE and optional SIZE."
  (widget-insert label ": ")
  (che-settings-edit--put-widget
   key (widget-create 'editable-field :size (or size 60)
                      :format "%v" (or value "")))
  (widget-insert "\n"))

(defun che-settings-edit--menu (key label value choices)
  "Insert menu KEY with LABEL, VALUE and CHOICES."
  (widget-insert label ": ")
  (che-settings-edit--put-widget
   key (apply #'widget-create 'menu-choice :value value :format "%[%t%]: %v"
              choices))
  (widget-insert "\n"))

(defun che-settings-edit--lines (value)
  "Return nonblank trimmed lines from VALUE."
  (mapcar #'string-trim (split-string (or value "") "\n" t "[ \t]+")))

(defun che-settings-edit-save ()
  "Validate and atomically save the current edit form."
  (interactive)
  (let* ((type che-settings-edit-type)
         (record che-settings-edit-record)
         (label (string-trim (che-settings-edit--value 'label)))
         (enabled (che-settings-edit--value 'enabled))
         (scope (che-settings-edit--value 'scope))
         (raw-scope-id (string-trim
                        (che-settings-edit--value 'scope-id)))
         (scope-id (unless (or (eq scope 'global)
                               (string-empty-p raw-scope-id))
                     raw-scope-id)))
    (if (eq type 'personalization)
        (let ((language (string-trim
                         (che-settings-edit--value 'response-language)))
              (density (che-settings-edit--value 'explanation-density))
              (interaction (che-settings-edit--lines
                            (che-settings-edit--value 'interaction-defaults)))
              (workflow (che-settings-edit--lines
                         (che-settings-edit--value 'workflow-preferences))))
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
                (che-personalization-update
                 (che-personalization-id record)
                 (che-personalization-revision record)
                 :label label :enabled enabled :scope scope :scope-id scope-id
                 :preferences preferences)
              (che-personalization-create
               label preferences :enabled enabled :scope scope
               :scope-id scope-id))))
      (let ((content (string-trim (che-settings-edit--value 'content))))
        (if record
            (che-agent-rule-update
             (che-agent-rule-id record) (che-agent-rule-revision record)
             :label label :enabled enabled :scope scope :scope-id scope-id
             :content content)
          (che-agent-rule-create
           label content :enabled enabled :scope scope :scope-id scope-id))))
    (let ((parent che-settings-edit-parent-buffer))
      (kill-buffer (current-buffer))
      (when (buffer-live-p parent)
        (with-current-buffer parent (che-settings-view-refresh))
        (pop-to-buffer parent)))))

(defun che-settings-edit-discard ()
  "Discard the current unsaved settings form."
  (interactive)
  (let ((parent che-settings-edit-parent-buffer))
    (kill-buffer (current-buffer))
    (when (buffer-live-p parent) (pop-to-buffer parent))))

(define-derived-mode che-settings-edit-mode special-mode "Chat Setting Edit"
  "Major mode for an explicit settings draft."
  (setq-local truncate-lines nil))

(define-key che-settings-edit-mode-map (kbd "C-c C-c")
            #'che-settings-edit-save)
(define-key che-settings-edit-mode-map (kbd "C-c C-k")
            #'che-settings-edit-discard)

(defun che-settings-view--open-editor (type &optional record)
  "Open a native edit form for TYPE and optional RECORD."
  (let* ((parent (current-buffer))
         (buffer (get-buffer-create
                  (format "*chat %s setting%s*"
                          (symbol-name type)
                          (if record
                              (concat " " (che-settings--record-id record))
                            " new")))))
    (with-current-buffer buffer
      (che-settings-edit-mode)
      (let ((inhibit-read-only t)
            (scope (if record (che-settings--record-scope record) 'global)))
        (erase-buffer)
        (remove-overlays)
        (setq che-settings-edit-type type
              che-settings-edit-record record
              che-settings-edit-parent-buffer parent
              che-settings-edit-widgets nil)
        (widget-insert
         (propertize
          (if record
              (che-settings-view--text 'settings-edit "Edit")
            (che-settings-view--text 'settings-create "Create"))
          'face '(:height 1.25 :weight bold))
         "\n\n")
        (che-settings-edit--field
         'label (che-settings-view--text 'settings-label "Label")
         (and record (che-settings--record-label record)))
        (widget-insert (che-settings-view--text 'settings-enabled "Enabled")
                       ": ")
        (che-settings-edit--put-widget
         'enabled
         (widget-create 'checkbox
                        (if record (che-settings--record-enabled record) t)))
        (widget-insert "\n")
        (che-settings-edit--menu
         'scope (che-settings-view--text 'settings-scope "Scope") scope
         (che-settings-edit--scope-choices type))
        (che-settings-edit--field
         'scope-id (che-settings-view--text 'settings-scope-id "Scope ID")
         (and record (che-settings--record-scope-id record)))
        (if (eq type 'personalization)
            (let ((preferences
                   (and record (che-personalization-preferences record))))
              (che-settings-edit--field
               'response-language
               (che-settings-view--text 'settings-response-language
                                         "Response language")
               (alist-get 'responseLanguage preferences))
              (che-settings-edit--menu
               'explanation-density
               (che-settings-view--text 'settings-explanation-density
                                         "Explanation density")
               (let ((density (alist-get 'explanationDensity preferences)))
                 (if density
                     (che-settings--enum
                      density che-settings-explanation-densities
                      "explanation density")
                   'unspecified))
               '((choice-item :tag "unspecified" :value unspecified)
                 (choice-item :tag "concise" :value concise)
                 (choice-item :tag "balanced" :value balanced)
                 (choice-item :tag "detailed" :value detailed)))
              (che-settings-edit--field
               'interaction-defaults
               (che-settings-view--text 'settings-interaction-defaults
                                         "Interaction defaults, one per line")
               (mapconcat #'identity
                          (append (alist-get 'interactionDefaults preferences)
                                  nil)
                          "\n") 72)
              (che-settings-edit--field
               'workflow-preferences
               (che-settings-view--text 'settings-workflow-preferences
                                         "Workflow preferences, one per line")
               (mapconcat #'identity
                          (append (alist-get 'workflowPreferences preferences)
                                  nil)
                          "\n") 72))
          (che-settings-edit--field
           'content (che-settings-view--text 'settings-content "Rule")
           (and record (che-agent-rule-content record)) 72))
        (widget-insert "\n")
        (widget-create 'push-button
                       :notify (lambda (&rest _ignore)
                                 (che-settings-edit-save))
                       (che-settings-view--text 'settings-save "Save"))
        (widget-insert "  ")
        (widget-create 'push-button
                       :notify (lambda (&rest _ignore)
                                 (che-settings-edit-discard))
                       (che-settings-view--text 'settings-discard "Discard"))
        (widget-insert "\n")
        (use-local-map widget-keymap)
        (local-set-key (kbd "C-c C-c") #'che-settings-edit-save)
        (local-set-key (kbd "C-c C-k") #'che-settings-edit-discard)
        (widget-setup)
        (goto-char (point-min))))
    (pop-to-buffer buffer)))

(defun che-settings-view-add-personalization ()
  "Open a new personalization draft."
  (interactive)
  (che-settings-view--open-editor 'personalization))

(defun che-settings-view-add-rule ()
  "Open a new general Agent rule draft."
  (interactive)
  (che-settings-view--open-editor 'agent-rule))

(defun che-settings-view-edit-record (&optional record)
  "Edit RECORD, defaulting to the record at point."
  (interactive)
  (setq record (or record (che-settings-view--record-at-point)))
  (unless record (user-error "No setting at point"))
  (che-settings-view--open-editor
   (che-settings--record-type record) record))

(defun che-settings-view-preview ()
  "Open an effective settings preview for this view's Session."
  (interactive)
  (let* ((session che-settings-view-session)
         (session-id (and session (che-session-id session)))
         (profile (and session
                       (plist-get (che-session-tool-config session) :profile)))
         (target (and session (che-work-target-active session)))
         (preview
          (che-settings-preview
           :session-id session-id
           :profile-id (and profile (format "%s" profile))
           :work-target-ids (and target (list (che-work-target-id target)))
           :project-root (and session (che-session-root-directory session))
           :target-path (and session (che-session-working-directory session))))
         (buffer (get-buffer-create "*chat settings preview*")))
    (with-current-buffer buffer
      (special-mode)
      (let ((inhibit-read-only t))
        (erase-buffer)
        (insert (propertize
                 (che-settings-view--text 'settings-preview
                                           "Effective Preview")
                 'face '(:height 1.25 :weight bold))
                "\n\n")
        (insert (format "%s: %d\n\n"
                        (che-settings-view--text 'settings-context-cost
                                                  "Context characters")
                        (plist-get preview :context-chars)))
        (insert (propertize
                 (che-settings-view--text 'settings-selected "Selected")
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
          (insert "  " (che-settings-view--text 'settings-none "None") "\n"))
        (insert "\n" (propertize
                        (che-settings-view--text 'settings-omitted "Omitted")
                        'face 'bold) "\n")
        (if-let* ((omitted (plist-get preview :omitted)))
            (dolist (item omitted)
              (insert (format "  %s  %s\n"
                              (plist-get item :id)
                              (plist-get item :reason))))
          (insert "  " (che-settings-view--text 'settings-none "None") "\n"))
        (goto-char (point-min))))
    (pop-to-buffer buffer)))

(define-derived-mode che-settings-view-mode special-mode "Chat Settings"
  "Major mode for native user and Agent settings."
  (setq-local truncate-lines nil))

(define-key che-settings-view-mode-map (kbd "g") #'che-settings-view-refresh)
(define-key che-settings-view-mode-map (kbd "RET")
            #'che-settings-view-inspect-record)
(define-key che-settings-view-mode-map (kbd "e")
            #'che-settings-view-edit-record)
(define-key che-settings-view-mode-map (kbd "t")
            #'che-settings-view-toggle-record)
(define-key che-settings-view-mode-map (kbd "v")
            #'che-settings-view-validate)
(define-key che-settings-view-mode-map (kbd "p")
            #'che-settings-view-preview)
(define-key che-settings-view-mode-map (kbd "a")
            #'che-settings-view-add-personalization)
(define-key che-settings-view-mode-map (kbd "A")
            #'che-settings-view-add-rule)

;;;###autoload
(defun che-settings (&optional session)
  "Open native settings for optional SESSION."
  (interactive)
  (let ((buffer (get-buffer-create "*chat settings*")))
    (with-current-buffer buffer
      (che-settings-view-mode)
      (setq che-settings-view-session
            (or session
                (and (boundp 'che--current-session)
                     che--current-session)))
      (che-settings-view-refresh))
    (pop-to-buffer buffer)))

(che-i18n-register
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

(provide 'che-settings-view)
;;; che-settings-view.el ends here
