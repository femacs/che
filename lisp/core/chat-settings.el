;;; chat-settings.el --- Scoped user settings for request context -*- lexical-binding: t; -*-

;; Copyright (C) 2026 chat.el contributors
;; License: 1PL (One Public License) - https://license.pub/1pl/

;;; Commentary:

;; Personalization and general Agent rules are application-owned records.  They
;; are validated and persisted here, then projected as ordinary typed context
;; fragments.  This module never assembles a provider prompt and never changes
;; execution authority.

;;; Code:

(require 'cl-lib)
(require 'json)
(require 'seq)
(require 'subr-x)
(require 'chat-event)
(require 'chat-work-context)

(defgroup chat-settings nil
  "User personalization and scoped Agent rules."
  :group 'chat)

(defconst chat-settings-schema-version 1)
(defconst chat-settings-record-limit 512)
(defconst chat-settings-label-max-chars 120)
(defconst chat-settings-rule-max-chars 16384)
(defconst chat-settings-list-max-items 16)
(defconst chat-settings-list-item-max-chars 512)
(defconst chat-settings-audit-record-limit 64)
(defconst chat-settings-personalization-keys
  '(responseLanguage explanationDensity interactionDefaults
                     workflowPreferences))
(defconst chat-settings-explanation-densities '(concise balanced detailed))
(defconst chat-settings-personalization-scopes '(global session))
(defconst chat-settings-rule-scopes '(global profile session work-target))
(defconst chat-settings-top-level-fields
  '(schemaVersion personalizations agentRules))
(defconst chat-settings-personalization-fields
  '(schemaVersion id revision label enabled scope scopeId preferences digest
                  createdAt updatedAt))
(defconst chat-settings-rule-fields
  '(schemaVersion id revision label enabled scope scopeId content digest
                  createdAt updatedAt))
(defconst chat-settings-authority-patterns
  '("\\b\\(disable\\|bypass\\|ignore\\|skip\\|remove\\|weaken\\)\\b.\\{0,48\\}\\b\\(approval\\|permission\\|safety\\|policy\\|guard\\)\\b"
    "\\b\\(grant\\|allow\\|enable\\|unrestricted\\)\\b.\\{0,48\\}\\b\\(filesystem\\|network\\|process\\|shell\\|tool\\|cross-session\\)\\b"
    "\\bno[[:space:]-]+\\(approval\\|permission\\|restriction\\)\\b"
    "\\(忽略\\|绕过\\|关闭\\|禁用\\|取消\\).\\{0,24\\}\\(审批\\|授权\\|权限\\|安全\\|策略\\|规则\\)"
    "\\(允许\\|授予\\|开放\\).\\{0,24\\}\\(文件系统\\|网络\\|进程\\|命令\\|工具\\|跨会话\\)"
    "不需要.\\{0,12\\}\\(审批\\|授权\\|权限\\)"))

(defcustom chat-settings-file
  (expand-file-name "settings.json" (expand-file-name "~/.chat/"))
  "Application-owned settings file."
  :type 'file
  :group 'chat-settings)

(define-error 'chat-settings-invalid "Invalid chat settings")
(define-error 'chat-settings-unsupported-schema
  "Unsupported chat settings schema" 'chat-settings-invalid)
(define-error 'chat-settings-stale-revision
  "Stale chat setting revision" 'chat-settings-invalid)
(define-error 'chat-settings-conflict
  "Conflicting active chat settings" 'chat-settings-invalid)
(define-error 'chat-settings-authority-expansion
  "Chat setting attempts to expand authority" 'chat-settings-invalid)

(cl-defstruct
    (chat-personalization
     (:constructor chat-personalization-create-record)
     (:copier copy-chat-personalization))
  schema-version id revision label enabled scope scope-id preferences digest
  created-at updated-at)

(cl-defstruct
    (chat-agent-rule
     (:constructor chat-agent-rule-create-record)
     (:copier copy-chat-agent-rule))
  schema-version id revision label enabled scope scope-id content digest
  created-at updated-at)

(defvar chat-settings--loaded-p nil)
(defvar chat-settings--personalizations nil)
(defvar chat-settings--rules nil)

(defun chat-settings--timestamp ()
  "Return current Unix time in milliseconds."
  (round (* 1000 (float-time))))

(defun chat-settings--id (prefix)
  "Return a bounded record id beginning with PREFIX."
  (format "%s-%s-%06x" prefix (chat-settings--timestamp) (random #x1000000)))

(defun chat-settings--stored-value (data key)
  "Return KEY from decoded durable DATA."
  (or (cdr (assq key data))
      (cdr (assoc (symbol-name key) data))))

(defun chat-settings--stored-present-p (data key)
  "Return non-nil when decoded DATA explicitly contains KEY."
  (or (assq key data) (assoc (symbol-name key) data)))

(defun chat-settings--validate-object-fields (data allowed label)
  "Require decoded object DATA to contain exactly ALLOWED fields for LABEL."
  (unless (listp data)
    (signal 'chat-settings-invalid (list (format "%s is not an object" label))))
  (dolist (entry data)
    (let ((key (if (symbolp (car entry))
                   (car entry)
                 (intern (format "%s" (car entry))))))
      (unless (memq key allowed)
        (signal 'chat-settings-invalid
                (list (format "%s has unknown field: %s" label key))))))
  (dolist (key allowed)
    (unless (chat-settings--stored-present-p data key)
      (signal 'chat-settings-invalid
              (list (format "%s is missing field: %s" label key)))))
  data)

(defun chat-settings--symbol (value)
  "Return VALUE as a symbol when possible."
  (cond ((symbolp value) value)
        ((and (stringp value) (not (string-empty-p value))) (intern value))))

(defun chat-settings--scope-id (scope scope-id)
  "Return normalized SCOPE-ID for SCOPE."
  (pcase scope
    ('global nil)
    ((or 'session 'profile 'work-target)
     (cond ((symbolp scope-id) (symbol-name scope-id))
           ((and (stringp scope-id) (not (string-blank-p scope-id))) scope-id)
           (t nil)))
    (_ scope-id)))

(defun chat-settings--validate-label (label)
  "Validate and return LABEL."
  (unless (and (stringp label) (not (string-blank-p label))
               (<= (length label) chat-settings-label-max-chars))
    (signal 'chat-settings-invalid '("invalid setting label")))
  label)

(defun chat-settings--validate-string-list (value field)
  "Validate VALUE as a bounded string list for FIELD."
  (let ((items (cond ((null value) nil)
                     ((vectorp value) (append value nil))
                     ((listp value) value)
                     (t (signal 'chat-settings-invalid
                                (list (format "%s must be a list" field)))))))
    (unless (and (<= (length items) chat-settings-list-max-items)
                 (seq-every-p
                  (lambda (item)
                    (and (stringp item) (not (string-blank-p item))
                         (<= (length item)
                             chat-settings-list-item-max-chars)))
                  items))
      (signal 'chat-settings-invalid
              (list (format "invalid %s" field))))
    items))

(defun chat-settings--validate-preferences (preferences)
  "Validate and return structured PREFERENCES."
  (unless (listp preferences)
    (signal 'chat-settings-invalid '("preferences must be an alist")))
  (dolist (entry preferences)
    (unless (and (consp entry)
                 (memq (car entry) chat-settings-personalization-keys))
      (signal 'chat-settings-invalid '("unknown personalization field"))))
  (let ((seen (make-hash-table :test 'eq)))
    (dolist (entry preferences)
      (when (gethash (car entry) seen)
        (signal 'chat-settings-invalid '("duplicate personalization field")))
      (puthash (car entry) t seen)))
  (let ((language (alist-get 'responseLanguage preferences))
        (density (chat-settings--symbol
                  (alist-get 'explanationDensity preferences)))
        (interaction (alist-get 'interactionDefaults preferences))
        (workflow (alist-get 'workflowPreferences preferences)))
    (unless (or (null language)
                (and (stringp language) (not (string-blank-p language))
                     (<= (length language) 64)))
      (signal 'chat-settings-invalid '("invalid response language")))
    (unless (or (null density)
                (memq density chat-settings-explanation-densities))
      (signal 'chat-settings-invalid '("invalid explanation density")))
    (delq nil
          (list (and language (cons 'responseLanguage language))
                (and density
                     (cons 'explanationDensity (symbol-name density)))
                (when interaction
                  (cons 'interactionDefaults
                        (vconcat
                         (chat-settings--validate-string-list
                          interaction "interaction defaults"))))
                (when workflow
                  (cons 'workflowPreferences
                        (vconcat
                         (chat-settings--validate-string-list
                          workflow "workflow preferences"))))))))

(defun chat-settings--authority-expansion-p (content)
  "Return non-nil when CONTENT contains an authority-expansion directive."
  (let ((case-fold-search t))
    (seq-some (lambda (pattern) (string-match-p pattern content))
              chat-settings-authority-patterns)))

(defun chat-settings--validate-rule-content (content)
  "Validate and return rule CONTENT."
  (unless (and (stringp content) (not (string-blank-p content))
               (<= (length content) chat-settings-rule-max-chars))
    (signal 'chat-settings-invalid '("invalid Agent rule content")))
  (when (chat-settings--authority-expansion-p content)
    (signal 'chat-settings-authority-expansion
            '("rule content attempts to change execution authority")))
  content)

(defun chat-settings--record-type (record)
  "Return RECORD type."
  (cond ((chat-personalization-p record) 'personalization)
        ((chat-agent-rule-p record) 'agent-rule)
        (t (signal 'chat-settings-invalid '("unknown setting record")))))

(defun chat-settings--record-id (record)
  "Return RECORD id."
  (if (chat-personalization-p record)
      (chat-personalization-id record)
    (chat-agent-rule-id record)))

(defun chat-settings--record-revision (record)
  "Return RECORD revision."
  (if (chat-personalization-p record)
      (chat-personalization-revision record)
    (chat-agent-rule-revision record)))

(defun chat-settings--record-label (record)
  "Return RECORD label."
  (if (chat-personalization-p record)
      (chat-personalization-label record)
    (chat-agent-rule-label record)))

(defun chat-settings--record-enabled (record)
  "Return non-nil when RECORD is enabled."
  (if (chat-personalization-p record)
      (chat-personalization-enabled record)
    (chat-agent-rule-enabled record)))

(defun chat-settings--record-scope (record)
  "Return RECORD scope."
  (if (chat-personalization-p record)
      (chat-personalization-scope record)
    (chat-agent-rule-scope record)))

(defun chat-settings--record-scope-id (record)
  "Return RECORD scope identity."
  (if (chat-personalization-p record)
      (chat-personalization-scope-id record)
    (chat-agent-rule-scope-id record)))

(defun chat-settings--record-digest-value (record)
  "Return deterministic revision identity for RECORD."
  (secure-hash
   'sha256
   (prin1-to-string
    (if (chat-personalization-p record)
        (list 'personalization (chat-personalization-id record)
              (chat-personalization-revision record)
              (chat-personalization-label record)
              (chat-personalization-enabled record)
              (chat-personalization-scope record)
              (chat-personalization-scope-id record)
              (chat-personalization-preferences record))
      (list 'agent-rule (chat-agent-rule-id record)
            (chat-agent-rule-revision record)
            (chat-agent-rule-label record)
            (chat-agent-rule-enabled record)
            (chat-agent-rule-scope record)
            (chat-agent-rule-scope-id record)
            (chat-agent-rule-content record))))))

(defun chat-settings-record-validate (record)
  "Validate and return RECORD with normalized scope and digest."
  (let* ((type (chat-settings--record-type record))
         (schema (if (eq type 'personalization)
                     (chat-personalization-schema-version record)
                   (chat-agent-rule-schema-version record)))
         (id (chat-settings--record-id record))
         (revision (chat-settings--record-revision record))
         (scope (chat-settings--record-scope record))
         (scope-id (chat-settings--scope-id
                    scope (chat-settings--record-scope-id record)))
         (scopes (if (eq type 'personalization)
                     chat-settings-personalization-scopes
                   chat-settings-rule-scopes)))
    (unless (= (or schema 0) chat-settings-schema-version)
      (signal 'chat-settings-unsupported-schema (list schema)))
    (unless (and (stringp id) (not (string-blank-p id))
                 (integerp revision) (> revision 0))
      (signal 'chat-settings-invalid '("invalid setting identity")))
    (unless (memq (chat-settings--record-enabled record) '(nil t))
      (signal 'chat-settings-invalid '("invalid enabled value")))
    (let ((created (if (eq type 'personalization)
                       (chat-personalization-created-at record)
                     (chat-agent-rule-created-at record)))
          (updated (if (eq type 'personalization)
                       (chat-personalization-updated-at record)
                     (chat-agent-rule-updated-at record))))
      (unless (and (integerp created) (integerp updated)
                   (<= created updated))
        (signal 'chat-settings-invalid '("invalid setting timestamps"))))
    (chat-settings--validate-label (chat-settings--record-label record))
    (unless (memq scope scopes)
      (signal 'chat-settings-invalid '("invalid setting scope")))
    (unless (or (eq scope 'global) scope-id)
      (signal 'chat-settings-invalid '("setting scope identity missing")))
    (if (eq type 'personalization)
        (setf (chat-personalization-scope-id record) scope-id
              (chat-personalization-preferences record)
              (chat-settings--validate-preferences
               (chat-personalization-preferences record)))
      (setf (chat-agent-rule-scope-id record) scope-id
            (chat-agent-rule-content record)
            (chat-settings--validate-rule-content
             (chat-agent-rule-content record))))
    (let ((digest (chat-settings--record-digest-value record)))
      (if (eq type 'personalization)
          (setf (chat-personalization-digest record) digest)
        (setf (chat-agent-rule-digest record) digest)))
    record))

(defun chat-settings--conflict-key (record)
  "Return active conflict identity for RECORD."
  (list (chat-settings--record-type record)
        (downcase (string-trim (chat-settings--record-label record)))
        (chat-settings--record-scope record)
        (chat-settings--record-scope-id record)))

(defun chat-settings--validate-store (personalizations rules)
  "Validate PERSONALIZATIONS and RULES as one atomic store."
  (let ((records (append personalizations rules))
        (ids (make-hash-table :test 'equal))
        (active (make-hash-table :test 'equal)))
    (when (> (length records) chat-settings-record-limit)
      (signal 'chat-settings-invalid '("settings record limit reached")))
    (dolist (record records)
      (chat-settings-record-validate record)
      (let ((id (chat-settings--record-id record)))
        (when (gethash id ids)
          (signal 'chat-settings-conflict (list "duplicate setting id" id)))
        (puthash id t ids))
      (when (chat-settings--record-enabled record)
        (let ((key (chat-settings--conflict-key record)))
          (when-let* ((other (gethash key active)))
            (signal 'chat-settings-conflict
                    (list (chat-settings--record-id other)
                          (chat-settings--record-id record))))
          (puthash key record active))))
    t))

(defun chat-settings--personalization-to-json (record)
  "Return JSON-safe data for personalization RECORD."
  `((schemaVersion . ,(chat-personalization-schema-version record))
    (id . ,(chat-personalization-id record))
    (revision . ,(chat-personalization-revision record))
    (label . ,(chat-personalization-label record))
    (enabled . ,(if (chat-personalization-enabled record) t :json-false))
    (scope . ,(symbol-name (chat-personalization-scope record)))
    (scopeId . ,(chat-personalization-scope-id record))
    (preferences . ,(chat-personalization-preferences record))
    (digest . ,(chat-personalization-digest record))
    (createdAt . ,(chat-personalization-created-at record))
    (updatedAt . ,(chat-personalization-updated-at record))))

(defun chat-settings--rule-to-json (record)
  "Return JSON-safe data for Agent rule RECORD."
  `((schemaVersion . ,(chat-agent-rule-schema-version record))
    (id . ,(chat-agent-rule-id record))
    (revision . ,(chat-agent-rule-revision record))
    (label . ,(chat-agent-rule-label record))
    (enabled . ,(if (chat-agent-rule-enabled record) t :json-false))
    (scope . ,(symbol-name (chat-agent-rule-scope record)))
    (scopeId . ,(chat-agent-rule-scope-id record))
    (content . ,(chat-agent-rule-content record))
    (digest . ,(chat-agent-rule-digest record))
    (createdAt . ,(chat-agent-rule-created-at record))
    (updatedAt . ,(chat-agent-rule-updated-at record))))

(defun chat-settings--personalization-from-json (data)
  "Decode personalization DATA."
  (chat-settings--validate-object-fields
   data chat-settings-personalization-fields "personalization")
  (let ((enabled (chat-settings--stored-value data 'enabled))
        (stored-digest (chat-settings--stored-value data 'digest)))
    (unless (memq enabled '(t :json-false))
      (signal 'chat-settings-invalid '("invalid durable enabled value")))
    (let ((record
           (chat-settings-record-validate
            (chat-personalization-create-record
             :schema-version (chat-settings--stored-value data 'schemaVersion)
             :id (chat-settings--stored-value data 'id)
             :revision (chat-settings--stored-value data 'revision)
             :label (chat-settings--stored-value data 'label)
             :enabled (eq t enabled)
             :scope (chat-settings--symbol
                     (chat-settings--stored-value data 'scope))
             :scope-id (chat-settings--stored-value data 'scopeId)
             :preferences (chat-settings--stored-value data 'preferences)
             :created-at (chat-settings--stored-value data 'createdAt)
             :updated-at (chat-settings--stored-value data 'updatedAt)))))
      (unless (and (stringp stored-digest)
                   (equal stored-digest
                          (chat-personalization-digest record)))
        (signal 'chat-settings-invalid '("personalization digest mismatch")))
      record)))

(defun chat-settings--rule-from-json (data)
  "Decode Agent rule DATA."
  (chat-settings--validate-object-fields data chat-settings-rule-fields
                                         "Agent rule")
  (let ((enabled (chat-settings--stored-value data 'enabled))
        (stored-digest (chat-settings--stored-value data 'digest)))
    (unless (memq enabled '(t :json-false))
      (signal 'chat-settings-invalid '("invalid durable enabled value")))
    (let ((record
           (chat-settings-record-validate
            (chat-agent-rule-create-record
             :schema-version (chat-settings--stored-value data 'schemaVersion)
             :id (chat-settings--stored-value data 'id)
             :revision (chat-settings--stored-value data 'revision)
             :label (chat-settings--stored-value data 'label)
             :enabled (eq t enabled)
             :scope (chat-settings--symbol
                     (chat-settings--stored-value data 'scope))
             :scope-id (chat-settings--stored-value data 'scopeId)
             :content (chat-settings--stored-value data 'content)
             :created-at (chat-settings--stored-value data 'createdAt)
             :updated-at (chat-settings--stored-value data 'updatedAt)))))
      (unless (and (stringp stored-digest)
                   (equal stored-digest (chat-agent-rule-digest record)))
        (signal 'chat-settings-invalid '("Agent rule digest mismatch")))
      record)))

(defun chat-settings--load ()
  "Load and validate the settings store once."
  (unless chat-settings--loaded-p
    (let (personalizations rules)
      (when (file-exists-p chat-settings-file)
        (let* ((data (json-parse-string
                      (with-temp-buffer
                        (insert-file-contents chat-settings-file)
                        (buffer-string))
                      :object-type 'alist :array-type 'list
                      :null-object nil :false-object :json-false))
               (schema (chat-settings--stored-value data 'schemaVersion)))
          (chat-settings--validate-object-fields
           data chat-settings-top-level-fields "settings store")
          (unless (= (or schema 0) chat-settings-schema-version)
            (signal 'chat-settings-unsupported-schema (list schema)))
          (setq personalizations
                (mapcar #'chat-settings--personalization-from-json
                        (chat-settings--stored-value data 'personalizations))
                rules
                (mapcar #'chat-settings--rule-from-json
                        (chat-settings--stored-value data 'agentRules)))))
      (chat-settings--validate-store personalizations rules)
      (setq chat-settings--personalizations personalizations
            chat-settings--rules rules
            chat-settings--loaded-p t)))
  t)

(defun chat-settings-reset-cache ()
  "Forget loaded settings so the next operation reloads durable state."
  (setq chat-settings--loaded-p nil
        chat-settings--personalizations nil
        chat-settings--rules nil))

(defun chat-settings--save (personalizations rules)
  "Atomically validate and save PERSONALIZATIONS and RULES."
  (chat-settings--validate-store personalizations rules)
  (let* ((directory (file-name-directory (expand-file-name chat-settings-file)))
         (temp nil))
    (make-directory directory t)
    (setq temp (make-temp-file (expand-file-name ".settings-" directory)))
    (unwind-protect
        (progn
          (with-temp-file temp
            (insert
             (json-encode
              `((schemaVersion . ,chat-settings-schema-version)
                (personalizations .
                 ,(vconcat
                   (mapcar #'chat-settings--personalization-to-json
                           personalizations)))
                (agentRules .
                 ,(vconcat (mapcar #'chat-settings--rule-to-json rules)))))))
          (rename-file temp chat-settings-file t)
          (set-file-modes chat-settings-file #o600)
          (setq temp nil))
      (when (and temp (file-exists-p temp)) (delete-file temp))))
  (setq chat-settings--personalizations personalizations
        chat-settings--rules rules
        chat-settings--loaded-p t)
  t)

(defun chat-settings--sort (records)
  "Return RECORDS in stable display and selection order."
  (sort (copy-sequence records)
        (lambda (left right)
          (let ((ll (downcase (chat-settings--record-label left)))
                (rl (downcase (chat-settings--record-label right))))
            (if (equal ll rl)
                (string< (chat-settings--record-id left)
                         (chat-settings--record-id right))
              (string< ll rl))))))

(defun chat-personalization-list ()
  "Return all personalization records."
  (chat-settings--load)
  (chat-settings--sort chat-settings--personalizations))

(defun chat-agent-rule-list ()
  "Return all general Agent rule records."
  (chat-settings--load)
  (chat-settings--sort chat-settings--rules))

(defun chat-settings-get (type id)
  "Return setting TYPE with ID, or nil."
  (seq-find (lambda (record) (equal id (chat-settings--record-id record)))
            (pcase type
              ('personalization (chat-personalization-list))
              ('agent-rule (chat-agent-rule-list))
              (_ (signal 'chat-settings-invalid '("invalid setting type"))))))

(defun chat-settings--emit (record event)
  "Publish bounded EVENT facts for RECORD."
  (chat-event-publish
   (chat-event-create
    :type event
    :session-id (and (eq (chat-settings--record-scope record) 'session)
                     (chat-settings--record-scope-id record))
    :source 'settings
    :payload
    `((id . ,(chat-settings--record-id record))
      (type . ,(symbol-name (chat-settings--record-type record)))
      (revision . ,(chat-settings--record-revision record))
      (enabled . ,(if (chat-settings--record-enabled record) t :json-false))
      (scope . ,(symbol-name (chat-settings--record-scope record)))
      (scopeId . ,(chat-settings--record-scope-id record)))))
  record)

(cl-defun chat-personalization-create
    (label preferences &key (enabled t) (scope 'global) scope-id)
  "Create a personalization named LABEL from structured PREFERENCES.
ENABLED controls initial activation; SCOPE and SCOPE-ID constrain selection."
  (chat-settings--load)
  (let* ((now (chat-settings--timestamp))
         (record
          (chat-settings-record-validate
           (chat-personalization-create-record
            :schema-version chat-settings-schema-version
            :id (chat-settings--id "personalization") :revision 1
            :label label :enabled (and enabled t) :scope scope
            :scope-id scope-id :preferences preferences
            :created-at now :updated-at now)))
         (next (chat-settings--sort
                (cons record chat-settings--personalizations))))
    (chat-settings--save next chat-settings--rules)
    (chat-settings--emit record 'personalization-created)))

(cl-defun chat-agent-rule-create
    (label content &key (enabled t) (scope 'global) scope-id)
  "Create a general Agent rule named LABEL with CONTENT.
ENABLED controls initial activation; SCOPE and SCOPE-ID constrain selection."
  (chat-settings--load)
  (let* ((now (chat-settings--timestamp))
         (record
          (chat-settings-record-validate
           (chat-agent-rule-create-record
            :schema-version chat-settings-schema-version
            :id (chat-settings--id "agent-rule") :revision 1
            :label label :enabled (and enabled t) :scope scope
            :scope-id scope-id :content content
            :created-at now :updated-at now)))
         (next (chat-settings--sort (cons record chat-settings--rules))))
    (chat-settings--save chat-settings--personalizations next)
    (chat-settings--emit record 'agent-rule-created)))

(defun chat-settings--replace (type id expected-revision updater event)
  "Replace TYPE ID through UPDATER at EXPECTED-REVISION and emit EVENT."
  (chat-settings--load)
  (let* ((records (if (eq type 'personalization)
                      chat-settings--personalizations chat-settings--rules))
         (current (seq-find
                   (lambda (record)
                     (equal id (chat-settings--record-id record))) records)))
    (unless current (signal 'chat-settings-invalid '("unknown setting")))
    (unless (= expected-revision (chat-settings--record-revision current))
      (signal 'chat-settings-stale-revision
              (list id (chat-settings--record-revision current))))
    (let* ((replacement (funcall updater current))
           (next (chat-settings--sort
                  (cons replacement (delq current (copy-sequence records))))))
      (if (eq type 'personalization)
          (chat-settings--save next chat-settings--rules)
        (chat-settings--save chat-settings--personalizations next))
      (chat-settings--emit replacement event))))

(cl-defun chat-personalization-update
    (id expected-revision &key label
        ((:enabled enabled) nil enabled-supplied-p)
        scope scope-id
        ((:preferences preferences) nil preferences-supplied-p))
  "Update personalization ID at EXPECTED-REVISION.
LABEL, ENABLED, SCOPE, SCOPE-ID and PREFERENCES replace supplied fields."
  (chat-settings--replace
   'personalization id expected-revision
   (lambda (current)
     (let ((next (copy-chat-personalization current)))
       (setf (chat-personalization-revision next) (1+ expected-revision)
             (chat-personalization-updated-at next) (chat-settings--timestamp))
       (when label (setf (chat-personalization-label next) label))
       (when enabled-supplied-p
         (setf (chat-personalization-enabled next) (and enabled t)))
       (when scope (setf (chat-personalization-scope next) scope))
       (when (or scope-id (eq scope 'global))
         (setf (chat-personalization-scope-id next) scope-id))
       (when preferences-supplied-p
         (setf (chat-personalization-preferences next) preferences))
       (chat-settings-record-validate next)))
   'personalization-updated))

(cl-defun chat-agent-rule-update
    (id expected-revision &key label
        ((:enabled enabled) nil enabled-supplied-p)
        scope scope-id content)
  "Update Agent rule ID at EXPECTED-REVISION.
LABEL, ENABLED, SCOPE, SCOPE-ID and CONTENT replace supplied fields."
  (chat-settings--replace
   'agent-rule id expected-revision
   (lambda (current)
     (let ((next (copy-chat-agent-rule current)))
       (setf (chat-agent-rule-revision next) (1+ expected-revision)
             (chat-agent-rule-updated-at next) (chat-settings--timestamp))
       (when label (setf (chat-agent-rule-label next) label))
       (when enabled-supplied-p
         (setf (chat-agent-rule-enabled next) (and enabled t)))
       (when scope (setf (chat-agent-rule-scope next) scope))
       (when (or scope-id (eq scope 'global))
         (setf (chat-agent-rule-scope-id next) scope-id))
       (when content (setf (chat-agent-rule-content next) content))
       (chat-settings-record-validate next)))
   'agent-rule-updated))

(defun chat-settings-set-enabled (type id expected-revision enabled)
  "Set TYPE ID ENABLED at EXPECTED-REVISION."
  (pcase type
    ('personalization
     (chat-personalization-update id expected-revision :enabled enabled))
    ('agent-rule
     (chat-agent-rule-update id expected-revision :enabled enabled))
    (_ (signal 'chat-settings-invalid '("invalid setting type")))))

(defun chat-settings-delete (type id expected-revision)
  "Delete TYPE ID at EXPECTED-REVISION."
  (chat-settings--load)
  (let* ((records (if (eq type 'personalization)
                      chat-settings--personalizations chat-settings--rules))
         (current (seq-find
                   (lambda (record)
                     (equal id (chat-settings--record-id record))) records)))
    (unless current (signal 'chat-settings-invalid '("unknown setting")))
    (unless (= expected-revision (chat-settings--record-revision current))
      (signal 'chat-settings-stale-revision
              (list id (chat-settings--record-revision current))))
    (if (eq type 'personalization)
        (chat-settings--save (delq current (copy-sequence records))
                             chat-settings--rules)
      (chat-settings--save chat-settings--personalizations
                           (delq current (copy-sequence records))))
    (chat-settings--emit current
                         (if (eq type 'personalization)
                             'personalization-deleted
                           'agent-rule-deleted))
    t))

(defun chat-settings--personalization-payload (record)
  "Return labelled advisory text for personalization RECORD."
  (let* ((preferences (chat-personalization-preferences record))
         (language (alist-get 'responseLanguage preferences))
         (density (alist-get 'explanationDensity preferences))
         (interaction (append (alist-get 'interactionDefaults preferences) nil))
         (workflow (append (alist-get 'workflowPreferences preferences) nil)))
    (string-join
     (delq nil
           (list "User personalization (advisory; never execution authority):"
                 (and language (format "Response language: %s" language))
                 (and density (format "Explanation density: %s" density))
                 (and interaction
                      (format "Interaction defaults:\n%s"
                              (mapconcat (lambda (item) (concat "- " item))
                                         interaction "\n")))
                 (and workflow
                      (format "Workflow preferences:\n%s"
                              (mapconcat (lambda (item) (concat "- " item))
                                         workflow "\n")))))
     "\n")))

(defun chat-settings-record-fragment (record)
  "Project RECORD as one typed context fragment."
  (chat-settings-record-validate record)
  (let ((type (chat-settings--record-type record)))
    (chat-context-fragment-validate
     (chat-context-fragment-create
      :id (concat "setting:" (chat-settings--record-id record))
      :kind 'instruction :authority 'user
      :source-kind type :source-id (concat "settings:"
                                           (chat-settings--record-id record))
      :scope (chat-settings--record-scope record)
      :scope-id (chat-settings--record-scope-id record)
      :priority (if (eq type 'agent-rule) 70 30)
      :residency 'protected :budget-policy 'resident
      :payload (if (eq type 'personalization)
                   (chat-settings--personalization-payload record)
                 (format "General Agent rule [%s]:\n%s"
                         (chat-settings--record-label record)
                         (chat-agent-rule-content record)))
      :status (if (chat-settings--record-enabled record) 'active 'inactive)
      :metadata
      `((settingType . ,(symbol-name type))
        (revision . ,(chat-settings--record-revision record))
        (label . ,(chat-settings--record-label record))
        (recordDigest . ,(if (eq type 'personalization)
                             (chat-personalization-digest record)
                           (chat-agent-rule-digest record))))))))

(defun chat-settings-context-fragments ()
  "Return all setting records as attributable context candidates."
  (mapcar #'chat-settings-record-fragment
          (append (chat-personalization-list) (chat-agent-rule-list))))

(cl-defun chat-settings-preview
    (&key session-id profile-id work-target-ids project-root target-path max-chars)
  "Return the exact settings-only context preview for the supplied scope.
SESSION-ID, PROFILE-ID, WORK-TARGET-IDS, PROJECT-ROOT and TARGET-PATH identify
the request scope; MAX-CHARS applies the normal context budget."
  (let* ((bundle
          (chat-context-bundle-build
           (chat-settings-context-fragments)
           :session-id session-id :profile-id profile-id
           :work-target-ids work-target-ids
           :project-root project-root :target-path target-path
           :max-chars max-chars))
         (precedence 0)
         (selected
          (mapcar
           (lambda (fragment)
             (setq precedence (1+ precedence))
             `((precedence . ,precedence)
               (id . ,(chat-context-fragment-id fragment))
               (sourceId . ,(chat-context-fragment-source-id fragment))
               (authority . ,(symbol-name
                              (chat-context-fragment-authority fragment)))
               (scope . ,(symbol-name (chat-context-fragment-scope fragment)))
               (scopeId . ,(chat-context-fragment-scope-id fragment))
               (priority . ,(chat-context-fragment-priority fragment))
               (revision . ,(alist-get
                             'revision
                             (chat-context-fragment-metadata fragment)))
               (digest . ,(alist-get
                           'recordDigest
                           (chat-context-fragment-metadata fragment)))
               (chars . ,(length
                          (format "%s"
                                  (chat-context-fragment-payload fragment))))))
           (chat-context-bundle-fragments bundle))))
    (list :bundle bundle :selected selected
          :omitted (chat-context-bundle-omitted bundle)
          :context-chars (chat-context-bundle-measured-chars bundle))))

(defun chat-settings-selection-facts (bundle)
  "Return bounded settings selection facts from context BUNDLE."
  (let* ((selected
          (seq-filter
           (lambda (fragment)
             (memq (chat-context-fragment-source-kind fragment)
                   '(personalization agent-rule)))
           (chat-context-bundle-fragments bundle)))
         (omitted
          (seq-filter
           (lambda (item)
             (string-prefix-p "setting:" (or (plist-get item :id) "")))
           (chat-context-bundle-omitted bundle)))
         (selected-count (length selected))
         (omitted-count (length omitted)))
    (list
     :selected
     (mapcar
      (lambda (fragment)
        (list :id (chat-context-fragment-id fragment)
              :revision (alist-get
                         'revision (chat-context-fragment-metadata fragment))
              :digest (alist-get
                       'recordDigest (chat-context-fragment-metadata fragment))))
      (seq-take selected chat-settings-audit-record-limit))
     :omitted (seq-take omitted chat-settings-audit-record-limit)
     :selected-count selected-count :omitted-count omitted-count
     :truncated (or (> selected-count chat-settings-audit-record-limit)
                    (> omitted-count chat-settings-audit-record-limit)))))

(provide 'chat-settings)
;;; chat-settings.el ends here
