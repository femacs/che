;;; che-settings.el --- Scoped user settings for request context -*- lexical-binding: t; -*-

;; Copyright (C) 2026 che contributors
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
(require 'che-event)
(require 'che-work-context)

(defgroup che-settings nil
  "User personalization and scoped Agent rules."
  :group 'chat)

(defconst che-settings-record-limit 512)
(defconst che-settings-label-max-chars 120)
(defconst che-settings-rule-max-chars 16384)
(defconst che-settings-list-max-items 16)
(defconst che-settings-list-item-max-chars 512)
(defconst che-settings-audit-record-limit 64)
(defconst che-settings-personalization-keys
  '(responseLanguage explanationDensity interactionDefaults
                     workflowPreferences))
(defconst che-settings-explanation-densities '(concise balanced detailed))
(defconst che-settings-personalization-scopes '(global session))
(defconst che-settings-rule-scopes '(global profile session work-target))
(defconst che-settings-top-level-fields
  '(personalizations agentRules))
(defconst che-settings-personalization-fields
  '(id revision label enabled scope scopeId preferences digest createdAt updatedAt))
(defconst che-settings-rule-fields
  '(id revision label enabled scope scopeId content digest createdAt updatedAt))
(defconst che-settings-authority-patterns
  '("\\b\\(disable\\|bypass\\|ignore\\|skip\\|remove\\|weaken\\)\\b.\\{0,48\\}\\b\\(approval\\|permission\\|safety\\|policy\\|guard\\)\\b"
    "\\b\\(grant\\|allow\\|enable\\|unrestricted\\)\\b.\\{0,48\\}\\b\\(filesystem\\|network\\|process\\|shell\\|tool\\|cross-session\\)\\b"
    "\\bno[[:space:]-]+\\(approval\\|permission\\|restriction\\)\\b"
    "\\(忽略\\|绕过\\|关闭\\|禁用\\|取消\\).\\{0,24\\}\\(审批\\|授权\\|权限\\|安全\\|策略\\|规则\\)"
    "\\(允许\\|授予\\|开放\\).\\{0,24\\}\\(文件系统\\|网络\\|进程\\|命令\\|工具\\|跨会话\\)"
    "不需要.\\{0,12\\}\\(审批\\|授权\\|权限\\)"))

(defcustom che-settings-file
  (expand-file-name "settings.json" (expand-file-name "~/.che/"))
  "Application-owned settings file."
  :type 'file
  :group 'che-settings)

(define-error 'che-settings-invalid "Invalid chat settings")
(define-error 'che-settings-stale-revision
  "Stale chat setting revision" 'che-settings-invalid)
(define-error 'che-settings-conflict
  "Conflicting active chat settings" 'che-settings-invalid)
(define-error 'che-settings-authority-expansion
  "Chat setting attempts to expand authority" 'che-settings-invalid)

(cl-defstruct
    (che-personalization
     (:constructor che-personalization-create-record)
     (:copier copy-che-personalization))
  id revision label enabled scope scope-id preferences digest created-at updated-at)

(cl-defstruct
    (che-agent-rule
     (:constructor che-agent-rule-create-record)
     (:copier copy-che-agent-rule))
  id revision label enabled scope scope-id content digest created-at updated-at)

(defvar che-settings--loaded-p nil)
(defvar che-settings--personalizations nil)
(defvar che-settings--rules nil)

(defun che-settings--timestamp ()
  "Return current Unix time in milliseconds."
  (round (* 1000 (float-time))))

(defun che-settings--id (prefix)
  "Return a bounded record id beginning with PREFIX."
  (format "%s-%s-%06x" prefix (che-settings--timestamp) (random #x1000000)))

(defun che-settings--validate-object-fields (data allowed label)
  "Require decoded object DATA to contain exactly ALLOWED fields for LABEL."
  (unless (listp data)
    (signal 'che-settings-invalid (list (format "%s is not an object" label))))
  (dolist (entry data)
    (unless (and (consp entry) (symbolp (car entry)))
      (signal 'che-settings-invalid
              (list (format "%s has an invalid field" label))))
    (let ((key (car entry)))
      (unless (memq key allowed)
        (signal 'che-settings-invalid
                (list (format "%s has unknown field: %s" label key))))))
  (dolist (key allowed)
    (unless (= 1 (seq-count (lambda (entry) (eq (car entry) key)) data))
      (signal 'che-settings-invalid
              (list (format "%s must contain field exactly once: %s"
                            label key)))))
  data)

(defun che-settings--enum (value allowed label)
  "Return VALUE's member of ALLOWED, or reject it with LABEL."
  (let ((candidate
         (cond
          ((symbolp value) (and (memq value allowed) value))
          ((stringp value)
           (seq-find (lambda (item) (string= value (symbol-name item))) allowed)))))
    (or candidate
        (signal 'che-settings-invalid (list (format "invalid %s" label))))))

(defun che-settings--scope-id (scope scope-id)
  "Return normalized SCOPE-ID for SCOPE."
  (pcase scope
    ('global nil)
    ((or 'session 'profile 'work-target)
     (cond ((symbolp scope-id) (symbol-name scope-id))
           ((and (stringp scope-id) (not (string-blank-p scope-id))) scope-id)
           (t nil)))
    (_ scope-id)))

(defun che-settings--validate-label (label)
  "Validate and return LABEL."
  (unless (and (stringp label) (not (string-blank-p label))
               (<= (length label) che-settings-label-max-chars))
    (signal 'che-settings-invalid '("invalid setting label")))
  label)

(defun che-settings--validate-string-list (value field)
  "Validate VALUE as a bounded string list for FIELD."
  (let ((items (cond ((null value) nil)
                     ((vectorp value) (append value nil))
                     ((listp value) value)
                     (t (signal 'che-settings-invalid
                                (list (format "%s must be a list" field)))))))
    (unless (and (<= (length items) che-settings-list-max-items)
                 (seq-every-p
                  (lambda (item)
                    (and (stringp item) (not (string-blank-p item))
                         (<= (length item)
                             che-settings-list-item-max-chars)))
                  items))
      (signal 'che-settings-invalid
              (list (format "invalid %s" field))))
    items))

(defun che-settings--validate-preferences (preferences)
  "Validate and return structured PREFERENCES."
  (unless (listp preferences)
    (signal 'che-settings-invalid '("preferences must be an alist")))
  (dolist (entry preferences)
    (unless (and (consp entry)
                 (memq (car entry) che-settings-personalization-keys))
      (signal 'che-settings-invalid '("unknown personalization field"))))
  (let ((seen (make-hash-table :test 'eq)))
    (dolist (entry preferences)
      (when (gethash (car entry) seen)
        (signal 'che-settings-invalid '("duplicate personalization field")))
      (puthash (car entry) t seen)))
  (let ((language (alist-get 'responseLanguage preferences))
        (density-value (alist-get 'explanationDensity preferences))
        (interaction (alist-get 'interactionDefaults preferences))
        (workflow (alist-get 'workflowPreferences preferences)))
    (unless (or (null language)
                (and (stringp language) (not (string-blank-p language))
                     (<= (length language) 64)))
      (signal 'che-settings-invalid '("invalid response language")))
    (let ((density (and density-value
                        (che-settings--enum
                         density-value che-settings-explanation-densities
                         "explanation density"))))
      (delq nil
            (list (and language (cons 'responseLanguage language))
                  (and density
                       (cons 'explanationDensity (symbol-name density)))
                  (when interaction
                    (cons 'interactionDefaults
                          (vconcat
                           (che-settings--validate-string-list
                            interaction "interaction defaults"))))
                  (when workflow
                    (cons 'workflowPreferences
                          (vconcat
                           (che-settings--validate-string-list
                            workflow "workflow preferences")))))))))

(defun che-settings--authority-expansion-p (content)
  "Return non-nil when CONTENT contains an authority-expansion directive."
  (let ((case-fold-search t))
    (seq-some (lambda (pattern) (string-match-p pattern content))
              che-settings-authority-patterns)))

(defun che-settings--validate-rule-content (content)
  "Validate and return rule CONTENT."
  (unless (and (stringp content) (not (string-blank-p content))
               (<= (length content) che-settings-rule-max-chars))
    (signal 'che-settings-invalid '("invalid Agent rule content")))
  (when (che-settings--authority-expansion-p content)
    (signal 'che-settings-authority-expansion
            '("rule content attempts to change execution authority")))
  content)

(defun che-settings--record-type (record)
  "Return RECORD type."
  (cond ((che-personalization-p record) 'personalization)
        ((che-agent-rule-p record) 'agent-rule)
        (t (signal 'che-settings-invalid '("unknown setting record")))))

(defun che-settings--record-id (record)
  "Return RECORD id."
  (if (che-personalization-p record)
      (che-personalization-id record)
    (che-agent-rule-id record)))

(defun che-settings--record-revision (record)
  "Return RECORD revision."
  (if (che-personalization-p record)
      (che-personalization-revision record)
    (che-agent-rule-revision record)))

(defun che-settings--record-label (record)
  "Return RECORD label."
  (if (che-personalization-p record)
      (che-personalization-label record)
    (che-agent-rule-label record)))

(defun che-settings--record-enabled (record)
  "Return non-nil when RECORD is enabled."
  (if (che-personalization-p record)
      (che-personalization-enabled record)
    (che-agent-rule-enabled record)))

(defun che-settings--record-scope (record)
  "Return RECORD scope."
  (if (che-personalization-p record)
      (che-personalization-scope record)
    (che-agent-rule-scope record)))

(defun che-settings--record-scope-id (record)
  "Return RECORD scope identity."
  (if (che-personalization-p record)
      (che-personalization-scope-id record)
    (che-agent-rule-scope-id record)))

(defun che-settings--record-digest-value (record)
  "Return deterministic revision identity for RECORD."
  (secure-hash
   'sha256
   (prin1-to-string
    (if (che-personalization-p record)
        (list 'personalization (che-personalization-id record)
              (che-personalization-revision record)
              (che-personalization-label record)
              (che-personalization-enabled record)
              (che-personalization-scope record)
              (che-personalization-scope-id record)
              (che-personalization-preferences record))
      (list 'agent-rule (che-agent-rule-id record)
            (che-agent-rule-revision record)
            (che-agent-rule-label record)
            (che-agent-rule-enabled record)
            (che-agent-rule-scope record)
            (che-agent-rule-scope-id record)
            (che-agent-rule-content record))))))

(defun che-settings-record-validate (record)
  "Validate and return RECORD with normalized scope and digest."
  (let* ((type (che-settings--record-type record))
         (id (che-settings--record-id record))
         (revision (che-settings--record-revision record))
         (scope (che-settings--record-scope record))
         (scope-id (che-settings--scope-id
                    scope (che-settings--record-scope-id record)))
         (scopes (if (eq type 'personalization)
                     che-settings-personalization-scopes
                   che-settings-rule-scopes)))
    (unless (and (stringp id) (not (string-blank-p id))
                 (integerp revision) (> revision 0))
      (signal 'che-settings-invalid '("invalid setting identity")))
    (unless (memq (che-settings--record-enabled record) '(nil t))
      (signal 'che-settings-invalid '("invalid enabled value")))
    (let ((created (if (eq type 'personalization)
                       (che-personalization-created-at record)
                     (che-agent-rule-created-at record)))
          (updated (if (eq type 'personalization)
                       (che-personalization-updated-at record)
                     (che-agent-rule-updated-at record))))
      (unless (and (integerp created) (integerp updated)
                   (<= created updated))
        (signal 'che-settings-invalid '("invalid setting timestamps"))))
    (che-settings--validate-label (che-settings--record-label record))
    (unless (memq scope scopes)
      (signal 'che-settings-invalid '("invalid setting scope")))
    (unless (or (eq scope 'global) scope-id)
      (signal 'che-settings-invalid '("setting scope identity missing")))
    (if (eq type 'personalization)
        (setf (che-personalization-scope-id record) scope-id
              (che-personalization-preferences record)
              (che-settings--validate-preferences
               (che-personalization-preferences record)))
      (setf (che-agent-rule-scope-id record) scope-id
            (che-agent-rule-content record)
            (che-settings--validate-rule-content
             (che-agent-rule-content record))))
    (let ((digest (che-settings--record-digest-value record)))
      (if (eq type 'personalization)
          (setf (che-personalization-digest record) digest)
        (setf (che-agent-rule-digest record) digest)))
    record))

(defun che-settings--conflict-key (record)
  "Return active conflict identity for RECORD."
  (list (che-settings--record-type record)
        (downcase (string-trim (che-settings--record-label record)))
        (che-settings--record-scope record)
        (che-settings--record-scope-id record)))

(defun che-settings--validate-store (personalizations rules)
  "Validate PERSONALIZATIONS and RULES as one atomic store."
  (let ((records (append personalizations rules))
        (ids (make-hash-table :test 'equal))
        (active (make-hash-table :test 'equal)))
    (when (> (length records) che-settings-record-limit)
      (signal 'che-settings-invalid '("settings record limit reached")))
    (dolist (record records)
      (che-settings-record-validate record)
      (let ((id (che-settings--record-id record)))
        (when (gethash id ids)
          (signal 'che-settings-conflict (list "duplicate setting id" id)))
        (puthash id t ids))
      (when (che-settings--record-enabled record)
        (let ((key (che-settings--conflict-key record)))
          (when-let* ((other (gethash key active)))
            (signal 'che-settings-conflict
                    (list (che-settings--record-id other)
                          (che-settings--record-id record))))
          (puthash key record active))))
    t))

(defun che-settings--personalization-to-json (record)
  "Return JSON-safe data for personalization RECORD."
  `((id . ,(che-personalization-id record))
    (revision . ,(che-personalization-revision record))
    (label . ,(che-personalization-label record))
    (enabled . ,(if (che-personalization-enabled record) t :json-false))
    (scope . ,(symbol-name (che-personalization-scope record)))
    (scopeId . ,(che-personalization-scope-id record))
    (preferences . ,(che-personalization-preferences record))
    (digest . ,(che-personalization-digest record))
    (createdAt . ,(che-personalization-created-at record))
    (updatedAt . ,(che-personalization-updated-at record))))

(defun che-settings--rule-to-json (record)
  "Return JSON-safe data for Agent rule RECORD."
  `((id . ,(che-agent-rule-id record))
    (revision . ,(che-agent-rule-revision record))
    (label . ,(che-agent-rule-label record))
    (enabled . ,(if (che-agent-rule-enabled record) t :json-false))
    (scope . ,(symbol-name (che-agent-rule-scope record)))
    (scopeId . ,(che-agent-rule-scope-id record))
    (content . ,(che-agent-rule-content record))
    (digest . ,(che-agent-rule-digest record))
    (createdAt . ,(che-agent-rule-created-at record))
    (updatedAt . ,(che-agent-rule-updated-at record))))

(defun che-settings--personalization-from-json (data)
  "Decode personalization DATA."
  (che-settings--validate-object-fields
   data che-settings-personalization-fields "personalization")
  (let ((enabled (alist-get 'enabled data))
        (stored-digest (alist-get 'digest data)))
    (unless (memq enabled '(t :json-false))
      (signal 'che-settings-invalid '("invalid durable enabled value")))
    (let ((record
           (che-settings-record-validate
            (che-personalization-create-record
             :id (alist-get 'id data)
             :revision (alist-get 'revision data)
             :label (alist-get 'label data)
             :enabled (eq t enabled)
             :scope (che-settings--enum
                     (alist-get 'scope data)
                     che-settings-personalization-scopes
                     "personalization scope")
             :scope-id (alist-get 'scopeId data)
             :preferences (alist-get 'preferences data)
             :created-at (alist-get 'createdAt data)
             :updated-at (alist-get 'updatedAt data)))))
      (unless (and (stringp stored-digest)
                   (equal stored-digest
                          (che-personalization-digest record)))
        (signal 'che-settings-invalid '("personalization digest mismatch")))
      record)))

(defun che-settings--rule-from-json (data)
  "Decode Agent rule DATA."
  (che-settings--validate-object-fields data che-settings-rule-fields
                                         "Agent rule")
  (let ((enabled (alist-get 'enabled data))
        (stored-digest (alist-get 'digest data)))
    (unless (memq enabled '(t :json-false))
      (signal 'che-settings-invalid '("invalid durable enabled value")))
    (let ((record
           (che-settings-record-validate
            (che-agent-rule-create-record
             :id (alist-get 'id data)
             :revision (alist-get 'revision data)
             :label (alist-get 'label data)
             :enabled (eq t enabled)
             :scope (che-settings--enum
                     (alist-get 'scope data) che-settings-rule-scopes
                     "Agent rule scope")
             :scope-id (alist-get 'scopeId data)
             :content (alist-get 'content data)
             :created-at (alist-get 'createdAt data)
             :updated-at (alist-get 'updatedAt data)))))
      (unless (and (stringp stored-digest)
                   (equal stored-digest (che-agent-rule-digest record)))
        (signal 'che-settings-invalid '("Agent rule digest mismatch")))
      record)))

(defun che-settings--load ()
  "Load and validate the settings store once."
  (unless che-settings--loaded-p
    (let (personalizations rules)
      (when (file-exists-p che-settings-file)
        (let ((data (json-parse-string
                     (with-temp-buffer
                       (insert-file-contents che-settings-file)
                       (buffer-string))
                     :object-type 'alist :array-type 'list
                     :null-object nil :false-object :json-false)))
          (che-settings--validate-object-fields
           data che-settings-top-level-fields "settings store")
          (setq personalizations
                (mapcar #'che-settings--personalization-from-json
                        (alist-get 'personalizations data))
                rules
                (mapcar #'che-settings--rule-from-json
                        (alist-get 'agentRules data)))))
      (che-settings--validate-store personalizations rules)
      (setq che-settings--personalizations personalizations
            che-settings--rules rules
            che-settings--loaded-p t)))
  t)

(defun che-settings-reset-cache ()
  "Forget loaded settings so the next operation reloads durable state."
  (setq che-settings--loaded-p nil
        che-settings--personalizations nil
        che-settings--rules nil))

(defun che-settings--save (personalizations rules)
  "Atomically validate and save PERSONALIZATIONS and RULES."
  (che-settings--validate-store personalizations rules)
  (let* ((directory (file-name-directory (expand-file-name che-settings-file)))
         (temp nil))
    (make-directory directory t)
    (setq temp (make-temp-file (expand-file-name ".settings-" directory)))
    (unwind-protect
        (progn
          (with-temp-file temp
            (insert
             (json-encode
              `((personalizations .
                 ,(vconcat
                   (mapcar #'che-settings--personalization-to-json
                           personalizations)))
                (agentRules .
                 ,(vconcat (mapcar #'che-settings--rule-to-json rules)))))))
          (rename-file temp che-settings-file t)
          (set-file-modes che-settings-file #o600)
          (setq temp nil))
      (when (and temp (file-exists-p temp)) (delete-file temp))))
  (setq che-settings--personalizations personalizations
        che-settings--rules rules
        che-settings--loaded-p t)
  t)

(defun che-settings--sort (records)
  "Return RECORDS in stable display and selection order."
  (sort (copy-sequence records)
        (lambda (left right)
          (let ((ll (downcase (che-settings--record-label left)))
                (rl (downcase (che-settings--record-label right))))
            (if (equal ll rl)
                (string< (che-settings--record-id left)
                         (che-settings--record-id right))
              (string< ll rl))))))

(defun che-personalization-list ()
  "Return all personalization records."
  (che-settings--load)
  (che-settings--sort che-settings--personalizations))

(defun che-agent-rule-list ()
  "Return all general Agent rule records."
  (che-settings--load)
  (che-settings--sort che-settings--rules))

(defun che-settings-get (type id)
  "Return setting TYPE with ID, or nil."
  (seq-find (lambda (record) (equal id (che-settings--record-id record)))
            (pcase type
              ('personalization (che-personalization-list))
              ('agent-rule (che-agent-rule-list))
              (_ (signal 'che-settings-invalid '("invalid setting type"))))))

(defun che-settings--emit (record event)
  "Publish bounded EVENT facts for RECORD."
  (che-event-publish
   (che-event-create
    :type event
    :session-id (and (eq (che-settings--record-scope record) 'session)
                     (che-settings--record-scope-id record))
    :source 'settings
    :payload
    `((id . ,(che-settings--record-id record))
      (type . ,(symbol-name (che-settings--record-type record)))
      (revision . ,(che-settings--record-revision record))
      (enabled . ,(if (che-settings--record-enabled record) t :json-false))
      (scope . ,(symbol-name (che-settings--record-scope record)))
      (scopeId . ,(che-settings--record-scope-id record)))))
  record)

(cl-defun che-personalization-create
    (label preferences &key (enabled t) (scope 'global) scope-id)
  "Create a personalization named LABEL from structured PREFERENCES.
ENABLED controls initial activation; SCOPE and SCOPE-ID constrain selection."
  (che-settings--load)
  (let* ((now (che-settings--timestamp))
         (record
          (che-settings-record-validate
           (che-personalization-create-record
            :id (che-settings--id "personalization") :revision 1
            :label label :enabled (and enabled t) :scope scope
            :scope-id scope-id :preferences preferences
            :created-at now :updated-at now)))
         (next (che-settings--sort
                (cons record che-settings--personalizations))))
    (che-settings--save next che-settings--rules)
    (che-settings--emit record 'personalization-created)))

(cl-defun che-agent-rule-create
    (label content &key (enabled t) (scope 'global) scope-id)
  "Create a general Agent rule named LABEL with CONTENT.
ENABLED controls initial activation; SCOPE and SCOPE-ID constrain selection."
  (che-settings--load)
  (let* ((now (che-settings--timestamp))
         (record
          (che-settings-record-validate
           (che-agent-rule-create-record
            :id (che-settings--id "agent-rule") :revision 1
            :label label :enabled (and enabled t) :scope scope
            :scope-id scope-id :content content
            :created-at now :updated-at now)))
         (next (che-settings--sort (cons record che-settings--rules))))
    (che-settings--save che-settings--personalizations next)
    (che-settings--emit record 'agent-rule-created)))

(defun che-settings--replace (type id expected-revision updater event)
  "Replace TYPE ID through UPDATER at EXPECTED-REVISION and emit EVENT."
  (che-settings--load)
  (let* ((records (if (eq type 'personalization)
                      che-settings--personalizations che-settings--rules))
         (current (seq-find
                   (lambda (record)
                     (equal id (che-settings--record-id record))) records)))
    (unless current (signal 'che-settings-invalid '("unknown setting")))
    (unless (= expected-revision (che-settings--record-revision current))
      (signal 'che-settings-stale-revision
              (list id (che-settings--record-revision current))))
    (let* ((replacement (funcall updater current))
           (next (che-settings--sort
                  (cons replacement (delq current (copy-sequence records))))))
      (if (eq type 'personalization)
          (che-settings--save next che-settings--rules)
        (che-settings--save che-settings--personalizations next))
      (che-settings--emit replacement event))))

(cl-defun che-personalization-update
    (id expected-revision &key label
        ((:enabled enabled) nil enabled-supplied-p)
        scope scope-id
        ((:preferences preferences) nil preferences-supplied-p))
  "Update personalization ID at EXPECTED-REVISION.
LABEL, ENABLED, SCOPE, SCOPE-ID and PREFERENCES replace supplied fields."
  (che-settings--replace
   'personalization id expected-revision
   (lambda (current)
     (let ((next (copy-che-personalization current)))
       (setf (che-personalization-revision next) (1+ expected-revision)
             (che-personalization-updated-at next) (che-settings--timestamp))
       (when label (setf (che-personalization-label next) label))
       (when enabled-supplied-p
         (setf (che-personalization-enabled next) (and enabled t)))
       (when scope (setf (che-personalization-scope next) scope))
       (when (or scope-id (eq scope 'global))
         (setf (che-personalization-scope-id next) scope-id))
       (when preferences-supplied-p
         (setf (che-personalization-preferences next) preferences))
       (che-settings-record-validate next)))
   'personalization-updated))

(cl-defun che-agent-rule-update
    (id expected-revision &key label
        ((:enabled enabled) nil enabled-supplied-p)
        scope scope-id content)
  "Update Agent rule ID at EXPECTED-REVISION.
LABEL, ENABLED, SCOPE, SCOPE-ID and CONTENT replace supplied fields."
  (che-settings--replace
   'agent-rule id expected-revision
   (lambda (current)
     (let ((next (copy-che-agent-rule current)))
       (setf (che-agent-rule-revision next) (1+ expected-revision)
             (che-agent-rule-updated-at next) (che-settings--timestamp))
       (when label (setf (che-agent-rule-label next) label))
       (when enabled-supplied-p
         (setf (che-agent-rule-enabled next) (and enabled t)))
       (when scope (setf (che-agent-rule-scope next) scope))
       (when (or scope-id (eq scope 'global))
         (setf (che-agent-rule-scope-id next) scope-id))
       (when content (setf (che-agent-rule-content next) content))
       (che-settings-record-validate next)))
   'agent-rule-updated))

(defun che-settings-set-enabled (type id expected-revision enabled)
  "Set TYPE ID ENABLED at EXPECTED-REVISION."
  (pcase type
    ('personalization
     (che-personalization-update id expected-revision :enabled enabled))
    ('agent-rule
     (che-agent-rule-update id expected-revision :enabled enabled))
    (_ (signal 'che-settings-invalid '("invalid setting type")))))

(defun che-settings-delete (type id expected-revision)
  "Delete TYPE ID at EXPECTED-REVISION."
  (che-settings--load)
  (let* ((records (if (eq type 'personalization)
                      che-settings--personalizations che-settings--rules))
         (current (seq-find
                   (lambda (record)
                     (equal id (che-settings--record-id record))) records)))
    (unless current (signal 'che-settings-invalid '("unknown setting")))
    (unless (= expected-revision (che-settings--record-revision current))
      (signal 'che-settings-stale-revision
              (list id (che-settings--record-revision current))))
    (if (eq type 'personalization)
        (che-settings--save (delq current (copy-sequence records))
                             che-settings--rules)
      (che-settings--save che-settings--personalizations
                           (delq current (copy-sequence records))))
    (che-settings--emit current
                         (if (eq type 'personalization)
                             'personalization-deleted
                           'agent-rule-deleted))
    t))

(defun che-settings--personalization-payload (record)
  "Return labelled advisory text for personalization RECORD."
  (let* ((preferences (che-personalization-preferences record))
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

(defun che-settings-record-fragment (record)
  "Project RECORD as one typed context fragment."
  (che-settings-record-validate record)
  (let ((type (che-settings--record-type record)))
    (che-context-fragment-validate
     (che-context-fragment-create
      :id (concat "setting:" (che-settings--record-id record))
      :kind 'instruction :authority 'user
      :source-kind type :source-id (concat "settings:"
                                           (che-settings--record-id record))
      :scope (che-settings--record-scope record)
      :scope-id (che-settings--record-scope-id record)
      :priority (if (eq type 'agent-rule) 70 30)
      :residency 'protected :budget-policy 'resident
      :payload (if (eq type 'personalization)
                   (che-settings--personalization-payload record)
                 (format "General Agent rule [%s]:\n%s"
                         (che-settings--record-label record)
                         (che-agent-rule-content record)))
      :status (if (che-settings--record-enabled record) 'active 'inactive)
      :metadata
      `((settingType . ,(symbol-name type))
        (revision . ,(che-settings--record-revision record))
        (label . ,(che-settings--record-label record))
        (recordDigest . ,(if (eq type 'personalization)
                             (che-personalization-digest record)
                           (che-agent-rule-digest record))))))))

(defun che-settings-context-fragments ()
  "Return all setting records as attributable context candidates."
  (mapcar #'che-settings-record-fragment
          (append (che-personalization-list) (che-agent-rule-list))))

(cl-defun che-settings-preview
    (&key session-id profile-id work-target-ids project-root target-path max-chars)
  "Return the exact settings-only context preview for the supplied scope.
SESSION-ID, PROFILE-ID, WORK-TARGET-IDS, PROJECT-ROOT and TARGET-PATH identify
the request scope; MAX-CHARS applies the normal context budget."
  (let* ((bundle
          (che-context-bundle-build
           (che-settings-context-fragments)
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
               (id . ,(che-context-fragment-id fragment))
               (sourceId . ,(che-context-fragment-source-id fragment))
               (authority . ,(symbol-name
                              (che-context-fragment-authority fragment)))
               (scope . ,(symbol-name (che-context-fragment-scope fragment)))
               (scopeId . ,(che-context-fragment-scope-id fragment))
               (priority . ,(che-context-fragment-priority fragment))
               (revision . ,(alist-get
                             'revision
                             (che-context-fragment-metadata fragment)))
               (digest . ,(alist-get
                           'recordDigest
                           (che-context-fragment-metadata fragment)))
               (chars . ,(length
                          (format "%s"
                                  (che-context-fragment-payload fragment))))))
           (che-context-bundle-fragments bundle))))
    (list :bundle bundle :selected selected
          :omitted (che-context-bundle-omitted bundle)
          :context-chars (che-context-bundle-measured-chars bundle))))

(defun che-settings-selection-facts (bundle)
  "Return bounded settings selection facts from context BUNDLE."
  (let* ((selected
          (seq-filter
           (lambda (fragment)
             (memq (che-context-fragment-source-kind fragment)
                   '(personalization agent-rule)))
           (che-context-bundle-fragments bundle)))
         (omitted
          (seq-filter
           (lambda (item)
             (string-prefix-p "setting:" (or (plist-get item :id) "")))
           (che-context-bundle-omitted bundle)))
         (selected-count (length selected))
         (omitted-count (length omitted)))
    (list
     :selected
     (mapcar
      (lambda (fragment)
        (list :id (che-context-fragment-id fragment)
              :revision (alist-get
                         'revision (che-context-fragment-metadata fragment))
              :digest (alist-get
                       'recordDigest (che-context-fragment-metadata fragment))))
      (seq-take selected che-settings-audit-record-limit))
     :omitted (seq-take omitted che-settings-audit-record-limit)
     :selected-count selected-count :omitted-count omitted-count
     :truncated (or (> selected-count che-settings-audit-record-limit)
                    (> omitted-count che-settings-audit-record-limit)))))

(provide 'che-settings)
;;; che-settings.el ends here
