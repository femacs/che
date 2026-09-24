;;; chat-tool-forge.el --- Tool forging for self-evolution -*- lexical-binding: t -*-

;; Copyright (C) 2026 chat.el contributors

;; Author: chat.el contributors
;; Keywords: tools, forge, self-evolution

;; This file is not part of GNU Emacs.

;;; Commentary:

;; This module enables the AI to create, save, and manage custom tools.
;; Tools can be written in Emacs Lisp or other supported languages.
;; This is the core of chat.el's self-evolution capability.

;;; Code:

(require 'cl-lib)
(require 'json)
(require 'subr-x)

;; ------------------------------------------------------------------
;; Customization
;; ------------------------------------------------------------------

(defgroup chat-tool-forge nil
  "Tool forging for chat.el."
  :group 'chat)

(defcustom chat-tool-forge-directory
  (expand-file-name "~/.chat/tools/")
  "Directory where forged tools are stored."
  :type 'directory
  :group 'chat-tool-forge)

(defcustom chat-tool-forge-languages
  '((elisp . (:name "Emacs Lisp"
              :extension ".el"
              :executor chat-tool-forge--exec-elisp))
    (python . (:name "Python"
               :extension ".py"
               :executor chat-tool-forge--exec-python)))
  "Supported languages for tool forging."
  :type 'alist
  :group 'chat-tool-forge)

;; ------------------------------------------------------------------
;; Data Structures
;; ------------------------------------------------------------------

(cl-defstruct chat-forged-tool
  id                    ; Symbol identifier
  name                  ; Display name
  description           ; What this tool does
  language              ; Programming language symbol
  source-code           ; Source code string
  compiled-function     ; Compiled function (for elisp)
  parameters            ; Parameter definitions
  owner                 ; Plugin or subsystem that registered the tool
  sensitivity           ; Data sensitivity: public/project/personal/etc.
  effects               ; Effects: read/write/outbound/destructive
  idempotency           ; read-only/idempotent/non-idempotent restart class
  capability-fields     ; Snapshot fields this tool may deliberately revise
  approval-predicate    ; Optional function called with tool call data
  prepare-function      ; Optional (TOOL CALL) normalization before approval
  async-function        ; Optional (ARGS SUCCESS ERROR) asynchronous runner
  resource-function     ; Optional function mapping a call to resource accesses
  ;; Counted from zero here rather than at each construction site.  Twenty
  ;; of them write `:usage-count 0' and the twenty-first would not fail on
  ;; registration but on execution, where the counter is incremented and nil
  ;; is not a number.
  (usage-count 0)       ; How many times used
  is-active)            ; Whether tool is active

;; ------------------------------------------------------------------
;; Registry
;; ------------------------------------------------------------------

(defvar chat-tool-forge--registry (make-hash-table :test 'eq)
  "Registry of loaded forged tools.")

(defconst chat-tool-forge-idempotency-classes
  '(read-only idempotent non-idempotent)
  "Allowed restart classifications for a forged tool declaration.")

(defconst chat-tool-forge-sensitivity-classes
  '(public project personal correspondence credential network restricted)
  "Allowed data sensitivity classes for a forged tool declaration.")

(defconst chat-tool-forge-effect-classes
  '(read write state execute outbound destructive)
  "Allowed effect classes for a forged tool declaration.")

(defun chat-tool-forge-permissions-valid-p (tool)
  "Return non-nil when TOOL has canonical sensitivity and effects."
  (and (chat-forged-tool-p tool)
       (memq (chat-forged-tool-sensitivity tool)
             chat-tool-forge-sensitivity-classes)
       (consp (chat-forged-tool-effects tool))
       (cl-every (lambda (effect)
                   (memq effect chat-tool-forge-effect-classes))
                 (chat-forged-tool-effects tool))
       (= (length (chat-forged-tool-effects tool))
          (length (delete-dups
                   (copy-sequence (chat-forged-tool-effects tool)))))))

(defun chat-tool-forge--validate-declaration (tool)
  "Reject TOOL unless it has one complete canonical declaration."
  (unless (chat-forged-tool-p tool)
    (error "Invalid forged tool declaration"))
  (unless (and (symbolp (chat-forged-tool-id tool))
               (not (keywordp (chat-forged-tool-id tool)))
               (stringp (chat-forged-tool-name tool))
               (not (string-empty-p (chat-forged-tool-name tool)))
               (assoc (chat-forged-tool-language tool)
                      chat-tool-forge-languages))
    (error "Invalid forged tool identity"))
  (unless (and (chat-forged-tool-owner tool)
               (symbolp (chat-forged-tool-owner tool))
               (not (keywordp (chat-forged-tool-owner tool)))
               (chat-tool-forge-permissions-valid-p tool))
    (error "Invalid forged tool permission declaration: %s"
           (chat-forged-tool-id tool)))
  (let ((idempotency (chat-forged-tool-idempotency tool)))
    (when (and idempotency
               (not (memq idempotency
                          chat-tool-forge-idempotency-classes)))
      (error "Invalid forged tool idempotency: %s" idempotency)))
  (unless (cl-every #'symbolp
                    (or (chat-forged-tool-capability-fields tool) nil))
    (error "Invalid forged tool capability fields: %s"
           (chat-forged-tool-id tool)))
  tool)

(defun chat-tool-forge-get (id)
  "Get tool by ID from registry."
  (gethash id chat-tool-forge--registry))

(defun chat-tool-forge-list ()
  "List all registered tools."
  (let (tools)
    (maphash (lambda (_id tool) (push tool tools))
             chat-tool-forge--registry)
    (sort tools (lambda (a b)
                  (string< (chat-forged-tool-name a)
                          (chat-forged-tool-name b))))))

(defun chat-tool-forge-register (tool)
  "Register TOOL in the forge."
  (chat-tool-forge--validate-declaration tool)
  ;; Compile elisp tools immediately
  (when (eq (chat-forged-tool-language tool) 'elisp)
    (chat-tool-forge--compile-elisp tool))
  ;; Store in registry
  (puthash (chat-forged-tool-id tool) tool chat-tool-forge--registry)
  ;; Save to disk
  (when (chat-forged-tool-source-code tool)
    (chat-tool-forge--save tool))
  tool)

(defun chat-tool-forge-unload (id)
  "Unload tool by ID."
  (remhash id chat-tool-forge--registry))

;; ------------------------------------------------------------------
;; Tool Execution
;; ------------------------------------------------------------------

(defun chat-tool-forge-execute (id args)
  "Execute tool ID with ARGS."
  (let ((tool (chat-tool-forge-get id)))
    (unless tool
      (error "Tool not found: %s" id))
    (unless (chat-forged-tool-is-active tool)
      (error "Tool is not active: %s" id))
    ;; Increment usage count
    (cl-incf (chat-forged-tool-usage-count tool))
    ;; Execute based on language
    (let* ((lang (chat-forged-tool-language tool))
           (lang-config (cdr (assoc lang chat-tool-forge-languages)))
           (executor (plist-get lang-config :executor)))
      (if executor
          (funcall executor tool args)
        (error "No executor for language: %s" lang)))))

;; ------------------------------------------------------------------
;; Language Executors
;; ------------------------------------------------------------------

(defun chat-tool-forge--exec-elisp (tool args)
  "Execute Emacs Lisp TOOL with ARGS."
  (let ((func (chat-forged-tool-compiled-function tool)))
    (if func
        (apply func args)
      (error "Tool not compiled: %s" (chat-forged-tool-id tool)))))

(defun chat-tool-forge--exec-python (tool args)
  "Execute Python TOOL with ARGS."
  ;; For now, use shell command
  (let ((temp-file (make-temp-file "chat-tool-" nil ".py")))
    (unwind-protect
        (progn
          (with-temp-file temp-file
            (insert (chat-forged-tool-source-code tool)))
          (shell-command-to-string
           (format "python3 %s %s" temp-file
                   (mapconcat #'shell-quote-argument args " "))))
      (delete-file temp-file))))

;; ------------------------------------------------------------------
;; Compilation
;; ------------------------------------------------------------------

(defun chat-tool-forge--compile-elisp (tool)
  "Compile Emacs Lisp TOOL."
  (let ((source (chat-forged-tool-source-code tool)))
    (when source
      (with-temp-buffer
        (insert source)
        (goto-char (point-min))
        (let ((form (chat-tool-forge--read-single-form (current-buffer))))
          (unless (chat-tool-forge--lambda-form-p form)
            (error "Tool source must be exactly one lambda form"))
          (setf (chat-forged-tool-compiled-function tool)
                (eval form t)))))))

(defun chat-tool-forge--read-single-form (buffer)
  "Read exactly one Lisp form from BUFFER."
  (with-current-buffer buffer
    (goto-char (point-min))
    (let ((form (read (current-buffer))))
      (forward-comment (point-max))
      (unless (eobp)
        (error "Tool source must contain exactly one top level form"))
      form)))

(defun chat-tool-forge--lambda-form-p (form)
  "Return non nil when FORM is a lambda expression."
  (and (consp form)
       (eq (car form) 'lambda)))

;; ------------------------------------------------------------------
;; Persistence
;; ------------------------------------------------------------------

(defun chat-tool-forge--ensure-directory ()
  "Ensure tool directory exists."
  (unless (file-directory-p chat-tool-forge-directory)
    (make-directory chat-tool-forge-directory t)))

(defun chat-tool-forge--parameter-to-json (param)
  "Convert parameter plist PARAM to a JSON object alist."
  (append
   `((name . ,(plist-get param :name))
     (type . ,(plist-get param :type))
     (description . ,(or (plist-get param :description) ""))
     (required . ,(if (plist-get param :required) t :json-false)))
   (when-let ((enum (plist-get param :enum)))
     `((enum . ,(vconcat enum))))
   (when-let ((items (plist-get param :items)))
     `((items . ,items)))
   (when-let ((min-items (plist-get param :min-items)))
     `((minItems . ,min-items)))
   (when-let ((schema (plist-get param :schema)))
     `((schema . ,schema)))))

(defun chat-tool-forge--parameters-to-json (parameters)
  "Convert PARAMETERS to a JSON array for persistence."
  (vconcat (mapcar #'chat-tool-forge--parameter-to-json
                   (or parameters nil))))

(defun chat-tool-forge--parameter-from-json (param)
  "Convert decoded PARAM alist to the internal parameter plist."
  (let* ((allowed '("name" "type" "description" "required"
                    "enum" "items" "minItems" "schema"))
         (required-fields '("name" "type" "description" "required"))
         (keys (and (listp param) (mapcar #'car param))))
    (unless (and keys
                 (= (length keys) (length (delete-dups (copy-sequence keys))))
                 (cl-every (lambda (key) (member key allowed)) keys)
                 (cl-every (lambda (key) (assoc key param)) required-fields))
      (error "Invalid forged tool parameter object"))
    (let ((name (cdr (assoc "name" param)))
          (type (cdr (assoc "type" param)))
          (description (cdr (assoc "description" param)))
          (required (cdr (assoc "required" param)))
          (enum (cdr (assoc "enum" param)))
          (items (cdr (assoc "items" param)))
          (min-items (cdr (assoc "minItems" param)))
          (schema (cdr (assoc "schema" param))))
      (unless (and (stringp name) (not (string-empty-p name))
                   (stringp type) (not (string-empty-p type))
                   (stringp description)
                   (memq required '(t :json-false)))
        (error "Invalid forged tool parameter values"))
      (append
       (list :name name :type type)
       (when (not (string-empty-p description))
         (list :description description))
       (when enum
         (list :enum (if (vectorp enum) (append enum nil) enum)))
       (when items
         (list :items items))
       (when min-items
         (list :min-items min-items))
       (when schema
         (list :schema schema))
       (list :required (eq required t))))))

(defun chat-tool-forge--parameters-from-json (parameters)
  "Convert decoded PARAMETERS into internal parameter plists."
  (unless (vectorp parameters)
    (error "Forged tool parameters must be a JSON array"))
  (mapcar #'chat-tool-forge--parameter-from-json (append parameters nil)))

(defconst chat-tool-forge--header-fields
  '(chat-tool name description language parameters permissions)
  "The only accepted forged tool persistence header.")

(defun chat-tool-forge--read-header ()
  "Read and return the canonical forged tool header at point."
  (let (header)
    (dolist (field chat-tool-forge--header-fields)
      (let ((pattern (format ";;; %s: \\(.*\\)$" field)))
        (unless (looking-at pattern)
          (error "Expected forged tool header field: %s" field))
        (push (cons field (match-string-no-properties 1)) header)
        (forward-line 1)))
    (when (looking-at ";;; ")
      (error "Unexpected forged tool header field"))
    (unless (looking-at "^[[:space:]]*$")
      (error "Forged tool header must end with a blank line"))
    (forward-line 1)
    (nreverse header)))

(defun chat-tool-forge--decode-json (text label &optional key-type)
  "Decode canonical JSON TEXT for LABEL using optional KEY-TYPE."
  (let ((json-array-type 'vector)
        (json-object-type 'alist)
        (json-key-type (or key-type 'symbol))
        (json-false :json-false)
        (json-null nil))
    (condition-case err
        (json-read-from-string text)
      (error (error "Invalid forged tool %s JSON: %s"
                    label (error-message-string err))))))

(defun chat-tool-forge--permissions-from-json (text)
  "Decode the canonical forged tool permissions JSON TEXT."
  (let* ((permissions (chat-tool-forge--decode-json text "permissions"))
         (fields '(owner sensitivity effects idempotency capabilityFields))
         (keys (and (listp permissions) (mapcar #'car permissions))))
    (unless (and keys
                 (= (length keys) (length fields))
                 (= (length keys) (length (delete-dups (copy-sequence keys))))
                 (cl-every (lambda (key) (memq key fields)) keys)
                 (cl-every (lambda (key) (assq key permissions)) fields)
                 (vectorp (alist-get 'effects permissions))
                 (vectorp (alist-get 'capabilityFields permissions)))
      (error "Invalid forged tool permissions object"))
    permissions))

(defun chat-tool-forge--save (tool)
  "Save TOOL to disk."
  (chat-tool-forge--ensure-directory)
  (let* ((id (chat-forged-tool-id tool))
         (lang (chat-forged-tool-language tool))
         (ext (or (plist-get (cdr (assoc lang chat-tool-forge-languages)) :extension)
                 ".el"))
         (filename (expand-file-name
                   (format "%s%s" id ext)
                   chat-tool-forge-directory)))
    (with-temp-file filename
      (insert (format ";;; chat-tool: %s\n" id))
      (insert (format ";;; name: %s\n" (chat-forged-tool-name tool)))
      (insert (format ";;; description: %s\n" (chat-forged-tool-description tool)))
      (insert (format ";;; language: %s\n" lang))
      (insert (format ";;; parameters: %s\n"
                      (json-encode
                       (chat-tool-forge--parameters-to-json
                        (chat-forged-tool-parameters tool)))))
      (insert
       (format
        ";;; permissions: %s\n"
        (json-encode
         `((owner . ,(when-let ((owner (chat-forged-tool-owner tool)))
                       (symbol-name owner)))
           (sensitivity
            . ,(when-let ((sensitivity
                           (chat-forged-tool-sensitivity tool)))
                 (symbol-name sensitivity)))
           (effects
            . ,(vconcat
                (mapcar #'symbol-name
                        (or (chat-forged-tool-effects tool) nil))))
           (idempotency
            . ,(when-let ((idempotency
                           (chat-forged-tool-idempotency tool)))
                 (symbol-name idempotency)))
           (capabilityFields
            . ,(vconcat
                (mapcar #'symbol-name
                        (or (chat-forged-tool-capability-fields tool)
                            nil))))))))
      (insert "\n")
      (when (chat-forged-tool-source-code tool)
        (insert (chat-forged-tool-source-code tool))))))

(defun chat-tool-forge-load-all ()
  "Load all saved tools from disk.

A saved tool that does not match the current format is reported and skipped: the
persisted header is an exact contract, so an artifact written by an older version
is refused rather than guessed at, and whoever sees the message needs to know what
to do about it - forge the tool again, or remove the file."
  (chat-tool-forge--ensure-directory)
  (dolist (file (directory-files chat-tool-forge-directory t "\\.el$"))
    (condition-case err
        (chat-tool-forge--load-from-file file)
      (error
       (message "Failed to load tool from %s: %s (a saved tool that does not match\nthe current format is not loaded; forge it again or delete the file)"
                (file-name-nondirectory file)
                (error-message-string err))))))

(defun chat-tool-forge--load-from-file (filepath)
  "Load tool from FILEPATH."
  (with-temp-buffer
    (insert-file-contents filepath)
    (goto-char (point-min))
    (let* ((header (chat-tool-forge--read-header))
           (id-text (alist-get 'chat-tool header))
           (name (alist-get 'name header))
           (desc (alist-get 'description header))
           (lang-text (alist-get 'language header))
           (lang (intern lang-text))
           (parameters
            (chat-tool-forge--parameters-from-json
             (chat-tool-forge--decode-json
              (alist-get 'parameters header) "parameters" 'string)))
           (permissions
            (chat-tool-forge--permissions-from-json
             (alist-get 'permissions header)))
           (source (string-trim (buffer-substring (point) (point-max)))))
      (unless (and (not (string-empty-p id-text))
                   (not (string-empty-p name))
                   (assoc lang chat-tool-forge-languages))
        (error "Invalid forged tool identity"))
      (when (string-empty-p source)
        (setq source nil))
      (chat-tool-forge-register
       (make-chat-forged-tool
          :id (intern id-text)
          :name name
          :description desc
          :language lang
          :source-code source
          :parameters parameters
          :owner (when-let ((owner (cdr (assoc 'owner permissions))))
                   (intern owner))
          :sensitivity
          (when-let ((sensitivity (cdr (assoc 'sensitivity permissions))))
            (intern sensitivity))
          :effects
          (mapcar #'intern (or (cdr (assoc 'effects permissions)) nil))
          :idempotency
          (when-let ((idempotency (cdr (assoc 'idempotency permissions))))
            (intern idempotency))
          :capability-fields
          (mapcar #'intern
                  (append (alist-get 'capabilityFields permissions) nil))
          :usage-count 0
          :is-active t)))))

;; ------------------------------------------------------------------
;; Tool Generation Interface
;; ------------------------------------------------------------------

(defun chat-tool-forge-create-from-description (description)
  "Create a new tool from DESCRIPTION.
This would be called by the AI to generate a tool."
  ;; Placeholder - actual implementation would call LLM
  (message "Tool creation from description: %s" description)
  nil)

(provide 'chat-tool-forge)
;;; chat-tool-forge.el ends here
