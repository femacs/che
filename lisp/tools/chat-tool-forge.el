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
  version               ; Tool version
  created-at            ; Creation timestamp
  updated-at            ; Last update timestamp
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
   (when-let ((accepted-types (plist-get param :accepted-types)))
     `((acceptedTypes . ,(vconcat accepted-types))))
   (when-let ((schema (plist-get param :schema)))
     `((schema . ,schema)))))

(defun chat-tool-forge--parameters-to-json (parameters)
  "Convert PARAMETERS to a JSON array for persistence."
  (vconcat (mapcar #'chat-tool-forge--parameter-to-json
                   (or parameters nil))))

(defun chat-tool-forge--parameter-from-json (param)
  "Convert decoded PARAM alist to the internal parameter plist."
  (let ((name (or (cdr (assoc "name" param))
                  (cdr (assoc 'name param))))
        (type (or (cdr (assoc "type" param))
                  (cdr (assoc 'type param))))
        (description (or (cdr (assoc "description" param))
                         (cdr (assoc 'description param))))
        (required (or (cdr (assoc "required" param))
                      (cdr (assoc 'required param))))
        (enum (or (cdr (assoc "enum" param))
                  (cdr (assoc 'enum param))))
        (items (or (cdr (assoc "items" param))
                   (cdr (assoc 'items param))))
        (min-items (or (cdr (assoc "minItems" param))
                       (cdr (assoc 'minItems param))))
        (accepted-types (or (cdr (assoc "acceptedTypes" param))
                            (cdr (assoc 'acceptedTypes param))))
        (schema (or (cdr (assoc "schema" param))
                    (cdr (assoc 'schema param)))))
    (append
     (list :name name :type type)
     (when (and description (not (string-empty-p description)))
       (list :description description))
     (when enum
       (list :enum (if (vectorp enum) (append enum nil) enum)))
     (when items
       (list :items items))
     (when min-items
       (list :min-items min-items))
     (when accepted-types
       (list :accepted-types
             (if (vectorp accepted-types)
                 (append accepted-types nil)
               accepted-types)))
     (when schema
       (list :schema schema))
     (list :required (and required (not (eq required :json-false)))))))

(defun chat-tool-forge--parameters-from-json (parameters)
  "Convert decoded PARAMETERS into internal parameter plists."
  (mapcar #'chat-tool-forge--parameter-from-json
          (cond
           ((vectorp parameters) (append parameters nil))
           ((listp parameters) parameters)
           (t nil))))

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
      (insert (format ";;; version: %s\n" (or (chat-forged-tool-version tool) "1.0.0")))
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
      (insert (format ";;; created: %s\n\n" (format-time-string "%Y-%m-%dT%H:%M:%S")))
      (when (chat-forged-tool-source-code tool)
        (insert (chat-forged-tool-source-code tool))))))

(defun chat-tool-forge-load-all ()
  "Load all saved tools from disk."
  (chat-tool-forge--ensure-directory)
  (dolist (file (directory-files chat-tool-forge-directory t "\\.el$"))
    (condition-case err
        (chat-tool-forge--load-from-file file)
      (error (message "Failed to load tool from %s: %s" file err)))))

(defun chat-tool-forge--load-from-file (filepath)
  "Load tool from FILEPATH."
  (with-temp-buffer
    (insert-file-contents filepath)
    ;; Parse header
    (let ((id nil) (name nil) (desc nil) (lang 'elisp)
          (parameters nil) (permissions nil) (source nil))
      (goto-char (point-min))
      (while (looking-at ";;; ")
        (let ((line (buffer-substring (point) (line-end-position))))
          (cond
           ((string-match "chat-tool: \\(.*\\)" line)
            (setq id (intern (match-string 1 line))))
           ((string-match "name: \\(.*\\)" line)
            (setq name (match-string 1 line)))
           ((string-match "description: \\(.*\\)" line)
            (setq desc (match-string 1 line)))
           ((string-match "language: \\(.*\\)" line)
            (setq lang (intern (match-string 1 line))))
           ((string-match "parameters: \\(.*\\)" line)
            (setq parameters
                  (let ((json-array-type 'list)
                        (json-object-type 'alist)
                        (json-key-type 'string))
                    (condition-case nil
                        (chat-tool-forge--parameters-from-json
                         (json-read-from-string (match-string 1 line)))
                      (error nil)))))
           ((string-match "permissions: \\(.*\\)" line)
            (setq permissions
                  (let ((json-array-type 'list)
                        (json-object-type 'alist)
                        (json-key-type 'symbol))
                    (condition-case nil
                        (json-read-from-string (match-string 1 line))
                      (error nil)))))))
        (forward-line 1))
      ;; Rest is source code
      (setq source (string-trim (buffer-substring (point) (point-max))))
      (when (string-empty-p source)
        (setq source nil))
      ;; Create and register tool
      (when (and id name)
        (chat-tool-forge-register
         (make-chat-forged-tool
          :id id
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
                  (or (cdr (assoc 'capabilityFields permissions)) nil))
          :version "1.0.0"
          :created-at (current-time)
          :updated-at (current-time)
          :usage-count 0
          :is-active t))))))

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
