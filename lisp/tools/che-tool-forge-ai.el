;;; che-tool-forge-ai.el --- AI-assisted tool generation -*- lexical-binding: t -*-

;; Copyright (C) 2026 che contributors

;; Author: che contributors
;; Keywords: tools, ai, generation

;; This file is not part of GNU Emacs.

;;; Commentary:

;; This module integrates tool forging with AI conversation.
;; It detects tool creation requests, generates code via LLM,
;; and automatically registers new tools.

;;; Code:

(require 'che-approval)
(require 'che-tool-forge)
(require 'che-session)
(require 'che-model-runtime)
(require 'che-model-event)

(defvar che-default-model)

;; ------------------------------------------------------------------
;; Detection
;; ------------------------------------------------------------------

(defcustom che-tool-forge-ai-trigger-patterns
  '("create a tool" "make a tool" "write a tool" "forge a tool"
    "帮我写个工具" "创建一个工具" "生成一个工具")
  "Patterns that trigger tool generation."
  :type '(repeat string)
  :group 'che-tool-forge)

(defun che-tool-forge-ai--tool-request-p (message)
  "Check if MESSAGE is a request to create a tool."
  (let ((case-fold-search t))
    (seq-find (lambda (pattern)
                (string-match-p pattern message))
              che-tool-forge-ai-trigger-patterns)))

(defun che-tool-forge-ai--extract-description (message)
  "Extract tool description from MESSAGE."
  ;; Simple extraction - remove trigger words
  (let ((desc (replace-regexp-in-string
               (regexp-opt che-tool-forge-ai-trigger-patterns 'words)
               ""
               message
               'fixed-case)))
    (string-trim desc)))

;; ------------------------------------------------------------------
;; Prompt Engineering
;; ------------------------------------------------------------------

(defun che-tool-forge-ai--build-prompt (description)
  "Build LLM prompt for tool generation from DESCRIPTION."
  (let* ((existing-tools (che-tool-forge-list))
         (tool-list (if existing-tools
                       (mapconcat (lambda (tool)
                                   (format "- %s: %s"
                                          (che-forged-tool-id tool)
                                          (che-forged-tool-description tool)))
                                 existing-tools
                                 "\n")
                     "None yet")))
    (format "You are a tool smith for an Emacs-based AI system.

Your task: Create an Emacs Lisp tool based on the description.

Available tools for reference:
%s

Requirements:
1. Create a lambda function that takes appropriate parameters
2. Return the result (don't print)
3. Include docstring explaining what it does
4. Keep it simple and focused on one task
5. Use only standard Emacs Lisp functions

Tool description: %s

Respond with ONLY the Emacs Lisp code, no explanations, no markdown formatting.
The code should be a single lambda expression like:
(lambda (arg1 arg2) \"Docstring\" (do-something arg1 arg2))"
           tool-list
           description)))

;; ------------------------------------------------------------------
;; Tool Generation
;; ------------------------------------------------------------------

(defun che-tool-forge-ai-create
    (description success error-callback session &optional model)
  "Ask MODEL for a tool matching DESCRIPTION in SESSION without blocking Emacs.

SUCCESS receives the registered tool; ERROR-CALLBACK receives a message.  The
request goes out asynchronously and the approval, compilation and registration
run in its reply callback, because the synchronous form this replaces held the
main loop for the whole model call."
  (unless session
    (error "Tool Forge AI requests require an owning session"))
  (let* ((prompt (che-tool-forge-ai--build-prompt description))
         (messages (list (make-che-message
                          :id "system"
                          :role :system
                          :content "You are a tool smith.")
                         (make-che-message
                          :id "user"
                          :role :user
                          :content prompt))))
    (che-model-request-events
     (or model che-default-model)
     messages
     (lambda (model-event)
       (pcase (che-model-event-type model-event)
         ('completed
          (condition-case err
              (let* ((payload (che-model-event-payload model-event))
                     (response (plist-get payload :result))
                     (spec (che-tool-forge-ai--parse-response
                            response description))
                     (tool (and (che-approval-request-tool-creation
                                 description spec)
                                (apply #'make-che-forged-tool spec))))
                (if (null tool)
                    (funcall error-callback
                             "Tool creation was not approved")
                  (when (eq (che-forged-tool-language tool) 'elisp)
                    (che-tool-forge--compile-elisp tool))
                  (che-tool-forge-register tool)
                  (funcall success tool)))
            (error (funcall error-callback (error-message-string err)))))
         ('error
          (funcall error-callback
                   (format "%s"
                           (or (plist-get
                                (che-model-event-payload model-event)
                                :message)
                               "tool generation request failed"))))))
     (list :temperature 0.2
           :max-tokens 500
           :stream nil
           :connection-session session))))

(defun che-tool-forge-ai--parse-response (response description)
  "Parse LLM RESPONSE into tool spec plist."
  (let* ((content (if (stringp response)
                      response
                    (plist-get response :content)))
         (code (che-tool-forge-ai--extract-code content))
         (id (che-tool-forge-ai--generate-id description))
         (name (che-tool-forge-ai--generate-name description)))
    (list :id id
          :name name
          :description description
          :language 'elisp
          :source-code code
          :owner 'tool-forge
          :sensitivity 'restricted
          :effects '(read write execute outbound destructive)
          :idempotency 'non-idempotent
          :usage-count 0
          :is-active t)))

(defun che-tool-forge-ai--extract-code (response)
  "Extract code from LLM RESPONSE."
  ;; Remove markdown code blocks if present
  (let ((code (replace-regexp-in-string "```[^\n]*\n" "" (or response ""))))
    (setq code (replace-regexp-in-string "```" "" code))
    (string-trim code)))

(defun che-tool-forge-ai--generate-id (description)
  "Generate tool ID from DESCRIPTION."
  (let* ((words (split-string (downcase description)))
         (key-words (seq-take (seq-remove (lambda (w)
                                           (member w '("a" "an" "the" "that" "which"
                                                      "create" "make" "write" "tool"
                                                      "帮我" "创建" "一个" "工具")))
                                         words)
                             3))
         (id-str (mapconcat #'identity key-words "-")))
    (intern (if (string= id-str "")
               "custom-tool"
              id-str))))

(defun che-tool-forge-ai--generate-name (description)
  "Generate human-readable tool name from DESCRIPTION."
  (let ((name (replace-regexp-in-string "\\(create\\|make\\|write\\) a\\(n\\)? tool\\(to\\|that\\)?"
                                       ""
                                       description
                                       'fixed-case)))
    (string-trim (capitalize name))))

;; ------------------------------------------------------------------
;; Integration
;; ------------------------------------------------------------------

(provide 'che-tool-forge-ai)
;;; che-tool-forge-ai.el ends here
