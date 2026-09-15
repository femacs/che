;;; chat-llm-gemini.el --- Gemini provider for chat.el -*- lexical-binding: t -*-
;; Copyright (C) 2026 chat.el contributors
;; Author: chat.el contributors
;; Keywords: llm, gemini, google
;;; Commentary:
;; This module provides integration with the official Gemini API.
;;; Code:
(require 'chat-llm)
(defgroup chat-llm-gemini nil
  "Gemini provider configuration."
  :group 'chat-llm)
(defcustom chat-llm-gemini-default-model "gemini-2.5-flash"
  "Default Gemini model to use."
  :type 'string
  :group 'chat-llm-gemini)
(defcustom chat-llm-gemini-api-key nil
  "API key for Gemini."
  :type '(choice (const :tag "Use auth-source" nil)
                 (string :tag "API key"))
  :group 'chat-llm-gemini)
(defcustom chat-llm-gemini-api-key-fn nil
  "Function to retrieve Gemini API key."
  :type '(choice (const :tag "None" nil)
                 (function :tag "Key function"))
  :group 'chat-llm-gemini)
(defun chat-llm-gemini--get-api-key ()
  "Get Gemini API key from configuration."
  (or chat-llm-gemini-api-key
      (when chat-llm-gemini-api-key-fn
        (funcall chat-llm-gemini-api-key-fn))
      (chat-llm--auth-source-lookup 'gemini
                                    (chat-llm-get-provider-config 'gemini))))
(defun chat-llm-gemini--auth-headers (api-key _provider _config)
  "Build Gemini auth headers from API-KEY."
  (list (cons "x-goog-api-key" api-key)))
(defun chat-llm-gemini--request-url (_provider config options)
  "Build Gemini request URL from CONFIG and OPTIONS."
  (let ((model (or (plist-get options :model)
                   (plist-get config :model))))
    (format "%s/v1/models/%s:%s"
            (plist-get config :base-url)
            model
            (if (plist-get options :stream)
                "streamGenerateContent?alt=sse"
              "generateContent"))))
(defun chat-llm-gemini--message-role (role)
  "Map internal ROLE to a Gemini role string."
  (if (eq role :assistant)
      "model"
    "user"))
(defun chat-llm-gemini--message-part (content)
  "Build one Gemini text part from CONTENT."
  `((text . ,content)))
(defun chat-llm-gemini--content-part (part)
  "Encode typed PART for a Gemini user message."
  (pcase (chat-content-part-type part)
    ('text (chat-llm-gemini--message-part
            (chat-content-part-text part)))
    ('image
     `((inlineData . ((mimeType . ,(chat-content-part-mime-type part))
                      (data . ,(chat-content-part-base64 part))))))
    ('file
     (if (chat-content-part-text-file-p part)
         (chat-llm-gemini--message-part
          (chat-content-part-file-prompt part))
       `((inlineData . ((mimeType . ,(chat-content-part-mime-type part))
                        (data . ,(chat-content-part-base64 part)))))))
    (_
     (error "Content part %s is not valid user input"
            (chat-content-part-type part)))))
(defun chat-llm-gemini--build-request (messages options)
  "Build Gemini request with MESSAGES and OPTIONS."
  (let ((system-lines nil)
        (contents nil))
    (dolist (msg messages)
      (let* ((role (chat-message-role msg))
             (content (or (chat-message-text msg) ""))
             (parts (chat-message-parts msg)))
        (when (or (not (string-empty-p content))
                  (seq-some (lambda (part)
                              (not (eq (chat-content-part-type part) 'text)))
                            parts))
          (if (eq role :system)
              (progn
                (when (seq-some
                       (lambda (part)
                         (not (eq (chat-content-part-type part) 'text)))
                       parts)
                  (error "System messages cannot contain attachments"))
                (push content system-lines))
            (push `((role . ,(chat-llm-gemini--message-role role))
                    (parts . ,(vconcat
                               (mapcar #'chat-llm-gemini--content-part parts))))
                  contents)))))
    (let ((generation-config nil)
          (request (list :contents (vconcat (nreverse contents)))))
      (when (plist-member options :temperature)
        (setq generation-config
              (plist-put generation-config :temperature
                         (plist-get options :temperature))))
      (when (plist-member options :max-tokens)
        (setq generation-config
              (plist-put generation-config :maxOutputTokens
                         (plist-get options :max-tokens))))
      (when (plist-member options :reasoning-effort)
        (setq generation-config
              (plist-put generation-config :thinkingConfig
                         (list :thinkingLevel
                               (plist-get options :reasoning-effort)))))
      (when generation-config
        (setq request
              (plist-put request :generationConfig generation-config)))
      (when system-lines
        (setq request
              (plist-put request :systemInstruction
                         `((parts . [((text . ,(mapconcat #'identity
                                                          (nreverse system-lines)
                                                          "\n\n")))])))))
      request)))
(defun chat-llm-gemini--extract-parts-text (parts)
  "Extract concatenated text from Gemini PARTS."
  (chat-content-provider-parts-text
   (chat-llm-gemini--parse-parts parts)))

(defun chat-llm-gemini--candidate-parts (json-data)
  "Return the first Gemini candidate's wire content parts."
  (let* ((candidates
          (chat-llm--json-list (chat-llm--field json-data 'candidates)))
         (content (chat-llm--field (car candidates) 'content)))
    (chat-llm--json-list (chat-llm--field content 'parts))))

(defun chat-llm-gemini--parse-parts (wire-parts)
  "Parse ordered transient content parts from Gemini WIRE-PARTS."
  (let ((index 0)
        parts)
    (dolist (wire-part (chat-llm--json-list wire-parts))
      (setq index (1+ index))
      (cond
       ((chat-llm--field wire-part 'text)
        (let ((text (chat-llm--field wire-part 'text)))
          (unless (stringp text)
            (error "Gemini text output is malformed"))
          (push (chat-content-provider-text-part text) parts)))
       ((chat-llm--field wire-part 'inlineData)
        (let* ((inline (chat-llm--field wire-part 'inlineData))
               (mime-type (chat-llm--field inline 'mimeType))
               (metadata (chat-llm--field wire-part 'partMetadata))
               (name (or (chat-llm--field inline 'displayName)
                         (chat-llm--field metadata 'displayName)
                         (and mime-type
                              (chat-llm--generated-artifact-name
                               index mime-type)))))
          (push (chat-content-provider-artifact-part
                 (chat-llm--field inline 'data) name mime-type)
                parts)))
       ((chat-llm--field wire-part 'fileData)
        (error "Gemini output fileData URI is not a durable artifact"))
       ((or (chat-llm--field wire-part 'functionCall)
            (chat-llm--field wire-part 'functionResponse))
        (error "Gemini function output is unsupported by this adapter"))
       (t (error "Unsupported Gemini output part: %S" wire-part))))
    (nreverse parts)))

(defun chat-llm-gemini--parse-content-parts (json-data)
  "Parse ordered Gemini candidate parts from JSON-DATA."
  (chat-llm-gemini--parse-parts
   (chat-llm-gemini--candidate-parts json-data)))
(defun chat-llm-gemini--parse-response (json-data)
  "Parse Gemini response JSON-DATA."
  (when-let ((error-obj (cdr (assoc 'error json-data))))
    (error "Gemini API error: %s"
           (or (cdr (assoc 'message error-obj))
               (json-encode error-obj))))
  (let* ((candidates (cdr (assoc 'candidates json-data)))
         (first-candidate (car (if (vectorp candidates)
                                   (append candidates nil)
                                 candidates)))
         (content (cdr (assoc 'content first-candidate)))
         (parts (cdr (assoc 'parts content)))
         (parsed (chat-llm-gemini--parse-parts parts))
         (text (chat-content-provider-parts-text parsed)))
    (unless parsed
      (error "Unexpected Gemini response format: %s" (json-encode json-data)))
    text))
(defun chat-llm-gemini--parse-stream-chunk (json-data)
  "Parse Gemini stream chunk JSON-DATA."
  (ignore-errors
    (chat-llm-gemini--parse-response json-data)))
(chat-llm-register-provider
 'gemini
 :name "Gemini"
 :protocol 'gemini
 :base-url "https://generativelanguage.googleapis.com"
 :api-key-fn #'chat-llm-gemini--get-api-key
 :auth-headers-fn #'chat-llm-gemini--auth-headers
 :request-url-fn #'chat-llm-gemini--request-url
 :model chat-llm-gemini-default-model
 :max-output-tokens 65536
 :capabilities '(:stream t :tools nil :tool-choice nil
                 :reasoning t :input-modalities (text)
                 :structured-output nil
                 :supported-options (:temperature :reasoning-effort
                                     :max-tokens))
 :model-capabilities
 (list (cons chat-llm-gemini-default-model
             '(:context-window 1048576
               :max-output-tokens 65536
               :reasoning-efforts (low medium high)
               :input-modalities (text image file))))
 :request-fn #'chat-llm-gemini--build-request
 :response-fn #'chat-llm-gemini--parse-response
 :content-parts-fn #'chat-llm-gemini--parse-content-parts
 :stream-fn #'chat-llm-gemini--parse-stream-chunk)
(provide 'chat-llm-gemini)
;;; chat-llm-gemini.el ends here
