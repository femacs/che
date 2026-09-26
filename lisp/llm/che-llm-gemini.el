;;; che-llm-gemini.el --- Gemini provider for che -*- lexical-binding: t -*-
;; Copyright (C) 2026 che contributors
;; Author: che contributors
;; Keywords: llm, gemini, google
;;; Commentary:
;; This module provides integration with the official Gemini API.
;;; Code:
(require 'che-llm)
(defgroup che-llm-gemini nil
  "Gemini provider configuration."
  :group 'che-llm)
(defcustom che-llm-gemini-default-model "gemini-2.5-flash"
  "Default Gemini model to use."
  :type 'string
  :group 'che-llm-gemini)
(defcustom che-llm-gemini-api-key nil
  "API key for Gemini."
  :type '(choice (const :tag "Use auth-source" nil)
                 (string :tag "API key"))
  :group 'che-llm-gemini)
(defcustom che-llm-gemini-api-key-fn nil
  "Function to retrieve Gemini API key."
  :type '(choice (const :tag "None" nil)
                 (function :tag "Key function"))
  :group 'che-llm-gemini)
(defun che-llm-gemini--get-api-key ()
  "Get Gemini API key from configuration."
  (or che-llm-gemini-api-key
      (when che-llm-gemini-api-key-fn
        (funcall che-llm-gemini-api-key-fn))
      (che-llm--auth-source-lookup 'gemini
                                    (che-llm-get-provider-config 'gemini))))
(defun che-llm-gemini--auth-headers (api-key _provider _config)
  "Build Gemini auth headers from API-KEY."
  (list (cons "x-goog-api-key" api-key)))
(defun che-llm-gemini--request-url (_provider config options)
  "Build Gemini request URL from CONFIG and OPTIONS."
  (let ((model (or (plist-get options :model)
                   (plist-get config :model))))
    (format "%s/v1/models/%s:%s"
            (plist-get config :base-url)
            model
            (if (plist-get options :stream)
                "streamGenerateContent?alt=sse"
              "generateContent"))))
(defun che-llm-gemini--message-role (role)
  "Map internal ROLE to a Gemini role string."
  (if (eq role :assistant)
      "model"
    "user"))
(defun che-llm-gemini--message-part (content)
  "Build one Gemini text part from CONTENT."
  `((text . ,content)))
(defun che-llm-gemini--content-part (part)
  "Encode typed PART for a Gemini user message."
  (pcase (che-content-part-type part)
    ('text (che-llm-gemini--message-part
            (che-content-part-text part)))
    ('image
     `((inlineData . ((mimeType . ,(che-content-part-mime-type part))
                      (data . ,(che-content-part-base64 part))))))
    ('file
     (if (che-content-part-text-file-p part)
         (che-llm-gemini--message-part
          (che-content-part-file-prompt part))
       `((inlineData . ((mimeType . ,(che-content-part-mime-type part))
                        (data . ,(che-content-part-base64 part)))))))
    (_
     (error "Content part %s is not valid user input"
            (che-content-part-type part)))))
(defun che-llm-gemini--build-request (messages options)
  "Build Gemini request with MESSAGES and OPTIONS."
  (let ((system-lines nil)
        (contents nil))
    (dolist (msg messages)
      (let* ((role (che-message-role msg))
             (content (or (che-message-text msg) ""))
             (parts (che-message-parts msg)))
        (when (or (not (string-empty-p content))
                  (seq-some (lambda (part)
                              (not (eq (che-content-part-type part) 'text)))
                            parts))
          (if (eq role :system)
              (progn
                (when (seq-some
                       (lambda (part)
                         (not (eq (che-content-part-type part) 'text)))
                       parts)
                  (error "System messages cannot contain attachments"))
                (push content system-lines))
            (push `((role . ,(che-llm-gemini--message-role role))
                    (parts . ,(vconcat
                               (mapcar #'che-llm-gemini--content-part parts))))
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
(defun che-llm-gemini--extract-parts-text (parts)
  "Extract concatenated text from Gemini PARTS."
  (che-content-provider-parts-text
   (che-llm-gemini--parse-parts parts)))

(defun che-llm-gemini--candidate-parts (json-data)
  "Return the first Gemini candidate's wire content parts."
  (let* ((candidates
          (che-llm--json-list (che-llm--field json-data 'candidates)))
         (content (che-llm--field (car candidates) 'content)))
    (che-llm--json-list (che-llm--field content 'parts))))

(defun che-llm-gemini--parse-parts (wire-parts)
  "Parse ordered transient content parts from Gemini WIRE-PARTS."
  (let ((index 0)
        parts)
    (dolist (wire-part (che-llm--json-list wire-parts))
      (setq index (1+ index))
      (cond
       ((che-llm--field wire-part 'text)
        (let ((text (che-llm--field wire-part 'text)))
          (unless (stringp text)
            (error "Gemini text output is malformed"))
          (push (che-content-provider-text-part text) parts)))
       ((che-llm--field wire-part 'inlineData)
        (let* ((inline (che-llm--field wire-part 'inlineData))
               (mime-type (che-llm--field inline 'mimeType))
               (metadata (che-llm--field wire-part 'partMetadata))
               (name (or (che-llm--field inline 'displayName)
                         (che-llm--field metadata 'displayName)
                         (and mime-type
                              (che-llm--generated-artifact-name
                               index mime-type)))))
          (push (che-content-provider-artifact-part
                 (che-llm--field inline 'data) name mime-type)
                parts)))
       ((che-llm--field wire-part 'fileData)
        (error "Gemini output fileData URI is not a durable artifact"))
       ((or (che-llm--field wire-part 'functionCall)
            (che-llm--field wire-part 'functionResponse))
        (error "Gemini function output is unsupported by this adapter"))
       (t (error "Unsupported Gemini output part: %S" wire-part))))
    (nreverse parts)))

(defun che-llm-gemini--parse-content-parts (json-data)
  "Parse ordered Gemini candidate parts from JSON-DATA."
  (che-llm-gemini--parse-parts
   (che-llm-gemini--candidate-parts json-data)))
(defun che-llm-gemini--parse-response (json-data)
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
         (parsed (che-llm-gemini--parse-parts parts))
         (text (che-content-provider-parts-text parsed)))
    (unless parsed
      (error "Unexpected Gemini response format: %s" (json-encode json-data)))
    text))
(defun che-llm-gemini--parse-stream-chunk (json-data)
  "Parse Gemini stream chunk JSON-DATA."
  (ignore-errors
    (che-llm-gemini--parse-response json-data)))
(che-llm-register-provider
 'gemini
 :name "Gemini"
 :protocol 'gemini
 :base-url "https://generativelanguage.googleapis.com"
 :api-key-fn #'che-llm-gemini--get-api-key
 :auth-headers-fn #'che-llm-gemini--auth-headers
 :request-url-fn #'che-llm-gemini--request-url
 :model che-llm-gemini-default-model
 :max-output-tokens 65536
 :capabilities '(:stream t :tools nil :tool-choice nil
                 :reasoning t :input-modalities (text)
                 :structured-output nil
                 :supported-options (:temperature :reasoning-effort
                                     :max-tokens))
 :model-capabilities
 (list (cons che-llm-gemini-default-model
             '(:context-window 1048576
               :max-output-tokens 65536
               :reasoning-efforts (low medium high)
               :input-modalities (text image file))))
 :request-fn #'che-llm-gemini--build-request
 :response-fn #'che-llm-gemini--parse-response
 :content-parts-fn #'che-llm-gemini--parse-content-parts
 :stream-fn #'che-llm-gemini--parse-stream-chunk)
(provide 'che-llm-gemini)
;;; che-llm-gemini.el ends here
