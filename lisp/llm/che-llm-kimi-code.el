;;; che-llm-kimi-code.el --- Kimi Code China provider for che -*- lexical-binding: t -*-

;; Copyright (C) 2026 Free Software Foundation, Inc.

;; Author: Your Name
;; Keywords: tools, convenience

;; This file is part of che.

;;; Commentary:

;; Kimi Code China provider configuration.
;; API documentation: https://www.kimi.com/code/docs/more/third-party-agents.html

;;; Code:

(require 'che-llm)
(require 'che-llm-claude)

;; ------------------------------------------------------------------
;; Configuration
;; ------------------------------------------------------------------

(defgroup che-llm-kimi-code nil
  "Kimi Code China provider for che."
  :group 'chat)

(defcustom che-llm-kimi-code-api-key nil
  "API key for Kimi Code China.
Get your key from: https://www.kimi.com/code"
  :type '(choice (string :tag "API Key")
                 (function :tag "Function returning API key"))
  :group 'che-llm-kimi-code)

(defcustom che-llm-kimi-code-api-key-fn nil
  "Function to retrieve Kimi Code API key dynamically."
  :type '(choice (const nil) function)
  :group 'che-llm-kimi-code)

(defcustom che-llm-kimi-code-default-model "k3-256k"
  "Default model for Kimi Code China."
  :type 'string
  :group 'che-llm-kimi-code)

;; ------------------------------------------------------------------
;; Provider Implementation
;; ------------------------------------------------------------------

(defun che-llm-kimi-code--get-api-key ()
  "Get Kimi Code API key from configuration."
  (or che-llm-kimi-code-api-key
      (when che-llm-kimi-code-api-key-fn
        (funcall che-llm-kimi-code-api-key-fn))
      (che-llm--auth-source-lookup 'kimi-code
                                    (che-llm-get-provider-config 'kimi-code))))

(defun che-llm-kimi-code--build-request (messages options)
  "Build Kimi Code request with MESSAGES and OPTIONS.

Uses OpenAI-compatible format."
  (let* ((model (or (plist-get options :model)
                    che-llm-kimi-code-default-model))
         (max-tokens (or (plist-get options :max-tokens) 32768))
         (temperature (if (plist-member options :temperature)
                          (plist-get options :temperature)
                        1))
         (stream (plist-get options :stream)))
    `((model . ,model)
      (messages . ,(che-llm--format-messages
                    messages
                    (che-llm--reasoning-replay-mode 'kimi-code model)))
      ;; The exact model profile injects 1 and rejects conflicts before this
      ;; builder.  The fallback keeps direct internal builder calls valid.
      (temperature . ,temperature)
      (max_tokens . ,max-tokens)
      ,@(when (plist-member options :reasoning-effort)
          `((reasoning_effort . ,(plist-get options :reasoning-effort))))
      ,@(when stream
          `((stream . ,stream)
            (stream_options . ((include_usage . t)))))
      ,@(when-let ((tools (plist-get options :tools)))
          `((tools . ,tools)
            (tool_choice . "auto"))))))

(defun che-llm-kimi-code--parse-response (json-data)
  "Parse Kimi Code API JSON-DATA response.

Handles OpenAI-compatible response format."
  ;; Check for API error response
  (when-let ((error-obj (cdr (assoc 'error json-data))))
    (let ((err-msg (cdr (assoc 'message error-obj)))
          (err-type (cdr (assoc 'type error-obj))))
      (error "Kimi Code API error: %s (%s)"
             (or err-msg "Unknown")
             (or err-type "unknown"))))
  ;; Parse normal response
  (let* ((choices (cdr (assoc 'choices json-data)))
         (first-choice (and choices
                            (if (vectorp choices)
                                (aref choices 0)
                              (car choices))))
         (message (and first-choice (cdr (assoc 'message first-choice)))))
    (unless message
      (error "Unexpected response format: %s"
             (json-encode json-data)))
    (let ((content (cdr (assoc 'content message))))
      (if (or (vectorp content) (and (listp content) content))
          (che-content-provider-parts-text
           (che-llm-parse-openai-compatible-content-parts json-data))
        (che-llm--normalize-content content)))))

(defun che-llm-kimi-code--parse-stream-chunk (json-data)
  "Parse a Kimi Code streaming chunk JSON-DATA.

Uses OpenAI-compatible streaming format."
  (let* ((choices (cdr (assoc 'choices json-data)))
         (first-choice (and choices
                            (if (vectorp choices)
                                (aref choices 0)
                              (car choices))))
         (delta (and first-choice (cdr (assoc 'delta first-choice))))
         (content (and delta (cdr (assoc 'content delta)))))
    content))

;; ------------------------------------------------------------------
;; Custom Headers
;; ------------------------------------------------------------------

(defun che-llm-kimi-code--headers ()
  "Generate Kimi Code provider headers not owned by the request core."
  '(("Accept" . "application/json")))

;; ------------------------------------------------------------------
;; Provider Registration
;; ------------------------------------------------------------------

(defconst che-llm-kimi-code-models
  '("k3" "k3-256k" "kimi-for-coding" "kimi-for-coding-highspeed")
  "Model ids the Kimi Code channel serves, as its own /models returns them.

`k3' carries a million tokens of context for members who have unlocked
it, `k3-256k' is the same model at a quarter of that and about half the
consumption, and the two `kimi-for-coding' ids are the previous
   generation, the highspeed one gated behind a higher tier.")

(defconst che-llm-kimi-code-model-capabilities
  '(("k3" .
     (:context-window 1048576
      :reasoning-replay all-assistant
      :reasoning-efforts (low high max)
      :supported-options (:temperature :reasoning-effort :max-tokens)))
    ("k3-256k" .
     (:context-window 262144
      :reasoning-replay all-assistant
      :reasoning-efforts (low high max)
      :supported-options (:temperature :reasoning-effort :max-tokens)))
    ("kimi-for-coding" .
     (:context-window 1048576
      :reasoning-replay all-assistant
      :reasoning-efforts (low high max)
      :supported-options (:temperature :reasoning-effort :max-tokens)))
    ("kimi-for-coding-highspeed" .
     (:context-window 262144
      :reasoning-replay all-assistant)))
  "Verified Kimi Code model limits and exact OpenAI effort vocabularies.")

(defconst che-llm-kimi-code-anthropic-model-capabilities
  (mapcar
   (lambda (entry)
     (cons (car entry)
           (list :context-window (plist-get (cdr entry) :context-window)
                 :reasoning-replay 'all-assistant)))
   che-llm-kimi-code-model-capabilities)
  "Verified Kimi limits without inventing Anthropic effort serialization.")

(che-llm-register-provider
 'kimi-code
 :name "Kimi Code"
 :protocol 'openai
 :base-url "https://api.kimi.com/coding/v1"
 :async-transport 'curl
 :api-key-fn #'che-llm-kimi-code--get-api-key
 :model che-llm-kimi-code-default-model
 :vendor 'kimi-code
 :models che-llm-kimi-code-models
 :max-output-tokens 32768
 :capabilities '(:stream t :tools t :tool-choice (auto)
                 :reasoning t :input-modalities (text)
                 :structured-output unknown
                 :supported-options (:temperature :max-tokens)
                 :fixed-options (:temperature 1))
 :model-capabilities che-llm-kimi-code-model-capabilities
 :headers #'che-llm-kimi-code--headers
 :build-request-fn #'che-llm-kimi-code--build-request
 :response-fn #'che-llm-kimi-code--parse-response
 :content-parts-fn #'che-llm-parse-openai-compatible-content-parts
 :stream-fn #'che-llm-kimi-code--parse-stream-chunk)

;; Kimi Code also speaks the Anthropic Messages protocol on the same
;; host, so it registers through the anthropic compatible factory.
(che-llm-register-anthropic-compatible-provider
 'kimi-code-anthropic
 "Kimi Code (Anthropic)"
 "https://api.kimi.com/coding"
 che-llm-kimi-code-default-model
 :async-transport 'curl
 :api-key-fn #'che-llm-kimi-code--get-api-key
 :vendor 'kimi-code
 :models che-llm-kimi-code-models
 :max-output-tokens 32768
 :capabilities '(:stream t :tools t :tool-choice nil
                 :reasoning t :input-modalities (text)
                 :structured-output nil
                 :supported-options (:max-tokens))
 :model-capabilities che-llm-kimi-code-anthropic-model-capabilities)

(provide 'che-llm-kimi-code)
;;; che-llm-kimi-code.el ends here
