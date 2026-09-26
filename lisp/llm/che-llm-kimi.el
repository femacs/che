;;; che-llm-kimi.el --- Kimi LLM provider for che -*- lexical-binding: t -*-

;; Copyright (C) 2026 che contributors

;; Author: che contributors
;; Keywords: llm, kimi, moonshot

;; This file is not part of GNU Emacs.

;;; Commentary:

;; This module provides integration with Moonshot AI's Kimi API.
;; Register your API key via auth-source or custom configuration.

;;; Code:

(require 'che-llm)

;; ------------------------------------------------------------------
;; Configuration
;; ------------------------------------------------------------------

(defgroup che-llm-kimi nil
  "Kimi LLM provider configuration."
  :group 'che-llm)

(defcustom che-llm-kimi-default-model "moonshot-v1-8k"
  "Default Kimi model to use."
  :type 'string
  :group 'che-llm-kimi)

(defcustom che-llm-kimi-api-key nil
  "API key for Kimi.
If nil, will try to lookup from auth-source or che-llm-kimi-api-key-fn."
  :type '(choice (const :tag "Use auth-source" nil)
                 (string :tag "API Key"))
  :group 'che-llm-kimi)

(defcustom che-llm-kimi-api-key-fn nil
  "Function to retrieve Kimi API key.
Called with no arguments, should return the API key string."
  :type '(choice (const :tag "None" nil)
                 (function :tag "Key function"))
  :group 'che-llm-kimi)

;; ------------------------------------------------------------------
;; Provider Setup
;; ------------------------------------------------------------------

(defun che-llm-kimi--get-api-key ()
  "Get Kimi API key from configuration."
  (or che-llm-kimi-api-key
      (when che-llm-kimi-api-key-fn
        (funcall che-llm-kimi-api-key-fn))
      (che-llm--auth-source-lookup 'kimi (che-llm-get-provider-config 'kimi))))

;; ------------------------------------------------------------------
;; Provider Registration
;; ------------------------------------------------------------------

(che-llm-register-openai-compatible-provider
 'kimi
 "Kimi"
 "https://api.moonshot.cn/v1"
 che-llm-kimi-default-model
 :api-key-fn #'che-llm-kimi--get-api-key
 :context-window 8192
 :max-output-tokens 4096
 :model-capabilities
 (list (cons che-llm-kimi-default-model
             '(:context-window 8192
               :max-output-tokens 4096))))

;; Parser functions are available directly via provide

(provide 'che-llm-kimi)
;;; che-llm-kimi.el ends here
