;;; che-llm-openai.el --- OpenAI LLM provider for che -*- lexical-binding: t -*-

;; Copyright (C) 2026 che contributors

;; Author: che contributors
;; Keywords: llm, openai, gpt

;; This file is not part of GNU Emacs.

;;; Commentary:

;; This module provides integration with OpenAI's API.
;; Supports GPT-4o, GPT-4o-mini, and other OpenAI models.

;;; Code:

(require 'che-llm)

;; ------------------------------------------------------------------
;; Configuration
;; ------------------------------------------------------------------

(defgroup che-llm-openai nil
  "OpenAI LLM provider configuration."
  :group 'che-llm)

(defcustom che-llm-openai-default-model "gpt-4o"
  "Default OpenAI model to use."
  :type 'string
  :group 'che-llm-openai)

(defcustom che-llm-openai-api-key nil
  "API key for OpenAI.
If nil, will try to lookup from auth-source or che-llm-openai-api-key-fn."
  :type '(choice (const :tag "Use auth-source" nil)
                 (string :tag "API Key"))
  :group 'che-llm-openai)

(defcustom che-llm-openai-api-key-fn nil
  "Function to retrieve OpenAI API key."
  :type '(choice (const :tag "None" nil)
                 (function :tag "Key function"))
  :group 'che-llm-openai)

;; ------------------------------------------------------------------
;; Provider Setup
;; ------------------------------------------------------------------

(defun che-llm-openai--get-api-key ()
  "Get OpenAI API key from configuration."
  (or che-llm-openai-api-key
      (when che-llm-openai-api-key-fn
        (funcall che-llm-openai-api-key-fn))
      (che-llm--auth-source-lookup 'openai (che-llm-get-provider-config 'openai))))

;; ------------------------------------------------------------------
;; Provider Registration
;; ------------------------------------------------------------------

(che-llm-register-openai-compatible-provider
 'openai
 "OpenAI"
 "https://api.openai.com/v1"
 che-llm-openai-default-model
 :api-key-fn #'che-llm-openai--get-api-key
 :context-window 128000
 :max-output-tokens 16384
 :model-capabilities
 (list (cons che-llm-openai-default-model
             '(:context-window 128000
               :max-output-tokens 16384
               :reasoning nil
               :input-modalities (text image)))))

(provide 'che-llm-openai)
;;; che-llm-openai.el ends here
