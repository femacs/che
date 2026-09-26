;;; test-che-llm-openai.el --- Tests for OpenAI provider -*- lexical-binding: t -*-

;; Copyright (C) 2026 che contributors

;; Author: che contributors
;; Keywords: tests

;; This file is not part of GNU Emacs.

;;; Commentary:

;; Unit tests for OpenAI LLM provider implementation.

;;; Code:

(require 'ert)
(require 'test-helper)
(require 'che-llm)

(ert-deftest che-llm-openai-is-registered ()
  "Test that OpenAI provider is registered by default."
  (should (assoc 'openai che-llm-providers)))

(ert-deftest che-llm-openai-has-correct-base-url ()
  "Test that OpenAI has correct API endpoint."
  (let ((config (che-llm-get-provider 'openai)))
    (should (string= (plist-get config :base-url)
                     "https://api.openai.com/v1"))))

(ert-deftest che-llm-openai-formats-request-correctly ()
  "Test OpenAI-specific request formatting."
  (let* ((messages (list (make-che-message :role :user :content "Hello")))
         (request (che-llm--build-request 'openai messages '(:temperature 0.8))))
    (should (equal (plist-get request :model) "gpt-4o"))
    (should (= (plist-get request :temperature) 0.8))
    (should (plist-get request :messages))))

(provide 'test-che-llm-openai)
;;; test-che-llm-openai.el ends here
