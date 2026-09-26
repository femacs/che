;;; test-che-llm-kimi.el --- Tests for che-llm-kimi.el -*- lexical-binding: t -*-

;; Copyright (C) 2026 che contributors

;; Author: che contributors
;; Keywords: tests

;; This file is not part of GNU Emacs.

;;; Commentary:

;; Unit tests for Kimi LLM provider implementation.

;;; Code:

(require 'ert)
(require 'cl-lib)
(require 'test-helper)
(require 'che-llm)

;; Skip tests if no API key available
(defun test-che-kimi--has-api-key ()
  "Check if Kimi API key is available."
  (condition-case nil
      (che-llm--get-api-key 'kimi)
    (error nil)))

;; ------------------------------------------------------------------
;; Provider Setup
;; ------------------------------------------------------------------

(ert-deftest che-llm-kimi-is-registered ()
  "Test that Kimi provider is registered by default."
  (should (assoc 'kimi che-llm-providers)))

(ert-deftest che-llm-kimi-has-correct-base-url ()
  "Test that Kimi has correct API endpoint."
  (let ((config (che-llm-get-provider 'kimi)))
    (should (string= (plist-get config :base-url)
                     "https://api.moonshot.cn/v1"))))

;; ------------------------------------------------------------------
;; Request Formatting
;; ------------------------------------------------------------------

(ert-deftest che-llm-kimi-formats-request-correctly ()
  "Test Kimi-specific request formatting."
  (let* ((messages (list (make-che-message :role :user :content "Hello Kimi")))
         (request (che-llm--build-request 'kimi messages '(:temperature 0.7))))
    (should (equal (plist-get request :model) "moonshot-v1-8k"))
    (should (= (plist-get request :temperature) 0.7))
    (should (plist-get request :messages))
    (should-not (plist-get request :stream))))

;; ------------------------------------------------------------------
;; Response Parsing
;; ------------------------------------------------------------------

(ert-deftest che-llm-kimi-parses-response-correctly ()
  "Test parsing Kimi API response."
  (let* ((json-data (list (cons 'choices
                                (vector (list (cons 'message
                                                    (list (cons 'content "Hello from Kimi")
                                                          (cons 'role "assistant"))))))))
         (parsed (che-llm-parse-openai-compatible-response json-data)))
    (should (string= parsed "Hello from Kimi"))))

(ert-deftest che-llm-kimi-handles-stream-chunk ()
  "Test parsing Kimi stream chunk."
  (let* ((chunk (list (cons 'choices
                            (vector (list (cons 'delta
                                                (list (cons 'content " chunk"))))))))
         (parsed (che-llm-parse-openai-compatible-stream chunk)))
    (should (string= parsed " chunk"))))

(provide 'test-che-llm-kimi)
;;; test-che-llm-kimi.el ends here
