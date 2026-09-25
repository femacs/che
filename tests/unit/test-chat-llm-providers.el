;;; test-chat-llm-providers.el --- Tests for provider variants -*- lexical-binding: t -*-
;; Copyright (C) 2026 chat.el contributors
;; Author: chat.el contributors
;; Keywords: tests
;;; Commentary:
;; Unit tests for additional provider registration and protocol adapters.
;;; Code:
(require 'ert)
(require 'test-helper)
(require 'chat-llm)
(require 'chat-llm-claude)
(require 'chat-llm-gemini)
(ert-deftest chat-llm-registers-mainstream-providers ()
  "Test that mainstream providers are registered."
  (dolist (provider '(openai kimi kimi-code deepseek deepseek-intl deepseek-intl-anthropic qwen grok mistral glm doubao hunyuan minimax claude gemini))
    (should (assoc provider chat-llm-providers))))
(ert-deftest chat-llm-deepseek-intl-is-its-own-vendor ()
  "The international site carries its own vendor, next to the official one.

Sharing the official vendor would fold both entries into one switcher slot
and hide one of them, so the two must stay separate vendors with their own
marks."
  (dolist (provider '(deepseek-intl deepseek-intl-anthropic))
    (let ((config (chat-llm-get-provider-config provider)))
      (should config)
      (should (eq 'deepseek-intl (chat-llm-provider-vendor provider)))
      (should (equal '("deepseek-flash" "deepseek-v4-pro")
                     (chat-llm-provider-models provider)))))
  (should-not (eq (chat-llm-provider-vendor 'deepseek)
                  (chat-llm-provider-vendor 'deepseek-intl)))
  ;; Same two ids on both entries: the site is the difference, not the models.
  (should (equal (chat-llm-provider-models 'deepseek)
                 (chat-llm-provider-models 'deepseek-intl))))

(ert-deftest chat-llm-enabled-providers-filter-registry ()
  "Test enabled provider filter gates access without removing registration."
  (let ((chat-llm-enabled-providers '(kimi claude)))
    (should (chat-llm-provider-enabled-p 'kimi))
    (should-not (chat-llm-provider-enabled-p 'openai))
    (should (chat-llm-get-provider 'kimi))
    (should-not (chat-llm-get-provider 'openai))
    (should-error (chat-llm--ensure-provider 'openai))
    (should (equal (chat-llm-enabled-providers) '(claude kimi)))))
(ert-deftest chat-llm-request-url-supports-provider-specific-endpoints ()
  "Test provider specific request URL logic."
  (should (string= (chat-llm--request-url 'claude)
                   "https://api.anthropic.com/v1/messages"))
  (should (string= (chat-llm--request-url 'gemini)
                   "https://generativelanguage.googleapis.com/v1/models/gemini-2.5-flash:generateContent"))
  (should (string= (chat-llm--request-url 'gemini '(:stream t))
                   "https://generativelanguage.googleapis.com/v1/models/gemini-2.5-flash:streamGenerateContent?alt=sse")))
(ert-deftest chat-llm-custom-auth-headers-support-non-bearer-providers ()
  "Test custom auth headers for Claude and Gemini."
  (let ((chat-llm-claude-api-key "claude-key")
        (chat-llm-gemini-api-key "gemini-key"))
    (should (equal (cdr (assoc "x-api-key" (chat-llm--make-headers 'claude)))
                   "claude-key"))
    (should (equal (cdr (assoc "anthropic-version" (chat-llm--make-headers 'claude)))
                   chat-llm-claude-api-version))
    (should (equal (cdr (assoc "x-goog-api-key" (chat-llm--make-headers 'gemini)))
                   "gemini-key"))
    (should-not (assoc "Authorization" (chat-llm--make-headers 'gemini)))))
(ert-deftest chat-llm-claude-builds-messages-api-request ()
  "Test Claude request builder maps system and chat messages correctly."
  (let* ((messages (list (make-chat-message :role :system :content "System rule")
                         (make-chat-message :role :user :content "Hello")
                         (make-chat-message :role :assistant :content "Hi")))
         (request (chat-llm-claude--build-request
                   'claude messages '(:stream t :max-tokens 8192))))
    (should (equal (plist-get request :model) "claude-sonnet-4-5"))
    (should (equal (plist-get request :system) "System rule"))
    (should (= (length (plist-get request :messages)) 2))
    (should (= (plist-get request :max_tokens) 8192))
    (should-not (plist-member request :temperature))
    (should (plist-get request :stream))))
(ert-deftest chat-llm-claude-requires-explicit-output-budget ()
  "Test Claude requests fail instead of inventing an output budget."
  (should-error
   (chat-llm-claude--build-request
    'claude
    (list (make-chat-message :role :user :content "Hello"))
    nil)
   :type 'error))
(ert-deftest chat-llm-claude-parses-text-blocks ()
  "Test Claude response parser concatenates text blocks."
  (let ((json-data '((content . [((type . "text") (text . "Hello"))
                                 ((type . "text") (text . " Claude"))]))))
    (should (string= (chat-llm-claude--parse-response json-data)
                     "Hello Claude"))))
(ert-deftest chat-llm-gemini-builds-generate-content-request ()
  "Test Gemini request builder maps messages and system instruction."
  (let* ((messages (list (make-chat-message :role :system :content "You are precise")
                         (make-chat-message :role :user :content "Hello")))
         (request (chat-llm-gemini--build-request
                   messages '(:temperature 0.2 :max-tokens 8192))))
    (should (plist-get request :systemInstruction))
    (should (= (length (plist-get request :contents)) 1))
    (should (= (plist-get (plist-get request :generationConfig) :temperature) 0.2))
    (should (= (plist-get (plist-get request :generationConfig) :maxOutputTokens)
               8192))))
(ert-deftest chat-llm-gemini-does-not-invent-generation-options ()
  "Test Gemini omits generation options that were not explicitly prepared."
  (let ((request
         (chat-llm-gemini--build-request
          (list (make-chat-message :role :user :content "Hello"))
          nil)))
    (should-not (plist-member request :generationConfig))))
(ert-deftest chat-llm-gemini-parses-candidate-parts ()
  "Test Gemini response parser joins candidate text parts."
  (let ((json-data '((candidates . [((content . ((parts . [((text . "Hello"))
                                                            ((text . " Gemini"))]))))]))))
    (should (string= (chat-llm-gemini--parse-response json-data)
                     "Hello Gemini"))))

(ert-deftest chat-llm-claude-normalizes-ordered-generated-content ()
  "Claude text, image and document blocks retain their provider order."
  (let* ((json-data
          `((content . [((type . "text") (text . "before"))
                        ((type . "image")
                         (source . ((type . "base64")
                                    (media_type . "image/png")
                                    (data . ,(base64-encode-string
                                              "image bytes" t)))))
                        ((type . "text") (text . "after"))
                        ((type . "document") (name . "report.pdf")
                         (source . ((type . "base64")
                                    (media_type . "application/pdf")
                                    (data . ,(base64-encode-string
                                              "pdf bytes" t)))))])))
         (parts (chat-llm-claude--parse-content-parts json-data)))
    (should (equal '(text image text file)
                   (mapcar #'chat-content-provider-part-type parts)))
    (should (equal "beforeafter"
                   (chat-content-provider-parts-text parts)))
    (should (equal "image bytes"
                   (chat-content-provider-part-bytes (nth 1 parts))))
    (should (equal "report.pdf"
                   (chat-content-provider-part-name (nth 3 parts))))))

(ert-deftest chat-llm-claude-normalizes-stream-content-blocks ()
  "Claude stream starts and deltas use the same transient part contract."
  (let* ((delta
         '((type . "content_block_delta")
            (delta . ((type . "text_delta") (text . "hello")))))
         (start
          (list
           '(type . "content_block_start")
           (cons
            'content_block
            (list
             '(type . "image")
             (cons 'source
                   (list '(type . "base64")
                         '(media_type . "image/png")
                         (cons 'data (base64-encode-string "png" t))))))))
         (parts (append (chat-llm-claude--parse-content-parts delta)
                        (chat-llm-claude--parse-content-parts start))))
    (should (equal '(text image)
                   (mapcar #'chat-content-provider-part-type parts)))
    (should (equal "hello" (chat-content-provider-parts-text parts)))))

(ert-deftest chat-llm-gemini-normalizes-inline-generated-content ()
  "Gemini inlineData supports mixed and binary-only candidate responses."
  (let* ((mixed
          `((candidates
             . [((content
                  . ((parts
                      . [((text . "before"))
                         ((inlineData
                           . ((mimeType . "image/png")
                              (displayName . "chart.png")
                              (data . ,(base64-encode-string "png" t)))))
                         ((text . "after"))]))))])))
         (binary-only
          `((candidates
             . [((content
                  . ((parts
                      . [((inlineData
                           . ((mimeType . "application/pdf")
                              (data . ,(base64-encode-string "pdf" t)))))]))))])))
         (mixed-parts (chat-llm-gemini--parse-content-parts mixed))
         (binary-parts (chat-llm-gemini--parse-content-parts binary-only)))
    (should (equal '(text image text)
                   (mapcar #'chat-content-provider-part-type mixed-parts)))
    (should (equal "beforeafter"
                   (chat-llm-gemini--parse-response mixed)))
    (should (equal '(file)
                   (mapcar #'chat-content-provider-part-type binary-parts)))
    (should (equal "" (chat-llm-gemini--parse-response binary-only)))
    (should (equal "generated-1.pdf"
                   (chat-content-provider-part-name (car binary-parts))))))

(ert-deftest chat-llm-gemini-refuses-undurable-output-uri ()
  "Gemini fileData output never becomes a session reference to a remote URI."
  (should-error
   (chat-llm-gemini--parse-content-parts
    '((candidates
       . [((content
            . ((parts
                . [((fileData . ((mimeType . "image/png")
                                 (fileUri . "https://example.invalid/a"))))]))))])))
   :type 'error))
(provide 'test-chat-llm-providers)
;;; test-chat-llm-providers.el ends here
