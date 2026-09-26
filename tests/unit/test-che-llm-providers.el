;;; test-che-llm-providers.el --- Tests for provider variants -*- lexical-binding: t -*-
;; Copyright (C) 2026 che contributors
;; Author: che contributors
;; Keywords: tests
;;; Commentary:
;; Unit tests for additional provider registration and protocol adapters.
;;; Code:
(require 'ert)
(require 'test-helper)
(require 'che-llm)
(require 'che-llm-claude)
(require 'che-llm-gemini)
(ert-deftest che-llm-registers-mainstream-providers ()
  "Test that mainstream providers are registered."
  (dolist (provider '(openai kimi kimi-code deepseek deepseek-intl deepseek-intl-anthropic qwen grok mistral glm doubao hunyuan minimax claude gemini))
    (should (assoc provider che-llm-providers))))
(ert-deftest che-llm-deepseek-intl-is-its-own-vendor ()
  "The international site carries its own vendor, next to the official one.

Sharing the official vendor would fold both entries into one switcher slot
and hide one of them, so the two must stay separate vendors with their own
marks."
  (dolist (provider '(deepseek-intl deepseek-intl-anthropic))
    (let ((config (che-llm-get-provider-config provider)))
      (should config)
      (should (eq 'deepseek-intl (che-llm-provider-vendor provider)))
      (should (equal '("deepseek-flash" "deepseek-v4-pro")
                     (che-llm-provider-models provider)))))
  (should-not (eq (che-llm-provider-vendor 'deepseek)
                  (che-llm-provider-vendor 'deepseek-intl)))
  ;; Same two ids on both entries: the site is the difference, not the models.
  (should (equal (che-llm-provider-models 'deepseek)
                 (che-llm-provider-models 'deepseek-intl))))

(ert-deftest che-llm-enabled-providers-filter-registry ()
  "Test enabled provider filter gates access without removing registration."
  (let ((che-llm-enabled-providers '(kimi claude)))
    (should (che-llm-provider-enabled-p 'kimi))
    (should-not (che-llm-provider-enabled-p 'openai))
    (should (che-llm-get-provider 'kimi))
    (should-not (che-llm-get-provider 'openai))
    (should-error (che-llm--ensure-provider 'openai))
    (should (equal (che-llm-enabled-providers) '(claude kimi)))))
(ert-deftest che-llm-request-url-supports-provider-specific-endpoints ()
  "Test provider specific request URL logic."
  (should (string= (che-llm--request-url 'claude)
                   "https://api.anthropic.com/v1/messages"))
  (should (string= (che-llm--request-url 'gemini)
                   "https://generativelanguage.googleapis.com/v1/models/gemini-2.5-flash:generateContent"))
  (should (string= (che-llm--request-url 'gemini '(:stream t))
                   "https://generativelanguage.googleapis.com/v1/models/gemini-2.5-flash:streamGenerateContent?alt=sse")))
(ert-deftest che-llm-custom-auth-headers-support-non-bearer-providers ()
  "Test custom auth headers for Claude and Gemini."
  (let ((che-llm-claude-api-key "claude-key")
        (che-llm-gemini-api-key "gemini-key"))
    (should (equal (cdr (assoc "x-api-key" (che-llm--make-headers 'claude)))
                   "claude-key"))
    (should (equal (cdr (assoc "anthropic-version" (che-llm--make-headers 'claude)))
                   che-llm-claude-api-version))
    (should (equal (cdr (assoc "x-goog-api-key" (che-llm--make-headers 'gemini)))
                   "gemini-key"))
    (should-not (assoc "Authorization" (che-llm--make-headers 'gemini)))))
(ert-deftest che-llm-claude-builds-messages-api-request ()
  "Test Claude request builder maps system and chat messages correctly."
  (let* ((messages (list (make-che-message :role :system :content "System rule")
                         (make-che-message :role :user :content "Hello")
                         (make-che-message :role :assistant :content "Hi")))
         (request (che-llm-claude--build-request
                   'claude messages '(:stream t :max-tokens 8192))))
    (should (equal (plist-get request :model) "claude-sonnet-4-5"))
    (should (equal (plist-get request :system) "System rule"))
    (should (= (length (plist-get request :messages)) 2))
    (should (= (plist-get request :max_tokens) 8192))
    (should-not (plist-member request :temperature))
    (should (plist-get request :stream))))
(ert-deftest che-llm-claude-requires-explicit-output-budget ()
  "Test Claude requests fail instead of inventing an output budget."
  (should-error
   (che-llm-claude--build-request
    'claude
    (list (make-che-message :role :user :content "Hello"))
    nil)
   :type 'error))
(ert-deftest che-llm-claude-parses-text-blocks ()
  "Test Claude response parser concatenates text blocks."
  (let ((json-data '((content . [((type . "text") (text . "Hello"))
                                 ((type . "text") (text . " Claude"))]))))
    (should (string= (che-llm-claude--parse-response json-data)
                     "Hello Claude"))))
(ert-deftest che-llm-gemini-builds-generate-content-request ()
  "Test Gemini request builder maps messages and system instruction."
  (let* ((messages (list (make-che-message :role :system :content "You are precise")
                         (make-che-message :role :user :content "Hello")))
         (request (che-llm-gemini--build-request
                   messages '(:temperature 0.2 :max-tokens 8192))))
    (should (plist-get request :systemInstruction))
    (should (= (length (plist-get request :contents)) 1))
    (should (= (plist-get (plist-get request :generationConfig) :temperature) 0.2))
    (should (= (plist-get (plist-get request :generationConfig) :maxOutputTokens)
               8192))))
(ert-deftest che-llm-gemini-does-not-invent-generation-options ()
  "Test Gemini omits generation options that were not explicitly prepared."
  (let ((request
         (che-llm-gemini--build-request
          (list (make-che-message :role :user :content "Hello"))
          nil)))
    (should-not (plist-member request :generationConfig))))
(ert-deftest che-llm-gemini-parses-candidate-parts ()
  "Test Gemini response parser joins candidate text parts."
  (let ((json-data '((candidates . [((content . ((parts . [((text . "Hello"))
                                                            ((text . " Gemini"))]))))]))))
    (should (string= (che-llm-gemini--parse-response json-data)
                     "Hello Gemini"))))

(ert-deftest che-llm-claude-normalizes-ordered-generated-content ()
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
         (parts (che-llm-claude--parse-content-parts json-data)))
    (should (equal '(text image text file)
                   (mapcar #'che-content-provider-part-type parts)))
    (should (equal "beforeafter"
                   (che-content-provider-parts-text parts)))
    (should (equal "image bytes"
                   (che-content-provider-part-bytes (nth 1 parts))))
    (should (equal "report.pdf"
                   (che-content-provider-part-name (nth 3 parts))))))

(ert-deftest che-llm-claude-normalizes-stream-content-blocks ()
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
         (parts (append (che-llm-claude--parse-content-parts delta)
                        (che-llm-claude--parse-content-parts start))))
    (should (equal '(text image)
                   (mapcar #'che-content-provider-part-type parts)))
    (should (equal "hello" (che-content-provider-parts-text parts)))))

(ert-deftest che-llm-gemini-normalizes-inline-generated-content ()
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
         (mixed-parts (che-llm-gemini--parse-content-parts mixed))
         (binary-parts (che-llm-gemini--parse-content-parts binary-only)))
    (should (equal '(text image text)
                   (mapcar #'che-content-provider-part-type mixed-parts)))
    (should (equal "beforeafter"
                   (che-llm-gemini--parse-response mixed)))
    (should (equal '(file)
                   (mapcar #'che-content-provider-part-type binary-parts)))
    (should (equal "" (che-llm-gemini--parse-response binary-only)))
    (should (equal "generated-1.pdf"
                   (che-content-provider-part-name (car binary-parts))))))

(ert-deftest che-llm-gemini-refuses-undurable-output-uri ()
  "Gemini fileData output never becomes a session reference to a remote URI."
  (should-error
   (che-llm-gemini--parse-content-parts
    '((candidates
       . [((content
            . ((parts
                . [((fileData . ((mimeType . "image/png")
                                 (fileUri . "https://example.invalid/a"))))]))))])))
   :type 'error))
(provide 'test-che-llm-providers)
;;; test-che-llm-providers.el ends here
