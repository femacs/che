;;; test-chat-llm-request.el --- Canonical request envelope tests -*- lexical-binding: t -*-

;; Copyright (C) 2026 chat.el contributors

;;; Code:

(require 'ert)
(require 'cl-lib)
(require 'test-helper)
(require 'chat-llm)
(require 'chat-llm-request)

(defmacro test-chat-llm-request--with-registry (&rest body)
  "Evaluate BODY with a private provider registry."
  (declare (indent 0))
  `(let ((chat-llm-providers nil)
         (chat-llm-enabled-providers nil))
     ,@body))

(defun test-chat-llm-request--message ()
  "Return a small user message fixture."
  (list (make-chat-message :role :user :content "Hello 世界")))

(ert-deftest chat-llm-request-prepares-one-canonical-envelope ()
  "Request preparation freezes URL, headers, body bytes and identity."
  (test-chat-llm-request--with-registry
    (chat-llm-register-provider
     'fixture-envelope
     :name "Fixture"
     :protocol 'openai
     :auth-required nil
     :base-url "https://provider.example/v1"
     :model "fixture-model"
     :headers '(("Accept" . "application/json")))
    (let* ((envelope
            (chat-llm--prepare-request
             'fixture-envelope
             (test-chat-llm-request--message)
             '(:request-id "req-1" :timeout 11)))
           (headers (chat-llm-request-envelope-headers envelope)))
      (should (chat-llm-request-envelope-p envelope))
      (should (eq (chat-llm-request-envelope-provider envelope)
                  'fixture-envelope))
      (should (equal (chat-llm-request-envelope-model envelope)
                     "fixture-model"))
      (should (eq (chat-llm-request-envelope-protocol envelope)
                  'openai))
      (should (equal (chat-llm-request-envelope-method envelope) "POST"))
      (should (equal (chat-llm-request-envelope-url envelope)
                     "https://provider.example/v1/chat/completions"))
      (should (= (chat-llm-request-envelope-timeout envelope) 11))
      (should (equal (cdr (assoc "Content-Type" headers))
                     "application/json"))
      (should (equal (cdr (assoc "User-Agent" headers))
                     (format "chat.el/%s" chat-version)))
      (should (equal (cdr (assoc "Accept" headers))
                     "application/json"))
      (should-not (multibyte-string-p
                   (chat-llm-request-envelope-body-bytes envelope)))
      (should (string-match-p
               "\"model\":\"fixture-model\""
               (decode-coding-string
                (chat-llm-request-envelope-body-bytes envelope)
                'utf-8)))
      (should (equal (plist-get
                      (chat-llm-request-envelope-identity envelope)
                      :request-id)
                     "req-1")))))

(ert-deftest chat-llm-request-rejects-provider-reserved-header ()
  "Provider extra headers cannot override core or protocol-owned headers."
  (test-chat-llm-request--with-registry
    (chat-llm-register-provider
     'bad-header
     :protocol 'openai
     :auth-required nil
     :base-url "https://provider.example/v1"
     :model "model"
     :headers '(("user-agent" . "other-client")))
    (let ((failure
           (should-error
            (chat-llm--prepare-request
             'bad-header (test-chat-llm-request--message) nil))))
      (should (string-match-p
               "reserved request header"
               (error-message-string failure))))))

(ert-deftest chat-llm-request-rejects-header-injection ()
  "Header names and values are validated before transport starts."
  (test-chat-llm-request--with-registry
    (chat-llm-register-provider
     'bad-value
     :protocol 'openai
     :auth-required nil
     :base-url "https://provider.example/v1"
     :model "model"
     :headers '(("X-Test" . "ok\nInjected: yes")))
    (let ((failure
           (should-error
            (chat-llm--prepare-request
             'bad-value (test-chat-llm-request--message) nil))))
      (should (string-match-p
               "invalid request header"
               (error-message-string failure))))))

(ert-deftest chat-llm-request-high-level-async-dispatches-envelope ()
  "The async API prepares one envelope and passes it to dispatch."
  (test-chat-llm-request--with-registry
    (chat-llm-register-provider
     'async-envelope
     :protocol 'openai
     :base-url "https://async.example/v1"
     :api-key "secret"
     :model "model"
     :response-fn (lambda (_json) "ok"))
    (let (seen-envelope)
      (cl-letf (((symbol-function 'chat-llm--post-async-dispatch)
                 (lambda (envelope success _error)
                   (setq seen-envelope envelope)
                   (funcall success
                            "{\"choices\":[{\"message\":{\"content\":\"ignored\"}}]}"
                            200)
                   'handle)))
        (should
         (eq 'handle
             (chat-llm-request-async
              'async-envelope
              (test-chat-llm-request--message)
              #'ignore
              (lambda (err) (error "%s" err)))))
        (should (chat-llm-request-envelope-p seen-envelope))
        (should (equal (chat-llm-request-envelope-url seen-envelope)
                       "https://async.example/v1/chat/completions"))
        (should (equal (cdr (assoc "Authorization"
                                   (chat-llm-request-envelope-headers
                                    seen-envelope)))
                       "Bearer secret"))))))

(ert-deftest chat-llm-request-high-level-sync-dispatches-envelope ()
  "The synchronous API prepares one envelope and passes it to dispatch."
  (test-chat-llm-request--with-registry
    (chat-llm-register-provider
     'sync-envelope
     :protocol 'openai
     :base-url "https://sync.example/v1"
     :api-key "secret"
     :model "model"
     :response-fn (lambda (_json) "ok"))
    (let (seen-envelope)
      (cl-letf (((symbol-function 'chat-llm--post-sync-dispatch)
                 (lambda (envelope)
                   (setq seen-envelope envelope)
                   (cons "{\"choices\":[{\"message\":{\"content\":\"ignored\"}}]}"
                         200))))
        (let ((result
               (chat-llm-request
                'sync-envelope
                (test-chat-llm-request--message))))
          (should (equal (plist-get result :content) "ok"))
          (should (chat-llm-request-envelope-p seen-envelope))
          (should (equal (cdr (assoc "Authorization"
                                     (chat-llm-request-envelope-headers
                                      seen-envelope)))
                         "Bearer secret")))))))

(provide 'test-chat-llm-request)
;;; test-chat-llm-request.el ends here
