;;; test-chat-llm-provider-router.el --- Service router tests -*- lexical-binding: t -*-

;; Copyright (C) 2026 chat.el contributors

;;; Code:

(require 'ert)
(require 'test-helper)
(require 'chat-llm-provider-router)

(ert-deftest chat-llm-provider-router-zero-match-is-generic ()
  "A URL with no registered service match keeps the generic request path."
  (let ((chat-llm-provider-router--services nil))
    (chat-llm-provider-router-register-service
     'fixture
     (lambda (_context) nil)
     (lambda (_match _context) (error "policy should not run")))
    (should-not
     (chat-llm-provider-router-route
      '(:url "https://example.invalid/v1/chat/completions"
        :protocol openai)))))

(ert-deftest chat-llm-provider-router-applies-the-only-match ()
  "Exactly one service match may apply request policy."
  (let ((chat-llm-provider-router--services nil))
    (chat-llm-provider-router-register-service
     'fixture
     (lambda (context)
       (when (equal (plist-get context :url) "https://matched.invalid/v1")
         '(:service fixture)))
     (lambda (match context)
       (list :service (plist-get match :service)
             :protocol (plist-get context :protocol))))
    (should
     (equal
      (chat-llm-provider-router-route
       '(:url "https://matched.invalid/v1" :protocol openai))
      '(:service fixture :protocol openai)))))

(ert-deftest chat-llm-provider-router-rejects-multiple-matches ()
  "Ambiguous service ownership fails before transport starts."
  (let ((chat-llm-provider-router--services nil))
    (chat-llm-provider-router-register-service
     'first (lambda (_context) '(:service first)) #'ignore)
    (chat-llm-provider-router-register-service
     'second (lambda (_context) '(:service second)) #'ignore)
    (let ((failure
           (should-error
            (chat-llm-provider-router-route
             '(:url "https://ambiguous.invalid/v1" :protocol openai)))))
      (should (string-match-p "Multiple service clients"
                              (error-message-string failure))))))

(provide 'test-chat-llm-provider-router)
;;; test-chat-llm-provider-router.el ends here
