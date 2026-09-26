;;; test-che-llm-provider-router.el --- Service router tests -*- lexical-binding: t -*-

;; Copyright (C) 2026 che contributors

;;; Code:

(require 'ert)
(require 'test-helper)
(require 'che-llm-provider-router)

(ert-deftest che-llm-provider-router-zero-match-is-generic ()
  "A URL with no registered service match keeps the generic request path."
  (let ((che-llm-provider-router--services nil))
    (che-llm-provider-router-register-service
     'fixture
     (lambda (_context) nil)
     (lambda (_match _context) (error "policy should not run")))
    (should-not
     (che-llm-provider-router-route
      '(:url "https://example.invalid/v1/chat/completions"
        :protocol openai)))))

(ert-deftest che-llm-provider-router-applies-the-only-match ()
  "Exactly one service match may apply request policy."
  (let ((che-llm-provider-router--services nil))
    (che-llm-provider-router-register-service
     'fixture
     (lambda (context)
       (when (equal (plist-get context :url) "https://matched.invalid/v1")
         '(:service fixture)))
     (lambda (match context)
       (list :service (plist-get match :service)
             :protocol (plist-get context :protocol))))
    (should
     (equal
      (che-llm-provider-router-route
       '(:url "https://matched.invalid/v1" :protocol openai))
      '(:service fixture :protocol openai)))))

(ert-deftest che-llm-provider-router-rejects-multiple-matches ()
  "Ambiguous service ownership fails before transport starts."
  (let ((che-llm-provider-router--services nil))
    (che-llm-provider-router-register-service
     'first (lambda (_context) '(:service first)) #'ignore)
    (che-llm-provider-router-register-service
     'second (lambda (_context) '(:service second)) #'ignore)
    (let ((failure
           (should-error
            (che-llm-provider-router-route
             '(:url "https://ambiguous.invalid/v1" :protocol openai)))))
      (should (string-match-p "Multiple service clients"
                              (error-message-string failure))))))

(provide 'test-che-llm-provider-router)
;;; test-che-llm-provider-router.el ends here
