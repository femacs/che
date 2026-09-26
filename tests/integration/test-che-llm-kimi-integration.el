;;; test-che-llm-kimi-integration.el --- Kimi integration tests -*- lexical-binding: t -*-

(require 'ert)
(require 'cl-lib)
(require 'test-helper)
(require 'che-llm)

(defun test-che-kimi--has-api-key ()
  "Check if Kimi API key is available."
  (condition-case nil
      (che-llm--get-api-key 'kimi)
    (error nil)))

(ert-deftest che-llm-kimi-simple-request ()
  "Test making a simple request to Kimi API."
  (skip-unless (test-che-kimi--has-api-key))
  (let* ((messages (list (make-che-message
                          :role :user
                          :content "Say hello in one word")))
         (response (che-llm-request 'kimi messages '(:max-tokens 10))))
    (should (stringp response))
    (should (> (length response) 0))))

(ert-deftest che-llm-kimi-streaming-request ()
  "Test streaming request to Kimi API."
  (skip-unless (test-che-kimi--has-api-key))
  (let* ((messages (list (make-che-message
                          :role :user
                          :content "Count 1 2 3")))
         (chunks '()))
    (che-llm-stream 'kimi messages
                     (lambda (chunk)
                       (when chunk
                         (push chunk chunks))))
    (should (> (length chunks) 0))))

(provide 'test-che-llm-kimi-integration)
;;; test-che-llm-kimi-integration.el ends here
