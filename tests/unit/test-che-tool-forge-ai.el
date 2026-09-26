;;; test-che-tool-forge-ai.el --- Tests for AI tool generation -*- lexical-binding: t -*-

;; Copyright (C) 2026 che contributors

;; Author: che contributors
;; Keywords: tests

;; This file is not part of GNU Emacs.

;;; Commentary:

;; Unit tests for AI-assisted tool generation.

;;; Code:

(require 'ert)
(require 'cl-lib)
(require 'test-helper)
(require 'che-tool-forge-ai)
(require 'che-model-event)

(ert-deftest che-tool-forge-ai-extracts-tool-request-from-message ()
  "Test detecting tool creation intent in user message."
  (let ((msg "Create a tool that counts words in text"))
    (should (che-tool-forge-ai--tool-request-p msg))))

(ert-deftest che-tool-forge-ai-ignores-normal-messages ()
  "Test that normal chat does not trigger tool creation."
  (should-not (che-tool-forge-ai--tool-request-p "Hello, how are you?"))
  (should-not (che-tool-forge-ai--tool-request-p "What is the weather?")))

(ert-deftest che-tool-forge-ai-extracts-description ()
  "Test extracting description from tool request."
  (let ((msg "Create a tool that counts words in text"))
    (should (string-match-p "counts words" (che-tool-forge-ai--extract-description msg)))))

(ert-deftest che-tool-forge-ai-generates-id ()
  "Test ID generation from description."
  (let ((id1 (che-tool-forge-ai--generate-id "Count words in string"))
        (id2 (che-tool-forge-ai--generate-id "create a thing")))
    (should (symbolp id1))
    (should (symbolp id2))
    (should (string-match-p "count" (symbol-name id1)))))

(ert-deftest che-tool-forge-ai-prompt-includes-available-tools ()
  "Test that tool generation prompt includes existing tools."
  (che-test-with-temp-dir
   (let ((che-tool-forge-directory temp-dir))
     ;; Register a sample tool
     (che-test-register-tool
      (make-che-forged-tool
       :id 'existing-tool
       :name "Existing Tool"
       :language 'elisp
       :owner 'test :sensitivity 'project :effects '(read)
       :source-code "(lambda () t)"))
     ;; Check prompt includes it
     (let ((prompt (che-tool-forge-ai--build-prompt "Create new tool")))
       (should (string-match-p "existing-tool" prompt))))))

(ert-deftest che-tool-forge-ai-parses-che-llm-response-plist ()
  "Test parsing tool code from `che-llm-request' result plist."
  (let* ((response '(:content "```elisp\n(lambda (input) input)\n```"))
         (spec (che-tool-forge-ai--parse-response response "Echo input")))
    (should (eq (plist-get spec :language) 'elisp))
    (should (eq (plist-get spec :owner) 'tool-forge))
    (should (eq (plist-get spec :sensitivity) 'restricted))
    (should (equal (plist-get spec :effects)
                   '(read write execute outbound destructive)))
    (should (eq (plist-get spec :idempotency) 'non-idempotent))
    (should (string= (plist-get spec :source-code) "(lambda (input) input)"))))

(ert-deftest che-tool-forge-ai-create-asks-without-blocking ()
  "The tool request is asynchronous and registers in the reply callback."
  (che-test-with-temp-dir
   (let ((che-tool-forge-directory temp-dir)
         (che-tool-forge--registry (make-hash-table :test 'eq))
         (session (che-session-create "forge" 'kimi))
         requested started)
     (cl-letf (((symbol-function 'che-model-request-events)
                (lambda (provider _messages callback options)
                  (setq started t)
                  (should (eq (plist-get options :connection-session)
                              session))
                  (funcall callback
                           (che-model-event-make
                            'completed provider
                            (plist-get options :model)
                            "forge-request" 1
                            (list :result
                                  '(:content
                                    "```elisp\n(lambda (input) input)\n```"))))
                  'request-handle))
               ((symbol-function 'che-approval-request-tool-creation)
                (lambda (_description _spec) t)))
       (che-tool-forge-ai-create
        "Create a tool that echoes its input"
        (lambda (tool) (setq requested tool))
        (lambda (message) (setq requested (cons 'refused message)))
        session)
       (should started)
       (should (che-forged-tool-p requested))
       (should (eq requested
                   (che-tool-forge-get (che-forged-tool-id requested))))))))

(ert-deftest che-tool-forge-ai-create-needs-approval ()
  "A denied creation registers nothing and reports failure."
  (che-test-with-temp-dir
   (let ((che-tool-forge-directory temp-dir)
         (che-tool-forge--registry (make-hash-table :test 'eq))
         (session (che-session-create "forge-denied" 'kimi))
         failure)
     (cl-letf (((symbol-function 'che-model-request-events)
                (lambda (provider _messages callback options)
                  (should (eq (plist-get options :connection-session)
                              session))
                  (funcall callback
                           (che-model-event-make
                            'completed provider
                            (plist-get options :model)
                            "forge-denied" 1
                            (list :result
                                  '(:content "```elisp\n(lambda () t)\n```"))))
                  'request-handle))
               ((symbol-function 'che-approval-request-tool-creation)
                (lambda (_description _spec) nil)))
       (che-tool-forge-ai-create
        "Create a denied tool"
        (lambda (tool) (setq failure (cons 'created tool)))
        (lambda (message) (setq failure (cons 'refused message)))
        session)
       (should (eq (car failure) 'refused))
       (should (zerop (hash-table-count che-tool-forge--registry)))))))

(provide 'test-che-tool-forge-ai)
;;; test-che-tool-forge-ai.el ends here
