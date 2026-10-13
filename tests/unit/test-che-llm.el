;;; test-che-llm.el --- Tests for che-llm.el -*- lexical-binding: t -*-

;; Copyright (C) 2026 che contributors

;; Author: che contributors
;; Keywords: tests

;; This file is not part of GNU Emacs.

;;; Commentary:

;; Unit tests for che-llm.el LLM abstraction layer.

;;; Code:

(require 'ert)
(require 'cl-lib)
(require 'test-helper)
(require 'che-llm)
(require 'che-llm-kimi-code)
(require 'che-request-diagnostics)

;; ------------------------------------------------------------------
;; Provider Registration
;; ------------------------------------------------------------------

(ert-deftest che-llm-register-provider-adds-to-list ()
  "Test that providers can be registered."
  (che-llm-register-provider 'test-provider
                              :name "Test"
                              :base-url "https://test.example.com"
                              :protocol 'openai
                              :api-key-fn (lambda () "test-key"))
  (should (assoc 'test-provider che-llm-providers))
  (let ((config (cdr (assoc 'test-provider che-llm-providers))))
    (should (string= (plist-get config :name) "Test"))
    (should (string= (plist-get config :base-url) "https://test.example.com"))))

(ert-deftest che-llm-get-provider-returns-config ()
  "Test retrieving provider configuration."
  (che-llm-register-provider 'another-provider
                              :name "Another"
                              :protocol 'openai
                              :base-url "https://another.example.com")
  (let ((config (che-llm-get-provider 'another-provider)))
    (should config)
    (should (string= (plist-get config :name) "Another"))))

;; ------------------------------------------------------------------
;; API Key Handling
;; ------------------------------------------------------------------

(ert-deftest che-llm-api-key-from-function ()
  "Test API key retrieval from function."
  (che-llm-register-provider 'fn-key-provider
                              :protocol 'openai
                              :api-key-fn (lambda () "secret-key-from-fn"))
  (should (string= (che-llm--get-api-key 'fn-key-provider)
                   "secret-key-from-fn")))

(ert-deftest che-llm-api-key-from-string ()
  "Test API key retrieval from string."
  (che-llm-register-provider 'string-key-provider
                              :protocol 'openai
                              :api-key "secret-key-string")
  (should (string= (che-llm--get-api-key 'string-key-provider)
                   "secret-key-string")))

(ert-deftest che-llm-api-key-prefers-function ()
  "Test that api-key-fn takes precedence over api-key."
  (che-llm-register-provider 'mixed-provider
                              :protocol 'openai
                              :api-key "string-key"
                              :api-key-fn (lambda () "function-key"))
  (should (string= (che-llm--get-api-key 'mixed-provider)
                   "function-key")))

;; ------------------------------------------------------------------
;; Registered, enabled, configured
;; ------------------------------------------------------------------

(defmacro test-che-llm--with-own-registry (&rest body)
  "Evaluate BODY over a provider registry of its own.

The real one is global and every registration in this file adds to it
permanently, so a test about which providers exist has to bring its own."
  (declare (indent 0))
  `(let ((che-llm-providers nil)
         (che-llm-enabled-providers nil))
     ,@body))

(defun test-che-llm--envelope (&optional url headers body config timeout)
  "Return a small canonical request envelope for transport tests."
  (che-llm-request-build-envelope
   :provider 'fixture
   :model "model"
   :protocol 'openai
   :url (or url "https://example.com/v1/chat/completions")
   :headers (or headers (che-llm-request-canonical-headers nil nil))
   :body (or body "{}")
   :timeout (or timeout 5)
   :transport-policy config))

(ert-deftest che-llm-configured-is-narrower-than-registered ()
  "che registers every vendor it can speak to; a key says which are real.

Without this distinction the provider list offered to someone is a
catalogue of everything the package was built against."
  (test-che-llm--with-own-registry
    (che-llm-register-provider 'has-key :name "Has" :api-key "k")
    (che-llm-register-provider 'no-key :name "None")
    (should (equal '(has-key no-key)
                   (sort (che-llm-enabled-providers) #'string<)))
    (should (equal '(has-key) (che-llm-configured-providers)))
    (should (che-llm-provider-configured-p 'has-key))
    (should-not (che-llm-provider-configured-p 'no-key))
    (should-not (che-llm-provider-configured-p 'never-registered))))

(ert-deftest che-llm-configured-is-sensed-not-remembered ()
  "A key set halfway through a session counts from the next look."
  (test-che-llm--with-own-registry
    (let ((key nil))
      (che-llm-register-provider 'later :name "Later"
                                  :api-key-fn (lambda () key))
      (should-not (che-llm-configured-providers))
      (setq key "arrived")
      (should (equal '(later) (che-llm-configured-providers)))
      (setq key nil)
      (should-not (che-llm-configured-providers)))))

(ert-deftest che-llm-configured-still-honours-the-enabled-list ()
  "Disabling a provider outranks having a key for it."
  (test-che-llm--with-own-registry
    (che-llm-register-provider 'wanted :name "Wanted" :api-key "k")
    (che-llm-register-provider 'unwanted :name "Unwanted" :api-key "k")
    (let ((che-llm-enabled-providers '(wanted)))
      (should (equal '(wanted) (che-llm-configured-providers))))))

(ert-deftest che-llm-explicit-no-auth-provider-needs-a-concrete-model ()
  "No-auth is an explicit protocol fact, not a shortcut around configuration."
  (test-che-llm--with-own-registry
    (che-llm-register-provider
     'local-empty :name "Local Empty" :base-url "http://127.0.0.1:1/v1"
     :auth-required nil)
    (should-not (che-llm-provider-configured-p 'local-empty))
    (che-llm-register-provider
     'local-ready :name "Local Ready" :base-url "http://127.0.0.1:1/v1"
     :auth-required nil :model "local-model")
    (should (che-llm-provider-configured-p 'local-ready))
    (should (equal `(("Content-Type" . "application/json")
                     ("User-Agent" . ,(format "che/%s" che-version)))
                   (che-llm--make-headers 'local-ready)))))

(ert-deftest che-llm-a-key-lookup-that-fails-answers-no ()
  "This runs while drawing, so the error belongs to the request instead."
  (test-che-llm--with-own-registry
    (che-llm-register-provider 'broken :name "Broken"
                                :api-key-fn (lambda () (error "No keyring")))
    (should-not (che-llm-provider-configured-p 'broken))
    (should-not (che-llm-configured-providers))))

;; ------------------------------------------------------------------
;; Message Formatting
;; ------------------------------------------------------------------

(ert-deftest che-llm-format-messages-returns-list ()
  "Test that messages are formatted for API."
  (let ((messages (list (make-che-message :role :user :content "Hello")
                        (make-che-message :role :assistant :content "Hi"))))
    (let ((formatted (che-llm--format-messages messages)))
      (should (arrayp formatted))
      (should (= (length formatted) 2))
      (let ((first (aref formatted 0)))
        (should (listp first))
        (should (equal (cdr (assoc 'role first)) "user"))
        (should (equal (cdr (assoc 'content first)) "Hello"))))))

;; ------------------------------------------------------------------
;; Request Building
;; ------------------------------------------------------------------

(ert-deftest che-llm-build-request-includes-required-fields ()
  "Test request payload includes all required fields."
  (che-llm-register-provider 'build-test
                              :protocol 'openai
                              :model "test-model")
  (let* ((messages (list (make-che-message :role :user :content "Test")))
         (request (che-llm--build-request 'build-test messages nil)))
    (should (plistp request))
    (should (equal (plist-get request :model) "test-model"))
    (should (plist-get request :messages))
    (should (= (length (plist-get request :messages)) 1))))

(ert-deftest che-llm-build-request-uses-provider-request-hook ()
  "Test request builder hooks override the default payload shape."
  (che-llm-register-provider 'hook-test
                              :protocol 'openai
                              :model "ignored"
                              :request-fn (lambda (_messages _options)
                                            '((custom . t))))
  (should (equal (che-llm--build-request 'hook-test nil nil)
                 '((custom . t)))))

(ert-deftest che-llm-build-request-uses-provider-build-request-hook ()
  "Test `:build-request-fn' is also honored."
  (che-llm-register-provider 'build-hook-test
                              :protocol 'openai
                              :model "ignored"
                              :build-request-fn (lambda (_messages _options)
                                                  '((builder . t))))
  (should (equal (che-llm--build-request 'build-hook-test nil nil)
                 '((builder . t)))))

(ert-deftest che-llm-post-sync-rejects-a-missing-response-buffer ()
  "A transport miss is reported directly instead of reaching response logging."
  (cl-letf (((symbol-function 'url-retrieve-synchronously)
             (lambda (&rest _arguments) nil)))
    (let ((failure
           (should-error
            (che-llm--post-sync
             (test-che-llm--envelope
              "https://unavailable.example.com" nil "{}")))))
      (should
       (string-match-p
        "HTTP request returned no response"
        (error-message-string failure))))))

(ert-deftest che-llm-post-sync-rejects-a-missing-http-status ()
  "A malformed response cannot masquerade as an HTTP error with a nil code."
  (let ((response (generate-new-buffer " *che-invalid-http-response*")))
    (with-current-buffer response
      (insert "not an HTTP response\n\n{}"))
    (cl-letf (((symbol-function 'url-retrieve-synchronously)
               (lambda (&rest _arguments) response)))
      (let ((failure
             (should-error
              (che-llm--post-sync
               (test-che-llm--envelope
                "https://malformed.example.com" nil "{}")))))
        (should
         (string-match-p
          "Malformed HTTP response.*missing status code"
          (error-message-string failure)))
        (should-not (buffer-live-p response))))))

(ert-deftest che-llm-request-rejects-an-invalid-sync-response-contract ()
  "Synchronous provider adapters cannot return nil into logging or decoding."
  (test-che-llm--with-own-registry
    (che-llm-register-provider
     'invalid-sync :base-url "https://invalid.example.com"
     :api-key "token" :model "model" :protocol 'openai)
    (cl-letf (((symbol-function 'che-llm--post-sync)
               (lambda (&rest _arguments) nil)))
      (let ((failure
             (should-error
              (che-llm-request
               'invalid-sync
               (list (make-che-message :role :user :content "Hello"))))))
        (should
         (string-match-p
          "Invalid synchronous HTTP response contract"
          (error-message-string failure)))))))

(ert-deftest che-llm-request-async-calls-success-callback ()
  "Test async requests pass parsed response to the success callback."
  (let (captured-result)
    (che-llm-register-provider 'async-test
                                :base-url "https://async.example.com"
                                :api-key "token"
                                :protocol 'openai
                                :model "model"
                                :response-fn (lambda (_json-data) "async ok"))
    (cl-letf (((symbol-function 'che-llm--post-async)
               (lambda (_envelope success _error)
                 (funcall success "{\"choices\":[{\"message\":{\"content\":\"ignored\"}}]}" 200)
                 'fake-handle)))
      (let ((handle (che-llm-request-async
                     'async-test
                     (list (make-che-message :role :user :content "Hi"))
                     (lambda (result)
                       (setq captured-result result))
                     (lambda (_err)
                       (should nil)))))
        (should (eq handle 'fake-handle))
        (should (equal (plist-get captured-result :content) "async ok"))
        (should-not (plist-member captured-result :raw-request))
        (should-not (plist-member captured-result :raw-response))))))

(ert-deftest che-llm-request-async-calls-error-callback ()
  "Test async requests surface transport errors."
  (let (captured-error)
    (che-llm-register-provider 'async-error-test
                                :base-url "https://async.example.com"
                                :api-key "token"
                                :protocol 'openai
                                :model "model")
    (cl-letf (((symbol-function 'che-llm--post-async)
               (lambda (_envelope _success error)
                 (funcall error "network failed")
                 'fake-handle)))
      (che-llm-request-async
       'async-error-test
       (list (make-che-message :role :user :content "Hi"))
       (lambda (_result)
         (should nil))
       (lambda (err)
         (setq captured-error err)))
      (should (string= captured-error "network failed")))))

(ert-deftest che-llm-request-async-uses-configured-curl-transport ()
  "Test async requests honor provider specific curl transport."
  (let (captured-dispatch)
    (che-llm-register-provider 'async-curl-test
                                :base-url "https://async.example.com"
                                :api-key "token"
                                :protocol 'openai
                                :model "model"
                                :async-transport 'curl)
    (cl-letf (((symbol-function 'che-llm--post-async-curl)
               (lambda (_envelope success _error)
                 (setq captured-dispatch 'curl)
                 (funcall success "{\"choices\":[{\"message\":{\"content\":\"ok\"}}]}" 200)
                 'curl-handle))
              ((symbol-function 'che-llm--default-parse-response)
               (lambda (_json-data)
                 "ok")))
      (should (eq (che-llm-request-async
                   'async-curl-test
                   (list (make-che-message :role :user :content "Hi"))
                   (lambda (_result))
                   (lambda (_err)
                     (should nil)))
                  'curl-handle))
      (should (eq captured-dispatch 'curl)))))

(ert-deftest che-llm-curl-transport-keeps-secrets-and-body-out-of-argv ()
  "The OS process list must not expose authorization or request content."
  (let ((stand-in (start-process "che-curl-config-test" nil "true"))
        command sent-body config-file result-buffer)
    (unwind-protect
        (cl-letf (((symbol-function 'executable-find)
                   (lambda (_program) "/usr/bin/curl"))
                  ((symbol-function 'make-process)
                   (lambda (&rest args)
                     (setq command (plist-get args :command))
                     stand-in))
                  ((symbol-function 'process-send-string)
                   (lambda (_process value) (setq sent-body value)))
                  ((symbol-function 'process-send-eof) #'ignore))
          (setq result-buffer
                (che-llm--post-async-curl
                 (test-che-llm--envelope
                  "https://example.invalid/v1"
                  '(("Authorization" . "Bearer secret-token")
                    ("Content-Type" . "application/json"))
                  "{\"private\":\"request body\"}")
                 #'ignore #'ignore))
          (setq config-file (nth 2 command))
          (should (equal (append (seq-take command 2) (seq-drop command 3))
                         '("/usr/bin/curl" "--config"
                           "--data-binary" "@-")))
          (should-not (string-match-p "secret-token"
                                      (mapconcat #'identity command " ")))
          (should-not (string-match-p "request body"
                                      (mapconcat #'identity command " ")))
          (should (= (logand (file-modes config-file) #o777) #o600))
          (let ((config (with-temp-buffer
                          (insert-file-contents config-file)
                          (buffer-string))))
            (should (string-match-p "Bearer secret-token" config))
            (should-not (string-match-p "request body" config)))
          (should (string-match-p "request body" sent-body)))
      (when (and stand-in (process-live-p stand-in))
        (delete-process stand-in))
      (che-llm--delete-curl-config-file config-file)
      (when (buffer-live-p result-buffer)
        (kill-buffer result-buffer)))))

(ert-deftest che-llm-curl-config-cleanup-removes-private-file ()
  "Terminal and cancellation paths remove their private curl config."
  (let* ((file (che-llm--make-curl-config-file "silent\n"))
         (process (start-process "che-curl-cleanup-test" nil "true")))
    (unwind-protect
        (progn
          (process-put process 'che-curl-config-file file)
          (che-llm--cleanup-curl-config process)
          (should-not (file-exists-p file))
          (should-not (process-get process 'che-curl-config-file)))
      (when (process-live-p process)
        (delete-process process))
      (che-llm--delete-curl-config-file file))))

(ert-deftest che-llm-private-curl-config-enforces-frozen-proxy-and-timeouts ()
  "Curl consumes proxy and timeout facts without putting them in argv."
  (let* ((profile
          '(:proxy-mode explicit :proxy-scheme http
            :proxy-host "proxy.example" :proxy-port 8080
            :connect-timeout 7 :request-timeout 41))
         (config (list :connection-profile profile))
         private)
    (cl-letf (((symbol-function 'che-connection-profile-proxy-authorization)
               (lambda (_resolved) "Basic private-proxy-token")))
      (setq private
            (che-llm--curl-post-config
             "https://provider.example/v1/chat/completions"
             '(("Authorization" . "Bearer private-provider-token"))
             nil t config)))
    (should (string-match-p
             "proxy = \"http://proxy.example:8080\"" private))
    (should (string-match-p "connect-timeout = \"7\"" private))
    (should (string-match-p "max-time = \"41\"" private))
    (should (string-match-p "private-proxy-token" private))
    (should (string-match-p "private-provider-token" private))))

(ert-deftest che-llm-direct-async-request-clears-ambient-emacs-proxy ()
  "A direct frozen profile cannot inherit Emacs proxy configuration."
  (let ((url-proxy-services '(("https" . "ambient.example:3128")))
        observed)
    (cl-letf (((symbol-function 'url-retrieve)
               (lambda (&rest _args)
                 (setq observed url-proxy-services)
                 (generate-new-buffer " *che-llm-direct*"))))
      (let ((handle
             (che-llm--post-async
              (test-che-llm--envelope
               "https://provider.example" nil "{}"
               '(:connection-profile (:proxy-mode direct)))
              #'ignore #'ignore)))
        (unwind-protect
            (should-not observed)
          (when (buffer-live-p handle)
            (kill-buffer handle)))))))

(ert-deftest che-llm-inherited-proxy-selects-private-curl-dispatch ()
  "An active inherited proxy is handled by the private curl path."
  (let ((url-proxy-services '(("https" . "ambient.example:3128")))
        dispatched)
    (cl-letf (((symbol-function 'che-llm--post-async-curl)
               (lambda (&rest _args) (setq dispatched 'curl)))
              ((symbol-function 'che-llm--post-async)
               (lambda (&rest _args) (setq dispatched 'url))))
      (che-llm--post-async-dispatch
       (test-che-llm--envelope
        "https://provider.example" nil "{}"
        '(:connection-profile (:proxy-mode inherit)))
       #'ignore #'ignore)
      (should (eq dispatched 'curl)))))

(ert-deftest che-llm-frozen-profile-owns-the-effective-request-timeout ()
  "A stale caller timeout cannot override the frozen connection profile."
  (should
   (= 41
      (che-llm--request-timeout
       '(:connection-profile (:request-timeout 41))
       '(:timeout 5))))
  (should (= 5 (che-llm--request-timeout nil '(:timeout 5))))
  (should (= 60 (che-llm--request-timeout nil nil))))

(ert-deftest che-llm-post-async-installs-timeout-timer ()
  "Test async transport installs a timeout timer for request handles."
  (let (captured-timeout handle)
    (cl-letf (((symbol-function 'url-retrieve)
               (lambda (_url _callback _cbargs _silent _inhibit)
                 (setq handle (generate-new-buffer " *che-llm-timeout*"))
                 handle))
              ((symbol-function 'run-at-time)
               (lambda (secs _repeat function &rest args)
                 (setq captured-timeout secs)
                 (list :timer function args))))
      (setq handle
            (che-llm--post-async
             (test-che-llm--envelope
              "https://example.com" nil "{}" nil 7)
             (lambda (_body _status))
             (lambda (_err))))
      (should (bufferp handle))
      (should (= captured-timeout 7)))))

(ert-deftest che-llm-stream-falls-back-to-async-request ()
  "Test streaming API at least emits one content callback and a terminator."
  (let ((che-llm-providers che-llm-providers)
        chunks)
    (che-llm-register-provider 'stream-fallback-test
                                :base-url "https://async.example.com"
                                :api-key "token"
                                :protocol 'openai)
    (cl-letf (((symbol-function 'che-llm-request-async)
               (lambda (_provider _messages success _error &optional _options)
                 (funcall success
                          '(:content "stream-body"
                            :raw-request "{\"request\":true}"
                            :raw-response "{\"response\":true}"))
                 'stream-handle)))
      (should (eq (che-llm-stream
                   'stream-fallback-test
                   (list (make-che-message :role :user :content "Hi"))
                   (lambda (chunk)
                     (push chunk chunks)))
                  'stream-handle))
      (should (equal (nreverse chunks) '("stream-body" nil))))))

(ert-deftest che-llm-cancel-request-cancels-timeout-timer ()
  "Test cancelling a request also cancels its timeout timer."
  (let ((handle (generate-new-buffer " *che-llm-cancel*"))
        cancelled)
    (with-current-buffer handle
      (setq-local che-llm--timeout-timer 'fake-timer))
    (cl-letf (((symbol-function 'cancel-timer)
               (lambda (timer)
                 (setq cancelled timer))))
      (should (che-llm-cancel-request handle))
      (should (eq cancelled 'fake-timer)))))

(ert-deftest che-llm-request-async-records-request-diagnostics ()
  "Test async requests update diagnostics when a request id is provided."
  (let ((che-request-diagnostics--traces (make-hash-table :test 'equal))
        snapshot)
    (puthash "req-test"
             (make-che-request-trace
              :id "req-test"
              :mode 'chat
              :provider 'async-diag-test
              :model 'async-diag-test
              :phase 'created
              :started-at (current-time)
              :updated-at (current-time))
             che-request-diagnostics--traces)
    (che-llm-register-provider 'async-diag-test
                                :base-url "https://async.example.com"
                                :api-key "token"
                                :protocol 'openai
                                :model "model"
                                :response-fn (lambda (_json-data) "async ok"))
    (cl-letf (((symbol-function 'che-llm--post-async)
               (lambda (_envelope success _error)
                 (let ((handle (generate-new-buffer " *che-llm-diag*")))
                   (funcall success "{\"choices\":[{\"message\":{\"content\":\"ignored\"}}]}" 200)
                   handle))))
      (che-llm-request-async
       'async-diag-test
       (list (make-che-message :role :user :content "Hi"))
       (lambda (_result))
       (lambda (_err) (should nil))
       (list :request-id "req-test"))
      (setq snapshot (che-request-diagnostics-snapshot "req-test"))
      (should (equal (plist-get snapshot :phase) 'processing))
      (should (equal (plist-get snapshot :timeout) 60))
      (should (seq-some
               (lambda (event)
                 (string-match-p "Received HTTP 200"
                                 (or (plist-get event :summary) "")))
               (plist-get snapshot :events))))))

(ert-deftest che-llm-missing-http-status-is-a-descriptive-error ()
  "A missing status cannot turn a transport failure into a format exception."
  (dolist (status '(nil "200"))
    (let ((err (should-error
                (che-llm--decode-response nil "" status))))
      (should (string-match-p "status code" (error-message-string err)))
      (should-not (string-match-p "Format specifier" (error-message-string err)))))
  (with-temp-buffer
    (insert "not an HTTP status line\n\n{}")
    (let ((err (should-error (che-llm--parse-http-response-buffer))))
      (should (string-match-p "status code" (error-message-string err))))))

(ert-deftest che-llm-request-async-keeps-raw-data-in-opt-in-diagnostics-only ()
  "Async payloads are bounded raw diagnostics, never ordinary logs or events."
  (test-che-llm--with-own-registry
    (let* ((che-request-diagnostics--traces (make-hash-table :test 'equal))
           (che-request-diagnostics-raw-capture-enabled t)
           (log-file (make-temp-file "che-llm-raw-log"))
           (che-log-file log-file)
           (che-log-enabled t)
           (prompt-secret "private async prompt")
           (response-secret "private async response")
           (id (che-request-diagnostics-create 'chat 'raw-async "model")))
      (unwind-protect
          (progn
            (che-llm-register-provider
             'raw-async :base-url "https://async.example.com"
             :api-key "token"
             :protocol 'openai
             :model "model"
             :response-fn (lambda (_json-data) response-secret))
            (cl-letf (((symbol-function 'che-llm--post-async)
                       (lambda (_envelope success _error)
                         (funcall success
                                  (format "{\"content\":\"%s\"}"
                                          response-secret)
                                  200)
                         'fake-handle)))
              (che-llm-request-async
               'raw-async
               (list (make-che-message :role :user :content prompt-secret))
               #'ignore
               (lambda (_error) (should nil))
               (list :request-id id)))
            (let* ((raw (che-request-diagnostics-raw-snapshot id))
                   (ordinary (prin1-to-string
                              (che-request-diagnostics-snapshot id)))
                   (logged (with-temp-buffer
                             (insert-file-contents log-file)
                             (buffer-string))))
              (should (= 2 (length (plist-get raw :events))))
              (should (string-match-p prompt-secret
                                      (plist-get (car (plist-get raw :events))
                                                 :data)))
              (should (string-match-p response-secret
                                      (plist-get (cadr (plist-get raw :events))
                                                 :data)))
              (should-not (string-match-p prompt-secret ordinary))
              (should-not (string-match-p response-secret ordinary))
              (should-not (string-match-p prompt-secret logged))
              (should-not (string-match-p response-secret logged))))
        (delete-file log-file)))))

(ert-deftest che-llm-request-keeps-sync-raw-data-out-of-the-log ()
  "Synchronous raw exchange uses the same private bounded capture path."
  (test-che-llm--with-own-registry
    (let* ((che-request-diagnostics--traces (make-hash-table :test 'equal))
           (che-request-diagnostics-raw-capture-enabled t)
           (log-file (make-temp-file "che-llm-sync-raw-log"))
           (che-log-file log-file)
           (che-log-enabled t)
           (prompt-secret "private sync prompt")
           (response-secret "private sync response")
           (id (che-request-diagnostics-create 'chat 'raw-sync "model")))
      (unwind-protect
          (progn
            (che-llm-register-provider
             'raw-sync :base-url "https://sync.example.com"
             :api-key "token"
             :protocol 'openai
             :model "model"
             :response-fn (lambda (_json-data) response-secret))
            (cl-letf (((symbol-function 'che-llm--post-sync)
                       (lambda (&rest _arguments)
                         (cons (format "{\"content\":\"%s\"}"
                                       response-secret)
                               200))))
              (che-llm-request
               'raw-sync
               (list (make-che-message :role :user :content prompt-secret))
               (list :request-id id)))
            (let* ((raw (che-request-diagnostics-raw-snapshot id))
                   (logged (with-temp-buffer
                             (insert-file-contents log-file)
                             (buffer-string))))
              (should (= 2 (length (plist-get raw :events))))
              (should-not (string-match-p prompt-secret logged))
              (should-not (string-match-p response-secret logged))))
        (delete-file log-file)))))

(ert-deftest che-llm-extracts-finish-reason ()
  "Test finish_reason extraction from OpenAI style responses."
  (should (string= (che-llm--extract-finish-reason
                    '((choices . [((message . ((content . "x")))
                                  (finish_reason . "length"))])))
                   "length"))
  (should-not (che-llm--extract-finish-reason '((choices . []))))
  (should-not (che-llm--extract-finish-reason nil)))

(ert-deftest che-llm-extracts-anthropic-stop-reason ()
  "Test stop_reason extraction from Anthropic style responses."
  (should (string= (che-llm--extract-finish-reason
                    '((stop_reason . "max_tokens")))
                   "length"))
  (should (string= (che-llm--extract-finish-reason
                    '((stop_reason . "end_turn")))
                   "end_turn")))

(ert-deftest che-llm-kimi-code-anthropic-uses-anthropic-protocol ()
  "Test the Kimi Code anthropic provider uses the Messages API shape."
  (should (string= (che-llm--request-url 'kimi-code-anthropic)
                   "https://api.kimi.com/coding/v1/messages"))
  (let ((che-llm-kimi-code-api-key "kimi-key"))
    (should (equal (cdr (assoc "x-api-key"
                               (che-llm--make-headers 'kimi-code-anthropic)))
                   "kimi-key"))
    (should (cdr (assoc "anthropic-version"
                        (che-llm--make-headers 'kimi-code-anthropic)))))
  (let* ((messages (list (make-che-message :role :system :content "Rule")
                         (make-che-message :role :user :content "Hello")))
         (request (che-llm-claude--build-request
                   'kimi-code-anthropic messages nil)))
    (should (equal (plist-get request :model) "k3-256k"))
    (should (equal (plist-get request :system) "Rule"))))

(ert-deftest che-llm-kimi-code-builder-does-not-hide-temperature-drift ()
  "The low-level builder defaults to 1 but never overwrites an explicit value.

The model capability preflight owns rejecting any explicit value other than
the endpoint's exact fixed value."
  (let* ((messages (list (make-che-message :role :user :content "Hello")))
         (default (che-llm-kimi-code--build-request messages nil))
         (prepared (che-llm-kimi-code--build-request
                    messages '(:temperature 1)))
         (conflicting (che-llm-kimi-code--build-request
                       messages '(:temperature 0.7))))
    (should (equal (alist-get 'temperature default) 1))
    (should (equal (alist-get 'temperature prepared) 1))
    (should (equal (alist-get 'temperature conflicting) 0.7))))

(ert-deftest che-llm-kimi-code-stream-requests-usage ()
  "Live streamed evaluations ask the endpoint for trusted token counts."
  (let* ((messages (list (make-che-message :role :user :content "Hello")))
         (request (che-llm-kimi-code--build-request
                   messages '(:stream t)))
         (options (alist-get 'stream_options request)))
    (should (eq t (alist-get 'stream request)))
    (should (eq t (alist-get 'include_usage options)))))

(ert-deftest che-llm-kimi-code-sends-the-prepared-reasoning-effort ()
  "The exact Kimi effort survives capability preflight and serialization."
  (let* ((prepared
          (che-model-capabilities-prepare-options
           'kimi-code "k3-256k" '(:model "k3-256k")))
         (request
          (che-llm-kimi-code--build-request
           (list (make-che-message :role :user :content "Hello"))
           prepared)))
    (should (eq 'high (alist-get 'reasoning_effort request)))
    (should (= 262144 (plist-get prepared :context-window)))))

(ert-deftest che-llm-deepseek-sends-thinking-and-reasoning-effort ()
  "DeepSeek receives its official thinking and effort request fields."
  (let* ((prepared
          (che-model-capabilities-prepare-options
           'deepseek "deepseek-flash"
           '(:model "deepseek-flash" :thinking enabled)))
         (request
          (che-llm-build-openai-compatible-request
           'deepseek
           (list (make-che-message :role :user :content "Hello"))
           prepared)))
    (should (eq 'high (plist-get request :reasoning_effort)))
    (should (equal '(:type enabled) (plist-get request :thinking)))))

(ert-deftest che-llm-gemini-sends-the-prepared-thinking-level ()
  "Gemini receives high in its provider-specific thinking configuration."
  (let* ((prepared
          (che-model-capabilities-prepare-options
           'gemini "gemini-2.5-flash"
           '(:model "gemini-2.5-flash")))
         (request
          (che-llm-gemini--build-request
           (list (make-che-message :role :user :content "Hello"))
           prepared))
         (generation (plist-get request :generationConfig))
         (thinking (plist-get generation :thinkingConfig)))
    (should (eq 'high (plist-get thinking :thinkingLevel)))
    (should (= 262144 (plist-get prepared :context-window)))))

(ert-deftest che-llm-format-messages-keeps-tool-role ()
  "Test convertToLlm emits tool_call_id for :tool messages."
  (let* ((messages (list
                    (make-che-message :role :user :content "hi")
                    (make-che-message
                     :role :assistant
                     :content ""
                     :tool-calls '((:id "call-1" :name "demo-tool"
                                   :arguments (("input" . "x")))))
                    (make-che-message
                     :role :tool
                     :content "echo:x"
                     :metadata '(:tool-call-id "call-1"))))
         (formatted (che-llm--format-messages messages)))
    (should (= (length formatted) 3))
    (let ((assistant (aref formatted 1))
          (tool (aref formatted 2)))
      (should (equal (cdr (assoc 'role assistant)) "assistant"))
      (should (assoc 'tool_calls assistant))
      (should (equal (cdr (assoc 'role tool)) "tool"))
      (should (equal (cdr (assoc 'tool_call_id tool)) "call-1")))))

(ert-deftest che-llm-format-messages-replays-reasoning-for-tool-call ()
  "The tool-call replay mode includes only tool-call continuations."
  (let* ((assistant
          (make-che-message
           :role :assistant
           :content ""
           :metadata '(:reasoning "inspect before editing")
           :tool-calls '((:id "call-1" :name "demo-tool"
                          :arguments (("input" . "x"))))))
         (without-replay (aref (che-llm--format-messages
                                (list assistant)) 0))
         (with-replay (aref (che-llm--format-messages
                             (list assistant) 'tool-calls) 0)))
    (should-not (assoc 'reasoning_content without-replay))
    (should (equal (cdr (assoc 'reasoning_content with-replay))
                   "inspect before editing"))))

(ert-deftest che-llm-format-messages-replays-plain-reasoning-when-required ()
  "The all-assistant mode preserves a plain assistant continuation."
  (let* ((assistant
          (make-che-message :role :assistant
                             :content "done"
                             :metadata '(:reasoning "private work")))
         (formatted (aref (che-llm--format-messages
                           (list assistant) 'all-assistant) 0)))
    (should (equal (cdr (assoc 'reasoning_content formatted))
                   "private work"))))

(ert-deftest che-llm-all-assistant-replay-keeps-empty-field-present ()
  "Required continuation presence is distinct from nonempty reasoning."
  (let* ((assistant
          (make-che-message :role :assistant :content "done"))
         (formatted (aref (che-llm--format-messages
                           (list assistant) 'all-assistant) 0)))
    (should (assoc 'reasoning_content formatted))
    (should (equal (cdr (assoc 'reasoning_content formatted)) ""))))

(ert-deftest che-llm-tool-call-mode-omits-plain-reasoning ()
  "The narrower continuation mode does not add plain-step reasoning."
  (let* ((assistant
          (make-che-message :role :assistant
                             :content "done"
                             :metadata '(:reasoning "private work")))
         (formatted (aref (che-llm--format-messages
                           (list assistant) 'tool-calls) 0)))
    (should-not (assoc 'reasoning_content formatted))))

(ert-deftest che-llm-openai-request-replays-reasoning-by-capability ()
  "An explicitly reasoning model carries its tool-call thought forward."
  (che-llm-register-openai-compatible-provider
   'reasoning-wire-test "Reasoning Wire" "https://example.invalid/v1" "r1"
   :capabilities '(:stream t :tools t :reasoning t
                   :reasoning-replay tool-calls))
  (let* ((assistant
          (make-che-message
           :role :assistant :content ""
           :metadata '(:reasoning "retain this continuation")
           :tool-calls '((:id "call-1" :name "demo-tool"
                          :arguments nil))))
         (request (che-llm--build-request
                   'reasoning-wire-test (list assistant) nil))
         (wire-message (aref (plist-get request :messages) 0)))
    (should (equal (cdr (assoc 'reasoning_content wire-message))
                   "retain this continuation"))))

(ert-deftest che-llm-deepseek-replays-plain-assistant-reasoning ()
  "DeepSeek's next request preserves reasoning from a prose Plan step."
  (let* ((assistant
          (make-che-message
           :role :assistant :content "The work is ready to finalize."
           :metadata '(:reasoning "verify the open plan before closing")))
         (request (che-llm--build-request
                   'deepseek (list assistant)
                   '(:model "deepseek-flash")))
         (wire-message (aref (plist-get request :messages) 0)))
    (should (equal (cdr (assoc 'reasoning_content wire-message))
                   "verify the open plan before closing"))))

(ert-deftest che-llm-kimi-256k-replays-plain-assistant-reasoning ()
  "Kimi k3-256k uses the same complete continuation contract."
  (let* ((assistant
          (make-che-message
           :role :assistant :content "The work is ready to finalize."
           :metadata '(:reasoning "verify the open plan before closing")))
         (request (che-llm-kimi-code--build-request
                   (list assistant) '(:model "k3-256k")))
         (wire-message (aref (alist-get 'messages request) 0)))
    (should (equal (cdr (assoc 'reasoning_content wire-message))
                   "verify the open plan before closing"))))

(ert-deftest che-llm-openai-request-omits-reasoning-when-unknown ()
  "An unknown capability never authorizes a provider-specific field."
  (che-llm-register-openai-compatible-provider
   'unknown-wire-test "Unknown Wire" "https://example.invalid/v1" "u1")
  (let* ((assistant
          (make-che-message
           :role :assistant :content ""
           :metadata '(:reasoning "do not send")
           :tool-calls '((:id "call-1" :name "demo-tool"
                          :arguments nil))))
         (request (che-llm--build-request
                   'unknown-wire-test (list assistant) nil))
         (wire-message (aref (plist-get request :messages) 0)))
    (should-not (assoc 'reasoning_content wire-message))))

(defun test-che-llm--unpaired-tool-ids (messages)
  "Return the tool_call_ids in MESSAGES that no assistant turn offered.

This is the check the provider performs on a request, so it is the check
worth making here: walk the payload in order, collect the ids each
assistant advertises, and report any `tool_call_id' that arrives without
one."
  (let ((offered nil)
        (unpaired nil))
    (dotimes (index (length messages))
      (let* ((entry (aref messages index))
             (role (cdr (assoc 'role entry))))
        (cond
         ((equal role "assistant")
          (dolist (call (append (cdr (assoc 'tool_calls entry)) nil))
            (push (cdr (assoc 'id call)) offered)))
         ((equal role "tool")
          (let ((id (cdr (assoc 'tool_call_id entry))))
            (unless (member id offered)
              (push id unpaired)))))))
    (nreverse unpaired)))

(defun test-che-llm--offered-tool-ids (messages)
  "Return every id the assistant turns in MESSAGES advertise."
  (let (ids)
    (dotimes (index (length messages))
      (let ((entry (aref messages index)))
        (when (equal (cdr (assoc 'role entry)) "assistant")
          (dolist (call (append (cdr (assoc 'tool_calls entry)) nil))
            (push (cdr (assoc 'id call)) ids)))))
    (nreverse ids)))

(ert-deftest che-llm-rejects-tool-call-without-id ()
  "The internal call contract requires an id before serialization."
  (let ((messages
         (list (make-che-message
                :id "a1" :role :assistant :content ""
                :tool-calls '((:name "files_read" :arguments nil))))))
    (should-error (che-llm--format-messages messages)
                  :type 'error)))

(ert-deftest che-llm-rejects-tool-message-without-call-id ()
  "A result cannot guess which call it answers."
  (let ((messages
         (list (make-che-message
                :id "tool-1" :role :tool :content "done"))))
    (should-error (che-llm--format-messages messages)
                  :type 'error)))

(ert-deftest che-llm-claude-rejects-tool-message-without-call-id ()
  "Claude serialization uses the same exact tool-result contract."
  (let ((message (make-che-message
                  :id "tool-1" :role :tool :content "done")))
    (should-error (che-llm-claude--content-for message)
                  :type 'error)))

(ert-deftest che-llm-calling-one-tool-twice-keeps-exact-ids ()
  "Repeated calls and their result messages retain exact pairing."
  (let* ((messages
          (list (make-che-message
                 :id "a1"
                 :role :assistant
                 :content ""
                 :tool-calls '((:id "call-a" :name "files_read_lines"
                                :arguments (("start_line" . 1)))
                               (:id "call-b" :name "files_read_lines"
                                :arguments (("start_line" . 301)))
                               (:id "call-c" :name "files_read_lines"
                                :arguments (("start_line" . 601)))))
                (make-che-message
                 :id "tool-a" :role :tool :content "part one"
                 :metadata '(:tool-call-id "call-a"))
                (make-che-message
                 :id "tool-b" :role :tool :content "part two"
                 :metadata '(:tool-call-id "call-b"))
                (make-che-message
                 :id "tool-c" :role :tool :content "part three"
                 :metadata '(:tool-call-id "call-c"))))
         (formatted (che-llm--format-messages messages))
         (offered (test-che-llm--offered-tool-ids formatted)))
    (should (equal offered '("call-a" "call-b" "call-c")))
    (should-not (test-che-llm--unpaired-tool-ids formatted))))

(ert-deftest che-llm-a-provider-id-is-never-replaced ()
  "The current transcript carries the provider id on both messages."
  (let* ((messages
          (list (make-che-message
                 :id "a1" :role :assistant :content ""
                 :tool-calls '((:id "call_abc123" :name "demo" :arguments nil)))
                (make-che-message
                 :id "tool-1" :role :tool :content "done"
                 :metadata '(:tool-call-id "call_abc123"))))
         (formatted (che-llm--format-messages messages)))
    (should (equal (test-che-llm--offered-tool-ids formatted)
                   '("call_abc123")))
    (should (equal (cdr (assoc 'tool_call_id (aref formatted 1)))
                   "call_abc123"))))

(ert-deftest che-llm-a-minted-id-is-not-the-tool-name ()
  "Two calls to one tool have to be told apart."
  (let ((first (che-llm-new-tool-call-id "files_read"))
        (second (che-llm-new-tool-call-id "files_read")))
    (should-not (equal first second))
    (should-not (equal first "files_read"))))

(ert-deftest che-llm-extracts-openai-tool-calls ()
  "Test native OpenAI tool_calls decode into plists."
  (let ((calls (che-llm--extract-tool-calls
                '((choices . [((message . ((content . :json-null)
                                           (tool_calls . [((id . "call-1")
                                                           (function . ((name . "demo-tool")
                                                                        (arguments . "{\"input\":\"hi\"}"))))])))
                               (finish_reason . "tool_calls"))]))))
        (reason (che-llm--extract-finish-reason
                 '((choices . [((finish_reason . "tool_calls"))])))))
    (should (= (length calls) 1))
    (should (string= (plist-get (car calls) :id) "call-1"))
    (should (string= (plist-get (car calls) :name) "demo-tool"))
    (should (equal (plist-get (car calls) :arguments) '(("input" . "hi"))))
    (should (string= reason "tool_calls"))))

(ert-deftest che-llm-parses-null-content-as-empty-string ()
  "Test tool-only responses with null content do not error."
  (should (string= (che-llm--default-parse-response
                    '((choices . [((message . ((content . :json-null)
                                               (tool_calls . []))))])))
                   "")))

(ert-deftest che-llm-decodes-openai-generated-content-parts ()
  "OpenAI-compatible multipart output retains text and embedded artifacts."
  (let* ((encoded (base64-encode-string "image bytes" t))
         (raw
          (format
           "{\"choices\":[{\"message\":{\"content\":[{\"type\":\"text\",\"text\":\"before\"},{\"type\":\"image_url\",\"name\":\"chart.png\",\"image_url\":{\"url\":\"data:image/png;base64,%s\"}},{\"type\":\"output_text\",\"text\":\"after\"}]}}]}"
           encoded))
         (result
          (che-llm--decode-response
           '(:response-fn che-llm-parse-openai-compatible-response
             :content-parts-fn
             che-llm-parse-openai-compatible-content-parts)
           raw 200))
         (parts (plist-get result :provider-parts)))
    (should (equal "beforeafter" (plist-get result :content)))
    (should (equal '(text image text)
                   (mapcar #'che-content-provider-part-type parts)))
    (should (equal "chart.png"
                   (che-content-provider-part-name (nth 1 parts))))
    (should (equal "image bytes"
                   (che-content-provider-part-bytes (nth 1 parts))))))

(ert-deftest che-llm-refuses-openai-remote-output-artifacts ()
  "Remote provider URLs are not mistaken for durable generated files."
  (should-error
   (che-llm-parse-openai-compatible-content-parts
    '((choices
       . [((message
            . ((content
                . [((type . "image_url")
                    (image_url
                     . ((url . "https://example.invalid/chart.png"))))]))))])))
   :type 'error))

(ert-deftest che-llm-openai-compatible-request-includes-tools ()
  "Test OpenAI compatible requests advertise provider tools."
  (che-llm-register-provider 'tools-test
                              :protocol 'openai
                              :model "test-model"
                              :request-fn (lambda (messages options)
                                            (che-llm-build-openai-compatible-request
                                             'tools-test messages options)))
  (let* ((tools [((type . "function")
                  (function . ((name . "demo-tool")
                               (description . "Echo")
                               (parameters . ((type . "object"))))))])
         (request (che-llm--build-request
                   'tools-test
                   (list (make-che-message :role :user :content "Hi"))
                   (list :tools tools))))
    (should (equal (plist-get request :tool_choice) "auto"))
    (should (equal (plist-get request :tools) tools))))

(ert-deftest che-llm-openai-compatible-request-uses-only-effective-tuning ()
  "The wire payload contains exact prepared tuning and no hidden temperature."
  (che-llm-register-provider
   'tuning-test :model "test-model" :protocol 'openai)
  (let* ((messages
          (list (make-che-message :role :user :content "Hi")))
         (plain
          (che-llm-build-openai-compatible-request
           'tuning-test messages '(:max-tokens 20)))
         (tuned
          (che-llm-build-openai-compatible-request
           'tuning-test messages
           '(:temperature 0.2 :top-p 0.8 :presence-penalty 0.1
             :frequency-penalty 0.3 :reasoning-effort high))))
    (should-not (plist-member plain :temperature))
    (should (= 0.2 (plist-get tuned :temperature)))
    (should (= 0.8 (plist-get tuned :top_p)))
    (should (= 0.1 (plist-get tuned :presence_penalty)))
    (should (= 0.3 (plist-get tuned :frequency_penalty)))
    (should (eq 'high (plist-get tuned :reasoning_effort)))))

;; ------------------------------------------------------------------
;; Vendor, protocol, models
;; ------------------------------------------------------------------

(ert-deftest che-llm-a-provider-is-its-own-vendor-unless-told-otherwise ()
  "So that the fifteen registrations with no variant need no new field."
  (test-che-llm--with-own-registry
    (che-llm-register-provider 'lonely :name "Lonely" :model "m")
    (should (eq 'lonely (che-llm-provider-vendor 'lonely)))))

(ert-deftest che-llm-a-provider-lists-its-default-model-if-nothing-else ()
  "The honest extent of what was written down, not a claim about the vendor."
  (test-che-llm--with-own-registry
    (che-llm-register-provider 'terse :name "Terse" :model "only-one")
    (should (equal '("only-one") (che-llm-provider-models 'terse)))))

(ert-deftest che-llm-a-listed-provider-offers-what-it-lists ()
  (test-che-llm--with-own-registry
    (che-llm-register-provider 'many :name "Many" :model "a"
                                :models '("a" "b" "c"))
    (should (equal '("a" "b" "c") (che-llm-provider-models 'many)))))

(ert-deftest che-llm-the-factories-say-which-protocol-they-speak ()
  "Injected by whoever registered it, so no registration has to remember."
  (test-che-llm--with-own-registry
    (che-llm-register-openai-compatible-provider
     'oai "OAI" "https://example.invalid/v1" "m")
    (che-llm-register-anthropic-compatible-provider
     'ant "Ant" "https://example.invalid" "m")
    (should (eq 'openai (che-llm-provider-protocol 'oai)))
    (should (eq 'anthropic (che-llm-provider-protocol 'ant)))))

(ert-deftest che-llm-a-provider-registered-directly-requires-a-protocol ()
  "A direct registration cannot silently acquire a wire protocol."
  (test-che-llm--with-own-registry
    (che-llm-register-provider 'direct :name "Direct" :model "m")
    (should-error (che-llm-provider-protocol 'direct))))

(ert-deftest che-llm-one-vendor-over-two-protocols-is-one-vendor ()
  "The reason vendor exists: two registrations, one company.

Listed separately they read as two companies, which is what made a
two-vendor configuration look like four."
  (test-che-llm--with-own-registry
    (che-llm-register-openai-compatible-provider
     'acme "Acme" "https://example.invalid/v1" "m"
     :vendor 'acme :api-key "k")
    (che-llm-register-anthropic-compatible-provider
     'acme-anthropic "Acme (Anthropic)" "https://example.invalid" "m"
     :vendor 'acme :api-key "k")
    (should (equal '(acme) (che-llm-configured-vendors)))
    (should (= 2 (length (che-llm-vendor-providers 'acme))))
    ;; And the OpenAI-shaped one is the way in, because that is the path
    ;; the rest of che is exercised against.
    (should (eq 'acme (che-llm-vendor-primary-provider 'acme)))))

(ert-deftest che-llm-a-vendor-with-only-one-protocol-uses-it ()
  "Even when that protocol is the Anthropic one."
  (test-che-llm--with-own-registry
    (che-llm-register-anthropic-compatible-provider
     'solo "Solo" "https://example.invalid" "m" :api-key "k")
    (should (eq 'solo (che-llm-vendor-primary-provider 'solo)))))

(ert-deftest che-llm-an-unconfigured-vendor-is-not-a-vendor-to-offer ()
  "Same rule as providers: no key, no appearance in the list to offer.

Belonging is still answered, though -- a session already sitting on a
keyless provider has to be able to see where it is."
  (test-che-llm--with-own-registry
    (che-llm-register-provider
     'keyed :name "Keyed" :protocol 'openai :model "m" :api-key "k")
    (che-llm-register-provider
     'bare :name "Bare" :protocol 'openai :model "m")
    (should (equal '(keyed) (che-llm-configured-vendors)))
    (should (eq 'bare (che-llm-vendor-primary-provider 'bare)))))

(ert-deftest che-llm-the-two-real-vendors-list-their-real-models ()
  "Verified against each vendor's own /models, not transcribed from prose.

The registration used to name one model, snapshotted at load time, which
is why choosing another meant reaching into the registry by hand."
  (should (equal '("k3" "k3-256k" "kimi-for-coding" "kimi-for-coding-highspeed")
                 (che-llm-provider-models 'kimi-code)))
  (should (equal '("deepseek-flash"
                   "deepseek-v4-pro")
                 (che-llm-provider-models 'deepseek)))
  ;; Both protocols of a vendor serve the same models.
  (should (equal (che-llm-provider-models 'kimi-code)
                 (che-llm-provider-models 'kimi-code-anthropic)))
  (should (equal (che-llm-provider-models 'deepseek)
                 (che-llm-provider-models 'deepseek-anthropic))))

(ert-deftest che-llm-a-registration-names-a-current-model-not-an-alias ()
  "The registration uses a current public model id, not a routed alias."
  (let ((model (plist-get (che-llm-get-provider-config 'deepseek) :model)))
    (should (member model (che-llm-provider-models 'deepseek)))
    (should (equal model "deepseek-flash"))
    (should-not (equal model "deepseek-chat"))))

(ert-deftest che-llm-building-a-request-does-not-log-the-request ()
  "Every request printed its whole payload into the log with `%S'.

That cost a second formatting pass, a quarter of a megabyte of `prin1'
output and an append to a log already past a hundred megabytes, all on
the keystroke path, for a line whose content is in the session file
anyway.  What a reader of the log needs is the shape."
  (let ((log-file (make-temp-file "che-llm-log")))
    (unwind-protect
        (let* ((che-log-file log-file)
               (che-log-enabled t)
               (secret "an unmistakable sentence of user content")
               (messages
                (list (make-che-message :id "s" :role :system
                                         :content "be brief")
                      (make-che-message :id "u" :role :user
                                         :content secret))))
          (che-llm--build-request 'deepseek messages '(:stream t))
          (let ((logged (with-temp-buffer
                          (insert-file-contents log-file)
                          (buffer-string))))
            (should (string-match-p "\\[BUILD-REQUEST\\]" logged))
            (should-not (string-match-p (regexp-quote secret) logged))
            ;; The shape, which is what makes a log line worth reading.
            (should (string-match-p "2 messages" logged))
            (should (string-match-p "system:1" logged))
            (should (string-match-p "user:1" logged))))
      (delete-file log-file))))

(ert-deftest che-llm-a-large-non-ascii-body-stays-unibyte ()
  "Canonical request preparation gives the url transport bytes, not text."
  (let (curl url)
    (cl-letf (((symbol-function 'che-llm--post-async-curl)
               (lambda (&rest _) (setq curl t) 'curl-handle))
              ((symbol-function 'che-llm--post-async)
               (lambda (envelope &rest _)
                 (should-not (multibyte-string-p
                              (che-llm-request-envelope-body-bytes
                               envelope)))
                 (setq url t)
                 'url-handle))
              ((symbol-function 'che-llm--curl-required-p)
               (lambda (&rest _) nil)))
      ;; Large and non-ASCII is still safe for the url transport once encoded.
      (che-llm--post-async-dispatch
       (test-che-llm--envelope
        "https://example.test/v1" nil
        (encode-coding-string
         (concat "{\"content\":\"" (make-string 4000 ?字) "\"}")
         'utf-8))
       #'ignore #'ignore)
      (should url)
      (should-not curl)
      (setq curl nil url nil)
      ;; Small or pure ASCII keeps the same path.
      (che-llm--post-async-dispatch
       (test-che-llm--envelope
        "https://example.test/v1" nil "{\"a\":1}")
       #'ignore #'ignore)
      (should url)
      (should-not curl)
      (setq curl nil url nil)
      (che-llm--post-async-dispatch
       (test-che-llm--envelope
        "https://example.test/v1" nil "{\"a\":\"ascii\"}")
       #'ignore #'ignore)
      (should url)
      (should-not curl))))

(ert-deftest che-llm-a-refused-request-does-not-carry-the-key-into-the-log ()
  "A transport error is printed by `url-http' with the whole request in it.

That text goes on into the log, the transcript and the next request, so the
credential has to leave the error before it leaves the transport."
  (let* ((raw (concat "Multibyte text in HTTP request: POST /v1/chat/completions HTTP/1.1\n"
                      "Host: api.deepseek.com\n"
                      "Authorization: Bearer sk-abcdef1234567890\n"
                      "Proxy-Authorization: Basic dXNlcjpwYXNz\n"
                      "Content-length: 18166\n\n{\"model\":\"x\"}"))
         (redacted (che-llm--redact-request-error raw)))
    (should-not (string-match-p "sk-abcdef1234567890" redacted))
    (should-not (string-match-p "dXNlcjpwYXNz" redacted))
    (should (string-match-p "Authorization: \\[redacted\\]" redacted))
    (should (string-match-p "Proxy-Authorization: \\[redacted\\]" redacted))
    ;; The rest of the report survives: it is still an error worth reading.
    (should (string-match-p "Multibyte text in HTTP request" redacted))
    (should (string-match-p "Content-length: 18166" redacted))))

(provide 'test-che-llm)
;;; test-che-llm.el ends here

(ert-deftest che-llm-openai-unset-output-limit-is-omitted ()
  "Optional numeric output limits cannot become JSON null at the API boundary."
  (let ((che-llm-providers nil)
        (messages (list (make-che-message :role :user :content "fixture"))))
    (che-llm-register-provider 'no-limit :name "Fixture" :model "fixture-model" :protocol 'openai)
    (dolist (builder '(che-llm--build-request che-llm-build-openai-compatible-request))
      (let ((payload (funcall builder 'no-limit messages nil)))
        (should-not (plist-member payload :max_tokens)))
      (should (= 64 (plist-get (funcall builder 'no-limit messages '(:max-tokens 64)) :max_tokens))))))
