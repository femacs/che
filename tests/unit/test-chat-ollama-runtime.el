;;; test-chat-ollama-runtime.el --- Ollama lifecycle tests -*- lexical-binding: t; -*-

(require 'ert)
(require 'cl-lib)
(require 'test-helper)
(require 'chat-ollama-runtime)

(defmacro chat-ollama-test--isolated (&rest body)
  "Run BODY with private Ollama and connection-profile state."
  `(chat-test-with-temp-dir
    (let ((chat-ollama-state-file (expand-file-name "ollama.json" temp-dir))
          (chat-ollama-log-directory (expand-file-name "logs/" temp-dir))
          (chat-ollama-endpoint "http://127.0.0.1:32123")
          (chat-ollama--instance-id "test-instance")
          (chat-ollama--state nil)
          (chat-ollama--process nil)
          (chat-ollama--readiness-timer nil)
          (chat-ollama--readiness-deadline nil)
          (chat-ollama--launch-callback nil)
          (chat-ollama--stop-timer nil)
          (chat-ollama--stop-deadline nil)
          (chat-ollama--stop-forced-p nil)
          (chat-ollama--stop-callback nil)
          (chat-ollama--models nil)
          (chat-ollama--log-flush-timer nil)
          (chat-connection-profile-file
           (expand-file-name "profiles.json" temp-dir))
          (chat-connection-profile--loaded-p nil)
          (chat-connection-profile--profiles nil)
          (chat-connection-profile--application-default nil)
          (chat-connection-profile--provider-bindings nil)
          (chat-llm-providers nil)
          (chat-llm-enabled-providers nil)
          (chat-model-capabilities--registry nil)
          (chat-model-discovery--cache (make-hash-table :test 'eq))
          (chat-model-discovery--loaded t)
          (chat-model-discovery-cache-file nil))
      ,@body)))

(defun chat-ollama-test--state (&rest overrides)
  "Return a valid managed runtime state with OVERRIDES."
  (let ((state
         (list :runtime-id "runtime-1" :owner-instance "test-instance"
               :mode 'managed :status 'ready
               :executable "/usr/local/bin/ollama" :argv '("serve")
               :environment-keys '("HOME" "OLLAMA_HOST" "PATH")
               :pid 4242 :process-start "(1 2 3 4)"
               :process-args "/usr/local/bin/ollama serve"
               :endpoint "http://127.0.0.1:32123"
               :profile-id chat-ollama-profile-id
               :log-file "/tmp/runtime-1.log"
               :readiness 'ready :models '("qwen-test")
               :started-at 1000 :updated-at 1000 :last-error nil)))
    (while overrides
      (setq state (plist-put state (pop overrides) (pop overrides))))
    state))

(ert-deftest chat-ollama-state-is-private-strict-and-reloadable ()
  "Managed ownership survives reload without storing environment values."
  (chat-ollama-test--isolated
   (setq chat-ollama--state
         (chat-ollama-test--state
          :log-file (expand-file-name "logs/runtime-1.log" temp-dir)))
   (chat-ollama--save-state)
   (should (= #o600 (file-modes chat-ollama-state-file)))
   (should-not (string-match-p
                "SECRET_VALUE"
                (with-temp-buffer
                  (insert-file-contents chat-ollama-state-file)
                  (buffer-string))))
   (setq chat-ollama--state nil)
   (let ((loaded (chat-ollama--load-state)))
     (should (equal "runtime-1" (plist-get loaded :runtime-id)))
     (should (equal '("qwen-test") (plist-get loaded :models)))
     (should (equal '("HOME" "OLLAMA_HOST" "PATH")
                    (plist-get loaded :environment-keys))))))

(ert-deftest chat-ollama-state-rejects-unknown-enums-without-interning-them ()
  "Corrupt disk values cannot grow the global symbol table."
  (chat-ollama-test--isolated
   (let* ((unknown (format "unknown-status-%d" (random most-positive-fixnum)))
          (data (chat-ollama--state-to-alist
                 (chat-ollama-test--state
                  :log-file (expand-file-name "logs/runtime-1.log" temp-dir)))))
     (setcdr (assq 'status data) unknown)
     (should-not (intern-soft unknown))
     (should-error (chat-ollama--alist-to-state data)
                   :type 'chat-ollama-invalid-state)
     (should-not (intern-soft unknown)))))

(ert-deftest chat-ollama-state-rejects-unknown-durable-fields ()
  "Only the exact current Ollama runtime state shape is accepted."
  (chat-ollama-test--isolated
   (let ((data (chat-ollama--state-to-alist
                (chat-ollama-test--state
                 :log-file (expand-file-name "logs/runtime-1.log" temp-dir)))))
     (should-error
      (chat-ollama--alist-to-state
       (append data '((unexpected . t))))
      :type 'chat-ollama-invalid-state))))

(ert-deftest chat-ollama-state-rejects-oversized-files-before-json-parsing ()
  "A damaged state file is bounded before the JSON reader sees it."
  (chat-ollama-test--isolated
   (let ((chat-ollama--state-max-bytes 16))
     (with-temp-file chat-ollama-state-file
       (insert "{\"runtimeId\":\"broken\"}"))
     (should-error (chat-ollama--load-state)
                   :type 'chat-ollama-invalid-state))))

(ert-deftest chat-ollama-empty-discovery-clears-stale-models ()
  "An empty live inventory never leaves an older model selectable."
  (chat-ollama-test--isolated
   (chat-ollama--register-provider '("stale-model"))
   (should (chat-llm-provider-configured-p 'ollama))
   (chat-ollama--register-provider nil)
   (should-not (chat-llm-provider-models 'ollama))
   (should-not (chat-llm-provider-configured-p 'ollama))))

(ert-deftest chat-ollama-probe-bounds-response-before-json-parsing ()
  "Readiness rejects an oversized body before model extraction."
  (chat-ollama-test--isolated
   (let ((chat-ollama--probe-max-bytes 8))
     (with-temp-buffer
       (setq-local url-http-response-status 200)
       (setq-local url-http-end-of-headers 1)
       (insert "{\"models\":[]}")
       (should (equal
                '(reachable nil
                  "Ollama readiness response exceeded the size limit")
                (chat-ollama--parse-probe-buffer)))))))

(ert-deftest chat-ollama-launch-never-adopts-an-external-listener ()
  "A ready endpoint without exact ownership prevents process creation."
  (chat-ollama-test--isolated
   (let (started result)
     (cl-letf (((symbol-function 'chat-ollama--probe)
                (lambda (callback)
                  (funcall callback 'ready '("external-model") nil)))
               ((symbol-function 'chat-ollama--launch-process)
                (lambda () (setq started t))))
       (chat-ollama-launch (lambda (message) (setq result message))))
     (should-not started)
     (should (string-match-p "external process" result))
     (should (equal '("external-model")
                    (chat-llm-provider-models 'ollama)))
     (should (equal chat-ollama-profile-id
                    (chat-connection-profile-bind-provider
                     'ollama chat-ollama-profile-id))))))

(ert-deftest chat-ollama-readiness-freezes-provider-profile-and-models ()
  "Successful readiness publishes only models the local runtime reported."
  (chat-ollama-test--isolated
   (let ((chat-ollama--readiness-deadline (+ (float-time) 5))
         result)
     (setq chat-ollama--state
           (chat-ollama-test--state
            :status 'launching :readiness 'pending :models nil
            :log-file (expand-file-name "logs/runtime-1.log" temp-dir))
           chat-ollama--launch-callback
           (lambda (message) (setq result message)))
     (cl-letf (((symbol-function 'chat-ollama--probe)
                (lambda (callback)
                  (funcall callback 'ready '("model-b" "model-a") nil))))
       (chat-ollama--poll-readiness))
     (should (eq 'ready (plist-get chat-ollama--state :status)))
     (should (equal '("model-b" "model-a")
                    (plist-get chat-ollama--state :models)))
     (should (chat-llm-provider-configured-p 'ollama))
     (should (string-match-p "is ready" result))
     (should (equal chat-ollama-profile-id
                    (plist-get
                     (chat-connection-profile-resolve 'ollama "model-b")
                     :id))))))

(ert-deftest chat-ollama-stop-refuses-a-process-identity-mismatch ()
  "Stop never signals a PID whose durable fingerprint no longer matches."
  (chat-ollama-test--isolated
   (let ((state (chat-ollama-test--state))
         signaled result)
     (setq chat-ollama--state state)
     (cl-letf (((symbol-function 'chat-ollama-reconcile) (lambda () state))
               ((symbol-function 'chat-ollama--owned-process-live-p)
                (lambda (&optional _state) nil))
               ((symbol-function 'signal-process)
                (lambda (&rest _) (setq signaled t))))
       (chat-ollama-stop (lambda (message) (setq result message))))
     (should-not signaled)
     (should (string-match-p "refused" result)))))

(ert-deftest chat-ollama-managed-process-is-identified-and-reaped ()
  "A managed child is fingerprinted and stopped without leaving an orphan."
  (chat-ollama-test--isolated
   (let* ((script (expand-file-name "fake-ollama" temp-dir))
          (chat-ollama-executable script)
          (chat-ollama-stop-timeout 1)
          result)
     (with-temp-file script
       (insert "#!/bin/sh\necho fake-ready\n"
               "trap 'exit 0' TERM INT\nwhile :; do sleep 0.05; done\n"))
     (set-file-modes script #o700)
     (unwind-protect
         (progn
           (cl-letf (((symbol-function 'chat-ollama--poll-readiness)
                      #'ignore))
             (chat-ollama--launch-process))
           (should (process-live-p chat-ollama--process))
           (should (chat-ollama--owned-process-live-p))
           (let ((deadline (+ (float-time) 3))
                 (buffer (process-buffer chat-ollama--process)))
             (while (and (not (with-current-buffer buffer
                                (string-match-p "fake-ready"
                                                (buffer-string))))
                         (< (float-time) deadline))
               (accept-process-output chat-ollama--process 0.05))
             (should (with-current-buffer buffer
                       (string-match-p "fake-ready" (buffer-string)))))
           (chat-ollama--flush-log chat-ollama--process)
           (chat-ollama-stop (lambda (message) (setq result message)))
           (let ((deadline (+ (float-time) 3)))
             (while (and (not result) (< (float-time) deadline))
               (accept-process-output nil 0.05)))
           (should (equal "Ollama managed runtime stopped" result))
           (should-not (process-live-p chat-ollama--process))
           (should (eq 'stopped (plist-get chat-ollama--state :status)))
           (let ((log-file (plist-get chat-ollama--state :log-file)))
             (should (= #o600 (file-modes log-file)))
             (should (string-match-p
                      "fake-ready"
                      (with-temp-buffer
                        (insert-file-contents log-file)
                        (buffer-string))))))
       (when (process-live-p chat-ollama--process)
         (set-process-query-on-exit-flag chat-ollama--process nil)
         (delete-process chat-ollama--process))))))

(ert-deftest chat-ollama-reconcile-never-signals-a-foreign-process ()
  "Restart reconciliation records stale identity but performs no process action."
  (chat-ollama-test--isolated
   (setq chat-ollama--state
         (chat-ollama-test--state
          :log-file (expand-file-name "logs/runtime-1.log" temp-dir)))
   (chat-ollama--save-state)
   (let (signaled)
     (cl-letf (((symbol-function 'chat-ollama--process-fingerprint)
                (lambda (_pid) '(:start "different" :args "other serve")))
               ((symbol-function 'signal-process)
                (lambda (&rest _) (setq signaled t))))
       (let ((state (chat-ollama-reconcile)))
         (should-not signaled)
         (should (eq 'stopped (plist-get state :status)))
         (should-not (plist-get state :pid)))))))

(ert-deftest chat-ollama-public-and-slash-commands-are-present ()
  "Both Emacs and chat command surfaces expose the same runtime actions."
  (should (commandp 'chat-ollama-launch))
  (should (commandp 'chat-ollama-status))
  (should (commandp 'chat-ollama-stop))
  (let ((entry (chat-ui--command-entry "ollama")))
    (should (eq 'chat-ui--command-ollama (plist-get entry :handler)))
    (should (plist-get entry :while-busy))))

(provide 'test-chat-ollama-runtime)
;;; test-chat-ollama-runtime.el ends here
