;;; test-che-ollama-runtime.el --- Ollama lifecycle tests -*- lexical-binding: t; -*-

(require 'ert)
(require 'cl-lib)
(require 'test-helper)
(require 'che-ollama-runtime)

(defmacro che-ollama-test--isolated (&rest body)
  "Run BODY with private Ollama and connection-profile state."
  `(che-test-with-temp-dir
    (let ((che-ollama-state-file (expand-file-name "ollama.json" temp-dir))
          (che-ollama-log-directory (expand-file-name "logs/" temp-dir))
          (che-ollama-endpoint "http://127.0.0.1:32123")
          (che-ollama--instance-id "test-instance")
          (che-ollama--state nil)
          (che-ollama--process nil)
          (che-ollama--readiness-timer nil)
          (che-ollama--readiness-deadline nil)
          (che-ollama--launch-callback nil)
          (che-ollama--stop-timer nil)
          (che-ollama--stop-deadline nil)
          (che-ollama--stop-forced-p nil)
          (che-ollama--stop-callback nil)
          (che-ollama--models nil)
          (che-ollama--log-flush-timer nil)
          (che-connection-profile-file
           (expand-file-name "profiles.json" temp-dir))
          (che-connection-profile--loaded-p nil)
          (che-connection-profile--profiles nil)
          (che-connection-profile--application-default nil)
          (che-connection-profile--provider-bindings nil)
          (che-llm-providers nil)
          (che-llm-enabled-providers nil)
          (che-model-capabilities--registry nil)
          (che-model-discovery--cache (make-hash-table :test 'eq))
          (che-model-discovery--loaded t)
          (che-model-discovery-cache-file nil))
      ,@body)))

(defun che-ollama-test--state (&rest overrides)
  "Return a valid managed runtime state with OVERRIDES."
  (let ((state
         (list :runtime-id "runtime-1" :owner-instance "test-instance"
               :mode 'managed :status 'ready
               :executable "/usr/local/bin/ollama" :argv '("serve")
               :environment-keys '("HOME" "OLLAMA_HOST" "PATH")
               :pid 4242 :process-start "(1 2 3 4)"
               :process-args "/usr/local/bin/ollama serve"
               :endpoint "http://127.0.0.1:32123"
               :profile-id che-ollama-profile-id
               :log-file "/tmp/runtime-1.log"
               :readiness 'ready :models '("qwen-test")
               :started-at 1000 :updated-at 1000 :last-error nil)))
    (while overrides
      (setq state (plist-put state (pop overrides) (pop overrides))))
    state))

(ert-deftest che-ollama-state-is-private-strict-and-reloadable ()
  "Managed ownership survives reload without storing environment values."
  (che-ollama-test--isolated
   (setq che-ollama--state
         (che-ollama-test--state
          :log-file (expand-file-name "logs/runtime-1.log" temp-dir)))
   (che-ollama--save-state)
   (should (= #o600 (file-modes che-ollama-state-file)))
   (should-not (string-match-p
                "SECRET_VALUE"
                (with-temp-buffer
                  (insert-file-contents che-ollama-state-file)
                  (buffer-string))))
   (setq che-ollama--state nil)
   (let ((loaded (che-ollama--load-state)))
     (should (equal "runtime-1" (plist-get loaded :runtime-id)))
     (should (equal '("qwen-test") (plist-get loaded :models)))
     (should (equal '("HOME" "OLLAMA_HOST" "PATH")
                    (plist-get loaded :environment-keys))))))

(ert-deftest che-ollama-state-rejects-unknown-enums-without-interning-them ()
  "Corrupt disk values cannot grow the global symbol table."
  (che-ollama-test--isolated
   (let* ((unknown (format "unknown-status-%d" (random most-positive-fixnum)))
          (data (che-ollama--state-to-alist
                 (che-ollama-test--state
                  :log-file (expand-file-name "logs/runtime-1.log" temp-dir)))))
     (setcdr (assq 'status data) unknown)
     (should-not (intern-soft unknown))
     (should-error (che-ollama--alist-to-state data)
                   :type 'che-ollama-invalid-state)
     (should-not (intern-soft unknown)))))

(ert-deftest che-ollama-state-rejects-unknown-durable-fields ()
  "Only the exact current Ollama runtime state shape is accepted."
  (che-ollama-test--isolated
   (let ((data (che-ollama--state-to-alist
                (che-ollama-test--state
                 :log-file (expand-file-name "logs/runtime-1.log" temp-dir)))))
     (should-error
      (che-ollama--alist-to-state
       (append data '((unexpected . t))))
      :type 'che-ollama-invalid-state))))

(ert-deftest che-ollama-state-rejects-oversized-files-before-json-parsing ()
  "A damaged state file is bounded before the JSON reader sees it."
  (che-ollama-test--isolated
   (let ((che-ollama--state-max-bytes 16))
     (with-temp-file che-ollama-state-file
       (insert "{\"runtimeId\":\"broken\"}"))
     (should-error (che-ollama--load-state)
                   :type 'che-ollama-invalid-state))))

(ert-deftest che-ollama-empty-discovery-clears-stale-models ()
  "An empty live inventory never leaves an older model selectable."
  (che-ollama-test--isolated
   (che-ollama--register-provider '("stale-model"))
   (should (che-llm-provider-configured-p 'ollama))
   (che-ollama--register-provider nil)
   (should-not (che-llm-provider-models 'ollama))
   (should-not (che-llm-provider-configured-p 'ollama))))

(ert-deftest che-ollama-probe-bounds-response-before-json-parsing ()
  "Readiness rejects an oversized body before model extraction."
  (che-ollama-test--isolated
   (let ((che-ollama--probe-max-bytes 8))
     (with-temp-buffer
       (setq-local url-http-response-status 200)
       (setq-local url-http-end-of-headers 1)
       (insert "{\"models\":[]}")
       (should (equal
                '(reachable nil
                  "Ollama readiness response exceeded the size limit")
                (che-ollama--parse-probe-buffer)))))))

(ert-deftest che-ollama-launch-never-adopts-an-external-listener ()
  "A ready endpoint without exact ownership prevents process creation."
  (che-ollama-test--isolated
   (let (started result)
     (cl-letf (((symbol-function 'che-ollama--probe)
                (lambda (callback)
                  (funcall callback 'ready '("external-model") nil)))
               ((symbol-function 'che-ollama--launch-process)
                (lambda () (setq started t))))
       (che-ollama-launch (lambda (message) (setq result message))))
     (should-not started)
     (should (string-match-p "external process" result))
     (should (equal '("external-model")
                    (che-llm-provider-models 'ollama)))
     (should (equal che-ollama-profile-id
                    (che-connection-profile-bind-provider
                     'ollama che-ollama-profile-id))))))

(ert-deftest che-ollama-readiness-freezes-provider-profile-and-models ()
  "Successful readiness publishes only models the local runtime reported."
  (che-ollama-test--isolated
   (let ((che-ollama--readiness-deadline (+ (float-time) 5))
         result)
     (setq che-ollama--state
           (che-ollama-test--state
            :status 'launching :readiness 'pending :models nil
            :log-file (expand-file-name "logs/runtime-1.log" temp-dir))
           che-ollama--launch-callback
           (lambda (message) (setq result message)))
     (cl-letf (((symbol-function 'che-ollama--probe)
                (lambda (callback)
                  (funcall callback 'ready '("model-b" "model-a") nil))))
       (che-ollama--poll-readiness))
     (should (eq 'ready (plist-get che-ollama--state :status)))
     (should (equal '("model-b" "model-a")
                    (plist-get che-ollama--state :models)))
     (should (che-llm-provider-configured-p 'ollama))
     (should (string-match-p "is ready" result))
     (should (equal che-ollama-profile-id
                    (plist-get
                     (che-connection-profile-resolve 'ollama "model-b")
                     :id))))))

(ert-deftest che-ollama-stop-refuses-a-process-identity-mismatch ()
  "Stop never signals a PID whose durable fingerprint no longer matches."
  (che-ollama-test--isolated
   (let ((state (che-ollama-test--state))
         signaled result)
     (setq che-ollama--state state)
     (cl-letf (((symbol-function 'che-ollama-reconcile) (lambda () state))
               ((symbol-function 'che-ollama--owned-process-live-p)
                (lambda (&optional _state) nil))
               ((symbol-function 'signal-process)
                (lambda (&rest _) (setq signaled t))))
       (che-ollama-stop (lambda (message) (setq result message))))
     (should-not signaled)
     (should (string-match-p "refused" result)))))

(ert-deftest che-ollama-managed-process-is-identified-and-reaped ()
  "A managed child is fingerprinted and stopped without leaving an orphan."
  (che-ollama-test--isolated
   (let* ((script (expand-file-name "fake-ollama" temp-dir))
          (che-ollama-executable script)
          (che-ollama-stop-timeout 1)
          result)
     (with-temp-file script
       (insert "#!/bin/sh\necho fake-ready\n"
               "trap 'exit 0' TERM INT\nwhile :; do sleep 0.05; done\n"))
     (set-file-modes script #o700)
     (unwind-protect
         (progn
           (cl-letf (((symbol-function 'che-ollama--poll-readiness)
                      #'ignore))
             (che-ollama--launch-process))
           (should (process-live-p che-ollama--process))
           (should (che-ollama--owned-process-live-p))
           (let ((deadline (+ (float-time) 3))
                 (buffer (process-buffer che-ollama--process)))
             (while (and (not (with-current-buffer buffer
                                (string-match-p "fake-ready"
                                                (buffer-string))))
                         (< (float-time) deadline))
               (accept-process-output che-ollama--process 0.05))
             (should (with-current-buffer buffer
                       (string-match-p "fake-ready" (buffer-string)))))
           (che-ollama--flush-log che-ollama--process)
           (che-ollama-stop (lambda (message) (setq result message)))
           (let ((deadline (+ (float-time) 3)))
             (while (and (not result) (< (float-time) deadline))
               (accept-process-output nil 0.05)))
           (should (equal "Ollama managed runtime stopped" result))
           (should-not (process-live-p che-ollama--process))
           (should (eq 'stopped (plist-get che-ollama--state :status)))
           (let ((log-file (plist-get che-ollama--state :log-file)))
             (should (= #o600 (file-modes log-file)))
             (should (string-match-p
                      "fake-ready"
                      (with-temp-buffer
                        (insert-file-contents log-file)
                        (buffer-string))))))
       (when (process-live-p che-ollama--process)
         (set-process-query-on-exit-flag che-ollama--process nil)
         (delete-process che-ollama--process))))))

(ert-deftest che-ollama-reconcile-never-signals-a-foreign-process ()
  "Restart reconciliation records stale identity but performs no process action."
  (che-ollama-test--isolated
   (setq che-ollama--state
         (che-ollama-test--state
          :log-file (expand-file-name "logs/runtime-1.log" temp-dir)))
   (che-ollama--save-state)
   (let (signaled)
     (cl-letf (((symbol-function 'che-ollama--process-fingerprint)
                (lambda (_pid) '(:start "different" :args "other serve")))
               ((symbol-function 'signal-process)
                (lambda (&rest _) (setq signaled t))))
       (let ((state (che-ollama-reconcile)))
         (should-not signaled)
         (should (eq 'stopped (plist-get state :status)))
         (should-not (plist-get state :pid)))))))

(ert-deftest che-ollama-public-and-slash-commands-are-present ()
  "Both Emacs and chat command surfaces expose the same runtime actions."
  (should (commandp 'che-ollama-launch))
  (should (commandp 'che-ollama-status))
  (should (commandp 'che-ollama-stop))
  (let ((entry (che-ui--command-entry "ollama")))
    (should (eq 'che-ui--command-ollama (plist-get entry :handler)))
    (should (plist-get entry :while-busy))))

(provide 'test-che-ollama-runtime)
;;; test-che-ollama-runtime.el ends here
