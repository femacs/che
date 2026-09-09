;;; chat-ollama-runtime.el --- Explicit Ollama connection and ownership -*- lexical-binding: t; -*-

;; Copyright (C) 2026 chat.el contributors
;; License: 1PL (One Public License) - https://license.pub/1pl/

;;; Commentary:

;; Ollama may be external or managed.  A managed process is stopped only when
;; its persisted PID, start time and command line still identify the process
;; chat.el launched.  Endpoint probes and shutdown polling are asynchronous.

;;; Code:

(require 'cl-lib)
(require 'json)
(require 'seq)
(require 'subr-x)
(require 'url)
(require 'url-http)
(require 'url-parse)
(require 'chat-llm)
(require 'chat-connection-profile)

(defgroup chat-ollama nil
  "External and managed Ollama runtimes."
  :group 'chat-llm)

(defcustom chat-ollama-endpoint "http://127.0.0.1:11434"
  "Ollama API origin used by external and managed modes."
  :type 'string
  :group 'chat-ollama)

(defcustom chat-ollama-executable "ollama"
  "Ollama executable name or absolute path."
  :type 'string
  :group 'chat-ollama)

(defcustom chat-ollama-default-model nil
  "Preferred installed Ollama model, or nil to use the first discovered model."
  :type '(choice (const :tag "First discovered model" nil) string)
  :group 'chat-ollama)

(defcustom chat-ollama-startup-timeout 30
  "Seconds to wait asynchronously for a managed runtime to become ready."
  :type 'number
  :group 'chat-ollama)

(defcustom chat-ollama-probe-timeout 3
  "Seconds before an individual asynchronous readiness probe expires."
  :type 'number
  :group 'chat-ollama)

(defcustom chat-ollama-stop-timeout 5
  "Seconds to wait before force-stopping an owned process."
  :type 'number
  :group 'chat-ollama)

(defcustom chat-ollama-state-file
  (expand-file-name "ollama-runtime.json" (expand-file-name "~/.chat/"))
  "Strict private record for the managed Ollama runtime."
  :type 'file
  :group 'chat-ollama)

(defcustom chat-ollama-log-directory
  (expand-file-name "runtime/" (expand-file-name "~/.chat/"))
  "Directory for bounded managed-runtime logs."
  :type 'directory
  :group 'chat-ollama)

(defcustom chat-ollama-log-max-bytes (* 128 1024)
  "Maximum bytes retained in a managed Ollama log."
  :type 'integer
  :group 'chat-ollama)

(defconst chat-ollama-state-schema-version 1)
(defconst chat-ollama-profile-id "ollama-local")
(defconst chat-ollama--state-max-bytes (* 512 1024))
(defconst chat-ollama--probe-max-bytes (* 1024 1024))
(defconst chat-ollama--statuses
  '(launching ready detached stopping stopped failed))
(defconst chat-ollama--readiness-values
  '(pending ready unavailable failed stopped))
(defconst chat-ollama--state-fields
  '(schemaVersion runtimeId ownerInstance mode status executable argv
                  environmentKeys pid processStart processArgs endpoint profileId
                  logFile readiness models startedAt updatedAt lastError))
(defconst chat-ollama--environment-allowlist
  '("HOME" "TMPDIR" "PATH" "LANG" "LC_ALL"
    "OLLAMA_MODELS" "OLLAMA_KEEP_ALIVE" "OLLAMA_MAX_LOADED_MODELS"
    "OLLAMA_NUM_PARALLEL" "OLLAMA_MAX_QUEUE" "OLLAMA_ORIGINS"
    "OLLAMA_DEBUG" "OLLAMA_FLASH_ATTENTION" "OLLAMA_KV_CACHE_TYPE"
    "OLLAMA_NOHISTORY"))

(define-error 'chat-ollama-error "Ollama runtime error")
(define-error 'chat-ollama-ownership-conflict
  "Ollama endpoint or process is not owned by chat.el" 'chat-ollama-error)
(define-error 'chat-ollama-invalid-state
  "Invalid persisted Ollama runtime state" 'chat-ollama-error)

(defvar chat-ollama--instance-id
  (format "%s-%d-%s" (system-name) (emacs-pid)
          (substring (secure-hash 'sha256
                                  (format "%s:%s:%s" (current-time)
                                          (emacs-pid) (random)))
                     0 16)))
(defvar chat-ollama--state nil)
(defvar chat-ollama--process nil)
(defvar chat-ollama--readiness-timer nil)
(defvar chat-ollama--readiness-deadline nil)
(defvar chat-ollama--launch-callback nil)
(defvar chat-ollama--stop-timer nil)
(defvar chat-ollama--stop-deadline nil)
(defvar chat-ollama--stop-forced-p nil)
(defvar chat-ollama--stop-callback nil)
(defvar chat-ollama--models nil)
(defvar chat-ollama--log-flush-timer nil)

(defun chat-ollama--timestamp ()
  "Return current Unix time in milliseconds."
  (round (* 1000 (float-time))))

(defun chat-ollama--bounded-string (value limit)
  "Return VALUE as a single-line string bounded to LIMIT characters."
  (when value
    (truncate-string-to-width
     (replace-regexp-in-string "[\r\n]+" " " (format "%s" value))
     limit nil nil t)))

(defun chat-ollama--origin ()
  "Validate and return the configured Ollama API origin."
  (let* ((endpoint (replace-regexp-in-string "/+\\'" "" chat-ollama-endpoint))
         (url (url-generic-parse-url endpoint))
         (scheme (downcase (or (url-type url) "")))
         (host (url-host url))
         (path (or (url-filename url) "")))
    (unless (and (member scheme '("http" "https"))
                 (stringp host) (not (string-empty-p host))
                 (member path '("" "/"))
                 (null (url-user url)) (null (url-password url)))
      (signal 'chat-ollama-error
              '("Ollama endpoint must be an HTTP(S) origin without credentials or a path")))
    endpoint))

(defun chat-ollama--managed-host ()
  "Return HOST:PORT for a loopback managed endpoint, or signal."
  (let* ((origin (chat-ollama--origin))
         (url (url-generic-parse-url origin))
         (host (downcase (url-host url)))
         (port (or (url-port url) 11434)))
    (unless (and (string= (url-type url) "http")
                 (member host '("127.0.0.1" "localhost" "::1")))
      (signal 'chat-ollama-error
              '("Managed Ollama requires a local HTTP loopback endpoint")))
    (if (string-match-p ":" host)
        (format "[%s]:%d" host port)
      (format "%s:%d" host port))))

(defun chat-ollama--openai-endpoint ()
  "Return the OpenAI-compatible endpoint for the configured origin."
  (concat (chat-ollama--origin) "/v1"))

(cl-defun chat-ollama--register-provider
    (&optional (models nil models-supplied-p))
  "Register the no-auth Ollama provider using discovered MODELS."
  (when models-supplied-p
    (setq chat-ollama--models
          (delete-dups
           (seq-filter (lambda (model)
                         (chat-ollama--bounded-persisted-string-p model 512))
                       models))))
  (let* ((models (or chat-ollama--models
                     (and chat-ollama-default-model
                          (list chat-ollama-default-model))))
         (model (if (and chat-ollama-default-model
                         (member chat-ollama-default-model models))
                    chat-ollama-default-model
                  (car models))))
    (chat-llm-register-openai-compatible-provider
     'ollama "Ollama" (chat-ollama--openai-endpoint) model
     :auth-required nil
     :models models
     :capabilities-source 'static
     :capabilities
     '(:stream t :tools unknown :tool-choice unknown :reasoning unknown
       :input-modalities unknown :structured-output unknown
       :supported-options (:temperature :max-tokens)))))

(defun chat-ollama--stored (data key)
  "Return KEY from decoded DATA."
  (cdr (assq key data)))

(defun chat-ollama--decode-enum (value allowed field)
  "Decode persisted VALUE from ALLOWED symbols for FIELD."
  (or (and (stringp value)
           (seq-find (lambda (candidate)
                       (string= value (symbol-name candidate)))
                     allowed))
      (signal 'chat-ollama-invalid-state
              (list (format "Ollama runtime field %s is invalid" field)))))

(defun chat-ollama--bounded-persisted-string-p (value limit &optional nullable)
  "Return non-nil when VALUE is a bounded single-line string.

LIMIT is the maximum character count.  NULLABLE permits nil."
  (or (and nullable (null value))
      (and (stringp value)
           (not (string-empty-p value))
           (<= (length value) limit)
           (not (string-match-p "[\r\n]" value)))))

(defun chat-ollama--valid-string-list-p (values limit count-limit)
  "Return non-nil for bounded unique string VALUES.

Each value is limited to LIMIT characters and the list to COUNT-LIMIT items."
  (and (listp values)
       (<= (length values) count-limit)
       (= (length values) (length (delete-dups (copy-sequence values))))
       (seq-every-p
        (lambda (value)
          (chat-ollama--bounded-persisted-string-p value limit))
        values)))

(defun chat-ollama--path-under-directory-p (file directory)
  "Return non-nil when normalized absolute FILE is under DIRECTORY."
  (string-prefix-p
   (file-name-as-directory (expand-file-name directory))
   (expand-file-name file)))

(defun chat-ollama--validate-fields (data)
  "Require strict persisted Ollama runtime DATA fields."
  (unless (and (listp data)
               (seq-every-p (lambda (entry) (consp entry)) data)
               (= (length data) (length chat-ollama--state-fields))
               (seq-every-p (lambda (field) (assq field data))
                            chat-ollama--state-fields)
               (seq-every-p (lambda (entry)
                              (memq (car entry) chat-ollama--state-fields))
                            data))
    (signal 'chat-ollama-invalid-state '("Ollama runtime state has invalid fields")))
  data)

(defun chat-ollama--validate-state (state)
  "Validate internal runtime STATE and return it."
  (unless (and (listp state)
               (= (or (plist-get state :schema-version) 0)
                  chat-ollama-state-schema-version)
               (stringp (plist-get state :runtime-id))
               (chat-ollama--bounded-persisted-string-p
                (plist-get state :runtime-id) 128)
               (chat-ollama--bounded-persisted-string-p
                (plist-get state :owner-instance) 256)
               (eq (plist-get state :mode) 'managed)
               (memq (plist-get state :status)
                     chat-ollama--statuses)
               (chat-ollama--bounded-persisted-string-p
                (plist-get state :executable) 4096)
               (equal (plist-get state :argv) '("serve"))
               (chat-ollama--valid-string-list-p
                (plist-get state :environment-keys) 64
                (1+ (length chat-ollama--environment-allowlist)))
               (seq-every-p
                (lambda (name)
                  (member name (cons "OLLAMA_HOST"
                                     chat-ollama--environment-allowlist)))
                (plist-get state :environment-keys))
               (or (null (plist-get state :pid))
                   (and (integerp (plist-get state :pid))
                        (> (plist-get state :pid) 0)))
               (or (null (plist-get state :process-start))
                   (chat-ollama--bounded-persisted-string-p
                    (plist-get state :process-start) 256))
               (or (null (plist-get state :process-args))
                   (chat-ollama--bounded-persisted-string-p
                    (plist-get state :process-args) 8192))
               (chat-ollama--bounded-persisted-string-p
                (plist-get state :endpoint) 2048)
               (equal (plist-get state :profile-id) chat-ollama-profile-id)
               (chat-ollama--bounded-persisted-string-p
                (plist-get state :log-file) 4096)
               (file-name-absolute-p (plist-get state :log-file))
               (chat-ollama--path-under-directory-p
                (plist-get state :log-file) chat-ollama-log-directory)
               (memq (plist-get state :readiness)
                     chat-ollama--readiness-values)
               (chat-ollama--valid-string-list-p
                (plist-get state :models) 512 256)
               (and (integerp (plist-get state :started-at))
                    (>= (plist-get state :started-at) 0))
               (and (integerp (plist-get state :updated-at))
                    (>= (plist-get state :updated-at)
                        (plist-get state :started-at)))
               (or (null (plist-get state :last-error))
                   (chat-ollama--bounded-persisted-string-p
                    (plist-get state :last-error) 1024)))
    (signal 'chat-ollama-invalid-state '("Ollama runtime state is invalid")))
  state)

(defun chat-ollama--state-to-alist (state)
  "Return strict JSON-safe representation of STATE."
  `((schemaVersion . ,(plist-get state :schema-version))
    (runtimeId . ,(plist-get state :runtime-id))
    (ownerInstance . ,(plist-get state :owner-instance))
    (mode . ,(symbol-name (plist-get state :mode)))
    (status . ,(symbol-name (plist-get state :status)))
    (executable . ,(plist-get state :executable))
    (argv . ,(vconcat (plist-get state :argv)))
    (environmentKeys . ,(vconcat (plist-get state :environment-keys)))
    (pid . ,(plist-get state :pid))
    (processStart . ,(plist-get state :process-start))
    (processArgs . ,(plist-get state :process-args))
    (endpoint . ,(plist-get state :endpoint))
    (profileId . ,(plist-get state :profile-id))
    (logFile . ,(plist-get state :log-file))
    (readiness . ,(symbol-name (plist-get state :readiness)))
    (models . ,(vconcat (plist-get state :models)))
    (startedAt . ,(plist-get state :started-at))
    (updatedAt . ,(plist-get state :updated-at))
    (lastError . ,(plist-get state :last-error))))

(defun chat-ollama--alist-to-state (data)
  "Decode strict persisted DATA into internal runtime state."
  (chat-ollama--validate-fields data)
  (chat-ollama--validate-state
   (list :schema-version (chat-ollama--stored data 'schemaVersion)
         :runtime-id (chat-ollama--stored data 'runtimeId)
         :owner-instance (chat-ollama--stored data 'ownerInstance)
         :mode (chat-ollama--decode-enum
                (chat-ollama--stored data 'mode) '(managed) 'mode)
         :status (chat-ollama--decode-enum
                  (chat-ollama--stored data 'status)
                  chat-ollama--statuses 'status)
         :executable (chat-ollama--stored data 'executable)
         :argv (append (chat-ollama--stored data 'argv) nil)
         :environment-keys (append (chat-ollama--stored data 'environmentKeys) nil)
         :pid (chat-ollama--stored data 'pid)
         :process-start (chat-ollama--stored data 'processStart)
         :process-args (chat-ollama--stored data 'processArgs)
         :endpoint (chat-ollama--stored data 'endpoint)
         :profile-id (chat-ollama--stored data 'profileId)
         :log-file (chat-ollama--stored data 'logFile)
         :readiness (chat-ollama--decode-enum
                     (chat-ollama--stored data 'readiness)
                     chat-ollama--readiness-values 'readiness)
         :models (append (chat-ollama--stored data 'models) nil)
         :started-at (chat-ollama--stored data 'startedAt)
         :updated-at (chat-ollama--stored data 'updatedAt)
         :last-error (chat-ollama--stored data 'lastError))))

(defun chat-ollama--save-state ()
  "Atomically persist the current managed runtime state."
  (chat-ollama--validate-state chat-ollama--state)
  (let* ((file (expand-file-name chat-ollama-state-file))
         (directory (file-name-directory file))
         temporary)
    (make-directory directory t)
    (setq temporary (make-temp-file (expand-file-name ".ollama-runtime-" directory)))
    (unwind-protect
        (progn
          (set-file-modes temporary #o600)
          (with-temp-file temporary
            (insert (json-encode (chat-ollama--state-to-alist
                                  chat-ollama--state))
                    "\n"))
          (rename-file temporary file t)
          (setq temporary nil))
      (when (and temporary (file-exists-p temporary))
        (delete-file temporary)))))

(defun chat-ollama--load-state ()
  "Load and return the strict managed runtime state, or nil."
  (setq chat-ollama--state
        (when (file-readable-p chat-ollama-state-file)
          (when (> (file-attribute-size (file-attributes chat-ollama-state-file))
                   chat-ollama--state-max-bytes)
            (signal 'chat-ollama-invalid-state
                    '("Ollama runtime state file is too large")))
          (let ((json-object-type 'alist)
                (json-array-type 'list)
                (json-key-type 'symbol)
                (json-false nil))
            (chat-ollama--alist-to-state
             (json-read-file chat-ollama-state-file))))))

(defun chat-ollama--set-state (&rest values)
  "Replace fields in runtime state with plist VALUES and persist."
  (while values
    (setq chat-ollama--state
          (plist-put chat-ollama--state (pop values) (pop values))))
  (setq chat-ollama--state
        (plist-put chat-ollama--state :updated-at (chat-ollama--timestamp)))
  (chat-ollama--save-state)
  chat-ollama--state)

(defun chat-ollama--process-fingerprint (pid)
  "Return stable local process identity facts for PID, or nil."
  (when-let ((attributes (ignore-errors (process-attributes pid))))
    (list :start (format "%S" (alist-get 'start attributes))
          :args (or (alist-get 'args attributes) ""))))

(defun chat-ollama--owned-process-live-p (&optional state)
  "Return non-nil when STATE still identifies the exact live process."
  (let* ((state (or state chat-ollama--state))
         (pid (and state (plist-get state :pid)))
         (fingerprint (and pid (chat-ollama--process-fingerprint pid))))
    (and fingerprint
         (equal (plist-get fingerprint :start)
                (plist-get state :process-start))
         (equal (plist-get fingerprint :args)
                (plist-get state :process-args)))))

(defun chat-ollama-reconcile ()
  "Reconcile persisted process identity without signaling or killing anything."
  (interactive)
  (let ((state (chat-ollama--load-state)))
    (when (and state (plist-get state :pid))
      (if (chat-ollama--owned-process-live-p state)
          (unless (eq (plist-get state :owner-instance) chat-ollama--instance-id)
            (chat-ollama--set-state :status 'detached))
        (chat-ollama--set-state
         :status 'stopped :readiness 'stopped :pid nil
         :process-start nil :process-args nil
         :last-error "Persisted managed process is no longer running")))
    chat-ollama--state))

(defun chat-ollama--probe-error-kind (error-value)
  "Classify URL ERROR-VALUE as absent or an uncertain transport error."
  (let ((text (downcase (format "%S" error-value))))
    (if (string-match-p
         "connection refused\\|failed to connect\\|connection-failed"
         text)
        'absent
      'error)))

(defun chat-ollama--parse-probe-buffer ()
  "Return (RESULT MODELS DETAIL) from the current URL response buffer."
  (let ((status (and (boundp 'url-http-response-status)
                     url-http-response-status)))
    (if (not (and (integerp status) (= status 200)))
        (list 'reachable nil (format "HTTP %s" (or status "unknown")))
      (goto-char (or (and (boundp 'url-http-end-of-headers)
                          url-http-end-of-headers)
                     (point-min)))
      (if (> (- (point-max) (point)) chat-ollama--probe-max-bytes)
          (list 'reachable nil "Ollama readiness response exceeded the size limit")
        (let* ((json-object-type 'alist)
             (json-array-type 'list)
             (json-key-type 'symbol)
             (json-false nil)
             (document (condition-case nil (json-read) (error nil)))
             (records (and document (alist-get 'models document)))
             (models (delq nil
                           (mapcar (lambda (record)
                                   (or (alist-get 'name record)
                                       (alist-get 'model record)))
                                   (append records nil))))
             (bounded
              (seq-take
               (seq-filter
                (lambda (model)
                  (chat-ollama--bounded-persisted-string-p model 512))
                models)
               256)))
          (if document
              (list 'ready bounded nil)
            (list 'reachable nil
                  "Ollama readiness response was not valid JSON")))))))

(defun chat-ollama--probe (callback)
  "Probe Ollama asynchronously, then call CALLBACK with RESULT MODELS DETAIL.

RESULT is `ready', `reachable', `absent' or `error'."
  (let ((done nil) request timeout)
    (cl-labels
        ((finish (result models detail)
           (unless done
             (setq done t)
             (when (timerp timeout) (cancel-timer timeout))
             (funcall callback result models detail))))
      (condition-case err
          (let ((url-request-method "GET")
                (url-request-extra-headers '(("Accept" . "application/json")))
                (url-proxy-services nil))
            (setq request
                  (url-retrieve
                   (concat (chat-ollama--origin) "/api/tags")
                   (lambda (status)
                     (unwind-protect
                         (if-let ((transport-error (plist-get status :error)))
                             (finish (chat-ollama--probe-error-kind transport-error)
                                     nil (chat-ollama--bounded-string transport-error 256))
                           (pcase-let ((`(,result ,models ,detail)
                                        (chat-ollama--parse-probe-buffer)))
                             (finish result models detail)))
                       (when (buffer-live-p (current-buffer))
                         (kill-buffer (current-buffer)))))
                   nil t t))
            (setq timeout
                  (run-at-time
                   chat-ollama-probe-timeout nil
                   (lambda ()
                     (when (buffer-live-p request) (kill-buffer request))
                     (finish 'error nil "Ollama readiness probe timed out")))))
        (error
         (finish (chat-ollama--probe-error-kind err) nil
                 (chat-ollama--bounded-string (error-message-string err) 256)))))))

(defun chat-ollama--ensure-profile ()
  "Create or refresh the Ollama provider connection profile."
  (let* ((endpoint (chat-ollama--openai-endpoint))
         (tls-policy (if (string-prefix-p "https://" endpoint)
                         'verify
                       'plain))
         (profile (chat-connection-profile-get chat-ollama-profile-id nil)))
    (if profile
        (progn
          (unless (and (eq (chat-connection-profile-provider profile) 'ollama)
                       (eq (chat-connection-profile-protocol profile) 'openai))
            (signal 'chat-ollama-error
                    '("Existing Ollama profile has a different provider identity")))
          (unless (equal endpoint (chat-connection-profile-endpoint profile))
            (setq profile
                  (chat-connection-profile-update
                   chat-ollama-profile-id
                   (chat-connection-profile-revision profile)
                   :endpoint endpoint :tls-policy tls-policy))))
      (setq profile
            (chat-connection-profile-create
             chat-ollama-profile-id 'ollama 'openai endpoint
             :proxy-mode 'direct :tls-policy tls-policy
             :connect-timeout chat-ollama-probe-timeout
             :request-timeout 600)))
    (chat-connection-profile-bind-provider 'ollama chat-ollama-profile-id)
    profile))

(defun chat-ollama--redact-log (text)
  "Return bounded runtime log TEXT with credential-shaped values redacted."
  (let ((text (replace-regexp-in-string
               "\\([Bb]earer[[:space:]]+\\)[^[:space:]\r\n]+"
               "\\1[REDACTED]" text)))
    (replace-regexp-in-string
     "\\bsk-[A-Za-z0-9_-]+" "[REDACTED]" text)))

(defun chat-ollama--write-log (process chunk)
  "Append CHUNK to PROCESS buffer and schedule one bounded private flush."
  (when-let ((buffer (process-buffer process)))
    (when (buffer-live-p buffer)
      (with-current-buffer buffer
        (let ((inhibit-read-only t))
          (goto-char (point-max))
          (insert (chat-ollama--redact-log chunk))
          (when (> (buffer-size) chat-ollama-log-max-bytes)
            (delete-region (point-min)
                           (- (point-max) chat-ollama-log-max-bytes)))))))
  (unless (timerp chat-ollama--log-flush-timer)
    (setq chat-ollama--log-flush-timer
          (run-at-time 0.25 nil #'chat-ollama--flush-log process))))

(defun chat-ollama--cancel-log-flush ()
  "Cancel a pending managed-runtime log flush."
  (when (timerp chat-ollama--log-flush-timer)
    (cancel-timer chat-ollama--log-flush-timer))
  (setq chat-ollama--log-flush-timer nil))

(defun chat-ollama--flush-log (&optional process)
  "Atomically flush the bounded log buffer for PROCESS."
  (chat-ollama--cancel-log-flush)
  (let* ((process (or process chat-ollama--process))
         (buffer (and (processp process) (process-buffer process)))
         (file (and chat-ollama--state
                    (plist-get chat-ollama--state :log-file)))
         temporary)
    (when (and file (buffer-live-p buffer))
      (make-directory (file-name-directory file) t)
      (setq temporary
            (make-temp-file
             (expand-file-name ".ollama-log-" (file-name-directory file))))
      (unwind-protect
          (progn
            (set-file-modes temporary #o600)
            (with-temp-file temporary
              (insert (with-current-buffer buffer (buffer-string))))
            (rename-file temporary file t)
            (setq temporary nil))
        (when (and temporary (file-exists-p temporary))
          (delete-file temporary))))))

(defun chat-ollama--finish-launch (message)
  "Deliver managed launch MESSAGE once."
  (when-let ((callback chat-ollama--launch-callback))
    (setq chat-ollama--launch-callback nil)
    (funcall callback message)))

(defun chat-ollama--cancel-readiness-timer ()
  "Cancel the managed readiness poll timer."
  (when (timerp chat-ollama--readiness-timer)
    (cancel-timer chat-ollama--readiness-timer))
  (setq chat-ollama--readiness-timer nil
        chat-ollama--readiness-deadline nil))

(defun chat-ollama--process-sentinel (process event)
  "Record managed PROCESS lifecycle EVENT."
  (when (and (eq process chat-ollama--process)
             (not (process-live-p process)))
    (chat-ollama--flush-log process)
    (chat-ollama--cancel-readiness-timer)
    (let ((stopping (eq (plist-get chat-ollama--state :status) 'stopping)))
      (chat-ollama--set-state
       :status (if stopping 'stopped 'failed)
       :readiness (if stopping 'stopped 'failed)
       :pid nil :process-start nil :process-args nil
       :last-error (unless stopping (chat-ollama--bounded-string event 256)))
      (unless stopping
        (chat-ollama--finish-launch
         (format "Ollama managed runtime exited before readiness: %s"
                 (string-trim event)))))))

(defun chat-ollama--environment ()
  "Return the explicit environment for the managed Ollama process."
  (let (result)
    (dolist (name chat-ollama--environment-allowlist)
      (when-let ((value (getenv name)))
        (push (concat name "=" value) result)))
    (push (concat "OLLAMA_HOST=" (chat-ollama--managed-host)) result)
    (nreverse result)))

(defun chat-ollama--launch-process ()
  "Start one managed Ollama process and begin asynchronous readiness polling."
  (let* ((executable (or (executable-find chat-ollama-executable)
                         (and (file-executable-p chat-ollama-executable)
                              (expand-file-name chat-ollama-executable))))
         (runtime-id (format "ollama-%d-%s" (chat-ollama--timestamp)
                             (substring (secure-hash 'sha256
                                                     (format "%s" (random)))
                                        0 8)))
         (log-file (expand-file-name (concat runtime-id ".log")
                                     chat-ollama-log-directory))
         (buffer (generate-new-buffer (format " *%s*" runtime-id)))
         process fingerprint now)
    (unless executable
      (signal 'chat-ollama-error
              (list (format "Ollama executable was not found: %s"
                            chat-ollama-executable))))
    (make-directory chat-ollama-log-directory t)
    (let ((process-environment (chat-ollama--environment)))
      (setq process
            (make-process
             :name runtime-id :buffer buffer
             :command (list executable "serve")
             :connection-type 'pipe :noquery t
             :filter #'chat-ollama--write-log)))
    (setq chat-ollama--process process
          fingerprint (chat-ollama--process-fingerprint (process-id process)))
    (unless (and (process-live-p process) fingerprint)
      (when (buffer-live-p buffer)
        (kill-buffer buffer))
      (signal 'chat-ollama-error
              '("Ollama process exited before its identity could be recorded")))
    (setq now (chat-ollama--timestamp)
          chat-ollama--state
          (list :schema-version chat-ollama-state-schema-version
                :runtime-id runtime-id :owner-instance chat-ollama--instance-id
                :mode 'managed :status 'launching :executable executable
                :argv '("serve")
                :environment-keys
                (sort (cons "OLLAMA_HOST"
                            (copy-sequence chat-ollama--environment-allowlist))
                      #'string<)
                :pid (process-id process)
                :process-start (plist-get fingerprint :start)
                :process-args (plist-get fingerprint :args)
                :endpoint (chat-ollama--origin)
                :profile-id chat-ollama-profile-id :log-file log-file
                :readiness 'pending :models nil
                :started-at now :updated-at now :last-error nil))
    (chat-ollama--save-state)
    (set-process-sentinel process #'chat-ollama--process-sentinel)
    (setq chat-ollama--readiness-deadline
          (+ (float-time) chat-ollama-startup-timeout))
    (chat-ollama--poll-readiness)))

(defun chat-ollama--poll-readiness ()
  "Probe a launching managed runtime and schedule the next bounded poll."
  (chat-ollama--probe
   (lambda (result models detail)
     (cond
      ((eq result 'ready)
       (chat-ollama--cancel-readiness-timer)
       (chat-ollama--register-provider models)
       (chat-ollama--ensure-profile)
       (chat-ollama--set-state
        :status 'ready :readiness 'ready :models models :last-error nil)
       (chat-ollama--finish-launch
        (format "Ollama managed runtime is ready at %s (%d model%s)"
                (chat-ollama--origin) (length models)
                (if (= (length models) 1) "" "s"))))
      ((or (not (chat-ollama--owned-process-live-p))
           (>= (float-time) chat-ollama--readiness-deadline))
       (chat-ollama--cancel-readiness-timer)
       (chat-ollama--set-state
        :status 'failed :readiness 'failed
        :last-error (or detail "Ollama readiness timed out"))
       (chat-ollama--stop-owned-process nil)
       (chat-ollama--finish-launch
        (format "Ollama managed runtime did not become ready: %s"
                (or detail "startup timeout"))))
      (t
       (setq chat-ollama--readiness-timer
             (run-at-time 0.5 nil #'chat-ollama--poll-readiness)))))))

(defun chat-ollama--callback (callback message)
  "Send MESSAGE to CALLBACK, or to the minibuffer when CALLBACK is nil."
  (funcall (or callback #'message) message))

;;;###autoload
(defun chat-ollama-launch (&optional callback)
  "Asynchronously launch a managed Ollama runtime and call CALLBACK."
  (interactive)
  (condition-case err
      (progn
        (chat-ollama-reconcile)
        (cond
         ((and chat-ollama--state
               (chat-ollama--owned-process-live-p chat-ollama--state))
          (chat-ollama--callback
           callback
           (format "Ollama managed runtime already exists: %s (PID %d)"
                   (plist-get chat-ollama--state :status)
                   (plist-get chat-ollama--state :pid))))
         (chat-ollama--launch-callback
          (chat-ollama--callback callback "Ollama launch is already in progress"))
         (t
          (setq chat-ollama--launch-callback (or callback #'message))
          (chat-ollama--probe
           (lambda (result models detail)
             (pcase result
               ('absent
                (condition-case launch-error
                    (chat-ollama--launch-process)
                  (error
                   (chat-ollama--finish-launch
                    (format "Ollama launch failed: %s"
                            (error-message-string launch-error))))))
               ('ready
                (chat-ollama--register-provider models)
                (chat-ollama--ensure-profile)
                (chat-ollama--finish-launch
                 (format "Ollama endpoint is already served by an external process; it was not adopted: %s"
                         (chat-ollama--origin))))
               ('reachable
                (chat-ollama--finish-launch
                 (format "Ollama launch refused because another listener owns %s: %s"
                         (chat-ollama--origin) (or detail "unexpected response"))))
               (_
                (chat-ollama--finish-launch
                 (format "Ollama launch refused because endpoint absence could not be proven: %s"
                         (or detail "probe failed"))))))))))
    (error
     (chat-ollama--callback callback
                            (format "Ollama launch failed: %s"
                                    (error-message-string err))))))

(defun chat-ollama--state-summary (state readiness models detail)
  "Return status text from STATE and probe READINESS, MODELS and DETAIL."
  (cond
   ((and state (chat-ollama--owned-process-live-p state))
    (format "Ollama managed runtime: %s, PID %d, API %s, %d model%s"
            (plist-get state :status) (plist-get state :pid) readiness
            (length models) (if (= (length models) 1) "" "s")))
   ((eq readiness 'ready)
    (format "Ollama external runtime: ready at %s, %d model%s; chat.el owns no process"
            (chat-ollama--origin) (length models)
            (if (= (length models) 1) "" "s")))
   ((eq readiness 'absent)
    (format "Ollama runtime: unavailable at %s" (chat-ollama--origin)))
   (t
    (format "Ollama runtime probe failed at %s: %s"
            (chat-ollama--origin) (or detail readiness)))))

;;;###autoload
(defun chat-ollama-status (&optional callback)
  "Asynchronously report Ollama ownership and API readiness to CALLBACK."
  (interactive)
  (condition-case err
      (let ((state (chat-ollama-reconcile)))
        (chat-ollama--probe
         (lambda (result models detail)
           (when (eq result 'ready)
             (chat-ollama--register-provider models)
             (chat-ollama--ensure-profile))
           (chat-ollama--callback
            callback (chat-ollama--state-summary state result models detail)))))
    (error
     (chat-ollama--callback callback
                            (format "Ollama status failed: %s"
                                    (error-message-string err))))))

(defun chat-ollama--finish-stop (message)
  "Deliver managed stop MESSAGE once."
  (when (timerp chat-ollama--stop-timer)
    (cancel-timer chat-ollama--stop-timer))
  (setq chat-ollama--stop-timer nil
        chat-ollama--stop-deadline nil
        chat-ollama--stop-forced-p nil)
  (when-let ((callback chat-ollama--stop-callback))
    (setq chat-ollama--stop-callback nil)
    (funcall callback message)))

(defun chat-ollama--stop-owned-process (&optional callback)
  "Stop the exact persisted managed process asynchronously."
  (unless (chat-ollama--owned-process-live-p)
    (signal 'chat-ollama-ownership-conflict
            '("Persisted process identity does not match a live process")))
  (setq chat-ollama--stop-callback (or callback chat-ollama--stop-callback #'message)
        chat-ollama--stop-forced-p nil)
  (chat-ollama--set-state :status 'stopping)
  (signal-process (plist-get chat-ollama--state :pid) 'SIGTERM)
  (setq chat-ollama--stop-deadline (+ (float-time) chat-ollama-stop-timeout))
  (chat-ollama--poll-stop))

(defun chat-ollama--poll-stop ()
  "Poll asynchronous managed shutdown and force only the same owned process."
  (cond
   ((not (chat-ollama--owned-process-live-p))
    (chat-ollama--set-state
     :status 'stopped :readiness 'stopped :pid nil
     :process-start nil :process-args nil :last-error nil)
    (chat-ollama--finish-stop "Ollama managed runtime stopped"))
   ((and (>= (float-time) chat-ollama--stop-deadline)
         (not chat-ollama--stop-forced-p))
    (setq chat-ollama--stop-forced-p t
          chat-ollama--stop-deadline (+ (float-time) 1))
    (signal-process (plist-get chat-ollama--state :pid) 'SIGKILL)
    (setq chat-ollama--stop-timer
          (run-at-time 0.1 nil #'chat-ollama--poll-stop)))
   ((>= (float-time) chat-ollama--stop-deadline)
    (chat-ollama--set-state
     :status 'failed :readiness 'failed
     :last-error "Owned Ollama process did not exit after SIGKILL")
    (chat-ollama--finish-stop
     "Ollama stop failed: the exact owned process did not exit after SIGKILL"))
   (t
    (setq chat-ollama--stop-timer
          (run-at-time 0.1 nil #'chat-ollama--poll-stop)))))

;;;###autoload
(defun chat-ollama-stop (&optional callback)
  "Asynchronously stop only the exact managed Ollama process chat.el owns."
  (interactive)
  (condition-case err
      (let ((state (chat-ollama-reconcile)))
        (if (not (and state (plist-get state :pid)))
            (chat-ollama--callback callback
                                   "No managed Ollama process is running; external runtimes are never stopped")
          (chat-ollama--stop-owned-process callback)))
    (error
     (chat-ollama--callback callback
                            (format "Ollama stop refused: %s"
                                    (error-message-string err))))))

(defun chat-ollama-shutdown-owned-process ()
  "Ask only the managed process started by this Emacs instance to terminate."
  (when (and (process-live-p chat-ollama--process)
             (chat-ollama--owned-process-live-p))
    (set-process-query-on-exit-flag chat-ollama--process nil)
    (ignore-errors
      (signal-process (process-id chat-ollama--process) 'SIGTERM))))

(add-hook 'kill-emacs-hook #'chat-ollama-shutdown-owned-process)

;; Registration is inert until a configured or discovered model exists.
(chat-ollama--register-provider)

(provide 'chat-ollama-runtime)
;;; chat-ollama-runtime.el ends here
