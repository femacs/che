;;; che-ollama-runtime.el --- Explicit Ollama connection and ownership -*- lexical-binding: t; -*-

;; Copyright (C) 2026 che contributors
;; License: 1PL (One Public License) - https://license.pub/1pl/

;;; Commentary:

;; Ollama may be external or managed.  A managed process is stopped only when
;; its persisted PID, start time and command line still identify the process
;; che launched.  Endpoint probes and shutdown polling are asynchronous.

;;; Code:

(require 'cl-lib)
(require 'json)
(require 'seq)
(require 'subr-x)
(require 'url)
(require 'url-http)
(require 'url-parse)
(require 'che-llm)
(require 'che-connection-profile)

(defgroup che-ollama nil
  "External and managed Ollama runtimes."
  :group 'che-llm)

(defcustom che-ollama-endpoint "http://127.0.0.1:11434"
  "Ollama API origin used by external and managed modes."
  :type 'string
  :group 'che-ollama)

(defcustom che-ollama-executable "ollama"
  "Ollama executable name or absolute path."
  :type 'string
  :group 'che-ollama)

(defcustom che-ollama-default-model nil
  "Preferred installed Ollama model, or nil to use the first discovered model."
  :type '(choice (const :tag "First discovered model" nil) string)
  :group 'che-ollama)

(defcustom che-ollama-startup-timeout 30
  "Seconds to wait asynchronously for a managed runtime to become ready."
  :type 'number
  :group 'che-ollama)

(defcustom che-ollama-probe-timeout 3
  "Seconds before an individual asynchronous readiness probe expires."
  :type 'number
  :group 'che-ollama)

(defcustom che-ollama-stop-timeout 5
  "Seconds to wait before force-stopping an owned process."
  :type 'number
  :group 'che-ollama)

(defcustom che-ollama-state-file
  (expand-file-name "ollama-runtime.json" (expand-file-name "~/.che/"))
  "Strict private record for the managed Ollama runtime."
  :type 'file
  :group 'che-ollama)

(defcustom che-ollama-log-directory
  (expand-file-name "runtime/" (expand-file-name "~/.che/"))
  "Directory for bounded managed-runtime logs."
  :type 'directory
  :group 'che-ollama)

(defcustom che-ollama-log-max-bytes (* 128 1024)
  "Maximum bytes retained in a managed Ollama log."
  :type 'integer
  :group 'che-ollama)

(defconst che-ollama-profile-id "ollama-local")
(defconst che-ollama--state-max-bytes (* 512 1024))
(defconst che-ollama--probe-max-bytes (* 1024 1024))
(defconst che-ollama--statuses
  '(launching ready detached stopping stopped failed))
(defconst che-ollama--readiness-values
  '(pending ready unavailable failed stopped))
(defconst che-ollama--state-fields
  '(runtimeId ownerInstance mode status executable argv
                  environmentKeys pid processStart processArgs endpoint profileId
                  logFile readiness models startedAt updatedAt lastError))
(defconst che-ollama--environment-allowlist
  '("HOME" "TMPDIR" "PATH" "LANG" "LC_ALL"
    "OLLAMA_MODELS" "OLLAMA_KEEP_ALIVE" "OLLAMA_MAX_LOADED_MODELS"
    "OLLAMA_NUM_PARALLEL" "OLLAMA_MAX_QUEUE" "OLLAMA_ORIGINS"
    "OLLAMA_DEBUG" "OLLAMA_FLASH_ATTENTION" "OLLAMA_KV_CACHE_TYPE"
    "OLLAMA_NOHISTORY"))

(define-error 'che-ollama-error "Ollama runtime error")
(define-error 'che-ollama-ownership-conflict
  "Ollama endpoint or process is not owned by che" 'che-ollama-error)
(define-error 'che-ollama-invalid-state
  "Invalid persisted Ollama runtime state" 'che-ollama-error)

(defvar che-ollama--instance-id
  (format "%s-%d-%s" (system-name) (emacs-pid)
          (substring (secure-hash 'sha256
                                  (format "%s:%s:%s" (current-time)
                                          (emacs-pid) (random)))
                     0 16)))
(defvar che-ollama--state nil)
(defvar che-ollama--process nil)
(defvar che-ollama--readiness-timer nil)
(defvar che-ollama--readiness-deadline nil)
(defvar che-ollama--launch-callback nil)
(defvar che-ollama--stop-timer nil)
(defvar che-ollama--stop-deadline nil)
(defvar che-ollama--stop-forced-p nil)
(defvar che-ollama--stop-callback nil)
(defvar che-ollama--models nil)
(defvar che-ollama--log-flush-timer nil)

(defun che-ollama--timestamp ()
  "Return current Unix time in milliseconds."
  (round (* 1000 (float-time))))

(defun che-ollama--bounded-string (value limit)
  "Return VALUE as a single-line string bounded to LIMIT characters."
  (when value
    (truncate-string-to-width
     (replace-regexp-in-string "[\r\n]+" " " (format "%s" value))
     limit nil nil t)))

(defun che-ollama--origin ()
  "Validate and return the configured Ollama API origin."
  (let* ((endpoint (replace-regexp-in-string "/+\\'" "" che-ollama-endpoint))
         (url (url-generic-parse-url endpoint))
         (scheme (downcase (or (url-type url) "")))
         (host (url-host url))
         (path (or (url-filename url) "")))
    (unless (and (member scheme '("http" "https"))
                 (stringp host) (not (string-empty-p host))
                 (member path '("" "/"))
                 (null (url-user url)) (null (url-password url)))
      (signal 'che-ollama-error
              '("Ollama endpoint must be an HTTP(S) origin without credentials or a path")))
    endpoint))

(defun che-ollama--managed-host ()
  "Return HOST:PORT for a loopback managed endpoint, or signal."
  (let* ((origin (che-ollama--origin))
         (url (url-generic-parse-url origin))
         (host (downcase (url-host url)))
         (port (or (url-port url) 11434)))
    (unless (and (string= (url-type url) "http")
                 (member host '("127.0.0.1" "localhost" "::1")))
      (signal 'che-ollama-error
              '("Managed Ollama requires a local HTTP loopback endpoint")))
    (if (string-match-p ":" host)
        (format "[%s]:%d" host port)
      (format "%s:%d" host port))))

(defun che-ollama--openai-endpoint ()
  "Return the OpenAI-compatible endpoint for the configured origin."
  (concat (che-ollama--origin) "/v1"))

(cl-defun che-ollama--register-provider
    (&optional (models nil models-supplied-p))
  "Register the no-auth Ollama provider using discovered MODELS."
  (when models-supplied-p
    (setq che-ollama--models
          (delete-dups
           (seq-filter (lambda (model)
                         (che-ollama--bounded-persisted-string-p model 512))
                       models))))
  (let* ((models (or che-ollama--models
                     (and che-ollama-default-model
                          (list che-ollama-default-model))))
         (model (if (and che-ollama-default-model
                         (member che-ollama-default-model models))
                    che-ollama-default-model
                  (car models))))
    (che-llm-register-openai-compatible-provider
     'ollama "Ollama" (che-ollama--openai-endpoint) model
     :auth-required nil
     :models models
     :capabilities-source 'static
     :capabilities
     '(:stream t :tools unknown :tool-choice unknown :reasoning unknown
       :input-modalities unknown :structured-output unknown
       :supported-options (:temperature :max-tokens)))))

(defun che-ollama--stored (data key)
  "Return KEY from decoded DATA."
  (cdr (assq key data)))

(defun che-ollama--decode-enum (value allowed field)
  "Decode persisted VALUE from ALLOWED symbols for FIELD."
  (or (and (stringp value)
           (seq-find (lambda (candidate)
                       (string= value (symbol-name candidate)))
                     allowed))
      (signal 'che-ollama-invalid-state
              (list (format "Ollama runtime field %s is invalid" field)))))

(defun che-ollama--bounded-persisted-string-p (value limit &optional nullable)
  "Return non-nil when VALUE is a bounded single-line string.

LIMIT is the maximum character count.  NULLABLE permits nil."
  (or (and nullable (null value))
      (and (stringp value)
           (not (string-empty-p value))
           (<= (length value) limit)
           (not (string-match-p "[\r\n]" value)))))

(defun che-ollama--valid-string-list-p (values limit count-limit)
  "Return non-nil for bounded unique string VALUES.

Each value is limited to LIMIT characters and the list to COUNT-LIMIT items."
  (and (listp values)
       (<= (length values) count-limit)
       (= (length values) (length (delete-dups (copy-sequence values))))
       (seq-every-p
        (lambda (value)
          (che-ollama--bounded-persisted-string-p value limit))
        values)))

(defun che-ollama--path-under-directory-p (file directory)
  "Return non-nil when normalized absolute FILE is under DIRECTORY."
  (string-prefix-p
   (file-name-as-directory (expand-file-name directory))
   (expand-file-name file)))

(defun che-ollama--validate-fields (data)
  "Require strict persisted Ollama runtime DATA fields."
  (unless (and (listp data)
               (seq-every-p (lambda (entry) (consp entry)) data)
               (= (length data) (length che-ollama--state-fields))
               (seq-every-p (lambda (field) (assq field data))
                            che-ollama--state-fields)
               (seq-every-p (lambda (entry)
                              (memq (car entry) che-ollama--state-fields))
                            data))
    (signal 'che-ollama-invalid-state '("Ollama runtime state has invalid fields")))
  data)

(defun che-ollama--validate-state (state)
  "Validate internal runtime STATE and return it."
  (unless (and (listp state)
               (stringp (plist-get state :runtime-id))
               (che-ollama--bounded-persisted-string-p
                (plist-get state :runtime-id) 128)
               (che-ollama--bounded-persisted-string-p
                (plist-get state :owner-instance) 256)
               (eq (plist-get state :mode) 'managed)
               (memq (plist-get state :status)
                     che-ollama--statuses)
               (che-ollama--bounded-persisted-string-p
                (plist-get state :executable) 4096)
               (equal (plist-get state :argv) '("serve"))
               (che-ollama--valid-string-list-p
                (plist-get state :environment-keys) 64
                (1+ (length che-ollama--environment-allowlist)))
               (seq-every-p
                (lambda (name)
                  (member name (cons "OLLAMA_HOST"
                                     che-ollama--environment-allowlist)))
                (plist-get state :environment-keys))
               (or (null (plist-get state :pid))
                   (and (integerp (plist-get state :pid))
                        (> (plist-get state :pid) 0)))
               (or (null (plist-get state :process-start))
                   (che-ollama--bounded-persisted-string-p
                    (plist-get state :process-start) 256))
               (or (null (plist-get state :process-args))
                   (che-ollama--bounded-persisted-string-p
                    (plist-get state :process-args) 8192))
               (che-ollama--bounded-persisted-string-p
                (plist-get state :endpoint) 2048)
               (equal (plist-get state :profile-id) che-ollama-profile-id)
               (che-ollama--bounded-persisted-string-p
                (plist-get state :log-file) 4096)
               (file-name-absolute-p (plist-get state :log-file))
               (che-ollama--path-under-directory-p
                (plist-get state :log-file) che-ollama-log-directory)
               (memq (plist-get state :readiness)
                     che-ollama--readiness-values)
               (che-ollama--valid-string-list-p
                (plist-get state :models) 512 256)
               (and (integerp (plist-get state :started-at))
                    (>= (plist-get state :started-at) 0))
               (and (integerp (plist-get state :updated-at))
                    (>= (plist-get state :updated-at)
                        (plist-get state :started-at)))
               (or (null (plist-get state :last-error))
                   (che-ollama--bounded-persisted-string-p
                    (plist-get state :last-error) 1024)))
    (signal 'che-ollama-invalid-state '("Ollama runtime state is invalid")))
  state)

(defun che-ollama--state-to-alist (state)
  "Return strict JSON-safe representation of STATE."
  `((runtimeId . ,(plist-get state :runtime-id))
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

(defun che-ollama--alist-to-state (data)
  "Decode strict persisted DATA into internal runtime state."
  (che-ollama--validate-fields data)
  (che-ollama--validate-state
   (list :runtime-id (che-ollama--stored data 'runtimeId)
         :owner-instance (che-ollama--stored data 'ownerInstance)
         :mode (che-ollama--decode-enum
                (che-ollama--stored data 'mode) '(managed) 'mode)
         :status (che-ollama--decode-enum
                  (che-ollama--stored data 'status)
                  che-ollama--statuses 'status)
         :executable (che-ollama--stored data 'executable)
         :argv (append (che-ollama--stored data 'argv) nil)
         :environment-keys (append (che-ollama--stored data 'environmentKeys) nil)
         :pid (che-ollama--stored data 'pid)
         :process-start (che-ollama--stored data 'processStart)
         :process-args (che-ollama--stored data 'processArgs)
         :endpoint (che-ollama--stored data 'endpoint)
         :profile-id (che-ollama--stored data 'profileId)
         :log-file (che-ollama--stored data 'logFile)
         :readiness (che-ollama--decode-enum
                     (che-ollama--stored data 'readiness)
                     che-ollama--readiness-values 'readiness)
         :models (append (che-ollama--stored data 'models) nil)
         :started-at (che-ollama--stored data 'startedAt)
         :updated-at (che-ollama--stored data 'updatedAt)
         :last-error (che-ollama--stored data 'lastError))))

(defun che-ollama--save-state ()
  "Atomically persist the current managed runtime state."
  (che-ollama--validate-state che-ollama--state)
  (let* ((file (expand-file-name che-ollama-state-file))
         (directory (file-name-directory file))
         temporary)
    (make-directory directory t)
    (setq temporary (make-temp-file (expand-file-name ".ollama-runtime-" directory)))
    (unwind-protect
        (progn
          (set-file-modes temporary #o600)
          (with-temp-file temporary
            (insert (json-encode (che-ollama--state-to-alist
                                  che-ollama--state))
                    "\n"))
          (rename-file temporary file t)
          (setq temporary nil))
      (when (and temporary (file-exists-p temporary))
        (delete-file temporary)))))

(defun che-ollama--load-state ()
  "Load and return the strict managed runtime state, or nil."
  (setq che-ollama--state
        (when (file-readable-p che-ollama-state-file)
          (when (> (file-attribute-size (file-attributes che-ollama-state-file))
                   che-ollama--state-max-bytes)
            (signal 'che-ollama-invalid-state
                    '("Ollama runtime state file is too large")))
          (let ((json-object-type 'alist)
                (json-array-type 'list)
                (json-key-type 'symbol)
                (json-false nil))
            (che-ollama--alist-to-state
             (json-read-file che-ollama-state-file))))))

(defun che-ollama--set-state (&rest values)
  "Replace fields in runtime state with plist VALUES and persist."
  (while values
    (setq che-ollama--state
          (plist-put che-ollama--state (pop values) (pop values))))
  (setq che-ollama--state
        (plist-put che-ollama--state :updated-at (che-ollama--timestamp)))
  (che-ollama--save-state)
  che-ollama--state)

(defun che-ollama--process-fingerprint (pid)
  "Return stable local process identity facts for PID, or nil."
  (when-let ((attributes (ignore-errors (process-attributes pid))))
    (list :start (format "%S" (alist-get 'start attributes))
          :args (or (alist-get 'args attributes) ""))))

(defun che-ollama--owned-process-live-p (&optional state)
  "Return non-nil when STATE still identifies the exact live process."
  (let* ((state (or state che-ollama--state))
         (pid (and state (plist-get state :pid)))
         (fingerprint (and pid (che-ollama--process-fingerprint pid))))
    (and fingerprint
         (equal (plist-get fingerprint :start)
                (plist-get state :process-start))
         (equal (plist-get fingerprint :args)
                (plist-get state :process-args)))))

(defun che-ollama-reconcile ()
  "Reconcile persisted process identity without signaling or killing anything."
  (interactive)
  (let ((state (che-ollama--load-state)))
    (when (and state (plist-get state :pid))
      (if (che-ollama--owned-process-live-p state)
          (unless (eq (plist-get state :owner-instance) che-ollama--instance-id)
            (che-ollama--set-state :status 'detached))
        (che-ollama--set-state
         :status 'stopped :readiness 'stopped :pid nil
         :process-start nil :process-args nil
         :last-error "Persisted managed process is no longer running")))
    che-ollama--state))

(defun che-ollama--probe-error-kind (error-value)
  "Classify URL ERROR-VALUE as absent or an uncertain transport error."
  (let ((text (downcase (format "%S" error-value))))
    (if (string-match-p
         "connection refused\\|failed to connect\\|connection-failed"
         text)
        'absent
      'error)))

(defun che-ollama--parse-probe-buffer ()
  "Return (RESULT MODELS DETAIL) from the current URL response buffer."
  (let ((status (and (boundp 'url-http-response-status)
                     url-http-response-status)))
    (if (not (and (integerp status) (= status 200)))
        (list 'reachable nil (format "HTTP %s" (or status "unknown")))
      (goto-char (or (and (boundp 'url-http-end-of-headers)
                          url-http-end-of-headers)
                     (point-min)))
      (if (> (- (point-max) (point)) che-ollama--probe-max-bytes)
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
                  (che-ollama--bounded-persisted-string-p model 512))
                models)
               256)))
          (if document
              (list 'ready bounded nil)
            (list 'reachable nil
                  "Ollama readiness response was not valid JSON")))))))

(defun che-ollama--probe (callback)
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
                   (concat (che-ollama--origin) "/api/tags")
                   (lambda (status)
                     (unwind-protect
                         (if-let ((transport-error (plist-get status :error)))
                             (finish (che-ollama--probe-error-kind transport-error)
                                     nil (che-ollama--bounded-string transport-error 256))
                           (pcase-let ((`(,result ,models ,detail)
                                        (che-ollama--parse-probe-buffer)))
                             (finish result models detail)))
                       (when (buffer-live-p (current-buffer))
                         (kill-buffer (current-buffer)))))
                   nil t t))
            (setq timeout
                  (run-at-time
                   che-ollama-probe-timeout nil
                   (lambda ()
                     (when (buffer-live-p request) (kill-buffer request))
                     (finish 'error nil "Ollama readiness probe timed out")))))
        (error
         (finish (che-ollama--probe-error-kind err) nil
                 (che-ollama--bounded-string (error-message-string err) 256)))))))

(defun che-ollama--ensure-profile ()
  "Create or refresh the Ollama provider connection profile."
  (let* ((endpoint (che-ollama--openai-endpoint))
         (tls-policy (if (string-prefix-p "https://" endpoint)
                         'verify
                       'plain))
         (profile (che-connection-profile-get che-ollama-profile-id nil)))
    (if profile
        (progn
          (unless (and (eq (che-connection-profile-provider profile) 'ollama)
                       (eq (che-connection-profile-protocol profile) 'openai))
            (signal 'che-ollama-error
                    '("Existing Ollama profile has a different provider identity")))
          (unless (equal endpoint (che-connection-profile-endpoint profile))
            (setq profile
                  (che-connection-profile-update
                   che-ollama-profile-id
                   (che-connection-profile-revision profile)
                   :endpoint endpoint :tls-policy tls-policy))))
      (setq profile
            (che-connection-profile-create
             che-ollama-profile-id 'ollama 'openai endpoint
             :proxy-mode 'direct :tls-policy tls-policy
             :connect-timeout che-ollama-probe-timeout
             :request-timeout 600)))
    (che-connection-profile-bind-provider 'ollama che-ollama-profile-id)
    profile))

(defun che-ollama--redact-log (text)
  "Return bounded runtime log TEXT with credential-shaped values redacted."
  (let ((text (replace-regexp-in-string
               "\\([Bb]earer[[:space:]]+\\)[^[:space:]\r\n]+"
               "\\1[REDACTED]" text)))
    (replace-regexp-in-string
     "\\bsk-[A-Za-z0-9_-]+" "[REDACTED]" text)))

(defun che-ollama--write-log (process chunk)
  "Append CHUNK to PROCESS buffer and schedule one bounded private flush."
  (when-let ((buffer (process-buffer process)))
    (when (buffer-live-p buffer)
      (with-current-buffer buffer
        (let ((inhibit-read-only t))
          (goto-char (point-max))
          (insert (che-ollama--redact-log chunk))
          (when (> (buffer-size) che-ollama-log-max-bytes)
            (delete-region (point-min)
                           (- (point-max) che-ollama-log-max-bytes)))))))
  (unless (timerp che-ollama--log-flush-timer)
    (setq che-ollama--log-flush-timer
          (run-at-time 0.25 nil #'che-ollama--flush-log process))))

(defun che-ollama--cancel-log-flush ()
  "Cancel a pending managed-runtime log flush."
  (when (timerp che-ollama--log-flush-timer)
    (cancel-timer che-ollama--log-flush-timer))
  (setq che-ollama--log-flush-timer nil))

(defun che-ollama--flush-log (&optional process)
  "Atomically flush the bounded log buffer for PROCESS."
  (che-ollama--cancel-log-flush)
  (let* ((process (or process che-ollama--process))
         (buffer (and (processp process) (process-buffer process)))
         (file (and che-ollama--state
                    (plist-get che-ollama--state :log-file)))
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

(defun che-ollama--finish-launch (message)
  "Deliver managed launch MESSAGE once."
  (when-let ((callback che-ollama--launch-callback))
    (setq che-ollama--launch-callback nil)
    (funcall callback message)))

(defun che-ollama--cancel-readiness-timer ()
  "Cancel the managed readiness poll timer."
  (when (timerp che-ollama--readiness-timer)
    (cancel-timer che-ollama--readiness-timer))
  (setq che-ollama--readiness-timer nil
        che-ollama--readiness-deadline nil))

(defun che-ollama--process-sentinel (process event)
  "Record managed PROCESS lifecycle EVENT."
  (when (and (eq process che-ollama--process)
             (not (process-live-p process)))
    (che-ollama--flush-log process)
    (che-ollama--cancel-readiness-timer)
    (let ((stopping (eq (plist-get che-ollama--state :status) 'stopping)))
      (che-ollama--set-state
       :status (if stopping 'stopped 'failed)
       :readiness (if stopping 'stopped 'failed)
       :pid nil :process-start nil :process-args nil
       :last-error (unless stopping (che-ollama--bounded-string event 256)))
      (unless stopping
        (che-ollama--finish-launch
         (format "Ollama managed runtime exited before readiness: %s"
                 (string-trim event)))))))

(defun che-ollama--environment ()
  "Return the explicit environment for the managed Ollama process."
  (let (result)
    (dolist (name che-ollama--environment-allowlist)
      (when-let ((value (getenv name)))
        (push (concat name "=" value) result)))
    (push (concat "OLLAMA_HOST=" (che-ollama--managed-host)) result)
    (nreverse result)))

(defun che-ollama--launch-process ()
  "Start one managed Ollama process and begin asynchronous readiness polling."
  (let* ((executable (or (executable-find che-ollama-executable)
                         (and (file-executable-p che-ollama-executable)
                              (expand-file-name che-ollama-executable))))
         (runtime-id (format "ollama-%d-%s" (che-ollama--timestamp)
                             (substring (secure-hash 'sha256
                                                     (format "%s" (random)))
                                        0 8)))
         (log-file (expand-file-name (concat runtime-id ".log")
                                     che-ollama-log-directory))
         (buffer (generate-new-buffer (format " *%s*" runtime-id)))
         process fingerprint now)
    (unless executable
      (signal 'che-ollama-error
              (list (format "Ollama executable was not found: %s"
                            che-ollama-executable))))
    (make-directory che-ollama-log-directory t)
    (let ((process-environment (che-ollama--environment)))
      (setq process
            (make-process
             :name runtime-id :buffer buffer
             :command (list executable "serve")
             :connection-type 'pipe :noquery t
             :filter #'che-ollama--write-log)))
    (setq che-ollama--process process
          fingerprint (che-ollama--process-fingerprint (process-id process)))
    (unless (and (process-live-p process) fingerprint)
      (when (buffer-live-p buffer)
        (kill-buffer buffer))
      (signal 'che-ollama-error
              '("Ollama process exited before its identity could be recorded")))
    (setq now (che-ollama--timestamp)
          che-ollama--state
          (list :runtime-id runtime-id :owner-instance che-ollama--instance-id
                :mode 'managed :status 'launching :executable executable
                :argv '("serve")
                :environment-keys
                (sort (cons "OLLAMA_HOST"
                            (copy-sequence che-ollama--environment-allowlist))
                      #'string<)
                :pid (process-id process)
                :process-start (plist-get fingerprint :start)
                :process-args (plist-get fingerprint :args)
                :endpoint (che-ollama--origin)
                :profile-id che-ollama-profile-id :log-file log-file
                :readiness 'pending :models nil
                :started-at now :updated-at now :last-error nil))
    (che-ollama--save-state)
    (set-process-sentinel process #'che-ollama--process-sentinel)
    (setq che-ollama--readiness-deadline
          (+ (float-time) che-ollama-startup-timeout))
    (che-ollama--poll-readiness)))

(defun che-ollama--poll-readiness ()
  "Probe a launching managed runtime and schedule the next bounded poll."
  (che-ollama--probe
   (lambda (result models detail)
     (cond
      ((eq result 'ready)
       (che-ollama--cancel-readiness-timer)
       (che-ollama--register-provider models)
       (che-ollama--ensure-profile)
       (che-ollama--set-state
        :status 'ready :readiness 'ready :models models :last-error nil)
       (che-ollama--finish-launch
        (format "Ollama managed runtime is ready at %s (%d model%s)"
                (che-ollama--origin) (length models)
                (if (= (length models) 1) "" "s"))))
      ((or (not (che-ollama--owned-process-live-p))
           (>= (float-time) che-ollama--readiness-deadline))
       (che-ollama--cancel-readiness-timer)
       (che-ollama--set-state
        :status 'failed :readiness 'failed
        :last-error (or detail "Ollama readiness timed out"))
       (che-ollama--stop-owned-process nil)
       (che-ollama--finish-launch
        (format "Ollama managed runtime did not become ready: %s"
                (or detail "startup timeout"))))
      (t
       (setq che-ollama--readiness-timer
             (run-at-time 0.5 nil #'che-ollama--poll-readiness)))))))

(defun che-ollama--callback (callback message)
  "Send MESSAGE to CALLBACK, or to the minibuffer when CALLBACK is nil."
  (funcall (or callback #'message) message))

;;;###autoload
(defun che-ollama-launch (&optional callback)
  "Asynchronously launch a managed Ollama runtime and call CALLBACK."
  (interactive)
  (condition-case err
      (progn
        (che-ollama-reconcile)
        (cond
         ((and che-ollama--state
               (che-ollama--owned-process-live-p che-ollama--state))
          (che-ollama--callback
           callback
           (format "Ollama managed runtime already exists: %s (PID %d)"
                   (plist-get che-ollama--state :status)
                   (plist-get che-ollama--state :pid))))
         (che-ollama--launch-callback
          (che-ollama--callback callback "Ollama launch is already in progress"))
         (t
          (setq che-ollama--launch-callback (or callback #'message))
          (che-ollama--probe
           (lambda (result models detail)
             (pcase result
               ('absent
                (condition-case launch-error
                    (che-ollama--launch-process)
                  (error
                   (che-ollama--finish-launch
                    (format "Ollama launch failed: %s"
                            (error-message-string launch-error))))))
               ('ready
                (che-ollama--register-provider models)
                (che-ollama--ensure-profile)
                (che-ollama--finish-launch
                 (format "Ollama endpoint is already served by an external process; it was not adopted: %s"
                         (che-ollama--origin))))
               ('reachable
                (che-ollama--finish-launch
                 (format "Ollama launch refused because another listener owns %s: %s"
                         (che-ollama--origin) (or detail "unexpected response"))))
               (_
                (che-ollama--finish-launch
                 (format "Ollama launch refused because endpoint absence could not be proven: %s"
                         (or detail "probe failed"))))))))))
    (error
     (che-ollama--callback callback
                            (format "Ollama launch failed: %s"
                                    (error-message-string err))))))

(defun che-ollama--state-summary (state readiness models detail)
  "Return status text from STATE and probe READINESS, MODELS and DETAIL."
  (cond
   ((and state (che-ollama--owned-process-live-p state))
    (format "Ollama managed runtime: %s, PID %d, API %s, %d model%s"
            (plist-get state :status) (plist-get state :pid) readiness
            (length models) (if (= (length models) 1) "" "s")))
   ((eq readiness 'ready)
    (format "Ollama external runtime: ready at %s, %d model%s; che owns no process"
            (che-ollama--origin) (length models)
            (if (= (length models) 1) "" "s")))
   ((eq readiness 'absent)
    (format "Ollama runtime: unavailable at %s" (che-ollama--origin)))
   (t
    (format "Ollama runtime probe failed at %s: %s"
            (che-ollama--origin) (or detail readiness)))))

;;;###autoload
(defun che-ollama-status (&optional callback)
  "Asynchronously report Ollama ownership and API readiness to CALLBACK."
  (interactive)
  (condition-case err
      (let ((state (che-ollama-reconcile)))
        (che-ollama--probe
         (lambda (result models detail)
           (when (eq result 'ready)
             (che-ollama--register-provider models)
             (che-ollama--ensure-profile))
           (che-ollama--callback
            callback (che-ollama--state-summary state result models detail)))))
    (error
     (che-ollama--callback callback
                            (format "Ollama status failed: %s"
                                    (error-message-string err))))))

(defun che-ollama--finish-stop (message)
  "Deliver managed stop MESSAGE once."
  (when (timerp che-ollama--stop-timer)
    (cancel-timer che-ollama--stop-timer))
  (setq che-ollama--stop-timer nil
        che-ollama--stop-deadline nil
        che-ollama--stop-forced-p nil)
  (when-let ((callback che-ollama--stop-callback))
    (setq che-ollama--stop-callback nil)
    (funcall callback message)))

(defun che-ollama--stop-owned-process (&optional callback)
  "Stop the exact persisted managed process asynchronously."
  (unless (che-ollama--owned-process-live-p)
    (signal 'che-ollama-ownership-conflict
            '("Persisted process identity does not match a live process")))
  (setq che-ollama--stop-callback (or callback che-ollama--stop-callback #'message)
        che-ollama--stop-forced-p nil)
  (che-ollama--set-state :status 'stopping)
  (signal-process (plist-get che-ollama--state :pid) 'SIGTERM)
  (setq che-ollama--stop-deadline (+ (float-time) che-ollama-stop-timeout))
  (che-ollama--poll-stop))

(defun che-ollama--poll-stop ()
  "Poll asynchronous managed shutdown and force only the same owned process."
  (cond
   ((not (che-ollama--owned-process-live-p))
    (che-ollama--flush-log che-ollama--process)
    (che-ollama--set-state
     :status 'stopped :readiness 'stopped :pid nil
     :process-start nil :process-args nil :last-error nil)
    (che-ollama--finish-stop "Ollama managed runtime stopped"))
   ((and (>= (float-time) che-ollama--stop-deadline)
         (not che-ollama--stop-forced-p))
    (setq che-ollama--stop-forced-p t
          che-ollama--stop-deadline (+ (float-time) 1))
    (signal-process (plist-get che-ollama--state :pid) 'SIGKILL)
    (setq che-ollama--stop-timer
          (run-at-time 0.1 nil #'che-ollama--poll-stop)))
   ((>= (float-time) che-ollama--stop-deadline)
    (che-ollama--set-state
     :status 'failed :readiness 'failed
     :last-error "Owned Ollama process did not exit after SIGKILL")
    (che-ollama--finish-stop
     "Ollama stop failed: the exact owned process did not exit after SIGKILL"))
   (t
    (setq che-ollama--stop-timer
          (run-at-time 0.1 nil #'che-ollama--poll-stop)))))

;;;###autoload
(defun che-ollama-stop (&optional callback)
  "Asynchronously stop only the exact managed Ollama process che owns."
  (interactive)
  (condition-case err
      (let ((state (che-ollama-reconcile)))
        (if (not (and state (plist-get state :pid)))
            (che-ollama--callback callback
                                   "No managed Ollama process is running; external runtimes are never stopped")
          (che-ollama--stop-owned-process callback)))
    (error
     (che-ollama--callback callback
                            (format "Ollama stop refused: %s"
                                    (error-message-string err))))))

(defun che-ollama-shutdown-owned-process ()
  "Ask only the managed process started by this Emacs instance to terminate."
  (when (and (process-live-p che-ollama--process)
             (che-ollama--owned-process-live-p))
    (set-process-query-on-exit-flag che-ollama--process nil)
    (ignore-errors
      (signal-process (process-id che-ollama--process) 'SIGTERM))))

(add-hook 'kill-emacs-hook #'che-ollama-shutdown-owned-process)

;; Registration is inert until a configured or discovered model exists.
(che-ollama--register-provider)

(provide 'che-ollama-runtime)
;;; che-ollama-runtime.el ends here
