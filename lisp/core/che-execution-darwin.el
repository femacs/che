;;; che-execution-darwin.el --- Capability-tested Darwin isolation -*- lexical-binding: t -*-

;; Copyright (C) 2026 che contributors
;; License: 1PL (One Public License) - https://license.pub/1pl/

;;; Commentary:

;; This backend treats sandbox-exec as a measured platform capability, not as
;; a portable promise.  It is installed only after a bounded probe proves that
;; a deny-default profile is enforced.  Every command gets canonical roots, an
;; explicit environment, a backend-owned timeout and Emacs' separate process
;; group for pipe subprocesses.

;;; Code:

(require 'cl-lib)
(require 'seq)
(require 'subr-x)
(require 'che-execution)

(defgroup che-execution-darwin nil
  "Darwin execution isolation backend."
  :group 'che-execution)

(defcustom che-execution-darwin-probe-timeout 3
  "Maximum seconds allowed for one backend availability probe."
  :type 'number
  :group 'che-execution-darwin)

(defcustom che-execution-darwin-termination-grace 0.2
  "Seconds allowed between process-group TERM and KILL."
  :type 'number
  :group 'che-execution-darwin)

(defconst che-execution-darwin--standard-read-roots
  '("/System" "/Library/Apple" "/Library/Developer"
    "/Library/Java/JavaVirtualMachines" "/Applications/Xcode.app"
    "/bin" "/sbin" "/usr/bin" "/usr/lib" "/usr/libexec" "/usr/share"
    "/usr/local" "/opt/homebrew" "/private/etc/ssl" "/dev")
  "System locations required by ordinary compiler and test processes.")

(defconst che-execution-darwin--rust-command-regexp
  (concat "\\(?:\\`\\|[;&|]\\)[[:space:]]*"
          "\\(?:[[:alnum:]_]+=[^[:space:]]+[[:space:]]+\\)*"
          "\\(?:cargo\\|rustc\\|rustdoc\\|rustup\\)"
          "\\(?:[[:space:]]\\|\\'\\)")
  "Shell command pattern for tools whose location is managed by rustup.")

(defun che-execution-darwin--source-environment (request)
  "Return the effective source environment inherited by REQUEST."
  (or (che-execution-request-environment request) process-environment))

(defun che-execution-darwin--environment-value (request name)
  "Return nonempty NAME from REQUEST's effective environment, if present."
  (when-let* ((entry
               (seq-find
                (lambda (value)
                  (and (stringp value)
                       (string-prefix-p (concat name "=") value)))
                (che-execution-darwin--source-environment request)))
              (value (substring entry (1+ (length name))))
              ((not (string-empty-p value))))
    value))

(defun che-execution-darwin--developer-directory (request)
  "Return REQUEST's existing Xcode developer directory, if available."
  (let ((directory
         (or (che-execution-darwin--environment-value request "DEVELOPER_DIR")
             "/Applications/Xcode.app/Contents/Developer")))
    (and (file-directory-p directory) (file-truename directory))))

(defun che-execution-darwin--rust-command-p (request)
  "Return non-nil when REQUEST invokes a rustup-managed command."
  (seq-some
   (lambda (argument)
     (and (stringp argument)
          (string-match-p che-execution-darwin--rust-command-regexp
                          argument)))
   (che-execution-request-command request)))

(defun che-execution-darwin--rustup-home (request)
  "Return REQUEST's existing rustup home for a Rust command, if any."
  (when (che-execution-darwin--rust-command-p request)
    (let* ((developer-home
            (che-execution-darwin--environment-value request "HOME"))
           (directory
            (or (che-execution-darwin--environment-value request
                                                           "RUSTUP_HOME")
                (and developer-home
                     (expand-file-name ".rustup" developer-home)))))
      (and directory
           (file-directory-p directory)
           (file-truename directory)))))

(defun che-execution-darwin--scheme-string (value)
  "Return VALUE escaped as one sandbox profile string literal."
  (concat "\""
          (replace-regexp-in-string
           "[\\\"]" (lambda (match) (concat "\\" match)) value t t)
          "\""))

(defun che-execution-darwin--subpath-filter (path)
  "Return one sandbox subpath filter for canonical PATH."
  (format "(subpath %s)"
          (che-execution-darwin--scheme-string
           (file-name-as-directory (file-truename path)))))

(defun che-execution-darwin--application-bundle (executable)
  "Return the installed application bundle containing EXECUTABLE, or nil.
Only canonical entrypoints under /Applications grant bundle runtime reads."
  (when (stringp executable)
    (let ((canonical (file-truename executable)))
      (when (string-match "\\`\\(/Applications/.+\\.app\\)/Contents/" canonical)
        (let ((bundle (match-string 1 canonical)))
          (when (file-directory-p bundle) bundle))))))

(defun che-execution-darwin--uv-python-store ()
  "Return the canonical default uv interpreter store."
  (file-name-as-directory
   (file-truename (expand-file-name "~/.local/share/uv/python/"))))

(defun che-execution-darwin--uv-python-runtime (executable)
  "Return the exact managed CPython installation containing EXECUTABLE.
Recognize only the default uv store and its canonical binary layout.  A project
virtualenv may link to that binary; arguments and links escaping the store grant
no authority.  The returned root supplies read-only loader/stdlib resources."
  (when (stringp executable)
    (let* ((canonical (file-truename executable))
           (store (che-execution-darwin--uv-python-store)))
      (when (string-match
             (concat "\\`" (regexp-quote store)
                     "\\(cpython-[[:alnum:]._-]+\\)/bin/python"
                     "\\(?:[0-9]+\\(?:\\.[0-9]+\\)?\\)?\\'")
             canonical)
        (let ((root (expand-file-name (match-string 1 canonical) store)))
          (when (and (file-directory-p root)
                     (file-directory-p (expand-file-name "lib/" root)))
            root))))))

(defun che-execution-darwin--profile (request temp-root &optional executable)
  "Build a deny-default profile for REQUEST, TEMP-ROOT and resolved EXECUTABLE."
  (let* ((standard
          (seq-filter #'file-directory-p
                      che-execution-darwin--standard-read-roots))
         (read-roots
          (delete-dups
           (append (che-execution-request-read-roots request)
                   standard
                   (delq nil (list (che-execution-darwin--developer-directory
                                    request)
                                   (che-execution-darwin--rustup-home request)
                                   (che-execution-darwin--application-bundle
                                    (or executable
                                        (car (che-execution-darwin--program request))))
                                   (che-execution-darwin--uv-python-runtime
                                    (or executable
                                        (car (che-execution-darwin--program request))))
                                   temp-root)))))
         (write-roots
          (delete-dups
           (append (che-execution-request-write-roots request)
                   (list temp-root)))))
    (string-join
     (delq nil
           (list
            "(version 1)"
            "(deny default)"
            "(import \"system.sb\")"
            "(allow process*)"
            "(allow signal)"
            "(allow sysctl-read)"
            "(allow file-read-metadata file-test-existence)"
            (format "(allow file-read* file-test-existence %s)"
                    (mapconcat #'che-execution-darwin--subpath-filter
                               read-roots " "))
            (format "(allow file-write* %s)"
                    (mapconcat #'che-execution-darwin--subpath-filter
                               write-roots " "))
            (and (che-execution-request-network request)
                 "(allow network*)")))
     "")))

(defun che-execution-darwin--environment (request temp-root)
  "Return REQUEST environment filtered to declared keys and TEMP-ROOT."
  (let* ((source (che-execution-darwin--source-environment request))
         (allowed (che-execution-request-environment-keys request))
         (developer-directory
          (che-execution-darwin--developer-directory request))
         (sdk-root
          (and developer-directory
               (expand-file-name
                "Platforms/MacOSX.platform/Developer/SDKs/MacOSX.sdk"
                developer-directory)))
         (rustup-home (che-execution-darwin--rustup-home request))
         result)
    (dolist (entry source)
      (let ((name (and (stringp entry)
                       (car (split-string entry "=")))))
        (when (and name (member name allowed)
                   (not (assoc-string name result t)))
          (push entry result))))
    (setq result
          (delq
           nil
           (append
            (list (concat "HOME=" temp-root)
                  (concat "CFFIXED_USER_HOME=" temp-root)
                  (concat "TMPDIR=" temp-root)
                  (concat "CHAT_EXECUTION_POLICY="
                          (symbol-name (che-execution-request-policy request)))
                  (and developer-directory
                       (concat "DEVELOPER_DIR=" developer-directory))
                  (and (file-directory-p (or sdk-root ""))
                       (concat "SDKROOT=" (file-truename sdk-root)))
                  (and rustup-home (concat "RUSTUP_HOME=" rustup-home)))
            (nreverse
             (cl-remove-if
              (lambda (entry)
                (or (string-prefix-p "HOME=" entry)
                    (string-prefix-p "CFFIXED_USER_HOME=" entry)
                    (string-prefix-p "TMPDIR=" entry)
                    (string-prefix-p "DEVELOPER_DIR=" entry)
                    (string-prefix-p "SDKROOT=" entry)
                    (string-prefix-p "RUSTUP_HOME=" entry)
                    (string-prefix-p "CHAT_EXECUTION_POLICY=" entry)))
              result)))))
    (when developer-directory
      (let* ((developer-paths
              (seq-filter
               #'file-directory-p
               (list
                (expand-file-name "usr/bin" developer-directory)
                (expand-file-name
                 "Toolchains/XcodeDefault.xctoolchain/usr/bin"
                 developer-directory))))
             (path-entry
              (seq-find (lambda (entry) (string-prefix-p "PATH=" entry))
                        result))
             (path-value (and path-entry (substring path-entry 5))))
        (setq result
              (cons (concat "PATH="
                            (string-join
                             (append developer-paths
                                     (and path-value (list path-value)))
                             path-separator))
                    (cl-remove-if
                     (lambda (entry) (string-prefix-p "PATH=" entry))
                     result)))))
    result))

(defun che-execution-darwin--program (request)
  "Return REQUEST command with an absolute executable."
  (let* ((argv (copy-sequence (che-execution-request-command request)))
         (program (car argv))
         (relative (expand-file-name
                    program (che-execution-request-directory request)))
         (resolved
          (cond ((and (file-name-absolute-p program) (file-executable-p program))
                 program)
                ((file-executable-p relative) relative)
                ((executable-find program))))
         (developer-directory
          (che-execution-darwin--developer-directory request))
         (tool-name (file-name-nondirectory (or resolved program)))
         (shim-p
          (and resolved
               (file-exists-p "/usr/bin/git")
               (ignore-errors (file-equal-p resolved "/usr/bin/git"))))
         (developer-tool
          (and shim-p developer-directory
               (seq-find
                #'file-executable-p
                (list
                 (expand-file-name (concat "usr/bin/" tool-name)
                                   developer-directory)
                 (expand-file-name
                  (concat "Toolchains/XcodeDefault.xctoolchain/usr/bin/"
                          tool-name)
                  developer-directory))))))
    (unless resolved
      (signal 'file-missing (list "Executable not found" program)))
    ;; Preserve the resolved entrypoint name.  Multicall tools such as rustup
    ;; select behavior from argv[0], so replacing a cargo shim with its target
    ;; changes the command rather than merely canonicalizing it.
    (setcar argv (or developer-tool resolved))
    argv))

(defun che-execution-darwin--cleanup (process &optional fallback-root)
  "Cancel PROCESS timer and remove its managed or FALLBACK-ROOT temporary root."
  (when-let* ((timer (process-get process 'che-execution-timeout-timer)))
    (when (timerp timer) (cancel-timer timer))
    (process-put process 'che-execution-timeout-timer nil))
  (when-let* ((root (or (process-get process 'che-execution-temp-root)
                        fallback-root)))
    (when (file-directory-p root)
      (ignore-errors (delete-directory root t)))
    (process-put process 'che-execution-temp-root nil)))

(defun che-execution-darwin--signal-group (process signal)
  "Send SIGNAL to PROCESS's private process group."
  (when-let* ((pid (and (processp process) (process-id process))))
    (condition-case nil
        (signal-process (- pid) signal)
      (error
       (when (process-live-p process)
         (signal-process process signal))))))

(defun che-execution-darwin--terminate-tree (process)
  "Terminate PROCESS and every descendant in its private process group."
  (when (processp process)
    (che-execution-darwin--signal-group process 'SIGTERM)
    (let ((deadline (+ (float-time) che-execution-darwin-termination-grace)))
      (while (and (process-live-p process) (< (float-time) deadline))
        (accept-process-output process 0.02)))
    ;; The group may still contain a descendant after its leader exits.
    (che-execution-darwin--signal-group process 'SIGKILL)
    (when (process-live-p process) (delete-process process))))

(defun che-execution-darwin--start (request options sentinel)
  "Start restricted REQUEST with process OPTIONS and SENTINEL."
  (let ((base (expand-file-name "sandbox/" che-execution-directory))
        temp-root
        process)
    (condition-case err
        (progn
          (make-directory base t)
          (setq temp-root
                (file-name-as-directory
                 (make-temp-file (expand-file-name "execution-" base) t)))
          (let* ((argv (che-execution-darwin--program request))
                 (profile (che-execution-darwin--profile request temp-root (car argv)))
                 (command
                  (append (list "/usr/bin/sandbox-exec" "-p" profile) argv))
                 (default-directory
                  (che-execution-request-directory request))
                 (process-environment
                  (che-execution-darwin--environment request temp-root)))
            (setq
             process
             (make-process
              :name (or (plist-get options :name)
                        (che-execution-request-id request))
              :buffer (plist-get options :buffer)
              :command command
              :stderr (plist-get options :stderr)
              :noquery (if (plist-member options :noquery)
                           (plist-get options :noquery) t)
              :connection-type (or (plist-get options :connection-type) 'pipe)
              :coding (plist-get options :coding)
              :filter (plist-get options :filter)
              :sentinel
              (lambda (proc event)
                (unless (process-live-p proc)
                  (che-execution-darwin--cleanup proc temp-root))
                (funcall sentinel proc event)))))
          (process-put process 'che-execution-temp-root temp-root)
          (when-let* ((timeout (che-execution-request-timeout request)))
            (process-put
             process 'che-execution-timeout-timer
             (run-at-time
              timeout nil
              (lambda ()
                (when (process-live-p process)
                  (process-put process 'che-execution-terminal-status 'timed-out)
                  (process-put process 'che-execution-terminal-reason
                               "backend timeout")
                  (che-execution-darwin--terminate-tree process))))))
          process)
      (error
       (when (file-directory-p temp-root)
         (ignore-errors (delete-directory temp-root t)))
       (signal (car err) (cdr err))))))

(defun che-execution-darwin--cancel (process)
  "Cancel restricted PROCESS and clean its owned temporary state."
  (che-execution-darwin--terminate-tree process)
  (che-execution-darwin--cleanup process))

(defun che-execution-darwin--live-p (process)
  "Return non-nil while restricted PROCESS is alive."
  (and (processp process) (process-live-p process)))

(defun che-execution-darwin--bounded-probe (command)
  "Run probe COMMAND in the foreground with a hard timeout."
  (let* ((buffer (generate-new-buffer " *che-execution-probe*"))
         (process (make-process :name "che-execution-probe" :buffer buffer
                                :command command :connection-type 'pipe
                                :noquery t))
         (deadline (+ (float-time) che-execution-darwin-probe-timeout)))
    (unwind-protect
        (progn
          (while (and (process-live-p process) (< (float-time) deadline))
            (accept-process-output process 0.02))
          (when (process-live-p process)
            (delete-process process)
            (signal 'che-execution-capability-unavailable
                    (list "Darwin sandbox probe timed out")))
          (process-exit-status process))
      (when (process-live-p process) (delete-process process))
      (when (buffer-live-p buffer) (kill-buffer buffer)))))

(defun che-execution-darwin-probe ()
  "Return measured Darwin isolation capability facts."
  (let* ((supported (and (eq system-type 'darwin)
                         (file-executable-p "/usr/bin/sandbox-exec")))
         (deny-status
          (and supported
               (che-execution-darwin--bounded-probe
                '("/usr/bin/sandbox-exec" "-p"
                  "(version 1)(deny default)" "/bin/echo" "denied"))))
         (available (and supported (integerp deny-status)
                         (not (zerop deny-status)))))
    (che-execution-capabilities-create
     :filesystem (if available 'scoped 'unavailable)
     :network (if available 'controlled 'unavailable)
     :environment (if available 'explicit 'unavailable)
     :timeout available :process-tree-cleanup available
     :platform system-type
     :availability (if available "available" "probe-failed"))))

(defun che-execution-install-darwin-backend ()
  "Probe and register the Darwin backend, returning capability facts."
  (let ((facts (che-execution-darwin-probe)))
    (che-execution-register-backend
     (che-execution-backend-create
      :id 'darwin-sandbox :capabilities facts
      :start-function #'che-execution-darwin--start
      :cancel-function #'che-execution-darwin--cancel
      :live-p-function #'che-execution-darwin--live-p))
    facts))

(provide 'che-execution-darwin)
;;; che-execution-darwin.el ends here
