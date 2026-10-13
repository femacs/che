;;; che-token-log.el --- Request credential and token receipts -*- lexical-binding: t; -*-
(require 'cl-lib)
(require 'json)
(require 'subr-x)
(require 'che-llm-request)
(defcustom che-token-log-directory "~/.che/token-usage/"
  "Directory for private per-process JSONL token receipts."
  :type 'directory :group 'chat)
(defconst che-token-log--worker
  (expand-file-name "che-token-log-worker.el" (file-name-directory load-file-name)))
(defvar che-token-log--process nil)
(defvar che-token-log--file nil)
(defvar che-token-log--written 0)
(defvar che-token-log--requests (make-hash-table :test 'equal))
(defvar che-token-log--usage (make-hash-table :test 'equal))
(defun che-token-log--acknowledge (worker text)
  "Count acknowledgements from the current owned WORKER only."
  (when (eq worker che-token-log--process)
    (cl-incf che-token-log--written (cl-count ?\n text))))
(defun che-token-log-write (record)
  "Queue a bounded RECORD to the owned file worker without waiting."
  (condition-case err
      (progn
        (unless (process-live-p che-token-log--process)
          (setq che-token-log--file
                (expand-file-name (format "%s-%s.jsonl" (emacs-pid) (format-time-string "%Y%m%d%H%M%S"))
                                  che-token-log-directory)
                che-token-log--process
                (make-process
                 :name "che-token-receipts" :connection-type 'pipe :buffer nil :noquery t
                 :coding 'utf-8-unix
                 :command (list (expand-file-name invocation-name invocation-directory)
                                "-Q" "--batch" "-l" che-token-log--worker "--" che-token-log--file)
                 :filter #'che-token-log--acknowledge)))
        (process-send-string
         che-token-log--process
         (concat (json-encode (append `((atMs . ,(truncate (* 1000 (float-time))))) record)) "\n")))
    (error (message "Token receipt unavailable: %s" (error-message-string err)))))
(defun che-token-log-dispatch (envelope)
  "Record identity from ENVELOPE's final credential headers before dispatch."
  (let* ((identity (che-llm-request-envelope-identity envelope))
         (request (plist-get identity :request-id))
         (headers (che-llm-request-envelope-headers envelope))
         (auth (cdr (cl-find-if (lambda (entry) (string-equal (downcase (car entry)) "authorization")) headers)))
         (key (or (and (stringp auth) (string-prefix-p "Bearer " auth) (substring auth 7))
                  (cdr (cl-find-if (lambda (entry) (string-equal (downcase (car entry)) "x-api-key")) headers))))
         (facts `((requestId . ,request)
                  (purpose . ,(or (plist-get identity :purpose) "model"))
                  (sessionId . ,(plist-get identity :session-id))
                  (taskId . ,(plist-get identity :task-id))
                  (parentSessionId . ,(plist-get identity :parent-session-id))
                  (parentTaskId . ,(plist-get identity :parent-task-id))
                  (runId . ,(plist-get identity :run-id))
                  (provider . ,(symbol-name (che-llm-request-envelope-provider envelope)))
                  (model . ,(che-llm-request-envelope-model envelope))
                  (keySuffix . ,(and (stringp key) (>= (length key) 4) (substring key -4)))
                  (keySha256 . ,(and (stringp key) (secure-hash 'sha256 key))))))
    (when request
      (remhash request che-token-log--usage)
      (puthash request facts che-token-log--requests))
    (che-token-log-write (cons '(phase . "dispatch") facts))))
(defun che-token-log--usage-snapshot (request payload)
  "Merge known cumulative counters in PAYLOAD with REQUEST's last snapshot."
  (let ((previous (gethash request che-token-log--usage)))
    (mapcar (lambda (pair)
              (let ((value (plist-get payload (cdr pair))))
                (cons (car pair)
                      (if (and (integerp value) (>= value 0))
                          value
                        (alist-get (car pair) previous)))))
            '((inputTokens . :input-tokens) (outputTokens . :output-tokens)
              (totalTokens . :total-tokens) (cacheReadTokens . :cache-read-tokens)
              (cacheWriteTokens . :cache-write-tokens)))))
(defun che-token-log-event (type request payload)
  "Retain normalized usage or a terminal outcome for REQUEST."
  (when (memq type '(usage completed error))
    (let* ((facts (or (gethash request che-token-log--requests) `((requestId . ,request))))
           (snapshot (when (eq type 'usage)
                       (che-token-log--usage-snapshot request payload))))
      (unless (and snapshot (equal snapshot (gethash request che-token-log--usage)))
        (when snapshot (puthash request snapshot che-token-log--usage))
        (che-token-log-write
         (append `((phase . ,(symbol-name type))) facts
                 (when (eq type 'error)
                   (let ((class (plist-get payload :class)))
                     `((errorClass . ,(and (memq class '(timeout dns connect tls http http-5xx mid-stream-close idle-timeout))
                                          (symbol-name class))))))
                 (when snapshot
                   (cons '(usageKind . "cumulative-snapshot") snapshot)))))
      (when (memq type '(completed error))
        (remhash request che-token-log--requests)
        (remhash request che-token-log--usage)))))
(defun che-token-log-close ()
  "Close the owned writer input without blocking the caller."
  (when (process-live-p che-token-log--process)
    (process-send-eof che-token-log--process)))
(add-hook 'kill-emacs-hook #'che-token-log-close)
(provide 'che-token-log)
