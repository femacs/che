;;; run-request-footprint.el --- Offline provider request footprint gate -*- lexical-binding: t; -*-

;;; Commentary:

;; Capture the first real Agent request immediately before transport and compare
;; its message plus provider-tool JSON footprint with the frozen M9 baseline.
;; Run with:
;;   emacs -Q --batch -l tests/test-paths.el \
;;     -l tests/performance/run-request-footprint.el

;;; Code:

(require 'cl-lib)
(require 'json)
(require 'seq)
(require 'che)
(require 'che-coding-eval)

(defconst che-request-footprint--project-root
  (file-name-as-directory
   (file-truename
    (expand-file-name "../.." (file-name-directory load-file-name)))))

(defconst che-request-footprint--baseline-path
  (expand-file-name
   "tests/fixtures/coding-eval/request-footprint-baseline.json"
   che-request-footprint--project-root))

(defun che-request-footprint--git-output (&rest args)
  "Return trimmed Git output for ARGS in the implementation checkout."
  (let ((default-directory che-request-footprint--project-root))
    (with-temp-buffer
      (unless (zerop (apply #'process-file "git" nil t nil args))
        (error "Git command failed: %s" (string-join args " ")))
      (string-trim (buffer-string)))))

(defun che-request-footprint--read-json (path)
  "Read one JSON object from PATH."
  (with-temp-buffer
    (insert-file-contents path)
    (json-parse-buffer :object-type 'alist :array-type 'list
                       :null-object nil :false-object :json-false)))

(defun che-request-footprint--message-bytes (messages)
  "Return content bytes across typed MESSAGES."
  (apply #'+
         (mapcar (lambda (message)
                   (string-bytes (or (che-message-content message) "")))
                 messages)))

(defun che-request-footprint--tool-record (tool)
  "Return bounded byte metrics for provider TOOL."
  (let* ((function (alist-get 'function tool))
         (description (or (alist-get 'description function) ""))
         (parameters (alist-get 'parameters function)))
    `((name . ,(alist-get 'name function))
      (bytes . ,(string-bytes (json-encode tool)))
      (descriptionBytes . ,(string-bytes description))
      (schemaBytes . ,(string-bytes (json-encode parameters))))))

(defun che-request-footprint--measure ()
  "Return the current first-request footprint without network access."
  (let* ((root (make-temp-file "che-request-footprint-" t))
         (default-directory che-request-footprint--project-root)
         (fixture-root (expand-file-name "tests/fixtures/coding-eval/"
                                         default-directory))
         (suite (che-coding-eval-load-suite
                 (expand-file-name "manifest.json" fixture-root)))
         (task (seq-find
                (lambda (item)
                  (equal "elisp-single-fix"
                         (che-coding-eval-task-id item)))
                suite))
         (workspace (expand-file-name "workspace/" root))
         (che-session-directory (expand-file-name "sessions/" root))
         (che-task-directory (expand-file-name "tasks/" root))
         (che-eval-directory (expand-file-name "evaluations/" root))
         (che-code-intel-index-directory (expand-file-name "index/" root))
         (che-session-auto-save nil)
         (che-task-auto-save nil)
         captured-messages
         captured-options)
    (unwind-protect
        (progn
          (copy-directory
           (expand-file-name (che-coding-eval-task-fixture-directory task)
                             fixture-root)
           workspace nil nil t)
          (let* ((session
                  (che-session-create "Request footprint" 'deepseek
                                       "deepseek-flash"))
                 (prompt
                  (format
                   (concat "%s\n\nWork only inside the current workspace. "
                           "The only paths you may change are: %s. "
                           "Finish with a concise answer describing the result.%s")
                   (che-coding-eval-task-prompt task)
                   (string-join (che-coding-eval-task-allowed-paths task) ", ")
                   (che-coding-eval--verification-guidance task))))
            (che-session-set-working-directory session workspace)
            (che-code-enable session workspace)
            (setf (che-session-approval-mode session) 'guarded)
            (cl-letf (((symbol-function 'che-model-request-events)
                       (lambda (_provider messages callback options)
                         (setq captured-messages messages
                               captured-options options)
                         (funcall
                          callback
                          (che-model-event-create
                           :type 'completed
                           :payload '(:result (:content "done"
                                              :reasoning ""))))
                         'request-footprint-handle)))
              (che-agent-start
               (list
                :provider 'deepseek
                :model "deepseek-flash"
                :messages
                (list (make-che-message
                       :id "request-footprint-user" :role :user
                       :content prompt :timestamp (current-time)))
                :session session :profile 'code :project-root workspace
                :transport 'stream))))
          (let* ((tools (append (plist-get captured-options :tools) nil))
                 (message-bytes
                  (che-request-footprint--message-bytes captured-messages))
                 (tool-bytes (string-bytes (json-encode (vconcat tools))))
                 (records (mapcar #'che-request-footprint--tool-record tools)))
            `((taskId . ,(che-coding-eval-task-id task))
              (authorizedToolCount . ,(length che-capability-programming-tools))
              (messageCount . ,(length captured-messages))
              (messageBytes . ,message-bytes)
              (toolCount . ,(length tools))
              (toolBytes . ,tool-bytes)
              (combinedBytes . ,(+ message-bytes tool-bytes))
              (tools . ,(vconcat
                         (sort records
                               (lambda (left right)
                                 (> (alist-get 'bytes left)
                                    (alist-get 'bytes right)))))))))
      (when (file-directory-p root)
        (delete-directory root t)))))

(defun che-request-footprint-run ()
  "Measure, report and enforce the frozen first-request footprint gate."
  (let* ((baseline (che-request-footprint--read-json
                    che-request-footprint--baseline-path))
         (measurement (che-request-footprint--measure))
         (baseline-bytes (alist-get 'combinedBytes baseline))
         (current-bytes (alist-get 'combinedBytes measurement))
         (ratio (/ (float current-bytes) baseline-bytes))
         (limit (alist-get 'maxCombinedRatio baseline))
         (passed (<= ratio limit))
         (record
          `((schemaVersion . 1)
            (implementationRevision .
                                    ,(che-request-footprint--git-output
                                      "rev-parse" "HEAD"))
            (implementationTreeClean .
                                     ,(if (string-empty-p
                                           (che-request-footprint--git-output
                                            "status" "--porcelain"))
                                          t :json-false))
            (measuredAt . ,(format-time-string "%FT%T%z"))
            (metric . ,(alist-get 'metric baseline))
            (baselineRevision . ,(alist-get 'baselineRevision baseline))
            (baselineCombinedBytes . ,baseline-bytes)
            (maxCombinedRatio . ,limit)
            (currentCombinedBytes . ,current-bytes)
            (currentRatio . ,ratio)
            (passed . ,(if passed t :json-false))
            (measurement . ,measurement)))
         (output (getenv "CHAT_REQUEST_FOOTPRINT_OUTPUT"))
         (json-encoding-pretty-print t)
         (text (concat (json-encode record) "\n")))
    (if output
        (progn
          (make-directory (file-name-directory (expand-file-name output)) t)
          (with-temp-file output (insert text)))
      (princ text))
    passed))

(condition-case err
    (kill-emacs (if (che-request-footprint-run) 0 1))
  (error
   (message "Request footprint gate failed: %s" (error-message-string err))
   (kill-emacs 2)))

;;; run-request-footprint.el ends here
