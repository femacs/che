;;; che-tools-bash.el --- Asynchronous shell execution & background jobs -*- lexical-binding: t; -*-

;;; Commentary:
;; Non-blocking `/bin/sh -c' execution via `che-host-spawn' with bounded
;; timeout, live `tool_output_delta' streaming, Fiber-managed background jobs
;; (`bash_status' / `bash_kill'), and cooperative cancellation.

;;; Code:

(require 'cl-lib)
(require 'che-host)
(require 'che-types)
(require 'che-kernel)

(defconst che-tools-bash-default-timeout 30
  "Default shell command timeout in seconds.")

(defconst che-tools-bash-max-timeout 180
  "Maximum shell command timeout in seconds.")

(defvar che-tools-bash--bg-jobs (make-hash-table :test 'equal)
  "Registry of active and recently exited background bash jobs keyed by job_id.")

(defun che-tools-bash-kill-job (job-id)
  "Terminate background bash job JOB-ID and mark it cancelled."
  (if-let* ((job (gethash job-id che-tools-bash--bg-jobs)))
      (progn
        (when (plist-get job :running)
          (plist-put job :running nil)
          (plist-put job :status "killed")
          (when-let* ((h (plist-get job :handle)))
            (ignore-errors (funcall (plist-get h :kill)))))
        t)
    nil))

(defun che-tools-bash-job-status (job-id)
  "Return status plist for background bash job JOB-ID, or nil."
  (gethash job-id che-tools-bash--bg-jobs))

(defun che-tools-bash-status-tool (call-id args _ctx done-fn)
  "Execute `bash_status' tool returning live/exit status and buffered tail."
  (let* ((jid (or (che-types-alist-get args 'job_id) ""))
         (job (che-tools-bash-job-status jid)))
    (if (null job)
        (funcall done-fn
                 (che-tool-result-create
                  :call-id call-id :name "bash_status" :ok nil
                  :content (format "Unknown background job: %s" jid)))
      (let* ((raw (apply #'concat (nreverse (copy-sequence (plist-get job :output)))))
             (tail (if (> (length raw) 8192)
                       (substring raw (- (length raw) 8192))
                     raw)))
        (funcall done-fn
                 (che-tool-result-create
                  :call-id call-id :name "bash_status" :ok t
                  :metadata `((job_id . ,jid)
                              (status . ,(or (plist-get job :status) "unknown"))
                              (exit_code . ,(or (plist-get job :exit-code) :null)))
                  :content (format "job=%s status=%s exit=%s\n%s"
                                   jid
                                   (or (plist-get job :status) "unknown")
                                   (or (plist-get job :exit-code) "n/a")
                                   tail)))))))

(defun che-tools-bash-kill-tool (call-id args _ctx done-fn)
  "Execute `bash_kill' tool terminating background bash job."
  (let* ((jid (or (che-types-alist-get args 'job_id) ""))
         (ok (che-tools-bash-kill-job jid)))
    (funcall done-fn
             (che-tool-result-create
              :call-id call-id :name "bash_kill" :ok ok
              :content (if ok
                           (format "Killed background job %s" jid)
                         (format "Unknown background job: %s" jid))))))

(defun che-tools-bash-run (call-id args ctx-plist done-fn)
  "Execute `bash' tool asynchronously for CALL-ID with ARGS and CTX-PLIST.
Supports live `tool_output_delta' streaming and `background: true'.
Returns cancellation handle `(:cancel fn)'."
  (let* ((cmd (or (che-types-alist-get args 'command) ""))
         (cwd (expand-file-name (or (che-types-alist-get args 'cwd) ".")
                                (or (plist-get ctx-plist :cwd) default-directory)))
         (bg-p (eq (che-types-alist-get args 'background) t))
         (emit-fn (plist-get ctx-plist :emit-fn))
         (req-timeout (che-types-alist-get args 'timeout))
         (timeout (max 1 (min che-tools-bash-max-timeout
                              (or (and (numberp req-timeout) req-timeout)
                                  che-tools-bash-default-timeout))))
         (stdout-acc nil)
         (stderr-acc nil)
         (finished nil)
         (timed-out nil)
         (cancelled nil)
         (timer nil)
         (proc-handle nil))
    (cond
     ((string-empty-p (string-trim cmd))
      (funcall done-fn
               (che-tool-result-create
                :call-id call-id :name "bash" :ok nil
                :content "bash requires non-empty `command'"))
      (list :cancel #'ignore))
     (bg-p
      (let* ((jid (che-host-uuid "bg"))
             (job (list :id jid :command cmd :running t :status "running"
                        :exit-code nil :output nil :handle nil))
             (h (che-host-spawn
                 (list :argv (list "/bin/sh" "-c" cmd)
                       :cwd cwd
                       :max-output-bytes (* 512 1024))
                 (lambda (chunk)
                   (plist-put job :output (cons chunk (plist-get job :output)))
                   (when emit-fn
                     (funcall emit-fn (list :type 'tool_output_delta
                                            :call-id call-id :job-id jid
                                            :stream 'stdout :text chunk))))
                 (lambda (chunk)
                   (plist-put job :output (cons chunk (plist-get job :output)))
                   (when emit-fn
                     (funcall emit-fn (list :type 'tool_output_delta
                                            :call-id call-id :job-id jid
                                            :stream 'stderr :text chunk))))
                 (lambda (code _status)
                   (plist-put job :running nil)
                   (plist-put job :exit-code code)
                   (unless (string= (plist-get job :status) "killed")
                     (plist-put job :status (if (eql code 0) "done" "error")))))))
        (plist-put job :handle h)
        (puthash jid job che-tools-bash--bg-jobs)
        (when-let* ((fiber (plist-get ctx-plist :fiber)))
          (che-kernel-effect fiber (format "bash-bg:%s" jid)
                             (lambda () (che-tools-bash-kill-job jid))))
        (when-let* ((on-bg (plist-get ctx-plist :on-bg-job)))
          (funcall on-bg (lambda () (che-tools-bash-kill-job jid))))
        (funcall done-fn
                 (che-tool-result-create
                  :call-id call-id :name "bash" :ok t
                  :metadata `((job_id . ,jid) (background . t) (command . ,cmd))
                  :content (format "Started background job %s (pid=%s)"
                                   jid (or (plist-get h :pid) "unknown"))))
        (list :cancel (lambda () (che-tools-bash-kill-job jid)))))
     (t
      (cl-labels
          ((finish (code)
             (unless finished
               (setq finished t)
               (when timer
                 (che-host-timer-cancel timer)
                 (setq timer nil))
               (let* ((out (apply #'concat (nreverse stdout-acc)))
                      (err (apply #'concat (nreverse stderr-acc)))
                      (trunc (and proc-handle
                                  (funcall (plist-get proc-handle :truncated-p))))
                      (body (string-trim-right
                             (concat
                              out
                              (if (string-empty-p err) "" (concat "\n[stderr]\n" err))
                              (if timed-out (format "\n[timed out after %ds]" timeout) "")
                              (if cancelled "\n[cancelled]" "")
                              (if trunc "\n[stream capped at max output bytes]" ""))))
                      (ok (and (not timed-out) (not cancelled) (eql code 0))))
                 (funcall done-fn
                          (che-tool-result-create
                           :call-id call-id :name "bash" :ok ok
                           :truncated-p trunc
                           :metadata `((command . ,cmd) (exit_code . ,(or code :null))
                                       (status . ,(cond (timed-out "timeout") (cancelled "cancelled")
                                                        (ok "done") (t "error"))))
                           :content (format "exit %s\n%s" code body)))))))
        (setq proc-handle
              (che-host-spawn
               (list :argv (list "/bin/sh" "-c" cmd)
                     :cwd cwd
                     :max-output-bytes (* 512 1024))
               (lambda (chunk)
                 (push chunk stdout-acc)
                 (when emit-fn
                   (funcall emit-fn (list :type 'tool_output_delta
                                          :call-id call-id :stream 'stdout :text chunk))))
               (lambda (chunk)
                 (push chunk stderr-acc)
                 (when emit-fn
                   (funcall emit-fn (list :type 'tool_output_delta
                                          :call-id call-id :stream 'stderr :text chunk))))
               (lambda (code _status) (finish code))))
        (setq timer
              (che-host-timer-after
               timeout
               (lambda ()
                 (unless finished
                   (setq timed-out t)
                   (when proc-handle
                     (funcall (plist-get proc-handle :kill)))
                   (finish 124)))))
        (list :cancel
              (lambda ()
                (unless finished
                  (setq cancelled t)
                  (when proc-handle
                    (funcall (plist-get proc-handle :kill)))
                  (finish 130)))))))))

(provide 'che-tools-bash)
;;; che-tools-bash.el ends here
