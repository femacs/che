;;; che-shell-job.el --- Owned asynchronous human shell jobs -*- lexical-binding: t -*-

;; Copyright (C) 2026 che contributors
;; License: 1PL (One Public License) - https://license.pub/1pl/

(require 'cl-lib)
(require 'che-tool-shell)

(cl-defstruct (che-shell-job (:constructor che-shell-job--create))
  record process main-observed stdout stderr stderr-process timer callback timeout done status)

(defvar che-shell-job--owned nil)

(defun che-shell-job--finish (job status)
  "Settle JOB with STATUS once, then clean only its owned resources."
  (unless (che-shell-job-done job)
    (setf (che-shell-job-done job) t (che-shell-job-status job) status)
    (when (timerp (che-shell-job-timer job)) (cancel-timer (che-shell-job-timer job)))
    (setf (che-shell-job-timer job) nil)
    (setq che-shell-job--owned (delq job che-shell-job--owned))
    (unwind-protect
        (progn
          (when-let* ((record (che-shell-job-record job)))
            (when (che-execution-live-p record)
              (che-execution-cancel record (symbol-name status))))
          (when (and (processp (che-shell-job-stderr-process job))
                     (process-live-p (che-shell-job-stderr-process job)))
            (delete-process (che-shell-job-stderr-process job)))
          (let* ((process (che-shell-job-process job))
                 (text (condition-case err
                           (che-tool-shell--format-result
                            (with-current-buffer (che-shell-job-stdout job) (buffer-string))
                            (with-current-buffer (che-shell-job-stderr job) (buffer-string))
                            (and (memq status '(completed failed)) (processp process) (process-exit-status process))
                            (eq status 'timed-out) (che-shell-job-timeout job))
                         (error (format "Error formatting shell output: %s" (error-message-string err))))))
            (when (eq status 'cancelled) (setq text (concat text "\n[cancelled]")))
            (condition-case nil (funcall (che-shell-job-callback job) text)
              (error (message "Human shell result callback failed")))))
      (dolist (buffer (list (che-shell-job-stdout job) (che-shell-job-stderr job)))
        (when (buffer-live-p buffer) (kill-buffer buffer))))))

(defun che-shell-job--observe (job)
  "Complete JOB only after the main process and stderr pipe terminate."
  (when-let* ((record (che-shell-job-record job)))
    (unless (or (che-shell-job-done job)
                (not (che-shell-job-main-observed job))
                (memq (che-execution-record-status record) '(queued running))
                (che-execution-live-p record)
                (and (processp (che-shell-job-process job)) (process-live-p (che-shell-job-process job)))
                (and (processp (che-shell-job-stderr-process job)) (process-live-p (che-shell-job-stderr-process job))))
      (che-shell-job--finish job (pcase (che-execution-record-status record)
                                    ('completed 'completed) ('canceled 'cancelled)
                                    ('timed-out 'timed-out) (_ 'failed))))))

(defun che-shell-job-start (argv callback &optional timeout)
  "Start ARGV asynchronously in the captured context, delivering text to CALLBACK."
  (unless (functionp callback) (error "Shell job callback required"))
  (let* ((timeout (min (or timeout che-tool-shell-timeout) che-tool-shell-max-timeout))
         (_ (unless (and (numberp timeout) (> timeout 0)) (error "Positive shell deadline required")))
         (default-directory (if (file-directory-p default-directory)
                                (file-name-as-directory default-directory)
                              (file-name-as-directory temporary-file-directory)))
         (process-environment (che-command-gate-environment))
         (job (che-shell-job--create
               :stdout (generate-new-buffer " *che-shell-stdout*")
               :stderr (generate-new-buffer " *che-shell-stderr*")
               :callback callback :timeout timeout :status 'running)))
    (push job che-shell-job--owned)
    (condition-case err
        (progn
          (setf (che-shell-job-stderr-process job)
                (make-pipe-process :name "che-shell-stderr" :buffer (che-shell-job-stderr job)
                                   :noquery t :coding 'utf-8-unix
                                   :sentinel (lambda (_process _event) (che-shell-job--observe job))))
          (setf (che-shell-job-record job)
                (che-execution-start
                 (che-tool-shell--execution-request argv timeout)
                 :name "che-human-shell" :buffer (che-shell-job-stdout job)
                 :stderr (che-shell-job-stderr-process job) :noquery t
                 :coding 'utf-8-unix :connection-type 'pipe
                 :on-error (lambda (record reason)
                             (setf (che-shell-job-record job) record)
                             (unless (che-shell-job-done job)
                               (with-current-buffer (che-shell-job-stderr job) (insert reason))
                               (che-shell-job--finish job 'failed)))
                 :on-start (lambda (record process)
                             (if (che-shell-job-done job)
                                 (che-execution-cancel record "shell job already settled")
                               (setf (che-shell-job-record job) record
                                     (che-shell-job-process job) process)))
                 :sentinel (lambda (process _event)
                             (unless (process-live-p process)
                               (setf (che-shell-job-main-observed job) t))
                             (che-shell-job--observe job))))
          (setf (che-shell-job-timer job)
                (run-at-time timeout nil (lambda () (che-shell-job--finish job 'timed-out))))
          (che-shell-job--observe job))
      (error
       (unless (che-shell-job-done job)
         (with-current-buffer (che-shell-job-stderr job)
           (insert (error-message-string err)))
         (che-shell-job--finish job 'failed))))
    job))

(defun che-shell-job-cancel (job)
  "Cancel only JOB's attempt and settle its callback once."
  (che-shell-job--finish job 'cancelled))

(defun che-shell-job-unload-function ()
  "Cancel this module's jobs before unloading."
  (mapc #'che-shell-job-cancel (copy-sequence che-shell-job--owned))
  nil)

(provide 'che-shell-job)
;;; che-shell-job.el ends here
