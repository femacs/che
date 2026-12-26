;;; -*- lexical-binding: t; -*-
;;; che-bot-watch.el --- Single-flight asynchronous heartbeat supervision

(require 'cl-lib)
(require 'che-host)

(defun che-bot-watch-start (spec blocked deliver)
  "Start a single asynchronous watch for SPEC using BLOCKED and DELIVER.
PROBE accepts a completion callback (VALUE &optional ERROR) and returns
an optional cancellation function.  Late completions are ignored."
  (let* ((id (plist-get spec :id))
         (probe (plist-get spec :probe))
         (interval (or (plist-get spec :interval_sec) 60))
         (timeout (or (plist-get spec :timeout_sec) 30))
         (failures 0) (checks 0) (sequence 0) (delay interval)
         (state "waiting") timer deadline cancel running stopped)
    (unless (and (stringp id) (not (string-empty-p id)) (functionp probe)
                 (numberp interval) (> interval 0) (numberp timeout) (> timeout 0))
      (error "Watch requires id, asynchronous probe and positive intervals"))
    (cl-labels
        ((stop-probe ()
           (che-host-timer-cancel deadline)
           (setq running nil deadline nil)
           (when (functionp cancel) (ignore-errors (funcall cancel)))
           (setq cancel nil))
         (schedule (result failed)
           (unless stopped
             (setq state result
                   failures (if failed (1+ failures) 0)
                   delay (* interval (ash 1 (min failures 5)))
                   timer (che-host-timer-after delay #'tick))))
         (tick ()
           (unless (or stopped running)
             (setq timer nil)
             (condition-case nil
                 (if-let* ((reason (funcall blocked)))
                     (schedule reason nil)
                   (cl-incf sequence)
                   (cl-incf checks)
                   (setq running t state "checking")
                   (let ((ticket sequence))
                     (setq deadline
                           (che-host-timer-after
                            timeout
                            (lambda ()
                              (when (and running (= ticket sequence))
                                (stop-probe)
                                (schedule "timeout" t)))))
                     (let ((handle
                            (funcall
                             probe
                             (lambda (value &optional err)
                               (when (and running (= ticket sequence))
                                 (che-host-timer-cancel deadline)
                                 (setq running nil deadline nil cancel nil)
                                 (condition-case nil
                                     (if err (schedule "probe_failed" t)
                                       (schedule (funcall deliver value) nil))
                                   (error (schedule "delivery_failed" t))))))))
                       (when running (setq cancel handle)))))
               (error
                (when (or running (null timer))
                  (stop-probe)
                  (schedule "probe_failed" t)))))))
      (schedule "waiting" nil)
      (list :stop (lambda ()
                    (setq stopped t state "stopped")
                    (che-host-timer-cancel timer)
                    (stop-probe))
            :status (lambda ()
                      `((id . ,id) (state . ,state) (checks . ,checks)
                        (failures . ,failures) (interval_sec . ,delay)))))))

(provide 'che-bot-watch)
