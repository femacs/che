;;; che-tools-bash.el --- Asynchronous shell execution tool -*- lexical-binding: t; -*-

;;; Commentary:
;; Non-blocking `/bin/sh -c' execution via `che-host-spawn' with bounded
;; timeout and cooperative cancellation.

;;; Code:

(require 'cl-lib)
(require 'che-host)
(require 'che-types)

(defconst che-tools-bash-default-timeout 30
  "Default shell command timeout in seconds.")

(defconst che-tools-bash-max-timeout 180
  "Maximum shell command timeout in seconds.")

(defun che-tools-bash-run (call-id args ctx-plist done-fn)
  "Execute `bash' tool asynchronously for CALL-ID with ARGS and CTX-PLIST.
Returns cancellation handle `(:cancel fn)'."
  (let* ((cmd (or (che-types-alist-get args 'command) ""))
         (cwd (or (che-types-alist-get args 'cwd)
                  (plist-get ctx-plist :cwd)
                  default-directory))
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
    (if (string-empty-p (string-trim cmd))
        (progn
          (funcall done-fn
                   (che-tool-result-create
                    :call-id call-id :name "bash" :ok nil
                    :content "bash requires non-empty `command'"))
          (list :cancel #'ignore))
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
                           :metadata `((command . ,cmd))
                           :content (format "exit %s\n%s" code body)))))))
        (setq proc-handle
              (che-host-spawn
               (list :argv (list "/bin/sh" "-c" cmd)
                     :cwd cwd
                     :max-output-bytes (* 512 1024))
               (lambda (chunk) (push chunk stdout-acc))
               (lambda (chunk) (push chunk stderr-acc))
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
                  (finish 130))))))))

(provide 'che-tools-bash)
;;; che-tools-bash.el ends here
