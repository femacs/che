;;; test-che-runtime-status.el --- Runtime status tests -*- lexical-binding: t; -*-

;;; Code:

(require 'ert)
(require 'test-helper)
(require 'che-runtime-status)
(require 'che-ui)

(ert-deftest che-runtime-status-projects-the-unified-coding-phases ()
  "Lifecycle and tool events project onto the six public coding phases."
  (should (eq 'planning
              (che-runtime-status-phase-for-event 'plan-item-started)))
  (should (eq 'understanding
              (che-runtime-status-phase-for-event 'context-bundle-built)))
  (should (eq 'editing
              (che-runtime-status-phase-for-event
               'tool-event '(:event (:tool "file_write")))))
  (should (eq 'verifying
              (che-runtime-status-phase-for-event
               'verification-step-started)))
  (should (eq 'repairing
              (che-runtime-status-phase-for-event 'repair-started)))
  (should (eq 'reviewing
              (che-runtime-status-phase-for-event 'review-finding)))
  (should (eq 'idle
              (che-runtime-status-phase-for-event 'turn-ended))))

(ert-deftest che-runtime-status-errors-are-closed-and-actionable ()
  "Every public failure kind includes a bounded summary and a next action."
  (dolist (case '((semantic unavailable)
                  (permission blocked)
                  (file stale)
                  (verification failed)
                  (runtime timeout)
                  (runtime cancelled)))
    (let ((diagnostic
           (che-runtime-status-diagnostic
            (car case) (cadr case) "bounded reason")))
      (should (memq (che-runtime-status-kind diagnostic)
                    che-runtime-status-error-kinds))
      (should (stringp (che-runtime-status-summary diagnostic)))
      (should-not (string-empty-p (che-runtime-status-action diagnostic)))))
  (should
   (eq 'unavailable
       (che-runtime-status-kind
        (che-runtime-status-diagnostic-for-message
         "Semantic backend is unavailable"))))
  (should
   (eq 'stale
       (che-runtime-status-kind
        (che-runtime-status-diagnostic-for-message
         "stale-file: demo.el changed since read")))))

(ert-deftest che-ui-runtime-status-survives-one-thousand-view-updates ()
  "Repeated phase changes preserve the input point and visible anchor."
  (che-test-with-temp-dir
   (let* ((che-session-directory temp-dir)
          (session (che-session-create "Phase stability" 'kimi))
          (buffer (generate-new-buffer " *che-phase-stability*")))
     (unwind-protect
         (save-window-excursion
           (switch-to-buffer buffer)
           (setq-local che--current-session session)
           (che-ui-setup-buffer session)
           (let ((inhibit-read-only t))
             (goto-char che-ui--messages-end)
             (dotimes (index 80)
               (insert (format "stable-line-%03d\n" index)))
             (set-marker che-ui--messages-end (point)))
           (goto-char (point-max))
           (insert "persistent input")
           (backward-char 5)
           (let ((input-offset (- (point) (marker-position che-ui--input-overlay)))
                 (timer-count (length timer-list)))
             (goto-char (point-min))
             (search-forward "stable-line-030")
             (set-window-start (selected-window) (line-beginning-position) t)
             (goto-char (+ (marker-position che-ui--input-overlay) input-offset))
             (dotimes (index 1000)
               (che-ui--set-runtime-status
                (che-runtime-status-create
                 :phase (if (zerop (% index 2)) 'editing 'verifying))))
             (should (= input-offset
                        (- (point) (marker-position che-ui--input-overlay))))
             (should (equal "persistent input"
                            (buffer-substring-no-properties
                             (marker-position che-ui--input-overlay)
                             (point-max))))
             (save-excursion
               (goto-char (window-start))
               (should (looking-at-p "stable-line-030")))
             (should (= timer-count (length timer-list)))))
       (when (buffer-live-p buffer) (kill-buffer buffer))))))

(provide 'test-che-runtime-status)
;;; test-che-runtime-status.el ends here
