;;; test-che-shell-job.el --- Human shell ownership tests -*- lexical-binding: t -*-
(require 'ert)
(require 'test-helper)
(require 'che-shell-job)
(require 'che-ui)

(defun che-test-shell-job-wait (predicate)
  "Pump only the isolated batch test loop until PREDICATE or a bounded timeout."
  (let ((deadline (+ (float-time) 5)))
    (while (and (not (funcall predicate)) (< (float-time) deadline))
      (accept-process-output nil 0.01))
    (should (funcall predicate))))

(defmacro che-test-with-shell-jobs (&rest body)
  "Give native jobs isolated local execution authority and durable state."
  `(che-test-with-temp-dir
    (let ((che-execution-directory (expand-file-name "executions/" che-state-dir))
          (che-execution--records (make-hash-table :test #'equal))
          (che-execution--backends (make-hash-table :test #'eq))
          (che-shell-job--owned nil))
      (che-execution-install-local-backend)
      (cl-letf (((symbol-function 'che-tool-shell--local-execution-p) (lambda () t)))
        (unwind-protect (progn ,@body)
          (mapc #'che-shell-job-cancel (copy-sequence che-shell-job--owned)))))))

(ert-deftest che-shell-job-admission-error-settles-once-and-cleans-owned-resources ()
  "Notification plus synchronous rejection cannot duplicate the result or leak pipes."
  (che-test-with-shell-jobs
   (let ((calls 0) (che-execution-auto-save nil) job result)
     (cl-letf (((symbol-function 'che-execution--local-start)
                (lambda (&rest _) (error "owned admission rejected"))))
       (setq job (che-shell-job-start '("printf" "unused")
                                      (lambda (text) (cl-incf calls) (setq result text)))))
     (should (= calls 1))
     (should (string-match-p "owned admission rejected" result))
     (should (che-shell-job-done job))
     (should (eq (che-shell-job-status job) 'failed))
     (should-not che-shell-job--owned)
     (should-not (che-shell-job-timer job))
     (should-not (process-live-p (che-shell-job-stderr-process job)))
     (should-not (buffer-live-p (che-shell-job-stdout job)))
     (should-not (buffer-live-p (che-shell-job-stderr job))))))

(ert-deftest che-shell-job-native-delay-returns-before-completion ()
  (che-test-with-shell-jobs
   (let ((ticks 0) result timer job)
     (unwind-protect
         (progn
           (setq timer (run-at-time 0.005 0.005 (lambda () (cl-incf ticks))))
           (setq job (che-shell-job-start
                      (list shell-file-name shell-command-switch "sleep .25; printf done")
                      (lambda (text) (setq result text))))
           (should-not result)
           (should (che-execution-live-p (che-shell-job-record job)))
           (che-test-shell-job-wait (lambda () result))
           (should (equal result "done"))
           (should (> ticks 10))
           (should-not (che-shell-job-timer job))
           (should-not che-shell-job--owned)
           (message "Human shell delay probe: ticks=%d child-delay=0.25" ticks))
       (when timer (cancel-timer timer))))))

(ert-deftest che-shell-job-receives-native-process-only-through-readiness ()
  "Capture readiness identity before a fast command's terminal ACK clears its handle."
  (che-test-with-shell-jobs
   (let ((start (symbol-function 'che-execution-start)) result job ready-record ready-process)
     (cl-letf (((symbol-function 'che-execution-native-handle)
                (lambda (&rest _args) (error "Immediate handle assumption")))
               ((symbol-function 'che-execution-start)
                (lambda (request &rest options)
                  (let ((ready (plist-get options :on-start)))
                    (apply start request
                           (plist-put options :on-start
                                      (lambda (record process)
                                        (setq ready-record record ready-process process)
                                        (funcall ready record process))))))))
       (setq job (che-shell-job-start '("printf" "ready") (lambda (text) (setq result text))))
       (che-test-shell-job-wait (lambda () result))
       (should (processp ready-process))
       (should (eq ready-record (che-shell-job-record job)))
       (should (eq ready-process (che-shell-job-process job)))
       (should (eq ready-record (process-get ready-process 'che-execution-record)))
       (should (equal result "ready"))
       (should-not che-shell-job--owned)
       (should-not (che-shell-job-timer job))))))

(ert-deftest che-shell-job-native-stderr-eof-is-a-completion-barrier ()
  (che-test-with-shell-jobs
   (let (result job (calls 0))
     (setq job (che-shell-job-start
                (list shell-file-name shell-command-switch
                      "printf out; (sleep .15; printf late-stderr >&2) &")
                (lambda (text) (cl-incf calls) (setq result text))))
     (che-test-shell-job-wait
      (lambda () (not (che-execution-live-p (che-shell-job-record job)))))
     (should-not result)
     (che-test-shell-job-wait (lambda () result))
     (should (equal result "out\n[stderr]\nlate-stderr"))
     (che-shell-job--observe job)
     (che-shell-job-cancel job)
     (should (= calls 1)))))

(ert-deftest che-shell-job-native-cancel-and-timeout-are-once-only ()
  (che-test-with-shell-jobs
   (dolist (cancel '(t nil))
     (let (result job (calls 0))
       (setq job (che-shell-job-start
                  (list shell-file-name shell-command-switch "exec sleep 2")
                  (lambda (text) (cl-incf calls) (setq result text)) .1))
       (when cancel (che-shell-job-cancel job))
       (che-test-shell-job-wait (lambda () result))
       (should (string-match-p (if cancel "cancelled" "timed out") result))
       (che-shell-job--observe job)
       (che-shell-job-cancel job)
       (should (= calls 1))
       (should-not (che-execution-live-p (che-shell-job-record job)))
       (should-not (che-shell-job-timer job))))))


(ert-deftest che-shell-job-start-failure-cleans-pipes-and-calls-once ()
  (che-test-with-shell-jobs
   (let (result job (calls 0))
     (setq job (che-shell-job-start '("che-test-no-such-executable-xyz")
                                   (lambda (text) (cl-incf calls) (setq result text))))
     (che-test-shell-job-wait (lambda () result))
     (should (eq (che-shell-job-status job) 'failed))
     (should-not (buffer-live-p (che-shell-job-stdout job)))
     (should-not (buffer-live-p (che-shell-job-stderr job)))
     (should-not (process-live-p (che-shell-job-stderr-process job)))
     (should-not che-shell-job--owned)
     (che-shell-job-cancel job)
     (should (= calls 1)))))

(ert-deftest che-shell-job-nonzero-and-concurrent-jobs-stay-distinct ()
  (che-test-with-shell-jobs
   (let (a b ra rb)
     (setq a (che-shell-job-start
              (list shell-file-name shell-command-switch "sleep .1; printf alpha; printf error-a >&2; exit 3")
              (lambda (text) (setq ra text))))
     (setq b (che-shell-job-start '("printf" "beta") (lambda (text) (setq rb text))))
     (che-test-shell-job-wait (lambda () rb))
     (should (equal rb "beta"))
     (should-not ra)
     (should-not (che-shell-job-done a))
     (che-test-shell-job-wait (lambda () ra))
     (should (equal ra "alpha\n[stderr]\nerror-a\n[exit status 3]"))
     (should (eq (che-shell-job-status a) 'failed))
     (should (eq (che-shell-job-status b) 'completed)))))

(ert-deftest che-shell-job-captures-environment-and-directory ()
  (che-test-with-shell-jobs
   (let ((default-directory (file-name-as-directory temp-dir))
         (process-environment (cons "CHE_SHELL_JOB_TEST=before" process-environment))
         result job)
     (setq job (che-shell-job-start
                (list shell-file-name shell-command-switch "sleep .05; printf '%s:' \"$CHE_SHELL_JOB_TEST\"; pwd")
                (lambda (text) (setq result text))))
     (setenv "CHE_SHELL_JOB_TEST" "after")
     (setq default-directory temporary-file-directory)
     (che-test-shell-job-wait (lambda () result))
     (should (equal result (concat "before:" (directory-file-name (file-truename temp-dir)))))
     (should (che-shell-job-done job)))))

(ert-deftest che-shell-job-ui-dispatch-does-not-wait-and-preserves-draft ()
  (che-test-with-shell-jobs
   (let ((che-session-auto-save nil) (che-ui-shell-unrestricted t))
     (with-temp-buffer
       (setq-local che--current-session (che-session-create "Human shell" 'kimi))
       (che-ui-setup-buffer che--current-session)
       (cl-letf (((symbol-function 'accept-process-output) (lambda (&rest _) (error "UI wait forbidden")))
                 ((symbol-function 'sleep-for) (lambda (&rest _) (error "UI sleep forbidden")))
                 ((symbol-function 'sit-for) (lambda (&rest _) (error "UI sit forbidden")))
                 ((symbol-function 'call-process-shell-command) (lambda (&rest _) (error "Sync shell forbidden"))))
         (che-ui--handle-shell-command "sleep .2; printf shell-done"))
       (should (= (length che-ui--shell-jobs) 1))
       (goto-char (point-max))
       (insert "editable draft")
       (let ((saved-point (copy-marker (point))))
         (che-test-shell-job-wait (lambda () (null che-ui--shell-jobs)))
         (should (= (point) saved-point))
         (should (string-suffix-p "editable draft" (buffer-string)))
         (should (string-match-p "shell-done" (buffer-string)))
         (set-marker saved-point nil))))))

(ert-deftest che-shell-job-ui-buffer-kill-cancels-only-owned-job ()
  (che-test-with-shell-jobs
   (let ((che-session-auto-save nil) (che-ui-shell-unrestricted t)
         (buffer (generate-new-buffer " *che-shell-owner-test*")) job other result)
     (unwind-protect
         (progn
           (setq other (che-shell-job-start '("sleep" ".15") (lambda (text) (setq result text))))
           (with-current-buffer buffer
             (setq-local che--current-session (che-session-create "Kill owner" 'kimi))
             (che-ui-setup-buffer che--current-session)
             (che-ui--handle-shell-command "exec sleep 2")
             (setq job (car che-ui--shell-jobs)))
           (kill-buffer buffer)
           (should (eq (che-shell-job-status job) 'cancelled))
           (should-not (che-shell-job-done other))
           (che-test-shell-job-wait (lambda () result))
           (should (equal result ""))
           (should (eq (che-shell-job-status other) 'completed)))
       (when (buffer-live-p buffer) (kill-buffer buffer))))))

(ert-deftest che-shell-job-ui-reinitialization-prevents-stale-output ()
  (che-test-with-shell-jobs
   (let ((che-session-auto-save nil) (che-ui-shell-unrestricted t))
     (with-temp-buffer
       (setq-local che--current-session (che-session-create "Old owner" 'kimi))
       (che-ui-setup-buffer che--current-session)
       (che-ui--handle-shell-command "exec sleep 2")
       (let ((job (car che-ui--shell-jobs)))
         (setq-local che--current-session (che-session-create "New owner" 'kimi))
         (che-ui-setup-buffer che--current-session)
         (should (eq (che-shell-job-status job) 'cancelled))
         (let ((before (buffer-string)))
           (che-shell-job--observe job)
           (should (equal before (buffer-string))))
         (should-not che-ui--shell-jobs))))))

(ert-deftest che-shell-job-ui-cancel-command-settles-current-jobs ()
  (che-test-with-shell-jobs
   (let ((che-session-auto-save nil) (che-ui-shell-unrestricted t))
     (with-temp-buffer
       (setq-local che--current-session (che-session-create "Cancel owner" 'kimi))
       (che-ui-setup-buffer che--current-session)
       (che-ui--handle-shell-command "exec sleep 2")
       (let ((job (car che-ui--shell-jobs)))
         (che-test-silently (che-ui--command-cancel ""))
         (should (eq (che-shell-job-status job) 'cancelled))
         (should (string-match-p "cancelled" (buffer-string)))
         (should-not che-ui--shell-jobs))))))


(ert-deftest che-shell-job-output-format-error-is-visible-and-cleans ()
  (che-test-with-shell-jobs
   (let (result job)
     (cl-letf (((symbol-function 'che-tool-shell--format-result)
                (lambda (&rest _) (error "fixture spill failed"))))
       (setq job (che-shell-job-start '("printf" "retained") (lambda (text) (setq result text))))
       (che-test-shell-job-wait (lambda () result)))
     (should (string-match-p "Error formatting.*fixture spill failed" result))
     (should-not (buffer-live-p (che-shell-job-stdout job)))
     (should-not che-shell-job--owned))))

(ert-deftest che-shell-job-ui-concurrent-completion-keeps-the-other-owner ()
  (che-test-with-shell-jobs
   (let ((che-session-auto-save nil) (che-ui-shell-unrestricted t))
     (with-temp-buffer
       (setq-local che--current-session (che-session-create "Two human jobs" 'kimi))
       (che-ui-setup-buffer che--current-session)
       (che-ui--handle-shell-command "sleep .15; printf alpha")
       (let ((first (car che-ui--shell-jobs)))
         (che-ui--handle-shell-command "printf beta")
         (should (= (length che-ui--shell-jobs) 2))
         (che-test-shell-job-wait (lambda () (= (length che-ui--shell-jobs) 1)))
         (should (eq (car che-ui--shell-jobs) first))
         (che-test-shell-job-wait (lambda () (null che-ui--shell-jobs)))
         (should (string-match-p "\\[printf beta\\]\nbeta" (buffer-string)))
         (should (string-match-p "\\[sleep .15; printf alpha\\]\nalpha" (buffer-string))))))))


(ert-deftest che-shell-job-eof-before-record-terminal-does-not-classify-running ()
  (che-test-with-shell-jobs
   (let ((finish (symbol-function 'che-execution--finish)) pending result job)
     (cl-letf (((symbol-function 'che-execution--finish)
                (lambda (record status &optional code reason callback)
                  (setq pending (list record status code reason callback)) record)))
       (setq job (che-shell-job-start '("printf" "record-barrier")
                                     (lambda (text) (setq result text))))
       (che-test-shell-job-wait
        (lambda () (and pending (not (process-live-p (che-shell-job-stderr-process job))))))
       (che-shell-job--observe job)
       (should-not result)
       (should-not (che-shell-job-done job))
       (should (eq (che-execution-record-status (che-shell-job-record job)) 'running))
       (apply finish pending)
       (che-test-shell-job-wait (lambda () result))
       (che-shell-job--observe job)
       (should (equal result "record-barrier"))
       (should (eq (che-shell-job-status job) 'completed))))))


(ert-deftest che-shell-job-terminal-record-without-wrapped-callback-stays-open ()
  (che-test-with-shell-jobs
   (let ((start (symbol-function 'che-execution-start)) saved-sentinel job result)
     (cl-letf (((symbol-function 'che-execution-start)
                (lambda (request &rest options)
                  (setq saved-sentinel (plist-get options :sentinel))
                  (apply start request (plist-put options :sentinel #'ignore)))))
       (setq job (che-shell-job-start '("printf" "wrapped-barrier") (lambda (text) (setq result text)))))
     (che-test-shell-job-wait
      (lambda () (and (eq (che-execution-record-status (che-shell-job-record job)) 'completed)
                      (not (process-live-p (che-shell-job-stderr-process job))))))
     (che-shell-job--observe job)
     (should-not result)
     (should-not (che-shell-job-done job))
     (funcall saved-sentinel (che-shell-job-process job) "finished")
     (should (equal result "wrapped-barrier"))
     (should (eq (che-shell-job-status job) 'completed)))))

(provide 'test-che-shell-job)
