;;; test-che-execution-journal-spike.el --- Native journal probe -*- lexical-binding: t; -*-

;; Feasibility coverage only: no execution backend or model is started.
(require 'ert)
(require 'cl-lib)
(require 'json)
(require 'subr-x)

(defconst che-test-execution-journal-worker
  (expand-file-name "../spike/20261004-execution-journal-worker.el"
                    (file-name-directory load-file-name)))

(cl-defstruct che-test-execution-journal
  root process token pending ready phase digest committed error ticks timer return-ms)

(defun che-test-execution-journal-observe (job frame)
  "Observe a bounded acknowledgement; only an exact commit settles JOB."
  (unless (and (= (length frame) 4)
               (null (cl-set-exclusive-or (mapcar #'car frame)
                                          '(token kind seq digest))))
    (error "Invalid acknowledgement"))
  (unless (equal (alist-get 'token frame) (che-test-execution-journal-token job))
    (error "Foreign acknowledgement"))
  (let ((kind (alist-get 'kind frame)) (seq (alist-get 'seq frame)))
    (cond
     ((equal kind "ready")
      (unless (and (= seq 0) (not (che-test-execution-journal-ready job)))
        (error "Invalid ready"))
      (setf (che-test-execution-journal-ready job) t))
     ((equal kind "received")
      (unless (and (= seq 1) (eq (che-test-execution-journal-phase job) 'sent))
        (error "Invalid receipt"))
      (setf (che-test-execution-journal-phase job) 'received))
     ((equal kind "committed")
      (unless (and (= seq 1) (eq (che-test-execution-journal-phase job) 'received)
                   (equal (alist-get 'digest frame)
                          (che-test-execution-journal-digest job)))
        (error "Invalid commit"))
      (setf (che-test-execution-journal-phase job) 'committed
            (che-test-execution-journal-committed job) t))
     ((equal kind "closed")
      (unless (and (= seq 2) (che-test-execution-journal-committed job))
        (error "Invalid close")))
     (t (error "Invalid acknowledgement phase")))))

(defun che-test-execution-journal-open (root delay mode)
  "Start an owned native worker; no store serialization happens here."
  (let* ((job (make-che-test-execution-journal
               :root root :token "isolated-native-probe" :pending "" :ticks 0))
         (before (float-time)))
    (setf (che-test-execution-journal-timer job)
          (run-at-time 0 0.01
                       (lambda () (cl-incf (che-test-execution-journal-ticks job)))))
    (setf (che-test-execution-journal-process job)
          (make-process
           :name "execution-journal-spike" :buffer nil :noquery t
           :connection-type 'pipe :coding 'utf-8-unix
           :command (list (expand-file-name invocation-name invocation-directory)
                          "-Q" "--batch" "-l" che-test-execution-journal-worker
                          "--" "--journal-worker" root
                          (che-test-execution-journal-token job)
                          (number-to-string delay) mode)
           :filter
           (lambda (_process chunk)
             (condition-case err
                 (let ((text (concat (che-test-execution-journal-pending job) chunk)))
                   (when (> (string-bytes text) 4096) (error "Oversized reply"))
                   (while (string-match "\n" text)
                     (let ((end (match-beginning 0)))
                       (che-test-execution-journal-observe
                        job (json-parse-string (substring text 0 end)
                                               :object-type 'alist :null-object nil))
                       (setq text (substring text (1+ end)))))
                   (setf (che-test-execution-journal-pending job) text))
               (error (setf (che-test-execution-journal-error job)
                            (error-message-string err)))))
           :sentinel (lambda (_process _event) nil)))
    (setf (che-test-execution-journal-return-ms job)
          (* 1000 (- (float-time) before)))
    job))

(defun che-test-execution-journal-wait (job predicate)
  "Pump the isolated batch harness, never a product UI callback."
  (let ((deadline (+ (float-time) 4)))
    (while (and (not (funcall predicate)) (< (float-time) deadline)
                (not (che-test-execution-journal-error job)))
      (accept-process-output nil 0.01))
    (should (funcall predicate))))

(defun che-test-execution-journal-send (job)
  "Send a single transition with an exact expected digest."
  (let* ((line (concat (json-encode
                       `((token . ,(che-test-execution-journal-token job))
                         (kind . "transition") (seq . 1)
                         (record . ((id . "fixture-execution")
                                    (status . "running"))))) "\n"))
         (before (float-time)))
    (setf (che-test-execution-journal-phase job) 'sent
          (che-test-execution-journal-digest job)
          (secure-hash 'sha256 (encode-coding-string line 'utf-8-unix)))
    (process-send-string (che-test-execution-journal-process job) line)
    (* 1000 (- (float-time) before))))

(defun che-test-execution-journal-cleanup (job)
  "Close only JOB's transport and timer, preserving its uncertain lease."
  (unless (che-test-execution-journal-committed job)
    (setf (che-test-execution-journal-phase job) 'canceled))
  (when (timerp (che-test-execution-journal-timer job))
    (cancel-timer (che-test-execution-journal-timer job)))
  (when (process-live-p (che-test-execution-journal-process job))
    (delete-process (che-test-execution-journal-process job))))

(defmacro che-test-execution-journal-fixture (delay mode &rest body)
  "Run BODY with one private JOB, always cleaning owned resources."
  (declare (indent 2))
  `(let* ((root (make-temp-file "che-execution-journal-spike-" t)) job)
     (unwind-protect
         (progn
           (setq job (che-test-execution-journal-open root ,delay ,mode))
           (che-test-execution-journal-wait
            job (lambda () (che-test-execution-journal-ready job)))
           ,@body)
       (when job (che-test-execution-journal-cleanup job))
       (delete-directory root t))))

(ert-deftest che-execution-journal-spike-delayed-commit-keeps-parent-responsive ()
  (che-test-execution-journal-fixture 0.2 "normal"
    (che-test-execution-journal-send job)
    (che-test-execution-journal-wait
     job (lambda () (eq (che-test-execution-journal-phase job) 'received)))
    (should-not (che-test-execution-journal-committed job))
    (let ((ticks (che-test-execution-journal-ticks job)))
      (che-test-execution-journal-wait
       job (lambda () (che-test-execution-journal-committed job)))
      (should (> (che-test-execution-journal-ticks job) (+ ticks 5))))
    (should (= (file-modes (expand-file-name "transitions.jsonl" root)) #o600))))

(ert-deftest che-execution-journal-spike-write-failure-is-not-commit ()
  (che-test-execution-journal-fixture 0 "write-failure"
    (che-test-execution-journal-send job)
    (che-test-execution-journal-wait
     job (lambda () (not (process-live-p (che-test-execution-journal-process job)))))
    (should-not (che-test-execution-journal-committed job))
    (should-not (file-exists-p (expand-file-name "transitions.jsonl" root)))
    (should (file-directory-p (expand-file-name ".writer" root)))))

(ert-deftest che-execution-journal-spike-successful-exit-with-lost-ack-is-unknown ()
  (che-test-execution-journal-fixture 0 "lost-ack"
    (che-test-execution-journal-send job)
    (che-test-execution-journal-wait
     job (lambda () (not (process-live-p (che-test-execution-journal-process job)))))
    (should (= 0 (process-exit-status (che-test-execution-journal-process job))))
    (should-not (che-test-execution-journal-committed job))
    (should (file-exists-p (expand-file-name "transitions.jsonl" root)))
    (should (file-directory-p (expand-file-name ".writer" root)))))

(ert-deftest che-execution-journal-spike-cancel-does-not-release-uncertainty ()
  (che-test-execution-journal-fixture 0.3 "normal"
    (che-test-execution-journal-send job)
    (che-test-execution-journal-wait
     job (lambda () (eq (che-test-execution-journal-phase job) 'received)))
    (che-test-execution-journal-cleanup job)
    (should-error (che-test-execution-journal-observe
                   job `((token . ,(che-test-execution-journal-token job))
                         (kind . "committed") (seq . 1)
                         (digest . ,(che-test-execution-journal-digest job)))))
    (should-not (che-test-execution-journal-committed job))
    (should (file-directory-p (expand-file-name ".writer" root)))))

(ert-deftest che-execution-journal-spike-refuses-foreign-sequence-phase-and-digest ()
  (dolist (frame '(((token . "foreign") (kind . "committed") (seq . 1) (digest . "exact"))
                   ((token . "owned") (kind . "committed") (seq . 2) (digest . "exact"))
                   ((token . "owned") (kind . "committed") (seq . 1) (digest . "wrong"))
                   ((token . "owned") (kind . "finished") (seq . 1) (digest . "exact"))))
    (let ((job (make-che-test-execution-journal :token "owned" :phase 'received
                                               :digest "exact")))
      (should-error (che-test-execution-journal-observe job frame))
      (should-not (che-test-execution-journal-committed job))))
  (let ((job (make-che-test-execution-journal :token "owned" :phase 'sent :digest "exact")))
    (should-error (che-test-execution-journal-observe
                   job '((token . "owned") (kind . "committed") (seq . 1) (digest . "exact"))))))

(ert-deftest che-execution-journal-spike-retained-lease-prevents-replay ()
  (che-test-execution-journal-fixture 0 "lost-ack"
    (che-test-execution-journal-send job)
    (che-test-execution-journal-wait
     job (lambda () (not (process-live-p (che-test-execution-journal-process job)))))
    (let ((before (file-attribute-size
                   (file-attributes (expand-file-name "transitions.jsonl" root))))
          (second (che-test-execution-journal-open root 0 "normal")))
      (unwind-protect
          (progn
            (che-test-execution-journal-wait
             second (lambda () (not (process-live-p (che-test-execution-journal-process second)))))
            (should-not (che-test-execution-journal-ready second))
            (should (= before (file-attribute-size
                              (file-attributes (expand-file-name "transitions.jsonl" root))))))
        (che-test-execution-journal-cleanup second)))))

(ert-deftest che-execution-journal-spike-clean-close-releases-owned-lease ()
  (che-test-execution-journal-fixture 0 "normal"
    (che-test-execution-journal-send job)
    (che-test-execution-journal-wait job (lambda () (che-test-execution-journal-committed job)))
    (process-send-string (che-test-execution-journal-process job)
                         (concat (json-encode
                                  `((token . ,(che-test-execution-journal-token job))
                                    (kind . "close") (seq . 2) (record . nil))) "\n"))
    (che-test-execution-journal-wait
     job (lambda () (not (process-live-p (che-test-execution-journal-process job)))))
    (should-not (file-exists-p (expand-file-name ".writer" root)))))

(ert-deftest che-execution-journal-spike-large-history-does-not-rewrite-prefix ()
  (let* ((root (make-temp-file "che-execution-journal-history-" t))
         (file (expand-file-name "transitions.jsonl" root))
         (line (concat (json-encode `((fixture . ,(make-string 1536 ?x)))) "\n"))
         job)
    (unwind-protect
        (progn
          ;; Synthetic history preparation is outside the measured UI path.
          (with-temp-file file (dotimes (_ 10000) (insert line)))
          (let ((size (file-attribute-size (file-attributes file)))
                (before (secure-hash 'sha256
                                     (with-temp-buffer
                                       (insert-file-contents-literally file)
                                       (buffer-string)))))
            (setq job (che-test-execution-journal-open root 0.2 "normal"))
            (che-test-execution-journal-wait
             job (lambda () (che-test-execution-journal-ready job)))
            (let ((send-ms (che-test-execution-journal-send job))
                  (ticks (che-test-execution-journal-ticks job)))
              (che-test-execution-journal-wait
               job (lambda () (che-test-execution-journal-committed job)))
              (message "JOURNAL-PROBE %s"
                       (json-encode
                        `((historyBytes . ,size) (historyEntries . 10000)
                          (workerLaunchReturnMs . ,(che-test-execution-journal-return-ms job))
                          (incrementalSendMs . ,send-ms)
                          (timerTicks . ,(- (che-test-execution-journal-ticks job) ticks)))))
              (should (> (- (che-test-execution-journal-ticks job) ticks) 5)))
            (should (< size (file-attribute-size (file-attributes file))))
            (should (equal before
                           (secure-hash 'sha256
                                        (with-temp-buffer
                                          (insert-file-contents-literally file nil 0 size)
                                          (buffer-string)))))))
      (when job (che-test-execution-journal-cleanup job))
      (delete-directory root t))))

(ert-deftest che-execution-journal-spike-cleanup-preserves-foreign-worker ()
  (che-test-execution-journal-fixture 0 "normal"
    (let* ((foreign-root (make-temp-file "che-execution-journal-foreign-" t))
           (foreign (che-test-execution-journal-open foreign-root 0 "normal")))
      (unwind-protect
          (progn
            (che-test-execution-journal-wait
             foreign (lambda () (che-test-execution-journal-ready foreign)))
            (che-test-execution-journal-cleanup job)
            (should (process-live-p (che-test-execution-journal-process foreign)))
            (che-test-execution-journal-send foreign)
            (che-test-execution-journal-wait
             foreign (lambda () (che-test-execution-journal-committed foreign))))
        (che-test-execution-journal-cleanup foreign)
        (delete-directory foreign-root t)))))

(ert-deftest che-execution-journal-spike-native-invalid-request-does-not-write ()
  (che-test-execution-journal-fixture 0 "normal"
    (process-send-string (che-test-execution-journal-process job)
                         "{\"token\":\"foreign\",\"kind\":\"transition\",\"seq\":1,\"record\":{}}\n")
    (che-test-execution-journal-wait
     job (lambda () (not (process-live-p (che-test-execution-journal-process job)))))
    (should-not (file-exists-p (expand-file-name "transitions.jsonl" root)))
    (should (= 2 (process-exit-status (che-test-execution-journal-process job))))))

(provide 'test-che-execution-journal-spike)
;;; test-che-execution-journal-spike.el ends here
