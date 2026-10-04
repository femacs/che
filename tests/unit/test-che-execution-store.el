;;; test-che-execution-store.el --- Incremental storage contract -*- lexical-binding: t; -*-
(require 'ert)
(require 'cl-lib)
(require 'test-helper)
(require 'che-execution-store)

(defun che-execution-store-test--wait (predicate)
  "Pump only the batch harness until PREDICATE is true."
  (let ((deadline (+ (float-time) 5)))
    (while (and (not (funcall predicate)) (< (float-time) deadline))
      (accept-process-output nil 0.01)))
  (should (funcall predicate)))

(defmacro che-execution-store-test--fixture (&rest body)
  "Run BODY with an exclusive temporary root and clean only its owner."
  (declare (indent 0))
  `(let ((root (make-temp-file "execution-store-fixture-" t)) store)
     (unwind-protect (progn ,@body)
       (when store (che-execution-store-abort store))
       (delete-directory root t))))

(defun che-execution-store-test--fault-worker (root forms)
  "Return an owned wrapper that injects FORMS into the real worker."
  (let ((file (expand-file-name "fixture-worker.el" root)))
    (with-temp-file file
      (insert ";;; fixture-worker.el -*- lexical-binding: t; -*-\n")
      (dolist (form forms) (prin1 form (current-buffer)) (insert "\n"))
      (prin1 `(load ,che-execution-store--worker-file nil t) (current-buffer)))
    file))

(ert-deftest che-execution-store-native-ordered-records-and-drain-close ()
  "Exact commits precede close, preserve Unicode and replace only one record."
  (che-execution-store-test--fixture
    (let ((che-execution-store--owners (make-hash-table :test 'equal)) results closed)
      (setq store (che-execution-store-open root))
      (che-execution-store-put store "one" "{\"id\":\"one\",\"text\":\"你好\\n世界\"}"
                               (lambda (status) (push (cons 'one status) results)))
      (che-execution-store-put store "two" "{\"id\":\"two\",\"status\":\"running\"}"
                               (lambda (status) (push (cons 'two status) results)))
      (che-execution-store-put store "one" "{\"id\":\"one\",\"text\":\"最新\"}"
                               (lambda (status) (push (cons 'updated status) results)))
      (che-execution-store-close store (lambda (status) (setq closed status)))
      (should-error (che-execution-store-put store "late" "{}" #'ignore))
      (che-execution-store-test--wait (lambda () closed))
      (should (eq closed 'closed))
      (should (equal (nreverse results) '((one . committed) (two . committed) (updated . committed))))
      (let ((files (directory-files (expand-file-name "records" root) t "\\.json\\'")))
        (should (= (length files) 2))
        (dolist (file files) (should (= (file-modes file) #o600))))
      (with-temp-buffer
        (insert-file-contents (expand-file-name (concat "records/" (secure-hash 'sha256 "one") ".json") root))
        (should (equal (buffer-string) "{\"id\":\"one\",\"text\":\"最新\"}")))
      (should-not (file-exists-p (expand-file-name ".writer" root)))
      (should (file-regular-p
               (expand-file-name (concat ".writer-closed-" (che-execution-store-token store) "/owner") root)))
      (should-not (process-live-p (che-execution-store-process store)))
      (should-not (process-live-p (che-execution-store-stderr store)))
      (should-not (che-execution-store-timer store)))))

(ert-deftest che-execution-store-native-delay-keeps-parent-responsive ()
  "Submitting one record never writes/scans history or waits in the producer."
  (che-execution-store-test--fixture
    (let* ((che-execution-store--owners (make-hash-table :test 'equal))
           (che-execution-store--worker-file
            (che-execution-store-test--fault-worker
             root '((advice-add 'write-region :before (lambda (&rest _) (sleep-for 0.15))))))
           (ticks 0) timer outcome job)
      (unwind-protect
          (progn
            (setq timer (run-at-time 0.005 0.005 (lambda () (cl-incf ticks))))
            (cl-letf (((symbol-function 'write-region) (lambda (&rest _) (ert-fail "Producer disk write")))
                      ((symbol-function 'directory-files) (lambda (&rest _) (ert-fail "Producer history scan")))
                      ((symbol-function 'accept-process-output) (lambda (&rest _) (ert-fail "Producer wait"))))
              (setq store (che-execution-store-open root)
                    job (che-execution-store-put store "bounded" "{\"id\":\"bounded\"}"
                                                  (lambda (status) (setq outcome status)))))
            (che-execution-store-test--wait (lambda () (eq (che-execution-store-job-status job) 'received)))
            (should-not outcome)
            (let ((before ticks))
              (che-execution-store-test--wait (lambda () outcome))
              (should (> ticks (+ before 5))))
            (should (eq outcome 'committed)))
        (when timer (cancel-timer timer))))))

(ert-deftest che-execution-store-native-lost-ack-freezes-without-replay ()
  "Worker exit zero and a visible file do not settle a commit."
  (che-execution-store-test--fixture
    (let* ((che-execution-store--owners (make-hash-table :test 'equal))
           (che-execution-store--worker-file
            (che-execution-store-test--fault-worker
             root '((advice-add 'rename-file :after
                               (lambda (_source target &rest _)
                                 (when (string-suffix-p ".json" target) (kill-emacs 0)))))))
           outcomes)
      (setq store (che-execution-store-open root))
      (che-execution-store-put store "sent" "{\"id\":\"sent\"}"
                               (lambda (status) (push (cons 'sent status) outcomes)))
      (che-execution-store-put store "unsent" "{\"id\":\"unsent\"}"
                               (lambda (status) (push (cons 'unsent status) outcomes)))
      (che-execution-store-test--wait (lambda () (eq (che-execution-store-status store) 'frozen)))
      (should (equal (nreverse outcomes) '((sent . unknown) (unsent . cancelled))))
      (should (= (length (directory-files (expand-file-name "records" root) nil "\\.json\\'")) 1))
      (should (file-directory-p (expand-file-name ".writer" root)))
      (should (eq store (che-execution-store-open root)))
      (should-error (che-execution-store-put store "retry" "{\"id\":\"retry\"}" #'ignore)))))

(ert-deftest che-execution-store-native-cancel-preserves-lease-and-foreign-process ()
  "Abort settles once and leaves another owner's process untouched."
  (che-execution-store-test--fixture
    (let* ((che-execution-store--owners (make-hash-table :test 'equal))
           (che-execution-store--worker-file
            (che-execution-store-test--fault-worker
             root '((advice-add 'write-region :before (lambda (&rest _) (sleep-for 0.2))))))
           (foreign (make-pipe-process :name "foreign-store-fixture" :noquery t))
           job outcomes)
      (unwind-protect
          (progn
            (setq store (che-execution-store-open root)
                  job (che-execution-store-put store "cancel" "{\"id\":\"cancel\"}"
                                               (lambda (status) (push status outcomes))))
            (che-execution-store-test--wait (lambda () (eq (che-execution-store-job-status job) 'received)))
            (che-execution-store-abort store)
            (che-execution-store-abort store)
            (should (equal outcomes '(unknown)))
            (should (file-directory-p (expand-file-name ".writer" root)))
            (should (process-live-p foreign)))
        (when (process-live-p foreign) (delete-process foreign))))))

(ert-deftest che-execution-store-native-timeout-retains-unknown-owner ()
  "A deadline terminates owned transport and refuses automatic replacement."
  (che-execution-store-test--fixture
    (let* ((che-execution-store--owners (make-hash-table :test 'equal))
           (che-execution-store--worker-file
            (che-execution-store-test--fault-worker
             root '((advice-add 'write-region :before (lambda (&rest _) (sleep-for 0.2))))))
           outcome)
      (setq store (che-execution-store-open root))
      (che-execution-store-test--wait (lambda () (che-execution-store-ready store)))
      (setf (che-execution-store-timeout store) 0.04)
      (che-execution-store-put store "timeout" "{\"id\":\"timeout\"}"
                               (lambda (status) (setq outcome status)))
      (che-execution-store-test--wait (lambda () outcome))
      (should (eq outcome 'unknown))
      (should (eq (che-execution-store-status store) 'frozen))
      (should-not (process-live-p (che-execution-store-process store)))
      (should-not (che-execution-store-timer store))
      (should (file-directory-p (expand-file-name ".writer" root))))))

(ert-deftest che-execution-store-native-second-writer-cannot-release-first-lease ()
  "A competing worker refuses without touching the live owner's lease or process."
  (che-execution-store-test--fixture
    (let ((che-execution-store--owners (make-hash-table :test 'equal)) second outcomes)
      (setq store (che-execution-store-open root))
      (che-execution-store-test--wait (lambda () (che-execution-store-ready store)))
      (unwind-protect
          (progn
            (let ((che-execution-store--owners (make-hash-table :test 'equal)))
              (setq second (che-execution-store-open root)))
            (che-execution-store-put second "foreign" "{\"id\":\"foreign\"}"
                                     (lambda (status) (push status outcomes)))
            (che-execution-store-test--wait
             (lambda () (eq (che-execution-store-status second) 'frozen)))
            (should (equal outcomes '(cancelled)))
            (should (file-directory-p (expand-file-name ".writer" root)))
            (should (process-live-p (che-execution-store-process store)))
            (should (eq (che-execution-store-status store) 'idle)))
        (when second (che-execution-store-abort second))))))

(ert-deftest che-execution-store-native-one-update-preserves-history-and-callback-isolation ()
  "One record commit leaves unrelated large history intact despite consumer errors."
  (che-execution-store-test--fixture
    (let ((che-execution-store--owners (make-hash-table :test 'equal)) closed outcome before)
      (make-directory (expand-file-name "records" root))
      (let ((history (expand-file-name "records/history-fixture.json" root)))
        (with-temp-file history (insert (make-string (* 10 1024 1024) ?x)))
        (setq before (with-temp-buffer (insert-file-contents-literally history)
                                      (secure-hash 'sha256 (current-buffer))))
        (setq store (che-execution-store-open root))
        (che-execution-store-put store "first" "{\"id\":\"first\"}"
                                 (lambda (_status) (error "Injected consumer error")))
        (che-execution-store-put store "second" "{\"id\":\"second\"}"
                                 (lambda (status) (setq outcome status)))
        (che-execution-store-close store (lambda (status) (setq closed status)))
        (che-execution-store-test--wait (lambda () closed))
        (should (eq outcome 'committed))
        (should (eq closed 'closed))
        (should (equal before (with-temp-buffer (insert-file-contents-literally history)
                                               (secure-hash 'sha256 (current-buffer)))))))))

(ert-deftest che-execution-store-refuses-foreign-phase-sequence-and-digest ()
  "Only a received active job with the exact identity can commit."
  (dolist (frame '(((token . "foreign") (kind . "committed") (seq . 1) (digest . "exact"))
                   ((token . "owned") (kind . "committed") (seq . 2) (digest . "exact"))
                   ((token . "owned") (kind . "committed") (seq . 1) (digest . "wrong"))
                   ((token . "owned") (kind . "received") (seq . 1) (digest . "exact"))))
    (let* ((job (che-execution-store--job-create :status 'received :sequence 1 :digest "exact" :body "x"))
           (store (che-execution-store--create :status 'writing :token "owned" :active job)))
      (should-error (che-execution-store--observe store frame))
      (should (eq (che-execution-store-job-status job) 'received)))))

(ert-deftest che-execution-store-admission-is-bounded-before-transport ()
  "Invalid admission neither dispatches nor increments queued bytes."
  (let ((store (che-execution-store--create :status 'starting)))
    (should-error (che-execution-store-put store "id" (make-string (1+ (* 128 1024)) ?x) #'ignore))
    (dotimes (index 64)
      (che-execution-store-put store (format "%s" index) "{}" #'ignore))
    (let ((before (che-execution-store-bytes store)))
      (should-error (che-execution-store-put store "overflow" "{}" #'ignore))
      (should (= before (che-execution-store-bytes store))))))


(defun che-execution-store-test--dead-owner (root phase &optional mismatch)
  "Write a dead owner's manifest and return its exact body for reconciliation."
  (should-not (process-attributes 1073741824))
  (should-not (process-attributes 1073741823))
  (make-directory (expand-file-name ".writer" root))
  (make-directory (expand-file-name "records" root))
  (let* ((body "{\"id\":\"old\",\"text\":\"旧记录\"}")
         (digest (secure-hash 'sha256 (encode-coding-string body 'utf-8-unix)))
         (coding-system-for-write 'utf-8-unix))
    (with-temp-file (expand-file-name (concat "records/" (secure-hash 'sha256 "old") ".json") root)
      (insert body))
    (with-temp-file (expand-file-name ".writer/owner" root)
      (insert (json-encode `((token . ,(make-string 64 ?a)) (workerPid . 1073741824)
                            (parentPid . 1073741823) (seq . 1) (id . "old")
                            (digest . ,(if mismatch (make-string 64 ?b) digest))
                            (phase . ,phase)))))
    body))

(ert-deftest che-execution-store-native-cold-reconcile-preserves-record-no-replay ()
  "Cold ownership reconciles dead workers and retains evidence without replay."
  (dolist (phase '("receiving" "committed"))
    (che-execution-store-test--fixture
      (let ((che-execution-store--owners (make-hash-table :test 'equal))
            (body (che-execution-store-test--dead-owner root phase)) outcome closed)
        (setq store (che-execution-store-open root))
        (che-execution-store-test--wait (lambda () (che-execution-store-ready store)))
        (let ((retired (expand-file-name (concat ".writer-unknown-" (make-string 64 ?a)) root)))
          (should (file-regular-p (expand-file-name "owner" retired)))
          (with-temp-buffer
            (insert-file-contents (expand-file-name "reconciliation" retired))
            (let ((receipt (json-parse-string (buffer-string) :object-type 'alist)))
              (should (eq (alist-get 'recordMatched receipt) t))
              (should (equal (alist-get 'id receipt) "old")))))
        (with-temp-buffer
          (insert-file-contents (expand-file-name (concat "records/" (secure-hash 'sha256 "old") ".json") root))
          (should (equal (buffer-string) body)))
        (should (= (length (directory-files (expand-file-name "records" root) nil "\\.json\\'")) 1))
        (che-execution-store-put store "new" "{\"id\":\"new\"}"
                                 (lambda (status) (setq outcome status)))
        (che-execution-store-close store (lambda (status) (setq closed status)))
        (che-execution-store-test--wait (lambda () closed))
        (should (eq outcome 'committed))
        (should (eq closed 'closed))))))

(ert-deftest che-execution-store-native-cold-refuses-unverifiable-owner ()
  "Digest mismatch, invalid manifests and a held reconciliation lock stay intact."
  (dolist (fault '(mismatch malformed lock))
    (che-execution-store-test--fixture
      (let ((che-execution-store--owners (make-hash-table :test 'equal)) outcome)
        (che-execution-store-test--dead-owner root "committed" (eq fault 'mismatch))
        (pcase fault
          ('malformed (with-temp-file (expand-file-name ".writer/owner" root) (insert "{}")))
          ('lock (make-directory (expand-file-name ".writer-reconciliation" root))))
        (let ((before (with-temp-buffer
                        (insert-file-contents-literally (expand-file-name ".writer/owner" root))
                        (buffer-string))))
          (setq store (che-execution-store-open root))
          (che-execution-store-put store "new" "{\"id\":\"new\"}"
                                   (lambda (status) (setq outcome status)))
          (che-execution-store-test--wait (lambda () (eq (che-execution-store-status store) 'frozen)))
          (should (eq outcome 'cancelled))
          (should-not (che-execution-store-ready store))
          (should (equal before (with-temp-buffer
                                  (insert-file-contents-literally (expand-file-name ".writer/owner" root))
                                  (buffer-string))))
          (should-not (file-exists-p
                       (expand-file-name (concat ".writer-unknown-" (make-string 64 ?a)) root)))
          (when (eq fault 'lock)
            (should (file-directory-p (expand-file-name ".writer-reconciliation" root)))))))))

(provide 'test-che-execution-store)
;;; test-che-execution-store.el ends here
