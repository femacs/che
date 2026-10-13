;;; test-che-session-writer.el --- Native ordered storage tests -*- lexical-binding: t -*-

(require 'ert)
(require 'test-helper)
(require 'che-session-writer)

(defun che-test-writer-wait (predicate)
  "Pump only the batch test event loop until PREDICATE holds."
  (with-timeout (10 (ert-fail "Owned storage worker timeout"))
    (while (not (funcall predicate)) (accept-process-output nil 0.01))))

(defun che-test-writer-ready (writer)
  "Wait for WRITER startup to become authoritative."
  (che-test-writer-wait (lambda () (not (eq (che-session-writer-status writer) 'starting)))))

(defun che-test-writer-close (writer)
  "Clean test-owned WRITER, preserving unknown receipts until fixture teardown."
  (when writer
    (che-session-writer-close writer)
    (when (eq (che-session-writer-status writer) 'idle)
      (che-test-writer-wait (lambda () (not (eq (che-session-writer-status writer) 'idle)))))
    (when (eq (che-session-writer-status writer) 'closing)
      (che-test-writer-wait (lambda () (eq (che-session-writer-status writer) 'closed))))))

(defun che-test-writer-records (session &optional header)
  "Encode actual SESSION schema, optionally including HEADER."
  (concat (when header (concat (json-encode (che-session--header-entry session)) "\n"))
          (json-encode (che-session--state-entry session)) "\n"))

(defun che-test-writer-read (file)
  "Read FILE in this batch harness, never in the engine's callback path."
  (with-temp-buffer (insert-file-contents file) (buffer-string)))

(ert-deftest che-session-writer-journal-order-detach-and-real-reload ()
  (che-test-with-temp-dir
   (let* ((che-session-writer--owners (make-hash-table :test #'equal))
          (che-session-directory temp-dir)
          (che-session-auto-save nil)
          (session (che-session-create "first" 'gpt-4o))
          (first (che-test-writer-records session t))
          (writer (che-session-writer-open (che-session-id session) temp-dir)) results)
     (unwind-protect
         (progn
           (che-session-writer-submit writer 'append-jsonl first (lambda (value) (push value results)))
           (aset first 0 ?X)
           (setf (che-session-name session) "second")
           (che-session-writer-submit writer 'append-jsonl (che-test-writer-records session)
                                      (lambda (value) (push value results)))
           (che-test-writer-wait (lambda () (= (length results) 2)))
           (should (seq-every-p (lambda (item) (eq (plist-get item :status) 'committed)) results))
           (should (equal (che-session-name (che-session-load (che-session-id session))) "second")))
       (che-test-writer-close writer)))))

(ert-deftest che-session-writer-replace-is-atomic-and-shape-checked ()
  (che-test-with-temp-dir
   (let* ((che-session-writer--owners (make-hash-table :test #'equal))
          (che-session-auto-save nil) (session (che-session-create "replace" 'gpt-4o))
          (file (expand-file-name (concat (che-session-id session) ".jsonl") temp-dir))
          (payload (che-test-writer-records session t))
          (writer (che-session-writer-open (che-session-id session) temp-dir)) result)
     (unwind-protect
         (progn
           (with-temp-file file (insert "preserved until replace"))
           (che-session-writer-submit writer 'replace-jsonl payload (lambda (value) (setq result value)))
           (che-test-writer-wait (lambda () result))
           (should (eq (plist-get result :status) 'committed))
           (should (equal (che-test-writer-read file) payload)))
       (che-test-writer-close writer)))))

(ert-deftest che-session-writer-full-result-roundtrip-order-and-dedup ()
  (che-test-with-temp-dir
   (let* ((che-session-writer--owners (make-hash-table :test #'equal))
          (writer (che-session-writer-open "result-session" temp-dir))
          (text "中文\x00\ntrailing \t\n") refs result)
     (unwind-protect
         (progn
           (dotimes (_ 2)
             (che-session-writer-submit writer 'put-result text
                                        (lambda (value) (push (plist-get value :value) refs)) "run"))
           (che-test-writer-wait (lambda () (= (length refs) 2)))
           (should (equal (car refs) (cadr refs)))
           (should (= (length (directory-files (expand-file-name "results/result-session" temp-dir) nil "^[0-9a-f]+$")) 1))
           (che-session-writer-submit writer 'resolve-results (vector nil (car refs) (cadr refs))
                                      (lambda (value) (setq result value)) "run")
           (che-test-writer-wait (lambda () result))
           (should (eq (plist-get result :status) 'committed))
           (should (equal (plist-get result :value) (vector nil text text))))
       (che-test-writer-close writer)))))

(ert-deftest che-session-writer-queued-cancel-invalidates-only-suffix ()
  (che-test-with-temp-dir
   (let* ((che-session-writer--owners (make-hash-table :test #'equal))
          (writer (che-session-writer-open "queue-session" temp-dir)) results second)
     (unwind-protect
         (progn
           ;; Before startup hello, the queue is fully deterministic.
           (che-session-writer-submit writer 'put-result "first" (lambda (value) (push value results)) "run")
           (setq second (che-session-writer-submit writer 'put-result "second" (lambda (value) (push value results)) "run"))
           (che-session-writer-submit writer 'put-result "third" (lambda (value) (push value results)) "run")
           (che-session-writer-cancel writer second)
           (che-test-writer-wait (lambda () (= (length results) 3)))
           (should (= 2 (seq-count (lambda (value) (eq (plist-get value :status) 'cancelled)) results)))
           (should (= 1 (seq-count (lambda (value) (eq (plist-get value :status) 'committed)) results)))
           (should (eq (che-session-writer-status writer) 'idle)))
       (che-test-writer-close writer)))))

(ert-deftest che-session-writer-pending-quota-is-refusal-not-drop ()
  (che-test-with-temp-dir
   (let* ((che-session-writer--owners (make-hash-table :test #'equal))
          (che-session-writer-max-pending-jobs 1)
          (writer (che-session-writer-open "quota-session" temp-dir)) results)
     (unwind-protect
         (progn
           (che-session-writer-submit writer 'put-result "first" (lambda (value) (push value results)) "run")
           (che-session-writer-submit writer 'put-result "second" (lambda (value) (push value results)) "run")
           (should-error (che-session-writer-submit writer 'put-result "third" #'ignore "run"))
           (should (= (plist-get (che-session-writer-inspect writer) :pending-jobs) 1))
           (che-test-writer-wait (lambda () (= (length results) 2)))
           (should (seq-every-p (lambda (item) (eq (plist-get item :status) 'committed)) results)))
       (che-test-writer-close writer)))))

(ert-deftest che-session-writer-invalid-journal-freezes-and-preserves-prefix ()
  (che-test-with-temp-dir
   (let* ((che-session-writer--owners (make-hash-table :test #'equal))
          (che-session-auto-save nil) (session (che-session-create "prefix" 'gpt-4o))
          (file (expand-file-name (concat (che-session-id session) ".jsonl") temp-dir))
          (prefix (che-test-writer-records session t))
          (writer (che-session-writer-open (che-session-id session) temp-dir)) result)
     (unwind-protect
         (progn
           (with-temp-file file (insert prefix))
           (che-session-writer-submit writer 'append-jsonl "{\"type\":\"state\"}\n"
                                      (lambda (value) (setq result value)))
           (che-test-writer-wait (lambda () result))
           (should (eq (plist-get result :status) 'indeterminate))
           (should (equal (che-test-writer-read file) prefix))
           (should-not (process-live-p (che-session-writer-process writer)))
           (should-not (che-session-writer-timer writer))
           (should (file-exists-p (expand-file-name (concat ".writers/" (che-session-id session) "/receipt.json") temp-dir)))
           (should-error (che-session-writer-submit writer 'put-result "retry" #'ignore "run")))
       (che-test-writer-close writer)))))

(ert-deftest che-session-writer-refuses-foreign-result-and-same-size-tampering ()
  (dolist (mode '(foreign-session foreign-run missing tampered))
    (che-test-with-temp-dir
     (let* ((che-session-writer--owners (make-hash-table :test #'equal))
            (writer (che-session-writer-open "owner-session" temp-dir)) ref result)
       (unwind-protect
           (progn
             (che-session-writer-submit writer 'put-result "secret" (lambda (value) (setq ref (plist-get value :value))) "run")
             (che-test-writer-wait (lambda () ref))
             (let ((file (expand-file-name (concat "results/owner-session/" (alist-get 'sha256 ref)) temp-dir)))
               (pcase mode
                 ('foreign-session (setf (alist-get 'sessionId ref) "foreign"))
                 ('foreign-run (setf (alist-get 'runId ref) "foreign"))
                 ('missing (delete-file file))
                 ('tampered (with-temp-file file (insert "xxxxxx")))))
             (che-session-writer-submit writer 'resolve-results (vector ref) (lambda (value) (setq result value)) "run")
             (che-test-writer-wait (lambda () result))
             (should (eq (plist-get result :status) 'indeterminate)))
         (che-test-writer-close writer))))))

(ert-deftest che-session-writer-owner-reuse-and-foreign-runtime-refusal ()
  (che-test-with-temp-dir
   (let* ((che-session-writer--owners (make-hash-table :test #'equal))
          (writer (che-session-writer-open "owner-session" temp-dir "runtime")))
     (unwind-protect
         (progn
           (should (eq writer (che-session-writer-open "owner-session" temp-dir "runtime")))
           (should-error (che-session-writer-open "owner-session" temp-dir "foreign-runtime"))
           (che-test-writer-ready writer)
           (should (eq (che-session-writer-status writer) 'idle)))
       (che-test-writer-close writer)))))


(ert-deftest che-session-writer-close-before-ready-refuses-owner-reuse ()
  "Closing a starting owner must not return it as a new writable owner."
  (che-test-with-temp-dir
   (let* ((che-session-writer--owners (make-hash-table :test #'equal))
          (writer (che-session-writer-open "closing-owner" temp-dir "runtime"))
          replacement)
     (unwind-protect
         (progn
           (should (eq 'starting (che-session-writer-status writer)))
           (che-session-writer-close writer)
           (should (che-session-writer-closing writer))
           (should-error
            (che-session-writer-open "closing-owner" temp-dir "runtime"))
           (should (eq writer (gethash (che-session-writer-key writer)
                                      che-session-writer--owners)))
           (should-not (che-session-writer-queue writer))
           (che-test-writer-wait
            (lambda () (eq 'closed (che-session-writer-status writer))))
           (should-not (gethash (che-session-writer-key writer)
                                che-session-writer--owners))
           (setq replacement (che-session-writer-open "closing-owner" temp-dir "runtime"))
           (should-not (eq replacement writer))
           (che-test-writer-ready replacement)
           (should (eq 'idle (che-session-writer-status replacement))))
       (che-test-writer-close replacement)
       (che-test-writer-close writer)))))

(defun che-test-writer-wrapper (directory body)
  "Create a test-owned worker wrapper in DIRECTORY with instrumented BODY."
  (let ((file (expand-file-name "worker-wrapper.el" directory)))
    (with-temp-file file
      (insert ";;; -*- lexical-binding: t -*-\n")
      (prin1 `(let ((arguments command-line-args-left))
                (add-to-list 'load-path ,(file-name-directory che-session-writer--worker-file))
                (let ((command-line-args-left nil))
                  (load ,che-session-writer--worker-file nil t))
                ,body
                (apply #'che-session-writer-worker-run
                       (append (cl-subseq (cdr arguments) 0 4)
                               (mapcar #'string-to-number (nthcdr 5 arguments))))
                (kill-emacs 0)) (current-buffer)))
    file))

(ert-deftest che-session-writer-delayed-commit-keeps-parent-timers-responsive ()
  (che-test-with-temp-dir
   (let* ((che-session-writer--owners (make-hash-table :test #'equal))
          (che-session-writer--worker-file
           (che-test-writer-wrapper
            temp-dir '(advice-add 'che-session-writer-worker--atomic :before
                                 (lambda (file _bytes)
                                   (when (string-match-p "/results/" file) (sleep-for 0.25))))))
          (writer (che-session-writer-open "delayed-session" temp-dir))
          (ticks 0) (early nil) result timer)
     (unwind-protect
         (progn
           (che-test-writer-ready writer)
           (setq timer (run-at-time 0.005 0.005 (lambda () (cl-incf ticks))))
           (che-session-writer-submit writer 'put-result (make-string 110027 ?x)
                                      (lambda (value) (setq result value)) "run")
           (che-test-writer-wait (lambda () (eq (che-session-writer-status writer) 'awaiting-commit)))
           (setq early result)
           (che-test-writer-wait (lambda () result))
           (should-not early)
           (message "Storage delayed-commit probe: parent-ticks=%d payload-bytes=110027 child-delay=0.25" ticks)
           (should (> ticks 10))
           (should (eq (plist-get result :status) 'committed)))
       (when timer (cancel-timer timer))
       (che-test-writer-close writer)))))

(ert-deftest che-session-writer-lost-ack-keeps-actual-write-unknown-once ()
  (che-test-with-temp-dir
   (let* ((che-session-writer--owners (make-hash-table :test #'equal))
          (che-session-writer-timeout 0.8)
          (che-session-writer--worker-file
           (che-test-writer-wrapper
            temp-dir '(advice-add 'che-session-writer-worker--reply :around
                                 (lambda (function token job kind seq &optional fields)
                                   (unless (equal kind "committed")
                                     (funcall function token job kind seq fields))))))
          (writer (che-session-writer-open "lost-session" temp-dir)) results)
     (unwind-protect
         (progn
           (che-test-writer-ready writer)
           (che-session-writer-submit writer 'put-result "committed bytes"
                                      (lambda (value) (push value results)) "run")
           (che-test-writer-wait (lambda () results))
           (should (= (length results) 1))
           (should (eq (plist-get (car results) :status) 'indeterminate))
           (should (eq (che-session-writer-status writer) 'indeterminate))
           (should (che-session-writer-uncertain writer))
           (should (equal (plist-get (che-session-writer-inspect writer) :job-id)
                          (plist-get (car results) :job-id)))
           (should-not (che-session-writer-timer writer))
           (should-not (process-live-p (che-session-writer-process writer)))
           (let ((files (directory-files (expand-file-name "results/lost-session" temp-dir) t "^[0-9a-f]+$")))
             (should (= (length files) 1))
             (should (equal (che-test-writer-read (car files)) "committed bytes")))
           (should-error (che-session-writer-submit writer 'put-result "replay" #'ignore "run")))
       (che-test-writer-close writer)))))

(ert-deftest che-session-writer-active-cancel-and-late-reply-cannot-publish ()
  (che-test-with-temp-dir
   (let* ((che-session-writer--owners (make-hash-table :test #'equal))
          (writer (che-session-writer-open "cancel-session" temp-dir)) results)
     (unwind-protect
         (progn
           (che-test-writer-ready writer)
           (let ((id (che-session-writer-submit writer 'put-result "cancel me"
                                                (lambda (value) (push value results)) "run")))
             (che-session-writer-cancel writer id)
             (che-session-writer--filter
              writer (che-session-writer-process writer)
              (concat (json-encode `((token . ,(che-session-writer-token writer))
                                     (jobId . ,id) (kind . "committed") (seq . 2))) "\n")))
           (should (= (length results) 1))
           (should (eq (plist-get (car results) :status) 'cancelled))
           (should (eq (che-session-writer-status writer) 'indeterminate))
           (should-not (che-session-writer-timer writer))
           (should-not (process-live-p (che-session-writer-process writer))))
       (che-test-writer-close writer)))))

(ert-deftest che-session-writer-physical-lease-refuses-second-runtime ()
  (che-test-with-temp-dir
   (let* ((che-session-writer--owners (make-hash-table :test #'equal))
          (first (che-session-writer-open "lease-session" temp-dir "first")) second result)
     (unwind-protect
         (progn
           (che-test-writer-ready first)
           (let ((che-session-writer--owners (make-hash-table :test #'equal)))
             (setq second (che-session-writer-open "lease-session" temp-dir "second"))
             (che-test-writer-ready second)
             (should (eq (che-session-writer-status second) 'failed))
             (che-test-writer-close second))
           (should (eq (che-session-writer-status first) 'idle))
           (should (process-live-p (che-session-writer-process first)))
           (che-session-writer-submit first 'put-result "original owner"
                                      (lambda (value) (setq result value)) "run")
           (che-test-writer-wait (lambda () result))
           (should (eq (plist-get result :status) 'committed)))
       (che-test-writer-close first)))))

(ert-deftest che-session-writer-new-journal-header-must-precede-state ()
  (dolist (mode '(empty invalid-order))
    (che-test-with-temp-dir
     (let* ((che-session-writer--owners (make-hash-table :test #'equal))
            (che-session-auto-save nil) (session (che-session-create "shape" 'gpt-4o))
            (file (expand-file-name (concat (che-session-id session) ".jsonl") temp-dir))
            (writer (che-session-writer-open (che-session-id session) temp-dir)) result)
       (unwind-protect
           (progn
             (when (eq mode 'empty) (with-temp-file file))
             (che-session-writer-submit
              writer 'append-jsonl
              (if (eq mode 'empty) (che-test-writer-records session t)
                (concat (che-test-writer-records session)
                        (json-encode (che-session--header-entry session)) "\n"))
              (lambda (value) (setq result value)))
             (che-test-writer-wait (lambda () result))
             (if (eq mode 'empty)
                 (should (eq (plist-get result :status) 'committed))
               (should (eq (plist-get result :status) 'indeterminate))
               (should-not (file-exists-p file))))
         (che-test-writer-close writer))))))

(ert-deftest che-session-writer-nil-empty-and-byte-quota-remain-distinct ()
  (che-test-with-temp-dir
   (let* ((che-session-writer--owners (make-hash-table :test #'equal))
          (che-session-writer-max-pending-bytes 2)
          (writer (che-session-writer-open "empty-session" temp-dir)) ref result)
     (unwind-protect
         (progn
           (che-session-writer-submit writer 'put-result "" (lambda (value) (setq ref (plist-get value :value))) "run")
           (che-session-writer-submit writer 'put-result "ab" #'ignore "run")
           (should-error (che-session-writer-submit writer 'put-result "中" #'ignore "run"))
           (che-test-writer-wait (lambda () (and ref (eq (che-session-writer-status writer) 'idle))))
           (che-session-writer-submit writer 'resolve-results (vector nil ref)
                                      (lambda (value) (setq result value)) "run")
           (che-test-writer-wait (lambda () result))
           (should (equal (plist-get result :value) [nil ""])))
       (che-test-writer-close writer)))))


(ert-deftest che-session-writer-wrong-reply-identity-sequence-and-phase-freeze ()
  (dolist (mode '(token job sequence phase failure-sequence))
    (che-test-with-temp-dir
     (let* ((che-session-writer--owners (make-hash-table :test #'equal))
            (writer (che-session-writer-open "protocol-session" temp-dir)) results)
       (unwind-protect
           (progn
             (che-test-writer-ready writer)
             (let* ((id (che-session-writer-submit writer 'put-result "not yet committed"
                                                  (lambda (value) (push value results)) "run"))
                    (reply `((token . ,(che-session-writer-token writer))
                             (jobId . ,id) (kind . "begun") (seq . 0))))
               (pcase mode
                 ('token (setf (alist-get 'token reply) "foreign"))
                 ('job (setf (alist-get 'jobId reply) "foreign"))
                 ('sequence (setf (alist-get 'seq reply) 1))
                 ('phase (setf (alist-get 'kind reply) "committed"))
                 ('failure-sequence (setf (alist-get 'kind reply) "failed" (alist-get 'seq reply) 42)))
               (che-session-writer--filter writer (che-session-writer-process writer)
                                           (concat (json-encode reply) "\n")))
             (should (= (length results) 1))
             (should (eq (plist-get (car results) :status) 'indeterminate))
             (should-not (che-session-writer-timer writer))
             (should-not (process-live-p (che-session-writer-process writer))))
         (che-test-writer-close writer))))))

(ert-deftest che-session-writer-repairs-torn-tail-without-changing-prefix ()
  (che-test-with-temp-dir
   (let* ((che-session-writer--owners (make-hash-table :test #'equal))
          (che-session-auto-save nil) (che-session-directory temp-dir)
          (session (che-session-create "torn" 'gpt-4o))
          (file (expand-file-name (concat (che-session-id session) ".jsonl") temp-dir))
          (prefix (concat (che-test-writer-records session t) "{\"type\":\"state\""))
          (writer (che-session-writer-open (che-session-id session) temp-dir)) result)
     (unwind-protect
         (progn
           (with-temp-file file (insert prefix))
           (setf (che-session-name session) "after torn tail")
           (let ((payload (che-test-writer-records session)))
             (che-session-writer-submit writer 'append-jsonl payload (lambda (value) (setq result value)))
             (che-test-writer-wait (lambda () result))
             (should (eq (plist-get result :status) 'committed))
             (should (equal (che-test-writer-read file) (concat prefix "\n" payload)))
             (should (equal (che-session-name (che-session-load (che-session-id session))) "after torn tail"))))
       (che-test-writer-close writer)))))

(ert-deftest che-session-writer-refuses-symlink-and-keeps-private-modes ()
  (che-test-with-temp-dir
   (let* ((che-session-writer--owners (make-hash-table :test #'equal))
          (writer (che-session-writer-open "private-session" temp-dir)) ref)
     (unwind-protect
         (progn
           (che-session-writer-submit writer 'put-result "private" (lambda (value) (setq ref (plist-get value :value))) "run")
           (che-test-writer-wait (lambda () ref))
           (let* ((directory (expand-file-name "results/private-session" temp-dir))
                  (payload (expand-file-name (alist-get 'sha256 ref) directory))
                  (target (expand-file-name "unchanged-target" temp-dir))
                  (linked (expand-file-name "linked-session.jsonl" temp-dir)) foreign)
             (should (= (logand (file-modes directory) #o777) #o700))
             (should (= (logand (file-modes payload) #o777) #o600))
             (with-temp-file target (insert "preserved"))
             (make-symbolic-link target linked)
             (unwind-protect
                 (progn
                   (setq foreign (che-session-writer-open "linked-session" temp-dir))
                   (che-test-writer-ready foreign)
                   (should (eq (che-session-writer-status foreign) 'failed))
                   (should (equal (che-test-writer-read target) "preserved")))
               (che-test-writer-close foreign))))
       (che-test-writer-close writer)))))


(ert-deftest che-session-writer-owner-identity-is-detached-from-caller ()
  (che-test-with-temp-dir
   (let* ((che-session-writer--owners (make-hash-table :test #'equal))
          (session-id (copy-sequence "detached-session"))
          (runtime (copy-sequence "detached-runtime"))
          (writer (che-session-writer-open session-id temp-dir runtime)))
     (unwind-protect
         (progn
           (aset session-id 0 ?X)
           (aset runtime 0 ?X)
           (should (eq writer (che-session-writer-open "detached-session" temp-dir "detached-runtime")))
           (che-test-writer-ready writer)
           (should (eq (che-session-writer-status writer) 'idle)))
       (che-test-writer-close writer)))))


(defun che-test-writer-reconcile-setup (directory session-id body)
  "Open a test worker for SESSION-ID with BODY and a short owned deadline."
  (let ((che-session-writer--worker-file (che-test-writer-wrapper directory body))
        (che-session-writer-timeout 0.8))
    (che-session-writer-open session-id directory)))

(defun che-test-writer-drop-commit ()
  "Return worker instrumentation that loses only the final write acknowledgement."
  '(advice-add 'che-session-writer-worker--reply :around
               (lambda (function token job kind seq &optional fields)
                 (unless (equal kind "committed") (funcall function token job kind seq fields)))))

(ert-deftest che-session-writer-reconcile-written-keeps-original-terminal-and-files-unchanged ()
  (dolist (kind '(append-jsonl replace-jsonl put-result))
    (che-test-with-temp-dir
     (let* ((che-session-writer--owners (make-hash-table :test #'equal))
            (che-session-auto-save nil) (session (che-session-create "reconcile" 'gpt-4o))
            (id (che-session-id session))
            (writer (che-test-writer-reconcile-setup temp-dir id (che-test-writer-drop-commit)))
            (payload (if (eq kind 'put-result) "reconciled bytes" (che-test-writer-records session t)))
            (receipt (expand-file-name (concat ".writers/" id "/receipt.json") temp-dir)) results observed)
       (unwind-protect
           (progn
             (che-test-writer-ready writer)
             (che-session-writer-submit writer kind payload (lambda (value) (push value results)) "run")
             (che-test-writer-wait (lambda () results))
             (should (eq (plist-get (car results) :status) 'indeterminate))
             ;; Unknown writes retain scalar proof, not payload/Session closures.
             (let ((job (che-session-writer-uncertain writer)))
               (should-not (che-session-writer-job-bytes job))
               (should-not (che-session-writer-job-callback job))
               (should (= (che-session-writer-job-input-size job)
                          (length (encode-coding-string payload 'utf-8-unix)))))
             (let* ((before (che-test-writer-read receipt))
                    (target (if (eq kind 'put-result)
                                (expand-file-name (concat "results/" id "/"
                                                          (secure-hash 'sha256 (encode-coding-string payload 'utf-8-unix))) temp-dir)
                              (expand-file-name (concat id ".jsonl") temp-dir)))
                    (bytes (che-test-writer-read target))
                    (inspection (che-session-writer-reconcile writer (lambda (value) (setq observed value)))))
               (che-test-writer-wait (lambda () observed))
               (should (eq (plist-get observed :status) 'observed))
               (should (eq (plist-get observed :outcome) 'written))
               (should (equal before (che-test-writer-read receipt)))
               (should (equal bytes (che-test-writer-read target)))
               (should-not (process-live-p (che-session-writer-inspection-process inspection)))
               (should-not (che-session-writer-inspection-timer inspection))
               (should-not (che-session-writer-inspection-callback inspection)))
             (should (= (length results) 1))
             (should (eq (che-session-writer-status writer) 'indeterminate))
             (should-not (che-session-writer-queue writer))
             (should-error (che-session-writer-submit writer 'put-result "replay" #'ignore "run")))
         (che-test-writer-close writer))))))

(ert-deftest che-session-writer-reconcile-not-written-after-real-write-failure ()
  (che-test-with-temp-dir
   (let* ((che-session-writer--owners (make-hash-table :test #'equal))
          (writer (che-test-writer-reconcile-setup
                   temp-dir "unwritten-session"
                   '(advice-add 'che-session-writer-worker--atomic :before
                                (lambda (file _bytes) (when (string-match-p "/results/" file) (error "owned write failure"))))))
          result observed)
     (unwind-protect
         (progn
           (che-test-writer-ready writer)
           (che-session-writer-submit writer 'put-result "never committed" (lambda (value) (setq result value)) "run")
           (che-test-writer-wait (lambda () result))
           (che-session-writer-reconcile writer (lambda (value) (setq observed value)))
           (che-test-writer-wait (lambda () observed))
           (should (eq (plist-get observed :outcome) 'not-written))
           (should (file-exists-p (expand-file-name ".writers/unwritten-session/receipt.json" temp-dir))))
       (che-test-writer-close writer)))))

(ert-deftest che-session-writer-reconcile-real-short-append-is-partial-without-repair ()
  (che-test-with-temp-dir
   (let* ((che-session-writer--owners (make-hash-table :test #'equal))
          (che-session-auto-save nil) (session (che-session-create "partial" 'gpt-4o))
          (id (che-session-id session)) (file (expand-file-name (concat id ".jsonl") temp-dir))
          (prefix (che-test-writer-records session t))
          (writer (che-test-writer-reconcile-setup
                   temp-dir id
                   `(advice-add 'che-session-writer-worker--records :after
                                (lambda (bytes &rest _ignored)
                                  (let ((coding-system-for-write 'binary) (write-region-inhibit-fsync nil))
                                    (write-region (substring bytes 0 7) nil ,file 'append 'silent))
                                  (error "short append")))))
          result observed)
     (unwind-protect
         (progn
           (with-temp-file file (insert prefix))
           (che-test-writer-ready writer)
           (che-session-writer-submit writer 'append-jsonl (che-test-writer-records session)
                                      (lambda (value) (setq result value)))
           (che-test-writer-wait (lambda () result))
           (let ((short (che-test-writer-read file)))
             (should (= (length short) (+ (length prefix) 7)))
             (che-session-writer-reconcile writer (lambda (value) (setq observed value)))
             (che-test-writer-wait (lambda () observed))
             (should (eq (plist-get observed :outcome) 'partial))
             (should-error (che-session-writer-retire writer (che-session-writer-reconciliation writer) #'ignore))
             (should (equal short (che-test-writer-read file)))))
       (che-test-writer-close writer)))))

(ert-deftest che-session-writer-reconcile-conflicts-refuse-corrupt-or-foreign-evidence ()
  (require 'che-session-writer-worker)
  (dolist (mode '(digest runtime job live-pid same-size-target missing-target missing-receipt symlink-receipt))
    (che-test-with-temp-dir
     (let* ((che-session-writer--owners (make-hash-table :test #'equal))
            (writer (che-test-writer-reconcile-setup temp-dir "conflict-session" (che-test-writer-drop-commit)))
            (lease (expand-file-name ".writers/conflict-session" temp-dir))
            (receipt (expand-file-name "receipt.json" lease)) result observed)
       (unwind-protect
           (progn
             (che-test-writer-ready writer)
             (che-session-writer-submit writer 'put-result "original" (lambda (value) (setq result value)) "run")
             (che-test-writer-wait (lambda () result))
             (pcase mode
               ('digest (with-temp-file receipt (insert "{}")))
               ((or 'runtime 'job 'live-pid)
                (let* ((data (json-parse-string (che-test-writer-read receipt) :object-type 'alist :null-object nil))
                       (job (alist-get 'job data))
                       (owner (cl-remove-if (lambda (entry) (memq (car entry) '(job digest))) data)))
                  (pcase mode
                    ('runtime (setf (alist-get 'runtimeId owner) "foreign"))
                    ('job (setf (alist-get 'jobId job) "foreign"))
                    ('live-pid (setf (alist-get 'pid owner) (emacs-pid)
                                     (che-session-writer-pid writer) (emacs-pid))))
                  (che-session-writer-worker--receipt lease owner job)))
               ('same-size-target
                (with-temp-file (expand-file-name (concat "results/conflict-session/" (secure-hash 'sha256 "original")) temp-dir)
                  (insert "tampered")))
               ('missing-target (delete-file (expand-file-name (concat "results/conflict-session/" (secure-hash 'sha256 "original")) temp-dir)))
               ('missing-receipt (delete-file receipt))
               ('symlink-receipt
                (let ((other (expand-file-name "receipt-evidence" temp-dir)))
                  (rename-file receipt other) (make-symbolic-link other receipt))))
             (che-session-writer-reconcile writer (lambda (value) (setq observed value)))
             (che-test-writer-wait (lambda () observed))
             (should (eq (plist-get observed :status) 'observed))
             (should (eq (plist-get observed :outcome) 'conflict))
             (should-error (che-session-writer-retire writer (che-session-writer-reconciliation writer) #'ignore))
             (should (eq (che-session-writer-status writer) 'indeterminate)))
         (che-test-writer-close writer))))))

(ert-deftest che-session-writer-reconcile-journal-read-is-unconfirmed ()
  "A cold journal-read receipt has no write effect to recover or replay."
  (require 'che-session-writer-reconcile-worker)
  (dolist (status '("received" "committed"))
    (should (equal "read-unconfirmed"
                   (che-session-writer-reconcile-worker--target
                    temporary-file-directory "cold-read"
                    `((kind . "read-journal") (status . ,status)))))))

(ert-deftest che-session-writer-reconcile-read-does-not-republish-original-result ()
  (che-test-with-temp-dir
   (let* ((che-session-writer--owners (make-hash-table :test #'equal))
          (writer (che-session-writer-open "read-session" temp-dir)) results observed)
     (unwind-protect
         (progn
           (che-test-writer-ready writer)
           (che-session-writer-submit writer 'resolve-results
                                      (vector `((sessionId . "read-session") (runId . "run")
                                                (sha256 . ,(make-string 64 ?a)) (bytes . 1)))
                                      (lambda (value) (push value results)) "run")
           (che-test-writer-wait (lambda () results))
           (che-session-writer-reconcile writer (lambda (value) (setq observed value)))
           (che-test-writer-wait (lambda () observed))
           (should (eq (plist-get observed :outcome) 'read-unconfirmed))
           (should (= (length results) 1))
           (should (eq (che-session-writer-status writer) 'indeterminate)))
       (che-test-writer-close writer)))))

(ert-deftest che-session-writer-reconcile-cancel-cleans-only-inspection-once ()
  (che-test-with-temp-dir
   (let* ((che-session-writer--owners (make-hash-table :test #'equal))
          (writer (che-test-writer-reconcile-setup temp-dir "inspect-cancel" (che-test-writer-drop-commit)))
          result observations inspection)
     (unwind-protect
         (progn
           (che-test-writer-ready writer)
           (che-session-writer-submit writer 'put-result "unchanged" (lambda (value) (setq result value)) "run")
           (che-test-writer-wait (lambda () result))
           (setq inspection (che-session-writer-reconcile writer (lambda (value) (push value observations))))
           (should-error (che-session-writer-reconcile writer #'ignore))
           (che-session-writer-close writer)
           (che-session-writer-inspection-cancel inspection)
           (che-session-writer-inspection-cancel inspection)
           (che-session-writer--inspection-filter inspection (che-session-writer-inspection-process inspection) "late reply\n")
           (should (= (length observations) 1))
           (should (eq (plist-get (car observations) :status) 'cancelled))
           (should-not (process-live-p (che-session-writer-inspection-process inspection)))
           (should-not (che-session-writer-inspection-timer inspection))
           (should (file-exists-p (expand-file-name ".writers/inspect-cancel/receipt.json" temp-dir)))
           (should (eq (che-session-writer-status writer) 'indeterminate)))
       (che-test-writer-close writer)))))


(defun che-test-writer-inspection-wrapper (directory body)
  "Create a test-owned read helper in DIRECTORY with BODY instrumentation."
  (let ((file (expand-file-name "inspection-wrapper.el" directory)))
    (with-temp-file file
      (insert ";;; -*- lexical-binding: t -*-\n")
      (prin1 `(let ((args (cdr command-line-args-left)))
                (add-to-list 'load-path ,(file-name-directory che-session-writer--reconcile-file))
                (let ((command-line-args-left nil)) (load ,che-session-writer--reconcile-file nil t))
                ,body
                (che-session-writer-reconcile-worker-run
                 (nth 0 args) (nth 1 args) (nth 2 args) (nth 3 args)
                 (string-to-number (nth 4 args)) (nth 5 args) (string-to-number (nth 6 args))))
             (current-buffer)))
    file))

(ert-deftest che-session-writer-reconcile-deadline-keeps-write-classification-unknown ()
  (che-test-with-temp-dir
   (let* ((che-session-writer--owners (make-hash-table :test #'equal))
          (writer (che-test-writer-reconcile-setup temp-dir "inspect-deadline" (che-test-writer-drop-commit)))
          results observations inspection timer (ticks 0))
     (unwind-protect
         (progn
           (che-test-writer-ready writer)
           (che-session-writer-submit writer 'put-result "retained" (lambda (value) (push value results)) "run")
           (che-test-writer-wait (lambda () results))
           (let ((che-session-writer--reconcile-file
                  (che-test-writer-inspection-wrapper
                   temp-dir '(advice-add 'che-session-writer-reconcile-worker--target :before
                                        (lambda (&rest _args) (sleep-for 1.5))))))
             (setq timer (run-at-time 0.005 0.005 (lambda () (cl-incf ticks))))
             (setq inspection (che-session-writer-reconcile writer (lambda (value) (push value observations)))))
           (che-test-writer-wait (lambda () observations))
           (should (= (length observations) 1))
           (should (eq (plist-get (car observations) :status) 'indeterminate))
           (should-not (plist-get (car observations) :outcome))
           (should (> ticks 10))
           (should (= (length results) 1))
           (should-not (process-live-p (che-session-writer-inspection-process inspection)))
           (should-not (che-session-writer-inspection-timer inspection))
           (should (file-exists-p (expand-file-name ".writers/inspect-deadline/receipt.json" temp-dir)))
           (should (eq (che-session-writer-status writer) 'indeterminate)))
       (when timer (cancel-timer timer))
       (che-test-writer-close writer)))))

(ert-deftest che-session-writer-reconcile-malformed-reply-cannot-change-original-outcome ()
  (che-test-with-temp-dir
   (let* ((che-session-writer--owners (make-hash-table :test #'equal))
          (writer (che-test-writer-reconcile-setup temp-dir "inspect-protocol" (che-test-writer-drop-commit)))
          results)
     (unwind-protect
         (progn
           (che-test-writer-ready writer)
           (should-error (che-session-writer-reconcile writer #'ignore))
           (che-session-writer-submit writer 'put-result "original" (lambda (value) (push value results)) "run")
           (che-test-writer-wait (lambda () results))
           (dolist (mode '(token job phase sequence outcome size))
             (let* (observations
                    (inspection (che-session-writer-reconcile writer (lambda (value) (push value observations))))
                    (reply `((token . ,(che-session-writer-inspection-token inspection))
                             (jobId . ,(che-session-writer-inspection-job-id inspection))
                             (kind . "reconciled") (seq . 0) (outcome . "written")
                             (receiptDigest . ,(make-string 64 ?a)))))
               (pcase mode
                 ('token (setf (alist-get 'token reply) "foreign"))
                 ('job (setf (alist-get 'jobId reply) "foreign"))
                 ('phase (setf (alist-get 'kind reply) "committed"))
                 ('sequence (setf (alist-get 'seq reply) 1))
                 ('outcome (setf (alist-get 'outcome reply) "resume")))
               (che-session-writer--inspection-filter
                inspection (che-session-writer-inspection-process inspection)
                (if (eq mode 'size) (make-string 4097 ?x) (concat (json-encode reply) "\n")))
               (should (= (length observations) 1))
               (should (eq (plist-get (car observations) :status) 'failed))
               (should-not (process-live-p (che-session-writer-inspection-process inspection)))
               (should-not (che-session-writer-inspection-timer inspection))))
           (should (= (length results) 1))
           (should (eq (che-session-writer-status writer) 'indeterminate)))
       (che-test-writer-close writer)))))

(ert-deftest che-session-writer-reconcile-append-prefix-newline-and-foreign-suffix ()
  (dolist (mode '(complete-prefix missing-newline foreign-suffix))
    (che-test-with-temp-dir
     (let* ((che-session-writer--owners (make-hash-table :test #'equal))
            (che-session-auto-save nil) (session (che-session-create "prefix-observation" 'gpt-4o))
            (id (che-session-id session)) (file (expand-file-name (concat id ".jsonl") temp-dir))
            (prefix (che-test-writer-records session t))
            (writer (che-test-writer-reconcile-setup temp-dir id (che-test-writer-drop-commit)))
            result observed)
       (unwind-protect
           (progn
             (with-temp-file file (insert prefix (if (eq mode 'missing-newline) "{torn" "")))
             (che-test-writer-ready writer)
             (che-session-writer-submit writer 'append-jsonl (che-test-writer-records session)
                                        (lambda (value) (setq result value)))
             (che-test-writer-wait (lambda () result))
             (when (eq mode 'foreign-suffix) (write-region "foreign bytes" nil file 'append 'silent))
             (let ((bytes (che-test-writer-read file)))
               (che-session-writer-reconcile writer (lambda (value) (setq observed value)))
               (che-test-writer-wait (lambda () observed))
               (should (eq (plist-get observed :outcome) (if (eq mode 'foreign-suffix) 'conflict 'written)))
               (should (equal bytes (che-test-writer-read file)))))
         (che-test-writer-close writer))))))


(ert-deftest che-session-writer-reconcile-missing-or-linked-root-is-read-only-conflict ()
  (dolist (mode '(missing symlink))
    (che-test-with-temp-dir
     (let* ((che-session-writer--owners (make-hash-table :test #'equal))
            (root (expand-file-name "owned-store" temp-dir))
            (evidence (expand-file-name "retained-store" temp-dir)) writer result observed)
       (make-directory root)
       (setq writer (che-test-writer-reconcile-setup root "moved-session" (che-test-writer-drop-commit)))
       (unwind-protect
           (progn
             (che-test-writer-ready writer)
             (che-session-writer-submit writer 'put-result "keep evidence" (lambda (value) (setq result value)) "run")
             (che-test-writer-wait (lambda () result))
             (rename-file root evidence)
             (when (eq mode 'symlink) (make-symbolic-link evidence root))
             (che-session-writer-reconcile writer (lambda (value) (setq observed value)))
             (che-test-writer-wait (lambda () observed))
             (should (eq (plist-get observed :status) 'observed))
             (should (eq (plist-get observed :outcome) 'conflict))
             (should (file-exists-p (expand-file-name ".writers/moved-session/receipt.json" evidence)))
             (if (eq mode 'symlink) (should (file-symlink-p root))
               (should-not (file-exists-p root))))
         (che-test-writer-close writer))))))


(ert-deftest che-session-writer-trailing-slash-root-symlink-is-refused-before-claim ()
  (che-test-with-temp-dir
   (let* ((che-session-writer--owners (make-hash-table :test #'equal))
          (target (expand-file-name "preserved-root" temp-dir))
          (alias (expand-file-name "root-alias" temp-dir)) writer)
     (make-directory target)
     (with-temp-file (expand-file-name "marker" target) (insert "preserved"))
     (make-symbolic-link target alias)
     (unwind-protect
         (progn
           (setq writer (che-session-writer-open "linked-root-session" (file-name-as-directory alias)))
           (che-test-writer-ready writer)
           (should (eq (che-session-writer-status writer) 'failed))
           (should (equal (directory-files target nil "^[^.]" ) '("marker")))
           (should (equal (che-test-writer-read (expand-file-name "marker" target)) "preserved")))
       (che-test-writer-close writer)))))


(defun che-test-writer-retirement-wrapper (directory body)
  "Create a test-owned ownership helper in DIRECTORY with BODY instrumentation."
  (let ((file (expand-file-name "ownership-wrapper.el" directory)))
    (with-temp-file file
      (insert ";;; -*- lexical-binding: t -*-\n")
      (prin1 `(let ((args (cdr command-line-args-left)))
                (add-to-list 'load-path ,(file-name-directory che-session-writer--ownership-file))
                (let ((command-line-args-left nil)) (load ,che-session-writer--ownership-file nil t))
                ,body
                (che-session-writer-ownership-worker-run
                 (nth 0 args) (nth 1 args) (nth 2 args) (nth 3 args)
                 (string-to-number (nth 4 args)) (nth 5 args) (string-to-number (nth 6 args)) (nth 7 args)))
             (current-buffer)))
    file))

(ert-deftest che-session-writer-retire-archives-evidence-and-requires-explicit-new-owner ()
  (che-test-with-temp-dir
   (let* ((che-session-writer--owners (make-hash-table :test #'equal))
          (writer (che-test-writer-reconcile-setup temp-dir "retire-session" (che-test-writer-drop-commit)))
          results observed inspection retired next)
     (unwind-protect
         (progn
           (che-test-writer-ready writer)
           (che-session-writer-submit writer 'put-result "retained" (lambda (value) (push value results)) "run")
           (che-test-writer-wait (lambda () results))
           (should-error (che-session-writer-retire writer nil #'ignore))
           (setq inspection (che-session-writer-reconcile writer (lambda (value) (setq observed value))))
           (che-test-writer-wait (lambda () observed))
           (let* ((digest (che-session-writer-inspection-receipt-digest inspection))
                  (receipt (expand-file-name ".writers/retire-session/receipt.json" temp-dir))
                  (before (che-test-writer-read receipt))
                  (archive (expand-file-name (concat ".writer-receipts/retire-session/" digest "/receipt.json") temp-dir)))
             (che-session-writer-retire writer inspection (lambda (value) (setq retired value)))
             (che-test-writer-wait (lambda () retired))
             (should (eq (plist-get retired :outcome) 'retired))
             (should (equal before (che-test-writer-read archive)))
             (should-not (file-exists-p receipt))
             (should (eq (che-session-writer-status writer) 'closed))
             (should-not (gethash (che-session-writer-key writer) che-session-writer--owners))
             (should (= (length results) 1))
             (should (eq (plist-get (car results) :status) 'indeterminate))
             (setq next (che-session-writer-open "retire-session" temp-dir))
             (che-test-writer-ready next)
             (should (eq (che-session-writer-status next) 'idle))
             (should-not (equal (che-session-writer-token writer) (che-session-writer-token next)))))
       (che-test-writer-close next)
       (che-test-writer-close writer)))))

(ert-deftest che-session-writer-retire-refuses-target-or-receipt-drift ()
  (dolist (mode '(target receipt))
    (che-test-with-temp-dir
     (let* ((che-session-writer--owners (make-hash-table :test #'equal))
            (writer (che-test-writer-reconcile-setup temp-dir "retire-conflict" (che-test-writer-drop-commit)))
            result observed inspection retired)
       (unwind-protect
           (progn
             (che-test-writer-ready writer)
             (che-session-writer-submit writer 'put-result "original" (lambda (value) (setq result value)) "run")
             (che-test-writer-wait (lambda () result))
             (setq inspection (che-session-writer-reconcile writer (lambda (value) (setq observed value))))
             (che-test-writer-wait (lambda () observed))
             (if (eq mode 'target)
                 (with-temp-file (expand-file-name (concat "results/retire-conflict/" (secure-hash 'sha256 "original")) temp-dir)
                   (insert "tampered"))
               (with-temp-file (expand-file-name ".writers/retire-conflict/receipt.json" temp-dir) (insert "{}")))
             (che-session-writer-retire writer inspection (lambda (value) (setq retired value)))
             (che-test-writer-wait (lambda () retired))
             (should (eq (plist-get retired :outcome) 'conflict))
             (should (eq (che-session-writer-status writer) 'indeterminate))
             (should (file-exists-p (expand-file-name ".writers/retire-conflict" temp-dir))))
         (che-test-writer-close writer))))))

(ert-deftest che-session-writer-retire-lost-ack-is-inspected-without-renaming-again ()
  (che-test-with-temp-dir
   (let* ((che-session-writer--owners (make-hash-table :test #'equal))
          (writer (che-test-writer-reconcile-setup temp-dir "retire-lost" (che-test-writer-drop-commit)))
          result observed inspection retired checked operation)
     (unwind-protect
         (progn
           (che-test-writer-ready writer)
           (che-session-writer-submit writer 'put-result "retained" (lambda (value) (setq result value)) "run")
           (che-test-writer-wait (lambda () result))
           (setq inspection (che-session-writer-reconcile writer (lambda (value) (setq observed value))))
           (che-test-writer-wait (lambda () observed))
           (let ((che-session-writer--ownership-file
                  (che-test-writer-retirement-wrapper
                   temp-dir '(advice-add 'che-session-writer-worker--reply :around
                                        (lambda (function token job kind seq &optional fields)
                                          (unless (and (equal kind "ownership") (equal (alist-get 'outcome fields) "retired"))
                                            (funcall function token job kind seq fields)))))))
             (setq operation (che-session-writer-retire writer inspection (lambda (value) (setq retired value)))))
           (che-test-writer-wait (lambda () retired))
           (should (eq (plist-get retired :status) 'indeterminate))
           (should (eq (che-session-writer-status writer) 'indeterminate))
           (should-not (file-exists-p (expand-file-name ".writers/retire-lost" temp-dir)))
           (should-not (process-live-p (che-session-writer-inspection-process operation)))
           (che-session-writer-reconcile-retirement writer (lambda (value) (setq checked value)))
           (che-test-writer-wait (lambda () checked))
           (should (eq (plist-get checked :outcome) 'retired))
           (should (eq (che-session-writer-status writer) 'closed))
           (should (= (length (directory-files (expand-file-name ".writer-receipts/retire-lost" temp-dir) nil "^[0-9a-f]+$")) 1)))
       (che-test-writer-close writer)))))

(ert-deftest che-session-writer-retire-cancel-is-observed-not-retried ()
  (che-test-with-temp-dir
   (let* ((che-session-writer--owners (make-hash-table :test #'equal))
          (writer (che-test-writer-reconcile-setup temp-dir "retire-cancel" (che-test-writer-drop-commit)))
          result observed inspection retired checked operation)
     (unwind-protect
         (progn
           (che-test-writer-ready writer)
           (che-session-writer-submit writer 'put-result "retained" (lambda (value) (setq result value)) "run")
           (che-test-writer-wait (lambda () result))
           (setq inspection (che-session-writer-reconcile writer (lambda (value) (setq observed value))))
           (che-test-writer-wait (lambda () observed))
           (setq operation (che-session-writer-retire writer inspection (lambda (value) (setq retired value))))
           (che-session-writer-close writer)
           (should (eq (plist-get retired :status) 'cancelled))
           (should-not (process-live-p (che-session-writer-inspection-process operation)))
           (che-session-writer-reconcile-retirement writer (lambda (value) (setq checked value)))
           (che-test-writer-wait (lambda () checked))
           (should (eq (plist-get checked :outcome) 'not-retired))
           (should (eq (che-session-writer-status writer) 'indeterminate))
           (should (file-exists-p (expand-file-name ".writers/retire-cancel/receipt.json" temp-dir))))
       (che-test-writer-close writer)))))


(ert-deftest che-session-writer-retire-timeout-keeps-original-lease-and-parent-responsive ()
  (che-test-with-temp-dir
   (let* ((che-session-writer--owners (make-hash-table :test #'equal))
          (writer (che-test-writer-reconcile-setup temp-dir "retire-timeout" (che-test-writer-drop-commit)))
          result observed inspection retired checked operation timer (ticks 0))
     (unwind-protect
         (progn
           (che-test-writer-ready writer)
           (che-session-writer-submit writer 'put-result "retained" (lambda (value) (setq result value)) "run")
           (che-test-writer-wait (lambda () result))
           (setq inspection (che-session-writer-reconcile writer (lambda (value) (setq observed value))))
           (che-test-writer-wait (lambda () observed))
           (let ((che-session-writer--ownership-file
                  (che-test-writer-retirement-wrapper
                   temp-dir '(advice-add 'che-session-writer-worker--directory :before
                                        (lambda (path) (when (string-match-p "/.writer-receipts" path) (sleep-for 1.5)))))))
             (setq timer (run-at-time 0.005 0.005 (lambda () (cl-incf ticks))))
             (setq operation (che-session-writer-retire writer inspection (lambda (value) (setq retired value)))))
           (che-test-writer-wait (lambda () retired))
           (should (eq (plist-get retired :status) 'indeterminate))
           (should (> ticks 10))
           (should-not (process-live-p (che-session-writer-inspection-process operation)))
           (should-not (che-session-writer-inspection-timer operation))
           (che-session-writer-reconcile-retirement writer (lambda (value) (setq checked value)))
           (che-test-writer-wait (lambda () checked))
           (should (eq (plist-get checked :outcome) 'not-retired))
           (should (file-exists-p (expand-file-name ".writers/retire-timeout/receipt.json" temp-dir))))
       (when timer (cancel-timer timer))
       (che-test-writer-close writer)))))

(ert-deftest che-session-writer-retire-unknown-with-new-foreign-owner-does-not-steal ()
  (che-test-with-temp-dir
   (let* ((che-session-writer--owners (make-hash-table :test #'equal))
          (writer (che-test-writer-reconcile-setup temp-dir "retire-foreign" (che-test-writer-drop-commit)))
          result observed inspection retired checked foreign)
     (unwind-protect
         (progn
           (che-test-writer-ready writer)
           (che-session-writer-submit writer 'put-result "retained" (lambda (value) (setq result value)) "run")
           (che-test-writer-wait (lambda () result))
           (setq inspection (che-session-writer-reconcile writer (lambda (value) (setq observed value))))
           (che-test-writer-wait (lambda () observed))
           (let ((che-session-writer--ownership-file
                  (che-test-writer-retirement-wrapper
                   temp-dir '(advice-add 'che-session-writer-worker--reply :around
                                        (lambda (function token job kind seq &optional fields)
                                          (unless (equal (alist-get 'outcome fields) "retired")
                                            (funcall function token job kind seq fields)))))))
             (che-session-writer-retire writer inspection (lambda (value) (setq retired value))))
           (che-test-writer-wait (lambda () retired))
           (let ((che-session-writer--owners (make-hash-table :test #'equal)))
             (setq foreign (che-session-writer-open "retire-foreign" temp-dir "foreign-runtime"))
             (che-test-writer-ready foreign))
           (che-session-writer-reconcile-retirement writer (lambda (value) (setq checked value)))
           (che-test-writer-wait (lambda () checked))
           (should (eq (plist-get checked :outcome) 'retired))
           (should (process-live-p (che-session-writer-process foreign)))
           (should (eq (che-session-writer-status foreign) 'idle))
           (should (file-exists-p (expand-file-name ".writers/retire-foreign/receipt.json" temp-dir))))
       (che-test-writer-close foreign)
       (che-test-writer-close writer)))))

(ert-deftest che-session-writer-terminal-continuation-releases-owned-memory ()
  "Even throwing or reentrant continuations cannot retain payload or run twice."
  (che-test-with-temp-dir
   (let* ((che-session-writer--owners (make-hash-table :test #'equal))
          (writer (che-session-writer-open "released-memory" temp-dir))
          (payload (make-string 110027 ?x))
          job (calls 0) cleared)
     (unwind-protect
         (progn
           (che-test-writer-ready writer)
           (che-session-writer-submit
            writer 'put-result payload
            (lambda (_result)
              (cl-incf calls)
              (setq cleared (and (null (che-session-writer-job-bytes job))
                                 (null (che-session-writer-job-callback job))))
              (che-session-writer--callback job 'failed)
              (error "Owned test continuation failed")) "run")
           (setq job (che-session-writer-active writer))
           (che-test-writer-wait (lambda () (= calls 1)))
           (should cleared)
           (should (= (che-session-writer-job-input-size job) 110027))
           (should (eq (che-session-writer-job-status job) 'committed))
           (should (eq (che-session-writer-status writer) 'idle))
           (che-session-writer--callback job 'cancelled)
           (should (= calls 1))
           (should (equal (che-test-writer-read
                           (expand-file-name
                            (concat "results/released-memory/"
                                    (secure-hash 'sha256 payload)) temp-dir)) payload)))
       (che-test-writer-close writer)))))

(ert-deftest che-session-writer-journal-nested-duplicate-refuses-before-write ()
  "Every object, including one inside an array or using escapes, is unambiguous."
  (dolist (mode '(nested array escaped))
    (che-test-with-temp-dir
     (let* ((che-session-writer--owners (make-hash-table :test #'equal))
            (che-session-auto-save nil) (session (che-session-create "unique-keys"))
            (id (che-session-id session))
            (file (expand-file-name (concat id ".jsonl") temp-dir))
            (prefix (che-test-writer-records session t))
            (record (che-session--state-entry session))
            (duplicate '((key . 1) (key . 2))) writer result)
       (setf (alist-get 'metadata record)
             (list (cons 'nested (if (eq mode 'array) (vector duplicate) duplicate))))
       (let ((payload (concat (json-encode record) "\n")))
         (when (eq mode 'escaped)
           (setq payload
                 (replace-regexp-in-string
                  (concat (string 34) "key" (string 34) ":2")
                  (concat (string 34 92) "u006bey" (string 34) ":2") payload t t)))
         ;; The refusal must be duplicate membership, not malformed JSON.
         (let* ((parsed (json-parse-string payload :object-type 'alist :array-type 'array))
                (nested (alist-get 'nested (alist-get 'metadata parsed)))
                (object (if (eq mode 'array) (aref nested 0) nested)))
           (should (= (cl-count 'key object :key #'car) 2)))
         (unwind-protect
             (progn
               (with-temp-file file (insert prefix))
               (setq writer (che-session-writer-open id temp-dir))
               (che-session-writer-submit writer 'append-jsonl payload
                                          (lambda (value) (setq result value)))
               (che-test-writer-wait (lambda () result))
               (should (eq (plist-get result :status) 'indeterminate))
               (should (equal prefix (che-test-writer-read file)))
               (should-not (process-live-p (che-session-writer-process writer)))
               (should-error (che-session-writer-submit writer 'append-jsonl payload #'ignore)))
           (che-test-writer-close writer)))))))

(ert-deftest che-session-writer-journal-record-bound-precedes-decode ()
  "A record over the bound or blank must not allocate a decoded graph."
  (require 'che-session-writer-worker)
  (let ((decodes 0))
    (cl-letf (((symbol-function 'che-session-writer-worker--text)
               (lambda (&rest _) (cl-incf decodes) (error "Unexpected decoder"))))
      (should-error (che-session-writer-worker--records
                     (concat (make-string (1+ (* 8 1024 1024)) ?x) "\n") "bounded" t nil)
                    :type 'error)
      (should-error (che-session-writer-worker--records "\n" "bounded" t nil)
                    :type 'error)
      (should (= decodes 0)))))

(provide 'test-che-session-writer)

(defun che-test-writer-idle-request ()
  "Return the closed native request for an owner that accepted no job."
  '((token . "idle-inspection") (jobId . nil) (kind . nil)
    (bytes . nil) (sha256 . nil) (runId . nil)))

(ert-deftest che-session-writer-idle-owner-native-retirement-preserves-evidence ()
  (require 'che-session-writer-reconcile-worker)
  (che-test-with-temp-dir
   (let* ((che-session-writer--owners (make-hash-table :test #'equal))
          (writer (che-session-writer-open "idle-retirement" temp-dir))
          (receipt (expand-file-name ".writers/idle-retirement/receipt.json" temp-dir)))
    (unwind-protect
        (progn
          (che-test-writer-ready writer)
          (let ((pid (che-session-writer-pid writer)))
            (delete-process (che-session-writer-process writer))
            (che-test-writer-wait (lambda () (not (process-attributes pid))))
            (let* ((request (che-test-writer-idle-request))
                   (before (che-test-writer-read receipt))
                   (proof (che-session-writer-reconcile-worker-inspect
                           temp-dir "idle-retirement" (che-session-writer-runtime writer)
                           (che-session-writer-token writer) pid "idle-inspection" 65536 request))
                   (digest (plist-get proof :receipt-digest))
                   (archive (expand-file-name (concat ".writer-receipts/idle-retirement/" digest "/receipt.json") temp-dir)))
              (should (equal "no-job" (plist-get proof :outcome)))
              (should (equal before (che-test-writer-read receipt)))
              (with-temp-buffer
                (insert (json-encode (append request `((receiptDigest . ,digest) (outcome . "no-job")))) "\n")
                (let ((input (buffer-string)))
                  (erase-buffer) (insert input)
                  (should (= 0 (apply #'call-process-region (point-min) (point-max)
                    (expand-file-name invocation-name invocation-directory) t t nil
                    (append (list "-Q" "--batch" "-L" (file-name-directory che-session-writer--ownership-file)
                                  "-l" che-session-writer--ownership-file "--che-session-ownership"
                                  temp-dir "idle-retirement" (che-session-writer-runtime writer)
                                  (che-session-writer-token writer) (number-to-string pid)
                                  "idle-inspection" "65536" "retire") nil)))))
                (goto-char (point-min))
                (should (equal "retired" (alist-get 'outcome (json-parse-buffer :object-type 'alist)))))
              (should-not (file-exists-p receipt))
              (should (equal before (che-test-writer-read archive))))))
      (che-test-writer-close writer)))))

(ert-deftest che-session-writer-idle-inspection-refuses-live-foreign-and-nonempty-owners ()
  (require 'che-session-writer-reconcile-worker)
  (dolist (mode '(live foreign nonempty))
   (che-test-with-temp-dir
    (let* ((che-session-writer--owners (make-hash-table :test #'equal))
           (writer (che-session-writer-open "idle-refusal" temp-dir)) result)
     (unwind-protect
         (progn
          (che-test-writer-ready writer)
          (when (eq mode 'nonempty)
            (che-session-writer-submit writer 'put-result "retained" (lambda (value) (setq result value)) "idle-test-run")
            (che-test-writer-wait (lambda () result)))
          (let ((pid (che-session-writer-pid writer)))
            (unless (eq mode 'live)
              (delete-process (che-session-writer-process writer))
              (che-test-writer-wait (lambda () (not (process-attributes pid)))))
            (should-error (che-session-writer-reconcile-worker-inspect
                temp-dir "idle-refusal" (che-session-writer-runtime writer)
                (if (eq mode 'foreign) "foreign-owner" (che-session-writer-token writer))
                pid "idle-inspection" 65536 (che-test-writer-idle-request)))
            (should (file-exists-p (expand-file-name ".writers/idle-refusal/receipt.json" temp-dir)))))
       (che-test-writer-close writer))))))
