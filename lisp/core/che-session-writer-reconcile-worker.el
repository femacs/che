;;; che-session-writer-reconcile-worker.el --- Read-only storage observation -*- lexical-binding: t -*-

;; Copyright (C) 2026 che contributors
;; License: 1PL (One Public License) - https://license.pub/1pl/
;; Spec 059: this batch reader never claims or releases write ownership.

(require 'che-session-writer-worker)

(defun che-session-writer-reconcile-worker--directory (path)
  "Require an existing, nonsymlink PATH without creating it."
  (unless (and (not (file-symlink-p (directory-file-name path))) (file-directory-p path))
    (error "invalid inspection directory")))

(defun che-session-writer-reconcile-worker--receipt (file)
  "Read the bounded, sealed receipt at FILE."
  (let ((attrs (file-attributes (che-session-writer-worker--file file))))
    (unless (and attrs (<= (file-attribute-size attrs) 8192)) (error "invalid receipt"))
    (let* ((bytes (che-session-writer-worker--bytes file 0 (file-attribute-size attrs)))
           (value (json-parse-string (che-session-writer-worker--text bytes)
                                     :object-type 'alist :array-type 'array :null-object nil))
           (digest (alist-get 'digest value))
           (body (cl-remove 'digest value :key #'car)))
      (che-session-writer-worker--keys value '(sessionId runtimeId token pid job digest))
      (unless (and (che-session-writer-worker--digest-p digest)
                   (equal digest (secure-hash 'sha256 (encode-coding-string (json-encode body) 'utf-8-unix))))
        (error "changed receipt"))
      (cons bytes value))))

(defun che-session-writer-reconcile-worker--prefix-p (journal before)
  "Check JOURNAL against BEFORE's observed prefix identity and bounded tail."
  (let* ((attrs (file-attributes journal)) (size (alist-get 'size before)))
    (and attrs (>= (file-attribute-size attrs) size)
         (equal (format "%s" (file-attribute-inode-number attrs)) (alist-get 'inode before))
         (equal (secure-hash 'sha256
                             (che-session-writer-worker--bytes journal (max 0 (- size 8192)) size))
                (alist-get 'tail before)))))

(defun che-session-writer-reconcile-worker--target (root session-id job)
  "Observe the target of JOB under ROOT/SESSION-ID without modifying it."
  (let* ((kind (alist-get 'kind job)) (before (alist-get 'before job))
         (received (equal (alist-get 'status job) "received"))
         (size (alist-get 'bytes job)) (digest (alist-get 'sha256 job))
         (journal (expand-file-name (concat session-id ".jsonl") root)))
    (cond
     ((member kind '("resolve-results" "read-journal")) "read-unconfirmed")
     ((equal kind "put-result")
      (let* ((parent (expand-file-name "results" root))
             (directory (expand-file-name session-id parent))
             (file (expand-file-name digest directory)))
        (dolist (path (list parent directory))
          (when (or (file-symlink-p path) (file-exists-p path))
            (che-session-writer-reconcile-worker--directory path)))
        (let* ((first (che-session-writer-worker--observe file))
               (outcome (cond
                         ((null first) (if received "not-written" "conflict"))
                         ((and (= (alist-get 'size first) size)
                               (equal (secure-hash 'sha256 (che-session-writer-worker--bytes file)) digest))
                          "written")
                         (t "conflict"))))
          (if (equal first (che-session-writer-worker--observe file)) outcome "conflict"))))
     ((member kind '("append-jsonl" "replace-jsonl"))
      (let* ((first (che-session-writer-worker--observe journal))
             (outcome
              (cond
               ((and received (equal first before)) "not-written")
               ((equal kind "replace-jsonl")
                (if (and first (= (alist-get 'size first) size)
                         (equal (secure-hash 'sha256 (che-session-writer-worker--bytes journal)) digest))
                    "written" "conflict"))
               ((and first (or (null before) (che-session-writer-reconcile-worker--prefix-p journal before)))
                (let* ((offset (if before (alist-get 'size before) 0))
                       (newline (and (> offset 0)
                                     (not (equal (che-session-writer-worker--bytes journal (1- offset) offset) "\n"))))
                       (start (+ offset (if newline 1 0)))
                       (actual (alist-get 'size first)))
                  (cond
                   ((and (= actual (+ start size))
                         (or (not newline) (equal (che-session-writer-worker--bytes journal offset start) "\n"))
                         (equal (secure-hash 'sha256 (che-session-writer-worker--bytes journal start actual)) digest))
                    "written")
                   ((and received (< offset actual (+ start size))) "partial")
                   (t "conflict"))))
               (t "conflict"))))
        (if (equal first (che-session-writer-worker--observe journal)) outcome "conflict")))
     (t (error "invalid inspection kind")))))

(defun che-session-writer-reconcile-worker-inspect (root session-id runtime owner-token pid inspect-token limit request)
  "Read owned storage evidence for REQUEST without writing or releasing it.
All-null job fields inspect only a receipt whose job is null."
  (unless (and (file-name-absolute-p root) (not (file-remote-p root))
               (string-match-p "\\`[A-Za-z0-9_-]+\\'" session-id)
               (integerp pid) (> pid 0) (integerp limit) (> limit 0)) (error "invalid owner"))
  (che-session-writer-reconcile-worker--directory root)
  (setq root (file-name-as-directory (file-truename root)))
  (let* ((leases (expand-file-name ".writers" root))
         (lease (expand-file-name session-id leases))
         (file (expand-file-name "receipt.json" lease)))
    (che-session-writer-worker--keys request '(token jobId kind bytes sha256 runId))
    (unless (and (equal (alist-get 'token request) inspect-token)
                 (or (seq-every-p (lambda (key) (null (alist-get key request)))
                                  '(jobId kind bytes sha256 runId))
                     (and (stringp (alist-get 'jobId request)) (<= (length (alist-get 'jobId request)) 256)
			  (integerp (alist-get 'bytes request)) (<= 0 (alist-get 'bytes request) limit)
			  (che-session-writer-worker--digest-p (alist-get 'sha256 request))))) (error "invalid request"))
    (che-session-writer-reconcile-worker--directory leases)
    (che-session-writer-reconcile-worker--directory lease)
    (when (process-attributes pid) (error "owner still live"))
    (let* ((sealed (che-session-writer-reconcile-worker--receipt file))
           (receipt (cdr sealed)) (job (alist-get 'job receipt)))
      (unless (and (equal (alist-get 'sessionId receipt) session-id)
                   (equal (alist-get 'runtimeId receipt) runtime)
                   (equal (alist-get 'token receipt) owner-token)
                   (equal (alist-get 'pid receipt) pid)) (error "foreign receipt"))
      (if (null job)
          (unless (seq-every-p (lambda (key) (null (alist-get key request)))
                               '(jobId kind bytes sha256 runId))
            (error "idle receipt with job request"))
        (progn
          (che-session-writer-worker--keys job '(op token jobId seq kind bytes sha256 runId before status))
          (unless (and (equal (alist-get 'op job) "begin") (equal (alist-get 'token job) owner-token)
                       (eq (alist-get 'seq job) 0)
                       (member (alist-get 'status job) '("received" "committed"))
                       (seq-every-p (lambda (key) (equal (alist-get key job) (alist-get key request)))
                                    '(jobId kind bytes sha256 runId))) (error "foreign job"))
          (when-let* ((before (alist-get 'before job)))
            (che-session-writer-worker--keys before '(size inode modified tail))
            (unless (and (integerp (alist-get 'size before)) (>= (alist-get 'size before) 0)
                         (stringp (alist-get 'inode before)) (stringp (alist-get 'modified before))
                         (che-session-writer-worker--digest-p (alist-get 'tail before))) (error "invalid observation")))))
      (let ((outcome (if (null job) "no-job"
                       (che-session-writer-reconcile-worker--target root session-id job))))
        (unless (equal (car sealed) (car (che-session-writer-reconcile-worker--receipt file)))
          (error "receipt changed during inspection"))
        (list :outcome outcome :receipt-digest (secure-hash 'sha256 (car sealed))
              :lease lease :bytes (car sealed))))))

(defun che-session-writer-reconcile-worker-run (root session-id runtime owner-token pid inspect-token limit)
  "Read ROOT/SESSION-ID receipt for the captured owner; report one observation."
  (let (job-id)
    (condition-case nil
        (let* ((request (che-session-writer-worker--read))
               (_ (setq job-id (alist-get 'jobId request)))
               (result (che-session-writer-reconcile-worker-inspect
                        root session-id runtime owner-token pid inspect-token limit request)))
          (che-session-writer-worker--reply
           inspect-token job-id "reconciled" 0
           `((outcome . ,(plist-get result :outcome))
             (receiptDigest . ,(plist-get result :receipt-digest)))))
      (error (che-session-writer-worker--reply inspect-token job-id "reconciled" 0
                                               '((outcome . "conflict") (receiptDigest . nil)))))
    (kill-emacs 0)))

(provide 'che-session-writer-reconcile-worker)

(when (equal (car command-line-args-left) "--che-session-reconcile")
  (let ((args (cdr command-line-args-left)))
    (che-session-writer-reconcile-worker-run
     (nth 0 args) (nth 1 args) (nth 2 args) (nth 3 args)
     (string-to-number (or (nth 4 args) "0")) (nth 5 args) (string-to-number (or (nth 6 args) "0")))))

;;; che-session-writer-reconcile-worker.el ends here
