;;; che-session-writer-ownership-worker.el --- Captured owner retirement -*- lexical-binding: t -*-

;; Copyright (C) 2026 che contributors
;; License: 1PL (One Public License) - https://license.pub/1pl/

(require 'che-session-writer-reconcile-worker)

(defun che-session-writer-ownership-worker--archive-p (archive request session-id runtime token pid)
  "Verify the exact archived receipt in ARCHIVE for the captured REQUEST owner."
  (che-session-writer-reconcile-worker--directory archive)
  (let* ((sealed (che-session-writer-reconcile-worker--receipt (expand-file-name "receipt.json" archive)))
         (receipt (cdr sealed)) (job (alist-get 'job receipt)))
    (unless (and (equal (secure-hash 'sha256 (car sealed)) (alist-get 'receiptDigest request))
                 (equal (alist-get 'sessionId receipt) session-id)
                 (equal (alist-get 'runtimeId receipt) runtime)
                 (equal (alist-get 'token receipt) token) (equal (alist-get 'pid receipt) pid)
                 (seq-every-p (lambda (key) (equal (alist-get key job) (alist-get key request)))
                              '(jobId kind bytes sha256 runId))) (error "foreign archive"))
    (unless (equal (car sealed)
                   (car (che-session-writer-reconcile-worker--receipt (expand-file-name "receipt.json" archive))))
      (error "archive changed during inspection"))
    t))

(defun che-session-writer-ownership-worker-run (root session-id runtime token pid operation-token limit action)
  "Retire or observe the captured ROOT/SESSION-ID owner through ACTION."
  (let (job-id)
    (condition-case nil
        (let* ((request (che-session-writer-worker--read))
               (_ (setq job-id (alist-get 'jobId request)))
               (digest (alist-get 'receiptDigest request))
               (base (cl-remove-if (lambda (entry) (memq (car entry) '(receiptDigest outcome))) request))
               (parent (expand-file-name ".writer-receipts" root))
               (directory (expand-file-name session-id parent))
               (archive (expand-file-name (or digest "invalid") directory))
               (lease (expand-file-name (concat ".writers/" session-id) root)) outcome)
          (che-session-writer-worker--keys request '(token jobId kind bytes sha256 runId receiptDigest outcome))
          (unless (and (file-name-absolute-p root) (not (file-remote-p root))
                       (integerp pid) (> pid 0) (integerp limit) (> limit 0)
                       (equal (alist-get 'token request) operation-token)
                       (che-session-writer-worker--digest-p digest)
                       (string-match-p "\\`[A-Za-z0-9_-]+\\'" session-id)
                       (member (alist-get 'outcome request) '("written" "not-written" "read-unconfirmed" "no-job"))
                       (member action '("retire" "inspect-retirement"))) (error "invalid retirement"))
          (che-session-writer-reconcile-worker--directory root)
          (when (file-symlink-p archive) (error "linked archive"))
          (pcase action
            ("retire"
             (let ((observed (che-session-writer-reconcile-worker-inspect
                              root session-id runtime token pid operation-token limit base)))
               (unless (and (equal (plist-get observed :receipt-digest) digest)
                            (equal (plist-get observed :outcome) (alist-get 'outcome request)))
                 (error "retirement observation changed"))
               (che-session-writer-worker--directory parent)
               (che-session-writer-worker--directory directory)
               (when (or (file-symlink-p archive) (file-exists-p archive)) (error "archive already exists"))
               (let ((again (che-session-writer-reconcile-worker-inspect
                             root session-id runtime token pid operation-token limit base)))
                 (unless (and (equal (plist-get again :bytes) (plist-get observed :bytes))
                              (equal (plist-get again :outcome) (plist-get observed :outcome)))
                   (error "owner changed before retirement")))
               (rename-file lease archive)
               (setq outcome "retired")))
            ("inspect-retirement"
             (dolist (path (list parent directory))
               (when (or (file-symlink-p path) (file-exists-p path))
                 (che-session-writer-reconcile-worker--directory path)))
             (if (file-exists-p archive)
                 (progn
                   (che-session-writer-ownership-worker--archive-p archive request session-id runtime token pid)
                   (when (file-exists-p lease)
                     (che-session-writer-reconcile-worker--directory lease)
                     (let ((current (cdr (che-session-writer-reconcile-worker--receipt
                                          (expand-file-name "receipt.json" lease)))))
                       (when (equal (alist-get 'token current) token) (error "contradictory live lease"))))
                   (setq outcome "retired"))
               (let ((observed (che-session-writer-reconcile-worker-inspect
                                root session-id runtime token pid operation-token limit base)))
                 (unless (equal (plist-get observed :receipt-digest) digest) (error "lease changed"))
                 (setq outcome "not-retired")))))
          (che-session-writer-worker--reply operation-token job-id "ownership" 0
                                           `((outcome . ,outcome) (receiptDigest . ,digest))))
      (error (che-session-writer-worker--reply operation-token job-id "ownership" 0
                                             '((outcome . "conflict") (receiptDigest . nil)))))
    (kill-emacs 0)))

(provide 'che-session-writer-ownership-worker)

(when (equal (car command-line-args-left) "--che-session-ownership")
  (let ((args (cdr command-line-args-left)))
    (che-session-writer-ownership-worker-run
     (nth 0 args) (nth 1 args) (nth 2 args) (nth 3 args)
     (string-to-number (nth 4 args)) (nth 5 args) (string-to-number (nth 6 args)) (nth 7 args))))

;;; che-session-writer-ownership-worker.el ends here
