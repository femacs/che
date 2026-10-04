;;; che-execution-store.el --- Ordered incremental execution storage -*- lexical-binding: t; -*-
;; Copyright (C) 2026 che contributors
;; License: 1PL (One Public License) - https://license.pub/1pl/
;; No execution integration or filesystem effects occur merely on module load.
(require 'cl-lib)
(require 'json)
(require 'subr-x)

(defconst che-execution-store--worker-file
  (expand-file-name "che-execution-store-worker.el"
                    (file-name-directory (or load-file-name (locate-library "che-execution-store")))))
(defvar che-execution-store--owners (make-hash-table :test 'equal))
(cl-defstruct (che-execution-store-job (:constructor che-execution-store--job-create))
  id body digest callback status sequence)
(cl-defstruct (che-execution-store (:constructor che-execution-store--create))
  root token process stderr timer (timeout 30) (status 'starting) (sequence 0)
  ready rx active queue (bytes 0) closing close-callback)

(defun che-execution-store--notify (callback status)
  "Publish STATUS without allowing consumer errors to change storage state."
  (when callback
    (condition-case nil (funcall callback status)
      (error (message "Execution storage callback failed")))))

(defun che-execution-store--settle (job status)
  "Settle JOB once with STATUS and release its bounded payload."
  (unless (memq (che-execution-store-job-status job) '(committed failed cancelled unknown))
    (setf (che-execution-store-job-status job) status
          (che-execution-store-job-body job) nil)
    (che-execution-store--notify (che-execution-store-job-callback job) status)))

(defun che-execution-store--clear-timer (store)
  "Clear only STORE's deadline."
  (when (timerp (che-execution-store-timer store))
    (cancel-timer (che-execution-store-timer store)))
  (setf (che-execution-store-timer store) nil))

(defun che-execution-store--clear-pipes (store)
  "Release STORE's transport, leaving its filesystem lease untouched."
  (let ((process (che-execution-store-process store))
        (stderr (che-execution-store-stderr store)))
    (when (and (processp process) (process-live-p process)) (delete-process process))
    (when (and (processp stderr) (process-live-p stderr)) (delete-process stderr))))

(defun che-execution-store--freeze (store)
  "Freeze uncertain STORE without replaying active or queued work."
  (unless (memq (che-execution-store-status store) '(closed frozen))
    (let ((active (che-execution-store-active store))
          (queue (che-execution-store-queue store))
          (close (che-execution-store-close-callback store)))
      (setf (che-execution-store-status store) 'frozen
            (che-execution-store-active store) nil
            (che-execution-store-queue store) nil
            (che-execution-store-bytes store) 0
            (che-execution-store-close-callback store) nil)
      (che-execution-store--clear-timer store)
      (che-execution-store--clear-pipes store)
      (when active
        (che-execution-store--settle
         active (if (memq (che-execution-store-job-status active) '(sent received))
                    'unknown 'cancelled)))
      (dolist (job queue) (che-execution-store--settle job 'cancelled))
      (che-execution-store--notify close 'unknown))))

(defun che-execution-store--arm (store)
  "Arm a single deadline for STORE's current phase."
  (che-execution-store--clear-timer store)
  (setf (che-execution-store-timer store)
        (run-at-time (che-execution-store-timeout store) nil
                     #'che-execution-store--freeze store)))

(defun che-execution-store--send (store op &optional job)
  "Send one bounded OP for STORE, correlated with JOB when present."
  (let* ((sequence (cl-incf (che-execution-store-sequence store)))
         (frame (concat
                 (json-encode
                  `((token . ,(che-execution-store-token store)) (seq . ,sequence)
                    (op . ,op) (id . ,(and job (che-execution-store-job-id job)))
                    (body . ,(and job (che-execution-store-job-body job)))
                    (digest . ,(and job (che-execution-store-job-digest job))))) "\n")))
    (when (> (string-bytes frame) (* 512 1024)) (error "Execution storage frame exceeds quota"))
    (when job
      (setf (che-execution-store-job-sequence job) sequence
            (che-execution-store-job-status job) 'sent))
    (che-execution-store--arm store)
    (process-send-string (che-execution-store-process store) frame)))

(defun che-execution-store--dispatch (store)
  "Dispatch one admitted job or drain-close when STORE is idle."
  (when (and (eq (che-execution-store-status store) 'idle)
             (not (che-execution-store-active store)))
    (condition-case nil
        (if-let* ((job (pop (che-execution-store-queue store))))
            (progn
              (setf (che-execution-store-active store) job
                    (che-execution-store-status store) 'writing)
              (che-execution-store--send store "put" job))
          (when (che-execution-store-closing store)
            (setf (che-execution-store-status store) 'closing)
            (che-execution-store--send store "close")))
      (error (che-execution-store--freeze store)))))

(defun che-execution-store--observe (store frame)
  "Accept only an exact ordered FRAME acknowledgement for STORE."
  (unless (and (listp frame) (= (length frame) 4)
               (null (cl-set-exclusive-or (mapcar #'car frame) '(token kind seq digest)))
               (equal (alist-get 'token frame) (che-execution-store-token store)))
    (error "Invalid execution storage reply"))
  (let ((kind (alist-get 'kind frame)) (sequence (alist-get 'seq frame))
        (digest (alist-get 'digest frame)) (job (che-execution-store-active store)))
    (cond
     ((and (equal kind "ready") (eq (che-execution-store-status store) 'starting)
           (equal sequence 0) (null digest))
      (che-execution-store--clear-timer store)
      (setf (che-execution-store-ready store) t (che-execution-store-status store) 'idle)
      (che-execution-store--dispatch store))
     ((and job (equal sequence (che-execution-store-job-sequence job))
           (equal digest (che-execution-store-job-digest job)))
      (cond
       ((and (equal kind "received") (eq (che-execution-store-job-status job) 'sent))
        (setf (che-execution-store-job-status job) 'received))
       ((and (equal kind "committed") (eq (che-execution-store-job-status job) 'received))
        (che-execution-store--clear-timer store)
        (cl-decf (che-execution-store-bytes store) (string-bytes (che-execution-store-job-body job)))
        (setf (che-execution-store-active store) nil (che-execution-store-status store) 'idle)
        (che-execution-store--settle job 'committed)
        (che-execution-store--dispatch store))
       (t (error "Invalid execution storage commit phase"))))
     ((and (equal kind "closed") (eq (che-execution-store-status store) 'closing)
           (equal sequence (che-execution-store-sequence store)) (null digest))
      (let ((callback (che-execution-store-close-callback store)))
        (setf (che-execution-store-status store) 'closed
              (che-execution-store-close-callback store) nil)
        (che-execution-store--clear-timer store)
        (che-execution-store--clear-pipes store)
        (che-execution-store--notify callback 'closed)))
     (t (error "Unowned execution storage reply")))))

(defun che-execution-store--filter (store chunk)
  "Decode bounded lines from CHUNK, freezing STORE on malformed transport."
  (unless (memq (che-execution-store-status store) '(closed frozen))
    (condition-case nil
        (let ((text (concat (che-execution-store-rx store) chunk)))
          (while (string-match "\n" text)
            (let* ((end (match-beginning 0)) (line (substring text 0 end)))
              (when (> (string-bytes line) 4096) (error "Oversized storage reply"))
              (setq text (substring text (1+ end)))
              (che-execution-store--observe
               store (json-parse-string line :object-type 'alist :null-object nil))))
          (when (> (string-bytes text) 4096) (error "Oversized storage reply"))
          (setf (che-execution-store-rx store) text))
      (error (che-execution-store--freeze store)))))

(defun che-execution-store-open (root)
  "Return ROOT's exclusive asynchronous storage owner; do not replace a frozen owner."
  (let* ((root (directory-file-name (expand-file-name root)))
         (existing (gethash root che-execution-store--owners)))
    (if (and existing (not (eq (che-execution-store-status existing) 'closed))) existing
      (let ((store (che-execution-store--create
                    :root root :rx ""
                    :token (secure-hash 'sha256 (format "%s-%s-%s" (emacs-pid) (float-time) (random))))))
        (puthash root store che-execution-store--owners)
        (condition-case err
            (progn
              (setf (che-execution-store-stderr store)
                    (make-pipe-process :name "che-execution-store-stderr" :noquery t
                                       :filter #'ignore))
              (setf (che-execution-store-process store)
                    (make-process
                     :name "che-execution-store" :buffer nil :noquery t :connection-type 'pipe
                     :coding 'utf-8-unix :stderr (che-execution-store-stderr store)
                     :command (list (expand-file-name invocation-name invocation-directory)
                                    "-Q" "--batch" "-l" che-execution-store--worker-file
                                    "--" "--execution-store-worker" root (che-execution-store-token store)
                                    (number-to-string (emacs-pid)))
                     :filter (lambda (_process chunk) (che-execution-store--filter store chunk))
                     :sentinel (lambda (process _event)
                                 (unless (or (process-live-p process)
                                             (eq (che-execution-store-status store) 'closed))
                                   (che-execution-store--freeze store)))))
              (che-execution-store--arm store)
              store)
          (error (che-execution-store--freeze store) (signal (car err) (cdr err))))))))

(defun che-execution-store-put (store id body callback)
  "Admit a bounded record BODY for ID; CALLBACK receives the confirmed outcome."
  (unless (and (memq (che-execution-store-status store) '(starting idle writing))
               (not (che-execution-store-closing store))
               (stringp id) (> (length id) 0) (<= (string-bytes id) 1024)
               (stringp body) (<= (string-bytes body) (* 128 1024))
               (functionp callback)
               (< (+ (length (che-execution-store-queue store))
                     (if (che-execution-store-active store) 1 0)) 64)
               (<= (+ (che-execution-store-bytes store) (string-bytes body)) (* 4 1024 1024)))
    (error "Execution storage admission refused"))
  (let ((job (che-execution-store--job-create
              :id id :body (copy-sequence body) :callback callback :status 'queued
              :digest (secure-hash 'sha256 (encode-coding-string body 'utf-8-unix)))))
    (cl-incf (che-execution-store-bytes store) (string-bytes body))
    (setf (che-execution-store-queue store) (nconc (che-execution-store-queue store) (list job)))
    (che-execution-store--dispatch store)
    job))

(defun che-execution-store-close (store callback)
  "Drain admitted STORE writes, then confirm lease release through CALLBACK."
  (unless (and (memq (che-execution-store-status store) '(starting idle writing))
               (not (che-execution-store-closing store)) (functionp callback))
    (error "Execution storage close refused"))
  (setf (che-execution-store-closing store) t
        (che-execution-store-close-callback store) callback)
  (che-execution-store--dispatch store))

(defun che-execution-store-abort (store)
  "Abort STORE's owned transport, preserving its unknown lease and refusing replay."
  (che-execution-store--freeze store))

(provide 'che-execution-store)
;;; che-execution-store.el ends here
