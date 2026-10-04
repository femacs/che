;;; che-session-writer.el --- Ordered asynchronous Session storage -*- lexical-binding: t -*-

;; Copyright (C) 2026 che contributors
;; License: 1PL (One Public License) - https://license.pub/1pl/
;; Spec 059 engine.  Session mutation APIs do not activate it yet.  No worker,
;; filesystem access or timer is started merely by loading this module.

(require 'cl-lib)
(require 'json)
(require 'subr-x)
(require 'che-session-restore-codec)

(declare-function che-session-restore-builder-close "che-session-restore-builder")
(declare-function che-session-restore-builder-create "che-session-restore-builder")
(declare-function che-session-restore-builder-step "che-session-restore-builder")
(declare-function che-session-restore-builder-submit "che-session-restore-builder")
(declare-function che-session-restore-builder-ready "che-session-restore-builder")
(declare-function che-session-restore-builder-end "che-session-restore-builder")
(declare-function che-session-restore-builder-take "che-session-restore-builder")
(declare-function che-session-id "che-session")

(defgroup che-session-writer nil "Ordered Session storage." :group 'chat)
(defcustom che-session-writer-max-job-bytes (* 32 1024 1024)
  "Maximum bytes per storage job." :type 'integer :group 'che-session-writer)
(defcustom che-session-writer-max-pending-bytes (* 8 1024 1024)
  "Maximum bytes queued behind the active job." :type 'integer :group 'che-session-writer)
(defcustom che-session-writer-max-pending-jobs 8
  "Maximum jobs queued behind the active job." :type 'integer :group 'che-session-writer)
(defcustom che-session-writer-timeout 30
  "Positive worker startup or active job deadline in seconds." :type 'number :group 'che-session-writer)

(defcustom che-session-writer-read-timeout 120
  "Positive total active read deadline in seconds, independent of write jobs."
  :type 'number :group 'che-session-writer)
(defcustom che-session-writer-max-read-source-bytes (* 4 1024 1024 1024)
  "Positive journal source limit, capped at the supported four GiB policy."
  :type 'integer :group 'che-session-writer)

(defcustom che-session-writer-read-memory-bytes (* 4 1024 1024 1024)
  "Positive cooperative worker RSS budget; this is not an OS hard limit."
  :type 'integer :group 'che-session-writer)

(defconst che-session-writer--runtime
  (format "storage-%d-%d" (emacs-pid) (round (* 1000000 (float-time)))))
(defconst che-session-writer--worker-file
  (expand-file-name "che-session-writer-worker.el"
                    (file-name-directory (or load-file-name (locate-library "che-session-writer")))))
(defconst che-session-writer--reconcile-file
  (expand-file-name "che-session-writer-reconcile-worker.el"
                   (file-name-directory (or load-file-name (locate-library "che-session-writer")))))
(defconst che-session-writer--ownership-file
  (expand-file-name "che-session-writer-ownership-worker.el"
                   (file-name-directory (or load-file-name (locate-library "che-session-writer")))))
(defvar che-session-writer--owners (make-hash-table :test #'equal))
(defvar che-session-writer--counter 0)

(cl-defstruct (che-session-writer-job (:constructor che-session-writer--job-create))
  id kind bytes input-size digest run-id callback status seq position output output-size output-digest count created restore-codec restore-manifest restore-records restore-tail restore-builder restore-pending restore-construction restore-timer)
(cl-defstruct (che-session-writer (:constructor che-session-writer--create))
  key session-id directory runtime token process stderr status ready closing queue active uncertain
  timer rx expected-kind expected-seq limit pending-bytes pending-jobs timeout read-timeout read-source-limit read-memory-limit ordinal pid reconciliation retirement)
(cl-defstruct (che-session-writer-inspection (:constructor che-session-writer--inspection-create))
  process stderr timer done callback rx token job-id mode owner status outcome receipt-digest expected-digest baseline-outcome)

(defun che-session-writer--keys (value keys)
  "Require VALUE to have exactly KEYS."
  (unless (and (listp value) (= (length value) (length keys))
               (null (cl-set-exclusive-or (mapcar #'car value) keys)))
    (error "Invalid storage reply")))

(defun che-session-writer--timer-clear (writer)
  "Clear only WRITER's owned deadline timer."
  (when (timerp (che-session-writer-timer writer)) (cancel-timer (che-session-writer-timer writer)))
  (setf (che-session-writer-timer writer) nil))

(defun che-session-writer--callback (job status &optional value)
  "Report JOB's STATUS and VALUE once, releasing terminal payload and callback."
  (unless (memq (che-session-writer-job-status job) '(committed failed cancelled indeterminate))
    (let ((callback (che-session-writer-job-callback job)))
      (setf (che-session-writer-job-status job) status
            (che-session-writer-job-callback job) nil
            (che-session-writer-job-bytes job) nil)
    (when (timerp (che-session-writer-job-restore-timer job))
      (cancel-timer (che-session-writer-job-restore-timer job)))
    (when (che-session-writer-job-restore-builder job)
      (che-session-restore-builder-close (che-session-writer-job-restore-builder job)))
    (when (che-session-writer-job-restore-codec job)
      (che-session-restore-codec-close (che-session-writer-job-restore-codec job)))
    (setf (che-session-writer-job-restore-timer job) nil
          (che-session-writer-job-restore-records job) nil
          (che-session-writer-job-restore-tail job) nil
          (che-session-writer-job-restore-builder job) nil
          (che-session-writer-job-restore-pending job) nil
          (che-session-writer-job-restore-construction job) nil)
    (when (buffer-live-p (che-session-writer-job-output job))
      (kill-buffer (che-session-writer-job-output job)))
    (setf (che-session-writer-job-output job) nil)
    (condition-case nil
        (funcall callback
                 (list :status status :job-id (copy-sequence (che-session-writer-job-id job)) :value value))
      (error (message "Session storage callback failed"))))))

(defun che-session-writer--pipes-clear (writer)
  "Clean only WRITER's owned worker and stderr pipe."
  (when-let* ((process (che-session-writer-process writer)))
    (when (process-live-p process) (delete-process process)))
  (when-let* ((buffer (che-session-writer-stderr writer)))
    (when (buffer-live-p buffer)
      (when-let* ((pipe (get-buffer-process buffer)))
        (when (process-live-p pipe) (delete-process pipe)))
      (kill-buffer buffer)))
  (setf (che-session-writer-stderr writer) nil))

(defun che-session-writer--freeze (writer status &optional active-outcome)
  "Freeze WRITER in STATUS without replay, preserving its uncertain job."
  (unless (memq (che-session-writer-status writer) '(closed failed indeterminate))
    (let ((active (che-session-writer-active writer)) (queue (che-session-writer-queue writer)))
      (setf (che-session-writer-status writer) status
            (che-session-writer-uncertain writer) active
            (che-session-writer-active writer) nil (che-session-writer-queue writer) nil)
      (che-session-writer--timer-clear writer)
      (che-session-writer--pipes-clear writer)
      (when active (che-session-writer--callback active (or active-outcome status)))
      (dolist (job queue)
        (che-session-writer--callback job 'cancelled)
        (setf (che-session-writer-job-bytes job) nil)))))

(defun che-session-writer--arm (writer)
  "Arm the frozen policy deadline for WRITER's current operation."
  (che-session-writer--timer-clear writer)
  (let ((job (che-session-writer-active writer)))
    (setf (che-session-writer-timer writer)
          (run-at-time (if (and job (eq (che-session-writer-job-kind job) 'read-journal))
                           (che-session-writer-read-timeout writer)
                         (che-session-writer-timeout writer)) nil
                       (lambda ()
                         (when (eq job (che-session-writer-active writer))
                           (che-session-writer--freeze writer 'indeterminate)))))))

(defun che-session-writer--send (writer op seq &optional fields expected)
  "Send one bounded OP/SEQ frame with FIELDS, expecting EXPECTED."
  (let* ((job (che-session-writer-active writer))
         (frame (append `((op . ,op) (token . ,(che-session-writer-token writer))
                          (jobId . ,(and job (che-session-writer-job-id job))) (seq . ,seq)) fields))
         (line (concat (json-encode frame) "\n")))
    (when (> (string-bytes line) 4096) (error "Storage frame exceeds quota"))
    (setf (che-session-writer-expected-kind writer) expected
          (che-session-writer-expected-seq writer) seq)
    (process-send-string (che-session-writer-process writer) line)))

(defun che-session-writer--next (writer)
  "Send at most one successor input frame for WRITER's active job."
  (let* ((job (che-session-writer-active writer))
         (bytes (che-session-writer-job-bytes job))
         (position (che-session-writer-job-position job))
         (seq (cl-incf (che-session-writer-job-seq job))))
    (if (= position (length bytes))
        (progn
          (setf (che-session-writer-status writer) 'awaiting-commit)
          (che-session-writer--send writer "commit" seq nil
                                    (pcase (che-session-writer-job-kind job)
                                      ('read-journal "restore-ready")
                                      ('resolve-results "result-ready")
                                      (_ "committed"))))
      (let ((end (min (length bytes) (+ position 2048))))
        (setf (che-session-writer-job-position job) end)
        (che-session-writer--send writer "chunk" seq
                                  `((data . ,(base64-encode-string (substring bytes position end) t))) "credit")))))

(defun che-session-writer--pull (writer)
  "Request one output frame, returning credit only after owned consumption."
  (let* ((job (che-session-writer-active writer))
         (codec (che-session-writer-job-restore-codec job))
         (finished (if codec
                       (= (che-session-restore-codec-packets codec)
                          (alist-get 'packetCount (che-session-writer-job-restore-manifest job)))
                     (= (with-current-buffer (che-session-writer-job-output job) (buffer-size))
                        (che-session-writer-job-output-size job)))))
    (che-session-writer--send writer "pull" (cl-incf (che-session-writer-job-seq job)) nil
                              (if finished "read-complete" "data"))))

(defun che-session-writer--restore-manifest (manifest)
  "Validate a closed bounded restoration MANIFEST before private allocation."
  (che-session-writer--keys
   manifest '(status reason chain sha256 bytes revision context records
              projectionBytes projectionSha256 resultCount resultBytes
              projectionRecordCount wireBytes packetCount wireSha256 packetChain))
  (che-session-writer--keys (alist-get 'records manifest) '(header state message unrecorded))
  (unless (and (che-session-writer--read-manifest-base-p manifest)
               (cl-every (lambda (key) (let ((v (alist-get key manifest)))
                                        (and (integerp v) (<= 0 v))))
                         '(projectionBytes resultCount resultBytes projectionRecordCount wireBytes packetCount))
               (<= (alist-get 'projectionBytes manifest) (* 64 1024 1024))
               (<= (alist-get 'resultBytes manifest) (* 64 1024 1024))
               (<= (alist-get 'wireBytes manifest) (* 256 1024 1024))
               (<= (alist-get 'packetCount manifest) (alist-get 'wireBytes manifest)))
    (error "Invalid restoration manifest"))
  (if (equal (alist-get 'status manifest) "complete")
      (progn
        (che-session-writer--keys (alist-get 'context manifest)
                                 '(revision runId taskId profileId capabilitySnapshotId observer))
        (unless (and (null (alist-get 'reason manifest))
                     (equal (alist-get 'chain manifest) "increasing")
                     (= (alist-get 'header (alist-get 'records manifest)) 1)
                     (> (alist-get 'state (alist-get 'records manifest)) 0)
                     (<= (alist-get 'message (alist-get 'records manifest)) 100000)
                     (= (alist-get 'unrecorded (alist-get 'records manifest)) 0)
                     (integerp (alist-get 'revision manifest))
                     (= (alist-get 'revision manifest) (alist-get 'revision (alist-get 'context manifest)))
                     (let ((run (alist-get 'runId (alist-get 'context manifest))))
                       (and (stringp run) (< 0 (length run) 257)))
                     (cl-every (lambda (key)
                                 (let ((value (alist-get key (alist-get 'context manifest))))
                                   (or (null value) (and (stringp value) (< 0 (length value) 257)))))
                               '(taskId profileId capabilitySnapshotId))
                     (member (alist-get 'observer (alist-get 'context manifest))
                             '(nil "running" "pause" "hold" "stop"))
                     (<= 1 (alist-get 'bytes manifest) (* 4 1024 1024 1024))
                     (> (alist-get 'projectionBytes manifest) 0)
                     (<= (alist-get 'resultBytes manifest) (alist-get 'projectionBytes manifest))
                     (or (> (alist-get 'resultCount manifest) 0)
                         (= (alist-get 'resultBytes manifest) 0))
                     (<= (alist-get 'projectionRecordCount manifest) 100003)
                     (> (alist-get 'packetCount manifest) 0)
                   (= (alist-get 'projectionRecordCount manifest)
                      (+ 2 (alist-get 'message (alist-get 'records manifest))
                         (alist-get 'resultCount manifest)))
                   (cl-every (lambda (key) (let ((v (alist-get key manifest)))
                                            (and (stringp v) (string-match-p "\\`[0-9a-f]\\{64\\}\\'" v))))
                             '(sha256 projectionSha256 wireSha256 packetChain)))
          (error "Incomplete restoration manifest")))
    (unless (and (= (alist-get 'packetCount manifest) 0)
                 (= (alist-get 'wireBytes manifest) 0)
                 (= (alist-get 'projectionRecordCount manifest) 0))
      (error "Unverified restoration output"))))

(defun che-session-writer--restore-record (job record)
  "Retain one private RECORD in JOB in wire order with constant append work."
  (let ((cell (list record)))
    (if (che-session-writer-job-restore-tail job)
        (setcdr (che-session-writer-job-restore-tail job) cell)
      (setf (che-session-writer-job-restore-records job) cell))
    (setf (che-session-writer-job-restore-tail job) cell)))

(defun che-session-writer--restore-owned-p (writer job)
  "Return non-nil only while JOB retains its original active WRITER."
  (and (eq job (che-session-writer-active writer))
       (eq writer (gethash (che-session-writer-key writer) che-session-writer--owners))
       (not (memq (che-session-writer-status writer) '(closed failed indeterminate)))))

(defun che-session-writer--restore-consume (writer job)
  "Spend at most64 construction advances/soft2ms before yielding packet credit."
  (when (che-session-writer--restore-owned-p writer job)
    (condition-case nil
        (let ((builder (che-session-writer-job-restore-builder job))
              (start (float-time)) (count 0) done)
          (while (and (not done) (< count 64) (< (- (float-time) start) 0.002))
            (let ((idle (che-session-restore-builder-step
                         builder 1 (max 0.000001 (- 0.002 (- (float-time) start))))))
              (cl-incf count)
              (when idle
                (cond
                 ((che-session-writer-job-restore-pending job)
                  (che-session-restore-builder-submit
                   builder (pop (che-session-writer-job-restore-pending job))))
                 ((= (che-session-restore-codec-packets (che-session-writer-job-restore-codec job))
                     (alist-get 'packetCount (che-session-writer-job-restore-manifest job)))
                  (if (che-session-restore-builder-ready builder)
                      (progn
                        (setf (che-session-writer-job-restore-construction job)
                              (che-session-restore-builder-take builder))
                        (setq done t)
                        (che-session-writer--pull writer))
                    (che-session-restore-builder-end builder)))
                 (t (setq done t) (che-session-writer--pull writer))))))
          (unless done (che-session-writer--restore-schedule writer job)))
      (error (che-session-writer--freeze writer 'indeterminate)))))

(defun che-session-writer--restore-schedule (writer job &optional bytes)
  "Schedule one owned construction slice or bounded BYTES packet."
  (when (timerp (che-session-writer-job-restore-timer job))
    (error "Duplicate restoration work"))
  (setf (che-session-writer-job-restore-timer job)
        (run-at-time
         0 nil
         (lambda ()
           (setf (che-session-writer-job-restore-timer job) nil)
           (when (che-session-writer--restore-owned-p writer job)
             (condition-case nil
                 (progn
                   (when bytes
                     (let ((records (che-session-restore-codec-feed
                                     (che-session-writer-job-restore-codec job) bytes)))
                       (setf (che-session-writer-job-restore-pending job) records)
                       (dolist (record records) (che-session-writer--restore-record job record))))
                   (che-session-writer--restore-consume writer job))
               (error (che-session-writer--freeze writer 'indeterminate))))))))

(defun che-session-writer--restore-data (writer job bytes)
  "Hold packet credit until its bounded private runtime construction settles."
  (che-session-writer--restore-schedule writer job bytes))

(defun che-session-writer--dispatch (writer)
  "Dispatch the next queued job only when WRITER is idle and ready."
  (when (and (eq (che-session-writer-status writer) 'idle)
             (che-session-writer-ready writer) (not (che-session-writer-active writer)))
    (if (che-session-writer-closing writer)
        (progn (setf (che-session-writer-status writer) 'closing)
               (che-session-writer--send writer "close" -1 nil "closed")
               (che-session-writer--arm writer))
      (when-let* ((job (and (eq (and (car (che-session-writer-queue writer))
                                      (che-session-writer-job-status
                                       (car (che-session-writer-queue writer))))
                                  'queued)
                             (pop (che-session-writer-queue writer)))))
        (setf (che-session-writer-active writer) job
              (che-session-writer-status writer) 'receiving
              (che-session-writer-job-status job) 'receiving)
        (che-session-writer--arm writer)
        (che-session-writer--send
         writer "begin" 0
         `((kind . ,(symbol-name (che-session-writer-job-kind job)))
           (bytes . ,(che-session-writer-job-input-size job))
           (sha256 . ,(che-session-writer-job-digest job))
           (runId . ,(che-session-writer-job-run-id job))) "begun")))))

(defun che-session-writer--complete (writer &optional value)
  "Complete WRITER's acknowledged job with VALUE, then honor queue order."
  (let ((job (che-session-writer-active writer)))
    (che-session-writer--timer-clear writer)
    (setf (che-session-writer-active writer) nil (che-session-writer-status writer) 'idle)
    (che-session-writer--callback job 'committed value)
    (setf (che-session-writer-job-bytes job) nil)
    (che-session-writer--dispatch writer)))

(defun che-session-writer--reply (writer reply)
  "Apply one strictly correlated REPLY to WRITER."
  (let* ((job (che-session-writer-active writer)) (kind (alist-get 'kind reply))
         (keys (append '(token jobId kind seq)
                       (cond ((equal kind "restore-ready") '(manifest))
                             ((equal kind "result-ready") '(bytes sha256))
                             ((equal kind "data") '(data)))))
         (seq (alist-get 'seq reply)))
    (che-session-writer--keys reply keys)
    (unless (and (equal (alist-get 'token reply) (che-session-writer-token writer))
                 (equal (alist-get 'jobId reply) (and job (che-session-writer-job-id job)))
                 (integerp seq)) (error "Foreign storage reply"))
    (cond
     ((member kind '("failed" "owner-refused"))
      (unless (and (= seq (che-session-writer-expected-seq writer))
                   (or (equal kind "failed")
                       (and (eq (che-session-writer-status writer) 'starting)
                            (equal (che-session-writer-expected-kind writer) "hello"))))
        (error "Wrong storage failure phase"))
      (che-session-writer--freeze writer (if (equal kind "owner-refused") 'failed 'indeterminate)
                                  (if (equal kind "owner-refused") 'failed 'indeterminate)))
     ((not (and (equal kind (che-session-writer-expected-kind writer))
                (= seq (che-session-writer-expected-seq writer)))) (error "Wrong storage reply phase"))
     ((equal kind "hello")
      (che-session-writer--timer-clear writer)
      (setf (che-session-writer-ready writer) t (che-session-writer-status writer) 'idle)
      (che-session-writer--dispatch writer))
     ((equal kind "closed")
      (setf (che-session-writer-status writer) 'closed)
      (che-session-writer--timer-clear writer) (che-session-writer--pipes-clear writer)
      (remhash (che-session-writer-key writer) che-session-writer--owners))
     ((member kind '("begun" "credit")) (che-session-writer--next writer))
     ((equal kind "committed")
      (che-session-writer--complete
       writer (when (eq (che-session-writer-job-kind job) 'put-result)
                `((sessionId . ,(copy-sequence (che-session-writer-session-id writer)))
                  (runId . ,(copy-sequence (che-session-writer-job-run-id job)))
                  (sha256 . ,(copy-sequence (che-session-writer-job-digest job)))
                  (bytes . ,(che-session-writer-job-input-size job))))))
     ((equal kind "restore-ready")
      (unless (eq (che-session-writer-job-kind job) 'read-journal)
        (error "Wrong restoration job"))
      (let ((manifest (alist-get 'manifest reply)))
        (che-session-writer--restore-manifest manifest)
        (setf (che-session-writer-job-restore-manifest job) manifest
              (che-session-writer-job-restore-codec job) (che-session-restore-codec-create))
        (when (equal (alist-get 'status manifest) "complete")
          (require 'che-session-restore-builder)
          (setf (che-session-writer-job-restore-builder job)
                (che-session-restore-builder-create (che-session-writer-job-restore-codec job))))
        (che-session-writer--pull writer)))
     ((equal kind "result-ready")
      (unless (and (integerp (alist-get 'bytes reply))
                   (<= 0 (alist-get 'bytes reply) (che-session-writer-limit writer))
                   (stringp (alist-get 'sha256 reply))
                   (string-match-p "\\`[0-9a-f]\\{64\\}\\'" (alist-get 'sha256 reply)))
        (error "Invalid result envelope"))
      (setf (che-session-writer-job-output job) (generate-new-buffer " *Session result output*")
            (che-session-writer-job-output-size job) (alist-get 'bytes reply)
            (che-session-writer-job-output-digest job) (alist-get 'sha256 reply))
      (with-current-buffer (che-session-writer-job-output job) (set-buffer-multibyte nil) (buffer-disable-undo))
      (che-session-writer--pull writer))
     ((equal kind "data")
      (if (che-session-writer-job-restore-codec job)
          (che-session-writer--restore-data writer job (base64-decode-string (alist-get 'data reply)))
        (let ((bytes (base64-decode-string (alist-get 'data reply))))
        (with-current-buffer (che-session-writer-job-output job)
          (unless (and (<= (length bytes) 2048)
                       (<= (+ (buffer-size) (length bytes)) (che-session-writer-job-output-size job)))
            (error "Excessive result frame"))
          (goto-char (point-max)) (insert bytes)))
        (che-session-writer--pull writer)))
     ((equal kind "read-complete")
      (if (che-session-writer-job-restore-codec job)
          (let ((manifest (che-session-writer-job-restore-manifest job)))
            (when (equal (alist-get 'status manifest) "complete")
              (when (che-session-writer-job-restore-builder job)
                (let ((construction (che-session-writer-job-restore-construction job)))
                  (unless (and construction
                               (equal (che-session-id (plist-get construction :session))
                                      (che-session-writer-session-id writer))
                               (= (plist-get construction :message-count)
                                  (alist-get 'message (alist-get 'records manifest)))
                               (= (plist-get construction :result-count)
                                  (alist-get 'resultCount manifest)))
                    (error "Incomplete private Session construction"))))
              (che-session-restore-codec-finish
               (che-session-writer-job-restore-codec job)
               (alist-get 'wireBytes manifest) (alist-get 'packetCount manifest)
               (alist-get 'projectionRecordCount manifest) (alist-get 'packetChain manifest)))
            (che-session-writer--complete
             writer (append manifest `((projection . ,(che-session-writer-job-restore-records job))
                                       (construction . ,(che-session-writer-job-restore-construction job))))))
        (let ((value (with-current-buffer (che-session-writer-job-output job)
                     (unless (and (= (buffer-size) (che-session-writer-job-output-size job))
                                  (equal (secure-hash 'sha256 (current-buffer))
                                         (che-session-writer-job-output-digest job)))
                       (error "Result output mismatch"))
                     (json-parse-string (decode-coding-string (buffer-string) 'utf-8-unix)
                                        :object-type 'alist :array-type 'array :null-object nil))))
          (unless (and (eq (che-session-writer-job-kind job) 'resolve-results)
                       (vectorp value) (= (length value) (che-session-writer-job-count job))
                       (seq-every-p (lambda (item) (or (null item) (stringp item))) value))
            (error "Invalid result sequence"))
          (che-session-writer--complete writer value))))
     (t (error "Unknown storage reply")))))

(defun che-session-writer--filter (writer process chunk)
  "Parse bounded CHUNK only from WRITER's registered PROCESS."
  (unless (memq (che-session-writer-status writer) '(closed failed indeterminate))
    (condition-case nil
        (progn
          (unless (or (null (che-session-writer-process writer))
                      (eq process (che-session-writer-process writer))) (error "Foreign process"))
          (setf (che-session-writer-process writer) process)
          (let ((input (concat (che-session-writer-rx writer) chunk)))
            (when (> (string-bytes input) 8192) (error "Excessive storage output"))
            (while (and (not (memq (che-session-writer-status writer) '(closed failed indeterminate)))
                        (string-match "\n" input))
              (let ((line (substring input 0 (match-beginning 0)))
                    (rest (substring input (match-end 0))))
                (setq input rest)
                (when (> (string-bytes line) 4096) (error "Excessive reply"))
                (che-session-writer--reply writer
                                          (json-parse-string line :object-type 'alist :null-object nil))))
            (setf (che-session-writer-rx writer) input)))
      (error (che-session-writer--freeze writer 'indeterminate)))))

(defun che-session-writer-open (session-id directory &optional runtime)
  "Open an owned asynchronous writer for SESSION-ID in DIRECTORY and RUNTIME.
No Session mutation API activates this engine yet.  Startup failure is async."
  (unless (and (stringp session-id) (< 0 (length session-id) 257)
               (string-match-p "\\`[A-Za-z0-9_-]+\\'" session-id)
               (stringp directory) (file-name-absolute-p directory)
               (integerp che-session-writer-max-job-bytes) (> che-session-writer-max-job-bytes 0)
               (integerp che-session-writer-max-pending-bytes) (> che-session-writer-max-pending-bytes 0)
               (integerp che-session-writer-max-pending-jobs) (> che-session-writer-max-pending-jobs 0)
               (numberp che-session-writer-timeout) (> che-session-writer-timeout 0)
               (numberp che-session-writer-read-timeout) (> che-session-writer-read-timeout 0)
               (integerp che-session-writer-max-read-source-bytes)
               (<= 1 che-session-writer-max-read-source-bytes (* 4 1024 1024 1024))
               (integerp che-session-writer-read-memory-bytes) (> che-session-writer-read-memory-bytes 0))
    (error "Invalid Session storage owner or policy"))
  (let* ((runtime (or runtime che-session-writer--runtime))
         (directory (file-name-as-directory (expand-file-name directory)))
         (key (cons directory (copy-sequence session-id))) (existing (gethash key che-session-writer--owners)))
    (unless (and (stringp runtime) (< 0 (length runtime) 257)) (error "Invalid storage runtime"))
    (if existing
        (if (and (equal runtime (che-session-writer-runtime existing))
                 (not (che-session-writer-closing existing))
                 (memq (che-session-writer-status existing) '(starting idle receiving awaiting-commit)))
            existing
          (error "Session storage ownership is unavailable"))
      (let* ((writer (che-session-writer--create
                      :key key :session-id (copy-sequence session-id) :directory directory :runtime (copy-sequence runtime)
                      :token (format "writer-%d-%d-%d" (emacs-pid) (cl-incf che-session-writer--counter) (random))
                      :status 'starting :rx "" :expected-kind "hello" :expected-seq -1 :ordinal 0
                      :limit che-session-writer-max-job-bytes :pending-bytes che-session-writer-max-pending-bytes
                      :pending-jobs che-session-writer-max-pending-jobs :timeout che-session-writer-timeout
                      :read-timeout che-session-writer-read-timeout
                      :read-source-limit che-session-writer-max-read-source-bytes
                      :read-memory-limit che-session-writer-read-memory-bytes
                      :stderr (generate-new-buffer " *Session writer stderr*"))))
        (puthash key writer che-session-writer--owners)
        (che-session-writer--arm writer)
        (condition-case nil
            (progn
             (setf (che-session-writer-process writer)
                  (make-process
                   :name "che-session-writer" :noquery t :connection-type 'pipe :coding 'utf-8-unix
                   :stderr (che-session-writer-stderr writer)
                   :command (list (expand-file-name invocation-name invocation-directory) "-Q" "--batch"
                                  "-L" (file-name-directory che-session-writer--worker-file)
                                  "--load" che-session-writer--worker-file "--che-session-worker"
                                  directory session-id (che-session-writer-token writer) runtime
                                  (number-to-string (che-session-writer-limit writer))
                                  (number-to-string (che-session-writer-read-source-limit writer))
                                  (number-to-string (che-session-writer-read-memory-limit writer)))
                   :filter (lambda (process chunk) (che-session-writer--filter writer process chunk))
                   :sentinel (lambda (process _event)
                               (unless (or (process-live-p process)
                                           (memq (che-session-writer-status writer) '(closed failed indeterminate)))
                                 (che-session-writer--freeze writer 'indeterminate)))))
             (setf (che-session-writer-pid writer) (process-id (che-session-writer-process writer))))
          (error (che-session-writer--freeze writer 'failed)))
        writer))))

(defun che-session-writer-submit (writer kind payload callback &optional run-id admitted)
  "Queue detached KIND/PAYLOAD on WRITER, reporting once through CALLBACK.
RUN-ID is mandatory for put/resolve.  Return a detached job identity.
ADMITTED, when supplied, receives that identity after queue admission and before
any frame for this job can be sent. It must return normally or admission is
cancelled; it is not a physical commit acknowledgement."
  (unless (and (eq writer (gethash (che-session-writer-key writer) che-session-writer--owners))
               (memq (che-session-writer-status writer) '(starting idle receiving awaiting-commit))
               (not (che-session-writer-closing writer))
               (memq kind '(append-jsonl replace-jsonl put-result resolve-results
                                        read-journal))
               (functionp callback)
               (or (null admitted) (functionp admitted))
               (if (eq kind 'resolve-results) (vectorp payload) (stringp payload))
               (or (not (memq kind '(put-result resolve-results)))
                   (and (stringp run-id) (< 0 (length run-id) 257))))
    (error "Invalid or unavailable Session storage submission"))
  (let* ((bytes (encode-coding-string (if (eq kind 'resolve-results) (json-encode payload) payload) 'utf-8-unix))
         (queue (che-session-writer-queue writer))
         (pending (if (che-session-writer-active writer) queue (cdr queue))))
    (when (or (> (length bytes) (che-session-writer-limit writer))
              (and (or (che-session-writer-active writer) queue)
                   (or (>= (length pending) (che-session-writer-pending-jobs writer))
                       (> (+ (length bytes) (apply #'+ (mapcar (lambda (job) (che-session-writer-job-input-size job)) pending)))
                          (che-session-writer-pending-bytes writer)))))
      (error "Session storage queue quota exceeded"))
    (let ((job (che-session-writer--job-create
                :id (format "%s.%d" (che-session-writer-token writer) (cl-incf (che-session-writer-ordinal writer)))
                :kind kind :bytes (copy-sequence bytes) :input-size (length bytes) :digest (secure-hash 'sha256 bytes)
                :run-id (and run-id (copy-sequence run-id)) :callback callback
                :status (if admitted 'admitting 'queued) :seq 0 :position 0
                :count (and (eq kind 'resolve-results) (length payload)) :created (float-time))))
      (setf (che-session-writer-queue writer) (append queue (list job)))
      (when admitted
        (condition-case err
            (progn
              (funcall admitted (copy-sequence (che-session-writer-job-id job)))
              (when (eq (che-session-writer-job-status job) 'admitting)
                (setf (che-session-writer-job-status job) 'queued)))
          (error
           (setf (che-session-writer-queue writer)
                 (delq job (che-session-writer-queue writer)))
           (che-session-writer--callback job 'cancelled)
           (signal (car err) (cdr err)))))
      (che-session-writer--dispatch writer)
      (copy-sequence (che-session-writer-job-id job)))))

(defconst che-session-writer-read-statuses '("complete" "conflict" "unknown" "refused")
  "Closed admission statuses one restoration manifest may report.")

(defconst che-session-writer-read-chains '("increasing" "unrecorded" "non-monotone")
  "Closed revision-chain observations one restoration manifest may report.")

(defun che-session-writer--read-manifest-base-p (value)
  "Return non-nil when VALUE is a well-formed bounded restoration manifest."
  (and (listp value) (proper-list-p value)
       (member (alist-get 'status value) che-session-writer-read-statuses)
       (member (alist-get 'chain value) che-session-writer-read-chains)
       (let ((reason (alist-get 'reason value)))
         (or (null reason) (and (stringp reason) (< (length reason) 257))))
       (let ((bytes (alist-get 'bytes value)))
         (and (integerp bytes) (<= 0 bytes)))
       (let ((digest (alist-get 'sha256 value)))
         (or (null digest)
             (and (stringp digest) (string-match-p "\\`[0-9a-f]\\{64\\}\\'" digest))))
       (let ((revision (alist-get 'revision value)))
         (or (null revision) (and (integerp revision) (<= 0 revision))))
       (let ((context (alist-get 'context value)))
         (or (null context) (and (listp context) (proper-list-p context))))
       (let ((records (alist-get 'records value)))
         (and (listp records) (proper-list-p records)
              (seq-every-p (lambda (pair)
                             (and (consp pair) (integerp (cdr pair)) (<= 0 (cdr pair))))
                           records)))))

(defun che-session-writer-read (writer expectation callback)
  "Submit one read-journal job carrying the captured EXPECTATION on WRITER.

EXPECTATION is the sealed digest, size, revision and context identity captured
by the controller before this read, never a digest recomputed from these bytes.
The owned worker reads, parses and hashes the canonical journal and reports the
manifest and full private projection through CALLBACK exactly once."
  (che-session-writer-submit writer 'read-journal
                             (if expectation (json-encode expectation) "{}")
                             callback))

(defun che-session-writer-cancel (writer job-id)
  "Cancel JOB-ID and its dependent suffix on WRITER; never replay an active job."
  (if (and (che-session-writer-active writer)
           (equal job-id (che-session-writer-job-id (che-session-writer-active writer))))
      (che-session-writer--freeze writer 'indeterminate 'cancelled)
    (let ((queue (che-session-writer-queue writer)) prefix found)
      (while (and queue (not found))
        (if (equal job-id (che-session-writer-job-id (car queue))) (setq found t)
          (push (pop queue) prefix)))
      (unless found (error "Storage job is not cancellable"))
      (setf (che-session-writer-queue writer) (nreverse prefix))
      (dolist (job queue)
        (che-session-writer--callback job 'cancelled)
        (setf (che-session-writer-job-bytes job) nil)))))

(defun che-session-writer-close (writer)
  "Close only WRITER's owned workers, retaining interrupted receipts."
  (dolist (inspection (list (che-session-writer-reconciliation writer) (che-session-writer-retirement writer)))
    (when inspection (che-session-writer-inspection-cancel inspection)))
  (cond
   ((che-session-writer-active writer) (che-session-writer--freeze writer 'indeterminate 'cancelled))
   ((memq (che-session-writer-status writer) '(starting idle))
    (setf (che-session-writer-closing writer) t)
    (dolist (job (prog1 (che-session-writer-queue writer) (setf (che-session-writer-queue writer) nil)))
      (che-session-writer--callback job 'cancelled) (setf (che-session-writer-job-bytes job) nil))
    (che-session-writer--dispatch writer))
   ((eq (che-session-writer-status writer) 'failed)
    (remhash (che-session-writer-key writer) che-session-writer--owners))))

(defun che-session-writer-inspect (writer)
  "Return a bounded, body-free status projection of WRITER."
  (let* ((active (or (che-session-writer-active writer) (che-session-writer-uncertain writer)))
         (queue (che-session-writer-queue writer))
         (pending (if active queue (cdr queue))))
    (list :session-id (copy-sequence (che-session-writer-session-id writer))
          :status (che-session-writer-status writer)
          :job-id (and active (copy-sequence (che-session-writer-job-id active)))
          :pending-jobs (length pending)
          :pending-bytes (apply #'+ (mapcar (lambda (job) (che-session-writer-job-input-size job)) pending))
          :sequence (and active (che-session-writer-job-seq active))
          :sent-bytes (and active (che-session-writer-job-position active))
          :elapsed (and active (- (float-time) (che-session-writer-job-created active))))))

(defun che-session-writer--inspection-finish (inspection status &optional outcome)
  "Finish INSPECTION with STATUS/OUTCOME once; never publish the original job."
  (unless (che-session-writer-inspection-done inspection)
    (when (and (eq (che-session-writer-inspection-mode inspection) 'retire) (eq status 'failed))
      (setq status 'indeterminate))
    (setf (che-session-writer-inspection-done inspection) t
          (che-session-writer-inspection-status inspection) status
          (che-session-writer-inspection-outcome inspection) outcome)
    (when (and (eq status 'observed) (eq outcome 'retired)
               (memq (che-session-writer-inspection-mode inspection) '(retire inspect-retirement)))
      (let ((writer (che-session-writer-inspection-owner inspection)))
        (when (eq writer (gethash (che-session-writer-key writer) che-session-writer--owners))
          (setf (che-session-writer-status writer) 'closed)
          (remhash (che-session-writer-key writer) che-session-writer--owners))))
    (when (timerp (che-session-writer-inspection-timer inspection))
      (cancel-timer (che-session-writer-inspection-timer inspection)))
    (setf (che-session-writer-inspection-timer inspection) nil)
    (when-let* ((process (che-session-writer-inspection-process inspection)))
      (when (process-live-p process) (delete-process process)))
    (when-let* ((buffer (che-session-writer-inspection-stderr inspection)))
      (when (buffer-live-p buffer)
        (when-let* ((pipe (get-buffer-process buffer)))
          (when (process-live-p pipe) (delete-process pipe)))
        (kill-buffer buffer)))
    (setf (che-session-writer-inspection-stderr inspection) nil)
    (let ((callback (che-session-writer-inspection-callback inspection)))
      (setf (che-session-writer-inspection-callback inspection) nil)
      (condition-case nil
          (funcall callback
                   (list :status status :outcome outcome
                         :job-id (copy-sequence (che-session-writer-inspection-job-id inspection))))
        (error (message "Session storage inspection callback failed"))))))

(defun che-session-writer--inspection-filter (inspection process chunk)
  "Read one bounded CHUNK from INSPECTION's owned PROCESS."
  (unless (che-session-writer-inspection-done inspection)
    (condition-case nil
        (progn
          (unless (or (null (che-session-writer-inspection-process inspection))
                      (eq process (che-session-writer-inspection-process inspection))) (error "foreign inspection process"))
          (setf (che-session-writer-inspection-process inspection) process)
          (let ((input (concat (che-session-writer-inspection-rx inspection) chunk)))
            (when (> (string-bytes input) 4096) (error "excessive inspection reply"))
            (setf (che-session-writer-inspection-rx inspection) input)
            (when (string-match "\n" input)
              (unless (= (match-end 0) (length input)) (error "multiple inspection replies"))
              (let* ((reply (json-parse-string (substring input 0 (match-beginning 0)) :object-type 'alist :null-object nil))
                     (outcome (alist-get 'outcome reply)))
                (che-session-writer--keys reply '(token jobId kind seq outcome receiptDigest))
                (unless (and (equal (alist-get 'token reply) (che-session-writer-inspection-token inspection))
                             (equal (alist-get 'jobId reply) (che-session-writer-inspection-job-id inspection))
                             (equal (alist-get 'kind reply)
                                    (if (eq (che-session-writer-inspection-mode inspection) 'inspect) "reconciled" "ownership"))
                             (eq (alist-get 'seq reply) 0)
                             (member outcome (if (eq (che-session-writer-inspection-mode inspection) 'inspect)
                                                 '("written" "not-written" "partial" "conflict" "read-unconfirmed")
                                               (if (eq (che-session-writer-inspection-mode inspection) 'retire)
                                                   '("retired" "conflict") '("retired" "not-retired" "conflict"))))
                             (or (equal outcome "conflict")
                                 (and (stringp (alist-get 'receiptDigest reply))
                                      (string-match-p "\\`[0-9a-f]\\{64\\}\\'" (alist-get 'receiptDigest reply))))
                             (or (eq (che-session-writer-inspection-mode inspection) 'inspect)
                                 (equal outcome "conflict")
                                 (equal (alist-get 'receiptDigest reply)
                                        (che-session-writer-inspection-expected-digest inspection))))
                  (error "invalid inspection reply"))
                (setf (che-session-writer-inspection-receipt-digest inspection) (alist-get 'receiptDigest reply))
                (che-session-writer--inspection-finish inspection 'observed (intern outcome))))))
      (error (che-session-writer--inspection-finish inspection 'failed)))))

(defun che-session-writer--inspection-start (writer callback mode &optional evidence)
  "Start an owned MODE operation for WRITER, using explicit EVIDENCE."
  (let ((job (che-session-writer-uncertain writer)))
    (unless (and (eq writer (gethash (che-session-writer-key writer) che-session-writer--owners))
                 (eq (che-session-writer-status writer) 'indeterminate) job (functionp callback)
                 (memq mode '(inspect retire inspect-retirement))
                 (processp (che-session-writer-process writer))
                 (not (process-live-p (che-session-writer-process writer)))
                 (integerp (che-session-writer-pid writer)) (> (che-session-writer-pid writer) 0)
                 (seq-every-p (lambda (prior) (or (null prior) (che-session-writer-inspection-done prior)))
                              (list (che-session-writer-reconciliation writer) (che-session-writer-retirement writer))))
      (error "Storage operation requires a terminal owned uncertain job"))
    (let* ((file (if (eq mode 'inspect) che-session-writer--reconcile-file che-session-writer--ownership-file))
           (digest (and evidence (if (eq mode 'retire) (che-session-writer-inspection-receipt-digest evidence)
                                  (che-session-writer-inspection-expected-digest evidence))))
           (baseline (and evidence (if (eq mode 'retire) (che-session-writer-inspection-outcome evidence)
                                    (che-session-writer-inspection-baseline-outcome evidence))))
           (inspection (che-session-writer--inspection-create
                        :token (format "inspect-%d-%d" (emacs-pid) (cl-incf che-session-writer--counter))
                        :job-id (copy-sequence (che-session-writer-job-id job)) :callback callback :rx ""
                        :mode mode :owner writer :expected-digest (and digest (copy-sequence digest)) :baseline-outcome baseline
                        :stderr (generate-new-buffer " *Session inspection stderr*")))
           (request (concat (json-encode
                             (append `((token . ,(che-session-writer-inspection-token inspection))
                                       (jobId . ,(che-session-writer-job-id job))
                                       (kind . ,(symbol-name (che-session-writer-job-kind job)))
                                       (bytes . ,(che-session-writer-job-input-size job))
                                       (sha256 . ,(che-session-writer-job-digest job))
                                       (runId . ,(che-session-writer-job-run-id job)))
                                     (when evidence `((receiptDigest . ,digest) (outcome . ,(symbol-name baseline)))))) "\n")))
      (if (eq mode 'inspect) (setf (che-session-writer-reconciliation writer) inspection)
        (setf (che-session-writer-retirement writer) inspection))
      (setf (che-session-writer-inspection-timer inspection)
            (run-at-time (che-session-writer-timeout writer) nil
                         (lambda () (che-session-writer--inspection-finish inspection 'indeterminate))))
      (condition-case nil
          (progn
            (when (> (string-bytes request) 4096) (error "excessive inspection request"))
            (setf (che-session-writer-inspection-process inspection)
                  (make-process
                   :name "che-session-inspection" :noquery t :connection-type 'pipe :coding 'utf-8-unix
                   :stderr (che-session-writer-inspection-stderr inspection)
                   :command (append
                             (list (expand-file-name invocation-name invocation-directory) "-Q" "--batch"
                                   "-L" (file-name-directory file) "--load" file
                                   (if (eq mode 'inspect) "--che-session-reconcile" "--che-session-ownership")
                                   (che-session-writer-directory writer) (che-session-writer-session-id writer)
                                   (che-session-writer-runtime writer) (che-session-writer-token writer)
                                   (number-to-string (che-session-writer-pid writer))
                                   (che-session-writer-inspection-token inspection)
                                   (number-to-string (che-session-writer-limit writer)))
                             (unless (eq mode 'inspect) (list (symbol-name mode))))
                   :filter (lambda (process chunk) (che-session-writer--inspection-filter inspection process chunk))
                   :sentinel (lambda (process _event)
                               (unless (process-live-p process)
                                 (che-session-writer--inspection-finish inspection 'failed)))))
            (process-send-string (che-session-writer-inspection-process inspection) request))
        (error (che-session-writer--inspection-finish inspection 'failed)))
      inspection)))

(defun che-session-writer-reconcile (writer callback)
  "Observe WRITER without publishing its original job or releasing ownership."
  (che-session-writer--inspection-start writer callback 'inspect))

(defun che-session-writer-retire (writer inspection callback)
  "Explicitly archive WRITER's captured owner from successful INSPECTION.
This releases only storage ownership, not Session/Task/Run authority."
  (unless (and (che-session-writer-inspection-p inspection)
               (eq inspection (che-session-writer-reconciliation writer))
               (che-session-writer-inspection-done inspection)
               (eq (che-session-writer-inspection-status inspection) 'observed)
               (memq (che-session-writer-inspection-outcome inspection) '(written not-written read-unconfirmed))
               (stringp (che-session-writer-inspection-receipt-digest inspection)))
    (error "Retirement requires the latest safe captured inspection"))
  (che-session-writer--inspection-start writer callback 'retire inspection))

(defun che-session-writer-reconcile-retirement (writer callback)
  "Observe a terminal uncertain retirement without retrying its archive rename."
  (let ((retirement (che-session-writer-retirement writer)))
    (unless (and retirement (che-session-writer-inspection-done retirement)
                 (memq (che-session-writer-inspection-status retirement) '(indeterminate cancelled failed))
                 (stringp (che-session-writer-inspection-expected-digest retirement)))
      (error "No uncertain captured retirement to inspect"))
    (che-session-writer--inspection-start writer callback 'inspect-retirement retirement)))

(defun che-session-writer-inspection-cancel (inspection)
  "Cancel only INSPECTION, keeping the original writer's evidence frozen."
  (che-session-writer--inspection-finish inspection 'cancelled))

(defun che-session-writer-unload-function ()
  "Cancel owned workers on unload, preserving unresolved storage evidence."
  (maphash (lambda (_key writer)
             (dolist (inspection (list (che-session-writer-reconciliation writer) (che-session-writer-retirement writer)))
               (when inspection (che-session-writer-inspection-cancel inspection)))
             (che-session-writer--freeze writer 'indeterminate 'cancelled))
           che-session-writer--owners)
  nil)

(provide 'che-session-writer)
;;; che-session-writer.el ends here
