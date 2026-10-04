;;; test-che-session-full-read.el --- Full owned read process regressions -*- lexical-binding: t -*-
(require 'ert)
(require 'test-helper)
(require 'che-session)
(require 'che-session-restore-builder)
(require 'che-session-writer-worker)
(require 'che-test-session-read-helpers)

(ert-deftest che-session-full-read-ignores-access-time-but-checks-file-changes ()
  (let* ((attributes '(nil 1 501 20 (1 0) (2 0) (3 0) 7 "-rw-------" nil 123 456))
         (baseline (che-session-writer-worker--read-stable-attributes attributes))
         (read-updated (copy-tree attributes)))
    (setf (nth 4 read-updated) '(4 0))
    (should (equal baseline
                   (che-session-writer-worker--read-stable-attributes read-updated)))
    (dolist (index '(0 1 2 3 5 6 7 8 10 11))
      (let ((changed (copy-tree read-updated)))
        (setf (nth index changed) 'changed)
        (should-not (equal baseline
                           (che-session-writer-worker--read-stable-attributes changed)))))
    (should-not (equal baseline
                       (che-session-writer-worker--read-stable-attributes nil)))))

(defun che-test-full-read-setup (&optional text metadata)
  "Write a strict current journal containing TEXT and METADATA in owned roots."
  (let* ((now (current-time)) (id "full-read-fixture")
         (message (make-che-message :id "message-full" :role :assistant
                                    :content (or text "中😀\0尾部  ") :timestamp now
                                    :branch-ids '("branch-fixture")))
         (session (make-che-session
                   :id id :name "fixture" :model-id 'default :created-at now :updated-at now
                   :branch-id "branch-fixture" :leaf-message-id "message-full"
                   :approval-mode 'inherit :messages (list message)
                   :metadata (append '((sessionStoreContext (revision . 1) (runId . "run-1")))
                                     metadata)))
         (root (file-name-as-directory che-session-directory))
         (file (che-session-store-journal-path root id)))
    (che-test-read-write
     file (concat (json-encode (che-session--header-entry session)) "\n"
                  (json-encode (che-session--state-entry session)) "\n"
                  (json-encode (che-session--message-entry message)) "\n"))
    (list id root file session)))

(ert-deftest che-session-full-read-restores-content-without-parent-whole-view-encoding ()
  (che-test-with-temp-dir
   (che-test-read-isolated
    (let* ((text (concat (make-string 12000 ?中) "\0尾部  "))
           (place (che-test-full-read-setup text))
           (file (nth 2 place)) (expectation (che-test-read-captured file 1 "run-1"))
           (encode (symbol-function 'json-encode)) result store)
      (unwind-protect
          (progn
            (cl-letf (((symbol-function 'json-encode)
                       (lambda (value)
                         (let ((encoded (funcall encode value)))
                           (when (> (string-bytes encoded) 8192)
                             (error "Parent whole-view encoding")) encoded))))
              (setq result (che-test-read-admit (car place) (cadr place) expectation)))
            (setq store (car result))
            (should (plist-get (cdr result) :complete))
            (let ((projection (plist-get (cdr result) :projection)))
              (should (= (length projection) 3))
              (should (equal (gethash "content" (nth 2 projection)) text)))
            (let* ((construction (plist-get (cdr result) :construction))
                   (session (plist-get construction :session)))
              (should (che-session-p session))
              (should (equal (che-session-id session) (car place)))
              (should (equal (che-message-content (car (che-session-messages session))) text))
              (should (che-content-part-p
                       (car (che-message-content-parts (car (che-session-messages session)))))))
            (should-not (plist-get (che-session-store-adopted store) :construction))
            (should-not (plist-get (che-session-store-adopted store) :projection)))
        (che-test-read-close store))))))

(ert-deftest che-session-full-read-refuses-incomplete-current-record ()
  (che-test-with-temp-dir
   (che-test-read-isolated
    (let* ((place (che-test-full-read-setup)) (file (nth 2 place)))
      (che-test-read-write file (concat "{\"type\":\"header\",\"id\":\"full-read-fixture\"}\n"
                                       (che-test-read-record (car place) 1 "run-1")))
      (let ((result (che-test-read-admit (car place) (cadr place)
                                        (che-test-read-captured file 1 "run-1"))))
        (should-not (car result))
        (should (eq (plist-get (cdr result) :status) 'refused))
        (should-not (plist-get (cdr result) :projection)))))))

(ert-deftest che-session-full-read-conflict-has-no-private-projection ()
  (che-test-with-temp-dir
   (che-test-read-isolated
    (let* ((place (che-test-full-read-setup)) (file (nth 2 place))
           (expectation (che-test-read-captured file 1 "run-1")))
      (setf (plist-get expectation :digest) (make-string 64 ?0))
      (let ((result (che-test-read-admit (car place) (cadr place) expectation)))
        (should-not (car result))
        (should (eq (plist-get (cdr result) :status) 'conflict))
        (should-not (plist-get (cdr result) :projection)))))))

(ert-deftest che-session-full-read-missing-reference-refuses-without-creating-results ()
  (che-test-with-temp-dir
   (che-test-read-isolated
    (let* ((ref `((sessionId . "full-read-fixture") (runId . "run-1")
                  (sha256 . ,(make-string 64 ?0)) (bytes . 3)))
           (place (che-test-full-read-setup
                   nil `((executionContext (runId . "run-1") (toolResults . ,(vector ref))))))
           (file (nth 2 place))
           (result (che-test-read-admit (car place) (cadr place)
                                       (che-test-read-captured file 1 "run-1"))))
      (should-not (car result))
      (should (eq (plist-get (cdr result) :status) 'refused))
      (should-not (file-exists-p (expand-file-name "results/" (cadr place))))))))

(ert-deftest che-session-full-read-resolves-duplicate-results-and-retains-nil-slots ()
  (che-test-with-temp-dir
   (che-test-read-isolated
    (let* ((text "😀\0  ") (bytes (encode-coding-string text 'utf-8-unix))
           (sha (secure-hash 'sha256 bytes))
           (ref `((sessionId . "full-read-fixture") (runId . "run-1")
                  (sha256 . ,sha) (bytes . ,(length bytes))))
           (place (che-test-full-read-setup
                   nil `((executionContext (runId . "run-1")
                                           (toolResults . ,(vector ref nil ref))))))
           (file (nth 2 place))
           (directory (expand-file-name "results/full-read-fixture/" (cadr place))) store)
      (make-directory directory t)
      (let ((coding-system-for-write 'binary))
        (write-region bytes nil (expand-file-name sha directory) nil 'silent))
      (unwind-protect
          (let* ((result (che-test-read-admit (car place) (cadr place)
                                             (che-test-read-captured file 1 "run-1")))
                 (projection (plist-get (cdr result) :projection)))
            (setq store (car result))
            (should (plist-get (cdr result) :complete))
            (should (= (length projection) 5))
            (should (equal (gethash "content" (nth 3 projection)) text))
            (should (equal (gethash "content" (nth 4 projection)) text))
            (let* ((metadata (gethash "metadata" (nth 1 projection)))
                   (context (gethash "executionContext" metadata))
                   (refs (gethash "toolResults" context)))
              (should (= (length refs) 3))
              (should-not (aref refs 1)))
            (let* ((construction (plist-get (cdr result) :construction))
                   (session (plist-get construction :session))
                   (context (alist-get 'executionContext (che-session-metadata session)))
                   (refs (alist-get 'toolResults context)))
              (should (equal (che-session-restore-builder-results-for construction refs)
                             (vector text nil text)))
              (should (equal (aref refs 0) ref))
              (should (equal (aref refs 2) ref))
              (should-not (aref refs 1))))
        (che-test-read-close store))))))

(ert-deftest che-session-full-read-cancel-revokes-scheduled-and-late-consumers ()
  (che-test-with-temp-dir
   (che-test-read-isolated
    (let* ((place (che-test-full-read-setup (make-string 12000 ?中)))
           (store (che-session-store-open (car place) (cadr place)))
           (writer (che-session-store-writer store))
           (original (symbol-function 'che-session-writer--restore-data))
           (foreign (run-at-time 3600 nil #'ignore))
           job timer result (callbacks 0))
      (unwind-protect
          (progn
            (cl-letf (((symbol-function 'che-session-writer--restore-data)
                       (lambda (owner operation bytes)
                         (funcall original owner operation bytes)
                         (setq job operation timer (che-session-writer-job-restore-timer operation))
                         (che-session-writer-cancel owner (che-session-writer-job-id operation)))))
              (che-session-store-read
               store (che-test-read-captured (nth 2 place) 1 "run-1")
               (lambda (value) (cl-incf callbacks) (setq result value)))
              (che-test-read-wait (lambda () result)))
            (should (eq (plist-get result :status) 'cancelled))
            (should (= callbacks 1))
            (should (timerp timer))
            (should-not (memq timer timer-list))
            (should (memq foreign timer-list))
            (should (che-session-restore-codec-closed (che-session-writer-job-restore-codec job)))
            (apply (timer--function timer) (timer--args timer))
            (should (= callbacks 1))
            (should-not (che-session-writer-job-restore-records job))
            (should-not (process-live-p (che-session-writer-process writer))))
        (cancel-timer foreign)
        (che-test-read-close store))))))

(ert-deftest che-session-full-read-refuses-raw-duplicate-object-keys ()
  (dolist (kind '(header context nested historical))
    (che-test-with-temp-dir
     (che-test-read-isolated
      (let* ((place (che-test-full-read-setup nil '((probe . ((k . nil))))))
             (file (nth 2 place)) (revision (if (eq kind 'historical) 2 1)) result)
        (let* ((text (decode-coding-string (che-test-read-bytes file) 'utf-8-unix))
               (modified
                (pcase kind
                  ('header (replace-regexp-in-string "\"id\":" "\"id\":\"full-read-fixture\",\"id\":" text t t))
                  ((or 'context 'historical)
                   (replace-regexp-in-string "\"revision\":1" "\"revision\":1,\"revision\":1" text t t))
                  ('nested (replace-regexp-in-string "\"k\":null" "\"k\":false,\"\\u006b\":null" text t t)))))
          (should-not (equal modified text))
          (when (eq kind 'historical)
            (setq modified (concat modified (che-test-read-record (car place) 2 "run-1"))))
          (che-test-read-write file modified))
        (unwind-protect
            (progn
              (setq result (che-test-read-admit (car place) (cadr place)
                                              (che-test-read-captured file revision "run-1")))
              (should-not (car result))
              (should (eq (plist-get (cdr result) :status) 'refused))
              (should-not (plist-get (cdr result) :projection))
              (should-not (plist-get (cdr result) :construction)))
          (che-test-read-close (car result))))))))

(provide 'test-che-session-full-read)
;;; test-che-session-full-read.el ends here

(ert-deftest che-session-full-read-refuses-invalid-values-even-with-matched-digest ()
  (dolist (case '((0 "createdAt" "2026-02-30T12:00:00")
                  (0 "createdAt" "")
                  (1 "name" 17) (1 "updatedAt" "invalid")
                  (1 "modelId" "nil") (1 "modelId" "")
                  (1 "modelName" 17) (1 "branchId" "")
                  (1 "leafMessageId" "") (1 "parentSessionId" 17)
                  (1 "approvalMode" "unknown")
                  (1 "summaries" "not-an-array")
                  (1 "metadata" [1]) (1 "toolConfig" [1])
                  (2 "timestamp" "invalid") (2 "parentId" 17)
                  (2 "branchIds" [""])))
    (che-test-with-temp-dir
     (che-test-read-isolated
      (let* ((place (che-test-full-read-setup)) (file (nth 2 place))
             (records (with-temp-buffer
                        (insert-file-contents file)
                        (mapcar (lambda (line)
                                  (json-parse-string line :object-type 'hash-table
                                                     :array-type 'array :null-object nil
                                                     :false-object :json-false))
                                (split-string (buffer-string) "\n" t)))))
        (puthash (nth 1 case) (nth 2 case) (nth (car case) records))
        (che-test-read-write file (concat (mapconcat #'json-encode records "\n") "\n"))
        (let ((result (che-test-read-admit (car place) (cadr place)
                                          (che-test-read-captured file 1 "run-1"))))
          (should-not (car result))
          (should (eq (plist-get (cdr result) :status) 'refused))
          (should-not (plist-get (cdr result) :projection))))))))

(ert-deftest che-session-full-read-validates-replaced-historical-state ()
  (che-test-with-temp-dir
   (che-test-read-isolated
    (let* ((place (che-test-full-read-setup)) (file (nth 2 place))
           (session (nth 3 place))
           (valid (che-session--state-entry session))
           (invalid (copy-tree valid)))
      (setcdr (assq 'branchId invalid) "")
      (setcdr (assq 'metadata valid) '((sessionStoreContext (revision . 2) (runId . "run-1"))))
      (che-test-read-write file (concat (json-encode (che-session--header-entry session)) "\n"
                                       (json-encode invalid) "\n" (json-encode valid) "\n"))
      (let ((result (che-test-read-admit (car place) (cadr place)
                                        (che-test-read-captured file 2 "run-1"))))
        (should-not (car result))
        (should (eq (plist-get (cdr result) :status) 'refused))
        (should-not (plist-get (cdr result) :projection)))))))

(defun che-test-full-read-manifest ()
  "Return one closed valid envelope for manifest-only validation."
  (copy-tree `((status . "complete") (reason) (chain . "increasing")
    (sha256 . ,(make-string 64 ?0)) (bytes . 1000) (revision . 1)
    (context . ((revision . 1) (runId . "run-1") (taskId) (profileId)
                (capabilitySnapshotId) (observer)))
    (records . ((header . 1) (state . 1) (message . 1) (unrecorded . 0)))
    (projectionBytes . 1000) (projectionSha256 . ,(make-string 64 ?0))
    (resultCount . 0) (resultBytes . 0) (projectionRecordCount . 3)
    (wireBytes . 2000) (packetCount . 2) (wireSha256 . ,(make-string 64 ?0))
    (packetChain . ,(make-string 64 ?0)))))

(ert-deftest che-session-full-read-manifest-rejects-incomplete-authority ()
  (should-not (che-session-writer--restore-manifest (che-test-full-read-manifest)))
  (dolist (case '((nil status "success") (nil reason "partial")
                  (nil chain "unrecorded") (nil bytes 0)
                  (nil bytes 4294967297) (nil revision nil)
                  (nil projectionBytes 0) (nil resultBytes 1)
                  (nil projectionRecordCount 4) (nil packetCount 0)
                  (nil packetCount 2001) (nil packetChain "short")
                  (records header 2) (records state 0)
                  (records message 100001) (records unrecorded 1)
                  (context revision 2) (context runId "")
                  (context taskId 17) (context observer "unknown")))
    (let* ((manifest (che-test-full-read-manifest))
           (target (if (car case) (alist-get (car case) manifest) manifest)))
      (setcdr (assq (nth 1 case) target) (nth 2 case))
      (should-error (che-session-writer--restore-manifest manifest))))
  (dolist (field '(records context))
    (let ((manifest (che-test-full-read-manifest)))
      (push (cons 'foreign 0) (alist-get field manifest))
      (should-error (che-session-writer--restore-manifest manifest)))
    (let ((manifest (che-test-full-read-manifest)))
      (push (car (alist-get field manifest)) (alist-get field manifest))
      (should-error (che-session-writer--restore-manifest manifest))))
  (let ((manifest (che-test-full-read-manifest)))
    (setcdr (assq 'status manifest) "refused")
    (should-error (che-session-writer--restore-manifest manifest))
    (dolist (key '(packetCount wireBytes projectionRecordCount))
      (setcdr (assq key manifest) 0))
    (should-not (che-session-writer--restore-manifest manifest))))

(ert-deftest che-session-full-read-freezes-independent-source-policy ()
  (che-test-with-temp-dir
   (che-test-read-isolated
    (let* ((place (che-test-full-read-setup)) (file (nth 2 place))
           (che-session-writer-max-read-source-bytes (1- (length (che-test-read-bytes file))))
           (store (che-session-store-open (car place) (cadr place))) result)
      (unwind-protect
          (progn
            (setq che-session-writer-max-read-source-bytes (* 4 1024 1024 1024))
            (che-session-store-read store (che-test-read-captured file 1 "run-1")
                                    (lambda (value) (setq result value)))
            (che-test-read-wait (lambda () result))
            (should (eq (plist-get result :status) 'refused))
            (should-not (plist-get result :projection))
            (should-not (che-session-store-adopted store)))
        (che-test-read-close store))))))

(ert-deftest che-session-full-read-source-is-independent-of-mutation-input-quota ()
  (che-test-with-temp-dir
   (che-test-read-isolated
    (let* ((che-session-writer-max-job-bytes 4096)
           (text (make-string 20000 ?中))
           (place (che-test-full-read-setup text)) (file (nth 2 place))
           (result (che-test-read-admit (car place) (cadr place)
                                        (che-test-read-captured file 1 "run-1"))))
      (unwind-protect
          (progn
            (should (> (length (che-test-read-bytes file)) che-session-writer-max-job-bytes))
            (should (plist-get (cdr result) :complete))
            (should (equal (gethash "content" (nth 2 (plist-get (cdr result) :projection))) text)))
        (che-test-read-close (car result)))))))

(ert-deftest che-session-full-read-total-deadline-cleans-a-credit-stalled-worker ()
  (che-test-with-temp-dir
   (che-test-read-isolated
    (let* ((place (che-test-full-read-setup)) (file (nth 2 place))
           (che-session-writer-read-timeout 0.1)
           (store (che-session-store-open (car place) (cadr place)))
           (writer (che-session-store-writer store)) (calls 0) seen result)
      (unwind-protect
          (cl-letf (((symbol-function 'che-session-writer--restore-data)
                     (lambda (_writer _job _bytes) (setq seen t))))
            (che-session-store-read
             store (che-test-read-captured file 1 "run-1")
             (lambda (value) (cl-incf calls) (setq result value)))
            (che-test-read-wait (lambda () result))
            (should seen)
            (should (= calls 1))
            (should (eq (plist-get result :status) 'indeterminate))
            (should-not (plist-get result :projection))
            (should-not (process-live-p (che-session-writer-process writer)))
            (should-not (che-session-writer-timer writer))
            (should-not (che-session-store-adopted store)))
        (che-test-read-close store))))))

(ert-deftest che-session-full-read-memory-admission-uses-local-resident-kib ()
  (let ((attributes '((rss . 1))) queried)
    (cl-letf (((symbol-function 'process-attributes)
               (lambda (pid)
                 (should (equal default-directory "/"))
                 (setq queried pid) attributes)))
      (should-not (che-session-writer-worker--memory-check 2048 1024))
      (should (= queried (emacs-pid)))
      (should-error (che-session-writer-worker--memory-check 2047 1024))
      (dolist (bad '(nil ((vsize . 1)) ((rss . 0)) ((rss . -1)) ((rss . "unknown"))))
        (setq attributes bad)
        (should-error (che-session-writer-worker--memory-check (* 4 1024 1024 1024)))))))

(ert-deftest che-session-full-read-unknown-rss-refuses-before-source-allocation ()
  (che-test-with-temp-dir
   (che-test-read-isolated
    (let* ((place (che-test-full-read-setup)) (file (nth 2 place))
           (payload (json-encode (che-session-store--expectation-json
                                  (che-test-read-captured file 1 "run-1"))))
           (insert-file (symbol-function 'insert-file-contents-literally)) read-source result)
      (cl-letf (((symbol-function 'process-attributes) (lambda (_pid) nil))
                ((symbol-function 'insert-file-contents-literally)
                 (lambda (&rest args)
                   (setq read-source t) (apply insert-file args))))
        (setq result (plist-get (che-session-writer-worker--journal-read
                                file payload (car place) (* 4 1024 1024 1024)
                                (* 4 1024 1024 1024)) :manifest)))
      (should-not read-source)
      (should (equal (alist-get 'status result) "refused"))
      (should (= (alist-get 'packetCount result) 0))
      (should (= (alist-get 'projectionRecordCount result) 0))))))

(ert-deftest che-session-full-read-memory-policy-is-frozen-and-refuses-natively ()
  (che-test-with-temp-dir
   (che-test-read-isolated
    (let* ((place (che-test-full-read-setup)) (file (nth 2 place))
           (before (che-test-read-bytes file))
           (che-session-writer-read-memory-bytes 1)
           (store (che-session-store-open (car place) (cadr place))) result)
      (unwind-protect
          (progn
            (setq che-session-writer-read-memory-bytes (* 4 1024 1024 1024))
            (che-session-store-read store (che-test-read-captured file 1 "run-1")
                                    (lambda (value) (setq result value)))
            (che-test-read-wait (lambda () result))
            (should (= (che-session-writer-read-memory-limit (che-session-store-writer store)) 1))
            (should (eq (plist-get result :status) 'refused))
            (should-not (plist-get result :projection))
            (should-not (che-session-store-adopted store))
            (should (equal before (che-test-read-bytes file))))
        (che-test-read-close store))))))

(ert-deftest che-session-full-read-memory-observation-refuses-after-source-allocation ()
  (che-test-with-temp-dir
   (che-test-read-isolated
    (let* ((place (che-test-full-read-setup)) (file (nth 2 place))
           (payload (json-encode (che-session-store--expectation-json
                                  (che-test-read-captured file 1 "run-1"))))
           (samples 0) result)
      (cl-letf (((symbol-function 'process-attributes)
                 (lambda (_pid) (list (cons 'rss (if (= (cl-incf samples) 1) 1 400000))))))
        (setq result (plist-get (che-session-writer-worker--journal-read
                                file payload (car place) (* 4 1024 1024 1024)
                                (* 300 1024 1024)) :manifest)))
      (should (= samples 2))
      (should (equal (alist-get 'status result) "refused"))
      (should (= (alist-get 'packetCount result) 0))
      (should (= (alist-get 'projectionRecordCount result) 0))))))

(ert-deftest che-session-full-read-memory-observation-refuses-during-record-scan ()
  (che-test-with-temp-dir
   (che-test-read-isolated
    (let* ((id "memory-record-scan")
           (file (expand-file-name "journal.jsonl" temp-dir))
           (text (concat (json-encode (che-session--header-entry
                                      (che-test-read-session id 0 "run-1"))) "\n"))
           (samples 0) result)
      (dotimes (index 128)
        (setq text (concat text (che-test-read-record id (1+ index) "run-1"))))
      (che-test-read-write file text)
      (let ((payload (json-encode (che-session-store--expectation-json
                                   (che-test-read-captured file 128 "run-1")))))
        (cl-letf (((symbol-function 'process-attributes)
                   (lambda (_pid) (list (cons 'rss (if (< (cl-incf samples) 4) 1 400000))))))
          (setq result (plist-get (che-session-writer-worker--journal-read
                                  file payload id (* 4 1024 1024 1024)
                                  (* 300 1024 1024)) :manifest))))
      (should (= samples 4))
      (should (= (alist-get 'state (alist-get 'records result)) 63))
      (should (equal (alist-get 'status result) "refused"))
      (should (= (alist-get 'packetCount result) 0))
      (should (= (alist-get 'projectionRecordCount result) 0))))))

(ert-deftest che-session-full-read-completion-keeps-wire-order-without-whole-list-reversal ()
  (let* ((codec (che-session-restore-codec-create))
         (records (number-sequence 1 2000))
         (encoded (che-session-restore-codec-encode records))
         (job (che-session-writer--job-create
               :id "ordered-completion" :kind 'read-journal :status 'receiving
               :restore-codec codec))
         (writer (che-session-writer--create
                  :token "owned" :active job :status 'receiving :ready t
                  :expected-kind "read-complete" :expected-seq 1))
         (reverse (symbol-function 'nreverse)) retained result scans)
    (setf (che-session-writer-job-callback job) (lambda (value) (setq result value))
          (che-session-writer-job-restore-manifest job)
          `((status . "complete") (wireBytes . ,(plist-get encoded :bytes))
            (packetCount . ,(plist-get encoded :packet-count))
            (projectionRecordCount . ,(plist-get encoded :records))
            (packetChain . ,(plist-get encoded :chain))))
    (dolist (packet (plist-get encoded :packets))
      (dolist (record (che-session-restore-codec-feed codec packet))
        (che-session-writer--restore-record job record)))
    (setq retained (che-session-writer-job-restore-records job))
    (should (equal retained records))
    (should (= (car (che-session-writer-job-restore-tail job)) 2000))
    (cl-letf (((symbol-function 'nreverse)
               (lambda (items)
                 (when (> (length items) 64) (push 'whole-reversal scans))
                 (funcall reverse items))))
      (che-session-writer--reply
       writer '((token . "owned") (jobId . "ordered-completion")
                (kind . "read-complete") (seq . 1))))
    (should-not scans)
    (should (eq (plist-get result :status) 'committed))
    (should (eq retained (alist-get 'projection (plist-get result :value))))
    (should (che-session-restore-codec-closed codec))
    (should-not (che-session-writer-job-restore-records job))
    (should-not (che-session-writer-job-restore-tail job))))

(ert-deftest che-session-full-read-terminal-settlement-releases-both-record-cursors-once ()
  (dolist (status '(cancelled failed indeterminate))
    (let* ((callbacks 0)
           (codec (che-session-restore-codec-create))
           (job (che-session-writer--job-create
                 :id "private-cleanup" :status 'receiving :restore-codec codec
                 :callback (lambda (_) (cl-incf callbacks)))))
      (che-session-writer--restore-record job nil)
      (che-session-writer--restore-record job "exact  ")
      (should (equal (che-session-writer-job-restore-records job) '(nil "exact  ")))
      (che-session-writer--callback job status)
      (che-session-writer--callback job status)
      (should (= callbacks 1))
      (should (che-session-restore-codec-closed codec))
      (should-not (che-session-writer-job-restore-records job))
      (should-not (che-session-writer-job-restore-tail job)))))

(ert-deftest che-session-full-read-credit-waits-for-private-construction ()
  (che-test-with-temp-dir
   (che-test-read-isolated
    (let* ((metadata (cl-loop for index below 2000 collect (cons (intern (format "field-%d" index)) index)))
           (place (che-test-full-read-setup "exact  " metadata))
           (original (symbol-function 'che-session-writer--pull))
           (step (symbol-function 'che-session-restore-builder-step))
           (slices 0) (credits 0) result store)
      (unwind-protect
          (progn
            (cl-letf (((symbol-function 'che-session-restore-builder-step)
                       (lambda (builder &optional _nodes _seconds)
                         (cl-incf slices) (funcall step builder 3 1)))
                      ((symbol-function 'che-session-writer--pull)
                       (lambda (writer)
                         (let* ((job (che-session-writer-active writer))
                                (builder (che-session-writer-job-restore-builder job)))
                           (should-not (che-session-writer-job-restore-pending job))
                           (when builder
                             (should-not (che-session-restore-builder-converter builder))
                             (should-not (che-session-restore-builder-work builder))))
                         (cl-incf credits) (funcall original writer))))
              (setq result (che-test-read-admit (car place) (cadr place)
                                               (che-test-read-captured (nth 2 place) 1 "run-1"))))
            (setq store (car result))
            (should (plist-get (cdr result) :complete))
            (should (> slices credits))
            (let ((session (plist-get (plist-get (cdr result) :construction) :session)))
              (should (= (length (che-session-metadata session)) 2001))
              (should (= (alist-get 'revision (alist-get 'sessionStoreContext
                                                       (che-session-metadata session))) 1))
              (should (= (alist-get 'field-1999 (che-session-metadata session)) 1999))))
        (che-test-read-close store))))))

(ert-deftest che-session-full-read-parent-attachment-does-not-read-files ()
  (che-test-with-temp-dir
   (che-test-read-isolated
    (let* ((text "中😀\0  ") (bytes (encode-coding-string text 'utf-8-unix))
           (sha (secure-hash 'sha256 bytes))
           (ref `((sessionId . "full-read-fixture") (runId . "run-1")
                  (sha256 . ,sha) (bytes . ,(length bytes))))
           (place (che-test-full-read-setup
                   nil `((executionContext (runId . "run-1")
                                           (toolResults . ,(vector nil ref ref))))))
           (directory (expand-file-name "results/full-read-fixture/" (cadr place)))
           (expectation (che-test-read-captured (nth 2 place) 1 "run-1"))
           (original (symbol-function 'che-session-restore-builder--attach))
           (calls 0) result store)
      (make-directory directory t)
      (let ((coding-system-for-write 'binary))
        (write-region bytes nil (expand-file-name sha directory) nil 'silent))
      (unwind-protect
          (progn
            (cl-letf (((symbol-function 'che-session-restore-builder--attach)
                       (lambda (builder done)
                         (cl-incf calls) (funcall original builder done)))
                      ((symbol-function 'insert-file-contents)
                       (lambda (&rest _) (ert-fail "Parent attachment file read")))
                      ((symbol-function 'insert-file-contents-literally)
                       (lambda (&rest _) (ert-fail "Parent attachment raw file read"))))
              (setq result (che-test-read-admit (car place) (cadr place)
                                               expectation)))
            (setq store (car result))
            (should (plist-get (cdr result) :complete))
            (should (= calls 1))
            (let* ((construction (plist-get (cdr result) :construction))
                   (context (alist-get 'executionContext
                                       (che-session-metadata (plist-get construction :session))))
                   (refs (alist-get 'toolResults context)))
              (should (equal (che-session-restore-builder-results-for construction refs)
                             (vector nil text text)))))
        (che-test-read-close store))))))
