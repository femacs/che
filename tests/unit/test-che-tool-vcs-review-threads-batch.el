;;; test-che-tool-vcs-review-threads-batch.el --- Explicit review sets -*- lexical-binding: t; -*-
(require 'ert)
(require 'test-helper)
(require 'che-tool-pr-state)

(defun che-pr-batch-test--call (head observation ids)
  "Return an exact selected-set call at HEAD using OBSERVATION and IDS."
  (let ((call (che-pr-threads-test--call "pr_thread_resolve" head)))
    (plist-put call :arguments
               (append (plist-get call :arguments)
                       (list (cons "observationId" observation)
                             (cons "threadIds" ids))))))

(defun che-pr-batch-test--ack (ids)
  "Build exact aliased acknowledgements for IDS."
  (list (cons 'data
              (cl-loop for id in ids for index from 0
                       collect (cons (intern (format "resolve%d" index))
                                     (list (cons 'thread (list (cons 'id id) (cons 'isResolved t)))))))))

(ert-deftest che-tool-pr-thread-batch-schema-seals-exact-selection ()
  (let* ((tool (che-tool-forge-get 'pr_thread_resolve))
         (parameter (seq-find (lambda (p) (equal "threadIds" (plist-get p :name)))
                              (che-forged-tool-parameters tool))))
    (should parameter)
    (should (= 16 (alist-get 'maxItems (plist-get parameter :schema))))
    (let ((schema (cdr (assoc "threadIds" (alist-get 'properties (che-tool-caller--json-schema tool))))))
      (should (= 16 (alist-get 'maxItems schema)))
      (should (eq t (alist-get 'uniqueItems schema)))
      (should (equal "string" (alist-get 'type (alist-get 'items schema)))))
    (should-not (seq-find (lambda (p) (equal "threadId" (plist-get p :name)))
                         (che-forged-tool-parameters tool))))
  (che-publish-test--fixture
    (let* ((plan (che-tool-pr-state--plan
                  (che-pr-batch-test--call seed "observation" ["one" "two"])))
           (changed (copy-tree plan t)))
      (setcdr (assoc "threadIds" (alist-get 'proposal changed)) ["two" "one"])
      (should-error
       (che-tool-pr-state--plan
        (list :name "pr_thread_resolve"
              :arguments (list (cons "__normalized_plan" changed))))))))

(ert-deftest che-tool-pr-thread-batch-rejects-invalid-and-foreign-selection ()
  (che-publish-test--fixture
    (dolist (ids (list nil [] "one" ["one" "one"] [""] [3]
                      (vconcat (make-list 17 "one")) (vector (make-string 257 ?x))))
      (should-error (che-tool-pr-state--plan
                     (che-pr-batch-test--call seed "observation" ids))))
    (let* ((che-tool-pr-state--thread-observations (make-hash-table :test #'equal))
           (read-plan (che-tool-pr-state--plan (che-pr-threads-test--call "pr_threads" seed)))
           (id (che-tool-pr-state--remember-threads
                read-plan '((threads . (((id . "one") (isResolved . :json-false)))))))
           (plan (che-tool-pr-state--plan (che-pr-batch-test--call seed id ["one" "foreign"]))))
      (should-error (che-tool-pr-state--thread-member plan))
      (should (gethash id che-tool-pr-state--thread-observations)))))

(ert-deftest che-tool-pr-thread-batch-argv-and-ack-are-exact ()
  (let* ((ids '("one\"{foreign}" "two"))
         (plan `((tool . "pr_thread_resolve")
                 (proposal . (("threadIds" . ,(vconcat ids))))))
         (argv (che-tool-pr-state--argv plan))
         (query (nth 4 argv)))
    (should (string-match-p "resolve0:resolveReviewThread" query))
    (should (string-match-p "resolve1:resolveReviewThread" query))
    (should-not (string-match-p "foreign" query))
    (should (equal (last argv 4) '("-f" "id0=one\"{foreign}" "-f" "id1=two")))
    (should (che-tool-pr-state--resolve-data plan (json-encode (che-pr-batch-test--ack ids))))
    (dolist (body (list (che-pr-batch-test--ack '("one\"{foreign}"))
                       (che-pr-batch-test--ack '("two" "one\"{foreign}"))
                       (append (che-pr-batch-test--ack ids) '((errors . [((message . "partial"))])))
                       '((data . ((resolve0 . ((thread . ((id . "one") (isResolved . t)))))
                                  (resolve1 . nil))))))
      (should-error (che-tool-pr-state--resolve-data plan (json-encode body))))))

(ert-deftest che-tool-pr-thread-batch-max-set-and-false-acknowledgement ()
  (let* ((ids (cl-loop for index below 16 collect (format "thread-%d" index)))
         (plan `((tool . "pr_thread_resolve") (proposal . (("threadIds" . ,(vconcat ids))))))
         (ack (che-pr-batch-test--ack ids)))
    (should (= 16 (length (che-tool-pr-state--selected-threads (alist-get 'proposal plan)))))
    (should (string-match-p "resolve15:resolveReviewThread" (nth 4 (che-tool-pr-state--argv plan))))
    (should (che-tool-pr-state--resolve-data plan (json-encode ack)))
    (setcdr (assq 'isResolved (alist-get 'thread (alist-get 'resolve15 (alist-get 'data ack)))) :json-false)
    (should-error (che-tool-pr-state--resolve-data plan (json-encode ack)))
    (should (che-tool-pr-state--resolve-data plan (json-encode (che-pr-batch-test--ack ids))))))

(defun che-pr-batch-test--threads (head &optional resolved)
  "Return two observed threads at HEAD, optionally RESOLVED."
  (let* ((data (che-pr-threads-test--data head resolved))
         (connection (alist-get 'reviewThreads
                                (alist-get 'pullRequest (alist-get 'repository (alist-get 'data data)))))
         (first (aref (alist-get 'nodes connection) 0))
         (second (copy-tree first t)))
    (setcdr (assq 'id second) "thread-second")
    (setcdr (assq 'id (aref (alist-get 'nodes (alist-get 'comments second)) 0)) "comment-second")
    (setcdr (assq 'nodes connection) (vector first second))
    data))

(ert-deftest che-tool-pr-thread-batch-native-one-effect-and-independent-readback ()
  (skip-unless (eq system-type 'darwin))
  (che-publish-test--fixture
    (let ((process-environment (copy-sequence process-environment))
          (exec-path (cons temp-dir exec-path))
          (che-tool-pr-state--thread-observations (make-hash-table :test #'equal)))
      (che-pr-threads-test--host source temp-dir (che-pr-batch-test--threads seed))
      (let* ((read (che-publish-test--execute (che-pr-threads-test--call "pr_threads" seed) session))
             (id (alist-get 'observationId read))
             (ids '("thread-fixture" "thread-second")))
        (should (equal "observed" (alist-get 'status read)))
        (che-pr-threads-test--host source temp-dir (che-pr-batch-test--ack ids))
        (let* ((result (che-publish-test--execute (che-pr-batch-test--call seed id (vconcat ids)) session))
               (host (che-execution-record-request
                      (che-execution-get (car (last (alist-get 'executionIds result)))))))
          (ert-info ((format "Native selected-set outcome: %S" result))
            (should (equal "submitted" (alist-get 'status result))))
          (should (equal ids (alist-get 'threadIds (alist-get 'resolution result))))
          (should (eq t (alist-get 'acknowledged (alist-get 'resolution result))))
          (should (eq t (alist-get 'readbackRequired (alist-get 'resolution result))))
          (should (eq 'non-idempotent (che-execution-request-idempotency host)))
          (should (= 1 (seq-count
                        (lambda (execution-id)
                          (che-execution-request-network
                           (che-execution-record-request (che-execution-get execution-id))))
                        (alist-get 'executionIds result))))
          (should-not (gethash id che-tool-pr-state--thread-observations))
          (should (equal (last (che-execution-request-command host) 4)
                         '("-f" "id0=thread-fixture" "-f" "id1=thread-second")))
          (should (zerop (hash-table-count che-execution--network-authorizations))))
        (che-pr-threads-test--host source temp-dir (che-pr-batch-test--threads seed t))
        (let ((readback (che-publish-test--execute (che-pr-threads-test--call "pr_threads" seed) session)))
          (should (= 2 (alist-get 'resolvedCount (alist-get 'threadSummary readback))))
          (should (equal "observed" (alist-get 'status readback))))))))

(ert-deftest che-tool-pr-thread-batch-native-partial-effect-remains-unknown ()
  (skip-unless (eq system-type 'darwin))
  (che-publish-test--fixture
    (let ((process-environment (copy-sequence process-environment))
          (exec-path (cons temp-dir exec-path))
          (che-tool-pr-state--thread-observations (make-hash-table :test #'equal)))
      (che-pr-threads-test--host source temp-dir (che-pr-batch-test--threads seed))
      (let* ((read (che-publish-test--execute (che-pr-threads-test--call "pr_threads" seed) session))
             (id (alist-get 'observationId read)))
        (che-pr-threads-test--host source temp-dir (che-pr-batch-test--ack '("thread-fixture")))
        (let ((result (che-publish-test--execute
                       (che-pr-batch-test--call seed id ["thread-fixture" "thread-second"]) session)))
          (should (equal "unknown" (alist-get 'status result)))
          (should (eq :false (alist-get 'acknowledged (alist-get 'resolution result))))
          (should-not (gethash id che-tool-pr-state--thread-observations))
          (should (zerop (hash-table-count che-execution--network-authorizations))))))))

(ert-deftest che-tool-pr-thread-batch-native-lost-one-member-refuses-whole-effect ()
  (skip-unless (eq system-type 'darwin))
  (che-publish-test--fixture
    (let ((process-environment (copy-sequence process-environment))
          (exec-path (cons temp-dir exec-path))
          (che-tool-pr-state--thread-observations (make-hash-table :test #'equal)))
      (che-pr-threads-test--host source temp-dir (che-pr-batch-test--threads seed))
      (let* ((read (che-publish-test--execute (che-pr-threads-test--call "pr_threads" seed) session))
             (id (alist-get 'observationId read))
             (marker (expand-file-name "unwanted-effect" temp-dir))
             (che-publish-test-before-approval
              (lambda ()
                (setf (plist-get (gethash id che-tool-pr-state--thread-observations) :unresolved)
                      '("thread-fixture")))))
        (che-pr-test--host source temp-dir (concat "touch " (shell-quote-argument marker) "\nexit 0\n"))
        (let ((result (che-publish-test--execute
                       (che-pr-batch-test--call seed id ["thread-fixture" "thread-second"]) session)))
          (should (equal "refused" (alist-get 'status result)))
          (should-not (file-exists-p marker))
          (should (gethash id che-tool-pr-state--thread-observations))
          (should (zerop (hash-table-count che-execution--network-authorizations))))))))

(ert-deftest che-tool-pr-thread-batch-native-cancel-consumes-set-and-keeps-foreign-worker ()
  (skip-unless (eq system-type 'darwin))
  (che-publish-test--fixture
    (let* ((process-environment (copy-sequence process-environment))
           (exec-path (cons temp-dir exec-path))
           (che-tool-pr-state--thread-observations (make-hash-table :test #'equal))
           (pid-file (expand-file-name "owned-child" temp-dir))
           handle result failure tick timer child record foreign id)
      (unwind-protect
          (progn
            (che-pr-threads-test--host source temp-dir (che-pr-batch-test--threads seed))
            (setq id (alist-get 'observationId
                               (che-publish-test--execute (che-pr-threads-test--call "pr_threads" seed) session))
                  foreign (make-process :name "review-set-foreign" :command '("/bin/sleep" "10") :noquery t))
            (che-pr-test--host source temp-dir
                              (concat "sleep 10 &\nowned_child=$!\nprintf '%s' \"$owned_child\" > "
                                      (shell-quote-argument pid-file) "\nwait \"$owned_child\"\n"))
            (cl-letf (((symbol-function 'che-approval-authorize-async)
                       (lambda (tool call actual-session _observer callback)
                         (funcall callback 'human "exact selected-set fixture"
                                  (che-authorization-issue-receipt
                                   (che-approval--authorization-proposal tool call actual-session) 'human))
                         (list :cancel #'ignore))))
              (setq handle (che-tool-caller-execute-async
                            (che-pr-batch-test--call seed id ["thread-fixture" "thread-second"])
                            session #'ignore (lambda (value) (setq result value))
                            (lambda (value) (setq failure value))))
              (setq timer (run-at-time 0.01 nil (lambda () (setq tick t))))
              (let ((deadline (+ (float-time) 5)))
                (while (and (not (file-exists-p pid-file)) (not result) (not failure) (< (float-time) deadline))
                  (accept-process-output nil 0.01)))
              (should tick) (should-not failure) (should-not result) (should (file-exists-p pid-file))
              (should-not (gethash id che-tool-pr-state--thread-observations))
              (setq child (string-to-number (with-temp-buffer (insert-file-contents pid-file) (buffer-string)))
                    record (che-execution-get (che-tool-caller-handle-execution-id handle)))
              (che-tool-caller-cancel-handle handle)
              (let ((deadline (+ (float-time) 1)))
                (while (and (process-attributes child) (< (float-time) deadline)) (accept-process-output nil 0.01)))
              (should (eq 'canceled (che-execution-record-status record)))
              (should-not (process-attributes child)) (should (process-live-p foreign)) (should-not result)
              (should (zerop (hash-table-count che-execution--network-authorizations)))))
        (when (timerp timer) (cancel-timer timer))
        (when handle (che-tool-caller-cancel-handle handle))
        (when (and foreign (process-live-p foreign)) (delete-process foreign))
        (when (and child (process-attributes child)) (ignore-errors (signal-process child 'SIGKILL)))))))

(provide 'test-che-tool-vcs-review-threads-batch)
