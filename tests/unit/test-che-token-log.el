;;; test-che-token-log.el --- Private token receipts -*- lexical-binding: t; -*-
(require 'ert)
(require 'che-token-log)
(require 'che-approval-guard)
(ert-deftest che-token-log-usage-snapshots-merge-without-double-counting ()
  "Repeated provider snapshots count once; partial changes retain known fields."
  (let ((che-token-log--requests (make-hash-table :test 'equal))
        (che-token-log--usage (make-hash-table :test 'equal))
        records)
    (cl-letf (((symbol-function 'che-token-log-write)
               (lambda (row) (push (copy-tree row) records))))
      (dolist (id '("first" "second"))
        (che-token-log-dispatch
         (che-llm-request--make-envelope
          :provider 'fixture :model "fixture"
          :headers '(("Authorization" . "Bearer fixture-key-1234"))
          :identity (list :request-id id :purpose "agent"))))
      (che-token-log-event 'usage "first"
                           '(:input-tokens 100 :output-tokens 0
                             :cache-read-tokens 80 :raw ((first . t))))
      (che-token-log-event 'usage "first"
                           '(:input-tokens 100 :output-tokens 0
                             :cache-read-tokens 80 :raw ((repeated . t))))
      (che-token-log-event 'usage "first"
                           '(:output-tokens 20 :total-tokens 120))
      (che-token-log-event 'usage "first"
                           '(:input-tokens nil :output-tokens 20
                             :cache-read-tokens -1 :total-tokens 120))
      (che-token-log-event 'usage "second"
                           '(:input-tokens 100 :output-tokens 20
                             :total-tokens 120 :cache-read-tokens 80))
      (che-token-log-event 'completed "first" nil)
      (che-token-log-event 'error "second" '(:class timeout)))
    (let* ((usage (cl-remove-if-not
                   (lambda (row) (equal "usage" (alist-get 'phase row)))
                   (nreverse records)))
           (first (cl-remove-if-not
                   (lambda (row) (equal "first" (alist-get 'requestId row)))
                   usage)))
      (should (= 3 (length usage)))
      (should (= 2 (length first)))
      (should (zerop (alist-get 'outputTokens (car first))))
      (should (= 100 (alist-get 'inputTokens (cadr first))))
      (should (= 80 (alist-get 'cacheReadTokens (cadr first))))
      (should (= 20 (alist-get 'outputTokens (cadr first))))
      (should (equal "cumulative-snapshot" (alist-get 'usageKind (cadr first)))))
    (should (zerop (hash-table-count che-token-log--requests)))
    (should (zerop (hash-table-count che-token-log--usage)))))
(ert-deftest che-token-log-native-credential-and-usage ()
  (let* ((owned-directory (make-temp-file "che-token-log-test-" t))
         (che-token-log-directory (expand-file-name "new-ledger/" owned-directory))
         (che-token-log--process nil) (che-token-log--written 0)
         (che-token-log--requests (make-hash-table :test 'equal))
         (che-token-log--usage (make-hash-table :test 'equal))
         (key "sk-fixture-secret-1234")
         (envelope (che-llm-request--make-envelope
                    :provider 'fixture :model "fixture"
                    :headers `(("Authorization" . ,(concat "Bearer " key)))
                    :identity '(:request-id "r" :purpose "approval-guard" :task-id "task" :run-id "run"))))
    (unwind-protect
        (progn
          (che-token-log-dispatch envelope)
          (che-token-log-event 'usage "r" '(:input-tokens 100 :output-tokens 20 :total-tokens 120 :cache-read-tokens 50))
          (che-token-log-event 'completed "r" nil)
          (let ((deadline (+ (float-time) 5)))
            (while (and (< che-token-log--written 3) (< (float-time) deadline))
              (accept-process-output che-token-log--process 0.02)))
          (should (= che-token-log--written 3))
          (should (= (logand (file-modes che-token-log-directory) #o777) #o700))
          (should (= (logand (file-modes che-token-log--file) #o777) #o600))
          (let* ((text (with-temp-buffer (insert-file-contents che-token-log--file) (buffer-string)))
                 (rows (mapcar (lambda (line) (json-parse-string line :object-type 'alist))
                               (split-string text "\n" t)))
                 (usage (nth 1 rows)))
            (should-not (string-match-p (regexp-quote key) text))
            (should (equal (alist-get 'keySuffix usage) "1234"))
            (should (equal (alist-get 'keySha256 usage) (secure-hash 'sha256 key)))
            (should (equal (alist-get 'purpose usage) "approval-guard"))
            (should (equal (alist-get 'taskId usage) "task"))
            (should (= (alist-get 'totalTokens usage) 120))
            (should (= (alist-get 'cacheReadTokens usage) 50))
            (should (eq (alist-get 'cacheWriteTokens usage) :null)))
          (should (= (hash-table-count che-token-log--requests) 0)))
      (che-token-log-close)
      (when (process-live-p che-token-log--process) (delete-process che-token-log--process))
      (delete-directory owned-directory t))))
(ert-deftest che-token-log-guard-oversize-before-model ()
  (let ((che-approval-guard-max-input-bytes 5))
    (cl-letf (((symbol-function 'che-approval-guard--system-prompt) (lambda () "政策"))
              ((symbol-function 'che-approval-guard--payload) (lambda (&rest _) "evidence")))
      (should-error (che-approval-guard--bounded-messages nil nil nil nil)))))

(ert-deftest che-token-log-parent-facts-are-captured-without-local-task-invention ()
  (let* ((session (make-che-session :id "child" :parent-session-id "parent"
                                  :metadata '((parentTaskId . "adapter-task"))))
         (identity (che-llm--request-identity
                    (list :request-id "request" :session-id "child" :run-id "run"
                          :connection-session session :parent-task-id "forged")))
         (envelope (che-llm-request--make-envelope :identity identity :provider 'deepseek
                   :model "fixture" :headers '(("Authorization" . "Bearer fixture-key-1234"))))
         (che-token-log--requests (make-hash-table :test 'equal))
         (che-token-log--usage (make-hash-table :test 'equal)) records)
    (should-not (plist-get identity :task-id))
    (should (equal "adapter-task" (plist-get identity :parent-task-id)))
    (cl-letf (((symbol-function 'che-token-log-write) (lambda (row) (push (copy-tree row) records))))
      (che-token-log-dispatch envelope)
      (che-session-metadata-set session 'parentTaskId "changed-later")
      (che-token-log-event 'usage "request" '(:input-tokens 12 :output-tokens 3))
      (che-token-log-event 'completed "request" nil))
    (should (= 3 (length records)))
    (dolist (record records)
      (should (equal "parent" (alist-get 'parentSessionId record)))
      (should (equal "adapter-task" (alist-get 'parentTaskId record)))
      (should-not (alist-get 'taskId record))
      (should (equal "1234" (alist-get 'keySuffix record))))
    (should-not (gethash "request" che-token-log--requests))))

(ert-deftest che-token-log-parent-facts-refuse-mismatched-or-oversized-session ()
  (let ((session (make-che-session :id "child" :parent-session-id "parent"
                                 :metadata '((parentTaskId . "adapter-task")))))
    (let ((identity (che-llm--request-identity (list :session-id "foreign" :connection-session session))))
      (should-not (plist-get identity :parent-task-id))
      (should-not (plist-get identity :parent-session-id)))
    (che-session-metadata-set session 'parentTaskId (make-string 257 ?a))
    (should-not (plist-get (che-llm--request-identity (list :session-id "child" :connection-session session))
                           :parent-task-id))
    (should-not (plist-get (che-llm--request-identity '(:session-id "child" :parent-task-id "forged"))
                           :parent-task-id))))

(ert-deftest che-token-log-foreign-writer-ack-does-not-count ()
  (let ((che-token-log--process 'current) (che-token-log--written 0))
    (che-token-log--acknowledge 'old "written\nwritten\n")
    (should (zerop che-token-log--written))
    (che-token-log--acknowledge 'current "written\n")
    (should (= 1 che-token-log--written))))

(ert-deftest che-token-log-parent-attribution-crosses-real-runtime-boundary ()
  (require 'che-model-runtime)
  (let* ((session (make-che-session :id "child" :parent-session-id "parent"
                                  :metadata '((parentTaskId . "adapter"))))
         (options (che-model-runtime--transport-options
                   (list :connection-session session :session-id "forged-session"
                         :receipt-parent-facts '(:session-id "child" :parent-task-id "forged"))))
         (che-token-log--requests (make-hash-table :test 'equal))
         (che-token-log--usage (make-hash-table :test 'equal)) records)
    (should-not (plist-get options :connection-session))
    (should (equal "child" (plist-get options :session-id)))
    (che-session-metadata-set session 'parentTaskId "changed-after-runtime")
    (setq options (plist-put options :request-id "runtime-request"))
    (let ((envelope (che-llm-request--make-envelope :provider 'deepseek :model "fixture"
                     :identity (che-llm--request-identity options) :headers nil)))
      (cl-letf (((symbol-function 'che-token-log-write) (lambda (row) (push row records))))
        (che-token-log-dispatch envelope)
        (che-token-log-event 'usage "runtime-request" '(:input-tokens 1))))
    (dolist (record records)
      (should (equal "adapter" (alist-get 'parentTaskId record)))
      (should (equal "parent" (alist-get 'parentSessionId record)))
      (should-not (alist-get 'taskId record)))
    (should-not (plist-get (che-model-runtime--transport-options
                           '(:receipt-parent-facts (:session-id "fake" :parent-task-id "forged")))
                          :receipt-parent-facts))))
(ert-deftest che-token-log-error-class-is-bounded-without-raw-content ()
  "Error receipts preserve classification and identity, not sensitive payload."
  (dolist (class '(timeout dns connect tls http http-5xx mid-stream-close idle-timeout
                  nil unknown-error "timeout" (quote timeout)))
    (let ((che-token-log--requests (make-hash-table :test 'equal))
          (che-token-log--usage (make-hash-table :test 'equal)) record)
      (puthash "request" '((requestId . "request") (purpose . "agent")
                           (runId . "run") (keySuffix . "test"))
               che-token-log--requests)
      (cl-letf (((symbol-function 'che-token-log-write)
                 (lambda (row) (setq record (copy-tree row)))))
        (che-token-log-event 'error "request"
                             (list :class class :message "PRIVATE-ERROR-CONTENT"
                                   :partial-content "PRIVATE-MODEL-CONTENT")))
      (should (equal "error" (alist-get 'phase record)))
      (should (equal "run" (alist-get 'runId record)))
      (should (equal "test" (alist-get 'keySuffix record)))
      (should (equal (alist-get 'errorClass record)
                     (and (memq class '(timeout dns connect tls http http-5xx mid-stream-close idle-timeout))
                          (symbol-name class))))
      (should-not (assoc 'inputTokens record))
      (should-not (string-match-p "PRIVATE" (json-encode record)))
      (should-not (gethash "request" che-token-log--requests)))))

(provide 'test-che-token-log)

(ert-deftest che-token-log-session-latest-state-without-historical-conversion ()
  (let* ((che-session-directory (make-temp-file "che-last-state-test-" t))
         (session (che-session-create "first" 'deepseek))
         (file (che-session-history-file session))
         (original (symbol-function 'che-session--decoded-json-value))
         (states 0))
    (unwind-protect
        (progn
          (with-temp-file file
            (insert (json-encode (che-session--header-entry session)) "\n")
            (dotimes (i 20)
              (setf (che-session-name session) (format "state-%d" i))
              (insert (json-encode (che-session--state-entry session)) "\n"))
            (insert "{torn state\n"))
          (cl-letf (((symbol-function 'che-session--decoded-json-value)
                     (lambda (value)
                       (when (and (hash-table-p value) (equal (gethash "type" value) "state"))
                         (cl-incf states))
                       (funcall original value))))
            (should (equal (che-session-name (che-session--load-jsonl file)) "state-19")))
          (should (= states 1)))
      (delete-directory che-session-directory t))))

(ert-deftest che-token-log-cli-exact-resume-skips-unrelated-sessions ()
  (require 'che-cli)
  (let* ((che-session-directory (make-temp-file "che-exact-session-test-" t))
         (session (che-session-create "exact" 'deepseek)))
    (unwind-protect
        (progn
          (che-session-save session)
          (cl-letf (((symbol-function 'che-session-list) (lambda () (error "Unrelated Session enumeration"))))
            (should (equal (che-session-id (che-cli--resolve-session (list :resume (che-session-id session))))
                           (che-session-id session)))))
      (delete-directory che-session-directory t))))
