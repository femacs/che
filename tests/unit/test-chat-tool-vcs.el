;;; test-chat-tool-vcs.el --- Typed VCS tool tests -*- lexical-binding: t; -*-

(require 'ert)
(require 'test-helper)
(require 'chat-tool-vcs)
(require 'chat-capability-packs)

(defun chat-tool-vcs-test--git (root &rest args)
  "Run Git ARGS in ROOT or signal a test failure."
  (let ((default-directory (file-name-as-directory root))
        (process-environment
         (cons "GIT_CONFIG_GLOBAL=/dev/null"
               (cons "GIT_CONFIG_SYSTEM=/dev/null" process-environment))))
    (unless (zerop (apply #'process-file "git" nil nil nil args))
      (ert-fail (format "git failed: %S" args)))))

(defun chat-tool-vcs-test--repository (root)
  "Create a minimal repository under ROOT."
  (chat-tool-vcs-test--git root "init" "-q")
  (chat-tool-vcs-test--git root "config" "user.name" "Chat Test")
  (chat-tool-vcs-test--git root "config" "user.email" "chat@example.invalid")
  (chat-tool-vcs-test--git root "config" "commit.gpgsign" "false")
  (with-temp-file (expand-file-name "base.txt" root) (insert "base\n"))
  (chat-tool-vcs-test--git root "add" "base.txt")
  (chat-tool-vcs-test--git root "commit" "-qm" "base"))

(defun chat-tool-vcs-test--await (plan)
  "Run normalized PLAN and return (RESULT . HANDLE)."
  (let (result failure handle)
    (setq handle
          (chat-tool-vcs--run-async
           (list plan)
           (lambda (value) (setq result value))
           (lambda (message) (setq failure message))))
    (let ((deadline (+ (float-time) 5)))
      (while (and (not result) (not failure) (< (float-time) deadline))
        (accept-process-output nil 0.05)))
    (when failure (ert-fail failure))
    (unless result (ert-fail "Timed out waiting for typed VCS result"))
    (cons result handle)))

(ert-deftest chat-tool-vcs-registers-closed-tools-without-legacy-status ()
  "The capability surface uses typed VCS tools only."
  (should (chat-tool-forge-get 'vcs_query))
  (should (chat-tool-forge-get 'vcs_remote))
  (should-not (chat-tool-forge-get 'programming_git_status))
  (should (memq 'vcs_query chat-capability-programming-base-tools))
  (should (memq 'vcs_remote chat-capability-programming-workspace-tools))
  (should-not (memq 'programming_git_status chat-capability-programming-tools)))

(ert-deftest chat-tool-vcs-normalizes-query-and-rejects-option-injection ()
  "Prepared queries freeze root, operation, paths and a digest."
  (chat-test-with-temp-dir
   (chat-tool-vcs-test--repository temp-dir)
   (let* ((session (make-chat-session :id "vcs-plan"))
          (chat-tool-caller-current-session session)
          (chat-tool-caller-current-state-session session)
          (chat-files-allowed-directories (list temp-dir)))
     (chat-session-set-working-directory session temp-dir)
     (let* ((tool (chat-tool-forge-get 'vcs_query))
            (prepared
             (chat-tool-vcs--prepare
              tool
              '(:id "query" :name "vcs_query"
                :arguments (("operation" . "diff")
                            ("revision" . "HEAD~1")
                            ("paths" . ["base.txt"])))))
            (plan (cdr (assoc "__normalized_plan"
                              (plist-get (plist-get prepared :call)
                                         :arguments)))))
       (should (equal "vcs.query.diff" (alist-get 'operation plan)))
       (should (equal '("base.txt") (alist-get 'paths plan)))
       (should (= 64 (length (alist-get 'digest plan))))
       (should (equal '(read)
                      (chat-forged-tool-effects (plist-get prepared :tool)))))
     (should-error
      (chat-tool-vcs--query-plan
       '(("operation" . "history") ("revision" . "--all"))))
     (should-error
      (chat-tool-vcs--query-plan
       '(("operation" . "status") ("paths" . ["base.txt"]))))
     (should-error
      (chat-tool-vcs--query-plan
       '(("operation" . "status") ("unknown" . "value")))))))

(ert-deftest chat-tool-vcs-normalizes-remote-refs-as-outbound-read-only ()
  "A remote query accepts a configured name, never a URL or option."
  (chat-test-with-temp-dir
   (chat-tool-vcs-test--repository temp-dir)
   (chat-tool-vcs-test--git temp-dir "remote" "add" "origin"
                            "https://example.invalid/repo.git")
   (let* ((session (make-chat-session :id "vcs-remote-plan"))
          (chat-tool-caller-current-session session)
          (chat-tool-caller-current-state-session session)
          (chat-files-allowed-directories (list temp-dir))
          (_working-directory
           (chat-session-set-working-directory session temp-dir))
          (prepared
           (chat-tool-vcs--prepare
            (chat-tool-forge-get 'vcs_remote)
            '(:id "remote-refs" :name "vcs_remote"
              :arguments (("operation" . "refs")
                          ("remote" . "origin")
                          ("limit" . 7)))))
          (plan (cdr (assoc "__normalized_plan"
                            (plist-get (plist-get prepared :call)
                                       :arguments)))))
     (should (equal "vcs.remote.refs" (alist-get 'operation plan)))
     (should (eq t (alist-get 'network plan)))
     (should (= 7 (alist-get 'limit plan)))
     (should (equal '(read outbound)
                    (chat-forged-tool-effects (plist-get prepared :tool))))
     (should (equal "origin" (car (last (chat-tool-vcs--command plan)))))
     (should (= 64 (length (alist-get 'remoteTargetDigest plan))))
     (should-error
      (chat-tool-vcs--remote-plan
       '(("operation" . "refs")
         ("remote" . "https://example.invalid/repo.git"))))
     (should-error
      (chat-tool-vcs--remote-plan
       '(("operation" . "refs") ("remote" . "--upload-pack=x"))))
     (should-error
      (chat-tool-vcs--remote-plan
       '(("operation" . "refs") ("remote" . "missing"))))
     (should-error
      (chat-tool-vcs--remote-plan '(("operation" . "refs")))))))

(ert-deftest chat-tool-vcs-refuses-a-remote-target-that-changed-after-approval ()
  "Execution cannot reinterpret an approved remote name as a new target."
  (chat-test-with-temp-dir
   (chat-tool-vcs-test--repository temp-dir)
   (chat-tool-vcs-test--git temp-dir "remote" "add" "origin"
                            "https://first.example/repo.git")
   (let* ((session (make-chat-session :id "vcs-remote-drift"))
          (chat-tool-caller-current-session session)
          (chat-tool-caller-current-state-session session)
          (chat-files-allowed-directories (list temp-dir)))
     (chat-session-set-working-directory session temp-dir)
     (let ((plan (chat-tool-vcs--remote-plan
                  '(("operation" . "refs") ("remote" . "origin")))))
       (chat-tool-vcs-test--git temp-dir "remote" "set-url" "origin"
                                "https://second.example/repo.git")
       (should-error (chat-tool-vcs--execution-request plan nil)
                     :type 'chat-execution-invalid-request)))))

(ert-deftest chat-tool-vcs-revalidates-hidden-normalized-plans ()
  "A model cannot use the internal prepared argument to escape the boundary."
  (chat-test-with-temp-dir
   (chat-tool-vcs-test--repository temp-dir)
   (let* ((session (make-chat-session :id "vcs-hidden-plan"))
          (chat-tool-caller-current-session session)
          (chat-tool-caller-current-state-session session)
          (chat-files-allowed-directories (list temp-dir))
          (tool (chat-tool-forge-get 'vcs_query))
          (valid (chat-tool-vcs--query-plan
                  `(("operation" . "status") ("directory" . ,temp-dir))))
          (forged (copy-tree valid)))
     (chat-session-set-working-directory session temp-dir)
     (setcdr (assq 'repositoryRoot forged) "/")
     (should-error
      (chat-tool-vcs--plan
       tool `(:name "vcs_query"
              :arguments (("__normalized_plan" . ,forged)))))
     (should (equal valid
                    (chat-tool-vcs--plan
                     tool `(:name "vcs_query"
                            :arguments (("__normalized_plan" . ,valid)))))))))

(ert-deftest chat-tool-vcs-binds-default-root-to-durable-state-session ()
  "VCS planning ignores an ephemeral execution projection's directory."
  (chat-test-with-temp-dir
   (let ((state-root (expand-file-name "state" temp-dir))
         (execution-root (expand-file-name "execution" temp-dir)))
     (make-directory state-root)
     (make-directory execution-root)
     (chat-tool-vcs-test--repository state-root)
     (chat-tool-vcs-test--repository execution-root)
     (let ((state (make-chat-session :id "vcs-state"))
           (execution (make-chat-session :id "vcs-execution")))
       (chat-session-set-working-directory state state-root)
       (chat-session-set-working-directory execution execution-root)
       (let ((chat-tool-caller-current-session execution)
             (chat-tool-caller-current-state-session state)
             (chat-files-allowed-directories (list temp-dir)))
         (should
          (equal (file-name-as-directory (file-truename state-root))
                 (alist-get
                  'repositoryRoot
                  (chat-tool-vcs--query-plan
                   '(("operation" . "status")))))))))))

(ert-deftest chat-tool-vcs-parses-status-history-and-refs ()
  "Structured parsers preserve domain fields instead of returning prose."
  (let ((status (chat-tool-vcs--status-result
                 "## main...origin/main\0 M tracked file\0?? new file\0")))
    (should (equal "main...origin/main" (alist-get 'branch status)))
    (should (eq :json-false (alist-get 'clean status)))
    (should (equal '("tracked file" "new file")
                   (mapcar (lambda (entry) (alist-get 'path entry))
                           (alist-get 'entries status)))))
  (let ((history
         (chat-tool-vcs--history-result
          "abc\0parent\0Author\02026-01-01T00:00:00Z\0subject\0\0")))
    (should (equal "abc" (alist-get 'commit (car history))))
    (should (equal '("parent") (alist-get 'parents (car history)))))
  (let ((refs
         (chat-tool-vcs--refs-result
          "refs/heads/main\tabc\tcommit\torigin/main\n")))
    (should (equal "branch" (alist-get 'kind (car refs))))
    (should (equal "origin/main" (alist-get 'upstream (car refs)))))
  (let ((remote
         (chat-tool-vcs--remote-refs-result
          "abc\trefs/heads/main\ndef\trefs/tags/v1\n" 1)))
    (should (= 1 (alist-get 'returned remote)))
    (should (= 1 (alist-get 'omitted remote)))
    (should (equal "refs/heads/main"
                   (alist-get 'name (car (alist-get 'refs remote)))))))

(ert-deftest chat-tool-vcs-remote-metadata-redacts-secrets-and-local-paths ()
  "Remote inspection exposes identity metadata without raw sensitive targets."
  (let* ((result
          (chat-tool-vcs--remote-result
           (concat
            "origin\thttps://user:secret@example.com/repo.git?token=x (fetch)\n"
            "origin\t/path/to/repo.git (push)\n")))
         (remote (car result))
         (fetch (car (alist-get 'fetchTargets remote)))
         (push (car (alist-get 'pushTargets remote)))
         (printed (prin1-to-string result)))
    (should (equal "https" (alist-get 'transport fetch)))
    (should (equal "example.com" (alist-get 'host fetch)))
    (should (alist-get 'credentialsRedacted fetch))
    (should (equal "local" (alist-get 'transport push)))
    (should-not (string-match-p "secret\\|token=x\\|/Users/private" printed))))

(ert-deftest chat-tool-vcs-refuses-partial-structured-output ()
  "Only free-form diffs may return a bounded partial result."
  (let ((status '((action . "status") (operation . "vcs.query.status")
                  (repositoryRoot . "/tmp/") (digest . "digest")))
        (diff '((action . "diff") (operation . "vcs.query.diff")
                (repositoryRoot . "/tmp/") (digest . "digest"))))
    (should-error (chat-tool-vcs--parse-result status "## main\0" t))
    (should (eq t (alist-get 'truncated
                             (alist-get 'data
                                        (chat-tool-vcs--parse-result
                                         diff "partial" t)))))))

(ert-deftest chat-tool-vcs-preparation-exposes-exact-read-resource ()
  "Scheduler identity is the normalized repository, never a broad write lock."
  (chat-test-with-temp-dir
   (chat-tool-vcs-test--repository temp-dir)
   (let* ((session (make-chat-session :id "vcs-resource"))
          (chat-tool-caller-current-session session)
          (chat-tool-caller-current-state-session session)
          (chat-files-allowed-directories (list temp-dir))
          (call '(:id "remote" :name "vcs_remote"
                  :arguments (("operation" . "inspect")))))
     (chat-session-set-working-directory session temp-dir)
     (let* ((prepared
             (chat-tool-vcs--prepare (chat-tool-forge-get 'vcs_remote) call))
            (prepared-call (plist-get prepared :call))
            (plan (cdr (assoc "__normalized_plan"
                              (plist-get prepared-call :arguments))))
            (resources (chat-tool-vcs--resources prepared-call)))
       (should (equal "vcs.remote.inspect" (alist-get 'operation plan)))
       (should (eq :json-false (alist-get 'network plan)))
       (should (equal 'read (plist-get (car resources) :mode)))
       (should (string-prefix-p "repository:"
                                (plist-get (car resources) :resource)))))))

(ert-deftest chat-tool-vcs-remote-refs-use-one-outer-approval-receipt ()
  "The full caller authorizes once, then performs a bounded remote ref query."
  (skip-unless (eq system-type 'darwin))
  (chat-test-with-temp-dir
   (chat-tool-vcs-test--repository temp-dir)
   (let ((remote-root (expand-file-name "remote.git" temp-dir)))
     (make-directory remote-root)
     (chat-tool-vcs-test--git remote-root "init" "--bare" "-q")
     (chat-tool-vcs-test--git temp-dir "remote" "add" "origin" remote-root)
     (chat-tool-vcs-test--git temp-dir "push" "-q" "origin"
                               "HEAD:refs/heads/main"))
   (let* ((chat-execution-directory
           (expand-file-name "executions/" chat-state-dir))
          (chat-execution--records (make-hash-table :test 'equal))
          (chat-execution--backends (make-hash-table :test 'eq))
          (chat-execution--network-authorizations (make-hash-table :test 'equal))
          (chat-authorization--receipts (make-hash-table :test 'equal))
          (chat-approval-mode 'dangerous)
          (chat-approval-guard-shadow nil)
          (session (make-chat-session :id "vcs-remote-execution"))
          result failure)
     (chat-session-set-root-directory session temp-dir)
     (chat-session-set-working-directory session temp-dir)
     (chat-execution-initialize)
     (condition-case nil
         (chat-execution-backend-for-policy 'network-inspect)
       (chat-execution-capability-unavailable
        (ert-skip "No measured network-inspect backend is available")))
     (chat-tool-caller-execute-async
      '(:id "remote-ref-call" :name "vcs_remote"
        :arguments (("operation" . "refs")
                    ("remote" . "origin")
                    ("limit" . 5)))
      session nil
      (lambda (value) (setq result value))
      (lambda (message) (setq failure message)))
     (let ((deadline (+ (float-time) 5)))
       (while (and (not result) (not failure) (< (float-time) deadline))
         (accept-process-output nil 0.05)))
     (when failure (ert-fail failure))
     (unless result (ert-fail "Timed out waiting for remote refs"))
     (let* ((parsed (chat-mdp-parse result))
            (data (chat-tool-vcs--argument parsed "data"))
            (refs (chat-tool-vcs--argument data "refs")))
       (should (equal "vcs.remote.refs"
                      (chat-tool-vcs--argument parsed "operation")))
       (should (equal "origin" (chat-tool-vcs--argument parsed "remote")))
       (should (= 1 (length refs)))
       (should (equal "refs/heads/main"
                      (chat-tool-vcs--argument (car refs) "name"))))
     (should (zerop (hash-table-count chat-authorization--receipts)))
     (should (zerop (hash-table-count
                     chat-execution--network-authorizations))))))

(ert-deftest chat-tool-vcs-runs-closed-grammar-through-durable-inspect-execution ()
  "Real queries stay asynchronous, bounded and represented by executions."
  (chat-test-with-temp-dir
   (chat-tool-vcs-test--repository temp-dir)
   (with-temp-file (expand-file-name "new file.txt" temp-dir) (insert "new\n"))
   (with-temp-file (expand-file-name "base.txt" temp-dir) (insert "changed\n"))
   (let* ((chat-execution-directory
           (expand-file-name "executions/" chat-state-dir))
          (chat-execution--records (make-hash-table :test 'equal))
          (chat-execution--backends (make-hash-table :test 'eq))
          (chat-execution--network-authorizations (make-hash-table :test 'equal))
          (session (make-chat-session :id "vcs-execution"))
          (chat-tool-caller-current-session session)
          (chat-tool-caller-current-state-session session)
          (chat-files-allowed-directories (list temp-dir)))
     (chat-session-set-working-directory session temp-dir)
     (chat-execution-initialize)
     (condition-case nil
         (chat-execution-backend-for-policy 'inspect)
       (chat-execution-capability-unavailable
        (ert-skip "No measured inspect backend is available")))
     (let* ((status-pair
             (chat-tool-vcs-test--await
              (chat-tool-vcs--query-plan '(("operation" . "status")))))
            (status (car status-pair))
            (handle (cdr status-pair)))
       (should
        (member "new file.txt"
                (mapcar
                 (lambda (entry) (alist-get 'path entry))
                 (alist-get 'entries (alist-get 'data status)))))
       (should (chat-execution-record-p (plist-get handle :record)))
       (should-not (chat-execution-live-p (plist-get handle :record))))
     (let* ((history-pair
             (chat-tool-vcs-test--await
              (chat-tool-vcs--query-plan
               '(("operation" . "history") ("limit" . 1)))))
            (history (car history-pair)))
       (should (= 1 (length (alist-get 'data history))))
       (should (equal "base"
                      (alist-get 'subject (car (alist-get 'data history))))))
     (let* ((diff-pair
             (chat-tool-vcs-test--await
              (chat-tool-vcs--query-plan
               '(("operation" . "diff") ("paths" . ["base.txt"])))))
            (diff (car diff-pair)))
       (should (string-match-p "base.txt"
                               (alist-get 'text (alist-get 'data diff)))))
     (let* ((refs-pair
             (chat-tool-vcs-test--await
              (chat-tool-vcs--query-plan
               '(("operation" . "refs") ("limit" . 5)))))
            (refs (car refs-pair)))
       (should (seq-some
                (lambda (entry) (equal "branch" (alist-get 'kind entry)))
                (alist-get 'data refs))))
     (chat-tool-vcs-test--git
      temp-dir "remote" "add" "origin"
      "https://user:secret@example.invalid/repo.git?token=x")
     (let* ((remote-pair
             (chat-tool-vcs-test--await
              (chat-tool-vcs--remote-plan
               '(("operation" . "inspect")))))
            (remote (car remote-pair))
            (printed (prin1-to-string remote)))
       (should (equal "origin"
                      (alist-get 'name (car (alist-get 'data remote)))))
       (should-not (string-match-p "secret\\|token=x" printed))))))

(ert-deftest chat-tool-vcs-runs-inspection-inside-a-linked-worktree ()
  "Restricted Git reads include exact linked-worktree metadata directories."
  (chat-test-with-temp-dir
   (chat-tool-vcs-test--repository temp-dir)
   (let ((worktree (expand-file-name "linked" temp-dir)))
     (chat-tool-vcs-test--git
      temp-dir "worktree" "add" "-q" "-b" "linked-test" worktree "HEAD")
     (let* ((chat-execution-directory
             (expand-file-name "executions/" chat-state-dir))
            (chat-execution--records (make-hash-table :test 'equal))
            (chat-execution--backends (make-hash-table :test 'eq))
            (chat-execution--network-authorizations
             (make-hash-table :test 'equal))
            (session (make-chat-session :id "vcs-linked-worktree"))
            (chat-tool-caller-current-session session)
            (chat-tool-caller-current-state-session session)
            (chat-files-allowed-directories (list temp-dir)))
       (chat-session-set-working-directory session worktree)
       (let* ((plan (chat-tool-vcs--query-plan '(("operation" . "status"))))
              (metadata-roots (alist-get 'gitMetadataRoots plan)))
         (should (= 2 (length metadata-roots)))
         (should (seq-every-p #'file-directory-p metadata-roots))
         (chat-execution-initialize)
         (condition-case nil
             (chat-execution-backend-for-policy 'inspect)
           (chat-execution-capability-unavailable
            (ert-skip "No measured inspect backend is available")))
         (let* ((pair (chat-tool-vcs-test--await plan))
                (result (car pair))
                (request (chat-execution-record-request
                          (plist-get (cdr pair) :record))))
           (should (string-prefix-p
                    "linked-test"
                    (alist-get 'branch (alist-get 'data result))))
           (should (equal (cons (file-name-as-directory
                                 (file-truename worktree))
                                metadata-roots)
                          (chat-execution-request-read-roots request)))))))))

(ert-deftest chat-tool-vcs-reports-failure-after-asynchronous-stderr-closes ()
  "Command and stderr completion converge without a synchronous drain loop."
  (chat-test-with-temp-dir
   (chat-tool-vcs-test--repository temp-dir)
   (let* ((chat-execution-directory
           (expand-file-name "executions/" chat-state-dir))
          (chat-execution--records (make-hash-table :test 'equal))
          (chat-execution--backends (make-hash-table :test 'eq))
          (chat-execution--network-authorizations (make-hash-table :test 'equal))
          (session (make-chat-session :id "vcs-failure"))
          (chat-tool-caller-current-session session)
          (chat-tool-caller-current-state-session session)
          (chat-files-allowed-directories (list temp-dir))
          failure successes)
     (chat-session-set-working-directory session temp-dir)
     (chat-execution-initialize)
     (condition-case nil
         (chat-execution-backend-for-policy 'inspect)
       (chat-execution-capability-unavailable
        (ert-skip "No measured inspect backend is available")))
     (chat-tool-vcs--run-async
      (list (chat-tool-vcs--query-plan
             '(("operation" . "history")
               ("revision" . "missing-revision"))))
      (lambda (_value) (cl-incf successes))
      (lambda (message) (setq failure message)))
     (let ((deadline (+ (float-time) 5)))
       (while (and (not failure) (< (float-time) deadline))
         (accept-process-output nil 0.05)))
     (should-not successes)
     (should (string-match-p "vcs.query.history failed" failure))
     (should (string-match-p "missing-revision" failure)))))

(provide 'test-chat-tool-vcs)
;;; test-chat-tool-vcs.el ends here
