;;; test-che-tool-vcs.el --- Typed VCS tool tests -*- lexical-binding: t; -*-

(require 'ert)
(require 'test-helper)
(require 'che-tool-vcs)
(require 'che-capability-packs)

(defun che-tool-vcs-test--git (root &rest args)
  "Run Git ARGS in ROOT or signal a test failure."
  (let ((default-directory (file-name-as-directory root))
        (process-environment
         (cons "GIT_CONFIG_GLOBAL=/dev/null"
               (cons "GIT_CONFIG_SYSTEM=/dev/null" process-environment))))
    (unless (zerop (apply #'process-file "git" nil nil nil args))
      (ert-fail (format "git failed: %S" args)))))

(defun che-tool-vcs-test--repository (root)
  "Create a minimal repository under ROOT."
  (che-tool-vcs-test--git root "init" "-q")
  (che-tool-vcs-test--git root "config" "user.name" "Chat Test")
  (che-tool-vcs-test--git root "config" "user.email" "chat@example.invalid")
  (che-tool-vcs-test--git root "config" "commit.gpgsign" "false")
  (with-temp-file (expand-file-name "base.txt" root) (insert "base\n"))
  (che-tool-vcs-test--git root "add" "base.txt")
  (che-tool-vcs-test--git root "commit" "-qm" "base"))

(defun che-tool-vcs-test--await (plan)
  "Run normalized PLAN and return (RESULT . HANDLE)."
  (let (result failure handle)
    (setq handle
          (che-tool-vcs--run-async
           (list plan)
           (lambda (value) (setq result value))
           (lambda (message) (setq failure message))))
    (let ((deadline (+ (float-time) 5)))
      (while (and (not result) (not failure) (< (float-time) deadline))
        (accept-process-output nil 0.05)))
    (when failure (ert-fail failure))
    (unless result (ert-fail "Timed out waiting for typed VCS result"))
    (cons result handle)))

(ert-deftest che-tool-vcs-registers-closed-tools-without-legacy-status ()
  "The capability surface uses typed VCS tools only."
  (should (che-tool-forge-get 'vcs_query))
  (should (che-tool-forge-get 'vcs_remote))
  (should-not (che-tool-forge-get 'programming_git_status))
  (should (memq 'vcs_query che-capability-programming-base-tools))
  (should (memq 'vcs_remote che-capability-programming-workspace-tools))
  (should-not (memq 'programming_git_status che-capability-programming-tools)))

(ert-deftest che-tool-vcs-normalizes-query-and-rejects-option-injection ()
  "Prepared queries freeze root, operation, paths and a digest."
  (che-test-with-temp-dir
   (che-tool-vcs-test--repository temp-dir)
   (let* ((session (make-che-session :id "vcs-plan"))
          (che-tool-caller-current-session session)
          (che-tool-caller-current-state-session session)
          (che-files-allowed-directories (list temp-dir)))
     (che-session-set-working-directory session temp-dir)
     (let* ((tool (che-tool-forge-get 'vcs_query))
            (prepared
             (che-tool-vcs--prepare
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
                      (che-forged-tool-effects (plist-get prepared :tool)))))
     (should-error
      (che-tool-vcs--query-plan
       '(("operation" . "history") ("revision" . "--all"))))
     (should-error
      (che-tool-vcs--query-plan
       '(("operation" . "status") ("paths" . ["base.txt"]))))
     (should-error
      (che-tool-vcs--query-plan
       '(("operation" . "status") ("unknown" . "value")))))))

(ert-deftest che-tool-vcs-normalizes-remote-refs-as-outbound-read-only ()
  "A remote query accepts a configured name, never a URL or option."
  (che-test-with-temp-dir
   (che-tool-vcs-test--repository temp-dir)
   (che-tool-vcs-test--git temp-dir "remote" "add" "origin"
                            "https://example.invalid/repo.git")
   (let* ((session (make-che-session :id "vcs-remote-plan"))
          (che-tool-caller-current-session session)
          (che-tool-caller-current-state-session session)
          (che-files-allowed-directories (list temp-dir))
          (_working-directory
           (che-session-set-working-directory session temp-dir))
          (prepared
           (che-tool-vcs--prepare
            (che-tool-forge-get 'vcs_remote)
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
                    (che-forged-tool-effects (plist-get prepared :tool))))
     (should (equal "origin" (car (last (che-tool-vcs--command plan)))))
     (should (= 64 (length (alist-get 'remoteTargetDigest plan))))
     (should-error
      (che-tool-vcs--remote-plan
       '(("operation" . "refs")
         ("remote" . "https://example.invalid/repo.git"))))
     (should-error
      (che-tool-vcs--remote-plan
       '(("operation" . "refs") ("remote" . "--upload-pack=x"))))
     (should-error
      (che-tool-vcs--remote-plan
       '(("operation" . "refs") ("remote" . "missing"))))
     (should-error
      (che-tool-vcs--remote-plan '(("operation" . "refs")))))))

(ert-deftest che-tool-vcs-exact-remote-ref-grammar-and-seal ()
  (dolist (ref '("refs/heads/feature/nested" "refs/tags/v1.2"))
    (should (equal ref (che-tool-vcs--full-remote-ref ref))))
  (dolist (ref '("main" "refs/heads/*" "--heads" "refs/heads/x..y"
                 "refs/heads//x" "refs/heads/.x" "refs/tags/x.lock" "refs/heads/x/"))
    (should-error (che-tool-vcs--full-remote-ref ref)))
  (che-test-with-temp-dir
   (che-tool-vcs-test--repository temp-dir)
   (che-tool-vcs-test--git temp-dir "remote" "add" "origin" "https://example.invalid/repo.git")
   (let* ((session (make-che-session :id "remote-selector"))
          (che-tool-caller-current-session session)
          (che-tool-caller-current-state-session session)
          (che-files-allowed-directories (list temp-dir)))
     (che-session-set-working-directory session temp-dir)
     (let* ((args '(("operation" . "refs") ("remote" . "origin") ("ref" . "refs/heads/target")))
            (plan (che-tool-vcs--remote-plan args))
            (tool (che-tool-forge-get 'vcs_remote)))
       (should (equal '("origin" "refs/heads/target") (last (che-tool-vcs--command plan) 2)))
       (should (equal plan (che-tool-vcs--validate-prepared-plan tool plan)))
       (let ((changed (copy-tree plan)))
         (setcdr (assq 'ref changed) "refs/heads/other")
         (should-error (che-tool-vcs--validate-prepared-plan tool changed)))
       (should-error (che-tool-vcs--remote-plan '(("operation" . "inspect") ("ref" . "refs/heads/target"))))))))

(ert-deftest che-tool-vcs-exact-remote-ref-filters-before-limit ()
  (let* ((ref "refs/heads/target")
         (text (concat (make-string 40 ?a) "\trefs/heads/aaa\n"
                       (make-string 40 ?b) "\trefs/heads/refs/heads/target\n"
                       (make-string 40 ?c) "\t" ref "\n"))
         (result (che-tool-vcs--remote-refs-result text 1 ref)))
    (should (= 1 (alist-get 'returned result)))
    (should (= 0 (alist-get 'omitted result)))
    (should (equal (make-string 40 ?c) (alist-get 'object (car (alist-get 'refs result)))))
    (should (= 0 (alist-get 'returned (che-tool-vcs--remote-refs-result text 1 "refs/heads/missing"))))))

(ert-deftest che-tool-vcs-refuses-a-remote-target-that-changed-after-approval ()
  "Execution cannot reinterpret an approved remote name as a new target."
  (che-test-with-temp-dir
   (che-tool-vcs-test--repository temp-dir)
   (che-tool-vcs-test--git temp-dir "remote" "add" "origin"
                            "https://first.example/repo.git")
   (let* ((session (make-che-session :id "vcs-remote-drift"))
          (che-tool-caller-current-session session)
          (che-tool-caller-current-state-session session)
          (che-files-allowed-directories (list temp-dir)))
     (che-session-set-working-directory session temp-dir)
     (let ((plan (che-tool-vcs--remote-plan
                  '(("operation" . "refs") ("remote" . "origin")))))
       (che-tool-vcs-test--git temp-dir "remote" "set-url" "origin"
                                "https://second.example/repo.git")
       (should-error (che-tool-vcs--execution-request plan nil)
                     :type 'che-execution-invalid-request)))))

(ert-deftest che-tool-vcs-revalidates-hidden-normalized-plans ()
  "A model cannot use the internal prepared argument to escape the boundary."
  (che-test-with-temp-dir
   (che-tool-vcs-test--repository temp-dir)
   (let* ((session (make-che-session :id "vcs-hidden-plan"))
          (che-tool-caller-current-session session)
          (che-tool-caller-current-state-session session)
          (che-files-allowed-directories (list temp-dir))
          (tool (che-tool-forge-get 'vcs_query))
          (valid (che-tool-vcs--query-plan
                  `(("operation" . "status") ("directory" . ,temp-dir))))
          (forged (copy-tree valid)))
     (che-session-set-working-directory session temp-dir)
     (setcdr (assq 'repositoryRoot forged) "/")
     (should-error
      (che-tool-vcs--plan
       tool `(:name "vcs_query"
              :arguments (("__normalized_plan" . ,forged)))))
     (should (equal valid
                    (che-tool-vcs--plan
                     tool `(:name "vcs_query"
                            :arguments (("__normalized_plan" . ,valid)))))))))

(ert-deftest che-tool-vcs-binds-default-root-to-durable-state-session ()
  "VCS planning ignores an ephemeral execution projection's directory."
  (che-test-with-temp-dir
   (let ((state-root (expand-file-name "state" temp-dir))
         (execution-root (expand-file-name "execution" temp-dir)))
     (make-directory state-root)
     (make-directory execution-root)
     (che-tool-vcs-test--repository state-root)
     (che-tool-vcs-test--repository execution-root)
     (let ((state (make-che-session :id "vcs-state"))
           (execution (make-che-session :id "vcs-execution")))
       (che-session-set-working-directory state state-root)
       (che-session-set-working-directory execution execution-root)
       (let ((che-tool-caller-current-session execution)
             (che-tool-caller-current-state-session state)
             (che-files-allowed-directories (list temp-dir)))
         (should
          (equal (file-name-as-directory (file-truename state-root))
                 (alist-get
                  'repositoryRoot
                  (che-tool-vcs--query-plan
                   '(("operation" . "status")))))))))))

(ert-deftest che-tool-vcs-parses-status-history-and-refs ()
  "Structured parsers preserve domain fields instead of returning prose."
  (let ((status (che-tool-vcs--status-result
                 "## main...origin/main\0 M tracked file\0?? new file\0")))
    (should (equal "main...origin/main" (alist-get 'branch status)))
    (should (eq :json-false (alist-get 'clean status)))
    (should (equal '("tracked file" "new file")
                   (mapcar (lambda (entry) (alist-get 'path entry))
                           (alist-get 'entries status)))))
  (let ((history
         (che-tool-vcs--history-result
          "abc\0parent\0Author\02026-01-01T00:00:00Z\0subject\0\0")))
    (should (equal "abc" (alist-get 'commit (car history))))
    (should (equal '("parent") (alist-get 'parents (car history)))))
  (let ((refs
         (che-tool-vcs--refs-result
          "refs/heads/main\tabc\tcommit\torigin/main\n")))
    (should (equal "branch" (alist-get 'kind (car refs))))
    (should (equal "origin/main" (alist-get 'upstream (car refs)))))
  (let ((remote
         (che-tool-vcs--remote-refs-result
          "abc\trefs/heads/main\ndef\trefs/tags/v1\n" 1)))
    (should (= 1 (alist-get 'returned remote)))
    (should (= 1 (alist-get 'omitted remote)))
    (should (equal "refs/heads/main"
                   (alist-get 'name (car (alist-get 'refs remote)))))))

(ert-deftest che-tool-vcs-remote-metadata-redacts-secrets-and-local-paths ()
  "Remote inspection exposes identity metadata without raw sensitive targets."
  (let* ((result
          (che-tool-vcs--remote-result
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

(ert-deftest che-tool-vcs-remote-results-isolate-successive-repositories ()
  "Parsing another repository cannot mutate retained remote metadata."
  (let* ((first (che-tool-vcs--remote-result
                 "origin\thttps://example.invalid/first.git (fetch)\norigin\thttps://example.invalid/first.git (push)\n"))
         (retained (copy-tree first))
         (second (che-tool-vcs--remote-result
                  "origin\thttps://example.invalid/second.git (fetch)\norigin\thttps://example.invalid/second.git (push)\n")))
    (should (equal retained first))
    (dolist (kind '(fetchTargets pushTargets))
      (should (= 1 (length (alist-get kind (car second)))))
    (should (equal "second.git"
                   (file-name-nondirectory
                    (alist-get 'path
                               (car (alist-get 'fetchTargets (car second))))))))))

(ert-deftest che-tool-vcs-remote-results-isolate-names-and-returned-mutations ()
  "Remote names and separately returned results have independent cells."
  (let* ((result (che-tool-vcs--remote-result
                  "alpha\thttps://example.invalid/alpha.git (fetch)\nbeta\thttps://example.invalid/beta.git (push)\n"))
         (alpha (car result)) (beta (cadr result)))
    (should-not (alist-get 'pushTargets alpha))
    (should-not (alist-get 'fetchTargets beta))
    (should-not (eq (assq 'fetchTargets alpha) (assq 'fetchTargets beta)))
    (setcdr (assq 'fetchTargets alpha) '(corrupted))
    (let ((fresh (che-tool-vcs--remote-result
                  "alpha\thttps://example.invalid/fresh.git (push)\n")))
      (should-not (alist-get 'fetchTargets (car fresh)))
      (should (= 1 (length (alist-get 'pushTargets (car fresh))))))))

(ert-deftest che-tool-vcs-refuses-partial-structured-output ()
  "Only free-form diffs may return a bounded partial result."
  (let ((status '((action . "status") (operation . "vcs.query.status")
                  (repositoryRoot . "/tmp/") (digest . "digest")))
        (diff '((action . "diff") (operation . "vcs.query.diff")
                (repositoryRoot . "/tmp/") (digest . "digest"))))
    (should-error (che-tool-vcs--parse-result status "## main\0" t))
    (should (eq t (alist-get 'truncated
                             (alist-get 'data
                                        (che-tool-vcs--parse-result
                                         diff "partial" t)))))))

(ert-deftest che-tool-vcs-preparation-exposes-exact-read-resource ()
  "Scheduler identity is the normalized repository, never a broad write lock."
  (che-test-with-temp-dir
   (che-tool-vcs-test--repository temp-dir)
   (let* ((session (make-che-session :id "vcs-resource"))
          (che-tool-caller-current-session session)
          (che-tool-caller-current-state-session session)
          (che-files-allowed-directories (list temp-dir))
          (call '(:id "remote" :name "vcs_remote"
                  :arguments (("operation" . "inspect")))))
     (che-session-set-working-directory session temp-dir)
     (let* ((prepared
             (che-tool-vcs--prepare (che-tool-forge-get 'vcs_remote) call))
            (prepared-call (plist-get prepared :call))
            (plan (cdr (assoc "__normalized_plan"
                              (plist-get prepared-call :arguments))))
            (resources (che-tool-vcs--resources prepared-call)))
       (should (equal "vcs.remote.inspect" (alist-get 'operation plan)))
       (should (eq :json-false (alist-get 'network plan)))
       (should (equal 'read (plist-get (car resources) :mode)))
       (should (string-prefix-p "repository:"
                                (plist-get (car resources) :resource)))))))

(ert-deftest che-tool-vcs-remote-refs-use-one-outer-approval-receipt ()
  "The full caller authorizes once, then performs a bounded remote ref query."
  (skip-unless (eq system-type 'darwin))
  (che-test-with-temp-dir
   (che-tool-vcs-test--repository temp-dir)
   (let ((remote-root (expand-file-name "remote.git" temp-dir)))
     (make-directory remote-root)
     (che-tool-vcs-test--git remote-root "init" "--bare" "-q")
     (che-tool-vcs-test--git temp-dir "remote" "add" "origin" remote-root)
     (che-tool-vcs-test--git temp-dir "push" "-q" "origin"
                               "HEAD:refs/heads/main" "HEAD:refs/heads/aaa"))
   (let* ((che-execution-directory
           (expand-file-name "executions/" che-state-dir))
          (che-execution--records (make-hash-table :test 'equal))
          (che-execution--backends (make-hash-table :test 'eq))
          (che-execution--network-authorizations (make-hash-table :test 'equal))
          (che-authorization--receipts (make-hash-table :test 'equal))
          (che-approval-mode 'dangerous)
          (che-approval-guard-shadow nil)
          (session (make-che-session :id "vcs-remote-execution"))
          result failure)
     (che-session-set-root-directory session temp-dir)
     (che-session-set-working-directory session temp-dir)
     (che-execution-initialize)
     (condition-case nil
         (che-execution-backend-for-policy 'network-inspect)
       (che-execution-capability-unavailable
        (ert-skip "No measured network-inspect backend is available")))
     (che-tool-caller-execute-async
      '(:id "remote-ref-call" :name "vcs_remote"
        :arguments (("operation" . "refs")
                    ("remote" . "origin")
                    ("ref" . "refs/heads/main")
                    ("limit" . 1)))
      session nil
      (lambda (value) (setq result value))
      (lambda (message) (setq failure message)))
     (let ((deadline (+ (float-time) 5)))
       (while (and (not result) (not failure) (< (float-time) deadline))
         (accept-process-output nil 0.05)))
     (when failure (ert-fail failure))
     (unless result (ert-fail "Timed out waiting for remote refs"))
     (let* ((parsed (che-mdp-parse result))
            (data (che-tool-vcs--argument parsed "data"))
            (refs (che-tool-vcs--argument data "refs")))
       (should (equal "vcs.remote.refs"
                      (che-tool-vcs--argument parsed "operation")))
       (should (equal "origin" (che-tool-vcs--argument parsed "remote")))
       (should (= 1 (length refs)))
       (should (equal "refs/heads/main"
                      (che-tool-vcs--argument (car refs) "name"))))
     (should (zerop (hash-table-count che-authorization--receipts)))
     (should (zerop (hash-table-count
                     che-execution--network-authorizations))))))

(ert-deftest che-tool-vcs-runs-closed-grammar-through-durable-inspect-execution ()
  "Real queries stay asynchronous, bounded and represented by executions."
  (che-test-with-temp-dir
   (che-tool-vcs-test--repository temp-dir)
   (with-temp-file (expand-file-name "new file.txt" temp-dir) (insert "new\n"))
   (with-temp-file (expand-file-name "base.txt" temp-dir) (insert "changed\n"))
   (let* ((che-execution-directory
           (expand-file-name "executions/" che-state-dir))
          (che-execution--records (make-hash-table :test 'equal))
          (che-execution--backends (make-hash-table :test 'eq))
          (che-execution--network-authorizations (make-hash-table :test 'equal))
          (session (make-che-session :id "vcs-execution"))
          (che-tool-caller-current-session session)
          (che-tool-caller-current-state-session session)
          (che-files-allowed-directories (list temp-dir)))
     (che-session-set-working-directory session temp-dir)
     (che-execution-initialize)
     (condition-case nil
         (che-execution-backend-for-policy 'inspect)
       (che-execution-capability-unavailable
        (ert-skip "No measured inspect backend is available")))
     (let* ((status-pair
             (che-tool-vcs-test--await
              (che-tool-vcs--query-plan '(("operation" . "status")))))
            (status (car status-pair))
            (handle (cdr status-pair)))
       (should
        (member "new file.txt"
                (mapcar
                 (lambda (entry) (alist-get 'path entry))
                 (alist-get 'entries (alist-get 'data status)))))
       (should (che-execution-record-p (plist-get handle :record)))
       (should-not (che-execution-live-p (plist-get handle :record))))
     (let* ((history-pair
             (che-tool-vcs-test--await
              (che-tool-vcs--query-plan
               '(("operation" . "history") ("limit" . 1)))))
            (history (car history-pair)))
       (should (= 1 (length (alist-get 'data history))))
       (should (equal "base"
                      (alist-get 'subject (car (alist-get 'data history))))))
     (let* ((diff-pair
             (che-tool-vcs-test--await
              (che-tool-vcs--query-plan
               '(("operation" . "diff") ("paths" . ["base.txt"])))))
            (diff (car diff-pair)))
       (should (string-match-p "base.txt"
                               (alist-get 'text (alist-get 'data diff)))))
     (let* ((refs-pair
             (che-tool-vcs-test--await
              (che-tool-vcs--query-plan
               '(("operation" . "refs") ("limit" . 5)))))
            (refs (car refs-pair)))
       (should (seq-some
                (lambda (entry) (equal "branch" (alist-get 'kind entry)))
                (alist-get 'data refs))))
     (che-tool-vcs-test--git
      temp-dir "remote" "add" "origin"
      "https://user:secret@example.invalid/repo.git?token=x")
     (let* ((remote-pair
             (che-tool-vcs-test--await
              (che-tool-vcs--remote-plan
               '(("operation" . "inspect")))))
            (remote (car remote-pair))
            (printed (prin1-to-string remote)))
       (should (equal "origin"
                      (alist-get 'name (car (alist-get 'data remote)))))
       (should-not (string-match-p "secret\\|token=x" printed))))))

(ert-deftest che-tool-vcs-runs-inspection-inside-a-linked-worktree ()
  "Restricted Git reads include exact linked-worktree metadata directories."
  (che-test-with-temp-dir
   (che-tool-vcs-test--repository temp-dir)
   (let ((worktree (expand-file-name "linked" temp-dir)))
     (che-tool-vcs-test--git
      temp-dir "worktree" "add" "-q" "-b" "linked-test" worktree "HEAD")
     (let* ((che-execution-directory
             (expand-file-name "executions/" che-state-dir))
            (che-execution--records (make-hash-table :test 'equal))
            (che-execution--backends (make-hash-table :test 'eq))
            (che-execution--network-authorizations
             (make-hash-table :test 'equal))
            (session (make-che-session :id "vcs-linked-worktree"))
            (che-tool-caller-current-session session)
            (che-tool-caller-current-state-session session)
            (che-files-allowed-directories (list temp-dir)))
       (che-session-set-working-directory session worktree)
       (let* ((plan (che-tool-vcs--query-plan '(("operation" . "status"))))
              (metadata-roots (alist-get 'gitMetadataRoots plan)))
         (should (= 2 (length metadata-roots)))
         (should (seq-every-p #'file-directory-p metadata-roots))
         (che-execution-initialize)
         (condition-case nil
             (che-execution-backend-for-policy 'inspect)
           (che-execution-capability-unavailable
            (ert-skip "No measured inspect backend is available")))
         (let* ((pair (che-tool-vcs-test--await plan))
                (result (car pair))
                (request (che-execution-record-request
                          (plist-get (cdr pair) :record))))
           (should (string-prefix-p
                    "linked-test"
                    (alist-get 'branch (alist-get 'data result))))
           (should (equal (cons (file-name-as-directory
                                 (file-truename worktree))
                                metadata-roots)
                          (che-execution-request-read-roots request)))))))))

(ert-deftest che-tool-vcs-reports-failure-after-asynchronous-stderr-closes ()
  "Command and stderr completion converge without a synchronous drain loop."
  (che-test-with-temp-dir
   (che-tool-vcs-test--repository temp-dir)
   (let* ((che-execution-directory
           (expand-file-name "executions/" che-state-dir))
          (che-execution--records (make-hash-table :test 'equal))
          (che-execution--backends (make-hash-table :test 'eq))
          (che-execution--network-authorizations (make-hash-table :test 'equal))
          (session (make-che-session :id "vcs-failure"))
          (che-tool-caller-current-session session)
          (che-tool-caller-current-state-session session)
          (che-files-allowed-directories (list temp-dir))
          failure successes)
     (che-session-set-working-directory session temp-dir)
     (che-execution-initialize)
     (condition-case nil
         (che-execution-backend-for-policy 'inspect)
       (che-execution-capability-unavailable
        (ert-skip "No measured inspect backend is available")))
     (che-tool-vcs--run-async
      (list (che-tool-vcs--query-plan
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

(provide 'test-che-tool-vcs)
;;; test-che-tool-vcs.el ends here


(ert-deftest che-tool-vcs-authenticated-refs-require-dangerous-consent ()
  "Only dangerous remote consent exposes the existing SSH socket to host execution."
  (che-test-with-temp-dir
   (che-tool-vcs-test--repository temp-dir)
   (che-tool-vcs-test--git temp-dir "remote" "add" "origin" "git@example.invalid:sample/repo.git")
   (let* ((session (make-che-session :id "remote-authentication"))
          (che-tool-caller-current-session session)
          (che-tool-caller-current-state-session session)
          (che-files-allowed-directories (list temp-dir))
          (process-environment (append '("SSH_AUTH_SOCK=/tmp/test-agent.sock"
                                         "GH_TOKEN=must-not-copy"
                                         "PRIVATE_PASSWORD=must-not-copy")
                                       process-environment)))
     (che-session-set-working-directory session temp-dir)
     (let ((plan (che-tool-vcs--remote-plan
                  '(("operation" . "refs") ("remote" . "origin")))))
       (cl-letf (((symbol-function 'che-execution-backend-for-policy)
                  (lambda (policy) (if (eq policy 'local) 'local 'darwin))))
         (dolist (consent '(dangerous human guard rule authorization))
           (let* ((receipt (che-authorization-receipt-create :consent consent))
                  (request (che-tool-vcs--execution-request plan receipt))
                  (environment (che-execution-request-environment request)))
             (should (eq (che-execution-request-policy request)
                         (if (eq consent 'dangerous) 'local 'network-inspect)))
             (should (eq (che-execution-request-backend request)
                         (if (eq consent 'dangerous) 'local 'darwin)))
             (should (eq (and (member "SSH_AUTH_SOCK=/tmp/test-agent.sock" environment) t)
                         (eq consent 'dangerous)))
             (should-not (seq-some (lambda (entry) (string-match-p "must-not-copy" entry))
                                  environment))
             (should (che-execution-request-network request))
             (should (equal 'read-only (che-execution-request-idempotency request)))
             (should (member "core.sshCommand=ssh -oBatchMode=yes -oStrictHostKeyChecking=yes -oUpdateHostKeys=no"
                             (che-execution-request-command request)))))
         (should-error (che-tool-vcs--execution-request plan nil)
                       :type 'che-execution-network-authorization-required)
         (let* ((local (che-tool-vcs--query-plan '(("operation" . "status"))))
                (request (che-tool-vcs--execution-request
                          local (che-authorization-receipt-create :consent 'dangerous))))
           (should (eq 'inspect (che-execution-request-policy request)))
           (should-not (member "SSH_AUTH_SOCK=/tmp/test-agent.sock"
                               (che-execution-request-environment request)))))))))
