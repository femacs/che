;;; test-che-tool-vcs-pull-request.el --- Closed hosted delivery -*- lexical-binding: t; -*-

(require 'ert)
(require 'test-helper)
(require 'che-tool-pr)
(require 'che-tool-pr-state)

(defun che-pr-test--call (head)
  "Return one closed creation call at HEAD."
  (list :id "native-pr-call" :name "pr_publish"
        :arguments (copy-tree `(("workspaceId" . "native-publish-workspace") ("expectedHead" . ,head)
                     ("remote" . "origin") ("branch" . "feat/fixture") ("base" . "main")
                     ("title" . "Literal PR") ("body" . "Two lines\nwith `literal` $(content)")
                     ("draft" . t)))))

(defun che-pr-test--host (source directory &optional script)
  "Configure a canonical observed host and fake CLI in DIRECTORY for SOURCE."
  (che-publish-test--git source "config" "remote.origin.pushurl" "git@github.com:fixture/project.git")
  (let ((path (expand-file-name "gh" directory)))
    (with-temp-file path
      (insert (concat "#!" (executable-find "sh") "\n") (or script "printf '%s\\n' 'https://github.com/fixture/project/pull/12'\n")))
    (set-file-modes path #o700)
    (setenv "PATH" (concat directory ":" (getenv "PATH")))))

(ert-deftest che-tool-pr-canonical-repository-refuses-credentials-and-multiple-remotes ()
  (dolist (url '("git@github.com:fixture/project.git\n" "https://github.com/fixture/project.git"))
    (should (equal "fixture/project" (che-tool-pr--repository url))))
  (dolist (url '("https://token@github.com/fixture/project.git" "https://github.com/fixture/project?token=x"
                 "https://github.com/fixture/project#x" "git@other.invalid:fixture/project.git"
                 "fixture/remote" "git@github.com:fixture/project.git\nhttps://github.com/other/project"
                 "https://github.com/fixture/.." "https://github.com/fixture/.git"))
    (should-error (che-tool-pr--repository url))))

(ert-deftest che-tool-pr-closed-fields-and-frozen-identity ()
  (che-publish-test--fixture
    (let ((call (che-pr-test--call seed)))
      (should (equal "pr.create" (alist-get 'operation (che-tool-pr--plan call))))
      (dolist (field '(("force" . t) ("title" . "duplicate") ("reviewer" . "anyone")))
        (should-error (che-tool-pr--plan
                       (plist-put (copy-tree call) :arguments
                                  (append (plist-get call :arguments) (list field))))))
      (dolist (value '(nil "true" 1))
        (let ((bad (copy-tree call)))
          (setcdr (assoc "draft" (plist-get bad :arguments)) value)
          (should-error (che-tool-pr--plan bad))))
      (let ((che-tool-caller-current-state-session (make-che-session :id "foreign")))
        (should-error (che-tool-pr--plan call))))))

(ert-deftest che-tool-pr-native-create-submitted-is-not-head-verification ()
  (skip-unless (eq system-type 'darwin))
  (che-publish-test--fixture
    (let ((process-environment (copy-sequence process-environment))
          (exec-path (cons temp-dir exec-path)))
      (che-pr-test--host source temp-dir)
      (let* ((result (che-publish-test--execute (che-pr-test--call seed) session))
             (ids (alist-get 'executionIds result))
             (request (che-execution-record-request (che-execution-get (car (last ids))))))
        (should (equal "submitted" (alist-get 'status result)))
        (should (equal "https://github.com/fixture/project/pull/12" (alist-get 'url result)))
        (should-not (eq t (alist-get 'remoteHeadVerified result)))
        (should (equal '("gh" "pr" "create" "--repo" "fixture/project" "--head" "feat/fixture"
                         "--base" "main" "--title" "Literal PR" "--body"
                         "Two lines\nwith `literal` $(content)" "--draft")
                       (che-execution-request-command request)))
        (should (eq 'non-idempotent (che-execution-request-idempotency request)))
        (should (che-execution-request-network request))
        (should (zerop (hash-table-count che-authorization--receipts)))
        (should (zerop (hash-table-count che-execution--network-authorizations)))
        (should (equal seed (che-publish-test--git source "rev-parse" "HEAD")))))))

(ert-deftest che-tool-pr-remote-drift-refuses-before-effect ()
  (skip-unless (eq system-type 'darwin))
  (che-publish-test--fixture
    (let ((process-environment (copy-sequence process-environment))
          (exec-path (cons temp-dir exec-path)))
      (che-pr-test--host source temp-dir)
      (let* ((che-publish-test-before-approval
              (lambda () (che-publish-test--git source "config" "remote.origin.pushurl"
                                               "git@github.com:fixture/changed.git")))
             (result (che-publish-test--execute (che-pr-test--call seed) session)))
        (should (equal "refused" (alist-get 'status result)))
        (should-not (alist-get 'url result))
        (should-not (seq-some
                     (lambda (id) (equal "gh" (car (che-execution-request-command
                                                     (che-execution-record-request (che-execution-get id))))))
                     (alist-get 'executionIds result)))
        (should (zerop (hash-table-count che-execution--network-authorizations)))))))

(ert-deftest che-tool-pr-base-and-host-refuse-before-approval ()
  (che-publish-test--fixture
    (let* ((call (che-pr-test--call seed))
           (tool (che-tool-forge-get 'pr_publish)) result failure handle)
      (che-publish-test--git source "config" "remote.origin.pushurl" "https://github.com/fixture/project")
      (setcdr (assoc "base" (plist-get call :arguments)) "wrong")
      (setq handle (che-tool-pr--prepare-async
                    tool call (lambda (value) (setq result value)) (lambda (value) (setq failure value))))
      (unwind-protect
          (let ((deadline (+ (float-time) 5)))
            (while (and (not result) (not failure) (< (float-time) deadline)) (accept-process-output nil 0.01))
            (should failure) (should-not result))
        (when handle (che-tool-caller-cancel-handle handle))))))

(ert-deftest che-tool-pr-malformed-success-and-command-failure-remain-unknown ()
  (skip-unless (eq system-type 'darwin))
  (che-publish-test--fixture
    (let ((process-environment (copy-sequence process-environment))
          (exec-path (cons temp-dir exec-path)))
      (dolist (script '("printf '%s\\n' 'https://github.com/foreign/project/pull/12'\n"
                        "printf '%s\\n' 'private diagnostic' >&2\nexit 1\n"))
        (che-pr-test--host source temp-dir script)
        (let ((result (che-publish-test--execute (che-pr-test--call seed) session)))
          (should (equal "unknown" (alist-get 'status result)))
          (should-not (alist-get 'url result))
          (should-not (string-match-p "private diagnostic" (json-encode result)))
          (should (= 1 (seq-count
                        (lambda (id) (equal "gh" (car (che-execution-request-command
                                                        (che-execution-record-request (che-execution-get id))))))
                        (alist-get 'executionIds result)))))))))

(ert-deftest che-tool-pr-public-schema-capability-and-prompts ()
  (let ((tool (che-tool-forge-get 'pr_publish)))
    (should (equal '(read write outbound) (che-forged-tool-effects tool)))
    (should (eq 'restricted (che-forged-tool-sensitivity tool)))
    (should (eq 'non-idempotent (che-forged-tool-idempotency tool)))
    (should (equal '("workspaceId" "expectedHead" "remote" "branch" "base" "title" "body" "draft")
                   (mapcar (lambda (parameter) (plist-get parameter :name)) (che-forged-tool-parameters tool))))
    (should (memq 'pr_publish che-capability-programming-workspace-tools))
    (should-not (memq 'pr_publish che-capability-review-tools))
    (dolist (language '(en zh-CN))
      (let ((che-language language) (che-prompt-language 'follow))
        (should (string-match-p "pr_publish" (che-tool-guidance-for-tools '(pr_publish pr_inspect pr_ready pr_merge_inspect pr_merge))))))))

(ert-deftest che-tool-pr-schema-survives-frozen-snapshot ()
  (che-publish-test--fixture
    (let* ((snapshot (che-test-run-capability--capture session 'kimi-code "k3-256k" "pr-schema" 1))
           (restored (che-run-capability-from-alist (che-run-capability-to-alist snapshot)))
           (definition (seq-find
                        (lambda (item) (equal "pr_publish" (alist-get 'name (alist-get 'function item))))
                        (append (che-run-capability-snapshot-tool-definitions restored) nil)))
           (parameters (alist-get 'parameters (alist-get 'function definition))))
      (should definition)
      (should (eq :json-false (alist-get 'additionalProperties parameters)))
      (should (equal "boolean" (alist-get 'type (alist-get 'draft (alist-get 'properties parameters)))))
      (should-not (alist-get '__normalized_plan (alist-get 'properties parameters)))
      (should (equal (che-run-capability-snapshot-id snapshot) (che-run-capability-snapshot-id restored))))))

(ert-deftest che-tool-pr-exact-receipt-refuses-missing-and-foreign-authority ()
  (che-publish-test--fixture
    (che-publish-test--git source "config" "remote.origin.pushurl" "git@github.com:fixture/project.git")
    (let (prepared failure handle)
      (setq handle (che-tool-pr--prepare-async
                    (che-tool-forge-get 'pr_publish) (che-pr-test--call seed)
                    (lambda (value) (setq prepared value)) (lambda (value) (setq failure value))))
      (unwind-protect
          (progn
            (let ((deadline (+ (float-time) 5)))
              (while (and (not prepared) (not failure) (< (float-time) deadline)) (accept-process-output nil 0.01)))
            (should prepared) (should-not failure)
            (let* ((plan (che-tool-vcs--argument (plist-get prepared :arguments) "__normalized_plan"))
                   (proposal (che-approval--authorization-proposal (che-tool-forge-get 'pr_publish) prepared session)))
              (dolist (kind '(missing wrong expired))
                (let* ((che-approval-consent 'human)
                       (che-approval-current-receipt
                        (unless (eq kind 'missing)
                          (che-authorization-issue-receipt
                           (if (eq kind 'wrong) (plist-put (copy-sequence proposal) :command-plan-digest (make-string 64 ?a)) proposal)
                           'human)))
                       (before (hash-table-count che-execution--records)) result)
                  (when (eq kind 'expired)
                    (setf (che-authorization-receipt-expires-at che-approval-current-receipt) 0))
                  (che-tool-pr--run-async (list plan)
                                          (lambda (text) (setq result (json-parse-string text :object-type 'alist))) #'ert-fail)
                  (should (equal "refused" (alist-get 'status result)))
                  (should (= before (hash-table-count che-execution--records)))
                  (should (zerop (hash-table-count che-execution--network-authorizations)))))))
        (when handle (che-tool-caller-cancel-handle handle))))))

(ert-deftest che-tool-pr-native-cancellation-keeps-timers-and-foreign-process ()
  (skip-unless (eq system-type 'darwin))
  (che-publish-test--fixture
    (let* ((process-environment (copy-sequence process-environment))
           (exec-path (cons temp-dir exec-path))
           (pid-file (expand-file-name "cli-child" temp-dir))
           (foreign (make-process :name "pr-foreign" :command '("sleep" "10") :noquery t))
           handle result failure tick timer child record)
      (che-pr-test--host source temp-dir
                         (concat "sleep 10 &\nowned_child=$!\nprintf '%s' \"$owned_child\" > "
                                 (shell-quote-argument pid-file) "\nwait \"$owned_child\"\n"))
      (unwind-protect
          (cl-letf (((symbol-function 'che-approval-authorize-async)
                     (lambda (tool call actual-session _observer callback)
                       (funcall callback 'human "exact fixture decision"
                                (che-authorization-issue-receipt
                                 (che-approval--authorization-proposal tool call actual-session) 'human))
                       (list :cancel #'ignore))))
            (setq handle (che-tool-caller-execute-async
                          (che-pr-test--call seed) session #'ignore
                          (lambda (value) (setq result value)) (lambda (value) (setq failure value))))
            (setq timer (run-at-time 0.01 nil (lambda () (setq tick t))))
            (let ((deadline (+ (float-time) 5)))
              (while (and (not (file-exists-p pid-file)) (not result) (not failure) (< (float-time) deadline))
                (accept-process-output nil 0.01)))
            (should tick) (should-not failure) (should-not result) (should (file-exists-p pid-file))
            (setq child (string-to-number (with-temp-buffer (insert-file-contents pid-file) (buffer-string)))
                  record (che-execution-get (che-tool-caller-handle-execution-id handle)))
            (che-tool-caller-cancel-handle handle)
            (let ((deadline (+ (float-time) 1)))
              (while (and (process-attributes child) (< (float-time) deadline)) (accept-process-output nil 0.01)))
            (should (eq 'canceled (che-execution-record-status record)))
            (should-not (process-attributes child)) (should (process-live-p foreign)) (should-not result))
        (when (timerp timer) (cancel-timer timer))
        (when handle (che-tool-caller-cancel-handle handle))
        (when (process-live-p foreign) (delete-process foreign))
        (when (and child (process-attributes child)) (ignore-errors (signal-process child 'SIGKILL)))))))

(defun che-pr-state-test--call (name head)
  "Return one closed numbered PR call for NAME at HEAD."
  (list :id "native-pr-state-call" :name name
        :arguments `(("workspaceId" . "native-publish-workspace") ("expectedHead" . ,head)
                     ("remote" . "origin") ("branch" . "feat/fixture") ("number" . 12))))

(defun che-pr-state-test--data (head)
  "Return bounded hosted fixture data at HEAD."
  (copy-tree `((number . 12) (state . "OPEN") (isDraft . t) (headRefOid . ,head)
               (headRefName . "feat/fixture") (baseRefName . "main")
               (url . "https://github.com/fixture/project/pull/12"))))

(ert-deftest che-tool-pr-state-closed-grammar-and-operation-seal ()
  (che-publish-test--fixture
    (dolist (name '("pr_inspect" "pr_ready"))
      (let* ((call (che-pr-state-test--call name seed))
             (plan (che-tool-pr-state--plan call)))
        (should (equal name (alist-get 'tool plan)))
        (dolist (number '(0 -1 2147483648 "12" 12.0 nil))
          (let ((bad (copy-tree call)))
            (setcdr (assoc "number" (plist-get bad :arguments)) number)
            (should-error (che-tool-pr-state--plan bad))))
        (dolist (field '(("number" . 12) ("token" . "fixture") ("repository" . "foreign/project")))
          (should-error (che-tool-pr-state--plan
                         (plist-put (copy-tree call) :arguments
                                    (append (plist-get call :arguments) (list field))))))
        (should-error (che-tool-pr-state--plan
                       (list :name (if (equal name "pr_ready") "pr_inspect" "pr_ready")
                             :arguments (list (cons "__normalized_plan" plan)))))))))

(ert-deftest che-tool-pr-state-schemas-capability-prompts-and-guard ()
  (dolist (name '(pr_inspect pr_ready))
    (let ((tool (che-tool-forge-get name)))
      (should (eq 'restricted (che-forged-tool-sensitivity tool)))
      (should (memq 'outbound (che-forged-tool-effects tool)))
      (should (eq (if (eq name 'pr_inspect) 'read-only 'non-idempotent)
                  (che-forged-tool-idempotency tool)))
      (should (equal '("workspaceId" "expectedHead" "remote" "branch" "number")
                     (mapcar (lambda (p) (plist-get p :name)) (che-forged-tool-parameters tool))))
      (should (memq name che-capability-programming-workspace-tools))
      (should-not (memq name che-capability-review-tools))
      (should (eq 'local (plist-get (che-approval-guard--tool-execution-facts name) :policy)))))
  (dolist (language '(en zh-CN))
    (let ((che-language language) (che-prompt-language 'follow))
      (should (string-match-p "pr_inspect before pr_ready" (che-tool-guidance-for-tools '(pr_publish pr_inspect pr_ready pr_merge_inspect pr_merge)))))))

(ert-deftest che-tool-pr-state-native-observe-and-ready-use-distinct-receipts ()
  (skip-unless (eq system-type 'darwin))
  (che-publish-test--fixture
    (let ((process-environment (copy-sequence process-environment))
          (exec-path (cons temp-dir exec-path)))
      (che-pr-test--host source temp-dir
                         (concat "printf '%s\\n' " (shell-quote-argument (json-encode (che-pr-state-test--data seed))) "\n"))
      (let* ((result (che-publish-test--execute (che-pr-state-test--call "pr_inspect" seed) session))
             (request (che-execution-record-request
                       (che-execution-get (car (last (alist-get 'executionIds result)))))))
        (ert-info ((format "result %S" result))
          (should (equal "observed" (alist-get 'status result))))
        (should (equal seed (alist-get 'headRefOid (alist-get 'observation result))))
        (should (eq 'local (che-execution-request-backend request)))
        (should (eq 'read-only (che-execution-request-idempotency request)))
        (should (che-execution-request-network request))
        (should (equal '("gh" "pr" "view" "12" "--repo" "fixture/project" "--json"
                         "number,state,isDraft,headRefOid,headRefName,baseRefName,url")
                       (che-execution-request-command request))))
      (che-pr-test--host source temp-dir "exit 0\n")
      (let* ((result (che-publish-test--execute (che-pr-state-test--call "pr_ready" seed) session))
             (ids (alist-get 'executionIds result))
             (request (che-execution-record-request (che-execution-get (car (last ids))))))
        (should (equal "submitted" (alist-get 'status result)))
        (should-not (eq t (alist-get 'readinessVerified result)))
        (should-not (alist-get 'observation result))
        (should (equal '("gh" "pr" "ready" "12" "--repo" "fixture/project")
                       (che-execution-request-command request)))
        (should (eq 'non-idempotent (che-execution-request-idempotency request)))
        (should (che-execution-request-network request)))
      (let ((data (che-pr-state-test--data seed)))
        (setcdr (assq 'isDraft data) :json-false)
        (che-pr-test--host source temp-dir
                           (concat "printf '%s\\n' " (shell-quote-argument (json-encode data)) "\n"))
        (let ((result (che-publish-test--execute (che-pr-state-test--call "pr_inspect" seed) session)))
          (should (equal "observed" (alist-get 'status result)))
          (should (eq t (alist-get 'readinessVerified result)))))
      (should (zerop (hash-table-count che-authorization--receipts)))
      (should (zerop (hash-table-count che-execution--network-authorizations))))))

(ert-deftest che-tool-pr-state-identity-drift-and-malformed-output-not-observed ()
  (skip-unless (eq system-type 'darwin))
  (che-publish-test--fixture
    (let ((process-environment (copy-sequence process-environment))
          (exec-path (cons temp-dir exec-path)))
      (dolist (change '((number . 13) (headRefOid . "aaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaa")
                        (headRefName . "foreign")
                        (url . "https://github.com/foreign/project/pull/12")))
        (let ((data (che-pr-state-test--data seed)))
          (setcdr (assq (car change) data) (cdr change))
          (che-pr-test--host source temp-dir
                             (concat "printf '%s\\n' " (shell-quote-argument (json-encode data)) "\n"))
          (let ((result (che-publish-test--execute (che-pr-state-test--call "pr_inspect" seed) session)))
            (should (equal "conflict" (alist-get 'status result)))
            (should (equal "identity-changed" (alist-get 'reason result)))
            (should-not (alist-get 'observation result))
            (should-not (alist-get 'observationId result))
            (should-not (eq t (alist-get 'readinessVerified result)))
            (if (memq (car change) '(headRefOid headRefName))
                (should (equal (cdr change)
                               (alist-get (car change)
                                          (alist-get 'conflictObservation result))))
              (should-not (alist-get 'conflictObservation result))))))
      (che-pr-test--host source temp-dir "printf '%s' 'private malformed body'\n")
      (let ((result (che-publish-test--execute (che-pr-state-test--call "pr_inspect" seed) session)))
        (should (equal "refused" (alist-get 'status result)))
        (should-not (string-match-p "private malformed" (json-encode result)))))))

(ert-deftest che-tool-pr-state-merged-conflict-retains-only-identity ()
  "A merged PR with an older HEAD stays diagnosable without membership."
  (skip-unless (eq system-type 'darwin))
  (che-publish-test--fixture
    (let ((process-environment (copy-sequence process-environment))
          (exec-path (cons temp-dir exec-path))
          (data (che-pr-state-test--data seed)))
      (setcdr (assq 'state data) "MERGED")
      (setcdr (assq 'headRefOid data) (make-string 40 ?a))
      (che-pr-test--host source temp-dir
                         (concat "printf '%s\\n' "
                                 (shell-quote-argument (json-encode data)) "\n"))
      (let* ((result (che-publish-test--execute
                      (che-pr-state-test--call "pr_inspect" seed) session))
             (identity (alist-get 'conflictObservation result)))
        (should (equal "conflict" (alist-get 'status result)))
        (should (equal "MERGED" (alist-get 'state identity)))
        (should (equal (make-string 40 ?a) (alist-get 'headRefOid identity)))
        (should (equal '(number state isDraft headRefOid headRefName baseRefName)
                       (mapcar #'car identity)))
        (should-not (alist-get 'observation result))
        (should-not (alist-get 'observationId result))
        (should-not (eq t (alist-get 'readinessVerified result)))
        (should (zerop (hash-table-count che-authorization--receipts)))
        (should (zerop (hash-table-count che-execution--network-authorizations)))))))

(ert-deftest che-tool-pr-state-read-base-is-metadata-not-mutation-authority ()
  "Merge inspection accepts actual base; state mutations retain their own fences."
  (let* ((head (make-string 40 ?a))
         (data (che-pr-state-test--data head))
         (plan `((repository . "fixture/project")
                 (proposal . (("number" . 12) ("expectedHead" . ,head)
                              ("branch" . "feat/fixture") ("remote" . "origin")))
                 (facts . ((defaultRef . "refs/remotes/origin/main"))))))
    (setcdr (assq 'baseRefName data) "feat/parent")
    (dolist (name '("pr_inspect" "pr_threads" "pr_checks" "pr_merge_inspect"))
      (let ((read-plan (cons (cons 'tool name) plan)))
        (should (che-tool-pr-state--matches-p read-plan data))
        (dolist (change '((number . 13) (headRefOid . "bbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbb")
                          (headRefName . "foreign")
                          (url . "https://github.com/foreign/project/pull/12")))
          (let ((bad (copy-tree data)))
            (setcdr (assq (car change) bad) (cdr change))
            (should-not (che-tool-pr-state--matches-p read-plan bad))))))
    (dolist (name '("pr_ready" "pr_thread_resolve"))
      (should-not (che-tool-pr-state--matches-p (cons (cons 'tool name) plan) data)))))

(ert-deftest che-tool-pr-state-inspects-owned-stacked-base ()
  "Native async inspection returns a stacked base without changing it."
  (skip-unless (eq system-type 'darwin))
  (che-publish-test--fixture
    (let ((process-environment (copy-sequence process-environment))
          (exec-path (cons temp-dir exec-path))
          (data (che-pr-state-test--data seed)))
      (setcdr (assq 'baseRefName data) "feat/parent")
      (che-pr-test--host source temp-dir
                         (concat "printf '%s\\n' " (shell-quote-argument (json-encode data)) "\n"))
      (let ((result (che-publish-test--execute (che-pr-state-test--call "pr_inspect" seed) session)))
        (should (equal "observed" (alist-get 'status result)))
        (should (equal "feat/parent" (alist-get 'baseRefName (alist-get 'observation result)))))
      (should (zerop (hash-table-count che-authorization--receipts)))
      (should (zerop (hash-table-count che-execution--network-authorizations))))))

(ert-deftest che-tool-pr-state-local-drift-and-unknown-mutation-never-retry ()
  (skip-unless (eq system-type 'darwin))
  (che-publish-test--fixture
    (let ((process-environment (copy-sequence process-environment))
          (exec-path (cons temp-dir exec-path)))
      (che-pr-test--host source temp-dir "printf '%s' 'private stderr' >&2\nexit 1\n")
      (let ((result (che-publish-test--execute (che-pr-state-test--call "pr_ready" seed) session)))
        (should (equal "unknown" (alist-get 'status result)))
        (should-not (string-match-p "private stderr" (json-encode result)))
        (should (= 1 (seq-count (lambda (id) (equal "gh" (car (che-execution-request-command
                                                              (che-execution-record-request (che-execution-get id))))))
                               (alist-get 'executionIds result)))))
      (let* ((che-publish-test-before-approval
              (lambda () (che-publish-test--git source "config" "remote.origin.pushurl"
                                               "git@github.com:fixture/changed.git")))
             (result (che-publish-test--execute (che-pr-state-test--call "pr_ready" seed) session)))
        (should (equal "refused" (alist-get 'status result)))
        (should-not (seq-some (lambda (id) (equal "gh" (car (che-execution-request-command
                                                             (che-execution-record-request (che-execution-get id))))))
                             (alist-get 'executionIds result))))
      (should (zerop (hash-table-count che-execution--network-authorizations))))))

(ert-deftest che-tool-pr-state-head-mismatch-names-the-local-phase ()
  "Wrong local or tracking HEAD refuses before consent and host execution."
  (skip-unless (eq system-type 'darwin))
  (che-publish-test--fixture
    (che-publish-test--git source "commit" "-S" "--allow-empty" "-qm" "test: tracking drift")
    (che-publish-test--git source "update-ref" "refs/remotes/origin/feat/fixture"
                           (che-publish-test--git source "rev-parse" "HEAD"))
    (dolist (case `((,(make-string 40 ?0) "observe-head")
                    (,seed "observe-published-head")))
      (let (prepared failure handle)
        (unwind-protect
            (progn
              (setq handle
                    (che-tool-pr-state--prepare-async
                     (che-tool-forge-get 'pr_inspect)
                     (che-pr-state-test--call "pr_inspect" (car case))
                     (lambda (value) (setq prepared value))
                     (lambda (value) (setq failure value))))
              (let ((deadline (+ (float-time) 5)))
                (while (and (not prepared) (not failure) (< (float-time) deadline))
                  (accept-process-output nil 0.01)))
              (should-not prepared)
              (should (string-prefix-p (format "PR state preparation refused at %s: head-changed" (cadr case)) failure))
              (should (string-match-p "no hosted PR metadata has been read" failure))
              (should (zerop (hash-table-count che-authorization--receipts)))
              (should (zerop (hash-table-count che-execution--network-authorizations))))
          (when (and handle (not failure) (not prepared))
            (funcall (plist-get handle :cancel))))))))

(ert-deftest che-tool-pr-state-read-does-not-require-write-signature ()
  "Read diagnostics survive unavailable signatures; writes retain the fence."
  (skip-unless (eq system-type 'darwin))
  (che-publish-test--fixture
    (let ((process-environment (copy-sequence process-environment))
          (exec-path (cons temp-dir exec-path))
          (original (symbol-function 'che-tool-vcs-publish--step))
          phases)
      (che-pr-test--host source temp-dir
                        (concat "printf '%s\\n' "
                                (shell-quote-argument (json-encode (che-pr-state-test--data seed))) "\n"))
      (cl-letf (((symbol-function 'che-tool-vcs-publish--step)
                 (lambda (phase argv receive &optional absent-ok)
                   (push phase phases)
                   ;; Simulate an unavailable signature without creating an unsigned commit.
                   (funcall original phase
                            (if (equal phase "signature")
                                (list "verify-commit" (make-string 40 ?0)) argv)
                            receive absent-ok))))
        (let ((read (che-publish-test--execute (che-pr-state-test--call "pr_inspect" seed) session)))
          (should (equal "observed" (alist-get 'status read)))
          (should-not (member "signature" phases)))
        (setq phases nil)
        (let ((write (che-publish-test--execute (che-pr-state-test--call "pr_ready" seed) session)))
          (should (equal "refused" (alist-get 'status write)))
          (should (equal "signature" (alist-get 'phase write)))
          (should (member "signature" phases))
          (should-not (seq-some
                       (lambda (id)
                         (equal "gh" (car (che-execution-request-command
                                           (che-execution-record-request (che-execution-get id))))))
                       (alist-get 'executionIds write)))))
      (should (zerop (hash-table-count che-authorization--receipts)))
      (should (zerop (hash-table-count che-execution--network-authorizations))))))

(ert-deftest che-tool-pr-state-exact-receipt-refuses-missing-and-foreign-authority ()
  (che-publish-test--fixture
    (che-publish-test--git source "config" "remote.origin.pushurl" "git@github.com:fixture/project.git")
    (let (prepared failure handle)
      (setq handle (che-tool-pr-state--prepare-async
                    (che-tool-forge-get 'pr_ready) (che-pr-state-test--call "pr_ready" seed)
                    (lambda (value) (setq prepared value)) (lambda (value) (setq failure value))))
      (unwind-protect
          (progn
            (let ((deadline (+ (float-time) 5)))
              (while (and (not prepared) (not failure) (< (float-time) deadline)) (accept-process-output nil 0.01)))
            (should prepared) (should-not failure)
            (let* ((plan (che-tool-vcs--argument (plist-get prepared :arguments) "__normalized_plan"))
                   (proposal (che-approval--authorization-proposal (che-tool-forge-get 'pr_ready) prepared session)))
              (dolist (kind '(missing wrong expired))
                (let* ((che-approval-consent 'human)
                       (che-approval-current-receipt
                        (unless (eq kind 'missing)
                          (che-authorization-issue-receipt
                           (if (eq kind 'wrong) (plist-put (copy-sequence proposal) :command-plan-digest (make-string 64 ?a)) proposal)
                           'human)))
                       (before (hash-table-count che-execution--records)) result)
                  (when (eq kind 'expired)
                    (setf (che-authorization-receipt-expires-at che-approval-current-receipt) 0))
                  (che-tool-pr-state--run-async (list plan)
                                          (lambda (text) (setq result (json-parse-string text :object-type 'alist))) #'ert-fail)
                  (should (equal "refused" (alist-get 'status result)))
                  (should (= before (hash-table-count che-execution--records)))
                  (should (zerop (hash-table-count che-execution--network-authorizations)))))))
        (when handle (che-tool-caller-cancel-handle handle))))))

(ert-deftest che-tool-pr-state-native-cancellation-keeps-timers-and-foreign-process ()
  (skip-unless (eq system-type 'darwin))
  (che-publish-test--fixture
    (let* ((process-environment (copy-sequence process-environment))
           (exec-path (cons temp-dir exec-path))
           (pid-file (expand-file-name "cli-child" temp-dir))
           (foreign (make-process :name "pr-foreign" :command '("sleep" "10") :noquery t))
           handle result failure tick timer child record)
      (che-pr-test--host source temp-dir
                         (concat "sleep 10 &\nowned_child=$!\nprintf '%s' \"$owned_child\" > "
                                 (shell-quote-argument pid-file) "\nwait \"$owned_child\"\n"))
      (unwind-protect
          (cl-letf (((symbol-function 'che-approval-authorize-async)
                     (lambda (tool call actual-session _observer callback)
                       (funcall callback 'human "exact fixture decision"
                                (che-authorization-issue-receipt
                                 (che-approval--authorization-proposal tool call actual-session) 'human))
                       (list :cancel #'ignore))))
            (setq handle (che-tool-caller-execute-async
                          (che-pr-state-test--call "pr_ready" seed) session #'ignore
                          (lambda (value) (setq result value)) (lambda (value) (setq failure value))))
            (setq timer (run-at-time 0.01 nil (lambda () (setq tick t))))
            (let ((deadline (+ (float-time) 5)))
              (while (and (not (file-exists-p pid-file)) (not result) (not failure) (< (float-time) deadline))
                (accept-process-output nil 0.01)))
            (should tick) (should-not failure) (should-not result) (should (file-exists-p pid-file))
            (setq child (string-to-number (with-temp-buffer (insert-file-contents pid-file) (buffer-string)))
                  record (che-execution-get (che-tool-caller-handle-execution-id handle)))
            (che-tool-caller-cancel-handle handle)
            (let ((deadline (+ (float-time) 1)))
              (while (and (process-attributes child) (< (float-time) deadline)) (accept-process-output nil 0.01)))
            (should (eq 'canceled (che-execution-record-status record)))
            (should-not (process-attributes child)) (should (process-live-p foreign)) (should-not result))
        (when (timerp timer) (cancel-timer timer))
        (when handle (che-tool-caller-cancel-handle handle))
        (when (process-live-p foreign) (delete-process foreign))
        (when (and child (process-attributes child)) (ignore-errors (signal-process child 'SIGKILL)))))))

(ert-deftest che-tool-pr-state-frozen-schema-keeps-integer-number ()
  (che-publish-test--fixture
    (let* ((snapshot (che-test-run-capability--capture session 'kimi-code "k3-256k" "pr-state-schema" 1))
           (restored (che-run-capability-from-alist (che-run-capability-to-alist snapshot))))
      (dolist (name '("pr_inspect" "pr_ready"))
        (let* ((definition (seq-find
                            (lambda (item) (equal name (alist-get 'name (alist-get 'function item))))
                            (append (che-run-capability-snapshot-tool-definitions restored) nil)))
               (parameters (alist-get 'parameters (alist-get 'function definition))))
          (should definition)
          (should (eq :json-false (alist-get 'additionalProperties parameters)))
          (should (equal "integer" (alist-get 'type (alist-get 'number (alist-get 'properties parameters)))))
          (should-not (alist-get '__normalized_plan (alist-get 'properties parameters))))))))

(ert-deftest che-tool-pr-state-published-tracking-drift-refuses-before-host ()
  (skip-unless (eq system-type 'darwin))
  (che-publish-test--fixture
    (let ((process-environment (copy-sequence process-environment))
          (exec-path (cons temp-dir exec-path)))
      (che-pr-test--host source temp-dir "exit 0\n")
      (let* ((che-publish-test-before-approval
              (lambda ()
                (che-publish-test--git source "commit" "--allow-empty" "-S" "-qm" "test: tracking drift")
                (che-publish-test--git source "update-ref" "refs/remotes/origin/feat/fixture"
                                       (che-publish-test--git source "rev-parse" "HEAD"))))
             (result (che-publish-test--execute (che-pr-state-test--call "pr_ready" seed) session)))
        (should (equal "refused" (alist-get 'status result)))
        (should (equal "observe-published-head" (alist-get 'phase result)))
        (should-not (seq-some (lambda (id) (equal "gh" (car (che-execution-request-command
                                                             (che-execution-record-request (che-execution-get id))))))
                             (alist-get 'executionIds result)))))))

(defun che-pr-merge-test--pending (head)
  "Return the documented bounded pending merge result for HEAD."
  `((status . "pending")
    (details . ((message . "Merge pending")
                (uuid . "00000000-0000-0000-0000-000000000012")
                (merge_method . "squash") (merge_action . "default")
                (expected_head_sha . ,head) (bypass_rules . :json-false)))))

(ert-deftest che-tool-pr-merge-schema-and-fixed-host-contract ()
  (dolist (name '(pr_merge_inspect pr_merge pr_merge_status))
    (let ((tool (che-tool-forge-get name)))
      (should tool)
      (should (memq name che-capability-programming-workspace-tools))
      (should-not (memq name che-capability-review-tools))
      (should (eq 'local (plist-get (che-approval-guard--tool-execution-facts name) :policy)))
      (should (eq (if (eq name 'pr_merge) 'non-idempotent 'read-only)
                  (che-forged-tool-idempotency tool)))))
  (let* ((head (make-string 40 ?a))
         (plan `((tool . "pr_merge") (repository . "fixture/project")
                 (proposal . (("number" . 12) ("expectedHead" . ,head) ("observationId" . "fixture") ("method" . "squash")))))
         (argv (che-tool-pr-merge--argv plan)))
    (should (equal '("gh" "api" "--method" "PUT" "repos/fixture/project/pulls/12/merge-async")
                   (seq-take argv 5)))
    (should (member "github.com" argv))
    (should (member (concat "sha=" head) argv))
    (should (member "bypass_rules=false" argv))
    (should (member "merge_action=default" argv))
    (should-not (member "--admin" argv))
    (should-error (che-tool-pr-merge--validate "pr_merge" '(("observationId" . "x") ("method" . "admin"))))
    (should-error (che-tool-pr-merge--validate "pr_merge_status" '(("requestId" . "../12")))))
  (dolist (language '(en zh-CN))
    (let ((che-language language) (che-prompt-language 'follow))
      (should (string-match-p "pr_merge_inspect" (che-tool-guidance-for-tools '(pr_publish pr_inspect pr_ready pr_merge_inspect pr_merge)))))))

(ert-deftest che-tool-pr-merge-hosted-rebase-refuses-before-effect ()
  "Reject even a constructed plan before producing outbound argv."
  (let* ((args '(("observationId" . "fixture") ("method" . "rebase") ("number" . 12)))
         (plan `((tool . "pr_merge") (repository . "fixture/project") (proposal . ,args))))
    (should-error (che-tool-pr-merge--validate "pr_merge" args))
    (should-error (che-tool-pr-merge--argv plan))))

(ert-deftest che-tool-pr-merge-rebase-status-reconciliation-remains-readable ()
  "Observe an existing host request without granting new submission authority."
  (let* ((head (make-string 40 ?a))
         (pending (copy-tree (che-pr-merge-test--pending head)))
         (plan `((tool . "pr_merge_status")
                 (proposal . (("expectedHead" . ,head)
                              ("requestId" . "00000000-0000-0000-0000-000000000012"))))))
    (setcdr (assq 'merge_method (alist-get 'details pending)) "rebase")
    (should (equal "pending" (alist-get 'status
                 (che-tool-pr-merge--data plan (json-encode pending)))))))

(ert-deftest che-tool-pr-merge-documented-result-identity ()
  (let* ((head (make-string 40 ?a))
         (plan `((tool . "pr_merge")
                 (proposal . (("expectedHead" . ,head) ("method" . "squash")))))
         (pending (che-pr-merge-test--pending head)))
    (should (equal "pending" (alist-get 'status (che-tool-pr-merge--data plan (json-encode pending)))))
    (dolist (change '((bypass_rules . t) (expected_head_sha . "foreign")
                      (uuid . "../12") (merge_method . "rebase")))
      (let ((bad (copy-tree pending)))
        (setcdr (assq (car change) (alist-get 'details bad)) (cdr change))
        (should-error (che-tool-pr-merge--data plan (json-encode bad)))))
    (dolist (status '("merged" "enqueued" "failed"))
      (let ((data `((status . ,status) (details . ((message . "Result")
                       ,@(when (equal status "merged") `((sha . ,head))))))))
        (should (equal status (alist-get 'status (che-tool-pr-merge--data plan (json-encode data)))))))
    (let ((status-plan (copy-tree plan)))
      (setcdr (assq 'tool status-plan) "pr_merge_status")
      (push '("requestId" . "00000000-0000-0000-0000-000000000013")
            (alist-get 'proposal status-plan))
      (should-error (che-tool-pr-merge--data status-plan (json-encode pending))))))

(ert-deftest che-tool-pr-merge-membership-fresh-and-exact ()
  (let* ((che-tool-pr-merge--observations (make-hash-table :test 'equal))
         (plan '((repository . "fixture/project") (proposal . (("workspaceId" . "owned")
                   ("expectedHead" . "head") ("remote" . "origin") ("branch" . "feature") ("number" . 12)))))
         (id (che-tool-pr-merge--remember plan)))
    (push (cons "observationId" id) (alist-get 'proposal plan))
    (che-tool-pr-merge--member plan)
    (dolist (change '(("workspaceId" . "foreign") ("expectedHead" . "changed") ("number" . 13)))
      (let ((bad (copy-tree plan)))
        (setcdr (assoc (car change) (alist-get 'proposal bad)) (cdr change))
        (should-error (che-tool-pr-merge--member bad))))
    (setf (plist-get (gethash id che-tool-pr-merge--observations) :time) (- (float-time) 601))
    (should-error (che-tool-pr-merge--member plan))))

(ert-deftest che-tool-pr-merge-native-one-use-submission-and-status ()
  (skip-unless (eq system-type 'darwin))
  (che-publish-test--fixture
    (let ((process-environment (copy-sequence process-environment))
          (exec-path (cons temp-dir exec-path))
          (che-tool-pr-merge--observations (make-hash-table :test 'equal)))
      (let ((data (che-pr-state-test--data seed)))
        (setcdr (assq 'isDraft data) :json-false)
        (push '(stack) data)
        (che-pr-test--host source temp-dir
                          (concat "printf '%s\\n' " (shell-quote-argument (json-encode data)) "\n")))
      (let* ((inspection (che-publish-test--execute (che-pr-state-test--call "pr_merge_inspect" seed) session))
             (id (alist-get 'observationId inspection))
             (call (che-pr-state-test--call "pr_merge" seed)))
        (should (equal "observed" (alist-get 'status inspection)))
        (should (stringp id))
        (setf (plist-get call :arguments)
              (append (plist-get call :arguments) `(("observationId" . ,id) ("method" . "squash"))))
        (che-pr-test--host source temp-dir
                          (concat "printf '%s\\n' " (shell-quote-argument (json-encode (che-pr-merge-test--pending seed))) "\n"))
        (let* ((result (che-publish-test--execute call session))
               (request-id (alist-get 'requestId result))
               (status-call (che-pr-state-test--call "pr_merge_status" seed)))
          (ert-info ((format "merge result %S" result))
            (should (equal "submitted" (alist-get 'status result))))
          (should (equal "pending" (alist-get 'status (alist-get 'mergeResult result))))
          (should-not (eq t (alist-get 'readinessVerified result)))
          (should-not (gethash id che-tool-pr-merge--observations))
          (setf (plist-get status-call :arguments)
                (append (plist-get status-call :arguments) `(("requestId" . ,request-id))))
          (let ((readback (che-publish-test--execute status-call session)))
            (should (equal "observed" (alist-get 'status readback)))
            (should (equal "pending" (alist-get 'status (alist-get 'observation readback)))))
          (che-pr-test--host source temp-dir
                            (concat "printf '%s\\n' " (shell-quote-argument
                                    (json-encode `((status . "merged") (details . ((message . "Merged") (sha . ,seed)))))) "\n"))
          (let ((readback (che-publish-test--execute status-call session)))
            (should (equal "merged" (alist-get 'status (alist-get 'observation readback))))
            (should-not (eq t (alist-get 'readinessVerified readback))))
          (let ((data (che-pr-state-test--data seed)))
            (setcdr (assq 'state data) "MERGED")
            (setcdr (assq 'isDraft data) :json-false)
            (che-pr-test--host source temp-dir
                              (concat "printf '%s\\n' " (shell-quote-argument (json-encode data)) "\n"))
            (let ((proof (che-publish-test--execute (che-pr-state-test--call "pr_inspect" seed) session)))
              (should (equal "observed" (alist-get 'status proof)))
              (should (equal "MERGED" (alist-get 'state (alist-get 'observation proof))))))
          (should-error (che-publish-test--execute call session) :type 'ert-test-failed)))
      (should (zerop (hash-table-count che-authorization--receipts)))
      (should (zerop (hash-table-count che-execution--network-authorizations))))))

(ert-deftest che-tool-pr-merge-native-nondefault-base-through-membership ()
  "A regular feature-base PR uses native squash without a general command."
  (skip-unless (eq system-type 'darwin))
  (che-publish-test--fixture
    (let ((process-environment (copy-sequence process-environment))
          (exec-path (cons temp-dir exec-path))
          (che-tool-pr-merge--observations (make-hash-table :test 'equal))
          (data (che-pr-state-test--data seed)))
      (setcdr (assq 'baseRefName data) "feat/parent")
      (setcdr (assq 'isDraft data) :json-false)
      (push '(stack) data)
      (che-pr-test--host source temp-dir
                        (concat "printf '%s\\n' " (shell-quote-argument (json-encode data)) "\n"))
      (let* ((inspection (che-publish-test--execute (che-pr-state-test--call "pr_merge_inspect" seed) session))
             (id (alist-get 'observationId inspection))
             (call (che-pr-state-test--call "pr_merge" seed))
             (pending (copy-tree (che-pr-merge-test--pending seed))))
        (should (equal "observed" (alist-get 'status inspection)))
        (should (equal "feat/parent" (alist-get 'baseRefName (alist-get 'observation inspection))))
        (should id)
        (setf (plist-get call :arguments)
              (append (plist-get call :arguments) `(("observationId" . ,id) ("method" . "squash"))))
        (setcdr (assq 'merge_method (alist-get 'details pending)) "squash")
        (che-pr-test--host source temp-dir
                          (concat "printf '%s\\n' " (shell-quote-argument (json-encode pending)) "\n"))
        (let ((result (che-publish-test--execute call session)))
          (should (equal "submitted" (alist-get 'status result)))
          (should (equal "squash" (alist-get 'merge_method (alist-get 'details (alist-get 'mergeResult result)))))
          (should-not (gethash id che-tool-pr-merge--observations))))
      (should (zerop (hash-table-count che-authorization--receipts)))
      (should (zerop (hash-table-count che-execution--network-authorizations))))))

(ert-deftest che-tool-pr-merge-stacked-inspection-refuses-membership ()
  (let ((data (che-pr-state-test--data (make-string 40 ?a))))
    (push '(stack . ((head . "other"))) data)
    (should-error (che-tool-pr-merge--inspection data))))

(ert-deftest che-tool-pr-merge-membership-is-session-task-run-bound ()
  (let ((che-tool-pr-merge--observations (make-hash-table :test 'equal))
        (identity '((sessionId . "session") (taskId . "task") (runId . "run")))
        (plan '((repository . "fixture/project") (proposal . (("number" . 12))))))
    (cl-letf (((symbol-function 'che-tool-pr--inner) (lambda (_) identity)))
      (push (cons "observationId" (che-tool-pr-merge--remember plan)) (alist-get 'proposal plan))
      (che-tool-pr-merge--member plan)
      (dolist (key '(sessionId taskId runId))
        (let ((original identity))
          (setq identity (copy-tree identity))
          (setcdr (assq key identity) "foreign")
          (should-error (che-tool-pr-merge--member plan))
          (setq identity original))))))

(ert-deftest che-tool-pr-merge-native-malformed-ack-is-unknown-without-retry ()
  (skip-unless (eq system-type 'darwin))
  (che-publish-test--fixture
    (let ((process-environment (copy-sequence process-environment))
          (exec-path (cons temp-dir exec-path))
          (che-tool-pr-merge--observations (make-hash-table :test 'equal)))
      (let ((data (che-pr-state-test--data seed)))
        (setcdr (assq 'isDraft data) :json-false)
        (push '(stack) data)
        (che-pr-test--host source temp-dir
                          (concat "printf '%s\\n' " (shell-quote-argument (json-encode data)) "\n")))
      (let* ((inspection (che-publish-test--execute (che-pr-state-test--call "pr_merge_inspect" seed) session))
             (id (alist-get 'observationId inspection))
             (call (che-pr-state-test--call "pr_merge" seed)))
        (setf (plist-get call :arguments)
              (append (plist-get call :arguments) `(("observationId" . ,id) ("method" . "merge"))))
        (che-pr-test--host source temp-dir "printf '%s' 'malformed ack'\n")
        (let* ((result (che-publish-test--execute call session))
               (host-count (seq-count
                            (lambda (record)
                              (equal "gh" (car (che-execution-request-command
                                               (che-execution-record-request record)))))
                            (mapcar #'che-execution-get (append (alist-get 'executionIds result) nil)))))
          (should (equal "unknown" (alist-get 'status result)))
          (should (= 1 host-count))
          (should-not (gethash id che-tool-pr-merge--observations))
          (should-not (string-match-p "malformed ack" (json-encode result))))
        (dolist (field '(("bypass_rules" . t) ("number" . 13) ("url" . "foreign")))
          (let ((bad (copy-tree call)))
            (push field (plist-get bad :arguments))
            (should-error (che-tool-pr-state--plan bad)))))
      (should (zerop (hash-table-count che-execution--network-authorizations))))))

(provide 'test-che-tool-vcs-pull-request)
;;; test-che-tool-vcs-pull-request.el ends here
