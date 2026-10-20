;;; test-che-tool-vcs-publish.el --- Native owned delivery -*- lexical-binding: t; -*-

(require 'ert)
(require 'test-helper)
(require 'che-tool-vcs-publish)
(require 'che-tool-caller)
(require 'che-capability-packs)

(defun che-publish-test--git (root &rest args)
  "Run fixture Git ARGS in ROOT off the product UI path."
  (let ((default-directory root))
    (with-temp-buffer
      (unless (zerop (apply #'process-file "git" nil t nil args))
        (ert-fail (format "Fixture Git %s failed" (car args))))
      (string-trim (buffer-string)))))

(defmacro che-publish-test--fixture (&rest body)
  "Run BODY in one owned signed fixture with a private bare remote."
  (declare (indent 0) (debug t))
  (list
   'che-test-with-temp-dir
   (list 'let*
         '((source (expand-file-name "source/" temp-dir))
           (remote (expand-file-name "remote.git/" temp-dir))
           (owned (expand-file-name "owned/" temp-dir))
           (session (make-che-session :id "native-publish-fixture"))
           (che-workspace--registry (make-hash-table :test 'equal))
           (che-execution--records (make-hash-table :test 'equal))
           (che-execution--network-authorizations (make-hash-table :test 'equal))
           (che-authorization--receipts (make-hash-table :test 'equal))
           (che-execution-auto-save nil)
           (che-tool-caller-current-session session)
           (che-tool-caller-current-state-session session)
           (che-files-allowed-directories (list temp-dir))
           seed)
         '(make-directory source)
         '(che-publish-test--git source "init" "-b" "main")
         '(che-publish-test--git source "config" "user.name" "Native Fixture")
         '(che-publish-test--git source "config" "user.email" "fixture@example.invalid")
         '(with-temp-file (expand-file-name "fixture.txt" source) (insert "seed\n"))
         '(che-publish-test--git source "add" "--" "fixture.txt")
         '(che-publish-test--git source "commit" "-S" "-qm" "test: signed fixture")
         '(setq seed (che-publish-test--git source "rev-parse" "HEAD"))
         '(che-publish-test--git temp-dir "init" "--bare" "--initial-branch=main" remote)
         '(che-publish-test--git source "remote" "add" "origin" remote)
         '(che-publish-test--git source "push" "origin" "HEAD:refs/heads/main")
         '(che-publish-test--git source "branch" "feat/fixture")
         '(che-publish-test--git source "config" "branch.feat/fixture.remote" "origin")
         '(che-publish-test--git source "config" "branch.feat/fixture.merge" "refs/heads/feat/fixture")
         '(che-publish-test--git source "push" "origin" "HEAD:refs/heads/feat/fixture")
         '(che-publish-test--git source "symbolic-ref" "refs/remotes/origin/HEAD" "refs/remotes/origin/main")
         '(che-publish-test--git source "worktree" "add" "--detach" owned seed)
         '(che-session-set-working-directory session owned)
         '(che-session-metadata-set session 'activeTaskId "native-publish-task")
         '(puthash (che-session-id session)
                   (che-workspace-create-record
                    :id "native-publish-workspace" :session-id (che-session-id session)
                    :source-root source :path owned :base-revision seed)
                   che-workspace--registry)
         (cons 'progn body))))

(defun che-publish-test--call (operation head &rest fields)
  "Return one exact public OPERATION CALL for HEAD and FIELDS."
  (list :id "native-publish-call" :name "vcs_publish"
        :arguments
        (append (list (cons "operation" operation)
                      (cons "workspaceId" "native-publish-workspace")
                      (cons "expectedHead" head))
                fields)))

(defvar che-publish-test-before-approval nil)

(defun che-publish-test--execute (call session &optional execution-context)
  "Run CALL through actual preparation/caller with a structured human fixture."
  (let (result failure handle)
    (cl-letf (((symbol-function 'che-approval-authorize-async)
               (lambda (tool exact-call actual-session _observer callback)
                 (when che-publish-test-before-approval
                   (funcall che-publish-test-before-approval))
                 (let* ((proposal (che-approval--authorization-proposal
                                   tool exact-call actual-session))
                        (receipt (and (memq 'outbound (che-forged-tool-effects tool))
                                      (che-authorization-issue-receipt proposal 'human))))
                   (funcall callback 'human "fixture exact decision" receipt))
                 (list :cancel #'ignore))))
      (unwind-protect
          (progn
            (setq handle
                  (che-tool-caller-execute-async
                   call session #'ignore (lambda (value) (setq result value))
                   (lambda (value) (setq failure value)) execution-context session))
            (let ((deadline (+ (float-time) 20)))
              (while (and (not result) (not failure) (< (float-time) deadline))
                (accept-process-output nil 0.01)))
            (when failure (ert-fail failure))
            (unless result (ert-fail "Native publication timed out"))
            (json-parse-string (che-tool-caller--execution-result-text result)
                               :object-type 'alist :array-type 'list :null-object nil))
        (when (and handle (not result)) (che-tool-caller-cancel-handle handle))))))

(ert-deftest che-tool-vcs-publish-guard-precedes-exact-receipt-issuance ()
  "Native target facts exist before consent; outbound authority comes after it."
  (skip-unless (eq system-type 'darwin))
  (che-publish-test--fixture
    (let* ((prepared (car (che-publish-test--prepare
                          (che-publish-test--call "push" seed
                           '("remote" . "origin") '("branch" . "feat/fixture")))))
           (tool (plist-get (che-tool-vcs-publish--prepare
                             (che-tool-forge-get 'vcs_publish) prepared) :tool))
           (che-approval-mode 'guarded)
           (issue-original (symbol-function 'che-authorization-issue-receipt))
           guard-returned consent receipt denial-reason)
      (should prepared)
      (cl-letf (((symbol-function 'che-approval--fast-path)
                 (lambda (&rest _) che-approval--fell-through))
                ((symbol-function 'che-approval-guard-enabled-p) (lambda (&rest _) t))
                ((symbol-function 'che-approval-guard-request)
                 (lambda (actual-tool call actual-session callback)
                   (should (eq actual-tool tool))
                   (should (eq actual-session session))
                   (should (zerop (hash-table-count che-authorization--receipts)))
                   (let* ((plan (che-tool-vcs--argument
                                 (plist-get call :arguments) "__normalized_plan"))
                          (facts (alist-get 'facts plan))
                          (payload (che-approval-guard--payload tool call nil nil)))
                     (should (= 64 (length (alist-get 'targetDigest facts))))
                     (should-not (assq 'remoteDigest facts))
                     (should (string-match-p "precedes receipt issuance" payload)))
                   (setq guard-returned t)
                   (funcall callback
                            (che-approval-guard-verdict-create
                             :decision 'allow :confidence 'high
                             :matched-rule "ALLOW: closed native owned publication"
                             :reason "exact native fixture"))))
                ((symbol-function 'che-authorization-issue-receipt)
                 (lambda (&rest args)
                   (should guard-returned)
                   (apply issue-original args))))
        (che-approval-authorize-async
         tool prepared session #'ignore
         (lambda (actual-consent reason actual-receipt)
           (setq consent actual-consent receipt actual-receipt denial-reason reason)))
        (ert-info ((format "Approval reason: %s" denial-reason))
          (should (eq consent 'guard)))
        (should (che-authorization-receipt-p receipt))
        (che-authorization-discard-receipt receipt)))))

(ert-deftest che-tool-vcs-publish-native-signed-linked-commit-and-feature-push ()
  "Real native delivery preserves source/default and verifies the new signature."
  (skip-unless (eq system-type 'darwin))
  (che-publish-test--fixture
    (with-temp-file (expand-file-name "fixture.txt" owned) (insert "owned change\n"))
    (let* ((result
            (che-publish-test--execute
             (che-publish-test--call "commit" seed
                                     (cons "paths" ["fixture.txt"])
                                     (cons "message" "fix: native owned change")) session))
           (head (alist-get 'verifiedHead result)))
      (should (equal "verified" (alist-get 'status result)))
      (should (equal head (che-publish-test--git owned "rev-parse" "HEAD")))
      (che-publish-test--git owned "verify-commit" head)
      (should (equal seed (che-publish-test--git source "rev-parse" "HEAD")))
      (should (equal "" (che-publish-test--git source "diff" "--cached" "--name-only")))
      (let ((pushed
             (che-publish-test--execute
              (che-publish-test--call "push" head (cons "remote" "origin")
                                      (cons "branch" "feat/fixture")) session)))
        (should (equal "verified" (alist-get 'status pushed)))
        (should (equal head (che-publish-test--git remote "rev-parse" "refs/heads/feat/fixture")))
        (should (equal seed (che-publish-test--git remote "rev-parse" "refs/heads/main")))
        (should (zerop (hash-table-count che-authorization--receipts)))
        (should (zerop (hash-table-count che-execution--network-authorizations)))))))

(ert-deftest che-tool-vcs-publish-renamed-local-branch-pushes-exact-upstream ()
  "A local name change cannot redirect the signed HEAD to a new remote ref."
  (skip-unless (eq system-type 'darwin))
  (che-publish-test--fixture
    (che-publish-test--git owned "switch" "-c" "local-review" "--track" "origin/feat/fixture")
    (with-temp-file (expand-file-name "fixture.txt" owned) (insert "renamed local change\n"))
    (let* ((committed (che-publish-test--execute
                       (che-publish-test--call "commit" seed
                                               (cons "paths" ["fixture.txt"])
                                               (cons "message" "fix: renamed local fixture")) session))
           (head (alist-get 'verifiedHead committed))
           (pushed (che-publish-test--execute
                    (che-publish-test--call "push" head (cons "remote" "origin")
                                            (cons "branch" "local-review")) session)))
      (let ((refused (che-publish-test--prepare
                      (che-publish-test--call "push" head (cons "remote" "origin")
                                              (cons "branch" "main")))))
        (should-not (car refused))
        (should (string-match-p "observe-default" (cdr refused))))
      (should (equal "verified" (alist-get 'status committed)))
      (should (equal "verified" (alist-get 'status pushed)))
      (should (equal head (che-publish-test--git remote "rev-parse" "refs/heads/feat/fixture")))
      (should (equal seed (che-publish-test--git source "rev-parse" "refs/heads/feat/fixture")))
      (should (equal seed (che-publish-test--git source "rev-parse" "HEAD")))
      (should (equal seed (che-publish-test--git remote "rev-parse" "refs/heads/main")))
      (should (equal "" (che-publish-test--git remote "for-each-ref" "--format=%(refname)"
                                              "refs/heads/local-review"))))))

(ert-deftest che-tool-vcs-publish-renamed-local-branch-cannot-target-default ()
  "Default rejection follows the actual target rather than the local name."
  (skip-unless (eq system-type 'darwin))
  (che-publish-test--fixture
    (che-publish-test--git source "config" "branch.local-review.remote" "origin")
    (che-publish-test--git source "config" "branch.local-review.merge" "refs/heads/main")
    (let ((prepared (che-publish-test--prepare
                     (che-publish-test--call "push" seed (cons "remote" "origin")
                                             (cons "branch" "local-review")))))
      (should-not (car prepared))
      (should (string-match-p "observe-default" (cdr prepared))))))

(ert-deftest che-tool-vcs-publish-upstream-ref-rejects-nonliteral-targets ()
  (dolist (ref '(nil "refs/tags/release" "refs/heads/" "refs/heads/a:b"
                "refs/heads/a..b" "refs/heads/a*" "refs/heads/a\nother"))
    (should-error (che-tool-vcs-publish--upstream-ref ref)))
  (should (equal "refs/heads/feature/nested"
                 (che-tool-vcs-publish--upstream-ref "refs/heads/feature/nested"))))

(defun che-publish-test--prepare (call)
  "Await only the native read preparation of CALL."
  (let* ((tool (che-tool-forge-get 'vcs_publish))
         (initial (plist-get (che-tool-vcs-publish--prepare tool call) :call))
         result failure handle)
    (unwind-protect
        (progn
          (setq handle (che-tool-vcs-publish--prepare-async
                        tool initial (lambda (value) (setq result value))
                        (lambda (value) (setq failure value))))
          (let ((deadline (+ (float-time) 5)))
            (while (and (not result) (not failure) (< (float-time) deadline))
              (accept-process-output nil 0.01)))
          (should (or result failure))
          (cons result failure))
      (when (and handle (not result) (not failure))
        (che-tool-caller-cancel-handle handle)))))

(ert-deftest che-tool-vcs-publish-closed-grammar-ownership-and-plan-drift ()
  "Foreign ownership, metadata/pathspec injection and hidden plan drift refuse."
  (skip-unless (eq system-type 'darwin))
  (che-publish-test--fixture
    (dolist (path `("../escape" ".git/config" "dir/../fixture.txt" "*.txt" ":/fixture"
                    "-file" ,(expand-file-name "absolute" temp-dir) "source/" "fixture.txt\nother"))
      (should-error
       (che-tool-vcs-publish--plan
        (che-publish-test--call "commit" seed (cons "paths" (list path)) (cons "message" "test")))))
    (let* ((call (che-publish-test--call "commit" seed (cons "paths" ["fixture.txt"])
                                        (cons "message" "test")))
           (plan (che-tool-vcs-publish--plan call)))
      (should-error (che-tool-vcs-publish--plan
                     (plist-put (copy-tree call) :arguments
                                (append (plist-get call :arguments) '(("force" . t))))))
      (should-error (che-tool-vcs-publish--plan
                     (plist-put (copy-tree call) :arguments
                                (append (plist-get call :arguments) '(("message" . "duplicate"))))))
      (let ((other (make-che-session :id "foreign")))
        (let ((che-tool-caller-current-state-session other))
          (should-error (che-tool-vcs-publish--plan call))))
      (setcdr (assq 'sourceRoot plan) (expand-file-name "foreign/" temp-dir))
      (should-error (che-tool-vcs-publish--plan
                     (list :name "vcs_publish" :arguments (list (cons "__normalized_plan" plan))))))))

(ert-deftest che-tool-vcs-publish-preserves-preexisting-index ()
  "Unrelated staged files survive refusal unchanged."
  (skip-unless (eq system-type 'darwin))
  (che-publish-test--fixture
    (with-temp-file (expand-file-name "other.txt" owned) (insert "staged unrelated\n"))
    (che-publish-test--git owned "add" "--" "other.txt")
    (with-temp-file (expand-file-name "fixture.txt" owned) (insert "intended change\n"))
    (let ((result (che-publish-test--execute
                   (che-publish-test--call "commit" seed (cons "paths" ["fixture.txt"])
                                           (cons "message" "test: preserve index")) session)))
      (should (equal "refused" (alist-get 'status result)))
      (should (equal "index-precheck" (alist-get 'phase result)))
      (should (equal "other.txt" (che-publish-test--git owned "diff" "--cached" "--name-only")))
      (should (equal seed (che-publish-test--git owned "rev-parse" "HEAD"))))))

(ert-deftest che-tool-vcs-publish-signing-failure-retains-staging-and-unknown ()
  "A signer failure has no unsigned fallback or rollback."
  (skip-unless (eq system-type 'darwin))
  (che-publish-test--fixture
    (che-publish-test--git source "config" "gpg.format" "openpgp")
    (che-publish-test--git source "config" "gpg.program" (executable-find "false"))
    (with-temp-file (expand-file-name "fixture.txt" owned) (insert "sign failure change\n"))
    (let ((result (che-publish-test--execute
                   (che-publish-test--call "commit" seed (cons "paths" ["fixture.txt"])
                                           (cons "message" "test: signature required")) session)))
      (should (equal "unknown" (alist-get 'status result)))
      (should (equal "commit" (alist-get 'phase result)))
      (should-not (alist-get 'verifiedHead result))
      (should (equal "fixture.txt" (che-publish-test--git owned "diff" "--cached" "--name-only")))
      (should (equal seed (che-publish-test--git owned "rev-parse" "HEAD"))))))

(ert-deftest che-tool-vcs-publish-nonfastforward-does-not-retry-or-rewrite ()
  "Divergent signed publication refuses and leaves the remote unchanged."
  (skip-unless (eq system-type 'darwin))
  (che-publish-test--fixture
    (with-temp-file (expand-file-name "fixture.txt" owned) (insert "owned branch\n"))
    (let* ((committed (che-publish-test--execute
                      (che-publish-test--call "commit" seed (cons "paths" ["fixture.txt"])
                                              (cons "message" "test: owned divergence")) session))
           (head (alist-get 'verifiedHead committed)))
      (should head)
      (with-temp-file (expand-file-name "fixture.txt" source) (insert "remote branch\n"))
      (che-publish-test--git source "add" "--" "fixture.txt")
      (che-publish-test--git source "commit" "-S" "-qm" "test: remote divergence")
      (che-publish-test--git source "push" "origin" "HEAD:refs/heads/feat/fixture")
      (let* ((before (che-publish-test--git remote "rev-parse" "refs/heads/feat/fixture"))
             (result (che-publish-test--execute
                      (che-publish-test--call "push" head (cons "remote" "origin")
                                              (cons "branch" "feat/fixture")) session)))
        (should (equal "refused" (alist-get 'status result)))
        (should (equal "non-fast-forward-refused" (alist-get 'reason result)))
        (should (equal before (che-publish-test--git remote "rev-parse" "refs/heads/feat/fixture")))
        (should (equal head (che-publish-test--git owned "rev-parse" "HEAD")))
        (should (= 1 (seq-count
                      (lambda (id)
                        (equal "push" (alist-get 'phase
                                                (che-execution-request-metadata
                                                 (che-execution-record-request
                                                  (che-execution-get id))))))
                      (alist-get 'executionIds result))))))))

(ert-deftest che-tool-vcs-publish-default-and-stale-head-refuse-before-approval ()
  "Default publication and stale HEAD cannot produce an approvable plan."
  (skip-unless (eq system-type 'darwin))
  (che-publish-test--fixture
    (che-publish-test--git source "config" "branch.main.remote" "origin")
    (che-publish-test--git source "config" "branch.main.merge" "refs/heads/main")
    (let ((refused (che-publish-test--prepare
                    (che-publish-test--call "push" seed (cons "remote" "origin")
                                            (cons "branch" "main")))))
      (should-not (car refused))
      (should (string-match-p "observe-default" (cdr refused))))
    (let ((refused (che-publish-test--prepare
                    (che-publish-test--call "commit" (make-string 40 ?0)
                                            (cons "paths" ["fixture.txt"]) (cons "message" "test")))))
      (should-not (car refused))
      (should (string-match-p "observe-head" (cdr refused)))
      (should (string-match-p "head-changed" (cdr refused))))))

(ert-deftest che-tool-vcs-publish-unclassified-validator-errors-stay-private ()
  "Unknown native validation errors remain generic and disclose no raw text."
  (skip-unless (eq system-type 'darwin))
  (che-publish-test--fixture
    (let* ((call (che-publish-test--call "commit" seed
                                           (cons "paths" ["fixture.txt"])
                                           (cons "message" "test")))
           (plan (che-tool-vcs-publish--plan call))
           result failure handle)
      (unwind-protect
          (progn
            (setq handle
                  (che-tool-vcs-publish--pipeline
                   plan
                   (list (che-tool-vcs-publish--step
                          "opaque-validator" '("rev-parse" "--verify" "HEAD")
                          (lambda (_text) (error "PRIVATE-NATIVE-DETAIL"))))
                   (lambda (ids) (setq result ids))
                   (lambda (phase reason ids) (setq failure (list phase reason ids)))))
            (let ((deadline (+ (float-time) 5)))
              (while (and (not result) (not failure) (< (float-time) deadline))
                (accept-process-output nil 0.01)))
            (should-not result)
            (should (equal '("opaque-validator" "postcondition-refused") (seq-take failure 2)))
            (should-not (string-match-p "PRIVATE" (json-encode failure))))
        (when (and handle (not failure) (not result))
          (funcall (plist-get handle :cancel)))))))

(ert-deftest che-tool-vcs-publish-remote-drift-revokes-token-before-push ()
  "A changed approved target fails during local revalidation and spends authority."
  (skip-unless (eq system-type 'darwin))
  (che-publish-test--fixture
    (let* ((che-publish-test-before-approval
            (lambda ()
              (che-publish-test--git source "remote" "set-url" "--push" "origin"
                                     (expand-file-name "different.git" temp-dir))))
           (result (che-publish-test--execute
                    (che-publish-test--call "push" seed (cons "remote" "origin")
                                            (cons "branch" "feat/fixture")) session)))
      (should (equal "refused" (alist-get 'status result)))
      (should (equal "observe-target" (alist-get 'phase result)))
      (should (equal seed (che-publish-test--git remote "rev-parse" "refs/heads/feat/fixture")))
      (should (zerop (hash-table-count che-authorization--receipts)))
      (should (zerop (hash-table-count che-execution--network-authorizations))))))

(ert-deftest che-tool-vcs-publish-no-rule-or-missing-receipt-can-publish ()
  "Rule-only authority or missing outbound consent refuses before spawning."
  (skip-unless (eq system-type 'darwin))
  (che-publish-test--fixture
    (let* ((prepared (car (che-publish-test--prepare
                          (che-publish-test--call "push" seed (cons "remote" "origin")
                                                  (cons "branch" "feat/fixture")))))
           (plan (che-tool-vcs--argument (plist-get prepared :arguments) "__normalized_plan"))
           (before (hash-table-count che-execution--records)))
      (dolist (consent '(rule human))
        (let ((che-approval-consent consent) result)
          (che-tool-vcs-publish--run-async
           (list plan) (lambda (value) (setq result (json-parse-string value :object-type 'alist)))
           #'ert-fail)
          (should (equal "refused" (alist-get 'status result)))
          (should (= before (hash-table-count che-execution--records)))))
      (should-not
       (let ((verdict
              (che-approval-guard--local-verdict
               (che-tool-forge-get 'vcs_publish) prepared nil session)))
         (and verdict (che-approval-guard-verdict-allows-p verdict)))))))

(ert-deftest che-tool-vcs-publish-spends-expired-foreign-and-replayed-receipts ()
  "None of these receipt shapes can mint another publication request."
  (skip-unless (eq system-type 'darwin))
  (che-publish-test--fixture
    (let* ((prepared (car (che-publish-test--prepare
                          (che-publish-test--call "push" seed (cons "remote" "origin")
                                                  (cons "branch" "feat/fixture")))))
           (plan (che-tool-vcs--argument (plist-get prepared :arguments) "__normalized_plan"))
           (proposal (che-approval--authorization-proposal
                      (che-tool-forge-get 'vcs_publish) prepared session)))
      (dolist (kind '(expired foreign replayed))
        (let* ((value (copy-tree proposal))
               (_ (when (eq kind 'foreign) (setq value (plist-put value :session-id "foreign"))))
               (receipt (che-authorization-issue-receipt value 'human))
               (che-approval-consent 'human)
               (che-approval-current-receipt receipt)
               (before (hash-table-count che-execution--records))
               result)
          (when (eq kind 'replayed) (che-authorization-consume-receipt receipt))
          (if (eq kind 'expired)
              (let ((expired (1+ (che-authorization-receipt-expires-at receipt))))
                (cl-letf (((symbol-function 'che-authorization--now-ms) (lambda () expired)))
                  (che-tool-vcs-publish--run-async
                   (list plan) (lambda (value) (setq result (json-parse-string value :object-type 'alist)))
                   #'ert-fail)))
            (che-tool-vcs-publish--run-async
             (list plan) (lambda (value) (setq result (json-parse-string value :object-type 'alist)))
             #'ert-fail))
          (should (equal "refused" (alist-get 'status result)))
          (should (= before (hash-table-count che-execution--records)))
          (should (zerop (hash-table-count che-authorization--receipts)))
          (should (zerop (hash-table-count che-execution--network-authorizations))))))))

(ert-deftest che-tool-vcs-publish-hook-path-drift-retains-unverified-commit ()
  "A hook-added path cannot be reported as a verified authorized commit."
  (skip-unless (eq system-type 'darwin))
  (che-publish-test--fixture
    (let* ((hooks (expand-file-name "hooks/" temp-dir))
           (hook (expand-file-name "pre-commit" hooks)))
      (make-directory hooks)
      (with-temp-file hook
        (insert (concat "#!" (executable-find "sh") "\nprintf 'hook change\\n' > unexpected.txt\ngit add -- unexpected.txt\n")))
      (set-file-modes hook #o700)
      (che-publish-test--git source "config" "core.hooksPath" hooks)
      (with-temp-file (expand-file-name "fixture.txt" owned) (insert "intended change\n"))
      (let ((result (che-publish-test--execute
                     (che-publish-test--call "commit" seed (cons "paths" ["fixture.txt"])
                                             (cons "message" "test: hook postcondition")) session)))
        (should (equal "unknown" (alist-get 'status result)))
        (should (equal "committed-paths" (alist-get 'phase result)))
        (should-not (alist-get 'verifiedHead result))
        (should-not (equal seed (che-publish-test--git owned "rev-parse" "HEAD")))
        (should (equal seed (che-publish-test--git source "rev-parse" "HEAD")))
        (should (file-exists-p (expand-file-name "unexpected.txt" owned)))))))

(ert-deftest che-tool-vcs-publish-cancel-signing-keeps-ui-and-sibling-responsive ()
  "Native signing remains cancellable while an unrelated process stays alive."
  (skip-unless (eq system-type 'darwin))
  (che-publish-test--fixture
    (let* ((wrapper (expand-file-name "slow-signer" temp-dir))
           (pid-file (expand-file-name "signer-child" temp-dir))
           (gpg (executable-find "gpg"))
           (sibling (make-process :name "publication-sibling"
                                  :command '("sleep" "10") :noquery t))
           handle timer tick result failure child)
      (should gpg)
      (with-temp-file wrapper
        (insert (concat "#!" (executable-find "sh") "\nsleep 5 &\nowned_child=$!\nprintf '%s' \"$owned_child\" > ")
                (shell-quote-argument pid-file)
                "\nwait \"$owned_child\"\nexec " (shell-quote-argument gpg) " \"$@\"\n"))
      (set-file-modes wrapper #o700)
      (che-publish-test--git source "config" "gpg.format" "openpgp")
      (che-publish-test--git source "config" "gpg.program" wrapper)
      (with-temp-file (expand-file-name "fixture.txt" owned) (insert "cancel signing\n"))
      (unwind-protect
          (cl-letf (((symbol-function 'che-approval-authorize-async)
                     (lambda (_tool _call _session _observer callback)
                       (funcall callback 'human "fixture exact decision" nil)
                       (list :cancel #'ignore))))
            (setq handle
                  (che-tool-caller-execute-async
                   (che-publish-test--call "commit" seed (cons "paths" ["fixture.txt"])
                                           (cons "message" "test: cancel signer"))
                   session #'ignore (lambda (value) (setq result value))
                   (lambda (value) (setq failure value))))
            (setq timer (run-at-time 0.01 nil (lambda () (setq tick t))))
            (let ((deadline (+ (float-time) 3)))
              (while (and (not (file-exists-p pid-file)) (not result) (not failure)
                          (< (float-time) deadline))
                (accept-process-output nil 0.01)))
            (should tick)
            (should-not failure)
            (should-not result)
            (should (file-exists-p pid-file))
            (setq child (string-to-number
                         (with-temp-buffer
                           (insert-file-contents pid-file) (buffer-string))))
            (let* ((id (che-tool-caller-handle-execution-id handle))
                   (record (che-execution-get id)))
              (che-tool-caller-cancel-handle handle)
              (let ((deadline (+ (float-time) 1)))
                (while (and (process-attributes child) (< (float-time) deadline))
                  (accept-process-output nil 0.01)))
              (should (eq 'canceled (che-execution-record-status record)))
              (should-not (process-attributes child)))
            (should (process-live-p sibling))
            (should (equal seed (che-publish-test--git owned "rev-parse" "HEAD")))
            (should-not result))
        (when (timerp timer) (cancel-timer timer))
        (when handle (che-tool-caller-cancel-handle handle))
        (when (process-live-p sibling) (delete-process sibling))
        (when (and child (process-attributes child)) (ignore-errors (signal-process child 'SIGKILL)))))))

(ert-deftest che-tool-vcs-publish-public-schema-prompts-and-guard-facts ()
  "One closed tool is advertised with accurate native permission facts."
  (let ((tool (che-tool-forge-get 'vcs_publish)))
    (should tool)
    (should (eq 'restricted (che-forged-tool-sensitivity tool)))
    (should (eq 'non-idempotent (che-forged-tool-idempotency tool)))
    (should (functionp (che-forged-tool-async-prepare-function tool)))
    (should (functionp (che-forged-tool-async-function tool)))
    (should (memq 'vcs_publish che-capability-programming-workspace-tools))
    (should-not (memq 'vcs_publish che-capability-review-tools))
    (should (equal '("commit" "push" "integrate")
                   (plist-get (car (che-forged-tool-parameters tool)) :enum)))
    (should (eq 'local (plist-get (che-approval-guard--tool-execution-facts 'vcs_publish) :policy)))
    (should (member che-approval-guard--owned-publication-rule che-approval-guard--builtin-rules))
    (dolist (language '(en zh-CN))
      (let ((che-language language) (che-prompt-language 'follow))
        (should (string-match-p "vcs_publish" (che-tool-guidance-for-tools '(vcs_publish))))))))


(ert-deftest che-tool-vcs-publish-linked-source-signed-delivery ()
  "A source checkout may itself be a linked worktree of the same repository."
  (skip-unless (eq system-type 'darwin))
  (che-publish-test--fixture
    (let ((linked (expand-file-name "linked-source/" temp-dir)))
      (che-publish-test--git source "worktree" "add" "--detach" linked seed)
      (setf (che-workspace-source-root (che-workspace-get session)) linked)
      (with-temp-file (expand-file-name "fixture.txt" owned) (insert "linked source change\n"))
      (let* ((result (che-publish-test--execute
                      (che-publish-test--call "commit" seed
                       (cons "paths" ["fixture.txt"])
                       (cons "message" "test: linked source delivery")) session))
             (head (che-publish-test--git owned "rev-parse" "HEAD")))
        (should (equal "verified" (alist-get 'status result)))
        (should-not (equal seed head))
        (should (equal "G" (che-publish-test--git owned "log" "-1" "--format=%G?")))
        (should (equal "verified"
                       (alist-get 'status
                        (che-publish-test--execute
                         (che-publish-test--call "push" head
                          (cons "remote" "origin") (cons "branch" "feat/fixture")) session))))
        (should (equal head (che-publish-test--git remote "rev-parse" "refs/heads/feat/fixture")))
        (should (equal seed (che-publish-test--git linked "rev-parse" "HEAD")))))))

(ert-deftest che-tool-vcs-publish-linked-source-foreign-common-refuses ()
  "A linked source cannot authorize an owned checkout from another repository."
  (skip-unless (eq system-type 'darwin))
  (che-publish-test--fixture
    (let ((linked (expand-file-name "linked-source/" temp-dir)))
      (che-publish-test--git source "worktree" "add" "--detach" linked seed)
      (setf (che-workspace-source-root (che-workspace-get session)) linked)
      (let ((call (che-publish-test--call "commit" seed
                   (cons "paths" ["fixture.txt"]) (cons "message" "test"))))
        (should (che-tool-vcs-publish--plan call))
        (with-temp-file
            (expand-file-name "commondir" (car (che-tool-vcs--metadata-roots linked)))
          (insert remote))
        (should-error (che-tool-vcs-publish--plan call)
                      :type 'error)))))

(ert-deftest che-tool-vcs-publish-refuses-actual-metadata-topology-drift ()
  "A changed native backlink cannot gain authority from an approved plan."
  (skip-unless (eq system-type 'darwin))
  (che-publish-test--fixture
    (let* ((prepared (car (che-publish-test--prepare
                          (che-publish-test--call "commit" seed
                           (cons "paths" ["fixture.txt"]) (cons "message" "test")))))
           (plan (che-tool-vcs--argument (plist-get prepared :arguments) "__normalized_plan"))
           (backlink (expand-file-name "gitdir" (car (alist-get 'gitMetadataRoots plan))))
           (che-approval-consent 'human) result)
      (with-temp-file backlink (insert (expand-file-name "foreign/.git" temp-dir)))
      (che-tool-vcs-publish--run-async
       (list plan) (lambda (text) (setq result (json-parse-string text :object-type 'alist))) #'ert-fail)
      (should (equal "refused" (alist-get 'status result)))
      (should (equal "authority" (alist-get 'phase result)))
      (should (equal seed (che-publish-test--git source "rev-parse" "HEAD"))))))

(ert-deftest che-tool-vcs-publish-staging-failure-preserves-honest-partial-result ()
  "Native index lock refusal leaves the original index and HEAD intact."
  (skip-unless (eq system-type 'darwin))
  (che-publish-test--fixture
    (with-temp-file (expand-file-name "fixture.txt" owned) (insert "changed\n"))
    (let* ((gitdir (car (che-tool-vcs--metadata-roots owned)))
           (lock (expand-file-name "index.lock" gitdir))
           (che-publish-test-before-approval
            (lambda () (with-temp-file lock (insert "external lock\n"))))
           (result (che-publish-test--execute
                    (che-publish-test--call "commit" seed
                     (cons "paths" ["fixture.txt"]) (cons "message" "test")) session)))
      (should (equal "partial" (alist-get 'status result)))
      (should (equal "stage" (alist-get 'phase result)))
      (should (file-exists-p lock))
      (should (equal seed (che-publish-test--git owned "rev-parse" "HEAD")))
      (should (equal "" (che-publish-test--git owned "diff" "--cached" "--name-only"))))))

(ert-deftest che-tool-vcs-publish-missing-guard-fallback-cannot-authorize ()
  "A restricted publication fails closed when only fallback rules remain."
  (che-publish-test--fixture
    (let ((tool (che-tool-forge-get 'vcs_publish)) events)
      (should-not
       (che-approval--authorize-by-rules
        tool 'vcs_publish
        (plist-get (che-publish-test--call "commit" seed
                    (cons "paths" ["fixture.txt"]) (cons "message" "test")) :arguments)
        session (lambda (event) (push event events))))
      (should events)
      (should (plist-get (car events) :degraded))
      (should-not (plist-get (car events) :approved)))))


(ert-deftest che-tool-vcs-publish-schema-survives-frozen-snapshot ()
  "The native public schema is frozen and restored without hidden plan fields."
  (che-publish-test--fixture
    (let* ((snapshot (che-test-run-capability--capture
                      session 'kimi-code "k3-256k" "native-publication-snapshot" 1))
           (restored (che-run-capability-from-alist
                      (che-run-capability-to-alist snapshot)))
           (definitions (che-run-capability-snapshot-tool-definitions restored))
           (definition (seq-find
                        (lambda (item)
                          (equal "vcs_publish" (alist-get 'name (alist-get 'function item))))
                        (append definitions nil)))
           (parameters (alist-get 'parameters (alist-get 'function definition)))
           (properties (alist-get 'properties parameters)))
      (should definition)
      (should (eq :json-false (alist-get 'additionalProperties parameters)))
      (should (equal ["commit" "push" "integrate"] (alist-get 'enum (alist-get 'operation properties))))
      (should (alist-get 'expectedHead properties))
      (should-not (alist-get '__normalized_plan properties))
      (should (equal (che-run-capability-snapshot-id snapshot)
                     (che-run-capability-snapshot-id restored))))))


(ert-deftest che-tool-vcs-publish-delivers-a-reconciled-dirty-owned-workspace ()
  "Native lifecycle reconciliation keeps a dirty owned checkout publishable."
  (skip-unless (eq system-type 'darwin))
  (che-publish-test--fixture
    (with-temp-file (expand-file-name "fixture.txt" owned) (insert "retained change\n"))
    (let ((che-worktree-directory temp-dir) (che-workspace-auto-save nil)
          (che-session-auto-save nil))
      (che-workspace-reconcile (che-workspace-get session) session))
    (should (eq 'dirty (che-workspace-status (che-workspace-get session))))
    (let* ((result (che-publish-test--execute
                    (che-publish-test--call "commit" seed (cons "paths" ["fixture.txt"])
                     (cons "message" "fix: reconciled owned change")) session))
           (head (alist-get 'verifiedHead result)))
      (should (equal "verified" (alist-get 'status result)))
      (che-publish-test--git owned "verify-commit" head)
      (should (equal seed (che-publish-test--git source "rev-parse" "HEAD")))
      (let ((pushed (che-publish-test--execute
                     (che-publish-test--call "push" head (cons "remote" "origin")
                      (cons "branch" "feat/fixture")) session)))
        (should (equal "verified" (alist-get 'status pushed)))
        (should (equal head (che-publish-test--git remote "rev-parse" "refs/heads/feat/fixture"))))
      (dolist (status '(foreign-active missing-path stale-registration releasing released needs-attention))
        (setf (che-workspace-status (che-workspace-get session)) status)
        (should-error (che-tool-vcs-publish--plan
                       (che-publish-test--call "push" head (cons "remote" "origin")
                        (cons "branch" "feat/fixture"))))))))


(ert-deftest che-tool-vcs-publish-scheduler-and-runner-share-frozen-identity ()
  "A prepared scheduler call retains the same Run and snapshot at execution."
  (che-publish-test--fixture
    (with-temp-file (expand-file-name "fixture.txt" owned) (insert "frozen change\n"))
    (let* ((snapshot (che-run-capability-capture
                      :revision 1 :run-id "native-frozen-run" :provider 'kimi-code :model "k3-256k"
                      :execution-session session :state-session session :task-id "native-publish-task"
                      :project-root (che-session-root-directory session)
                      :tool-definitions (che-tool-caller-provider-tools)))
           (context (list :run-id "native-frozen-run" :provider 'kimi-code :model "k3-256k"
                          :task-id "native-publish-task" :project-root (che-session-root-directory session)
                          :capability-snapshot snapshot))
           (che-execution-current-context nil)
           (che-tool-caller-current-execution-context nil)
           (inspection (che-tool-caller-inspect-call
                        (che-publish-test--call "commit" seed (cons "paths" ["fixture.txt"])
                         (cons "message" "fix: frozen identity")) context session session))
           (call (plist-get inspection :call))
           (plan (che-tool-vcs--argument (plist-get call :arguments) "__normalized_plan")))
      (should-not (plist-get inspection :error))
      (should (equal "native-frozen-run" (alist-get 'runId plan)))
      (should (equal (che-run-capability-snapshot-id snapshot) (alist-get 'snapshotId plan)))
      (let ((result (che-publish-test--execute call session context)))
        (should (equal "verified" (alist-get 'status result)))
        (che-publish-test--git owned "verify-commit" (alist-get 'verifiedHead result))))))

(ert-deftest che-tool-vcs-publish-guard-separates-validated-prechecks ()
  "Guard receives native preparation facts without premature effect authority."
  (skip-unless (eq system-type 'darwin))
  (che-publish-test--fixture
    (let* ((raw (che-publish-test--call "push" seed '("remote" . "origin")
                                         '("branch" . "feat/fixture")))
           (prepared (car (che-publish-test--prepare raw)))
           (tool (che-tool-forge-get 'vcs_publish))
           (view (cdr (assoc "validated_native_publication_view"
                             (che-approval-guard--adjudication-arguments
                              'vcs_publish prepared))))
           (payload (che-approval-guard--payload tool prepared nil nil)))
      (should view)
      (should (equal "vcs.publish.push" (alist-get 'operation view)))
      (should (equal seed (alist-get 'head (alist-get 'facts view))))
      (should (string-match-p "SYSTEM-VALIDATED NATIVE FACTS" payload))
      (should (equal "pending after consent" (alist-get 'signatureVerification view)))
      (should (equal raw (list :id (plist-get raw :id) :name "vcs_publish"
                              :arguments (che-approval-guard--adjudication-arguments
                                          'vcs_publish raw))))
      (let* ((bad (copy-tree prepared))
             (plan (cdr (assoc "__normalized_plan" (plist-get bad :arguments)))))
        (setcdr (assq 'digest plan) "forged")
        (should-error (che-approval-guard--adjudication-arguments 'vcs_publish bad)))
      (should (zerop (hash-table-count che-authorization--receipts)))
      (should (zerop (hash-table-count che-execution--network-authorizations))))))


(ert-deftest che-tool-vcs-publish-exact-lease-replaces-only-matching-feature ()
  "Real signed history replacement passes, but a stale lease preserves the ref."
  (che-publish-test--fixture
    (with-temp-file (expand-file-name "fixture.txt" owned) (insert "rewritten\n"))
    (che-publish-test--git owned "add" "fixture.txt")
    (che-publish-test--git owned "commit" "--amend" "-S" "-qm" "test: rewritten")
    (let* ((head (che-publish-test--git owned "rev-parse" "HEAD"))
           (call (che-publish-test--call "push" head '("remote" . "origin")
                                       '("branch" . "feat/fixture")
                                       (cons "expectedRemoteHead" seed)))
           (result (che-publish-test--execute call session)))
      (should (equal "verified" (alist-get 'status result)))
      (should (equal head (che-publish-test--git remote "rev-parse" "refs/heads/feat/fixture")))
      (che-publish-test--git owned "commit" "--amend" "-S" "-qm" "test: newer rewrite")
      (let* ((new-head (che-publish-test--git owned "rev-parse" "HEAD"))
             (stale (che-publish-test--execute
                     (che-publish-test--call "push" new-head '("remote" . "origin")
                                            '("branch" . "feat/fixture")
                                            (cons "expectedRemoteHead" seed)) session)))
        (should (equal "refused" (alist-get 'status stale)))
        (should (equal "lease-conflict-refused" (alist-get 'reason stale)))
        (should (equal head (che-publish-test--git remote "rev-parse" "refs/heads/feat/fixture")))))))

(ert-deftest che-tool-vcs-publish-lease-is-explicit-and-feature-only ()
  "Malformed leases, commit leases and default-target leases are refused."
  (che-publish-test--fixture
    (dolist (bad '(nil "HEAD" "" "*" "abcd"))
      (should-error (che-tool-vcs-publish--base
                     (plist-get (che-publish-test--call
                                 "push" seed '("remote" . "origin") '("branch" . "feat/fixture")
                                 (cons "expectedRemoteHead" bad)) :arguments))))
    (should-error (che-tool-vcs-publish--base
                   (plist-get (che-publish-test--call "commit" seed '("paths" . ["fixture.txt"])
                               '("message" . "test") (cons "expectedRemoteHead" seed)) :arguments)))
    (let ((failure (should-error
                    (che-publish-test--execute
                     (che-publish-test--call "push" seed '("remote" . "origin")
                                            '("branch" . "main") (cons "expectedRemoteHead" seed)) session)
                    :type 'ert-test-failed)))
      (should (string-match-p "observe-default" (format "%s" failure)))
      (should (equal seed (che-publish-test--git remote "rev-parse" "refs/heads/main"))))))

(ert-deftest che-tool-vcs-publish-ordinary-and-lease-argv ()
  "The sealed target and full expected object enter the exact approval command."
  (let* ((head (make-string 40 ?a)) (old (make-string 40 ?b))
         (proposal `(("expectedHead" . ,head) ("remote" . "origin")))
         (facts '((targetRef . "refs/heads/feat/example"))))
    (should (equal (che-tool-vcs-publish--push-argv proposal facts)
                   (list "push" "--porcelain" "origin" (concat head ":refs/heads/feat/example"))))
    (should (equal (che-tool-vcs-publish--push-argv
                    (append proposal (list (cons "expectedRemoteHead" old))) facts)
                   (list "push" "--porcelain" (concat "--force-with-lease=refs/heads/feat/example:" old)
                         "origin" (concat head ":refs/heads/feat/example"))))))


(defun che-publish-test--integration-call (head base)
  "Build a closed native integration call for the signed fixture."
  (che-publish-test--call "integrate" head (cons "remote" "origin")
                         (cons "branch" "main") (cons "sourceBranch" "feat/fixture")
                         (cons "expectedRemoteHead" base)))

(ert-deftest che-tool-vcs-publish-integration-preserves-signed-objects-and-source ()
  "Real native landing fast-forwards the bare default without rewriting commits."
  (che-publish-test--fixture
    (che-publish-test--git owned "commit" "--allow-empty" "-S" "-qm" "test: signed landing")
    (let ((head (che-publish-test--git owned "rev-parse" "HEAD")))
      (che-publish-test--git owned "push" "origin" (concat head ":refs/heads/feat/fixture"))
      (let ((result (che-publish-test--execute (che-publish-test--integration-call head seed) session)))
        (should (equal "verified" (alist-get 'status result)))
        (should (equal head (che-publish-test--git remote "rev-parse" "refs/heads/main")))
        (should (equal head (che-publish-test--git remote "rev-parse" "refs/heads/feat/fixture")))
        (should (equal seed (che-publish-test--git source "rev-parse" "HEAD")))
        (should (equal "G" (che-publish-test--git owned "log" "-1" "--format=%G?")))
        (should (string-empty-p (che-publish-test--git source "diff" "--cached" "--name-only")))))))

(ert-deftest che-tool-vcs-publish-integration-stale-base-does-not-overwrite ()
  "A competing default update after consent is refused by the exact lease."
  (che-publish-test--fixture
    (che-publish-test--git owned "commit" "--allow-empty" "-S" "-qm" "test: feature")
    (let ((head (che-publish-test--git owned "rev-parse" "HEAD")) competing)
      (che-publish-test--git owned "push" "origin" (concat head ":refs/heads/feat/fixture"))
      (che-publish-test--git source "commit" "--allow-empty" "-S" "-qm" "test: competing base")
      (setq competing (che-publish-test--git source "rev-parse" "HEAD"))
      (let* ((che-publish-test-before-approval
              (lambda () (che-publish-test--git source "push" "origin" "HEAD:refs/heads/main")))
             (result (che-publish-test--execute (che-publish-test--integration-call head seed) session)))
        (should (equal "refused" (alist-get 'status result)))
        (should (equal "lease-conflict-refused" (alist-get 'reason result)))
        (should (equal competing (che-publish-test--git remote "rev-parse" "refs/heads/main")))))))

(ert-deftest che-tool-vcs-publish-integration-rejects-unpublished-source ()
  "Local signed HEAD alone is not a published integration candidate."
  (che-publish-test--fixture
    (che-publish-test--git owned "commit" "--allow-empty" "-S" "-qm" "test: unpublished")
    (let* ((head (che-publish-test--git owned "rev-parse" "HEAD"))
           (failure (should-error (che-publish-test--execute
                                   (che-publish-test--integration-call head seed) session)
                                  :type 'ert-test-failed)))
      (should (string-match-p "integration-source-head" (format "%s" failure)))
      (should (equal seed (che-publish-test--git remote "rev-parse" "refs/heads/main"))))))

(ert-deftest che-tool-vcs-publish-integration-rejects-unsigned-middle ()
  "A signed tip cannot hide an unsigned new ancestor."
  (che-publish-test--fixture
    (che-publish-test--git owned "-c" "commit.gpgsign=false" "commit" "--allow-empty" "-qm" "test: unsigned negative fixture")
    (che-publish-test--git owned "commit" "--allow-empty" "-S" "-qm" "test: signed tip")
    (let ((head (che-publish-test--git owned "rev-parse" "HEAD")))
      (che-publish-test--git owned "push" "origin" (concat head ":refs/heads/feat/fixture"))
      (let ((failure (should-error (che-publish-test--execute
                                   (che-publish-test--integration-call head seed) session)
                                  :type 'ert-test-failed)))
        (should (string-match-p "integration-signatures" (format "%s" failure)))
        (should (equal seed (che-publish-test--git remote "rev-parse" "refs/heads/main")))))))

(ert-deftest che-tool-vcs-publish-integration-rejects-nonancestor-and-feature-target ()
  "Integration is confined to the default and a forward-only exact base."
  (che-publish-test--fixture
    (che-publish-test--git owned "commit" "--allow-empty" "-S" "-qm" "test: feature")
    (let ((head (che-publish-test--git owned "rev-parse" "HEAD")))
      (che-publish-test--git owned "push" "origin" (concat head ":refs/heads/feat/fixture"))
      (che-publish-test--git source "commit" "--allow-empty" "-S" "-qm" "test: sibling")
      (let* ((base (che-publish-test--git source "rev-parse" "HEAD"))
             (failure (should-error (che-publish-test--execute
                                     (che-publish-test--integration-call head base) session)
                                    :type 'ert-test-failed)))
        (should (string-match-p "integration-ancestor" (format "%s" failure))))
      (let* ((call (che-publish-test--integration-call head seed))
             (args (plist-get call :arguments)))
        (setcdr (assoc "branch" args) "feat/other")
        (let ((failure (should-error (che-publish-test--execute call session) :type 'ert-test-failed)))
          (should (string-match-p "observe-default" (format "%s" failure)))))
      (should (equal seed (che-publish-test--git remote "rev-parse" "refs/heads/main"))))))

(provide 'test-che-tool-vcs-publish)
;;; test-che-tool-vcs-publish.el ends here

(ert-deftest che-tool-vcs-publish-new-feature-without-local-upstream ()
  "A signed detached HEAD can be first-published without mutating local config."
  (skip-unless (eq system-type 'darwin))
  (che-publish-test--fixture
    (with-temp-file (expand-file-name "fixture.txt" owned) (insert "first publication\n"))
    (let* ((committed
            (che-publish-test--execute
             (che-publish-test--call "commit" seed
                                     (cons "paths" ["fixture.txt"])
                                     (cons "message" "fix: first feature publication")) session))
           (head (alist-get 'verifiedHead committed))
           (pushed
            (che-publish-test--execute
             (che-publish-test--call "push" head (cons "remote" "origin")
                                     (cons "branch" "feat/fresh")) session)))
      (should (equal "verified" (alist-get 'status committed)))
      (should (equal "verified" (alist-get 'status pushed)))
      (should (equal head (che-publish-test--git remote "rev-parse" "refs/heads/feat/fresh")))
      (should (equal seed (che-publish-test--git remote "rev-parse" "refs/heads/main")))
      (should (equal "" (che-publish-test--git owned "branch" "--list" "feat/fresh")))
      (let ((default-directory owned))
        (with-temp-buffer
          (should (= 1 (process-file "git" nil t nil "config" "--get-all" "branch.feat/fresh.remote")))
          (should (= 0 (buffer-size)))))
      (should (zerop (hash-table-count che-authorization--receipts)))
      (should (zerop (hash-table-count che-execution--network-authorizations))))))

(ert-deftest che-tool-vcs-publish-partial-upstream-refuses-new-target ()
  "One absent upstream key cannot be treated as an explicit feature proposal."
  (skip-unless (eq system-type 'darwin))
  (che-publish-test--fixture
    (che-publish-test--git owned "config" "branch.feat/partial.remote" "origin")
    (let ((result
           (che-publish-test--prepare
            (che-publish-test--call "push" seed (cons "remote" "origin")
                                    (cons "branch" "feat/partial")))))
      (should-not (car result))
      (should (string-match-p "observe-upstream-ref" (cdr result)))
      (should (equal "" (che-publish-test--git remote "for-each-ref" "refs/heads/feat/partial"))))))

(ert-deftest che-tool-vcs-publish-new-target-classification-drift-revokes-publication ()
  "Adding an upstream after approval cannot reuse an explicit-feature receipt."
  (skip-unless (eq system-type 'darwin))
  (che-publish-test--fixture
    (let* ((che-publish-test-before-approval
            (lambda ()
              (che-publish-test--git owned "config" "branch.feat/drift.remote" "origin")
              (che-publish-test--git owned "config" "branch.feat/drift.merge" "refs/heads/feat/drift")))
           (result
            (che-publish-test--execute
             (che-publish-test--call "push" seed (cons "remote" "origin")
                                     (cons "branch" "feat/drift")) session)))
      (should (equal "refused" (alist-get 'status result)))
      (should (equal "" (che-publish-test--git remote "for-each-ref" "refs/heads/feat/drift")))
      (should (zerop (hash-table-count che-execution--network-authorizations))))))

(ert-deftest che-tool-vcs-publish-empty-upstream-is-not-absence ()
  "Config exit0 with empty values cannot authorize explicit-feature publication."
  (skip-unless (eq system-type 'darwin))
  (che-publish-test--fixture
    (che-publish-test--git owned "config" "branch.feat/empty.remote" "")
    (che-publish-test--git owned "config" "branch.feat/empty.merge" "")
    (let ((result
           (che-publish-test--prepare
            (che-publish-test--call "push" seed (cons "remote" "origin")
                                    (cons "branch" "feat/empty")))))
      (should-not (car result))
      (should (string-match-p "observe-upstream-remote" (cdr result)))
      (should (equal "" (che-publish-test--git remote "for-each-ref" "refs/heads/feat/empty"))))))
