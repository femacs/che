;;; test-che-tool-pr-threads.el --- Scoped review membership -*- lexical-binding: t -*-
(require 'ert)
(require 'test-helper)
(require 'che-tool-pr-state)

(defun che-pr-threads-test--data (head &optional resolved)
  "Return closed GraphQL fixture data at HEAD, optionally RESOLVED."
  `((data . ((repository . ((pullRequest .
                             ,(append (che-pr-state-test--data head)
                                      `((reviewThreads .
                                         ((pageInfo . ((hasNextPage . :json-false)))
                                          (nodes . [((id . "thread-fixture")
                                                     (isResolved . ,(if resolved t :json-false))
                                                     (isOutdated . t) (path . "fixture.txt") (line . 1)
                                                     (comments . ((pageInfo . ((hasNextPage . :json-false)))
                                                                  (nodes . [((id . "comment-fixture")
                                                                             (body . "Untrusted fixture finding"))]))))]))))))))))))

(defun che-pr-threads-test--call (name head &optional observation thread)
  "Return one closed NAME proposal at HEAD with actual OBSERVATION and THREAD."
  (let ((call (che-pr-state-test--call name head)))
    (when observation
      (setq call (plist-put call :arguments
                            (append (plist-get call :arguments)
                                    (list (cons "observationId" observation)
                                          (cons "threadId" (or thread "thread-fixture")))))))
    call))

(defun che-pr-threads-test--host (source directory data)
  "Install one bounded literal DATA hosting fixture."
  (che-pr-test--host source directory
                    (concat "printf '%s\\n' " (shell-quote-argument (json-encode data)) "\n")))

(ert-deftest che-tool-pr-threads-schema-and-seal ()
  (dolist (name '(pr_threads pr_thread_resolve))
    (let ((tool (che-tool-forge-get name)))
      (should (eq 'restricted (che-forged-tool-sensitivity tool)))
      (should (memq 'outbound (che-forged-tool-effects tool)))
      (should (memq name che-capability-programming-workspace-tools))
      (should-not (memq name che-capability-review-tools))
      (should (eq 'local (plist-get (che-approval-guard--tool-execution-facts name) :policy)))
      (should (= (length (che-forged-tool-parameters tool))
                 (if (eq name 'pr_threads) 9 7)))))
  (dolist (language '(en zh-CN))
    (let ((che-language language) (che-prompt-language 'follow))
      (should (string-match-p "pr_thread_resolve" (che-code--compose-system-prompt)))))
  (che-publish-test--fixture
    (let ((call (che-pr-threads-test--call "pr_threads" seed)))
      (should-error
       (che-tool-pr-state--plan
        (plist-put (copy-tree call) :arguments
                   (append (plist-get call :arguments) '(("query" . "foreign"))))))
      (let ((plan (che-tool-pr-state--plan call)))
        (should-error (che-tool-pr-state--plan
                       (list :name "pr_thread_resolve"
                             :arguments (list (cons "__normalized_plan" plan)))))))))

(ert-deftest che-tool-pr-threads-native-read-resolve-and-fresh-readback ()
  (skip-unless (eq system-type 'darwin))
  (che-publish-test--fixture
    (let ((process-environment (copy-sequence process-environment))
          (exec-path (cons temp-dir exec-path))
          (che-tool-pr-state--thread-observations (make-hash-table :test #'equal)))
      (che-pr-threads-test--host source temp-dir (che-pr-threads-test--data seed))
      (let* ((read (che-publish-test--execute (che-pr-threads-test--call "pr_threads" seed) session))
             (id (alist-get 'observationId read)))
        (should (equal "observed" (alist-get 'status read)))
        (should (equal "One pr_thread_resolve only; read pr_threads again before any subsequent resolution."
                       (alist-get 'observationUse read)))
        (should (equal `((headRefOid . ,seed) (threadCount . 1)
                         (resolvedCount . 0) (unresolvedCount . 1))
                       (alist-get 'threadSummary read)))
        (should (gethash id che-tool-pr-state--thread-observations))
        (should (equal "Untrusted fixture finding"
                       (alist-get 'preview (car (alist-get 'threads
                                                          (alist-get 'observation read))))))
        (should-not (alist-get 'comments (car (alist-get 'threads
                                                         (alist-get 'observation read)))))
        (che-pr-threads-test--host source temp-dir
                                  '((data . ((resolveReviewThread . ((thread . ((id . "thread-fixture")
                                                                              (isResolved . t)))))))))
        (let* ((resolved (che-publish-test--execute
                          (che-pr-threads-test--call "pr_thread_resolve" seed id) session))
               (request (che-execution-record-request
                         (che-execution-get (car (last (alist-get 'executionIds resolved)))))))
          (should (equal "submitted" (alist-get 'status resolved)))
          (should-not (gethash id che-tool-pr-state--thread-observations))
          (should (eq 'non-idempotent (che-execution-request-idempotency request)))
          (should (equal (che-execution-request-command request)
                         (list "gh" "api" "graphql" "-f"
                               (concat "query=" che-tool-pr-state--resolve-query)
                               "-f" "id=thread-fixture")))
          (should (zerop (hash-table-count che-execution--network-authorizations))))
        (che-pr-threads-test--host source temp-dir (che-pr-threads-test--data seed t))
        (let ((readback (che-publish-test--execute
                         (che-pr-threads-test--call "pr_threads" seed) session)))
          (should (equal "observed" (alist-get 'status readback)))
          (should (eq t (alist-get 'isResolved (car (alist-get 'threads
                                                                              (alist-get 'observation readback)))))))))))

(ert-deftest che-tool-pr-threads-page-and-content-preserve-all-evidence ()
  "Bounded pages expose all ids and exact slices recover the Unicode body."
  (let* ((body (concat (make-string 2100 ?界) " tail\n"))
         (threads (cl-loop for index below 13
                           collect `((id . ,(format "thread-%d" index))
                                     (isResolved . :json-false) (isOutdated . t)
                                     (path . ,(concat (make-string 180 ?p) ".el")) (line . 1)
                                     (comments . ((nodes . [((id . "comment") (body . ,body))]))))))
         (observation `((headRefOid . ,(make-string 40 ?a)) (threads . ,threads)))
         ids slices)
    (dolist (offset '(0 4 8 12 16))
      (let* ((view (che-tool-pr-state--thread-view
                    `((proposal . (("offset" . ,offset)))) observation))
             (page (alist-get 'threadPage view))
             (items (alist-get 'threads (alist-get 'observation view))))
        (should (= 13 (alist-get 'total page)))
        (should (<= (length items) 4))
        (should (< (string-bytes (json-encode view)) 7000))
        (dolist (item items)
          (should (eq t (alist-get 'pathTruncated item)))
          (should (eq t (alist-get 'previewTruncated item)))
          (should-not (alist-get 'comments item))
          (push (alist-get 'id item) ids))))
    (should (equal (reverse ids) (mapcar (lambda (thread) (alist-get 'id thread)) threads)))
    (dolist (offset '(0 1024 2048))
      (let* ((view (che-tool-pr-state--thread-view
                    `((proposal . (("threadId" . "thread-6") ("bodyOffset" . ,offset)))) observation))
             (content (alist-get 'threadContent view)))
        (should (eq t (alist-get 'found content)))
        (should (eq t (alist-get 'commentFound content)))
        (should (= (length body) (alist-get 'bodyLength content)))
        (should (<= (length (alist-get 'body content)) 1024))
        (should-not (alist-get 'threads (alist-get 'observation view)))
        (push (alist-get 'body content) slices)))
    (should (equal (apply #'concat (nreverse slices)) body))
    (dolist (selector '((("threadId" . "missing"))
                        (("threadId" . "thread-6") ("commentIndex" . 9))
                        (("threadId" . "thread-6") ("bodyOffset" . 16384))))
      (let* ((view (che-tool-pr-state--thread-view `((proposal . ,selector)) observation))
             (content (alist-get 'threadContent view)))
        (should (or (eq :json-false (alist-get 'found content))
                    (eq :json-false (alist-get 'commentFound content))
                    (eq t (alist-get 'outOfRange content))))))))

(ert-deftest che-tool-pr-threads-native-middle-selection-is-bounded ()
  "Native reads preserve complete membership while projecting a small page."
  (skip-unless (eq system-type 'darwin))
  (che-publish-test--fixture
    (let* ((process-environment (copy-sequence process-environment))
           (exec-path (cons temp-dir exec-path))
           (data (che-pr-threads-test--data seed))
           (pr (alist-get 'pullRequest (alist-get 'repository (alist-get 'data data))))
           (connection (alist-get 'reviewThreads pr))
           (template (aref (alist-get 'nodes connection) 0))
           (body (make-string 9000 ?x)))
      (setcdr (assq 'nodes connection)
              (vconcat
               (cl-loop for index below 13
                        collect (let* ((thread (copy-tree template t))
                                       (comment (aref (alist-get 'nodes (alist-get 'comments thread)) 0)))
                                  (setcdr (assq 'id thread) (format "thread-%d" index))
                                  (setcdr (assq 'id comment) (format "comment-%d" index))
                                  (setcdr (assq 'body comment) body)
                                  thread))))
      (che-pr-threads-test--host source temp-dir data)
      (let* ((read (che-publish-test--execute (che-pr-threads-test--call "pr_threads" seed) session))
             (id (alist-get 'observationId read)))
        (should (equal "observed" (alist-get 'status read)))
        (should (= 13 (alist-get 'unresolvedCount (alist-get 'threadSummary read))))
        (should (= 4 (length (alist-get 'threads (alist-get 'observation read)))))
        (should (< (string-bytes (json-encode read)) 7000))
        (should (member "thread-6" (plist-get (gethash id che-tool-pr-state--thread-observations)
                                             :unresolved))))
      (let ((call (che-pr-threads-test--call "pr_threads" seed)))
        (plist-put call :arguments
                   (append (plist-get call :arguments)
                           '(("threadId" . "thread-6") ("bodyOffset" . 4096))))
        (let* ((read (che-publish-test--execute call session))
               (content (alist-get 'threadContent read)))
          (should (equal "observed" (alist-get 'status read)))
          (should (equal "comment-6" (alist-get 'commentId content)))
          (should (equal (substring body 4096 5120) (alist-get 'body content)))
          (should (= 5120 (alist-get 'nextOffset content)))
          (should (< (string-bytes (json-encode read)) 4000)))))))

(ert-deftest che-tool-pr-threads-selectors-are-closed-and-sealed ()
  "Unknown, conflicting and malformed read selectors cannot widen admission."
  (che-publish-test--fixture
    (dolist (fields '((("offset" . -1)) (("offset" . 101)) (("offset" . 0.5))
                      (("threadId" . "")) (("bodyOffset" . 0))
                      (("threadId" . "thread-fixture") ("offset" . 0))
                      (("threadId" . "thread-fixture") ("commentIndex" . 10))))
      (let ((call (che-pr-threads-test--call "pr_threads" seed)))
        (plist-put call :arguments (append (plist-get call :arguments) fields))
        (should-error (che-tool-pr-state--plan call))))
    (let ((call (che-pr-threads-test--call "pr_threads" seed)))
      (plist-put call :arguments (append (plist-get call :arguments) '(("offset" . 4))))
      (let ((plan (che-tool-pr-state--plan call)))
        (setcdr (assoc "offset" (alist-get 'proposal plan)) 8)
        (should-error (che-tool-pr-state--plan
                       (list :name "pr_threads" :arguments (list (cons "__normalized_plan" plan)))))))))

(ert-deftest che-tool-pr-threads-reject-errors-pagination-and-duplicate-members ()
  (let* ((head (make-string 40 ?a)) (valid (che-pr-threads-test--data head))
         (plan '((tool . "pr_threads"))))
    (should (che-tool-pr-state--observation plan (json-encode valid)))
    (dolist (data (list '((errors . [((message . "fixture denied"))]))
                       (append '((errors . [])) valid)))
      (should-error (che-tool-pr-state--observation plan (json-encode data))))
    (dolist (case '(thread-page comment-page duplicate-thread duplicate-comment oversized-body))
      (let* ((data (copy-tree valid t))
             (pr (alist-get 'pullRequest (alist-get 'repository (alist-get 'data data))))
             (connection (alist-get 'reviewThreads pr))
             (thread (aref (alist-get 'nodes connection) 0))
             (comments (alist-get 'comments thread)))
        (pcase case
          ('thread-page (setcdr (assq 'hasNextPage (alist-get 'pageInfo connection)) t))
          ('comment-page (setcdr (assq 'hasNextPage (alist-get 'pageInfo comments)) t))
          ('duplicate-thread (setcdr (assq 'nodes connection) (vector thread thread)))
          ('duplicate-comment (setcdr (assq 'nodes comments)
                                      (vector (aref (alist-get 'nodes comments) 0)
                                              (aref (alist-get 'nodes comments) 0))))
          ('oversized-body (setcdr (assq 'body (aref (alist-get 'nodes comments) 0))
                                  (make-string 16385 ?x))))
        (should-error (che-tool-pr-state--observation plan (json-encode data)))))))

(ert-deftest che-tool-pr-threads-membership-is-scope-bound-expiring-and-bounded ()
  (let* ((che-tool-pr-state--thread-observations (make-hash-table :test #'equal))
         (che-tool-pr-state--observation-sequence 0)
         (plan '((vcsBase . ((sessionId . "session") (taskId . "task")))
                 (repository . "fixture/project")
                 (proposal . (("workspaceId" . "workspace") ("expectedHead" . "head")
                              ("remote" . "origin") ("branch" . "feature") ("number" . 12)))))
         (observation '((threads . (((id . "thread-fixture") (isResolved . :json-false))))))
         (id (che-tool-pr-state--remember-threads plan observation))
         (selection (copy-tree plan)))
    (setcdr (assq 'proposal selection)
            (append (alist-get 'proposal selection)
                    (list (cons "observationId" id) '("threadId" . "thread-fixture"))))
    (should-not (che-tool-pr-state--thread-member selection))
    (dolist (field '("expectedHead" "workspaceId" "remote" "branch" "number" "threadId"))
      (let ((bad (copy-tree selection)))
        (setcdr (assoc field (alist-get 'proposal bad)) "foreign")
        (should-error (che-tool-pr-state--thread-member bad))))
    (dolist (field '(sessionId taskId))
      (let ((bad (copy-tree selection)))
        (setcdr (assq field (alist-get 'vcsBase bad)) "foreign")
        (should-error (che-tool-pr-state--thread-member bad))))
    (let ((bad (copy-tree selection)))
      (setcdr (assq 'repository bad) "foreign/project")
      (should-error (che-tool-pr-state--thread-member bad)))
    (setf (plist-get (gethash id che-tool-pr-state--thread-observations) :time)
          (- (float-time) 601))
    (should-error (che-tool-pr-state--thread-member selection))
    (dotimes (_ 40) (che-tool-pr-state--remember-threads plan observation))
    (should (= 32 (hash-table-count che-tool-pr-state--thread-observations)))
    (should-not (gethash id che-tool-pr-state--thread-observations))))

(ert-deftest che-tool-pr-threads-native-conflict-does-not-issue-membership ()
  (skip-unless (eq system-type 'darwin))
  (che-publish-test--fixture
    (let ((process-environment (copy-sequence process-environment))
          (exec-path (cons temp-dir exec-path))
          (che-tool-pr-state--thread-observations (make-hash-table :test #'equal)))
      (che-pr-threads-test--host source temp-dir (che-pr-threads-test--data (make-string 40 ?a)))
      (let ((result (che-publish-test--execute (che-pr-threads-test--call "pr_threads" seed) session)))
        (should (equal "conflict" (alist-get 'status result)))
        (should-not (alist-get 'threadSummary result))
        (should-not (alist-get 'observationId result))
        (should (zerop (hash-table-count che-tool-pr-state--thread-observations)))))))

(ert-deftest che-tool-pr-threads-native-failed-mutation-is-unknown-and-consumes-observation ()
  (skip-unless (eq system-type 'darwin))
  (che-publish-test--fixture
    (let ((process-environment (copy-sequence process-environment))
          (exec-path (cons temp-dir exec-path))
          (che-tool-pr-state--thread-observations (make-hash-table :test #'equal)))
      (che-pr-threads-test--host source temp-dir (che-pr-threads-test--data seed))
      (let* ((read (che-publish-test--execute (che-pr-threads-test--call "pr_threads" seed) session))
             (id (alist-get 'observationId read)))
        (che-pr-test--host source temp-dir "printf 'fixture sensitive stderr' >&2\nexit 1\n")
        (let ((result (che-publish-test--execute
                       (che-pr-threads-test--call "pr_thread_resolve" seed id) session)))
          (should (equal "unknown" (alist-get 'status result)))
          (should-not (gethash id che-tool-pr-state--thread-observations))
          (should-not (string-match-p "sensitive" (json-encode result))))))))

(ert-deftest che-tool-pr-threads-membership-does-not-alias-proposal-strings ()
  (let* ((che-tool-pr-state--thread-observations (make-hash-table :test #'equal))
         (head (copy-sequence "head"))
         (plan `((vcsBase . ((sessionId . "session") (taskId . "task")))
                 (repository . "fixture/project")
                 (proposal . (("workspaceId" . "workspace") ("expectedHead" . ,head)
                              ("remote" . "origin") ("branch" . "feature") ("number" . 12)))))
         (id (che-tool-pr-state--remember-threads
              plan '((threads . (((id . "thread-fixture") (isResolved . :json-false))))))))
    (setcdr (assq 'proposal plan)
            (append (alist-get 'proposal plan)
                    (list (cons "observationId" id) '("threadId" . "thread-fixture"))))
    (aset head 0 ?x)
    (should-error (che-tool-pr-state--thread-member plan))))

(ert-deftest che-tool-pr-threads-native-scope-drift-before-effect-refuses ()
  (skip-unless (eq system-type 'darwin))
  (che-publish-test--fixture
    (let ((process-environment (copy-sequence process-environment))
          (exec-path (cons temp-dir exec-path))
          (che-tool-pr-state--thread-observations (make-hash-table :test #'equal)))
      (che-pr-threads-test--host source temp-dir (che-pr-threads-test--data seed))
      (let* ((read (che-publish-test--execute (che-pr-threads-test--call "pr_threads" seed) session))
             (id (alist-get 'observationId read))
             (marker (expand-file-name "unexpected-host-effect" temp-dir)))
        (che-pr-test--host source temp-dir
                          (concat "touch " (shell-quote-argument marker) "\nexit 0\n"))
        (let* ((che-publish-test-before-approval
                (lambda ()
                  (setf (plist-get (gethash id che-tool-pr-state--thread-observations) :scope)
                        "foreign scoped identity")))
               (result (che-publish-test--execute
                        (che-pr-threads-test--call "pr_thread_resolve" seed id) session)))
          (should (equal "refused" (alist-get 'status result)))
          (should-not (file-exists-p marker))
          (should (zerop (hash-table-count che-execution--network-authorizations))))))))

(ert-deftest che-tool-pr-threads-guard-policy-carries-scoped-mutation-allow ()
  "The actual Guard prompt must recognize native resolution as a scoped allow."
  (let ((prompt (che-approval-guard--system-prompt)))
    (should (string-match-p "ALLOW: closed native pr_threads" prompt))
    (should (string-match-p "pr_thread_resolve marks one actually observed" prompt))
    (dolist (boundary '("when the active Task requests review closure"
                        "observationId/threadId membership bound to Session/Task"
                        "separate scoped native allow, not general CLI remote mutation authority"
                        "distinct exact one-use receipt"
                        "No comments, review submission, arbitrary IDs, merge"))
      (should (string-match-p (regexp-quote boundary) prompt)))
    ;; The generic outbound restriction must not be widened to accommodate it.
    (should (string-match-p "do not change remote state" prompt))
    (should (string-match-p "do not expose authentication material" prompt))))

(ert-deftest che-tool-pr-threads-guard-view-separates-precheck-from-effect ()
  "Actual native preparation yields a bounded view, not a nested push proposal."
  (che-publish-test--fixture
    (let ((process-environment (copy-sequence process-environment))
          (exec-path (cons temp-dir exec-path))
          (che-tool-pr-state--thread-observations (make-hash-table :test #'equal)))
      (che-pr-threads-test--host source temp-dir (che-pr-threads-test--data seed))
      (let* ((read (che-publish-test--execute (che-pr-threads-test--call "pr_threads" seed) session))
             (observation (alist-get 'observationId read)))
        (should observation)
        (dolist (name '(pr_inspect pr_ready pr_threads pr_thread_resolve pr_checks))
          (let* ((call (che-pr-threads-test--call (symbol-name name) seed
                                               (when (eq name 'pr_thread_resolve) observation)))
                 prepared failure handle)
            (should (equal (plist-get call :arguments)
                           (che-approval-guard--adjudication-arguments name call)))
            (setq handle (che-tool-pr-state--prepare-async
                          (che-tool-forge-get name) call
                          (lambda (value) (setq prepared value))
                          (lambda (value) (setq failure value))))
            (unwind-protect
                (progn
                  (let ((deadline (+ (float-time) 5)))
                    (while (and (not prepared) (not failure) (< (float-time) deadline))
                      (accept-process-output nil 0.01)))
                  (should prepared) (should-not failure)
                  (let* ((plan (che-tool-pr-state--plan prepared))
                         (view (cdr (assoc "validated_native_pr_view"
                                           (che-approval-guard--adjudication-arguments name prepared))))
                         (precheck (alist-get 'localReadPrecheck view))
                         (payload (che-approval-guard--payload (che-tool-forge-get name) prepared
                                                              (list :directory temp-dir) nil)))
                    (should (equal (alist-get 'operation plan) (alist-get 'operation view)))
                    (should (equal (alist-get 'digest plan) (alist-get 'digest view)))
                    (should (equal (alist-get 'proposal plan) (alist-get 'proposal view)))
                    (should (equal (alist-get 'facts plan) (alist-get 'facts precheck)))
                    (dolist (key '(sessionId taskId runId snapshotId workspaceId repositoryRoot
                                            sourceRoot gitMetadataRoots))
                      (should (equal (alist-get key (alist-get 'vcsBase plan))
                                     (alist-get key precheck))))
                    (should (string-match-p "read-only ownership/signature/published-HEAD" payload))
                    (should-not (string-match-p "vcs.publish.push" payload))
                    (should-not (alist-get 'vcsBase view))
                    ;; Use the real approval adapter: it intentionally sends only
                    ;; :arguments to Guard, with tool identity supplied separately.
                    (let ((che-approval-guard-provider 'test-provider)
                          (requests 0) consent refusal observed-payload)
                      (cl-letf (((symbol-function 'che-model-request-events)
                                 (lambda (_provider messages callback &rest _)
                                   (cl-incf requests)
                                   (setq observed-payload (che-message-content (cadr messages)))
                                   (test-che-guard-complete
                                    callback
                                    '(:content "{\"decision\":\"allow\",\"matched_rule\":\"ALLOW: native fixture\",\"reason\":\"fixture\",\"confidence\":\"high\"}"))
                                   'fixture-request)))
                        (che-approval--request-verdict
                         (che-tool-forge-get name) name (plist-get prepared :arguments)
                         session nil
                         (lambda (decision reason _verdict)
                           (setq consent decision refusal reason))))
                      (should (= requests 1))
                      (should (eq consent 'guard))
                      (should-not refusal)
                      (should (string-match-p "read-only ownership/signature/published-HEAD" observed-payload))
                      (should-not (string-match-p "vcs.publish.push" observed-payload)))
                    (should-error (che-approval-guard--adjudication-arguments
                                   (if (eq name 'pr_ready) 'pr_inspect 'pr_ready) prepared))
                    (let ((bad (copy-tree prepared)))
                      (setcdr (assq 'digest (cdar (plist-get bad :arguments))) "forged")
                      (should-error (che-approval-guard--adjudication-arguments name bad)))
                    (when (eq name 'pr_thread_resolve)
                      (remhash observation che-tool-pr-state--thread-observations)
                      (should-error (che-approval-guard--adjudication-arguments name prepared)))))
              (when handle (che-tool-caller-cancel-handle handle)))))))))

(ert-deftest che-tool-pr-threads-summary-counts-outdated-and-empty-observations ()
  (let* ((head (make-string 40 ?a))
         (observation `((headRefOid . ,head)
                        (threads . (((isResolved . t) (isOutdated . :json-false))
                                    ((isResolved . :json-false) (isOutdated . t))
                                    ((isResolved . :json-false) (isOutdated . :json-false)))))))
    (should (equal `((headRefOid . ,head) (threadCount . 3)
                     (resolvedCount . 1) (unresolvedCount . 2))
                   (che-tool-pr-state--thread-summary observation)))
    (should (equal `((headRefOid . ,head) (threadCount . 0)
                     (resolvedCount . 0) (unresolvedCount . 0))
                   (che-tool-pr-state--thread-summary `((headRefOid . ,head) (threads)))))))

(ert-deftest che-tool-pr-threads-membership-refusals-distinguish-causes ()
  (let ((che-tool-pr-state--thread-observations (make-hash-table :test #'equal))
        (plan '((proposal . (("observationId" . "observed") ("threadId" . "thread"))))))
    (cl-letf (((symbol-function 'float-time) (lambda (&rest _) 1000))
              ((symbol-function 'che-tool-pr-state--thread-scope) (lambda (_) "scope")))
      (dolist (case '((nil . "Thread observation absent or consumed")
                      ((:time 399 :scope "scope" :unresolved ("thread")) . "Thread observation stale")
                      ((:time 1001 :scope "scope" :unresolved ("thread")) . "Thread observation stale")
                      ((:time 1000 :scope "foreign" :unresolved ("thread")) . "Thread observation scope differs")
                      ((:time 1000 :scope "scope" :unresolved ("other")) . "Thread is not an observed unresolved member")))
        (clrhash che-tool-pr-state--thread-observations)
        (when (car case) (puthash "observed" (car case) che-tool-pr-state--thread-observations))
        (let ((reason (condition-case err
                          (progn (che-tool-pr-state--thread-member plan) nil)
                        (error (error-message-string err)))))
          (should (equal reason (cdr case))))))))

(provide 'test-che-tool-pr-threads)
