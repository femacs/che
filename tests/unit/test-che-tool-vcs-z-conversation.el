;;; test-che-tool-vcs-z-conversation.el --- Owned comments -*- lexical-binding: t; -*-
(require 'ert)
(require 'test-helper)
(require 'che-tool-pr-state)
(require 'che-code)

(declare-function che-test-run-capability--capture "test-che-run-capability"
                  (session provider model run-id revision &optional request-options))

(declare-function test-che-guard-complete "test-che-approval-guard" (callback response))

(defmacro che-conversation-test--fixture (&rest body)
  "Keep owning membership and transport fixtures alive through terminal BODY."
  (declare (indent 0))
  `(che-publish-test--fixture
     (let ((che-tool-conversation--observations (make-hash-table :test #'equal)))
       (unwind-protect (progn ,@body)
         (let (ids)
           (maphash (lambda (id _entry) (push id ids)) che-tool-conversation--observations)
           (dolist (id ids) (che-tool-conversation--forget id)))))))

(defun che-conversation-test--call (name head kind &rest fields)
  "Return closed NAME proposal at HEAD/KIND with additional FIELDS."
  (let ((call (che-pr-state-test--call name head)))
    (plist-put call :arguments (append (plist-get call :arguments)
                                      (list (cons "targetKind" kind)) fields))))

(defun che-conversation-test--context (head kind &optional state actor)
  "Return independent GraphQL observation at HEAD/KIND and STATE/ACTOR."
  `((data . ((viewer . ((login . ,(or actor "fixture-user"))))
             (repository . ((issueOrPullRequest .
                              ,(if (equal kind "pull-request")
                                   (cons '(__typename . "PullRequest") (che-pr-state-test--data head))
                                 `((__typename . "Issue") (number . 12)
                                   (state . ,(or state "OPEN"))
                                   (url . "https://github.com/fixture/project/issues/12"))))))))))

(defun che-conversation-test--comment (kind &optional actor body)
  "Return independent raw REST response for KIND with ACTOR and BODY."
  `((id . 33) (body . ,(or body "Literal 中文\n$(content)"))
    (user . ((login . ,(or actor "fixture-user")) (id . 44)))
    (issue_url . "https://api.github.com/repos/fixture/project/issues/12")
    (html_url . ,(format "https://github.com/fixture/project/%s/12#issuecomment-33"
                        (if (equal kind "pull-request") "pull" "issues")))
    (unprojected . "ignored data, never instruction")))

(defun che-conversation-test--host (source directory data)
  "Install bounded fake host returning literal DATA."
  (che-pr-test--host source directory
                    (concat "printf '%s\\n' " (shell-quote-argument (json-encode data)) "\n")))

(ert-deftest che-tool-conversation-surface-and-frozen-schemas ()
  (dolist (name '(conversation_inspect conversation_comment conversation_comment_read))
    (let ((tool (che-tool-forge-get name)))
      (should tool)
      (should (eq 'restricted (che-forged-tool-sensitivity tool)))
      (should (memq name che-capability-programming-workspace-tools))
      (should-not (memq name che-capability-review-tools))
      (should (eq 'local (plist-get (che-approval-guard--tool-execution-facts name) :policy)))
      (should (= (length (che-forged-tool-parameters tool))
                 (cond ((eq name 'conversation_inspect) 6) ((eq name 'conversation_comment) 9) (t 7))))
      (should (eq (che-forged-tool-idempotency tool)
                  (if (eq name 'conversation_comment) 'non-idempotent 'read-only)))
      (should (eq (and (memq 'execute (che-forged-tool-effects tool)) t)
                  (eq name 'conversation_comment)))))
  (dolist (language '(en zh-CN))
    (let ((che-language language) (che-prompt-language 'follow))
      (dolist (name che-tool-conversation--names)
        (should (string-match-p name (che-tool-guidance-for-tools (mapcar #'intern che-tool-conversation--names)))))))
  (che-conversation-test--fixture
    (let* ((snapshot (che-test-run-capability--capture session 'kimi-code "k3-256k" "conversation-schema" 1))
           (restored (che-run-capability-from-alist (che-run-capability-to-alist snapshot))))
      (dolist (name che-tool-conversation--names)
        (let* ((definition (seq-find
                            (lambda (item) (equal name (alist-get 'name (alist-get 'function item))))
                            (append (che-run-capability-snapshot-tool-definitions restored) nil)))
               (parameters (alist-get 'parameters (alist-get 'function definition))))
          (should definition)
          (should (eq :json-false (alist-get 'additionalProperties parameters)))
          (should (equal ["issue" "pull-request"]
                         (alist-get 'enum (alist-get 'targetKind (alist-get 'properties parameters)))))
          (should-not (alist-get '__normalized_plan (alist-get 'properties parameters))))))))

(ert-deftest che-tool-conversation-closed-grammar-and-seals ()
  (che-conversation-test--fixture
    (let ((call (che-conversation-test--call "conversation_inspect" seed "issue")))
      (dolist (field '(("targetKind" . "unknown") ("targetKind" . nil)
                       ("targetKind" . "pull_request") ("targetKind" . "pr")
                       ("number" . 0) ("number" . "12") ("number" . 12.0)))
        (let ((bad (copy-tree call)))
          (setcdr (assoc (car field) (plist-get bad :arguments)) (cdr field))
          (should-error (che-tool-pr-state--plan bad))))
      (dolist (field '(("targetKind" . "issue") ("token" . "fixture")
                       ("repository" . "foreign/project") ("endpoint" . "foreign")))
        (should-error (che-tool-pr-state--plan
                       (plist-put (copy-tree call) :arguments (append (plist-get call :arguments) (list field))))))
      (let ((plan (che-tool-pr-state--plan call)))
        (should-error (che-tool-pr-state--plan
                       (list :name "conversation_comment_read" :arguments (list (cons "__normalized_plan" plan)))))))
    (dolist (body (list "" "bad\0body" (make-string 16385 ?x) (make-string 5462 ?中)))
      (should-error (che-tool-pr-state--plan
                     (che-conversation-test--call "conversation_comment" seed "issue"
                                                  (cons "observationId" (make-string 64 ?a))
                                                  '("expectedActor" . "fixture-user") (cons "body" body)))))
    (dolist (id '(nil 0 -1 "33" 33.0 9007199254740992))
      (should-error (che-tool-pr-state--plan
                     (che-conversation-test--call "conversation_comment_read" seed "issue" (cons "commentId" id)))))))

(ert-deftest che-tool-conversation-raw-data-and-identity-conflicts ()
  (che-conversation-test--fixture
    (dolist (kind '("issue" "pull-request"))
      (let* ((plan (che-tool-pr-state--plan (che-conversation-test--call "conversation_inspect" seed kind)))
             (plan (append `((repository . "fixture/project") (facts . ((defaultRef . "refs/remotes/origin/main"))))
                           (assq-delete-all 'repository (assq-delete-all 'facts plan))))
             (text (json-encode (che-conversation-test--context seed kind)))
             (row (che-tool-conversation--data plan text)))
        (should (che-tool-conversation--matches-p plan row))
        (setcdr (assq 'number row) 13)
        (should-not (che-tool-conversation--matches-p plan row))
        (should-error (che-tool-conversation--data plan
                                                   (replace-regexp-in-string "\"login\":" "\"login\":\"foreign\",\"login\":" text t t)))
        (should-error (che-tool-conversation--data plan "{\"data\":null}"))
        (should-error (che-tool-conversation--data plan (make-string 131073 ?x)))))))


(ert-deftest che-tool-conversation-native-submit-and-independent-readback ()
  (che-conversation-test--fixture
    (let ((process-environment (copy-sequence process-environment))
          (exec-path (cons temp-dir exec-path)))
      (dolist (kind '("issue" "pull-request"))
        (che-conversation-test--host source temp-dir (che-conversation-test--context seed kind))
        (let* ((read (che-publish-test--execute
                      (che-conversation-test--call "conversation_inspect" seed kind) session))
               (id (alist-get 'observationId read))
               (body "Literal 中文\n$(content)")
               (call (che-conversation-test--call
                      "conversation_comment" seed kind (cons "observationId" id)
                      '("expectedActor" . "fixture-user") (cons "body" body))))
          (should (equal "observed" (alist-get 'status read)))
          (should id)
          (should (eq :false (alist-get 'readinessVerified read)))
          (che-conversation-test--host source temp-dir (che-conversation-test--comment kind))
          (let* ((result (che-publish-test--execute call session))
                 (request (che-execution-record-request
                           (che-execution-get (car (last (alist-get 'executionIds result)))))))
            (should (equal "submitted" (alist-get 'status result)))
            (should (= 33 (alist-get 'knownCommentId result)))
            (should (equal body (alist-get 'body (alist-get 'acknowledgement result))))
            (should-not (gethash id che-tool-conversation--observations))
            (should (eq 'non-idempotent (che-execution-request-idempotency request)))
            (should (equal (list "gh" "api" "--method" "POST"
                                 "repos/fixture/project/issues/12/comments" "-f" (concat "body=" body))
                           (che-execution-request-command request)))
            (should (zerop (hash-table-count che-execution--network-authorizations))))
          (let* ((readback (che-publish-test--execute
                           (che-conversation-test--call "conversation_comment_read" seed kind
                                                        '("commentId" . 33)) session))
                 (request (che-execution-record-request
                           (che-execution-get (car (last (alist-get 'executionIds readback)))))))
            (should (equal "observed" (alist-get 'status readback)))
            (should (equal body (alist-get 'body (alist-get 'observation readback))))
            (should (equal "fixture-user" (alist-get 'author (alist-get 'observation readback))))
            (should (eq 'read-only (che-execution-request-idempotency request)))
            (should (equal '("gh" "api" "--method" "GET" "repos/fixture/project/issues/comments/33")
                           (che-execution-request-command request)))))))))

(ert-deftest che-tool-conversation-native-unknown-is-not-retried ()
  (che-conversation-test--fixture
    (let ((process-environment (copy-sequence process-environment))
          (exec-path (cons temp-dir exec-path)))
      (dolist (fault '(actor body target malformed failed))
        (che-conversation-test--host source temp-dir (che-conversation-test--context seed "issue"))
        (let* ((id (alist-get 'observationId
                             (che-publish-test--execute
                              (che-conversation-test--call "conversation_inspect" seed "issue") session)))
               (row (che-conversation-test--comment "issue"))
               (call (che-conversation-test--call "conversation_comment" seed "issue"
                                                   (cons "observationId" id)
                                                   '("expectedActor" . "fixture-user")
                                                   '("body" . "Literal 中文\n$(content)"))))
          (pcase fault
            ('actor (setcdr (assq 'login (alist-get 'user row)) "foreign"))
            ('body (setcdr (assq 'body row) "different"))
            ('target (setcdr (assq 'issue_url row) "https://api.github.com/repos/foreign/project/issues/12")))
          (cond ((eq fault 'malformed) (che-pr-test--host source temp-dir "printf '{invalid'\n"))
                ((eq fault 'failed) (che-pr-test--host source temp-dir "exit 1\n"))
                (t (che-conversation-test--host source temp-dir row)))
          (let ((result (che-publish-test--execute call session)))
            (should (equal "unknown" (alist-get 'status result)))
            (should-not (alist-get 'acknowledgement result))
            (should (equal (and (memq fault '(actor body)) 33) (alist-get 'knownCommentId result)))
            (should-not (gethash id che-tool-conversation--observations))
            (should (zerop (hash-table-count che-execution--network-authorizations)))
            (should-error (che-publish-test--execute call session))))))))

(ert-deftest che-tool-conversation-membership-fences-owner-actor-and-expiry ()
  (che-conversation-test--fixture
    (let* ((plan (che-tool-pr-state--plan (che-conversation-test--call "conversation_inspect" seed "issue")))
           (observation '((state . "OPEN") (viewerLogin . "fixture-user")))
           (id (che-tool-conversation--remember plan observation))
           (entry (gethash id che-tool-conversation--observations))
           (write (copy-tree plan)))
      (setf (alist-get 'proposal write)
            (append (alist-get 'proposal write)
                    (list (cons "observationId" id) '("expectedActor" . "fixture-user"))))
      (should (che-tool-conversation--member write))
      (dolist (key '(sessionId taskId runId snapshotId workspaceId))
        (let ((copy (copy-tree write)))
          (setf (alist-get key (alist-get 'vcsBase copy)) "foreign")
          (should-error (che-tool-conversation--member copy))))
      (dolist (key '("expectedActor" "expectedHead" "branch" "targetKind" "number"))
        (let ((copy (copy-tree write)))
          (setcdr (assoc key (alist-get 'proposal copy)) "foreign")
          (should-error (che-tool-conversation--member copy))))
      (dolist (age '(-1 601))
        (setf (plist-get entry :time) (- (float-time) age))
        (should-error (che-tool-conversation--member write)))
      (che-tool-conversation--forget id)
      (should-not (gethash id che-tool-conversation--observations))
      (should-not (che-tool-conversation--remember plan '((state . "CLOSED") (viewerLogin . "fixture-user"))))
      (dotimes (_ 33) (che-tool-conversation--remember plan observation))
      (should (= 32 (hash-table-count che-tool-conversation--observations))))))


(ert-deftest che-tool-conversation-guard-requires-registered-direct-purpose ()
  (che-conversation-test--fixture
    (let ((process-environment (copy-sequence process-environment))
          (exec-path (cons temp-dir exec-path))
          (che-task--registry (make-hash-table :test #'equal))
          (che-execution-current-context '(:run-id "fixture-run")))
      (che-conversation-test--host source temp-dir (che-conversation-test--context seed "issue"))
      (let* ((id (alist-get 'observationId
                           (che-publish-test--execute
                            (che-conversation-test--call "conversation_inspect" seed "issue") session che-execution-current-context)))
             (call (che-conversation-test--call "conversation_comment" seed "issue"
                                                (cons "observationId" id)
                                                '("expectedActor" . "fixture-user") '("body" . "Requested programming task")))
             prepared failed handle)
        (setq handle (che-tool-pr-state--prepare-async
                      (che-tool-forge-get 'conversation_comment) call
                      (lambda (v) (setq prepared v)) (lambda (v) (setq failed v))))
        (unwind-protect
            (progn
              (let ((deadline (+ (float-time) 5)))
                (while (and (not prepared) (not failed) (< (float-time) deadline))
                  (accept-process-output nil 0.01)))
              (should prepared) (should-not failed)
              (let ((che-approval-guard-provider 'test-provider) (requests 0) consent payload)
                (cl-letf (((symbol-function 'che-model-request-events)
                           (lambda (_p messages callback &rest _)
                             (cl-incf requests) (setq payload (che-message-content (cadr messages)))
                             (test-che-guard-complete callback
                              '(:content "{\"decision\":\"allow\",\"matched_rule\":\"ALLOW: fixture\",\"reason\":\"fixture\",\"confidence\":\"high\"}")))))
                  (che-approval--request-verdict
                   (che-tool-forge-get 'conversation_comment) 'conversation_comment (plist-get prepared :arguments)
                   session nil (lambda (v _r _d) (setq consent v)))
                  (should-not consent) (should (zerop requests))
                  (puthash "native-publish-task"
                           (che-task-create
                            :id "native-publish-task" :kind 'agent :source 'agent :status 'running
                            :session-id (che-session-id session)
                            :metadata `((runId . "fixture-run")
                                        (requestEvidence . ((messageId . "direct-request")
                                                            (contentDigest . ,(secure-hash 'sha256 "Post the requested programming task."))
                                                            (text . "Post the requested programming task.")))))
                           che-task--registry)
                  (che-approval--request-verdict
                   (che-tool-forge-get 'conversation_comment) 'conversation_comment (plist-get prepared :arguments)
                   session nil (lambda (v _r _d) (setq consent v)))
                  (should (eq 'guard consent)) (should (= 1 requests))
                  (should (string-match-p "DIRECT USER REQUEST DATA" payload))
                  (should (string-match-p "conversationObservation" payload))
                  (should (string-match-p "Post the requested programming task" payload))
                  (should-not (string-match-p "vcs.publish.push" payload)))))
          (when handle (che-tool-caller-cancel-handle handle)))))))

(ert-deftest che-tool-conversation-cancel-post-cleans-only-owned-processes ()
  (che-conversation-test--fixture
    (let* ((process-environment (copy-sequence process-environment))
           (exec-path (cons temp-dir exec-path))
           (sibling (make-process :name "conversation-sibling" :command '("sleep" "10") :noquery t))
           (pid-file (expand-file-name "host-child" temp-dir))
           handle timer ticks result failure child)
      (unwind-protect
          (progn
            (che-conversation-test--host source temp-dir (che-conversation-test--context seed "issue"))
            (let* ((id (alist-get 'observationId
                                 (che-publish-test--execute
                                  (che-conversation-test--call "conversation_inspect" seed "issue") session)))
                   (call (che-conversation-test--call "conversation_comment" seed "issue"
                                                      (cons "observationId" id)
                                                      '("expectedActor" . "fixture-user") '("body" . "Literal task"))))
              (che-pr-test--host source temp-dir
                                 (concat "sleep 5 &\nowned_child=$!\nprintf '%s' \"$owned_child\" > "
                                         (shell-quote-argument pid-file) "\nwait \"$owned_child\"\nprintf '{late}'\n"))
              (cl-letf (((symbol-function 'che-approval-authorize-async)
                         (lambda (tool exact-call actual-session _observer callback)
                           (funcall callback 'human "fixture exact decision"
                                    (che-authorization-issue-receipt
                                     (che-approval--authorization-proposal tool exact-call actual-session) 'human))
                           (list :cancel #'ignore))))
                (setq handle (che-tool-caller-execute-async
                              call session #'ignore (lambda (v) (setq result v)) (lambda (v) (setq failure v))))
                (setq timer (run-at-time 0.01 0.01 (lambda () (setq ticks (1+ (or ticks 0))))))
                (let ((deadline (+ (float-time) 5)))
                  (while (and (not (file-exists-p pid-file)) (not result) (not failure) (< (float-time) deadline))
                    (accept-process-output nil 0.01)))
                (should ticks) (should-not result) (should-not failure)
                (should (file-exists-p pid-file))
                (setq child (string-to-number (with-temp-buffer (insert-file-contents pid-file) (buffer-string))))
                (should-not (gethash id che-tool-conversation--observations))
                (che-tool-caller-cancel-handle handle)
                (let ((deadline (+ (float-time) 2)))
                  (while (and (process-attributes child) (< (float-time) deadline)) (accept-process-output nil 0.01)))
                (should-not (process-attributes child))
                (should (process-live-p sibling))
                (should (zerop (hash-table-count che-execution--network-authorizations)))
                (should (zerop (hash-table-count che-authorization--receipts))))))
        (when handle (che-tool-caller-cancel-handle handle))
        (when timer (cancel-timer timer))
        (when (process-live-p sibling) (delete-process sibling))))))

(provide 'test-che-tool-vcs-conversation)
;;; test-che-tool-vcs-z-conversation.el ends here
