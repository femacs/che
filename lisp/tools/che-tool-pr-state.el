;;; che-tool-pr-state.el --- Owned hosted PR state -*- lexical-binding: t; -*-

(require 'che-tool-pr)

(defun che-tool-pr-state--base (name args)
  "Reconstruct closed NAME operation and native ownership from ARGS."
  (unless (member name '("pr_inspect" "pr_ready")) (error "Unknown PR state tool"))
  (let ((fields '("workspaceId" "expectedHead" "remote" "branch" "number")))
    (che-tool-vcs--check-fields args fields)
    (unless (= (length args) (length fields)) (error "Missing PR state fields"))
    (let ((number (che-tool-vcs--argument args "number")))
      (unless (and (integerp number) (<= 1 number 2147483647))
        (error "PR state requires one positive number")))
    (list (cons 'operation (if (equal name "pr_inspect") "pr.inspect" "pr.ready"))
          (cons 'tool name) (cons 'proposal (copy-tree args))
          (cons 'vcsBase
                (che-tool-vcs-publish--base
                 (append '(("operation" . "push"))
                         (mapcar (lambda (key) (cons key (che-tool-vcs--argument args key)))
                                 '("workspaceId" "expectedHead" "remote" "branch"))))))))

(defun che-tool-pr-state--plan (call)
  "Validate CALL's complete reconstructed identity and seal."
  (let* ((args (plist-get call :arguments)) (name (plist-get call :name))
         (prepared (che-tool-vcs--argument args "__normalized_plan")))
    (if (null prepared)
        (che-tool-pr--seal (che-tool-pr-state--base name args) nil nil)
      (che-tool-vcs--check-fields args '("__normalized_plan"))
      (unless (= 1 (length args)) (error "Mixed PR state arguments"))
      (let* ((base (che-tool-pr-state--base name (alist-get 'proposal prepared)))
             (facts (alist-get 'facts prepared)) (repository (alist-get 'repository prepared))
             (expected (che-tool-pr--seal base facts repository)))
        (if facts
            (progn
              (che-tool-vcs-publish--plan
               (list :arguments (list (cons "__normalized_plan"
                                           (che-tool-vcs-publish--seal (alist-get 'vcsBase base) facts)))))
              (unless (and (stringp repository)
                           (equal repository (che-tool-pr--repository
                                              (concat "https://github.com/" repository))))
                (error "PR state repository differs")))
          (when repository (error "Unobserved PR state repository")))
        (unless (equal expected prepared) (error "PR state identity or digest changed"))
        expected))))

(defun che-tool-pr-state--prepare (tool call)
  "Normalize TOOL and CALL before local observation and exact consent."
  (let ((derived (copy-che-forged-tool tool)) (plan (che-tool-pr-state--plan call)))
    (unless (equal (symbol-name (che-forged-tool-id tool)) (alist-get 'tool plan))
      (error "PR state tool differs"))
    (setf (che-forged-tool-parameters derived)
          '((:name "__normalized_plan" :type "object" :required t)))
    (list :tool derived :call
          (list :id (plist-get call :id) :name (alist-get 'tool plan)
                :arguments (list (cons "__normalized_plan" plan))))))

(defun che-tool-pr-state--resources (call)
  "Return exclusive native workspace resources for CALL."
  (che-tool-vcs-publish--resources
   (list :arguments (list (cons "__normalized_plan"
                               (che-tool-pr--inner (che-tool-pr-state--plan call)))))))

(defun che-tool-pr-state--observations (plan receive)
  "Observe PLAN locally, requiring the published tracking HEAD to match."
  (let ((proposal (alist-get 'proposal plan)))
    (append (che-tool-vcs-publish--observations (che-tool-pr--inner plan) receive)
            (list (che-tool-vcs-publish--step
                   "observe-published-head"
                   (list "rev-parse" "--verify"
                         (concat "refs/remotes/" (che-tool-vcs--argument proposal "remote")
                                 "/" (che-tool-vcs--argument proposal "branch")))
                   (lambda (text)
                     (unless (equal (string-trim text) (che-tool-vcs--argument proposal "expectedHead"))
                       (error "Published tracking HEAD differs"))))))))

(defun che-tool-pr-state--prepare-async (_tool call success failure)
  "Observe only local native identity before approving CALL."
  (let* ((plan (che-tool-pr-state--plan call)) facts repository)
    (che-tool-vcs-publish--pipeline
     (che-tool-pr--inner plan)
     (append (che-tool-pr-state--observations
              plan (lambda (value) (setq facts value)))
             (list (che-tool-pr--repository-step plan (lambda (value) (setq repository value)))))
     (lambda (_ids)
       (condition-case nil
           (let ((final (list :id (plist-get call :id) :name (alist-get 'tool plan)
                              :arguments
                              (list (cons "__normalized_plan"
                                          (che-tool-pr--seal
                                           (che-tool-pr-state--base (alist-get 'tool plan)
                                                                   (alist-get 'proposal plan))
                                           facts repository))))))
             (che-tool-pr-state--plan final) (funcall success final))
         (error (funcall failure "PR state preparation identity refused"))))
     (lambda (phase _reason _ids)
       (funcall failure (format "PR state preparation refused at %s" phase))))))

(defun che-tool-pr-state--argv (plan)
  "Return the fixed single hosting request for PLAN."
  (append (list "gh" "pr" (if (equal (alist-get 'tool plan) "pr_inspect") "view" "ready")
                (number-to-string (che-tool-vcs--argument (alist-get 'proposal plan) "number"))
                "--repo" (alist-get 'repository plan))
          (when (equal (alist-get 'tool plan) "pr_inspect")
            '("--json" "number,state,isDraft,headRefOid,headRefName,baseRefName,url"))))

(defun che-tool-pr-state--observation (_plan text)
  "Parse bounded hosted TEXT and validate every observation field for PLAN."
  (let* ((data (json-parse-string text :object-type 'alist :array-type 'list
                                  :null-object nil :false-object :json-false))
         (keys '(number state isDraft headRefOid headRefName baseRefName url)))
    (unless (and (listp data) (= (length data) (length keys))
                 (= (length (delete-dups (mapcar #'car data))) (length keys))
                 (seq-every-p (lambda (pair) (memq (car pair) keys)) data)
                 (integerp (alist-get 'number data))
                 (member (alist-get 'state data) '("OPEN" "CLOSED" "MERGED"))
                 (memq (alist-get 'isDraft data) '(t :json-false))
                 (seq-every-p (lambda (key) (let ((v (alist-get key data)))
                                            (and (stringp v) (<= 1 (length v) 512))))
                              '(headRefOid headRefName baseRefName url)))
      (error "Invalid hosted observation"))
    (che-tool-vcs-publish--oid (alist-get 'headRefOid data))
    data))

(defun che-tool-pr-state--matches-p (plan data)
  "Return non-nil when DATA matches every approved PLAN identity."
  (let* ((proposal (alist-get 'proposal plan))
         (number (che-tool-vcs--argument proposal "number"))
         (remote (che-tool-vcs--argument proposal "remote")))
    (and (= number (alist-get 'number data))
         (equal (alist-get 'url data)
                (format "https://github.com/%s/pull/%d" (alist-get 'repository plan) number))
         (equal (alist-get 'headRefOid data) (che-tool-vcs--argument proposal "expectedHead"))
         (equal (alist-get 'headRefName data) (che-tool-vcs--argument proposal "branch"))
         (equal (concat "refs/remotes/" remote "/" (alist-get 'baseRefName data))
                (alist-get 'defaultRef (alist-get 'facts plan))))))

(defun che-tool-pr-state--run-async (arguments success _failure)
  "Execute exactly one approved host request from ARGUMENTS; never retry."
  (let* ((plan (car arguments)) (inner (che-tool-pr--inner plan))
         (name (alist-get 'tool plan)) (inspect (equal name "pr_inspect"))
         (receipt che-approval-current-receipt) (session (che-tool-vcs--state-session))
         (call (list :name name :arguments (list (cons "__normalized_plan" plan))))
         request submitted observation)
    (cl-labels
        ((cleanup ()
           (che-authorization-discard-receipt receipt)
           (when request (che-execution--discard-network-authorization request)))
         (result (status phase ids &optional reason)
           (cleanup)
           (funcall success (json-encode
                             `((operation . ,(alist-get 'operation plan)) (status . ,status)
                               (phase . ,phase) (reason . ,reason)
                               (observation . ,(and (equal status "observed") observation))
                               (executionIds . ,(vconcat ids))
                               (readinessVerified . ,(if (and (equal status "observed")
                                                              (equal (alist-get 'state observation) "OPEN")
                                                              (eq (alist-get 'isDraft observation) :json-false))
                                                         t :json-false)))))))
      (condition-case nil
          (progn
            (unless (and (memq che-approval-consent '(human guard dangerous authorization))
                         (alist-get 'facts plan)) (error "Missing exact PR state authority"))
            (che-tool-pr-state--plan call)
            (let ((approved (che-approval--authorization-proposal (che-tool-forge-get (intern name)) call session)))
              (unless (and (che-authorization-receipt-p receipt)
                           (memq (che-authorization-receipt-consent receipt) '(human guard dangerous authorization))
                           (equal (plist-get approved :resource-set-digest)
                                  (che-authorization-receipt-resource-set-digest receipt))
                           (equal (plist-get approved :command-plan-digest)
                                  (che-authorization-receipt-command-plan-digest receipt))
                           (equal (plist-get approved :repository-id)
                                  (che-authorization-receipt-repository-id receipt)))
                (error "PR state receipt differs")))
            (setq request
                  (che-execution-request-from-context
                   (che-tool-pr-state--argv plan) :backend 'local :policy 'local :network t
                   :directory (alist-get 'repositoryRoot inner)
                   :environment (cons "GH_PROMPT_DISABLED=1" (copy-sequence process-environment))
                   :session-id (alist-get 'sessionId inner) :task-id (alist-get 'taskId inner)
                   :timeout che-tool-vcs-publish-timeout :require-process-tree-cleanup t
                   :idempotency (if inspect 'read-only 'non-idempotent)
                   :metadata `((kind . "native-pr-state") (phase . "host")
                               (operation . ,(alist-get 'operation plan)))))
            (che-execution-claim-network-authorization request receipt)
            (let* ((handle
                    (che-tool-vcs-publish--pipeline
                     inner
                     (append
                      (che-tool-pr-state--observations
                       plan (lambda (facts) (unless (equal facts (alist-get 'facts plan))
                                               (error "Native facts changed"))))
                      (list (che-tool-pr--repository-step
                             plan (lambda (value) (unless (equal value (alist-get 'repository plan))
                                                    (error "Repository changed"))))
                            (che-tool-vcs-publish--step
                             "signature" (list "verify-commit" (che-tool-vcs--argument
                                                                 (alist-get 'proposal plan) "expectedHead")) #'ignore)
                            (list "host" (lambda () (setq submitted t) nil)
                                  (lambda (text) (when inspect
                                                   (setq observation (che-tool-pr-state--observation plan text)))))))
                     (lambda (ids) (result (if inspect
                                              (if (che-tool-pr-state--matches-p plan observation) "observed" "conflict")
                                            "submitted") "host" ids))
                     (lambda (phase reason ids)
                       (result (if (and submitted (not inspect)) "unknown" "refused") phase ids reason))
                     request "host"))
                   (cancel (plist-get handle :cancel)))
              (plist-put handle :cancel (lambda () (funcall cancel) (cleanup)))))
        (error (result "refused" "authority" nil) nil)))))

(dolist (name '(pr_inspect pr_ready))
  (che-tool-forge-register
   (make-che-forged-tool
    :id name :name (if (eq name 'pr_inspect) "Inspect Pull Request" "Ready Pull Request")
    :language 'elisp :owner 'vcs
    :description (if (eq name 'pr_inspect)
                     "Inspect one numbered GitHub PR at this owned signed published feature HEAD. Exact outbound approval; identity drift is conflict. Point-in-time metadata only, no CI or merge authority."
                   "Mark one numbered GitHub PR ready for review. Inspect identity first and read back after submitted. No server SHA CAS; unknown effects require inspection. Exact approval, no retry, merge or reviewers.")
    :parameters '((:name "workspaceId" :type "string" :required t)
                  (:name "expectedHead" :type "string" :required t)
                  (:name "remote" :type "string" :required t)
                  (:name "branch" :type "string" :required t)
                  (:name "number" :type "integer" :required t))
    :sensitivity 'restricted :effects (if (eq name 'pr_inspect) '(read outbound) '(read write outbound))
    :idempotency (if (eq name 'pr_inspect) 'read-only 'non-idempotent)
    :prepare-function #'che-tool-pr-state--prepare :async-prepare-function #'che-tool-pr-state--prepare-async
    :async-function #'che-tool-pr-state--run-async :resource-function #'che-tool-pr-state--resources :is-active t)))

(provide 'che-tool-pr-state)
;;; che-tool-pr-state.el ends here
