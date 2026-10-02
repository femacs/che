;;; che-tool-pr.el --- Owned pull request creation -*- lexical-binding: t; -*-

(require 'che-tool-vcs-publish)

(defun che-tool-pr--repository (text)
  "Parse one canonical GitHub repository from native push URL TEXT."
  (let ((url (string-trim text)))
    (unless (string-match
             "\\`\\(?:git@github\\.com:\\|https://github\\.com/\\)\\([A-Za-z0-9_-]+/[A-Za-z0-9_.-]+\\)\\'"
             url)
      (error "Pull request requires one canonical GitHub remote"))
    (let ((repository (string-remove-suffix ".git" (match-string 1 url))))
      (unless (and (<= (length repository) 200)
                   (string-match-p "\\`[A-Za-z0-9_-]+/[A-Za-z0-9_.-]+\\'" repository)
                   (not (string-match-p "\\(?:/\\|\\`\\)\\.\\.?\\'" repository)))
        (error "Invalid hosted repository"))
      repository)))

(defun che-tool-pr--base (args)
  "Reconstruct closed ARGS and native VCS ownership."
  (let ((fields '("workspaceId" "expectedHead" "remote" "branch" "base" "title" "body" "draft")))
    (che-tool-vcs--check-fields args fields)
    (unless (= (length args) (length fields)) (error "Missing pull request fields"))
    (let* ((title (che-tool-vcs--argument args "title"))
           (body (che-tool-vcs--argument args "body"))
           (draft (che-tool-vcs--argument args "draft"))
           (base (che-tool-vcs-publish--branch (che-tool-vcs--argument args "base")))
           (inner (che-tool-vcs-publish--base
                   (append '(("operation" . "push"))
                           (mapcar (lambda (key) (cons key (che-tool-vcs--argument args key)))
                                   '("workspaceId" "expectedHead" "remote" "branch"))))))
      (unless (and (stringp title) (<= 1 (string-bytes title) 256)
                   (stringp body) (<= (string-bytes body) 8192)
                   (not (string-match-p "[\0\r\n]" title))
                   (not (string-match-p "\0" body))
                   (memq draft '(t :json-false)))
        (error "Pull request requires bounded literal metadata and explicit boolean"))
      (list (cons 'operation "pr.create") (cons 'proposal (copy-tree args))
            (cons 'vcsBase inner) (cons 'base base)))))

(defun che-tool-pr--seal (base facts repository)
  "Seal BASE with native FACTS and REPOSITORY."
  (let ((plan (append base (list (cons 'facts facts) (cons 'repository repository)))))
    (append plan (list (cons 'digest (che-tool-vcs--digest plan))))))

(defun che-tool-pr--plan (call)
  "Validate normalized CALL against its complete reconstructed identity."
  (let* ((args (plist-get call :arguments))
         (prepared (che-tool-vcs--argument args "__normalized_plan")))
    (if (null prepared)
        (che-tool-pr--seal (che-tool-pr--base args) nil nil)
      (che-tool-vcs--check-fields args '("__normalized_plan"))
      (unless (= 1 (length args)) (error "Mixed pull request arguments"))
      (let* ((base (che-tool-pr--base (alist-get 'proposal prepared)))
             (facts (alist-get 'facts prepared))
             (repository (alist-get 'repository prepared))
             (expected (che-tool-pr--seal base facts repository)))
        (if facts
            (progn
              (che-tool-vcs-publish--plan
               (list :arguments (list (cons "__normalized_plan"
                                           (che-tool-vcs-publish--seal
                                            (alist-get 'vcsBase base) facts)))))
              (unless (and (stringp repository)
                           (equal repository (che-tool-pr--repository
                                              (concat "https://github.com/" repository))))
                (error "Pull request repository identity differs"))
              (unless (equal (alist-get 'defaultRef facts)
                             (concat "refs/remotes/"
                                     (che-tool-vcs--argument (alist-get 'proposal base) "remote")
                                     "/" (alist-get 'base base)))
                (error "Pull request default base differs")))
          (when repository (error "Unobserved repository")))
        (unless (equal expected prepared) (error "Pull request identity or digest changed"))
        expected))))

(defun che-tool-pr--inner (plan)
  "Return the sealed native VCS observation plan inside PLAN."
  (che-tool-vcs-publish--seal (alist-get 'vcsBase plan) (alist-get 'facts plan)))

(defun che-tool-pr--prepare (tool call)
  "Normalize TOOL and CALL before async observation and exact approval."
  (let ((derived (copy-che-forged-tool tool)) (plan (che-tool-pr--plan call)))
    (setf (che-forged-tool-parameters derived)
          '((:name "__normalized_plan" :type "object" :required t)))
    (list :tool derived :call (list :id (plist-get call :id) :name "pr_publish"
                                   :arguments (list (cons "__normalized_plan" plan))))))

(defun che-tool-pr--resources (call)
  "Return the native owned exclusive resources for CALL."
  (che-tool-vcs-publish--resources
   (list :arguments (list (cons "__normalized_plan" (che-tool-pr--inner (che-tool-pr--plan call)))))))

(defun che-tool-pr--repository-step (plan receive)
  "Return the native repository observation step for PLAN and RECEIVE."
  (che-tool-vcs-publish--step
   "observe-hosted-repository"
   (list "remote" "get-url" "--push" "--all"
         (che-tool-vcs--argument (alist-get 'proposal plan) "remote"))
   (lambda (text) (funcall receive (che-tool-pr--repository text)))))

(defun che-tool-pr--prepare-async (_tool call success failure)
  "Asynchronously observe exact native ownership and hosted identity for CALL."
  (let* ((plan (che-tool-pr--plan call)) facts repository)
    (che-tool-vcs-publish--pipeline
     (che-tool-pr--inner plan)
     (append (che-tool-vcs-publish--observations
              (che-tool-pr--inner plan) (lambda (value) (setq facts value)))
             (list (che-tool-pr--repository-step plan (lambda (value) (setq repository value)))))
     (lambda (_ids)
       (condition-case err
           (let ((final (list :id (plist-get call :id) :name "pr_publish"
                              :arguments (list (cons "__normalized_plan"
                                                     (che-tool-pr--seal
                                                      (che-tool-pr--base (alist-get 'proposal plan))
                                                      facts repository))))))
             (che-tool-pr--plan final)
             (funcall success final))
         (error (funcall failure (error-message-string err)))))
     (lambda (phase reason _ids)
       (funcall failure (format "Pull request preparation refused at %s: %s" phase reason))))))

(defun che-tool-pr--argv (plan)
  "Return fixed literal hosting argv for PLAN; explicit head cannot push/fork."
  (let ((proposal (alist-get 'proposal plan)))
    (append (list "gh" "pr" "create" "--repo" (alist-get 'repository plan)
                  "--head" (che-tool-vcs--argument proposal "branch")
                  "--base" (alist-get 'base plan)
                  "--title" (che-tool-vcs--argument proposal "title")
                  "--body" (che-tool-vcs--argument proposal "body"))
            (when (eq t (che-tool-vcs--argument proposal "draft")) '("--draft")))))

(defun che-tool-pr--url (plan text)
  "Require TEXT to be one created PR URL in PLAN's exact repository."
  (let ((url (string-trim text)))
    (unless (string-match-p
             (concat "\\`https://github\\.com/"
                     (regexp-quote (alist-get 'repository plan)) "/pull/[1-9][0-9]*\\'") url)
      (error "Unconfirmed pull request URL"))
    url))

(defun che-tool-pr--run-async (arguments success _failure)
  "Create one exactly approved PR from ARGUMENTS without retrying effects."
  (let* ((plan (car arguments)) (inner (che-tool-pr--inner plan))
         (session (che-tool-vcs--state-session))
         (receipt che-approval-current-receipt)
         (call (list :name "pr_publish" :arguments (list (cons "__normalized_plan" plan))))
         request submitted url)
    (cl-labels
        ((result (status phase ids &optional reason)
           (che-authorization-discard-receipt receipt)
           (when request (che-execution--discard-network-authorization request))
           (funcall success (json-encode
                             `((operation . "pr.create") (status . ,status) (phase . ,phase)
                               (reason . ,reason) (url . ,url) (executionIds . ,(vconcat ids))
                               (remoteHeadVerified . :json-false))))))
      (condition-case nil
          (progn
            (unless (and (memq che-approval-consent '(human guard dangerous authorization))
                         (alist-get 'facts plan)) (error "Missing exact consent or observations"))
            (che-tool-pr--plan call)
            (let ((approved (che-approval--authorization-proposal
                             (che-tool-forge-get 'pr_publish) call session)))
              (unless (and (che-authorization-receipt-p receipt)
                           (memq (che-authorization-receipt-consent receipt) '(human guard dangerous authorization))
                           (equal (plist-get approved :resource-set-digest)
                                  (che-authorization-receipt-resource-set-digest receipt))
                           (equal (plist-get approved :command-plan-digest)
                                  (che-authorization-receipt-command-plan-digest receipt))
                           (equal (plist-get approved :repository-id)
                                  (che-authorization-receipt-repository-id receipt)))
                (error "Pull request receipt differs")))
            (setq request
                  (che-execution-request-from-context
                   (che-tool-pr--argv plan) :backend 'local :policy 'local :network t
                   :directory (alist-get 'repositoryRoot inner)
                   :environment (cons "GH_PROMPT_DISABLED=1" (copy-sequence process-environment))
                   :session-id (alist-get 'sessionId inner) :task-id (alist-get 'taskId inner)
                   :timeout che-tool-vcs-publish-timeout :require-process-tree-cleanup t
                   :idempotency 'non-idempotent
                   :metadata '((kind . "native-pr-publication") (phase . "create") (operation . "pr.create"))))
            (che-execution-claim-network-authorization request receipt)
            (che-tool-vcs-publish--pipeline
             inner
             (append
              (che-tool-vcs-publish--observations
               inner (lambda (facts)
                       (unless (equal facts (alist-get 'facts plan)) (error "Native facts changed"))))
              (list (che-tool-pr--repository-step
                     plan (lambda (value)
                            (unless (equal value (alist-get 'repository plan)) (error "Repository changed")))))
              (list (che-tool-vcs-publish--step
                     "signature" (list "verify-commit"
                                       (che-tool-vcs--argument (alist-get 'proposal plan) "expectedHead")) #'ignore)
                    (list "create" (lambda () (setq submitted t) nil)
                          (lambda (text) (setq url (che-tool-pr--url plan text))))))
             (lambda (ids) (result "submitted" "create" ids))
             (lambda (phase reason ids)
               (result (if submitted "unknown" "refused")
                       (if submitted "create" phase) ids reason)) request "create"))
        (error (result "refused" "authority" nil) nil)))))

(che-tool-forge-register
 (make-che-forged-tool
  :id 'pr_publish :name "Publish Pull Request" :language 'elisp :owner 'vcs
  :description "Create a GitHub PR from this owned signed HEAD's already published configured feature upstream. Literal metadata only, exact approval required. Submitted is not remote-head/CI verification; read back before claiming delivery. No merge, push, labels or automatic retry."
  :parameters '((:name "workspaceId" :type "string" :required t)
                (:name "expectedHead" :type "string" :required t)
                (:name "remote" :type "string" :required t)
                (:name "branch" :type "string" :required t)
                (:name "base" :type "string" :required t)
                (:name "title" :type "string" :required t)
                (:name "body" :type "string" :required t)
                (:name "draft" :type "boolean" :required t))
  :sensitivity 'restricted :effects '(read write outbound) :idempotency 'non-idempotent
  :prepare-function #'che-tool-pr--prepare :async-prepare-function #'che-tool-pr--prepare-async
  :async-function #'che-tool-pr--run-async :resource-function #'che-tool-pr--resources :is-active t))

(provide 'che-tool-pr)
;;; che-tool-pr.el ends here
