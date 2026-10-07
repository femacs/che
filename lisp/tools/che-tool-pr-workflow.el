;;; che-tool-pr-workflow.el --- Scoped observed workflow replay -*- lexical-binding: t -*-
(require 'che-tool-pr)
(declare-function che-tool-pr-state--fields "che-tool-pr-state" (data keys))
(declare-function che-tool-pr-state--string "che-tool-pr-state" (value maximum))
(declare-function che-tool-pr-state--thread-scope "che-tool-pr-state" (plan))

(defvar che-tool-pr-workflow--observations (make-hash-table :test #'equal))
(defvar che-tool-pr-workflow--sequence 0)

(defconst che-tool-pr-workflow--projection
  "{id,workflowId:.workflow_id,name,path,event,headSha:.head_sha,headBranch:.head_branch,status,conclusion,attempt:.run_attempt,repository:.repository.full_name,headRepository:.head_repository.full_name,pullRequests:[(.pull_requests // [])[]|{number,headSha:.head.sha,headRef:.head.ref,headRepository:.head.repo.url,baseRef:.base.ref,baseRepository:.base.repo.url}]}")

(defun che-tool-pr-workflow--positive (value)
  "Require VALUE to be a positive exact JSON integer."
  (unless (and (integerp value) (<= 1 value 9007199254740991))
    (error "Invalid workflow integer"))
  value)

(defun che-tool-pr-workflow--path (path)
  "Require one bounded literal workflow PATH."
  (unless (and (stringp path) (<= (length path) 256)
               (string-match-p "\\`\\.github/workflows/[A-Za-z0-9_-][A-Za-z0-9_.-]*\\.ya?ml\\'" path)
               (not (string-match-p "\\.\\." path)))
    (error "Invalid workflow path"))
  path)

(defun che-tool-pr-workflow--validate-binding (args)
  "Validate explicit workflow binding without inferring an upstream PR."
  (let ((binding (che-tool-vcs--argument args "runBinding")))
    (unless (member binding '(nil "owned-pr" "repository"))
      (error "Invalid workflow binding"))
    (if (equal binding "repository")
        (progn
          (che-tool-vcs-publish--oid (che-tool-vcs--argument args "runHead"))
          (che-tool-pr-state--string (che-tool-vcs--argument args "runBranch") 512))
      (when (or (assoc-string "runHead" args) (assoc-string "runBranch" args))
        (error "Repository run identity requires repository binding")))))

(defun che-tool-pr-workflow--scope (plan)
  "Return immutable complete PLAN scope for the observed run."
  (let ((proposal (alist-get 'proposal plan)))
    (json-encode (list (che-tool-pr-state--thread-scope plan)
                       (che-tool-vcs--argument proposal "runId")
                       (che-tool-vcs--argument proposal "workflowPath")
                       (or (che-tool-vcs--argument proposal "runBinding") "owned-pr")
                       (che-tool-vcs--argument proposal "runHead")
                       (che-tool-vcs--argument proposal "runBranch")))))

(defun che-tool-pr-workflow--member (plan)
  "Validate PLAN's actual replay membership and return its detached observation."
  (let* ((proposal (alist-get 'proposal plan))
         (id (che-tool-vcs--argument proposal "observationId"))
         (record (gethash id che-tool-pr-workflow--observations)))
    (unless (and record (<= 0 (- (float-time) (plist-get record :time)))
                 (< (- (float-time) (plist-get record :time)) 600)
                 (equal (plist-get record :scope) (che-tool-pr-workflow--scope plan))
                 (= (plist-get record :attempt) (che-tool-vcs--argument proposal "expectedAttempt")))
      (error "Workflow observation is absent, stale, foreign or another attempt"))
    (json-parse-string (plist-get record :data) :object-type 'alist :array-type 'array
                       :null-object nil)))

(defun che-tool-pr-workflow--remember (plan data)
  "Issue membership only for a completed matching explicit run binding."
  (when (and (equal (alist-get 'status data) "completed")
             (equal (alist-get 'event data)
                    (if (equal (che-tool-vcs--argument (alist-get 'proposal plan) "runBinding")
                               "repository") "workflow_run" "pull_request_target")))
    (when (>= (hash-table-count che-tool-pr-workflow--observations) 32)
      (let (oldest oldest-time)
        (maphash (lambda (key record)
                   (when (or (null oldest-time) (< (plist-get record :time) oldest-time))
                     (setq oldest key oldest-time (plist-get record :time))))
                 che-tool-pr-workflow--observations)
        (remhash oldest che-tool-pr-workflow--observations)))
    (let ((id (secure-hash 'sha256 (format "%s:%s:%s" (float-time)
                                          (cl-incf che-tool-pr-workflow--sequence) (random)))))
      (puthash id (list :time (float-time) :scope (che-tool-pr-workflow--scope plan)
                        :attempt (alist-get 'attempt data) :data (json-encode data))
               che-tool-pr-workflow--observations)
      id)))

(defun che-tool-pr-workflow--argv (plan)
  "Return exactly one GET or POST for PLAN; never accept a caller command."
  (let* ((proposal (alist-get 'proposal plan))
         (path (format "repos/%s/actions/runs/%d" (alist-get 'repository plan)
                       (che-tool-vcs--argument proposal "runId"))))
    (if (equal (alist-get 'tool plan) "pr_workflow_rerun")
        (list "gh" "api" "--method" "POST" (concat path "/rerun") "--include")
      (list "gh" "api" "--method" "GET" path "--jq" che-tool-pr-workflow--projection))))

(defun che-tool-pr-workflow--data (text)
  "Validate bounded projected run TEXT, without trusting any displayed string."
  (let ((data (json-parse-string text :object-type 'alist :array-type 'array :null-object nil)))
    (che-tool-pr-state--fields data '(id workflowId name path event headSha headBranch status
                                       conclusion attempt repository headRepository pullRequests))
    (dolist (key '(id workflowId attempt)) (che-tool-pr-workflow--positive (alist-get key data)))
    (dolist (key '(name event headBranch repository headRepository))
      (che-tool-pr-state--string (alist-get key data) 512))
    (che-tool-pr-workflow--path (alist-get 'path data))
    (che-tool-vcs-publish--oid (alist-get 'headSha data))
    (unless (and (member (alist-get 'status data)
                        '("requested" "queued" "in_progress" "completed" "waiting" "pending"))
                 (member (alist-get 'conclusion data)
                         '(nil "action_required" "timed_out" "cancelled" "failure" "success"
                               "neutral" "skipped" "startup_failure" "stale")))
      (error "Invalid workflow state"))
    (let ((prs (alist-get 'pullRequests data)) seen)
      (unless (and (vectorp prs) (<= (length prs) 100)) (error "Invalid associated PR array"))
      (seq-doseq (pr prs)
        (che-tool-pr-state--fields pr '(number headSha headRef headRepository baseRef baseRepository))
        (let ((number (che-tool-pr-workflow--positive (alist-get 'number pr))))
          (when (member number seen) (error "Duplicate associated PR")) (push number seen))
        (che-tool-vcs-publish--oid (alist-get 'headSha pr))
        (dolist (key '(headRef headRepository baseRef baseRepository))
          (che-tool-pr-state--string (alist-get key pr) 512))))
    data))

(defun che-tool-pr-workflow--matches-p (plan data)
  "Bind DATA to PLAN's canonical run and actual associated PR/head/base identities."
  (let* ((proposal (alist-get 'proposal plan))
         (repo (alist-get 'repository plan))
         (api-repo (concat "https://api.github.com/repos/" repo))
         (repository-binding (equal (che-tool-vcs--argument proposal "runBinding") "repository"))
         (head (che-tool-vcs--argument proposal (if repository-binding "runHead" "expectedHead")))
         (branch (che-tool-vcs--argument proposal (if repository-binding "runBranch" "branch")))
         (remote (che-tool-vcs--argument proposal "remote")))
    (and (= (alist-get 'id data) (che-tool-vcs--argument proposal "runId"))
         (equal (alist-get 'path data) (che-tool-vcs--argument proposal "workflowPath"))
         (equal (alist-get 'repository data) repo) (equal (alist-get 'headRepository data) repo)
         (equal (alist-get 'headSha data) head) (equal (alist-get 'headBranch data) branch)
         (if repository-binding
             (and (equal (alist-get 'event data) "workflow_run")
                  (equal (concat "refs/remotes/" remote "/" branch)
                         (alist-get 'defaultRef (alist-get 'facts plan))))
           (= 1 (seq-count
               (lambda (pr)
                 (and (= (alist-get 'number pr) (che-tool-vcs--argument proposal "number"))
                      (equal (alist-get 'headSha pr) head) (equal (alist-get 'headRef pr) branch)
                      (equal (alist-get 'headRepository pr) api-repo)
                      (equal (alist-get 'baseRepository pr) api-repo)
                      (equal (concat "refs/remotes/" remote "/" (alist-get 'baseRef pr))
                             (alist-get 'defaultRef (alist-get 'facts plan)))))
               (alist-get 'pullRequests data)))))))

(defun che-tool-pr-workflow--ack (text)
  "Require the fixed replay endpoint's HTTP201 acknowledgement in TEXT."
  (unless (string-match-p "\\`HTTP/[0-9.]+ 201\\(?:[ \r\n]\\|\\'\\)" text)
    (error "Workflow replay acknowledgement differs")))

(provide 'che-tool-pr-workflow)
