;;; che-tool-pr-merge.el --- Owned head-bound merge -*- lexical-binding: t; -*-
(require 'che-tool-pr)

(declare-function che-tool-pr-state--fields "che-tool-pr-state" (data keys))
(declare-function che-tool-pr-state--string "che-tool-pr-state" (value maximum))

(defvar che-tool-pr-merge--observations (make-hash-table :test 'equal))
(defvar che-tool-pr-merge--sequence 0)

(defun che-tool-pr-merge--uuid (value)
  "Require one canonical request UUID VALUE."
  (unless (and (stringp value)
               (string-match-p "\\`[[:xdigit:]]\\{8\\}-[[:xdigit:]]\\{4\\}-[[:xdigit:]]\\{4\\}-[[:xdigit:]]\\{4\\}-[[:xdigit:]]\\{12\\}\\'" value))
    (error "Invalid merge request UUID"))
  value)

(defun che-tool-pr-merge--scope (plan)
  "Return exact immutable membership scope for PLAN."
  (let ((inner (che-tool-pr--inner plan)) (proposal (alist-get 'proposal plan)))
    (list (alist-get 'sessionId inner) (alist-get 'taskId inner) (alist-get 'runId inner)
          (alist-get 'repository plan)
          (mapcar (lambda (key) (che-tool-vcs--argument proposal key))
                  '("workspaceId" "expectedHead" "remote" "branch" "number")))))

(defun che-tool-pr-merge--remember (plan)
  "Retain one successful regular-PR inspection for PLAN."
  (when (>= (hash-table-count che-tool-pr-merge--observations) 32)
    (clrhash che-tool-pr-merge--observations))
  (let ((id (secure-hash 'sha256 (format "%s:%s" (float-time)
                                        (cl-incf che-tool-pr-merge--sequence)))))
    (puthash id (list :time (float-time) :scope (che-tool-pr-merge--scope plan))
             che-tool-pr-merge--observations)
    id))

(defun che-tool-pr-merge--member (plan)
  "Require fresh inspection membership bound to PLAN."
  (let ((entry (gethash (che-tool-vcs--argument (alist-get 'proposal plan) "observationId")
                        che-tool-pr-merge--observations)))
    (unless (and entry (<= 0 (- (float-time) (plist-get entry :time)) 600)
                 (equal (plist-get entry :scope) (che-tool-pr-merge--scope plan)))
      (error "Merge inspection absent, stale or foreign"))))

(defun che-tool-pr-merge--validate (name args)
  "Validate merge-specific closed NAME fields in ARGS."
  (pcase name
    ("pr_merge"
     (che-tool-pr-state--string (che-tool-vcs--argument args "observationId") 256)
     (unless (member (che-tool-vcs--argument args "method") '("merge" "squash"))
       (error "Hosted rebase cannot preserve commit signatures; use merge or squash")))
    ("pr_merge_status" (che-tool-pr-merge--uuid (che-tool-vcs--argument args "requestId")))))

(defun che-tool-pr-merge--argv (plan)
  "Build fixed canonical REST argv for PLAN."
  (let* ((name (alist-get 'tool plan)) (args (alist-get 'proposal plan))
         (endpoint (format "repos/%s/pulls/%d" (alist-get 'repository plan)
                           (che-tool-vcs--argument args "number")))
         (headers '("--hostname" "github.com" "-H" "Accept: application/vnd.github+json"
                    "-H" "X-GitHub-Api-Version: 2026-03-10")))
    (pcase name
      ("pr_merge_inspect"
       (append (list "gh" "api" "--method" "GET" endpoint) headers
               '("--jq" "{number,state:(.state|ascii_upcase),isDraft:.draft,headRefOid:.head.sha,headRefName:.head.ref,baseRefName:.base.ref,url:.html_url,stack:.stack}")))
      ("pr_merge_status"
       (append (list "gh" "api" "--method" "GET"
                     (concat endpoint "/merge-async/" (che-tool-vcs--argument args "requestId"))) headers))
      ("pr_merge"
       (che-tool-pr-merge--validate name args)
       (append (list "gh" "api" "--method" "PUT" (concat endpoint "/merge-async")) headers
               (list "-f" (concat "sha=" (che-tool-vcs--argument args "expectedHead"))
                     "-f" (concat "merge_method=" (che-tool-vcs--argument args "method"))
                     "-f" "merge_action=default" "-F" "bypass_rules=false"))))))

(defun che-tool-pr-merge--inspection (data)
  "Refuse stacked DATA before issuing any merge membership."
  (che-tool-pr-state--fields data '(number state isDraft headRefOid headRefName baseRefName url stack))
  (when (alist-get 'stack data) (error "Stacked PR merge scope is unsupported"))
  (assq-delete-all 'stack data))

(defun che-tool-pr-merge--data (plan text)
  "Validate documented async merge TEXT in PLAN's scope."
  (let* ((data (json-parse-string text :object-type 'alist :null-object nil :false-object :json-false))
         (state (alist-get 'status data)) (details (alist-get 'details data))
         (args (alist-get 'proposal plan)))
    (che-tool-pr-state--fields data '(status details))
    (unless (member state '("pending" "merged" "enqueued" "failed"))
      (error "Invalid merge result status"))
    (if (equal state "pending")
        (progn
          (che-tool-pr-state--fields
           details (append '(message uuid merge_method merge_action expected_head_sha)
                           (when (assq 'bypass_rules details) '(bypass_rules))))
          (che-tool-pr-merge--uuid (alist-get 'uuid details))
          (unless (and (member (alist-get 'merge_method details) '("default" "merge" "squash" "rebase"))
                       (member (alist-get 'merge_action details) '("default" "merge_queue" "direct_merge"))
                       (equal (alist-get 'expected_head_sha details) (che-tool-vcs--argument args "expectedHead"))
                       (or (not (equal (alist-get 'tool plan) "pr_merge"))
                           (equal "default" (alist-get 'merge_method details))
                           (equal (alist-get 'merge_method details) (che-tool-vcs--argument args "method")))
                       (or (not (assq 'bypass_rules details)) (eq :json-false (alist-get 'bypass_rules details)))
                       (or (not (equal (alist-get 'tool plan) "pr_merge_status"))
                           (equal (alist-get 'uuid details) (che-tool-vcs--argument args "requestId"))))
            (error "Pending merge identity differs")))
      (che-tool-pr-state--fields details (if (equal state "merged") '(message sha) '(message)))
      (when (equal state "merged") (che-tool-vcs-publish--oid (alist-get 'sha details))))
    (che-tool-pr-state--string (alist-get 'message details) 2048)
    data))

(provide 'che-tool-pr-merge)
;;; che-tool-pr-merge.el ends here
