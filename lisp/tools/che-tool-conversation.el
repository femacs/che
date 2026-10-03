;;; che-tool-conversation.el --- Closed hosted conversations -*- lexical-binding: t; -*-

(require 'che-tool-pr)
(require 'che-session-restore-codec)

(defconst che-tool-conversation--names
  '("conversation_inspect" "conversation_comment" "conversation_comment_read"))
(defconst che-tool-conversation--query
  "query($owner:String!,$name:String!,$number:Int!){viewer{login} repository(owner:$owner,name:$name){issueOrPullRequest(number:$number){__typename ... on Issue{number state url} ... on PullRequest{number state url isDraft headRefOid headRefName baseRefName}}}}")
(defvar che-tool-conversation--observations (make-hash-table :test #'equal))
(defvar che-tool-conversation--sequence 0)

(declare-function che-tool-pr-state--fields "che-tool-pr-state" (data keys))

(defun che-tool-conversation--actor (value)
  "Validate bounded literal account VALUE, never an invocation alias."
  (unless (and (stringp value) (<= 1 (length value) 128)
               (string-match-p "\\`[A-Za-z0-9][A-Za-z0-9-]*\\(?:\\[bot\\]\\)?\\'" value))
    (error "Invalid observed account"))
  value)

(defun che-tool-conversation--positive (value maximum)
  "Require integer VALUE between one and MAXIMUM."
  (unless (and (integerp value) (<= 1 value maximum))
    (error "Invalid conversation identifier"))
  value)

(defun che-tool-conversation--literal (value &optional nonempty)
  "Require bounded UTF8 VALUE without NUL; optionally require NONEMPTY."
  (unless (and (stringp value) (<= (if nonempty 1 0) (length value) 16384)
               (<= (string-bytes value) 16384) (not (string-match-p "\0" value)))
    (error "Invalid literal comment"))
  value)

(defun che-tool-conversation--validate (name proposal)
  "Validate NAME's complete conversation PROPOSAL before copying it."
  (unless (member (che-tool-vcs--argument proposal "targetKind") '("issue" "pull-request"))
    (error "Invalid conversation target kind"))
  (cond
   ((equal name "conversation_comment")
    (let ((id (che-tool-vcs--argument proposal "observationId")))
      (unless (and (stringp id) (string-match-p "\\`[a-f0-9]\\{64\\}\\'" id))
        (error "Invalid conversation observation")))
    (che-tool-conversation--actor (che-tool-vcs--argument proposal "expectedActor"))
    (che-tool-conversation--literal (che-tool-vcs--argument proposal "body") t))
   ((equal name "conversation_comment_read")
    (che-tool-conversation--positive (che-tool-vcs--argument proposal "commentId")
                                     9007199254740991))))

(defun che-tool-conversation--scope (plan)
  "Return immutable native owner and target identity of PLAN."
  (let ((inner (che-tool-pr--inner plan)) (proposal (alist-get 'proposal plan)))
    (json-encode
     (list (mapcar (lambda (key) (alist-get key inner))
                   '(sessionId taskId runId snapshotId workspaceId))
           (alist-get 'repository plan)
           (mapcar (lambda (key) (che-tool-vcs--argument proposal key))
                   '("workspaceId" "expectedHead" "remote" "branch" "targetKind" "number"))))))

(defun che-tool-conversation--forget (id &optional table)
  "Revoke owned ID and its timer in TABLE, leaving foreign observations alone."
  (let* ((table (or table che-tool-conversation--observations)) (entry (gethash id table)))
    (when entry
      (remhash id table)
      (when (timerp (plist-get entry :timer)) (cancel-timer (plist-get entry :timer))))))

(defun che-tool-conversation--remember (plan observation)
  "Retain matching OPEN OBSERVATION for PLAN with a nonrenewable expiry."
  (when (equal (alist-get 'state observation) "OPEN")
    (let ((table che-tool-conversation--observations))
      (when (>= (hash-table-count table) 32)
        (let (oldest stamp)
          (maphash (lambda (key value)
                     (when (or (null stamp) (< (plist-get value :time) stamp))
                       (setq oldest key stamp (plist-get value :time)))) table)
          (che-tool-conversation--forget oldest table)))
      (let* ((id (secure-hash 'sha256 (format "%s:%s:%s" (float-time)
                                             (cl-incf che-tool-conversation--sequence) (random))))
             (entry (list :time (float-time) :scope (che-tool-conversation--scope plan)
                          :actor (copy-sequence (alist-get 'viewerLogin observation)) :timer nil)))
        (setf (plist-get entry :timer)
              (run-at-time 600 nil (lambda ()
                                    (when (eq entry (gethash id table))
                                      (che-tool-conversation--forget id table)))))
        (puthash id entry table)
        id))))

(defun che-tool-conversation--member (plan)
  "Require PLAN to carry fresh actor-bound native observation membership."
  (let* ((proposal (alist-get 'proposal plan))
         (entry (gethash (che-tool-vcs--argument proposal "observationId")
                         che-tool-conversation--observations))
         (age (and entry (- (float-time) (plist-get entry :time)))))
    (unless (and entry (<= 0 age) (< age 600)
                 (equal (plist-get entry :scope) (che-tool-conversation--scope plan))
                 (equal (plist-get entry :actor) (che-tool-vcs--argument proposal "expectedActor")))
      (error "Conversation observation absent, stale or foreign"))
    (list (cons 'actor (plist-get entry :actor)) (cons 'scope (plist-get entry :scope)))))

(defun che-tool-conversation--parse (text)
  "Parse bounded JSON TEXT without accepting raw duplicate object keys."
  (unless (and (stringp text) (<= (length text) 131072) (<= (string-bytes text) 131072))
    (error "Conversation response exceeds bound"))
  (let ((data (json-parse-string text :object-type 'alist :array-type 'list
                                :null-object nil :false-object :json-false)))
    (che-session-restore-codec-check-json-keys text)
    data))

(defun che-tool-conversation--data (plan text)
  "Project and validate fixed hosted TEXT for PLAN, without granting authority."
  (let* ((name (alist-get 'tool plan)) (data (che-tool-conversation--parse text)))
    (if (equal name "conversation_inspect")
        (progn
          (che-tool-pr-state--fields data '(data))
          (let* ((root (che-tool-pr-state--fields (alist-get 'data data) '(viewer repository)))
                 (viewer (che-tool-pr-state--fields (alist-get 'viewer root) '(login)))
                 (repo (che-tool-pr-state--fields (alist-get 'repository root) '(issueOrPullRequest)))
                 (row (alist-get 'issueOrPullRequest repo))
                 (pr (equal (alist-get '__typename row) "PullRequest")))
            (unless (member (alist-get '__typename row) '("Issue" "PullRequest"))
              (error "Unknown conversation union"))
            (che-tool-pr-state--fields row (append '(__typename number state url)
                                                   (when pr '(isDraft headRefOid headRefName baseRefName))))
            (che-tool-conversation--positive (alist-get 'number row) 2147483647)
            (unless (member (alist-get 'state row) (if pr '("OPEN" "CLOSED" "MERGED") '("OPEN" "CLOSED")))
              (error "Invalid conversation state"))
            (unless (and (stringp (alist-get 'url row)) (<= (length (alist-get 'url row)) 4096))
              (error "Invalid conversation URL"))
            (when pr
              (unless (memq (alist-get 'isDraft row) '(t :json-false)) (error "Invalid draft state"))
              (che-tool-vcs-publish--oid (alist-get 'headRefOid row))
              (dolist (key '(headRefName baseRefName))
                (unless (and (stringp (alist-get key row)) (<= 1 (length (alist-get key row)) 512))
                  (error "Invalid conversation ref"))))
            (cons (cons 'viewerLogin (che-tool-conversation--actor (alist-get 'login viewer))) row)))
      ;; Validate the original response before projecting stable REST fields.
      (let ((row (mapcar (lambda (key)
                          (unless (assq key data) (error "Missing comment field"))
                          (cons key (alist-get key data))) '(id body issue_url html_url)))
            (user (alist-get 'user data)))
        (unless (assq 'login user) (error "Missing comment author"))
        (che-tool-conversation--positive (alist-get 'id row) 9007199254740991)
        (che-tool-conversation--literal (alist-get 'body row))
        (dolist (key '(issue_url html_url))
          (unless (and (stringp (alist-get key row)) (<= (length (alist-get key row)) 4096))
            (error "Invalid comment URL")))
        (cons (cons 'author (che-tool-conversation--actor (alist-get 'login user))) row)))))

(defun che-tool-conversation--comment-target-p (plan row)
  "Return whether validated comment ROW belongs to PLAN's canonical target."
  (let* ((proposal (alist-get 'proposal plan))
         (repo (alist-get 'repository plan))
         (number (che-tool-vcs--argument proposal "number"))
         (route (if (equal (che-tool-vcs--argument proposal "targetKind") "pull-request")
                    "pull" "issues")))
    (and (equal (alist-get 'issue_url row)
                (format "https://api.github.com/repos/%s/issues/%d" repo number))
         (equal (alist-get 'html_url row)
                (format "https://github.com/%s/%s/%d#issuecomment-%d"
                        repo route number (alist-get 'id row))))))

(defun che-tool-conversation--matches-p (plan row)
  "Match ROW to PLAN's exact canonical target and, for writes, actor/body."
  (let* ((proposal (alist-get 'proposal plan)) (name (alist-get 'tool plan))
         (kind (che-tool-vcs--argument proposal "targetKind"))
         (pr (equal kind "pull-request")) (repo (alist-get 'repository plan))
         (number (che-tool-vcs--argument proposal "number"))
         (url (format "https://github.com/%s/%s/%d" repo (if pr "pull" "issues") number)))
    (if (equal name "conversation_inspect")
        (and (equal (alist-get '__typename row) (if pr "PullRequest" "Issue"))
             (= number (alist-get 'number row)) (equal url (alist-get 'url row))
             (or (not pr)
                 (and (equal (alist-get 'headRefOid row) (che-tool-vcs--argument proposal "expectedHead"))
                      (equal (alist-get 'headRefName row) (che-tool-vcs--argument proposal "branch"))
                      (equal (concat "refs/remotes/" (che-tool-vcs--argument proposal "remote") "/"
                                     (alist-get 'baseRefName row))
                             (alist-get 'defaultRef (alist-get 'facts plan))))))
      (and (che-tool-conversation--comment-target-p plan row)
           (if (equal name "conversation_comment_read")
               (= (alist-get 'id row) (che-tool-vcs--argument proposal "commentId"))
             (and (equal (alist-get 'author row) (che-tool-vcs--argument proposal "expectedActor"))
                  (equal (encode-coding-string (alist-get 'body row) 'utf-8-unix)
                         (encode-coding-string (che-tool-vcs--argument proposal "body") 'utf-8-unix))))))))

(defun che-tool-conversation--argv (plan)
  "Return one fixed read or literal comment request for PLAN; never a shell."
  (let* ((name (alist-get 'tool plan)) (proposal (alist-get 'proposal plan))
         (repo (alist-get 'repository plan)) (number (che-tool-vcs--argument proposal "number")))
    (cond
     ((equal name "conversation_inspect")
      (let ((parts (split-string repo "/")))
        (list "gh" "api" "graphql" "-f" (concat "query=" che-tool-conversation--query)
              "-f" (concat "owner=" (car parts)) "-f" (concat "name=" (cadr parts))
              "-F" (format "number=%d" number))))
     ((equal name "conversation_comment_read")
      (list "gh" "api" "--method" "GET"
            (format "repos/%s/issues/comments/%d" repo (che-tool-vcs--argument proposal "commentId"))))
     (t (list "gh" "api" "--method" "POST" (format "repos/%s/issues/%d/comments" repo number)
              "-f" (concat "body=" (che-tool-vcs--argument proposal "body")))))))

(provide 'che-tool-conversation)
;;; che-tool-conversation.el ends here
