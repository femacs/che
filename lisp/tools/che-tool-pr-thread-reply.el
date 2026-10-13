;;; che-tool-pr-thread-reply.el --- Closed owned review replies -*- lexical-binding: t; -*-

(require 'che-tool-conversation)

(declare-function che-tool-pr-state--fields "che-tool-pr-state" (data keys))
(declare-function che-tool-pr-state--string "che-tool-pr-state" (value maximum))
(declare-function che-tool-pr-state--thread-member "che-tool-pr-state" (plan))
(defvar che-tool-pr-state--thread-observations)

(defconst che-tool-pr-thread-reply--query
  "mutation($id:ID!,$body:String!){addPullRequestReviewThreadReply(input:{pullRequestReviewThreadId:$id,body:$body}){comment{id body url state author{login} pullRequest{number headRefOid repository{nameWithOwner}}}}}")

(defun che-tool-pr-thread-reply--validate (proposal)
  "Require one bounded literal actor-bound reply PROPOSAL."
  (dolist (key '("observationId" "threadId"))
    (che-tool-pr-state--string (che-tool-vcs--argument proposal key) 256))
  (che-tool-conversation--actor (che-tool-vcs--argument proposal "expectedActor"))
  (che-tool-conversation--literal (che-tool-vcs--argument proposal "body") t))

(defun che-tool-pr-thread-reply--member (plan)
  "Validate PLAN's captured unresolved thread and actual viewer."
  (let* ((proposal (alist-get 'proposal plan))
         (id (che-tool-vcs--argument proposal "observationId"))
         (selected (cons (cons 'proposal
                               (cons (cons "threadIds" (vector (che-tool-vcs--argument proposal "threadId")))
                                     proposal))
                         (assq-delete-all 'proposal (copy-tree plan)))))
    (che-tool-pr-state--thread-member selected)
    (unless (equal (plist-get (gethash id che-tool-pr-state--thread-observations) :actor)
                   (che-tool-vcs--argument proposal "expectedActor"))
      (error "Thread reply actor differs"))))

(defun che-tool-pr-thread-reply--argv (plan)
  "Build one fixed literal reply request for PLAN, without a shell."
  (let ((proposal (alist-get 'proposal plan)))
    (list "gh" "api" "graphql" "-f" (concat "query=" che-tool-pr-thread-reply--query)
          "-f" (concat "id=" (che-tool-vcs--argument proposal "threadId"))
          "-f" (concat "body=" (che-tool-vcs--argument proposal "body")))))

(defun che-tool-pr-thread-reply--data (plan text)
  "Validate submitted TEXT against PLAN and return a body-free receipt."
  (let* ((data (che-tool-conversation--parse text))
         (_ (che-tool-pr-state--fields data '(data)))
         (payload (che-tool-pr-state--fields (alist-get 'data data) '(addPullRequestReviewThreadReply)))
         (result (che-tool-pr-state--fields (alist-get 'addPullRequestReviewThreadReply payload) '(comment)))
         (comment (che-tool-pr-state--fields (alist-get 'comment result) '(id body url state author pullRequest)))
         (author (che-tool-pr-state--fields (alist-get 'author comment) '(login)))
         (pr (che-tool-pr-state--fields (alist-get 'pullRequest comment) '(number headRefOid repository)))
         (repository (che-tool-pr-state--fields (alist-get 'repository pr) '(nameWithOwner)))
         (proposal (alist-get 'proposal plan))
         (body (che-tool-conversation--literal (alist-get 'body comment) t))
         (id (che-tool-pr-state--string (alist-get 'id comment) 256))
         (url (che-tool-pr-state--string (alist-get 'url comment) 4096))
         (actor (che-tool-conversation--actor (alist-get 'login author)))
         (prefix (format "https://github.com/%s/pull/%d#discussion_r"
                         (alist-get 'repository plan) (che-tool-vcs--argument proposal "number"))))
    (unless (and (equal "SUBMITTED" (alist-get 'state comment))
                 (equal actor (che-tool-vcs--argument proposal "expectedActor"))
                 (equal (encode-coding-string body 'utf-8-unix)
                        (encode-coding-string (che-tool-vcs--argument proposal "body") 'utf-8-unix))
                 (equal (alist-get 'nameWithOwner repository) (alist-get 'repository plan))
                 (equal (alist-get 'number pr) (che-tool-vcs--argument proposal "number"))
                 (equal (alist-get 'headRefOid pr) (che-tool-vcs--argument proposal "expectedHead"))
                 (string-match-p (concat "\\`" (regexp-quote prefix) "[0-9]+\\'") url))
      (error "Thread reply acknowledgement differs"))
    `((commentId . ,id) (threadId . ,(che-tool-vcs--argument proposal "threadId"))
      (author . ,actor) (bodyDigest . ,(secure-hash 'sha256 (encode-coding-string body 'utf-8-unix)))
      (url . ,url) (readbackRequired . t))))

(provide 'che-tool-pr-thread-reply)
