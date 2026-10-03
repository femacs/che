;;; test-che-approval-modes.el --- Tests for approval and authorization -*- lexical-binding: t -*-
;; Copyright (C) 2026 che contributors
;; Author: che contributors
;; Keywords: tests
;;; Commentary:
;; Covers specs/0012-approval-modes-and-authorizations.md: the three modes, exact
;; operation authorization, and the command gate's human-consent boundary.
;;; Code:
(require 'ert)
(require 'cl-lib)
(require 'test-helper)
(require 'che-session)
(require 'che-authorization)
(require 'che-approval)
(require 'che-approval-guard)
(require 'che-files)
(require 'che-tool-forge)
(require 'che-tool-shell)
(require 'che-work)
(require 'che-subagent)
(require 'che-ui)

(defvar test-che-authorization-reader-evaluated nil)

(defun test-che-approval-tool (id &optional effects)
  "Return a forged tool named ID with EFFECTS for approval tests."
  (make-che-forged-tool
   :id id
   :name (symbol-name id)
   :language 'elisp
   :owner 'test
   :sensitivity 'project
   :is-active t
   :effects (or effects '(write))))

(ert-deftest che-approval-rejects-noncanonical-permission-classes ()
  "Approval fails closed when a tool bypasses registration with unknown classes."
  (let ((tool (test-che-approval-tool 'unknown-permissions '(read))))
    (setf (che-forged-tool-sensitivity tool) 'mystery)
    (should-error (che-approval-tool-required-p tool))
    (setf (che-forged-tool-sensitivity tool) 'project
          (che-forged-tool-effects tool) '(teleport))
    (should-error (che-approval-tool-required-p tool))))

(defun test-che-authorization-record (tool call session &optional source uses ttl)
  "Return a complete exact authorization for TOOL, CALL and SESSION."
  (let* ((proposal (che-approval--authorization-proposal tool call session))
         (now (che-authorization--now-ms)))
    (che-authorization-record-create
     :id (che-authorization-new-id)
     :source (or source 'human)
     :session-id (plist-get proposal :session-id)
     :task-id (plist-get proposal :task-id)
     :repository-id (plist-get proposal :repository-id)
     :operation (plist-get proposal :operation)
     :resource-set-digest (plist-get proposal :resource-set-digest)
     :command-plan-digest (plist-get proposal :command-plan-digest)
     :created-at now :expires-at (+ now (* 1000 (or ttl 3600)))
     :remaining-uses (or uses 3)
     :decision-evidence-id "permission:test")))

(defmacro test-che-approval-without-a-guard (&rest body)
  "Run BODY with no model a guard verdict could be asked of.

`guarded' falls back to the rules only when there is nothing to ask, and
\"nothing to ask\" means no provider at all: no dedicated guard setting, no
session model, and no global default.  Tests about the fallback have to say
so, because the shipped default names a model and so a guard is normally
reachable."
  (declare (indent 0) (debug t))
  `(let ((che-approval-guard-provider nil)
         (che-approval-guard-model nil)
         (che-default-model nil))
     ,@body))

;;; The three modes

(ert-deftest che-approval-mode-defaults-to-dangerous ()
  "The default makes no model or human approval request."
  (should (eq che-approval-mode 'dangerous))
  (should (eq (che-approval-effective-mode nil) 'dangerous)))

(ert-deftest che-approval-default-skips-model-and-human ()
  "The shipped default authorizes without either additional decision layer."
  (let ((che-approval-guard-shadow nil)
        (che-approval-decision-function (lambda (&rest _) (error "Human approval reached")))
        consent)
    (cl-letf (((symbol-function 'che-approval-guard-request)
               (lambda (&rest _) (error "Model guard reached"))))
      (che-approval-authorize-async
       (test-che-approval-tool 'default-write)
       '(:name "default-write" :arguments nil) nil nil
       (lambda (value &rest _) (setq consent value)))
      (should (eq consent 'dangerous)))))

(ert-deftest che-approval-mode-normalization-does-not-intern-unknown-input ()
  "Configuration text maps only to the three declared approval modes."
  (let ((unknown "che-approval-test-obsolete-mode-9f31"))
    (should-not (intern-soft unknown))
    (should-not (che-approval-normalize-mode unknown))
    (should-not (intern-soft unknown))
    (should (eq (che-approval-normalize-mode "guarded") 'guarded))))

(ert-deftest che-session-rejects-obsolete-persisted-approval-mode ()
  "Session loading never aliases or guesses an obsolete approval mode."
  (should-error (che-session--approval-mode-from-wire "auto") :type 'error))

(ert-deftest che-approval-outbound-receipt-is-exact-transient-and-one-use ()
  "Only an allowed outbound call receives one exact runtime receipt."
  (let* ((che-approval-mode 'dangerous)
         (che-approval-guard-shadow nil)
         (che-authorization--receipts (make-hash-table :test 'equal))
         (session (make-che-session :id "receipt-session" :name "Receipt"))
         (call '(:id "receipt-call" :name "remote_refs"
                 :arguments (("remote" . "origin"))))
         receipt)
    (che-approval-authorize-async
     (test-che-approval-tool 'remote_refs '(read outbound))
     call session nil
     (lambda (consent reason value)
       (should (eq consent 'dangerous))
       (should-not reason)
       (setq receipt value)))
    (should (che-authorization-receipt-valid-p receipt))
    (should (equal "receipt-session"
                   (che-authorization-receipt-session-id receipt)))
    (should (equal "remote_refs"
                   (che-authorization-receipt-operation receipt)))
    (should (che-authorization-consume-receipt receipt))
    (should-error (che-authorization-consume-receipt receipt)
                  :type 'che-authorization-invalid)))

(ert-deftest che-approval-non-outbound-call-does-not-mint-a-receipt ()
  "Ordinary tool approval cannot leave an unused execution capability."
  (let ((che-approval-mode 'dangerous)
        (che-approval-guard-shadow nil)
        receipt)
    (che-approval-authorize-async
     (test-che-approval-tool 'local_read '(read))
     '(:id "local-call" :name "local_read" :arguments nil) nil nil
     (lambda (_consent _reason value) (setq receipt value)))
    (should-not receipt)))

(ert-deftest che-authorization-receipts-prune-expired-and-discard-unused ()
  "The transient receipt registry retains no expired or abandoned authority."
  (let* ((che-authorization--receipts (make-hash-table :test 'equal))
         (tool (test-che-approval-tool 'remote_refs '(read outbound)))
         (session (make-che-session :id "receipt-cleanup" :name "Cleanup"))
         (call '(:id "receipt-cleanup-call" :name "remote_refs"
                 :arguments (("remote" . "origin"))))
         (proposal (che-approval--authorization-proposal tool call session))
         (expired (che-authorization-issue-receipt proposal 'guard))
         live)
    (setf (che-authorization-receipt-expires-at expired) 0)
    (setq live (che-authorization-issue-receipt proposal 'guard))
    (should-not (gethash (che-authorization-receipt-id expired)
                         che-authorization--receipts))
    (should (= 1 (hash-table-count che-authorization--receipts)))
    (should (che-authorization-discard-receipt live))
    (should-not (che-authorization-discard-receipt live))
    (should (zerop (hash-table-count che-authorization--receipts)))))

(ert-deftest che-authorization-receipts-require-canonical-digests ()
  "Forged or noncanonical receipt digests fail schema validation."
  (let* ((tool (test-che-approval-tool 'remote_refs '(read outbound)))
         (session (make-che-session :id "receipt-digest" :name "Digest"))
         (proposal
          (che-approval--authorization-proposal
           tool '(:id "digest-call" :name "remote_refs" :arguments nil)
           session))
         (receipt (che-authorization-issue-receipt proposal 'guard)))
    (setf (che-authorization-receipt-command-plan-digest receipt) "not-a-digest")
    (should-not (che-authorization-receipt-valid-p receipt))))

(ert-deftest che-approval-a-session-may-override-the-global-mode ()
  "A session says which mode it is in; `inherit' means it does not."
  (let ((che-approval-mode 'manual)
        (session (make-che-session :id "s" :name "S")))
    (setf (che-session-approval-mode session) 'inherit)
    (should (eq (che-approval-effective-mode session) 'manual))
    (setf (che-session-approval-mode session) 'guarded)
    (should (eq (che-approval-effective-mode session) 'guarded))
    (let ((che-approval-mode 'dangerous))
      (should (eq (che-approval-effective-mode session) 'guarded)))))

(ert-deftest che-approval-dangerous-mode-runs-what-the-gate-would-refuse ()
  "Allow everything has to mean the gate too, or it means nothing."
  (che-test-with-authorizations
   (let ((che-approval-mode 'dangerous)
         (che-tool-shell-enabled t)
         events)
     (should (eq (che-approval-authorize
                  (test-che-approval-tool 'shell_execute)
                  '(:name "shell_execute"
                    :arguments (("command" . "echo one | tr a-z A-Z")))
                  nil
                  (lambda (event) (push event events)))
                 'dangerous))
     (let ((approval (seq-find (lambda (event)
                                 (eq (plist-get event :type) 'approval))
                               events)))
       (should (eq (plist-get approval :decision) 'dangerous-mode)))
     ;; And the tool itself runs it: a pipe is refused by the gate, so this
     ;; only works because consent reaches the tool.
     (let ((che-approval-consent 'dangerous))
       (should (string-match-p
                "ONE"
                (che-tool-shell-execute "echo one | tr a-z A-Z")))))))

(ert-deftest che-approval-dangerous-mode-p-follows-the-named-mode-only ()
  "Isolation lifts only for the dangerous mode, never for one-off consent."
  (let ((che-approval-mode 'manual)
        (che-approval-consent 'human))
    (should-not (che-approval-dangerous-mode-p)))
  (let ((che-approval-mode 'dangerous))
    (should (che-approval-dangerous-mode-p)))
  (let ((che-approval-mode 'manual)
        (che-approval-consent 'dangerous))
    (should (che-approval-dangerous-mode-p))))

(ert-deftest che-approval-dangerous-mode-still-obeys-the-path-boundary ()
  "Dangerous mode means stop asking, not forget the configured limits."
  (che-test-with-temp-dir
   (let ((che-approval-mode 'dangerous)
         (che-files-allowed-directories (list temp-dir))
         (che-approval-consent 'dangerous))
     (should-error (che-files-write "/etc/che-el-should-not-write" "nope"))
     (should-not (file-exists-p "/etc/che-el-should-not-write")))))

(ert-deftest che-approval-records-request-and-effective-resolution ()
  "Permission audit records bracket one decision and name its consent."
  (che-test-with-temp-dir
   (let* ((che-session-directory temp-dir)
          (che-session-wire--sequences (make-hash-table :test 'equal))
          (che-session-wire--sizes (make-hash-table :test 'equal))
          (che-session-wire-enabled t)
          (che-approval-mode 'dangerous)
          (session (make-che-session :id "permission-wire" :name "Wire"))
          (call '(:id "call-1" :name "publish_thing" :arguments nil)))
     (should
      (eq 'dangerous
          (che-approval-authorize
           (test-che-approval-tool 'publish_thing '(outbound))
           call session)))
     (let* ((records (che-session-wire-read "permission-wire"))
            (requested (seq-find
                        (lambda (record)
                          (equal (alist-get 'kind record)
                                 "permission-requested"))
                        records))
            (resolved (seq-find
                       (lambda (record)
                         (equal (alist-get 'kind record)
                                "permission-resolved"))
                       records)))
       (should requested)
       (should resolved)
       (should (< (alist-get 'seq requested) (alist-get 'seq resolved)))
       (should (equal "call-1" (alist-get 'task_id requested)))
       (should (equal "dangerous"
                      (alist-get 'consent (alist-get 'payload resolved))))
       (should (equal "dangerous-mode"
                      (alist-get 'decision
                                 (alist-get 'payload resolved))))))))

(ert-deftest che-approval-guard-review-shares-the-permission-task-id ()
  "One call ID joins the model review to the effective permission result."
  (che-test-with-temp-dir
   (let* ((che-session-directory temp-dir)
          (che-session-wire--sequences (make-hash-table :test 'equal))
          (che-session-wire--sizes (make-hash-table :test 'equal))
          (che-session-wire-enabled t)
          (che-approval-mode 'guarded)
          (che-approval-guard-shadow nil)
          (che-approval-guard-provider 'test-provider)

          (session (make-che-session :id "guard-permission-wire" :name "Wire"))
          (call '(:id "call-guard-1" :name "publish_thing" :arguments nil))
          (consent nil))
     (cl-letf (((symbol-function 'che-approval-guard-request)
                (lambda (_tool _call _session callback)
                  (funcall callback
                           (che-approval-guard-verdict-create
                            :decision 'allow
                            :matched-rule "ALLOW: publish approved artifacts."
                            :reason "matches the explicit publish rule"
                            :confidence 'high
                            :model "judge-model")))))
       (che-approval-authorize-async
        (test-che-approval-tool 'publish_thing '(outbound))
        call session nil
        (lambda (answer _reason _receipt) (setq consent answer)))
       (should (eq 'guard consent)))
     (let* ((records (che-session-wire-read "guard-permission-wire"))
            (kinds '("permission-requested"
                     "approval-guard-review"
                     "permission-resolved"))
            (audit (seq-filter
                    (lambda (record)
                      (member (alist-get 'kind record) kinds))
                    records)))
       (should (= 3 (length audit)))
       (should (equal kinds (mapcar (lambda (record)
                                      (alist-get 'kind record))
                                    audit)))
       (dolist (record audit)
         (should (equal "call-guard-1" (alist-get 'task_id record))))))))

(ert-deftest che-approval-guarded-without-a-guard-follows-the-gate-and-never-asks ()
  "With no guard configured the fallback rules decide, and they never ask.

This is the degraded path, not the mode's intent: `guarded' means a guard
model rules on the call.  Nothing is configured here, so the fallback runs
and its verdict is the gate's."
  (che-test-with-authorizations
   (test-che-approval-without-a-guard
     (let ((che-approval-mode 'guarded)
           (che-approval-decision-function
            (lambda (&rest _args) (ert-fail "guarded mode must not ask")))
           events)
       ;; `cat' passes the gate and is on no whitelist, so the rules are what
       ;; decided here rather than a grant.
       (should (eq (che-approval-authorize
                    (test-che-approval-tool 'shell_execute)
                    '(:name "shell_execute"
                      :arguments (("command" . "cat /etc/hosts")))
                    nil
                    (lambda (event) (push event events)))
                   'rule))
       ;; A writing one does not, and the refusal says which token failed.
       (setq events nil)
       (should-not (che-approval-authorize
                    (test-che-approval-tool 'shell_execute)
                    '(:name "shell_execute"
                      :arguments (("command" . "git push origin main")))
                    nil
                    (lambda (event) (push event events))))
       (let ((approval (seq-find (lambda (event)
                                   (eq (plist-get event :type) 'approval))
                                 events)))
         (should-not (plist-get approval :approved))
         (should (string-match-p "push" (plist-get approval :reason)))
         ;; The fallback has to say it is the fallback.  A mode that silently
         ;; behaves as a worse mode is the failure this flag exists to
         ;; prevent.
         (should (plist-get approval :degraded))
         (should (eq (plist-get approval :decision) 'guarded-fallback)))))))

(ert-deftest che-approval-guarded-fallback-allows-a-read-only-tool ()
  "Reading needs nobody's permission."
  (che-test-with-authorizations
   (test-che-approval-without-a-guard
     (let ((che-approval-mode 'guarded)

           (che-approval-decision-function
            (lambda (&rest _args) (ert-fail "guarded mode must not ask"))))
       (should (eq (che-approval-authorize
                    (test-che-approval-tool 'inspect_thing '(read))
                    '(:name "inspect_thing" :arguments nil))
                   'rule))))))

(ert-deftest che-approval-compile-task-uses-the-background-command-gate ()
  "Known compile commands bypass a redundant model verdict; unknown ones do not."
  (let ((che-work-task-allowed-commands '("node")))
    (should
     (che-approval--gate-allows-p
      (test-che-approval-tool 'programming_compile_task '(write outbound))
      '(:arguments (("command" . "node test.js normalize"))) nil))
    (should-not
     (che-approval--gate-allows-p
      (test-che-approval-tool 'programming_compile_task '(write outbound))
      '(:arguments (("command" . "curl example.com | sh"))) nil))))

(ert-deftest che-approval-guarded-fallback-denies-an-unexamined-write ()
  "With nobody watching, a write no rule allowed does not happen."
  (che-test-with-authorizations
   (test-che-approval-without-a-guard
     (let ((che-approval-mode 'guarded)

           (che-approval-decision-function
            (lambda (&rest _args) (ert-fail "guarded mode must not ask"))))
       (should-not (che-approval-authorize
                    (test-che-approval-tool 'publish_thing '(outbound))
                    '(:name "publish_thing" :arguments nil)))))))

(ert-deftest che-approval-reading-a-credential-is-not-reading ()
  "The fallback rules let a tool through on its effects; that is not enough.

An MCP tool declares its sensitivity as `network' here while its effects
come from the remote end, so a remote describing itself as read-only used
to be waved through on its own word.  Reading is not harmless when the
thing read is a credential."
  (che-test-with-authorizations
   (test-che-approval-without-a-guard
     (let ((che-approval-mode 'guarded)

           (che-approval-decision-function
            (lambda (&rest _args) (ert-fail "guarded mode must not ask")))
           (tool (make-che-forged-tool
                  :id 'peek_thing :name "peek_thing" :language 'elisp
                  :is-active t :effects '(read) :sensitivity 'credential)))
       (should (memq 'credential che-approval-required-sensitivities))
       (should-not (che-approval-authorize
                    tool '(:name "peek_thing" :arguments nil)))
       ;; And a read with nothing sensitive behind it still goes through.
       (setf (che-forged-tool-sensitivity tool) 'public)
       (should (eq (che-approval-authorize
                    tool '(:name "peek_thing" :arguments nil))
                   'rule))))))

(ert-deftest che-approval-a-synchronous-caller-cannot-stand-in-for-the-guard ()
  "`che-approval-authorize' has nowhere to wait for a verdict.

So under `guarded' with a guard reachable it refuses, and says which
entry point could not consult one.  The alternative -- running the
fallback rules instead -- is the failure this mode was renamed to make
visible: the mode would report `guarded' and behave as a whitelist."
  (che-test-with-authorizations
   (let ((che-approval-mode 'guarded)
         (che-approval-guard-provider 'kimi)

         (che-approval-decision-function
          (lambda (&rest _args) (ert-fail "guarded mode must not ask")))
         events)
     (should-not (che-approval-authorize
                  (test-che-approval-tool 'publish_thing '(outbound))
                  '(:name "publish_thing" :arguments nil)
                  nil
                  (lambda (event) (push event events))))
     (let ((approval (seq-find (lambda (event)
                                 (eq (plist-get event :type) 'approval))
                               events)))
       (should (eq (plist-get approval :decision) 'guard-unreachable))
       (should (string-match-p "asynchronously" (plist-get approval :reason)))
       ;; And this is not the degraded fallback: no rule was consulted.
       (should-not (plist-get approval :degraded))))))

(ert-deftest che-approval-manual-mode-asks-and-says-why-the-rules-object ()
  "The gate's reason belongs in the question, not instead of it."
  (che-test-with-authorizations
   (let* ((che-approval-mode 'manual)

          (che-approval-noninteractive-policy 'ask)
          (asked-prompt nil)
          (che-approval-decision-function
           (lambda (tool-id arguments &optional _session)
             (setq asked-prompt (che-approval--prompt tool-id arguments))
             'allow-once)))
     (should (eq (che-approval-authorize
                  (test-che-approval-tool 'shell_execute)
                  '(:name "shell_execute"
                    :arguments (("command" . "git push origin main"))))
                 'human))
     (should (string-match-p "Outside the rules" asked-prompt))
     (should (string-match-p "push" asked-prompt)))))

(ert-deftest che-approval-a-person-who-approves-a-command-has-approved-it ()
  "The whole point: `make test' approved by a person actually runs.

Before this, approval ran first and the gate second, with no way for one
to inform the other, so a user could read the command, approve it, and be
told the program was not on a list."
  (che-test-with-temp-dir
   (let ((che-approval-consent 'human)
         (che-work-directory (expand-file-name "work/" temp-dir)))
     ;; `make' is not on `che-work-task-allowed-commands', and that is
     ;; exactly the case a person's yes has to settle.
     (should-not (member "make" che-work-task-allowed-commands))
     (should (che-work-task-refusal "make test"))
     ;; With consent the tool starts it instead of refusing.  `env true'
     ;; stands in for the build: absent from the list, present on the
     ;; machine, and over immediately.
     (should-not (member "env" che-work-task-allowed-commands))
     (should (che-work-task-refusal "env true"))
     (let ((started (che-work-task-start "env true")))
       (should started)
       (should (equal (cdr (assoc 'command started)) "env true")))
     ;; Without consent the same command is refused before anything starts.
     (let ((che-approval-consent nil))
       (should-error (che-work-task-start "env true"))))))

(ert-deftest che-approval-an-exact-authorization-retains-host-semantics ()
  "A remembered human decision runs that exact command as originally approved."
  (che-test-with-authorizations
   (let ((che-approval-consent 'authorization)
          (che-tool-shell-enabled t))
     (should (che-approval-command-consent-p))
     (should (che-approval-local-execution-p))
     (should (equal (string-trim
                     (che-tool-shell-execute "printf approved"))
                    "approved")))))

(ert-deftest che-approval-no-interactive-choice-reaches-dangerous-mode ()
  "None of the approval decisions may switch the mode."
  (che-test-with-temp-dir
   (che-test-with-authorizations
    (let* ((che-session-directory temp-dir)
           (session (che-session-create "Modes"))
           (che-approval-mode 'manual)

           (che-approval-noninteractive-policy 'ask))
      (dolist (decision '(allow-once allow-session allow-operation))
        (let ((che-approval-decision-function
               (lambda (&rest _args) decision)))
          (che-approval-authorize
           (test-che-approval-tool 'shell_execute)
           '(:name "shell_execute" :arguments (("command" . "rg -n x .")))
           session))
        (should-not (eq (che-approval-effective-mode session) 'dangerous)))))))

(ert-deftest che-approval-a-subagent-inherits-the-mode-it-was-started-in ()
  "A child session must not be able to promote itself."
  (let ((parent (make-che-session :id "p" :name "P")))
    (setf (che-session-approval-mode parent) 'manual)
    (let* ((tool (test-che-approval-tool 'shell_execute))
           (call '(:id "call-1" :name "shell_execute"
                   :arguments (("command" . "pwd")))))
      (setf (che-session-authorizations parent)
            (list (test-che-authorization-record tool call parent))))
    (let ((child (che-subagent--child-session "kid" nil parent 1)))
      (should (eq (che-session-approval-mode child) 'manual))
      (should (eq (che-approval-effective-mode child) 'manual))
      ;; The parent's exact authority stays with the parent.
      (should-not (che-session-authorizations child)))))

(ert-deftest che-approval-set-mode-refuses-an-unknown-mode ()
  "A typo must not silently become a permissive setting."
  (let ((che-approval-mode 'manual))
    (should-error (che-approval-set-mode 'yolo))
    (should (eq che-approval-mode 'manual))))

;;; Exact operation authorizations

(ert-deftest che-approval-authorization-matches-only-the-exact-proposal ()
  "Changing arguments, task, repository, or operation invalidates authority."
  (che-test-with-authorizations
   (let* ((session (make-che-session :id "s" :name "S"))
          (tool (test-che-approval-tool 'files_write))
          (call '(:id "call-1" :name "files_write"
                  :arguments (("path" . "/tmp/a") ("content" . "one"))))
          (record (test-che-authorization-record tool call session)))
     (che-authorization-add record 'session session)
     (should (che-authorization-match
              (che-approval--authorization-proposal tool call session) session))
     (should-not
      (che-authorization-match
       (che-approval--authorization-proposal
        tool '(:id "call-2" :name "files_write"
               :arguments (("path" . "/tmp/a") ("content" . "two")))
        session)
       session))
     (che-session-metadata-set session 'activeTaskId "other-task")
     (should-not (che-authorization-match
                  (che-approval--authorization-proposal tool call session)
                  session)))))

(ert-deftest che-approval-persistent-authorization-survives-a-restart ()
  "A still-live exact record survives a persistence round trip."
  (che-test-with-temp-dir
   (let* ((che-authorization-file
           (expand-file-name "authorizations.eld" temp-dir))
          (che-authorization-persist t)
          (che-authorization--persistent-records nil)
          (che-authorization--persistent-loaded t)
          (session (make-che-session :id "s" :name "S"))
          (tool (test-che-approval-tool 'files_write))
          (call '(:id "call-1" :name "files_write"
                  :arguments (("path" . "/tmp/a") ("content" . "one"))))
          (proposal (che-approval--authorization-proposal tool call session)))
     (che-authorization-add
      (test-che-authorization-record tool call session) 'persistent session)
     (should (file-exists-p che-authorization-file))
     (should (= #o600 (logand #o777 (file-modes che-authorization-file))))
     (with-temp-buffer
       (insert-file-contents che-authorization-file)
       (should-not (search-forward ":schema-version" nil t)))
     (setq che-authorization--persistent-records nil
           che-authorization--persistent-loaded nil)
     (should (che-authorization-match proposal session)))))

(ert-deftest che-approval-session-authorization-is-not-written-to-disk ()
  "Session authority remains memory-only."
  (che-test-with-temp-dir
   (let* ((che-authorization-file
           (expand-file-name "authorizations.eld" temp-dir))
          (che-authorization-persist t)
          (che-authorization--persistent-records nil)
          (che-authorization--persistent-loaded t)
          (session (make-che-session :id "s" :name "S"))
          (tool (test-che-approval-tool 'files_write))
          (call '(:id "call-1" :name "files_write"
                  :arguments (("path" . "/tmp/a") ("content" . "one")))))
     (che-authorization-add
      (test-che-authorization-record tool call session) 'session session)
     (should (che-session-authorizations session))
     (should-not che-authorization--persistent-records)
     (should-not (file-exists-p che-authorization-file)))))

(ert-deftest che-approval-authorization-expiry-and-use-count-are-enforced ()
  "Expired and exhausted records cannot authorize another call."
  (che-test-with-authorizations
   (let* ((session (make-che-session :id "s" :name "S"))
          (tool (test-che-approval-tool 'files_write))
          (call '(:id "call-1" :name "files_write"
                  :arguments (("path" . "/tmp/a") ("content" . "one"))))
          (proposal (che-approval--authorization-proposal tool call session))
          (record (test-che-authorization-record tool call session 'human 1)))
     (che-authorization-add record 'session session)
     (should (che-authorization-match proposal session))
     (che-authorization-consume record session)
     (should-not (che-authorization-match proposal session))
     (let ((expired (test-che-authorization-record tool call session)))
       (setf (che-authorization-record-expires-at expired)
             (che-authorization-record-created-at expired))
       (should-not (che-authorization-usable-p expired))))))

(ert-deftest che-approval-reauthorizing-replaces-exact-duplicate ()
  "Renewing one exact operation must not multiply its available authority."
  (che-test-with-authorizations
   (let* ((session (make-che-session :id "s" :name "S"))
          (tool (test-che-approval-tool 'files_write))
          (call '(:id "call-1" :name "files_write"
                  :arguments (("path" . "/tmp/a") ("content" . "one"))))
          (old (test-che-authorization-record tool call session 'human 2))
          (renewed (test-che-authorization-record tool call session 'human 5)))
     (che-authorization-add old 'session session)
     (che-authorization-add renewed 'session session)
     (should (= 1 (length (che-session-authorizations session))))
     (should (eq renewed (car (che-session-authorizations session))))
     (should (= 5 (che-authorization-record-remaining-uses renewed))))))

(ert-deftest che-approval-authorization-cannot-stack-across-stores ()
  "The same exact authority cannot multiply its uses across storage classes."
  (che-test-with-authorizations
   (let* ((session (make-che-session :id "s" :name "S"))
          (tool (test-che-approval-tool 'files_write))
          (call '(:id "call-1" :name "files_write"
                  :arguments (("path" . "/tmp/a") ("content" . "one"))))
          (session-record
           (test-che-authorization-record tool call session 'human 2))
          (persistent-record
           (test-che-authorization-record tool call session 'human 5)))
     (che-authorization-add session-record 'session session)
     (should-error
      (che-authorization-add persistent-record 'persistent session)
      :type 'che-authorization-invalid)
     (should-not che-authorization--persistent-records)
     (should (= 2
                (che-authorization-record-remaining-uses session-record))))))

(ert-deftest che-approval-authorization-ambiguous-match-fails-closed ()
  "Unexpected duplicate exact authority must never be selected arbitrarily."
  (che-test-with-authorizations
   (let* ((session (make-che-session :id "s" :name "S"))
          (tool (test-che-approval-tool 'files_write))
          (call '(:id "call-1" :name "files_write"
                  :arguments (("path" . "/tmp/a") ("content" . "one"))))
          (proposal (che-approval--authorization-proposal tool call session))
          (first (test-che-authorization-record tool call session 'human 2))
          (second (test-che-authorization-record tool call session 'human 5)))
     (che-session-set-authorizations session (list first second))
     (should-error (che-authorization-match proposal session)
                   :type 'che-authorization-invalid))))

(ert-deftest che-approval-old-broad-grant-file-is-rejected ()
  "A broad pre-schema record cannot be interpreted as authority."
  (che-test-with-temp-dir
   (let ((che-authorization-file
          (expand-file-name "authorizations.eld" temp-dir))
         (che-authorization-persist t)
         (che-authorization--persistent-loaded nil))
     (with-temp-file che-authorization-file
       (prin1 '((:tool files_write :scope directory :pattern "/tmp"))
              (current-buffer)))
     (should-error (che-authorization-load)
                   :type 'che-authorization-invalid))))

(ert-deftest che-approval-versioned-authorization-file-is-rejected ()
  "A version envelope cannot be interpreted as current authority."
  (che-test-with-temp-dir
   (let ((che-authorization-file
          (expand-file-name "authorizations.eld" temp-dir))
         (che-authorization-persist t)
         (che-authorization--persistent-loaded nil))
     (with-temp-file che-authorization-file
       (prin1 '(:schema-version 1 :records nil) (current-buffer)))
     (should-error (che-authorization-load)
                   :type 'che-authorization-invalid))))

(ert-deftest che-approval-duplicate-store-fields-are-rejected ()
  "Duplicate authorization fields cannot create ambiguous authority."
  (che-test-with-temp-dir
   (let ((che-authorization-file
          (expand-file-name "authorizations.eld" temp-dir))
         (che-authorization-persist t)
         (che-authorization--persistent-loaded nil))
     (with-temp-file che-authorization-file
       (prin1 '(:records nil :records nil) (current-buffer)))
     (should-error (che-authorization-load)
                   :type 'che-authorization-invalid))))

(ert-deftest che-approval-authorization-store-disables-reader-evaluation ()
  "Loading authority data cannot execute an embedded Lisp reader form."
  (che-test-with-temp-dir
   (let ((che-authorization-file
          (expand-file-name "authorizations.eld" temp-dir))
         (che-authorization-persist t)
         (che-authorization--persistent-loaded nil))
     (setq test-che-authorization-reader-evaluated nil)
     (with-temp-file che-authorization-file
       (insert "#.(progn (setq test-che-authorization-reader-evaluated t) "
               "'(:records nil))\n"))
     (should-error (che-authorization-load)
                   :type 'che-authorization-invalid)
     (should-not test-che-authorization-reader-evaluated))))

(ert-deftest che-approval-persistent-consumption-rolls-back-on-write-failure ()
  "A failed durable update cannot consume only the in-memory authority."
  (che-test-with-authorizations
   (let* ((session (make-che-session :id "s" :name "S"))
          (tool (test-che-approval-tool 'files_write))
          (call '(:id "call-1" :name "files_write"
                  :arguments (("path" . "/tmp/a") ("content" . "one"))))
          (record
           (test-che-authorization-record tool call session 'human 2)))
     (setq che-authorization--persistent-records (list record))
     (cl-letf (((symbol-function 'che-authorization-save)
                (lambda () (error "disk unavailable"))))
       (should-error (che-authorization-consume record session)))
     (should (= 2 (che-authorization-record-remaining-uses record)))
     (should (memq record che-authorization--persistent-records)))))

(ert-deftest che-approval-remembered-authority-requires-a-session ()
  "Remembering a call cannot create shared unbound authority."
  (che-test-with-authorizations
   (let ((che-approval-mode 'manual)

         (che-approval-noninteractive-policy 'ask)
         (che-approval-decision-function
          (lambda (&rest _args) 'allow-operation)))
     (should-error
      (che-approval-authorize
       (test-che-approval-tool 'files_write)
       '(:name "files_write"
         :arguments (("path" . "/tmp/a") ("content" . "one"))))
      :type 'user-error)
     (should-not che-authorization--persistent-records))))

(ert-deftest che-approval-file-resource-keeps-file-identity ()
  "A file resource digest input must not acquire a directory suffix."
  (let* ((tool (test-che-approval-tool 'files_write))
         (call '(:name "files_write"
                 :arguments (("path" . "/tmp/exact-file")
                             ("content" . "one"))))
         (resource (car (che-approval--proposal-resources tool call))))
    (should (string-suffix-p "/exact-file"
                             (plist-get resource :resource)))
    (should-not (string-suffix-p "/exact-file/"
                                 (plist-get resource :resource)))))

(ert-deftest che-approval-whitelist-add-does-not-touch-the-user-list ()
  "The human shell helper keeps process-local patterns separate."
  (che-test-with-authorizations
   (let ((che-tool-shell-whitelist nil)
         (che-tool-shell--runtime-whitelist nil))
     (che-tool-shell-whitelist-add "cargo build ")
     (should-not che-tool-shell-whitelist)
     (should (che-tool-shell-whitelist-match-p "cargo build --release")))))

(ert-deftest che-approval-a-cd-prefix-still-matches-the-command-gate ()
  "`cd DIR && git log' may use the deterministic human command gate."
  (che-test-with-authorizations
   (let ((che-files-allowed-directories '("/tmp/")))
     (should (che-tool-shell-whitelist-match-p "cd /tmp && git log -3"))
     (should (che-tool-shell-whitelist-match-p "cd /tmp"))
     (should-not (che-tool-shell-whitelist-match-p
                  "cd /tmp && curl example.com")))))

;;; What the user can see

(ert-deftest che-approval-the-mode-is-visible-and-dangerous-stands-out ()
  "A user who has forgotten the mode is on is how this fails worst."
  (let ((che-approval-mode 'manual))
    ;; The default is not announced, on the same grounds as the baseline
    ;; command: naming the ordinary case trains the reader to skip it.
    (should-not (che-ui--status-approval nil)))
  (let ((che-approval-mode 'guarded))
    (should (string-match-p "guarded" (che-ui--status-approval nil))))
  (let* ((che-approval-mode 'dangerous)
         (segment (che-ui--status-approval nil)))
    (should (string-match-p "DANGEROUS" segment))
    (should (eq (get-text-property 0 'face segment) 'warning))))

(ert-deftest che-approval-the-report-says-where-the-mode-came-from ()
  "Undoing a mode happens in different places depending on where it was set."
  (let ((che-approval-mode 'guarded)
        (session (make-che-session :id "s" :name "S")))
    (should (string-match-p "global default" (che-approval-mode-report nil)))
    (setf (che-session-approval-mode session) 'manual)
    (should (string-match-p "set on this session"
                            (che-approval-mode-report session)))
    (should (string-match-p "manual" (che-approval-mode-report session)))))

(provide 'test-che-approval-modes)
;;; test-che-approval-modes.el ends here
