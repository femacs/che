;;; che-tool-vcs-publish.el --- Owned signed delivery -*- lexical-binding: t; -*-

(require 'che-tool-vcs)
(require 'che-workspace)
(require 'che-approval)
(require 'che-approval-guard)

(define-error 'che-tool-vcs-head-changed "VCS HEAD changed")

(defvar che-tool-caller-current-route)
(declare-function che-run-capability-snapshot-id "che-run-capability" (snapshot))

(defcustom che-tool-vcs-publish-timeout 60
  "Maximum seconds for one native publication subprocess."
  :type 'integer :group 'che-tool-vcs)

(defun che-tool-vcs-publish--oid (value)
  "Require VALUE to be a full Git object ID."
  (unless (and (stringp value) (memq (length value) '(40 64))
               (not (string-match-p "[^0-9a-f]" value)))
    (error "Publication requires a full Git object ID"))
  value)

(defun che-tool-vcs-publish--branch (value)
  "Require a bounded literal branch VALUE before native Git validation."
  (unless (and (stringp value) (<= 1 (length value) 200)
               (string-match-p "^[[:alnum:]]" value)
               (not (string-match-p "[^[:alnum:]_./-]" value))
               (not (string-match-p "\\.\\.\\|//\\|\\.lock\\(?:/\\|$\\)\\|[/.]$" value)))
    (error "Publication requires a literal branch name"))
  value)

(defun che-tool-vcs-publish--paths (root value)
  "Require VALUE to name bounded literal repository leaves under ROOT."
  (let ((paths (cond ((vectorp value) (append value nil))
                     ((proper-list-p value) value)
                     (t (error "Publication paths must be an array")))))
    (unless (<= 1 (length paths) 128) (error "Publication requires 1 to 128 paths"))
    (dolist (path paths)
      (unless (and (stringp path) (<= 1 (string-bytes path) 512)
                   (not (file-name-absolute-p path)) (not (string-prefix-p "-" path))
                   (not (seq-some
                         (lambda (char) (memq char '(?\0 ?\n ?\r ?: ?* ?? ?\[ ?\] ?\\)))
                         path))
                   (seq-every-p
                    (lambda (part) (not (member (downcase part) '("" "." ".." ".git"))))
                    (split-string path "/" nil))
                   (file-in-directory-p (file-truename (expand-file-name path root)) root)
                   (not (file-directory-p (expand-file-name path root))))
        (error "Publication paths must be literal contained leaves")))
    (unless (= (length paths) (length (delete-dups (copy-sequence paths))))
      (error "Duplicate publication path"))
    paths))

(defun che-tool-vcs-publish--upstream-ref (value)
  "Require VALUE to be one literal configured full branch ref."
  (unless (and (stringp value) (string-prefix-p "refs/heads/" value))
    (error "Publication requires a configured branch ref"))
  (che-tool-vcs-publish--branch (substring value (length "refs/heads/")))
  value)

(defun che-tool-vcs-publish--base (arguments)
  "Reconstruct the exact initial publication plan from ARGUMENTS."
  (let* ((action (che-tool-vcs--argument arguments "operation"))
         (fields (pcase action
                   ("commit" '("operation" "workspaceId" "expectedHead" "paths" "message"))
                   ("push" (append '("operation" "workspaceId" "expectedHead" "remote" "branch")
                                   (when (assoc "expectedRemoteHead" arguments)
                                     '("expectedRemoteHead"))))
                   ("integrate" '("operation" "workspaceId" "expectedHead" "remote" "branch"
                                  "sourceBranch" "expectedRemoteHead"))
                   (_ (error "Unknown publication operation"))))
         (session (che-tool-vcs--state-session))
         (workspace (and (che-session-p session) (che-workspace-get session))))
    (che-tool-vcs--check-fields arguments fields)
    (unless (= (length arguments) (length fields)) (error "Missing publication fields"))
    (unless (and workspace
                 (equal (che-workspace-id workspace)
                        (che-tool-vcs--argument arguments "workspaceId"))
                 (equal (che-workspace-session-id workspace) (che-session-id session))
                 (eq (che-workspace-kind workspace) 'worktree)
                 (memq (che-workspace-status workspace) '(owned-active dirty))
                 (file-directory-p (che-workspace-path workspace)))
      (error "Publication requires this Session's active owned worktree"))
    (let* ((root (file-name-as-directory (file-truename (che-workspace-path workspace))))
           (source (file-name-as-directory
                    (file-truename (che-workspace-source-root workspace))))
           (metadata (che-tool-vcs--metadata-roots root))
           (source-metadata (che-tool-vcs--metadata-roots source))
           (common (or (cadr source-metadata) (car source-metadata)
                       (file-name-as-directory
                        (file-truename (expand-file-name ".git" source)))))
           (head (che-tool-vcs-publish--oid
                  (che-tool-vcs--argument arguments "expectedHead")))
           (proposal (list (cons "operation" action)
                           (cons "workspaceId" (che-workspace-id workspace))
                           (cons "expectedHead" head))))
      (unless (equal root (file-name-as-directory
                          (file-truename (che-session-working-directory session))))
        (error "Publication workspace is not the active directory"))
      (when-let* ((route (and (boundp 'che-tool-caller-current-route)
                             che-tool-caller-current-route))
                  (effect-root (plist-get route :effect-root)))
        (unless (equal root (file-name-as-directory (file-truename effect-root)))
          (error "Publication differs from the frozen work target")))
      (unless (and (= 2 (length metadata)) (equal (cadr metadata) common)
                   (file-in-directory-p (car metadata) (expand-file-name "worktrees/" common))
                   (equal (file-truename
                           (che-tool-vcs--metadata-text
                            (expand-file-name "gitdir" (car metadata)) "gitdir"))
                          (file-truename (expand-file-name ".git" root))))
        (error "Publication workspace Git topology differs"))
      (if (equal action "commit")
          (let ((message (che-tool-vcs--argument arguments "message")))
            (unless (and (stringp message) (<= 1 (string-bytes message) 8192)
                         (not (string-match-p "\0" message)))
              (error "Publication requires bounded literal message text"))
            (setq proposal
                  (append proposal
                          (list (cons "paths"
                                      (che-tool-vcs-publish--paths
                                       root (che-tool-vcs--argument arguments "paths")))
                                (cons "message" message)))))
        (setq proposal
              (append proposal
                      (list (cons "remote" (che-tool-vcs--remote-name
                                           (che-tool-vcs--argument arguments "remote")))
                            (cons "branch" (che-tool-vcs-publish--branch
                                           (che-tool-vcs--argument arguments "branch")))))))
      (when (and (member action '("push" "integrate")) (assoc "expectedRemoteHead" arguments))
        (setq proposal (append proposal
                               (list (cons "expectedRemoteHead"
                                           (che-tool-vcs-publish--oid
                                            (che-tool-vcs--argument arguments "expectedRemoteHead")))))))
      (when (equal action "integrate")
        (let ((source-branch (che-tool-vcs-publish--branch
                              (che-tool-vcs--argument arguments "sourceBranch"))))
          (when (equal source-branch (che-tool-vcs--argument proposal "branch"))
            (error "Integration requires a distinct source branch"))
          (setq proposal (append proposal (list (cons "sourceBranch" source-branch))))))
      (list (cons 'operation (concat "vcs.publish." action)) (cons 'action action)
            (cons 'proposal proposal) (cons 'workspaceId (che-workspace-id workspace))
            (cons 'repositoryRoot root) (cons 'sourceRoot source)
            (cons 'gitMetadataRoots metadata) (cons 'sessionId (che-session-id session))
            (cons 'taskId (che-approval--proposal-task-id session))
            (cons 'runId (plist-get che-execution-current-context :run-id))
            (cons 'snapshotId
                  (when-let* ((snapshot (plist-get che-execution-current-context :capability-snapshot)))
                    (che-run-capability-snapshot-id snapshot)))))))

(defun che-tool-vcs-publish--seal (base facts)
  "Return BASE plus fixed FACTS and a plan digest."
  (let ((plan (append base (list (cons 'facts facts)))))
    (append plan (list (cons 'digest (che-tool-vcs--digest plan))))))

(defun che-tool-vcs-publish--plan (call)
  "Validate normalized CALL by reconstructing grammar and ownership."
  (let* ((args (plist-get call :arguments))
         (prepared (che-tool-vcs--argument args "__normalized_plan")))
    (if (null prepared)
        (che-tool-vcs-publish--seal (che-tool-vcs-publish--base args) nil)
      (che-tool-vcs--check-fields args '("__normalized_plan"))
      (unless (= 1 (length args)) (error "Mixed publication arguments"))
      (let* ((base (che-tool-vcs-publish--base (alist-get 'proposal prepared)))
             (facts (alist-get 'facts prepared))
             (expected (che-tool-vcs-publish--seal base facts)))
        (when facts
          (unless (che-approval-guard--exact-alist-p
                   facts '(head targetDigest upstreamRemote upstreamRef defaultRef targetKind targetRef))
            (error "Invalid publication observation fields"))
          (unless (equal (alist-get 'head facts)
                         (che-tool-vcs--argument (alist-get 'proposal base) "expectedHead"))
            (error "Publication HEAD observation differs"))
          (if (equal (alist-get 'action base) "commit")
              (unless (seq-every-p (lambda (field) (null (alist-get field facts)))
                                  '(targetDigest upstreamRemote upstreamRef defaultRef targetKind targetRef))
                (error "Commit observation contains remote fields"))
            (let* ((proposal (alist-get 'proposal base))
                   (remote (che-tool-vcs--argument proposal "remote"))
                   (target (che-tool-vcs-publish--upstream-ref
                            (alist-get 'targetRef facts)))
                   (digest (alist-get 'targetDigest facts))
                   (default (alist-get 'defaultRef facts)))
              (unless (and (stringp digest) (= 64 (length digest))
                           (not (string-match-p "[^0-9a-f]" digest))
                           (pcase (alist-get 'targetKind facts)
                             ("signed-integration"
                              (and (equal (alist-get 'action base) "integrate")
                                   (null (alist-get 'upstreamRemote facts))
                                   (null (alist-get 'upstreamRef facts))
                                   (equal target (concat "refs/heads/"
                                                        (che-tool-vcs--argument proposal "branch")))))
                             ("configured-upstream"
                              (and (equal (alist-get 'upstreamRemote facts) remote)
                                   (equal target (alist-get 'upstreamRef facts))))
                             ("explicit-feature"
                              (and (null (alist-get 'upstreamRemote facts))
                                   (null (alist-get 'upstreamRef facts))
                                   (equal target
                                          (concat "refs/heads/"
                                                  (che-tool-vcs--argument proposal "branch"))))))
                           (stringp default) (<= (length default) 512)
                           (string-prefix-p (concat "refs/remotes/" remote "/") default)
                           (eq (equal (alist-get 'action base) "integrate")
                               (equal default (concat "refs/remotes/" remote "/"
                                                      (substring target (length "refs/heads/")))))
                           (eq (equal (alist-get 'action base) "integrate")
                               (equal (alist-get 'targetKind facts) "signed-integration")))
                (error "Invalid push observation values")))))
        (unless (equal prepared expected) (error "Publication plan identity or digest changed"))
        expected))))

(defun che-tool-vcs-publish--prepare (tool call)
  "Normalize TOOL and CALL without waiting for Git."
  (let ((derived (copy-che-forged-tool tool))
        (plan (che-tool-vcs-publish--plan call)))
    (setf (che-forged-tool-effects derived)
          (if (member (alist-get 'action plan) '("push" "integrate")) '(read write outbound) '(read write))
          (che-forged-tool-parameters derived)
          '((:name "__normalized_plan" :type "object" :required t)))
    (list :tool derived
          :call (list :id (plist-get call :id) :name "vcs_publish"
                      :arguments (list (cons "__normalized_plan" plan))))))

(defun che-tool-vcs-publish--resources (call)
  "Return exact exclusive workspace and repository resources for CALL."
  (let ((plan (che-tool-vcs-publish--plan call)))
    (list (list :resource (concat "workspace:" (alist-get 'workspaceId plan))
                :mode 'write :exclusive t)
          (list :resource (concat "repository:"
                                  (secure-hash 'sha256 (alist-get 'sourceRoot plan)))
                :mode 'write :exclusive t))))

(defun che-tool-vcs-publish--lease-conflict-p (text)
  "Recognize only all-refused stale-lease porcelain TEXT."
  (let ((lines (seq-filter (lambda (line) (string-match-p "^[!*+= -]\t" line))
                           (split-string text "\n" t))))
    (and lines (seq-every-p (lambda (line)
                             (and (string-prefix-p "!\t" line)
                                  (string-match-p "(stale info)" line))) lines))))

(defun che-tool-vcs-publish--nonfastforward-p (text)
  "Recognize only an all-refused non-fast-forward porcelain TEXT."
  (let ((lines (seq-filter (lambda (line) (string-match-p "^[!*+= -]\t" line))
                           (split-string text "\n" t))))
    (and lines
         (seq-every-p (lambda (line)
                        (and (string-prefix-p "!\t" line)
                             (string-match-p "(non-fast-forward)\\|(fetch first)" line)))
                      lines))))

(defun che-tool-vcs-publish--failure-cause (phase record)
  "Return a closed diagnostic for PHASE and native execution RECORD."
  (let ((status (che-execution-record-status record))
        (exit-code (plist-get (che-execution--last-attempt record) :exit-code)))
    (if (and (eq status 'failed) (equal exit-code 1))
        (cond ((equal phase "observe-upstream-remote") "local-upstream-remote-absent")
              ((equal phase "observe-upstream-ref") "local-upstream-ref-absent")
              (t (symbol-name status)))
      (symbol-name status))))

(defun che-tool-vcs-publish--pipeline (plan steps success failure &optional publication-request request-phase)
  "Run fixed asynchronous STEPS for PLAN with SUCCESS/FAILURE callbacks.
Each step is phase, argv producer and output validator.
REQUEST-PHASE identifies the one approved PUBLICATION-REQUEST effect step."
  (let ((environment (copy-sequence process-environment))
        (context (copy-tree che-execution-current-context))
        (state-session che-tool-caller-current-state-session)
        (execution-session che-tool-caller-current-session)
        (route (and (boundp 'che-tool-caller-current-route)
                    che-tool-caller-current-route))
        (remaining steps) (effect-phase (or request-phase "push")) stopped record ids stderr)
    (cl-labels
        ((cleanup ()
           (when (and stderr (process-live-p stderr)) (delete-process stderr))
           (setq stderr nil))
         (fail (phase reason)
           (unless stopped
             (setq stopped t)
             (cleanup)
             (when publication-request (che-execution--discard-network-authorization publication-request))
             (funcall failure phase reason (nreverse (copy-sequence ids)))))
         (next ()
           (unless stopped
             (let ((che-tool-caller-current-state-session state-session)
                   (che-tool-caller-current-session execution-session)
                   (che-tool-caller-current-route route)
                   (che-execution-current-context context))
               (if (null remaining)
                   (progn (setq stopped t) (funcall success (nreverse (copy-sequence ids))))
                 (let* ((step (pop remaining)) (phase (nth 0 step))
                        (chunks nil) (size 0) overflow step-finished step-record)
                   (condition-case nil
                       (let* ((base (che-tool-vcs-publish--base (alist-get 'proposal plan)))
                              (argv (funcall (nth 1 step)))
                              (request
                               (if (equal phase effect-phase) publication-request
                                 (che-execution-request-from-context
                                  (append '("git" "--no-pager" "--literal-pathspecs")
                                          (list "-C" (alist-get 'repositoryRoot plan)) argv)
                                  :backend 'local :policy 'local :environment environment
                                  :directory (alist-get 'repositoryRoot plan)
                                  :session-id (alist-get 'sessionId plan)
                                  :task-id (alist-get 'taskId plan)
                                  :require-process-tree-cleanup t
                                  :timeout che-tool-vcs-publish-timeout
                                  :idempotency (if (member phase '("stage" "commit")) 'non-idempotent 'read-only)
                                  :metadata (list (cons 'kind "native-vcs-publication")
                                                  (cons 'phase phase)
                                                  (cons 'operation (alist-get 'operation plan)))))))
                         (unless (equal base (cl-subseq plan 0 (length base)))
                           (error "Publication owner changed"))
                         (setq stderr (make-pipe-process :name "che-publication-stderr"
                                                        :noquery t :filter #'ignore))
                         (setq step-record
                               (che-execution-start
                                request :name "che-vcs-publication" :stderr stderr
                                :connection-type 'pipe :coding '(no-conversion . no-conversion)
                                :on-error
                                (lambda (execution _reason)
                                  (setq step-record execution record execution)
                                  (cl-pushnew (che-execution-record-id execution) ids :test #'equal)
                                  (fail phase "execution-unconfirmed"))
                                :filter (lambda (_process chunk)
                                          (setq size (+ size (string-bytes chunk)))
                                          (if (> size che-tool-vcs-output-max-bytes)
                                              (setq overflow t)
                                            (push chunk chunks)))
                                :sentinel
                                (lambda (process _event)
                                  (unless (or (process-live-p process) step-finished stopped)
                                    (setq step-finished t)
                                    (cleanup)
                                    (condition-case nil
                                        (if (and (not overflow)
                                                 (or (eq (che-execution-record-status step-record) 'completed)
                                                     (and (nth 3 step)
                                                          (eq (che-execution-record-status step-record) 'failed)
                                                          (eql (plist-get (che-execution--last-attempt step-record) :exit-code) 1))))
                                            (progn
                                              (let ((text (che-tool-vcs--decode
                                                           (apply #'concat (nreverse chunks)))))
                                                (if (nth 3 step)
                                                    (funcall (nth 2 step) text
                                                             (eq (che-execution-record-status step-record) 'failed))
                                                  (funcall (nth 2 step) text)))
                                              (next))
                                          (fail phase
                                                (cond
                                                 ((and (equal phase "push")
                                                       (eq (che-execution-record-status step-record) 'failed)
                                                       (che-tool-vcs--argument (alist-get 'proposal plan) "expectedRemoteHead")
                                                       (che-tool-vcs-publish--lease-conflict-p
                                                        (che-tool-vcs--decode (apply #'concat (nreverse chunks)))))
                                                  "lease-conflict-refused")
                                                 ((and (equal phase "push")
                                                         (eq (che-execution-record-status step-record) 'failed)
                                                         (che-tool-vcs-publish--nonfastforward-p
                                                          (che-tool-vcs--decode
                                                           (apply #'concat (nreverse chunks)))))
                                                    "non-fast-forward-refused")
                                                 (t (che-tool-vcs-publish--failure-cause phase step-record)))))
                                      (che-tool-vcs-head-changed (fail phase "head-changed"))
                                      (error (fail phase "postcondition-refused")))))))
                         (setq record step-record)
                         (cl-pushnew (che-execution-record-id record) ids :test #'equal))
                     (error (fail phase "start-refused")))))))))
      (next)
      (list :cancel (lambda ()
                      (unless stopped
                        (setq stopped t)
                        (when (and record (che-execution-live-p record))
                          (che-execution-cancel record "native publication cancelled"))
                        (cleanup)
                        (when publication-request (che-execution--discard-network-authorization publication-request))))
            :execution-id (lambda () (and record (che-execution-record-id record)))))))

(defun che-tool-vcs-publish--step (phase argv validator &optional absent-ok)
  "Construct a fixed PHASE with ARGV and VALIDATOR."
  (list phase (lambda () argv) validator absent-ok))

(defun che-tool-vcs-publish--observations (plan receive)
  "Return fixed local read steps for PLAN, sending final facts to RECEIVE."
  (let* ((proposal (alist-get 'proposal plan))
         (head (che-tool-vcs--argument proposal "expectedHead"))
         (root (directory-file-name (alist-get 'repositoryRoot plan)))
         (remote (che-tool-vcs--argument proposal "remote"))
         (branch (che-tool-vcs--argument proposal "branch"))
         (facts (list (cons 'head head) (cons 'targetDigest nil)
                      (cons 'upstreamRemote nil) (cons 'upstreamRef nil) (cons 'defaultRef nil)
                      (cons 'targetKind nil) (cons 'targetRef nil))))
    (append
     (list
      (che-tool-vcs-publish--step "observe-head" '("rev-parse" "--verify" "HEAD")
                                 (lambda (text)
                                   (unless (equal (string-trim text) head)
                                     (signal 'che-tool-vcs-head-changed nil))))
      (che-tool-vcs-publish--step "observe-registration" '("worktree" "list" "--porcelain" "-z")
                                 (lambda (text)
                                   (unless (member (concat "worktree " root) (split-string text "\0" t))
                                     (error "Worktree is unregistered"))
                                   (unless remote (funcall receive facts)))))
     (when remote
       (delq nil (list
        (che-tool-vcs-publish--step "observe-branch" (list "check-ref-format" "--branch" branch) #'ignore)
        (if (equal (alist-get 'action plan) "integrate")
            (che-tool-vcs-publish--step
             "observe-integration-target" (list "check-ref-format" "--branch" branch)
             (lambda (_)
               (setcdr (assq 'targetKind facts) "signed-integration")
               (setcdr (assq 'targetRef facts) (concat "refs/heads/" branch))))
          (che-tool-vcs-publish--step "observe-upstream-remote"
                                   (list "config" "--get-all" (concat "branch." branch ".remote"))
                                   (lambda (text absent)
                                     (if absent
                                         (unless (string-empty-p text)
                                           (error "Absent upstream remote returned output"))
                                       (unless (equal (string-trim text) remote)
                                         (error "Upstream remote differs"))
                                       (setcdr (assq 'upstreamRemote facts) remote)))
                                   t))
        (unless (equal (alist-get 'action plan) "integrate")
          (che-tool-vcs-publish--step "observe-upstream-ref"
                                   (list "config" "--get-all" (concat "branch." branch ".merge"))
                                   (lambda (text absent)
                                     (if absent
                                         (unless (string-empty-p text)
                                           (error "Absent upstream ref returned output"))
                                       (setcdr (assq 'upstreamRef facts)
                                               (che-tool-vcs-publish--upstream-ref (string-trim text))))
                                     (let ((upstream (alist-get 'upstreamRef facts))
                                           (configured (alist-get 'upstreamRemote facts)))
                                       (unless (eq (null upstream) (null configured))
                                         (error "Partial upstream configuration"))
                                       (setcdr (assq 'targetKind facts)
                                               (if upstream "configured-upstream" "explicit-feature"))
                                       (setcdr (assq 'targetRef facts)
                                               (or upstream (concat "refs/heads/" branch)))))
                                   t))
        (che-tool-vcs-publish--step "observe-default"
                                   (list "symbolic-ref" (concat "refs/remotes/" remote "/HEAD"))
                                   (lambda (text)
                                     (setq text (string-trim text))
                                     (unless (and (string-prefix-p (concat "refs/remotes/" remote "/") text)
                                                  (eq (equal (alist-get 'action plan) "integrate")
                                                      (equal text
                                                             (concat "refs/remotes/" remote "/"
                                                                     (substring (alist-get 'targetRef facts)
                                                                                (length "refs/heads/"))))))
                                       (error "Default branch is unknown or targeted"))
                                     (setcdr (assq 'defaultRef facts) text)))
        (che-tool-vcs-publish--step "observe-target" (list "remote" "get-url" "--push" "--all" remote)
                                   (lambda (text)
                                     (when (string-empty-p (string-trim text)) (error "Remote target is empty"))
                                     (setcdr (assq 'targetDigest facts) (secure-hash 'sha256 text))
                                     (funcall receive facts)))))))))

(defun che-tool-vcs-publish--integration-steps (plan)
  "Return signed fast-forward preconditions for an integration PLAN."
  (when (equal (alist-get 'action plan) "integrate")
    (let* ((args (alist-get 'proposal plan))
           (head (che-tool-vcs--argument args "expectedHead"))
           (base (che-tool-vcs--argument args "expectedRemoteHead"))
           (range (concat base ".." head)))
      (list
       (che-tool-vcs-publish--step
        "integration-source-head"
        (list "rev-parse" "--verify"
              (concat "refs/remotes/" (che-tool-vcs--argument args "remote") "/"
                      (che-tool-vcs--argument args "sourceBranch")))
        (lambda (text) (unless (equal (string-trim text) head)
                         (error "Published integration source HEAD differs"))))
       (che-tool-vcs-publish--step "integration-ancestor"
                                  (list "merge-base" "--is-ancestor" base head) #'ignore)
       (che-tool-vcs-publish--step
        "integration-count" (list "rev-list" "--count" range)
        (lambda (text)
          (unless (and (string-match-p "\\`[0-9]+\\'" (string-trim text))
                       (<= 1 (string-to-number text) 256))
            (error "Integration requires 1 to 256 new commits"))))
       (che-tool-vcs-publish--step
        "integration-signatures" (list "log" "--format=%H %G?" range)
        (lambda (text)
          (let ((lines (split-string text "\n" t)))
            (unless (and (<= 1 (length lines) 256)
                         (seq-every-p
                          (lambda (line)
                            (and (string-match "\\`\\([0-9a-f]+\\) [GU]\\'" line)
                                 (memq (length (match-string 1 line)) '(40 64)))) lines))
              (error "Integration includes an unverified commit")))))))))

(defun che-tool-vcs-publish--prepare-async (_tool call success failure)
  "Collect fixed local Git observations for CALL before approval."
  (let* ((plan (che-tool-vcs-publish--plan call))
         (base (che-tool-vcs-publish--base (alist-get 'proposal plan))) facts)
    (che-tool-vcs-publish--pipeline
     plan (append (che-tool-vcs-publish--observations plan (lambda (value) (setq facts value)))
                  (che-tool-vcs-publish--integration-steps plan))
     (lambda (_ids)
       (funcall success (list :id (plist-get call :id) :name "vcs_publish"
                              :arguments (list (cons "__normalized_plan"
                                                     (che-tool-vcs-publish--seal base facts))))))
     (lambda (phase reason _ids)
       (funcall failure (format "Publication preparation refused at %s: %s" phase reason))))))

(defun che-tool-vcs-publish--path-set (text approved)
  "Require nonempty NUL-delimited TEXT to be contained in APPROVED."
  (let ((paths (split-string text "\0" t)))
    (unless (and paths (seq-every-p (lambda (path) (member path approved)) paths))
      (error "Publication path postcondition differs"))
    paths))

(defun che-tool-vcs-publish--push-argv (proposal facts)
  "Build one exact ordinary or leased feature push from PROPOSAL and FACTS."
  (let ((lease (che-tool-vcs--argument proposal "expectedRemoteHead"))
        (target (alist-get 'targetRef facts)))
    (append '("push" "--porcelain")
            (when lease (list (concat "--force-with-lease=" target ":" lease)))
            (list (che-tool-vcs--argument proposal "remote")
                  (concat (che-tool-vcs--argument proposal "expectedHead") ":" target)))))

(defun che-tool-vcs-publish--run-async (arguments success _failure)
  "Execute the exact approved publication in ARGUMENTS."
  (let* ((plan (car arguments)) (session (che-tool-vcs--state-session))
         (proposal (alist-get 'proposal plan)) (action (alist-get 'action plan))
         (expected (che-tool-vcs--argument proposal "expectedHead"))
         (paths (che-tool-vcs--argument proposal "paths"))
         (call (list :name "vcs_publish" :arguments (list (cons "__normalized_plan" plan))))
         (receipt che-approval-current-receipt) push-request head effect)
    (cl-labels
        ((result (status phase ids &optional reason)
           (che-authorization-discard-receipt receipt)
           (when push-request (che-execution--discard-network-authorization push-request))
           (funcall success
                    (json-encode (list (cons 'operation (alist-get 'operation plan))
                          (cons 'workspaceId (alist-get 'workspaceId plan))
                          (cons 'status status) (cons 'phase phase) (cons 'reason reason)
                          (cons 'executionIds (vconcat ids))
                          (cons 'verifiedHead (and (equal status "verified") head)))))))
      (condition-case nil
          (progn
            (unless (memq che-approval-consent '(human guard dangerous authorization))
              (error "Native publication requires real exact consent"))
            (che-tool-vcs-publish--plan call)
            (unless (alist-get 'facts plan) (error "Missing approved native observations"))
            (when (member action '("push" "integrate"))
              (let ((approved (che-approval--authorization-proposal
                               (che-tool-forge-get 'vcs_publish) call session)))
                (unless (and (che-authorization-receipt-p receipt)
                             (memq (che-authorization-receipt-consent receipt)
                                   '(human guard dangerous authorization))
                             (equal (plist-get approved :resource-set-digest)
                                    (che-authorization-receipt-resource-set-digest receipt))
                             (equal (plist-get approved :command-plan-digest)
                                    (che-authorization-receipt-command-plan-digest receipt))
                             (equal (plist-get approved :repository-id)
                                    (che-authorization-receipt-repository-id receipt)))
                  (error "Publication receipt differs from the approved plan"))
                (setq push-request
                      (che-execution-request-from-context
                       (append (list "git" "--no-pager" "--literal-pathspecs" "-C"
                                     (alist-get 'repositoryRoot plan))
                               (che-tool-vcs-publish--push-argv proposal (alist-get 'facts plan)))
                       :backend 'local :policy 'local :network t
                       :directory (alist-get 'repositoryRoot plan)
                       :environment (copy-sequence process-environment)
                       :session-id (alist-get 'sessionId plan) :task-id (alist-get 'taskId plan)
                       :timeout che-tool-vcs-publish-timeout :require-process-tree-cleanup t
                       :idempotency 'non-idempotent
                       :metadata (list (cons 'kind "native-vcs-publication") (cons 'phase "push")
                                       (cons 'operation (alist-get 'operation plan)))))
                (che-execution-claim-network-authorization push-request receipt)))
            (che-tool-vcs-publish--pipeline
             plan
             (append
              (che-tool-vcs-publish--observations
               plan (lambda (facts)
                      (unless (equal facts (alist-get 'facts plan))
                        (error "Publication observations changed after approval"))))
              (if (member action '("push" "integrate"))
                  (list
                   (che-tool-vcs-publish--step "signature" (list "verify-commit" expected) #'ignore)
                   (list "push" (lambda () (setq effect "push") nil)
                         (lambda (_) (setq head expected))))
                (list
                 (che-tool-vcs-publish--step "index-precheck"
                                            '("diff" "--cached" "--name-only" "--no-renames" "-z")
                                            (lambda (text)
                                              (unless (string-empty-p text) (error "Existing index is not empty"))))
                 (che-tool-vcs-publish--step "paths-precheck" (append '("ls-files" "-z" "--") paths)
                                            (lambda (text)
                                              (let ((tracked (split-string text "\0" t)))
                                                (dolist (path paths)
                                                  (unless (or (file-regular-p
                                                               (expand-file-name path (alist-get 'repositoryRoot plan)))
                                                              (member path tracked))
                                                    (error "Missing leaf is not tracked"))))))
                 (list "stage" (lambda () (setq effect "stage") (append '("add" "--") paths)) #'ignore)
                 (che-tool-vcs-publish--step "staged-paths"
                                            '("diff" "--cached" "--name-only" "--no-renames" "-z")
                                            (lambda (text) (che-tool-vcs-publish--path-set text paths)))
                 (che-tool-vcs-publish--step "staged-head" '("rev-parse" "--verify" "HEAD")
                                            (lambda (text)
                                              (unless (equal (string-trim text) expected) (error "HEAD changed"))))
                 (list "commit"
                       (lambda () (setq effect "commit")
                         (list "commit" "-S" "-m" (che-tool-vcs--argument proposal "message"))) #'ignore)
                 (che-tool-vcs-publish--step "committed-head" '("rev-parse" "--verify" "HEAD")
                                            (lambda (text) (setq head (che-tool-vcs-publish--oid (string-trim text)))))
                 (list "signature" (lambda () (list "verify-commit" head)) #'ignore)
                 (list "parent" (lambda () (list "rev-list" "--parents" "-n" "1" head))
                       (lambda (text)
                         (unless (equal (split-string text) (list head expected))
                           (error "Commit parent differs"))))
                 (list "committed-paths"
                       (lambda () (list "diff-tree" "--no-commit-id" "--no-renames" "--name-only"
                                        "-r" "-z" expected head "--"))
                       (lambda (text) (che-tool-vcs-publish--path-set text paths))))))
             (lambda (ids) (result "verified" action ids))
             (lambda (phase reason ids)
               (result (if (member reason '("non-fast-forward-refused" "lease-conflict-refused")) "refused"
                         (pcase effect
                           ((or "commit" "push") "unknown") ("stage" "partial") (_ "refused")))
                       phase ids reason))
             push-request))
        (error (result "refused" "authority" nil) nil)))))

(defun che-tool-vcs-publish-register ()
  "Register one closed native signed publication tool."
  (che-tool-forge-register
   (make-che-forged-tool
    :id 'vcs_publish :name "VCS Publish" :language 'elisp :owner 'vcs
    :description "Sign literal leaves in this owned worktree or publish its signed HEAD to a nondefault feature. commit accepts exactly operation, workspaceId, expectedHead, paths, message; push accepts exactly operation, workspaceId, expectedHead, remote, branch and optional expectedRemoteHead for an explicitly authorized exact force-with-lease. Do not pass branch to commit. Detached HEAD can be committed before pushing to a named nondefault branch. integrate accepts operation, workspaceId, expectedHead, remote, branch (observed default), sourceBranch (distinct published feature), expectedRemoteHead (exact old base); requires explicit landing authorization, bounded all-commit signatures and fast-forward ancestry. Requires exact approval. No unconditional force, unsigned fallback, reset or shell arguments."
    :parameters
    '((:name "operation" :type "string" :required t :enum ("commit" "push" "integrate"))
      (:name "workspaceId" :type "string" :required t)
      (:name "expectedHead" :type "string" :required t)
      (:name "paths" :type "array" :required nil :items ((type . "string")))
      (:name "message" :type "string" :required nil)
      (:name "remote" :type "string" :required nil)
      (:name "branch" :type "string" :required nil)
      (:name "expectedRemoteHead" :type "string" :required nil)
      (:name "sourceBranch" :type "string" :required nil))
    :sensitivity 'restricted :effects '(read write) :idempotency 'non-idempotent
    :prepare-function #'che-tool-vcs-publish--prepare
    :async-prepare-function #'che-tool-vcs-publish--prepare-async
    :async-function #'che-tool-vcs-publish--run-async
    :resource-function #'che-tool-vcs-publish--resources :is-active t)))

(che-tool-vcs-publish-register)

(provide 'che-tool-vcs-publish)
;;; che-tool-vcs-publish.el ends here
