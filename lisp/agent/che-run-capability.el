;;; che-run-capability.el --- Immutable Agent execution capabilities -*- lexical-binding: t; -*-

;; Copyright (C) 2026 che contributors
;; License: 1PL (One Public License) - https://license.pub/1pl/

;;; Commentary:

;; A model request and every tool call produced by it share one immutable
;; capability snapshot.  Deliberate state changes create a new revision at the
;; next turn boundary; unrecorded drift is refused before approval or effects.

;;; Code:

(require 'cl-lib)
(require 'json)
(require 'seq)
(require 'subr-x)
(require 'che-authorization)
(require 'che-execution)
(require 'che-llm)
(require 'che-connection-profile)
(require 'che-model-capabilities)
(require 'che-session)
(require 'che-work-plan)
(require 'che-work-target)
(require 'che-workspace)

(defconst che-run-capability-model-switch-fields
  '(provider model protocol connectionProfile modelProfile
             toolMenuVersion toolSchemas credential)
  "Snapshot fields an explicit model switch may deliberately replace.")

(defconst che-run-capability-tool-transition-fields
  '((programming_capability_activate toolMenuVersion toolSchemas)
    (programming_compile_task toolMenuVersion toolSchemas)
    (programming_verification_plan toolMenuVersion toolSchemas)
    (programming_verification_run toolMenuVersion toolSchemas)
    (vcs_workspace workspace workingDirectory)
    (programming_goal_create toolMenuVersion toolSchemas)
    (programming_goal_block toolMenuVersion toolSchemas)
    (programming_goal_unblock toolMenuVersion toolSchemas)
    (programming_goal_complete toolMenuVersion toolSchemas)
    (programming_plan_mode_enter toolMenuVersion toolSchemas plan)
    (programming_plan_create toolMenuVersion toolSchemas plan)
    (programming_plan_update toolMenuVersion toolSchemas plan)
    (programming_plan_submit toolMenuVersion toolSchemas plan)
    (programming_plan_transition toolMenuVersion toolSchemas plan)
    (programming_plan_resume toolMenuVersion toolSchemas plan)
    (programming_plan_cancel toolMenuVersion toolSchemas plan))
  "Fields built-in tools may deliberately change between model turns.

Tools absent from this registry cannot revise a run capability snapshot.
Adding a stateful built-in tool therefore requires an explicit declaration
instead of granting every successful tool authority to absorb runtime drift.")

(defconst che-run-capability--durable-fields
  '("id" "revision" "runId" "facts" "toolDefinitions" "createdAt")
  "Exact fields accepted by a durable capability snapshot.")

(cl-defstruct
    (che-run-capability-snapshot
     (:constructor che-run-capability-snapshot-create-record))
  "One immutable capability revision used by a model turn and its effects."
  id revision run-id facts tool-definitions created-at)

(defun che-run-capability--stored-value (data key)
  "Return KEY from durable alist DATA."
  (or (cdr (assq key data))
      (cdr (assoc (symbol-name key) data))))

(defun che-run-capability--current-record-p (data)
  "Return non-nil when DATA has exactly the current durable fields."
  (and (proper-list-p data)
       (seq-every-p
        (lambda (entry)
          (and (consp entry)
               (or (symbolp (car entry)) (stringp (car entry)))))
        data)
       (let ((keys (mapcar (lambda (entry)
                             (if (symbolp (car entry))
                                 (symbol-name (car entry))
                               (car entry)))
                           data)))
         (equal (sort keys #'string<)
                (sort (copy-sequence che-run-capability--durable-fields)
                      #'string<)))))

(defun che-run-capability--canonical (value)
  "Return VALUE in a deterministic, printable shape."
  (cond
   ((hash-table-p value)
    (let (entries)
      (maphash (lambda (key item)
                 (push (cons key (che-run-capability--canonical item))
                       entries))
               value)
      (if entries
          (sort entries
                (lambda (left right)
                  (string< (format "%s" (car left))
                           (format "%s" (car right)))))
        :json-empty-object)))
   ((vectorp value)
    (vconcat (mapcar #'che-run-capability--canonical (append value nil))))
   ((and (listp value)
         value
         (seq-every-p (lambda (entry)
                        (and (consp entry) (atom (car entry))))
                      value))
    (sort
     (mapcar (lambda (entry)
               (cons (car entry)
                     (che-run-capability--canonical (cdr entry))))
             value)
     (lambda (left right)
       (string< (format "%s" (car left))
                (format "%s" (car right))))))
   ((consp value)
    (mapcar #'che-run-capability--canonical value))
   (t value)))

(defun che-run-capability--decoded-json-value (value)
  "Normalize decoded JSON VALUE without collapsing an empty object to nil."
  (cond
   ((hash-table-p value)
    (if (zerop (hash-table-count value))
        (make-hash-table :test 'equal)
      (let (entries)
        (maphash
         (lambda (key item)
           (push (cons key (che-run-capability--decoded-json-value item))
                 entries))
         value)
        (sort entries
              (lambda (left right)
                (string< (format "%s" (car left))
                         (format "%s" (car right))))))))
   ((vectorp value)
    (vconcat
     (mapcar #'che-run-capability--decoded-json-value (append value nil))))
   ((consp value)
    (mapcar #'che-run-capability--decoded-json-value value))
   (t value)))

(defun che-run-capability--json-stable (value)
  "Return VALUE in the exact shape preserved by session JSON storage."
  ;; Encode before rebinding decoder markers.  Rebinding `json-false' while
  ;; encoding turns the real :json-false marker into the string
  ;; "json-false", which corrupts strict provider tool schemas.
  (let ((encoded (json-encode value)))
    (let ((json-object-type 'hash-table)
          (json-array-type 'vector)
          (json-key-type 'symbol)
          (json-false :json-false)
          (json-null nil))
      (che-run-capability--decoded-json-value
       (json-read-from-string encoded)))))

(defun che-run-capability--digest (value)
  "Return a JSON-semantic SHA-256 digest of VALUE.
Symbol and string object keys have the same durable identity."
  (secure-hash
   'sha256
   (encode-coding-string
    (prin1-to-string
     (che-run-capability--canonical
      (che-run-capability--json-stable value)))
    'utf-8)))

(defun che-run-capability--directory (value)
  "Return a stable absolute directory for VALUE, or nil."
  (when (and (stringp value) (not (string-blank-p value)))
    (file-name-as-directory
     (if (file-exists-p value)
         (file-truename value)
       (expand-file-name value)))))

(defun che-run-capability--tool-facts (definitions)
  "Return menu and per-tool schema digests for provider DEFINITIONS."
  (let (schemas)
    (dolist (definition (append definitions nil))
      (let* ((function (alist-get 'function definition))
             (name (alist-get 'name function)))
        (when (stringp name)
          (push (cons name (che-run-capability--digest function)) schemas))))
    `((toolMenuVersion . ,(che-run-capability--digest definitions))
      (toolSchemas . ,(sort schemas
                            (lambda (left right)
                              (string< (car left) (car right))))))))

(defun che-run-capability--credential-facts (provider)
  "Return non-secret authentication capability facts for PROVIDER."
  (let ((config (che-llm-get-provider-config provider)))
    (cond
     ((plist-member config :api-key)
      `((class . "inline-api-key")
        (configured . ,(and (stringp (plist-get config :api-key))
                            (not (string-empty-p (plist-get config :api-key)))))))
     ((plist-get config :api-key-fn)
      '((class . "api-key-function") (configured . t)))
     ((plist-get config :auth-source-host)
      '((class . "auth-source") (configured . t)))
     ((plist-get config :auth-headers-fn)
      '((class . "custom-auth-headers") (configured . t)))
     (t
      '((class . "none") (configured . t))))))

(defun che-run-capability--authorization-ids (session)
  "Return live exact authorization ids effective in SESSION."
  (sort
   (mapcar #'che-authorization-record-id (che-authorizations session))
   #'string<))

(defun che-run-capability--authorization-facts (session)
  "Return bounded live authorization facts effective in SESSION."
  (sort
   (mapcar
    (lambda (record)
      `((id . ,(che-authorization-record-id record))
        (expiresAt . ,(che-authorization-record-expires-at record))
        (remainingUses . ,(che-authorization-record-remaining-uses record))))
    (che-authorizations session))
   (lambda (left right)
     (string< (alist-get 'id left) (alist-get 'id right)))))

(defun che-run-capability--workspace-facts (session)
  "Return bounded workspace identity facts for SESSION."
  (when-let* ((workspace (and session (che-workspace-get session))))
    `((id . ,(che-workspace-id workspace))
      (status . ,(che-workspace-status workspace))
      (path . ,(che-run-capability--directory
                 (che-workspace-path workspace)))
      (sourceRoot . ,(che-run-capability--directory
                       (che-workspace-source-root workspace)))
      (baseRevision . ,(che-workspace-base-revision workspace))
      (dirty . ,(and (che-workspace-dirty workspace) t)))))

(defun che-run-capability--plan-facts (session)
  "Return bounded active work-plan identity facts for SESSION."
  (when-let* ((plan (and session (che-work-plan-current session))))
    `((id . ,(che-work-plan-id plan))
      (revision . ,(che-work-plan-revision plan))
      (status . ,(che-work-plan-status plan))
      (taskId . ,(che-work-plan-task-id plan)))))

(defun che-run-capability--copy-tool-definitions (definitions)
  "Return a private durable copy of provider tool DEFINITIONS."
  (and definitions
       (che-run-capability--json-stable definitions)))

(defun che-run-capability-model-profile (provider model request-options)
  "Return the exact durable model profile for one request boundary."
  (che-run-capability--json-stable
   (append
    (che-model-capabilities-effective-facts
     provider model request-options)
    `((protocol . ,(symbol-name (che-llm-provider-protocol provider)))))))

(defun che-run-capability-to-alist (snapshot)
  "Return a JSON-safe durable representation of SNAPSHOT."
  (when snapshot
    `((id . ,(che-run-capability-snapshot-id snapshot))
      (revision . ,(che-run-capability-snapshot-revision snapshot))
      (runId . ,(che-run-capability-snapshot-run-id snapshot))
      (facts . ,(copy-tree (che-run-capability-snapshot-facts snapshot)))
      (toolDefinitions .
                       ,(che-run-capability--copy-tool-definitions
                         (che-run-capability-snapshot-tool-definitions
                          snapshot)))
      (createdAt . ,(che-run-capability-snapshot-created-at snapshot)))))

(defun che-run-capability-from-alist (data)
  "Rebuild and verify one immutable capability snapshot from DATA."
  (when data
    (unless (che-run-capability--current-record-p data)
      (error "Capability snapshot does not match the current contract"))
    (let* ((id (che-run-capability--stored-value data 'id))
           (revision (che-run-capability--stored-value data 'revision))
           (run-id (che-run-capability--stored-value data 'runId))
           (facts (che-run-capability--stored-value data 'facts))
           (definitions
            (che-run-capability--stored-value data 'toolDefinitions))
           (created-at (che-run-capability--stored-value data 'createdAt))
           (expected
            (and (stringp run-id) (integerp revision)
                 (che-run-capability--digest
                  `((runId . ,run-id)
                    (revision . ,revision)
                    (facts . ,facts))))))
      (unless (and (stringp id) (equal id expected)
                   (> revision 0)
                   (listp facts)
                   (or (null definitions) (vectorp definitions)
                       (listp definitions))
                   (integerp created-at) (>= created-at 0))
        (error "Invalid durable Agent capability snapshot"))
      (let ((normalized-facts (che-run-capability--json-stable facts))
            (tool-facts
             (che-run-capability--json-stable
              (che-run-capability--tool-facts
               (che-run-capability--copy-tool-definitions definitions)))))
        (unless (and (equal (alist-get 'toolMenuVersion normalized-facts)
                            (alist-get 'toolMenuVersion tool-facts))
                     (equal (alist-get 'toolSchemas normalized-facts)
                            (alist-get 'toolSchemas tool-facts)))
          (error "Durable tool definitions differ from frozen capability facts")))
      (che-run-capability-snapshot-create-record
       :id id :revision revision :run-id run-id
       :facts (che-run-capability--json-stable facts)
       :tool-definitions
       (che-run-capability--copy-tool-definitions definitions)
       :created-at created-at))))

(cl-defun che-run-capability-capture
    (&key revision run-id provider model execution-session state-session
          task-id project-root connection-profile request-options
          tool-definitions)
  "Capture one immutable run capability revision from explicit inputs."
  (let* ((root (che-run-capability--directory
                (or project-root
                    (and state-session
                         (che-session-root-directory state-session)))))
         (working-directory
          (che-run-capability--directory
           (and state-session
                (che-session-working-directory state-session))))
         (tool-facts (che-run-capability--tool-facts tool-definitions))
         (facts
          (che-run-capability--json-stable
           `((provider . ,(and provider (symbol-name provider)))
             (model . ,model)
             (protocol . ,(and provider
                                (symbol-name
                                 (che-llm-provider-protocol provider))))
             (connectionProfile .
                                ,(and connection-profile
                                      (che-connection-profile-public-facts
                                       connection-profile)))
             (modelProfile .
                           ,(che-run-capability-model-profile
                             provider model request-options))
             (sessionId . ,(and state-session
                                 (che-session-id state-session)))
             (executionSessionId . ,(and execution-session
                                          (che-session-id execution-session)))
             (taskId . ,task-id)
             (root . ,root)
             (workingDirectory . ,working-directory)
             (repositoryIdentity . ,(and root
                                         (che-run-capability--digest root)))
             (toolMenuVersion . ,(alist-get 'toolMenuVersion tool-facts))
             (toolSchemas . ,(alist-get 'toolSchemas tool-facts))
             (toolExclusions .
                             ,(vconcat
                               (sort
                                (delete-dups
                                 (mapcar #'symbol-name
                                         (plist-get
                                          (and execution-session
                                               (che-session-tool-config
                                                execution-session))
                                          :disabled-tools)))
                                #'string<)))
             (executionBackends . ,(che-execution-backend-capability-snapshot))
             (credential . ,(che-run-capability--credential-facts provider))
             (workspace . ,(che-run-capability--workspace-facts state-session))
             (workTargets . ,(and state-session
                                  (che-work-target-registry-facts
                                   state-session)))
             (plan . ,(che-run-capability--plan-facts state-session))
             (approvalMode . ,(and execution-session
                                    (symbol-name
                                     (che-approval-effective-mode
                                      execution-session))))
             (authorizationIds .
                               ,(che-run-capability--authorization-ids
                                 execution-session))
             (authorizations .
                             ,(che-run-capability--authorization-facts
                               execution-session))))))
    (che-run-capability-snapshot-create-record
     :revision revision
     :run-id run-id
     :facts facts
     :tool-definitions
     (che-run-capability--copy-tool-definitions tool-definitions)
     :id (che-run-capability--digest
          `((runId . ,run-id)
            (revision . ,revision)
            (facts . ,facts)))
     :created-at (round (* 1000 (float-time))))))

(defun che-run-capability--workspace-authority (facts)
  "Return FACTS with content cleanliness separated from route authority."
  (if (member (alist-get 'status facts) '("dirty" "owned-active"))
      (cons '(status . "owned-active")
            (cl-remove-if (lambda (entry) (memq (car entry) '(status dirty))) facts))
    facts))

(defun che-run-capability-diff (expected actual)
  "Return fact names that differ between EXPECTED and ACTUAL snapshots."
  (let* ((left (che-run-capability-snapshot-facts expected))
         (right (che-run-capability-snapshot-facts actual))
         (keys (delete-dups (append (mapcar #'car left) (mapcar #'car right))))
         changed)
    (dolist (key keys (nreverse changed))
      (unless (equal (if (eq key 'workspace)
                         (che-run-capability--workspace-authority (alist-get key left))
                       (alist-get key left))
                     (if (eq key 'workspace)
                         (che-run-capability--workspace-authority (alist-get key right))
                       (alist-get key right)))
        (push key changed)))))

(defun che-run-capability-tool-allowed-fields (tool-id)
  "Return snapshot fields TOOL-ID may deliberately change.

The returned list is a copy so a caller cannot mutate the registry."
  (copy-sequence
   (cdr (assq tool-id che-run-capability-tool-transition-fields))))

(defun che-run-capability-public-facts (snapshot)
  "Return bounded, non-secret facts suitable for events from SNAPSHOT."
  (let ((facts (che-run-capability-snapshot-facts snapshot)))
    (list
     (cons 'snapshotId (che-run-capability-snapshot-id snapshot))
     (cons 'revision (che-run-capability-snapshot-revision snapshot))
     (cons 'provider (alist-get 'provider facts))
     (cons 'model (alist-get 'model facts))
     (cons 'protocol (alist-get 'protocol facts))
     (cons 'connectionProfileId
           (alist-get 'id (alist-get 'connectionProfile facts)))
     (cons 'connectionProfileRevision
           (alist-get 'revision (alist-get 'connectionProfile facts)))
     (cons 'connectionProfileDigest
           (alist-get 'digest (alist-get 'connectionProfile facts)))
     (cons 'modelProfile (copy-tree (alist-get 'modelProfile facts)))
     (cons 'toolMenuVersion (alist-get 'toolMenuVersion facts))
     (cons 'repositoryIdentity (alist-get 'repositoryIdentity facts))
     (cons 'workTargetRegistryDigest
           (alist-get 'digest (alist-get 'workTargets facts)))
     (cons 'activeWorkTargetId
           (alist-get 'activeTargetId (alist-get 'workTargets facts)))
     (cons 'workspaceId (alist-get 'id (alist-get 'workspace facts)))
     (cons 'planId (alist-get 'id (alist-get 'plan facts)))
     (cons 'planRevision (alist-get 'revision (alist-get 'plan facts))))))

(provide 'che-run-capability)
;;; che-run-capability.el ends here
