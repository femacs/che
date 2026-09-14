;;; chat-run-capability.el --- Immutable Agent execution capabilities -*- lexical-binding: t; -*-

;; Copyright (C) 2026 chat.el contributors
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
(require 'chat-authorization)
(require 'chat-execution)
(require 'chat-llm)
(require 'chat-connection-profile)
(require 'chat-model-capabilities)
(require 'chat-session)
(require 'chat-work-plan)
(require 'chat-work-target)
(require 'chat-workspace)

(defconst chat-run-capability-model-switch-fields
  '(provider model protocol connectionProfile modelProfile
             toolMenuVersion toolSchemas credential)
  "Snapshot fields an explicit model switch may deliberately replace.")

(defconst chat-run-capability-tool-transition-fields
  '((programming_capability_activate toolMenuVersion toolSchemas)
    (programming_compile_task toolMenuVersion toolSchemas)
    (programming_verification_plan toolMenuVersion toolSchemas)
    (programming_verification_run toolMenuVersion toolSchemas)
    (vcs_workspace workspace workingDirectory)
    (programming_goal_create toolMenuVersion toolSchemas)
    (programming_goal_block toolMenuVersion toolSchemas)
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

(defconst chat-run-capability--durable-fields
  '("id" "revision" "runId" "facts" "toolDefinitions" "createdAt")
  "Exact fields accepted by a durable capability snapshot.")

(cl-defstruct
    (chat-run-capability-snapshot
     (:constructor chat-run-capability-snapshot-create-record))
  "One immutable capability revision used by a model turn and its effects."
  id revision run-id facts tool-definitions created-at)

(defun chat-run-capability--stored-value (data key)
  "Return KEY from durable alist DATA."
  (or (cdr (assq key data))
      (cdr (assoc (symbol-name key) data))))

(defun chat-run-capability--current-record-p (data)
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
                (sort (copy-sequence chat-run-capability--durable-fields)
                      #'string<)))))

(defun chat-run-capability--canonical (value)
  "Return VALUE in a deterministic, printable shape."
  (cond
   ((hash-table-p value)
    (let (entries)
      (maphash (lambda (key item)
                 (push (cons key (chat-run-capability--canonical item))
                       entries))
               value)
      (sort entries
            (lambda (left right)
              (string< (format "%s" (car left))
                       (format "%s" (car right)))))))
   ((vectorp value)
    (vconcat (mapcar #'chat-run-capability--canonical (append value nil))))
   ((and (listp value)
         value
         (seq-every-p (lambda (entry)
                        (and (consp entry) (atom (car entry))))
                      value))
    (sort
     (mapcar (lambda (entry)
               (cons (car entry)
                     (chat-run-capability--canonical (cdr entry))))
             value)
     (lambda (left right)
       (string< (format "%s" (car left))
                (format "%s" (car right))))))
   ((consp value)
    (mapcar #'chat-run-capability--canonical value))
   (t value)))

(defun chat-run-capability--decoded-json-value (value)
  "Normalize decoded JSON VALUE without collapsing an empty object to nil."
  (cond
   ((hash-table-p value)
    (if (zerop (hash-table-count value))
        (make-hash-table :test 'equal)
      (let (entries)
        (maphash
         (lambda (key item)
           (push (cons key (chat-run-capability--decoded-json-value item))
                 entries))
         value)
        (sort entries
              (lambda (left right)
                (string< (format "%s" (car left))
                         (format "%s" (car right))))))))
   ((vectorp value)
    (vconcat
     (mapcar #'chat-run-capability--decoded-json-value (append value nil))))
   ((consp value)
    (mapcar #'chat-run-capability--decoded-json-value value))
   (t value)))

(defun chat-run-capability--json-stable (value)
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
      (chat-run-capability--decoded-json-value
       (json-read-from-string encoded)))))

(defun chat-run-capability--digest (value)
  "Return a JSON-semantic SHA-256 digest of VALUE.
Symbol and string object keys have the same durable identity."
  (secure-hash
   'sha256
   (encode-coding-string
    (prin1-to-string
     (chat-run-capability--canonical
      (chat-run-capability--json-stable value)))
    'utf-8)))

(defun chat-run-capability--directory (value)
  "Return a stable absolute directory for VALUE, or nil."
  (when (and (stringp value) (not (string-blank-p value)))
    (file-name-as-directory
     (if (file-exists-p value)
         (file-truename value)
       (expand-file-name value)))))

(defun chat-run-capability--tool-facts (definitions)
  "Return menu and per-tool schema digests for provider DEFINITIONS."
  (let (schemas)
    (dolist (definition (append definitions nil))
      (let* ((function (alist-get 'function definition))
             (name (alist-get 'name function)))
        (when (stringp name)
          (push (cons name (chat-run-capability--digest function)) schemas))))
    `((toolMenuVersion . ,(chat-run-capability--digest definitions))
      (toolSchemas . ,(sort schemas
                            (lambda (left right)
                              (string< (car left) (car right))))))))

(defun chat-run-capability--credential-facts (provider)
  "Return non-secret authentication capability facts for PROVIDER."
  (let ((config (chat-llm-get-provider-config provider)))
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

(defun chat-run-capability--authorization-ids (session)
  "Return live exact authorization ids effective in SESSION."
  (sort
   (mapcar #'chat-authorization-record-id (chat-authorizations session))
   #'string<))

(defun chat-run-capability--authorization-facts (session)
  "Return bounded live authorization facts effective in SESSION."
  (sort
   (mapcar
    (lambda (record)
      `((id . ,(chat-authorization-record-id record))
        (expiresAt . ,(chat-authorization-record-expires-at record))
        (remainingUses . ,(chat-authorization-record-remaining-uses record))))
    (chat-authorizations session))
   (lambda (left right)
     (string< (alist-get 'id left) (alist-get 'id right)))))

(defun chat-run-capability--workspace-facts (session)
  "Return bounded workspace identity facts for SESSION."
  (when-let* ((workspace (and session (chat-workspace-get session))))
    `((id . ,(chat-workspace-id workspace))
      (status . ,(chat-workspace-status workspace))
      (path . ,(chat-run-capability--directory
                 (chat-workspace-path workspace)))
      (sourceRoot . ,(chat-run-capability--directory
                       (chat-workspace-source-root workspace)))
      (baseRevision . ,(chat-workspace-base-revision workspace))
      (dirty . ,(and (chat-workspace-dirty workspace) t)))))

(defun chat-run-capability--plan-facts (session)
  "Return bounded active work-plan identity facts for SESSION."
  (when-let* ((plan (and session (chat-work-plan-current session))))
    `((id . ,(chat-work-plan-id plan))
      (revision . ,(chat-work-plan-revision plan))
      (status . ,(chat-work-plan-status plan))
      (taskId . ,(chat-work-plan-task-id plan)))))

(defun chat-run-capability--copy-tool-definitions (definitions)
  "Return a private durable copy of provider tool DEFINITIONS."
  (and definitions
       (chat-run-capability--json-stable definitions)))

(defun chat-run-capability-model-profile (provider model request-options)
  "Return the exact durable model profile for one request boundary."
  (chat-run-capability--json-stable
   (append
    (chat-model-capabilities-effective-facts
     provider model request-options)
    `((protocol . ,(symbol-name (chat-llm-provider-protocol provider)))))))

(defun chat-run-capability-to-alist (snapshot)
  "Return a JSON-safe durable representation of SNAPSHOT."
  (when snapshot
    `((id . ,(chat-run-capability-snapshot-id snapshot))
      (revision . ,(chat-run-capability-snapshot-revision snapshot))
      (runId . ,(chat-run-capability-snapshot-run-id snapshot))
      (facts . ,(copy-tree (chat-run-capability-snapshot-facts snapshot)))
      (toolDefinitions .
                       ,(chat-run-capability--copy-tool-definitions
                         (chat-run-capability-snapshot-tool-definitions
                          snapshot)))
      (createdAt . ,(chat-run-capability-snapshot-created-at snapshot)))))

(defun chat-run-capability-from-alist (data)
  "Rebuild and verify one immutable capability snapshot from DATA."
  (when data
    (unless (chat-run-capability--current-record-p data)
      (error "Capability snapshot does not match the current contract"))
    (let* ((id (chat-run-capability--stored-value data 'id))
           (revision (chat-run-capability--stored-value data 'revision))
           (run-id (chat-run-capability--stored-value data 'runId))
           (facts (chat-run-capability--stored-value data 'facts))
           (definitions
            (chat-run-capability--stored-value data 'toolDefinitions))
           (created-at (chat-run-capability--stored-value data 'createdAt))
           (expected
            (and (stringp run-id) (integerp revision)
                 (chat-run-capability--digest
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
      (chat-run-capability-snapshot-create-record
       :id id :revision revision :run-id run-id
       :facts (chat-run-capability--json-stable facts)
       :tool-definitions
       (chat-run-capability--copy-tool-definitions definitions)
       :created-at created-at))))

(cl-defun chat-run-capability-capture
    (&key revision run-id provider model execution-session state-session
          task-id project-root connection-profile request-options
          tool-definitions)
  "Capture one immutable run capability revision from explicit inputs."
  (let* ((root (chat-run-capability--directory
                (or project-root
                    (and state-session
                         (chat-session-root-directory state-session)))))
         (working-directory
          (chat-run-capability--directory
           (and state-session
                (chat-session-working-directory state-session))))
         (tool-facts (chat-run-capability--tool-facts tool-definitions))
         (facts
          (chat-run-capability--json-stable
           `((provider . ,(and provider (symbol-name provider)))
             (model . ,model)
             (protocol . ,(and provider
                                (symbol-name
                                 (chat-llm-provider-protocol provider))))
             (connectionProfile .
                                ,(and connection-profile
                                      (chat-connection-profile-public-facts
                                       connection-profile)))
             (modelProfile .
                           ,(chat-run-capability-model-profile
                             provider model request-options))
             (sessionId . ,(and state-session
                                 (chat-session-id state-session)))
             (executionSessionId . ,(and execution-session
                                          (chat-session-id execution-session)))
             (taskId . ,task-id)
             (root . ,root)
             (workingDirectory . ,working-directory)
             (repositoryIdentity . ,(and root
                                         (chat-run-capability--digest root)))
             (toolMenuVersion . ,(alist-get 'toolMenuVersion tool-facts))
             (toolSchemas . ,(alist-get 'toolSchemas tool-facts))
             (executionBackends . ,(chat-execution-backend-capability-snapshot))
             (credential . ,(chat-run-capability--credential-facts provider))
             (workspace . ,(chat-run-capability--workspace-facts state-session))
             (workTargets . ,(and state-session
                                  (chat-work-target-registry-facts
                                   state-session)))
             (plan . ,(chat-run-capability--plan-facts state-session))
             (approvalMode . ,(and execution-session
                                    (symbol-name
                                     (chat-approval-effective-mode
                                      execution-session))))
             (approvalEnabled . ,(and chat-approval-enabled t))
             (authorizationIds .
                               ,(chat-run-capability--authorization-ids
                                 execution-session))
             (authorizations .
                             ,(chat-run-capability--authorization-facts
                               execution-session))))))
    (chat-run-capability-snapshot-create-record
     :revision revision
     :run-id run-id
     :facts facts
     :tool-definitions
     (chat-run-capability--copy-tool-definitions tool-definitions)
     :id (chat-run-capability--digest
          `((runId . ,run-id)
            (revision . ,revision)
            (facts . ,facts)))
     :created-at (round (* 1000 (float-time))))))

(defun chat-run-capability-diff (expected actual)
  "Return fact names that differ between EXPECTED and ACTUAL snapshots."
  (let* ((left (chat-run-capability-snapshot-facts expected))
         (right (chat-run-capability-snapshot-facts actual))
         (keys (delete-dups (append (mapcar #'car left) (mapcar #'car right))))
         changed)
    (dolist (key keys (nreverse changed))
      (unless (equal (alist-get key left) (alist-get key right))
        (push key changed)))))

(defun chat-run-capability-tool-allowed-fields (tool-id)
  "Return snapshot fields TOOL-ID may deliberately change.

The returned list is a copy so a caller cannot mutate the registry."
  (copy-sequence
   (cdr (assq tool-id chat-run-capability-tool-transition-fields))))

(defun chat-run-capability-public-facts (snapshot)
  "Return bounded, non-secret facts suitable for events from SNAPSHOT."
  (let ((facts (chat-run-capability-snapshot-facts snapshot)))
    (list
     (cons 'snapshotId (chat-run-capability-snapshot-id snapshot))
     (cons 'revision (chat-run-capability-snapshot-revision snapshot))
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

(provide 'chat-run-capability)
;;; chat-run-capability.el ends here
