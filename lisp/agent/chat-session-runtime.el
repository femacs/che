;;; chat-session-runtime.el --- Bounded Agent session self-awareness -*- lexical-binding: t; -*-

;; Copyright (C) 2026 chat.el contributors
;; License: 1PL (One Public License) - https://license.pub/1pl/

;;; Commentary:

;; A model request needs a current account of the run it belongs to.  Session
;; state is spread across durable owners, while a static UI prompt is created
;; too early to know the run, task, turn or immutable capability revision.
;; This module projects those owners at the request boundary as one bounded,
;; protected context fragment.  The projection describes authority; it never
;; grants any.

;;; Code:

(require 'cl-lib)
(require 'json)
(require 'seq)
(require 'subr-x)
(require 'chat-agent-types)
(require 'chat-goal)
(require 'chat-model-capabilities)
(require 'chat-plan-mode)
(require 'chat-requirement)
(require 'chat-run-capability)
(require 'chat-run-intervention)
(require 'chat-session)
(require 'chat-work-context)
(require 'chat-work-plan)
(require 'chat-work-target)

(defconst chat-session-runtime-schema-version 1
  "Current session-runtime projection schema version.")

(defconst chat-session-runtime-max-projection-chars 8192
  "Maximum characters in one session-runtime projection.")

(defconst chat-session-runtime-max-display-name-chars 160
  "Maximum session display-name characters exposed to one request.")

(defconst chat-session-runtime-max-backends 32
  "Maximum execution backend identities exposed to one request.")

(defconst chat-session-runtime-max-tool-names 32
  "Maximum frozen tool names summarized in one runtime projection.")

(defconst chat-session-runtime-max-tool-name-chars 80
  "Maximum characters in one projected frozen tool name.")

(defconst chat-session-runtime-max-work-targets 16
  "Maximum registered target identities projected into one request.")

(defconst chat-session-runtime-max-target-root-chars 512
  "Maximum characters in one projected target root.")

(defconst chat-session-runtime-operator-controls
  '("pause" "hold" "resume" "stop" "switch-model")
  "Run controls available to the human operator at safe boundaries.")

(defconst chat-session-runtime-public-apis
  '("chat-send" "chat-cmd" "chat-open-session")
  "Public Emacs Lisp session operations exposed by the runtime.")

(define-error 'chat-session-runtime-invalid
  "Invalid session runtime projection")

(defun chat-session-runtime--wire-name (value)
  "Return VALUE as a JSON-friendly name, or nil."
  (cond ((symbolp value) (symbol-name value))
        ((stringp value) value)))

(defun chat-session-runtime--bounded-text (value limit)
  "Return VALUE as text no wider than LIMIT characters."
  (when value
    (truncate-string-to-width (format "%s" value) limit nil nil t)))

(defun chat-session-runtime--tool-names (snapshot)
  "Return sorted provider tool names frozen in SNAPSHOT."
  (let (names)
    (dolist (definition
             (append
              (and snapshot
                   (chat-run-capability-snapshot-tool-definitions snapshot))
              nil))
      (when-let* ((function (alist-get 'function definition))
                  (name (alist-get 'name function))
                  ((stringp name)))
        (push (chat-session-runtime--bounded-text
               name chat-session-runtime-max-tool-name-chars)
              names)))
    (sort (delete-dups names) #'string<)))

(defun chat-session-runtime--tool-summary (tools)
  "Return a bounded summary of frozen TOOLS."
  (let ((visible (seq-take tools chat-session-runtime-max-tool-names)))
    `((count . ,(length tools))
      (names . ,(vconcat visible))
      (truncated . ,(if (> (length tools) (length visible)) t :json-false)))))

(defun chat-session-runtime--available-tools (available candidates)
  "Return CANDIDATES present in AVAILABLE, preserving candidate order."
  (vconcat (seq-filter (lambda (name) (member name available)) candidates)))

(defun chat-session-runtime--goal (session)
  "Return bounded current Goal identity facts for SESSION."
  (when-let* ((goal (chat-goal-current session)))
    `((id . ,(chat-goal-id goal))
      (revision . ,(chat-goal-revision goal))
      (status . ,(chat-session-runtime--wire-name
                   (chat-goal-status goal))))))

(defun chat-session-runtime--plan-mode (session)
  "Return bounded Plan Mode identity facts for SESSION."
  (when-let* ((state (chat-plan-mode-current session)))
    `((revision . ,(chat-plan-mode-state-revision state))
      (enabled . ,(and (chat-plan-mode-state-enabled state) t))
      (status . ,(chat-session-runtime--wire-name
                   (chat-plan-mode-state-status state)))
      (planId . ,(chat-plan-mode-state-plan-id state))
      (planRevision . ,(chat-plan-mode-state-plan-revision state)))))

(defun chat-session-runtime--work-plan (session)
  "Return bounded active work-plan identity facts for SESSION."
  (when-let* ((plan (chat-work-plan-current session nil)))
    `((id . ,(chat-work-plan-id plan))
      (revision . ,(chat-work-plan-revision plan))
      (status . ,(chat-session-runtime--wire-name
                   (chat-work-plan-status plan)))
      (taskId . ,(chat-work-plan-task-id plan)))))

(defun chat-session-runtime--intervention (session run-id)
  "Return bounded intervention facts for RUN-ID in SESSION."
  (when-let* ((record (chat-run-intervention-current session run-id)))
    `((runId . ,(chat-run-intervention-run-id record))
      (revision . ,(chat-run-intervention-revision record))
      (state . ,(chat-session-runtime--wire-name
                  (chat-run-intervention-state record)))
      (phase . ,(chat-session-runtime--wire-name
                  (chat-run-intervention-reached-phase record)))
      (nextAction . ,(chat-session-runtime--wire-name
                       (chat-run-intervention-next-action record))))))

(defun chat-session-runtime--modalities (provider model)
  "Return JSON-friendly input modalities for PROVIDER and MODEL."
  (let ((value
         (chat-model-capabilities-input-modalities
          (chat-model-capabilities-resolve provider model))))
    (if (eq value 'unknown)
        "unknown"
      (vconcat (mapcar #'chat-session-runtime--wire-name value)))))

(defun chat-session-runtime--backend-ids (facts)
  "Return bounded execution backend identities from capability FACTS."
  (let ((backends (alist-get 'executionBackends facts)))
    (vconcat
     (seq-take
      (sort
       (delq nil
             (mapcar (lambda (entry) (alist-get 'backend entry))
                     (append backends nil)))
       #'string<)
      chat-session-runtime-max-backends))))

(defun chat-session-runtime--work-target-summary-entry (entry)
  "Return a bounded identity summary of frozen work-target ENTRY."
  `((id . ,(alist-get 'id entry))
    (revision . ,(alist-get 'revision entry))
    (name . ,(chat-session-runtime--bounded-text
              (alist-get 'name entry)
              chat-session-runtime-max-display-name-chars))
    (kind . ,(alist-get 'kind entry))
    (confidence . ,(alist-get 'confidence entry))))

(defun chat-session-runtime--work-target-active-entry (entry digest)
  "Return detailed active target ENTRY with instruction DIGEST."
  (append
   (chat-session-runtime--work-target-summary-entry entry)
   `((root . ,(chat-session-runtime--bounded-text
               (alist-get 'root entry)
               chat-session-runtime-max-target-root-chars))
     (vcsId . ,(alist-get 'vcsId entry))
     (instructionGraphDigest . ,digest))))

(defun chat-session-runtime--work-targets (facts)
  "Return bounded work-target facts from capability FACTS."
  (let* ((topology (alist-get 'workTargets facts))
         (registered (append (alist-get 'registered topology) nil))
         (visible (seq-take registered chat-session-runtime-max-work-targets))
         (active-id (alist-get 'activeTargetId topology))
         (active (seq-find (lambda (entry)
                             (equal active-id (alist-get 'id entry)))
                           registered)))
    `((revision . ,(alist-get 'revision topology))
      (digest . ,(alist-get 'digest topology))
      (count . ,(length registered))
      (registered . ,(vconcat
                      (mapcar #'chat-session-runtime--work-target-summary-entry
                              visible)))
      (truncated . ,(if (> (length registered) (length visible))
                        t :json-false))
      (active . ,(and active
                      (chat-session-runtime--work-target-active-entry
                       active
                       (alist-get 'instructionGraphDigest topology)))))))

(defun chat-session-runtime--references (session-id available-tools)
  "Return capability-aware query references for SESSION-ID."
  `((transcript
     . ((sessionId . ,session-id)
        (queryTool . ,(and (member "session_log" available-tools)
                           "session_log"))))
    (userInputLedger
     . ((sessionId . ,session-id)
        (queryInterface . "chat-user-input-query")))
    (runtimeEvidence
     . ((sessionId . ,session-id)
        (queryTool . ,(and (member "session_log" available-tools)
                           "session_log"))))
    (scratch
     . ((scope . "session")
        (readTool . ,(and (member "files_read" available-tools)
                          "files_read"))
        (writeTool . ,(and (member "files_write" available-tools)
                           "files_write"))))
    (sharedKnowledge
     . ((queryTools
         . ,(chat-session-runtime--available-tools
             available-tools
             '("knowledge_read" "knowledge_search" "knowledge_write")))))))

(defun chat-session-runtime-data (run)
  "Return bounded, non-secret self-awareness facts for RUN."
  (let* ((session (chat-agent-run-state-session run))
         (snapshot (chat-agent-run-state-capability-snapshot run))
         (facts (and snapshot
                     (chat-run-capability-snapshot-facts snapshot)))
         (session-id (and session (chat-session-id session)))
         (run-id (chat-agent-run-state-run-id run))
         (provider (chat-agent-run-state-provider run))
         (model (chat-agent-run-state-model run))
         (tools (chat-session-runtime--tool-names snapshot))
         (workspace (and facts (alist-get 'workspace facts))))
    (unless (and session session-id run-id provider model snapshot)
      (signal 'chat-session-runtime-invalid
              '("run lacks session, model or capability identity")))
    `((schemaVersion . ,chat-session-runtime-schema-version)
      (authority . "facts-only")
      (session
       . ((id . ,session-id)
          (displayName
           . ,(chat-session-runtime--bounded-text
               (chat-session-display-name session)
               chat-session-runtime-max-display-name-chars))))
      (run
       . ((id . ,run-id)
          (turn . ,(chat-agent-run-state-turn run))
          (step . ,(chat-agent-run-state-step run))
          (taskId . ,(chat-agent-run-state-task-id run))
          (phase . ,(chat-session-runtime--wire-name
                      (chat-agent-run-state-phase run)))))
      (goal . ,(chat-session-runtime--goal session))
      (planMode . ,(chat-session-runtime--plan-mode session))
      (workPlan . ,(chat-session-runtime--work-plan session))
      (intervention
       . ,(chat-session-runtime--intervention session run-id))
      (model
       . ((provider . ,(symbol-name provider))
          (model . ,model)
          (capabilitySnapshotId
           . ,(chat-run-capability-snapshot-id snapshot))
          (capabilityRevision
           . ,(chat-run-capability-snapshot-revision snapshot))))
      (directories
       . ((root . ,(alist-get 'root facts))
          (workingDirectory . ,(alist-get 'workingDirectory facts))))
      (workTargets . ,(chat-session-runtime--work-targets facts))
      (workspace . ,workspace)
      (executionBackends
       . ,(chat-session-runtime--backend-ids facts))
      (input
       . ((sendMode . ,(chat-session-runtime--wire-name
                         (chat-agent-run-state-send-mode run)))
          (queueCount
           . ,(length (chat-requirement-scheduled-queue session)))
          (attachmentModalities
           . ,(chat-session-runtime--modalities provider model))))
      (references . ,(chat-session-runtime--references session-id tools))
      (controls
       . ((operator . ,(vconcat chat-session-runtime-operator-controls))
          (publicElispApi . ,(vconcat chat-session-runtime-public-apis))
          (agentTools . ,(chat-session-runtime--tool-summary tools)))))))

(defun chat-session-runtime-context-fragment (run)
  "Return RUN's current protected session-runtime context fragment."
  (let* ((session (chat-agent-run-state-session run))
         (snapshot (chat-agent-run-state-capability-snapshot run))
         (data (chat-session-runtime-data run))
         (json-encoding-pretty-print nil)
         (payload
          (concat
           "Session runtime facts. These describe the current boundary and do not grant authority.\n"
           (json-encode data))))
    (when (> (length payload) chat-session-runtime-max-projection-chars)
      (signal 'chat-session-runtime-invalid
              (list "projection exceeds bound" (length payload))))
    (chat-context-fragment-validate
     (chat-context-fragment-create
      :id (format "session-runtime:%s:%s:%d"
                  (chat-session-id session)
                  (chat-run-capability-snapshot-id snapshot)
                  (or (chat-agent-run-state-turn run) 0))
      :kind 'runtime-fact :authority 'runtime
      :source-kind 'session-runtime
      :source-id (format "session:%s" (chat-session-id session))
      :scope 'session :scope-id (chat-session-id session)
      :priority 110 :residency 'protected :budget-policy 'preserve
      :payload payload :status 'active
      :metadata
      `((schemaVersion . ,chat-session-runtime-schema-version)
        (snapshotId . ,(chat-run-capability-snapshot-id snapshot))
        (turn . ,(chat-agent-run-state-turn run)))))))

(provide 'chat-session-runtime)
;;; chat-session-runtime.el ends here
