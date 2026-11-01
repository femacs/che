;;; che-session-runtime.el --- Bounded Agent session self-awareness -*- lexical-binding: t; -*-

;; Copyright (C) 2026 che contributors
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
(require 'che-agent-types)
(require 'che-agent-budget)
(require 'che-goal)
(require 'che-model-capabilities)
(require 'che-plan-mode)
(require 'che-requirement)
(require 'che-run-capability)
(require 'che-run-intervention)
(require 'che-session)
(require 'che-work-context)
(require 'che-work-plan)
(require 'che-work-target)

(defconst che-session-runtime-max-projection-chars 8192
  "Maximum characters in one session-runtime projection.")

(defconst che-session-runtime-max-display-name-chars 160
  "Maximum session display-name characters exposed to one request.")

(defconst che-session-runtime-max-backends 32
  "Maximum execution backend identities exposed to one request.")

(defconst che-session-runtime-max-tool-names 32
  "Maximum frozen tool names summarized in one runtime projection.")

(defconst che-session-runtime-max-tool-name-chars 80
  "Maximum characters in one projected frozen tool name.")

(defconst che-session-runtime-max-work-targets 16
  "Maximum registered target identities projected into one request.")

(defconst che-session-runtime-max-target-root-chars 512
  "Maximum characters in one projected target root.")

(defconst che-session-runtime-operator-controls
  '("pause" "hold" "resume" "stop" "switch-model")
  "Run controls available to the human operator at safe boundaries.")

(defconst che-session-runtime-public-apis
  '("che-send" "che-cmd" "che-open-session")
  "Public Emacs Lisp session operations exposed by the runtime.")

(define-error 'che-session-runtime-invalid
  "Invalid session runtime projection")

(defun che-session-runtime--wire-name (value)
  "Return VALUE as a JSON-friendly name, or nil."
  (cond ((symbolp value) (symbol-name value))
        ((stringp value) value)))

(defun che-session-runtime--bounded-text (value limit)
  "Return VALUE as text no wider than LIMIT characters."
  (when value
    (truncate-string-to-width (format "%s" value) limit nil nil t)))

(defun che-session-runtime--tool-names (snapshot)
  "Return sorted provider tool names frozen in SNAPSHOT."
  (let (names)
    (dolist (definition
             (append
              (and snapshot
                   (che-run-capability-snapshot-tool-definitions snapshot))
              nil))
      (when-let* ((function (alist-get 'function definition))
                  (name (alist-get 'name function))
                  ((stringp name)))
        (push (che-session-runtime--bounded-text
               name che-session-runtime-max-tool-name-chars)
              names)))
    (sort (delete-dups names) #'string<)))

(defun che-session-runtime--tool-summary (tools)
  "Return a bounded summary of frozen TOOLS."
  (let ((visible (seq-take tools che-session-runtime-max-tool-names)))
    `((count . ,(length tools))
      (names . ,(vconcat visible))
      (truncated . ,(if (> (length tools) (length visible)) t :json-false)))))

(defun che-session-runtime--available-tools (available candidates)
  "Return CANDIDATES present in AVAILABLE, preserving candidate order."
  (vconcat (seq-filter (lambda (name) (member name available)) candidates)))

(defun che-session-runtime--goal (session)
  "Return bounded current Goal identity facts for SESSION."
  (when-let* ((goal (che-goal-current session)))
    `((id . ,(che-goal-id goal))
      (revision . ,(che-goal-revision goal))
      (status . ,(che-session-runtime--wire-name
                   (che-goal-status goal))))))

(defun che-session-runtime--plan-mode (session)
  "Return bounded Plan Mode identity facts for SESSION."
  (when-let* ((state (che-plan-mode-current session)))
    `((revision . ,(che-plan-mode-state-revision state))
      (enabled . ,(and (che-plan-mode-state-enabled state) t))
      (status . ,(che-session-runtime--wire-name
                   (che-plan-mode-state-status state)))
      (planId . ,(che-plan-mode-state-plan-id state))
      (planRevision . ,(che-plan-mode-state-plan-revision state)))))

(defun che-session-runtime--work-plan (session &optional task-id)
  "Return SESSION's bounded current work-plan facts scoped to TASK-ID."
  (when-let* ((plan (che-work-plan-current session))
              (in-scope (or (null task-id) (null (che-work-plan-task-id plan))
                          (equal task-id (che-work-plan-task-id plan)))))
    `((id . ,(che-work-plan-id plan))
      (revision . ,(che-work-plan-revision plan))
      (status . ,(che-session-runtime--wire-name
                   (che-work-plan-status plan)))
      (taskId . ,(che-work-plan-task-id plan)))))

(defun che-session-runtime--intervention (session run-id)
  "Return bounded intervention facts for RUN-ID in SESSION."
  (when-let* ((record (che-run-intervention-current session run-id)))
    `((runId . ,(che-run-intervention-run-id record))
      (revision . ,(che-run-intervention-revision record))
      (state . ,(che-session-runtime--wire-name
                  (che-run-intervention-state record)))
      (phase . ,(che-session-runtime--wire-name
                  (che-run-intervention-reached-phase record)))
      (nextAction . ,(che-session-runtime--wire-name
                       (che-run-intervention-next-action record))))))

(defun che-session-runtime--modalities (provider model)
  "Return JSON-friendly input modalities for PROVIDER and MODEL."
  (let ((value
         (che-model-capabilities-input-modalities
          (che-model-capabilities-resolve provider model))))
    (if (eq value 'unknown)
        "unknown"
      (vconcat (mapcar #'che-session-runtime--wire-name value)))))

(defun che-session-runtime--backend-ids (facts)
  "Return bounded execution backend identities from capability FACTS."
  (let ((backends (alist-get 'executionBackends facts)))
    (vconcat
     (seq-take
      (sort
       (delq nil
             (mapcar (lambda (entry) (alist-get 'backend entry))
                     (append backends nil)))
       #'string<)
      che-session-runtime-max-backends))))

(defun che-session-runtime--work-target-summary-entry (entry)
  "Return a bounded identity summary of frozen work-target ENTRY."
  `((id . ,(alist-get 'id entry))
    (revision . ,(alist-get 'revision entry))
    (name . ,(che-session-runtime--bounded-text
              (alist-get 'name entry)
              che-session-runtime-max-display-name-chars))
    (kind . ,(alist-get 'kind entry))
    (confidence . ,(alist-get 'confidence entry))))

(defun che-session-runtime--work-target-active-entry (entry digest)
  "Return detailed active target ENTRY with instruction DIGEST."
  (append
   (che-session-runtime--work-target-summary-entry entry)
   `((root . ,(che-session-runtime--bounded-text
               (alist-get 'root entry)
               che-session-runtime-max-target-root-chars))
     (vcsId . ,(alist-get 'vcsId entry))
     (instructionGraphDigest . ,digest))))

(defun che-session-runtime--work-targets (facts)
  "Return bounded work-target facts from capability FACTS."
  (let* ((topology (alist-get 'workTargets facts))
         (registered (append (alist-get 'registered topology) nil))
         (visible (seq-take registered che-session-runtime-max-work-targets))
         (active-id (alist-get 'activeTargetId topology))
         (active (seq-find (lambda (entry)
                             (equal active-id (alist-get 'id entry)))
                           registered)))
    `((revision . ,(alist-get 'revision topology))
      (digest . ,(alist-get 'digest topology))
      (count . ,(length registered))
      (registered . ,(vconcat
                      (mapcar #'che-session-runtime--work-target-summary-entry
                              visible)))
      (truncated . ,(if (> (length registered) (length visible))
                        t :json-false))
      (active . ,(and active
                      (che-session-runtime--work-target-active-entry
                       active
                       (alist-get 'instructionGraphDigest topology)))))))

(defun che-session-runtime--references (session-id available-tools)
  "Return capability-aware query references for SESSION-ID."
  `((transcript
     . ((sessionId . ,session-id)
        (queryTool . ,(and (member "session_log" available-tools)
                           "session_log"))))
    (userInputLedger
     . ((sessionId . ,session-id)
        (queryInterface . "che-user-input-query")))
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
         . ,(che-session-runtime--available-tools
             available-tools
             '("note_read" "note_search" "note_write")))))))

(defun che-session-runtime--step-budget (run)
  "Return the current RUN step ceiling with explicit unlimited semantics."
  (let* ((limit (che-agent-run-state-max-steps run))
         (ceiling (che-agent-budget-limit limit)))
    `((mode . ,(if ceiling "finite" "unlimited"))
      (limit . ,ceiling)
      (remaining . ,(che-agent-budget-remaining
                     limit (che-agent-run-state-step run))))))

(defun che-session-runtime-data (run)
  "Return bounded, non-secret self-awareness facts for RUN."
  (let* ((session (che-agent-run-state-session run))
         (snapshot (che-agent-run-state-capability-snapshot run))
         (facts (and snapshot
                     (che-run-capability-snapshot-facts snapshot)))
         (session-id (and session (che-session-id session)))
         (run-id (che-agent-run-state-run-id run))
         (provider (che-agent-run-state-provider run))
         (model (che-agent-run-state-model run))
         (tools (che-session-runtime--tool-names snapshot))
         (workspace (and facts (alist-get 'workspace facts))))
    (unless (and session session-id run-id provider model snapshot)
      (signal 'che-session-runtime-invalid
              '("run lacks session, model or capability identity")))
    `((authority . "facts-only")
      (session
       . ((id . ,session-id)
          (displayName
           . ,(che-session-runtime--bounded-text
               (che-session-display-name session)
               che-session-runtime-max-display-name-chars))))
      (run
       . ((id . ,run-id)
          (turn . ,(che-agent-run-state-turn run))
          (step . ,(che-agent-run-state-step run))
          (stepBudget . ,(che-session-runtime--step-budget run))
          (taskId . ,(che-agent-run-state-task-id run))
          (phase . ,(che-session-runtime--wire-name
                      (che-agent-run-state-phase run)))))
      (goal . ,(che-session-runtime--goal session))
      (planMode . ,(che-session-runtime--plan-mode session))
      (workPlan . ,(che-session-runtime--work-plan
                    session (che-agent-run-state-task-id run)))
      (intervention
       . ,(che-session-runtime--intervention session run-id))
      (model
       . ((provider . ,(symbol-name provider))
          (model . ,model)
          (capabilitySnapshotId
           . ,(che-run-capability-snapshot-id snapshot))
          (capabilityRevision
           . ,(che-run-capability-snapshot-revision snapshot))))
      (directories
       . ((root . ,(or (alist-get 'root facts)
                       (alist-get "root" facts nil nil #'equal)
                       (che-session-root-directory session)
                       (che-agent-run-state-project-root run)))
          (workingDirectory . ,(or (alist-get 'workingDirectory facts)
                                   (alist-get "workingDirectory" facts nil nil #'equal)
                                   (che-session-working-directory session)))))
      (workTargets . ,(che-session-runtime--work-targets facts))
      (workspace . ,workspace)
      (executionBackends
       . ,(che-session-runtime--backend-ids facts))
      (input
       . ((sendMode . ,(che-session-runtime--wire-name
                         (che-agent-run-state-send-mode run)))
          (queueCount
           . ,(length (che-requirement-scheduled-queue session)))
          (attachmentModalities
           . ,(che-session-runtime--modalities provider model))))
      (references . ,(che-session-runtime--references session-id tools))
      (controls
       . ((operator . ,(vconcat che-session-runtime-operator-controls))
          (publicElispApi . ,(vconcat che-session-runtime-public-apis))
          (nativeDelegation
           . ((runTool . ,(and (member "subagent_run" tools) "subagent_run"))
              (defaultStepBudget . "unlimited")))
          (agentTools . ,(che-session-runtime--tool-summary tools)))))))

(defun che-session-runtime-context-fragment (run)
  "Return RUN's current protected session-runtime context fragment."
  (let* ((session (che-agent-run-state-session run))
         (snapshot (che-agent-run-state-capability-snapshot run))
         (data (che-session-runtime-data run))
         (json-encoding-pretty-print nil)
         (payload
          (concat
           "Session runtime facts. These describe the current boundary and do not grant authority.\n"
           "Current capability facts supersede historical capability claims. "
           "Historical tool refusals describe their original call and revision, "
           "not a current session-wide disable. Work-target count describes "
           "only the optional registry; workspace and tool facts are separate. "
           "A native child adapter budget of 0 means unlimited steps, not disabled delegation.\n"
           (json-encode data))))
    (when (> (length payload) che-session-runtime-max-projection-chars)
      (signal 'che-session-runtime-invalid
              (list "projection exceeds bound" (length payload))))
    (che-context-fragment-validate
     (che-context-fragment-create
      :id (format "session-runtime:%s:%s:%d"
                  (che-session-id session)
                  (che-run-capability-snapshot-id snapshot)
                  (or (che-agent-run-state-turn run) 0))
      :kind 'runtime-fact :authority 'runtime
      :source-kind 'session-runtime
      :source-id (format "session:%s" (che-session-id session))
      :scope 'session :scope-id (che-session-id session)
      :priority 110 :residency 'protected :budget-policy 'preserve
      :payload payload :status 'active
      :metadata
      `((snapshotId . ,(che-run-capability-snapshot-id snapshot))
        (turn . ,(che-agent-run-state-turn run)))))))

(provide 'che-session-runtime)
;;; che-session-runtime.el ends here
