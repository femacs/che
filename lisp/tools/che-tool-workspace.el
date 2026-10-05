;;; che-tool-workspace.el --- Typed workspace lifecycle tool -*- lexical-binding: t; -*-

;; Copyright (C) 2026 che contributors
;; License: 1PL (One Public License) - https://license.pub/1pl/

;;; Commentary:

;; The Agent sees one closed workspace operation grammar.  Inspection produces
;; an immutable observation revision; every mutation must present that revision
;; and the exact owned workspace id before approval and execution.

;;; Code:

(require 'cl-lib)
(require 'seq)
(require 'subr-x)
(require 'che-files)
(require 'che-session)
(require 'che-tool-forge)
(require 'che-workspace)

(defvar che-tool-caller-current-session nil)
(defvar che-tool-caller-current-state-session nil)

(defconst che-tool-workspace--operations
  '("inspect" "create" "attach-owned" "release" "reconcile")
  "Closed workspace operation names accepted from a model.")

(defun che-tool-workspace--state-session ()
  "Return the persistent session that owns workspace state."
  (or che-tool-caller-current-state-session
      che-tool-caller-current-session))

(defun che-tool-workspace--symbolize-object (value)
  "Recursively convert JSON object keys in VALUE to symbols."
  (cond
   ((hash-table-p value)
    (let (result)
      (maphash (lambda (key item)
                 (push (cons (intern (format "%s" key))
                             (che-tool-workspace--symbolize-object item))
                       result))
               value)
      (nreverse result)))
   ((vectorp value)
    (mapcar #'che-tool-workspace--symbolize-object (append value nil)))
   ((and (listp value)
         (seq-every-p (lambda (entry)
                        (and (consp entry)
                             (or (symbolp (car entry))
                                 (stringp (car entry)))))
                      value))
    (mapcar (lambda (entry)
              (cons (if (symbolp (car entry))
                        (car entry)
                      (intern (format "%s" (car entry))))
                    (che-tool-workspace--symbolize-object (cdr entry))))
            value))
   ((listp value)
    (mapcar #'che-tool-workspace--symbolize-object value))
   (t value)))

(defun che-tool-workspace--plan (call)
  "Return the normalized workspace plan represented by CALL."
  (let* ((arguments (plist-get call :arguments))
         (prepared (or (cdr (assoc "__normalized_plan" arguments))
                       (cdr (assq '__normalized_plan arguments)))))
    (or prepared
        (let* ((raw (che-tool-workspace--symbolize-object arguments))
               (operation (alist-get 'operation raw))
               (workspace-id (alist-get 'workspace_id raw))
               (revision (alist-get 'observation_revision raw))
               (source-root (alist-get 'source_root raw))
               (base-revision (alist-get 'base_revision raw))
               (discard (eq (alist-get 'discard_changes raw) t)))
          (unless (member operation che-tool-workspace--operations)
            (error "Unknown workspace operation: %s" operation))
          (when (member operation '("create" "attach-owned" "release" "reconcile"))
            (unless (and (stringp revision) (not (string-empty-p revision)))
              (error "%s requires observation_revision from inspect" operation)))
          (when (member operation '("attach-owned" "release" "reconcile"))
            (unless (and (stringp workspace-id) (not (string-empty-p workspace-id)))
              (error "%s requires workspace_id from inspect" operation)))
          (when (equal operation "create")
            (unless (and (stringp source-root) (not (string-empty-p source-root)))
              (error "create requires source_root"))
            (setq source-root (file-name-as-directory
                               (file-truename source-root)))
            (when (bound-and-true-p che-tool-caller-current-session)
              (che-files--safe-path-p source-root))
            (let ((source
                   (che-workspace-resolve-source source-root base-revision)))
              (setq source-root (plist-get source :source-root)
                    base-revision (plist-get source :base-revision))))
          `((operation . ,(concat "workspace." operation))
            (action . ,operation)
            (workspaceId . ,workspace-id)
            (observationRevision . ,revision)
            (sourceRoot . ,source-root)
            (baseRevision . ,base-revision)
            (discardChanges . ,(and discard t)))))))

(defun che-tool-workspace--prepare (tool call)
  "Normalize CALL and derive exact effects from TOOL."
  (let* ((plan (che-tool-workspace--plan call))
         (action (alist-get 'action plan))
         (workspace-id (alist-get 'workspaceId plan))
         (state-session (che-tool-workspace--state-session))
         (owned (and workspace-id state-session
                     (che-workspace-get state-session)))
         (derived (copy-che-forged-tool tool)))
    (when (and owned
               (equal workspace-id (che-workspace-id owned))
               (null (alist-get 'sourceRoot plan)))
      (setcdr (assq 'sourceRoot plan) (che-workspace-source-root owned)))
    (setf (che-forged-tool-effects derived)
          (pcase action
            ("inspect" '(read))
            ((or "attach-owned" "reconcile") '(read state))
            ("create" '(read write state))
            ("release" '(read write destructive state)))
          (che-forged-tool-parameters derived)
          '((:name "__normalized_plan" :type "object" :required t)))
    (list :tool derived
          :call (list :id (plist-get call :id)
                      :name "vcs_workspace"
                      :arguments `(("__normalized_plan" . ,plan))))))

(defun che-tool-workspace--resources (call)
  "Return exact scheduler and approval resources for CALL."
  (let* ((plan (che-tool-workspace--plan call))
         (action (alist-get 'action plan))
         (source-root (alist-get 'sourceRoot plan))
         (workspace-id (alist-get 'workspaceId plan))
         (writep (not (equal action "inspect")))
         (mode (if writep 'write 'read))
         resources)
    (push (list :resource
                (concat "workspace:"
                        (or workspace-id
                            (and (che-tool-workspace--state-session)
                                 (che-session-id
                                  (che-tool-workspace--state-session)))
                            "absent"))
                :mode mode :exclusive writep)
          resources)
    (when source-root
      (push (list :resource
                  (concat "repository:"
                          (secure-hash 'sha256 source-root))
                  :mode mode :exclusive writep)
            resources))
    (nreverse resources)))

(defun che-tool-workspace--result (observation)
  "Return a stable tool result for OBSERVATION."
  `((status . "observed")
    (observation . ,(che-workspace-observation-to-alist observation))))

(defun che-tool-workspace-run (plan)
  "Execute normalized workspace PLAN for the current session."
  (let* ((session (che-tool-workspace--state-session))
         (action (alist-get 'action plan))
         (workspace-id (alist-get 'workspaceId plan))
         (revision (alist-get 'observationRevision plan)))
    (unless (che-session-p session)
      (error "Workspace operation requires a live session"))
    (condition-case err
        (che-tool-workspace--result
         (pcase action
           ("inspect"
            (che-workspace-inspect session workspace-id))
           ("create"
            (let ((workspace
                   (che-workspace-enable-worktree
                    session (alist-get 'sourceRoot plan)
                    :revision (alist-get 'baseRevision plan)
                    :expected-revision revision)))
              (che-workspace-inspect session (che-workspace-id workspace))))
           ("attach-owned"
            (che-workspace-attach-owned session workspace-id revision))
           ("release"
            (che-workspace-release session
                                    (alist-get 'discardChanges plan)
                                    workspace-id revision))
           ("reconcile"
            (let ((workspace (che-workspace-get session)))
              (unless (and workspace
                           (equal workspace-id (che-workspace-id workspace)))
                (signal 'che-workspace-ownership-mismatch
                        (list workspace-id)))
              (che-workspace-reconcile workspace session revision)))))
      ((che-workspace-occupied che-workspace-dirty che-workspace-ownership-mismatch
        che-workspace-stale-observation che-workspace-return-invalid)
       `((status . "refused")
         (errorType . ,(symbol-name (car err)))
         (message . ,(error-message-string err))
         (observation . ,(che-workspace-observation-to-alist
                          (che-workspace-inspect session workspace-id))))))))

(defun che-tool-workspace--run-async (arguments success failure)
  "Execute ARGUMENTS and publish SUCCESS only after Session adoption.
Git lifecycle effects are never replayed when publication fails."
  (let* ((session (che-tool-workspace--state-session))
         (plan (car arguments))
         cancelled settled result handle)
    (cl-labels ((fail (message)
                 (unless (or cancelled settled)
                   (setq settled t) (funcall failure message)))
                (done (_session _committed)
                 (unless (or cancelled settled)
                   (condition-case err
                       (let ((observed (che-tool-workspace--result
                                        (che-workspace-inspect session))))
                         (setq settled t) (funcall success observed))
                     (error (fail (error-message-string err)))))))
      (condition-case err
          (let ((che-workspace--session-publication-handle nil)
                (che-workspace--session-publication-continuation #'done)
                (che-workspace--session-publication-error #'fail))
            (setq result (che-tool-workspace-run plan)
                  handle che-workspace--session-publication-handle)
            (unless handle
              (setq settled t) (funcall success result)))
        (error (fail (error-message-string err)))))
    (lambda ()
      (setq cancelled t)
      (when (and handle (not (che-session-store-handle-done-p handle)))
        (che-session-store-cancel (che-session-storage session) handle)))))

(defun che-tool-workspace-register-built-in-tool ()
  "Register the Agent-visible typed workspace lifecycle tool."
  (che-tool-forge-register
   (make-che-forged-tool
    :id 'vcs_workspace
    :name "VCS Workspace"
    :description
    (concat "Inspect or change the current session-owned Git workspace. "
            "Inspect first; mutations require its exact workspace id and "
            "observation revision. Foreign workspaces are never adopted.")
    :language 'elisp
    :parameters
    '((:name "operation" :type "string" :required t
       :enum ("inspect" "create" "attach-owned" "release" "reconcile"))
      (:name "workspace_id" :type "string" :required nil)
      (:name "observation_revision" :type "string" :required nil)
      (:name "source_root" :type "string" :required nil)
      (:name "base_revision" :type "string" :required nil)
      (:name "discard_changes" :type "boolean" :required nil))
    :owner 'workspace
    :sensitivity 'project
    :effects '(read)
    :capability-fields '(workspace workingDirectory)
    :prepare-function #'che-tool-workspace--prepare
    :compiled-function #'che-tool-workspace-run
    :async-function #'che-tool-workspace--run-async
    :resource-function #'che-tool-workspace--resources
    :is-active t)))

(che-tool-workspace-register-built-in-tool)

(provide 'che-tool-workspace)
;;; che-tool-workspace.el ends here
