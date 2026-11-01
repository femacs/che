;;; che-tui-workflows.el --- Core che workflows (Approval, Plan, Diff, Rewind, Context, Tasks) for TUI -*- lexical-binding: t -*-

;; Copyright (C) 2026 che contributors
;; License: 1PL (One Public License) - https://license.pub/1pl/

;;; Commentary:

;; P1 & P3 workflow bridge layer for the che TUI, shared 100% across the
;; Eliscript and Emacs runtimes:
;;   - P1.1: Mode & Approval (`/mode', `/approve', interactive terminal
;;     tool approval prompt `[y] once / [s] session / [a] always / [n] deny'
;;     wired into `che-approval-decision-function').
;;   - P1.2: Plan Mode & Work Plan (`/plan [show|on|approve|reject|cancel]')
;;     wired into `che-plan-mode' and `che-work-plan'.
;;   - P1.3: Diff, Changed Files & Checkpoint Rewind (`/diff', `/rewind',
;;     `/undo') wired into `che-changed-files' and `che-checkpoint'.
;;   - P1.4: Context Budget & Compaction (`/context', `/compact') wired into
;;     `che-context-budget' and `che-context'.
;;   - P3: Platform & Orchestration (`/tasks', `/jobs', `/timers', `/goal',
;;     `/skills', `/worktree', `/export', `/copy').

;;; Code:

(require 'cl-lib)
(require 'subr-x)
(require 'seq)
(require 'che-session)
(require 'che-session-export)
(require 'che-approval)
(require 'che-plan-mode)
(require 'che-work-plan)
(require 'che-changed-files)
(require 'che-checkpoint)
(require 'che-context-budget)
(require 'che-goal)
(require 'che-workspace)
(require 'che-skill)
(require 'che-task)
(require 'che-timer)
(require 'che-tui-term)
(require 'che-tui-render)

(declare-function che-session-id "che-session" (session))
(declare-function che-session-working-directory "che-session" (session))
(declare-function che-session-messages "che-session" (session))
(declare-function che-session-approval-mode "che-session" (session))
(declare-function che-session-set-approval-mode "che-session" (session mode))
(declare-function che-approval-normalize-mode "che-approval-mode" (mode))
(declare-function che-approval-effective-mode "che-approval" (&optional session))
(declare-function che-approval-mode-report "che-approval" (&optional session))
(declare-function che-approval--risk-level "che-approval" (tool-id))
(declare-function che-approval--summarize-arguments "che-approval" (arguments))
(declare-function che-approval--command-refusal "che-approval" (tool-id arguments))
(declare-function che-approval--refusal-text "che-approval" (refusal))
(declare-function che-plan-mode-active-p "che-plan-mode" (&optional session))
(declare-function che-plan-mode-current "che-plan-mode" (&optional session))
(declare-function che-plan-mode-state-revision "che-plan-mode" (state))
(declare-function che-plan-mode-enter "che-plan-mode" (session &optional continuation))
(declare-function che-plan-mode-approve "che-plan-mode" (session revision &optional continuation))
(declare-function che-plan-mode-reject "che-plan-mode" (session revision feedback &optional continuation))
(declare-function che-plan-mode-cancel "che-plan-mode" (session revision &optional continuation))
(declare-function che-plan-mode-ui-projection "che-plan-mode" (&optional session))
(declare-function che-work-plan-current "che-work-plan" (session))
(declare-function che-work-plan-id "che-work-plan" (plan))
(declare-function che-work-plan-revision "che-work-plan" (plan))
(declare-function che-work-plan-status "che-work-plan" (plan))
(declare-function che-work-plan-objective "che-work-plan" (plan))
(declare-function che-work-plan-items "che-work-plan" (plan))
(declare-function che-work-plan-item-id "che-work-plan" (item))
(declare-function che-work-plan-item-title "che-work-plan" (item))
(declare-function che-work-plan-item-status "che-work-plan" (item))
(declare-function che-work-plan-item-blocker-reason "che-work-plan" (item))
(declare-function che-changed-files-current "che-changed-files" (session))
(declare-function che-changed-files-ui-projection "che-changed-files" (session))
(declare-function che-changed-file-entry-path "che-changed-files" (entry))
(declare-function che-changed-file-entry-operation "che-changed-files" (entry))
(declare-function che-checkpoint-list "che-checkpoint" (&optional session-id))
(declare-function che-checkpoint-get "che-checkpoint" (id &optional session-id))
(declare-function che-checkpoint-id "che-checkpoint" (cp))
(declare-function che-checkpoint-session-id "che-checkpoint" (cp))
(declare-function che-checkpoint-reason "che-checkpoint" (cp))
(declare-function che-checkpoint-created-at "che-checkpoint" (cp))
(declare-function che-checkpoint-files "che-checkpoint" (cp))
(declare-function che-checkpoint-rollback-code "che-checkpoint" (checkpoint &optional force))
(declare-function che-checkpoint-rollback-conversation "che-checkpoint" (checkpoint session))
(declare-function che-checkpoint-rollback-both "che-checkpoint" (checkpoint session &optional force))
(declare-function che-context-budget-measurements "che-context-budget" (&optional session))
(declare-function che-context-budget-percent "che-context-budget" (&optional session))
(declare-function che-context-budget-state "che-context-budget" (&optional session))
(declare-function che-context-compact-session "che-context" (session max-tokens &optional summary kind continuation))
(declare-function che-context-compact-session-with-llm "che-context" (session callback error-callback &optional max-tokens))
(declare-function che-session-export-markdown "che-session-export" (session))
(declare-function che-session-export-write "che-session-export" (session filename &optional overwrite))
(declare-function che-task-list "che-task" (&optional session-id))
(declare-function che-task-get "che-task" (id))
(declare-function che-task-id "che-task" (task))
(declare-function che-task-kind "che-task" (task))
(declare-function che-task-title "che-task" (task))
(declare-function che-task-status "che-task" (task))
(declare-function che-task-cancel "che-task" (id &optional reason session))
(declare-function che-task-resume "che-task" (id))
(declare-function che-shell-job-status "che-shell-job" (job))
(declare-function che-shell-job-cancel "che-shell-job" (job))
(declare-function che-timer-list "che-timer" (&optional session-id))
(declare-function che-runtime-timer-id "che-timer" (timer))
(declare-function che-runtime-timer-status "che-timer" (timer))
(declare-function che-runtime-timer-continuation-kind "che-timer" (timer))
(declare-function che-runtime-timer-deadline-ms "che-timer" (timer))
(declare-function che-timer-cancel "che-timer" (id &optional expected-revision reason))
(declare-function che-goal-current "che-goal" (session))
(declare-function che-goal-id "che-goal" (goal))
(declare-function che-goal-revision "che-goal" (goal))
(declare-function che-goal-status "che-goal" (goal))
(declare-function che-goal-objective "che-goal" (goal))
(declare-function che-goal-stopping-condition "che-goal" (goal))
(declare-function che-goal-create "che-goal" (session objective success-criteria stopping-condition &rest args))
(declare-function che-goal-pause "che-goal" (session goal-id expected-revision &optional committed-continuation))
(declare-function che-goal-resume "che-goal" (session goal-id expected-revision &optional committed-continuation))
(declare-function che-goal-cancel "che-goal" (session goal-id expected-revision &optional committed-continuation))
(declare-function che-goal-clear "che-goal" (session &optional committed-continuation))
(declare-function che-skill-list "che-skill" (&optional project-root))
(declare-function che-skill-resolve "che-skill" (id &optional project-root))
(declare-function che-skill-id "che-skill" (skill))
(declare-function che-skill-revision "che-skill" (skill))
(declare-function che-skill-description "che-skill" (skill))
(declare-function che-skill-tools "che-skill" (skill))
(declare-function che-skill-source "che-skill" (skill))
(declare-function che-workspace-inspect "che-workspace" (session &optional workspace-id))
(declare-function che-workspace-observation-state "che-workspace" (obs))
(declare-function che-workspace-observation-path "che-workspace" (obs))
(declare-function che-workspace-observation-source-root "che-workspace" (obs))
(declare-function che-workspace-observation-base-revision "che-workspace" (obs))
(declare-function che-workspace-observation-dirty "che-workspace" (obs))
(declare-function che-workspace-enable-worktree "che-workspace" (session source-root &rest args))
(declare-function che-workspace-release "che-workspace" (session &optional discard-changes workspace-id expected-revision))
(declare-function che-tui--commit-session "che-tui" (session &optional handle))
(declare-function che-tui--store-established-p "che-tui" (session))
(declare-function che-session-save-state-async "che-session" (session &optional continuation context))

(defvar che-approval-mode)
(defvar che-context-max-tokens)
(defvar che-tui-approval-input-function nil
  "Optional test hook called as (TOOL-ID ARGUMENTS SESSION) to supply approval input.")

(defun che-tui-workflow-with-save-bridge (fn)
  "Call FN routing `che-session-save-state' through `che-session-save-state-async'
when a session already owns an ordered `che-session-store'."
  (let ((orig-save (and (fboundp 'che-session-save-state)
                        (symbol-function 'che-session-save-state))))
    (if (not orig-save)
        (funcall fn)
      (cl-letf (((symbol-function 'che-session-save-state)
                 (lambda (sess)
                   (if (and (fboundp 'che-tui--store-established-p)
                            (che-tui--store-established-p sess)
                            (fboundp 'che-session-save-state-async))
                       (let ((h (che-session-save-state-async sess)))
                         (when (fboundp 'che-tui--commit-session)
                           (che-tui--commit-session sess h))
                         t)
                     (funcall orig-save sess)))))
        (funcall fn)))))

;; ------------------------------------------------------------------
;; P1.1: Mode & Interactive Tool Approval Card
;; ------------------------------------------------------------------

(defun che-tui-workflow-approval-decide (tool-id arguments &optional session)
  "Interactive TUI decision function for `che-approval-decision-function'.
Renders a terminal approval card with tool, risk, arguments, and optional diff,
then prompts `[y] allow once / [s] allow session / [a] allow always / [n] deny'."
  (let* ((risk (or (and (fboundp 'che-approval--risk-level)
                        (ignore-errors (che-approval--risk-level tool-id)))
                   'medium))
         (risk-str (pcase risk
                     ('high (che-tui--bold-red "HIGH"))
                     ('low (che-tui--green "LOW"))
                     (_ (che-tui--yellow "MEDIUM"))))
         (arg-summary (if (fboundp 'che-approval--summarize-arguments)
                          (ignore-errors (che-approval--summarize-arguments arguments))
                        (format "%S" arguments)))
         (refusal (and (fboundp 'che-approval--command-refusal)
                       (ignore-errors (che-approval--command-refusal tool-id arguments))))
         (refusal-txt (and refusal
                           (fboundp 'che-approval--refusal-text)
                           (ignore-errors (che-approval--refusal-text refusal))))
         (diff-info (che-tui-render--extract-edit-diff tool-id arguments))
         (diff-lines (and diff-info (seq-take (plist-get diff-info :lines) 16)))
         (card-lines
          (delq nil
                (append
                 (list (format "Tool      : %s  [Risk: %s]"
                               (che-tui--bold-cyan (format "%s" tool-id))
                               risk-str)
                       (format "Arguments : %s" (or arg-summary "(none)")))
                 (when refusal-txt
                   (list (che-tui--yellow (format "Gate Note : %s" refusal-txt))))
                 (when diff-lines
                   (cons (che-tui--dim "Preview   :") diff-lines))
                 (list ""
                       (concat (che-tui--bold-green "[y]") " allow once  ·  "
                               (che-tui--bold-cyan "[s]") " allow session  ·  "
                               (che-tui--bold-magenta "[a]") " allow always  ·  "
                               (che-tui--bold-red "[n]") " deny"))))))
    (princ (concat "\n"
                   (che-tui-term-box "⚠ Tool Approval Required"
                                     card-lines
                                     nil
                                     #'che-tui--yellow)))
    (let* ((raw (if che-tui-approval-input-function
                    (funcall che-tui-approval-input-function tool-id arguments session)
                  (condition-case nil
                      (read-from-minibuffer
                       (che-tui--bold-yellow "  Approve tool call? [y/s/a/n] (default y): "))
                    (end-of-file "n"))))
           (ans (downcase (string-trim (or raw "")))))
      (pcase ans
        ((or "" "y" "yes" "o" "once" "allow once")
         (princ (che-tui--green "  ✓ Approved (once)\n"))
         'allow-once)
        ((or "s" "session" "allow session")
         (princ (che-tui--cyan "  ✓ Approved (for this session)\n"))
         'allow-session)
        ((or "a" "always" "r" "remember" "allow operation")
         (princ (che-tui--magenta "  ✓ Approved (remembered operation)\n"))
         'allow-operation)
        (_
         (princ (che-tui--red "  ✗ Denied by user\n"))
         'deny)))))

(defun che-tui-workflow-set-approval-mode (session mode-str)
  "Set SESSION's approval mode from MODE-STR (`manual', `guarded', `dangerous', `auto')."
  (let* ((clean (downcase (string-trim (or mode-str ""))))
         (normalized
          (cond
           ((member clean '("auto" "guarded" "guard")) 'guarded)
           ((member clean '("manual" "ask" "prompt")) 'manual)
           ((member clean '("dangerous" "yolo" "all")) 'dangerous)
           (t (and (fboundp 'che-approval-normalize-mode)
                   (che-approval-normalize-mode clean))))))
    (if (not normalized)
        (princ (che-tui--red
                (format "Unknown approval mode %S. Choose: manual | guarded | dangerous\n"
                        mode-str)))
      (when (fboundp 'che-session-set-approval-mode)
        (let ((handle (ignore-errors (che-session-set-approval-mode session normalized))))
          (when (fboundp 'che-tui--commit-session)
            (che-tui--commit-session session handle))))
      (setq che-approval-mode normalized)
      (princ (format "Approval mode set to: %s\n"
                     (che-tui--bold-cyan (symbol-name normalized)))))))

(defun che-tui-workflow-mode (session arg)
  "Handle `/mode [act|plan|auto|manual|guarded|dangerous]' for SESSION."
  (let ((clean (downcase (string-trim (or arg "")))))
    (cond
     ((string-empty-p clean)
      (let ((plan-on (and (fboundp 'che-plan-mode-active-p)
                          (ignore-errors (che-plan-mode-active-p session))))
            (app (or (and (fboundp 'che-approval-effective-mode)
                          (ignore-errors (che-approval-effective-mode session)))
                     'manual))
            (report (and (fboundp 'che-approval-mode-report)
                         (ignore-errors (che-approval-mode-report session)))))
        (princ (format "Execution mode : %s\nApproval mode  : %s%s\n"
                       (if plan-on
                           (che-tui--bold-yellow "Plan (read-only research & planning)")
                         (che-tui--bold-cyan "Act (normal tool execution)"))
                       (che-tui--bold (symbol-name app))
                       (if report (che-tui--dim (format " (%s)" report)) "")))))
     ((member clean '("toggle" "switch"))
      (if (and (fboundp 'che-plan-mode-active-p)
               (ignore-errors (che-plan-mode-active-p session)))
          (che-tui-workflow-plan session "cancel")
        (che-tui-workflow-plan session "on")))
     ((member clean '("plan" "plan-on"))
      (che-tui-workflow-plan session "on"))
     ((member clean '("act" "code" "plan-off"))
      (if (and (fboundp 'che-plan-mode-active-p)
               (ignore-errors (che-plan-mode-active-p session)))
          (che-tui-workflow-plan session "cancel")
        (princ (format "Switched to %s mode.\n" (che-tui--bold-cyan "Act")))))
     (t
      (che-tui-workflow-set-approval-mode session clean)))))

;; ------------------------------------------------------------------
;; P1.2: Plan Mode & Work Plan (/plan)
;; ------------------------------------------------------------------

(defun che-tui-workflow-render-work-plan (session)
  "Render SESSION's Plan Mode state and active `che-work-plan' item table."
  (let* ((plan-mode-on (and (fboundp 'che-plan-mode-active-p)
                            (ignore-errors (che-plan-mode-active-p session))))
         (pm-proj (and (fboundp 'che-plan-mode-ui-projection)
                       (ignore-errors (che-plan-mode-ui-projection session))))
         (work-plan (and (fboundp 'che-work-plan-current)
                         (ignore-errors (che-work-plan-current session)))))
    (princ (concat "\n" (che-tui-term-labeled-rule "Plan & Work Plan Status") "\n"))
    (princ (format "  Plan Mode : %s%s\n"
                   (if plan-mode-on
                       (che-tui--bold-yellow "ACTIVE (read-only research & planning)")
                     (che-tui--dim "inactive (Act mode)"))
                   (if (and pm-proj (plist-get pm-proj :status))
                       (che-tui--dim (format " · state: %s" (plist-get pm-proj :status)))
                     "")))
    (if (null work-plan)
        (princ (che-tui--dim "  Work Plan : (No active work plan in this session)\n"))
      (let* ((pid (che-work-plan-id work-plan))
             (rev (che-work-plan-revision work-plan))
             (status (che-work-plan-status work-plan))
             (obj (che-work-plan-objective work-plan))
             (items (che-work-plan-items work-plan))
             (done (seq-count (lambda (it)
                                (memq (che-work-plan-item-status it) '(completed skipped)))
                              items))
             (total (length items))
             (pct (if (> total 0) (round (* 100.0 (/ (float done) total))) 0)))
        (princ (format "  Work Plan : %s %s\n"
                       (che-tui--bold pid)
                       (che-tui--dim (format "(rev %d · %s)" rev status))))
        (princ (format "  Objective : %s\n" (che-tui--cyan (or obj ""))))
        (princ (format "  Progress  : %s %d/%d (%d%%)\n\n"
                       (che-tui-term-progress-bar pct 18)
                       done total pct))
        (cl-loop for item in items
                 for idx from 1
                 for st = (che-work-plan-item-status item)
                 for title = (che-work-plan-item-title item)
                 for blocker = (che-work-plan-item-blocker-reason item)
                 for badge = (pcase st
                               ('completed (che-tui--bold-green "[x]"))
                               ('in-progress (che-tui--bold-yellow "[~]"))
                               ('blocked (che-tui--bold-red "[!]"))
                               ('skipped (che-tui--dim "[-]"))
                               (_ (che-tui--dim "[ ]")))
                 do (princ (format "    %s %d. %s%s\n"
                                   badge idx
                                   (if (eq st 'in-progress) (che-tui--bold title) title)
                                   (if blocker
                                       (che-tui--red (format " (blocked: %s)" blocker))
                                     ""))))))
    (princ (concat (che-tui--dim "  Commands  : /plan on · /plan approve · /plan reject <note> · /plan cancel")
                   "\n"
                   (che-tui-term-rule) "\n"))))

(defun che-tui-workflow-plan (session arg)
  "Handle `/plan [show|on|enter|approve|reject <note>|cancel]' for SESSION."
  (let* ((trimmed (string-trim (or arg "")))
         (space (string-match "[[:space:]]+" trimmed))
         (sub (downcase (if space (substring trimmed 0 space) trimmed)))
         (rest (if space (string-trim (substring trimmed (match-end 0))) ""))
         (cur-state (and (fboundp 'che-plan-mode-current)
                         (ignore-errors (che-plan-mode-current session))))
         (cur-rev (or (and cur-state
                           (fboundp 'che-plan-mode-state-revision)
                           (ignore-errors (che-plan-mode-state-revision cur-state)))
                      1)))
    (pcase sub
      ((or "" "show" "status")
       (che-tui-workflow-render-work-plan session))
      ((or "on" "enter" "start")
       (condition-case err
           (let ((h (che-plan-mode-enter session)))
             (when (fboundp 'che-tui--commit-session)
               (che-tui--commit-session session h))
             (princ (format "%s Plan Mode enabled (read-only research & planning).\n"
                            (che-tui--bold-yellow "✓"))))
         (error
          (princ (che-tui--red (format "Plan Mode: %s\n" (error-message-string err)))))))
      ("approve"
       (condition-case err
           (let ((h (che-plan-mode-approve session cur-rev)))
             (when (fboundp 'che-tui--commit-session)
               (che-tui--commit-session session h))
             (princ (format "%s Plan approved. Returning to Act mode.\n"
                            (che-tui--bold-green "✓"))))
         (error
          (princ (che-tui--red (format "Plan Mode: %s\n" (error-message-string err)))))))
      ("reject"
       (if (string-empty-p rest)
           (princ (che-tui--red "Usage: /plan reject <feedback note>\n"))
         (condition-case err
             (let ((h (che-plan-mode-reject session cur-rev rest)))
               (when (fboundp 'che-tui--commit-session)
                 (che-tui--commit-session session h))
               (princ (format "%s Plan returned for revision: %s\n"
                              (che-tui--yellow "↺") rest)))
           (error
            (princ (che-tui--red (format "Plan Mode: %s\n" (error-message-string err))))))))
      ((or "cancel" "off" "exit")
       (condition-case err
           (let ((h (che-plan-mode-cancel session cur-rev)))
             (when (fboundp 'che-tui--commit-session)
               (che-tui--commit-session session h))
             (princ (format "%s Exited Plan Mode.\n" (che-tui--cyan "✓"))))
         (error
          (princ (che-tui--red (format "Plan Mode: %s\n" (error-message-string err)))))))
      (_
       (princ (che-tui--red
               "Usage: /plan [show | on | approve | reject <note> | cancel]\n"))))))

;; ------------------------------------------------------------------
;; P1.3: Diff, Changed Files & Checkpoint Rewind (/diff, /rewind, /undo)
;; ------------------------------------------------------------------

(defun che-tui-workflow-diff (session &optional file-arg)
  "Render session changed files and colored Git Unified Diff for SESSION."
  (let* ((dir (file-name-as-directory
               (expand-file-name
                (or (che-session-working-directory session) default-directory))))
         (target (string-trim (or file-arg "")))
         (cf-proj (and (fboundp 'che-changed-files-ui-projection)
                       (ignore-errors (che-changed-files-ui-projection session)))))
    (princ (concat "\n" (che-tui-term-labeled-rule "Workspace Diff & Changed Files") "\n"))
    (when (and cf-proj (plist-get cf-proj :entries))
      (princ (che-tui--bold "  Session Tracked File Changes:\n"))
      (dolist (entry (plist-get cf-proj :entries))
        (let ((p (if (fboundp 'che-changed-file-entry-path)
                     (che-changed-file-entry-path entry)
                   (or (plist-get entry :path) (alist-get 'path entry))))
              (k (if (fboundp 'che-changed-file-entry-operation)
                     (che-changed-file-entry-operation entry)
                   (or (plist-get entry :kind) (alist-get 'kind entry) 'modified))))
          (when p
            (princ (format "    %s %s\n"
                           (che-tui--yellow (format "[%-8s]" k))
                           (che-tui-term-file-link (expand-file-name p dir) p))))))
      (princ "\n"))
    (let ((default-directory dir)
          (stat-out "")
          (diff-out ""))
      (with-temp-buffer
        (when (eql (if (string-empty-p target)
                       (call-process "git" nil t nil "status" "--short")
                     (call-process "git" nil t nil "status" "--short" "--" target))
                   0)
          (setq stat-out (string-trim-right (buffer-string)))))
      (with-temp-buffer
        (when (eql (if (string-empty-p target)
                       (call-process "git" nil t nil "diff" "HEAD")
                     (call-process "git" nil t nil "diff" "HEAD" "--" target))
                   0)
          (setq diff-out (string-trim-right (buffer-string)))))
      (if (and (string-empty-p stat-out) (string-empty-p diff-out))
          (princ (che-tui--dim "  Working tree is clean (no uncommitted Git changes).\n"))
        (when (not (string-empty-p stat-out))
          (princ (che-tui--bold "  Git Status:\n"))
          (dolist (line (split-string stat-out "\n" t))
            (princ (format "    %s\n" (che-tui--cyan line))))
          (princ "\n"))
        (when (not (string-empty-p diff-out))
          (let* ((colored (che-tui-render-colorize-unified-diff diff-out "  "))
                 (lines (split-string colored "\n"))
                 (clipped (seq-take lines 80))
                 (more (- (length lines) (length clipped))))
            (princ (string-join clipped "\n"))
            (princ "\n")
            (when (> more 0)
              (let ((exp-id (che-tui-render-record-expandable
                             'diff
                             (format "git diff %s" (if (string-empty-p target) "HEAD" target))
                             colored)))
                (princ (che-tui--dim
                        (format "  ... (%d more diff lines · type /expand %d to view full diff)\n"
                                more exp-id))))))))
      (princ (concat (che-tui-term-rule) "\n")))))

(defun che-tui-workflow--session-checkpoints (session)
  "Return checkpoints for SESSION from both registry and disk, newest first."
  (let* ((sid (che-session-id session))
         (from-disk (and (fboundp 'che-checkpoint-list)
                         (ignore-errors (che-checkpoint-list sid))))
         (by-id (make-hash-table :test 'equal))
         (all nil))
    (dolist (cp from-disk)
      (when (and cp (fboundp 'che-checkpoint-id))
        (puthash (che-checkpoint-id cp) cp by-id)))
    (when (and (boundp 'che-checkpoint--registry)
               (hash-table-p che-checkpoint--registry))
      (maphash (lambda (id cp)
                 (when (and cp
                            (fboundp 'che-checkpoint-session-id)
                            (equal (che-checkpoint-session-id cp) sid))
                   (puthash id cp by-id)))
               che-checkpoint--registry))
    (maphash (lambda (_id cp) (push cp all)) by-id)
    (sort all (lambda (a b)
                (> (or (che-checkpoint-created-at a) 0)
                   (or (che-checkpoint-created-at b) 0))))))

(defun che-tui-workflow-rewind (session &optional arg)
  "List or rollback session checkpoints for SESSION (`/rewind [id] [code|chat|both]')."
  (let* ((sid (che-session-id session))
         (checkpoints (che-tui-workflow--session-checkpoints session))
         (tokens (split-string (string-trim (or arg "")) "[[:space:]]+" t))
         (first-tok (car tokens))
         (second-tok (cadr tokens)))
    (if (null checkpoints)
        (princ (che-tui--dim "  No checkpoints recorded for this session yet.\n"))
      (let ((cp-id nil)
            (scope 'both))
        (cond
         ;; /rewind with no args -> interactive selector if TTY, else list
         ((null first-tok)
          (let* ((cands
                  (mapcar
                   (lambda (cp)
                     (let* ((id (che-checkpoint-id cp))
                            (lbl (format "%s" (or (che-checkpoint-reason cp) "checkpoint")))
                            (ts (or (che-checkpoint-created-at cp) ""))
                            (fc (length (or (che-checkpoint-files cp) nil))))
                       (cons (format "%s  %-16s  (%d files · %s)"
                                     id lbl fc ts)
                             id)))
                   checkpoints)))
            (setq cp-id (che-tui-term-select "Select checkpoint to rewind:" cands))))
         ;; /rewind last [code|chat|both] or /rewind code|chat|both
         ((member (downcase first-tok) '("code" "chat" "conversation" "both"))
          (setq cp-id (che-checkpoint-id (car checkpoints))
                scope (pcase (downcase first-tok)
                        ("code" 'code)
                        ((or "chat" "conversation") 'conversation)
                        (_ 'both))))
         ((equal (downcase first-tok) "list")
          (princ (concat (che-tui--bold "Session Checkpoints:") "\n"))
          (dolist (cp checkpoints)
            (princ (format "  %s  %-16s  (%d files · %s)\n"
                           (che-tui--cyan (che-checkpoint-id cp))
                           (format "%s" (or (che-checkpoint-reason cp) "checkpoint"))
                           (length (or (che-checkpoint-files cp) nil))
                           (che-tui--dim (format "%s" (or (che-checkpoint-created-at cp) ""))))))
          (setq cp-id nil))
         (t
          (setq cp-id (if (equal (downcase first-tok) "last")
                          (che-checkpoint-id (car checkpoints))
                        first-tok))
          (when second-tok
            (setq scope (pcase (downcase second-tok)
                          ("code" 'code)
                          ((or "chat" "conversation") 'conversation)
                          (_ 'both))))))
        (when cp-id
          (condition-case err
              (let ((cp-obj (or (and (fboundp 'che-checkpoint-get)
                                     (che-checkpoint-get cp-id sid))
                                (seq-find (lambda (c) (equal (che-checkpoint-id c) cp-id))
                                          checkpoints))))
                (unless cp-obj
                  (error "Checkpoint %s not found" cp-id))
                (when (and (boundp 'che-session--sessions)
                           (hash-table-p che-session--sessions))
                  (puthash sid session che-session--sessions))
                (che-tui-workflow-with-save-bridge
                 (lambda ()
                   (pcase scope
                     ('code (che-checkpoint-rollback-code cp-obj))
                     ('conversation (che-checkpoint-rollback-conversation cp-obj session))
                     (_ (che-checkpoint-rollback-both cp-obj session)))))
                (when (fboundp 'che-tui--commit-session)
                  (che-tui--commit-session session))
                (princ (format "%s Rewound %s to checkpoint %s.\n"
                               (che-tui--bold-green "✓")
                               (symbol-name scope)
                               (che-tui--cyan cp-id))))
            (error
             (princ (che-tui--red
                     (format "Rewind failed: %s\n" (error-message-string err)))))))))))

;; ------------------------------------------------------------------
;; P1.4: Context Budget & Compaction (/context, /compact)
;; ------------------------------------------------------------------

(defun che-tui-workflow-context (session)
  "Render SESSION's context window budget bar and category breakdown."
  (let* ((pct (or (and (fboundp 'che-context-budget-percent)
                       (ignore-errors (che-context-budget-percent session)))
                  0))
         (state (or (and (fboundp 'che-context-budget-state)
                         (ignore-errors (che-context-budget-state session)))
                    'normal))
         (meas (and (fboundp 'che-context-budget-measurements)
                    (ignore-errors (che-context-budget-measurements session))))
         (used (or (plist-get meas :total-tokens)
                   (and (fboundp 'che-context-total-tokens)
                        (ignore-errors
                          (che-context-total-tokens (che-session-messages session))))
                   0))
         (window (or (plist-get meas :window-tokens)
                     (bound-and-true-p che-context-max-tokens)
                     131072))
         (categories (plist-get meas :categories)))
    (princ (concat "\n" (che-tui-term-labeled-rule "Context Window Budget") "\n"))
    (princ (format "  Usage  : %s  %.1f%% (%d / %d tokens · %s)\n"
                   (che-tui-term-progress-bar pct 24)
                   (float pct)
                   used
                   window
                   (pcase state
                     ('critical (che-tui--bold-red "CRITICAL"))
                     ('warning (che-tui--bold-yellow "WARNING"))
                     (_ (che-tui--green "normal")))))
    (when categories
      (princ "\n  Category Breakdown:\n")
      (dolist (cat categories)
        (let* ((name (or (plist-get cat :category) (car-safe cat) "item"))
              (toks (or (plist-get cat :tokens)
                        (and (consp cat) (numberp (cdr cat)) (cdr cat))
                        0))
              (share (if (> window 0) (* 100.0 (/ (float toks) window)) 0.0)))
          (princ (format "    %-18s %8d tok  (%.1f%%)\n"
                         (format "%s" name) toks share)))))
    (princ (concat (che-tui--dim "  Tip    : Use /compact to summarize older turns and free context room.\n")
                   (che-tui-term-rule) "\n"))))

(defun che-tui-workflow-compact (session &optional arg)
  "Compact older messages in SESSION (`/compact [digest|llm]')."
  (let* ((mode (downcase (string-trim (or arg ""))))
         (max-tok (or (bound-and-true-p che-context-max-tokens) 131072))
         (msgs-before (length (che-session-messages session))))
    (if (< msgs-before 2)
        (princ (che-tui--dim "  Session has too few messages to compact.\n"))
      (if (equal mode "llm")
          (condition-case err
              (let ((done nil)
                    (err-msg nil)
                    (deadline (+ (float-time) 30.0)))
                (princ (che-tui--dim "  Compacting session history with LLM...\n"))
                (che-context-compact-session-with-llm
                 session
                 (lambda (_entry) (setq done t))
                 (lambda (msg) (setq err-msg msg done t))
                 max-tok)
                (while (and (not done) (< (float-time) deadline))
                  (accept-process-output nil 0.01))
                (if err-msg
                    (princ (che-tui--red (format "  Compaction error: %s\n" err-msg)))
                  (when (fboundp 'che-tui--commit-session)
                    (che-tui--commit-session session))
                  (princ (che-tui--green "  ✓ LLM context compaction committed.\n"))))
            (error
             (princ (che-tui--red
                     (format "  Compaction failed: %s\n" (error-message-string err))))))
        (condition-case err
            (let ((handle (che-context-compact-session
                           session
                           (max 64 (/ max-tok 4))
                           nil
                           "manual")))
              (when (fboundp 'che-tui--commit-session)
                (che-tui--commit-session session handle))
              (princ (format "  %s Deterministic context digest committed (%d messages in session).\n"
                             (che-tui--green "✓")
                             msgs-before)))
          (error
           (princ (che-tui--red
                   (format "  Compaction failed: %s\n" (error-message-string err))))))))))

;; ------------------------------------------------------------------
;; P3: Platform & Orchestration (/tasks, /jobs, /timers, /goal, /skills, /worktree, /export, /copy)
;; ------------------------------------------------------------------

(defun che-tui-workflow-tasks (session &optional arg)
  "List, cancel, or resume durable runtime tasks (`/tasks [id|cancel <id>|resume <id>]')."
  (let* ((trimmed (string-trim (or arg "")))
         (parts (split-string trimmed "[[:space:]]+" t))
         (sub (downcase (or (car parts) "")))
         (target-id (cadr parts)))
    (cond
     ((equal sub "cancel")
      (if (null target-id)
          (princ (che-tui--red "Usage: /tasks cancel <task-id>\n"))
        (condition-case err
            (progn
              (che-task-cancel target-id "Cancelled from TUI" session)
              (princ (format "  %s Cancelled task %s.\n"
                             (che-tui--yellow "✓") target-id)))
          (error
           (princ (che-tui--red (format "  Task error: %s\n" (error-message-string err))))))))
     ((equal sub "resume")
      (if (null target-id)
          (princ (che-tui--red "Usage: /tasks resume <task-id>\n"))
        (condition-case err
            (progn
              (che-task-resume target-id)
              (princ (format "  %s Resumed task %s.\n"
                             (che-tui--green "✓") target-id)))
          (error
           (princ (che-tui--red (format "  Task error: %s\n" (error-message-string err))))))))
     (t
      (let* ((sid (and (not (equal sub "all")) (che-session-id session)))
             (tasks (or (and (fboundp 'che-task-list)
                             (ignore-errors (che-task-list sid)))
                        (and (fboundp 'che-task-list)
                             (ignore-errors (che-task-list))))))
        (if (null tasks)
            (princ (che-tui--dim "  No runtime tasks recorded.\n"))
          (princ (concat (che-tui--bold "Runtime Tasks:") "\n"))
          (dolist (tk (seq-take (reverse tasks) 20))
            (let* ((id (che-task-id tk))
                   (st (che-task-status tk))
                   (kind (che-task-kind tk))
                   (title (or (che-task-title tk) "(untitled)"))
                   (st-badge (pcase st
                               ('completed (che-tui--green (format "%-12s" st)))
                               ('running (che-tui--yellow (format "%-12s" st)))
                               ((or 'failed 'cancelled 'blocked)
                                (che-tui--red (format "%-12s" st)))
                               (_ (che-tui--cyan (format "%-12s" st))))))
              (princ (format "  %s  %s  [%-10s]  %s\n"
                             (che-tui--bold id) st-badge kind title))))))))))

(defun che-tui-workflow-jobs (_session &optional arg)
  "List or terminate background shell jobs (`/jobs [kill <index>]')."
  (let* ((trimmed (string-trim (or arg "")))
         (parts (split-string trimmed "[[:space:]]+" t))
         (sub (downcase (or (car parts) "")))
         (target-id (cadr parts))
         (jobs (and (boundp 'che-shell-job--owned) che-shell-job--owned)))
    (if (and (equal sub "kill") target-id)
        (condition-case err
            (let* ((idx (1- (max 1 (string-to-number target-id))))
                   (job (nth idx jobs)))
              (if (null job)
                  (princ (che-tui--red (format "  No active shell job #%s.\n" target-id)))
                (when (fboundp 'che-shell-job-cancel)
                  (che-shell-job-cancel job))
                (princ (format "  %s Terminated shell job #%s.\n"
                               (che-tui--yellow "✓") target-id))))
          (error
           (princ (che-tui--red (format "  Job error: %s\n" (error-message-string err))))))
      (if (null jobs)
          (princ (che-tui--dim "  No background shell jobs running.\n"))
        (princ (concat (che-tui--bold "Background Shell Jobs:") "\n"))
        (cl-loop for job in jobs
                 for idx from 1
                 do (princ (format "  %s  %-10s\n"
                                   (che-tui--cyan (format "[#%d]" idx))
                                   (format "%s" (che-shell-job-status job)))))))))

(defun che-tui-workflow-timers (session &optional arg)
  "List or cancel durable runtime timers (`/timers [cancel <id>]')."
  (let* ((trimmed (string-trim (or arg "")))
         (parts (split-string trimmed "[[:space:]]+" t))
         (sub (downcase (or (car parts) "")))
         (target-id (cadr parts)))
    (if (and (equal sub "cancel") target-id)
        (condition-case err
            (progn
              (che-timer-cancel target-id nil 'canceled)
              (princ (format "  %s Cancelled timer %s.\n"
                             (che-tui--yellow "✓") target-id)))
          (error
           (princ (che-tui--red (format "  Timer error: %s\n" (error-message-string err))))))
      (let ((timers (and (fboundp 'che-timer-list)
                         (ignore-errors (che-timer-list (che-session-id session))))))
        (if (null timers)
            (princ (che-tui--dim "  No runtime timers for this session.\n"))
          (princ (concat (che-tui--bold "Runtime Timers:") "\n"))
          (dolist (tm timers)
            (princ (format "  %s  %-10s  kind:%-8s  deadline:%s\n"
                           (che-tui--cyan (che-runtime-timer-id tm))
                           (che-runtime-timer-status tm)
                           (che-runtime-timer-continuation-kind tm)
                           (or (che-runtime-timer-deadline-ms tm) "")))))))))

(defun che-tui-workflow-goal (session &optional arg)
  "Inspect or manage SESSION's durable Goal (`/goal [show|<obj> :: <cond>|pause|resume|cancel]')."
  (let* ((trimmed (string-trim (or arg "")))
         (space (string-match "[[:space:]]+" trimmed))
         (sub (downcase (if space (substring trimmed 0 space) trimmed)))
         (rest (if space (string-trim (substring trimmed (match-end 0))) ""))
         (cur-goal (and (fboundp 'che-goal-current)
                        (ignore-errors (che-goal-current session)))))
    (cond
     ((or (string-empty-p trimmed) (equal sub "show") (equal sub "status"))
      (if (null cur-goal)
          (princ (che-tui--dim
                  "  No active Goal for this session. Use `/goal <objective> :: <stopping condition>' to set one.\n"))
        (princ (concat "\n" (che-tui-term-labeled-rule "Session Goal") "\n"))
        (princ (format "  Goal ID   : %s (rev %d · %s)\n"
                       (che-tui--bold (che-goal-id cur-goal))
                       (che-goal-revision cur-goal)
                       (che-tui--cyan (symbol-name (che-goal-status cur-goal)))))
        (princ (format "  Objective : %s\n" (or (che-goal-objective cur-goal) "")))
        (princ (format "  Condition : %s\n" (or (che-goal-stopping-condition cur-goal) "")))
        (princ (concat (che-tui-term-rule) "\n"))))
     ((equal sub "pause")
      (if (null cur-goal)
          (princ (che-tui--red "  Goal error: no active Goal to pause.\n"))
        (condition-case err
            (let ((h (che-goal-pause session (che-goal-id cur-goal) (che-goal-revision cur-goal))))
              (when (fboundp 'che-tui--commit-session) (che-tui--commit-session session h))
              (princ (che-tui--yellow "  ✓ Goal paused.\n")))
          (error (princ (che-tui--red (format "  Goal error: %s\n" (error-message-string err))))))))
     ((equal sub "resume")
      (if (null cur-goal)
          (princ (che-tui--red "  Goal error: no active Goal to resume.\n"))
        (condition-case err
            (let ((h (che-goal-resume session (che-goal-id cur-goal) (che-goal-revision cur-goal))))
              (when (fboundp 'che-tui--commit-session) (che-tui--commit-session session h))
              (princ (che-tui--green "  ✓ Goal resumed.\n")))
          (error (princ (che-tui--red (format "  Goal error: %s\n" (error-message-string err))))))))
     ((or (equal sub "cancel") (equal sub "clear"))
      (if (null cur-goal)
          (princ (che-tui--red "  Goal error: no active Goal to cancel.\n"))
        (condition-case err
            (let ((h (if (equal sub "clear")
                         (che-goal-clear session)
                       (che-goal-cancel session (che-goal-id cur-goal) (che-goal-revision cur-goal)))))
              (when (fboundp 'che-tui--commit-session) (che-tui--commit-session session h))
              (princ (che-tui--yellow "  ✓ Goal cancelled.\n")))
          (error (princ (che-tui--red (format "  Goal error: %s\n" (error-message-string err))))))))
     (t
      (let* ((raw (if (equal sub "set") rest trimmed))
             (sep (string-match "::" raw))
             (obj (if sep (string-trim (substring raw 0 sep)) (string-trim raw)))
             (cond-txt (if sep
                           (string-trim (substring raw (+ sep 2)))
                         "All requested deliverables and verification checks pass."))
             (criteria (list `((id . "criterion-1")
                               (title . ,cond-txt)
                               (required . t)))))
        (condition-case err
            (let ((h (che-goal-create session obj criteria cond-txt)))
              (when (fboundp 'che-tui--commit-session) (che-tui--commit-session session h))
              (princ (format "  %s Created session Goal: %s\n"
                             (che-tui--bold-green "✓")
                             (che-tui--bold obj))))
          (error
           (princ (che-tui--red (format "  Goal error: %s\n" (error-message-string err)))))))))))

(defun che-tui-workflow-skills (session &optional arg)
  "List discovered skills or inspect one skill manifest (`/skills [id]')."
  (let* ((root (or (che-session-working-directory session) default-directory))
         (query (string-trim (or arg ""))))
    (if (not (string-empty-p query))
        (condition-case err
            (let ((sk (che-skill-resolve (intern query) root)))
              (princ (concat "\n" (che-tui-term-labeled-rule (format "Skill: %s" (che-skill-id sk))) "\n"))
              (princ (format "  Revision    : %s (source: %s)\n"
                             (che-skill-revision sk) (che-skill-source sk)))
              (princ (format "  Description : %s\n" (or (che-skill-description sk) "(none)")))
              (princ (format "  Tools       : %s\n"
                             (if (che-skill-tools sk)
                                 (mapconcat #'symbol-name (che-skill-tools sk) ", ")
                               "(none)")))
              (princ (concat (che-tui-term-rule) "\n")))
          (error
           (princ (che-tui--red (format "  Skill error: %s\n" (error-message-string err))))))
      (let ((ids (and (fboundp 'che-skill-list)
                      (ignore-errors (che-skill-list root)))))
        (if (null ids)
            (princ (che-tui--dim "  No declarative skill manifests discovered.\n"))
          (princ (concat (che-tui--bold "Discovered Skills:") "\n"))
          (dolist (id ids)
            (princ (format "  • %s\n" (che-tui--cyan (symbol-name id))))))))))

(defun che-tui-workflow-worktree (session &optional arg)
  "Inspect, enable, or release an isolated Git worktree for SESSION (`/worktree [status|enable|release]')."
  (let ((sub (downcase (string-trim (or arg "")))))
    (pcase sub
      ((or "" "status" "inspect")
       (condition-case err
           (let ((obs (che-workspace-inspect session)))
             (princ (format "  Workspace state : %s\n"
                            (che-tui--bold-cyan
                             (symbol-name (che-workspace-observation-state obs)))))
             (when (che-workspace-observation-path obs)
               (princ (format "  Worktree path   : %s%s\n"
                              (che-tui--cyan (che-workspace-observation-path obs))
                              (if (che-workspace-observation-dirty obs)
                                  (che-tui--yellow " (dirty)")
                                ""))))
             (when (che-workspace-observation-source-root obs)
               (princ (format "  Source root     : %s\n"
                              (che-workspace-observation-source-root obs)))))
         (error
          (princ (che-tui--red (format "  Workspace error: %s\n" (error-message-string err)))))))
      ((or "enable" "create" "on")
       (condition-case err
           (let* ((root (or (che-session-working-directory session) default-directory))
                  (ws (che-workspace-enable-worktree session root)))
             (when (fboundp 'che-tui--commit-session) (che-tui--commit-session session))
             (princ (format "  %s Enabled isolated worktree at %s\n"
                            (che-tui--bold-green "✓")
                            (che-tui--cyan (che-workspace-observation-path
                                            (che-workspace-inspect session))))))
         (error
          (princ (che-tui--red (format "  Worktree enable failed: %s\n" (error-message-string err)))))))
      ((or "release" "off" "remove")
       (condition-case err
           (progn
             (che-workspace-release session)
             (when (fboundp 'che-tui--commit-session) (che-tui--commit-session session))
             (princ (format "  %s Released session worktree and returned to source checkout.\n"
                            (che-tui--bold-green "✓"))))
         (error
          (princ (che-tui--red (format "  Worktree release failed: %s\n" (error-message-string err)))))))
      (_
       (princ (che-tui--red "Usage: /worktree [status | enable | release]\n"))))))

(defun che-tui-workflow-export (session &optional filename)
  "Export SESSION transcript to Markdown file FILENAME (or default `<session-id>.md')."
  (let* ((clean (string-trim (or filename "")))
         (dir (or (che-session-working-directory session) default-directory))
         (target (expand-file-name
                  (if (string-empty-p clean)
                      (format "%s.md" (che-session-id session))
                    clean)
                  dir)))
    (condition-case err
        (progn
          (if (fboundp 'che-session-export-write)
              (che-session-export-write session target t)
            (with-temp-file target
              (insert (che-session-export-markdown session))))
          (princ (format "  %s Exported session Markdown to %s\n"
                         (che-tui--bold-green "✓")
                         (che-tui-term-file-link target target))))
      (error
       (princ (che-tui--red (format "  Export failed: %s\n" (error-message-string err))))))))

(defun che-tui-workflow-copy (&optional arg)
  "Copy the last assistant reply or 1-based code block `#N' to the clipboard."
  (let ((trimmed (string-trim (or arg ""))))
    (cond
     ((string-empty-p trimmed)
      (if (string-empty-p (or che-tui--last-reply-text ""))
          (princ (che-tui--yellow "  No assistant reply recorded yet to copy.\n"))
        (let ((res (che-tui-term-copy-to-clipboard che-tui--last-reply-text)))
          (princ (format "  %s Copied last assistant reply (%d bytes via %s).\n"
                         (che-tui--bold-green "✓")
                         (plist-get res :bytes)
                         (plist-get res :method))))))
     ((string-match-p "\\`#?[0-9]+\\'" trimmed)
      (let* ((idx (string-to-number (string-remove-prefix "#" trimmed)))
             (block (seq-find (lambda (b) (= (plist-get b :index) idx))
                              che-tui--last-code-blocks)))
        (if (null block)
            (princ (che-tui--red
                    (format "  No code block #%d in the last reply (available: %d blocks).\n"
                            idx (length che-tui--last-code-blocks))))
          (let ((res (che-tui-term-copy-to-clipboard (plist-get block :code))))
            (princ (format "  %s Copied %s code block #%d (%d bytes via %s).\n"
                           (che-tui--bold-green "✓")
                           (plist-get block :lang)
                           idx
                           (plist-get res :bytes)
                           (plist-get res :method)))))))
     (t
      (princ (che-tui--red "Usage: /copy [block-number]\n"))))))

(provide 'che-tui-workflows)
;;; che-tui-workflows.el ends here
