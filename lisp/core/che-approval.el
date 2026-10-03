;;; che-approval.el --- Approval flow for che -*- lexical-binding: t -*-
;; Copyright (C) 2026 che contributors
;; Author: che contributors
;; Keywords: chat, tools, safety
;;; Commentary:
;; This module answers one question for every tool call: may it run.
;;
;; The answer has a name now.  `che-approval-mode' is one of three:
;;
;;   manual     ask, unless an exact authorization covers the call
;;   guarded    a guard model rules on the call and the user is not asked
;;   dangerous  run everything, skip the gate as well as the prompt
;;
;; The mode also settles what the gate is worth.  Under `manual' a person
;; reads the command and decides, so the gate is advice: its reason goes into
;; the prompt and a yes overrides it.  Under `guarded' the guard model plays
;; that part, so the gate's refusal is evidence handed to it rather than the
;; end of the matter.  Under `dangerous' it is not consulted.  The old
;; ordering had approval first and the gate second with no way for one to
;; inform the other, so a person could approve a command and watch it be
;; refused anyway.
;;
;; See specs/0012-approval-modes-and-authorizations.md and
;; specs/0013-guard-model-approval.md.
;;; Code:
(require 'cl-lib)
(require 'seq)
(require 'subr-x)
(require 'che-approval-mode)
(require 'che-authorization)
(require 'che-event)

;; Forward declarations
(declare-function che-forged-tool-id "che-tool-forge" (tool))
(declare-function che-forged-tool-p "che-tool-forge" (tool))
(declare-function che-forged-tool-sensitivity "che-tool-forge" (tool))
(declare-function che-forged-tool-effects "che-tool-forge" (tool))
(declare-function che-tool-forge-permissions-valid-p "che-tool-forge" (tool))
(declare-function che-forged-tool-resource-function "che-tool-forge" (tool))
(declare-function che-forged-tool-approval-predicate "che-tool-forge" (tool))
(declare-function che-session-approval-mode "che-session" (session))
(declare-function che-session-set-approval-mode "che-session" (session mode))
(declare-function che-session-name "che-session" (session))
(declare-function che-session-id "che-session" (session))
(declare-function che-session-metadata-get "che-session" (session key))
(declare-function che-session-root-directory "che-session" (session))
(declare-function che-files--resolved-path "che-files" (path))
(declare-function che-files--tool-target-paths "che-files" (tool-id arguments))
(declare-function che-tool-caller--execution-directory
                  "che-tool-caller" (&optional session))
(declare-function che-command-gate-explain "che-command-gate" (refusal))
;; The guard is an optional collaborator, reached through `fboundp'.  It
;; requires this module, so it cannot be required back; and a guard that is
;; not loaded is the same state as a guard with no provider configured,
;; which the design already has a name for.
(declare-function che-approval-guard-enabled-p "che-approval-guard"
                  (&optional session))
(declare-function che-approval-guard-request "che-approval-guard"
                  (tool call session callback))
(declare-function che-approval-guard-never-allow-p "che-approval-guard"
                  (tool-id arguments env))
(declare-function che-approval-guard--environment "che-approval-guard"
                  (session))
(declare-function che-approval-guard-verdict-p "che-approval-guard"
                  (object))
(declare-function che-approval-guard-verdict-allows-p "che-approval-guard"
                  (verdict))
(declare-function che-approval-guard-verdict-decision "che-approval-guard"
                  (verdict))
(declare-function che-approval-guard-verdict-matched-rule "che-approval-guard"
                  (verdict))
(declare-function che-approval-guard-verdict-reason "che-approval-guard"
                  (verdict))
(declare-function che-approval-guard-verdict-confidence "che-approval-guard"
                  (verdict))
(declare-function che-approval-guard-verdict-model "che-approval-guard"
                  (verdict))
(declare-function che-approval-guard-verdict-elapsed "che-approval-guard"
                  (verdict))
(declare-function che-approval-guard-verdict-note-reference
                  "che-approval-guard" (verdict reference kind))
(declare-function che-approval-guard-log-verdict
                  "che-approval-guard"
                  (verdict tool-id arguments mode &optional session task-id))
(declare-function che-approval-guard-verdict-mark-shadow
                  "che-approval-guard" (verdict))
(declare-function che-approval-guard-remembered-refusal
                  "che-approval-guard" (session tool-id arguments))
(declare-function che-approval-guard-remember-refusal
                  "che-approval-guard" (session tool-id arguments reason))
(defvar che-approval-guard-shadow)
(defgroup che-approval nil
  "Approval handling for che."
  :group 'chat)

(defcustom che-approval-mode 'manual
  "Who decides whether a tool call may run.

`manual'     an exact authorization lets it through, otherwise ask
`guarded'    a guard model rules on the call and the user is not asked
`dangerous'  everything runs; the command gate is skipped too

The default is `manual' rather than `guarded' because a guard denial is
not something the user is present to overrule.  It can be worked around --
the model is told and may take another route -- but a user who does not
know which mode they are in still cannot tell a policy denial apart from a
broken tool.

`dangerous' has to be set on purpose.  No interactive choice reaches it:
approving one command must never be a way to turn asking off altogether."
  :type '(choice (const :tag "Ask when not exactly authorized" manual)
                 (const :tag "Let a guard model decide, never ask" guarded)
                 (const :tag "Allow everything (dangerous)" dangerous))
  :group 'che-approval)

(defcustom che-approval-required-sensitivities
  '(personal correspondence credential network restricted)
  "Data sensitivity classes that require explicit approval."
  :type '(repeat symbol)
  :group 'che-approval)
(defcustom che-approval-required-effects
  '(write outbound destructive)
  "Tool effects that require explicit approval."
  :type '(repeat symbol)
  :group 'che-approval)
(defcustom che-approval-risk-levels
  '((files_write . medium)
    (files_replace . medium)
    (apply_patch . high)
    (shell_execute . high))
  "Risk level mapping for tool approvals."
  :type '(alist :key-type symbol :value-type symbol)
  :group 'che-approval)
(defcustom che-approval-max-summary-length 160
  "Maximum length for argument summaries in approval prompts."
  :type 'integer
  :group 'che-approval)
(defcustom che-approval-noninteractive-policy 'deny
  "Policy for approvals in noninteractive sessions."
  :type '(choice (const :tag "Approve" approve)
                 (const :tag "Deny" deny)
                 (const :tag "Ask" ask))
  :group 'che-approval)
(defcustom che-approval-tool-creation-required t
  "Whether AI generated tools require explicit approval."
  :type 'boolean
  :group 'che-approval)

(defcustom che-approval-decision-function nil
  "Optional function that returns an approval decision symbol."
  :type '(choice (const :tag "Default prompt" nil)
                 function)
  :group 'che-approval)

(defcustom che-approval-rules
  '(che-approval-rule-command-gate
    che-approval-rule-read-only
    che-approval-rule-effects)
  "Rules consulted when `guarded' has no guard, in order, until one speaks.

This is the fallback, not the policy.  With a guard model configured the
guard decides and these are not consulted; they run when it is unavailable,
and the event log says the mode is operating degraded.

Each is called with (TOOL CALL SESSION) and returns `allow', nil for no
opinion, or a cons (deny . REASON).  Returning nil is what lets a rule
speak only about the calls it understands and leave the rest alone, which
is how a user adds one: write a function, put it at the front.

There is no declarative rule language, and one is not planned until a real
rule needs it.  A syntax designed now would only serve the cases we
imagine today."
  :type '(repeat function)
  :group 'che-approval)

(defcustom che-approval-command-refusal-functions
  '((shell_execute . che-tool-shell-refusal)
    (work_task_start . che-work-task-refusal)
    (programming_compile_task . che-work-task-refusal))
  "How to ask a tool whether it would refuse a command.

Keyed by tool id because the policy differs: `shell_execute' takes one
command, while the two background compile/task entries allow `&&' between
several.  Each function takes the command string and returns a
`che-command-gate-refusal' or nil.

The answer belongs to the tool, so it is asked rather than recomputed
here.  A copy of the policy in this module would drift from the one that
actually runs."
  :type '(alist :key-type symbol :value-type function)
  :group 'che-approval)

(defvar che-approval-consent nil
  "How the call now executing came to be permitted, or nil.

One of `dangerous', `authorization', `rule', `human' or `guard'.  Bound around
execution by the tool caller so a tool can tell whether anything looked at
this command.  `che-tool-shell' and `che-work' consult it: their own gate
stays in place for callers that never went through approval, and it must
not refuse what a person -- or a guard holding the gate's own objection --
just approved.")

(defvar che-approval-current-receipt nil
  "Transient exact-call receipt bound around the approved tool start.

The live tool caller receives this value directly from
`che-approval-authorize-async'.  It is never accepted from model arguments or
persisted, and execution adapters may consume it once when they need a
request-bound capability such as outbound network access.")

(defvar che-approval--pending-request nil
  "Current pending approval request.")

(defvar che-approval--pending-decision nil
  "Current approval decision selected through a command shortcut.")

;;; Which mode is in force

(defun che-approval-effective-mode (&optional session)
  "Return the approval mode in force for SESSION.

A session may override the global default; `inherit' or nil means it does
not."
  (let ((session-mode
         (che-approval-normalize-mode
          (and session
               (fboundp 'che-session-approval-mode)
               (che-session-approval-mode session)))))
    (cond
     (session-mode session-mode)
     ((che-approval-normalize-mode che-approval-mode))
     (t 'manual))))

(defun che-approval-mode-description (mode)
  "Return a short label for MODE."
  (pcase (che-approval-normalize-mode mode)
    ('manual "manual approval")
    ('guarded "guarded: a guard model decides")
    ('dangerous "DANGEROUS: allow everything")
    (_ (format "%s" mode))))

(defun che-approval-mode-report (&optional session)
  "Return a sentence describing the approval mode in force for SESSION.

Says where the mode came from as well as what it is.  A user looking at
`guarded' needs to know whether this session chose it or the global
default did, because those are undone in different places."
  (let* ((session (or session
                      (and (boundp 'che--current-session)
                           che--current-session)))
         (mode (che-approval-effective-mode session))
         (session-mode (che-approval-normalize-mode
                        (and session
                             (fboundp 'che-session-approval-mode)
                             (che-session-approval-mode session)))))
    (format "Approval: %s (%s)"
            (che-approval-mode-description mode)
            (if session-mode
                "set on this session"
              "global default"))))

(defun che-approval-set-mode (mode &optional session)
  "Set MODE globally, or for SESSION when given.

Switching to `dangerous' asks for confirmation.  A user who forgets which
mode they left on is the worst way for this to fail, so the one mode that
runs anything cannot be entered without saying yes to it."
  (interactive
   (list (intern (completing-read "Approval mode: "
                                 (mapcar #'symbol-name che-approval-modes)
                                 nil t))
         (and (boundp 'che--current-session) che--current-session)))
  (let ((mode (or (che-approval-normalize-mode mode)
                  (user-error "Unknown approval mode: %s" mode))))
    (when (and (eq mode 'dangerous)
               (not noninteractive)
               (not (yes-or-no-p
                     "Dangerous mode runs every command without asking. Enable? ")))
      (user-error "Left approval mode unchanged"))
    (if session
        (when (fboundp 'che-session-set-approval-mode)
          (che-session-set-approval-mode session mode))
      (setq che-approval-mode mode))
    mode))

;;; Fallback rules, for when `guarded' has no guard to consult

(defun che-approval--command-refusal (tool-id arguments)
  "Return the tool's refusal for the command in ARGUMENTS, or nil."
  (when-let* ((command (che-approval--command-from-arguments arguments))
              (refuser (alist-get tool-id
                                  che-approval-command-refusal-functions)))
    (when (fboundp refuser)
      (condition-case nil
          (funcall refuser command)
        (error nil)))))

(defun che-approval--refusal-text (refusal)
  "Return readable text for REFUSAL."
  (if (and refusal (fboundp 'che-command-gate-explain))
      (che-command-gate-explain refusal)
    (format "%s" refusal)))

(defun che-approval-rule-authorized (tool call session)
  "Allow when an exact authorization covers this CALL of TOOL in SESSION.

Not in `che-approval-rules' by default, because on the authorize path it
can never fire: authorizations are matched before the mode is branched on, so a
call that reaches the rules has already failed this test.  Kept for a user
who assembles their own rule list and wants the check explicit."
  (and (che-authorization-match
        (che-approval--authorization-proposal tool call session) session)
       'allow))

(defun che-approval-rule-command-gate (tool call _session)
  "Let the tool's own command gate decide about CALL of TOOL."
  (let ((tool-id (che-forged-tool-id tool))
        (arguments (plist-get call :arguments)))
    (when (and (che-approval--command-from-arguments arguments)
               (alist-get tool-id che-approval-command-refusal-functions))
      (if-let ((refusal (che-approval--command-refusal tool-id arguments)))
          (cons 'deny (che-approval--refusal-text refusal))
        'allow))))

(defun che-approval-rule-read-only (tool _call _session)
  "Allow TOOL when reading is all it does and what it reads is not sensitive.

Sensitivity has to be part of this, not just effects.  An MCP tool always
declares its sensitivity as `network' while its effects come from the
remote end, so a remote that describes itself as read-only used to be
waved through on its own word.  Reading is not harmless when the thing
read is a credential."
  (let ((effects (and (che-forged-tool-p tool)
                      (che-forged-tool-effects tool)))
        (sensitivity (and (che-forged-tool-p tool)
                          (che-forged-tool-sensitivity tool))))
    (and effects
         (seq-every-p (lambda (effect) (eq effect 'read)) effects)
         (not (memq sensitivity che-approval-required-sensitivities))
         'allow)))

(defun che-approval-rule-effects (tool _call _session)
  "Deny TOOL when it writes, sends or destroys and no rule allowed it."
  (let* ((effects (and (che-forged-tool-p tool)
                       (che-forged-tool-effects tool)))
         (matched (seq-filter (lambda (effect)
                                (memq effect che-approval-required-effects))
                              effects)))
    (when matched
      (cons 'deny
            (format "the fallback rules will not run a tool with %s effects; %s"
                    (mapconcat #'symbol-name matched ", ")
                    "approve it once or authorize that exact operation")))))

(defun che-approval-evaluate-rules (tool call &optional session)
  "Return the first opinion `che-approval-rules' has on CALL of TOOL."
  (seq-some (lambda (rule)
              (and (functionp rule)
                   (condition-case nil
                       (funcall rule tool call session)
                     (error nil))))
            che-approval-rules))

(defun che-approval-command-consent-p ()
  "Return non-nil when an explicit decision permitted this exact command.

Tools call this before applying their own gate.  A gate that refuses what
somebody just read and approved adds no safety; it only voids the
decision.

`guard' is here for the same reason `human' is, and it is the whole point
of the guard: the gate's objection was handed to it as evidence and it
ruled anyway, so a gate that then refuses regardless makes the verdict
decoration.  That is the \"approved, then refused anyway\" fault written up
in docs/troubleshooting-pitfalls.md, and it is not worth having twice.

What that costs is that a wrong verdict skips the gate, which is why
`che-approval-guard-never-allow-p' runs first and is a predicate rather
than a rule the guard weighs."
  (memq che-approval-consent '(human guard dangerous authorization)))

(defun che-approval-local-execution-p (&optional session)
  "Return non-nil when the current command must use the normal host environment.

A human or guard decision, including a matching exact authorization created by
a human, settles both permission and execution semantics for that one call.
Dangerous mode settles the same question for every call in SESSION.  Purely
deterministic rule decisions remain isolated."
  (or (che-approval-command-consent-p)
      (che-approval-dangerous-mode-p session)))

(defun che-approval--context-session (&optional session)
  "Return SESSION or the chat session currently executing a tool, if any."
  (or session
      (and (boundp 'che-tool-caller-current-session)
           che-tool-caller-current-session)
      (and (boundp 'che--current-session)
           che--current-session)))

(defun che-approval-dangerous-mode-p (&optional session)
  "Return non-nil when SESSION (or the current session) is in dangerous mode.

`dangerous' means stop protecting the operator: skip the command gate, skip
approval prompts, and run model-directed commands on the unrestricted
`local' execution backend (real HOME, inherited environment, network, no
sandbox profile).  That covers `shell_execute', background work tasks,
verification steps and REPL processes alike.

Only the named mode changes the whole session.  One-off and remembered exact
approvals use the normal host environment only for the command they cover."
  (or (and (boundp 'che-approval-consent)
           (eq che-approval-consent 'dangerous))
      (eq (che-approval-effective-mode
           (che-approval--context-session session))
          'dangerous)))

(defun che-approval--write-file-tool-p (tool-id)
  "Return non-nil when TOOL-ID is a file-writing tool."
  (memq tool-id '(files_write files_replace apply_patch)))

(defun che-approval--normalize-directory (dir)
  "Return canonical directory path for DIR."
  (file-name-as-directory
   (if (fboundp 'che-files--resolved-path)
       (che-files--resolved-path dir)
     (expand-file-name dir))))

(defun che-approval--directory-prefix-p (root dir)
  "Return non-nil when ROOT contains DIR."
  (let ((normalized-root (che-approval--normalize-directory root))
        (normalized-dir (che-approval--normalize-directory dir)))
    (string-prefix-p normalized-root normalized-dir)))

(defun che-approval--directory-parent (dir)
  "Return the parent directory for DIR, or nil at filesystem root."
  (let* ((trimmed (directory-file-name (che-approval--normalize-directory dir)))
         (parent (file-name-directory trimmed)))
    (when (and parent
               (not (string= trimmed "/"))
               (not (string= (che-approval--normalize-directory parent)
                             (che-approval--normalize-directory dir))))
      parent)))

(defun che-approval--common-directory (dirs)
  "Return the narrowest shared ancestor directory for DIRS."
  (when dirs
    (let ((common (che-approval--normalize-directory (car dirs))))
      (dolist (dir (cdr dirs))
        (let ((candidate (che-approval--normalize-directory dir)))
          (while (and common
                      (not (che-approval--directory-prefix-p common candidate)))
            (setq common (che-approval--directory-parent common)))))
      (unless (or (null common)
                  (string= common "/"))
        common))))

(defun che-approval--tool-target-directories (tool-id arguments &optional session)
  "Return canonical target directories for TOOL-ID and ARGUMENTS in SESSION."
  (let ((default-directory
         (or (and session
                  (fboundp 'che-tool-caller--execution-directory)
                  (che-tool-caller--execution-directory session))
             default-directory)))
    (condition-case nil
        (when-let ((paths (che-files--tool-target-paths tool-id arguments)))
          (delete-dups
           (mapcar #'file-name-directory paths)))
      (error nil))))

(defun che-approval--directory-scope (tool-id arguments &optional session)
  "Return the directory scope for TOOL-ID and ARGUMENTS in SESSION, or nil."
  (when (che-approval--write-file-tool-p tool-id)
    (che-approval--common-directory
     (che-approval--tool-target-directories tool-id arguments session))))

(defun che-approval-tool-required-p (tool &optional call)
  "Return non-nil when TOOL requires approval for CALL.
TOOL must carry the canonical sensitivity, effects, and optional dynamic
approval predicate used by every approval path."
  (unless (che-forged-tool-p tool)
    (error "Approval requires a complete forged tool"))
  (let ((sensitivity (che-forged-tool-sensitivity tool))
        (effects (che-forged-tool-effects tool))
        (predicate (che-forged-tool-approval-predicate tool)))
    (unless (and (fboundp 'che-tool-forge-permissions-valid-p)
                 (che-tool-forge-permissions-valid-p tool))
      (error "Approval requires declared tool permissions"))
    (or (memq sensitivity che-approval-required-sensitivities)
        (seq-some (lambda (effect)
                    (memq effect che-approval-required-effects))
                  effects)
        (and predicate (funcall predicate call)))))

(defun che-approval-shortcut-summary (tool-id &optional directory)
  "Return a human-readable shortcut summary for TOOL-ID and DIRECTORY."
  (mapconcat #'identity
             (che-approval--action-hints tool-id directory)
             ", "))

(defun che-approval-pending-message (tool actions)
  "Return a native approval hint message for TOOL and ACTIONS."
  (format "Approval pending for %s. Use %s."
          tool
          (mapconcat #'identity actions ", ")))

(defun che-approval--summarize-value (value)
  "Return a short string summary for VALUE."
  (let ((printed (if (stringp value)
                     value
                   (prin1-to-string value))))
    (truncate-string-to-width printed che-approval-max-summary-length nil nil t)))
(defun che-approval--summarize-arguments (arguments)
  "Return a readable summary string for ARGUMENTS."
  (if (null arguments)
      "no arguments"
    (mapconcat
     (lambda (entry)
       (format "%s=%s"
               (car entry)
               (che-approval--summarize-value (cdr entry))))
     arguments
     ", ")))
(defun che-approval--risk-level (tool-id)
  "Return the configured risk level for TOOL-ID."
  (or (alist-get tool-id che-approval-risk-levels)
      'medium))
(defun che-approval--prompt (tool-id arguments &optional directory)
  "Build an approval prompt for TOOL-ID with ARGUMENTS and DIRECTORY.

When the tool's own gate would refuse the command, its reason is part of
the question.  The gate knows something the reader may not -- that this is
a writing git subcommand, say -- and withholding it while asking them to
decide leaves them deciding without it."
  (let ((refusal (che-approval--command-refusal tool-id arguments)))
    (format "Approve %s risk tool %s with %s?%s Shortcuts: %s. "
            (che-approval--risk-level tool-id)
            tool-id
            (che-approval--summarize-arguments arguments)
            (if refusal
                (format " Outside the rules: %s."
                        (che-approval--refusal-text refusal))
              "")
            (che-approval-shortcut-summary tool-id directory))))

(defun che-approval--allow-noninteractive-p ()
  "Return non nil when the current noninteractive policy allows execution."
  (and noninteractive
       (eq che-approval-noninteractive-policy 'approve)))

(defun che-approval--deny-noninteractive-p ()
  "Return non nil when the current noninteractive policy denies execution."
  (and noninteractive
       (eq che-approval-noninteractive-policy 'deny)))

(defun che-approval--notify (observer event)
  "Send EVENT to OBSERVER."
  (when observer
    (funcall observer event)))

(defun che-approval--command-from-arguments (arguments)
  "Return shell command string from ARGUMENTS when present."
  (cdr (assoc "command" arguments)))

(defun che-approval--decision-options (_tool-id &optional _directory)
  "Return exact authorization decisions available to a person."
  '(("allow once" . allow-once)
    ("allow this exact operation for session" . allow-session)
    ("remember this exact operation" . allow-operation)
    ("deny" . deny)))

(defun che-approval--action-hints (_tool-id &optional _directory)
  "Return display strings for exact authorization shortcuts."
  '("C-c C-a once"
    "C-c C-s session"
    "C-c C-r remember exact operation"
    "C-c C-d deny"))

(defun che-approval--canonical (value)
  "Return VALUE in a deterministic shape for authorization digests."
  (cond
   ((hash-table-p value)
    (let (entries)
      (maphash (lambda (key item)
                 (push (cons key (che-approval--canonical item)) entries))
               value)
      (sort entries (lambda (left right)
                      (string< (format "%s" (car left))
                               (format "%s" (car right)))))))
   ((vectorp value)
    (vconcat (mapcar #'che-approval--canonical (append value nil))))
   ((and (listp value) value
         (seq-every-p (lambda (entry)
                        (and (consp entry) (atom (car entry))))
                      value))
    (sort (mapcar (lambda (entry)
                    (cons (car entry)
                          (che-approval--canonical (cdr entry))))
                  value)
          (lambda (left right)
            (string< (format "%s" (car left))
                     (format "%s" (car right))))))
   ((consp value) (mapcar #'che-approval--canonical value))
   (t value)))

(defun che-approval--digest (value)
  "Return a stable SHA-256 digest of VALUE."
  (secure-hash
   'sha256
   (encode-coding-string
    (prin1-to-string (che-approval--canonical value)) 'utf-8)))

(defun che-approval--canonical-directory (directory)
  "Return a stable absolute DIRECTORY without requiring it to exist."
  (when (and (stringp directory) (not (string-blank-p directory)))
    (file-name-as-directory
     (if (file-exists-p directory)
         (file-truename directory)
       (expand-file-name directory)))))

(defun che-approval--canonical-path (path)
  "Return a stable absolute PATH without changing its resource kind."
  (when (and (stringp path) (not (string-blank-p path)))
    (if (file-exists-p path)
        (file-truename path)
      (expand-file-name path))))

(defun che-approval--proposal-task-id (session)
  "Return the active task identity to which SESSION authority is bound."
  (or (and session (che-session-metadata-get session 'activeTaskId))
      (and session (che-session-metadata-get session 'parentTaskId))
      (and session (concat "session:" (che-session-id session)))
      "session:unbound"))

(defun che-approval--proposal-repository-id (session)
  "Return the repository identity to which SESSION authority is bound."
  (let ((root (and session
                   (che-approval--canonical-directory
                    (che-session-root-directory session)))))
    (if root
        (che-approval--digest root)
      (che-approval--digest
       (list 'unbound (and session (che-session-id session)))))))

(defun che-approval--proposal-operation (tool-id arguments)
  "Return the typed operation name for TOOL-ID and ARGUMENTS."
  (let* ((plan (or (cdr (assoc "__normalized_plan" arguments))
                   (cdr (assq '__normalized_plan arguments))))
         (operation (and (listp plan) (alist-get 'operation plan))))
    (format "%s" (or operation tool-id))))

(defun che-approval--proposal-resources (tool call)
  "Return deterministic resource accesses declared by TOOL for CALL."
  (let ((resource-function (che-forged-tool-resource-function tool)))
    (or (and resource-function
             (condition-case nil
                 (funcall resource-function call)
               (error nil)))
        (when (fboundp 'che-files--tool-target-paths)
          (mapcar (lambda (path)
                    (list :resource
                          (concat "path:"
                                  (che-approval--canonical-path path))
                          :mode 'write))
                  (or (che-files--tool-target-paths
                       (che-forged-tool-id tool)
                       (plist-get call :arguments))
                      nil)))
        (list (list :resource
                    (format "tool:%s" (che-forged-tool-id tool))
                    :mode 'write)))))

(defun che-approval--authorization-proposal (tool call session)
  "Return the exact prepared operation proposal for TOOL and CALL."
  (let* ((tool-id (che-forged-tool-id tool))
         (arguments (plist-get call :arguments))
         (proposal
          (list :session-id
                (if session (che-session-id session) "session:unbound")
                :task-id (che-approval--proposal-task-id session)
                :repository-id (che-approval--proposal-repository-id session)
                :operation (che-approval--proposal-operation tool-id arguments)
                :resource-set-digest
                (che-approval--digest
                 (che-approval--proposal-resources tool call))
                :command-plan-digest
                (che-approval--digest
                 (list (cons 'tool tool-id)
                       (cons 'arguments arguments))))))
    (append
     proposal
     (list :decision-evidence-id
           (format "permission-%s"
                   (che-approval--digest
                    (list (cons 'session (plist-get proposal :session-id))
                          (cons 'call (plist-get call :id))
                          (cons 'task (plist-get proposal :task-id))
                          (cons 'operation (plist-get proposal :operation))
                          (cons 'resources
                                (plist-get proposal :resource-set-digest))
                          (cons 'plan
                                (plist-get proposal
                                           :command-plan-digest)))))))))

(defun che-approval--authorization-record
    (proposal source evidence-id ttl-seconds)
  "Build a complete exact authorization from PROPOSAL."
  (let ((now (che-authorization--now-ms)))
    (che-authorization-record-create
     :id (che-authorization-new-id)
     :source source
     :session-id (plist-get proposal :session-id)
     :task-id (plist-get proposal :task-id)
     :repository-id (plist-get proposal :repository-id)
     :operation (plist-get proposal :operation)
     :resource-set-digest (plist-get proposal :resource-set-digest)
     :command-plan-digest (plist-get proposal :command-plan-digest)
     :created-at now
     :expires-at (+ now (* 1000 ttl-seconds))
     :remaining-uses che-authorization-default-use-limit
     :decision-evidence-id evidence-id)))

(defun che-approval--event-context (tool-id arguments &optional session)
  "Return shared event context for TOOL-ID and ARGUMENTS in SESSION."
  (let ((command (che-approval--command-from-arguments arguments))
        (directory (che-approval--directory-scope tool-id arguments session)))
    (append
     (list :risk (che-approval--risk-level tool-id))
     (list :actions (che-approval--action-hints tool-id directory))
     (when directory
       (list :directory directory))
     (when command
       (list :command command)))))

(defun che-approval--lifecycle-payload
    (tool-id arguments mode &optional consent reason decision-event session proposal)
  "Return bounded approval facts for lifecycle persistence."
  (let ((command (che-approval--command-from-arguments arguments)))
    (delq
     nil
     (list
      (cons 'tool (symbol-name tool-id))
      (cons 'mode (format "%s" mode))
      (cons 'argument_count (if (listp arguments) (length arguments) 0))
      (when-let* ((operation (plist-get proposal :operation)))
        (cons 'operation operation))
      (when-let* ((digest (plist-get proposal :resource-set-digest)))
        (cons 'resource_set_digest digest))
      (when-let* ((digest (plist-get proposal :command-plan-digest)))
        (cons 'command_plan_digest digest))
      (when-let* ((repository-id (plist-get proposal :repository-id)))
        (cons 'repository_id repository-id))
      (when-let* ((task-id (plist-get proposal :task-id)))
        (cons 'authorization_task_id task-id))
      (when-let* ((evidence-id (plist-get proposal :decision-evidence-id)))
        (cons 'permission_evidence_id evidence-id))
      (when command
        (cons 'command (che-approval--summarize-value command)))
      (when-let* ((directory
                   (che-approval--directory-scope tool-id arguments session)))
        (cons 'directory directory))
      (when consent (cons 'consent (format "%s" consent)))
      (when decision-event
        (cons 'decision
              (format "%s" (plist-get decision-event :decision))))
      (when decision-event
        (cons 'approved
              (if (plist-get decision-event :approved) t :json-false)))
      (when (plist-get decision-event :matched-rule)
        (cons 'matched_rule (plist-get decision-event :matched-rule)))
      (when (plist-get decision-event :authorization-id)
        (cons 'authorization_id
              (plist-get decision-event :authorization-id)))
      (when (plist-get decision-event :model)
        (cons 'model (plist-get decision-event :model)))
      (when (plist-get decision-event :degraded)
        (cons 'degraded t))
      (when-let* ((final-reason
                   (or reason (plist-get decision-event :reason))))
        (cons 'reason
              (che-approval--summarize-value final-reason)))))))

(defun che-approval--lifecycle-observer (observer state)
  "Return an observer that captures the final approval event in STATE."
  (lambda (event)
    (when (eq (plist-get event :type) 'approval)
      (setcar state event))
    (che-approval--notify observer event)))

(defun che-approval--emit-lifecycle-request
    (tool-id arguments mode session call proposal)
  "Record one permission request for TOOL-ID and CALL."
  (che-event-emit
   'permission-requested
   :session-id (and session (che-session-id session))
   :session session
   :task-id (plist-get call :id)
   :source 'approval
   :subject call
   :payload (che-approval--lifecycle-payload
             tool-id arguments mode nil nil nil session proposal)))

(defun che-approval--emit-lifecycle-resolution
    (tool-id arguments mode session call consent reason decision-event proposal)
  "Record the effective permission result for TOOL-ID and CALL."
  (ignore tool-id arguments mode)
  (let ((evidence-id (plist-get proposal :decision-evidence-id)))
    (che-event-emit
     'permission-resolved
     :session-id (and session (che-session-id session))
     :task-id (plist-get call :id)
     :source 'approval
     :subject call
     :payload
     (delq
      nil
      (list
       (when evidence-id
         (cons 'permission_evidence_id evidence-id))
       (when consent (cons 'consent (format "%s" consent)))
       (when decision-event
         (cons 'decision
               (format "%s" (plist-get decision-event :decision))))
       (when decision-event
         (cons 'approved
               (if (plist-get decision-event :approved) t :json-false)))
       (when (plist-get decision-event :matched-rule)
         (cons 'matched_rule (plist-get decision-event :matched-rule)))
       (when (plist-get decision-event :authorization-id)
         (cons 'authorization_id
               (plist-get decision-event :authorization-id)))
       (when (plist-get decision-event :model)
         (cons 'model (plist-get decision-event :model)))
       (when (plist-get decision-event :degraded)
         (cons 'degraded t))
       (when-let* ((final-reason
                    (or reason (plist-get decision-event :reason))))
         (cons 'reason
               (che-approval--summarize-value final-reason))))))))

(defun che-approval--set-pending-decision (decision)
  "Set pending approval DECISION and exit the minibuffer when active."
  (unless che-approval--pending-request
    (user-error "No pending approval"))
  (setq che-approval--pending-decision decision)
  (when (active-minibuffer-window)
    (exit-minibuffer)))

(defun che-approval-allow-once ()
  "Approve the current pending request once."
  (interactive)
  (che-approval--set-pending-decision 'allow-once))

(defun che-approval-allow-session ()
  "Approve the current pending request for this session."
  (interactive)
  (che-approval--set-pending-decision 'allow-session))

(defun che-approval-allow-operation ()
  "Remember the current exact operation for bounded future reuse."
  (interactive)
  (che-approval--set-pending-decision 'allow-operation))

(defun che-approval-deny ()
  "Deny the current pending approval request."
  (interactive)
  (che-approval--set-pending-decision 'deny))

(defun che-approval--install-minibuffer-bindings ()
  "Install approval shortcut bindings in the active minibuffer."
  (use-local-map (copy-keymap (current-local-map)))
  (local-set-key (kbd "C-c C-a") #'che-approval-allow-once)
  (local-set-key (kbd "C-c C-s") #'che-approval-allow-session)
  (local-set-key (kbd "C-c C-r") #'che-approval-allow-operation)
  (local-set-key (kbd "C-c C-d") #'che-approval-deny))

(defun che-approval--prompt-for-decision (tool-id arguments &optional session)
  "Prompt for TOOL-ID with ARGUMENTS in SESSION and return a decision symbol."
  (let* ((directory (che-approval--directory-scope tool-id arguments session))
         (che-approval--pending-request
          (list :tool-id tool-id
                :arguments arguments
                :directory directory))
         (choices (che-approval--decision-options tool-id directory))
         (che-approval--pending-request
          (append che-approval--pending-request
                  (list :options choices)))
         (che-approval--pending-decision nil)
         choice)
    (unwind-protect
        (progn
          (setq choice
                (minibuffer-with-setup-hook
                    #'che-approval--install-minibuffer-bindings
                  (completing-read
                   (che-approval--prompt tool-id arguments directory)
                   (mapcar #'car choices)
                   nil
                   t
                   nil
                   nil
                   "allow once")))
          (or che-approval--pending-decision
              (cdr (assoc choice choices))
              'deny))
      (setq che-approval--pending-request nil)
      (setq che-approval--pending-decision nil))))

(defun che-approval--decide (tool-id arguments &optional session)
  "Return approval decision for TOOL-ID with ARGUMENTS and SESSION."
  (cond
   (che-approval-decision-function
    (funcall che-approval-decision-function tool-id arguments session))
   (t
    (che-approval--prompt-for-decision tool-id arguments session))))

(defun che-approval--decision-authorization (tool call decision session)
  "Return the exact authorization requested by DECISION for TOOL and CALL."
  (unless session
    (user-error "Remembered authorization requires an active session"))
  (let ((proposal (che-approval--authorization-proposal tool call session)))
    (pcase decision
      ('allow-session
       (che-approval--authorization-record
        proposal 'human (plist-get proposal :decision-evidence-id)
        che-authorization-session-ttl-seconds))
      ('allow-operation
       (che-approval--authorization-record
        proposal 'human (plist-get proposal :decision-evidence-id)
        che-authorization-persistent-ttl-seconds))
      (_ nil))))

(defun che-approval--apply-decision (tool call decision &optional session)
  "Apply DECISION for prepared TOOL and CALL, returning its record or t."
  (pcase decision
    ('allow-once t)
    ('deny nil)
    ((or 'allow-session 'allow-operation)
     (let ((record
            (che-approval--decision-authorization tool call decision session)))
       (che-authorization-add
        record (if (eq decision 'allow-session) 'session 'persistent) session)))
    (_ nil)))

(defun che-approval--notify-authorization-created (observer record storage)
  "Tell OBSERVER that exact RECORD was created in STORAGE."
  (when (che-authorization-record-p record)
    (che-approval--notify
     observer
     (list :type 'authorization-created
           :authorization-id (che-authorization-record-id record)
           :operation (che-authorization-record-operation record)
           :storage storage
           :expires-at (che-authorization-record-expires-at record)
           :remaining-uses (che-authorization-record-remaining-uses record)
           :approved t))))

(defun che-approval--authorize-by-rules (tool tool-id arguments session observer)
  "Decide CALL of TOOL from `che-approval-rules' with no guard to consult.
Returns the consent symbol, or nil after telling OBSERVER why not.

Every event this reports carries `:degraded t'.  Under `guarded' the guard
is meant to decide; falling back to a table that can only say no is a
worse mode than the one the user asked for, and the one thing that must
not happen is for it to look the same from outside."
  (let ((verdict (che-approval-evaluate-rules
                  tool (list :arguments arguments) session)))
    (pcase verdict
      ('allow
       (che-approval--notify
        observer
        (append (list :type 'approval
                      :tool (symbol-name tool-id)
                      :decision 'guarded-fallback
                      :degraded t
                      :approved t)
                (che-approval--event-context tool-id arguments session)))
       'rule)
      (`(deny . ,reason)
       (che-approval--notify
        observer
        (append (list :type 'approval
                      :tool (symbol-name tool-id)
                      :decision 'guarded-fallback
                      :degraded t
                      :approved nil
                      :reason reason)
                (che-approval--event-context tool-id arguments session)))
       nil)
      (_
       ;; No rule had an opinion.  With no guard and nobody to ask, running
       ;; an unexamined write is the one outcome this mode must not produce,
       ;; so silence means no.
       (che-approval--notify
        observer
        (append (list :type 'approval
                      :tool (symbol-name tool-id)
                      :decision 'guarded-fallback
                      :degraded t
                      :approved nil
                      :reason (concat "no guard model is configured and no "
                                      "fallback rule allowed this call"))
                (che-approval--event-context tool-id arguments session)))
       nil))))

(defconst che-approval--fell-through '--fell-through
  "What the fast path returns when it has no answer.

A sentinel rather than nil, because nil is a decision here: the fast path
returning \"no opinion\" and returning \"denied\" have to be different
values or the mode branch runs after a refusal.")

(defun che-approval--fast-path (tool call session observer)
  "Decide CALL of TOOL without consulting the mode, or return no opinion.

The steps here are the ones that do not depend on which mode is in force,
and keeping them ahead of the mode branch is load-bearing in two ways.

It is what makes `guarded' affordable: an authorization or a tool that needs no
approval is settled without a model request, so the guard only ever sees
the calls that are actually in question.

And it is why a shadow run under `manual' produces samples worth tuning
on.  Because nothing here asks which mode it is, the set of calls that
reach a person under `manual' is the same set that reaches the guard under
`guarded'.  Move one of these steps inside a mode branch and that stops
being true -- the samples would then come from a different distribution
than the one they are used to tune."
  (let ((tool-id (che-forged-tool-id tool))
        (arguments (plist-get call :arguments))
        (mode (che-approval-effective-mode session))
        (proposal (che-approval--authorization-proposal tool call session)))
    (cond
     ((eq mode 'dangerous)
      (che-approval--notify
       observer
       (append (list :type 'approval
                     :tool (symbol-name tool-id)
                     :decision 'dangerous-mode
                     :approved t)
               (che-approval--event-context tool-id arguments session)))
      'dangerous)
     ((not (che-approval-tool-required-p tool call)) 'rule)
     ((when-let ((record (che-authorization-match proposal session)))
        (che-authorization-consume record session)
        (che-approval--notify
         observer
         (append (list :type 'approval
                       :tool (symbol-name tool-id)
                       :decision 'authorized
                       :approved t
                       :source (che-authorization-record-source record)
                       :authorization-id
                       (che-authorization-record-id record)
                       :operation
                       (che-authorization-record-operation record)
                       :remaining-uses
                       (che-authorization-record-remaining-uses record))
                 (che-approval--event-context tool-id arguments session)))
        'authorization))
     (t che-approval--fell-through))))

(defun che-approval--ask-a-person (tool call session observer)
  "Ask about prepared TOOL and CALL in SESSION, returning consent or nil."
  (let* ((tool-id (che-forged-tool-id tool))
         (arguments (plist-get call :arguments))
         (directory (che-approval--directory-scope
                     tool-id arguments session)))
    (cond
     ((che-approval--allow-noninteractive-p) 'rule)
     ((che-approval--deny-noninteractive-p) nil)
     (t
      (let ((prompt (che-approval--prompt tool-id arguments directory)))
        (che-approval--notify
         observer
         (append
          (list :type 'approval-pending
                :tool (symbol-name tool-id)
                :prompt prompt
                :options (che-approval--decision-options tool-id directory))
          (che-approval--event-context tool-id arguments session)))
        (let* ((decision (che-approval--decide tool-id arguments session))
               (result (che-approval--apply-decision
                        tool call decision session))
               (approved (and result t))
               (storage (and (che-authorization-record-p result)
                             (if (eq decision 'allow-session)
                                 'session 'persistent))))
          (che-approval--notify-authorization-created observer result storage)
          (che-approval--notify
           observer
           (append
            (list :type 'approval
                  :tool (symbol-name tool-id)
                  :decision decision
                  :approved approved)
            (when (che-authorization-record-p result)
              (list :authorization-id
                    (che-authorization-record-id result)
                    :operation
                    (che-authorization-record-operation result)))
            (che-approval--event-context tool-id arguments session)))
          (and approved 'human)))))))

;;; The guard branch

(defun che-approval--floor-refusal (tool-id arguments session)
  "Return a reason no verdict can override for TOOL-ID with ARGUMENTS, or nil.

Evaluated before a request is made, so a call the floor refuses costs no
model call and is refused by the layer that actually knows why."
  (when (and (fboundp 'che-approval-guard-never-allow-p)
             (fboundp 'che-approval-guard--environment))
    (condition-case err
        (che-approval-guard-never-allow-p
         tool-id arguments (che-approval-guard--environment session))
      ;; A floor that errors must refuse.  Reporting no reason would let the
      ;; call proceed to the guard, which is the one direction this must not
      ;; fail in.
      (error (format "the floor could not be evaluated: %s"
                     (error-message-string err))))))

(defun che-approval--authorize-by-guard
    (tool tool-id arguments session observer callback)
  "Ask the guard about TOOL with ARGUMENTS and pass the outcome to CALLBACK.

CALLBACK receives (CONSENT REASON VERDICT).  The verdict is passed on
rather than logged here so that one caller decides what it is compared
against: under shadow running this same verdict is the sample, and logging
it twice would make the disagreement rate depend on the mode.

Three things settle a call before a request is made, and each of them is
cheaper and more certain than a verdict: the floor, which no verdict can
override; the command gate's own yes, which is a deterministic rule about
the exact command; and a refusal of this same call earlier in the session."
  (if-let ((floor (che-approval--floor-refusal tool-id arguments session)))
      (progn
        (che-approval--notify
         observer
         (append (list :type 'approval
                       :tool (symbol-name tool-id)
                       :decision 'floor
                       :approved nil
                       :reason floor)
                 (che-approval--event-context tool-id arguments session)))
        ;; No verdict: the floor spends no model call, so there is no sample
        ;; here either.  Recording one would put calls in the log that the
        ;; guard never sees.
        (funcall callback nil floor nil))
    (cond
     ((che-approval--gate-allows-p tool (list :arguments arguments) session)
      (che-approval--notify
       observer
       (append (list :type 'approval
                     :tool (symbol-name tool-id)
                     :decision 'command-gate
                     :approved t)
               (che-approval--event-context tool-id arguments session)))
      (funcall callback 'rule nil nil))
     ((che-approval--remembered-refusal session tool-id arguments)
      (let ((remembered (che-approval--remembered-refusal
                         session tool-id arguments)))
        (che-approval--notify
         observer
         (append (list :type 'approval
                       :tool (symbol-name tool-id)
                       :decision 'guard-remembered
                       :approved nil
                       :reason remembered)
                 (che-approval--event-context tool-id arguments session)))
        ;; No new verdict, so no new sample: this is the same call the log
        ;; already holds one for.
        (funcall callback nil remembered nil)))
     (t
      (che-approval--request-verdict
       tool tool-id arguments session observer callback)))))

(defun che-approval--gate-allows-p (tool call session)
  "Return non-nil when the command gate itself allows CALL of TOOL.

An enumerated, deterministic answer about this exact command, and where
one exists it is the end of the matter: paying a model request to
re-examine a command a rule already cleared spends money to make a
certain answer less certain."
  (eq (che-approval-rule-command-gate tool call session) 'allow))

(defun che-approval--remembered-refusal (session tool-id arguments)
  "Return why TOOL-ID with ARGUMENTS was already refused in SESSION, or nil."
  (when (fboundp 'che-approval-guard-remembered-refusal)
    (che-approval-guard-remembered-refusal session tool-id arguments)))

(defun che-approval--guard-refusal-reason (verdict)
  "Explain why VERDICT cannot authorize execution without changing it."
  (let ((reason (che-approval-guard-verdict-reason verdict)))
    (if (not (eq (che-approval-guard-verdict-decision verdict) 'allow))
        reason
      (let ((confidence (che-approval-guard-verdict-confidence verdict))
            (rule (che-approval-guard-verdict-matched-rule verdict)))
        (concat
         "Guard decision allow did not authorize execution: "
         (string-join
          (delq nil
                (list
                 (unless (eq confidence 'high)
                   (format "confidence %s; high confidence is required"
                           (or confidence 'unspecified)))
                 (unless (and (stringp rule)
                              (not (string-empty-p (string-trim rule))))
                   "a nonempty matched rule is required")))
          "; ")
         ". Model reason: " (or reason "No model reason supplied."))))))

(defun che-approval--request-verdict
    (tool tool-id arguments session observer callback)
  "Ask the guard about TOOL-ID with ARGUMENTS and report to CALLBACK."
  ;; Nothing is asked of the user under this mode, so the only sign a
  ;; request is out is this one.  Announced before it is sent and paired
  ;; with the verdict event that follows: a turn that looks idle while a
  ;; model is being consulted is how this mode gets read as a hang.
  (che-approval--notify
   observer
   (append (list :type 'approval-guard-pending
                 :tool (symbol-name tool-id))
           (che-approval--event-context tool-id arguments session)))
  (che-approval-guard-request
   tool (list :arguments arguments) session
   (lambda (verdict)
     (let* ((allowed (che-approval-guard-verdict-allows-p verdict))
            (refusal-reason
             (unless allowed (che-approval--guard-refusal-reason verdict))))
       ;; Remembered so the same call does not buy the same answer twice,
       ;; and only the refusal is: an allow that outlived its request would
       ;; mint reusable authority; remembered authorizations are human decisions.
       (unless allowed
         (when (fboundp 'che-approval-guard-remember-refusal)
           (che-approval-guard-remember-refusal
            session tool-id arguments refusal-reason)))
       (che-approval--notify
        observer
        (append (list :type 'approval
                      :tool (symbol-name tool-id)
                      :decision 'guard
                      :approved (and allowed t)
                      :verdict (che-approval-guard-verdict-decision verdict)
                      :matched-rule
                      (che-approval-guard-verdict-matched-rule verdict)
                      :reason (if allowed
                                  (che-approval-guard-verdict-reason verdict)
                                refusal-reason)
                      :confidence
                      (che-approval-guard-verdict-confidence verdict)
                      :model (che-approval-guard-verdict-model verdict)
                      :elapsed (che-approval-guard-verdict-elapsed verdict))
                (che-approval--event-context tool-id arguments session)))
       ;; `guard' rather than `rule', and it sits beside `human' in
       ;; `che-approval-command-consent-p'.  A verdict the tool then
       ;; refuses anyway would make the guard decoration, and the gate's
       ;; objection was already handed to it as evidence.
       (funcall callback
                (and allowed 'guard)
                refusal-reason
                verdict)))))

;;; Shadow running

(defun che-approval--shadow-p (session)
  "Return non-nil when the guard should run alongside SESSION's mode.

An orthogonal switch, not a fourth mode: whatever mode is in force keeps
deciding, and the verdict is recorded beside the answer that mode gave."
  (and (bound-and-true-p che-approval-guard-shadow)
       (fboundp 'che-approval-guard-request)
       (che-approval--guard-available-p session)))

(defun che-approval--guard-would-see-p (tool call session)
  "Return non-nil when CALL of TOOL is the sort a guard rules on.

The one question the shadow sampler has to get right: would this call
reach the guard under `guarded'?  Sampling anything else gives the tuning
set a distribution the guard never faces, and a prompt tuned on it does
not transfer.  So everything settled above or beside the verdict is
excluded here -- a tool that needs no approval, an authorization, a command the
gate itself allows, and a call the floor refuses."
  (let ((tool-id (che-forged-tool-id tool))
        (arguments (plist-get call :arguments)))
    (and (che-approval-tool-required-p tool call)
         (not (che-authorization-match
               (che-approval--authorization-proposal tool call session)
               session))
         (not (che-approval--gate-allows-p tool call session))
         (not (che-approval--floor-refusal tool-id arguments session)))))

(defun che-approval--record-verdict
    (verdict tool-id arguments mode reference session &optional task-id)
  "Log VERDICT about TOOL-ID with ARGUMENTS under MODE, against REFERENCE.

REFERENCE is nil, or a cons of what actually decided and what sort of
answer that is -- `human', `rules' or `none'.  A reference is a comparison
and not ground truth, which is why its sort is kept: the fortieth allow a
tired person clicks is a noisy label, and offline analysis has to be able
to weigh it as one."
  (when (che-approval-guard-verdict-p verdict)
    (when (and reference (fboundp 'che-approval-guard-verdict-note-reference))
      (che-approval-guard-verdict-note-reference
       verdict (car reference) (cdr reference)))
    (when (fboundp 'che-approval-guard-log-verdict)
      (che-approval-guard-log-verdict
       verdict tool-id arguments mode session task-id))))

(defun che-approval--shadow-start (tool call session observer)
  "Begin a shadow verdict for CALL of TOOL and return a function to settle it.

The returned function takes (REFERENCE REFERENCE-KIND) -- what actually
decided, and whether that was a person, the fallback rules or the guard
itself -- and is called once the real decision is known.  Whichever of the
two arrives second writes the paired sample.

Returns a function that does nothing when shadow running is off or when
this call is not one a guard would rule on, so the caller has no branch to
forget and no mode has its own idea of what gets sampled."
  (if (not (and (che-approval--shadow-p session)
                (che-approval--guard-would-see-p tool call session)))
      #'ignore
    (let ((verdict nil)
          (reference nil)
          (reference-kind nil)
          (settled nil)
          (mode (che-approval-effective-mode session))
          (tool-id (che-forged-tool-id tool)))
      (cl-labels
          ((maybe-record
            ()
            (when (and verdict reference-kind (not settled))
              (setq settled t)
              (when (fboundp 'che-approval-guard-verdict-mark-shadow)
                (che-approval-guard-verdict-mark-shadow verdict))
              (che-approval--record-verdict
               verdict tool-id (plist-get call :arguments) mode
               (cons reference reference-kind) session (plist-get call :id))
              (che-approval--notify
               observer
               (append
                (list :type 'approval-shadow
                      :tool (symbol-name tool-id)
                      :mode mode
                      ;; Stated rather than left to the event's type,
                      ;; because a log line saying a guard ruled when it
                      ;; only watched is the one reading that must not be
                      ;; possible.
                      :shadow t
                      :verdict (che-approval-guard-verdict-decision verdict)
                      :matched-rule
                      (che-approval-guard-verdict-matched-rule verdict)
                      :reason (che-approval-guard-verdict-reason verdict)
                      :confidence
                      (che-approval-guard-verdict-confidence verdict)
                      :model (che-approval-guard-verdict-model verdict)
                      :elapsed (che-approval-guard-verdict-elapsed verdict)
                      :would-allow
                      (and (che-approval-guard-verdict-allows-p verdict) t)
                      ;; The reference is a comparison, not ground truth.
                      ;; A person's fortieth "allow" is a noisy label, so
                      ;; offline analysis has to be able to see which kind
                      ;; of answer it is being measured against.
                      :reference (and reference t)
                      :reference-kind reference-kind)
                (che-approval--event-context
                 tool-id (plist-get call :arguments) session))))))
        ;; Fire and forget.  The verdict changes nothing, so nothing waits
        ;; for it -- which is what lets this stay on under `manual' without
        ;; costing the user any latency.
        (condition-case nil
            (che-approval-guard-request
             tool call session
             (lambda (result) (setq verdict result) (maybe-record)))
          (error nil))
        (lambda (real-consent kind)
          (setq reference real-consent)
          (setq reference-kind (or kind 'none))
          (maybe-record))))))

(defun che-approval-authorize (tool call &optional session observer)
  "Decide whether CALL of TOOL may run, and say how it was permitted.

Returns nil when it may not, and otherwise one of `dangerous', `authorization',
`rule' or `human' -- the caller binds that to `che-approval-consent'
around execution so tools can tell whether a person saw this command.

Synchronous, so it cannot consult the guard: a verdict arrives in a
callback and there is nowhere here to wait for one.  Under `guarded' with
a guard available this therefore refuses, rather than quietly falling back
to the rules the guard exists to replace.  Callers on the live path use
`che-approval-authorize-async'."
  (let* ((tool-id (che-forged-tool-id tool))
         (arguments (plist-get call :arguments))
         (mode (che-approval-effective-mode session))
         (proposal (che-approval--authorization-proposal tool call session))
         (decision-state (list nil))
         (observer (che-approval--lifecycle-observer
                    observer decision-state)))
    (che-approval--emit-lifecycle-request
     tool-id arguments mode session call proposal)
    (let* ((fast (che-approval--fast-path tool call session observer))
           (consent
            (cond
             ((not (eq fast che-approval--fell-through)) fast)
             ((and (eq mode 'guarded)
                   (che-approval--guard-available-p session))
              (che-approval--notify
               observer
               (append (list :type 'approval
                             :tool (symbol-name tool-id)
                             :decision 'guard-unreachable
                             :approved nil
                             :reason
                             (concat "this entry point cannot consult the "
                                     "guard; call it asynchronously"))
                       (che-approval--event-context
                        tool-id arguments session)))
              nil)
             ((eq mode 'guarded)
              (che-approval--authorize-by-rules
               tool tool-id arguments session observer))
             (t (che-approval--ask-a-person
                 tool call session observer)))))
      (che-approval--emit-lifecycle-resolution
       tool-id arguments mode session call consent nil (car decision-state)
       proposal)
      consent)))

(defun che-approval--guard-available-p (session)
  "Return non-nil when a guard verdict could be obtained for SESSION."
  (and (fboundp 'che-approval-guard-enabled-p)
       (che-approval-guard-enabled-p session)))

(defun che-approval-authorize-async (tool call session observer callback)
  "Decide whether CALL of TOOL may run and pass the answer to CALLBACK.

CALLBACK receives (CONSENT REASON RECEIPT): CONSENT is nil or one of
`dangerous', `authorization', `rule', `human' or `guard', REASON explains a
refusal, and RECEIPT is transient proof of an approved outbound call.  Denied
and non-outbound calls have no receipt.  The reason is part of the contract
because a denial goes back to the assistant as a tool result, and \"denied\"
with nothing after it is what sent it round the same loop for eight minutes.

Asynchronous because a guard verdict is, and every live tool execution
comes through here so that the guard covers all of it."
  (let* ((tool-id (che-forged-tool-id tool))
         (arguments (plist-get call :arguments))
         (mode (che-approval-effective-mode session))
         (proposal (che-approval--authorization-proposal tool call session))
         (decision-state (list nil))
         (observer (che-approval--lifecycle-observer
                    observer decision-state))
         (finished nil)
         (finish
          (lambda (consent reason)
            (unless finished
              (setq finished t)
              (che-approval--emit-lifecycle-resolution
               tool-id arguments mode session call consent reason
               (car decision-state) proposal)
              (funcall
               callback consent reason
               (and consent
                    (memq 'outbound (che-forged-tool-effects tool))
                    (che-authorization-issue-receipt
                     proposal consent
                     (plist-get (car decision-state) :authorization-id)))))))
         (fast nil))
    (che-approval--emit-lifecycle-request
     tool-id arguments mode session call proposal)
    (setq fast (che-approval--fast-path tool call session observer))
    (cond
     ;; `dangerous' is a decision about the mode rather than a step the
     ;; fast path took, and it is the one mode where a shadow run measures
     ;; something the others cannot: real traffic that all ran, against
     ;; which a guard's denials are its false-denial rate.
     ((eq fast 'dangerous)
      (funcall (che-approval--shadow-start tool call session observer)
               'dangerous 'none)
      (funcall finish 'dangerous nil))
     ((not (eq fast che-approval--fell-through))
      (funcall finish fast nil))
     ;; Past this point the call is genuinely in question, which is exactly
     ;; the population a shadow run wants to sample: the same set in every
     ;; mode, because the steps above this are the same in every mode.
     ;; A guard that is shadowing decides nothing, in this mode as in any
     ;; other -- that is the whole of what shadow running means, and an
     ;; exception here would make the switch mean one thing under `manual'
     ;; and another under `guarded'.  So this mode falls back to the rules
     ;; while the shadow watches, and turning the switch off is what hands
     ;; the decision back to the guard.  Deliberate degradation, chosen by
     ;; setting the switch, and the reason the switch ships off.
     ((and (eq mode 'guarded)
           (che-approval--guard-available-p session)
           (not (che-approval--shadow-p session)))
      (che-approval--authorize-by-guard
       tool tool-id arguments session observer
       (lambda (consent reason verdict)
         (che-approval--record-verdict
          verdict tool-id arguments mode nil session (plist-get call :id))
         (funcall finish consent reason))))
     ((eq mode 'guarded)
      (let ((settle (che-approval--shadow-start tool call session observer))
            (consent (che-approval--authorize-by-rules
                      tool tool-id arguments session observer)))
        (funcall settle consent 'rules)
        (funcall finish consent
                 (unless consent
                   (if (che-approval--shadow-p session)
                       (concat "the guard is running in shadow, so the "
                               "fallback rules decided, and they did not "
                               "allow this call")
                     (concat "no guard model is configured, and the "
                             "fallback rules did not allow this call"))))))
     (t
      ;; `manual', and the pairing worth having: the reference is a
      ;; person's actual decision, and the calls a person sees here are the
      ;; same set a guard would see under `guarded'.
      (let ((settle (che-approval--shadow-start tool call session observer))
            (consent (che-approval--ask-a-person
                      tool call session observer)))
        (funcall settle consent 'human)
        (funcall finish consent
                 (unless consent
                   "the user declined this call")))))))

(defun che-approval-request-tool-creation (description spec)
  "Request approval for creating a generated tool from DESCRIPTION and SPEC."
  (let* ((tool-id (plist-get spec :id))
         (language (plist-get spec :language))
         (prompt (format
                  "Approve high risk tool creation %s in %s for %s? "
                  tool-id
                  language
                  (che-approval--summarize-value description))))
    (cond
     ((eq (che-approval-effective-mode) 'dangerous) t)
     ((not che-approval-tool-creation-required) t)
     ((che-approval--allow-noninteractive-p) t)
     ((che-approval--deny-noninteractive-p) nil)
     (t
      (y-or-n-p prompt)))))
(provide 'che-approval)
;;; che-approval.el ends here
