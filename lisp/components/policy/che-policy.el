;;; che-policy.el --- Deterministic execution policy & authorization -*- lexical-binding: t; -*-

;;; Commentary:
;; Purely deterministic execution policy and authorization gate for che.
;; Supports four execution modes (readonly, default, auto-workspace, full-auto),
;; orthogonal human approval callback, explicit allow/ask/deny rules, and
;; session takeover-generation fencing.  Zero model-based guards.

;;; Code:

(require 'cl-lib)
(require 'che-host)
(require 'che-types)
(require 'che-kernel)
(require 'che-patch)

(defconst che-policy-modes '(readonly default auto-workspace full-auto)
  "Supported execution policy modes.")

(defconst che-policy-mutating-tools
  '("write" "edit" "apply_patch" "bash" "self_operate" "plan_exit")
  "Tool names considered side-effecting.")

(defconst che-policy-readonly-tools
  '("read" "glob" "grep" "git_check" "replace_preview" "todo" "skill_load" "history_search"
    "self_inspect" "plan_enter" "bash_status" "mcp_search"
    "emacs_eval_read" "emacs_buffer_read" "emacs_diagnostics"
    "emacs_diff_preview")
  "Tool names considered read-only or session-local planning.")

(defconst che-policy-dangerous-bash-patterns
  '("\\brm[[:space:]]+-rf[[:space:]]+/"
    "\\bmkfs\\b"
    "\\bdd[[:space:]]+if="
    ":[(][)][[:space:]]*[{]"
    "\\bshutdown\\b"
    "\\breboot\\b"
    "\\bgit[[:space:]]+push[[:space:]]+--force\\b"
    "\\bgit[[:space:]]+reset[[:space:]]+--hard\\b")
  "Deterministic regular expressions matching destructive shell commands.")

(defconst che-policy-readonly-bash-prefixes
  '("ls" "cat" "head" "tail" "wc" "pwd" "echo" "printf" "grep" "rg"
    "fd" "find" "which" "env" "uname" "date"
    "git status" "git log" "git diff" "git show" "git rev-parse" "git branch")
  "Shell command prefixes treated as read-only inspection commands.")

(defun che-policy-normalize-mode (mode)
  "Normalize MODE symbol or string into one of `che-policy-modes'."
  (let ((sym (cond
              ((symbolp mode) mode)
              ((stringp mode) (intern (downcase (string-trim mode))))
              (t 'default))))
    (if (memq sym che-policy-modes) sym 'default)))

(defun che-policy--inside-workspace-p (path workspace)
  "Return non-nil when PATH resolves inside WORKSPACE."
  (when (and (stringp path) (not (string-empty-p path))
             (stringp workspace) (not (string-empty-p workspace)))
    (let* ((ws (file-name-as-directory (file-truename (expand-file-name workspace))))
           (abs (expand-file-name path ws))
           (tail nil)
           (cur abs))
      (while (and cur (not (file-exists-p cur)))
        (let ((parent (directory-file-name (or (file-name-directory (directory-file-name cur)) "")))
              (leaf (file-name-nondirectory (directory-file-name cur))))
          (if (or (string-empty-p parent) (string= parent (directory-file-name cur)))
              (setq cur nil)
            (push leaf tail)
            (setq cur parent))))
      (let ((real (if cur
                      (let ((base (file-truename cur)))
                        (dolist (seg tail base)
                          (setq base (expand-file-name seg base))))
                    abs)))
        (string-prefix-p ws (if (file-directory-p real)
                                (file-name-as-directory real)
                              real))))))

(defun che-policy--secret-path-p (path)
  "Return non-nil when PATH points to a credential or private key location."
  (when (stringp path)
    (let ((norm (downcase (expand-file-name path))))
      (or (string-match-p "/\\.ssh/" norm)
          (string-match-p "/\\.gnupg/" norm)
          (string-match-p "/\\.aws/" norm)
          (string-match-p "/\\.env\\(?:\\.[a-z0-9._-]+\\)?\\'" norm)
          (string-match-p "/\\.che/profiles/[^/]+/daemon\\.json\\'" norm)
          (string-match-p "/id_\\(?:rsa\\|ed25519\\|ecdsa\\)\\'" norm)
          (string-match-p "/credentials\\.json\\'" norm)
          (string-suffix-p "/.authinfo" norm)
          (string-suffix-p "/.authinfo.gpg" norm)
          (string-suffix-p "/.netrc" norm)))))

(defun che-policy--readonly-bash-p (cmd)
  "Return non-nil if shell command CMD is a simple read-only inspection."
  (when (stringp cmd)
    (let ((trimmed (string-trim cmd)))
      (and (not (string-match-p "[;&|`$<>]" trimmed))
           (cl-some (lambda (prefix)
                      (or (string= trimmed prefix)
                          (string-prefix-p (concat prefix " ") trimmed)))
                    che-policy-readonly-bash-prefixes)))))

(defun che-policy--dangerous-bash-p (cmd)
  "Return non-nil if shell command CMD matches destructive patterns."
  (when (stringp cmd)
    (cl-some (lambda (rx) (string-match-p rx cmd))
             che-policy-dangerous-bash-patterns)))

(defun che-policy--match-rule (rule tool-name path cmd)
  "Return non-nil if `che-permission-rule' RULE matches TOOL-NAME, PATH, or CMD."
  (let* ((r-tool (che-permission-rule-tool rule))
         (r-pat (che-permission-rule-pattern rule))
         (tool-ok (or (null r-tool) (string= r-tool "*") (string= r-tool tool-name))))
    (when tool-ok
      (if (or (null r-pat) (string= r-pat "*"))
          t
        (let ((subject (cond
                        ((and (stringp cmd) (not (string-empty-p cmd))) cmd)
                        ((and (stringp path) (not (string-empty-p path))) path)
                        (t tool-name))))
          (string-match-p r-pat subject))))))

(defun che-policy--extract-path (tool-name args)
  "Extract primary target path from ARGS alist for TOOL-NAME, if any."
  (or (che-types-alist-get args 'path)
      (che-types-alist-get args 'file_path)
      (che-types-alist-get args 'target)
      (when (string= tool-name "apply_patch")
        (che-types-alist-get args 'cwd))))

(defun che-policy--extract-paths (tool-name args workspace &optional session)
  "Return list of all target paths touched by TOOL-NAME with ARGS in WORKSPACE."
  (if (string= tool-name "apply_patch")
      (che-patch-paths (che-patch-from-args args workspace session))
    (when-let* ((p (che-policy--extract-path tool-name args)))
      (list p))))

(defun che-policy-allow-tool-for-session (session tool)
  "Grant session-scoped approval for TOOL on SESSION without full-auto."
  (when (and session (stringp tool) (not (string-empty-p tool)))
    (let* ((meta (che-session-runtime-meta session))
           (cur (plist-get meta :session-allow-tools))
           (next (if (member tool cur) cur (cons tool cur))))
      (setf (che-session-runtime-meta session)
            (plist-put meta :session-allow-tools next))
      next)))

(defun che-policy-evaluate (req)
  "Evaluate authorization request plist REQ synchronously.
REQ keys: :tool :args :mode :workspace :rules :session :generation.
Returns plist with :decision (allow|ask|deny), :reason, and :rule-id."
  (let* ((tool (or (plist-get req :tool) ""))
         (args (plist-get req :args))
         (mode (che-policy-normalize-mode (plist-get req :mode)))
         (workspace (plist-get req :workspace))
         (rules (plist-get req :rules))
         (session (plist-get req :session))
         (expected-gen (plist-get req :generation))
         (invalid nil)
         (paths (condition-case err (che-policy--extract-paths tool args workspace session)
                  (error (setq invalid (error-message-string err)) nil)))
         (path (car paths))
         (cmd (che-types-alist-get args 'command))
         (secret-hit nil)
         (outside-hit nil)
         (matched-rule nil))
    (cond
     ;; Takeover fence: stale generation is denied immediately.
     ((and session (integerp expected-gen)
           (not (= expected-gen (che-session-takeover-generation session))))
      (list :decision 'deny
            :reason "Session control taken over (takeover-generation stale)"
            :rule-id "takeover-fence"))
     (invalid (list :decision 'deny :reason invalid :rule-id "invalid-paths"))
     ;; Explicit user rules evaluated in order (first match wins).
     ((progn
        (setq matched-rule
              (cl-find-if
               (lambda (r)
                 (if (and (equal tool "apply_patch") paths)
                     (funcall (if (eq (che-permission-rule-decision r) 'allow)
                                  #'cl-every #'cl-some)
                              (lambda (p) (che-policy--match-rule r tool p nil)) paths)
                   (che-policy--match-rule r tool path cmd)))
               rules))
        matched-rule)
      (list :decision (che-permission-rule-decision matched-rule)
            :reason (or (che-permission-rule-reason matched-rule)
                        (format "Matched policy rule %s"
                                (che-permission-rule-id matched-rule)))
            :rule-id (che-permission-rule-id matched-rule)))
     ;; Secret locations are always blocked from unapproved access or edits.
     ((and (member tool '("write" "edit" "apply_patch" "emacs_apply_diff_review" "read"))
           (setq secret-hit (cl-find-if #'che-policy--secret-path-p paths)))
      (list :decision (if (eq mode 'full-auto) 'ask 'deny)
            :reason (format "Sensitive credential path requires protection: %s" secret-hit)
            :rule-id "secret-path-guard"))
     ;; Destructive shell commands require explicit ask or deny.
     ((and (string= tool "bash") (che-policy--dangerous-bash-p cmd))
      (list :decision (if (eq mode 'readonly) 'deny 'ask)
            :reason "Destructive shell command pattern requires confirmation"
            :rule-id "dangerous-bash"))
     ((and (equal tool "apply_patch") (eq t (che-types-alist-get args 'dry_run))
           (cl-every (lambda (p) (che-policy--inside-workspace-p p workspace)) paths))
      (list :decision 'allow :reason "Workspace patch preview only"))
     ((and (eq mode 'readonly) (equal tool "plan_exit") session
           (plist-get (che-session-runtime-meta session) :pre-plan-mode))
      (list :decision 'ask :reason "Resume the pre-plan permission mode?"))
     ;; Readonly mode permits only readonly tools.
     ((eq mode 'readonly)
      (if (member tool che-policy-readonly-tools)
          (list :decision 'allow :reason "Readonly mode permits inspection tool")
        (list :decision 'deny
              :reason (format "Readonly mode denies mutating tool `%s'" tool)
              :rule-id "readonly-mode")))
     ;; Full-auto mode permits everything not blocked above.
     ((eq mode 'full-auto)
      (list :decision 'allow :reason "Full-auto mode permits tool execution"))
     ;; Self-operation always asks outside full-auto.
     ((string= tool "self_operate")
      (list :decision 'ask :reason "Self-operation requires explicit approval"))
     ;; Read-only tools are always allowed outside strict deny rules.
     ((member tool che-policy-readonly-tools)
      (list :decision 'allow :reason "Read-only inspection tool"))
     ;; Per-tool session approvals granted via interactive [Session]/[a] choice.
     ((and session
           (member tool (plist-get (che-session-runtime-meta session) :session-allow-tools)))
      (list :decision 'allow
            :reason (format "Session-approved tool `%s'" tool)
            :rule-id "session-allow-tool"))
     ;; Auto-workspace allows mutations strictly inside workspace and safe read bash.
     ((eq mode 'auto-workspace)
      (cond
       ((member tool '("write" "edit" "apply_patch"))
        (if (and paths workspace
                 (null (setq outside-hit
                             (cl-find-if-not
                              (lambda (p) (che-policy--inside-workspace-p p workspace))
                              paths))))
            (list :decision 'allow :reason "Workspace-scoped file mutation")
          (list :decision 'ask
                :reason (format "File path outside workspace requires approval: %s"
                                (or outside-hit path "<unspecified>")))))
       ((string= tool "bash")
        (if (che-policy--readonly-bash-p cmd)
            (list :decision 'allow :reason "Read-only shell inspection")
          (list :decision 'ask :reason "Shell execution requires confirmation")))
       (t (list :decision 'ask :reason (format "Tool `%s' requires confirmation" tool)))))
     ;; Default mode uses strict allowlist: everything non-readonly requires approval.
     (t
      (list :decision 'ask :reason (format "Default mode requires approval for `%s'" tool))))))

(defun che-policy-assess-tool (name session cwd rules)
  "Assess NAME for SESSION at CWD without fabricating arguments or approval.
If RULES or the operation need concrete inputs, report uncertainty."
  (let* ((mode (if session (che-session-approve-mode session) 'default))
         (conditional
          (cl-some (lambda (r)
                     (and (member (che-permission-rule-tool r) (list nil "*" name))
                          (not (member (che-permission-rule-pattern r) '(nil "*")))))
                   rules))
         (decision
          (unless (or conditional (equal name "apply_patch"))
            (plist-get (che-policy-evaluate
                        (list :tool name :mode mode :workspace cwd :session session
                              :rules rules))
                       :decision))))
    (cond
     ((eq decision 'deny) '(:decision deny :reason "Denied by current policy"))
     ((or (null decision)
          (member name '("read" "write" "edit" "bash" "emacs_apply_diff_review")))
      '(:decision unknown :reason "Requires concrete arguments at dispatch"))
     (t (list :decision decision)))))

(defun che-policy-authorize (req approve-fn done-fn)
  "Authorize REQ asynchronously via APPROVE-FN, calling DONE-FN.
Checks takeover-generation before and after interactive approval so stale
continuations are cleanly fenced."
  (let* ((eval-res (che-policy-evaluate req))
         (decision (plist-get eval-res :decision))
         (session (plist-get req :session))
         (expected-gen (plist-get req :generation)))
    (cond
     ((memq decision '(allow deny))
      (funcall done-fn eval-res))
     ((not (functionp approve-fn))
      (funcall done-fn
               (list :decision 'deny
                     :reason (format "%s (no interactive approval handler available)"
                                     (or (plist-get eval-res :reason)
                                         "Approval required"))
                     :rule-id (plist-get eval-res :rule-id))))
     (t
      (funcall approve-fn
               req
               (lambda (approved &optional custom-reason)
                 (if (and session (integerp expected-gen)
                          (not (= expected-gen
                                  (che-session-takeover-generation session))))
                     (funcall done-fn
                              (list :decision 'deny
                                    :reason "Session control taken over while waiting approval"
                                    :rule-id "takeover-fence"))
                   (funcall done-fn
                            (list :decision (if approved 'allow 'deny)
                                  :reason (or custom-reason
                                              (if approved
                                                  "Approved by operator"
                                                "Denied by operator"))
                                  :rule-id (plist-get eval-res :rule-id))))))))))

(defun che-policy-entry ()
  "Return the policy service declaration for the assembly loader."
  (list :name 'policy
        :purpose "Evaluate tool requests against rules and approval mode."
        :provides '(policy)
        :requires '()
        :activate
        (lambda (_fiber)
          (list
           (cons 'policy
                 (lambda (op &rest args)
                   (pcase op
                     ('evaluate (apply #'che-policy-evaluate args))
                     ('assess-tool (apply #'che-policy-assess-tool args))
                     ('authorize (apply #'che-policy-authorize args))
                     ('normalize-mode (apply #'che-policy-normalize-mode args))
                     (_ (error "Unknown policy op: %S" op)))))))))

(provide 'che-policy)
;;; che-policy.el ends here
