;;; che-base-cli.el --- Non-blocking CLI base and offline manual control -*- lexical-binding: t; -*-

;;; Commentary:
;; Implements `che run', `che tui', `che resume', `che sessions', `che logs',
;; `che self inspect|operate', `che config show', `che version', and `che help'
;; across both Emacs batch and Eliscript hosts.

;;; Code:

(require 'cl-lib)
(require 'che-host)
(require 'che-types)
(require 'che-kernel)
(require 'che-self-model)
(require 'che-config)
(require 'che-session)
(require 'che-telemetry)
(require 'che-markdown)
(require 'che-policy)
(require 'che-rules)
(require 'che-skills)
(require 'che-tools)
(require 'che-llm)
(require 'che-loop)
(require 'che-scheduler)
(require 'che-assembly-core)
(require 'che-base-tui)

(defun che-base-cli--raw-args ()
  "Extract normalized CLI arguments across Emacs and Eliscript hosts."
  (let ((args (if (boundp 'command-line-args-left)
                  command-line-args-left
                nil)))
    (when (and args (string= (car args) "--"))
      (setq args (cdr args)))
    args))

(defun che-base-cli-parse-args (args)
  "Parse CLI ARGS list into plist (:cmd CMD :positionals LIST :flags ALIST)."
  (let ((flags nil)
        (pos nil)
        (rest args))
    (while rest
      (let ((cur (pop rest)))
        (cond
         ((string= cur "--")
          (setq pos (append pos rest)
                rest nil))
        ((or (string= cur "-h") (string= cur "--help"))
         (push (cons "help" t) flags))
        ((or (string= cur "-V") (string= cur "--version"))
         (push (cons "version" t) flags))
        ((or (string= cur "-p") (string= cur "--prompt"))
         (when rest
           (push (cons "prompt" (pop rest)) flags)))
         ((string= cur "--json")
          (push (cons "json" t) flags))
         ((string= cur "--tui")
          (push (cons "tui" t) flags))
         ((string-prefix-p "--" cur)
          (let ((body (substring cur 2)))
            (if (string-match "\\`\\([^=]+\\)=\\(.*\\)\\'" body)
                (push (cons (match-string 1 body) (match-string 2 body)) flags)
              (if (and rest (not (string-prefix-p "-" (car rest))))
                  (push (cons body (pop rest)) flags)
                (push (cons body t) flags)))))
         (t
          (push cur pos)))))
    (setq pos (nreverse pos)
          flags (nreverse flags))
    (let* ((first (car pos))
           (cmd (cond
                 ((alist-get "help" flags nil nil #'string=) "help")
                 ((alist-get "version" flags nil nil #'string=) "version")
                 ((and first (member first '("run" "tui" "resume" "sessions" "logs"
                                             "doctor" "schedule" "bot" "self" "config"
                                             "version" "help")))
                  (setq pos (cdr pos))
                  first)
                 ((alist-get "prompt" flags nil nil #'string=) "run")
                 ((alist-get "tui" flags nil nil #'string=) "tui")
                 ((null first) "help")
                 (t "run"))))
      (list :cmd cmd :positionals pos :flags flags))))

(defun che-base-cli-format-summary-card (summary)
  "Render compact terminal telemetry footer card from alist SUMMARY."
  (let* ((steps (or (che-types-alist-get summary 'steps) 0))
         (elapsed (or (che-types-alist-get summary 'total_duration_ms) 0))
         (think-ms (or (che-types-alist-get summary 'thinking_ms) 0))
         (think-chars (or (che-types-alist-get summary 'thinking_chars) 0))
         (tools (or (che-types-alist-get summary 'tool_call_count) 0))
         (per-tool (let ((v (che-types-alist-get summary 'per_tool_stats)))
                     (if (vectorp v) (append v nil) v)))
         (kinds (mapcar (lambda (it) (che-types-alist-get it 'tool)) per-tool))
         (u (che-types-alist-get summary 'usage))
         (in-tok (or (che-types-alist-get u 'input) 0))
         (out-tok (or (che-types-alist-get u 'output) 0))
         (cr-tok (or (che-types-alist-get u 'cache_read) 0))
         (cpct (che-types-alist-get summary 'cache_hit_pct))
         (cache-str (if (integerp cpct) (format "%d%%" cpct) "n/a"))
         (files (let ((v (che-types-alist-get summary 'files_changed)))
                  (if (vectorp v) (append v nil) v)))
         (added (cl-loop for f in files sum (or (che-types-alist-get f 'added) 0)))
         (removed (cl-loop for f in files sum (or (che-types-alist-get f 'removed) 0)))
         (fpaths (mapcar (lambda (f) (che-types-alist-get f 'path)) files))
         (th-part (if (> think-ms 0)
                      (format " | think %.2fs (%dch)" (/ think-ms 1000.0) think-chars)
                    "")))
    (concat
     "\n----------------------------------------\n"
     (format "status=%s | steps=%d | elapsed=%.2fs%s | tools=%d (%d kinds%s)\n"
             (or (che-types-alist-get summary 'status) "unknown")
             steps
             (/ elapsed 1000.0)
             th-part
             tools
             (length kinds)
             (if kinds (concat ": " (string-join kinds ",")) ""))
     (format "tokens in=%d out=%d cache=%s (%d read) | file tools +%d -%d (%d files)"
             in-tok out-tok cache-str cr-tok added removed (length fpaths))
     (if (member "bash" kinds) " (shell changes excluded)" "")
     (when-let* ((report (che-telemetry-workspace-report summary 20))) (concat "\n" report))
     (when fpaths
       (concat "\nfiles: " (string-join (cl-subseq fpaths 0 (min 8 (length fpaths))) ", ")
               (when (> (length fpaths) 8) (format " ... %d more" (- (length fpaths) 8)))))
     "\n----------------------------------------\n")))

(defun che-base-cli--print-help ()
  "Print CLI usage help."
  (princ
   (concat
    "che - Dual-host AI Agent Engine\n\n"
    "Usage:\n"
    "  che run [prompt] [--prompt P] [--provider P] [--model M] [--mode MODE]\n"
    "                   [--base-url URL] [--api-key KEY] [--cwd DIR] [--profile P]\n"
    "                   [--reasoning-effort E] [--context-window N] [--max-steps N]\n"
    "                   [--output-format json] [--runtime femacs|emacs|eliscript]\n"
    "                   (reads piped stdin automatically when non-TTY)\n"
    "  che tui [--provider P] [--model M] [--base-url URL] [--api-key KEY]\n"
    "          [--profile P] [--cwd DIR] [--runtime femacs|emacs|eliscript]\n"
    "  che resume [session-id] [--profile P] [--cwd DIR] [-p PROMPT]\n"
    "  run / resume -p: --tools NAME,NAME limits this invocation to the named tools\n"
    "  che daemon start|status|stop [--profile P] [--root DIR] [--host H] [--port N]\n"
    "  che acp [--runtime femacs|emacs|eliscript]\n"
    "  che doctor [--profile P] [--json]\n"
    "  che sessions [--profile P]\n"
    "  che logs [--level L] [--category C] [--limit N] [--json]\n"
    "  che schedule list|add|preview|remove [--profile P] [--json]\n"
    "  che self inspect [--scope S] [--target T] [--limit N]\n"
    "  che self operate <action> [--target T] [--params JSON] [--reason R]\n"
    "  che config show [--profile P]\n"
    "  che version | -V | --version\n"
    "  che help | -h | --help\n")))

(defun che-base-cli--cmd-doctor (rt flags)
  "Print offline runtime diagnostics (zero secret values leaked)."
  (let* ((prof (plist-get rt :profile))
         (cfg (plist-get rt :config))
         (default-provider (che-types-alist-get cfg 'default_provider))
         (root (plist-get rt :root-dir))
         (pdir (che-config-profile-dir prof root))
         (host-ver (cond
                    ((and (eq (che-host-kind) 'eliscript) (boundp 'eliscript-version))
                     (format "%s" eliscript-version))
                    ((boundp 'emacs-version) (format "%s" emacs-version))
                    (t "unknown")))
         (tool-checks
          (mapcar (lambda (bin)
                    (cons (intern bin) (if (che-host-executable-find bin) t :false)))
                  '("rg" "fd" "sqlite3" "git" "stty")))
         (prov-checks
          (mapcar (lambda (pid)
                    (let* ((spec (che-llm-get-provider pid))
                           (key (che-config-resolve-api-key
                                 pid (when (equal pid default-provider)
                                       (che-types-alist-get cfg 'default_api_key))
                                 (plist-get spec :env-vars)
                                 (plist-get spec :auth-hosts))))
                      (cons (intern pid) (if (and (stringp key) (not (string-empty-p key))) t :false))))
                  (che-llm-list-providers)))
         (report `((host . ,(symbol-name (che-host-kind)))
                   (host_version . ,host-ver)
                   (profile . ,prof)
                   (profile_dir . ,pdir)
                   (profile_dir_exists . ,(if (file-directory-p pdir) t :false))
                   (tools . ,tool-checks)
                   (provider_credentials . ,prov-checks))))
    (if (alist-get "json" flags nil nil #'string=)
        (princ (concat (che-host-json-encode report) "\n"))
      (princ (format "che doctor (%s %s)\n" (che-host-kind) host-ver))
      (princ (format "profile: %s (%s, exists=%s)\n"
                     prof pdir (if (file-directory-p pdir) "yes" "no")))
      (princ (format "tools: %s\n"
                     (mapconcat (lambda (p) (format "%s=%s" (car p) (if (eq (cdr p) t) "ok" "missing")))
                                tool-checks " ")))
      (let ((ready (delq nil (mapcar (lambda (p) (when (eq (cdr p) t) (symbol-name (car p))))
                                     prov-checks))))
        (princ (format "credentials configured: %s\n"
                       (if ready (string-join ready ", ") "none")))))
    0))

(defun che-base-cli--cmd-logs (profile flags root-dir)
  "Handle `che logs' subcommand for PROFILE with FLAGS and ROOT-DIR."
  (let* ((filters (list :level (when-let* ((l (alist-get "level" flags nil nil #'string=)))
                                 (intern l))
                        :category (when-let* ((c (alist-get "category" flags nil nil #'string=)))
                                    (intern c))
                        :limit (if-let* ((lim (alist-get "limit" flags nil nil #'string=)))
                                   (string-to-number lim)
                                 50)))
         (entries (che-telemetry-query profile filters root-dir)))
    (if (alist-get "json" flags nil nil #'string=)
        (princ (concat (che-host-json-encode (vconcat entries)) "\n"))
      (if (null entries)
          (princ "No matching log entries.\n")
        (dolist (e entries)
          (princ (format "%s [%s/%s] %s\n"
                         (or (alist-get 'ts e) "")
                         (or (alist-get 'level e) "info")
                         (or (alist-get 'category e) "system")
                         (or (alist-get 'msg e) ""))))))))

(defun che-base-cli--cmd-schedule (rt positionals flags)
  "Handle `che schedule list|add|preview|remove' offline manual command."
  (let* ((sub (or (car positionals) "list"))
         (prof (plist-get rt :profile))
         (root (plist-get rt :root-dir))
         (kernel (plist-get rt :kernel))
         (formula-arg (or (alist-get "formula" flags nil nil #'string=)
                          (alist-get "expr" flags nil nil #'string=))))
    (pcase sub
      ("list"
       (let ((jobs (che-kernel-call kernel 'scheduler 'list)))
         (princ (concat (che-host-json-encode (vconcat jobs)) "\n"))
         0))
      ("add"
       (let* ((raw (alist-get "spec" flags nil nil #'string=))
              (spec (if raw (che-host-json-decode raw)
                      `((mode . ,(or (alist-get "mode" flags nil nil #'string=) "cron"))
                        (cron . ,(or (alist-get "cron" flags nil nil #'string=) "* * * * *"))
                        (formula . ,formula-arg)
                        (calendar . ,(or (alist-get "calendar" flags nil nil #'string=) "default"))
                        (prompt . ,(or (alist-get "prompt" flags nil nil #'string=) "")))))
              (job (che-kernel-call kernel 'scheduler 'add spec)))
         (princ (concat (che-host-json-encode job) "\n"))
         0))
      ("preview"
       (let* ((raw (alist-get "spec" flags nil nil #'string=))
              (spec (if raw (che-host-json-decode raw)
                      `((mode . ,(or (alist-get "mode" flags nil nil #'string=)
                                     (if formula-arg "formula" "cron")))
                        (cron . ,(or (alist-get "cron" flags nil nil #'string=) "* * * * *"))
                        (formula . ,formula-arg)
                        (calendar . ,(or (alist-get "calendar" flags nil nil #'string=) "default"))
                        (bysetpos . ,(when-let* ((bp (alist-get "bysetpos" flags nil nil #'string=)))
                                       (string-to-number bp)))
                        (roll . ,(alist-get "roll" flags nil nil #'string=)))))
              (from-ts (alist-get "from" flags nil nil #'string=))
              (cnt (if-let* ((c (alist-get "count" flags nil nil #'string=)))
                       (string-to-number c)
                     5))
              (slots (che-scheduler-preview prof spec from-ts cnt root)))
         (princ (concat (che-host-json-encode (vconcat slots)) "\n"))
         0))
      ("remove"
       (let* ((id (or (cadr positionals) (alist-get "id" flags nil nil #'string=) ""))
              (res (che-kernel-call kernel 'scheduler 'remove id)))
         (princ (concat (che-host-json-encode res) "\n"))
         0))
      (_
       (princ "Usage: che schedule list|add|preview|remove\n")
       1))))

(defun che-base-cli--cmd-self (rt positionals flags)
  "Handle `che self inspect|operate' offline manual override commands."
  (let* ((sub (car positionals))
         (rest (cdr positionals))
         (kernel (plist-get rt :kernel))
         (reg (plist-get rt :self-registry)))
    (cond
     ((string= sub "inspect")
      (let* ((scope (if-let* ((s (or (alist-get "scope" flags nil nil #'string=) (car rest))))
                        (intern s)
                      'assembly))
             (target (alist-get "target" flags nil nil #'string=))
             (limit (if-let* ((l (alist-get "limit" flags nil nil #'string=)))
                        (string-to-number l)
                      50))
             (res (che-self-inspect kernel reg scope
                                    (list :target target :limit limit))))
        (princ (concat (che-host-json-encode res) "\n"))
        0))
     ((string= sub "operate")
      (let* ((action (or (car rest)
                         (alist-get "action" flags nil nil #'string=)
                         ""))
             (target (alist-get "target" flags nil nil #'string=))
             (raw-params (alist-get "params" flags nil nil #'string=))
             (params (when (and (stringp raw-params) (not (string-empty-p raw-params)))
                       (che-host-json-decode raw-params)))
             (reason (or (alist-get "reason" flags nil nil #'string=)
                         "CLI manual self_operate"))
             (sess-id (alist-get "session" flags nil nil #'string=))
             (sess (when sess-id
                     (che-session-open
                      (expand-file-name
                       sess-id
                       (che-config-profile-subdir (plist-get rt :profile)
                                                  "sessions"
                                                  (plist-get rt :root-dir)))
                      (plist-get rt :root-dir))))
             (res (che-self-operate
                   kernel reg
                   (list :name action
                         :target target
                         :params params
                         :reason reason
                         :actor (list :kind 'human :id "cli" :generation 0)
                         :session sess)))
             (out `((ok . ,(if (plist-get res :ok) t :false))
                    (result_state . ,(symbol-name (or (plist-get res :result-state) 'unknown)))
                    (output . ,(or (plist-get res :output) :null))
                    (error . ,(or (plist-get res :error) :null)))))
        (princ (concat (che-host-json-encode out) "\n"))
        (if (plist-get res :ok) 0 1)))
     (t
      (princ "Usage: che self inspect [--scope S] | che self operate <action>\n")
      1))))

(defun che-base-cli--cmd-run (rt positionals flags)
  "Execute one headless asynchronous `che run' turn."
  (let* ((base-prompt (or (alist-get "prompt" flags nil nil #'string=)
                          (string-join positionals " ")))
         (stdin-file (getenv "CHE_STDIN_DATA_FILE"))
         (stdin-text (when (and (stringp stdin-file)
                                (not (string-empty-p stdin-file))
                                (file-regular-p stdin-file))
                       (string-trim-right
                        (condition-case nil
                            (che-host-read-file stdin-file (* 256 1024))
                          (error "")))))
         (prompt (cond
                  ((and (stringp stdin-text) (not (string-empty-p stdin-text))
                        (not (string-empty-p (string-trim base-prompt))))
                   (concat base-prompt "\n\n" stdin-text))
                  ((and (stringp stdin-text) (not (string-empty-p stdin-text)))
                   stdin-text)
                  (t base-prompt)))
         (cfg (plist-get rt :config))
         (profile (plist-get rt :profile))
         (cwd (plist-get rt :cwd))
         (root-dir (plist-get rt :root-dir))
         (sess-id (alist-get "session" flags nil nil #'string=))
         (sdir (when sess-id
                 (expand-file-name
                  sess-id (che-config-profile-subdir profile "sessions" root-dir))))
         (existing-sess (when (and sdir (file-directory-p sdir))
                          (che-session-open sdir root-dir)))
         (provider (or (alist-get "provider" flags nil nil #'string=)
                       (and existing-sess (che-session-provider existing-sess))
                       (alist-get 'default_provider cfg)
                       "openai"))
         (model (or (alist-get "model" flags nil nil #'string=)
                    (and existing-sess (che-session-model existing-sess))
                    (alist-get 'default_model cfg)))
         (mode (che-policy-normalize-mode
                (or (alist-get "mode" flags nil nil #'string=)
                    (alist-get "approve" flags nil nil #'string=)
                    (and existing-sess (che-session-approve-mode existing-sess))
                    (alist-get 'approve_mode cfg)
                    'auto-workspace)))
         (fmt (alist-get "output-format" flags nil nil #'string=))
         (json-out (or (alist-get "json" flags nil nil #'string=)
                       (equal fmt "json")))
         (max-steps (if-let* ((ms (alist-get "max-steps" flags nil nil #'string=)))
                        (string-to-number ms)
                      32))
         (reasoning-effort (alist-get "reasoning-effort" flags nil nil #'string=))
         (context-window (when-let* ((cw (alist-get "context-window" flags nil nil #'string=)))
                           (string-to-number cw)))
         (base-url (or (alist-get "base-url" flags nil nil #'string=)
                       (che-types-alist-get cfg 'default_base_url)))
         (api-key (or (alist-get "api-key" flags nil nil #'string=)
                      (che-types-alist-get cfg 'default_api_key)))
         (session (or existing-sess
                      (che-session-create :id sess-id :profile profile :cwd cwd
                                          :provider (if (symbolp provider) provider (intern provider))
                                          :model model
                                          :approve-mode mode :root root-dir)))
         (selection (alist-get "tools" flags nil nil #'string=))
         (selected (when selection
                     (condition-case err
                         (let ((registry (if-let* ((kernel (plist-get rt :kernel)))
                                             (che-kernel-call kernel 'tools 'registry)
                                           (che-tools-default-registry))))
                           (unless (stringp selection) (error "Expected --tools NAME,NAME"))
                           (che-loop-select-tools registry session
                                                  (split-string selection "," t "[ \t]+")))
                       (error (error-message-string err)))))
         (rules (che-rules-load cwd profile nil root-dir))
         (skills (che-skills-discover cwd profile nil root-dir))
         (done nil)
         (final-res nil))
    (cond
     ((stringp selected) (princ (format "Error: %s\n" selected)) 2)
     ((string-empty-p (string-trim prompt)) (princ "Error: missing prompt.\n") 2)
     (t
      (setf (che-session-approve-mode session) mode
            (che-session-cwd session) cwd)
      (che-loop-run
       (list :kernel (plist-get rt :kernel)
             :self-registry (plist-get rt :self-registry)
             :session session
             :selected-tools selected
             :prompt prompt
             :provider provider
             :model model
             :profile profile
             :cwd cwd
             :rules rules
             :skills skills
             :max-steps max-steps
             :reasoning-effort reasoning-effort
             :context-window context-window
             :base-url base-url
             :api-key api-key
             :on-event (lambda (ev)
                         (unless json-out
                           (pcase (plist-get ev :type)
                             ('text_delta (princ (plist-get ev :text)))
                             ('stream_retry
                              (princ (format "\n[retry %d] reconnecting in %.1fs\n"
                                             (plist-get ev :attempt) (plist-get ev :delay))))
                             ('tool_start
                              (let* ((nm (plist-get ev :name))
                                     (a (plist-get ev :arguments))
                                     (detail (or (che-types-alist-get a 'path)
                                                 (che-types-alist-get a 'command)
                                                 (che-types-alist-get a 'pattern)
                                                 (che-types-alist-get a 'query)
                                                 (che-types-alist-get a 'url))))
                                (princ (if (and (stringp detail) (not (string-empty-p detail)))
                                           (format "\n[tool:%s] %s\n"
                                                   nm
                                                   (if (> (length detail) 72)
                                                       (concat (substring detail 0 69) "...")
                                                     detail))
                                         (format "\n[tool:%s]\n" nm))))))))
             :on-done (lambda (res)
                        (setq final-res res
                              done t))))
      (while (not done)
        (che-host-drain-events 0.05))
      (let* ((status (plist-get final-res :status))
             (summary (plist-get final-res :summary))
             (answer (or (plist-get final-res :answer) ""))
             (err (plist-get final-res :error)))
        (if json-out
            (princ (concat
                    (che-host-json-encode
                     (list (cons 'status (symbol-name status))
                           (cons 'session_id (che-session-id session))
                           (cons 'answer answer)
                           (cons 'steps (and summary (che-types-alist-get summary 'steps)))
                           (cons 'elapsed_ms (and summary (che-types-alist-get summary 'total_duration_ms)))
                           (cons 'summary summary)
                           (cons 'error (or err :null))))
                    "\n"))
          (when (and err (not (string-empty-p err)))
            (princ (format "\n[error] %s\n" err)))
          (when summary
            (princ (che-base-cli-format-summary-card summary))))
        (unless (or json-out (eq status 'done))
          (princ (format "Session %s retained. Resume with che resume %s%s -p PROMPT\n"
                         (che-session-id session) (che-session-id session)
                         (if selected (concat " --tools " (string-join (che-tools-names selected) ",")) ""))))
        (if (eq status 'done) 0 1))))))

(defun che-base-cli--enrich-tui-runtime (rt flags)
  "Return RT plist enriched with CLI FLAGS for TUI sessions."
  (let ((out (copy-sequence rt)))
    (when-let* ((v (alist-get "provider" flags nil nil #'string=)))
      (setq out (plist-put out :provider v)))
    (when-let* ((v (alist-get "model" flags nil nil #'string=)))
      (setq out (plist-put out :model v)))
    (when-let* ((v (alist-get "base-url" flags nil nil #'string=)))
      (setq out (plist-put out :base-url v)))
    (when-let* ((v (alist-get "api-key" flags nil nil #'string=)))
      (setq out (plist-put out :api-key v)))
    (when-let* ((v (or (alist-get "mode" flags nil nil #'string=)
                       (alist-get "approve" flags nil nil #'string=))))
      (setq out (plist-put out :mode v)))
    (when-let* ((v (alist-get "reasoning-effort" flags nil nil #'string=)))
      (setq out (plist-put out :reasoning-effort v)))
    (when-let* ((v (alist-get "context-window" flags nil nil #'string=)))
      (setq out (plist-put out :context-window (string-to-number v))))
    out))

(defun che-base-cli-main (&optional args runtime)
  "Execute CLI dispatch for ARGS using optional pre-built RUNTIME."
  (let* ((parsed (che-base-cli-parse-args (or args (che-base-cli--raw-args))))
         (cmd (plist-get parsed :cmd))
         (pos (plist-get parsed :positionals))
         (flags (plist-get parsed :flags))
         (profile (or (alist-get "profile" flags nil nil #'string=) "default"))
         (root-dir (alist-get "root" flags nil nil #'string=))
         (target (when (equal cmd "resume")
                   (if-let* ((sid (car pos)))
                       (let ((dir (expand-file-name sid (che-config-profile-subdir profile "sessions" root-dir))))
                         (when (file-directory-p dir) (che-session-open dir root-dir)))
                     (che-session-latest profile root-dir))))
         (cwd (expand-file-name (or (alist-get "cwd" flags nil nil #'string=)
                                    (and target (che-session-cwd target))
                                    default-directory)))
         (rt (if runtime
                 (if target (plist-put (copy-sequence runtime) :cwd cwd) runtime)
               (che-assembly-core-create
                (list :profile profile :cwd cwd :root-dir root-dir)))))
    (unwind-protect
        (pcase cmd
          ((guard (and (alist-get "tools" flags nil nil #'string=)
                       (not (or (equal cmd "run")
                                (and (equal cmd "resume") (alist-get "prompt" flags nil nil #'string=))))))
           (princ "--tools requires run or resume with a prompt.\n")
           2)
          ("version"
           (princ (format "che 0.1.0 (%s)\n" (che-host-kind)))
           0)
          ("help"
           (che-base-cli--print-help)
           0)
          ("doctor"
           (che-base-cli--cmd-doctor rt flags))
          ("config"
           ;; Only display non-secret fields. Endpoints, MCP arguments and
           ;; environment variables can also contain credentials.
           (let ((cfg (plist-get rt :config)))
             (princ (concat (che-host-json-encode
                             (mapcar (lambda (key) (cons key (che-types-alist-get cfg key)))
                                     '(profile profile_dir default_provider default_model approve_mode)))
                            "\n")))
           0)
          ("sessions"
           (let ((sessions (che-session-list profile root-dir)))
             (dolist (s sessions)
               (princ (format "%s  %s  %s\n"
                              (alist-get 'session_id s)
                              (or (alist-get 'updated_at s) "")
                              (let ((tl (alist-get 'title s)))
                                (if (eq tl :null) "" (or tl ""))))))
             0))
          ("logs"
           (che-base-cli--cmd-logs profile flags root-dir)
           0)
          ("schedule"
           (che-base-cli--cmd-schedule rt pos flags))
          ("bot"
           (princ (concat (che-host-json-encode
                           `((profile . ,profile)
                             (jobs . ,(length (che-scheduler-list profile root-dir)))))
                          "\n"))
           0)
          ("self"
           (or (che-base-cli--cmd-self rt pos flags) 0))
          ("tui"
           (let ((tui-rt (che-base-cli--enrich-tui-runtime rt flags)))
             (che-base-tui-start tui-rt))
           0)
          ("run"
           (che-base-cli--cmd-run rt pos flags))
          ("resume"
           (let ((followup-prompt (alist-get "prompt" flags nil nil #'string=)))
             (cond
              ((null target)
               (princ "No session found to resume.\n")
               1)
              ((not (file-directory-p cwd))
               (princ "Session directory missing. Specify the new workspace with --cwd.\n")
               1)
              (followup-prompt
               (che-base-cli--cmd-run
                rt nil
                (cons (cons "session" (che-session-id target)) flags)))
              ((che-host-stdin-tty-p)
               (che-base-tui-start
                (append (list :resume-session target)
                        (che-base-cli--enrich-tui-runtime rt flags)))
               0)
              (t
               (princ (format "Resumed session %s (%d entries)\n"
                              (che-session-id target)
                              (length (che-session-entries target))))
               0))))
          (_
           (che-base-cli--print-help)
           2))
      (unless runtime
        (when-let* ((disp (plist-get rt :dispose)))
          (funcall disp))))))

(provide 'che-base-cli)
;;; che-base-cli.el ends here
