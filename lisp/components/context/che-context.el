;;; che-context.el --- Frozen-prefix prompt assembly and history search -*- lexical-binding: t; -*-

;;; Commentary:
;; Builds provider-ready message lists with a deterministic, SHA-256 cached
;; frozen system prefix (`rules' + metadata-only `skills' + tool schemas) and
;; an ephemeral `<runtime_context>' tail.  Strictly excludes telemetry and
;; `run_summary' entries from LLM prompts.

;;; Code:

(require 'cl-lib)
(require 'che-host)
(require 'che-types)
(require 'che-session)
(require 'che-rules)
(require 'che-skills)
(require 'che-memory)
(require 'che-kernel)
(require 'che-context-compact)

(defconst che-context-excluded-entry-types
  '(run_summary telemetry mode_change todos header meta label action_trace)
  "Session entry types excluded from model context reconstruction.")

(defun che-context--base-instructions ()
  "Return static core operating instructions for the agent."
  (concat
   "You are `che', an autonomous engineering and personal assistant agent.\n"
   "Working discipline:\n"
   "- Each shell command starts in the workspace cwd. Stay there unless explicitly asked to work elsewhere. Use relative paths.\n"
   "- For literal changes across files, start with one replace_preview covering all requested rules. It searches tracked files and returns per-rule counts, filenames and planned moves.\n"
   "- Use one edits array of {old_string, new_string} pairs for all case-sensitive rules (longest wins), rename_files=true for basenames. Include explicitly preserved literals as identity pairs in that same preview. If counts and paths agree with the request, use apply_patch with preview_id immediately. Investigate anomalies only. Read-back reports residual literals on changed files. Check the diff and search only for gaps in coverage.\n"
   "- For other edits, read the relevant code and make minimal changes via `edit' or `apply_patch'.\n"
   "- Prefer parallel read-only tool calls when gathering context across independent files.\n"
   "- For disjoint changes to one file, use edit with edits against the same original. Preview complex patches with dry_run. On a stale file, read it again and preserve concurrent work.\n"
   "- Prefer grep files_only=true for broad searches. Combine related patterns, avoid per-file scans, and read only needed ranges.\n"
   "- After the final edit check the diff, including new files. Use git_check for whitespace and conflict markers. It does not run tests. State any remaining verification gaps.\n"
   "- Run focused tests after the last edit when permitted. Check actual exit status. Do not infer success from starting a job.\n"
   "- Never claim completion, invent paths/symbols, or fabricate test output you did not observe.\n"
   "- Handle tool errors by inspecting the exact failure, adjusting your approach, and retrying cleanly.\n"
   "- For specialized workflows, call `skill_load' before acting.\n"
   "- Never fabricate credentials, secrets, or external state."))

(defun che-context-build-prefix (&optional opts)
  "Build frozen system prompt and SHA-256 hash from OPTS plist.
OPTS: :rules :skills :tools :custom-system :profile-instructions
:memory-snapshot.  Returns plist (:system STRING :sha256 STRING)."
  (let* ((parts nil)
         (custom (plist-get opts :custom-system))
         (prof-inst (plist-get opts :profile-instructions))
         (rules (plist-get opts :rules))
         (skills (plist-get opts :skills))
         (tools (plist-get opts :tools))
         (mem-snap (plist-get opts :memory-snapshot)))
    (push (che-context--base-instructions) parts)
    (when (and (stringp custom) (not (string-empty-p custom)))
      (push custom parts))
    (when (and (stringp prof-inst) (not (string-empty-p prof-inst)))
      (push (format "## Profile Instructions\n%s" prof-inst) parts))
    (when (and (stringp mem-snap) (not (string-empty-p mem-snap)))
      (push (format "## Epoch Memory Snapshot\n%s" mem-snap) parts))
    (let ((rules-txt (che-rules-format rules)))
      (unless (string-empty-p rules-txt)
        (push (format "## Project & Profile Rules\n%s" rules-txt) parts)))
    (let ((skills-idx (che-skills-format-index skills)))
      (unless (string-empty-p skills-idx)
        (push (format "## Available Skills (load on demand with `skill_load')\n%s"
                      skills-idx)
              parts)))
    ;; Descriptions and parameters are already included in the provider schema.
    (when tools
      (push (concat "Available tools: "
                    (string-join (sort (mapcar #'che-tool-name tools) #'string<) ", "))
            parts))
    (let ((sys (mapconcat #'identity (nreverse parts) "\n\n")))
      (list :system sys :sha256 (che-host-sha256 sys)))))

(defun che-context-format-runtime-tail (opts)
  "Build dynamic `<runtime_context>' block for trailing user turn.
Uses date-only `session_date' (YYYY-MM-DD) to keep prompt-cache prefixes stable."
  (let* ((cwd (or (plist-get opts :cwd) default-directory))
         (profile (or (plist-get opts :profile) "default"))
         (mode (or (plist-get opts :mode) 'default))
         (branch (plist-get opts :git-branch))
         (raw-now (or (plist-get opts :session-date)
                      (plist-get opts :now)
                      (che-host-iso8601)))
         (date-str (if (and (stringp raw-now) (>= (length raw-now) 10))
                       (substring raw-now 0 10)
                     raw-now)))
    (format "<runtime_context>\nprofile: %s\ncwd: %s\nmode: %s\nsession_date: %s%s\n</runtime_context>"
            profile cwd mode date-str
            (if (and (stringp branch) (not (string-empty-p branch)))
                (format "\ngit_branch: %s" branch)
              ""))))

(defun che-context--decode-tool-calls (raw)
  "Decode persisted tool-calls vector/list RAW into `che-tool-call' structs."
  (when raw
    (let ((seq (if (vectorp raw) (append raw nil) raw)))
      (mapcar
       (lambda (item)
         (cond
          ((che-tool-call-p item) item)
          ((listp item)
           (let ((args (che-types-alist-get item 'arguments)))
             (che-tool-call-create
              :id (or (che-types-alist-get item 'id) "")
              :name (or (che-types-alist-get item 'name) "")
              :arguments args
              :raw-arguments (or (che-types-alist-get item 'raw_arguments)
                                 (if (stringp args) args
                                   (che-host-json-encode (or args (che-host-empty-object))))))))
          (t nil)))
       seq))))

(defun che-context--decode-parts (raw)
  "Decode persisted multimodal parts list RAW into `che-content-part' structs."
  (when raw
    (let ((seq (if (vectorp raw) (append raw nil) raw)))
      (delq nil
            (mapcar
             (lambda (p)
               (cond
                ((che-content-part-p p) p)
                ((listp p)
                 (let ((tp (che-types-alist-get p 'type)))
                   (che-content-part-create
                    :type (if (stringp tp) (intern tp) tp)
                    :text (che-types-alist-get p 'text)
                    :mime (che-types-alist-get p 'mime)
                    :path (che-types-alist-get p 'path)
                    :data (che-types-alist-get p 'data)
                    :signature (che-types-alist-get p 'signature))))
                (t nil)))
             seq)))))

(defun che-context--prepare-tools (messages)
  "Keep tool protocol intact across interruptions and limit old text in MESSAGES.
Work only on newly assembled messages. The session log remains unchanged."
  (let (ordered pending)
    (cl-labels
        ((close-group ()
           (dolist (id pending)
             (push (list '(role . "tool") (cons 'tool-call-id id)
                         '(content . "Interrupted before a result was recorded. Outcome unknown. Inspect state before repeating any action."))
                   ordered))
           (setq pending nil)))
      (dolist (msg messages)
        (if (equal (che-types-alist-get msg 'role) "tool")
            (setq pending (delete (che-types-alist-get msg 'tool-call-id) pending))
          (close-group)
          (setq pending (mapcar #'che-tool-call-id (che-types-alist-get msg 'tool-calls))))
        (push msg ordered))
      (close-group))
    ;; Never rewrite a previous request when another tool result arrives.
    ;; Individual results are bounded at dispatch. Compaction starts a new prefix.
    (setq ordered (nreverse ordered))
    (let ((seen (make-hash-table :test 'equal)))
      (dolist (msg ordered)
        (let* ((cell (assq 'content msg))
               (text (cdr cell))
               (id (che-types-alist-get msg 'tool-call-id)))
          (when (and id (stringp text) (> (length text) 640))
            (if-let* ((first (gethash text seen)))
                (setcdr cell (format "[Identical output repeated from %s. Reuse that result.]" first))
              (puthash text id seen))))))
    ordered))

(defun che-context-assemble-messages (session opts)
  "Assemble ordered LLM message list for SESSION active branch with OPTS.
Resolves latest compaction via `first_kept_id' with zero entry duplication."
  (let* ((prefix (che-context-build-prefix opts))
         (branch (if session (che-session-entries session) nil))
         (msgs (list (list (cons 'role "system")
                           (cons 'content (plist-get prefix :system)))))
         (inspections 0)
         (entries (che-context-compact--active-slice branch)))
    (dolist (e entries)
      (let ((tp (che-session-entry-type e))
            (pl (che-session-entry-payload e)))
        (unless (memq tp che-context-excluded-entry-types)
          (pcase tp
            ('compaction
             (push (list (cons 'role "user")
                         (cons 'content
                               (format "[Conversation Summary]\n%s"
                                       (or (che-types-alist-get pl 'summary) ""))))
                   msgs))
            ('user
             (setq inspections 0)
             (let ((parts (che-context--decode-parts (che-types-alist-get pl 'parts))))
               (push (list (cons 'role "user")
                           (cons 'content (or parts
                                              (che-types-alist-get pl 'text)
                                              (che-types-alist-get pl 'content)
                                              "")))
                     msgs)))
            ('assistant
             (let ((m (list (cons 'role "assistant")
                            (cons 'content (or (che-types-alist-get pl 'text)
                                               (che-types-alist-get pl 'content)
                                               "")))))
               (when-let* ((th (che-types-alist-get pl 'thinking)))
                 (unless (string-empty-p th)
                   (push (cons 'thinking th) m)))
               (when-let* ((sig (che-types-alist-get pl 'thinking_signature)))
                 (unless (string-empty-p sig)
                   (push (cons 'thinking-signature sig) m)))
               (when-let* ((tcs (che-context--decode-tool-calls
                                 (che-types-alist-get pl 'tool_calls))))
                 (push (cons 'tool-calls tcs) m))
               (push m msgs)))
            ('tool_result
             (let* ((parts (che-context--decode-parts (che-types-alist-get pl 'parts)))
                    (text (or (che-types-alist-get pl 'content) "")))
               (setq inspections
                     (if (member (che-types-alist-get pl 'name) '("read" "glob" "grep" "replace_preview"))
                         (1+ inspections) 0))
               (when (and (not parts) (memq inspections '(8 24 48)))
                 (setq text
                       (concat text
                               (format "\n[Agent reminder: %d consecutive inspections. Use the evidence already collected. If sufficient, proceed with the authorized change or answer. Otherwise target only the remaining uncertainty.]"
                                       inspections))))
               (push (list (cons 'role "tool")
                           (cons 'tool-call-id (or (che-types-alist-get pl 'call_id) ""))
                           (cons 'content (or parts text)))
                     msgs)))))))
    ;; Anchor runtime context once, including when another user turn is appended.
    (setq msgs (nreverse msgs))
    (when-let* ((user (cl-find-if (lambda (msg) (equal "user" (che-types-alist-get msg 'role))) msgs))
                (cell (assq 'content user)))
      (let* ((start (and branch (che-session-entry-ts (car branch))))
             (runtime (if (or (plist-get opts :session-date) (plist-get opts :now)
                              (not (stringp start)))
                          opts (cons :session-date (cons start opts))))
             (tail (concat (che-context-format-runtime-tail runtime) "\n\n"))
             (orig (cdr cell)))
        (setcdr cell (if (listp orig)
                         (cons (che-content-part-create :type 'text :text tail) orig)
                       (concat tail orig)))))
    (che-context--prepare-tools msgs)))

(defun che-context-history-search (session query &optional limit)
  "Search SESSION entries matching substring QUERY up to LIMIT."
  (let* ((q (downcase (or query "")))
         (cap (max 1 (or limit 20)))
         (entries (if session (che-session-entries session) nil))
         (hits nil))
    (dolist (e (reverse entries))
      (when (< (length hits) cap)
        (let* ((tp (che-session-entry-type e))
               (pl (che-session-entry-payload e))
               (txt (format "%s %s" tp (che-host-json-encode (or pl (che-host-empty-object))))))
          (unless (memq tp che-context-excluded-entry-types)
            (when-let* ((pos (if (string-empty-p q) 0 (string-search q (downcase txt)))))
              (push (list (cons 'id (che-session-entry-id e))
                          (cons 'type (symbol-name tp))
                          (cons 'timestamp (che-session-entry-ts e))
                          (cons 'snippet (if (> (length txt) 320)
                                             (let ((start (max 0 (- pos 96))))
                                               (concat (if (> start 0) "..." "")
                                                       (substring txt start (min (length txt) (+ start 320)))
                                                       (if (< (+ start 320) (length txt)) "..." "")))
                                           txt)))
                    hits))))))
    (nreverse hits)))

(defun che-context-maybe-compact (session opts done-fn)
  "Compact SESSION when estimated usage hits 80%, then invoke DONE-FN."
  (let ((win (plist-get opts :context-window))
        (latest-in (plist-get opts :latest-input-tokens)))
    (if (and session (che-context-compact-needed-p session win latest-in))
        (che-context-compact-run session opts done-fn)
      (funcall done-fn (list :compacted nil)))))

(defun che-context-register (ctx)
  "Register context assembler service on kernel context CTX."
  (che-kernel-register
   ctx
   (list :name 'context
         :provides '(context)
         :requires '(session rules skills)
         :activate
         (lambda (_fiber)
           (list
            (cons 'context
                  (lambda (op &rest args)
                    (pcase op
                      ('build-prefix (apply #'che-context-build-prefix args))
                      ('assemble (apply #'che-context-assemble-messages args))
                      ('history-search (apply #'che-context-history-search args))
                      (_ (error "Unknown context op: %S" op))))))))))

(provide 'che-context)
;;; che-context.el ends here
