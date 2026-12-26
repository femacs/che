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

(defun che-context--base-instructions (names)
  "Describe only workflows available with tool NAMES."
  (string-join
   (delq nil
         (list
          "You are che, an engineering and personal assistant. Use only supplied tools. Work relative to cwd unless directed otherwise."
          "Inspect relevant evidence, preserve concurrent work, and make minimal changes. On failure diagnose before retrying. Never invent results, credentials or external state."
          (when (member "grep" names)
            "Combine searches, use grep files_only=true for broad queries and read narrow ranges.")
          (when (member "read" names)
            "Batch independent reads. Re-read stale files before editing.")
          (when (and (member "replace_preview" names) (member "apply_patch" names))
            "For cross-file literal changes start with one replace_preview. Include all case-sensitive {old_string,new_string} edits (identity pairs for preserved literals, longest wins), rename_files=true for basenames. Check counts and paths, then apply_patch with preview_id immediately if correct. Inspect residuals and gaps in tracked coverage.")
          (when (member "edit" names)
            "Batch disjoint edit operations against one original with edits.")
          (when (member "apply_patch" names)
            "Use dry_run for complex patches.")
          (when (cl-intersection names '("edit" "write" "apply_patch" "bash") :test #'equal)
            "Check the final diff including new files. Run focused tests when permitted, verify exit status and disclose verification gaps.")
          (when (member "git_check" names)
            "git_check checks whitespace and conflict markers only.")
          (when (member "self_inspect" names)
            "Use self_inspect for live capabilities and constraints.")))
   "\n"))

(defun che-context-build-prefix (&optional opts)
  "Build frozen system prompt and SHA-256 hash from OPTS plist.
OPTS: :rules :skills :tools :custom-system :profile-instructions
:memory-snapshot.  Returns plist (:system STRING :sha256 STRING)."
  (let* ((parts nil)
         (custom (plist-get opts :custom-system))
         (prof-inst (plist-get opts :profile-instructions))
         (rules (plist-get opts :rules))
         (names (mapcar #'che-tool-name (plist-get opts :tools)))
         (skills (and (member "skill_load" names) (plist-get opts :skills)))
         (mem-snap (plist-get opts :memory-snapshot)))
    (push (che-context--base-instructions names) parts)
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
    (let ((sys (mapconcat #'identity (nreverse parts) "\n\n")))
      (list :system sys :sha256 (che-host-sha256 sys)
            :rule-count (length rules) :skill-count (length skills)
            :bytes (string-bytes sys)))))

(defun che-context-prefix-cost (prefix tools)
  "Estimate fixed PREFIX and TOOLS overhead once per capability set."
  (let ((cost (che-context-compact--string-tokens (plist-get prefix :system))))
    (dolist (tool tools cost)
      (cl-incf cost (+ 12 (che-context-compact--string-tokens
                           (concat (che-tool-name tool) (che-tool-description tool)
                                   (che-host-json-encode (che-tool-parameters-schema tool)))))))))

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
  (let* ((prefix (or (plist-get opts :prefix) (che-context-build-prefix opts)))
         (branch (if session (che-session-entries session) nil))
         (msgs (list (list (cons 'role "system")
                           (cons 'content (plist-get prefix :system)))))
         (inspections 0)
         (entries (che-context-compact--window session)))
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

(defun che-context--search-text (entry)
  "Project ENTRY to searchable text, omitting media, reasoning and usage."
  (let* ((type (che-session-entry-type entry))
         (pl (che-session-entry-payload entry))
         (calls (and (eq type 'assistant) (che-types-alist-get pl 'tool_calls))))
    (unless (memq type che-context-excluded-entry-types)
      (concat (symbol-name type) " "
              (pcase type
                ('compaction (che-types-alist-get pl 'summary))
                ('tool_result (concat (che-types-alist-get pl 'name) " "
                                      (che-context-compact--visible-text pl)))
                (_ (che-context-compact--visible-text pl)))
              (when calls (concat " " (che-host-json-encode (vconcat calls))))))))

(defun che-context-history-search (session query &optional limit)
  "Search the current branch of SESSION newest first, stopping at LIMIT hits."
  (let ((q (downcase (or query "")))
        (left (min 50 (max 1 (or limit 20))))
        (id (and session (che-session-head-id session)))
        (remaining (and session (che-session-entry-count session)))
        hits)
    (while (and id (> remaining 0) (> left 0))
      (cl-decf remaining)
      (let ((e (gethash id (che-session-all-entries session))))
        (setq id (and e (che-session-entry-parent-id e)))
        (when-let* ((txt (and e (che-context--search-text e)))
                    (pos (if (string-empty-p q) 0 (string-search q (downcase txt)))))
          (let* ((start (max 0 (min (- pos 96) (- (length txt) 320))))
                 (end (min (length txt) (+ start 320))))
            (push `((id . ,(che-session-entry-id e))
                    (type . ,(symbol-name (che-session-entry-type e)))
                    (timestamp . ,(che-session-entry-ts e))
                    (snippet . ,(concat (when (> start 0) "...")
                                        (substring txt start end)
                                        (when (< end (length txt)) "..."))))
                  hits)
            (cl-decf left)))))
    (nreverse hits)))

(defun che-context-maybe-compact (session opts done-fn)
  "Compact SESSION when estimated usage hits 80%, then invoke DONE-FN."
  (let ((win (plist-get opts :context-window))
        (latest-in (plist-get opts :latest-input-tokens)))
    (if (and session (che-context-compact-needed-p session win latest-in (plist-get opts :overhead)))
        (che-context-compact-run session opts done-fn)
      (funcall done-fn (list :compacted nil))
      nil)))

(defun che-context-entry ()
  "Return the context service declaration for the assembly loader."
  (list :name 'context
        :purpose "Assemble instructions and history within the context budget."
        :provides '(context)
        :requires '(session rules skills)
        :activate
        (lambda (_fiber)
          (list
           (cons 'context
                 (lambda (op &rest args)
                   (pcase op
                     ('build-prefix (apply #'che-context-build-prefix args))
                     ('compact (apply #'che-context-maybe-compact args))
                     ('prefix-cost (apply #'che-context-prefix-cost args))
                     ('assemble (apply #'che-context-assemble-messages args))
                     ('history-search (apply #'che-context-history-search args))
                     (_ (error "Unknown context op: %S" op)))))))))

(provide 'che-context)
;;; che-context.el ends here
