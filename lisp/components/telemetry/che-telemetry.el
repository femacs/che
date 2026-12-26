;;; che-telemetry.el --- Granular run/step metrics & filterable rotating JSONL logs -*- lexical-binding: t; -*-

;;; Commentary:
;; Aggregates per-step and per-run execution telemetry (steps, wall times,
;; TTFT, thinking duration/volume/effort, tool call counts & distinct kinds,
;; token/cache breakdown, and generated/changed artifacts).
;; Outputs strictly split:
;;   1. Session ledger (`run_summary' in events.jsonl) - NEVER sent to LLM;
;;   2. Secret-redacted rotating JSONL logs (`logs/events.log.jsonl`, 20MB x 5)
;;      with structured query filtering.

;;; Code:

(require 'cl-lib)
(require 'subr-x)
(require 'che-host)
(require 'che-types)
(require 'che-config)

(defconst che-telemetry-max-log-bytes (* 20 1024 1024)
  "Max size per log file before rotation (20 MB).")

(defconst che-telemetry-max-archives 5
  "Max rotated archive log files retained per profile.")

(defun che-telemetry-redact (text)
  "Redact common credential tokens from TEXT before writing logs."
  (let ((s (or text "")))
    (setq s (replace-regexp-in-string
             "\\(Bearer[ \t]+\\)[A-Za-z0-9._~+/=-]+" "\\1[REDACTED]" s))
    (setq s (replace-regexp-in-string
             "\\_<sk-[A-Za-z0-9_-]\\{12,\\}\\_>" "[REDACTED_KEY]" s))
    (setq s (replace-regexp-in-string
             "\\_<ghp_[A-Za-z0-9]\\{12,\\}\\_>" "[REDACTED_GH]" s))
    s))

(defun che-telemetry-log-path (profile &optional root)
  "Return active structured JSONL log path for PROFILE."
  (expand-file-name "events.log.jsonl"
                    (che-config-profile-subdir profile "logs" root)))

(defun che-telemetry--rotate-if-needed (log-path)
  "Rotate LOG-PATH when size reaches `che-telemetry-max-log-bytes'."
  (when (file-regular-p log-path)
    (let* ((attrs (file-attributes log-path))
           (size (and attrs (nth 7 attrs))))
      (when (and size (>= size che-telemetry-max-log-bytes))
        (let ((i (1- che-telemetry-max-archives)))
          (while (>= i 1)
            (let ((src (if (= i 1) log-path (format "%s.%d" log-path (1- i))))
                  (dst (format "%s.%d" log-path i)))
              (when (file-exists-p src)
                (rename-file src dst t)))
            (setq i (1- i))))))))

(defun che-telemetry-log (profile level category msg &optional opts)
  "Write one secret-redacted structured log entry for PROFILE.
OPTS plist: :session-id :run-id :step :component :duration-ms :data :root."
  (let* ((root (plist-get opts :root))
         (log-path (che-telemetry-log-path profile root))
         (raw-data (plist-get opts :data))
         (record `((ts . ,(che-host-iso8601))
                   (ts_ms . ,(che-host-now-ms))
                   (level . ,(if (symbolp level) (symbol-name level) (format "%s" level)))
                   (category . ,(if (symbolp category) (symbol-name category) (format "%s" category)))
                   (session_id . ,(or (plist-get opts :session-id) :null))
                   (run_id . ,(or (plist-get opts :run-id) :null))
                   (step . ,(or (plist-get opts :step) :null))
                   (component . ,(or (plist-get opts :component) "engine"))
                   (duration_ms . ,(or (plist-get opts :duration-ms) :null))
                   (msg . ,(che-telemetry-redact (or msg "")))
                   (data . ,(or raw-data (che-host-empty-object))))))
    (che-telemetry--rotate-if-needed log-path)
    (che-host-append-line log-path (che-telemetry-redact (che-host-json-encode record)))
    t))

(defun che-telemetry-query (profile filters &optional root)
  "Query rotating logs for PROFILE matching FILTERS plist.
FILTERS: :level :category :session-id :run-id :tool :min-ms :since-ms :limit."
  (let* ((base (che-telemetry-log-path profile root))
         (files (cl-remove-if-not
                 #'file-regular-p
                 (append (cl-loop for i from che-telemetry-max-archives downto 1
                                  collect (format "%s.%d" base i))
                         (list base))))
         (f-level (plist-get filters :level))
         (f-cat (plist-get filters :category))
         (f-sid (plist-get filters :session-id))
         (f-rid (plist-get filters :run-id))
         (f-tool (plist-get filters :tool))
         (f-min-ms (plist-get filters :min-ms))
         (f-since-ms (plist-get filters :since-ms))
         (limit (or (plist-get filters :limit) 200))
         (hits nil))
    (dolist (file files)
      (dolist (line (split-string (che-host-read-file file) "\n" t))
        (condition-case nil
            (let* ((row (che-host-json-decode line))
                   (lvl (che-types-alist-get row 'level))
                   (cat (che-types-alist-get row 'category))
                   (sid (che-types-alist-get row 'session_id))
                   (rid (che-types-alist-get row 'run_id))
                   (dur (che-types-alist-get row 'duration_ms))
                   (ts-ms (che-types-alist-get row 'ts_ms))
                   (data (che-types-alist-get row 'data))
                   (tname (and (listp data) (che-types-alist-get data 'tool))))
              (when (and (or (null f-level) (equal lvl (format "%s" f-level)))
                         (or (null f-cat) (equal cat (format "%s" f-cat)))
                         (or (null f-sid) (equal sid f-sid))
                         (or (null f-rid) (equal rid f-rid))
                         (or (null f-tool) (equal tname f-tool))
                         (or (null f-min-ms) (and (numberp dur) (>= dur f-min-ms)))
                         (or (null f-since-ms) (and (numberp ts-ms) (>= ts-ms f-since-ms))))
                (push row hits)))
          (error nil))))
    (let ((ordered (nreverse hits)))
      (if (> (length ordered) limit)
          (last ordered limit)
        ordered))))

;; ------------------------------------------------------------------
;; Run & Step Aggregation
;; ------------------------------------------------------------------

(defun che-telemetry-new-collector (run-id session-id turn &optional context-window)
  "Create a mutable run telemetry collector for RUN-ID."
  (list :run-id run-id
        :session-id session-id
        :turn turn
        :start-ms (che-host-now-ms)
        :context-window context-window
        :steps nil
        :tool-stats (make-hash-table :test 'equal) ; tool -> plist
        :files (make-hash-table :test 'equal)      ; path -> plist
        :spill-paths nil
        :commands nil
        :diff-checks nil
        :subagents nil
        :usage (che-usage-create)
        :code-blocks-count 0))

(defun che-telemetry-record-tool (collector tool-name result)
  "Record a completed tool call RESULT under TOOL-NAME into COLLECTOR."
  (let* ((tbl (plist-get collector :tool-stats))
         (prev (or (gethash tool-name tbl)
                   (list :tool tool-name :count 0 :duration-ms 0 :ok 0 :fail 0 :spill 0)))
         (dur (or (che-tool-result-duration-ms result) 0))
         (ok (che-tool-result-ok result))
         (sp (che-tool-result-spill-path result)))
    (puthash tool-name
             (list :tool tool-name
                   :count (1+ (plist-get prev :count))
                   :duration-ms (+ (plist-get prev :duration-ms) dur)
                   :ok (+ (plist-get prev :ok) (if ok 1 0))
                   :fail (+ (plist-get prev :fail) (if ok 0 1))
                   :spill (+ (plist-get prev :spill) (if sp 1 0)))
             tbl)
    (when sp
      (plist-put collector :spill-paths
                 (append (plist-get collector :spill-paths) (list sp))))
    ;; Scope checks to the most recent file-tool edit. Shell commands can
    ;; change the same paths, so expire prior checks conservatively.
    (when (or (and ok (che-tool-result-diff-stats result))
              (member tool-name '("bash" "bash_status" "bash_kill")))
      (plist-put collector :diff-checks nil))
    (when (and (equal tool-name "git_check") (che-tool-result-metadata result))
      (let ((scope (if (eq t (che-types-alist-get (che-tool-result-metadata result) 'cached))
                       'staged 'unstaged)))
        (plist-put collector :diff-checks
                   (cons (cons scope (if ok "passed" "failed"))
                         (assq-delete-all scope (plist-get collector :diff-checks))))))
    ;; Keep observed outcomes, without copying commands or output into summaries.
    (when (and (member tool-name '("bash" "bash_status")) (che-tool-result-metadata result))
      (let* ((meta (che-tool-result-metadata result))
             (job (che-types-alist-get meta 'job_id))
             (row `((job_id . ,(or job :null))
                    (status . ,(or (che-types-alist-get meta 'status)
                                   (if job "started" (if ok "done" "error"))))
                    (exit_code . ,(che-types-alist-get meta 'exit_code :null))))
             (prior (plist-get collector :commands)))
        (when job
          (setq prior (cl-remove-if (lambda (r) (equal job (che-types-alist-get r 'job_id))) prior)))
        (plist-put collector :commands (cons row prior))))
    (when-let* ((ds (che-tool-result-diff-stats result))
                (ftbl (plist-get collector :files)))
      (dolist (f (or (plist-get ds :files) (list ds)))
        (let* ((item (if (stringp f)
                         (list :path f
                               :op (or (plist-get ds :op) 'modified)
                               :added (or (plist-get ds :added) 0)
                               :removed (or (plist-get ds :removed) 0))
                       f))
               (p (and (listp item) (plist-get item :path))))
          (when p
            (let ((old (gethash p ftbl)))
              (puthash p
                       (list :path p
                             :op (or (and old (plist-get old :op)) (plist-get item :op) 'modified)
                             :added (+ (or (and old (plist-get old :added)) 0)
                                       (or (plist-get item :added) 0))
                             :removed (+ (or (and old (plist-get old :removed)) 0)
                                         (or (plist-get item :removed) 0))
                             :diff (or (plist-get item :diff)
                                       (plist-get ds :diff)
                                       (and old (plist-get old :diff))))
                       ftbl))))))))

(defun che-telemetry-record-step (collector step-metrics)
  "Record one `che-step-metrics' into COLLECTOR."
  (plist-put collector :steps
             (append (plist-get collector :steps) (list step-metrics)))
  (when-let* ((u (che-step-metrics-usage step-metrics)))
    (che-types-usage-add (plist-get collector :usage) u)))

(defun che-telemetry-finalize (collector status &optional answer-text)
  "Produce final `che-run-summary' alist suitable for persistence and display."
  (let* ((end-ms (che-host-now-ms))
         (total-ms (max 0 (- end-ms (plist-get collector :start-ms))))
         (steps (plist-get collector :steps))
         (ttft-ms (or (and steps (che-step-metrics-ttft-ms (car steps))) 0))
         (llm-ms (cl-loop for s in steps sum (or (che-step-metrics-llm-stream-ms s) 0)))
         (tool-ms (cl-loop for s in steps sum (or (che-step-metrics-tool-exec-ms s) 0)))
         (think-ms (cl-loop for s in steps sum (or (che-step-metrics-thinking-ms s) 0)))
         (think-chars (cl-loop for s in steps sum (or (che-step-metrics-thinking-chars s) 0)))
         (think-tokens (cl-loop for s in steps sum (or (che-step-metrics-thinking-tokens s) 0)))
         (think-blocks (cl-loop for s in steps sum (or (che-step-metrics-thinking-blocks s) 0)))
         (effort (cl-some #'che-step-metrics-thinking-effort steps))
         (per-tool nil)
         (tool-calls 0)
         (tool-dur-sum 0)
         (files nil)
         (usage (plist-get collector :usage))
         (in-tok (che-usage-input usage))
         (cr-tok (che-usage-cache-read usage))
         (measured (and steps (cl-every (lambda (s)
                                          (che-types-cache-reported-p (che-step-metrics-usage s)))
                                        steps)))
         (recent (and steps (che-step-metrics-usage (car (last steps)))))
         (latest (and recent (che-usage-known-p recent) (che-usage-input recent)))
         (cache-pct (when (and measured (> in-tok 0))
                      (round (/ (* 100.0 cr-tok) in-tok))))
         (ctx-win (plist-get collector :context-window))
         (ctx-pct (when (and ctx-win (> ctx-win 0) latest)
                    (round (/ (* 100.0 latest) ctx-win))))
         (code-blocks 0))
    (maphash (lambda (_k v)
               (setq tool-calls (+ tool-calls (plist-get v :count))
                     tool-dur-sum (+ tool-dur-sum (or (plist-get v :duration-ms) 0)))
               (push `((tool . ,(plist-get v :tool))
                       (count . ,(plist-get v :count))
                       (duration_ms . ,(plist-get v :duration-ms))
                       (ok . ,(plist-get v :ok))
                       (fail . ,(plist-get v :fail))
                       (spill . ,(plist-get v :spill)))
                     per-tool))
             (plist-get collector :tool-stats))
    (maphash (lambda (_k v)
               (let ((row `((path . ,(plist-get v :path))
                            (op . ,(symbol-name (plist-get v :op)))
                            (added . ,(plist-get v :added))
                            (removed . ,(plist-get v :removed)))))
                 (when-let* ((df (plist-get v :diff)))
                   (setq row (append row (list (cons 'diff df)))))
                 (push row files)))
             (plist-get collector :files))
    (when (stringp answer-text)
      (let ((pos 0))
        (while (string-match "^[ \t]*\\(?:```\\|~~~\\)[^`\n]*$" answer-text pos)
          (setq code-blocks (1+ code-blocks)
                pos (match-end 0)))
        (setq code-blocks (/ code-blocks 2))))
    (setq per-tool (sort per-tool (lambda (a b)
                                    (string< (che-types-alist-get a 'tool)
                                             (che-types-alist-get b 'tool)))))
    (setq files (sort files (lambda (a b)
                              (string< (che-types-alist-get a 'path)
                                       (che-types-alist-get b 'path)))))
    `((run_id . ,(plist-get collector :run-id))
      (session_id . ,(plist-get collector :session-id))
      (turn . ,(or (plist-get collector :turn) 1))
      (status . ,(symbol-name status))
      (steps . ,(length steps))
      (total_duration_ms . ,total-ms)
      (ttft_ms . ,ttft-ms)
      (llm_stream_ms . ,llm-ms)
      (tool_exec_ms . ,(if (> tool-ms 0) tool-ms tool-dur-sum))
      (thinking_ms . ,think-ms)
      (thinking_chars . ,think-chars)
      (thinking_tokens . ,think-tokens)
      (thinking_effort . ,(if effort (format "%s" effort) :null))
      (thinking_blocks . ,think-blocks)
      (tool_call_count . ,tool-calls)
      (tool_kind_count . ,(length per-tool))
      (per_tool_stats . ,(vconcat per-tool))
      (usage . ,(che-types-usage-to-alist usage))
      (cache_hit_pct . ,(or cache-pct :null))
      (uncached_input . ,(if measured (- in-tok cr-tok) :null))
      (last_input . ,(or latest :null))
      (diff_checks . ,(or (plist-get collector :diff-checks) (che-host-empty-object)))
      (context_pct . ,(or ctx-pct :null))
      (command_results . ,(vconcat (reverse (plist-get collector :commands))))
      (files_changed . ,(vconcat files))
      (code_blocks_count . ,code-blocks)
      (spill_paths . ,(vconcat (plist-get collector :spill-paths))))))

(defun che-telemetry-input-report (summary)
  "Describe cache and latest input metrics reported in SUMMARY."
  (let ((pct (che-types-alist-get summary 'cache_hit_pct))
        (uncached (che-types-alist-get summary 'uncached_input))
        (last-in (che-types-alist-get summary 'last_input))
        (window (che-types-alist-get summary 'context_pct))
        (repeats (che-types-alist-get summary 'repeated_failures)))
    (concat (if (integerp pct) (format "cache=%d%%" pct) "cache=n/a")
            (when (integerp uncached) (format " uncached=%d" uncached))
            (when (integerp last-in) (format " last input=%d" last-in))
            (when (integerp window) (format " (%d%% of context)" window))
            (when (integerp repeats) (format " repeated failures=%d" repeats)))))

(defun che-telemetry-diff-report (summary)
  "Describe only observed Git whitespace checks in SUMMARY."
  (let ((checks (che-types-alist-get summary 'diff_checks)) lines)
    (when (consp checks)
      (dolist (key '(unstaged staged))
        (when-let* ((state (che-types-alist-get checks key)))
          (push (format "%s %s" key state) lines)))
      (when lines (concat "git diff --check: " (string-join (nreverse lines) ", "))))))

(defun che-telemetry-workspace-report (summary &optional limit)
  "Format observed Git path changes in SUMMARY, showing at most LIMIT paths."
  (when-let* ((ws (che-types-alist-get summary 'workspace)))
    (if-let* ((err (che-types-alist-get ws 'error)))
        (format "Workspace inspection unavailable: %s" err)
      (let* ((rows (che-types-alist-get ws 'changes))
             (count (length rows)) (n (min count (or limit 200))))
        (concat
         (format "Git workspace: %d paths changed during run (%d pending before, %d now)"
                 count (che-types-alist-get ws 'before_count) (che-types-alist-get ws 'after_count))
         (when (> n 0)
           (concat "\n"
                   (mapconcat (lambda (row)
                                (let ((path (che-types-alist-get row 'path)))
                                  (format "%s  %s" (che-types-alist-get row 'status)
                                          (if (string-match-p "[\n\r\t]" path)
                                              (che-host-json-encode path) path))))
                              (cl-subseq rows 0 n) "\n")))
         (when (< n count) (format "\n... %d more paths" (- count n))))))))

(defun che-telemetry-command-report (summary)
  "Format observed command statuses for SUMMARY, including unfinished jobs."
  (let ((rows (che-types-alist-get summary 'command_results)) (num 0))
    (when (and rows (> (length rows) 0))
      (mapconcat
       (lambda (row)
         (let ((code (che-types-alist-get row 'exit_code)))
           (format "Command %d  %s%s" (cl-incf num) (che-types-alist-get row 'status)
                   (if (integerp code) (format "  exit %d" code) ""))))
       rows "\n"))))

(provide 'che-telemetry)
;;; che-telemetry.el ends here
