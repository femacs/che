;;; che-types.el --- Core domain, telemetry, and schedule structs -*- lexical-binding: t; -*-

;;; Commentary:
;; Defines shared structs and strict lossless JSON encoders/decoders.
;; Strictly zero internal `schema_version' fields or legacy shims.

;;; Code:

(require 'cl-lib)
(require 'che-host)

(cl-defstruct (che-content-part (:constructor che-content-part-create))
  type        ; 'text | 'thinking | 'image | 'file
  text        ; string
  mime        ; string or nil
  path        ; string or nil
  data        ; base64 string or nil
  signature)  ; reasoning replay signature or nil

(cl-defstruct (che-tool-call (:constructor che-tool-call-create))
  id
  name
  arguments      ; decoded alist
  raw-arguments) ; raw JSON string for error diagnostics

(cl-defstruct (che-tool-result (:constructor che-tool-result-create))
  call-id
  name
  ok
  content
  spill-path
  truncated-p
  (duration-ms 0)
  diff-stats   ; plist (:added N :removed M :files (...)) or nil
  parts        ; optional list of che-content-part (e.g. image)
  metadata)

(cl-defstruct (che-usage (:constructor che-usage-create))
  (input 0)
  (output 0)
  (cache-read 0)
  (cache-reported-p :unspecified)
  (cache-write 0)
  (reasoning 0)
  (known-p nil))

(cl-defstruct (che-step-metrics (:constructor che-step-metrics-create))
  (step 0)
  (duration-ms 0)
  (ttft-ms 0)
  (llm-stream-ms 0)
  (tool-exec-ms 0)
  (thinking-ms 0)
  (thinking-chars 0)
  (thinking-tokens 0)
  (thinking-effort nil)
  (thinking-blocks 0)
  (tool-call-count 0)
  (tool-kind-count 0)
  per-tool-stats
  usage)

(cl-defstruct (che-run-summary (:constructor che-run-summary-create))
  run-id
  session-id
  turn
  status
  (steps 0)
  (total-duration-ms 0)
  (ttft-ms 0)
  (llm-stream-ms 0)
  (tool-exec-ms 0)
  (thinking-ms 0)
  (thinking-chars 0)
  (thinking-tokens 0)
  (thinking-effort nil)
  (thinking-blocks 0)
  (tool-call-count 0)
  (tool-kind-count 0)
  per-tool-stats
  usage
  (cache-hit-pct nil)
  (context-pct nil)
  files-changed
  (code-blocks-count 0)
  spill-paths
  commands-executed
  subagents-spawned
  step-metrics)

(cl-defstruct (che-schedule-spec (:constructor che-schedule-spec-create))
  id
  name
  profile
  (enabled t)
  mode           ; 'once | 'interval | 'cron | 'calendar | 'set | 'formula
  expr           ; mode-specific spec alist/plist
  calendar-id    ; e.g. "default"
  (roll 'skip)   ; 'strict | 'skip | 'following | 'preceding | 'modified_following
  (timezone "UTC")
  expires-at
  max-runs
  (jitter-sec 0)
  (misfire-policy 'skip)
  (overlap-policy 'skip_if_running)
  target-session
  prompt
  action
  last-fired-slot
  (run-count 0)
  (status 'active))

(cl-defstruct (che-session-entry (:constructor che-session-entry-create))
  id
  parent-id
  ts
  type    ; 'meta | 'user | 'assistant | 'tool_result | 'compaction | 'action_trace | 'run_summary | 'label
  token-cost    ; in-memory estimate for this immutable event
  payload)

(cl-defstruct (che-session (:constructor che-session-create-record))
  id
  (profile "default")
  dir
  cwd
  project-root
  provider
  model
  title
  (approve-mode 'default) ; 'readonly | 'default | 'auto-workspace | 'full-auto
  (takeover-generation 0)
  head-id
  last-compaction ; active branch only
  entry-tail      ; last cons cell of the live branch
  (entry-count 0)
  entries       ; active branch list of che-session-entry
  all-entries   ; hash-table id -> che-session-entry
  todos
  usage-total
  last-summary
  pending-tool-calls
  runtime-meta)

(cl-defstruct (che-run (:constructor che-run-create))
  id
  session
  (status 'idle) ; 'idle | 'running | 'cancelling | 'done | 'error | 'cancelled
  (step 0)
  (max-steps 100)
  steer-queue
  followup-queue
  active-canceller
  retry-state
  frozen-prefix-hash
  (takeover-generation 0)
  error-message)

(cl-defstruct (che-tool (:constructor che-tool-create))
  name
  description
  owner            ; contributing fiber, if dynamically published
  revoked-p        ; invalidates outstanding selections on withdrawal
  parameters-schema ; alist representing JSON Schema object
  (concurrency 'serial) ; 'parallel | 'serial
  (read-only-p nil)
  (risk 'normal)        ; 'safe | 'normal | 'dangerous
  fn)

(cl-defstruct (che-permission-rule (:constructor che-permission-rule-create))
  id
  tool
  pattern
  decision ; 'allow | 'ask | 'deny
  reason)

(cl-defstruct (che-skill-entry (:constructor che-skill-entry-create))
  name
  description
  path
  dir
  metadata)

(defun che-types-alist-get (alist key &optional default)
  "Lookup string or symbol KEY in ALIST, returning DEFAULT if missing."
  (let* ((kname (if (symbolp key) (symbol-name key) key))
         (ksym (if (symbolp key) key (intern kname)))
         (hit (or (assq ksym alist)
                  (assoc kname alist))))
    (if hit (cdr hit) default)))

(defun che-types-cache-reported-p (u)
  "Distinguish a measured zero cache hit count in U from missing telemetry."
  (and u (che-usage-known-p u)
       (if (eq (che-usage-cache-reported-p u) :unspecified)
           (> (che-usage-cache-read u) 0)
         (che-usage-cache-reported-p u))))

(defun che-types-usage-add (acc delta)
  "Accumulate DELTA usage into ACC usage and return ACC."
  (unless acc (setq acc (che-usage-create)))
  (when (and delta (che-usage-known-p delta))
    (setf (che-usage-cache-reported-p acc)
          (and (or (not (che-usage-known-p acc)) (che-types-cache-reported-p acc))
               (che-types-cache-reported-p delta)))
    (setf (che-usage-known-p acc) t)
    (setf (che-usage-input acc) (+ (che-usage-input acc) (or (che-usage-input delta) 0)))
    (setf (che-usage-output acc) (+ (che-usage-output acc) (or (che-usage-output delta) 0)))
    (setf (che-usage-cache-read acc) (+ (che-usage-cache-read acc) (or (che-usage-cache-read delta) 0)))
    (setf (che-usage-cache-write acc) (+ (che-usage-cache-write acc) (or (che-usage-cache-write delta) 0)))
    (setf (che-usage-reasoning acc) (+ (che-usage-reasoning acc) (or (che-usage-reasoning delta) 0))))
  acc)

(defun che-types-usage-to-alist (u)
  "Convert `che-usage' U into JSON-ready alist."
  (if (null u)
      `((input . 0) (output . 0) (cache_read . 0) (cache_write . 0) (reasoning . 0) (known . :false))
    `((input . ,(che-usage-input u))
      (output . ,(che-usage-output u))
      (cache_read . ,(che-usage-cache-read u))
      (cache_reported . ,(if (che-types-cache-reported-p u) t :false))
      (cache_write . ,(che-usage-cache-write u))
      (reasoning . ,(che-usage-reasoning u))
      (known . ,(if (che-usage-known-p u) t :false)))))

(defun che-types-usage-from-alist (alist)
  "Build `che-usage' from decoded ALIST."
  (che-usage-create
   :input (or (che-types-alist-get alist 'input 0) 0)
   :output (or (che-types-alist-get alist 'output 0) 0)
   :cache-read (or (che-types-alist-get alist 'cache_read 0) 0)
   :cache-reported-p (eq (che-types-alist-get alist 'cache_reported) t)
   :cache-write (or (che-types-alist-get alist 'cache_write 0) 0)
   :reasoning (or (che-types-alist-get alist 'reasoning 0) 0)
   :known-p (eq (che-types-alist-get alist 'known) t)))

(provide 'che-types)
;;; che-types.el ends here
