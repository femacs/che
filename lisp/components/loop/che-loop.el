;;; che-loop.el --- Asynchronous multi-step agent execution loop -*- lexical-binding: t; -*-

;;; Commentary:
;; Drives asynchronous streaming LLM calls, deterministic policy checks,
;; parallel read / serial write tool execution, ordered session recording,
;; SSE retry with reset on step success, steering/follow-up/abort control,
;; and per-step / per-run telemetry collection.

;;; Code:

(require 'cl-lib)
(require 'che-host)
(require 'che-types)
(require 'che-session)
(require 'che-context)
(require 'che-rules)
(require 'che-skills)
(require 'che-telemetry)
(require 'che-llm)
(require 'che-policy)
(require 'che-tools)
(require 'che-kernel)

(defconst che-loop-max-sse-retries 3
  "Maximum consecutive transient SSE stream retries before failing.")

(defconst che-loop-retry-base-sec 1.0
  "Initial backoff delay in seconds for transient SSE stream errors.")

(defun che-loop--emit (opts event)
  "Emit runtime EVENT plist via `:on-event' and optional kernel bus."
  (when-let* ((cb (plist-get opts :on-event)))
    (funcall cb event))
  (when-let* ((kernel (plist-get opts :kernel)))
    (che-kernel-emit kernel (plist-get event :type) event)))

(defun che-loop--encode-tool-calls (tool-calls)
  "Convert list of `che-tool-call' structs to JSON-ready alist vector."
  (vconcat
   (mapcar
    (lambda (tc)
      (let* ((raw (che-tool-call-raw-arguments tc))
             (args (or (che-tool-call-arguments tc) (che-host-empty-object)))
             (item (list (cons 'id (che-tool-call-id tc))
                         (cons 'name (che-tool-call-name tc))
                         (cons 'arguments args))))
        ;; Preserve model formatting and empty arrays for exact replay.
        (when (and (stringp raw) (not (string-empty-p raw))
                   (not (equal raw (che-host-json-encode args))))
          (push (cons 'raw_arguments raw) item))
        item))
    tool-calls)))

(defun che-loop--ensure-history-tool (registry _session)
  "Ensure `history_search' tool resolves its session at dispatch in REGISTRY."
  (unless (che-tools-get registry "history_search")
    (che-tools-register-tool
     registry
     (che-tool-create
      :name "history_search" :concurrency 'parallel :read-only-p t :risk 'safe
      :description "Search archived session entries by keyword."
      :parameters-schema (che-tools--schema
                          '(("query" . ((type . "string")))
                            ("limit" . ((type . "integer"))))
                          '("query"))
      :fn
      (lambda (call-id args ctx-p done-fn)
        (let* ((sess (plist-get ctx-p :session))
               (q (or (che-types-alist-get args 'query) ""))
               (lim (or (che-types-alist-get args 'limit) 15))
               (hits (che-context-history-search sess q lim)))
          (funcall done-fn
                   (che-tool-result-create
                    :call-id call-id :name "history_search" :ok t
                    :content (if hits
                                 (che-host-json-encode (vconcat hits))
                               "No matching history entries.")))))))))

(defun che-loop-select-tools (registry session names)
  "Create a private registry for SESSION with only NAMES from REGISTRY."
  (unless names (error "Select at least one tool"))
  (let ((selected (make-hash-table :test 'equal)))
    (dolist (name names)
      (if (equal name "history_search")
          (che-loop--ensure-history-tool selected session)
        (che-tools-register-tool selected
                                 (or (che-tools-get registry name)
                                     (error "Unknown tool: %s" name)))))
    selected))

(defun che-loop--partition-calls (calls registry)
  "Partition CALLS into parallel-safe groups vs single serial batches."
  (let ((batches nil)
        (par-buf nil))
    (dolist (tc calls)
      (let* ((tl (che-tools-get registry (che-tool-call-name tc)))
             (par-p (and tl (eq (che-tool-concurrency tl) 'parallel))))
        (if par-p
            (progn
              (push tc par-buf)
              (when (= (length par-buf) 8)
                (push (cons 'parallel (nreverse par-buf)) batches)
                (setq par-buf nil)))
          (when par-buf
            (push (cons 'parallel (nreverse par-buf)) batches)
            (setq par-buf nil))
          (push (cons 'serial (list tc)) batches))))
    (when par-buf
      (push (cons 'parallel (nreverse par-buf)) batches))
    (nreverse batches)))

(defun che-loop--transient-error-p (err)
  "Return non-nil if stream error plist ERR warrants backoff retry."
  (let ((tp (plist-get err :type))
        (st (plist-get err :status)))
    (or (memq tp '(timeout first-byte idle first-byte-timeout idle-timeout network-error))
        (and (eq tp 'http-error) (integerp st)
             (or (= st 429) (>= st 500))))))

(defun che-loop--note-failure (failures call result)
  "Annotate repeated failures for CALL in RESULT, keeping only hashes in FAILURES.
A successful retry clears the record. Never skip or retry a tool on its own."
  (let* ((name (che-tool-call-name call))
         (key (che-host-sha256 (concat name "\n" (che-host-json-encode (che-tool-call-arguments call))))))
    (if (che-tool-result-ok result)
        (progn (remhash key failures) nil)
      (let* ((text (or (che-tool-result-content result) ""))
             (digest (che-host-sha256 text))
             (old (gethash key failures))
             (count (if (equal digest (car old)) (1+ (cdr old)) 1)))
        (puthash key (cons digest count) failures)
        (when (> count 1)
          (setf (che-tool-result-content result)
                (format "%s\n[Same call failed %d times. Check the cause or change approach before retrying.]"
                        text count))
          t)))))

(defun che-loop--call (kernel port op standalone &rest args)
  "Resolve PORT at call time.  Only a standalone run uses STANDALONE."
  (if kernel (apply #'che-kernel-call kernel port op args)
    (apply standalone args)))

(defun che-loop-run (opts)
  "Start a run through the live loop service, or directly without a kernel."
  (if-let* ((kernel (plist-get opts :kernel)))
      (che-kernel-call kernel 'loop 'run opts)
    (che-loop--execute opts)))

(defun che-loop--execute (opts)
  "Start an asynchronous agent run configured by OPTS.
OPTS keys: :session :prompt :kernel :self-registry :provider :model :api-key
:base-url :protocol :profile :cwd :rules :skills :tools-registry :selected-tools
:max-steps :approve-fn :on-event :on-done :context-window.
Returns handle plist (:abort fn :steer fn :follow-up fn :status fn :run run)."
  (let* ((kernel (plist-get opts :kernel))
         (session (plist-get opts :session))
         (prompt (or (plist-get opts :prompt) ""))
         (profile (or (plist-get opts :profile)
                      (and session (che-session-profile session))
                      "default"))
         (cwd (or (plist-get opts :cwd)
                  (and session (che-session-cwd session))
                  default-directory))
         (provider (or (plist-get opts :provider)
                       (and session (che-session-provider session))
                       "openai"))
         (model (or (plist-get opts :model)
                    (and session (che-session-model session))))
         (registry (or (plist-get opts :selected-tools)
                       (plist-get opts :tools-registry)
                       (if kernel (che-kernel-call kernel 'tools 'registry)
                         (che-tools-default-registry))))
         (root-dir (or (plist-get opts :root-dir)
                       (and session (plist-get (che-session-runtime-meta session) :root))))
         (rules (if (plist-member opts :rules) (plist-get opts :rules)
                  (che-loop--call kernel 'rules 'load #'che-rules-load cwd profile nil root-dir)))
         (skills (when (che-tools-get registry "skill_load")
                   (if (plist-member opts :skills) (plist-get opts :skills)
                     (che-loop--call kernel 'skills 'discover #'che-skills-discover cwd profile nil root-dir))))
         (max-steps (or (plist-get opts :max-steps) 32))
         (run-id (che-host-uuid "run"))
         (turn (1+ (or (and session (plist-get (che-session-runtime-meta session) :turn)) 0)))
         (run (che-run-create
               :id run-id
               :session session
               :status 'running
               :max-steps max-steps
               :takeover-generation (if session (che-session-takeover-generation session) 0)))
         (context-window (or (plist-get opts :context-window)
                             (che-llm-model-context-window model provider)))
         (collector (che-telemetry-new-collector
                     run-id (and session (che-session-id session))
                     turn context-window))
         (step-idx 0)
         (consecutive-retries 0)
         (failures (make-hash-table :test 'equal))
         (repeat-failures 0)
         (active-stream nil)
         (active-tool-cancels nil)
         (run-bg-cancels nil)
         (loop-fiber (or (plist-get opts :fiber)
                         (when-let* ((k (plist-get opts :kernel))
                                     (b (che-kernel-get-binding k 'loop)))
                           (che-port-binding-owner-fiber b))))
         (retry-timer nil)
         (batch-timer nil)
         (baseline nil)
         (inspecting nil)
         (workspace nil)
         (finished nil)
         (aborted nil)
         (last-answer "")
         (total-thinking-ms 0)
         (total-thinking-chars 0)
         (latest-input-tokens 0)
         (epoch-memory-snapshot
          (if (plist-member opts :memory-snapshot)
              (plist-get opts :memory-snapshot)
            (ignore-errors
              (when-let* ((k (plist-get opts :kernel)))
                (when (che-kernel-get-binding k 'memory)
                  (che-kernel-call k 'memory 'snapshot))))))
         (prefix nil)
         (prefix-names nil)
         (compact-handle nil)
         (prefix-cost 0)
         (inline-limit nil)
         (finish-run-fn nil)
         (step-runner nil))
    (when session
      (setf (che-session-runtime-meta session)
            (plist-put (che-session-runtime-meta session) :turn turn))
      (when (not (string-empty-p prompt))
        (che-loop--call kernel 'session 'append #'che-session-append session 'user (list (cons 'text prompt)))))
    (unless (plist-get opts :selected-tools)
      (che-loop--ensure-history-tool registry session))
    (che-loop--call kernel 'telemetry 'log #'che-telemetry-log profile 'info 'loop
                       (format "Run started step-limit=%d" max-steps)
                       (list :run-id run-id
                             :session-id (and session (che-session-id session))))
    (cl-labels
        ((flush-steering ()
           (when-let* ((sq (che-run-steer-queue run)))
             (setf (che-run-steer-queue run) nil)
             (dolist (st sq)
               (when session
                 (che-loop--call kernel 'session 'append #'che-session-append session 'user (list (cons 'text st))))
               (che-loop--emit opts (list :type 'steering_applied :text st)))))
         (finish-run (status &optional err-msg)
           (unless (or finished inspecting)
             (if (and (plist-get baseline :root) (not aborted)
                      (not (and (eq status 'done) (che-run-followup-queue run))))
                 (progn
                   (setq inspecting t)
                   (push (che-tools-workspace-snapshot
                          cwd baseline
                          (lambda (report)
                            (setq workspace report inspecting nil)
                            (if aborted (complete-run 'cancelled "Aborted by user")
                              (complete-run status err-msg))))
                         active-tool-cancels))
               (complete-run status err-msg))))
         (complete-run (status err-msg)
           (unless finished
             (setq finished t)
             (when retry-timer
               (che-host-timer-cancel retry-timer)
               (setq retry-timer nil))
             (when batch-timer
               (che-host-timer-cancel batch-timer)
               (setq batch-timer nil))
             (setf (che-run-status run) status
                   (che-run-error-message run) err-msg)
             (let ((summary (che-telemetry-finalize collector status last-answer)))
               (when workspace (push (cons 'workspace workspace) summary))
               (when (> repeat-failures 0)
                 (push (cons 'repeated_failures repeat-failures) summary))
               (if (and session (eq status 'done) (che-run-followup-queue run))
                   (let ((fq (che-run-followup-queue run)))
                     (setf (che-run-followup-queue run) (cdr fq))
                     (che-loop--call kernel 'session 'append #'che-session-append session 'user (list (cons 'text (car fq))))
                     (setq finished nil
                           step-idx 0)
                     (funcall step-runner))
                 (when session
                   (setf (che-session-last-summary session) summary)
                   (che-loop--call kernel 'session 'append #'che-session-append
                    session 'run_summary
                    (if err-msg
                        (cons (cons 'error err-msg) summary)
                      summary)))
                 (che-loop--call kernel 'telemetry 'log #'che-telemetry-log
                  profile (if (eq status 'error) 'error 'info) 'loop
                  (format "Run finished (%s) steps=%d tools=%d elapsed=%dms"
                          status
                          (or (che-types-alist-get summary 'steps) 0)
                          (or (che-types-alist-get summary 'tool_call_count) 0)
                          (or (che-types-alist-get summary 'total_duration_ms) 0))
                  (list :run-id run-id :session-id (and session (che-session-id session))))
                 (che-loop--emit opts
                                 (list :type 'run_done
                                       :run-id run-id
                                       :status status
                                       :answer last-answer
                                       :summary summary
                                       :thinking-ms total-thinking-ms
                                       :thinking-chars total-thinking-chars
                                       :error err-msg))
                 (when-let* ((done-cb (plist-get opts :on-done)))
                   (funcall done-cb
                            (list :status status
                                  :answer last-answer
                                  :summary summary
                                  :prefix-hash (plist-get prefix :sha256)
                                  :run run
                                  :error err-msg)))))))
         (run-single-tool (tc done-cb)
           (if (or finished aborted)
               (funcall done-cb
                        (che-tool-result-create
                         :call-id (che-tool-call-id tc)
                         :name (che-tool-call-name tc)
                         :ok nil
                         :content "Tool execution cancelled"))
             (let ((t0 (che-host-now-ms))
                   (generation (and session (che-session-takeover-generation session)))
                   (cb-fired nil)
                   (ctx-p (list :cwd cwd
                                :profile profile
                                :root-dir root-dir
                                :inspection
                                (when (equal (che-tool-call-name tc) "self_inspect")
                                  (list :tools (che-tools-list registry)
                                        :run run :prefix prefix
                                        :context-window context-window
                                        :input-tokens latest-input-tokens
                                        :repeat-failures repeat-failures
                                        :mode (or (plist-get opts :mode) 'primary)
                                        :policy-eval-fn
                                        (lambda (request sess)
                                          (che-loop--call kernel 'policy 'assess-tool #'che-policy-assess-tool
                                           (if (eq (plist-get request :kind) 'action)
                                               "self_operate"
                                             (plist-get request :name))
                                           sess cwd (plist-get opts :policy-rules)))))
                                :restricted-tools (and (plist-get opts :selected-tools) t)
                                :child-options
                                (when (equal (che-tool-call-name tc) "subagent")
                                  (list :selected-tools (plist-get opts :selected-tools)
                                        :tools-registry registry
                                        :provider provider :model model
                                        :api-key (plist-get opts :api-key)
                                        :base-url (plist-get opts :base-url)
                                        :protocol (plist-get opts :protocol)
                                        :context-window context-window
                                        :max-steps max-steps
                                        :self-registry (plist-get opts :self-registry)
                                        :approve-fn (plist-get opts :approve-fn)
                                        :policy-rules (plist-get opts :policy-rules)
                                        :rules rules :skills skills
                                        :memory-snapshot epoch-memory-snapshot
                                        :profile-instructions (plist-get opts :profile-instructions)
                                        :custom-system (plist-get opts :custom-system)))
                                :allow-self-evolve (plist-get opts :allow-self-evolve)
                                :session session
                                :policy-rules (plist-get opts :policy-rules)
                                :inline-limit inline-limit
                                :session-dir (and session (che-session-dir session))
                                :skills skills
                                :kernel (plist-get opts :kernel)
                                :fiber loop-fiber
                                :on-bg-job (lambda (kill-fn) (push kill-fn run-bg-cancels))
                                :emit-fn (lambda (ev) (che-loop--emit opts ev))
                                :self-registry (plist-get opts :self-registry))))
               (cl-labels
                   ((finish-tool (res)
                      (unless cb-fired
                        (setq cb-fired t)
                        (when (and (or (not (che-tool-result-ok res)) (> (hash-table-count failures) 0))
                                   (che-loop--note-failure failures tc res))
                          (cl-incf repeat-failures))
                        (che-telemetry-record-tool collector (che-tool-call-name tc) res)
                        (che-loop--emit opts (list :type 'tool_done :result res))
                        (funcall done-cb res))))
                 (che-loop--emit opts (list :type 'tool_start
                                            :call-id (che-tool-call-id tc)
                                            :name (che-tool-call-name tc)
                                            :arguments (che-tool-call-arguments tc)))
                 (che-loop--call kernel 'policy 'authorize #'che-policy-authorize
                  (list :tool (che-tool-call-name tc)
                        :args (che-tool-call-arguments tc)
                        :mode (if session (che-session-approve-mode session) 'default)
                        :workspace cwd
                        :rules (plist-get opts :policy-rules)
                        :session session
                        :generation generation)
                  (plist-get opts :approve-fn)
                  (lambda (dec)
                    (if (not (eq (plist-get dec :decision) 'allow))
                        (finish-tool
                         (che-tool-result-create
                          :call-id (che-tool-call-id tc)
                          :name (che-tool-call-name tc)
                          :ok nil
                          :duration-ms (- (che-host-now-ms) t0)
                          :content (format "Policy denied: %s"
                                           (or (plist-get dec :reason) "denied"))))
                      (cl-labels
                          ((dispatch ()
                             (unless (or aborted finished)
                               (if (and session (not (equal generation (che-session-takeover-generation session))))
                                   (finish-tool (che-tool-result-create
                                                 :call-id (che-tool-call-id tc) :name (che-tool-call-name tc)
                                                 :ok nil :content "Session control taken over"))
                                 (let ((handle
                                        (che-loop--call kernel 'tools 'dispatch-in #'che-tools-dispatch
                                         registry tc ctx-p
                                         (lambda (res)
                                           (setf (che-tool-result-duration-ms res)
                                                 (- (che-host-now-ms) t0))
                                           (finish-tool res)))))
                                   (when (and handle (not cb-fired))
                                     (push handle active-tool-cancels)))))))
                        (if (and (null baseline)
                                 (member (che-tool-call-name tc)
                                         '("bash" "write" "edit" "apply_patch" "emacs_apply_diff_review")))
                            (push (che-tools-workspace-snapshot
                                   cwd nil (lambda (snap) (setq baseline snap) (dispatch)))
                                  active-tool-cancels)
                          (dispatch))))))))))
         (record-result (res)
           (when session
             (let ((pl (list (cons 'call_id (che-tool-result-call-id res))
                             (cons 'name (che-tool-result-name res))
                             (cons 'ok (if (che-tool-result-ok res) t :false))
                             (cons 'content (che-tool-result-content res)))))
               (when-let* ((pts (che-tool-result-parts res)))
                 (push (cons 'parts
                             (vconcat
                              (mapcar (lambda (p)
                                        (list (cons 'type (symbol-name (che-content-part-type p)))
                                              (cons 'text (or (che-content-part-text p) :null))
                                              (cons 'mime (or (che-content-part-mime p) :null))
                                              (cons 'path (or (che-content-part-path p) :null))
                                              (cons 'data (or (che-content-part-data p) :null))))
                                      pts)))
                       pl))
               (che-loop--call kernel 'session 'append #'che-session-append session 'tool_result pl))))
         (run-batches (batches)
           (unless (or finished aborted)
             (if (null batches)
                 (funcall step-runner)
               ;; Serial operations are singleton batches.  Publish results
               ;; in request order, regardless of callback completion order.
               (let* ((calls (cdar batches))
                      (pending (length calls))
                      (results (make-vector pending nil))
                      (pos 0))
                 (setq active-tool-cancels nil)
                 (dolist (tc calls)
                   (let ((idx pos))
                     (cl-incf pos)
                     (run-single-tool
                      tc
                      (lambda (res)
                        (unless (or finished aborted)
                          (aset results idx res)
                          (when (zerop (cl-decf pending))
                            (mapc #'record-result results)
                            (setq active-tool-cancels nil
                                  batch-timer
                                  (che-host-timer-after
                                   0 (lambda ()
                                       (setq batch-timer nil)
                                       (run-batches (cdr batches)))))))))))))))
         (prepare-prefix (tools)
           (let ((names (mapcar #'che-tool-name tools)))
             (unless (and prefix (equal names prefix-names))
               (setq prefix
                     (che-loop--call kernel 'context 'build-prefix #'che-context-build-prefix
                      (list :rules rules :skills skills :tools tools
                            :memory-snapshot epoch-memory-snapshot
                            :profile-instructions (plist-get opts :profile-instructions)
                            :custom-system (plist-get opts :custom-system)))
                     prefix-names names
                     prefix-cost (che-loop--call kernel 'context 'prefix-cost #'che-context-prefix-cost prefix tools))
               (setf (che-run-frozen-prefix-hash run) (plist-get prefix :sha256)))))
         (dispatch-step ()
           (condition-case step-err
               (let* ((tools (che-tools-list registry))
                      (ctx-opts (list :cwd cwd :profile profile
                                      :mode (if session (che-session-approve-mode session) 'default)
                                      :git-branch (plist-get opts :git-branch)))
                      (messages
                       (progn
                         ;; Plugins may have changed while a summary was pending.
                         (prepare-prefix tools)
                         (if session
                             (che-loop--call kernel 'context 'assemble #'che-context-assemble-messages
                              session (plist-put ctx-opts :prefix prefix))
                           (list (list (cons 'role "system")
                                       (cons 'content (plist-get prefix :system)))
                                 (list (cons 'role "user")
                                       (cons 'content prompt))))))
                      (req (list :provider provider
                               :model model
                               :api-key (plist-get opts :api-key)
                               :base-url (plist-get opts :base-url)
                               :protocol (plist-get opts :protocol)
                               :messages messages
                               :tools tools
                               :cwd cwd
                               :session-id (and session (che-session-id session))
                               :temperature (plist-get opts :temperature)
                               :reasoning-effort (or (plist-get opts :reasoning-effort)
                                                     (che-llm-model-default-effort model provider))
                               :thinking-budget (plist-get opts :thinking-budget)
                               :max-tokens (plist-get opts :max-tokens)
                               :first-byte-timeout (plist-get opts :first-byte-timeout)
                               :idle-timeout (plist-get opts :idle-timeout))))
               (che-loop--emit opts (list :type 'step_start :step step-idx))
               (setq active-stream
                     (che-loop--call kernel 'llm 'stream #'che-llm-stream
                      req
                      (list
                       :on-thinking (lambda (chunk)
                                      (che-loop--emit opts (list :type 'thinking_delta
                                                                 :step step-idx :text chunk)))
                       :on-text (lambda (chunk)
                                  (che-loop--emit opts (list :type 'text_delta
                                                             :step step-idx :text chunk)))
                       :on-done
                       (lambda (resp)
                         (setq active-stream nil
                               consecutive-retries 0)
                         (let* ((txt (or (plist-get resp :text) ""))
                                (th (or (plist-get resp :thinking) ""))
                                (th-sig (plist-get resp :thinking-signature))
                                (th-ms (or (plist-get resp :thinking-ms) 0))
                                (th-chars (or (plist-get resp :thinking-chars) 0))
                                (tcs (plist-get resp :tool-calls))
                                (u (or (plist-get resp :usage) (che-usage-create)))
                                (distinct-tools (delete-dups (mapcar #'che-tool-call-name tcs)))
                                (sm (che-step-metrics-create
                                     :step step-idx
                                     :ttft-ms (or (plist-get resp :ttft-ms) 0)
                                     :duration-ms (or (plist-get resp :elapsed-ms) 0)
                                     :llm-stream-ms (or (plist-get resp :elapsed-ms) 0)
                                     :thinking-ms th-ms
                                     :thinking-chars th-chars
                                     :thinking-blocks (if (string-empty-p th) 0 1)
                                     :tool-call-count (length tcs)
                                     :tool-kind-count (length distinct-tools)
                                     :usage u)))
                           (setq total-thinking-ms (+ total-thinking-ms th-ms)
                                 total-thinking-chars (+ total-thinking-chars th-chars)
                                 latest-input-tokens (che-usage-input u))
                           (unless (string-empty-p txt)
                             (setq last-answer txt))
                           (che-telemetry-record-step collector sm)
                           (when session
                             (let ((pl (list (cons 'text txt)
                                             (cons 'usage (che-types-usage-to-alist u)))))
                               (unless (string-empty-p th)
                                 (push (cons 'thinking th) pl))
                               (when (and (stringp th-sig) (not (string-empty-p th-sig)))
                                 (push (cons 'thinking_signature th-sig) pl))
                               (when tcs
                                 (push (cons 'tool_calls (che-loop--encode-tool-calls tcs)) pl))
                               (che-loop--call kernel 'session 'append #'che-session-append session 'assistant pl)))
                           (che-loop--emit opts (list :type 'step_done :step step-idx :metrics sm))
                           (if (and tcs (not finished) (not aborted))
                               (progn
                                 ;; Budget at first publication, never rewrite older turns.
                                 (setq inline-limit
                                       (max 512 (/ (max 0 (- context-window prefix-cost))
                                                   (* 3 (length tcs)))))
                                 (run-batches (che-loop--partition-calls tcs registry)))
                             (funcall finish-run-fn 'done))))
                       :on-error
                       (lambda (err)
                         (setq active-stream nil)
                         (if (and (not finished) (not aborted)
                                  (che-loop--transient-error-p err)
                                  (< consecutive-retries che-loop-max-sse-retries))
                             (let* ((exp-delay (* che-loop-retry-base-sec
                                                  (expt 2 consecutive-retries)))
                                    (jitter (+ 0.8 (* 0.4 (/ (random 100) 100.0))))
                                    (ra (plist-get err :retry-after))
                                    (delay (min 30.0
                                                (max (if (and (numberp ra) (>= ra 0)) ra 0.0)
                                                     (* exp-delay jitter)))))
                               (setq consecutive-retries (1+ consecutive-retries)
                                     step-idx (1- step-idx))
                               (che-loop--emit opts (list :type 'stream_retry
                                                          :attempt consecutive-retries
                                                          :delay delay :error err))
                               (setq retry-timer
                                     (che-host-timer-after delay (lambda () (funcall step-runner)))))
                           (funcall finish-run-fn 'error (or (plist-get err :message)
                                                             (format "%S" err)))))))))
             (error
              (funcall finish-run-fn 'error (error-message-string step-err)))))
         (run-step ()
           (cond
            ((or finished aborted) (funcall finish-run-fn 'cancelled "Aborted"))
            ((>= step-idx max-steps)
             (funcall finish-run-fn 'max-steps (format "Reached max-steps (%d)" max-steps)))
            (t
             (flush-steering)
             (setq step-idx (1+ step-idx))
             (setf (che-run-step run) step-idx)
             (condition-case err
                 (progn
                   (prepare-prefix (che-tools-list registry))
                   (setq compact-handle
                         (che-loop--call kernel 'context 'compact #'che-context-maybe-compact
                          session
                          (list :context-window context-window :overhead prefix-cost
                                :latest-input-tokens latest-input-tokens
                                :provider provider :model model
                                :api-key (plist-get opts :api-key)
                                :base-url (plist-get opts :base-url)
                                :protocol (plist-get opts :protocol)
                                :stream-fn (when kernel
                                             (lambda (req callbacks)
                                               (che-kernel-call kernel 'llm 'stream req callbacks)))
                                :summarize-fn (plist-get opts :compact-summarize-fn))
                          (lambda (cres)
                            (setq compact-handle nil)
                            (unless (or aborted finished)
                              (if (plist-get cres :stale)
                                  (funcall finish-run-fn 'cancelled "Session changed during compaction")
                                (when (plist-get cres :compacted)
                                  (setq latest-input-tokens 0)
                                  (che-loop--emit opts (list :type 'context_compacted
                                                             :dropped (plist-get cres :dropped)
                                                             :kept (plist-get cres :kept))))
                                (dispatch-step)))))))
               (error (funcall finish-run-fn 'error (error-message-string err))))))))
      (setq finish-run-fn #'finish-run
            step-runner #'run-step)
      (run-step)
      (list :run run
            :abort (lambda ()
                     (unless finished
                       (setq aborted t)
                       (when-let* ((k (plist-get opts :kernel)))
                         (che-kernel-emit k 'run_aborted
                                          (list :session-id (and session (che-session-id session)))))
                       (when batch-timer
                         (che-host-timer-cancel batch-timer)
                         (setq batch-timer nil))
                       (when-let* ((cancel (plist-get compact-handle :cancel)))
                         (funcall cancel))
                       (when active-stream
                         (funcall (plist-get active-stream :cancel)))
                       (dolist (h active-tool-cancels)
                         (when (plist-get h :cancel)
                           (funcall (plist-get h :cancel))))
                       (dolist (kfn run-bg-cancels)
                         (ignore-errors (funcall kfn)))
                       (setq run-bg-cancels nil)
                       (funcall finish-run-fn 'cancelled "Aborted by user")))
            :steer (lambda (text)
                     (setf (che-run-steer-queue run)
                           (append (che-run-steer-queue run) (list text))))
            :follow-up (lambda (text)
                         (setf (che-run-followup-queue run)
                               (append (che-run-followup-queue run) (list text))))
            :status (lambda () (che-run-status run))))))

(defun che-loop-entry ()
  "Return the loop service declaration for the assembly loader."
  (list :name 'loop
        :purpose "Coordinate model turns, approval, execution and cancellation."
        :provides '(loop)
        :requires '(session context telemetry llm policy tools rules skills)
        :activate
        (lambda (fiber)
          (list
           (cons 'loop
                 (lambda (op &rest args)
                   (pcase op
                     ('run
                      (let ((opts (car args)))
                        (che-loop--execute
                         (if (plist-get opts :kernel) opts
                           (cons :kernel (cons (che-fiber-ctx fiber) opts))))))
                     (_ (error "Unknown loop op: %S" op)))))))))

(provide 'che-loop)
;;; che-loop.el ends here
