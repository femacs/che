;;; che-context-compact.el --- 80%/30% automatic context compaction -*- lexical-binding: t; -*-

;;; Commentary:
;; Triggers compaction when estimated context usage reaches 80% of window,
;; retains recent turns (~30% window budget) without splitting tool-call/result
;; pairs, summarizes dropped turns asynchronously via `che-llm-stream', and
;; falls back deterministically if LLM summarization fails.

;;; Code:

(require 'cl-lib)
(require 'che-host)
(require 'che-types)
(require 'che-session)
(require 'che-llm)

(defconst che-context-compact-trigger-ratio 0.80
  "Context window ratio triggering automatic compaction.")

(defconst che-context-compact-target-ratio 0.30
  "Target recent tail budget ratio kept intact during compaction.")

(defun che-context-compact--string-tokens (text)
  "Estimate tokens for TEXT distinguishing CJK (~1.5 ch/tok) vs ASCII (~4 ch/tok)."
  (let ((s (or text ""))
        (cjk 0)
        (ascii 0)
        (i 0)
        (n nil))
    (setq n (length s))
    (while (< i n)
      (if (> (aref s i) 127)
          (setq cjk (1+ cjk))
        (setq ascii (1+ ascii)))
      (setq i (1+ i)))
    (+ (/ (+ (* cjk 2) 2) 3)
       (/ (+ ascii 3) 4))))

(defun che-context-compact--estimate-tokens (entries &optional scale-factor)
  "Estimate token count for session ENTRIES with optional SCALE-FACTOR."
  (let ((tok 0))
    (dolist (e entries)
      (unless (memq (che-session-entry-type e)
                    '(run_summary telemetry mode_change todos header meta label action_trace))
        (setq tok (+ tok (che-context-compact--string-tokens
                          (format "%S" (che-session-entry-payload e)))))))
    (if (and (numberp scale-factor) (> scale-factor 0.0))
        (max tok (truncate (* tok scale-factor)))
      tok)))

(defun che-context-compact--active-slice (entries)
  "Return active slice of ENTRIES from latest compaction's `first_kept_id'.
If null/missing, returns entries strictly after latest compaction."
  (let ((last-comp nil)
        (last-comp-idx -1)
        (idx 0))
    (dolist (e entries)
      (when (eq (che-session-entry-type e) 'compaction)
        (setq last-comp e
              last-comp-idx idx))
      (setq idx (1+ idx)))
    (if (null last-comp)
        entries
      (let* ((pl (che-session-entry-payload last-comp))
             (fkid (or (che-types-alist-get pl 'first_kept_id)
                       (che-types-alist-get pl 'kept_from_id)))
             (tail nil)
             (found nil))
        (when (and (stringp fkid) (not (string-empty-p fkid)))
          (dolist (e entries)
            (when (equal (che-session-entry-id e) fkid)
              (setq found t))
            (when (and found (not (eq (che-session-entry-type e) 'compaction)))
              (push e tail))))
        (if found
            (cons last-comp (nreverse tail))
          (let ((after-tail nil))
            (dolist (e (nthcdr (1+ last-comp-idx) entries))
              (unless (eq (che-session-entry-type e) 'compaction)
                (push e after-tail)))
            (cons last-comp (nreverse after-tail))))))))

(defun che-context-compact-extract-working-set (entries)
  "Extract unique file paths touched by recent tool calls in ENTRIES."
  (let ((files nil))
    (dolist (e entries)
      (when (eq (che-session-entry-type e) 'assistant)
        (when-let* ((tcs (che-types-alist-get (che-session-entry-payload e) 'tool_calls)))
          (dolist (tc (if (vectorp tcs) (append tcs nil) tcs))
            (when (listp tc)
              (let* ((nm (che-types-alist-get tc 'name))
                     (args (che-types-alist-get tc 'arguments))
                     (fp (and (listp args) (che-types-alist-get args 'path))))
                (when (and (member nm '("read" "write" "edit" "apply_patch"))
                           (stringp fp) (not (string-empty-p fp)))
                  (cl-pushnew fp files :test #'equal))))))))
    (nreverse files)))

(defun che-context-compact-extract-working-state (entries)
  "Extract full active working state plist (:files :todos :errors) from ENTRIES."
  (let ((files (che-context-compact-extract-working-set entries))
        (todos nil)
        (errors nil))
    (dolist (e entries)
      (let ((tp (che-session-entry-type e))
            (pl (che-session-entry-payload e)))
        (pcase tp
          ('todos
           (let ((raw-items (che-types-alist-get pl 'items)))
             (setq todos nil)
             (dolist (it (if (vectorp raw-items) (append raw-items nil) raw-items))
               (when (listp it)
                 (let ((st (format "%s" (or (che-types-alist-get it 'status) "pending")))
                       (txt (or (che-types-alist-get it 'text)
                                (che-types-alist-get it 'title) "")))
                   (unless (member (downcase st) '("done" "completed" "cancelled"))
                     (push (format "[%s] %s" st txt) todos)))))))
          ('assistant
           (when-let* ((tcs (che-types-alist-get pl 'tool_calls)))
             (dolist (tc (if (vectorp tcs) (append tcs nil) tcs))
               (when (and (listp tc) (equal (che-types-alist-get tc 'name) "todo"))
                 (let* ((args (che-types-alist-get tc 'arguments))
                        (raw-items (and (listp args) (che-types-alist-get args 'items))))
                   (when raw-items
                     (setq todos nil)
                     (dolist (it (if (vectorp raw-items) (append raw-items nil) raw-items))
                       (when (listp it)
                         (let ((st (format "%s" (or (che-types-alist-get it 'status) "pending")))
                               (txt (or (che-types-alist-get it 'text)
                                        (che-types-alist-get it 'content)
                                        (che-types-alist-get it 'title) "")))
                           (unless (member (downcase st) '("done" "completed" "cancelled"))
                             (push (format "[%s] %s" st txt) todos)))))))))))
          ('tool_result
           (let ((ok (che-types-alist-get pl 'ok)))
             (when (or (null ok) (eq ok :false))
               (let* ((nm (or (che-types-alist-get pl 'name) "tool"))
                      (ct (or (che-types-alist-get pl 'content) ""))
                      (snip (if (> (length ct) 120) (concat (substring ct 0 117) "...") ct)))
                 (push (format "%s: %s" nm snip) errors))))))))
    (list :files files
          :todos (nreverse todos)
          :errors (cl-subseq (nreverse errors) 0 (min 5 (length errors))))))

(defun che-context-compact-needed-p (session context-window &optional latest-input-tokens)
  "Return non-nil when SESSION active entries reach 80% of CONTEXT-WINDOW.
Calibrates with LATEST-INPUT-TOKENS plus delta entries since last reply."
  (let* ((win (max 2048 (or context-window 128000)))
         (active (che-context-compact--active-slice (che-session-entries session)))
         (local-est (che-context-compact--estimate-tokens active))
         (calibrated
          (if (and (integerp latest-input-tokens) (> latest-input-tokens 0))
              (let ((delta nil))
                (dolist (e (reverse active))
                  (if (eq (che-session-entry-type e) 'assistant)
                      (setq delta (or delta :stop))
                    (unless (eq delta :stop)
                      (push e delta))))
                (setq delta (if (eq delta :stop) nil delta))
                (+ latest-input-tokens (che-context-compact--estimate-tokens delta)))
            0))
         (est (max calibrated local-est)))
    (>= est (truncate (* win che-context-compact-trigger-ratio)))))

(defun che-context-compact--safe-cut-index (entries keep-budget)
  "Find split index preserving ~KEEP-BUDGET without splitting tool pairs."
  (let* ((n (length entries))
         (idx (1- n))
         (acc-tok 0)
         (cut n))
    (while (>= idx 0)
      (let* ((e (nth idx entries))
             (tok (che-context-compact--string-tokens
                   (format "%S" (che-session-entry-payload e)))))
        (when (and (< idx (1- n)) (> (+ acc-tok tok) keep-budget))
          (setq cut (1+ idx))
          (setq idx -1))
        (when (>= idx 0)
          (setq acc-tok (+ acc-tok tok)
                cut idx
                idx (1- idx)))))
    ;; Advance past orphan tool_result or compaction entries.
    (while (and (< cut n)
                (memq (che-session-entry-type (nth cut entries)) '(tool_result compaction)))
      (setq cut (1+ cut)))
    ;; If assistant+tool_calls fell right before cut, pull cut forward.
    (when (and (> cut 0) (< cut n))
      (let ((prev (nth (1- cut) entries)))
        (when (and (eq (che-session-entry-type prev) 'assistant)
                   (che-types-alist-get (che-session-entry-payload prev) 'tool_calls))
          (setq cut (1- cut)))))
    cut))

(defun che-context-compact-fallback-summary (dropped-entries)
  "Deterministic extractive fallback summary preserving active working set."
  (let* ((wstate (che-context-compact-extract-working-state dropped-entries))
         (active-files (plist-get wstate :files))
         (active-todos (plist-get wstate :todos))
         (recent-errors (plist-get wstate :errors))
         (users nil)
         (tools nil)
         (last-assistant nil))
    (dolist (e dropped-entries)
      (let ((tp (che-session-entry-type e))
            (pl (che-session-entry-payload e)))
        (pcase tp
          ('user
           (let ((txt (or (che-types-alist-get pl 'text)
                          (che-types-alist-get pl 'content) "")))
             (push (if (> (length txt) 140) (concat (substring txt 0 140) "...") txt) users)))
          ('assistant
           (let ((txt (or (che-types-alist-get pl 'text) "")))
             (unless (string-empty-p txt)
               (setq last-assistant (if (> (length txt) 180)
                                        (concat (substring txt 0 180) "...")
                                      txt))))
           (when-let* ((tcs (che-types-alist-get pl 'tool_calls)))
             (dolist (tc (if (vectorp tcs) (append tcs nil) tcs))
               (when-let* ((nm (che-types-alist-get tc 'name)))
                 (cl-pushnew nm tools :test #'equal)))))
          ('compaction
           (when-let* ((old-s (che-types-alist-get pl 'summary)))
             (push old-s users))))))
    (concat
     "Auto-compacted summary (deterministic fallback):\n"
     (format "- Dropped %d earlier entries.\n" (length dropped-entries))
     (when users
       (format "- Prior requests:\n  * %s\n"
               (string-join (nreverse (cl-subseq users 0 (min 5 (length users)))) "\n  * ")))
     (when active-files
       (format "- Active working set: %s\n"
               (string-join (cl-subseq active-files 0 (min 20 (length active-files))) ", ")))
     (when active-todos
       (format "- Open todos: %s\n"
               (string-join (cl-subseq active-todos 0 (min 10 (length active-todos))) "; ")))
     (when recent-errors
       (format "- Recent tool errors: %s\n"
               (string-join recent-errors " | ")))
     (when tools
       (format "- Tools used: %s\n" (string-join (sort tools #'string<) ", ")))
     (when last-assistant
       (format "- Latest prior note: %s" last-assistant)))))

(defun che-context-branch-summary (entries)
  "Produce concise summary of a discarded branch's ENTRIES before switching."
  (let ((files (che-context-compact-extract-working-set entries))
        (reqs nil))
    (dolist (e entries)
      (when (eq (che-session-entry-type e) 'user)
        (let ((txt (or (che-types-alist-get (che-session-entry-payload e) 'text) "")))
          (unless (string-empty-p txt)
            (push (if (> (length txt) 100) (concat (substring txt 0 100) "...") txt) reqs)))))
    (format "Branch summary (%d entries)%s%s"
            (length entries)
            (if reqs (format "\n- Requests: %s" (string-join (nreverse (cl-subseq reqs 0 (min 3 (length reqs)))) " | ")) "")
            (if files (format "\n- Files touched: %s" (string-join files ", ")) ""))))

(defun che-context-compact-run (session opts done-fn)
  "Compact SESSION older turns with zero entry duplication on disk.
Appends one `compaction' entry storing `first_kept_id' and `active_files'.
Never re-appends kept entries into `events.jsonl'."
  (let* ((start-after-compact (che-context-compact--active-slice (che-session-entries session)))
         (win (max 2048 (or (plist-get opts :context-window) 128000)))
         (keep-budget (truncate (* win che-context-compact-target-ratio)))
         (cut (che-context-compact--safe-cut-index start-after-compact keep-budget)))
    (if (<= cut 1)
        (funcall done-fn (list :compacted nil :dropped 0 :kept (length start-after-compact)))
      (let* ((dropped (cl-subseq start-after-compact 0 cut))
             (kept (nthcdr cut start-after-compact))
             (first-kept-id (and kept (che-session-entry-id (car kept))))
             (anchor-id (che-session-entry-id (car (last dropped))))
             (active-files (che-context-compact-extract-working-set
                            (append dropped kept)))
             (commit
              (lambda (summary fallback-p)
                (che-session-append
                 session 'compaction
                 (list (cons 'summary summary)
                       (cons 'dropped_count (length dropped))
                       (cons 'kept_count (length kept))
                       (cons 'first_kept_id (or first-kept-id :null))
                       (cons 'kept_from_id (or first-kept-id :null))
                       (cons 'active_files (vconcat active-files))
                       (cons 'anchor_id anchor-id)
                       (cons 'fallback (if fallback-p t :false))))
                ;; Zero duplication: do NOT re-append kept entries!
                (funcall done-fn
                         (list :compacted t
                               :summary summary
                               :first-kept-id first-kept-id
                               :active-files active-files
                               :dropped (length dropped)
                               :kept (length kept)
                               :fallback fallback-p)))))
        (let ((digest-input
               (mapconcat
                (lambda (e)
                  (format "[%s] %s"
                          (che-session-entry-type e)
                          (let ((s (che-host-json-encode
                                    (or (che-session-entry-payload e)
                                        (che-host-empty-object)))))
                            (if (> (length s) 500) (concat (substring s 0 500) "...") s))))
                dropped "\n")))
          (if-let* ((custom-sum (plist-get opts :summarize-fn)))
              (funcall custom-sum digest-input
                       (lambda (res)
                         (if (and (stringp res) (not (string-empty-p (string-trim res))))
                             (funcall commit (string-trim res) nil)
                           (funcall commit (che-context-compact-fallback-summary dropped) t))))
            (che-llm-stream
             (list :provider (or (plist-get opts :provider) "openai")
                   :model (plist-get opts :model)
                   :api-key (plist-get opts :api-key)
                   :base-url (plist-get opts :base-url)
                   :protocol (plist-get opts :protocol)
                   :messages
                   (list (list (cons 'role "system")
                               (cons 'content "Summarize the conversation concisely preserving decisions, file paths, open tasks, and errors."))
                         (list (cons 'role "user")
                               (cons 'content digest-input))))
             (list
              :on-done (lambda (resp)
                         (let ((txt (string-trim (or (plist-get resp :text) ""))))
                           (if (string-empty-p txt)
                               (funcall commit (che-context-compact-fallback-summary dropped) t)
                             (funcall commit txt nil))))
              :on-error (lambda (_err)
                          (funcall commit (che-context-compact-fallback-summary dropped) t))))))))))

(provide 'che-context-compact)
;;; che-context-compact.el ends here
