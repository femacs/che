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

(defun che-context-compact--estimate-tokens (entries)
  "Estimate approximate token count for session ENTRIES list (~4 chars/token)."
  (let ((chars 0))
    (dolist (e entries)
      (unless (memq (che-session-entry-type e)
                    '(run_summary telemetry mode_change todos header meta label action_trace))
        (setq chars (+ chars (length (format "%S" (che-session-entry-payload e)))))))
    (/ (+ chars 3) 4)))

(defun che-context-compact-needed-p (session context-window &optional latest-input-tokens)
  "Return non-nil when SESSION active entries reach 80% of CONTEXT-WINDOW."
  (let* ((win (max 2048 (or context-window 128000)))
         (est (max (or latest-input-tokens 0)
                   (che-context-compact--estimate-tokens (che-session-entries session)))))
    (>= est (truncate (* win che-context-compact-trigger-ratio)))))

(defun che-context-compact--safe-cut-index (entries keep-budget)
  "Find split index preserving ~KEEP-BUDGET without splitting tool pairs."
  (let* ((n (length entries))
         (idx (1- n))
         (acc-tok 0)
         (cut n))
    (while (>= idx 0)
      (let* ((e (nth idx entries))
             (tok (/ (+ (length (format "%S" (che-session-entry-payload e))) 3) 4)))
        (when (and (< idx (1- n)) (> (+ acc-tok tok) keep-budget))
          (setq cut (1+ idx))
          (setq idx -1))
        (when (>= idx 0)
          (setq acc-tok (+ acc-tok tok)
                cut idx
                idx (1- idx)))))
    ;; Advance or back up cut so we never begin kept tail on an orphan tool_result.
    (while (and (< cut n)
                (memq (che-session-entry-type (nth cut entries)) '(tool_result compaction)))
      (setq cut (1+ cut)))
    ;; If we have assistant+tool_calls before cut whose tool_results fell after cut, pull cut forward.
    (when (and (> cut 0) (< cut n))
      (let ((prev (nth (1- cut) entries)))
        (when (and (eq (che-session-entry-type prev) 'assistant)
                   (che-types-alist-get (che-session-entry-payload prev) 'tool_calls))
          (setq cut (1- cut)))))
    cut))

(defun che-context-compact-fallback-summary (dropped-entries)
  "Deterministic extractive fallback summary from DROPPED-ENTRIES."
  (let ((users nil)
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
     (when tools
       (format "- Tools used: %s\n" (string-join (sort tools #'string<) ", ")))
     (when last-assistant
       (format "- Latest prior note: %s" last-assistant)))))

(defun che-context-compact-run (session opts done-fn)
  "Compact SESSION older turns targeting 30% retention and call DONE-FN.
OPTS keys: :context-window :provider :model :api-key :base-url :protocol
:summarize-fn. DONE-FN gets (:compacted :summary :dropped :kept :fallback)."
  (let* ((entries (che-session-entries session))
         (start-after-compact
          (let ((last-ci nil) (i 0))
            (dolist (e entries)
              (when (eq (che-session-entry-type e) 'compaction) (setq last-ci i))
              (setq i (1+ i)))
            (if last-ci (nthcdr last-ci entries) entries)))
         (win (max 2048 (or (plist-get opts :context-window) 128000)))
         (keep-budget (truncate (* win che-context-compact-target-ratio)))
         (cut (che-context-compact--safe-cut-index start-after-compact keep-budget)))
    (if (<= cut 1)
        (funcall done-fn (list :compacted nil :dropped 0 :kept (length start-after-compact)))
      (let* ((dropped (cl-subseq start-after-compact 0 cut))
             (kept (nthcdr cut start-after-compact))
             (anchor-id (che-session-entry-id (car (last dropped))))
             (commit
              (lambda (summary fallback-p)
                (che-session-append
                 session 'compaction
                 (list (cons 'summary summary)
                       (cons 'dropped_count (length dropped))
                       (cons 'kept_count (length kept))
                       (cons 'kept_from_id (che-session-entry-id (car kept)))
                       (cons 'anchor_id anchor-id)
                       (cons 'fallback (if fallback-p t :false))))
                ;; Append kept entries after compaction boundary on active branch.
                (dolist (k kept)
                  (unless (eq (che-session-entry-type k) 'compaction)
                    (che-session-append session (che-session-entry-type k)
                                        (che-session-entry-payload k))))
                (funcall done-fn
                         (list :compacted t
                               :summary summary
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
