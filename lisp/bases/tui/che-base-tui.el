;;; che-base-tui.el --- Double-buffered UTF-8/CJK interactive terminal UI -*- lexical-binding: t; -*-

;;; Commentary:
;; Non-blocking double-buffered TUI base with UTF-8/CJK display-width slicing,
;; synchronized frame diff rendering, slash commands (/copy, /files, /steps,
;; /logs, /expand, /mode, /quit), and async clipboard + OSC 52 copy.

;;; Code:

(require 'cl-lib)
(require 'che-host)
(require 'che-types)
(require 'che-session)
(require 'che-telemetry)
(require 'che-markdown)
(require 'che-policy)
(require 'che-rules)
(require 'che-skills)
(require 'che-context)
(require 'che-llm)
(require 'che-loop)

(cl-defstruct che-tui-state
  (runtime nil)
  (session nil)
  (cols 80)
  (rows 24)
  (input "")
  (cursor 0)
  (history nil)
  (history-idx -1)
  (history-stash "")
  (messages nil)
  (streaming-text "")
  (streaming-thinking "")
  (stream-stable-len 0)
  (stream-stable-ansi "")
  (active-tools nil)
  (pending-approval nil)
  (reasoning-effort nil)
  (status-line "ready")
  (expanded-p nil)
  (prev-frame nil)
  (active-run nil)
  (last-answer "")
  (last-summary nil)
  (step-history nil)
  (stdin-handle nil)
  (quit-p nil)
  (dirty-p t))

(defun che-base-tui-char-width (ch)
  "Return terminal column width (0, 1, or 2) for Unicode scalar CH."
  (condition-case nil
      (max 0 (char-width ch))
    (error
     (if (or (<= #x1100 ch #x115F)
             (<= #x2E80 ch #x9FFF)
             (<= #xAC00 ch #xD7AF)
             (<= #xF900 ch #xFAFF)
             (<= #xFF01 ch #xFF60)
             (<= #xFFE0 ch #xFFE6))
         2
       1))))

(defun che-base-tui-display-width (str)
  "Compute visible column width of STR, ignoring ANSI escapes."
  (let ((clean (replace-regexp-in-string
                "\033\\[[0-9;?]*[A-Za-z]\\|\033\\][^\007\033]*\\(?:\007\\|\033\\\\\\)"
                "" (or str "")))
        (w 0)
        (i 0))
    (while (< i (length clean))
      (setq w (+ w (che-base-tui-char-width (aref clean i)))
            i (1+ i)))
    w))

(defun che-base-tui-truncate-width (str max-cols)
  "Truncate plain STR to fit within MAX-COLS terminal columns."
  (let ((w 0)
        (i 0)
        (len (length str))
        (out nil))
    (while (and (< i len) (<= (+ w (che-base-tui-char-width (aref str i))) max-cols))
      (let ((ch (aref str i)))
        (setq w (+ w (che-base-tui-char-width ch)))
        (push ch out)
        (setq i (1+ i))))
    (apply #'string (nreverse out))))

(defun che-base-tui-wrap-line (line cols)
  "Wrap single text LINE softly to terminal width COLS."
  (let ((width (max 10 cols)))
    (if (<= (che-base-tui-display-width line) width)
        (list line)
      (let ((clean (replace-regexp-in-string "\033\\[[0-9;?]*[A-Za-z]" "" line))
            (chunks nil)
            (pos 0)
            (len nil))
        (setq len (length clean))
        (while (< pos len)
          (let ((slice (che-base-tui-truncate-width (substring clean pos) width)))
            (if (string-empty-p slice)
                (setq pos len)
              (push slice chunks)
              (setq pos (+ pos (length slice))))))
        (or (nreverse chunks) (list ""))))))

(defun che-base-tui-render-lines (state)
  "Render complete virtual screen vector of strings for TUI STATE."
  (let* ((cols (max 20 (che-tui-state-cols state)))
         (rows (max 8 (che-tui-state-rows state)))
         (sess (che-tui-state-session state))
         (mode (if sess (che-session-approve-mode sess) 'default))
         (header (che-base-tui-truncate-width
                  (format "\033[1;36mche\033[0m | mode:%s | %s | /copy /files /steps /logs /expand /quit"
                          mode (che-tui-state-status-line state))
                  cols))
         (body-lines nil))
    (dolist (m (reverse (che-tui-state-messages state)))
      (let ((role (car m))
            (txt (cdr m)))
        (push (if (eq role 'user)
                  (format "\033[1;32m> %s\033[0m" txt)
                (che-markdown-render-ansi txt (max 24 (- cols 2))))
              body-lines)))
    (when (and (che-tui-state-expanded-p state)
               (not (string-empty-p (che-tui-state-streaming-thinking state))))
      (push (format "\033[2m[thinking]\n%s\033[0m"
                    (che-tui-state-streaming-thinking state))
            body-lines))
    ;; Active tool progress indicator
    (when-let* ((tools (che-tui-state-active-tools state)))
      (dolist (item (reverse tools))
        (let* ((pl (cdr item))
               (out-tail (plist-get pl :tail)))
          (push (format "\033[36m◆ %s\033[0m %s"
                        (or (plist-get pl :name) "tool")
                        (or (plist-get pl :detail) "..."))
                body-lines)
          (when (and (stringp out-tail) (not (string-empty-p out-tail)))
            (push (format "\033[2m  %s\033[0m"
                          (che-base-tui-truncate-width
                           (replace-regexp-in-string "[\r\n]+" " " out-tail)
                           (max 16 (- cols 4))))
                  body-lines)))))
    ;; Incremental streaming Markdown (cached finalized prefix + active tail)
    (let ((live (che-tui-state-streaming-text state))
          (md-w (max 24 (- cols 2))))
      (unless (string-empty-p live)
        (let* ((st-len (min (length live) (che-tui-state-stream-stable-len state)))
               (new-st (che-markdown-stable-prefix-length live)))
          (when (> new-st st-len)
            (setf (che-tui-state-stream-stable-ansi state)
                  (concat (che-tui-state-stream-stable-ansi state)
                          (che-markdown-render-ansi (substring live st-len new-st) md-w))
                  (che-tui-state-stream-stable-len state) new-st
                  st-len new-st))
          (let ((tail (if (< st-len (length live))
                          (che-markdown-render-ansi (substring live st-len) md-w)
                        "")))
            (push (concat (che-tui-state-stream-stable-ansi state) tail) body-lines)))))
    ;; Pending interactive approval prompt bar
    (when-let* ((pend (che-tui-state-pending-approval state)))
      (push (format "\033[1;33m[APPROVE?] %s %s  -->  [y] allow  [a] session  [n] deny\033[0m"
                    (or (plist-get pend :tool) "tool")
                    (or (plist-get pend :detail) ""))
            body-lines))
    (when-let* ((sum (che-tui-state-last-summary state)))
      (let ((input (che-telemetry-input-report sum)))
        (push (format "\033[2m[steps=%d elapsed=%.2fs tools=%d %s]\033[0m"
                      (or (che-types-alist-get sum 'steps) 0)
                      (/ (or (che-types-alist-get sum 'total_duration_ms) 0) 1000.0)
                      (or (che-types-alist-get sum 'tool_call_count) 0)
                      input)
              body-lines)))
    (let* ((wrapped
            (apply #'append
                   (mapcar (lambda (blk)
                             (apply #'append
                                    (mapcar (lambda (ln) (che-base-tui-wrap-line ln cols))
                                            (split-string blk "\n"))))
                           body-lines)))
           (inp-lines (split-string (che-tui-state-input state) "\n"))
           (prompt-rows (max 1 (min 4 (length inp-lines))))
           (body-budget (max 1 (- rows (+ 2 prompt-rows))))
           (visible (if (> (length wrapped) body-budget)
                        (nthcdr (- (length wrapped) body-budget) wrapped)
                      wrapped))
           (padded (append visible
                           (make-list (max 0 (- body-budget (length visible))) "")))
           (sep (make-string (min cols 120) ?-))
           (tail-inp (if (> (length inp-lines) prompt-rows)
                         (nthcdr (- (length inp-lines) prompt-rows) inp-lines)
                       inp-lines))
           (prompt-lines
            (let ((idx 0))
              (mapcar (lambda (ln)
                        (let ((pfx (if (= idx 0) "\033[1mche>\033[0m " "   > ")))
                          (setq idx (1+ idx))
                          (che-base-tui-truncate-width (concat pfx ln) cols)))
                      tail-inp))))
      (vconcat (cons header (append padded (cons sep prompt-lines)))))))

(defun che-base-tui-diff-frames (prev-vec next-vec)
  "Compute minimal synchronized ANSI escape updating PREV-VEC to NEXT-VEC."
  (let ((n (length next-vec))
        (out (list "\033[?2026h"))
        (changed nil))
    (dotimes (i n)
      (let ((new-ln (aref next-vec i))
            (old-ln (when (and prev-vec (< i (length prev-vec)))
                      (aref prev-vec i))))
        (unless (and old-ln (string= old-ln new-ln))
          (setq changed t)
          (push (format "\033[%d;1H\033[2K%s" (1+ i) new-ln) out))))
    (push "\033[?2026l" out)
    (if changed (apply #'concat (nreverse out)) "")))

(defun che-base-tui-handle-slash-command (state cmd-line)
  "Execute slash command CMD-LINE against TUI STATE."
  (let* ((trimmed (string-trim cmd-line))
         (parts (split-string trimmed " " t))
         (cmd (car parts))
         (arg (cadr parts))
         (rt (che-tui-state-runtime state))
         (sess (che-tui-state-session state)))
    (pcase cmd
      ((or "/quit" "/exit")
       (setf (che-tui-state-quit-p state) t)
       t)
      ("/expand"
       (setf (che-tui-state-expanded-p state) (not (che-tui-state-expanded-p state)))
       (setf (che-tui-state-status-line state)
             (if (che-tui-state-expanded-p state) "details:expanded" "details:compact"))
       (setf (che-tui-state-dirty-p state) t)
       t)
      ("/copy"
       (let ((ans (che-tui-state-last-answer state)))
         (if (string-empty-p ans)
             (setf (che-tui-state-status-line state) "nothing to copy")
           (che-host-clipboard-write
            ans
            (lambda (ok)
              (setf (che-tui-state-status-line state)
                    (if ok (format "copied %d chars" (length ans)) "copy failed"))
              (setf (che-tui-state-dirty-p state) t))
            t)))
       (setf (che-tui-state-dirty-p state) t)
       t)
      ("/files"
       (let* ((sum (che-tui-state-last-summary state))
              (raw-files (and sum (che-types-alist-get sum 'files_changed)))
              (files (if (vectorp raw-files) (append raw-files nil) raw-files))
              (added (cl-loop for f in files sum (or (che-types-alist-get f 'added) 0)))
              (removed (cl-loop for f in files sum (or (che-types-alist-get f 'removed) 0))))
         (push (cons 'system
                     (concat
                      (when-let* ((report (che-telemetry-diff-report sum)))
                        (concat report "\n"))
                      (when-let* ((report (che-telemetry-workspace-report sum)))
                        (concat report "\n"))
                      (if files
                         (format "File tools (+%d -%d, excluding shell changes):\n- %s"
                                 added removed
                                 (mapconcat (lambda (f)
                                              (format "%s +%d -%d %s"
                                                      (or (che-types-alist-get f 'op) "update")
                                                      (or (che-types-alist-get f 'added) 0)
                                                      (or (che-types-alist-get f 'removed) 0)
                                                      (che-types-alist-get f 'path)))
                                            files "\n- "))
                       "No file tool edits recorded. Shell changes are excluded.")))
               (che-tui-state-messages state))
         (setf (che-tui-state-dirty-p state) t))
       t)
      ("/steps"
       (let ((steps (reverse (che-tui-state-step-history state))))
         (when-let* ((report (che-telemetry-command-report (che-tui-state-last-summary state))))
           (push (cons 'system report) (che-tui-state-messages state)))
         (push (cons 'system
                     (if steps
                         (mapconcat
                          (lambda (sm)
                            (format "Step %d: %.2fs ttft=%dms think=%dms (%dch) tools=%d (%d kinds)"
                                    (che-step-metrics-step sm)
                                    (/ (che-step-metrics-duration-ms sm) 1000.0)
                                    (che-step-metrics-ttft-ms sm)
                                    (che-step-metrics-thinking-ms sm)
                                    (che-step-metrics-thinking-chars sm)
                                    (che-step-metrics-tool-call-count sm)
                                    (che-step-metrics-tool-kind-count sm)))
                          steps "\n")
                       "No step metrics recorded yet."))
               (che-tui-state-messages state))
         (setf (che-tui-state-dirty-p state) t))
       t)
      ("/logs"
       (let ((entries (che-telemetry-query (plist-get rt :profile) '(:limit 10)
                                           (plist-get rt :root-dir))))
         (push (cons 'system
                     (if entries
                         (mapconcat
                          (lambda (e)
                            (format "%s [%s/%s] %s"
                                    (or (alist-get 'ts e) "")
                                    (or (alist-get 'level e) "")
                                    (or (alist-get 'category e) "")
                                    (or (alist-get 'msg e) "")))
                          entries "\n")
                       "No log entries."))
               (che-tui-state-messages state))
         (setf (che-tui-state-dirty-p state) t))
       t)
      ("/mode"
       (when (and sess arg)
         (setf (che-session-approve-mode sess) (che-policy-normalize-mode arg))
         (setf (che-tui-state-status-line state)
               (format "mode -> %s" (che-session-approve-mode sess)))
         (setf (che-tui-state-dirty-p state) t))
       t)
      ("/model"
       (when (and sess arg)
         (setf (che-session-model sess) arg)
         (setf (che-tui-state-status-line state) (format "model -> %s" arg))
         (setf (che-tui-state-dirty-p state) t))
       t)
      ("/effort"
       (when arg
         (setf (che-tui-state-reasoning-effort state) (if (string= arg "off") nil arg))
         (setf (che-tui-state-status-line state)
               (format "effort -> %s" (or (che-tui-state-reasoning-effort state) "off")))
         (setf (che-tui-state-dirty-p state) t))
       t)
      ("/clear"
       (setf (che-tui-state-messages state) nil
             (che-tui-state-streaming-text state) ""
             (che-tui-state-streaming-thinking state) ""
             (che-tui-state-stream-stable-len state) 0
             (che-tui-state-stream-stable-ansi state) ""
             (che-tui-state-active-tools state) nil
             (che-tui-state-status-line state) "cleared"
             (che-tui-state-dirty-p state) t)
       t)
      ("/compact"
       (if (not sess)
           (setf (che-tui-state-status-line state) "no session to compact")
         (let ((win (che-llm-model-context-window
                     (che-session-model sess)
                     (che-session-provider sess))))
           (che-context-compact-run
            sess
            (list :context-window win
                  :summarize-fn (lambda (_d cb) (funcall cb nil)))
            (lambda (res)
              (setf (che-tui-state-status-line state)
                    (if (plist-get res :compacted)
                        (format "compacted (dropped %d, kept %d)"
                                (or (plist-get res :dropped) 0)
                                (or (plist-get res :kept) 0))
                      "nothing to compact"))
              (setf (che-tui-state-dirty-p state) t)))))
       (setf (che-tui-state-dirty-p state) t)
       t)
      ("/branch"
       (if (not sess)
           (setf (che-tui-state-status-line state) "no session to branch")
         (let* ((entries (che-session-entries sess))
                (last-e (car (last entries)))
                (leaf (and last-e (che-session-entry-id last-e))))
           (push (cons 'system
                       (format "Branching at leaf %s (entries=%d)"
                               (or leaf "root")
                               (length entries)))
                 (che-tui-state-messages state))
           (setf (che-tui-state-status-line state)
                 (format "branch leaf=%s" (or leaf "root"))
                 (che-tui-state-dirty-p state) t)))
       t)
      (_ nil))))

(defun che-base-tui--tool-detail (args)
  "Extract concise display detail from tool ARGS alist."
  (let ((d (or (che-types-alist-get args 'path)
               (che-types-alist-get args 'command)
               (che-types-alist-get args 'pattern)
               (che-types-alist-get args 'query)
               (che-types-alist-get args 'url))))
    (if (and (stringp d) (not (string-empty-p d)))
        (if (> (length d) 60) (concat (substring d 0 57) "...") d)
      "")))

(defun che-base-tui--submit-prompt (state text)
  "Submit user prompt TEXT or slash command into TUI STATE."
  (cond
   ((string-empty-p (string-trim text)) nil)
   ((and (string-prefix-p "/" (string-trim text))
         (che-base-tui-handle-slash-command state text))
    nil)
   ((che-tui-state-active-run state)
    (funcall (plist-get (che-tui-state-active-run state) :steer) text)
    (push (cons 'user (concat "[steer] " text)) (che-tui-state-messages state))
    (setf (che-tui-state-dirty-p state) t))
   (t
    (let* ((rt (che-tui-state-runtime state))
           (sess (che-tui-state-session state))
           (cfg (plist-get rt :config))
           (cwd (plist-get rt :cwd))
           (prof (plist-get rt :profile))
           (root-dir (plist-get rt :root-dir)))
      (push text (che-tui-state-history state))
      (setf (che-tui-state-history-idx state) -1
            (che-tui-state-history-stash state) "")
      (push (cons 'user text) (che-tui-state-messages state))
      (setf (che-tui-state-streaming-text state) ""
            (che-tui-state-streaming-thinking state) ""
            (che-tui-state-stream-stable-len state) 0
            (che-tui-state-stream-stable-ansi state) ""
            (che-tui-state-active-tools state) nil
            (che-tui-state-status-line state) "running..."
            (che-tui-state-dirty-p state) t)
      (setf (che-tui-state-active-run state)
            (che-loop-run
             (list :kernel (plist-get rt :kernel)
                   :self-registry (plist-get rt :self-registry)
                   :session sess
                   :prompt text
                   :provider (or (plist-get rt :provider)
                                 (and sess (che-session-provider sess))
                                 (alist-get 'default_provider cfg)
                                 "openai")
                   :model (or (and sess (che-session-model sess))
                              (plist-get rt :model)
                              (alist-get 'default_model cfg))
                   :base-url (or (plist-get rt :base-url)
                                 (che-types-alist-get cfg 'default_base_url))
                   :api-key (or (plist-get rt :api-key)
                                (che-types-alist-get cfg 'default_api_key))
                   :reasoning-effort (or (che-tui-state-reasoning-effort state)
                                         (plist-get rt :reasoning-effort))
                   :context-window (plist-get rt :context-window)
                   :profile prof
                   :cwd cwd
                   :rules (che-rules-load cwd prof nil root-dir)
                   :skills (che-skills-discover cwd prof nil root-dir)
                   :approve-fn (lambda (req reply)
                                 (let* ((tool (or (plist-get req :tool) "tool"))
                                        (detail (che-base-tui--tool-detail (plist-get req :args))))
                                   (setf (che-tui-state-pending-approval state)
                                         (list :req req :reply reply :tool tool :detail detail)
                                         (che-tui-state-status-line state)
                                         (format "approval required: %s" tool)
                                         (che-tui-state-dirty-p state) t)))
                   :on-event (lambda (ev)
                               (pcase (plist-get ev :type)
                                 ('thinking_delta
                                  (setf (che-tui-state-streaming-thinking state)
                                        (concat (che-tui-state-streaming-thinking state)
                                                (plist-get ev :text)))
                                  (setf (che-tui-state-dirty-p state) t))
                                 ('text_delta
                                  (setf (che-tui-state-streaming-text state)
                                        (concat (che-tui-state-streaming-text state)
                                                (plist-get ev :text)))
                                  (setf (che-tui-state-dirty-p state) t))
                                 ('tool_start
                                  (let ((cid (plist-get ev :call-id))
                                        (nm (plist-get ev :name))
                                        (det (che-base-tui--tool-detail (plist-get ev :arguments))))
                                    (push (cons cid (list :name nm :detail det :tail ""))
                                          (che-tui-state-active-tools state))
                                    (setf (che-tui-state-status-line state)
                                          (format "tool: %s" nm)
                                          (che-tui-state-dirty-p state) t)))
                                 ('tool_output_delta
                                  (let* ((cid (plist-get ev :call-id))
                                         (chunk (or (plist-get ev :text) ""))
                                         (slot (cdr (assoc cid (che-tui-state-active-tools state)))))
                                    (when slot
                                      (let* ((combined (concat (or (plist-get slot :tail) "") chunk))
                                             (clipped (if (> (length combined) 120)
                                                          (substring combined (- (length combined) 120))
                                                        combined)))
                                        (plist-put slot :tail clipped)))
                                    (setf (che-tui-state-dirty-p state) t)))
                                 ('tool_done
                                  (let* ((res (plist-get ev :result))
                                         (cid (and res (che-tool-result-call-id res))))
                                    (setf (che-tui-state-active-tools state)
                                          (cl-remove-if (lambda (it) (equal (car it) cid))
                                                        (che-tui-state-active-tools state))
                                          (che-tui-state-dirty-p state) t)))
                                 ('context_compacted
                                  (setf (che-tui-state-status-line state)
                                        (format "compacted (%d->%d)"
                                                (or (plist-get ev :dropped) 0)
                                                (or (plist-get ev :kept) 0))
                                        (che-tui-state-dirty-p state) t))
                                 ('step_done
                                  (push (plist-get ev :metrics)
                                        (che-tui-state-step-history state)))))
                   :on-done (lambda (res)
                              (let ((ans (or (plist-get res :answer) ""))
                                    (err-msg (plist-get res :error)))
                                (setf (che-tui-state-active-run state) nil
                                      (che-tui-state-active-tools state) nil
                                      (che-tui-state-pending-approval state) nil
                                      (che-tui-state-streaming-text state) ""
                                      (che-tui-state-streaming-thinking state) ""
                                      (che-tui-state-stream-stable-len state) 0
                                      (che-tui-state-stream-stable-ansi state) ""
                                      (che-tui-state-last-answer state) ans
                                      (che-tui-state-last-summary state) (plist-get res :summary)
                                      (che-tui-state-status-line state)
                                      (format "ready (%s)" (plist-get res :status))
                                      (che-tui-state-dirty-p state) t)
                                (unless (string-empty-p ans)
                                  (push (cons 'assistant ans)
                                        (che-tui-state-messages state)))
                                (when (and (stringp err-msg) (not (string-empty-p err-msg)))
                                  (push (cons 'system (concat "[error] " err-msg))
                                        (che-tui-state-messages state))))))))))))

(defun che-base-tui--insert-input (state text)
  "Insert TEXT at current cursor position in TUI STATE input buffer."
  (let* ((cur (che-tui-state-input state))
         (pos (max 0 (min (length cur) (che-tui-state-cursor state)))))
    (setf (che-tui-state-input state)
          (concat (substring cur 0 pos) text (substring cur pos))
          (che-tui-state-cursor state) (+ pos (length text))
          (che-tui-state-dirty-p state) t)))

(defun che-base-tui--history-move (state delta)
  "Move prompt history selection by DELTA (-1 older/down? +1 older, -1 newer)."
  (let* ((hist (che-tui-state-history state))
         (len (length hist))
         (idx (che-tui-state-history-idx state))
         (next (+ idx delta)))
    (when (> len 0)
      (cond
       ((and (= idx -1) (> delta 0))
        (setf (che-tui-state-history-stash state) (che-tui-state-input state)
              (che-tui-state-history-idx state) 0
              (che-tui-state-input state) (nth 0 hist)
              (che-tui-state-cursor state) (length (nth 0 hist))
              (che-tui-state-dirty-p state) t))
       ((and (>= next 0) (< next len))
        (let ((txt (nth next hist)))
          (setf (che-tui-state-history-idx state) next
                (che-tui-state-input state) txt
                (che-tui-state-cursor state) (length txt)
                (che-tui-state-dirty-p state) t)))
       ((< next 0)
        (let ((st (che-tui-state-history-stash state)))
          (setf (che-tui-state-history-idx state) -1
                (che-tui-state-input state) st
                (che-tui-state-cursor state) (length st)
                (che-tui-state-dirty-p state) t)))))))

(defun che-base-tui--resolve-approval (state decision)
  "Resolve active pending approval with DECISION (`once', `session', or `deny')."
  (when-let* ((pend (che-tui-state-pending-approval state)))
    (let ((reply (plist-get pend :reply))
          (sess (che-tui-state-session state)))
      (setf (che-tui-state-pending-approval state) nil
            (che-tui-state-dirty-p state) t)
      (pcase decision
        ('once
         (setf (che-tui-state-status-line state) "approved (once)")
         (funcall reply t "user approved once"))
        ('session
         (let ((tool (plist-get pend :tool)))
           (when (and sess tool)
             (che-policy-allow-tool-for-session sess tool))
           (setf (che-tui-state-status-line state)
                 (format "approved %s (session)" (or tool "tool"))))
         (funcall reply t "user approved tool for session"))
        (_
         (setf (che-tui-state-status-line state) "denied")
         (funcall reply nil "user denied"))))))

(defun che-base-tui-handle-key (state chunk)
  "Process raw terminal input CHUNK against TUI STATE."
  (let ((i 0)
        (len (length chunk)))
    (while (< i len)
      (let ((ch (aref chunk i))
            (pend (che-tui-state-pending-approval state)))
        (cond
         ;; Interactive [y/a/n] approval bar intercepts answer keys
         ((and pend (memq ch '(?y ?Y)))
          (che-base-tui--resolve-approval state 'once))
         ((and pend (memq ch '(?a ?A)))
          (che-base-tui--resolve-approval state 'session))
         ((and pend (memq ch '(?n ?N)))
          (che-base-tui--resolve-approval state 'deny))
         ((= ch 3)
          (cond
           (pend (che-base-tui--resolve-approval state 'deny))
           ((che-tui-state-active-run state)
            (funcall (plist-get (che-tui-state-active-run state) :abort)))
           (t (setf (che-tui-state-quit-p state) t))))
         ((= ch 4)
          (setf (che-tui-state-quit-p state) t))
         ((= ch 1) ;; Ctrl-A
          (setf (che-tui-state-cursor state) 0
                (che-tui-state-dirty-p state) t))
         ((= ch 5) ;; Ctrl-E
          (setf (che-tui-state-cursor state) (length (che-tui-state-input state))
                (che-tui-state-dirty-p state) t))
         ((= ch 21) ;; Ctrl-U kill to start
          (let* ((cur (che-tui-state-input state))
                 (pos (max 0 (min (length cur) (che-tui-state-cursor state)))))
            (setf (che-tui-state-input state) (substring cur pos)
                  (che-tui-state-cursor state) 0
                  (che-tui-state-dirty-p state) t)))
         ((= ch 11) ;; Ctrl-K kill to end
          (let* ((cur (che-tui-state-input state))
                 (pos (max 0 (min (length cur) (che-tui-state-cursor state)))))
            (setf (che-tui-state-input state) (substring cur 0 pos)
                  (che-tui-state-dirty-p state) t)))
         ((= ch 23) ;; Ctrl-W kill previous word
          (let* ((cur (che-tui-state-input state))
                 (pos (max 0 (min (length cur) (che-tui-state-cursor state))))
                 (left (substring cur 0 pos))
                 (right (substring cur pos))
                 (trimmed (replace-regexp-in-string "[^ \t\n]+[ \t]*\\'" "" left)))
            (setf (che-tui-state-input state) (concat trimmed right)
                  (che-tui-state-cursor state) (length trimmed)
                  (che-tui-state-dirty-p state) t)))
         ((= ch 9)
          (che-base-tui-handle-slash-command state "/expand"))
         ((or (= ch 127) (= ch 8))
          (let* ((cur (che-tui-state-input state))
                 (pos (max 0 (min (length cur) (che-tui-state-cursor state)))))
            (when (> pos 0)
              (setf (che-tui-state-input state)
                    (concat (substring cur 0 (1- pos)) (substring cur pos))
                    (che-tui-state-cursor state) (1- pos)
                    (che-tui-state-dirty-p state) t))))
         ((or (= ch 13) (= ch 10))
          (let ((txt (che-tui-state-input state)))
            (setf (che-tui-state-input state) ""
                  (che-tui-state-cursor state) 0
                  (che-tui-state-dirty-p state) t)
            (che-base-tui--submit-prompt state txt)))
         ((= ch 27)
          (cond
           ;; ESC+Enter -> insert newline in multiline prompt
           ((and (< (1+ i) len) (memq (aref chunk (1+ i)) '(10 13)))
            (che-base-tui--insert-input state "\n")
            (setq i (1+ i)))
           ;; CSI sequence ESC [ ...
           ((and (< (1+ i) len) (= (aref chunk (1+ i)) ?\[))
            (let ((seq-start (+ i 2))
                  (seq-end (+ i 2)))
              (while (and (< seq-end len) (not (<= ?@ (aref chunk seq-end) ?~)))
                (setq seq-end (1+ seq-end)))
              (when (< seq-end len)
                (let ((params (substring chunk seq-start seq-end))
                      (final (aref chunk seq-end)))
                  (pcase final
                    (?A (che-base-tui--history-move state 1))
                    (?B (che-base-tui--history-move state -1))
                    (?C (setf (che-tui-state-cursor state)
                              (min (length (che-tui-state-input state))
                                   (1+ (che-tui-state-cursor state)))
                              (che-tui-state-dirty-p state) t))
                    (?D (setf (che-tui-state-cursor state)
                              (max 0 (1- (che-tui-state-cursor state)))
                              (che-tui-state-dirty-p state) t))
                    (?H (setf (che-tui-state-cursor state) 0
                              (che-tui-state-dirty-p state) t))
                    (?F (setf (che-tui-state-cursor state) (length (che-tui-state-input state))
                              (che-tui-state-dirty-p state) t))
                    (?~
                     (pcase params
                       ((or "1" "7") (setf (che-tui-state-cursor state) 0
                                           (che-tui-state-dirty-p state) t))
                       ((or "4" "8") (setf (che-tui-state-cursor state)
                                           (length (che-tui-state-input state))
                                           (che-tui-state-dirty-p state) t))
                       ("3" (let* ((cur (che-tui-state-input state))
                                   (pos (max 0 (min (length cur) (che-tui-state-cursor state)))))
                              (when (< pos (length cur))
                                (setf (che-tui-state-input state)
                                      (concat (substring cur 0 pos) (substring cur (1+ pos)))
                                      (che-tui-state-dirty-p state) t))))))))
                (setq i seq-end))))
           (pend
            (che-base-tui--resolve-approval state 'deny))))
         ((>= ch 32)
          (che-base-tui--insert-input state (char-to-string ch))))
        (setq i (1+ i))))))

(defun che-base-tui-create-state (runtime)
  "Create initial `che-tui-state' bound to RUNTIME."
  (let* ((sz (che-host-tty-size))
         (prof (plist-get runtime :profile))
         (cwd (plist-get runtime :cwd))
         (root-dir (plist-get runtime :root-dir))
         (cfg (plist-get runtime :config))
         (prov (or (plist-get runtime :provider)
                   (alist-get 'default_provider cfg)
                   "openai"))
         (sess (or (plist-get runtime :resume-session)
                   (che-session-create
                    :profile prof :cwd cwd
                    :provider (if (symbolp prov) prov (intern prov))
                    :model (or (plist-get runtime :model)
                               (alist-get 'default_model cfg))
                    :approve-mode (che-policy-normalize-mode
                                   (or (plist-get runtime :mode)
                                       (alist-get 'approve_mode cfg)
                                       'auto-workspace))
                    :root root-dir)))
         (msgs nil))
    (when (and (plist-get runtime :resume-session) (plist-get runtime :mode))
      (setf (che-session-approve-mode sess)
            (che-policy-normalize-mode (plist-get runtime :mode))))
    (when (and (plist-get runtime :resume-session) (plist-get runtime :model))
      (setf (che-session-model sess) (plist-get runtime :model)))
    (when (plist-get runtime :resume-session)
      (dolist (e (che-session-entries sess))
        (pcase (che-session-entry-type e)
          ('user (let ((txt (or (che-types-alist-get (che-session-entry-payload e) 'text) "")))
                   (unless (string-empty-p txt) (push (cons 'user txt) msgs))))
          ('assistant (let ((txt (or (che-types-alist-get (che-session-entry-payload e) 'text) "")))
                        (unless (string-empty-p txt) (push (cons 'assistant txt) msgs)))))))
    (make-che-tui-state
     :runtime runtime
     :session sess
     :reasoning-effort (plist-get runtime :reasoning-effort)
     :messages msgs
     :cols (car sz)
     :rows (cdr sz))))

(defun che-base-tui-start (runtime)
  "Run interactive non-blocking TUI loop over RUNTIME until /quit."
  (if (not (che-host-stdin-tty-p))
      (progn
        (princ "che tui requires an interactive TTY.\n")
        nil)
    (let* ((state (che-base-tui-create-state runtime))
           (stdin-h nil)
           (raw-ready nil)
           (last-resize (float-time)))
      (che-host-tty-set-raw t (lambda (_ok) (setq raw-ready t)))
      (che-host-tty-refresh-size
       (lambda (sz)
         (when sz
           (setf (che-tui-state-cols state) (car sz)
                 (che-tui-state-rows state) (cdr sz)
                 (che-tui-state-dirty-p state) t))))
      (let ((dl (+ (float-time) 0.5)))
        (while (and (not raw-ready) (< (float-time) dl))
          (che-host-drain-events 0.02)))
      (setq stdin-h
            (che-host-tty-open-stdin
             (lambda (chunk)
               (che-base-tui-handle-key state chunk))
             (lambda ()
               (setf (che-tui-state-quit-p state) t))))
      (setf (che-tui-state-stdin-handle state) stdin-h)
      (che-host-tty-write "\033[?1049h\033[2J")
      (unwind-protect
          (while (not (che-tui-state-quit-p state))
            (when (>= (- (float-time) last-resize) 1.0)
              (setq last-resize (float-time))
              (che-host-tty-refresh-size
               (lambda (sz)
                 (when (and sz (or (/= (car sz) (che-tui-state-cols state))
                                   (/= (cdr sz) (che-tui-state-rows state))))
                   (setf (che-tui-state-cols state) (car sz)
                         (che-tui-state-rows state) (cdr sz)
                         (che-tui-state-prev-frame state) nil
                         (che-tui-state-dirty-p state) t)))))
            (when (che-tui-state-dirty-p state)
              (let* ((next (che-base-tui-render-lines state))
                     (diff (che-base-tui-diff-frames (che-tui-state-prev-frame state) next)))
                (unless (string-empty-p diff)
                  (che-host-tty-write diff))
                (setf (che-tui-state-prev-frame state) next
                      (che-tui-state-dirty-p state) nil)))
            (che-host-drain-events 0.05))
        (when-let* ((h (che-tui-state-stdin-handle state)))
          (ignore-errors (funcall (plist-get h :close))))
        (let ((restored nil))
          (che-host-tty-set-raw nil (lambda (_ok) (setq restored t)))
          (let ((dl (+ (float-time) 0.8)))
            (while (and (not restored) (< (float-time) dl))
              (che-host-drain-events 0.02))))
        (che-host-tty-write "\033[?1049l")))))

(provide 'che-base-tui)
;;; che-base-tui.el ends here
