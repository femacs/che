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
(require 'che-loop)

(cl-defstruct che-tui-state
  (runtime nil)
  (session nil)
  (cols 80)
  (rows 24)
  (input "")
  (messages nil)
  (streaming-text "")
  (streaming-thinking "")
  (status-line "ready")
  (expanded-p nil)
  (prev-frame nil)
  (active-run nil)
  (last-answer "")
  (last-summary nil)
  (step-history nil)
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
                (che-markdown-render-ansi txt))
              body-lines)))
    (when (and (che-tui-state-expanded-p state)
               (not (string-empty-p (che-tui-state-streaming-thinking state))))
      (push (format "\033[2m[thinking]\n%s\033[0m"
                    (che-tui-state-streaming-thinking state))
            body-lines))
    (unless (string-empty-p (che-tui-state-streaming-text state))
      (push (che-markdown-render-ansi (che-tui-state-streaming-text state)) body-lines))
    (when-let* ((sum (che-tui-state-last-summary state)))
      (let ((cpct (che-types-alist-get sum 'cache_hit_pct)))
        (push (format "\033[2m[steps=%d elapsed=%.2fs tools=%d cache=%s]\033[0m"
                      (or (che-types-alist-get sum 'steps) 0)
                      (/ (or (che-types-alist-get sum 'total_duration_ms) 0) 1000.0)
                      (or (che-types-alist-get sum 'tool_call_count) 0)
                      (if (integerp cpct) (format "%d%%" cpct) "n/a"))
              body-lines)))
    (let* ((wrapped
            (apply #'append
                   (mapcar (lambda (blk)
                             (apply #'append
                                    (mapcar (lambda (ln) (che-base-tui-wrap-line ln cols))
                                            (split-string blk "\n"))))
                           body-lines)))
           (body-budget (max 1 (- rows 3)))
           (visible (if (> (length wrapped) body-budget)
                        (nthcdr (- (length wrapped) body-budget) wrapped)
                      wrapped))
           (padded (append visible
                           (make-list (max 0 (- body-budget (length visible))) "")))
           (sep (make-string (min cols 120) ?-))
           (prompt-line (che-base-tui-truncate-width
                         (format "\033[1mche>\033[0m %s" (che-tui-state-input state))
                         cols)))
      (vconcat (cons header (append padded (list sep prompt-line)))))))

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
                     (if files
                         (format "Modified files (+%d -%d):\n- %s"
                                 added removed
                                 (mapconcat (lambda (f) (che-types-alist-get f 'path))
                                            files "\n- "))
                       "No modified files recorded yet."))
               (che-tui-state-messages state))
         (setf (che-tui-state-dirty-p state) t))
       t)
      ("/steps"
       (let ((steps (reverse (che-tui-state-step-history state))))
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
      (_ nil))))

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
      (push (cons 'user text) (che-tui-state-messages state))
      (setf (che-tui-state-streaming-text state) ""
            (che-tui-state-streaming-thinking state) ""
            (che-tui-state-status-line state) "running..."
            (che-tui-state-dirty-p state) t)
      (setf (che-tui-state-active-run state)
            (che-loop-run
             (list :kernel (plist-get rt :kernel)
                   :self-registry (plist-get rt :self-registry)
                   :session sess
                   :prompt text
                   :provider (or (alist-get 'default_provider cfg) "openai")
                   :model (alist-get 'default_model cfg)
                   :profile prof
                   :cwd cwd
                   :rules (che-rules-load cwd prof nil root-dir)
                   :skills (che-skills-discover cwd prof nil root-dir)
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
                                 ('step_done
                                  (push (plist-get ev :metrics)
                                        (che-tui-state-step-history state)))))
                   :on-done (lambda (res)
                              (let ((ans (or (plist-get res :answer) "")))
                                (setf (che-tui-state-active-run state) nil
                                      (che-tui-state-streaming-text state) ""
                                      (che-tui-state-streaming-thinking state) ""
                                      (che-tui-state-last-answer state) ans
                                      (che-tui-state-last-summary state) (plist-get res :summary)
                                      (che-tui-state-status-line state)
                                      (format "ready (%s)" (plist-get res :status))
                                      (che-tui-state-dirty-p state) t)
                                (unless (string-empty-p ans)
                                  (push (cons 'assistant ans)
                                        (che-tui-state-messages state))))))))))))

(defun che-base-tui-handle-key (state chunk)
  "Process raw terminal input CHUNK against TUI STATE."
  (let ((i 0)
        (len (length chunk)))
    (while (< i len)
      (let ((ch (aref chunk i)))
        (cond
         ((= ch 3)
          (if-let* ((run (che-tui-state-active-run state)))
              (funcall (plist-get run :abort))
            (setf (che-tui-state-quit-p state) t)))
         ((= ch 4)
          (setf (che-tui-state-quit-p state) t))
         ((= ch 9)
          (che-base-tui-handle-slash-command state "/expand"))
         ((or (= ch 127) (= ch 8))
          (let ((cur (che-tui-state-input state)))
            (unless (string-empty-p cur)
              (setf (che-tui-state-input state) (substring cur 0 -1))
              (setf (che-tui-state-dirty-p state) t))))
         ((or (= ch 13) (= ch 10))
          (let ((txt (che-tui-state-input state)))
            (setf (che-tui-state-input state) ""
                  (che-tui-state-dirty-p state) t)
            (che-base-tui--submit-prompt state txt)))
         ((= ch 27)
          (when (and (< (1+ i) len) (= (aref chunk (1+ i)) ?\[))
            (setq i (+ i 2))
            (while (and (< i len) (not (<= ?@ (aref chunk i) ?~)))
              (setq i (1+ i)))))
         ((>= ch 32)
          (setf (che-tui-state-input state)
                (concat (che-tui-state-input state) (char-to-string ch)))
          (setf (che-tui-state-dirty-p state) t)))
        (setq i (1+ i))))))

(defun che-base-tui-create-state (runtime)
  "Create initial `che-tui-state' bound to RUNTIME."
  (let* ((sz (che-host-tty-size))
         (prof (plist-get runtime :profile))
         (cwd (plist-get runtime :cwd))
         (root-dir (plist-get runtime :root-dir))
         (cfg (plist-get runtime :config))
         (prov (or (alist-get 'default_provider cfg) "openai"))
         (sess (che-session-create
                :profile prof :cwd cwd
                :provider (if (symbolp prov) prov (intern prov))
                :model (alist-get 'default_model cfg)
                :approve-mode (che-policy-normalize-mode
                               (or (alist-get 'approve_mode cfg) 'auto-workspace))
                :root root-dir)))
    (make-che-tui-state
     :runtime runtime
     :session sess
     :cols (car sz)
     :rows (cdr sz))))

(defun che-base-tui-start (runtime)
  "Run interactive non-blocking TUI loop over RUNTIME until /quit."
  (if (not (che-host-stdin-tty-p))
      (progn
        (princ "che tui requires an interactive TTY.\n")
        nil)
    (let ((state (che-base-tui-create-state runtime)))
      (che-host-tty-write "\033[?1049h\033[2J")
      (unwind-protect
          (while (not (che-tui-state-quit-p state))
            (when (che-tui-state-dirty-p state)
              (let* ((next (che-base-tui-render-lines state))
                     (diff (che-base-tui-diff-frames (che-tui-state-prev-frame state) next)))
                (unless (string-empty-p diff)
                  (che-host-tty-write diff))
                (setf (che-tui-state-prev-frame state) next
                      (che-tui-state-dirty-p state) nil)))
            (che-host-drain-events 0.05))
        (che-host-tty-write "\033[?1049l")))))

(provide 'che-base-tui)
;;; che-base-tui.el ends here
