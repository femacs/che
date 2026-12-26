;;; che-base-emacs-ui.el --- Incremental Emacs workbench UI -*- lexical-binding: t; -*-

;;; Commentary:
;; Implements 60ms coalesced O(tail) incremental stream rendering across five
;; logical regions inside a single unified buffer:
;;   1. Header badge & profile strip (read-only)
;;   2. History transcript of committed turns (read-only, never rewritten)
;;   3. Active streaming turn: pending prompt echo, thinking, stable Markdown prefix lock (read-only)
;;   4. Collapsible input-adjacent Work Shelf (files, tools, approvals, staged)
;;   5. Editable bottom input draft page (native editing, cursor preserved)

;;; Code:

(require 'cl-lib)
(require 'che-host)
(require 'che-types)
(require 'che-markdown)
(require 'che-session)
(require 'che-telemetry)
(require 'che-base-emacs-logs)

(defconst che-base-emacs-render-interval 0.060
  "Minimum coalescing interval (60ms) between UI re-renders.")

(defvar-local che-base-emacs--state nil
  "Buffer-local workbench state plist.")

(defvar-local che-base-emacs--regions nil
  "Buffer-local plist of Markers bounding the unified workbench layout.")

(defun che-base-emacs-ui--status-badge (status)
  "Render status badge using optional Emacs SVG or Dingbats fallback."
  (if (fboundp 'che-host-emacs-status-badge)
      (che-host-emacs-status-badge status)
    (format "[%s]" status)))

(defun che-base-emacs-ui-user-scrolled-up-p (buf)
  "Return non-nil when any live window showing BUF has scrolled away from end."
  (let ((scrolled nil))
    (dolist (win (get-buffer-window-list buf nil t))
      (when (< (window-point win) (max 1 (- (buffer-size buf) 8)))
        (setq scrolled t)))
    scrolled))

(defun che-base-emacs-ui--ro (beg end)
  "Mark region BEG..END read-only with sticky boundaries protecting history."
  (when (< beg end)
    (add-text-properties beg end
                         '(read-only t front-sticky (read-only) rear-nonsticky nil))))

(defun che-base-emacs-ui--ro-prompt (beg end)
  "Mark input prompt boundary BEG..END read-only while keeping END editable."
  (when (< beg end)
    (add-text-properties beg end
                         '(read-only t front-sticky (read-only) rear-nonsticky (read-only)))))

(defun che-base-emacs-ui--pending-prompt-text (prompt)
  "Return transcript text for a pending PROMPT, or an empty string."
  (if (and (stringp prompt) (not (string-empty-p prompt)))
      (format "> %s\n\n" prompt)
    ""))

(defun che-base-emacs-ui--insert-pending-prompt (prompt)
  "Insert the active PROMPT echo into the current buffer."
  (let ((txt (che-base-emacs-ui--pending-prompt-text prompt)))
    (unless (string-empty-p txt)
      (insert (propertize txt 'face 'bold)))))

(defun che-base-emacs-ui-input-start ()
  "Return character position where the editable input area begins."
  (let ((m (plist-get che-base-emacs--regions :input-beg)))
    (if (and (markerp m) (marker-buffer m))
        (marker-position m)
      (point-max))))

(defun che-base-emacs-ui-input-text (&optional buf)
  "Return current draft text inside the editable bottom input region of BUF."
  (with-current-buffer (or buf (current-buffer))
    (let ((beg (che-base-emacs-ui-input-start)))
      (if (<= beg (point-max))
          (buffer-substring-no-properties beg (point-max))
        ""))))

(defun che-base-emacs-ui-set-input-text (text &optional buf)
  "Replace draft text inside editable input area of BUF with TEXT."
  (with-current-buffer (or buf (current-buffer))
    (let ((inhibit-read-only t)
          (inhibit-modification-hooks t)
          (buffer-undo-list t)
          (beg (che-base-emacs-ui-input-start)))
      (delete-region beg (point-max))
      (goto-char beg)
      (insert (or text "")))))

(defun che-base-emacs-ui--insert-action-bar (answer summary raw-mode-p profile root-dir)
  "Insert turn footer Action Bar with [Copy], [Timing], [Tools], [Files], [Raw]."
  (insert "\n")
  (insert-text-button
   "[Copy]"
   'face 'button
   'action (lambda (_btn)
             (che-host-clipboard-write answer nil nil)
             (message "Copied %d chars" (length answer))))
  (insert " ")
  (insert-text-button
   (format "[⏱ %.2fs | %d steps]"
           (/ (or (che-types-alist-get summary 'total_duration_ms) 0) 1000.0)
           (or (che-types-alist-get summary 'steps) 0))
   'face 'button
   'action (lambda (_btn)
             (message "TTFT=%dms think=%dms (%dch)"
                      (or (che-types-alist-get summary 'ttft_ms) 0)
                      (or (che-types-alist-get summary 'thinking_ms) 0)
                      (or (che-types-alist-get summary 'thinking_chars) 0))))
  (insert " ")
  (insert-text-button
   (format "[⚙ %d tools]" (or (che-types-alist-get summary 'tool_call_count) 0))
   'face 'button
   'action (lambda (_btn)
             (che-base-emacs-logs-open profile '(:limit 50) root-dir)))
  (insert " ")
  (let* ((files (let ((fv (che-types-alist-get summary 'files_changed)))
                  (if (vectorp fv) (append fv nil) fv))))
    (insert-text-button
     (if-let* ((ws (che-types-alist-get summary 'workspace))
               (rows (che-types-alist-get ws 'changes)))
         (format "[📁 %d Git paths · %d file tool paths]" (length rows) (length files))
       (format "[📁 %d files]" (length files)))
     'face 'button
     'action (lambda (_btn)
               (let ((wbuf (get-buffer-create "*che-work-shelf*")))
                 (with-current-buffer wbuf
                   (let ((inhibit-read-only t))
                     (erase-buffer)
                     (insert (propertize "CH.E Work Shelf\n\n" 'face 'bold))
                     (insert (che-telemetry-input-report summary) "\n\n")
                     (when-let* ((report (che-telemetry-diff-report summary)))
                       (insert report "\n\n"))
                     (when-let* ((report (che-telemetry-workspace-report summary)))
                       (insert report "\n\n"))
                     (when-let* ((report (che-telemetry-command-report summary)))
                       (insert report "\n\nFile totals exclude shell changes.\n\n"))
                     (dolist (f files)
                       (let ((fp (or (che-types-alist-get f 'path) "")))
                         (insert (format "%-8s +%d -%d  "
                                         (or (che-types-alist-get f 'op) "mod")
                                         (or (che-types-alist-get f 'added) 0)
                                         (or (che-types-alist-get f 'removed) 0)))
                         (if (and (not (string-empty-p fp)) (file-exists-p fp))
                             (insert-text-button fp 'face 'link
                                                 'action (lambda (_b) (find-file-other-window fp)))
                           (insert fp))
                         (when-let* ((diff (che-types-alist-get f 'diff)))
                           (insert " ")
                           (insert-text-button
                            "[Diff]" 'face 'button
                            'action (lambda (_btn) (che-base-emacs-ui--show-file-diff fp nil 0 0 diff))))
                         (insert "\n")))
                     (goto-char (point-min))))
                 (unless noninteractive (display-buffer wbuf))))))
  (insert " ")
  (insert-text-button
   (if raw-mode-p "[Rendered]" "[Raw]")
   'face 'button
   'action (lambda (_btn)
             (when (plist-get che-base-emacs--state :toggle-raw-fn)
               (funcall (plist-get che-base-emacs--state :toggle-raw-fn)))))
  (insert "\n"))

(defun che-base-emacs-ui--insert-turn (turn raw-p profile root-dir)
  "Insert a single committed TURN plist into current buffer at point."
  (insert (propertize (format "> %s\n\n" (plist-get turn :prompt)) 'face 'bold))
  (let ((ans (or (plist-get turn :answer) "")))
    (if raw-p
        (insert ans "\n")
      (che-markdown-insert-emacs ans))
    (when-let* ((sum (plist-get turn :summary)))
      (che-base-emacs-ui--insert-action-bar ans sum raw-p profile root-dir)))
  (insert "\n"))

(defun che-base-emacs-ui--header-text (st)
  "Compute plain header strip text for state plist ST."
  (let ((mode (if-let* ((s (plist-get st :session)))
                  (if (fboundp 'che-session-approve-mode) (che-session-approve-mode s) 'default)
                'default))
        (effort (plist-get st :reasoning-effort)))
    (concat (che-base-emacs-ui--status-badge (or (plist-get st :status) 'idle))
            (format "  profile:%s  mode:%s%s\n"
                    (or (plist-get st :profile) "default")
                    mode
                    (if effort (format "  effort:%s" effort) ""))
            (make-string 60 ?─) "\n")))

(defun che-base-emacs-ui--insert-header-content (st)
  "Insert header status strip for state plist ST."
  (let ((mode (if-let* ((s (plist-get st :session)))
                  (if (fboundp 'che-session-approve-mode) (che-session-approve-mode s) 'default)
                'default))
        (effort (plist-get st :reasoning-effort)))
    (insert (che-base-emacs-ui--status-badge (or (plist-get st :status) 'idle))
            (propertize (format "  profile:%s  mode:%s%s\n"
                                (or (plist-get st :profile) "default")
                                mode
                                (if effort (format "  effort:%s" effort) ""))
                        'face 'shadow)
            (propertize (make-string 60 ?─) 'face 'shadow) "\n")))

(defun che-base-emacs-ui--show-file-diff (fp op added removed diff-text)
  "Open `*che-diff:<name>*' showing unified DIFF-TEXT or async `git diff'."
  (let ((dbuf (get-buffer-create (format "*che-diff:%s*" (file-name-nondirectory fp)))))
    (with-current-buffer dbuf
      (let ((inhibit-read-only t))
        (erase-buffer)
        (cond
         ((and (stringp diff-text) (not (string-empty-p diff-text)))
          (insert diff-text "\n")
          (when (fboundp 'diff-mode) (ignore-errors (diff-mode))))
         (t
          (insert (format "Diff stats for %s (%s +%d -%d)\n" fp op added removed))
          (when (and (file-exists-p fp) (che-host-executable-find "git"))
            (let ((acc nil))
              (che-host-spawn
               (list :argv (list "git" "diff" "--" fp)
                     :cwd (file-name-directory fp))
               (lambda (ch) (push ch acc))
               nil
               (lambda (_code _sig)
                 (when (buffer-live-p dbuf)
                   (let ((txt (apply #'concat (nreverse acc))))
                     (unless (string-empty-p txt)
                       (with-current-buffer dbuf
                         (let ((inhibit-read-only t))
                           (erase-buffer)
                           (insert txt)
                           (when (fboundp 'diff-mode) (ignore-errors (diff-mode))))))))))))))))
    (unless noninteractive (display-buffer dbuf))
    dbuf))

(defun che-base-emacs-ui--review-proposal (tool args)
  "Show proposed TOOL arguments without executing them or granting permission."
  (let ((buf (get-buffer-create "*che-proposal*")))
    (with-current-buffer buf
      (let ((inhibit-read-only t))
        (erase-buffer)
        (insert (format "Proposed %s\n\n" tool))
        (if (equal tool "apply_patch")
            (insert (format "Directory: %s\n\n" (or (che-types-alist-get args 'cwd) "."))
                    (or (che-types-alist-get args 'patch) (che-types-alist-get args 'input) ""))
          (insert (che-host-json-encode args)))
        (goto-char (point-min))
        (special-mode)))
    (display-buffer buf)))

(defun che-base-emacs-ui--insert-shelf-content (st)
  "Insert collapsible input-adjacent Work Shelf & inline approvals for ST."
  (let ((pend (plist-get st :pending-approval))
        (tools (plist-get st :active-tools))
        (atts (plist-get st :staged-attachments))
        (files (plist-get st :recent-files))
        (fdiffs (plist-get st :file-diffs))
        (open-p (plist-get st :shelf-open)))
    ;; Inline approval buttons always render above input when pending
    (when pend
      (let ((tool (or (plist-get pend :tool) "tool"))
            (detail (or (plist-get pend :detail) ""))
            (resolve-fn (plist-get pend :resolve-fn)))
        (insert (propertize (format "⚠ Approve %s %s  " tool detail) 'face 'warning))
        (when-let* ((proposal (plist-get pend :proposal)))
          (insert-text-button "[Review]" 'face 'button
                              'action (lambda (_b) (che-base-emacs-ui--review-proposal tool proposal)))
          (insert " "))
        (insert-text-button "[Allow]" 'face 'button
                            'action (lambda (_b) (when resolve-fn (funcall resolve-fn 'once))))
        (insert " ")
        (insert-text-button "[Session]" 'face 'button
                            'action (lambda (_b) (when resolve-fn (funcall resolve-fn 'session))))
        (insert " ")
        (insert-text-button "[Deny]" 'face 'button
                            'action (lambda (_b) (when resolve-fn (funcall resolve-fn 'deny))))
        (insert "\n")))
    (when tools
      (dolist (it (reverse tools))
        (let* ((pl (cdr it))
               (tail (plist-get pl :tail)))
          (insert (propertize (format "◆ %s" (or (plist-get pl :name) "tool"))
                              'face 'font-lock-constant-face)
                  (format " %s\n" (or (plist-get pl :detail) "...")))
          (when (and (stringp tail) (not (string-empty-p tail)))
            (insert (propertize (format "  %s\n" (replace-regexp-in-string "[\r\n]+" " " tail))
                                'face 'shadow))))))
    (when (or open-p atts files)
      (insert (propertize (format "─── Work Shelf (%d files, %d attached) "
                                  (length files) (length atts))
                          'face 'shadow))
      (insert-text-button (if open-p "[Hide]" "[Show]")
                          'face 'button
                          'action (lambda (_b)
                                    (setq che-base-emacs--state
                                          (plist-put che-base-emacs--state :shelf-open
                                                     (not (plist-get che-base-emacs--state :shelf-open))))
                                    (che-base-emacs-ui-render-now (current-buffer))))
      (insert "\n")
      (when open-p
        (dolist (a atts)
          (insert (propertize "  📎 " 'face 'shadow) a "\n"))
        (dolist (f files)
          (let* ((fp (or (che-types-alist-get f 'path) ""))
                 (op (or (che-types-alist-get f 'op) "mod"))
                 (added (or (che-types-alist-get f 'added) 0))
                 (removed (or (che-types-alist-get f 'removed) 0))
                 (stored-diff (or (che-types-alist-get f 'diff)
                                  (and (hash-table-p fdiffs) (gethash fp fdiffs)))))
            (insert (format "  %-6s +%d -%d  " op added removed))
            (if (and (not (string-empty-p fp)) (file-exists-p fp))
                (progn
                  (insert-text-button fp 'face 'link
                                      'action (lambda (_b) (find-file-other-window fp)))
                  (insert " ")
                  (insert-text-button "[Open]" 'face 'button
                                      'action (lambda (_b) (find-file-other-window fp)))
                  (insert " ")
                  (insert-text-button
                   "[Diff]" 'face 'button
                   'action (lambda (_b)
                             (che-base-emacs-ui--show-file-diff fp op added removed stored-diff))))
              (insert fp))
            (insert "\n")))))))

(defun che-base-emacs-ui--replace-region (beg-m end-m insert-fn &rest following)
  "Replace read-only text from BEG-M to END-M via INSERT-FN.
Move FOLLOWING markers that shared END-M to the new end.  They must
stay before insertions in their own regions, so their insertion type
alone cannot distinguish the two sides of an empty region."
  (let* ((beg (marker-position beg-m))
         (end (marker-position end-m)))
    (goto-char beg)
    (delete-region beg end)
    (funcall insert-fn)
    (set-marker end-m (point))
    (dolist (marker following)
      (when (= (marker-position marker) beg)
        (set-marker marker (point))))
    (che-base-emacs-ui--ro beg (point))))

(defun che-base-emacs-ui--init-layout (buf st &optional preserved-input preserved-offset)
  "Initialize the workbench Marker regions cleanly inside BUF for state ST."
  (with-current-buffer buf
    (let ((inhibit-read-only t)
          (inhibit-modification-hooks t)
          (buffer-undo-list t)
          (raw-p (plist-get st :raw-mode))
          (prof (plist-get st :profile))
          (root-dir (plist-get st :root-dir))
          (turns (reverse (plist-get st :turns))))
      (erase-buffer)
      (let ((hb (copy-marker (point) nil)) he
            tb te pending-b pending-e sb sth sse stail shelf-b shelf-e pb ib)
        (che-base-emacs-ui--insert-header-content st)
        (setq he (copy-marker (point) nil))
        (che-base-emacs-ui--ro (marker-position hb) (marker-position he))
        (let ((sep-p (point)))
          (insert "\n")
          (che-base-emacs-ui--ro sep-p (point)))
        (setq tb (copy-marker (point) nil))
        (dolist (turn turns)
          (che-base-emacs-ui--insert-turn turn raw-p prof root-dir))
        (setq te (copy-marker (point) nil))
        (che-base-emacs-ui--ro (marker-position tb) (marker-position te))
        (let ((sep-p (point)))
          (insert "\n")
          (che-base-emacs-ui--ro sep-p (point)))
        (setq pending-b (copy-marker (point) nil))
        (che-base-emacs-ui--insert-pending-prompt (plist-get st :pending-prompt))
        (setq pending-e (copy-marker (point) nil))
        (che-base-emacs-ui--ro (marker-position pending-b) (marker-position pending-e))
        (setq sb (copy-marker (point) nil))
        ;; Dedicated thinking zone marker before finalized Markdown stream blocks
        (let ((live-th (plist-get st :stream-thinking))
              (live-txt (plist-get st :stream-text)))
          (when (and live-th (not (string-empty-p live-th)))
            (insert (propertize (format "[thinking]\n%s\n\n" live-th) 'face 'shadow)))
          (setq sth (copy-marker (point) nil))
          (setq sse (copy-marker (point) nil))
          (when (and live-txt (not (string-empty-p live-txt)))
            (if raw-p
                (insert live-txt "\n")
              (let ((st-len (che-markdown-stable-prefix-length live-txt)))
                (when (> st-len 0)
                  (che-markdown-insert-emacs (substring live-txt 0 st-len)))
                (set-marker sse (point))
                (when (< st-len (length live-txt))
                  (che-markdown-insert-emacs (substring live-txt st-len)))
                (setq st (plist-put st :stream-stable-len st-len))))))
        (setq stail (copy-marker (point) nil))
        (che-base-emacs-ui--ro (marker-position sb) (marker-position stail))
        (let ((sep-p (point)))
          (insert "\n")
          (che-base-emacs-ui--ro sep-p (point)))
        (setq shelf-b (copy-marker (point) nil))
        (che-base-emacs-ui--insert-shelf-content st)
        (setq shelf-e (copy-marker (point) nil))
        (che-base-emacs-ui--ro (marker-position shelf-b) (marker-position shelf-e))
        (let ((sep-p (point)))
          (insert "\n")
          (che-base-emacs-ui--ro sep-p (point)))
        (setq pb (point))
        (insert (propertize (make-string 60 ?─) 'face 'shadow) "\n"
                (propertize "che> " 'face 'bold))
        (che-base-emacs-ui--ro-prompt pb (point))
        (setq ib (copy-marker (point) nil))
        (when (and (stringp preserved-input) (not (string-empty-p preserved-input)))
          (insert preserved-input))
        (setq che-base-emacs--regions
              (list :header-beg hb :header-end he
                    :history-beg tb :history-end te
                    :pending-beg pending-b :pending-end pending-e
                    :stream-beg sb :stream-think-end sth
                    :stream-stable-end sse :stream-end stail
                    :shelf-beg shelf-b :shelf-end shelf-e
                    :input-beg ib))
        (setq st (plist-put st :rendered-turn-count (length turns)))
        (setq st (plist-put st :history-rewrites (or (plist-get st :history-rewrites) 0)))
        (setq che-base-emacs--state st)
        (goto-char (min (point-max) (+ (marker-position ib) (or preserved-offset 0))))))))

(defun che-base-emacs-ui-render-now (buf &optional force-full)
  "Update workbench BUF incrementally across its Marker regions.
Never rewrites committed history turns unless FORCE-FULL is non-nil.
Preserves bottom input draft, cursor offset, history point, and scroll lock."
  (when (buffer-live-p buf)
    (with-current-buffer buf
      (let* ((st che-base-emacs--state)
             (regs che-base-emacs--regions)
             (old-in-beg (and regs (plist-get regs :input-beg)))
             (in-live (and (markerp old-in-beg) (marker-buffer old-in-beg)))
             (pending-live (and (markerp (plist-get regs :pending-beg))
                                (marker-buffer (plist-get regs :pending-beg))
                                (markerp (plist-get regs :pending-end))
                                (marker-buffer (plist-get regs :pending-end))))
             (cur-input (if in-live (buffer-substring-no-properties old-in-beg (point-max)) ""))
             (cur-pt (point))
             (in-input-p (or (not in-live) (>= cur-pt (marker-position old-in-beg))))
             (cur-offset (if (and in-live in-input-p)
                             (- cur-pt (marker-position old-in-beg))
                           (length cur-input)))
             (saved-pt-marker (when (and in-live (not in-input-p))
                                (copy-marker cur-pt nil)))
             (scrolled-up (and in-live (che-base-emacs-ui-user-scrolled-up-p buf)))
             (saved-win-markers
              (mapcar (lambda (w) (cons w (copy-marker (window-point w) nil)))
                      (get-buffer-window-list buf nil t))))
        (unwind-protect
            (progn
              (if (or force-full (not in-live) (not pending-live) (= (buffer-size) 0))
                  (che-base-emacs-ui--init-layout buf st cur-input cur-offset)
                (let* ((inhibit-read-only t)
                       (inhibit-modification-hooks t)
                       (buffer-undo-list t)
                       (raw-p (plist-get st :raw-mode))
                       (prof (plist-get st :profile))
                       (root-dir (plist-get st :root-dir))
                       (turns-chrono (reverse (plist-get st :turns)))
                       (rendered-n (or (plist-get st :rendered-turn-count) 0))
                       (hb (plist-get regs :header-beg))
                       (he (plist-get regs :header-end))
                       (te (plist-get regs :history-end))
                       (pbeg (plist-get regs :pending-beg))
                       (pend (plist-get regs :pending-end))
                       (sb (plist-get regs :stream-beg))
                       (sth (or (plist-get regs :stream-think-end)
                                (plist-get regs :stream-beg)))
                       (sse (plist-get regs :stream-stable-end))
                       (se (plist-get regs :stream-end))
                       (shb (plist-get regs :shelf-beg))
                       (she (plist-get regs :shelf-end)))
                  ;; 1. Header badge update (skip rewrite when unchanged!)
                  (let ((cur-hdr (buffer-substring-no-properties
                                  (marker-position hb) (marker-position he)))
                        (new-hdr (che-base-emacs-ui--header-text st)))
                    (unless (string= cur-hdr new-hdr)
                      (che-base-emacs-ui--replace-region
                       hb he (lambda () (che-base-emacs-ui--insert-header-content st)))))
                  ;; 2. Append ONLY newly committed turns (never erase prior history!)
                  (when (> (length turns-chrono) rendered-n)
                    (let ((new-turns (nthcdr rendered-n turns-chrono))
                          (ins-pos (marker-position te)))
                      (goto-char ins-pos)
                      (dolist (turn new-turns)
                        (che-base-emacs-ui--insert-turn turn raw-p prof root-dir))
                      (set-marker te (point))
                      (che-base-emacs-ui--ro ins-pos (point))
                      (setq st (plist-put st :rendered-turn-count (length turns-chrono)))
                      ;; Reset streaming region when turn commits
                      (che-base-emacs-ui--replace-region sb se #'ignore)
                      (set-marker sth (marker-position sb))
                      (set-marker sse (marker-position sb))
                      (setq st (plist-put st :stream-stable-len 0))))
                  ;; 2b. Keep the active prompt echo in sync with the run state.
                  (let ((cur-pend (buffer-substring-no-properties
                                   (marker-position pbeg) (marker-position pend)))
                        (want-pend (che-base-emacs-ui--pending-prompt-text
                                    (plist-get st :pending-prompt))))
                    (unless (string= cur-pend want-pend)
                      (che-base-emacs-ui--replace-region
                       pbeg pend
                       (lambda ()
                         (che-base-emacs-ui--insert-pending-prompt
                          (plist-get st :pending-prompt)))
                       sb sth sse se)))
                  ;; 3. Incremental O(tail) streaming region update (isolated thinking zone)
                  (let ((live-th (or (plist-get st :stream-thinking) ""))
                        (live-txt (or (plist-get st :stream-text) "")))
                    (cond
                     ((and (string-empty-p live-th) (string-empty-p live-txt))
                      (when (< (marker-position sb) (marker-position se))
                        (che-base-emacs-ui--replace-region sb se #'ignore)
                        (set-marker sth (marker-position sb))
                        (set-marker sse (marker-position sb))
                        (setq st (plist-put st :stream-stable-len 0))))
                     (raw-p
                      (che-base-emacs-ui--replace-region
                       sb sth
                       (lambda ()
                         (unless (string-empty-p live-th)
                           (insert (propertize (format "[thinking]\n%s\n\n" live-th) 'face 'shadow))))
                       sse se)
                      (che-base-emacs-ui--replace-region
                       sth se
                       (lambda ()
                         (unless (string-empty-p live-txt)
                           (insert live-txt "\n"))))
                      (set-marker sse (marker-position se)))
                     (t
                      ;; Update dedicated thinking zone without touching finalized Markdown blocks
                      (let ((cur-th (buffer-substring-no-properties
                                     (marker-position sb) (marker-position sth)))
                            (want-th (if (string-empty-p live-th)
                                         ""
                                       (format "[thinking]\n%s\n\n" live-th))))
                        (unless (string= cur-th want-th)
                          (che-base-emacs-ui--replace-region
                           sb sth
                           (lambda ()
                             (unless (string-empty-p want-th)
                               (insert (propertize want-th 'face 'shadow))))
                           sse se)))
                      (let* ((prev-st (or (plist-get st :stream-stable-len) 0))
                             (st-len (min (length live-txt) prev-st))
                             (new-st (che-markdown-stable-prefix-length live-txt)))
                        ;; Remove the old tail before advancing its start, even
                        ;; when the first chunk already contains a full block.
                        (che-base-emacs-ui--replace-region
                         sse se
                         (lambda ()
                           (when (> new-st st-len)
                             (che-markdown-insert-emacs (substring live-txt st-len new-st))
                             (set-marker sse (point))
                             (setq st-len new-st
                                   st (plist-put st :stream-stable-len new-st)))
                           (when (< st-len (length live-txt))
                             (che-markdown-insert-emacs (substring live-txt st-len)))))))))
                  ;; 4. Refresh collapsible Work Shelf & inline approvals
                  (che-base-emacs-ui--replace-region
                   shb she (lambda () (che-base-emacs-ui--insert-shelf-content st)))
                  (setq che-base-emacs--state st)))
              ;; 5. Restore input cursor offset OR history point, plus window scroll lock
              (if in-input-p
                  (goto-char (min (point-max) (+ (che-base-emacs-ui-input-start) cur-offset)))
                (when (and saved-pt-marker (marker-buffer saved-pt-marker))
                  (goto-char (min (point-max) (marker-position saved-pt-marker)))))
              (if scrolled-up
                  (dolist (pair saved-win-markers)
                    (let ((w (car pair))
                          (m (cdr pair)))
                      (when (and (window-live-p w) (marker-buffer m))
                        (set-window-point w (min (point-max) (marker-position m))))))
                (dolist (w (get-buffer-window-list buf nil t))
                  (set-window-point w (point)))))
          (when saved-pt-marker (set-marker saved-pt-marker nil))
          (dolist (pair saved-win-markers)
            (set-marker (cdr pair) nil)))))))

(defun che-base-emacs-ui-schedule-render (buf)
  "Coalesce stream render updates for BUF at >= 60ms cadence."
  (when (buffer-live-p buf)
    (with-current-buffer buf
      (unless (plist-get che-base-emacs--state :render-timer)
        (let ((tmr (che-host-timer-after
                    che-base-emacs-render-interval
                    (lambda ()
                      (when (buffer-live-p buf)
                        (with-current-buffer buf
                          (setq che-base-emacs--state
                                (plist-put che-base-emacs--state :render-timer nil)))
                        (che-base-emacs-ui-render-now buf))))))
          (setq che-base-emacs--state
                (plist-put che-base-emacs--state :render-timer tmr)))))))

(provide 'che-base-emacs-ui)
;;; che-base-emacs-ui.el ends here
