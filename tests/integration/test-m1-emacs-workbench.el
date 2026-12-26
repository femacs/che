;;; test-m1-emacs-workbench.el --- Emacs-only integration tests for UI, Markdown & 5 reverse tools -*- lexical-binding: t; -*-
;; che-emacs-only

;;; Code:

(require 'ert)
(require 'cl-lib)
(require 'che)
(require 'che-host)
(require 'che-types)
(require 'che-markdown)
(require 'che-telemetry)
(require 'che-tools)
(require 'che-assembly-emacs-client)
(require 'che-base-emacs)
(require 'che-base-emacs-logs)

(ert-deftest che-m1-emacs-markdown-invisible-copy-table-and-buttons ()
  "Emacs Markdown sets `'invisible' on raw syntax, renders CJK table & buttons."
  (let ((src (concat
              "# Title\n\n"
              "Text with **bold** and `code`.\n\n"
              "| 名称 | Val |\n| --- | --- |\n| 测试 | 1 |\n\n"
              "```elisp\n(message \"hi\")\n```\n")))
    (with-temp-buffer
      (che-markdown-insert-emacs src)
      (let ((raw (buffer-substring-no-properties (point-min) (point-max))))
        (should (string-match-p "# Title" raw))
        (should (string-match-p "\\*\\*bold\\*\\*" raw))
        (should (string-match-p "┌" raw))
        (should (string-match-p "\\[Copy\\]" raw))
        (should (string-match-p "\\[Fold\\]" raw))
        (should (and (listp buffer-invisibility-spec)
                     (memq 'che-md-raw buffer-invisibility-spec)))))))

(ert-deftest che-m1-emacs-workbench-ui-logs-and-five-reverse-tools ()
  "Emacs client assembly renders footer Action Bar, Work Shelf, logs view, and executes 5 editor tools."
  (let* ((tmp (make-temp-file "che-em-" t))
         (sample-f (expand-file-name "sample.el" tmp))
         (rt (che-assembly-emacs-client-create (list :profile "em" :cwd tmp :root-dir tmp)))
         (reg (che-kernel-call (plist-get rt :kernel) 'tools 'registry))
         (buf nil))
    (unwind-protect
        (progn
          (che-host-write-file sample-f "(defun demo () 42)\n")
          (che-telemetry-log "em" 'info 'ui "Workbench check" (list :root tmp))
          (setq buf (che-emacs-open rt "*che-test-wb*"))
          (should (buffer-live-p buf))
          ;; Log viewer test
          (let ((lbuf (che-base-emacs-logs-open "em" '(:limit 10) tmp)))
            (with-current-buffer lbuf
              (should (string-match-p "Workbench check" (buffer-string))))
            (kill-buffer lbuf))
          ;; Reverse 5 editor tools
          (let ((r1 nil) (r2 nil) (r3 nil) (r4 nil) (r5 nil))
            (che-tools-dispatch
             reg (che-tool-call-create :id "e1" :name "emacs_eval_read"
                                        :arguments '((expr . "(boundp 'emacs-version)")))
             nil (lambda (r) (setq r1 r)))
            (with-current-buffer (find-file-noselect sample-f)
              (che-tools-dispatch
               reg (che-tool-call-create :id "e2" :name "emacs_buffer_read"
                                          :arguments `((buffer . ,(buffer-name))))
               nil (lambda (r) (setq r2 r))))
            (che-tools-dispatch
             reg (che-tool-call-create :id "e3" :name "emacs_diagnostics" :arguments nil)
             nil (lambda (r) (setq r3 r)))
            (che-tools-dispatch
             reg (che-tool-call-create :id "e4" :name "emacs_jump"
                                        :arguments `((path . ,sample-f) (line . 1)))
             nil (lambda (r) (setq r4 r)))
            (che-tools-dispatch
             reg (che-tool-call-create :id "e5" :name "emacs_diff_preview"
                                        :arguments '((path . "sample.el") (old_text . "a") (new_text . "b")))
             nil (lambda (r) (setq r5 r)))
            (should (and r1 (che-tool-result-ok r1) (string= (che-tool-result-content r1) "t")))
            (should (and r2 (che-tool-result-ok r2) (string-match-p "defun demo" (che-tool-result-content r2))))
            (should (and r3 (che-tool-result-ok r3)))
            (should (and r4 (che-tool-result-ok r4)))
            (should (and r5 (che-tool-result-ok r5)))))
      (when (buffer-live-p buf) (kill-buffer buf))
      (when-let* ((d (plist-get rt :dispose))) (funcall d))
      (delete-directory tmp t))))

(ert-deftest che-m1-emacs-workbench-echo-isolation-and-errors ()
  "Pending prompt, sync failures, workbench isolation, and runtime cwd."
  (let* ((tmp (make-temp-file "che-em-" t))
         (other (make-temp-file "che-caller-" t))
         (rt (che-assembly-emacs-client-create
              (list :profile "em-ui" :cwd tmp :root-dir tmp)))
         (buf nil)
         captured)
    (unwind-protect
        (progn
          (let ((default-directory other))
            (setq buf (che-emacs-open rt "*che-test-echo*")))
          (should (buffer-live-p buf))
          (with-current-buffer buf
            (should (string= default-directory
                             (file-name-as-directory (expand-file-name tmp))))
            ;; Workbench owns its faces and keeps global font-lock out.
            (font-lock-mode 1)
            (should-not font-lock-mode)
            (should (get-text-property 1 'face))
            ;; Internal UI writes must not fan out through after-change hooks.
            (let ((hits 0))
              (add-hook 'after-change-functions
                        (lambda (&rest _) (setq hits (1+ hits))) nil t)
              (setq che-base-emacs--state
                    (plist-put che-base-emacs--state :status 'running))
              (che-base-emacs-ui-render-now buf)
              (should (= hits 0))))
          ;;; A pending prompt is visible before the fake run completes.
          (cl-letf (((symbol-function 'che-loop-run)
                     (lambda (opts)
                       (setq captured opts)
                       (list :abort #'ignore :steer #'ignore
                             :status (lambda () 'running)))))
            (with-current-buffer buf
              (che-emacs-send "pending test" (current-buffer))))
          (with-current-buffer buf
            (should (string-match-p (regexp-quote "> pending test")
                                    (buffer-string)))
            (should (eq (plist-get che-base-emacs--state :status) 'running)))
          ;; Separate renders start with coincident, empty region markers.
          (let ((emit (plist-get captured :on-event)))
            (with-current-buffer buf
              (che-base-emacs-ui-set-input-text "draft")
              (funcall emit '(:type thinking_delta :text "first thought"))
              (che-base-emacs-ui-render-now buf)
              (funcall emit '(:type text_delta :text "first paragraph\n\npartial"))
              (che-base-emacs-ui-render-now buf)
              (funcall emit '(:type thinking_delta :text " continued"))
              (funcall emit '(:type text_delta :text " answer"))
              (che-base-emacs-ui-render-now buf)
              (save-excursion
                (goto-char (point-min))
                (dolist (part '("> pending test" "first thought continued"
                                "first paragraph" "partial answer" "che> draft"))
                  (should (search-forward part nil t))))
              (should (= 1 (how-many "first paragraph" (point-min) (point-max))))
              (should (equal "draft" (che-base-emacs-ui-input-text)))))
          (let ((on-done (plist-get captured :on-done)))
            (should (functionp on-done))
            (funcall on-done (list :status 'done :answer "OK" :summary nil)))
          (with-current-buffer buf
            (should (eq (plist-get che-base-emacs--state :status) 'done))
            (should-not (string-match-p "first thought\\|first paragraph\\|partial" (buffer-string)))
            (should (equal "draft" (che-base-emacs-ui-input-text)))
            (should-not (plist-get che-base-emacs--state :pending-prompt))
            (should (= (length (plist-get che-base-emacs--state :turns)) 1))
            (should (= (how-many (regexp-quote "> pending test")
                                 (point-min) (point-max))
                       1)))
          ;;; Synchronous run-creation failures still finish the UI state.
          (cl-letf (((symbol-function 'che-loop-run)
                     (lambda (_opts) (error "mock send failure"))))
            (with-current-buffer buf
              (che-emacs-send "sync failure" (current-buffer))))
          (with-current-buffer buf
            (should (eq (plist-get che-base-emacs--state :status) 'error))
            (should-not (plist-get che-base-emacs--state :pending-prompt))
            (should (= (length (plist-get che-base-emacs--state :turns)) 2))
            (should (string-match-p (regexp-quote "> sync failure")
                                    (buffer-string)))
            (should (string-match-p (regexp-quote "[error] mock send failure")
                                    (buffer-string)))))
      (when (buffer-live-p buf) (kill-buffer buf))
      (when-let* ((d (plist-get rt :dispose))) (funcall d))
      (delete-directory tmp t)
      (delete-directory other t))))

(ert-deftest che-m1-emacs-color-badge-without-svg ()
  "A graphical display without SVG still shows the running palette."
  (cl-letf (((symbol-function 'display-graphic-p) (lambda (&optional _) t))
            ((symbol-function 'display-color-p) (lambda (&optional _) t))
            ((symbol-function 'image-type-available-p) (lambda (_) nil)))
    (let* ((badge (che-base-emacs-ui--status-badge 'running))
           (face (get-text-property 0 'face badge)))
      (should (equal (plist-get face :background) "#1d4ed8"))
      (should (equal (plist-get face :foreground) "#ffffff")))))

(ert-deftest che-workbench-review-without-approval ()
  "Inspect a pending patch without dispatch, then review a deleted file."
  (let* ((patch "*** Delete File: removed.txt\n")
         (summary '((command_results . [((status . "error") (exit_code . 7))])
                    (files_changed . [((op . "delete") (path . "removed.txt") (diff . "-gone\n"))])))
         (pending (list :tool "apply_patch" :proposal (list (cons 'patch patch))
                        :resolve-fn (lambda (_) (ert-fail "Review must not grant approval")))))
    (unwind-protect
        (save-window-excursion
          (with-temp-buffer
            (che-base-emacs-ui--insert-shelf-content (list :pending-approval pending))
            (goto-char (point-min))
            (search-forward "[Review]")
            (button-activate (button-at (1- (point))))
            (with-current-buffer "*che-proposal*"
              (should buffer-read-only)
              (should (string-search patch (buffer-string))))
            (che-base-emacs-ui--insert-action-bar "" summary nil nil nil)
            (goto-char (point-min))
            (search-forward "1 files")
            (button-activate (button-at (1- (point))))
            (with-current-buffer "*che-work-shelf*"
              (should (string-search "exit 7" (buffer-string)))
              (goto-char (point-min))
              (search-forward "[Diff]")
              (button-activate (button-at (1- (point)))))
            (with-current-buffer "*che-diff:removed.txt*"
              (should (string-search "-gone" (buffer-string))))))
      (dolist (name '("*che-proposal*" "*che-work-shelf*" "*che-diff:removed.txt*"))
        (when (get-buffer name) (kill-buffer name))))))

(ert-deftest che-workbench-protect-dirty-buffer ()
  "An unsaved local edit must survive a competing file tool call."
  (let* ((path (make-temp-file "che-dirty-" nil ".txt" "original"))
         (buf (find-file-noselect path)) result)
    (unwind-protect
        (progn
          (with-current-buffer buf (goto-char (point-max)) (insert " draft"))
          (che-tools-fs-write "w" (list (cons 'path path) '(content . "overwrite"))
                              nil (lambda (r) (setq result r)))
          (should-not (che-tool-result-ok result))
          (should (equal "original" (che-host-read-file path)))
          (should (equal "original draft" (with-current-buffer buf (buffer-string)))))
      (with-current-buffer buf (set-buffer-modified-p nil))
      (kill-buffer buf)
      (delete-file path))))

(ert-deftest che-workbench-editor-tool-boundaries ()
  "Editor review shares the edit guard, and buffer offsets return the requested lines."
  (require 'che-base-emacs-tools)
  (let* ((tmp (make-temp-file "che-editor-" t))
         (path (expand-file-name "sample" tmp))
         (args '((path . "sample") (old_text . "abc") (new_text . "ok") (auto_apply . t)))
         (ctx (list :cwd tmp))
         (reg (che-tools-default-registry)))
    (che-base-emacs-register-tools reg)
    (unwind-protect
        (cl-labels ((run (name params)
                      (let (res)
                        (che-tools-dispatch reg (che-tool-call-create
                                                 :id "review" :name name :arguments params)
                                            ctx (lambda (r) (setq res r)))
                        res)))
          (with-temp-buffer
            (insert "first\nsecond\n")
            (let ((r (run "emacs_buffer_read" (list (cons 'buffer (buffer-name)) '(offset . 2)))))
              (should (string-search "second" (che-tool-result-content r)))
              (should-not (string-search "first" (che-tool-result-content r)))))
          (should-not (che-tool-result-ok
                       (run "emacs_eval_read" '((expr . "(boundp (intern \"not-a-query\"))")))))
          (che-host-write-file path "abc\nabc\n" #o755)
          (should-not (che-tool-result-ok (run "emacs_apply_diff_review" args)))
          (should (equal (che-host-read-file path) "abc\nabc\n"))
          (che-host-write-file path "abc\n" #o755)
          (let ((r (run "emacs_apply_diff_review" args)))
            (should (che-tool-result-ok r))
            (should (che-tool-result-diff-stats r))
            (should (equal (che-host-read-file path) "ok\n"))
            (should (= (file-modes path) #o755))))
      (when (get-buffer "*che-diff-review:sample*") (kill-buffer "*che-diff-review:sample*"))
      (delete-directory tmp t))))

(provide 'test-m1-emacs-workbench)
;;; test-m1-emacs-workbench.el ends here
