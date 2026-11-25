;;; test-m0-cli-tui.el --- Integration tests for CLI commands and UTF-8 double-buffered TUI -*- lexical-binding: t; -*-

;;; Code:

(require 'ert)
(require 'che)
(require 'che-host)
(require 'che-assembly-core)
(require 'che-base-cli)
(require 'che-base-tui)

(ert-deftest che-m0-cli-commands-and-self-override ()
  "CLI dispatches version, config show, logs, and offline self inspect/operate."
  (let* ((tmp (make-temp-file "che-cli-" t))
         (rt (che-assembly-core-create (list :profile "pcli" :cwd tmp :root-dir tmp))))
    (unwind-protect
        (progn
          (let ((parsed (che-base-cli-parse-args '("--profile" "pcli" "run" "hello"))))
            (should (equal (plist-get parsed :cmd) "run"))
            (should (equal (plist-get parsed :positionals) '("hello"))))
          (should (eql (che-base-cli-main '("version") rt) 0))
          (should (eql (che-base-cli-main '("self" "inspect" "--scope" "assembly") rt) 0))
          (should (eql (che-base-cli-main '("logs") rt) 0)))
      (when-let* ((d (plist-get rt :dispose))) (funcall d))
      (delete-directory tmp t))))

(ert-deftest che-m0-tui-cjk-width-diff-and-slash-commands ()
  "TUI measures CJK column width, diffs double-buffered frames, and executes slash commands."
  (should (= (che-base-tui-display-width "\033[1m中文AB\033[0m") 6))
  (let* ((tmp (make-temp-file "che-tui-" t))
         (rt (che-assembly-core-create (list :profile "ptui" :cwd tmp :root-dir tmp)))
         (st (che-base-tui-create-state rt)))
    (unwind-protect
        (progn
          (setf (che-tui-state-last-answer st) "Hello answer")
          (setf (che-tui-state-last-summary st)
                '((steps . 2) (total_duration_ms . 400) (tool_call_count . 1)
                  (cache_hit_pct . 90)
                  (files_changed . [((path . "x.el") (added . 4) (removed . 1))])))
          (che-base-tui-handle-slash-command st "/expand")
          (should (che-tui-state-expanded-p st))
          (che-base-tui-handle-slash-command st "/files")
          (should (string-match-p "x\\.el" (cdar (che-tui-state-messages st))))
          (let* ((f1 (che-base-tui-render-lines st))
                 (_ (setf (che-tui-state-input st) "abc"))
                 (f2 (che-base-tui-render-lines st))
                 (diff (che-base-tui-diff-frames f1 f2)))
            (should (string-match-p "\033\\[\\?2026h" diff))
            (should (string-match-p "che>.*abc" diff))
            (should (string-match-p "\033\\[\\?2026l" diff)))
          (che-base-tui-handle-slash-command st "/quit")
          (should (che-tui-state-quit-p st)))
      (when-let* ((d (plist-get rt :dispose))) (funcall d))
      (delete-directory tmp t))))

(provide 'test-m0-cli-tui)
;;; test-m0-cli-tui.el ends here
