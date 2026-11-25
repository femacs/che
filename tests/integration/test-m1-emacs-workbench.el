;;; test-m1-emacs-workbench.el --- Emacs-only integration tests for UI, Markdown & 5 reverse tools -*- lexical-binding: t; -*-
;; che-emacs-only

;;; Code:

(require 'ert)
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

(provide 'test-m1-emacs-workbench)
;;; test-m1-emacs-workbench.el ends here
