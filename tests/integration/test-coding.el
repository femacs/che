;;; test-coding.el --- Workspace coding workflows -*- lexical-binding: t; -*-

;;; Code:

(require 'ert)
(require 'cl-lib)
(require 'che)
(require 'che-tools)
(require 'che-policy)
(require 'che-telemetry)

(defun che-coding--run (ctx name args &optional expect-error)
  "Dispatch NAME and ARGS through the real registry in CTX."
  (let ((deadline (+ (float-time) 6)) result)
    (che-tools-dispatch (che-tools-default-registry)
                        (che-tool-call-create :id "coding" :name name :arguments args)
                        ctx (lambda (value) (setq result value)))
    (while (and (not result) (< (float-time) deadline))
      (che-host-drain-events 0.02))
    (should result)
    (when (eq (not (che-tool-result-ok result)) (not expect-error))
      (ert-fail (che-tool-result-content result)))
    result))

(ert-deftest che-coding-workspace-edit-review-run ()
  "Search a subdirectory, edit, preview a move, apply and execute a check."
  (let* ((root (make-temp-file "che-flow-" t))
         (ctx (list :cwd root :session (che-session-create :profile "dev" :cwd root :root root)))
         (f (expand-file-name "src/run" root))
         (dest (expand-file-name "src/check" root))
         (patch "*** Begin Patch\n*** Update File: run\n*** Move to: check\n@@\n-(princ \"green\")\n+(princ \"passed\")\n*** Add File: note\n+ok\n*** End Patch\n")
         (args (list '(cwd . "src") (cons 'patch patch)))
         (preview (cons '(dry_run . t) args)))
    (unwind-protect
        (progn
          (che-host-write-file f ";; [HELLO]\n(princ \"red\")\n" #o755)
          (dolist (fallback '(nil t))
            (let ((find (symbol-function 'che-host-executable-find)))
              (cl-letf (((symbol-function 'che-host-executable-find)
                         (lambda (exe) (unless fallback (funcall find exe)))))
                (should (string-search "run" (che-tool-result-content
                                              (che-coding--run ctx "glob" '((path . "src") (pattern . "r*"))))))
                (should (string-search "[HELLO]" (che-tool-result-content
                                                  (che-coding--run ctx "grep"
                                                                   '((path . "src") (pattern . "[hello]")
                                                                     (literal . t) (ignore_case . t))))))
                (che-coding--run ctx "grep" '((path . "src") (pattern . "[")) t))))
          (che-coding--run ctx "read" '((path . "src/run")))
          (let* ((r (che-coding--run ctx "edit"
                                     '((path . "src/run")
                                       (edits . [((old_string . "red") (new_string . "green"))
                                                 ((old_string . "HELLO") (new_string . "red"))]))))
                 (ds (che-tool-result-diff-stats r)))
            (should (= 2 (plist-get ds :added)))
            (should (plist-get (car (plist-get ds :files)) :diff)))
          (should (equal ";; [red]\n(princ \"green\")\n" (che-host-read-file f)))
          (should (eq 'allow (plist-get (che-policy-evaluate
                                         (list :tool "apply_patch" :mode 'readonly
                                               :workspace root :args preview)) :decision)))
          (let ((r (che-coding--run ctx "apply_patch" preview)))
            (should-not (che-tool-result-diff-stats r))
            (should (string-search "+(princ \"passed\")" (che-tool-result-content r))))
          (should-not (file-exists-p dest))
          (should-not (file-exists-p (expand-file-name "src/note" root)))
          (should (file-exists-p f))
          (let* ((r (che-coding--run ctx "apply_patch" args))
                 (ds (che-tool-result-diff-stats r)))
            (should (= 3 (length (plist-get ds :files)))))
          (should-not (file-exists-p f))
          (should (= #o755 (file-modes dest)))
          (should (string-search "passed" (che-tool-result-content
                                           (che-coding--run ctx "bash" '((cwd . "src") (command . "grep -F passed check")))))))
      (delete-directory root t))))

(ert-deftest che-coding-explicit-dotfiles ()
  "Dot-prefixed globs opt in to hidden paths without traversing Git metadata."
  (let* ((root (make-temp-file "che-dotfiles-" t))
         (ctx (list :cwd root))
         (find (symbol-function 'che-host-executable-find)))
    (unwind-protect
        (progn
          (dolist (name '(".gitignore" ".github/workflows/build.yml" ".git/.internal"))
            (che-host-write-file (expand-file-name name root) "fixture\n"))
          (dolist (fallback '(nil t))
            (cl-letf (((symbol-function 'che-host-executable-find)
                       (lambda (exe) (unless fallback (funcall find exe)))))
              (cl-labels ((files (pat)
                            (che-tool-result-content
                             (che-coding--run ctx "glob" (list (cons 'pattern pat))))))
                (should (equal ".gitignore" (files ".*")))
                (should (equal ".github/workflows/build.yml" (files ".github/**/*.yml")))
                (should (string-search
                         "workflows/build.yml"
                         (che-tool-result-content
                          (che-coding--run ctx "grep" '((path . ".github") (glob . "*.yml")
                                                         (pattern . "fixture"))))))
                (should (equal "No matching files" (files "**/*")))))))
      (delete-directory root t))))

(ert-deftest che-coding-multifile-unified-and-rollback ()
  "Keep file boundaries and restore previous writes if the second commit fails."
  (let* ((root (make-temp-file "che-multi-" t))
         (ctx (list :cwd root))
         (a (expand-file-name "a" root))
         (b (expand-file-name "b" root))
         (patch "--- a/a\n+++ b/a\n@@ -2 +2 @@\n-old\n+one\n--- a/b\n+++ b/b\n@@ -1 +1 @@\n-old\n+two\n")
         (args (list (cons 'patch patch))))
    (unwind-protect
        (progn
          (che-host-write-file a "old\r\nold\r\n" #o750)
          (che-host-write-file b "old\n")
          (let ((write (symbol-function 'che-host-write-file)) (n 0))
            (cl-letf (((symbol-function 'che-host-write-file)
                       (lambda (&rest params)
                         (cl-incf n)
                         (if (= n 2) (error "Injected write failure") (apply write params)))))
              (should (string-search "Injected" (che-tool-result-content
                                                (che-coding--run ctx "apply_patch" args t))))
              (should (= n 3))))
          (should (= (file-modes a) #o750))
          (should (equal (che-host-read-file a) "old\r\nold\r\n"))
          (che-coding--run ctx "apply_patch" args)
          (should (equal (che-host-read-file a) "old\r\none\r\n"))
          (should (equal (che-host-read-file b) "two\n"))
          (che-coding--run ctx "apply_patch"
                           '((patch . "--- a/b\n+++ /dev/null\n@@ -1 +0,0 @@\n-two\n--- /dev/null\n+++ b/new\n@@ -0,0 +1 @@\n+added\n\\ No newline at end of file\n")))
          (should-not (file-exists-p b))
          (should (equal "added" (che-host-read-file (expand-file-name "new" root)))))
      (delete-directory root t))))

(ert-deftest che-coding-concurrent-changes ()
  "Reject stale files and overlapping edits without losing external changes."
  (let* ((root (make-temp-file "che-stale-" t))
         (ctx (list :cwd root :session (che-session-create :cwd root :root root :profile "dev")))
         (f (expand-file-name "a" root)))
    (unwind-protect
        (progn
          (che-host-write-file f "one\n")
          (che-coding--run ctx "read" '((path . "a")))
          (che-host-write-file f "one\nexternal\n")
          (che-coding--run ctx "edit" '((path . "a") (old_string . "one") (new_string . "2")) t)
          (che-coding--run ctx "write" '((path . "a") (content . "lost")) t)
          (che-coding--run ctx "apply_patch" '((patch . "*** Delete File: a\n")) t)
          (che-coding--run ctx "read" '((path . "a")))
          (che-coding--run ctx "edit"
                           '((path . "a")
                             (edits . [((old_string . "one") (new_string . "two"))
                                       ((old_string . "on") (new_string . "x"))])) t)
          (che-coding--run ctx "edit" '((path . "a") (old_string . "one")) t)
          (che-coding--run ctx "write" '((path . "a")) t)
          (che-coding--run ctx "apply_patch" '((patch . "*** Add File: a\n+lost\n")) t)
          (should (equal "one\nexternal\n" (che-host-read-file f)))
          (che-coding--run ctx "edit" '((path . "a") (old_string . "one") (new_string . "two")))
          (should (equal "two\nexternal\n" (che-host-read-file f))))
      (delete-directory root t))))

(ert-deftest che-coding-plan-review ()
  "Only a temporary plan can request restoration of its original mode."
  (let* ((root (make-temp-file "che-plan-" t))
         (s (che-session-create :profile "dev" :cwd root :root root :approve-mode 'default))
         (ctx (list :cwd root :session s))
         (req (list :mode 'readonly :tool "plan_exit" :session s))
         decision)
    (unwind-protect
        (progn
          (should (eq 'deny (plist-get (che-policy-evaluate req) :decision)))
          (che-coding--run ctx "plan_enter" nil)
          (should (eq 'ask (plist-get (che-policy-evaluate req) :decision)))
          (che-policy-authorize req nil (lambda (d) (setq decision d)))
          (should (eq 'deny (plist-get decision :decision)))
          (che-policy-authorize req (lambda (_ cb) (funcall cb t)) (lambda (d) (setq decision d)))
          (should (eq 'allow (plist-get decision :decision)))
          (che-coding--run ctx "plan_exit" '((mode . "full-auto")))
          (should (eq 'default (che-session-approve-mode s)))
          (che-coding--run ctx "plan_exit" nil t))
      (delete-directory root t))))

(ert-deftest che-coding-command-report ()
  "Report real exit codes separately from a job that was only started."
  (let* ((col (che-telemetry-new-collector "r" "s" 1))
         (ctx (list :cwd default-directory))
         (ok (che-coding--run ctx "bash" '((command . "exit 0"))))
         (bad (che-coding--run ctx "bash" '((command . "exit 7")) t)))
    (che-telemetry-record-tool col "bash" ok)
    (che-telemetry-record-tool col "bash" bad)
    (che-telemetry-record-tool col "bash"
                               (che-tool-result-create :ok t :metadata '((job_id . "bg"))))
    (let ((report (che-telemetry-command-report (che-telemetry-finalize col 'done "finished"))))
      (should (string-search "done  exit 0" report))
      (should (string-search "error  exit 7" report))
      (should (string-suffix-p "started" report)))
    (che-telemetry-record-tool col "bash_status"
                               (che-tool-result-create :ok t :metadata
                                                       '((job_id . "bg") (status . "error") (exit_code . 2))))
    (let ((report (che-telemetry-command-report (che-telemetry-finalize col 'done "finished"))))
      (should-not (string-search "started" report))
      (should (string-search "error  exit 2" report)))))

(provide 'test-coding)
;;; test-coding.el ends here
