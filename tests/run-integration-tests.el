#!/usr/bin/env emacs -Q -batch -l
;;; run-integration-tests.el --- Integration test runner for che -*- lexical-binding: t -*-

(require 'ert)

(defvar che-test-run-root nil)

(setq che-test-run-root (make-temp-file "che-integration-tests-" t))

(unwind-protect
    (let ((test-dir (file-name-directory load-file-name)))
      (setq default-directory
            (file-name-as-directory
             (file-truename (expand-file-name ".." test-dir))))
      (setq che-session-directory (expand-file-name "sessions/" che-test-run-root))
      (setq che-tool-forge-directory (expand-file-name "tools/" che-test-run-root))
      (setq che-edit-backup-directory (expand-file-name "backups/" che-test-run-root))
      (setq che-code-intel-index-directory (expand-file-name "index/" che-test-run-root))
      (setq che-log-file (expand-file-name "chat.log" che-test-run-root))
      (make-directory che-session-directory t)
      (make-directory che-tool-forge-directory t)
      (make-directory che-edit-backup-directory t)
      (make-directory che-code-intel-index-directory t)
      (setenv "HOME" che-test-run-root)
      (add-to-list 'load-path (expand-file-name "unit" test-dir))
      (add-to-list 'load-path (expand-file-name "integration" test-dir))
      (load (expand-file-name "test-paths.el" test-dir) nil t)
      (load (expand-file-name "unit/test-helper.el" test-dir) nil t)
      (load (expand-file-name "../che.el" test-dir) nil t)
      (dolist (test-file (directory-files
                          (expand-file-name "integration" test-dir)
                          t "^test-.*\\.el$"))
        (message "Loading %s..." (file-name-nondirectory test-file))
        (load test-file nil t))
      (let ((ert-batch-backtrace-right-margin 120))
        (ert-run-tests-batch-and-exit)))
  (when (and che-test-run-root
             (file-directory-p che-test-run-root))
    (delete-directory che-test-run-root t)))

;;; run-integration-tests.el ends here
