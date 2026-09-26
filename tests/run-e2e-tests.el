#!/usr/bin/env emacs -Q -batch -l
;;; run-e2e-tests.el --- Deterministic end-to-end runner -*- lexical-binding: t -*-

(require 'ert)

(defvar che-test-run-root nil)

(setq che-test-run-root (make-temp-file "che-e2e-tests-" t))

(unwind-protect
    (let ((test-dir (file-name-directory load-file-name)))
      (setq default-directory
            (file-name-as-directory
             (file-truename (expand-file-name ".." test-dir))))
      (setq che-session-directory
            (expand-file-name "sessions/" che-test-run-root)
            che-tool-forge-directory
            (expand-file-name "tools/" che-test-run-root)
            che-edit-backup-directory
            (expand-file-name "backups/" che-test-run-root)
            che-code-intel-index-directory
            (expand-file-name "index/" che-test-run-root)
            che-log-file
            (expand-file-name "chat.log" che-test-run-root))
      (dolist (directory
               (list che-session-directory che-tool-forge-directory
                     che-edit-backup-directory
                     che-code-intel-index-directory))
        (make-directory directory t))
      (setenv "HOME" che-test-run-root)
      (add-to-list 'load-path (expand-file-name "unit" test-dir))
      (add-to-list 'load-path (expand-file-name "e2e" test-dir))
      (load (expand-file-name "test-paths.el" test-dir) nil t)
      (load (expand-file-name "unit/test-helper.el" test-dir) nil t)
      (load (expand-file-name "../che.el" test-dir) nil t)
      (dolist (test-file
               (directory-files
                (expand-file-name "e2e" test-dir)
                t "^test-.*\\.el$"))
        (load test-file nil t))
      (let ((ert-batch-backtrace-right-margin 120))
        (ert-run-tests-batch-and-exit)))
  (when (and che-test-run-root
             (file-directory-p che-test-run-root))
    (delete-directory che-test-run-root t)))

;;; run-e2e-tests.el ends here
