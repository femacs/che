#!/usr/bin/env emacs -Q -batch -l
;;; run-tests.el --- Test runner for che -*- lexical-binding: t -*-

;; Copyright (C) 2026 che contributors

;; Author: che contributors
;; Keywords: tests

;; This file is not part of GNU Emacs.

;;; Commentary:

;; Run all che tests. Execute with:
;;   emacs -Q -batch -l tests/run-tests.el

;;; Code:

(require 'ert)
(require 'json)
(require 'seq)
(require 'subr-x)

(defvar che-test-run-root nil)

;; Setup load paths
(setq che-test-run-root (make-temp-file "che-tests-" t))

(defun che-test-run--revision ()
  "Return the exact tested Git revision."
  (string-trim
   (with-temp-buffer
     (unless (zerop (process-file "git" nil t nil "rev-parse" "HEAD"))
       (error "Cannot resolve implementation revision"))
     (buffer-string))))

(defun che-test-run--tree-clean-p ()
  "Return non-nil when the tested worktree is clean."
  (string-empty-p
   (with-temp-buffer
     (unless (zerop (process-file "git" nil t nil "status" "--porcelain"))
       (error "Cannot inspect implementation worktree"))
     (string-trim (buffer-string)))))

(defun che-test-run--test-records (names)
  "Return bounded result records for canonical test NAMES."
  (vconcat
   (mapcar
    (lambda (name)
      (let* ((test (ert-get-test (intern name)))
             (result (and test (ert-test-most-recent-result test))))
        `((test . ,name)
          (passed . ,(if (and result (ert-test-passed-p result))
                         t :json-false)))))
    names)))

(defun che-test-run--successful-p (stats)
  "Return non-nil only when ERT STATS contain an entirely passing run."
  (and (not (ert--stats-aborted-p stats))
       (zerop (ert--stats-failed-expected stats))
       (zerop (ert--stats-failed-unexpected stats))
       (zerop (ert--stats-passed-unexpected stats))
       (zerop (ert--stats-skipped stats))))

(defun che-test-run--selector ()
  "Return the optional focused ERT selector from the environment."
  (let ((selector (getenv "CHAT_TEST_SELECTOR")))
    (if (and selector (not (string-empty-p selector))) selector t)))

(defun che-test-run--write-record (stats)
  "Write the optional canonical record derived from ERT STATS."
  (let ((output (getenv "CHAT_CANONICAL_OUTPUT")))
    (when output
      (let* ((names (che-coding-acceptance--canonical-test-names))
             (tests (che-test-run--test-records names))
             (total (length names))
             (passed
              (seq-count (lambda (record) (eq t (alist-get 'passed record)))
                         tests))
             (skipped (ert--stats-skipped stats))
             (unexpected (+ (ert--stats-passed-unexpected stats)
                            (ert--stats-failed-unexpected stats)))
             (failed (- total passed skipped))
             (record
              `((schemaVersion . 1)
                (implementationRevision . ,(che-test-run--revision))
                (implementationTreeClean .
                                         ,(if (che-test-run--tree-clean-p)
                                              t :json-false))
                (measuredAt . ,(format-time-string "%FT%T%z"))
                (summary . ((total . ,total) (passed . ,passed)
                            (failed . ,failed) (skipped . ,skipped)
                            (unexpected . ,unexpected)))
                (tests . ,tests)))
             (json-encoding-pretty-print t))
        (make-directory (file-name-directory (expand-file-name output)) t)
        (with-temp-file output
          (insert (json-encode record) "\n"))))))

(let ((exit-code 1))
  (unwind-protect
      (let ((test-dir (file-name-directory load-file-name)))
        (setq default-directory
              (file-name-as-directory
               (file-truename (expand-file-name ".." test-dir))))
        ;; Bind only the state paths this run owns, BEFORE che.el is loaded, so
        ;; every child keeps the environment identity the operator set.  HOME and
        ;; CODEX_HOME are deliberately left alone: redefining them made the child
        ;; claim another runtime's identity, and a gate could then classify live
        ;; persisted running records that belong to a different runtime.  This is
        ;; test isolation, not the product's multi-runtime ownership fix.
        (setq che-state-dir che-test-run-root)
        (setq che-session-directory (expand-file-name "sessions/" che-test-run-root))
        (setq che-task-directory (expand-file-name "tasks/" che-test-run-root))
        (setq che-execution-directory (expand-file-name "executions/" che-test-run-root))
        (setq che-timer-directory (expand-file-name "timers/" che-test-run-root))
        (setq che-connection-profile-file
              (expand-file-name "connection-profiles.json" che-test-run-root))
        (setq auth-sources (list (expand-file-name "authinfo" che-test-run-root)))
        (dolist (entry '((che-notes-directory . "notes/")
                         (che-knowledge-directory . "knowledge/")
                         (che-memory-directory . "memory/")
                         (che-memory-file . "memory.md")
                         (che-work-context-directory . "work-context/")
                         (che-work-directory . "work/")
                         (che-workspace-directory . "workspaces/")
                         (che-worktree-directory . "worktrees/")
                         (che-repl-directory . "repl/")
                         (che-scratch-directory . "scratch/")
                         (che-checkpoint-directory . "checkpoints/")
                         (che-eval-directory . "evaluations/")
                         (che-attachment-directory . "attachments/")
                         (che-subagent-directory . "subagents/")
                         (che-legacy-session-export-directory . "legacy-export/")
                         (che-input-history-file . "input-history.eld")
                         (che-settings-file . "settings.json")
                         (che-project-global-agents-file . "AGENTS.md")
                         (che-agent-profile-user-directory . "agents/")
                         (che-skill-user-directory . "skills/")))
          (set (car entry) (expand-file-name (cdr entry) che-test-run-root)))
        (setq che-tool-forge-directory (expand-file-name "tools/" che-test-run-root))
        ;; Never import the operator's shared rules into deterministic fixtures.
        (setq che-project-shared-agents-files nil)
        (setq che-edit-backup-directory (expand-file-name "backups/" che-test-run-root))
        (setq che-code-intel-index-directory (expand-file-name "index/" che-test-run-root))
        (setq che-log-file (expand-file-name "chat.log" che-test-run-root))
        (make-directory che-session-directory t)
        (make-directory che-tool-forge-directory t)
        (make-directory che-edit-backup-directory t)
        (make-directory che-code-intel-index-directory t)
        (make-directory che-task-directory t)
        (make-directory che-execution-directory t)
        (make-directory che-timer-directory t)
        (add-to-list 'load-path (expand-file-name "unit" test-dir))
        (load (expand-file-name "test-paths.el" test-dir) nil t)
        (load (expand-file-name "unit/test-helper.el" test-dir) nil t)
        ;; Startup configuration belongs to the developer, not the suite.
        ;; Remove this temporary advice before config-loading tests run.
        (let ((skip-startup-config (lambda (&rest _args) nil)))
          (advice-add 'che-load-config-files :override skip-startup-config)
          (unwind-protect
              (load (expand-file-name "../che.el" test-dir) nil t)
            (advice-remove 'che-load-config-files skip-startup-config)))
        (dolist (test-file (directory-files
                            (expand-file-name "unit" test-dir)
                            t "^test-.*\\.el$"))
          (message "Loading %s..." (file-name-nondirectory test-file))
          (load test-file nil t))
        (let* ((ert-batch-backtrace-right-margin 120)
               (stats (ert-run-tests-batch (che-test-run--selector))))
          (che-test-run--write-record stats)
          (setq exit-code (if (che-test-run--successful-p stats) 0 1))))
    (when (and che-test-run-root
               (file-directory-p che-test-run-root))
      (delete-directory che-test-run-root t)))
  (kill-emacs exit-code))

;;; run-tests.el ends here
