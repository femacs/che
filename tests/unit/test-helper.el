;;; test-helper.el --- Test utilities for chat.el -*- lexical-binding: t -*-

;; Copyright (C) 2026 chat.el contributors

;; Author: chat.el contributors
;; Keywords: tests

;; This file is not part of GNU Emacs.

;;; Commentary:

;; Helper functions and macros for chat.el unit tests.

;;; Code:

(require 'ert)
(require 'cl-lib)

;; Share the same module lookup rules across all tests.
(load (expand-file-name "../test-paths.el" (file-name-directory load-file-name)) nil t)

;; The suite's assertions are written in English, so the language is
;; pinned rather than taken from whatever locale the machine has.  A test
;; that cares about translation sets `chat-language' itself.
(require 'chat-i18n)
(setq chat-language 'en)

;; Runtime approval grants are written to disk in normal use.  The suite runs
;; on a developer's machine, so it is pointed away from their file and
;; persistence is off unless a test asks for it: a run of the tests must not
;; be able to grant anything in the Emacs they use afterwards.
(require 'chat-approval-grants)
(setq chat-approval-grants-file
      (expand-file-name "chat-test-approvals.eld" temporary-file-directory))
(setq chat-approval-grants-persist nil)

(defmacro chat-test-with-grants (&rest body)
  "Execute BODY with an empty, non-persistent runtime grant store."
  `(let ((chat-approval--runtime-grants nil)
         (chat-approval--runtime-grants-loaded t)
         (chat-approval-grants-persist nil)
         (chat-approval-user-grants nil))
     ,@body))

;; Create temporary test directory
(defmacro chat-test-with-temp-dir (&rest body)
  "Execute BODY with a temporary directory that is cleaned up afterwards."
  `(let ((temp-dir (make-temp-file "chat-test-" t)))
     (unwind-protect
         (let* ((chat-state-dir (make-temp-file "chat-state-" t))
                (chat-session-directory (expand-file-name "sessions/" chat-state-dir))
                (chat-task-directory (expand-file-name "tasks/" chat-state-dir))
                (chat-task--registry (make-hash-table :test 'equal))
                (chat-task--loaded-p t)
                (chat-task--scheduling-p nil)
                (chat-timer-directory (expand-file-name "timers/" chat-state-dir))
                (chat-timer--registry (make-hash-table :test 'equal))
                (chat-timer--live-handles (make-hash-table :test 'equal))
                (chat-timer--live-await-callbacks
                 (make-hash-table :test 'equal))
                (chat-timer--continuation-handlers
                 (make-hash-table :test 'eq))
                (chat-timer--loaded-p t)
                (chat-timer--heartbeat-handle nil)
                (chat-tool-forge-directory (expand-file-name "tools/" chat-state-dir))
                (chat-edit-backup-directory (expand-file-name "backups/" chat-state-dir))
                (chat-code-intel-index-directory (expand-file-name "index/" chat-state-dir))
                (chat-log-file (expand-file-name "chat.log" chat-state-dir)))
           (make-directory chat-session-directory t)
           (make-directory chat-tool-forge-directory t)
           (make-directory chat-edit-backup-directory t)
           (make-directory chat-code-intel-index-directory t)
           (unwind-protect
               (progn ,@body)
             (when (file-directory-p chat-state-dir)
               (delete-directory chat-state-dir t))))
       (when (file-directory-p temp-dir)
         (delete-directory temp-dir t)))))

;; Silence messages during tests
(defmacro chat-test-silently (&rest body)
  "Execute BODY with messages suppressed."
  `(let ((inhibit-message t))
     ,@body))

;; Fixture data
(defvar chat-test-fixtures-dir
  (expand-file-name "../fixtures" (file-name-directory load-file-name))
  "Directory containing test fixtures.")

;; Assertion helpers
(defun chat-test-assert-plist-has (plist key)
  "Assert that PLIST contains KEY."
  (should (plist-member plist key)))

(defun chat-test-assert-string-contains (string substring)
  "Assert that STRING contains SUBSTRING."
  (should (string-match-p (regexp-quote substring) string)))

(provide 'test-helper)
;;; test-helper.el ends here
