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

;; Character widths are as machine-dependent as the language.  Under a
;; Chinese locale Emacs treats ambiguous-width characters (a horizontal
;; ellipsis, ambiguous dashes, circled glyphs) as two columns, so the
;; mark, Markdown-table and title fixtures measure differently than they
;; were written and fail on the machine that also uses the interface in
;; Chinese.  The assertions use the narrow convention, so it is pinned
;; here the same way the language is.
(set-language-environment "English")

;; Persistent authorizations are written to disk in normal use.  The suite runs
;; on a developer's machine, so it is pointed away from their file and
;; persistence is off unless a test asks for it: a run of the tests must not
;; be able to grant anything in the Emacs they use afterwards.
(require 'chat-authorization)
(setq chat-authorization-file
      (expand-file-name "chat-test-authorizations.eld" temporary-file-directory))
(setq chat-authorization-persist nil)

(declare-function chat-tool-forge-register "chat-tool-forge" (tool))
(declare-function chat-forged-tool-owner "chat-tool-forge" (tool))
(declare-function chat-forged-tool-sensitivity "chat-tool-forge" (tool))
(declare-function chat-forged-tool-effects "chat-tool-forge" (tool))

(defun chat-test-register-tool (tool)
  "Register TOOL after completing its neutral test-only permissions."
  (unless (chat-forged-tool-owner tool)
    (setf (chat-forged-tool-owner tool) 'test))
  (unless (chat-forged-tool-sensitivity tool)
    (setf (chat-forged-tool-sensitivity tool) 'project))
  (unless (chat-forged-tool-effects tool)
    (setf (chat-forged-tool-effects tool) '(read)))
  (chat-tool-forge-register tool))

(defmacro chat-test-with-authorizations (&rest body)
  "Execute BODY with an empty, non-persistent authorization store."
  `(let ((chat-authorization--persistent-records nil)
         (chat-authorization--persistent-loaded t)
         (chat-authorization-persist nil))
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
