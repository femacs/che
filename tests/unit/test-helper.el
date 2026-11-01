;;; test-helper.el --- Test utilities for che -*- lexical-binding: t -*-

;; Copyright (C) 2026 che contributors

;; Author: che contributors
;; Keywords: tests

;; This file is not part of GNU Emacs.

;;; Commentary:

;; Helper functions and macros for che unit tests.

;;; Code:

(require 'ert)
(require 'cl-lib)
(require 'seq)

;; Share the same module lookup rules across all tests.
(load (expand-file-name "../test-paths.el" (file-name-directory load-file-name)) nil t)

;; The suite's assertions are written in English, so the language is
;; pinned rather than taken from whatever locale the machine has.  A test
;; that cares about translation sets `che-language' itself.
(require 'che-i18n)
(setq che-language 'en)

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
(require 'che-authorization)
(setq che-authorization-file
      (expand-file-name "che-test-authorizations.eld" temporary-file-directory))
(setq che-authorization-persist nil)

(declare-function che-tool-forge-register "che-tool-forge" (tool))
(declare-function che-forged-tool-owner "che-tool-forge" (tool))
(declare-function che-forged-tool-sensitivity "che-tool-forge" (tool))
(declare-function che-forged-tool-effects "che-tool-forge" (tool))

(defun che-test-register-tool (tool)
  "Register TOOL after completing its neutral test-only permissions."
  (unless (che-forged-tool-owner tool)
    (setf (che-forged-tool-owner tool) 'test))
  (unless (che-forged-tool-sensitivity tool)
    (setf (che-forged-tool-sensitivity tool) 'project))
  (unless (che-forged-tool-effects tool)
    (setf (che-forged-tool-effects tool) '(read)))
  (che-tool-forge-register tool))

(defmacro che-test-with-authorizations (&rest body)
  "Execute BODY with an empty, non-persistent authorization store."
  `(let ((che-authorization--persistent-records nil)
         (che-authorization--persistent-loaded t)
         (che-authorization-persist nil))
     ,@body))

(require 'che-execution-store)
(defvar che-execution-directory)

(defun che-test-await (predicate &optional seconds)
  "Pump the isolated batch event loop until PREDICATE, bounded by SECONDS."
  (let ((deadline (+ (float-time) (or seconds 5))))
    (while (and (not (funcall predicate)) (< (float-time) deadline))
      (accept-process-output nil 0.01)))
  (should (funcall predicate)))

(defun che-test-close-owned-session-writers (roots)
  "Close only Session workers below this fixture's ROOTS before removing files."
  (when (boundp 'che-session-store--stores)
    (let (stores writers)
      (maphash
       (lambda (key store)
         (when (seq-some (lambda (root) (file-in-directory-p (car key) root)) roots)
           (push store stores)
           (push (che-session-store-writer store) writers)))
       che-session-store--stores)
      (dolist (store stores) (che-session-store-close store))
      (with-timeout (5 (ert-fail "Fixture Session worker cleanup timed out"))
        (while (seq-some (lambda (writer)
                          (let ((process (che-session-writer-process writer)))
                            (and process (process-live-p process)))) writers)
          (accept-process-output nil 0.01))))))

;; Create temporary test directory
(defmacro che-test-with-temp-dir (&rest body)
  "Execute BODY with a temporary directory that is cleaned up afterwards."
  `(let ((temp-dir (make-temp-file "che-test-" t)))
     (unwind-protect
         (let* ((che-state-dir (make-temp-file "che-state-" t))
                (che-execution-directory (expand-file-name "executions/" che-state-dir))
                (che-execution-store--owners (make-hash-table :test 'equal))
                (che-session-directory (expand-file-name "sessions/" che-state-dir))
                (che-checkpoint-directory (expand-file-name "checkpoints/" che-state-dir))
                (che-task-directory (expand-file-name "tasks/" che-state-dir))
                (che-notes-directory (expand-file-name "notes/" che-state-dir))
                (che-task--registry (make-hash-table :test 'equal))
                (che-task--loaded-p t)
                (che-task--scheduling-p nil)
                (che-timer-directory (expand-file-name "timers/" che-state-dir))
                (che-timer--registry (make-hash-table :test 'equal))
                (che-timer--live-handles (make-hash-table :test 'equal))
                (che-timer--live-await-callbacks
                 (make-hash-table :test 'equal))
                (che-timer--continuation-handlers
                 (make-hash-table :test 'eq))
                (che-timer--loaded-p t)
                (che-timer--heartbeat-handle nil)
                (che-tool-forge-directory (expand-file-name "tools/" che-state-dir))
                (che-edit-backup-directory (expand-file-name "backups/" che-state-dir))
                (che-code-intel-index-directory (expand-file-name "index/" che-state-dir))
                (che-log-file (expand-file-name "chat.log" che-state-dir)))
           (make-directory che-session-directory t)
           (make-directory che-tool-forge-directory t)
           (make-directory che-edit-backup-directory t)
           (make-directory che-code-intel-index-directory t)
           (unwind-protect
               (progn ,@body)
             (maphash (lambda (_root store) (che-execution-store-abort store))
                      che-execution-store--owners)
             (che-test-close-owned-session-writers (list che-state-dir temp-dir))
             (when (file-directory-p che-state-dir)
               (delete-directory che-state-dir t))))
       (when (file-directory-p temp-dir)
         (delete-directory temp-dir t)))))

;; Silence messages during tests
(defmacro che-test-silently (&rest body)
  "Execute BODY with messages suppressed."
  `(let ((inhibit-message t))
     ,@body))

;; Fixture data
(defvar che-test-fixtures-dir
  (expand-file-name "../fixtures" (file-name-directory load-file-name))
  "Directory containing test fixtures.")

;; Assertion helpers
(defun che-test-assert-plist-has (plist key)
  "Assert that PLIST contains KEY."
  (should (plist-member plist key)))

(defun che-test-assert-string-contains (string substring)
  "Assert that STRING contains SUBSTRING."
  (should (string-match-p (regexp-quote substring) string)))

(defun che-test-plan-mutate (operation session &rest arguments)
  "Await a native Plan mutation in the fixture, then read committed authority."
  (let ((handle (apply operation session arguments)))
    (when handle
      (should (che-session-store-handle-p handle))
      (che-test-store-wait (lambda () (che-session-store-handle-done-p handle)))
      (should (che-session-store-handle-committed-p handle))
      (should-not (che-session-store-handle-reason handle)))
    (che-work-plan-current session)))

(defun che-test-mode-mutate (operation session &rest arguments)
  "Await Mode publication in the fixture and return its committed record."
  (let ((handle (apply operation session arguments)))
    (should (che-session-store-handle-p handle))
    (che-test-store-wait (lambda () (che-session-store-handle-done-p handle)))
    (should (che-session-store-handle-committed-p handle))
    (should-not (che-session-store-handle-reason handle))
    (che-plan-mode-current session)))

(provide 'test-helper)
;;; test-helper.el ends here
