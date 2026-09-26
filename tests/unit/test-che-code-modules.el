;;; test-che-code-modules.el --- Tests for code mode support modules -*- lexical-binding: t -*-
;; Copyright (C) 2026 che contributors
;; Author: che contributors
;; Keywords: tests
;; This file is not part of GNU Emacs.
;;; Commentary:
;; Regression tests for repaired code mode support modules.
;;; Code:
(require 'ert)
(require 'cl-lib)
(require 'test-helper)
(require 'che-code)
(require 'che-code-git)
(require 'che-code-intel)
(require 'che-code-perf)
(require 'che-code-refactor)

(ert-deftest che-code-parse-explicit-edit-builds-che-edit ()
  "Test explicit code-edit JSON creates a usable `che-edit' object."
  (che-test-with-temp-dir
   (let* ((che-session-directory temp-dir)
          (source-file (expand-file-name "sample.py" temp-dir))
          (session (che-code-session-create "Explicit Edit" temp-dir source-file))
          edit)
     (with-temp-file source-file
       (insert "print('old')\n"))
     (with-temp-buffer
       (setq-local che--current-session session)
       (setq edit
             (che-code--parse-explicit-edit
              (concat "```code-edit\n"
                      "{\"type\":\"rewrite\",\"file\":\"sample.py\",\"description\":\"Rewrite file\",\"new_content\":\"print('new')\\n\"}\n"
                      "```"))))
     (should (che-edit-p edit))
     (should (file-equal-p (che-edit-file edit) source-file))
     (should (equal (che-edit-description edit) "Rewrite file"))
     (should (equal (che-edit-new-content edit) "print('new')\n")))))

(ert-deftest che-context-code-build-includes-project-agents-file ()
  "Test code context automatically includes project `AGENTS.md`."
  (che-test-with-temp-dir
   (let* ((che-session-directory temp-dir)
          (agents-file (expand-file-name "AGENTS.md" temp-dir))
          (source-file (expand-file-name "main.go" temp-dir))
          (session (che-code-session-create "Agents Context" temp-dir source-file))
          context-string)
     (with-temp-file agents-file
       (insert "Project hard rule\nAlways verify code facts first.\n"))
     (with-temp-file source-file
       (insert "package main\nfunc main() {}\n"))
     (setf (che-code-session-context-strategy session) 'minimal)
     (setq context-string
           (che-context-code-to-string
            (che-context-code-build session)))
     (should (string-match-p "Project instructions from" context-string))
     (should (string-match-p "Project hard rule" context-string))
     (should (string-match-p "Always verify code facts first" context-string)))))

(ert-deftest che-code-view-preview-creates-preview-from-pending-edit ()
  "Test preview command materializes the preview buffer from a pending edit."
  (che-test-with-temp-dir
   (let* ((che-session-directory temp-dir)
          (source-file (expand-file-name "preview.py" temp-dir))
          (session (che-code-session-create "Preview Session" temp-dir source-file))
          preview-buffer)
     (with-temp-file source-file
       (insert "print('old')\n"))
     (with-temp-buffer
       (setq-local che--current-session session)
       (che-ui-setup-buffer session)
       (setq-local che-code--pending-edit
                   (che-edit-create-rewrite
                    source-file
                    "print('old')\n"
                    "print('new')\n"
                    "Preview rewrite"))
       (cl-letf (((symbol-function 'pop-to-buffer)
                  (lambda (buffer &rest _)
                    (setq preview-buffer buffer)
                    buffer)))
         (che-code-view-preview))
       (should (buffer-live-p preview-buffer))
       (should (che-edit-preview-shown-p che-code--pending-edit))
       (with-current-buffer preview-buffer
         (goto-char (point-min))
         (should (search-forward "Preview: " nil t))
         (should (search-forward "Preview rewrite" nil t)))))))

(ert-deftest che-code-intel-save-and-load-index-roundtrip ()
  "Test index persistence saves and restores symbols, references, and call graph."
  (che-test-with-temp-dir
   (let* ((che-code-intel-index-directory temp-dir)
          (symbols (make-hash-table :test 'equal))
          (references (make-hash-table :test 'equal))
          (call-graph (make-hash-table :test 'equal))
          (index (make-che-code-index
                  :project-root "/tmp/project"
                  :symbols symbols
                  :files '("/tmp/project/a.py")
                  :references references
                  :call-graph call-graph))
          loaded)
     (puthash "foo"
              (list (make-che-code-symbol
                     :name "foo"
                     :type 'function
                     :file "/tmp/project/a.py"
                     :line 3))
              symbols)
     (puthash "foo"
              (list (make-che-code-reference
                     :symbol-name "foo"
                     :file "/tmp/project/a.py"
                     :line 8
                     :type 'call))
              references)
     (puthash "caller" '("foo") call-graph)
     (che-code-intel-save-index index)
     (setq che-code-intel--active-indexes (make-hash-table :test 'equal))
     (setq loaded (che-code-intel-load-index "/tmp/project"))
     (should (che-code-index-p loaded))
     (should (equal (che-code-index-files loaded) '("/tmp/project/a.py")))
     (should (= (length (gethash "foo" (che-code-index-symbols loaded))) 1))
     (should (= (length (gethash "foo" (che-code-index-references loaded))) 1))
     (should (equal (gethash "caller" (che-code-index-call-graph loaded)) '("foo"))))))

(ert-deftest che-code-git-run-normalizes-string-arguments ()
  "Test git helper splits string arguments into argv form."
  (should (equal (che-code-git--argv "diff --cached --name-only")
                 '("diff" "--cached" "--name-only")))
  (should (equal (che-code-git--argv '("status" "--short"))
                 '("status" "--short"))))

(ert-deftest che-code-refactor-rename-creates-rewrite-edit ()
  "Test rename helper creates a whole-file rewrite edit."
  (che-test-with-temp-dir
   (let* ((source-file (expand-file-name "rename.py" temp-dir))
          edits)
     (with-temp-file source-file
       (insert "def foo():\n    return foo_value\n"))
     (setq edits (che-code-refactor--find-renames-in-file source-file "foo" "bar"))
     (should (= (length edits) 1))
     (should (equal (che-edit-type (car edits)) 'rewrite))
     (should (string-match-p "bar" (che-edit-new-content (car edits)))))))

(ert-deftest che-code-perf-incremental-update-falls-back-to-full-index ()
  "Test incremental update performs a full index when no cached index exists."
  (let ((indexed nil)
        (updated nil)
        (fake-index (make-che-code-index
                     :project-root "/tmp/project"
                     :symbols (make-hash-table :test 'equal)
                     :files '("a.py")
                     :references (make-hash-table :test 'equal)
                     :call-graph (make-hash-table :test 'equal))))
    (cl-letf (((symbol-function 'che-code-intel-get-index)
               (lambda (_project-root) nil))
              ((symbol-function 'che-code-intel-index-project)
               (lambda (_project-root)
                 (setq indexed t)
                 fake-index))
              ((symbol-function 'che-code-perf-update-modtimes)
               (lambda (files)
                 (setq updated files))))
      (should (eq (che-code-intel-incremental-update "/tmp/project") fake-index))
      (should indexed)
      (should (equal updated '("a.py"))))))

(provide 'test-che-code-modules)
;;; test-che-code-modules.el ends here
