;;; test-three-record-surface.el --- The three stores through their surfaces -*- lexical-binding: t; -*-

;; Copyright (C) 2026 che contributors

;;; Commentary:

;; The unit tests for each store prove the store.  This file proves the
;; surface: a command a person types, the tools a run calls, and the prompt
;; they all end up in, exercised through the public entry points rather than
;; through the functions underneath them.

;;; Code:

(require 'ert)
(require 'test-helper)
(require 'che-memory)
(require 'che-notes)
(require 'che-knowledge)
(require 'che-ui)
(require 'che-tool-caller)

(defconst test-three-record--fixtures
  (expand-file-name "tests/fixtures/knowledge"
                    (locate-dominating-file
                     (or load-file-name buffer-file-name) "che.el"))
  "Root of the knowledge fixtures.")

(defmacro test-three-record--with-every-store (&rest body)
  "Run BODY with memory, notes and knowledge in isolated directories."
  `(che-test-with-temp-dir
    (let ((che-memory-file (expand-file-name "memory.md" temp-dir))
          (che-memory-directory (expand-file-name "memory/" temp-dir))
          (che-notes-directory (expand-file-name "notes/" temp-dir))
          (che-knowledge-directory (expand-file-name "knowledge/" temp-dir))
          (che-scratch-directory (expand-file-name "scratch/" temp-dir))
          (che-memory-automatic-enabled nil))
      (setq che-knowledge--mounted-cache nil)
      ,@body)))

(defun test-three-record--declare-valid-source ()
  "Write a declaration for the valid fixture and mount it."
  (make-directory che-knowledge-directory t)
  (with-temp-file (che-knowledge-sources-path)
    (insert
     (json-encode
      (list (cons 'sources
                  (list (list (cons 'id "valid") (cons 'kind 'directory)
                              (cons 'path (expand-file-name
                                           "valid"
                                           test-three-record--fixtures))
                              (cons 'title "A valid source")
                              (cons 'revision "r1")
                              (cons 'topics (list "rust"))
                              (cons 'license "CC-BY-4.0"))))))))
  (che-knowledge-reload))

(ert-deftest test-three-record-commands-report-through-the-real-dispatch ()
  "The three commands answer a person typing them, end to end."
  (test-three-record--with-every-store
   (let (reported)
     (cl-letf (((symbol-function 'che-memory--report)
                (lambda (format-string &rest args)
                  (setq reported (apply #'format format-string args))))
               ((symbol-function 'che-notes--report)
                (lambda (format-string &rest args)
                  (setq reported (apply #'format format-string args))))
               ((symbol-function 'che-knowledge--report)
                (lambda (format-string &rest args)
                  (setq reported (apply #'format format-string args)))))
       (che-memory-add "The build needs --release." :id "release")
       (che-notes-create "build" "Release flags" "Use --release.\n")
       (test-three-record--declare-valid-source)
       (che-ui--dispatch-command (che-command-parse "/memory status"))
       (should (string-match-p "Memory: 1 items" reported))
       (che-ui--dispatch-command (che-command-parse "/notes list"))
       (should (string-match-p "build/release-flags" reported))
       (che-ui--dispatch-command (che-command-parse "/knowledge status"))
       (should (string-match-p "Knowledge: 1 mounted" reported))
       (che-ui--dispatch-command (che-command-parse "/knowledge search ownership"))
       (should (string-match-p "ch01.md" reported))
       (che-ui--dispatch-command (che-command-parse "/notes index rebuild"))
       (should (string-match-p "1 entries indexed" reported))))))

(ert-deftest test-three-record-tools-reach-the-same-stores ()
  "The tools a run calls reach exactly what the commands do."
  (test-three-record--with-every-store
   (let ((che-tool-caller-current-session nil))
     (che-memory-register-tools)
     (che-notes-register-tools)
     (che-knowledge-register-tools)
     (test-three-record--declare-valid-source)
     (should (string-match-p
              "Wrote memory"
              (funcall (che-forged-tool-compiled-function
                        (che-tool-forge-get 'memory_write))
                       "The build needs --release." nil nil nil)))
     (should (string-match-p
              "Created note"
              (funcall (che-forged-tool-compiled-function
                        (che-tool-forge-get 'note_write))
                       "build" "One category" "Body.\n")))
     (should (string-match-p
              "build/one-category"
              (funcall (che-forged-tool-compiled-function
                        (che-tool-forge-get 'note_list)))))
     (should (string-match-p
              "knowledge:valid@r1"
              (funcall (che-forged-tool-compiled-function
                        (che-tool-forge-get 'knowledge_read))
                       "valid" "ch01.md")))
     (should (string-match-p
              "The build needs"
              (funcall (che-forged-tool-compiled-function
                        (che-tool-forge-get 'memory_recall))
                       "release" nil))))))

(ert-deftest test-three-record-one-prompt-carries-all-three ()
  "One assembly carries the three stores and nothing but their indexes."
  (test-three-record--with-every-store
   (let ((che-tool-caller-current-session nil)
         (published nil))
     (with-temp-file che-memory-file
       (insert "Keep edits reversible.\n"))
     (che-notes-create "build" "Release flags" "Use --release.\n")
     (test-three-record--declare-valid-source)
     (let ((prompt
            (cl-letf (((symbol-function 'che-event-publish)
                       (lambda (event &optional _session)
                         (push event published)
                         (list :decision 'observe)))
                      ((symbol-function 'che-memory--session-id)
                       (lambda (&rest _args) "surface")))
              (che-tool-caller-build-system-prompt "Base."))))
       (should (string-match-p "Keep edits reversible" prompt))
       (should (string-match-p "build/release-flags" prompt))
       (should (string-match-p "knowledge:valid@r1" prompt))
       (should-not (string-match-p "Use --release." prompt))
       (should-not (string-match-p "Ownership moves values" prompt)))
     (dolist (type '(notes-index knowledge-index))
       (should (seq-find (lambda (event) (eq type (che-event-type event)))
                         published))))))

(ert-deftest test-three-record-opening-a-session-remounts-knowledge ()
  "A source that changed between sessions is seen again, not reused stale.

The mount is remembered for the session it was validated for.  Without the
remount at session open, a process that already validated a source would keep
answering with the revision it saw first, and every citation written from it
would name a revision nobody has any more."
  (test-three-record--with-every-store
   (let ((root (expand-file-name "source/" temp-dir)))
     (make-directory root t)
     (copy-file (expand-file-name "README.md" (expand-file-name "valid" test-three-record--fixtures))
                (expand-file-name "README.md" root))
     (copy-file (expand-file-name "ch01.md" (expand-file-name "valid" test-three-record--fixtures))
                (expand-file-name "ch01.md" root))
     (copy-file (expand-file-name "ch02.md" (expand-file-name "valid" test-three-record--fixtures))
                (expand-file-name "ch02.md" root))
     (with-temp-file (expand-file-name "index.jsonl" root)
       (insert "{\"path\":\"ch01.md\",\"title\":\"Chapter one\","
               "\"topics\":[\"ownership\"],\"summary\":\"Ownership.\"}\n"))
     (cl-labels ((declare
                  (revision)
                  (make-directory che-knowledge-directory t)
                  (with-temp-file (expand-file-name "knowledge.json" root)
                    (insert (json-encode
                             (list (cons 'id "valid") (cons 'title "Moved")
                                   (cons 'revision revision)
                                   (cons 'kinds (list "book"))
                                   (cons 'topics (list "rust"))
                                   (cons 'license "CC-BY-4.0")
                                   (cons 'entry "README.md")
                                   (cons 'index "index.jsonl")))))
                  (with-temp-file (che-knowledge-sources-path)
                    (insert (json-encode
                             (list (cons 'sources
                                         (list (list (cons 'id "valid")
                                                     (cons 'kind 'directory)
                                                     (cons 'path root)
                                                     (cons 'title "Moved")
                                                     (cons 'revision revision)
                                                     (cons 'topics (list "rust"))
                                                     (cons 'license
                                                           "CC-BY-4.0"))))))))))
       (declare "r1")
       (che-prepare-session-buffer (che-session-create "first"))
       (should (equal "r1" (alist-get 'revision (che-knowledge-source "valid"))))
       (declare "r2")
       (che-prepare-session-buffer (che-session-create "second"))
       (should (equal "r2" (alist-get 'revision (che-knowledge-source "valid"))))
       (should (string-match-p "knowledge:valid@r2"
                               (che-knowledge-prompt-index)))))))

(ert-deftest test-three-record-nothing-runs-by-itself ()
  "There is no background state, so nothing does work on its own.

The program is either not started or working.  Knowledge is installed when a
session opens or on an explicit reload; memory and notes are written while work
is happening, by the run or by the person.  So no capture pass may be wired
anywhere, and the store modules themselves schedule nothing: a timer inside one
of them would be the background state this design does not have."
  (let ((root (locate-dominating-file
               (or load-file-name buffer-file-name) "che.el")))
    (dolist (file '("lisp/agent/che-agent-loop.el"
                    "lisp/core/che-memory.el"
                    "lisp/core/che-notes.el"
                    "lisp/knowledge/che-knowledge.el"))
      (with-temp-buffer
        (insert-file-contents (expand-file-name file root))
        (goto-char (point-min))
        (should-not (re-search-forward "che-memory-capture" nil t))))
    (dolist (file '("lisp/core/che-memory.el"
                    "lisp/core/che-notes.el"
                    "lisp/knowledge/che-knowledge.el"))
      (with-temp-buffer
        (insert-file-contents (expand-file-name file root))
        (goto-char (point-min))
        (should-not (re-search-forward
                     "run-with-timer" nil t))
        (should-not (re-search-forward
                     "run-at-time" nil t))
        (should-not (re-search-forward
                     "run-with-idle-timer" nil t))))))

(provide 'test-three-record-surface)
;;; test-three-record-surface.el ends here
