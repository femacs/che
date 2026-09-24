;;; test-three-record-surface.el --- The three stores through their surfaces -*- lexical-binding: t; -*-

;; Copyright (C) 2026 chat.el contributors

;;; Commentary:

;; The unit tests for each store prove the store.  This file proves the
;; surface: a command a person types, the tools a run calls, and the prompt
;; they all end up in, exercised through the public entry points rather than
;; through the functions underneath them.

;;; Code:

(require 'ert)
(require 'test-helper)
(require 'chat-memory)
(require 'chat-notes)
(require 'chat-knowledge)
(require 'chat-ui)
(require 'chat-tool-caller)

(defconst test-three-record--fixtures
  (expand-file-name "tests/fixtures/knowledge"
                    (locate-dominating-file
                     (or load-file-name buffer-file-name) "chat.el"))
  "Root of the knowledge fixtures.")

(defmacro test-three-record--with-every-store (&rest body)
  "Run BODY with memory, notes and knowledge in isolated directories."
  `(chat-test-with-temp-dir
    (let ((chat-memory-file (expand-file-name "memory.md" temp-dir))
          (chat-memory-directory (expand-file-name "memory/" temp-dir))
          (chat-notes-directory (expand-file-name "notes/" temp-dir))
          (chat-knowledge-directory (expand-file-name "knowledge/" temp-dir))
          (chat-scratch-directory (expand-file-name "scratch/" temp-dir))
          (chat-memory-automatic-enabled nil))
      (setq chat-knowledge--mounted-cache nil)
      ,@body)))

(defun test-three-record--declare-valid-source ()
  "Write a declaration for the valid fixture and mount it."
  (make-directory chat-knowledge-directory t)
  (with-temp-file (chat-knowledge-sources-path)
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
  (chat-knowledge-reload))

(ert-deftest test-three-record-commands-report-through-the-real-dispatch ()
  "The three commands answer a person typing them, end to end."
  (test-three-record--with-every-store
   (let (reported)
     (cl-letf (((symbol-function 'chat-memory--report)
                (lambda (format-string &rest args)
                  (setq reported (apply #'format format-string args))))
               ((symbol-function 'chat-notes--report)
                (lambda (format-string &rest args)
                  (setq reported (apply #'format format-string args))))
               ((symbol-function 'chat-knowledge--report)
                (lambda (format-string &rest args)
                  (setq reported (apply #'format format-string args)))))
       (chat-memory-add "The build needs --release." :id "release")
       (chat-notes-create "build" "Release flags" "Use --release.\n")
       (test-three-record--declare-valid-source)
       (chat-ui--dispatch-command (chat-command-parse "/memory status"))
       (should (string-match-p "Memory: 1 items" reported))
       (chat-ui--dispatch-command (chat-command-parse "/notes list"))
       (should (string-match-p "build/release-flags" reported))
       (chat-ui--dispatch-command (chat-command-parse "/knowledge status"))
       (should (string-match-p "Knowledge: 1 mounted" reported))
       (chat-ui--dispatch-command (chat-command-parse "/knowledge search ownership"))
       (should (string-match-p "ch01.md" reported))
       (chat-ui--dispatch-command (chat-command-parse "/notes index rebuild"))
       (should (string-match-p "1 entries indexed" reported))))))

(ert-deftest test-three-record-tools-reach-the-same-stores ()
  "The tools a run calls reach exactly what the commands do."
  (test-three-record--with-every-store
   (let ((chat-tool-caller-current-session nil))
     (chat-memory-register-tools)
     (chat-notes-register-tools)
     (chat-knowledge-register-tools)
     (test-three-record--declare-valid-source)
     (should (string-match-p
              "Wrote memory"
              (funcall (chat-forged-tool-compiled-function
                        (chat-tool-forge-get 'memory_write))
                       "The build needs --release." nil nil nil)))
     (should (string-match-p
              "Created note"
              (funcall (chat-forged-tool-compiled-function
                        (chat-tool-forge-get 'note_write))
                       "build" "One category" "Body.\n")))
     (should (string-match-p
              "build/one-category"
              (funcall (chat-forged-tool-compiled-function
                        (chat-tool-forge-get 'note_list)))))
     (should (string-match-p
              "knowledge:valid@r1"
              (funcall (chat-forged-tool-compiled-function
                        (chat-tool-forge-get 'knowledge_read))
                       "valid" "ch01.md")))
     (should (string-match-p
              "The build needs"
              (funcall (chat-forged-tool-compiled-function
                        (chat-tool-forge-get 'memory_recall))
                       "release" nil))))))

(ert-deftest test-three-record-one-prompt-carries-all-three ()
  "One assembly carries the three stores and nothing but their indexes."
  (test-three-record--with-every-store
   (let ((chat-tool-caller-current-session nil)
         (published nil))
     (with-temp-file chat-memory-file
       (insert "Keep edits reversible.\n"))
     (chat-notes-create "build" "Release flags" "Use --release.\n")
     (test-three-record--declare-valid-source)
     (let ((prompt
            (cl-letf (((symbol-function 'chat-event-publish)
                       (lambda (event)
                         (push event published)
                         (list :decision 'observe)))
                      ((symbol-function 'chat-memory--session-id)
                       (lambda (&rest _args) "surface")))
              (chat-tool-caller-build-system-prompt "Base."))))
       (should (string-match-p "Keep edits reversible" prompt))
       (should (string-match-p "build/release-flags" prompt))
       (should (string-match-p "knowledge:valid@r1" prompt))
       (should-not (string-match-p "Use --release." prompt))
       (should-not (string-match-p "Ownership moves values" prompt)))
     (dolist (type '(notes-index knowledge-index))
       (should (seq-find (lambda (event) (eq type (chat-event-type event)))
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
                  (make-directory chat-knowledge-directory t)
                  (with-temp-file (expand-file-name "knowledge.json" root)
                    (insert (json-encode
                             (list (cons 'id "valid") (cons 'title "Moved")
                                   (cons 'revision revision)
                                   (cons 'kinds (list "book"))
                                   (cons 'topics (list "rust"))
                                   (cons 'license "CC-BY-4.0")
                                   (cons 'entry "README.md")
                                   (cons 'index "index.jsonl")))))
                  (with-temp-file (chat-knowledge-sources-path)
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
       (chat-prepare-session-buffer (chat-session-create "first"))
       (should (equal "r1" (alist-get 'revision (chat-knowledge-source "valid"))))
       (declare "r2")
       (chat-prepare-session-buffer (chat-session-create "second"))
       (should (equal "r2" (alist-get 'revision (chat-knowledge-source "valid"))))
       (should (string-match-p "knowledge:valid@r2"
                               (chat-knowledge-prompt-index)))))))

(ert-deftest test-three-record-nothing-runs-by-itself ()
  "There is no background state, so nothing does work on its own.

The program is either not started or working.  Knowledge is installed when a
session opens or on an explicit reload; memory and notes are written while work
is happening, by the run or by the person.  So no capture pass may be wired
anywhere, and the store modules themselves schedule nothing: a timer inside one
of them would be the background state this design does not have."
  (let ((root (locate-dominating-file
               (or load-file-name buffer-file-name) "chat.el")))
    (dolist (file '("lisp/agent/chat-agent-loop.el"
                    "lisp/core/chat-memory.el"
                    "lisp/core/chat-notes.el"
                    "lisp/knowledge/chat-knowledge.el"))
      (with-temp-buffer
        (insert-file-contents (expand-file-name file root))
        (goto-char (point-min))
        (should-not (re-search-forward "chat-memory-capture" nil t))))
    (dolist (file '("lisp/core/chat-memory.el"
                    "lisp/core/chat-notes.el"
                    "lisp/knowledge/chat-knowledge.el"))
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
