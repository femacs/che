;;; test-chat-working-directory.el --- Working directory prompt tests -*- lexical-binding: t -*-

;; Copyright (C) 2026 chat.el contributors
;; License: 1PL (One Public License) - https://license.pub/1pl/

;;; Commentary:

;; The startup directory prompt has one contract, and this file is it.
;;
;; It reads a path the reader can paste, edit with `M-n' and complete with TAB,
;; and it answers with one canonical directory: expanded, resolved, with a
;; trailing slash, so that the same directory reached by different routes is
;; one identity for a session's root and its work targets.
;;
;; The empty minibuffer is not an accident of implementation, it is the reason
;; pasting works: a pre-filled prompt appends what is pasted to what is there,
;; and `/a/b/' + `/tmp/x' reads as a child of the current directory rather than
;; as the directory that was copied.  That is why the default lives in the
;; prompt and in the reader's arguments instead, where `M-n' can pull it in.

;;; Code:

(require 'ert)
(require 'test-helper)
(require 'chat)

(defun chat-working-directory-test--read (answer)
  "Read one working directory from ANSWER, stubbing the reader."
  (let (result)
    (cl-letf (((symbol-function 'read-directory-name)
               (lambda (&rest _) answer)))
      (setq result (chat--read-working-directory)))
    result))

(defun chat-working-directory-test--canonical (directory)
  "Return DIRECTORY as the prompt is expected to answer it."
  (file-name-as-directory (file-truename (expand-file-name directory))))

;; ------------------------------------------------------------------
;; The prompt itself
;; ------------------------------------------------------------------

(ert-deftest chat-working-directory-prompt-starts-empty ()
  "The minibuffer starts empty; the current directory is the prompt's default.

This is the whole reason a pasted path arrives whole.  Pre-filling it instead
was tried and made pasting impossible, because what is pasted is appended to
what is already there and the text cannot say which one was meant.  Editing the
path in place is `M-n', which is why the default is passed as the reader's
default rather than as its initial text."
  (chat-test-with-temp-dir
   (let ((default-directory (file-name-as-directory temp-dir))
         captured)
     (cl-letf (((symbol-function 'read-directory-name)
                (lambda (prompt &optional dir default mustmatch initial &rest _)
                  (setq captured (list prompt dir default mustmatch initial))
                  (file-name-as-directory temp-dir))))
       (chat--read-working-directory))
     (pcase-let ((`(,prompt ,dir ,default ,mustmatch ,initial) captured))
       ;; The directory being worked in is named, so RET is not a guess.
       (should (string-prefix-p "Working directory (default " prompt))
       (should (string-match-p
                (regexp-quote (file-name-as-directory (expand-file-name default-directory)))
                prompt))
       ;; Completion runs against that directory, so TAB on the empty
       ;; minibuffer lists what is inside it.
       (should (equal (chat-working-directory-test--canonical dir)
                      (chat-working-directory-test--canonical default-directory)))
       ;; RET with nothing typed takes the default.
       (should (equal (chat-working-directory-test--canonical default)
                      (chat-working-directory-test--canonical default-directory)))
       ;; A name that does not exist yet is the caller's to reject, not the
       ;; reader's to refuse, so the reader is not asked to match.
       (should-not mustmatch)
       ;; And nothing is inserted for the reader: this is the paste guarantee.
       (should-not initial)))))

(ert-deftest chat-working-directory-prompt-answers-one-canonical-directory ()
  "The answer is expanded, resolved and slash-terminated, whatever was typed.

One identity per directory is what keeps a session's root and its work targets
from pointing at the same place twice; the truename is what makes a symlinked
route and a real route the same directory."
  (chat-test-with-temp-dir
   (let* ((real (expand-file-name "real/" temp-dir))
          (link (expand-file-name "link" temp-dir)))
     (make-directory real t)
     (make-symbolic-link real link)
     (let ((default-directory (file-name-as-directory temp-dir)))
       ;; A trailing slash is added, not required.
       (should (equal (chat-working-directory-test--canonical real)
                      (chat-working-directory-test--read real)))
       ;; A relative path is resolved against the directory being worked in.
       (should (equal (chat-working-directory-test--canonical real)
                      (chat-working-directory-test--read "real")))
       ;; A symlink answers with the directory it names.
       (should (equal (chat-working-directory-test--canonical real)
                      (chat-working-directory-test--read link)))))))

(ert-deftest chat-working-directory-prompt-takes-a-pasted-path-as-it-stands ()
  "Whitespace, quotes and newlines around a pasted path are not part of it.

A clipboard carries what the file manager copied, which is a quoted path and
sometimes a trailing newline; all of that is packaging around the path."
  (chat-test-with-temp-dir
   (let* ((target (expand-file-name "pasted project" temp-dir))
          (default-directory (file-name-as-directory temp-dir)))
     (make-directory target t)
     (dolist (pasted (list target
                           (format "\"%s\"" target)
                           (format "'%s'" target)
                           (format "  \"%s\"\n" target)
                           (format "%s\n" target)))
       (should (equal (chat-working-directory-test--canonical target)
                      (chat-working-directory-test--read pasted)))))))

(ert-deftest chat-working-directory-prompt-expands-home-and-variables ()
  "A pasted `~' or `$VAR' path means the directory it names."
  (chat-test-with-temp-dir
   (let* ((target (expand-file-name "expanded" temp-dir))
          (default-directory (file-name-as-directory temp-dir)))
     (make-directory target t)
     (should (equal (chat-working-directory-test--canonical "~/")
                    (chat-working-directory-test--read "~/")))
     (let ((process-environment
            (cons (format "CHAT_WORKING_DIRECTORY_TEST=%s" target)
                  process-environment)))
       (should (equal (chat-working-directory-test--canonical target)
                      (chat-working-directory-test--read "$CHAT_WORKING_DIRECTORY_TEST")))))))

(ert-deftest chat-working-directory-prompt-empty-input-keeps-the-current-directory ()
  "Empty and blank input both mean the directory the reader is already in."
  (chat-test-with-temp-dir
   (let ((default-directory (file-name-as-directory temp-dir)))
     (dolist (input (list "" " " "\n" "   \n"))
       (should (equal (chat-working-directory-test--canonical default-directory)
                      (chat-working-directory-test--read input)))))))

(ert-deftest chat-working-directory-prompt-refuses-a-path-that-is-not-a-directory ()
  "A missing path and a file are refused, and told apart in the message."
  (chat-test-with-temp-dir
   (let* ((file (expand-file-name "notes.txt" temp-dir))
          (missing (expand-file-name "not-created/" temp-dir))
          (default-directory (file-name-as-directory temp-dir)))
     (write-region "x" nil file)
     (let ((missing-error
            (should-error (chat-working-directory-test--read missing)
                          :type 'user-error))
           (file-error
            (should-error (chat-working-directory-test--read file)
                          :type 'user-error)))
       ;; The reader is told which of the two it was; "does not exist" about a
       ;; path that is plainly there sends them looking for the wrong problem.
       (should (string-match-p "does not exist" (error-message-string missing-error)))
       (should (string-match-p (regexp-quote missing)
                               (error-message-string missing-error)))
       (should (string-match-p "not a directory"
                               (downcase (error-message-string file-error))))
       (should (string-match-p (regexp-quote file)
                               (error-message-string file-error)))))))

(ert-deftest chat-unquote-pasted-path-strips-one-matching-pair ()
  "Quoting is packaging: one matching pair around the path is removed."
  (should (equal "/tmp/x" (chat--unquote-pasted-path "\"/tmp/x\"")))
  (should (equal "/tmp/x" (chat--unquote-pasted-path "'/tmp/x'")))
  (should (equal "/tmp/x" (chat--unquote-pasted-path "  \"/tmp/x\"  ")))
  ;; Inner quotes are the path's own, and a lone quote is not a pair.
  (should (equal "/tmp/a\"b" (chat--unquote-pasted-path "\"/tmp/a\"b\"")))
  (should (equal "\"/tmp/x" (chat--unquote-pasted-path "\"/tmp/x")))
  (should (equal "'/tmp/x\"" (chat--unquote-pasted-path "'/tmp/x\"")))
  (should (equal "" (chat--unquote-pasted-path nil)))
  (should (equal "" (chat--unquote-pasted-path "   "))))

;; ------------------------------------------------------------------
;; Creating a session from it
;; ------------------------------------------------------------------

(ert-deftest chat-new-session-asks-for-directory-and-stays-anonymous ()
  "Interactive creation establishes filesystem context without naming first."
  (chat-test-with-temp-dir
   (let (opened prompt)
     (cl-letf (((symbol-function 'read-directory-name)
                (lambda (label &rest _)
                  (setq prompt label)
                  temp-dir))
               ((symbol-function 'chat--open-session)
                (lambda (session) (setq opened session))))
       (call-interactively #'chat-new-session))
     (should (string-prefix-p "Working directory" prompt))
     (should opened)
     (should (chat-session-anonymous-p opened))
     (should (equal (chat-working-directory-test--canonical temp-dir)
                    (chat-session-working-directory opened)))
     (should (equal (chat-session-working-directory opened)
                    (chat-session-root-directory opened)))
     (let ((target (chat-work-target-active opened)))
       (should target)
       (should (equal (chat-working-directory-test--canonical temp-dir)
                      (chat-work-target-root target)))))))

(ert-deftest chat-new-session-takes-a-pasted-directory-in-one-step ()
  "A quoted absolute path with spaces is accepted without directory traversal."
  (chat-test-with-temp-dir
   (let* ((target (expand-file-name "pasted project" temp-dir))
          opened)
     (make-directory target t)
     (cl-letf (((symbol-function 'read-directory-name)
                (lambda (&rest _) (format "  \"%s\"  " target)))
               ((symbol-function 'chat--open-session)
                (lambda (session) (setq opened session))))
       (call-interactively #'chat-new-session))
     (should (equal (chat-working-directory-test--canonical target)
                    (chat-session-working-directory opened)))
     (should (equal (chat-session-working-directory opened)
                    (chat-session-root-directory opened)))
     (should (equal (chat-working-directory-test--canonical target)
                    (chat-work-target-root (chat-work-target-active opened))))
     (should (= (length (chat-work-target-list opened)) 1)))))

(ert-deftest chat-new-session-does-not-ask-when-given-a-directory ()
  "A programmatic caller already knows the directory; nothing is prompted for."
  (chat-test-with-temp-dir
   (let (opened)
     (cl-letf (((symbol-function 'read-directory-name)
                (lambda (&rest _) (error "The prompt must not be reached")))
               ((symbol-function 'chat--open-session)
                (lambda (session) (setq opened session))))
       (chat-new-session (file-name-as-directory temp-dir)))
     (should opened)
     (should (equal (chat-working-directory-test--canonical temp-dir)
                    (chat-session-working-directory opened))))))

(ert-deftest chat-new-session-rejects-a-path-that-is-not-a-directory ()
  "A missing path, and a file, both fail before a session buffer can be opened.

The two are told apart in the message the same way the prompt tells them apart:
a programmatic caller passing a file deserves the same answer as one who typed
it, and `does not exist' about a path that is plainly there is a wrong
answer."
  (chat-test-with-temp-dir
   (let* ((missing (expand-file-name "not-created" temp-dir))
          (file (expand-file-name "notes.txt" temp-dir))
          opened)
     (write-region "x" nil file)
     (cl-letf (((symbol-function 'read-directory-name)
                (lambda (&rest _) missing))
               ((symbol-function 'chat--open-session)
                (lambda (_session) (setq opened t))))
       (let ((interactive-error
              (should-error (call-interactively #'chat-new-session)
                            :type 'user-error))
             (missing-error (should-error (chat-new-session missing)
                                          :type 'user-error))
             (file-error (should-error (chat-new-session file)
                                       :type 'user-error)))
         (should (string-match-p "does not exist"
                                 (error-message-string interactive-error)))
         (should (string-match-p "does not exist"
                                 (error-message-string missing-error)))
         (should (string-match-p "not a directory"
                                 (downcase (error-message-string file-error))))))
     (should-not opened))))

(provide 'test-chat-working-directory)
;;; test-chat-working-directory.el ends here
