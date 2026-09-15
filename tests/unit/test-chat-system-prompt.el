;;; test-chat-system-prompt.el --- Tests for chat-system-prompt.el -*- lexical-binding: t -*-

;; Copyright (C) 2026 chat.el contributors

;; Author: chat.el contributors
;; Keywords: tests

;; This file is not part of GNU Emacs.

;;; Commentary:

;; Unit tests for the session-scoped custom system prompt: one canonical
;; source, one frozen snapshot per conversation, explicit reload only.

;;; Code:

(require 'ert)
(require 'test-helper)
(require 'chat-ui)
(require 'chat-command)
(require 'chat-system-prompt)
(require 'chat-system-prompt-editor)

(defun chat-system-prompt-test--session (root &optional name)
  "Return a session whose stable root is ROOT."
  (let ((session (chat-session-create (or name "prompt") 'kimi)))
    (chat-session-set-root-directory session root)
    session))

(defun chat-system-prompt-test--write-source (session content)
  "Write CONTENT to SESSION's canonical source without using the service."
  (with-temp-file (chat-system-prompt-file-path session)
    (insert content)))

(defun chat-system-prompt-test--snapshot (session)
  "Return SESSION's raw stored snapshot."
  (chat-session-metadata-get session 'custom-system-prompt-snapshot))

;; ------------------------------------------------------------------
;; Source and snapshot
;; ------------------------------------------------------------------

(ert-deftest chat-system-prompt-an-absent-source-freezes-an-absent-snapshot ()
  "A conversation with no file still records that it has no prompt."
  (chat-test-with-temp-dir
   (let ((session (chat-system-prompt-test--session temp-dir)))
     (chat-system-prompt-initialize-session session)
     (should (chat-system-prompt-test--snapshot session))
     (should (equal "absent"
                    (alist-get 'state (chat-system-prompt-test--snapshot session))))
     (should-not (chat-system-prompt-current session))
     (should-not (chat-system-prompt-context-fragment session)))))

(ert-deftest chat-system-prompt-a-blank-source-is-not-a-prompt ()
  "Whitespace declares nothing, exactly like a missing file."
  (chat-test-with-temp-dir
   (let ((session (chat-system-prompt-test--session temp-dir)))
     (chat-system-prompt-test--write-source session "  \n\t\n")
     (chat-system-prompt-initialize-session session)
     (should (equal "absent"
                    (alist-get 'state (chat-system-prompt-test--snapshot session))))
     (should-not (chat-system-prompt-current session)))))

(ert-deftest chat-system-prompt-a-present-source-projects-one-typed-fragment ()
  "The frozen prompt enters the request as one attributable fragment."
  (chat-test-with-temp-dir
   (let* ((session (chat-system-prompt-test--session temp-dir))
          (content "Answer in one paragraph.\n"))
     (chat-system-prompt-test--write-source session content)
     (chat-system-prompt-initialize-session session)
     (should (equal content (chat-system-prompt-current session)))
     (let ((fragment (chat-system-prompt-context-fragment session)))
       (should (chat-context-fragment-p fragment))
       (should (equal 'system (chat-context-fragment-kind fragment)))
       (should (equal 'user (chat-context-fragment-authority fragment)))
       (should (equal 'custom-system-prompt
                      (chat-context-fragment-source-kind fragment)))
       (should (equal 'session (chat-context-fragment-scope fragment)))
       (should (equal (chat-session-id session)
                      (chat-context-fragment-scope-id fragment)))
       (should (equal 'protected (chat-context-fragment-residency fragment)))
       (should (equal 'resident (chat-context-fragment-budget-policy fragment)))
       (should (equal content (chat-context-fragment-payload fragment)))
       (should (equal (chat-system-prompt-file-path session)
                      (chat-context-fragment-source-path fragment)))
       (should (equal (secure-hash 'sha256 content)
                      (chat-context-fragment-digest fragment)))
       (should (equal (secure-hash 'sha256 content)
                      (alist-get 'sourceDigest
                                 (chat-context-fragment-metadata fragment))))))))

(ert-deftest chat-system-prompt-an-open-conversation-ignores-source-edits ()
  "Freezing is the whole point: later file edits wait for reload."
  (chat-test-with-temp-dir
   (let* ((session (chat-system-prompt-test--session temp-dir))
          (original "first prompt\n"))
     (chat-system-prompt-test--write-source session original)
     (chat-system-prompt-initialize-session session)
     (chat-system-prompt-test--write-source session "second prompt\n")
     (should (equal original (chat-system-prompt-current session)))
     (should (equal original
                    (chat-context-fragment-payload
                     (chat-system-prompt-context-fragment session))))
     ;; Removing the file is also invisible until an explicit reload.
     (delete-file (chat-system-prompt-file-path session))
     (should (equal original (chat-system-prompt-current session)))
     (should (chat-system-prompt-context-fragment session)))))

(ert-deftest chat-system-prompt-reload-adopts-changed-and-absent-states ()
  "Reload is the only operation that reads the source again."
  (chat-test-with-temp-dir
   (let ((session (chat-system-prompt-test--session temp-dir)))
     (chat-system-prompt-test--write-source session "first prompt\n")
     (chat-system-prompt-initialize-session session)
     (chat-system-prompt-test--write-source session "second prompt\n")
     (chat-system-prompt-reload session)
     (should (equal "second prompt\n" (chat-system-prompt-current session)))
     (delete-file (chat-system-prompt-file-path session))
     (chat-system-prompt-reload session)
     (should-not (chat-system-prompt-current session))
     (should (equal "absent"
                    (alist-get 'state (chat-system-prompt-test--snapshot session))))
     (should-not (chat-system-prompt-context-fragment session)))))

(ert-deftest chat-system-prompt-the-frozen-snapshot-survives-a-reopen ()
  "A saved conversation reads its snapshot back without touching the file."
  (chat-test-with-temp-dir
   (let* ((session (chat-system-prompt-test--session temp-dir "persisted"))
          (id (chat-session-id session)))
     (chat-system-prompt-test--write-source session "kept prompt\n")
     (chat-system-prompt-initialize-session session)
     (chat-system-prompt-test--write-source session "later prompt\n")
     (chat-session-save-state session)
     (let ((reloaded (chat-session-load id)))
       (chat-system-prompt-initialize-session reloaded)
       (should (equal "kept prompt\n" (chat-system-prompt-current reloaded)))))))

(ert-deftest chat-system-prompt-a-branch-inherits-the-frozen-snapshot ()
  "A branch continues from what its parent had frozen, not from the file."
  (chat-test-with-temp-dir
   (let* ((session (chat-system-prompt-test--session temp-dir "parent"))
          (branch nil))
     (chat-system-prompt-test--write-source session "parent prompt\n")
     (chat-system-prompt-initialize-session session)
     (chat-system-prompt-test--write-source session "changed prompt\n")
     (setq branch (chat-session-create-branch session nil "child"))
     (chat-system-prompt-initialize-session branch)
     (should (equal "parent prompt\n" (chat-system-prompt-current branch)))
     (should (equal (chat-system-prompt-file-path session)
                    (chat-system-prompt-file-path branch))))))

(ert-deftest chat-system-prompt-an-uninitialized-conversation-sends-nothing ()
  "Absence of a snapshot is a real state, not a reason to fail a request."
  (chat-test-with-temp-dir
   (let ((session (chat-system-prompt-test--session temp-dir)))
     (chat-system-prompt-test--write-source session "unread prompt\n")
     (should-not (chat-system-prompt-current session))
     (should-not (chat-system-prompt-context-fragment session)))))

(ert-deftest chat-system-prompt-a-session-without-a-root-has-no-prompt ()
  "A session that lost its stable root opens instead of erroring."
  (chat-test-with-temp-dir
   (let ((session (chat-session-create "no root" 'kimi "k3-256k")))
     (should-not (chat-system-prompt-file-path session))
     (should-not (chat-system-prompt-initialize-session session))
     (should-not (chat-system-prompt-context-fragment session))
     (should-error (chat-system-prompt-read session)
                   :type 'chat-system-prompt-error)
     (let ((gone (chat-session-create "gone root" 'kimi "k3-256k"))
           (missing (expand-file-name "moved-away" temp-dir)))
       (chat-session-set-root-directory gone missing)
       (should-not (chat-system-prompt-initialize-session gone))
       (should-not (chat-system-prompt-context-fragment gone))))))

;; ------------------------------------------------------------------
;; The read/write service
;; ------------------------------------------------------------------

(ert-deftest chat-system-prompt-write-replaces-and-removes-the-source ()
  "Blank content removes the file; text writes it atomically."
  (chat-test-with-temp-dir
   (let* ((session (chat-system-prompt-test--session temp-dir))
          (path (chat-system-prompt-file-path session)))
     (chat-system-prompt-initialize-session session)
     (chat-system-prompt-write session "written prompt\n")
     (should (file-exists-p path))
     ;; Writing the source is not a reload: the open conversation still
     ;; holds the absent snapshot it started with.
     (should-not (chat-system-prompt-current session))
     (chat-system-prompt-reload session)
     (should (equal "written prompt\n" (chat-system-prompt-current session)))
     (chat-system-prompt-write session "")
     (should-not (file-exists-p path))
     (should-not (directory-files temp-dir nil "\\`.chat-system-prompt-"))
     (should (equal "written prompt\n" (chat-system-prompt-current session))))))

(ert-deftest chat-system-prompt-a-stale-write-is-rejected ()
  "An editor that read the old source cannot overwrite a newer one."
  (chat-test-with-temp-dir
   (let* ((session (chat-system-prompt-test--session temp-dir))
          (path (chat-system-prompt-file-path session))
          (digest nil))
     (chat-system-prompt-write session "first\n")
     (setq digest (chat-system-prompt-source-digest
                   (chat-system-prompt-read session)))
     (chat-system-prompt-write session "second\n")
     (should-error
      (chat-system-prompt-write session "stale\n" digest)
      :type 'chat-system-prompt-stale-write)
     (should (equal "second\n"
                    (with-temp-buffer
                      (insert-file-contents path)
                      (buffer-string))))
     ;; The current digest still writes when nothing changed underneath.
     (chat-system-prompt-write
      session "third\n"
      (chat-system-prompt-source-digest (chat-system-prompt-read session)))
     (should (equal "third\n"
                    (with-temp-buffer
                      (insert-file-contents path)
                      (buffer-string)))))))

(ert-deftest chat-system-prompt-invalid-sources-fail-visibly ()
  "Oversized, symlinked and NUL-bearing sources are refused, not dropped."
  (chat-test-with-temp-dir
   (let* ((session (chat-system-prompt-test--session temp-dir))
          (path (chat-system-prompt-file-path session))
          (elsewhere (expand-file-name "elsewhere" temp-dir))
          (bytes (make-string (1+ chat-system-prompt-max-bytes) ?x)))
     (chat-system-prompt-write session "kept prompt\n")
     (chat-system-prompt-initialize-session session)
     (with-temp-file path (insert bytes))
     (should-error (chat-system-prompt-read session)
                   :type 'chat-system-prompt-error)
     (should-error (chat-system-prompt-reload session)
                   :type 'chat-system-prompt-error)
     ;; A refused reload keeps the last valid snapshot in place.
     (should (equal "kept prompt\n" (chat-system-prompt-current session)))
     (delete-file path)
     (make-directory elsewhere t)
     (with-temp-file (expand-file-name "real.md" elsewhere)
       (insert "linked prompt\n"))
     (make-symbolic-link (expand-file-name "real.md" elsewhere) path)
     (should-error (chat-system-prompt-read session)
                   :type 'chat-system-prompt-error)
     (delete-file path)
     (with-temp-file path (insert "before\0after"))
     (should-error (chat-system-prompt-read session)
                   :type 'chat-system-prompt-error))))

(ert-deftest chat-system-prompt-a-malformed-snapshot-is-rejected ()
  "Stored state is validated exactly; it is never migrated or guessed."
  (chat-test-with-temp-dir
   (let* ((session (chat-system-prompt-test--session temp-dir))
          (valid `((content . "frozen\n")
                   (digest . ,(secure-hash 'sha256 "frozen\n"))
                   (loadedAt . 1) (sourceRoot . ,(file-name-as-directory temp-dir))
                   (state . "present"))))
     (chat-system-prompt-test--write-source session "frozen\n")
     (chat-session-metadata-set session 'custom-system-prompt-snapshot valid)
     (should (chat-system-prompt-current session))
     (dolist (broken (list '((content . "frozen\n"))
                           (append valid '((extra . 1)))
                           (cons '(loadedAt . "now") (cdr valid))
                           (cons (cons 'digest "0000") (cdr valid))))
       (chat-session-metadata-set session 'custom-system-prompt-snapshot broken)
       (should-error (chat-system-prompt-current session)
                     :type 'chat-system-prompt-error)
       (should-error (chat-system-prompt-context-fragment session)
                     :type 'chat-system-prompt-error)))))

;; ------------------------------------------------------------------
;; The native editor
;; ------------------------------------------------------------------

(ert-deftest chat-system-prompt-editor-saves-without-reloading ()
  "Saving the editor changes the file, not the open conversation."
  (chat-test-with-temp-dir
   (let* ((session (chat-system-prompt-test--session temp-dir))
          (path (chat-system-prompt-file-path session))
          (buffer nil))
     (chat-system-prompt-test--write-source session "before\n")
     (chat-system-prompt-initialize-session session)
     (setq buffer (chat-test-silently (chat-system-prompt-edit session)))
     (unwind-protect
         (with-current-buffer buffer
           (should (equal "before\n"
                          (buffer-substring-no-properties (point-min) (point-max))))
           (erase-buffer)
           (insert "after\n")
           (chat-test-silently (chat-system-prompt-editor-save))
           (should-not (buffer-modified-p)))
       (kill-buffer buffer))
     (should (equal "after\n"
                    (with-temp-buffer
                      (insert-file-contents path)
                      (buffer-string))))
     (should (equal "before\n" (chat-system-prompt-current session))))))

(ert-deftest chat-system-prompt-editor-refuses-a-stale-save ()
  "An editor opened against an older source cannot overwrite it."
  (chat-test-with-temp-dir
   (let* ((session (chat-system-prompt-test--session temp-dir))
          (buffer nil))
     (chat-system-prompt-test--write-source session "before\n")
     (setq buffer (chat-test-silently (chat-system-prompt-edit session)))
     (unwind-protect
         (progn
           (chat-system-prompt-write session "written elsewhere\n")
           (with-current-buffer buffer
             (erase-buffer)
             (insert "editor text\n")
             (should-error (chat-system-prompt-editor-save)
                           :type 'chat-system-prompt-stale-write)))
       (kill-buffer buffer))
     (should (equal "written elsewhere\n"
                    (with-temp-buffer
                      (insert-file-contents (chat-system-prompt-file-path session))
                      (buffer-string)))))))

;; ------------------------------------------------------------------
;; Command surface
;; ------------------------------------------------------------------

(ert-deftest chat-system-prompt-command-reports-and-reloads ()
  "`/system-prompt' is a real command with a real handler."
  (chat-test-with-temp-dir
   (let ((session (chat-system-prompt-test--session temp-dir)))
     (with-temp-buffer
       (setq-local chat--current-session session)
       (chat-ui-setup-buffer session)
       (goto-char (point-max))
       (chat-ui--command-system-prompt "status")
       (goto-char (point-min))
       (should (search-forward "not configured" nil t))
       (chat-system-prompt-test--write-source session "from the command\n")
       (chat-ui--command-system-prompt "reload")
       (should (equal "from the command\n" (chat-system-prompt-current session)))
       (chat-ui--command-system-prompt nil)
       (goto-char (point-max))
       (should (search-backward "loaded (17 characters)" nil t))
       (should-error (chat-ui--command-system-prompt "nonsense")
                     :type 'user-error)))))

(ert-deftest chat-system-prompt-command-is-refused-while-a-response-runs ()
  "Instruction context cannot change under an in-flight request."
  (let ((command (chat-command-parse "/system-prompt reload")))
    (should-not (chat-ui--control-command command))
    (should (chat-ui--command-handler (plist-get command :name)))))

(ert-deftest chat-system-prompt-arguments-hint-and-complete-without-selecting ()
  "Subcommands are offered passively and completed by prefix."
  (chat-test-with-temp-dir
   (let ((session (chat-system-prompt-test--session temp-dir)))
     (with-temp-buffer
       (setq-local chat--current-session session)
       (chat-ui-setup-buffer session)
       (goto-char (point-max))
       (insert "/system-prompt re")
       (let* ((hint (chat-ui--command-argument-hint-model))
              (capf (chat-ui--command-argument-completion-at-point))
              (offered (mapcar #'chat-input-hint-candidate-completion
                               (chat-input-hint-visible-candidates hint))))
         (should (equal 'command-argument (chat-input-hint-model-source hint)))
         (should (equal "re" (chat-input-hint-model-prefix hint)))
         ;; Hints are filtered by what was typed and never select a row.
         (should (equal '("edit" "reload" "status")
                        (mapcar #'chat-input-hint-candidate-completion
                                (chat-input-hint-model-candidates hint))))
         (should (equal '("reload") offered))
         (should capf)
         (should (equal '("reload")
                        (all-completions "re" (nth 2 capf)))))))))

(ert-deftest chat-system-prompt-undeclared-arguments-have-no-surface ()
  "A command without declared arguments gets no argument hints."
  (chat-test-with-temp-dir
   (let ((session (chat-system-prompt-test--session temp-dir)))
     (with-temp-buffer
       (setq-local chat--current-session session)
       (chat-ui-setup-buffer session)
       (goto-char (point-max))
       (insert "/help re")
       (should-not (chat-ui--command-argument-context))
       (should-not (chat-ui--command-argument-hint-model))))))

(ert-deftest chat-system-prompt-command-is-aliased-in-chinese ()
  "The localized name reaches the same handler and the same help."
  (let ((chat-language 'zh-CN))
    (should (equal "系统提示词"
                   (chat-i18n-localized-name "system-prompt" 'zh-CN)))
    (should (eq (chat-ui--command-handler "系统提示词")
                (chat-ui--command-handler "system-prompt")))
    (should (string-match-p
             "/system-prompt"
             (chat-i18n-lookup 'help-text 'zh-CN)))))

(provide 'test-chat-system-prompt)
;;; test-chat-system-prompt.el ends here

(provide 'test-chat-system-prompt)
;;; test-chat-system-prompt.el ends here
