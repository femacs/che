;;; test-che-system-prompt.el --- Tests for che-system-prompt.el -*- lexical-binding: t -*-

;; Copyright (C) 2026 che contributors

;; Author: che contributors
;; Keywords: tests

;; This file is not part of GNU Emacs.

;;; Commentary:

;; Unit tests for the session-scoped custom system prompt: one canonical
;; source, one frozen snapshot per conversation, explicit reload only.

;;; Code:

(require 'ert)
(require 'test-helper)
(require 'che-ui)
(require 'che-command)
(require 'che-system-prompt)
(require 'che-system-prompt-editor)

(defun che-system-prompt-test--session (root &optional name)
  "Return a session whose stable root is ROOT."
  (let ((session (che-session-create (or name "prompt") 'kimi)))
    (che-session-set-root-directory session root)
    session))

(defun che-system-prompt-test--write-source (session content)
  "Write CONTENT to SESSION's canonical source without using the service."
  (with-temp-file (che-system-prompt-file-path session)
    (insert content)))

(defun che-system-prompt-test--snapshot (session)
  "Return SESSION's raw stored snapshot."
  (che-session-metadata-get session 'custom-system-prompt-snapshot))

;; ------------------------------------------------------------------
;; Source and snapshot
;; ------------------------------------------------------------------

(ert-deftest che-system-prompt-an-absent-source-freezes-an-absent-snapshot ()
  "A conversation with no file still records that it has no prompt."
  (che-test-with-temp-dir
   (let ((session (che-system-prompt-test--session temp-dir)))
     (che-system-prompt-initialize-session session)
     (should (che-system-prompt-test--snapshot session))
     (should (equal "absent"
                    (alist-get 'state (che-system-prompt-test--snapshot session))))
     (should-not (che-system-prompt-current session))
     (should-not (che-system-prompt-context-fragment session)))))

(ert-deftest che-system-prompt-a-blank-source-is-not-a-prompt ()
  "Whitespace declares nothing, exactly like a missing file."
  (che-test-with-temp-dir
   (let ((session (che-system-prompt-test--session temp-dir)))
     (che-system-prompt-test--write-source session "  \n\t\n")
     (che-system-prompt-initialize-session session)
     (should (equal "absent"
                    (alist-get 'state (che-system-prompt-test--snapshot session))))
     (should-not (che-system-prompt-current session)))))

(ert-deftest che-system-prompt-a-present-source-projects-one-typed-fragment ()
  "The frozen prompt enters the request as one attributable fragment."
  (che-test-with-temp-dir
   (let* ((session (che-system-prompt-test--session temp-dir))
          (content "Answer in one paragraph.\n"))
     (che-system-prompt-test--write-source session content)
     (che-system-prompt-initialize-session session)
     (should (equal content (che-system-prompt-current session)))
     (let ((fragment (che-system-prompt-context-fragment session)))
       (should (che-context-fragment-p fragment))
       (should (equal 'system (che-context-fragment-kind fragment)))
       (should (equal 'user (che-context-fragment-authority fragment)))
       (should (equal 'custom-system-prompt
                      (che-context-fragment-source-kind fragment)))
       (should (equal 'session (che-context-fragment-scope fragment)))
       (should (equal (che-session-id session)
                      (che-context-fragment-scope-id fragment)))
       (should (equal 'protected (che-context-fragment-residency fragment)))
       (should (equal 'resident (che-context-fragment-budget-policy fragment)))
       (should (equal content (che-context-fragment-payload fragment)))
       (should (equal (che-system-prompt-file-path session)
                      (che-context-fragment-source-path fragment)))
       (should (equal (secure-hash 'sha256 content)
                      (che-context-fragment-digest fragment)))
       (should (equal (secure-hash 'sha256 content)
                      (alist-get 'sourceDigest
                                 (che-context-fragment-metadata fragment))))))))

(ert-deftest che-system-prompt-an-open-conversation-ignores-source-edits ()
  "Freezing is the whole point: later file edits wait for reload."
  (che-test-with-temp-dir
   (let* ((session (che-system-prompt-test--session temp-dir))
          (original "first prompt\n"))
     (che-system-prompt-test--write-source session original)
     (che-system-prompt-initialize-session session)
     (che-system-prompt-test--write-source session "second prompt\n")
     (should (equal original (che-system-prompt-current session)))
     (should (equal original
                    (che-context-fragment-payload
                     (che-system-prompt-context-fragment session))))
     ;; Removing the file is also invisible until an explicit reload.
     (delete-file (che-system-prompt-file-path session))
     (should (equal original (che-system-prompt-current session)))
     (should (che-system-prompt-context-fragment session)))))

(ert-deftest che-system-prompt-reload-adopts-changed-and-absent-states ()
  "Reload is the only operation that reads the source again."
  (che-test-with-temp-dir
   (let ((session (che-system-prompt-test--session temp-dir)))
     (che-system-prompt-test--write-source session "first prompt\n")
     (che-system-prompt-initialize-session session)
     (che-system-prompt-test--write-source session "second prompt\n")
     (che-system-prompt-reload session)
     (should (equal "second prompt\n" (che-system-prompt-current session)))
     (delete-file (che-system-prompt-file-path session))
     (che-system-prompt-reload session)
     (should-not (che-system-prompt-current session))
     (should (equal "absent"
                    (alist-get 'state (che-system-prompt-test--snapshot session))))
     (should-not (che-system-prompt-context-fragment session)))))

(ert-deftest che-system-prompt-the-frozen-snapshot-survives-a-reopen ()
  "A saved conversation reads its snapshot back without touching the file."
  (che-test-with-temp-dir
   (let* ((session (che-system-prompt-test--session temp-dir "persisted"))
          (id (che-session-id session)))
     (che-system-prompt-test--write-source session "kept prompt\n")
     (che-system-prompt-initialize-session session)
     (che-system-prompt-test--write-source session "later prompt\n")
     (che-session-save-state session)
     (let ((reloaded (che-session-load id)))
       (che-system-prompt-initialize-session reloaded)
       (should (equal "kept prompt\n" (che-system-prompt-current reloaded)))))))

(ert-deftest che-system-prompt-a-branch-inherits-the-frozen-snapshot ()
  "A branch continues from what its parent had frozen, not from the file."
  (che-test-with-temp-dir
   (let* ((session (che-system-prompt-test--session temp-dir "parent"))
          (branch nil))
     (che-system-prompt-test--write-source session "parent prompt\n")
     (che-system-prompt-initialize-session session)
     (che-system-prompt-test--write-source session "changed prompt\n")
     (setq branch (che-session-create-branch session nil "child"))
     (che-system-prompt-initialize-session branch)
     (should (equal "parent prompt\n" (che-system-prompt-current branch)))
     (should (equal (che-system-prompt-file-path session)
                    (che-system-prompt-file-path branch))))))

(ert-deftest che-system-prompt-an-uninitialized-conversation-sends-nothing ()
  "Absence of a snapshot is a real state, not a reason to fail a request."
  (che-test-with-temp-dir
   (let ((session (che-system-prompt-test--session temp-dir)))
     (che-system-prompt-test--write-source session "unread prompt\n")
     (should-not (che-system-prompt-current session))
     (should-not (che-system-prompt-context-fragment session)))))

(ert-deftest che-system-prompt-a-session-without-a-root-has-no-prompt ()
  "A session that lost its stable root opens instead of erroring."
  (che-test-with-temp-dir
   (let ((session (che-session-create "no root" 'kimi "k3-256k")))
     (should-not (che-system-prompt-file-path session))
     (should-not (che-system-prompt-initialize-session session))
     (should-not (che-system-prompt-context-fragment session))
     (should-error (che-system-prompt-read session)
                   :type 'che-system-prompt-error)
     (let ((gone (che-session-create "gone root" 'kimi "k3-256k"))
           (missing (expand-file-name "moved-away" temp-dir)))
       (che-session-set-root-directory gone missing)
       (should-not (che-system-prompt-initialize-session gone))
       (should-not (che-system-prompt-context-fragment gone))))))

;; ------------------------------------------------------------------
;; The read/write service
;; ------------------------------------------------------------------

(ert-deftest che-system-prompt-write-replaces-and-removes-the-source ()
  "Blank content removes the file; text writes it atomically."
  (che-test-with-temp-dir
   (let* ((session (che-system-prompt-test--session temp-dir))
          (path (che-system-prompt-file-path session)))
     (che-system-prompt-initialize-session session)
     (che-system-prompt-write session "written prompt\n")
     (should (file-exists-p path))
     ;; Writing the source is not a reload: the open conversation still
     ;; holds the absent snapshot it started with.
     (should-not (che-system-prompt-current session))
     (che-system-prompt-reload session)
     (should (equal "written prompt\n" (che-system-prompt-current session)))
     (che-system-prompt-write session "")
     (should-not (file-exists-p path))
     (should-not (directory-files temp-dir nil "\\`.che-system-prompt-"))
     (should (equal "written prompt\n" (che-system-prompt-current session))))))

(ert-deftest che-system-prompt-a-stale-write-is-rejected ()
  "An editor that read the old source cannot overwrite a newer one."
  (che-test-with-temp-dir
   (let* ((session (che-system-prompt-test--session temp-dir))
          (path (che-system-prompt-file-path session))
          (digest nil))
     (che-system-prompt-write session "first\n")
     (setq digest (che-system-prompt-source-digest
                   (che-system-prompt-read session)))
     (che-system-prompt-write session "second\n")
     (should-error
      (che-system-prompt-write session "stale\n" digest)
      :type 'che-system-prompt-stale-write)
     (should (equal "second\n"
                    (with-temp-buffer
                      (insert-file-contents path)
                      (buffer-string))))
     ;; The current digest still writes when nothing changed underneath.
     (che-system-prompt-write
      session "third\n"
      (che-system-prompt-source-digest (che-system-prompt-read session)))
     (should (equal "third\n"
                    (with-temp-buffer
                      (insert-file-contents path)
                      (buffer-string)))))))

(ert-deftest che-system-prompt-invalid-sources-fail-visibly ()
  "Oversized, symlinked and NUL-bearing sources are refused, not dropped."
  (che-test-with-temp-dir
   (let* ((session (che-system-prompt-test--session temp-dir))
          (path (che-system-prompt-file-path session))
          (elsewhere (expand-file-name "elsewhere" temp-dir))
          (bytes (make-string (1+ che-system-prompt-max-bytes) ?x)))
     (che-system-prompt-write session "kept prompt\n")
     (che-system-prompt-initialize-session session)
     (with-temp-file path (insert bytes))
     (should-error (che-system-prompt-read session)
                   :type 'che-system-prompt-error)
     (should-error (che-system-prompt-reload session)
                   :type 'che-system-prompt-error)
     ;; A refused reload keeps the last valid snapshot in place.
     (should (equal "kept prompt\n" (che-system-prompt-current session)))
     (delete-file path)
     (make-directory elsewhere t)
     (with-temp-file (expand-file-name "real.md" elsewhere)
       (insert "linked prompt\n"))
     (make-symbolic-link (expand-file-name "real.md" elsewhere) path)
     (should-error (che-system-prompt-read session)
                   :type 'che-system-prompt-error)
     (delete-file path)
     (with-temp-file path (insert "before\0after"))
     (should-error (che-system-prompt-read session)
                   :type 'che-system-prompt-error))))

(ert-deftest che-system-prompt-a-malformed-snapshot-is-rejected ()
  "Stored state is validated exactly; it is never migrated or guessed."
  (che-test-with-temp-dir
   (let* ((session (che-system-prompt-test--session temp-dir))
          (valid `((content . "frozen\n")
                   (digest . ,(secure-hash 'sha256 "frozen\n"))
                   (loadedAt . 1) (sourceRoot . ,(file-name-as-directory temp-dir))
                   (state . "present"))))
     (che-system-prompt-test--write-source session "frozen\n")
     (che-session-metadata-set session 'custom-system-prompt-snapshot valid)
     (should (che-system-prompt-current session))
     (dolist (broken (list '((content . "frozen\n"))
                           (append valid '((extra . 1)))
                           (cons '(loadedAt . "now") (cdr valid))
                           (cons (cons 'digest "0000") (cdr valid))))
       (che-session-metadata-set session 'custom-system-prompt-snapshot broken)
       (should-error (che-system-prompt-current session)
                     :type 'che-system-prompt-error)
       (should-error (che-system-prompt-context-fragment session)
                     :type 'che-system-prompt-error)))))

;; ------------------------------------------------------------------
;; The native editor
;; ------------------------------------------------------------------

(ert-deftest che-system-prompt-editor-saves-without-reloading ()
  "Saving the editor changes the file, not the open conversation."
  (che-test-with-temp-dir
   (let* ((session (che-system-prompt-test--session temp-dir))
          (path (che-system-prompt-file-path session))
          (buffer nil))
     (che-system-prompt-test--write-source session "before\n")
     (che-system-prompt-initialize-session session)
     (setq buffer (che-test-silently (che-system-prompt-edit session)))
     (unwind-protect
         (with-current-buffer buffer
           (should (equal "before\n"
                          (buffer-substring-no-properties (point-min) (point-max))))
           (erase-buffer)
           (insert "after\n")
           (che-test-silently (che-system-prompt-editor-save))
           (should-not (buffer-modified-p)))
       (kill-buffer buffer))
     (should (equal "after\n"
                    (with-temp-buffer
                      (insert-file-contents path)
                      (buffer-string))))
     (should (equal "before\n" (che-system-prompt-current session))))))

(ert-deftest che-system-prompt-editor-refuses-a-stale-save ()
  "An editor opened against an older source cannot overwrite it."
  (che-test-with-temp-dir
   (let* ((session (che-system-prompt-test--session temp-dir))
          (buffer nil))
     (che-system-prompt-test--write-source session "before\n")
     (setq buffer (che-test-silently (che-system-prompt-edit session)))
     (unwind-protect
         (progn
           (che-system-prompt-write session "written elsewhere\n")
           (with-current-buffer buffer
             (erase-buffer)
             (insert "editor text\n")
             (should-error (che-system-prompt-editor-save)
                           :type 'che-system-prompt-stale-write)))
       (kill-buffer buffer))
     (should (equal "written elsewhere\n"
                    (with-temp-buffer
                      (insert-file-contents (che-system-prompt-file-path session))
                      (buffer-string)))))))

;; ------------------------------------------------------------------
;; Command surface
;; ------------------------------------------------------------------

(ert-deftest che-system-prompt-command-reports-and-reloads ()
  "`/system-prompt' is a real command with a real handler."
  (che-test-with-temp-dir
   (let ((session (che-system-prompt-test--session temp-dir)))
     (with-temp-buffer
       (setq-local che--current-session session)
       (che-ui-setup-buffer session)
       (goto-char (point-max))
       (che-ui--command-system-prompt "status")
       (goto-char (point-min))
       (should (search-forward "not configured" nil t))
       (che-system-prompt-test--write-source session "from the command\n")
       (che-ui--command-system-prompt "reload")
       (should (equal "from the command\n" (che-system-prompt-current session)))
       (che-ui--command-system-prompt nil)
       (goto-char (point-max))
       (should (search-backward "loaded (17 characters)" nil t))
       (should-error (che-ui--command-system-prompt "nonsense")
                     :type 'user-error)))))

(ert-deftest che-system-prompt-command-is-refused-while-a-response-runs ()
  "Instruction context cannot change under an in-flight request."
  (let ((command (che-command-parse "/system-prompt reload")))
    (should-not (che-ui--control-command command))
    (should (che-ui--command-handler (plist-get command :name)))))

(ert-deftest che-system-prompt-arguments-hint-and-complete-without-selecting ()
  "Subcommands are offered passively and completed by prefix."
  (che-test-with-temp-dir
   (let ((session (che-system-prompt-test--session temp-dir)))
     (with-temp-buffer
       (setq-local che--current-session session)
       (che-ui-setup-buffer session)
       (goto-char (point-max))
       (insert "/system-prompt re")
       (let* ((hint (che-ui--command-argument-hint-model))
              (capf (che-ui--command-argument-completion-at-point))
              (offered (mapcar #'che-input-hint-candidate-completion
                               (che-input-hint-visible-candidates hint))))
         (should (equal 'command-argument (che-input-hint-model-source hint)))
         (should (equal "re" (che-input-hint-model-prefix hint)))
         ;; Hints are filtered by what was typed and never select a row.
         (should (equal '("edit" "reload" "status")
                        (mapcar #'che-input-hint-candidate-completion
                                (che-input-hint-model-candidates hint))))
         (should (equal '("reload") offered))
         (should capf)
         (should (equal '("reload")
                        (all-completions "re" (nth 2 capf)))))))))

(ert-deftest che-system-prompt-undeclared-arguments-have-no-surface ()
  "A command without declared arguments gets no argument hints."
  (che-test-with-temp-dir
   (let ((session (che-system-prompt-test--session temp-dir)))
     (with-temp-buffer
       (setq-local che--current-session session)
       (che-ui-setup-buffer session)
       (goto-char (point-max))
       (insert "/help re")
       (should-not (che-ui--command-argument-context))
       (should-not (che-ui--command-argument-hint-model))))))

(ert-deftest che-system-prompt-command-is-aliased-in-chinese ()
  "The localized name reaches the same handler and the same help."
  (let ((che-language 'zh-CN))
    (should (equal "系统提示词"
                   (che-i18n-localized-name "system-prompt" 'zh-CN)))
    (should (eq (che-ui--command-handler "系统提示词")
                (che-ui--command-handler "system-prompt")))
    (should (string-match-p
             "/system-prompt"
             (che-i18n-lookup 'help-text 'zh-CN)))))

(provide 'test-che-system-prompt)
;;; test-che-system-prompt.el ends here

(provide 'test-che-system-prompt)
;;; test-che-system-prompt.el ends here
