;;; test-chat-approval.el --- Tests for chat-approval -*- lexical-binding: t -*-
;; Copyright (C) 2026 chat.el contributors
;; Author: chat.el contributors
;; Keywords: tests
;;; Commentary:
;; Unit tests for approval handling.
;;; Code:
(require 'ert)
(require 'cl-lib)
(require 'test-helper)
(require 'chat-session)
(require 'chat-approval)
(require 'chat-files)
(require 'chat-tool-forge)
(require 'chat-tool-shell)
(ert-deftest chat-approval-allows-safe-tool-without-prompt ()
  "Test that safe tools do not prompt for approval."
  (let (prompted)
    (cl-letf (((symbol-function 'y-or-n-p)
               (lambda (_prompt)
                 (setq prompted t)
                 t)))
      (should
       (chat-approval-authorize
        (make-chat-forged-tool
         :id 'files_read
         :name "Read File"
         :language 'elisp
         :sensitivity 'project
         :effects '(read)
         :is-active t)
        '(:name "files_read" :arguments (("path" . "/tmp/demo.txt")))))
      (should-not prompted))))

(ert-deftest chat-approval-requires-metadata-declared-effects-and-sensitivity ()
  "Test permission metadata drives the shared approval gate."
  (should
   (chat-approval-tool-required-p
    (make-chat-forged-tool
     :id 'write-record
     :sensitivity 'project
     :effects '(write))))
  (should
   (chat-approval-tool-required-p
    (make-chat-forged-tool
     :id 'read-mail
     :sensitivity 'correspondence
     :effects '(read))))
  (should-not
   (chat-approval-tool-required-p
    (make-chat-forged-tool
     :id 'read-project
     :sensitivity 'project
     :effects '(read))))
  (should-error (chat-approval-tool-required-p 'write-record)
                :type 'error))

(ert-deftest chat-approval-supports-call-specific-predicates ()
  "Test tools can require approval only for sensitive call targets."
  (let ((tool (make-chat-forged-tool
               :id 'dynamic-read
               :sensitivity 'project
               :effects '(read)
               :approval-predicate
               (lambda (call)
                 (equal (cdr (assoc "scope" (plist-get call :arguments)))
                        "personal")))))
    (should-not
     (chat-approval-tool-required-p
      tool '(:arguments (("scope" . "project")))))
    (should
     (chat-approval-tool-required-p
      tool '(:arguments (("scope" . "personal")))))))
(ert-deftest chat-approval-prompts-for-dangerous-tool ()
  "Test that dangerous tools use the decision hook."
  (let ((chat-approval-noninteractive-policy 'ask)
        (chat-approval-decision-function
         (lambda (_tool-id _arguments &optional _session)
           'allow-once)))
    (should (eq (chat-approval--decide
                 'files_write
                 '(("path" . "/tmp/demo.txt")
                   ("content" . "hello world")))
                'allow-once))))

(ert-deftest chat-approval-prompts-for-tool-creation ()
  "Test that forged tool creation also requests approval."
  (let ((chat-approval-tool-creation-required t)
        (chat-approval-noninteractive-policy 'ask)
        captured-prompt)
    (cl-letf (((symbol-function 'y-or-n-p)
               (lambda (prompt)
                 (setq captured-prompt prompt)
                 t)))
      (should (chat-approval-request-tool-creation
               "Create a tool that lists windows"
               '(:id window-tool :language elisp)))
      (should (string-match-p "window-tool" captured-prompt)))))

(ert-deftest chat-approval-allow-session-grants-only-what-was-approved ()
  "Allowing for the session must not switch the whole session to automatic."
  (chat-test-with-temp-dir
   (chat-test-with-authorizations
    (let* ((chat-session-directory temp-dir)
           (session (chat-session-create "Approval Session"))

           (chat-approval-noninteractive-policy 'ask)
           (asked 0)
           (chat-approval-decision-function
            (lambda (&rest _args)
              (setq asked (1+ asked))
              'allow-session)))
      (should
       (chat-approval-authorize
        (make-chat-forged-tool
         :id 'shell_execute
         :name "Shell Execute"
         :language 'elisp
         :sensitivity 'project
         :effects '(write)
         :is-active t)
        '(:name "shell_execute"
          :arguments (("command" . "rg -n Sticker .")))
        session))
      (should (eq (chat-approval-effective-mode session) 'manual))
      ;; The same command needs no second question.
      (should
       (chat-approval-authorize
        (make-chat-forged-tool
         :id 'shell_execute
         :name "Shell Execute"
         :language 'elisp
         :sensitivity 'project
         :effects '(write)
         :is-active t)
        '(:name "shell_execute"
          :arguments (("command" . "rg -n Sticker .")))
        session))
      (should (= asked 1))
      ;; A different tool in the same session still asks.
      (should
       (chat-approval-authorize
        (make-chat-forged-tool
         :id 'files_write
         :name "Write File"
         :language 'elisp
         :sensitivity 'project
         :effects '(write)
         :is-active t)
        '(:name "files_write"
          :arguments (("path" . "/tmp/demo.txt")
                      ("content" . "hello world")))
        session))
      (should (= asked 2))))))

(ert-deftest chat-approval-session-authorizations-do-not-outlive-the-session ()
  "A session authorization is not written to persistent storage."
  (chat-test-with-temp-dir
   (chat-test-with-authorizations
    (let* ((chat-session-directory temp-dir)
           (session (chat-session-create "Approval Session"))

           (chat-approval-noninteractive-policy 'ask)
           (chat-approval-decision-function (lambda (&rest _args) 'allow-session)))
      (chat-approval-authorize
       (make-chat-forged-tool :id 'shell_execute :name "Shell Execute"
                              :language 'elisp :sensitivity 'project
                              :effects '(write) :is-active t)
       '(:name "shell_execute" :arguments (("command" . "rg -n Sticker .")))
       session)
      (should (chat-session-authorizations session))
      (should-not chat-authorization--persistent-records)))))

(ert-deftest chat-approval-allow-operation-records-exact-persistent-authority ()
  "Remembered approval records the complete exact operation identity."
  (chat-test-with-authorizations
   (let* ((session (make-chat-session :id "session-1" :name "S"))

         (chat-approval-noninteractive-policy 'ask)
         (chat-approval-decision-function
          (lambda (&rest _args) 'allow-operation)))
     (should
      (chat-approval-authorize
       (make-chat-forged-tool
        :id 'files_write
        :name "Write File"
        :language 'elisp
        :sensitivity 'project
        :effects '(write)
        :is-active t)
       '(:name "files_write"
         :arguments (("path" . "/tmp/demo.txt")
                     ("content" . "hello world")))
       session))
     (let ((record (car chat-authorization--persistent-records)))
       (should (chat-authorization-valid-p record))
       (should (eq (chat-authorization-record-source record) 'human))
       (should (equal (chat-authorization-record-session-id record)
                      "session-1"))
       (should (equal (chat-authorization-record-operation record)
                      "files_write"))
       (should (string-prefix-p "permission-"
                                (chat-authorization-record-decision-evidence-id
                                 record)))))))

(ert-deftest chat-approval-observer-receives-pending-options-and-command-context ()
  "Test approval observers receive structured pending context."
  (chat-test-with-authorizations
   (let ((chat-approval-noninteractive-policy 'ask)
        (chat-approval-decision-function
         (lambda (&rest _args)
           'allow-once))
        events)
    (should
     (chat-approval-authorize
      (make-chat-forged-tool
       :id 'shell_execute
       :name "Shell Execute"
       :language 'elisp
       :sensitivity 'project
       :effects '(write)
       :is-active t)
      '(:name "shell_execute"
        :arguments (("command" . "rg -n StickerManager .")))
      nil
      (lambda (event)
        (push event events))))
    (let ((pending (seq-find (lambda (event)
                               (eq (plist-get event :type) 'approval-pending))
                             events))
          (approval (seq-find (lambda (event)
                                (eq (plist-get event :type) 'approval))
                              events)))
      (should (equal (plist-get pending :tool) "shell_execute"))
      (should (equal (plist-get pending :command) "rg -n StickerManager ."))
      (should (equal (mapcar #'car (plist-get pending :options))
                     '("allow once"
                       "allow this exact operation for session"
                       "remember this exact operation"
                       "deny")))
      (should (eq (plist-get approval :decision) 'allow-once))
      (should (equal (plist-get approval :command) "rg -n StickerManager ."))))))

(ert-deftest chat-approval-observer-includes-directory-scope-for-file-writes ()
  "Test approval observers receive directory context for file-write tools."
  (chat-test-with-temp-dir
   (chat-test-with-authorizations
   (let* ((target-file (expand-file-name "docs/guide.md" temp-dir))
          (target-dir (chat-approval--normalize-directory
                       (file-name-directory target-file)))

          (chat-approval-noninteractive-policy 'ask)
          (chat-approval-decision-function
           (lambda (&rest _args)
             'allow-once))
          events)
     (should
      (chat-approval-authorize
       (make-chat-forged-tool
        :id 'files_write
        :name "Write File"
        :language 'elisp
        :sensitivity 'project
        :effects '(write)
        :is-active t)
       `(:name "files_write"
         :arguments (("path" . ,target-file)
                     ("content" . "hello world")))
       nil
       (lambda (event)
         (push event events))))
     (let ((pending (seq-find (lambda (event)
                                (eq (plist-get event :type) 'approval-pending))
                              events)))
       (should (equal (plist-get pending :directory) target-dir))
       (should (member "C-c C-r remember exact operation"
                       (plist-get pending :actions)))
       (should (equal (mapcar #'car (plist-get pending :options))
                      '("allow once"
                        "allow this exact operation for session"
                        "remember this exact operation"
                        "deny"))))))))

(ert-deftest chat-approval-remember-operation-notifies-authorization-created ()
  "Remembered approval emits the bounded authorization identity."
  (chat-test-with-authorizations
   (let ((session (make-chat-session :id "remember-session" :name "S"))

        (chat-approval-noninteractive-policy 'ask)
        (chat-approval-decision-function
         (lambda (&rest _args) 'allow-operation))
        events)
    (should
     (chat-approval-authorize
      (make-chat-forged-tool
       :id 'shell_execute
       :name "Shell Execute"
       :language 'elisp
       :sensitivity 'project
       :effects '(write)
       :is-active t)
      '(:name "shell_execute"
        :arguments (("command" . "rg -n StickerManager .")))
      session
      (lambda (event)
        (push event events))))
    (let ((created (seq-find (lambda (event)
                               (eq (plist-get event :type)
                                   'authorization-created))
                             events)))
      (should (stringp (plist-get created :authorization-id)))
      (should (equal (plist-get created :operation) "shell_execute"))
      (should (eq (plist-get created :storage) 'persistent))))))

(ert-deftest chat-approval-commands-set-pending-decision ()
  "Test approval commands write the expected pending decision."
  (let ((chat-approval--pending-request '(:tool-id shell_execute))
        (chat-approval--pending-decision nil))
    (cl-letf (((symbol-function 'exit-minibuffer)
               (lambda () t)))
      (chat-approval-allow-session)
      (should (eq chat-approval--pending-decision 'allow-session))
      (setq chat-approval--pending-decision nil)
      (chat-approval-allow-operation)
      (should (eq chat-approval--pending-decision 'allow-operation))
      (setq chat-approval--pending-decision nil)
      (chat-approval-deny)
      (should (eq chat-approval--pending-decision 'deny)))))

(ert-deftest chat-approval-event-context-includes-panel-actions ()
  "Test approval event context carries action hints for the panel."
  (let ((context (chat-approval--event-context
                  'shell_execute
                  '(("command" . "pwd")))))
    (should (equal (plist-get context :command) "pwd"))
    (should (equal (plist-get context :risk) 'high))
    (should (equal (plist-get context :actions)
                   '("C-c C-a once"
                     "C-c C-s session"
                     "C-c C-r remember exact operation"
                     "C-c C-d deny")))))

(ert-deftest chat-approval-prompt-includes-shortcut-hints ()
  "Test approval prompts teach the native shortcut flow."
  (let ((prompt (chat-approval--prompt
                 'shell_execute
                 '(("command" . "pwd")))))
    (should (string-match-p "C-c C-a once" prompt))
    (should (string-match-p "C-c C-s session" prompt))
    (should (string-match-p "C-c C-r remember exact operation" prompt))
    (should (string-match-p "C-c C-d deny" prompt))))

(ert-deftest chat-approval-prompt-never-offers-broad-directory-authority ()
  "File-write approval only offers exact operation choices."
  (chat-test-with-temp-dir
   (let* ((target-file (expand-file-name "docs/guide.md" temp-dir))
          (prompt (chat-approval--prompt
                   'files_write
                   `(("path" . ,target-file)
                     ("content" . "hi"))
                   (file-name-directory target-file))))
     (should (string-match-p "C-c C-r remember exact operation" prompt))
     (should-not (string-match-p "directory" prompt)))))

(ert-deftest chat-approval-apply-patch-directory-scope-uses-common-ancestor ()
  "Test apply_patch directory scope can whitelist a shared subtree."
  (chat-test-with-temp-dir
   (let* ((patch (string-join
                  '("*** Begin Patch"
                    "*** Update File: docs/a.md"
                    "@@"
                    "-old"
                    "+new"
                    "*** Update File: docs/sub/b.md"
                    "@@"
                    "-old"
                    "+new"
                    "*** End Patch")
                  "\n"))
          (default-directory temp-dir)
          (scope (chat-approval--directory-scope
                  'apply_patch
                  `(("patch" . ,patch)))))
     (should (equal scope
                    (chat-approval--normalize-directory
                     (expand-file-name "docs" temp-dir)))))))

(ert-deftest chat-approval-directory-scope-uses-the-call-session ()
  "A delayed approval event resolves relative paths in its own workspace."
  (chat-test-with-temp-dir
   (let* ((workspace (expand-file-name "workspace/" temp-dir))
          (elsewhere (expand-file-name "elsewhere/" temp-dir))
          (session (make-chat-session :id "approval-workspace")))
     (make-directory workspace t)
     (make-directory elsewhere t)
     (chat-session-set-working-directory session workspace)
     (let ((default-directory elsewhere))
       (should
        (equal
         (chat-approval--directory-scope
          'files_write '(("path" . "src/sample.py")) session)
         (chat-approval--normalize-directory
          (expand-file-name "src/" workspace))))))))

(ert-deftest chat-approval-repository-id-does-not-infer-session-root ()
  "Approval authority never binds a cwd-only Session to a repository."
  (chat-test-with-temp-dir
   (let* ((session (make-chat-session :id "approval-unbound"))
          (unbound (chat-approval--digest '(unbound "approval-unbound"))))
     (chat-session-set-working-directory session temp-dir)
     (should (equal unbound
                    (chat-approval--proposal-repository-id session)))
     (chat-session-set-root-directory session temp-dir)
     (should-not (equal unbound
                        (chat-approval--proposal-repository-id session))))))
(provide 'test-chat-approval)
;;; test-chat-approval.el ends here
