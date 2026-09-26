;;; test-che-approval.el --- Tests for che-approval -*- lexical-binding: t -*-
;; Copyright (C) 2026 che contributors
;; Author: che contributors
;; Keywords: tests
;;; Commentary:
;; Unit tests for approval handling.
;;; Code:
(require 'ert)
(require 'cl-lib)
(require 'test-helper)
(require 'che-session)
(require 'che-approval)
(require 'che-files)
(require 'che-tool-forge)
(require 'che-tool-shell)
(ert-deftest che-approval-allows-safe-tool-without-prompt ()
  "Test that safe tools do not prompt for approval."
  (let (prompted)
    (cl-letf (((symbol-function 'y-or-n-p)
               (lambda (_prompt)
                 (setq prompted t)
                 t)))
      (should
       (che-approval-authorize
        (make-che-forged-tool
         :id 'files_read
         :name "Read File"
         :language 'elisp
         :sensitivity 'project
         :effects '(read)
         :is-active t)
        '(:name "files_read" :arguments (("path" . "/tmp/demo.txt")))))
      (should-not prompted))))

(ert-deftest che-approval-requires-metadata-declared-effects-and-sensitivity ()
  "Test permission metadata drives the shared approval gate."
  (should
   (che-approval-tool-required-p
    (make-che-forged-tool
     :id 'write-record
     :sensitivity 'project
     :effects '(write))))
  (should
   (che-approval-tool-required-p
    (make-che-forged-tool
     :id 'read-mail
     :sensitivity 'correspondence
     :effects '(read))))
  (should-not
   (che-approval-tool-required-p
    (make-che-forged-tool
     :id 'read-project
     :sensitivity 'project
     :effects '(read))))
  (should-error (che-approval-tool-required-p 'write-record)
                :type 'error))

(ert-deftest che-approval-supports-call-specific-predicates ()
  "Test tools can require approval only for sensitive call targets."
  (let ((tool (make-che-forged-tool
               :id 'dynamic-read
               :sensitivity 'project
               :effects '(read)
               :approval-predicate
               (lambda (call)
                 (equal (cdr (assoc "scope" (plist-get call :arguments)))
                        "personal")))))
    (should-not
     (che-approval-tool-required-p
      tool '(:arguments (("scope" . "project")))))
    (should
     (che-approval-tool-required-p
      tool '(:arguments (("scope" . "personal")))))))
(ert-deftest che-approval-prompts-for-dangerous-tool ()
  "Test that dangerous tools use the decision hook."
  (let ((che-approval-noninteractive-policy 'ask)
        (che-approval-decision-function
         (lambda (_tool-id _arguments &optional _session)
           'allow-once)))
    (should (eq (che-approval--decide
                 'files_write
                 '(("path" . "/tmp/demo.txt")
                   ("content" . "hello world")))
                'allow-once))))

(ert-deftest che-approval-prompts-for-tool-creation ()
  "Test that forged tool creation also requests approval."
  (let ((che-approval-tool-creation-required t)
        (che-approval-noninteractive-policy 'ask)
        captured-prompt)
    (cl-letf (((symbol-function 'y-or-n-p)
               (lambda (prompt)
                 (setq captured-prompt prompt)
                 t)))
      (should (che-approval-request-tool-creation
               "Create a tool that lists windows"
               '(:id window-tool :language elisp)))
      (should (string-match-p "window-tool" captured-prompt)))))

(ert-deftest che-approval-allow-session-grants-only-what-was-approved ()
  "Allowing for the session must not switch the whole session to automatic."
  (che-test-with-temp-dir
   (che-test-with-authorizations
    (let* ((che-session-directory temp-dir)
           (session (che-session-create "Approval Session"))

           (che-approval-noninteractive-policy 'ask)
           (asked 0)
           (che-approval-decision-function
            (lambda (&rest _args)
              (setq asked (1+ asked))
              'allow-session)))
      (should
       (che-approval-authorize
        (make-che-forged-tool
         :id 'shell_execute
         :name "Shell Execute"
         :language 'elisp
         :sensitivity 'project
         :effects '(write)
         :is-active t)
        '(:name "shell_execute"
          :arguments (("command" . "rg -n Sticker .")))
        session))
      (should (eq (che-approval-effective-mode session) 'manual))
      ;; The same command needs no second question.
      (should
       (che-approval-authorize
        (make-che-forged-tool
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
       (che-approval-authorize
        (make-che-forged-tool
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

(ert-deftest che-approval-session-authorizations-do-not-outlive-the-session ()
  "A session authorization is not written to persistent storage."
  (che-test-with-temp-dir
   (che-test-with-authorizations
    (let* ((che-session-directory temp-dir)
           (session (che-session-create "Approval Session"))

           (che-approval-noninteractive-policy 'ask)
           (che-approval-decision-function (lambda (&rest _args) 'allow-session)))
      (che-approval-authorize
       (make-che-forged-tool :id 'shell_execute :name "Shell Execute"
                              :language 'elisp :sensitivity 'project
                              :effects '(write) :is-active t)
       '(:name "shell_execute" :arguments (("command" . "rg -n Sticker .")))
       session)
      (should (che-session-authorizations session))
      (should-not che-authorization--persistent-records)))))

(ert-deftest che-approval-allow-operation-records-exact-persistent-authority ()
  "Remembered approval records the complete exact operation identity."
  (che-test-with-authorizations
   (let* ((session (make-che-session :id "session-1" :name "S"))

         (che-approval-noninteractive-policy 'ask)
         (che-approval-decision-function
          (lambda (&rest _args) 'allow-operation)))
     (should
      (che-approval-authorize
       (make-che-forged-tool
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
     (let ((record (car che-authorization--persistent-records)))
       (should (che-authorization-valid-p record))
       (should (eq (che-authorization-record-source record) 'human))
       (should (equal (che-authorization-record-session-id record)
                      "session-1"))
       (should (equal (che-authorization-record-operation record)
                      "files_write"))
       (should (string-prefix-p "permission-"
                                (che-authorization-record-decision-evidence-id
                                 record)))))))

(ert-deftest che-approval-observer-receives-pending-options-and-command-context ()
  "Test approval observers receive structured pending context."
  (che-test-with-authorizations
   (let ((che-approval-noninteractive-policy 'ask)
        (che-approval-decision-function
         (lambda (&rest _args)
           'allow-once))
        events)
    (should
     (che-approval-authorize
      (make-che-forged-tool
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

(ert-deftest che-approval-observer-includes-directory-scope-for-file-writes ()
  "Test approval observers receive directory context for file-write tools."
  (che-test-with-temp-dir
   (che-test-with-authorizations
   (let* ((target-file (expand-file-name "docs/guide.md" temp-dir))
          (target-dir (che-approval--normalize-directory
                       (file-name-directory target-file)))

          (che-approval-noninteractive-policy 'ask)
          (che-approval-decision-function
           (lambda (&rest _args)
             'allow-once))
          events)
     (should
      (che-approval-authorize
       (make-che-forged-tool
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

(ert-deftest che-approval-remember-operation-notifies-authorization-created ()
  "Remembered approval emits the bounded authorization identity."
  (che-test-with-authorizations
   (let ((session (make-che-session :id "remember-session" :name "S"))

        (che-approval-noninteractive-policy 'ask)
        (che-approval-decision-function
         (lambda (&rest _args) 'allow-operation))
        events)
    (should
     (che-approval-authorize
      (make-che-forged-tool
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

(ert-deftest che-approval-commands-set-pending-decision ()
  "Test approval commands write the expected pending decision."
  (let ((che-approval--pending-request '(:tool-id shell_execute))
        (che-approval--pending-decision nil))
    (cl-letf (((symbol-function 'exit-minibuffer)
               (lambda () t)))
      (che-approval-allow-session)
      (should (eq che-approval--pending-decision 'allow-session))
      (setq che-approval--pending-decision nil)
      (che-approval-allow-operation)
      (should (eq che-approval--pending-decision 'allow-operation))
      (setq che-approval--pending-decision nil)
      (che-approval-deny)
      (should (eq che-approval--pending-decision 'deny)))))

(ert-deftest che-approval-event-context-includes-panel-actions ()
  "Test approval event context carries action hints for the panel."
  (let ((context (che-approval--event-context
                  'shell_execute
                  '(("command" . "pwd")))))
    (should (equal (plist-get context :command) "pwd"))
    (should (equal (plist-get context :risk) 'high))
    (should (equal (plist-get context :actions)
                   '("C-c C-a once"
                     "C-c C-s session"
                     "C-c C-r remember exact operation"
                     "C-c C-d deny")))))

(ert-deftest che-approval-prompt-includes-shortcut-hints ()
  "Test approval prompts teach the native shortcut flow."
  (let ((prompt (che-approval--prompt
                 'shell_execute
                 '(("command" . "pwd")))))
    (should (string-match-p "C-c C-a once" prompt))
    (should (string-match-p "C-c C-s session" prompt))
    (should (string-match-p "C-c C-r remember exact operation" prompt))
    (should (string-match-p "C-c C-d deny" prompt))))

(ert-deftest che-approval-prompt-never-offers-broad-directory-authority ()
  "File-write approval only offers exact operation choices."
  (che-test-with-temp-dir
   (let* ((target-file (expand-file-name "docs/guide.md" temp-dir))
          (prompt (che-approval--prompt
                   'files_write
                   `(("path" . ,target-file)
                     ("content" . "hi"))
                   (file-name-directory target-file))))
     (should (string-match-p "C-c C-r remember exact operation" prompt))
     (should-not (string-match-p "directory" prompt)))))

(ert-deftest che-approval-apply-patch-directory-scope-uses-common-ancestor ()
  "Test apply_patch directory scope can whitelist a shared subtree."
  (che-test-with-temp-dir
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
          (scope (che-approval--directory-scope
                  'apply_patch
                  `(("patch" . ,patch)))))
     (should (equal scope
                    (che-approval--normalize-directory
                     (expand-file-name "docs" temp-dir)))))))

(ert-deftest che-approval-directory-scope-uses-the-call-session ()
  "A delayed approval event resolves relative paths in its own workspace."
  (che-test-with-temp-dir
   (let* ((workspace (expand-file-name "workspace/" temp-dir))
          (elsewhere (expand-file-name "elsewhere/" temp-dir))
          (session (make-che-session :id "approval-workspace")))
     (make-directory workspace t)
     (make-directory elsewhere t)
     (che-session-set-working-directory session workspace)
     (let ((default-directory elsewhere))
       (should
        (equal
         (che-approval--directory-scope
          'files_write '(("path" . "src/sample.py")) session)
         (che-approval--normalize-directory
          (expand-file-name "src/" workspace))))))))

(ert-deftest che-approval-repository-id-does-not-infer-session-root ()
  "Approval authority never binds a cwd-only Session to a repository."
  (che-test-with-temp-dir
   (let* ((session (make-che-session :id "approval-unbound"))
          (unbound (che-approval--digest '(unbound "approval-unbound"))))
     (che-session-set-working-directory session temp-dir)
     (should (equal unbound
                    (che-approval--proposal-repository-id session)))
     (che-session-set-root-directory session temp-dir)
     (should-not (equal unbound
                        (che-approval--proposal-repository-id session))))))
(provide 'test-che-approval)
;;; test-che-approval.el ends here
