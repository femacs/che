;;; test-che-session.el --- Tests for che-session.el -*- lexical-binding: t -*-

;; Copyright (C) 2026 che contributors

;; Author: che contributors
;; Keywords: tests

;; This file is not part of GNU Emacs.

;;; Commentary:

;; Unit tests for che-session.el session management functionality.

;;; Code:

(require 'ert)
(require 'test-helper)
(require 'cl-lib)
(require 'che-session-tree)

(ert-deftest che-message-serialization-retains-construction-timestamp ()
  "Serialization cannot manufacture drift when a commit spans clock ticks."
  (let* ((message (make-che-message :id "fixed-clock" :role :user :content "hello"))
         (timestamp (che-message-timestamp message))
         (encoded (json-encode (che-message--serialize message)))
         (later (time-add timestamp 60)))
    (should timestamp)
    (cl-letf (((symbol-function 'current-time) (lambda () later)))
      (should (equal encoded (json-encode (che-message--serialize message)))))
  (should-error
   (che-message--serialize
    (make-che-message :id "missing-clock" :role :user :timestamp nil)))))

(ert-deftest che-session-summary-preserves-committed-storage-context ()
  "A summary cannot erase the Run/Task/profile recorded beside its revision."
  (che-test-with-temp-dir
   (let* ((session (che-session-create "summary context" 'kimi-code))
          (message (make-che-message :id "summary-history" :role :user :content "keep"))
          (context '(:run-id "summary-run" :task-id "summary-task" :profile "summary-profile"))
          (seed (che-session-append-messages-async session (list message) nil context))
          called)
     (che-test-store-wait (lambda () (che-session-store-handle-done-p seed)))
     (should (che-session-store-handle-committed-p seed))
     (let ((handle (che-session-add-summary session "summary" nil (lambda (entry) (setq called entry)))))
       (should-not called)
       (should-not (che-session-summaries session))
       (che-test-store-wait (lambda () (che-session-store-handle-done-p handle)))
       (should (che-session-store-handle-committed-p handle))
       (should called)
       (let* ((view (che-session-committed-view session))
              (recorded (alist-get 'sessionStoreContext (alist-get 'metadata (plist-get view :state)))))
         (should (equal "summary-run" (alist-get 'runId recorded)))
         (should (equal "summary-task" (alist-get 'taskId recorded)))
         (should (equal "summary-profile" (alist-get 'profileId recorded))))
       (should (equal "keep" (che-message-content (car (che-session-messages session)))))))))

;; Test session structure
(ert-deftest che-session-structure-test ()
  "Test that che-session struct is defined correctly."
  (skip-unless (featurep 'che-session))
  (let ((session (make-che-session
                  :id "test-id"
                  :name "test-session"
                  :model-id 'gpt-4o)))
    (should (che-session-p session))
    (should (string= (che-session-id session) "test-id"))
    (should (string= (che-session-name session) "test-session"))
    (should (eq (che-session-model-id session) 'gpt-4o))))

(ert-deftest che-session-defaults-test ()
  "Test that che-session has correct default values."
  (skip-unless (featurep 'che-session))
  (let ((session (make-che-session :id "test")))
    (should (listp (che-session-messages session)))
    (should (null (che-session-messages session)))
    (should (listp (che-session-prompt-stack session)))))

;; Test message structure
(ert-deftest che-message-structure-test ()
  "Test that che-message struct is defined correctly."
  (let ((msg (make-che-message
              :id "msg-1"
              :role :user
              :content "Hello world")))
    (should (che-message-p msg))
    (should (string= (che-message-id msg) "msg-1"))
    (should (eq (che-message-role msg) :user))
    (should (string= (che-message-content msg) "Hello world"))))

(ert-deftest che-message-typed-content-survives-session-round-trip ()
  "Text and attachment references persist while text remains compatible."
  (che-test-with-temp-dir
   (let* ((che-session-directory (expand-file-name "sessions/" temp-dir))
          (che-attachment-directory (expand-file-name "attachments/" temp-dir))
          (source (expand-file-name "note.txt" temp-dir))
          (session (che-test-silently
                    (che-session-create "Typed" 'gpt-4o))))
     (with-temp-file source (insert "attachment"))
     (che-session-add-message
      session
      (make-che-message
       :id "typed-1"
       :role :user
       :content "Read this"
       :content-parts
       (list (che-content-text-part "Read this")
             (che-content-attach-file source))))
     (let* ((loaded (che-session-load (che-session-id session)))
            (message (car (che-session-messages loaded)))
            (parts (che-message-parts message)))
       (should (equal (che-message-text message) "Read this"))
       (should (equal (mapcar #'che-content-part-type parts)
                      '(text file)))
       (should (equal (che-content-part-file-text (cadr parts))
                      "attachment"))))))

;; Test session creation
(ert-deftest che-session-create-test ()
  "Test creating a new session."
  (skip-unless (fboundp 'che-session-create))
  (che-test-with-temp-dir
   (let* ((che-session-directory temp-dir)
          (session (che-test-silently
                    (che-session-create "My Session" 'gpt-4o))))
     (should session)
     (should (che-session-p session))
     (should (string= (che-session-name session) "My Session"))
     (should (eq (che-session-model-id session) 'gpt-4o))
     (should (stringp (che-session-id session))))))

(ert-deftest che-session-anonymous-name-stays-empty-with-unique-display-label ()
  "Anonymous identity is the id; its temporary UI label is derived only."
  (che-test-with-temp-dir
   (let* ((che-session-directory temp-dir)
          (first (che-test-silently (che-session-create nil 'kimi)))
          (second (che-test-silently (che-session-create nil 'kimi))))
     (should (che-session-anonymous-p first))
     (should (null (che-session-name first)))
     (should (string-prefix-p "Untitled "
                              (che-session-display-name first)))
     (should-not (equal (che-session-display-name first)
                        (che-session-display-name second)))
     (should (eq 'anonymous
                 (che-session-metadata-get first 'name-origin)))
     (should (eq 'pending
                 (che-session-metadata-get first 'auto-title-state))))))

(ert-deftest che-session-ids-stay-unique-within-one-second ()
  "Sessions created in the same second never share an id or a stored file."
  (che-test-with-temp-dir
   (let* ((che-session-directory temp-dir)
          (che-session-auto-save t)
          (ids (mapcar
                (lambda (_)
                  (che-session-id
                   (che-test-silently (che-session-create nil 'kimi))))
                (number-sequence 1 64))))
     (dolist (id ids)
       (should (string-match-p "\\`[0-9]\\{14\\}-[0-9]+\\'" id)))
     (should (= 64 (length (delete-dups (copy-sequence ids)))))
     (should (= 64 (length (directory-files temp-dir nil "\\.jsonl\\'")))))))

(ert-deftest che-session-manual-name-normalizes-and-closes-auto-title ()
  "An explicit name is durable and owns the title against late automation."
  (che-test-with-temp-dir
   (let* ((che-session-directory temp-dir)
          (session (che-test-silently (che-session-create nil 'kimi))))
     (let ((handle (che-session-set-name session "  Fix   session\ncreation  " 'manual)))
       (should (che-session-store-handle-p handle))
       (should (che-session-anonymous-p session))
       (che-test-store-wait (lambda () (che-session-store-handle-done-p handle)))
       (should (che-session-store-handle-committed-p handle)))
     (should (equal "Fix session creation" (che-session-name session)))
     (should (eq 'manual
                 (che-session-metadata-get session 'name-origin)))
     (should (eq 'complete
                 (che-session-metadata-get session 'auto-title-state)))
     (let ((loaded (che-session-load (che-session-id session))))
       (should (equal "Fix session creation" (che-session-name loaded)))
       (should (equal "manual"
                      (che-session-metadata-get loaded 'name-origin)))))))

;; Test session persistence
(ert-deftest che-session-save-and-load-test ()
  "Test saving and loading a session."
  (skip-unless (and (fboundp 'che-session-save)
                    (fboundp 'che-session-load)))
  (che-test-with-temp-dir
   (let* ((che-session-directory temp-dir)
          (session (che-test-silently
                    (che-session-create "Test" 'gpt-4o)))
          (session-id (che-session-id session)))
     ;; Add a message
     (che-session-add-message session
                               (make-che-message
                                :id "m1"
                                :role :user
                                :content "Test message"))
     ;; Save
     (che-session-save session)
     ;; Load
     (let ((loaded (che-session-load session-id)))
       (should loaded)
       (should (string= (che-session-id loaded) session-id))
       (should (string= (che-session-name loaded) "Test"))
       (should (= (length (che-session-messages loaded)) 1))))))

(ert-deftest che-session-save-and-load-preserves-tool-message-pair ()
  "Tool calls and results persist as two ordered messages."
  (che-test-with-temp-dir
   (let* ((che-session-directory temp-dir)
          (session (che-test-silently
                    (che-session-create "Test" 'gpt-4o)))
          (session-id (che-session-id session)))
     (che-session-add-message
      session
      (make-che-message
       :id "m1"
       :role :assistant
       :content ""
       :tool-calls '((:id "call-1" :name "demo" :arguments (("input" . "hello"))))
       :raw-request "{\"request\":true}"
       :raw-response "{\"response\":true}"))
     (che-session-add-message
      session
      (make-che-message
       :id "tool-1"
       :role :tool
       :content "done"
       :metadata '(:tool-call-id "call-1")))
     (che-session-save session)
     (let* ((loaded (che-session-load session-id))
            (assistant (car (che-session-messages loaded)))
            (tool (cadr (che-session-messages loaded))))
       (should (equal (che-message-tool-calls assistant)
                      '((:id "call-1" :name "demo" :arguments (("input" . "hello"))))))
       (should (eq (che-message-role tool) :tool))
       (should (string= (che-message-content tool) "done"))
       (should (equal (plist-get (che-message-metadata tool) :tool-call-id)
                      "call-1"))
       (should (string= (che-message-raw-request assistant) "{\"request\":true}"))
       (should (string= (che-message-raw-response assistant) "{\"response\":true}"))))))

(ert-deftest che-session-preserves-structured-tool-result-format ()
  (che-test-with-temp-dir
   (let* ((che-session-directory temp-dir)
          (session (che-session-create "MDP tool result" 'gpt-4o))
          (message
           (make-che-message
            :id "tool-1" :role :tool
            :content "- status: opened\n"
            :metadata '(:tool-call-id "call-1" :content-format mdp))))
     (che-session-add-message session message)
     (che-session-save session)
     (let* ((loaded (che-session-load (che-session-id session)))
            (restored (car (che-session-messages loaded))))
       (should (equal "- status: opened\n" (che-message-text restored)))
       (should (equal "mdp"
                      (plist-get (che-message-metadata restored)
                                 :content-format)))))))

(ert-deftest che-session-a-message-keeps-its-date-through-a-reopen ()
  "A reopened session used to come back dated 1970.

`parse-time-string' returns a decoded time and the loader handed it to
`decode-time', which reads its argument as a time value instead: the
seconds and minutes were taken for the halves of an epoch offset, so every
message landed a few weeks into January 1970.  Saving was correct, which
is why this only showed up in sessions that had been opened again -- and
then the wrong date was written back over the right one."
  (che-test-with-temp-dir
   (let* ((session (che-session-create "Test" 'gpt-4o))
          (session-id (che-session-id session))
          (when-sent (encode-time 30 45 14 26 8 2026)))
     (che-session-add-message
      session
      (make-che-message :id "m1" :role :user :content "hi"
                         :timestamp when-sent))
     (che-session-save session)
     (let* ((loaded (che-session-load session-id))
            (message (car (che-session-messages loaded))))
       (should (equal (format-time-string "%Y-%m-%dT%H:%M:%S"
                                          (che-message-timestamp message))
                      "2026-08-26T14:45:30"))))))

(ert-deftest che-session-a-date-survives-two-reopens ()
  "The corrupted date was written back, so each reopen had to be checked."
  (che-test-with-temp-dir
   (let ((session-id nil))
     (let ((session (che-session-create "Test" 'gpt-4o)))
       (setq session-id (che-session-id session))
       (che-session-add-message
        session
        (make-che-message :id "m1" :role :user :content "hi"
                           :timestamp (encode-time 0 0 12 1 6 2026)))
       (che-session-save session))
     (che-session-save (che-session-load session-id))
     (let ((message (car (che-session-messages
                          (che-session-load session-id)))))
       (should (equal (format-time-string "%Y-%m-%d"
                                          (che-message-timestamp message))
                      "2026-06-01"))))))

(ert-deftest che-session-keeps-its-own-dates-through-a-reopen ()
  "The session header carried the same bug as its messages."
  (che-test-with-temp-dir
   (let* ((session (che-session-create "Test" 'gpt-4o))
          (session-id (che-session-id session))
          (created (che-session-created-at session)))
     (che-session-save session)
     (let ((loaded (che-session-load session-id)))
       (should (equal (format-time-string "%Y-%m-%dT%H:%M:%S" created)
                      (format-time-string
                       "%Y-%m-%dT%H:%M:%S"
                       (che-session-created-at loaded))))))))

(ert-deftest che-session-save-and-load-preserves-keyword-roles ()
  "Test role keywords survive a save and load round trip."
  (che-test-with-temp-dir
   (let* ((che-session-directory temp-dir)
          (session (che-test-silently
                    (che-session-create "Role Test" 'gpt-4o)))
          (session-id (che-session-id session)))
     (che-session-add-message
      session
      (make-che-message
       :id "m1"
       :role :assistant
       :content ""
       :timestamp (current-time)))
     (che-session-save session)
     (let* ((loaded (che-session-load session-id))
            (message (car (che-session-messages loaded))))
       (should (eq (che-message-role message) :assistant))))))

(ert-deftest che-session-save-and-load-preserves-tool-config ()
  "Test per-session tool overlays survive a save and load round trip."
  (che-test-with-temp-dir
   (let* ((che-session-directory temp-dir)
          (session (che-test-silently
                    (che-session-create "Tool Config" 'gpt-4o)))
          (session-id (che-session-id session)))
     (che-session-set-tool-config
      session
      '(:default t
        :disabled-tools (danger-tool)
        :enabled-tools (safe-tool)
        :packs (programming office)))
     (che-session-save session)
     (let ((loaded (che-session-load session-id)))
       (should (equal (che-session-tool-config loaded)
                      '(:default t
                        :disabled-tools (danger-tool)
                        :enabled-tools (safe-tool)
                        :packs (programming office))))
       (should (che-session-tool-enabled-p loaded 'safe-tool))
       (should-not (che-session-tool-enabled-p loaded 'danger-tool))))))

(ert-deftest che-session-explicit-empty-tool-list-disables-every-tool ()
  "An explicit empty allowlist means no tools, not an absent allowlist."
  (let ((session (make-che-session
                  :id "no-tools" :tool-config '(:enabled-tools nil))))
    (should-not (che-session-tool-enabled-p session 'anything))))

(ert-deftest che-session-advertised-tool-menu-is-never-persisted ()
  "The current writer never persists the transient provider tool menu.

A run once froze its narrowed menu into the session file, and every later
run read it back and could not reach the tools it hid -- the model spent
its turns managing the plan instead of doing the work.  The menu is
rebuilt per request, so the writer omits it."
  (che-test-with-temp-dir
   (let* ((che-session-directory temp-dir)
          (session (che-test-silently
                    (che-session-create "Transient Menu" 'kimi)))
          (session-id (che-session-id session)))
     (che-session-set-tool-config
      session
      '(:enabled-tools (files_read files_write shell_execute)
        :advertised-tools (files_write)))
     (che-session-save session)
     (let ((loaded (che-session-load session-id)))
       (should-not (plist-member (che-session-tool-config loaded)
                                 :advertised-tools))
       (should (equal (plist-get (che-session-tool-config loaded)
                                 :enabled-tools)
                      '(files_read files_write shell_execute)))))))

(ert-deftest che-session-rejects-persisted-transient-tool-menu ()
  "An obsolete provider menu on disk is rejected instead of repaired."
  (che-test-with-temp-dir
   (let* ((che-session-directory temp-dir)
          (session (che-session-create "Invalid Menu" 'kimi))
          (file (che-session-history-file session))
          (state (che-session--state-entry session)))
     (setcdr (assq 'toolConfig state)
             '((enabled-tools . ["files_read"])
               (advertised-tools . ["files_read"])))
     (with-temp-file file
       (insert (json-encode (che-session--header-entry session)) "\n")
       (insert (json-encode state) "\n"))
     (should-error (che-session--load-jsonl file) :type 'error)
     (should-not (che-session-load (che-session-id session))))))

(ert-deftest che-session-rejects-bundled-tool-results ()
  "The current message record has no bundled assistant result field."
  (che-test-with-temp-dir
   (let* ((che-session-directory temp-dir)
          (session (che-session-create "Exact Tools" 'kimi))
          (file (che-session-history-file session))
          (message
           (che-session--message-entry
            (make-che-message
             :id "assistant-1" :role :assistant :content ""
             :tool-calls '((:id "call-1" :name "demo" :arguments nil))))))
     (setq message (append message '((toolResults . ["old result"]))))
     (with-temp-file file
       (insert (json-encode (che-session--header-entry session)) "\n")
       (insert (json-encode (che-session--state-entry session)) "\n")
       (insert (json-encode message) "\n"))
     (should-error (che-session--load-jsonl file) :type 'error)
     (should-not (che-session-load (che-session-id session))))))

(ert-deftest che-session-rejects-tool-call-without-id ()
  "Every durable assistant call has an explicit pairing id."
  (let ((call '((name . "demo") (arguments))))
    (should-error (che-session--normalize-tool-call call) :type 'error)))

(ert-deftest che-session-requires-explicit-tree-state ()
  "Missing branch or leaf fields never trigger identity inference."
  (che-test-with-temp-dir
   (let* ((che-session-directory temp-dir)
          (session (che-session-create "Exact Tree" 'kimi))
          (file (che-session-history-file session)))
     (dolist (field '(branchId leafMessageId))
       (let ((state (che-session--state-entry session)))
         (setq state (assq-delete-all field state))
         (with-temp-file file
           (insert (json-encode (che-session--header-entry session)) "\n")
           (insert (json-encode state) "\n"))
         (should-error (che-session--load-jsonl file) :type 'error))))))

(ert-deftest che-session-save-and-load-preserves-tree-and-summary-data ()
  "Test session tree metadata, message branch fields, and summaries persist."
  (che-test-with-temp-dir
   (let* ((che-session-directory temp-dir)
          (session (che-session-create "Branch" 'kimi))
          (session-id (che-session-id session)))
     (che-session-set-tree-info
      session
      :parent-session-id "parent-session"
      :branch-id "branch-a"
      :leaf-message-id "m1")
     (che-session-add-message
      session
      (make-che-message
       :id "m1"
       :role :user
       :content "hello"
       :parent-id "root"
       :branch-ids '("m2")))
     (let ((handle (che-session-add-summary session "Earlier context" '((kind . "manual")))))
       (che-test-store-wait (lambda () (che-session-store-handle-done-p handle)))
       (should (che-session-store-handle-committed-p handle)))
     (let* ((loaded (che-session-load session-id))
            (message (car (che-session-messages loaded)))
            (summary (car (che-session-summaries loaded))))
       (should (string= (che-session-parent-session-id loaded)
                        "parent-session"))
       (should (string= (che-session-branch-id loaded) "branch-a"))
       (should (string= (che-session-leaf-message-id loaded) "m1"))
       (should (string= (che-message-parent-id message) "root"))
       (should (equal (che-message-branch-ids message) '("m2")))
       (should (string= (cdr (assoc 'summary summary)) "Earlier context"))))))

;; Test session listing
(ert-deftest che-session-list-test ()
  "Test listing all sessions."
  (skip-unless (fboundp 'che-session-list))
  (che-test-with-temp-dir
   (let ((che-session-directory temp-dir))
     ;; Create two sessions
     (che-session-create "Session 1" 'gpt-4o)
     (che-session-create "Session 2" 'claude-sonnet)
     ;; List
     (let ((sessions (che-session-list)))
       (should (= (length sessions) 2))
       (should (cl-find "Session 1" sessions
                        :key #'che-session-name
                        :test #'string=))
       (should (cl-find "Session 2" sessions
                        :key #'che-session-name
                        :test #'string=))))))

;; Test message addition
(ert-deftest che-session-add-message-test ()
  "Test adding messages to a session."
  (skip-unless (fboundp 'che-session-add-message))
  (skip-unless (featurep 'che-session))
  (let ((session (make-che-session :id "test")))
    (che-session-add-message
     session
     (make-che-message :id "m1" :role :user :content "Hello"))
    (should (= (length (che-session-messages session)) 1))
    (che-session-add-message
     session
     (make-che-message :id "m2" :role :assistant :content "Hi"))
    (should (= (length (che-session-messages session)) 2))
    (should (eq (che-message-role
                 (car (last (che-session-messages session))))
                :assistant))))

(ert-deftest che-session-clear-messages-test ()
  "Test clearing all messages from a session."
  (let ((session (make-che-session :id "test")))
    (che-session-add-message
     session
     (make-che-message :id "u1" :role :user :content "hello"))
    (che-session-clear-messages session)
    (should (equal (che-session-messages session) nil))))

(ert-deftest che-session-find-last-message-without-predicate-returns-tail ()
  "Test the generic last-message helper returns the final message by default."
  (let ((session (make-che-session :id "test")))
    (che-session-add-message
     session
     (make-che-message :id "u1" :role :user :content "hello"))
    (che-session-add-message
     session
     (make-che-message :id "a1" :role :assistant :content "hi"))
    (should (string= (che-message-id (che-session-find-last-message session))
                     "a1"))))

(ert-deftest che-session-find-last-message-by-role-test ()
  "Test finding the last message for a given role."
  (let ((session (make-che-session :id "test")))
    (che-session-add-message
     session
     (make-che-message :id "u1" :role :user :content "hello"))
    (che-session-add-message
     session
     (make-che-message :id "a1" :role :assistant :content "hi"))
    (che-session-add-message
     session
     (make-che-message :id "u2" :role :user :content "again"))
    (let ((user-msg (che-session-find-last-message-by-role session :user))
          (assistant-msg (che-session-find-last-message-by-role session :assistant)))
      (should (string= (che-message-id user-msg) "u2"))
      (should (string= (che-message-id assistant-msg) "a1")))))

(ert-deftest che-session-find-last-message-by-role-returns-nil-when-missing ()
  "Test role lookup returns nil when no message matches."
  (let ((session (make-che-session :id "test")))
    (che-session-add-message
     session
     (make-che-message :id "u1" :role :user :content "hello"))
    (should-not (che-session-find-last-message-by-role session :assistant))))

(ert-deftest che-session-truncate-after-message-test ()
  "Test truncating session history at a message boundary."
  (let ((session (make-che-session :id "test")))
    (che-session-add-message
     session
     (make-che-message :id "u1" :role :user :content "hello"))
    (che-session-add-message
     session
     (make-che-message :id "a1" :role :assistant :content "hi"))
    (che-session-add-message
     session
     (make-che-message :id "u2" :role :user :content "again"))
    (should (che-session-truncate-after-message session "a1"))
    (should (equal (mapcar #'che-message-id (che-session-messages session))
                   '("u1" "a1")))
    (should (che-session-truncate-after-message session "a1" t))
    (should (equal (mapcar #'che-message-id (che-session-messages session))
                   '("u1")))))

(ert-deftest che-session-truncate-after-message-returns-nil-for-missing-id ()
  "Test truncation leaves history unchanged when the message is missing."
  (let ((session (make-che-session :id "test")))
    (che-session-add-message
     session
     (make-che-message :id "u1" :role :user :content "hello"))
    (should-not (che-session-truncate-after-message session "missing"))
    (should (equal (mapcar #'che-message-id (che-session-messages session))
                   '("u1")))))

(ert-deftest che-session-replace-message-content-test ()
  "Test replacing content on an existing message."
  (let ((session (make-che-session :id "test")))
    (che-session-add-message
     session
     (make-che-message :id "u1" :role :user :content "hello"))
    (should (che-session-replace-message-content session "u1" "updated"))
    (should (string= (che-message-content
                      (car (che-session-messages session)))
                     "updated"))))

(ert-deftest che-session-replace-message-content-returns-nil-for-missing-id ()
  "Test replacement leaves history unchanged when the message is missing."
  (let ((session (make-che-session :id "test")))
    (che-session-add-message
     session
     (make-che-message :id "u1" :role :user :content "hello"))
    (should-not (che-session-replace-message-content session "missing" "updated"))
    (should (string= (che-message-content
                      (car (che-session-messages session)))
                     "hello"))))

;; Test session deletion
(ert-deftest che-session-delete-test ()
  "Test deleting a session."
  (skip-unless (fboundp 'che-session-delete))
  (che-test-with-temp-dir
   (let* ((che-session-directory temp-dir)
          (session (che-test-silently
                    (che-session-create "To Delete" 'gpt-4o)))
          (id (che-session-id session)))
     (che-session-save session)
     (should (file-exists-p
              (expand-file-name (format "%s.jsonl" id) temp-dir)))
     (che-session-delete id)
     (should-not (file-exists-p
                  (expand-file-name (format "%s.jsonl" id) temp-dir))))))

;; Test session rename
(ert-deftest che-session-rename-test ()
  "Test renaming a session."
  (skip-unless (fboundp 'che-session-rename))
  (che-test-with-temp-dir
   (let* ((che-session-directory temp-dir)
          (session (che-session-create "Old Name" 'gpt-4o))
          (id (che-session-id session)))
     (let ((handle (che-session-rename id "New Name")))
       (should (che-session-store-handle-p handle))
       (che-test-store-wait (lambda () (che-session-store-handle-done-p handle)))
       (should (che-session-store-handle-committed-p handle)))
     (let ((loaded (che-session-load id)))
       (should (string= (che-session-name loaded) "New Name"))))))

(ert-deftest che-session-list-ignores-invalid-json-files ()
  "Test listing sessions ignores unreadable JSON files."
  (che-test-with-temp-dir
   (let ((che-session-directory temp-dir))
     (che-session-create "Valid Session" 'gpt-4o)
     (with-temp-file (expand-file-name "broken.json" temp-dir)
       (insert "{not-valid"))
     (let ((sessions (che-session-list)))
       (should (= (length sessions) 1))
       (should (string= (che-session-name (car sessions)) "Valid Session"))))))

(ert-deftest che-session-message-ids-are-unique ()
  "Test generated message ids never repeat."
  (let ((ids (cl-loop repeat 2000 collect (che-session-new-message-id))))
    (should (= (length ids) (length (delete-dups ids))))))

(ert-deftest che-session-load-returns-nil-on-corrupt-file ()
  "Test a corrupt session file loads as nil instead of signaling."
  (che-test-with-temp-dir
   (let ((che-session-directory temp-dir))
     (with-temp-file (expand-file-name "broken.json" temp-dir)
       (insert "{not json"))
     (should-not (che-session-load "broken")))))

(ert-deftest che-session-save-leaves-no-temp-files ()
  "Test atomic save cleans up its temporary file."
  (che-test-with-temp-dir
   (let ((che-session-directory temp-dir))
     (che-session-save (che-session-create "atomic" 'kimi))
     (should (null (directory-files temp-dir nil "^\\.session-"))))))

(ert-deftest che-session-jsonl-incremental-append-keeps-complete-records ()
  "Test incremental append keeps one complete record per line."
  (che-test-with-temp-dir
   (let* ((che-session-directory temp-dir)
          (session (che-session-create "Append Session" 'kimi)))
     (che-session-add-message
      session
      (make-che-message :id "m1" :role :user
                         :content "one" :timestamp (current-time)))
     (che-session-add-message
      session
      (make-che-message :id "m2" :role :assistant
                         :content "two" :timestamp (current-time)))
     (let* ((file (expand-file-name
                   (format "%s.jsonl" (che-session-id session))
                   temp-dir))
            (lines (split-string
                    (with-temp-buffer
                      (insert-file-contents file)
                      (buffer-string))
                    "\n" t)))
       ;; header + state, then message + state per added message
       (should (= (length lines) 6))
       (should (string-match-p "\"header\"" (nth 0 lines)))
       (should (string-match-p "\"message\"" (nth 2 lines)))
       (should (null (directory-files temp-dir nil "^\\.append-")))))))

(ert-deftest che-session-state-save-appends-without-copying-history ()
  "Mutable state advances by one record without rewriting old messages."
  (che-test-with-temp-dir
   (let* ((che-session-directory temp-dir)
          (session (che-session-create "State Session" 'kimi)))
     (che-session-add-message
      session
      (make-che-message :id "m1" :role :user
                         :content "one" :timestamp (current-time)))
     (let* ((file (expand-file-name
                   (format "%s.jsonl" (che-session-id session))
                   temp-dir))
            (before (file-attribute-size (file-attributes file))))
       (che-session-metadata-set session 'phase "ready")
       (che-session-save-state session)
       (let* ((after (file-attribute-size (file-attributes file)))
              (growth (- after before))
              (loaded (che-session-load (che-session-id session))))
         (should (> growth 0))
         (should (< growth before))
         (should (equal "ready"
                        (che-session-metadata-get loaded 'phase)))
         (should (equal '("m1")
                        (mapcar #'che-message-id
                                (che-session-messages loaded)))))))))

(ert-deftest che-session-summary-appends-state-without-copying-history ()
  "A durable summary must not rewrite the session message history."
  (che-test-with-temp-dir
   (let* ((che-session-directory temp-dir)
          (session (che-session-create "Summary Session" 'kimi)))
     (let ((seed (che-session-append-messages-async
                  session
                  (list (make-che-message :id "m1" :role :user
                                          :content (make-string 4096 ?x)
                                          :timestamp (current-time))))))
       (che-test-store-wait (lambda () (che-session-store-handle-done-p seed)))
       (should (che-session-store-handle-committed-p seed)))
     (let* ((file (expand-file-name
                   (format "%s.jsonl" (che-session-id session))
                   temp-dir))
            (before-lines
             (length (split-string
                      (with-temp-buffer
                        (insert-file-contents file)
                        (buffer-string))
                      "\n" t))))
       (let ((handle (che-session-add-summary session "Earlier context" '((kind . "automatic")))))
         (che-test-store-wait (lambda () (che-session-store-handle-done-p handle)))
         (should (che-session-store-handle-committed-p handle)))
       (let* ((loaded (che-session-load (che-session-id session)))
              (after-lines
               (length (split-string
                        (with-temp-buffer
                          (insert-file-contents file)
                          (buffer-string))
                        "\n" t))))
         (should (= after-lines (1+ before-lines)))
         (should (equal '("m1")
                        (mapcar #'che-message-id
                                (che-session-messages loaded))))
         (should (= 1 (length (che-session-summaries loaded)))))))))

(ert-deftest che-session-jsonl-chunked-load-preserves-unicode-and-state ()
  "Byte boundaries cannot split decoded text or replace restoration checks."
  (che-test-with-temp-dir
   (let* ((che-session-directory temp-dir)
          (che-session--read-chunk-bytes 13)
          (session (che-session-create "分块恢复" 'kimi)))
     (che-session-add-message session
      (make-che-message :id "utf8" :role :user :content "完整的中文🙂内容"
                        :timestamp (current-time)))
     (setf (che-session-name session) "最新状态")
     (che-session-save-state session)
     (let ((loaded (che-session--load-jsonl (che-session-history-file session))))
       (should (equal (che-session-name loaded) "最新状态"))
       (should (equal (che-message-content (car (che-session-messages loaded)))
                      "完整的中文🙂内容"))))))

(ert-deftest che-session-jsonl-chunked-reader-refuses-record-overflow-and-drift ()
  "A bounded scan must not silently accept overflow or a changing source."
  (che-test-with-temp-dir
   (let ((file (expand-file-name "scan.jsonl" temp-dir))
         (che-session--read-chunk-bytes 3)
         (che-session--read-record-max-bytes 8))
     (with-temp-file file (insert "123456789\n"))
     (should-error (che-session--map-jsonl-lines file #'ignore))
     (with-temp-file file (insert "one\n"))
     (should-error
      (che-session--map-jsonl-lines
       file (lambda (_) (write-region "two\n" nil file 'append 'silent)))))))

(ert-deftest che-session-jsonl-tolerates-corrupt-lines ()
  "Test JSONL loading skips unreadable lines."
  (che-test-with-temp-dir
   (let* ((che-session-directory temp-dir)
          (session (che-session-create "Corrupt Session" 'kimi)))
     (che-session-add-message
      session
      (make-che-message :id "m1" :role :user
                         :content "one" :timestamp (current-time)))
     (let ((file (expand-file-name
                  (format "%s.jsonl" (che-session-id session))
                  temp-dir)))
       (write-region "{not json\n" nil file 'append 'silent)
       (let ((loaded (che-session-load (che-session-id session))))
         (should loaded)
         (should (= (length (che-session-messages loaded)) 1)))))))

(ert-deftest che-session-jsonl-append-recovers-after-partial-tail ()
  "Test append isolates a partial trailing line instead of merging records."
  (che-test-with-temp-dir
   (let* ((che-session-directory temp-dir)
          (session (che-session-create "Partial Append" 'kimi)))
     (che-session-add-message
      session
      (make-che-message :id "m1" :role :user
                         :content "one" :timestamp (current-time)))
     (let ((file (expand-file-name
                  (format "%s.jsonl" (che-session-id session))
                  temp-dir)))
       (write-region "{\"type\":\"message\"" nil file 'append 'silent)
       (che-session-add-message
        session
        (make-che-message :id "m2" :role :assistant
                           :content "two" :timestamp (current-time)))
       (let ((loaded (che-session-load (che-session-id session))))
         (should loaded)
         (should (equal (mapcar #'che-message-id
                                (che-session-messages loaded))
                        '("m1" "m2"))))))))

(ert-deftest che-session-load-detects-interrupted-tool-pairs ()
  "Test loading marks missing tool results without inventing success."
  (che-test-with-temp-dir
   (let* ((che-session-directory temp-dir)
          (session (che-session-create "Interrupted" 'kimi)))
     (che-session-add-message
      session
      (make-che-message
       :id "a1"
       :role :assistant
       :content ""
       :tool-calls '((:id "call-1" :name "demo" :arguments nil))))
     (let* ((loaded (che-session-load (che-session-id session)))
            (recovery (che-session-recovery-state loaded)))
       (should (eq (plist-get recovery :type) 'interrupted-tool-run))
       (should (equal (plist-get recovery :missing-tool-call-ids)
                      '("call-1")))))))

(ert-deftest che-session-recovery-marks-interrupted-tools-failed ()
  "Test recovery records failure without inventing successful output."
  (che-test-with-temp-dir
   (let* ((che-session-directory temp-dir)
          (session (che-session-create "Recover" 'kimi)))
     (che-session-add-message
      session
      (make-che-message
       :id "a1"
       :role :assistant
       :content ""
       :tool-calls '((:id "call-1" :name "demo" :arguments nil))))
     (setf (che-session-recovery-state session)
           (che-session-detect-interrupted-run session))
     (che-session-recover-interrupted-run session 'mark-failed)
     (let ((result (car (last (che-session-messages session)))))
       (should (eq (che-message-role result) :tool))
       (should (equal (plist-get (che-message-metadata result)
                                 :tool-call-id)
                      "call-1"))
       (should (eq (plist-get (che-message-metadata result) :status)
                   'failed))
       (should-not (che-session-detect-interrupted-run session))))))

(ert-deftest che-session-branching-preserves-original-history ()
  "Test branches copy a prefix without truncating the source session."
  (che-test-with-temp-dir
   (let* ((che-session-directory temp-dir)
          (session (che-session-create "Root" 'kimi))
          (user (make-che-message :id "u1" :role :user :content "ask"))
          (assistant
           (make-che-message :id "a1" :role :assistant :content "answer")))
     (che-session-add-message session user)
     (che-session-add-message session assistant)
     (let ((branch
            (che-session-create-branch-before-message
             session "a1" nil '((reason . "regenerate")))))
       (should (equal (mapcar #'che-message-id
                              (che-session-messages session))
                      '("u1" "a1")))
       (should (equal (mapcar #'che-message-id
                              (che-session-messages branch))
                      '("u1")))
       (should (equal (che-session-parent-session-id branch)
                      (che-session-id session)))
       (should (member (che-session-id branch)
                       (che-message-branch-ids user)))
       (should (che-session-load (che-session-id branch)))))))

(ert-deftest che-session-branch-carries-forward-what-the-session-knew ()
  "A branch keeps the parent's metadata, not only its own entries.

A branch continues a session, so the working directory and every other
recorded property continue with it. Replacing the alist wholesale is
invisible until a shell command runs in the wrong place after a
regenerate."
  (che-test-with-temp-dir
   (let* ((che-session-directory temp-dir)
          (session (che-session-create "Root" 'kimi)))
     (che-session-set-working-directory session temp-dir)
     (che-session-metadata-set session 'code-enabled t)
     (che-session-add-message
      session (make-che-message :id "u1" :role :user :content "ask"))
     (che-session-add-message
      session (make-che-message :id "a1" :role :assistant :content "answer"))
     (let ((branch (che-session-create-branch-before-message
                    session "a1" nil '((reason . "regenerate")))))
       (should (equal (che-session-working-directory branch)
                      (che-session-working-directory session)))
       (should (eq (che-session-metadata-get branch 'code-enabled) t))
       ;; The branch's own entries still take effect.
       (should (equal (che-session-metadata-get branch 'reason)
                      "regenerate"))))))

(ert-deftest che-session-branch-metadata-does-not-mutate-the-parent ()
  "Merging for a branch leaves the source session alone.

Sharing structure would let a branch's entry appear in the session it
came from, which is worse than losing it."
  (che-test-with-temp-dir
   (let* ((che-session-directory temp-dir)
          (session (che-session-create "Root" 'kimi)))
     (che-session-set-working-directory session temp-dir)
     (che-session-add-message
      session (make-che-message :id "u1" :role :user :content "ask"))
     (che-session-add-message
      session (make-che-message :id "a1" :role :assistant :content "answer"))
     (che-session-create-branch-before-message
      session "a1" nil '((reason . "regenerate")))
     (should-not (che-session-metadata-get session 'reason)))))

(ert-deftest che-session-metadata-merge-overrides-by-key ()
  "An override replaces the parent value for the same key."
  (let ((session (make-che-session
                  :id "m" :metadata '((working-directory . "/old/")
                                      (keep . "kept")))))
    (let ((merged (che-session-metadata-merge
                   session '((working-directory . "/new/")))))
      (should (equal (cdr (assq 'working-directory merged)) "/new/"))
      (should (equal (cdr (assq 'keep merged)) "kept")))))

(ert-deftest che-session-tool-pair-safe-cut-index-refuses-open-pair ()
  "Test compaction cut points do not split assistant/tool pairs."
  (let ((session (make-che-session :id "safe-cut")))
    (che-session-add-message
     session
     (make-che-message :id "u1" :role :user :content "hello"))
    (che-session-add-message
     session
     (make-che-message
      :id "a1"
      :role :assistant
      :content ""
      :tool-calls '((:id "call-1" :name "demo" :arguments nil))))
    (should (= (che-session-tool-pair-safe-cut-index session 1) 0))
    (che-session-add-message
     session
     (make-che-message
      :id "t1"
      :role :tool
      :content "done"
      :metadata '(:tool-call-id "call-1")))
    (should (= (che-session-tool-pair-safe-cut-index session 2) 2))))

(ert-deftest che-session-tree-flatten-orders-children-under-parent ()
  "Test session tree flattening uses parent session metadata."
  (let* ((parent (make-che-session
                  :id "parent"
                  :name "Parent"
                  :created-at (current-time)
                  :updated-at (current-time)
                  :model-id 'kimi))
         (child (make-che-session
                 :id "child"
                 :name "Child"
                 :created-at (current-time)
                 :updated-at (current-time)
                 :model-id 'kimi
                 :parent-session-id "parent"))
         (nodes (che-session-tree-flatten (list child parent))))
    (should (equal (mapcar (lambda (node)
                             (che-session-id
                              (che-session-tree-node-session node)))
                           nodes)
                   '("parent" "child")))
    (should (= (che-session-tree-node-depth (cadr nodes)) 1))))

(ert-deftest che-session-metadata-survives-a-reload ()
  "Metadata written through the API reads back after loading the session.
A keyword key must keep working, because a JSON round trip turns it into
a plain symbol."
  (che-test-with-temp-dir
   (let* ((che-session-directory temp-dir)
          (che-session-auto-save nil)
          (session (che-session-create "Metadata Session" 'kimi)))
     (che-session-metadata-set session :working-directory "/tmp/")
     (che-session-metadata-set session 'other "kept")
     (che-session-save session)
     (let ((loaded (che-session-load (che-session-id session))))
       (should (equal "/tmp/" (che-session-metadata-get loaded :working-directory)))
       (should (equal "/tmp/" (che-session-metadata-get loaded 'working-directory)))
       (should (equal "kept" (che-session-metadata-get loaded 'other)))))))

(ert-deftest che-session-metadata-set-overwrites-one-key ()
  "Writing a key twice replaces its value and leaves the others alone."
  (let ((session (make-che-session :id "x" :name "x")))
    (che-session-metadata-set session 'a 1)
    (che-session-metadata-set session 'b 2)
    (che-session-metadata-set session 'a 3)
    (should (equal 3 (che-session-metadata-get session 'a)))
    (should (equal 2 (che-session-metadata-get session 'b)))))

(ert-deftest che-session-metadata-remove-deletes-only-one-key ()
  "Removing transient state preserves every unrelated metadata entry."
  (let ((session (make-che-session :id "x" :name "x")))
    (che-session-metadata-set session 'remove-me "old")
    (che-session-metadata-set session 'keep-me "current")
    (should (equal "old"
                   (che-session-metadata-remove session :remove-me)))
    (should-not (assq 'remove-me (che-session-metadata session)))
    (should (equal "current"
                   (che-session-metadata-get session 'keep-me)))
    (should-not (che-session-metadata-remove session 'missing))))

(ert-deftest che-session-working-directory-round-trips ()
  "A recorded working directory is normalized and survives reopening."
  (che-test-with-temp-dir
   (let* ((che-session-directory temp-dir)
          (che-session-auto-save t)
          (session (che-session-create "Cwd Session" 'kimi))
          (stored (che-session-set-working-directory session temp-dir)))
     (should (string-suffix-p "/" stored))
     (let ((loaded (che-session-load (che-session-id session))))
       (should (equal (file-name-as-directory (file-truename temp-dir))
                      (file-truename (che-session-working-directory loaded))))))))

(ert-deftest che-session-working-directory-ignores-a-missing-path ()
  "A directory that no longer exists reads as nil instead of misdirecting."
  (let ((session (make-che-session :id "x" :name "x")))
    (che-session-metadata-set session 'working-directory "/nonexistent-che-el-dir/")
    (should-not (che-session-working-directory session))))

(ert-deftest che-session-can-name-its-own-history-file ()
  "A session had no way to say where its history lives.

Callers had to know the naming scheme and rebuild the path themselves,
which is knowledge that belongs here."
  (che-test-with-temp-dir
   (let* ((che-session-directory temp-dir)
          (session (che-session-create "history" 'kimi))
          (path (che-session-history-file session)))
     (should (file-name-absolute-p path))
     (should (string-suffix-p ".jsonl" path))
     (should (string-match-p (regexp-quote (che-session-id session)) path))
     (che-session-save session)
     (should (file-exists-p path)))))

(ert-deftest che-session-history-file-follows-a-moved-directory ()
  "Derived, not stored: a stale absolute path is worse than none."
  (let ((session (make-che-session :id "abc" :name "abc")))
    (let ((che-session-directory "/one/"))
      (should (equal (che-session-history-file session) "/one/abc.jsonl")))
    (let ((che-session-directory "/two/"))
      (should (equal (che-session-history-file session) "/two/abc.jsonl")))))

;; ------------------------------------------------------------------
;; The model a session runs on
;; ------------------------------------------------------------------

(ert-deftest che-session-a-new-session-pins-no-model ()
  "nil means \"the provider's default at request time\", which is what
almost every session wants.  Writing the default in would freeze one
snapshot of a setting the configuration may change."
  (che-test-with-temp-dir
   (let* ((che-session-directory temp-dir)
          (session (che-test-silently (che-session-create "T" 'kimi-code))))
     (should (null (che-session-model-name session))))))

(ert-deftest che-session-a-pinned-model-survives-a-round-trip ()
  (che-test-with-temp-dir
   (let* ((che-session-directory temp-dir)
          (session (che-test-silently
                    (che-session-create "T" 'kimi-code "k3-256k"))))
     (che-session-save session)
     (let ((loaded (che-session-load (che-session-id session))))
       (should (equal "k3-256k" (che-session-model-name loaded)))))))

(ert-deftest che-session-an-unpinned-model-reads-back-unpinned ()
  "JSON null must not come back as a model called \"null\"."
  (che-test-with-temp-dir
   (let* ((che-session-directory temp-dir)
          (session (che-test-silently (che-session-create "T" 'kimi-code))))
     (che-session-save session)
     (let ((loaded (che-session-load (che-session-id session))))
       (should (null (che-session-model-name loaded)))))))

(ert-deftest che-session-a-provider-changed-mid-session-is-persisted ()
  "Which provider a session runs on is state, not identity.

It lived only in the header, and the append path does not rewrite the
header, so a switch made mid-session could be saved and lost."
  (che-test-with-temp-dir
   (let* ((che-session-directory temp-dir)
          (session (che-test-silently (che-session-create "T" 'kimi-code))))
     (che-session-save session)
     (setf (che-session-model-id session) 'deepseek)
     (setf (che-session-model-name session) "deepseek-v4-pro")
     (che-session-add-message session
                               (make-che-message :id "m1" :role :user
                                                  :content "hi"))
     (let ((loaded (che-session-load (che-session-id session))))
       (should (eq 'deepseek (che-session-model-id loaded)))
       (should (equal "deepseek-v4-pro" (che-session-model-name loaded)))))))

(ert-deftest che-session-a-branch-inherits-the-model-it-branched-from ()
  "A branch continues a conversation; a different model is a different one."
  (che-test-with-temp-dir
   (let* ((che-session-directory temp-dir)
          (session (che-test-silently
                    (che-session-create "T" 'kimi-code "k3"))))
     (che-session-add-message session
                               (make-che-message :id "m1" :role :user
                                                  :content "hi"))
     (let ((branch (che-test-silently
                    (che-session-create-branch session "m1"))))
       (should (eq 'kimi-code (che-session-model-id branch)))
       (should (equal "k3" (che-session-model-name branch)))))))

(ert-deftest che-session-root-is-never-inferred-from-other-directories ()
  "A Session without an explicit root has no stable root identity."
  (che-test-with-temp-dir
   (let* ((che-session-directory temp-dir)
          (session (che-test-silently (che-session-create "T" 'kimi-code)))
          (work (expand-file-name "work" temp-dir)))
     (make-directory work t)
     (che-session-set-working-directory session work)
     (che-session-metadata-set session 'code-enabled t)
     (che-session-metadata-set session 'project-root work)
     (should-not (che-session-root-directory session)))))

(ert-deftest che-session-root-does-not-follow-the-working-directory ()
  "A recorded root stays put when the working directory moves."
  (che-test-with-temp-dir
   (let* ((che-session-directory temp-dir)
          (che-session-auto-save t)
          (session (che-test-silently (che-session-create "T" 'kimi-code)))
          (root (expand-file-name "root" temp-dir))
          (elsewhere (expand-file-name "elsewhere" temp-dir)))
     (make-directory root t)
     (make-directory elsewhere t)
     (che-session-set-root-directory session root)
     (che-session-set-working-directory session elsewhere)
     (should (string= (file-name-as-directory root)
                      (che-session-root-directory session)))
     (should (string= (file-name-as-directory elsewhere)
                      (che-session-working-directory session)))
     (let ((loaded (che-session-load (che-session-id session))))
       (should (string= (file-name-as-directory root)
                        (che-session-root-directory loaded)))))))

(ert-deftest che-session-list-reports-what-it-refused ()
  "A session file this version refuses is named, not silently dropped.

Refusing an older format is the clean-break rule.  What this pins is that the
refusal cannot look like an empty history, which is what it looked like while
the loader threw its reason away."
  (che-test-with-temp-dir
   (let* ((che-session-directory (expand-file-name "sessions/" temp-dir))
          (che-session-auto-save t)
          (good (che-session-create "Good" 'kimi)))
     (make-directory che-session-directory t)
     (with-temp-file (expand-file-name "old-format.jsonl" che-session-directory)
       (insert (json-encode
                '((type . "header") (version . 1) (id . "old-format")
                  (name . "Old") (createdAt . "2026-01-01T00:00:00")
                  (modelId . "kimi")))
               "\n"))
     (let ((sessions (che-session-list)))
       ;; The readable session still loads; the other one is accounted for.
       (should (= 1 (length sessions)))
       (should (equal (che-session-id (car sessions)) (che-session-id good)))
       (let ((report (che-session-unreadable-report)))
         (should report)
         (should (string-match-p "1 session file could not be read" report))
         (should (string-match-p "old-format" report))
         ;; And it says why, in the loader's own words.
         (should (string-match-p "version" report))
         (should (string-match-p (file-name-as-directory
                                  (directory-file-name che-session-directory))
                                 report)))))))

(ert-deftest che-session-list-ignores-a-writer-temp-artifact ()
  "A dotfile in the session directory is not a session.

An interrupted save leaves `.session-XXXXXX.jsonl' behind.  Counting it as a
session reported the store as damaged: the reader showed a file it could not
read, for a file that was never a conversation."
  (che-test-with-temp-dir
   (let* ((che-session-directory (expand-file-name "sessions/" temp-dir))
          (che-session-auto-save t)
          (good (che-session-create "Kept" 'kimi)))
     (make-directory che-session-directory t)
     (with-temp-file (expand-file-name ".session-abc123.jsonl" che-session-directory)
       (insert ""))
     (let ((sessions (che-session-list)))
       (should (= 1 (length sessions)))
       (should (equal (che-session-id (car sessions)) (che-session-id good)))
       (should-not (che-session-unreadable-report))))))

(ert-deftest che-session-load-error-names-the-reason ()
  "The load path can still answer why one session is unreadable."
  (che-test-with-temp-dir
   (let ((che-session-directory (expand-file-name "sessions/" temp-dir)))
     (make-directory che-session-directory t)
     (with-temp-file (expand-file-name "broken.jsonl" che-session-directory)
       (insert "{not json"))
     (should-not (che-session-load "broken"))
     (should (string-match-p "." (che-session-load-error "broken")))
     ;; An id with no file at all says that, rather than nothing at all.
     (should (equal "the session file is missing"
                    (che-session-load-error "no-such-session"))))))

(ert-deftest che-session-native-journal-parser-preserves-json-values ()
  "A journal reload preserves Unicode and JSON values without the Lisp reader."
  (che-test-with-temp-dir
   (let* ((che-session-directory temp-dir)
          (session (che-session-create "Native parser" 'deepseek)))
     (che-session-metadata-set
      session 'parser-probe '((label . "\u8fdb\u5ea6")
                             (flag . :json-false) (empty . nil) (items . [1 2 3])))
     (che-session-save session)
     (cl-letf (((symbol-function 'json-read-from-string)
                (lambda (&rest _) (error "Lisp JSON reader entered journal load"))))
       (let ((loaded (che-session--load-jsonl (che-session-history-file session))))
         (should (equal (che-session-metadata-get loaded 'parser-probe)
                        (che-session-metadata-get session 'parser-probe))))))))

(provide 'test-che-session)
;;; test-che-session.el ends here
