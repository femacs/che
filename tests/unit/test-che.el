;;; test-che.el --- Tests for main che entry point -*- lexical-binding: t -*-

;; Copyright (C) 2026 che contributors

;; Author: che contributors
;; Keywords: tests

;; This file is not part of GNU Emacs.

;;; Commentary:

;; Unit tests for che main entry point and configuration.

;;; Code:

(require 'ert)
(require 'cl-lib)
(require 'test-helper)
(require 'che)

;; ------------------------------------------------------------------
;; Feature Loading
;; ------------------------------------------------------------------

(ert-deftest che-feature-is-loaded ()
  "Test that the current che feature is properly loaded."
  (should (featurep 'che)))

;; ------------------------------------------------------------------
;; Configuration Variables
;; ------------------------------------------------------------------

(ert-deftest che-default-model-is-set ()
  "Test that che-default-model has a default value."
  (should che-default-model)
  (should (symbolp che-default-model))
  (should (eq che-default-model 'kimi-code)))

(ert-deftest che-session-list-page-size-defaults-to-five ()
  "Session pickers start with a small, configurable recent page."
  (should (= (default-value 'che-session-list-page-size) 5)))

(ert-deftest che-load-config-files-loads-supported-locations-in-order ()
  "Test config files load from all supported locations in override order."
  (che-test-with-temp-dir
   (let* ((home-dir temp-dir)
          (root-dir (expand-file-name "repo" temp-dir))
          (che-dir (expand-file-name ".che" home-dir))
          (process-environment (cons (format "HOME=%s" home-dir)
                                     process-environment))
          loaded-files)
     (make-directory root-dir t)
     (make-directory che-dir t)
     (with-temp-file (expand-file-name ".che.el" home-dir)
       (insert "(setq che-test-config-order '(global-root))\n"
               "(setq che-test-config-value 'home)\n"))
     (with-temp-file (expand-file-name "config.el" che-dir)
       (insert "(setq che-test-config-order (append che-test-config-order '(che-dir)))\n"
               "(setq che-test-config-value 'che-dir)\n"))
     (with-temp-file (expand-file-name "che-config.local.el" root-dir)
       (insert "(setq che-test-config-order (append che-test-config-order '(project-local)))\n"
               "(setq che-test-config-value 'project)\n"))
     (setq che-test-config-order nil)
     (setq che-test-config-value nil)
     (unwind-protect
         (progn
           (setq loaded-files (che-load-config-files root-dir))
           (should (equal (mapcar #'file-name-nondirectory loaded-files)
                          '(".che.el" "config.el" "che-config.local.el")))
           (should (equal che-test-config-order
                          '(global-root che-dir project-local)))
           (should (eq che-test-config-value 'project)))
       (makunbound 'che-test-config-order)
       (makunbound 'che-test-config-value)))))

(ert-deftest che-registers-custom-gateway-models-after-loading-configuration ()
  "custom-gateway provider registration consumes the loaded model configuration."
  (with-temp-buffer
    (insert-file-contents
     (expand-file-name "che.el" default-directory))
    (goto-char (point-min))
    (let ((config-position
           (search-forward "(che-load-config-files che-root-directory)"))
          (registration-position
           (search-forward "(che-llm-custom-gateway-register-providers)")))
      (should (< config-position registration-position)))))

(ert-deftest che-session-directory-configurable ()
  "Test that session directory can be configured."
  (che-test-with-temp-dir
   (let ((che-session-directory temp-dir))
     (should (string= che-session-directory temp-dir))
     (che-session--ensure-directory)
     (should (file-directory-p temp-dir)))))

;; ------------------------------------------------------------------
;; Main Commands
;; ------------------------------------------------------------------

(ert-deftest che-command-is-bound ()
  "Test that M-x che is bound."
  (should (fboundp 'che))
  (should (commandp 'che)))

(ert-deftest che-new-session-command-is-bound ()
  "Test that che-new-session is bound."
  (should (fboundp 'che-new-session))
  (should (commandp 'che-new-session)))

(ert-deftest che-list-sessions-command-is-bound ()
  "Test that che-list-sessions is bound."
  (should (fboundp 'che-list-sessions))
  (should (commandp 'che-list-sessions)))

(ert-deftest che-session-picker-reveals-older-sessions-in-pages ()
  "Choosing the more candidate expands the picker without losing recency order."
  (let* ((che-session-list-page-size 2)
         (sessions
          (mapcar (lambda (number)
                    (make-che-session
                     :id (format "session-%d" number)
                     :name (format "Session %d" number)
                     :model-id 'kimi))
                  '(1 2 3 4 5)))
         collections
         (answers (list che--more-sessions-label "Session 3"))
         opened)
    (cl-letf (((symbol-function 'completing-read)
               (lambda (_prompt collection &rest _)
                 (push (copy-sequence collection) collections)
                 (pop answers)))
              ((symbol-function 'che--open-session)
               (lambda (session) (setq opened session))))
      (che--select-or-create-session sessions))
    (setq collections (nreverse collections))
    (should (equal (car collections)
                   '("New session..." "Session 1" "Session 2"
                     "More sessions...")))
    (should (equal (cadr collections)
                   '("New session..." "Session 1" "Session 2" "Session 3"
                     "Session 4" "More sessions...")))
    (should (equal (che-session-id opened) "session-3"))))

(ert-deftest che-session-picker-new-action-enters-directory-first-creation ()
  "The picker has one explicit creation action, not an implicit name field."
  (let ((sessions (list (make-che-session
                         :id "existing" :name "Existing" :model-id 'kimi)))
        created)
    (cl-letf (((symbol-function 'completing-read)
               (lambda (&rest _) che--new-session-label))
              ((symbol-function 'che-new-session)
               (lambda (&rest args) (setq created args))))
      (che--select-or-create-session sessions))
    (should (equal created nil))))

(ert-deftest che-session-list-buffer-reveals-more-with-a-button ()
  "The list buffer renders one recent page and expands on demand."
  (let* ((che-session-list-page-size 2)
         (now (current-time))
         (sessions
          (mapcar (lambda (number)
                    (make-che-session
                     :id (format "session-%d" number)
                     :name (format "Session %d" number)
                     :model-id 'kimi
                     :updated-at now))
                  '(1 2 3 4 5))))
    (unwind-protect
        (cl-letf (((symbol-function 'che-session-list)
                   (lambda () sessions))
                  ((symbol-function 'pop-to-buffer) #'ignore))
          (che-list-sessions)
          (with-current-buffer "*Chat Sessions*"
            (should (string-match-p "Showing 2 of 5" (buffer-string)))
            (should (string-match-p "Session 2" (buffer-string)))
            (should-not (string-match-p "Session 3" (buffer-string)))
            (goto-char (point-min))
            (search-forward che--more-sessions-label)
            (button-activate (button-at (1- (point))))
            (should (string-match-p "Showing 4 of 5" (buffer-string)))
            (should (string-match-p "Session 4" (buffer-string)))
            (should-not (string-match-p "Session 5" (buffer-string)))))
      (when (get-buffer "*Chat Sessions*")
        (kill-buffer "*Chat Sessions*")))))

(ert-deftest che-show-help-command-is-bound ()
  (should (commandp 'che-show-help))
  (should (eq (lookup-key che-mode-map (kbd "C-c C-h")) 'che-show-help)))

(ert-deftest che-set-model-command-is-bound ()
  (should (commandp 'che-set-model))
  (should (eq (lookup-key che-mode-map (kbd "C-c C-m")) 'che-set-model)))

(ert-deftest che-plan-mode-key-enters-through-the-public-ui-command ()
  (should (commandp 'che-ui-enter-plan-mode))
  (should (eq (lookup-key che-mode-map (kbd "C-c C-z"))
              'che-ui-enter-plan-mode)))

(ert-deftest che-cancel-has-the-conventional-che-buffer-key ()
  "A running response can be stopped without first consulting help."
  (should (eq (lookup-key che-mode-map (kbd "C-g"))
              'che-ui-cancel-response))
  (should (eq (lookup-key che-mode-map (kbd "C-c C-c"))
              'che-ui-cancel-response)))

(defconst che-test--help-key-regexp
  "\\bC-c \\(?:C-SPC\\|C-[a-zA-Z]\\|[a-zA-Z]\\)\\(?:\\s-\\|$\\)"
  "Matches a whole prefixed key sequence, not a prefix of one.

`C-c C-SPC' has to be tried before `C-c C-[a-zA-Z]', or the alternation
settles for `C-c C' and reports a key nobody wrote.")

(defconst che-test--help-standalone-key
  (concat "\\(?:[CMSsH]-\\)*"
          "\\(?:RET\\|TAB\\|SPC\\|DEL\\|ESC\\|<[a-z-]+>\\|[a-zA-Z]\\)")
  "Matches one unprefixed key such as `RET', `C-g' or `M-p'.")

(defconst che-test--help-standalone-key-regexp
  (concat "^ +\\(" che-test--help-standalone-key
          "\\(?: */ *" che-test--help-standalone-key "\\)*"
          "\\)\\s-+- ")
  "Matches the unprefixed keys at the head of a help line.

The help documents `RET', `C-g' and `C-a' this way, and a regexp that
only understood `C-c ...' left every one of them unchecked -- which is
how `C-a' came to be bound without a line naming it.

A line may name a pair, as `M-p / M-n' does.  The prefixed regexp above
reads both halves because it is not anchored; this one is, so it has to
allow the pair explicitly or it sees only the first key and reports the
second as undocumented when the help documents it perfectly well.")

(defun che-test--help-keys ()
  "Return the key sequences `che-commands-help' names, normalized."
  (let (keys)
    (with-temp-buffer
      (insert che-commands-help)
      (goto-char (point-min))
      (while (re-search-forward che-test--help-key-regexp nil t)
        (push (key-description (kbd (string-trim (match-string 0)))) keys)
        ;; The trailing whitespace may open the next key on a line of
        ;; two, as in "C-c C-n / C-c C-l".
        (goto-char (match-end 0))
        (skip-chars-backward " \t"))
      (goto-char (point-min))
      (while (re-search-forward che-test--help-standalone-key-regexp nil t)
        (dolist (key (split-string (match-string 1) "/" t "[ \t]+"))
          (push (key-description (kbd key)) keys))))
    (delete-dups keys)))

(defun che-test--bound-keys ()
  "Return the key sequences bound in `che-mode-map', normalized."
  (let (keys)
    (map-keymap
     (lambda (event definition)
       (cond
        ((keymapp definition)
         (map-keymap
          (lambda (inner _def)
            (push (key-description (vector event inner)) keys))
          definition))
        (definition
         (push (key-description (vector event)) keys))))
     che-mode-map)
    keys))

(ert-deftest che-every-key-the-help-advertises-is-bound ()
  "A key named in the help has to do something when pressed.

Two surfaces each documented `C-c C-a' for a different command; when they
became one keymap, one of the two would have lost silently."
  (let ((documented (che-test--help-keys))
        (missing nil))
    ;; A regexp that matched nothing would satisfy the loop below without
    ;; checking anything, so pin the extraction to keys known to be
    ;; documented, one of them the awkward shape that reads as a prefix.
    (should (member (key-description (kbd "C-c C-h")) documented))
    (should (member (key-description (kbd "C-c C-SPC")) documented))
    (should (member (key-description (kbd "C-c C-a")) documented))
    (should (> (length documented) 10))
    (dolist (key documented)
      (unless (commandp (lookup-key che-mode-map (kbd key)))
        (push key missing)))
    (should-not missing)))

(defun che-test--documented-commands (documented)
  "Return the commands reachable from the DOCUMENTED key sequences."
  (delq nil (mapcar (lambda (key) (lookup-key che-mode-map (kbd key)))
                    documented)))

(ert-deftest che-every-bound-key-appears-in-the-help ()
  "A key that only the keymap knows about is a key nobody finds."
  (let* ((documented (che-test--help-keys))
         (documented-commands (che-test--documented-commands documented))
         (undocumented nil))
    (dolist (key (che-test--bound-keys))
      ;; Sending, newline and cancel are part of using the buffer rather
      ;; than commands to look up, and the help covers them in prose.
      (unless (or (member key '("RET" "<return>"))
                  (string-match-p "mouse\\|remap\\|menu" key)
                  (member key documented)
                  ;; A second key for a documented command is findable:
                  ;; `<home>' beside `C-a' needs no line of its own.
                  (memq (lookup-key che-mode-map (kbd key))
                        documented-commands))
        (push key undocumented)))
    (should-not undocumented)))

(defconst che-test--unimplemented-slash-commands
  '()
  "Slash names the help promises that no handler answers.

Empty, and meant to stay that way.  It once held a family of documented
slash names that no handler answered, which is how a help text came to
promise commands that did nothing.  A documented command that does nothing
is a bug report waiting to happen, so either implement it or take it out
of `che-commands-help' rather than adding it here.")

(defun che-test--help-slash-names ()
  "Return the slash command names `che-commands-help' promises."
  (let (names)
    (with-temp-buffer
      (insert che-commands-help)
      (goto-char (point-min))
      ;; Only at the start of a help line, so prose mentioning a path
      ;; does not read as a command.
      (while (re-search-forward "^ +/\\([a-z?!-]+\\)" nil t)
        (push (match-string 1) names)))
    (delete-dups names)))

(ert-deftest che-every-slash-command-the-help-promises-is-answered ()
  "A slash command in the help has to reach a handler.

The keymap already has this guarantee; slash commands did not, and the
list of names that answer nothing was buried in a planning note rather
than anywhere a reader would look."
  (let ((promised (che-test--help-slash-names))
        (unanswered nil))
    ;; A regexp that stopped matching would pass the loop vacuously.
    (should (member "cmd" promised))
    (should (member "auto" promised))
    (should (> (length promised) 8))
    (dolist (name promised)
      (unless (or (che-ui--command-handler name)
                  (member name che-test--unimplemented-slash-commands))
        (push name unanswered)))
    (should-not unanswered)))

(ert-deftest che-the-unimplemented-list-does-not-cover-live-commands ()
  "A name that now works must leave the list, or the list hides a promise."
  (dolist (name che-test--unimplemented-slash-commands)
    (should-not (che-ui--command-handler name))))

(defun che-test--help-mentions-command-p (name)
  "Return non-nil when the help mentions slash command NAME.

Anywhere, not only opening a line: an alias is best documented on the
line of the command it aliases, and pushing each one onto a line of its
own would pad the help to make a test happy."
  (string-match-p (concat "/" (regexp-quote name) "\\(\\b\\|[^a-z-]\\|\\'\\)")
                  che-commands-help))

(ert-deftest che-every-live-slash-command-appears-in-the-help ()
  "A command that works and is not documented is a command nobody uses.

This is the direction the slash tests were missing.  The keymap has had
both for a while; slashes only checked that documented names worked, so
`/ask', `/question', `/?' and `/!' all ran and none of them were written
down anywhere -- which is part of how the first two survived long enough
to become confusing.  A one-way consistency test is a blind spot with a
passing badge on it."
  (let (undocumented)
    (dolist (entry che-ui--command-table)
      (let ((name (plist-get entry :name)))
        (unless (che-test--help-mentions-command-p name)
          (push name undocumented))))
    (should-not undocumented)))

(ert-deftest che-the-help-names-both-ways-of-asking ()
  "The difference between them is the thing a reader most needs told."
  (should (string-match-p "/send" che-commands-help))
  (should (string-match-p "/quick" che-commands-help))
  ;; And says what separates them, not just that both exist.
  (should (string-match-p "recorded\\|written down" che-commands-help)))

(ert-deftest che-accepting-an-edit-and-approving-tools-are-different-keys ()
  "The one collision the merge had to resolve, held in place."
  (let ((accept (lookup-key che-mode-map (kbd "C-c C-a")))
        (approve (lookup-key che-mode-map (kbd "C-c C-t"))))
    (should (commandp accept))
    (should (commandp approve))
    (should-not (eq accept approve))))

(ert-deftest che-code-capabilities-are-reachable-from-the-che-keymap ()
  "Code capability has no keymap of its own to fall back on."
  (dolist (command '(che-code-accept-last-edit
                     che-code-reject-last-edit
                     che-code-focus-file
                     che-code-refresh-context))
    (should (commandp command))
    (should (where-is-internal command che-mode-map))))

(ert-deftest che-reading-commands-are-bound ()
  (should (commandp 'che-quote-region))
  (should (commandp 'che-ask-region))
  (should (commandp 'che-quote-defun))
  (should (commandp 'che-ask-defun))
  (should (commandp 'che-quote-near-point))
  (should (commandp 'che-ask-near-point))
  (should (commandp 'che-quote-current-file))
  (should (commandp 'che-ask-current-file)))

(ert-deftest che-show-help-renders-reading-workflow-section ()
  (che-show-help)
  (with-current-buffer "*Chat Help*"
    (should (string-match-p "Reading Workflow:" (buffer-string)))
    (should (string-match-p "che-quote-region" (buffer-string)))
    (should (string-match-p "che-ask-current-file" (buffer-string)))))

(ert-deftest che-show-help-enables-view-mode ()
  (che-show-help)
  (with-current-buffer "*Chat Help*"
    (should view-mode)))

(ert-deftest che-buffer-name-uses-session-name ()
  (let ((session (make-che-session :name "Demo Session")))
    (should (string= (che--buffer-name session) "*chat:Demo Session*"))))

(ert-deftest che-buffer-name-derives-anonymous-session-label-from-id ()
  (let ((session (make-che-session :id "session-12345678" :name nil)))
    (should (string= (che--buffer-name session)
                     "*chat:Untitled 12345678*"))))

(ert-deftest che-public-session-controls-are-commands ()
  "The public Lisp entrypoints are also reachable through M-x."
  (dolist (command '(che-open-session che-send che-cmd
                     che-switch-session-root che-switch-session-workdir
                     che-add-session-target che-switch-session-target))
    (should (commandp command))))

(ert-deftest che-public-directory-and-target-controls-preserve-ownership ()
  "Root, cwd and active target change independently through public APIs."
  (che-test-with-temp-dir
   (let* ((che-session-directory (expand-file-name "sessions/" temp-dir))
          (root (expand-file-name "root" temp-dir))
          (work (expand-file-name "work" temp-dir))
          (target-root (expand-file-name "target" temp-dir))
          (session (che-session-create "Public topology" 'kimi))
          buffer)
     (dolist (directory (list root work target-root))
       (make-directory directory t))
     (with-temp-file (expand-file-name "Cargo.toml" target-root)
       (insert "[package]"))
     (unwind-protect
         (progn
           (che-switch-session-root root session)
           (che-switch-session-workdir work session)
           (let ((target (che-add-session-target target-root session)))
             (che-switch-session-target (che-work-target-id target) session)
             (should (equal (file-name-as-directory (file-truename root))
                            (che-session-root-directory session)))
             (should (equal (file-name-as-directory (file-truename work))
                            (che-session-working-directory session)))
             (should (equal (file-name-as-directory (file-truename target-root))
                            (che-work-target-active-root session)))))
       (setq buffer (che--session-buffer session))
       (when (buffer-live-p buffer) (kill-buffer buffer))))))

(ert-deftest che-resolve-session-prefers-id-and-requires-a-unique-name ()
  "Session references never silently choose between duplicate names."
  (che-test-with-temp-dir
   (let* ((che-session-directory temp-dir)
          (first (che-session-create "Duplicate" 'kimi))
          (second (che-session-create "Duplicate" 'kimi))
          (unique (che-session-create "Unique" 'kimi)))
     (should (eq first (che-resolve-session first)))
     (should (equal (che-session-id second)
                    (che-session-id
                     (che-resolve-session (che-session-id second)))))
     (should (equal (che-session-id unique)
                    (che-session-id (che-resolve-session "Unique"))))
     (should-error (che-resolve-session "Duplicate")
                   :type 'che-session-target-ambiguous)
     (should-error (che-resolve-session "Missing")
                   :type 'che-session-target-error))))

(ert-deftest che-session-buffer-identity-is-id-based ()
  "Reopening preserves a draft while duplicate names remain independent."
  (che-test-with-temp-dir
   (let* ((che-session-directory temp-dir)
          (che-llm-enabled-providers '(kimi))
          (first (che-session-create "Same name" 'kimi))
          (second (che-session-create "Same name" 'kimi))
          (first-buffer (che--ensure-session-buffer first))
          second-buffer)
     (unwind-protect
         (progn
           (with-current-buffer first-buffer
             (goto-char (point-max))
             (insert "unfinished draft"))
           (should (eq first-buffer (che--ensure-session-buffer first)))
           (with-current-buffer first-buffer
             (should (string-suffix-p "unfinished draft"
                                      (buffer-substring-no-properties
                                       (marker-position che-ui--input-overlay)
                                       (point-max)))))
           (setq second-buffer (che--ensure-session-buffer second))
           (should-not (eq first-buffer second-buffer))
           (should-not (equal (buffer-name first-buffer)
                              (buffer-name second-buffer)))
           (should (equal (che-session-id first)
                          (che-session-id
                           (buffer-local-value 'che--current-session
                                               first-buffer))))
           (should (equal (che-session-id second)
                          (che-session-id
                           (buffer-local-value 'che--current-session
                                               second-buffer)))))
       (when (buffer-live-p first-buffer)
         (kill-buffer first-buffer))
       (when (buffer-live-p second-buffer)
         (kill-buffer second-buffer))))))

(ert-deftest che-public-send-and-command-target-the-resolved-session ()
  "Programmatic wrappers dispatch inside the exact target buffer."
  (che-test-with-temp-dir
   (let* ((che-session-directory temp-dir)
          (session (che-session-create "API target" 'kimi))
          (session-id (che-session-id session))
          buffer
          calls)
     (unwind-protect
         (cl-letf (((symbol-function 'che-ui-submit-message)
                    (lambda (text mode parts)
                      (push (list 'send text mode parts
                                  (che-session-id che--current-session))
                            calls)
                      'message-entry))
                   ((symbol-function 'che-ui-submit-command)
                    (lambda (command)
                      (push (list 'command command
                                  (che-session-id che--current-session))
                            calls)
                      'command-entry)))
           (should (eq 'message-entry
                       (che-send "hello" session-id 'queue '(part))))
           (should (eq 'command-entry
                       (che-cmd "pwd" session-id)))
           (setq buffer (che--session-buffer session))
           (should (equal calls
                          `((command "pwd" ,session-id)
                            (send "hello" queue (part) ,session-id)))))
       (when (buffer-live-p buffer)
         (kill-buffer buffer))))))

(ert-deftest che-reading-session-name-prefers-file-name ()
  (should (string= (che--reading-session-name "/tmp/demo.el") "Read: demo.el")))

(ert-deftest che-reading-session-name-falls-back-to-directory-name ()
  (let ((default-directory "/tmp/worktree/"))
    (should (string= (che--reading-session-name nil) "Read: worktree"))))

(ert-deftest che-reading-session-name-falls-back-to-root-directory-marker ()
  (let ((default-directory "/"))
    (should (string= (che--reading-session-name nil) "Read: /"))))

(ert-deftest che-resolve-last-session-returns-nil-when-missing ()
  (let ((che--last-session-id "missing"))
    (should-not (che--resolve-last-session))))

(ert-deftest che-resolve-last-session-loads-existing-session ()
  (che-test-with-temp-dir
   (let* ((che-session-directory temp-dir)
          (session (che-session-create "Existing" 'kimi))
          (che--last-session-id (che-session-id session)))
     (let ((resolved (che--resolve-last-session)))
       (should (string= (che-session-id resolved) (che-session-id session)))
       (should (string= (che-session-name resolved) "Existing"))))))

(ert-deftest che-ensure-reading-session-prefers-current-che-session ()
  (che-test-with-temp-dir
   (let ((che-session-directory temp-dir)
         (che--last-session-id nil))
     (with-temp-buffer
       (che-mode)
       (let ((session (che-session-create "Current" 'kimi)))
         (setq-local che--current-session session)
         (should (eq (che--ensure-reading-session "/tmp/demo.el") session)))))))

(ert-deftest che-ensure-reading-session-creates-new-session-when-none ()
  (che-test-with-temp-dir
   (let ((che-session-directory temp-dir)
         (che--last-session-id nil))
     (with-temp-buffer
       (let ((session (che--ensure-reading-session "/tmp/demo.el")))
         (should (string= (che-session-name session) "Read: demo.el"))
         (should (eq (che-session-model-id session) che-default-model)))))))

(ert-deftest che-ensure-reading-session-reuses-last-session ()
  (che-test-with-temp-dir
   (let* ((che-session-directory temp-dir)
          (session (che-session-create "Existing" 'kimi)))
     (setq che--last-session-id (che-session-id session))
     (with-temp-buffer
       (let ((resolved (che--ensure-reading-session "/tmp/other.el")))
         (should (string= (che-session-id resolved)
                          (che-session-id session))))))))

(ert-deftest che-ensure-reading-session-prefers-current-session-over-last-session ()
  (che-test-with-temp-dir
   (let* ((che-session-directory temp-dir)
          (last-session (che-session-create "Last" 'kimi)))
     (setq che--last-session-id (che-session-id last-session))
     (with-temp-buffer
       (che-mode)
       (let ((current-session (che-session-create "Current" 'kimi)))
         (setq-local che--current-session current-session)
         (should (eq (che--ensure-reading-session "/tmp/demo.el")
                     current-session)))))))

(ert-deftest che-quote-region-opens-che-and-inserts-structured-reference ()
  (che-test-with-temp-dir
   (let ((che-session-directory temp-dir)
         (che--last-session-id nil)
         (source-file (expand-file-name "demo.el" temp-dir)))
     (with-temp-file source-file
       (insert "(defun demo ()\n  (message \"hi\"))\n"))
     (with-current-buffer (find-file-noselect source-file)
       (unwind-protect
           (progn
             (goto-char (point-min))
             (search-forward "message")
             (set-mark (line-beginning-position))
             (goto-char (line-end-position))
             (activate-mark)
             (che-quote-region)
             (with-current-buffer "*chat:Read: demo.el*"
               (let ((quoted (buffer-substring-no-properties
                              (marker-position che-ui--input-overlay)
                              (point-max))))
                 (should (string-match-p "Question about this code:" quoted))
                 (should (string-match-p "Kind: region" quoted))
                 (should (string-match-p "message" quoted)))))
         (kill-buffer (current-buffer)))))))

(ert-deftest che-ask-current-file-sends-structured-reference ()
  (che-test-with-temp-dir
   (let ((che-session-directory temp-dir)
         (che--last-session-id nil)
         (source-file (expand-file-name "demo.el" temp-dir))
         sent-content)
     (with-temp-file source-file
       (insert "(defun demo ()\n  (message \"hi\"))\n"))
     (with-current-buffer (find-file-noselect source-file)
       (unwind-protect
           (progn
             (cl-letf (((symbol-function 'che-ui-send-message)
                        (lambda ()
                          (setq sent-content
                                (buffer-substring-no-properties
                                 (marker-position che-ui--input-overlay)
                                 (point-max))))))
               (che-ask-current-file "What matters here?"))
             (should (string-match-p "Question about this code:" sent-content))
             (should (string-match-p "Kind: current-file" sent-content))
             (should (string-match-p "What matters here\\?" sent-content))
             (should (string-match-p "defun demo" sent-content)))
         (kill-buffer (current-buffer)))))))

(ert-deftest che-quote-region-propagates-missing-region-error ()
  (che-test-with-temp-dir
   (let ((che-session-directory temp-dir)
         (source-file (expand-file-name "demo.el" temp-dir)))
     (with-temp-file source-file
       (insert "(message \"hi\")\n"))
     (with-current-buffer (find-file-noselect source-file)
       (unwind-protect
           (should-error (che-quote-region) :type 'user-error)
         (kill-buffer (current-buffer)))))))

(ert-deftest che-ask-current-file-propagates-oversized-file-error ()
  (che-test-with-temp-dir
   (let ((che-session-directory temp-dir)
         (che-reading-current-file-max-lines 2)
         (source-file (expand-file-name "demo.el" temp-dir)))
     (with-temp-file source-file
       (insert "line1\nline2\nline3\n"))
     (with-current-buffer (find-file-noselect source-file)
       (unwind-protect
           (should-error (che-ask-current-file "Too big?") :type 'user-error)
         (kill-buffer (current-buffer)))))))

(ert-deftest che-quote-current-file-propagates-non-file-buffer-error ()
  (with-temp-buffer
    (should-error (che-quote-current-file) :type 'user-error)))

(ert-deftest che-quote-defun-opens-che-and-inserts-structured-reference ()
  (che-test-with-temp-dir
   (let ((che-session-directory temp-dir)
         (che--last-session-id nil)
         (source-file (expand-file-name "demo.el" temp-dir)))
     (with-temp-file source-file
       (insert "(defun alpha ()\n  (message \"a\"))\n\n(defun beta ()\n  (message \"b\"))\n"))
     (with-current-buffer (find-file-noselect source-file)
       (unwind-protect
           (progn
             (goto-char (point-min))
             (search-forward "message \"b\"")
             (che-quote-defun)
             (with-current-buffer "*chat:Read: demo.el*"
               (let ((quoted (buffer-substring-no-properties
                              (marker-position che-ui--input-overlay)
                              (point-max))))
                 (should (string-match-p "Kind: defun" quoted))
                 (should (string-match-p "defun beta" quoted))
                 (should-not (string-match-p "defun alpha" quoted)))))
         (kill-buffer (current-buffer)))))))

(ert-deftest che-ask-defun-sends-structured-reference ()
  (che-test-with-temp-dir
   (let ((che-session-directory temp-dir)
         (che--last-session-id nil)
         (source-file (expand-file-name "demo.el" temp-dir))
         sent-content)
     (with-temp-file source-file
       (insert "(defun alpha ()\n  (message \"a\"))\n\n(defun beta ()\n  (message \"b\"))\n"))
     (with-current-buffer (find-file-noselect source-file)
       (unwind-protect
           (progn
             (goto-char (point-min))
             (search-forward "message \"b\"")
             (cl-letf (((symbol-function 'che-ui-send-message)
                        (lambda ()
                          (setq sent-content
                                (buffer-substring-no-properties
                                 (marker-position che-ui--input-overlay)
                                 (point-max))))))
               (che-ask-defun "Why beta?"))
             (should (string-match-p "Kind: defun" sent-content))
             (should (string-match-p "Why beta\\?" sent-content))
             (should (string-match-p "defun beta" sent-content)))
         (kill-buffer (current-buffer)))))))

(ert-deftest che-quote-near-point-opens-che-and-inserts-structured-reference ()
  (che-test-with-temp-dir
   (let ((che-session-directory temp-dir)
         (che--last-session-id nil)
         (source-file (expand-file-name "demo.el" temp-dir)))
     (with-temp-file source-file
       (insert "line1\nline2\nline3\nline4\nline5\n"))
     (with-current-buffer (find-file-noselect source-file)
       (unwind-protect
           (progn
             (goto-char (point-min))
             (forward-line 2)
             (che-quote-near-point)
             (with-current-buffer "*chat:Read: demo.el*"
               (let ((quoted (buffer-substring-no-properties
                              (marker-position che-ui--input-overlay)
                              (point-max))))
                 (should (string-match-p "Kind: near-point" quoted))
                 (should (string-match-p "line3" quoted)))))
         (kill-buffer (current-buffer)))))))

(ert-deftest che-ask-near-point-sends-structured-reference ()
  (che-test-with-temp-dir
   (let ((che-session-directory temp-dir)
         (che--last-session-id nil)
         (source-file (expand-file-name "demo.el" temp-dir))
         sent-content)
     (with-temp-file source-file
       (insert "line1\nline2\nline3\nline4\nline5\n"))
     (with-current-buffer (find-file-noselect source-file)
       (unwind-protect
           (progn
             (goto-char (point-min))
             (forward-line 2)
             (cl-letf (((symbol-function 'che-ui-send-message)
                        (lambda ()
                          (setq sent-content
                                (buffer-substring-no-properties
                                 (marker-position che-ui--input-overlay)
                                 (point-max))))))
               (che-ask-near-point "What is nearby?"))
             (should (string-match-p "Kind: near-point" sent-content))
             (should (string-match-p "What is nearby\\?" sent-content)))
         (kill-buffer (current-buffer)))))))

(ert-deftest che-quote-current-file-opens-che-and-inserts-structured-reference ()
  (che-test-with-temp-dir
   (let ((che-session-directory temp-dir)
         (che--last-session-id nil)
         (source-file (expand-file-name "demo.el" temp-dir)))
     (with-temp-file source-file
       (insert "(defun demo ()\n  (message \"hi\"))\n"))
     (with-current-buffer (find-file-noselect source-file)
       (unwind-protect
           (progn
             (che-quote-current-file)
             (with-current-buffer "*chat:Read: demo.el*"
               (let ((quoted (buffer-substring-no-properties
                              (marker-position che-ui--input-overlay)
                              (point-max))))
                 (should (string-match-p "Kind: current-file" quoted))
                 (should (string-match-p "defun demo" quoted)))))
         (kill-buffer (current-buffer)))))))

(ert-deftest che-quote-current-file-replaces-existing-input-in-reused-session ()
  (che-test-with-temp-dir
   (let* ((che-session-directory temp-dir)
          (existing (che-session-create "Existing" 'kimi))
          (che--last-session-id (che-session-id existing))
          (source-file (expand-file-name "demo.el" temp-dir)))
     (with-temp-file source-file
       (insert "(defun demo ()\n  (message \"hi\"))\n"))
     (che--open-session existing)
     (with-current-buffer "*chat:Existing*"
       (goto-char (marker-position che-ui--input-overlay))
       (insert "stale input"))
     (with-current-buffer (find-file-noselect source-file)
       (unwind-protect
           (progn
             (che-quote-current-file)
             (with-current-buffer "*chat:Existing*"
               (let ((quoted (buffer-substring-no-properties
                              (marker-position che-ui--input-overlay)
                              (point-max))))
                 (should-not (string-match-p "stale input" quoted))
                 (should (string-match-p "Kind: current-file" quoted)))))
         (kill-buffer (current-buffer)))))))

(ert-deftest che-ask-region-sends-structured-reference ()
  (che-test-with-temp-dir
   (let ((che-session-directory temp-dir)
         (che--last-session-id nil)
         (source-file (expand-file-name "demo.el" temp-dir))
         sent-content)
     (with-temp-file source-file
       (insert "(defun demo ()\n  (message \"hi\"))\n"))
     (with-current-buffer (find-file-noselect source-file)
       (unwind-protect
           (progn
             (goto-char (point-min))
             (search-forward "message")
             (set-mark (line-beginning-position))
             (goto-char (line-end-position))
             (activate-mark)
             (cl-letf (((symbol-function 'che-ui-send-message)
                        (lambda ()
                          (setq sent-content
                                (buffer-substring-no-properties
                                 (marker-position che-ui--input-overlay)
                                 (point-max))))))
               (che-ask-region "Why is this here?"))
             (should (string-match-p "Kind: region" sent-content))
             (should (string-match-p "Why is this here\\?" sent-content)))
         (kill-buffer (current-buffer)))))))

(ert-deftest che-ask-current-file-replaces-existing-input-before-send ()
  (che-test-with-temp-dir
   (let* ((che-session-directory temp-dir)
          (existing (che-session-create "Existing" 'kimi))
          (che--last-session-id (che-session-id existing))
          (source-file (expand-file-name "demo.el" temp-dir))
          sent-content)
     (with-temp-file source-file
       (insert "(defun demo ()\n  (message \"hi\"))\n"))
     (che--open-session existing)
     (with-current-buffer "*chat:Existing*"
       (goto-char (marker-position che-ui--input-overlay))
       (insert "stale input"))
     (with-current-buffer (find-file-noselect source-file)
       (unwind-protect
           (progn
             (cl-letf (((symbol-function 'che-ui-send-message)
                        (lambda ()
                          (setq sent-content
                                (buffer-substring-no-properties
                                 (marker-position che-ui--input-overlay)
                                 (point-max))))))
               (che-ask-current-file "What matters here?"))
             (should-not (string-match-p "stale input" sent-content))
             (should (string-match-p "What matters here\\?" sent-content)))
         (kill-buffer (current-buffer)))))))

(ert-deftest che-reading-command-reuses-existing-session-buffer ()
  (che-test-with-temp-dir
   (let* ((che-session-directory temp-dir)
          (existing (che-session-create "Existing" 'kimi))
          (che--last-session-id (che-session-id existing))
          (source-file (expand-file-name "demo.el" temp-dir)))
     (with-temp-file source-file
       (insert "(defun demo ()\n  (message \"hi\"))\n"))
     (che--open-session existing)
     (with-current-buffer (find-file-noselect source-file)
       (unwind-protect
           (progn
             (che-quote-current-file)
             (should (get-buffer "*chat:Existing*"))
             (with-current-buffer "*chat:Existing*"
               (let ((quoted (buffer-substring-no-properties
                              (marker-position che-ui--input-overlay)
                              (point-max))))
             (should (string-match-p "Kind: current-file" quoted)))))
         (kill-buffer (current-buffer)))))))

(ert-deftest che-reading-command-updates-last-session-id ()
  (che-test-with-temp-dir
   (let ((che-session-directory temp-dir)
         (che--last-session-id nil)
         (source-file (expand-file-name "demo.el" temp-dir)))
     (with-temp-file source-file
       (insert "(defun demo ()\n  (message \"hi\"))\n"))
     (with-current-buffer (find-file-noselect source-file)
       (unwind-protect
           (progn
             (che-quote-current-file)
             (with-current-buffer "*chat:Read: demo.el*"
               (should (string=
                        che--last-session-id
                        (che-session-id che--current-session)))))
         (kill-buffer (current-buffer)))))))

(ert-deftest che-quote-current-file-propagates-oversized-file-error ()
  (che-test-with-temp-dir
   (let ((che-session-directory temp-dir)
         (che--last-session-id nil)
         (che-reading-current-file-max-lines 1)
         (source-file (expand-file-name "demo.el" temp-dir)))
     (with-temp-file source-file
       (insert "line1\nline2\n"))
     (with-current-buffer (find-file-noselect source-file)
       (unwind-protect
           (should-error (che-quote-current-file) :type 'user-error)
         (kill-buffer (current-buffer)))))))

;; ------------------------------------------------------------------
;; Utility Functions
;; ------------------------------------------------------------------

(ert-deftest che-mode-does-not-record-undo ()
  "The transcript is a rendering of the session record, not editable state.

Streaming redraws used to record every rewrite into the undo list, which
grew to tens of thousands of entries and then cost the next send seconds
of garbage collection.  Nothing in a chat buffer is undoable, so the
recording is off."
  (with-temp-buffer
    (che-mode)
    (should (eq buffer-undo-list t))
    (insert "rendered reply text\n")
    (delete-region (point-min) (point-max))
    (should (eq buffer-undo-list t))))

(ert-deftest che-version-returns-string ()
  "Test that che-version returns version string."
  (let ((version (che-version)))
    (should (stringp version))
    (should (> (length version) 0))))

(ert-deftest che-registers-core-file-tools ()
  "Test that loading chat registers built in file tools."
  (should (che-tool-forge-get 'files_read))
  (should (che-tool-forge-get 'apply_patch))
  (should (che-tool-forge-get 'files_write)))

(provide 'test-chat)
;;; test-che.el ends here
