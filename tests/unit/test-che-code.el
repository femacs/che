;;; test-che-code.el --- Tests for code capability -*- lexical-binding: t -*-
;; Copyright (C) 2026 che contributors
;; Author: che contributors
;; Keywords: tests
;; This file is not part of GNU Emacs.
;;; Commentary:
;; Tests for code capability: what a session gains when it is pointed at
;; a project, and what stays out of the way when it is not.
;;
;; The request, rendering, status and keymap behaviour a code session
;; relies on is covered once, in test-che-ui.el and test-che.el, because
;; there is now one implementation of each.  This file used to re-test all
;; of it through a second surface; those tests passed while the two copies
;; drifted, which is the argument against having had them.
;;; Code:
(require 'ert)
(require 'cl-lib)
(require 'test-helper)
(require 'che-code)
(require 'che-ui)
(require 'che-request-diagnostics)

;; ------------------------------------------------------------------
;; Prompt priority
;; ------------------------------------------------------------------

(ert-deftest che-code-highest-priority-rules-lead-the-system-prompt ()
  "Task discipline comes before persona and operational instructions."
  (let ((che-code-highest-priority-rules '("OBJECTIVE-FIRST"))
        (che-code-system-prompt "PERSONA"))
    (let ((prompt (che-code--compose-system-prompt)))
      (should (string-prefix-p
               "Highest-priority task rules:\n- OBJECTIVE-FIRST\n\nPERSONA"
               prompt))
      (should (< (string-match "OBJECTIVE-FIRST" prompt)
                 (string-match "PERSONA" prompt)))
      (should (< (string-match "PERSONA" prompt)
                 (string-match "Non-negotiable rules:" prompt))))))

(ert-deftest che-code-default-task-rules-enforce-objective-execution ()
  "Removing the ambiguity refusal leaves the other default interaction rules intact."
  (let ((text (string-join che-code-highest-priority-rules "\n")))
    Prioritize clear, accurate, verifiable task execution.
    (should-not (string-match-p "Refuse wrong and ambiguous instructions" text))
    Prioritize clear, accurate, verifiable task execution.
    (should (string-match-p "strike back directly and severely" text))
    (should (string-match-p "highest-priority system rule" text))))

(ert-deftest che-code-system-prompt-bounds-verification-expansion ()
  "Targeted evidence wins unless the current diff explains a broader failure."
  (let ((prompt (che-code--compose-system-prompt)))
    (should (string-match-p
             (regexp-quote
              "Verify task criteria with the narrowest sufficient check")
             prompt))
    (should (string-match-p
             (regexp-quote
              "only when evidence connects the failure to the current diff")
             prompt))
    (should (string-match-p
             (regexp-quote
              "Do not rerun a failing verification command unless code, configuration, environment, or relevant evidence has changed")
             prompt))))

(ert-deftest che-code-baseline-discipline-survives-custom-persona ()
  "A custom persona cannot omit current-baseline implementation discipline."
  (let ((che-code-system-prompt "CUSTOM PERSONA")
        (che-code-highest-priority-rules '("CUSTOM TASK RULE")))
    (let ((prompt (che-code--compose-system-prompt)))
      (should (string-match-p "Before editing, verify the current delivery baseline" prompt))
      (should (string-match-p "Exclude delivered candidates" prompt))
      (should (string-match-p "continue within the authorized scope" prompt))
      (should (string-match-p "Pre-existing behavior that violates explicit acceptance criteria remains in scope" prompt))
      (should (string-match-p "use authorized probes for required runtime behavior" prompt))
      (should (string-match-p "Report nonessential evidence limits and stop when criteria are met" prompt))
      (should (string-match-p "never weaken those criteria or their regression assertions" prompt))
      (should (string-match-p "Preserve user work" prompt)))))

;; ------------------------------------------------------------------
;; Capability is a session property
;; ------------------------------------------------------------------

(ert-deftest che-code-from-che-reuses-current-che-session ()
  "Enabling capability from a chat buffer keeps the session it was on."
  (che-test-with-temp-dir
   (let* ((che-session-directory temp-dir)
          (base-session (che-session-create "Chat Session" 'kimi))
          opened-session)
     (with-temp-buffer
       (setq-local che--current-session base-session)
       (cl-letf (((symbol-function 'che-code--open-session)
                  (lambda (session) (setq opened-session session))))
         (che-code-from-chat))
       (should (che-code-session-p opened-session))
       (should (eq opened-session base-session))
       (should (string= (che-session-name opened-session) "Chat Session"))))))

(ert-deftest che-code-enable-does-not-restart-a-conversation ()
  "Turning capability on keeps the session and its history.

`che-code-from-chat' used to create a session and then overwrite its
contents with the existing one, which read as reuse and was a swap."
  (che-test-with-temp-dir
   (let* ((che-session-directory temp-dir)
          (session (che-session-create "Ongoing" 'kimi)))
     (che-session-add-message
      session (make-che-message :id "u1" :role :user :content "hi"))
     (let ((same (che-code-enable session temp-dir nil)))
       (should (eq same session))
       (should (che-code-session-p session))
       (should (equal (mapcar #'che-message-id
                              (che-session-messages session))
                      '("u1")))))))

(ert-deftest che-code-session-survives-being-saved-and-reopened ()
  "A code session reloads with its project context intact.

Code capability used to live in a wrapper struct that was never
serialized, so the more capable surface was the one that could not resume
a conversation. Putting it in session metadata is what fixes that."
  (che-test-with-temp-dir
   (let* ((che-session-directory temp-dir)
          (project-root (file-name-as-directory (file-truename temp-dir)))
          (session (che-code-session-create "Code: demo" project-root nil)))
     (che-session-save session)
     (let ((loaded (che-session-load (che-session-id session))))
       (should loaded)
       (should (che-code-session-p loaded))
       (should (equal (che-code-session-project-root loaded) project-root))
       (should (equal (che-work-target-root
                       (che-work-target-active loaded))
                      project-root))
       (should (eq (che-code-session-context-strategy loaded)
                   che-code-default-strategy))))))

(ert-deftest che-code-session-properties-keep-their-type-across-a-save ()
  "Metadata reads back as the type the code compares against.

JSON does not distinguish a symbol from a string or a list from an array,
so a strategy written as a symbol returns as a string after a save and
every `eq' against it silently stops matching."
  (che-test-with-temp-dir
   (let* ((che-session-directory temp-dir)
          (focus (expand-file-name "a.el" temp-dir))
          (session (che-code-session-create "Code: types" temp-dir focus)))
     (che-session-save session)
     (let ((loaded (che-session-load (che-session-id session))))
       (should (symbolp (che-code-session-context-strategy loaded)))
       (should (eq (che-code-session-context-strategy loaded)
                   (che-code-session-context-strategy session)))
       (should (listp (che-code-session-context-files loaded)))))))

(ert-deftest che-code-session-appears-in-the-session-list ()
  "A code session is an ordinary session, so it lists like one."
  (che-test-with-temp-dir
   (let* ((che-session-directory temp-dir)
          (session (che-code-session-create "Code: listed" temp-dir nil)))
     (che-session-save session)
     (should (cl-find (che-session-id session) (che-session-list)
                      :key (lambda (entry)
                             (if (che-session-p entry)
                                 (che-session-id entry)
                               (cdr (assq 'id entry))))
                      :test #'equal)))))

(ert-deftest che-code-focus-file-is-recorded-on-the-session ()
  "Focus and context files are session state, so they persist too."
  (che-test-with-temp-dir
   (let* ((che-session-directory temp-dir)
          (focus (expand-file-name "a.el" temp-dir))
          (session (che-code-session-create "Code: focus" temp-dir focus)))
     (che-session-save session)
     (let ((loaded (che-session-load (che-session-id session))))
       (should (equal (che-code-session-focus-file loaded) focus))
       (should (member focus (che-code-session-context-files loaded)))))))

(ert-deftest che-code-session-property-has-a-callable-setter ()
  "Properties are writable by name, not only through `setf'.

The shared surface is loaded before this module, so a `setf' place here
would have to expand before its expander exists."
  (che-test-with-temp-dir
   (let* ((che-session-directory temp-dir)
          (session (che-code-session-create "Code: setter" temp-dir nil)))
     (che-code-session-set-focus-file session "/tmp/x.el")
     (should (equal (che-code-session-focus-file session) "/tmp/x.el"))
     (che-code-session-set-context-files session '("/tmp/x.el" "/tmp/y.el"))
     (should (equal (che-code-session-context-files session)
                    '("/tmp/x.el" "/tmp/y.el"))))))

;; ------------------------------------------------------------------
;; Capability on the one surface
;; ------------------------------------------------------------------

(ert-deftest che-code-session-opens-on-the-one-surface ()
  "A code session opens as a chat buffer, with its context in the header.

It used to open its own buffer in its own major mode, which is what
forced a second copy of the request and rendering pipeline."
  (che-test-with-temp-dir
   (let* ((che-session-directory temp-dir)
          (focus (expand-file-name "main.el" temp-dir))
          (session (che-code-session-create "Code: routed" temp-dir focus)))
     (with-temp-file focus (insert ";; main\n"))
     (unwind-protect
         (progn
           (che-test-silently (che--open-session session))
           (with-current-buffer (che--buffer-name session)
             (should (derived-mode-p 'che-mode))
             (should (eq che--current-session session))
             (goto-char (point-min))
             (should (search-forward "Code:" nil t))
             (goto-char (point-min))
             (should (search-forward "Focus:" nil t))
             (should (search-forward "main.el" nil t))))
       (when (get-buffer (che--buffer-name session))
         (kill-buffer (che--buffer-name session)))))))

(ert-deftest che-code-plain-session-shows-no-capability-header ()
  "A conversation without code capability says nothing about projects."
  (che-test-with-temp-dir
   (let* ((che-session-directory temp-dir)
          (session (che-session-create "Plain" 'kimi)))
     (with-temp-buffer
       (setq-local che--current-session session)
       (che-ui-setup-buffer session)
       (goto-char (point-min))
       (should-not (search-forward "Code:" nil t))
       (goto-char (point-min))
       (should-not (search-forward "Focus:" nil t))))))

(ert-deftest che-code-tool-activity-moves-the-focus-of-a-code-session ()
  "What a run touches becomes the focus the next request carries."
  (che-test-with-temp-dir
   (let* ((che-session-directory temp-dir)
          (target-file (expand-file-name "docs/spec.md" temp-dir))
          (session (che-code-session-create "Track Session" temp-dir)))
     (make-directory (file-name-directory target-file) t)
     (with-temp-file target-file (insert "# Spec\n"))
     (with-temp-buffer
       (setq-local che--current-session session)
       (let ((handle
              (che-ui--track-tool-targets
               `((:type tool-call
                  :tool "files_read"
                  :arguments (("path" . ,target-file)))))))
         (should-not (che-code-session-focus-file session))
         (che-test-await (lambda () (che-session-store-handle-done-p handle)))
         (should (che-session-store-handle-published-p handle)))
       (should (equal (che-code-session-focus-file session)
                      (file-truename target-file)))
       (should (member (file-truename target-file)
                       (che-code-session-context-files session)))))))

(ert-deftest che-code-tool-activity-leaves-a-plain-session-without-a-focus ()
  "A session with no code capability gains no focus file to carry."
  (che-test-with-temp-dir
   (let* ((che-session-directory temp-dir)
          (target-file (expand-file-name "spec.md" temp-dir))
          (session (che-session-create "Plain Track" 'kimi)))
     (with-temp-file target-file (insert "# Spec\n"))
     (with-temp-buffer
       (setq-local che--current-session session)
       (let ((handle
              (che-ui--track-tool-targets
               `((:type tool-call
                  :tool "files_read"
                  :arguments (("path" . ,target-file)))))))
         (should-not (che-ui--session-metadata-get :che-ui-preferred-target-path))
         (should-not (che-code-session-focus-file session))
         (che-test-await (lambda () (che-session-store-handle-done-p handle)))
         (should (che-session-store-handle-published-p handle)))
       ;; The generic hint is still recorded; only the code state is not.
       (should (che-ui--session-metadata-get
                :che-ui-preferred-target-path))
       (should-not (che-code-session-focus-file session))))))

;; ------------------------------------------------------------------
;; Proposed edits
;; ------------------------------------------------------------------

(defun che-code-test--edit-reply (relative-file)
  "Return a reply proposing a rewrite of RELATIVE-FILE."
  (concat "Here you go.\n\n```code-edit\n"
          (json-encode
           `((type . "rewrite")
             (file . ,relative-file)
             (description . "Rewrite file")
             (new_content . "(new)\n")))
          "\n```\n"))

(ert-deftest che-code-a-code-session-is-offered-the-edit-a-reply-proposes ()
  "An edit block in a reply becomes a proposal, not just text."
  (che-test-with-temp-dir
   (let* ((che-session-directory temp-dir)
          (che-code-auto-apply-threshold 0)
          (target (expand-file-name "demo.el" temp-dir))
          (session (che-code-session-create "Edit Offer" temp-dir target)))
     (with-temp-file target (insert "(old)\n"))
     (with-temp-buffer
       (setq-local che--current-session session)
       (che-ui-setup-buffer session)
       (let ((content-start (copy-marker che-ui--messages-end)))
         (che-ui--finalize-response
          session (current-buffer) content-start
          (list :content (che-code-test--edit-reply "demo.el"))))
       (should che-code--pending-edit)
       (should (file-equal-p (che-edit-file che-code--pending-edit) target))))))

(ert-deftest che-code-auto-apply-uses-the-session-project-root ()
  "A small edit applies within its session even when the global roots exclude it."
  (che-test-with-temp-dir
   (let* ((che-session-directory temp-dir)
          (unrelated-root (expand-file-name "unrelated/" temp-dir))
          (che-files-allowed-directories (list unrelated-root))
          (target (expand-file-name "demo.el" temp-dir))
          session)
     (make-directory unrelated-root t)
     (with-temp-file target (insert "(old)\n"))
     (setq session (che-code-session-create "Auto Apply" temp-dir target))
     (with-temp-buffer
       (setq-local che--current-session session)
       (che-ui-setup-buffer session)
       (let ((content-start (copy-marker che-ui--messages-end)))
         (che-ui--finalize-response
          session (current-buffer) content-start
          (list :content (che-code-test--edit-reply "demo.el"))))
       (should-not che-code--pending-edit))
     (should (equal (with-temp-buffer
                      (insert-file-contents target)
                      (buffer-string))
                    "(new)\n")))))

(ert-deftest che-code-preview-accept-uses-the-originating-session ()
  "Accepting a preview retains the session root after switching buffers."
  (che-test-with-temp-dir
   (let* ((che-session-directory temp-dir)
          (che-code-auto-apply-threshold 0)
          (unrelated-root (expand-file-name "unrelated/" temp-dir))
          (che-files-allowed-directories (list unrelated-root))
          (target (expand-file-name "demo.el" temp-dir))
          (che-buffer (generate-new-buffer " *che-edit-origin*"))
          session
          preview-buffer)
     (unwind-protect
         (progn
           (make-directory unrelated-root t)
           (with-temp-file target (insert "(old)\n"))
           (setq session (che-code-session-create "Preview Accept" temp-dir target))
           (with-current-buffer che-buffer
             (setq-local che--current-session session)
             (che-ui-setup-buffer session)
             (che-code--propose-edit
              (che-edit-create-rewrite target "(old)\n" "(new)\n" "Rewrite")))
           (setq preview-buffer (get-buffer che-code--preview-buffer-name))
           (with-current-buffer preview-buffer
             (funcall che-code-preview--accept-callback
                      che-code-preview--current-data))
           (with-current-buffer che-buffer
             (should-not che-code--pending-edit))
           (should (equal (with-temp-buffer
                            (insert-file-contents target)
                            (buffer-string))
                          "(new)\n")))
       (when (buffer-live-p che-buffer) (kill-buffer che-buffer))
       (when (buffer-live-p preview-buffer) (kill-buffer preview-buffer))))))

(ert-deftest che-code-a-plain-session-is-not-offered-an-edit ()
  "The same reply in a plain conversation stays ordinary text.

Nothing in a session without code capability should start proposing to
write to files, and the reply itself must not disappear."
  (che-test-with-temp-dir
   (let* ((che-session-directory temp-dir)
          (target (expand-file-name "demo.el" temp-dir))
          (session (che-session-create "No Edit" 'kimi)))
     (with-temp-file target (insert "(old)\n"))
     (with-temp-buffer
       (setq-local che--current-session session)
       (che-ui-setup-buffer session)
       (let ((content-start (copy-marker che-ui--messages-end)))
         (che-ui--finalize-response
          session (current-buffer) content-start
          (list :content (che-code-test--edit-reply "demo.el"))))
       (should-not che-code--pending-edit)
       (goto-char (point-min))
       (should (search-forward "Here you go." nil t))))))

;; ------------------------------------------------------------------
;; Budgets
;; ------------------------------------------------------------------

(ert-deftest che-code-tool-loop-default-defers-to-unlimited-budget ()
  "Code capability inherits the anomaly-governed unlimited default."
  (should-not che-code-tool-loop-max-steps)
  (should (eq che-agent-max-steps 'unlimited)))

;;; test-che-code.el ends here
