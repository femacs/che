;;; test-run-intervention-design-docs.el --- M23-M26 contracts -*- lexical-binding: t; -*-

;;; Code:

(require 'ert)
(require 'subr-x)
(require 'test-helper)

(defun test-run-intervention-design--root ()
  "Return the repository root."
  (locate-dominating-file
   (or load-file-name buffer-file-name default-directory) "che.el"))

(defun test-run-intervention-design--contents (relative)
  "Return text from RELATIVE under the repository root."
  (with-temp-buffer
    (insert-file-contents
     (expand-file-name relative (test-run-intervention-design--root)))
    (buffer-string)))

(defun test-run-intervention-design--goal-quote (relative heading)
  "Return the first block quote after HEADING in RELATIVE."
  (with-temp-buffer
    (insert (test-run-intervention-design--contents relative))
    (goto-char (point-min))
    (should (search-forward heading nil t))
    (should (re-search-forward "^> 长期目标：" nil t))
    (beginning-of-line)
    (let ((start (point)) lines)
      (while (looking-at "^> ?\\(.*\\)$")
        (push (match-string-no-properties 1) lines)
        (forward-line 1))
      (should (> (point) start))
      (string-join (nreverse lines) "\n"))))

(ert-deftest test-run-intervention-design-keeps-state-and-restart-contract ()
  "Pause, hold, stop and restart must retain distinct executable semantics."
  (let ((text (test-run-intervention-design--contents
               "specs/0039-agent-run-intervention.md")))
    (dolist (required '("pause-pending" "hold-pending" "unknown-after-restart"
                        "Model Request In Flight" "Tool Calls In Flight"
                        "Before The Next Model Request" "non-idempotent"
                        "Goal lifecycle pause remains separate"))
      (should (string-match-p (regexp-quote required) text)))))

(ert-deftest test-run-intervention-design-keeps-session-vocabulary ()
  "Session grouping, roots, directories and real work targets stay separate."
  (let ((text (test-run-intervention-design--contents
               "specs/0036-session-root-and-current-directory.md")))
    (dolist (required '("session group" "session root" "working directory"
                        "work target" "active target" "owned workspace"
                        "che-switch-session-workdir" "Workspace Return"))
      (should (string-match-p (regexp-quote required) text)))
    (should-not (string-match-p "one-root-equals-one-project assumption.*remain"
                                text))))

(ert-deftest test-run-intervention-design-keeps-control-and-provider-contracts ()
  "Programmatic control and provider runtime specs remain testable."
  (let ((control (test-run-intervention-design--contents
                  "specs/0040-session-control-and-introspection.md"))
        (provider (test-run-intervention-design--contents
                   "specs/0041-provider-connectivity-and-local-runtime.md")))
    (dolist (required '("che-send" "che-cmd" "Session Runtime Projection"
                        "Buffer And Prompt Invariants" "Role Presentation"))
      (should (string-match-p (regexp-quote required) control)))
    (dolist (required '("Connection Profiles" "Exact-Model Tuning"
                        "external" "managed" "che-ollama-launch"
                        "does not install the CLI"))
      (should (string-match-p (regexp-quote required) provider)))))

(ert-deftest test-run-intervention-design-keeps-canonical-goal-identical ()
  "The copy-ready Goal in the roadmap and governing spec must be identical."
  (should
   (equal
    (test-run-intervention-design--goal-quote
     "specs/0038-real-session-execution-reliability.md"
     "## Canonical Goal Wording")
    (test-run-intervention-design--goal-quote
     ".agents/10-active/programming-capability-reliability-plan.md"
     "#### Goal 固定话术"))))

(ert-deftest test-run-intervention-design-keeps-clean-multimodal-schema ()
  "Multimodal persistence must define one current artifact representation."
  (let ((text (test-run-intervention-design--contents
               "specs/0017-multimodal-content.md")))
    (should (string-match-p "bidirectional" text))
    (should (string-match-p "no dual-write" text))
    (should-not (string-match-p "Persistence And Migration" text))))

(provide 'test-run-intervention-design-docs)
;;; test-run-intervention-design-docs.el ends here
