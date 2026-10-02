;;; test-real-session-reliability-docs.el --- M22 document contracts -*- lexical-binding: t; -*-

;;; Code:

(require 'ert)
(require 'test-helper)

(defun test-real-session-reliability--root ()
  "Return the repository root."
  (locate-dominating-file
   (or load-file-name buffer-file-name default-directory) "che.el"))

(defun test-real-session-reliability--contents (relative)
  "Return text from RELATIVE under the repository root."
  (with-temp-buffer
    (insert-file-contents
     (expand-file-name relative (test-real-session-reliability--root)))
    (buffer-string)))

(ert-deftest test-real-session-reliability-ledger-keeps-core-cases ()
  "The canonical ledger must retain all originating cases and evidence rules."
  (let ((text
         (test-real-session-reliability--contents
          ".agents/30-records/lessons/real-session-reliability-ledger.md")))
    (dolist (required '("Case RS-001" "Case RS-002" "RS-003"
                        "Frozen Replay Baseline"
                        "tests/fixtures/real-session-replay/"
                        "Context measured bytes" "not recorded"
                        "observed" "candidate-cause" "closed"
                        "Review Protocol"))
      (should (string-match-p (regexp-quote required) text)))
    (should-not (string-match-p
                 (regexp-quote (concat "/" "Users" "/")) text))
    (should-not (string-match-p
                 "[0-9]\\{14\\}-[0-9]\\{4\\}"
                 text))))

(ert-deftest test-real-session-reliability-spec-keeps-build-and-acceptance ()
  "The repair spec must remain executable rather than becoming a wish list."
  (let ((text
         (test-real-session-reliability--contents
          "specs/0038-real-session-execution-reliability.md")))
    (dolist (required '("M22.1 runtime complete, paired-provider closure evidence pending"
                        "M22.2 structured execution and unchanged-retry refusal complete"
                        "Roadmap: M22"
                        "M22.0: Freeze Anonymized Replays (complete)"
                        "M22.1" "M22.2" "M22.3"
                        "M22.4" "M22.5" "M22.6"
                        "che-real-session-replay"
                        "Deterministic replay" "Persistence and context"
                        "Live qualification" "Implementation Map"
                        "account-capacity block"
                        "Supplementary evidence cannot be relabelled"
                        "execution-retry-refused"
                        "32 digest-only failed-operation records"
                        "Add failure fingerprints and unchanged-retry refusal. **Complete.**"))
      (should (string-match-p (regexp-quote required) text)))
    (should (string-match-p "zero model polls" text))
    (should (string-match-p "zero UI-thread wait" text))))

(ert-deftest test-real-session-reliability-spec-keeps-model-evidence-boundary ()
  "M22 must require live models without treating API probes as system proof."
  (let ((text
         (test-real-session-reliability--contents
          "specs/0038-real-session-execution-reliability.md")))
    (dolist (required '("Canonical Goal Wording"
                        "Validation Evidence Boundary"
                        "API 与能力探针只证明单项协议事实"
                        "focused live task"
                        "representative long live workflow"))
      (should (string-match-p (regexp-quote required) text)))))

(ert-deftest test-requirement-admission-keeps-structured-deadline-boundary ()
  "Deadline urgency remains typed, bounded and safe-boundary only."
  (let ((text
         (test-real-session-reliability--contents
          "specs/0027-session-collaboration-recall-and-admission.md")))
    (dolist (required '("one unversioned closed shape"
                        "/deadline <RFC3339-with-zone> <message>"
                        "runtime-authored model-timeout or retry-delay"
                        "no more than one hour"
                        "blocks only the old task"
                        "never cancelled by deadline admission"))
      (should (string-match-p (regexp-quote required) text)))))

(ert-deftest test-model-validation-policy-keeps-layer-and-stop-contracts ()
  "The reusable policy must preserve test layers, blind spots and stop rules."
  (let ((text
         (test-real-session-reliability--contents
          ".agents/30-records/lessons/model-validation-evidence-policy.md")))
    (dolist (required '("Historical Validation Inventory"
                        "Evidence Hierarchy"
                        "L1 protocol probe"
                        "L3 deterministic session replay"
                        "L5 real-session acceptance"
                        "Maximum calls/repetitions and stop rule"
                        "A passing judge cannot repair identity drift"
                        "Synthetic tasks can all pass"))
      (should (string-match-p (regexp-quote required) text)))))

(provide 'test-real-session-reliability-docs)
;;; test-real-session-reliability-docs.el ends here
