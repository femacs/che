;;; test-agent-stage-review-docs.el --- Stage review contracts -*- lexical-binding: t; -*-

;;; Code:

(require 'ert)
(require 'test-helper)

(defun test-agent-stage-review--root ()
  "Return the repository root."
  (locate-dominating-file
   (or load-file-name buffer-file-name default-directory) "chat.el"))

(defun test-agent-stage-review--contents (relative)
  "Return text from RELATIVE under the repository root."
  (with-temp-buffer
    (insert-file-contents
     (expand-file-name relative (test-agent-stage-review--root)))
    (buffer-string)))

(ert-deftest test-agent-stage-review-is-resident-and-discoverable ()
  "The mandatory review rule and its progressive Skill route stay connected."
  (let ((agents (test-agent-stage-review--contents "AGENTS.md"))
        (current (test-agent-stage-review--contents
                  ".agents/00-entry/current.md"))
        (map (test-agent-stage-review--contents ".agents/00-entry/map.md"))
        (order (test-agent-stage-review--contents
                ".agents/00-entry/read-order.md")))
    (dolist (required '("Periodic Stage Review" "3 个阶段提交" "120 分钟"
                        "开发本身与验收活动" "keep" "change" "stop"
                        ".agents/skills/periodic-stage-review/SKILL.md"))
      (should (string-match-p (regexp-quote required) agents)))
    (should (string-match-p "Permanent Operating Invariant" current))
    (should (string-match-p "periodic-stage-review/SKILL.md" map))
    (should (string-match-p "periodic-stage-review/SKILL.md" order))))

(ert-deftest test-agent-clean-break-is-the-first-resident-principle ()
  "Clean break stays prominent in both mandatory resident entry points."
  (let* ((agents (test-agent-stage-review--contents "AGENTS.md"))
         (current (test-agent-stage-review--contents
                   ".agents/00-entry/current.md"))
         (first-principle (string-match "^## 第一原则：" agents))
         (other-principles (string-match "^## Other Permanent Principles" agents)))
    (should first-principle)
    (should other-principles)
    (should (< first-principle other-principles))
    (should (string-match-p
             (regexp-quote ".agents/00-entry/current.md") agents))
    (should (string-match-p
             "^## First Principle: Pre-1.0 Clean Break" current))
    (should (string-match-p "permanent resident context" current))))

(ert-deftest test-agent-stage-review-skill-keeps-cost-and-strategy-boundaries ()
  "The Skill separates ledgers and closes justified strategy changes."
  (let ((skill (test-agent-stage-review--contents
                ".agents/skills/periodic-stage-review/SKILL.md"))
        (template (test-agent-stage-review--contents
                   ".agents/templates/stage-review-template.md")))
    (dolist (required '("name: periodic-stage-review" "Development ledger"
                        "Acceptance ledger" "Waiting ledger" "Evidence ledger"
                        "Missing counters are `unknown`" "Close Strategy Changes"
                        "signed stage commit"))
      (should (string-match-p (regexp-quote required) skill)))
    (dolist (required '("## Development Ledger" "## Acceptance Ledger"
                        "## Waiting Ledger" "## Evidence And Yield"
                        "## Strategy Verdict" "## Next Trigger Baseline"))
      (should (string-match-p (regexp-quote required) template)))))

(ert-deftest test-agent-stage-review-retains-first-measured-baseline ()
  "The first review preserves coverage, concentration and the strategy verdict."
  (let ((review (test-agent-stage-review--contents
                 ".agents/30-records/logs/stage-review-2026-09-07-validation-economics.md")))
    (dolist (required '("3,865 unique Eval IDs" "189,474,724"
                        "57.59 percent coverage" "83.30 percent"
                        "`change`" "real-session evidence and deterministic replay"))
      (should (string-match-p (regexp-quote required) review)))))

(provide 'test-agent-stage-review-docs)
;;; test-agent-stage-review-docs.el ends here
