;;; test-product-priority-and-roadmap-docs.el --- Product design contracts -*- lexical-binding: t; -*-

;;; Code:

(require 'ert)
(require 'subr-x)
(require 'test-helper)

(defun test-product-priority--root ()
  "Return the repository root."
  (locate-dominating-file
   (or load-file-name buffer-file-name default-directory) "che.el"))

(defun test-product-priority--contents (relative)
  "Return text from RELATIVE under the repository root."
  (with-temp-buffer
    (insert-file-contents
     (expand-file-name relative (test-product-priority--root)))
    (buffer-string)))

(defun test-product-priority--quote (relative heading)
  "Return the first block quote after HEADING in RELATIVE."
  (with-temp-buffer
    (insert (test-product-priority--contents relative))
    (goto-char (point-min))
    (should (search-forward heading nil t))
    (should (re-search-forward "^> " nil t))
    (beginning-of-line)
    (let (lines)
      (while (looking-at "^> ?\\(.*\\)$")
        (push (match-string-no-properties 1) lines)
        (forward-line 1))
      (string-join (nreverse lines) "\n"))))

(ert-deftest test-product-priority-keeps-p1-p2-goal-identical ()
  "The product Goal remains byte-identical in its Spec and active plan."
  (should
   (equal
    (test-product-priority--quote
     "specs/0042-phase-one-conversational-coding-readiness.md"
     "## Canonical Product Goal")
    (test-product-priority--quote
     ".agents/10-active/programming-capability-reliability-plan.md"
     "### 1.2 产品优先级与固定目标"))))

(ert-deftest test-product-priority-keeps-current-p1-goal-identical ()
  "The complete current P1 Goal remains identical in its Spec and active plan."
  (should
   (equal
    (test-product-priority--quote
     "specs/0042-phase-one-conversational-coding-readiness.md"
     "## Current P1 Production Goal")
    (test-product-priority--quote
     ".agents/10-active/programming-capability-reliability-plan.md"
     "当前 Goal 负责完整关闭 P1"))))

(ert-deftest test-product-priority-keeps-timer-wait-and-callback-contract ()
  "P1 timers suspend tasks or dispatch durable callbacks without blocking Emacs."
  (let ((reliability (test-product-priority--contents
                      "specs/0038-real-session-execution-reliability.md"))
        (readiness (test-product-priority--contents
                    "specs/0042-phase-one-conversational-coding-readiness.md")))
    (dolist (required '("Timer continuation modes"
                        "`await` blocks the owning Agent task/run continuation"
                        "`callback` records a typed continuation descriptor"
                        "stale Emacs callbacks are ignored" "idempotent"
                        "overdue timer" "clock discontinuity"))
      (should (string-match-p (regexp-quote required) reliability)))
    (dolist (required '("timer/waiter" "不阻塞 Emacs 主循环"
                        "持久事件和幂等 continuation" "回调失败都可追溯"))
      (should (string-match-p (regexp-quote required) readiness)))))

(ert-deftest test-product-priority-keeps-p1-composed-acceptance ()
  "P1 remains an end-to-end product gate, not a list of APIs."
  (let ((text (test-product-priority--contents
               "specs/0042-phase-one-conversational-coding-readiness.md")))
    (dolist (required '("Priority: P1" "Ordinary Coding Journey"
                        "No silent failure" "No final-thinking stall"
                        "No outside rescue in acceptance" "Failure Corpus"
                        "P1.1" "P1.5" "five of five times"
                        "non-blocking cross-provider comparison"))
      (should (string-match-p (regexp-quote required) text)))))

(ert-deftest test-product-priority-separates-complete-active-and-planned ()
  "The P1 Spec does not collapse foundation, foreground and future work."
  (let ((text (test-product-priority--contents
               "specs/0042-phase-one-conversational-coding-readiness.md")))
    (dolist (required '("M0-M19" "M20" "M21" "implemented"
                        "M22" "complete" "M23" "M24" "M25" "M26"
                        "P1.5 acceptance is closed"
                        "M27 Roadmap" "accepted design, runtime planned"))
      (should (string-match-p (regexp-quote required) text)))))

(ert-deftest test-product-priority-keeps-p1-closure-authorities-consistent ()
  "Current authorities close P1 without representing deferred Kimi as passed."
  (dolist (relative
           '("specs/0042-phase-one-conversational-coding-readiness.md"
             ".agents/00-entry/current.md"
             ".agents/10-active/focus.md"
             ".agents/10-active/stage-plan.md"
             ".agents/10-active/handoff.md"
             ".agents/30-records/logs/audit-2026-09-10-p1-completion.md"
             ".agents/30-records/logs/report-2026-09-10-p1-final-acceptance.md"))
    (let ((text (test-product-priority--contents relative)))
      (should (string-match-p (regexp-quote "P1") text))
      (should (string-match-p (regexp-quote "Kimi") text))
      (should (string-match-p (regexp-quote "0/5") text))
      (should-not (string-match-p
                   (regexp-quote "Spec 042 still requires Kimi") text))
      (should-not (string-match-p
                   (regexp-quote "P1 remains open") text)))))

(ert-deftest test-product-priority-keeps-roadmap-layering-and-recovery ()
  "Roadmap remains above existing owners and has executable recovery gates."
  (let ((text (test-product-priority--contents "specs/0043-roadmap-mode.md")))
    (dolist (required '("Priority: P2" "Roadmap" "Goal" "Work plan / TODO"
                        "Runtime task" "Requirement Admission"
                        "Adaptive Planning" "current horizon"
                        "survives two compactions"
                        "restarts with identical"
                        "No Fast Acceptance Claim"
                        "Domain Authority And Storage"
                        "append-only transition journal"
                        "needs-attention"
                        "che-roadmap-ref"
                        "Observability Contract"
                        "projection watermark"
                        "starts zero work"
                        "Longitudinal evidence"))
      (should (string-match-p (regexp-quote required) text)))
    (should (string-match-p
             "without making one prompt or one Agent run the owner"
             text))
    (dolist (required '("Validated Long-Running Use Case"
                        "at least 30 requirement additions"
                        "current slice" "source manifest"))
      (should (string-match-p (regexp-quote required) text)))))

(ert-deftest test-product-priority-roadmap-plan-is-staged-and-observable ()
  "M27 keeps deterministic stages separate from longitudinal qualification."
  (let ((text
         (test-product-priority--contents
          ".agents/10-active/roadmap-mode-plan.md")))
    (dolist (required '("M27.0: Design And Logging Freeze"
                        "M27.1: Pure Domain Kernel"
                        "M27.2: Authoritative Journal And Recovery"
                        "M27.3: Typed Owner References And Evidence"
                        "M27.4: Admission, Phase Slices And Next Goals"
                        "M27.5: Horizon, Budget And Replanning"
                        "M27.6: Bounded Context And Queries"
                        "M27.7: Public Operations And Native Views"
                        "M27.8: Composed Replay And Fault Injection"
                        "M27.9: Shadow And Longitudinal Use"
                        "Domain Journal" "Session Wire And Trace"
                        "Diagnostics" "Stage And Longitudinal Metrics"
                        "production-ready status is withheld"
                        "Copy-Ready Goal"))
      (should (string-match-p (regexp-quote required) text)))
    (should-not (string-match-p (regexp-quote "/Users/") text))))

(ert-deftest test-product-priority-keeps-new-p1-usability-contracts ()
  "New controls and settings stay with their existing runtime owners."
  (let ((intervention (test-product-priority--contents
                       "specs/0039-agent-run-intervention.md"))
        (shelf (test-product-priority--contents
                "specs/0026-input-work-shelf.md"))
        (settings (test-product-priority--contents
                   "specs/0047-user-personalization-and-agent-rule-settings.md")))
    (dolist (required '("Force-Stop Control" "same compare-and-swap stop operation"
                        "partial stop"))
      (should (string-match-p (regexp-quote required) intervention)))
    (dolist (required '("Context Provider" "Context N%" "usable model capacity"
                        "provider-reported usage as separate facts"))
      (should (string-match-p (regexp-quote required) shelf)))
    (dolist (required '("Two Different Contracts" "personalization"
                        "general Agent rules" "no duplicate prompt builder"))
      (should (string-match-p (regexp-quote required) settings)))))

(ert-deftest test-product-priority-defines-one-incorporate-mode ()
  "Accepted running-input design keeps one stage-aware Incorporate Mode."
  (let ((spec (test-product-priority--contents
               "specs/0010-send-while-running.md"))
        (concepts (test-product-priority--contents "docs/concepts.md")))
    (dolist (required '("纳入 / incorporate" "working -> summary"
                        "Successor Run" "不是模式切换"
                        "never changes into Queue"))
      (should
       (string-match-p
        (regexp-quote required)
        (concat spec "\n" concepts))))
    (should-not (string-match-p (regexp-quote "/send append") spec))
    (should-not (string-match-p (regexp-quote "steering") spec))))

(ert-deftest test-product-priority-keeps-computer-use-independent-and-exploratory ()
  "Computer control remains a separate unimplemented application boundary."
  (let ((text (test-product-priority--contents
               "specs/0048-independent-computer-use-app.md")))
    ;; The status vocabulary is the one `specs/0061-index.md` states; what this
    ;; test is about is that the record stays unimplemented and exploratory,
    ;; not the exact words after the keyword.
    (should (string-match-p "Status: planned" text))
    (dolist (required '("exploratory design record"
                        "separate application and runtime"
                        "No implementation" "typed validation"
                        "immediate force stop"))
      (should (string-match-p (regexp-quote required) text)))))

(ert-deftest test-product-priority-keeps-multi-session-transfer-governed ()
  "Multi-session delegation covers handoff without widening authority."
  (let ((text (test-product-priority--contents
               "specs/0049-multi-session-delegation-and-transfer.md")))
    (dolist (required '("Discovery And Communication" "Child-Session Delegation"
                        "Continuation Capsule" "token-budget exhaustion"
                        "Relationship-Based Authorization" "Task transfer"
                        "Task split" "cross-machine" "exactly one mutation owner"
                        "implementation deferred until P1 acceptance"))
      (should (string-match-p (regexp-quote required) text)))))

(ert-deftest test-product-priority-keeps-mode-and-composition-boundaries ()
  "Discussion and composite views cannot widen or merge authority."
  (let ((modes (test-product-priority--contents
                "specs/0044-session-modes-and-discussion-export.md"))
        (views (test-product-priority--contents
                "specs/0045-message-relations-and-composite-session-views.md")))
    (dolist (required '("discussion" "no filesystem/process/network mutation"
                        "change mode" "clone into mode" "client-runtime"))
      (should (string-match-p (regexp-quote required) modes)))
    (dolist (required '("reply-to" "Composite View" "Session Merge"
                        "Session Split" "Source sessions remain unchanged"))
      (should (string-match-p (regexp-quote required) views)))))

(ert-deftest test-product-priority-keeps-budget-and-long-paste-contracts ()
  "Existing owners retain budget, resident and long-paste requirements."
  (let ((context (test-product-priority--contents
                  "specs/0021-structured-work-context.md"))
        (content (test-product-priority--contents
                  "specs/0017-multimodal-content.md")))
    (dolist (required '("step budget" "context budget" "chat:resident"
                        "chat:end" "protected-max-ratio"
                        "immutable structured snapshot"))
      (should (string-match-p (regexp-quote required) context)))
    (dolist (required '("Long Paste As A Text Artifact"
                        "che-paste-as-file" "text/plain" "undo restores"))
      (should (string-match-p (regexp-quote required) content)))))

(ert-deftest test-product-priority-new-docs-keep-project-boundaries ()
  "New design docs contain no local absolute path."
  (dolist (relative
           '("specs/0042-phase-one-conversational-coding-readiness.md"
             "specs/0043-roadmap-mode.md"
             "specs/0044-session-modes-and-discussion-export.md"
             "specs/0045-message-relations-and-composite-session-views.md"
             "specs/0046-product-capability-horizon.md"
             "specs/0047-user-personalization-and-agent-rule-settings.md"
             "specs/0048-independent-computer-use-app.md"
             "specs/0049-multi-session-delegation-and-transfer.md"
             ".agents/20-reference/decisions/0034-phase-one-before-roadmap.md"
             ".agents/30-records/logs/stage-2026-09-07-product-priorities-and-roadmap-specs.md"
             ".agents/30-records/logs/stage-2026-09-07-p1-rebaseline-and-roadmap-lessons.md"))
    (let ((text (test-product-priority--contents relative)))
      (should-not (string-match-p (regexp-quote "/Users/") text)))))

(provide 'test-product-priority-and-roadmap-docs)
;;; test-product-priority-and-roadmap-docs.el ends here
