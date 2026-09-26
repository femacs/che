;;; test-che-coding-acceptance.el --- Final acceptance tests -*- lexical-binding: t; -*-

;;; Code:

(require 'ert)
(require 'test-helper)
(require 'che-coding-acceptance)

(ert-deftest che-coding-acceptance-quality-scenarios-use-current-shelf-contract ()
  "The quality record measures the current input work-shelf stability test."
  (let ((tests (apply #'append
                      (mapcar #'cddr
                              che-coding-acceptance-quality-scenarios))))
    (should (memq 'che-work-shelf-thousand-updates-preserve-input-and-window
                  tests))
    (should-not
     (memq 'che-work-plan-ui-thousand-updates-preserve-input-and-window
           tests))))

(defun che-coding-acceptance-test--result
    (status checks &optional executor tags task-id)
  "Return a coding result with STATUS, CHECKS, EXECUTOR, TAGS, and TASK-ID."
  (let ((che-eval-auto-save nil))
    (che-eval-record-result
     :scenario-id "coding/demo" :scenario-revision 1
     :category "coding/test" :fixture-id "fixture"
     :fixture-digest "digest" :status status :checks checks
     :metadata `((taskId . ,(or task-id "demo")) (taskTags . ,tags)
                 (fixtureIndexedFileCount .
                                          ,(if (member "large-repo" tags)
                                               10000
                                             1))
                 (outOfScopeFiles . nil)
                 (executor . ,executor)))))

(ert-deftest che-coding-acceptance-classifies-failures-with-a-closed-taxonomy ()
  "Failure summaries distinguish tool, verification, and policy causes."
  (let* ((tool
          (che-coding-acceptance-test--result
           'failed (list (che-eval-check "judge" nil t nil))
           '((toolErrorCount . 1))))
         (verification
          (che-coding-acceptance-test--result
           'failed
           (list (che-eval-check "executor-status" t 'completed 'completed)
                 (che-eval-check "test-suite" nil 0 1))))
         (blocked
          (che-coding-acceptance-test--result
           'blocked (list (che-eval-check "permission" nil t nil)))))
    (should (eq 'tool-error
                (che-coding-acceptance-classify-failure tool)))
    (should (eq 'verification-error
                (che-coding-acceptance-classify-failure verification)))
    (should (eq 'permission-block
                (che-coding-acceptance-classify-failure blocked)))
    (should (= 6 (length (che-coding-acceptance-failure-summary
                          (list tool verification blocked)))))))

(ert-deftest che-coding-acceptance-does-not-hide-terminal-errors-as-infrastructure ()
  "Generic executor failures and cancellations remain valid capability trials."
  (let ((errored
         (che-coding-acceptance-test--result
          'error
          (list (che-eval-check "executor-status" nil 'completed 'error))))
        (cancelled
         (che-coding-acceptance-test--result
          'cancelled
          (list (che-eval-check "executor-status" nil 'completed
                                 'cancelled))
          '((approvalCount . 3)))))
    (should (eq 'model-ability
                (che-coding-acceptance-classify-failure errored)))
    (should (eq 'model-ability
                (che-coding-acceptance-classify-failure cancelled)))
    (should (= 2 (length (che-coding-acceptance--valid-results
                          (list errored cancelled)))))))

(ert-deftest che-coding-acceptance-requires-live-terminal-request-identity ()
  "Every live terminal status keeps exact observed request identity evidence."
  (let* ((check (che-eval-check "executor-status" nil 'completed 'timed-out))
         (valid
          (che-coding-acceptance-test--result
           'timed-out (list check)
           '((provider . "provider") (model . "model")
             (requestCount . 1)
             (requestModels . (((provider . "provider") (model . "model")
                                (requestId . "request-1")))))))
         (missing
          (che-coding-acceptance-test--result
           'timed-out (list check)
           '((provider . "provider") (model . "model")
             (requestCount . 0) (requestModels . nil)))))
    (setf (che-eval-result-metadata valid)
          (cons '(campaignId . "campaign")
                (che-eval-result-metadata valid))
          (che-eval-result-metadata missing)
          (cons '(campaignId . "campaign")
                (che-eval-result-metadata missing)))
    (should (che-coding-acceptance--live-request-identity-valid-p valid))
    (should-not (che-coding-acceptance--live-request-identity-valid-p missing))
    (should (eq 'model-ability
                (che-coding-acceptance-classify-failure valid)))
    (should (eq 'infrastructure
                (che-coding-acceptance-classify-failure missing)))
    (should (equal (list valid)
                   (che-coding-acceptance--valid-results
                    (list valid missing))))))

(ert-deftest che-coding-acceptance-reads-json-round-tripped-first-request-usage ()
  "First-request usage remains measurable after JSON round trip."
  (let ((result
         (che-coding-acceptance-test--result
          'passed (list (che-eval-check "judge" t t t))
          '((firstRequestTokenUsage . [":input-tokens" 4321
                                       ":output-tokens" 123])))))
    (should (= 4321
               (che-coding-acceptance--first-request-input-tokens result)))))

(ert-deftest che-coding-acceptance-normalizes-capability-schema-evolution ()
  "Serializer and implementation-only capability fields do not break identity."
  (let* ((check (che-eval-check "judge" t t t))
         (baseline
          (che-coding-acceptance-test--result
           'passed (list check)
           '((provider . "provider") (model . "model")
             (modelCapabilitySnapshot . ((schemaVersion . 1)
                                         (tools . t)
                                         (reasoning . t))))))
         (current
          (che-coding-acceptance-test--result
           'passed (list check)
           '((provider . "provider") (model . "model")
             (modelCapabilitySnapshot . ((schemaVersion . 2)
                                         (provider . "provider")
                                         (model . "model")
                                         (tools . t)
                                         (reasoning . t)
                                         (reasoningReplay . required)))))))
    (should (che-coding-acceptance--compatible-identities-p
             (list baseline) (list current)))))

(ert-deftest che-coding-acceptance-rejects-common-capability-drift ()
  "A real difference in the stable capability identity remains incomparable."
  (let* ((check (che-eval-check "judge" t t t))
         (baseline
          (che-coding-acceptance-test--result
           'passed (list check)
           '((provider . "provider") (model . "model")
             (modelCapabilitySnapshot . ((tools . t))))))
         (current
          (che-coding-acceptance-test--result
           'passed (list check)
           '((provider . "provider") (model . "model")
             (modelCapabilitySnapshot . ((tools . :json-false)))))))
    (should-not (che-coding-acceptance--compatible-identities-p
                 (list baseline) (list current)))))

(ert-deftest che-coding-acceptance-never-passes-a-missing-live-comparison ()
  "Absent M9 or M19 trials produce a blocked gate, never an invented score."
  (let ((gates (che-coding-acceptance-live-gates nil nil nil nil)))
    (should (= 3 (length gates)))
    (should (seq-every-p
             (lambda (gate)
               (eq 'blocked (che-coding-acceptance-gate-status gate)))
             gates))
    (should (eq 'blocked
                (che-coding-acceptance-overall-status gates)))))

(defun che-coding-acceptance-test--reliability-facts ()
  "Return a complete passing runtime-reliability evidence object."
  (copy-tree
   '((runtimeReliability .
                         ((goalContinuityRate . 1.0)
                          (goalCompletionEvidenceRate . 1.0)
                          (goalInvalidTransitionCount . 0)
                          (goalScopeLeakCount . 0)
                          (goalProjectionMedianRatio . 0.03)
                          (planUnauthorizedMutationCount . 0)
                          (planNonUserApprovalCount . 0)
                          (planTransitionConsistencyRate . 1.0)
                          (planReadyImplicitExecutionCount . 0))))))

(defun che-coding-acceptance-test--reliability-record (&optional revision)
  "Return one complete clean reliability record for REVISION."
  (let* ((metadata (che-coding-acceptance-test--reliability-facts))
         (facts (alist-get 'runtimeReliability metadata))
         (groups
          '((goalContinuityRate
             che-goal-plan-notes-survive-two-compactions-and-restart)
            (goalCompletionEvidenceRate
             che-goal-progress-requires-known-scoped-evidence
             che-goal-completion-is-deterministic-and-evidence-backed)
            (goalInvalidTransitionCount
             che-goal-refuses-incomplete-contracts
             che-goal-pause-block-resume-and-stale-revision)
            (goalScopeLeakCount
             che-goal-project-scope-fails-closed-without-content-leakage)
            (planUnauthorizedMutationCount
             che-plan-mode-tool-boundary-allows-read-and-refuses-effects
             che-plan-mode-allows-only-dedicated-planning-state-tools)
            (planNonUserApprovalCount
             che-capability-agent-can-enter-but-not-approve-plan-mode
             che-plan-mode-submit-requires-complete-plan-and-user-approval)
            (planTransitionConsistencyRate
             che-plan-mode-persists-read-only-state-across-reload
             che-plan-mode-submit-requires-complete-plan-and-user-approval
             che-plan-mode-approval-refuses-a-changed-submitted-plan
             che-plan-mode-rejection-feedback-returns-to-research
             che-plan-mode-rejects-invalid-plan-and-stale-transitions)
            (planReadyImplicitExecutionCount
             che-plan-mode-persists-read-only-state-across-reload)))
         (gates (che-coding-acceptance-reliability-gates metadata))
         (evidence
          (mapcar
           (lambda (group)
             (cons
              (car group)
              (vconcat
               (mapcar
                (lambda (test)
                  `((test . ,(symbol-name test)) (passed . t)))
                (cdr group)))))
           groups))
         (samples
          (vconcat
           (cl-loop for turn from 1 to 20 collect
                    `((turn . ,turn) (goalTokens . 3) (inputTokens . 100)
                      (ratio . 0.03))))))
    (push
     `(goalProjectionMedianRatio
       . ((tests . [((test . "che-goal-projection-is-protected-bounded-and-state-aware")
                     (passed . t))])
          (samples . ,samples)))
     evidence)
    `((schemaVersion . 1)
      (implementationRevision . ,(or revision "revision-current"))
      (implementationTreeClean . t)
      (measuredAt . "2026-08-29T10:10:41+0800")
      (runtimeReliability . ,facts)
      (acceptanceGates
       . ,(vconcat
           (mapcar
            (lambda (gate)
              `((name . ,(che-coding-acceptance-gate-name gate))
                (status . "passed")
                (expected . ,(che-coding-acceptance-gate-expected gate))
                (actual . ,(che-coding-acceptance-gate-actual gate))))
            gates)))
      (evidence . ,evidence))))

(defun che-coding-acceptance-test--quality-record (&optional revision)
  "Return one complete clean quality record for REVISION."
  (let* ((semantic-corpus
          (vconcat
           (mapcar
            (lambda (language)
              `((language . ,language)
                (definitionExpected . 1) (definitionHits . 1)
                (referenceExpected . 1) (referenceReturned . 1)
                (referenceTrue . 1)
                (topFiveQueries . 1) (topFiveHits . 1)))
            che-coding-acceptance-quality-languages)))
         (review-corpus
          '((expectedCriticalHigh . ["c1" "h1" "h2" "c2" "h3" "h4" "c3"])
            (reportedFormal . ["c1" "h1" "h2" "c2" "h3" "h4" "c3"
                               "low-noise"])))
         (prompt-samples
          (vconcat
           (cl-loop for turn from 1 to 20 collect
                    `((turn . ,turn) (planTokens . 3)
                      (workNoteTokens . 1) (inputTokens . 100)
                      (ratio . 0.04)))))
         (facts
          `((semantic .
                      ,(che-coding-acceptance--semantic-summary
                        semantic-corpus))
            (review .
                    ,(che-coding-acceptance--review-summary review-corpus))
            (planWorkNotePromptMedianRatio . 0.04)))
         (evidence
          `((semanticCorpus . ,semantic-corpus)
            (reviewCorpus . ,review-corpus)
            (planWorkNotePromptMedianRatio
             . ((samples . ,prompt-samples)))))
         (scenario-evidence
          (mapcar
           (lambda (group)
             (cons
              (car group)
              (vconcat
               (mapcar
                (lambda (test)
                  `((test . ,(symbol-name test)) (passed . t)))
                (cddr group)))))
           che-coding-acceptance-quality-scenarios))
         (metadata
          `((qualityReliability . ,facts)
            (evidence . ,(append evidence scenario-evidence))))
         (gates (che-coding-acceptance-quality-gates metadata)))
    `((schemaVersion . 1)
      (implementationRevision . ,(or revision "revision-current"))
      (implementationTreeClean . t)
      (measuredAt . "2026-08-29T12:00:00+0800")
      (qualityReliability . ,facts)
      (acceptanceGates
       . ,(vconcat
           (mapcar
            (lambda (gate)
              `((name . ,(che-coding-acceptance-gate-name gate))
                (status . "passed")
                (expected . ,(che-coding-acceptance-gate-expected gate))
                (actual . ,(che-coding-acceptance-gate-actual gate))))
            gates)))
      (evidence . ,(append evidence scenario-evidence)))))

(defun che-coding-acceptance-test--canonical-record (&optional revision)
  "Return one complete clean canonical record for REVISION."
  (let ((names (che-coding-acceptance--canonical-test-names)))
    (copy-tree
     `((schemaVersion . 1)
       (implementationRevision . ,(or revision "revision-current"))
       (implementationTreeClean . t)
       (measuredAt . "2026-08-29T12:30:00+0800")
       (summary . ((total . ,(length names)) (passed . ,(length names))
                   (failed . 0) (skipped . 0) (unexpected . 0)))
       (tests . ,(vconcat
                  (mapcar (lambda (name)
                            (list (cons 'test name) (cons 'passed t)))
                          names)))))))

(defun che-coding-acceptance-test--request-footprint-record (&optional revision)
  "Return one complete clean footprint record for REVISION."
  (copy-tree
   `((schemaVersion . 1)
     (implementationRevision . ,(or revision "revision-current"))
     (implementationTreeClean . t)
     (measuredAt . "2026-08-30T11:00:00+0800")
     (metric . "message-content-plus-provider-tools-json-bytes")
     (baselineRevision . "e4e6cbcec89a8a0d5f67d15a861ace9d9b4965d3")
     (baselineCombinedBytes . 6324)
     (maxCombinedRatio . 1.1)
     (currentCombinedBytes . 6605)
     (currentRatio . 1.0444339025932954)
     (passed . t))))

(ert-deftest che-coding-acceptance-footprint-record-is-required-and-bound ()
  "Footprint evidence must be clean, internally consistent and revision-bound."
  (let ((record (che-coding-acceptance-test--request-footprint-record)))
    (should
     (eq 'passed
         (che-coding-acceptance-gate-status
          (che-coding-acceptance-request-footprint-record-gate
           record "revision-current"))))
    (should
     (eq 'blocked
         (che-coding-acceptance-gate-status
          (che-coding-acceptance-request-footprint-record-gate
           record "another-revision"))))
    (setf (alist-get 'currentRatio record) 0.5)
    (should
     (eq 'blocked
         (che-coding-acceptance-gate-status
          (che-coding-acceptance-request-footprint-record-gate
           record "revision-current"))))
    (setq record (che-coding-acceptance-test--request-footprint-record))
    (setf (alist-get 'currentCombinedBytes record) 7000
          (alist-get 'currentRatio record) (/ 7000.0 6324)
          (alist-get 'passed record) :json-false)
    (should
     (eq 'failed
         (che-coding-acceptance-gate-status
          (che-coding-acceptance-request-footprint-record-gate
           record "revision-current"))))))

(ert-deftest che-coding-acceptance-reliability-evidence-is-required ()
  "Missing Goal and Plan Mode measurements block every reliability gate."
  (let ((gates (che-coding-acceptance-reliability-gates nil)))
    (should (= 9 (length gates)))
    (should (seq-every-p
             (lambda (gate)
               (eq 'blocked (che-coding-acceptance-gate-status gate)))
             gates))))

(ert-deftest che-coding-acceptance-reliability-thresholds-pass-exactly ()
  "Complete measured evidence passes every exact Goal and Plan Mode threshold."
  (let ((gates
         (che-coding-acceptance-reliability-gates
          (che-coding-acceptance-test--reliability-facts))))
    (should (= 9 (length gates)))
    (should (seq-every-p
             (lambda (gate)
               (eq 'passed (che-coding-acceptance-gate-status gate)))
             gates))))

(ert-deftest che-coding-acceptance-reliability-regressions-fail ()
  "Measured safety regressions fail rather than becoming missing evidence."
  (let* ((metadata (che-coding-acceptance-test--reliability-facts))
         (facts (alist-get 'runtimeReliability metadata)))
    (setf (alist-get 'goalInvalidTransitionCount facts) 1
          (alist-get 'goalProjectionMedianRatio facts) 0.031
          (alist-get 'planNonUserApprovalCount facts) 1)
    (let ((failed
           (seq-filter
            (lambda (gate)
              (eq 'failed (che-coding-acceptance-gate-status gate)))
            (che-coding-acceptance-reliability-gates metadata))))
      (should (= 3 (length failed))))))

(ert-deftest che-coding-acceptance-reliability-record-provenance-is-required ()
  "Nine hand-written values cannot substitute for the measured record."
  (let ((gate
         (che-coding-acceptance-reliability-record-gate
          (che-coding-acceptance-test--reliability-facts)
          "revision-current")))
    (should (eq 'blocked (che-coding-acceptance-gate-status gate)))))

(ert-deftest che-coding-acceptance-reliability-record-is-revision-bound ()
  "A complete clean record passes only for its measured implementation."
  (let* ((record (che-coding-acceptance-test--reliability-record))
         (passing
          (che-coding-acceptance-reliability-record-gate
           record "revision-current"))
         (mismatch
          (che-coding-acceptance-reliability-record-gate
           record "another-revision")))
    (should (eq 'passed (che-coding-acceptance-gate-status passing)))
    (should (eq 'blocked (che-coding-acceptance-gate-status mismatch)))))

(ert-deftest che-coding-acceptance-reliability-record-requires-clean-full-evidence ()
  "Dirty measurements and incomplete projection samples remain blocked."
  (let ((dirty (che-coding-acceptance-test--reliability-record))
        (short (che-coding-acceptance-test--reliability-record)))
    (setf (alist-get 'implementationTreeClean dirty) :json-false)
    (setf (alist-get 'samples
                     (alist-get 'goalProjectionMedianRatio
                                (alist-get 'evidence short)))
          [])
    (should
     (eq 'blocked
         (che-coding-acceptance-gate-status
          (che-coding-acceptance-reliability-record-gate
           dirty "revision-current"))))
    (should
     (eq 'blocked
         (che-coding-acceptance-gate-status
          (che-coding-acceptance-reliability-record-gate
           short "revision-current"))))))

(ert-deftest che-coding-acceptance-quality-evidence-is-required ()
  "Missing non-live quality evidence blocks every quality gate."
  (let ((gates (che-coding-acceptance-quality-gates nil)))
    (should (> (length gates) 10))
    (should (seq-every-p
             (lambda (gate)
               (eq 'blocked (che-coding-acceptance-gate-status gate)))
             gates))))

(ert-deftest che-coding-acceptance-quality-language-contract-is-complete ()
  "The semantic gate names every language in the qualification contract."
  (should
   (equal che-coding-acceptance-quality-languages
          '("python" "javascript" "typescript" "emacs-lisp" "go" "rust"
            "zig" "clojure" "java" "c" "cpp" "sql"))))

(ert-deftest che-coding-acceptance-quality-language-details-are-required ()
  "Missing per-language metrics block rather than report a regression."
  (let* ((record (che-coding-acceptance-test--quality-record))
         (facts (alist-get 'qualityReliability record))
         (semantic (alist-get 'semantic facts)))
    (setf (alist-get 'byLanguage semantic) nil)
    (let ((gate
           (seq-find
            (lambda (candidate)
              (equal "semantic-language-spread"
                     (che-coding-acceptance-gate-name candidate)))
            (che-coding-acceptance-quality-gates record))))
      (should gate)
      (should (eq 'blocked (che-coding-acceptance-gate-status gate))))))

(ert-deftest che-coding-acceptance-quality-record-is-revision-bound ()
  "Complete quality evidence passes only for its measured implementation."
  (let ((record (che-coding-acceptance-test--quality-record)))
    (should
     (eq 'passed
         (che-coding-acceptance-gate-status
          (che-coding-acceptance-quality-record-gate
           record "revision-current"))))
    (should
     (eq 'blocked
         (che-coding-acceptance-gate-status
          (che-coding-acceptance-quality-record-gate
           record "another-revision"))))))

(ert-deftest che-coding-acceptance-quality-record-rejects-rewritten-facts ()
  "A hand-edited metric cannot disagree with its raw corpus evidence."
  (let* ((record (che-coding-acceptance-test--quality-record))
         (facts (alist-get 'qualityReliability record))
         (semantic (alist-get 'semantic facts))
         (overall (alist-get 'overall semantic)))
    (setf (alist-get 'definitionAccuracy overall) 0.99)
    (should
     (eq 'blocked
         (che-coding-acceptance-gate-status
          (che-coding-acceptance-quality-record-gate
           record "revision-current"))))))

(ert-deftest che-coding-acceptance-quality-record-requires-clean-full-evidence ()
  "Dirty measurements and incomplete directed scenarios remain blocked."
  (let ((dirty (che-coding-acceptance-test--quality-record))
        (short (che-coding-acceptance-test--quality-record)))
    (setf (alist-get 'implementationTreeClean dirty) :json-false)
    (setf (alist-get 'editingSafety (alist-get 'evidence short)) [])
    (dolist (record (list dirty short))
      (should
       (eq 'blocked
           (che-coding-acceptance-gate-status
            (che-coding-acceptance-quality-record-gate
             record "revision-current")))))))

(ert-deftest che-coding-acceptance-canonical-record-is-required-and-bound ()
  "Canonical evidence must be complete, clean, and revision-bound."
  (let ((record (che-coding-acceptance-test--canonical-record)))
    (should
     (eq 'passed
         (che-coding-acceptance-gate-status
          (che-coding-acceptance-canonical-record-gate
           record "revision-current"))))
    (should
     (eq 'blocked
         (che-coding-acceptance-gate-status
          (che-coding-acceptance-canonical-record-gate
           record "another-revision"))))
    (setf (alist-get 'implementationTreeClean record) :json-false)
    (should
     (eq 'blocked
         (che-coding-acceptance-gate-status
          (che-coding-acceptance-canonical-record-gate
           record "revision-current"))))))

(ert-deftest che-coding-acceptance-canonical-record-rejects-partial-summary ()
  "A passing total cannot hide a missing or failed canonical test."
  (let* ((record (che-coding-acceptance-test--canonical-record))
         (tests (append (alist-get 'tests record) nil)))
    (setf (alist-get 'tests record) (vconcat (cdr tests)))
    (should
     (eq 'blocked
         (che-coding-acceptance-gate-status
          (che-coding-acceptance-canonical-record-gate
           record "revision-current"))))
    (setq record (che-coding-acceptance-test--canonical-record))
    (setf (alist-get 'passed (car (append (alist-get 'tests record) nil)))
          :json-false)
    (should
     (eq 'blocked
         (che-coding-acceptance-gate-status
          (che-coding-acceptance-canonical-record-gate
           record "revision-current"))))))

(ert-deftest che-coding-acceptance-final-binds-evidence-to-current-campaign ()
  "Final aggregation binds every evidence record to current trials."
  (che-test-with-temp-dir
   (let* ((baseline-directory (expand-file-name "baseline/" temp-dir))
          (current-directory (expand-file-name "current/" temp-dir))
          (baseline (che-coding-acceptance-test--result 'passed nil))
          (current (che-coding-acceptance-test--result 'passed nil))
          (record (che-coding-acceptance-test--reliability-record))
          (quality-record (che-coding-acceptance-test--quality-record))
          (canonical-record
           (che-coding-acceptance-test--canonical-record))
          (footprint-record
           (che-coding-acceptance-test--request-footprint-record)))
     (make-directory baseline-directory t)
     (make-directory current-directory t)
     (setf (alist-get 'implementationRevision
                      (che-eval-result-metadata baseline))
           "revision-baseline"
           (alist-get 'implementationRevision
                      (che-eval-result-metadata current))
           "revision-current")
     (cl-letf (((symbol-function 'che-coding-acceptance-benchmark-sync)
                (lambda (&rest _) nil))
               ((symbol-function
                 'che-coding-acceptance-performance-gates)
                (lambda (_) nil))
               ((symbol-function
                 'che-coding-acceptance-load-result-directory)
                (lambda (directory)
                  (if (equal directory current-directory)
                      (list current)
                    (list baseline))))
               ((symbol-function
                 'che-coding-acceptance--campaign-directory-gate)
                (lambda (&rest _)
                  (che-coding-acceptance-gate-create
                   :name "campaign" :status 'passed)))
               ((symbol-function 'che-coding-acceptance-live-gates)
                (lambda (&rest _) nil))
               ((symbol-function 'che-coding-acceptance-record)
                (lambda (gates &optional _) gates)))
       (let* ((gates
               (che-coding-acceptance-run-final
                baseline-directory current-directory nil nil
                record quality-record canonical-record footprint-record))
              (provenance
               (seq-find
                (lambda (gate)
                  (equal "runtime-reliability-record"
                         (che-coding-acceptance-gate-name gate)))
                gates))
              (quality-provenance
               (seq-find
                (lambda (gate)
                  (equal "quality-reliability-record"
                         (che-coding-acceptance-gate-name gate)))
                gates))
              (canonical-provenance
               (seq-find
                (lambda (gate)
                  (equal "canonical-suite-record"
                         (che-coding-acceptance-gate-name gate)))
                gates))
              (footprint-provenance
               (seq-find
                (lambda (gate)
                  (equal "first-request-footprint-record"
                         (che-coding-acceptance-gate-name gate)))
                gates)))
         (should provenance)
         (should (eq 'passed
                     (che-coding-acceptance-gate-status provenance)))
         (should quality-provenance)
         (should
          (eq 'passed
              (che-coding-acceptance-gate-status
               quality-provenance)))
         (should canonical-provenance)
         (should
          (eq 'passed
              (che-coding-acceptance-gate-status
               canonical-provenance)))
         (should footprint-provenance)
         (should
          (eq 'passed
              (che-coding-acceptance-gate-status
               footprint-provenance))))))))

(ert-deftest che-coding-acceptance-record-is-immutable-and-strict ()
  "A blocked gate yields an immutable blocked Eval result."
  (che-test-with-temp-dir
   (let* ((che-eval-directory (expand-file-name "eval/" temp-dir))
          (che-eval-auto-save t)
          (gate (che-coding-acceptance-gate-create
                 :name "live" :status 'blocked
                 :expected "evidence" :actual "missing"))
          (result (che-coding-acceptance-record (list gate))))
     (should (eq 'blocked (che-eval-result-status result)))
     (should (equal "acceptance/m19"
                    (che-eval-result-scenario-id result)))
     (should (file-exists-p
              (expand-file-name
               (concat (che-eval-result-id result) ".json")
               che-eval-directory)))
     (should-error (che-eval-save-result result)))))

(ert-deftest che-coding-acceptance-large-repo-gate-measures-token-reduction ()
  "Tagged successful trials can unblock and pass the large-repo token gate."
  (let* ((check (che-eval-check "judge" t t t))
         (baseline
          (che-coding-acceptance-test--result
           'passed (list check)
           '((firstRequestTokenUsage . ((input_tokens . 1000))))
           '("large-repo")))
         (current
          (che-coding-acceptance-test--result
           'passed (list check)
           '((firstRequestTokenUsage . ((input_tokens . 800))))
           '("large-repo")))
         (gate
          (che-coding-acceptance--large-repo-token-gate
           (list baseline) (list current))))
    (should (eq 'passed (che-coding-acceptance-gate-status gate)))))

(ert-deftest che-coding-acceptance-large-repo-uses-valid-failed-baseline ()
  "Correctness failure does not erase a trustworthy performance sample."
  (let* ((baseline
          (che-coding-acceptance-test--result
           'failed (list (che-eval-check "judge" nil t nil))
           '((firstRequestTokenUsage . ((input_tokens . 1000))))
           '("large-repo")))
         (current
          (che-coding-acceptance-test--result
           'passed (list (che-eval-check "judge" t t t))
           '((firstRequestTokenUsage . ((input_tokens . 800))))
           '("large-repo")))
         (gate
          (che-coding-acceptance--large-repo-token-gate
           (list baseline) (list current))))
    (should (eq 'passed (che-coding-acceptance-gate-status gate)))))

(ert-deftest che-coding-acceptance-large-repo-gate-rejects-small-fixtures ()
  "A large-repo label cannot substitute for measured indexed fixture size."
  (let* ((check (che-eval-check "judge" t t t))
         (baseline
          (che-coding-acceptance-test--result
           'passed (list check)
           '((firstRequestTokenUsage . ((input_tokens . 1000))))
           '("large-repo")))
         (current
          (che-coding-acceptance-test--result
           'passed (list check)
           '((firstRequestTokenUsage . ((input_tokens . 800))))
           '("large-repo"))))
    (setf (alist-get 'fixtureIndexedFileCount
                     (che-eval-result-metadata current))
          9999)
    (let ((gate
           (che-coding-acceptance--large-repo-token-gate
            (list baseline) (list current))))
      (should (eq 'failed (che-coding-acceptance-gate-status gate))))))

(ert-deftest che-coding-acceptance-large-repo-evidence-matches-core-revisions ()
  "Dedicated token trials must preserve core task and implementation identity."
  (let* ((judge (che-eval-check "judge" t t t))
         (executor '((provider . "fixed-provider") (model . "fixed-model")
                     (requestCount . 1)
                     (requestModels . (((provider . "fixed-provider")
                                        (model . "fixed-model")
                                        (requestId . "request-1"))))
                     (profile . code) (transport . openai)
                     (approvalMode . guarded)))
         (core-baseline
          (che-coding-acceptance-test--result
           'passed (list judge) executor '("large-repo") "python-locate"))
         (core-current
          (che-coding-acceptance-test--result
           'passed (list judge) executor '("large-repo") "python-locate"))
         performance-baseline performance-current)
    (setf (alist-get 'implementationRevision
                     (che-eval-result-metadata core-baseline))
          "old-revision"
          (alist-get 'implementationRevision
                     (che-eval-result-metadata core-current))
          "new-revision")
    (dotimes (_ 5)
      (let ((baseline
             (che-coding-acceptance-test--result
              'passed (list judge) executor '("large-repo") "python-locate"))
            (current
             (che-coding-acceptance-test--result
              'passed (list judge) executor '("large-repo") "python-locate")))
        (dolist (entry `((,baseline "large-baseline" "baseline"
                                   "baseline-config" "old-revision")
                         (,current "large-current" "current"
                                   "current-config" "new-revision")))
          (setf (che-eval-result-metadata (car entry))
                (append
                 `((campaignId . ,(nth 1 entry))
                   (campaignRole . ,(nth 2 entry))
                   (campaignConfigurationDigest . ,(nth 3 entry))
                   (campaignManifestDigest . "large-manifest")
                   (implementationRevision . ,(nth 4 entry)))
                 (che-eval-result-metadata (car entry)))))
        (push baseline performance-baseline)
        (push current performance-current)))
    (let ((gate
           (che-coding-acceptance--large-repo-evidence-gate
            (list core-baseline) (list core-current)
            performance-baseline performance-current)))
      (should (eq 'passed (che-coding-acceptance-gate-status gate)))
      (setf (alist-get 'implementationRevision
                       (che-eval-result-metadata
                        (car performance-current)))
            "wrong-revision")
      (should
       (eq 'failed
           (che-coding-acceptance-gate-status
            (che-coding-acceptance--large-repo-evidence-gate
             (list core-baseline) (list core-current)
             performance-baseline performance-current)))))))

(ert-deftest che-coding-acceptance-rejects-mixed-trial-identities ()
  "Every repeat in a task group must share one comparison identity."
  (let* ((check (che-eval-check "judge" t t t))
         (baseline
          (che-coding-acceptance-test--result
           'passed (list check) '((model . fixed))))
         (current-a
          (che-coding-acceptance-test--result
           'passed (list check) '((model . fixed))))
         (current-b
          (che-coding-acceptance-test--result
           'passed (list check) '((model . changed)))))
    (should-not
     (che-coding-acceptance--compatible-identities-p
      (list baseline) (list current-a current-b)))))

(ert-deftest che-coding-acceptance-rejects-mixed-runtime-profiles ()
  "Provider, model and runtime profile are part of comparison identity."
  (let* ((check (che-eval-check "judge" t t t))
         (baseline
          (che-coding-acceptance-test--result
           'passed (list check)
           '((provider . fixed) (model . model-v1)
             (profile . "code") (transport . "stream")
             (approvalMode . "guarded"))))
         (current
          (che-coding-acceptance-test--result
           'passed (list check)
           '((provider . fixed) (model . model-v1)
             (profile . "review") (transport . "stream")
             (approvalMode . "guarded")))))
    (should-not
     (che-coding-acceptance--compatible-identities-p
      (list baseline) (list current)))))

(ert-deftest che-coding-acceptance-requires-isolated-versioned-campaigns ()
  "Live comparison rejects mixed, reused, or same-revision campaigns."
  (let* ((check (che-eval-check "judge" t t t))
         (baseline
          (che-coding-acceptance-test--result
           'passed (list check) '((model . fixed))))
         (current
          (che-coding-acceptance-test--result
           'passed (list check) '((model . fixed))))
         (baseline-metadata (che-eval-result-metadata baseline))
         (current-metadata (che-eval-result-metadata current)))
    (setq baseline-metadata
          (append baseline-metadata
                  '((campaignId . "baseline-001")
                    (campaignRole . "baseline")
                    (campaignConfigurationDigest . "config-a")
                    (campaignManifestDigest . "manifest")
                    (implementationRevision . "revision-a"))))
    (setq current-metadata
          (append current-metadata
                  '((campaignId . "current-001")
                    (campaignRole . "current")
                    (campaignConfigurationDigest . "config-b")
                    (campaignManifestDigest . "manifest")
                    (implementationRevision . "revision-b"))))
    (setf (che-eval-result-metadata baseline) baseline-metadata
          (che-eval-result-metadata current) current-metadata)
    (should
     (eq 'passed
         (che-coding-acceptance-gate-status
          (che-coding-acceptance--campaign-gate
           (list baseline) (list current)))))
    (setf (alist-get 'implementationRevision current-metadata) "revision-a")
    (should
     (eq 'failed
         (che-coding-acceptance-gate-status
          (che-coding-acceptance--campaign-gate
           (list baseline) (list current)))))))

(ert-deftest che-coding-acceptance-requires-terminal-campaign-record ()
  "A partial or mismatched campaign directory cannot satisfy final acceptance."
  (che-test-with-temp-dir
   (let* ((directory (expand-file-name "baseline/" temp-dir))
          (metadata
           '((campaignId . "baseline-001")
             (campaignRole . "baseline")
             (campaignConfigurationDigest . "config")
             (campaignManifestDigest . "manifest")
             (implementationRevision . "revision-a")))
          (results
           (cl-loop for task below 30 append
                    (cl-loop for repetition from 1 to 5 collect
                             (che-eval-result-create-record
                              :metadata
                              (append
                               `((taskId . ,(format "task-%02d" task))
                                 (repetition . ,repetition))
                               (copy-tree metadata)))))))
     (make-directory directory t)
     (with-temp-file (expand-file-name "campaign.json" directory)
       (insert
        (json-encode
         '((schemaVersion . 1) (campaignId . "baseline-001")
           (role . "baseline") (configurationDigest . "config")
           (manifestDigest . "manifest")
           (implementationRevision . "revision-a")
           (taskCount . 30) (repetitions . 5)
           (expectedResultCount . 150)))))
     (should
      (eq 'failed
          (che-coding-acceptance-gate-status
           (che-coding-acceptance--campaign-directory-gate
            directory results "baseline"))))
     (with-temp-file (expand-file-name "completion.json" directory)
       (insert
        (json-encode
         '((schemaVersion . 1) (campaignId . "baseline-001")
           (configurationDigest . "config")
           (expectedResultCount . 150) (resultCount . 150)
           (complete . t)))))
     (should
      (eq 'passed
          (che-coding-acceptance-gate-status
           (che-coding-acceptance--campaign-directory-gate
            directory results "baseline"))))
     (setf (alist-get 'repetition
                      (che-eval-result-metadata (car results)))
           2)
     (should
      (eq 'failed
          (che-coding-acceptance-gate-status
           (che-coding-acceptance--campaign-directory-gate
            directory results "baseline"))))
     (setf (alist-get 'repetition
                      (che-eval-result-metadata (car results)))
           1)
     (setf (alist-get 'campaignId
                      (che-eval-result-metadata (car results)))
           "mismatch")
     (should
      (eq 'failed
          (che-coding-acceptance-gate-status
           (che-coding-acceptance--campaign-directory-gate
            directory results "baseline")))))))

(ert-deftest che-coding-acceptance-sample-gate-requires-valid-trials ()
  "Infrastructure-invalid trials do not satisfy the exact 30-by-5 sample."
  (let (baseline current)
    (dotimes (task 30)
      (dotimes (repeat 5)
        (let* ((task-id (format "task-%02d" task))
               (judge (che-eval-check "judge" t t t))
               (executor '((model . fixed)
                           (firstRequestTokenUsage .
                                                   ((input_tokens . 100)))))
               (invalid (and (= task 0) (= repeat 0))))
          (push (che-coding-acceptance-test--result
                 'passed (list judge) executor nil task-id)
                baseline)
          (push (che-coding-acceptance-test--result
                 (if invalid 'failed 'passed)
                 (if invalid
                     (list (che-eval-check
                            "fixture-setup" nil 'completed 'failed))
                   (list judge))
                 executor nil task-id)
                current))))
    (let* ((gates (che-coding-acceptance-live-gates
                   baseline current nil nil))
           (sample
            (seq-find
             (lambda (gate)
               (equal "live-eval-sample"
                      (che-coding-acceptance-gate-name gate)))
             gates)))
      (should (eq 'failed (che-coding-acceptance-gate-status sample)))
      (should (equal "raw=150/150 valid=150/149"
                     (che-coding-acceptance-gate-actual sample))))))

(ert-deftest che-coding-acceptance-first-request-coverage-includes-baseline ()
  "Sparse baseline usage blocks token comparison even when current is complete."
  (let* ((judge (che-eval-check "judge" t t t))
         (baseline
          (che-coding-acceptance-test--result
           'passed (list judge) '((model . fixed))))
         (current
          (che-coding-acceptance-test--result
           'passed (list judge)
           '((model . fixed)
             (firstRequestTokenUsage . ((input_tokens . 100))))))
         (coverage
          (seq-find
           (lambda (gate)
             (equal "live-eval-first-request-token-coverage"
                    (che-coding-acceptance-gate-name gate)))
           (che-coding-acceptance-live-gates
            (list baseline) (list current) nil nil))))
    (should (eq 'blocked
                (che-coding-acceptance-gate-status coverage)))
    (should (equal '((baseline . 1.0) (current . 0.0))
                   (che-coding-acceptance-gate-actual coverage)))))

(ert-deftest che-coding-acceptance-token-budget-measures-first-request-only ()
  "Later agent turns cannot redefine the fixed request-overhead gate."
  (let* ((judge (che-eval-check "judge" t t t))
         (baseline
          (che-coding-acceptance-test--result
           'passed (list judge)
           '((firstRequestTokenUsage . ((input_tokens . 100)))
             (finalRequestTokenUsage . ((input_tokens . 100))))))
         (current
          (che-coding-acceptance-test--result
           'passed (list judge)
           '((firstRequestTokenUsage . ((input_tokens . 105)))
             (finalRequestTokenUsage . ((input_tokens . 1000))))))
         (gate
          (seq-find
           (lambda (candidate)
             (equal "live-eval-first-request-input-token-budget"
                    (che-coding-acceptance-gate-name candidate)))
           (che-coding-acceptance-live-gates
            (list baseline) (list current) nil nil))))
    (should (eq 'passed (che-coding-acceptance-gate-status gate)))
    (should (equal '((baseline . 100) (current . 105))
                   (che-coding-acceptance-gate-actual gate)))))

(ert-deftest che-coding-acceptance-cancel-discards-fixture-and-timer ()
  "Cancelling an owned benchmark removes its timer, map, and fixture."
  (let* ((che-repo-map--cache (make-hash-table :test 'equal))
         (before (directory-files temporary-file-directory nil
                                  "^che-repo-benchmark-"))
         result
         (cancel
          (che-coding-acceptance-benchmark
           :file-count 20 :repetitions 20
           :on-complete (lambda (value) (setq result value)))))
    (funcall cancel)
    (accept-process-output nil 0.02)
    (should-not result)
    (should (= 0 (hash-table-count che-repo-map--cache)))
    (should (equal before
                   (directory-files temporary-file-directory nil
                                    "^che-repo-benchmark-")))))

(ert-deftest che-coding-acceptance-benchmark-covers-every-stage-and-cleans-up ()
  "A small fixture exercises index, increment, query, context, and memory."
  (let* ((che-repo-map--cache (make-hash-table :test 'equal))
         (before (directory-files temporary-file-directory nil
                                  "^che-repo-benchmark-"))
         (result (che-coding-acceptance-benchmark-sync
                  :file-count 20 :repetitions 20 :timeout 30))
         (after (directory-files temporary-file-directory nil
                                 "^che-repo-benchmark-")))
    (should (= 20 (plist-get result :file-count)))
    (should (= 20 (plist-get (plist-get result :cold-result) :files)))
    (should (= 1 (plist-get (plist-get result :incremental-result) :changed)))
    (should (numberp (plist-get result :warm-query-p95-ms)))
    (should (numberp (plist-get result :context-build-p95-ms)))
    (should (numberp (plist-get result :heap-delta-bytes)))
    (should (equal before after))))

(provide 'test-che-coding-acceptance)
;;; test-che-coding-acceptance.el ends here
