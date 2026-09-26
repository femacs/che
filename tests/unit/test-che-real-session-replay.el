;;; test-che-real-session-replay.el --- Sanitized replay tests -*- lexical-binding: t; -*-

(require 'ert)
(require 'json)
(require 'seq)
(require 'test-helper)
(require 'che-real-session-replay)

(defun che-real-session-replay-test--root ()
  "Return repository root."
  (locate-dominating-file
   (or load-file-name buffer-file-name default-directory) "che.el"))

(defun che-real-session-replay-test--fixture (name)
  "Return fixture path for NAME."
  (expand-file-name
   (format "tests/fixtures/real-session-replay/%s.json" name)
   (che-real-session-replay-test--root)))

(defun che-real-session-replay-test--metric-record (metrics section key value)
  "Find METRICS SECTION record whose KEY equals VALUE."
  (seq-find (lambda (record) (equal value (alist-get key record)))
            (append (alist-get section metrics) nil)))

(ert-deftest che-real-session-replay-loads-strict-sanitized-fixtures ()
  "All frozen cases validate without carrying source material."
  (dolist (name '("rs-001" "rs-002" "rs-003"))
    (let* ((file (che-real-session-replay-test--fixture name))
           (fixture (che-real-session-replay-load file))
           (text (with-temp-buffer
                   (insert-file-contents file)
                   (buffer-string))))
      (should (= 1 (alist-get 'schemaVersion fixture)))
      (dolist (forbidden '("/Users/" "http://" "https://" "@"
                           "\"content\"" "\"prompt\""
                           "\"credential\"" "\"account\""))
      (should-not (string-match-p (regexp-quote forbidden) text))))))

(ert-deftest che-real-session-replay-exposes-rs-003-composition-failures ()
  "RS-003 keeps the four observed composition boundaries explicit."
  (let* ((fixture (che-real-session-replay-load
                   (che-real-session-replay-test--fixture "rs-003")))
         (result (che-real-session-replay-evaluate fixture))
         (metrics (alist-get 'metrics result)))
    (should (equal "failed" (alist-get 'status result)))
    (dolist (fingerprint '("transcript.active-as-committed"
                           "diagnostic.repeat-unbounded"
                           "transport.no-chunk-nonterminal"
                           "markdown.role-divergence"))
      (should (= 1 (che-real-session-replay--failure-count
                    metrics fingerprint))))
    (dolist (postcondition '("live-tail-distinct"
                             "diagnostic-convergence"
                             "no-chunk-terminal"
                             "role-independent-markdown"))
      (should (equal "unsatisfied"
                     (che-real-session-replay--postcondition
                      metrics postcondition))))))

(ert-deftest che-real-session-replay-rejects-fields-outside-the-allowlist ()
  "A fixture cannot hide transcript text in a plausible event."
  (let ((fixture (che-real-session-replay-load
                  (che-real-session-replay-test--fixture "rs-001"))))
    (setcdr (car (alist-get 'events fixture))
            (append (cdar (alist-get 'events fixture))
                    '((content . "not allowed"))))
    (should-error (che-real-session-replay-validate fixture))))

(ert-deftest che-real-session-replay-requires-complete-counter-shapes ()
  "Null evidence is explicit and required keys cannot silently disappear."
  (let* ((fixture (che-real-session-replay-load
                   (che-real-session-replay-test--fixture "rs-001")))
         (context (seq-find
                   (lambda (event)
                     (equal "context" (alist-get 'kind event)))
                   (alist-get 'events fixture))))
    (setf (alist-get 'measuredBytes context nil 'remove) nil)
    (should-error (che-real-session-replay-validate fixture))))

(ert-deftest che-real-session-replay-rejects-null-or-delimited-identities ()
  "Required identity fields cannot be null or collide in aggregate keys."
  (let* ((fixture (che-real-session-replay-load
                   (che-real-session-replay-test--fixture "rs-001")))
         (event (car (alist-get 'events fixture))))
    (setf (alist-get 'role event) nil)
    (should-error (che-real-session-replay-validate fixture)))
  (let* ((fixture (che-real-session-replay-load
                   (che-real-session-replay-test--fixture "rs-001")))
         (event (car (alist-get 'events fixture))))
    (setf (alist-get 'role event) "assistant|tool")
    (should-error (che-real-session-replay-validate fixture))))

(ert-deftest che-real-session-replay-extracts-rs-001-baseline ()
  "RS-001 metrics retain counts, transitions and honest missing units."
  (let* ((fixture (che-real-session-replay-load
                   (che-real-session-replay-test--fixture "rs-001")))
         (metrics (che-real-session-replay-metrics fixture))
         (messages (alist-get 'messages metrics))
         (tools (alist-get 'toolCalls metrics))
         (wire (che-real-session-replay-test--metric-record
                metrics 'persistence 'store "wire")))
    (should (= 341 (alist-get 'total messages)))
    (should (= 191 (alist-get 'total tools)))
    (should (= 4880332 (alist-get 'bytes wire)))
    (should (= 8803 (alist-get 'rawDeltaRecords wire)))
    (should (= 2615934
               (alist-get 'measuredChars (alist-get 'context metrics))))
    (should-not (alist-get 'measuredBytes (alist-get 'context metrics)))
    (should (= 15 (che-real-session-replay--failure-count
                   metrics "shell.pipeline.unsupported")))
    (should (car (che-real-session-replay--balanced-p metrics "turn")))))

(ert-deftest che-real-session-replay-extracts-rs-002-baseline ()
  "RS-002 exposes polling, fan-out, persistence and open transitions."
  (let* ((fixture (che-real-session-replay-load
                   (che-real-session-replay-test--fixture "rs-002")))
         (metrics (che-real-session-replay-metrics fixture))
         (messages (alist-get 'messages metrics))
         (tools (alist-get 'toolCalls metrics))
         (wire (che-real-session-replay-test--metric-record
                metrics 'persistence 'store "wire")))
    (should (= 1495 (alist-get 'total messages)))
    (should (= 595 (alist-get 'total tools)))
    (should (= 34742322 (alist-get 'bytes wire)))
    (should (= 89713 (alist-get 'rawDeltaRecords wire)))
    (should (= 208 (che-real-session-replay--failure-count
                    metrics "task-output.poll")))
    (should (= 272 (che-real-session-replay--failure-count
                    metrics "tool.synthetic-rejection")))
    (should-not (car (che-real-session-replay--balanced-p metrics "agent")))
    (should-not (car (che-real-session-replay--balanced-p metrics "turn")))))

(ert-deftest che-real-session-replay-current-baseline-fails-required-gates ()
  "Frozen history remains a failing baseline rather than false acceptance."
  (let* ((left (che-real-session-replay-evaluate
                (che-real-session-replay-load
                 (che-real-session-replay-test--fixture "rs-001"))))
         (right (che-real-session-replay-evaluate
                 (che-real-session-replay-load
                  (che-real-session-replay-test--fixture "rs-002"))))
         (right-checks (append (alist-get 'checks right) nil)))
    (should (equal "failed" (alist-get 'status left)))
    (should (equal "failed" (alist-get 'status right)))
    (should (seq-find
             (lambda (check)
               (and (equal "wire:max-bytes" (alist-get 'name check))
                    (eq :json-false (alist-get 'passed check))))
             right-checks))
    (should (seq-find
             (lambda (check)
               (equal "metric:context.measuredBytes"
                      (alist-get 'name check)))
             right-checks))))

(ert-deftest che-real-session-replay-baseline-is-deterministic ()
  "Fixture order cannot change the committed baseline record."
  (let* ((left (che-real-session-replay-test--fixture "rs-001"))
         (right (che-real-session-replay-test--fixture "rs-002"))
         (revision "63480968c9cbcbdda274e27c0ceef02f031d481a")
         (forward (che-real-session-replay-build-baseline
                   (list left right) revision))
         (reverse (che-real-session-replay-build-baseline
                   (list right left) revision))
         (committed (che-real-session-replay-test--fixture
                     "baseline-6348096"))
         (generated (make-temp-file "che-replay-baseline-" nil ".json")))
    (should (equal forward reverse))
    (unwind-protect
        (progn
          (che-real-session-replay-write-baseline
           (list right left) revision generated)
          (should (equal
                   (with-temp-buffer
                     (insert-file-contents-literally committed)
                     (buffer-string))
                   (with-temp-buffer
                     (insert-file-contents-literally generated)
                     (buffer-string)))))
      (when (file-exists-p generated)
        (delete-file generated)))
    (should (equal "failed" (alist-get 'status forward)))
    (should (equal '("RS-001" "RS-002")
                   (mapcar (lambda (case) (alist-get 'caseId case))
                           (append (alist-get 'cases forward) nil))))))

(provide 'test-che-real-session-replay)
;;; test-che-real-session-replay.el ends here
