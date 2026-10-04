;;; test-che-context-budget.el --- Tests for che-context-budget.el -*- lexical-binding: t -*-

;; Copyright (C) 2026 che contributors

;; Author: che contributors
;; Keywords: tests

;; This file is not part of GNU Emacs.

;;; Commentary:

;; Unit tests for the context budget: measuring the window, capping the
;; fixed region, and what the run is told about both.

;;; Code:

(require 'ert)
(require 'test-helper)
(require 'che-context-budget)

(defun test-che-context-budget--message (role content)
  "Build a message with ROLE and CONTENT."
  (make-che-message
   :id (che-session-new-message-id)
   :role role
   :content content
   :timestamp (current-time)))

(defun test-che-context-budget--filler (tokens)
  "Return text costing roughly TOKENS to send."
  (make-string (* 4 tokens) ?x))

;; ------------------------------------------------------------------
;; Measuring the window
;; ------------------------------------------------------------------

(ert-deftest che-context-budget-prefers-the-window-the-model-declares ()
  "A provider that states its window is believed over the default."
  (should (equal (che-context-window-for-model
                  'kimi-code "k3-256k")
                 262144)))

(ert-deftest che-context-budget-rejects-an-unknown-model-window ()
  "Budgeting cannot guess a window the selected model never declared."
  (let ((che-llm-providers nil)
        (che-model-capabilities--registry nil)
        (che-model-discovery--loaded t))
    (che-llm-register-provider 'whatever :model "m")
    (should-error (che-context-window-for-model 'whatever "m"))))

(ert-deftest che-context-budget-holds-back-room-for-the-reply ()
  "Usable context is smaller than the window, since the reply shares it."
  (let ((che-context-reply-reserve-ratio 0.15))
    (should (equal (che-context-budget-usable 1000) 850))))

;; ------------------------------------------------------------------
;; Allocation
;; ------------------------------------------------------------------

(ert-deftest che-context-allocation-does-not-promise-the-window-twice ()
  "The whole table fits inside usable context.

A table that sums past 1.0 hands the same tokens to two categories, and
the overrun shows up as a rejected request rather than as a warning."
  (let ((total (cl-loop for (_category . plist) in che-context-allocation
                        sum (plist-get plist :share))))
    (should (<= total 1.0))))

(ert-deftest che-context-allocation-fixed-region-honours-its-cap ()
  "The fixed shares stay inside the protected cap.

`che-context-protected-max-ratio' is what stops standing content from
crowding out the work, so the per-category table has to respect it or the
two disagree about the same tokens."
  (should (<= (che-context-allocation-region-share 'fixed)
              che-context-protected-max-ratio)))

(ert-deftest che-context-budget-measures-the-notes-index ()
  "The notes index is measured as its own category."
  (che-test-with-temp-dir
   (let ((che-notes-directory (expand-file-name "notes/" temp-dir)))
     (require 'che-notes)
     (che-notes-create "build" "Release flags" "Use --release.\n")
     (let ((measured (che-context-budget-measurements nil)))
       (should (assq 'notes-index measured))
       (should (> (cdr (assq 'notes-index measured)) 0))))))

(ert-deftest che-context-allocation-keeps-the-three-standing-stores ()
  "Memory, the notes index and the knowledge index each hold a share.

The three standing stores are why the protected ceiling moved: each one is
standing content, so each one is paid for rather than absorbed."
  (dolist (category '(memory notes-index knowledge-index))
    (let ((entry (cdr (assq category che-context-allocation))))
      (should entry)
      (should (> (plist-get entry :share) 0))
      (should (eq 'fixed (plist-get entry :region)))))
  (should (= 0.4 che-context-protected-max-ratio))
  (should (= 0.36 (plist-get (cdr (assq 'conversation che-context-allocation))
                             :share))))

(ert-deftest che-context-allocation-every-entry-is-complete ()
  "Each category declares a region and a known policy."
  (dolist (entry che-context-allocation)
    (let ((plist (cdr entry)))
      (should (memq (plist-get plist :region) '(fixed compactable)))
      (should (memq (plist-get plist :policy) '(demote compact trim warn)))
      (should (stringp (plist-get plist :label)))
      (should (numberp (plist-get plist :share))))))

(ert-deftest che-context-allocation-scales-with-the-window ()
  "A share converts to tokens against usable context, not the raw window."
  (let ((che-context-reply-reserve-ratio 0.0))
    (should (equal (che-context-allocation-tokens 'tool-definitions 100000)
                   12000))
    (should (equal (che-context-allocation-tokens 'tool-definitions 200000)
                   24000))))

(ert-deftest che-context-allocation-table-covers-every-category ()
  "The rendered table carries one complete row per category."
  (let ((table (che-context-allocation-table 200000)))
    (should (equal (length table) (length che-context-allocation)))
    (dolist (row table)
      (should (plist-get row :label))
      (should (plist-get row :policy))
      (should (> (plist-get row :tokens) 0)))))

(ert-deftest che-context-allocation-reports-the-window-a-tool-set-needs ()
  "An oversized category answers which models it would fit on.

The useful question about a tool set is not whether it is too big but
where it fits, since schemas cost the same on every model."
  (let* ((che-context-reply-reserve-ratio 0.0)
         (needed (che-context-allocation-minimum-window
                  'tool-definitions 30000)))
    (should (equal needed 250000))
    (should (>= (che-context-allocation-tokens 'tool-definitions needed)
                30000))))

(ert-deftest che-context-allocation-check-is-silent-within-the-share ()
  "A category inside its share raises nothing."
  (should-not (che-context-allocation-check 'tool-definitions 100 200000)))

(ert-deftest che-context-allocation-check-follows-the-category-policy ()
  "The remedy named matches what can actually be done about the overflow.

Schemas cannot be dropped silently: a missing definition produces a call
that fails at the provider, so the fix belongs to whoever enabled them."
  (let ((schemas (che-context-allocation-check 'tool-definitions 999999 8000))
        (files (che-context-allocation-check 'file-context 999999 8000))
        (rules (che-context-allocation-check 'resident-rules 999999 8000)))
    (should (string-match-p "Disable" schemas))
    (should (string-match-p "at least" schemas))
    (should (string-match-p "read again" files))
    (should (string-match-p "document order" rules))))

;; ------------------------------------------------------------------
;; State
;; ------------------------------------------------------------------

(ert-deftest che-context-budget-state-separates-fixed-from-compactable ()
  "The standing instructions are measured apart from the history.

Compaction refuses to cut leading system messages, so the budget has to
count the same span or the two will disagree about what can be freed."
  (cl-letf (((symbol-function 'che-context-window-for-model)
             (lambda (&rest _) che-model-default-context-window)))
    (let* ((messages
            (list (test-che-context-budget--message
                   :system (test-che-context-budget--filler 100))
                  (test-che-context-budget--message
                   :user (test-che-context-budget--filler 200))
                  (test-che-context-budget--message
                   :assistant (test-che-context-budget--filler 300))))
           (state (che-context-budget-state messages 'provider "model")))
      (should (> (plist-get state :protected) 90))
      (should (< (plist-get state :protected) 120))
      (should (> (plist-get state :compactable) 480))
      (should (equal (+ (plist-get state :protected)
                        (plist-get state :compactable))
                     (plist-get state :used))))))

(ert-deftest che-context-budget-state-counts-native-schema-overhead ()
  "Tool schemas consume the window but are not compactable history."
  (cl-letf (((symbol-function 'che-context-window-for-model)
             (lambda (&rest _) 1000)))
    (let* ((che-context-reply-reserve-ratio 0.0)
           (che-context-compact-at-ratio 0.75)
           (message (test-che-context-budget--message
                     :user (test-che-context-budget--filler 100)))
           (state (che-context-budget-state
                   (list message) 'provider "model" nil 700)))
      (should (= (plist-get state :overhead) 700))
      (should (> (plist-get state :used) 800))
      (should (< (plist-get state :compactable) 120))
      (should (plist-get state :should-compact)))))

(ert-deftest che-context-budget-state-counts-only-leading-system-messages ()
  "A system message later in the history is compactable, not fixed."
  (cl-letf (((symbol-function 'che-context-window-for-model)
             (lambda (&rest _) che-model-default-context-window)))
    (let* ((messages
            (list (test-che-context-budget--message :user "hello")
                  (test-che-context-budget--message
                   :system (test-che-context-budget--filler 100))))
           (state (che-context-budget-state messages 'provider "model")))
      (should (< (plist-get state :protected) 10)))))

(ert-deftest che-context-budget-reports-when-compaction-is-due ()
  "Crossing the configured share marks the session for compaction."
  (cl-letf (((symbol-function 'che-context-window-for-model)
             (lambda (&rest _) 1000)))
    (let* ((che-context-reply-reserve-ratio 0.0)
           (che-context-compact-at-ratio 0.75)
           (small (che-context-budget-state
                   (list (test-che-context-budget--message
                          :user (test-che-context-budget--filler 100)))
                   'provider "model"))
           (large (che-context-budget-state
                   (list (test-che-context-budget--message
                          :user (test-che-context-budget--filler 900)))
                   'provider "model")))
      (should-not (plist-get small :should-compact))
      (should (plist-get large :should-compact)))))

(ert-deftest che-context-budget-tolerates-entries-it-cannot-measure ()
  "A stray non-message reduces the estimate instead of failing the turn.

Callers assemble a context from several sources, and an estimate that can
raise is an estimate that can abort a request."
  (cl-letf (((symbol-function 'che-context-window-for-model)
             (lambda (&rest _) che-model-default-context-window)))
    (let ((state (che-context-budget-state
                  (list 'not-a-message
                        (test-che-context-budget--message :user "hello")
                        nil)
                  'provider "model")))
      (should (> (plist-get state :used) 0))
      (should-not (che-context-budget-reminder state)))))

(ert-deftest che-context-budget-remaining-never-goes-negative ()
  "An over-full context reports zero room, not a negative amount."
  (cl-letf (((symbol-function 'che-context-window-for-model)
             (lambda (&rest _) 100)))
    (let* ((che-context-reply-reserve-ratio 0.0)
           (state (che-context-budget-state
                   (list (test-che-context-budget--message
                          :user (test-che-context-budget--filler 500)))
                   'provider "model")))
      (should (equal (plist-get state :remaining) 0)))))

;; ------------------------------------------------------------------
;; The fixed region's ceiling
;; ------------------------------------------------------------------

(ert-deftest che-context-budget-caps-the-fixed-region ()
  "Standing instructions past their share are reported as overflow.

The fixed region grows through ordinary use and never shrinks on its
own, so without a ceiling it crowds out the room a run works in."
  (cl-letf (((symbol-function 'che-context-window-for-model)
             (lambda (&rest _) 1000)))
    (let* ((che-context-reply-reserve-ratio 0.0)
           (che-context-protected-max-ratio 0.35)
           (state (che-context-budget-state
                   (list (test-che-context-budget--message
                          :system (test-che-context-budget--filler 600)))
                   'provider "model")))
      (should (che-context-budget-protected-overflow-p state))
      (should (> (plist-get state :protected-overflow) 200))
      (should (equal (plist-get state :protected-cap) 350)))))

(ert-deftest che-context-budget-accepts-a-fixed-region-within-its-share ()
  "Instructions inside the cap raise no complaint."
  (cl-letf (((symbol-function 'che-context-window-for-model)
             (lambda (&rest _) 1000)))
    (let* ((che-context-reply-reserve-ratio 0.0)
           (che-context-protected-max-ratio 0.35)
           (state (che-context-budget-state
                   (list (test-che-context-budget--message
                          :system (test-che-context-budget--filler 100)))
                   'provider "model")))
      (should-not (che-context-budget-protected-overflow-p state))
      (should-not (che-context-budget-overflow-warning state)))))

(ert-deftest che-context-budget-overflow-warning-names-the-remedy ()
  "The warning is addressed to whoever can actually fix it."
  (cl-letf (((symbol-function 'che-context-window-for-model)
             (lambda (&rest _) 1000)))
    (let* ((che-context-reply-reserve-ratio 0.0)
           (state (che-context-budget-state
                   (list (test-che-context-budget--message
                          :system (test-che-context-budget--filler 600)))
                   'provider "model"))
           (warning (che-context-budget-overflow-warning state)))
      (should (string-match-p "Standing instructions" warning))
      (should (string-match-p "che-context-protected-max-ratio" warning)))))

;; ------------------------------------------------------------------
;; What the model is told
;; ------------------------------------------------------------------

(ert-deftest che-context-budget-note-states-usage-and-the-policy ()
  "The standing note reports usage and says what happens when it fills."
  (cl-letf (((symbol-function 'che-context-window-for-model)
             (lambda (&rest _) che-model-default-context-window)))
    (let* ((state (che-context-budget-state
                   (list (test-che-context-budget--message :user "hi"))
                   'provider "model"))
           (note (che-context-budget-note state)))
      (should (string-match-p "usable tokens" note))
      (should (string-match-p "summarized rather than deleted" note))
      (should (string-match-p "never summarized" note)))))

(ert-deftest che-context-budget-policy-says-what-may-be-compacted ()
  "The run is told which part of its context is fixed and which is not."
  (let ((policy (che-context-budget-policy-note)))
    (should (string-match-p "standing instructions" policy))
    (should (string-match-p "never summarized" policy))
    (should (string-match-p "Everything after them can" policy))))

(ert-deftest che-context-budget-stays-quiet-while-there-is-room ()
  "No reminder is spent until compaction is actually near."
  (cl-letf (((symbol-function 'che-context-window-for-model)
             (lambda (&rest _) 100000)))
    (let ((state (che-context-budget-state
                  (list (test-che-context-budget--message :user "hi"))
                  'provider "model")))
      (should-not (che-context-budget-reminder state)))))

(ert-deftest che-context-budget-reminder-asks-for-conclusions-first ()
  "The tight reminder names the action that survives a summary.

Reporting the shortage alone invites hoarding; the useful instruction is
to write down conclusions while the raw material is still in view."
  (cl-letf (((symbol-function 'che-context-window-for-model)
             (lambda (&rest _) 1000)))
    (let* ((che-context-reply-reserve-ratio 0.0)
           (state (che-context-budget-state
                   (list (test-che-context-budget--message
                          :user (test-che-context-budget--filler 900)))
                   'provider "model"))
           (reminder (che-context-budget-reminder state)))
      (should reminder)
      (should (string-match-p "summarized soon" reminder))
      (should (string-match-p "conclusion" reminder)))))

(ert-deftest che-context-budget-measurements-omit-what-it-cannot-see ()
  "A source with no honest measurement is absent, not estimated.

A number nobody can trace back to something counted is worse than an
admitted gap in the panel."
  (cl-letf (((symbol-function 'che-tool-caller-provider-tools)
             (lambda () nil))
            ((symbol-function 'che-memory-snippet)
             (lambda (&optional _session) nil)))
    (let ((measured (che-context-budget-measurements nil)))
      (should-not (assq 'tool-definitions measured))
      (should-not (assq 'memory measured))
      (should-not (assq 'conversation measured)))))

(ert-deftest che-context-budget-measures-tool-schemas-by-encoded-size ()
  "Tool cost is the size of the schemas, not the number of tools.

Counting tools would call one sprawling schema cheap and one terse schema
expensive, which is backwards for filling a window."
  (cl-letf (((symbol-function 'che-tool-caller-provider-tools)
             (lambda ()
               (list (list :name "t"
                           :description (make-string 400 ?d))))))
    (let ((measured (che-context-budget-measurements nil)))
      (should (> (cdr (assq 'tool-definitions measured)) 50)))))

(ert-deftest che-context-budget-measures-the-frozen-request-tool-menu ()
  "A nil request menu has no schema cost even if global tools exist."
  (cl-letf (((symbol-function 'che-tool-caller-provider-tools)
             (lambda () '(((type . "function"))))))
    (should (= 0 (che-context-budget-measure-tool-schemas nil)))
    (should (> (che-context-budget-measure-tool-schemas
                '(((type . "function"))))
               0))))

(ert-deftest che-context-budget-compaction-limit-follows-the-model ()
  "Compaction fires ahead of the model's usable ceiling.

The limit is the usable window scaled by `che-context-compact-at-ratio',
so history is summarized while there is still working room rather than
only after the window has filled."
  (cl-letf (((symbol-function 'che-context-window-for-model)
             (lambda (&rest _) 200000)))
    (let ((che-context-reply-reserve-ratio 0.15))
      ;; usable = 200000 * 0.85 = 170000; ahead-of-fill trigger = * 0.75.
      (should (equal (che-context-budget-compaction-limit
                      'provider "model")
                     127500))
      (should (< (che-context-budget-compaction-limit 'provider "model")
                 (che-context-budget-usable 200000))))))

(ert-deftest che-context-budget-compaction-limit-reserves-schema-overhead ()
  "Compaction leaves room for request material outside message history."
  (cl-letf (((symbol-function 'che-context-window-for-model)
             (lambda (&rest _) 1000)))
    (let ((che-context-reply-reserve-ratio 0.0)
          (che-context-compact-at-ratio 0.75))
      (should (= (che-context-budget-compaction-limit
                  'provider "model" nil 200)
                 550)))))

(ert-deftest che-context-budget-default-window-is-256k ()
  "The selected application default is 256k, not maximum effort or 128k."
  (should (equal che-model-default-context-window 262144))
  (should (= (che-context-budget-usable 262144)
             (floor (* 262144 (- 1 che-context-reply-reserve-ratio))))))

;; ------------------------------------------------------------------
;; Durable UI snapshot
;; ------------------------------------------------------------------

(ert-deftest che-context-budget-calibration-retains-request-scale-on-repeated-usage ()
  "Repeated and lighter receipts do not compound or reduce learned estimates."
  (che-test-with-temp-dir
   (che-test-store-isolated
    (let* ((che-session-directory temp-dir)
         (session (make-che-session :id "calibration"))
         (state '(:window 1000 :usable 850 :used 100 :protected 20
                  :protected-cap 300 :compactable 80)))
    (che-context-budget-record-snapshot session state 'kimi "model")
    (che-test-budget-wait-committed session)
    (dotimes (_ 3)
      (che-context-budget-record-provider-usage
       session 'kimi "model" '(:input-tokens 200 :output-tokens 10))
      (che-test-budget-wait-committed session)
      (should (= 2.0 (che-context-budget-estimate-scale session 'kimi "model"))))
    (let ((che-context-token-estimate-scale 2.0))
      (che-context-budget-record-snapshot
       session (plist-put (copy-sequence state) :used 200) 'kimi "model"))
    (che-test-budget-wait-committed session)
    (che-context-budget-record-provider-usage
     session 'kimi "model" '(:input-tokens 240 :output-tokens 10))
    (che-test-budget-wait-committed session)
    (should (= 2.4 (che-context-budget-estimate-scale session 'kimi "model")))
    (che-context-budget-record-provider-usage
     session 'kimi "model" '(:input-tokens 120 :output-tokens 10))
    (che-test-budget-wait-committed session)
    (should (= 2.4 (che-context-budget-estimate-scale session 'kimi "model")))
    (should (= 1.0 (che-context-budget-estimate-scale session 'kimi "other")))
    (should (= 1.0 (che-context-budget-estimate-scale session 'deepseek "model")))))))

(ert-deftest che-context-budget-calibration-survives-restart-without-raw-data ()
  "Calibration is restored from bounded metadata without storing raw usage."
  (che-test-with-temp-dir
   (che-test-store-isolated
    (let* ((che-session-directory temp-dir)
          (session (che-session-create "Calibration" 'kimi "k3-256k"))
          (state '(:window 1000 :usable 850 :used 100 :protected 20
                   :protected-cap 300 :compactable 80)))
     (che-context-budget-record-snapshot session state 'kimi "k3-256k")
     (che-test-budget-wait-committed session)
     (che-context-budget-record-provider-usage
      session 'kimi "k3-256k"
      '(:input-tokens 200 :raw ((secret . "never-retain"))))
     (che-test-budget-wait-committed session)
     (let* ((loaded (che-session-load (che-session-id session)))
            (record (che-session-metadata-get loaded 'contextBudgetCalibration)))
       (should (= 2.0 (che-context-budget-estimate-scale loaded 'kimi "k3-256k")))
       (should (= 5 (length record)))
       (should-not (string-match-p "never-retain" (prin1-to-string record))))))))

(ert-deftest che-context-budget-calibration-seeds-matching-historical-snapshot ()
  "A retained actual usage snapshot seeds calibration before a new request."
  (che-test-with-temp-dir
   (che-test-store-isolated
    (let* ((che-session-directory temp-dir)
         (session (make-che-session :id "historical-calibration"))
         (state '(:window 1000 :usable 850 :used 100 :protected 20
                  :protected-cap 300 :compactable 80)))
    (che-context-budget-record-snapshot session state 'kimi "model"
                                        :provider-input 200)
    (che-test-budget-wait-committed session)
    (che-session-set-metadata-async session 'contextBudgetCalibration nil)
    (che-test-budget-wait-committed session)
    (should (= 2.0 (che-context-budget-estimate-scale session 'kimi "model")))
    (should (= 1.0 (che-context-budget-estimate-scale session 'kimi "other")))))))

(defun che-test-budget-wait-committed (session)
  "Wait only in batch tests for SESSION's actual snapshot commit."
  (let ((store (che-session-storage session)))
    (che-test-store-wait (lambda () (zerop (che-session-store-pending store))))
    (should-not (che-session-store-frozen-p store))
    (should (che-session-committed-revision session))))

(ert-deftest che-context-budget-snapshot-persists-estimate-and-provider-usage ()
  "The latest estimate and provider report survive a complete reload."
  (che-test-with-temp-dir
   (che-test-store-isolated
    (let* ((che-session-directory temp-dir)
          (che-session-wire--sequences (make-hash-table :test 'equal))
          (che-session-wire--sizes (make-hash-table :test 'equal))
          (session (che-session-create "Budget snapshot" 'kimi "k3-256k"))
          (state '(:window 1000 :usable 850 :used 340 :protected 40
                   :protected-cap 297 :compactable 300
                   :should-compact nil)))
     (che-context-budget-record-snapshot session state 'kimi "k3-256k")
    (che-test-budget-wait-committed session)
     (let ((estimated (che-context-budget-current-snapshot session)))
       (should (= 1 (che-context-budget-snapshot-revision estimated)))
       (should (eq 'estimated
                   (che-context-budget-snapshot-measurement estimated)))
       (should (= 40 (che-context-budget-snapshot-percent estimated)))
       (should (= 150
                  (che-context-budget-snapshot-reserved-output estimated))))
     (che-context-budget-record-provider-usage
      session 'kimi "k3-256k"
      '(:input-tokens 425 :output-tokens 73 :raw ((secret . "ignored"))))
    (che-test-budget-wait-committed session)
     (let* ((loaded (che-session-load (che-session-id session)))
            (reported (che-context-budget-current-snapshot loaded)))
       (should (= 2 (che-context-budget-snapshot-revision reported)))
       (should (eq 'provider-reported
                   (che-context-budget-snapshot-measurement reported)))
       (should (= 340
                  (che-context-budget-snapshot-estimated-used reported)))
       (should (= 425 (che-context-budget-snapshot-provider-input reported)))
       (should (= 73 (che-context-budget-snapshot-provider-output reported)))
       (should (= 50 (che-context-budget-snapshot-percent reported)))
       (should (eq 'within-limit
                   (che-context-budget-snapshot-compaction-state reported)))
       (should-not
        (string-match-p
         "ignored"
         (prin1-to-string
         (che-session-metadata-get
           loaded che-context-budget-snapshot-metadata-key)))))))))

(ert-deftest che-context-budget-provider-usage-can-cross-compaction-threshold ()
  "Exact provider input, not the earlier estimate, owns displayed pressure."
  (che-test-with-temp-dir
   (che-test-store-isolated
    (let* ((che-session-directory temp-dir)
          (che-session-wire--sequences (make-hash-table :test 'equal))
          (che-session-wire--sizes (make-hash-table :test 'equal))
          (session (che-session-create "Exact pressure" 'kimi "k3-256k")))
     (che-context-budget-record-snapshot
      session '(:window 1000 :usable 850 :used 100 :protected 10
                :protected-cap 297 :compactable 90 :should-compact nil)
      'kimi "k3-256k")
     (che-context-budget-record-provider-usage
      session 'kimi "k3-256k" '(:input-tokens 700 :output-tokens 20))
    (che-test-budget-wait-committed session)
     (let ((snapshot (che-context-budget-current-snapshot session)))
       (should (eq 'required
                   (che-context-budget-snapshot-compaction-state snapshot)))
       (should (= 82 (che-context-budget-snapshot-percent snapshot))))))))

(ert-deftest che-context-budget-snapshot-tracks-model-and-compaction-state ()
  "A new request replaces model facts and records the current pressure state."
  (che-test-with-temp-dir
   (che-test-store-isolated
    (let* ((che-session-directory temp-dir)
          (che-session-wire--sequences (make-hash-table :test 'equal))
          (che-session-wire--sizes (make-hash-table :test 'equal))
          (session (che-session-create "Budget switch" 'kimi "k3-256k")))
     (che-context-budget-record-snapshot
      session '(:window 1000 :usable 850 :used 100 :protected 10
                :protected-cap 297 :compactable 90 :should-compact nil)
      'kimi "k3-256k")
     (che-context-budget-record-snapshot
      session '(:window 2000 :usable 1700 :used 1500 :protected 100
                :protected-cap 595 :compactable 1400 :should-compact t)
      'deepseek "deepseek-flash")
    (che-test-budget-wait-committed session)
     (let ((snapshot (che-context-budget-current-snapshot session)))
       (should-not
        (assq 'schemaVersion
              (che-session-metadata-get
               session che-context-budget-snapshot-metadata-key)))
       (should (= 2 (che-context-budget-snapshot-revision snapshot)))
       (should (eq 'deepseek
                   (che-context-budget-snapshot-provider snapshot)))
       (should (equal "deepseek-flash"
                      (che-context-budget-snapshot-model snapshot)))
       (should (= 2000 (che-context-budget-snapshot-window snapshot)))
       (should (eq 'required
                   (che-context-budget-snapshot-compaction-state snapshot))))))))

(ert-deftest che-context-budget-snapshot-rejects-versioned-and-inexact-shapes ()
  "A pre-1.0 clean break accepts only one exact snapshot shape."
  (che-test-with-temp-dir
   (che-test-store-isolated
    (let* ((che-session-auto-save nil)
         (session (che-session-create "Invalid snapshot shape" 'kimi "k3-256k"))
         (state '(:window 1000 :usable 850 :used 100 :protected 10
                  :protected-cap 297 :compactable 90 :should-compact nil)))
    (che-context-budget-record-snapshot session state 'kimi "k3-256k")
    (che-test-budget-wait-committed session)
    (let ((record (che-session-metadata-get
                   session che-context-budget-snapshot-metadata-key)))
      (dolist (invalid
               (list (cons '(schemaVersion . 1) record)
                     (cdr record)
                     (cons (car record) record)
                     (append record '((inventedField . t)))))
        (che-session-metadata-set
         session che-context-budget-snapshot-metadata-key invalid)
        (should-error (che-context-budget-current-snapshot session)
                      :type 'che-context-budget-invalid-snapshot)))))))

(ert-deftest che-context-budget-snapshot-rejects-unbounded-allocation-input ()
  "Forged metadata cannot make one shelf refresh walk an unbounded array."
  (che-test-with-temp-dir
   (che-test-store-isolated
    (let* ((session (che-session-create "Bounded snapshot input" 'kimi "k3-256k"))
         (state '(:window 1000 :usable 850 :used 100 :protected 10
                  :protected-cap 297 :compactable 90 :should-compact nil))
         (che-session-auto-save nil))
    (che-context-budget-record-snapshot session state 'kimi "k3-256k")
    (che-test-budget-wait-committed session)
    (let* ((record (che-session-metadata-get
                    session che-context-budget-snapshot-metadata-key))
           (row (aref (cdr (assq 'allocations record)) 0)))
      (setcdr (assq 'allocations record)
              (make-vector (1+ che-context-budget-snapshot-max-allocations)
                           row))
      (should-error (che-context-budget-current-snapshot session)
                    :type 'che-context-budget-invalid-snapshot))))))

(provide 'test-che-context-budget)
;;; test-che-context-budget.el ends here
