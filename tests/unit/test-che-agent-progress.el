;;; test-che-agent-progress.el --- Agent progress tests -*- lexical-binding: t -*-

;; Copyright (C) 2026 che contributors

;;; Commentary:

;; The stagnation guards count refusals, never execution outcomes, and every
;; stop carries the tool, the refusal class and the boundary text (Spec 029).

;;; Code:

(require 'ert)
(require 'cl-lib)
(require 'che-agent-progress)
(require 'che-agent-loop)

(defun che-agent-progress-test--refusal (tool class &optional text)
  "Return the structured refusal the refusing layer would report."
  (list :class class :reason 'test :text (or text "refused by the runtime")
        :tool tool))

(defun che-agent-progress-test--request-text (state)
  "Return the actual request text projected from progress STATE."
  (let* ((che-session-auto-save nil)
         (run (che-agent--run-create
               :provider 'kimi-code :model "kimi-for-coding" :max-steps 40 :step 15
               :session (make-che-session :id "review-projection")
               :messages (list (make-che-message :id "user-1" :role :user
                                                  :content "Continue the task."))
               :progress-state state)))
    (mapconcat #'che-message-content (che-agent--request-messages run 0) "\n")))

(ert-deftest che-agent-progress-request-review-survives-refusal-hint ()
  "The model sees both independent recovery obligations at the review boundary."
  (let ((state (che-agent-progress-state-create))
        (refusal (che-agent-progress-test--refusal "files_read" 'boundary)))
    (dotimes (_ 2) (che-agent-progress-observe state 'refusal "files_read:boundary" refusal))
    (dotimes (i 12) (che-agent-progress-observe state 'inspection (format "observation-%d" i)))
    (let ((text (che-agent-progress-test--request-text state)))
      (should (string-match-p "files_read:boundary" text))
      (should (string-match-p "\\[task progress review required\\]" text))
      (should (string-match-p "progress_report" text))
      (should (= 2 (che-agent-progress-state-same-refusal-count state)))
      (should (= 12 (che-agent-progress-state-review-count state))))))

(ert-deftest che-agent-progress-accepted-report-clears-only-due-review ()
  "An accepted report clears its derived hint while refusal guidance remains."
  (let ((state (che-agent-progress-state-create))
        (refusal (che-agent-progress-test--refusal "files_read" 'boundary)))
    (dotimes (_ 2) (che-agent-progress-observe state 'refusal "files_read:boundary" refusal))
    (dotimes (i 12) (che-agent-progress-observe state 'inspection (format "observation-%d" i)))
    (che-agent-progress-record-evidence state "read-1" "observed-result")
    (che-agent-progress-test--submit state
      (che-agent-progress-test--report 0 ["read-1"] "Located the missing task boundary"))
    (let ((text (che-agent-progress-test--request-text state)))
      (should (string-match-p "files_read:boundary" text))
      (should-not (string-match-p "\\[task progress review required\\]" text))
      (should (= 2 (che-agent-progress-state-same-refusal-count state)))
      (should (= 0 (che-agent-progress-state-review-count state))))))

(ert-deftest che-agent-progress-durable-state-roundtrips ()
  "Stagnation counters and guidance survive executable run attachment."
  (let ((state (che-agent-progress-state-create
                :last-inspection-key "read:src"
                :same-inspection-count 3
                :warning-count 1
                :reminder "change direction"
                :stop-reason nil)))
    (should
     (equal (che-agent-progress-state-to-alist state)
            (che-agent-progress-state-to-alist
             (che-agent-progress-state-from-alist
              (che-agent-progress-state-to-alist state)))))))

(ert-deftest che-agent-progress-execution-outcome-does-not-poison-research ()
  "A call that ran and failed is research, not a refusal.

The loop hands the progress state no refusal record for it, so neither the
refusal counter nor the inspection counter can see it."
  (let* ((events nil)
         (run (che-agent--run-create
               :progress-state (che-agent-progress-state-create)
               :on-event (lambda (event) (push event events)))))
    (cl-letf (((symbol-function 'che-tool-caller-call-resource-accesses)
               (lambda (call)
                 ;; Each call names a different path, so these are nine distinct
                 ;; inspections rather than one repeated target.
                 (list (list :resource (plist-get call :path) :mode 'read)))))
      (dotimes (index 9)
        (che-agent--observe-progress
         run (list (list :name "process_run" :path (format "file:%d" index)))
         '("Error executing tool 'process_run': Typed process failed")
         '(nil) '(t) '(untracked)))
      (should-not (memq 'stagnation-detected (mapcar (lambda (e) (plist-get e :type)) events)))
      (let ((state (che-agent-run-state-progress-state run)))
        (should (= 0 (che-agent-progress-state-same-refusal-count state)))
        (should-not (che-agent-progress-state-reminder state))
        (should-not (che-agent-progress-state-stop-reason state))))))

(ert-deftest che-agent-loop-counts-an-execution-outcome-as-inspection-churn-only ()
  "A failing inspection is still an inspection for the churn guard."
  (let* ((che-agent-progress-inspection-warning-threshold 3)
         (events nil)
         (run (che-agent--run-create
               :progress-state (che-agent-progress-state-create)
               :on-event (lambda (event) (push event events)))))
    (cl-letf (((symbol-function 'che-tool-caller-call-resource-accesses)
               (lambda (_call) '((:resource "file:a" :mode read)))))
      (dotimes (_ 3)
        (che-agent--observe-progress
         run '((:name "files_read")) '("Error: no such file")
         '(nil) '(t) '(untracked)))
      (should (memq 'stagnation-detected
                    (mapcar (lambda (e) (plist-get e :type)) events))))))

(ert-deftest che-agent-progress-success-recovers-and-resets ()
  (let ((che-agent-progress-refusal-warning-threshold 2)
        (state (che-agent-progress-state-create))
        (refusal (che-agent-progress-test--refusal "files_list" 'boundary)))
    (should-not
     (che-agent-progress-observe state 'refusal "files_list:boundary" refusal))
    (che-agent-progress-observe state 'refusal "files_list:boundary" refusal)
    (should (che-agent-progress-state-reminder state))
    (let ((event (che-agent-progress-observe state 'progress)))
      (should (eq (plist-get event :event) 'stagnation-recovered)))
    (should-not (che-agent-progress-state-reminder state))
    (should-not (che-agent-progress-state-stop-reason state))
    (should (= (che-agent-progress-state-same-inspection-count state) 0))
    (should (= (che-agent-progress-state-same-refusal-count state) 0))))

(ert-deftest che-agent-progress-repeated-inspection-warns-then-stops ()
  (let ((che-agent-progress-inspection-warning-threshold 3)
        (che-agent-progress-inspection-stop-threshold 5)
        (state (che-agent-progress-state-create))
        event)
    (dotimes (_ 3)
      (setq event (che-agent-progress-observe
                   state 'inspection "read:same")))
    (should (eq (plist-get event :event) 'stagnation-detected))
    (should (che-agent-progress-state-reminder state))
    (dotimes (_ 2)
      (setq event (che-agent-progress-observe
                   state 'inspection "read:same")))
    (should (eq (plist-get event :event) 'stagnation-stopped))
    (should (string-match-p
             "same observation: 5"
             (che-agent-progress-state-stop-reason state)))))

(ert-deftest che-agent-progress-distinct-inspections-remain-valid-research ()
  (let ((che-agent-progress-inspection-warning-threshold 3)
        (state (che-agent-progress-state-create)))
    (dotimes (index 8)
      (should-not
       (che-agent-progress-observe
        state 'inspection (format "read:%d" index))))
    (should-not (che-agent-progress-state-reminder state))))

(ert-deftest che-agent-loop-classifies-control-write-as-neutral ()
  (cl-letf (((symbol-function 'che-tool-caller-call-resource-accesses)
             (lambda (_call)
               '((:resource "global-write" :mode write :exclusive t)))))
    (should (eq (che-agent--progress-tool-kind
                 '(:name "programming_plan_create") nil 'untracked)
                'neutral))
    (should (eq (che-agent--progress-tool-kind
                 '(:name "apply_patch") nil 'changed)
                'progress))
    (should (eq (che-agent--progress-tool-kind
                 '(:name "files_replace") nil 'unchanged)
                'inspection))
    (should (eq (che-agent--progress-tool-kind
                 '(:name "files_read")
                 (che-agent-progress-test--refusal "files_read" 'boundary)
                 'untracked)
                'refusal))))

(ert-deftest che-agent-progress-read-only-effects-ignore-exclusive-write-lock ()
  "Read-only hosted evidence cannot reset progress just by taking a write lock."
  (let* ((che-tool-forge--registry (make-hash-table :test 'eq))
         (state (che-agent-progress-state-create))
         (run (che-agent--run-create :progress-state state)))
    (dolist (name '(pr_inspect pr_threads pr_checks))
      (che-tool-forge-register
       (make-che-forged-tool :id name :name "Read hosted evidence" :language 'elisp :owner 'vcs
                             :sensitivity 'restricted
                             :effects '(read outbound) :is-active t)))
    (cl-letf (((symbol-function 'che-tool-caller-call-resource-accesses)
               (lambda (_) '((:resource "workspace:exclusive" :mode write :exclusive t)))))
      (setf (che-agent-progress-state-same-refusal-count state) 2)
      (dolist (name '("pr_inspect" "pr_threads" "pr_checks" "pr_inspect"))
        (should (eq 'inspection (che-agent--progress-tool-kind (list :name name) nil 'untracked)))
        (che-agent--observe-progress run (list (list :id name :name name))
                                    '("unchanged remote evidence") '(nil) '(nil) '(untracked)))
      (should (= 4 (che-agent-progress-state-review-count state)))
      (should (= 2 (che-agent-progress-state-same-refusal-count state)))
      (should (eq 'progress (che-agent--progress-tool-kind '(:name "pr_inspect") nil 'changed))))))

(ert-deftest che-agent-progress-hosted-read-digest-ignores-only-runtime-envelope ()
  "Fresh execution and observation IDs do not invent new hosted PR evidence."
  (let* ((call '(:name "pr_inspect"))
         (first '((operation . "pr.inspect") (status . "observed")
                  (observation . ((headRefOid . "first") (state . "OPEN")))
                  (executionIds . ["execution-one"]) (observationId . "membership-one")))
         (second (copy-tree first t)))
    (setf (alist-get 'executionIds second) ["execution-two"]
          (alist-get 'observationId second) "membership-two")
    (should (equal (che-agent--progress-result-digest (json-encode first) call)
                   (che-agent--progress-result-digest (json-encode second) call)))
    (should-not (equal (che-agent--progress-result-digest (json-encode first))
                       (che-agent--progress-result-digest (json-encode second))))
    (setf (alist-get 'headRefOid (alist-get 'observation second)) "second")
    (should-not (equal (che-agent--progress-result-digest (json-encode first) call)
                       (che-agent--progress-result-digest (json-encode second) call)))))

(ert-deftest che-agent-progress-command-launches-do-not-prove-mutations ()
  "Changing command arguments cannot hide research behind write access."
  (let* ((state (che-agent-progress-state-create))
         (run (che-agent--run-create :progress-state state)))
    (cl-letf (((symbol-function 'che-tool-caller-call-resource-accesses)
               (lambda (_) '((:resource "process:any" :mode write)))))
      (dolist (name '("work_task_start" "process_run" "process_pipeline"))
        (should (eq 'inspection
                    (che-agent--progress-tool-kind
                     (list :name name) nil 'untracked)))
        (should (eq 'progress
                    (che-agent--progress-tool-kind
                     (list :name name) nil 'changed))))
      (dotimes (i 12)
        (che-agent--observe-progress
         run (list (list :id (format "launch-%d" i) :name "work_task_start"
                         :arguments `(("command" . ,(format "grep research-%d" i)))))
         (list (format "Task started %d" i)) '(nil) '(nil) '(untracked)))
      (should (= 12 (che-agent-progress-state-review-count state)))
      (should (che-agent-progress-review-reminder state))
      (should-not (che-agent-progress-state-stop-reason state))
      (che-agent--observe-progress
       run '((:id "mutation" :name "files_replace")) '("Changed") '(nil) '(nil) '(changed))
      (should (= 0 (che-agent-progress-state-review-count state))))))

(ert-deftest che-agent-loop-emits-stagnation-and-recovery-events ()
  (let* ((che-agent-progress-inspection-warning-threshold 2)
         events
         (run (che-agent--run-create
               :progress-state (che-agent-progress-state-create)
               :on-event (lambda (event)
                           (push (plist-get event :type) events)))))
    (cl-letf (((symbol-function 'che-tool-caller-call-resource-accesses)
               (lambda (call)
                 (if (equal (plist-get call :name) "apply_patch")
                     '((:resource "file:a" :mode write))
                   '((:resource "file:a" :mode read))))))
      (che-agent--observe-progress
       run
       '((:name "apply_patch") (:name "files_read") (:name "files_read"))
       '("Error: no match" "one" "one")
       '(nil nil nil)
       '(t nil nil)
       '(untracked untracked untracked))
      (should (memq 'stagnation-detected events))
      (should (che-agent-progress-state-reminder
               (che-agent-run-state-progress-state run)))
      (che-agent--observe-progress
       run '((:name "apply_patch")) '("updated") '(nil) '(nil) '(changed))
      (should (memq 'stagnation-recovered events))
      (should-not (che-agent-progress-state-reminder
                   (che-agent-run-state-progress-state run))))))

(ert-deftest che-agent-loop-no-op-write-cannot-recover-stagnation ()
  (let* ((che-agent-progress-inspection-warning-threshold 2)
         (che-agent-progress-inspection-stop-threshold 3)
         events
         (run (che-agent--run-create
               :progress-state (che-agent-progress-state-create)
               :on-event (lambda (event)
                           (push (plist-get event :type) events)))))
    (cl-letf (((symbol-function 'che-tool-caller-call-resource-accesses)
               (lambda (call)
                 (list (list :resource "file:a"
                             :mode (if (string= (plist-get call :name)
                                               "files_read")
                                       'read
                                     'write))))))
      (che-agent--observe-progress
       run
       '((:name "files_read") (:name "files_read"))
       '("one" "one") '(nil nil) '(nil nil) '(untracked untracked))
      (should (memq 'stagnation-detected events))
      (che-agent--observe-progress
       run '((:name "files_replace")) '("unchanged") '(nil) '(nil)
       '(unchanged))
      (should-not (memq 'stagnation-recovered events))
      (che-agent--observe-progress
       run '((:name "files_replace")) '("updated") '(nil) '(nil) '(changed))
      (should (memq 'stagnation-recovered events))
      (should-not (che-agent-progress-state-stop-reason
                   (che-agent-run-state-progress-state run))))))

(ert-deftest che-agent-loop-stops-warning-no-op-write-inspection-churn ()
  (let* ((che-agent-progress-inspection-warning-threshold 2)
         (che-agent-progress-inspection-stop-threshold 3)
         events
         (run (che-agent--run-create
               :progress-state (che-agent-progress-state-create)
               :on-event (lambda (event)
                           (push (plist-get event :type) events)))))
    (cl-letf (((symbol-function 'che-tool-caller-call-resource-accesses)
               (lambda (call)
                 (list (list :resource "file:a"
                             :mode (if (string= (plist-get call :name)
                                               "files_read")
                                       'read
                                     'write))))))
      (che-agent--observe-progress
       run
       '((:name "files_read") (:name "files_read")
         (:name "files_replace") (:name "files_replace")
         (:name "files_replace"))
       '("one" "one" "unchanged" "unchanged" "unchanged")
       '(nil nil nil nil nil)
       '(nil nil nil nil nil)
       '(untracked untracked unchanged unchanged unchanged))
      (should (memq 'stagnation-detected events))
      (should (memq 'stagnation-stopped events))
      (che-agent--observe-progress
       run '((:name "files_replace")) '("updated") '(nil) '(nil) '(changed))
      (should-not (memq 'stagnation-recovered events))
      (should (che-agent-progress-state-stop-reason
               (che-agent-run-state-progress-state run))))))

(ert-deftest che-agent-progress-stops-a-refused-tool-from-looping ()
  "A refusal is a boundary, not a hint to try another path.

A refused tool was retried with a new path again and again: each call was valid,
each was refused, and nothing counted because the refusals were not the same
inspection.  The second refusal now tells the model so in the request it is about
to receive, and the fourth ends the run."
  (let ((state (che-agent-progress-state-create))
        (refusal (che-agent-progress-test--refusal
                  "files_list" 'boundary "Access denied: path outside allowed")))
    (should-not
     (che-agent-progress-observe state 'refusal "files_list:boundary" refusal))
    (let ((event (che-agent-progress-observe
                  state 'refusal "files_list:boundary" refusal)))
      (should event)
      (should (eq (plist-get event :event) 'stagnation-detected))
      (should (eq (plist-get event :refusal-class) 'boundary))
      (should (equal (plist-get event :tool) "files_list"))
      (should (equal (plist-get event :refusal-count) 2))
      (should (string-match-p "boundary of this session"
                              (che-agent-progress-state-reminder state)))
      (should (string-match-p "another path"
                              (che-agent-progress-state-reminder state))))
    ;; Inspecting something else is not progress: the loop continues.
    (che-agent-progress-observe state 'inspection "some/file.el")
    (should-not
     (che-agent-progress-observe state 'refusal "files_list:boundary" refusal))
    ;; The fourth ends the run with a reason naming tool, class and boundary.
    (let ((event (che-agent-progress-observe
                  state 'refusal "files_list:boundary" refusal)))
      (should (eq (plist-get event :event) 'stagnation-stopped))
      (should (eq (plist-get event :refusal-class) 'boundary))
      (let ((reason (che-agent-progress-state-stop-reason state)))
        (should reason)
        (should (string-match-p "files_list" reason))
        (should (string-match-p "boundary" reason))
        (should (string-match-p "path outside allowed" reason))))))

(ert-deftest che-agent-progress-a-real-change-clears-the-refusal-count ()
  "Making something happen is the signal that the model changed approach."
  (let ((state (che-agent-progress-state-create))
        (refusal (che-agent-progress-test--refusal "files_list" 'boundary)))
    (che-agent-progress-observe state 'refusal "files_list:boundary" refusal)
    (che-agent-progress-observe state 'refusal "files_list:boundary" refusal)
    (should (= 2 (che-agent-progress-state-same-refusal-count state)))
    (che-agent-progress-observe state 'progress nil)
    (should (= 0 (che-agent-progress-state-same-refusal-count state)))
    ;; And the count starts over rather than resuming where it was.
    (should-not
     (che-agent-progress-observe state 'refusal "files_list:boundary" refusal))
    (should (= 1 (che-agent-progress-state-same-refusal-count state)))))

(ert-deftest che-agent-progress-different-refusals-do-not-accumulate ()
  "Two different operations refused once each is not one refused twice.

The class is part of the identity: a boundary refusal and a contract refusal of
the same tool are different operations."
  (let ((state (che-agent-progress-state-create)))
    (should-not
     (che-agent-progress-observe
      state 'refusal "files_read:boundary"
      (che-agent-progress-test--refusal "files_read" 'boundary)))
    (should-not
     (che-agent-progress-observe
      state 'refusal "files_list:boundary"
      (che-agent-progress-test--refusal "files_list" 'boundary)))
    (should-not
     (che-agent-progress-observe
      state 'refusal "files_list:contract"
      (che-agent-progress-test--refusal "files_list" 'contract)))
    (should (= 1 (che-agent-progress-state-same-refusal-count state)))
    (should (equal "files_list:contract"
                   (che-agent-progress-state-last-refusal-key state)))))

(ert-deftest che-agent-progress-refusal-state-round-trips ()
  "The refusal count is durable, so a restarted run does not start over."
  (let ((state (che-agent-progress-state-create))
        (refusal (che-agent-progress-test--refusal "files_list" 'boundary)))
    (che-agent-progress-observe state 'refusal "files_list:boundary" refusal)
    (che-agent-progress-observe state 'refusal "files_list:boundary" refusal)
    (let ((restored (che-agent-progress-state-from-alist
                     (che-agent-progress-state-to-alist state))))
      (should (= 2 (che-agent-progress-state-same-refusal-count restored)))
      (should (equal "files_list:boundary"
                     (che-agent-progress-state-last-refusal-key restored))))))

(ert-deftest che-agent-progress-rejects-inexact-durable-state ()
  (should-error (che-agent-progress-state-from-alist
                '((lastInspectionKey . "some/file") (sameInspectionCount . 3))))
  (let ((data (che-agent-progress-state-to-alist (che-agent-progress-state-create))))
    (setcdr (assq 'repeatRemaining data) 25)
    (should-error (che-agent-progress-state-from-alist data))))

(defun che-agent-progress-test--submit (state arguments)
  "Submit ARGUMENTS with a deterministic pure-state operation normalizer."
  (che-agent-progress-report state arguments (lambda (_) "poll")))

(defun che-agent-progress-test--report (&optional repeats evidence finding)
  (append
   (list (cons "objective" "Find the cause")
         (cons "finding" (or finding "A bounded observation is needed"))
         (cons "evidence" (or evidence []))
         (cons "next_action" "Observe then decide")
         (cons "repeat_calls" (or repeats 0))
         (cons "stop_condition" "Stop when state settles or budget expires"))
   (when (> (or repeats 0) 0)
     (copy-tree '(("repeat_call" . (("name" . "files_read")
                                     ("arguments" . (("path" . "poll"))))))))))

(ert-deftest che-agent-progress-changing-commands-requires-task-review ()
  (let ((state (che-agent-progress-state-create)))
    (dotimes (i 12)
      (che-agent-progress-observe state 'inspection (format "new-command-%d" i)))
    (should (che-agent-progress-state-reminder state))
    (dotimes (i 12)
      (che-agent-progress-observe state 'inspection (format "another-%d" i)))
    (should (che-agent-progress-state-stop-reason state))))

(ert-deftest che-agent-progress-repeat-intent-is-bounded-and-durable ()
  (let ((state (che-agent-progress-state-create)))
    (che-agent-progress-test--submit state (che-agent-progress-test--report 24))
    (dotimes (_ 12) (che-agent-progress-observe state 'inspection "poll"))
    (setq state (che-agent-progress-state-from-alist
                 (che-agent-progress-state-to-alist state)))
    (should (= 12 (che-agent-progress-state-repeat-remaining state)))
    (should-error (che-agent-progress-test--submit state (che-agent-progress-test--report 1)))
    (dotimes (_ 12) (che-agent-progress-observe state 'inspection "poll"))
    (should-not (che-agent-progress-state-stop-reason state))
    (dotimes (_ 12) (che-agent-progress-observe state 'inspection "poll"))
    (should (che-agent-progress-state-stop-reason state))))

(ert-deftest che-agent-progress-report-invalid-field-is-actionable-and-atomic ()
  "Reject the oversized field precisely without exposing content or spending evidence."
  (let* ((state (che-agent-progress-state-create))
         (finding (concat (make-string 1000 ?x) "private-diagnostic-content-marker"))
         (report (che-agent-progress-test--report 0 ["read-1"] finding)))
    (che-agent-progress-record-evidence state "read-1" "successful-result")
    (let* ((before (che-agent-progress-state-to-alist state))
           (failure (should-error (che-agent-progress-test--submit state report)))
           (message (error-message-string failure)))
      (should (string-match-p "finding has 1033 characters; maximum 1000" message))
      (should-not (string-match-p "private-diagnostic-content-marker" message))
      (should (equal before (che-agent-progress-state-to-alist state))))
    (setcdr (assoc "finding" report) (make-string 1000 ?x))
    (che-agent-progress-test--submit state report)
    (should (member (secure-hash 'sha256 (make-string 1000 ?x))
                    (che-agent-progress-state-findings state)))))

(ert-deftest che-agent-progress-report-needs-new-successful-evidence ()
  (let ((state (che-agent-progress-state-create)))
    (should-error (che-agent-progress-test--submit state (che-agent-progress-test--report)))
    (should-error (che-agent-progress-test--submit state
                    (che-agent-progress-test--report 0 ["missing"])))
    (che-agent-progress-record-evidence state "call-1" "output-1")
    (dotimes (_ 6) (che-agent-progress-observe state 'inspection "same"))
    (che-agent-progress-test--submit state
      (che-agent-progress-test--report 0 ["call-1"] "Found cause"))
    (should-not (che-agent-progress-state-reminder state))
    (che-agent-progress-record-evidence state "call-2" "output-1")
    (should-error (che-agent-progress-test--submit state
                    (che-agent-progress-test--report 0 ["call-2"] "Reworded cause")))
    (che-agent-progress-record-evidence state "call-3" "output-2")
    (should-error (che-agent-progress-test--submit state
                    (che-agent-progress-test--report 0 ["call-3"] "Found cause")))
    (che-agent-progress-test--submit state
      (che-agent-progress-test--report 0 ["call-3"] "Confirmed narrow candidate"))
    (should (= 0 (che-agent-progress-state-review-count state)))))

(ert-deftest che-agent-progress-intent-does-not-clear-refusals ()
  (let ((state (che-agent-progress-state-create))
        (refusal (che-agent-progress-test--refusal "files_read" 'boundary)))
    (dotimes (_ 2) (che-agent-progress-observe state 'refusal "read:boundary" refusal))
    (che-agent-progress-test--submit state (che-agent-progress-test--report 10))
    (should (= 2 (che-agent-progress-state-same-refusal-count state)))
    (should (che-agent-progress-state-reminder state))
    (dotimes (_ 2) (che-agent-progress-observe state 'refusal "read:boundary" refusal))
    (should (che-agent-progress-state-stop-reason state))
    (should-error (che-agent-progress-test--submit state (che-agent-progress-test--report 1)))))

(ert-deftest che-agent-progress-distinct-process-semantics-and-prepared-calls ()
  (require 'che-tool-process)
  (cl-letf (((symbol-function 'che-tool-caller-call-resource-accesses)
             (lambda (_) '((:resource "tool:process_run" :mode read)))))
    (let* ((call '(:name "process_run" :arguments
                  (("operation" . "process_run") ("executable" . "ls")
                   ("argv" . ["a"]) ("directory" . "/tmp")
                   ("environmentKeys" . []) ("reads" . []) ("writes" . [])
                   ("timeoutMs" . 1000))))
           (other (copy-tree call))
           (prepared (list :name "process_run" :arguments
                           (list (cons "__normalized_plan"
                                       (che-tool-process--normalized-plan call))))))
      (should (equal (che-agent--progress-inspection-key call)
                     (che-agent--progress-inspection-key prepared)))
      (setcdr (assoc "timeoutMs" (plist-get other :arguments)) 9000)
      (should (equal (che-agent--progress-inspection-key call)
                     (che-agent--progress-inspection-key other)))
      (setcdr (assoc "argv" (plist-get other :arguments)) ["b"])
      (should-not (equal (che-agent--progress-inspection-key call)
                         (che-agent--progress-inspection-key other))))))

(ert-deftest che-agent-progress-outcome-change-is-not-repeat ()
  (let ((run (che-agent--run-create :progress-state (che-agent-progress-state-create))))
    (cl-letf (((symbol-function 'che-tool-caller-call-resource-accesses)
               (lambda (_) '((:resource "file:a" :mode read)))))
      (dotimes (i 10)
        (che-agent--observe-progress run '((:id "read" :name "files_read"))
                                    (list (format "output-%d" i)) '(nil) '(nil) '(untracked)))
      (should (= 1 (che-agent-progress-state-same-inspection-count
                    (che-agent-run-state-progress-state run))))
      (should-not (che-agent-progress-state-stop-reason
                   (che-agent-run-state-progress-state run))))))

(ert-deftest che-agent-progress-provenance-is-not-new-output ()
  (let* ((call '(:name "process_run"))
         (a (che-tool-caller--stringify-result
             '((operation . "process_run") (digest . "abc")
               (stages . (((executionId . "execution-1") (command . ("ls" "a"))
                           (status . "completed") (exitCode . 0)
                           (stdout . "unchanged") (stderr . "")))))))
         (b (che-tool-caller--stringify-result
             '((operation . "process_run") (digest . "def")
               (stages . (((executionId . "execution-2") (command . ("tail" "b"))
                           (status . "completed") (exitCode . 0)
                           (stdout . "unchanged") (stderr . ""))))))))
    (should (equal (che-agent--progress-result-digest (concat "Evidence ID: event-1\n" a) call)
                   (che-agent--progress-result-digest (concat "Evidence ID: event-2\n" b) call)))
    (should-not (equal (che-agent--progress-result-digest "- digest: abc\n")
                       (che-agent--progress-result-digest "- digest: def\n")))))

(ert-deftest che-agent-progress-real-incident-shaped-batch-does-not-false-stop ()
  "Different direct processes without precise accesses remain distinct."
  (let ((run (che-agent--run-create :progress-state (che-agent-progress-state-create))))
    (cl-letf (((symbol-function 'che-tool-caller-call-resource-accesses)
               (lambda (_) '((:resource "tool:process_run" :mode read)))))
      (dotimes (i 12)
        (let ((call (list :id (format "call-%d" i) :name "process_run"
                          :arguments
                          (list '("operation" . "process_run")
                                (cons "executable" (if (zerop (% i 2)) "ls" "tail"))
                                (cons "argv" (vector (format "file-%d" i)))
                                '("directory" . "/tmp") '("environmentKeys" . [])
                                '("reads" . []) '("writes" . []) '("timeoutMs" . 1000)))))
          (che-agent--observe-progress run (list call) '("observed")
                                      '(nil) '(nil) '(untracked))))
      (should-not (che-agent-progress-state-stop-reason
                   (che-agent-run-state-progress-state run)))
      (should (che-agent-progress-state-reminder
               (che-agent-run-state-progress-state run))))))

(ert-deftest che-agent-progress-mixed-control-recovers-without-effects ()
  "Mixed declarations get protocol feedback, not effects or premature termination."
  (dolist (mixed '(prose tool))
    (let* ((calls (list nil)) ordinary run
           (report (list :id "intent-mixed" :name "progress_report"
                         :arguments (che-agent-progress-test--report 8)))
           (response (if (eq mixed 'prose)
                         (list :content "Explain the next step" :tool-calls (list report))
                       (list :content "" :tool-calls
                             (list report '(:id "side-effect" :name "demo"
                                            :arguments nil))))))
      (cl-letf (((symbol-function 'che-llm-request-async)
                 (che-agent-test--stub-transport
                  (list response
                        (list :content "" :tool-calls
                              (list (plist-put (copy-tree report) :id "intent-fixed")))
                        '(:content "done")) calls))
                ((symbol-function 'che-tool-caller-execute-async)
                 (lambda (&rest _) (setq ordinary t) (error "No mixed call may execute"))))
        (setq run (che-agent-test--start-and-settle
                   (list :provider 'kimi-code
                         :session (che-session-create "Progress control" 'kimi-code)
                         :messages (list (che-agent-test--user-message))
                         :on-event #'ignore))))
      (should-not (che-agent-run-state-reason run))
      (should (eq 'completed (che-agent-run-state-status run)))
      (should-not ordinary)
      (should (= 3 (length (car calls))))
      (should (= 8 (che-agent-progress-state-repeat-remaining
                    (che-agent-run-state-progress-state run))))
      (should (seq-some
               (lambda (message)
                 (string-match-p "No calls in this response were executed"
                                 (or (che-message-content message) "")))
               (che-agent-run-state-messages run))))))

(ert-deftest che-agent-progress-report-control-is-kernel-owned ()
  (let ((calls (list nil)) ordinary run)
    (cl-letf (((symbol-function 'che-llm-request-async)
               (che-agent-test--stub-transport
                (list (list :content "" :tool-calls
                            (list (list :id "intent-1" :name "progress_report"
                                        :arguments (che-agent-progress-test--report 8))))
                      '(:content "done")) calls))
              ((symbol-function 'che-tool-caller-execute-async)
               (lambda (&rest _) (setq ordinary t) (error "Not an ordinary tool"))))
      (setq run (che-agent-test--start-and-settle
                 (list :provider 'kimi-code
                         :session (che-session-create "Progress control" 'kimi-code)
                       :messages (list (che-agent-test--user-message))
                       :on-event #'ignore))))
    (should-not (che-agent-run-state-reason run))
    (should (che-agent-run-state-done run))
    (should-not ordinary)
    (should (= 8 (che-agent-progress-state-repeat-remaining
                  (che-agent-run-state-progress-state run))))
    (should (= 2 (length (car calls))))))

(ert-deftest che-agent-progress-advertisement-and-guidance ()
  (let ((names (mapcar (lambda (definition)
                        (alist-get 'name (alist-get 'function definition)))
                      (append (che-agent--provider-tools) nil))))
    (should (member "progress_report" names))
    (should (member "run_stage_set" names)))
  (should (string-match-p "progress_report" che-agent--progress-system-note))
  (should (string-match-p "cannot renew" che-agent--progress-system-note)))

(ert-deftest che-agent-progress-bookkeeping-does-not-evade-review ()
  (let ((run (che-agent--run-create :progress-state (che-agent-progress-state-create))))
    (dotimes (_ 24)
      (che-agent--observe-progress run '((:id "plan" :name "programming_plan_create"))
                                  '("created") '(nil) '(nil) '(untracked)))
    (should (che-agent-progress-state-stop-reason
             (che-agent-run-state-progress-state run)))
    (should-not (che-agent-progress-state-evidence
                 (che-agent-run-state-progress-state run)))))

(ert-deftest che-agent-progress-failed-verification-cannot-reset-review ()
  (let* ((state (che-agent-progress-state-create))
         (run (che-agent--run-create :progress-state state)))
    (che-agent-progress-observe state 'inspection "read")
    (cl-letf (((symbol-function 'che-tool-caller-call-resource-accesses)
               (lambda (_) '((:resource "verify" :mode read)))))
      (che-agent--observe-progress run
                                  '((:id "failed" :name "programming_verification_run"))
                                  '("Error: verification failed") '(nil) '(t) '(untracked)))
    (should (= 2 (che-agent-progress-state-review-count state)))
    (should-not (che-agent-progress-state-evidence state))))

(ert-deftest che-agent-progress-evidence-report-cannot-clear-refusal-or-replenish-intent ()
  (let ((state (che-agent-progress-state-create)))
    (che-agent-progress-test--submit state (che-agent-progress-test--report 24))
    (dotimes (_ 24) (che-agent-progress-observe state 'inspection "poll"))
    (che-agent-progress-observe state 'refusal "read:boundary"
      (che-agent-progress-test--refusal "read" 'boundary))
    (che-agent-progress-record-evidence state "read" "new-result")
    (che-agent-progress-test--submit state
      (che-agent-progress-test--report 0 ["read"] "State finally settled"))
    (should (= 1 (che-agent-progress-state-same-refusal-count state)))
    (should-error (che-agent-progress-test--submit state (che-agent-progress-test--report 1)))
    (should (equal (che-agent-progress-state-to-alist state)
                   (che-agent-progress-state-to-alist
                    (che-agent-progress-state-from-alist
                     (che-agent-progress-state-to-alist state)))))))

(ert-deftest che-agent-progress-ranges-and-search-criteria-define-distinct-inspections ()
  (cl-letf (((symbol-function 'che-tool-caller-call-resource-accesses)
             (lambda (_) '((:resource "file:a" :mode read)))))
    (should-not
     (equal (che-agent--progress-inspection-key
             '(:name "files_read" :arguments (("path" . "a") ("offset" . 0))))
            (che-agent--progress-inspection-key
             '(:name "files_read" :arguments (("path" . "a") ("offset" . 20))))))
    (should-not
     (equal (che-agent--progress-inspection-key
             '(:name "files_grep" :arguments (("path" . "a") ("terms" . ["one"]))))
            (che-agent--progress-inspection-key
             '(:name "files_grep" :arguments (("path" . "a") ("terms" . ["two"]))))))))

(ert-deftest che-agent-progress-evidence-cap-does-not-forget-consumed-digests ()
  (let ((state (che-agent-progress-state-create)))
    (setf (che-agent-progress-state-used-evidence state)
          (cl-loop for i below 127 collect (format "used-%d" i)))
    (che-agent-progress-record-evidence state "new-1" "new-result-1")
    (che-agent-progress-record-evidence state "new-2" "new-result-2")
    (should-error (che-agent-progress-test--submit state
                    (che-agent-progress-test--report 0 ["new-1" "new-2"] "Two findings")))
    (should (= 127 (length (che-agent-progress-state-used-evidence state))))
    (che-agent-progress-test--submit state
      (che-agent-progress-test--report 0 ["new-1"] "One finding"))
    (should (= 128 (length (che-agent-progress-state-used-evidence state))))
    (should-error (che-agent-progress-test--submit state
                    (che-agent-progress-test--report 0 ["new-2"] "Another finding")))))

(ert-deftest che-agent-progress-unstructured-process-outcomes-remain-observable ()
  (dolist (result '("observed" "Error: program failed" "null" "- stages: null"))
    (should (stringp (che-agent--progress-result-digest result '(:name "process_run"))))))

(ert-deftest che-agent-progress-durable-json-roundtrip-preserves-consumption ()
  (let ((state (che-agent-progress-state-create))
        (json-object-type 'alist) (json-key-type 'symbol) (json-array-type 'vector))
    (che-agent-progress-test--submit state (che-agent-progress-test--report 8))
    (dotimes (_ 3) (che-agent-progress-observe state 'inspection "poll"))
    (che-agent-progress-record-evidence state "call" "result")
    (che-agent-progress-test--submit state
      (che-agent-progress-test--report 0 ["call"] "A new state was observed"))
    (let ((restored (che-agent-progress-state-from-alist
                     (json-read-from-string
                      (json-encode (che-agent-progress-state-to-alist state))))))
      (should (equal (che-agent-progress-state-to-alist state)
                     (che-agent-progress-state-to-alist restored)))
      (should (= 3 (che-agent-progress-state-repeat-spent restored)))
      (should (= 5 (che-agent-progress-state-repeat-remaining restored))))))

(ert-deftest che-agent-progress-generic-digest-arguments-remain-semantic ()
  (cl-letf (((symbol-function 'che-tool-caller-call-resource-accesses)
             (lambda (_) '((:resource "lookup" :mode read)))))
    (should-not
     (equal (che-agent--progress-inspection-key
             '(:name "lookup" :arguments (("digest" . "one"))))
            (che-agent--progress-inspection-key
             '(:name "lookup" :arguments (("digest" . "two"))))))))

(ert-deftest che-agent-progress-visible-reference-is-accepted ()
  "The exact reference shown to a model is accepted without guessing IDs."
  (let* ((call '(:id "call-readable" :name "files_read"))
         (run (che-agent--run-create :progress-state (che-agent-progress-state-create)))
         (result (che-agent--result-with-evidence-id "observed cause" "event-other" "call-readable")))
    (should (string-match "Progress call ID: \\([^\n]+\\)" result))
    (let ((reference (match-string 1 result)))
      (cl-letf (((symbol-function 'che-tool-caller-call-resource-accesses)
                 (lambda (_) '((:resource "file:a" :mode read)))))
        (che-agent--observe-progress run (list call) (list result) '(nil) '(nil) '(untracked)))
      (should (che-agent-progress-report
               (che-agent-run-state-progress-state run)
               (che-agent-progress-test--report 0 (vector reference) "Found cause"))))
    (should (equal (che-agent--progress-result-digest result)
                   (che-agent--progress-result-digest "observed cause")))))

(ert-deftest che-agent-progress-work-note-mutation-is-only-bookkeeping ()
  "Writing a note does not establish progress even when its content changes."
  (should (eq 'neutral
              (che-agent--progress-tool-kind
               '(:name "programming_work_note_upsert") nil 'changed))))

(ert-deftest che-agent-progress-goal-contract-is-bookkeeping ()
  "Goal creation cannot replace real progress or evidence-backed reporting."
  (should (eq 'neutral
              (che-agent--progress-tool-kind
               '(:name "programming_goal_create") nil 'changed))))

(ert-deftest che-agent-progress-wrong-namespace-guides-without-state-change ()
  "Reject lifecycle IDs and guide recovery using exact retained call IDs."
  (let ((state (che-agent-progress-state-create)))
    (che-agent-progress-record-evidence state "provider-opaque-id" "fresh-result")
    (setf (che-agent-progress-state-review-count state) 12
          (che-agent-progress-state-same-refusal-count state) 2
          (che-agent-progress-state-repeat-spent state) 3)
    (let* ((before (copy-tree (che-agent-progress-state-to-alist state) t))
           (failure (should-error
                     (che-agent-progress-test--submit state
                       (che-agent-progress-test--report 0 ["event-other"] "Found cause"))))
           (text (error-message-string failure)))
      (should (string-match-p "Progress call ID" text))
      (should (string-match-p "Lifecycle Evidence IDs are not progress references" text))
      (should (string-match-p "provider-opaque-id" text))
      (should (equal before (che-agent-progress-state-to-alist state))))
    (should (che-agent-progress-test--submit state
              (che-agent-progress-test--report 0 ["provider-opaque-id"] "Found cause")))
    (should (= 2 (che-agent-progress-state-same-refusal-count state)))
    (should (= 3 (che-agent-progress-state-repeat-spent state)))))

(ert-deftest che-agent-progress-recovery-hints-bound-unused-references ()
  "Hints exclude consumed digests, bound IDs and never expose result bodies."
  (let ((state (che-agent-progress-state-create)))
    (dotimes (i 12)
      (che-agent-progress-record-evidence state (format "opaque-%02d" i)
                                          (format "private-result-%d" i)))
    (setf (che-agent-progress-state-used-evidence state) '("private-result-11"))
    (let ((text (error-message-string
                 (should-error (che-agent-progress-test--submit state
                                 (che-agent-progress-test--report 0 ["event-bad"] "Cause"))))))
      (should (string-match-p "opaque-10" text))
      (should (string-match-p "opaque-03" text))
      (should-not (string-match-p "opaque-11\\|opaque-02\\|private-result" text)))
    (setf (che-agent-progress-state-used-evidence state)
          (mapcar (lambda (entry) (aref entry 1))
                  (che-agent-progress-state-evidence state)))
    (let ((text (error-message-string
                 (should-error (che-agent-progress-test--submit state
                                 (che-agent-progress-test--report 0 ["event-bad"] "Cause"))))))
      (should (string-match-p "No unused successful Progress call IDs are retained" text))
      (should-not (string-match-p "opaque-" text)))))

(ert-deftest che-agent-progress-batch-refusals-count-decision-opportunities ()
  "One preplanned batch cannot represent four informed retry decisions."
  (let* ((state (che-agent-progress-state-create))
         (run (che-agent--run-create :progress-state state))
         (calls (cl-loop for index below 4
                         collect (list :id (format "batch-%d" index)
                                       :name "files_replace")))
         (refusal (list :class 'contract :reason 'file-not-read
                        :text "File must be read before it is modified")))
    (dotimes (batch 4)
      (che-agent--observe-progress
       run calls (make-list 4 "refused") (make-list 4 refusal)
       (make-list 4 t) (make-list 4 nil))
      (should (= (1+ batch)
                 (che-agent-progress-state-same-refusal-count state)))
      (if (< batch 3)
          (should-not (che-agent-progress-state-stop-reason state))
        (should (string-match-p
                 "files_replace: contract"
                 (che-agent-progress-state-stop-reason state)))))))

(provide 'test-che-agent-progress)
;;; test-che-agent-progress.el ends here

(ert-deftest che-agent-progress-accepted-report-clears-inspection-reminder-after-isolated-refusal ()
  (let ((state (che-agent-progress-state-create)))
    (che-agent-progress-observe state 'refusal "process_run:boundary"
                                (che-agent-progress-test--refusal "process_run" 'boundary))
    (che-agent-progress--warning state "inspection review")
    (che-agent-progress-record-evidence state "fresh" "new evidence")
    (che-agent-progress-test--submit state
                              (che-agent-progress-test--report 0 ["fresh"] "New finding"))
    (should-not (che-agent-progress-state-reminder state))
    (should (= 1 (che-agent-progress-state-same-refusal-count state)))
    (dotimes (_ 3)
      (che-agent-progress-observe state 'refusal "process_run:boundary"
                                  (che-agent-progress-test--refusal "process_run" 'boundary)))
    (should (che-agent-progress-state-stop-reason state))))

(ert-deftest che-agent-progress-accepted-report-replaces-inspection-request-with-refusal-warning ()
  (let ((state (che-agent-progress-state-create)))
    (dotimes (_ 2)
      (che-agent-progress-observe state 'refusal "process_run:boundary"
                                  (che-agent-progress-test--refusal "process_run" 'boundary)))
    (che-agent-progress--warning state "inspection review")
    (che-agent-progress-record-evidence state "fresh" "new evidence")
    (che-agent-progress-test--submit state
                              (che-agent-progress-test--report 0 ["fresh"] "New finding"))
    (should (= 2 (che-agent-progress-state-same-refusal-count state)))
    (should (string-match-p "refusal is a boundary" (che-agent-progress-state-reminder state)))
    (should-not (string-match-p "Call progress_report" (che-agent-progress-state-reminder state)))))

(ert-deftest che-agent-progress-contract-warning-allows-correction-not-disable ()
  (let ((state (che-agent-progress-state-create)))
    (dotimes (_ 2)
      (che-agent-progress-observe state 'refusal "process_run:contract"
                                  (che-agent-progress-test--refusal "process_run" 'contract)))
    (should (string-match-p "does not disable the tool" (che-agent-progress-state-reminder state)))
    (che-agent-progress-refresh-accepted-report-reminder state)
    (should (string-match-p "Correct the indicated fields" (che-agent-progress-state-reminder state)))
    (should-not (string-match-p "refusal is a boundary" (che-agent-progress-state-reminder state)))))

(ert-deftest che-agent-progress-success-recovers-only-same-tool-contract ()
  (dolist (case '((contract nil 0) (contract t 2) (boundary nil 2) (authorization nil 2)))
    (let* ((state (che-agent-progress-state-create))
           (run (che-agent--run-create :progress-state state))
           (class (car case))
           (key (format "process_run:%s" class)))
      (dotimes (_ 2)
        (che-agent-progress-observe state 'refusal key
                                    (che-agent-progress-test--refusal "process_run" class)))
      (setf (che-agent-progress-state-review-count state) 3)
      (should-not (che-agent-progress-recover-contract state "files_read"))
      (cl-letf (((symbol-function 'che-tool-caller-call-resource-accesses)
                 (lambda (_) '((:resource "observe" :mode read))))
                ((symbol-function 'che-agent--emit) #'ignore))
        (che-agent--observe-progress run '((:id "valid" :name "process_run"))
                                    '("observed") '(nil) (list (cadr case)) '(untracked)))
      (should (= (nth 2 case) (che-agent-progress-state-same-refusal-count state)))
      (should (= 4 (che-agent-progress-state-review-count state)))
      (when (= 0 (nth 2 case)) (should-not (che-agent-progress-state-reminder state))))))

(ert-deftest che-agent-progress-repeat-target-does-not-exempt-unrelated-inspections ()
  "Polling intent cannot subsidize a changing sequence of source searches."
  (let* ((state (che-agent-progress-state-create))
         (run (che-agent--run-create :progress-state state))
         (target '(:id "poll" :name "files_read" :arguments (("path" . "poll")))))
    (cl-letf (((symbol-function 'che-tool-caller-call-resource-accesses)
               (lambda (_) '((:resource "file:poll" :mode read)))))
      (che-agent-progress-report state (che-agent-progress-test--report 8)
                                #'che-agent--progress-operation-key)
      (dotimes (i 12)
        (che-agent--observe-progress
         run (list (list :id (format "search-%d" i) :name "files_grep"
                         :arguments (list (cons "path" "poll")
                                          (cons "terms" (vector (format "new-%d" i))))))
         '("new source result") '(nil) '(nil) '(untracked)))
      (should (= 12 (che-agent-progress-state-review-count state)))
      (should (che-agent-progress-review-reminder state))
      (should (= 8 (che-agent-progress-state-repeat-remaining state)))
      (should (= 0 (che-agent-progress-state-repeat-spent state)))
      (dotimes (i 8)
        (che-agent--observe-progress run (list target) (list (format "state-%d" i))
                                    '(nil) '(nil) '(untracked)))
      (should (= 0 (che-agent-progress-state-repeat-remaining state)))
      (should (= 8 (che-agent-progress-state-repeat-spent state)))
      (should (= 12 (che-agent-progress-state-review-count state)))
      (should-not (che-agent-progress-state-stop-reason state)))))

(ert-deftest che-agent-progress-repeat-target-argument-drift-is-not-polling ()
  "The same tool on a different file cannot consume a polling declaration."
  (let* ((state (che-agent-progress-state-create))
         (run (che-agent--run-create :progress-state state)))
    (cl-letf (((symbol-function 'che-tool-caller-call-resource-accesses)
               (lambda (_) '((:resource "file:poll" :mode read)))))
      (che-agent-progress-report state (che-agent-progress-test--report 8)
                                #'che-agent--progress-operation-key)
      (dotimes (i 24)
        (che-agent--observe-progress
         run (list (list :id (format "read-%d" i) :name "files_read"
                         :arguments (list (cons "path" (format "source-%d" i)))))
         '("source") '(nil) '(nil) '(untracked)))
      (should (che-agent-progress-state-stop-reason state))
      (should (= 8 (che-agent-progress-state-repeat-remaining state)))
      (should (= 0 (che-agent-progress-state-repeat-spent state))))))

(ert-deftest che-agent-progress-repeat-target-validation-is-atomic ()
  (let* ((state (che-agent-progress-state-create))
         (report (che-agent-progress-test--report 8)))
    (che-agent-progress-test--submit state report)
    (let ((before (copy-tree (che-agent-progress-state-to-alist state) t)))
      (should-error
       (che-agent-progress-report state report (lambda (_) "other-target")))
      (should (equal before (che-agent-progress-state-to-alist state)))
      (setcdr (assoc "repeat_call" report) '(("name" . "files_read")))
      (should-error (che-agent-progress-test--submit state report))
      (should (equal before (che-agent-progress-state-to-alist state))))))

(ert-deftest che-agent-progress-repeat-target-required-only-for-positive-intent ()
  (let ((state (che-agent-progress-state-create))
        (report (che-agent-progress-test--report 8)))
    (setq report (assoc-delete-all "repeat_call" report))
    (should-error (che-agent-progress-test--submit state report))
    (should (= 0 (che-agent-progress-state-repeat-remaining state)))
    (setq report (che-agent-progress-test--report 0 ["fresh"] "Found cause"))
    (che-agent-progress-record-evidence state "fresh" "result")
    (push '("repeat_call" . (("name" . "files_read") ("arguments" . nil))) report)
    (should-error (che-agent-progress-test--submit state report))
    (should-not (che-agent-progress-state-used-evidence state))))

(ert-deftest che-agent-progress-repeat-target-survives-json-and-real-progress ()
  (let ((state (che-agent-progress-state-create))
        (json-object-type 'alist) (json-key-type 'symbol) (json-array-type 'vector))
    (che-agent-progress-test--submit state (che-agent-progress-test--report 8))
    (che-agent-progress-observe state 'inspection "poll")
    (setq state (che-agent-progress-state-from-alist
                 (json-read-from-string (json-encode (che-agent-progress-state-to-alist state)))))
    (should (equal "poll" (che-agent-progress-state-repeat-key state)))
    (che-agent-progress-observe state 'inspection "unrelated")
    (should (= 7 (che-agent-progress-state-repeat-remaining state)))
    (should (= 1 (che-agent-progress-state-review-count state)))
    (che-agent-progress-observe state 'progress)
    (should-not (che-agent-progress-state-repeat-key state))
    (should (= 0 (che-agent-progress-state-repeat-remaining state)))))
