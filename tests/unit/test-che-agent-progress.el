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
             "same inspection target 5 times"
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
       '("Error: no match" "one" "two")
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
       '("one" "two") '(nil nil) '(nil nil) '(untracked untracked))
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
       '("one" "two" "unchanged" "unchanged" "unchanged")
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

(ert-deftest che-agent-progress-loads-a-record-written-before-a-counter-existed ()
  "A missing counter means zero, not an invalid record.

The progress state is durable, so adding a field must not refuse every session
that was written before it: this project has already made that mistake once with a
store whose reader required a field an older file never had."
  (let ((state (che-agent-progress-state-from-alist
                '((lastInspectionKey . "some/file.el")
                  (sameInspectionCount . 3)
                  (warningCount . 1)
                  (reminder . nil)
                  (stopReason . nil)))))
    (should (= 3 (che-agent-progress-state-same-inspection-count state)))
    (should (= 0 (che-agent-progress-state-same-refusal-count state)))
    (should-not (che-agent-progress-state-last-refusal-key state))))

(provide 'test-che-agent-progress)
;;; test-che-agent-progress.el ends here
