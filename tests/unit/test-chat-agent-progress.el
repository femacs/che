;;; test-chat-agent-progress.el --- Agent progress tests -*- lexical-binding: t -*-

(require 'ert)
(require 'cl-lib)
(require 'chat-agent-progress)
(require 'chat-agent-loop)

(ert-deftest chat-agent-progress-durable-state-roundtrips ()
  "Stagnation counters and guidance survive executable run attachment."
  (let ((state (chat-agent-progress-state-create
                :last-inspection-key "read:src"
                :same-inspection-count 3
                :warning-count 1
                :reminder "change direction"
                :stop-reason nil)))
    (should
     (equal (chat-agent-progress-state-to-alist state)
            (chat-agent-progress-state-to-alist
             (chat-agent-progress-state-from-alist
              (chat-agent-progress-state-to-alist state)))))))

(ert-deftest chat-agent-progress-tool-error-does-not-poison-read-only-research ()
  (let ((chat-agent-progress-warning-threshold 3)
        (chat-agent-progress-stop-threshold 5)
        (state (chat-agent-progress-state-create)))
    (should-not (chat-agent-progress-observe state 'error))
    (dotimes (index 12)
      (should-not
       (chat-agent-progress-observe
        state 'inspection (format "read:%d" index))))
    (should-not (chat-agent-progress-state-reminder state))
    (should-not (chat-agent-progress-state-stop-reason state))))

(ert-deftest chat-agent-progress-success-recovers-and-resets ()
  (let ((chat-agent-progress-warning-threshold 2)
        (state (chat-agent-progress-state-create)))
    (chat-agent-progress-observe state 'error)
    (chat-agent-progress-observe state 'inspection "read:a")
    (chat-agent-progress-observe state 'inspection "read:a")
    (let ((event (chat-agent-progress-observe state 'progress)))
      (should (eq (plist-get event :event) 'stagnation-recovered)))
    (should-not (chat-agent-progress-state-reminder state))
    (should-not (chat-agent-progress-state-stop-reason state))
    (should (= (chat-agent-progress-state-same-inspection-count state) 0))))

(ert-deftest chat-agent-progress-repeated-inspection-warns-then-stops ()
  (let ((chat-agent-progress-warning-threshold 3)
        (chat-agent-progress-stop-threshold 5)
        (state (chat-agent-progress-state-create))
        event)
    (dotimes (_ 3)
      (setq event (chat-agent-progress-observe
                   state 'inspection "read:same")))
    (should (eq (plist-get event :event) 'stagnation-detected))
    (should (chat-agent-progress-state-reminder state))
    (dotimes (_ 2)
      (setq event (chat-agent-progress-observe
                   state 'inspection "read:same")))
    (should (eq (plist-get event :event) 'stagnation-stopped))
    (should (string-match-p
             "same inspection target 5 times"
             (chat-agent-progress-state-stop-reason state)))))

(ert-deftest chat-agent-progress-distinct-inspections-remain-valid-research ()
  (let ((chat-agent-progress-warning-threshold 3)
        (state (chat-agent-progress-state-create)))
    (dotimes (index 8)
      (should-not
       (chat-agent-progress-observe
        state 'inspection (format "read:%d" index))))
    (should-not (chat-agent-progress-state-reminder state))))

(ert-deftest chat-agent-loop-classifies-control-write-as-neutral ()
  (cl-letf (((symbol-function 'chat-tool-caller-call-resource-accesses)
             (lambda (_call)
               '((:resource "global-write" :mode write :exclusive t)))))
    (should (eq (chat-agent--progress-tool-kind
                 '(:name "programming_plan_create") nil 'untracked)
                'neutral))
    (should (eq (chat-agent--progress-tool-kind
                 '(:name "apply_patch") nil 'changed)
                'progress))
    (should (eq (chat-agent--progress-tool-kind
                 '(:name "files_replace") nil 'unchanged)
                'inspection))
    (should (eq (chat-agent--progress-tool-kind
                 '(:name "files_read") t 'untracked)
                'error))))

(ert-deftest chat-agent-loop-emits-stagnation-and-recovery-events ()
  (let* ((chat-agent-progress-warning-threshold 2)
         events
         (run (chat-agent--run-create
               :progress-state (chat-agent-progress-state-create)
               :on-event (lambda (event)
                           (push (plist-get event :type) events)))))
    (cl-letf (((symbol-function 'chat-tool-caller-call-resource-accesses)
               (lambda (call)
                 (if (equal (plist-get call :name) "apply_patch")
                     '((:resource "file:a" :mode write))
                   '((:resource "file:a" :mode read))))))
      (chat-agent--observe-progress
       run
       '((:name "apply_patch") (:name "files_read") (:name "files_read"))
       '("Error: no match" "one" "two")
       '(t nil nil)
       '(untracked untracked untracked))
      (should (memq 'stagnation-detected events))
      (should (chat-agent-progress-state-reminder
               (chat-agent-run-state-progress-state run)))
      (chat-agent--observe-progress
       run '((:name "apply_patch")) '("updated") '(nil) '(changed))
      (should (memq 'stagnation-recovered events))
      (should-not (chat-agent-progress-state-reminder
                   (chat-agent-run-state-progress-state run))))))

(ert-deftest chat-agent-loop-no-op-write-cannot-recover-stagnation ()
  (let* ((chat-agent-progress-warning-threshold 2)
         (chat-agent-progress-stop-threshold 3)
         events
         (run (chat-agent--run-create
               :progress-state (chat-agent-progress-state-create)
               :on-event (lambda (event)
                           (push (plist-get event :type) events)))))
    (cl-letf (((symbol-function 'chat-tool-caller-call-resource-accesses)
               (lambda (call)
                 (list (list :resource "file:a"
                             :mode (if (string= (plist-get call :name)
                                               "files_read")
                                       'read
                                     'write))))))
      (chat-agent--observe-progress
       run
       '((:name "files_read") (:name "files_read"))
       '("one" "two") '(nil nil) '(untracked untracked))
      (should (memq 'stagnation-detected events))
      (chat-agent--observe-progress
       run '((:name "files_replace")) '("unchanged") '(nil) '(unchanged))
      (should-not (memq 'stagnation-recovered events))
      (chat-agent--observe-progress
       run '((:name "files_replace")) '("updated") '(nil) '(changed))
      (should (memq 'stagnation-recovered events))
      (should-not (chat-agent-progress-state-stop-reason
                   (chat-agent-run-state-progress-state run))))))

(ert-deftest chat-agent-loop-stops-warning-no-op-write-inspection-churn ()
  (let* ((chat-agent-progress-warning-threshold 2)
         (chat-agent-progress-stop-threshold 3)
         events
         (run (chat-agent--run-create
               :progress-state (chat-agent-progress-state-create)
               :on-event (lambda (event)
                           (push (plist-get event :type) events)))))
    (cl-letf (((symbol-function 'chat-tool-caller-call-resource-accesses)
               (lambda (call)
                 (list (list :resource "file:a"
                             :mode (if (string= (plist-get call :name)
                                               "files_read")
                                       'read
                                     'write))))))
      (chat-agent--observe-progress
       run
       '((:name "files_read") (:name "files_read")
         (:name "files_replace") (:name "files_replace")
         (:name "files_replace"))
       '("one" "two" "unchanged" "unchanged" "unchanged")
       '(nil nil nil nil nil)
       '(untracked untracked unchanged unchanged unchanged))
      (should (memq 'stagnation-detected events))
      (should (memq 'stagnation-stopped events))
      (chat-agent--observe-progress
       run '((:name "files_replace")) '("updated") '(nil) '(changed))
      (should-not (memq 'stagnation-recovered events))
      (should (chat-agent-progress-state-stop-reason
               (chat-agent-run-state-progress-state run))))))

(ert-deftest chat-agent-progress-stops-a-refused-tool-from-looping ()
  "A refusal is a boundary, not a hint to try another path.

A denied tool was retried with a new path again and again: each call was valid,
each was refused, and nothing counted because the refusals were not the same
inspection.  The second refusal now tells the model so in the request it is about
to receive, and the fourth ends the run."
  (let ((state (chat-agent-progress-state-create)))
    ;; One refusal is allowed to happen.
    (should-not (chat-agent-progress-observe state 'error "files_list:denied"))
    ;; The second earns a reminder that names the boundary.
    (let ((event (chat-agent-progress-observe state 'error "files_list:denied")))
      (should event)
      (should (eq (plist-get event :event) 'stagnation-detected))
      (should (string-match-p "boundary of this session"
                              (chat-agent-progress-state-reminder state)))
      (should (string-match-p "another path"
                              (chat-agent-progress-state-reminder state))))
    ;; Inspecting something else is not progress: the loop continues.
    (chat-agent-progress-observe state 'inspection "some/file.el")
    (should-not (chat-agent-progress-observe state 'error "files_list:denied"))
    ;; The fourth ends the run with a reason naming the operation.
    (let ((event (chat-agent-progress-observe state 'error "files_list:denied")))
      (should (eq (plist-get event :event) 'stagnation-stopped))
      (should (chat-agent-progress-state-stop-reason state))
      (should (string-match-p "files_list:denied"
                              (chat-agent-progress-state-stop-reason state))))))

(ert-deftest chat-agent-progress-a-real-change-clears-the-failure-count ()
  "Making something happen is the signal that the model changed approach."
  (let ((state (chat-agent-progress-state-create)))
    (chat-agent-progress-observe state 'error "files_list:denied")
    (chat-agent-progress-observe state 'error "files_list:denied")
    (should (= 2 (chat-agent-progress-state-same-failure-count state)))
    (chat-agent-progress-observe state 'progress nil)
    (should (= 0 (chat-agent-progress-state-same-failure-count state)))
    ;; And the count starts over rather than resuming where it was.
    (should-not (chat-agent-progress-observe state 'error "files_list:denied"))
    (should (= 1 (chat-agent-progress-state-same-failure-count state)))))

(ert-deftest chat-agent-progress-different-failures-do-not-accumulate ()
  "Two different operations failing once each is not one operation failing twice."
  (let ((state (chat-agent-progress-state-create)))
    (should-not (chat-agent-progress-observe state 'error "files_read:denied"))
    (should-not (chat-agent-progress-observe state 'error "files_list:denied"))
    (should (= 1 (chat-agent-progress-state-same-failure-count state)))
    (should (equal "files_list:denied"
                   (chat-agent-progress-state-last-failure-key state)))))

(ert-deftest chat-agent-progress-failure-state-round-trips ()
  "The failure count is durable, so a restarted run does not start over."
  (let ((state (chat-agent-progress-state-create)))
    (chat-agent-progress-observe state 'error "files_list:denied")
    (chat-agent-progress-observe state 'error "files_list:denied")
    (let ((restored (chat-agent-progress-state-from-alist
                     (chat-agent-progress-state-to-alist state))))
      (should (= 2 (chat-agent-progress-state-same-failure-count restored)))
      (should (equal "files_list:denied"
                     (chat-agent-progress-state-last-failure-key restored))))))

(ert-deftest chat-agent-progress-loads-a-record-written-before-a-counter-existed ()
  "A missing counter means zero, not an invalid record.

The progress state is durable, so adding a field must not refuse every session
that was written before it: this project has already made that mistake once with a
store whose reader required a field an older file never had."
  (let ((state (chat-agent-progress-state-from-alist
                '((lastInspectionKey . "some/file.el")
                  (sameInspectionCount . 3)
                  (warningCount . 1)
                  (reminder . nil)
                  (stopReason . nil)))))
    (should (= 3 (chat-agent-progress-state-same-inspection-count state)))
    (should (= 0 (chat-agent-progress-state-same-failure-count state)))
    (should-not (chat-agent-progress-state-last-failure-key state))))

(provide 'test-chat-agent-progress)
;;; test-chat-agent-progress.el ends here
