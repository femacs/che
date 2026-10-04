;;; test-send-modes.el --- Sending while something runs -*- lexical-binding: t; -*-

;;; Commentary:

;; Three meanings for pressing return during a run, and the test that
;; matters most is the one about the word "queue": mode words are read from
;; an explicit `/send' and nowhere else, because plain input reaches the
;; same handler and would otherwise lose its first word.

;;; Code:

(require 'ert)
(require 'test-helper)
(require 'che-ui)

;; ------------------------------------------------------------------
;; Reading a mode off the front of a message
;; ------------------------------------------------------------------

(ert-deftest che-send-a-mode-name-is-read-off-the-front ()
  "A leading mode name is taken as the mode, and the rest as the message."
  (should (equal '(queue . "修一下这个")
                 (che-ui--split-send-mode "queue 修一下这个")))
  (should (equal '(interrupt . "算了改这个")
                 (che-ui--split-send-mode "interrupt 算了改这个")))
  (should (equal '(incorporate . "补一句")
                 (che-ui--split-send-mode "incorporate 补一句"))))

(ert-deftest che-send-a-mode-name-alone-names-no-message ()
  "A mode with nothing after it is a mode, not a message.
Which is what makes `/send queue' a setting rather than a message whose
text happens to be a mode name."
  (should (equal '(queue . "") (che-ui--split-send-mode "queue")))
  (should (equal '(queue . "") (che-ui--split-send-mode "  queue  "))))

(ert-deftest che-send-a-word-that-is-not-a-mode-is-just-a-word ()
  "Only the three names are modes, and only exactly."
  (should-not (che-ui--split-send-mode "queued the build"))
  (should-not (che-ui--split-send-mode "queues"))
  (should-not (che-ui--split-send-mode "把这个 queue 起来"))
  (should-not (che-ui--split-send-mode "")))

(ert-deftest che-send-typed-input-keeps-its-first-word ()
  "Typing \"queue the build\" sends those three words.

The trap this exists for: plain input and `/send' reach the same handler,
so a handler that reads mode words from both would send \"the build\" and
queue it, silently eating the word the user typed."
  (let ((sent nil))
    (cl-letf (((symbol-function 'che-ui--send-user-message)
               (lambda (content &optional _parts _metadata)
                 (setq sent content)))
              ((symbol-function 'che-agent-active-p) (lambda (_) nil)))
      (let ((che-ui--input-was-typed t))
        (che-ui--command-send "queue the build for tomorrow"))
      (should (equal "queue the build for tomorrow" sent))
      ;; Asked for explicitly, it is a mode.
      (setq sent nil)
      (let ((che-ui--input-was-typed nil))
        (che-ui--command-send "incorporate the build for tomorrow"))
      (should (equal "the build for tomorrow" sent)))))

;; ------------------------------------------------------------------
;; With nothing running, the modes are the same thing
;; ------------------------------------------------------------------

(ert-deftest che-send-modes-agree-when-nothing-is-running ()
  "There is nothing to incorporate into, wait for, or interrupt."
  (dolist (mode che-ui-send-modes)
    (let ((sent nil))
      (cl-letf (((symbol-function 'che-ui--send-user-message)
                 (lambda (content &optional _parts _metadata)
                   (setq sent content)))
                ((symbol-function 'che-agent-active-p) (lambda (_) nil)))
        (che-ui--send-in-mode "问题" mode)
        (should (equal "问题" sent))))))

;; ------------------------------------------------------------------
;; queue
;; ------------------------------------------------------------------

(ert-deftest che-send-queue-waits-instead-of-injecting ()
  "Queued input does not reach the run in progress."
  (let ((incorporated nil))
    (cl-letf (((symbol-function 'che-agent-active-p) (lambda (_) t))
              ((symbol-function 'che-ui--incorporate-active-agent)
               (lambda (c) (setq incorporated c))))
      (with-temp-buffer
        (setq-local che-ui--queued-sends nil)
        (che-ui--send-in-mode "等会儿再说" 'queue)
        (should-not incorporated)
        (should (equal '("等会儿再说")
                       (mapcar #'che-ui--draft-text
                               che-ui--queued-sends)))))))

(ert-deftest che-send-queue-keeps-arrival-order-and-does-not-merge ()
  "Two queued messages become two runs, in the order they arrived.
Merging them would be `incorporate', and choosing `queue' is choosing not to."
  (let ((sent nil))
    (cl-letf (((symbol-function 'che-agent-active-p) (lambda (_) t))
              ((symbol-function 'che-ui--send-user-message)
               (lambda (c &optional _parts _metadata) (push c sent))))
      (with-temp-buffer
        (setq-local che-ui--queued-sends nil)
        (che-ui--send-in-mode "第一件" 'queue)
        (che-ui--send-in-mode "第二件" 'queue)
        (should (equal '("第一件" "第二件")
                       (mapcar #'che-ui--draft-text
                               che-ui--queued-sends)))
        (che-ui--drain-queued-sends)
        ;; Through a timer, so that it does not run inside the handler of
        ;; the run it was waiting for.
        (sit-for 0.05)
        (should (equal '("第一件") sent))
        (should (equal '("第二件")
                       (mapcar #'che-ui--draft-text
                               che-ui--queued-sends)))
        (che-ui--drain-queued-sends)
        (sit-for 0.05)
        (should (equal '("第二件" "第一件") sent))))))

(ert-deftest che-send-queue-drains-on-nothing-queued ()
  "Draining an empty queue is not an error and sends nothing."
  (with-temp-buffer
    (setq-local che-ui--queued-sends nil)
    (should-not (che-ui--drain-queued-sends))))

(ert-deftest che-send-queued-command-survives-restart-and-runs-once ()
  "A queued command keeps exact evidence but resumes its parsed payload once."
  (che-test-with-temp-dir
   (let* ((che-session-directory temp-dir)
          (session (che-session-create "durable-queue" 'kimi))
          input-id
          intake-id)
     (with-temp-buffer
       (setq-local che--current-session session)
       (che-ui-setup-buffer session)
       (setq-local che-ui--active-agent-run
                   (che-agent--run-create :provider 'kimi :model "k3-256k"))
       (goto-char (point-max))
       (insert "/send queue repair the build")
       (che-ui-send-message)
       (let* ((entry (car (che-user-input--latest-projection session)))
              (intake (car (che-requirement-scheduled-queue session))))
         (setq input-id (che-user-input-entry-id entry)
               intake-id (che-requirement-intake-id intake))
         (should (equal (che-user-input-entry-text entry)
                        "/send queue repair the build"))
         (should (equal (che-user-input-entry-dispatch-text entry)
                        "repair the build"))
         (should (eq (che-user-input-entry-outcome entry) 'queued))))
     (with-temp-buffer
       (setq-local che--current-session session)
       (che-ui-setup-buffer session)
       (should (equal '("repair the build")
                      (mapcar #'che-ui--draft-text
                              che-ui--queued-sends)))
       (cl-letf (((symbol-function 'che-ui--checkpoint-user-message) #'ignore)
                 ((symbol-function 'che-ui--redraw-conversation) #'ignore)
                 ((symbol-function 'che-ui--get-response) #'ignore))
         (che-ui--drain-queued-sends)
         (sit-for 0.05))
       (should (= 1 (seq-count
                     (lambda (message)
                       (and (eq (che-message-role message) :user)
                            (equal (che-message-content message)
                                   "repair the build")))
                     (che-session-messages session))))
       (should (eq (che-user-input-entry-outcome
                    (che-user-input-get session input-id))
                   'executed))
       (should (eq (che-requirement-intake-status
                    (che-requirement-get session intake-id))
                   'active)))
     (with-temp-buffer
       (setq-local che--current-session session)
       (che-ui-setup-buffer session)
       (should-not che-ui--queued-sends)))))

(ert-deftest che-send-queued-attachments-rebuild-from-durable-references ()
  "Restart reconstructs typed attachments without embedding their bytes."
  (che-test-with-temp-dir
   (let* ((che-session-directory temp-dir)
          (session (che-session-create "durable-parts" 'kimi))
          (digest (make-string 64 ?e))
          (part (che-content-part-create
                 :type 'image :attachment-id digest :name "screen.png"
                 :mime-type "image/png" :size 12 :sha256 digest)))
     (with-temp-buffer
       (setq-local che--current-session session)
       (setq-local che-ui--active-agent-run
                   (che-agent--run-create :provider 'kimi :model "k3-256k"))
       (che-ui--send-in-mode "look" 'queue (list part)))
     (with-temp-buffer
       (setq-local che--current-session session)
       (che-ui-setup-buffer session)
       (let ((restored (che-ui--draft-parts (car che-ui--queued-sends))))
         (should (= 1 (length restored)))
         (should (equal digest
                        (che-content-part-attachment-id (car restored)))))))))

(ert-deftest che-send-deadline-queues-and-blocks-only-at-a-safe-boundary ()
  "A typed deadline is durable and does not cancel the active atomic operation."
  (che-test-with-temp-dir
   (let* ((che-session-directory temp-dir)
          (session (che-session-create "deadline" 'kimi))
          (now-ms (round (* 1000 (float-time))))
          (deadline
           (format-time-string "%Y-%m-%dT%H:%M:%SZ"
                               (seconds-to-time (+ (float-time) 30)) t))
          (run (che-agent--run-create
                :provider 'kimi :model "k3-256k" :session session
                :task-id "task-running" :phase 'model-request
                :safe-checkpoint-at-ms (+ now-ms 60000)
                :safe-checkpoint-basis 'model-timeout)))
     (with-temp-buffer
       (setq-local che--current-session session)
       (che-ui-setup-buffer session)
       (setq-local che-ui--active-agent-run run)
       (goto-char (point-max))
       (insert (format "/deadline %s repair before release" deadline))
       (che-ui-send-message)
       (should (= 1 (length che-ui--queued-sends)))
       (should (equal "repair before release"
                      (che-ui--draft-text (car che-ui--queued-sends))))
       (let* ((intake (car (che-requirement-scheduled-queue session)))
              (entry (car (che-user-input--latest-projection session))))
         (should (eq 'urgent-deadline
                     (che-requirement-intake-preemption-class intake)))
         (should (equal "task-running"
                        (che-requirement-intake-preempted-task-id intake)))
         (should (equal deadline
                        (alist-get 'deadlineText
                                   (che-user-input-entry-dispatch-metadata entry))))
         (should (equal intake
                        (che-requirement-blocker-for-task
                         session "task-running"))))))))

(ert-deftest che-send-policy-rejection-does-not-enter-runtime-queue ()
  "Rejected queue input remains auditable but cannot execute later."
  (che-test-with-temp-dir
   (let* ((che-session-directory temp-dir)
          (session (che-session-create "rejected-queue" 'kimi)))
     (cl-letf (((symbol-function 'che-agent-active-p) (lambda (_) t))
               ((symbol-function 'che-event-publish)
                (lambda (_event) (list :decision 'block :reason "policy"))))
       (with-temp-buffer
         (setq-local che--current-session session)
         (che-ui--send-in-mode "do not run" 'queue)
         (should-not che-ui--queued-sends)))
     (let ((entry (car (che-user-input--latest-projection session)))
           (intake (car (che-requirement-list session))))
       (should (eq (che-user-input-entry-outcome entry) 'refused))
       (should (eq (che-requirement-intake-status intake) 'rejected))))))

(ert-deftest che-send-incorporate-records-the-pending-outcome-name ()
  "Active Incorporate persists its pending outcome until the boundary."
  (che-test-with-temp-dir
   (let* ((che-session-directory temp-dir)
          (session (che-session-create "incorporate-outcome" 'kimi))
          (run (che-agent--run-create :provider 'kimi :model "k3-256k"))
          admitted)
     (cl-letf (((symbol-function 'che-ui--redraw-conversation) #'ignore)
               ((symbol-function 'che-agent-incorporate)
                (lambda (_run message _point) (setq admitted message))))
       (with-temp-buffer
         (setq-local che--current-session session)
         (setq-local che-ui--active-agent-run run)
         (che-ui--send-in-mode "continue here" 'incorporate)
         (let ((entry (car (che-user-input--latest-projection session))))
           (should (eq 'incorporating
                       (che-user-input-entry-outcome entry)))
           (should-not (che-session-messages session))
           (che-ui--commit-incorporated-message admitted 1)
           (setq entry (che-user-input-get session
                                            (che-user-input-entry-id entry)))
           (should (eq 'incorporated
                       (che-user-input-entry-outcome entry)))
           (should-not che-ui--pending-incorporations)
           (should (equal '("continue here")
                          (mapcar #'che-message-content
                                  (che-session-messages session)))))))
     (should (memq 'incorporated che-user-input-outcomes))
     (should-not (memq 'inserted che-user-input-outcomes)))))

(ert-deftest che-send-summary-inputs-start-one-successor-run ()
  "Summary-stage Inputs stay ordered and enter one new Run before Queue."
  (che-test-with-temp-dir
   (let* ((che-session-directory temp-dir)
          (session (che-session-create "successor-run" 'kimi))
          (first (make-che-message :id "successor-1" :role :user
                                    :content "first"
                                    :metadata '(:source-input-id "input-1"
                                                :incorporation-run-id "source-run")
                                    :timestamp (current-time)))
          (second (make-che-message :id "successor-2" :role :user
                                     :content "second"
                                     :metadata '(:source-input-id "input-2"
                                                 :incorporation-run-id "source-run")
                                     :timestamp (current-time)))
          (response-count 0))
     (with-temp-buffer
       (setq-local che--current-session session)
       (setq-local che-ui--pending-incorporations (list first second))
       (cl-letf (((symbol-function 'che-ui--redraw-conversation) #'ignore)
                 ((symbol-function 'che-ui--get-response)
                  (lambda () (cl-incf response-count))))
         (should (che-ui--start-successor-incorporations
                  (list first second)))
         (che-test-store-wait (lambda () (= 1 response-count)))
         (should (= 1 response-count))
         (should-not che-ui--pending-incorporations)
         (should (equal '("first" "second")
                        (mapcar #'che-message-content
                                (che-session-messages session))))
         (should (equal '(1 1)
                        (mapcar #'che-transcript-turn
                                (che-session-messages session)))))))))

(ert-deftest che-send-restart-resumes-one-durable-successor-admission ()
  "A terminal source Run resumes its exact pending Successor Run once."
  (che-test-with-temp-dir
   (let* ((che-session-directory temp-dir)
          (session (che-session-create "successor-restart" 'kimi))
          (run-id "source-run")
          (run (che-agent--run-create
                :session session :run-id run-id :provider 'kimi
                :model "k3-256k" :run-stage 'summary))
          restored
          reserved-run-id)
     (let* ((opened (che-run-intervention-open session run-id :phase 'preparing))
            (_committed (che-model-storage-test--settle opened))
            (record (che-run-intervention-current session run-id)))
       (cl-letf (((symbol-function 'che-ui--redraw-conversation) #'ignore)
                 ((symbol-function 'che-agent-incorporate) #'ignore))
         (with-temp-buffer
           (setq-local che--current-session session)
           (setq-local che-ui--active-agent-run run)
           (che-ui--send-in-mode "continue after summary" 'incorporate)))
       (let ((entry (car (che-user-input--latest-projection session))))
         (should (eq 'incorporation (che-user-input-entry-action entry)))
         (should (eq 'incorporating (che-user-input-entry-outcome entry)))
         (should (equal '((kind . "successor-run"))
                        (alist-get
                         'incorporationPoint
                         (che-user-input-entry-dispatch-metadata entry)))))
       (che-model-storage-test--settle
        (che-run-intervention-close
         session run-id (che-run-intervention-revision record)
         "source-run-complete" 'completed)))
     (with-temp-buffer
       (setq-local che--current-session session)
       (che-ui--restore-pending-incorporations session)
       (setq restored che-ui--recovered-successor-incorporations)
       (should (= 1 (length restored)))
       (let* ((admission (che-ui--prepare-successor-admission session restored))
              (expected-run-id
               (che-ui--successor-admission-value admission 'runId)))
         ;; This is the crash boundary: the admission is durable before any
         ;; transcript commit or model request.  Recovery reuses its Run ID.
         (che-model-storage-test--settle
          (che-session-set-metadata-async
           session che-ui--successor-admission-metadata-key admission))
         (che-test-close-owned-session-writers (list che-state-dir temp-dir))
         (setq session (che-session-load (che-session-id session))
               che--current-session session
               che-ui--recovered-successor-incorporations nil)
         (che-ui--restore-pending-incorporations session)
         (should (= 1 (length che-ui--recovered-successor-incorporations)))
         (cl-letf (((symbol-function 'che-ui--redraw-conversation) #'ignore)
                   ((symbol-function 'che-ui--get-response)
                    (lambda ()
                      (setq reserved-run-id che-ui--next-agent-run-id))))
           (che-ui--start-successor-incorporations
            che-ui--recovered-successor-incorporations)
           (che-test-store-wait (lambda () reserved-run-id)))
         (should (equal expected-run-id reserved-run-id))
         (should (= 1 (length (che-session-messages session))))
         (should (eq 'incorporated
                     (che-user-input-entry-outcome
                      (car (che-user-input--latest-projection session))))))))))

(ert-deftest che-send-restart-refuses-uncertain-current-run-replay ()
  "A terminal working Run cannot guess whether its Input was consumed."
  (che-test-with-temp-dir
   (let* ((che-session-directory temp-dir)
          (session (che-session-create "incorporation-attention" 'kimi))
          (run-id "working-source-run")
          (run (che-agent--run-create
                :session session :run-id run-id :provider 'kimi
                :model "k3-256k" :run-stage 'working)))
     (let ((record (che-run-intervention-open
                    session run-id :phase 'preparing)))
       (cl-letf (((symbol-function 'che-ui--redraw-conversation) #'ignore)
                 ((symbol-function 'che-agent-incorporate) #'ignore))
         (with-temp-buffer
           (setq-local che--current-session session)
           (setq-local che-ui--active-agent-run run)
           (che-ui--send-in-mode "may already be consumed" 'incorporate)))
       (che-run-intervention-close
        session run-id (che-run-intervention-revision record)
        "working-run-complete" 'completed))
     (with-temp-buffer
       (setq-local che--current-session session)
       (che-ui--restore-pending-incorporations session)
       (should-not che-ui--recovered-successor-incorporations)
       (should (= 1 (length che-ui--pending-incorporations))))
     (should (eq 'needs-attention
                 (che-user-input-entry-outcome
                  (car (che-user-input--latest-projection session))))))))

(ert-deftest che-programmatic-send-preserves-incorporate-and-queue-semantics ()
  "The public Emacs API reaches the same active-run state machine as Return."
  (che-test-with-temp-dir
   (let* ((che-session-directory temp-dir)
          (session (che-session-create "programmatic-modes" 'kimi))
          (run (che-agent--run-create :provider 'kimi :model "k3-256k"))
          incorporated
          queued)
     (cl-letf (((symbol-function 'che-ui--redraw-conversation) #'ignore))
       (with-temp-buffer
         (setq-local che--current-session session)
         (che-ui-setup-buffer session)
         (setq-local che-ui--active-agent-run run)
         (setq incorporated
               (che-ui-submit-message "continue here" 'incorporate))
         (setq queued
               (che-ui-submit-message "run after this" 'queue))
         (should (eq 'incorporation
                     (che-user-input-entry-action incorporated)))
         (should (eq 'incorporating
                     (che-user-input-entry-outcome incorporated)))
         (should (eq 'send (che-user-input-entry-action queued)))
         (should (eq 'queued (che-user-input-entry-outcome queued)))
         (should (equal '("run after this")
                        (mapcar #'che-ui--draft-text
                                che-ui--queued-sends)))
         (should-not
          (seq-filter
           (lambda (message) (eq :user (che-message-role message)))
           (che-session-messages session)))
         (should (equal '("continue here")
                        (mapcar #'che-message-content
                                che-ui--pending-incorporations))))))))

(ert-deftest che-send-attachments-are-incorporated-as-one-typed-input ()
  "An attachment submitted during a working Run keeps its typed content."
  (let* ((digest (make-string 64 ?a))
         (part (che-content-part-create
                :type 'image :attachment-id digest :name "screen.png"
                :mime-type "image/png" :size 12 :sha256 digest))
         (run (che-agent--run-create :provider 'kimi :model "k3-256k"))
         incorporated)
    (cl-letf (((symbol-function 'che-agent-active-p) (lambda (_) t))
              ((symbol-function 'che-agent-incorporate)
               (lambda (_run message point)
                 (setq incorporated (list message point)))))
      (with-temp-buffer
        (setq-local che-ui--active-agent-run run)
        (setq-local che-ui--queued-sends nil)
        (che-ui--send-in-mode "look" 'incorporate (list part))
        (should-not che-ui--queued-sends)
        (should (equal '(:kind next-step) (cadr incorporated)))
        (should (equal "look" (che-message-content (car incorporated))))
        (should (equal (che-content-parts-with-text (list part) "look")
                       (che-message-content-parts (car incorporated))))))))

;; ------------------------------------------------------------------
;; interrupt
;; ------------------------------------------------------------------

(ert-deftest che-send-interrupt-keeps-what-had-been-produced ()
  "The half-written reply survives the interruption as context.

It did not before: cancelling made the stream sentinel skip the result
handler and the UI's `cancelled' branch only clean up, so the text that
had arrived was dropped and \"the partial result is used as context\" had
nothing to point at."
  (che-test-with-temp-dir
   (let ((session (che-session-create "interrupt"))
         (sent nil)
         (cancelled nil))
     (cl-letf (((symbol-function 'che-agent-active-p) (lambda (_) t))
               ((symbol-function 'che-ui-cancel-response)
                (lambda () (setq cancelled t)))
               ((symbol-function 'che-ui--redraw-conversation) #'ignore)
               ((symbol-function 'che-ui--send-user-message)
                (lambda (c &optional _parts _metadata) (setq sent c))))
       (with-temp-buffer
         (setq-local che--current-session session)
         (setq-local che-ui--live-response-content
                     "一半的回答，还没写完")
         (che-ui--send-in-mode "算了，改做这个" 'interrupt)))
     (should cancelled)
     (should (equal "算了，改做这个" sent))
     (let ((kept (car (last (che-session-messages session)))))
       (should (eq :assistant (che-message-role kept)))
       (should (string-match-p "\\[interrupted after 10 characters\\]"
                               (che-message-content kept)))
       (should (string-match-p "一半的回答，还没写完"
                               (che-message-content kept)))))))

(ert-deftest che-send-interrupt-writes-nothing-when-nothing-arrived ()
  "Interrupting before the first token leaves no empty message behind."
  (che-test-with-temp-dir
   (let ((session (che-session-create "interrupt-early"))
         (before nil))
     (setq before (length (che-session-messages session)))
     (cl-letf (((symbol-function 'che-agent-active-p) (lambda (_) t))
               ((symbol-function 'che-ui-cancel-response) #'ignore)
               ((symbol-function 'che-ui--redraw-conversation) #'ignore)
               ((symbol-function 'che-ui--send-user-message) #'ignore))
       (with-temp-buffer
         (setq-local che--current-session session)
         (setq-local che-ui--live-response-content "   ")
         (che-ui--send-in-mode "换个问题" 'interrupt)))
     (should (= before (length (che-session-messages session)))))))

(ert-deftest che-send-interrupt-carries-typed-attachments-to-the-new-turn ()
  "Interrupt mode cancels first and then sends the attachment-bearing turn."
  (let* ((digest (make-string 64 ?d))
         (part (che-content-part-create
                :type 'image :attachment-id digest :name "new.png"
                :mime-type "image/png" :size 12 :sha256 digest))
         cancelled
         sent-parts)
    (cl-letf (((symbol-function 'che-agent-active-p) (lambda (_) t))
              ((symbol-function 'che-ui-cancel-response)
               (lambda () (setq cancelled t)))
              ((symbol-function 'che-ui--redraw-conversation) #'ignore)
              ((symbol-function 'che-ui--send-user-message)
               (lambda (_text &optional parts _metadata)
                 (setq sent-parts parts))))
      (with-temp-buffer
        (setq-local che-ui--live-response-content "")
        (che-ui--send-in-mode "replace it" 'interrupt (list part))))
    (should cancelled)
    (should (equal (list part) sent-parts))))

;; ------------------------------------------------------------------
;; Choosing a mode
;; ------------------------------------------------------------------

(ert-deftest che-send-a-mode-on-its-own-changes-the-default ()
  "`/send queue' with no message sets the mode for later ones."
  (with-temp-buffer
    (should (eq che-send-default-mode (che-ui-send-mode)))
    (let ((che-ui--input-was-typed nil))
      (che-ui--command-send "queue"))
    (should (eq 'queue (che-ui-send-mode)))
    (let ((che-ui--input-was-typed nil))
      (che-ui--command-send "interrupt"))
    (should (eq 'interrupt (che-ui-send-mode)))))

(ert-deftest che-send-default-mode-is-incorporate ()
  "Incorporate is the only default continuation mode."
  (should (equal '(incorporate queue interrupt) che-ui-send-modes))
  (should (eq 'incorporate che-send-default-mode))
  (should-not (che-ui--split-send-mode "append old wording"))
  (should-not (che-ui--split-send-mode "steer old wording")))

(provide 'test-send-modes)
;;; test-send-modes.el ends here
