;;; test-send-modes.el --- Sending while something runs -*- lexical-binding: t; -*-

;;; Commentary:

;; Three meanings for pressing return during a run, and the test that
;; matters most is the one about the word "queue": mode words are read from
;; an explicit `/send' and nowhere else, because plain input reaches the
;; same handler and would otherwise lose its first word.

;;; Code:

(require 'ert)
(require 'chat-ui)

;; ------------------------------------------------------------------
;; Reading a mode off the front of a message
;; ------------------------------------------------------------------

(ert-deftest chat-send-a-mode-name-is-read-off-the-front ()
  "A leading mode name is taken as the mode, and the rest as the message."
  (should (equal '(queue . "修一下这个")
                 (chat-ui--split-send-mode "queue 修一下这个")))
  (should (equal '(interrupt . "算了改这个")
                 (chat-ui--split-send-mode "interrupt 算了改这个")))
  (should (equal '(append . "补一句")
                 (chat-ui--split-send-mode "append 补一句"))))

(ert-deftest chat-send-a-mode-name-alone-names-no-message ()
  "A mode with nothing after it is a mode, not a message.
Which is what makes `/send queue' a setting rather than a message whose
text happens to be a mode name."
  (should (equal '(queue . "") (chat-ui--split-send-mode "queue")))
  (should (equal '(queue . "") (chat-ui--split-send-mode "  queue  "))))

(ert-deftest chat-send-a-word-that-is-not-a-mode-is-just-a-word ()
  "Only the three names are modes, and only exactly."
  (should-not (chat-ui--split-send-mode "queued the build"))
  (should-not (chat-ui--split-send-mode "queues"))
  (should-not (chat-ui--split-send-mode "把这个 queue 起来"))
  (should-not (chat-ui--split-send-mode "")))

(ert-deftest chat-send-typed-input-keeps-its-first-word ()
  "Typing \"queue the build\" sends those three words.

The trap this exists for: plain input and `/send' reach the same handler,
so a handler that reads mode words from both would send \"the build\" and
queue it, silently eating the word the user typed."
  (let ((sent nil))
    (cl-letf (((symbol-function 'chat-ui--send-user-message)
               (lambda (content &optional _parts _metadata)
                 (setq sent content)))
              ((symbol-function 'chat-agent-active-p) (lambda (_) nil)))
      (let ((chat-ui--input-was-typed t))
        (chat-ui--command-send "queue the build for tomorrow"))
      (should (equal "queue the build for tomorrow" sent))
      ;; Asked for explicitly, it is a mode.
      (setq sent nil)
      (let ((chat-ui--input-was-typed nil))
        (chat-ui--command-send "append the build for tomorrow"))
      (should (equal "the build for tomorrow" sent)))))

;; ------------------------------------------------------------------
;; With nothing running, the modes are the same thing
;; ------------------------------------------------------------------

(ert-deftest chat-send-modes-agree-when-nothing-is-running ()
  "There is nothing to append to, wait for, or interrupt."
  (dolist (mode chat-ui-send-modes)
    (let ((sent nil))
      (cl-letf (((symbol-function 'chat-ui--send-user-message)
                 (lambda (content &optional _parts _metadata)
                   (setq sent content)))
                ((symbol-function 'chat-agent-active-p) (lambda (_) nil)))
        (chat-ui--send-in-mode "问题" mode)
        (should (equal "问题" sent))))))

;; ------------------------------------------------------------------
;; queue
;; ------------------------------------------------------------------

(ert-deftest chat-send-queue-waits-instead-of-injecting ()
  "Queued input does not reach the run in progress."
  (let ((steered nil))
    (cl-letf (((symbol-function 'chat-agent-active-p) (lambda (_) t))
              ((symbol-function 'chat-ui--steer-active-agent)
               (lambda (c) (setq steered c))))
      (with-temp-buffer
        (setq-local chat-ui--queued-sends nil)
        (chat-ui--send-in-mode "等会儿再说" 'queue)
        (should-not steered)
        (should (equal '("等会儿再说")
                       (mapcar #'chat-ui--draft-text
                               chat-ui--queued-sends)))))))

(ert-deftest chat-send-queue-keeps-arrival-order-and-does-not-merge ()
  "Two queued messages become two runs, in the order they arrived.
Merging them would be `append', and choosing `queue' is choosing not to."
  (let ((sent nil))
    (cl-letf (((symbol-function 'chat-agent-active-p) (lambda (_) t))
              ((symbol-function 'chat-ui--send-user-message)
               (lambda (c &optional _parts _metadata) (push c sent))))
      (with-temp-buffer
        (setq-local chat-ui--queued-sends nil)
        (chat-ui--send-in-mode "第一件" 'queue)
        (chat-ui--send-in-mode "第二件" 'queue)
        (should (equal '("第一件" "第二件")
                       (mapcar #'chat-ui--draft-text
                               chat-ui--queued-sends)))
        (chat-ui--drain-queued-sends)
        ;; Through a timer, so that it does not run inside the handler of
        ;; the run it was waiting for.
        (sit-for 0.05)
        (should (equal '("第一件") sent))
        (should (equal '("第二件")
                       (mapcar #'chat-ui--draft-text
                               chat-ui--queued-sends)))
        (chat-ui--drain-queued-sends)
        (sit-for 0.05)
        (should (equal '("第二件" "第一件") sent))))))

(ert-deftest chat-send-queue-drains-on-nothing-queued ()
  "Draining an empty queue is not an error and sends nothing."
  (with-temp-buffer
    (setq-local chat-ui--queued-sends nil)
    (should-not (chat-ui--drain-queued-sends))))

(ert-deftest chat-send-queued-command-survives-restart-and-runs-once ()
  "A queued command keeps exact evidence but resumes its parsed payload once."
  (chat-test-with-temp-dir
   (let* ((chat-session-directory temp-dir)
          (session (chat-session-create "durable-queue" 'kimi))
          input-id
          intake-id)
     (with-temp-buffer
       (setq-local chat--current-session session)
       (chat-ui-setup-buffer session)
       (setq-local chat-ui--active-agent-run
                   (chat-agent--run-create :provider 'kimi :model "k3-256k"))
       (goto-char (point-max))
       (insert "/send queue repair the build")
       (chat-ui-send-message)
       (let* ((entry (car (chat-user-input--latest-projection session)))
              (intake (car (chat-requirement-scheduled-queue session))))
         (setq input-id (chat-user-input-entry-id entry)
               intake-id (chat-requirement-intake-id intake))
         (should (equal (chat-user-input-entry-text entry)
                        "/send queue repair the build"))
         (should (equal (chat-user-input-entry-dispatch-text entry)
                        "repair the build"))
         (should (eq (chat-user-input-entry-outcome entry) 'queued))))
     (with-temp-buffer
       (setq-local chat--current-session session)
       (chat-ui-setup-buffer session)
       (should (equal '("repair the build")
                      (mapcar #'chat-ui--draft-text
                              chat-ui--queued-sends)))
       (cl-letf (((symbol-function 'chat-ui--checkpoint-user-message) #'ignore)
                 ((symbol-function 'chat-ui--redraw-conversation) #'ignore)
                 ((symbol-function 'chat-ui--get-response) #'ignore))
         (chat-ui--drain-queued-sends)
         (sit-for 0.05))
       (should (= 1 (seq-count
                     (lambda (message)
                       (and (eq (chat-message-role message) :user)
                            (equal (chat-message-content message)
                                   "repair the build")))
                     (chat-session-messages session))))
       (should (eq (chat-user-input-entry-outcome
                    (chat-user-input-get session input-id))
                   'executed))
       (should (eq (chat-requirement-intake-status
                    (chat-requirement-get session intake-id))
                   'active)))
     (with-temp-buffer
       (setq-local chat--current-session session)
       (chat-ui-setup-buffer session)
       (should-not chat-ui--queued-sends)))))

(ert-deftest chat-send-queued-attachments-rebuild-from-durable-references ()
  "Restart reconstructs typed attachments without embedding their bytes."
  (chat-test-with-temp-dir
   (let* ((chat-session-directory temp-dir)
          (session (chat-session-create "durable-parts" 'kimi))
          (digest (make-string 64 ?e))
          (part (chat-content-part-create
                 :type 'image :attachment-id digest :name "screen.png"
                 :mime-type "image/png" :size 12 :sha256 digest)))
     (with-temp-buffer
       (setq-local chat--current-session session)
       (setq-local chat-ui--active-agent-run
                   (chat-agent--run-create :provider 'kimi :model "k3-256k"))
       (chat-ui--send-in-mode "look" 'queue (list part)))
     (with-temp-buffer
       (setq-local chat--current-session session)
       (chat-ui-setup-buffer session)
       (let ((restored (chat-ui--draft-parts (car chat-ui--queued-sends))))
         (should (= 1 (length restored)))
         (should (equal digest
                        (chat-content-part-attachment-id (car restored)))))))))

(ert-deftest chat-send-deadline-queues-and-blocks-only-at-a-safe-boundary ()
  "A typed deadline is durable and does not cancel the active atomic operation."
  (chat-test-with-temp-dir
   (let* ((chat-session-directory temp-dir)
          (session (chat-session-create "deadline" 'kimi))
          (now-ms (round (* 1000 (float-time))))
          (deadline
           (format-time-string "%Y-%m-%dT%H:%M:%SZ"
                               (seconds-to-time (+ (float-time) 30)) t))
          (run (chat-agent--run-create
                :provider 'kimi :model "k3-256k" :session session
                :task-id "task-running" :phase 'model-request
                :safe-checkpoint-at-ms (+ now-ms 60000)
                :safe-checkpoint-basis 'model-timeout)))
     (with-temp-buffer
       (setq-local chat--current-session session)
       (chat-ui-setup-buffer session)
       (setq-local chat-ui--active-agent-run run)
       (goto-char (point-max))
       (insert (format "/deadline %s repair before release" deadline))
       (chat-ui-send-message)
       (should (= 1 (length chat-ui--queued-sends)))
       (should (equal "repair before release"
                      (chat-ui--draft-text (car chat-ui--queued-sends))))
       (let* ((intake (car (chat-requirement-scheduled-queue session)))
              (entry (car (chat-user-input--latest-projection session))))
         (should (eq 'urgent-deadline
                     (chat-requirement-intake-preemption-class intake)))
         (should (equal "task-running"
                        (chat-requirement-intake-preempted-task-id intake)))
         (should (equal deadline
                        (alist-get 'deadlineText
                                   (chat-user-input-entry-dispatch-metadata entry))))
         (should (equal intake
                        (chat-requirement-blocker-for-task
                         session "task-running"))))))))

(ert-deftest chat-send-policy-rejection-does-not-enter-runtime-queue ()
  "Rejected queue input remains auditable but cannot execute later."
  (chat-test-with-temp-dir
   (let* ((chat-session-directory temp-dir)
          (session (chat-session-create "rejected-queue" 'kimi)))
     (cl-letf (((symbol-function 'chat-agent-active-p) (lambda (_) t))
               ((symbol-function 'chat-event-publish)
                (lambda (_event) (list :decision 'block :reason "policy"))))
       (with-temp-buffer
         (setq-local chat--current-session session)
         (chat-ui--send-in-mode "do not run" 'queue)
         (should-not chat-ui--queued-sends)))
     (let ((entry (car (chat-user-input--latest-projection session)))
           (intake (car (chat-requirement-list session))))
       (should (eq (chat-user-input-entry-outcome entry) 'refused))
       (should (eq (chat-requirement-intake-status intake) 'rejected))))))

(ert-deftest chat-send-append-records-the-current-outcome-name ()
  "Active append persists the sole current outcome name."
  (chat-test-with-temp-dir
   (let* ((chat-session-directory temp-dir)
          (session (chat-session-create "append-outcome" 'kimi))
          (run (chat-agent--run-create :provider 'kimi :model "k3-256k")))
     (cl-letf (((symbol-function 'chat-ui--redraw-conversation) #'ignore)
               ((symbol-function 'chat-agent-steer) #'ignore))
       (with-temp-buffer
         (setq-local chat--current-session session)
         (setq-local chat-ui--active-agent-run run)
         (chat-ui--send-in-mode "continue here" 'append)))
     (let ((entry (car (chat-user-input--latest-projection session))))
       (should (eq 'appended (chat-user-input-entry-outcome entry)))
       (should-not (memq 'inserted chat-user-input-outcomes))))))

(ert-deftest chat-programmatic-send-preserves-append-and-queue-semantics ()
  "The public Emacs API reaches the same active-run state machine as Return."
  (chat-test-with-temp-dir
   (let* ((chat-session-directory temp-dir)
          (session (chat-session-create "programmatic-modes" 'kimi))
          (run (chat-agent--run-create :provider 'kimi :model "k3-256k"))
          appended
          queued)
     (cl-letf (((symbol-function 'chat-ui--redraw-conversation) #'ignore))
       (with-temp-buffer
         (setq-local chat--current-session session)
         (chat-ui-setup-buffer session)
         (setq-local chat-ui--active-agent-run run)
         (setq appended
               (chat-ui-submit-message "continue here" 'append))
         (setq queued
               (chat-ui-submit-message "run after this" 'queue))
         (should (eq 'steering
                     (chat-user-input-entry-action appended)))
         (should (eq 'appended
                     (chat-user-input-entry-outcome appended)))
         (should (eq 'send (chat-user-input-entry-action queued)))
         (should (eq 'queued (chat-user-input-entry-outcome queued)))
         (should (equal '("run after this")
                        (mapcar #'chat-ui--draft-text
                                chat-ui--queued-sends)))
         (should (equal '("continue here")
                        (mapcar #'chat-message-content
                                (seq-filter
                                 (lambda (message)
                                   (eq :user (chat-message-role message)))
                                 (chat-session-messages session))))))))))

(ert-deftest chat-send-attachments-wait-as-one-typed-draft ()
  "An attachment submitted during a run starts the next turn intact."
  (let* ((digest (make-string 64 ?a))
         (part (chat-content-part-create
                :type 'image :attachment-id digest :name "screen.png"
                :mime-type "image/png" :size 12 :sha256 digest))
         sent-text
         sent-parts)
    (cl-letf (((symbol-function 'chat-agent-active-p) (lambda (_) t))
              ((symbol-function 'chat-ui--send-user-message)
               (lambda (text &optional parts _metadata)
                 (setq sent-text text sent-parts parts))))
      (with-temp-buffer
        (setq-local chat-ui--queued-sends nil)
        (chat-ui--send-in-mode "look" 'append (list part))
        (should (= 1 (length chat-ui--queued-sends)))
        (should (equal (list part)
                       (chat-ui--draft-parts (car chat-ui--queued-sends))))
        (chat-ui--drain-queued-sends)
        (sit-for 0.05)
        (should (equal "look" sent-text))
        (should (equal (list part) sent-parts))))))

;; ------------------------------------------------------------------
;; interrupt
;; ------------------------------------------------------------------

(ert-deftest chat-send-interrupt-keeps-what-had-been-produced ()
  "The half-written reply survives the interruption as context.

It did not before: cancelling made the stream sentinel skip the result
handler and the UI's `cancelled' branch only clean up, so the text that
had arrived was dropped and \"the partial result is used as context\" had
nothing to point at."
  (chat-test-with-temp-dir
   (let ((session (chat-session-create "interrupt"))
         (sent nil)
         (cancelled nil))
     (cl-letf (((symbol-function 'chat-agent-active-p) (lambda (_) t))
               ((symbol-function 'chat-ui-cancel-response)
                (lambda () (setq cancelled t)))
               ((symbol-function 'chat-ui--redraw-conversation) #'ignore)
               ((symbol-function 'chat-ui--send-user-message)
                (lambda (c &optional _parts _metadata) (setq sent c))))
       (with-temp-buffer
         (setq-local chat--current-session session)
         (setq-local chat-ui--live-response-content
                     "一半的回答，还没写完")
         (chat-ui--send-in-mode "算了，改做这个" 'interrupt)))
     (should cancelled)
     (should (equal "算了，改做这个" sent))
     (let ((kept (car (last (chat-session-messages session)))))
       (should (eq :assistant (chat-message-role kept)))
       (should (string-match-p "\\[interrupted after 10 characters\\]"
                               (chat-message-content kept)))
       (should (string-match-p "一半的回答，还没写完"
                               (chat-message-content kept)))))))

(ert-deftest chat-send-interrupt-writes-nothing-when-nothing-arrived ()
  "Interrupting before the first token leaves no empty message behind."
  (chat-test-with-temp-dir
   (let ((session (chat-session-create "interrupt-early"))
         (before nil))
     (setq before (length (chat-session-messages session)))
     (cl-letf (((symbol-function 'chat-agent-active-p) (lambda (_) t))
               ((symbol-function 'chat-ui-cancel-response) #'ignore)
               ((symbol-function 'chat-ui--redraw-conversation) #'ignore)
               ((symbol-function 'chat-ui--send-user-message) #'ignore))
       (with-temp-buffer
         (setq-local chat--current-session session)
         (setq-local chat-ui--live-response-content "   ")
         (chat-ui--send-in-mode "换个问题" 'interrupt)))
     (should (= before (length (chat-session-messages session)))))))

(ert-deftest chat-send-interrupt-carries-typed-attachments-to-the-new-turn ()
  "Interrupt mode cancels first and then sends the attachment-bearing turn."
  (let* ((digest (make-string 64 ?d))
         (part (chat-content-part-create
                :type 'image :attachment-id digest :name "new.png"
                :mime-type "image/png" :size 12 :sha256 digest))
         cancelled
         sent-parts)
    (cl-letf (((symbol-function 'chat-agent-active-p) (lambda (_) t))
              ((symbol-function 'chat-ui-cancel-response)
               (lambda () (setq cancelled t)))
              ((symbol-function 'chat-ui--redraw-conversation) #'ignore)
              ((symbol-function 'chat-ui--send-user-message)
               (lambda (_text &optional parts _metadata)
                 (setq sent-parts parts))))
      (with-temp-buffer
        (setq-local chat-ui--live-response-content "")
        (chat-ui--send-in-mode "replace it" 'interrupt (list part))))
    (should cancelled)
    (should (equal (list part) sent-parts))))

;; ------------------------------------------------------------------
;; Choosing a mode
;; ------------------------------------------------------------------

(ert-deftest chat-send-a-mode-on-its-own-changes-the-default ()
  "`/send queue' with no message sets the mode for later ones."
  (with-temp-buffer
    (should (eq chat-send-default-mode (chat-ui-send-mode)))
    (let ((chat-ui--input-was-typed nil))
      (chat-ui--command-send "queue"))
    (should (eq 'queue (chat-ui-send-mode)))
    (let ((chat-ui--input-was-typed nil))
      (chat-ui--command-send "interrupt"))
    (should (eq 'interrupt (chat-ui-send-mode)))))

(ert-deftest chat-send-default-mode-is-append ()
  "Append is the only default continuation mode."
  (should (equal '(append queue interrupt) chat-ui-send-modes))
  (should (eq 'append chat-send-default-mode))
  (should-not (chat-ui--split-send-mode "insert old wording")))

(provide 'test-send-modes)
;;; test-send-modes.el ends here
