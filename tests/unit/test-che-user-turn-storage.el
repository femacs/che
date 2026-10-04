;;; test-che-user-turn-storage.el --- User ingress ownership -*- lexical-binding: t -*-

(require 'ert)
(require 'test-helper)
(require 'che-ui)

(defun che-user-turn-storage-test--exercise (action)
  "Exercise ACTION while the actual journal worker delays acknowledgement."
  (che-test-with-temp-dir
   (let* ((che-session-directory temp-dir)
          (che-session-writer--worker-file
           (che-test-writer-wrapper
            temp-dir
            `(advice-add 'che-session-writer-worker--atomic :before
              (lambda (file _bytes)
                (when (and (stringp file) (string-suffix-p ".jsonl" file))
                  ,(if (eq action 'failure)
                       '(error "fixture ingress write failure")
                     '(sleep-for 0.15)))))))
          (session (che-session-create "ingress" 'kimi))
          (target (che-model-selection-target 'deepseek))
          (turn (make-che-message :id "ingress-1" :role :user :content "hello"))
          (buffer (generate-new-buffer " *ingress fixture*"))
          (calls 0) dispatched-model dispatched-messages)
     (unwind-protect
         (cl-letf (((symbol-function 'che-ui--render-status-line) #'ignore)
                   ((symbol-function 'che-ui--render-input-prompt) #'ignore)
                   ((symbol-function 'che-ui--redraw-conversation) #'ignore)
                   ((symbol-function 'che-ui--get-response)
                    (lambda ()
                      (cl-incf calls)
                      (setq dispatched-model (che-session-model-id che--current-session)
                            dispatched-messages (che-session-messages che--current-session)))))
           (with-current-buffer buffer
             (setq-local che--current-session session)
             (let ((che-ui--submitted-input-entry nil)
                   (che-ui--submitted-requirement nil))
               (che-ui--commit-user-turn turn nil target))
             (should (che-ui--response-active-p))
             (should (zerop calls))
             (should-not (che-session-messages session))
             (pcase action
               ('queue
                (che-ui--send-in-mode "later" 'incorporate)
                (should (= 1 (length che-ui--queued-sends)))
                (should-not che-ui--active-agent-run))
               ('cancel (che-ui-cancel-response))
               ('switch
                (setq che--current-session (make-che-session :id "other"))
                (should-not (che-ui--response-active-p))
                ;; Returning must not resurrect the revoked callback.
                (setq che--current-session session))
               ('kill (kill-buffer buffer))))
           (che-test-store-wait
            (lambda ()
              (and (null (che-session-pending-intents session))
                   (or (not (buffer-live-p buffer))
                       (with-current-buffer buffer
                         (not (che-ui--pending-user-turn-p)))))))
           (if (memq action '(dispatch queue))
               (progn
                 (should (= calls 1))
                 (should (eq dispatched-model 'deepseek))
                 (should (equal (mapcar #'che-message-id dispatched-messages)
                                '("ingress-1"))))
             (should (zerop calls)))
           (when (buffer-live-p buffer)
             (with-current-buffer buffer
               (should-not (che-ui--pending-user-turn-p)))))
       (when (buffer-live-p buffer) (kill-buffer buffer))))))

(ert-deftest che-user-turn-storage-confirmations-precede-dispatch ()
  (che-user-turn-storage-test--exercise 'dispatch))
(ert-deftest che-user-turn-storage-pending-ingress-queues-future-work ()
  (che-user-turn-storage-test--exercise 'queue))
(ert-deftest che-user-turn-storage-cancel-fences-late-ack ()
  (che-user-turn-storage-test--exercise 'cancel))
(ert-deftest che-user-turn-storage-session-switch-revokes-ingress ()
  (che-user-turn-storage-test--exercise 'switch))
(ert-deftest che-user-turn-storage-closed-buffer-dispatches-nothing ()
  (che-user-turn-storage-test--exercise 'kill))
(ert-deftest che-user-turn-storage-failure-dispatches-nothing ()
  (che-user-turn-storage-test--exercise 'failure))

(ert-deftest che-user-turn-storage-model-noop-joins-owned-predecessor ()
  (che-test-with-temp-dir
   (let* ((che-session-directory temp-dir)
          (session (che-session-create "queued model" 'kimi))
          (target (che-model-selection-target 'deepseek))
          (first (che-model-selection-activate session target))
          (calls 0))
     (with-temp-buffer
       (setq-local che--current-session session)
       (cl-letf (((symbol-function 'che-ui--render-status-line) #'ignore)
                 ((symbol-function 'che-ui--render-input-prompt) #'ignore))
         (let ((joined (che-ui--activate-model-target
                        target nil (lambda (_) (cl-incf calls)))))
           (should (eq first joined))
           (should (zerop calls))
           (che-test-store-wait (lambda () (che-session-store-handle-done-p joined)))
           (should (= calls 1))
           (should (eq 'deepseek (che-session-model-id session)))))))))

(defun che-user-turn-storage-test--stage-clear (action)
  "Exercise ACTION between transcript and stage-clear commits with native I/O."
  (che-test-with-temp-dir
   (let* ((che-session-directory temp-dir)
          (che-session-writer--worker-file
           (che-test-writer-wrapper
            temp-dir
            `(advice-add 'che-session-writer-worker--records :before
              (lambda (bytes &rest _record-identity)
                (when (stringp bytes)
                  (sleep-for 0.1)
                  ,(when (eq action 'failure)
                     '(let* ((last (car (last (split-string bytes "\n" t))))
                             (data (json-parse-string last :object-type 'alist
                                                      :array-type 'array :null-object nil))
                             (cell (assq 'che-ui-staged-messages (alist-get 'metadata data))))
                        (when (and cell (or (null (cdr cell))
                                            (and (vectorp (cdr cell))
                                                 (zerop (length (cdr cell))))))
                          (error "fixture staged clear failure")))))))))
          (session (che-session-create "staged ingress" 'kimi))
          (target (che-model-selection-target 'deepseek))
          (sent (che-message-stage-create "sent draft" 1))
          (later (che-message-stage-create "later draft" 2))
          (ids (if (eq action 'invalid-ids)
                   (vector (che-message-stage-item-id sent) (che-message-stage-item-id sent))
                 (vector (che-message-stage-item-id sent))))
          (turn (make-che-message :id "staged-turn" :role :user :content "sent draft"
                                 :timestamp (current-time) :metadata (list :staged-message-ids ids)))
          (buffer (generate-new-buffer " *stage clear fixture*"))
          (calls 0) observed-transcript pre-clear-calls dispatched-stage timer)
     (che-model-storage-test--settle
      (che-session-set-metadata-async
       session :che-ui-staged-messages (che-message-stage-items-to-json (list sent))))
     (unwind-protect
         (let ((che-session-after-save-functions
                (list
                 (lambda (saved)
                   (when (and (not observed-transcript)
                              (seq-find (lambda (message) (equal "staged-turn" (che-message-id message)))
                                        (che-session-messages saved)))
                     (setq observed-transcript t pre-clear-calls calls)
                     (pcase action
                       ('retain
                        (che-session-set-metadata-async
                         session :che-ui-staged-messages
                         (che-message-stage-items-to-json (list sent later))))
                       ('cancel
                        (setq timer (run-at-time
                                     0 nil
                                     (lambda ()
                                       (when (buffer-live-p buffer)
                                         (with-current-buffer buffer (che-ui-cancel-response)))))))))))))
           (cl-letf (((symbol-function 'che-ui--render-status-line) #'ignore)
                     ((symbol-function 'che-ui--render-input-prompt) #'ignore)
                     ((symbol-function 'che-ui--redraw-conversation) #'ignore)
                     ((symbol-function 'che-ui--get-response)
                      (lambda ()
                        (cl-incf calls)
                        (setq dispatched-stage (mapcar #'che-message-stage-item-id
                                                      (che-ui--stage-items session))))))
             (with-current-buffer buffer
               (setq-local che--current-session session)
               (let ((che-ui--submitted-input-entry nil) (che-ui--submitted-requirement nil))
                 (che-ui--commit-user-turn turn (list :staged-message-ids ids) target)))
             (che-test-store-wait
              (lambda ()
                (and (null (che-session-pending-intents session))
                     (with-current-buffer buffer
                       (not (che-ui--pending-user-turn-p)))
                     (or (not (eq action 'cancel))
                         (null (che-ui--stage-items session))))))
             (should observed-transcript)
             (should (zerop pre-clear-calls))
             (should (equal '("staged-turn") (mapcar #'che-message-id (che-session-messages session))))
             (if (memq action '(cancel failure invalid-ids))
                 (should (zerop calls))
               (should (= 1 calls)))
             (pcase action
               ('retain (should (equal (list (che-message-stage-item-id later)) dispatched-stage)))
               ('failure (should (equal (append ids nil)
                                        (mapcar #'che-message-stage-item-id (che-ui--stage-items session)))))
               ('invalid-ids (should (equal (list (che-message-stage-item-id sent))
                                           (mapcar #'che-message-stage-item-id (che-ui--stage-items session)))))
               (_ (should-not (che-ui--stage-items session))))
             (with-current-buffer buffer (should-not (che-ui--pending-user-turn-p)))))
       (when (timerp timer) (cancel-timer timer))
       (when (buffer-live-p buffer) (kill-buffer buffer))))))

(ert-deftest che-user-turn-storage-stage-clear-precedes-dispatch ()
  (che-user-turn-storage-test--stage-clear 'dispatch))
(ert-deftest che-user-turn-storage-stage-clear-preserves-newer-queued-draft ()
  (che-user-turn-storage-test--stage-clear 'retain))
(ert-deftest che-user-turn-storage-stage-clear-cancel-fences-late-ack ()
  (che-user-turn-storage-test--stage-clear 'cancel))
(ert-deftest che-user-turn-storage-stage-clear-failure-retains-draft-and-closes-dispatch ()
  (che-user-turn-storage-test--stage-clear 'failure))
(ert-deftest che-user-turn-storage-stage-clear-invalid-identity-closes-ingress ()
  (che-user-turn-storage-test--stage-clear 'invalid-ids))

(provide 'test-che-user-turn-storage)
