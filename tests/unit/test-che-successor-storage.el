;;; test-che-successor-storage.el --- Successor ACK chain -*- lexical-binding: t; -*-
(require 'ert)
(require 'test-helper)
(require 'che-ui)

(defun che-successor-storage-test-exercise (action)
  "Exercise native successor ACTION without dispatching a model request."
  (che-test-with-temp-dir
   (let* ((che-session-directory temp-dir)
          (che-session-writer--worker-file
           (che-test-writer-wrapper
            temp-dir
            `(advice-add 'che-session-writer-worker--records :before
              (lambda (bytes &rest _)
                (sleep-for 0.08)
                ,(when (eq action 'failure)
                   '(when (string-match-p "incorporation-successor-admission" bytes)
                      (error "Successor admission fixture refusal")))))))
          (session (che-session-create "successor ACK" 'kimi))
          (store (che-session-storage session))
          (message (make-che-message
                    :id "successor-one" :role :user :content (copy-sequence "continue source run")
                    :timestamp (current-time)
                    :metadata '(:source-input-id "input-one"
                                :incorporation-run-id "source-run"
                                :incorporation-point (:kind successor-run)
                                :model-provider deepseek :model-name "deepseek-flash")))
          (buffer (generate-new-buffer " *successor ACK fixture*"))
          (calls 0) run-id model ids texts)
     (unwind-protect
         (progn
           (che-model-storage-test--settle (che-session-save-async session))
           (cl-letf (((symbol-function 'che-ui--render-status-line) #'ignore)
                     ((symbol-function 'che-ui--render-input-prompt) #'ignore)
                     ((symbol-function 'che-ui--redraw-conversation) #'ignore)
                     ((symbol-function 'che-ui--get-response)
                      (lambda ()
                        (cl-incf calls)
                        (setq run-id che-ui--next-agent-run-id
                              model (che-session-model-id che--current-session)
                              ids (mapcar #'che-message-id
                                          (che-session-messages che--current-session))
                              texts (mapcar #'che-message-content
                                            (che-session-messages che--current-session))))))
             (with-current-buffer buffer
               (setq-local che--current-session session)
               (setq-local che-ui--pending-incorporations (list message))
               (should (che-ui--start-successor-incorporations (list message)))
               (should (che-ui--pending-user-turn-p))
               (should (zerop calls))
               (should-not (che-ui--successor-admission session))
               (should-not (che-session-messages session))
               (pcase action
                 ('duplicate
                  (should (che-ui--start-successor-incorporations (list message))))
                 ('mutate
                  (aset (che-message-content message) 0 ?X)
                  (setf (che-message-metadata message)
                        (plist-put (che-message-metadata message) :model-name "changed-after"))
                  (should-error (che-ui--start-successor-incorporations (list message))))
                 ('cancel (che-ui-cancel-response))
                 ('switch
                  (setq che--current-session (make-che-session :id "foreign"))
                  (should-not (che-ui--pending-user-turn-p))
                  (setq che--current-session session))
                 ('kill (kill-buffer buffer))))
             (che-test-store-wait
              (lambda () (zerop (che-session-store-pending store))))
             (if (memq action '(dispatch duplicate mutate))
                 (progn
                   (should (= calls 1))
                   (should (eq model 'deepseek))
                   (should (equal ids '("successor-one")))
                   (should (equal texts '("continue source run")))
                   (should (= 4 (che-session-store-revision store)))
                   (should (equal run-id
                                  (che-ui--successor-admission-value
                                   (che-ui--successor-admission session) 'runId))))
               (should (zerop calls)))
             (when (buffer-live-p buffer)
               (with-current-buffer buffer
                 (should-not (che-ui--pending-user-turn-p))))))
       (when (buffer-live-p buffer) (kill-buffer buffer))))))

(ert-deftest che-successor-storage-confirms-all-stages-before-dispatch ()
  (che-successor-storage-test-exercise 'dispatch))
(ert-deftest che-successor-storage-cancel-fences-late-ack ()
  (che-successor-storage-test-exercise 'cancel))
(ert-deftest che-successor-storage-switch-revokes-ingress ()
  (che-successor-storage-test-exercise 'switch))
(ert-deftest che-successor-storage-closed-buffer-dispatches-nothing ()
  (che-successor-storage-test-exercise 'kill))
(ert-deftest che-successor-storage-admission-failure-dispatches-nothing ()
  (che-successor-storage-test-exercise 'failure))

(ert-deftest che-successor-storage-duplicate-pending-start-is-idempotent ()
  (che-successor-storage-test-exercise 'duplicate))
(ert-deftest che-successor-storage-captures-messages-and-rejects-changed-duplicate ()
  (che-successor-storage-test-exercise 'mutate))

(ert-deftest che-successor-storage-clear-admission-is-acknowledged ()
  (che-test-with-temp-dir
   (let* ((che-session-directory temp-dir)
          (che-session-writer--worker-file
           (che-test-writer-wrapper temp-dir
            '(advice-add 'che-session-writer-worker--records :before
              (lambda (&rest _) (sleep-for 0.08)))))
          (session (che-session-create "admission cleanup" 'kimi))
          (record '((batchId . "batch-one") (runId . "reserved-run")
                    (sourceRunId . "source-run") (inputIds . ["input-one"])
                    (createdAtMs . 1))))
     (che-model-storage-test--settle
      (che-session-set-metadata-async session che-ui--successor-admission-metadata-key record))
     (should-not (che-ui--clear-successor-admission session "foreign-run"))
     (let ((handle (che-ui--clear-successor-admission session "reserved-run")))
       (should (che-session-store-handle-p handle))
       (should (equal record (che-ui--successor-admission session)))
       (che-model-storage-test--settle handle)
       (should (che-session-store-handle-published-p handle))
       (should-not (che-ui--successor-admission session))))))

(ert-deftest che-successor-storage-clear-does-not-remove-newer-queued-admission ()
  (che-test-with-temp-dir
   (let* ((che-session-directory temp-dir)
          (session (che-session-create "queued admission cleanup" 'kimi))
          (old '((batchId . "batch-one") (runId . "old-run")
                 (sourceRunId . "source-run") (inputIds . ["input-one"])
                 (createdAtMs . 1)))
          (new (copy-tree old)))
     (setcdr (assq 'runId new) "new-run")
     (che-model-storage-test--settle
      (che-session-set-metadata-async session che-ui--successor-admission-metadata-key old))
     (let ((handle (che-session-set-metadata-async
                    session che-ui--successor-admission-metadata-key new)))
       (should-not (che-ui--clear-successor-admission session "old-run"))
       (che-model-storage-test--settle handle)
       (should (equal new (che-ui--successor-admission session)))))))
