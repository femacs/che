;;; test-che-session-explicit-edit.el --- Explicit save and clear ACK -*- lexical-binding: t -*-

(require 'ert)
(require 'test-helper)
(require 'che-session)
(require 'che-ui)

(defun che-session-edit-test--seed ()
  "Create a real owned journal with one history message in this fixture."
  (let ((session (che-session-create "Explicit edit" 'kimi)))
    (che-session-add-message
     session (make-che-message :id "history-kept" :role :user :content "Keep history"
                               :timestamp (current-time)))
    (che-session-metadata-set session 'fixture-identity "Retained")
    (let ((handle (che-session-save-async session)))
      (che-test-store-wait (lambda () (che-session-store-handle-done-p handle)))
      (should (che-session-store-handle-published-p handle)))
    session))

(defun che-session-edit-test--settle (handle)
  "Await actual publication in the batch event loop."
  (should (che-session-store-handle-p handle))
  (che-test-store-wait (lambda () (che-session-store-handle-done-p handle)))
  (should (che-session-store-handle-published-p handle)))

(ert-deftest che-session-edit-save-retains-queued-message-and-journal-prefix ()
  (che-test-with-temp-dir
   (let* ((che-session-directory temp-dir)
          (session (che-session-edit-test--seed))
          (file (che-session--file-name (che-session-id session))) messages)
     (let ((before (che-test-store-read file)))
       (with-temp-buffer
         (setq-local che--current-session session)
         (cl-letf (((symbol-function 'che-ui--insert-system-message)
                    (lambda (text) (push text messages)))
                   ((symbol-function 'che-session-save)
                    (lambda (&rest _) (ert-fail "Explicit save used sync writer"))))
           (che-session-append-messages-async
            session (list (make-che-message :id "queued" :role :assistant :content "Queued"
                                            :timestamp (current-time))))
           (let ((handle (che-ui--command-save "")))
             (should-not messages)
             (should (= 1 (length (che-session-messages session))))
             (che-session-edit-test--settle handle))
           (should (= 1 (length messages)))
           (should (string-match-p "Saved" (car messages)))))
       (should (string-prefix-p before (che-test-store-read file)))
       (let ((restored (che-session-load (che-session-id session))))
         (should (equal '("history-kept" "queued")
                        (mapcar #'che-message-id (che-session-messages restored)))))))))

(ert-deftest che-session-edit-clear-publishes-empty-history-before-redraw ()
  (che-test-with-temp-dir
   (let* ((che-session-directory temp-dir)
          (session (che-session-edit-test--seed)) (redraws 0) messages)
     (che-session-edit-test--settle (che-session-add-summary session "Earlier context"))
     (should (che-session-summaries session))
     (with-temp-buffer
       (setq-local che--current-session session)
       (cl-letf (((symbol-function 'yes-or-no-p) (lambda (&rest _) t))
                 ((symbol-function 'che-ui-setup-buffer) (lambda (_) (cl-incf redraws)))
                 ((symbol-function 'che-ui--insert-system-message)
                  (lambda (text) (push text messages))))
         (let ((handle (che-ui--command-clear "")))
           (should (= 1 (length (che-session-messages session))))
           (should (che-session-summaries session))
           (should (= 0 redraws))
           (should-not messages)
           (che-session-edit-test--settle handle))
         (should (= 1 redraws))
         (should (string-match-p "cleared" (car messages)))))
     (should-not (che-session-messages session))
     (should-not (che-session-leaf-message-id session))
     (should-not (che-session-summaries session))
     (let ((restored (che-session-load (che-session-id session))))
       (should-not (che-session-messages restored))
       (should-not (che-session-leaf-message-id restored))
       (should (equal "Retained" (che-session-metadata-get restored 'fixture-identity)))))))

(ert-deftest che-session-edit-failed-clear-retains-history-and-visible-buffer ()
  (che-test-with-temp-dir
   (let* ((che-session-directory temp-dir)
          (che-session-writer--worker-file
           (che-test-writer-wrapper
            temp-dir
            '(advice-add 'che-session-writer-worker--atomic :before
              (lambda (file bytes)
                (when (and (string-suffix-p ".jsonl" file)
                           (not (string-match-p "history-kept" bytes)))
                  (error "fixture clear replacement failure"))))))
          (session (che-session-edit-test--seed))
          (file (che-session--file-name (che-session-id session)))
          (before (che-test-store-read file)) (redraws 0) messages)
     (with-temp-buffer
       (setq-local che--current-session session)
       (cl-letf (((symbol-function 'yes-or-no-p) (lambda (&rest _) t))
                 ((symbol-function 'che-ui-setup-buffer) (lambda (_) (cl-incf redraws)))
                 ((symbol-function 'che-ui--insert-system-message)
                  (lambda (text) (push text messages))))
         (let ((handle (che-ui--command-clear "")))
           (che-test-store-wait (lambda () (che-session-store-handle-done-p handle)))
           (should-not (che-session-store-handle-published-p handle)))
         (should (= 0 redraws))
         (should (string-match-p "not confirmed" (car messages)))))
     (should (= 1 (length (che-session-messages session))))
     (should (equal "history-kept" (che-session-leaf-message-id session)))
     (should (equal before (che-test-store-read file))))))

(ert-deftest che-session-edit-clear-then-queued-message-adopts-only-new-history ()
  (che-test-with-temp-dir
   (let* ((che-session-directory temp-dir)
          (session (che-session-edit-test--seed)))
     (che-session-clear-messages-async session)
     (let ((handle (che-session-append-messages-async
                    session (list (make-che-message :id "after-clear" :role :user
                                                    :content "New history" :timestamp (current-time))))))
       (should (= 1 (length (che-session-messages session))))
       (che-session-edit-test--settle handle))
     (should (equal '("after-clear") (mapcar #'che-message-id (che-session-messages session))))
     (should (equal "after-clear" (che-session-leaf-message-id session))))))

(ert-deftest che-session-edit-clear-late-ack-does-not-redraw-another-session ()
  (che-test-with-temp-dir
   (let* ((che-session-directory temp-dir)
          (session (che-session-edit-test--seed))
          (other (make-che-session :id "other-clear" :name "Other")) (redraws 0) messages)
     (with-temp-buffer
       (setq-local che--current-session session)
       (cl-letf (((symbol-function 'yes-or-no-p) (lambda (&rest _) t))
                 ((symbol-function 'che-ui-setup-buffer) (lambda (_) (cl-incf redraws)))
                 ((symbol-function 'che-ui--insert-system-message)
                  (lambda (text) (push text messages))))
         (let ((handle (che-ui--command-clear "")))
           (setq-local che--current-session other)
           (che-session-edit-test--settle handle))
         (should (= 0 redraws))
         (should-not messages)))
     (should-not (che-session-messages session))
     (should (equal "Other" (che-session-name other))))))

(ert-deftest che-session-edit-cancelled-clear-retains-owned-history ()
  (che-test-with-temp-dir
   (let* ((che-session-directory temp-dir)
          (session (che-session-edit-test--seed))
          (file (che-session--file-name (che-session-id session)))
          (before (che-test-store-read file)) (callbacks 0)
          (store (che-session-storage session))
          (handle (che-session-clear-messages-async
                   session (lambda (&rest _) (cl-incf callbacks)))))
     (che-session-store-cancel store handle)
     (should (che-session-store-handle-done-p handle))
     (should-not (che-session-store-handle-published-p handle))
     (accept-process-output nil 0.03)
     (should (zerop callbacks))
     (should (= 1 (length (che-session-messages session))))
     (should (equal before (che-test-store-read file))))))

(ert-deftest che-session-edit-declined-clear-admits-no-write ()
  (che-test-with-temp-dir
   (let* ((che-session-directory temp-dir)
          (session (che-session-edit-test--seed))
          (revision (che-session-committed-revision session)))
     (with-temp-buffer
       (setq-local che--current-session session)
       (cl-letf (((symbol-function 'yes-or-no-p) (lambda (&rest _) nil)))
         (che-test-silently (che-ui--command-clear ""))))
     (should (= revision (che-session-committed-revision session)))
     (should (= 0 (che-session-store-pending (che-session-storage session))))
     (should (= 1 (length (che-session-messages session)))))))


(ert-deftest che-session-edit-clear-does-not-copy-history-into-empty-candidate ()
  (che-test-with-temp-dir
   (let* ((che-session-directory temp-dir)
          (session (che-session-create "bounded clear candidate" 'kimi))
          (message (make-che-message :id "large-history" :role :user
                                     :content (make-string 65536 ?x) :timestamp (current-time)))
          (copy (symbol-function 'che-session-store--copy-detached))
          (history-record-copies 0) handle)
     (setf (che-session-messages session) (list message)
           (che-session-leaf-message-id session) "large-history"
           (che-session-summaries session) '(((id . "summary") (summary . "Keep until ACK"))))
     (che-session-metadata-set session 'fixture-identity "Retained")
     (che-session-edit-test--settle (che-session-save-async session))
     (cl-letf (((symbol-function 'che-session-store--copy-detached)
                (lambda (value &optional strings)
                  (when (eq value message) (cl-incf history-record-copies))
                  (funcall copy value strings))))
       (setq handle (che-session-clear-messages-async session)))
     (should (= 0 history-record-copies))
     (should (eq message (car (che-session-messages session))))
     (should (equal "large-history" (che-session-leaf-message-id session)))
     (should (che-session-summaries session))
     (che-session-edit-test--settle handle)
     (should-not (che-session-messages session))
     (should-not (che-session-leaf-message-id session))
     (should-not (che-session-summaries session))
     (should (equal "Retained" (che-session-metadata-get session 'fixture-identity)))
     (let ((restored (che-session-load (che-session-id session))))
       (should-not (che-session-messages restored))
       (should-not (che-session-summaries restored))
       (should (equal "Retained" (che-session-metadata-get restored 'fixture-identity)))))))

(provide 'test-che-session-explicit-edit)
;;; test-che-session-explicit-edit.el ends here
