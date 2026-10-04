;;; test-che-session-producer-publication.el --- Native producer live checks -*- lexical-binding: t -*-
(require 'ert)
(require 'test-helper)
(require 'che-session-publication-check)

(defun che-test-producer-publication-submit (kind session continuation)
  "Submit one native KIND transaction with CONTINUATION in the isolated fixture."
  (pcase kind
    ('messages (che-session-append-messages-async
                session (list (make-che-message :id "new-record" :role :user
                                               :content "added" :timestamp (current-time))) continuation))
    ('metadata (che-session-set-metadata-async session 'producerFlag "confirmed" continuation))
    ('summary (che-session-add-summary session "new summary" nil continuation))
    (_ (ert-fail "Unknown producer fixture"))))

(ert-deftest che-session-producer-publication-native-checks-no-whole-json-after-ack ()
  (dolist (kind '(messages metadata summary))
    (che-test-with-temp-dir
     (let* ((che-session-directory temp-dir)
            (session (che-session-create "producer live" 'kimi))
            (create (symbol-function 'che-session-publication-check-create))
            (encode (symbol-function 'json-encode))
            live-check-started (effects 0))
       (setf (che-session-messages session)
             (list (make-che-message :id "history" :role :user
                                     :content (make-string 16384 ?a) :timestamp (current-time))))
       (che-model-storage-test--settle (che-session-save-async session))
       (cl-letf (((symbol-function 'che-session-publication-check-create)
                  (lambda (&rest args)
                    (let ((check (apply create args)))
                      (lambda (&rest values)
                        (setq live-check-started t)
                        (apply check values)))))
                 ((symbol-function 'json-encode)
                  (lambda (&rest args)
                    ;; Bounded numeric tokens remain legal; whole records do not.
                    (when (and live-check-started (or (consp (car args)) (vectorp (car args))))
                      (ert-fail "Producer re-encoded whole JSON after live check started"))
                    (apply encode args))))
         (let ((handle (che-test-producer-publication-submit
                        kind session (lambda (&rest _) (cl-incf effects)))))
           (che-model-storage-test--settle handle)
           (should live-check-started)
           (should (che-session-store-handle-published-p handle))
           (should (= 1 effects))))
       (pcase kind
         ('messages (should (= 2 (length (che-session-messages session)))))
         ('metadata (should (equal "confirmed" (che-session-metadata-get session 'producerFlag))))
         ('summary (should (= 1 (length (che-session-summaries session))))))))))

(ert-deftest che-session-producer-publication-late-history-mutation-refuses-all-producers ()
  (dolist (kind '(messages metadata summary))
    (che-test-with-temp-dir
     (let* ((che-session-directory temp-dir)
            (session (che-session-create "producer drift" 'kimi))
            (create (symbol-function 'che-session-publication-check-create))
            (step (symbol-function 'che-session-publication-json-step))
            live-check-started mutated (effects 0))
       (setf (che-session-messages session)
             (list (make-che-message :id "history" :role :user
                                     :content (make-string 16384 ?a) :timestamp (current-time))))
       (che-model-storage-test--settle (che-session-save-async session))
       (let ((revision (che-session-committed-revision session)))
         (cl-letf (((symbol-function 'che-session-publication-check-create)
                    (lambda (&rest args)
                      (let ((check (apply create args)))
                        (lambda (&rest values)
                          (setq live-check-started t)
                          (apply check values)))))
                   ((symbol-function 'che-session-publication-json-step)
                    (lambda (&rest args)
                      (let ((outcome (apply step args)))
                        (when (and live-check-started (eq outcome 'equal) (not mutated))
                          (setq mutated t)
                          (aset (che-message-content (car (che-session-messages session))) 16383 ?b))
                        outcome))))
           (let ((handle (che-test-producer-publication-submit
                          kind session (lambda (&rest _) (cl-incf effects)))))
             (che-test-store-wait (lambda () (che-session-store-handle-done-p handle)))
             (should mutated)
             (should (che-session-store-handle-committed-p handle))
             (should-not (che-session-store-handle-published-p handle))
             (should (zerop effects))
             (should (= revision (che-session-committed-revision session)))
             (should (= 1 (length (che-session-messages session))))
             (should-not (che-session-metadata-get session 'producerFlag))
             (should-not (che-session-summaries session)))))))))

(ert-deftest che-session-producer-publication-batch-has-finite-node-bound ()
  (let ((calls 0) limits budgets)
    (cl-letf (((symbol-function 'float-time) (lambda (&rest _) 0)))
      (should (eq 'pending
                  (che-session-publication-check--step-batch
                   (lambda (_cursor nodes seconds)
                     (cl-incf calls) (push nodes limits) (push seconds budgets) 'pending)
                   nil 'pending))))
    (should (= 8 calls))
    (should (= 512 (apply #'+ limits)))
    (should (seq-every-p (lambda (budget) (= 0.002 budget)) budgets))))

(ert-deftest che-session-producer-publication-batch-yields-after-slow-step ()
  (let ((clock 0) (calls 0))
    (cl-letf (((symbol-function 'float-time) (lambda (&rest _) clock)))
      (should (eq 'pending
                  (che-session-publication-check--step-batch
                   (lambda (_cursor _nodes _seconds)
                     (cl-incf calls) (setq clock 0.004) 'pending)
                   nil 'pending))))
    (should (= 1 calls))))

(ert-deftest che-session-message-admission-defers-whole-journal-encoding ()
  "Appending a turn returns before byte preparation and publishes only after ACK."
  (che-test-with-temp-dir
   (let* ((che-session-directory temp-dir)
          (session (che-session-create "message preparation" 'kimi))
          (message (make-che-message :id "queued-turn" :role :user
                                     :content (make-string 65536 ?x)
                                     :timestamp (current-time)))
          handle)
     (che-model-storage-test--settle (che-session-save-async session))
     (cl-letf (((symbol-function 'che-session--view-bytes)
                (lambda (&rest _) (ert-fail "Synchronous whole-journal encoding"))))
       (setq handle (che-session-append-messages-async session (list message))))
     (should (che-session-store-handle-p handle))
     (should-not (che-session-messages session))
     (che-model-storage-test--settle handle)
     (should (che-session-store-handle-published-p handle))
     (should (equal "queued-turn" (che-message-id (car (che-session-messages session)))))
     (should (equal (che-message-content message)
                    (che-message-content (car (che-session-messages session))))))))


(ert-deftest che-session-summary-admission-defers-whole-journal-encoding ()
  "Summary bytes prepare asynchronously; retries keep the committed revision."
  (che-test-with-temp-dir
   (let* ((che-session-directory temp-dir)
          (session (che-session-create "summary preparation" 'kimi))
          handle result)
     (setf (che-session-messages session)
           (list (make-che-message :id "long-history" :role :user
                                   :content (make-string 65536 ?s)
                                   :timestamp (current-time))))
     (che-model-storage-test--settle (che-session-save-async session))
     (cl-letf (((symbol-function 'che-session--view-bytes)
                (lambda (&rest _) (ert-fail "Synchronous full summary baseline"))))
       (setq handle (che-session-add-summary
                     session "Confirmed summary" '((source . "fixture"))
                     (lambda (entry) (setq result entry)))))
     (should (che-session-store-handle-p handle))
     (should-not (che-session-summaries session))
     (should-not result)
     (che-model-storage-test--settle handle)
     (should (equal "Confirmed summary" (alist-get 'summary result)))
     (should (= 1 (length (che-session-summaries session))))
     (let ((revision (che-session-committed-revision session)))
       (should-not (che-session-update-summary-metadata
                    session (alist-get 'id result) '((source . "fixture"))))
       (should (= revision (che-session-committed-revision session)))))))

(provide 'test-che-session-producer-publication)
;;; test-che-session-producer-publication.el ends here
