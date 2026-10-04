;;; test-che-metadata-preparation.el --- Native metadata preparation -*- lexical-binding: t -*-

(require 'ert)
(require 'test-helper)
(require 'che-session)

(ert-deftest che-metadata-preparation-admission-does-not-encode-whole-view ()
  "Ordinary metadata reserves detached records, then prepares bytes in steps."
  (che-test-with-temp-dir
   (let* ((che-session-directory temp-dir)
          (session (che-session-create "Metadata preparation" 'kimi))
          handle (ticks 0) timer)
     (che-session-add-message
      session (make-che-message :id "large-metadata-history" :role :user
                                :content (make-string 12000 ?x)))
     (cl-letf (((symbol-function 'che-session--view-bytes)
                (lambda (&rest _) (ert-fail "Admission encoded a whole Session")))
               ((symbol-function 'che-session--entries-bytes)
                (lambda (&rest _) (ert-fail "Admission encoded all records"))))
       (setq handle (che-session-update-metadata-async
                     session '((fixture-one . "first") (fixture-two . "second")) nil)))
     (should-not (che-session-metadata-get session 'fixture-one))
     (should-not (che-session-store-handle-done-p handle))
     (setq timer (run-at-time 0.001 0.001 (lambda () (cl-incf ticks))))
     (unwind-protect
         (progn
           (che-test-store-wait (lambda () (che-session-store-handle-done-p handle)))
           (should (che-session-store-handle-committed-p handle))
           (should (> ticks 0))
           (should (equal "first" (che-session-metadata-get session 'fixture-one)))
           (should (equal "second" (che-session-metadata-get session 'fixture-two)))
           (should (= 12000 (length (che-message-content
                                    (car (che-session-messages session)))))))
       (cancel-timer timer)))))

(ert-deftest che-metadata-preparation-live-mutation-refuses-publication ()
  "Deferred byte preparation retains the original live-source CAS fence."
  (che-test-with-temp-dir
   (let* ((che-session-directory temp-dir)
          (session (che-session-create "Metadata fence" 'kimi))
          (handle (che-session-set-metadata-async session 'fixture-owned "Confirmed")))
     (che-session-metadata-set session 'fixture-drift "Changed before ACK")
     (che-test-store-wait (lambda () (che-session-store-handle-done-p handle)))
     ;; Disk ACK is distinct from successful live publication.
     (should (che-session-store-handle-committed-p handle))
     (should-not (che-session-store-handle-published-p handle))
     (should (che-session-store-handle-reason handle))
     (should-not (che-session-metadata-get session 'fixture-owned))
     (should (che-session-store-frozen-p (che-session-store-get
                                         (car (che-session--authority-key session))
                                         (che-session-id session)))))))

(provide 'test-che-metadata-preparation)
;;; test-che-metadata-preparation.el ends here
