;;; test-che-session-preparation.el --- Owned reservations -*- lexical-binding: t -*-
(require 'ert)
(require 'test-helper)
(require 'che-session)
(require 'che-session-store)

(defun che-preparation-test-submit (session store preparation &rest options)
  "Reserve a native full replacement with detached revision-bearing records."
  (let* ((revision (1+ (che-session-store-base-revision store)))
         (view (che-session--stamped-view (che-session--logical-view session) revision)))
    (apply #'che-session-store-submit store 'replace-jsonl nil
           :sealed (list :view view
                         :digest (secure-hash 'sha256
                                  (encode-coding-string (che-session--view-bytes view) 'utf-8-unix)))
           :intent (list :kind 'replace-jsonl :revision revision)
           :preparation preparation options)))

(ert-deftest che-session-preparation-owned-order-and-input ()
  (che-test-with-temp-dir
   (che-test-store-isolated
    (let* ((session (che-session-create "reservation" 'kimi))
           (store (che-session-storage session)) first second finish bytes
           (starts 0) (cleanups 0) published)
      (unwind-protect
          (progn
            (setq first
                  (che-preparation-test-submit session store
                   (lambda (seal _intent done)
                     (cl-incf starts)
                     (setq bytes (che-session--view-bytes (plist-get seal :view)) finish done)
                     (lambda () (cl-incf cleanups)))
                   :publish (lambda (&rest _) (push 'first published))))
            (should (= starts 0))
            (should (= 1 (plist-get (che-session-store-inspect store) :preparation-pending)))
            (should (= 1 (che-session-store-base-revision store)))
            (should-not (che-session-store-handle-done-p first))
            (setf (che-session-name session) "second")
            (setq second (che-test-store-submit-replace session store
                          :publish (lambda (&rest _) (push 'second published))))
            (should (= 2 (che-session-store-base-revision store)))
            (che-test-store-wait (lambda () finish))
            (should (string-match-p "reservation" bytes))
            (should-not (string-match-p "second" bytes))
            (should-not (che-session-store-handle-done-p second))
            (should-not (che-session-writer-active (che-session-store-writer store)))
            (funcall finish bytes)
            (funcall finish "duplicate completion")
            (che-test-store-wait (lambda () (che-session-store-handle-done-p second)))
            (should (= cleanups 1))
            (should (equal '(second first) published))
            (should (che-session-store-handle-published-p first))
            (should (che-session-store-handle-published-p second))
            (should (= 2 (che-session-store-revision store))))
        (che-test-store-close store))))))

(ert-deftest che-session-preparation-cancel-and-late-result ()
  (che-test-with-temp-dir
   (che-test-store-isolated
    (let* ((session (che-session-create "cancel reservation" 'kimi))
           (store (che-session-storage session)) first second finish bytes
           (cleanups 0) (effects 0))
      (unwind-protect
          (progn
            (setq first
                  (che-preparation-test-submit session store
                   (lambda (seal _intent done)
                     (setq bytes (che-session--view-bytes (plist-get seal :view)) finish done)
                     (lambda () (cl-incf cleanups)))
                   :continuation (lambda (&rest _) (cl-incf effects)))
                  second (che-test-store-submit-replace session store))
            (che-test-store-wait (lambda () finish))
            (che-session-store-cancel store first)
            (funcall finish bytes)
            (should (eq 'cancelled (che-session-store-handle-status first)))
            (should (eq 'cancelled (che-session-store-handle-status second)))
            (should (= cleanups 1))
            (should (= effects 0))
            (should (= 0 (che-session-store-pending store)))
            (should (= 0 (che-session-store-revision store)))
            (should-not (che-session-store-frozen-p store)))
        (che-test-store-close store))))))

(ert-deftest che-session-preparation-inline-cleanup-before-dispatch ()
  (che-test-with-temp-dir
   (che-test-store-isolated
    (let* ((session (che-session-create "inline preparation" 'kimi))
           (store (che-session-storage session)) handle (cleaned nil))
      (unwind-protect
          (progn
            (setq handle
                  (che-preparation-test-submit session store
                   (lambda (seal _intent done)
                     (funcall done (che-session--view-bytes (plist-get seal :view)))
                     (should-not (che-session-writer-active (che-session-store-writer store)))
                     (lambda () (setq cleaned t)))
                   :publish (lambda (&rest _) (should cleaned))))
            (che-test-store-wait (lambda () (che-session-store-handle-done-p handle)))
            (should cleaned)
            (should (che-session-store-handle-published-p handle)))
        (che-test-store-close store))))))

(ert-deftest che-session-preparation-failure-refuses-dependent-suffix ()
  (dolist (mode '(invalid cleanup deadline digest expired cleanup-expired))
    (che-test-with-temp-dir
     (che-test-store-isolated
      (let* ((che-session-store-preparation-timeout 0.05)
             (session (che-session-create "failed preparation" 'kimi))
             (store (che-session-storage session)) first second finish
             (cleanups 0) (effects 0))
        (unwind-protect
            (progn
              (setq first
                    (che-preparation-test-submit session store
                     (lambda (seal _intent done)
                       (setq finish done)
                       (when (eq mode 'expired)
                         (setf (che-session-store-candidate-preparation-expires
                                (che-session-store--pending-candidate store first))
                               (- (float-time) 1)))
                       (unless (eq mode 'deadline)
                         (funcall done
                                  (cond ((eq mode 'invalid) nil)
                                        ((eq mode 'digest) "wrong bytes")
                                        (t (che-session--view-bytes (plist-get seal :view))))))
                       (lambda () (cl-incf cleanups)
                         (when (eq mode 'cleanup-expired) (sleep-for 0.06))
                         (when (eq mode 'cleanup) (error "cleanup failure"))))
                     :continuation (lambda (&rest _) (cl-incf effects)))
                    second (che-test-store-submit-replace session store))
              (che-test-store-wait (lambda () (che-session-store-handle-done-p second)))
              (when finish (funcall finish "late invalid result"))
              (should (eq 'refused (che-session-store-handle-status first)))
              (should (eq 'refused (che-session-store-handle-status second)))
              (should (= cleanups 1))
              (should (= effects 0))
              (should (= 0 (che-session-store-revision store)))
              (should-not (che-session-writer-active (che-session-store-writer store))))
          (che-test-store-close store)))))))

(ert-deftest che-session-preparation-close-cleans-and-revokes-late-callback ()
  (che-test-with-temp-dir
   (che-test-store-isolated
    (let* ((session (che-session-create "closed preparation" 'kimi))
           (store (che-session-storage session)) handle finish bytes (cleanups 0))
      (unwind-protect
          (progn
            (setq handle (che-preparation-test-submit session store
                          (lambda (seal intent done)
                            (setq bytes (che-session--view-bytes (plist-get seal :view)) finish done)
                            (setf (plist-get intent :revision) 99)
                            (should (= 1 (plist-get
                                          (che-session-store-candidate-intent
                                           (che-session-store--pending-candidate store handle)) :revision)))
                            (lambda () (cl-incf cleanups)))))
            (che-test-store-wait (lambda () finish))
            (che-session-store-close store)
            (funcall finish bytes)
            (should (= cleanups 1))
            (should (eq 'cancelled (che-session-store-handle-status handle)))
            (should (= 0 (che-session-store-revision store))))
        (che-test-store-close store))))))

(ert-deftest che-session-preparation-publication-gate-holds-ready-and-cancelled-suffix ()
  (dolist (mode '(complete cancel))
    (che-test-with-temp-dir
     (che-test-store-isolated
      (let* ((session (che-session-create "publication reservation" 'kimi))
             (store (che-session-storage session)) first second third
             publication-done preparation-done bytes published)
        (unwind-protect
            (progn
              (setq first (che-test-store-submit-replace session store
                           :publication-check (lambda (_ack _handle done)
                                                (setq publication-done done) nil)
                           :publish (lambda (&rest _) (push 'first published)))
                    second (che-preparation-test-submit session store
                            (lambda (seal _intent done)
                              (setq preparation-done done
                                    bytes (che-session--view-bytes (plist-get seal :view))) nil)
                            :publish (lambda (&rest _) (push 'second published)))
                    third (che-test-store-submit-replace session store
                           :publish (lambda (&rest _) (push 'third published))))
              (che-test-store-wait (lambda () (and publication-done preparation-done)))
              (if (eq mode 'cancel)
                  (che-session-store-cancel store second)
                (funcall preparation-done bytes))
              (should-not (che-session-store-handle-done-p second))
              (should-not (che-session-store-handle-done-p third))
              (should-not (che-session-writer-active (che-session-store-writer store)))
              (funcall publication-done 'verified)
              (che-test-store-wait (lambda () (che-session-store-handle-done-p third)))
              (should (che-session-store-handle-published-p first))
              (if (eq mode 'cancel)
                  (progn
                    (should (eq 'cancelled (che-session-store-handle-status second)))
                    (should (eq 'cancelled (che-session-store-handle-status third)))
                    (should (equal '(first) published))
                    (should (= 1 (che-session-store-revision store))))
                (should (equal '(third second first) published))
                (should (= 3 (che-session-store-revision store)))))
          (che-test-store-close store)))))))

(ert-deftest che-session-preparation-frozen-owner-does-not-start-producer ()
  (che-test-with-temp-dir
   (che-test-store-isolated
    (let* ((session (che-session-create "revoked preparation" 'kimi))
           (store (che-session-storage session)) handle (starts 0))
      (unwind-protect
          (progn
            (setq handle (che-preparation-test-submit session store
                          (lambda (&rest _) (cl-incf starts))))
            (che-session-store--freeze store "test owner revoked before preparation")
            (che-test-store-wait (lambda () (che-session-store-handle-done-p handle)))
            (should (= starts 0))
            (should (eq 'refused (che-session-store-handle-status handle)))
            (should (= 0 (che-session-store-revision store))))
        (che-test-store-close store))))))

(ert-deftest che-session-preparation-reentrant-dispatch-submits-reservation-once ()
  "A nested event during writer submission cannot submit the same reservation."
  (che-test-with-temp-dir
   (che-test-store-isolated
    (let* ((session (che-session-create "nested dispatch" 'kimi))
           (store (che-session-storage session))
           (submit (symbol-function 'che-session-writer-submit))
           (submissions 0) reentered handle)
      (unwind-protect
          (cl-letf (((symbol-function 'che-session-writer-submit)
                     (lambda (&rest args)
                       (cl-incf submissions)
                       (unless reentered
                         (setq reentered t)
                         (che-session-store--dispatch-ready store))
                       (apply submit args))))
            (setq handle
                  (che-preparation-test-submit
                   session store
                   (lambda (seal _intent done)
                     (funcall done (che-session--view-bytes (plist-get seal :view)))
                     nil)))
            (che-test-store-wait
             (lambda () (che-session-store-handle-done-p handle)))
            (should reentered)
            (should (= submissions 1))
            (should (che-session-store-handle-published-p handle))
            (should (= 1 (che-session-store-revision store)))
            (should (zerop (che-session-store-pending store))))
        (che-test-store-close store))))))

(defun che-preparation-test-reentrant-cancel (phase)
  "Cancel a native reservation and suffix at submission PHASE."
  (che-test-with-temp-dir
   (che-test-store-isolated
    (let* ((session (che-session-create "nested cancel" 'kimi))
           (store (che-session-storage session))
           (submit (symbol-function 'che-session-writer-submit))
           (dispatch (symbol-function 'che-session-writer--dispatch))
           first second finish bytes cancelled (effects 0))
      (unwind-protect
          (progn
            (setq first (che-preparation-test-submit
                         session store
                         (lambda (seal _intent done)
                           (setq finish done bytes (che-session--view-bytes (plist-get seal :view)))
                           nil)
                         :continuation (lambda (&rest _) (cl-incf effects))))
            (che-test-store-wait (lambda () finish))
            (setq second (che-test-store-submit-replace
                          session store :continuation (lambda (&rest _) (cl-incf effects))))
            (cl-letf (((symbol-function 'che-session-writer-submit)
                       (lambda (&rest args)
                         (when (and (eq phase 'before-submit) (not cancelled))
                           (setq cancelled t)
                           (che-session-store-cancel store first))
                         (apply submit args)))
                      ((symbol-function 'che-session-writer--dispatch)
                       (lambda (writer)
                         (when (and (eq phase 'before-send) (not cancelled)
                                    (che-session-writer-queue writer))
                           (setq cancelled t)
                           (che-session-store-cancel store first))
                         (funcall dispatch writer))))
              (funcall finish bytes)
              (che-test-store-wait (lambda () (che-session-store-handle-done-p second))))
            (should cancelled)
            (should (eq 'cancelled (che-session-store-handle-status first)))
            (should (eq 'cancelled (che-session-store-handle-status second)))
            (should-not (che-session-store-frozen-p store))
            (should (zerop effects))
            (should (zerop (che-session-store-revision store)))
            (should (zerop (che-session-store-pending store)))
            (should-not (file-exists-p (expand-file-name (concat (che-session-id session) ".jsonl") (che-session-store-directory store)))))
        (che-test-store-close store))))))

(ert-deftest che-session-preparation-reentrant-cancel-before-submit ()
  (che-preparation-test-reentrant-cancel 'before-submit))

(ert-deftest che-session-preparation-reentrant-cancel-before-send ()
  (che-preparation-test-reentrant-cancel 'before-send))

(ert-deftest che-session-writer-admission-nested-dispatch-does-not-send ()
  "Admission binds identity without opening the physical send boundary."
  (che-test-with-temp-dir
   (che-test-store-isolated
    (let* ((session (che-session-create "admission boundary" 'kimi))
           (store (che-session-storage session))
           (writer (che-session-store-writer store))
           (file (expand-file-name (concat (che-session-id session) ".jsonl")
                                   (che-session-store-directory store)))
           (bytes (che-session--view-bytes
                   (che-session--stamped-view (che-session--logical-view session) 1)))
           identity result)
      (unwind-protect
          (progn
            (che-test-store-wait (lambda () (che-session-writer-ready writer)))
            (let ((job (che-session-writer-submit
                        writer 'replace-jsonl bytes (lambda (value) (setq result value)) nil
                        (lambda (value)
                          (setq identity value)
                          (che-session-writer--dispatch writer)
                          (should-not (che-session-writer-active writer))
                          (should-not (file-exists-p file))))))
              (should (equal job identity)))
            (che-test-store-wait (lambda () result))
            (should (eq 'committed (plist-get result :status)))
            (should (equal bytes (che-test-store-read file))))
        (che-test-store-close store))))))

(ert-deftest che-session-writer-admission-failure-cancels-before-send ()
  "Failed admission writes nothing and leaves the owner usable."
  (che-test-with-temp-dir
   (che-test-store-isolated
    (let* ((session (che-session-create "admission refusal" 'kimi))
           (store (che-session-storage session))
           (writer (che-session-store-writer store))
           (file (expand-file-name (concat (che-session-id session) ".jsonl")
                                   (che-session-store-directory store)))
           (bytes (che-session--view-bytes
                   (che-session--stamped-view (che-session--logical-view session) 1)))
           result (callbacks 0))
      (unwind-protect
          (progn
            (che-test-store-wait (lambda () (che-session-writer-ready writer)))
            (should-error
             (che-session-writer-submit
              writer 'replace-jsonl bytes
              (lambda (value) (cl-incf callbacks) (setq result value)) nil
              (lambda (_) (error "Admission test refusal"))))
            (should (= callbacks 1))
            (should (eq 'cancelled (plist-get result :status)))
            (should-not (che-session-writer-active writer))
            (should-not (che-session-writer-queue writer))
            (should-not (file-exists-p file))
            (setq result nil)
            (che-session-writer-submit writer 'replace-jsonl bytes
             (lambda (value) (cl-incf callbacks) (setq result value)))
            (che-test-store-wait (lambda () result))
            (should (= callbacks 2))
            (should (eq 'committed (plist-get result :status)))
            (should (equal bytes (che-test-store-read file))))
        (che-test-store-close store))))))
