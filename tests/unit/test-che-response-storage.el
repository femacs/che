;;; test-che-response-storage.el --- Native response commit boundaries -*- lexical-binding: t -*-
(require 'ert)
(require 'test-helper)
(require 'che-run-intervention)
(require 'che-session-store)
(require 'che-agent)

(defun che-test-response-open (session run-id &rest binding)
  "Open a native fixture through the public ACK contract and return its record."
  (let ((handle (apply #'che-run-intervention-open session run-id binding)))
    (should (che-session-store-handle-p handle))
    (che-test-store-wait (lambda () (che-session-store-handle-done-p handle)))
    (should (che-session-store-handle-committed-p handle))
    (che-run-intervention-current session run-id)))

(ert-deftest che-response-storage-keeps-live-session-unpublished-before-journal-ack ()
  (che-test-with-temp-dir
   (let* ((che-session-auto-save nil)
          (che-session-store--stores (make-hash-table :test #'equal))
          (che-session-writer--owners (make-hash-table :test #'equal))
          (che-session--committed-views (make-hash-table :test #'equal))
          (che-session-committed-revisions (make-hash-table :test #'equal))
          (che-session-writer--worker-file
           (che-test-writer-wrapper
            temp-dir
            '(advice-add
              'write-region :before
              (lambda (_start _end file &rest _args)
                (when (and (stringp file) (string-suffix-p ".jsonl" file))
                  (sleep-for 0.25))))))
          (session (che-session-create "Response boundary" 'gpt-4o))
          (store (che-session-storage session))
          (writer (che-session-store-writer store))
          (continued 0) (ticks 0) observed timer
          (che-session-after-save-functions
           (list (lambda (_saved)
                   (when (che-run-intervention-response-result
                          session "response-boundary")
                     (push continued observed))))))
     (unwind-protect
         (progn
           (let ((baseline (che-session-save-async session)))
             (che-test-store-wait
              (lambda () (che-session-store-handle-done-p baseline)))
             (should (che-session-store-handle-committed-p baseline)))
           (let ((before (che-session-store--copy-detached
                          (che-session-metadata session))))
             (setq timer (run-at-time 0.005 0.005 (lambda () (cl-incf ticks))))
             (che-run-intervention-persist-response-async
              session "run-response-boundary" 1 "response-boundary" nil
              'deepseek-intl "deepseek-flash" '(:content "Complete response")
              (lambda (&rest _args) (cl-incf continued)))
             (che-test-store-wait
              (lambda ()
                (and (eq (che-session-writer-status writer) 'awaiting-commit)
                     (seq-some
                      (lambda (candidate)
                        (eq (che-session-store-candidate-kind candidate)
                            'append-jsonl))
                      (che-session-store-candidates store)))))
             (should (zerop continued))
             (should (= 1 (che-session-store-committed-revision store)))
             (should (equal before (che-session-metadata session)))
             (che-test-store-wait (lambda () (= continued 1)))
             (should (> ticks 10))
             (should (equal observed '(0)))
             (should (= 2 (che-session-store-committed-revision store)))
             (should (equal "Complete response"
                            (plist-get
                             (che-run-intervention-response-result
                              session "response-boundary")
                             :content)))))
       (when timer (cancel-timer timer))
       (che-test-store-close store)))))


(ert-deftest che-response-storage-queued-usage-and-response-preserve-both ()
  "A response extends queued usage instead of comparing to the stale live head."
  (che-test-with-temp-dir
   (che-test-store-isolated
    (let* ((che-session-auto-save nil)
           (session (che-session-create "Queued usage response" 'gpt-4o))
           (store (che-session-storage session))
           (continued 0) observed)
      (unwind-protect
          (progn
            (let ((initial (che-session-save-async session)))
              (che-test-store-wait (lambda () (che-session-store-handle-done-p initial))))
            (let ((usage (che-session-set-metadata-async session 'observed-usage 4674)))
              (should-not (che-session-metadata-get session 'observed-usage))
              (che-run-intervention-persist-response-async
               session "queued-response-run" 1 "queued-response" nil
               'deepseek-intl "deepseek-flash" '(:content "one response")
               (lambda (&rest _) (cl-incf continued)) nil
               (lambda (handle) (push handle observed)))
              (che-test-store-wait (lambda () (= continued 1)))
              (should (che-session-store-handle-published-p usage))
              (should (= 2 (length observed)))
              (should (seq-every-p #'che-session-store-handle-published-p observed))
              (should-not (che-session-store-frozen-p store))
              (should (= 4674 (che-session-metadata-get session 'observed-usage)))
              (should (equal "one response"
                             (plist-get (che-run-intervention-response-result
                                         session "queued-response") :content)))))
        (che-test-store-close store))))))

(ert-deftest che-response-storage-later-live-state-refuses-publication ()
  "A real checkpoint ACK must not overwrite state changed during its write."
  (che-test-with-temp-dir
   (che-test-store-isolated
    (let* ((che-session--committed-views (make-hash-table :test #'equal))
           (che-session-committed-revisions (make-hash-table :test #'equal))
           (che-session-writer--worker-file
            (che-test-writer-wrapper
             temp-dir
             '(advice-add 'write-region :before
                          (lambda (_start _end file &rest _args)
                            (when (and (stringp file)
                                       (string-suffix-p ".jsonl" file))
                              (sleep-for 0.25))))))
           (session (che-session-create "Response CAS" 'gpt-4o))
           (store (che-session-storage session))
           (continued 0) checkpoint)
      (unwind-protect
          (progn
            (let ((baseline (che-session-save-async session)))
              (che-test-store-wait
               (lambda () (che-session-store-handle-done-p baseline))))
            (che-run-intervention-persist-response-async
             session "run-response-cas" 1 "response-cas" nil
             'deepseek-intl "deepseek-flash" '(:content "Response")
             (lambda (&rest _args) (cl-incf continued)))
            (che-test-store-wait
             (lambda ()
               (setq checkpoint
                     (seq-find
                      (lambda (candidate)
                        (eq (che-session-store-candidate-kind candidate)
                            'append-jsonl))
                      (che-session-store-candidates store)))))
            (che-session-metadata-set session 'later-user-input "retained")
            (che-test-store-wait
             (lambda () (che-session-store-handle-done-p
                         (che-session-store-candidate-handle checkpoint))))
            (should (zerop continued))
            (should (equal "retained"
                           (che-session-metadata-get session 'later-user-input)))
            (should-not (che-run-intervention-response-result session "response-cas"))
            (should (che-session-store-frozen-p store))
            (should (string-prefix-p "publication verification failed after commit"
                                     (che-session-store-handle-reason
                                      (che-session-store-candidate-handle checkpoint))))
            (should (= 1 (che-session-committed-revision session)))
            (should (= 2 (che-session-store-committed-revision store))))
        (che-test-store-close store))))))

(ert-deftest che-response-storage-journal-write-failure-keeps-live-state ()
  "A native child write failure publishes no response and runs no continuation."
  (che-test-with-temp-dir
   (che-test-store-isolated
    (let* ((che-session--committed-views (make-hash-table :test #'equal))
           (che-session-committed-revisions (make-hash-table :test #'equal))
           (che-session-writer--worker-file
            (che-test-writer-wrapper
             temp-dir
             '(progn
                (advice-add
                 'write-region :before
                 (lambda (_start _end file &rest _args)
                   (when (and (stringp file) (string-suffix-p ".jsonl" file))
                     (signal 'file-error '("native test write refused"))))))))
           (session (che-session-create "Response write failure" 'gpt-4o))
           (store (che-session-storage session))
           (continued 0) before)
      (unwind-protect
          (progn
            (let ((baseline (che-session-save-async session)))
              (che-test-store-wait
               (lambda () (che-session-store-handle-done-p baseline)))
              (should (che-session-store-handle-committed-p baseline)))
            (setq before (che-session-store--copy-detached
                          (che-session-metadata session)))
            (che-run-intervention-persist-response-async
             session "run-response-write-failure" 1 "response-write-failure" nil
             'deepseek-intl "deepseek-flash" '(:content "Response")
             (lambda (&rest _args) (cl-incf continued)))
            (che-test-store-wait
             (lambda () (zerop (che-session-store-pending store))))
            (should (zerop continued))
            (should (equal before (che-session-metadata session)))
            (should (= 1 (che-session-committed-revision session)))
            (should (= 1 (che-session-store-committed-revision store))))
        (che-test-store-close store))))))


(ert-deftest che-response-storage-intervention-staging-is-pure-before-ack ()
  "Auto-save must not turn detached preparation into a synchronous journal write."
  (che-test-with-temp-dir
   (che-test-store-isolated
    (let* ((che-session--committed-views (make-hash-table :test #'equal))
           (che-session-committed-revisions (make-hash-table :test #'equal))
           (che-session-writer--worker-file
            (che-test-writer-wrapper
             temp-dir
             '(advice-add 'write-region :before
                          (lambda (_start _end file &rest _args)
                            (when (and (stringp file)
                                       (string-suffix-p ".jsonl" file))
                              (sleep-for 0.25))))))
           (session (che-session-create "Intervention staging" 'gpt-4o))
           (record (che-test-response-open session "run-stage-native"))
           (store (che-session-storage session))
           (continued 0) observed)
      (unwind-protect
          (progn
            (let ((baseline (che-session-save-async session)))
              (che-test-store-wait
               (lambda () (che-session-store-handle-done-p baseline)))
              (should (che-session-store-handle-committed-p baseline)))
            (setf (che-run-intervention-revision record) 2
                  (che-run-intervention-runtime-instance-id record) "caller-owned")
            (let* ((before-input (che-run-intervention--clone record))
                   (che-session-auto-save t)
                   (che-session-after-save-functions
                    (list (lambda (_saved)
                            (push (list (che-run-intervention-revision
                                         (che-run-intervention-current
                                          session "run-stage-native"))
                                        continued) observed)))))
              (che-run-intervention--stage-intervention-async
               session record (lambda () (cl-incf continued)))
              (should (equal before-input record))
              (should (= 1 (che-run-intervention-revision
                            (che-run-intervention-current session "run-stage-native"))))
              (should (zerop continued))
              (che-test-store-wait (lambda () (= continued 1)))
              (should (equal '((2 0)) observed))
              (should (vectorp (che-session-metadata-get
                               session che-run-intervention-metadata-key)))
              (should (= 3 (che-session-store-committed-revision store)))
              (should (eq 'running (che-run-intervention-state
                                   (che-run-intervention-current
                                    session "run-stage-native"))))))
        (che-test-store-close store))))))

(ert-deftest che-response-storage-intervention-staging-retains-active-limit ()
  "A detached candidate cannot bypass the nonterminal retention contract."
  (che-test-with-temp-dir
   (che-test-store-isolated
    (let* ((che-session--committed-views (make-hash-table :test #'equal))
           (che-session-committed-revisions (make-hash-table :test #'equal))
           (session (che-session-create "Intervention limit" 'gpt-4o))
           (record (che-test-response-open session "run-stage-limit"))
           (store (che-session-storage session))
           (che-run-intervention-max-records 1)
           (continued 0))
      (unwind-protect
          (progn
            (let ((baseline (che-session-save-async session)))
              (che-test-store-wait
               (lambda () (che-session-store-handle-done-p baseline))))
            (setf (che-run-intervention-run-id record) "another-active-run")
            (let ((che-session-auto-save t))
              (should-error
               (che-run-intervention--stage-intervention-async
                session record (lambda () (cl-incf continued)))
               :type 'che-run-intervention-invalid))
            (should (zerop continued))
            (should (zerop (che-session-store-pending store)))
            (should (= 2 (che-session-store-committed-revision store)))
            (should (= 1 (length (che-run-intervention-list session)))))
        (che-test-store-close store))))))

(ert-deftest che-response-storage-pending-interventions-preserve-predecessor ()
  "Two real queued checkpoints compose from owned candidates before either ACK."
  (che-test-with-temp-dir
   (che-test-store-isolated
    (let* ((che-session--committed-views (make-hash-table :test #'equal))
           (che-session-committed-revisions (make-hash-table :test #'equal))
           (che-session-writer--worker-file
            (che-test-writer-wrapper
             temp-dir
             '(advice-add 'write-region :before
                          (lambda (_start _end file &rest _args)
                            (when (and (stringp file)
                                       (string-suffix-p ".jsonl" file))
                              (sleep-for 0.25))))))
           (session (che-session-create "Owned candidate chain" 'gpt-4o))
           (first (che-test-response-open session "run-chain-a"))
           (second (che-test-response-open session "run-chain-b"))
           (store (che-session-storage session))
           (continued 0))
      (unwind-protect
          (progn
            (let ((baseline (che-session-save-async session)))
              (che-test-store-wait
               (lambda () (che-session-store-handle-done-p baseline)))
              (should (che-session-store-handle-committed-p baseline)))
            (setf (che-run-intervention-revision first) 2
                  (che-run-intervention-goal-id first) "first-goal"
                  (che-run-intervention-revision second) 2
                  (che-run-intervention-goal-id second) "second-goal")
            (che-run-intervention--stage-intervention-async
             session first (lambda () (cl-incf continued)))
            (che-run-intervention--stage-intervention-async
             session second (lambda () (cl-incf continued)))
            (should (zerop continued))
            (should-not (che-run-intervention-goal-id
                         (che-run-intervention-current session "run-chain-a")))
            (should-not (che-run-intervention-goal-id
                         (che-run-intervention-current session "run-chain-b")))
            (che-test-store-wait (lambda () (= continued 2)))
            (should-not (che-session-store-frozen-p store))
            (should (= 5 (che-session-store-committed-revision store)))
            (should (equal "first-goal" (che-run-intervention-goal-id
                                        (che-run-intervention-current
                                         session "run-chain-a"))))
            (should (equal "second-goal" (che-run-intervention-goal-id
                                         (che-run-intervention-current
                                          session "run-chain-b")))))
        (che-test-store-close store))))))

(ert-deftest che-response-storage-control-requests-publish-after-ack ()
  "Pause and resume expose receipts, never early committed state or effects."
  (che-test-with-temp-dir
   (che-test-store-isolated
    (let* ((che-session--committed-views (make-hash-table :test #'equal))
           (che-session-committed-revisions (make-hash-table :test #'equal))
           (che-session-writer--worker-file
            (che-test-writer-wrapper
             temp-dir
             '(advice-add 'write-region :before
                          (lambda (_start _end file &rest _args)
                            (when (and (stringp file)
                                       (string-suffix-p ".jsonl" file))
                              (sleep-for 0.25))))))
           (session (che-session-create "Control receipts" 'gpt-4o))
           (record (che-test-response-open session "run-control"))
           (store (che-session-storage session)) (continued 0) joined)
      (unwind-protect
          (progn
            (let ((baseline (che-session-save-async session)))
              (che-test-store-wait
               (lambda () (che-session-store-handle-done-p baseline))))
            (let ((receipt
                   (che-run-intervention-request
                    session "run-control" 1 'pause "pause-control"
                    :committed-continuation
                    (lambda (committed)
                      (should (eq 'pause-pending (che-run-intervention-state committed)))
                      (cl-incf continued)))))
              (should (che-session-store-handle-p receipt))
              (should
               (che-session-store--chain-continuation
                store (lambda (&rest _notification)
                        (should (= 1 continued))
                        (setq joined t))))
              (should (eq 'running (che-run-intervention-state
                                    (che-run-intervention-current session "run-control"))))
              (should (zerop continued))
              (should-not
               (che-run-intervention-request
                session "run-control" 1 'pause "pause-control"
                :committed-continuation (lambda (_record) (ert-fail "duplicate callback"))))
              (should (= 1 (che-session-store-pending store)))
              (che-test-store-wait
               (lambda () (che-session-store-handle-done-p receipt)))
              (should (che-session-store-handle-committed-p receipt))
              (should joined)
              (should (= 1 continued)))
            (should-not (che-run-intervention-request
                         session "run-control" 1 'pause "pause-control"))
            (should (= 1 continued))
            (setq record (che-run-intervention-current session "run-control"))
            (let ((receipt
                   (che-run-intervention-request
                    session "run-control" (che-run-intervention-revision record)
                    'resume "resume-control"
                    :committed-continuation
                    (lambda (committed)
                      (should (eq 'running (che-run-intervention-state committed)))
                      (cl-incf continued)))))
              (should (= 1 continued))
              (should (eq 'pause-pending (che-run-intervention-state
                                         (che-run-intervention-current session "run-control"))))
              (che-test-store-wait
               (lambda () (che-session-store-handle-done-p receipt)))
              (should (che-session-store-handle-committed-p receipt)))
            (should (= 2 continued))
            (should (= 4 (che-session-store-committed-revision store))))
        (che-test-store-close store))))))

(ert-deftest che-response-storage-control-requests-compose-before-ack ()
  "Public controls prepare against the owned head without publishing it early."
  (che-test-with-temp-dir
   (che-test-store-isolated
    (let* ((che-session--committed-views (make-hash-table :test #'equal))
           (che-session-committed-revisions (make-hash-table :test #'equal))
           (che-session-writer--worker-file
            (che-test-writer-wrapper
             temp-dir
             '(advice-add 'write-region :before
                          (lambda (_start _end file &rest _args)
                            (when (and (stringp file)
                                       (string-suffix-p ".jsonl" file))
                              (sleep-for 0.25))))))
           (session (che-session-create "Queued controls" 'gpt-4o))
           (_record (che-test-response-open session "run-queued-controls"))
           (store (che-session-storage session)) (observed nil))
      (unwind-protect
          (progn
            (let ((baseline (che-session-save-async session)))
              (che-test-store-wait
               (lambda () (che-session-store-handle-done-p baseline)))
              (should (che-session-store-handle-committed-p baseline)))
            (let* ((pause
                    (che-run-intervention-request
                     session "run-queued-controls" 1 'pause "queued-pause"
                     :committed-continuation
                     (lambda (record)
                       (push (che-run-intervention-state record) observed))))
                   (resume
                    (che-run-intervention-request
                     session "run-queued-controls" 2 'resume "queued-resume"
                     :committed-continuation
                     (lambda (record)
                       (push (che-run-intervention-state record) observed)))))
              (should (= 2 (che-session-store-pending store)))
              (should-not observed)
              (should (= 1 (che-run-intervention-revision
                            (che-run-intervention-current session "run-queued-controls"))))
              (should-error
               (che-run-intervention-request
                session "run-queued-controls" 3 'pause "queued-resume")
               :type 'che-run-intervention-operation-conflict)
              (should-error
               (che-run-intervention-request
                session "run-queued-controls" 1 'pause "stale-pause")
               :type 'che-run-intervention-stale-revision)
              (che-test-store-wait
               (lambda () (che-session-store-handle-done-p resume)))
              (should (che-session-store-handle-committed-p pause))
              (should (che-session-store-handle-committed-p resume))
              (should (equal '(running pause-pending) observed))
              (should (= 4 (che-session-store-committed-revision store)))
              (should-not (che-session-store-frozen-p store))))
        (che-test-store-close store))))))

(ert-deftest che-response-storage-control-write-failure-never-continues ()
  "Public control write refusal retains committed state and closes callbacks."
  (che-test-with-temp-dir
   (che-test-store-isolated
    (let* ((che-session--committed-views (make-hash-table :test #'equal))
           (che-session-committed-revisions (make-hash-table :test #'equal))
           (che-session-writer--worker-file
            (che-test-writer-wrapper
             temp-dir
             '(advice-add 'write-region :before
                          (lambda (_start _end file &rest _args)
                            (when (and (stringp file)
                                       (string-suffix-p ".jsonl" file))
                              (error "owned control write refusal"))))))
           (session (che-session-create "Refused control" 'gpt-4o))
           (_record (che-test-response-open session "run-refused-control"))
           (store (che-session-storage session)) (continued 0))
      (unwind-protect
          (progn
            (let ((baseline (che-session-save-async session)))
              (che-test-store-wait
               (lambda () (che-session-store-handle-done-p baseline)))
              (should (che-session-store-handle-committed-p baseline)))
            (let ((handle
                 (che-run-intervention-request
                  session "run-refused-control" 1 'pause "refused-pause"
                  :committed-continuation
                  (lambda (_record) (cl-incf continued)))))
            (should
             (che-session-store--chain-continuation
              store (lambda (&rest _notification) (cl-incf continued))))
            (che-test-store-wait
             (lambda () (che-session-store-handle-done-p handle)))
            (should-not (che-session-store-handle-committed-p handle))
            (should (che-session-store-frozen-p store))
            (should (zerop continued))
            (should (eq 'running (che-run-intervention-state
                                 (che-run-intervention-current session "run-refused-control"))))))
        (che-test-store-close store))))))

(cl-defun che-test-response-agent-boundary-case
    (operation target boundary &optional repause cancel-after-observer)
  "Exercise real Agent OPERATION at BOUNDARY, reaching TARGET before resume."
  (che-test-with-temp-dir
   (che-test-store-isolated
    (let* ((che-session--committed-views (make-hash-table :test #'equal))
           (che-session-committed-revisions (make-hash-table :test #'equal))
           (che-event-observer-functions nil)
           (che-session-writer--worker-file
            (che-test-writer-wrapper
             temp-dir
             '(advice-add 'write-region :before
                          (lambda (_start _end file &rest _args)
                            (when (and (stringp file)
                                       (string-suffix-p ".jsonl" file))
                              (sleep-for 0.25))))))
           (session (che-session-create "Agent control boundary" 'gpt-4o))
           (continued 0) run store pause late-callback resumed-pause
           (before-resume (if (eq target 'hold-pending) 1 0)))
      ;; Offline transport owns a suspended request; the Run and restart context
      ;; are built by production admission rather than fabricated structs.
      (cl-letf (((symbol-function 'che-llm-request-async)
                 (lambda (&rest _args) #'ignore)))
        (setq run (che-agent-start
                   (list :provider 'kimi-code :model "k3-256k"
                         :messages (list (che-agent-test--user-message))))))
      (setf (che-agent-run-state-session run) session)
      (che-test-response-open
       session (che-agent-run-state-run-id run)
       :execution-context (che-agent--execution-context run))
      (setq store (che-session-storage session))
      (unwind-protect
          (progn
            (let ((baseline (che-session-save-async session)))
              (che-test-store-wait
               (lambda () (che-session-store-handle-done-p baseline)))
              (should (che-session-store-handle-committed-p baseline)))
            (che-event-add-observer
             (lambda (event)
               (when (and (eq 'run-intervention-boundary-reached (che-event-type event))
                          (equal (che-session-id session) (che-event-session-id event))
                          (null pause))
                 (setq pause (if (eq operation 'pause)
                                 (che-agent-pause run "observer-pause")
                               (che-agent-hold run "observer-hold"))))))
            (let ((original (symbol-function 'che-run-intervention-reach-boundary)))
              (cl-letf (((symbol-function 'che-run-intervention-reach-boundary)
                         (lambda (&rest args)
                           (setq late-callback (plist-get (nthcdr 6 args) :agent-continuation))
                           (apply original args))))
                (che-agent--reach-intervention-boundary
                 run 'next-request boundary 'dispatch-model
                 (lambda () (cl-incf continued)))))
            (should (zerop continued))
            (che-test-store-wait (lambda () pause))
            (should (che-session-store-handle-p pause))
            (should (zerop continued))
            (when cancel-after-observer
              ;; This covers the runtime cancellation guard while ACK is late;
              ;; public force-stop settlement is a separate unfinished producer.
              (setf (che-agent-run-state-cancelled run) t))
            (che-test-store-wait (lambda () (zerop (che-session-store-pending store))))
            (when cancel-after-observer
              (should (zerop continued))
              (funcall late-callback
                       (che-run-intervention-current session (che-agent-run-state-run-id run)))
              (should (zerop continued))
              (cl-return-from che-test-response-agent-boundary-case nil))
            (should (eq target (che-run-intervention-state
                                (che-run-intervention-current
                                 session (che-agent-run-state-run-id run)))))
            (should (= before-resume continued))
            (when (eq target 'hold-pending)
              (che-agent--reach-intervention-boundary
               run 'next-request 'before-model-request 'dispatch-model
               (lambda () (cl-incf continued)))
              (che-test-store-wait (lambda () (zerop (che-session-store-pending store))))
              (should (eq 'held (che-run-intervention-state
                                (che-run-intervention-current
                                 session (che-agent-run-state-run-id run)))))
              (should (= before-resume continued)))
            (when repause
              (che-event-add-observer
               (lambda (event)
                 (when (and (eq 'run-intervention-transitioned (che-event-type event))
                            (equal (che-session-id session) (che-event-session-id event))
                            (equal "resume" (alist-get 'operation (che-event-payload event)))
                            (null resumed-pause))
                   (setq resumed-pause (che-agent-pause run "resume-observer-pause"))))))
            (let ((resume (che-agent-resume run "observer-resume")))
              (should (che-session-store-handle-p resume))
              (should (= before-resume continued))
              (che-test-store-wait
               (lambda () (che-session-store-handle-done-p resume)))
              (should (che-session-store-handle-committed-p resume)))
            (when repause
              (should (che-session-store-handle-p resumed-pause))
              (should (= before-resume continued))
              (che-test-store-wait (lambda () (zerop (che-session-store-pending store))))
              (should (eq 'paused (che-run-intervention-state
                                  (che-run-intervention-current
                                   session (che-agent-run-state-run-id run)))))
              (should (= before-resume continued))
              (let ((resume (che-agent-resume run "second-observer-resume")))
                (che-test-store-wait
                 (lambda () (che-session-store-handle-done-p resume)))
                (should (che-session-store-handle-committed-p resume))))
            (should (= (1+ before-resume) continued))
            (should-not (che-agent-resume run "observer-resume"))
            ;; A duplicate late notification from the actual boundary callback
            ;; has lost its continuation identity and cannot replay the action.
            (funcall late-callback
                     (che-run-intervention-current session (che-agent-run-state-run-id run)))
            (should (= (1+ before-resume) continued)))
        (che-session-store-close store)
        (setf (che-agent-run-state-session run) nil)
        (che-agent-stop run))))))

(ert-deftest che-response-storage-agent-observer-pause-and-resume ()
  (che-test-response-agent-boundary-case 'pause 'paused 'before-model-request))

(ert-deftest che-response-storage-agent-observer-hold-before-model ()
  (che-test-response-agent-boundary-case 'hold 'held 'before-model-request))

(ert-deftest che-response-storage-agent-observer-hold-allows-earlier-boundary ()
  (che-test-response-agent-boundary-case
   'hold 'hold-pending 'response-parsed-before-effects))

(ert-deftest che-response-storage-agent-resume-observer-pause-blocks-dispatch ()
  (che-test-response-agent-boundary-case 'pause 'paused 'before-model-request t))

(ert-deftest che-response-storage-agent-cancel-before-control-ack-closes-dispatch ()
  (che-test-response-agent-boundary-case
   'pause 'paused 'before-model-request nil t))

(defun che-test-response-session-start-case
    (&optional pause-on-context auto-save-open pause-on-budget)
  "Exercise actual Session admission, optionally pausing its context publication."
  (che-test-with-temp-dir
   (che-test-store-isolated
    (let* ((che-session-auto-save auto-save-open)
           (che-session--committed-views (make-hash-table :test #'equal))
           (che-session-committed-revisions (make-hash-table :test #'equal))
           (che-session-writer--worker-file
            (che-test-writer-wrapper
             temp-dir
             '(advice-add 'write-region :before
                          (lambda (_start _end file &rest _args)
                            (when (and (stringp file)
                                       (string-suffix-p ".jsonl" file))
                              (sleep-for 0.25))))))
           (session (che-session-create "Session-bound admission" 'gpt-4o))
           (calls 0) committed-step committed-budget run store pause
           (che-event-observer-functions nil)
           (che-session-after-save-functions
            (when pause-on-context
              (list
               (lambda (saved)
                 (when (and run (null pause))
                   (let ((record (che-run-intervention-current
                                  saved (che-agent-run-state-run-id run))))
                     (when (and record
                                (= 1 (che-run-intervention-execution-context-get
                                      (che-run-intervention-execution-context record) 'step)))
                       (setq pause (che-agent-pause run "context-observer-pause"))))))))))
      (when pause-on-budget
        (che-event-add-observer
         (lambda (event)
           (when (and run (null pause)
                      (eq 'context-budget-updated (che-event-type event)))
             (setq pause (che-agent-pause run "budget-observer-pause"))))))
      (unwind-protect
          (cl-letf (((symbol-function 'che-session-save-state)
                     (lambda (&rest _args)
                       (message "FORBIDDEN-SAVE-CALLERS %S"
                                (seq-filter #'symbolp
                                            (mapcar #'cadr (backtrace-frames))))
                       (error "synchronous startup save is forbidden")))
                    ((symbol-function 'che-llm-request-async)
                     (lambda (&rest _args)
                       (cl-incf calls)
                       (let* ((view (che-session-committed-view session))
                              (records (alist-get che-run-intervention-metadata-key
                                                  (alist-get 'metadata (plist-get view :state))))
                              (record (che-run-intervention-from-alist (aref records 0))))
                         (setq committed-budget (che-context-budget-current-snapshot session)
                               committed-step
                               (che-run-intervention-execution-context-get
                                (che-run-intervention-execution-context record) 'step)))
                       #'ignore)))
            (setq run (che-agent-start
                       (list :session session :provider 'kimi-code :model "k3-256k"
                             :messages (list (che-agent-test--user-message))))
                  store (che-session-storage session))
            (should (zerop calls))
            (when auto-save-open
              (should-not (che-run-intervention-current
                           session (che-agent-run-state-run-id run)))
              (should-not (che-run-intervention-runtime-run
                           session (che-agent-run-state-run-id run))))
            (when (or pause-on-context pause-on-budget)
              (che-test-store-wait
               (lambda ()
                 (when-let* ((record (che-run-intervention-current
                                     session (che-agent-run-state-run-id run))))
                   (eq 'paused (che-run-intervention-state record)))))
              (should (che-session-store-handle-committed-p pause))
              (should (zerop calls))
              (let ((resume (che-agent-resume run "context-observer-resume")))
                (should (zerop calls))
                (che-test-store-wait
                 (lambda () (che-session-store-handle-done-p resume)))
                (should (che-session-store-handle-committed-p resume))))
            (che-test-store-wait (lambda () (= 1 calls)))
            (should (= (che-agent-run-state-step run) committed-step))
            (should (che-context-budget-snapshot-p committed-budget))
            (should (zerop (che-session-store-pending store))))
        (when store (che-session-store-close store))
        (when run
          (setf (che-agent-run-state-session run) nil)
          (che-agent-stop run)))))))

(ert-deftest che-response-storage-session-agent-dispatch-has-committed-context ()
  (che-test-response-session-start-case))

(ert-deftest che-response-storage-session-context-observer-pause-before-dispatch ()
  (che-test-response-session-start-case t))

(ert-deftest che-response-storage-session-auto-save-open-is-async ()
  (che-test-response-session-start-case nil t))

(ert-deftest che-response-storage-open-ack-event-and-duplicate-contract ()
  "Public open publishes once and rejects pending identity changes before ACK."
  (che-test-with-temp-dir
   (che-test-store-isolated
    (let* ((che-session-auto-save t)
           (che-session--committed-views (make-hash-table :test #'equal))
           (che-session-committed-revisions (make-hash-table :test #'equal))
           (che-event-observer-functions nil)
           (session (che-session-create "Open receipt" 'gpt-4o))
           (continued 0) events store)
      (che-event-add-observer
       (lambda (event)
         (when (eq 'run-intervention-opened (che-event-type event))
           (push (list (che-run-intervention-current session "run-open-receipt")
                       continued) events))))
      (unwind-protect
          (cl-letf (((symbol-function 'che-session-save-state)
                     (lambda (&rest _args) (ert-fail "synchronous open save"))))
            (let ((handle
                   (che-run-intervention-open
                    session "run-open-receipt" :goal-id "open-goal"
                    :committed-continuation (lambda (_record) (cl-incf continued)))))
              (setq store (che-session-storage session))
              (should-not (che-run-intervention-current session "run-open-receipt"))
              (should-not events)
              (should (zerop continued))
              (should-not
               (che-run-intervention-open
                session "run-open-receipt" :goal-id "open-goal"
                :committed-continuation (lambda (_record) (ert-fail "duplicate startup"))))
              (should-error
               (che-run-intervention-open
                session "run-open-receipt" :goal-id "changed-goal")
               :type 'che-run-intervention-operation-conflict)
              (should (= 1 (che-session-store-pending store)))
              (che-test-store-wait
               (lambda () (che-session-store-handle-done-p handle)))
              (should (che-session-store-handle-committed-p handle))
              (should (= 1 continued))
              (should (= 1 (length events)))
              (should (che-run-intervention-p (caar events)))
              (should (zerop (cadar events)))
              (should-not (che-run-intervention-open
                           session "run-open-receipt" :goal-id "open-goal"))
              (should (= 1 (che-session-store-committed-revision store)))
              (should (= 1 continued))))
        (when store (che-test-store-close store)))))))

(ert-deftest che-response-storage-budget-observer-pause-blocks-transport ()
  (che-test-response-session-start-case nil t t))

(ert-deftest che-response-storage-budget-drafts-publish-in-order-after-ack ()
  "Two pending budget measurements advance revisions without early UI events."
  (che-test-with-temp-dir
   (che-test-store-isolated
    (let* ((che-session--committed-views (make-hash-table :test #'equal))
           (che-session-committed-revisions (make-hash-table :test #'equal))
           (che-event-observer-functions nil)
           (session (che-session-create "Budget draft order" 'gpt-4o))
           (state '(:window 4096 :usable 3072 :used 300 :protected 50
                    :protected-cap 1536 :compactable 250))
           (store (che-session-storage session)) events)
      (che-event-add-observer
       (lambda (event)
         (when (eq 'context-budget-updated (che-event-type event))
           (push (che-context-budget-snapshot-revision
                  (che-context-budget-current-snapshot session)) events))))
      (unwind-protect
          (let ((first (che-context-budget-record-snapshot
                        session state 'kimi-code "k3-256k"))
                (second (che-context-budget-record-snapshot
                         session (plist-put (copy-sequence state) :used 400)
                         'kimi-code "k3-256k")))
            (should (= 1 (che-context-budget-snapshot-revision first)))
            (should (= 2 (che-context-budget-snapshot-revision second)))
            (should-not (che-context-budget-current-snapshot session))
            (should-not events)
            (should (= 2 (che-session-store-pending store)))
            (che-test-store-wait (lambda () (zerop (che-session-store-pending store))))
            (should (equal '(2 1) events))
            (should (= 400 (che-context-budget-snapshot-used
                            (che-context-budget-current-snapshot session))))
            (should-not (che-session-store-frozen-p store)))
        (che-test-store-close store))))))

(ert-deftest che-response-storage-terminal-transitions-wait-for-ack ()
  "Close/stop publish terminal authority once, including a queued stop request."
  (dolist (outcome '(completed cancelled error stopped))
    (che-test-with-temp-dir
     (che-test-store-isolated
      (let* ((che-session--committed-views (make-hash-table :test #'equal))
             (che-session-committed-revisions (make-hash-table :test #'equal))
             (che-event-observer-functions nil)
             (che-session-writer--worker-file
              (che-test-writer-wrapper
               temp-dir
               '(advice-add 'write-region :before
                            (lambda (_start _end file &rest _args)
                              (when (and (stringp file)
                                         (string-suffix-p ".jsonl" file))
                                (sleep-for 0.25))))))
             (session (che-session-create "Terminal receipts" 'gpt-4o))
             (run-id (format "run-terminal-%s" outcome))
             (_record (che-test-response-open session run-id))
             (store (che-session-storage session))
             (continued 0) events stop)
        (che-event-add-observer
         (lambda (event)
           (when (memq (che-event-type event)
                       '(run-intervention-closed run-intervention-stopped))
             (push continued events))))
        (unwind-protect
            (let* ((callback (lambda (record)
                               (should (eq outcome (che-run-intervention-terminal-outcome record)))
                               (cl-incf continued)))
                   (handle
                    (if (eq outcome 'stopped)
                        (progn
                          (setq stop (che-run-intervention-request
                                      session run-id 1 'stop "terminal-stop"))
                          (che-run-intervention-complete-stop
                           session run-id 2 "terminal-receipt" nil
                           :committed-continuation callback))
                      (che-run-intervention-close
                       session run-id 1 "terminal-receipt" outcome
                       :committed-continuation callback))))
              (should (che-session-store-handle-p handle))
              (should (eq 'running (che-run-intervention-state
                                   (che-run-intervention-current session run-id))))
              (should (zerop continued))
              (should-not events)
              (should-not
               (if (eq outcome 'stopped)
                   (che-run-intervention-complete-stop
                    session run-id 2 "terminal-receipt" nil
                    :committed-continuation (lambda (_record) (ert-fail "duplicate stop")))
                 (che-run-intervention-close
                  session run-id 1 "terminal-receipt" outcome
                  :committed-continuation (lambda (_record) (ert-fail "duplicate close")))))
              (che-test-store-wait
               (lambda () (che-session-store-handle-done-p handle)))
              (should (che-session-store-handle-committed-p handle))
              (when stop (should (che-session-store-handle-committed-p stop)))
              (should (= 1 continued))
              (should (equal '(0) events))
              (should (memq (che-run-intervention-state
                             (che-run-intervention-current session run-id)) '(closed stopped)))
              (should-not
               (if (eq outcome 'stopped)
                   (che-run-intervention-complete-stop session run-id 2 "terminal-receipt")
                 (che-run-intervention-close session run-id 1 "terminal-receipt" outcome)))
              (should (= 1 continued))
              (should (equal '(0) events))
              (should-error
               (if (eq outcome 'stopped)
                   (che-run-intervention-complete-stop
                    session run-id 2 "terminal-receipt" 'effect-reconciliation-required)
                 (che-run-intervention-close
                  session run-id 1 "terminal-receipt"
                  (if (eq outcome 'error) 'completed 'error)))
               :type 'che-run-intervention-operation-conflict))
          (che-test-store-close store)))))))

(ert-deftest che-response-storage-terminal-write-failure-keeps-effects-closed ()
  "A failed terminal append publishes neither a terminal event nor callback."
  (che-test-with-temp-dir
   (che-test-store-isolated
    (let* ((che-session--committed-views (make-hash-table :test #'equal))
           (che-session-committed-revisions (make-hash-table :test #'equal))
           (che-event-observer-functions nil)
           (che-session-writer--worker-file
            (che-test-writer-wrapper
             temp-dir
             '(advice-add 'write-region :before
                          (lambda (_start _end file &rest _args)
                            (when (and (stringp file)
                                       (string-suffix-p ".jsonl" file))
                              (error "owned terminal write refusal"))))))
           (session (che-session-create "Failed terminal write" 'gpt-4o))
           (_marker (che-session-metadata-set session 'activeTaskId "terminal-owner"))
           (_record (che-test-response-open session "run-terminal-refusal"
                                            :task-id "terminal-owner"))
           (store (che-session-storage session))
           (continued 0) events)
      (che-event-add-observer
       (lambda (event)
         (when (eq 'run-intervention-closed (che-event-type event))
           (push event events))))
      (unwind-protect
          (let ((handle
                 (che-run-intervention-close
                  session "run-terminal-refusal" 1 "failed-terminal" 'completed
                  :committed-continuation (lambda (_record) (cl-incf continued)))))
            (che-test-store-wait
             (lambda () (che-session-store-handle-done-p handle)))
            (should-not (che-session-store-handle-committed-p handle))
            (should (che-session-store-frozen-p store))
            (should (zerop continued))
            (should-not events)
            (should (equal "terminal-owner"
                           (che-session-metadata-get session 'activeTaskId)))
            (should (eq 'running (che-run-intervention-state
                                 (che-run-intervention-current session "run-terminal-refusal")))))
        (che-test-store-close store))))))

(ert-deftest che-response-storage-agent-finish-does-not-report-before-terminal-ack ()
  "Actual Session-bound runtime finish must wait before publishing agent-end."
  (che-test-with-temp-dir
   (che-test-store-isolated
    (let* ((che-session--committed-views (make-hash-table :test #'equal))
           (che-session-committed-revisions (make-hash-table :test #'equal))
           (che-session-writer--worker-file
            (che-test-writer-wrapper
             temp-dir
             '(advice-add 'write-region :before
                          (lambda (_start _end file &rest _args)
                            (when (and (stringp file)
                                       (string-suffix-p ".jsonl" file))
                              (sleep-for 0.25))))))
           (session (che-session-create "Runtime terminal authority" 'gpt-4o))
           (calls 0) run store ended)
      (unwind-protect
          (cl-letf (((symbol-function 'che-llm-request-async)
                     (lambda (&rest _args) (cl-incf calls) #'ignore)))
            (setq run (che-agent-start
                       (list :session session :provider 'kimi-code :model "k3-256k"
                             :messages (list (che-agent-test--user-message))
                             :on-event (lambda (event)
                                         (when (eq 'agent-end (plist-get event :type))
                                           (push event ended)))))
                  store (che-session-storage session))
            (che-test-store-wait (lambda () (= 1 calls)))
            ;; Direct runtime finish exercises its production settlement entry;
            ;; provider response parsing/tool/Task closure remain separate gates.
            (che-agent--finish run 'completed "native closure contract")
            (should-not (che-agent-run-state-done run))
            (should (che-agent-active-p run))
            (should (che-agent-ending-p run))
            (let ((pending (che-session-store-pending store)))
              (che-agent--finish run 'error "reentrant finish")
              (che-agent--handle-result run nil)
              (should (= pending (che-session-store-pending store)))
              (should (= 1 calls)))
            (should-not ended)
            (should (eq 'running (che-run-intervention-state
                                 (che-run-intervention-current
                                  session (che-agent-run-state-run-id run)))))
            (che-test-store-wait (lambda () (che-agent-run-state-done run)))
            (should (= 1 (length ended)))
            (should (eq 'closed (che-run-intervention-state
                                (che-run-intervention-current
                                 session (che-agent-run-state-run-id run)))))
            (che-agent--finish run 'completed "duplicate closure")
            (should (= 1 (length ended))))
        (when store (che-test-store-close store))
        (when run
          (che-run-intervention-unregister-runtime session (che-agent-run-state-run-id run) run)
          (setf (che-agent-run-state-session run) nil)
          (che-agent-stop run)))))))

(ert-deftest che-response-storage-agent-finish-reports-failed-or-unknown-storage ()
  "Native write failure or lost ACK reports unknown storage without replay."
  (dolist (mode '(write-failure lost-ack cleanup-failure))
    (che-test-with-temp-dir
     (che-test-store-isolated
      (let* ((che-session--committed-views (make-hash-table :test #'equal))
             (che-session-committed-revisions (make-hash-table :test #'equal))
             (marker (expand-file-name "terminal-refusal" temp-dir))
             (che-session-writer--worker-file
              (che-test-writer-wrapper
               temp-dir
               `(advice-add 'write-region :before
                            (lambda (_start _end file &rest _args)
                              (when (and (stringp file)
                                         (string-suffix-p ".jsonl" file)
                                         (file-exists-p ,marker))
                                ,(if (eq mode 'write-failure)
                                     '(error "owned runtime terminal refusal")
                                   '(sleep-for 0.5)))))))
             (session (che-session-create "Runtime terminal failure" 'gpt-4o))
             (calls 0) run store ended)
        (unwind-protect
            (cl-letf (((symbol-function 'che-llm-request-async)
                       (lambda (&rest _args) (cl-incf calls) #'ignore))
                      ((symbol-function 'che-context-compact-session-with-llm)
                       (lambda (&rest _) (ert-fail "Failed settlement dispatched compaction")))
                      ((symbol-function 'che-agent--clear-overflow-recovery)
                       (lambda (_run)
                         (when (eq mode 'cleanup-failure)
                           (error "owned runtime cleanup refusal")))))
              (setq run (che-agent-start
                         (list :session session :provider 'kimi-code :model "k3-256k"
                               :messages (list (che-agent-test--user-message))
                               :on-event (lambda (event)
                                           (when (eq 'agent-end (plist-get event :type))
                                             (push event ended)))))
                    store (che-session-storage session))
              (che-test-store-wait (lambda () (= 1 calls)))
              (write-region "refuse terminal" nil marker nil 'silent)
              (che-agent--finish run 'completed "must not report success")
              (should-not (che-agent-run-state-done run))
              (should (che-agent-active-p run))
            (should (che-agent-ending-p run))
              (when (eq mode 'lost-ack)
                ;; Only the native fixture's worker is terminated. Its pending
                ;; operation has no commit ACK and cannot be inferred successful.
                (che-test-store-wait
                 (lambda () (che-session-writer-active (che-session-store-writer store))))
                (delete-process (che-session-writer-process (che-session-store-writer store))))
              (che-test-store-wait (lambda () (che-agent-run-state-done run)))
              (should (= 1 (length ended)))
              (should (eq 'error (plist-get (car ended) :status)))
              (if (eq mode 'cleanup-failure)
                  (progn
                    (should (eq 'runtime-settlement-failed
                                (plist-get (plist-get (car ended) :reason) :kind)))
                    (should (eq 'closed (che-run-intervention-state
                                        (che-run-intervention-current session (che-agent-run-state-run-id run))))))
                (should (eq 'indeterminate (plist-get (plist-get (car ended) :reason) :storage-status)))
                (should (stringp (plist-get (plist-get (car ended) :reason) :storage-operation-id)))
                (should (eq 'running (che-run-intervention-state
                                     (che-run-intervention-current session (che-agent-run-state-run-id run)))))
                (should (che-session-store-frozen-p store)))
              (che-agent--handle-result run nil)
              (che-agent--finish run 'completed "late completion")
              (should (= 1 calls))
              (should (= 1 (length ended))))
          (when store (che-test-store-close store))
          (when run
            (che-run-intervention-unregister-runtime session (che-agent-run-state-run-id run) run)
            (setf (che-agent-run-state-session run) nil)
            (che-agent-stop run))))))))

(ert-deftest che-response-storage-agent-finish-before-open-ack-never-dispatches ()
  "A terminal candidate can follow pending open without admitting transport."
  (che-test-with-temp-dir
   (che-test-store-isolated
    (let* ((che-session--committed-views (make-hash-table :test #'equal))
           (che-session-committed-revisions (make-hash-table :test #'equal))
           (che-session-writer--worker-file
            (che-test-writer-wrapper
             temp-dir
             '(advice-add 'write-region :before
                          (lambda (&rest _args) (sleep-for 0.1)))))
           (session (che-session-create "Early terminal fence" 'gpt-4o))
           (calls 0) run store ended)
      (unwind-protect
          (cl-letf (((symbol-function 'che-llm-request-async)
                     (lambda (&rest _args) (cl-incf calls) #'ignore)))
            (setq run (che-agent-start
                       (list :session session :provider 'kimi-code :model "k3-256k"
                             :messages (list (che-agent-test--user-message))
                             :on-event (lambda (event)
                                         (when (eq 'agent-end (plist-get event :type))
                                           (push event ended)))))
                  store (che-session-storage session))
            (che-agent--finish run 'cancelled "before initial ACK")
            (should-not (che-agent-run-state-done run))
            (should-not ended)
            (che-test-store-wait (lambda () (che-agent-run-state-done run)))
            (should (zerop calls))
            (should (= 1 (length ended)))
            (should (eq 'cancelled (plist-get (car ended) :status)))
            (should (eq 'closed (che-run-intervention-state
                                (che-run-intervention-current session (che-agent-run-state-run-id run))))))
        (when store (che-test-store-close store))
        (when run
          (che-run-intervention-unregister-runtime session (che-agent-run-state-run-id run) run)
          (setf (che-agent-run-state-session run) nil)
          (che-agent-stop run)))))))

(ert-deftest che-response-storage-force-stop-fences-before-open-or-control-ack ()
  "Actual force-stop cancels once, keeps effects closed and waits for ACK."
  (dolist (mode '(before-open model-active unresolved frozen))
    (che-test-with-temp-dir
     (che-test-store-isolated
      (let* ((che-session--committed-views (make-hash-table :test #'equal))
             (che-session-committed-revisions (make-hash-table :test #'equal))
             (che-session-writer--worker-file
              (che-test-writer-wrapper
               temp-dir '(advice-add 'write-region :before
                                    (lambda (&rest _args) (sleep-for 0.1)))))
             (session (che-session-create "Force-stop settlement" 'gpt-4o))
             (calls 0) (cancels 0) run store ended)
        (unwind-protect
            (cl-letf (((symbol-function 'che-llm-request-async)
                       (lambda (&rest _args)
                         (cl-incf calls)
                         (lambda ()
                           (cl-incf cancels)
                           (che-agent--handle-result run nil)
                           '(:status cancelled))))
                      ((symbol-function 'che-session-save-state)
                       (lambda (&rest _args) (ert-fail "Force-stop used synchronous save"))))
              (setq run (che-agent-start
                         (list :session session :provider 'kimi-code :model "k3-256k"
                               :messages (list (che-agent-test--user-message))
                               :on-event (lambda (event)
                                           (when (eq 'agent-end (plist-get event :type))
                                             (push event ended)))))
                    store (che-session-storage session))
              (unless (eq mode 'before-open)
                (che-test-store-wait (lambda () (= 1 calls))))
              (when (eq mode 'unresolved)
                (setf (che-agent-run-state-cancel-functions run)
                      (list (lambda (_run) '(:uncancelled-call-ids ("unresolved-tool"))))))
              (when (eq mode 'frozen)
                (che-session-store--freeze store "owned admission refusal"))
              (should (che-agent-stop run 'native-force-stop "native-stop-operation"))
              (should (che-agent-run-state-cancelled run))
              (should (che-agent-ending-p run))
              (unless (eq mode 'frozen)
                (should-not (che-agent-run-state-done run))
                (should-not ended))
              (should-not (che-agent-stop run 'duplicate-stop))
              (che-agent--handle-result run nil)
              (che-test-store-wait (lambda () (che-agent-run-state-done run)))
              (should (= 1 (length ended)))
              (should (= (if (eq mode 'before-open) 0 1) calls))
              (should (= (if (eq mode 'before-open) 0 1) cancels))
              (if (eq mode 'frozen)
                  (progn
                    (should (eq 'error (plist-get (car ended) :status)))
                    (should (eq 'refused (plist-get (plist-get (car ended) :reason) :storage-status))))
                (should (eq 'stopped (plist-get (car ended) :status)))
                (let ((record (che-run-intervention-current session (che-agent-run-state-run-id run))))
                  (should (eq 'stopped (che-run-intervention-state record)))
                  (should (eq (and (eq mode 'unresolved) 'effect-reconciliation-required)
                              (che-run-intervention-restart-classification record))))))
          (when store (che-test-store-close store))
          (when run
            (che-run-intervention-unregister-runtime session (che-agent-run-state-run-id run) run)
            (setf (che-agent-run-state-session run) nil)
            (che-agent-stop run))))))))

(ert-deftest che-response-storage-tool-cancellation-publishes-only-after-ack ()
  "A valid prepared batch cancels eligible calls once, preserving unresolved calls."
  (che-test-with-temp-dir
   (che-test-store-isolated
    (let* ((che-session--committed-views (make-hash-table :test #'equal))
           (che-session-committed-revisions (make-hash-table :test #'equal))
           (che-event-observer-functions nil)
           (che-session-writer--worker-file
            (che-test-writer-wrapper temp-dir
                                    '(advice-add 'write-region :before
                                                 (lambda (&rest _args) (sleep-for 0.15)))))
           (session (che-session-create "Native tool cancellation" 'gpt-4o))
           (record (che-test-response-open session "run-cancel-native"))
           (store (che-session-storage session))
           (now (float-time))
           (calls
            (cl-loop for id in '("planned" "running" "unresolved")
                     for index from 0
                     collect `((index . ,index) (callId . ,id) (name . "files_read")
                               (argumentsDigest . ,(secure-hash 'sha256 "{}"))
                               (idempotency . "read-only")
                               (status . ,(if (= index 0) "planned" "running"))
                               (executionId . nil) (result . nil) (contentParts . [])
                               (restartDisposition . nil)
                               (startedAt . ,(and (> index 0) now)) (completedAt . nil))))
           (batch (che-run-intervention--tool-batch-with-digest
                   `((batchId . "batch-native-cancel") (runId . "run-cancel-native")
                     (sessionId . ,(che-session-id session)) (responseRef . "fixture-response")
                     (step . 1) (state . "active") (calls . ,(vconcat calls))
                     (createdAt . ,now) (updatedAt . ,now))))
           (continued 0) changed events)
      (unwind-protect
          (progn
            ;; This is a validated durable fixture admitted by the native store;
            ;; it does not claim provider planning/execution integration coverage.
            (setq record (che-run-intervention--clone record))
            (setf (che-run-intervention-revision record) 2
                  (che-run-intervention-response-ref record) "fixture-response"
                  (che-run-intervention-tool-batch-id record) "batch-native-cancel"
                  (che-run-intervention-tool-batch record) batch)
            (let ((fixture (che-run-intervention--stage-intervention-async session record #'ignore)))
              (che-test-store-wait (lambda () (che-session-store-handle-done-p fixture)))
              (should (che-session-store-handle-committed-p fixture)))
            (che-event-add-observer
             (lambda (event)
               (when (eq 'run-tool-call-transitioned (che-event-type event))
                 (push event events))))
            (let ((handle (che-run-intervention-cancel-open-tool-calls
                           session "run-cancel-native" "native stop" '("unresolved")
                           :committed-continuation
                           (lambda (_record ids) (cl-incf continued) (setq changed ids)))))
              (should (che-session-store-handle-p handle))
              (should (zerop continued))
              (should-not events)
              (should-not (che-run-intervention-cancel-open-tool-calls
                           session "run-cancel-native" "native stop" '("unresolved")))
              (should (equal '("planned" "running" "running")
                             (mapcar (lambda (call) (alist-get 'status call))
                                     (append (alist-get 'calls (che-run-intervention-current-tool-batch session "run-cancel-native")) nil))))
              (che-test-store-wait (lambda () (che-session-store-handle-done-p handle)))
              (should (che-session-store-handle-committed-p handle))
              (should (= 1 continued))
              (should (= 2 (length changed)))
              (should (= 2 (length events)))
              (should (equal '("cancelled" "cancelled" "running")
                             (mapcar (lambda (call) (alist-get 'status call))
                                     (append (alist-get 'calls (che-run-intervention-current-tool-batch session "run-cancel-native")) nil))))))
        (che-test-store-close store))))))

(ert-deftest che-response-storage-actual-tool-dispatch-and-result-wait-for-ack ()
  "Production dispatcher gates native tool execution and result wave advancement."
  (dolist (mode '(normal pause write-failure result-write-failure publication publication-conflict publication-cancel))
   (che-test-with-temp-dir
    (che-test-store-isolated
    (let* ((che-event-observer-functions nil)
           (che-agent-event-functions nil)
           (che-session--committed-views (make-hash-table :test #'equal))
           (che-session-committed-revisions (make-hash-table :test #'equal))
           (che-tool-forge--registry (make-hash-table :test #'eq))
           (che-approval-mode 'dangerous)
           (marker (expand-file-name "tool-write-refusal" temp-dir))
           (che-session-writer--worker-file
            (che-test-writer-wrapper temp-dir
                                    `(advice-add 'write-region :before
                                                 (lambda (&rest _args)
                                                   (when (file-exists-p ,marker)
                                                     (error "owned tool write refusal"))
                                                   (sleep-for 0.15)))))
           (session (che-session-create "Tool dispatcher ACK" 'gpt-4o))
           (calls '((:id "native-one" :name "owned-echo" :arguments (("input" . "one")))
                    (:id "native-two" :name "owned-echo" :arguments (("input" . "two")))))
           (requests 0) receivers observed result run store response-ready)
      (che-test-register-tool
       (make-che-forged-tool
        :id 'owned-echo :name "Owned Echo" :language 'elisp
        :parameters '((:name "input" :type "string" :required t))
        :effects '(read) :is-active t
        :async-function
        (lambda (argv success _error)
          (push (list (car argv) success) receivers)
          (push (mapcar (lambda (call) (alist-get 'status call))
                        (append (alist-get 'calls (che-run-intervention-current-tool-batch
                                                  session (che-agent-run-state-run-id run))) nil)) observed)
          #'ignore)))
      (unwind-protect
          (cl-letf (((symbol-function 'che-llm-request-async)
                     (lambda (&rest _args) (cl-incf requests) #'ignore))
                    ((symbol-function 'che-session-save-state)
                     (lambda (&rest _args) (ert-fail "Dispatcher used synchronous Session save"))))
            (setq run (che-agent-start
                       (list :session session :provider 'kimi-code :model "k3-256k"
                             :messages (list (che-agent-test--user-message))))
                  store (che-session-storage session))
            (che-test-store-wait (lambda () (= 1 requests)))
            (che-run-intervention-persist-response-async
             session (che-agent-run-state-run-id run) 1 "native-tool-response" nil
             'kimi-code "k3-256k" (list :content "" :tool-calls calls)
             (lambda (_descriptor) (setq response-ready t)))
            (che-test-store-wait (lambda () response-ready))
            (setf (che-agent-run-state-pending-response-ref run) "native-tool-response")
            (when (eq mode 'pause)
              (che-event-add-observer
               (lambda (event)
                 (when (eq 'run-tool-batch-planned (che-event-type event))
                   (che-agent-pause run "native-planned-pause")))))
            (when (eq mode 'write-failure)
              (write-region "refuse" nil marker nil 'silent))
            (che-agent--execute-calls-async run calls #'ignore (lambda (value) (setq result value)))
            (should-not receivers)
            (should-not result)
            (if (eq mode 'write-failure)
                (progn
                  (che-test-store-wait (lambda () (che-agent-run-state-done run)))
                  (should (eq 'error (che-agent-run-state-status run)))
                  (should (stringp (plist-get
                                    (plist-get (che-agent-run-state-reason run) :requested-reason)
                                    :storage-operation-id)))
                  (should-not receivers)
                  (should-not result))
              (when (eq mode 'pause)
                (che-test-store-wait
                 (lambda () (eq 'paused (che-run-intervention-state
                                        (che-run-intervention-current session (che-agent-run-state-run-id run))))))
                (should-not receivers)
                (should-not result)
                (che-agent-resume run "native-planned-resume"))
            (che-test-store-wait (lambda () (= 2 (length receivers))))
            (should (equal '(("running" "running") ("running" "running")) observed))
            (when (eq mode 'result-write-failure)
              (write-region "refuse result" nil marker nil 'silent))
            (if (memq mode '(publication publication-conflict publication-cancel))
                (progn
                  (funcall (cadar receivers) (concat "echo:" (caar receivers)))
                  (che-test-store-wait (lambda () (che-session-store-publication store)))
                  (let* ((second (cadr receivers))
                         (text (concat "echo:" (car second))))
                    (funcall (cadr second) text)
                    ;; The deferred result owns its bytes, not the producer's string.
                    (aset text 0 ?X))
                  (should-not (che-agent-run-state-done run))
                  (should-not (che-agent-ending-p run))
                  (when (eq mode 'publication-conflict)
                    (che-session-metadata-set session 'later-input "retained"))
                  (when (eq mode 'publication-cancel)
                    (che-agent-stop run "cancel deferred tool result")))
              (dolist (receiver receivers)
                (funcall (cadr receiver) (concat "echo:" (car receiver)))))
            (should-not result)
            (should (or (> (che-session-store-pending store) 0)
                        (che-session-store-publication store)))
            (if (memq mode '(result-write-failure publication-conflict publication-cancel))
                (progn
                  (che-test-store-wait (lambda () (che-agent-run-state-done run)))
                  (should (memq (che-agent-run-state-status run) '(error stopped)))
                  (if (eq mode 'publication-cancel)
                      (should (che-agent-run-state-cancelled run))
                    (should (stringp (plist-get
                                      (plist-get (che-agent-run-state-reason run) :requested-reason)
                                      :storage-operation-id))))
                  (should-not result))
            (che-test-store-wait (lambda () result))
            (should (= 2 (length (plist-get result :results))))
            (when (eq mode 'publication)
              (should (seq-every-p (lambda (text) (string-match-p "echo:" text))
                                  (plist-get result :results))))
            (should (equal '("succeeded" "succeeded")
                           (mapcar (lambda (call) (alist-get 'status call))
                                   (append (alist-get 'calls (che-run-intervention-current-tool-batch
                                                             session (che-agent-run-state-run-id run))) nil)))))
)
            (should (= 1 requests)))
        (when run (che-agent-stop run 'native-fixture-end))
        (when run (che-test-store-wait (lambda () (che-agent-run-state-done run))))
        (when store (che-test-store-close store))))))))

(ert-deftest che-response-storage-continuation-exception-closes-successor-effects ()
  "A known commit with a failed continuation cannot authorize queued effects."
  (che-test-with-temp-dir
   (che-test-store-isolated
    (let* ((che-session--committed-views (make-hash-table :test #'equal))
           (che-session-committed-revisions (make-hash-table :test #'equal))
           (che-session-writer--worker-file
            (che-test-writer-wrapper temp-dir '(advice-add 'write-region :before
                                                         (lambda (&rest _args) (sleep-for 0.1)))))
           (session (che-session-create "Failed continuation" 'gpt-4o))
           (store (che-session-storage session))
           (continued 0))
      (unwind-protect
          (let* ((first (che-session-set-metadata-async
                         session 'committed-before-failure "retained"
                         (lambda (&rest _args) (error "owned continuation exception"))))
                 (second (che-session-set-metadata-async
                          session 'unpublished-successor "withheld"
                          (lambda (&rest _args) (cl-incf continued)))))
            (che-test-store-wait (lambda () (che-session-store-handle-done-p second)))
            (should (che-session-store-handle-committed-p first))
            (should (equal "continuation failed after commit" (che-session-store-handle-reason first)))
            (should-not (che-session-store-handle-committed-p second))
            (should (zerop continued))
            (should (che-session-store-frozen-p store))
            (should (equal "retained" (che-session-metadata-get session 'committed-before-failure)))
            (should-not (che-session-metadata-get session 'unpublished-successor)))
        (che-test-store-close store))))))

(ert-deftest che-response-storage-admission-failure-settles-runtime-without-transport ()
  "Native open/context/budget write failure reports one runtime error, never hangs."
  (dolist (phase '(open context budget))
    (che-test-with-temp-dir
     (che-test-store-isolated
      (let* ((che-session--committed-views (make-hash-table :test #'equal))
             (che-session-committed-revisions (make-hash-table :test #'equal))
             (marker (expand-file-name "admission-refusal" temp-dir))
             (che-session-writer--worker-file
              (che-test-writer-wrapper temp-dir
                                      `(advice-add 'write-region :before
                                                   (lambda (&rest _args)
                                                     (when (file-exists-p ,marker)
                                                       (error "owned admission write refusal"))))))
             (session (che-session-create "Admission write failure" 'gpt-4o))
             (context-function (symbol-function 'che-run-intervention-set-execution-context))
             (budget-function (symbol-function 'che-context-budget--store-snapshot))
             (requests 0) run store ended)
        (unwind-protect
            (cl-letf (((symbol-function 'che-llm-request-async)
                       (lambda (&rest _args) (cl-incf requests) #'ignore))
                      ((symbol-function 'che-run-intervention-set-execution-context)
                       (lambda (&rest args)
                         (when (eq phase 'context)
                           (write-region "refuse" nil marker nil 'silent))
                         (apply context-function args)))
                      ((symbol-function 'che-context-budget--store-snapshot)
                       (lambda (&rest args)
                         (when (eq phase 'budget)
                           (write-region "refuse" nil marker nil 'silent))
                         (apply budget-function args))))
              (when (eq phase 'open) (write-region "refuse" nil marker nil 'silent))
              (setq run (che-agent-start
                         (list :session session :provider 'kimi-code :model "k3-256k"
                               :messages (list (che-agent-test--user-message))
                               :on-event (lambda (event)
                                           (when (eq 'agent-end (plist-get event :type))
                                             (push event ended)))))
                    store (che-session-storage session))
              (with-timeout (5 (ert-fail "Admission storage did not settle runtime"))
                (che-test-store-wait (lambda () (che-agent-run-state-done run))))
              (should (zerop requests))
              (should (= 1 (length ended)))
              (should (eq 'error (plist-get (car ended) :status)))
              (message "Admission fixture phase=%S reason=%S" phase
                       (plist-get (car ended) :reason))
              (should (che-session-store-frozen-p store))
              (should (stringp (plist-get
                                (plist-get (plist-get (car ended) :reason) :requested-reason)
                                :storage-operation-id)))
              (che-agent--handle-result run nil)
              (should (zerop requests))
              (should (= 1 (length ended))))
          (when run (che-agent-stop run 'native-fixture-end))
          (when run (che-test-store-wait (lambda () (che-agent-run-state-done run))))
          (when store (che-test-store-close store))))))))

(ert-deftest che-response-storage-control-failure-settles-runtime-without-replay ()
  "Failed pause/hold/resume and observer re-boundary settle without dispatch."
  (dolist (operation '(pause hold resume re-boundary))
    (che-test-with-temp-dir
     (che-test-store-isolated
      (let* ((che-event-observer-functions nil)
             (che-agent-event-functions nil)
             (che-session--committed-views (make-hash-table :test #'equal))
             (che-session-committed-revisions (make-hash-table :test #'equal))
             (marker (expand-file-name "control-refusal" temp-dir))
             (che-session-writer--worker-file
              (che-test-writer-wrapper temp-dir
                                      `(advice-add 'write-region :before
                                                   (lambda (&rest _args)
                                                     (when (file-exists-p ,marker)
                                                       (error "owned control write refusal"))))))
             (session (che-session-create "Control write failure" 'gpt-4o))
             (requests 0) run store ended handle)
        (unwind-protect
            (cl-letf (((symbol-function 'che-llm-request-async)
                       (lambda (&rest _args) (cl-incf requests) #'ignore)))
              (setq run (che-agent-start
                         (list :session session :provider 'kimi-code :model "k3-256k"
                               :messages (list (che-agent-test--user-message))
                               :on-event (lambda (event)
                                           (when (eq 'agent-end (plist-get event :type))
                                             (push event ended)))))
                    store (che-session-storage session))
              (che-test-store-wait (lambda () (= requests 1)))
              (when (memq operation '(resume re-boundary))
                (setq handle (che-agent-pause run "prepare-control-failure"))
                (che-test-store-wait (lambda () (che-session-store-handle-done-p handle)))
                (should (che-session-store-handle-committed-p handle))
                (when (eq operation 'resume)
                  (che-agent--reach-intervention-boundary
                   run 'preparing 'before-model-request 'dispatch-model #'ignore)
                  (che-test-store-wait
                   (lambda () (eq 'paused (che-run-intervention-state
                                          (che-run-intervention-current
                                           session (che-agent-run-state-run-id run))))))))
              (write-region "refuse" nil marker nil 'silent)
              (if (eq operation 're-boundary)
                  (let ((continuation (lambda () (ert-fail "Failed boundary continued"))))
                    (setf (che-agent-run-state-intervention-continuation run) continuation
                          (che-agent-run-state-intervention-boundary-id run) "owned-re-boundary")
                    (che-agent--settle-intervention-boundary
                     run 'preparing 'before-model-request 'dispatch-model
                     continuation "owned-re-boundary"))
                (setq handle (che-agent--request-intervention
                              run operation "owned-failed-control")))
              (with-timeout (5 (ert-fail (format "Control %s did not settle" operation)))
                (che-test-store-wait (lambda () (che-agent-run-state-done run))))
              (should (= 1 requests))
              (should (= 1 (length ended)))
              (should (eq 'error (plist-get (car ended) :status)))
              (should (che-session-store-frozen-p store))
              (should (stringp (plist-get
                                (plist-get (plist-get (car ended) :reason) :requested-reason)
                                :storage-operation-id)))
              (che-agent--handle-result run nil)
              (should (= 1 requests))
              (should (= 1 (length ended))))
          (when run (che-agent-stop run 'native-fixture-end))
          (when run (che-test-store-wait (lambda () (che-agent-run-state-done run))))
          (when store (che-test-store-close store))))))))

(ert-deftest che-response-storage-tracked-task-and-cli-consume-terminal-settlement ()
  "Actual tracked Task and CLI emission consume known native terminal outcome."
  (require 'che-cli)
  (dolist (mode '(answer blank write-failure))
    (che-test-with-temp-dir
     (che-test-store-isolated
      (let* ((che-event-observer-functions nil)
             (che-agent-event-functions nil)
             (che-session--committed-views (make-hash-table :test #'equal))
             (che-session-committed-revisions (make-hash-table :test #'equal))
             (che-task-directory (expand-file-name "tasks" temp-dir))
             (che-task--registry (make-hash-table :test #'equal))
             (che-task--loaded-p nil)
             (marker (expand-file-name "terminal-refusal" temp-dir))
             (che-session-writer--worker-file
              (che-test-writer-wrapper temp-dir
                                      `(advice-add 'write-region :before
                                                   (lambda (&rest _args)
                                                     (when (file-exists-p ,marker)
                                                       (error "owned terminal write refusal"))))))
             (session (che-session-create "Tracked settlement" 'gpt-4o))
             (requests 0) run store ended)
        (unwind-protect
            (cl-letf (((symbol-function 'che-llm-request-async)
                       (lambda (&rest _args) (cl-incf requests) #'ignore)))
              (setq run (che-agent-start
                         (list :session session :track-task t
                               :provider 'kimi-code :model "k3-256k"
                               :messages (list (che-agent-test--user-message))
                               :on-event (lambda (event)
                                           (when (eq 'agent-end (plist-get event :type))
                                             (push event ended)))))
                    store (che-session-storage session))
              (che-test-store-wait (lambda () (= requests 1)))
              (when (eq mode 'write-failure)
                (write-region "refuse" nil marker nil 'silent))
              (setf (che-agent-run-state-content run) (if (eq mode 'blank) "" "done"))
              (che-agent--finish run 'completed nil)
              (should-not ended)
              (che-test-store-wait (lambda () (che-agent-run-state-done run)))
              (should (= 1 (length ended)))
              (let* ((task (che-task-get (che-agent-run-state-task-id run)))
                     (event (car ended))
                     (expected (pcase mode ('answer 'completed) ('blank 'partial) (_ 'failed)))
                     success output)
                (should (eq expected (che-task-status task)))
                (should (eq expected (plist-get event :task-outcome)))
                (should (equal (che-task-id task) (plist-get event :task-id)))
                (setq output (with-output-to-string
                               (setq success (che-cli--emit session event "json"))))
                (should (eq (eq mode 'answer) success))
                (let ((json (json-parse-string output :object-type 'alist)))
                  (should (equal (alist-get 'taskOutcome json) (symbol-name expected)))
                  (should (equal (alist-get 'status json)
                                 (if (eq mode 'write-failure) "error" (symbol-name expected)))))
                (when (eq mode 'write-failure)
                  (should (che-session-store-frozen-p store))
                  (should-not (eq 'closed (che-run-intervention-state
                                          (che-run-intervention-current
                                           session (che-agent-run-state-run-id run)))))))
              (should (= 1 requests)))
          (when run (che-agent-stop run 'native-fixture-end))
          (when run (che-test-store-wait (lambda () (che-agent-run-state-done run))))
          (when store (che-test-store-close store))))))))

(ert-deftest che-response-storage-agent-response-conflict-settles-without-retry ()
  "Publication refusal ends the real Agent instead of leaving a silent Run."
  (che-test-with-temp-dir
   (che-test-store-isolated
    (let* ((che-session-auto-save nil)
           (session (che-session-create "Response conflict run" 'kimi-code))
           (requests (list nil)) run store ended
           (persist (symbol-function 'che-run-intervention-persist-response-async)))
      (unwind-protect
          (cl-letf (((symbol-function 'che-llm-request-async)
                     (che-agent-test--stub-transport '((:content "one answer")) requests))
                    ((symbol-function 'che-run-intervention-persist-response-async)
                     (lambda (&rest arguments)
                       (prog1 (apply persist arguments)
                         (che-session-metadata-set session 'concurrent-input "retained")))))
            (setq run (che-agent-start
                       (list :session session :provider 'kimi-code :model "k3-256k"
                             :messages (list (che-agent-test--user-message))
                             :on-event (lambda (event)
                                         (when (eq 'agent-end (plist-get event :type))
                                           (push event ended)))))
                  store (che-session-storage session))
            (with-timeout (15 (ert-fail "Response conflict left Agent running"))
              (che-test-store-wait (lambda () (che-agent-run-state-done run))))
            (should (= 1 (length (car requests))))
            (should (= 1 (length ended)))
            (should (eq 'error (plist-get (car ended) :status)))
            (should (che-session-store-frozen-p store))
            (should (equal "retained" (che-session-metadata-get session 'concurrent-input)))
            (should-not (seq-find (lambda (entry) (eq :assistant (che-message-role entry)))
                                 (che-session-messages session))))
        (when run (che-agent-stop run 'fixture-cleanup))
        (when store (che-test-store-close store)))))))

(ert-deftest che-response-storage-native-cli-preserves-answer-history ()
  "The actual CLI Agent loop leaves its answer in the committed Session journal."
  (require 'che-cli)
  (che-test-with-temp-dir
   (che-test-store-isolated
    (let* ((default-directory temp-dir)
           (che-event-observer-functions nil)
           (che-agent-event-functions nil)
           (che-session--committed-views (make-hash-table :test #'equal))
           (che-session-committed-revisions (make-hash-table :test #'equal))
           (session (che-session-create "Native CLI" 'kimi-code))
           (requests (list nil)) store)
      (setf (che-session-model-name session) "k3-256k")
      (che-session-add-message session (che-agent-test--user-message))
      (unwind-protect
          (cl-letf (((symbol-function 'che-llm-request-async)
                     (che-agent-test--stub-transport
                      '((:content "native CLI answer"
                          :usage (:input-tokens 4570 :output-tokens 104))) requests)))
            (setq store (che-session-storage session))
            (with-timeout (30 (ert-fail "Native CLI did not settle"))
              (let ((event (che-cli--run-agent session)))
                (message "Native CLI settlement reason=%S" (plist-get event :reason))
                (should (eq 'completed (plist-get event :status)))))
            (should (= 1 (length (car requests))))
            (let ((snapshot (che-context-budget-current-snapshot session)))
              (should (= 4570 (che-context-budget-snapshot-provider-input snapshot)))
              (should (= 104 (che-context-budget-snapshot-provider-output snapshot))))
            (should (seq-find (lambda (message)
                                (and (eq :assistant (che-message-role message))
                                     (equal "native CLI answer" (che-message-content message))))
                              (che-session-messages session)))
            (should (string-match-p "native CLI answer"
                                    (che-test-store-read (che-session--file-name
                                                          (che-session-id session))))))
        (when store (che-test-store-close store)))))))

(ert-deftest che-response-storage-message-batches-publish-once-after-native-ack ()
  "Owned messages compose queued heads, refuse collisions and publish after ACK."
  (dolist (mode '(normal live-conflict write-failure))
    (che-test-with-temp-dir
     (che-test-store-isolated
      (let* ((che-session--committed-views (make-hash-table :test #'equal))
             (che-session-committed-revisions (make-hash-table :test #'equal))
             (marker (expand-file-name "message-refusal" temp-dir))
             (che-session-writer--worker-file
              (che-test-writer-wrapper temp-dir
                                      `(advice-add 'write-region :before
                                                   (lambda (&rest _args)
                                                     (when (file-exists-p ,marker)
                                                       (error "owned message refusal"))
                                                     (sleep-for 0.1)))))
             (session (che-session-create "Message publication" 'gpt-4o))
             (one (make-che-message :id "message-one" :role :assistant :content "one"
                                    :timestamp (current-time)))
             (two (make-che-message :id "message-two" :role :tool :content "two"
                                    :timestamp (current-time)))
             (store (che-session-storage session))
             (continued 0) first second)
        (unwind-protect
            (progn
              (when (eq mode 'write-failure)
                (write-region "refuse" nil marker nil 'silent))
              (setq first (che-session-append-messages-async
                           session (list one) (lambda (&rest _args) (cl-incf continued))))
              (should-not (che-session-messages session))
              (should (zerop continued))
              (should-not (che-session-append-messages-async session (list one)))
              (let ((conflict (copy-che-message one)))
                (setf (che-message-content conflict) "conflict")
                (should-error (che-session-append-messages-async session (list two conflict))))
              (should (= 1 (che-session-store-pending store)))
              (setq second (che-session-append-messages-async
                            session (list two) (lambda (&rest _args) (cl-incf continued))))
              (when (eq mode 'live-conflict)
                (setf (che-session-name session) "unadmitted live edit"))
              (che-test-store-wait (lambda () (che-session-store-handle-done-p second)))
              (if (eq mode 'normal)
                  (progn
                    (should (che-session-store-handle-committed-p first))
                    (should (che-session-store-handle-committed-p second))
                    (should (= 2 continued))
                    (should (equal '("message-one" "message-two")
                                   (mapcar #'che-message-id (che-session-messages session))))
                    (should-not (che-session-append-messages-async session (list one two)))
                    (should (= 2 (che-session-store-committed-revision store))))
                (should (che-session-store-frozen-p store))
                (should (zerop continued))
                (should-not (che-session-messages session))))
          (che-test-store-close store)))))))

(ert-deftest che-response-storage-fixture-closes-only-owned-workers ()
  "Fixture exit cancels pending native writes before deleting only owned state."
  (let* ((foreign-root (make-temp-file "che-foreign-worker-" t))
         (foreign (che-session-store-open "foreign-fixture" foreign-root))
         owned handle)
    (unwind-protect
        (progn
          (che-test-with-temp-dir
           (let ((session (che-session-create "Owned cleanup" 'gpt-4o)))
             (setq owned (che-session-storage session)
                   handle (che-session-save-async session))
             (should-not (che-session-store-handle-done-p handle))))
          (should (che-session-store-handle-done-p handle))
          (should-not (process-live-p (che-session-writer-process
                                      (che-session-store-writer owned))))
          (should (process-live-p (che-session-writer-process
                                  (che-session-store-writer foreign))))
          (should-not (che-session-store-frozen-p foreign)))
      (che-test-store-close foreign)
      (delete-directory foreign-root t))))

(ert-deftest che-response-storage-metadata-transaction-publishes-all-fields-after-ack ()
  "Queued transactions adopt atomic fields from the sealed head, not caller aliases."
  (che-test-with-temp-dir
   (che-test-store-isolated
    (let* ((che-session-writer--worker-file
            (che-test-writer-wrapper
             temp-dir '(advice-add 'write-region :before
                                  (lambda (&rest _args) (sleep-for 0.1)))))
           (session (che-session-create "Atomic metadata" 'gpt-4o))
           (payload (vector "sealed"))
           (continued 0) (ticks 0) store timer)
      (che-session-metadata-set session 'obsolete "old")
      (unwind-protect
          (let* ((first (che-session-update-metadata-async
                         session `((workPlans . ,payload)
                                   (activeWorkPlanId . "plan-one")) '(obsolete)
                         (lambda (&rest _args) (cl-incf continued))))
                 (second (che-session-update-metadata-async
                          session '((activeWorkPlanId . "plan-two")) nil
                          (lambda (&rest _args) (cl-incf continued)))))
            (setq store (che-session-storage session)
                  timer (run-at-time 0.005 0.005 (lambda () (cl-incf ticks))))
            (aset payload 0 "caller changed")
            (should-not (che-session-metadata-get session 'workPlans))
            (should-not (che-session-metadata-get session 'activeWorkPlanId))
            (should (equal "old" (che-session-metadata-get session 'obsolete)))
            (should (zerop continued))
            (che-test-store-wait
             (lambda () (che-session-store-handle-done-p second)))
            (should (che-session-store-handle-committed-p first))
            (should (che-session-store-handle-committed-p second))
            (should (= 2 continued))
            (should (> ticks 10))
            (should (equal ["sealed"] (che-session-metadata-get session 'workPlans)))
            (should (equal "plan-two" (che-session-metadata-get session 'activeWorkPlanId)))
            (should-not (che-session-metadata-get session 'obsolete))
            (let ((loaded (che-session-load (che-session-id session))))
              (should (equal ["sealed"] (che-session-metadata-get loaded 'workPlans)))
              (should (equal "plan-two" (che-session-metadata-get loaded 'activeWorkPlanId)))
              (should-not (che-session-metadata-get loaded 'obsolete))))
        (when timer (cancel-timer timer))
        (when store (che-test-store-close store)))))))

(ert-deftest che-response-storage-metadata-transaction-refuses-canonical-key-conflicts ()
  "Duplicate symbol/keyword keys and update/removal overlap admit no writer."
  (che-test-with-temp-dir
   (che-test-store-isolated
    (let ((session (che-session-create "Metadata refusal" 'gpt-4o)))
      (dolist (arguments '((((plan . "a") (:plan . "b")) nil)
                           (((plan . "a")) (:plan))
                           (nil (plan :plan))
                           ((("plan" . "a")) nil)))
        (should-error
         (che-session-update-metadata-async
          session (car arguments) (cadr arguments))))
      (should-not (che-session-metadata-get session 'plan))
      (should (zerop (hash-table-count che-session-store--stores)))))))

(ert-deftest che-response-storage-restart-normalization-waits-for-atomic-ack ()
  "Restart classifications stay unpublished until the one owned transaction commits."
  (che-test-with-temp-dir
   (che-test-store-isolated
    (let* ((che-session-writer--worker-file
            (che-test-writer-wrapper
             temp-dir '(advice-add 'write-region :before
                                  (lambda (&rest _args) (sleep-for 0.1)))))
           (session (che-session-create "Atomic recovery" 'gpt-4o))
           (continued 0) changed store)
      (che-session-metadata-set
       session che-run-intervention-recovery-error-key '((kind . "previous-diagnostic")))
      (unwind-protect
          (progn
            (che-test-response-open session "restart-first")
            (che-test-response-open session "restart-second")
            (setq store (che-session-storage session))
            (let* ((che-run-intervention-runtime-instance-id "new-owned-runtime")
                   (handle (che-run-intervention-recover-after-restart
                            session (lambda (records)
                                      (setq changed records)
                                      (cl-incf continued)))))
              (should (che-session-store-handle-p handle))
              (should-not (che-run-intervention-recover-after-restart session))
              (dolist (id '("restart-first" "restart-second"))
                (should (eq 'running (che-run-intervention-state
                                      (che-run-intervention-current session id)))))
              (should (che-session-metadata-get session che-run-intervention-recovery-error-key))
              (should (zerop continued))
              (che-test-store-wait
               (lambda () (che-session-store-handle-done-p handle)))
              (should (che-session-store-handle-committed-p handle))
              (should (= 1 continued))
              (should-not (che-session-metadata-get session che-run-intervention-recovery-error-key))
              (should (= 2 (length changed)))
              (dolist (id '("restart-first" "restart-second"))
                (let ((record (che-run-intervention-current session id)))
                  (should (eq 'paused (che-run-intervention-state record)))
                  (should (equal "new-owned-runtime"
                                 (che-run-intervention-runtime-instance-id record)))
                  (should (= 2 (che-run-intervention-revision record)))))
              (should-not (che-run-intervention-recover-after-restart session))))
        (when store (che-test-store-close store)))))))

(ert-deftest che-response-storage-restart-normalization-failure-publishes-no-authority ()
  "Native recovery write failure leaves every original classification intact."
  (che-test-with-temp-dir
   (che-test-store-isolated
    (let* ((marker (expand-file-name "fail-recovery" temp-dir))
           (che-session-writer--worker-file
            (che-test-writer-wrapper
             temp-dir `(advice-add 'write-region :before
                                  (lambda (&rest _args)
                                    (when (file-exists-p ,marker)
                                      (error "owned recovery write refusal"))))))
           (session (che-session-create "Failed recovery" 'gpt-4o))
           (continued 0) store)
      (unwind-protect
          (progn
            (che-test-response-open session "restart-failed")
            (setq store (che-session-storage session))
            (with-temp-file marker (insert "fail"))
            (let* ((before (che-run-intervention-to-alist
                            (che-run-intervention-current session "restart-failed")))
                   (che-run-intervention-runtime-instance-id "new-failed-runtime")
                   (handle (che-run-intervention-recover-after-restart
                            session (lambda (_records) (cl-incf continued)))))
              (che-test-store-wait
               (lambda () (che-session-store-handle-done-p handle)))
              (should-not (che-session-store-handle-committed-p handle))
              (should (zerop continued))
              (should (equal before (che-run-intervention-to-alist
                                    (che-run-intervention-current session "restart-failed"))))))
        (when store (che-test-store-close store)))))))

(ert-deftest che-response-storage-plan-and-goal-link-publish-in-one-transaction ()
  "A created active Plan and its Goal links become visible together after ACK."
  (che-test-with-temp-dir
   (che-test-store-isolated
    (let* ((che-session-writer--worker-file
            (che-test-writer-wrapper temp-dir '(advice-add 'write-region :before
                                                          (lambda (&rest _args) (sleep-for 0.1)))))
           (session (che-session-create "Atomic Plan" 'gpt-4o))
           (goal (che-goal-test--mutate session #'che-goal-create "Finish" '(((id . "verify") (title . "Verified"))) "Verified"))
           (emit (symbol-function 'che-event-emit))
           events plan store)
      (unwind-protect
          (cl-letf (((symbol-function 'che-event-emit)
                     (lambda (type &rest args)
                       (push type events) (apply emit type args))))
            (let ((handle (che-work-plan-create
                           session "Finish" '(((id . "verify") (title . "Verify") (acceptance . "Passed")))
                           :start-first-ready t
                           :committed-continuation (lambda (committed) (setq plan committed)))))
              (setq store (che-session-storage session))
              (should-not plan)
              (should-not (che-work-plan-current session))
              (should (= (che-goal-revision goal) (che-goal-revision (che-goal-current session))))
              (should-not (memq 'plan-created events))
              (should-not (memq 'goal-progressed events))
              (che-test-store-wait (lambda () (che-session-store-handle-done-p handle)))
              (should (che-session-store-handle-committed-p handle))
              (should plan)
              (should (= 2 (che-work-plan-revision plan)))
              (should (eq 'in-progress (che-work-plan-item-status (car (che-work-plan-items plan)))))
              (should (equal (che-work-plan-id plan) (che-goal-active-plan-id (che-goal-current session))))
              (should (equal '(plan-created goal-progressed plan-item-started goal-progressed)
                             (seq-filter (lambda (type) (memq type '(plan-created goal-progressed plan-item-started)))
                                         (reverse events))))
              (should-not (che-work-plan-recover-current session))
              (let ((loaded (che-session-load (che-session-id session))))
                (should (equal (che-work-plan-id plan) (che-work-plan-id (che-work-plan-current loaded)))))))
        (when store (che-test-store-close store)))))))

(ert-deftest che-response-storage-plan-mutations-share-ordered-head-and-cas ()
  "Block, resume, activate, update and cancel preserve the original Plan machine."
  (che-test-with-temp-dir
   (che-test-store-isolated
    (let ((session (che-session-create "Plan transitions" 'gpt-4o)) plan store)
      (cl-labels ((settle (handle)
                   (setq store (che-session-storage session))
                   (che-test-store-wait (lambda () (che-session-store-handle-done-p handle)))
                   (should (che-session-store-handle-committed-p handle))
                   (setq plan (che-work-plan-current session))))
        (unwind-protect
            (progn
              (settle (che-work-plan-create session "Finish"
                                            '(((id . "first") (title . "First") (acceptance . "Passed"))
                                              ((id . "future") (title . "Future") (acceptance . "Passed")))
                                            :start-first-ready t))
              (settle (che-work-plan-transition-item session (che-work-plan-id plan) 2 "first" 'blocked
                                                     :blocker-reason "Dependency absent"))
              (should (eq 'blocked (che-work-plan-status plan)))
              (settle (che-work-plan-resume session (che-work-plan-id plan) 3))
              (should (eq 'active (che-work-plan-status plan)))
              (settle (che-work-plan-start-first-ready session (che-work-plan-id plan) 4))
              (should (eq 'in-progress (che-work-plan-item-status (car (che-work-plan-items plan)))))
              (settle (che-work-plan-update-future session (che-work-plan-id plan) 5
                                                   '(((id . "replacement") (title . "Replacement") (acceptance . "Passed")))))
              (should (equal '("first" "replacement") (mapcar #'che-work-plan-item-id (che-work-plan-items plan))))
              (should-error (che-work-plan-cancel session (che-work-plan-id plan) 5) :type 'che-work-plan-stale-revision)
              (settle (che-work-plan-cancel session (che-work-plan-id plan) 6))
              (should (= 7 (che-work-plan-revision plan)))
              (should (eq 'cancelled (che-work-plan-status plan))))
          (when store (che-test-store-close store))))))))

(ert-deftest che-response-storage-native-plan-tool-failure-keeps-state-and-menu ()
  "The registered async tool cannot report success or alter menus on write failure."
  (che-test-with-temp-dir
   (che-test-store-isolated
    (let* ((che-tool-forge--registry (make-hash-table :test 'eq))
           (marker (expand-file-name "fail-plan" temp-dir))
           (che-session-writer--worker-file
            (che-test-writer-wrapper temp-dir `(advice-add 'write-region :before
                                                          (lambda (&rest _args)
                                                            (when (file-exists-p ,marker) (error "owned Plan refusal"))))))
           (session (che-session-create "Failed Plan" 'gpt-4o))
           (execution (copy-che-session session))
           (che-tool-caller-current-state-session session)
           (che-tool-caller-current-session execution)
           result failure store)
      (che-capability-register-tools)
      (setf (che-session-tool-config execution)
            '(:enabled-tools (programming_plan_create programming_plan_read)
              :advertised-tools (programming_plan_create)))
      (unwind-protect
          (progn
            (che-test-response-open session "plan-tool-failure")
            (setq store (che-session-storage session))
            (with-temp-file marker (insert "fail"))
            (let ((before (copy-tree (che-session-tool-config execution))))
              (funcall (che-forged-tool-async-function (che-tool-forge-get 'programming_plan_create))
                       '("Finish" (((id . "verify") (title . "Verify") (acceptance . "Passed"))))
                       (lambda (value) (setq result value))
                       (lambda (reason) (setq failure reason)))
              (che-test-store-wait (lambda () failure))
              (should-not result)
              (should-not (che-work-plan-current session))
              (should (equal before (che-session-tool-config execution)))))
        (when store (che-test-store-close store)))))))

(ert-deftest che-response-storage-native-plan-tool-completes-through-agent ()
  "The registered tool commits Plan state before Agent history and snapshot refresh."
  (che-test-with-temp-dir
   (che-test-store-isolated
    (let* ((che-tool-forge--registry (make-hash-table :test 'eq))
           (che-approval-mode 'dangerous)
           (session (che-session-create "Native Plan Agent" 'kimi-code))
           (execution (copy-che-session session))
           (calls (list nil)) run store)
      (che-capability-register-tools)
      (setf (che-session-tool-config execution)
            '(:enabled-tools (programming_plan_create programming_plan_read)
              :advertised-tools (programming_plan_create)))
      (unwind-protect
          (cl-letf (((symbol-function 'che-llm-request-async)
                     (che-agent-test--stub-transport
                      '((:content "" :tool-calls
                                  ((:id "native-plan" :name "programming_plan_create"
                                    :arguments (("objective" . "Finish")
                                                ("items" . [((id . "verify") (title . "Verify") (acceptance . "Passed"))])))))
                        (:content "done") (:content "done")) calls)))
            (setq run (che-agent-start
                       (list :provider 'kimi-code :session session :execution-session execution
                             :messages (list (che-agent-test--user-message)) :max-steps 3)))
            (setq store (che-session-storage session))
            (che-test-store-wait (lambda () (che-agent-run-state-done run)))
            (let ((plan (che-work-plan-current session)))
              (should plan)
              (should (= 2 (che-work-plan-revision plan)))
              (should (eq 'in-progress (che-work-plan-item-status (car (che-work-plan-items plan)))))
              (should (equal (che-work-plan-to-alist plan)
                             (che-work-plan-to-alist (che-work-plan-current execution)))))
            (should (eq 'stopped (che-agent-run-state-status run)))
            (should (eq 'active-plan-unclosed (che-agent-run-state-reason run)))
            (should (seq-some (lambda (message) (eq :tool (che-message-role message)))
                              (che-session-messages session)))
            (should-not (memq 'programming_plan_create
                              (plist-get (che-session-tool-config execution) :advertised-tools))))
        (when run (che-agent-stop run 'native-fixture-end))
        (when store (che-test-store-close store)))))))

(ert-deftest che-response-storage-mode-entry-and-approval-keep-effects-closed-until-ack ()
  "Pending entry restricts writes and pending approval cannot grant permission."
  (che-test-with-temp-dir
   (che-test-store-isolated
    (let* ((che-tool-forge--registry (make-hash-table :test 'eq))
           (che-session-writer--worker-file
            (che-test-writer-wrapper temp-dir '(advice-add 'write-region :before
                                                          (lambda (&rest _args) (sleep-for 0.1)))))
           (session (che-session-create "Mode ACK guard" 'gpt-4o))
           continued store)
      (che-plan-mode-test--register-tool 'mode-write '(write))
      (che-plan-mode-test--register-tool 'mode-read '(read))
      (unwind-protect
          (progn
            (let ((handle (che-plan-mode-enter session)))
              (setq store (che-session-storage session))
              (should-not (che-plan-mode-active-p session))
              (should (che-plan-mode-check-call session (che-plan-mode-test--call 'mode-write)))
              (should-not (che-plan-mode-check-call session (che-plan-mode-test--call 'mode-read)))
              (che-test-store-wait (lambda () (che-session-store-handle-done-p handle)))
              (should (che-session-store-handle-committed-p handle)))
            (let ((plan (che-test-plan-mutate
                         #'che-work-plan-create session "Proposal"
                         '(((id . "verify") (title . "Verify") (acceptance . "Passed"))))))
              (che-test-mode-mutate #'che-plan-mode-submit session (che-work-plan-id plan) 1))
            (let ((handle (che-plan-mode-approve session 2 (lambda (_state) (setq continued t)))))
              (should-not continued)
              (should (che-plan-mode-active-p session))
              (should (che-plan-mode-check-call session (che-plan-mode-test--call 'mode-write)))
              (che-test-store-wait (lambda () (che-session-store-handle-done-p handle)))
              (should (che-session-store-handle-committed-p handle))
              (should continued)
              (should-not (che-plan-mode-active-p session))
              (should-not (che-plan-mode-check-call session (che-plan-mode-test--call 'mode-write)))))
        (when store (che-test-store-close store)))))))

(ert-deftest che-response-storage-mode-approval-write-failure-retains-read-only-state ()
  "Native approval write failure publishes no permission and no continuation."
  (che-test-with-temp-dir
   (che-test-store-isolated
    (let* ((che-tool-forge--registry (make-hash-table :test 'eq))
           (marker (expand-file-name "fail-mode" temp-dir))
           (che-session-writer--worker-file
            (che-test-writer-wrapper temp-dir `(advice-add 'write-region :before
                                                          (lambda (&rest _args)
                                                            (when (file-exists-p ,marker) (error "owned Mode refusal"))))))
           (session (che-session-create "Failed Mode approval" 'gpt-4o))
           continued store)
      (che-plan-mode-test--register-tool 'mode-write '(write))
      (unwind-protect
          (progn
            (che-test-mode-mutate #'che-plan-mode-enter session)
            (setq store (che-session-storage session))
            (let ((plan (che-test-plan-mutate
                         #'che-work-plan-create session "Proposal"
                         '(((id . "verify") (title . "Verify") (acceptance . "Passed"))))))
              (che-test-mode-mutate #'che-plan-mode-submit session (che-work-plan-id plan) 1))
            (with-temp-file marker (insert "fail"))
            (let ((handle (che-plan-mode-approve session 2 (lambda (_state) (setq continued t)))))
              (che-test-store-wait (lambda () (che-session-store-handle-done-p handle)))
              (should-not (che-session-store-handle-committed-p handle))
              (should-not continued)
              (should (eq 'ready (che-plan-mode-state-status (che-plan-mode-current session))))
              (should (che-plan-mode-active-p session))
              (should (che-plan-mode-check-call session (che-plan-mode-test--call 'mode-write)))))
        (when store (che-test-store-close store)))))))


(ert-deftest che-response-storage-reserves-checkpoint-before-later-input ()
  "Native payload delay must not let admitted input consume a response baseline."
  (che-test-with-temp-dir
   (che-test-store-isolated
    (let* ((che-session-auto-save nil)
           (che-session-writer--worker-file
            (che-test-writer-wrapper
             temp-dir
             '(advice-add 'write-region :before
                          (lambda (&rest _) (sleep-for 0.1)))))
           (session (che-session-create "Ordered response input" 'gpt-4o))
           (store (che-session-storage session))
           (continued 0) observed late)
      (unwind-protect
          (progn
            (let ((initial (che-session-save-async session)))
              (che-test-store-wait
               (lambda () (che-session-store-handle-done-p initial))))
            (che-run-intervention-persist-response-async
             session "ordered-response-run" 1 "ordered-response" nil
             'deepseek-intl "deepseek-flash" '(:content "retained response")
             (lambda (&rest _) (cl-incf continued)) nil
             (lambda (handle) (push handle observed)))
            (should (= 2 (length observed)))
            (should (zerop continued))
            (should (= 1 (length (che-session-store--pending-mutations store))))
            (setq late
                  (che-session-append-messages-async
                   session (list (make-che-message :id "late-input" :role :user
                                                  :content "continue" :timestamp (current-time)))))
            (che-test-store-wait (lambda () (che-session-store-handle-done-p late)))
            (should (che-session-store-handle-published-p late))
            (should (= 1 continued))
            (should-not (che-session-store-frozen-p store))
            (should (seq-every-p #'che-session-store-handle-published-p observed))
            (should (equal "retained response"
                           (plist-get (che-run-intervention-response-result
                                       session "ordered-response") :content)))
            (should (= 1 (seq-count
                          (lambda (message) (equal "late-input" (che-message-id message)))
                          (che-session-messages session))))
            (let ((loaded (che-session-load (che-session-id session))))
              (should (equal "retained response"
                             (plist-get (che-run-intervention-response-result
                                         loaded "ordered-response") :content)))
              (should (= 1 (seq-count
                            (lambda (message) (equal "late-input" (che-message-id message)))
                            (che-session-messages loaded))))))
        (che-test-store-close store))))))
