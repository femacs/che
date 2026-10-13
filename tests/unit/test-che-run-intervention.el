;;; test-che-run-intervention.el --- Durable run control tests -*- lexical-binding: t; -*-

(require 'ert)
(require 'seq)
(require 'test-helper)
(require 'che-run-intervention)

(defun che-run-intervention-test--session ()
  "Return one isolated test session."
  (che-session-create "Run intervention" 'kimi-code "k3-256k"))

(defun che-run-intervention-test--settle (session run-id handle)
  "Await HANDLE in the batch fixture, then read its committed Run record."
  (should (che-session-store-handle-p handle))
  (che-test-store-wait (lambda () (che-session-store-handle-done-p handle)))
  (should (che-session-store-handle-committed-p handle))
  (che-run-intervention-current session run-id))

(defun che-run-intervention-test--mutate (operation session run-id &rest arguments)
  "Await an owned mutation in the batch fixture and return committed authority."
  (let ((handle (apply operation session run-id arguments)))
    (when handle
      (should (che-session-store-handle-p handle))
      (che-test-store-wait (lambda () (che-session-store-handle-done-p handle)))
      (should (che-session-store-handle-committed-p handle))
      (should-not (che-session-store-handle-reason handle)))
    (che-run-intervention-current session run-id)))

(ert-deftest che-run-intervention-digest-retains-canonical-bytes ()
  "Unicode, nested objects and JSON sentinel values retain their digest."
  (should
   (equal
    (che-run-intervention--digest
     '(("k" . [t :json-false nil "中文🙂"])
       ("obj" . ((:path . "x") ("n" . 1)))))
    "9ff9fbd0a2a5f4e75b58b1c62fae0ba21a93069367843f7c62428df887fce65b")))

(ert-deftest che-run-intervention-terminal-marker-is-part-of-owned-commit ()
  "Close and stop settle their marker without borrowing foreign authority."
  (dolist (outcome '(completed error stopped))
    (dolist (relation '(running finished foreign successor untracked))
      (che-test-with-temp-dir
       (let* ((che-task--registry (make-hash-table :test #'equal))
              (che-task--loaded-p t)
              (che-task-auto-save nil)
              (session (che-run-intervention-test--session))
              (parent
               (che-task-adopt
                :id "marker-parent" :kind 'agent :title "Parent"
                :status (if (eq relation 'finished) 'completed 'running)
                :session-id (if (eq relation 'foreign) "foreign-session"
                              (che-session-id session))))
              (task
               (che-task-adopt :id "marker-child" :parent-id (che-task-id parent)
                                :kind 'agent :title "Child" :status 'running
                                :session-id (che-session-id session)))
              (marker (pcase relation
                        ('successor "successor-marker")
                        ('untracked "native-owner")
                        (_ (che-task-id task))))
              (expected (pcase relation
                          ('running (che-task-id parent))
                          ((or 'successor 'untracked) marker)
                          (_ nil)))
              observed)
         (che-run-intervention-test--mutate
          #'che-run-intervention-open session "marker-run"
          :task-id (unless (eq relation 'untracked) (che-task-id task)))
         (let ((handle (che-session-update-metadata-async
                        session (list (cons 'activeTaskId marker)) nil)))
           (che-test-store-wait (lambda () (che-session-store-handle-done-p handle)))
           (should (che-session-store-handle-committed-p handle)))
         (when (eq outcome 'stopped)
           (che-run-intervention-test--mutate
            #'che-run-intervention-request session "marker-run" 1 'stop "marker-stop"))
         (let* ((continuation
                 (lambda (_record)
                   (setq observed
                         (list 'called
                               (che-session-metadata-get session 'activeTaskId)))))
                (handle
                 (if (eq outcome 'stopped)
                     (che-run-intervention-complete-stop
                      session "marker-run" 2 "marker-terminal" nil
                      :committed-continuation continuation)
                   (che-run-intervention-close
                    session "marker-run" 1 "marker-terminal" outcome
                    :committed-continuation continuation))))
           (should-not observed)
           (should (equal marker (che-session-metadata-get session 'activeTaskId)))
           (che-run-intervention-test--settle session "marker-run" handle)
           (che-test-store-wait
            (lambda () (or observed (che-session-store-handle-reason handle))))
           (should-not (che-session-store-handle-reason handle))
           (should observed)
           (should (equal expected (cadr observed)))
           (should (equal expected (che-session-metadata-get session 'activeTaskId)))
           (unless expected
             (should-not (assq 'activeTaskId (che-session-metadata session))))
           (che-session-store-close (che-session-storage session))
           (let ((loaded (che-session-load (che-session-id session))))
             (should loaded)
             (should (equal expected
                            (che-session-metadata-get loaded 'activeTaskId))))))))))

(ert-deftest che-run-intervention-round-trips-one-authoritative-record ()
  "Run control persists in session metadata without another store."
  (che-test-with-temp-dir
   (let* ((session (che-run-intervention-test--session))
          (record
           (che-run-intervention-test--settle
            session "run-1"
            (che-run-intervention-open
             session "run-1" :turn-id "turn-1" :task-id "task-1"
             :goal-id "goal-1" :plan-id "plan-1" :phase 'preparing))))
     (should (eq 'running (che-run-intervention-state record)))
     (should (= 1 (che-run-intervention-revision record)))
     (should (eq 'opened (che-run-intervention-reached-boundary record)))
     (should (= 1 (length (che-run-intervention-list session))))
     (let ((stored (che-run-intervention-current session "run-1")))
       (should (equal "task-1" (che-run-intervention-task-id stored)))
       (should (equal "goal-1" (che-run-intervention-goal-id stored)))
       (should (equal "plan-1" (che-run-intervention-plan-id stored)))))))

(ert-deftest che-run-intervention-pause-boundary-and-resume-use-cas ()
  "Pause reaches one committed boundary and resumes without duplicate mutation."
  (che-test-with-temp-dir
   (let* ((session (che-run-intervention-test--session))
          (record (che-run-intervention-test--settle
                   session "run-pause" (che-run-intervention-open session "run-pause"))))
     (setq record
           (che-run-intervention-test--settle
            session "run-pause"
            (che-run-intervention-request session "run-pause" 1 'pause "operation-pause")))
     (should (eq 'pause-pending (che-run-intervention-state record)))
     (should (= 2 (che-run-intervention-revision record)))
     (should-not (che-run-intervention-request session "run-pause" 1 'pause "operation-pause"))
     (should (= 2 (che-run-intervention-revision
                   (che-run-intervention-current session "run-pause"))))
     (should-error
      (che-run-intervention-request session "run-pause" 1 'resume "operation-stale")
      :type 'che-run-intervention-stale-revision)
     (setq record
           (che-run-intervention-test--settle
            session "run-pause"
            (che-run-intervention-reach-boundary
             session "run-pause" 2 'response-ready
             'response-persisted-before-parse "boundary-response"
             :response-ref "response-1" :next-action 'parse-response)))
     (should (eq 'paused (che-run-intervention-state record)))
     (should (eq 'resume-or-stop (che-run-intervention-next-action record)))
     (should (= 3 (che-run-intervention-revision record)))
     (should-not
      (che-run-intervention-reach-boundary
       session "run-pause" 2 'response-ready 'response-persisted-before-parse "boundary-response"))
     (should (= 3 (che-run-intervention-revision
                   (che-run-intervention-current session "run-pause"))))
     (setq record
           (che-run-intervention-test--settle
            session "run-pause"
            (che-run-intervention-request session "run-pause" 3 'resume "operation-resume")))
     (should (eq 'running (che-run-intervention-state record)))
     (should (eq 'parse-response (che-run-intervention-next-action record)))
     (should (= 4 (che-run-intervention-revision record))))))

(ert-deftest che-run-intervention-hold-waits-for-model-boundary ()
  "Hold remains pending until immediately before the next model request."
  (che-test-with-temp-dir
   (let* ((session (che-run-intervention-test--session))
          (record (che-run-intervention-test--settle
                   session "run-hold" (che-run-intervention-open session "run-hold"))))
     (setq record
           (che-run-intervention-test--settle
            session "run-hold"
            (che-run-intervention-request session "run-hold" 1 'hold "operation-hold")))
     (setq record
           (che-run-intervention-test--settle
            session "run-hold"
            (che-run-intervention-reach-boundary
             session "run-hold" 2 'tool-batch 'tool-wave-complete "boundary-tool"
             :tool-batch-id "batch-1" :next-action 'prepare-next-request)))
     (should (eq 'hold-pending (che-run-intervention-state record)))
     (setq record
           (che-run-intervention-test--settle
            session "run-hold"
            (che-run-intervention-reach-boundary
             session "run-hold" 3 'next-request 'before-model-request
             "boundary-model" :next-action 'dispatch-model)))
     (should (eq 'held (che-run-intervention-state record)))
     (should (eq 'incorporate-resume-or-stop (che-run-intervention-next-action record))))))

(ert-deftest che-run-intervention-stop-has-one-terminal-transition ()
  "Stop is requested and completed through distinct durable CAS updates."
  (che-test-with-temp-dir
   (che-test-store-isolated
    (let* ((session (che-run-intervention-test--session))
           (record (che-test-response-open session "run-stop"))
           (store (che-session-storage session)))
      (unwind-protect
          (progn
            (let ((handle (che-run-intervention-request session "run-stop" 1 'stop "operation-stop")))
              (che-test-store-wait (lambda () (che-session-store-handle-done-p handle)))
              (should (che-session-store-handle-committed-p handle)))
            (setq record (che-run-intervention-current session "run-stop"))
            (should (eq 'stopping (che-run-intervention-state record)))
            (let ((handle (che-run-intervention-complete-stop session "run-stop" 2 "completion-stop")))
              (che-test-store-wait (lambda () (che-session-store-handle-done-p handle)))
              (should (che-session-store-handle-committed-p handle)))
            (setq record (che-run-intervention-current session "run-stop"))
            (should (eq 'stopped (che-run-intervention-state record)))
            (should (numberp (che-run-intervention-terminal-at record)))
            (should-not (che-run-intervention-complete-stop session "run-stop" 2 "completion-stop"))
            (should (= 3 (che-run-intervention-revision (che-run-intervention-current session "run-stop"))))
            (should-error (che-run-intervention-request session "run-stop" 3 'resume "operation-after-stop")
                          :type 'che-run-intervention-transition-invalid))
        (che-test-store-close store))))))

(ert-deftest che-run-intervention-terminal-record-drops-execution-context ()
  "Terminal history keeps bounded tool audit facts without restart context."
  (che-test-with-temp-dir
   (let* ((session (che-run-intervention-test--session))
          (record (che-run-intervention-test--settle
                   session "run-terminal" (che-run-intervention-open session "run-terminal"))))
     (setq record
           (che-run-intervention-test--settle
            session "run-terminal"
            (che-run-intervention-close
             session "run-terminal" (che-run-intervention-revision record)
             "completion-terminal" 'completed)))
     ;; Exercise the compactor with deliberately opaque restart payload.  The
     ;; lifecycle transition above is separately validated and persisted; this
     ;; helper must not mutate its input while dropping the context terminal
     ;; history can never execute again.  Final tool states remain audit facts.
     (setf (che-run-intervention-execution-context record) '((large . "state"))
           (che-run-intervention-tool-batch record) '((large . "batch")))
     (let ((compacted
            (che-run-intervention--compact-terminal-record record)))
       (should (che-run-intervention-execution-context record))
       (should-not (che-run-intervention-execution-context compacted))
       (should (equal '((large . "batch"))
                      (che-run-intervention-tool-batch compacted))))
     (should (eq 'closed (che-run-intervention-state record)))
     (should (eq 'completed
                 (che-run-intervention-terminal-outcome record)))
     (let ((loaded (che-session-load (che-session-id session))))
       (setq record
             (che-run-intervention-current loaded "run-terminal"))
       (should record)
       (should-not (che-run-intervention-execution-context record))
       (should-not (che-run-intervention-tool-batch record))))))

(ert-deftest che-run-intervention-projects-the-active-run-for-ui ()
  "The shelf receives one bounded projection of the newest active run."
  (che-test-with-temp-dir
   (let* ((session (che-run-intervention-test--session))
          (record (che-run-intervention-test--mutate #'che-run-intervention-open session "run-visible")))
     (setq record
           (che-run-intervention-test--mutate #'che-run-intervention-request
            session "run-visible" (che-run-intervention-revision record)
            'pause "pause-visible"))
     (setq record
           (che-run-intervention-test--mutate #'che-run-intervention-reach-boundary
            session "run-visible" (che-run-intervention-revision record)
            'response-ready 'response-persisted-before-parse
            "boundary-visible" :next-action 'parse-response))
     (let ((projection (che-run-intervention-ui-projection session)))
       (should (equal "run-visible" (plist-get projection :run-id)))
       (should (eq 'paused (plist-get projection :state)))
       (should (eq 'response-ready (plist-get projection :phase)))
       (should (eq 'response-persisted-before-parse
                   (plist-get projection :boundary)))
       (should (= 0 (plist-get projection :pending-tools)))
       (should (= 0 (plist-get projection :running-tools)))
       (should (numberp (plist-get projection :elapsed-seconds)))
       (should (plist-get projection :stop-enabled))))))

(ert-deftest che-run-intervention-force-stop-terminalizes-open-tool-calls ()
  "Force stop records every unfinished call as cancelled in one durable batch."
  (che-test-with-temp-dir
   (let* ((session (che-run-intervention-test--session))
          (calls
           '((:id "running" :name "files_read"
              :arguments (("path" . "README.md")))
             (:id "planned" :name "shell_execute"
              :arguments (("command" . "make test")))))
          (response-ref
           (che-run-intervention-persist-response
            session "run-force-stop" 1 "response-force-stop"
            "request-force-stop" 'kimi-code "k3-256k"
            (list :content "" :finish-reason "tool_calls"
                  :tool-calls calls))))
     (che-test-response-open session "run-force-stop")
     (let ((handle (che-run-intervention-plan-tool-batch
                    session "run-force-stop" "batch-force-stop" response-ref 1
                    (list (list :call (nth 0 calls) :idempotency 'read-only)
                          (list :call (nth 1 calls) :idempotency 'non-idempotent)))))
       (che-test-store-wait (lambda () (che-session-store-handle-done-p handle)))
       (should (che-session-store-handle-committed-p handle)))
     (let ((handle (che-run-intervention-start-tool-call
                    session "run-force-stop" "batch-force-stop" "running" 'read-only
                    "execution-running")))
       (che-test-store-wait (lambda () (che-session-store-handle-done-p handle)))
       (should (che-session-store-handle-committed-p handle)))
     (let ((changed nil)
           (handle nil))
       (setq handle
             (che-run-intervention-cancel-open-tool-calls
              session "run-force-stop" "force-stopped" nil
              :committed-continuation (lambda (_record ids) (setq changed ids))))
       (che-test-store-wait (lambda () (che-session-store-handle-done-p handle)))
       (should (che-session-store-handle-committed-p handle))
       (should (= 2 (length changed))))
     (let* ((batch (che-run-intervention-current-tool-batch
                    session "run-force-stop"))
            (stored (append (alist-get 'calls batch) nil)))
       (should (equal "completed" (alist-get 'state batch)))
       (should (equal '("cancelled" "cancelled")
                      (mapcar (lambda (call) (alist-get 'status call))
                              stored)))
       (should (equal '("force-stopped" "force-stopped")
                      (mapcar (lambda (call) (alist-get 'result call))
                              stored)))
       (should-not (che-run-intervention-cancel-open-tool-calls
                    session "run-force-stop" "force-stopped"))
       (che-test-store-close (che-session-storage session))))))

(ert-deftest che-run-intervention-restart-normalizes-only-unsafe-states ()
  "Restart closes active execution while preserving stable pause and hold."
  (che-test-with-temp-dir
   (let ((session (che-run-intervention-test--session)))
     (che-test-response-open session "run-running")
     (che-test-response-open session "run-pause")
     (che-run-intervention-test--settle session "run-pause" (che-run-intervention-request
							     session "run-pause" 1 'pause "pause-1"))
     (che-test-response-open session "run-hold")
     (che-run-intervention-test--settle session "run-hold" (che-run-intervention-request
							    session "run-hold" 1 'hold "hold-1"))
     (che-test-response-open session "run-stop")
     (che-run-intervention-test--settle session "run-stop" (che-run-intervention-request
							    session "run-stop" 1 'stop "stop-1"))
     (che-test-response-open session "run-stable")
     (che-run-intervention-test--settle session "run-stable" (che-run-intervention-request
							      session "run-stable" 1 'pause "pause-stable"))
     (che-run-intervention-test--settle session "run-stable" (che-run-intervention-reach-boundary
							      session "run-stable" 2 'response-ready
							      'response-persisted-before-parse "stable-boundary"))
     (let* ((stable-revision
             (che-run-intervention-revision
              (che-run-intervention-current session "run-stable")))
            (che-run-intervention-runtime-instance-id
             "runtime-after-restart")
            changed
            (handle (che-run-intervention-recover-after-restart
                     session (lambda (records) (setq changed records)))))
       (should (che-session-store-handle-p handle))
       (che-test-store-wait (lambda () (che-session-store-handle-done-p handle)))
       (should (che-session-store-handle-committed-p handle))
       (should (= 4 (length changed)))
       (should (eq 'paused
                   (che-run-intervention-state
                    (che-run-intervention-current session "run-running"))))
       (should (eq 'paused
                   (che-run-intervention-state
                    (che-run-intervention-current session "run-pause"))))
       (should (eq 'held
                   (che-run-intervention-state
                    (che-run-intervention-current session "run-hold"))))
       (should (eq 'stopped
                   (che-run-intervention-state
                    (che-run-intervention-current session "run-stop"))))
       (should (= stable-revision
                  (che-run-intervention-revision
                   (che-run-intervention-current session "run-stable"))))
       (should-not (che-run-intervention-recover-after-restart session))))))

(ert-deftest che-run-intervention-refuses-unknown-record-fields ()
  "Intervention records accept only the current exact structure."
  (che-test-with-temp-dir
   (let* ((session (che-run-intervention-test--session))
          (record (che-run-intervention-to-alist
                   (che-run-intervention-test--mutate #'che-run-intervention-open session "future")))
          (raw (list (append '((obsoleteField . t)) record))))
     (che-session-metadata-set session 'runInterventions (vconcat raw))
     (let ((before (copy-tree
                    (che-session-metadata-get session 'runInterventions))))
       (should-error (che-run-intervention-list session)
                     :type 'che-run-intervention-invalid)
       (should (equal before
                      (che-session-metadata-get
                       session 'runInterventions)))))))

(ert-deftest che-run-intervention-refuses-incomplete-or-aliased-storage ()
  "Stored records require one complete matching run identity."
  (che-test-with-temp-dir
   (let* ((session (che-run-intervention-test--session))
          (valid (che-run-intervention-to-alist
                  (che-run-intervention-test--mutate #'che-run-intervention-open session "valid"))))
     (che-session-metadata-set
      session 'runInterventions
      (vector (assq-delete-all 'runId (copy-tree valid))))
     (should-error (che-run-intervention-list session)
                   :type 'che-run-intervention-invalid)
     (let ((other (copy-tree valid)))
       (setcdr (assq 'sessionId other) "another-session")
       (che-session-metadata-set session 'runInterventions (vector other))
       (should-error (che-run-intervention-list session)
                     :type 'che-run-intervention-invalid))
     (che-session-metadata-set
      session 'runInterventions (vector valid (copy-tree valid)))
     (should-error (che-run-intervention-list session)
                   :type 'che-run-intervention-invalid)
     (che-session-metadata-set session 'runInterventions "not-a-record-set")
     (should-error (che-run-intervention-list session)
                   :type 'che-run-intervention-invalid))))

(ert-deftest che-run-intervention-events-audit-accept-and-refusal ()
  "Accepted, duplicate and refused operations all reach the event bus."
  (che-test-with-temp-dir
   (let ((che-event-observer-functions nil)
         events
         (session (che-run-intervention-test--session)))
     (che-event-add-observer
      (lambda (event)
        (when (eq 'run-intervention (che-event-source event))
          (push (list (che-event-type event)
                      (che-event-payload event))
                events))))
     (che-run-intervention-test--mutate #'che-run-intervention-open session "run-events")
     (che-run-intervention-test--mutate #'che-run-intervention-request
      session "run-events" 1 'pause "pause-events")
     (che-run-intervention-test--mutate #'che-run-intervention-request
      session "run-events" 1 'pause "pause-events")
     (should-error
      (che-run-intervention-test--mutate #'che-run-intervention-request
       session "run-events" 1 'resume "resume-stale")
      :type 'che-run-intervention-stale-revision)
     (should (= 4 (length events)))
     (should (eq 'run-intervention-conflicted (caar events)))
     (should
      (seq-some
       (lambda (entry)
         (and (eq 'run-intervention-transitioned (car entry))
              (eq t (alist-get 'idempotent (cadr entry)))))
       events)))))

(ert-deftest che-run-intervention-events-distinguish-operation-and-boundary-ids ()
  "Audit events do not confuse requested operations with reached boundaries."
  (che-test-with-temp-dir
   (let ((che-event-observer-functions nil)
         events
         (session (che-run-intervention-test--session)))
     (che-event-add-observer
      (lambda (event)
        (when (eq 'run-intervention (che-event-source event))
          (push event events))))
     (che-run-intervention-test--mutate #'che-run-intervention-open session "run-boundary-events")
     (che-run-intervention-test--mutate #'che-run-intervention-request
      session "run-boundary-events" 1 'pause "pause-events")
     (che-run-intervention-test--mutate #'che-run-intervention-reach-boundary
      session "run-boundary-events" 2 'response-ready
      'response-persisted-before-parse "response-boundary")
     (let* ((event (seq-find
                    (lambda (candidate)
                      (eq 'run-intervention-boundary-reached
                          (che-event-type candidate)))
                    events))
            (payload (che-event-payload event)))
       (should (equal "response-boundary"
                      (alist-get 'boundaryId payload)))
       (should-not (alist-get 'operationId payload))))))

(ert-deftest che-run-intervention-close-is-a-stable-lifecycle-event ()
  "Run closure and durable tool transitions are stable integration events."
  (dolist (type '(run-intervention-closed
                  run-tool-batch-planned
                  run-tool-call-transitioned
                  run-tool-call-reconciled
                  run-tool-batch-recovered))
    (should (memq type che-event-lifecycle-types))))

(ert-deftest che-run-intervention-open-refuses-run-identity-aliasing ()
  "One run ID cannot be reopened under a different goal or plan."
  (che-test-with-temp-dir
   (let ((session (che-run-intervention-test--session)))
     (che-run-intervention-open
      session "run-identity" :goal-id "goal-1" :plan-id "plan-1")
     (should-error
      (che-run-intervention-open
       session "run-identity" :goal-id "goal-2" :plan-id "plan-1")
      :type 'che-run-intervention-operation-conflict)
     (should-error
      (che-run-intervention-open
       session "run-identity" :goal-id "goal-1" :plan-id "plan-2")
      :type 'che-run-intervention-operation-conflict))))

(ert-deftest che-run-intervention-retention-never-drops-active-records ()
  "Terminal history yields to active run control at the retention boundary."
  (che-test-with-temp-dir
   (let ((che-run-intervention-max-records 2)
         (session (che-run-intervention-test--session)))
     (che-run-intervention-test--mutate #'che-run-intervention-open session "terminal")
     (che-run-intervention-test--mutate #'che-run-intervention-request session "terminal" 1 'stop "stop-old")
     (che-run-intervention-test--mutate #'che-run-intervention-complete-stop
      session "terminal" 2 "complete-old")
     (che-run-intervention-test--mutate #'che-run-intervention-open session "active-1")
     (che-run-intervention-test--mutate #'che-run-intervention-open session "active-2")
     (let ((ids (mapcar #'che-run-intervention-run-id
                        (che-run-intervention-list session))))
       (should (= 2 (length ids)))
       (should (member "active-1" ids))
       (should (member "active-2" ids))
       (should-not (member "terminal" ids))))))

(ert-deftest che-run-intervention-closes-a-normally-finished-run ()
  "A run that ends without stop no longer occupies active retention."
  (che-test-with-temp-dir
   (che-test-store-isolated
    (let* ((session (che-run-intervention-test--session))
           (record (che-test-response-open session "run-complete"))
           (store (che-session-storage session)))
      (unwind-protect
          (progn
            (let ((handle (che-run-intervention-close session "run-complete" 1 "complete-boundary" 'completed)))
              (che-test-store-wait (lambda () (che-session-store-handle-done-p handle)))
              (should (che-session-store-handle-committed-p handle)))
            (setq record (che-run-intervention-current session "run-complete"))
            (should (eq 'closed (che-run-intervention-state record)))
            (should (eq 'completed (che-run-intervention-terminal-outcome record)))
            (should (numberp (che-run-intervention-terminal-at record)))
            (should-not (che-run-intervention-close session "run-complete" 1 "complete-boundary" 'completed))
            (should (= 2 (che-run-intervention-revision (che-run-intervention-current session "run-complete")))))
        (che-test-store-close store))))))

(ert-deftest che-run-intervention-persists-and-rebuilds-pending-response ()
  "A pre-parse response survives a session reload without raw transport data."
  (che-test-with-temp-dir
   (let* ((session (che-run-intervention-test--session))
          (result
           '(:content "answer" :reasoning "thought"
             :finish-reason "tool_calls"
             :tool-calls
             ((:id "call-1" :name "files_read"
               :arguments (("path" . "README.md")))
              (:id "call-2" :name "vcs_query"
               :arguments (("operation" . "status"))))
             :raw-request "must-not-persist"
             :raw-response "must-not-persist"))
          (reference
           (che-run-intervention-persist-response
            session "run-response" 2 "response-run-response-2"
            "request-1" 'kimi-code "k3-256k" result))
          (loaded (che-session-load (che-session-id session)))
          (rebuilt (che-run-intervention-response-result loaded reference)))
     (should (equal "answer" (plist-get rebuilt :content)))
     (should (equal "thought" (plist-get rebuilt :reasoning)))
     (should (equal "tool_calls" (plist-get rebuilt :finish-reason)))
     (should (= 2 (length (plist-get rebuilt :tool-calls))))
     (should (equal '(("path" . "README.md"))
                    (plist-get (car (plist-get rebuilt :tool-calls))
                               :arguments)))
     (should-not (plist-get rebuilt :raw-request))
     (should-not (plist-get rebuilt :raw-response))
     (let* ((store (che-session-storage loaded))
            (handle (che-run-intervention-clear-response loaded reference)))
       (unwind-protect
           (progn
             (should (che-session-store-handle-p handle))
             (che-test-store-wait (lambda () (che-session-store-handle-done-p handle)))
             (should (che-session-store-handle-committed-p handle))
             (should-not (che-run-intervention-response-result loaded reference)))
         (che-test-store-close store))))))

(ert-deftest che-run-intervention-persists-assistant-artifact-references ()
  "Pending provider artifacts survive reload without embedding their bytes."
  (che-test-with-temp-dir
   (let* ((che-attachment-directory (expand-file-name "attachments/" temp-dir))
          (session (che-run-intervention-test--session))
          (session-id (che-session-id session))
          (run-id "run-provider-artifact")
          (artifact
           (che-content-attach-artifact
            "provider binary" "chart.png" "image/png"
            (che-content-artifact-provenance-create
             'assistant session-id run-id)))
          (parts (list (che-content-text-part "answer") artifact))
          (reference
           (che-run-intervention-persist-response
            session run-id 1 "response-provider-artifact" "request-provider"
            'gemini "gemini-fixture"
            (list :content "answer" :content-parts parts
                  :raw-response "cHJvdmlkZXIgYmluYXJ5")))
          (session-file (che-session--file-name session-id))
          (wire (with-temp-buffer
                  (insert-file-contents session-file)
                  (buffer-string)))
          (loaded (che-session-load session-id))
          (rebuilt (che-run-intervention-response-result loaded reference))
          (rebuilt-parts (plist-get rebuilt :content-parts)))
     (should (equal '(text image)
                    (mapcar #'che-content-part-type rebuilt-parts)))
     (should (equal (che-content-part-attachment-id artifact)
                    (che-content-part-attachment-id (nth 1 rebuilt-parts))))
     (should-not (string-match-p "provider binary" wire))
     (should-not (string-match-p "cHJvdmlkZXIgYmluYXJ5" wire)))))

(ert-deftest che-run-intervention-refuses-wrong-assistant-artifact-owner ()
  "A pending response cannot claim an artifact owned by a tool call."
  (che-test-with-temp-dir
   (let* ((che-attachment-directory (expand-file-name "attachments/" temp-dir))
          (session (che-run-intervention-test--session))
          (part
           (che-content-attach-artifact
            "bytes" "report.bin" "application/octet-stream"
            (che-content-artifact-provenance-create
             'tool (che-session-id session) "run-owner" "call-owner"))))
     (should-error
      (che-run-intervention-persist-response
       session "run-owner" 1 "response-owner" "request-owner"
       'gemini "gemini-fixture"
       (list :content "" :content-parts (list part)))
      :type 'che-run-intervention-invalid))))

(ert-deftest che-run-intervention-enriches-text-parsed-tool-calls-once ()
  "Tool calls parsed after persistence join the response before effects."
  (che-test-with-temp-dir
   (let* ((session (che-run-intervention-test--session))
          (call '(:id "parsed-1" :name "files_read"
                  :arguments (("path" . "README.md"))))
          (reference
           (che-run-intervention-persist-response
            session "run-parsed" 1 "response-parsed" "request-parsed"
            'kimi-code "k3-256k"
            '(:content "text encoded call" :finish-reason "stop"))))
     (let ((handle (che-run-intervention-set-response-tool-calls
                    session reference (list call))))
       (should (che-session-store-handle-p handle))
       (che-test-store-wait (lambda () (che-session-store-handle-done-p handle)))
       (should (che-session-store-handle-committed-p handle)))
     (should (equal (list call)
                    (plist-get
                     (che-run-intervention-response-result session reference)
                     :tool-calls)))
     (should-not (che-run-intervention-set-response-tool-calls
                  session reference (list call)))
     (should-error
      (che-run-intervention-set-response-tool-calls
       session reference
       '((:id "parsed-2" :name "shell_execute"
          :arguments (("command" . "publish")))))
      :type 'che-run-intervention-operation-conflict)
     (che-test-store-close (che-session-storage session)))))

(ert-deftest che-run-intervention-persists-ordered-tool-call-lifecycle ()
  "One durable batch retains call order, classifications and bounded results."
  (che-test-with-temp-dir
   (let* ((session (che-run-intervention-test--session))
          (calls
           '((:id "read-1" :name "files_read"
              :arguments (("path" . "README.md")))
             (:id "write-1" :name "files_write"
              :arguments (("path" . "notes.txt") ("content" . "done")))))
          (response-ref
           (che-run-intervention-persist-response
            session "run-batch" 1 "response-batch" "request-batch"
            'kimi-code "k3-256k"
            (list :content "" :finish-reason "tool_calls"
                  :tool-calls calls)))
          batch)
     (che-run-intervention-test--mutate #'che-run-intervention-open session "run-batch")
     (setq batch
           (che-run-intervention-test--mutate #'che-run-intervention-plan-tool-batch
            session "run-batch" "batch-1" response-ref 1
            (list (list :call (nth 0 calls) :idempotency 'read-only)
                  (list :call (nth 1 calls) :idempotency 'non-idempotent))))
     (setq batch (che-run-intervention-current-tool-batch session "run-batch"))
     (should (equal "batch-1" (alist-get 'batchId batch)))
     (should
      (equal '("read-1" "write-1")
             (mapcar (lambda (entry) (alist-get 'callId entry))
                     (append (alist-get 'calls batch) nil))))
     (che-run-intervention-test--mutate #'che-run-intervention-start-tool-call
      session "run-batch" "batch-1" "read-1" 'read-only)
     (che-run-intervention-test--mutate #'che-run-intervention-finish-tool-call
      session "run-batch" "batch-1" "read-1" 'succeeded
      (propertize "contents" 'face 'bold)
      :execution-id "execution-read")
     (che-run-intervention-test--mutate #'che-run-intervention-finish-tool-call
      session "run-batch" "batch-1" "write-1" 'failed "permission denied")
     (setq batch
           (che-run-intervention-current-tool-batch session "run-batch"))
     (let ((stored (append (alist-get 'calls batch) nil)))
       (should (equal '(succeeded failed)
                      (mapcar (lambda (entry)
                                (intern (alist-get 'status entry)))
                              stored)))
       (should (equal "execution-read"
                      (alist-get 'executionId (nth 0 stored))))
       (should (equal '("contents" "permission denied")
                      (mapcar (lambda (entry) (alist-get 'result entry))
                              stored)))
       (should-not
        (text-properties-at 0 (alist-get 'result (nth 0 stored)))))
     (let ((continuation
            (che-run-intervention-reconstruct-continuation
             session "run-batch")))
       (should (plist-get continuation :ready))
       (should-not (plist-get continuation :pending-calls))
       (should (equal '("contents" "permission denied")
                      (plist-get continuation :tool-results)))
       (should (equal '(nil t)
                      (plist-get continuation :tool-failures)))))))

(ert-deftest che-run-intervention-restores-tool-artifacts-with-exact-owner ()
  "A completed artifact survives batch persistence and restart reconstruction."
  (che-test-with-temp-dir
   (let* ((che-attachment-directory (expand-file-name "attachments/" temp-dir))
          (session (che-run-intervention-test--session))
          (session-id (che-session-id session))
          (run-id "run-artifact")
          (call-id "call-artifact")
          (call `(:id ,call-id :name "render_report" :arguments nil))
          (response-ref
           (che-run-intervention-persist-response
            session run-id 1 "response-artifact" "request-artifact"
            'kimi-code "k3-256k"
            (list :content "" :finish-reason "tool_calls"
                  :tool-calls (list call))))
          (part
           (che-content-attach-artifact
            "artifact body" "report.txt" "text/plain"
            (che-content-artifact-provenance-create
             'tool session-id run-id call-id))))
     (che-run-intervention-test--mutate #'che-run-intervention-open session run-id)
     (che-run-intervention-test--mutate #'che-run-intervention-plan-tool-batch
      session run-id "batch-artifact" response-ref 1
      (list (list :call call :idempotency 'read-only)))
     (che-run-intervention-test--mutate #'che-run-intervention-finish-tool-call
      session run-id "batch-artifact" call-id 'succeeded "saved"
      :content-parts (list part))
     (setq session (che-session-load session-id))
     (let* ((continuation
             (che-run-intervention-reconstruct-continuation session run-id))
            (restored (car (plist-get continuation :tool-content-parts))))
       (should (plist-get continuation :ready))
       (should (equal '("saved")
                      (plist-get continuation :tool-results)))
       (should (= 1 (length restored)))
       (should (equal (che-content-part-attachment-id part)
                      (che-content-part-attachment-id (car restored))))
       (should
        (equal call-id
               (alist-get
                'toolCallId
                (alist-get 'provenance
                           (che-content-part-metadata (car restored))))))))))

(ert-deftest che-run-intervention-restart-never-replays-unknown-effects ()
  "Restart classifies unresolved calls without returning them as executable."
  (che-test-with-temp-dir
   (let* ((session (che-run-intervention-test--session))
          (calls
           '((:id "read-running" :name "files_read"
              :arguments (("path" . "README.md")))
             (:id "write-running" :name "shell_execute"
              :arguments (("command" . "publish")))
             (:id "not-started" :name "vcs_query"
              :arguments (("operation" . "status")))))
          (response-ref
           (che-run-intervention-persist-response
            session "run-restart-batch" 2 "response-restart-batch"
            "request-restart" 'kimi-code "k3-256k"
            (list :content "" :finish-reason "tool_calls"
                  :tool-calls calls))))
     (che-run-intervention-test--mutate #'che-run-intervention-open session "run-restart-batch")
     (che-run-intervention-test--mutate #'che-run-intervention-plan-tool-batch
      session "run-restart-batch" "batch-restart" response-ref 2
      (list (list :call (nth 0 calls) :idempotency 'read-only)
            (list :call (nth 1 calls) :idempotency 'non-idempotent)
            (list :call (nth 2 calls) :idempotency 'read-only)))
     (che-run-intervention-test--mutate #'che-run-intervention-start-tool-call
      session "run-restart-batch" "batch-restart"
      "read-running" 'read-only)
     (che-run-intervention-test--mutate #'che-run-intervention-start-tool-call
      session "run-restart-batch" "batch-restart"
      "write-running" 'non-idempotent)
     (let ((same-runtime (che-session-load (che-session-id session))))
       (should
        (equal '(running running planned)
               (mapcar
                (lambda (entry) (intern (alist-get 'status entry)))
                (append
                 (alist-get
                  'calls
                  (che-run-intervention-current-tool-batch
                   same-runtime "run-restart-batch"))
                 nil)))))
     (let ((che-run-intervention-runtime-instance-id
            "runtime-after-restart"))
       (setq session (che-session-load (che-session-id session)))
       (che-test-store-wait
        (lambda ()
          (equal che-run-intervention-runtime-instance-id
                 (che-run-intervention-runtime-instance-id
                  (che-run-intervention-current session "run-restart-batch"))))))
     (let* ((record
             (che-run-intervention-current session "run-restart-batch"))
            (batch (che-run-intervention-current-tool-batch
                    session "run-restart-batch"))
            (stored (append (alist-get 'calls batch) nil))
            (continuation
             (che-run-intervention-reconstruct-continuation
              session "run-restart-batch")))
       (should (eq 'paused (che-run-intervention-state record)))
       (should (eq 'reconcile-effects
                   (che-run-intervention-next-action record)))
       (should
        (equal '(unknown-after-restart unknown-after-restart planned)
               (mapcar (lambda (entry)
                         (intern (alist-get 'status entry)))
                       stored)))
       (should
        (equal '(observe-before-retry needs-attention nil)
               (mapcar (lambda (entry)
                         (when-let ((value
                                    (alist-get 'restartDisposition entry)))
                           (intern value)))
                       stored)))
       (should-not (plist-get continuation :ready))
       (should (equal '("not-started")
                      (mapcar (lambda (call) (plist-get call :id))
                              (plist-get continuation :pending-calls))))
       (should (equal '("read-running" "write-running")
                      (mapcar (lambda (entry) (plist-get entry :call-id))
                              (plist-get continuation :unknown-calls))))))))

(ert-deftest che-run-intervention-reconciliation-requires-observation-or-renewal ()
  "An unknown attempt becomes planned only through explicit safe evidence."
  (che-test-with-temp-dir
   (let* ((session (che-run-intervention-test--session))
          (calls
           '((:id "read" :name "files_read" :arguments (("path" . "a")))
             (:id "write" :name "shell_execute"
              :arguments (("command" . "publish")))))
          (response-ref
           (che-run-intervention-persist-response
            session "run-reconcile" 1 "response-reconcile" "request"
            'kimi-code "k3-256k"
            (list :content "" :finish-reason "tool_calls"
                  :tool-calls calls))))
     (che-run-intervention-test--mutate #'che-run-intervention-open session "run-reconcile")
     (che-run-intervention-test--mutate #'che-run-intervention-plan-tool-batch
      session "run-reconcile" "batch-reconcile" response-ref 1
      (list (list :call (nth 0 calls) :idempotency 'read-only)
            (list :call (nth 1 calls) :idempotency 'non-idempotent)))
     (che-run-intervention-test--mutate #'che-run-intervention-start-tool-call
      session "run-reconcile" "batch-reconcile" "read" 'read-only)
     (che-run-intervention-test--mutate #'che-run-intervention-start-tool-call
      session "run-reconcile" "batch-reconcile" "write" 'non-idempotent)
     (let ((che-run-intervention-runtime-instance-id
            "runtime-after-restart"))
       (che-run-intervention-test--settle
        session "run-reconcile"
        (che-run-intervention-recover-after-restart session)))
     (should-error
      (che-run-intervention-test--mutate #'che-run-intervention-reconcile-tool-call
       session "run-reconcile" "batch-reconcile" "read" 'retry))
     (che-run-intervention-test--mutate #'che-run-intervention-reconcile-tool-call
      session "run-reconcile" "batch-reconcile" "read" 'retry
      :postcondition 'absent)
     (should-error
      (che-run-intervention-test--mutate #'che-run-intervention-reconcile-tool-call
       session "run-reconcile" "batch-reconcile" "write" 'retry
       :postcondition 'absent))
     (che-run-intervention-test--mutate #'che-run-intervention-reconcile-tool-call
      session "run-reconcile" "batch-reconcile" "write" 'retry
      :postcondition 'absent :renewed-authorization t)
     (let ((continuation
            (che-run-intervention-reconstruct-continuation
             session "run-reconcile")))
       (should (plist-get continuation :ready))
       (should (equal '("read" "write")
                      (mapcar (lambda (call) (plist-get call :id))
                              (plist-get continuation :pending-calls))))))))

(ert-deftest che-run-intervention-refuses-tampered-tool-batch ()
  "A changed call identity cannot silently enter a restart continuation."
  (che-test-with-temp-dir
   (let* ((session (che-run-intervention-test--session))
          (call '(:id "call" :name "files_read"
                  :arguments (("path" . "README.md"))))
          (response-ref
           (che-run-intervention-persist-response
            session "run-tamper" 1 "response-tamper" "request"
            'kimi-code "k3-256k"
            (list :content "" :finish-reason "tool_calls"
                  :tool-calls (list call)))))
     (che-run-intervention-test--mutate #'che-run-intervention-open session "run-tamper")
     (che-run-intervention-test--mutate #'che-run-intervention-plan-tool-batch
      session "run-tamper" "batch-tamper" response-ref 1
      (list (list :call call :idempotency 'read-only)))
     (let* ((raw (che-session-metadata-get session 'runInterventions))
            (record (aref raw 0))
            (batch (alist-get 'toolBatch record))
            (stored-call (aref (alist-get 'calls batch) 0)))
       (setcdr (assq 'name stored-call) "shell_execute")
       (should-error (che-run-intervention-current session "run-tamper")
                     :type 'che-run-intervention-invalid)))))

(ert-deftest che-run-intervention-load-isolates-invalid-current-state ()
  "Invalid run control fails closed without taking down Session loading."
  (che-test-with-temp-dir
   (let* ((che-session-directory temp-dir)
          (che-session-auto-save nil)
          (session (che-run-intervention-test--session)))
     (che-session-add-message
      session (make-che-message :id "kept" :role :user :content "keep"))
     (che-session-metadata-set session 'runInterventions "invalid")
     (che-session-save session)
     (let* ((loaded (che-session-load (che-session-id session)))
            (recovery-error
             (che-session-metadata-get
              loaded 'runInterventionRecoveryError)))
       (should loaded)
       (should (equal '("kept")
                      (mapcar #'che-message-id
                              (che-session-messages loaded))))
       (should (equal "invalid"
                      (che-session-metadata-get
                       loaded 'runInterventions)))
       (should (equal "invalid-current-state"
                      (alist-get 'kind recovery-error)))
       (should-error (che-run-intervention-list loaded)
                     :type 'che-run-intervention-invalid)))))

(ert-deftest che-run-intervention-async-callback-dispatches-continuation-once ()
  "Async boundary callback invokes continuation exactly once after observer."
  (che-test-with-temp-dir
   (let* ((session (che-run-intervention-test--session))
          (record (che-run-intervention-test--mutate #'che-run-intervention-open session "run-async"))
          continuation-count
          continuation-state)
     (che-run-intervention-test--mutate #'che-run-intervention-reach-boundary
      session "run-async" 1 'response-ready 'response-persisted-before-parse
      "boundary-async" :response-ref "response-1" :next-action 'parse-response
      :agent-continuation
      (lambda (committed-record)
        (setq continuation-count (if continuation-count
                                      (1+ continuation-count)
                                    1))
        (setq continuation-state (che-run-intervention-state committed-record))))
     (should (= 1 continuation-count))
     (should (eq 'running continuation-state))
     (setq record (che-run-intervention-current session "run-async"))
     (should (eq 'running (che-run-intervention-state record)))
     (should (= 2 (che-run-intervention-revision record))))))

(ert-deftest che-run-intervention-pause-before-callback-retains-continuation ()
  "Paused publication reports state; resume has its own committed continuation."
  (che-test-with-temp-dir
   (let* ((session (che-run-intervention-test--session))
          (record (che-run-intervention-test--mutate #'che-run-intervention-open session "run-pause-async"))
          continuation-count
          continuation-state
          (resume-count 0))
     (setq record
           (che-run-intervention-test--mutate #'che-run-intervention-request
            session "run-pause-async" 1 'pause "operation-pause"))
     (should (eq 'pause-pending (che-run-intervention-state record)))
     (che-run-intervention-test--mutate #'che-run-intervention-reach-boundary
      session "run-pause-async" 2 'response-ready
      'response-persisted-before-parse "boundary-async"
      :response-ref "response-2" :next-action 'parse-response
      :agent-continuation
      (lambda (committed-record)
        (setq continuation-count (if continuation-count
                                      (1+ continuation-count)
                                    1))
        (setq continuation-state (che-run-intervention-state committed-record))))
     ;; Publication reports the paused fact without granting execution authority.
     (should (= 1 continuation-count))
     (should (eq 'paused continuation-state))
     (should (zerop resume-count))
     (setq record (che-run-intervention-current session "run-pause-async"))
     (should (eq 'paused (che-run-intervention-state record)))
     (should (eq 'resume-or-stop (che-run-intervention-next-action record)))
     ;; Resume reports only its own committed running revision.
     (setq record
           (che-run-intervention-test--mutate #'che-run-intervention-request
            session "run-pause-async" 3 'resume "operation-resume"
            :committed-continuation
            (lambda (committed-record)
              (cl-incf resume-count)
              (should (eq 'running (che-run-intervention-state committed-record))))))
     (should (= 1 continuation-count))
     (should (= 1 resume-count))
     (should (eq 'paused continuation-state))
     (setq record (che-run-intervention-current session "run-pause-async"))
     (should (eq 'running (che-run-intervention-state record)))
     (should (= 4 (che-run-intervention-revision record))))))

(ert-deftest che-run-intervention-duplicate-boundary-no-duplicate-continuation ()
  "Duplicate boundary call does not invoke continuation twice."
  (che-test-with-temp-dir
   (let* ((session (che-run-intervention-test--session))
          (record (che-run-intervention-test--mutate #'che-run-intervention-open session "run-dup"))
          continuation-count)
     (che-run-intervention-test--mutate #'che-run-intervention-reach-boundary
      session "run-dup" 1 'tool-batch 'tool-wave-complete "boundary-1"
      :tool-batch-id "batch-1" :next-action 'prepare-next-request
      :agent-continuation
      (lambda (_committed-record)
        (setq continuation-count (if continuation-count
                                      (1+ continuation-count)
                                    1))))
     (should (= 1 continuation-count))
     ;; Duplicate call with same revision
     (should-not (che-run-intervention-reach-boundary
      session "run-dup" 1 'tool-batch 'tool-wave-complete "boundary-1"
      :tool-batch-id "batch-1" :next-action 'prepare-next-request
      :agent-continuation
      (lambda (_committed-record)
        (setq continuation-count (1+ continuation-count)))))
     ;; Still only one continuation invocation
     (should (= 1 continuation-count))
     (setq record (che-run-intervention-current session "run-dup"))
     (should (= 2 (che-run-intervention-revision record))))))

(ert-deftest che-run-intervention-next-model-after-cleared-completed-batch ()
  "Cold restoration requests the next model without replaying completed calls."
  (dolist (action '(dispatch-model prepare-next-request))
    (che-test-with-temp-dir
     (let* ((session (che-run-intervention-test--session))
            (run-id "run-next-model")
            (call '(:id "write-1" :name "files_write"
                    :arguments (("path" . "notes.txt") ("content" . "saved"))))
            (ref (che-run-intervention-persist-response
                  session run-id 1 "response-next" "request-next"
                  'kimi-code "k3-256k"
                  (list :content "" :finish-reason "tool_calls"
                        :tool-calls (list call)))))
       (che-run-intervention-test--mutate #'che-run-intervention-open session run-id)
       (che-run-intervention-test--mutate #'che-run-intervention-plan-tool-batch
        session run-id "batch-next" ref 1
        (list (list :call call :idempotency 'non-idempotent)))
       (che-run-intervention-test--mutate #'che-run-intervention-finish-tool-call
        session run-id "batch-next" "write-1" 'succeeded "saved")
       (che-run-intervention-test--mutate #'che-run-intervention-reach-boundary
        session run-id
        (che-run-intervention-revision (che-run-intervention-current session run-id))
        'next-request 'before-model-request "boundary-next"
        :next-action action)
       (let ((handle (che-run-intervention-clear-response session ref)))
         (che-test-store-wait (lambda () (che-session-store-handle-done-p handle)))
         (should (che-session-store-handle-committed-p handle)))
       (setq session (che-session-load (che-session-id session)))
       (let ((plan (che-run-intervention-reconstruct-continuation session run-id)))
         (should (plist-get plan :ready))
         (should (eq action (plist-get plan :action)))
         (should-not (plist-get plan :response))
         (should-not (plist-get plan :batch-id))
         (should-not (plist-get plan :pending-calls))
         (should-not (plist-get plan :tool-results)))
       (should (equal "completed"
                      (alist-get 'state
                                 (che-run-intervention-current-tool-batch session run-id))))))))

(ert-deftest che-run-intervention-next-model-refuses-unfinished-batch ()
  "An available response cannot authorize dispatch past unfinished effects."
  (che-test-with-temp-dir
   (let* ((session (che-run-intervention-test--session))
          (run-id "run-unfinished")
          (call '(:id "write-1" :name "files_write" :arguments nil))
          (ref (che-run-intervention-persist-response
                session run-id 1 "response-unfinished" "request-unfinished"
                'kimi-code "k3-256k"
                (list :content "" :finish-reason "tool_calls" :tool-calls (list call)))))
     (che-run-intervention-test--mutate #'che-run-intervention-open session run-id)
     (che-run-intervention-test--mutate #'che-run-intervention-plan-tool-batch
      session run-id "batch-unfinished" ref 1
      (list (list :call call :idempotency 'non-idempotent)))
     (che-run-intervention-test--mutate #'che-run-intervention-reach-boundary
      session run-id
      (che-run-intervention-revision (che-run-intervention-current session run-id))
      'next-request 'before-model-request "boundary-unfinished"
      :response-ref ref :next-action 'dispatch-model)
     (setq session (che-session-load (che-session-id session)))
     (should-error (che-run-intervention-reconstruct-continuation session run-id)
                   :type 'che-run-intervention-invalid))))

(provide 'test-che-run-intervention)
;;; test-che-run-intervention.el ends here
