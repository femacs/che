;;; test-che-agent-publication-control.el --- Control under publication -*- lexical-binding: t -*-
(require 'ert)
(require 'che-agent)
(require 'che-session-publication-seal)

(defun che-test-control-delay-check (checker pending)
  "Delay starting CHECKER while the real owned writer retains its ACK gate."
  (lambda (value handle done)
    (let (cleanup closed)
      (setcar pending
              (lambda ()
                (unless closed
                  (setq cleanup (funcall checker value handle done)))))
      (setcdr pending (lambda () (unless closed (funcall done 'refused))))
      (lambda ()
        (setq closed t)
        (when cleanup (funcall cleanup))))))

(ert-deftest che-agent-publication-busy-pause-is-admitted-before-continuation ()
  (che-test-with-temp-dir
   (let* ((session (che-session-create "busy pause" 'kimi-code "k3-256k"))
          (create (symbol-function 'che-session-publication-seal-check))
          (seal-create (symbol-function 'che-session-publication-seal-create))
          (wire (make-hash-table :test #'eql))
          (pending (list nil)) receiver run pause-confirmed
          (requests 0) handle ordinary-state controls)
     (cl-letf (((symbol-function 'che-session-publication-seal-create)
                (lambda (seal bytes)
                  (puthash (plist-get seal :base-revision)
                           (list (plist-get seal :kind) (copy-sequence bytes)) wire)
                  (funcall seal-create seal bytes)))
               ((symbol-function 'che-model-request-events)
                (lambda (_provider _messages callback _options)
                  (cl-incf requests) (setq receiver callback) (lambda () nil))))
       (setq run (che-agent-start (list :provider 'kimi-code :model "k3-256k"
                                        :session session :messages (list (che-agent-test--user-message)))))
       (che-test-store-wait (lambda () receiver))
       (cl-letf (((symbol-function 'che-session-publication-seal-check)
                  (lambda (operation)
                    (che-test-control-delay-check (funcall create operation) pending))))
         (setq handle
               (che-session-set-metadata-async
                session 'localProbe 1
                (lambda (_value _handle)
                  (setq ordinary-state
                        (che-run-intervention-state
                         (che-run-intervention--require-prepared
                          session (che-agent-run-state-run-id run)))))))
         (che-test-store-wait (lambda () (car pending)))
         (should (che-session-store-publication (che-session-storage session)))
         (should (eq 'pending-publication
                     (che-agent-pause run "busy-pause"
                                      (lambda (_record) (push 'pause-first controls)))))
         (should-not (che-agent-pause run "busy-pause"))
         (should (eq 'pending-publication
                     (che-agent-resume run "busy-resume" (lambda (_record) (push 'resume controls)))))
         (should (eq 'pending-publication
                     (che-agent-pause run "busy-pause-again"
                                      (lambda (_record) (push 'pause-last controls)
                                        (setq pause-confirmed t)))))
         (should-not (che-agent-pause run "busy-pause-again"))
         (should-not pause-confirmed)
         (funcall (car pending)))
       (che-test-store-wait (lambda () pause-confirmed))
       (should (che-session-store-handle-published-p handle))
       (should (eq ordinary-state 'pause-pending))
       (should (equal (reverse controls) '(pause-first resume pause-last)))
       (should (eq 'pause-pending (che-run-intervention-state
                                  (che-run-intervention-current session (che-agent-run-state-run-id run)))))
       (funcall receiver (che-model-event-create :type 'started :request-id "busy-pause-model"
                                                :provider 'kimi-code :model "k3-256k"))
       (funcall receiver (che-model-event-create :type 'completed :payload '(:result (:content "done"))))
       (che-test-store-wait (lambda () (eq (che-agent-run-state-phase run) 'paused)))
       (should (= requests 1))
       (should-not (che-agent-run-state-done run))
       (should (che-agent-stop run 'fixture-cleanup))
       (che-test-store-wait (lambda () (che-agent-run-state-done run)))
       (should (eq 'stopped (che-agent-run-state-status run)))
       (che-test-control-cold-state session run 'stopped wire)))))

(ert-deftest che-agent-publication-busy-stop-fences-and-persists-terminal-state ()
  (che-test-with-temp-dir
   (let* ((session (che-session-create "busy stop" 'kimi-code "k3-256k"))
          (create (symbol-function 'che-session-publication-seal-check))
          (seal-create (symbol-function 'che-session-publication-seal-create))
          (wire (make-hash-table :test #'eql))
          (pending (list nil)) receiver run confirmed
          (requests 0) (cancelled 0) handle)
     (cl-letf (((symbol-function 'che-session-publication-seal-create)
                (lambda (seal bytes)
                  (puthash (plist-get seal :base-revision)
                           (list (plist-get seal :kind) (copy-sequence bytes)) wire)
                  (funcall seal-create seal bytes)))
               ((symbol-function 'che-model-request-events)
                (lambda (_provider _messages callback _options)
                  (cl-incf requests) (setq receiver callback)
                  (lambda () (cl-incf cancelled)
                    (che-agent--finish run 'cancelled 'reentrant-cancel)))))
       (setq run (che-agent-start (list :provider 'kimi-code :model "k3-256k"
                                        :session session :messages (list (che-agent-test--user-message)))))
       (che-test-store-wait (lambda () receiver))
       (cl-letf (((symbol-function 'che-session-publication-seal-check)
                  (lambda (operation)
                    (che-test-control-delay-check (funcall create operation) pending))))
         (setq handle (che-session-set-metadata-async session 'localProbe 1))
         (che-test-store-wait (lambda () (car pending)))
         (should (che-agent-stop run 'user-force-stop "busy-stop"
                                 (lambda (_record) (setq confirmed t))))
         (should (che-agent-run-state-cancelled run))
         (should (eq 'closing (che-agent-run-state-status run)))
         (should-not (che-agent-run-state-done run))
         (should (= cancelled 1))
         (should-not (che-agent-stop run 'user-force-stop "busy-stop"))
         (should-not confirmed)
         (funcall (car pending)))
       (che-test-store-wait (lambda () (che-agent-run-state-done run)))
       (should (che-session-store-handle-published-p handle))
       (should confirmed)
       (should (= requests 1))
       (should (eq 'stopped (che-agent-run-state-status run)))
       (should (eq 'stopped (che-run-intervention-state
                            (che-run-intervention-current session (che-agent-run-state-run-id run)))))
       (funcall receiver (che-model-event-create :type 'completed :payload '(:result (:content "late"))))
       (should (= requests 1))
       (should (eq 'stopped (che-agent-run-state-status run)))
       (che-test-control-cold-state session run 'stopped wire)))))

(defun che-test-control-cold-state (session run expected-state wire)
  "Cold-read against independently frozen submissions with real ordered ACKs."
  (let* ((id (che-session-id session)) (root che-session-directory)
         (store (che-session-storage session))
         (revision (che-session-store-committed-revision store))
         source last-payload adopted)
    (dotimes (index revision)
      (let ((entry (gethash index wire)))
        (should entry)
        (setq last-payload (cadr entry)
              source (concat (unless (eq (car entry) 'replace-jsonl) source) last-payload))))
    (let* ((last-line (car (last (split-string (decode-coding-string last-payload 'utf-8-unix) "\n" t))))
           (state (json-parse-string last-line :object-type 'alist :null-object nil :false-object :json-false))
           (context (alist-get 'sessionStoreContext (alist-get 'metadata state)))
           (expectation (list :digest (secure-hash 'sha256 source) :bytes (length source) :revision revision
                              :run-id (alist-get 'runId context) :task-id (alist-get 'taskId context)
                              :profile (alist-get 'profileId context)
                              :capability-snapshot (alist-get 'capabilitySnapshotId context))))
      (unwind-protect
          (progn
            (che-test-store-close store)
            (let* ((outcome (che-test-store-admit id root expectation))
                   (restored (plist-get (plist-get (cdr outcome) :construction) :session)))
              (setq adopted (car outcome))
              (should (eq 'complete (plist-get (cdr outcome) :status)))
              (should (che-session-p restored))
              (should (= 1 (che-session-metadata-get restored 'localProbe)))
              (should (eq expected-state
                          (che-run-intervention-state
                           (che-run-intervention-current restored (che-agent-run-state-run-id run)))))
              (should (= revision (che-session-store-committed-revision adopted)))))
        (che-test-store-close adopted)))))

(ert-deftest che-agent-publication-busy-control-refusal-and-close-remain-failed ()
  (dolist (mode '(refuse close))
    (che-test-with-temp-dir
     (let* ((session (che-session-create "control refusal" 'kimi-code "k3-256k"))
            (create (symbol-function 'che-session-publication-seal-check))
            (pending (list nil)) receiver run handle confirmed store
            (requests 0) (cancelled 0))
       (cl-letf (((symbol-function 'che-model-request-events)
                  (lambda (_provider _messages callback _options)
                    (cl-incf requests) (setq receiver callback)
                    (lambda () (cl-incf cancelled)))))
         (setq run (che-agent-start (list :provider 'kimi-code :model "k3-256k" :session session
                                          :messages (list (che-agent-test--user-message)))))
         (che-test-store-wait (lambda () receiver))
         (setq store (che-session-storage session))
         (cl-letf (((symbol-function 'che-session-publication-seal-check)
                    (lambda (operation)
                      (che-test-control-delay-check (funcall create operation) pending))))
           (setq handle (che-session-set-metadata-async session 'localProbe 1))
           (che-test-store-wait (lambda () (car pending)))
           (should (eq 'pending-publication (che-agent-pause run "pause-before-refusal")))
           (should (che-agent-stop run 'user-force-stop "stop-before-refusal"
                                   (lambda (_record) (setq confirmed t))))
           (should (= cancelled 1))
           (pcase mode
             ('refuse (funcall (cdr pending)))
             ('close (che-session-store-close store))))
         (che-test-store-wait (lambda () (che-agent-run-state-done run)))
         (should (eq 'error (che-agent-run-state-status run)))
         (should-not confirmed)
         (should-not (che-session-store-handle-published-p handle))
         (should-not (che-agent-run-state-pending-controls run))
         (should (che-session-store-frozen-p store))
         (funcall (car pending))
         (funcall receiver (che-model-event-create :type 'completed :payload '(:result (:content "late"))))
         (should (= requests 1))
         (should (eq 'error (che-agent-run-state-status run))))))))

(ert-deftest che-session-control-publication-native-intents-are-ordered-and-bounded ()
  (che-test-with-temp-dir
   (let* ((session (che-session-create "ordered controls" 'gpt-4o))
          (create (symbol-function 'che-session-publication-seal-check))
          (pending (list nil)) events handle)
     (che-agent-test--settle-storage (che-session-save-async session))
     (cl-letf (((symbol-function 'che-session-publication-seal-check)
                (lambda (operation)
                  (che-test-control-delay-check (funcall create operation) pending))))
       (setq handle (che-session-set-metadata-async session 'localProbe 1
                                                    (lambda (&rest _) (push 'ordinary events))))
       (che-test-store-wait (lambda () (car pending)))
       (let* ((store (che-session-storage session))
              (deadline (che-session-store-publication-deadline store))
              (cancel (che-session-store--defer-control
                       store (lambda () (push 'cancelled events)) (lambda (_) (push 'refused events)))))
         (funcall cancel) (funcall cancel)
         (dotimes (index che-session-store-pending-limit)
           (let ((id index))
             (che-session-store--defer-control store (lambda () (push id events))
                                               (lambda (_) (push 'refused events)))))
         (should-error (che-session-store--defer-control store #'ignore #'ignore))
         (should (equal deadline (che-session-store-publication-deadline store)))
         (funcall (car pending))))
     (che-test-store-wait (lambda () (che-session-store-handle-done-p handle)))
     (should (che-session-store-handle-published-p handle))
     (should (equal (reverse events) (append (number-sequence 0 (1- che-session-store-pending-limit))
                                            '(ordinary)))))))

(ert-deftest che-agent-publication-busy-terminal-finish-waits-for-storage ()
  (che-test-with-temp-dir
   (let* ((session (che-session-create "busy terminal" 'kimi-code "k3-256k"))
          (create (symbol-function 'che-session-publication-seal-check))
          (pending (list nil)) receiver run)
     (cl-letf (((symbol-function 'che-model-request-events)
                (lambda (_provider _messages callback _options)
                  (setq receiver callback) (lambda () nil))))
       (setq run (che-agent-start (list :provider 'kimi-code :model "k3-256k" :session session
                                        :messages (list (che-agent-test--user-message)))))
       (che-test-store-wait (lambda () receiver))
       (cl-letf (((symbol-function 'che-session-publication-seal-check)
                  (lambda (operation)
                    (che-test-control-delay-check (funcall create operation) pending))))
         (che-session-set-metadata-async session 'localProbe 1)
         (che-test-store-wait (lambda () (car pending)))
         (should (eq 'pending-publication (che-agent--finish run 'error 'local-failure)))
         (should (eq 'closing (che-agent-run-state-status run)))
         (should-not (che-agent-run-state-done run))
         (funcall (car pending)))
       (che-test-store-wait (lambda () (che-agent-run-state-done run)))
       (should (eq 'error (che-agent-run-state-status run)))
       (should (eq 'local-failure (che-agent-run-state-reason run)))
       (should (eq 'closed (che-run-intervention-state
                           (che-run-intervention-current session (che-agent-run-state-run-id run)))))
       (funcall receiver (che-model-event-create :type 'completed :payload '(:result (:content "late"))))
       (should (eq 'local-failure (che-agent-run-state-reason run)))))))

(ert-deftest che-session-control-publication-admission-error-closes-all-dependents ()
  (che-test-with-temp-dir
   (let* ((session (che-session-create "control error" 'gpt-4o))
          (create (symbol-function 'che-session-publication-seal-check))
          (pending (list nil)) events handle target-store)
     (che-agent-test--settle-storage (che-session-save-async session))
     (setq target-store (che-session-storage session))
     (cl-letf (((symbol-function 'che-session-publication-seal-check)
                (lambda (operation)
                  (che-test-control-delay-check (funcall create operation) pending))))
       (setq handle (che-session-set-metadata-async session 'localProbe 1
                                                    (lambda (&rest _) (push 'ordinary events))))
       (che-test-store-wait (lambda () (car pending)))
       (let ((store (che-session-storage session)))
         (che-session-store--defer-control
          store (lambda () (error "fixture admission refusal"))
          (lambda (_) (push 'first-refusal events) (error "fixture observer failure")))
         (che-session-store--defer-control store (lambda () (push 'second-admitted events))
                                           (lambda (_) (push 'second-refusal events)))
         (funcall (car pending))))
     (che-test-store-wait (lambda () (che-session-store-handle-done-p handle)))
     (should (che-session-store-handle-committed-p handle))
     (should (che-session-store-handle-reason handle))
     (should (che-session-store-frozen-p target-store))
     (should (equal (reverse events) '(first-refusal second-refusal))))))

(ert-deftest che-session-control-publication-revoked-owner-closes-continuation ()
  (che-test-with-temp-dir
   (let* ((session (che-session-create "revoked controls" 'gpt-4o))
          (foreign (che-session-create "foreign controls" 'gpt-4o))
          (create (symbol-function 'che-session-publication-seal-check))
          (pending (list nil)) events handle foreign-writer)
     (che-agent-test--settle-storage (che-session-save-async session))
     (che-agent-test--settle-storage (che-session-save-async foreign))
     (setq foreign-writer (che-session-store-writer (che-session-storage foreign)))
     (cl-letf (((symbol-function 'che-session-publication-seal-check)
                (lambda (operation)
                  (che-test-control-delay-check (funcall create operation) pending))))
       (setq handle (che-session-set-metadata-async session 'localProbe 1
                                                    (lambda (&rest _) (push 'ordinary events))))
       (che-test-store-wait (lambda () (car pending)))
       (let ((store (che-session-storage session)))
         (che-session-store--defer-control store (lambda () (che-session-store-close store))
                                           (lambda (_) (push 'refused events)))
         (funcall (car pending))))
     (che-test-store-wait (lambda () (che-session-store-handle-done-p handle)))
     (should (che-session-store-handle-reason handle))
     (should (equal events '(refused)))
     (should (process-live-p (che-session-writer-process foreign-writer))))))

(ert-deftest che-agent-publication-busy-frozen-terminal-admission-settles-as-error ()
  (dolist (operation '(stop finish))
    (che-test-with-temp-dir
     (let* ((session (che-session-create "frozen terminal" 'kimi-code "k3-256k"))
            receiver run (cancelled 0))
       (cl-letf (((symbol-function 'che-model-request-events)
                  (lambda (_provider _messages callback _options)
                    (setq receiver callback) (lambda () (cl-incf cancelled)))))
         (setq run (che-agent-start (list :provider 'kimi-code :model "k3-256k" :session session
                                          :messages (list (che-agent-test--user-message)))))
         (che-test-store-wait (lambda () receiver))
         (che-session-store--freeze (che-session-storage session) "fixture unresolved commit")
         (pcase operation
           ('stop (che-agent-stop run 'user-force-stop))
           ('finish (che-agent--finish run 'error 'local-failure)))
         (should (che-agent-run-state-done run))
         (should (eq 'error (che-agent-run-state-status run)))
         (should (eq 'refused (plist-get (che-agent-run-state-reason run) :storage-status)))
         (should (= cancelled 1)))))))

(defun che-test-control-busy-incorporation (refuse)
  "Exercise native queued input while the owned ACK check is pending."
  (che-test-with-temp-dir
   (let* ((session (che-session-create "busy input" 'kimi-code "k3-256k"))
          (create (symbol-function 'che-session-publication-seal-check))
          (pending (list nil)) (requests 0) receiver run handle store
          (first (make-che-message :id "busy-input-first" :role :user :content "first"))
          (second (make-che-message :id "busy-input-second" :role :user :content "second")))
     (cl-letf (((symbol-function 'che-model-request-events)
                (lambda (_provider _messages callback _options)
                  (cl-incf requests) (setq receiver callback) (lambda () nil))))
       (setq run (che-agent-start (list :provider 'kimi-code :model "k3-256k"
                                        :session session :messages (list (che-agent-test--user-message)))))
       (che-test-store-wait (lambda () receiver))
       (setq store (che-session-storage session))
       (cl-letf (((symbol-function 'che-session-publication-seal-check)
                  (lambda (operation)
                    (che-test-control-delay-check (funcall create operation) pending))))
         (setq handle (che-session-set-metadata-async session 'localProbe 1))
         (che-test-store-wait (lambda () (car pending)))
         (should (eq first (che-agent-incorporate run first)))
         (should (eq second (che-agent-incorporate run second)))
         (should (= 2 (length (che-agent-run-state-incorporation-queue run))))
         (should (= requests 1))
         (should-not (che-session-store-handle-published-p handle))
         (if refuse (funcall (cdr pending)) (funcall (car pending))))
       (if refuse
           (progn
             (che-test-store-wait (lambda () (che-agent-run-state-done run)))
             (should (eq 'error (che-agent-run-state-status run)))
             (should (che-session-store-frozen-p store))
             (should-not (che-session-store-handle-published-p handle))
             (should (= requests 1)))
         (che-test-store-wait
          (lambda ()
            (= 2 (length
                  (append
                   (che-run-intervention-execution-context-get
                    (che-run-intervention-execution-context
                     (che-run-intervention-current session (che-agent-run-state-run-id run)))
                    'incorporationQueue) nil)))))
         (should (che-session-store-handle-published-p handle))
         (let ((queued (append
                        (che-run-intervention-execution-context-get
                         (che-run-intervention-execution-context
                          (che-run-intervention-current session (che-agent-run-state-run-id run)))
                         'incorporationQueue) nil)))
           (should (equal '("busy-input-second" "busy-input-first")
                          (mapcar (lambda (m) (che-run-intervention-execution-context-get m 'id)) queued))))
         (che-agent-stop run 'fixture-cleanup)
         (che-test-store-wait (lambda () (che-agent-run-state-done run))))))))

(ert-deftest che-agent-publication-busy-incorporation-persists-ordered-inputs ()
  (che-test-control-busy-incorporation nil))

(ert-deftest che-agent-publication-busy-incorporation-refusal-fences-dispatch ()
  (che-test-control-busy-incorporation t))
