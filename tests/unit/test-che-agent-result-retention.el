;;; test-che-agent-result-retention.el --- Durable tool payload contract -*- lexical-binding: t -*-
(require 'ert)
(require 'test-helper)
(require 'che-agent)
(require 'che-test-session-read-helpers)

(ert-deftest che-agent-result-retention-production-context-cold-roundtrip ()
  "The actual Agent producer and owned cold reader share one result contract."
  (che-test-with-temp-dir
   (che-test-read-isolated
    (let* ((session (che-session-create "Result retention" 'kimi-code "k3-256k"))
           (message (make-che-message :id "request-retention" :role :user :content "work"))
           (text (concat (make-string 40000 ?中) "\0 tail  "))
           run store restored admission context ref checkpointed dispatched)
      (che-session-add-message session message)
      (unwind-protect
          (cl-letf (((symbol-function 'che-model-request-events)
                     (lambda (&rest _) (setq dispatched t) "no-paid-model")))
            (setq run (che-agent-start
                       (list :provider 'kimi-code :model "k3-256k" :session session
                             :messages (list message))))
            (che-test-read-wait (lambda () dispatched))
            (che-agent--remember-tool-history
             run (cl-loop for i below 4 collect (list :id (format "call-%d" i)
                                                    :name "lookup" :arguments nil))
             (list text nil "" text))
            (setq context (che-agent--execution-context run)
                  ref (aref (che-run-intervention-execution-context-get context 'toolResults) 0))
            (should (listp ref))
            (should (= 4 (length ref)))
            (should (equal (che-run-intervention-execution-context-get ref 'sha256) (secure-hash 'sha256 (encode-coding-string text 'utf-8-unix))))
            (should (< (string-bytes (json-encode (che-run-intervention-execution-context-get context 'toolResults))) 1024))
            (should (equal (json-encode context) (json-encode (che-agent--execution-context run))))
            (should (che-run-intervention-execution-context-valid-p
                     context (che-session-id session) (che-agent-run-state-run-id run)
                     (che-agent-run-state-task-id run)))
            (dolist (key '("sessionId" "runId" "sha256" "bytes"))
              (let* ((bad (che-run-intervention--deep-copy context))
                     (bad-ref (aref (che-run-intervention-execution-context-get bad 'toolResults) 0)))
                (setcdr (assoc key bad-ref) (if (equal key "bytes") -1 "foreign"))
                (should-not (che-run-intervention-execution-context-valid-p
                             (che-run-intervention-seal-execution-context bad)
                             (che-session-id session) (che-agent-run-state-run-id run)
                             (che-agent-run-state-task-id run)))))
            (let ((bad (che-run-intervention--deep-copy context)))
              (setcdr (assoc "toolResults" bad) ["inline is not a descriptor"])
              (should-not (che-run-intervention-execution-context-valid-p
                           (che-run-intervention-seal-execution-context bad)
                           (che-session-id session) (che-agent-run-state-run-id run)
                           (che-agent-run-state-task-id run))))
            (che-agent--persist-execution-context run (lambda () (setq checkpointed t)))
            (che-test-read-wait (lambda () checkpointed))
            (should (= 2 (hash-table-count (che-session-result-values session))))
            (should-not (che-session-result-values (che-session--detached-session session)))
            (setq store (che-session-storage session))
            (let* ((id (che-session-id session))
                   (file (che-session-store-journal-path che-session-directory id))
                   (expectation (append (che-test-read-captured
                                        file (che-session-store-revision store)
                                        (che-agent-run-state-run-id run))
                                       (list :task-id (che-agent-run-state-task-id run)))))
              (che-test-read-close store)
              (setq store nil che-session-store--acknowledged (make-hash-table :test #'equal))
              (setq admission (che-test-read-admit id che-session-directory expectation)
                    store (car admission))
              (should (plist-get (cdr admission) :complete))
              (let* ((construction (plist-get (cdr admission) :construction))
                     (cold (plist-get construction :session))
                     (record (che-run-intervention-current cold (che-agent-run-state-run-id run))))
                (setq restored (che-agent--run-create
                                :provider 'kimi-code :model "k3-256k" :session cold
                                :run-id (che-agent-run-state-run-id run) :transport 'stream))
                (che-agent--restore-execution-context restored (che-run-intervention-execution-context record))
                (should (equal (che-agent-run-state-tool-results restored) (list text nil "" text)))
                (should (equal (json-encode context) (json-encode (che-run-intervention--json-value (che-run-intervention-execution-context record))))))))
        ;; No model/tool cancellation effect is needed for the fake transport.
        (when run
          (setf (che-agent-run-state-done run) t)
          (che-run-intervention-unregister-runtime session (che-agent-run-state-run-id run) run))
        (che-test-read-close store))))))

(ert-deftest che-agent-result-retention-reuses-payloads-and-releases-old-values ()
  "Repeated contexts reuse payloads; the private lookup follows the eight-slot window."
  (che-test-with-temp-dir
   (che-test-read-isolated
    (let* ((session (che-session-create "Bounded values" 'default))
           (store (che-session-storage session))
           (run (che-agent--run-create :session session :run-id "retention-run"))
           (admit (symbol-function 'che-session-store-admit-result))
           (producers 0))
      (unwind-protect
          (cl-letf (((symbol-function 'che-session-store-admit-result)
                     (lambda (&rest args) (cl-incf producers) (apply admit args))))
            (dotimes (i 14)
              (che-agent--remember-tool-history
               run (list (list :id (format "call-%d" i) :name "lookup"))
               (list (format "value-%d" i)))
              (che-agent--retained-tool-results run)
              (che-test-read-wait (lambda () (zerop (che-session-store-pending store)))))
            (should (= 14 producers))
            (should (= 8 (hash-table-count (che-session-result-values session))))
            (dotimes (_i 3) (che-agent--retained-tool-results run))
            (should (= 14 producers))
            (che-agent--release-result-values run)
            (should (zerop (hash-table-count (che-session-result-values session)))))
        (che-test-read-close store))))))

(ert-deftest che-agent-result-retention-refused-producer-has-no-reference ()
  "A refused payload does not become a durable reference or a runtime value."
  (che-test-with-temp-dir
   (che-test-read-isolated
    (let* ((session (che-session-create "Refused values" 'default))
           (store (che-session-storage session))
           (run (che-agent--run-create :session session :run-id "refused-run" :tool-results '("result"))))
      (unwind-protect
          (cl-letf (((symbol-function 'che-session-store-admit-result) (lambda (&rest _) nil)))
            (should-error (che-agent--retained-tool-results run))
            (should-not (che-agent-run-state-tool-result-references run))
            (should-not (che-session-result-values session)))
        (che-test-read-close store))))))

(provide 'test-che-agent-result-retention)
