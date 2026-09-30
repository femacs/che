;;; test-che-event.el --- Runtime lifecycle event contract -*- lexical-binding: t; -*-

;;; Code:

(require 'ert)
(require 'test-helper)
(require 'che-event)

(defmacro che-event-test-with-wire (&rest body)
  "Run BODY with isolated event persistence state."
  `(che-test-with-temp-dir
    (let ((che-session-wire--sequences (make-hash-table :test 'equal))
          (che-session-wire--sizes (make-hash-table :test 'equal))
          (che-session-wire-enabled t)
          (che-event-observer-functions nil)
          (che-event-blocker-functions nil)
          (che-event--id-sequence 0))
      ,@body)))

(ert-deftest che-event-contract-generates-identity-and-provenance ()
  "A published event has stable identity and durable provenance."
  (che-event-test-with-wire
   (let* ((seen nil)
          (event (che-event-create
                  :type 'turn-start
                  :session-id "session-1"
                  :turn-id 3
                  :source 'agent
                  :payload '((step . 2)))))
     (che-event-add-observer (lambda (item) (setq seen item)))
     (should (equal 'observe (plist-get (che-event-publish event) :decision)))
     (should (eq event seen))
     (should (string-prefix-p "event-" (che-event-id event)))
     (should (integerp (che-event-timestamp-ms event)))
     (let ((record (car (che-session-wire-read "session-1"))))
       (should (equal (che-event-id event) (alist-get 'event_id record)))
       (should-not (assq 'event_schema_version record))
       (should (equal "agent" (alist-get 'source record)))
       (should (equal 3 (alist-get 'turn_id record)))
       (should (equal "observe" (alist-get 'event_decision record)))))))

(ert-deftest che-event-observers-run-in-registration-order-and-cannot-break-publish ()
  "Observer failures are diagnostic and later observers still run."
  (let ((che-event-observer-functions nil)
        (order nil)
        (che-log-enabled nil))
    (che-event-add-observer
     (lambda (_event) (push 'first order) (error "observer failed")))
    (che-event-add-observer (lambda (_event) (push 'second order)))
    (should
     (equal 'observe
            (plist-get
             (che-event-publish (che-event-create :type 'turn-start))
             :decision)))
    (should (equal '(first second) (nreverse order)))))

(ert-deftest che-event-nonblocking-events-never-run-blockers ()
  "Only declared blocking types consult synchronous policy."
  (let ((che-event-blocker-functions
         (list (lambda (_event) (error "must not run"))))
        (che-event-blocking-types '(pre-tool)))
    (should
     (equal 'observe
            (plist-get
             (che-event-publish (che-event-create :type 'turn-start))
             :decision)))))

(ert-deftest che-event-blockers-can-modify-then-block-in-order ()
  "A later blocker sees modifications made by an earlier blocker."
  (let ((che-event-blocking-types '(pre-tool))
        (che-event-blocker-functions nil)
        (event (che-event-create
                :type 'pre-tool
                :payload '((tool . "shell") (command . "old"))
                :subject '(:command "old"))))
    (che-event-add-blocker
     (lambda (_event)
       '(:decision modify
         :payload ((tool . "shell") (command . "checked"))
         :subject (:command "checked"))))
    (che-event-add-blocker
     (lambda (item)
       (when (equal "checked" (alist-get 'command (che-event-payload item)))
         '(:decision block :reason "policy refused the checked command"))))
    (let ((outcome (che-event-publish event)))
      (should-not (che-event-allowed-p outcome))
      (should (equal "policy refused the checked command"
                     (plist-get outcome :reason)))
      (should (equal "checked"
                     (alist-get 'command (che-event-payload event))))
      (should (equal "checked"
                     (plist-get (che-event-subject event) :command))))))

(ert-deftest che-event-live-subject-never-reaches-the-wire ()
  "Runtime objects are available to policy but absent from persistence."
  (che-event-test-with-wire
   (let ((che-event-blocking-types '(pre-tool))
         (che-event-blocker-functions nil)
         (secret-object (list :command (make-string 5000 ?x))))
     (che-event-add-blocker
      (lambda (event)
        (should (eq secret-object (che-event-subject event)))
        nil))
     (che-event-publish
      (che-event-create
       :type 'pre-tool
       :session-id "session-private"
       :payload '((tool . "shell"))
       :subject secret-object))
     (let ((encoded
            (json-encode
             (car (che-session-wire-read "session-private")))))
       (should-not (string-match-p (make-string 100 ?x) encoded))))))

(ert-deftest che-event-security-blocker-errors-fail-closed ()
  "A broken security blocker cannot turn into permission."
  (let ((che-event-blocking-types '(pre-tool))
        (che-event-failure-policies '((pre-tool . fail-closed)))
        (che-event-blocker-functions
         (list (lambda (_event) (error "policy unavailable")))))
    (let ((outcome
           (che-event-publish
            (che-event-create :type 'pre-tool))))
      (should-not (che-event-allowed-p outcome))
      (should (eq 'error (plist-get outcome :failure)))
      (should (string-match-p "policy unavailable"
                              (plist-get outcome :reason))))))

(ert-deftest che-event-invalid-security-modifications-fail-closed-and-roll-back ()
  "Malformed policy replacements cannot corrupt or authorize an event."
  (let* ((original '((tool . "shell")))
         (event (che-event-create :type 'pre-tool :payload original))
         (che-event-blocking-types '(pre-tool))
         (che-event-failure-policies '((pre-tool . fail-closed)))
         (che-event-blocker-functions
          (list (lambda (_event)
                  '(:decision modify :payload "not-an-alist")))))
    (let ((outcome (che-event-publish event)))
      (should-not (che-event-allowed-p outcome))
      (should (eq 'invalid-modification (plist-get outcome :failure)))
      (should (eq original (che-event-payload event))))))

(ert-deftest che-event-producer-context-cannot-spoof-runtime-metadata ()
  "Only the runtime may write event identity and decision envelope fields."
  (che-event-test-with-wire
   (let ((event (che-event-create
                 :type 'turn-start
                 :session-id "session-reserved"
                 :source 'agent
                 :context '((event_id . "forged")
                            (event_decision . "block")
                            (extension . "kept")))))
     (che-event-publish event)
     (let ((record (car (che-session-wire-read "session-reserved"))))
       (should (equal (che-event-id event) (alist-get 'event_id record)))
       (should (equal "observe" (alist-get 'event_decision record)))
       (should (equal "kept" (alist-get 'extension record)))
       (should (= 1 (length (seq-filter
                             (lambda (entry) (eq (car entry) 'event_id))
                             record))))))))

(ert-deftest che-event-notification-policy-errors-fail-open-and-are-audited ()
  "A fail-open hook failure is visible without blocking the action."
  (che-event-test-with-wire
   (let ((che-event-blocking-types '(user-prompt-submitted))
         (che-event-failure-policies nil)
         (che-event-blocker-functions
          (list (lambda (_event) 'not-a-valid-result))))
     (let ((outcome
            (che-event-publish
             (che-event-create
              :type 'user-prompt-submitted
              :session-id "session-2"))))
       (should (che-event-allowed-p outcome))
       (should (eq 'invalid-result
                   (plist-get (car (plist-get outcome :failures)) :failure)))
       (let* ((record (car (che-session-wire-read "session-2")))
              (failures (alist-get 'event_failures record)))
         (should (equal "allow" (alist-get 'event_decision record)))
         (should (equal "invalid-result"
                        (alist-get 'failure (car failures)))))))))

(ert-deftest che-event-security-blocker-timeouts-fail-closed ()
  "A security blocker that does not answer within its budget blocks."
  (let ((che-event-blocking-types '(pre-tool))
        (che-event-failure-policies '((pre-tool . fail-closed)))
        (che-event-blocker-timeout 0.001)
        (che-event-blocker-functions
         (list (lambda (_event) (sleep-for 0.05) nil))))
    (let ((outcome
           (che-event-publish (che-event-create :type 'pre-tool))))
      (should-not (che-event-allowed-p outcome))
      (should (eq 'timeout (plist-get outcome :failure))))))

(provide 'test-che-event)
;;; test-che-event.el ends here

(ert-deftest che-event-live-session-is-explicit-scoped-and-not-persisted ()
  "Live ownership is explicit and nested publication cannot inherit it."
  (che-event-test-with-wire
   (let* ((session (che-session-create "Private live owner" 'test-model))
          (id (che-session-id session))
          (observed nil) (nested-seen nil))
     (setq che-event-observer-functions
           (list (lambda (event)
                   (if (eq (che-event-type event) 'turn-start)
                       (progn
                         (setq observed (che-event-live-session event))
                         (che-event-emit 'task-updated :session-id id)
                         (should (eq session (che-event-live-session event))))
                     (setq nested-seen (che-event-live-session event))))))
     (che-event-emit 'turn-start :session-id id :session session)
     (should (eq session observed))
     (should-not nested-seen)
     (should-not (che-event-live-session
                  (che-event-create :type 'turn-start :session-id id)))
     (should-not (string-match-p
                  "Private live owner" (json-encode (che-session-wire-read id))))
     (let ((before (length (che-session-wire-read id))))
       (should-error (che-event-emit 'turn-start :session-id "different-owner"
                                     :session session))
       (should (= before (length (che-session-wire-read id))))
       (should-not (che-session-wire-read "different-owner"))))))
