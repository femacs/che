;;; test-che-agent-failure.el --- Failure breaker tests -*- lexical-binding: t -*-

(require 'ert)
(require 'test-helper)
(require 'che-agent-failure)

(defun che-agent-failure-test--tool ()
  "Return one stable forged tool for failure tests."
  (make-che-forged-tool
   :id 'demo-tool :name "Demo"
   :parameters '((:name "input" :type "string" :required t))
   :effects '(read) :is-active t))

(defun che-agent-failure-test--call (&optional input)
  "Return a demo call using INPUT."
  (list :id (format "call-%s" (or input "bad"))
        :name "demo-tool"
        :arguments `(("input" . ,(or input "bad")))))

(defconst che-agent-failure-test--accesses
  '((:resource "path:/tmp/project/input" :mode read))
  "Stable resource accesses used by failure tests.")

(ert-deftest che-agent-failure-durable-state-roundtrips ()
  "Recorded failed operations retain their retry identity after restart."
  (let* ((state (che-agent-failure-state-create))
         (tool (che-agent-failure-test--tool))
         (call (che-agent-failure-test--call)))
    (che-agent-failure-record
     state call tool che-agent-failure-test--accesses
     "Denied: exact permission missing" "event-1" "snapshot-1")
    (che-agent-failure-check-retry
     state call tool che-agent-failure-test--accesses "snapshot-1")
    (let* ((stored (che-agent-failure-state-to-alist state))
           (restored (che-agent-failure-state-from-alist stored)))
      (should (equal stored
                     (che-agent-failure-state-to-alist restored)))
      (should (= 2
                 (plist-get
                  (che-agent-failure-check-retry
                   restored call tool che-agent-failure-test--accesses
                   "snapshot-1")
                  :repeat-count))))))

(ert-deftest che-agent-failure-fingerprint-removes-volatile-identifiers ()
  "Request ids and volatile execution ids do not defeat failure matching."
  (let ((tool (che-agent-failure-test--tool))
        (left (che-agent-failure-test--call))
        (right (che-agent-failure-test--call)))
    (setf (plist-get left :id) "provider-call-1"
          (plist-get right :id) "provider-call-2")
    (should
     (equal
      (che-agent-failure-fingerprint
       left tool che-agent-failure-test--accesses
       "Error: process failed executionId 550e8400-e29b-41d4-a716-446655440000 at 1788777000000")
      (che-agent-failure-fingerprint
       right tool che-agent-failure-test--accesses
       "Error: process failed executionId a987fbc9-4bed-4078-9f8e-123456789abc at 1788777999999")))))

(ert-deftest che-agent-failure-refuses-three-unchanged-retries ()
  "The breaker refuses locally, guides recovery, then blocks the atomic item."
  (let* ((state (che-agent-failure-state-create))
         (tool (che-agent-failure-test--tool))
         (call (che-agent-failure-test--call)))
    (che-agent-failure-record
     state call tool che-agent-failure-test--accesses
     "Denied: exact permission missing" "event-1" "snapshot-1")
    (let ((first (che-agent-failure-check-retry
                  state call tool che-agent-failure-test--accesses
                  "snapshot-1"))
          second third)
      (setq second (che-agent-failure-check-retry
                    state call tool che-agent-failure-test--accesses
                    "snapshot-1")
            third (che-agent-failure-check-retry
                   state call tool che-agent-failure-test--accesses
                   "snapshot-1"))
      (should (= 1 (plist-get first :repeat-count)))
      (should-not (plist-get first :recovery-hint))
      (should (= 2 (plist-get second :repeat-count)))
      (should (plist-get second :recovery-hint))
      (should (= 3 (plist-get third :repeat-count)))
      (should (string-prefix-p "blocked:" (plist-get third :stop-reason)))
      (should (equal "event-1" (plist-get third :prior-evidence-id)))
      (should (string-match-p "exact user authorization"
                              (plist-get first :text)))
      (should (equal (plist-get third :stop-reason)
                     (che-agent-failure-state-stop-reason state))))))

(ert-deftest che-agent-failure-allows-a-corrected-or-informed-attempt ()
  "Changed arguments, new evidence and a new snapshot are not identical retries."
  (let* ((tool (che-agent-failure-test--tool))
         (call (che-agent-failure-test--call))
         (state (che-agent-failure-state-create)))
    (che-agent-failure-record
     state call tool che-agent-failure-test--accesses
     "Error: failed" "event-1" "snapshot-1")
    (should-not
     (che-agent-failure-check-retry
      state (che-agent-failure-test--call "corrected") tool
      che-agent-failure-test--accesses "snapshot-1"))
    (should-not
     (che-agent-failure-check-retry
      state call tool che-agent-failure-test--accesses "snapshot-2"))
    (che-agent-failure-observe state 'inspection)
    (should-not
     (che-agent-failure-check-retry
      state call tool che-agent-failure-test--accesses "snapshot-1"))))

(ert-deftest che-agent-failure-keeps-ordered-argument-sequences-distinct ()
  "Pipeline-like object arrays retain their order in retry identity."
  (let* ((tool (che-agent-failure-test--tool))
         (left (che-agent-failure-test--call))
         (right (che-agent-failure-test--call)))
    (setf (plist-get left :arguments)
          '(("stages" . (((id . "first")) ((id . "second")))))
          (plist-get right :arguments)
          '(("stages" . (((id . "second")) ((id . "first"))))))
    (should-not
     (equal
      (che-agent-failure-call-key
       left tool che-agent-failure-test--accesses)
      (che-agent-failure-call-key
       right tool che-agent-failure-test--accesses)))))

(ert-deftest che-agent-failure-authorization-survives-unrelated-evidence ()
  (let* ((tool (che-agent-failure-test--tool))
         (call (che-agent-failure-test--call))
         (state (che-agent-failure-state-create)))
    (che-agent-failure-record state call tool che-agent-failure-test--accesses
                              "Denied: automatic approval did not permit this call" "event-denied" "snapshot-1")
    (dolist (kind '(inspection progress))
      (che-agent-failure-observe state kind)
      (should (plist-get (che-agent-failure-check-retry
                          state call tool che-agent-failure-test--accesses "snapshot-1") :refused)))
    (should-not (che-agent-failure-check-retry
                 state (che-agent-failure-test--call "permitted-scope") tool
                 che-agent-failure-test--accesses "snapshot-1"))
    (should-not (che-agent-failure-check-retry
                 state call tool che-agent-failure-test--accesses "snapshot-2"))
    (let ((restored (che-agent-failure-state-from-alist (che-agent-failure-state-to-alist state))))
      (should (plist-get (che-agent-failure-check-retry
                          restored call tool che-agent-failure-test--accesses "snapshot-1") :refused)))
    (should-not (che-agent-failure-check-retry
                 (che-agent-failure-state-create) call tool che-agent-failure-test--accesses "snapshot-1"))))

(provide 'test-che-agent-failure)
;;; test-che-agent-failure.el ends here
