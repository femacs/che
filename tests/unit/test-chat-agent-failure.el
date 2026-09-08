;;; test-chat-agent-failure.el --- Failure breaker tests -*- lexical-binding: t -*-

(require 'ert)
(require 'test-helper)
(require 'chat-agent-failure)

(defun chat-agent-failure-test--tool ()
  "Return one stable forged tool for failure tests."
  (make-chat-forged-tool
   :id 'demo-tool :name "Demo" :version 2
   :parameters '((:name "input" :type "string" :required t))
   :effects '(read) :is-active t))

(defun chat-agent-failure-test--call (&optional input)
  "Return a demo call using INPUT."
  (list :id (format "call-%s" (or input "bad"))
        :name "demo-tool"
        :arguments `(("input" . ,(or input "bad")))))

(defconst chat-agent-failure-test--accesses
  '((:resource "path:/tmp/project/input" :mode read))
  "Stable resource accesses used by failure tests.")

(ert-deftest chat-agent-failure-durable-state-roundtrips ()
  "Recorded failed operations retain their retry identity after restart."
  (let* ((state (chat-agent-failure-state-create))
         (tool (chat-agent-failure-test--tool))
         (call (chat-agent-failure-test--call)))
    (chat-agent-failure-record
     state call tool chat-agent-failure-test--accesses
     "Denied: exact permission missing" "event-1" "snapshot-1")
    (chat-agent-failure-check-retry
     state call tool chat-agent-failure-test--accesses "snapshot-1")
    (let* ((stored (chat-agent-failure-state-to-alist state))
           (restored (chat-agent-failure-state-from-alist stored)))
      (should (equal stored
                     (chat-agent-failure-state-to-alist restored)))
      (should (= 2
                 (plist-get
                  (chat-agent-failure-check-retry
                   restored call tool chat-agent-failure-test--accesses
                   "snapshot-1")
                  :repeat-count))))))

(ert-deftest chat-agent-failure-fingerprint-removes-volatile-identifiers ()
  "Request ids and volatile execution ids do not defeat failure matching."
  (let ((tool (chat-agent-failure-test--tool))
        (left (chat-agent-failure-test--call))
        (right (chat-agent-failure-test--call)))
    (setf (plist-get left :id) "provider-call-1"
          (plist-get right :id) "provider-call-2")
    (should
     (equal
      (chat-agent-failure-fingerprint
       left tool chat-agent-failure-test--accesses
       "Error: process failed executionId 550e8400-e29b-41d4-a716-446655440000 at 1788777000000")
      (chat-agent-failure-fingerprint
       right tool chat-agent-failure-test--accesses
       "Error: process failed executionId a987fbc9-4bed-4078-9f8e-123456789abc at 1788777999999")))))

(ert-deftest chat-agent-failure-refuses-three-unchanged-retries ()
  "The breaker refuses locally, guides recovery, then blocks the atomic item."
  (let* ((state (chat-agent-failure-state-create))
         (tool (chat-agent-failure-test--tool))
         (call (chat-agent-failure-test--call)))
    (chat-agent-failure-record
     state call tool chat-agent-failure-test--accesses
     "Denied: exact permission missing" "event-1" "snapshot-1")
    (let ((first (chat-agent-failure-check-retry
                  state call tool chat-agent-failure-test--accesses
                  "snapshot-1"))
          second third)
      (setq second (chat-agent-failure-check-retry
                    state call tool chat-agent-failure-test--accesses
                    "snapshot-1")
            third (chat-agent-failure-check-retry
                   state call tool chat-agent-failure-test--accesses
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
                     (chat-agent-failure-state-stop-reason state))))))

(ert-deftest chat-agent-failure-allows-a-corrected-or-informed-attempt ()
  "Changed arguments, new evidence and a new snapshot are not identical retries."
  (let* ((tool (chat-agent-failure-test--tool))
         (call (chat-agent-failure-test--call))
         (state (chat-agent-failure-state-create)))
    (chat-agent-failure-record
     state call tool chat-agent-failure-test--accesses
     "Error: failed" "event-1" "snapshot-1")
    (should-not
     (chat-agent-failure-check-retry
      state (chat-agent-failure-test--call "corrected") tool
      chat-agent-failure-test--accesses "snapshot-1"))
    (should-not
     (chat-agent-failure-check-retry
      state call tool chat-agent-failure-test--accesses "snapshot-2"))
    (chat-agent-failure-observe state 'inspection)
    (should-not
     (chat-agent-failure-check-retry
      state call tool chat-agent-failure-test--accesses "snapshot-1"))))

(ert-deftest chat-agent-failure-keeps-ordered-argument-sequences-distinct ()
  "Pipeline-like object arrays retain their order in retry identity."
  (let* ((tool (chat-agent-failure-test--tool))
         (left (chat-agent-failure-test--call))
         (right (chat-agent-failure-test--call)))
    (setf (plist-get left :arguments)
          '(("stages" . (((id . "first")) ((id . "second")))))
          (plist-get right :arguments)
          '(("stages" . (((id . "second")) ((id . "first"))))))
    (should-not
     (equal
      (chat-agent-failure-call-key
       left tool chat-agent-failure-test--accesses)
      (chat-agent-failure-call-key
       right tool chat-agent-failure-test--accesses)))))

(provide 'test-chat-agent-failure)
;;; test-chat-agent-failure.el ends here
