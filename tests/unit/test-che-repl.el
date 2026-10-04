;;; test-che-repl.el --- Persistent REPL contract tests -*- lexical-binding: t -*-

(require 'ert)
(require 'test-helper)
(require 'che-repl)
(require 'che-ui)

(defmacro che-repl-test--isolated (&rest body)
  "Run BODY with isolated REPL, execution, task and event state."
  `(che-test-with-temp-dir
    (let ((che-repl-directory (expand-file-name "repl/" temp-dir))
          (che-execution-directory (expand-file-name "execution/" temp-dir))
          (che-task-directory (expand-file-name "tasks/" temp-dir))
          (che-repl--sessions (make-hash-table :test 'equal))
          (che-repl--selected (make-hash-table :test 'equal))
          (che-repl--adapters (make-hash-table :test 'eq))
          (che-execution--records (make-hash-table :test 'equal))
          (che-execution--backends (make-hash-table :test 'eq))
          (che-task--registry (make-hash-table :test 'equal))
          (che-task--loaded-p t)
          (che-task--scheduling-p nil)
          (che-event-observer-functions nil)
          (che-event-blocker-functions nil))
      (che-repl-install-default-adapters)
      ,@body)))

(ert-deftest che-repl-native-readiness-fences-old-generation-and-premature-idle ()
  "Admission is starting; only current native readiness may publish idle."
  (che-repl-test--isolated
   (let* ((che-execution-auto-save nil)
          (original (symbol-function 'che-execution-start))
          (adapter (che-repl-adapter-create
                    :id 'ready-fixture :label "Readiness fixture"
                    :availability-function (lambda () t)
                    :command-function (lambda (_) '("/bin/cat"))
                    :submit-function (lambda (_session _transaction code) code)))
          (session (che-repl-session-create :id "readiness" :adapter-id 'ready-fixture
                                             :directory temp-dir :generation 1 :status 'starting))
          notifications starts first)
     (che-repl-register-adapter adapter)
     (che-execution-install-local-backend)
     (puthash "readiness" session che-repl--sessions)
     (unwind-protect
         (cl-letf (((symbol-function 'che-repl--execution-boundary) (lambda (_) '(local . local)))
                   ((symbol-function 'che-repl--emit)
                    (lambda (_session kind &rest _) (when (eq kind 'repl-started) (push kind starts))))
                   ((symbol-function 'che-execution-start)
                    (lambda (request &rest options)
                      (let ((ready (plist-get options :on-start)))
                        (apply original request
                               (plist-put options :on-start
                                          (lambda (record process)
                                            (push (lambda () (funcall ready record process)) notifications)))))))
                   ((symbol-function 'che-execution-native-handle)
                    (lambda (&rest _) (ert-fail "Immediate readiness lookup"))))
           (che-repl--start-process session)
           (setq first (che-execution-get (che-repl-session-execution-id session)))
           (should (eq (che-repl-session-status session) 'starting))
           (should-not starts)
           (che-repl-reset session)
           (should-not (che-execution-live-p first))
           (funcall (cadr notifications))
           (should (eq (che-repl-session-status session) 'starting))
           (should-not starts)
           (funcall (car notifications))
           (should (eq (che-repl-session-status session) 'idle))
           (should (equal starts '(repl-started))))
       (che-repl-close session)))))

(ert-deftest che-repl-registers-shell-and-official-clojure-adapters ()
  "The initial registry has no second Clojure toolchain path."
  (che-repl-test--isolated
   (should (che-repl-adapter 'shell))
   (should (che-repl-adapter 'clojure))
   (should (equal (che-repl-adapter-command-function
                   (che-repl-adapter 'clojure))
                  #'che-repl--clojure-command))
   (should-not (gethash 'lein che-repl--adapters))))

(ert-deftest che-repl-initialize-preserves-configured-adapters ()
  "Initialization installs defaults without erasing extension registration."
  (che-repl-test--isolated
   (let ((custom
          (che-repl-adapter-create
           :id 'custom :label "Custom"
           :availability-function (lambda () t)
           :command-function (lambda (_token) '("custom"))
           :submit-function (lambda (_session _transaction code) code))))
     (che-repl-register-adapter custom)
     (che-repl-initialize)
     (should (eq (che-repl-adapter 'custom) custom)))))

(ert-deftest che-repl-parser-uses-framing-across-process-chunks ()
  "A prompt or arbitrary chunk boundary cannot complete a transaction."
  (che-repl-test--isolated
   (let* ((transaction
           (che-repl-transaction-create
            :id "tx" :task-id "task" :code "x" :output ""
            :status 'running :parser-state 'waiting-begin :parser-buffer ""))
          (session
           (che-repl-session-create
            :id "repl" :che-session-id "chat" :adapter-id 'shell
            :directory temp-dir :generation 1 :status 'busy :token "TOKEN"
            :active-transaction transaction :transactions (list transaction)))
          done fail)
     (setf (che-repl-transaction-done-function transaction)
           (lambda (value) (setq done value))
           (che-repl-transaction-fail-function transaction)
           (lambda (value) (setq fail value)))
     (che-repl--parse-output session "startup> \x1eTOKEN:B:")
     (should-not done)
     (che-repl--parse-output session "tx\x1f\nforty")
     (should-not done)
     (che-repl--parse-output session "-two\n\x1eTOKEN:E:tx:0")
     (should-not done)
     (che-repl--parse-output session "\x1f\n")
     (should (equal done "forty-two"))
     (should-not fail)
     (should (eq (che-repl-transaction-status transaction) 'completed))
     (should (eq (che-repl-session-status session) 'idle)))))

(ert-deftest che-repl-output-is-bounded-while-streaming ()
  "Large output retains a marked tail instead of an unbounded accumulator."
  (che-repl-test--isolated
   (let* ((che-repl-output-limit 8)
          (transaction (che-repl-transaction-create :id "tx" :output ""))
          (session (che-repl-session-create
                    :id "repl" :che-session-id "chat" :adapter-id 'shell
                    :generation 1 :status 'busy)))
     (che-repl--append-output session transaction "012345")
     (che-repl--append-output session transaction "6789AB")
     (should (equal (che-repl-transaction-output transaction) "456789AB"))
     (should (che-repl-transaction-output-truncated-p transaction)))))

(ert-deftest che-repl-load-interrupts-active-state-without-starting-processes ()
  "Restart reconciliation is durable and has no replay side effect."
  (che-repl-test--isolated
   (let* ((transaction
           (che-repl-transaction-create
            :id "tx" :task-id "task" :code "danger" :output ""
            :status 'running :created-at 1 :started-at 2))
          (session
           (che-repl-session-create
            :id "repl" :che-session-id "chat" :adapter-id 'shell
            :directory temp-dir :generation 1 :status 'busy
            :execution-id "execution" :created-at 1 :updated-at 2
            :transactions (list transaction)))
          starts)
     (puthash "repl" session che-repl--sessions)
     (puthash "chat" "repl" che-repl--selected)
     (che-repl-save)
     (clrhash che-repl--sessions)
     (clrhash che-repl--selected)
     (cl-letf (((symbol-function 'che-repl--start-process)
                (lambda (&rest _) (cl-incf starts))))
       (che-repl-load))
     (setq session (che-repl-get "repl"))
     (should-not starts)
     (should (eq (che-repl-session-status session) 'interrupted))
     (should (eq (che-repl-transaction-status
                  (car (che-repl-session-transactions session)))
                 'interrupted)))))

(ert-deftest che-repl-store-has-one-unversioned-exact-shape ()
  "Persistence writes only the current exact REPL shape."
  (che-repl-test--isolated
   (let ((session
          (che-repl-session-create
           :id "repl" :che-session-id "chat" :adapter-id 'shell
           :directory temp-dir :generation 1 :status 'idle
           :execution-id nil :created-at 1 :updated-at 2 :transactions nil)))
     (puthash "repl" session che-repl--sessions)
     (che-repl-save)
     (let* ((json-object-type 'alist)
            (json-array-type 'list)
            (json-key-type 'symbol)
            (data (with-temp-buffer
                    (insert-file-contents (che-repl--state-file))
                    (json-read-from-string (buffer-string)))))
       (should (equal (mapcar #'car data) che-repl-store-fields))
       (should-not (assoc 'schemaVersion data))
       (should (equal (mapcar #'car (car (alist-get 'sessions data)))
                      che-repl-session-fields))))))

(ert-deftest che-repl-load-rejects-versioned-state-without-clearing-live-state ()
  "Old state cannot mutate the current in-memory REPL registry."
  (che-repl-test--isolated
   (let ((live (che-repl-session-create
                :id "live" :che-session-id "chat" :adapter-id 'shell
                :directory temp-dir :generation 1 :status 'idle)))
     (puthash "live" live che-repl--sessions)
     (make-directory che-repl-directory t)
     (with-temp-file (che-repl--state-file)
       (insert "{\"schemaVersion\":1,\"sessions\":[]}"))
     (let ((before (with-temp-buffer
                     (insert-file-contents (che-repl--state-file))
                     (buffer-string))))
       (should-error (che-repl-load) :type 'che-repl-error)
       (should (eq (che-repl-get "live") live))
       (should (equal before
                      (with-temp-buffer
                        (insert-file-contents (che-repl--state-file))
                        (buffer-string))))))))

(ert-deftest che-repl-load-rejects-inexact-records-and-unregistered-adapters ()
  "Missing, duplicate, unknown and open-ended enum fields fail closed."
  (che-repl-test--isolated
   (let ((session
          '((id . "repl") (chatSessionId . "chat") (adapterId . "shell")
            (directory . "/tmp") (generation . 1) (status . "idle")
            (executionId) (createdAt . 1) (updatedAt . 2) (transactions))))
     (should-error
      (che-repl--session-from-json (cdr session)) :type 'che-repl-error)
     (should-error
      (che-repl--session-from-json
       (append session '((schemaVersion . 1)))) :type 'che-repl-error)
     (should-error
      (che-repl--session-from-json
       (cons '(id . "duplicate") session)) :type 'che-repl-error)
     (should-error
      (che-repl--session-from-json
       (mapcar (lambda (entry)
                 (if (eq (car entry) 'adapterId)
                     '(adapterId . "invented-adapter") entry))
               session))
      :type 'che-repl-error))))

(ert-deftest che-repl-work-shelf-projection-is-session-scoped ()
  "One session cannot observe another session's runtime details."
  (che-repl-test--isolated
   (let ((session
          (che-repl-session-create
           :id "repl" :che-session-id "owner" :adapter-id 'shell
           :directory temp-dir :generation 2 :status 'idle
           :transactions nil)))
     (puthash "repl" session che-repl--sessions)
     (puthash "owner" "repl" che-repl--selected)
     (should (che-repl-ui-projection "owner"))
     (should-not (che-repl-ui-projection "other"))
     (setf (che-repl-session-status session) 'closed)
     (should-not (che-repl-ui-projection "owner")))))

(ert-deftest che-repl-ui-start-claims-input-evaluates-and-close-releases-it ()
  "The chat command exposes one visible, reversible REPL input mode."
  (che-repl-test--isolated
   (let ((che-session-auto-save nil)
         (che-session (che-session-create "REPL UI" 'test))
         evaluated
         inserted)
     (with-temp-buffer
       (setq-local che--current-session che-session)
       (cl-letf (((symbol-function 'che-repl-adapter-ids)
                  (lambda () '(clojure shell)))
                 ((symbol-function 'che-repl-start)
                  (lambda (chat adapter directory)
                    (let ((session
                           (che-repl-session-create
                            :id "repl-ui" :che-session-id (che-session-id chat)
                            :adapter-id adapter :directory directory
                            :generation 1 :status 'idle)))
                      (puthash "repl-ui" session che-repl--sessions)
                      (puthash (che-session-id chat) "repl-ui"
                               che-repl--selected)
                      session)))
                 ((symbol-function 'che-repl-eval)
                  (lambda (_session code &optional _observer)
                    (setq evaluated code)))
                 ((symbol-function 'che-repl-close)
                  (lambda (session)
                    (setf (che-repl-session-status session) 'closed)
                    (remhash (che-repl-session-che-session-id session)
                             che-repl--selected)))
                 ((symbol-function 'che-ui--insert-system-message)
                  (lambda (text) (push text inserted)))
                 ((symbol-function 'che-ui--render-default-command) #'ignore)
                 ((symbol-function 'che-ui--render-input-prompt) #'ignore))
         (che-ui--command-repl "start shell")
         (should (equal (che-ui-default-command) "repl"))
         (let ((che-ui--input-was-typed t))
           (che-ui--command-repl "echo 42"))
         (should (equal evaluated "echo 42"))
         (che-ui--command-repl "close")
         (should (equal (che-ui-default-command) che-ui-baseline-command))
         (should (seq-some (lambda (text) (string-match-p "closed" text))
                           inserted)))))))

(ert-deftest che-repl-bounds-durable-code-without-truncating-wire-input ()
  "Retention limits never change the program sent to an adapter."
  (che-repl-test--isolated
   (let* ((che-repl-code-limit 4)
          (sent nil)
          (session
           (che-repl-session-create
            :id "repl-wire" :che-session-id "owner" :adapter-id 'shell
            :directory default-directory :generation 1 :status 'idle))
          (process 'fake-process)
          (code "echo complete payload"))
     (che-repl-register-adapter
      (che-repl-adapter-create
       :id 'shell :label "Shell"
       :availability-function (lambda () t)
       :command-function (lambda (_token) '("fake"))
       :submit-function (lambda (_session _transaction value)
                          (setq sent value)
                          value)))
     (cl-letf (((symbol-function 'che-repl--active-process)
                (lambda (_session) process))
               ((symbol-function 'process-send-string)
                (lambda (_process _wire) t)))
       (let ((transaction
              (che-repl-transaction-create
               :id "tx" :task-id "task" :code "load"
               :code-truncated-p t :wire-code code :status 'queued)))
         (cl-letf (((symbol-function 'che-repl-save) #'ignore)
                   ((symbol-function 'che-repl--emit) #'ignore))
           (che-repl--begin-transaction
            session transaction #'ignore #'ignore)
           (should (equal sent code))
           (should-not (che-repl-transaction-wire-code transaction))))))))

(ert-deftest che-repl-send-failure-atomically-fails-task-and-runtime ()
  "A broken process write cannot leave a durable busy transaction behind."
  (che-repl-test--isolated
   (let* ((session
           (che-repl-session-create
            :id "repl-send" :che-session-id "owner" :adapter-id 'shell
            :directory default-directory :generation 1 :status 'idle))
          (transaction
           (che-repl-transaction-create
            :id "tx" :task-id "task" :code "echo" :wire-code "echo"
            :status 'queued))
          failed)
     (cl-letf (((symbol-function 'che-repl--active-process)
                (lambda (_session) 'fake-process))
               ((symbol-function 'process-send-string)
                (lambda (&rest _) (error "wire closed")))
               ((symbol-function 'che-repl-save) #'ignore)
               ((symbol-function 'che-repl--emit) #'ignore))
       (che-repl--begin-transaction
        session transaction #'ignore (lambda (reason) (setq failed reason))))
     (should (string-match-p "wire closed" failed))
     (should (eq (che-repl-transaction-status transaction) 'failed))
     (should (eq (che-repl-session-status session) 'failed))
     (should-not (che-repl-session-active-transaction session)))))

(ert-deftest che-repl-queue-capacity-fails-before-dropping-live-records ()
  "Backpressure is explicit when every retained transaction is still active."
  (che-repl-test--isolated
   (let* ((che-repl-history-limit 1)
          (queued
           (che-repl-transaction-create
            :id "queued" :task-id "task" :code "one" :status 'queued))
          (session
           (che-repl-session-create
            :id "repl-full" :che-session-id "owner" :adapter-id 'shell
            :directory default-directory :generation 1 :status 'idle
            :transactions (list queued))))
     (should-error (che-repl-eval session "two")
                   :type 'che-repl-state-error)
     (should (equal (che-repl-session-transactions session) (list queued))))))

(ert-deftest che-repl-rendering-uses-a-fence-longer-than-output-runs ()
  "REPL output containing Markdown fences remains one literal code block."
  (let ((rendered (che-ui--repl-fenced-text "before ``` after")))
    (should (string-prefix-p "````text\n" rendered))
    (should (string-suffix-p "\n````" rendered))))

(provide 'test-che-repl)
;;; test-che-repl.el ends here
