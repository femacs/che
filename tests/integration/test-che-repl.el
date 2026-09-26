;;; test-che-repl.el --- Real isolated REPL integration tests -*- lexical-binding: t -*-

(require 'ert)
(require 'test-helper)
(require 'che-repl)

(defmacro che-repl-integration--isolated (&rest body)
  "Run BODY with isolated durable registries and measured execution."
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
      (che-execution-initialize)
      (che-repl-initialize)
      ,@body)))

(defun che-repl-integration--wait-task (task &optional seconds)
  "Wait up to SECONDS for TASK and return its terminal status."
  (let ((deadline (+ (float-time) (or seconds 20))))
    (while (and (not (che-task-terminal-p task))
                (< (float-time) deadline))
      (accept-process-output nil 0.05))
    (che-task-status task)))

(ert-deftest che-repl-shell-preserves-state-and-closes-process-tree ()
  "Two isolated shell inputs share state and close without a live handle."
  (che-repl-integration--isolated
   (let ((session nil)
         process)
     (unwind-protect
         (progn
           (setq session (che-repl-start "che-shell" 'shell temp-dir)
                 process (che-repl--active-process session))
           (should (process-live-p process))
           (should (eq (che-repl-integration--wait-task
                        (che-repl-eval session "x=41"))
                       'completed))
           (let ((task (che-repl-eval session "echo $((x + 1))")))
             (should (eq (che-repl-integration--wait-task task) 'completed))
             (should (string-match-p
                      "42"
                      (che-task-result task))))
           (let ((first (che-repl-eval session "printf first"))
                 (second (che-repl-eval session "printf second")))
             (should (memq (che-task-status second) '(queued running)))
             (should (eq (che-repl-integration--wait-task first) 'completed))
             (should (eq (che-repl-integration--wait-task second) 'completed))
             (should (equal (che-task-result first) "first"))
             (should (equal (che-task-result second) "second"))))
       (when session (che-repl-close session)))
     (should-not (process-live-p process)))))

(ert-deftest che-repl-shell-close-terminates-descendants ()
  "Closing a REPL kills a child that outlived its framed input."
  (che-repl-integration--isolated
   (let ((session nil)
         child-pid)
     (unwind-protect
         (progn
           (setq session (che-repl-start "che-tree" 'shell temp-dir))
           (let ((task (che-repl-eval session "sleep 30 & printf $!")))
             (should (eq (che-repl-integration--wait-task task) 'completed))
             (setq child-pid (string-to-number (che-task-result task)))
             (should (> child-pid 1))
             (should (process-attributes child-pid)))
           (che-repl-close session)
           (setq session nil)
           (let ((deadline (+ (float-time) 2)))
             (while (and (process-attributes child-pid)
                         (< (float-time) deadline))
               (sleep-for 0.05)))
           (should-not (process-attributes child-pid)))
       (when session (che-repl-close session))))))

(ert-deftest che-repl-shell-interrupt-cancels-task-without-false-failure ()
  "An explicit interrupt has one canceled task and interrupted REPL outcome."
  (che-repl-integration--isolated
   (let ((session nil))
     (unwind-protect
         (progn
           (setq session (che-repl-start "che-interrupt" 'shell temp-dir))
           (let* ((task (che-repl-eval session "sleep 30"))
                  (transaction
                   (car (last (che-repl-session-transactions session)))))
             (should (eq (che-task-status task) 'running))
             (che-repl-interrupt session "integration interrupt")
             (should (eq (che-task-status task) 'cancelled))
             (should (eq (che-repl-transaction-status transaction)
                         'interrupted))
             (should (eq (che-repl-session-status session) 'interrupted))))
       (when session (che-repl-close session))))))

(ert-deftest che-repl-shell-close-cancels-queue-before-resource-release ()
  "Closing cannot let a queued input begin between cancellation and teardown."
  (che-repl-integration--isolated
   (let ((session nil)
         (sentinel-file (expand-file-name "must-not-exist" temp-dir)))
     (unwind-protect
         (progn
           (setq session (che-repl-start "che-close-queue" 'shell temp-dir))
           (let ((active (che-repl-eval session "sleep 30"))
                 (queued
                  (che-repl-eval
                   session
                   (format "printf leaked > %s"
                           (shell-quote-argument sentinel-file)))))
             (should (eq (che-task-status active) 'running))
             (should (eq (che-task-status queued) 'queued))
             (che-repl-close session)
             (setq session nil)
             (should (eq (che-task-status active) 'cancelled))
             (should (eq (che-task-status queued) 'cancelled))
             (should-not (file-exists-p sentinel-file))))
       (when session (che-repl-close session))))))

(ert-deftest che-repl-official-clojure-cli-preserves-definitions ()
  "The official CLI adapter keeps one namespace across isolated inputs."
  (unless (executable-find "clojure")
    (ert-skip "official clojure CLI is unavailable"))
  (che-repl-integration--isolated
   (let ((session nil)
         process)
     (unwind-protect
         (progn
           (setq session (che-repl-start "che-clojure" 'clojure temp-dir)
                 process (che-repl--active-process session))
           (let ((task (che-repl-eval session "(def answer 41)")))
             (let ((status (che-repl-integration--wait-task task 40)))
               (ert-info ((format "REPL task error: %s" (che-task-error task)))
                 (should (eq status 'completed)))))
           (let ((task (che-repl-eval session "(inc answer)")))
             (should (eq (che-repl-integration--wait-task task 40) 'completed))
             (should (string-match-p "42" (che-task-result task)))))
       (when session (che-repl-close session)))
     (should-not (process-live-p process)))))

(provide 'test-che-repl-integration)
;;; test-che-repl.el ends here
