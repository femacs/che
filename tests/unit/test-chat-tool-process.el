;;; test-chat-tool-process.el --- Typed process tool tests -*- lexical-binding: t; -*-

(require 'ert)
(require 'test-helper)
(require 'chat-checkpoint)
(require 'chat-tool-caller)
(require 'chat-tool-process)

(defun chat-tool-process-test--run (operation)
  "Run normalized OPERATION and return its asynchronous result."
  (let (result failure)
    (chat-tool-process--run-async
     (list (chat-process-plan-normalize operation))
     (lambda (value) (setq result value))
     (lambda (message) (setq failure message)))
    (let ((deadline (+ (float-time) 5)))
      (while (and (not result) (not failure) (< (float-time) deadline))
        (accept-process-output nil 0.01)))
    (when failure (ert-fail failure))
    (should result)
    result))

(defun chat-tool-process-test--fail (operation)
  "Run OPERATION and return its asynchronous failure text."
  (let (result failure)
    (chat-tool-process--run-async
     (list (chat-process-plan-normalize operation))
     (lambda (value) (setq result value))
     (lambda (message) (setq failure message)))
    (let ((deadline (+ (float-time) 5)))
      (while (and (not result) (not failure) (< (float-time) deadline))
        (accept-process-output nil 0.01)))
    (should-not result)
    (should failure)
    failure))

(defun chat-tool-process-test--run-operation (directory executable argv)
  "Return one valid process_run in DIRECTORY for EXECUTABLE and ARGV."
  `((operation . "process_run")
    (executable . ,executable)
    (argv . ,argv)
    (directory . ,directory)
    (environmentKeys . ("PATH" "LANG"))
    (timeoutMs . 3000)
    (reads . ("."))
    (writes . ())))

(defun chat-tool-process-test--with-writes (operation writes)
  "Set OPERATION declared WRITES and return it."
  (setcdr (assq 'writes operation) writes)
  operation)

(ert-deftest chat-tool-process-registers-only-typed-agent-process-tools ()
  "Provider exposure has typed process tools and no Agent shell string tool."
  (should (chat-tool-forge-get 'process_run))
  (should (chat-tool-forge-get 'process_pipeline))
  (should-not (chat-tool-forge-get 'shell_execute))
  (dolist (id '(process_run process_pipeline))
    (let* ((tool (chat-tool-forge-get id))
           (params (chat-forged-tool-parameters tool)))
      (should (chat-forged-tool-prepare-function tool))
      (should (chat-forged-tool-async-function tool))
      (should-not (seq-find (lambda (param)
                              (equal (plist-get param :name) "grammarVersion"))
                            params)))))

(ert-deftest chat-tool-process-prepares-dynamic-effects-before-approval ()
  "Approval receives canonical arguments and effects derived from writes."
  (chat-test-with-temp-dir
   (let* ((call
           (list :id "call-1" :name "process_run"
                 :arguments
                 `(("operation" . "process_run")
                   ("executable" . "/usr/bin/printf")
                   ("argv" . ["ok"])
                   ("directory" . ,temp-dir)
                   ("environmentKeys" . ["PATH"])
                   ("timeoutMs" . 3000)
                   ("reads" . ["."])
                   ("writes" . ["result.txt"]))))
          (chat-files-allowed-directories (list temp-dir))
          (chat-tool-caller-current-session (make-chat-session :id "process"))
          (prepared
           (chat-tool-caller--prepare-call
            (chat-tool-forge-get 'process_run) call))
          (tool (plist-get prepared :tool))
          (approved-call (plist-get prepared :call))
          (plan (cdr (assoc "__normalized_plan"
                            (plist-get approved-call :arguments)))))
     (should (equal (chat-forged-tool-effects tool) '(read write)))
     (should (equal (alist-get 'operation plan) "process_run"))
     (should (= (length (alist-get 'digest plan)) 64))
     (should (equal (chat-tool-process-call-write-paths approved-call)
                    (list (file-truename
                           (expand-file-name "result.txt" temp-dir))))))))

(ert-deftest chat-tool-process-prepares-provider-list-pipeline-shape ()
  "Decoded JSON arrays represented as lists retain nested object structure."
  (chat-test-with-temp-dir
   (let* ((stage
           (lambda (id executable argv)
             `(("id" . ,id) ("executable" . ,executable) ("argv" . ,argv)
               ("directory" . ,temp-dir) ("environmentKeys" . ("PATH"))
               ("timeoutMs" . 3000) ("reads" . (".")) ("writes" . ()))))
          (call
           (list :name "process_pipeline"
                 :arguments
                 `(("operation" . "process_pipeline")
                   ("stages" . (,(funcall stage "one" "/usr/bin/printf" '("ok"))
                                  ,(funcall stage "two" "/usr/bin/cat" ())))
                   ("pipes" . ((
                     ("fromStage" . "one") ("fromStream" . "stdout")
                     ("toStage" . "two") ("toStream" . "stdin")))))))
          (prepared
           (chat-tool-caller--prepare-call
            (chat-tool-forge-get 'process_pipeline) call))
          (plan (cdr (assoc "__normalized_plan"
                            (plist-get (plist-get prepared :call) :arguments)))))
     (should (= (length (alist-get 'stages plan)) 2))
     (should (equal (alist-get 'id (car (alist-get 'stages plan))) "one")))))

(ert-deftest chat-tool-process-caller-authorizes-the-normalized-plan ()
  "The shared caller sends derived effects and canonical arguments to approval."
  (chat-test-with-temp-dir
   (let* ((session (make-chat-session :id "process-approval"))
          (chat-files-allowed-directories (list temp-dir))
          approved-tool approved-call result)
     (cl-letf (((symbol-function 'chat-approval-authorize-async)
                (lambda (tool call _session _observer callback)
                  (setq approved-tool tool approved-call call)
                  (funcall callback nil "test stop" nil)
                  nil)))
       (chat-tool-caller-execute-async
        (list :id "approval-call" :name "process_run"
              :arguments
              (chat-tool-process-test--with-writes
               (chat-tool-process-test--run-operation
                temp-dir "/usr/bin/printf" '("ok"))
               '("result.txt")))
        session nil (lambda (value) (setq result value)) #'ert-fail))
     (should (equal (chat-forged-tool-effects approved-tool) '(read write)))
     (should (assoc "__normalized_plan" (plist-get approved-call :arguments)))
     (should (string-match-p "Denied:" result)))))

(ert-deftest chat-tool-process-preserves-outside-resources-for-approval ()
  "Preparation exposes the complete plan instead of denying it before approval."
  (chat-test-with-temp-dir
   (let* ((outside (make-temp-file "chat-process-outside-" t))
          (chat-files-allowed-directories (list temp-dir))
          (chat-tool-caller-current-session (make-chat-session :id "process"))
          prepared)
     (unwind-protect
         (progn
           (setq prepared
                 (chat-tool-caller--prepare-call
                  (chat-tool-forge-get 'process_run)
                  (list :name "process_run"
                        :arguments
                        (chat-tool-process-test--run-operation
                         outside "/usr/bin/printf" '("no")))))
           (should (plist-get prepared :call)))
       (when (file-directory-p outside) (delete-directory outside t))))))

(ert-deftest chat-tool-process-automatic-call-enforces-session-boundary ()
  "A process allowed only by deterministic rules remains inside its session."
  (chat-test-with-temp-dir
   (let* ((outside (make-temp-file "chat-process-outside-" t))
          (chat-files-allowed-directories (list temp-dir))
          (chat-tool-caller-current-session (make-chat-session :id "process")))
     (unwind-protect
         (should-error
          (chat-tool-process--run-async
           (list
            (chat-process-plan-normalize
             (chat-tool-process-test--run-operation
              outside "/usr/bin/printf" '("no"))))
           #'ignore #'ignore)
          :type 'error)
       (when (file-directory-p outside) (delete-directory outside t))))))

(ert-deftest chat-tool-process-explicit-approval-uses-normal-host-request ()
  "A specifically approved process uses local backend and inherited environment."
  (chat-test-with-temp-dir
   (let* ((chat-approval-consent 'human)
          (chat-tool-caller-current-session (make-chat-session :id "process"))
          (process-environment '("HOME=/real/home" "PATH=/real/bin" "TOKEN=hidden"))
          (plan (chat-process-plan-normalize
                 (chat-tool-process-test--run-operation
                  temp-dir "/usr/bin/printf" '("ok"))))
          (request (chat-tool-process--stage-request
                    plan (car (alist-get 'stages plan)) 0)))
     (should (eq (chat-execution-request-backend request) 'local))
     (should (eq (chat-execution-request-policy request) 'local))
     (should (equal (chat-execution-request-environment request)
                    process-environment)))))

(ert-deftest chat-tool-process-rule-approval-keeps-isolated-request ()
  "Automatic approval does not silently widen the command environment."
  (chat-test-with-temp-dir
   (let* ((chat-approval-consent 'rule)
          (process-environment '("HOME=/real/home" "PATH=/real/bin" "TOKEN=hidden"))
          (plan (chat-process-plan-normalize
                 (chat-tool-process-test--run-operation
                  temp-dir "/usr/bin/printf" '("ok"))))
          (request (chat-tool-process--stage-request
                    plan (car (alist-get 'stages plan)) 0)))
     (should-not (eq (chat-execution-request-backend request) 'local))
     (should (eq (chat-execution-request-policy request) 'build))
     (should (equal (chat-execution-request-environment request)
                    '("PATH=/real/bin"))))))

(ert-deftest chat-tool-process-runs-direct-executable-through-durable-runtime ()
  "One typed stage returns output and leaves one completed execution record."
  (chat-test-with-temp-dir
   (let ((chat-execution-directory (expand-file-name "executions/" chat-state-dir))
         (chat-execution-auto-save nil)
         (chat-execution--records (make-hash-table :test 'equal)))
     (let* ((result
             (chat-tool-process-test--run
              (chat-tool-process-test--run-operation
               temp-dir "/usr/bin/printf" '("hello"))))
            (stage (car (alist-get 'stages result))))
       (should (equal (alist-get 'stdout stage) "hello"))
       (should (equal (alist-get 'status stage) "completed"))
       (should (= (hash-table-count chat-execution--records) 1))))))

(ert-deftest chat-tool-process-reports-nonzero-stage-as-a-durable-failure ()
  "A nonzero stage fails the operation and retains its execution record."
  (chat-test-with-temp-dir
   (let ((chat-execution-directory (expand-file-name "executions/" chat-state-dir))
         (chat-execution-auto-save nil)
         (chat-execution--records (make-hash-table :test 'equal)))
     (let ((failure
            (chat-tool-process-test--fail
             (chat-tool-process-test--run-operation
              temp-dir "/usr/bin/false" nil))))
       (should (string-match-p "Typed process failed" failure))
       (let ((record (car (hash-table-values chat-execution--records))))
         (should (eq (chat-execution-record-status record) 'failed)))))))

(ert-deftest chat-tool-process-runs-linear-pipeline-and-redirection ()
  "Pipeline bytes flow in declaration order and explicit output is complete."
  (chat-test-with-temp-dir
   (let ((chat-execution-directory (expand-file-name "executions/" chat-state-dir))
         (chat-execution-auto-save nil)
         (chat-execution--records (make-hash-table :test 'equal))
         (output (expand-file-name "result.txt" temp-dir)))
     (let* ((first
             `((id . "source") (executable . "/usr/bin/printf")
               (argv . ("alpha\nbeta\n")) (directory . ,temp-dir)
               (environmentKeys . ("PATH")) (timeoutMs . 3000)
               (reads . (".")) (writes . ())))
            (second
             `((id . "upper") (executable . "/usr/bin/tr")
               (argv . ("a-z" "A-Z")) (directory . ,temp-dir)
               (environmentKeys . ("PATH")) (timeoutMs . 3000)
               (reads . (".")) (writes . ("result.txt"))
               (stdout . ((kind . "file") (path . "result.txt")
                          (mode . "truncate")))))
            (result
             (chat-tool-process-test--run
              `((operation . "process_pipeline")
                (stages . (,first ,second))
                (pipes . (((fromStage . "source") (fromStream . "stdout")
                            (toStage . "upper") (toStream . "stdin"))))))))
       (should (= (length (alist-get 'stages result)) 2))
       (should (= (hash-table-count chat-execution--records) 2))
       (should (equal (with-temp-buffer
                        (insert-file-contents output)
                        (buffer-string))
                      "ALPHA\nBETA\n"))))))

(ert-deftest chat-tool-process-checkpoint-tracks-declared-write-targets ()
  "Typed process writes participate in checkpoint ownership and change facts."
  (chat-test-with-temp-dir
   (let* ((chat-checkpoint-directory
           (expand-file-name "checkpoints/" chat-state-dir))
          (chat-checkpoint--registry (make-hash-table :test 'equal))
          (chat-changed-files--registry (make-hash-table :test 'equal))
          (chat-files-allowed-directories (list temp-dir))
          (session (chat-session-create "Process checkpoint" 'test-model))
          (path (expand-file-name "result.txt" temp-dir))
          (call
           (list :name "process_run"
                 :arguments
                 (chat-tool-process-test--with-writes
                  (chat-tool-process-test--run-operation
                   temp-dir "/usr/bin/printf" '("changed"))
                  '("result.txt")))))
     (chat-session-metadata-set session 'project-root temp-dir)
     (chat-session-metadata-set session 'working-directory temp-dir)
     (chat-checkpoint-create session :turn-id 1)
     (chat-checkpoint-before-tool session 1 call)
     (with-temp-file path (insert "changed"))
     (should (eq (chat-checkpoint-tool-change-status session 1 call) 'changed))
     (chat-checkpoint-complete-tool session 1 call)
     (should (equal (mapcar #'chat-changed-file-entry-path
                            (chat-changed-file-ledger-entries
                             (chat-changed-files-current session)))
                    '("result.txt"))))))


(ert-deftest chat-tool-process-keeps-truncated-output-reachable ()
  "A long stream keeps its ends and the whole of it lands in a spill file.

The preview used to keep only the first characters, so the tail of a build log
-- the part that says what failed -- was dropped with no way to reach it."
  (chat-test-with-temp-dir
   (let ((chat-execution-directory (expand-file-name "executions/" chat-state-dir))
         (chat-execution-auto-save nil)
         (chat-execution--records (make-hash-table :test 'equal)))
     (let* ((result
             (chat-tool-process-test--run
              (chat-tool-process-test--run-operation
               temp-dir "/usr/bin/seq" '("1" "3000"))))
            (stdout (alist-get 'stdout (car (alist-get 'stages result)))))
       (should (string-prefix-p "1\n2\n" stdout))
       ;; The tail is the part a build log explains itself with.
       (should (string-match-p "2999\n3000\n" stdout))
       ;; `string-match-p' would not publish its match data to read the path.
       (should (string-match "full output saved to \\([^]]+\\)" stdout))
       (let ((spill (match-string 1 stdout)))
         (should (file-exists-p spill))
         (with-temp-buffer
           (insert-file-contents spill)
           (should (string-prefix-p "1\n2\n" (buffer-string)))
           (should (string-suffix-p "3000\n" (buffer-string)))))))))


(provide 'test-chat-tool-process)
;;; test-chat-tool-process.el ends here
