;;; test-che-tool-process.el --- Typed process tool tests -*- lexical-binding: t; -*-

(require 'ert)
(require 'test-helper)
(require 'che-checkpoint)
(require 'che-tool-caller)
(require 'che-tool-process)

(defun che-tool-process-test--run (operation)
  "Run normalized OPERATION and return its asynchronous result."
  (let (result failure)
    (che-tool-process--run-async
     (list (che-process-plan-normalize operation))
     (lambda (value) (setq result value))
     (lambda (message) (setq failure message)))
    (let ((deadline (+ (float-time) 5)))
      (while (and (not result) (not failure) (< (float-time) deadline))
        (accept-process-output nil 0.01)))
    (when failure (ert-fail failure))
    (should result)
    result))

(defun che-tool-process-test--fail (operation)
  "Run OPERATION and return its asynchronous failure text."
  (let (result failure)
    (che-tool-process--run-async
     (list (che-process-plan-normalize operation))
     (lambda (value) (setq result value))
     (lambda (message) (setq failure message)))
    (let ((deadline (+ (float-time) 5)))
      (while (and (not result) (not failure) (< (float-time) deadline))
        (accept-process-output nil 0.01)))
    (should-not result)
    (should failure)
    failure))

(defun che-tool-process-test--run-operation (directory executable argv)
  "Return one valid process_run in DIRECTORY for EXECUTABLE and ARGV."
  `((operation . "process_run")
    (executable . ,executable)
    (argv . ,argv)
    (directory . ,directory)
    (environmentKeys . ("PATH" "LANG"))
    (timeoutMs . 3000)
    (reads . ("."))
    (writes . ())))

(defun che-tool-process-test--with-writes (operation writes)
  "Set OPERATION declared WRITES and return it."
  (setcdr (assq 'writes operation) writes)
  operation)

(ert-deftest che-tool-process-registers-only-typed-agent-process-tools ()
  "Provider exposure has typed process tools and no Agent shell string tool."
  (should (che-tool-forge-get 'process_run))
  (should (che-tool-forge-get 'process_pipeline))
  (should-not (che-tool-forge-get 'shell_execute))
  (dolist (id '(process_run process_pipeline))
    (let* ((tool (che-tool-forge-get id))
           (params (che-forged-tool-parameters tool)))
      (should (che-forged-tool-prepare-function tool))
      (should (che-forged-tool-async-function tool))
      (should-not (seq-find (lambda (param)
                              (equal (plist-get param :name) "grammarVersion"))
                            params)))))

(ert-deftest che-tool-process-can-discover-installed-executables ()
  "External command discovery executes through the ordinary asynchronous tool."
  (che-test-with-temp-dir
   (let* ((result (che-tool-process-test--run
                   (che-tool-process-test--run-operation temp-dir "which" '("which"))))
          (description (che-forged-tool-description (che-tool-forge-get 'process_run))))
     (let ((stage (car (alist-get 'stages result))))
       (should (equal (alist-get 'status stage) "completed"))
       (should (string-match-p "which" (alist-get 'stdout stage))))
     (should (string-match-p "installed executable" description))
     (should (string-match-p "Normal effect, approval and backend policy" description)))))

(ert-deftest che-tool-process-outside-read-requires-exact-approval ()
  "A declared external read must not bypass the exact approval entrypoint."
  (che-test-with-temp-dir
   (let* ((root (expand-file-name "workspace/" temp-dir))
          (outside (expand-file-name "metadata/" temp-dir))
          (che-files-allowed-directories (list root)))
     (make-directory root t)
     (make-directory outside t)
     (let* ((operation (copy-tree (che-tool-process-test--run-operation
                                   root "/usr/bin/printf" '("ok"))))
            (_ (setcdr (assq 'reads operation) (list outside)))
            (_ (setcdr (assq 'writes operation) nil))
            (prepared (che-tool-caller--prepare-call
                       (che-tool-forge-get 'process_run)
                       (list :name "process_run" :arguments operation))))
       (should (che-approval-tool-required-p
                (plist-get prepared :tool) (plist-get prepared :call)))))))

(ert-deftest che-tool-process-contained-read-keeps-automatic-isolation ()
  "A contained read still needs no additional approval."
  (che-test-with-temp-dir
   (let* ((che-files-allowed-directories (list temp-dir))
          (operation (copy-tree (che-tool-process-test--run-operation
                                 temp-dir "/usr/bin/printf" '("ok"))))
          (_ (setcdr (assq 'writes operation) nil))
          (prepared (che-tool-caller--prepare-call
                     (che-tool-forge-get 'process_run)
                     (list :name "process_run" :arguments operation))))
     (should-not (che-approval-tool-required-p
                  (plist-get prepared :tool) (plist-get prepared :call))))))

(ert-deftest che-tool-process-prepares-dynamic-effects-before-approval ()
  "Approval receives canonical arguments and effects derived from writes."
  (che-test-with-temp-dir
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
          (che-files-allowed-directories (list temp-dir))
          (che-tool-caller-current-session (make-che-session :id "process"))
          (prepared
           (che-tool-caller--prepare-call
            (che-tool-forge-get 'process_run) call))
          (tool (plist-get prepared :tool))
          (approved-call (plist-get prepared :call))
          (plan (cdr (assoc "__normalized_plan"
                            (plist-get approved-call :arguments)))))
     (should (equal (che-forged-tool-effects tool) '(read write)))
     (should (equal (alist-get 'operation plan) "process_run"))
     (should (= (length (alist-get 'digest plan)) 64))
     (should (equal (che-tool-process-call-write-paths approved-call)
                    (list (file-truename
                           (expand-file-name "result.txt" temp-dir))))))))

(ert-deftest che-tool-process-prepares-provider-list-pipeline-shape ()
  "Decoded JSON arrays represented as lists retain nested object structure."
  (che-test-with-temp-dir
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
           (che-tool-caller--prepare-call
            (che-tool-forge-get 'process_pipeline) call))
          (plan (cdr (assoc "__normalized_plan"
                            (plist-get (plist-get prepared :call) :arguments)))))
     (should (= (length (alist-get 'stages plan)) 2))
     (should (equal (alist-get 'id (car (alist-get 'stages plan))) "one")))))

(ert-deftest che-tool-process-caller-authorizes-the-normalized-plan ()
  "The shared caller sends derived effects and canonical arguments to approval."
  (che-test-with-temp-dir
   (let* ((session (make-che-session :id "process-approval"))
          (che-files-allowed-directories (list temp-dir))
          approved-tool approved-call result)
     (cl-letf (((symbol-function 'che-approval-authorize-async)
                (lambda (tool call _session _observer callback)
                  (setq approved-tool tool approved-call call)
                  (funcall callback nil "test stop" nil)
                  nil)))
       (che-tool-caller-execute-async
        (list :id "approval-call" :name "process_run"
              :arguments
              (che-tool-process-test--with-writes
               (che-tool-process-test--run-operation
                temp-dir "/usr/bin/printf" '("ok"))
               '("result.txt")))
        session nil (lambda (value) (setq result value)) #'ert-fail))
     (should (equal (che-forged-tool-effects approved-tool) '(read write)))
     (should (assoc "__normalized_plan" (plist-get approved-call :arguments)))
     (should (string-match-p "Denied:" result)))))

(ert-deftest che-tool-process-preserves-outside-resources-for-approval ()
  "Preparation exposes the complete plan instead of denying it before approval."
  (che-test-with-temp-dir
   (let* ((outside (make-temp-file "che-process-outside-" t))
          (che-files-allowed-directories (list temp-dir))
          (che-tool-caller-current-session (make-che-session :id "process"))
          prepared)
     (unwind-protect
         (progn
           (setq prepared
                 (che-tool-caller--prepare-call
                  (che-tool-forge-get 'process_run)
                  (list :name "process_run"
                        :arguments
                        (che-tool-process-test--run-operation
                         outside "/usr/bin/printf" '("no")))))
           (should (plist-get prepared :call)))
       (when (file-directory-p outside) (delete-directory outside t))))))

(ert-deftest che-tool-process-automatic-call-enforces-session-boundary ()
  "A process allowed only by deterministic rules remains inside its session."
  (che-test-with-temp-dir
   (let* ((che-approval-mode 'manual)
          (outside (make-temp-file "che-process-outside-" t))
          (che-files-allowed-directories (list temp-dir))
          (che-tool-caller-current-session (make-che-session :id "process")))
     (unwind-protect
         (should-error
          (che-tool-process--run-async
           (list
            (che-process-plan-normalize
             (che-tool-process-test--run-operation
              outside "/usr/bin/printf" '("no"))))
           #'ignore #'ignore)
          :type 'error)
       (when (file-directory-p outside) (delete-directory outside t))))))

(ert-deftest che-tool-process-explicit-approval-uses-normal-host-request ()
  "A specifically approved process uses local backend and inherited environment."
  (che-test-with-temp-dir
   (let* ((che-approval-consent 'human)
          (che-tool-caller-current-session (make-che-session :id "process"))
          (process-environment '("HOME=/real/home" "PATH=/real/bin" "TOKEN=hidden"))
          (plan (che-process-plan-normalize
                 (che-tool-process-test--run-operation
                  temp-dir "/usr/bin/printf" '("ok"))))
          (request (che-tool-process--stage-request
                    plan (car (alist-get 'stages plan)) 0)))
     (should (eq (che-execution-request-backend request) 'local))
     (should (eq (che-execution-request-policy request) 'local))
     (should (equal (che-execution-request-environment request)
                    process-environment)))))

(ert-deftest che-tool-process-rule-approval-keeps-isolated-request ()
  "Automatic approval does not silently widen the command environment."
  (che-test-with-temp-dir
   (let* ((che-approval-mode 'manual)
          (che-approval-consent 'rule)
          (process-environment '("HOME=/real/home" "PATH=/real/bin" "TOKEN=hidden"))
          (plan (che-process-plan-normalize
                 (che-tool-process-test--run-operation
                  temp-dir "/usr/bin/printf" '("ok"))))
          (request (che-tool-process--stage-request
                    plan (car (alist-get 'stages plan)) 0)))
     (should-not (eq (che-execution-request-backend request) 'local))
     (should (eq (che-execution-request-policy request) 'build))
     (should (equal (che-execution-request-environment request)
                    '("PATH=/real/bin"))))))

(ert-deftest che-tool-process-runs-direct-executable-through-durable-runtime ()
  "One typed stage returns output and leaves one completed execution record."
  (che-test-with-temp-dir
   (let ((che-execution-directory (expand-file-name "executions/" che-state-dir))
         (che-execution-auto-save nil)
         (che-execution--records (make-hash-table :test 'equal)))
     (let* ((result
             (che-tool-process-test--run
              (che-tool-process-test--run-operation
               temp-dir "/usr/bin/printf" '("hello"))))
            (stage (car (alist-get 'stages result))))
       (should (equal (alist-get 'stdout stage) "hello"))
       (should (equal (alist-get 'status stage) "completed"))
       (should (= (hash-table-count che-execution--records) 1))))))

(ert-deftest che-tool-process-reports-nonzero-stage-as-a-durable-failure ()
  "A nonzero stage fails the operation and retains its execution record."
  (che-test-with-temp-dir
   (let ((che-execution-directory (expand-file-name "executions/" che-state-dir))
         (che-execution-auto-save nil)
         (che-execution--records (make-hash-table :test 'equal)))
     (let ((failure
            (che-tool-process-test--fail
             (che-tool-process-test--run-operation
              temp-dir "/usr/bin/false" nil))))
       (should (string-match-p "Typed process failed" failure))
       (let ((record (car (hash-table-values che-execution--records))))
         (should (eq (che-execution-record-status record) 'failed)))))))

(ert-deftest che-tool-process-runs-linear-pipeline-and-redirection ()
  "Pipeline bytes flow in declaration order and explicit output is complete."
  (che-test-with-temp-dir
   (let ((che-execution-directory (expand-file-name "executions/" che-state-dir))
         (che-execution-auto-save nil)
         (che-execution--records (make-hash-table :test 'equal))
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
             (che-tool-process-test--run
              `((operation . "process_pipeline")
                (stages . (,first ,second))
                (pipes . (((fromStage . "source") (fromStream . "stdout")
                            (toStage . "upper") (toStream . "stdin"))))))))
       (should (= (length (alist-get 'stages result)) 2))
       (should (= (hash-table-count che-execution--records) 2))
       (should (equal (with-temp-buffer
                        (insert-file-contents output)
                        (buffer-string))
                      "ALPHA\nBETA\n"))))))

(defun che-tool-process-test--readiness-pipeline (directory)
  "Return a two-stage file-input pipeline under DIRECTORY."
  `((operation . "process_pipeline")
    (stages . (((id . "source") (executable . "/bin/cat") (argv . ())
                (directory . ,directory) (environmentKeys . ("PATH"))
                (timeoutMs . 3000) (reads . (".")) (writes . ())
                (stdin . ((kind . "file") (path . "input.txt"))))
               ((id . "upper") (executable . "/usr/bin/tr") (argv . ("a-z" "A-Z"))
                (directory . ,directory) (environmentKeys . ("PATH"))
                (timeoutMs . 3000) (reads . (".")) (writes . ()))))
    (pipes . (((fromStage . "source") (fromStream . "stdout")
               (toStage . "upper") (toStream . "stdin"))))))

(ert-deftest che-tool-process-delayed-readiness-chains-before-input ()
  "Native stdin stays complete while readiness is withheld and timers run."
  (che-test-with-temp-dir
   (let ((che-execution-auto-save nil)
         (che-execution--records (make-hash-table :test 'equal))
         (start (symbol-function 'che-execution-start))
         timers created notified upstream-before-ready result (ticks 0) ticker)
     (with-temp-file (expand-file-name "input.txt" temp-dir)
       (insert "alpha\nbeta\n"))
     (unwind-protect
         (cl-letf (((symbol-function 'che-execution-start)
                    (lambda (request &rest options)
                      (let ((index (alist-get 'stageIndex
                                              (che-execution-request-metadata request)))
                            (ready (plist-get options :on-start)))
                        (when (and (= index 0) (not (member 1 notified)))
                          (setq upstream-before-ready t))
                        (push index created)
                        (apply start request
                               (plist-put options :on-start
                                          (lambda (record process)
                                            (push (run-at-time
                                                   0.04 nil
                                                   (lambda ()
                                                     (push index notified)
                                                     (funcall ready record process)))
                                                  timers)))))))
                   ((symbol-function 'che-execution-native-handle)
                    (lambda (&rest _args) (error "Immediate handle assumption"))))
           (setq ticker (run-at-time 0.005 0.005 (lambda () (cl-incf ticks))))
           (setq result (che-tool-process-test--run
                         (che-tool-process-test--readiness-pipeline temp-dir)))
           (should-not upstream-before-ready)
           (should (equal (reverse created) '(1 0)))
           (should (equal (reverse notified) '(1 0)))
           (should (equal (alist-get 'stdout (cadr (alist-get 'stages result)))
                          "ALPHA\nBETA\n"))
           (should (> ticks 5)))
       (when ticker (cancel-timer ticker))
       (dolist (timer timers) (cancel-timer timer))
       (maphash (lambda (_id record)
                  (when (che-execution-live-p record) (che-execution-cancel record)))
                che-execution--records)))))

(ert-deftest che-tool-process-cancel-before-readiness-fences-late-start ()
  "Cancellation settles once and late readiness cannot admit the upstream."
  (che-test-with-temp-dir
   (let ((che-execution-auto-save nil)
         (che-execution--records (make-hash-table :test 'equal))
         (start (symbol-function 'che-execution-start))
         timers handle created delivered (calls 0) result failure
         (foreign (make-pipe-process :name "foreign-pipeline-fixture" :noquery t)))
     (with-temp-file (expand-file-name "input.txt" temp-dir) (insert "never sent"))
     (unwind-protect
         (cl-letf (((symbol-function 'che-execution-start)
                    (lambda (request &rest options)
                      (let ((ready (plist-get options :on-start)))
                        (push (alist-get 'stageIndex
                                        (che-execution-request-metadata request)) created)
                        (apply start request
                               (plist-put options :on-start
                                          (lambda (record process)
                                            (push (run-at-time
                                                   0.04 nil
                                                   (lambda ()
                                                     (setq delivered t)
                                                     (funcall ready record process)))
                                                  timers))))))))
           (setq handle
                 (che-tool-process--run-async
                  (list (che-process-plan-normalize
                         (che-tool-process-test--readiness-pipeline temp-dir)))
                  (lambda (value) (setq result value))
                  (lambda (text) (cl-incf calls) (setq failure text))))
           (should (equal created '(1)))
           (funcall (plist-get handle :cancel))
           (funcall (plist-get handle :cancel))
           (let ((deadline (+ (float-time) 2)))
             (while (and (not delivered) (< (float-time) deadline))
               (accept-process-output nil 0.01)))
           (should delivered)
           (should (= calls 1))
           (should failure)
           (should-not result)
           (should (equal created '(1)))
           (should (process-live-p foreign))
           (should-not (seq-some #'che-execution-live-p
                                 (hash-table-values che-execution--records))))
       (dolist (timer timers) (cancel-timer timer))
       (maphash (lambda (_id record)
                  (when (che-execution-live-p record) (che-execution-cancel record)))
                che-execution--records)
       (when (process-live-p foreign) (delete-process foreign))))))

(ert-deftest che-tool-process-checkpoint-tracks-declared-write-targets ()
  "Typed process writes participate in checkpoint ownership and change facts."
  (che-test-with-temp-dir
   (let* ((che-checkpoint-directory
           (expand-file-name "checkpoints/" che-state-dir))
          (che-checkpoint--registry (make-hash-table :test 'equal))
          (che-changed-files--registry (make-hash-table :test 'equal))
          (che-files-allowed-directories (list temp-dir))
          (session (che-session-create "Process checkpoint" 'test-model))
          (path (expand-file-name "result.txt" temp-dir))
          (call
           (list :name "process_run"
                 :arguments
                 (che-tool-process-test--with-writes
                  (che-tool-process-test--run-operation
                   temp-dir "/usr/bin/printf" '("changed"))
                  '("result.txt")))))
     (che-session-metadata-set session 'project-root temp-dir)
     (che-session-metadata-set session 'working-directory temp-dir)
     (che-checkpoint-create session :turn-id 1)
     (che-checkpoint-before-tool session 1 call)
     (with-temp-file path (insert "changed"))
     (should (eq (che-checkpoint-tool-change-status session 1 call) 'changed))
     (che-checkpoint-complete-tool session 1 call)
     (should (equal (mapcar #'che-changed-file-entry-path
                            (che-changed-file-ledger-entries
                             (che-changed-files-current session)))
                    '("result.txt"))))))


(ert-deftest che-tool-process-keeps-truncated-output-reachable ()
  "A long stream keeps its ends and the whole of it lands in a spill file.

The preview used to keep only the first characters, so the tail of a build log
-- the part that says what failed -- was dropped with no way to reach it."
  (che-test-with-temp-dir
   (let ((che-execution-directory (expand-file-name "executions/" che-state-dir))
         (che-execution-auto-save nil)
         (che-execution--records (make-hash-table :test 'equal)))
     (let* ((result
             (che-tool-process-test--run
              (che-tool-process-test--run-operation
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
           (should (string-suffix-p "3000\n" (buffer-string)))
           (should (equal (buffer-string)
                          (mapconcat (lambda (n) (format "%d\n" n))
                                     (number-sequence 1 3000) "")))))))))


(ert-deftest che-tool-process-spill-keeps-octets-without-coding-prompt ()
  "Spilling arbitrary octets never invokes interactive encoding selection."
  (let* ((bytes (concat (encode-coding-string "字🌍" 'utf-8)
                        (unibyte-string 255 0 226)))
         spill)
    (unwind-protect
        (cl-letf (((symbol-function 'select-safe-coding-system)
                   (lambda (&rest _) (ert-fail "interactive coding selection"))))
          (setq spill (che-tool-process--spill-create
                       (substring bytes 0 2) (substring bytes 2 5)))
          (setq spill (che-tool-process--spill-append spill (substring bytes 5)))
          (should (= (cdr spill) (length bytes)))
          (with-temp-buffer
            (set-buffer-multibyte nil)
            (insert-file-contents-literally (car spill))
            (should (equal (buffer-string) bytes))))
      (when spill (delete-file (car spill))))))

(ert-deftest che-tool-process-unicode-overflow-keeps-full-output-and-safe-preview ()
  "A real Unicode child stream spills exactly and yields encodable preview text."
  (che-test-with-temp-dir
   (let* ((che-execution-auto-save nil)
          (che-execution--records (make-hash-table :test 'equal))
          (che-tool-process-preview-max-chars 64)
          (text (apply #'concat (make-list 600 "字🌍")))
          (result (che-tool-process-test--run
                   (che-tool-process-test--run-operation
                    temp-dir "/usr/bin/printf" (list "%s" text))))
          (preview (alist-get 'stdout (car (alist-get 'stages result))))
          path)
     (unwind-protect
         (progn
           (should (string-match "full output saved to \\([^]]+\\)" preview))
           (setq path (match-string 1 preview))
           (with-temp-buffer
             (set-buffer-multibyte nil)
             (insert-file-contents-literally path)
             (should (equal (buffer-string) (encode-coding-string text 'utf-8))))
           (should (seq-every-p (lambda (char) (<= char #x10ffff)) preview)))
       (when path (delete-file path))))))

(provide 'test-che-tool-process)
;;; test-che-tool-process.el ends here

(ert-deftest che-tool-process-no-input-preserves-already-exited-output ()
  "An early successful exit cannot be converted into an EOF transport error."
  (let* ((buffer (generate-new-buffer " *che-fast-exit*"))
         (process (make-process :name "che-fast-exit-test" :buffer buffer
                                :command '("/usr/bin/printf" "retained-output")
                                :connection-type 'pipe :noquery t)))
    (unwind-protect
        (progn
          (let ((deadline (+ (float-time) 3)))
            (while (and (process-live-p process) (< (float-time) deadline))
              (accept-process-output process 0.01)))
          (should (eq (process-status process) 'exit))
          (che-tool-process--send-input process nil)
          (should (= 0 (process-exit-status process)))
          (should (string-match-p "retained-output"
                                  (with-current-buffer buffer (buffer-string)))))
      (when (process-live-p process) (delete-process process))
      (kill-buffer buffer))))

(ert-deftest che-tool-process-no-input-eof-exit-race ()
  "Exit between liveness and EOF is benign only when no input was declared."
  (let ((live t))
    (cl-letf (((symbol-function 'process-live-p) (lambda (_) live))
              ((symbol-function 'process-send-eof)
               (lambda (_) (setq live nil) (error "Process finished"))))
      (che-tool-process--send-input 'owned-process nil))))
