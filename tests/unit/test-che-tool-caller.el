;;; test-che-tool-caller.el --- Tests for che-tool-caller -*- lexical-binding: t -*-

(require 'ert)
(require 'json)
(require 'test-helper)
(require 'che-code)
(require 'che-tool-caller)
(require 'che-tool-shell)
(require 'che-tool-process)

(ert-deftest che-tool-caller-parses-mdp-call ()
  "Test parsing the canonical textual tool-call protocol."
  (let* ((response "- tool_call:\n  - name: demo\n  - arguments:\n    - input: hello")
         (calls (che-tool-caller-parse response)))
    (should (= (length calls) 1))
    (should (string= (plist-get (car calls) :name) "demo"))
    (should (equal (plist-get (car calls) :arguments)
                   '(("input" . "hello"))))))

(ert-deftest che-tool-caller-a-multi-line-argument-arrives-as-multiple-lines ()
  "A written multi-line argument is a multi-line value.

The spec's tool-call acceptance asks for scalar and multi-line arguments to come
out of the payload unchanged; a patch or a file body written in a text protocol
is the case that matters, and an escaped newline that stayed two characters would
make every such call write `\\n` into the file."
  (let* ((response
          (concat "- tool_call:\n  - name: files_write\n  - arguments:\n"
                  "    - path: notes.txt\n"
                  "    - content: \"first line\\nsecond line\""))
         (calls (che-tool-caller-parse response)))
    (should (= 1 (length calls)))
    (let ((arguments (plist-get (car calls) :arguments)))
      (should (equal "notes.txt" (cdr (assoc "path" arguments))))
      (should (equal "first line\nsecond line"
                     (cdr (assoc "content" arguments))))
      ;; The newline is a newline, not the two characters that wrote it.
      (should (= 2 (length (split-string
                            (cdr (assoc "content" arguments)) "\n")))))))

(ert-deftest che-tool-caller-rejects-json-shaped-text ()
  "JSON inside assistant prose is not a second textual protocol."
  (should-not
   (che-tool-caller-parse
    "{\"function_call\":{\"name\":\"demo\",\"arguments\":{}}}")))

(ert-deftest che-tool-caller-a-parsed-call-arrives-with-an-id ()
  "A call read out of the reply text is persisted with its result, so it
needs the id that will pair the two in the next request.  Without one,
turns reached disk id-less and the request builder guessed twice."
  (let* ((response "- tool_call:\n  - name: demo\n  - arguments:\n    - input: hello")
         (calls (che-tool-caller-parse response)))
    (should (= (length calls) 1))
    (should (stringp (plist-get (car calls) :id)))))

(ert-deftest che-tool-caller-two-calls-to-one-tool-get-two-ids ()
  "Ids identify a call, not a tool."
  (let* ((response "# tool_calls\n\n- :\n  - name: demo\n  - arguments:\n    - n: 1\n- :\n  - name: demo\n  - arguments:\n    - n: 2")
         (calls (che-tool-caller-parse response))
         (ids (mapcar (lambda (call) (plist-get call :id)) calls)))
    (should (= (length calls) 2))
    (should (= (length (delete-dups (copy-sequence ids))) 2))))

(ert-deftest che-tool-caller-still-drops-a-call-repeated-verbatim ()
  "Ids are assigned after duplicates are dropped.

Minting them during extraction would make every call unique and quietly
turn one repeated call into two executions."
  (let* ((response "# tool_calls\n\n- :\n  - name: demo\n  - arguments:\n    - input: hello\n- :\n  - name: demo\n  - arguments:\n    - input: hello")
         (calls (che-tool-caller-parse response)))
    (should (= (length calls) 1))))

(ert-deftest che-tool-caller-normalizes-json-false-to-nil ()
  "Test JSON false values are converted to nil for tool arguments."
  (should-not (che-tool-caller--argument-value '(("recursive" . :json-false)) "recursive")))

(ert-deftest che-tool-caller-executes-tool-with-declared-parameters ()
  "Test that declared parameter names map to tool argv."
  (che-test-with-temp-dir
   (let ((che-tool-forge-directory temp-dir)
         (che-tool-forge--registry (make-hash-table :test 'eq)))
     (che-test-register-tool
      (make-che-forged-tool
       :id 'demo-tool
       :name "Demo Tool"
       :description "Echo one argument"
       :language 'elisp
       :parameters '((:name "command" :type "string" :required t))
       :compiled-function (lambda (command) (format "ran:%s" command))
       :is-active t
       :usage-count 0))
     (let ((result (che-tool-caller-execute
                    '(:name "demo-tool"
                      :arguments (("command" . "pwd"))))))
       (should (string= result "ran:pwd"))))))

(ert-deftest che-tool-caller-advertises-and-executes-only-the-current-menu ()
  "Authorized tools outside the current advertisement menu stay unavailable."
  (let* ((che-tool-forge--registry (make-hash-table :test 'eq))
         (session (make-che-session :id "tool-menu"))
         (che-tool-caller-current-session session)
         (hidden-runs 0))
    (dolist (spec `((visible . ,#'identity)
                    (hidden . ,(lambda () (cl-incf hidden-runs) "hidden"))))
      (che-test-register-tool
       (make-che-forged-tool
        :id (car spec) :name (symbol-name (car spec)) :language 'elisp
        :compiled-function (cdr spec) :is-active t :usage-count 0)))
    (che-session-set-tool-config
     session '(:enabled-tools (visible hidden) :advertised-tools (visible)))
    (should (equal '("visible")
                   (mapcar (lambda (definition)
                             (alist-get 'name (alist-get 'function definition)))
                           (append (che-tool-caller-provider-tools) nil))))
    (should (string-match-p
             "unavailable for this turn"
             (che-tool-caller-execute
              '(:name "hidden" :arguments nil) session)))
    (should (= hidden-runs 0))))

(ert-deftest che-tool-caller-omits-only-empty-schema-descriptions ()
  "Compact schemas retain useful descriptions and omit empty placeholders."
  (let* ((tool
          (make-che-forged-tool
           :id 'compact-schema :name "Compact Schema" :language 'elisp
           :parameters
           '((:name "plain" :type "string")
             (:name "explained" :type "integer"
              :description "A useful explanation"))
           :compiled-function #'ignore :is-active t))
         (properties (alist-get 'properties
                                (che-tool-caller--json-schema tool)))
         (plain (alist-get "plain" properties nil nil #'string=))
         (explained (alist-get "explained" properties nil nil #'string=)))
    (should-not (assq 'description plain))
    (should (equal "A useful explanation"
                   (alist-get 'description explained)))))

(ert-deftest che-tool-caller-rejects-mistyped-and-unknown-arguments ()
  "Test runtime validation rejects schema violations before execution."
  (che-test-with-temp-dir
   (let ((che-tool-forge-directory temp-dir)
         (che-tool-forge--registry (make-hash-table :test 'eq))
         (executions 0))
     (che-test-register-tool
      (make-che-forged-tool
       :id 'validated-tool
       :name "Validated Tool"
       :description "Validate inputs"
       :language 'elisp
       :parameters '((:name "count" :type "integer" :required t))
       :compiled-function (lambda (_count) (cl-incf executions) "ok")
       :is-active t
       :usage-count 0))
     (should
      (string-match-p
       "must be integer"
       (che-tool-caller-execute
        '(:name "validated-tool" :arguments (("count" . "one"))))))
     (should
      (string-match-p
       "Unknown arguments"
       (che-tool-caller-execute
        '(:name "validated-tool"
          :arguments (("count" . 1) ("extra" . t))))))
     (should (= executions 0)))))

(ert-deftest che-tool-caller-inspection-fails-closed-on-preparation-errors ()
  "Malformed prepared calls retain identity and conservative scheduling facts."
  (let ((che-tool-forge--registry (make-hash-table :test 'eq)))
    (che-test-register-tool
     (make-che-forged-tool
      :id 'prepared-tool :name "Prepared Tool" :language 'elisp
      :prepare-function
      (lambda (_tool _call) (error "required revision is absent"))
      :compiled-function #'ignore :is-active t))
    (let* ((call '(:id "prepare-1" :name "prepared-tool"
                       :arguments (("operation" . "write"))))
           (inspection (che-tool-caller-inspect-call call))
           (access (car (plist-get inspection :accesses))))
      (should (eq (plist-get inspection :error-type)
                  'tool-preparation-failed))
      (should (eq (plist-get inspection :call) call))
      (should (eq (plist-get access :mode) 'write))
      (should (plist-get access :exclusive))
      (should (string-match-p "required revision is absent"
                              (plist-get inspection :error-text)))
      (should (che-tool-caller-call-approval-required-p call))
      (should (equal (che-tool-caller-call-resource-accesses call)
                     (plist-get inspection :accesses))))))

(defun che-test-tool-caller--route-snapshot
    (working-directory targets &optional active-id active-root workspace)
  "Return a minimal frozen snapshot for routed tool tests."
  (che-run-capability-snapshot-create-record
   :id "snapshot-route-test"
   :revision 1
   :run-id "run-route-test"
   :facts
   `((root . ,working-directory)
     (workingDirectory . ,working-directory)
     (workTargets
      . ((revision . 1)
         (digest . "target-registry-test")
         (registered . ,(vconcat targets))
         (activeTargetId . ,active-id)
         (activeTargetRoot . ,active-root)))
     (workspace . ,workspace))
   :tool-definitions nil
   :created-at 1))

(ert-deftest che-tool-caller-routes-process-preparation-from-frozen-directory ()
  "Scheduler preparation resolves relative process directories from the run."
  (che-test-with-temp-dir
   (let* ((target (file-name-as-directory (file-truename temp-dir)))
          (nested (expand-file-name "nested" target))
          (ambient (make-temp-file "che-route-ambient-" t))
          (snapshot
           (che-test-tool-caller--route-snapshot
            nested
            (list `((id . "target-one") (root . ,target)))
            "target-one" target))
          (context (list :capability-snapshot snapshot))
          (default-directory ambient)
          inspection)
     (unwind-protect
         (progn
           (make-directory nested)
           (setq inspection
                 (che-tool-caller-inspect-call
                  '(:id "process-route" :name "process_run"
                    :arguments
                    ((operation . "process_run")
                     (executable . "git") (argv . ("status" "--short"))
                     (directory . ".") (environmentKeys . ("PATH"))
                     (timeoutMs . 30000) (reads . (".")) (writes . ())))
                  context))
           (should-not (plist-get inspection :error))
           (let* ((call (plist-get inspection :call))
                  (route (plist-get call :route))
                  (plan (cdr (assoc "__normalized_plan"
                                    (plist-get call :arguments))))
                  (stage (car (alist-get 'stages plan))))
             (should (equal (plist-get route :target-id) "target-one"))
             (should (equal (plist-get route :effective-directory)
                            (file-name-as-directory (file-truename nested))))
             (should (equal (alist-get 'directory stage)
                            (file-name-as-directory (file-truename nested))))))
       (delete-directory ambient t)))))

(ert-deftest che-tool-caller-refuses-routed-write-without-active-target ()
  "A frozen but unselected target registry cannot own a file write."
  (che-test-with-temp-dir
   (let* ((root (file-name-as-directory (file-truename temp-dir)))
          (snapshot
           (che-test-tool-caller--route-snapshot
            root (list `((id . "target-one") (root . ,root)))))
          (inspection
           (che-tool-caller-inspect-call
            '(:id "write-no-target" :name "files_write"
              :arguments (("path" . "new.txt") ("content" . "value")))
            (list :capability-snapshot snapshot))))
     (should (eq (plist-get inspection :error-type) 'tool-route-invalid))
     (should (string-match-p "active work target"
                             (plist-get inspection :error-text)))
     (should-not (file-exists-p (expand-file-name "new.txt" root))))))

(ert-deftest che-tool-caller-refuses-write-outside-frozen-active-target ()
  "Configured roots cannot widen one active target's write boundary."
  (che-test-with-temp-dir
   (let* ((root (file-name-as-directory (file-truename temp-dir)))
          (outside (make-temp-file "che-route-outside-" t))
          (snapshot
           (che-test-tool-caller--route-snapshot
            root (list `((id . "target-one") (root . ,root)))
            "target-one" root))
          inspection)
     (unwind-protect
         (progn
           (setq inspection
                 (che-tool-caller-inspect-call
                  `(:id "write-outside" :name "files_write"
                    :arguments
                    (("path" . ,(expand-file-name "outside.txt" outside))
                     ("content" . "value")))
                  (list :capability-snapshot snapshot)))
           (should (eq (plist-get inspection :error-type)
                       'tool-route-invalid))
           (should (string-match-p "outside the active work target"
                                   (plist-get inspection :error-text))))
       (delete-directory outside t)))))

(ert-deftest che-tool-caller-active-target-excludes-other-read-roots ()
  "An active route cannot read a sibling target or globally configured root."
  (che-test-with-temp-dir
   (let* ((active (expand-file-name "active" temp-dir))
          (sibling (expand-file-name "sibling" temp-dir))
          (global (expand-file-name "global" temp-dir)))
     (dolist (directory (list active sibling global))
       (make-directory directory)
       (with-temp-file (expand-file-name "value.txt" directory)
         (insert "value")))
     (let* ((active-root (file-name-as-directory (file-truename active)))
            (sibling-root (file-name-as-directory (file-truename sibling)))
            (global-root (file-name-as-directory (file-truename global)))
            (snapshot
             (che-test-tool-caller--route-snapshot
              active-root
              (list `((id . "target-active") (root . ,active-root))
                    `((id . "target-sibling") (root . ,sibling-root)))
              "target-active" active-root))
            (che-files-allowed-directories (list global-root))
            (context (list :capability-snapshot snapshot)))
       (dolist (case
                `(("files_read" (("path" . ,(expand-file-name
                                             "value.txt" sibling-root))))
                  ("open_file" (("path" . ,(expand-file-name
                                             "value.txt" global-root))))
                  ("files_list" (("directory" . ,sibling-root)))))
         (let ((inspection
                (che-tool-caller-inspect-call
                 (list :id (concat "outside-" (car case))
                       :name (car case) :arguments (cadr case))
                 context)))
           (should (eq (plist-get inspection :error-type)
                       'tool-route-invalid))
           (should (string-match-p "outside allowed directories"
                                   (plist-get inspection :error-text)))))))))

(ert-deftest che-tool-caller-defers-process-boundary-until-after-approval ()
  "A complete typed process proposal reaches approval before boundary selection."
  (che-test-with-temp-dir
   (let* ((active (expand-file-name "active" temp-dir))
          (sibling (expand-file-name "sibling" temp-dir)))
     (make-directory active)
     (make-directory sibling)
     (let* ((active-root (file-name-as-directory (file-truename active)))
            (sibling-root (file-name-as-directory (file-truename sibling)))
            (snapshot
             (che-test-tool-caller--route-snapshot
              active-root
              (list `((id . "target-active") (root . ,active-root))
                    `((id . "target-sibling") (root . ,sibling-root)))
              "target-active" active-root))
            (inspection
             (che-tool-caller-inspect-call
              `(:id "process-read-outside" :name "process_run"
                :arguments
                (("operation" . "process_run")
                 ("executable" . "wc")
                 ("argv" . ["-c" ,(expand-file-name "value.txt" sibling-root)])
                 ("directory" . ,active-root)
                 ("environmentKeys" . ["PATH"])
                 ("timeoutMs" . 3000)
                 ("reads" . [,(expand-file-name "value.txt" sibling-root)])
                 ("writes" . [])))
              (list :capability-snapshot snapshot))))
       (should-not (plist-get inspection :error))
       (should (equal (plist-get (plist-get inspection :call) :route)
                      (plist-get inspection :route)))))))

(ert-deftest che-tool-caller-unselected-route-allows-bounded-read-only-scope ()
  "Registered targets and the frozen cwd remain inspectable before selection."
  (che-test-with-temp-dir
   (let* ((root (file-name-as-directory (file-truename temp-dir)))
          (path (expand-file-name "value.txt" root))
          (snapshot
           (che-test-tool-caller--route-snapshot
            root (list `((id . "target-one") (root . ,root)))))
          inspection)
     (with-temp-file path (insert "value"))
     (setq inspection
           (che-tool-caller-inspect-call
            '(:id "read-before-selection" :name "files_read"
              :arguments (("path" . "value.txt")))
            (list :capability-snapshot snapshot)))
     (should-not (plist-get inspection :error))
     (should-not (plist-get (plist-get inspection :route) :target-id)))))

(ert-deftest che-tool-caller-routes-active-target-write-into-owned-workspace ()
  "A matching owned workspace replaces its source target as the effect root."
  (che-test-with-temp-dir
   (let* ((source (file-name-as-directory (file-truename temp-dir)))
          (workspace (make-temp-file "che-route-workspace-" t))
          (workspace-root
           (file-name-as-directory (file-truename workspace)))
          (snapshot
           (che-test-tool-caller--route-snapshot
            workspace-root
            (list `((id . "target-one") (root . ,source)))
            "target-one" source
            `((id . "workspace-one") (status . owned-active)
              (path . ,workspace-root) (sourceRoot . ,source))))
          inspection)
     (unwind-protect
         (progn
           (setq inspection
                 (che-tool-caller-inspect-call
                  '(:id "write-workspace" :name "files_write"
                    :arguments
                    (("path" . "new.txt") ("content" . "value")))
                  (list :capability-snapshot snapshot)))
           (should-not (plist-get inspection :error))
           (let ((route (plist-get (plist-get inspection :call) :route)))
             (should (equal (plist-get route :target-id) "target-one"))
             (should (equal (plist-get route :workspace-id) "workspace-one"))
             (should (equal (plist-get route :effect-root) workspace-root))))
       (delete-directory workspace t)))))

(ert-deftest che-tool-caller-reports-corrupt-frozen-route-as-tool-error ()
  "A dangling active target cannot escape scheduler inspection as a signal."
  (che-test-with-temp-dir
   (let* ((root (file-name-as-directory (file-truename temp-dir)))
          (snapshot
           (che-test-tool-caller--route-snapshot
            root (list `((id . "target-one") (root . ,root)))
            "target-missing" root))
          (inspection
           (che-tool-caller-inspect-call
            '(:id "route-corrupt" :name "files_read"
              :arguments (("path" . "README.md")))
            (list :capability-snapshot snapshot))))
     (should (eq (plist-get inspection :error-type) 'tool-route-invalid))
     (should (string-match-p "absent from the frozen registry"
                             (plist-get inspection :error-text))))))

(ert-deftest che-tool-caller-classifies-restart-idempotency-conservatively ()
  "Explicit contracts win; undeclared effects default to no automatic replay."
  (let ((che-tool-forge--registry (make-hash-table :test 'eq)))
    (dolist
        (tool
         (list
          (make-che-forged-tool
           :id 'read-tool :name "Read" :language 'elisp
           :effects '(read) :compiled-function #'ignore :is-active t)
          (make-che-forged-tool
           :id 'write-tool :name "Write" :language 'elisp
           :effects '(write) :compiled-function #'ignore :is-active t)
          (make-che-forged-tool
           :id 'declared-tool :name "Declared" :language 'elisp
           :effects '(write) :idempotency 'idempotent
           :compiled-function #'ignore :is-active t)))
      (che-test-register-tool tool))
    (should
     (eq 'read-only
         (che-tool-caller-inspection-idempotency
          (che-tool-caller-inspect-call
           '(:id "read" :name "read-tool" :arguments nil)))))
    (should
     (eq 'non-idempotent
         (che-tool-caller-inspection-idempotency
          (che-tool-caller-inspect-call
           '(:id "write" :name "write-tool" :arguments nil)))))
    (should
     (eq 'idempotent
         (che-tool-caller-inspection-idempotency
          (che-tool-caller-inspect-call
           '(:id "declared" :name "declared-tool" :arguments nil)))))))

(ert-deftest che-tool-caller-async-preparation-errors-use-the-tool-callback ()
  "Preparation failures are typed tool errors, not escaped callback errors."
  (let ((che-tool-forge--registry (make-hash-table :test 'eq))
        events
        success-result
        error-result)
    (che-test-register-tool
     (make-che-forged-tool
      :id 'prepared-tool :name "Prepared Tool" :language 'elisp
      :prepare-function
      (lambda (_tool _call) (error "required revision is absent"))
      :compiled-function #'ignore :is-active t))
    (should
     (listp
      (che-tool-caller-execute-async
       '(:id "prepare-2" :name "prepared-tool" :arguments nil)
       nil (lambda (event) (push event events))
       (lambda (result) (setq success-result result))
       (lambda (result) (setq error-result result)))))
    (should-not success-result)
    (should (string-match-p "preparation failed" error-result))
    (let ((event (car events)))
      (should (eq (plist-get event :type) 'tool-error))
      (should (eq (plist-get event :error-type)
                  'tool-preparation-failed)))))

(ert-deftest che-tool-caller-accepts-required-json-false ()
  "Test required booleans distinguish false from a missing argument."
  (che-test-with-temp-dir
   (let ((che-tool-forge-directory temp-dir)
         (che-tool-forge--registry (make-hash-table :test 'eq)))
     (che-test-register-tool
      (make-che-forged-tool
       :id 'boolean-tool
       :name "Boolean Tool"
       :description "Accept false"
       :language 'elisp
       :parameters '((:name "enabled" :type "boolean" :required t))
       :compiled-function (lambda (enabled) (if enabled "true" "false"))
       :is-active t
       :usage-count 0))
     (should
      (string=
       (che-tool-caller-execute
        '(:name "boolean-tool"
          :arguments (("enabled" . :json-false))))
       "false")))))

(ert-deftest che-tool-caller-zero-argument-tools-reject-extra-input ()
  "Test zero-argument tools enforce additionalProperties false at runtime."
  (che-test-with-temp-dir
   (let ((che-tool-forge-directory temp-dir)
         (che-tool-forge--registry (make-hash-table :test 'eq))
         (executed nil))
     (che-test-register-tool
      (make-che-forged-tool
       :id 'zero-tool
       :name "Zero Tool"
       :description "Accept no arguments"
       :language 'elisp
       :parameters nil
       :compiled-function (lambda () (setq executed t) "ok")
       :is-active t
       :usage-count 0))
     (should
      (string-match-p
       "Unknown arguments"
       (che-tool-caller-execute
        '(:name "zero-tool" :arguments (("input" . "unexpected"))))))
     (should-not executed))))

(ert-deftest che-tool-caller-builds-prompt-with-real-argument-names ()
  "Test that the system prompt advertises declared argument names."
  (che-test-with-temp-dir
   (let ((che-tool-forge-directory temp-dir)
         (che-tool-forge--registry (make-hash-table :test 'eq)))
     (che-test-register-tool
      (make-che-forged-tool
       :id 'demo-tool
       :name "Demo Tool"
       :description "Echo one argument"
       :language 'elisp
       :parameters '((:name "command" :type "string" :required t))
       :compiled-function (lambda (_command) "ok")
       :is-active t
       :usage-count 0))
     (cl-letf (((symbol-value 'che-agent-native-tools) nil))
       (let ((prompt (che-tool-caller-build-system-prompt "Base")))
         (should (string-match-p "\"command\"" prompt))
         (should (string-match-p "demo-tool" prompt)))))))

(ert-deftest che-tool-caller-hides-session-disabled-tools ()
  "Test per-session overlays filter provider-visible tools."
  (che-test-with-temp-dir
   (let ((che-tool-forge-directory temp-dir)
         (che-tool-forge--registry (make-hash-table :test 'eq))
         (che-tool-caller-current-session
          (make-che-session
           :id "session"
           :tool-config '(:disabled-tools (demo-tool)))))
     (che-test-register-tool
      (make-che-forged-tool
       :id 'demo-tool
       :name "Demo Tool"
       :description "Echo one argument"
       :language 'elisp
       :parameters '((:name "command" :type "string" :required t))
       :compiled-function (lambda (_command) "ok")
       :is-active t
       :usage-count 0))
     (cl-letf (((symbol-value 'che-agent-native-tools) nil))
       (let ((prompt (che-tool-caller-build-system-prompt "Base")))
         (should-not (string-match-p "demo-tool" prompt)))))))

(ert-deftest che-tool-caller-refuses-session-disabled-execution ()
  "Test per-session overlays block direct tool execution."
  (che-test-with-temp-dir
   (let ((che-tool-forge-directory temp-dir)
         (che-tool-forge--registry (make-hash-table :test 'eq))
         (session (make-che-session
                   :id "session"
                   :tool-config '(:disabled-tools (demo-tool))))
         events)
     (che-test-register-tool
      (make-che-forged-tool
       :id 'demo-tool
       :name "Demo Tool"
       :description "Echo one argument"
       :language 'elisp
       :parameters '((:name "command" :type "string" :required t))
       :compiled-function (lambda (_command) "should not run")
       :is-active t
       :usage-count 0))
     (let ((result (che-tool-caller-execute
                    '(:name "demo-tool"
                      :arguments (("command" . "pwd")))
                    session
                    (lambda (event) (push event events)))))
       (should (string-match-p "disabled for this session" result))
       (should (seq-find (lambda (event)
                           (and (eq (plist-get event :type) 'tool-error)
                                (string-match-p "disabled"
                                                (plist-get event :result-summary))))
                         events))))))

(ert-deftest che-tool-caller-never-advertises-the-human-shell-backend ()
  "The human `!' backend is not part of the Agent tool registry."
  (che-test-with-temp-dir
   (let ((che-tool-forge-directory temp-dir)
         (che-tool-forge--registry (make-hash-table :test 'eq)))
     (che-tool-process-register-built-in-tools)
     (let ((prompt (che-tool-caller-build-system-prompt "Base")))
       (should (string-match-p "process_run" prompt))
       (should-not (string-match-p "shell_execute" prompt))))))

(ert-deftest che-tool-caller-builds-prompt-with-built-in-file-tools ()
  "Test that file tools are advertised with their declared parameters."
  (let ((che-tool-forge--registry (make-hash-table :test 'eq))
        (che-tool-shell-enabled nil))
    (che-files-register-built-in-tools)
    (cl-letf (((symbol-value 'che-agent-native-tools) nil))
     (let ((prompt (che-tool-caller-build-system-prompt "Base")))
      (should (string-match-p "files_read" prompt))
      (should (string-match-p "files_find" prompt))
      (should (string-match-p "apply_patch" prompt))
      (should (string-match-p "files_find for recursive directory text search" prompt))
      (should (string-match-p "`files_grep` searches one known file path" prompt))
      (should (string-match-p "Read files before editing" prompt))
      (should (string-match-p "\"path\"" prompt))
      (should (string-match-p "Available tools:" prompt))))))

(ert-deftest che-tool-caller-orders-standing-rules-before-session-identity ()
  "Stable rules lead.  The title and the tool catalog do not."
  (let* ((che-agent-native-tools t)
         (che-tool-forge--registry (make-hash-table :test 'eq))
         (che-tool-shell-enabled nil)
         (session (make-che-session
                   :id "field-order"
                   :name "A title that changes"
                   :model-id 'kimi-code
                   :created-at (current-time)))
         (prompt (progn
                   (che-files-register-built-in-tools)
                   (che-tool-caller-build-system-prompt
                    "PERSONA" 8 session "Run Stage stays here."))))
    (should (< (string-match "PERSONA" prompt)
               (string-match "Markdown" prompt)))
    (should (< (string-match "Markdown" prompt)
               (string-match "apply_patch" prompt)))
    (should (< (string-match "apply_patch" prompt)
               (string-match "Run Stage stays here" prompt)))
    (should (< (string-match "Run Stage stays here" prompt)
               (string-match "field-order" prompt)))
    (should-not (string-match-p "Available tools:" prompt))
    (should-not (string-match-p "A title that changes" prompt))
    (should (string-match-p "provider tool list" prompt))))

(ert-deftest che-tool-caller-states-the-tool-cognition ()
  "The compact contract keeps discovery, evidence and effect boundaries."
  (let ((prompt (che-tool-caller-build-system-prompt "Base")))
    (dolist (text '("available menu" "schema" "Unknown" "authorization"))
      (should (string-match-p text prompt)))
    (should (< (string-match "Base" prompt) (string-match "Tool cognition" prompt)))
    (should (< (string-match "Tool cognition" prompt) (string-match "Markdown" prompt)))))

(ert-deftest che-tool-caller-asks-for-markdown-in-the-system-prompt ()
  "The answer format is stated, not left to the model's habit.

Every model writes Markdown by habit, and the renderer was built around
that habit, so leaving it unsaid makes the display depend on something
nobody asked for."
  (let ((che-tool-forge--registry (make-hash-table :test 'eq))
        (che-tool-shell-enabled nil)
        (che-language 'en))
    (let ((prompt (che-tool-caller-build-system-prompt "Base")))
      (should (string-match-p "Markdown" prompt)))))

(ert-deftest che-tool-caller-narrows-markdown-to-what-renders-well ()
  "Each restriction in the subset is present, and each carries its reason.

A prompt rule without a reason reads as optional."
  (let ((che-language 'en))
    (let ((note (che-tool-caller--output-format-note)))
      ;; The restrictions.
      (should (string-match-p "ATX" note))
      (should (string-match-p "level two" note))
      (should (string-match-p "hard-wrap" note))
      (should (string-match-p "names its language" note))
      (should (string-match-p "literal code or source" note))
      (should (string-match-p "rendering demonstration" note))
      (should (string-match-p "two levels" note))
      (should (string-match-p "four\n?[ ]*columns" note))
      (should (string-match-p "Inline code" note))
      (should (string-match-p "No HTML" note))
      (should (string-match-p "LaTeX" note))
      ;; The reasons, which are what stop a rule reading as optional.
      (should (string-match-p "wrapped to the window" note))
      (should (string-match-p "selects syntax highlighting" note))
      (should (string-match-p "shown as source" note))
      (should (string-match-p "does not fit a window" note))
      (should (string-match-p "not rendered\\|none of these" note)))))

(ert-deftest che-tool-caller-states-the-format-whether-or-not-tools-exist ()
  "Format is about how to answer, so it does not depend on having tools."
  (let ((che-language 'en))
    (let ((without (let ((che-tool-caller-enabled nil))
                     (che-tool-caller-build-system-prompt "Base")))
          (with (let ((che-tool-forge--registry (make-hash-table :test 'eq))
                      (che-tool-shell-enabled nil))
                  (che-files-register-built-in-tools)
                  (che-tool-caller-build-system-prompt "Base"))))
      (should (string-match-p "Markdown" without))
      (should (string-match-p "Markdown" with)))))

(ert-deftest che-tool-caller-denies-unapproved-dangerous-tool ()
  "A denied tool does not run, and the assistant is told enough to move on.

The text says the policy refused rather than the user, and names the ways
forward.  Both matter for what happens next: a person refusing means stop
and wait, a policy refusing means this route is closed and another may be
open -- and a bare \"denied\" is what sent a run round the same call for
eight minutes."
  (che-test-with-temp-dir
   (let* ((target-file (expand-file-name "blocked.txt" temp-dir))
          (che-files-allowed-directories (list temp-dir))
          (che-tool-forge--registry (make-hash-table :test 'eq))
          captured-tool)
     (che-files-register-built-in-tools)
     (cl-letf (((symbol-function 'che-approval-authorize)
                (lambda (tool _call &optional _session _observer)
                  (setq captured-tool (che-forged-tool-id tool))
                  nil)))
       (let ((result (che-tool-caller-execute
                      `(:name "files_write"
                        :arguments (("path" . ,target-file)
                                    ("content" . "blocked"))))))
         (should (eq captured-tool 'files_write))
         (should (string-match-p "Denied" result))
         (should (string-match-p "not the user declining" result))
         (should (string-match-p "different approach" result))
         ;; And it does not tell the assistant to halt: a policy denial is
         ;; usually worth working around.
         (should-not (string-match-p "STOP" result))
         (should-not (file-exists-p target-file)))))))

(ert-deftest che-tool-caller-exact-authorization-approves-file-write ()
  "Exact bounded authority lets the matching file write skip a new prompt."
  (che-test-with-authorizations
   (che-test-with-temp-dir
    (let* ((target-file (expand-file-name "docs/guide.md" temp-dir))
           (che-files-allowed-directories (list temp-dir))
           (che-tool-forge--registry (make-hash-table :test 'eq))
           (session (make-che-session :id "exact-file-write" :name "Exact"))
           (call `(:id "write-1"
                   :name "files_write"
                   :arguments (("path" . ,target-file)
                               ("content" . "hello docs"))))
           (che-approval-decision-function
            (lambda (&rest _args)
              (ert-fail "exact authorization should bypass a new prompt")))
           events)
      (che-files-register-built-in-tools)
      (let* ((tool (che-tool-forge-get 'files_write))
             (proposal
              (che-approval--authorization-proposal tool call session))
             (record
              (che-approval--authorization-record
               proposal 'human (plist-get proposal :decision-evidence-id) 3600))
             (initial-uses
              (che-authorization-record-remaining-uses record)))
        (che-authorization-add record 'session session)
        (let ((result (che-tool-caller-execute
                       call session
                       (lambda (event)
                         (push event events)))))
          (should (string-match-p "hello docs" (with-temp-buffer
                                                 (insert-file-contents target-file)
                                                 (buffer-string))))
          (should (equal (file-truename target-file)
                         (file-truename
                          (cdr (assoc "path" (che-mdp-parse result))))))
          (let ((approval (seq-find (lambda (event)
                                      (eq (plist-get event :type) 'approval))
                                    events)))
            (should (eq (plist-get approval :decision) 'authorized))
            (should (equal (plist-get approval :authorization-id)
                           (che-authorization-record-id record)))
            (should (equal (plist-get approval :operation)
                           (che-authorization-record-operation record)))
            (should (= (plist-get approval :remaining-uses)
                       (1- initial-uses))))))))))

(ert-deftest che-tool-caller-stringifies-built-in-file-results ()
  "Test that file tool results are converted to strings for follow up prompts."
  (che-test-with-temp-dir
   (let* ((source-file (expand-file-name "source.txt" temp-dir))
          (che-files-allowed-directories (list temp-dir))
          (che-tool-forge--registry (make-hash-table :test 'eq)))
     (with-temp-file source-file
       (insert "hello tool"))
     (che-files-register-built-in-tools)
     (let ((result (che-tool-caller-execute
                    `(:name "files_read"
                      :arguments (("path" . ,source-file))))))
       (should (stringp result))
       (should (equal "hello tool"
                      (cdr (assoc "content" (che-mdp-parse result)))))))))

(ert-deftest che-tool-caller-allows-code-project-root-for-file-tools ()
  "Test file tools can access the active code session project root."
  (che-test-with-temp-dir
   (let* ((project-root (expand-file-name "project" temp-dir))
          (target-file (expand-file-name "README.md" project-root))
          (che-files-allowed-directories (list temporary-file-directory))
          (che-tool-forge--registry (make-hash-table :test 'eq)))
     (make-directory project-root t)
     (with-temp-file target-file
       (insert "project read ok"))
     (che-files-register-built-in-tools)
     (with-temp-buffer
       (setq-local che--current-session
                   (che-code-session-create "Code Project" project-root nil))
       (let ((result (che-tool-caller-execute
                      `(:name "files_read"
                        :arguments (("path" . ,target-file))))))
         (should (string-match-p "project read ok" result)))))))

(ert-deftest che-tool-caller-open-file-opens-buffer-at-line ()
  "Test open_file opens a safe file and moves point to the requested line."
  (che-test-with-temp-dir
   (let* ((project-root (expand-file-name "project" temp-dir))
          (target-file (expand-file-name "README.md" project-root))
          (che-files-allowed-directories (list temporary-file-directory))
          opened-buffer)
     (make-directory project-root t)
     (with-temp-file target-file
       (insert "line1\nline2\nline3\n"))
     (che-files-register-built-in-tools)
     (with-temp-buffer
       (setq-local che--current-session
                   (che-code-session-create "Code Project" project-root nil))
       (cl-letf (((symbol-function 'pop-to-buffer)
                  (lambda (buffer &rest _args)
                    (setq opened-buffer buffer)
                    buffer)))
         (let ((result
                (che-tool-caller-execute
                 `(:name "open_file"
                   :arguments (("path" . ,target-file)
                               ("line" . 3))))))
           (should (stringp result))
           (should (string-match-p "opened" result))
           (should (buffer-live-p opened-buffer))
           (with-current-buffer opened-buffer
             (should (string= (file-truename (buffer-file-name))
                              (file-truename target-file)))
             (should (= (line-number-at-pos) 3)))))))))

(ert-deftest che-tool-caller-open-file-denies-outside-paths ()
  "Test open_file obeys file safety boundaries."
  (che-test-with-temp-dir
   (let* ((project-root (expand-file-name "project" temp-dir))
          (outside-file (expand-file-name "secret.txt" temp-dir))
          (che-files-allowed-directories (list temporary-file-directory)))
     (make-directory project-root t)
     (with-temp-file outside-file
       (insert "secret"))
     (che-files-register-built-in-tools)
     (with-temp-buffer
       (setq-local che--current-session
                   (che-code-session-create "Code Project" project-root nil))
       (let ((result
              (che-tool-caller-execute
               `(:name "open_file"
                 :arguments (("path" . ,outside-file))))))
         (should (string-match-p "Access denied\\|outside allowed directories\\|Error executing tool" result)))))))

(ert-deftest che-tool-caller-uses-project-root-as-default-execution-directory ()
  "A code session defaults execution to its project root."
  (che-test-with-temp-dir
   (let* ((project-root (expand-file-name "project" temp-dir))
          (che-files-allowed-directories (list temporary-file-directory)))
     (make-directory project-root t)
     (with-temp-buffer
       (setq-local che--current-session
                   (che-code-session-create "Code Project" project-root nil))
       (should (file-equal-p
                (che-tool-caller--execution-directory
                 che--current-session)
                project-root))))))

(ert-deftest che-tool-caller-plain-session-grants-no-project-root ()
  "A session without code capability widens nothing.

The project root used to be read from a variable only a code buffer
bound, so the check was \"is this a code buffer\".  Now every session is
in the same variable and the check has to be the capability itself."
  (che-test-with-temp-dir
   (let* ((project-root (expand-file-name "project" temp-dir))
          (che-files-allowed-directories (list temporary-file-directory))
          (che-session-auto-save nil))
     (make-directory project-root t)
     (with-temp-buffer
       ;; Code capability off, but the session does carry a root, so a
       ;; check that ignored the capability would still find it.
       (setq-local che--current-session
                   (che-session-create "Plain" 'kimi))
       (che-session-metadata-set che--current-session
                                  'project-root project-root)
       (should-not (che-tool-caller--code-project-root))
       (should-not (member project-root
                           (che-tool-caller--allowed-directories))))
     (with-temp-buffer
       (setq-local che--current-session
                   (che-code-session-create "Code" project-root nil))
       (should (file-equal-p (che-tool-caller--code-project-root)
                             project-root))
       (should (file-equal-p
                (che-tool-caller--code-project-root che--current-session)
                project-root))
       (should (seq-some
                (lambda (directory)
                  (file-equal-p directory project-root))
                (che-tool-caller--allowed-directories)))))))

(ert-deftest che-tool-caller-uses-session-working-directory-for-execution ()
  "Execution follows the working directory chosen for the session."
  (che-test-with-temp-dir
   (let* ((session-dir (expand-file-name "chosen" temp-dir))
          (che-files-allowed-directories (list temporary-file-directory))
          (che-session-auto-save nil)
          (session (che-session-create "Cwd Session" 'kimi)))
     (make-directory session-dir t)
     (che-session-set-working-directory session session-dir)
     (should (equal (file-truename
                     (directory-file-name
                      (che-tool-caller--execution-directory session)))
                    (file-truename session-dir))))))

(ert-deftest che-tool-caller-session-directory-outranks-project-root ()
  "An explicit session directory wins over the detected project root."
  (che-test-with-temp-dir
   (let* ((project-root (expand-file-name "project" temp-dir))
          (session-dir (expand-file-name "chosen" temp-dir))
          (che-files-allowed-directories (list temporary-file-directory))
          (che-session-auto-save nil)
          (session (che-session-create "Cwd Session" 'kimi)))
     (make-directory project-root t)
     (make-directory session-dir t)
     (che-session-set-working-directory session session-dir)
     (with-temp-buffer
       (setq-local che--current-session
                   (che-code-session-create "Code Project" project-root nil))
       (should (equal (file-truename
                       (directory-file-name
                        (che-tool-caller--execution-directory session)))
                      (file-truename session-dir)))))))

(ert-deftest che-tool-caller-processes-response-without-tools ()
  "Test processing a plain response."
  (let ((result nil))
    (che-tool-caller-process-response
     "Hello, how can I help?"
     (lambda (content tool-results)
       (setq result (list content tool-results))))
    (should (string= (nth 0 result) "Hello, how can I help?"))
    (should (null (nth 1 result)))))

(ert-deftest che-tool-caller-process-response-data-parses-without-executing ()
  "This function reports what the model asked for; it does not run it.

It used to hold a loop that executed each parsed call, reachable from no
caller -- the agent loop calls this only where there are no calls -- and
authorizing nothing on the way.  A route to execution that skips approval
and has no caller to keep it honest is the next hole, not dead code, so
the loop is gone and this pins that down."
  (che-test-with-temp-dir
   (let* ((target-file (expand-file-name "new.txt" temp-dir))
          (che-files-allowed-directories (list temp-dir))
          (che-tool-forge--registry (make-hash-table :test 'eq))
          (session (che-session-create "Approval Session"))
          (asked nil))
     (che-files-register-built-in-tools)
     (cl-letf (((symbol-function 'che-approval-authorize)
                (lambda (&rest _args) (setq asked t) 'human)))
       (let ((result (che-tool-caller-process-response-data
                      (format "- tool_call:\n  - name: files_write\n  - arguments:\n    - path: %s\n    - content: ok"
                              (prin1-to-string target-file))
                      session)))
         (should (= (length (plist-get result :tool-calls)) 1))
         (should (equal (plist-get (car (plist-get result :tool-calls)) :name)
                        "files_write"))
         (should-not (plist-get result :tool-results))
         (should-not (plist-get result :tool-events))
         (should-not asked)
         (should-not (file-exists-p target-file)))))))

(ert-deftest che-tool-caller-process-response-data-keeps-the-call-ids ()
  "Parsed calls are persisted beside their results and paired by id.

A text-shaped call carries no id of its own, so one is minted here.  It
has to survive this function, because the result stored against it is
matched back by that id on the next request."
  (let* ((response "Thinking about it.\n\n- tool_call:\n  - name: files_read\n  - arguments:\n    - path: fixture/x")
         (result (che-tool-caller-process-response-data response)))
    (should (equal (plist-get result :content) response))
    (let ((call (car (plist-get result :tool-calls))))
      (should (equal (plist-get call :name) "files_read"))
      (should (stringp (plist-get call :id)))
      (should-not (string-empty-p (plist-get call :id))))
    (should-not (plist-get result :parse-error))))

(ert-deftest che-tool-caller-typed-process-has-no-shell-command-context ()
  "Typed process calls carry structured arguments, not an opaque command line."
  (let ((arguments '(("executable" . "pwd")
                     ("argv" . ()))))
    (should-not (che-tool-caller--event-command-context arguments))))

(ert-deftest che-tool-caller-file-access-denied-names-a-way-forward ()
  "A refusal has to say what to do about it, by naming a command that
exists.  This hint used to advise switching to `code mode', which stopped
being a thing the reader could do when the two surfaces merged."
  (let ((che-files-allowed-directories (list temporary-file-directory))
        (che-tool-forge--registry (make-hash-table :test 'eq)))
    (che-files-register-built-in-tools)
    (let ((result (che-tool-caller-execute
                   '(:name "files_find"
                     :arguments (("directory" . "unavailable-fixture-project")
                                 ("terms" . ["StickerManager"]))))))
      (should (string-match-p "Access denied" result))
      (should (string-match-p "che-code-start" result))
      (should (string-match-p "che-code-from-chat" result))
      (should (commandp 'che-code-start))
      (should (commandp 'che-code-from-chat)))))

(ert-deftest che-tool-caller-detects-mdp-tool-call-declarations ()
  "Only structural MDP fields declare a textual tool call."
  (should (che-tool-caller--tool-call-declared-p
           "- tool_call: not-an-object"))
  (should-not (che-tool-caller--tool-call-declared-p
               "Just a normal answer mentioning tool_call."))
  (should-not (che-tool-caller--tool-call-declared-p
               "```markdown\n- tool_call:\n  - name: demo\n```")))

(ert-deftest che-tool-caller-process-response-flags-parse-error ()
  "Test that process-response-data reports parse errors for failed attempts."
  (let ((broken (che-tool-caller-process-response-data
                 "- tool_call: not-an-object"))
        (plain (che-tool-caller-process-response-data "All done."))
        (valid (che-tool-caller-process-response-data
                "- tool_call:\n  - name: demo\n  - arguments: {}")))
    (should (plist-get broken :parse-error))
    (should-not (plist-get plain :parse-error))
    (should-not (plist-get valid :parse-error))))

(ert-deftest che-tool-caller-provider-tools-are-json-objects ()
  "Test provider tool schemas encode as JSON objects, not arrays."
  (let ((che-tool-forge--registry (make-hash-table :test 'eq)))
    (che-test-register-tool
     (make-che-forged-tool
      :id 'demo-tool
      :name "Demo Tool"
      :description "Echo one argument"
      :language 'elisp
      :parameters '((:name "input" :type "string"
                     :enum ("one" "two") :required t))
      :compiled-function (lambda (input) input)
      :is-active t
      :usage-count 0))
    (let* ((tools (che-tool-caller-provider-tools))
           (encoded (json-encode tools))
           (decoded (let ((json-object-type 'alist)
                          (json-array-type 'list)
                          (json-key-type 'string))
                      (json-read-from-string encoded))))
      (should (arrayp tools))
      (should (string-match-p "\"demo-tool\"" encoded))
      (should (string-match-p "\"type\":\"function\"" encoded))
      (should (stringp (cdr (assoc "name"
                                   (cdr (assoc "function" (car decoded)))))))
      (let* ((definition (aref tools 0))
             (schema (cdr (assoc 'parameters
                                 (cdr (assoc 'function definition)))))
             (property (cdr (assoc "input"
                                   (cdr (assoc 'properties schema))))))
        (should (equal (cdr (assoc 'enum property))
                       ["one" "two"]))))))

(ert-deftest che-tool-caller-zero-arg-provider-schema-is-empty-object ()
  "Test zero-argument tools use an empty object schema."
  (let ((che-tool-forge--registry (make-hash-table :test 'eq)))
    (che-test-register-tool
     (make-che-forged-tool
      :id 'no_arg_tool
      :name "No Arg Tool"
      :description "Needs no arguments"
      :language 'elisp
      :compiled-function (lambda (&rest _) "ok")
      :is-active t
      :usage-count 0))
    (let* ((tools (che-tool-caller-provider-tools))
           (schema (cdr (assoc 'parameters
                               (cdr (assoc 'function (aref tools 0))))))
           (encoded (json-encode schema)))
      (should (string-match-p "\"properties\":{}" encoded))
      (should (string-match-p "\"required\":\\[\\]" encoded))
      (should-not (string-match-p "input" encoded)))))

(ert-deftest che-tool-forge-persists-schema-and-permission-metadata ()
  "Test forged tools reload with schema and permission metadata."
  (che-test-with-temp-dir
   (let ((che-tool-forge-directory temp-dir)
         (che-tool-forge--registry (make-hash-table :test 'eq)))
     (che-test-register-tool
      (make-che-forged-tool
       :id 'persisted_tool
       :name "Persisted Tool"
       :description "Echo one argument"
       :language 'elisp
       :source-code "(lambda (input) input)"
       :parameters '((:name "input" :type "string"
                      :enum ("one" "two")
                      :schema ((type . "string") (minLength . 1))
                      :required t))
       :owner 'persisted-owner
       :sensitivity 'personal
       :effects '(read outbound)
       :is-active t
       :usage-count 0))
     (setq che-tool-forge--registry (make-hash-table :test 'eq))
     (che-tool-forge-load-all)
     (let ((tool (che-tool-forge-get 'persisted_tool)))
       (should
        (equal (che-forged-tool-parameters tool)
               '((:name "input" :type "string"
                  :enum ("one" "two")
                  :schema (("type" . "string") ("minLength" . 1))
                  :required t))))
       (should (eq (che-forged-tool-owner tool) 'persisted-owner))
       (should (eq (che-forged-tool-sensitivity tool) 'personal))
       (should (equal (che-forged-tool-effects tool)
                      '(read outbound)))))))

(ert-deftest che-tool-caller-projects-complete-parameter-schema ()
  "A complete parameter schema reaches the provider without losing constraints."
  (let* ((schema
          '((type . "object")
            (properties
             . (("kind" . ((type . "string") (const . "run")))
                ("executable" . ((type . "string") (minLength . 1)))))
            (required . ["kind" "executable"])
            (additionalProperties . :json-false)))
         (tool
          (make-che-forged-tool
           :id 'complete-schema :name "Complete Schema" :language 'elisp
           :parameters
           `((:name "operation" :type "object" :required t :schema ,schema))
           :compiled-function #'identity :is-active t))
         (provider-schema (che-tool-caller--json-schema tool))
         (property
          (cdr (assoc "operation"
                      (cdr (assoc 'properties provider-schema))))))
    (should (equal property schema))))

(ert-deftest che-tool-caller-enforces-complete-parameter-schema-locally ()
  "Local validation enforces closed objects and scalar or array constraints."
  (let* ((schema
          '((type . "object")
            (properties
             . (("kind" . ((type . "string") (const . "run")))
                ("executable" . ((type . "string") (minLength . 1)))
                ("timeout" . ((type . "integer") (minimum . 1)))
                ("resources"
                 . ((type . "array")
                    (minItems . 1)
                    (uniqueItems . t)
                    (items . ((type . "string")))))))
            (required . ["kind" "executable" "timeout" "resources"])
            (additionalProperties . :json-false)))
         (tool
          (make-che-forged-tool
           :id 'complete-schema :name "Complete Schema" :language 'elisp
           :parameters
           `((:name "operation" :type "object" :required t :schema ,schema))
           :compiled-function #'identity :is-active t))
         (valid
          '(("operation"
             . (("kind" . "run")
                ("executable" . "git")
                ("timeout" . 10)
                ("resources" . ["repo"]))))))
    (should (equal (che-tool-caller--validate-arguments tool valid) valid))
    (should-error
     (che-tool-caller--validate-arguments
      tool '(("operation" . (("kind" . "pipeline")
                              ("executable" . "git")
                              ("timeout" . 10)
                              ("resources" . ["repo"]))))))
    (should-error
     (che-tool-caller--validate-arguments
      tool '(("operation" . (("kind" . "run")
                              ("executable" . "")
                              ("timeout" . 10)
                              ("resources" . ["repo"]))))))
    (should-error
     (che-tool-caller--validate-arguments
      tool '(("operation" . (("kind" . "run")
                              ("executable" . "git")
                              ("timeout" . 0)
                              ("resources" . ["repo"]))))))
    (should-error
     (che-tool-caller--validate-arguments
      tool '(("operation" . (("kind" . "run")
                              ("executable" . "git")
                              ("timeout" . 10)
                              ("resources" . ["repo" "repo"]))))))
    (let* ((relaxed-schema (copy-tree schema))
           (resources-schema
            (cdr (assoc "resources"
                        (cdr (assoc 'properties relaxed-schema))))))
      (setcdr (assoc 'uniqueItems resources-schema) :json-false)
      (should
       (che-tool-caller--validate-schema-value
        '((kind . "run")
          (executable . "git")
          (timeout . 10)
          (resources . ["repo" "repo"]))
        relaxed-schema
        "operation")))
    (should-error
     (che-tool-caller--validate-arguments
      tool '(("operation" . (("kind" . "run")
                              ("executable" . "git")
                              ("timeout" . 10)
                              ("resources" . ["repo"])
                              ("extra" . t))))))))

(ert-deftest che-tool-caller-validates-nested-array-object-schema ()
  "Nested provider schemas fail locally with the exact invalid item path."
  (let ((tool
         (make-che-forged-tool
          :id 'nested-tool :name "Nested" :language 'elisp
          :parameters
          '((:name "items" :type "array" :required t :min-items 1
             :items ((type . "object")
                     (properties
                      . (("title" . ((type . "string")))
                         ("acceptance" . ((type . "string")))))
                     (required . ["title" "acceptance"])
                     (additionalProperties . :json-false))))
          :compiled-function #'identity :is-active t)))
    (condition-case err
        (progn
          (che-tool-caller--validate-arguments
           tool '(("items" . ((("title" . "Implement"))))))
          (ert-fail "Expected missing nested acceptance field"))
      (error
       (should (string-match-p
                "items\\[0\\]\\.acceptance"
                (error-message-string err)))))))

(ert-deftest che-tool-caller-distinguishes-work-plan-from-plan-mode ()
  "The system prompt keeps TODO planning separate from read-only Plan Mode."
  (let ((tools
         (list
          (make-che-forged-tool
           :id 'programming_plan_create :name "Plan" :language 'elisp
           :is-active t))))
    (let ((guidance (che-tool-caller--plan-usage-guidance tools)))
      (should (string-match-p "Plans are optional" guidance))
      (should (string-match-p "available without a plan" guidance))
      (should (string-match-p "durable dependencies" guidance))
      (should-not (string-match-p "before the first action" guidance))
      (should-not (string-match-p "programming_plan_skip" guidance))
      (should (string-match-p "starts the first dependency-ready item atomically"
                              guidance))
      (should (string-match-p "control points, not narration" guidance))
      (should (string-match-p "fewest items" guidance))
      (should (string-match-p "combine related edits" guidance))
      (should (string-match-p "Complete only the active item" guidance))
      (should (string-match-p "Never batch dependent transitions" guidance))
      (should (string-match-p "returned revision" guidance))
      (should (string-match-p "Do not enter Plan Mode" guidance))
      (should (string-match-p "explicitly asks" guidance)))))

(ert-deftest che-tool-caller-prompts-for-current-run-file-observations ()
  "Resumed transcript reads cannot imply fresh edit authority in a new Run."
  (che-test-with-temp-dir
   (let ((che-tool-forge--registry (make-hash-table :test 'eq))
         (che-tool-shell-enabled nil))
     (che-files-register-built-in-tools)
     (dolist (native '(t nil))
       (let* ((che-agent-native-tools native)
              (prompt (che-tool-caller-build-system-prompt "Base")))
         (should (string-match-p "current Run" prompt))
         (should (string-match-p "Previous transcript" prompt))
         (should (string-match-p "process output" prompt))
         (should (string-match-p "file-not-read" prompt))
         (should (string-match-p "before another dependent edit" prompt)))))))

(ert-deftest che-tool-caller-describes-the-typed-verification-id-chain ()
  "Verification guidance distinguishes profiles from completed run results."
  (let ((guidance (che-tool-guidance-for-tools '(programming_verification_plan programming_verification_run programming_verification_read_result))))
    (should (string-match-p "Verification IDs are typed" guidance))
    (should (string-match-p "profile ID" guidance))
    (should (string-match-p "distinct verification ID" guidance))))

(ert-deftest che-tool-caller-keeps-guidance-after-plan-creation ()
  "An active plan keeps its transition contract without re-advertising create."
  (let ((tools
         (list
          (make-che-forged-tool
           :id 'programming_plan_transition :name "Transition"
           :language 'elisp :is-active t))))
    (let ((guidance (che-tool-caller--plan-usage-guidance tools)))
      (should (string-match-p "A durable plan already exists" guidance))
      (should (string-match-p "Do not call `programming_plan_create` again"
                              guidance))
      (should (string-match-p "programming_plan_transition" guidance))
      (should (string-match-p "returned revision" guidance))
      (should (string-match-p "close the plan and answer" guidance)))))

(ert-deftest che-tool-caller-system-prompt-uses-the-session-tool-menu ()
  "Prompt guidance and native schemas must describe the same turn menu."
  (let* ((che-tool-forge--registry (make-hash-table :test 'eq))
         (session
          (make-che-session
           :id "active-plan-menu"
           :tool-config
           '(:enabled-tools
             (programming_plan_create programming_plan_transition)
             :advertised-tools (programming_plan_transition)))))
    (dolist (id '(programming_plan_create programming_plan_transition))
      (che-test-register-tool
       (make-che-forged-tool
        :id id :name (symbol-name id) :language 'elisp
        :compiled-function #'ignore :is-active t)))
    (let ((prompt
           (che-tool-caller-build-system-prompt "Base" nil session)))
      (should (string-match-p "A durable plan already exists" prompt))
      (should (string-match-p
               "Do not call `programming_plan_create` again" prompt))
      (should (string-match-p "programming_plan_transition" prompt))
      (should-not (string-match-p "Before the first gated action" prompt)))))

(ert-deftest che-tool-caller-restores-execution-context-after-async-approval ()
  "A delayed guard verdict keeps the task correlation of the original call."
  (che-test-with-temp-dir
   (let* ((che-tool-forge--registry (make-hash-table :test 'eq))
         (read-set (make-hash-table :test 'equal))
         (root (file-name-as-directory (file-truename temp-dir)))
         (snapshot
          (che-test-tool-caller--route-snapshot
           root (list `((id . "target-one") (root . ,root)))
           "target-one" root))
         (context (list :session-id "session-1" :turn-id 7
                        :task-id "task-2" :read-set read-set
                        :capability-snapshot snapshot))
         decision
         events
         observed
         observed-route
         observed-read-set
         observed-enforcement
         observed-observation-context
         result)
     (che-test-register-tool
      (make-che-forged-tool
       :id 'context-tool
       :name "Context Tool"
       :description "Observe execution context"
       :language 'elisp
       :parameters nil
       :compiled-function
       (lambda ()
         (setq observed che-execution-current-context)
         (setq observed-route che-tool-caller-current-route)
         (setq observed-read-set che-files-current-read-set)
         (setq observed-enforcement che-files-enforce-read-set)
         (setq observed-observation-context
               che-files-current-observation-context)
         "ok")
       :is-active t
       :usage-count 0))
     (cl-letf (((symbol-function 'che-tool-caller--capability-drift)
                (lambda (&rest _args) nil))
               ((symbol-function 'che-approval-authorize-async)
                (lambda (_tool _call _session _observer callback)
                  (setq decision callback)
                  'pending-approval)))
       (che-tool-caller-execute-async
        '(:name "context-tool" :arguments nil)
        nil (lambda (event) (push event events))
        (lambda (value) (setq result value))
        #'ert-fail
        context))
     (should decision)
     (funcall decision t 'guard nil)
     (should (equal observed context))
     (should (eq observed-read-set read-set))
     (should observed-enforcement)
     (should (equal observed-observation-context context))
     (should (equal (plist-get observed-route :target-id) "target-one"))
     (should (equal (plist-get observed-route :effective-directory) root))
     (let ((event (seq-find (lambda (item)
                              (eq (plist-get item :type) 'tool-call))
                            events)))
       (should (equal (plist-get event :target-id) "target-one"))
       (should (equal (plist-get event :effective-directory) root)))
     (should (string= result "ok")))))

(ert-deftest che-tool-caller-cancellation-ignores-a-late-approval ()
  "A verdict arriving after cancellation must not start the tool."
  (let* ((che-tool-forge--registry (make-hash-table :test 'eq))
         (che-authorization--receipts (make-hash-table :test 'equal))
         decision
         approval-cancelled
         (executions 0)
         result
         receipt)
    (che-test-register-tool
     (make-che-forged-tool
      :id 'late-tool :name "Late Tool" :language 'elisp
      :compiled-function
      (lambda ()
        (cl-incf executions)
        "ran")
      :effects '(read outbound)
      :is-active t))
    (let ((digest (secure-hash 'sha256 "late-approval")))
      (setq receipt
            (che-authorization-issue-receipt
             (list :session-id "session:unbound"
                   :task-id "session:unbound"
                   :repository-id digest
                   :operation "late-tool"
                   :resource-set-digest digest
                   :command-plan-digest digest
                   :decision-evidence-id "permission-late")
             'guard)))
    (cl-letf (((symbol-function 'che-approval-authorize-async)
               (lambda (_tool _call _session _observer callback)
                 (setq decision callback)
                 (list :cancel (lambda () (setq approval-cancelled t))))))
      (let ((handle
             (che-tool-caller-execute-async
              '(:name "late-tool" :arguments nil)
              nil #'ignore (lambda (value) (setq result value)) #'ert-fail)))
        (che-tool-caller-cancel-handle handle)
        (should approval-cancelled)
        (funcall decision 'guard nil receipt)))
    (should (zerop executions))
    (should-not result)
    (should (zerop (hash-table-count che-authorization--receipts)))))

(ert-deftest che-tool-caller-cancellation-follows-the-active-stage ()
  "One stable handle cancels the tool that replaces its approval request."
  (let* ((che-tool-forge--registry (make-hash-table :test 'eq))
         decision
         approval-cancelled
         tool-cancelled)
    (che-test-register-tool
     (make-che-forged-tool
      :id 'staged-tool :name "Staged Tool" :language 'elisp
      :async-function
      (lambda (_arguments _success _error)
        (list :cancel (lambda () (setq tool-cancelled t))))
      :is-active t))
    (cl-letf (((symbol-function 'che-approval-authorize-async)
               (lambda (_tool _call _session _observer callback)
                 (setq decision callback)
                 (list :cancel (lambda () (setq approval-cancelled t))))))
      (let ((handle
             (che-tool-caller-execute-async
              '(:name "staged-tool" :arguments nil)
              nil #'ignore #'ignore #'ert-fail)))
        (funcall decision 'guard nil nil)
        (che-tool-caller-cancel-handle handle)))
    (should tool-cancelled)
    (should-not approval-cancelled)))

(ert-deftest che-tool-caller-cancellation-preserves-a-synchronous-tool-handle ()
  "Synchronous approval must not overwrite the running tool handle."
  (let* ((che-tool-forge--registry (make-hash-table :test 'eq))
         approval-cancelled
         tool-cancelled)
    (che-test-register-tool
     (make-che-forged-tool
      :id 'fast-tool :name "Fast Tool" :language 'elisp
      :async-function
      (lambda (_arguments _success _error)
        (list :cancel (lambda () (setq tool-cancelled t))))
      :is-active t))
    (cl-letf (((symbol-function 'che-approval-authorize-async)
               (lambda (_tool _call _session _observer callback)
                 (funcall callback 'rule nil nil)
                 (list :cancel (lambda () (setq approval-cancelled t))))))
      (let ((handle
             (che-tool-caller-execute-async
              '(:name "fast-tool" :arguments nil)
              nil #'ignore #'ignore #'ert-fail)))
        (che-tool-caller-cancel-handle handle)))
    (should tool-cancelled)
    (should-not approval-cancelled)))

(ert-deftest che-tool-caller-cancel-handle-reports-cancellation-failure ()
  "Cancellation failure is data so the run cannot claim a completed stop."
  (let ((outcome
         (che-tool-caller-cancel-handle
          (lambda () (error "cancel refused")))))
    (should (eq 'failed (plist-get outcome :status)))
    (should (string-match-p "cancel refused"
                            (plist-get outcome :reason)))))

(ert-deftest che-tool-caller-cancel-handle-preserves-nested-outcome ()
  "A stable wrapper must preserve the active handle's cancellation result."
  (let* ((inner '(:status failed :reason "child still running"))
         (outcome
          (che-tool-caller-cancel-handle
           (list :cancel (lambda () inner)))))
    (should (equal inner outcome))))

(ert-deftest che-tool-caller-publishes-typed-file-consistency-errors ()
  "File consistency failures retain a stable type in observer events."
  (let* ((che-tool-forge--registry (make-hash-table :test 'eq))
         events
         (tool
          (make-che-forged-tool
           :id 'stale-tool
           :name "Stale Tool"
           :description "Signal a stale file"
           :language 'elisp
           :parameters nil
           :compiled-function
           (lambda ()
             (signal 'che-files-stale-file '("stale-file: demo.txt")))
           :is-active t
           :usage-count 0)))
    (che-test-register-tool tool)
    (let ((result
           (che-tool-caller--execute-authorized
            tool '(:name "stale-tool" :arguments nil) nil
            (lambda (event) (push event events)) t)))
      (should (string-match-p "stale-file" result))
      (should (eq (plist-get (car events) :type) 'tool-error))
      (should (eq (plist-get (car events) :error-type) 'stale-file)))))

(ert-deftest che-tool-caller-structured-results-use-mdp ()
  "Structured local results carry an explicit format instead of Lisp syntax."
  (let ((text (che-tool-caller--stringify-result
               '(:status "opened" :path "demo.el" :line 3))))
    (should (eq 'mdp (get-text-property 0 'che-tool-result-format text)))
    (should-not (string-match-p "(:status" text))
    (should (equal '(("status" . "opened")
                     ("path" . "demo.el")
                     ("line" . 3))
                   (che-mdp-parse text)))))

(ert-deftest che-tool-caller-plain-results-remain-plain-text ()
  (let ((text (che-tool-caller--stringify-result "already readable")))
    (should (equal "already readable" text))
    (should-not (get-text-property 0 'che-tool-result-format text))))


(ert-deftest che-tool-caller-truncation-keeps-the-end-of-a-result ()
  "The tail survives a cut, because the status and the spill path live there.

A head-only cut dropped the `[exit status 1]` line and the path of the file
holding the rest of the output, which left the model unable to explain or
recover what it had just run."
  (let* ((text (concat (make-string 9000 ?h)
                       "\n[exit status 1]\n[full output saved to fixture/spill.log]"))
         (kept (che-tool-caller-truncate-result text 4000)))
    (should (<= (length kept) (+ 4000 80)))
    (should (string-prefix-p (make-string 100 ?h) kept))
    (should (string-match-p "characters omitted from the middle" kept))
    (should (string-match-p "\\[exit status 1\\]" kept))
    (should (string-match-p "fixture/spill.log" kept))))

(ert-deftest che-tool-caller-truncation-leaves-a-short-result-alone ()
  "Nothing is rewritten when the result already fits."
  (should (equal "short output"
                 (che-tool-caller-truncate-result "short output" 4000))))

(ert-deftest che-tool-caller-a-route-refusal-says-not-to-try-another-path ()
  "The first refusal carries the boundary, not the fifth.

A model that reads a refusal as an invitation to try another path tries the next
path, and the next: on 2026-09-16 that turned one refused tool into ten messages
of requests.  Saying it in the refusal itself is what lets the model change
approach on the first one."
  (let ((text (che-tool-caller--preparation-error-text
               '(:name "files_list")
               '(che-tool-route-invalid
                 "Access denied: path outside allowed directories"))))
    (should (string-match-p "files_list" text))
    (should (string-match-p "boundary of the current session" text))
    (should (string-match-p "Do not retry it with a different path" text))
    ;; An ordinary preparation failure is not a boundary and stays short.
    (let ((plain (che-tool-caller--preparation-error-text
                  '(:name "demo") '(error "missing argument"))))
      (should-not (string-match-p "boundary" plain)))))

(ert-deftest che-tool-caller-async-preparation-precedes-exact-approval ()
  "Approval and execution receive final observations only after preparation."
  (let ((che-tool-forge--registry (make-hash-table :test 'eq))
        ready approved ran)
    (che-test-register-tool
     (make-che-forged-tool
      :id 'observed-tool :name "Observed Tool" :language 'elisp :is-active t
      :parameters '((:name "observation" :type "string" :required nil))
      :async-prepare-function
      (lambda (_tool call success _error)
        (setq ready (lambda ()
                      (funcall success
                               (plist-put (copy-sequence call) :arguments
                                          '(("observation" . "final"))))))
        (list :cancel #'ignore))
      :async-function
      (lambda (args success _error)
        (setq ran args)
        (funcall success "ok")
        (list :cancel #'ignore))))
    (cl-letf (((symbol-function 'che-approval-authorize-async)
               (lambda (_tool call _session _observer callback)
                 (setq approved (plist-get call :arguments))
                 (funcall callback 'human "exact" nil)
                 (list :cancel #'ignore))))
      (che-tool-caller-execute-async
       '(:id "observe-1" :name "observed-tool" :arguments nil)
       nil #'ignore #'ignore #'ert-fail)
      (should-not approved)
      (should-not ran)
      (should (functionp ready))
      (funcall ready)
      (should (equal approved '(("observation" . "final"))))
      (should (equal ran '("final"))))))

(ert-deftest che-tool-caller-async-preparation-cancellation-fences-late-result ()
  "Cancelling preparation prevents a late observation from requesting approval."
  (let ((che-tool-forge--registry (make-hash-table :test 'eq))
        ready stopped approved errors)
    (che-test-register-tool
     (make-che-forged-tool
      :id 'cancel-observation :name "Cancel Observation" :language 'elisp
      :is-active t
      :async-prepare-function
      (lambda (_tool call success _error)
        (setq ready (lambda () (funcall success call)))
        (list :cancel (lambda () (setq stopped t))))
      :async-function (lambda (&rest _) (ert-fail "late execution"))))
    (cl-letf (((symbol-function 'che-approval-authorize-async)
               (lambda (&rest _) (setq approved t))))
      (let ((handle
             (che-tool-caller-execute-async
              '(:id "observe-cancel" :name "cancel-observation" :arguments nil)
              nil #'ignore #'ignore (lambda (error) (push error errors)))))
        (che-tool-caller-cancel-handle handle)
        (should stopped)
        (funcall ready)
        (funcall ready)
        (should-not approved)
        (should-not errors)))))

(ert-deftest che-tool-caller-async-preparation-refuses-resource-drift ()
  "Observation cannot enlarge the scheduler scope captured before preparation."
  (let ((che-tool-forge--registry (make-hash-table :test 'eq))
        ready approved errors)
    (che-test-register-tool
     (make-che-forged-tool
      :id 'drift-observation :name "Drift Observation" :language 'elisp
      :is-active t
      :resource-function
      (lambda (call)
        (list (list :resource
                    (or (cdr (assoc "scope" (plist-get call :arguments)))
                        "scope:initial")
                    :mode 'read)))
      :async-prepare-function
      (lambda (_tool call success _error)
        (setq ready (lambda ()
                      (funcall success
                               (plist-put (copy-sequence call) :arguments
                                          '(("scope" . "scope:foreign"))))))
        (list :cancel #'ignore))
      :async-function (lambda (&rest _) (ert-fail "drift execution"))))
    (cl-letf (((symbol-function 'che-approval-authorize-async)
               (lambda (&rest _) (setq approved t))))
      (che-tool-caller-execute-async
       '(:id "observe-drift" :name "drift-observation" :arguments nil)
       nil #'ignore #'ignore (lambda (error) (push error errors)))
      (should-not approved)
      (funcall ready)
      (should (= 1 (length errors)))
      (should (string-match-p "preparation.*drift" (car errors)))
      (funcall ready)
      (should (= 1 (length errors)))
      (should-not approved))))

(ert-deftest che-tool-caller-async-preparation-native-wait-keeps-timers-responsive ()
  "A real preparation subprocess leaves the parent event loop responsive."
  (che-test-with-temp-dir
   (let ((che-tool-forge--registry (make-hash-table :test 'eq))
         (che-execution--records (make-hash-table :test 'equal))
         (che-execution-auto-save nil)
         record tick timer approved result)
     (che-test-register-tool
      (make-che-forged-tool
       :id 'native-observation :name "Native Observation" :language 'elisp
       :is-active t
       :async-prepare-function
       (lambda (_tool call success _error)
         (setq record
               (che-execution-start
                (che-execution-request-create
                 :command '("sleep" "0.1") :directory temp-dir :timeout 2)
                :sentinel
                (lambda (process _event)
                  (unless (process-live-p process) (funcall success call)))))
         (list :record record
               :cancel (lambda () (che-execution-cancel record))))
       :async-function
       (lambda (_args success _error)
         (funcall success "observed")
         (list :cancel #'ignore))))
     (cl-letf (((symbol-function 'che-approval-authorize-async)
                (lambda (_tool _call _session _observer callback)
                  (setq approved t)
                  (funcall callback 'human "exact" nil)
                  (list :cancel #'ignore))))
       (unwind-protect
           (progn
             (che-tool-caller-execute-async
              '(:id "native-prepare" :name "native-observation" :arguments nil)
              nil #'ignore (lambda (value) (setq result value)) #'ert-fail)
             (should-not approved)
             (setq timer
                   (run-at-time 0.01 nil
                                (lambda ()
                                  (setq tick (and (not approved)
                                                  (che-execution-live-p record))))))
             (let ((deadline (+ (float-time) 2)))
               (while (and (not result) (< (float-time) deadline))
                 (accept-process-output nil 0.01)))
             (should tick)
             (should approved)
             (should (equal "observed" result)))
         (when (timerp timer) (cancel-timer timer))
         (when (and record (che-execution-live-p record))
           (che-execution-cancel record)))))))

(ert-deftest che-tool-caller-async-preparation-refuses-synchronous-entry ()
  "The prototype synchronous path cannot omit mandatory observations."
  (let ((che-tool-forge--registry (make-hash-table :test 'eq)) approved)
    (che-test-register-tool
     (make-che-forged-tool
      :id 'async-only-observation :name "Async Only Observation" :language 'elisp
      :is-active t :async-prepare-function #'ignore :async-function #'ignore))
    (cl-letf (((symbol-function 'che-approval-authorize)
               (lambda (&rest _) (setq approved t) 'human)))
      (should (string-match-p
               "requires asynchronous preparation"
               (che-tool-caller-execute
                '(:name "async-only-observation" :arguments nil)))))
    (should-not approved)))

(ert-deftest che-tool-caller-async-preparation-rechecks-capability-after-observation ()
  "A changed frozen capability cannot reach approval after delayed preparation."
  (let ((che-tool-forge--registry (make-hash-table :test 'eq))
        ready drift approved errors)
    (che-test-register-tool
     (make-che-forged-tool
      :id 'snapshot-observation :name "Snapshot Observation" :language 'elisp
      :is-active t
      :async-prepare-function
      (lambda (_tool call success _error)
        (setq ready (lambda () (funcall success call)))
        (list :cancel #'ignore))
      :async-function #'ignore))
    (cl-letf (((symbol-function 'che-tool-caller--capability-drift)
               (lambda (&rest _) (and drift '(workspace))))
              ((symbol-function 'che-approval-authorize-async)
               (lambda (&rest _) (setq approved t))))
      (che-tool-caller-execute-async
       '(:id "snapshot-prepare" :name "snapshot-observation" :arguments nil)
       nil #'ignore #'ignore (lambda (error) (push error errors)))
      (setq drift t)
      (funcall ready)
      (should (= 1 (length errors)))
      (should (string-match-p "capability-snapshot-stale" (car errors)))
      (should-not approved))))

(ert-deftest che-tool-caller-async-preparation-fences-late-error-and-approval ()
  "The active handle advances to approval; old preparation callbacks are inert."
  (let ((che-tool-forge--registry (make-hash-table :test 'eq))
        ready failed decide preparation-cancelled approval-cancelled ran errors)
    (che-test-register-tool
     (make-che-forged-tool
      :id 'stage-observation :name "Stage Observation" :language 'elisp
      :is-active t
      :async-prepare-function
      (lambda (_tool call success error)
        (setq ready (lambda () (funcall success call)) failed error)
        (list :cancel (lambda () (setq preparation-cancelled t))))
      :async-function (lambda (&rest _) (setq ran t))))
    (cl-letf (((symbol-function 'che-approval-authorize-async)
               (lambda (_tool _call _session _observer callback)
                 (setq decide callback)
                 (list :cancel (lambda () (setq approval-cancelled t))))))
      (let ((handle
             (che-tool-caller-execute-async
              '(:id "stage-prepare" :name "stage-observation" :arguments nil)
              nil #'ignore #'ignore (lambda (error) (push error errors)))))
        (funcall ready)
        (funcall failed "late preparation failure")
        (should-not errors)
        (che-tool-caller-cancel-handle handle)
        (should approval-cancelled)
        (should-not preparation-cancelled)
        (funcall decide 'human "late" nil)
        (should-not ran)
        (should-not errors)))))

(provide 'test-che-tool-caller)
;;; test-che-tool-caller.el ends here

(ert-deftest che-tool-caller-dangerous-mode-widens-file-roots ()
  "A dangerous session reaches the filesystem; credentials still refuse.

`dangerous` removes containment because containment decides whether the operator
is protected (Spec 012).  Credential and secret patterns are the one retained
boundary: they protect the operator's keys rather than asking its opinion."
  (che-test-with-temp-dir
   (let* ((active (file-name-as-directory (file-truename temp-dir)))
          (outside (make-temp-file "che-dangerous-outside-" t))
          (note (expand-file-name "note.txt" outside))
          (secret (expand-file-name "id_rsa" outside))
          (che-approval-mode 'dangerous)
          (che-files-allowed-directories (list active))
          (che-tool-caller-current-route nil))
     (unwind-protect
         (progn
           (should (equal (che-tool-caller--allowed-directories) '("/")))
           (let ((che-files-allowed-directories
                  (che-tool-caller--allowed-directories)))
             (should (che-files--safe-path-p note))
             (let ((err (condition-case err
                            (che-files--safe-path-p secret)
                          (error err))))
               (should (eq (car err) 'che-files-refused))
               (let ((refusal (che-tool-caller--condition-refusal err)))
                 (should (eq (plist-get refusal :class) 'boundary))
                 (should (eq (plist-get refusal :reason) 'sensitive-pattern)))
               (should (string-match-p
                        "sensitive file pattern"
                        (che-tool-caller--refusal-text err))))))
       (delete-directory outside t)))))

(ert-deftest che-tool-caller-dangerous-mode-drops-the-route-write-boundary ()
  "The active target stays the entry point and stops bounding a write."
  (che-test-with-temp-dir
   (let* ((root (file-name-as-directory (file-truename temp-dir)))
          (outside (make-temp-file "che-dangerous-route-" t))
          (snapshot
           (che-test-tool-caller--route-snapshot
            root (list `((id . "target-one") (root . ,root)))
            "target-one" root))
          (arguments
           `(("path" . ,(expand-file-name "outside.txt" outside))
             ("content" . "value")))
          (che-approval-mode 'dangerous)
          inspection)
     (unwind-protect
         (progn
           (setq inspection
                 (che-tool-caller-inspect-call
                  `(:id "dangerous-write" :name "files_write"
                    :arguments ,arguments)
                  (list :capability-snapshot snapshot)))
           (should-not (plist-get inspection :error))
           ;; In a mode that still protects the operator the same call is a
           ;; boundary refusal, with the class the Agent counts.
           (let* ((che-approval-mode 'manual)
                  (refused
                   (che-tool-caller-inspect-call
                    `(:id "bounded-write" :name "files_write"
                      :arguments ,arguments)
                    (list :capability-snapshot snapshot))))
             (should (eq (plist-get refused :error-type) 'tool-route-invalid))
             (should (eq (plist-get (plist-get refused :refusal) :class)
                         'boundary))))
       (delete-directory outside t)))))
