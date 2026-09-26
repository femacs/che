;;; che-process-plan.el --- Typed process operation grammar -*- lexical-binding: t -*-

;; Copyright (C) 2026 che contributors
;; License: 1PL (One Public License) - https://license.pub/1pl/

;;; Commentary:

;; Strict, shell-free process and pipeline operation normalization.  This
;; module describes effects but does not authorize or execute them.

;;; Code:

(require 'cl-lib)
(require 'json)
(require 'seq)
(require 'subr-x)

(defconst che-process-plan--shell-launchers
  '("sh" "bash" "dash" "zsh" "fish" "ksh" "csh" "tcsh"
    "pwsh" "powershell" "cmd" "env")
  "Executables that would reintroduce an untyped command boundary.")

(define-error 'che-process-plan-invalid "Invalid typed process operation")

(defun che-process-plan--fail (location reason &optional value)
  "Signal a process-plan error at LOCATION with REASON and optional VALUE."
  (signal 'che-process-plan-invalid
          (list location reason value)))

(defun che-process-plan--object-p (value)
  "Return non-nil when VALUE is an alist with symbol keys."
  (and (listp value)
       (seq-every-p (lambda (entry)
                      (and (consp entry) (symbolp (car entry))))
                    value)))

(defun che-process-plan--check-fields (object allowed required location)
  "Validate OBJECT keys against ALLOWED and REQUIRED at LOCATION."
  (unless (che-process-plan--object-p object)
    (che-process-plan--fail location "expected object" object))
  (let (seen)
    (dolist (entry object)
      (let ((key (car entry)))
        (unless (memq key allowed)
          (che-process-plan--fail location "unknown field" key))
        (when (memq key seen)
          (che-process-plan--fail location "duplicate field" key))
        (push key seen)))
    (dolist (key required)
      (unless (assq key object)
        (che-process-plan--fail location "missing required field" key))))
  object)

(defun che-process-plan--string (value location)
  "Return non-empty string VALUE or fail at LOCATION."
  (unless (and (stringp value) (not (string-empty-p value))
               (not (string-match-p "[\0\r\n]" value)))
    (che-process-plan--fail location "expected non-empty single-line string"
                             value))
  value)

(defun che-process-plan--string-list (value location &optional allow-empty)
  "Return a copy of string list VALUE or fail at LOCATION.

ALLOW-EMPTY permits an empty list.  Elements may be empty argv values but may
never contain NUL bytes; field-specific validators impose tighter rules."
  (unless (and (listp value)
               (or allow-empty value)
               (seq-every-p
                (lambda (entry)
                  (and (stringp entry)
                       (not (string-match-p "\0" entry))))
                value))
    (che-process-plan--fail location "expected string array" value))
  (copy-sequence value))

(defun che-process-plan--directory (value location)
  "Return canonical directory VALUE or fail at LOCATION."
  (che-process-plan--string value location)
  (unless (file-directory-p value)
    (che-process-plan--fail location "directory does not exist" value))
  (file-name-as-directory (file-truename (expand-file-name value))))

(defun che-process-plan--path (value directory location)
  "Return absolute VALUE relative to DIRECTORY or fail at LOCATION."
  (che-process-plan--string value location)
  (file-truename (expand-file-name value directory)))

(defun che-process-plan--environment-keys (value location)
  "Return sorted, unique environment variable names from VALUE."
  (let ((keys (che-process-plan--string-list value location t)))
    (dolist (key keys)
      (unless (string-match-p "\\`[A-Za-z_][A-Za-z0-9_]*\\'" key)
        (che-process-plan--fail location "invalid environment variable name"
                                 key)))
    (unless (= (length keys) (length (delete-dups (copy-sequence keys))))
      (che-process-plan--fail location "duplicate environment variable name"
                               value))
    (sort keys #'string<)))

(defun che-process-plan--timeout (value location)
  "Return positive integer timeout VALUE or fail at LOCATION."
  (unless (and (integerp value) (> value 0))
    (che-process-plan--fail location "timeoutMs must be a positive integer"
                             value))
  value)

(defun che-process-plan--normalize-paths (value directory location)
  "Normalize path list VALUE against DIRECTORY at LOCATION."
  (sort (delete-dups
         (mapcar (lambda (path)
                   (che-process-plan--path path directory location))
                 (che-process-plan--string-list value location t)))
        #'string<))

(defun che-process-plan--input-handle (value directory location)
  "Normalize an input file handle VALUE at LOCATION."
  (when value
    (che-process-plan--check-fields value '(kind path) '(kind path) location)
    (unless (equal (alist-get 'kind value) "file")
      (che-process-plan--fail location "input kind must be file"
                               (alist-get 'kind value)))
    `((kind . "file")
      (path . ,(che-process-plan--path
                (alist-get 'path value) directory location)))))

(defun che-process-plan--output-handle (value directory location)
  "Normalize an output file handle VALUE at LOCATION."
  (when value
    (che-process-plan--check-fields value '(kind path mode)
                                     '(kind path mode) location)
    (unless (equal (alist-get 'kind value) "file")
      (che-process-plan--fail location "output kind must be file"
                               (alist-get 'kind value)))
    (unless (member (alist-get 'mode value) '("truncate" "append"))
      (che-process-plan--fail location "output mode must be truncate or append"
                               (alist-get 'mode value)))
    `((kind . "file")
      (path . ,(che-process-plan--path
                (alist-get 'path value) directory location))
      (mode . ,(alist-get 'mode value)))))

(defun che-process-plan--executable (value location)
  "Return executable VALUE after rejecting shell-style launchers."
  (che-process-plan--string value location)
  (let* ((base (downcase (file-name-nondirectory value)))
         (portable-base
          (if (string-suffix-p ".exe" base)
              (substring base 0 -4)
            base)))
    (when (member portable-base che-process-plan--shell-launchers)
      (che-process-plan--fail
       location
       "shell launcher is unsupported; pass the executable and argv directly"
       value)))
  value)

(defconst che-process-plan--stage-fields
  '(id executable argv directory environmentKeys timeoutMs reads writes
       stdin stdout stderr)
  "Fields accepted by one process stage.")

(defconst che-process-plan--stage-required-fields
  '(executable argv directory environmentKeys timeoutMs reads writes)
  "Fields required by one process stage.")

(defun che-process-plan--stage (value location &optional require-id)
  "Normalize process stage VALUE at LOCATION.

REQUIRE-ID requires a stable stage id for pipeline correlation."
  (che-process-plan--check-fields
   value che-process-plan--stage-fields
   (if require-id
       (cons 'id che-process-plan--stage-required-fields)
     che-process-plan--stage-required-fields)
   location)
  (when (and (not require-id) (assq 'id value))
    (che-process-plan--fail location "process_run must not contain a stage id"
                             (alist-get 'id value)))
  (let* ((directory (che-process-plan--directory
                     (alist-get 'directory value)
                     (format "%s.directory" location)))
         (id (and require-id
                  (che-process-plan--string
                   (alist-get 'id value) (format "%s.id" location))))
         (stdin (che-process-plan--input-handle
                 (alist-get 'stdin value) directory
                 (format "%s.stdin" location)))
         (stdout (che-process-plan--output-handle
                  (alist-get 'stdout value) directory
                  (format "%s.stdout" location)))
         (stderr (che-process-plan--output-handle
                  (alist-get 'stderr value) directory
                  (format "%s.stderr" location))))
    (delq
     nil
     (list (and id (cons 'id id))
           (cons 'executable
                 (che-process-plan--executable
                  (alist-get 'executable value)
                  (format "%s.executable" location)))
           (cons 'argv
                 (che-process-plan--string-list
                  (alist-get 'argv value) (format "%s.argv" location) t))
           (cons 'directory directory)
           (cons 'environmentKeys
                 (che-process-plan--environment-keys
                  (alist-get 'environmentKeys value)
                  (format "%s.environmentKeys" location)))
           (cons 'timeoutMs
                 (che-process-plan--timeout
                  (alist-get 'timeoutMs value)
                  (format "%s.timeoutMs" location)))
           (cons 'reads
                 (che-process-plan--normalize-paths
                  (alist-get 'reads value) directory
                  (format "%s.reads" location)))
           (cons 'writes
                 (che-process-plan--normalize-paths
                  (alist-get 'writes value) directory
                  (format "%s.writes" location)))
           (and stdin (cons 'stdin stdin))
           (and stdout (cons 'stdout stdout))
           (and stderr (cons 'stderr stderr))))))

(defun che-process-plan--pipe (value location)
  "Normalize typed pipe edge VALUE at LOCATION."
  (che-process-plan--check-fields
   value '(fromStage fromStream toStage toStream)
   '(fromStage fromStream toStage toStream) location)
  (let ((from (che-process-plan--string
               (alist-get 'fromStage value) (format "%s.fromStage" location)))
        (to (che-process-plan--string
             (alist-get 'toStage value) (format "%s.toStage" location))))
    (unless (equal (alist-get 'fromStream value) "stdout")
      (che-process-plan--fail location "fromStream must be stdout"
                               (alist-get 'fromStream value)))
    (unless (equal (alist-get 'toStream value) "stdin")
      (che-process-plan--fail location "toStream must be stdin"
                               (alist-get 'toStream value)))
    `((fromStage . ,from) (fromStream . "stdout")
      (toStage . ,to) (toStream . "stdin"))))

(defun che-process-plan--effect-plan (stages)
  "Return one normalized read/write effect plan for STAGES."
  (let (reads writes)
    (dolist (stage stages)
      (setq reads (append (alist-get 'reads stage) reads)
            writes (append (alist-get 'writes stage) writes))
      (when-let* ((stdin (alist-get 'stdin stage)))
        (push (alist-get 'path stdin) reads))
      (dolist (field '(stdout stderr))
        (when-let* ((output (alist-get field stage)))
          (push (alist-get 'path output) writes))))
    `((reads . ,(sort (delete-dups reads) #'string<))
      (writes . ,(sort (delete-dups writes) #'string<))
      (network . :json-false)
      (processCount . ,(length stages)))))

(defun che-process-plan--digest (value)
  "Return stable SHA-256 digest for normalized VALUE."
  (secure-hash 'sha256 (encode-coding-string (prin1-to-string value) 'utf-8)))

(defun che-process-plan--normalize-run (operation)
  "Normalize one process_run OPERATION."
  (che-process-plan--check-fields
   operation
   (cons 'operation che-process-plan--stage-fields)
   (cons 'operation che-process-plan--stage-required-fields)
   "process_run")
  (let* ((stage-source
          (seq-remove (lambda (entry)
                        (eq (car entry) 'operation))
                      operation))
         (stage (che-process-plan--stage stage-source "process_run"))
         (core `((operation . "process_run")
                 (stages . (,stage))
                 (pipes . ())
                 (effectPlan . ,(che-process-plan--effect-plan (list stage))))))
    (append core `((digest . ,(che-process-plan--digest core))))))

(defun che-process-plan--normalize-pipeline (operation)
  "Normalize one linear process_pipeline OPERATION."
  (che-process-plan--check-fields
   operation '(operation stages pipes)
   '(operation stages pipes) "process_pipeline")
  (let ((raw-stages (alist-get 'stages operation))
        (raw-pipes (alist-get 'pipes operation)))
    (unless (and (listp raw-stages) (>= (length raw-stages) 2))
      (che-process-plan--fail
       "process_pipeline.stages" "at least two stages are required" raw-stages))
    (unless (listp raw-pipes)
      (che-process-plan--fail "process_pipeline.pipes" "expected array"
                               raw-pipes))
    (let* ((stages
            (cl-loop for stage in raw-stages
                     for index from 0
                     collect (che-process-plan--stage
                              stage (format "process_pipeline.stages[%d]" index)
                              t)))
           (ids (mapcar (lambda (stage) (alist-get 'id stage)) stages))
           (pipes
            (cl-loop for pipe in raw-pipes
                     for index from 0
                     collect (che-process-plan--pipe
                              pipe (format "process_pipeline.pipes[%d]" index)))))
      (unless (= (length ids) (length (delete-dups (copy-sequence ids))))
        (che-process-plan--fail "process_pipeline.stages"
                                 "stage ids must be unique" ids))
      (unless (= (length pipes) (1- (length stages)))
        (che-process-plan--fail
         "process_pipeline.pipes" "linear pipeline requires one edge per gap"
         pipes))
      (cl-loop for pipe in pipes
               for index from 0
               for source = (nth index stages)
               for target = (nth (1+ index) stages)
               do
               (unless (and (equal (alist-get 'fromStage pipe)
                                   (alist-get 'id source))
                            (equal (alist-get 'toStage pipe)
                                   (alist-get 'id target)))
                 (che-process-plan--fail
                  (format "process_pipeline.pipes[%d]" index)
                  "edges must connect adjacent stages in declared order" pipe))
               (when (alist-get 'stdout source)
                 (che-process-plan--fail
                  (format "process_pipeline.stages[%d].stdout" index)
                  "piped stdout cannot also redirect to a file" nil))
               (when (alist-get 'stdin target)
                 (che-process-plan--fail
                  (format "process_pipeline.stages[%d].stdin" (1+ index))
                  "piped stdin cannot also read from a file" nil)))
      (let ((core `((operation . "process_pipeline")
                    (stages . ,stages)
                    (pipes . ,pipes)
                    (effectPlan . ,(che-process-plan--effect-plan stages)))))
        (append core `((digest . ,(che-process-plan--digest core))))))))

(defun che-process-plan-normalize (operation)
  "Return strict normalized form of typed process OPERATION.

The returned object contains one effect plan and digest.  It contains no
environment values and performs no authorization or external effect."
  (unless (che-process-plan--object-p operation)
    (che-process-plan--fail "operation" "expected object" operation))
  (pcase (alist-get 'operation operation)
    ("process_run" (che-process-plan--normalize-run operation))
    ("process_pipeline" (che-process-plan--normalize-pipeline operation))
    (value
     (che-process-plan--fail
      "operation" "supported alternatives are process_run and process_pipeline"
      value))))

(defun che-process-plan--file-handle-schema (&optional output)
  "Return the JSON schema for an explicit file handle.

OUTPUT includes the required write mode."
  `((type . "object")
    (additionalProperties . :json-false)
    (required . ,(if output '("kind" "path" "mode") '("kind" "path")))
    (properties
     . ((kind . ((type . "string") (enum . ("file"))))
        (path . ((type . "string") (minLength . 1)))
        ,@(when output
            '((mode . ((type . "string")
                       (enum . ("truncate" "append"))))))))))

(defun che-process-plan--stage-properties (&optional pipeline)
  "Return JSON schema properties for one process stage.

PIPELINE includes the stable stage id."
  `(,@(when pipeline '((id . ((type . "string") (minLength . 1)))))
    (executable . ((type . "string") (minLength . 1)))
    (argv . ((type . "array") (items . ((type . "string")))))
    (directory . ((type . "string") (minLength . 1)))
    (environmentKeys
     . ((type . "array") (uniqueItems . t)
        (items . ((type . "string")
                  (pattern . "^[A-Za-z_][A-Za-z0-9_]*$")))))
    (timeoutMs . ((type . "integer") (minimum . 1)))
    (reads . ((type . "array") (uniqueItems . t)
              (items . ((type . "string") (minLength . 1)))))
    (writes . ((type . "array") (uniqueItems . t)
               (items . ((type . "string") (minLength . 1)))))
    (stdin . ,(che-process-plan--file-handle-schema))
    (stdout . ,(che-process-plan--file-handle-schema t))
    (stderr . ,(che-process-plan--file-handle-schema t))))

(defun che-process-plan-json-schema (operation)
  "Return a fresh provider-facing JSON schema for OPERATION."
  (let* ((common-required
          '("executable" "argv" "directory" "environmentKeys" "timeoutMs"
            "reads" "writes"))
         (stage-schema
          `((type . "object")
            (additionalProperties . :json-false)
            (required . ("id" ,@common-required))
            (properties . ,(che-process-plan--stage-properties t))))
         (pipe-schema
          '((type . "object")
            (additionalProperties . :json-false)
            (required . ("fromStage" "fromStream" "toStage" "toStream"))
            (properties
             . ((fromStage . ((type . "string") (minLength . 1)))
                (fromStream . ((type . "string") (const . "stdout")))
                (toStage . ((type . "string") (minLength . 1)))
                (toStream . ((type . "string") (const . "stdin"))))))))
    (copy-tree
     (pcase operation
       ('process_run
        `((type . "object")
          (additionalProperties . :json-false)
          (required . ("operation" ,@common-required))
          (properties
           . ((operation . ((type . "string") (const . "process_run")))
              ,@(che-process-plan--stage-properties)))
          (examples
           . (((operation . "process_run")
               (executable . "git") (argv . ("status" "--short"))
               (directory . "/workspace/") (environmentKeys . ("PATH"))
               (timeoutMs . 30000) (reads . (".")) (writes . ()))))
          (x-che-negative-example
           . "Do not pass sh -c, pipes or redirection inside argv.")
          (x-che-alternative
           . "Use process_pipeline for pipes and file handles for redirection.")))
       ('process_pipeline
        `((type . "object")
          (additionalProperties . :json-false)
          (required . ("operation" "stages" "pipes"))
          (properties
           . ((operation . ((type . "string")
                            (const . "process_pipeline")))
              (stages . ((type . "array") (minItems . 2)
                         (items . ,stage-schema)))
              (pipes . ((type . "array") (minItems . 1)
                        (items . ,pipe-schema)))))
          (examples
           . (((operation . "process_pipeline")
               (stages
                . (((id . "search") (executable . "rg")
                    (argv . ("needle" ".")) (directory . "/workspace/")
                    (environmentKeys . ("PATH")) (timeoutMs . 30000)
                    (reads . (".")) (writes . ()))
                   ((id . "limit") (executable . "head")
                    (argv . ("-n" "5")) (directory . "/workspace/")
                    (environmentKeys . ("PATH")) (timeoutMs . 30000)
                    (reads . ()) (writes . ()))))
               (pipes
                . (((fromStage . "search") (fromStream . "stdout")
                    (toStage . "limit") (toStream . "stdin")))))))
          (x-che-negative-example
           . "Do not encode a pipeline as one shell command string.")
          (x-che-alternative
           . "Declare ordered stages and adjacent stdout-to-stdin edges.")))
       (_
        (che-process-plan--fail
         "schema" "supported alternatives are process_run and process_pipeline"
         operation))))))

(provide 'che-process-plan)
;;; che-process-plan.el ends here
